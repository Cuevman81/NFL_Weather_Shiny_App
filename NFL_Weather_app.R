# app.R

# 1. LOAD LIBRARIES ----
library(shiny)
library(shinydashboard)
library(dplyr)
library(httr)
library(jsonlite)
library(lubridate)
library(DT)
library(here)
library(shinycssloaders)
library(leaflet)

# shinyapps.io runs in UTC, so a bare Sys.Date() there rolls over at 8 PM EDT
# (7 PM EST), before every primetime kickoff: that night's game dropped out of
# the pickers and read as "already played". Pin the process to the schedule's
# own zone before anything reads the clock. Eastern is safe for every venue —
# no NFL game kicks off after 11:59 PM Eastern.
Sys.setenv(TZ = "America/New_York")


# 2. LOAD SCHEDULE DATA ----

# Adds each game's venue-local kickoff, date and label from game_datetime_et.
# Works per timezone group (much faster than rowwise).
localize_schedule <- function(df) {
  bind_rows(lapply(split(df, df$TimeZone), function(grp) {
    tz <- grp$TimeZone[1]
    grp$game_datetime <- with_tz(grp$game_datetime_et, tzone = tz)
    # The calendar date the game is played on IN ITS OWN TIMEZONE. bind_rows
    # collapses the per-group tzone attribute below, after which as.Date() on
    # game_datetime silently falls back to UTC and rolls night games to the next
    # day. Computing it here, while tz is still correct, is the only safe point.
    grp$game_date <- as.Date(format(grp$game_datetime, "%Y-%m-%d"))
    grp$game_label <- paste0(
      format(grp$game_datetime, "%b %d"), " - ",
      grp$Away_Team, " @ ", grp$Home_Team, " (",
      ifelse(grp$TimeTBD, "time TBD", format(grp$game_datetime, "%I:%M %p %Z")), ")"
    )
    grp
  })) %>%
    arrange(game_datetime)
}

# Kickoff in the venue's time, or the date alone while the time is unannounced
kickoff_text <- function(game, date_fmt = "%B %d, %Y", sep = " - ") {
  t <- with_tz(game$game_datetime, game$TimeZone)
  paste0(format(t, date_fmt), sep, if (isTRUE(game$TimeTBD)) "time TBD" else format(t, "%I:%M %p %Z"))
}

tryCatch({
  # Load the detailed NFL schedule
  nfl_schedule <- read.csv(here::here("nfl_schedule_2026_detailed.csv"))
  
  # Get unique stadiums for dropdown
  stadium_choices <- unique(nfl_schedule$Stadium)
  stadium_choices <- setNames(stadium_choices, stadium_choices)
  
  # Get unique teams
  all_teams <- sort(unique(c(nfl_schedule$Home_Team, nfl_schedule$Away_Team)))
  
  # Prepare schedule data with proper date/time handling
  schedule_data <- nfl_schedule %>%
    mutate(game_id = row_number()) %>%
    filter(Game_Time != "TBD" & !is.na(TimeZone) & TimeZone != "") %>%
    mutate(
      game_datetime_et = mdy_hm(paste(Date, Game_Time), tz = "America/New_York")
    ) %>%
    filter(!is.na(game_datetime_et))

  # The league announces Week 18 kickoffs about a week out; until then the CSV
  # carries a 1 PM placeholder and no network.
  schedule_data$TimeTBD <- schedule_data$Network == "TBD"
  schedule_data <- localize_schedule(schedule_data)

  # First date that still has games. Used as the date picker's default so the
  # app never opens on an empty day during the offseason.
  upcoming <- schedule_data$game_date[schedule_data$game_datetime >= Sys.time()]
  next_game_date <- if (length(upcoming) > 0) min(upcoming) else Sys.Date()

  # Stadium the app opens on: wherever the next game is. A fixed default goes
  # blank as soon as that team has played its last home game.
  next_stadium <- function(schedule) {
    left <- schedule[schedule$game_datetime >= Sys.time() - GAME_WINDOW_SECS, ]
    if (nrow(left) > 0) left$Stadium[which.min(left$game_datetime)] else schedule$Stadium[nrow(schedule)]
  }

}, error = function(e) {
  stop(paste("Error processing schedule data:", conditionMessage(e)))
})

# How long after kickoff a game still counts as being played. Games run about
# 3 to 3.5 hours; 4 leaves room for overtime and a weather delay.
GAME_WINDOW_SECS <- 4 * 3600

# 3. WEATHER ASSESSMENT FUNCTIONS ----

# Parses NWS wind strings like "15 mph", "10 to 20 mph", "Calm" → numeric mph
parse_wind_mph <- function(wind_str) {
  if (is.null(wind_str) || length(wind_str) == 0) return(0)
  wind_str <- as.character(wind_str)[1]  # NWS sends strings, ASOS sends numerics
  if (is.na(wind_str) || wind_str == "" ||
      tolower(trimws(wind_str)) == "calm") return(0)
  # NWS ranges like "15 to 25 mph" are scored against the UPPER bound. Every
  # impact threshold asks "could the wind reach X?", and the top of the range is
  # the honest answer — the low end under-scores a gusty day by a full tier.
  # (Display strings still show the full range; only the number changes.)
  parts <- suppressWarnings(as.numeric(gsub("[^0-9]", "", strsplit(wind_str, " to ")[[1]])))
  parts <- parts[!is.na(parts)]
  if (length(parts) == 0) return(0)
  max(parts)
}

# Apparent temperature using the NWS formulas. Wind chill applies at or below
# 50°F with at least 3 mph of wind; heat index applies at or above 80°F and
# needs relative humidity, which only the hourly feed carries. Otherwise the
# air temperature comes back unchanged. Vectorised.
feels_like_f <- function(temp_f, wind_mph, rh = NA) {
  t <- as.numeric(temp_f)
  v <- rep_len(as.numeric(wind_mph), length(t))
  h <- rep_len(as.numeric(rh),       length(t))
  out <- t

  wc <- !is.na(t) & !is.na(v) & t <= 50 & v >= 3
  out[wc] <- 35.74 + 0.6215 * t[wc] - 35.75 * v[wc]^0.16 + 0.4275 * t[wc] * v[wc]^0.16

  hi <- !is.na(t) & !is.na(h) & t >= 80
  if (any(hi)) {
    T <- t[hi]; R <- h[hi]
    x <- -42.379 + 2.04901523 * T + 10.14333127 * R - 0.22475541 * T * R -
         6.83783e-3 * T^2 - 5.481717e-2 * R^2 + 1.22874e-3 * T^2 * R +
         8.5282e-4 * T * R^2 - 1.99e-6 * T^2 * R^2
    # Rothfusz low-humidity and high-humidity adjustments
    a1 <- R < 13 & T <= 112
    x[a1] <- x[a1] - ((13 - R[a1]) / 4) * sqrt((17 - abs(T[a1] - 95)) / 17)
    a2 <- R > 85 & T <= 87
    x[a2] <- x[a2] + ((R[a2] - 85) / 10) * ((87 - T[a2]) / 5)
    out[hi] <- x
  }
  round(out)
}

# Apparent temperature for every row of an NWS forecast table (hourly or daily).
# Only the hourly feed carries humidity, so daily periods get wind chill but
# never heat index — the same limit the kickoff headline has.
period_feels_like <- function(fc) {
  rh <- if ("relativeHumidity.value" %in% names(fc)) fc$relativeHumidity.value else NA
  feels_like_f(fc$temperature, vapply(fc$windSpeed, parse_wind_mph, numeric(1), USE.NAMES = FALSE), rh)
}

# Safe aggregations: return NA instead of -Inf/Inf/NaN when everything is missing
safe_max  <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) NA_real_ else max(x) }
safe_min  <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) NA_real_ else min(x) }
safe_mean <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) NA_real_ else mean(x) }

# Single source of truth for the colored status pill used in every forecast table.
# Vectorized, so it works on a whole column or a single value.
status_badge <- function(status) {
  colors <- c(GREEN = "#28a745", YELLOW = "#ffc107", RED = "#dc3545",
              DOME = "#6f42c1", TBD = "#6c757d")
  icons  <- c(GREEN = "●", YELLOW = "●", RED = "●",
              DOME = "\U0001f3df️", TBD = "●")
  key <- ifelse(status %in% names(colors), status, "TBD")
  paste0('<span style="color: ', colors[key], '; font-weight: bold;">',
         icons[key], ' ', key, '</span>')
}

# Marker colours for the game map. Weather statuses reuse the legend palette so
# the map reads the same as every table; the network palette is qualitative and
# chosen to stay distinguishable for colour-blind viewers.
STATUS_COLORS  <- c(GREEN = "#28a745", YELLOW = "#ffc107", RED = "#dc3545",
                    DOME = "#6f42c1", TBD = "#6c757d")
NETWORK_COLORS <- c(CBS = "#1f77b4", FOX = "#d62728", NBC = "#ff7f0e",
                    ESPN = "#9467bd", `Prime Video` = "#17becf",
                    Netflix = "#e377c2", `NFL Network` = "#2ca02c", Peacock = "#bcbd22", TBD = "#7f7f7f")

pick_color <- function(key, palette) {
  out <- unname(palette[as.character(key)])
  ifelse(is.na(out), "#6c757d", out)
}

# Maps a GREEN/YELLOW/RED status to its alert CSS class
weather_alert_class <- function(status) {
  switch(status,
         GREEN = "weather-green", YELLOW = "weather-yellow", RED = "weather-red",
         "weather-green")
}

# Function to calculate weather severity index
calculate_weather_index <- function(temp, wind_speed, precip_chance, forecast_text, feels_like = NA) {
  # Initialize scores
  temp_score <- 0
  wind_score <- 0
  precip_score <- 0
  severe_score <- 0
  
  # Handle NULL/NA inputs
  if (is.null(temp)) temp <- NA
  if (is.null(wind_speed)) wind_speed <- "0 mph"
  if (is.null(precip_chance)) precip_chance <- NA
  if (is.null(forecast_text)) forecast_text <- ""
  
  # Temperature impact (below 20°F or above 95°F is concerning). Scored on the
  # apparent temperature when the caller supplies one — a 35°F day at 25 mph is
  # a 23°F wind chill, and that is what players and the ball actually feel.
  if (!is.na(feels_like)) temp <- feels_like
  if (!is.na(temp)) {
    if (temp < 20) temp_score <- 2  # Very cold
    else if (temp < 32) temp_score <- 1  # Cold/freezing
    else if (temp > 95) temp_score <- 2  # Very hot
    else if (temp > 85) temp_score <- 1  # Hot
  }
  
  # Wind impact
  wind_num <- parse_wind_mph(wind_speed)
  if (!is.na(wind_num)) {
    if (wind_num >= 25) wind_score <- 3
    else if (wind_num >= 20) wind_score <- 2
    else if (wind_num >= 15) wind_score <- 1
  }
  
  # Precipitation impact
  if (!is.na(precip_chance)) {
    if (precip_chance >= 70) precip_score <- 2  # High chance
    else if (precip_chance >= 50) precip_score <- 1  # Moderate chance
  }
  
  # Check for severe weather keywords
  forecast_lower <- tolower(forecast_text)
  severe_keywords <- c("thunder", "lightning", "tornado", "severe", "blizzard", "ice storm", 
                       "freezing rain", "heavy snow", "heavy rain", "flood")
  
  if (forecast_lower != "" && any(sapply(severe_keywords, function(x) grepl(x, forecast_lower)))) {
    severe_score <- 3
  } else if (grepl("snow|rain|storm", forecast_lower)) {
    severe_score <- 1
  }
  
  # Calculate total score
  total_score <- temp_score + wind_score + precip_score + severe_score
  
  # Determine status
  if (total_score >= 6) {
    return(list(status = "RED", 
                level = "Severe Impact",
                color = "#dc3545",
                icon = "⚠️",
                description = "High probability of game impact/delay"))
  } else if (total_score >= 3) {
    return(list(status = "YELLOW", 
                level = "Moderate Impact",
                color = "#ffc107",
                icon = "⚡",
                description = "Possible weather-related issues"))
  } else {
    return(list(status = "GREEN", 
                level = "Good Conditions",
                color = "#28a745",
                icon = "✓",
                description = "No significant weather concerns"))
  }
}

# Function to get detailed weather impact factors
get_impact_factors <- function(temp, wind_speed, precip_chance, forecast_text, feels_like = NA) {
  factors <- list()

  # Temperature factors, on the apparent temperature when supplied (the same
  # rule calculate_weather_index uses, so the two never disagree)
  if (!is.null(feels_like) && !is.na(feels_like)) temp <- feels_like
  if (!is.na(temp)) {
    if (temp < 20) factors$temperature <- "Extreme cold - player safety concern"
    else if (temp < 32) factors$temperature <- "Freezing conditions - ball handling affected"
    else if (temp > 95) factors$temperature <- "Extreme heat - hydration critical"
    else if (temp > 85) factors$temperature <- "Hot conditions - increased fatigue risk"
  }
  
  # Wind factors
  wind_num <- parse_wind_mph(wind_speed)
  if (wind_num >= 25) factors$wind <- "High winds - severe kicking/passing impact"
  else if (wind_num >= 20) factors$wind <- "Strong winds - moderate kicking/passing impact"
  else if (wind_num >= 15) factors$wind <- "Moderate winds - some kicking impact"
  
  # Precipitation factors
  if (!is.na(precip_chance) && precip_chance > 0) {
    if (precip_chance >= 70) factors$precipitation <- paste0("High chance (", precip_chance, "%) - field conditions likely affected")
    else if (precip_chance >= 50) factors$precipitation <- paste0("Moderate chance (", precip_chance, "%) - monitor conditions")
    else if (precip_chance >= 30) factors$precipitation <- paste0("Low chance (", precip_chance, "%) - minimal impact expected")
  }
  
  # Severe weather check
  forecast_lower <- tolower(forecast_text)
  if (grepl("thunder|lightning", forecast_lower)) factors$severe <- "⚡ Lightning risk - potential game delay"
  if (grepl("snow", forecast_lower)) factors$snow <- "❄️ Snow conditions - visibility and footing affected"
  if (grepl("ice|freezing rain", forecast_lower)) factors$ice <- "🧊 Ice conditions - dangerous playing surface"
  if (grepl("heavy rain", forecast_lower)) factors$rain <- "🌧️ Heavy rain - poor visibility and ball control"
  
  return(factors)
}

# NEW: Function to calculate Kicking Conditions Score
calculate_kicking_score <- function(wind_speed, precip_chance, forecast_text) {
  score <- 10
  issues <- c()
  
  # Wind is the most critical factor
  wind_num <- parse_wind_mph(wind_speed)
  if (wind_num >= 25) { score <- score - 7; issues <- c(issues, "Severe wind impact") }
  else if (wind_num >= 20) { score <- score - 5; issues <- c(issues, "Strong, unpredictable winds") }
  else if (wind_num >= 15) { score <- score - 3; issues <- c(issues, "Moderate wind influence") }
  
  # Precipitation impact
  if (!is.na(precip_chance) && precip_chance >= 50) {
    score <- score - 2
    issues <- c(issues, "Slippery ball/field")
  }
  
  # Severe weather (snow/ice)
  if (grepl("snow|ice|freezing rain", tolower(forecast_text))) {
    score <- score - 3
    issues <- c(issues, "Poor footing and visibility")
  }
  
  if (score < 1) score <- 1
  return(list(score = score, issues = if(length(issues) > 0) paste(issues, collapse = ", ") else "None"))
}

# NEW: Function to calculate Passing Conditions Score
calculate_passing_score <- function(temp, wind_speed, precip_chance, forecast_text) {
  score <- 10
  issues <- c()
  
  # Temperature (grip issues in cold)
  if (!is.na(temp)) {
    if (temp < 25) { score <- score - 3; issues <- c(issues, "Extreme cold affects grip") }
    else if (temp < 40) { score <- score - 1; issues <- c(issues, "Cold may reduce ball feel") }
  }
  
  # Wind (affects ball trajectory)
  wind_num <- parse_wind_mph(wind_speed)
  if (wind_num >= 20) { score <- score - 4; issues <- c(issues, "Deep passes highly affected") }
  else if (wind_num >= 15) { score <- score - 2; issues <- c(issues, "Wind will alter trajectory") }
  
  # Precipitation (grip and visibility)
  if (!is.na(precip_chance)) {
    if (precip_chance >= 70) { score <- score - 3; issues <- c(issues, "High chance of rain/snow") }
    else if (precip_chance >= 50) { score <- score - 2; issues <- c(issues, "Moderate chance of precipitation") }
  }
  
  # Severe weather keywords
  if (grepl("heavy rain|heavy snow|blizzard", tolower(forecast_text))) {
    score <- score - 2 # Additional penalty
    issues <- c(issues, "Poor visibility likely")
  }
  
  if (score < 1) score <- 1
  return(list(score = score, issues = if(length(issues) > 0) paste(issues, collapse = ", ") else "None"))
}

# Rush Advantage: 0 = no weather advantage for running; 10 = extreme run-game weather
calculate_rushing_score <- function(temp, precip_chance, forecast_text) {
  score <- 0
  issues <- c()

  if (!is.na(temp)) {
    if (temp < 20)      { score <- score + 3; issues <- c(issues, "Extreme cold limits passing game") }
    else if (temp < 32) { score <- score + 2; issues <- c(issues, "Freezing — ball control favors run") }
    else if (temp < 40) { score <- score + 1; issues <- c(issues, "Cold conditions slight run lean") }
  }

  if (!is.na(precip_chance)) {
    if (precip_chance >= 70)      { score <- score + 3; issues <- c(issues, "Heavy precip — run game elevated") }
    else if (precip_chance >= 50) { score <- score + 2; issues <- c(issues, "Rain likely — ball security concern") }
    else if (precip_chance >= 30) { score <- score + 1; issues <- c(issues, "Some precip — slight run lean") }
  }

  forecast_lower <- tolower(forecast_text)
  if (grepl("blizzard|heavy snow", forecast_lower)) {
    score <- score + 4; issues <- c(issues, "Blizzard — classic run-game weather")
  } else if (grepl("snow", forecast_lower)) {
    score <- score + 2; issues <- c(issues, "Snow — run game typically elevated")
  }

  if (score > 10) score <- 10
  return(list(score = score, issues = if (length(issues) > 0) paste(issues, collapse = "; ") else "No significant run-game advantage"))
}

# 4. API HELPER FUNCTIONS ----

# 10-minute cache keyed on "lat,lon_d" or "lat,lon_h" — shared across sessions on the same R process
.nws_cache <- new.env(parent = emptyenv())

# A stadium's /points answer (its forecast URLs) doesn't change, so it is kept
# for the life of the process and survives Refresh. That halves the NWS calls
# every time a forecast expires. An entry is dropped if its forecast URL fails,
# so a gridpoint NWS has moved is looked up again on the next try.
.nws_points <- new.env(parent = emptyenv())

# A failed forecast is remembered this long, so an NWS slowdown costs one
# timed-out call per stadium instead of one on every render.
NWS_FAILURE_TTL_MIN <- 2

# Refresh empties the cache every visitor on this process shares; at most once
# a minute, so one person clicking repeatedly can't force everyone's next view
# to re-download (a cold Week Overview is 7-13 NWS calls in a row).
REFRESH_COOLDOWN_SECS <- 60
.refresh_state <- new.env(parent = emptyenv())
.refresh_state$last_clear <- .POSIXct(-Inf)

clear_shared_cache <- function(now = Sys.time()) {
  if (as.numeric(difftime(now, .refresh_state$last_clear, units = "secs")) < REFRESH_COOLDOWN_SECS) {
    return(invisible(FALSE))
  }
  keys <- ls(.nws_cache)
  if (length(keys) > 0) rm(list = keys, envir = .nws_cache)
  .refresh_state$last_clear <- now
  invisible(TRUE)
}

get_nws_forecast <- function(lat, lon, hourly = FALSE, station = NULL) {
  if (length(lat) != 1 || length(lon) != 1 || is.na(lat) || is.na(lon)) {
    return(data.frame(Status = "Invalid or missing stadium coordinates provided."))
  }
  # The ICAO prefix is the reliable coverage test: a lat/lon box cannot separate
  # Monterrey (25.7N, -100.3) from south Texas, and NWS 404s on Mexican venues.
  # Every US station starts with "K"; international ones do not.
  if (!is.null(station) && !is.na(station) && !grepl("^K", station)) {
    return(data.frame(Status = "Location is outside NWS coverage (international venue)."))
  }
  # Backstop for callers that don't pass a station (lat 18-72, lon -180 to -60)
  if (lat < 17 || lat > 72 || lon < -180 || lon > -60) {
    return(data.frame(Status = "Location is outside NWS coverage (international venue)."))
  }

  cache_key <- paste0(round(lat, 3), ",", round(lon, 3), "_", if (hourly) "h" else "d")
  cached <- .nws_cache[[cache_key]]
  ttl_min <- if (is.null(cached$ttl_min)) 10 else cached$ttl_min
  if (!is.null(cached) && as.numeric(difftime(Sys.time(), cached$time, units = "mins")) < ttl_min) {
    return(cached$data)
  }

  points_url <- paste0("https://api.weather.gov/points/", lat, ",", lon)
  points_key <- paste0(round(lat, 3), ",", round(lon, 3))
  user_agent_header <- add_headers("User-Agent" = "NFL Weather App (RodneyJCuevas@gmail.com)")

  tryCatch({
    # A 12s timeout keeps a slow/throttled NWS response from freezing the
    # single-threaded R process (which would hang every other output).
    points <- .nws_points[[points_key]]
    if (is.null(points)) {
      points_response <- GET(points_url, user_agent_header, timeout(12))
      stop_for_status(points_response, "get gridpoint metadata")
      points_data <- fromJSON(content(points_response, "text", encoding = "UTF-8"), flatten = TRUE)
      points <- list(daily  = points_data$properties$forecast,
                     hourly = points_data$properties$forecastHourly)
      if (!is.null(points$daily) && !is.null(points$hourly)) .nws_points[[points_key]] <- points
    }
    forecast_url <- if (hourly) points$hourly else points$daily
    if (is.null(forecast_url)) return(data.frame(Status = "Forecast URL not found for this location."))
    forecast_response <- GET(forecast_url, user_agent_header, timeout(12))
    if (http_error(forecast_response)) {
      # Look the gridpoint up again next time, in case NWS has moved it
      if (exists(points_key, envir = .nws_points, inherits = FALSE)) rm(list = points_key, envir = .nws_points)
    }
    stop_for_status(forecast_response, "get forecast data")
    forecast_data <- fromJSON(content(forecast_response, "text", encoding = "UTF-8"), flatten = TRUE)
    result <- as_tibble(forecast_data$properties$periods)
    # Only cache well-formed responses
    if ("name" %in% names(result) || "startTime" %in% names(result)) {
      .nws_cache[[cache_key]] <- list(time = Sys.time(), data = result)
    }
    result
  }, error = function(e) {
    message(paste("API Error:", e$message))
    failed <- data.frame(Status = paste("Could not retrieve forecast. API may be down or location is outside the US."))
    .nws_cache[[cache_key]] <- list(time = Sys.time(), data = failed, ttl_min = NWS_FAILURE_TTL_MIN)
    failed
  })
}

# Latest ASOS observation, pulled straight from the Iowa Environmental Mesonet.
# The riem package wraps this same CSV service, but it is built on httr2 and sets
# no timeout anywhere in its namespace — a stalled request would freeze the
# single-threaded R process exactly the way the NWS calls used to. Calling the
# endpoint directly is what lets us bound it. The columns we depend on
# (station / valid / tmpf / sknt) are named the same as riem's output.
get_current_observations <- function(station_code) {
  if (is.null(station_code) || is.na(station_code) || !grepl("^K", station_code)) {
    # NWS/ASOS only cover US stations (ICAO prefix "K")
    return(NULL)
  }

  # IEM rate-limits (HTTP 429) and every viewer of the deployed app shares one
  # outbound IP, so observations get the same short cache the forecasts do.
  # ASOS stations report roughly hourly, so 5 minutes costs no freshness.
  cache_key <- paste0("obs_", station_code)
  cached <- .nws_cache[[cache_key]]
  if (!is.null(cached) && as.numeric(difftime(Sys.time(), cached$time, units = "mins")) < 5) {
    return(cached$data)
  }

  tryCatch({
    # Yesterday through tomorrow in UTC, so a late local kickoff (or a station
    # that reports sparsely) still has observations in range. The dates must be
    # UTC ones: the request is in UTC, and a local Sys.Date() is a day behind UTC
    # every evening, which would end the window before the latest report.
    today_utc <- as.Date(Sys.time(), tz = "UTC")
    from <- today_utc - 1
    to   <- today_utc + 1
    resp <- GET(
      "https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py",
      query = list(
        station = station_code, data = "tmpf,sknt,drct",
        year1 = year(from), month1 = month(from), day1 = day(from),
        year2 = year(to),   month2 = month(to),   day2 = day(to),
        tz = "UTC", format = "onlycomma", latlon = "no",
        missing = "M", trace = "T", direct = "no",
        report_type = "3", report_type = "4"
      ),
      timeout(12)
    )
    stop_for_status(resp, "get ASOS observations")

    obs <- read.csv(text = content(resp, "text", encoding = "UTF-8"),
                    stringsAsFactors = FALSE, na.strings = c("M", "", "T"))
    if (nrow(obs) == 0 || !"tmpf" %in% names(obs)) return(NULL)

    obs <- obs[!is.na(obs$tmpf), , drop = FALSE]
    if (nrow(obs) == 0) return(NULL)

    # IEM stamps observations as "YYYY-MM-DD HH:MM" in UTC
    obs$valid <- ymd_hm(obs$valid, tz = "UTC", quiet = TRUE)
    latest <- obs[nrow(obs), , drop = FALSE]
    # A station that has stopped reporting would otherwise pass off yesterday's
    # temperature as "Current". ASOS reports hourly, so anything over 2 hours
    # old is treated as no observation and the forecast fallback takes over.
    age_h <- as.numeric(difftime(Sys.time(), latest$valid, units = "hours"))
    if (is.na(age_h) || age_h > 2) latest <- NULL
    .nws_cache[[cache_key]] <- list(time = Sys.time(), data = latest)
    latest
  }, error = function(e) {
    message(paste("ASOS error for station", station_code, ":", e$message))
    # Remember the failure too, or every render waits out the timeout again
    .nws_cache[[cache_key]] <- list(time = Sys.time(), data = NULL)
    return(NULL)
  })
}

# Returns the single forecast period covering `target_time`, or NULL if the
# target falls outside the forecast's range. Works on both the hourly feed
# (1-hour periods) and the daily feed (12-hour day/night periods).
find_period_for_time <- function(forecast, target_time) {
  if (is.null(forecast) || !"startTime" %in% names(forecast) ||
      !"endTime" %in% names(forecast) || nrow(forecast) == 0) return(NULL)
  hit <- forecast %>%
    mutate(.start = ymd_hms(startTime, quiet = TRUE),
           .end   = ymd_hms(endTime,   quiet = TRUE)) %>%
    filter(!is.na(.start), !is.na(.end),
           target_time >= .start, target_time < .end) %>%
    slice(1)
  if (nrow(hit) == 0) NULL else hit
}

# ---- ESPN: standings and scoreboard -----------------------------------------
# ESPN's public endpoints need no key, but their WAF answers 403 to ANY custom
# User-Agent — a plain browser string included. Only httr's default UA gets
# through, so these requests deliberately set none. Timeouts are mandatory (see
# CLAUDE.md): a stalled call here would freeze every connected user's session.

# ESPN -> this app's schedule abbreviations. Every other team already matches.
ESPN_ABBR <- c(LAR = "LA", WSH = "WAS")
to_app_abbr <- function(x) { y <- ESPN_ABBR[x]; unname(ifelse(is.na(y), x, y)) }

# A failed call is remembered this long, so an ESPN outage costs one timeout
# rather than one per table per render.
ESPN_FAILURE_TTL_MIN <- 1

.espn_get <- function(url, cache_key, ttl_min) {
  cached <- .nws_cache[[cache_key]]
  if (!is.null(cached) &&
      as.numeric(difftime(Sys.time(), cached$time, units = "mins")) <
        if (is.null(cached$data)) ESPN_FAILURE_TTL_MIN else ttl_min) {
    return(cached$data)
  }
  out <- tryCatch({
    resp <- GET(url, timeout(12))
    stop_for_status(resp, "reach ESPN")
    fromJSON(content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  }, error = function(e) {
    message("ESPN error: ", conditionMessage(e))
    NULL
  })
  .nws_cache[[cache_key]] <- list(time = Sys.time(), data = out)
  out
}

# One row per team. Seed and clinch status are ESPN's own — computed with the
# full NFL tiebreaker procedure, which a win-pct/point-diff sort cannot
# reproduce. Cached 5 minutes.
fetch_espn_standings <- function(season = 2026) {
  d <- .espn_get(
    paste0("https://site.api.espn.com/apis/v2/sports/football/nfl/standings?season=",
           season, "&level=3&seasontype=2"),  # seasontype=2: regular season only — the default mixes in preseason W-L
    paste0("espn_standings_", season), ttl_min = 5)
  if (is.null(d) || !length(d$children)) return(NULL)

  rows <- list()
  for (conf in d$children) for (div in conf$children) {
   # ESPN returns each division's entries already in standings order. That order
   # is the authority for the division view: `playoffSeed` is 0 for any team that
   # hasn't played yet, so sorting on it floats 0-0 teams above teams with wins.
   div_rank <- 0L
   for (e in div$standings$entries) {
    div_rank <- div_rank + 1L
    st   <- setNames(e$stats, vapply(e$stats, function(s) s$name, ""))
    val  <- function(n) { s <- st[[n]]; if (is.null(s$value)) NA_real_ else as.numeric(s$value) }
    disp <- function(n) { s <- st[[n]]; if (is.null(s$displayValue)) NA_character_ else s$displayValue }
    rows[[length(rows) + 1]] <- data.frame(
      Conference = conf$abbreviation,
      Division   = div$name,
      Team       = e$team$displayName,
      Abbr       = to_app_abbr(e$team$abbreviation),
      W = val("wins"), L = val("losses"), T = val("ties"),
      PCT = val("winPercent"), PF = val("pointsFor"), PA = val("pointsAgainst"),
      DIFF = val("pointDifferential"),
      Div = disp("divisionRecord"), Conf = disp("vs. Conf."),
      Home = disp("Home"), Road = disp("Road"), Streak = disp("streak"),
      Seed = val("playoffSeed"),
      DivRank = div_rank,
      Clinch = disp("clincher"),
      ClinchDesc = if (is.null(st[["clincher"]]$description)) NA_character_
                   else st[["clincher"]]$description,
      stringsAsFactors = FALSE)
   }
  }
  if (!length(rows)) return(NULL)
  bind_rows(rows) %>%
    # A seed of 0 means "not seeded yet"; push those last wherever seed is used.
    mutate(SeedSort = ifelse(is.na(Seed) | Seed < 1, 99, Seed)) %>%
    arrange(Conference, Division, DivRank)
}

# One row per game in a regular-season week: status, score, records. Cached
# 60 seconds so the in-game auto-refresh can never exceed one call a minute.
fetch_espn_scoreboard <- function(week) {
  d <- .espn_get(
    sprintf("https://site.api.espn.com/apis/site/v2/sports/football/nfl/scoreboard?week=%d&seasontype=2",
            as.integer(week)),
    paste0("espn_scoreboard_", week), ttl_min = 1)
  if (is.null(d) || !length(d$events)) return(NULL)

  bind_rows(lapply(d$events, function(ev) {
    cp   <- ev$competitions[[1]]
    side <- function(which) Filter(function(c) c$homeAway == which, cp$competitors)[[1]]
    home <- side("home"); away <- side("away")
    rec  <- function(c) if (length(c$records)) c$records[[1]]$summary else NA_character_
    type <- cp$status$type
    nets <- unlist(lapply(cp$broadcasts, function(b) b$names))
    data.frame(
      Away = to_app_abbr(away$team$abbreviation), Home = to_app_abbr(home$team$abbreviation),
      AwayScore = suppressWarnings(as.integer(away$score)),
      HomeScore = suppressWarnings(as.integer(home$score)),
      AwayRecord = rec(away), HomeRecord = rec(home),
      StatusName = type$name, StatusDetail = type$detail,
      Completed = isTRUE(type$completed),
      # "in" also covers halftime, end of quarter and delays, which have status
      # names of their own
      Live = identical(type$state, "in") || type$name == "STATUS_IN_PROGRESS",
      Cancelled = type$name %in% c("STATUS_CANCELED", "STATUS_FORFEIT"),
      Kickoff = if (is.null(ev$date)) .POSIXct(NA_real_, "UTC") else ymd_hm(ev$date, tz = "UTC", quiet = TRUE),
      TimeSet = isTRUE(cp$timeValid),
      Neutral = isTRUE(cp$neutralSite),
      Network = if (length(nets)) nets[1] else NA_character_,
      stringsAsFactors = FALSE)
  }))
}

# Every game of the season. A week whose games are all final can't change, so it
# is kept for the life of the process; only weeks still being played are asked
# for again. NULL if any week can't be had: half a season would seed wrongly.
.final_weeks <- new.env(parent = emptyenv())
fetch_season_games <- function(weeks, progress = function(f) NULL) {
  out <- list()
  for (w in weeks) {
    key <- as.character(w)
    sb <- .final_weeks[[key]]
    if (is.null(sb)) {
      sb <- fetch_espn_scoreboard(w)
      if (is.null(sb)) return(NULL)
      sb$Week <- w
      if (all(sb$Completed | sb$Cancelled)) .final_weeks[[key]] <- sb
    }
    out[[key]] <- sb
    progress(length(out) / length(weeks))
  }
  bind_rows(out)
}

# The league moves games late in the season (Saturday doubleheaders, Sunday
# night flexes, all of Week 18), and a wrong kickoff means the wrong forecast.
# This lays ESPN's times and networks over the CSV for this week and the next
# two. If ESPN is down, or hasn't set a time, the CSV row stands.
ESPN_NETWORK <- c(Fox = "FOX", `NFL Net` = "NFL Network", ABC = "ESPN")
live_schedule <- function(schedule) {
  left <- schedule$Week[schedule$game_datetime >= Sys.time() - GAME_WINDOW_SECS]
  if (!length(left)) return(schedule)
  sb <- bind_rows(lapply(intersect(min(left) + 0:2, schedule$Week), fetch_espn_scoreboard))
  if (!nrow(sb)) return(schedule)
  i <- match(paste(schedule$Away_Team, schedule$Home_Team), paste(sb$Away, sb$Home))
  use <- !is.na(i) & sb$TimeSet[i] & !is.na(sb$Kickoff[i])
  if (!any(use)) return(schedule)
  i <- i[use]
  schedule$game_datetime_et[use] <- with_tz(sb$Kickoff[i], "America/New_York")
  schedule$TimeTBD[use] <- FALSE
  net <- sb$Network[i]
  net <- ifelse(net %in% names(ESPN_NETWORK), ESPN_NETWORK[net], net)
  schedule$Network[use] <- ifelse(is.na(net), schedule$Network[use], net)
  localize_schedule(schedule)
}

# "24-17 Final", "7-3 Q2 8:41", or "" for a game that hasn't kicked off.
score_label <- function(sb_row) {
  if (is.null(sb_row) || nrow(sb_row) == 0 || sb_row$StatusName[1] == "STATUS_SCHEDULED") return("")
  paste0(sb_row$AwayScore[1], "-", sb_row$HomeScore[1], " ",
         if (isTRUE(sb_row$Completed[1])) "Final" else sb_row$StatusDetail[1])
}

# ---- Playoff scenarios: NFL tiebreakers and season simulation ----------------
# ESPN publishes seeds for the standings as they are, not for "what if", so the
# scenarios need their own seeding. This is the NFL's published tiebreaking
# procedure. It reproduces ESPN's seeds for every playoff team of 2020-2025
# (tests/playoff_tests.R). The Playoff Picture still uses ESPN's own.
#
# A season is `st`: team-by-team matrices of wins (W) and ties (T), row beating
# column, the net points (M), and points for / against. Teams are row numbers.

# Best value wins the step; NaN is a 0-for-0 record, which counts as 0.
.best <- function(v) { v[is.nan(v)] <- 0; v > max(v) - 1e-9 }

# Rank by points scored plus rank by points allowed, among `pool`; negated so
# that, like every other step, bigger is better.
.points_rank <- function(tm, st, pool) {
  r <- rank(-st$PF[pool], ties.method = "min") + rank(st$PA[pool], ties.method = "min")
  -r[match(tm, pool)]
}

.pct_vs <- function(tm, opp, st) {
  rowSums(st$P[tm, opp, drop = FALSE]) / rowSums(st$N[tm, opp, drop = FALSE])
}
# Opponents every tied club has played
.common_opp <- function(tm, st) which(colSums(st$N[tm, , drop = FALSE] > 0) == length(tm))
# Combined record of the clubs beaten (victory) or played (schedule)
.strength <- function(tm, st, played) {
  w <- if (played) st$N[tm, , drop = FALSE] else st$W[tm, , drop = FALSE]
  as.vector(w %*% st$pts) / as.vector(w %*% st$games)
}

# Runs the steps in order. When one eliminates a club, the procedure starts over
# with those left, as the rules require. A tie nothing breaks is a coin toss in
# the rules; here the first club listed gets it, so results are repeatable.
.run_steps <- function(tm, steps) {
  while (length(tm) > 1) {
    cut <- FALSE
    for (step in steps) {
      keep <- step(tm)
      if (!all(keep)) { tm <- tm[keep]; cut <- TRUE; break }
    }
    if (!cut) return(tm[1])
  }
  tm
}

break_division_tie <- function(tm, st, lg) {
  if (length(tm) == 1) return(tm)
  same_div  <- which(lg$div == lg$div[tm[1]])
  same_conf <- which(lg$conf == lg$conf[tm[1]])
  .run_steps(tm, list(
    function(x) .best(.pct_vs(x, x, st)),
    function(x) .best(.pct_vs(x, same_div, st)),
    function(x) .best(.pct_vs(x, .common_opp(x, st), st)),
    function(x) .best(.pct_vs(x, same_conf, st)),
    function(x) .best(.strength(x, st, played = FALSE)),
    function(x) .best(.strength(x, st, played = TRUE)),
    function(x) .best(.points_rank(x, st, same_conf)),
    function(x) .best(.points_rank(x, st, seq_along(lg$div))),
    function(x) .best(rowSums(st$M[x, .common_opp(x, st), drop = FALSE])),
    function(x) .best(rowSums(st$M[x, , drop = FALSE]))
  ))
}

break_wildcard_tie <- function(tm, st, lg) {
  if (length(tm) == 1) return(tm)
  # Only the best club from each division goes into a wild-card tiebreak
  dv <- lg$div[tm]
  if (anyDuplicated(dv)) {
    tm <- vapply(unique(dv), function(d) break_division_tie(tm[dv == d], st, lg), 1L)
    if (length(tm) == 1) return(tm)
  }
  same_conf <- which(lg$conf == lg$conf[tm[1]])
  .run_steps(tm, list(
    # Head-to-head: with three or more clubs, only a clean sweep counts
    function(x) {
      if (length(x) == 2) {
        if (st$N[x[1], x[2]] == 0) return(c(TRUE, TRUE))
        return(.best(.pct_vs(x, x, st)))
      }
      w <- st$W[x, x]; n <- length(x)
      beat <- w > 0 & t(w) == 0 & st$T[x, x] == 0
      swept <- rowSums(beat) == n - 1
      if (any(swept)) return(swept)
      colSums(beat) < n - 1
    },
    function(x) .best(.pct_vs(x, same_conf, st)),
    function(x) {  # common games, if every club has played at least four
      opp <- .common_opp(x, st)
      if (!length(opp) || any(rowSums(st$N[x, opp, drop = FALSE]) < 4)) return(rep(TRUE, length(x)))
      .best(.pct_vs(x, opp, st))
    },
    function(x) .best(.strength(x, st, played = FALSE)),
    function(x) .best(.strength(x, st, played = TRUE)),
    function(x) .best(.points_rank(x, st, same_conf)),
    function(x) .best(.points_rank(x, st, seq_along(lg$div))),
    function(x) .best(rowSums(st$M[x, same_conf, drop = FALSE])),
    function(x) .best(rowSums(st$M[x, , drop = FALSE]))
  ))
}

# Fill in what the tiebreakers read off the W / T matrices
finish_state <- function(st) {
  st$P <- st$W + st$T / 2
  st$N <- st$W + t(st$W) + st$T
  st$pts <- rowSums(st$P); st$games <- rowSums(st$N)
  st$pct <- ifelse(st$games > 0, st$pts / st$games, 0)
  st
}

# Seeds 1..n of one conference: division winners first, then everyone else
seed_conference <- function(st, lg, conf, n = 7L) {
  pick <- function(pool, breaker) {
    tied <- pool[st$pct[pool] > max(st$pct[pool]) - 1e-9]
    breaker(tied, st, lg)
  }
  tm <- which(lg$conf == conf)
  winners <- vapply(split(tm, lg$div[tm]), pick, 1L, breaker = break_division_tie)
  take <- function(pool, k) {
    out <- integer(0)
    while (length(out) < k && length(pool)) {
      nxt <- pick(pool, break_wildcard_tie)
      out <- c(out, nxt); pool <- pool[pool != nxt]
    }
    out
  }
  c(take(unname(winners), 4L), take(setdiff(tm, winners), n - 4L))
}

# League table (lg) + finished games -> season state. `games` has Away, Home,
# AwayScore, HomeScore.
season_state <- function(games, lg) {
  k <- length(lg$team); z <- matrix(0, k, k)
  h <- match(games$Home, lg$team); a <- match(games$Away, lg$team)
  m <- games$HomeScore - games$AwayScore
  st <- list(W = z, T = z, M = z)
  # (home, away) is unique in a season, so plain indexed assignment is safe
  put <- function(i, j, v) { x <- z; x[cbind(i, j)] <- v; x }
  st$W <- put(h, a, m > 0) + t(put(h, a, m < 0))
  tie <- put(h, a, m == 0); st$T <- tie + t(tie)
  net <- put(h, a, m); st$M <- net - t(net)
  sum_by <- function(v, i) as.vector(tapply(v, factor(i, levels = seq_len(k)), sum, default = 0))
  st$PF <- sum_by(games$HomeScore, h) + sum_by(games$AwayScore, a)
  st$PA <- sum_by(games$AwayScore, h) + sum_by(games$HomeScore, a)
  finish_state(st)
}

# Win-probability model, fitted on 2015-2025: a club is worth its season point
# margin over (games + 6), home field is worth 2 points, and results scatter
# around that by 13.25. On the 2023-2025 games it was not fitted on, a version of
# it scored a Brier of 0.214 (a coin flip is 0.250, the closing line 0.203).
SIM_HOME_EDGE <- 2
SIM_SHRINK    <- 6
SIM_SD        <- 13.25
SIM_N         <- 4000L

# Plays out `remaining` (Away, Home, Neutral, Pick = "away" / "home" / NA) n
# times on top of the finished games. Returns each conference's seeds 1-7 per
# simulated season (team row numbers) and who won each game. A picked game
# always goes to the pick; ties are not simulated.
simulate_seasons <- function(done, remaining, lg, n = SIM_N) {
  base <- season_state(done, lg)
  k <- length(lg$team); g <- nrow(remaining)
  h <- match(remaining$Home, lg$team); a <- match(remaining$Away, lg$team)
  if (g == 0) n <- 1L

  strength <- rowSums(base$M) / (base$games + SIM_SHRINK)
  edge <- strength[h] - strength[a] + ifelse(remaining$Neutral, 0, SIM_HOME_EDGE)
  margin <- matrix(round(rnorm(n * g, rep(edge, each = n), SIM_SD)), n, g)
  margin[margin == 0] <- 1
  for (j in which(!is.na(remaining$Pick))) {
    margin[, j] <- abs(margin[, j]) * if (remaining$Pick[j] == "home") 1 else -1
  }

  # Everything that is just a sum is done for all seasons at once
  side <- matrix(0, g, k)
  side[cbind(seq_len(g), h)] <- 1; side[cbind(seq_len(g), a)] <- -1
  net    <- margin %*% side
  played <- colSums(abs(side))
  ha <- (a - 1L) * k + h; ah <- (h - 1L) * k + a

  out <- list(AFC = matrix(0L, n, 7), NFC = matrix(0L, n, 7), home_win = margin > 0)
  for (i in seq_len(n)) {
    st <- base; m <- margin[i, ]; hw <- m > 0
    st$W[ha] <- st$W[ha] + hw; st$W[ah] <- st$W[ah] + !hw
    st$M[ha] <- st$M[ha] + m;  st$M[ah] <- st$M[ah] - m
    st$PF <- base$PF + 22.5 * played + net[i, ] / 2
    st$PA <- base$PA + 22.5 * played - net[i, ] / 2
    st <- finish_state(st)
    out$AFC[i, ] <- seed_conference(st, lg, "AFC")
    out$NFC[i, ] <- seed_conference(st, lg, "NFC")
  }
  out
}

# Simulations are kept by the results and picks they started from, so a visitor
# only waits when a game has gone final since the last one. The seed is fixed:
# everyone sees the same odds for the same standings.
.sim_cache <- new.env(parent = emptyenv())
SIM_CACHE_MAX <- 40
cached_simulation <- function(done, remaining, lg) {
  key <- rlang::hash(list(done, remaining[c("Away", "Home", "Neutral", "Pick")], lg))
  if (is.null(.sim_cache[[key]])) {
    # Full: drop the oldest set of picks. The no-picks run everyone sees goes last.
    keys <- ls(.sim_cache)
    if (length(keys) >= SIM_CACHE_MAX) {
      age <- vapply(keys, function(k) .sim_cache[[k]]$time + if (.sim_cache[[k]]$picks) 0 else 1e12, 0)
      rm(list = keys[which.min(age)], envir = .sim_cache)
    }
    old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
    set.seed(2026)
    .sim_cache[[key]] <- list(sim = simulate_seasons(done, remaining, lg),
                              picks = any(!is.na(remaining$Pick)), time = as.numeric(Sys.time()))
    if (!is.null(old)) assign(".Random.seed", old, globalenv())
  }
  .sim_cache[[key]]$sim
}

# Each new set of picks is 3-4 seconds of work on shinyapps.io, on the one R process every
# visitor shares, so new sets are taken at most this often across everyone.
# That leaves the process free most of the time however fast a button is hit.
PICKS_COOLDOWN_SECS <- 10
.pick_state <- new.env(parent = emptyenv())
.pick_state$last <- -Inf
claim_pick_run <- function(now = as.numeric(Sys.time())) {
  if (now - .pick_state$last < PICKS_COOLDOWN_SECS) return(FALSE)
  .pick_state$last <- now
  TRUE
}

# TRUE per simulated season: did the club (row number i) get in / win its
# division / take the top seed
sim_reached <- function(sim, lg, i, goal = c("playoffs", "division", "top")) {
  s <- sim[[lg$conf[i]]]
  s <- switch(match.arg(goal), playoffs = s, division = s[, 1:4, drop = FALSE], top = s[, 1, drop = FALSE])
  rowSums(s == i) > 0
}

# A simulation cannot prove a certainty, so all-of-them and none-of-them read as
# ">99%" and "<1%". Clinched and eliminated come from ESPN, not from here.
fmt_odds <- function(p) {
  if (length(p) != 1 || is.na(p)) return("—")
  if (p > 0.99) ">99%" else if (p < 0.01) "<1%" else paste0(round(100 * p), "%")
}

# Converts NWS compass direction string ("SW", "NNE", etc.) to degrees (0-359)
wind_dir_to_deg <- function(dir_str) {
  dirs <- c(N=0, NNE=22.5, NE=45, ENE=67.5, E=90, ESE=112.5, SE=135, SSE=157.5,
            S=180, SSW=202.5, SW=225, WSW=247.5, W=270, WNW=292.5, NW=315, NNW=337.5)
  dirs[toupper(trimws(dir_str))]
}

# Classifies wind relative to field long axis (Field_Orientation = 0-179 degrees)
get_wind_field_relationship <- function(wind_dir_str, field_orientation) {
  if (is.null(field_orientation) || is.na(field_orientation)) return(NULL)
  wind_deg <- wind_dir_to_deg(wind_dir_str)
  if (is.na(wind_deg)) return(NULL)
  # Smallest angle between wind bearing and either direction of the field axis
  diff1 <- abs(wind_deg - field_orientation) %% 360
  diff1 <- min(diff1, 360 - diff1)
  diff2 <- abs(wind_deg - (field_orientation + 180)) %% 360
  diff2 <- min(diff2, 360 - diff2)
  angle <- min(diff1, diff2)
  if (angle < 30)      list(type = "Along-Field",  desc = "Tailwind/headwind — kicks and deep passes directly affected")
  else if (angle < 60) list(type = "Diagonal",     desc = "Diagonal wind — variable impact on kicks and throws")
  else                 list(type = "Crosswind",    desc = "Crosswind — lateral push on kicks; less pass trajectory impact")
}

# 5. DEFINE USER INTERFACE ----
ui <- dashboardPage(
  # `title` here is what actually sets the browser tab; a tags$title() in the
  # body head gets overridden by dashboardPage.
  title = "NFL Gameday Weather",
  dashboardHeader(title = "NFL Stadium Weather Command Center"),
  
  dashboardSidebar(
    h4("Game Selection", style = "padding-left: 15px;"),
    
    # Selection method
    radioButtons("selection_method",
                 "View by:",
                 choices = c("Stadium" = "stadium",
                             "Week" = "week",
                             "Team" = "team",
                             "Date" = "date"),
                 selected = "stadium"),
    
    # Conditional UI based on selection method
    conditionalPanel(
      condition = "input.selection_method == 'stadium'",
      selectInput("selected_stadium",
                  "Select Stadium:",
                  choices = stadium_choices,
                  selected = next_stadium(schedule_data)),
      uiOutput("stadium_games_selector")
    ),
    
    conditionalPanel(
      condition = "input.selection_method == 'week'",
      selectInput("selected_week",
                  "Select Week:",
                  choices = unique(schedule_data$Week),
                  selected = min(schedule_data$Week)),
      uiOutput("week_games_selector")
    ),
    
    conditionalPanel(
      condition = "input.selection_method == 'team'",
      selectInput("selected_team",
                  "Select Team:",
                  choices = all_teams,
                  selected = all_teams[1]),
      uiOutput("team_games_selector")
    ),
    
    conditionalPanel(
      condition = "input.selection_method == 'date'",
      dateInput("selected_date",
                "Select Date:",
                # Open on the next date that actually has games — outside the
                # season "today" is always an empty result.
                value = next_game_date,
                min = Sys.Date(),
                max = max(as.Date(schedule_data$game_datetime))),
      uiOutput("date_games_selector")
    ),
    
    # Display selected game info
    uiOutput("selected_game_info"),

    # Manual refresh for live weather (clears the 10-min NWS cache and re-pulls)
    div(style = "padding: 5px 15px;",
        actionButton("refresh_weather", "Refresh Weather & Scores",
                     icon = icon("sync"), class = "btn-block",
                     style = "margin: 6px 0;")),
    div(style = "padding: 0 15px 5px; font-size: 0.8em; color: #aaa;",
        textOutput("weather_last_updated")),

    hr(),

    # Legend
    h4("Impact Legend", style = "padding-left: 15px;"),
    tags$div(style = "padding: 0 15px;",
             tags$p(tags$span(style = "color: #28a745; font-weight: bold;", "● GREEN:"), " Good conditions"),
             tags$p(tags$span(style = "color: #ffc107; font-weight: bold;", "● YELLOW:"), " Caution advised"),
             tags$p(tags$span(style = "color: #dc3545; font-weight: bold;", "● RED:"), " Severe impact")
    ),
    
    hr(),
    
    div(style = "padding-left: 15px; font-size: 0.9em;",
        helpText("Weather: National Weather Service"),
        helpText("Observations: Iowa Environmental Mesonet"),
        helpText("Standings & scores: ESPN"),
        br(),
        helpText("For bugs or comments:"),
        p("Rodney Cuevas"),
        p("Meteorologist"),
        p("Developer"),
        tags$a(href="mailto:RodneyJCuevas@gmail.com", "RodneyJCuevas@gmail.com")
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .info-box {
          min-height: 90px;
        }
        .weather-alert {
          padding: 15px;
          margin-bottom: 20px;
          border-radius: 5px;
          font-weight: bold;
        }
        .weather-green {
          background-color: #d4edda;
          border: 1px solid #c3e6cb;
          color: #155724;
        }
        .weather-yellow {
          background-color: #fff3cd;
          border: 1px solid #ffeeba;
          color: #856404;
        }
        .weather-red {
          background-color: #f8d7da;
          border: 1px solid #f5c6cb;
          color: #721c24;
        }
      ")),
      # DataTables inside a tab that is hidden at load render with collapsed
      # column widths / zero scroll height. When any tab becomes visible, tell
      # every DataTable to recalculate its layout so the rows show immediately.
      # The guards matter: this event also fires during page init, before DT's
      # JS has registered $.fn.dataTable. Throwing there aborts Shiny's client
      # message pipeline and every lazily-rendered output stays stuck on its
      # spinner forever.
      tags$script(HTML(
        "$(document).on('shown.bs.tab', function(e) {
           try {
             if ($.fn && $.fn.dataTable && $.fn.dataTable.tables) {
               var t = $.fn.dataTable.tables(true);
               if (t.length) $(t).DataTable().columns.adjust();
             }
           } catch (err) {
             if (window.console) console.warn('DataTable adjust skipped:', err);
           }
           // A Leaflet map built while its tab was hidden measures its container
           // as 0x0 and renders grey; invalidateSize() re-measures it.
           try {
             if (window.HTMLWidgets) {
               HTMLWidgets.findAll('.leaflet').forEach(function (w) {
                 if (w && w.getMap) { var mp = w.getMap(); if (mp) mp.invalidateSize(); }
               });
             }
           } catch (err) {
             if (window.console) console.warn('Leaflet resize skipped:', err);
           }
           window.dispatchEvent(new Event('resize'));
         });"
      ))
    ),
    
    fluidRow(
      column(12,
             h2(textOutput("stadium_city_name")),
             uiOutput("current_weather_alert")
      )
    ),
    
    fluidRow(
      # Key metrics boxes
      valueBoxOutput("temp_box"),
      valueBoxOutput("wind_box"),
      valueBoxOutput("precip_box")
    ),
    
    fluidRow(
      # Impact factors
      box(title = "Game Impact Factors",
          status = "warning",
          solidHeader = TRUE,
          width = 12,
          uiOutput("impact_factors"))
    ),
    
    tabsetPanel(id = "main_tabs", type = "tabs",
                tabPanel("7-Day Outlook",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "Extended Forecast with Game Impact Assessment",
                               status = "primary",
                               solidHeader = TRUE,
                               DT::dataTableOutput("daily_forecast_enhanced") %>% withSpinner(type = 6, color = "#004085"))
                         )
                ),
                
                tabPanel("Hourly Detail",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "Hourly Forecast (Next 24-48 Hours)",
                               status = "info",
                               solidHeader = TRUE,
                               DT::dataTableOutput("hourly_forecast_enhanced") %>% withSpinner(type = 6, color = "#004085"))
                         )
                ),
                
                tabPanel("Game Analysis",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "Selected Game Weather Analysis",
                               status = "success",
                               solidHeader = TRUE,
                               uiOutput("gameday_analysis") %>% withSpinner(type = 6, color = "#004085"))
                         )
                ),
                
                tabPanel("Week Overview",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "All Games This Week - Weather Status",
                               status = "info",
                               solidHeader = TRUE,
                               h4(textOutput("week_overview_label"), style = "margin-top: 0;"),
                               checkboxInput("hide_domes", "Hide games in domes", value = FALSE),
                               hr(),
                               DT::dataTableOutput("week_overview") %>% withSpinner(type = 6, color = "#004085"))
                         )
                ),

                tabPanel("Standings & Scores",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "Scoreboard",
                               status = "primary",
                               solidHeader = TRUE,
                               fluidRow(
                                 column(3,
                                        selectInput("scores_week", "Week:",
                                                    choices = sort(unique(schedule_data$Week)),
                                                    selected = min(schedule_data$Week))),
                                 column(9,
                                        div(style = "padding-top: 25px;",
                                            h4(textOutput("scores_caption"), style = "margin: 0;")))
                               ),
                               DT::dataTableOutput("scoreboard_table") %>% withSpinner(type = 6, color = "#004085"))
                         ),
                         fluidRow(
                           box(width = 12,
                               title = "Playoff Picture",
                               status = "success",
                               solidHeader = TRUE,
                               uiOutput("playoff_picture"))
                         ),
                         fluidRow(
                           box(width = 12,
                               title = "Standings",
                               status = "warning",
                               solidHeader = TRUE,
                               radioButtons("standings_view", NULL,
                                            choices = c("By Division" = "division",
                                                        "By Conference (wild-card race)" = "conference"),
                                            selected = "division", inline = TRUE),
                               conditionalPanel(
                                 condition = "input.standings_view == 'division'",
                                 uiOutput("division_standings")
                               ),
                               conditionalPanel(
                                 condition = "input.standings_view == 'conference'",
                                 fluidRow(
                                   column(6, h4("AFC", style = "color:#c8102e;"),
                                          DT::dataTableOutput("afc_standings")),
                                   column(6, h4("NFC", style = "color:#013369;"),
                                          DT::dataTableOutput("nfc_standings"))
                                 )
                               ))
                         )
                ),

                tabPanel("Playoff Scenarios",
                         br(),
                         fluidRow(
                           box(width = 12, title = "Playoff Odds", status = "success", solidHeader = TRUE,
                               radioButtons("scenario_conf", NULL, choices = c("AFC", "NFC"), inline = TRUE),
                               uiOutput("scenario_note"),
                               uiOutput("scenario_odds") %>% withSpinner(type = 6, color = "#004085"),
                               p(style = "color:#888; font-size:0.85em; margin-top:10px;",
                                 "Simulated, not a betting line. Each game is weighed by season point margin and home field; ",
                                 "injuries and teams resting starters are not considered, and ties are not simulated. ",
                                 "Seeding follows the NFL tiebreakers. Clinched and eliminated come from ESPN."))
                         ),
                         fluidRow(
                           box(width = 12, title = "What a Team Needs", status = "info", solidHeader = TRUE,
                               selectInput("scenario_team", "Team:", choices = NULL, width = "300px"),
                               uiOutput("scenario_team_detail"))
                         ),
                         fluidRow(
                           box(width = 12, title = "Pick the Winners", status = "warning", solidHeader = TRUE,
                               p("Choose winners, then update the odds. \"Any\" leaves a game to the simulation."),
                               uiOutput("scenario_picks"),
                               actionButton("apply_picks", "Update odds with my picks", class = "btn-primary"),
                               actionButton("clear_picks", "Clear picks"))
                         ),
                         fluidRow(
                           box(width = 12, title = "Wild Card Round", status = "primary", solidHeader = TRUE,
                               uiOutput("scenario_bracket"))
                         )
                ),

                tabPanel("Game Map",
                         br(),
                         fluidRow(
                           box(width = 12,
                               title = "Where This Week's Games Are Being Played",
                               status = "primary",
                               solidHeader = TRUE,
                               fluidRow(
                                 column(6,
                                        radioButtons("map_color_by", "Colour markers by:",
                                                     choices = c("Weather impact" = "weather",
                                                                 "Broadcast network" = "network"),
                                                     selected = "weather", inline = TRUE)),
                                 column(6,
                                        div(style = "padding-top: 25px;",
                                            textOutput("map_caption")))
                               ),
                               leaflet::leafletOutput("game_map", height = 560) %>%
                                 withSpinner(type = 6, color = "#004085"),
                               uiOutput("map_footnote"))
                         )
                )
    )
  )
)

# 6. DEFINE SERVER LOGIC ----
server <- function(input, output, session) {

  # This session's schedule, with ESPN's current kickoff times over the CSV
  schedule_data <- live_schedule(schedule_data)

  # The page's own defaults were set when the process started, which can be days
  # ago, and before the line above.
  if (next_stadium(schedule_data) != isolate(input$selected_stadium) %||% "") {
    updateSelectInput(session, "selected_stadium", selected = next_stadium(schedule_data))
  }
  upcoming <- schedule_data$game_date[schedule_data$game_datetime >= Sys.time()]
  if (length(upcoming) > 0) updateDateInput(session, "selected_date", value = min(upcoming), min = Sys.Date())

  # Manual weather refresh: clears the shared NWS cache (at most once a minute
  # across all visitors, see clear_shared_cache) and re-triggers every weather
  # reactive that takes a dependency on weather_refresh().
  weather_refresh <- reactiveVal(Sys.time())
  observeEvent(input$refresh_weather, {
    clear_shared_cache()
    weather_refresh(Sys.time())
  })

  output$weather_last_updated <- renderText({
    paste("Data updated", format(weather_refresh(), "%I:%M %p %Z"))
  })

  # Reactive to determine the current NFL week
  current_nfl_week <- reactive({
    # The week of the earliest game not yet finished. A game that kicked off
    # within GAME_WINDOW_SECS still counts, so the app doesn't jump to next
    # week the moment the week's last game (usually MNF) kicks off.
    upcoming_game <- schedule_data %>%
      filter(game_datetime >= Sys.time() - GAME_WINDOW_SECS) %>%
      arrange(game_datetime) %>%
      slice(1) # Get the very next game
    
    if (nrow(upcoming_game) > 0) {
      return(upcoming_game$Week)
    } else {
      # If the season is over, default to the last week
      return(max(schedule_data$Week))
    }
  })
  
  # Observer to set the default week to the current week on app start
  observeEvent(current_nfl_week(), {
    updateSelectInput(session, "selected_week", selected = current_nfl_week())
  }, once = TRUE) # `once = TRUE` ensures this only runs once
  
  
  # Reactive: Get current stadium info
  current_stadium_info <- reactive({
    # REQ: This is the fix.
    # This line tells the reactive to STOP and wait until selected_game() is
    # not NULL. This prevents the entire app from trying to render with
    # invalid or multiple data points at startup.
    req(selected_game())
    
    # Once we have a selected game, the logic is simple.
    game <- selected_game()
    return(list(
      Stadium = game$Stadium,
      City = game$City,
      Latitude = game$Latitude,
      Longitude = game$Longitude,
      Station_ICAO = game$Station_ICAO
    ))
  })
  
  # UI: Stadium games selector
  output$stadium_games_selector <- renderUI({
    req(input$selected_stadium)
    games <- schedule_data %>%
      filter(
        Stadium == input$selected_stadium,
        game_date >= Sys.Date() # Filter for upcoming games here
      ) %>%
      arrange(game_datetime)
    
    if (nrow(games) > 0) {
      choices <- setNames(games$game_id, games$game_label)
      selectInput("selected_stadium_game",
                  "Upcoming Games at this Stadium:", # Label changed for clarity
                  choices = choices,
                  selected = choices[1])
    } else {
      p("No upcoming games found", style = "padding: 0 15px; color: #666;")
    }
  })
  
  # UI: Week games selector
  output$week_games_selector <- renderUI({
    req(input$selected_week)
    
    # Get all games for the selected week
    games_for_week <- schedule_data %>%
      filter(Week == as.numeric(input$selected_week))
    
    # Check if the selected week is the same as the current NFL week
    is_current_week <- as.numeric(input$selected_week) == current_nfl_week()
    
    # If it IS the current week, filter out games that are already over. A game
    # still being played stays listed (the same window current_nfl_week()
    # uses), so Week mode doesn't open on an empty list during MNF.
    if (is_current_week) {
      games_to_display <- games_for_week %>%
        filter(game_datetime >= Sys.time() - GAME_WINDOW_SECS)
    } else {
      # Otherwise, show all games for the selected week (for past/future weeks).
      games_to_display <- games_for_week
    }
    
    # Arrange the final list of games by date
    games_to_display <- games_to_display %>% arrange(game_datetime)
    
    if (nrow(games_to_display) > 0) {
      choices <- setNames(games_to_display$game_id, games_to_display$game_label)
      selectInput("selected_week_game",
                  "Games This Week:",
                  choices = choices,
                  selected = choices[1])
    } else {
      # Show a helpful message if no games are left in the current week
      p("No remaining games this week.", style = "padding: 0 15px; color: #666;")
    }
  })
  
  # UI: Team games selector
  output$team_games_selector <- renderUI({
    req(input$selected_team)
    games <- schedule_data %>%
      filter(
        (Home_Team == input$selected_team | Away_Team == input$selected_team),
        game_date >= Sys.Date() # Filter for upcoming games here
      ) %>%
      arrange(game_datetime)
    
    if (nrow(games) > 0) {
      choices <- setNames(games$game_id, games$game_label)
      selectInput("selected_team_game",
                  "Upcoming Team Schedule:", # Label changed for clarity
                  choices = choices,
                  selected = choices[1])
    } else {
      p("No upcoming games found for this team.", style = "padding: 0 15px; color: #666;")
    }
  })
  
  # UI: Date games selector
  output$date_games_selector <- renderUI({
    req(input$selected_date) # <-- ADD THIS LINE
    games <- schedule_data %>%
      filter(game_date == input$selected_date) %>%
      arrange(game_datetime)
    
    if (nrow(games) > 0) {
      choices <- setNames(games$game_id, games$game_label)
      selectInput("selected_date_game",
                  "Games on this Date:",
                  choices = choices,
                  selected = choices[1])
    } else {
      p("No games on this date", style = "padding: 0 15px; color: #666;")
    }
  })
  
  # Reactive: Get selected game
  selected_game <- reactive({
    # Use a different variable name to avoid confusion with the data frame column
    selected_id <- NULL 
    
    if (input$selection_method == "stadium" && !is.null(input$selected_stadium_game)) {
      selected_id <- as.numeric(input$selected_stadium_game)
    } else if (input$selection_method == "week" && !is.null(input$selected_week_game)) {
      selected_id <- as.numeric(input$selected_week_game)
    } else if (input$selection_method == "team" && !is.null(input$selected_team_game)) {
      selected_id <- as.numeric(input$selected_team_game)
    } else if (input$selection_method == "date" && !is.null(input$selected_date_game)) {
      selected_id <- as.numeric(input$selected_date_game)
    }
    
    if (!is.null(selected_id)) {
      # Use the new variable name in the filter
      game <- schedule_data %>% filter(game_id == selected_id)
      # A picker that has been replaced by "no games" keeps its last value, so
      # check the game belongs to what is selected now. Without this the page
      # kept showing the previous stadium's game under the new one's name.
      belongs <- nrow(game) > 0 && switch(input$selection_method,
        stadium = game$Stadium[1] == input$selected_stadium,
        team    = input$selected_team %in% c(game$Home_Team[1], game$Away_Team[1]),
        week    = game$Week[1] == as.numeric(input$selected_week),
        date    = isTRUE(game$game_date[1] == input$selected_date))
      if (isTRUE(belongs)) {
        # THIS IS THE KEY FIX:
        # Ensure only the first row is ever returned. This prevents
        # multi-element vectors from being passed to the UI.
        return(game[1, ]) 
      }
    }
    return(NULL)
  })
  
  # UI: Display selected game info (with improved text color)
  output$selected_game_info <- renderUI({
    game <- selected_game()
    if (!is.null(game)) {
      div(style = "padding: 10px 15px; background: #e8f4f8; border-radius: 5px; margin: 10px 15px;",
          h5("Selected Game:", style = "margin-top: 0; color: #004085;"),
          
          p(style = "margin: 5px 0; font-weight: bold; color: #333;", 
            paste0(game$Away_Team, " @ ", game$Home_Team)),
          
          # --- THIS SECTION IS MODIFIED TO SHOW DOME/SURFACE INFO ---
          p(style = "margin: 5px 0; color: #333;", 
            paste0("Week ", game$Week, " • ", 
                   if(game$Dome) paste(game$Stadium, "(Dome)") else game$Stadium
            )),
          p(style = "margin: 5px 0; font-size: 0.9em; color: #333;",
            paste("Surface:", game$Surface)),
          # --- END MODIFICATION ---
          
          p(style = "margin: 5px 0; color: #333;",
            kickoff_text(game))
      )
    }
  })
  
  # Reactive: Get REAL-TIME current conditions using riem
  current_conditions <- reactive({
    weather_refresh()  # re-fetch when the user clicks Refresh Weather Data
    game <- selected_game()
    req(game)
    if (isTRUE(game$Dome)) return(NULL)
    req(game$Station_ICAO)
    get_current_observations(game$Station_ICAO)
  })

  # Reactive: Daily forecast (skipped for dome games)
  daily_forecast <- reactive({
    weather_refresh()  # re-fetch when the user clicks Refresh Weather Data
    game <- selected_game()
    req(game)
    if (isTRUE(game$Dome)) return(NULL)
    stadium <- current_stadium_info()
    get_nws_forecast(stadium$Latitude, stadium$Longitude, hourly = FALSE,
                     station = stadium$Station_ICAO)
  })

  # Reactive: Hourly forecast (skipped for dome games)
  hourly_forecast <- reactive({
    weather_refresh()  # re-fetch when the user clicks Refresh Weather Data
    game <- selected_game()
    req(game)
    if (isTRUE(game$Dome)) return(NULL)
    stadium <- current_stadium_info()
    get_nws_forecast(stadium$Latitude, stadium$Longitude, hourly = TRUE,
                     station = stadium$Station_ICAO)
  })
  
  # Reactive: the forecast period that actually covers kickoff, or NULL when the
  # game is past / beyond the forecast horizon. Hourly is preferred (1-hour
  # resolution, ~6 days out); the 12-hour daily periods extend the reach.
  kickoff_forecast <- reactive({
    game <- selected_game()
    req(game)
    if (isTRUE(game$Dome)) return(NULL)
    kick <- game$game_datetime

    hit <- find_period_for_time(hourly_forecast(), kick)
    if (!is.null(hit)) return(list(period = hit, resolution = "hourly"))

    hit <- find_period_for_time(daily_forecast(), kick)
    if (!is.null(hit)) return(list(period = hit, resolution = "daily"))

    NULL
  })

  # Single source of truth for the headline alert + value boxes. This app is
  # about GAME weather, so kickoff conditions win whenever the game is inside
  # the forecast horizon; live conditions at the venue are the labeled fallback
  # for games still weeks out.
  display_conditions <- reactive({
    game <- selected_game()
    req(game)
    if (isTRUE(game$Dome)) return(NULL)

    kf <- kickoff_forecast()
    if (!is.null(kf)) {
      p <- kf$period
      return(list(
        scope      = "kickoff",
        prefix     = "Kickoff",
        temp       = p$temperature[1],
        wind       = p$windSpeed[1],
        wind_dir   = p$windDirection[1],
        precip     = p$probabilityOfPrecipitation.value[1],
        conditions = p$shortForecast[1],
        feels_like = feels_like_f(
          p$temperature[1], parse_wind_mph(p$windSpeed[1]),
          if ("relativeHumidity.value" %in% names(p)) p$relativeHumidity.value[1] else NA),
        resolution = kf$resolution
      ))
    }

    forecast <- daily_forecast()
    has_fc   <- "temperature" %in% names(forecast) && nrow(forecast) > 0
    obs      <- current_conditions()
    has_obs  <- !is.null(obs) && "tmpf" %in% names(obs) && !is.na(obs$tmpf)
    if (!has_fc && !has_obs) return(NULL)

    list(
      scope      = "current",
      prefix     = "Current",
      temp       = if (has_obs) obs$tmpf else forecast$temperature[1],
      wind       = if (has_obs && !is.na(obs$sknt)) paste(round(obs$sknt * 1.15078), "mph")
                   else if (has_fc) forecast$windSpeed[1] else "N/A",
      wind_dir   = if (has_obs && !is.na(obs$sknt)) "" else if (has_fc) forecast$windDirection[1] else "",
      precip     = if (has_fc) forecast$probabilityOfPrecipitation.value[1] else NA,
      conditions = if (has_fc) forecast$shortForecast[1] else NA_character_,
      station    = if (has_obs) obs$station else NA_character_,
      obs_time   = if (has_obs) obs$valid else NULL
    )
  })

  # Output: Stadium and city name
  output$stadium_city_name <- renderText({
    stadium <- current_stadium_info()
    paste(stadium$Stadium, "-", stadium$City)
  })
  
  # Output: Current weather alert (with LOCAL observation time)
  output$current_weather_alert <- renderUI({
    game <- selected_game()
    if (is.null(game)) {
      # Nothing left to show for this choice: say so instead of a blank page
      left <- schedule_data[schedule_data$game_date >= Sys.Date(), ]
      none <- switch(input$selection_method,
        stadium = !input$selected_stadium %in% left$Stadium,
        team    = !input$selected_team %in% c(left$Home_Team, left$Away_Team),
        date    = !isTRUE(input$selected_date %in% schedule_data$game_date), FALSE)
      req(none)
      return(div(class = "alert alert-info",
                 if (nrow(left) == 0) "The regular season is over. Standings and playoff seeds are in the tabs below."
                 else "No upcoming games for this selection. Pick another stadium, team or date on the left."))
    }

    if (isTRUE(game$Dome)) {
      return(div(class = "weather-alert weather-green",
                 h3("\U0001f3df️ Controlled Environment"),
                 p("This game is played in a dome or fully enclosed stadium."),
                 p("Weather conditions have no impact on game play.")))
    }

    dc <- display_conditions()
    if (is.null(dc)) return(NULL)

    fl <- if (is.null(dc$feels_like)) NA else dc$feels_like
    index <- calculate_weather_index(dc$temp, dc$wind, dc$precip, dc$conditions, feels_like = fl)
    alert_class <- weather_alert_class(index$status)

    if (identical(dc$scope, "kickoff")) {
      return(div(class = paste("weather-alert", alert_class),
                 h3(paste(index$icon, "Kickoff Forecast:", index$level)),
                 p(index$description),
                 p(strong("Conditions:"), dc$conditions),
                 if (!is.na(fl) && abs(fl - dc$temp) >= 2)
                   p(strong("Feels like:"), paste0(fl, "°F"),
                     span(style = "color:#666;", if (fl < dc$temp) " (wind chill)" else " (heat index)")),
                 p(strong("Kickoff:"),
                   kickoff_text(game, "%a %b %d", ", "))))
    }

    # No kickoff forecast available — say why rather than passing off today's
    # weather at the venue as if it were the game's.
    days_out <- as.numeric(difftime(game$game_datetime, Sys.time(), units = "days"))
    note <- if (days_out < 0) {
      "This game has already kicked off or been played — showing conditions at the venue now."
    } else {
      paste0("Kickoff is about ", max(1, round(days_out)),
             " days out, beyond the NWS forecast range. Showing conditions at the venue now — ",
             "check back within a week of the game for a kickoff forecast.")
    }

    div(class = paste("weather-alert", alert_class),
        h3(paste(index$icon, "Current Conditions at Venue:", index$level)),
        p(note),
        if (!is.na(dc$station)) p(strong("Source Station:"), dc$station),
        if (!is.null(dc$obs_time))
          p(strong("Observation Time:"),
            format(with_tz(dc$obs_time, tzone = game$TimeZone), "%a %b %d, %I:%M %p %Z"))
    )
  })
  
  # Output: Temperature box (now using REAL-TIME data with a forecast fallback)
  output$temp_box <- renderValueBox({
    game <- selected_game()
    if (!is.null(game) && isTRUE(game$Dome)) {
      return(valueBox("Indoor", "Dome Stadium", icon = icon("building"), color = "purple"))
    }
    dc <- display_conditions()
    if (is.null(dc) || is.na(dc$temp)) {
      return(valueBox("N/A", "Temperature", icon = icon("thermometer-half")))
    }
    temp <- dc$temp
    color <- if (temp < 32 || temp > 85) "red" else if (temp < 40 || temp > 75) "yellow" else "green"
    fl <- if (is.null(dc$feels_like)) NA else dc$feels_like
    subtitle <- paste(dc$prefix, "Temperature")
    if (!is.na(fl) && abs(fl - temp) >= 2) subtitle <- paste0(subtitle, " · feels like ", fl, "°F")
    valueBox(
      paste0(temp, "°F"),
      subtitle,
      icon = icon("thermometer-half"),
      color = color
    )
  })
  
  # Output: Wind box (now using REAL-TIME data)
  output$wind_box <- renderValueBox({
    game <- selected_game()
    if (!is.null(game) && isTRUE(game$Dome)) {
      return(valueBox("N/A", "Dome Stadium", icon = icon("wind"), color = "purple"))
    }
    dc <- display_conditions()
    if (is.null(dc) || identical(dc$wind, "N/A")) {
      return(valueBox("N/A", "Wind", icon = icon("wind")))
    }
    wind_mph_num <- parse_wind_mph(dc$wind)
    color <- if (wind_mph_num >= 20) "red" else if (wind_mph_num >= 15) "yellow" else "green"

    valueBox(
      trimws(paste(dc$wind, dc$wind_dir)),
      paste(dc$prefix, "Wind"),
      icon = icon("wind"),
      color = color
    )
  })
  
  # Output: Precipitation box
  output$precip_box <- renderValueBox({
    game <- selected_game()
    if (!is.null(game) && isTRUE(game$Dome)) {
      return(valueBox("N/A", "Dome Stadium", icon = icon("cloud-rain"), color = "purple"))
    }
    dc <- display_conditions()
    if (is.null(dc)) {
      return(valueBox("N/A", "Precipitation Chance", icon = icon("cloud-rain")))
    }
    precip_val <- ifelse(is.na(dc$precip), 0, dc$precip)
    color <- if (precip_val >= 70) "red" else if (precip_val >= 50) "yellow" else "green"

    valueBox(
      paste0(precip_val, "%"),
      paste(dc$prefix, "Precip Chance"),
      icon = icon("cloud-rain"),
      color = color
    )
  })
  
  # Output: Impact factors
  output$impact_factors <- renderUI({
    game <- selected_game()
    if (!is.null(game) && isTRUE(game$Dome)) {
      return(p("No weather impact factors — this game is played in a controlled indoor environment.",
               style = "color: #6f42c1; font-weight: bold;"))
    }
    dc <- display_conditions()
    if (is.null(dc)) return(NULL)

    factors <- get_impact_factors(dc$temp, dc$wind, dc$precip, dc$conditions,
                                  feels_like = dc$feels_like)

    scope_note <- if (identical(dc$scope, "kickoff")) {
      "Based on the forecast period covering kickoff."
    } else {
      "Based on conditions at the venue now — kickoff is outside the forecast range."
    }

    tagList(
      p(em(scope_note), style = "color: #666; font-size: 0.9em; margin-bottom: 10px;"),
      if (length(factors) > 0) {
        tags$ul(
          lapply(names(factors), function(name) {
            tags$li(strong(paste0(toupper(substring(name, 1, 1)), substring(name, 2), ":")),
                    factors[[name]])
          })
        )
      } else {
        p("No significant weather factors detected for game impact.",
          style = "color: green; font-weight: bold;")
      }
    )
  })
  
  # Output: Enhanced daily forecast table
  output$daily_forecast_enhanced <- DT::renderDataTable({
    game <- selected_game()
    if (!is.null(game) && isTRUE(game$Dome)) {
      return(DT::datatable(data.frame(Note = "Indoor / dome stadium — weather forecast does not apply."),
                           options = list(dom = "t"), rownames = FALSE, colnames = ""))
    }
    forecast <- daily_forecast()
    if ("name" %in% names(forecast)) {
      enhanced_forecast <- forecast %>%
        mutate(.feels = period_feels_like(pick(everything()))) %>%
        rowwise() %>%
        mutate(
          weather_index = list(calculate_weather_index(
            temperature,
            windSpeed,
            probabilityOfPrecipitation.value,
            shortForecast,
            feels_like = .feels
          )),
          Status = weather_index$status,
          Impact = weather_index$level
        ) %>%
        ungroup() %>%
        select(
          Period = name,
          Status,
          Impact,
          Temp = temperature,
          `Precip %` = probabilityOfPrecipitation.value,
          Wind = windSpeed,
          Conditions = shortForecast
        ) %>%
        mutate(
          `Precip %` = ifelse(is.na(`Precip %`), 0, `Precip %`),
          Status = status_badge(Status)
        )
      
      DT::datatable(enhanced_forecast,
                    escape = -2,  # only the Status badge (col 2) carries HTML; NWS text stays escaped
                    options = list(
                      pageLength = 7,
                      dom = 't',
                      ordering = FALSE
                    ),
                    rownames = FALSE) %>%
        DT::formatStyle(
          'Impact',
          backgroundColor = DT::styleEqual(
            c('Good Conditions', 'Moderate Impact', 'Severe Impact'),
            c('#d4edda', '#fff3cd', '#f8d7da')
          )
        )
    } else {
      DT::datatable(forecast)
    }
  }, server = FALSE)
  
  # Output: Enhanced hourly forecast table
  output$hourly_forecast_enhanced <- DT::renderDataTable({
    input$main_tabs  # re-render when this tab is opened so the DataTable draws in a visible container
    # Requirement: Get the selected game to access its specific timezone
    game <- selected_game()
    req(game) # Ensure a game is selected before proceeding
    if (isTRUE(game$Dome)) {
      return(DT::datatable(data.frame(Note = "Indoor / dome stadium — no hourly forecast."),
                           options = list(dom = "t"), rownames = FALSE, colnames = ""))
    }
    stadium_tz <- game$TimeZone
    
    forecast <- hourly_forecast()
    if ("startTime" %in% names(forecast)) {
      enhanced_hourly <- forecast %>%
        head(48) %>%
        mutate(
          # --- THIS IS THE FIX ---
          # Step 1: Parse the full date-time string from the API.
          # lubridate correctly interprets the offset (e.g., -05:00) and stores it as a UTC instant.
          datetime_utc = ymd_hms(startTime),
          
          # Step 2: Convert that UTC instant to the stadium's actual local timezone.
          datetime_local = with_tz(datetime_utc, tzone = stadium_tz),
          
          # Step 3: Format the CORRECTED local time for display in the table.
          Time = format(datetime_local, "%a %I:%M %p"),
          .feels = period_feels_like(pick(everything()))
        ) %>%
        rowwise() %>%
        mutate(
          weather_index = list(calculate_weather_index(
            temperature,
            windSpeed,
            probabilityOfPrecipitation.value,
            shortForecast,
            feels_like = .feels
          )),
          Status = weather_index$status
        ) %>%
        ungroup() %>%
        select(
          Time, # Use the new, correctly formatted Time column
          Status,
          Temp = temperature,
          `Precip %` = probabilityOfPrecipitation.value,
          Wind = windSpeed,
          Conditions = shortForecast
        ) %>%
        mutate(
          `Precip %` = ifelse(is.na(`Precip %`), 0, `Precip %`),
          Status = status_badge(Status)
        )
      
      DT::datatable(enhanced_hourly,
                    escape = -2,  # only the Status badge (col 2) carries HTML; NWS text stays escaped
                    options = list(
                      pageLength = 12,
                      lengthMenu = c(12, 24, 48)
                    ),
                    rownames = FALSE)
    } else {
      DT::datatable(forecast)
    }
  }, server = FALSE)
  
  # Output: Game day specific analysis
  output$gameday_analysis <- renderUI({
    game <- selected_game()
    
    if (is.null(game)) {
      return(div(
        class = "alert alert-info",
        "Please select a game to view detailed weather analysis."
      ))
    }
    
    forecast <- hourly_forecast()
    
    # Game header
    game_header <- div(
      style = "background: #004085; color: white; padding: 15px; border-radius: 5px; margin-bottom: 20px;",
      h3(style = "margin: 0;", 
         paste(game$Away_Team, "@", game$Home_Team)),
      p(style = "margin: 5px 0 0 0;", 
        "Week ", game$Week, " • ", game$Stadium, ", ", game$City),
      p(style = "margin: 5px 0 0 0; font-size: 0.9em;",
        em("Kickoff: ", kickoff_text(game)))
    )
    
    if (isTRUE(game$Dome)) {
      return(tagList(
        game_header,
        div(class = "weather-alert weather-green",
            h4("\U0001f3df️ Controlled Environment"),
            p("This game is played in a dome or fully enclosed stadium."),
            p("No weather analysis available — conditions have no impact on game play."))
      ))
    }

    if (!"startTime" %in% names(forecast)) {
      return(tagList(
        game_header,
        div(class = "alert alert-warning",
            "Hourly forecast data not available. See the 7-Day Outlook tab for this venue.")
      ))
    }
    
    # Find forecasts around game time
    game_window <- forecast %>%
      mutate(
        datetime = ymd_hms(startTime),
        hours_from_kickoff = as.numeric(difftime(datetime, game$game_datetime, units = "hours"))
      ) %>%
      filter(hours_from_kickoff >= -3 & hours_from_kickoff <= 4)
    
    if (nrow(game_window) == 0) {
      return(tagList(
        game_header,
        div(class = "alert alert-warning",
            "Game time is beyond available hourly forecast range. Please check closer to game day.")
      ))
    }
    
    sections <- list(game_header)
    
    # Pre-game conditions
    pregame <- game_window %>% filter(hours_from_kickoff >= -3 & hours_from_kickoff < 0)
    if (nrow(pregame) > 0) {
      avg_temp <- safe_mean(pregame$temperature)
      max_precip <- safe_max(pregame$probabilityOfPrecipitation.value)

      sections$pregame <- div(
        style = "background: #f8f9fa; padding: 15px; margin-bottom: 15px; border-radius: 5px;",
        h4("Pre-Game Conditions (Gates Open to Kickoff)"),
        p(strong("Average Temperature:"), if (is.na(avg_temp)) "N/A" else paste0(round(avg_temp), "°F")),
        p(strong("Max Precipitation Chance:"), if (is.na(max_precip)) "N/A" else paste0(max_precip, "%")),
        p(strong("Conditions:"), paste(unique(pregame$shortForecast), collapse = ", "))
      )
    }
    
    # Kickoff conditions
    kickoff <- game_window %>% 
      filter(abs(hours_from_kickoff) == min(abs(game_window$hours_from_kickoff))) %>% 
      slice(1)
    
    if (nrow(kickoff) > 0) {
      kick_feels <- feels_like_f(
        kickoff$temperature, parse_wind_mph(kickoff$windSpeed),
        if ("relativeHumidity.value" %in% names(kickoff)) kickoff$relativeHumidity.value else NA)
      index <- calculate_weather_index(
        kickoff$temperature,
        kickoff$windSpeed,
        kickoff$probabilityOfPrecipitation.value,
        kickoff$shortForecast,
        feels_like = kick_feels
      )
      
      # Calculate all gameplay scores
      k_score <- calculate_kicking_score(kickoff$windSpeed, kickoff$probabilityOfPrecipitation.value, kickoff$shortForecast)
      p_score <- calculate_passing_score(kickoff$temperature, kickoff$windSpeed, kickoff$probabilityOfPrecipitation.value, kickoff$shortForecast)
      r_score <- calculate_rushing_score(kickoff$temperature, kickoff$probabilityOfPrecipitation.value, kickoff$shortForecast)

      # Wind vs. field orientation (only shown when Field_Orientation column exists)
      field_ori <- if ("Field_Orientation" %in% names(game)) game$Field_Orientation else NA
      wind_rel  <- get_wind_field_relationship(kickoff$windDirection, field_ori)

      sections$kickoff <- div(
        style = paste0("background: #f8f9fa; padding: 15px; margin-bottom: 15px; border-radius: 5px; border-left: 4px solid ", index$color, ";"),
        h4("Kickoff Conditions"),
        p(strong("Status:"),
          span(paste(index$icon, index$level),
               style = paste0("color: ", index$color, "; font-weight: bold;"))),
        p(strong("Temperature:"), paste0(kickoff$temperature, "°F"),
          if (!is.na(kick_feels) && abs(kick_feels - kickoff$temperature) >= 2)
            span(style = "color:#666;", paste0(" (feels like ", kick_feels, "°F)"))),
        p(strong("Wind:"), paste(kickoff$windSpeed, "from the", kickoff$windDirection)),
        if (!is.null(wind_rel)) p(strong("Wind Angle:"),
                                  span(wind_rel$type, style = "font-weight: bold;"),
                                  paste0(" — ", wind_rel$desc)),
        p(strong("Precipitation:"), if (is.na(kickoff$probabilityOfPrecipitation.value)) "N/A" else paste0(kickoff$probabilityOfPrecipitation.value, "%")),
        p(strong("Conditions:"), kickoff$shortForecast),

        hr(),
        fluidRow(
          column(4, style = "border-right: 1px solid #ddd;",
                 h5("Kicking Score", style = "text-align: center;"),
                 h3(style = paste0("text-align: center; color: ", if (k_score$score < 5) "red" else if (k_score$score < 8) "orange" else "green", ";"),
                    paste0(k_score$score, "/10")),
                 p(style = "text-align: center; font-style: italic;", k_score$issues)
          ),
          column(4, style = "border-right: 1px solid #ddd;",
                 h5("Passing Score", style = "text-align: center;"),
                 h3(style = paste0("text-align: center; color: ", if (p_score$score < 5) "red" else if (p_score$score < 8) "orange" else "green", ";"),
                    paste0(p_score$score, "/10")),
                 p(style = "text-align: center; font-style: italic;", p_score$issues)
          ),
          column(4,
                 h5("Rush Advantage", style = "text-align: center;"),
                 h3(style = paste0("text-align: center; color: ", if (r_score$score >= 7) "red" else if (r_score$score >= 4) "orange" else "green", ";"),
                    paste0(r_score$score, "/10")),
                 p(style = "text-align: center; font-style: italic;", r_score$issues)
          )
        )
      )
    }
    
    # Game time conditions
    gametime <- game_window %>% filter(hours_from_kickoff >= 0 & hours_from_kickoff <= 4)
    if (nrow(gametime) > 0) {
      worst_index <- "GREEN"
      worst_factors <- list()
      game_feels <- period_feels_like(gametime)

      for (i in 1:nrow(gametime)) {
        idx <- calculate_weather_index(
          gametime$temperature[i],
          gametime$windSpeed[i],
          gametime$probabilityOfPrecipitation.value[i],
          gametime$shortForecast[i],
          feels_like = game_feels[i]
        )
        if (idx$status == "RED" || (idx$status == "YELLOW" && worst_index == "GREEN")) {
          worst_index <- idx$status
          worst_factors <- get_impact_factors(
            gametime$temperature[i],
            gametime$windSpeed[i],
            gametime$probabilityOfPrecipitation.value[i],
            gametime$shortForecast[i],
            feels_like = game_feels[i]
          )
        }
      }
      
      sections$gametime <- div(
        style = "background: #f8f9fa; padding: 15px; margin-bottom: 15px; border-radius: 5px;",
        h4("During Game (Through Final Whistle)"),
        p(strong("Temperature Range:"),
          paste0(safe_min(gametime$temperature), "°F - ", safe_max(gametime$temperature), "°F")),
        p(strong("Max Wind:"),
          gametime$windSpeed[which.max(sapply(gametime$windSpeed, parse_wind_mph))]),
        p(strong("Max Precipitation Chance:"),
          {mp <- safe_max(gametime$probabilityOfPrecipitation.value); if (is.na(mp)) "N/A" else paste0(mp, "%")}),
        if (length(worst_factors) > 0) {
          div(
            h5("Critical Factors:", style = "color: #dc3545;"),
            tags$ul(
              lapply(worst_factors, function(f) tags$li(f))
            )
          )
        }
      )
    }
    
    tagList(sections)
  })
  
  # Reactive: fetch weather for all games in the selected week (memoized on week only)
  # Which week the overview tab describes. In Week mode that's the sidebar
  # dropdown; in Stadium/Team/Date mode it follows the game you actually have
  # selected, so the tab can't silently show a different week than the rest of
  # the dashboard.
  overview_week <- reactive({
    if (identical(input$selection_method, "week")) {
      req(input$selected_week)
      as.numeric(input$selected_week)
    } else {
      game <- selected_game()
      req(game)
      as.numeric(game$Week)
    }
  })

  output$week_overview_label <- renderText({
    paste("Week", overview_week())
  })

  # Weather for every game in a given week. Shared by the Week Overview (which
  # follows the selected game) and the Game Map (which follows the Scoreboard's
  # week), so it takes the week as an argument rather than reading one reactive.
  week_weather_for <- function(sel_week) {
    weather_refresh()  # re-fetch when the user clicks Refresh Weather Data

    week_games <- schedule_data %>%
      filter(Week == sel_week)

    if (nrow(week_games) == 0) return(NULL)

    week_games %>%
      rowwise() %>%
      mutate(
        is_in_forecast_window = game_date >= Sys.Date() &&
          game_date <= (Sys.Date() + 7),

        forecast_data = if (Dome) {
          list(NULL)
        } else if (is_in_forecast_window) {
          list(get_nws_forecast(Latitude, Longitude, hourly = FALSE, station = Station_ICAO))
        } else {
          list(NULL)
        },

        game_period = if (!is.null(forecast_data) && "startTime" %in% names(forecast_data) && nrow(forecast_data) > 0) {
          game_time_utc <- with_tz(game_datetime, "UTC")
          matching_period <- forecast_data %>%
            mutate(
              start_time_utc = ymd_hms(startTime),
              end_time_utc = ymd_hms(endTime)
            ) %>%
            filter(game_time_utc >= start_time_utc & game_time_utc < end_time_utc) %>%
            slice(1)
          if (nrow(matching_period) > 0) {
            list(matching_period)
          } else if (game_time_utc <= Sys.time() && game_time_utc > Sys.time() - GAME_WINDOW_SECS) {
            # Game under way: kickoff is before the first period, and the
            # current period is the honest answer.
            list(slice(forecast_data, 1))
          } else {
            # Kickoff is beyond the forecast (NWS's 14 periods end on day 7 at
            # 6 AM/PM). Say so rather than rate next week's game on today's sky.
            list(NULL)
          }
        } else {
          list(NULL)
        },

        current_temp = if (!is.null(game_period)) game_period$temperature[1] else NA,
        current_wind = if (!is.null(game_period)) game_period$windSpeed[1] else "N/A",
        current_precip = if (!is.null(game_period)) game_period$probabilityOfPrecipitation.value[1] else NA,
        current_conditions = if (!is.null(game_period)) game_period$shortForecast[1] else "Forecast Unavailable",
        current_feels = if (!is.null(game_period)) period_feels_like(game_period)[1] else NA_real_,

        weather_index = if (Dome) {
          list(list(status = "DOME"))
        } else if (!is.null(game_period)) {
          list(calculate_weather_index(current_temp, current_wind, current_precip, current_conditions,
                                       feels_like = current_feels))
        } else {
          list(list(status = "TBD"))
        },
        Status = weather_index$status
      ) %>%
      ungroup()
  }

  week_weather_data <- reactive({ week_weather_for(overview_week()) })
  map_weather_data  <- reactive({ req(input$scores_week)
                                  week_weather_for(as.numeric(input$scores_week)) })

  # Output: Week overview table (toggles dome filter without re-fetching weather)
  output$week_overview <- DT::renderDataTable({
    # This table fetches a forecast for every stadium playing that week (up to 16
    # sequential NWS round trips). Gate it on the tab actually being open so a
    # page load never pays that cost, and so the fetch re-runs in a visible
    # container once the user gets here.
    req(identical(input$main_tabs, "Week Overview"))
    week_data <- week_weather_data()
    if (is.null(week_data)) return(DT::datatable(data.frame(Message = "No games found for this week")))

    display_data <- if (input$hide_domes) {
      week_data %>% filter(Dome == FALSE)
    } else {
      week_data
    }

    if (nrow(display_data) > 0) {
      # Once a game kicks off, ESPN's score/status lands beside its weather row
      sb <- overview_scores()
      score_for <- function(away, home) {
        if (is.null(sb)) return("")
        score_label(sb[sb$Away == away & sb$Home == home, , drop = FALSE])
      }
      week_weather <- display_data %>%
        mutate(Score = unname(mapply(score_for, Away_Team, Home_Team))) %>%
        select(
          Matchup = game_label,
          Stadium,
          City,
          Status,
          Score,
          `Temp (°F)` = current_temp,
          Wind = current_wind,
          `Precip %` = current_precip
        ) %>%
        mutate(
          `Temp (°F)` = ifelse(is.na(`Temp (°F)`), "N/A", `Temp (°F)`),
          `Precip %` = ifelse(is.na(`Precip %`), "N/A", `Precip %`),
          Status = status_badge(Status)
        )

      DT::datatable(week_weather,
                    escape = -4,  # only the Status badge (col 4) carries HTML; everything else stays escaped
                    options = list(
                      pageLength = 16,
                      lengthMenu = c(16, 32)
                    ),
                    rownames = FALSE)
    } else {
      DT::datatable(data.frame(Message = "No outdoor games for this week"))
    }
  }, server = FALSE)

  # ---- Standings & Scores ---------------------------------------------------
  # Scoreboard for the week the dashboard is showing. While that tab is open AND
  # a game is in progress, re-poll every ~65s (the fetch is cached 60s, so this
  # can't exceed one ESPN call a minute). A scheduled or finished slate doesn't
  # change, so otherwise there is no polling at all.
  # The Scoreboard has its OWN week, defaulting to the week actually being
  # played. It must not inherit overview_week(): that follows the selected game,
  # so browsing a future home game on a Sunday would hide the live slate.
  observeEvent(current_nfl_week(), {
    updateSelectInput(session, "scores_week", selected = current_nfl_week())
  }, once = TRUE)

  scoreboard_data <- reactive({
    weather_refresh()
    req(input$scores_week)
    sb <- fetch_espn_scoreboard(as.numeric(input$scores_week))
    if (identical(input$main_tabs, "Standings & Scores") &&
        !is.null(sb) && any(sb$Live)) {
      invalidateLater(65000, session)
    }
    sb
  })

  # Scores for the week the weather views are showing (Week Overview, Game Map),
  # which follows the selected game and is often a different week.
  overview_scores <- reactive({
    weather_refresh()
    sb <- fetch_espn_scoreboard(overview_week())
    if (!is.null(sb) && any(sb$Live)) {
      invalidateLater(65000, session)
    }
    sb
  })

  standings_data <- reactive({
    weather_refresh()
    req(identical(input$main_tabs, "Standings & Scores"))
    fetch_espn_standings(2026)
  })

  output$scores_caption <- renderText({
    req(input$scores_week)
    wk <- as.numeric(input$scores_week)
    sb <- scoreboard_data()
    if (is.null(sb)) return(paste("Week", wk))
    live <- sum(sb$Live)
    done <- sum(sb$Completed)
    paste0("Week ", wk, " — ", done, " final · ", live, " in progress · ",
           nrow(sb) - done - live, " upcoming",
           if (live > 0) "   (auto-refreshing every minute)" else "")
  })

  output$scoreboard_table <- DT::renderDataTable({
    req(identical(input$main_tabs, "Standings & Scores"))
    sb <- scoreboard_data()
    if (is.null(sb)) {
      return(DT::datatable(data.frame(Note = "Scores unavailable — ESPN did not respond."),
                           options = list(dom = "t"), rownames = FALSE, colnames = ""))
    }
    sb %>%
      mutate(
        Matchup = paste0(Away, " @ ", Home),
        Score   = vapply(seq_len(n()), function(i) score_label(sb[i, , drop = FALSE]), ""),
        Status  = ifelse(Completed, "Final",
                    ifelse(Live, paste("LIVE —", StatusDetail), StatusDetail)),
        Records = paste0(Away, " ", AwayRecord, "  ·  ", Home, " ", HomeRecord)
      ) %>%
      select(Matchup, Status, Score, Records) %>%
      DT::datatable(options = list(pageLength = 16, dom = "t", ordering = FALSE), rownames = FALSE) %>%
      DT::formatStyle("Status", fontWeight = DT::styleEqual("Final", "bold"))
  }, server = FALSE)

  standings_table <- function(conf_abbr) {
    DT::renderDataTable({
      req(identical(input$main_tabs, "Standings & Scores"))
      d <- standings_data()
      if (is.null(d)) {
        return(DT::datatable(data.frame(Note = "Standings unavailable — ESPN did not respond."),
                             options = list(dom = "t"), rownames = FALSE, colnames = ""))
      }
      d %>%
        filter(Conference == conf_abbr) %>%
        arrange(SeedSort, DivRank) %>%
        mutate(
          Seed   = ifelse(!is.na(Seed) & Seed >= 1 & Seed <= 7, paste0("#", Seed), ""),  # ESPN reports 0 before any games
          Clinch = ifelse(is.na(Clinch), "", Clinch),
          PCT    = sprintf("%.3f", PCT)
        ) %>%
        select(Division, Seed, Team, W, L, T, PCT, PF, PA, DIFF,
               Div, Conf, Home, Road, Streak, Clinch) %>%
        DT::datatable(options = list(pageLength = 16, dom = "t", ordering = FALSE, scrollX = TRUE),
                      rownames = FALSE) %>%
        DT::formatStyle("DIFF", color = DT::styleInterval(c(-1, 0), c("#dc3545", "#333", "#28a745")))
    }, server = FALSE)
  }
  output$afc_standings <- standings_table("AFC")
  output$nfc_standings <- standings_table("NFC")

  # Seeds 1-7 per conference straight from ESPN's playoffSeed, which applies the
  # full NFL tiebreaker procedure. Clinch codes appear as the season plays out.
  output$playoff_picture <- renderUI({
    req(identical(input$main_tabs, "Standings & Scores"))
    d <- standings_data()
    if (is.null(d)) return(NULL)
    if (all(d$W + d$L + d$T == 0, na.rm = TRUE)) {
      return(p(em("Seeds appear once games have been played. ESPN ranks teams with the ",
                  "full NFL tiebreaker procedure, so this stays accurate through Week 18."),
               style = "color: #666;"))
    }

    seed_list <- function(conf_abbr, color) {
      s <- d %>% filter(Conference == conf_abbr, !is.na(Seed), Seed >= 1, Seed <= 7) %>% arrange(Seed)
      tagList(
        h4(paste(conf_abbr, "Playoff Seeds"), style = paste0("color:", color, ";")),
        lapply(seq_len(nrow(s)), function(i) {
          r <- s[i, ]
          badge <- if (r$Seed == 1) "#6f42c1" else if (r$Seed <= 4) "#28a745" else "#ffc107"
          div(style = "padding: 5px 0; border-bottom: 1px solid #eee;",
              span(style = paste0("background:", badge, "; color: #fff; padding: 2px 8px; ",
                                  "border-radius: 3px; font-weight: bold; margin-right: 10px;"),
                   paste0("#", r$Seed)),
              strong(r$Team),
              span(style = "color: #666; margin-left: 8px;",
                   paste0(r$W, "-", r$L, if (!is.na(r$T) && r$T > 0) paste0("-", r$T) else "")),
              if (r$Seed == 1) span(style = "color: #6f42c1; margin-left: 8px; font-weight: bold;", "first-round bye"),
              if (r$Seed > 4)  span(style = "color: #856404; margin-left: 8px;", "wild card"),
              if (!is.na(r$Clinch) && nzchar(r$Clinch))
                span(style = "color: #666; margin-left: 8px;", paste0("(", r$Clinch, " — ", r$ClinchDesc, ")")))
        })
      )
    }

    # Early in the season ESPN seeds only the handful of teams that have played,
    # which produces things like an 0-1 team holding the #1 seed. Say so rather
    # than presenting a provisional ordering as a settled playoff picture.
    seeded <- sum(d$Seed >= 1 & d$Seed <= 7, na.rm = TRUE)
    provisional <- if (seeded < 14) {
      div(class = "alert alert-warning", style = "margin-bottom: 15px;",
          HTML(paste0("<b>Provisional.</b> Only ", sum(d$W + d$L + d$T > 0, na.rm = TRUE),
                      " of 32 teams have played, so ESPN has seeded just ", seeded,
                      " of the 14 playoff spots. Early seeds move a lot and can look odd ",
                      "&mdash; they settle as the season fills in.")))
    }

    tagList(provisional, fluidRow(
      column(6, seed_list("AFC", "#c8102e")),
      column(6, seed_list("NFC", "#013369")),
      column(12, p(em("z clinched division · y clinched wild card · x clinched playoff berth · ",
                      "* clinched bye / home field · e eliminated"),
                   style = "color: #888; font-size: 0.85em; margin-top: 10px;"))
    ))
  })

  # Division standings: four blocks per conference. Ordering inside a division
  # follows ESPN's conference seed, which already encodes the NFL tiebreakers —
  # the top seed in a division is its leader. Early in the season, before many
  # games are played, ESPN's seeds are provisional and can look odd.
  output$division_standings <- renderUI({
    req(identical(input$main_tabs, "Standings & Scores"))
    d <- standings_data()
    if (is.null(d)) {
      return(p("Standings unavailable — ESPN did not respond.", style = "color: #666;"))
    }

    div_block <- function(dv) {
      tm <- d %>% filter(Division == dv) %>% arrange(DivRank)
      if (nrow(tm) == 0) return(NULL)
      hdr <- c("Team", "W-L", "PCT", "PF", "PA", "Diff", "Div", "Conf", "Strk")

      body <- lapply(seq_len(nrow(tm)), function(i) {
        r <- tm[i, ]
        leader <- i == 1
        cell <- function(x, extra = "") tags$td(style = paste0("padding:5px 6px; text-align:center;", extra), x)
        tags$tr(
          style = if (leader) "background:#eef6ff;" else "",
          tags$td(style = paste0("padding:5px 8px;", if (leader) " font-weight:600;" else ""),
                  if (leader) span(style = "color:#28a745; margin-right:5px;", HTML("&#9656;"))
                  else span(style = "margin-right:5px; visibility:hidden;", HTML("&#9656;")),
                  r$Team,
                  if (!is.na(r$Clinch) && nzchar(r$Clinch))
                    span(style = "color:#666; font-weight:400; margin-left:4px;", paste0("(", r$Clinch, ")"))),
          cell(paste0(r$W, "-", r$L, if (!is.na(r$T) && r$T > 0) paste0("-", r$T) else "")),
          cell(sprintf("%.3f", r$PCT)),
          cell(r$PF), cell(r$PA),
          cell(sprintf("%+d", as.integer(r$DIFF)),
               paste0(" color:", if (r$DIFF > 0) "#28a745" else if (r$DIFF < 0) "#dc3545" else "#333", ";")),
          cell(r$Div), cell(r$Conf), cell(r$Streak)
        )
      })

      div(style = "margin-bottom: 20px;",
          h5(dv, style = "font-weight:700; border-bottom:2px solid #ddd; padding-bottom:4px; margin-bottom:6px;"),
          tags$table(style = "width:100%; font-size:0.9em;",
                     tags$thead(tags$tr(style = "border-bottom:1px solid #eee;",
                       lapply(seq_along(hdr), function(j)
                         tags$th(style = paste0("padding:4px 6px; font-size:0.85em; color:#666; font-weight:600;",
                                                if (j == 1) "" else " text-align:center;"),
                                 hdr[j])))),
                     tags$tbody(body)))
    }

    afc <- sort(unique(d$Division[d$Conference == "AFC"]))
    nfc <- sort(unique(d$Division[d$Conference == "NFC"]))

    tagList(
      fluidRow(
        column(6, h4("AFC", style = "color:#c8102e; font-weight:700;"), lapply(afc, div_block)),
        column(6, h4("NFC", style = "color:#013369; font-weight:700;"), lapply(nfc, div_block))
      ),
      p(HTML("&#9656; division leader &nbsp;·&nbsp; <b>Div</b>/<b>Conf</b> = record within division / conference &nbsp;·&nbsp; ",
             "clinch markers: z division, y wild card, x berth, * bye, e eliminated"),
        style = "color:#888; font-size:0.85em; margin-top:6px;")
    )
  })

  # ---- Playoff Scenarios ----------------------------------------------------
  # cancelOutput keeps what's on screen when another tab is open, so picks and
  # odds are still there on the way back.
  on_scenarios <- function() {
    req(identical(input$main_tabs, "Playoff Scenarios"), cancelOutput = TRUE)
  }

  # Every game of the season, split into finished and still to play, plus the
  # league table. NULL when ESPN can't be reached.
  scenario_data <- reactive({
    weather_refresh()
    on_scenarios()
    table <- fetch_espn_standings(2026)
    games <- if (!is.null(table)) withProgress(
      message = "Loading season results", value = 0,
      fetch_season_games(sort(unique(schedule_data$Week)), function(f) setProgress(f)))
    if (is.null(games)) return(NULL)
    if (any(games$Live)) invalidateLater(65000, session)
    remaining <- games[!games$Completed & !games$Cancelled, ]
    list(table = table,
         lg = list(team = table$Abbr, conf = table$Conference, div = table$Division),
         done = games[games$Completed & !games$Cancelled, c("Away", "Home", "AwayScore", "HomeScore")],
         remaining = remaining[order(remaining$Week, remaining$Kickoff), ])
  })

  # The next two weeks with games left can be picked. A reactiveVal only fires
  # when the list itself changes, so a score update never resets the buttons.
  pick_games <- reactiveVal(NULL)
  observe({
    sc <- scenario_data()
    if (is.null(sc)) return()
    r <- sc$remaining
    wk <- head(sort(unique(r$Week)), 2)
    g <- r[r$Week %in% wk, c("Week", "Away", "Home")]
    rownames(g) <- NULL  # so an unchanged list compares as identical
    pick_games(g)
  })
  pick_id <- function(away, home) paste0("pick_", away, "_", home)
  picks <- reactiveVal(character(0))  # "home"/"away", named by pick_id
  observeEvent(input$apply_picks, {
    g <- pick_games(); req(g)
    ids <- pick_id(g$Away, g$Home)
    # Inputs come from the browser: anything but the two real answers is no pick
    p <- vapply(ids, function(id) { v <- input[[id]]; if (identical(v, "home") || identical(v, "away")) v else "none" }, "")
    p <- p[p != "none"]
    if (identical(p, picks())) return()
    if (!claim_pick_run()) {
      showNotification("Someone's picks were just run. Try again in 10 seconds.", type = "warning", duration = 5)
      return()
    }
    picks(p)
  })
  observeEvent(input$clear_picks, {
    g <- pick_games(); req(g)
    for (id in pick_id(g$Away, g$Home)) updateRadioButtons(session, id, selected = "none")
    picks(character(0))
  })

  scenario <- reactive({
    sc <- scenario_data()
    if (is.null(sc)) return(NULL)
    r <- sc$remaining
    r$Pick <- unname(picks()[pick_id(r$Away, r$Home)])
    sc$remaining <- r
    sc$sim <- withProgress(message = "Playing out the season", value = 0.5,
                           cached_simulation(sc$done, r, sc$lg))
    sc
  })

  scenario_unavailable <- function() {
    p("Scenarios unavailable — ESPN did not respond. Try again in a minute.", style = "color:#666;")
  }
  # Each club's next unplayed game: row in `remaining`, and in which simulated
  # seasons the club wins it
  next_game <- function(sc, i) {
    tm <- sc$lg$team[i]; r <- sc$remaining
    j <- which(r$Away == tm | r$Home == tm)
    if (!length(j)) return(NULL)
    j <- j[1]; at_home <- r$Home[j] == tm
    list(j = j, won = sc$sim$home_win[, j] == at_home,
         label = paste0("Wk ", r$Week[j], if (at_home) " vs " else " at ", if (at_home) r$Away[j] else r$Home[j]))
  }
  is_out <- function(row) identical(row$Clinch, "e")
  is_in  <- function(row) !is.na(row$Clinch) && row$Clinch %in% c("x", "y", "z", "*")
  record <- function(row) paste0(row$W, "-", row$L, if (isTRUE(row$T > 0)) paste0("-", row$T))

  output$scenario_note <- renderUI({
    on_scenarios()
    sc <- scenario(); if (is.null(sc)) return(scenario_unavailable())
    n <- sum(!is.na(sc$remaining$Pick))
    if (nrow(sc$remaining) == 0) return(p(strong("The regular season is over. These are the final seeds.")))
    p(if (n > 0) strong(sprintf("With your %d pick%s: ", n, if (n == 1) "" else "s"), style = "color:#004085;"),
      sprintf("%d of 272 games left, played out %s times.", nrow(sc$remaining),
              format(nrow(sc$sim$AFC), big.mark = ",")), style = "margin-bottom:10px;")
  })

  output$scenario_odds <- renderUI({
    on_scenarios()
    sc <- scenario(); if (is.null(sc)) return(NULL)
    lg <- sc$lg; tb <- sc$table
    idx <- which(lg$conf == input$scenario_conf)
    odds <- lapply(c("playoffs", "division", "top"), function(goal)
      vapply(idx, function(i) mean(sim_reached(sc$sim, lg, i, goal)), 0))
    ord <- order(-odds[[1]], tb$SeedSort[idx])
    out <- vapply(idx, function(i) is_out(tb[i, ]), TRUE)

    td <- function(x, ...) tags$td(style = "padding:6px 8px; text-align:center; white-space:nowrap;", x, ...)
    cell <- function(p, text = fmt_odds(p)) {   # shaded by how likely it is
      tags$td(style = sprintf("padding:6px 8px; text-align:center; background:rgba(40,167,69,%.2f);",
                              if (is.na(p)) 0 else 0.55 * p), text)
    }
    rows <- lapply(ord[!out[ord]], function(q) {
      i <- idx[q]; row <- tb[i, ]
      reached <- sim_reached(sc$sim, lg, i, "playoffs")
      nx <- next_game(sc, i)
      given <- function(when) if (is.null(nx) || !any(when)) NA else mean(reached[when])
      clinched <- is_in(row)
      tags$tr(style = "border-bottom:1px solid #eee;",
        tags$td(style = "padding:6px 8px; white-space:nowrap;", strong(row$Team),
                span(style = "color:#666; margin-left:6px;", record(row))),
        td(if (row$SeedSort <= 7) paste0("#", row$Seed) else "—"),
        cell(odds[[1]][q], if (clinched) "Clinched" else fmt_odds(odds[[1]][q])),
        cell(odds[[2]][q], if (isTRUE(row$Clinch %in% c("z", "*"))) "Clinched" else fmt_odds(odds[[2]][q])),
        cell(odds[[3]][q], if (identical(row$Clinch, "*")) "Clinched" else fmt_odds(odds[[3]][q])),
        td(if (is.null(nx)) "—" else nx$label),
        td(if (clinched) "in" else fmt_odds(given(nx$won))),
        td(if (clinched) "in" else fmt_odds(given(!nx$won))))
    })
    hdr <- c("Team", "Seed now", "Playoffs", "Division", "#1 seed", "Next game", "If they win", "If they lose")
    tagList(
      div(style = "overflow-x:auto;",
          tags$table(style = "width:100%;",
            tags$thead(tags$tr(style = "border-bottom:2px solid #ddd;", lapply(seq_along(hdr), function(j)
              tags$th(style = paste0("padding:6px 8px; color:#666;", if (j > 1) " text-align:center;"), hdr[j])))),
            tags$tbody(rows))),
      if (any(out)) p(style = "color:#666; margin-top:10px;", strong("Eliminated: "),
                      paste(tb$Team[idx[out]], collapse = ", ")))
  })

  # Teams still alive, for the team picker. Filled once; the visitor's choice
  # is kept when a result changes the list.
  observe({
    sc <- scenario_data(); if (is.null(sc)) return()
    tb <- sc$table[!vapply(seq_len(nrow(sc$table)), function(i) is_out(sc$table[i, ]), TRUE), ]
    tb <- tb[order(tb$Team), ]
    now <- isolate(input$scenario_team)
    # Open on a club whose season is on the line: the first one not yet clinched
    bubble <- tb$Abbr[!vapply(seq_len(nrow(tb)), function(i) is_in(tb[i, ]), TRUE)]
    bubble <- bubble[order(tb$SeedSort[match(bubble, tb$Abbr)] < 7)]
    updateSelectInput(session, "scenario_team", choices = setNames(tb$Abbr, tb$Team),
                      selected = if (isTRUE(now %in% tb$Abbr)) now else c(bubble, tb$Abbr)[1])
  })

  output$scenario_team_detail <- renderUI({
    on_scenarios()
    sc <- scenario(); if (is.null(sc)) return(NULL)
    i <- match(input$scenario_team, sc$lg$team); req(!is.na(i))
    row <- sc$table[i, ]; r <- sc$remaining
    if (nrow(r) == 0) return(p("The regular season is over."))

    # The goal still in doubt: getting in, then the division, then the bye
    goals <- c(playoffs = "make the playoffs", division = "win the division", top = "take the #1 seed")
    p_goal <- vapply(names(goals), function(gl) mean(sim_reached(sc$sim, sc$lg, i, gl)), 0)
    open <- names(goals)[p_goal <= 0.99]
    goal <- if (length(open)) open[1] else "top"
    # A goal already out of reach isn't worth rooting for
    if (p_goal[goal] < 0.005 && goal != "playoffs") goal <- names(which.min(abs(p_goal - 0.5)))
    hit <- sim_reached(sc$sim, sc$lg, i, goal)

    mine <- which(r$Away == row$Abbr | r$Home == row$Abbr)
    won  <- vapply(mine, function(j) sc$sim$home_win[, j] == (r$Home[j] == row$Abbr), logical(length(hit)))
    wins <- rowSums(matrix(won, nrow = length(hit)))
    paths <- lapply(rev(seq(0, length(mine))), function(w) {
      at <- wins == w
      if (sum(at) < 20) return(NULL)
      tags$li(strong(paste0("Finish ", w, "-", length(mine) - w, ": ")), fmt_odds(mean(hit[at])))
    })

    # Which other games next week move this club's odds most
    wk <- r$Week[1]
    others <- setdiff(which(r$Week == wk), mine)
    swing <- lapply(others, function(j) {
      hw <- sc$sim$home_win[, j]
      if (min(sum(hw), sum(!hw)) < 200) return(NULL)   # picked, or too few to compare
      d <- mean(hit[hw]) - mean(hit[!hw])
      data.frame(root = if (d > 0) r$Home[j] else r$Away[j], over = if (d > 0) r$Away[j] else r$Home[j],
                 good = max(mean(hit[hw]), mean(hit[!hw])), bad = min(mean(hit[hw]), mean(hit[!hw])))
    })
    swing <- do.call(rbind, swing)
    if (!is.null(swing)) {
      # Under 4 points is within what 4,000 seasons can tell apart from noise
      swing <- swing[swing$good - swing$bad >= 0.04, ]
      swing <- head(swing[order(swing$bad - swing$good), ], 6)
    }

    tagList(
      p(strong(row$Team), paste0(" (", record(row), "): "), strong(fmt_odds(p_goal[goal])),
        paste0(" to ", goals[goal], "."),
        if (is_in(row)) " Already in the playoffs."),
      if (length(mine)) tagList(
        h5(strong(paste0("Their last ", length(mine), " game", if (length(mine) > 1) "s", ": ")),
           paste(ifelse(r$Home[mine] == row$Abbr, paste("vs", r$Away[mine]), paste("at", r$Home[mine])), collapse = ", ")),
        tags$ul(paths)),
      h5(strong(paste0("Who to root for in Week ", wk))),
      if (is.null(swing) || nrow(swing) == 0) {
        p("No other game this week moves their odds much.", style = "color:#666;")
      } else {
        tags$ul(lapply(seq_len(nrow(swing)), function(q) with(swing[q, ],
          tags$li(strong(root), paste0(" over ", over, ": ", fmt_odds(good), " if it happens, ", fmt_odds(bad), " if not")))))
      })
  })

  output$scenario_picks <- renderUI({
    on_scenarios()
    g <- pick_games(); if (is.null(g)) return(NULL)
    if (nrow(g) == 0) return(p("No games left to pick."))
    tagList(lapply(unique(g$Week), function(wk) {
      w <- g[g$Week == wk, ]
      tagList(h4(paste("Week", wk)), fluidRow(lapply(seq_len(nrow(w)), function(q) {
        id <- pick_id(w$Away[q], w$Home[q]); now <- isolate(input[[id]])
        column(3, radioButtons(id, paste(w$Away[q], "@", w$Home[q]), inline = TRUE,
                               choices = setNames(c("away", "none", "home"), c(w$Away[q], "Any", w$Home[q])),
                               selected = if (is.null(now)) "none" else now))
      })))
    }))
  })

  output$scenario_bracket <- renderUI({
    on_scenarios()
    sc <- scenario(); if (is.null(sc)) return(NULL)
    decided <- !anyNA(sc$remaining$Pick)       # every game played or picked
    tb <- sc$table
    if (!decided && !all(1:7 %in% tb$Seed)) return(p("The bracket appears once ESPN has seeded both conferences."))
    card <- function(conf, color) {
      s <- if (decided) sc$sim[[conf]][1, ] else {
        ci <- which(tb$Conference == conf); ci[match(1:7, tb$Seed[ci])]
      }
      nm <- function(k) paste0("#", k, " ", tb$Team[s[k]])
      game <- function(hi, lo) div(style = "border:1px solid #ddd; border-radius:4px; padding:8px 12px; margin-bottom:8px;",
                                   div(strong(nm(hi))), div(nm(lo)))
      column(6, h4(conf, style = paste0("color:", color, "; font-weight:700;")),
             div(style = "border:1px solid #6f42c1; border-radius:4px; padding:8px 12px; margin-bottom:8px;",
                 strong(nm(1)), span(" first-round bye", style = "color:#6f42c1;")),
             game(2, 7), game(3, 6), game(4, 5))
    }
    tagList(
      p(if (nrow(sc$remaining) == 0) "Final seeds. The higher seed is at home."
        else if (decided) strong("The bracket your picks produce. The higher seed is at home.")
        else "If the season ended today. Pick every remaining game above to see the bracket those results produce."),
      fluidRow(card("AFC", "#c8102e"), card("NFC", "#013369")))
  })

  # ---- Game Map -------------------------------------------------------------
  map_games <- reactive({
    req(identical(input$main_tabs, "Game Map"))
    wd <- map_weather_data()
    req(!is.null(wd), nrow(wd) > 0)
    sb <- scoreboard_data()
    wd %>%
      mutate(Score = unname(mapply(function(a, h) {
        if (is.null(sb)) "" else score_label(sb[sb$Away == a & sb$Home == h, , drop = FALSE])
      }, Away_Team, Home_Team)))
  })

  output$map_caption <- renderText({
    g <- map_games()
    paste0("Week ", as.numeric(input$scores_week), " — ", nrow(g), " games")
  })

  output$game_map <- leaflet::renderLeaflet({
    g <- map_games()

    by_network <- identical(input$map_color_by, "network")
    key <- if (by_network) g$Network else g$Status
    pal <- if (by_network) NETWORK_COLORS else STATUS_COLORS
    cols <- pick_color(key, pal)

    # Leaflet popups are HTML. ESPN's status text and NWS's wind string are
    # escaped before they go in, like every DT table in the app; the CSV
    # values too, which also makes "AT&T Stadium" valid HTML.
    esc <- function(x) htmltools::htmlEscape(as.character(x))
    kickoff <- paste(format(g$game_date, "%a %b %d"), "·",
                     sub(".*\\((.*)\\)$", "\\1", g$game_label))
    wx <- ifelse(
      g$Dome, "Indoor / dome — weather not a factor",
      ifelse(!grepl("^K", g$Station_ICAO), "Outside NWS coverage (international venue)",
      ifelse(is.na(g$current_temp) & g$game_datetime < Sys.time(), "Already played — forecast no longer retained",
      ifelse(is.na(g$current_temp), "Forecast not yet available (beyond the NWS forecast range)",
             paste0(esc(g$current_temp), "&deg;F &middot; ", esc(g$current_wind), " &middot; ",
                    ifelse(is.na(g$current_precip), "0", esc(g$current_precip)), "% precip")))))

    popup <- paste0(
      "<div style='font-size:13px; line-height:1.5;'>",
      "<strong style='font-size:15px;'>", esc(g$Away_Team), " @ ", esc(g$Home_Team), "</strong><br/>",
      "<span style='color:#555;'>", esc(g$Stadium), ", ", esc(g$City), "</span><br/>",
      esc(kickoff), "<br/>",
      "<span style='color:#555;'>TV:</span> <strong>", esc(g$Network), "</strong>",
      ifelse(nzchar(g$Score), paste0("<br/><span style='color:#004085; font-weight:700;'>", esc(g$Score), "</span>"), ""),
      "<hr style='margin:6px 0;'/>", wx,
      "</div>")

    # Esri's light canvas, not CartoDB.Positron: CARTO now stamps
    # "API KEY REQUIRED" across every tile it serves keyless (verified on
    # light_all, light_all@2x and voyager alike). Esri's basemap is free, needs
    # no key, and is the same clean grey canvas. Note the {z}/{y}/{x} order —
    # Esri puts row before column, unlike the usual {z}/{x}/{y}.
    # Attribution: Esri requires "Powered by Esri" plus the layer's own data
    # credit, which is this service's copyrightText (MapServer?f=json). It
    # includes OpenStreetMap, whose licence requires the credit wherever its
    # data is shown.
    m <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 3)) %>%
      leaflet::addTiles(
        urlTemplate = paste0("https://server.arcgisonline.com/ArcGIS/rest/services/",
                             "Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
        attribution = paste0(
          "Powered by <a href='https://www.esri.com' target='_blank' rel='noopener'>Esri</a> | ",
          "Esri, HERE, Garmin, &copy; <a href='https://www.openstreetmap.org/copyright' ",
          "target='_blank' rel='noopener'>OpenStreetMap</a> contributors, and the GIS user community"),
        options = leaflet::tileOptions(maxZoom = 16)) %>%
      leaflet::addCircleMarkers(
        lng = g$Longitude, lat = g$Latitude,
        radius = 9, color = "#333", weight = 1.5,
        fillColor = cols, fillOpacity = 0.9,
        popup = popup,
        label = paste0(g$Away_Team, " @ ", g$Home_Team))

    # Frame on the domestic venues — an international game would otherwise zoom
    # the whole map out to the Atlantic. Those markers are still on the map.
    us <- g[grepl("^K", g$Station_ICAO), , drop = FALSE]
    if (nrow(us) > 0) {
      m <- m %>% leaflet::fitBounds(min(us$Longitude) - 2, min(us$Latitude) - 2,
                                    max(us$Longitude) + 2, max(us$Latitude) + 2)
    }

    present <- intersect(names(pal), unique(as.character(key)))
    if (length(present) > 0) {
      m <- m %>% leaflet::addLegend(
        position = "bottomright",
        colors = unname(pal[present]), labels = present,
        title = if (by_network) "Network" else "Weather impact", opacity = 0.9)
    }
    m
  })

  output$map_footnote <- renderUI({
    g <- map_games()
    intl <- g[!grepl("^K", g$Station_ICAO), , drop = FALSE]
    tagList(
      if (nrow(intl) > 0)
        p(HTML(paste0("<b>International this week:</b> ",
                      paste0(intl$Away_Team, " @ ", intl$Home_Team, " — ", intl$Stadium,
                             ", ", intl$City, collapse = "; "),
                      ". Pan out to see these markers; they sit outside NWS coverage.")),
          style = "color:#666; font-size:0.85em; margin-top:10px;"),
      p(HTML(paste0("Markers sit at each stadium's actual coordinates. The network shown is the ",
                    "broadcaster carrying the game. This is <i>not</i> a regional coverage map: ",
                    "which CBS or FOX game airs in a given local market is set by the networks each ",
                    "week and has no public API. For the county-by-county picture, see ",
                    "<a href='https://thesportsmaps.com/nfl/' target='_blank' rel='noopener'>Sports Maps</a> or ",
                    "<a href='https://506sports.com/nfl-maps/' target='_blank' rel='noopener'>506 Sports</a>, ",
                    "who compile those maps weekly from the networks' announcements.")),
        style = "color:#888; font-size:0.8em; margin-top:4px;")
    )
  })

  # Every output below lives in a tab that is hidden at page load, and each is
  # wrapped in withSpinner(). withSpinner() hides the real output element while
  # the spinner shows, which Shiny's default suspendWhenHidden reads as "not
  # visible" — so the output is suspended, never computes, and the spinner spins
  # forever. Opting out of suspension is what breaks that deadlock. Expensive
  # fetches still defer via the req() on their tab title above.
  outputOptions(output, "hourly_forecast_enhanced", suspendWhenHidden = FALSE)
  outputOptions(output, "gameday_analysis",         suspendWhenHidden = FALSE)
  outputOptions(output, "week_overview",            suspendWhenHidden = FALSE)
  outputOptions(output, "week_overview_label",      suspendWhenHidden = FALSE)
  outputOptions(output, "scores_caption",           suspendWhenHidden = FALSE)
  outputOptions(output, "scoreboard_table",         suspendWhenHidden = FALSE)
  outputOptions(output, "afc_standings",            suspendWhenHidden = FALSE)
  outputOptions(output, "nfc_standings",            suspendWhenHidden = FALSE)
  outputOptions(output, "playoff_picture",          suspendWhenHidden = FALSE)
  outputOptions(output, "division_standings",       suspendWhenHidden = FALSE)
  outputOptions(output, "game_map",                 suspendWhenHidden = FALSE)
  outputOptions(output, "map_caption",              suspendWhenHidden = FALSE)
  outputOptions(output, "map_footnote",             suspendWhenHidden = FALSE)
  outputOptions(output, "scenario_note",            suspendWhenHidden = FALSE)
  outputOptions(output, "scenario_odds",            suspendWhenHidden = FALSE)
  outputOptions(output, "scenario_team_detail",     suspendWhenHidden = FALSE)
  outputOptions(output, "scenario_picks",           suspendWhenHidden = FALSE)
  outputOptions(output, "scenario_bracket",         suspendWhenHidden = FALSE)
}

# 7. RUN THE APPLICATION ----
shinyApp(ui = ui, server = server)