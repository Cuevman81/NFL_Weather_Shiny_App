#!/usr/bin/env Rscript
# Tests for the playoff scenarios and the live schedule. No network.
#
#   TZ=UTC Rscript --vanilla tests/playoff_tests.R
#
# fixtures/results.csv: every regular-season result 2020-2025 (nflverse), and
# 2026 as of Dec 29 with Weeks 17-18 unplayed (ESPN).
# fixtures/seeds.csv: ESPN's playoffSeed for all 32 teams at the same points.

suppressPackageStartupMessages({ library(shiny); library(jsonlite); library(lubridate) })
here_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
app_dir <- file.path(here_dir, "..")
results <- read.csv(file.path(here_dir, "fixtures/results.csv"))
seeds   <- read.csv(file.path(here_dir, "fixtures/seeds.csv"))

NOW <- as.POSIXct("2026-12-29 18:00:00", tz = "UTC")
FAKE <- new.env(); FAKE$down <- FALSE; FAKE$calls <- character(0); FAKE$force <- NULL; FAKE$detail <- list(); FAKE$tick <- 0

scoreboard <- function(week) {
  g <- results[results$season == 2026 & results$week == week, ]
  list(events = lapply(seq_len(nrow(g)), function(i) {
    key <- paste(g$Away[i], g$Home[i]); as <- g$AwayScore[i]; hs <- g$HomeScore[i]
    f <- FAKE$force[[key]]; if (!is.null(f)) { as <- f[1]; hs <- f[2] }
    done <- !is.na(as)
    status <- if (done) list(name = "STATUS_FINAL", detail = "Final", state = "post", completed = TRUE)
              else list(name = "STATUS_SCHEDULED", detail = "Scheduled", state = "pre", completed = FALSE)
    d <- list(date = "2027-01-03T18:00Z", ok = week < 18, net = "CBS", status = status)
    d <- modifyList(d, if (is.null(FAKE$detail[[key]])) list() else FAKE$detail[[key]])
    list(date = d$date, competitions = list(list(
      timeValid = d$ok, neutralSite = FALSE, broadcasts = list(list(names = list(d$net))),
      competitors = list(list(homeAway = "home", team = list(abbreviation = g$Home[i]), score = if (done) hs else 0),
                         list(homeAway = "away", team = list(abbreviation = g$Away[i]), score = if (done) as else 0)),
      status = list(type = d$status))))
  }))
}
standings <- function() {
  s <- seeds[seeds$season == 2026, ]
  list(children = lapply(unique(s$conf), function(cf) list(abbreviation = cf, children = lapply(unique(s$div[s$conf == cf]), function(dv) {
    d <- s[s$div == dv, ]; d <- d[order(d$seed), ]
    list(name = dv, standings = list(entries = lapply(seq_len(nrow(d)), function(i) {
      st <- function(n, v) list(name = n, value = v, displayValue = as.character(v), description = "")
      cl <- if (d$team[i] == "BUF") "z" else if (d$team[i] == "MIA") "e"
      list(team = list(displayName = paste("Team", d$team[i]), abbreviation = d$team[i]),
           stats = c(list(st("wins", 9), st("losses", 6), st("ties", 0), st("winPercent", .6), st("pointsFor", 1),
                          st("pointsAgainst", 1), st("pointDifferential", 0), st("playoffSeed", d$seed[i])),
                     if (!is.null(cl)) list(st("clincher", cl))))
    })))
  }))))
}
env <- new.env(parent = globalenv())
env$Sys.time <- function() NOW + FAKE$tick
env$Sys.Date <- function() as.Date(NOW)
env$GET <- function(url, ...) {
  FAKE$calls <- c(FAKE$calls, url)
  body <- if (FAKE$down || !grepl("espn", url)) NULL
          else if (grepl("standings", url)) standings()
          else scoreboard(as.integer(sub(".*week=(\\d+).*", "\\1", url)))
  structure(list(url = url, status_code = if (is.null(body)) 500L else 200L,
                 headers = structure(list(`content-type` = "application/json"), class = c("insensitive", "list")),
                 content = charToRaw(toJSON(body, auto_unbox = TRUE))), class = "response")
}
old <- setwd(app_dir); suppressMessages(source("NFL_Weather_app.R", local = env)); setwd(old)

ok_all <- c()
check <- function(name, ok, detail = "") {
  ok_all[name] <<- isTRUE(ok)
  cat(if (isTRUE(ok)) "PASS " else "FAIL ", name, if (nzchar(detail)) paste0("  [", detail, "]"), "\n", sep = "")
}
reset <- function() {
  for (e in list(env$.nws_cache, env$.final_weeks)) rm(list = ls(e), envir = e)
  FAKE$down <- FALSE; FAKE$force <- NULL; FAKE$detail <- list(); FAKE$calls <- character(0)
}

# ---- Tiebreakers against ESPN ------------------------------------------------
for (y in 2020:2026) {
  s <- seeds[seeds$season == y, ]; lg <- list(team = s$team, conf = s$conf, div = s$div)
  g <- results[results$season == y & !is.na(results$HomeScore), ]
  st <- env$season_state(g, lg)
  hit <- sapply(c("AFC", "NFC"), function(cf) sum(s$seed[env$seed_conference(st, lg, cf, 16L)] == 1:16))
  check(paste(y, "seeds 1-16 match ESPN in both conferences"), all(hit == 16), paste(hit, collapse = "+"))
}

# ---- Simulation --------------------------------------------------------------
s <- seeds[seeds$season == 2026, ]; lg <- list(team = s$team, conf = s$conf, div = s$div)
g <- results[results$season == 2026, ]; done <- g[!is.na(g$HomeScore), ]; rem <- g[is.na(g$HomeScore), ]
rem$Neutral <- FALSE; rem$Pick <- NA_character_
set.seed(1); sim <- env$simulate_seasons(done, rem, lg, n = 300L)
check("every season seeds 7 different clubs per conference",
      all(apply(sim$AFC, 1, function(x) length(unique(x))) == 7) && all(lg$conf[sim$AFC] == "AFC") && all(lg$conf[sim$NFC] == "NFC"))
check("seeds 1-4 are one club from each division", all(apply(sim$NFC[, 1:4], 1, function(x) length(unique(lg$div[x]))) == 4))
# The fast in-place update must equal seeding a finished season from scratch
same <- vapply(1:60, function(i) {
  r <- rem; r$HomeScore <- ifelse(sim$home_win[i, ], 23, 20); r$AwayScore <- ifelse(sim$home_win[i, ], 20, 23)
  st <- env$season_state(rbind(done, r[names(done)]), lg)
  all(env$seed_conference(st, lg, "AFC") == sim$AFC[i, ], env$seed_conference(st, lg, "NFC") == sim$NFC[i, ])
}, TRUE)
check("simulated seasons agree with seeding the same results from scratch", mean(same) > 0.95, paste(sum(same), "of 60"))
rem$Pick <- rep(c("home", "away"), length.out = nrow(rem))
sim <- env$simulate_seasons(done, rem, lg, n = 20L)
check("a picked game always goes to the pick", all(t(sim$home_win) == (rem$Pick == "home")))

env$SIM_N <- 2L; env$SIM_CACHE_MAX <- 3; rm(list = ls(env$.sim_cache), envir = env$.sim_cache)
rem$Pick <- NA_character_; invisible(env$cached_simulation(done, rem, lg)); base_key <- ls(env$.sim_cache)
for (i in 1:5) { FAKE$tick <- i; rem$Pick[i] <- "home"; invisible(env$cached_simulation(done, rem, lg)) }
check("a full cache drops old picks, never the no-picks run",
      length(ls(env$.sim_cache)) == 3 && base_key %in% ls(env$.sim_cache))
env$SIM_N <- 4000L; env$SIM_CACHE_MAX <- 40; FAKE$tick <- 0

# ---- Live schedule -----------------------------------------------------------
reset()
FAKE$detail[["DEN NE"]] <- list(date = "2027-01-04T01:20Z", net = "NBC")
FAKE$detail[["KC LAC"]] <- list(date = "2027-01-03T01:00Z", net = "Peacock")
sch <- env$live_schedule(env$schedule_data); row <- function(m) sch[sch$Matchup == m & sch$Week >= 17, ]
check("a flexed game takes ESPN's kickoff", row("DEN @ NE")$game_label == "Jan 03 - DEN @ NE (08:20 PM EST)", row("DEN @ NE")$game_label)
check("a game moved to Saturday changes date and network",
      row("KC @ LAC")$game_date == as.Date("2027-01-02") && row("KC @ LAC")$Network == "Peacock")
check("a Week 18 game with no time yet says so", grepl("time TBD", row("NYJ @ BUF")$game_label), row("NYJ @ BUF")$game_label)
check("no game is lost or doubled", nrow(sch) == 272 && !anyDuplicated(sch$game_id))
reset(); FAKE$down <- TRUE
check("ESPN down: the CSV schedule stands", identical(env$live_schedule(env$schedule_data), env$schedule_data))
n <- length(FAKE$calls); invisible(env$fetch_espn_scoreboard(17))
check("ESPN down: the failure is remembered, not retried on the next render", length(FAKE$calls) == n)
reset()
FAKE$detail[["DEN NE"]] <- list(status = list(name = "STATUS_HALFTIME", detail = "Halftime", state = "in", completed = FALSE))
sb <- env$fetch_espn_scoreboard(17)
check("halftime counts as in progress", sum(sb$Live) == 1)

# ---- The page ----------------------------------------------------------------
base_inputs <- list(selection_method = "stadium", hide_domes = FALSE, scores_week = "17", map_color_by = "weather",
                    scenario_conf = "AFC", main_tabs = "7-Day Outlook", standings_view = "division")
reset()
check("the page opens on the next game's stadium, not a fixed one",
      env$next_stadium(env$schedule_data) == "Paycor Stadium", env$next_stadium(env$schedule_data))
testServer(env$server, {
  do.call(session$setInputs, c(base_inputs, selected_stadium = "Soldier Field"))
  id <- schedule_data$game_id[schedule_data$Matchup == "DET @ CHI" & schedule_data$Week == 17]
  session$setInputs(selected_stadium_game = as.character(id))
  check("Soldier Field shows its game", identical(selected_game()$Matchup, "DET @ CHI"))
  session$setInputs(selected_stadium = "Lumen Field")
  check("a stadium with no games left doesn't keep the previous stadium's game", is.null(selected_game()))
  check("... and says so", grepl("No upcoming games for this selection", output$current_weather_alert$html))

  session$setInputs(main_tabs = "Playoff Scenarios")
  h <- output$scenario_odds$html
  check("odds table lists the AFC, clinched and eliminated apart",
        grepl("Team NE", h) && grepl("Clinched", h) && grepl("Eliminated", h) && !grepl("Team SF", h))
  check("one ESPN call per week", sum(grepl("scoreboard", FAKE$calls)) == 18, paste(sum(grepl("scoreboard", FAKE$calls))))
  check("picks cover Weeks 17 and 18", nrow(pick_games()) == 32)
  session$setInputs(scenario_team = "NE")
  check("team detail gives records and rooting interests",
        grepl("Finish 2-0", output$scenario_team_detail$html) && grepl("Who to root for in Week 17", output$scenario_team_detail$html))
  check("bracket today uses ESPN's seeds", grepl("If the season ended today", output$scenario_bracket$html))
  before <- mean(env$sim_reached(scenario()$sim, scenario()$lg, match("NE", scenario()$lg$team), "playoffs"))
  # NE loses both
  session$setInputs(pick_DEN_NE = "away", pick_MIA_NE = "away"); session$setInputs(apply_picks = 1)
  after <- mean(env$sim_reached(scenario()$sim, scenario()$lg, match("NE", scenario()$lg$team), "playoffs"))
  check("picking NE to lose out lowers NE's odds", after < before, sprintf("%.0f%% -> %.0f%%", 100 * before, 100 * after))
  check("the note counts the picks", grepl("With your 2 picks", output$scenario_note$html))
  g <- pick_games(); all <- setNames(as.list(rep("home", 32)), pick_id(g$Away, g$Home))
  do.call(session$setInputs, all); session$setInputs(apply_picks = 2)
  check("a second set of picks straight away is turned down", length(picks()) == 2)
  FAKE$tick <- 11; session$setInputs(apply_picks = 3)
  check("picking every game produces the bracket", grepl("The bracket your picks produce", output$scenario_bracket$html))
  session$setInputs(clear_picks = 1)
  check("Clear removes the picks", length(picks()) == 0)
  FAKE$tick <- 22; session$setInputs(pick_DEN_NE = "bogus", pick_MIA_NE = c("home", "away")); session$setInputs(apply_picks = 4)
  check("made-up pick values are ignored", length(picks()) == 30 && all(picks() %in% c("home", "away")))
})
reset(); FAKE$down <- TRUE
testServer(env$server, {
  do.call(session$setInputs, c(modifyList(base_inputs, list(main_tabs = "Playoff Scenarios")), selected_stadium = "Soldier Field"))
  check("ESPN down: the tab says so", grepl("Scenarios unavailable", output$scenario_note$html))
})

cat(sprintf("\n%d of %d checks passed\n", sum(ok_all), length(ok_all)))
if (!all(ok_all)) quit(status = 1)
