NFL Weather RShiny App (2026 Season)
=====================================

**Live Application:** [Experience the NFL Weather Dashboard on ShinyApps](https://rcuevas.shinyapps.io/NFL_Weather/)

An interactive R Shiny dashboard providing detailed weather forecasts and game-day impact analysis for the 2026 NFL regular season — all 272 games across Weeks 1–18 — plus live scores, division standings, and the playoff picture as the season unfolds.

This application is built for football fans, fantasy players, and analysts who want to understand how weather conditions will affect game day. It moves beyond a simple forecast by providing custom, data-driven scores for specific gameplay elements and a clear, at-a-glance impact assessment for every game in the 2026 season.

<img width="5114" height="2552" alt="image" src="https://github.com/user-attachments/assets/cc527367-6f45-4ed7-b12f-11ff8f5f5347" />

Key Features
------------

*   **Interactive Filtering:** View the entire 2026 NFL schedule by Week, Stadium, Team, or a specific Date.
*   **Dynamic UI:** The interface updates intelligently based on your selections to show you the most relevant games.
*   **Kickoff-Based Conditions:** The headline temperature, wind, and precipitation figures describe the forecast period that actually covers kickoff — not whatever the weather happens to be doing at the venue right now. When a game is still beyond the forecast horizon, the dashboard says so plainly and falls back to current venue conditions rather than passing them off as the game forecast.
*   **Live Weather Data:** Utilizes the National Weather Service (NWS) API for up-to-date daily and hourly forecast information, plus real-time ASOS observations from the Iowa Environmental Mesonet. A **Refresh Weather & Scores** button clears the cached forecasts, observations, scores and standings and re-pulls them on demand. Because that cache is shared by everyone using the app, it is cleared at most once a minute.
*   **Game Impact Assessment:** A color-coded system (Green, Yellow, Red) provides an immediate sense of the potential for weather to disrupt a game.
*   **Custom Gameplay Scores:**
    -   **Kicking Score (1-10):** A unique score that heavily weights wind, precipitation, and snow or ice to grade the difficulty of the kicking game.
    -   **Passing Score (1-10):** A second score that analyzes wind, precipitation, and cold to grade the conditions for the passing game.
    -   **Rush Advantage (0-10):** Grades how strongly the weather favors the running game over the pass (cold, precipitation, and snow push this higher).
*   **Wind vs. Field Orientation:** Uses each stadium's long-axis bearing to classify kickoff wind as Along-Field, Diagonal, or Crosswind.
*   **Feels-Like Temperature:** Wind chill and heat index computed with the NWS formulas. Impact scoring uses the apparent temperature in the headline, every forecast table, the Week Overview and the Game Map, so a 35°F kickoff at 25 mph is graded as the 23°F wind chill it actually is. Hourly periods get wind chill and heat index; the 12-hour daily periods carry no humidity, so they get wind chill only. NWS wind ranges ("15 to 25 mph") are scored against their upper bound.
*   **Standings, Scores & Playoff Picture:** Live scoreboard, standings viewable by division or by conference (record, division/conference/home/road splits, streak), and playoff seeds 1–7 per conference with clinch status — all from ESPN, which applies the full NFL tiebreaker procedure. Scores refresh automatically every minute while a game is in progress, and final scores also appear beside each game in the Week Overview.
*   **In-Depth Analysis Tabs:**
    -   **7-Day Outlook:** A summary of the week's forecast with impact ratings for each period.
    -   **Hourly Detail:** A detailed, 48-hour forecast showing how conditions will evolve around kickoff.
    -   **Game Analysis:** A dedicated view of the conditions before, during, and after a selected game, including the custom Kicking, Passing, and Rush Advantage scores.
    -   **Week Overview:** A master table of every game for a given week, with the ability to filter out games played in domes. It follows whichever game you have selected, so it always describes the same week as the rest of the dashboard. Once a game kicks off, its score and status appear in the row.
    -   **Standings & Scores:** Live scoreboard, playoff picture, and standings by division or conference — detailed below.
    -   **Playoff Scenarios:** Playoff odds, what each team needs, and a pick-the-winners tool — detailed below.
    -   **Game Map:** Every game for the week mapped at its stadium, coloured by weather impact or broadcast network.
*   **Domes and International Venues Handled Explicitly:** Indoor stadiums are flagged and skip weather lookups entirely. The 2026 slate includes nine games outside the United States (Melbourne, Rio de Janeiro, London ×3, Paris, Madrid, Munich, and Mexico City); these sit outside National Weather Service coverage and are labelled as such instead of showing a misleading forecast.

Standings & Scores Tab
----------------------

Added for the 2026 season so the weather dashboard doubles as a season tracker. Everything on this tab comes from ESPN's public NFL endpoints (no key required) and updates on its own as games are played.

**Scoreboard.** Every game for the selected week, which opens on the week actually being played. Each row carries the matchup, status, score, and both teams' records:

| Status | What you'll see |
|---|---|
| Upcoming | Kickoff day and time (e.g. *Sun, September 13th at 1:00 PM EDT*) |
| In progress | **LIVE** with the clock and quarter, plus the running score |
| Finished | **Final** with the final score |

While at least one game is in progress *and* this tab is open, the scoreboard re-polls automatically about once a minute; otherwise it doesn't poll at all, since a scheduled or finished slate doesn't change. Live and final scores also appear in a **Score** column beside each game's weather row in the Week Overview.

**Playoff Picture.** Seeds 1–7 for each conference — division winners 1–4 (the #1 seed marked as the first-round bye), wild cards 5–7. These are ESPN's own `playoffSeed` rankings, which apply the full NFL tiebreaker procedure (head-to-head, division record, common games, conference record, and so on). They are deliberately *not* recomputed from win percentage, which gets tiebreakers wrong. Clinch markers appear as the season plays out:

`z` clinched division · `y` clinched wild card · `x` clinched playoff berth · `*` clinched first-round bye / home field · `e` eliminated

**Standings — two views.** A toggle switches between:

- **By Division** (default) — all eight divisions as their own block, four teams each, division leader marked. W-L-T, win percentage, points for/against and differential, plus division, conference, home and road records and current streak. Ordering comes from ESPN's own division standings, which already applies the NFL tiebreakers.
- **By Conference** — all 16 teams in one table per conference, ordered by playoff seed, for reading the wild-card race at a glance.

Records are requested for the regular season only, so preseason results never leak into the standings.

**Week selector.** The scoreboard, standings and map have their own week picker that opens on the week actually being played. It is deliberately independent of the game you have selected in the sidebar — otherwise browsing a future home game on a Sunday would hide that day's live slate.

Playoff Scenarios Tab
---------------------

What the remaining games mean for each team. The rest of the season is played out 4,000 times from the current standings.

- **Playoff Odds:** each team's chance of making the playoffs, winning its division and taking the #1 seed, and how that changes if it wins or loses its next game. Clinched and eliminated teams come from ESPN.
- **What a Team Needs:** the odds for each way a team can finish, and which of this week's other games to root for.
- **Pick the Winners:** choose results for the next two weeks and see the odds move. Pick every remaining game (from Week 17 on) to get the exact bracket those results produce.
- **Wild Card Round:** the matchups if the season ended today, or from your picks.

**How it works.** Seeding follows the NFL's published tiebreakers. The code's seeds match ESPN's for all 32 teams at the end of every season from 2020 to 2025. Each game's odds come from season point margin and home field, fitted on 2015–2025 results. The model doesn't know about injuries or teams resting starters, and ties are not simulated, so treat the odds as a guide, not a betting line.

Game Map Tab
------------

Every game for the selected week plotted at its stadium's real coordinates on a clean Esri basemap. Markers can be coloured two ways:

- **Weather impact** — the same green / yellow / red / dome palette used everywhere else in the app, so the map reads like the tables.
- **Broadcast network** — CBS, FOX, NBC, ESPN, Prime Video, Netflix and NFL Network each get their own colour, giving a geographic picture of who is carrying what.

Clicking a marker shows the matchup, stadium, local kickoff time, the network, the live or final score once the game has started, and the kickoff weather.

> **Note on regional coverage.** This is a map of *where the games are*, not a regional TV coverage map. Which CBS or FOX game airs in a given local television market is set by the networks each week, and there is no public API for it — ESPN's feed reports only "national" versus "local" and never the market-by-market breakdown.
>
> County-level coverage maps *are* published weekly by [Sports Maps](https://thesportsmaps.com/nfl/) and [506 Sports](https://506sports.com/nfl-maps/), who compile them by hand from the networks' announcements. Their data is not licensed for reuse — Sports Maps' terms prohibit automated harvesting without prior written consent, and 506 Sports blocks automated access — so this app links to them rather than embedding their maps. If you want that view inside the dashboard, the route is to ask them for permission, not to scrape it.

Before Week 1 kicks off, the standings show 0-0 and the playoff picture displays a placeholder; both populate automatically after the first games are played.

How to Run Locally
------------------

To run this application on your own machine, follow these steps.

**Prerequisites:**
-   Make sure you have R (https://cran.r-project.org/) and RStudio (https://posit.co/download/rstudio-desktop/) installed.

1. **Clone the Repository**
Open your terminal or command prompt and clone this repository to your local machine:

    ```bash
    git clone https://github.com/Cuevman81/NFL_Weather_Shiny_App.git
    cd NFL_Weather_Shiny_App
    ```

2. **Install Required Packages**
Open the `NFL_Weather_app.R` file in RStudio. In the RStudio console, run the following command to install all the necessary packages:

    ```r
    install.packages(c("shiny", "shinydashboard", "dplyr", "httr", "jsonlite", "lubridate", "DT", "here", "shinycssloaders", "leaflet"))
    ```

    The Schedule Explorer and the schedule builder also need `ggplot2`, `tidyr` and `stringr`.

3. **Run the Application**
With the `NFL_Weather_app.R` file open in RStudio, click the **Run App** button located at the top-right of the editor pane. The application will launch in a new window or in your default web browser.

Data Sources
------------

This application relies on the following sources for its data:

*   **Weather Forecasts:** National Weather Service (NWS) API (https://www.weather.gov/documentation/services-web-api) for all forecast data.
*   **Real-Time Conditions:** ASOS/METAR observations from the Iowa Environmental Mesonet (https://mesonet.agron.iastate.edu/), requested directly so the call can be given a hard timeout. Verified working from the live shinyapps.io deployment; if a station is unreachable the dashboard falls back to the NWS forecast rather than failing.
*   **Standings & Scores:** ESPN's public NFL endpoints (no key required). Standings are requested for the regular season only, so preseason results never leak into the records.
*   **Schedule Data:** The `nfl_schedule_2026_detailed.csv` file included in this repository.

Everything is cached in-process — forecasts for 10 minutes, observations and standings for 5, scores for 1 — so repeated views don't re-hit the APIs, and the in-game score refresh can never exceed one request a minute. Each stadium's NWS gridpoint lookup is kept for the life of the process, and a failed forecast is remembered for 2 minutes so an NWS slowdown isn't retried on every render. Every outbound request has a 12-second timeout. An ASOS report more than 2 hours old is not shown as current conditions.

Repository Contents
-------------------

| File | Role |
|---|---|
| `NFL_Weather_app.R` | The weather dashboard — this is the deployed app |
| `NFL_Schedule_Explorer.R` | Companion season-overview app, run locally |
| `NFL_Weather_CSV_Creater_2026.R` | Builds the detailed schedule; holds the stadium dictionary (coordinates, timezone, ICAO station, surface, dome status, field orientation) |
| `nfl_schedule_2026.csv` | Base schedule — input to the builder |
| `nfl_schedule_2026_detailed.csv` | Builder output — read by both apps |
| `tests/server_tests.R` | Runs the real `server()` through `shiny::testServer` with a faked clock and stubbed NWS/IEM/ESPN replies, in UTC like shinyapps.io. No network needed: `TZ=UTC Rscript --vanilla tests/server_tests.R` |
| `tests/playoff_tests.R` | Checks the tiebreakers against ESPN's seeds for 2020–2026, plus the simulation, live schedule and scenarios tab. Results in `tests/fixtures/` come from [nflverse](https://github.com/nflverse/nfldata) and ESPN. Same command, no network |

Only `NFL_Weather_app.R` and `nfl_schedule_2026_detailed.csv` are deployed. When games change, edit `nfl_schedule_2026.csv` and re-run the builder.

Contact
-------

This application was developed by Rodney Cuevas, Meteorologist & Developer.

For any bugs, comments, or suggestions, please feel free to reach out via email at RodneyJCuevas@gmail.com.
