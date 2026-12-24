# run_dashboard.R -- monthly update: pull new data, rebuild models, render the site.
# Run locally with:  Rscript run_dashboard.R
# Set SKIP_FETCH=1 to rebuild from the data you already have (no API call).
if (Sys.getenv("SKIP_FETCH") != "1") {
  source(here::here("R", "00_fetch_new_data.R"))
  # refresh restaurant inspections and 311 duplicates (a failure here never stops the update)
  Sys.setenv(SIGNALS_MONTHLY = "1")
  tryCatch(source(here::here("R", "00c_fetch_signals.R")),
           error = function(e) message("Signal refresh failed; using existing files: ", conditionMessage(e)))
}
source(here::here("R", "08_ward_crosswalk.R"))   # requests -> 2023 wards; ward population and SVM
source(here::here("R", "09_ward_forecast.R"))    # ward model, backtest, forecasts
source(here::here("R", "10_tract_panel.R"))      # tract panel
source(here::here("R", "14_tract_forecast.R"))   # tract model, forecasts, leaderboards (~2 min)
source(here::here("R", "15_trends.R"))           # Trends tab tables
source(here::here("R", "18_backlog_chronic.R"))  # open backlog + chronic locations
source(here::here("R", "21_reporting_signals.R")) # ward "possible under-reporting" flag (used by 19)
source(here::here("R", "19_survey_list.R"))      # proactive survey list
source(here::here("R", "22_hotspot_tracker.R"))  # hotspots: new, emerging, persistent, improving
source(here::here("R", "23_changes.R"))          # monthly snapshot + what changed since last month
source(here::here("R", "16_insights.R"))         # Overview insights (Claude if ANTHROPIC_API_KEY is set)
source(here::here("R", "17_ward_reports.R"))     # one-page ward reports + address lookup data
source(here::here("R", "20_site_meta.R"))        # link previews, favicon, sitemap
status <- system2("quarto", c("render", here::here("dashboard")))
if (status != 0) stop("quarto render failed")
# publish the site-root files (favicon, preview image, sitemap, robots.txt)
invisible(file.copy(list.files(here::here("dashboard", "static"), full.names = TRUE),
                    here::here("dashboard", "_site"), overwrite = TRUE))
# publish the ward reports alongside the dashboard
dir.create(here::here("dashboard", "_site", "ward-reports"), showWarnings = FALSE)
invisible(file.copy(list.files(here::here("dashboard", "ward-reports"), full.names = TRUE),
                    here::here("dashboard", "_site", "ward-reports"), overwrite = TRUE))
message("Dashboard written to dashboard/_site/index.html")
