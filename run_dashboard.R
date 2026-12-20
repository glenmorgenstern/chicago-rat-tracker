# run_dashboard.R -- monthly update: pull new data, rebuild ward models, render.
# Run locally with:  Rscript run_dashboard.R
# Set SKIP_FETCH=1 to rebuild from the data you already have (no API call).
if (Sys.getenv("SKIP_FETCH") != "1") source(here::here("R", "00_fetch_new_data.R"))
source(here::here("R", "08_ward_crosswalk.R"))
source(here::here("R", "09_ward_forecast.R"))
source(here::here("R", "10_tract_panel.R"))     # tract panel (Tracts tab)
source(here::here("R", "14_tract_forecast.R"))  # tract model, forecasts, leaderboards (~2 min)
source(here::here("R", "15_trends.R"))          # Trends tab tables
source(here::here("R", "16_insights.R"))        # Summary page (uses Claude if ANTHROPIC_API_KEY is set)
status <- system2("quarto", c("render", here::here("dashboard")))
if (status != 0) stop("quarto render failed")
message("Dashboard written to dashboard/_site/index.html")
