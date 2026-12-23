# 00c_fetch_signals.R -- run ONCE locally (takes a few minutes), then share the
# files in data-raw/signals/. Pulls the rodent signals that do NOT come from
# residents' 311 rodent requests, plus the 311 duplicates needed to estimate
# reporting rates.
#
#   food_inspections_all.rds    every food inspection since 2022 (no violation text):
#                               the denominator, so findings can be expressed per inspection
#   food_inspections_rodent.rds inspections since 2022 whose violation notes mention
#                               rodents, rats, or mice, with the full violation text
#   building_violations_rodent.rds  Department of Buildings violations since 2022 whose
#                               description or inspector comments mention rodents, rats, or mice
#   rodent_baiting_2011_2018.rds    the old 311 rodent baiting dataset, in which crews
#                               recorded how many premises had RATS, garbage, and were baited
#   rodent_311_duplicates.rds   311 rodent requests since 2022 flagged as duplicates, with the
#                               request they duplicate (for the reporting-rate estimate)
#
# Each pull is independent: if one fails, the others still save, and the error is printed.
#
# Monthly mode (used by run_dashboard.R and the GitHub workflow): set the
# environment variable SIGNALS_MONTHLY=1 to refresh only the food inspections and
# the 311 duplicates. The building and 2011-2018 files are only needed once.

suppressPackageStartupMessages({ library(tidyverse); library(httr2); library(here) })
out <- here("data-raw", "signals"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
SINCE <- "2022-01-01T00:00:00"

pull <- function(dataset, where = NULL, select = NULL, page = 50000) {
  rows <- list(); offset <- 0
  repeat {
    q <- list(`$limit` = page, `$offset` = offset, `$order` = ":id")
    if (!is.null(where))  q$`$where`  <- where
    if (!is.null(select)) q$`$select` <- select
    r <- request(sprintf("https://data.cityofchicago.org/resource/%s.csv", dataset)) |>
      req_url_query(!!!q) |> req_retry(max_tries = 5, backoff = ~ 10) |> req_timeout(300)
    tok <- Sys.getenv("SOCRATA_APP_TOKEN"); if (nzchar(tok)) r <- r |> req_headers(`X-App-Token` = tok)
    pg <- read_csv(I(resp_body_string(req_perform(r))), col_types = cols(.default = col_character()),
                   show_col_types = FALSE)
    rows[[length(rows) + 1]] <- pg
    cat(sprintf("    %s: %d rows at offset %d\n", dataset, nrow(pg), offset))
    if (nrow(pg) < page) break
    offset <- offset + page
  }
  bind_rows(rows)
}
save_pull <- function(name, expr) {
  cat("Pulling", name, "...\n")
  x <- tryCatch(expr, error = function(e) { message("  FAILED: ", conditionMessage(e)); NULL })
  if (!is.null(x)) {
    saveRDS(x, file.path(out, paste0(name, ".rds")))
    cat(sprintf("  saved %s: %d rows, columns: %s\n", name, nrow(x), paste(names(x), collapse = ", ")))
  }
}

rodent_text <- function(field) sprintf(paste(
  "(upper(%1$s) like '%%RODENT%%' OR upper(%1$s) like '%%MICE%%' OR upper(%1$s) like '%%MOUSE%%'",
  "OR upper(%1$s) like '%% RAT %%' OR upper(%1$s) like '%% RATS%%' OR upper(%1$s) like '%%RAT DROPPING%%'",
  "OR upper(%1$s) like '%%RAT BURROW%%')"), field)

# 1-2. Food inspections (CDPH), dataset 4ijn-s7e5
save_pull("food_inspections_all", pull("4ijn-s7e5",
  where  = sprintf("inspection_date >= '%s'", SINCE),
  select = "inspection_id,license_,facility_type,risk,inspection_date,inspection_type,results,latitude,longitude"))
save_pull("food_inspections_rodent", pull("4ijn-s7e5",
  where  = sprintf("inspection_date >= '%s' AND %s", SINCE, rodent_text("violations")),
  select = "inspection_id,license_,dba_name,facility_type,risk,address,inspection_date,inspection_type,results,violations,latitude,longitude"))

monthly <- Sys.getenv("SIGNALS_MONTHLY") == "1"

# 3. Building violations (Department of Buildings), dataset 22u3-xenr
if (!monthly) save_pull("building_violations_rodent", pull("22u3-xenr",
  where = sprintf("violation_date >= '%s' AND (%s OR %s)", SINCE,
                  rodent_text("violation_description"), rodent_text("violation_inspector_comments"))))

# 4. Historical 311 rodent baiting with crew findings (2011-2018), dataset 97t6-zrhs
if (!monthly) save_pull("rodent_baiting_2011_2018", pull("97t6-zrhs"))

# 5. 311 rodent requests flagged as duplicates since 2022, dataset v6vf-nfxy
save_pull("rodent_311_duplicates", pull("v6vf-nfxy",
  where  = sprintf("upper(sr_type) like '%%RODENT%%' AND duplicate = true AND created_date >= '%s'", SINCE),
  select = "sr_number,parent_sr_number,created_date,status,origin,community_area,ward,street_address,latitude,longitude"))

cat("\nDone. Files are in data-raw/signals/. Share them (or a zip of the folder) to continue.\n")
print(file.info(list.files(out, full.names = TRUE))[, "size", drop = FALSE])
