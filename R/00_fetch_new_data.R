# 00_fetch_new_data.R
# Incrementally pull new rodent requests from the Chicago Data Portal API
# (Socrata SODA, dataset v6vf-nfxy = "311 Service Requests") and append them
# to the cleaned request file.
#
# How it works
#   * Start from data/requests.rds (or the original extract the first time).
#   * Re-download everything created in the last REFRESH_DAYS days, plus all
#     newer requests. The overlap window picks up status changes (requests
#     that were Open last month and are Completed now).
#   * Apply THE SAME cleaning as the original extract, then replace any
#     overlapping SR_NUMBERs with the fresh copies.
#
# !! Check the two filters below against your original cleaning script. They
#    must match exactly, or new months will not be comparable to old ones.
#      - request type: SR_TYPE contains "rodent" (case-insensitive)
#      - duplicates : rows flagged duplicate = true are dropped
#
# Optional: set an app token to avoid throttling. Get one free from the data
# portal (Developer Settings), then either set SOCRATA_APP_TOKEN in
# ~/.Renviron locally, or add it as a GitHub Actions secret.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(httr2)
  library(here)
})

DATASET      <- "v6vf-nfxy"
REFRESH_DAYS <- 90
PAGE_SIZE    <- 50000
out_file     <- here("data", "requests.rds")

old <- if (file.exists(out_file)) readRDS(out_file) else
  readRDS(here("data-raw", "chicago_rodents_2022_2026.rds"))
since <- as.Date(max(old$CREATED_DATE_PARSED)) - days(REFRESH_DAYS)
cat("Existing requests:", nrow(old), "| latest:", format(max(old$CREATED_DATE_PARSED)),
    "| refreshing from", format(since), "\n")

# ---- Query -------------------------------------------------------------------
fields <- c("sr_number", "sr_type", "status", "origin", "created_date", "closed_date",
            "duplicate", "community_area", "ward", "zip_code", "latitude", "longitude",
            "street_address")
where <- sprintf(paste0("upper(sr_type) like '%%RODENT%%' AND ",
                        "(duplicate IS NULL OR duplicate = false) AND ",
                        "created_date >= '%sT00:00:00'"), format(since))

fetch_page <- function(offset) {
  req <- request(sprintf("https://data.cityofchicago.org/resource/%s.csv", DATASET)) |>
    req_url_query(`$select` = paste(fields, collapse = ","),
                  `$where`  = where,
                  `$order`  = "sr_number",
                  `$limit`  = PAGE_SIZE,
                  `$offset` = offset) |>
    req_retry(max_tries = 5, backoff = ~ 10) |>
    req_timeout(300)
  token <- Sys.getenv("SOCRATA_APP_TOKEN")
  if (nzchar(token)) req <- req |> req_headers(`X-App-Token` = token)
  resp <- req_perform(req)
  read_csv(resp_body_string(resp), col_types = cols(.default = col_character()))
}

pages <- list(); offset <- 0
repeat {
  pg <- fetch_page(offset)
  pages[[length(pages) + 1]] <- pg
  cat("  fetched", nrow(pg), "rows at offset", offset, "\n")
  if (nrow(pg) < PAGE_SIZE) break
  offset <- offset + PAGE_SIZE
}
raw_new <- bind_rows(pages)

# ---- Clean to the same 13-column format as the original extract ---------------
clean_api <- function(x) {
  if (nrow(x) == 0) return(old[0, ])
  x %>%
    transmute(
      SR_NUMBER           = sr_number,
      STATUS              = status,
      ORIGIN              = origin,
      CREATED_DATE_PARSED = ymd_hms(created_date, tz = "UTC", truncated = 3),
      # original extract stores CLOSED_DATE as text "11/23/2026 08:35:21 AM"
      CLOSED_DATE         = if_else(is.na(closed_date), NA_character_,
                                    format(ymd_hms(closed_date, tz = "UTC", truncated = 3),
                                           "%m/%d/%Y %I:%M:%S %p")),
      CREATED_HOUR        = hour(CREATED_DATE_PARSED),
      CREATED_DAY_OF_WEEK = wday(CREATED_DATE_PARSED),   # 1 = Sunday, matches original extract
      CREATED_MONTH       = month(CREATED_DATE_PARSED),
      COMMUNITY_AREA      = as.numeric(community_area),
      WARD                = as.numeric(ward),
      ZIP_CODE            = as.numeric(zip_code),
      LATITUDE            = as.numeric(latitude),
      LONGITUDE           = as.numeric(longitude),
      STREET_ADDRESS      = street_address
    ) %>%
    filter(!is.na(CREATED_DATE_PARSED)) %>%
    distinct(SR_NUMBER, .keep_all = TRUE)
}
new <- clean_api(raw_new)

combined <- old %>%
  mutate(across(c(STATUS, ORIGIN), as.character)) %>%
  filter(!SR_NUMBER %in% new$SR_NUMBER) %>%
  bind_rows(new) %>%
  mutate(STATUS = factor(STATUS), ORIGIN = factor(ORIGIN)) %>%
  arrange(desc(CREATED_DATE_PARSED))

# Sanity checks before overwriting anything
stopifnot(nrow(combined) >= nrow(old) * 0.99,           # never silently lose data
          !any(duplicated(combined$SR_NUMBER)))
cat(sprintf("Pulled %d rows (%d new SR numbers). Total now %d, latest %s\n",
            nrow(new), sum(!new$SR_NUMBER %in% old$SR_NUMBER), nrow(combined),
            format(max(combined$CREATED_DATE_PARSED))))

dir.create(here("data"), showWarnings = FALSE)
saveRDS(combined, out_file)
