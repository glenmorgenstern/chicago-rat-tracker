# 00b_backfill_addresses.R -- run ONCE (locally or via the workflow) to add street
# addresses to requests already in data/requests.rds. The original extract had
# no address column; 00_fetch_new_data.R pulls addresses for new requests.
# Addresses are used to label chronic locations (R/18) in the ward reports.

suppressPackageStartupMessages({ library(tidyverse); library(httr2); library(here) })
f   <- here("data", "requests.rds")
req <- readRDS(f)
if (!"STREET_ADDRESS" %in% names(req)) req$STREET_ADDRESS <- NA_character_
need <- req %>% filter(is.na(STREET_ADDRESS))
cat("Requests without an address:", nrow(need), "\n")
since <- format(as.Date(min(need$CREATED_DATE_PARSED)))

page <- function(offset) {
  r <- request("https://data.cityofchicago.org/resource/v6vf-nfxy.csv") |>
    req_url_query(`$select` = "sr_number,street_address",
                  `$where`  = sprintf("upper(sr_type) like '%%RODENT%%' AND created_date >= '%sT00:00:00'", since),
                  `$order`  = "sr_number", `$limit` = 50000, `$offset` = offset) |>
    req_retry(max_tries = 5, backoff = ~ 10) |> req_timeout(300)
  tok <- Sys.getenv("SOCRATA_APP_TOKEN"); if (nzchar(tok)) r <- r |> req_headers(`X-App-Token` = tok)
  read_csv(resp_body_string(req_perform(r)), col_types = cols(.default = col_character()))
}
got <- list(); off <- 0
repeat { p <- page(off); got[[length(got) + 1]] <- p; cat("  fetched", nrow(p), "\n")
         if (nrow(p) < 50000) break; off <- off + 50000 }
addr <- bind_rows(got) %>% distinct(sr_number, .keep_all = TRUE)

req <- req %>% left_join(addr, by = c("SR_NUMBER" = "sr_number")) %>%
  mutate(STREET_ADDRESS = coalesce(STREET_ADDRESS, street_address)) %>% select(-street_address)
stopifnot(nrow(req) == nrow(readRDS(f)))
cat(sprintf("Addresses now present for %.1f%% of requests\n", 100 * mean(!is.na(req$STREET_ADDRESS))))
saveRDS(req, f)
