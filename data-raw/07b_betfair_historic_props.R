# 07b_betfair_historic_props.R
# Pulls Betfair Historical Exchange closing prices for Darts prop markets:
#   - MOST_180S (Player 1 / Player 2 / Tie — 100% Darts-exclusive!)
#   - CORRECT_SCORE (Exact set/leg scoreline markets — filtered to Darts eventIds!)
# Personal Use Only — stays strictly local (gitignored).

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

raw_dir   <- file.path(pkg_root, "data-raw/raw/betfair_historic_props")
cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

from_d <- "2024-12-01"
to_d   <- "2026-11-30"

cli_h1("1. Listing Darts MOST_180S & CORRECT_SCORE markets ({from_d}..{to_d})")
f_180 <- bf_historic_list_files(
  from_date = from_d, to_date = to_d,
  sport = "Other Sports", plan = "Basic Plan",
  market_types = "MOST_180S", file_types = "M"
)
darts_eids <- unique(bf_extract_event_ids(f_180))
cli_alert_success("Found {length(f_180)} MOST_180S files across {length(darts_eids)} Darts events.")

f_cs_all <- bf_historic_list_files(
  from_date = from_d, to_date = to_d,
  sport = "Other Sports", plan = "Basic Plan",
  market_types = "CORRECT_SCORE", file_types = "M"
)
f_cs <- f_cs_all[bf_extract_event_ids(f_cs_all) %in% darts_eids]
cli_alert_success("Filtered {length(f_cs_all)} CORRECT_SCORE files -> {length(f_cs)} pure Darts CORRECT_SCORE files.")

target_files <- unique(c(f_180, f_cs))
cli_h1("2. Downloading {length(target_files)} Darts prop markets in parallel")
bf_historic_download_files(
  target_files, dest_dir = raw_dir, darts_only = TRUE,
  max_active = 8L, chunk_size = 80L, chunk_delay = 0.25
)

cli_h1("3. Parsing MOST_180S & CORRECT_SCORE pre-off closing prices")
props_closing <- bf_parse_historic_dir(raw_dir, event_type_id = "3503")
write_parquet(props_closing, file.path(cache_dir, "betfair_historic_props_closing.parquet"))
cli_alert_success(
  "Saved {nrow(props_closing)} runner rows across {length(unique(props_closing$market_id))} Darts prop markets!"
)
print(props_closing |> count(market_type, sort = TRUE))
