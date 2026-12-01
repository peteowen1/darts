# 07b_betfair_historic_props.R
# Pulls Betfair Historical Exchange closing prices for Darts prop markets (2021-2026):
#   - MOST_180S (Player 1 / Player 2 / Tie — 100% Darts-exclusive!)
#   - CORRECT_SCORE (Exact set/leg scoreline markets — filtered to Darts eventIds!)
#   - Any additional Darts prop markets (HANDICAP, TOTAL_180S, HIGHEST_CHECKOUT, etc.)
# Personal Use Only — stays strictly local (gitignored).

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

raw_dir   <- file.path(pkg_root, "data-raw/raw/betfair_historic_props")
cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

from_d <- "2021-01-01"
to_d   <- "2026-11-30"

cli_h1("1. Discovering Darts prop market types ({from_d}..{to_d})")
opts <- bf_historic_collection_options(from_d, to_d, sport = "Other Sports", plan = "Basic Plan")
mtypes <- opts$marketTypesCollection
all_mt <- if (is.data.frame(mtypes)) as.character(mtypes$name) else as.character(mtypes)
darts_prop_mt <- base::intersect(
  all_mt,
  unique(c(
    "MOST_180S", "CORRECT_SCORE", "HANDICAP", "MATCH_HANDICAP", "ALT_HANDICAP",
    grep("180|CHECKOUT|OCHE|DART|LEG|HANDICAP", all_mt, value = TRUE, ignore.case = TRUE)
  ))
)
cli_alert_info("All Other Sports market types ({length(all_mt)}): {paste(all_mt, collapse=', ')}")
cli_alert_success("Selected Darts prop market types to inspect: {paste(darts_prop_mt, collapse=', ')}")

cli_h1("2. Listing Darts eventIds via MOST_180S ({from_d}..{to_d})")
f_180 <- bf_historic_list_files(
  from_date = from_d, to_date = to_d,
  sport = "Other Sports", plan = "Basic Plan",
  market_types = "MOST_180S", file_types = "M"
)
darts_eids <- unique(bf_extract_event_ids(f_180))
cli_alert_success("Found {length(f_180)} MOST_180S files across {length(darts_eids)} Darts events.")

other_mts <- setdiff(darts_prop_mt, "MOST_180S")
f_other <- character()
for (mt in other_mts) {
  f_all <- tryCatch(bf_historic_list_files(
    from_date = from_d, to_date = to_d,
    sport = "Other Sports", plan = "Basic Plan",
    market_types = mt, file_types = "M"
  ), error = function(e) character())
  f_keep <- f_all[bf_extract_event_ids(f_all) %in% darts_eids]
  cli_alert_info("  {mt}: {length(f_all)} Other Sports files -> {length(f_keep)} pure Darts files")
  f_other <- c(f_other, f_keep)
}

target_files <- unique(c(f_180, f_other))
cli_h1("3. Downloading {length(target_files)} Darts prop markets in parallel")
bf_historic_download_files(
  target_files, dest_dir = raw_dir, darts_only = TRUE,
  max_active = 8L, chunk_size = 80L, chunk_delay = 0.25
)

cli_h1("4. Parsing pre-off closing prices for all Darts prop markets")
props_closing <- bf_parse_historic_dir(raw_dir, event_type_id = "3503")
write_parquet(props_closing, file.path(cache_dir, "betfair_historic_props_closing.parquet"))
cli_alert_success(
  "Saved {nrow(props_closing)} runner rows across {length(unique(props_closing$market_id))} Darts prop markets ({min(props_closing$match_date, na.rm=TRUE)} to {max(props_closing$match_date, na.rm=TRUE)})!"
)
print(props_closing |> count(market_type, sort = TRUE))
