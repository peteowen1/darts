# 07_betfair_historic_closing.R
# Downloads (via free Betfair Historical Data API using $env:BETFAIR_SSOID) and/or
# parses local .tar/.bz2 archives in data-raw/raw/betfair_historic/ into strictly
# local closing Exchange odds for Darts (eventTypeId = 3503), then runs the
# Model vs Betfair Closing Line Diagnostic Suite!
#
# Personal Use Only — outputs stay strictly local (gitignored, never uploaded to R2).

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

raw_dir   <- file.path(pkg_root, "data-raw/raw/betfair_historic")
cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

# 1. If BETFAIR_SSOID is set, query & download 2024-12-01..2026-11-30 Darts markets via API
if (nzchar(Sys.getenv("BETFAIR_SSOID"))) {
  cli_h1("1. Querying Betfair Historical Data API (Other Sports -> Darts 3503)")
  md <- bf_historic_my_data()
  cli_alert_success("Authenticated! Account has {nrow(md)} historical data packages.")

  files <- bf_historic_list_files(
    from_date = "2024-12-01",
    to_date   = "2026-11-30",
    sport     = "Other Sports",
    plan      = "Basic Plan",
    market_types = c("MATCH_ODDS", "SET_BETTING"),
    file_types   = "M"
  )
  cli_alert_info("Found {length(files)} candidate Other Sports MATCH_ODDS/SET_BETTING market files.")
  if (length(files) > 0L) {
    bf_historic_download_files(files, dest_dir = raw_dir, darts_only = TRUE)
  }
} else {
  cli_alert_info("BETFAIR_SSOID not set; parsing any local .tar/.bz2 files in {raw_dir}.")
}

# 2. Parse all local Darts .bz2 / .tar files
cli_h1("2. Parsing Darts (eventTypeId=3503) pre-off closing prices")
closing <- bf_parse_historic_dir(raw_dir, event_type_id = "3503")
if (nrow(closing) == 0L) {
  cli_abort("No Darts closing-line markets found in {raw_dir}. Set BETFAIR_SSOID or drop .tar files first.")
}
write_parquet(closing, file.path(cache_dir, "betfair_historic_closing.parquet"))
cli_alert_success(
  "Saved {nrow(closing)} runner rows across {length(unique(closing$market_id))} Darts markets ({min(closing$match_date, na.rm=TRUE)} to {max(closing$match_date, na.rm=TRUE)})."
)
print(closing |> count(market_type, sort = TRUE))
