# 07c_betfair_historic_outrights.R
# Pulls Betfair Historical Exchange pre-tournament prices for PDC World Championship
# Outright Winner, Quarter Winner, and To-Reach-Final markets (WC 2021..2026).
#
# Important: Tournament outrights live under tournament-level eventIds (NOT individual
# match eventIds from MOST_180S), so this script lists Dec-Jan WC windows directly and
# filters downloaded streams strictly to Darts (eventTypeId == "3503").
#
# Personal Use Only — stays strictly local (gitignored in data-raw/raw & data-raw/cache).
# Run from a normal terminal (with BETFAIR_CERT_PATH / BETFAIR_KEY_PATH set):
#   Rscript C:/dev/darts/data-raw/07c_betfair_historic_outrights.R

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)
library(oddsdata)
library(arrow)
library(dplyr)
library(cli)

raw_dir   <- file.path(pkg_root, "data-raw/raw/betfair_historic_outrights")
cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

cli_h1("1. Refreshing Betfair Historical session via certlogin")
bf_historic_login(persist = TRUE)

# PDC World Championship windows (Dec 1 -> Jan 10 for 2021..2026 editions)
wc_windows <- tibble::tribble(
  ~edition, ~from_d,      ~to_d,
  2021L,    "2020-12-01", "2021-01-10",
  2022L,    "2021-12-01", "2022-01-10",
  2023L,    "2022-12-01", "2023-01-10",
  2024L,    "2023-12-01", "2024-01-10",
  2025L,    "2024-12-01", "2025-01-10",
  2026L,    "2025-12-01", "2026-01-10"
)

cli_h1("2. Discovering outright / quarter / finalist market types across WC windows")
opts <- bf_historic_collection_options("2025-12-01", "2026-01-10", sport = "Other Sports", plan = "Basic Plan")
mtypes <- opts$marketTypesCollection
all_mt <- if (is.data.frame(mtypes)) as.character(mtypes$name) else as.character(mtypes)
outright_mt <- sort(unique(grep(
  "^(WINNER|OUTRIGHT|TOURNAMENT|QUARTER|FINAL|NAME_THE|TO_REACH|WINNING_QUARTER|SPECIAL)",
  all_mt, value = TRUE, ignore.case = TRUE
)))
cli_alert_info("Discovered {length(outright_mt)} candidate market types: {paste(outright_mt, collapse = ', ')}")

if (!length(outright_mt)) {
  cli_abort("No outright/quarter market types discovered in Betfair Basic Plan Other Sports.")
}

cli_h1("3. Listing candidate outright files across WC 2021..2026 windows")
all_files <- character()
for (i in seq_len(nrow(wc_windows))) {
  w <- wc_windows[i, ]
  for (mt in outright_mt) {
    fs <- tryCatch(bf_historic_list_files(
      from_date = w$from_d, to_date = w$to_d,
      sport = "Other Sports", plan = "Basic Plan",
      market_types = mt, file_types = "M"
    ), error = function(e) character())
    if (length(fs)) {
      cli_alert_info("  WC {w$edition} | {mt}: {length(fs)} Other Sports files")
      all_files <- c(all_files, fs)
    }
  }
}
target_files <- unique(all_files)
cli_alert_success("Total candidate files to inspect (filtered to Darts eventTypeId=3503 on download): {length(target_files)}")

cli_h1("4. Downloading Darts-only outright .bz2 files")
bf_historic_download_files(
  target_files, dest_dir = raw_dir, event_type_id = "3503",
  max_active = 8L, chunk_size = 80L, chunk_delay = 0.25
)

cli_h1("5. Parsing pre-tournament (pre-inPlay) outright prices")
# Note: bf_parse_historic_dir captures pre-inPlay open/close LTP before the first match goes live
out_df <- bf_parse_historic_dir(raw_dir, event_type_id = "3503")
out_fp <- file.path(cache_dir, "betfair_historic_outrights_closing.parquet")
write_parquet(out_df, out_fp)
cli_alert_success(
  "Saved {nrow(out_df)} runner rows across {length(unique(out_df$market_id))} Darts outright markets -> {out_fp}"
)
print(out_df |> count(market_type, sort = TRUE))
