# 07_betfair_historic_closing.R
# Fast smart pull of Darts (eventTypeId = 3503) pre-off Exchange closing prices
# from Betfair Historical Data Basic tier (free!).
#
# Smart trick: Instead of downloading all 75,000 "Other Sports" MATCH_ODDS files
# (which include NBA/NFL/Snooker/Rugby/Politics), we first query Betfair's
# DownloadListOfFiles for Darts-exclusive market types (e.g. 180s / CHECKOUT /
# KING_OF_THE_OCHE / LEG_HANDICAP) to get the exact list of Darts eventIds in
# ~5 seconds, then download ONLY the MATCH_ODDS & SET_BETTING files matching
# those Darts eventIds!
#
# Personal Use Only — outputs stay strictly local (gitignored, never uploaded to R2).

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

raw_dir   <- file.path(pkg_root, "data-raw/raw/betfair_historic")
cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

if (nzchar(Sys.getenv("BETFAIR_SSOID"))) {
  cli_h1("1. Discovering Darts-exclusive market types in Betfair Other Sports")
  opts <- bf_historic_collection_options("2025-12-10", "2025-12-31")
  mtypes <- opts$marketTypesCollection
  mtype_names <- if (is.data.frame(mtypes)) mtypes$name else as.character(mtypes)

  # Identify Darts-exclusive market types (180s, checkout, oche, 9-darter, legs, etc.)
  darts_mtypes <- grep("180|CHECKOUT|OCHE|DART|LEG", mtype_names, value = TRUE, ignore.case = TRUE)
  cli_alert_info("Found {length(mtype_names)} total Other Sports market types; Darts-exclusive markers: {paste(darts_mtypes, collapse = ', ')}")

  from_d <- "2021-01-01"
  to_d   <- "2026-11-30"

  if (length(darts_mtypes) > 0L) {
    cli_h1("2. Fetching exact Darts eventIds via Darts-exclusive market types ({from_d}..{to_d})")
    marker_files <- bf_historic_list_files(
      from_date = from_d, to_date = to_d,
      sport = "Other Sports", plan = "Basic Plan",
      market_types = darts_mtypes, file_types = "M"
    )
    darts_eids <- unique(bf_extract_event_ids(marker_files))
    cli_alert_success("Identified {length(darts_eids)} exact Darts events across {from_d}..{to_d}!")

    cli_h1("3. Intersecting with MATCH_ODDS & CORRECT_SCORE file manifest")
    all_mo <- bf_historic_list_files(
      from_date = from_d, to_date = to_d,
      sport = "Other Sports", plan = "Basic Plan",
      market_types = "MATCH_ODDS", file_types = "M"
    )
    mo_eids <- bf_extract_event_ids(all_mo)
    darts_mo <- all_mo[mo_eids %in% darts_eids]
    cli_alert_success(
      "Filtered {length(all_mo)} Other Sports files -> {length(darts_mo)} Darts MATCH_ODDS/SET_BETTING files ({round(100 * length(darts_mo) / max(1, length(all_mo)), 1)}%)!"
    )

    if (length(darts_mo) > 0L) {
      cli_h1("4. Downloading {length(darts_mo)} Darts market files in parallel")
      bf_historic_download_files(darts_mo, dest_dir = raw_dir, darts_only = TRUE, max_active = 8L, chunk_size = 80L, chunk_delay = 0.25)
    }
  } else {
    cli_alert_warning("No Darts-exclusive market type matched regex! All market types in Dec 2025:")
    print(sort(mtype_names))
    stop("Inspect printed market types and update darts_mtypes filter.")
  }
} else {
  cli_alert_info("BETFAIR_SSOID not set; parsing any local .tar/.bz2 files in {raw_dir}.")
}

cli_h1("5. Parsing Darts (eventTypeId=3503) pre-off closing prices")
closing <- bf_parse_historic_dir(raw_dir, event_type_id = "3503")
if (nrow(closing) == 0L) {
  cli_abort("No Darts closing-line markets found in {raw_dir}.")
}
write_parquet(closing, file.path(cache_dir, "betfair_historic_closing.parquet"))
cli_alert_success(
  "Saved {nrow(closing)} runner rows across {length(unique(closing$market_id))} Darts markets ({min(closing$match_date, na.rm=TRUE)} to {max(closing$match_date, na.rm=TRUE)})."
)
print(closing |> count(market_type, sort = TRUE))
