# 01c_backfill_2019_2024_history.R
# Backfills Mastercaller PDC TV Majors (2019-2021) and European Tour (2021-2024)
# plus checks DartConnect 2021-2022 archive so 2021-2026 Betfair closing-line
# backtesting has deep, strictly pre-match history!

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")

# 1. Mastercaller TV Majors 2019-2021
mc_file <- file.path(cache_dir, "mastercaller_majors_2019_2021.parquet")
if (!file.exists(mc_file)) {
  cli_h1("1. Backfilling Mastercaller PDC TV Majors (2019-2021)")
  slugs <- names(mc_pdc_major_slugs())
  mc_old <- list()
  for (sl in slugs) {
    for (yr in 2019:2021) {
      res <- tryCatch(mc_tournament_results(sl, yr, tier = "major_tv"), error = function(e) NULL)
      if (!is.null(res) && nrow(res) > 0L) {
        mc_old[[length(mc_old) + 1L]] <- res
        cli_alert_info("  Major {sl} {yr}: {nrow(res)} matches")
      }
      Sys.sleep(0.12)
    }
  }
  mc_backfill <- bind_rows(mc_old) |>
    mutate(match_id = sprintf("mc_%s_%d_%04d", tournament, year, row_number()))
  write_parquet(mc_backfill, mc_file)
  cli_alert_success("Saved {nrow(mc_backfill)} Mastercaller TV Major matches (2019-2021).")
} else {
  cli_alert_info("Cached Mastercaller Majors 2019-2021 already present ({nrow(read_parquet(mc_file))} matches).")
}

# 2. Mastercaller European Tour 2021-2024
et_file <- file.path(cache_dir, "mastercaller_eurotour_2021_2024.parquet")
if (!file.exists(et_file)) {
  cli_h1("2. Backfilling Mastercaller European Tour (2021-2024)")
  et_slugs <- c(
    "belgian-darts-open", "european-darts-trophy", "international-darts-open",
    "german-darts-grand-prix", "austrian-darts-open", "european-darts-grand-prix",
    "dutch-darts-championship", "european-darts-open", "baltic-sea-darts-open",
    "flanders-darts-trophy", "czech-darts-open", "hungarian-darts-trophy",
    "swiss-darts-trophy", "german-darts-championship", "poland-darts-open",
    "slovak-darts-open", "german-darts-open", "gibraltar-darts-trophy",
    "european-darts-matchplay"
  )
  et_old <- list()
  for (sl in et_slugs) {
    for (yr in 2021:2024) {
      res <- tryCatch(mc_tournament_results(sl, yr, tier = "euro_tour"), error = function(e) NULL)
      if (!is.null(res) && nrow(res) > 0L) {
        et_old[[length(et_old) + 1L]] <- res
        cli_alert_info("  ET {sl} {yr}: {nrow(res)} matches")
      }
      Sys.sleep(0.10)
    }
  }
  et_backfill <- bind_rows(et_old) |>
    mutate(match_id = sprintf("mc_et_%s_%d_%04d", tournament, year, row_number()))
  write_parquet(et_backfill, et_file)
  cli_alert_success("Saved {nrow(et_backfill)} Mastercaller Euro Tour matches (2021-2024).")
} else {
  cli_alert_info("Cached Mastercaller Euro Tour 2021-2024 already present ({nrow(read_parquet(et_file))} matches).")
}

# Note: DartConnect /api/event/{id}/matches only retains completed match records
# from 2024 onward (2020-2023 archive slugs return completed=[]), so 2021-2023
# pre-match ratings rely on Mastercaller TV Majors (2019-2023) + Euro Tour (2021-2023),
# while 2024-2026 combine Mastercaller TV/ET + DartConnect ProTour/floor + PBP.
cli_alert_success("Historical Mastercaller backfill complete (Majors 2019-2021 + Euro Tour 2021-2024).")
