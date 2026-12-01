pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

# Check Mastercaller European Tour slugs (2025-2026)
et_slugs <- c(
  "belgian-darts-open", "european-darts-trophy", "international-darts-open",
  "german-darts-grand-prix", "austrian-darts-open", "european-darts-grand-prix",
  "dutch-darts-championship", "european-darts-open", "baltic-sea-darts-open",
  "flanders-darts-trophy", "czech-darts-open", "hungarian-darts-trophy",
  "swiss-darts-trophy", "german-darts-championship", "poland-darts-open",
  "slovak-darts-open"
)

found <- list()
for (sl in et_slugs) {
  for (yr in 2025:2026) {
    res <- tryCatch(mc_tournament_results(sl, yr, tier = "euro_tour"), error = function(e) NULL)
    if (!is.null(res) && nrow(res) > 0L) {
      found[[length(found) + 1L]] <- res
      cli_alert_info("  ET {sl} {yr}: {nrow(res)} matches")
    }
    Sys.sleep(0.1)
  }
}
if (length(found) > 0L) {
  et_df <- bind_rows(found) |>
    mutate(match_id = sprintf("mc_et_%s_%d_%04d", tournament, year, row_number()))
  write_parquet(et_df, file.path(cache_dir, "mastercaller_eurotour.parquet"))
  cli_alert_success("Saved {nrow(et_df)} Mastercaller European Tour matches (2025-2026)!")
} else {
  cli_alert_warning("No European Tour pages found on Mastercaller.")
}
