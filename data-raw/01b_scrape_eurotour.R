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
n_failed <- 0L
for (sl in et_slugs) {
  for (yr in 2025:2026) {
    res <- tryCatch(mc_tournament_results(sl, yr, tier = "euro_tour"), error = function(e) { n_failed <<- n_failed + 1L; NULL })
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
  et_path <- file.path(cache_dir, "mastercaller_eurotour.parquet")
  n_cached <- if (file.exists(et_path)) nrow(read_parquet(et_path)) else 0L
  # Keep the cached baseline when fetches failed and the new result is smaller:
  # the workflow uploads this file back to R2 _cache, so a partial write would
  # replace the good copy.
  if (n_failed > 0L && nrow(et_df) < n_cached) {
    cli_alert_warning("{n_failed} slug/year fetches failed and only {nrow(et_df)} < {n_cached} cached rows came back; keeping existing cache.")
  } else {
    write_parquet(et_df, et_path)
    cli_alert_success("Saved {nrow(et_df)} Mastercaller European Tour matches (2025-2026); {n_failed} fetch error(s).")
  }
} else {
  cli_alert_warning("No European Tour pages found on Mastercaller.")
}
