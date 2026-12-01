# 01d_scrape_worldseries.R
# Discovers and scrapes Mastercaller PDC World Series of Darts & extra TV events (2021-2026):
# Nordic, Australian, New Zealand, Bahrain, NSW, US, Poland, Dutch Masters, Women's World Matchplay, etc.
# Saves to data-raw/cache/mastercaller_worldseries.parquet.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(rvest)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_file  <- file.path(cache_dir, "mastercaller_worldseries.parquet")

# 1. Discover exact World Series / Women's / Masters slugs from Mastercaller tournament index
cli_h1("1. Discovering Mastercaller World Series & extra TV slugs")
base_slugs <- c(
  "nordic-darts-masters", "australian-darts-masters", "new-zealand-darts-masters",
  "bahrain-darts-masters", "new-south-wales-darts-masters", "queensland-darts-masters",
  "us-darts-masters", "u-s-darts-masters", "poland-darts-masters", "dutch-darts-masters",
  "womens-world-matchplay", "betfred-womens-world-matchplay", "winmau-world-masters"
)

extra_slugs <- tryCatch({
  pg <- read_html("https://mastercaller.com/tournaments")
  hrefs <- pg |> html_elements("a[href*='/tournaments/']") |> html_attr("href")
  slugs <- unique(sub("^.*/tournaments/([^/?#]+).*$", "\\1", hrefs))
  grep("masters|world-series|matchplay|grand-slam|world-cup", slugs, value = TRUE, ignore.case = TRUE)
}, error = function(e) character())

# Exclude slugs already in mc_pdc_major_slugs()
already_maj <- names(mc_pdc_major_slugs())
cand_slugs <- setdiff(unique(c(base_slugs, extra_slugs)), already_maj)
cli_alert_info("Testing {length(cand_slugs)} candidate Mastercaller TV slugs across 2021-2026...")

rows <- list()
for (sl in cand_slugs) {
  for (yr in 2021:2026) {
    res <- tryCatch(mc_tournament_results(sl, yr, tier = "major_tv"), error = function(e) NULL)
    if (!is.null(res) && nrow(res) > 0L) {
      # Skip doubles/pairs formats (World Cup) where player names contain '/' or '&'
      if (mean(grepl("/|&", res$p1_name)) > 0.3) next
      rows[[length(rows) + 1L]] <- res
      cli_alert_info("  {sl} {yr}: {nrow(res)} matches")
    }
    Sys.sleep(0.10)
  }
}

ws_df <- bind_rows(rows)
if (nrow(ws_df) > 0L) {
  ws_df <- ws_df |>
    mutate(match_id = sprintf("mc_ws_%s_%d_%04d", tournament, year, row_number()))
  write_parquet(ws_df, out_file)
  cli_alert_success("Saved {nrow(ws_df)} Mastercaller World Series / extra TV matches (2021-2026)!")
  print(ws_df |> count(tournament, year) |> tidyr::pivot_wider(names_from = year, values_from = n, values_fill = 0L))
} else {
  cli_alert_warning("No World Series matches scraped.")
}
