# 01_scrape_majors_draw_odds.R
# Harvests:
#   1. 2026/27 PDC World Championship 128-player draw (Wikipedia)
#   2. Live PDC Order of Merit (dartsrankings.com)
#   3. Official PDC player profiles (participants API)
#   4. PDC TV Major match results + 3DA (Mastercaller, 2022-2026)
#   5. Live Betfair World Championship match & outright odds (oddsdata)

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
raw_odds_dir <- file.path(pkg_root, "data-raw/raw/odds")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(raw_odds_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Official 2026/27 WC 128-player draw
cli_h1("1. Fetching 2026/27 PDC World Championship draw")
draw_2027 <- wc_fetch_draw(2027L)
stopifnot(nrow(draw_2027) == 128L, sum(is.na(draw_2027$player_name)) == 0L)
write_parquet(draw_2027, file.path(cache_dir, "wc2027_draw.parquet"))
cli_alert_success("Saved 128-player WC 2027 draw ({sum(!is.na(draw_2027$seed))} seeds).")

# 2. Live PDC Order of Merit
cli_h1("2. Fetching live PDC Order of Merit")
oom <- dr_order_of_merit()
write_parquet(oom, file.path(cache_dir, "pdc_oom.parquet"))
cli_alert_success("Saved {nrow(oom)} Order of Merit rankings.")

# 3. Official PDC participants
cli_h1("3. Fetching official PDC participant profiles")
pdc_players <- pdc_fetch_participants(max_pages = 250L, delay = 0.1,
                                      raw_dir = file.path(pkg_root, "data-raw/raw/pdc_participants"))
write_parquet(pdc_players, file.path(cache_dir, "pdc_participants.parquet"))
cli_alert_success("Saved {nrow(pdc_players)} official PDC participant profiles.")
missing_draw <- setdiff(draw_2027$player_key, pdc_players$player_key)
if (length(missing_draw) > 0L) {
  # Loud but non-fatal: 04 only uses this file for DOB/country and handles gaps,
  # and a name-key mismatch (accents, suffixes) must not block ratings publishing.
  # cli_alert_warning prints immediately (R defers warning() to the end of the run).
  cli_alert_warning("{length(missing_draw)} of 128 WC draw players missing from PDC participants (DOB/country will be NA): {paste(head(missing_draw, 10), collapse = ', ')}")
}

# 4. Mastercaller PDC TV Majors (2022 through next calendar edition year for Dec-Jan WC)
max_mc_yr <- as.integer(format(Sys.Date(), "%Y")) + 1L
cli_h1("4. Scraping Mastercaller PDC TV Majors (2022-{max_mc_yr})")
slugs <- names(mc_pdc_major_slugs())
years <- 2022:max_mc_yr
mc_list <- list()
for (sl in slugs) {
  for (yr in years) {
    res <- tryCatch(mc_tournament_results(sl, yr, tier = "major_tv"), error = function(e) NULL)
    if (!is.null(res) && nrow(res) > 0L) {
      mc_list[[length(mc_list) + 1L]] <- res
      cli_alert_info("  {sl} {yr}: {nrow(res)} matches ({sum(!is.na(res$p1_avg))} w/ avg)")
    }
    Sys.sleep(0.15)
  }
}
if (length(mc_list) > 0L) {
  mc_matches <- bind_rows(mc_list) |>
    mutate(match_id = sprintf("mc_%s_%d_%04d", tournament, year, row_number()))
  if (nrow(mc_matches) >= 1500L || !file.exists(file.path(cache_dir, "mastercaller_majors.parquet"))) {
    write_parquet(mc_matches, file.path(cache_dir, "mastercaller_majors.parquet"))
    cli_alert_success("Saved {nrow(mc_matches)} Mastercaller TV Major matches ({min(mc_matches$match_date, na.rm=TRUE)} to {max(mc_matches$match_date, na.rm=TRUE)}).")
  } else {
    cli_alert_warning("Mastercaller returned only {nrow(mc_matches)} matches; keeping existing cached mastercaller_majors.parquet.")
  }
} else if (file.exists(file.path(cache_dir, "mastercaller_majors.parquet"))) {
  cli_alert_warning("Mastercaller returned 0 matches (rate-limited/unavailable on runner); keeping existing cached mastercaller_majors.parquet.")
} else {
  cli_abort("Mastercaller returned 0 matches and no cached mastercaller_majors.parquet exists.")
}

# 5. Live Betfair odds via oddsdata (eventTypeId = 3503 for Darts)
cli_h1("5. Fetching live Betfair Darts markets via oddsdata")
if (requireNamespace("oddsdata", quietly = TRUE)) {
  bfm <- oddsdata::bf_search(3503, store = raw_odds_dir)
  cli_alert_info("Found {nrow(bfm)} Betfair darts markets.")
  if (nrow(bfm) > 0L) {
    write_parquet(tibble::as_tibble(bfm), file.path(cache_dir, "betfair_markets.parquet"))
    # Fetch prices in chunks of 5 market IDs (Betfair API rejects TOO_MUCH_DATA on large batches)
    mids <- unique(bfm$market_id)
    chunks <- split(mids, ceiling(seq_along(mids) / 5L))
    bfp_list <- lapply(chunks, function(ch) {
      Sys.sleep(0.15)
      tryCatch(oddsdata::bf_prices(ch, store = raw_odds_dir), error = function(e) {
        # Fallback to single-market fetch if chunk includes 128-runner outright market
        dplyr::bind_rows(lapply(ch, function(one_id) {
          tryCatch(oddsdata::bf_prices(one_id, store = raw_odds_dir), error = function(e2) NULL)
        }))
      })
    })
    bfp <- dplyr::bind_rows(bfp_list)
    if (nrow(bfp) > 0L) {
      bf_probs <- oddsdata::implied_probs(bfp)
      write_parquet(tibble::as_tibble(bf_probs), file.path(cache_dir, "betfair_prices.parquet"))
      cli_alert_success("Saved {nrow(bf_probs)} Betfair price rows across {length(unique(bf_probs$market_id))} markets.")
    }
  }
} else {
  cli_alert_warning("oddsdata package not installed; skipping Betfair fetch.")
}
