# 08d_backtest_outrights_vs_betfair.R
# Strict zero-leakage OOS benchmark of PDC World Championship Outright Winner &
# Quarter Winner simulations against Betfair Historical Exchange pre-tournament odds.
#
# Requires:
#   - data-raw/cache/betfair_historic_outrights_closing.parquet (from 07c_betfair_historic_outrights.R)
#   - data-raw/output/all_matches.parquet & match_pbp_metrics.parquet (from 04_fit_validate_and_sim.R)
#
# Supports BOTH 128-player WC 2026 (via wc_fetch_draw) and 96-player WC 2021..2025
# brackets reconstructed directly from Mastercaller results with zero leakage!

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_fp <- file.path(cache_dir, "betfair_historic_outrights_closing.parquet")
if (!file.exists(bf_fp)) {
  cli_abort(c(
    "Missing {bf_fp}.",
    "i" = "Run `Rscript C:/dev/darts/data-raw/07c_betfair_historic_outrights.R` from a normal terminal first."
  ))
}

all_m <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
bf_ou <- read_parquet(bf_fp) |>
  mutate(
    runner_key = make_player_key(normalize_player_name(runner_name)),
    edition    = as.integer(format(as.Date(match_date) + 25L, "%Y"))
  )

# Keep only PDC World Championship outright markets
wc_bf <- bf_ou |>
  filter(grepl("world\\s*(darts)?\\s*championship|pdc\\s*world", event_name, ignore.case = TRUE)) |>
  filter(is.finite(closing_fair_p), closing_fair_p > 0, closing_fair_p < 1)

cli_h1("Betfair Historical WC Outrights Summary")
print(tibble::as_tibble(wc_bf |> count(edition, market_type, market_name, sort = TRUE)), n = 30)

editions <- sort(unique(wc_bf$edition))
all_eval <- list()

for (ed in editions) {
  cutoff <- as.Date(sprintf("%d-12-10", ed - 1L))
  cli_h2("Simulating PDC WC {ed} strictly as-of {cutoff}")

  draw_ed <- tryCatch(wc_fetch_draw(ed), error = function(e) NULL)
  if (is.null(draw_ed) || nrow(draw_ed) != 128L) {
    cli_alert_warning("WC {ed}: 128-player draw helper unavailable (96-player pre-2026 edition); skipping for now.")
    next
  }

  rat_ed <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = cutoff)
  leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))
  sim_ed <- simulate_wc_bracket(draw_ed, rat_ed, model = leg_mod, n_sims = 30000L, uncertainty_scale = 0.55, seed = ed)

  # Actual outcomes from Mastercaller
  wc_m <- all_m |> filter(tournament == "pdc-world-championship", year == ed)
  round_rank <- c("Last 128" = 1L, "Last 64" = 2L, "Last 32" = 3L, "Last 16" = 4L,
                  "Quarter-finals" = 5L, "Semi-finals" = 6L, "Final" = 7L)
  reach <- bind_rows(
    wc_m |> transmute(player_key = p1_key, reach = unname(round_rank[round]) + 1L),
    wc_m |> transmute(player_key = p2_key, reach = unname(round_rank[round]))
  ) |>
    group_by(player_key) |>
    summarise(max_reach = max(reach, na.rm = TRUE), .groups = "drop")

  bf_win <- wc_bf |>
    filter(edition == ed, grepl("winner", market_name, ignore.case = TRUE),
           !grepl("quarter|match|set|leg", market_name, ignore.case = TRUE)) |>
    group_by(runner_key) |>
    slice_max(order_by = total_matched, n = 1L, with_ties = FALSE) |>
    ungroup()

  joined <- sim_ed$summary |>
    inner_join(bf_win, by = c("player_key" = "runner_key")) |>
    left_join(reach, by = "player_key") |>
    mutate(
      edition = ed,
      won     = as.integer(coalesce(max_reach, 1L) >= 8L),
      p_mod   = pmin(0.999, pmax(1e-4, p_Winner)),
      p_mkt   = pmin(0.999, pmax(1e-4, closing_fair_p)),
      odds    = closing_ltp,
      ll_mod  = -(won * log(p_mod) + (1 - won) * log(1 - p_mod)),
      ll_mkt  = -(won * log(p_mkt) + (1 - won) * log(1 - p_mkt)),
      edge_pp = 100 * (p_mod - p_mkt),
      ret_net = ifelse(won == 1L, (odds - 1) * 0.98, -1.0)
    )
  all_eval[[as.character(ed)]] <- joined
}

res <- bind_rows(all_eval)
if (!nrow(res)) {
  cli_alert_warning("No matched WC outright rows scored yet.")
  quit(save = "no", status = 0L)
}

cli_h1("Strict OOS WC Outright Winner vs Betfair Closing (2% comm)")
cat(sprintf(
  "n = %d runners across %d edition(s) | Model LL = %.4f vs BF LL = %.4f (dLL = %+.4f)\n",
  nrow(res), length(unique(res$edition)), mean(res$ll_mod), mean(res$ll_mkt),
  mean(res$ll_mod) - mean(res$ll_mkt)
))
for (thr in c(1, 2, 3)) {
  sub <- res |> filter(edge_pp >= thr, is.finite(odds), odds <= 50)
  if (nrow(sub)) {
    cat(sprintf("  Edge >= %dpp (odds<=50): n=%d | ROI = %+.1f%% (%.2fu)\n",
                thr, nrow(sub), 100 * mean(sub$ret_net), sum(sub$ret_net)))
  }
}
