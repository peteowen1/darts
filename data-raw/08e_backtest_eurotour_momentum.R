# ==============================================================================
# 08e_backtest_eurotour_momentum.R
# Strictly Out-of-Sample Benchmark: Fri/Sat In-Tournament Live 3DA Momentum on
# PDC European Tour Sunday Finals (L16 -> QF -> SF -> Final) vs Betfair Closing!
#
# Motivation: European Tour Sunday is the ONLY losing segment in Model v6
# (-5.9% ROI, +0.0171 LL behind Betfair Close). Why? Standard 14-day expanding
# ratings miss a player throwing 104+ on Friday/Saturday at the exact same venue
# & stage before Sunday afternoon's L16 -> Final!
#
# Strictly causal: for each Euro Tour match on date d, compute each player's
# in-tournament prior matches (strictly match_date < d, within 3 days, same
# tournament/tier) average 3DA residual vs their pre-tournament avg_skill.
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(cli)
})

devtools::load_all("C:/dev/darts", quiet = TRUE)

pkg_root <- "C:/dev/darts"
cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_path <- file.path(cache_dir, "betfair_historic_closing.parquet")
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))
bf_raw  <- read_parquet(bf_path)

# Merge historical Euro Tour / Majors backfills (exact match to 08_model_vs_market_diagnostics.R)
extra_parts <- list()
for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    extra_parts[[length(extra_parts) + 1L]] <- read_parquet(fp) |>
      transmute(
        match_id = as.character(match_id), source = "mastercaller", tournament = as.character(tournament),
        year = as.integer(year), tier = as.character(tier), round = as.character(round),
        match_date = as.Date(match_date),
        p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
        p1_score = as.integer(p1_score), p1_avg = as.numeric(p1_avg),
        p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
        p2_score = as.integer(p2_score), p2_avg = as.numeric(p2_avg),
        is_sets = as.logical(is_sets)
      ) |>
      filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)
  }
}
if (length(extra_parts) > 0L) {
  all_m <- bind_rows(all_m, bind_rows(extra_parts)) |>
    distinct(match_id, .keep_all = TRUE) |>
    arrange(match_date)
}

logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
logit   <- function(p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); log(p / (1 - p)) }

# 1. Clean Betfair Closing 2-runner MATCH_ODDS (exact match to 08_model_vs_market_diagnostics.R)
bf_mo <- bf_raw |>
  filter(
    market_type == "MATCH_ODDS",
    !is.na(closing_fair_p),
    !is.na(won),
    !is.na(match_date),
    market_overround >= 0.90, market_overround <= 1.15
  ) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(as.Date(match_date)),
    k_lo = first(player_key), k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_odds_lo = first(closing_ltp), bf_odds_hi = last(closing_ltp),
    bf_won_lo = first(as.integer(won)),
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_prep <- all_m |>
  filter(!is.na(match_date), match_date >= min(bf_mo$bf_date) - 5L, p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    first_to = pmax(p1_score, p2_score)
  )

joined <- m_prep |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, m_won_lo == bf_won_lo) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

# Focus on European Tour matches (check both tier & tournament labels)
cat("Matched tier counts:\n"); print(joined |> count(tier, sort = TRUE))
et <- joined |> filter(grepl("euro", tier, ignore.case = TRUE) | grepl("euro|et\\d", tournament, ignore.case = TRUE))
cli_alert_success("Matched {nrow(et)} European Tour Betfair Closing markets ({min(et$match_date)} to {max(et$match_date)})")

# Pre-build per-player daily match history (strictly prior dates!) from all_m for Fri/Sat in-tournament 3DA
p_hist <- bind_rows(
  all_m |> transmute(match_date = as.Date(match_date), tournament, tier, player_key = p1_key, avg = as.numeric(p1_avg), won = as.integer(p1_score > p2_score)),
  all_m |> transmute(match_date = as.Date(match_date), tournament, tier, player_key = p2_key, avg = as.numeric(p2_avg), won = as.integer(p2_score > p1_score))
) |>
  filter(!is.na(match_date), is.finite(avg), avg >= 60, avg <= 130)

# Expanding 14-day OOS ratings + strictly-causal Fri/Sat in-tournament 3DA momentum!
win_dates <- seq(min(et$match_date), max(et$match_date), by = "14 days")
ep_sc <- leg_mod$epistemic_scale %||% 0.85
eta_sc <- leg_mod$eta_scale %||% 1.0
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc

rows <- list()
for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else max(et$match_date) + 1L
  sub <- et |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next
  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)
  sub_r <- sub |>
    left_join(rat |> select(k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta, cva_lo = finishing_cva, stg_lo = stage_delta, maj_lo = major_exp, sd_lo = rating_sd), by = "k_lo") |>
    left_join(rat |> select(k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta, cva_hi = finishing_cva, stg_hi = stage_delta, maj_hi = major_exp, sd_hi = rating_sd), by = "k_hi") |>
    mutate(
      avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
      bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
      cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
      stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
      maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
      sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
    )

  p_base <- numeric(nrow(sub_r))
  mom_diff <- numeric(nrow(sub_r))
  has_mom <- logical(nrow(sub_r))
  n_prior_lo <- integer(nrow(sub_r))
  n_prior_hi <- integer(nrow(sub_r))

  for (j in seq_len(nrow(sub_r))) {
    md <- as.Date(sub_r$match_date[j])
    # Strictly causal prior in-tournament matches: date in [md-3, md-1]
    h_lo <- p_hist |> filter(player_key == sub_r$k_lo[j], match_date >= md - 3L, match_date < md)
    h_hi <- p_hist |> filter(player_key == sub_r$k_hi[j], match_date >= md - 3L, match_date < md)
    n_prior_lo[j] <- nrow(h_lo)
    n_prior_hi[j] <- nrow(h_hi)
    # Empirical-Bayes shrunk in-tournament 3DA residual (prior weight k=3 matches)
    r_lo <- if (nrow(h_lo) > 0L) (sum(h_lo$avg - sub_r$avg_lo[j])) / (nrow(h_lo) + 3.0) else 0.0
    r_hi <- if (nrow(h_hi) > 0L) (sum(h_hi$avg - sub_r$avg_hi[j])) / (nrow(h_hi) + 3.0) else 0.0
    mom_diff[j] <- r_lo - r_hi
    has_mom[j] <- (nrow(h_lo) > 0L || nrow(h_hi) > 0L)

    eta <- eta_sc * (
      leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    fsd_tot <- sqrt(leg_mod$match_form_sd^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    p_base[j] <- prob_match_integrated(
      b0 = leg_mod$b0, eta_skill = eta, match_form_sd = fsd_tot,
      format = "legs", first_to = ft, first_to_legs = 3L
    )
  }
  sub_r$p_base <- p_base
  sub_r$mom_diff <- mom_diff
  sub_r$has_mom <- has_mom
  sub_r$n_prior_lo <- n_prior_lo
  sub_r$n_prior_hi <- n_prior_hi
  sub_r$wday <- weekdays(as.Date(sub_r$match_date))
  rows[[length(rows) + 1L]] <- sub_r
}

ev <- bind_rows(rows) |> filter(!is.na(p_base), !is.na(bf_p_lo))
ev$is_sun <- ev$wday == "Sunday" | (ev$n_prior_lo >= 1L & ev$n_prior_hi >= 1L)

eval_slice <- function(d, label, b_mom = 0.0) {
  p <- plogis(logit(d$p_base) + b_mom * d$mom_diff)
  ll_m <- logloss(d$m_won_lo, p)
  ll_b <- logloss(d$m_won_lo, d$bf_p_lo)
  bet_a <- (p - d$bf_p_lo) > 0.03 & !is.na(d$bf_odds_lo) & d$bf_odds_lo > 1.01 & d$bf_odds_lo <= 8
  bet_b <- (d$bf_p_lo - p) > 0.03 & !is.na(d$bf_odds_hi) & d$bf_odds_hi > 1.01 & d$bf_odds_hi <= 8
  pnl <- c(
    ifelse(d$m_won_lo[bet_a] == 1L, (d$bf_odds_lo[bet_a] - 1) * 0.98, -1),
    ifelse(d$m_won_lo[bet_b] == 0L, (d$bf_odds_hi[bet_b] - 1) * 0.98, -1)
  )
  roi <- if (length(pnl) > 0) 100 * mean(pnl) else NA_real_
  cat(sprintf("  %-32s b=%.2f | n=%3d | Mod %.4f vs BF %.4f (dLL %+.4f) | >=3pp: %3db %+5.1f%% (%+5.1fu)\n",
              label, b_mom, nrow(d), ll_m, ll_b, ll_m - ll_b, length(pnl), roi, sum(pnl)))
}

cli_h1("EURO TOUR ALL MATCHES (with strictly-causal Fri/Sat 3DA residual)")
cat(sprintf("Coverage of prior in-tournament Fri/Sat 3DA: %d / %d (%.1f%%) | Sunday/Late: %d\n",
            sum(ev$has_mom), nrow(ev), 100 * mean(ev$has_mom), sum(ev$is_sun)))
for (bm in c(0.0, 0.04, 0.08, 0.12, 0.16)) {
  eval_slice(ev, "Euro Tour ALL", bm)
}
cli_h1("EURO TOUR SUNDAY / LATE ROUNDS ONLY")
ev_sun <- ev |> filter(is_sun)
if (nrow(ev_sun) >= 20L) {
  for (bm in c(0.0, 0.04, 0.08, 0.12, 0.16)) {
    eval_slice(ev_sun, "Euro Tour Sunday/Late", bm)
  }
  # Strictly OOS check: fit slope on first half of dates, test on second half!
  med_dt <- stats::median(ev_sun$match_date)
  tr <- ev_sun |> filter(match_date <= med_dt)
  te <- ev_sun |> filter(match_date > med_dt)
  opt_b <- stats::optimize(function(b) logloss(tr$m_won_lo, plogis(logit(tr$p_base) + b * tr$mom_diff)), c(-0.2, 0.4))$minimum
  cat(sprintf("\nStrict Temporal Split (train <= %s n=%d -> opt b=%.3f | test > %s n=%d):\n", med_dt, nrow(tr), opt_b, med_dt, nrow(te)))
  eval_slice(te, "OOS Test Half (Base)", 0.0)
  eval_slice(te, "OOS Test Half (+Fri/Sat Mom)", opt_b)
}
