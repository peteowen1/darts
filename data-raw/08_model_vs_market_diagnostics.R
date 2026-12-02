# 08_model_vs_market_diagnostics.R
# Strictly Out-of-Sample Model v5 vs Betfair Exchange Closing Line Diagnostic Suite (2021-2026)
# Cuts performance across Year (2021-2026), Tour Tier, Format, Matchup Class, Probability Bucket,
# Sample Size, Simulated Flat & Kelly ROI, Statistical Significance (Diebold-Mariano / paired t-test),
# Blend Alpha (does Model add statistically significant LogLoss value to Betfair Closing Line?),
# and Market-Residual Regression (what does the market know that our model misses?).
#
# Personal Use Only — reads strictly local gitignored betfair_historic_closing.parquet.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_file <- file.path(cache_dir, "betfair_historic_closing.parquet")
if (!file.exists(bf_file)) {
  cli_abort("Missing {bf_file}. Run 07_betfair_historic_closing.R first.")
}

bf_raw  <- read_parquet(bf_file)
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

# Merge optional 2019-2026 historical backfills (Majors 2019-2021, Euro Tour 2021-2024, World Series 2021-2026)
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
dc_old_fp <- file.path(cache_dir, "dc_matches_2020_2023.parquet")
if (file.exists(dc_old_fp)) {
  extra_parts[[length(extra_parts) + 1L]] <- read_parquet(dc_old_fp) |>
    filter(!is.na(p1_legs), !is.na(p2_legs), (p1_legs + p2_legs) > 0L, p1_legs != p2_legs, !is.na(match_date)) |>
    transmute(
      match_id = as.character(match_id), source = "dartconnect", tournament = as.character(event_id),
      year = as.integer(year), tier = as.character(tier), round = as.character(round),
      match_date = as.Date(match_date),
      p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
      p1_score = as.integer(p1_legs), p1_avg = as.numeric(p1_avg),
      p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
      p2_score = as.integer(p2_legs), p2_avg = as.numeric(p2_avg),
      is_sets = FALSE
    )
}
if (length(extra_parts) > 0L) {
  all_m <- bind_rows(all_m, bind_rows(extra_parts)) |>
    mutate(
      .pair_lo = pmin(p1_key, p2_key),
      .pair_hi = pmax(p1_key, p2_key),
      .sc_hi   = pmax(p1_score, p2_score),
      .sc_lo   = pmin(p1_score, p2_score)
    ) |>
    distinct(match_id, .keep_all = TRUE) |>
    distinct(source, match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
    select(-.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
    arrange(match_date)
  cli_alert_success("Combined historical match archive: {nrow(all_m)} matches ({min(all_m$match_date)} to {max(all_m$match_date)})")
  print(all_m |> count(year, source) |> tidyr::pivot_wider(names_from = source, values_from = n, values_fill = 0L))
}

logloss <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
brier <- function(y, p) mean((y - p)^2)
acc   <- function(y, p) mean((p >= 0.5) == (y == 1L))
logit <- function(p) qlogis(pmin(1 - 1e-5, pmax(1e-5, p)))

# 1. Build clean 2-runner MATCH_ODDS closing table from Betfair Historical
cli_h1("1. Building clean Betfair Exchange MATCH_ODDS closing-line table")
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
    bf_date = first(match_date),
    event_name = first(event_name),
    k_lo = first(player_key),
    k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_ltp_lo = first(closing_ltp),
    bf_ltp_hi = last(closing_ltp),
    bf_won_lo = first(won),
    overround = first(market_overround),
    min_updates = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

cli_alert_success("Clean 2-runner Betfair MATCH_ODDS markets: {nrow(bf_mo)} ({min(bf_mo$bf_date)} to {max(bf_mo$bf_date)})")

# 2. Match to our 50k PDC match archive within +/- 3 days
m_prep <- all_m |>
  filter(!is.na(match_date), match_date >= min(bf_mo$bf_date) - 5L, p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key),
    k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    first_to = pmax(p1_score, p2_score)
  )

joined <- m_prep |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, m_won_lo == bf_won_lo) |>
  arrange(date_diff, desc(min_updates)) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

cli_alert_success("Matched {nrow(joined)} Betfair closing markets to PDC match archive with 100% outcome agreement!")
print(joined |> count(tier, sort = TRUE))

if (nrow(joined) < 20L) {
  cli_abort("Too few matched markets ({nrow(joined)}) to run diagnostics.")
}

# 3. Compute STRICTLY OUT-OF-SAMPLE expanding-window pre-match ratings & model probs
cli_h1("2. Computing strictly out-of-sample expanding-window predictions (14-day windows, zero leakage)")
d_min <- min(joined$match_date)
d_max <- max(joined$match_date)
win_dates <- seq(d_min, d_max, by = "14 days")

oos_rows <- list()
for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else d_max + 1L
  sub <- joined |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next

  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)

  sub_r <- sub |>
    left_join(rat |> select(
      k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta, bt3_lo = bt_3da_equiv,
      itg_lo = itg_rating, cva_lo = finishing_cva, stg_lo = stage_delta,
      a90_lo = avg_90d, a365_lo = avg_365d, n_lo = n_matches, nmaj_lo = n_major_matches,
      maj_lo = major_exp, sd_lo = rating_sd
    ), by = "k_lo") |>
    left_join(rat |> select(
      k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta, bt3_hi = bt_3da_equiv,
      itg_hi = itg_rating, cva_hi = finishing_cva, stg_hi = stage_delta,
      a90_hi = avg_90d, a365_hi = avg_365d, n_hi = n_matches, nmaj_hi = n_major_matches,
      maj_hi = major_exp, sd_hi = rating_sd
    ), by = "k_hi") |>
    mutate(
      avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
      bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
      bt3_lo = coalesce(bt3_lo, 83.0), bt3_hi = coalesce(bt3_hi, 83.0),
      itg_lo = coalesce(itg_lo, 83.0), itg_hi = coalesce(itg_hi, 83.0),
      cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
      stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
      n_lo   = coalesce(n_lo, 0L),     n_hi   = coalesce(n_hi, 0L),
      nmaj_lo = coalesce(nmaj_lo, 0L), nmaj_hi = coalesce(nmaj_hi, 0L),
      maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
      sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
    )

  # Predict exact match win prob for k_lo using v6 integrated model (with eta_scale, TV leg_sd, epistemic rating_sd)
  ep_sc <- leg_mod$epistemic_scale %||% 0.85
  eta_sc <- leg_mod$eta_scale %||% 1.0
  eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc
  p_mod <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    eta <- eta_sc * (
      leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    fsd_base <- if (isTRUE(sub_r$is_sets[j])) leg_mod$match_form_sd_sets else leg_mod$match_form_sd
    fsd_tot <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    p_mod[j] <- prob_match_integrated(
      b0 = leg_mod$b0, eta_skill = eta, match_form_sd = fsd_tot,
      format = if (isTRUE(sub_r$is_sets[j])) "sets" else "legs",
      first_to = ft, first_to_legs = 3L,
      tiebreak_deciding_set = (isTRUE(sub_r$is_sets[j]) && ft >= 4L)
    )
  }
  sub_r$mod_p_lo <- p_mod
  oos_rows[[length(oos_rows) + 1L]] <- sub_r
}

eval_df <- bind_rows(oos_rows) |>
  mutate(
    # Randomize orientation 50/50 so calibration & directional metrics are unbiased
    flip = rep(c(FALSE, TRUE), length.out = n()),
    y = if_else(flip, 1L - bf_won_lo, bf_won_lo),
    p_mod = if_else(flip, 1 - mod_p_lo, mod_p_lo),
    p_mkt = if_else(flip, 1 - bf_p_lo, bf_p_lo),
    odds_a = if_else(flip, bf_ltp_hi, bf_ltp_lo),
    odds_b = if_else(flip, bf_ltp_lo, bf_ltp_hi),
    p_blend_50 = plogis(0.5 * logit(p_mod) + 0.5 * logit(p_mkt)),
    p_blend_25 = plogis(0.25 * logit(p_mod) + 0.75 * logit(p_mkt)),
    fav_side = if_else(p_mkt >= 0.5, 1L, 0L),
    p_mkt_fav = pmax(p_mkt, 1 - p_mkt),
    p_mod_fav = if_else(p_mkt >= 0.5, p_mod, 1 - p_mod),
    fav_won = as.integer(y == fav_side),
    min_itg = pmin(itg_lo, itg_hi),
    max_itg = pmax(itg_lo, itg_hi),
    min_n   = pmin(n_lo, n_hi),
    matchup_class = case_when(
      min_itg >= 89 ~ "Pro vs Pro (both >=89)",
      max_itg >= 89 & min_itg < 89 ~ "Pro vs Underdog (<89)",
      TRUE ~ "Underdog vs Underdog"
    ),
    format_class = case_when(
      is_sets ~ "Set-Play (WC/WGP)",
      first_to >= 10L ~ "Long Leg-Play (FT10+)",
      TRUE ~ "Short Leg-Play (<=FT9)"
    ),
    sample_class = case_when(
      min_n >= 40L ~ "Established (min_n >=40)",
      min_n >= 15L ~ "Medium (min_n 15-39)",
      TRUE ~ "Sparse (min_n <15)"
    ),
    year_str = as.character(format(match_date, "%Y")),
    era = if_else(match_date >= as.Date("2024-01-01"),
                  "2024-2026 (Full ProTour + PBP)",
                  "2021-2023 (TV Majors + ET only)"),
    mkt_bucket = cut(p_mkt_fav, breaks = c(0.50, 0.60, 0.70, 0.80, 0.90, 1.00),
                     labels = c("50-60%", "60-70%", "70-80%", "80-90%", "90%+"),
                     include.lowest = TRUE),
    ll_mod_i = -(y * log(pmax(1e-6, p_mod)) + (1 - y) * log(pmax(1e-6, 1 - p_mod))),
    ll_mkt_i = -(y * log(pmax(1e-6, p_mkt)) + (1 - y) * log(pmax(1e-6, 1 - p_mkt))),
    ll_diff_i = ll_mod_i - ll_mkt_i
  )

# Helper: summary row for any slice
summarize_slice <- function(d, group_col = NULL, sort_by_n = TRUE) {
  calc <- function(x) {
    bet_a <- (x$p_mod - x$p_mkt) > 0.03 & !is.na(x$odds_a) & x$odds_a > 1.01
    bet_b <- (x$p_mkt - x$p_mod) > 0.03 & !is.na(x$odds_b) & x$odds_b > 1.01
    pnl_a <- ifelse(x$y == 1L, (x$odds_a - 1) * 0.98, -1)
    pnl_b <- ifelse(x$y == 0L, (x$odds_b - 1) * 0.98, -1)
    n_bets <- sum(bet_a) + sum(bet_b)
    roi_3pp <- if (n_bets > 0L) 100 * (sum(pnl_a[bet_a]) + sum(pnl_b[bet_b])) / n_bets else NA_real_
    dm_p <- if (nrow(x) >= 10L) stats::t.test(x$ll_diff_i)$p.value else NA_real_

    tibble::tibble(
      N = nrow(x),
      Mod_Acc = round(100 * acc(x$y, x$p_mod), 1),
      Mkt_Acc = round(100 * acc(x$y, x$p_mkt), 1),
      Mod_LL  = round(logloss(x$y, x$p_mod), 4),
      Mkt_LL  = round(logloss(x$y, x$p_mkt), 4),
      dLL     = round(logloss(x$y, x$p_mod) - logloss(x$y, x$p_mkt), 4),
      DM_p    = round(dm_p, 3),
      Blend25_LL = round(logloss(x$y, x$p_blend_25), 4),
      Corr    = round(cor(x$p_mod, x$p_mkt), 4),
      MAE_pp  = round(100 * mean(abs(x$p_mod - x$p_mkt)), 2),
      Bets_3pp = n_bets,
      ROI_3pp = round(roi_3pp, 1)
    )
  }
  if (is.null(group_col)) return(calc(d))
  out <- d |> group_by(.data[[group_col]]) |> group_modify(~ calc(.x)) |> ungroup()
  if (sort_by_n) out |> arrange(desc(N)) else out
}

cli_h1("3. OVERALL (2021-2026): Model v5 vs Betfair Exchange Closing Line")
print(summarize_slice(eval_df), width = 160)

dm_all <- stats::t.test(eval_df$ll_diff_i)
cli_alert_info(
  "Paired Diebold-Mariano test on (LL_mod - LL_mkt): mean dLL = {round(dm_all$estimate, 5)} (95% CI [{round(dm_all$conf.int[1], 5)}, {round(dm_all$conf.int[2], 5)}], t = {round(dm_all$statistic, 2)}, p = {signif(dm_all$p.value, 3)})"
)
cli_alert_info(
  "Brier score: Model v5 = {round(brier(eval_df$y, eval_df$p_mod), 5)} vs Betfair = {round(brier(eval_df$y, eval_df$p_mkt), 5)}"
)

# Optimal global blend weight w in logit(p_blend) = w * logit(p_mod) + (1-w) * logit(p_mkt)
opt_w <- optimize(function(w) logloss(eval_df$y, plogis(w * logit(eval_df$p_mod) + (1 - w) * logit(eval_df$p_mkt))), c(0, 1))
p_opt <- plogis(opt_w$minimum * logit(eval_df$p_mod) + (1 - opt_w$minimum) * logit(eval_df$p_mkt))
ll_opt_i <- -(eval_df$y * log(pmax(1e-6, p_opt)) + (1 - eval_df$y) * log(pmax(1e-6, 1 - p_opt)))
dm_blend <- stats::t.test(ll_opt_i - eval_df$ll_mkt_i)
cli_alert_info(
  "Optimal logit blend weight on Model v5: w={round(opt_w$minimum, 3)} -> Blend LL={round(opt_w$objective, 4)} (vs Market-only LL={round(logloss(eval_df$y, eval_df$p_mkt), 4)}, gain={round(opt_w$objective - logloss(eval_df$y, eval_df$p_mkt), 4)}, paired p={signif(dm_blend$p.value, 3)})"
)

# Also check strictly out-of-sample blend (fit w on 2021-2023, evaluate on 2024-2026 & vice versa)
if (any(eval_df$year_str <= "2023") && any(eval_df$year_str >= "2024")) {
  tr1 <- eval_df |> filter(year_str <= "2023")
  te1 <- eval_df |> filter(year_str >= "2024")
  w_tr1 <- optimize(function(w) logloss(tr1$y, plogis(w * logit(tr1$p_mod) + (1 - w) * logit(tr1$p_mkt))), c(0, 1))$minimum
  p_te1 <- plogis(w_tr1 * logit(te1$p_mod) + (1 - w_tr1) * logit(te1$p_mkt))
  cli_alert_info(
    "OOS Blend check (w={round(w_tr1, 3)} fit on 2021-23, tested on 2024-26 n={nrow(te1)}): Blend LL={round(logloss(te1$y, p_te1), 4)} vs Mkt LL={round(logloss(te1$y, te1$p_mkt), 4)} (gain={round(logloss(te1$y, p_te1) - logloss(te1$y, te1$p_mkt), 4)})"
  )
}

cli_h1("3b. CUT BY YEAR (2021-2026) & DATA ERA")
print(summarize_slice(eval_df, "year_str", sort_by_n = FALSE), width = 160)
cat("\n--- By Historical Data Era ---\n")
print(summarize_slice(eval_df, "era", sort_by_n = FALSE), width = 160)

cli_h1("4. CUT BY TOUR TIER (dLL < 0 means Model BEATS Betfair Closing Line!)")
print(summarize_slice(eval_df, "tier"), width = 160)

cli_h1("5. CUT BY FORMAT")
print(summarize_slice(eval_df, "format_class"), width = 160)

cli_h1("6. CUT BY MATCHUP CLASS (Pro vs Pro vs Pro vs Underdog)")
print(summarize_slice(eval_df, "matchup_class"), width = 160)

cli_h1("7. CUT BY PLAYER SAMPLE SIZE")
print(summarize_slice(eval_df, "sample_class"), width = 160)

cli_h1("8. CALIBRATION BY MARKET FAVOURITE BUCKET (Actual vs Model vs Market)")
cal_tbl <- eval_df |>
  group_by(mkt_bucket) |>
  summarise(
    N = n(),
    Actual_Fav_Win = round(100 * mean(fav_won), 1),
    Mkt_Fav_Prob   = round(100 * mean(p_mkt_fav), 1),
    Mod_Fav_Prob   = round(100 * mean(p_mod_fav), 1),
    Mod_minus_Mkt_pp = round(100 * mean(p_mod_fav - p_mkt_fav), 2),
    Mod_LL = round(logloss(fav_won, p_mod_fav), 4),
    Mkt_LL = round(logloss(fav_won, p_mkt_fav), 4),
    dLL    = round(logloss(fav_won, p_mod_fav) - logloss(fav_won, p_mkt_fav), 4),
    .groups = "drop"
  )
print(cal_tbl, width = 160)

cli_h1("8b. SIMULATED BETTING EDGE LADDER (Net of 2% Betfair Commission, Closing LTP)")
edge_ladder <- function(df_sub, label) {
  df_sub <- df_sub |> arrange(match_date)
  rows <- lapply(c(0.02, 0.03, 0.04, 0.05, 0.07), function(thr) {
    bet_a <- (df_sub$p_mod - df_sub$p_mkt) > thr & !is.na(df_sub$odds_a) & df_sub$odds_a > 1.01
    bet_b <- (df_sub$p_mkt - df_sub$p_mod) > thr & !is.na(df_sub$odds_b) & df_sub$odds_b > 1.01
    idx <- which(bet_a | bet_b)
    if (length(idx) == 0L) {
      return(tibble::tibble(Slice = label, Min_Edge_pp = 100 * thr, Bets = 0L, Win_Pct = NA_real_,
                            Profit_u = 0, Flat_ROI_Pct = NA_real_, p_val = NA_real_, QKelly_Mult = 1.0))
    }
    side_a <- bet_a[idx]
    odds   <- ifelse(side_a, df_sub$odds_a[idx], df_sub$odds_b[idx])
    p_est  <- ifelse(side_a, df_sub$p_mod[idx], 1 - df_sub$p_mod[idx])
    won    <- ifelse(side_a, df_sub$y[idx] == 1L, df_sub$y[idx] == 0L)
    net_b  <- (odds - 1) * 0.98
    pnl    <- ifelse(won, net_b, -1)
    # Quarter-Kelly capped at 5% bankroll per bet
    f_k <- pmin(0.05, pmax(0, 0.25 * (p_est * (net_b + 1) - 1) / net_b))
    bank <- prod(1 + f_k * ifelse(won, net_b, -1))
    pval <- if (length(pnl) >= 5L && sd(pnl) > 0) stats::t.test(pnl, alternative = "greater")$p.value else NA_real_
    tibble::tibble(
      Slice = label,
      Min_Edge_pp = 100 * thr,
      Bets = length(idx),
      Win_Pct = round(100 * mean(won), 1),
      Profit_u = round(sum(pnl), 2),
      Flat_ROI_Pct = round(100 * mean(pnl), 2),
      p_val = round(pval, 3),
      QKelly_Mult = round(bank, 3)
    )
  })
  bind_rows(rows)
}
print(bind_rows(
  edge_ladder(eval_df, "All 2021-26"),
  edge_ladder(eval_df |> filter(tier == "major_tv"), "TV Majors 21-26"),
  edge_ladder(eval_df |> filter(year_str >= "2024"), "Full Data 24-26")
), n = 20, width = 160)

cli_h1("9. MARKET-RESIDUAL REGRESSION: What does Betfair know that Model v5 misses?")
# Regress logit(p_mkt_lo) - logit(p_mod_lo) on player feature differentials (k_lo - k_hi)
reg_df <- eval_df |>
  mutate(
    resid_logit = logit(bf_p_lo) - logit(mod_p_lo),
    d_avg = avg_lo - avg_hi,
    d_bt3_minus_avg = (bt3_lo - avg_lo) - (bt3_hi - avg_hi),
    d_recent_surge = (coalesce(a90_lo, avg_lo) - coalesce(a365_lo, avg_lo)) -
                     (coalesce(a90_hi, avg_hi) - coalesce(a365_hi, avg_hi)),
    d_stage = stg_lo - stg_hi,
    d_cva   = 100 * (cva_lo - cva_hi),
    d_log_majors = log1p(nmaj_lo) - log1p(nmaj_hi),
    d_log_n = log1p(n_lo) - log1p(n_hi)
  )
m_res <- lm(resid_logit ~ d_avg + d_bt3_minus_avg + d_recent_surge + d_stage + d_cva + d_log_majors + d_log_n, data = reg_df)
cat("Positive coeff => Betfair prices this feature HIGHER than our v5 model does:\n")
print(round(summary(m_res)$coefficients, 4))
cat(sprintf("Residual R^2 = %.3f (fraction of Model-vs-Market gap explained by these 7 features)\n", summary(m_res)$r.squared))

cli_h1("10. BIGGEST DISAGREEMENTS (Model v5 vs Betfair Closing Line)")
cat("\n--- Top 8 Matches where BETFAIR crushed Model v5 ---\n")
print(
  eval_df |>
    arrange(desc(ll_diff_i)) |>
    transmute(
      date = match_date, tier, event_name,
      mod_fav = round(100 * p_mod_fav, 1), mkt_fav = round(100 * p_mkt_fav, 1),
      fav_won, min_itg = round(min_itg, 1), min_n, ll_gap = round(ll_diff_i, 3)
    ) |> head(8),
  width = 160
)

cat("\n--- Top 8 Matches where MODEL v5 beat Betfair ---\n")
print(
  eval_df |>
    arrange(ll_diff_i) |>
    transmute(
      date = match_date, tier, event_name,
      mod_fav = round(100 * p_mod_fav, 1), mkt_fav = round(100 * p_mkt_fav, 1),
      fav_won, min_itg = round(min_itg, 1), min_n, ll_gap = round(ll_diff_i, 3)
    ) |> head(8),
  width = 160
)
