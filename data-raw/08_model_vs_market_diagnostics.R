# 08_model_vs_market_diagnostics.R
# Strictly Out-of-Sample Model v4 vs Betfair Exchange Closing Line Diagnostic Suite
# Cuts performance across Tour Tier, Format, Matchup Class, Probability Bucket,
# Sample Size, Simulated ROI, Blend Alpha (does Model add LogLoss value to Market?),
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
cli_h1("2. Computing strictly out-of-sample expanding-window predictions (zero leakage)")
d_min <- min(joined$match_date)
d_max <- max(joined$match_date)
win_dates <- seq(d_min, d_max, by = "30 days")

oos_rows <- list()
for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else d_max + 1L
  sub <- joined |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next

  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod)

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

  # Predict exact match win prob for k_lo using v5 integrated model (with epistemic rating_sd + mild stage/CVA/major_exp)
  ep_sc <- 0.85
  eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt)
  p_mod <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    eta <- leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
      leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
      0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
      0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
      0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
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
    mkt_bucket = cut(p_mkt_fav, breaks = c(0.50, 0.60, 0.70, 0.80, 0.90, 1.00),
                     labels = c("50-60%", "60-70%", "70-80%", "80-90%", "90%+"),
                     include.lowest = TRUE)
  )

# Helper: summary row for any slice
summarize_slice <- function(d, group_col = NULL) {
  calc <- function(x) {
    # Optimal alpha for logit blend on this slice
    # Simulated flat-stake betting on positive edge > 3pp (net of 2% Betfair commission)
    bet_a <- (x$p_mod - x$p_mkt) > 0.03 & !is.na(x$odds_a) & x$odds_a > 1.01
    bet_b <- (x$p_mkt - x$p_mod) > 0.03 & !is.na(x$odds_b) & x$odds_b > 1.01
    pnl_a <- ifelse(x$y == 1L, (x$odds_a - 1) * 0.98, -1)
    pnl_b <- ifelse(x$y == 0L, (x$odds_b - 1) * 0.98, -1)
    n_bets <- sum(bet_a) + sum(bet_b)
    roi_3pp <- if (n_bets > 0L) 100 * (sum(pnl_a[bet_a]) + sum(pnl_b[bet_b])) / n_bets else NA_real_

    tibble::tibble(
      N = nrow(x),
      Mod_Acc = round(100 * acc(x$y, x$p_mod), 1),
      Mkt_Acc = round(100 * acc(x$y, x$p_mkt), 1),
      Mod_LL  = round(logloss(x$y, x$p_mod), 4),
      Mkt_LL  = round(logloss(x$y, x$p_mkt), 4),
      dLL     = round(logloss(x$y, x$p_mod) - logloss(x$y, x$p_mkt), 4),
      Blend25_LL = round(logloss(x$y, x$p_blend_25), 4),
      Corr    = round(cor(x$p_mod, x$p_mkt), 4),
      MAE_pp  = round(100 * mean(abs(x$p_mod - x$p_mkt)), 2),
      Bets_3pp = n_bets,
      ROI_3pp = round(roi_3pp, 1)
    )
  }
  if (is.null(group_col)) return(calc(d))
  d |> group_by(.data[[group_col]]) |> group_modify(~ calc(.x)) |> ungroup() |> arrange(desc(N))
}

cli_h1("3. OVERALL: Model v4 vs Betfair Exchange Closing Line")
print(summarize_slice(eval_df), width = 160)

# Optimal global blend weight w in logit(p_blend) = w * logit(p_mod) + (1-w) * logit(p_mkt)
opt_w <- optimize(function(w) logloss(eval_df$y, plogis(w * logit(eval_df$p_mod) + (1 - w) * logit(eval_df$p_mkt))), c(0, 1))
cli_alert_info(
  "Optimal logit blend weight on Model v4: w={round(opt_w$minimum, 3)} -> Blend LL={round(opt_w$objective, 4)} (vs Market-only LL={round(logloss(eval_df$y, eval_df$p_mkt), 4)}, gain={round(opt_w$objective - logloss(eval_df$y, eval_df$p_mkt), 4)})"
)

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

cli_h1("9. MARKET-RESIDUAL REGRESSION: What does Betfair know that Model v4 misses?")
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
cat("Positive coeff => Betfair prices this feature HIGHER than our v4 model does:\n")
print(round(summary(m_res)$coefficients, 4))
cat(sprintf("Residual R^2 = %.3f (fraction of Model-vs-Market gap explained by these 7 features)\n", summary(m_res)$r.squared))

cli_h1("10. BIGGEST DISAGREEMENTS (Model vs Betfair Closing Line)")
cat("\n--- Top 8 Matches where BETFAIR crushed Model v4 ---\n")
eval_df <- eval_df |>
  mutate(
    ll_mod_i = -(y * log(pmax(1e-6, p_mod)) + (1 - y) * log(pmax(1e-6, 1 - p_mod))),
    ll_mkt_i = -(y * log(pmax(1e-6, p_mkt)) + (1 - y) * log(pmax(1e-6, 1 - p_mkt))),
    ll_diff_i = ll_mod_i - ll_mkt_i
  )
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

cat("\n--- Top 8 Matches where MODEL v4 beat Betfair ---\n")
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
