# ==============================================================================
# 08f_backtest_kalman_ratings.R
# Strictly Out-of-Sample Benchmark: Online Adaptive State-Space Kalman Filter
# 3DA Skill Rating (with layoff-proportional process noise Q * dt_days) vs
# Fixed 2-Horizon 60d/240d Decay Ratings on Betfair Closing Darts Markets!
#
# Physics:
#   State:    theta_i(t) ~ N(mu_i, P_i)  (latent true 3DA skill)
#   Predict:  P_i <- P_i + q_per_day * dt_days + q_per_match  (uncertainty inflates during layoffs!)
#   Update:   K = P_i / (P_i + R_obs),   mu_i <- mu_i + K * (y_3da - mu_i),   P_i <- (1 - K) * P_i
#   Adaptive gain K automatically responds FASTER for breakout/returning players
#   (high P_i) and STAYS CALM for established Tour veterans (low P_i)!
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(cli)
})

devtools::load_all("C:/dev/darts", quiet = TRUE)

pkg_root  <- "C:/dev/darts"
cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_raw  <- read_parquet(file.path(cache_dir, "betfair_historic_closing.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    ex <- read_parquet(fp) |>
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
    all_m <- bind_rows(all_m, ex)
  }
}
all_m <- all_m |> distinct(match_id, .keep_all = TRUE) |> arrange(match_date)

# 1. Run strictly-causal single-pass Online Kalman Filter over ALL historical matches!
run_kalman_3da <- function(matches_df, q_day = 0.015, q_match = 0.08, r_obs = 32.0, mu0 = 84.0, p0 = 25.0) {
  dt <- as.data.table(matches_df)[!is.na(match_date)][order(match_date, match_id)]
  n <- nrow(dt)
  mu_env <- new.env(hash = TRUE, parent = emptyenv())
  p_env  <- new.env(hash = TRUE, parent = emptyenv())
  d_env  <- new.env(hash = TRUE, parent = emptyenv())

  k_mu1 <- numeric(n); k_mu2 <- numeric(n)
  k_sd1 <- numeric(n); k_sd2 <- numeric(n)
  k_gain1 <- numeric(n); k_gain2 <- numeric(n)

  get_st <- function(k, cur_d) {
    if (!exists(k, envir = mu_env, inherits = FALSE)) {
      return(list(mu = mu0, P = p0))
    }
    prev_d <- get(k, envir = d_env, inherits = FALSE)
    dd <- max(0, as.numeric(cur_d - prev_d))
    P_pred <- min(30.0, get(k, envir = p_env, inherits = FALSE) + q_day * dd)
    list(mu = get(k, envir = mu_env, inherits = FALSE), P = P_pred)
  }

  upd_st <- function(k, cur_d, y, st, legs_w = 1.0) {
    if (!is.finite(y) || y < 55 || y > 130) return(invisible(NULL))
    R_eff <- r_obs / max(0.5, sqrt(legs_w / 10.0))
    P_p <- st$P + q_match
    K <- P_p / (P_p + R_eff)
    mu_new <- st$mu + K * (y - st$mu)
    P_new  <- (1.0 - K) * P_p
    assign(k, mu_new, envir = mu_env)
    assign(k, P_new,  envir = p_env)
    assign(k, cur_d,  envir = d_env)
    K
  }

  p1k <- dt$p1_key; p2k <- dt$p2_key; md <- dt$match_date
  a1 <- as.numeric(dt$p1_avg); a2 <- as.numeric(dt$p2_avg)
  tot_s <- pmax(5, as.numeric(dt$p1_score) + as.numeric(dt$p2_score))
  for (i in seq_len(n)) {
    s1 <- get_st(p1k[i], md[i])
    s2 <- get_st(p2k[i], md[i])
    k_mu1[i] <- s1$mu; k_mu2[i] <- s2$mu
    k_sd1[i] <- sqrt(s1$P); k_sd2[i] <- sqrt(s2$P)
    # Strictly post-prediction update!
    g1 <- upd_st(p1k[i], md[i], a1[i], s1, tot_s[i])
    g2 <- upd_st(p2k[i], md[i], a2[i], s2, tot_s[i])
    k_gain1[i] <- if (is.null(g1)) 0 else g1
    k_gain2[i] <- if (is.null(g2)) 0 else g2
  }
  dt[, `:=`(k_mu1 = k_mu1, k_mu2 = k_mu2, k_sd1 = k_sd1, k_sd2 = k_sd2)]
  dt
}

t0 <- proc.time()[[3]]
km <- run_kalman_3da(all_m)
cli_alert_success("Online Adaptive Kalman Filter scored {nrow(km)} matches in {round(proc.time()[[3]] - t0, 2)}s (zero leakage)")

# 2. Match to Betfair Closing MATCH_ODDS (2024-2026) and compare vs Model v6!
bf_mo <- bf_raw |>
  filter(market_type == "MATCH_ODDS", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.90, market_overround <= 1.15) |>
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

m_prep <- as_tibble(km) |>
  filter(match_date >= as.Date("2024-01-01"), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    k_mu_lo  = if_else(p1_key == k_lo, k_mu1, k_mu2),
    k_mu_hi  = if_else(p1_key == k_lo, k_mu2, k_mu1),
    k_sd_lo  = if_else(p1_key == k_lo, k_sd1, k_sd2),
    k_sd_hi  = if_else(p1_key == k_lo, k_sd2, k_sd1),
    first_to = pmax(p1_score, p2_score)
  )

joined <- m_prep |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, m_won_lo == bf_won_lo) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
logit   <- function(p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); log(p / (1 - p)) }

# Compute Model v6 expanding 14d predictions alongside Online Kalman predictions
ep_sc <- leg_mod$epistemic_scale %||% 0.85
eta_sc <- leg_mod$eta_scale %||% 1.0
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc
win_dates <- seq(min(joined$match_date), max(joined$match_date), by = "28 days")

parts <- list()
for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else max(joined$match_date) + 1L
  sub <- joined |> filter(match_date >= d0, match_date < d1)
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
  p_v6 <- numeric(nrow(sub_r)); p_kal <- numeric(nrow(sub_r)); p_hyb <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    fmt <- if (isTRUE(sub_r$is_sets[j])) "sets" else "legs"
    fsd_base <- if (isTRUE(sub_r$is_sets[j])) leg_mod$match_form_sd_sets else leg_mod$match_form_sd
    fsd_v6   <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    fsd_kal  <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$k_sd_lo[j]^2 + sub_r$k_sd_hi[j]^2))

    eta_v6 <- eta_sc * (
      leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    # Replace avg_skill with Online Kalman 3DA (keeping BT + CVA + Stage)
    eta_kal <- eta_sc * (
      leg_mod$b_avg * (sub_r$k_mu_lo[j] - sub_r$k_mu_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    eta_hyb <- 0.5 * eta_v6 + 0.5 * eta_kal
    p_v6[j]  <- prob_match_integrated(b0 = leg_mod$b0, eta_skill = eta_v6,  match_form_sd = fsd_v6,  format = fmt, first_to = ft, first_to_legs = 3L, tiebreak_deciding_set = isTRUE(sub_r$is_sets[j]) && ft >= 4L)
    p_kal[j] <- prob_match_integrated(b0 = leg_mod$b0, eta_skill = eta_kal, match_form_sd = fsd_kal, format = fmt, first_to = ft, first_to_legs = 3L, tiebreak_deciding_set = isTRUE(sub_r$is_sets[j]) && ft >= 4L)
    p_hyb[j] <- prob_match_integrated(b0 = leg_mod$b0, eta_skill = eta_hyb, match_form_sd = 0.5 * (fsd_v6 + fsd_kal), format = fmt, first_to = ft, first_to_legs = 3L, tiebreak_deciding_set = isTRUE(sub_r$is_sets[j]) && ft >= 4L)
  }
  sub_r$p_v6 <- p_v6; sub_r$p_kal <- p_kal; sub_r$p_hyb <- p_hyb
  parts[[length(parts) + 1L]] <- sub_r
}

ev <- bind_rows(parts) |> filter(!is.na(p_v6), !is.na(bf_p_lo))
cli_h1("DARTS 2024-2026 ONLINE ADAPTIVE KALMAN FILTER vs MODEL v6 (n={nrow(ev)} Betfair Closing markets)")
for (nm in c("p_v6", "p_kal", "p_hyb")) {
  p <- ev[[nm]]
  ll_m <- logloss(ev$m_won_lo, p); ll_b <- logloss(ev$m_won_lo, ev$bf_p_lo)
  ba <- (p - ev$bf_p_lo) > 0.03 & ev$bf_odds_lo > 1.01 & ev$bf_odds_lo <= 8
  bb <- (ev$bf_p_lo - p) > 0.03 & ev$bf_odds_hi > 1.01 & ev$bf_odds_hi <= 8
  pnl <- c(ifelse(ev$m_won_lo[ba] == 1L, (ev$bf_odds_lo[ba] - 1) * 0.98, -1),
           ifelse(ev$m_won_lo[bb] == 0L, (ev$bf_odds_hi[bb] - 1) * 0.98, -1))
  cat(sprintf("  %-18s | Mod LL=%.4f vs BF=%.4f (dLL=%+.4f) | >=3pp: %3db %+5.2f%% (%+5.1fu)\n",
              nm, ll_m, ll_b, ll_m - ll_b, length(pnl), 100 * mean(pnl), sum(pnl)))
}
# Paired t-test: Hybrid vs v6
ll_v6_i  <- -(ev$m_won_lo * log(pmax(1e-6, ev$p_v6))  + (1 - ev$m_won_lo) * log(pmax(1e-6, 1 - ev$p_v6)))
ll_hyb_i <- -(ev$m_won_lo * log(pmax(1e-6, ev$p_hyb)) + (1 - ev$m_won_lo) * log(pmax(1e-6, 1 - ev$p_hyb)))
tt <- stats::t.test(ll_hyb_i - ll_v6_i)
cat(sprintf("  Paired Hybrid - v6 dLL: %+.5f (t=%.2f, p=%.4f)\n", tt$estimate, tt$statistic, tt$p.value))
