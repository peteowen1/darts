# ==============================================================================
# 08f_backtest_kalman_ratings.R
# Fair Apples-to-Apples Out-of-Sample Benchmark:
# Online Adaptive State-Space Kalman Filter 3DA Skill Rating (with
# layoff-proportional process noise Q * dt_days) vs
# Fixed 2-Horizon 30d/150d Decay Ratings (Model v6, use_kalman = FALSE)
# on Betfair Closing Darts Markets (2024-2026).
#
# Audit Fixes (2026-12-10, D4):
#   1. Identical freshness for BOTH arms: every match on date d is priced using
#      ratings strictly as of (d - 1) for BOTH v6 (use_kalman = FALSE) and
#      Kalman (day-end state through d - 1, eliminating both the 28-day stale
#      v6 confound and within-day match_id ordering ambiguity).
#   2. Cross-source deduplication beyond match_id: dedupes on
#      (match_date, pair, score) and (match_date, pair, tournament), preferring
#      Mastercaller metadata for TV Majors / Euro Tour.
#   3. Tests both the original eta-blended hybrid AND the shipped avg_skill
#      50/50 hybrid (R/player_ratings.R).
#   4. Logs a structured hyperparameter sweep across (q_day, q_match, r_obs, w)
#      and reports paired bootstrap 95% CIs (2,000 resamples) for every arm vs
#      Betfair Close AND vs fresh v6.
#   5. Saves per-match predictions to data-raw/output/kalman_fair_preds.parquet
#      for independent auditing.
#
# Physics:
#   State:    theta_i(t) ~ N(mu_i, P_i)  (latent true 3DA skill)
#   Predict:  P_i <- min(30, P_i + q_day * dt_days) + q_match
#   Update:   K = P_i / (P_i + R_eff), mu_i <- mu_i + K * (y - mu_i), P_i <- (1 - K) * P_i
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(parallel)
  library(cli)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_raw  <- read_parquet(file.path(cache_dir, "betfair_historic_closing.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

# 1. Load historical backfills and deduplicate rigorously beyond match_id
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

n_raw <- nrow(all_m)
all_m <- all_m |>
  mutate(
    .src_pri = if_else(source == "mastercaller", 1L, 2L),
    .pair_lo = pmin(p1_key, p2_key),
    .pair_hi = pmax(p1_key, p2_key),
    .sc_hi   = pmax(p1_score, p2_score),
    .sc_lo   = pmin(p1_score, p2_score)
  ) |>
  arrange(match_date, .src_pri, match_id)

n_id <- nrow(distinct(all_m, match_id, .keep_all = TRUE))
all_m <- all_m |>
  distinct(match_id, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE)
n_score <- nrow(all_m)
all_m <- all_m |>
  distinct(match_date, .pair_lo, .pair_hi, tournament, .keep_all = TRUE) |>
  select(-.src_pri, -.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
  arrange(match_date, match_id)

cli_alert_info(
  "Match archive dedupe: raw={n_raw} -> match_id={n_id} -> (date,pair,score)={n_score} -> (date,pair,tournament)={nrow(all_m)} (removed {n_raw - nrow(all_m)} dupes)"
)

# 2. Match to Betfair Closing MATCH_ODDS (2024-2026)
bf_mo <- bf_raw |>
  filter(market_type == "MATCH_ODDS", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.90, market_overround <= 1.15) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(as.Date(match_date)),
    event_name = first(event_name),
    k_lo = first(player_key), k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_odds_lo = first(closing_ltp), bf_odds_hi = last(closing_ltp),
    bf_won_lo = first(as.integer(won)),
    min_updates = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_prep <- all_m |>
  filter(match_date >= as.Date("2024-01-01"), p1_score != p2_score) |>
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
  arrange(date_diff, desc(min_updates)) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  arrange(match_date, match_id)

unique_dates <- sort(unique(joined$match_date))
cli_alert_success("Matched {nrow(joined)} Betfair Closing markets (2024-2026) across {length(unique_dates)} unique match dates.")

# 3. Compute FRESH per-date Model v6 ratings (strictly as_of_date = d - 1, use_kalman = FALSE)
cli_h1("1. Computing fresh per-date v6 baseline ratings (as_of_date = d - 1, use_kalman = FALSE)")
t_v6 <- proc.time()[[3]]
n_cores <- max(1L, min(4L, parallel::detectCores(logical = FALSE) - 1L))
needed_by_date <- split(
  joined |> select(match_date, k_lo, k_hi),
  joined$match_date
)

daily_cache_fp <- file.path(out_dir, "v6_daily_2024_2026.parquet")
if (file.exists(daily_cache_fp)) {
  v6_daily <- read_parquet(daily_cache_fp)
  cli_alert_success("Loaded cached fresh per-date v6 ratings ({nrow(v6_daily)} player-dates) from {daily_cache_fp}")
} else {
  compute_v6_for_date <- function(d_chr, all_m_in, pbp_m_in, keys_needed) {
    d <- as.Date(d_chr)
    rat <- estimate_player_ratings(
      all_m_in,
      match_pbp = pbp_m_in,
      as_of_date = d - 1L,
      include_elo = FALSE,
      use_kalman = FALSE
    )
    rat |>
      filter(player_key %in% keys_needed) |>
      transmute(
        match_date = d,
        player_key,
        avg_skill = avg_skill_2h,
        bt_theta,
        finishing_cva,
        stage_delta,
        major_exp,
        rating_sd,
        n_matches
      )
  }

  # LPT scheduling: longest (latest) dates first with load-balanced parLapplyLB
  date_order <- rev(names(needed_by_date))
  if (n_cores > 1L) {
    cli_alert_info("Using {n_cores} load-balanced worker(s) across {length(date_order)} match dates (1 DT thread/worker)...")
    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterExport(cl, c("pkg_root", "all_m", "pbp_m", "needed_by_date", "compute_v6_for_date"),
                            envir = environment())
    parallel::clusterEvalQ(cl, {
      suppressPackageStartupMessages({
        library(dplyr)
        library(data.table)
        data.table::setDTthreads(1L)
        devtools::load_all(pkg_root, quiet = TRUE)
      })
    })
    v6_parts <- parallel::parLapplyLB(cl, date_order, function(d_chr) {
      sub <- needed_by_date[[d_chr]]
      keys <- unique(c(sub$k_lo, sub$k_hi))
      compute_v6_for_date(d_chr, all_m, pbp_m, keys)
    })
    parallel::stopCluster(cl)
    on.exit(NULL)
  } else {
    v6_parts <- lapply(date_order, function(d_chr) {
      sub <- needed_by_date[[d_chr]]
      keys <- unique(c(sub$k_lo, sub$k_hi))
      compute_v6_for_date(d_chr, all_m, pbp_m, keys)
    })
  }

  v6_daily <- bind_rows(v6_parts) |> arrange(match_date, player_key)
  write_parquet(v6_daily, daily_cache_fp)
  cli_alert_success("Computed & cached fresh per-date v6 ratings ({nrow(v6_daily)} player-dates) in {round(proc.time()[[3]] - t_v6, 1)}s")
}

base_df <- joined |>
  left_join(
    v6_daily |> rename(k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta,
                       cva_lo = finishing_cva, stg_lo = stage_delta,
                       maj_lo = major_exp, sd_lo = rating_sd),
    by = c("match_date", "k_lo")
  ) |>
  left_join(
    v6_daily |> rename(k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta,
                       cva_hi = finishing_cva, stg_hi = stage_delta,
                       maj_hi = major_exp, sd_hi = rating_sd),
    by = c("match_date", "k_hi")
  ) |>
  mutate(
    avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
    bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
    cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
    stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
    maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
    sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
  )

# 4. Strictly-causal day-end Kalman state snapshots (strictly through d - 1, identical to v6!)
run_kalman_day_before <- function(matches_df, eval_dates_keys,
                                  q_day = 0.015, q_match = 0.08, r_obs = 32.0,
                                  mu0 = 84.0, p0 = 25.0) {
  dt <- as.data.table(matches_df)[!is.na(match_date)][order(match_date, match_id)]
  dates_all <- dt$match_date
  p1k <- dt$p1_key; p2k <- dt$p2_key
  a1 <- as.numeric(dt$p1_avg); a2 <- as.numeric(dt$p2_avg)
  tot_s <- pmax(5, as.numeric(dt$p1_score) + as.numeric(dt$p2_score))

  mu_env <- new.env(hash = TRUE, parent = emptyenv())
  p_env  <- new.env(hash = TRUE, parent = emptyenv())
  d_env  <- new.env(hash = TRUE, parent = emptyenv())

  get_st_as_of <- function(k, as_of_d) {
    if (!exists(k, envir = mu_env, inherits = FALSE)) {
      return(c(mu0, sqrt(p0)))
    }
    dd <- max(0, as.numeric(as_of_d - get(k, envir = d_env, inherits = FALSE)))
    P_pred <- min(30.0, get(k, envir = p_env, inherits = FALSE) + q_day * dd)
    c(get(k, envir = mu_env, inherits = FALSE), sqrt(P_pred))
  }

  upd_st <- function(k, cur_d, y, legs_w) {
    if (!is.finite(y) || y < 55 || y > 130) return(invisible(NULL))
    if (!exists(k, envir = mu_env, inherits = FALSE)) {
      mu_p <- mu0; P_p <- p0
    } else {
      dd <- max(0, as.numeric(cur_d - get(k, envir = d_env, inherits = FALSE)))
      mu_p <- get(k, envir = mu_env, inherits = FALSE)
      P_p  <- min(30.0, get(k, envir = p_env, inherits = FALSE) + q_day * dd)
    }
    R_eff <- r_obs / max(0.5, sqrt(legs_w / 10.0))
    P_p <- P_p + q_match
    K <- P_p / (P_p + R_eff)
    assign(k, mu_p + K * (y - mu_p), envir = mu_env)
    assign(k, (1.0 - K) * P_p,       envir = p_env)
    assign(k, cur_d,                 envir = d_env)
  }

  target_dates <- sort(as.Date(names(eval_dates_keys)))
  n_m <- nrow(dt)
  idx <- 1L
  snap_list <- vector("list", length(target_dates))

  for (ti in seq_along(target_dates)) {
    td <- target_dates[ti]
    # Process ALL matches strictly BEFORE td (match_date <= td - 1L)
    while (idx <= n_m && dates_all[idx] < td) {
      upd_st(p1k[idx], dates_all[idx], a1[idx], tot_s[idx])
      upd_st(p2k[idx], dates_all[idx], a2[idx], tot_s[idx])
      idx <- idx + 1L
    }
    sub <- eval_dates_keys[[as.character(td)]]
    keys <- unique(c(sub$k_lo, sub$k_hi))
    mat <- vapply(keys, function(k) get_st_as_of(k, td - 1L), numeric(2))
    snap_list[[ti]] <- tibble::tibble(
      match_date = td,
      player_key = keys,
      kal_mu = mat[1, ],
      kal_sd = mat[2, ]
    )
  }
  bind_rows(snap_list)
}

predict_vec_grouped <- function(is_sets_v, first_to_v, eta_v, fsd_v, b0) {
  n <- length(eta_v)
  ph <- numeric(n)
  ft_v <- pmax(3L, as.integer(first_to_v))
  tb_v <- is_sets_v & (ft_v >= 4L)
  grp_key <- paste(as.integer(is_sets_v), ft_v, as.integer(tb_v), sep = "_")
  split_idx <- split(seq_len(n), grp_key)
  for (idx in split_idx) {
    i1 <- idx[1L]
    ph[idx] <- prob_match_integrated(
      b0 = b0,
      eta_skill = eta_v[idx],
      match_form_sd = fsd_v[idx],
      format = if (isTRUE(is_sets_v[i1])) "sets" else "legs",
      first_to = ft_v[i1],
      first_to_legs = 3L,
      tiebreak_deciding_set = isTRUE(tb_v[i1])
    )
  }
  ph
}

# Helper: compute match probabilities for a given Kalman snapshot and blend weight (vectorized!)
score_arms <- function(df, kal_snap, leg_mod, kalman_weight = 0.50, need_v6_kal = TRUE) {
  d <- df |>
    left_join(kal_snap |> rename(k_lo = player_key, k_mu_lo = kal_mu, k_sd_lo = kal_sd),
              by = c("match_date", "k_lo")) |>
    left_join(kal_snap |> rename(k_hi = player_key, k_mu_hi = kal_mu, k_sd_hi = kal_sd),
              by = c("match_date", "k_hi"))

  ep_sc  <- leg_mod$epistemic_scale %||% 0.85
  eta_sc <- leg_mod$eta_scale %||% 1.0
  eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc
  w <- kalman_weight

  fsd_base <- ifelse(d$is_sets, leg_mod$match_form_sd_sets, leg_mod$match_form_sd)
  fsd_v6   <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (d$sd_lo^2 + d$sd_hi^2))
  fsd_kal  <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (d$k_sd_lo^2 + d$k_sd_hi^2))
  fsd_hyb  <- (1 - w) * fsd_v6 + w * fsd_kal

  common_non_avg <- leg_mod$b_bt * (d$bt_lo - d$bt_hi) +
    (leg_mod$b_stage %||% 0.015) * (d$stg_lo - d$stg_hi) +
    (leg_mod$b_cva %||% 0.60) * (d$cva_lo - d$cva_hi) +
    (leg_mod$b_major_exp %||% 0.010) * (d$maj_lo - d$maj_hi)

  eta_v6   <- eta_sc * (leg_mod$b_avg * (d$avg_lo - d$avg_hi) + common_non_avg)
  eta_kal  <- eta_sc * (leg_mod$b_avg * (d$k_mu_lo - d$k_mu_hi) + common_non_avg)
  eta_hyb  <- (1 - w) * eta_v6 + w * eta_kal
  avg_ship_lo <- (1 - w) * d$avg_lo + w * d$k_mu_lo
  avg_ship_hi <- (1 - w) * d$avg_hi + w * d$k_mu_hi
  eta_ship <- eta_sc * (leg_mod$b_avg * (avg_ship_lo - avg_ship_hi) + common_non_avg)

  if (isTRUE(need_v6_kal)) {
    d$p_v6  <- predict_vec_grouped(d$is_sets, d$first_to, eta_v6,  fsd_v6,  leg_mod$b0)
    d$p_kal <- predict_vec_grouped(d$is_sets, d$first_to, eta_kal, fsd_kal, leg_mod$b0)
  }
  d$p_hyb_eta  <- predict_vec_grouped(d$is_sets, d$first_to, eta_hyb,  fsd_hyb, leg_mod$b0)
  d$p_hyb_ship <- predict_vec_grouped(d$is_sets, d$first_to, eta_ship, fsd_v6,  leg_mod$b0)
  d
}

logloss_vec <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(p) + (1 - y) * log(1 - p))
}

paired_boot_ci <- function(diff_vec, n_boot = 2000L, seed = 20261210L) {
  set.seed(seed)
  n <- length(diff_vec)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  boots <- colMeans(matrix(diff_vec[idx], nrow = n, ncol = n_boot))
  qs <- stats::quantile(boots, probs = c(0.025, 0.975), names = FALSE)
  list(mean = mean(diff_vec), lo = qs[1], hi = qs[2], se = stats::sd(boots))
}

cap8_roi <- function(y, p_mod, p_mkt, odds_lo, odds_hi, thr = 0.03, comm = 0.02) {
  ba <- (p_mod - p_mkt) > thr & !is.na(odds_lo) & odds_lo > 1.01 & odds_lo <= 8.0
  bb <- (p_mkt - p_mod) > thr & !is.na(odds_hi) & odds_hi > 1.01 & odds_hi <= 8.0
  pnl <- c(ifelse(y[ba] == 1L, (odds_lo[ba] - 1) * (1 - comm), -1),
           ifelse(y[bb] == 0L, (odds_hi[bb] - 1) * (1 - comm), -1))
  if (length(pnl) == 0L) return(list(bets = 0L, roi = NA_real_, u = 0))
  list(bets = length(pnl), roi = 100 * mean(pnl), u = sum(pnl))
}

# 5. Primary prespecified comparison (default Kalman params: q_day=0.015, q_match=0.08, r_obs=32, w=0.50)
cli_h1("2. Fair Apples-to-Apples Primary Comparison (Both Arms Strictly as_of_date = d - 1)")
kal_def <- run_kalman_day_before(all_m, needed_by_date, q_day = 0.015, q_match = 0.08, r_obs = 32.0)
ev <- score_arms(base_df, kal_def, leg_mod, kalman_weight = 0.50)

y_v <- ev$m_won_lo
ll_bf       <- logloss_vec(y_v, ev$bf_p_lo)
ll_v6       <- logloss_vec(y_v, ev$p_v6)
ll_kal      <- logloss_vec(y_v, ev$p_kal)
ll_hyb_eta  <- logloss_vec(y_v, ev$p_hyb_eta)
ll_hyb_ship <- logloss_vec(y_v, ev$p_hyb_ship)

arms <- list(
  "v6_fresh (30d/150d)"  = list(p = ev$p_v6,       ll = ll_v6),
  "kalman_only (fresh)"  = list(p = ev$p_kal,      ll = ll_kal),
  "hybrid_eta_50_50"     = list(p = ev$p_hyb_eta,  ll = ll_hyb_eta),
  "hybrid_shipped_50_50" = list(p = ev$p_hyb_ship, ll = ll_hyb_ship)
)

cat(sprintf("\nBetfair Closing LL (n = %d): %.5f\n\n", nrow(ev), mean(ll_bf)))
cat(sprintf("%-22s | %7s | %8s | %22s | %8s | %22s | %s\n",
            "Arm", "Mod LL", "vs BF", "95% Boot CI (vs BF)", "vs v6", "95% Boot CI (vs v6)", "Cap<=8 ROI (>3pp)"))
cat(paste(rep("-", 128), collapse = ""), "\n")

for (nm in names(arms)) {
  a <- arms[[nm]]
  b_bf <- paired_boot_ci(a$ll - ll_bf)
  b_v6 <- paired_boot_ci(a$ll - ll_v6)
  r8   <- cap8_roi(y_v, a$p, ev$bf_p_lo, ev$bf_odds_lo, ev$bf_odds_hi)
  cat(sprintf("%-22s | %.5f | %+.5f | [%+.5f, %+.5f] | %+.5f | [%+.5f, %+.5f] | %3db %+6.2f%% (%+5.1fu)\n",
              nm, mean(a$ll), b_bf$mean, b_bf$lo, b_bf$hi,
              b_v6$mean, b_v6$lo, b_v6$hi, r8$bets, r8$roi, r8$u))
}

tt_eta  <- stats::t.test(ll_hyb_eta - ll_v6)
tt_ship <- stats::t.test(ll_hyb_ship - ll_v6)
tt_kal  <- stats::t.test(ll_kal - ll_v6)
cat(sprintf("\nPaired t-tests vs fresh v6 (n = %d):\n", nrow(ev)))
cat(sprintf("  hybrid_eta_50_50     - v6_fresh: dLL = %+.5f (t = %+.2f, p = %.4f)\n", tt_eta$estimate, tt_eta$statistic, tt_eta$p.value))
cat(sprintf("  hybrid_shipped_50_50 - v6_fresh: dLL = %+.5f (t = %+.2f, p = %.4f)\n", tt_ship$estimate, tt_ship$statistic, tt_ship$p.value))
cat(sprintf("  kalman_only          - v6_fresh: dLL = %+.5f (t = %+.2f, p = %.4f)\n", tt_kal$estimate, tt_kal$statistic, tt_kal$p.value))

# Save primary per-match predictions for independent verification
preds_out <- ev |>
  transmute(
    match_id, market_id, match_date, year = as.integer(format(match_date, "%Y")),
    tournament, tier, is_sets, first_to,
    k_lo, k_hi, y_lo = m_won_lo,
    p_mkt_close = bf_p_lo, bf_odds_lo, bf_odds_hi,
    p_v6_fresh = p_v6, p_kalman_fresh = p_kal,
    p_hyb_eta = p_hyb_eta, p_hyb_shipped = p_hyb_ship
  )
write_parquet(preds_out, file.path(out_dir, "kalman_fair_preds.parquet"))
cli_alert_success("Saved fair per-match Kalman predictions to {file.path(out_dir, 'kalman_fair_preds.parquet')}")

# 6. Structured Hyperparameter Sweep (logged cleanly; note in-sample selection warning)
cli_h1("3. Logged Hyperparameter Sweep (q_day x q_match x r_obs x kalman_weight)")
cli_alert_warning("Note: sweep below is evaluated on the same 2024-2026 n={nrow(ev)} sample and is logged for transparency, NOT as an OOS claim.")

grid <- expand.grid(
  q_day = c(0.005, 0.015, 0.030),
  q_match = c(0.04, 0.08, 0.16),
  r_obs = c(24.0, 32.0, 44.0),
  stringsAsFactors = FALSE
)

sweep_rows <- list()
for (g in seq_len(nrow(grid))) {
  qd <- grid$q_day[g]; qm <- grid$q_match[g]; ro <- grid$r_obs[g]
  ks <- run_kalman_day_before(all_m, needed_by_date, q_day = qd, q_match = qm, r_obs = ro)
  for (w in c(0.25, 0.50, 0.75, 1.00)) {
    sc <- score_arms(base_df, ks, leg_mod, kalman_weight = w, need_v6_kal = FALSE)
    ll_s <- logloss_vec(y_v, sc$p_hyb_ship)
    ll_e <- logloss_vec(y_v, sc$p_hyb_eta)
    sweep_rows[[length(sweep_rows) + 1L]] <- tibble::tibble(
      q_day = qd, q_match = qm, r_obs = ro, kalman_weight = w,
      ll_v6_fresh = mean(ll_v6),
      ll_bf_close = mean(ll_bf),
      ll_hyb_ship = mean(ll_s),
      dll_ship_vs_v6 = mean(ll_s - ll_v6),
      dll_ship_vs_bf = mean(ll_s - ll_bf),
      ll_hyb_eta = mean(ll_e),
      dll_eta_vs_v6 = mean(ll_e - ll_v6),
      dll_eta_vs_bf = mean(ll_e - ll_bf)
    )
  }
}

sweep_df <- bind_rows(sweep_rows) |> arrange(ll_hyb_ship)
write_parquet(sweep_df, file.path(out_dir, "kalman_sweep_results.parquet"))

cat("\nTop 10 hyperparameter configs by shipped avg_skill blend LL (out of ", nrow(sweep_df), " tested):\n", sep = "")
print(
  sweep_df |>
    head(10) |>
    mutate(across(starts_with("ll_") | starts_with("dll_"), ~ round(.x, 5))),
  n = 10, width = 160
)

cat("\nDefault config (q_day=0.015, q_match=0.08, r_obs=32, w=0.50) rank:",
    which(sweep_df$q_day == 0.015 & sweep_df$q_match == 0.08 & sweep_df$r_obs == 32 & sweep_df$kalman_weight == 0.50),
    "of", nrow(sweep_df), "\n")
cat("Configs beating fresh v6 (dll_ship_vs_v6 < 0):",
    sum(sweep_df$dll_ship_vs_v6 < 0), "/", nrow(sweep_df), "\n")
cat("Configs beating Betfair Close (dll_ship_vs_bf < 0):",
    sum(sweep_df$dll_ship_vs_bf < 0), "/", nrow(sweep_df), "\n")
