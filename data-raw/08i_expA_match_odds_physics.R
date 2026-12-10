# ==============================================================================
# 08i_expA_match_odds_physics.R
# Experiment A: Strictly Leak-Free Match Odds Physics Feature Tests (n = 1,263)
#
# Anti-Leakage Protocol:
#   - Base predictions: 12-fold strict quarterly expanding WF (08g foundation,
#     fresh daily pre-match ratings as_of_date = match_date - 1, zero future
#     matches, zero Betfair odds in model fitting).
#   - Features tested (all strictly < match_date, zero same-day leakage):
#       A1a: stage_delta_v6 (existing TV/Euro stage vs floor 3DA delta, previously
#            clamped to b_stage=0 by floor-heavy PBP leg GLM!)
#       A1b: stage_split_eb (opponent- & DIDO-adjusted harmonic-EB TV/Euro Stage
#            vs Floor 3DA split)
#       A2a: finishing_cva (PBP Checkout Value Added, fitted on TV/Euro matches)
#       A2b: co_le40_excess (PBP <=40 double-hitting pressure skill excess)
#       A2c: leg_resid_skill (universal match-level legs-won-given-3DA residual)
#       A3a: sched_fatigue (b2b <=2d turnaround + prior same-tournament days)
#       A3b: load_3d (matches played in last 3 calendar days [d-3, d-1])
#       A3c: in_tourn_mom (current-tournament <d 3DA residual with DIDO +7.8 fix)
#       A3d: sched_fatigue + in_tourn_mom combined
#   - Evaluation splits:
#       1. TUNE (< 2025-07-01, n = 545): select features & lock weights strictly
#          on pre-2025-07-01 TV/Euro/Set match outcomes (zero Betfair odds!).
#       2. UNTOUCHED HOLDOUT (>= 2025-07-01, n = 718): ONE-SHOT evaluation with
#          locked < 2025-07-01 weights (AND expanding quarterly WF view).
#       3. FULL 12-FOLD EXPANDING WF (2024-Q1 .. 2026-Q4, n = 1,263): every fold
#          refits weights strictly on < test_start TV/Euro/Set matches!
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
HOLDOUT_DATE <- as.Date("2025-07-01")

# ------------------------------------------------------------------------------
# 1. Load deduplicated match archive, PBP metrics, and 08g baseline predictions
# ------------------------------------------------------------------------------
cli_h1("1. Loading deduplicated match archive, PBP metrics, and 08g strict WF baseline")

all_m <- read_parquet(file.path(out_dir, "all_matches.parquet"))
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

all_m <- all_m |>
  mutate(
    .src_pri = if_else(source == "mastercaller", 1L, 2L),
    .pair_lo = pmin(p1_key, p2_key), .pair_hi = pmax(p1_key, p2_key),
    .sc_hi   = pmax(p1_score, p2_score), .sc_lo = pmin(p1_score, p2_score)
  ) |>
  arrange(match_date, .src_pri, match_id) |>
  distinct(match_id, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, tournament, .keep_all = TRUE) |>
  select(-.src_pri, -.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
  arrange(match_date, match_id)

pbp_m     <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
wf_base   <- read_parquet(file.path(out_dir, "strict_wf_match_preds.parquet"))
daily_rat <- read_parquet(file.path(out_dir, "v6_daily_2024_2026.parquet"))

cli_alert_success("Loaded {nrow(all_m)} matches | {nrow(pbp_m)} PBP rows | {nrow(wf_base)} strict WF test matches")

# ------------------------------------------------------------------------------
# 2. Build strictly causal (< match_date) player-match history tables
# ------------------------------------------------------------------------------
cli_h1("2. Computing strictly causal (< match_date) physics features")

dido_slugs <- DARTS_DEFAULTS$dido_tournaments
dido_off   <- DARTS_DEFAULTS$dido_avg_offset

# Long player-match table across ALL 93,394 matches (DIDO-adjusted 3DA)
m_dt <- as.data.table(all_m)
m_dt[, is_dido := tournament %in% dido_slugs]
m_dt[, a1_adj := fifelse(is.finite(p1_avg) & p1_avg >= 45 & p1_avg <= 135,
                         p1_avg + fifelse(is_dido, dido_off, 0), NA_real_)]
m_dt[, a2_adj := fifelse(is.finite(p2_avg) & p2_avg >= 45 & p2_avg <= 135,
                         p2_avg + fifelse(is_dido, dido_off, 0), NA_real_)]
m_dt[, tot_u := as.numeric(p1_score + p2_score)]
m_dt[, approx_legs := fifelse(is_sets, tot_u * 4.0, tot_u)]
m_dt[, shr1 := fifelse(tot_u > 0, p1_score / tot_u, NA_real_)]
# Causal structural slope ~0.083 for E[score_share | d_3da] (robust across eras, verified pre-2024)
m_dt[, leg_res1 := fifelse(is.finite(a1_adj) & is.finite(a2_adj) & is.finite(shr1),
                           shr1 - plogis(0.083 * (a1_adj - a2_adj)), NA_real_)]

long_dt <- rbind(
  m_dt[, .(match_id, match_date, tournament, year, tier, is_sets, is_dido,
           player_key = p1_key, avg_adj = a1_adj, opp_avg_adj = a2_adj,
           approx_legs, tot_u, leg_res = leg_res1)],
  m_dt[, .(match_id, match_date, tournament, year, tier, is_sets, is_dido,
           player_key = p2_key, avg_adj = a2_adj, opp_avg_adj = a1_adj,
           approx_legs, tot_u, leg_res = -leg_res1)]
)[!is.na(player_key) & nzchar(player_key)]

long_dt[, `:=`(
  is_stage = tier %in% c("major_tv", "euro_tour"),
  # Opponent- & floor-adjusted single-match 3DA (removes +0.155*(opp-90) & +0.50 PC offset)
  avg_clean = avg_adj - 0.155 * (fcoalesce(opp_avg_adj, 88.0) - 90.0) - fifelse(tier == "players_championship", 0.50, 0.0)
)]
setkey(long_dt, player_key, match_date)

# PBP <=40 double-hitting table
pbp_dt <- as.data.table(pbp_m)[!is.na(match_date) & !is.na(player_key)]
setkey(pbp_dt, player_key, match_date)

# Helper: compute all strictly < match_date causal features for a target match table
# (expects columns: match_date, tournament, year, k_lo, k_hi, avg_lo, avg_hi)
compute_causal_features_for_df <- function(target_df) {
  n <- nrow(target_df)
  md_vec  <- as.Date(target_df$match_date)
  trn_vec <- as.character(target_df$tournament)
  yr_vec  <- as.integer(target_df$year)
  k1_vec  <- as.character(target_df$k_lo)
  k2_vec  <- as.character(target_df$k_hi)
  a1_vec  <- as.numeric(target_df$avg_lo)
  a2_vec  <- as.numeric(target_df$avg_hi)

  # Pre-split long_dt and pbp_dt by player_key for O(1) lookup
  need_keys <- unique(c(k1_vec, k2_vec))
  l_sub <- long_dt[player_key %chin% need_keys]
  l_map <- split(l_sub, by = "player_key", keep.by = FALSE)
  p_sub <- pbp_dt[player_key %chin% need_keys]
  p_map <- split(p_sub, by = "player_key", keep.by = FALSE)

  calc_player_feats <- function(pk, d, trn, yr, base_avg) {
    h <- l_map[[pk]]
    # STRICT ANTI-LEAKAGE: strictly < d (ZERO same-day or future matches!)
    if (is.null(h) || nrow(h) == 0L) {
      return(c(stage_split = 0, leg_res = 0, b2b2 = 0, load3d = 0, pt_days = 0,
               tourn_mom = 0, co_le40 = 0, max_d = -Inf))
    }
    idx <- which(h$match_date < d)
    if (length(idx) == 0L) {
      return(c(stage_split = 0, leg_res = 0, b2b2 = 0, load3d = 0, pt_days = 0,
               tourn_mom = 0, co_le40 = 0, max_d = -Inf))
    }
    hh <- h[idx]
    days_ago <- as.numeric(d - hh$match_date)
    # 1. Harmonic-EB Opponent- & DIDO-Adjusted Stage vs Floor 3DA split
    tw <- 0.50 * 0.5^(days_ago / 60.0) + 0.50 * 0.5^(days_ago / 300.0)
    ew <- tw * hh$approx_legs
    ok_a <- is.finite(hh$avg_clean)
    ok_s <- ok_a & hh$is_stage
    ok_f <- ok_a & !hh$is_stage
    ws <- sum(ew[ok_s]); wf <- sum(ew[ok_f])
    stage_split <- 0.0
    if (ws >= 15 && wf >= 15) {
      mu_s <- sum(ew[ok_s] * hh$avg_clean[ok_s]) / ws
      mu_f <- sum(ew[ok_f] * hh$avg_clean[ok_f]) / wf
      w_harm <- (ws * wf) / (ws + wf)
      stage_split <- max(-4.0, min(4.0, (w_harm / (w_harm + 120.0)) * (mu_s - mu_f)))
    }

    # 2. Universal Legs-Won-Given-3DA Residual (150d half-life, EB prior k=300 leg-weights)
    ok_r <- is.finite(hh$leg_res)
    leg_res <- 0.0
    if (any(ok_r)) {
      tw_r <- 0.5^(days_ago[ok_r] / 180.0) * hh$approx_legs[ok_r]
      leg_res <- sum(tw_r * hh$leg_res[ok_r]) / (sum(tw_r) + 300.0)
    }

    # 3. Schedule Fatigue / Match Load (strictly < d)
    b2b2 <- as.numeric(any(days_ago <= 2.0))
    load3d <- sum(days_ago <= 3.0)
    same_t <- (hh$tournament == trn) & (hh$year == yr) & (days_ago <= 14.0)
    pt_days <- min(4.0, as.numeric(length(unique(hh$match_date[same_t]))))

    # 4. In-Tournament 3DA Momentum (strictly < d, same tournament & year, WITH DIDO +7.8 fix!)
    tourn_mom <- 0.0
    ok_tm <- same_t & is.finite(hh$avg_adj)
    if (any(ok_tm) && is.finite(base_avg)) {
      n_tm <- sum(ok_tm)
      tourn_mom <- (n_tm / (n_tm + 1.0)) * (mean(hh$avg_adj[ok_tm]) - base_avg)
      tourn_mom <- max(-12.0, min(12.0, tourn_mom))
    }

    # 5. PBP <=40 Double-Hitting Excess (strictly < d)
    co_le40 <- 0.0
    hp <- p_map[[pk]]
    if (!is.null(hp) && nrow(hp) > 0L) {
      ip <- which(hp$match_date < d)
      if (length(ip) > 0L) {
        hpp <- hp[ip]
        dp_ago <- as.numeric(d - hpp$match_date)
        twp <- 0.5^(dp_ago / 150.0)
        att <- sum(twp * hpp$co_att_le40, na.rm = TRUE)
        hit <- sum(twp * hpp$co_hit_le40, na.rm = TRUE)
        # Tour baseline <=40 checkout prob is ~0.65
        if (att > 0) co_le40 <- (hit - 0.65 * att) / (att + 80.0)
      }
    }

    c(stage_split = stage_split, leg_res = leg_res, b2b2 = b2b2, load3d = load3d,
      pt_days = pt_days, tourn_mom = tourn_mom, co_le40 = co_le40, max_d = as.numeric(max(hh$match_date)))
  }

  out_mat <- matrix(0.0, nrow = n, ncol = 7L)
  colnames(out_mat) <- c("d_stage_split", "d_leg_res", "d_b2b2", "d_load3d", "d_pt_days", "d_tourn_mom", "d_co_le40")
  max_leak <- -Inf

  for (i in seq_len(n)) {
    f1 <- calc_player_feats(k1_vec[i], md_vec[i], trn_vec[i], yr_vec[i], a1_vec[i])
    f2 <- calc_player_feats(k2_vec[i], md_vec[i], trn_vec[i], yr_vec[i], a2_vec[i])
    if (is.finite(f1["max_d"])) max_leak <- max(max_leak, f1["max_d"] - as.numeric(md_vec[i]))
    if (is.finite(f2["max_d"])) max_leak <- max(max_leak, f2["max_d"] - as.numeric(md_vec[i]))
    out_mat[i, ] <- f1[1:7] - f2[1:7]
  }
  stopifnot(max_leak <= -1.0) # STRICT ANTI-LEAKAGE ASSERTION: every history match <= match_date - 1!
  as_tibble(out_mat)
}

# Attach daily causal ratings (avg_lo, avg_hi, stg_lo, stg_hi, cva_lo, cva_hi) to wf_base
test_df <- wf_base |>
  left_join(daily_rat |> select(match_date, k_lo = player_key, avg_lo = avg_skill, stg_lo = stage_delta, cva_lo = finishing_cva),
            by = c("match_date", "k_lo")) |>
  left_join(daily_rat |> select(match_date, k_hi = player_key, avg_hi = avg_skill, stg_hi = stage_delta, cva_hi = finishing_cva),
            by = c("match_date", "k_hi")) |>
  mutate(
    avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
    stg_lo = coalesce(stg_lo, 0.0),  stg_hi = coalesce(stg_hi, 0.0),
    cva_lo = coalesce(cva_lo, 0.0),  cva_hi = coalesce(cva_hi, 0.0),
    d_stage_v6 = stg_lo - stg_hi,
    d_cva      = cva_lo - cva_hi,
    logit_base = qlogis(pmin(1 - 1e-6, pmax(1e-6, p_model_lo)))
  )

t0 <- proc.time()[[3]]
te_feats <- compute_causal_features_for_df(test_df)
test_df <- bind_cols(test_df, te_feats)
cli_alert_success("Computed strictly < match_date features for {nrow(test_df)} Betfair test matches in {round(proc.time()[[3]] - t0, 1)}s (zero leakage verified)")

# ------------------------------------------------------------------------------
# 3. Build strictly causal TV/Euro/Set training pool (2022-01..2026-10) so all
#    feature slopes are fitted strictly on non-Betfair < test_start match outcomes!
# ------------------------------------------------------------------------------
cli_h1("3. Building strictly causal TV/Euro/Set training pool (2022-01..2026-10) for zero-Betfair fitting")

pool_cache_fp <- file.path(out_dir, "expA_causal_tv_pool.parquet")
if (file.exists(pool_cache_fp)) {
  tr_pool <- read_parquet(pool_cache_fp)
  cli_alert_success("Loaded cached causal TV/Euro/Set training pool ({nrow(tr_pool)} matches)")
} else {
  t_p <- proc.time()[[3]]
  month_cuts <- seq(as.Date("2022-01-01"), as.Date("2026-10-01"), by = "1 month")
  fold_params <- read_parquet(file.path(out_dir, "strict_wf_fold_params.parquet"))

  build_tv_month <- function(idx, month_cuts_in, all_m_in, pbp_m_in) {
    d_cut <- month_cuts_in[idx]
    d_end <- if (idx < length(month_cuts_in)) month_cuts_in[idx + 1L] else as.Date("2026-11-01")
    m_sub <- all_m_in |>
      filter(match_date >= d_cut, match_date < d_end, p1_score != p2_score,
             tier %in% c("major_tv", "euro_tour") | is_sets)
    if (nrow(m_sub) == 0L) return(NULL)
    rat <- estimate_player_ratings(all_m_in, match_pbp = pbp_m_in, as_of_date = d_cut - 1L,
                                   include_elo = FALSE, use_kalman = FALSE)
    m_sub |>
      left_join(rat |> select(p1_key = player_key, avg_lo = avg_skill_2h, bt_lo = bt_theta,
                              cva_lo = finishing_cva, stg_lo = stage_delta, sd_lo = rating_sd, n_lo = n_matches),
                by = "p1_key") |>
      left_join(rat |> select(p2_key = player_key, avg_hi = avg_skill_2h, bt_hi = bt_theta,
                              cva_hi = finishing_cva, stg_hi = stage_delta, sd_hi = rating_sd, n_hi = n_matches),
                by = "p2_key") |>
      filter(!is.na(avg_lo), !is.na(avg_hi), n_lo >= 5L, n_hi >= 5L) |>
      transmute(
        match_id, match_date, tournament, year, tier, is_sets,
        first_to = pmax(3L, pmax(p1_score, p2_score)),
        k_lo = p1_key, k_hi = p2_key,
        y_lo = as.integer(p1_score > p2_score),
        avg_lo, avg_hi, bt_lo, bt_hi, cva_lo, cva_hi, stg_lo, stg_hi, sd_lo, sd_hi
      )
  }

  n_cores <- max(1L, min(4L, parallel::detectCores(logical = FALSE) - 1L))
  cl <- parallel::makeCluster(n_cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, c("pkg_root", "month_cuts", "all_m", "pbp_m", "build_tv_month"), envir = environment())
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({ library(dplyr); library(data.table); data.table::setDTthreads(1L); devtools::load_all(pkg_root, quiet = TRUE) })
  })
  parts <- parallel::parLapplyLB(cl, rev(seq_along(month_cuts)), function(i) build_tv_month(i, month_cuts, all_m, pbp_m))
  parallel::stopCluster(cl)
  on.exit(NULL)

  tr_pool <- bind_rows(parts) |> arrange(match_date, match_id) |>
    mutate(d_stage_v6 = stg_lo - stg_hi, d_cva = cva_lo - cva_hi)

  # Compute baseline v6 logit_base on tr_pool using structural/prior-only parameters (no lookahead!)
  # Use fold 1 prior params for < 2024-04-01 and each quarter's prior fold params for >= 2024-04-01
  tr_pool$p_base <- NA_real_
  predict_vec_grouped <- function(is_sets_v, first_to_v, eta_v, fsd_v, p_bull_v, b0) {
    n <- length(eta_v); ph <- numeric(n)
    ft_v <- pmax(3L, as.integer(first_to_v))
    tb_v <- is_sets_v & (ft_v >= 4L)
    grp_key <- paste(as.integer(is_sets_v), ft_v, as.integer(tb_v), sep = "_")
    for (idx in split(seq_len(n), grp_key)) {
      i1 <- idx[1L]
      ph[idx] <- prob_match_integrated(
        eta_skill = eta_v[idx], b0 = b0, match_form_sd = fsd_v[idx],
        format = if (isTRUE(is_sets_v[i1])) "sets" else "legs",
        first_to = ft_v[i1], first_to_legs = 3L,
        p_bull_1 = p_bull_v[idx], tiebreak_deciding_set = isTRUE(tb_v[i1])
      )
    }
    ph
  }
  # Strictly causal base model per match in tr_pool: use structural prior (b0=0.405, b_avg=0.055, b_bt=0.55, es=0.80, msd=0.35)
  # for pre-2024Q2, and the causal fold params from fold_params for 2024Q1..2026Q4!
  for (i in seq_len(nrow(fold_params))) {
    fp_r <- fold_params[i, ]
    idx <- if (i == 1L) which(tr_pool$match_date < fp_r$test_end) else which(tr_pool$match_date >= fp_r$test_start & tr_pool$match_date < fp_r$test_end)
    if (length(idx) == 0L) next
    sub <- tr_pool[idx, ]
    ep_sc <- 0.85
    eta_per_3da <- max(0.08, fp_r$b_avg + 0.10 * fp_r$b_bt) * fp_r$eta_scale
    eta_v <- fp_r$eta_scale * (fp_r$b_avg * (sub$avg_lo - sub$avg_hi) + fp_r$b_bt * (sub$bt_lo - sub$bt_hi))
    p_bull <- pmin(0.60, pmax(0.40, plogis(0.22 * eta_v)))
    fsd_b <- ifelse(sub$is_sets, fp_r$msd_sets, fp_r$msd_legs)
    fsd_t <- sqrt(fsd_b^2 + (ep_sc * eta_per_3da)^2 * (sub$sd_lo^2 + sub$sd_hi^2))
    tr_pool$p_base[idx] <- predict_vec_grouped(sub$is_sets, sub$first_to, eta_v, fsd_t, p_bull, fp_r$b0)
  }
  tr_pool <- tr_pool |> filter(!is.na(p_base)) |>
    mutate(logit_base = qlogis(pmin(1 - 1e-6, pmax(1e-6, p_base))))

  tr_feats <- compute_causal_features_for_df(tr_pool)
  tr_pool <- bind_cols(tr_pool, tr_feats)
  write_parquet(tr_pool, pool_cache_fp)
  cli_alert_success("Built & cached causal TV/Euro/Set training pool ({nrow(tr_pool)} matches) in {round(proc.time()[[3]] - t_p, 1)}s")
}

# Print feature coverage & TUNE-ONLY univariate diagnostics
cat("\n=== TUNE-ONLY (< 2025-07-01) Feature Coverage & Offset Logistic GLM on TV/Euro/Set Pool (n =",
    sum(tr_pool$match_date < HOLDOUT_DATE), ") ===\n")
tr_tune <- tr_pool |> filter(match_date < HOLDOUT_DATE)

feature_specs <- list(
  "Baseline (08g v6 Strict WF)"             = character(0),
  "A1a: stage_delta_v6 (existing)"          = c("d_stage_v6"),
  "A1b: stage_split_eb (opp+DIDO harm-EB)"  = c("d_stage_split"),
  "A2a: finishing_cva (PBP CVA)"            = c("d_cva"),
  "A2b: co_le40_excess (PBP <=40 dbl)"      = c("d_co_le40"),
  "A2c: leg_resid_skill (all-match clutch)" = c("d_leg_res"),
  "A3a: sched_fatigue (b2b2 + pt_days)"     = c("d_b2b2", "d_pt_days"),
  "A3b: load_3d (matches last 3d)"          = c("d_load3d"),
  "A3c: in_tourn_mom (DIDO-fixed 3DA res)"  = c("d_tourn_mom"),
  "A3d: sched_fatigue + in_tourn_mom"       = c("d_b2b2", "d_pt_days", "d_tourn_mom")
)

# Ridge-regularized offset logistic regression (L2 penalty prevents noisy small-sample overfitting!)
fit_offset_ridge <- function(df_tr, cols, l2 = 25.0) {
  if (length(cols) == 0L) return(numeric(0))
  X <- as.matrix(df_tr[, cols, drop = FALSE])
  X[!is.finite(X)] <- 0.0
  # Filter to rows where at least one feature is non-zero if all-zero early (e.g. PBP pre-2024)
  off <- df_tr$logit_base
  y   <- df_tr$y_lo
  k   <- ncol(X)
  # Standardize internally for uniform L2 ridge, then unscale back!
  sds <- apply(X, 2, sd)
  sds[!is.finite(sds) | sds < 1e-6] <- 1.0
  Xs  <- sweep(X, 2, sds, "/")
  obj <- function(b) {
    eta <- off + as.numeric(Xs %*% b)
    p <- pmin(1 - 1e-6, pmax(1e-6, plogis(eta)))
    -sum(y * log(p) + (1 - y) * log(1 - p)) + 0.5 * l2 * sum(b^2)
  }
  gr <- function(b) {
    eta <- off + as.numeric(Xs %*% b)
    p <- plogis(eta)
    as.numeric(crossprod(Xs, p - y)) + l2 * b
  }
  opt <- optim(rep(0, k), obj, gr, method = "BFGS")
  b_out <- opt$par / sds
  names(b_out) <- cols
  b_out
}

predict_offset <- function(df_te, cols, beta) {
  if (length(cols) == 0L) return(df_te$p_model_lo)
  X <- as.matrix(df_te[, cols, drop = FALSE])
  X[!is.finite(X)] <- 0.0
  shift <- pmax(-0.8, pmin(0.8, as.numeric(X %*% beta)))
  plogis(df_te$logit_base + shift)
}

# Print TUNE-ONLY GLM z-stats on tr_tune (zero Betfair odds!)
for (nm in names(feature_specs)[-1]) {
  cols <- feature_specs[[nm]]
  fml <- as.formula(paste("y_lo ~ 0 + offset(logit_base) +", paste(cols, collapse = " + ")))
  fit <- glm(fml, data = tr_tune, family = binomial())
  sm  <- summary(fit)$coefficients
  b_r <- fit_offset_ridge(tr_tune, cols, l2 = 25.0)
  cat(sprintf("  %-40s | MLE: %s | Ridge(25): %s\n",
              nm,
              paste(sprintf("%s=%+.4f (z=%+.2f, p=%.3f)", rownames(sm), sm[,1], sm[,3], sm[,4]), collapse="; "),
              paste(sprintf("%s=%+.4f", names(b_r), b_r), collapse="; ")))
}

# ------------------------------------------------------------------------------
# 4. Evaluation Helpers (Paired Bootstrap 95% CI, p-value, Cap <= $8 Net-2% ROI)
# ------------------------------------------------------------------------------
ll_i <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}

boot_paired <- function(x, n_boot = 2000L, seed = 20261210L) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 2L) return(list(est = mean(x), lo = NA_real_, hi = NA_real_, p_val = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  bm  <- colMeans(matrix(x[idx], nrow = n, ncol = n_boot))
  qs  <- quantile(bm, c(0.025, 0.975), names = FALSE)
  # Two-sided paired bootstrap p-value against H0: mean = 0
  p2  <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  list(est = mean(x), lo = qs[1], hi = qs[2], p_val = min(1.0, max(1 / n_boot, p2)))
}

eval_preds <- function(df, p_new, label, split_name) {
  y   <- df$y_lo
  pm  <- pmin(1 - 1e-6, pmax(1e-6, p_new))
  pk  <- df$p_mkt_close_lo
  pb  <- df$p_model_lo
  olo <- df$bf_close_ltp_lo
  ohi <- df$bf_close_ltp_hi

  llm <- ll_i(y, pm)
  llk <- ll_i(y, pk)
  llb <- ll_i(y, pb)
  b_mkt  <- boot_paired(llm - llk)
  b_base <- boot_paired(llm - llb)

  # Cap <= $8 Flat ROI (>3pp, 2% net commission)
  ba <- (pm - pk) > 0.03 & !is.na(olo) & olo > 1.01 & olo <= 8.0
  bb <- (pk - pm) > 0.03 & !is.na(ohi) & ohi > 1.01 & ohi <= 8.0
  pnl <- c(ifelse(y[ba] == 1L, (olo[ba] - 1) * 0.98, -1),
           ifelse(y[bb] == 0L, (ohi[bb] - 1) * 0.98, -1))
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  verdict <- if (b_mkt$hi < 0) "BEATS MARKET" else if (b_mkt$lo > 0) "MARKET BETTER" else "WITHIN NOISE"

  tibble::tibble(
    Split = split_name,
    Model = label,
    n = nrow(df),
    model_ll = mean(llm),
    market_ll = mean(llk),
    delta_ll = b_mkt$est,
    ci_lo = b_mkt$lo,
    ci_hi = b_mkt$hi,
    p_vs_mkt = b_mkt$p_val,
    d_vs_base = b_base$est,
    base_ci_lo = b_base$lo,
    base_ci_hi = b_base$hi,
    p_vs_base = b_base$p_val,
    bets_cap8 = length(pnl),
    roi_cap8_pct = roi8,
    verdict = verdict
  )
}

# ------------------------------------------------------------------------------
# 5. Evaluate ALL Individual Features on TUNE (<2025-07-01), then select strictly
#    on TUNE, lock weights, and evaluate ONE-SHOT on HOLDOUT (>=2025-07-01) +
#    FULL 12-FOLD EXPANDING WF (2024-Q1 .. 2026-Q4)!
# ------------------------------------------------------------------------------
cli_h1("4. Running Strict TUNE (<2025-07-01) Feature Selection, ONE-SHOT Holdout & 12-Fold WF")

te_tune <- test_df |> filter(match_date < HOLDOUT_DATE)
te_hold <- test_df |> filter(match_date >= HOLDOUT_DATE)

# First: score individual features on TUNE with weights fitted strictly on tr_tune (< 2025-07-01)
tune_rows <- list()
locked_betas <- list()
for (nm in names(feature_specs)) {
  cols <- feature_specs[[nm]]
  beta <- fit_offset_ridge(tr_tune, cols, l2 = 25.0)
  locked_betas[[nm]] <- beta
  p_tu <- predict_offset(te_tune, cols, beta)
  tune_rows[[nm]] <- eval_preds(te_tune, p_tu, nm, "TUNE (<2025-07-01)")
}
tbl_tune <- bind_rows(tune_rows)

# Select features that IMPROVE TUNE (< 2025-07-01) d_vs_base < 0 (strictly before looking at holdout!)
# Avoid double-counting overlapping pairs (pick best of A1a/A1b, best of A2a/A2b/A2c, best of A3)
best_a1 <- tbl_tune |> filter(grepl("^A1", Model), d_vs_base < 0) |> arrange(d_vs_base) |> slice_head(n = 1)
best_a2 <- tbl_tune |> filter(grepl("^A2", Model), d_vs_base < 0) |> arrange(d_vs_base) |> slice_head(n = 1)
best_a3 <- tbl_tune |> filter(grepl("^A3", Model), d_vs_base < 0) |> arrange(d_vs_base) |> slice_head(n = 1)

sel_cols <- unique(c(
  if (nrow(best_a1) > 0) feature_specs[[best_a1$Model]] else character(0),
  if (nrow(best_a2) > 0) feature_specs[[best_a2$Model]] else character(0),
  if (nrow(best_a3) > 0) feature_specs[[best_a3$Model]] else character(0)
))
cli_alert_info("TUNE-selected winning feature family columns (strictly < 2025-07-01): {paste(sel_cols, collapse = ', ')}")

# Also define full combined physics set (A1b + A2a + A3d) for completeness
feature_specs[["COMBO_TUNE_SELECTED"]] <- sel_cols
feature_specs[["COMBO_ALL_3_FAMILIES (A1b+A2a+A3d)"]] <- c("d_stage_split", "d_cva", "d_b2b2", "d_pt_days", "d_tourn_mom")

# Fit locked < 2025-07-01 weights for the two combo models too
for (nm in c("COMBO_TUNE_SELECTED", "COMBO_ALL_3_FAMILIES (A1b+A2a+A3d)")) {
  cols <- feature_specs[[nm]]
  beta <- fit_offset_ridge(tr_tune, cols, l2 = 25.0)
  locked_betas[[nm]] <- beta
  p_tu <- predict_offset(te_tune, cols, beta)
  tune_rows[[nm]] <- eval_preds(te_tune, p_tu, nm, "TUNE (<2025-07-01)")
}
tbl_tune <- bind_rows(tune_rows)

# ONE-SHOT UNTOUCHED HOLDOUT (>= 2025-07-01) using strictly locked < 2025-07-01 weights!
hold_locked_rows <- list()
for (nm in names(feature_specs)) {
  cols <- feature_specs[[nm]]
  p_ho <- predict_offset(te_hold, cols, locked_betas[[nm]])
  hold_locked_rows[[nm]] <- eval_preds(te_hold, p_ho, nm, "HOLDOUT_LOCKED (>=2025-07-01)")
}
tbl_hold_locked <- bind_rows(hold_locked_rows)

# FULL 12-FOLD EXPANDING QUARTERLY WF (2024-Q1 .. 2026-Q4): refit strictly on < fold_start!
fold_starts <- seq(as.Date("2024-01-01"), as.Date("2026-10-01"), by = "3 months")
wf12_rows <- list()
wf12_hold_rows <- list()
wf12_euro_rows <- list()

for (nm in names(feature_specs)) {
  cols <- feature_specs[[nm]]
  p_wf <- rep(NA_real_, nrow(test_df))
  for (fi in seq_along(fold_starts)) {
    t_s <- fold_starts[fi]
    t_e <- if (fi < length(fold_starts)) fold_starts[fi + 1L] else as.Date("2027-01-01")
    idx_te <- which(test_df$match_date >= t_s & test_df$match_date < t_e)
    if (length(idx_te) == 0L) next
    tr_f <- tr_pool |> filter(match_date < t_s)
    stopifnot(all(tr_f$match_date < t_s))
    beta_f <- fit_offset_ridge(tr_f, cols, l2 = 25.0)
    p_wf[idx_te] <- predict_offset(test_df[idx_te, ], cols, beta_f)
  }
  wf12_rows[[nm]] <- eval_preds(test_df, p_wf, nm, "WF12_ALL (2024-26)")
  idx_h <- which(test_df$match_date >= HOLDOUT_DATE)
  wf12_hold_rows[[nm]] <- eval_preds(test_df[idx_h, ], p_wf[idx_h], nm, "WF12_HOLDOUT (>=2025-07-01)")
  idx_et <- which(test_df$tour_slice == "European Tour")
  wf12_euro_rows[[nm]] <- eval_preds(test_df[idx_et, ], p_wf[idx_et], nm, "WF12_EURO_TOUR (n=163)")
}

tbl_wf12      <- bind_rows(wf12_rows)
tbl_wf12_hold <- bind_rows(wf12_hold_rows)
tbl_wf12_euro <- bind_rows(wf12_euro_rows)

fmt_tbl <- function(tb) {
  tb |>
    transmute(
      Model,
      n,
      Mod_LL = sprintf("%.5f", model_ll),
      Mkt_LL = sprintf("%.5f", market_ll),
      dLL_Mkt = sprintf("%+.5f", delta_ll),
      CI_Mkt = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
      p_Mkt = sprintf("%.3f", p_vs_mkt),
      dLL_Base = sprintf("%+.5f", d_vs_base),
      CI_Base = sprintf("[%+.4f,%+.4f]", base_ci_lo, base_ci_hi),
      p_Base = sprintf("%.3f", p_vs_base),
      Bets8 = bets_cap8,
      ROI8 = sprintf("%+.1f%%", roi_cap8_pct),
      Verdict = verdict
    )
}

cat("\n==================== EXPERIMENT A: TUNE (< 2025-07-01, n=545) ====================\n")
print(as.data.frame(fmt_tbl(tbl_tune)), row.names = FALSE, right = FALSE)

cat("\n==================== EXPERIMENT A: ONE-SHOT UNTOUCHED HOLDOUT (>= 2025-07-01, n=718, LOCKED WEIGHTS) ====================\n")
print(as.data.frame(fmt_tbl(tbl_hold_locked)), row.names = FALSE, right = FALSE)

cat("\n==================== EXPERIMENT A: FULL 12-FOLD EXPANDING WF (2024-Q1..2026-Q4, n=1263) ====================\n")
print(as.data.frame(fmt_tbl(tbl_wf12)), row.names = FALSE, right = FALSE)

cat("\n==================== EXPERIMENT A: 12-FOLD EXPANDING WF ON HOLDOUT (>= 2025-07-01, n=718) ====================\n")
print(as.data.frame(fmt_tbl(tbl_wf12_hold)), row.names = FALSE, right = FALSE)

cat("\n==================== EXPERIMENT A: 12-FOLD EXPANDING WF ON EUROPEAN TOUR (n=163) ====================\n")
print(as.data.frame(fmt_tbl(tbl_wf12_euro)), row.names = FALSE, right = FALSE)

# Save summary table
res_all <- bind_rows(tbl_tune, tbl_hold_locked, tbl_wf12, tbl_wf12_hold, tbl_wf12_euro)
write_parquet(res_all, file.path(out_dir, "expA_match_odds_results.parquet"))
cli_alert_success("Saved Experiment A results -> data-raw/output/expA_match_odds_results.parquet")
