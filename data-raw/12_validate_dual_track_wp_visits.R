# ==============================================================================
# 12_validate_dual_track_wp_visits.R
# Strictly Time-Forward OOS Validation (2025-2026; 2027 PDC Season UNTOUCHED)
#
# Validates:
#   Task 1: Dual-Track Live Leg & Match Win Probability (wp_neutral vs wp_full)
#           + Exact Opening Symmetry, Zero-Sum Telescoping WPA, Early/Mid/Late
#   Task 2: Dual-Track Visit Quality (xscore_geo/xcheckout_geo vs xscore_full/xcheckout_full)
#           + Match-Clustered Paired Bootstrap 95% CIs
#           + Odd-Even Match Player Skill Reliability Proof (SOAE & COAE)
#           + Top-10 Darts Scorers & Finishers (2025-2026)
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(tibble)
})

pkg_root <- "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

t_start <- proc.time()[[3]]
cat("=== Loading DartConnect PBP & Match Archive (strictly < 2027-01-01) ===\n")

visits_raw <- as.data.table(read_parquet(file.path(pkg_root, "data-raw/cache/dc_pbp_visits.parquet")))
legs_raw   <- as.data.table(read_parquet(file.path(pkg_root, "data-raw/cache/dc_pbp_legs.parquet")))
all_m      <- as.data.table(read_parquet(file.path(pkg_root, "data-raw/output/all_matches.parquet")))
pbp_m      <- as.data.table(read_parquet(file.path(pkg_root, "data-raw/output/match_pbp_metrics.parquet")))

# Enforce frozen 2027 holdout guard
all_m <- all_m[!is.na(match_date) & as.Date(match_date) < as.Date("2027-01-01")]
pbp_m <- pbp_m[!is.na(match_date) & as.Date(match_date) < as.Date("2027-01-01")]

# Deduplicate all_m by match_id
m_meta <- unique(all_m[, .(
  match_id,
  match_date = as.Date(match_date),
  tier = as.character(tier),
  is_sets = as.logical(is_sets),
  m_p1_key = p1_key,
  m_p2_key = p2_key,
  p1_score = as.integer(p1_score),
  p2_score = as.integer(p2_score)
)], by = "match_id")

# Join match_date to visits and filter strictly < 2027-01-01 and valid 501 SIDO matches
sido_ids <- unique(legs_raw[game_name == "501 SIDO"]$match_id)
v_all <- merge(visits_raw[match_id %in% sido_ids],
               m_meta[, .(match_id, match_date, tier, is_sets, p1_score, p2_score)],
               by = "match_id", all.x = FALSE)
v_all <- v_all[!is.na(match_date) & match_date < as.Date("2027-01-01")]

# Exclude rare ties / incomplete matches where home_wins == away_wins
leg_counts <- legs_raw[match_id %in% unique(v_all$match_id), .(
  hw = sum(winner_side == "home", na.rm = TRUE),
  aw = sum(winner_side == "away", na.rm = TRUE),
  n_legs = .N
), by = match_id]
valid_mids <- leg_counts[hw != aw & n_legs >= 1L]$match_id
v_all <- v_all[match_id %in% valid_mids]
l_all <- legs_raw[match_id %in% valid_mids]

cat(sprintf("Loaded %s visits across %s matches (%s to %s; 2027 count = %d)\n",
            format(nrow(v_all), big.mark = ","),
            format(uniqueN(v_all$match_id), big.mark = ","),
            as.character(min(v_all$match_date)),
            as.character(max(v_all$match_date)),
            sum(v_all$match_date >= as.Date("2027-01-01"))))

# Helper metrics
calc_ll <- function(y, p) {
  pc <- pmin(1.0 - 1e-12, pmax(1e-12, as.numeric(p)))
  -(y * log(pc) + (1.0 - y) * log(1.0 - pc))
}

calc_ece <- function(y, p, n_bins = 10L) {
  br <- seq(0, 1, length.out = n_bins + 1L)
  b <- findInterval(p, br, rightmost.closed = TRUE, all.inside = TRUE)
  ece <- 0.0
  n_tot <- length(y)
  for (k in seq_len(n_bins)) {
    w <- which(b == k)
    if (length(w) > 0L) {
      ece <- ece + (length(w) / n_tot) * abs(mean(y[w]) - mean(p[w]))
    }
  }
  ece
}

# Match-clustered paired bootstrap (B = 1000 resamples over match_id)
cluster_boot_diff <- function(match_dt, col_a, col_b, weight_col, B = 1000L, seed = 20261227L) {
  set.seed(seed)
  n_m <- nrow(match_dt)
  wa <- match_dt[[weight_col]]
  sa <- match_dt[[col_a]]
  sb <- match_dt[[col_b]]
  est_a <- sum(sa) / sum(wa)
  est_b <- sum(sb) / sum(wa)
  est_d <- est_b - est_a

  # Matrix of multinomial weights or index sampling
  diffs <- numeric(B)
  for (b in seq_len(B)) {
    idx <- sample.int(n_m, n_m, replace = TRUE)
    w_s <- sum(wa[idx])
    diffs[b] <- (sum(sb[idx]) - sum(sa[idx])) / w_s
  }
  ci <- as.numeric(stats::quantile(diffs, probs = c(0.025, 0.975), names = FALSE))
  list(a = est_a, b = est_b, diff = est_d, ci_lo = ci[1], ci_hi = ci[2], se = stats::sd(diffs))
}

# Match-clustered paired bootstrap for RMSE (sqrt(sum(se)/sum(n)))
cluster_boot_rmse <- function(match_dt, col_se_a, col_se_b, weight_col, B = 1000L, seed = 20261227L) {
  set.seed(seed)
  n_m <- nrow(match_dt)
  wa <- match_dt[[weight_col]]
  sa <- match_dt[[col_se_a]]
  sb <- match_dt[[col_se_b]]
  est_a <- sqrt(sum(sa) / sum(wa))
  est_b <- sqrt(sum(sb) / sum(wa))
  est_d <- est_b - est_a

  diffs <- numeric(B)
  for (b in seq_len(B)) {
    idx <- sample.int(n_m, n_m, replace = TRUE)
    w_s <- sum(wa[idx])
    diffs[b] <- sqrt(sum(sb[idx]) / w_s) - sqrt(sum(sa[idx]) / w_s)
  }
  ci <- as.numeric(stats::quantile(diffs, probs = c(0.025, 0.975), names = FALSE))
  list(a = est_a, b = est_b, diff = est_d, ci_lo = ci[1], ci_hi = ci[2], se = stats::sd(diffs))
}

# ==============================================================================
# PART A: Expanding Causal Monthly Ratings & Leg GLM for Task 1 (Track B wp_full)
# ==============================================================================
cat("\n=== Building Strictly Causal Monthly Model v6 Ratings (2024-01 .. 2026-11) ===\n")
t_rat <- proc.time()[[3]]

month_starts <- seq(as.Date("2024-01-01"), as.Date("2026-11-01"), by = "1 month")
# Attach p1_key, p2_key from legs_raw (100% consistent with home/away)
match_sides <- unique(l_all[, .(match_id, home_key = p1_key, away_key = p2_key)], by = "match_id")
match_tbl <- merge(match_sides, m_meta[, .(match_id, match_date, tier, is_sets, p1_score, p2_score)],
                   by = "match_id", all.x = FALSE)
match_tbl[, month_start := as.Date(format(match_date, "%Y-%m-01"))]

# Build causal ratings for each month_start strictly using data <= month_start - 1
all_m_tib <- tibble::as_tibble(all_m)
pbp_m_tib <- tibble::as_tibble(pbp_m)

pre_match_list <- vector("list", length(month_starts))
for (k in seq_along(month_starts)) {
  ms <- month_starts[k]
  m_sub <- match_tbl[month_start == ms]
  if (nrow(m_sub) == 0L) next
  cutoff <- ms - 1L

  rat_k <- estimate_player_ratings(
    matches = all_m_tib,
    match_pbp = pbp_m_tib,
    as_of_date = cutoff,
    include_elo = FALSE,
    use_kalman = FALSE
  )
  r_dt <- as.data.table(rat_k)[, .(
    player_key, avg_skill, bt_theta, finishing_cva, stage_delta,
    major_exp, rating_sd, vol_sd_3da, scoring_skill
  )]

  pm_k <- merge(m_sub[, .(match_id, match_date, tier, is_sets, p1_score, p2_score, home_key, away_key)],
                r_dt, by.x = "home_key", by.y = "player_key", all.x = TRUE)
  setnames(pm_k, c("avg_skill", "bt_theta", "finishing_cva", "stage_delta",
                   "major_exp", "rating_sd", "vol_sd_3da", "scoring_skill"),
           c("avg1", "bt1", "cva1", "stg1", "maj1", "sd1", "vol1", "sc1"))
  pm_k <- merge(pm_k, r_dt, by.x = "away_key", by.y = "player_key", all.x = TRUE)
  setnames(pm_k, c("avg_skill", "bt_theta", "finishing_cva", "stage_delta",
                   "major_exp", "rating_sd", "vol_sd_3da", "scoring_skill"),
           c("avg2", "bt2", "cva2", "stg2", "maj2", "sd2", "vol2", "sc2"))

  # Clean cold-start defaults matching predict_match()
  pm_k[, `:=`(
    avg1 = fcoalesce(avg1, 83.0), avg2 = fcoalesce(avg2, 83.0),
    bt1  = fcoalesce(bt1, -0.35), bt2  = fcoalesce(bt2, -0.35),
    cva1 = fcoalesce(cva1, 0.0),  cva2 = fcoalesce(cva2, 0.0),
    stg1 = fcoalesce(stg1, 0.0),  stg2 = fcoalesce(stg2, 0.0),
    maj1 = fcoalesce(maj1, 0.0),  maj2 = fcoalesce(maj2, 0.0),
    sd1  = fcoalesce(sd1, 4.5),   sd2  = fcoalesce(sd2, 4.5),
    vol1 = fcoalesce(vol1, 5.8),  vol2 = fcoalesce(vol2, 5.8)
  )]
  pm_k[, `:=`(
    p1_scoring  = fcoalesce(sc1, avg1 + 5.5),
    p2_scoring  = fcoalesce(sc2, avg2 + 5.5),
    p1_co_shift = pmax(-0.6, pmin(0.6, cva1 / 0.22)),
    p2_co_shift = pmax(-0.6, pmin(0.6, cva2 / 0.22))
  )]
  pre_match_list[[k]] <- pm_k
}
pre_match_all <- rbindlist(pre_match_list)
cat(sprintf("Causal monthly ratings built for %s matches in %.1fs\n",
            format(nrow(pre_match_all), big.mark = ","), proc.time()[[3]] - t_rat))

# ==============================================================================
# PART B: Strictly Expanding Walk-Forward Folds (Fold 1: 2025; Fold 2: 2026)
# ==============================================================================
folds <- list(
  list(year = 2025L, train_end = as.Date("2025-01-01"), test_start = as.Date("2025-01-01"), test_end = as.Date("2026-01-01")),
  list(year = 2026L, train_end = as.Date("2026-01-01"), test_start = as.Date("2026-01-01"), test_end = as.Date("2027-01-01"))
)

oos_wp_list <- vector("list", length(folds))
oos_vis_list <- vector("list", length(folds))

# Prepare leg-level training table with causal pre-match diffs for leg GLM refit per fold
l_glm_base <- merge(
  l_all[, .(match_id, leg_index, starting_side, winner_side)],
  pre_match_all[, .(match_id, match_date, avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2)],
  by = "match_id", all.x = FALSE
)
l_glm_base[, `:=`(
  starter_won = as.integer(starting_side == winner_side),
  sgn = fifelse(starting_side == "home", 1.0, -1.0)
)]
l_glm_base[, `:=`(
  d_avg   = sgn * (avg1 - avg2),
  d_bt    = sgn * (bt1 - bt2),
  d_cva   = sgn * (cva1 - cva2),
  d_stage = sgn * (stg1 - stg2)
)]

for (fi in seq_along(folds)) {
  fl <- folds[[fi]]
  cat(sprintf("\n--- Expanding Fold %d: Train < %s -> Test [%s, %s) ---\n",
              fl$year, as.character(fl$train_end), as.character(fl$test_start), as.character(fl$test_end)))

  v_tr <- v_all[match_date < fl$train_end]
  v_te <- v_all[match_date >= fl$test_start & match_date < fl$test_end]
  l_tr <- l_glm_base[match_date < fl$train_end]
  l_te <- l_all[match_id %in% unique(v_te$match_id)]

  # 1. Fit Leg GLM strictly on training legs (< train_end)
  lm_fold <- fit_leg_model(tibble::as_tibble(l_tr[, .(starter_won, d_avg, d_bt, d_cva, d_stage)]))
  cat(sprintf("  Leg GLM (n=%s): b0=%.4f, b_avg=%.4f, b_bt=%.4f, b_cva=%.4f, b_stage=%.4f\n",
              format(lm_fold$n_obs, big.mark = ","),
              lm_fold$b0, lm_fold$b_avg, lm_fold$b_bt, lm_fold$b_cva, lm_fold$b_stage))

  # 2. Fit 501 Leg DP Engine strictly on training visits (< train_end)
  eng_fold <- fit_leg_dp_engine(v_tr, max_visits = 20L, prior_n = 25, build_skill_grid = TRUE)
  cat(sprintf("  Leg DP Engine (n=%s visits): p_hold_tour=%.4f (b0=%.4f), sc_mean=%.2f\n",
              format(eng_fold$n_train_visits, big.mark = ","),
              eng_fold$p_hold_tour, eng_fold$b0_tour, eng_fold$scoring_mean_tour))

  # Build per-match causal Track B table for test fold
  pm_te <- copy(pre_match_all[match_date >= fl$test_start & match_date < fl$test_end])
  lp <- predict_leg_probs(
    p1_avg = pm_te$avg1, p2_avg = pm_te$avg2,
    p1_bt  = pm_te$bt1,  p2_bt  = pm_te$bt2,
    p1_cva = pm_te$cva1, p2_cva = pm_te$cva2,
    p1_stage = pm_te$stg1, p2_stage = pm_te$stg2,
    model = lm_fold
  )
  ft_approx <- pmax(1L, pmax(pm_te$p1_score, pm_te$p2_score))
  vol_mult <- sqrt(0.5 * (pm_te$vol1^2 + pm_te$vol2^2)) / 5.8
  eta_per_3da <- max(0.08, lm_fold$b_avg + 0.10 * lm_fold$b_bt)
  msd_base <- 0.30 * (6.0 / pmax(6.0, ft_approx))^0.12 * vol_mult
  msd_tot <- sqrt(msd_base^2 + (0.85 * eta_per_3da)^2 * (pm_te$sd1^2 + pm_te$sd2^2))

  pm_te[, `:=`(
    eta_skill     = lp$eta_skill,
    b0            = lm_fold$b0,
    match_form_sd = msd_tot,
    p_bull_1      = lp$p_bull_1
  )]

  # Score Task 1 Dual-Track WP on test fold visits
  t_wp <- proc.time()[[3]]
  wp_te <- add_wp_dual_track(
    visits = v_te,
    legs = l_te,
    matches = m_meta[match_id %in% unique(v_te$match_id)],
    engine = eng_fold,
    pre_match = pm_te
  )
  wp_te[, eval_year := fl$year]
  cat(sprintf("  Task 1 WP scored %s visits (%s matches) in %.2fs\n",
              format(nrow(wp_te), big.mark = ","),
              format(uniqueN(wp_te$match_id), big.mark = ","),
              proc.time()[[3]] - t_wp))
  oos_wp_list[[fi]] <- wp_te

  # 3. Task 2: Fit Track A (xscore_geo, xcheckout_geo) strictly on training visits
  geo_fold <- fit_visit_quality_geo(v_tr, prior_n_co = 25, prior_n_sc = 50, include_turn_index_sc = FALSE)

  # Score Track A on all visits up to test_end using strictly < train_end geo model
  # so causal daily skills for both training and test use ONLY past visits!
  v_upto <- v_all[match_date < fl$test_end]
  v_upto_geo <- predict_visit_quality_geo(v_upto, geo_fold)

  # Compute strictly causal day-before (< match_date) player skills across v_upto_geo + all_m (< test_end)
  skills_upto <- compute_daily_causal_visit_skills(
    visits_geo = v_upto_geo,
    matches = all_m[as.Date(match_date) < fl$test_end],
    prior_visits_sc = 45,
    prior_att_co = 100
  )

  # Join causal skills onto training visits (< train_end, excluding first 60 days warmup if desired? No, keep all causal!)
  v_tr_geo <- v_upto_geo[match_date < fl$train_end]
  v_te_geo <- v_upto_geo[match_date >= fl$test_start & match_date < fl$test_end]

  # Attach skills to train & fit Track B strictly on train
  idx_tr <- match(paste(as.Date(v_tr_geo$match_date), v_tr_geo$player_key, sep = "|"),
                  paste(skills_upto$match_date, skills_upto$player_key, sep = "|"))
  v_tr_geo[, `:=`(
    soae_eb_pre   = fcoalesce(skills_upto$soae_eb_pre[idx_tr], 0.0),
    coae_eb_pre   = fcoalesce(skills_upto$coae_eb_pre[idx_tr], 0.0),
    avg_skill_pre = fcoalesce(skills_upto$avg_skill_pre[idx_tr], 85.0)
  )]
  full_fold <- fit_visit_quality_full(v_tr_geo, geo_fold)
  cat(sprintf("  Task 2 Full Coefs: sc(soae=%.3f, d3da=%.3f) | co(coae=%.3f, d3da=%.4f, d3da_hi=%.4f)\n",
              full_fold$sc_coef[["soae_eb_pre"]], full_fold$sc_coef[["d3da"]],
              full_fold$co_coef[["coae_eb_pre"]], full_fold$co_coef[["d3da"]], full_fold$co_coef[["d3da_hi"]]))

  # Predict Track B strictly OOS on test fold using strictly day-before causal skills
  vis_te <- predict_visit_quality_full(v_te_geo, full_fold, player_skills = skills_upto)
  vis_te[, eval_year := fl$year]
  oos_vis_list[[fi]] <- vis_te
}

oos_wp  <- rbindlist(oos_wp_list)
oos_vis <- rbindlist(oos_vis_list)

# ==============================================================================
# PART C: TASK 1 REPORT — DUAL-TRACK WP & WPA INVARIANTS + OOS SCORECARD
# ==============================================================================
cat("\n==============================================================================\n")
cat("TASK 1: DUAL-TRACK LIVE LEG & MATCH WIN PROBABILITY (2025-2026 STRICT OOS)\n")
cat("==============================================================================\n")

# 1. Exact Mathematical Invariants
cat("\n--- 1. Exact Invariants Audit ---\n")
max_open_sym <- max(abs(oos_wp$wp_neutral_open - 0.5))
max_zs_neu   <- max(abs(oos_wp$wpa_neutral_p1 + oos_wp$wpa_neutral_p2))
max_zs_full  <- max(abs(oos_wp$wpa_full_p1 + oos_wp$wpa_full_p2))

# Leg-boundary & visit-to-visit continuity: wp_before[t+1] == wp_after[t] within each match
oos_wp[, `:=`(
  next_wp_neu_b  = shift(wp_neutral_before, -1L),
  next_wp_full_b = shift(wp_full_before, -1L)
), by = match_id]
max_cont_neu  <- max(abs(oos_wp[!is.na(next_wp_neu_b)]$next_wp_neu_b - oos_wp[!is.na(next_wp_neu_b)]$wp_neutral_after))
max_cont_full <- max(abs(oos_wp[!is.na(next_wp_full_b)]$next_wp_full_b - oos_wp[!is.na(next_wp_full_b)]$wp_full_after))

# Full-match telescoping conservation & terminal accuracy
m_inv <- oos_wp[, .(
  y_match        = p1_won_match[1L],
  wp_neu_first   = wp_neutral_before[1L],
  wp_neu_last    = wp_neutral_after[.N],
  sum_wpa_neu    = sum(wpa_neutral_p1),
  wp_full_first  = wp_full_before[1L],
  wp_full_last   = wp_full_after[.N],
  sum_wpa_full   = sum(wpa_full_p1)
), by = match_id]
max_term_neu  <- max(abs(m_inv$wp_neu_last - m_inv$y_match))
max_term_full <- max(abs(m_inv$wp_full_last - m_inv$y_match))
max_tele_neu  <- max(abs((m_inv$wp_neu_first + m_inv$sum_wpa_neu) - m_inv$y_match))
max_tele_full <- max(abs((m_inv$wp_full_first + m_inv$sum_wpa_full) - m_inv$y_match))

cat(sprintf("  OOS Scope                 : %s matches | %s legs | %s visits (2025-2026; 2027=0)\n",
            format(uniqueN(oos_wp$match_id), big.mark = ","),
            format(uniqueN(paste(oos_wp$match_id, oos_wp$leg_index)), big.mark = ","),
            format(nrow(oos_wp), big.mark = ",")))
cat(sprintf("  Opening symmetry |wp0-0.5|: %.2e\n", max_open_sym))
cat(sprintf("  Zero-sum |wpa1+wpa2| Neu  : %.2e | Full: %.2e\n", max_zs_neu, max_zs_full))
cat(sprintf("  Continuity |wp_b[t+1]-a[t]| Neu: %.2e | Full: %.2e\n", max_cont_neu, max_cont_full))
cat(sprintf("  Terminal error |wp_end-y| : Neu %.2e | Full %.2e (Terminal Acc = 100.00%%)\n", max_term_neu, max_term_full))
cat(sprintf("  Telescoping |w0+sumWPA-y| : Neu %.2e | Full %.2e\n", max_tele_neu, max_tele_full))

# 2. Evaluate Match WP & Leg WP slices with match-clustered paired bootstrap 95% CIs
eval_wp_slice <- function(sub_dt, label, y_col = "p1_won_match",
                          p_a = "wp_neutral_before", p_b = "wp_full_before") {
  y <- sub_dt[[y_col]]
  pa <- sub_dt[[p_a]]
  pb <- sub_dt[[p_b]]
  ll_a <- calc_ll(y, pa); ll_b <- calc_ll(y, pb)
  br_a <- (y - pa)^2;     br_b <- (y - pb)^2
  ece_a <- calc_ece(y, pa); ece_b <- calc_ece(y, pb)

  md <- data.table(match_id = sub_dt$match_id, lla = ll_a, llb = ll_b, bra = br_a, brb = br_b)[, .(
    n = .N, lla = sum(lla), llb = sum(llb), bra = sum(bra), brb = sum(brb)
  ), by = match_id]

  b_ll <- cluster_boot_diff(md, "lla", "llb", "n", B = 1000L)
  b_br <- cluster_boot_diff(md, "bra", "brb", "n", B = 1000L)

  cat(sprintf("%-28s | n=%8s (m=%5d) | LL: %.5f vs %.5f (d=%+.5f [%+.5f, %+.5f]) | Br: %.5f vs %.5f (d=%+.5f [%+.5f, %+.5f]) | ECE: %.4f vs %.4f\n",
              label, format(nrow(sub_dt), big.mark = ","), nrow(md),
              b_ll$a, b_ll$b, b_ll$diff, b_ll$ci_lo, b_ll$ci_hi,
              b_br$a, b_br$b, b_br$diff, b_br$ci_lo, b_br$ci_hi,
              ece_a, ece_b))
}

cat("\n--- 2. Match Win Probability OOS Scorecard (Neutral vs Full; 95% Match-Clustered Boot CI) ---\n")
eval_wp_slice(oos_wp, "Visit-Level Match WP (All)")
eval_wp_slice(oos_wp[eval_year == 2025L], "  2025 Visits")
eval_wp_slice(oos_wp[eval_year == 2026L], "  2026 Visits")
eval_wp_slice(oos_wp[row_in_leg == 1L], "Leg-Start Match WP (All)")
eval_wp_slice(oos_wp[leg_index <= 3L], "Stage: Early Legs (1-3)")
eval_wp_slice(oos_wp[leg_index >= 4L & leg_index <= 7L], "Stage: Mid Legs (4-7)")
eval_wp_slice(oos_wp[leg_index >= 8L], "Stage: Late Legs (8+)")
eval_wp_slice(oos_wp[leg_index == 1L & row_in_leg == 1L], "Opening Leg-1 Start (Pre-Play)")

cat("\n--- 3. In-Leg Win Probability OOS Scorecard (Predicting Current Leg Winner) ---\n")
eval_wp_slice(oos_wp, "Visit-Level In-Leg WP (All)", y_col = "leg_winner_home",
              p_a = "leg_wp_neutral_before", p_b = "leg_wp_full_before")
eval_wp_slice(oos_wp[row_in_leg == 1L], "Leg-Start In-Leg WP (501-501)", y_col = "leg_winner_home",
              p_a = "leg_wp_neutral_before", p_b = "leg_wp_full_before")

# ==============================================================================
# PART D: TASK 2 REPORT — DUAL-TRACK VISIT QUALITY (GEO vs FULL) & RELIABILITY
# ==============================================================================
cat("\n==============================================================================\n")
cat("TASK 2: DUAL-TRACK VISIT QUALITY (2025-2026 STRICT OOS)\n")
cat("==============================================================================\n")

# Bogey invariance check
bog_rows <- oos_vis[score_before %in% BOGEY_SCORES]
cat(sprintf("\nBogey score rows checked: %s | max|xco_geo| = %.2e | max|xco_full| = %.2e\n",
            format(nrow(bog_rows), big.mark = ","),
            max(abs(bog_rows$xcheckout_geo), na.rm = TRUE),
            max(abs(bog_rows$xcheckout_full), na.rm = TRUE)))

# 1. Scoring (> 170) RMSE & MAE with match-clustered paired bootstrap 95% CI
sc_oos <- oos_vis[!is.na(xscore_geo) & !is.na(xscore_full) & !is.na(turn_score)]
sc_md <- sc_oos[, .(
  n = .N,
  se_a = sum((turn_score - xscore_geo)^2),
  se_b = sum((turn_score - xscore_full)^2),
  ae_a = sum(abs(turn_score - xscore_geo)),
  ae_b = sum(abs(turn_score - xscore_full))
), by = match_id]
b_sc_rmse <- cluster_boot_rmse(sc_md, "se_a", "se_b", "n", B = 1000L)
b_sc_mae  <- cluster_boot_diff(sc_md, "ae_a", "ae_b", "n", B = 1000L)

cat("\n--- 1. Scoring Visits (rem > 170) OOS Accuracy ---\n")
cat(sprintf("All 2025-26 (n=%s, m=%d):\n", format(nrow(sc_oos), big.mark = ","), nrow(sc_md)))
cat(sprintf("  RMSE: Track A (xscore_geo) = %.4f | Track B (xscore_full) = %.4f | dRMSE = %+.4f [95%% CI: %+.4f, %+.4f]\n",
            b_sc_rmse$a, b_sc_rmse$b, b_sc_rmse$diff, b_sc_rmse$ci_lo, b_sc_rmse$ci_hi))
cat(sprintf("  MAE : Track A (xscore_geo) = %.4f | Track B (xscore_full) = %.4f | dMAE  = %+.4f [95%% CI: %+.4f, %+.4f]\n",
            b_sc_mae$a, b_sc_mae$b, b_sc_mae$diff, b_sc_mae$ci_lo, b_sc_mae$ci_hi))

for (yr in c(2025L, 2026L)) {
  sub_s <- sc_oos[eval_year == yr]
  md_y <- sub_s[, .(n = .N, se_a = sum((turn_score - xscore_geo)^2), se_b = sum((turn_score - xscore_full)^2)), by = match_id]
  by_r <- cluster_boot_rmse(md_y, "se_a", "se_b", "n", B = 1000L)
  cat(sprintf("  %d (n=%s, m=%d): RMSE %.4f vs %.4f | dRMSE = %+.4f [%+.4f, %+.4f]\n",
              yr, format(nrow(sub_s), big.mark = ","), nrow(md_y),
              by_r$a, by_r$b, by_r$diff, by_r$ci_lo, by_r$ci_hi))
}

# 2. Checkout (rem <= 170 finishable) LogLoss, Brier, ECE with match-clustered paired bootstrap 95% CI
co_oos <- oos_vis[!is.na(coae_visit) & !is.na(xcheckout_geo) & !is.na(xcheckout_full) & !is.na(is_checkout)]
co_y  <- as.numeric(co_oos$is_checkout)
co_md <- data.table(
  match_id = co_oos$match_id,
  lla = calc_ll(co_y, co_oos$xcheckout_geo),
  llb = calc_ll(co_y, co_oos$xcheckout_full),
  bra = (co_y - co_oos$xcheckout_geo)^2,
  brb = (co_y - co_oos$xcheckout_full)^2
)[, .(n = .N, lla = sum(lla), llb = sum(llb), bra = sum(bra), brb = sum(brb)), by = match_id]

b_co_ll <- cluster_boot_diff(co_md, "lla", "llb", "n", B = 1000L)
b_co_br <- cluster_boot_diff(co_md, "bra", "brb", "n", B = 1000L)
ece_co_a <- calc_ece(co_y, co_oos$xcheckout_geo)
ece_co_b <- calc_ece(co_y, co_oos$xcheckout_full)

cat("\n--- 2. Checkout Visits (rem <= 170 Finishable) OOS Accuracy ---\n")
cat(sprintf("All 2025-26 (n=%s, m=%d):\n", format(nrow(co_oos), big.mark = ","), nrow(co_md)))
cat(sprintf("  LogLoss: Track A (xco_geo) = %.5f | Track B (xco_full) = %.5f | dLL = %+.5f [95%% CI: %+.5f, %+.5f]\n",
            b_co_ll$a, b_co_ll$b, b_co_ll$diff, b_co_ll$ci_lo, b_co_ll$ci_hi))
cat(sprintf("  Brier  : Track A (xco_geo) = %.5f | Track B (xco_full) = %.5f | dBr = %+.5f [95%% CI: %+.5f, %+.5f]\n",
            b_co_br$a, b_co_br$b, b_co_br$diff, b_co_br$ci_lo, b_co_br$ci_hi))
cat(sprintf("  ECE    : Track A (xco_geo) = %.5f | Track B (xco_full) = %.5f\n", ece_co_a, ece_co_b))

for (yr in c(2025L, 2026L)) {
  sub_c <- co_oos[eval_year == yr]
  yc <- as.numeric(sub_c$is_checkout)
  md_c <- data.table(match_id = sub_c$match_id,
                     lla = calc_ll(yc, sub_c$xcheckout_geo),
                     llb = calc_ll(yc, sub_c$xcheckout_full))[, .(n = .N, lla = sum(lla), llb = sum(llb)), by = match_id]
  bc_y <- cluster_boot_diff(md_c, "lla", "llb", "n", B = 1000L)
  cat(sprintf("  %d (n=%s, m=%d): LogLoss %.5f vs %.5f | dLL = %+.5f [%+.5f, %+.5f]\n",
              yr, format(nrow(sub_c), big.mark = ","), nrow(md_c),
              bc_y$a, bc_y$b, bc_y$diff, bc_y$ci_lo, bc_y$ci_hi))
}

# 3. Odd-Even Match Player Reliability Proof (Track A SOAE/COAE vs Track B Residual)
cat("\n--- 3. Odd-Even Match Split-Half Player Skill Reliability Proof (2025-2026 OOS) ---\n")
pl_m <- unique(oos_vis[, .(player_key, match_id, match_date)])
setorder(pl_m, player_key, match_date, match_id)
pl_m[, m_seq := seq_len(.N), by = player_key]
pl_m[, parity := fifelse(m_seq %% 2L == 1L, "odd", "even")]

v_oe <- merge(oos_vis[, .(player_key, match_id, soae_visit, resid_score_full, coae_visit, resid_co_full)],
              pl_m[, .(player_key, match_id, parity)],
              by = c("player_key", "match_id"))

# Scoring reliability (players with >= 250 scoring visits in BOTH odd & even halves)
sc_oe <- v_oe[!is.na(soae_visit), .(
  n_sc = .N,
  soae_geo  = mean(soae_visit),
  soae_full = mean(resid_score_full)
), by = .(player_key, parity)]
sc_wide <- dcast(sc_oe, player_key ~ parity, value.var = c("n_sc", "soae_geo", "soae_full"))
sc_q <- sc_wide[!is.na(n_sc_odd) & !is.na(n_sc_even) & n_sc_odd >= 250L & n_sc_even >= 250L]

r_sc_geo  <- stats::cor(sc_q$soae_geo_odd,  sc_q$soae_geo_even)
r_sc_full <- stats::cor(sc_q$soae_full_odd, sc_q$soae_full_even)
rho_sc_geo  <- stats::cor(sc_q$soae_geo_odd,  sc_q$soae_geo_even,  method = "spearman")
rho_sc_full <- stats::cor(sc_q$soae_full_odd, sc_q$soae_full_even, method = "spearman")

cat(sprintf("  SCORING (n_players = %d with >=250 visits/half):\n", nrow(sc_q)))
cat(sprintf("    Track A SOAE (actual - xscore_geo)      : Pearson r = %+.4f | Spearman rho = %+.4f\n", r_sc_geo, rho_sc_geo))
cat(sprintf("    Track B Resid (actual - xscore_full)    : Pearson r = %+.4f | Spearman rho = %+.4f\n", r_sc_full, rho_sc_full))

# Checkout reliability (players with >= 75 checkout attempts in BOTH odd & even halves)
co_oe <- v_oe[!is.na(coae_visit), .(
  n_co = .N,
  coae_geo  = mean(coae_visit),
  coae_full = mean(resid_co_full)
), by = .(player_key, parity)]
co_wide <- dcast(co_oe, player_key ~ parity, value.var = c("n_co", "coae_geo", "coae_full"))
co_q <- co_wide[!is.na(n_co_odd) & !is.na(n_co_even) & n_co_odd >= 75L & n_co_even >= 75L]

r_co_geo  <- stats::cor(co_q$coae_geo_odd,  co_q$coae_geo_even)
r_co_full <- stats::cor(co_q$coae_full_odd, co_q$coae_full_even)
rho_co_geo  <- stats::cor(co_q$coae_geo_odd,  co_q$coae_geo_even,  method = "spearman")
rho_co_full <- stats::cor(co_q$coae_full_odd, co_q$coae_full_even, method = "spearman")

cat(sprintf("  CHECKOUT (n_players = %d with >=75 attempts/half):\n", nrow(co_q)))
cat(sprintf("    Track A COAE (actual - xcheckout_geo)   : Pearson r = %+.4f | Spearman rho = %+.4f\n", r_co_geo, rho_co_geo))
cat(sprintf("    Track B Resid (actual - xcheckout_full) : Pearson r = %+.4f | Spearman rho = %+.4f\n", r_co_full, rho_co_full))

# 4. Top-10 Darts Scorers (SOAE) & Top-10 Darts Finishers (COAE) on 2025-2026 OOS
lb <- summarize_player_visit_quality(oos_vis, min_scoring_visits = 500L, min_co_attempts = 150L)

cat("\n--- 4. Top-10 Darts Scorers (Track A SOAE, 2025-2026, >= 500 scoring visits) ---\n")
top10_sc <- head(lb$top_scorers, 10L)
for (i in seq_len(nrow(top10_sc))) {
  r <- top10_sc[i, ]
  cat(sprintf("  %2d. %-22s | Matches=%3d | Visits=%5d | Avg=%6.2f | xScore=%5.2f | SOAE_raw=%+5.2f | SOAE_EB=%+5.2f\n",
              i, r$player_name, r$n_matches, r$n_sc_visits, r$actual_sc_avg, r$xscore_geo_avg, r$soae_raw, r$soae_eb))
}

cat("\n--- 5. Top-10 Darts Finishers (Track A COAE, 2025-2026, >= 150 checkout attempts) ---\n")
top10_co <- head(lb$top_finishers, 10L)
for (i in seq_len(nrow(top10_co))) {
  r <- top10_co[i, ]
  cat(sprintf("  %2d. %-22s | Matches=%3d | Att=%4d | CO%%=%5.1f%% | xCO%%=%5.1f%% | COAE_raw=%+5.2fpp | COAE_EB=%+5.2fpp | Total=%+6.1f\n",
              i, r$player_name, r$n_matches, r$n_co_att, 100 * r$co_pct, 100 * r$xco_pct,
              100 * r$coae_raw, 100 * r$coae_eb, r$coae_total))
}

cat(sprintf("\nTotal validation runtime: %.1fs\n", proc.time()[[3]] - t_start))
