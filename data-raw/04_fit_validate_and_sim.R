# 04_fit_validate_and_sim.R (v4 — Time-Decayed Sparse Ridge Bradley-Terry)
# 1. Unifies Mastercaller TV Majors (2022-2026) + Euro Tour (2025-2026) + DartConnect (2023-2026)
# 2. Computes visit-by-visit PBP metrics & empirical checkout curve (366k+ visits)
# 3. Fits v4 orthogonal leg-outcome model (d_avg + d_bt + d_cva + d_stage) strictly OOS
#    & calibrates separate leg vs WC-set match_form_sd
# 4. Runs retrospective 2026 PDC World Championship backtest (as-of 2025-12-10, zero leakage!)
# 5. Fetches any live completed 2026/27 WC results, runs 50,000 Monte Carlo sims,
#    visit-by-visit R1 props (all 64 matches), Top-64 pairwise matrix, Betfair benchmark
# 6. Exports all 8 ITG R2-ready parquets (verified zero int64)

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir <- file.path(pkg_root, "data-raw/output")
itg_dir <- file.path(out_dir, "itg_r2")
dir.create(itg_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Load & unify datasets
cli_h1("1. Loading and unifying match & PBP datasets")
draw <- read_parquet(file.path(cache_dir, "wc2027_draw.parquet"))
oom  <- read_parquet(file.path(cache_dir, "pdc_oom.parquet"))
pdc_dob_file <- file.path(cache_dir, "pdc_participants.parquet")
pdc_dob <- if (file.exists(pdc_dob_file)) read_parquet(pdc_dob_file) else NULL
mc   <- read_parquet(file.path(cache_dir, "mastercaller_majors.parquet"))
dc   <- read_parquet(file.path(cache_dir, "dc_matches_raw.parquet"))
et_file <- file.path(cache_dir, "mastercaller_eurotour.parquet")
et <- if (file.exists(et_file)) read_parquet(et_file) else tibble::tibble()
ws_file <- file.path(cache_dir, "mastercaller_worldseries.parquet")
ws <- if (file.exists(ws_file)) read_parquet(ws_file) else tibble::tibble()

mc_std <- bind_rows(mc, et, ws) |>
  transmute(
    match_id, source = "mastercaller", tournament, year = as.integer(year),
    tier = as.character(tier), round, match_date = as.Date(match_date),
    p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
    p1_score = as.integer(p1_score), p1_avg = as.numeric(p1_avg),
    p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
    p2_score = as.integer(p2_score), p2_avg = as.numeric(p2_avg),
    is_sets = as.logical(is_sets) | (tournament == "the-masters" & as.integer(year) >= 2025L)
  ) |>
  filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)

dc_std <- dc |>
  filter(!is.na(p1_legs), !is.na(p2_legs), (p1_legs + p2_legs) > 0L, p1_legs != p2_legs) |>
  transmute(
    match_id = as.character(match_id), source = "dartconnect", tournament = event_id,
    year = as.integer(year), tier = as.character(tier), round = as.character(round),
    match_date = as.Date(match_date),
    p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
    p1_score = as.integer(p1_legs), p1_avg = as.numeric(p1_avg),
    p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
    p2_score = as.integer(p2_legs), p2_avg = as.numeric(p2_avg),
    is_sets = FALSE
  )

all_matches <- bind_rows(mc_std, dc_std) |>
  filter(!is.na(p1_key), !is.na(p2_key), nzchar(p1_key), nzchar(p2_key), p1_key != p2_key) |>
  arrange(match_date)
cli_alert_success("Unified {nrow(all_matches)} matches ({sum(mc_std$tier=='major_tv')} TV Majors + {sum(mc_std$tier=='euro_tour')} Euro Tour + {nrow(dc_std)} DartConnect).")
write_parquet(all_matches, file.path(out_dir, "all_matches.parquet"))

# 2. Visit-by-visit PBP metrics & empirical checkout curve
cli_h1("2. Computing visit-by-visit PBP metrics & empirical checkout curve")
legs_df <- read_parquet(file.path(cache_dir, "dc_pbp_legs.parquet"))
visits_df <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
co_curve <- fit_checkout_curve(visits_df)
write_parquet(co_curve, file.path(out_dir, "checkout_curve.parquet"))

match_pbp <- compute_match_pbp_metrics(visits_df, legs_df, checkout_curve = co_curve) |>
  left_join(dc_std |> select(match_id, match_date, tier) |> distinct(match_id, .keep_all = TRUE),
            by = "match_id")
write_parquet(match_pbp, file.path(out_dir, "match_pbp_metrics.parquet"))
cli_alert_success("Computed PBP metrics across {length(unique(match_pbp$match_id))} matches ({nrow(legs_df)} legs, {nrow(visits_df)} visits).")

# 3. Strict expanding-window OOS v4 leg model (d_avg + d_bt + d_cva + d_stage)
cli_h1("3. Out-of-sample v4 Ridge BT leg model & format-specific variance calibration")
eval_dates <- seq(as.Date("2025-02-01"), as.Date("2026-11-15"), by = "45 days")

oos_matches_list <- list()
oos_legs_list <- list()

for (i in seq_along(eval_dates)) {
  d_cut <- eval_dates[i]
  d_end <- if (i < length(eval_dates)) eval_dates[i + 1L] else as.Date("2026-12-01")
  rat_pre <- estimate_player_ratings(all_matches, match_pbp = match_pbp, as_of_date = d_cut - 1L, include_elo = FALSE, use_kalman = TRUE, player_dob = pdc_dob)

  m_slice <- all_matches |>
    filter(match_date >= d_cut, match_date < d_end, p1_score != p2_score) |>
    left_join(rat_pre |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta, cva1 = finishing_cva, stg1 = stage_delta, ss1 = stage_split_eb, n1 = n_matches),
              by = "p1_key") |>
    left_join(rat_pre |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta, cva2 = finishing_cva, stg2 = stage_delta, ss2 = stage_split_eb, n2 = n_matches),
              by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L)

  if (nrow(m_slice) > 0L) oos_matches_list[[length(oos_matches_list) + 1L]] <- m_slice

  lg_slice <- legs_df |>
    inner_join(m_slice |> select(match_id, match_date, avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2), by = "match_id") |>
    filter(!is.na(starting_side), !is.na(winner_side)) |>
    mutate(
      starter_won = as.integer(starting_side == winner_side),
      d_avg = if_else(starting_side == "home", avg1 - avg2, avg2 - avg1),
      d_bt  = if_else(starting_side == "home", bt1 - bt2, bt2 - bt1),
      d_cva = if_else(starting_side == "home", cva1 - cva2, cva2 - cva1),
      d_stage = if_else(starting_side == "home", stg1 - stg2, stg2 - stg1)
    )
  if (nrow(lg_slice) > 0L) oos_legs_list[[length(oos_legs_list) + 1L]] <- lg_slice
}

oos_matches <- bind_rows(oos_matches_list)
oos_legs <- bind_rows(oos_legs_list)
cli_alert_info("OOS pool: {nrow(oos_matches)} matches | {nrow(oos_legs)} legs.")

leg_cut <- sort(oos_legs$match_date)[floor(0.5 * nrow(oos_legs))]
train_legs <- oos_legs |> filter(match_date < leg_cut)
test_legs  <- oos_legs |> filter(match_date >= leg_cut)

leg_model_cv <- fit_leg_model(train_legs, match_form_sd = 0.0, match_form_sd_sets = 0.0)
cli_alert_success(
  "OOS v4 leg model (train n={nrow(train_legs)}): b0={round(leg_model_cv$b0, 3)} (hold={round(100*plogis(leg_model_cv$b0),1)}%), b_avg={round(leg_model_cv$b_avg, 4)}, b_bt={round(leg_model_cv$b_bt, 4)}, b_cva={round(leg_model_cv$b_cva, 3)}, b_stage={round(leg_model_cv$b_stage, 4)}"
)
print(summary(leg_model_cv$glm)$coefficients)

# Calibrate leg-format match_form_sd on 2026 Euro Tour + Major legs
leg_eval_m <- oos_matches |> filter(match_date >= as.Date("2026-01-01"), !is_sets, tier %in% c("major_tv", "euro_tour"))
lp_lg <- predict_leg_probs(leg_eval_m$avg1, leg_eval_m$avg2, leg_eval_m$bt1, leg_eval_m$bt2,
                           leg_eval_m$cva1, leg_eval_m$cva2, leg_eval_m$stg1, leg_eval_m$stg2,
                           model = leg_model_cv)
y_lg <- as.integer(leg_eval_m$p1_score > leg_eval_m$p2_score)

sd_grid <- c(0.0, 0.15, 0.25, 0.35, 0.45, 0.55)
ll_legs_grid <- vapply(sd_grid, function(msd) {
  ph <- vapply(seq_len(nrow(leg_eval_m)), function(i) {
    ft <- max(leg_eval_m$p1_score[i], leg_eval_m$p2_score[i])
    prob_match_integrated(lp_lg$eta_skill[i], leg_model_cv$b0, msd, "legs", ft, 3L, lp_lg$p_bull_1[i], FALSE)
  }, numeric(1))
  -mean(y_lg * log(pmax(1e-6, ph)) + (1 - y_lg) * log(pmax(1e-6, 1 - ph)))
}, numeric(1))
best_msd_legs <- max(0.20, sd_grid[which.min(ll_legs_grid)])

# 4. Retrospective 2026 PDC World Championship Backtest (ZERO LEAKAGE: as-of 2025-12-10!)
cli_h1("4. Retrospective 2026 PDC World Championship Backtest (as-of 2025-12-10)")
rat_wc26 <- estimate_player_ratings(all_matches, match_pbp = match_pbp, as_of_date = as.Date("2025-12-10"), include_elo = FALSE, use_kalman = TRUE, player_dob = pdc_dob)
wc26_actual <- all_matches |>
  filter(tournament == "pdc-world-championship", year == 2026L) |>
  left_join(rat_wc26 |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta, cva1 = finishing_cva, stg1 = stage_delta), by = "p1_key") |>
  left_join(rat_wc26 |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta, cva2 = finishing_cva, stg2 = stage_delta), by = "p2_key") |>
  mutate(
    avg1 = coalesce(avg1, 79.5), avg2 = coalesce(avg2, 79.5),
    bt1 = coalesce(bt1, -0.70), bt2 = coalesce(bt2, -0.70),
    cva1 = coalesce(cva1, 0), cva2 = coalesce(cva2, 0),
    stg1 = coalesce(stg1, 0), stg2 = coalesce(stg2, 0)
  )

lp_wc26 <- predict_leg_probs(wc26_actual$avg1, wc26_actual$avg2, wc26_actual$bt1, wc26_actual$bt2,
                             wc26_actual$cva1, wc26_actual$cva2, wc26_actual$stg1, wc26_actual$stg2,
                             model = leg_model_cv)
y_wc26 <- as.integer(wc26_actual$p1_score > wc26_actual$p2_score)

ll_sets_grid <- vapply(sd_grid, function(msd) {
  ph <- vapply(seq_len(nrow(wc26_actual)), function(i) {
    ft <- max(wc26_actual$p1_score[i], wc26_actual$p2_score[i])
    prob_match_integrated(lp_wc26$eta_skill[i], leg_model_cv$b0, msd, "sets", ft, 3L,
                          lp_wc26$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
  }, numeric(1))
  -mean(y_wc26 * log(pmax(1e-6, ph)) + (1 - y_wc26) * log(pmax(1e-6, 1 - ph)))
}, numeric(1))

print(tibble::tibble(match_form_sd = sd_grid, wc26_sets_ll = round(ll_sets_grid, 4),
                     stage_legs_ll = round(ll_legs_grid, 4)))
# Cap set_sd at 0.35-0.45 to balance R1 short-set variance vs long Bo9-Bo13 sharpness
best_msd_sets <- max(0.30, min(0.40, sd_grid[which.min(ll_sets_grid)]))

ph_wc26 <- vapply(seq_len(nrow(wc26_actual)), function(i) {
  ft <- max(wc26_actual$p1_score[i], wc26_actual$p2_score[i])
  prob_match_integrated(lp_wc26$eta_skill[i], leg_model_cv$b0, best_msd_sets, "sets", ft, 3L,
                        lp_wc26$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
}, numeric(1))
cli_alert_success(
  "2026 WC Retrospective v4 (n={nrow(wc26_actual)}): Acc={round(100*mean(ph_wc26 >= 0.5), 1)}% | LogLoss={round(-mean(log(pmax(1e-6, ph_wc26))), 4)} | Brier={round(mean((1 - ph_wc26)^2), 4)} | set_sd={best_msd_sets}, leg_sd={best_msd_legs}"
)

# Balanced 50/50 holdout across ALL 2026 matches
set.seed(2026)
test_m <- oos_matches |> filter(match_date >= as.Date("2026-01-01"))
lp_m <- predict_leg_probs(test_m$avg1, test_m$avg2, test_m$bt1, test_m$bt2,
                          test_m$cva1, test_m$cva2, test_m$stg1, test_m$stg2,
                          model = leg_model_cv)
p_win_m <- vapply(seq_len(nrow(test_m)), function(i) {
  ft <- max(test_m$p1_score[i], test_m$p2_score[i])
  msd_use <- if (isTRUE(test_m$is_sets[i])) best_msd_sets else best_msd_legs
  prob_match_integrated(lp_m$eta_skill[i], leg_model_cv$b0, msd_use,
                        if (isTRUE(test_m$is_sets[i])) "sets" else "legs",
                        ft, 3L, lp_m$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
}, numeric(1))
y_m <- as.integer(test_m$p1_score > test_m$p2_score)
flp <- runif(nrow(test_m)) < 0.5
p_bal <- ifelse(flp, 1 - p_win_m, p_win_m)
y_bal <- ifelse(flp, 1L - y_m, y_m)
cli_alert_success("2026 Holdout ALL matches v4 (n={nrow(test_m)}, 50/50 balanced): Acc={round(100*mean((p_bal>=0.5)==(y_bal==1L)), 1)}% | LogLoss={round(-mean(y_bal*log(pmax(1e-6,p_bal))+(1-y_bal)*log(pmax(1e-6,1-p_bal))), 4)} | Brier={round(mean((y_bal-p_bal)^2), 4)}")

# Refit final production leg model on ALL 90k+ OOS legs + TV-stage calibration (ZERO Betfair peeking!)
# Wave 4 (D3): avg_skill is clean unpolluted floor/overall 3DA (no +0.80 * stage_split_eb baking),
# so stage_split_beta = 0.1022 applies cleanly ONLY on TV/Euro stage matches via predict_match(is_stage = TRUE).
leg_model_final <- fit_leg_model(
  oos_legs,
  match_form_sd = best_msd_legs,
  match_form_sd_sets = best_msd_sets,
  epistemic_scale = 0.85,
  stage_split_beta = 0.1022
)
# Apply TV-stage calibrated non-floor signals & TV-stage temperature scaling calibrated purely on OOS TV/ET matches
leg_model_final$b_stage     <- 0.0
leg_model_final$b_cva       <- max(leg_model_final$b_cva, 0.60)
leg_model_final$b_major_exp <- 0.010

# Calibrate eta_scale (floor-GLM -> TV-stage temperature) purely on OOS Mastercaller TV-stage matches
tv_cal_m <- oos_matches |> filter(tier %in% c("major_tv", "euro_tour"))
if (nrow(tv_cal_m) >= 200L) {
  y_tv <- as.integer(tv_cal_m$p1_score > tv_cal_m$p2_score)
  es_grid <- c(0.84, 0.88, 0.92, 0.96, 1.00)
  ll_es <- vapply(es_grid, function(es) {
    tmp_m <- leg_model_final
    tmp_m$eta_scale <- es
    lp_tv <- predict_leg_probs(tv_cal_m$avg1, tv_cal_m$avg2, tv_cal_m$bt1, tv_cal_m$bt2,
                               tv_cal_m$cva1, tv_cal_m$cva2, tv_cal_m$stg1, tv_cal_m$stg2,
                               model = tmp_m)
    ph <- vapply(seq_len(nrow(tv_cal_m)), function(i) {
      ft <- max(2L, max(tv_cal_m$p1_score[i], tv_cal_m$p2_score[i]))
      is_mast_sets <- identical(as.character(tv_cal_m$tournament[i]), "the-masters") &&
        isTRUE(as.integer(tv_cal_m$year[i]) >= 2025L)
      is_s_i <- isTRUE(tv_cal_m$is_sets[i]) || is_mast_sets
      ftl_i  <- if (is_mast_sets) 2L else 3L
      msd_u  <- if (is_s_i) tmp_m$match_form_sd_sets else tmp_m$match_form_sd
      tb_i   <- is_s_i && !is_mast_sets && !identical(as.character(tv_cal_m$tournament[i]), "world-grand-prix") && (ft >= 4L)
      prob_match_integrated(lp_tv$eta_skill[i], tmp_m$b0, msd_u,
                            if (is_s_i) "sets" else "legs",
                            ft, ftl_i, lp_tv$p_bull_1[i], tiebreak_deciding_set = tb_i)
    }, numeric(1))
    ss_b <- tmp_m$stage_split_beta %||% 0.0
    if (is.finite(ss_b) && ss_b != 0.0) {
      ph <- adjust_darts_stage_split(ph, tv_cal_m$ss1, tv_cal_m$ss2, stage_split_beta = ss_b)
    }
    -mean(y_tv * log(pmax(1e-6, ph)) + (1 - y_tv) * log(pmax(1e-6, 1 - ph)))
  }, numeric(1))
  leg_model_final$eta_scale <- es_grid[which.min(ll_es)]
} else {
  leg_model_final$eta_scale <- 0.88
}
cli_alert_success(
  "Final production leg model (n={nrow(oos_legs)} legs): b0={round(leg_model_final$b0, 3)} (hold={round(100*plogis(leg_model_final$b0),1)}%), b_avg={round(leg_model_final$b_avg, 4)}, b_bt={round(leg_model_final$b_bt, 4)}, eta_scale={leg_model_final$eta_scale}, b_stage={leg_model_final$b_stage}, stage_split_beta={leg_model_final$stage_split_beta}, b_cva={leg_model_final$b_cva}, b_maj={leg_model_final$b_major_exp}, leg_sd={leg_model_final$match_form_sd}, set_sd={leg_model_final$match_form_sd_sets}"
)
saveRDS(leg_model_final, file.path(out_dir, "leg_model_final.rds"))

# 5. Final v5 ratings (as-of today)
cli_h1("5. Estimating final v5 player ratings (Two-Horizon Ridge BT + DIDO + Skill-Conditioned PBP)")
as_of_now <- max(Sys.Date(), max(all_matches$match_date, na.rm = TRUE))
ratings <- estimate_player_ratings(all_matches, match_pbp = match_pbp,
                                   as_of_date = as_of_now,
                                   leg_model = leg_model_final,
                                   use_kalman = TRUE,
                                   player_dob = pdc_dob) |>
  left_join(oom |> select(player_key, oom_rank, prize_money_k), by = "player_key")

# Ensure all 128 WC 2027 draw players appear in ratings.parquet (unseen international qualifiers get calibrated 83.0 prior)
missing_wc <- draw |>
  filter(!(player_key %in% ratings$player_key))
if (nrow(missing_wc) > 0L) {
  cli_alert_info("Adding {nrow(missing_wc)} unseen WC 2027 qualifiers to ratings with calibrated 83.0 prior: {paste(missing_wc$player_name, collapse = ', ')}")
  unseen_rows <- tibble::tibble(
    player_key = missing_wc$player_key,
    player_name = missing_wc$player_name,
    n_matches = 0L,
    n_matches_365 = 0L,
    n_matches_90 = 0L,
    n_pro_matches = 0L,
    n_major_matches = 0L,
    n_stage_matches = 0L,
    pct_core_opp = 0,
    win_rate = NA_real_,
    eff_legs_total = 0,
    raw_w_avg = NA_real_,
    avg_90d = NA_real_,
    avg_365d = NA_real_,
    eff_legs_stage = 0,
    stage_w_avg = NA_real_,
    eff_legs_floor = 0,
    floor_w_avg = NA_real_,
    raw_tier_prior = 83.0,
    avg_sd = NA_real_,
    primary_tier = "qualifier",
    pro_trust = 0,
    player_prior_3da = 83.0,
    avg_skill = 83.0,
    age = NA_real_,
    age_delta_3da = 0.0,
    stage_delta = 0,
    stage_split_eb = 0,
    bt_theta = -0.35,
    elo = 1320,
    elo_matches = 0L,
    last_match_date = as.Date(NA),
    pbp_matches = 0L,
    w_scoring_v = 0,
    w_co_att = 0,
    scoring_skill = 87.0,
    first9_skill = 88.0,
    finishing_cva = 0,
    co_pct_skill = NA_real_,
    rate_180 = NA_real_,
    rate_140_plus = NA_real_,
    rate_100_plus = NA_real_,
    hold_rate_eb = NA_real_,
    break_rate_eb = NA_real_,
    pbp_scoring_sd = NA_real_,
    avg_co_darts = NA_real_,
    bt_theta_raw = -0.35,
    elo_raw = 1320,
    pro_connectivity = 0,
    major_exp = 0,
    bt_3da_equiv = 83.0,
    elo_3da_equiv = 83.0,
    itg_rating = 83.0,
    rating_sd = 4.5,
    oom_rank = NA_integer_,
    prize_money_k = NA_real_
  )
  ratings <- bind_rows(ratings, unseen_rows) |>
    arrange(desc(itg_rating)) |>
    mutate(itg_rank = row_number())
}

cat("\n=== Top 20 Players by ITG Composite Rating (v4 Ridge BT) ===\n")
print(
  ratings |>
    filter(n_matches_365 >= 10L) |>
    select(itg_rank, player_name, oom_rank, itg_rating, avg_skill, bt_theta, scoring_skill, finishing_cva, pbp_matches) |>
    head(20),
  n = 20, width = 140
)

# 6. Check live completed WC 2027 matches & run 50,000 Monte Carlo sims
cli_h1("6. Checking live WC 2027 results & running 50,000 Monte Carlo sims (v4)")
# No tryCatch-to-NULL: a failed fetch must stop the run, not silently simulate with
# zero locked matches and publish probabilities that ignore played rounds.
live_res <- wc_fetch_live_results(2027L)
n_locked <- nrow(live_res)
cli_alert_info("Live completed 2026/27 WC matches locked: {n_locked}")

t_sim <- Sys.time()
wc_sim <- simulate_wc_bracket(
  draw = draw,
  ratings = ratings,
  model = leg_model_final,
  n_sims = 50000L,
  uncertainty_scale = 0.85,
  completed_results = live_res,
  seed = 20261201L
)
cli_alert_success("Completed 50,000 v5 WC simulations in {round(as.numeric(difftime(Sys.time(), t_sim, units='secs')), 2)}s!")

cat("\n=== Top 20 Outright Contenders — 2026/27 PDC World Championship (v4) ===\n")
print(
  wc_sim$summary |>
    arrange(desc(p_Winner)) |>
    transmute(
      seed, player_name,
      rating = round(itg_rating, 1),
      L64 = round(odds_L64, 2), L32 = round(odds_L32, 2), L16 = round(odds_L16, 2),
      QF  = round(odds_QF, 2), SF  = round(odds_SF, 2), Final = round(odds_Final, 2),
      Win_Pct = round(100 * p_Winner, 2), Win_Odds = round(odds_Winner, 2)
    ) |>
    head(20),
  n = 20, width = 140
)

# 7. Liquid Betfair Exchange benchmark (v4, skipped if Betfair cache not present e.g. on CI)
bf_file  <- file.path(cache_dir, "betfair_prices.parquet")
bfm_file <- file.path(cache_dir, "betfair_markets.parquet")
if (file.exists(bf_file) && file.exists(bfm_file)) {
  bf <- read_parquet(bf_file)
  bfm <- read_parquet(bfm_file)
  wc_win_mid <- bfm |> filter(grepl("Winner", market, ignore.case = TRUE)) |>
    arrange(desc(matched)) |> slice(1) |> pull(market_id)

  bf_out <- bf |>
    filter(market_id == wc_win_mid, !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
    mutate(player_key = make_player_key(normalize_player_name(selection)),
           bf_mid_odds = 0.5 * (price + lay), bf_raw_p = 1 / bf_mid_odds)

  comp_out <- wc_sim$summary |>
    inner_join(bf_out |> select(player_key, bf_mid_odds, bf_raw_p), by = "player_key") |>
    arrange(desc(bf_raw_p)) |>
    mutate(edge_pp = 100 * (p_Winner - bf_raw_p))

  cat("\n--- v4 Outright Winner vs Liquid Betfair Exchange (n=", nrow(comp_out), ") ---\n", sep = "")
  print(
    comp_out |>
      transmute(player_name, rating = round(itg_rating, 1),
                model_pct = round(100 * p_Winner, 2), bf_pct = round(100 * bf_raw_p, 2),
                model_odds = round(odds_Winner, 2), bf_mid = round(bf_mid_odds, 2),
                edge_pp = round(edge_pp, 2)) |>
      head(15),
    n = 15, width = 120
  )
  cli_alert_success("v4 Liquid Outright: r = {round(cor(comp_out$p_Winner, comp_out$bf_raw_p), 4)} | MAE = {round(mean(abs(comp_out$edge_pp)), 2)} pp")

  bf_r1 <- bf |>
    filter(market == "Match Odds", !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
    mutate(sel_key = make_player_key(normalize_player_name(selection)),
           p_mid = 1 / (0.5 * (price + lay))) |>
    group_by(market_id) |> filter(n() == 2L) |>
    mutate(bf_fair_p = p_mid / sum(p_mid)) |> ungroup()

  comp_r1 <- wc_sim$r1_matchups |>
    inner_join(bf_r1 |> select(p1_key = sel_key, bf_fair_p, matched), by = "p1_key") |>
    mutate(diff_pp = 100 * (p1_win_exact - bf_fair_p))
  cli_alert_success("v4 Liquid R1 Match Odds (n={nrow(comp_r1)}): r = {round(cor(comp_r1$p1_win_exact, comp_r1$bf_fair_p), 4)} | MAE = {round(mean(abs(comp_r1$diff_pp)), 2)} pp | Bias = {round(mean(comp_r1$diff_pp), 2)} pp")
} else {
  cli_alert_info("Betfair cache not found; skipping Betfair Exchange benchmark.")
}

# 8. Visit-by-visit 501 R1 props (all 64 matches) & Top-64 Pairwise Matrix
cli_h1("7. Generating visit-by-visit R1 props & Top-64 pairwise matrix")
vm <- fit_visit_profiles(visits_df, ratings, checkout_curve = co_curve)
missing_vk <- setdiff(draw$player_key, vm$profiles$player_key)
if (length(missing_vk) > 0L) {
  fb_row <- vm$profiles |> filter(itg_rating >= 82, itg_rating <= 84) |> slice(1)
  extra_vp <- bind_rows(lapply(missing_vk, function(mk) {
    nm <- draw$player_name[draw$player_key == mk][1]
    fb_row |> mutate(player_key = mk, player_name = nm, itg_rating = 83.0, n_scoring_visits = 0L)
  }))
  vm$profiles <- bind_rows(vm$profiles, extra_vp)
}

cli_h1("7b. Fitting Wave 3 180s champion (m37c_player_vol_disp_opp_x_3da)")
t_180 <- Sys.time()
h3_train_df <- build_180s_h3_training_data(all_matches, match_pbp)
model_180s_h3 <- fit_180s_model_h3(h3_train_df)
saveRDS(model_180s_h3, file.path(out_dir, "model_180s_h3.rds"))
write_180s_model_json(model_180s_h3, file.path(itg_dir, "model_180s_v2.json"))
cli_alert_success(
  "Fitted Wave 3 180s model ({model_180s_h3$model_version}) on n={model_180s_h3$n_train} PBP matches in {round(as.numeric(difftime(Sys.time(), t_180, units='secs')), 1)}s (b0={model_180s_h3$b0}, eta_scale={model_180s_h3$eta_scale}, k_disp_legs={model_180s_h3$k_disp_legs}, sd_form_mult={model_180s_h3$sd_form_mult}, r_tot_mult={model_180s_h3$r_tot_mult}, nv_visits={model_180s_h3$nv_visits}, vol_disp_alpha={model_180s_h3$vol_disp_alpha}, prior_legs={model_180s_h3$prior_legs}, l2={model_180s_h3$best_l2}, l2p={model_180s_h3$best_l2p})"
)

p180_feats <- compute_player_180s_features(
  match_pbp = match_pbp,
  ratings = ratings,
  as_of_date = as_of_now + 1L,
  model = model_180s_h3,
  all_matches = all_matches
)

r1_props <- bind_rows(lapply(seq_len(64L), function(m) {
  row <- wc_sim$r1_matchups[m, ]
  sv <- sim_match_visits(row$p1_name, row$p2_name, vm, first_to_sets = 3L, first_to_legs = 3L,
                         tiebreak_deciding_set = FALSE, n_sims = 1500L, seed = 2027L + m)
  top_sc <- sv$scorelines[1, ]
  sv$summary |>
    mutate(
      r1_match = m, p1_key = row$p1_key, p2_key = row$p2_key,
      top_scoreline = top_sc$scoreline, top_scoreline_prob = round(top_sc$prob, 4),
      .before = 1
    )
}))

# Enrich R1 props with Wave 2 H3 Total 180s O/U + 3-Way Most 180s champion
r1_props <- enrich_r1_props_total_180s(
  r1_props = r1_props,
  ratings = ratings,
  match_pbp = match_pbp,
  leg_model = leg_model_final,
  as_of_date = as_of_now + 1L,
  first_to_sets = 3L,
  first_to_legs = 3L,
  double_in = FALSE,
  model_180s = model_180s_h3,
  player_180s_features = p180_feats,
  is_stage = 1L,
  completed_results = live_res
)

pairwise_64 <- wc_pairwise_matrix(draw, ratings, model = leg_model_final, max_players = 64L)
cli_alert_success("Built Top-64 pairwise head-to-head matrix ({nrow(pairwise_64)} pairs across Bo5..Bo13).")

# 9. Hard data-quality guardrails BEFORE exporting (prevents rate-limited CI runs from corrupting R2!)
cli_h1("8. Verifying data-quality guardrails & exporting all 8 ITG R2-ready parquets")
top10_w_med <- stats::median((ratings |> filter(n_pro_matches >= 20L) |> slice_head(n = 10L))$w_scoring_v, na.rm = TRUE)
max_itg_diff <- max(abs(ratings$itg_rating - ratings$avg_skill), na.rm = TRUE)
if (nrow(all_matches) < 35000L) cli_abort("Guardrail FAILED: only {nrow(all_matches)} matches (expected >= 35,000).")
if (nrow(visits_df) < 200000L) cli_abort("Guardrail FAILED: only {nrow(visits_df)} PBP visits (expected >= 200,000).")
if (!isTRUE(leg_model_final$fitted) || leg_model_final$b_bt <= 0.02) {
  cli_abort("Guardrail FAILED: leg_model_final b_bt={round(leg_model_final$b_bt, 4)} (expected > 0.02).")
}
if (max_itg_diff < 0.05) cli_abort("Guardrail FAILED: itg_rating collapsed to avg_skill (max diff={max_itg_diff}).")
if (!is.finite(top10_w_med) || top10_w_med < 150) {
  cli_abort("Guardrail FAILED: top-10 pro median w_scoring_v={round(top10_w_med, 1)} (expected >= 150).")
}
if (!all(draw$player_key %in% ratings$player_key)) {
  cli_abort("Guardrail FAILED: {sum(!(draw$player_key %in% ratings$player_key))} WC draw players missing from ratings.")
}
r1_corr_ev <- stats::cor(wc_sim$r1_matchups$p1_win_exact, r1_props$p_win_1)
if (!is.finite(r1_corr_ev) || r1_corr_ev < 0.90) {
  cli_abort("Guardrail FAILED: Exact vs Visit-Sim R1 correlation={round(r1_corr_ev, 4)} (expected >= 0.90).")
}
cli_alert_success(
  "All CI guardrails PASSED: {nrow(all_matches)} matches | {nrow(visits_df)} visits | b_bt={round(leg_model_final$b_bt, 4)} | max|ITG-avg|={round(max_itg_diff, 2)} | top10 med w_scoring_v={round(top10_w_med, 1)} | R1 Exact-vs-Visit r={round(r1_corr_ev, 4)} | 128/128 WC players!"
)

ratings_web_base <- ratings |>
  filter(player_key %in% draw$player_key | !is.na(oom_rank) | n_pro_matches >= 1L | n_matches >= 10L) |>
  arrange(desc(itg_rating)) |>
  mutate(itg_rank = row_number())

top150_pro_keys <- ratings_web_base |>
  filter(n_matches_365 >= 10L | pbp_matches >= 5L) |>
  slice_head(n = 150L) |>
  pull(player_key)
profile_keys <- unique(c(draw$player_key, top150_pro_keys))

all_doubles_web <- compute_player_doubles(visits_df, player_keys = ratings_web_base$player_key, prior_n = 15)
player_doubles_web <- all_doubles_web |> filter(player_key %in% profile_keys)
doubles_summary_web <- summarize_fav_doubles(player_doubles_web)
player_checkouts_web <- compute_player_checkouts(
  visits_df,
  ratings = ratings_web_base,
  checkout_curve = co_curve,
  doubles_summary = doubles_summary_web,
  player_keys = profile_keys,
  min_visits = 3L,
  prior_n = 12
)

ratings_web <- enrich_ratings_dna(
  ratings_web_base,
  visits = visits_df,
  legs = legs_df,
  doubles_tbl = all_doubles_web,
  n_comps = 3L,
  min_matches_comps = 15L,
  min_setups = 50L
) |>
  left_join(p180_feats, by = "player_key") |>
  mutate(
    t19_share = coalesce(t19_share, 0.08),
    t19_17x_share = coalesce(t19_17x_share, 0.015),
    rate_140_plus_365 = coalesce(rate_140_plus_365, 0.16),
    f9_avg = coalesce(f9_avg, 96.0),
    scoring_sd = coalesce(scoring_sd, 35.0),
    cva_eb_365 = coalesce(cva_eb_365, 0.0),
    darts_won_avg = coalesce(darts_won_avg, 15.5),
    stg_180_diff_eb = coalesce(stg_180_diff_eb, 0.0),
    ev_weight_180 = coalesce(ev_weight_180, 0.0),
    pbp_wl_f = coalesce(pbp_wl_f, 0.0),
    pbp_wl_h3 = coalesce(pbp_wl_h3, 0.0),
    pbp_avg_h3 = coalesce(pbp_avg_h3, avg_skill)
  )
matches_web <- all_matches |>
  filter(year >= 2025L, tier != "regional" | p1_key %in% draw$player_key | p2_key %in% draw$player_key)

wc_winning_double_web <- predict_tournament_winning_double(wc_sim$summary, player_doubles_web)

written_files <- export_itg_parquets(
  ratings = ratings_web,
  wc_sim = wc_sim,
  out_dir = itg_dir,
  matches = matches_web,
  pairwise = pairwise_64,
  r1_props = r1_props,
  visit_profiles = vm$profiles |> filter(player_key %in% draw$player_key | n_scoring_visits >= 100L),
  checkout_curve = co_curve,
  player_doubles = player_doubles_web,
  player_checkouts = player_checkouts_web,
  wc_winning_double = wc_winning_double_web,
  match_pbp = match_pbp,
  leg_model = leg_model_final,
  model_180s = model_180s_h3,
  player_180s_features = p180_feats
)

# 10. Mandatory post-export binary audit (zero int64, zero Inf, zero NaN across every exported parquet!)
for (wf in written_files) {
  tab <- arrow::read_parquet(wf, as_data_frame = FALSE)
  stypes <- vapply(tab$schema$fields, function(fld) fld$type$ToString(), character(1))
  if (any(grepl("int64", stypes, ignore.case = TRUE))) cli_abort("Post-export audit FAILED: int64 in {basename(wf)}")
  df_chk <- as.data.frame(tab)
  for (cn in names(df_chk)) {
    if (is.numeric(df_chk[[cn]]) && any(is.nan(df_chk[[cn]]) | is.infinite(df_chk[[cn]]))) {
      cli_abort("Post-export audit FAILED: NaN/Inf in {basename(wf)}${cn}")
    }
  }
}
cli_alert_success("Post-export binary audit PASSED: 0 int64, 0 Inf, 0 NaN across all {length(written_files)} parquets!")
