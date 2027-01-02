test_that("simulate_wc_bracket preserves exact round probability sums and locked results", {
  # Build a synthetic 128-player draw with linearly spaced ratings
  draw <- tibble::tibble(
    slot = 1:128,
    quarter = as.integer(ceiling((1:128) / 32)),
    section = as.integer(ceiling((1:128) / 16)),
    r1_match = as.integer(ceiling((1:128) / 2)),
    seed = ifelse(1:128 <= 32, 1:128, NA_integer_),
    player_name = sprintf("Player %03d", 1:128),
    player_key = sprintf("player %03d", 1:128)
  )
  ratings <- tibble::tibble(
    player_key = draw$player_key,
    player_name = draw$player_name,
    itg_rating = seq(102, 78, length.out = 128),
    rating_sd = rep(1.2, 128),
    elo = seq(1750, 1300, length.out = 128),
    avg_skill = seq(102, 78, length.out = 128),
    scoring_skill = seq(106, 82, length.out = 128),
    finishing_cva = rep(0, 128),
    n_matches = rep(40L, 128),
    eff_legs_total = rep(200, 128)
  )

  # Lock R1 match 1 winner as Player 002 (upset!)
  locked <- tibble::tibble(round = 1L, match_num = 1L, winner_key = "player 002")
  sim <- simulate_wc_bracket(draw, ratings, n_sims = 2000L, uncertainty_scale = 0.3,
                             completed_results = locked, seed = 123L)
  s <- sim$summary

  expect_equal(sum(s$p_L64), 64, tolerance = 1e-9)
  expect_equal(sum(s$p_L32), 32, tolerance = 1e-9)
  expect_equal(sum(s$p_L16), 16, tolerance = 1e-9)
  expect_equal(sum(s$p_QF), 8, tolerance = 1e-9)
  expect_equal(sum(s$p_SF), 4, tolerance = 1e-9)
  expect_equal(sum(s$p_Final), 2, tolerance = 1e-9)
  expect_equal(sum(s$p_Winner), 1, tolerance = 1e-9)

  # Locked upset check
  expect_equal(s$p_L64[s$player_key == "player 001"], 0)
  expect_equal(s$p_L64[s$player_key == "player 002"], 1)

  # Draw difficulty & title leverage analytics checks
  expect_true(all(c("r1_opp_rating", "path_difficulty_qf", "quarter_strength",
                    "half_strength", "r1_title_leverage_pp") %in% names(s)))
  expect_true("match_title_leverage_pp" %in% names(sim$r1_matchups))
  expect_false(anyNA(s$path_difficulty_qf))
  expect_true(all(s$r1_title_leverage_pp >= 0 & s$r1_title_leverage_pp <= 100))
  # Top half (slots 1..64) has higher ratings than bottom half -> higher half_strength
  expect_gt(s$half_strength[1], s$half_strength[128])
})

test_that("estimate_player_ratings uses skill-conditioned EB priors for sparse PBP", {
  m <- tibble::tibble(
    match_id = sprintf("m%02d", 1:20),
    match_date = as.Date("2026-10-01") + 1:20,
    tier = "major_tv",
    is_sets = FALSE,
    p1_key = rep("star", 20), p1_name = rep("Star Pro", 20),
    p2_key = rep("club", 20), p2_name = rep("Club Player", 20),
    p1_score = rep(6L, 20), p2_score = rep(1L, 20),
    p1_avg = rep(103.0, 20), p2_avg = rep(80.0, 20)
  )
  # Only 1 tiny PBP match each (very small weight -> dominated by prior!)
  pbp <- tibble::tibble(
    match_id = c("m01", "m01"),
    player_key = c("star", "club"),
    n_scoring_visits = c(5L, 5L), sum_scoring = c(500, 400),
    n_first9 = c(3L, 3L), sum_first9 = c(300, 240),
    n_180 = c(1L, 0L), n_140_plus = c(2L, 0L), n_100_plus = c(4L, 1L),
    co_attempts = c(2L, 2L), co_hits = c(1L, 0L), exp_co_hits = c(0.8, 0.8),
    legs_started = c(2L, 2L), holds = c(2L, 1L),
    legs_received = c(2L, 2L), breaks = c(1L, 0L),
    scoring_sd = c(30, 30), avg_co_darts = c(2, 3)
  )
  r <- estimate_player_ratings(m, match_pbp = pbp, as_of_date = as.Date("2026-11-01"))
  s <- r[r$player_key == "star", ]
  c_row <- r[r$player_key == "club", ]
  expect_gt(s$scoring_skill, c_row$scoring_skill + 10)
  expect_gt(s$rate_180, c_row$rate_180 + 0.03)
  # Rare-event rate_180 prior_visits_180 = 180 prevents a 1-in-5 lucky match from inflating rate_180 to 0.20
  expect_equal(DARTS_DEFAULTS$prior_visits_180, 180)
  expect_lt(s$rate_180, 0.13)
  expect_gt(s$hold_rate_eb, c_row$hold_rate_eb + 0.08)
})

test_that("wc_pairwise_matrix scales monotonically from Bo5 to Bo13 and live 3DA momentum boosts hot winners", {
  draw <- tibble::tibble(
    slot = 1:128,
    quarter = as.integer(ceiling((1:128) / 32)),
    section = as.integer(ceiling((1:128) / 16)),
    r1_match = as.integer(ceiling((1:128) / 2)),
    seed = ifelse(1:128 <= 32, 1:128, NA_integer_),
    player_name = sprintf("Player %03d", 1:128),
    player_key = sprintf("player %03d", 1:128)
  )
  ratings <- tibble::tibble(
    player_key = draw$player_key,
    player_name = draw$player_name,
    itg_rating = seq(102, 78, length.out = 128),
    rating_sd = rep(1.2, 128),
    bt_theta = seq(1.5, -1.0, length.out = 128),
    elo = seq(1750, 1300, length.out = 128),
    avg_skill = seq(102, 78, length.out = 128),
    scoring_skill = seq(106, 82, length.out = 128),
    finishing_cva = rep(0, 128),
    stage_delta = rep(0, 128),
    major_exp = rep(2, 128),
    n_matches = rep(40L, 128),
    eff_legs_total = rep(200, 128)
  )

  pw <- wc_pairwise_matrix(draw, ratings, max_players = 4L)
  r12 <- pw[pw$p1_key == "player 001" & pw$p2_key == "player 004", ]
  expect_true(r12$p_bo5 < r12$p_bo7 && r12$p_bo7 < r12$p_bo9 &&
                r12$p_bo9 < r12$p_bo11 && r12$p_bo11 < r12$p_bo13)

  # Live momentum check: hot R1 3DA (112 vs 94) should raise Player 001 title odds
  res_cold <- tibble::tibble(round = 1L, match_num = 1L, p1_key = "player 001", p2_key = "player 002",
                             p1_avg = 92.0, p2_avg = 88.0, winner_key = "player 001")
  res_hot  <- tibble::tibble(round = 1L, match_num = 1L, p1_key = "player 001", p2_key = "player 002",
                             p1_avg = 112.0, p2_avg = 88.0, winner_key = "player 001")
  s_cold <- simulate_wc_bracket(draw, ratings, n_sims = 4000L, completed_results = res_cold, seed = 7L)
  s_hot  <- simulate_wc_bracket(draw, ratings, n_sims = 4000L, completed_results = res_hot,  seed = 7L)
  expect_gt(s_hot$summary$p_Winner[1], s_cold$summary$p_Winner[1])
})

test_that("compute_kalman_3da adapts faster after layoffs and integrates cleanly into estimate_player_ratings", {
  m <- tibble::tibble(
    match_id = sprintf("k%02d", 1:12),
    match_date = c(as.Date("2025-01-01") + 0:9, as.Date("2026-06-01"), as.Date("2026-06-02")),
    tier = rep("major_tv", 12),
    p1_key = rep("alpha", 12), p1_name = rep("Alpha", 12),
    p2_key = rep("beta", 12),  p2_name = rep("Beta", 12),
    p1_score = rep(6L, 12), p2_score = rep(4L, 12),
    p1_avg = c(rep(90.0, 10), 106.0, 106.0),
    p2_avg = rep(88.0, 12)
  )
  k_short <- compute_kalman_3da(m, as_of_date = as.Date("2026-06-03"))
  k_long  <- compute_kalman_3da(m, as_of_date = as.Date("2026-12-01"))
  a_short <- k_short[k_short$player_key == "alpha", ]
  a_long  <- k_long[k_long$player_key == "alpha", ]
  # Breakout 106.0 after 17-month layoff pulls Kalman mean sharply above 90.0
  expect_gt(a_short$kalman_3da, 95.0)
  # Uncertainty inflates over a 6-month layoff
  expect_gt(a_long$kalman_sd, a_short$kalman_sd)
  # Integrated estimate_player_ratings exposes avg_skill_2h + kalman_3da
  r <- estimate_player_ratings(m, as_of_date = as.Date("2026-06-03"), include_elo = FALSE)
  expect_true(all(c("avg_skill", "avg_skill_2h", "kalman_3da", "kalman_sd") %in% names(r)))
})
test_that("simulate_wc_bracket flags backfilled n_matches == 0 qualifiers as is_unseen = TRUE", {
  draw <- tibble::tibble(
    slot = 1:128,
    quarter = as.integer(ceiling((1:128) / 32)),
    section = as.integer(ceiling((1:128) / 16)),
    r1_match = as.integer(ceiling((1:128) / 2)),
    seed = ifelse(1:128 <= 32, 1:128, NA_integer_),
    player_name = sprintf("Player %03d", 1:128),
    player_key = sprintf("player %03d", 1:128)
  )
  ratings <- tibble::tibble(
    player_key = draw$player_key,
    player_name = draw$player_name,
    itg_rating = c(seq(102, 79, length.out = 127), 83.0),
    rating_sd = c(rep(1.2, 127), 4.5),
    elo = c(seq(1750, 1300, length.out = 127), 1340),
    avg_skill = c(seq(102, 79, length.out = 127), 83.0),
    scoring_skill = rep(95, 128),
    finishing_cva = rep(0, 128),
    n_matches = c(rep(40L, 127), 0L),
    eff_legs_total = c(rep(200, 127), 0)
  )
  sim <- simulate_wc_bracket(draw, ratings, n_sims = 500L, seed = 99L)
  expect_false(sim$summary$is_unseen[sim$summary$player_key == "player 001"])
  expect_true(sim$summary$is_unseen[sim$summary$player_key == "player 128"])
})

test_that("compute_stage_split_eb and adjust_darts_stage_split respect causality, DIDO, and symmetry", {
  # Stage specialist rises +8 pts on major_tv vs players_championship; floor player drops -4 pts
  m <- tibble::tibble(
    match_id = sprintf("s%02d", 1:24),
    match_date = c(as.Date("2025-05-01") + 0:21, as.Date("2026-01-10"), as.Date("2026-01-11")),
    tournament = c(rep("uk-open", 10), rep("pc-1", 10), "world-grand-prix", "pc-2", "uk-open", "pc-3"),
    tier = c(rep("major_tv", 10), rep("players_championship", 10), "major_tv", "players_championship", "major_tv", "players_championship"),
    is_sets = rep(FALSE, 24),
    p1_key = rep("stage star", 24), p1_name = rep("Stage Star", 24),
    p2_key = rep("floor pro", 24),  p2_name = rep("Floor Pro", 24),
    p1_score = rep(6L, 24), p2_score = rep(5L, 24),
    # On DIDO world-grand-prix (row 21), raw 94.2 + 7.8 DIDO offset = 102.0 matching stage level
    p1_avg = c(rep(102.0, 10), rep(94.0, 10), 94.2, 94.0, 60.0, 120.0),
    p2_avg = c(rep(92.0, 10),  rep(96.0, 10), 84.2, 96.0, 120.0, 60.0)
  )

  # Strict as_of_date = 2025-12-31 excludes 2026 future matches (rows 23-24)
  ss <- compute_stage_split_eb(m, as_of_date = as.Date("2025-12-31"))
  ss_star  <- ss$stage_split_eb[ss$player_key == "stage star"]
  ss_floor <- ss$stage_split_eb[ss$player_key == "floor pro"]
  expect_gt(ss_star, 1.0)
  expect_lt(ss_floor, -0.5)
  expect_lte(abs(ss_star), 4.0)

  # Harmonic shrinkage zeroes out players with insufficient floor/stage legs
  m_stage_only <- m[1:10, ]
  ss_only <- compute_stage_split_eb(m_stage_only, as_of_date = as.Date("2025-12-31"))
  expect_true(all(ss_only$stage_split_eb == 0.0))

  # Orientation antisymmetry of adjust_darts_stage_split
  p_ab <- adjust_darts_stage_split(0.55, stage_split_1 = ss_star, stage_split_2 = ss_floor)
  p_ba <- adjust_darts_stage_split(0.45, stage_split_1 = ss_floor, stage_split_2 = ss_star)
  expect_gt(p_ab, 0.55)
  expect_equal(p_ab + p_ba, 1.0, tolerance = 1e-12)

  # Integration into estimate_player_ratings + predict_match + wc_pairwise_matrix parity
  rat <- estimate_player_ratings(m, as_of_date = as.Date("2025-12-31"), include_elo = FALSE)
  expect_true("stage_split_eb" %in% names(rat))
  expect_equal(rat$stage_split_eb[rat$player_key == "stage star"], ss_star, tolerance = 1e-12)

  mod_base <- fit_leg_model(default_b_stage = 0.0, stage_split_beta = 0.0)
  mod_ss   <- fit_leg_model(default_b_stage = 0.0, stage_split_beta = 0.0779)
  pm_base <- predict_match("Stage Star", "Floor Pro", rat, format = "sets", first_to = 3L,
                           tiebreak_deciding_set = FALSE, model = mod_base)
  pm_ss   <- predict_match("Stage Star", "Floor Pro", rat, format = "sets", first_to = 3L,
                           tiebreak_deciding_set = FALSE, model = mod_ss)
  pm_opt  <- predict_match("Stage Star", "Floor Pro", rat, format = "sets", first_to = 3L,
                           tiebreak_deciding_set = FALSE, model = mod_base, stage_split_beta = 0.0779)
  expect_gt(pm_ss$p_win_1, pm_base$p_win_1)
  expect_equal(pm_ss$p_win_1, pm_opt$p_win_1, tolerance = 1e-12)

  pw_ss <- wc_pairwise_matrix(rat, rat, model = mod_ss, max_players = 2L)
  expect_equal(round(pm_ss$p_win_1, 4), pw_ss$p_bo5)

  # Verify simulate_wc_bracket honors model$stage_split_beta in R1 exact and MC title probs
  draw_ss <- tibble::tibble(
    slot = 1:128,
    quarter = as.integer(ceiling((1:128) / 32)),
    section = as.integer(ceiling((1:128) / 16)),
    r1_match = as.integer(ceiling((1:128) / 2)),
    seed = ifelse(1:128 <= 32, 1:128, NA_integer_),
    player_name = sprintf("Player %03d", 1:128),
    player_key = sprintf("player %03d", 1:128)
  )
  rat_ss <- tibble::tibble(
    player_key = draw_ss$player_key,
    player_name = draw_ss$player_name,
    itg_rating = rep(92.0, 128),
    rating_sd = rep(1.2, 128),
    bt_theta = rep(0.5, 128),
    elo = rep(1600, 128),
    avg_skill = rep(92.0, 128),
    scoring_skill = rep(96.0, 128),
    finishing_cva = rep(0, 128),
    stage_delta = rep(0, 128),
    stage_split_eb = c(3.0, -3.0, rep(0, 126)),
    major_exp = rep(2, 128),
    n_matches = rep(40L, 128),
    eff_legs_total = rep(200, 128)
  )
  sim_base <- simulate_wc_bracket(draw_ss, rat_ss, model = mod_base, n_sims = 4000L, uncertainty_scale = 0.0, seed = 42L)
  sim_ss   <- simulate_wc_bracket(draw_ss, rat_ss, model = mod_ss,   n_sims = 4000L, uncertainty_scale = 0.0, seed = 42L)
  expect_gt(sim_ss$r1_matchups$p1_win_exact[1], sim_base$r1_matchups$p1_win_exact[1] + 0.08)
  expect_gt(sim_ss$summary$p_Winner[1], sim_base$summary$p_Winner[1])
})

test_that("inactivity decay cleanly reverts retired stars to replacement without hurting active or low-tier players", {
  # Use distinct opponents per cohort so Elo rises cleanly above 1600 for both active and retired stars
  m_active <- tibble::tibble(
    match_id = sprintf("act_%02d", 1:25),
    match_date = as.Date("2026-11-01") + (1:25),
    tier = rep("euro_tour", 25),
    is_sets = rep(FALSE, 25),
    p1_key = rep("active star", 25), p1_name = rep("Active Star", 25),
    p2_key = sprintf("act_opp_%02d", 1:25), p2_name = sprintf("Act Opp %02d", 1:25),
    p1_score = rep(6L, 25), p2_score = rep(2L, 25),
    p1_avg = rep(101.0, 25), p2_avg = rep(92.0, 25)
  )
  m_legend <- tibble::tibble(
    match_id = sprintf("leg_%02d", 1:30),
    match_date = as.Date("2016-10-01") + (1:30),
    tier = rep("euro_tour", 30),
    is_sets = rep(FALSE, 30),
    p1_key = rep("retired legend", 30), p1_name = rep("Retired Legend", 30),
    p2_key = sprintf("leg_opp_%02d", 1:30), p2_name = sprintf("Leg Opp %02d", 1:30),
    p1_score = rep(6L, 30), p2_score = rep(1L, 30),
    p1_avg = rep(105.0, 30), p2_avg = rep(92.0, 30)
  )
  m_ret3y <- tibble::tibble(
    match_id = sprintf("r3y_%02d", 1:25),
    match_date = as.Date("2023-02-01") + (1:25),
    tier = rep("euro_tour", 25),
    is_sets = rep(FALSE, 25),
    p1_key = rep("retired 3y", 25), p1_name = rep("Retired 3Y", 25),
    p2_key = sprintf("r3y_opp_%02d", 1:25), p2_name = sprintf("R3Y Opp %02d", 1:25),
    p1_score = rep(6L, 25), p2_score = rep(3L, 25),
    p1_avg = rep(97.0, 25), p2_avg = rep(92.0, 25)
  )
  m_comeback <- tibble::tibble(
    match_id = c(sprintf("cb_%02d", 1:25), "cb_ret"),
    match_date = c(as.Date("2023-01-01") + (1:25), as.Date("2026-12-10")),
    tier = rep("major_tv", 26),
    is_sets = rep(FALSE, 26),
    p1_key = rep("comeback star", 26), p1_name = rep("Comeback Star", 26),
    p2_key = c(sprintf("cb_opp_%02d", 1:25), "act_opp_01"),
    p2_name = c(sprintf("CB Opp %02d", 1:25), "Act Opp 01"),
    p1_score = c(rep(6L, 25), 2L), p2_score = c(rep(3L, 25), 6L),
    p1_avg = c(rep(98.0, 25), 85.0), p2_avg = rep(92.0, 26)
  )
  m_low <- tibble::tibble(
    match_id = sprintf("low_%02d", 1:25),
    match_date = as.Date("2022-06-01") + (1:25),
    tier = rep("womens_series", 25),
    is_sets = rep(FALSE, 25),
    p1_key = rep("retired low", 25), p1_name = rep("Retired Low", 25),
    p2_key = rep("club opp", 25),    p2_name = rep("Club Opp", 25),
    p1_score = rep(4L, 25), p2_score = rep(2L, 25),
    p1_avg = rep(74.0, 25), p2_avg = rep(70.0, 25)
  )

  m_all <- dplyr::bind_rows(m_active, m_legend, m_ret3y, m_comeback, m_low)
  as_of <- as.Date("2026-12-13")

  # 1. Kalman OU projection to as_of_date
  kal <- compute_kalman_3da(m_all, as_of_date = as_of)
  expect_gt(kal$kalman_3da[kal$player_key == "active star"], 98.0)
  expect_lt(kal$kalman_3da[kal$player_key == "retired legend"], 84.1)
  expect_lt(kal$kalman_3da[kal$player_key == "retired 3y"], 85.5)
  # Sub-replacement player does NOT inflate upward toward 84.0
  expect_lt(kal$kalman_3da[kal$player_key == "retired low"], 77.0)

  # 2. Bradley-Terry inactivity decay toward replacement (-0.50)
  bt <- compute_darts_bt(m_all, as_of_date = as_of)
  expect_gt(bt$bt_theta[bt$player_key == "active star"], 0.5)
  expect_lt(bt$bt_theta[bt$player_key == "retired legend"], -0.49)
  expect_lt(bt$bt_theta[bt$player_key == "retired 3y"], -0.45)
  expect_lt(bt$bt_theta[bt$player_key == "retired low"], -0.70)

  # 3. Elo asymptotic projection to as_of_date without 15% cap
  el_peak <- compute_darts_elo(m_all, as_of_date = as.Date("2016-11-05"))$ratings
  expect_gt(el_peak$elo[el_peak$player_key == "retired legend"], 1650)
  el <- compute_darts_elo(m_all, as_of_date = as_of)$ratings
  expect_gt(el$elo[el$player_key == "active star"], 1650)
  expect_lt(el$elo[el$player_key == "retired legend"], 1421)
  expect_lt(el$elo[el$player_key == "retired 3y"], 1460)

  # 4. Integrated estimate_player_ratings()
  rat <- estimate_player_ratings(m_all, as_of_date = as_of)
  r_act <- rat[rat$player_key == "active star", ]
  r_leg <- rat[rat$player_key == "retired legend", ]
  r_3y  <- rat[rat$player_key == "retired 3y", ]
  r_cb  <- rat[rat$player_key == "comeback star", ]
  r_low <- rat[rat$player_key == "retired low", ]

  expect_equal(r_act$itg_rank, 1L)
  expect_gt(r_act$itg_rating, 98.0)
  expect_lt(r_leg$avg_skill, 84.5)
  expect_lt(r_leg$player_prior_3da, 84.5)
  expect_lt(r_3y$avg_skill, 85.5)
  # 1-match comeback at 85.0 does not snap player_prior_3da or avg_skill back to 93
  expect_lt(r_cb$player_prior_3da, 87.0)
  expect_lt(r_cb$avg_skill, 87.5)
  # Low-tier retired player stays below replacement (no artificial upward drift)
  expect_lt(r_low$avg_skill, 78.0)
})

test_that("longitudinal concave age curve (peak=41.5) layers cleanly over OU decay with graceful missing-DOB fallback", {
  # 1. Exact empirical curve checkpoints: peak = 41.5, -1.7 @ 50, -4.3 @ 55, -8.1 @ 60
  expect_equal(darts_age_curve_mu(41.5), 0.0, tolerance = 1e-12)
  expect_equal(darts_age_curve_mu(50.0), -1.701, tolerance = 0.01)
  expect_equal(darts_age_curve_mu(55.0), -4.291, tolerance = 0.01)
  expect_equal(darts_age_curve_mu(60.0), -8.059, tolerance = 0.01)
  expect_equal(darts_age_curve_mu(NA_real_), 0.0)

  # 2. Additive delta: 0 for missing DOB, 0 for pre-peak (decline_only), strictly negative past 41.5
  expect_equal(darts_age_curve_delta(NA_real_, 50.0), 0.0)
  expect_equal(darts_age_curve_delta(55.0, NA_real_), 0.0)
  expect_equal(darts_age_curve_delta(30.0, 26.0), 0.0)
  expect_equal(darts_age_curve_delta(55.0, 50.0), darts_age_curve_mu(55.0) - darts_age_curve_mu(50.0), tolerance = 1e-12)
  expect_lt(darts_age_curve_delta(55.0, 50.0), -2.5)
  expect_gt(darts_age_curve_delta(55.0, 50.0), -2.7)

  # 3. Integration with compute_kalman_3da() and estimate_player_ratings():
  #    Identical match histories for a 58yo veteran (DOB known), a 28yo prime player (DOB known),
  #    and a player with missing DOB across a 2-year layoff.
  make_hist <- function(pkey, pname) {
    tibble::tibble(
      match_id = sprintf("%s_%02d", pkey, 1:15),
      match_date = as.Date("2024-11-01") + (1:15),
      tier = rep("major_tv", 15),
      is_sets = rep(FALSE, 15),
      p1_key = rep(pkey, 15), p1_name = rep(pname, 15),
      p2_key = sprintf("opp_%s_%02d", pkey, 1:15), p2_name = sprintf("Opp %s %02d", pname, 1:15),
      p1_score = rep(6L, 15), p2_score = rep(3L, 15),
      p1_avg = rep(96.0, 15), p2_avg = rep(91.0, 15)
    )
  }
  m_age <- dplyr::bind_rows(
    make_hist("vet58", "Veteran 58"),
    make_hist("prime28", "Prime 28"),
    make_hist("nodob", "No DOB")
  )
  dob_df <- tibble::tibble(
    player_key = c("vet58", "prime28"),
    dob = c("1968-12-01", "1998-12-01")
  )
  as_of <- as.Date("2026-12-01")

  kal_no_dob <- compute_kalman_3da(m_age, as_of_date = as_of)
  kal_dob    <- compute_kalman_3da(m_age, as_of_date = as_of, player_dob = dob_df)

  # Missing DOB and pre-peak player get exact 0 age delta (identical to no-DOB baseline)
  expect_equal(
    kal_dob$kalman_3da[kal_dob$player_key == "nodob"],
    kal_no_dob$kalman_3da[kal_no_dob$player_key == "nodob"],
    tolerance = 1e-12
  )
  expect_equal(
    kal_dob$kalman_3da[kal_dob$player_key == "prime28"],
    kal_no_dob$kalman_3da[kal_no_dob$player_key == "prime28"],
    tolerance = 1e-12
  )
  # 58yo veteran aging from ~56 -> 58 over 2yr layoff receives additional concave age decline
  v_kal_base <- kal_no_dob$kalman_3da[kal_no_dob$player_key == "vet58"]
  v_kal_age  <- kal_dob$kalman_3da[kal_dob$player_key == "vet58"]
  expect_lt(v_kal_age, v_kal_base - 1.2)
  expect_gt(v_kal_age, v_kal_base - 1.8)

  # Full estimate_player_ratings() integration + graceful 0 fallback
  rat_dob <- estimate_player_ratings(m_age, as_of_date = as_of, include_elo = FALSE, player_dob = dob_df)
  rat_nod <- estimate_player_ratings(m_age, as_of_date = as_of, include_elo = FALSE)
  expect_true(all(c("age", "age_delta_3da") %in% names(rat_dob)))
  expect_true(is.na(rat_dob$age[rat_dob$player_key == "nodob"]))
  expect_equal(rat_dob$age_delta_3da[rat_dob$player_key == "nodob"], 0.0)
  expect_equal(rat_dob$age_delta_3da[rat_dob$player_key == "prime28"], 0.0)
  expect_lt(rat_dob$age_delta_3da[rat_dob$player_key == "vet58"], -1.2)
  expect_equal(
    rat_dob$avg_skill[rat_dob$player_key == "nodob"],
    rat_nod$avg_skill[rat_nod$player_key == "nodob"],
    tolerance = 1e-12
  )
  expect_lt(
    rat_dob$avg_skill[rat_dob$player_key == "vet58"],
    rat_nod$avg_skill[rat_nod$player_key == "vet58"] - 1.2
  )
})

test_that("cross-tier epistemic uncertainty widens rating_sd for regional qualifiers without touching connected pros", {
  # Build 20 connected Pro Tour matches for pro_a / pro_b and 20 isolated regional matches for qual_q / reg_opp
  n_m <- 20L
  dates <- as.Date("2026-10-01") + seq_len(n_m) * 2L
  m_pro <- tibble::tibble(
    match_id = paste0("pro_", seq_len(n_m)),
    match_date = dates,
    tier = "players_championship",
    tournament = "pc",
    p1_key = "pro a", p1_name = "Pro A", p1_score = 6L, p1_avg = 92.0,
    p2_key = "pro b", p2_name = "Pro B", p2_score = 4L, p2_avg = 90.0,
    is_sets = FALSE
  )
  m_reg <- tibble::tibble(
    match_id = paste0("reg_", seq_len(n_m)),
    match_date = dates,
    tier = "regional",
    tournament = "asian_tour",
    p1_key = "qual q", p1_name = "Qual Q", p1_score = 5L, p1_avg = 88.0,
    p2_key = "reg opp", p2_name = "Reg Opp", p2_score = 2L, p2_avg = 80.0,
    is_sets = FALSE
  )
  rat <- estimate_player_ratings(dplyr::bind_rows(m_pro, m_reg), as_of_date = as.Date("2026-12-10"), include_elo = FALSE)
  r_pro <- rat[rat$player_key == "pro a", ]
  r_qual <- rat[rat$player_key == "qual q", ]

  expect_equal(r_pro$pro_connectivity, 1.0, tolerance = 1e-9)
  expect_equal(r_qual$pro_connectivity, 0.0, tolerance = 1e-9)
  # Connected Pro Tour regular gets exact baseline formula (zero cross-tier inflation)
  expected_pro_sd <- sqrt(0.80^2 + (24.0^2) / pmax(20, r_pro$eff_legs_total + 12))
  expect_equal(r_pro$rating_sd, expected_pro_sd, tolerance = 1e-9)
  # Disconnected regional qualifier gets full cross-tier SD (> 4.0) and avoids extreme 79-prior drag
  expect_gt(r_qual$rating_sd, 4.0)
  expect_gt(r_qual$avg_skill, 85.0)

  # Match win prob against disconnected qualifier should be strictly less extreme than if rating_sd were forced low
  rat_tight <- rat
  rat_tight$rating_sd[rat_tight$player_key == "qual q"] <- 1.5
  p_wide  <- predict_match("Pro A", "Qual Q", rat, format = "sets", first_to = 3L)$p_win_1
  p_tight <- predict_match("Pro A", "Qual Q", rat_tight, format = "sets", first_to = 3L)$p_win_1
  expect_gt(p_wide, 0.5)
  expect_lt(p_wide, p_tight)
})

test_that("predict_match honours vol_sd_3da heteroscedastic volatility", {
  rat_metro <- tibble::tibble(
    player_key = c("p1", "p2"), player_name = c("P1", "P2"),
    itg_rating = c(96.0, 90.0), avg_skill = c(96.0, 90.0),
    bt_theta = c(0.6, 0.0), finishing_cva = c(0.0, 0.0),
    stage_delta = c(0.0, 0.0), major_exp = c(2.0, 2.0),
    rating_sd = c(1.0, 1.0), vol_sd_3da = c(4.2, 4.2)
  )
  rat_bomber <- rat_metro
  rat_bomber$vol_sd_3da <- c(7.5, 7.5)
  p_metro <- predict_match("P1", "P2", rat_metro, format = "legs", first_to = 6L)$p_win_1
  p_bomber <- predict_match("P1", "P2", rat_bomber, format = "legs", first_to = 6L)$p_win_1
  expect_gt(p_metro, p_bomber)
  expect_gt(p_bomber, 0.5)
})

test_that("estimate_player_ratings keeps avg_skill unpolluted by stage_split_eb and predict_match gates stage_split_eb by is_stage/tier with exact symmetry", {
  # Stage Star averages 102 on TV stage and 94 on PC floor; Floor Pro averages 92 on TV stage and 96 on PC floor
  m <- tibble::tibble(
    match_id = sprintf("w4_%02d", 1:24),
    match_date = as.Date("2025-05-01") + 0:23,
    tournament = c(rep("uk-open", 12), rep("pc-1", 12)),
    tier = c(rep("major_tv", 12), rep("players_championship", 12)),
    is_sets = rep(FALSE, 24),
    p1_key = rep("stage star", 24), p1_name = rep("Stage Star", 24),
    p2_key = rep("floor pro", 24),  p2_name = rep("Floor Pro", 24),
    p1_score = rep(6L, 24), p2_score = rep(5L, 24),
    p1_avg = c(rep(102.0, 12), rep(94.0, 12)),
    p2_avg = c(rep(92.0, 12),  rep(96.0, 12))
  )

  rat <- estimate_player_ratings(m, as_of_date = as.Date("2025-12-31"), include_elo = FALSE, use_kalman = FALSE)
  r_star <- rat[rat$player_key == "stage star", ]
  r_flr  <- rat[rat$player_key == "floor pro", ]

  # Verify avg_skill equals clean avg_skill_2h with ZERO unconditional +0.80 * stage_split_eb baking
  expect_gt(r_star$stage_split_eb, 1.0)
  expect_lt(r_flr$stage_split_eb, -0.5)
  expect_equal(r_star$avg_skill, r_star$avg_skill_2h, tolerance = 1e-12)
  expect_equal(r_flr$avg_skill, r_flr$avg_skill_2h, tolerance = 1e-12)

  # predict_match applies stage_split_eb ONLY when is_stage = TRUE (or TV/Euro tier), ZERO on floor
  mod_d3   <- fit_leg_model(default_b_stage = 0.0, stage_split_beta = 0.1022)
  mod_zero <- fit_leg_model(default_b_stage = 0.0, stage_split_beta = 0.0)

  pm_stg_ab <- predict_match("Stage Star", "Floor Pro", rat, format = "legs", first_to = 6L,
                             model = mod_d3, is_stage = TRUE)
  pm_stg_ba <- predict_match("Floor Pro", "Stage Star", rat, format = "legs", first_to = 6L,
                             model = mod_d3, is_stage = TRUE)
  pm_flr_ab <- predict_match("Stage Star", "Floor Pro", rat, format = "legs", first_to = 6L,
                             model = mod_d3, is_stage = FALSE)
  pm_flr_ba <- predict_match("Floor Pro", "Stage Star", rat, format = "legs", first_to = 6L,
                             model = mod_d3, is_stage = FALSE)
  pm_pc     <- predict_match("Stage Star", "Floor Pro", rat, format = "legs", first_to = 6L,
                             model = mod_d3, tier = "players_championship")
  pm_et     <- predict_match("Stage Star", "Floor Pro", rat, format = "legs", first_to = 6L,
                             model = mod_d3, tier = "euro_tour")
  pm_zero   <- predict_match("Stage Star", "Floor Pro", rat, format = "legs", first_to = 6L,
                             model = mod_zero, is_stage = TRUE)

  # Floor (is_stage = FALSE and tier = "players_championship") applies ZERO stage_split_eb
  expect_equal(pm_flr_ab$p_win_1, pm_zero$p_win_1, tolerance = 1e-12)
  expect_equal(pm_pc$p_win_1, pm_zero$p_win_1, tolerance = 1e-12)
  # Stage (is_stage = TRUE and tier = "euro_tour") lifts Stage Star strictly above floor prob
  expect_equal(pm_et$p_win_1, pm_stg_ab$p_win_1, tolerance = 1e-12)
  expect_gt(pm_stg_ab$p_win_1, pm_flr_ab$p_win_1 + 0.04)
  # Exact P1 <-> P2 swap symmetry (< 1e-12) on BOTH stage and floor
  expect_equal(pm_stg_ab$p_win_1 + pm_stg_ba$p_win_1, 1.0, tolerance = 1e-12)
  expect_equal(pm_flr_ab$p_win_1 + pm_flr_ba$p_win_1, 1.0, tolerance = 1e-12)
})

test_that("Wave 5 Slice 2 enforces non-zero msd floors (msd_legs >= 0.20, msd_sets >= 0.30) in fit_leg_model() and predict_match() with < 1e-12 symmetry", {
  # 1. fit_leg_model() fallback path clamps 0.00 / sub-floor MSDs to 0.20 (legs) and 0.30 (sets)
  m_zero <- fit_leg_model(match_form_sd = 0.0, match_form_sd_sets = 0.0)
  expect_equal(m_zero$match_form_sd, 0.20, tolerance = 1e-12)
  expect_equal(m_zero$match_form_sd_sets, 0.30, tolerance = 1e-12)

  m_low <- fit_leg_model(match_form_sd = 0.12, match_form_sd_sets = 0.18)
  expect_equal(m_low$match_form_sd, 0.20, tolerance = 1e-12)
  expect_equal(m_low$match_form_sd_sets, 0.30, tolerance = 1e-12)

  m_hi <- fit_leg_model(match_form_sd = 0.28, match_form_sd_sets = 0.42)
  expect_equal(m_hi$match_form_sd, 0.28, tolerance = 1e-12)
  expect_equal(m_hi$match_form_sd_sets, 0.42, tolerance = 1e-12)

  # 2. fit_leg_model() GLM-fitted path (nrow >= 500) also enforces the causal floors
  set.seed(20270101L)
  n_l <- 600L
  d_avg <- rnorm(n_l, 0, 5)
  d_bt  <- rnorm(n_l, 0, 0.5)
  leg_syn <- tibble::tibble(
    d_avg = d_avg,
    d_bt = d_bt,
    d_cva = rnorm(n_l, 0, 0.02),
    d_stage = rnorm(n_l, 0, 0.5),
    starter_won = rbinom(n_l, 1L, stats::plogis(0.45 + 0.055 * d_avg + 0.40 * d_bt))
  )
  m_fit <- fit_leg_model(leg_syn, match_form_sd = 0.0, match_form_sd_sets = 0.0)
  expect_true(isTRUE(m_fit$fitted))
  expect_equal(m_fit$match_form_sd, 0.20, tolerance = 1e-12)
  expect_equal(m_fit$match_form_sd_sets, 0.30, tolerance = 1e-12)

  # 3. predict_match() enforces the floor even when passed a mutated model with 0.00 MSD
  rat_syn <- tibble::tibble(
    player_key = c("alpha", "beta"),
    player_name = c("Alpha", "Beta"),
    itg_rating = c(99.0, 91.0),
    avg_skill = c(99.0, 91.0),
    bt_theta = c(0.85, 0.05),
    finishing_cva = c(0.01, -0.01),
    stage_delta = c(0.0, 0.0),
    stage_split_eb = c(1.2, -0.8),
    major_exp = c(2.5, 1.5),
    rating_sd = c(1.0, 1.0),
    vol_sd_3da = c(5.8, 5.8)
  )
  mod_floor <- fit_leg_model(match_form_sd = 0.20, match_form_sd_sets = 0.30, epistemic_scale = 0.0, stage_split_beta = 0.0)
  mod_mut0  <- mod_floor
  mod_mut0$match_form_sd <- 0.0
  mod_mut0$match_form_sd_sets <- 0.0

  pm_leg_0  <- predict_match("Alpha", "Beta", rat_syn, format = "legs", first_to = 6L, model = mod_mut0, is_stage = FALSE)
  pm_leg_fl <- predict_match("Alpha", "Beta", rat_syn, format = "legs", first_to = 6L, model = mod_floor, is_stage = FALSE)
  pm_set_0  <- predict_match("Alpha", "Beta", rat_syn, format = "sets", first_to = 3L, model = mod_mut0, is_stage = FALSE)
  pm_set_fl <- predict_match("Alpha", "Beta", rat_syn, format = "sets", first_to = 3L, model = mod_floor, is_stage = FALSE)

  expect_equal(pm_leg_0$p_win_1, pm_leg_fl$p_win_1, tolerance = 1e-12)
  expect_equal(pm_set_0$p_win_1, pm_set_fl$p_win_1, tolerance = 1e-12)

  # Confirm floored predict_match avoids 0.00-MSD overconfidence on the favourite
  lp <- predict_leg_probs(99.0, 91.0, 0.85, 0.05, 0.01, -0.01, 0.0, 0.0, 2.5, 1.5, model = mod_floor)
  p_raw0_leg <- prob_match_integrated(lp$eta_skill, mod_floor$b0, match_form_sd = 0.0, format = "legs", first_to = 6L, p_bull_1 = lp$p_bull_1)
  p_raw0_set <- prob_match_integrated(lp$eta_skill, mod_floor$b0, match_form_sd = 0.0, format = "sets", first_to = 3L, p_bull_1 = lp$p_bull_1)
  expect_lt(pm_leg_0$p_win_1, p_raw0_leg)
  expect_lt(pm_set_0$p_win_1, p_raw0_set)

  # 4. Exact P1 <-> P2 swap symmetry (< 1e-12) on BOTH legs and sets (with stage_split_beta active too)
  mod_full <- fit_leg_model(match_form_sd = 0.0, match_form_sd_sets = 0.0, stage_split_beta = 0.1022)
  for (fmt in c("legs", "sets")) {
    ft <- if (fmt == "sets") 4L else 6L
    p_ab <- predict_match("Alpha", "Beta", rat_syn, format = fmt, first_to = ft, model = mod_full, is_stage = TRUE)$p_win_1
    p_ba <- predict_match("Beta", "Alpha", rat_syn, format = fmt, first_to = ft, model = mod_full, is_stage = TRUE)$p_win_1
    expect_equal(p_ab + p_ba, 1.0, tolerance = 1e-12)
  }
})

test_that("export_itg_parquets writes model_leg_v1.json with Wave 5 leg_model parameters for R/Python parity", {
  td <- tempfile("darts_leg_json_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  lm <- fit_leg_model(match_form_sd = 0.25, match_form_sd_sets = 0.40, stage_split_beta = 0.1022)
  lm$eta_scale <- 0.92
  rat <- tibble::tibble(
    player_key = c("a", "b"), player_name = c("A", "B"),
    itg_rating = c(95.0, 90.0), avg_skill = c(95.0, 90.0)
  )
  wc_sim <- list(summary = tibble::tibble(player_key = "a", p_Winner = 0.5), r1_matchups = tibble::tibble())
  export_itg_parquets(ratings = rat, wc_sim = wc_sim, out_dir = td, leg_model = lm)

  jp <- file.path(td, "model_leg_v1.json")
  expect_true(file.exists(jp))
  spec <- jsonlite::fromJSON(jp)
  expect_equal(spec$model_version, "darts_leg_model_v5_wave5")
  expect_equal(spec$match_form_sd_legs, 0.25, tolerance = 1e-9)
  expect_equal(spec$match_form_sd_sets, 0.40, tolerance = 1e-9)
  expect_equal(spec$stage_split_beta, 0.1022, tolerance = 1e-9)
  expect_equal(spec$eta_scale, 0.92, tolerance = 1e-9)
})
