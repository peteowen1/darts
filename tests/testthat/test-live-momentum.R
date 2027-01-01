test_that("apply_live_tournament_momentum applies shrinkage, cap, and outlier filters", {
  ratings <- tibble::tibble(
    player_key = c("luke_littler", "michael_van_gerwen", "peter_wright"),
    avg_skill = c(100.0, 98.0, 94.0),
    bt_theta = c(1.0, 0.8, 0.2),
    finishing_cva = c(0, 0, 0),
    stage_delta = c(0, 0, 0),
    major_exp = c(0, 0, 0),
    rating_sd = c(1.2, 1.2, 1.4),
    itg_rating = c(100.0, 98.0, 94.0),
    vol_sd = c(5.8, 5.8, 5.8)
  )

  # 1 match at 110 (+10 residual) -> 0.22 * (1/2) * 10 = +1.10
  # 2 matches at 118 (+20 residual) -> 0.22 * (2/3) * 20 = +2.933 -> capped at +2.50
  # 1 invalid outlier at 150 (ignored) -> delta = 0
  completed <- tibble::tibble(
    p1_key = c("luke_littler", "michael_van_gerwen", "michael_van_gerwen"),
    p2_key = c("peter_wright", "other_a", "other_b"),
    p1_avg = c(110.0, 118.0, 118.0),
    p2_avg = c(150.0, 90.0, 91.0)
  )

  upd <- apply_live_tournament_momentum(ratings, completed)
  expect_equal(upd$live_n, c(1L, 2L, 0L))
  expect_equal(upd$live_delta[1], 1.10, tolerance = 1e-6)
  expect_equal(upd$avg_skill[1], 101.10, tolerance = 1e-6)
  expect_equal(upd$live_delta[2], 2.50, tolerance = 1e-6)
  expect_equal(upd$live_delta[3], 0.0, tolerance = 1e-6)
})

test_that("predict_match shifts Sunday win probability when Euro Tour Fri/Sat results are passed", {
  ratings <- tibble::tibble(
    player_key = c(make_player_key("Luke Littler"), make_player_key("Luke Humphries")),
    avg_skill = c(99.0, 99.0),
    bt_theta = c(0.8, 0.8),
    finishing_cva = c(0, 0),
    stage_delta = c(0, 0),
    major_exp = c(0, 0),
    rating_sd = c(1.2, 1.2),
    itg_rating = c(99.0, 99.0),
    vol_sd = c(5.8, 5.8)
  )
  p_base <- predict_match("Luke Littler", "Luke Humphries", ratings, format = "legs", first_to = 6L)
  expect_equal(p_base$p_win_1, 0.5, tolerance = 1e-6)

  # Littler averaged 109 on Saturday while Humphries averaged 91
  sat <- tibble::tibble(
    player1 = c("Luke Littler", "Luke Humphries"),
    player2 = c("Qual A", "Qual B"),
    p1_avg = c(109.0, 91.0),
    p2_avg = c(92.0, 88.0)
  )
  p_live <- predict_match(
    "Luke Littler", "Luke Humphries", ratings,
    format = "legs", first_to = 6L,
    completed_results = sat
  )
  expect_gt(p_live$p_win_1, p_base$p_win_1 + 0.02)
})

test_that("adjust_darts_schedule_context is antisymmetric and captures B2B fatigue vs stage acclimation", {
  p_a <- adjust_darts_schedule_context(0.60, b2b2_diff = 1.0, prior_tourn_days_diff = 0.0)
  p_b <- adjust_darts_schedule_context(0.40, b2b2_diff = -1.0, prior_tourn_days_diff = 0.0)
  expect_equal(p_a + p_b, 1.0, tolerance = 1e-12)
  # Arriving fatigued from another event (b2b=1, pdays=0) lowers win prob
  expect_lt(p_a, 0.60)
  # Playing earlier days in the SAME tournament (pdays=1) partially offsets B2B fatigue
  p_same <- adjust_darts_schedule_context(0.60, b2b2_diff = 1.0, prior_tourn_days_diff = 1.0)
  expect_gt(p_same, p_a)
  expect_lt(p_same, 0.60)
  # Zero diffs return exact identity
  expect_equal(adjust_darts_schedule_context(0.57), 0.57, tolerance = 1e-12)
})

test_that("apply_live_tournament_momentum and compute_kalman_3da apply DIDO +7.8 offset consistently", {
  ratings <- tibble::tibble(
    player_key = c("luke_littler", "luke_humphries"),
    avg_skill = c(100.0, 98.0)
  )
  # Raw 92.2 / 90.2 in DIDO world-grand-prix equals 100.0 / 98.0 standard -> identical opp+DIDO avg_clean!
  wgp <- tibble::tibble(
    tournament = "world-grand-prix",
    p1_key = "luke_littler",
    p2_key = "luke_humphries",
    p1_avg = 92.2,
    p2_avg = 90.2
  )
  std <- tibble::tibble(
    tournament = "uk-open",
    p1_key = "luke_littler",
    p2_key = "luke_humphries",
    p1_avg = 100.0,
    p2_avg = 98.0
  )
  upd_wgp <- apply_live_tournament_momentum(ratings, wgp)
  upd_std <- apply_live_tournament_momentum(ratings, std)
  expect_equal(upd_wgp$live_delta, upd_std$live_delta, tolerance = 1e-12)
  expect_equal(upd_wgp$live_avg, upd_std$live_avg, tolerance = 1e-12)
  # With opp_adjust = FALSE, raw 92.2 + 7.8 = 100.0 yields exact 0 residual
  upd_no_opp <- apply_live_tournament_momentum(ratings, wgp, opp_adjust = FALSE)
  expect_equal(upd_no_opp$live_delta[1], 0.0, tolerance = 1e-6)
  expect_equal(upd_no_opp$live_delta[2], 0.0, tolerance = 1e-6)

  # Kalman 3DA treats a 92.2 world-grand-prix DIDO match identically to a 100.0 standard match
  m_std <- tibble::tibble(
    match_id = "m1", match_date = as.Date("2026-10-01"), tournament = "uk-open",
    tier = "major_tv", is_sets = FALSE,
    p1_key = "p1", p2_key = "p2", p1_score = 10L, p2_score = 8L,
    p1_avg = 100.0, p2_avg = 95.0
  )
  m_dido <- dplyr::mutate(m_std, tournament = "world-grand-prix", p1_avg = 92.2, p2_avg = 87.2)
  k_std  <- compute_kalman_3da(m_std, as_of_date = as.Date("2026-10-02"))
  k_dido <- compute_kalman_3da(m_dido, as_of_date = as.Date("2026-10-02"))
  expect_equal(k_dido$kalman_3da, k_std$kalman_3da, tolerance = 1e-6)
})

test_that("apply_live_tournament_momentum enforces strictly causal same-day round_ord < current_round_ord and opp-adjusted avg_clean", {
  ratings <- tibble::tibble(
    player_key = c("alpha", "beta"),
    avg_skill = c(95.0, 95.0),
    bt_theta = c(0.5, 0.5),
    finishing_cva = c(0, 0),
    stage_delta = c(0, 0),
    stage_split_eb = c(0, 0),
    major_exp = c(2, 2),
    rating_sd = c(1.2, 1.2),
    itg_rating = c(95.0, 95.0),
    vol_sd_3da = c(5.8, 5.8)
  )

  # Euro Tour Sunday (2026-09-06): Last 48 (Fri), Last 32 (Sat), Last 16 (Sun afternoon),
  # QF (Sun evening - target), SF & Final (Sun night - future, MUST NOT LEAK!).
  et_res <- tibble::tibble(
    match_date = as.Date(c("2026-09-04", "2026-09-05", "2026-09-06", "2026-09-06", "2026-09-06", "2026-09-06")),
    round = c("Last 48", "Last 32", "Last 16", "Quarter-finals", "Semi-finals", "Final"),
    p1_key = rep("alpha", 6L),
    p2_key = c("opp1", "opp2", "opp3", "beta", "opp5", "opp6"),
    p1_avg = c(98.0, 100.0, 106.0, 70.0, 120.0, 125.0),
    p2_avg = c(90.0, 90.0, 100.0, 90.0, 90.0, 90.0)
  )

  # Strict chronological round order: Last 48 < Last 32 < Last 16 < QF < SF < Final
  ords <- darts:::.darts_round_ord(et_res$round)
  expect_true(all(diff(ords) > 0L))

  # Target = Sunday Quarter-finals: ingests Fri L48 + Sat L32 + Sun L16 (3 matches), excludes QF/SF/Final!
  upd_qf <- apply_live_tournament_momentum(
    ratings, et_res,
    current_date = as.Date("2026-09-06"),
    current_round = "Quarter-finals"
  )
  expect_equal(upd_qf$live_n[1], 3L)
  expect_equal(upd_qf$live_n[2], 0L)
  # Opp-adjusted avg_clean for L16 (106 vs 100 opp) = 106 - 0.155 * (100 - 90) = 104.45
  expected_avg_clean <- mean(c(98.0, 100.0, 106.0 - 0.155 * 10.0))
  expect_equal(upd_qf$live_avg[1], expected_avg_clean, tolerance = 1e-12)
  expect_equal(
    upd_qf$live_delta[1],
    0.22 * (3 / 4) * (expected_avg_clean - 95.0),
    tolerance = 1e-12
  )

  # Target = Sunday without current_round: excludes ALL Sunday matches (only Fri L48 + Sat L32 = 2 matches)
  upd_no_rnd <- apply_live_tournament_momentum(
    ratings, et_res,
    current_date = as.Date("2026-09-06")
  )
  expect_equal(upd_no_rnd$live_n[1], 2L)
  expect_equal(upd_no_rnd$live_avg[1], 99.0, tolerance = 1e-12)

  # Target = Sunday Last 16: excludes Sunday L16/QF/SF/Final (only Fri + Sat = 2 matches)
  upd_l16 <- apply_live_tournament_momentum(
    ratings, et_res,
    current_date = as.Date("2026-09-06"),
    current_round = "Last 16"
  )
  expect_equal(upd_l16$live_n[1], 2L)

  # Target = Sunday Final: ingests all 5 earlier rounds (L48, L32, L16, QF, SF) and excludes Final!
  upd_fin <- apply_live_tournament_momentum(
    ratings, et_res,
    current_date = as.Date("2026-09-06"),
    current_round = "Final"
  )
  expect_equal(upd_fin$live_n[1], 5L)
  expect_equal(upd_fin$live_n[2], 1L)

  # predict_match forwards current_date/current_round and maintains exact swap symmetry < 1e-12
  pm_ab <- predict_match(
    "alpha", "beta", ratings,
    format = "legs", first_to = 6L,
    completed_results = et_res,
    current_date = as.Date("2026-09-06"),
    current_round = "Quarter-finals"
  )
  pm_ba <- predict_match(
    "beta", "alpha", ratings,
    format = "legs", first_to = 6L,
    completed_results = et_res,
    current_date = as.Date("2026-09-06"),
    current_round = "Quarter-finals"
  )
  expect_gt(pm_ab$p_win_1, 0.52)
  expect_equal(pm_ab$p_win_1 + pm_ba$p_win_1, 1.0, tolerance = 1e-12)
})
