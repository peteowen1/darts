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
