test_that("T20 2D Gaussian dartboard geometry is symmetric and recovers known parameters", {
  grid <- build_t20_board_grid(step_mm = 1.0)
  p0 <- t20_dart_probs(9.5, 5.5, 0.0, grid)
  expect_true(all(p0 > 0))
  expect_lt(abs(p0[["t5"]] - p0[["t1"]]), 1e-12)
  expect_lt(abs(p0[["s5"]] - p0[["s1"]]), 1e-12)
  expect_gt(p0[["t20"]], 0.40)

  # Left shift increases 5-bed probs relative to 1-bed probs
  p_left <- t20_dart_probs(9.5, 5.5, -3.5, grid)
  expect_gt(p_left[["s5"]], p_left[["s1"]] * 2.0)

  # Parameter recovery on synthetic visit counts from known (sx=8.8, sy=5.0, mux=-2.5)
  true_q <- t20_visit_distribution(8.8, 5.0, -2.5, grid)
  counts <- round(true_q * 5000)
  fit <- fit_single_player_accuracy(counts, grid)
  expect_false(is.null(fit))
  expect_lt(abs(fit$sigma_x_mm - 8.8), 0.35)
  expect_lt(abs(fit$sigma_y_mm - 5.0), 0.35)
  expect_lt(abs(fit$drift_x_mm - (-2.5)), 0.45)
})

test_that("fit_player_accuracy_table produces clean JS-safe columns", {
  grid <- build_t20_board_grid(step_mm = 1.0)
  q1 <- t20_visit_distribution(8.5, 4.9, -2.0, grid)
  q2 <- t20_visit_distribution(10.5, 6.2, 2.0, grid)
  set.seed(42)
  s1 <- sample(ACCURACY_TARGET_SCORES, 400, replace = TRUE, prob = q1)
  s2 <- sample(ACCURACY_TARGET_SCORES, 400, replace = TRUE, prob = q2)
  visits <- tibble::tibble(
    player_key = c(rep("player a", 400), rep("player b", 400)),
    player_name = c(rep("Player A", 400), rep("Player B", 400)),
    score_before = 400L,
    turn_score = c(s1, s2)
  )
  out <- fit_player_accuracy_table(visits, min_open_visits = 80L)
  expect_equal(nrow(out), 2L)
  expect_equal(out$player_key[1], "player a")
  expect_lt(out$sigma_r_mm[1], out$sigma_r_mm[2])
  expect_lt(out$drift_x_mm[1], 0)
  expect_gt(out$drift_x_mm[2], 0)
  expect_true(all(!is.na(out$accuracy_rating)))
})
