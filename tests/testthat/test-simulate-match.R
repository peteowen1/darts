test_that("prob_set_exact satisfies symmetry and throw-first monotonicity", {
  p_start <- prob_set_exact(0.62, 0.62, first_to_legs = 3L, p1_starts = TRUE, tiebreak = FALSE)
  p_recv  <- prob_set_exact(0.62, 0.62, first_to_legs = 3L, p1_starts = FALSE, tiebreak = FALSE)
  expect_equal(p_start + p_recv, 1, tolerance = 1e-12)
  expect_gt(p_start, 0.5)

  # In a win-by-2 alternating-serve set with equal players and 50/50 sudden death,
  # throw-first advantage cancels identically to exact 0.5!
  p_tb_1 <- prob_set_exact(0.62, 0.62, first_to_legs = 3L, p1_starts = TRUE,
                           tiebreak = TRUE, sudden_death_at = 5L, p_bull_1 = 0.5)
  p_tb_2 <- prob_set_exact(0.62, 0.62, first_to_legs = 3L, p1_starts = FALSE,
                           tiebreak = TRUE, sudden_death_at = 5L, p_bull_1 = 0.5)
  expect_equal(p_tb_1 + p_tb_2, 1, tolerance = 1e-12)
  expect_equal(p_tb_1, 0.5, tolerance = 1e-12)

  # Equal players with 50/50 bull-off -> exact 0.5 match win probability
  p_eq <- prob_match_sets_exact(0.60, 0.60, first_to_sets = 5L, p_bull_1 = 0.5, tiebreak_deciding_set = TRUE)
  expect_equal(p_eq, 0.5, tolerance = 1e-12)

  # Longer format amplifies skill advantage
  p_bo5  <- prob_match_sets_exact(0.70, 0.52, first_to_sets = 3L)
  p_bo13 <- prob_match_sets_exact(0.70, 0.52, first_to_sets = 7L)
  expect_gt(p_bo13, p_bo5)
})

test_that("sim_match_sets_vec converges to prob_match_sets_exact", {
  set.seed(42)
  n <- 40000L
  p_h1 <- 0.68
  p_h2 <- 0.53
  p_bull <- 0.54

  # Standard Bo5 (no tiebreak)
  exact_r1 <- prob_match_sets_exact(p_h1, p_h2, first_to_sets = 3L, p_bull_1 = p_bull,
                                    tiebreak_deciding_set = FALSE)
  sim_r1 <- mean(sim_match_sets_vec(rep(p_h1, n), rep(p_h2, n), first_to_sets = 3L,
                                    p_bull_1 = p_bull, tiebreak_deciding_set = FALSE))
  expect_equal(sim_r1, exact_r1, tolerance = 0.01)

  # Tie-break deciding set Bo7
  exact_r3 <- prob_match_sets_exact(p_h1, p_h2, first_to_sets = 4L, p_bull_1 = p_bull,
                                    tiebreak_deciding_set = TRUE, sudden_death_at = 5L)
  sim_r3 <- mean(sim_match_sets_vec(rep(p_h1, n), rep(p_h2, n), first_to_sets = 4L,
                                    p_bull_1 = p_bull, tiebreak_deciding_set = TRUE,
                                    sudden_death_at = 5L))
  expect_equal(sim_r3, exact_r3, tolerance = 0.01)
})
