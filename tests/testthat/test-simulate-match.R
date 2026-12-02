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

test_that("prob_match_live_state matches pre-match exact DP at 0-0, obeys symmetry, and updates on live form", {
  # At (0-0 sets, 0-0 legs), 50/50 bull-off average MUST equal prob_match_integrated() to 1e-10!
  p_pre_sets <- prob_match_integrated(eta_skill = 0.25, b0 = 0.50, match_form_sd = 0.35,
                                      format = "sets", first_to = 4L, p_bull_1 = 0.5,
                                      tiebreak_deciding_set = TRUE)
  p_l1 <- prob_match_live_state(0.25, b0 = 0.50, format = "sets", first_to = 4L,
                                sets_1 = 0L, sets_2 = 0L, legs_1 = 0L, legs_2 = 0L,
                                p1_serves_leg = TRUE, match_form_sd = 0.35, tiebreak_deciding_set = TRUE)
  p_l2 <- prob_match_live_state(0.25, b0 = 0.50, format = "sets", first_to = 4L,
                                sets_1 = 0L, sets_2 = 0L, legs_1 = 0L, legs_2 = 0L,
                                p1_serves_leg = FALSE, match_form_sd = 0.35, tiebreak_deciding_set = TRUE)
  expect_equal(0.5 * p_l1 + 0.5 * p_l2, p_pre_sets, tolerance = 1e-10)

  # Same exact identity for leg-play (Bo11)
  p_pre_legs <- prob_match_integrated(eta_skill = -0.15, b0 = 0.50, match_form_sd = 0.25,
                                      format = "legs", first_to = 6L, p_bull_1 = 0.5)
  pl_a <- prob_match_live_state(-0.15, b0 = 0.50, format = "legs", first_to = 6L,
                                legs_1 = 0L, legs_2 = 0L, p1_serves_leg = TRUE, match_form_sd = 0.25)
  pl_b <- prob_match_live_state(-0.15, b0 = 0.50, format = "legs", first_to = 6L,
                                legs_1 = 0L, legs_2 = 0L, p1_serves_leg = FALSE, match_form_sd = 0.25)
  expect_equal(0.5 * pl_a + 0.5 * pl_b, p_pre_legs, tolerance = 1e-10)

  # Mid-match symmetry: swapping players, sets, legs, and server sums to 1.0
  p_mid_1 <- prob_match_live_state(0.20, b0 = 0.50, format = "sets", first_to = 4L,
                                   sets_1 = 2L, sets_2 = 1L, legs_1 = 2L, legs_2 = 1L,
                                   p1_serves_leg = TRUE, p1_serves_next_set = FALSE, match_form_sd = 0.30)
  p_mid_2 <- prob_match_live_state(-0.20, b0 = 0.50, format = "sets", first_to = 4L,
                                   sets_1 = 1L, sets_2 = 2L, legs_1 = 1L, legs_2 = 2L,
                                   p1_serves_leg = FALSE, p1_serves_next_set = TRUE, match_form_sd = 0.30)
  expect_equal(p_mid_1 + p_mid_2, 1.0, tolerance = 1e-10)

  # Deciding-set tiebreak sudden-death (3-3 sets, 5-5 legs in Bo7) equals exact sudden-death bull prob
  p_sd <- prob_match_live_state(0.0, b0 = 0.50, format = "sets", first_to = 4L,
                                sets_1 = 3L, sets_2 = 3L, legs_1 = 5L, legs_2 = 5L,
                                p1_serves_leg = TRUE, match_form_sd = 0.0, tiebreak_deciding_set = TRUE)
  expect_equal(p_sd, 0.5, tolerance = 1e-10)

  # Bayesian in-match 3DA surge increases live win probability strictly
  p_base  <- prob_match_live_state(0.0, b0 = 0.50, format = "sets", first_to = 4L,
                                   sets_1 = 1L, sets_2 = 1L, legs_1 = 0L, legs_2 = 0L,
                                   p1_serves_leg = TRUE, match_form_sd = 0.40)
  p_surge <- prob_match_live_state(0.0, b0 = 0.50, format = "sets", first_to = 4L,
                                   sets_1 = 1L, sets_2 = 1L, legs_1 = 0L, legs_2 = 0L,
                                   p1_serves_leg = TRUE, match_form_sd = 0.40,
                                   live_3da_diff = 8.0, legs_played = 8L)
  expect_gt(p_surge, p_base + 0.05)
})
