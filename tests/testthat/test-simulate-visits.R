test_that("fit_visit_profiles and sim_match_visits produce valid 501 match simulations", {
  # Synthetic visits fixture
  set.seed(1)
  n <- 800L
  scores <- sample(c(180L, 140L, 125L, 100L, 85L, 60L, 45L, 26L), n, replace = TRUE,
                   prob = c(0.06, 0.16, 0.08, 0.22, 0.14, 0.16, 0.12, 0.06))
  visits <- tibble::tibble(
    player_key = rep(c("player a", "player b"), each = n / 2L),
    score_before = rep(350L, n),
    turn_score = scores,
    is_checkout_attempt = FALSE,
    is_checkout = FALSE
  )
  ratings <- tibble::tibble(
    player_key = c("player a", "player b"),
    player_name = c("Player A", "Player B"),
    itg_rating = c(100.0, 90.0),
    avg_skill = c(100.0, 90.0),
    scoring_skill = c(104.0, 94.0),
    finishing_cva = c(0.04, -0.02)
  )

  vm <- fit_visit_profiles(visits, ratings, checkout_curve = default_checkout_curve(), prior_visits = 200)
  expect_equal(nrow(vm$profiles), 2L)
  expect_gt(vm$profiles$sim_scoring_mean[1], vm$profiles$sim_scoring_mean[2])

  sim <- sim_match_visits("Player A", "Player B", vm, first_to_sets = 3L, n_sims = 600L, seed = 99L)
  expect_gt(sim$summary$p_win_1, 0.65)
  expect_gt(sim$summary$p_hold_1_visits, 0.55)
  expect_gt(sim$summary$exp_180_total, 1.0)
  expect_equal(sum(sim$scorelines$prob), 1.0, tolerance = 1e-9)
  expect_gt(sim$summary$p1_sim_3da, sim$summary$p2_sim_3da)

  # Expanded Total 180s O/U, Player 180s O/U, and Highest Checkout O/U monotonicity
  s <- sim$summary
  expect_true(s$p_tot_180_o35 >= s$p_tot_180_o45 && s$p_tot_180_o45 >= s$p_tot_180_o55 &&
                s$p_tot_180_o55 >= s$p_tot_180_o65 && s$p_tot_180_o65 >= s$p_tot_180_o75)
  expect_true(s$p_p1_180_o15 >= s$p_p1_180_o25 && s$p_p1_180_o25 >= s$p_p1_180_o35)
  expect_true(s$p_p2_180_o15 >= s$p_p2_180_o25 && s$p_p2_180_o25 >= s$p_p2_180_o35)
  expect_true(s$p_ton_plus_co >= s$p_hco_o1105 && s$p_hco_o1105 >= s$p_hco_o1205 &&
                s$p_hco_o1205 >= s$p_hco_o1305 && s$p_hco_o1305 >= s$p_170_checkout)
  expect_equal(s$p_most_180_1 + s$p_most_180_2 + s$p_most_180_tie, 1.0, tolerance = 1e-9)
  expect_equal(length(sim$sims$p1_180s), 600L)
  expect_equal(length(sim$sims$max_co), 600L)
})
