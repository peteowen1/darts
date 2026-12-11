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
                s$p_tot_180_o55 >= s$p_tot_180_o65 && s$p_tot_180_o65 >= s$p_tot_180_o75 &&
                s$p_tot_180_o75 >= s$p_tot_180_o85 && s$p_tot_180_o85 >= s$p_tot_180_o95 &&
                s$p_tot_180_o95 >= s$p_tot_180_o105 && s$p_tot_180_o105 >= s$p_tot_180_o115)
  expect_true(s$p_p1_180_o15 >= s$p_p1_180_o25 && s$p_p1_180_o25 >= s$p_p1_180_o35)
  expect_true(s$p_p2_180_o15 >= s$p_p2_180_o25 && s$p_p2_180_o25 >= s$p_p2_180_o35)
  expect_true(s$p_ton_plus_co >= s$p_hco_o1105 && s$p_hco_o1105 >= s$p_hco_o1205 &&
                s$p_hco_o1205 >= s$p_hco_o1305 && s$p_hco_o1305 >= s$p_170_checkout)
  expect_equal(s$p_most_180_1 + s$p_most_180_2 + s$p_most_180_tie, 1.0, tolerance = 1e-9)
  expect_equal(length(sim$sims$p1_180s), 600L)
  expect_equal(length(sim$sims$legs_tot), 600L)
  expect_equal(length(sim$sims$max_co), 600L)

  # Overdispersed 180s preserve positive per-simulation match-length correlation & variance
  tot_sim_180 <- sim$sims$p1_180s + sim$sims$p2_180s
  expect_gt(stats::cor(tot_sim_180, sim$sims$legs_tot), 0.25)
  expect_gt(stats::var(tot_sim_180), mean(tot_sim_180))
})

test_that("expected_match_legs_dp and predict_most_180s_coupled satisfy exact symmetry and WGP Double-In physics", {
  # Leg-play & Set-play expected legs sanity (including WGP first_to = 2 sets!)
  el_l6 <- expected_match_legs_dp(0.65, 0.65, first_to = 6L, is_sets = FALSE)
  expect_gt(el_l6, 9.0)
  expect_lt(el_l6, 11.0)
  el_s2 <- expected_match_legs_dp(0.65, 0.65, first_to = 2L, is_sets = TRUE)
  el_s3 <- expected_match_legs_dp(0.65, 0.65, first_to = 3L, is_sets = TRUE)
  expect_lt(el_s2, el_s3)

  # Exact antisymmetry under player swap
  p_ab <- predict_most_180s_coupled(0.32, 0.22, eta_skill = 0.25, first_to = 6L, is_sets = FALSE)
  p_ba <- predict_most_180s_coupled(0.22, 0.32, eta_skill = -0.25, first_to = 6L, is_sets = FALSE)
  expect_equal(sum(p_ab[1:3]), 1.0, tolerance = 1e-12)
  expect_equal(unname(p_ab["p_most_180_1"]), unname(p_ba["p_most_180_2"]), tolerance = 1e-10)
  expect_equal(unname(p_ab["p_most_180_tie"]), unname(p_ba["p_most_180_tie"]), tolerance = 1e-10)

  # World Grand Prix Double-In reduces expected 180s -> increases tie probability
  p_501 <- predict_most_180s_coupled(0.28, 0.26, eta_skill = 0.05, first_to = 2L, is_sets = TRUE, double_in = FALSE)
  p_wgp <- predict_most_180s_coupled(0.28, 0.26, eta_skill = 0.05, first_to = 2L, is_sets = TRUE, double_in = TRUE)
  expect_gt(p_wgp["p_most_180_tie"], p_501["p_most_180_tie"])

  # WC 501 Set-Play (wc_sets_mult = 0.72, k_disp = 30, sd_sets_mult = 0.60) preserves symmetry & raises tie cal vs unscaled
  p_wc_ab <- predict_most_180s_coupled(0.30, 0.24, eta_skill = 0.20, first_to = 3L, is_sets = TRUE, double_in = FALSE)
  p_wc_ba <- predict_most_180s_coupled(0.24, 0.30, eta_skill = -0.20, first_to = 3L, is_sets = TRUE, double_in = FALSE)
  p_wc_un <- predict_most_180s_coupled(0.30, 0.24, eta_skill = 0.20, first_to = 3L, is_sets = TRUE, double_in = FALSE,
                                       wc_sets_mult = 1.0, k_disp = 6.5, sd_sets_mult = 1.0)
  expect_equal(sum(p_wc_ab[1:3]), 1.0, tolerance = 1e-12)
  expect_equal(unname(p_wc_ab["p_most_180_1"]), unname(p_wc_ba["p_most_180_2"]), tolerance = 1e-10)
  expect_gt(p_wc_ab["p_most_180_tie"], p_wc_un["p_most_180_tie"])
})
