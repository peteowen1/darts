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
})
