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
