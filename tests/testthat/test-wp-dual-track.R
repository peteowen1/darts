test_that("default_leg_dp_engine and get_player_leg_dp preserve valid PMFs and skill monotonicity", {
  eng <- default_leg_dp_engine(max_visits = 20L, build_skill_grid = TRUE)
  expect_s3_class(eng, "darts_leg_dp_engine")
  expect_true(eng$p_hold_tour > 0.55 && eng$p_hold_tour < 0.70)
  expect_equal(rowSums(eng$D_tour[2:501, ]), rep(1.0, 500L), tolerance = 1e-12)
  expect_equal(eng$S_tour[2:501, 1L], rep(1.0, 500L), tolerance = 1e-12)

  # Bilinear interpolation produces exact valid PMFs
  dp_hi <- get_player_leg_dp(eng, scoring_mean = 109.5, co_logit_shift = 0.25)
  dp_lo <- get_player_leg_dp(eng, scoring_mean = 84.5, co_logit_shift = -0.25)
  expect_equal(rowSums(dp_hi$D[2:501, ]), rep(1.0, 500L), tolerance = 1e-12)
  expect_equal(rowSums(dp_lo$D[2:501, ]), rep(1.0, 500L), tolerance = 1e-12)

  # Stronger scorer/finisher has higher hold probability against tour average
  p_hi <- prob_leg_live(501L, 501L, TRUE, engine = eng, p1_dp = dp_hi)
  p_lo <- prob_leg_live(501L, 501L, TRUE, engine = eng, p1_dp = dp_lo)
  expect_gt(p_hi, eng$p_hold_tour)
  expect_lt(p_lo, eng$p_hold_tour)
})

test_that("prob_leg_live obeys exact terminal, symmetry, monotonicity, and anchor continuity invariants", {
  eng <- default_leg_dp_engine(max_visits = 20L, build_skill_grid = TRUE)

  # Terminal states
  expect_equal(prob_leg_live(0L, 40L, FALSE, engine = eng), 1.0)
  expect_equal(prob_leg_live(40L, 0L, TRUE, engine = eng), 0.0)

  # Exact orientation symmetry for Track A (neutral)
  r1s <- c(501L, 321L, 170L, 121L, 40L, 32L)
  r2s <- c(501L, 401L, 40L, 169L, 40L, 100L)
  p_ab <- prob_leg_live(r1s, r2s, rep(TRUE, length(r1s)), engine = eng)
  p_ba <- prob_leg_live(r2s, r1s, rep(FALSE, length(r1s)), engine = eng)
  expect_equal(p_ab + p_ba, rep(1.0, length(r1s)), tolerance = 1e-12)

  # Exact orientation symmetry for Track B (asymmetric players + target anchor)
  p_b1 <- prob_leg_live(r1s, r2s, rep(TRUE, length(r1s)), engine = eng,
                        p1_scoring = 108.0, p2_scoring = 88.0,
                        p1_co_shift = 0.25, p2_co_shift = -0.15,
                        p1_started_leg = rep(TRUE, length(r1s)),
                        target_p_leg_start = 0.78)
  p_b2 <- prob_leg_live(r2s, r1s, rep(FALSE, length(r1s)), engine = eng,
                        p1_scoring = 88.0, p2_scoring = 108.0,
                        p1_co_shift = -0.15, p2_co_shift = 0.25,
                        p1_started_leg = rep(FALSE, length(r1s)),
                        target_p_leg_start = 0.22)
  expect_equal(p_b1 + p_b2, rep(1.0, length(r1s)), tolerance = 1e-12)

  # Exact (501, 501) match-DP continuity anchor
  expect_equal(p_b1[1L], 0.78, tolerance = 1e-12)

  # Monotonicity in remaining score
  expect_gt(prob_leg_live(40L, 170L, TRUE, engine = eng),
            prob_leg_live(170L, 170L, TRUE, engine = eng))
  expect_gt(prob_leg_live(170L, 300L, TRUE, engine = eng),
            prob_leg_live(170L, 40L, TRUE, engine = eng))
})

test_that("prob_match_wp_dual enforces opening symmetry, player-blindness, and zero leg-boundary jump", {
  eng <- default_leg_dp_engine(max_visits = 20L, build_skill_grid = TRUE)

  # 1. Exact opening pre-bull symmetry == 0.500000 for BOTH legs and sets (with/without tiebreak)
  open_legs <- prob_match_wp_dual(
    rem_1 = 501L, rem_2 = 501L, format = "legs", first_to = 6L, pre_bull = TRUE,
    engine = eng, eta_skill = 0.65, match_form_sd = 0.35, p_bull_1 = 0.54,
    p1_scoring = 110.0, p2_scoring = 86.0
  )
  expect_equal(open_legs$wp_neutral, 0.5, tolerance = 1e-12)
  expect_equal(open_legs$leg_wp_neutral, 0.5, tolerance = 1e-12)
  expect_gt(open_legs$wp_full, 0.70)

  open_sets <- prob_match_wp_dual(
    rem_1 = 501L, rem_2 = 501L, format = "sets", first_to = 5L, first_to_legs = 3L,
    tiebreak_deciding_set = TRUE, pre_bull = TRUE,
    engine = eng, eta_skill = -0.45, match_form_sd = 0.30, p_bull_1 = 0.47
  )
  expect_equal(open_sets$wp_neutral, 0.5, tolerance = 1e-12)
  expect_lt(open_sets$wp_full, 0.30)

  # 2. Track A wp_neutral is 100% player-blind (identical regardless of player skill)
  mid_a <- prob_match_wp_dual(
    rem_1 = 121L, rem_2 = 64L, p1_throws_next = TRUE, p1_started_leg = TRUE,
    format = "legs", first_to = 6L, legs_1 = 3L, legs_2 = 2L,
    engine = eng, eta_skill = 0.90, p1_scoring = 112.0, p2_scoring = 82.0
  )
  mid_b <- prob_match_wp_dual(
    rem_1 = 121L, rem_2 = 64L, p1_throws_next = TRUE, p1_started_leg = TRUE,
    format = "legs", first_to = 6L, legs_1 = 3L, legs_2 = 2L,
    engine = eng, eta_skill = -0.90, p1_scoring = 82.0, p2_scoring = 112.0
  )
  expect_equal(mid_a$wp_neutral, mid_b$wp_neutral, tolerance = 1e-15)
  expect_equal(mid_a$leg_wp_neutral, mid_b$leg_wp_neutral, tolerance = 1e-15)
  expect_gt(mid_a$wp_full, mid_b$wp_full)

  # 3. Exact player-swap symmetry mid-match for both legs and sets
  s1 <- prob_match_wp_dual(
    rem_1 = 85L, rem_2 = 140L, p1_throws_next = TRUE, p1_started_leg = FALSE,
    format = "sets", first_to = 4L, sets_1 = 2L, sets_2 = 1L, legs_1 = 1L, legs_2 = 2L,
    p1_serves_next_set = TRUE, engine = eng,
    eta_skill = 0.35, match_form_sd = 0.30, p1_scoring = 104.0, p2_scoring = 92.0
  )
  s2 <- prob_match_wp_dual(
    rem_1 = 140L, rem_2 = 85L, p1_throws_next = FALSE, p1_started_leg = TRUE,
    format = "sets", first_to = 4L, sets_1 = 1L, sets_2 = 2L, legs_1 = 2L, legs_2 = 1L,
    p1_serves_next_set = FALSE, engine = eng,
    eta_skill = -0.35, match_form_sd = 0.30, p1_scoring = 92.0, p2_scoring = 104.0
  )
  expect_equal(s1$wp_neutral + s2$wp_neutral, 1.0, tolerance = 1e-12)
  expect_equal(s1$wp_full + s2$wp_full, 1.0, tolerance = 1e-12)

  # 4. Exact zero-jump leg-boundary continuity (end of leg k == start of leg k+1)
  end_leg_k <- prob_match_wp_dual(
    rem_1 = 0L, rem_2 = 40L, p1_throws_next = FALSE, p1_started_leg = TRUE,
    format = "legs", first_to = 6L, legs_1 = 2L, legs_2 = 3L,
    engine = eng, eta_skill = 0.35, match_form_sd = 0.35,
    p1_scoring = 105.0, p2_scoring = 93.0
  )
  start_leg_k1 <- prob_match_wp_dual(
    rem_1 = 501L, rem_2 = 501L, p1_throws_next = FALSE, p1_started_leg = FALSE,
    format = "legs", first_to = 6L, legs_1 = 3L, legs_2 = 3L,
    engine = eng, eta_skill = 0.35, match_form_sd = 0.35,
    p1_scoring = 105.0, p2_scoring = 93.0
  )
  expect_equal(end_leg_k$wp_neutral, start_leg_k1$wp_neutral, tolerance = 1e-12)
  expect_equal(end_leg_k$wp_full, start_leg_k1$wp_full, tolerance = 1e-12)
})

test_that("add_wp_dual_track restores DartConnect turn order and preserves exact zero-sum telescoping WPA", {
  eng <- default_leg_dp_engine(max_visits = 20L, build_skill_grid = TRUE)

  # Construct a synthetic 3-leg Bo3 (first_to = 2) match where:
  # Leg 1: home starts and wins (home 1-0)
  # Leg 2: away starts and wins (1-1) -- intentionally stored home-before-away like DartConnect!
  # Leg 3: home starts and loses (away breaks, 1-2)
  visits <- tibble::tibble(
    match_id = "m1",
    leg_index = c(rep(1L, 7L), rep(2L, 7L), rep(3L, 8L)),
    set_index = 1L,
    turn_index = c(1L, 1L, 2L, 2L, 3L, 3L, 4L,
                   1L, 1L, 2L, 2L, 3L, 3L, 4L,
                   1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L),
    side = c("home", "away", "home", "away", "home", "away", "home",
             "home", "away", "home", "away", "home", "away", "away",
             "home", "away", "home", "away", "home", "away", "home", "away"),
    player_key = ifelse(side == "home", "alpha", "beta"),
    player_name = ifelse(side == "home", "Alpha", "Beta"),
    is_starter = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE,
                   FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE,
                   TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
    score_before = c(501L, 501L, 321L, 401L, 181L, 301L, 41L,
                     501L, 501L, 401L, 321L, 301L, 181L, 41L,
                     501L, 501L, 401L, 321L, 301L, 181L, 201L, 41L),
    turn_score   = c(180L, 100L, 140L, 100L, 140L, 100L, 41L,
                     100L, 180L, 100L, 140L, 100L, 140L, 41L,
                     100L, 180L, 100L, 140L, 100L, 140L, 100L, 41L),
    score_after  = c(321L, 401L, 181L, 301L, 41L, 201L, 0L,
                     401L, 321L, 301L, 181L, 201L, 41L, 0L,
                     401L, 321L, 301L, 181L, 201L, 41L, 101L, 0L),
    is_checkout  = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE,
                     FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE,
                     FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )

  pm <- tibble::tibble(
    match_id = "m1",
    eta_skill = 0.40,
    match_form_sd = 0.30,
    b0 = eng$b0_tour,
    p_bull_1 = 0.52,
    p1_scoring = 105.0,
    p2_scoring = 92.0,
    p1_co_shift = 0.15,
    p2_co_shift = -0.10
  )

  scored <- add_wp_dual_track(visits, engine = eng, pre_match = pm)

  # Leg 2 row 1 must be away (the starter!) after chronological reordering
  leg2 <- scored[leg_index == 2L]
  expect_equal(leg2$side[1L], "away")
  expect_true(leg2$is_starter[1L])

  # Exact opening symmetry
  expect_equal(unique(scored$wp_neutral_open), 0.5, tolerance = 1e-15)

  # Exact zero-sum conservation on every single visit
  expect_equal(max(abs(scored$wpa_neutral_p1 + scored$wpa_neutral_p2)), 0.0, tolerance = 1e-15)
  expect_equal(max(abs(scored$wpa_full_p1 + scored$wpa_full_p2)), 0.0, tolerance = 1e-15)

  # Exact visit-to-visit AND leg-boundary continuity
  n_r <- nrow(scored)
  expect_equal(scored$wp_neutral_before[2:n_r], scored$wp_neutral_after[1:(n_r - 1L)], tolerance = 1e-12)
  expect_equal(scored$wp_full_before[2:n_r], scored$wp_full_after[1:(n_r - 1L)], tolerance = 1e-12)

  # Exact terminal match outcome (away won 2-1 -> p1_won_match == 0)
  expect_equal(scored$wp_neutral_after[n_r], 0.0, tolerance = 1e-12)
  expect_equal(scored$wp_full_after[n_r], 0.0, tolerance = 1e-12)

  # Exact full-match telescoping conservation: wp_first_before + sum(wpa_p1) == outcome
  expect_equal(scored$wp_neutral_before[1L] + sum(scored$wpa_neutral_p1), 0.0, tolerance = 1e-12)
  expect_equal(scored$wp_full_before[1L] + sum(scored$wpa_full_p1), 0.0, tolerance = 1e-12)
})
