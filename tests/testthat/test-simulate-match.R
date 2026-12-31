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

test_that("prob_set_scorelines_exact matches prob_match_sets_exact, conserves probability, and matches MC", {
  # Exact marginal match-win identity & sum-to-1 across standard and tiebreak formats
  for (cfg in list(
    list(S = 2L, tb = FALSE),
    list(S = 3L, tb = FALSE),
    list(S = 4L, tb = TRUE),
    list(S = 5L, tb = TRUE),
    list(S = 7L, tb = TRUE)
  )) {
    mat <- prob_set_scorelines_exact(
      p_hold_1 = c(0.60, 0.72),
      p_hold_2 = c(0.60, 0.54),
      first_to_sets = cfg$S,
      first_to_legs = 3L,
      p_bull_1 = c(0.50, 0.55),
      tiebreak_deciding_set = cfg$tb
    )
    expect_equal(nrow(mat), 2L)
    expect_equal(ncol(mat), 2L * cfg$S)
    expect_equal(rowSums(mat), c(1, 1), tolerance = 1e-12)

    p_win_marg <- rowSums(mat[, seq_len(cfg$S), drop = FALSE])
    p_win_ref  <- prob_match_sets_exact(
      c(0.60, 0.72), c(0.60, 0.54),
      first_to_sets = cfg$S, first_to_legs = 3L,
      p_bull_1 = c(0.50, 0.55), tiebreak_deciding_set = cfg$tb
    )
    expect_equal(p_win_marg, p_win_ref, tolerance = 1e-12)
    # Symmetric equal players with 50/50 bull-off: S-l == l-S
    expect_equal(unname(mat[1L, seq_len(cfg$S)]), unname(mat[1L, cfg$S + seq_len(cfg$S)]), tolerance = 1e-12)
  }

  # Monte Carlo convergence across all 6 Bo5 scorelines
  set.seed(101)
  n <- 40000L
  p_h1 <- 0.69; p_h2 <- 0.55; pb <- 0.53
  exact_bo5 <- prob_set_scorelines_exact(p_h1, p_h2, first_to_sets = 3L, p_bull_1 = pb, tiebreak_deciding_set = FALSE)[1L, ]
  sim_bo5 <- sim_match_sets_vec(rep(p_h1, n), rep(p_h2, n), first_to_sets = 3L, p_bull_1 = pb,
                                tiebreak_deciding_set = FALSE, return_scores = TRUE)
  sim_keys <- paste0(sim_bo5$sets_1, "-", sim_bo5$sets_2)
  emp_p <- vapply(names(exact_bo5), function(k) mean(sim_keys == k), numeric(1))
  expect_lt(max(abs(unname(emp_p) - unname(exact_bo5))), 0.01)
})

test_that("prob_set_scorelines_integrated obeys player-swap symmetry and match_form_sd sweep physics", {
  p_pos <- prob_set_scorelines_integrated(eta_skill =  0.22, b0 = 0.504, match_form_sd = 0.40, first_to_sets = 4L, tiebreak_deciding_set = TRUE)
  p_neg <- prob_set_scorelines_integrated(eta_skill = -0.22, b0 = 0.504, match_form_sd = 0.40, first_to_sets = 4L, tiebreak_deciding_set = TRUE)
  expect_equal(sum(p_pos), 1.0, tolerance = 1e-12)
  expect_equal(unname(p_pos[1:4]), unname(p_neg[5:8]), tolerance = 1e-12)
  expect_equal(unname(p_pos[5:8]), unname(p_neg[1:4]), tolerance = 1e-12)

  # Higher match-day form variance increases 3-0 / 0-3 sweep mass and decreases 3-2 / 2-3 decider mass
  p_iid  <- prob_set_scorelines_integrated(eta_skill = 0.15, b0 = 0.504, match_form_sd = 0.00, first_to_sets = 3L, tiebreak_deciding_set = FALSE)
  p_form <- prob_set_scorelines_integrated(eta_skill = 0.15, b0 = 0.504, match_form_sd = 0.40, first_to_sets = 3L, tiebreak_deciding_set = FALSE)
  expect_gt(p_form[["3-0"]] + p_form[["0-3"]], p_iid[["3-0"]] + p_iid[["0-3"]])
  expect_lt(p_form[["3-2"]] + p_form[["2-3"]], p_iid[["3-2"]] + p_iid[["2-3"]])

  # Explicit known bull-off override p_bull_1 obeys swap symmetry and increases odd-set-count P1 win mass
  pb1 <- prob_set_scorelines_integrated(eta_skill =  0.18, b0 = 0.60, match_form_sd = 0.35, first_to_sets = 3L, p_bull_1 = 1.0)
  pb0 <- prob_set_scorelines_integrated(eta_skill = -0.18, b0 = 0.60, match_form_sd = 0.35, first_to_sets = 3L, p_bull_1 = 0.0)
  expect_equal(sum(pb1), 1.0, tolerance = 1e-12)
  expect_equal(unname(pb1[1:3]), unname(pb0[4:6]), tolerance = 1e-12)
  expect_equal(unname(pb1[4:6]), unname(pb0[1:3]), tolerance = 1e-12)
  pb_eq1 <- prob_set_scorelines_integrated(eta_skill = 0.0, b0 = 0.60, match_form_sd = 0.30, first_to_sets = 3L, p_bull_1 = 1.0)
  pb_eq0 <- prob_set_scorelines_integrated(eta_skill = 0.0, b0 = 0.60, match_form_sd = 0.30, first_to_sets = 3L, p_bull_1 = 0.0)
  expect_gt(pb_eq1[["3-2"]], pb_eq0[["3-2"]])
  expect_gt(pb_eq1[["3-0"]], pb_eq0[["3-0"]])
})

test_that("prob_leg_scorelines_exact and prob_leg_scorelines_integrated match exact win probs, symmetry, and throw-first parity", {
  # Exact marginal match-win identity & sum-to-1 across short & long leg-play formats
  for (L in c(6L, 10L, 16L)) {
    mat <- prob_leg_scorelines_exact(
      p_hold_1 = c(0.62, 0.72),
      p_hold_2 = c(0.62, 0.54),
      first_to_legs = L,
      p_bull_1 = c(0.50, 0.56)
    )
    expect_equal(nrow(mat), 2L)
    expect_equal(ncol(mat), 2L * L)
    expect_equal(rowSums(mat), c(1, 1), tolerance = 1e-12)
    expect_true(all(mat >= 0))

    p_win_marg <- rowSums(mat[, seq_len(L), drop = FALSE])
    p_win_ref  <- prob_match_legs_exact(
      c(0.62, 0.72), c(0.62, 0.54),
      first_to_legs = L, p_bull_1 = c(0.50, 0.56)
    )
    expect_equal(p_win_marg, p_win_ref, tolerance = 1e-12)
    # Equal players with 50/50 bull-off: L-k == k-L
    expect_equal(unname(mat[1L, seq_len(L)]), unname(mat[1L, L + seq_len(L)]), tolerance = 1e-12)
  }

  # Known throw-first parity on equal players (Bo11, first to 6):
  # When P1 throws first, holding every throw yields 6-5 (odd total legs) vs 5-6 requiring breaks;
  # P(6-5 | p_bull_1=1) > P(5-6 | p_bull_1=1) and P(6-4 | p_bull_1=1) < P(6-4 | p_bull_1=0)
  m_p1 <- prob_leg_scorelines_exact(0.66, 0.66, first_to_legs = 6L, p_bull_1 = 1.0)[1L, ]
  m_p2 <- prob_leg_scorelines_exact(0.66, 0.66, first_to_legs = 6L, p_bull_1 = 0.0)[1L, ]
  expect_gt(m_p1[["6-5"]], m_p1[["5-6"]])
  expect_gt(m_p1[["6-5"]], m_p2[["6-5"]])
  expect_gt(m_p2[["6-4"]], m_p1[["6-4"]])
  expect_equal(unname(m_p1[1:6]), unname(m_p2[7:12]), tolerance = 1e-12)

  # Integrated GH leg-play scorelines: symmetry, epistemic-aware default match_form_sd = 0.15, p_bull_1 override
  pl_pos <- prob_leg_scorelines_integrated(eta_skill =  0.22, b0 = 0.60, first_to_legs = 6L)
  pl_neg <- prob_leg_scorelines_integrated(eta_skill = -0.22, b0 = 0.60, first_to_legs = 6L)
  expect_equal(sum(pl_pos), 1.0, tolerance = 1e-12)
  expect_equal(unname(pl_pos[1:6]), unname(pl_neg[7:12]), tolerance = 1e-12)
  expect_equal(unname(pl_pos[7:12]), unname(pl_neg[1:6]), tolerance = 1e-12)

  # Higher match_form_sd increases blowout mass (6-0 / 0-6) and decreases decider mass (6-5 / 5-6)
  pl_00 <- prob_leg_scorelines_integrated(eta_skill = 0.10, b0 = 0.60, match_form_sd = 0.00, first_to_legs = 6L)
  pl_35 <- prob_leg_scorelines_integrated(eta_skill = 0.10, b0 = 0.60, match_form_sd = 0.35, first_to_legs = 6L)
  expect_gt(pl_35[["6-0"]] + pl_35[["0-6"]], pl_00[["6-0"]] + pl_00[["0-6"]])
  expect_lt(pl_35[["6-5"]] + pl_35[["5-6"]], pl_00[["6-5"]] + pl_00[["5-6"]])

  # Known p_bull_1 override in integrated leg-play scorelines
  pl_b1 <- prob_leg_scorelines_integrated(eta_skill =  0.15, b0 = 0.60, match_form_sd = 0.15, first_to_legs = 6L, p_bull_1 = 1.0)
  pl_b0 <- prob_leg_scorelines_integrated(eta_skill = -0.15, b0 = 0.60, match_form_sd = 0.15, first_to_legs = 6L, p_bull_1 = 0.0)
  expect_equal(unname(pl_b1[1:6]), unname(pl_b0[7:12]), tolerance = 1e-12)
  expect_equal(unname(pl_b1[7:12]), unname(pl_b0[1:6]), tolerance = 1e-12)
})
