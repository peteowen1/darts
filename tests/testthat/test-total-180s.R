test_that("dp_match_legs_dist sums to 1 and matches expected_match_legs_dp across formats", {
  # Leg play (first to 6)
  ld_leg <- dp_match_legs_dist(0.66, 0.58, first_to = 6L, is_sets = FALSE)
  expect_equal(sum(ld_leg$prob), 1.0, tolerance = 1e-12)
  expect_true(all(ld_leg$prob >= 0))
  expect_equal(sum(ld_leg$legs * ld_leg$prob),
               expected_match_legs_dp(0.66, 0.58, first_to = 6L, is_sets = FALSE),
               tolerance = 1e-10)

  # Set play WC R1 (first to 3 sets of first to 3 legs)
  ld_wc <- dp_match_legs_dist(0.64, 0.60, first_to = 3L, is_sets = TRUE, first_to_legs = 3L)
  expect_equal(sum(ld_wc$prob), 1.0, tolerance = 1e-12)
  expect_equal(sum(ld_wc$legs * ld_wc$prob),
               expected_match_legs_dp(0.64, 0.60, first_to = 3L, is_sets = TRUE, first_to_legs = 3L),
               tolerance = 1e-10)
  # Impossible leg counts (< 9 in Bo5 sets of Bo5 legs) must have zero probability
  expect_equal(sum(ld_wc$prob[ld_wc$legs < 9L]), 0.0, tolerance = 1e-15)

  # Set play World Masters (first to 4 sets of first to 2 legs)
  ld_wm <- dp_match_legs_dist(0.62, 0.62, first_to = 4L, is_sets = TRUE, first_to_legs = 2L)
  expect_equal(sum(ld_wm$prob), 1.0, tolerance = 1e-12)
  expect_equal(sum(ld_wm$legs * ld_wm$prob),
               expected_match_legs_dp(0.62, 0.62, first_to = 4L, is_sets = TRUE, first_to_legs = 2L),
               tolerance = 1e-10)
})

test_that("predict_total_180s_dp_nb_gh satisfies format defaults, monotonicity, and symmetry", {
  # Format defaults check: SET_PLAY, LEG_PLAY, WGP_DIDO
  p_set <- predict_total_180s_dp_nb_gh(0.24, 0.32, eta_skill = 0.25, first_to = 3L, is_sets = TRUE, double_in = FALSE)
  p_leg <- predict_total_180s_dp_nb_gh(0.24, 0.32, eta_skill = 0.25, first_to = 6L, is_sets = FALSE, double_in = FALSE)
  p_wgp <- predict_total_180s_dp_nb_gh(0.24, 0.32, eta_skill = 0.25, first_to = 3L, is_sets = TRUE, double_in = TRUE)

  expect_equal(p_set$format, "SET_PLAY")
  expect_equal(p_set$stage_m, 1.00)
  expect_equal(p_set$k_disp, 30.0)
  expect_equal(p_set$model_version, "dp_nb_gh_v29")

  expect_equal(p_leg$format, "LEG_PLAY")
  expect_equal(p_leg$stage_m, 1.00)
  expect_equal(p_leg$k_disp, 8.0)

  expect_equal(p_wgp$format, "WGP_DIDO")
  expect_equal(p_wgp$stage_m, 0.733)
  expect_equal(p_wgp$k_disp, 30.0)

  # Marginalized leg distributions sum to 1
  expect_equal(sum(p_set$legs_dist$prob), 1.0, tolerance = 1e-12)
  expect_equal(sum(p_leg$legs_dist$prob), 1.0, tolerance = 1e-12)
  expect_equal(sum(p_wgp$legs_dist$prob), 1.0, tolerance = 1e-12)

  # Double-In reduces expected 180s relative to 501 set-play
  expect_lt(p_wgp$exp_180_total, p_set$exp_180_total)

  # Strict non-increasing monotonicity of p_over across 3.5..11.5
  expect_true(all(diff(p_set$p_over) <= 1e-12))
  expect_true(all(diff(p_leg$p_over) <= 1e-12))
  expect_true(all(diff(p_wgp$p_over) <= 1e-12))
  expect_true(all(p_set$p_over > 0 & p_set$p_over < 1))

  # Exact symmetry under player swap
  p_swap <- predict_total_180s_dp_nb_gh(0.32, 0.24, eta_skill = -0.25, first_to = 3L, is_sets = TRUE, double_in = FALSE)
  expect_equal(p_set$exp_180_total, p_swap$exp_180_total, tolerance = 1e-10)
  expect_equal(p_set$exp_180_p1, p_swap$exp_180_p2, tolerance = 1e-10)
  expect_equal(p_set$p_over, p_swap$p_over, tolerance = 1e-10)
})

test_that("compute_pbp_180_rates_2h, enrich_r1_props_total_180s, and export_itg_parquets wire cleanly", {
  pbp_syn <- tibble::tibble(
    player_key = c("alpha", "alpha", "beta", "alpha"),
    match_date = as.Date(c("2026-09-01", "2026-11-15", "2026-11-10", "2026-12-20")),
    legs_played = c(10L, 12L, 15L, 20L),
    n_180 = c(3L, 5L, 2L, 15L),
    pbp_3da = c(96.0, 99.0, 89.0, 108.0)
  )
  ratings_syn <- tibble::tibble(
    player_key = c("alpha", "beta", "gamma"),
    player_name = c("Alpha", "Beta", "Gamma"),
    itg_rating = c(97.0, 89.0, 83.0),
    avg_skill = c(97.0, 89.0, 83.0),
    bt_theta = c(0.8, 0.0, -0.4),
    finishing_cva = c(0.01, 0.0, -0.01),
    stage_delta = c(0.0, 0.0, 0.0),
    major_exp = c(2.0, 1.0, 0.0),
    vol_sd_3da = c(5.8, 5.8, 5.8)
  )

  # Strict causality: match on 2026-12-20 excluded when as_of_date = 2026-12-01
  r_pre <- compute_pbp_180_rates_2h(pbp_syn, ratings = ratings_syn, as_of_date = as.Date("2026-12-01"))
  r_post <- compute_pbp_180_rates_2h(pbp_syn, ratings = ratings_syn, as_of_date = as.Date("2026-12-25"))
  expect_lt(r_pre$pbp_wl_f[r_pre$player_key == "alpha"], r_post$pbp_wl_f[r_post$player_key == "alpha"])
  expect_equal(r_pre$pbp_wl_f[r_pre$player_key == "gamma"], 0.0)
  expect_gt(r_pre$rate_180_per_leg[r_pre$player_key == "alpha"], r_pre$rate_180_per_leg[r_pre$player_key == "beta"])

  # Export wiring via export_itg_parquets auto-enriches r1_props when match_pbp is supplied
  tmp <- tempfile("itg_180s_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  r1_in <- tibble::tibble(
    r1_match = 1L,
    p1_key = "alpha", p2_key = "beta",
    player1 = "Alpha", player2 = "Beta",
    exp_180_p1 = 2.0, exp_180_p2 = 1.5, exp_180_total = 3.5
  )
  written <- export_itg_parquets(
    ratings = ratings_syn,
    wc_sim = list(summary = ratings_syn, r1_matchups = r1_in),
    out_dir = tmp,
    r1_props = r1_in,
    match_pbp = pbp_syn,
    leg_model = fit_leg_model()
  )
  prp_out <- arrow::read_parquet(file.path(tmp, "wc2027_r1_props.parquet"))
  expect_equal(prp_out$total_180s_model_version, "dp_nb_gh_v29")
  expect_equal(prp_out$model_180s_version, "m37c_player_vol_disp_opp_x_3da")
  expect_equal(prp_out$engine, "m37c_player_vol_disp_opp_x_3da")
  req_cols <- c(
    "exp_180_total", "r_tot_180", "p1_180_rate_per_leg", "p2_180_rate_per_leg",
    "p1_pbp_wl_f", "p2_pbp_wl_f", "p1_pbp_wl_h3", "p2_pbp_wl_h3",
    "total_180s_model_version", "model_180s_version", "engine",
    "p_most_180_1", "p_most_180_tie", "p_most_180_2",
    "p_tot_180_o35", "p_tot_180_o45", "p_tot_180_o55", "p_tot_180_o65",
    "p_tot_180_o75", "p_tot_180_o85", "p_tot_180_o95", "p_tot_180_o105", "p_tot_180_o115"
  )
  expect_true(all(req_cols %in% names(prp_out)))
  p_vec <- as.numeric(prp_out[1, paste0("p_tot_180_o", c(35, 45, 55, 65, 75, 85, 95, 105, 115))])
  expect_true(all(diff(p_vec) <= 1e-12))
  expect_equal(prp_out$p_most_180_1[1] + prp_out$p_most_180_tie[1] + prp_out$p_most_180_2[1], 1.0, tolerance = 1e-12)
})

test_that("predict_180s_h3_matchup satisfies exact symmetry, valid simplex, monotonicity, and zero NaNs on unseen players", {
  p_a <- list(
    avg_skill = 101.5, avg_90d = 103.2, avg_365d = 100.4, vol_sd_3da = 5.4,
    wl_60 = 120, w180_60 = 46, wl_120 = 210, w180_120 = 78,
    wl_240 = 340, w180_240 = 122, wl_365 = 420, w180_365 = 150,
    wl_stg = 80, w180_stg = 30, wl_flr = 340, w180_flr = 120,
    wsv_365 = 1200, w140_365 = 240, w17x_365 = 28, wt19_365 = 92,
    f9_avg = 109.2, scoring_sd = 37.5, cva_eb_365 = 0.025, darts_won_avg = 14.3
  )
  p_b <- list(
    avg_skill = 92.8, avg_90d = 91.5, avg_365d = 93.4, vol_sd_3da = 6.3,
    wl_60 = 80, w180_60 = 18, wl_120 = 150, w180_120 = 35,
    wl_240 = 240, w180_240 = 56, wl_365 = 300, w180_365 = 70,
    wl_stg = 25, w180_stg = 6, wl_flr = 275, w180_flr = 64,
    wsv_365 = 850, w140_365 = 140, w17x_365 = 10, wt19_365 = 78,
    f9_avg = 97.4, scoring_sd = 34.1, cva_eb_365 = -0.012, darts_won_avg = 15.8
  )

  # Exact symmetry in both leg-play and set-play
  for (is_s in c(FALSE, TRUE)) {
    ft <- if (is_s) 3L else 6L
    ab <- predict_180s_h3_matchup(p_a, p_b, eta_skill = 0.65, first_to = ft, is_sets = is_s, is_stage = 1L)
    ba <- predict_180s_h3_matchup(p_b, p_a, eta_skill = -0.65, first_to = ft, is_sets = is_s, is_stage = 1L)

    expect_equal(ab$exp_180_total, ba$exp_180_total, tolerance = 1e-12)
    expect_equal(ab$exp_180_p1, ba$exp_180_p2, tolerance = 1e-12)
    expect_equal(ab$exp_180_p2, ba$exp_180_p1, tolerance = 1e-12)
    expect_equal(ab$r_tot, ba$r_tot, tolerance = 1e-12)
    expect_equal(ab$p_over, ba$p_over, tolerance = 1e-12)

    expect_equal(ab$p_most_180_1, ba$p_most_180_2, tolerance = 1e-12)
    expect_equal(ab$p_most_180_2, ba$p_most_180_1, tolerance = 1e-12)
    expect_equal(ab$p_most_180_tie, ba$p_most_180_tie, tolerance = 1e-12)

    # Strict simplex and monotonic O/U tail probabilities
    expect_equal(ab$p_most_180_1 + ab$p_most_180_tie + ab$p_most_180_2, 1.0, tolerance = 1e-12)
    expect_true(all(c(ab$p_most_180_1, ab$p_most_180_tie, ab$p_most_180_2) > 0))
    expect_true(all(c(ab$p_most_180_1, ab$p_most_180_tie, ab$p_most_180_2) < 1))
    expect_true(all(diff(ab$p_over) <= 1e-12))
    expect_true(all(ab$p_over > 0 & ab$p_over < 1))
  }

  # Double-In reduces expected total 180s via dynamic 3DA scoring-visit physics ((E[SV/leg] - 1) / E[SV/leg])
  p_501 <- predict_180s_h3_matchup(p_a, p_b, first_to = 3L, is_sets = TRUE, double_in = FALSE)
  p_dido <- predict_180s_h3_matchup(p_a, p_b, first_to = 3L, is_sets = TRUE, double_in = TRUE)
  expect_lt(p_dido$exp_180_total, p_501$exp_180_total)
  expect_equal(p_dido$format, "WGP_DIDO")
  expect_true(p_dido$stage_m > 0.70 && p_dido$stage_m < 0.75)
  p_dido_low <- predict_180s_h3_matchup(
    list(avg_skill = 85.0), list(avg_skill = 85.0),
    first_to = 3L, is_sets = TRUE, double_in = TRUE
  )
  expect_gt(p_dido_low$stage_m, p_dido$stage_m)

  # TV stage (is_stage = 1) applies unified bivariate shared-lognormal NB dispersion
  # (k_disp_legs_stage = 20.0, k_disp_3way_stage = 20.0, stage_shared_sigma = 0.20,
  # r_tot_mult_stage = 1.00) vs floor (k_disp_legs = 1500, r_tot_mult = 2.50, zero shared shock)
  p_flr <- predict_180s_h3_matchup(p_a, p_b, first_to = 6L, is_sets = FALSE, is_stage = 0L)
  p_stg <- predict_180s_h3_matchup(p_a, p_b, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  expect_lt(p_stg$r_tot, p_flr$r_tot)
  expect_equal(p_stg$k_disp, 20.0)
  expect_equal(p_flr$k_disp, 1500.0)
  # Positive shared match-pace shock raises Tie probability at fixed marginal k
  mod_sh0 <- modifyList(MODEL_180S_H3_DEFAULTS, list(stage_shared_sigma = 0.0))
  p_stg_sh0 <- predict_180s_h3_matchup(p_a, p_b, first_to = 6L, is_sets = FALSE, is_stage = 1L, model = mod_sh0)
  expect_gt(p_stg$p_most_180_tie, p_stg_sh0$p_most_180_tie)
  expect_lt(p_stg$r_tot, p_stg_sh0$r_tot)

  # Long TV stage leg-play (FT16 Matchplay/Grand Slam) stays genuinely overdispersed (not Poisson r_tot ~ 85+)
  p_ft16_stg <- predict_180s_h3_matchup(p_a, p_b, first_to = 16L, is_sets = FALSE, is_stage = 1L)
  p_ft16_flr <- predict_180s_h3_matchup(p_a, p_b, first_to = 16L, is_sets = FALSE, is_stage = 0L)
  expect_lt(p_ft16_stg$r_tot, 25.0)
  expect_gt(p_ft16_stg$r_tot, 5.0)
  expect_gt(p_ft16_flr$r_tot, 2.0 * p_ft16_stg$r_tot)
  expect_true(all(diff(p_ft16_stg$p_over) <= 1e-12))

  # Bayesian 3DA-transport: when current avg_skill > historical pbp_avg_h3, rate_180 transports up;
  # when pbp_avg_h3 == avg_skill, matches beta_3da_transport = 0 identically; preserves swap symmetry
  p_a_rise <- modifyList(p_a, list(pbp_avg_h3 = 97.5))
  p_a_same <- modifyList(p_a, list(pbp_avg_h3 = p_a$avg_skill))
  p_a_drop <- modifyList(p_a, list(pbp_avg_h3 = 105.5))
  p_b_base <- modifyList(p_b, list(pbp_avg_h3 = p_b$avg_skill))
  r_rise <- predict_180s_h3_matchup(p_a_rise, p_b_base, eta_skill = 0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  r_same <- predict_180s_h3_matchup(p_a_same, p_b_base, eta_skill = 0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  r_drop <- predict_180s_h3_matchup(p_a_drop, p_b_base, eta_skill = 0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  expect_gt(r_rise$exp_180_p1, r_same$exp_180_p1)
  expect_lt(r_drop$exp_180_p1, r_same$exp_180_p1)
  expect_gt(r_rise$p_most_180_1, r_same$p_most_180_1)
  mod_bt0 <- modifyList(MODEL_180S_H3_DEFAULTS, list(beta_3da_transport = 0.0))
  r_bt0 <- predict_180s_h3_matchup(p_a_same, p_b_base, eta_skill = 0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L, model = mod_bt0)
  expect_equal(r_same$exp_180_total, r_bt0$exp_180_total, tolerance = 1e-12)
  r_rise_swap <- predict_180s_h3_matchup(p_b_base, p_a_rise, eta_skill = -0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  expect_equal(r_rise$exp_180_p1, r_rise_swap$exp_180_p2, tolerance = 1e-12)
  expect_equal(r_rise$p_most_180_1, r_rise_swap$p_most_180_2, tolerance = 1e-12)

  # Edge / unseen players (NULL, empty list, NaN/Inf fields): zero NaNs and valid outputs
  unseen_a <- list(avg_skill = NA_real_, wsv_365 = 0, t19_share = NaN, f9_avg = Inf)
  unseen_b <- list()
  eu <- predict_180s_h3_matchup(unseen_a, unseen_b, first_to = 3L, is_sets = TRUE)
  expect_true(is.finite(eu$exp_180_total) && eu$exp_180_total > 0)
  expect_true(is.finite(eu$r_tot) && eu$r_tot >= 0.5)
  expect_true(all(is.finite(eu$p_over)) && all(diff(eu$p_over) <= 1e-12))
  expect_equal(eu$p_most_180_1 + eu$p_most_180_tie + eu$p_most_180_2, 1.0, tolerance = 1e-12)
  expect_equal(eu$p_most_180_1, eu$p_most_180_2, tolerance = 1e-12)

  # compute_player_180s_features on empty PBP + unseen players yields zero NaNs & exports pbp_avg_h3
  rat_edge <- tibble::tibble(player_key = c("unseen1", "unseen2"), avg_skill = c(83.0, NA_real_), vol_sd_3da = c(5.8, NA_real_))
  pf_empty <- compute_player_180s_features(tibble::tibble(), ratings = rat_edge)
  expect_equal(nrow(pf_empty), 2L)
  expect_true("pbp_avg_h3" %in% names(pf_empty))
  expect_equal(pf_empty$pbp_avg_h3[1], 83.0, tolerance = 1e-12)
  for (cn in setdiff(names(pf_empty), "player_key")) {
    expect_true(all(is.finite(pf_empty[[cn]])), info = paste("non-finite in", cn))
  }

  # JSON serialization roundtrip
  jf <- tempfile(fileext = ".json")
  on.exit(unlink(jf), add = TRUE)
  write_180s_model_json(MODEL_180S_H3_DEFAULTS, jf)
  js <- jsonlite::fromJSON(jf)
  expect_equal(js$model_version, "m37c_player_vol_disp_opp_x_3da")
  expect_equal(js$engine$k_disp_legs, 1500)
  expect_equal(js$engine$k_disp_legs_stage, 20)
  expect_equal(js$engine$k_disp_3way_stage, 20)
  expect_equal(js$engine$stage_shared_sigma, 0.2)
  expect_equal(js$engine$beta_3da_transport, 0.06)
  expect_equal(js$engine$stage_split_180_weight, 0.6)
  expect_equal(js$engine$live_mom_180_weight, 0.25)
  expect_equal(js$engine$sd_form_mult, 0)
  expect_equal(js$engine$r_tot_mult, 2.5)
  expect_equal(js$engine$r_tot_mult_stage, 1)
  expect_equal(js$engine$stage_m_dido, 0.733)
  expect_true(isTRUE(js$engine$dido_sv_physics))
  expect_equal(js$engine$nv_visits, 5)
  expect_equal(js$engine$vol_disp_alpha, -1.5)
  expect_true(isTRUE(js$engine$exact_dp_leg_mix_3way))
  expect_true("pbp_avg_h3" %in% js$ratings_player_columns)
  expect_equal(length(js$residual$features), 10L)
  expect_equal(length(js$post_residual$features), 10L)
  expect_equal(js$player_tail$model_version, "h5_t19_cover_shot_tail_truncation")
  expect_equal(js$player_tail$k0, 3L)
  expect_equal(length(js$player_tail$features), 4L)
})

test_that("predict_player_180s_ou_h3 satisfies exact symmetry, PMF validity, monotonicity, and unseen safety", {
  p_a <- list(
    avg_skill = 101.5, avg_90d = 103.2, avg_365d = 100.4, vol_sd_3da = 5.4,
    wl_60 = 120, w180_60 = 46, wl_120 = 210, w180_120 = 78,
    wl_240 = 340, w180_240 = 122, wl_365 = 420, w180_365 = 150,
    wl_stg = 80, w180_stg = 30, wl_flr = 340, w180_flr = 120,
    wsv_365 = 1200, w140_365 = 240, w17x_365 = 28, wt19_365 = 92,
    f9_avg = 109.2, scoring_sd = 37.5, cva_eb_365 = 0.025, darts_won_avg = 14.3
  )
  p_b <- list(
    avg_skill = 92.8, avg_90d = 91.5, avg_365d = 93.4, vol_sd_3da = 6.3,
    wl_60 = 80, w180_60 = 18, wl_120 = 150, w180_120 = 35,
    wl_240 = 240, w180_240 = 56, wl_365 = 300, w180_365 = 70,
    wl_stg = 25, w180_stg = 6, wl_flr = 275, w180_flr = 64,
    wsv_365 = 850, w140_365 = 140, w17x_365 = 10, wt19_365 = 78,
    f9_avg = 97.4, scoring_sd = 34.1, cva_eb_365 = -0.012, darts_won_avg = 15.8
  )

  ab <- predict_player_180s_ou_h3(p_a, p_b, eta_skill = 0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)
  ba <- predict_player_180s_ou_h3(p_b, p_a, eta_skill = -0.65, first_to = 6L, is_sets = FALSE, is_stage = 1L)

  expect_equal(ab$tail_model_version, "h5_t19_cover_shot_tail_truncation")
  expect_equal(ab$exp_180_p1, ba$exp_180_p2, tolerance = 1e-12)
  expect_equal(ab$exp_180_p2, ba$exp_180_p1, tolerance = 1e-12)
  expect_equal(ab$p1_over, ba$p2_over, tolerance = 1e-12)
  expect_equal(ab$p2_over, ba$p1_over, tolerance = 1e-12)
  expect_equal(ab$pmf_1, ba$pmf_2, tolerance = 1e-12)
  expect_equal(ab$theta_1, ba$theta_2, tolerance = 1e-12)

  # Strict PMF validity and O/U monotonicity across 0.5..5.5
  expect_equal(sum(ab$pmf_1), 1.0, tolerance = 1e-12)
  expect_equal(sum(ab$pmf_2), 1.0, tolerance = 1e-12)
  expect_true(all(ab$pmf_1 >= 0 & ab$pmf_2 >= 0))
  expect_true(all(diff(ab$p1_over) <= 1e-12))
  expect_true(all(diff(ab$p2_over) <= 1e-12))
  expect_true(all(ab$p1_over > 0 & ab$p1_over < 1))
  # Right-tail truncation mildly trims expected count below untitled NB mean
  expect_lt(ab$exp_180_p1, ab$exp_180_p1_raw)

  # Unseen players: zero NaNs and exact symmetry
  eu <- predict_player_180s_ou_h3(list(avg_skill = NA_real_, t19_share = NaN), list(), first_to = 3L, is_sets = TRUE)
  expect_true(is.finite(eu$exp_180_p1) && eu$exp_180_p1 > 0)
  expect_equal(eu$exp_180_p1, eu$exp_180_p2, tolerance = 1e-12)
  expect_equal(eu$p1_over, eu$p2_over, tolerance = 1e-12)
  expect_true(all(is.finite(eu$p1_over)) && all(diff(eu$p1_over) <= 1e-12))
})

test_that("compute_match_pbp_metrics tracks T19 cover-shot counts accurately", {
  v_syn <- tibble::tibble(
    match_id = rep("m1", 6L),
    player_key = rep("p1", 6L),
    player_name = rep("Player 1", 6L),
    turn_index = c(1L, 2L, 3L, 4L, 5L, 6L),
    score_before = c(501L, 324L, 190L, 175L, 180L, 100L),
    turn_score = c(177L, 134L, 95L, 180L, 140L, 100L),
    darts_in_visit = rep(3L, 6L),
    is_180 = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
    is_140_plus = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE),
    is_100_plus = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE),
    is_checkout_attempt = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
    is_checkout = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
    checkout_darts = c(NA_integer_, NA_integer_, NA_integer_, NA_integer_, NA_integer_, 2L)
  )
  m <- compute_match_pbp_metrics(v_syn, checkout_curve = default_checkout_curve())
  expect_equal(m$n_scoring_visits, 5L)
  expect_equal(m$n_17x_t19, 1L)
  expect_equal(m$n_t19, 3L)
  expect_equal(m$t19_share, 3 / 5, tolerance = 1e-12)
  expect_equal(m$t19_17x_share, 1 / 5, tolerance = 1e-12)
})

test_that("fit_180s_model_h3 and predict_180s_h3_batch match locked autoresearch OOS parity", {
  cache_fp <- file.path(testthat::test_path("..", ".."), "data-raw", "cache", "autoresearch_180s_features_v1.rds")
  testthat::skip_if_not(file.exists(cache_fp), "autoresearch_180s_features_v1.rds cache not available")

  dt <- data.table::as.data.table(readRDS(cache_fp))
  tr <- dt[match_date < as.Date("2025-01-01")]
  te <- dt[match_date >= as.Date("2025-01-01") & match_date <= as.Date("2026-12-31")]

  mod <- fit_180s_model_h3(tr)
  pred <- predict_180s_h3_batch(mod, te)

  expect_equal(nrow(pred), nrow(te))
  expect_equal(mod$b0, 0.45)
  expect_equal(mod$eta_scale, 0.80)
  expect_equal(mod$k_disp_legs, 1500.0)
  expect_equal(mod$k_disp_legs_stage, 20.0)
  expect_equal(mod$k_disp_3way_stage, 20.0)
  expect_equal(mod$stage_shared_sigma, 0.20)
  expect_equal(mod$beta_3da_transport, 0.06)
  expect_equal(mod$sd_form_mult, 0.0)
  expect_equal(mod$r_tot_mult, 2.50)
  expect_equal(mod$r_tot_mult_stage, 1.00)
  expect_equal(mod$nv_visits, 5.0)
  expect_equal(mod$vol_disp_alpha, -1.50)

  ll_tot <- -mean(stats::dnbinom(as.integer(te$tot_180), size = pred$r_tot, mu = pred$exp_tot_180, log = TRUE))
  p_act <- data.table::fifelse(
    te$most_180_outcome == "p1", pred$p_most_1,
    data.table::fifelse(te$most_180_outcome == "tie", pred$p_most_tie, pred$p_most_2)
  )
  ll_most <- -mean(log(pmin(1 - 1e-6, pmax(1e-6, p_act))))
  ll_joint <- 0.5 * (ll_tot + ll_most)

  # Exact floor parity preserved + unified TV-stage shared-lognormal NB improves Total & Joint LL
  expect_equal(ll_tot, 2.037714, tolerance = 1e-4)
  expect_equal(ll_most, 0.996689, tolerance = 1e-4)
  expect_equal(ll_joint, 1.517201, tolerance = 1e-4)
  expect_true(all(abs(pred$p_most_1 + pred$p_most_tie + pred$p_most_2 - 1.0) < 1e-12))
})

test_that("enrich_r1_props_total_180s propagates live completed_results momentum and Masters DC IDs use Bo3-leg sets", {
  pbp_syn <- tibble::tibble(
    player_key = c("alpha", "beta"),
    match_date = as.Date(c("2026-11-15", "2026-11-15")),
    legs_played = c(12L, 12L),
    n_180 = c(4L, 2L),
    pbp_3da = c(95.0, 92.0)
  )
  ratings_syn <- tibble::tibble(
    player_key = c("alpha", "beta"),
    player_name = c("Alpha", "Beta"),
    itg_rating = c(94.0, 92.0),
    avg_skill = c(94.0, 92.0),
    bt_theta = c(0.4, 0.2),
    finishing_cva = c(0.0, 0.0),
    stage_delta = c(0.0, 0.0),
    major_exp = c(2.0, 2.0),
    vol_sd_3da = c(5.8, 5.8)
  )
  r1_in <- tibble::tibble(
    r1_match = 1L, p1_key = "alpha", p2_key = "beta",
    player1 = "Alpha", player2 = "Beta",
    exp_180_p1 = 2.0, exp_180_p2 = 1.5, exp_180_total = 3.5
  )
  live_hot <- tibble::tibble(
    p1_key = "alpha", p2_key = "gamma",
    p1_avg = 108.0, p2_avg = 90.0
  )
  out_base <- enrich_r1_props_total_180s(r1_in, ratings_syn, pbp_syn, as_of_date = as.Date("2026-12-01"), leg_model = fit_leg_model())
  out_hot  <- enrich_r1_props_total_180s(r1_in, ratings_syn, pbp_syn, as_of_date = as.Date("2026-12-01"), leg_model = fit_leg_model(), completed_results = live_hot)
  expect_gt(out_hot$p_most_180_1[1], out_base$p_most_180_1[1])
  expect_gt(out_hot$exp_180_p1[1], out_base$exp_180_p1[1])

  # DartConnect Winmau World Masters event IDs map to Bo3-leg set-play in build_180s_h3_training_data()
  am_m <- tibble::tibble(
    match_id = c("wm1", "pc1"),
    match_date = as.Date(c("2026-01-28", "2026-02-01")),
    tournament = c("pdcmastersprelim26", "pc01"),
    year = c(2026L, 2026L),
    tier = c("major_tv", "players_championship"),
    round = c("AP", "L64"),
    is_sets = c(FALSE, FALSE),
    p1_key = c("alpha", "alpha"), p2_key = c("beta", "beta"),
    p1_score = c(3L, 6L), p2_score = c(2L, 4L),
    p1_avg = c(95.0, 95.0), p2_avg = c(92.0, 92.0)
  )
  pm_m <- tibble::tibble(
    match_id = c("wm1", "wm1", "pc1", "pc1"),
    player_key = c("alpha", "beta", "alpha", "beta"),
    match_date = as.Date(c("2026-01-28", "2026-01-28", "2026-02-01", "2026-02-01")),
    tier = c("major_tv", "major_tv", "players_championship", "players_championship"),
    legs_played = c(12L, 12L, 10L, 10L),
    n_180 = c(3L, 2L, 2L, 1L),
    n_scoring_visits = c(35L, 35L, 30L, 30L),
    n_140_plus = c(8L, 6L, 7L, 5L),
    first9_avg = c(102.0, 98.0, 102.0, 98.0),
    scoring_sd = c(35.0, 35.0, 35.0, 35.0),
    cva = c(0.0, 0.0, 0.0, 0.0),
    co_attempts = c(6L, 5L, 5L, 4L),
    avg_darts_won = c(15.0, 15.5, 15.0, 15.5),
    legs_won = c(7L, 5L, 6L, 4L)
  )
  tr_m <- build_180s_h3_training_data(am_m, pm_m)
  expect_true(isTRUE(tr_m$is_sets[tr_m$match_id == "wm1"]))
  expect_equal(tr_m$first_to_legs[tr_m$match_id == "wm1"], 2L)
  expect_false(isTRUE(tr_m$is_sets[tr_m$match_id == "pc1"]))
  expect_equal(tr_m$first_to_legs[tr_m$match_id == "pc1"], 3L)

  # Mixed vector first_to_legs inside predict_180s_h3_batch gives exact Masters Bo3-leg exp_legs
  pr_mix <- predict_180s_h3_batch(MODEL_180S_H3_DEFAULTS, tr_m)
  expect_gt(pr_mix$exp_legs[pr_mix$match_id == "wm1"], 10.0)
  expect_lt(pr_mix$exp_legs[pr_mix$match_id == "wm1"], 13.0)
})

test_that("Wave 4 M3 180s transport (beta=0.06), stage-conditioned split, scale-matched pbp_avg_h3, and Masters first_to_legs=2L preserve < 1e-12 symmetry", {
  expect_equal(MODEL_180S_H3_DEFAULTS$beta_3da_transport, 0.06, tolerance = 1e-12)
  expect_equal(MODEL_180S_H3_DEFAULTS$stage_split_180_weight, 0.60, tolerance = 1e-12)
  expect_equal(MODEL_180S_H3_DEFAULTS$live_mom_180_weight, 0.25, tolerance = 1e-12)

  # 1. Scale-matched pbp_avg_h3 via compute_player_180s_features(..., all_matches = ...)
  # PC match raw pbp_3da = 95.0 against 90.0 opp -> clean = 95.0 - 0.50 = 94.50
  am_sc <- tibble::tibble(
    match_id = "pc_m1", match_date = as.Date("2026-05-01"),
    tournament = "pc-1", year = 2026L, tier = "players_championship",
    round = "L64", is_sets = FALSE,
    p1_key = "alpha", p2_key = "beta",
    p1_score = 6L, p2_score = 4L,
    p1_avg = 95.0, p2_avg = 90.0
  )
  pbp_sc <- tibble::tibble(
    match_id = c("pc_m1", "pc_m1"),
    player_key = c("alpha", "beta"),
    match_date = as.Date(c("2026-05-01", "2026-05-01")),
    tier = c("players_championship", "players_championship"),
    legs_played = c(10L, 10L),
    n_180 = c(3L, 2L),
    pbp_3da = c(95.0, 90.0)
  )
  pf_sc <- compute_player_180s_features(pbp_sc, as_of_date = as.Date("2026-05-02"), all_matches = am_sc)
  expect_equal(pf_sc$pbp_avg_h3[pf_sc$player_key == "alpha"], 94.50, tolerance = 1e-12)
  # Beta faced 95.0 opp (+5 above 90): 90.0 - 0.155 * 5 - 0.50 = 88.725
  expect_equal(pf_sc$pbp_avg_h3[pf_sc$player_key == "beta"], 88.725, tolerance = 1e-12)

  # 2. Masters 2025+ (first_to_legs = 2L) vs WC (first_to_legs = 3L) directly inside .h3_eval_core()
  df_core <- data.table::data.table(
    first_to = c(4L, 4L),
    first_to_legs = c(2L, 3L),
    is_sets = c(TRUE, TRUE),
    is_stage = c(1L, 1L),
    eta_skill = c(0.0, 0.0),
    vol_mult = c(1.0, 1.0),
    p1_avg_skill = c(97.0, 97.0),
    p2_avg_skill = c(97.0, 97.0)
  )
  ev_core <- darts:::.h3_eval_core(
    df_core, r1 = c(0.30, 0.30), r2 = c(0.30, 0.30),
    b0 = 0.45, eta_scale = 0.80, k_disp_legs = 1500.0,
    sd_form_mult = 0.0, r_tot_mult = 1.0,
    k_disp_sets = 20.0, k_disp_3way_stage = 20.0,
    stage_shared_sigma = 0.20, need_3way = TRUE
  )
  # Bo3-leg Masters FT4 sets averages ~15-17 legs vs Bo5-leg WC FT4 sets ~23-26 legs
  expect_lt(ev_core$e_legs[1], 18.0)
  expect_gt(ev_core$e_legs[1], 13.0)
  expect_gt(ev_core$e_legs[2], 21.0)
  expect_lt(ev_core$e_tot[1], ev_core$e_tot[2])

  # 3. predict_180s_h3_matchup: stage-conditioned +0.60*stage_split_eb, +0.25*live_tourn_mom,
  #    beta_3da_transport = 0.06, Masters first_to_legs = 2L, and exact swap symmetry < 1e-12
  p1 <- list(
    avg_skill = 97.0, pbp_avg_h3 = 94.0, stage_split_eb = 2.5, live_tourn_mom = 4.0,
    vol_sd_3da = 5.4, wl_120 = 150, w180_120 = 42, wl_365 = 350, w180_365 = 98,
    wsv_365 = 900, w140_365 = 170, w17x_365 = 18, wt19_365 = 72,
    f9_avg = 104.0, scoring_sd = 36.0, cva_eb_365 = 0.01, darts_won_avg = 14.8
  )
  p2 <- list(
    avg_skill = 94.0, pbp_avg_h3 = 95.5, stage_split_eb = -1.5, live_tourn_mom = -2.0,
    vol_sd_3da = 6.1, wl_120 = 120, w180_120 = 30, wl_365 = 280, w180_365 = 68,
    wsv_365 = 750, w140_365 = 125, w17x_365 = 12, wt19_365 = 66,
    f9_avg = 99.0, scoring_sd = 34.5, cva_eb_365 = -0.01, darts_won_avg = 15.5
  )

  # Stage boosts p1 (+0.60 * 2.5 = +1.5 3DA) & drops p2 (-0.9 3DA); floor skips stage_split_eb
  m_stg_ab <- predict_180s_h3_matchup(p1, p2, first_to = 4L, is_sets = TRUE, first_to_legs = 2L, is_stage = 1L)
  m_stg_ba <- predict_180s_h3_matchup(p2, p1, first_to = 4L, is_sets = TRUE, first_to_legs = 2L, is_stage = 1L)
  m_flr_ab <- predict_180s_h3_matchup(p1, p2, first_to = 4L, is_sets = TRUE, first_to_legs = 2L, is_stage = 0L)
  m_wc_ab  <- predict_180s_h3_matchup(p1, p2, first_to = 4L, is_sets = TRUE, first_to_legs = 3L, is_stage = 1L)

  expect_gt(m_stg_ab$rate1_base, m_flr_ab$rate1_base)
  expect_lt(m_stg_ab$rate2_base, m_flr_ab$rate2_base)
  expect_lt(m_stg_ab$exp_legs, m_wc_ab$exp_legs - 5.0)

  # Exact swap symmetry (< 1e-12) across expectations, rates, O/U tails, and 3-way probabilities
  expect_equal(m_stg_ab$exp_legs, m_stg_ba$exp_legs, tolerance = 1e-12)
  expect_equal(m_stg_ab$exp_180_total, m_stg_ba$exp_180_total, tolerance = 1e-12)
  expect_equal(m_stg_ab$exp_180_p1, m_stg_ba$exp_180_p2, tolerance = 1e-12)
  expect_equal(m_stg_ab$exp_180_p2, m_stg_ba$exp_180_p1, tolerance = 1e-12)
  expect_equal(m_stg_ab$p_most_180_1, m_stg_ba$p_most_180_2, tolerance = 1e-12)
  expect_equal(m_stg_ab$p_most_180_2, m_stg_ba$p_most_180_1, tolerance = 1e-12)
  expect_equal(m_stg_ab$p_most_180_tie, m_stg_ba$p_most_180_tie, tolerance = 1e-12)
  expect_equal(m_stg_ab$p_over, m_stg_ba$p_over, tolerance = 1e-12)
  expect_equal(m_stg_ab$p_most_180_1 + m_stg_ab$p_most_180_tie + m_stg_ab$p_most_180_2, 1.0, tolerance = 1e-12)

  # Higher beta_3da_transport (0.06 vs 0.02) amplifies positive 3DA transport for rising player p1
  mod_02 <- modifyList(MODEL_180S_H3_DEFAULTS, list(beta_3da_transport = 0.02))
  m_02 <- predict_180s_h3_matchup(p1, p2, model = mod_02, first_to = 4L, is_sets = TRUE, first_to_legs = 2L, is_stage = 1L)
  expect_gt(m_stg_ab$rate1_base, m_02$rate1_base)
  expect_lt(m_stg_ab$rate2_base, m_02$rate2_base)
})

test_that("Wave 5 Slice 1 routes Set-Play 3-way MOST_180S to Binomial+shared (sharper than NB(20)) with < 1e-12 symmetry while Leg-Play is untouched", {
  # 1. Direct .h3_3way_exact_L comparison on identical long Set-Play (FT5 sets) leg distribution:
  #    is_sets_v = TRUE uses Binomial(round(5 * Lv)) + shared(0.20) vs legacy NB(size=20) + shared(0.20)
  dp_sets <- darts:::.h3_dp_leg_dists_vec(0.66, 0.56, ft_v = 5L, is_sets_v = TRUE, first_to_legs = 3L, round_ph = FALSE)
  p3_binom <- darts:::.h3_3way_exact_L(
    r1_v = 0.38, r2_v = 0.24, dp_obj = dp_sets, nv_visits = 5.0, k_d = 30.0,
    is_stage_v = TRUE, k_3way_stage = 20.0, stage_shared_sigma = 0.20, is_sets_v = TRUE
  )
  p3_nb20 <- darts:::.h3_3way_exact_L(
    r1_v = 0.38, r2_v = 0.24, dp_obj = dp_sets, nv_visits = 5.0, k_d = 30.0,
    is_stage_v = TRUE, k_3way_stage = 20.0, stage_shared_sigma = 0.20, is_sets_v = FALSE
  )
  cond_p1_binom <- p3_binom[1, 1] / (p3_binom[1, 1] + p3_binom[1, 3])
  cond_p1_nb20  <- p3_nb20[1, 1]  / (p3_nb20[1, 1]  + p3_nb20[1, 3])
  # Eliminating NB(20) variance explosion sharpens favourite conditional win probability in long Set-Play
  expect_gt(cond_p1_binom, cond_p1_nb20 + 0.03)
  expect_equal(sum(p3_binom[1, ]), 1.0, tolerance = 1e-12)

  # 2. Leg-Play (is_sets_v = FALSE) is 100% untouched (identical to is_sets_v = NULL) and still uses k_disp_3way_stage = 20
  dp_legs <- darts:::.h3_dp_leg_dists_vec(0.66, 0.56, ft_v = 10L, is_sets_v = FALSE, round_ph = FALSE)
  p3_leg_false <- darts:::.h3_3way_exact_L(
    r1_v = 0.38, r2_v = 0.24, dp_obj = dp_legs, nv_visits = 5.0, k_d = 20.0,
    is_stage_v = TRUE, k_3way_stage = 20.0, stage_shared_sigma = 0.20, is_sets_v = FALSE
  )
  p3_leg_null <- darts:::.h3_3way_exact_L(
    r1_v = 0.38, r2_v = 0.24, dp_obj = dp_legs, nv_visits = 5.0, k_d = 20.0,
    is_stage_v = TRUE, k_3way_stage = 20.0, stage_shared_sigma = 0.20, is_sets_v = NULL
  )
  expect_equal(p3_leg_false, p3_leg_null, tolerance = 1e-15)

  # Changing k_disp_3way_stage changes Leg-Play 3-way probs, but leaves Set-Play 3-way probs invariant
  mod_k20  <- modifyList(MODEL_180S_H3_DEFAULTS, list(k_disp_3way_stage = 20.0))
  mod_k500 <- modifyList(MODEL_180S_H3_DEFAULTS, list(k_disp_3way_stage = 500.0))
  p_a <- list(avg_skill = 101.0, vol_sd_3da = 5.5, wl_120 = 180, w180_120 = 66, wl_365 = 400, w180_365 = 148)
  p_b <- list(avg_skill = 92.5,  vol_sd_3da = 6.0, wl_120 = 160, w180_120 = 36, wl_365 = 340, w180_365 = 78)

  leg_k20  <- predict_180s_h3_matchup(p_a, p_b, eta_skill = 0.45, first_to = 10L, is_sets = FALSE, is_stage = 1L, model = mod_k20)
  leg_k500 <- predict_180s_h3_matchup(p_a, p_b, eta_skill = 0.45, first_to = 10L, is_sets = FALSE, is_stage = 1L, model = mod_k500)
  set_k20  <- predict_180s_h3_matchup(p_a, p_b, eta_skill = 0.45, first_to = 5L,  is_sets = TRUE,  is_stage = 1L, model = mod_k20)
  set_k500 <- predict_180s_h3_matchup(p_a, p_b, eta_skill = 0.45, first_to = 5L,  is_sets = TRUE,  is_stage = 1L, model = mod_k500)
  expect_gt(abs(leg_k20$p_most_180_1 - leg_k500$p_most_180_1), 0.01)
  expect_equal(set_k20$p_most_180_1, set_k500$p_most_180_1, tolerance = 1e-12)
  expect_equal(set_k20$p_most_180_tie, set_k500$p_most_180_tie, tolerance = 1e-12)

  # 3. Exact P1 <-> P2 swap symmetry (< 1e-12) on BOTH Set-Play and Leg-Play, including mixed batches
  df_mix_ab <- data.table::data.table(
    first_to = c(5L, 4L, 10L, 6L),
    first_to_legs = c(3L, 2L, 3L, 3L),
    is_sets = c(TRUE, TRUE, FALSE, FALSE),
    is_stage = c(1L, 1L, 1L, 0L),
    eta_skill = c(0.45, -0.20, 0.35, -0.15),
    vol_mult = c(1.0, 1.05, 0.95, 1.0),
    p1_avg_skill = c(101.0, 94.0, 99.0, 91.0),
    p2_avg_skill = c(92.5, 97.5, 93.0, 94.0)
  )
  df_mix_ba <- data.table::copy(df_mix_ab)
  df_mix_ba[, `:=`(eta_skill = -eta_skill, p1_avg_skill = df_mix_ab$p2_avg_skill, p2_avg_skill = df_mix_ab$p1_avg_skill)]
  r1_mix <- c(0.38, 0.25, 0.34, 0.22)
  r2_mix <- c(0.24, 0.33, 0.23, 0.29)

  ev_ab <- darts:::.h3_eval_core(
    df_mix_ab, r1 = r1_mix, r2 = r2_mix,
    b0 = 0.45, eta_scale = 0.80, k_disp_legs = 1500.0,
    sd_form_mult = 0.0, r_tot_mult = 2.50,
    k_disp_sets = 30.0, k_disp_legs_stage = 20.0,
    k_disp_3way_stage = 20.0, stage_shared_sigma = 0.20,
    r_tot_mult_stage = 1.00, nv_visits = 5.0, need_3way = TRUE
  )
  ev_ba <- darts:::.h3_eval_core(
    df_mix_ba, r1 = r2_mix, r2 = r1_mix,
    b0 = 0.45, eta_scale = 0.80, k_disp_legs = 1500.0,
    sd_form_mult = 0.0, r_tot_mult = 2.50,
    k_disp_sets = 30.0, k_disp_legs_stage = 20.0,
    k_disp_3way_stage = 20.0, stage_shared_sigma = 0.20,
    r_tot_mult_stage = 1.00, nv_visits = 5.0, need_3way = TRUE
  )
  expect_equal(ev_ab$p1, ev_ba$p2, tolerance = 1e-12)
  expect_equal(ev_ab$p2, ev_ba$p1, tolerance = 1e-12)
  expect_equal(ev_ab$pt, ev_ba$pt, tolerance = 1e-12)
  expect_equal(ev_ab$p1 + ev_ab$pt + ev_ab$p2, rep(1.0, 4L), tolerance = 1e-12)

  # Mixed-batch rows match isolated single-row evaluations identically
  ev_s1 <- darts:::.h3_eval_core(
    df_mix_ab[1L], r1 = r1_mix[1L], r2 = r2_mix[1L],
    b0 = 0.45, eta_scale = 0.80, k_disp_legs = 1500.0,
    sd_form_mult = 0.0, r_tot_mult = 2.50,
    k_disp_sets = 30.0, k_disp_legs_stage = 20.0,
    k_disp_3way_stage = 20.0, stage_shared_sigma = 0.20,
    r_tot_mult_stage = 1.00, nv_visits = 5.0, need_3way = TRUE
  )
  ev_l3 <- darts:::.h3_eval_core(
    df_mix_ab[3L], r1 = r1_mix[3L], r2 = r2_mix[3L],
    b0 = 0.45, eta_scale = 0.80, k_disp_legs = 1500.0,
    sd_form_mult = 0.0, r_tot_mult = 2.50,
    k_disp_sets = 30.0, k_disp_legs_stage = 20.0,
    k_disp_3way_stage = 20.0, stage_shared_sigma = 0.20,
    r_tot_mult_stage = 1.00, nv_visits = 5.0, need_3way = TRUE
  )
  # Mixed-batch rows match isolated single-row evaluations (within 1e-8 due to shared batch KMAX tail)
  expect_equal(ev_ab$p1[1L], ev_s1$p1[1L], tolerance = 1e-12)
  expect_equal(ev_ab$pt[1L], ev_s1$pt[1L], tolerance = 1e-12)
  expect_equal(ev_ab$p1[3L], ev_l3$p1[1L], tolerance = 1e-8)
  expect_equal(ev_ab$pt[3L], ev_l3$pt[1L], tolerance = 1e-8)
})
