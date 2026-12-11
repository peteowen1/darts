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
  expect_equal(p_leg$stage_m, 1.05)
  expect_equal(p_leg$k_disp, 8.0)

  expect_equal(p_wgp$format, "WGP_DIDO")
  expect_equal(p_wgp$stage_m, 0.80)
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
  req_cols <- c(
    "exp_180_total", "p1_180_rate_per_leg", "p2_180_rate_per_leg",
    "p1_pbp_wl_f", "p2_pbp_wl_f", "total_180s_model_version",
    "p_tot_180_o35", "p_tot_180_o45", "p_tot_180_o55", "p_tot_180_o65",
    "p_tot_180_o75", "p_tot_180_o85", "p_tot_180_o95", "p_tot_180_o105", "p_tot_180_o115"
  )
  expect_true(all(req_cols %in% names(prp_out)))
  p_vec <- as.numeric(prp_out[1, paste0("p_tot_180_o", c(35, 45, 55, 65, 75, 85, 95, 105, 115))])
  expect_true(all(diff(p_vec) <= 1e-12))
})
