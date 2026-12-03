test_that("simulate_knockout_bracket and simulate_premier_league preserve exact probability sums", {
  pl <- sprintf("Player %02d", 1:16)
  rat <- tibble::tibble(
    player_key = make_player_key(pl),
    player_name = pl,
    itg_rating = seq(101, 86, length.out = 16),
    avg_skill = seq(101, 86, length.out = 16),
    bt_theta = seq(1.3, -0.5, length.out = 16),
    finishing_cva = rep(0, 16),
    stage_delta = rep(0, 16),
    major_exp = rep(2, 16),
    rating_sd = rep(1.2, 16)
  )

  # 16-player leg-play knockout
  ko <- simulate_knockout_bracket(pl, rat, n_sims = 1000L, seed = 42L)
  expect_equal(nrow(ko$summary), 16L)
  expect_equal(sum(ko$summary$p_QF), 8, tolerance = 1e-6)
  expect_equal(sum(ko$summary$p_SF), 4, tolerance = 1e-6)
  expect_equal(sum(ko$summary$p_Final), 2, tolerance = 1e-6)
  expect_equal(sum(ko$summary$p_Winner), 1, tolerance = 1e-6)
  expect_equal(ko$summary$player_name[1], "Player 01")

  # 8-player Premier League season + Playoffs
  pl8 <- simulate_premier_league(pl[1:8], rat, n_nights = 8L, n_sims = 500L, seed = 99L)
  expect_equal(nrow(pl8$summary), 8L)
  expect_equal(sum(pl8$summary$p_top4), 4, tolerance = 0.01)
  expect_equal(sum(pl8$summary$p_final), 2, tolerance = 0.01)
  expect_equal(sum(pl8$summary$p_winner), 1, tolerance = 0.01)
  expect_equal(sum(pl8$summary$exp_night_wins), 8, tolerance = 0.05)
})

test_that("Double-In WGP mode lowers simulated 3DA vs straight-in 501", {
  set.seed(10)
  n <- 600L
  visits <- tibble::tibble(
    player_key = rep(c("p a", "p b"), each = n / 2L),
    score_before = rep(350L, n),
    turn_score = sample(c(180L, 140L, 100L, 85L, 60L, 45L), n, replace = TRUE,
                        prob = c(0.08, 0.20, 0.26, 0.18, 0.16, 0.12)),
    is_checkout_attempt = FALSE, is_checkout = FALSE
  )
  rat <- tibble::tibble(
    player_key = c("p a", "p b"), player_name = c("P A", "P B"),
    itg_rating = c(99, 95), avg_skill = c(99, 95),
    scoring_skill = c(104, 100), finishing_cva = c(0.03, 0.01)
  )
  vm <- fit_visit_profiles(visits, rat, checkout_curve = default_checkout_curve())
  s_si <- sim_match_visits("P A", "P B", vm, first_to_sets = 2L, n_sims = 300L, seed = 1L, double_in = FALSE)
  s_di <- sim_match_visits("P A", "P B", vm, first_to_sets = 2L, n_sims = 300L, seed = 1L, double_in = TRUE)
  expect_lt(s_di$summary$p1_sim_3da, s_si$summary$p1_sim_3da - 3.0)
  expect_lt(s_di$summary$exp_180_total, s_si$summary$exp_180_total)
})

test_that("Darts DNA setup metrics, archetypes, comps, preview SVG & include_elo=FALSE work cleanly", {
  # Setup zone (171..250)
  v_setup <- tibble::tibble(
    player_key = rep("ace", 60L),
    score_before = rep(c(200L, 180L, 210L), 20L),
    turn_score = rep(c(160L, 140L, 41L), 20L) # leaves 40 (fav dbl), 40 (fav dbl), 169 (bogey!)
  )
  sm <- compute_setup_metrics(v_setup, min_setups = 50L)
  expect_equal(nrow(sm), 1L)
  expect_gt(sm$pct_fav_double[1], 60)
  expect_gt(sm$pct_bogey_given_enter[1], 30)

  # Archetypes & Comps & SVG Card
  pl <- sprintf("Pro %02d", 1:15)
  rat <- tibble::tibble(
    player_key = make_player_key(pl), player_name = pl,
    itg_rating = seq(101, 88, length.out = 15),
    avg_skill = seq(101, 88, length.out = 15),
    bt_theta = seq(1.2, -0.3, length.out = 15),
    scoring_skill = seq(108, 92, length.out = 15),
    finishing_cva = seq(-0.02, 0.05, length.out = 15),
    rate_180 = seq(0.11, 0.04, length.out = 15),
    rate_140_plus = seq(0.32, 0.18, length.out = 15),
    hold_rate_eb = seq(0.70, 0.55, length.out = 15),
    vol_sd_3da = seq(6.8, 4.8, length.out = 15),
    stage_delta = rep(0, 15), major_exp = rep(2, 15),
    rating_sd = rep(1.2, 15), n_matches = rep(40L, 15)
  )

  arch <- classify_player_archetypes(rat, min_matches = 10L)
  expect_equal(nrow(arch), 15L)
  expect_true(all(nzchar(arch$archetype)))

  comps <- find_player_comps("Pro 01", rat, n = 3L, min_matches = 10L)
  expect_equal(nrow(comps), 3L)
  expect_false("Pro 01" %in% comps$player_name)
  expect_true(all(comps$similarity_pct > 0 & comps$similarity_pct <= 100))

  tmp_svg <- tempfile(fileext = ".svg")
  on.exit(unlink(tmp_svg), add = TRUE)
  svg <- generate_match_preview_svg("Pro 01", "Pro 10", rat, file = tmp_svg)
  expect_true(file.exists(tmp_svg))
  expect_true(grepl("^<svg", svg) && grepl("</svg>$", trimws(svg)))

  # enrich_ratings_dna appends archetypes, setup metrics, and vectorized top_comps
  enr <- enrich_ratings_dna(rat, visits = NULL, n_comps = 3L, min_matches_comps = 10L)
  expect_equal(nrow(enr), 15L)
  expect_true(all(c("archetype", "style_tag", "z_scoring", "z_finishing",
                    "z_volatility", "pct_prime_2dart", "top_comps") %in% names(enr)))
  expect_true(all(nzchar(enr$top_comps)))
  expect_false(grepl("Pro 01", enr$top_comps[1]))
})

test_that("simulate_wc_bracket tracks rounds_won and is_eliminated on locked matches", {
  draw <- tibble::tibble(
    slot = 1:128,
    quarter = rep(1:4, each = 32L),
    section = rep(1:8, each = 16L),
    r1_match = rep(1:64, each = 2L),
    seed = ifelse(seq_len(128L) <= 32L, seq_len(128L), NA_integer_),
    player_name = sprintf("Player %03d", 1:128),
    player_key = sprintf("player %03d", 1:128)
  )
  rat <- tibble::tibble(
    player_key = draw$player_key,
    itg_rating = seq(100, 80, length.out = 128L),
    rating_sd = rep(1.5, 128L),
    bt_theta = seq(1.5, -1.5, length.out = 128L),
    elo = seq(1700, 1300, length.out = 128L),
    avg_skill = seq(100, 80, length.out = 128L),
    scoring_skill = seq(104, 84, length.out = 128L),
    finishing_cva = rep(0, 128L),
    stage_delta = rep(0, 128L),
    major_exp = rep(1, 128L),
    n_matches = rep(30L, 128L),
    eff_legs_total = rep(100, 128L)
  )
  locked <- tibble::tibble(
    round = 1L, match_num = 1L,
    p1_key = "player 001", p2_key = "player 002",
    winner_key = "player 002"
  )
  sim <- simulate_wc_bracket(draw, rat, n_sims = 200L, completed_results = locked, seed = 42L)
  s <- sim$summary
  expect_true(all(c("rounds_won", "is_eliminated") %in% names(s)))
  expect_equal(s$rounds_won[s$player_key == "player 002"], 1L)
  expect_equal(s$rounds_won[s$player_key == "player 001"], 0L)
  expect_true(s$is_eliminated[s$player_key == "player 001"])
  expect_false(s$is_eliminated[s$player_key == "player 002"])
  expect_equal(sum(s$rounds_won), 1L)
  expect_equal(unique(s$n_matches_completed), 1L)
  expect_true(all(grepl("^20[0-9]{2}-", s$last_updated_utc)))
})

test_that("compute_player_doubles, checkouts, and scoring kernel produce valid profiles", {
  set.seed(123)
  visits <- tibble::tibble(
    player_key = rep(c("p_d10", "p_d16"), each = 250L),
    score_before = c(
      rep(20L, 40L), rep(40L, 20L), rep(25L, 15L), rep(100L, 15L), rep(180L, 10L), rep(301L, 150L),
      rep(32L, 45L), rep(16L, 20L), rep(52L, 15L), rep(100L, 15L), rep(180L, 10L), rep(301L, 145L)
    ),
    turn_score = c(
      rep(20L, 25L), rep(10L, 15L), rep(40L, 12L), rep(20L, 8L), rep(5L, 15L), rep(100L, 5L), rep(60L, 10L), rep(140L, 10L), sample(c(180L, 140L, 100L, 60L, 45L), 150L, TRUE),
      rep(32L, 28L), rep(16L, 17L), rep(16L, 12L), rep(8L, 8L), rep(20L, 15L), rep(100L, 4L), rep(60L, 11L), rep(148L, 10L), sample(c(180L, 140L, 100L, 60L, 45L), 145L, TRUE)
    )
  ) |>
    dplyr::mutate(
      score_after = pmax(0L, score_before - turn_score),
      is_checkout = (score_after == 0L),
      is_checkout_attempt = (score_before <= 170L),
      is_bust = FALSE
    )

  dbl <- compute_player_doubles(visits, player_keys = c("p_d10", "p_d16"))
  expect_true("_tour_avg" %in% dbl$player_key)
  expect_equal(nrow(dbl), 3L * 11L)
  expect_true(all(dbl$hit_rate_eb > 0 & dbl$hit_rate_eb < 1))

  fav <- summarize_fav_doubles(dbl)
  expect_equal(fav$fav_double_1[fav$player_key == "p_d10"], "D10")
  expect_equal(fav$fav_double_1[fav$player_key == "p_d16"], "D16")

  rat <- tibble::tibble(player_key = c("p_d10", "p_d16"), finishing_cva = c(0.03, -0.01))
  chk <- compute_player_checkouts(visits, rat, doubles_summary = fav, player_keys = c("p_d10", "p_d16"))
  expect_true("_tour_avg" %in% chk$player_key)
  expect_equal(sum(chk$player_key == "_tour_avg"), 212L)
  expect_true(all(c("player_key", "score_rem", "n_visits", "p_checkout_eb", "top_leave", "preferred_route") %in% names(chk)))
  # p_d10 on 25 leaves 20 -> "S5 · D10"
  r25 <- chk$preferred_route[chk$player_key == "p_d10" & chk$score_rem == 25L]
  expect_equal(r25, "S5 \u00b7 D10")

  legs <- tibble::tibble(
    p1_key = c("p_d10", "p_d16"), p2_key = c("p_d16", "p_d10"),
    winner_side = c("home", "away"), is_nine_darter = c(TRUE, FALSE)
  )
  kern <- compute_scoring_kernel(visits, legs = legs)
  expect_equal(nrow(kern), 2L)
  rs <- kern$p_visit_180 + kern$p_visit_140 + kern$p_visit_100 + kern$p_visit_60 + kern$p_visit_sub60
  expect_true(all(abs(rs - 1.0) < 1e-3))
  expect_equal(kern$career_9darters[kern$player_key == "p_d10"], 1L)
  expect_equal(kern$career_9darters[kern$player_key == "p_d16"], 0L)

  # Winning double & tournament winning double predictors
  wd <- predict_winning_double("p_d10", "p_d16", p1_win = 0.70, player_doubles = dbl)
  expect_equal(nrow(wd$doubles), 11L)
  expect_true(abs(sum(wd$doubles$prob) - 1.0) < 0.01)
  expect_equal(nrow(wd$color), 2L)
  expect_true(abs(sum(wd$color$prob) - 1.0) < 0.01)

  sim_mini <- tibble::tibble(
    player_key = c("p_d10", "p_d16"),
    player_name = c("P D10", "P D16"),
    p_Winner = c(0.65, 0.35)
  )
  twd <- predict_tournament_winning_double(sim_mini, dbl)
  expect_equal(nrow(twd), 11L)
  expect_true(abs(sum(twd$prob) - 1.0) < 0.01)
  expect_true(all(c("double_bed", "bed_color", "prob", "fair_odds", "top_driver") %in% names(twd)))
})
