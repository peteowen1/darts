test_that("vectorized prob_set_exact, prob_match_sets_exact, and prob_match_integrated match scalar calls", {
  ph1 <- c(0.60, 0.72, 0.55, 0.80)
  ph2 <- c(0.60, 0.58, 0.70, 0.50)
  pb1 <- c(0.50, 0.55, 0.45, 0.58)

  v_std <- prob_set_exact(ph1, ph2, first_to_legs = 3L, p1_starts = TRUE, tiebreak = FALSE)
  s_std <- mapply(prob_set_exact, ph1, ph2, MoreArgs = list(first_to_legs = 3L, p1_starts = TRUE, tiebreak = FALSE))
  expect_equal(v_std, s_std, tolerance = 1e-14)

  v_tb <- prob_set_exact(ph1, ph2, first_to_legs = 3L, p1_starts = FALSE, tiebreak = TRUE, p_bull_1 = pb1)
  s_tb <- mapply(prob_set_exact, ph1, ph2, p_bull_1 = pb1,
                 MoreArgs = list(first_to_legs = 3L, p1_starts = FALSE, tiebreak = TRUE))
  expect_equal(v_tb, s_tb, tolerance = 1e-14)

  v_m <- prob_match_sets_exact(ph1, ph2, first_to_sets = 5L, first_to_legs = 3L,
                               p_bull_1 = pb1, tiebreak_deciding_set = TRUE)
  s_m <- mapply(prob_match_sets_exact, ph1, ph2, p_bull_1 = pb1,
                MoreArgs = list(first_to_sets = 5L, first_to_legs = 3L, tiebreak_deciding_set = TRUE))
  expect_equal(v_m, s_m, tolerance = 1e-14)

  eta <- c(-0.8, 0.0, 0.45, 1.2)
  msd <- c(0.25, 0.35, 0.40, 0.15)
  v_int <- prob_match_integrated(eta, b0 = 0.72, match_form_sd = msd, format = "sets",
                                 first_to = 4L, first_to_legs = 3L, p_bull_1 = pb1, tiebreak_deciding_set = TRUE)
  s_int <- mapply(prob_match_integrated, eta, match_form_sd = msd, p_bull_1 = pb1,
                  MoreArgs = list(b0 = 0.72, format = "sets", first_to = 4L, first_to_legs = 3L,
                                  tiebreak_deciding_set = TRUE))
  expect_equal(v_int, s_int, tolerance = 1e-14)
})

test_that("predict_match matches wc_pairwise_matrix across set formats with eta_scale", {
  ratings <- tibble::tibble(
    player_key = c("alpha", "beta"),
    player_name = c("Alpha", "Beta"),
    itg_rating = c(101.0, 93.0),
    avg_skill = c(101.0, 93.0),
    bt_theta = c(1.4, 0.2),
    finishing_cva = c(0.03, -0.01),
    stage_delta = c(1.0, -0.5),
    major_exp = c(3.2, 1.8),
    rating_sd = c(1.1, 1.6)
  )
  mod <- fit_leg_model(match_form_sd = 0.25, match_form_sd_sets = 0.40, epistemic_scale = 0.85)
  mod$eta_scale <- 0.88
  mod$b_major_exp <- 0.01

  pw <- wc_pairwise_matrix(ratings, ratings, model = mod, max_players = 2L)
  pm5  <- predict_match("Alpha", "Beta", ratings, format = "sets", first_to = 3L, tiebreak_deciding_set = FALSE, model = mod)
  pm9  <- predict_match("Alpha", "Beta", ratings, format = "sets", first_to = 5L, tiebreak_deciding_set = TRUE, model = mod)
  pm13 <- predict_match("Alpha", "Beta", ratings, format = "sets", first_to = 7L, tiebreak_deciding_set = TRUE, model = mod)

  expect_equal(round(pm5$p_win_1, 4), pw$p_bo5)
  expect_equal(round(pm9$p_win_1, 4), pw$p_bo9)
  expect_equal(round(pm13$p_win_1, 4), pw$p_bo13)
})

test_that("simulate_wc_bracket has stable schema pre- and mid-tournament and warns on unmatched winner_key", {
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

  sim_pre <- simulate_wc_bracket(draw, ratings, n_sims = 1000L, seed = 42L)
  res_live <- tibble::tibble(
    round = 1L, match_num = 1L,
    p1_key = "player 001", p2_key = "player 002",
    p1_avg = 112.0, p2_avg = 88.0,
    score1 = 3L, score2 = 0L,
    winner_key = "player 001"
  )
  sim_live <- simulate_wc_bracket(draw, ratings, n_sims = 1000L, completed_results = res_live, seed = 42L)

  # Identical schemas before and after Match 1
  expect_identical(names(sim_pre$summary), names(sim_live$summary))
  expect_identical(names(sim_pre$r1_matchups), names(sim_live$r1_matchups))
  expect_true(all(c("live_n", "live_avg", "live_delta") %in% names(sim_pre$summary)))
  expect_true(all(c("is_completed", "winner_key", "score1", "score2") %in% names(sim_pre$r1_matchups)))

  # Pre-match p1_win_exact in r1_matchups is NOT leaked by live_delta
  expect_equal(sim_pre$r1_matchups$p1_win_exact[1], sim_live$r1_matchups$p1_win_exact[1], tolerance = 1e-12)
  expect_false(sim_pre$r1_matchups$is_completed[1])
  expect_true(sim_live$r1_matchups$is_completed[1])
  expect_equal(sim_live$r1_matchups$winner_key[1], "player 001")
  expect_equal(sim_live$r1_matchups$score1[1], 3L)

  # Unmatched winner_key emits explicit warning
  bad_res <- tibble::tibble(round = 1L, match_num = 1L, winner_key = "nonexistent player")
  expect_warning(
    simulate_wc_bracket(draw, ratings, n_sims = 200L, completed_results = bad_res, seed = 1L),
    "Unmatched winner_key"
  )
})

test_that("wikitext parser strips <ref> footnotes and handles walkovers and level-4 Finals header", {
  expect_equal(
    extract_wikitext_player("{{PDCFlag|Luke Littler<ref name=\"rec\">Hit 9-darter</ref>|avg=105.2}}"),
    "Luke Littler"
  )
  expect_equal(
    extract_wikitext_player("[[Michael van Gerwen]]<ref name=\"wd\" />"),
    "Michael van Gerwen"
  )

  # Build minimal 8-section + ==== Finals ==== wikitext with a walkover in Section 1 RD1 match 1
  secs <- vapply(1:8, function(s) {
    if (s == 1L) {
      paste(
        "=== Section 1 ===",
        "| RD1-team01 = {{PDCFlag|Luke Littler}}",
        "| RD1-score01 = w/o",
        "| RD1-team02 = {{PDCFlag|Withdrawn Player}}",
        "| RD1-score02 = &mdash;",
        sep = "\n"
      )
    } else {
      sprintf("=== Section %d ===\n", s)
    }
  }, character(1))
  wiki <- paste(
    c(
      secs,
      "==== Finals ====",
      "| RD1-team1 = {{PDCFlag|Luke Littler|avg=104.5}}",
      "| RD1-score1 = '''5'''",
      "| RD1-team2 = {{PDCFlag|Luke Humphries|avg=101.2}}",
      "| RD1-score2 = 3"
    ),
    collapse = "\n"
  )
  parsed <- parse_wc_live_wikitext(wiki)
  expect_equal(nrow(parsed), 2L)
  expect_equal(parsed$round, c(1L, 5L))
  expect_equal(parsed$winner_key, c("luke littler", "luke littler"))
  expect_equal(parsed$score1, c(3L, 5L))
})

test_that("sanitize_for_itg and export_itg_parquets strip NaN/Inf/Date and emit zero int64", {
  tmp <- tempfile("itg_export_")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  df <- tibble::tibble(
    player_key = c("a", "b"),
    val = c(1.5, NaN),
    inf_val = c(Inf, -Inf),
    dt = as.Date(c("2026-12-01", "2026-12-02")),
    ts = as.POSIXct(c("2026-12-01 10:00:00", "2026-12-02 12:00:00"), tz = "UTC"),
    cnt = c(1L, 2L)
  )
  clean <- sanitize_for_itg(df)
  expect_true(is.na(clean$val[2]) && !is.nan(clean$val[2]))
  expect_true(all(is.na(clean$inf_val)))
  expect_equal(clean$dt, c("2026-12-01", "2026-12-02"))
  expect_equal(clean$ts, c("2026-12-01T10:00:00Z", "2026-12-02T12:00:00Z"))

  written <- export_itg_parquets(
    ratings = df,
    wc_sim = list(summary = df, r1_matchups = df),
    out_dir = tmp
  )
  expect_equal(length(written), 3L)
  for (fp in written) {
    tab <- arrow::read_parquet(fp, as_data_frame = FALSE)
    stypes <- vapply(tab$schema$fields, function(fld) fld$type$ToString(), character(1))
    expect_false(any(grepl("int64", stypes, ignore.case = TRUE)))
  }
})

test_that("compute_darts_elo respects as_of_date zero leakage and symmetry", {
  m <- tibble::tibble(
    match_date = as.Date(c("2026-01-01", "2026-01-05", "2026-12-20")),
    tier = c("major_tv", "major_tv", "major_tv"),
    p1_key = c("a", "b", "a"), p1_name = c("A", "B", "A"),
    p2_key = c("b", "a", "b"), p2_name = c("B", "A", "B"),
    p1_score = c(6L, 6L, 6L), p2_score = c(3L, 3L, 0L),
    is_sets = c(FALSE, FALSE, FALSE)
  )
  e_pre <- compute_darts_elo(m, as_of_date = as.Date("2026-06-01"))
  expect_equal(nrow(e_pre$history), 2L)
  # Zero-sum Elo conservation around initial major_tv prior (1380)
  expect_equal(mean(e_pre$ratings$elo), 1380, tolerance = 1e-9)
  expect_equal(sum(e_pre$ratings$elo_matches), 4L)
})
