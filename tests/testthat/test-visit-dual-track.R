make_synthetic_pbp_visits <- function(n_dates = 10L, seed = 2026L) {
  set.seed(seed)
  players <- c("ace_scorer", "clutch_finisher", "avg_joe", "weak_player")
  sc_mu   <- c(ace_scorer = 114, clutch_finisher = 96, avg_joe = 96, weak_player = 80)
  co_sh   <- c(ace_scorer = 0.0, clutch_finisher = 0.70, avg_joe = 0.0, weak_player = -0.60)

  rows <- list()
  idx <- 0L
  dates <- seq(as.Date("2025-01-01"), by = "7 days", length.out = n_dates)
  for (di in seq_along(dates)) {
    d <- dates[di]
    for (p1 in players) {
      for (p2 in players) {
        if (p1 == p2) next
        idx <- idx + 1L
        mid <- sprintf("m_%02d_%03d", di, idx)
        # Generate 6 scoring visits + 4 checkout attempts per player per match
        for (side in c("home", "away")) {
          pk <- if (side == "home") p1 else p2
          # Scoring visits (> 170) including setup zone 175
          sbs_sc <- c(501L, 401L, 320L, 250L, 195L, 175L)
          opp_sc <- c(501L, 400L, 300L, 220L, 140L, 80L)
          pen <- ifelse(sbs_sc <= 180L, -5.0, ifelse(sbs_sc <= 200L, -2.5, 0.0))
          ts_sc <- as.integer(pmax(0L, pmin(180L, round(stats::rnorm(length(sbs_sc), sc_mu[[pk]] + pen, 25)))))

          # Checkout visits (<= 170, including bogey 169)
          sbs_co <- c(40L, 80L, 121L, 169L)
          opp_co <- c(32L, 100L, 240L, 200L)
          p_base <- c(0.70, 0.36, 0.14, 0.0)
          p_hit  <- ifelse(p_base > 0, stats::plogis(stats::qlogis(p_base) + co_sh[[pk]]), 0.0)
          hit_co <- stats::runif(length(sbs_co)) < p_hit
          ts_co  <- ifelse(hit_co, sbs_co, 20L)

          all_sb  <- c(sbs_sc, sbs_co)
          all_ts  <- c(ts_sc, ts_co)
          all_opp <- c(opp_sc, opp_co)
          all_hit <- c(rep(FALSE, length(sbs_sc)), hit_co)
          rows[[length(rows) + 1L]] <- tibble::tibble(
            match_id = mid,
            match_date = d,
            leg_index = seq_along(all_sb),
            turn_index = c(1L, 2L, 3L, 3L, 4L, 4L, 5L, 5L, 5L, 4L),
            side = side,
            player_key = pk,
            player_name = pk,
            is_starter = (side == "home"),
            score_before = all_sb,
            turn_score = all_ts,
            score_after = pmax(0L, all_sb - all_ts),
            opp_score_before = all_opp,
            is_checkout = all_hit,
            is_checkout_attempt = all_sb <= 170L & !(all_sb %in% BOGEY_SCORES)
          )
        }
      }
    }
  }
  dplyr::bind_rows(rows)
}

test_that("Track A xscore_geo and xcheckout_geo are 100% player-blind and respect dartboard geometry", {
  v <- make_synthetic_pbp_visits(n_dates = 8L, seed = 101L)
  geo <- fit_visit_quality_geo(v)
  expect_s3_class(geo, "darts_visit_geo_model")

  pred1 <- predict_visit_quality_geo(v, geo)
  v_ren <- v
  v_ren$player_key <- paste0("anon_", seq_len(nrow(v)))
  v_ren$player_name <- v_ren$player_key
  pred2 <- predict_visit_quality_geo(v_ren, geo)

  # 100% player-blind: bit-identical regardless of player identity
  expect_identical(pred1$xscore_geo, pred2$xscore_geo)
  expect_identical(pred1$xcheckout_geo, pred2$xcheckout_geo)

  # Bogey scores receive exact 0.0 checkout probability
  bog <- pred1[score_before %in% BOGEY_SCORES]
  expect_gt(nrow(bog), 0L)
  expect_true(all(bog$xcheckout_geo == 0.0))

  # Setup zone (175) has lower expected visit score than open scoring (501)
  m_175 <- mean(pred1[score_before == 175L]$xscore_geo)
  m_501 <- mean(pred1[score_before == 501L]$xscore_geo)
  expect_lt(m_175, m_501 - 2.0)

  # Exact darts_in_hand feasibility (1 dart cannot finish 60 or 170; 2 darts cannot finish 99 or 170)
  probe <- tibble::tibble(
    score_before = c(40L, 50L, 60L, 100L, 99L, 170L),
    opp_score_before = rep(40L, 6L),
    is_starter = rep(TRUE, 6L),
    turn_index = rep(5L, 6L),
    darts_in_hand = c(1L, 1L, 1L, 2L, 2L, 2L)
  )
  pr_p <- predict_visit_quality_geo(probe, geo)
  expect_gt(pr_p$xcheckout_geo[1L], 0.0) # 40 in 1 dart (D20)
  expect_gt(pr_p$xcheckout_geo[2L], 0.0) # 50 in 1 dart (Bull)
  expect_equal(pr_p$xcheckout_geo[3L], 0.0) # 60 impossible in 1 dart
  expect_gt(pr_p$xcheckout_geo[4L], 0.0) # 100 possible in 2 darts (T20 D20)
  expect_equal(pr_p$xcheckout_geo[5L], 0.0) # 99 impossible in 2 darts
  expect_equal(pr_p$xcheckout_geo[6L], 0.0) # 170 impossible in 2 darts
})

test_that("compute_daily_causal_visit_skills enforces strict zero-future and zero-same-day peek", {
  v <- make_synthetic_pbp_visits(n_dates = 6L, seed = 202L)
  geo <- fit_visit_quality_geo(v)
  vg  <- predict_visit_quality_geo(v, geo)

  sk1 <- compute_daily_causal_visit_skills(vg)

  # First date for every player must have exact zero prior history
  d1 <- min(vg$match_date)
  sk_d1 <- sk1[match_date == d1]
  expect_true(all(sk_d1$soae_eb_pre == 0.0))
  expect_true(all(sk_d1$coae_eb_pre == 0.0))
  expect_true(all(sk_d1$n_sc_prior == 0.0))
  expect_true(all(sk_d1$n_co_prior == 0.0))

  # Mutating ALL visits on date >= d_cut must NOT change skills on dates <= d_cut!
  d_cut <- sort(unique(vg$match_date))[4L]
  vg_mut <- data.table::copy(vg)
  vg_mut[match_date >= d_cut, `:=`(soae_visit = soae_visit + 50.0, coae_visit = 0.5)]
  sk2 <- compute_daily_causal_visit_skills(vg_mut)

  expect_equal(sk1[match_date <= d_cut]$soae_eb_pre, sk2[match_date <= d_cut]$soae_eb_pre, tolerance = 1e-15)
  expect_equal(sk1[match_date <= d_cut]$coae_eb_pre, sk2[match_date <= d_cut]$coae_eb_pre, tolerance = 1e-15)
  # Date strictly AFTER d_cut MUST reflect the mutation
  expect_gt(mean(sk2[match_date > d_cut]$soae_eb_pre), mean(sk1[match_date > d_cut]$soae_eb_pre) + 5.0)
})

test_that("Track B xscore_full/xcheckout_full beats Track A OOS while Track A SOAE/COAE ranks true skill", {
  v <- make_synthetic_pbp_visits(n_dates = 12L, seed = 303L)
  cut_date <- sort(unique(v$match_date))[7L]
  v_tr <- v[v$match_date < cut_date, ]
  v_te <- v[v$match_date >= cut_date, ]

  geo <- fit_visit_quality_geo(v_tr)
  v_all_geo <- predict_visit_quality_geo(v, geo)
  skills <- compute_daily_causal_visit_skills(v_all_geo)

  v_tr_g <- v_all_geo[match_date < cut_date]
  idx_tr <- match(paste(as.Date(v_tr_g$match_date), v_tr_g$player_key, sep = "|"),
                  paste(skills$match_date, skills$player_key, sep = "|"))
  v_tr_g[, `:=`(
    soae_eb_pre = skills$soae_eb_pre[idx_tr],
    coae_eb_pre = skills$coae_eb_pre[idx_tr],
    avg_skill_pre = skills$avg_skill_pre[idx_tr]
  )]
  full_mdl <- fit_visit_quality_full(v_tr_g, geo)
  pred_te <- predict_visit_quality_full(v_all_geo[match_date >= cut_date], full_mdl, player_skills = skills)

  # Bogey scores remain exact 0.0 under Track B
  expect_true(all(pred_te[score_before %in% BOGEY_SCORES]$xcheckout_full == 0.0))

  # Track B beats Track A on OOS Scoring RMSE and Checkout LogLoss
  sc_te <- pred_te[!is.na(xscore_geo) & !is.na(xscore_full)]
  rmse_a <- sqrt(mean((sc_te$turn_score - sc_te$xscore_geo)^2))
  rmse_b <- sqrt(mean((sc_te$turn_score - sc_te$xscore_full)^2))
  expect_lt(rmse_b, rmse_a)

  co_te <- pred_te[!is.na(coae_visit)]
  y_co <- as.numeric(co_te$is_checkout)
  ll_a <- -mean(y_co * log(pmax(1e-9, co_te$xcheckout_geo)) + (1 - y_co) * log(pmax(1e-9, 1 - co_te$xcheckout_geo)))
  ll_b <- -mean(y_co * log(pmax(1e-9, co_te$xcheckout_full)) + (1 - y_co) * log(pmax(1e-9, 1 - co_te$xcheckout_full)))
  expect_lt(ll_b, ll_a)

  # Track A leaderboard cleanly ranks true ace_scorer #1 on SOAE and clutch_finisher #1 on COAE
  lb <- summarize_player_visit_quality(pred_te, min_scoring_visits = 20L, min_co_attempts = 10L)
  expect_equal(lb$top_scorers$player_key[1L], "ace_scorer")
  expect_equal(lb$top_finishers$player_key[1L], "clutch_finisher")
})
