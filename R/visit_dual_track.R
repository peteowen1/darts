#' Dual-Track Visit Quality (`xscore_geo`/`xcheckout_geo` vs `xscore_full`/`xcheckout_full`)
#'
#' Implements the Dual-Track visit-quality modeling architecture for 501 Darts:
#' - **Track A (`xscore_geo`, `xcheckout_geo`)**: Strictly player-blind expected
#'   visit score (for `score_before > 170`, including setup-zone geometry `171..220`)
#'   and expected checkout probability (for `score_before <= 170`, exact `0` on
#'   bogey numbers, conditioned on exact remaining score, opponent remaining
#'   score / pressure / layup state, throw-first indicator, and visit number).
#'   Powers fair **Scoring Above Expected (`SOAE`)** and **Checkout Above Expected
#'   (`COAE`)** player ratings with zero skill absorption.
#' - **Track B (`xscore_full`, `xcheckout_full`)**: Anchors directly on Track A
#'   and adds strictly causal pre-match player scoring (`soae_eb`, `avg_skill`)
#'   and finishing (`coae_eb`, treble+double `avg_skill` interaction) skills with
#'   Empirical Bayes shrinkage and zero future peek. Powers sharp live visit
#'   expectations and match simulations.
#'
#' @name visit-dual-track
NULL

#' Map scoring-phase `score_before` (> 170) to setup/open geometry bands
#' @keywords internal
.scoring_score_band <- function(score_before) {
  sb <- as.integer(score_before)
  data.table::fcase(
    sb <= 175L, "01_171_175",
    sb <= 180L, "02_176_180",
    sb <= 190L, "03_181_190",
    sb <= 200L, "04_191_200",
    sb <= 210L, "05_201_210",
    sb <= 220L, "06_211_220",
    sb <= 260L, "07_221_260",
    sb <= 350L, "08_261_350",
    sb <= 500L, "09_351_500",
    default = "10_501"
  )
}

#' Map finishable checkout `score_before` (2..170) to coarse interaction bands
#' @keywords internal
.checkout_coarse_band <- function(score_before) {
  sb <- as.integer(score_before)
  data.table::fcase(
    sb <= 40L & (sb %% 2L == 0L), "1_even_le40",
    sb <= 40L, "2_odd_le40",
    sb <= 60L, "3_41_60",
    sb <= 100L, "4_61_100",
    sb <= 130L, "5_101_130",
    default = "6_131_170"
  )
}

#' Map opponent remaining score to pressure / layup zones
#' @keywords internal
.opp_pressure_zone <- function(opp_score) {
  os <- as.integer(opp_score)
  data.table::fcase(
    is.na(os) | os > 170L, "4_opp_gt170",
    os <= 40L, "1_opp_le40",
    os <= 100L, "2_opp_41_100",
    default = "3_opp_101_170"
  )
}

#' Ensure chronological visit ordering and `opp_score_before` column
#' @keywords internal
.prepare_visits_context <- function(visits) {
  dt <- data.table::as.data.table(data.table::copy(visits))
  if (nrow(dt) == 0L) return(dt)

  if (!("opp_score_before" %in% names(dt))) {
    if (all(c("match_id", "leg_index", "turn_index", "is_starter", "score_after") %in% names(dt))) {
      dt[, .orig_row := seq_len(.N)]
      dt[, .is_st_ord := as.integer(!is.na(is_starter) & is_starter)]
      data.table::setorder(dt, match_id, leg_index, turn_index, -.is_st_ord, .orig_row)
      dt[, opp_score_before := data.table::shift(score_after, 1L, fill = 501L), by = .(match_id, leg_index)]
      dt[, c(".orig_row", ".is_st_ord") := NULL]
    } else {
      dt[, opp_score_before := 501L]
    }
  }
  if (!("darts_in_hand" %in% names(dt))) {
    dt[, darts_in_hand := 3L]
  }
  dt
}

#' Fit Track A (Player-Blind) Visit Quality Models (`xscore_geo` & `xcheckout_geo`)
#'
#' Fits strictly player-blind tour-average models for:
#' 1. **Scoring visits (`score_before > 170`)**: EB-shrunk setup/open geometry
#'    baseline by `score_before` band plus opponent finish-pressure and throw-first
#'    adjustments (`include_turn_index_sc = FALSE` by default so slow-leg selection
#'    does not absorb player scoring skill from `SOAE`).
#' 2. **Checkout attempts (`score_before <= 170`, non-bogey)**: Anchored on
#'    [fit_checkout_curve()] exact `score_before` log-odds (`offset`) plus a
#'    calibrated player-blind logistic GLM for `co_band * opp_zone`, `is_starter`,
#'    and visit number (`turn_index`). Returns exact `0.0` on bogey numbers
#'    (`169, 168, 166, 165, 163, 162, 159`) and `score_before <= 1`.
#'
#' @param visits Tibble/data.table of training visits from [dc_match_pbp()].
#' @param prior_n_co Empirical Bayes shrinkage weight for [fit_checkout_curve()]
#'   (default `25`).
#' @param prior_n_sc Empirical Bayes shrinkage weight for scoring geometry bands
#'   (default `50`).
#' @param include_turn_index_sc Logical; whether to include `turn_index` in the
#'   Track A scoring model (default `FALSE` to prevent between-player skill
#'   absorption in `SOAE`).
#' @return An object of class `"darts_visit_geo_model"`.
#' @export
fit_visit_quality_geo <- function(visits,
                                  prior_n_co = 25,
                                  prior_n_sc = 50,
                                  include_turn_index_sc = FALSE) {
  dt <- .prepare_visits_context(visits)
  if (nrow(dt) == 0L) cli::cli_abort("Cannot fit visit quality model on empty visits.")

  # --- 1. Scoring Model (score_before > 170) ---
  sc <- dt[!is.na(score_before) & score_before > 170L &
             !is.na(turn_score) & turn_score >= 0L & turn_score <= 180L]
  tour_sc_mean <- if (nrow(sc) > 0L) mean(sc$turn_score) else 98.5
  tour_sc_sd   <- if (nrow(sc) > 10L) stats::sd(sc$turn_score) else 38.4

  sc_bands <- c("01_171_175", "02_176_180", "03_181_190", "04_191_200",
                "05_201_210", "06_211_220", "07_221_260", "08_261_350",
                "09_351_500", "10_501")
  if (nrow(sc) >= 100L) {
    sc[, `:=`(
      sb_band       = .scoring_score_band(score_before),
      opp_on_fin    = as.numeric(!is.na(opp_score_before) & opp_score_before <= 170L &
                                   !(opp_score_before %in% BOGEY_SCORES)),
      opp_on_dbl    = as.numeric(!is.na(opp_score_before) & opp_score_before <= 40L &
                                   (opp_score_before %% 2L == 0L)),
      is_starter_n  = as.numeric(!is.na(is_starter) & is_starter),
      ti_c          = pmin(6L, pmax(1L, as.integer(data.table::fcoalesce(turn_index, 1L)))) - 2.0
    )]
    b_tbl <- sc[, .(n = .N, sum_y = sum(turn_score)), by = sb_band]
    band_means <- stats::setNames(rep(tour_sc_mean, length(sc_bands)), sc_bands)
    for (k in seq_len(nrow(b_tbl))) {
      bn <- b_tbl$sb_band[k]
      band_means[[bn]] <- (b_tbl$sum_y[k] + prior_n_sc * tour_sc_mean) / (b_tbl$n[k] + prior_n_sc)
    }
    sc[, base_geo := unname(band_means[sb_band])]
    sc[, y_res := turn_score - base_geo]

    sc_form <- if (isTRUE(include_turn_index_sc)) {
      y_res ~ opp_on_fin + opp_on_dbl + is_starter_n + ti_c
    } else {
      y_res ~ opp_on_fin + opp_on_dbl + is_starter_n
    }
    sc_lm <- stats::lm(sc_form, data = sc)
    sc_coef <- stats::coef(sc_lm)
    sc_coef[!is.finite(sc_coef)] <- 0.0
  } else {
    band_means <- stats::setNames(rep(tour_sc_mean, length(sc_bands)), sc_bands)
    sc_coef <- c("(Intercept)" = 0.0, opp_on_fin = 0.0, opp_on_dbl = 0.0, is_starter_n = 0.0)
  }

  # --- 2. Checkout Model (score_before <= 170, finishable) ---
  co_curve <- fit_checkout_curve(dt, prior_n = prior_n_co)
  base_co_lut <- numeric(170L)
  base_co_lut[co_curve$score_before] <- co_curve$exp_checkout_prob
  base_co_lut[BOGEY_SCORES] <- 0.0
  base_co_lut[1L] <- 0.0

  co <- dt[!is.na(score_before) & score_before >= 2L & score_before <= 170L &
             !(score_before %in% BOGEY_SCORES) & !is.na(is_checkout)]
  co_glm <- NULL
  co_band_levels <- c("1_even_le40", "2_odd_le40", "3_41_60", "4_61_100", "5_101_130", "6_131_170")
  opp_zone_levels <- c("1_opp_le40", "2_opp_41_100", "3_opp_101_170", "4_opp_gt170")

  if (nrow(co) >= 200L) {
    co_df <- data.frame(
      y            = as.integer(co$is_checkout),
      off_logit    = stats::qlogis(pmin(0.995, pmax(0.0005, base_co_lut[co$score_before]))),
      co_band      = factor(.checkout_coarse_band(co$score_before), levels = co_band_levels),
      opp_zone     = factor(.opp_pressure_zone(co$opp_score_before), levels = opp_zone_levels),
      is_starter_n = as.numeric(!is.na(co$is_starter) & co$is_starter),
      ti_c         = pmin(7L, pmax(3L, as.integer(data.table::fcoalesce(co$turn_index, 5L)))) - 5.0
    )
    co_glm <- tryCatch(
      suppressWarnings(stats::glm(
        y ~ co_band * opp_zone + is_starter_n + ti_c + stats::offset(off_logit),
        data = co_df,
        family = stats::binomial()
      )),
      error = function(e) NULL
    )
    # Strip bulky training matrices/data so model object stays lightweight
    if (!is.null(co_glm)) {
      co_glm$y <- NULL
      co_glm$model <- NULL
      co_glm$residuals <- NULL
      co_glm$fitted.values <- NULL
      co_glm$effects <- NULL
      co_glm$linear.predictors <- NULL
      co_glm$weights <- NULL
      co_glm$prior.weights <- NULL
      co_glm$data <- NULL
      co_glm$qr$qr <- co_glm$qr$qr[1L, , drop = FALSE]
    }
  }

  structure(
    list(
      tour_sc_mean = tour_sc_mean,
      tour_sc_sd = tour_sc_sd,
      band_means = band_means,
      sc_coef = sc_coef,
      include_turn_index_sc = isTRUE(include_turn_index_sc),
      checkout_curve = co_curve,
      base_co_lut = base_co_lut,
      co_glm = co_glm,
      co_band_levels = co_band_levels,
      opp_zone_levels = opp_zone_levels,
      n_train_scoring = nrow(sc),
      n_train_checkout = nrow(co)
    ),
    class = "darts_visit_geo_model"
  )
}

#' Predict Track A (Player-Blind) Visit Quality (`xscore_geo` & `xcheckout_geo`)
#'
#' Adds strictly player-blind expected visit score (`xscore_geo` for
#' `score_before > 170`), expected checkout probability (`xcheckout_geo` for
#' `score_before <= 170`, exact `0.0` on bogeys and infeasible `darts_in_hand`),
#' and per-visit attribution residuals `soae_visit` (`turn_score - xscore_geo`)
#' and `coae_visit` (`is_checkout - xcheckout_geo`).
#'
#' @param visits Tibble/data.table of visits.
#' @param geo_model A `"darts_visit_geo_model"` from [fit_visit_quality_geo()].
#' @return A `data.table` with `opp_score_before`, `xscore_geo`, `xcheckout_geo`,
#'   `soae_visit`, and `coae_visit`.
#' @export
predict_visit_quality_geo <- function(visits, geo_model) {
  dt <- .prepare_visits_context(visits)
  n <- nrow(dt)
  if (n == 0L) return(dt)

  sb <- as.integer(dt$score_before)
  os <- as.integer(dt$opp_score_before)
  st <- as.numeric(!is.na(dt$is_starter) & dt$is_starter)
  ti <- as.integer(data.table::fcoalesce(dt$turn_index, 1L))
  dh <- as.integer(data.table::fcoalesce(dt$darts_in_hand, 3L))

  # 1. Track A Scoring (score_before > 170)
  xscore_geo <- rep(NA_real_, n)
  m_sc <- !is.na(sb) & sb > 170L
  if (any(m_sc)) {
    bn <- .scoring_score_band(sb[m_sc])
    base_v <- unname(geo_model$band_means[bn])
    opp_fin <- as.numeric(!is.na(os[m_sc]) & os[m_sc] <= 170L & !(os[m_sc] %in% BOGEY_SCORES))
    opp_dbl <- as.numeric(!is.na(os[m_sc]) & os[m_sc] <= 40L & (os[m_sc] %% 2L == 0L))
    cf <- geo_model$sc_coef
    adj <- (cf[["(Intercept)"]] %||% 0.0) +
      (cf[["opp_on_fin"]] %||% 0.0) * opp_fin +
      (cf[["opp_on_dbl"]] %||% 0.0) * opp_dbl +
      (cf[["is_starter_n"]] %||% 0.0) * st[m_sc]
    if (isTRUE(geo_model$include_turn_index_sc) && "ti_c" %in% names(cf)) {
      adj <- adj + cf[["ti_c"]] * (pmin(6L, pmax(1L, ti[m_sc])) - 2.0)
    }
    xscore_geo[m_sc] <- pmax(0.0, pmin(180.0, base_v + adj))
  }

  # 2. Track A Checkout (score_before <= 170)
  xcheckout_geo <- rep(NA_real_, n)
  m_le170 <- !is.na(sb) & sb <= 170L
  if (any(m_le170)) {
    # Bogey scores and <= 1 have exact 0 checkout probability
    xcheckout_geo[m_le170] <- 0.0
    m_fin <- m_le170 & sb >= 2L & !(sb %in% BOGEY_SCORES)
    if (any(m_fin)) {
      sb_f <- sb[m_fin]
      p_base <- pmin(0.995, pmax(0.0005, geo_model$base_co_lut[sb_f]))
      off_l <- stats::qlogis(p_base)

      if (!is.null(geo_model$co_glm)) {
        cb_raw <- .checkout_coarse_band(sb_f)
        oz_raw <- .opp_pressure_zone(os[m_fin])
        seen_cb <- geo_model$co_glm$xlevels[["co_band"]]
        seen_oz <- geo_model$co_glm$xlevels[["opp_zone"]]
        in_xlev <- (cb_raw %in% seen_cb) & (oz_raw %in% seen_oz)
        p_hat <- p_base
        if (any(in_xlev)) {
          nd <- data.frame(
            off_logit    = off_l[in_xlev],
            co_band      = factor(cb_raw[in_xlev], levels = seen_cb),
            opp_zone     = factor(oz_raw[in_xlev], levels = seen_oz),
            is_starter_n = st[m_fin][in_xlev],
            ti_c         = pmin(7L, pmax(3L, ti[m_fin][in_xlev])) - 5.0
          )
          eta <- suppressWarnings(as.numeric(stats::predict(geo_model$co_glm, newdata = nd, type = "link")))
          eta[!is.finite(eta)] <- off_l[in_xlev][!is.finite(eta)]
          p_hat[in_xlev] <- stats::plogis(eta)
        }
      } else {
        p_hat <- p_base
      }

      # Exact darts-in-hand feasibility & scaling when caller passes 1L or 2L darts
      dh_f <- dh[m_fin]
      if (any(dh_f < 3L)) {
        # 1 dart: only even <= 40 or 50 (bull) is finishable
        is_1d_ok <- (sb_f == 50L) | (sb_f <= 40L & (sb_f %% 2L == 0L))
        # 2 darts: max 110 (excluding 99, 102, 103, 105, 106, 108, 109)
        no_2d <- c(99L, 102L, 103L, 105L, 106L, 108L, 109L)
        is_2d_ok <- sb_f <= 110L & !(sb_f %in% no_2d)

        m1 <- dh_f == 1L
        if (any(m1)) {
          # Convert 3-dart double prob to ~1-dart prob: 1 - (1 - p)^(1/2.5)
          p_1d <- 1.0 - (1.0 - p_hat[m1])^(1.0 / 2.5)
          p_hat[m1] <- ifelse(is_1d_ok[m1], p_1d, 0.0)
        }
        m2 <- dh_f == 2L
        if (any(m2)) {
          p_2d <- ifelse(sb_f[m2] <= 40L & (sb_f[m2] %% 2L == 0L),
                         1.0 - (1.0 - p_hat[m2])^(2.0 / 2.5),
                         p_hat[m2] * 0.72)
          p_hat[m2] <- ifelse(is_2d_ok[m2], p_2d, 0.0)
        }
      }

      xcheckout_geo[m_fin] <- pmin(0.999, pmax(0.0, p_hat))
    }
  }

  dt[, `:=`(
    xscore_geo    = xscore_geo,
    xcheckout_geo = xcheckout_geo
  )]

  if ("turn_score" %in% names(dt)) {
    dt[, soae_visit := data.table::fifelse(!is.na(xscore_geo) & !is.na(turn_score),
                                           as.numeric(turn_score) - xscore_geo, NA_real_)]
  }
  if ("is_checkout" %in% names(dt)) {
    is_fin <- !is.na(sb) & sb >= 2L & sb <= 170L & !(sb %in% BOGEY_SCORES)
    dt[, coae_visit := data.table::fifelse(is_fin & !is.na(is_checkout),
                                           as.numeric(is_checkout) - xcheckout_geo, NA_real_)]
  }

  dt
}

#' Compute Strictly Causal Daily Pre-Match Player Visit Skills (Zero Future Peek)
#'
#' Computes, for every `(match_date, player_key)` appearing in `visits_geo`,
#' strictly pre-match (`< match_date`) time-decayed Empirical Bayes player skills:
#' - `soae_eb_pre`: two-horizon (`35%` 45d + `65%` 365d) EB-shrunk Scoring Above
#'   Expected (pts/visit above `xscore_geo`), shrunk toward `0` with `prior_visits_sc`.
#' - `coae_eb_pre`: 300d-decayed EB-shrunk Checkout Above Expected (prob excess
#'   above `xcheckout_geo`), shrunk toward `0` with `prior_att_co`.
#' - `avg_skill_pre`: strictly causal pre-match time-decayed 3DA from `matches`
#'   (shrunk toward tour-tier prior `prior_legs_avg = 60`), providing a cold-start
#'   prior even for players with 0 prior PBP visits.
#'
#' Runs chronologically in O(N_dates) using exact exponential recurrence
#' (processes 1.37M visits across 15,000+ matches in < 1 second!).
#'
#' @param visits_geo `data.table`/tibble already scored by [predict_visit_quality_geo()]
#'   containing `match_id`, `match_date`, `player_key`, `soae_visit`, `coae_visit`.
#' @param matches Optional match archive (`match_date`, `tier`, `p1_key`, `p2_key`,
#'   `p1_score`, `p2_score`, `p1_avg`, `p2_avg`, `is_sets`) for causal `avg_skill_pre`.
#' @param prior_visits_sc EB shrinkage weight for `soae_eb_pre` (default `45`).
#' @param prior_att_co EB shrinkage weight for `coae_eb_pre` (default `100`,
#'   matching `DARTS_DEFAULTS$prior_attempts_checkout`).
#' @param half_life_fast Fast scoring decay half-life in days (default `45`).
#' @param half_life_slow Slow scoring decay half-life in days (default `365`).
#' @param half_life_co Checkout skill decay half-life in days (default `300`).
#' @param default_3da Fallback prior 3DA for unseen players (default `85.0`).
#' @return A `data.table` keyed by `(match_date, player_key)` with strictly
#'   causal pre-match `soae_eb_pre`, `coae_eb_pre`, `n_sc_prior`, `n_co_prior`,
#'   and `avg_skill_pre`.
#' @export
compute_daily_causal_visit_skills <- function(visits_geo,
                                              matches = NULL,
                                              prior_visits_sc = 45,
                                              prior_att_co = 100,
                                              half_life_fast = 45,
                                              half_life_slow = 365,
                                              half_life_co = 300,
                                              default_3da = 85.0) {
  vdt <- data.table::as.data.table(visits_geo)
  if (!("match_date" %in% names(vdt))) {
    cli::cli_abort("visits_geo must include a `match_date` column.")
  }
  vdt <- vdt[!is.na(match_date) & !is.na(player_key) & nzchar(player_key)]

  # Aggregate visits to daily (player_key, match_date) sufficient statistics
  daily_v <- vdt[, .(
    n_sc    = sum(!is.na(soae_visit)),
    sum_so  = sum(soae_visit, na.rm = TRUE),
    n_co    = sum(!is.na(coae_visit)),
    sum_co  = sum(coae_visit, na.rm = TRUE)
  ), by = .(player_key, match_date = as.Date(match_date))]
  data.table::setorder(daily_v, player_key, match_date)

  # Exact chronological exponential-decay recurrence per player (strictly < match_date!)
  lam_f <- log(2) / half_life_fast
  lam_s <- log(2) / half_life_slow
  lam_c <- log(2) / half_life_co

  calc_causal_pl <- function(d_num, n_sc, sum_so, n_co, sum_co) {
    k <- length(d_num)
    soae_pre <- numeric(k)
    coae_pre <- numeric(k)
    n_sc_pre <- numeric(k)
    n_co_pre <- numeric(k)

    # Running decayed totals strictly BEFORE date i
    nf <- 0.0; sf <- 0.0
    ns <- 0.0; ss <- 0.0
    nc <- 0.0; sc <- 0.0
    prev_d <- d_num[1L]

    for (i in seq_len(k)) {
      dt_d <- max(0.0, d_num[i] - prev_d)
      if (dt_d > 0.0) {
        df <- exp(-lam_f * dt_d)
        ds <- exp(-lam_s * dt_d)
        dc <- exp(-lam_c * dt_d)
        nf <- nf * df; sf <- sf * df
        ns <- ns * ds; ss <- ss * ds
        nc <- nc * dc; sc <- sc * dc
      }
      w_sc <- 0.35 * nf + 0.65 * ns
      s_sc <- 0.35 * sf + 0.65 * ss
      soae_pre[i] <- s_sc / (w_sc + prior_visits_sc)
      coae_pre[i] <- sc / (nc + prior_att_co)
      n_sc_pre[i] <- w_sc
      n_co_pre[i] <- nc

      # Update AFTER recording pre-day state (zero same-day peek!)
      nf <- nf + n_sc[i]; sf <- sf + sum_so[i]
      ns <- ns + n_sc[i]; ss <- ss + sum_so[i]
      nc <- nc + n_co[i]; sc <- sc + sum_co[i]
      prev_d <- d_num[i]
    }
    list(soae_eb_pre = soae_pre, coae_eb_pre = coae_pre,
         n_sc_prior = n_sc_pre, n_co_prior = n_co_pre)
  }

  daily_v[, c("soae_eb_pre", "coae_eb_pre", "n_sc_prior", "n_co_prior") :=
            calc_causal_pl(as.numeric(match_date), n_sc, sum_so, n_co, sum_co),
          by = player_key]

  res <- daily_v[, .(player_key, match_date, soae_eb_pre, coae_eb_pre, n_sc_prior, n_co_prior)]

  # Optional strictly causal pre-match 3DA from full match archive (< match_date)
  if (!is.null(matches) && nrow(matches) > 0L) {
    mdt <- data.table::as.data.table(matches)
    mdt <- mdt[!is.na(match_date) & !is.na(p1_key) & !is.na(p2_key)]
    is_s <- if ("is_sets" %in% names(mdt)) as.logical(mdt$is_sets) else rep(FALSE, nrow(mdt))
    legs_m <- pmax(1.0, data.table::fcoalesce(
      data.table::fifelse(is_s, (as.numeric(mdt$p1_score) + as.numeric(mdt$p2_score)) * 4.0,
                          as.numeric(mdt$p1_score) + as.numeric(mdt$p2_score)),
      6.0
    ))
    stage_w <- DARTS_DEFAULTS$tier_stage_weight
    prior_lut <- DARTS_DEFAULTS$tier_prior_3da
    tw_m <- data.table::fcoalesce(unname(stage_w[as.character(mdt$tier)]), 0.70)
    pr_m <- data.table::fcoalesce(unname(prior_lut[as.character(mdt$tier)]), default_3da)
    tourn_c <- if ("tournament" %in% names(mdt)) as.character(mdt$tournament) else rep("", nrow(mdt))
    dido_add <- ifelse(tourn_c %in% DARTS_DEFAULTS$dido_tournaments, DARTS_DEFAULTS$dido_avg_offset, 0.0)
    pc_off <- ifelse(as.character(mdt$tier) == "players_championship", -0.50, 0.0)

    long_m <- data.table::rbindlist(list(
      data.table::data.table(
        player_key = mdt$p1_key, match_date = as.Date(mdt$match_date),
        avg = as.numeric(mdt$p1_avg) + dido_add + pc_off,
        w_l = legs_m * tw_m, tier_pr = pr_m
      ),
      data.table::data.table(
        player_key = mdt$p2_key, match_date = as.Date(mdt$match_date),
        avg = as.numeric(mdt$p2_avg) + dido_add + pc_off,
        w_l = legs_m * tw_m, tier_pr = pr_m
      )
    ))
    long_m <- long_m[!is.na(player_key) & nzchar(player_key) & is.finite(avg) & avg >= 40 & avg <= 135]
    daily_m <- long_m[, .(
      w_day = sum(w_l),
      wa_day = sum(w_l * avg),
      pr_day = mean(tier_pr)
    ), by = .(player_key, match_date)]

    # Union with target (player_key, match_date) dates so every PBP date gets an exact causal value
    need_dates <- res[, .(player_key, match_date)]
    daily_m <- merge(daily_m, need_dates, by = c("player_key", "match_date"), all = TRUE)
    daily_m[is.na(w_day), `:=`(w_day = 0.0, wa_day = 0.0)]
    data.table::setorder(daily_m, player_key, match_date)

    lam_3f <- log(2) / 48.6   # 0.27 * 180d (matches estimate_player_ratings)
    lam_3s <- log(2) / 239.4  # 1.33 * 180d
    prior_l <- DARTS_DEFAULTS$prior_legs_avg

    calc_causal_3da <- function(d_num, w_day, wa_day, pr_day) {
      k <- length(d_num)
      avg_pre <- numeric(k)
      wf <- 0.0; af <- 0.0
      ws <- 0.0; as_ <- 0.0
      pr_run <- default_3da
      has_pr <- FALSE
      prev_d <- d_num[1L]

      for (i in seq_len(k)) {
        dt_d <- max(0.0, d_num[i] - prev_d)
        if (dt_d > 0.0) {
          df <- exp(-lam_3f * dt_d)
          ds <- exp(-lam_3s * dt_d)
          wf <- wf * df; af <- af * df
          ws <- ws * ds; as_ <- as_ * ds
        }
        w_tot <- 0.35 * wf + 0.65 * ws
        a_tot <- 0.35 * af + 0.65 * as_
        pr_use <- if (has_pr) pr_run else default_3da
        avg_pre[i] <- (a_tot + prior_l * pr_use) / (w_tot + prior_l)

        if (w_day[i] > 0.0) {
          wf <- wf + w_day[i]; af <- af + wa_day[i]
          ws <- ws + w_day[i]; as_ <- as_ + wa_day[i]
          if (is.finite(pr_day[i])) {
            pr_run <- if (has_pr) 0.85 * pr_run + 0.15 * pr_day[i] else pr_day[i]
            has_pr <- TRUE
          }
        }
        prev_d <- d_num[i]
      }
      avg_pre
    }

    daily_m[, avg_skill_pre := calc_causal_3da(as.numeric(match_date), w_day, wa_day, pr_day),
            by = player_key]
    res <- merge(res, daily_m[, .(player_key, match_date, avg_skill_pre)],
                 by = c("player_key", "match_date"), all.x = TRUE, sort = FALSE)
  } else {
    res[, avg_skill_pre := default_3da]
  }

  res[, avg_skill_pre := data.table::fcoalesce(avg_skill_pre, default_3da)]
  data.table::setkey(res, match_date, player_key)
  res
}

#' Fit Track B (Causal Player-Aware) Visit Quality Models (`xscore_full` & `xcheckout_full`)
#'
#' Anchors strictly on Track A (`xscore_geo` / `qlogis(xcheckout_geo)`) and fits
#' regularized additive residual heads on strictly causal pre-match player skills
#' (`soae_eb_pre`, `coae_eb_pre`, `avg_skill_pre`).
#'
#' @param visits_train `data.table`/tibble of training visits already scored with
#'   Track A (`xscore_geo`, `xcheckout_geo`) and joined with strictly causal
#'   pre-match skills (`soae_eb_pre`, `coae_eb_pre`, `avg_skill_pre`).
#' @param geo_model A `"darts_visit_geo_model"` from [fit_visit_quality_geo()].
#' @return An object of class `"darts_visit_full_model"`.
#' @export
fit_visit_quality_full <- function(visits_train, geo_model) {
  dt <- data.table::as.data.table(visits_train)
  if (!all(c("xscore_geo", "xcheckout_geo") %in% names(dt))) {
    dt <- predict_visit_quality_geo(dt, geo_model)
  }

  ref_3da <- mean(dt$avg_skill_pre, na.rm = TRUE)
  if (!is.finite(ref_3da)) ref_3da <- 88.0

  # 1. Track B Scoring Head: actual - xscore_geo ~ soae_eb_pre + (avg_skill_pre - ref_3da)
  sc <- dt[!is.na(xscore_geo) & !is.na(turn_score) & is.finite(soae_eb_pre) & is.finite(avg_skill_pre)]
  if (nrow(sc) >= 200L) {
    sc_df <- data.frame(
      y_res = as.numeric(sc$turn_score) - sc$xscore_geo,
      soae_eb_pre = sc$soae_eb_pre,
      d3da = sc$avg_skill_pre - ref_3da
    )
    sc_fit <- stats::lm(y_res ~ soae_eb_pre + d3da, data = sc_df)
    sc_cf <- stats::coef(sc_fit)
    sc_cf[!is.finite(sc_cf)] <- 0.0
  } else {
    sc_cf <- c("(Intercept)" = 0.0, soae_eb_pre = 0.85, d3da = 0.55)
  }

  # 2. Track B Checkout Head: logit(p_full) = logit(xcheckout_geo) + b0 + b_coae*coae_eb_pre +
  #    b_3da*d3da + b_3da_hi*d3da*I(score_before > 40)
  sb <- as.integer(dt$score_before)
  co <- dt[!is.na(sb) & sb >= 2L & sb <= 170L & !(sb %in% BOGEY_SCORES) &
             !is.na(is_checkout) & !is.na(xcheckout_geo) & xcheckout_geo > 0 &
             is.finite(coae_eb_pre) & is.finite(avg_skill_pre)]
  if (nrow(co) >= 200L) {
    co_df <- data.frame(
      y = as.integer(co$is_checkout),
      off_l = stats::qlogis(pmin(0.995, pmax(0.0005, co$xcheckout_geo))),
      coae_eb_pre = co$coae_eb_pre,
      d3da = co$avg_skill_pre - ref_3da,
      d3da_hi = (co$avg_skill_pre - ref_3da) * as.numeric(co$score_before > 40L)
    )
    co_fit <- stats::glm(
      y ~ coae_eb_pre + d3da + d3da_hi + stats::offset(off_l),
      data = co_df,
      family = stats::binomial()
    )
    co_cf <- stats::coef(co_fit)
    co_cf[!is.finite(co_cf)] <- 0.0
  } else {
    co_cf <- c("(Intercept)" = 0.0, coae_eb_pre = 3.5, d3da = 0.015, d3da_hi = 0.020)
  }

  structure(
    list(
      geo_model = geo_model,
      ref_3da = ref_3da,
      sc_coef = sc_cf,
      co_coef = co_cf,
      n_train_scoring = nrow(sc),
      n_train_checkout = nrow(co)
    ),
    class = "darts_visit_full_model"
  )
}

#' Predict Track B (Causal Player-Aware) Visit Quality (`xscore_full` & `xcheckout_full`)
#'
#' Computes Track A (`xscore_geo`, `xcheckout_geo`) if not already present, joins
#' strictly causal pre-match player skills if supplied, and predicts Track B
#' (`xscore_full`, `xcheckout_full`) plus Track B residuals (`resid_score_full`,
#' `resid_co_full`). Bogey scores always receive exact `xcheckout_full == 0.0`.
#'
#' @param visits Tibble/data.table of visits.
#' @param full_model A `"darts_visit_full_model"` from [fit_visit_quality_full()].
#' @param player_skills Optional pre-match causal skill table keyed by
#'   `(match_date, player_key)` or `(player_key)` with `soae_eb_pre`,
#'   `coae_eb_pre`, `avg_skill_pre`.
#' @return A `data.table` with both Track A and Track B visit quality predictions.
#' @export
predict_visit_quality_full <- function(visits, full_model, player_skills = NULL) {
  dt <- data.table::as.data.table(data.table::copy(visits))
  if (!all(c("xscore_geo", "xcheckout_geo") %in% names(dt))) {
    dt <- predict_visit_quality_geo(dt, full_model$geo_model)
  }

  if (!is.null(player_skills)) {
    ps <- data.table::as.data.table(player_skills)
    if (all(c("match_date", "player_key") %in% names(ps)) && "match_date" %in% names(dt)) {
      dt[, .md_join := as.Date(match_date)]
      ps_j <- unique(ps[, .(match_date = as.Date(match_date), player_key,
                            soae_eb_pre, coae_eb_pre, avg_skill_pre)],
                     by = c("match_date", "player_key"))
      idx <- match(paste(dt$.md_join, dt$player_key, sep = "|"),
                   paste(ps_j$match_date, ps_j$player_key, sep = "|"))
      dt[, `:=`(
        soae_eb_pre   = data.table::fcoalesce(ps_j$soae_eb_pre[idx], 0.0),
        coae_eb_pre   = data.table::fcoalesce(ps_j$coae_eb_pre[idx], 0.0),
        avg_skill_pre = data.table::fcoalesce(ps_j$avg_skill_pre[idx], full_model$ref_3da)
      )]
      dt[, .md_join := NULL]
    } else if ("player_key" %in% names(ps)) {
      ps_j <- unique(ps[, .(player_key, soae_eb_pre, coae_eb_pre, avg_skill_pre)], by = "player_key")
      idx <- match(dt$player_key, ps_j$player_key)
      dt[, `:=`(
        soae_eb_pre   = data.table::fcoalesce(ps_j$soae_eb_pre[idx], 0.0),
        coae_eb_pre   = data.table::fcoalesce(ps_j$coae_eb_pre[idx], 0.0),
        avg_skill_pre = data.table::fcoalesce(ps_j$avg_skill_pre[idx], full_model$ref_3da)
      )]
    }
  }

  if (!("soae_eb_pre" %in% names(dt)))   dt[, soae_eb_pre := 0.0]
  if (!("coae_eb_pre" %in% names(dt)))   dt[, coae_eb_pre := 0.0]
  if (!("avg_skill_pre" %in% names(dt))) dt[, avg_skill_pre := full_model$ref_3da]

  soae_p <- data.table::fcoalesce(as.numeric(dt$soae_eb_pre), 0.0)
  coae_p <- data.table::fcoalesce(as.numeric(dt$coae_eb_pre), 0.0)
  d3da_p <- data.table::fcoalesce(as.numeric(dt$avg_skill_pre), full_model$ref_3da) - full_model$ref_3da
  sb     <- as.integer(dt$score_before)

  sc_cf <- full_model$sc_coef
  xscore_full <- ifelse(
    !is.na(dt$xscore_geo),
    pmax(0.0, pmin(180.0,
                   dt$xscore_geo +
                     (sc_cf[["(Intercept)"]] %||% 0.0) +
                     (sc_cf[["soae_eb_pre"]] %||% 0.0) * soae_p +
                     (sc_cf[["d3da"]] %||% 0.0) * d3da_p)),
    NA_real_
  )

  co_cf <- full_model$co_coef
  xcheckout_full <- dt$xcheckout_geo
  m_fin <- !is.na(sb) & sb >= 2L & sb <= 170L & !(sb %in% BOGEY_SCORES) &
    !is.na(dt$xcheckout_geo) & dt$xcheckout_geo > 0
  if (any(m_fin)) {
    off_l <- stats::qlogis(pmin(0.995, pmax(0.0005, dt$xcheckout_geo[m_fin])))
    hi_ind <- as.numeric(sb[m_fin] > 40L)
    eta_f <- off_l +
      (co_cf[["(Intercept)"]] %||% 0.0) +
      (co_cf[["coae_eb_pre"]] %||% 0.0) * coae_p[m_fin] +
      (co_cf[["d3da"]] %||% 0.0) * d3da_p[m_fin] +
      (co_cf[["d3da_hi"]] %||% 0.0) * d3da_p[m_fin] * hi_ind
    xcheckout_full[m_fin] <- pmin(0.999, pmax(0.0001, stats::plogis(eta_f)))
  }

  dt[, `:=`(
    xscore_full    = xscore_full,
    xcheckout_full = xcheckout_full
  )]

  if ("turn_score" %in% names(dt)) {
    dt[, resid_score_full := data.table::fifelse(!is.na(xscore_full) & !is.na(turn_score),
                                                 as.numeric(turn_score) - xscore_full, NA_real_)]
  }
  if ("is_checkout" %in% names(dt)) {
    is_fin_all <- !is.na(sb) & sb >= 2L & sb <= 170L & !(sb %in% BOGEY_SCORES)
    dt[, resid_co_full := data.table::fifelse(is_fin_all & !is.na(is_checkout),
                                              as.numeric(is_checkout) - xcheckout_full, NA_real_)]
  }

  dt
}

#' Summarize Player Scoring Above Expected (`SOAE`) & Checkout Above Expected (`COAE`)
#'
#' Aggregates strictly Track A (player-blind) `soae_visit` and `coae_visit` into
#' player-level raw and Empirical-Bayes-shrunk leaderboards. Never uses Track B
#' residuals for player credit.
#'
#' @param visits_scored `data.table`/tibble scored by [predict_visit_quality_geo()].
#' @param min_scoring_visits Minimum scoring visits (`> 170`) for scoring qualification
#'   (default `500L`).
#' @param min_co_attempts Minimum finishable checkout attempts (`<= 170`) for finishing
#'   qualification (default `150L`).
#' @param prior_sc EB prior visits for `soae_eb` (default `150`).
#' @param prior_co EB prior attempts for `coae_eb` (default `100`).
#' @return A list with `all_players`, `top_scorers`, and `top_finishers` tibbles.
#' @export
summarize_player_visit_quality <- function(visits_scored,
                                           min_scoring_visits = 500L,
                                           min_co_attempts = 150L,
                                           prior_sc = 150,
                                           prior_co = 100) {
  dt <- data.table::as.data.table(visits_scored)
  pl <- dt[!is.na(player_key) & nzchar(player_key), .(
    player_name   = player_name[.N],
    n_matches     = data.table::uniqueN(match_id),
    n_sc_visits   = sum(!is.na(soae_visit)),
    actual_sc_avg = mean(turn_score[!is.na(soae_visit)], na.rm = TRUE),
    xscore_geo_avg = mean(xscore_geo[!is.na(soae_visit)], na.rm = TRUE),
    soae_raw      = mean(soae_visit, na.rm = TRUE),
    soae_total    = sum(soae_visit, na.rm = TRUE),
    n_co_att      = sum(!is.na(coae_visit)),
    co_hits       = sum(is_checkout[!is.na(coae_visit)], na.rm = TRUE),
    exp_co_hits   = sum(xcheckout_geo[!is.na(coae_visit)], na.rm = TRUE),
    coae_raw      = mean(coae_visit, na.rm = TRUE),
    coae_total    = sum(coae_visit, na.rm = TRUE)
  ), by = player_key]

  pl[, `:=`(
    soae_eb = data.table::fifelse(n_sc_visits > 0L, soae_total / (n_sc_visits + prior_sc), NA_real_),
    coae_eb = data.table::fifelse(n_co_att > 0L, coae_total / (n_co_att + prior_co), NA_real_),
    co_pct  = data.table::fifelse(n_co_att > 0L, co_hits / n_co_att, NA_real_),
    xco_pct = data.table::fifelse(n_co_att > 0L, exp_co_hits / n_co_att, NA_real_)
  )]

  all_tbl <- tibble::as_tibble(pl)
  top_sc <- all_tbl |>
    dplyr::filter(n_sc_visits >= min_scoring_visits) |>
    dplyr::arrange(dplyr::desc(soae_eb))
  top_co <- all_tbl |>
    dplyr::filter(n_co_att >= min_co_attempts) |>
    dplyr::arrange(dplyr::desc(coae_eb))

  list(
    all_players = all_tbl,
    top_scorers = top_sc,
    top_finishers = top_co
  )
}
