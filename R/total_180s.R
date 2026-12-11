#' Exact DP Leg-Distribution NB-GH Match Total 180s Engine
#'
#' Production implementation of the OOS-calibrated Exact Dynamic-Programming
#' Leg-Distribution Negative-Binomial Gauss-Hermite (`dp_nb_gh_v29`) engine for
#' Match Total 180s expectations and Over/Under probabilities, verified strictly
#' out-of-sample against Betfair Exchange `COMBINED_TOTAL` closing lines in
#' `data-raw/08l_eval_total180s_checkout_betfair_oos.R`.
#'
#' @name total-180s
NULL

#' Default format-specific calibration parameters for Total 180s DP NB-GH
#' @keywords internal
TOTAL_180S_FORMAT_DEFAULTS <- list(
  SET_PLAY = list(stage_m = 1.00, k_disp = 30.0),
  LEG_PLAY = list(stage_m = 1.05, k_disp = 8.0),
  WGP_DIDO = list(stage_m = 0.80, k_disp = 30.0)
)

#' Exact DP Total Match-Legs Probability Distribution
#'
#' Computes the exact probability distribution of total legs played in a
#' leg-play match (`is_sets = FALSE`, race to `first_to` legs) or a set-play
#' match (`is_sets = TRUE`, race to `first_to` sets of `first_to_legs` legs
#' each), averaging equally over which player throws first in Leg 1 / Set 1.
#'
#' @param p_hold_1 Probability Player 1 holds throw in a single leg.
#' @param p_hold_2 Probability Player 2 holds throw in a single leg.
#' @param first_to Integer legs (`is_sets = FALSE`) or sets (`is_sets = TRUE`)
#'   required to win.
#' @param is_sets Logical; `TRUE` for set-play formats.
#' @param first_to_legs Integer legs required to win each set when
#'   `is_sets = TRUE` (default `3L`; use `2L` for World Masters Bo3 sets).
#' @return A list with integer vector `legs` and numeric probability vector
#'   `prob` summing to 1.
#' @export
dp_match_legs_dist <- function(p_hold_1,
                               p_hold_2,
                               first_to = 6L,
                               is_sets = FALSE,
                               first_to_legs = 3L) {
  ph1 <- min(1 - 1e-6, max(1e-6, as.numeric(p_hold_1)))
  ph2 <- min(1 - 1e-6, max(1e-6, as.numeric(p_hold_2)))
  ft  <- max(if (isTRUE(is_sets)) 2L else 1L, as.integer(first_to))

  dp_legs_term <- function(L, p1_starts) {
    P <- matrix(0.0, L + 1L, L + 1L)
    P[1L, 1L] <- 1.0
    for (leg in seq_len(2L * L - 1L)) {
      p1_srv <- if ((leg %% 2L) == 1L) p1_starts else !p1_starts
      pw1 <- if (p1_srv) ph1 else (1.0 - ph2)
      a_lo <- max(0L, (leg - 1L) - (L - 1L))
      a_hi <- min(L - 1L, leg - 1L)
      if (a_lo <= a_hi) {
        for (a in a_lo:a_hi) {
          b <- (leg - 1L) - a
          pr <- P[a + 1L, b + 1L]
          if (pr > 0) {
            P[a + 2L, b + 1L] <- P[a + 2L, b + 1L] + pr * pw1
            P[a + 1L, b + 2L] <- P[a + 1L, b + 2L] + pr * (1.0 - pw1)
            P[a + 1L, b + 1L] <- 0.0
          }
        }
      }
    }
    P
  }

  if (!isTRUE(is_sets)) {
    P <- 0.5 * (dp_legs_term(ft, TRUE) + dp_legs_term(ft, FALSE))
    max_L <- 2L * ft - 1L
    p_L <- numeric(max_L)
    for (b in 0:(ft - 1L)) p_L[ft + b] <- p_L[ft + b] + P[ft + 1L, b + 1L]
    for (a in 0:(ft - 1L)) p_L[a + ft] <- p_L[a + ft] + P[a + 1L, ft + 1L]
    return(list(legs = seq_len(max_L), prob = p_L))
  }

  Ls <- max(2L, as.integer(first_to_legs))
  max_sl <- 2L * Ls - 1L
  get_set_vecs <- function(p1_starts) {
    Ps <- dp_legs_term(Ls, p1_starts)
    w1_v <- numeric(max_sl)
    w2_v <- numeric(max_sl)
    for (b in 0:(Ls - 1L)) w1_v[Ls + b] <- Ps[Ls + 1L, b + 1L]
    for (a in 0:(Ls - 1L)) w2_v[a + Ls] <- Ps[a + 1L, Ls + 1L]
    list(w1 = w1_v, w2 = w2_v)
  }
  sv1 <- get_set_vecs(TRUE)
  sv2 <- get_set_vecs(FALSE)
  max_L <- (2L * ft - 1L) * max_sl

  run_set_dp <- function(p1_starts_match) {
    cur <- list("0_0" = numeric(max_L))
    out_p <- numeric(max_L)
    for (sn in seq_len(2L * ft - 1L)) {
      p1_srv_set <- if ((sn %% 2L) == 1L) p1_starts_match else !p1_starts_match
      sv <- if (p1_srv_set) sv1 else sv2
      nxt <- list()
      for (nm in names(cur)) {
        ab <- as.integer(strsplit(nm, "_", fixed = TRUE)[[1]])
        s1 <- ab[1]
        s2 <- ab[2]
        vec <- cur[[nm]]
        if (sn == 1L) {
          v_w1 <- numeric(max_L)
          v_w1[seq_len(max_sl)] <- sv$w1
          v_w2 <- numeric(max_L)
          v_w2[seq_len(max_sl)] <- sv$w2
        } else {
          nz <- which(vec > 1e-12)
          if (!length(nz)) next
          v_w1 <- numeric(max_L)
          v_w2 <- numeric(max_L)
          for (d_l in Ls:max_sl) {
            if (sv$w1[d_l] > 0) v_w1[nz + d_l] <- v_w1[nz + d_l] + vec[nz] * sv$w1[d_l]
            if (sv$w2[d_l] > 0) v_w2[nz + d_l] <- v_w2[nz + d_l] + vec[nz] * sv$w2[d_l]
          }
        }
        if (s1 + 1L >= ft) {
          out_p <- out_p + v_w1
        } else {
          k_nxt <- paste0(s1 + 1L, "_", s2)
          nxt[[k_nxt]] <- if (is.null(nxt[[k_nxt]])) v_w1 else (nxt[[k_nxt]] + v_w1)
        }
        if (s2 + 1L >= ft) {
          out_p <- out_p + v_w2
        } else {
          k_nxt <- paste0(s1, "_", s2 + 1L)
          nxt[[k_nxt]] <- if (is.null(nxt[[k_nxt]])) v_w2 else (nxt[[k_nxt]] + v_w2)
        }
      }
      cur <- nxt
    }
    out_p
  }

  list(legs = seq_len(max_L), prob = 0.5 * (run_set_dp(TRUE) + run_set_dp(FALSE)))
}

#' Compute 2-Horizon (60d/240d) DartConnect PBP 180s-per-Leg Rates
#'
#' Computes each player's strictly causal Empirical-Bayes 180s-per-leg rate
#' using two-horizon exponential decay (`0.5 * 0.5^(age/60) + 0.5 * 0.5^(age/240)`)
#' shrunk toward a skill-conditioned Poisson prior (`prior_legs = 45.0`), matching
#' the OOS-validated pipeline in `data-raw/08l_eval_total180s_checkout_betfair_oos.R`.
#'
#' @param match_pbp Tibble of per-player-match PBP metrics with columns
#'   `player_key`, `match_date`, `legs_played`, `n_180`, and optionally `pbp_3da`.
#' @param ratings Optional tibble of player ratings with `player_key` and
#'   `avg_skill` (or `itg_rating`) so every rated player receives a shrunk rate
#'   including unseen players with `pbp_wl_f = 0`.
#' @param as_of_date Date cutoff; only matches strictly before `as_of_date`
#'   (`match_date < as_of_date`) are included. Defaults to `max(match_date) + 1`.
#' @param prior_legs Empirical-Bayes pseudo-legs shrinkage weight toward the
#'   3DA-conditioned Poisson prior (default `45.0`).
#' @return A tibble with columns `player_key`, `pbp_wl_f`, `pbp_w180_f`,
#'   `prior_180_per_leg`, and `rate_180_per_leg`, with fitted prior attributes
#'   `pr_a`, `pr_b`, `prior_legs`, and `as_of_date`.
#' @export
compute_pbp_180_rates_2h <- function(match_pbp,
                                     ratings = NULL,
                                     as_of_date = NULL,
                                     prior_legs = 45.0) {
  pbp_dt <- data.table::as.data.table(match_pbp)
  pbp_dt <- pbp_dt[!is.na(match_date) & !is.na(legs_played) & legs_played > 0 & !is.na(n_180)]
  pbp_dt[, match_date := as.Date(match_date)]

  if (is.null(as_of_date)) {
    as_of_d <- if (nrow(pbp_dt) > 0L) max(pbp_dt$match_date, na.rm = TRUE) + 1L else Sys.Date()
  } else {
    as_of_d <- as.Date(as_of_date)
  }

  pbp_sub <- pbp_dt[match_date < as_of_d]
  pr_a <- -4.2
  pr_b <- 0.030

  if (nrow(pbp_sub) > 0L && "pbp_3da" %in% names(pbp_sub)) {
    pbp_daily <- pbp_sub[, .(
      legs = sum(legs_played),
      n180 = sum(n_180),
      w_3da = sum(pbp_3da * legs_played, na.rm = TRUE),
      w_3da_den = sum(data.table::fifelse(is.finite(pbp_3da), legs_played, 0))
    ), by = .(player_key, match_date)]
    data.table::setorder(pbp_daily, player_key, match_date)
    pbp_daily <- pbp_daily[, {
      m <- .N
      a_num <- numeric(m)
      a_den <- numeric(m)
      out_avg <- numeric(m)
      d_num <- as.numeric(match_date)
      for (k in seq_len(m)) {
        if (k > 1L) {
          da1 <- 0.5^((d_num[k] - d_num[k - 1L]) / 150.0)
          a_num[k] <- a_num[k - 1L] * da1
          a_den[k] <- a_den[k - 1L] * da1
        }
        out_avg[k] <- if (a_den[k] > 0) (a_num[k] + 40 * 88.0) / (a_den[k] + 40) else 88.0
        a_num[k] <- a_num[k] + w_3da[k]
        a_den[k] <- a_den[k] + w_3da_den[k]
      }
      .(match_date = match_date, legs = legs, n180 = n180, pre_avg = out_avg)
    }, by = player_key]

    tr <- pbp_daily[legs > 0]
    if (nrow(tr) >= 500L) {
      m_pr <- tryCatch(
        stats::glm(n180 ~ offset(log(legs)) + pre_avg, data = tr, family = stats::poisson()),
        error = function(e) NULL
      )
      if (!is.null(m_pr) && all(is.finite(stats::coef(m_pr)))) {
        pr_a <- unname(stats::coef(m_pr)[1])
        pr_b <- unname(stats::coef(m_pr)[2])
      }
    }
  }

  if (nrow(pbp_sub) > 0L) {
    da <- pmax(0, as.numeric(as_of_d - pbp_sub$match_date))
    pbp_sub[, wf := 0.50 * 0.5^(da / 60.0) + 0.50 * 0.5^(da / 240.0)]
    p2h <- pbp_sub[, .(
      pbp_wl_f = sum(wf * legs_played),
      pbp_w180_f = sum(wf * n_180),
      pbp_avg_w = if ("pbp_3da" %in% names(.SD) && sum(data.table::fifelse(is.finite(pbp_3da), wf * legs_played, 0)) > 0) {
        sum(wf * legs_played * pbp_3da, na.rm = TRUE) / sum(data.table::fifelse(is.finite(pbp_3da), wf * legs_played, 0))
      } else {
        NA_real_
      }
    ), by = player_key]
    p2h_tbl <- tibble::as_tibble(p2h)
  } else {
    p2h_tbl <- tibble::tibble(
      player_key = character(),
      pbp_wl_f = numeric(),
      pbp_w180_f = numeric(),
      pbp_avg_w = numeric()
    )
  }

  if (!is.null(ratings) && nrow(ratings) > 0L) {
    r_base <- tibble::as_tibble(ratings) |>
      dplyr::distinct(player_key, .keep_all = TRUE)
    avg_col <- if ("avg_skill" %in% names(r_base)) {
      r_base$avg_skill
    } else if ("itg_rating" %in% names(r_base)) {
      r_base$itg_rating
    } else {
      rep(83.0, nrow(r_base))
    }
    out <- tibble::tibble(
      player_key = r_base$player_key,
      avg_for_prior = dplyr::coalesce(as.numeric(avg_col), 83.0)
    ) |>
      dplyr::full_join(p2h_tbl, by = "player_key") |>
      dplyr::mutate(
        avg_for_prior = dplyr::coalesce(avg_for_prior, pbp_avg_w, 83.0),
        pbp_wl_f = dplyr::coalesce(pbp_wl_f, 0.0),
        pbp_w180_f = dplyr::coalesce(pbp_w180_f, 0.0)
      )
  } else {
    out <- p2h_tbl |>
      dplyr::mutate(
        avg_for_prior = dplyr::coalesce(pbp_avg_w, 83.0),
        pbp_wl_f = dplyr::coalesce(pbp_wl_f, 0.0),
        pbp_w180_f = dplyr::coalesce(pbp_w180_f, 0.0)
      )
  }

  out <- out |>
    dplyr::mutate(
      prior_180_per_leg = pmin(0.60, pmax(0.03, exp(pr_a + pr_b * avg_for_prior))),
      rate_180_per_leg = (pbp_w180_f + prior_legs * prior_180_per_leg) / (pbp_wl_f + prior_legs)
    ) |>
    dplyr::select(player_key, pbp_wl_f, pbp_w180_f, prior_180_per_leg, rate_180_per_leg)

  attr(out, "pr_a") <- pr_a
  attr(out, "pr_b") <- pr_b
  attr(out, "prior_legs") <- prior_legs
  attr(out, "as_of_date") <- as_of_d
  out
}

#' Exact DP Leg-Distribution NB-GH Match Total 180s Predictor
#'
#' Computes expected match total 180s and exact Over/Under line probabilities
#' `P(N1 + N2 > line)` by integrating the exact DP match-legs distribution
#' ([dp_match_legs_dist()]) and coupled Negative-Binomial convolution over
#' 7-point Gauss-Hermite match-day form shocks.
#'
#' Format calibration defaults (verified strictly OOS on Betfair Exchange
#' `COMBINED_TOTAL` holdout in `08l_eval_total180s_checkout_betfair_oos.R`):
#' - `SET_PLAY` (`is_sets = TRUE`, `double_in = FALSE`): `stage_m = 1.00`, `k_disp = 30.0`
#' - `LEG_PLAY` (`is_sets = FALSE`, `double_in = FALSE`): `stage_m = 1.05`, `k_disp = 8.0`
#' - `WGP_DIDO` (`double_in = TRUE`): `stage_m = 0.80`, `k_disp = 30.0`
#'
#' @param rate1_per_leg,rate2_per_leg Player 1 and Player 2 180s-per-leg rates
#'   (e.g., from [compute_pbp_180_rates_2h()]).
#' @param eta_skill Pre-match leg-logit skill differential (Player 1 minus Player 2).
#' @param b0 Baseline leg-hold logit intercept (default `0.51`).
#' @param first_to Legs (`is_sets = FALSE`) or sets (`is_sets = TRUE`) required to win.
#' @param is_sets Logical; `TRUE` for set-play formats (default `TRUE`).
#' @param first_to_legs Integer legs per set when `is_sets = TRUE` (default `3L`).
#' @param double_in Logical; `TRUE` for Double-In formats such as World Grand Prix
#'   (default `FALSE`).
#' @param match_form_sd Match-day leg-logit form SD (`NULL` defaults to `0.35`
#'   for set-play and `0.25` for leg-play).
#' @param vol_mult Relative 3DA volatility multiplier (`sqrt(0.5*(sd1^2+sd2^2))/5.8`,
#'   default `1.0`).
#' @param sd_sets_mult Form-SD damping multiplier in 501 set-play (default `0.60`).
#' @param stage_m Optional override for format stage 180s rate multiplier.
#' @param k_disp Optional override for Negative-Binomial dispersion parameter.
#' @param lines Numeric vector of Over/Under lines to price (default `3.5, 4.5, ..., 11.5`).
#' @return A list with elements:
#'   - `format`: `"SET_PLAY"`, `"LEG_PLAY"`, or `"WGP_DIDO"`
#'   - `stage_m`, `k_disp`: effective format parameters used
#'   - `exp_legs`: GH-integrated exact expected total legs
#'   - `exp_180_p1`, `exp_180_p2`, `exp_180_total`: expected 180 counts
#'   - `rate1_per_leg`, `rate2_per_leg`: input per-leg 180 rates
#'   - `p_over`: named numeric vector of `P(N1 + N2 > line)` for each line in `lines`
#'   - `legs_dist`: tibble (`legs`, `prob`) of the marginalized match-legs distribution
#'   - `model_version`: `"dp_nb_gh_v29"`
#' @export
predict_total_180s_dp_nb_gh <- function(rate1_per_leg,
                                        rate2_per_leg,
                                        eta_skill = 0.0,
                                        b0 = 0.51,
                                        first_to = 3L,
                                        is_sets = TRUE,
                                        first_to_legs = 3L,
                                        double_in = FALSE,
                                        match_form_sd = NULL,
                                        vol_mult = 1.0,
                                        sd_sets_mult = 0.60,
                                        stage_m = NULL,
                                        k_disp = NULL,
                                        lines = seq(3.5, 11.5, by = 1.0)) {
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  is_s <- isTRUE(is_sets)
  is_d <- isTRUE(double_in)
  fmt <- if (is_d) "WGP_DIDO" else if (is_s) "SET_PLAY" else "LEG_PLAY"
  def <- TOTAL_180S_FORMAT_DEFAULTS[[fmt]]

  sm <- if (!is.null(stage_m)) as.numeric(stage_m) else def$stage_m
  kd <- if (!is.null(k_disp)) as.numeric(k_disp) else def$k_disp
  msd <- if (!is.null(match_form_sd)) max(0.0, as.numeric(match_form_sd)) else if (is_s) 0.35 else 0.25

  ft <- max(if (is_s) 2L else 1L, as.integer(first_to))
  ftl <- max(2L, as.integer(first_to_legs))
  r1 <- max(1e-4, as.numeric(rate1_per_leg))
  r2 <- max(1e-4, as.numeric(rate2_per_leg))

  is_wc <- is_s && !is_d
  sd_m <- if (is_wc) as.numeric(sd_sets_mult) else 1.0
  form_sd_eff <- msd * sd_m
  damp <- if (is_s) (3.0 / max(3.0, ft))^0.175 else (6.0 / max(6.0, ft))^0.12
  sd_form <- (if (is_s) 0.24 else 0.20) * damp * as.numeric(vol_mult) * sd_m

  max_L <- if (!is_s) (2L * ft - 1L) else ((2L * ft - 1L) * (2L * ftl - 1L))
  marg_p <- numeric(max_L)

  w_ex <- numeric()
  l_ex <- numeric()
  f1_ex <- numeric()
  f2_ex <- numeric()

  for (g in seq_along(gh_z)) {
    z <- gh_z[g]
    wg <- gh_w[g]
    eta_g <- as.numeric(eta_skill) + form_sd_eff * z
    ph1_g <- stats::plogis(as.numeric(b0) + eta_g)
    ph2_g <- stats::plogis(as.numeric(b0) - eta_g)
    ef1 <- exp( 0.55 * sd_form * z)
    ef2 <- exp(-0.55 * sd_form * z)

    ld <- dp_match_legs_dist(ph1_g, ph2_g, first_to = ft, is_sets = is_s, first_to_legs = ftl)
    marg_p <- marg_p + wg * ld$prob

    nz <- which(ld$prob > 1e-4)
    pw <- ld$prob[nz]
    pw <- pw / sum(pw)
    w_ex  <- c(w_ex,  wg * pw)
    l_ex  <- c(l_ex,  ld$legs[nz])
    f1_ex <- c(f1_ex, rep(ef1, length(nz)))
    f2_ex <- c(f2_ex, rep(ef2, length(nz)))
  }

  marg_p <- marg_p / sum(marg_p)
  mu1_v <- pmax(0.01, l_ex * r1 * sm * f1_ex)
  mu2_v <- pmax(0.01, l_ex * r2 * sm * f2_ex)

  exp_legs <- sum(w_ex * l_ex)
  exp_180_p1 <- sum(w_ex * mu1_v)
  exp_180_p2 <- sum(w_ex * mu2_v)
  exp_180_total <- exp_180_p1 + exp_180_p2

  lines <- as.numeric(lines)
  p_over <- numeric(length(lines))
  for (li in seq_along(lines)) {
    k_cut <- as.integer(floor(lines[li]))
    if (k_cut < 0L) {
      p_over[li] <- 1 - 1e-6
    } else {
      kk <- 0:k_cut
      p_le <- 0.0
      for (m in seq_along(w_ex)) {
        p1 <- stats::dnbinom(kk, size = kd, mu = mu1_v[m])
        F2 <- stats::pnbinom(k_cut - kk, size = kd, mu = mu2_v[m])
        p_le <- p_le + w_ex[m] * sum(p1 * F2)
      }
      p_over[li] <- pmin(1 - 1e-6, pmax(1e-6, 1.0 - p_le))
    }
  }
  names(p_over) <- sprintf("%.1f", lines)

  list(
    format = fmt,
    stage_m = sm,
    k_disp = kd,
    exp_legs = exp_legs,
    exp_180_p1 = exp_180_p1,
    exp_180_p2 = exp_180_p2,
    exp_180_total = exp_180_total,
    rate1_per_leg = r1,
    rate2_per_leg = r2,
    p_over = p_over,
    legs_dist = tibble::tibble(legs = seq_len(max_L), prob = marg_p),
    model_version = "dp_nb_gh_v29"
  )
}

#' Enrich an R1 match props table with Exact DP NB-GH Total 180s outputs
#'
#' Computes 2-horizon (60d/240d) DartConnect PBP 180s/leg rates and evaluates
#' [predict_total_180s_dp_nb_gh()] for every matchup row in `r1_props`,
#' exporting `exp_180_p1`, `exp_180_p2`, `exp_180_total`,
#' `p_tot_180_o35`..`p_tot_180_o115`, `p1_180_rate_per_leg`,
#' `p2_180_rate_per_leg`, `p1_pbp_wl_f`, `p2_pbp_wl_f`, `exp_legs_dp`, and
#' `total_180s_model_version = "dp_nb_gh_v29"`.
#'
#' @param r1_props Tibble of R1 match props containing `p1_key` and `p2_key`.
#' @param ratings Tibble of player ratings from [estimate_player_ratings()].
#' @param match_pbp Tibble of per-player-match PBP metrics (from
#'   [compute_match_pbp_metrics()] joined with `match_date`).
#' @param leg_model Optional `"darts_leg_model"` object from [fit_leg_model()].
#' @param as_of_date Optional cutoff date passed to [compute_pbp_180_rates_2h()].
#' @param first_to_sets Sets required to win (default `3L` for WC R1).
#' @param first_to_legs Legs per set (default `3L`).
#' @param double_in Logical; `TRUE` for Double-In formats (default `FALSE`).
#' @return Updated `r1_props` tibble with DP NB-GH Total 180s columns attached.
#' @export
enrich_r1_props_total_180s <- function(r1_props,
                                       ratings,
                                       match_pbp,
                                       leg_model = NULL,
                                       as_of_date = NULL,
                                       first_to_sets = 3L,
                                       first_to_legs = 3L,
                                       double_in = FALSE) {
  df <- tibble::as_tibble(r1_props)
  if (nrow(df) == 0L) return(df)

  rates_2h <- compute_pbp_180_rates_2h(match_pbp, ratings = ratings, as_of_date = as_of_date)
  pr_a <- attr(rates_2h, "pr_a") %||% -4.2
  pr_b <- attr(rates_2h, "pr_b") %||% 0.030

  rat_df <- tibble::as_tibble(ratings) |>
    dplyr::distinct(player_key, .keep_all = TRUE)

  if (is.null(leg_model)) {
    leg_model <- fit_leg_model()
  }
  b0_use <- leg_model$b0 %||% 0.51
  msd_use <- leg_model$match_form_sd_sets %||% 0.35

  # Preserve original visit-sim expectations if present and not yet archived
  if ("exp_180_total" %in% names(df) && !("exp_180_total_sim" %in% names(df))) {
    df$exp_180_total_sim <- df$exp_180_total
  }
  if ("exp_180_p1" %in% names(df) && !("exp_180_p1_sim" %in% names(df))) {
    df$exp_180_p1_sim <- df$exp_180_p1
  }
  if ("exp_180_p2" %in% names(df) && !("exp_180_p2_sim" %in% names(df))) {
    df$exp_180_p2_sim <- df$exp_180_p2
  }

  lines_vec <- seq(3.5, 11.5, by = 1.0)
  line_cols <- c(
    "p_tot_180_o35", "p_tot_180_o45", "p_tot_180_o55", "p_tot_180_o65",
    "p_tot_180_o75", "p_tot_180_o85", "p_tot_180_o95", "p_tot_180_o105",
    "p_tot_180_o115"
  )

  n <- nrow(df)
  out_exp_legs_dp <- numeric(n)
  out_exp_p1 <- numeric(n)
  out_exp_p2 <- numeric(n)
  out_exp_tot <- numeric(n)
  out_r1 <- numeric(n)
  out_r2 <- numeric(n)
  out_wl1 <- numeric(n)
  out_wl2 <- numeric(n)
  out_p_mat <- matrix(NA_real_, nrow = n, ncol = length(lines_vec))
  colnames(out_p_mat) <- line_cols

  get_rat <- function(pk) {
    hit <- rat_df[rat_df$player_key == pk, , drop = FALSE]
    if (nrow(hit) > 0L) hit[1L, , drop = FALSE] else NULL
  }
  get_col_val <- function(row_df, col_nm, default) {
    if (!is.null(row_df) && col_nm %in% names(row_df) && is.finite(row_df[[col_nm]][1L])) {
      as.numeric(row_df[[col_nm]][1L])
    } else {
      default
    }
  }

  for (i in seq_len(n)) {
    k1 <- df$p1_key[i]
    k2 <- df$p2_key[i]
    r1_row <- get_rat(k1)
    r2_row <- get_rat(k2)

    avg1 <- get_col_val(r1_row, "avg_skill", get_col_val(r1_row, "itg_rating", 83.0))
    avg2 <- get_col_val(r2_row, "avg_skill", get_col_val(r2_row, "itg_rating", 83.0))
    bt1  <- get_col_val(r1_row, "bt_theta", -0.35)
    bt2  <- get_col_val(r2_row, "bt_theta", -0.35)
    cva1 <- get_col_val(r1_row, "finishing_cva", 0.0)
    cva2 <- get_col_val(r2_row, "finishing_cva", 0.0)
    stg1 <- get_col_val(r1_row, "stage_delta", 0.0)
    stg2 <- get_col_val(r2_row, "stage_delta", 0.0)
    maj1 <- get_col_val(r1_row, "major_exp", 0.0)
    maj2 <- get_col_val(r2_row, "major_exp", 0.0)
    vol1 <- get_col_val(r1_row, "vol_sd_3da", 5.8)
    vol2 <- get_col_val(r2_row, "vol_sd_3da", 5.8)
    vol_mult <- sqrt(0.5 * (vol1^2 + vol2^2)) / 5.8

    lp <- predict_leg_probs(
      avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, maj1, maj2,
      model = leg_model
    )

    h1 <- rates_2h[rates_2h$player_key == k1, , drop = FALSE]
    h2 <- rates_2h[rates_2h$player_key == k2, , drop = FALSE]
    wl1 <- if (nrow(h1) > 0L) h1$pbp_wl_f[1L] else 0.0
    wl2 <- if (nrow(h2) > 0L) h2$pbp_wl_f[1L] else 0.0
    rate1 <- if (nrow(h1) > 0L) h1$rate_180_per_leg[1L] else pmin(0.60, pmax(0.03, exp(pr_a + pr_b * avg1)))
    rate2 <- if (nrow(h2) > 0L) h2$rate_180_per_leg[1L] else pmin(0.60, pmax(0.03, exp(pr_a + pr_b * avg2)))

    pred <- predict_total_180s_dp_nb_gh(
      rate1_per_leg = rate1,
      rate2_per_leg = rate2,
      eta_skill = lp$eta_skill,
      b0 = b0_use,
      first_to = first_to_sets,
      is_sets = TRUE,
      first_to_legs = first_to_legs,
      double_in = double_in,
      match_form_sd = msd_use,
      vol_mult = vol_mult,
      lines = lines_vec
    )

    out_exp_legs_dp[i] <- pred$exp_legs
    out_exp_p1[i] <- pred$exp_180_p1
    out_exp_p2[i] <- pred$exp_180_p2
    out_exp_tot[i] <- pred$exp_180_total
    out_r1[i] <- rate1
    out_r2[i] <- rate2
    out_wl1[i] <- wl1
    out_wl2[i] <- wl2
    out_p_mat[i, ] <- unname(pred$p_over)
  }

  df$exp_legs_dp <- out_exp_legs_dp
  df$exp_180_p1 <- out_exp_p1
  df$exp_180_p2 <- out_exp_p2
  df$exp_180_total <- out_exp_tot
  for (ci in seq_along(line_cols)) {
    df[[line_cols[ci]]] <- out_p_mat[, ci]
  }
  df$p1_180_rate_per_leg <- out_r1
  df$p2_180_rate_per_leg <- out_r2
  df$p1_pbp_wl_f <- out_wl1
  df$p2_pbp_wl_f <- out_wl2
  df$total_180s_model_version <- "dp_nb_gh_v29"
  df
}
