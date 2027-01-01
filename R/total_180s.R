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
  LEG_PLAY = list(stage_m = 1.00, k_disp = 8.0),
  WGP_DIDO = list(stage_m = 0.733, k_disp = 30.0)
)

#' Canonical model identifier for Wave 3 180s champion
#' @keywords internal
MODEL_180S_H3_VERSION <- "m37c_player_vol_disp_opp_x_3da"

#' Ordered 10-feature vector for the stage-1 evidence-gated Poisson log-rate residual
#' @keywords internal
MODEL_180S_H3_FEATURES <- c(
  "ev_f9_gap", "ev_ssd", "ev_cva", "ev_r140", "ev_t19",
  "ev_17x", "opp_avg", "opp_dw", "stg_180_eb", "log_ft"
)

#' Ordered 10-feature vector for the Wave 3 symmetric post-DP Poisson ridge head
#' @keywords internal
MODEL_180S_POST_FEATURES <- c(
  "log_r_ratio", "eta_signed", "eta_abs", "log_em_tot",
  "mom_own", "mom_opp", "vol_own", "vol_opp",
  "opp_press_x_3da", "win_share_asym"
)

#' Locked pre-2025 OOS-verified default parameters for Wave 3 180s engine
#'
#' Fitted strictly on < 2025 DartConnect PBP (n = 3,821) and validated on the
#' locked 2025-2026 OOS holdout (n = 11,102 matches across 305 tournaments):
#' Joint LL 1.52498 -> 1.51747 (-0.00751 LL vs baseline, -0.00032 vs Wave 2 H3,
#' p < 0.0001), Total 180s NB NLL 2.05156 -> 2.03817 (-0.01339 LL), 3-Way Most
#' 180s LL 0.99840 -> 0.99676 (-0.00164 LL, p = 0.0030).
#' @keywords internal
MODEL_180S_H3_DEFAULTS <- structure(
  list(
    name = "m37c_player_vol_disp_opp_x_3da",
    model_version = "m37c_player_vol_disp_opp_x_3da",
    pr_a = -6.87120693,
    pr_b = 0.05983199,
    kern_w = c(0.0, 0.4, 0.0, 0.6),
    prior_legs = 90.0,
    rm_stats = list(
      sd_ = stats::setNames(
        c(2.35291929, 1.45759957, 0.02531166, 0.03943997, 0.02693658,
          0.00486011, 3.40790345, 0.37040049, 1.0, 0.04063594),
        MODEL_180S_H3_FEATURES
      )
    ),
    m_resid = list(
      b0 = 0.03457419,
      w = stats::setNames(
        c(-0.01542700, 0.00005173, -0.01034623, 0.00943252, 0.00860091,
          -0.00915230, 0.00316570, -0.00505946, 0.0, 0.00500323),
        MODEL_180S_H3_FEATURES
      )
    ),
    best_l2 = 4000.0,
    b0 = 0.45,
    eta_scale = 0.80,
    k_disp_legs = 1500.0,
    k_disp_legs_stage = 20.0,
    k_disp_sets = 30.0,
    k_disp_3way_stage = 20.0,
    stage_shared_sigma = 0.20,
    beta_3da_transport = 0.06,
    stage_split_180_weight = 0.60,
    live_mom_180_weight = 0.25,
    sd_form_mult = 0.0,
    r_tot_mult = 2.50,
    r_tot_mult_stage = 1.00,
    stage_m_dido = 0.733,
    dido_sv_physics = TRUE,
    nv_visits = 5.0,
    vol_disp_alpha = -1.50,
    pm_stats = list(
      sd_ = stats::setNames(
        c(0.35716904, 0.42452084, 0.24675224, 0.19749346, 1.02705850,
          1.02705850, 0.65224745, 0.65224745, 0.60272534, 0.10217503),
        MODEL_180S_POST_FEATURES
      )
    ),
    m_post = list(
      b0 = 0.00213922,
      w = stats::setNames(
        c(-0.00173640, -0.00081101, 0.00107444, -0.00081920, 0.00321632,
          -0.00058754, -0.00007141, 0.00021382, 0.00047889, -0.00071492),
        MODEL_180S_POST_FEATURES
      )
    ),
    best_l2p = 60000.0
  ),
  class = "darts_180s_h3_model"
)

#' Canonical identifier for H5 individual player 180s right-tail tilt model
#' @keywords internal
MODEL_180S_PLAYER_TAIL_VERSION <- "h5_t19_cover_shot_tail_truncation"

#' Ordered 4-feature vector for H5 player 180s right-tail exponential PMF tilt
#' @keywords internal
MODEL_180S_PLAYER_TAIL_FEATURES <- c("ev_t19", "ev_17x", "ev_r140", "ev_180_140")

#' Locked pre-2025 OOS-verified defaults for H5 individual player 180s tail tilt
#'
#' Fitted strictly on < 2025 DartConnect PBP (n = 3,821 matches = 7,642
#' player-matches) via 4-fold tournament-blocked OOF CV and validated on the
#' locked 2025-2026 OOS holdout (22,204 player-matches across 305 tournaments):
#' Player Joint LL 0.996116 -> 0.995998 (-0.000118, p = 0.0155), Player Count
#' NLL 1.618717 -> 1.618528 (-0.000189, p = 0.0035), O4.5 -0.00015, O5.5
#' -0.00020, MAE 1.0795 -> 1.0786, Calibration Bias +0.03741 -> +0.02698.
#' @keywords internal
MODEL_180S_PLAYER_TAIL_DEFAULTS <- structure(
  list(
    model_version = MODEL_180S_PLAYER_TAIL_VERSION,
    k0 = 3L,
    kmax = 30L,
    best_l2 = 15000.0,
    z_clip = 4.0,
    theta_clip = 0.6,
    b0 = -0.0132066160,
    w = stats::setNames(
      c(0.0030005508, 0.0007501696, -0.0005210405, -0.0021836209),
      MODEL_180S_PLAYER_TAIL_FEATURES
    ),
    mu_ = stats::setNames(
      c(0.0169440226, -0.0069534552, 0.0520230349, -0.0056564886),
      MODEL_180S_PLAYER_TAIL_FEATURES
    ),
    sd_ = stats::setNames(
      c(0.0269365843, 0.0048601131, 0.0394399714, 0.0532259516),
      MODEL_180S_PLAYER_TAIL_FEATURES
    ),
    centers = list(
      t19 = 0.08,
      t19_17x = 0.015,
      r140 = 0.16,
      conv_180_140 = 0.28,
      conv_prior_140 = 5.0,
      evidence_prior_visits = 40.0
    )
  ),
  class = "darts_player_180s_tail_model"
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
#' - `LEG_PLAY` (`is_sets = FALSE`, `double_in = FALSE`): `stage_m = 1.00`, `k_disp = 8.0`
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

# ==============================================================================
# Wave 2 H2/H3 180s Engine (h2_disp_k_b0_and_form_calib +
#                           h3_evidence_gated_t19_f9_opp_tempo)
# ==============================================================================

.h3_clip_p <- function(p) pmin(1.0 - 1e-6, pmax(1e-6, as.numeric(p)))

.h3_ll_3way <- function(res, p1, pt, p2) {
  p <- data.table::fifelse(res == "p1", p1, data.table::fifelse(res == "tie", pt, p2))
  -log(.h3_clip_p(p))
}

.h3_dp_leg_moments_vec <- function(ph1_v,
                                   ph2_v,
                                   ft_v,
                                   is_sets_v,
                                   first_to_legs = 3L,
                                   round_ph = TRUE,
                                   cache_env = NULL) {
  n <- length(ph1_v)
  ph1_c <- pmin(0.96, pmax(0.04, as.numeric(ph1_v)))
  ph2_c <- pmin(0.96, pmax(0.04, as.numeric(ph2_v)))
  if (isTRUE(round_ph)) {
    ph1_c <- round(ph1_c, 3L)
    ph2_c <- round(ph2_c, 3L)
  }
  ft_i <- as.integer(ft_v)
  is_s <- as.logical(is_sets_v)
  ftl_v <- pmax(2L, rep_len(as.integer(first_to_legs), n))

  if (n == 1L && !isTRUE(round_ph)) {
    ld <- dp_match_legs_dist(ph1_c[1L], ph2_c[1L], first_to = ft_i[1L], is_sets = is_s[1L], first_to_legs = ftl_v[1L])
    pr <- ld$prob / sum(ld$prob)
    m <- sum(ld$legs * pr)
    return(list(mu = m, var = sum(((ld$legs - m)^2) * pr)))
  }

  keys <- paste(ft_i, as.integer(is_s), ftl_v, ph1_c, ph2_c, sep = "_")
  ukeys <- unique(keys)
  u_mu <- numeric(length(ukeys))
  u_va <- numeric(length(ukeys))
  first_idx <- match(ukeys, keys)

  for (j in seq_along(ukeys)) {
    ky <- ukeys[j]
    if (!is.null(cache_env) && exists(ky, envir = cache_env, inherits = FALSE)) {
      hit <- get(ky, envir = cache_env, inherits = FALSE)
      u_mu[j] <- hit[1L]
      u_va[j] <- hit[2L]
    } else {
      i <- first_idx[j]
      ld <- dp_match_legs_dist(ph1_c[i], ph2_c[i], first_to = ft_i[i], is_sets = is_s[i], first_to_legs = ftl_v[i])
      pr <- ld$prob / sum(ld$prob)
      m <- sum(ld$legs * pr)
      v <- sum(((ld$legs - m)^2) * pr)
      u_mu[j] <- m
      u_va[j] <- v
      if (!is.null(cache_env)) assign(ky, c(m, v), envir = cache_env)
    }
  }
  m_idx <- match(keys, ukeys)
  list(mu = u_mu[m_idx], var = u_va[m_idx])
}

.h3_nb_3way_vec <- function(mu1_v, mu2_v, k_v, kmax = 35L) {
  KMAX <- as.integer(kmax)
  kk <- 0:KMAX
  n <- length(mu1_v)
  m1 <- pmax(0.02, as.numeric(mu1_v))
  m2 <- pmax(0.02, as.numeric(mu2_v))
  kv <- rep_len(pmax(0.5, as.numeric(k_v)), n)

  p1_mat <- matrix(
    stats::dnbinom(rep(kk, each = n), size = rep(kv, times = KMAX + 1L), mu = rep(m1, times = KMAX + 1L)),
    nrow = n, ncol = KMAX + 1L
  )
  p2_mat <- matrix(
    stats::dnbinom(rep(kk, each = n), size = rep(kv, times = KMAX + 1L), mu = rep(m2, times = KMAX + 1L)),
    nrow = n, ncol = KMAX + 1L
  )
  p1_mat <- p1_mat / pmax(1e-15, rowSums(p1_mat))
  p2_mat <- p2_mat / pmax(1e-15, rowSums(p2_mat))
  p_tie <- rowSums(p1_mat * p2_mat)
  if (n == 1L) {
    cdf2 <- c(0.0, cumsum(p2_mat[1L, -(KMAX + 1L)]))
    p_w1 <- sum(p1_mat[1L, ] * cdf2)
  } else {
    cdf2 <- cbind(0.0, t(apply(p2_mat[, -(KMAX + 1L), drop = FALSE], 1L, cumsum)))
    p_w1 <- rowSums(p1_mat * cdf2)
  }
  p_w2 <- pmax(0.0, 1.0 - p_w1 - p_tie)
  cbind(p1 = p_w1, tie = p_tie, p2 = p_w2)
}

.h3_resid_mats <- function(df, stats_obj = NULL) {
  mk <- function(pfx, opp) {
    wsv <- pmax(0.0, as.numeric(df[[paste0(pfx, "wsv_365")]]))
    w_ev <- wsv / (wsv + 40.0)
    owsv <- pmax(0.0, as.numeric(df[[paste0(opp, "wsv_365")]]))
    ow_ev <- owsv / (owsv + 40.0)

    r140 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w140_365")]]) / pmax(1.0, wsv), 0.16)
    rt19 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "wt19_365")]]) / pmax(1.0, wsv), 0.08)
    r17x <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w17x_365")]]) / pmax(1.0, wsv), 0.015)

    wls <- pmax(0.0, as.numeric(df[[paste0(pfx, "wl_stg")]]))
    wlf <- pmax(0.0, as.numeric(df[[paste0(pfx, "wl_flr")]]))
    wh <- ifelse(wls > 0 & wlf > 0, 2.0 * wls * wlf / (wls + wlf), 0.0)
    stg_diff <- ifelse(
      wh > 0,
      (as.numeric(df[[paste0(pfx, "w180_stg")]]) / pmax(1.0, wls) -
         as.numeric(df[[paste0(pfx, "w180_flr")]]) / pmax(1.0, wlf)) * (wh / (wh + 30.0)),
      0.0
    )

    cbind(
      ev_f9_gap  = w_ev * (as.numeric(df[[paste0(pfx, "f9_eb")]]) - as.numeric(df[[paste0(pfx, "avg_skill")]])),
      ev_ssd     = w_ev * (as.numeric(df[[paste0(pfx, "ssd_eb")]]) - 35.0),
      ev_cva     = w_ev * as.numeric(df[[paste0(pfx, "cva_eb")]]),
      ev_r140    = w_ev * (r140 - 0.16),
      ev_t19     = w_ev * (rt19 - 0.08),
      ev_17x     = w_ev * (r17x - 0.015),
      opp_avg    = as.numeric(df[[paste0(opp, "avg_skill")]]) - 88.0,
      opp_dw     = ow_ev * (as.numeric(df[[paste0(opp, "dw_eb")]]) - 15.5),
      stg_180_eb = as.numeric(df$is_stage) * stg_diff,
      log_ft     = log(pmax(3.0, as.numeric(df$first_to)) / 6.0)
    )
  }

  M1 <- mk("p1_", "p2_")
  M2 <- mk("p2_", "p1_")
  p <- ncol(M1)
  if (is.null(stats_obj)) {
    Mb <- rbind(M1, M2)
    sd_ <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Mb[, j])
      s <- if (sum(ok) > 10L) stats::sd(Mb[ok, j]) else 1.0
      if (!is.finite(s) || s < 1e-6) 1.0 else s
    }, numeric(1L))
    names(sd_) <- colnames(M1)
    stats_obj <- list(sd_ = sd_)
  }
  sd_vec <- as.numeric(stats_obj$sd_)
  M1[!is.finite(M1)] <- 0.0
  M2[!is.finite(M2)] <- 0.0
  M1 <- sweep(M1, 2L, sd_vec, "/")
  M2 <- sweep(M2, 2L, sd_vec, "/")
  M1[] <- pmax(-4.0, pmin(4.0, M1))
  M2[] <- pmax(-4.0, pmin(4.0, M2))
  list(M1 = M1, M2 = M2, stats = stats_obj)
}

.h3_fit_pois_resid <- function(X, y, log_base_mu, l2) {
  k <- ncol(X)
  fn <- function(par) {
    eta <- pmin(3.5, pmax(-5.0, log_base_mu + par[1L] + as.vector(X %*% par[-1L])))
    sum(exp(eta) - y * eta) + 0.5 * l2 * sum(par[-1L]^2)
  }
  gr <- function(par) {
    eta <- pmin(3.5, pmax(-5.0, log_base_mu + par[1L] + as.vector(X %*% par[-1L])))
    d <- exp(eta) - y
    c(sum(d), as.vector(crossprod(X, d)) + l2 * par[-1L])
  }
  opt <- stats::optim(rep(0.0, k + 1L), fn, gr, method = "BFGS")
  w_vec <- opt$par[-1L]
  if (!is.null(colnames(X))) names(w_vec) <- colnames(X)
  list(b0 = opt$par[1L], w = w_vec)
}

.h3_base_rates <- function(df, pr_a, pr_b, kern_w, prior_legs, beta_3da_transport = 0.0) {
  kw <- as.numeric(kern_w)
  a1 <- as.numeric(df$p1_avg_skill)
  a2 <- as.numeric(df$p2_avg_skill)
  pr1 <- pmin(0.60, pmax(0.02, exp(pr_a + pr_b * a1)))
  pr2 <- pmin(0.60, pmax(0.02, exp(pr_a + pr_b * a2)))
  wl1 <- kw[1L] * as.numeric(df$p1_wl_60) + kw[2L] * as.numeric(df$p1_wl_120) +
    kw[3L] * as.numeric(df$p1_wl_240) + kw[4L] * as.numeric(df$p1_wl_365)
  w1 <- kw[1L] * as.numeric(df$p1_w180_60) + kw[2L] * as.numeric(df$p1_w180_120) +
    kw[3L] * as.numeric(df$p1_w180_240) + kw[4L] * as.numeric(df$p1_w180_365)
  wl2 <- kw[1L] * as.numeric(df$p2_wl_60) + kw[2L] * as.numeric(df$p2_wl_120) +
    kw[3L] * as.numeric(df$p2_wl_240) + kw[4L] * as.numeric(df$p2_wl_365)
  w2 <- kw[1L] * as.numeric(df$p2_w180_60) + kw[2L] * as.numeric(df$p2_w180_120) +
    kw[3L] * as.numeric(df$p2_w180_240) + kw[4L] * as.numeric(df$p2_w180_365)

  bt <- as.numeric(beta_3da_transport %||% 0.0)
  if (is.finite(bt) && bt != 0.0 &&
      all(c("p1_pbp_avg_h3", "p2_pbp_avg_h3") %in% names(df))) {
    pa1_raw <- as.numeric(df$p1_pbp_avg_h3)
    pa2_raw <- as.numeric(df$p2_pbp_avg_h3)
    pa1 <- ifelse(is.finite(pa1_raw), pa1_raw, a1)
    pa2 <- ifelse(is.finite(pa2_raw), pa2_raw, a2)
    d1 <- pmax(-5.0, pmin(5.0, a1 - pa1))
    d2 <- pmax(-5.0, pmin(5.0, a2 - pa2))
    w1 <- w1 * exp(bt * d1)
    w2 <- w2 * exp(bt * d2)
  }

  list(
    r1 = (w1 + prior_legs * pr1) / (wl1 + prior_legs),
    r2 = (w2 + prior_legs * pr2) / (wl2 + prior_legs)
  )
}

.h3_dp_leg_dists_vec <- function(ph1_v,
                                 ph2_v,
                                 ft_v,
                                 is_sets_v,
                                 first_to_legs = 3L,
                                 round_ph = TRUE,
                                 cache_env = NULL) {
  n <- length(ph1_v)
  ph1_c <- pmin(0.96, pmax(0.04, as.numeric(ph1_v)))
  ph2_c <- pmin(0.96, pmax(0.04, as.numeric(ph2_v)))
  if (isTRUE(round_ph)) {
    ph1_c <- round(ph1_c, 3L)
    ph2_c <- round(ph2_c, 3L)
  }
  ft_i <- as.integer(ft_v)
  is_s <- as.logical(is_sets_v)
  ftl_v <- pmax(2L, rep_len(as.integer(first_to_legs), n))

  if (n == 1L && !isTRUE(round_ph)) {
    ld <- dp_match_legs_dist(ph1_c[1L], ph2_c[1L], first_to = ft_i[1L], is_sets = is_s[1L], first_to_legs = ftl_v[1L])
    pr <- ld$prob / sum(ld$prob)
    m <- sum(ld$legs * pr)
    v <- sum(((ld$legs - m)^2) * pr)
    nz <- which(pr > 1e-4)
    p_nz <- pr[nz]
    p_nz <- p_nz / sum(p_nz)
    return(list(mu = m, var = v, m_idx = 1L, u_dist = list(list(legs = ld$legs[nz], prob = p_nz))))
  }

  keys <- paste(ft_i, as.integer(is_s), ftl_v, ph1_c, ph2_c, sep = "_")
  ukeys <- unique(keys)
  u_mu <- numeric(length(ukeys))
  u_va <- numeric(length(ukeys))
  u_dist <- vector("list", length(ukeys))
  first_idx <- match(ukeys, keys)

  for (j in seq_along(ukeys)) {
    ky <- ukeys[j]
    if (!is.null(cache_env) && exists(ky, envir = cache_env, inherits = FALSE)) {
      hit <- get(ky, envir = cache_env, inherits = FALSE)
      u_mu[j] <- hit$mu
      u_va[j] <- hit$var
      u_dist[[j]] <- hit$dist
    } else {
      i <- first_idx[j]
      ld <- dp_match_legs_dist(ph1_c[i], ph2_c[i], first_to = ft_i[i], is_sets = is_s[i], first_to_legs = ftl_v[i])
      pr <- ld$prob / sum(ld$prob)
      m <- sum(ld$legs * pr)
      v <- sum(((ld$legs - m)^2) * pr)
      nz <- which(pr > 1e-4)
      p_nz <- pr[nz]
      p_nz <- p_nz / sum(p_nz)
      dst <- list(legs = ld$legs[nz], prob = p_nz)
      u_mu[j] <- m
      u_va[j] <- v
      u_dist[[j]] <- dst
      if (!is.null(cache_env)) assign(ky, list(mu = m, var = v, dist = dst), envir = cache_env)
    }
  }
  m_idx <- match(keys, ukeys)
  list(mu = u_mu[m_idx], var = u_va[m_idx], m_idx = m_idx, u_dist = u_dist)
}

.h3_3way_exact_L <- function(r1_v, r2_v, dp_obj, nv_visits = 5.0, k_d = 1500.0, kmax_cap = 140L,
                             is_stage_v = NULL, k_3way_stage = NULL, stage_shared_sigma = 0.0,
                             is_sets_v = NULL) {
  n <- length(r1_v)
  u_len <- vapply(dp_obj$u_dist, function(x) length(x$legs), integer(1L))
  r_len <- u_len[dp_obj$m_idx]
  row_i <- rep.int(seq_len(n), r_len)
  u_L <- lapply(dp_obj$u_dist, `[[`, "legs")
  u_P <- lapply(dp_obj$u_dist, `[[`, "prob")
  L_all <- unlist(u_L[dp_obj$m_idx], use.names = FALSE)
  P_all <- unlist(u_P[dp_obj$m_idx], use.names = FALSE)

  stg_row <- if (!is.null(is_stage_v)) rep_len(as.logical(is_stage_v), n) else rep(FALSE, n)
  sets_row <- if (!is.null(is_sets_v)) rep_len(as.logical(is_sets_v), n) else rep(FALSE, n)
  has_k3_stage <- !is.null(k_3way_stage) && is.finite(as.numeric(k_3way_stage))
  use_nb_stage <- has_k3_stage && any(stg_row & !sets_row)
  use_binom_sets_stage <- is.finite(nv_visits) && any(stg_row & sets_row)
  k3_stg <- if (has_k3_stage) max(0.5, as.numeric(k_3way_stage)) else NA_real_
  s_sh <- if ((use_nb_stage || use_binom_sets_stage) && !is.null(stage_shared_sigma) && is.finite(as.numeric(stage_shared_sigma))) {
    max(0.0, as.numeric(stage_shared_sigma))
  } else {
    0.0
  }
  gh_z_sh <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w_sh <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w_sh <- gh_w_sh / sum(gh_w_sh)

  nb_3way_block <- function(m1_b, m2_b, k_b, kmax_b) {
    ns_b <- length(m1_b)
    kk_b <- 0:kmax_b
    p1_b <- matrix(stats::dnbinom(rep(kk_b, each = ns_b), size = rep(k_b, times = kmax_b + 1L), mu = rep(m1_b, times = kmax_b + 1L)), nrow = ns_b)
    p2_b <- matrix(stats::dnbinom(rep(kk_b, each = ns_b), size = rep(k_b, times = kmax_b + 1L), mu = rep(m2_b, times = kmax_b + 1L)), nrow = ns_b)
    p1_b <- p1_b / pmax(1e-15, rowSums(p1_b))
    p2_b <- p2_b / pmax(1e-15, rowSums(p2_b))
    pt_b <- rowSums(p1_b * p2_b)
    if (ns_b == 1L) {
      cdf2_b <- c(0.0, cumsum(p2_b[1L, -(kmax_b + 1L)]))
      pw1_b <- sum(p1_b[1L, ] * cdf2_b)
    } else {
      cdf2_b <- cbind(0.0, t(apply(p2_b[, -(kmax_b + 1L), drop = FALSE], 1L, cumsum)))
      pw1_b <- rowSums(p1_b * cdf2_b)
    }
    list(pw1 = pw1_b, pt = pt_b)
  }

  binom_3way_block <- function(m1_b, m2_b, sz_b, kmax_b) {
    ns_b <- length(m1_b)
    kb <- min(as.integer(sz_b), as.integer(kmax_b))
    kk_b <- 0:kb
    pr1_b <- pmin(0.95, pmax(1e-5, m1_b / sz_b))
    pr2_b <- pmin(0.95, pmax(1e-5, m2_b / sz_b))
    p1_b <- matrix(stats::dbinom(rep(kk_b, each = ns_b), size = sz_b, prob = rep(pr1_b, times = kb + 1L)), nrow = ns_b)
    p2_b <- matrix(stats::dbinom(rep(kk_b, each = ns_b), size = sz_b, prob = rep(pr2_b, times = kb + 1L)), nrow = ns_b)
    p1_b <- p1_b / pmax(1e-15, rowSums(p1_b))
    p2_b <- p2_b / pmax(1e-15, rowSums(p2_b))
    pt_b <- rowSums(p1_b * p2_b)
    if (ns_b == 1L) {
      cdf2_b <- c(0.0, cumsum(p2_b[1L, -(kb + 1L)]))
      pw1_b <- sum(p1_b[1L, ] * cdf2_b)
    } else {
      cdf2_b <- cbind(0.0, t(apply(p2_b[, -(kb + 1L), drop = FALSE], 1L, cumsum)))
      pw1_b <- rowSums(p1_b * cdf2_b)
    }
    list(pw1 = pw1_b, pt = pt_b)
  }

  p3_out <- matrix(0.0, nrow = n, ncol = 3L)
  uL_vals <- sort(unique(L_all))
  for (Lv in uL_vals) {
    sel <- which(L_all == Lv)
    ri <- row_i[sel]
    wi <- P_all[sel]
    m1 <- pmax(0.02, Lv * r1_v[ri])
    m2 <- pmax(0.02, Lv * r2_v[ri])
    m_max <- max(m1, m2)
    ns <- length(ri)
    is_stg_s <- stg_row[ri]
    is_sets_s <- sets_row[ri]
    is_stg_set_s <- is_stg_s & is_sets_s & is.finite(nv_visits)
    is_stg_leg_nb_s <- is_stg_s & !is_sets_s & has_k3_stage

    z_hi <- if (s_sh > 0.0 && any(is_stg_set_s | is_stg_leg_nb_s)) exp(s_sh * max(gh_z_sh) - 0.5 * s_sh^2) else 1.0
    m_tail <- m_max * z_hi
    k_eff_min <- if (any(is_stg_leg_nb_s)) min(k3_stg, min(as.numeric(k_d))) else min(as.numeric(k_d))
    KMAX <- max(20L, min(as.integer(kmax_cap), as.integer(ceiling(m_tail + 6.0 * sqrt(m_tail + m_tail^2 / max(1.0, k_eff_min) + 1.0)))))
    kk <- 0:KMAX

    # Wave 5 Slice 1: Set-Play ONLY uses exact Binomial(size = round(nv_visits * Lv), prob = (m * zf) / size)
    # integrated over stage_shared_sigma, eliminating the 6x-15x NB(size=20) variance explosion in long sets
    # while keeping k_disp_3way_stage = 20 100% untouched on Leg-Play (is_sets_v == FALSE).
    if (all(is_stg_set_s)) {
      sz <- max(1L, as.integer(round(nv_visits * Lv)))
      KMAX_bin <- min(sz, max(20L, min(as.integer(kmax_cap), as.integer(ceiling(m_tail + 6.0 * sqrt(m_tail + 1.0))))))
      pw1 <- numeric(ns)
      pt <- numeric(ns)
      if (s_sh > 0.0) {
        for (gz in seq_along(gh_z_sh)) {
          zf <- exp(s_sh * gh_z_sh[gz] - 0.5 * s_sh^2)
          blk <- binom_3way_block(m1 * zf, m2 * zf, sz, KMAX_bin)
          pw1 <- pw1 + gh_w_sh[gz] * blk$pw1
          pt <- pt + gh_w_sh[gz] * blk$pt
        }
      } else {
        blk <- binom_3way_block(m1, m2, sz, KMAX_bin)
        pw1 <- blk$pw1
        pt <- blk$pt
      }
      pw2 <- pmax(0.0, 1.0 - pw1 - pt)
      p3_out[ri, 1L] <- p3_out[ri, 1L] + wi * pw1
      p3_out[ri, 2L] <- p3_out[ri, 2L] + wi * pt
      p3_out[ri, 3L] <- p3_out[ri, 3L] + wi * pw2
      next
    }

    if (use_nb_stage && s_sh > 0.0 && all(is_stg_leg_nb_s)) {
      pw1 <- numeric(ns)
      pt <- numeric(ns)
      for (gz in seq_along(gh_z_sh)) {
        zf <- exp(s_sh * gh_z_sh[gz] - 0.5 * s_sh^2)
        blk <- nb_3way_block(pmax(0.02, m1 * zf), pmax(0.02, m2 * zf), rep(k3_stg, ns), KMAX)
        pw1 <- pw1 + gh_w_sh[gz] * blk$pw1
        pt <- pt + gh_w_sh[gz] * blk$pt
      }
      pw2 <- pmax(0.0, 1.0 - pw1 - pt)
      p3_out[ri, 1L] <- p3_out[ri, 1L] + wi * pw1
      p3_out[ri, 2L] <- p3_out[ri, 2L] + wi * pt
      p3_out[ri, 3L] <- p3_out[ri, 3L] + wi * pw2
      next
    }

    if (use_nb_stage && all(is_stg_leg_nb_s)) {
      p1_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = k3_stg, mu = rep(m1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = k3_stg, mu = rep(m2, times = KMAX + 1L)), nrow = ns)
    } else if (is.finite(nv_visits)) {
      sz <- max(1L, as.integer(round(nv_visits * Lv)))
      pr1 <- pmin(0.95, pmax(1e-5, m1 / sz))
      pr2 <- pmin(0.95, pmax(1e-5, m2 / sz))
      p1_m <- matrix(stats::dbinom(rep(kk, each = ns), size = sz, prob = rep(pr1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dbinom(rep(kk, each = ns), size = sz, prob = rep(pr2, times = KMAX + 1L)), nrow = ns)
      if (use_nb_stage && any(is_stg_leg_nb_s) && s_sh <= 0.0) {
        si <- which(is_stg_leg_nb_s)
        n_si <- length(si)
        p1_m[si, ] <- matrix(stats::dnbinom(rep(kk, each = n_si), size = k3_stg, mu = rep(m1[si], times = KMAX + 1L)), nrow = n_si)
        p2_m[si, ] <- matrix(stats::dnbinom(rep(kk, each = n_si), size = k3_stg, mu = rep(m2[si], times = KMAX + 1L)), nrow = n_si)
      }
    } else if (all(k_d >= 1000.0) && !any(is_stg_leg_nb_s)) {
      p1_m <- matrix(stats::dpois(rep(kk, each = ns), lambda = rep(m1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dpois(rep(kk, each = ns), lambda = rep(m2, times = KMAX + 1L)), nrow = ns)
    } else {
      kv <- if (length(k_d) == 1L) rep(as.numeric(k_d), ns) else as.numeric(k_d)[ri]
      if (use_nb_stage && any(is_stg_leg_nb_s) && s_sh <= 0.0) kv[is_stg_leg_nb_s] <- k3_stg
      p1_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = rep(kv, times = KMAX + 1L), mu = rep(m1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = rep(kv, times = KMAX + 1L), mu = rep(m2, times = KMAX + 1L)), nrow = ns)
    }
    p1_m <- p1_m / pmax(1e-15, rowSums(p1_m))
    p2_m <- p2_m / pmax(1e-15, rowSums(p2_m))
    pt <- rowSums(p1_m * p2_m)
    if (ns == 1L) {
      cdf2 <- c(0.0, cumsum(p2_m[1L, -(KMAX + 1L)]))
      pw1 <- sum(p1_m[1L, ] * cdf2)
    } else {
      cdf2 <- cbind(0.0, t(apply(p2_m[, -(KMAX + 1L), drop = FALSE], 1L, cumsum)))
      pw1 <- rowSums(p1_m * cdf2)
    }
    if (use_nb_stage && s_sh > 0.0 && any(is_stg_leg_nb_s)) {
      si <- which(is_stg_leg_nb_s)
      pw1_s <- numeric(length(si))
      pt_s <- numeric(length(si))
      for (gz in seq_along(gh_z_sh)) {
        zf <- exp(s_sh * gh_z_sh[gz] - 0.5 * s_sh^2)
        blk <- nb_3way_block(pmax(0.02, m1[si] * zf), pmax(0.02, m2[si] * zf), rep(k3_stg, length(si)), KMAX)
        pw1_s <- pw1_s + gh_w_sh[gz] * blk$pw1
        pt_s <- pt_s + gh_w_sh[gz] * blk$pt
      }
      pw1[si] <- pw1_s
      pt[si] <- pt_s
    }
    if (use_binom_sets_stage && s_sh > 0.0 && any(is_stg_set_s)) {
      si <- which(is_stg_set_s)
      sz <- max(1L, as.integer(round(nv_visits * Lv)))
      KMAX_bin <- min(sz, max(20L, min(as.integer(kmax_cap), as.integer(ceiling(m_tail + 6.0 * sqrt(m_tail + 1.0))))))
      pw1_s <- numeric(length(si))
      pt_s <- numeric(length(si))
      for (gz in seq_along(gh_z_sh)) {
        zf <- exp(s_sh * gh_z_sh[gz] - 0.5 * s_sh^2)
        blk <- binom_3way_block(m1[si] * zf, m2[si] * zf, sz, KMAX_bin)
        pw1_s <- pw1_s + gh_w_sh[gz] * blk$pw1
        pt_s <- pt_s + gh_w_sh[gz] * blk$pt
      }
      pw1[si] <- pw1_s
      pt[si] <- pt_s
    }
    pw2 <- pmax(0.0, 1.0 - pw1 - pt)
    p3_out[ri, 1L] <- p3_out[ri, 1L] + wi * pw1
    p3_out[ri, 2L] <- p3_out[ri, 2L] + wi * pt
    p3_out[ri, 3L] <- p3_out[ri, 3L] + wi * pw2
  }
  p3_out
}

.h3_post_mats <- function(df, r1, r2, e_m1, e_m2, stats_obj = NULL) {
  get_col <- function(nm, fb) {
    if (nm %in% names(df)) as.numeric(df[[nm]]) else fb
  }
  mk <- function(r_own, r_opp, em_own, em_opp, eta_s, pfx, opp) {
    a_own_raw <- as.numeric(df[[paste0(pfx, "avg_skill")]])
    a_opp_raw <- as.numeric(df[[paste0(opp, "avg_skill")]])
    af_own <- get_col(paste0(pfx, "avg_fast"), a_own_raw)
    as_own <- get_col(paste0(pfx, "avg_slow"), a_own_raw)
    af_opp <- get_col(paste0(opp, "avg_fast"), a_opp_raw)
    as_opp <- get_col(paste0(opp, "avg_slow"), a_opp_raw)
    v_own <- get_col(paste0(pfx, "vol_sd"), rep(5.8, nrow(df)))
    v_opp <- get_col(paste0(opp, "vol_sd"), rep(5.8, nrow(df)))
    a_own <- a_own_raw - 88.0
    a_opp <- a_opp_raw - 88.0
    cbind(
      log_r_ratio     = log(pmax(0.02, r_own) / pmax(0.02, r_opp)),
      eta_signed      = eta_s,
      eta_abs         = abs(eta_s),
      log_em_tot      = log(pmax(0.1, em_own + em_opp) / 4.2),
      mom_own         = af_own - as_own,
      mom_opp         = af_opp - as_opp,
      vol_own         = v_own - 5.8,
      vol_opp         = v_opp - 5.8,
      opp_press_x_3da = (a_own * a_opp) / 25.0,
      win_share_asym  = stats::plogis(eta_s) - 0.5
    )
  }
  eta_v <- as.numeric(df$eta_skill)
  Z1 <- mk(r1, r2, e_m1, e_m2,  eta_v, "p1_", "p2_")
  Z2 <- mk(r2, r1, e_m2, e_m1, -eta_v, "p2_", "p1_")
  p <- ncol(Z1)
  if (is.null(stats_obj)) {
    Zb <- rbind(Z1, Z2)
    sd_ <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Zb[, j])
      s <- if (sum(ok) > 10L) stats::sd(Zb[ok, j]) else 1.0
      if (!is.finite(s) || s < 1e-6) 1.0 else s
    }, numeric(1L))
    names(sd_) <- colnames(Z1)
    stats_obj <- list(sd_ = sd_)
  }
  sd_vec <- as.numeric(stats_obj$sd_)
  Z1[!is.finite(Z1)] <- 0.0
  Z2[!is.finite(Z2)] <- 0.0
  Z1 <- sweep(Z1, 2L, sd_vec, "/")
  Z2 <- sweep(Z2, 2L, sd_vec, "/")
  Z1[] <- pmax(-4.0, pmin(4.0, Z1))
  Z2[] <- pmax(-4.0, pmin(4.0, Z2))
  list(Z1 = Z1, Z2 = Z2, stats = stats_obj)
}

#' Physics-derived Double-In (WGP) 180s retention multiplier
#'
#' In 501 Double-In Double-Out, Visit 1 must open on a double (cannot score 180),
#' removing 1 scoring visit out of `E[SV/leg] = clamp(3.881 - 0.0348 * (mean_3da - 90), 3.0, 4.8)`
#' fitted on pre-holdout DartConnect PBP (`n = 11,282`). Returns `(E[SV/leg] - 1) / E[SV/leg]`
#' (~0.733 at 93.5 3DA, 0.717 at 100 3DA, 0.753 at 85 3DA).
#' @noRd
.h3_dido_stage_m <- function(avg1, avg2, default_m = 0.733) {
  a1 <- as.numeric(avg1)
  a2 <- as.numeric(avg2)
  ok <- is.finite(a1) & is.finite(a2)
  mean_3da <- ifelse(ok, 0.5 * (a1 + a2), NA_real_)
  e_sv <- pmin(4.8, pmax(3.0, 3.881 - 0.0348 * (mean_3da - 90.0)))
  ifelse(ok, (e_sv - 1.0) / e_sv, as.numeric(default_m))
}

.h3_eval_core <- function(df,
                          r1,
                          r2,
                          b0,
                          eta_scale,
                          k_disp_legs,
                          sd_form_mult,
                          r_tot_mult,
                          k_disp_sets = 30.0,
                          k_disp_legs_stage = NULL,
                          k_disp_3way_stage = NULL,
                          stage_shared_sigma = 0.0,
                          r_tot_mult_stage = NULL,
                          nv_visits = 5.0,
                          vol_disp_alpha = 0.0,
                          double_in_v = NULL,
                          stage_m_dido = 0.733,
                          dido_sv_physics = TRUE,
                          first_to_legs = 3L,
                          round_ph = TRUE,
                          lm_list = NULL,
                          cache_env = NULL,
                          kmax = 140L,
                          need_3way = TRUE) {
  n <- nrow(df)
  is_sets_v <- as.logical(df$is_sets)
  ftl_v <- if ("first_to_legs" %in% names(df)) {
    v <- suppressWarnings(as.integer(df$first_to_legs))
    fb_ftl <- max(2L, as.integer(first_to_legs[1L]))
    v[is.na(v) | v < 2L] <- fb_ftl
    v
  } else {
    pmax(2L, rep_len(as.integer(first_to_legs), n))
  }
  is_stg_v <- if ("is_stage" %in% names(df)) as.integer(df$is_stage) == 1L else rep(FALSE, n)
  is_dido <- if (!is.null(double_in_v)) rep_len(as.logical(double_in_v), n) else rep(FALSE, n)
  dido_m_v <- if (isTRUE(dido_sv_physics) && all(c("p1_avg_skill", "p2_avg_skill") %in% names(df))) {
    .h3_dido_stage_m(df$p1_avg_skill, df$p2_avg_skill, default_m = stage_m_dido)
  } else if (isTRUE(dido_sv_physics) && all(c("p1_avg", "p2_avg") %in% names(df))) {
    .h3_dido_stage_m(df$p1_avg, df$p2_avg, default_m = stage_m_dido)
  } else {
    rep_len(as.numeric(stage_m_dido), n)
  }
  stage_m <- data.table::fifelse(
    is_dido, dido_m_v,
    1.00
  )
  k_leg_eff <- if (!is.null(k_disp_legs_stage) && is.finite(as.numeric(k_disp_legs_stage))) {
    data.table::fifelse(is_stg_v, as.numeric(k_disp_legs_stage), as.numeric(k_disp_legs))
  } else {
    rep(as.numeric(k_disp_legs), n)
  }
  k_d <- data.table::fifelse(is_sets_v | is_dido, as.numeric(k_disp_sets), k_leg_eff)
  r_tot_mult_v <- if (!is.null(r_tot_mult_stage) && is.finite(as.numeric(r_tot_mult_stage))) {
    data.table::fifelse(is_stg_v, as.numeric(r_tot_mult_stage), as.numeric(r_tot_mult))
  } else {
    rep(as.numeric(r_tot_mult), n)
  }
  msd <- data.table::fifelse(is_sets_v, 0.35, 0.25)
  sd_m <- data.table::fifelse(is_sets_v & !is_dido, 0.60, 1.00)
  ft_num <- as.numeric(df$first_to)
  damp <- data.table::fifelse(
    is_sets_v,
    (3.0 / pmax(3.0, ft_num))^0.175,
    (6.0 / pmax(6.0, ft_num))^0.12
  )
  sd_form <- as.numeric(sd_form_mult) * data.table::fifelse(is_sets_v, 0.24, 0.20) *
    damp * as.numeric(df$vol_mult) * sd_m
  form_sd_eff <- msd * sd_m

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  e_legs <- numeric(n)
  e_m1 <- numeric(n)
  e_m2 <- numeric(n)
  e_tot <- numeric(n)
  e_tot2 <- numeric(n)
  e_cond_var <- numeric(n)
  p3_acc <- matrix(0.0, nrow = n, ncol = 3L)
  eta_v <- as.numeric(eta_scale) * as.numeric(df$eta_skill)
  use_exact_L <- is.null(lm_list) || (!is.null(lm_list[[1L]]$u_dist))

  for (g in seq_along(gh_z)) {
    z <- gh_z[g]
    wg <- gh_w[g]
    if (!is.null(lm_list)) {
      lm_g <- lm_list[[g]]
    } else {
      eta_g <- eta_v + form_sd_eff * z
      lm_g <- .h3_dp_leg_dists_vec(
        stats::plogis(b0 + eta_g), stats::plogis(b0 - eta_g),
        df$first_to, is_sets_v,
        first_to_legs = ftl_v, round_ph = round_ph, cache_env = cache_env
      )
    }
    rf1 <- r1 * stage_m * exp(0.55 * sd_form * z)
    rf2 <- r2 * stage_m * exp(-0.55 * sd_form * z)
    m1_g <- pmax(0.02, lm_g$mu * rf1)
    m2_g <- pmax(0.02, lm_g$mu * rf2)
    mt_g <- m1_g + m2_g
    el2_g <- lm_g$var + lm_g$mu^2
    s_sh_eff <- if (!is.null(stage_shared_sigma) && is.finite(as.numeric(stage_shared_sigma))) {
      data.table::fifelse(is_stg_v, max(0.0, as.numeric(stage_shared_sigma)), 0.0)
    } else {
      rep(0.0, n)
    }
    ev_sh <- exp(s_sh_eff^2) - 1.0
    cond_var_g <- mt_g +
      el2_g * ((rf1^2 + rf2^2) / k_d + ev_sh * ((rf1 + rf2)^2 + (rf1^2 + rf2^2) / k_d)) +
      lm_g$var * (rf1 + rf2)^2

    e_legs <- e_legs + wg * lm_g$mu
    e_m1 <- e_m1 + wg * m1_g
    e_m2 <- e_m2 + wg * m2_g
    e_tot <- e_tot + wg * mt_g
    e_tot2 <- e_tot2 + wg * (mt_g^2)
    e_cond_var <- e_cond_var + wg * cond_var_g
    if (isTRUE(need_3way)) {
      if (use_exact_L) {
        p3_acc <- p3_acc + wg * .h3_3way_exact_L(
          rf1, rf2, lm_g, nv_visits = nv_visits, k_d = k_d, kmax_cap = kmax,
          is_stage_v = is_stg_v, k_3way_stage = k_disp_3way_stage,
          stage_shared_sigma = stage_shared_sigma,
          is_sets_v = is_sets_v
        )
      } else {
        p3_acc <- p3_acc + wg * .h3_nb_3way_vec(m1_g, m2_g, k_d, kmax = kmax)
      }
    }
  }

  var_tot <- e_cond_var + pmax(0.0, e_tot2 - e_tot^2)
  vol_sc <- pmax(0.5, pmin(2.0, as.numeric(df$vol_mult)))^as.numeric(vol_disp_alpha)
  r_tot <- pmin(500.0, pmax(0.5, r_tot_mult_v * vol_sc * (e_tot^2) / pmax(1e-4, var_tot - e_tot)))
  if (isTRUE(need_3way)) {
    p3_acc <- p3_acc / pmax(1e-15, rowSums(p3_acc))
    p1 <- .h3_clip_p(p3_acc[, 1L])
    pt <- .h3_clip_p(p3_acc[, 2L])
    p2 <- .h3_clip_p(p3_acc[, 3L])
    ps <- p1 + pt + p2
    p1 <- p1 / ps
    pt <- pt / ps
    p2 <- p2 / ps
  } else {
    p1 <- rep(1.0 / 3.0, n)
    pt <- rep(1.0 / 3.0, n)
    p2 <- rep(1.0 / 3.0, n)
  }

  list(
    e_legs = e_legs, e_tot = e_tot, e_m1 = e_m1, e_m2 = e_m2,
    var_tot = var_tot, r_tot = r_tot,
    p1 = p1, pt = pt, p2 = p2
  )
}

#' Build Strictly Causal Training Dataset for the H3 180s Model
#'
#' Constructs the date-batched, strictly causal (`< match_date`) pairwise PBP
#' match dataset used by [fit_180s_model_h3()], mirroring the locked OOS harness
#' in `scripts/autoresearch_180s/eval_oos.R`.
#'
#' @param all_matches Match table with `match_id`, `match_date`, `tournament`,
#'   `year`, `tier`, `round`, `is_sets`, `p1_key`, `p2_key`, `p1_score`,
#'   `p2_score`, `p1_avg`, `p2_avg`.
#' @param match_pbp Per-player-match PBP metrics from [compute_match_pbp_metrics()]
#'   joined with `match_date` and `tier`.
#' @param visits Optional visit-level PBP table used only if `match_pbp` lacks
#'   `n_17x_t19` / `n_t19`.
#' @param max_date Optional upper date bound (inclusive).
#' @return A `data.table` with canonical `(k1 < k2)` pairwise PBP matches and
#'   strictly causal pre-match 3DA and PBP features.
#' @export
build_180s_h3_training_data <- function(all_matches,
                                        match_pbp,
                                        visits = NULL,
                                        max_date = NULL) {
  pbp_m <- data.table::as.data.table(match_pbp)
  all_m <- data.table::as.data.table(all_matches)
  pbp_m[, match_date := as.Date(match_date)]
  all_m[, match_date := as.Date(match_date)]
  all_m <- all_m[!is.na(match_date) & !is.na(p1_score) & !is.na(p2_score) & p1_score != p2_score]

  if (!is.null(max_date)) {
    md_cap <- as.Date(max_date)
    pbp_m <- pbp_m[match_date <= md_cap]
    all_m <- all_m[match_date <= md_cap]
  }

  pbp_dt <- pbp_m[!is.na(match_date) & !is.na(legs_played) & legs_played > 0 & !is.na(n_180)]
  if (!all(c("n_17x_t19", "n_t19") %in% names(pbp_dt))) {
    if (!is.null(visits) && nrow(visits) > 0L) {
      v_dt <- data.table::as.data.table(visits)[!is.na(score_before) & score_before > 170L & !is.na(turn_score)]
      v_per_m <- v_dt[, .(
        n_17x_t19 = sum(turn_score %in% c(177L, 174L, 171L)),
        n_t19 = sum(turn_score %in% c(177L, 174L, 171L, 137L, 134L, 133L, 131L, 95L, 57L))
      ), by = .(match_id, player_key)]
      pbp_dt <- merge(pbp_dt, v_per_m, by = c("match_id", "player_key"), all.x = TRUE)
    } else {
      pbp_dt[, `:=`(n_17x_t19 = 0L, n_t19 = 0L)]
    }
  }
  pbp_dt[is.na(n_17x_t19), n_17x_t19 := 0L]
  pbp_dt[is.na(n_t19), n_t19 := 0L]
  if (!("tier" %in% names(pbp_dt))) pbp_dt[, tier := "other"]
  pbp_dt[, is_stage_row := as.integer(tier %in% c("major_tv", "euro_tour", "world_series"))]

  cnt2 <- pbp_dt[, .N, by = match_id][N == 2L]$match_id
  pbp2 <- pbp_dt[match_id %in% cnt2]
  data.table::setorder(pbp2, match_id, player_key)
  pbp2[, slot := seq_len(.N), by = match_id]
  s1 <- pbp2[slot == 1L, .(
    match_id, match_date, k1 = player_key,
    n180_1 = as.integer(n_180), actual_legs = as.integer(legs_played)
  )]
  s2 <- pbp2[slot == 2L, .(match_id, k2 = player_key, n180_2 = as.integer(n_180))]
  pairs <- merge(s1, s2, by = "match_id")

  am_meta <- unique(all_m[, .(
    match_id, tournament = as.character(tournament),
    year = as.integer(year), tier = as.character(tier),
    round = as.character(round), is_sets = as.logical(is_sets),
    p1_score = as.integer(p1_score), p2_score = as.integer(p2_score)
  )], by = "match_id")
  dt <- merge(pairs, am_meta, by = "match_id")
  dt[, is_masters_sets := ((tournament == "the-masters" | grepl("world[-_ ]?masters", tolower(tournament))) & year >= 2025L) |
       grepl("^pdcmastersprelim|^pdcworldmasters", tolower(tournament))]
  dt[, is_sets := is_sets | is_masters_sets]
  dt[, first_to_legs := data.table::fifelse(is_masters_sets, 2L, 3L)]
  dt[, is_masters_sets := NULL]
  dt[, round_ord := .darts_round_ord(round)]
  dt[, first_to := data.table::fifelse(
    tournament == "world-matchplay" & round == "Last 32", 10L,
    data.table::fifelse(
      tournament == "world-matchplay" & round == "Last 16", 11L,
      data.table::fifelse(
        tournament == "world-matchplay" & round == "Quarter-finals", 16L,
        data.table::fifelse(
          tournament == "world-matchplay" & round == "Semi-finals", 17L,
          data.table::fifelse(
            tournament == "world-matchplay" & round == "Final", 18L,
            pmax(p1_score, p2_score)
          )
        )
      )
    )
  )]
  dt[, `:=`(
    is_stage = as.integer(tier %in% c("major_tv", "euro_tour", "world_series")),
    tot_180 = n180_1 + n180_2,
    most_180_outcome = data.table::fifelse(n180_1 > n180_2, "p1", data.table::fifelse(n180_2 > n180_1, "p2", "tie"))
  )]
  dt[, `:=`(p1_score = NULL, p2_score = NULL)]
  dt <- dt[first_to >= 3L & actual_legs >= 3L]
  data.table::setorder(dt, match_date, match_id)

  # Causal opp-, DIDO-, and tier-adjusted 3DA + stage_split_eb (< match_date)
  dido_slugs <- DARTS_DEFAULTS$dido_tournaments
  dido_off   <- DARTS_DEFAULTS$dido_avg_offset
  am_tourn <- if ("tournament" %in% names(all_m)) as.character(all_m$tournament) else rep("", nrow(all_m))
  am_year  <- if ("year" %in% names(all_m)) as.integer(all_m$year) else as.integer(format(all_m$match_date, "%Y"))
  am_tier  <- if ("tier" %in% names(all_m)) as.character(all_m$tier) else rep("other", nrow(all_m))
  am_rord  <- if ("round" %in% names(all_m)) .darts_round_ord(all_m$round) else rep(0L, nrow(all_m))
  am_dido  <- ifelse(am_tourn %in% dido_slugs, dido_off, 0.0)
  a1_raw   <- suppressWarnings(as.numeric(all_m$p1_avg))
  a2_raw   <- suppressWarnings(as.numeric(all_m$p2_avg))
  a1_dido  <- ifelse(is.finite(a1_raw) & a1_raw > 40 & a1_raw < 135, a1_raw + am_dido, NA_real_)
  a2_dido  <- ifelse(is.finite(a2_raw) & a2_raw > 40 & a2_raw < 135, a2_raw + am_dido, NA_real_)
  pc_off   <- ifelse(am_tier == "players_championship", 0.50, 0.0)

  am_long <- data.table::rbindlist(list(
    data.table::data.table(
      match_id = as.character(all_m$match_id),
      match_date = all_m$match_date,
      tournament = am_tourn,
      year = am_year,
      tier = am_tier,
      round_ord = am_rord,
      player_key = as.character(all_m$p1_key),
      avg_raw = a1_raw,
      avg_clean = a1_dido - 0.155 * (data.table::fcoalesce(a2_dido, 88.0) - 90.0) - pc_off
    )[is.finite(avg_clean)],
    data.table::data.table(
      match_id = as.character(all_m$match_id),
      match_date = all_m$match_date,
      tournament = am_tourn,
      year = am_year,
      tier = am_tier,
      round_ord = am_rord,
      player_key = as.character(all_m$p2_key),
      avg_raw = a2_raw,
      avg_clean = a2_dido - 0.155 * (data.table::fcoalesce(a1_dido, 88.0) - 90.0) - pc_off
    )[is.finite(avg_clean)]
  ))
  am_long[, `:=`(
    is_stage_m = as.integer(tier %in% c("major_tv", "euro_tour")),
    is_pro_m   = as.integer(tier %in% c("major_tv", "euro_tour", "players_championship"))
  )]

  am_daily <- am_long[, .(
    n_m = .N,
    n_pro = sum(is_pro_m),
    sum_ac = sum(avg_clean),
    sum_a = sum(avg_raw),
    sum_a2 = sum(avg_raw^2),
    n_stg = sum(is_stage_m),
    sum_ac_stg = sum(avg_clean * is_stage_m),
    n_flr = sum(1L - is_stage_m),
    sum_ac_flr = sum(avg_clean * (1L - is_stage_m))
  ), by = .(player_key, match_date)]
  data.table::setorder(am_daily, player_key, match_date)

  need_pd <- unique(data.table::rbindlist(list(
    dt[, .(player_key = k1, match_date)],
    dt[, .(player_key = k2, match_date)]
  )))
  data.table::setorder(need_pd, player_key, match_date)

  am_split <- split(am_daily, by = "player_key", keep.by = FALSE)
  need_split <- split(need_pd$match_date, need_pd$player_key)

  rat_rows <- lapply(names(need_split), function(pk) {
    ds <- need_split[[pk]]
    nd <- length(ds)
    h <- am_split[[pk]]
    if (is.null(h) || nrow(h) == 0L) {
      return(data.table::data.table(
        player_key = pk, match_date = ds,
        avg_fast = 83.0, avg_slow = 83.0, avg_clean = 83.0,
        stage_split_eb = 0.0, vol_sd = 5.8
      ))
    }
    hd <- as.numeric(h$match_date)
    nh <- nrow(h)
    td <- as.numeric(ds)
    f_num <- 0.0; f_den <- 0.0; s_num <- 0.0; s_den <- 0.0
    v_sum <- 0.0; v_sq <- 0.0; v_den <- 0.0
    ss60_sn <- 0.0; ss60_sd <- 0.0; ss300_sn <- 0.0; ss300_sd <- 0.0
    ss60_fn <- 0.0; ss60_fd <- 0.0; ss300_fn <- 0.0; ss300_fd <- 0.0
    n_tot <- 0.0; n_pro_cum <- 0L; last_d <- hd[1L]
    out_af <- numeric(nd); out_as <- numeric(nd); out_ac <- numeric(nd)
    out_ss <- numeric(nd); out_vs <- numeric(nd)
    j <- 1L
    for (i in seq_len(nd)) {
      d_cur <- td[i]
      while (j <= nh && hd[j] < d_cur) {
        if (n_tot > 0) {
          gap <- hd[j] - last_d
          df_w <- 0.5^(gap / 40.0); ds_w <- 0.5^(gap / 200.0); dv_w <- 0.5^(gap / 365.0)
          d60_w <- 0.5^(gap / 60.0); d300_w <- 0.5^(gap / 300.0)
          f_num <- f_num * df_w; f_den <- f_den * df_w
          s_num <- s_num * ds_w; s_den <- s_den * ds_w
          v_sum <- v_sum * dv_w; v_sq <- v_sq * dv_w; v_den <- v_den * dv_w
          ss60_sn <- ss60_sn * d60_w; ss60_sd <- ss60_sd * d60_w
          ss300_sn <- ss300_sn * d300_w; ss300_sd <- ss300_sd * d300_w
          ss60_fn <- ss60_fn * d60_w; ss60_fd <- ss60_fd * d60_w
          ss300_fn <- ss300_fn * d300_w; ss300_fd <- ss300_fd * d300_w
        }
        f_num <- f_num + h$sum_ac[j]; f_den <- f_den + h$n_m[j]
        s_num <- s_num + h$sum_ac[j]; s_den <- s_den + h$n_m[j]
        v_sum <- v_sum + h$sum_a[j]; v_sq <- v_sq + h$sum_a2[j]; v_den <- v_den + h$n_m[j]
        ss60_sn <- ss60_sn + h$sum_ac_stg[j]; ss60_sd <- ss60_sd + h$n_stg[j]
        ss300_sn <- ss300_sn + h$sum_ac_stg[j]; ss300_sd <- ss300_sd + h$n_stg[j]
        ss60_fn <- ss60_fn + h$sum_ac_flr[j]; ss60_fd <- ss60_fd + h$n_flr[j]
        ss300_fn <- ss300_fn + h$sum_ac_flr[j]; ss300_fd <- ss300_fd + h$n_flr[j]
        n_tot <- n_tot + h$n_m[j]
        n_pro_cum <- n_pro_cum + h$n_pro[j]
        last_d <- hd[j]
        j <- j + 1L
      }
      if (n_tot > 0) {
        gap_t <- d_cur - last_d
        df_w <- 0.5^(gap_t / 40.0); ds_w <- 0.5^(gap_t / 200.0); dv_w <- 0.5^(gap_t / 365.0)
        d60_w <- 0.5^(gap_t / 60.0); d300_w <- 0.5^(gap_t / 300.0)
        tp <- if (n_pro_cum >= 10L) 88.0 else 81.0
        af <- (f_num * df_w + 4.0 * tp) / (f_den * df_w + 4.0)
        as_ <- (s_num * ds_w + 6.0 * tp) / (s_den * ds_w + 6.0)
        out_af[i] <- af
        out_as[i] <- as_
        out_ac[i] <- 0.35 * af + 0.65 * as_

        ws_s <- 0.5 * ss60_sd * d60_w + 0.5 * ss300_sd * d300_w
        ws_f <- 0.5 * ss60_fd * d60_w + 0.5 * ss300_fd * d300_w
        if (ws_s >= 2.0 && ws_f >= 2.0) {
          mu_s <- (0.5 * ss60_sn * d60_w + 0.5 * ss300_sn * d300_w) / ws_s
          mu_f <- (0.5 * ss60_fn * d60_w + 0.5 * ss300_fn * d300_w) / ws_f
          wh <- (ws_s * ws_f) / (ws_s + ws_f)
          out_ss[i] <- max(-4.0, min(4.0, (wh / (wh + 15.0)) * (mu_s - mu_f)))
        } else {
          out_ss[i] <- 0.0
        }

        vd <- v_den * dv_w
        if (vd >= 2.0) {
          mu_v <- (v_sum * dv_w) / vd
          var_v <- max(4.0, (v_sq * dv_w) / vd - mu_v^2)
          out_vs[i] <- sqrt((vd * var_v + 12.0 * 5.8^2) / (vd + 12.0))
        } else {
          out_vs[i] <- 5.8
        }
      } else {
        out_af[i] <- 83.0
        out_as[i] <- 83.0
        out_ac[i] <- 83.0
        out_ss[i] <- 0.0
        out_vs[i] <- 5.8
      }
    }
    data.table::data.table(
      player_key = pk, match_date = ds,
      avg_fast = out_af, avg_slow = out_as, avg_clean = out_ac,
      stage_split_eb = out_ss, vol_sd = out_vs
    )
  })
  rat_dt <- data.table::rbindlist(rat_rows)

  # Causal PBP 180s / T19 / scoring features + scale-matched pbp_3da_clean (< match_date)
  am_opp <- data.table::rbindlist(list(
    data.table::data.table(
      match_id = as.character(all_m$match_id),
      player_key = as.character(all_m$p1_key),
      own_avg_m = a1_raw,
      opp_avg_m = a2_dido,
      tier_m = am_tier,
      tourn_m = am_tourn
    ),
    data.table::data.table(
      match_id = as.character(all_m$match_id),
      player_key = as.character(all_m$p2_key),
      own_avg_m = a2_raw,
      opp_avg_m = a1_dido,
      tier_m = am_tier,
      tourn_m = am_tourn
    )
  ))
  am_opp <- unique(am_opp, by = c("match_id", "player_key"))
  pbp_dt <- merge(pbp_dt, am_opp, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)
  pbp_3da_raw <- if ("pbp_3da" %in% names(pbp_dt)) suppressWarnings(as.numeric(pbp_dt$pbp_3da)) else rep(NA_real_, nrow(pbp_dt))
  pbp_3da_use <- ifelse(is.finite(pbp_3da_raw) & pbp_3da_raw > 40 & pbp_3da_raw < 135, pbp_3da_raw,
                        ifelse(is.finite(pbp_dt$own_avg_m) & pbp_dt$own_avg_m > 40 & pbp_dt$own_avg_m < 135, pbp_dt$own_avg_m, NA_real_))
  pbp_dt[, pbp_3da_clean := pbp_3da_use +
           data.table::fifelse(tourn_m %in% dido_slugs, dido_off, 0.0) -
           0.155 * (data.table::fcoalesce(opp_avg_m, 88.0) - 90.0) -
           data.table::fifelse(tier_m == "players_championship", 0.50, 0.0)]

  pbp_daily <- pbp_dt[, .(
    legs     = sum(legs_played),
    n180     = sum(n_180),
    legs_stg = sum(legs_played * is_stage_row),
    n180_stg = sum(n_180 * is_stage_row),
    legs_flr = sum(legs_played * (1L - is_stage_row)),
    n180_flr = sum(n_180 * (1L - is_stage_row)),
    n_sv     = sum(data.table::fifelse(is.finite(n_scoring_visits), n_scoring_visits, 0)),
    n_140p   = sum(data.table::fifelse(is.finite(n_140_plus), n_140_plus, 0)),
    n_17x    = sum(n_17x_t19),
    n_t19    = sum(n_t19),
    sum_f9   = sum(data.table::fifelse(is.finite(first9_avg), first9_avg * legs_played, 0.0)),
    den_f9   = sum(data.table::fifelse(is.finite(first9_avg), legs_played, 0.0)),
    sum_ssd  = sum(data.table::fifelse(is.finite(scoring_sd), scoring_sd * legs_played, 0.0)),
    den_ssd  = sum(data.table::fifelse(is.finite(scoring_sd), legs_played, 0.0)),
    sum_cva  = sum(data.table::fifelse(is.finite(cva), cva, 0.0)),
    den_cva  = sum(data.table::fifelse(is.finite(co_attempts), co_attempts, 0.0)),
    sum_dw   = sum(data.table::fifelse(is.finite(avg_darts_won) & is.finite(legs_won), avg_darts_won * legs_won, 0.0)),
    den_dw   = sum(data.table::fifelse(is.finite(avg_darts_won) & is.finite(legs_won), legs_won, 0.0)),
    sum_p3   = sum(data.table::fifelse(is.finite(pbp_3da_clean), pbp_3da_clean * legs_played, 0.0)),
    den_p3   = sum(data.table::fifelse(is.finite(pbp_3da_clean), legs_played, 0.0))
  ), by = .(player_key, match_date)]
  data.table::setorder(pbp_daily, player_key, match_date)
  pbp_split <- split(pbp_daily, by = "player_key", keep.by = FALSE)

  hls <- c(60, 60, 120, 120, 240, 240, rep(365, 18L), 120, 120, 365, 365)
  pbp_rows <- lapply(names(need_split), function(pk) {
    ds <- need_split[[pk]]
    nd <- length(ds)
    h <- pbp_split[[pk]]
    if (is.null(h) || nrow(h) == 0L) {
      return(data.table::data.table(
        player_key = pk, match_date = ds,
        wl_60 = 0, w180_60 = 0, wl_120 = 0, w180_120 = 0,
        wl_240 = 0, w180_240 = 0, wl_365 = 0, w180_365 = 0,
        wl_stg = 0, w180_stg = 0, wl_flr = 0, w180_flr = 0,
        wsv_365 = 0, w140_365 = 0, w17x_365 = 0, wt19_365 = 0,
        f9_eb = 96.0, ssd_eb = 35.0, cva_eb = 0.0, dw_eb = 15.5,
        pbp_avg_h3 = NA_real_
      ))
    }
    hd <- as.numeric(h$match_date)
    nh <- nrow(h)
    td <- as.numeric(ds)
    s <- rep(0.0, 28L)
    last_d <- hd[1L]
    has_any <- FALSE
    out <- matrix(0.0, nrow = nd, ncol = 21L)
    j <- 1L
    for (i in seq_len(nd)) {
      d_cur <- td[i]
      while (j <= nh && hd[j] < d_cur) {
        if (has_any) s <- s * (0.5^((hd[j] - last_d) / hls))
        s <- s + c(
          h$legs[j], h$n180[j], h$legs[j], h$n180[j],
          h$legs[j], h$n180[j], h$legs[j], h$n180[j],
          h$legs_stg[j], h$n180_stg[j], h$legs_flr[j], h$n180_flr[j],
          h$n_sv[j], h$n_140p[j], h$n_17x[j], h$n_t19[j],
          h$sum_f9[j], h$den_f9[j], h$sum_ssd[j], h$den_ssd[j],
          h$sum_cva[j], h$den_cva[j], h$sum_dw[j], h$den_dw[j],
          h$sum_p3[j], h$den_p3[j], h$sum_p3[j], h$den_p3[j]
        )
        last_d <- hd[j]
        has_any <- TRUE
        j <- j + 1L
      }
      if (has_any) {
        cur <- s * (0.5^((d_cur - last_d) / hls))
        out[i, 1:16] <- cur[1:16]
        out[i, 17L] <- (cur[17L] + 30.0 * 96.0) / (cur[18L] + 30.0)
        out[i, 18L] <- (cur[19L] + 30.0 * 35.0) / (cur[20L] + 30.0)
        out[i, 19L] <- cur[21L] / (cur[22L] + 40.0)
        out[i, 20L] <- (cur[23L] + 20.0 * 15.5) / (cur[24L] + 20.0)
        p3_den <- 0.4 * cur[26L] + 0.6 * cur[28L]
        out[i, 21L] <- if (p3_den > 0) (0.4 * cur[25L] + 0.6 * cur[27L]) / p3_den else NA_real_
      } else {
        out[i, 17L] <- 96.0
        out[i, 18L] <- 35.0
        out[i, 19L] <- 0.0
        out[i, 20L] <- 15.5
        out[i, 21L] <- NA_real_
      }
    }
    res <- data.table::as.data.table(out)
    data.table::setnames(res, c(
      "wl_60", "w180_60", "wl_120", "w180_120",
      "wl_240", "w180_240", "wl_365", "w180_365",
      "wl_stg", "w180_stg", "wl_flr", "w180_flr",
      "wsv_365", "w140_365", "w17x_365", "wt19_365",
      "f9_eb", "ssd_eb", "cva_eb", "dw_eb", "pbp_avg_h3"
    ))
    res[, `:=`(player_key = pk, match_date = ds)]
    res
  })
  pbp_feat <- data.table::rbindlist(pbp_rows)
  p_all <- merge(rat_dt, pbp_feat, by = c("player_key", "match_date"))

  p_cols <- setdiff(names(p_all), c("player_key", "match_date"))
  p1_dt <- data.table::copy(p_all)
  data.table::setnames(p1_dt, c("player_key", p_cols), c("k1", paste0("p1_", p_cols)))
  p2_dt <- data.table::copy(p_all)
  data.table::setnames(p2_dt, c("player_key", p_cols), c("k2", paste0("p2_", p_cols)))

  dt <- merge(dt, p1_dt, by = c("k1", "match_date"), all.x = TRUE, sort = FALSE)
  dt <- merge(dt, p2_dt, by = c("k2", "match_date"), all.x = TRUE, sort = FALSE)

  # Strictly causal within-tournament prior-round momentum (< match_date OR same-day round_ord < r_i)
  am_long[, ty := paste(tournament, year, sep = "|")]
  el_map <- split(am_long[, .(ty, match_date, round_ord, player_key, avg_clean)], by = "ty", keep.by = FALSE)
  n_dt <- nrow(dt)
  p1_mom <- numeric(n_dt)
  p2_mom <- numeric(n_dt)
  if (n_dt > 0L) {
    ty_v <- paste(dt$tournament, dt$year, sep = "|")
    for (i in seq_len(n_dt)) {
      h <- el_map[[ty_v[i]]]
      if (is.null(h) || nrow(h) == 0L) next
      d_i <- dt$match_date[i]
      r_i <- dt$round_ord[i]
      h_pri <- h[(match_date < d_i | (match_date == d_i & round_ord > 0L & r_i > 0L & round_ord < r_i)) &
                   as.numeric(d_i - match_date) <= 21.0]
      if (nrow(h_pri) == 0L) next
      s1 <- h_pri[player_key == dt$k1[i]]
      if (nrow(s1) > 0L) {
        nm1 <- nrow(s1)
        p1_mom[i] <- max(-8.0, min(8.0, (nm1 / (nm1 + 1.5)) * (mean(s1$avg_clean) - dt$p1_avg_clean[i])))
      }
      s2 <- h_pri[player_key == dt$k2[i]]
      if (nrow(s2) > 0L) {
        nm2 <- nrow(s2)
        p2_mom[i] <- max(-8.0, min(8.0, (nm2 / (nm2 + 1.5)) * (mean(s2$avg_clean) - dt$p2_avg_clean[i])))
      }
    }
  }
  dt[, `:=`(
    p1_live_tourn_mom = p1_mom,
    p2_live_tourn_mom = p2_mom,
    p1_avg_skill = p1_avg_clean + 0.60 * as.numeric(is_stage) * p1_stage_split_eb + 0.25 * p1_mom,
    p2_avg_skill = p2_avg_clean + 0.60 * as.numeric(is_stage) * p2_stage_split_eb + 0.25 * p2_mom
  )]
  dt[, `:=`(
    p1_pbp_avg_h3 = data.table::fcoalesce(as.numeric(p1_pbp_avg_h3), as.numeric(p1_avg_clean)),
    p2_pbp_avg_h3 = data.table::fcoalesce(as.numeric(p2_pbp_avg_h3), as.numeric(p2_avg_clean)),
    eta_skill = 0.088 * (p1_avg_skill - p2_avg_skill),
    vol_mult = sqrt(0.5 * (p1_vol_sd^2 + p2_vol_sd^2)) / 5.8
  )]
  data.table::setorder(dt, match_date, match_id)
  dt
}

#' Fit the Production Wave 2 H3 180s Model
#'
#' Fits the two-stage Wave 2 champion (`h2_disp_k_b0_and_form_calib` +
#' `h3_evidence_gated_t19_f9_opp_tempo`):
#' 1. Skill-conditioned Poisson 180s/leg prior (`pr_a`, `pr_b`).
#' 2. Exact DP leg-count calibration (`b0`, `eta_scale`) minimizing leg-count MSE.
#' 3. Multi-horizon decay kernel (`kern_w`) and EB `prior_legs` selection.
#' 4. 4-fold tournament-blocked CV for the 10-feature evidence-gated L2 Poisson
#'    log-rate residual (`m_resid`).
#' 5. Strictly out-of-fold calibration of NB dispersion (`k_disp_legs`), GH
#'    form-shock damping (`sd_form_mult`), and Total 180s NB dispersion scale
#'    (`r_tot_mult`) minimizing Joint 180s LL.
#'
#' @param train_df Pairwise causal training `data.table` from
#'   [build_180s_h3_training_data()] (or the locked autoresearch feature cache).
#' @return An object of class `"darts_180s_h3_model"`.
#' @export
fit_180s_model_h3 <- function(train_df) {
  tr_dt <- data.table::as.data.table(train_df)
  if (nrow(tr_dt) < 200L) {
    return(MODEL_180S_H3_DEFAULTS)
  }

  pr_df <- data.table::rbindlist(list(
    tr_dt[, .(n180 = n180_1, legs = actual_legs, avg = p1_avg_skill)],
    tr_dt[, .(n180 = n180_2, legs = actual_legs, avg = p2_avg_skill)]
  ))[legs > 0 & is.finite(n180) & is.finite(avg)]
  m_pr <- stats::glm(n180 ~ offset(log(legs)) + avg, data = pr_df, family = stats::poisson())
  cc <- stats::coef(m_pr)
  pr_a <- unname(cc[1L])
  pr_b <- unname(cc[2L])

  dp_cache <- new.env(hash = TRUE, parent = emptyenv())
  ftl_tr <- if ("first_to_legs" %in% names(tr_dt)) {
    v <- suppressWarnings(as.integer(tr_dt$first_to_legs))
    v[is.na(v) | v < 2L] <- 3L
    v
  } else {
    rep(3L, nrow(tr_dt))
  }

  # Step 1: Calibrate (b0, eta_scale) on actual_legs MSE
  best_lmse <- Inf
  best_b0 <- 0.51
  best_es <- 1.0
  for (b0 in c(0.45, 0.51, 0.58, 0.65)) {
    for (es in c(0.80, 0.95, 1.10, 1.25)) {
      lm <- .h3_dp_leg_moments_vec(
        stats::plogis(b0 + es * tr_dt$eta_skill),
        stats::plogis(b0 - es * tr_dt$eta_skill),
        tr_dt$first_to, tr_dt$is_sets,
        first_to_legs = ftl_tr,
        cache_env = dp_cache
      )
      mse <- mean((tr_dt$actual_legs - lm$mu)^2)
      if (mse < best_lmse) {
        best_lmse <- mse
        best_b0 <- b0
        best_es <- es
      }
    }
  }

  # Step 2: Tune structural decay kernel & prior_legs
  kern_grid <- list(
    k_60_240  = c(0.5, 0.0, 0.5, 0.0),
    k_120_365 = c(0.0, 0.4, 0.0, 0.6),
    k_365     = c(0.0, 0.0, 0.0, 1.0)
  )
  pl_grid <- c(35.0, 60.0, 90.0, 130.0)
  best_rnll <- Inf
  best_kern <- kern_grid$k_60_240
  best_pl <- 45.0
  for (knm in names(kern_grid)) {
    kw <- kern_grid[[knm]]
    for (pl in pl_grid) {
      br <- .h3_base_rates(tr_dt, pr_a, pr_b, kw, pl)
      nll <- -0.5 * (
        mean(stats::dpois(tr_dt$n180_1, pmax(0.02, tr_dt$actual_legs * br$r1), log = TRUE)) +
          mean(stats::dpois(tr_dt$n180_2, pmax(0.02, tr_dt$actual_legs * br$r2), log = TRUE))
      )
      if (nll < best_rnll) {
        best_rnll <- nll
        best_kern <- kw
        best_pl <- pl
      }
    }
  }
  br_tr <- .h3_base_rates(tr_dt, pr_a, pr_b, best_kern, best_pl)

  # Step 3: Tune evidence-gated Poisson log-rate residual strictly via 4-fold tournament CV
  tourns <- sort(unique(as.character(tr_dt$tournament)))
  t_fold <- stats::setNames(((seq_along(tourns) - 1L) %% 4L) + 1L, tourns)
  fold_id <- unname(t_fold[as.character(tr_dt$tournament)])

  rm_all <- .h3_resid_mats(tr_dt, NULL)
  l2_grid <- c(25.0, 100.0, 300.0, 1000.0, 4000.0)
  best_l2 <- 300.0
  best_cv_nll <- Inf
  best_oof_r1 <- br_tr$r1
  best_oof_r2 <- br_tr$r2

  for (l2 in l2_grid) {
    o_r1 <- numeric(nrow(tr_dt))
    o_r2 <- numeric(nrow(tr_dt))
    for (f in 1:4) {
      va <- which(fold_id == f)
      tr <- which(fold_id != f)
      if (length(va) == 0L || length(tr) == 0L) next
      X_tr <- rbind(rm_all$M1[tr, , drop = FALSE], rm_all$M2[tr, , drop = FALSE])
      y_tr <- c(tr_dt$n180_1[tr], tr_dt$n180_2[tr])
      off_tr <- log(pmax(0.02, c(
        tr_dt$actual_legs[tr] * br_tr$r1[tr],
        tr_dt$actual_legs[tr] * br_tr$r2[tr]
      )))
      mf <- .h3_fit_pois_resid(X_tr, y_tr, off_tr, l2 = l2)
      o_r1[va] <- pmin(0.65, pmax(0.02, br_tr$r1[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M1[va, , drop = FALSE] %*% mf$w))))))
      o_r2[va] <- pmin(0.65, pmax(0.02, br_tr$r2[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M2[va, , drop = FALSE] %*% mf$w))))))
    }
    nll <- -0.5 * (
      mean(stats::dpois(tr_dt$n180_1, pmax(0.02, tr_dt$actual_legs * o_r1), log = TRUE)) +
        mean(stats::dpois(tr_dt$n180_2, pmax(0.02, tr_dt$actual_legs * o_r2), log = TRUE))
    )
    if (nll < best_cv_nll) {
      best_cv_nll <- nll
      best_l2 <- l2
      best_oof_r1 <- o_r1
      best_oof_r2 <- o_r2
    }
  }

  m_resid <- .h3_fit_pois_resid(
    rbind(rm_all$M1, rm_all$M2),
    c(tr_dt$n180_1, tr_dt$n180_2),
    log(pmax(0.02, c(tr_dt$actual_legs * br_tr$r1, tr_dt$actual_legs * br_tr$r2))),
    l2 = best_l2
  )

  # Step 4: Precompute exact GH DP leg distributions once, then calibrate exact DP leg-PMF
  # finite-visit Binomial nv_visits, sd_form_mult, bounded LTV r_tot_mult, and player-vol
  # dispersion exponent vol_disp_alpha strictly on OOF rates
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  is_sets_v <- as.logical(tr_dt$is_sets)
  msd_v <- data.table::fifelse(is_sets_v, 0.35, 0.25)
  sd_m_v <- data.table::fifelse(is_sets_v, 0.60, 1.00)
  form_sd_eff_v <- msd_v * sd_m_v
  eta_v <- best_es * tr_dt$eta_skill
  dp_dist_cache <- new.env(hash = TRUE, parent = emptyenv())
  lm_precomp <- lapply(gh_z, function(z) {
    eta_g <- eta_v + form_sd_eff_v * z
    .h3_dp_leg_dists_vec(
      stats::plogis(best_b0 + eta_g), stats::plogis(best_b0 - eta_g),
      tr_dt$first_to, is_sets_v,
      first_to_legs = ftl_tr,
      cache_env = dp_dist_cache
    )
  })

  best_jll <- Inf
  best_kd <- 1500.0
  best_sfm <- 0.0
  best_rtm <- 2.5
  best_nv <- 5.0
  best_vda <- 0.0
  vol_tr <- pmax(0.5, pmin(2.0, as.numeric(tr_dt$vol_mult)))
  for (nv in c(Inf, 8.0, 5.0, 3.5)) {
    for (sfm in c(0.0, 0.25, 0.55)) {
      ev <- .h3_eval_core(
        tr_dt, best_oof_r1, best_oof_r2, best_b0, best_es, 1500.0, sfm, 1.0,
        nv_visits = nv, vol_disp_alpha = 0.0,
        lm_list = lm_precomp, need_3way = TRUE
      )
      ll_m <- mean(.h3_ll_3way(tr_dt$most_180_outcome, ev$p1, ev$pt, ev$p2))
      for (rtm in c(0.75, 1.0, 1.35, 1.80, 2.50)) {
        for (vda in c(-1.5, -0.75, 0.0, 0.75)) {
          ll_t <- -mean(stats::dnbinom(
            as.integer(tr_dt$tot_180),
            size = pmin(500.0, pmax(0.5, ev$r_tot * rtm * (vol_tr^vda))),
            mu = ev$e_tot, log = TRUE
          ))
          jll <- 0.5 * (ll_t + ll_m)
          if (jll < best_jll) {
            best_jll <- jll
            best_nv <- nv
            best_sfm <- sfm
            best_rtm <- rtm
            best_vda <- vda
          }
        }
      }
    }
  }

  # Step 5: Symmetric (k1 <-> k2 exchangeable) L2 Poisson ridge post-DP residual head
  ev_oof <- .h3_eval_core(
    tr_dt, best_oof_r1, best_oof_r2, best_b0, best_es, best_kd, best_sfm, best_rtm,
    nv_visits = best_nv, vol_disp_alpha = best_vda,
    lm_list = lm_precomp, need_3way = FALSE
  )
  pm_all <- .h3_post_mats(tr_dt, best_oof_r1, best_oof_r2, ev_oof$e_m1, ev_oof$e_m2, NULL)
  best_l2p <- 10000.0
  best_post_cv <- Inf
  for (l2p in c(200.0, 1000.0, 4000.0, 15000.0, 60000.0)) {
    om1 <- numeric(nrow(tr_dt))
    om2 <- numeric(nrow(tr_dt))
    for (f in 1:4) {
      va <- which(fold_id == f)
      tr_i <- which(fold_id != f)
      if (length(va) == 0L || length(tr_i) == 0L) next
      Xp <- rbind(pm_all$Z1[tr_i, , drop = FALSE], pm_all$Z2[tr_i, , drop = FALSE])
      yp <- c(tr_dt$n180_1[tr_i], tr_dt$n180_2[tr_i])
      offp <- log(pmax(0.02, c(ev_oof$e_m1[tr_i], ev_oof$e_m2[tr_i])))
      mp <- .h3_fit_pois_resid(Xp, yp, offp, l2 = l2p)
      om1[va] <- pmax(0.02, ev_oof$e_m1[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z1[va, , drop = FALSE] %*% mp$w)))))
      om2[va] <- pmax(0.02, ev_oof$e_m2[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z2[va, , drop = FALSE] %*% mp$w)))))
    }
    cv_t <- -mean(stats::dnbinom(as.integer(tr_dt$tot_180), size = ev_oof$r_tot, mu = om1 + om2, log = TRUE))
    if (cv_t < best_post_cv) {
      best_post_cv <- cv_t
      best_l2p <- l2p
    }
  }
  m_post <- .h3_fit_pois_resid(
    rbind(pm_all$Z1, pm_all$Z2),
    c(tr_dt$n180_1, tr_dt$n180_2),
    log(pmax(0.02, c(ev_oof$e_m1, ev_oof$e_m2))),
    l2 = best_l2p
  )

  structure(
    list(
      name = MODEL_180S_H3_VERSION,
      model_version = MODEL_180S_H3_VERSION,
      pr_a = pr_a,
      pr_b = pr_b,
      kern_w = best_kern,
      prior_legs = best_pl,
      rm_stats = rm_all$stats,
      m_resid = m_resid,
      best_l2 = best_l2,
      b0 = best_b0,
      eta_scale = best_es,
      k_disp_legs = best_kd,
      k_disp_legs_stage = 20.0,
      k_disp_sets = 30.0,
      k_disp_3way_stage = 20.0,
      stage_shared_sigma = 0.20,
      beta_3da_transport = 0.06,
      stage_split_180_weight = 0.60,
      live_mom_180_weight = 0.25,
      sd_form_mult = best_sfm,
      r_tot_mult = best_rtm,
      r_tot_mult_stage = 1.00,
      stage_m_dido = 0.733,
      dido_sv_physics = TRUE,
      nv_visits = best_nv,
      vol_disp_alpha = best_vda,
      pm_stats = pm_all$stats,
      m_post = m_post,
      best_l2p = best_l2p,
      n_train = as.integer(nrow(tr_dt)),
      train_date_min = if ("match_date" %in% names(tr_dt)) format(min(tr_dt$match_date), "%Y-%m-%d") else NA_character_,
      train_date_max = if ("match_date" %in% names(tr_dt)) format(max(tr_dt$match_date), "%Y-%m-%d") else NA_character_,
      fitted_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    ),
    class = "darts_180s_h3_model"
  )
}

#' Batch Predict Total 180s & 3-Way Most 180s via the Wave 3 180s Model
#'
#' Vectorized batch predictor maintaining bit-for-bit parity with
#' `scripts/autoresearch_180s/candidate.R`.
#'
#' @param model A `"darts_180s_h3_model"` object from [fit_180s_model_h3()]
#'   (defaults to `MODEL_180S_H3_DEFAULTS`).
#' @param newdata Pairwise feature table matching [build_180s_h3_training_data()].
#' @param first_to_legs Legs per set for set-play rows (default `3L`).
#' @param kmax Maximum count support cap for exact 3-way comparison (default `140L`).
#' @return A `data.table` with `match_id`, `exp_tot_180`, `exp_180_1`,
#'   `exp_180_2`, `r_tot`, `p_most_1`, `p_most_tie`, `p_most_2`, `r1_adj`,
#'   `r2_adj`, and `exp_legs`.
#' @export
predict_180s_h3_batch <- function(model = NULL,
                                  newdata,
                                  first_to_legs = 3L,
                                  kmax = 140L) {
  mod <- model %||% MODEL_180S_H3_DEFAULTS
  nx <- data.table::as.data.table(newdata)
  br <- .h3_base_rates(
    nx, mod$pr_a, mod$pr_b, mod$kern_w, mod$prior_legs,
    beta_3da_transport = mod$beta_3da_transport %||% 0.0
  )
  rm <- .h3_resid_mats(nx, mod$rm_stats)
  s1 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M1 %*% as.numeric(mod$m_resid$w))))
  s2 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M2 %*% as.numeric(mod$m_resid$w))))
  r1 <- pmin(0.65, pmax(0.02, br$r1 * exp(s1)))
  r2 <- pmin(0.65, pmax(0.02, br$r2 * exp(s2)))

  nv_use <- mod$nv_visits %||% 5.0
  vda_use <- mod$vol_disp_alpha %||% 0.0
  k_leg_stg <- mod$k_disp_legs_stage %||% NULL
  k_3w_stg <- mod$k_disp_3way_stage %||% NULL
  s_sh_stg <- mod$stage_shared_sigma %||% 0.0
  rtm_stg <- mod$r_tot_mult_stage %||% NULL
  dido_v <- if ("double_in" %in% names(nx)) nx$double_in else NULL

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  is_sets_v <- as.logical(nx$is_sets)
  is_dido_v <- if (!is.null(dido_v)) rep_len(as.logical(dido_v), nrow(nx)) else rep(FALSE, nrow(nx))
  msd_v <- data.table::fifelse(is_sets_v, 0.35, 0.25)
  sd_m_v <- data.table::fifelse(is_sets_v & !is_dido_v, 0.60, 1.00)
  fse_v <- msd_v * sd_m_v
  eta_v <- as.numeric(mod$eta_scale) * as.numeric(nx$eta_skill)
  ftl_vec <- if ("first_to_legs" %in% names(nx)) {
    v <- as.integer(nx$first_to_legs)
    v[is.na(v) | v < 2L] <- as.integer(first_to_legs)
    v
  } else {
    rep(as.integer(first_to_legs), nrow(nx))
  }
  dp_cache <- new.env(hash = TRUE, parent = emptyenv())
  lm_list_te <- lapply(gh_z, function(z) {
    eta_g <- eta_v + fse_v * z
    .h3_dp_leg_dists_vec(
      stats::plogis(mod$b0 + eta_g), stats::plogis(mod$b0 - eta_g),
      nx$first_to, is_sets_v,
      first_to_legs = ftl_vec, cache_env = dp_cache
    )
  })

  if (!is.null(mod$m_post) && !is.null(mod$pm_stats)) {
    ev0 <- .h3_eval_core(
      nx, r1, r2,
      b0 = mod$b0,
      eta_scale = mod$eta_scale,
      k_disp_legs = mod$k_disp_legs,
      sd_form_mult = mod$sd_form_mult,
      r_tot_mult = mod$r_tot_mult,
      k_disp_sets = mod$k_disp_sets %||% 30.0,
      k_disp_legs_stage = k_leg_stg,
      k_disp_3way_stage = k_3w_stg,
      stage_shared_sigma = s_sh_stg,
      r_tot_mult_stage = rtm_stg,
      nv_visits = nv_use,
      vol_disp_alpha = vda_use,
      double_in_v = dido_v,
      first_to_legs = ftl_vec,
      lm_list = lm_list_te,
      kmax = kmax,
      need_3way = FALSE
    )
    pm <- .h3_post_mats(nx, r1, r2, ev0$e_m1, ev0$e_m2, mod$pm_stats)
    d1 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z1 %*% as.numeric(mod$m_post$w))))
    d2 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z2 %*% as.numeric(mod$m_post$w))))
    r1 <- pmin(0.65, pmax(0.02, r1 * exp(d1)))
    r2 <- pmin(0.65, pmax(0.02, r2 * exp(d2)))
  }

  ev <- .h3_eval_core(
    nx, r1, r2,
    b0 = mod$b0,
    eta_scale = mod$eta_scale,
    k_disp_legs = mod$k_disp_legs,
    sd_form_mult = mod$sd_form_mult,
    r_tot_mult = mod$r_tot_mult,
    k_disp_sets = mod$k_disp_sets %||% 30.0,
    k_disp_legs_stage = k_leg_stg,
    k_disp_3way_stage = k_3w_stg,
    stage_shared_sigma = s_sh_stg,
    r_tot_mult_stage = rtm_stg,
    nv_visits = nv_use,
    vol_disp_alpha = vda_use,
    double_in_v = dido_v,
    first_to_legs = ftl_vec,
    lm_list = lm_list_te,
    kmax = kmax,
    need_3way = TRUE
  )
  data.table::data.table(
    match_id    = if ("match_id" %in% names(nx)) as.character(nx$match_id) else as.character(seq_len(nrow(nx))),
    exp_tot_180 = ev$e_tot,
    exp_180_1   = ev$e_m1,
    exp_180_2   = ev$e_m2,
    r_tot       = ev$r_tot,
    p_most_1    = ev$p1,
    p_most_tie  = ev$pt,
    p_most_2    = ev$p2,
    r1_adj      = r1,
    r2_adj      = r2,
    exp_legs    = ev$e_legs
  )
}

#' Compute Per-Player Wave 2 H3 180s Adjustment Features
#'
#' Computes strictly causal (`match_date < as_of_date`) multi-horizon decayed
#' 180s counts/legs, T19 cover-shot shares (`t19_share`, `t19_17x_share`),
#' 140+/visit density (`rate_140_plus_365`), Empirical-Bayes First-9 average
#' (`f9_avg`), scoring visit SD (`scoring_sd`), finishing CVA (`cva_eb_365`),
#' darts-per-leg-won tempo (`darts_won_avg`), and stage-vs-floor 180s split
#' (`stg_180_diff_eb`) for every player in `ratings` (with zero NaNs on unseen
#' players).
#'
#' @param match_pbp Tibble of per-player-match PBP metrics from
#'   [compute_match_pbp_metrics()] joined with `match_date` (and optionally `tier`).
#' @param ratings Optional player ratings tibble with `player_key` and `avg_skill`.
#' @param visits Optional visit-level PBP table used only if `match_pbp` lacks
#'   `n_17x_t19` / `n_t19`.
#' @param as_of_date Strict cutoff date (`match_date < as_of_date`). Defaults to
#'   `max(match_date) + 1`.
#' @param model Optional `"darts_180s_h3_model"` object (defaults to
#'   `MODEL_180S_H3_DEFAULTS`).
#' @param all_matches Optional full match table with `match_id`, `p1_key`,
#'   `p2_key`, `p1_avg`, `p2_avg`, `tier`, `tournament` used to place
#'   `pbp_avg_h3` on the exact same opp+DIDO+PC-adjusted 3DA scale as
#'   `avg_clean` (eliminating scale mismatch against zero-PBP qualifiers).
#' @return A tibble with one row per `player_key` and zero NaN/Inf values.
#' @export
compute_player_180s_features <- function(match_pbp,
                                         ratings = NULL,
                                         visits = NULL,
                                         as_of_date = NULL,
                                         model = NULL,
                                         all_matches = NULL) {
  mod <- model %||% MODEL_180S_H3_DEFAULTS
  kw <- as.numeric(mod$kern_w)
  pl <- as.numeric(mod$prior_legs)
  pr_a <- as.numeric(mod$pr_a)
  pr_b <- as.numeric(mod$pr_b)

  pbp_dt <- if (!is.null(match_pbp) && nrow(match_pbp) > 0L) {
    data.table::as.data.table(match_pbp)
  } else {
    data.table::data.table()
  }

  if (nrow(pbp_dt) > 0L) {
    pbp_dt <- pbp_dt[!is.na(match_date) & !is.na(legs_played) & legs_played > 0 & !is.na(n_180)]
    pbp_dt[, match_date := as.Date(match_date)]
  }

  if (is.null(as_of_date)) {
    as_of_d <- if (nrow(pbp_dt) > 0L) max(pbp_dt$match_date, na.rm = TRUE) + 1L else Sys.Date()
  } else {
    as_of_d <- as.Date(as_of_date)
  }

  if (nrow(pbp_dt) > 0L) {
    pbp_sub <- pbp_dt[match_date < as_of_d]
  } else {
    pbp_sub <- data.table::data.table()
  }

  if (nrow(pbp_sub) > 0L) {
    if (!all(c("n_17x_t19", "n_t19") %in% names(pbp_sub))) {
      if (!is.null(visits) && nrow(visits) > 0L) {
        v_dt <- data.table::as.data.table(visits)[!is.na(score_before) & score_before > 170L & !is.na(turn_score)]
        v_per_m <- v_dt[, .(
          n_17x_t19 = sum(turn_score %in% c(177L, 174L, 171L)),
          n_t19 = sum(turn_score %in% c(177L, 174L, 171L, 137L, 134L, 133L, 131L, 95L, 57L))
        ), by = .(match_id, player_key)]
        pbp_sub <- merge(pbp_sub, v_per_m, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)
      } else {
        pbp_sub[, `:=`(n_17x_t19 = 0L, n_t19 = 0L)]
      }
    }
    ensure_num <- function(col_nm, default_v = NA_real_) {
      if (col_nm %in% names(pbp_sub)) as.numeric(pbp_sub[[col_nm]]) else rep(default_v, nrow(pbp_sub))
    }
    da <- pmax(0.0, as.numeric(as_of_d - pbp_sub$match_date))
    is_stg_r <- if ("tier" %in% names(pbp_sub)) {
      as.integer(as.character(pbp_sub$tier) %in% c("major_tv", "euro_tour", "world_series"))
    } else {
      rep(0L, nrow(pbp_sub))
    }

    w60 <- 0.5^(da / 60.0)
    w120 <- 0.5^(da / 120.0)
    w240 <- 0.5^(da / 240.0)
    w365 <- 0.5^(da / 365.0)

    legs_v <- as.numeric(pbp_sub$legs_played)
    n180_v <- as.numeric(pbp_sub$n_180)
    nsv_v <- data.table::fcoalesce(ensure_num("n_scoring_visits", 0.0), 0.0)
    n140_v <- data.table::fcoalesce(ensure_num("n_140_plus", 0.0), 0.0)
    n17x_v <- data.table::fcoalesce(ensure_num("n_17x_t19", 0.0), 0.0)
    nt19_v <- data.table::fcoalesce(ensure_num("n_t19", 0.0), 0.0)
    f9_v <- ensure_num("first9_avg")
    ssd_v <- ensure_num("scoring_sd")
    cva_v <- ensure_num("cva")
    co_att_v <- ensure_num("co_attempts")
    dw_v <- ensure_num("avg_darts_won")
    lw_v <- ensure_num("legs_won")
    dido_slugs <- DARTS_DEFAULTS$dido_tournaments
    dido_off   <- DARTS_DEFAULTS$dido_avg_offset
    if ("pbp_3da_clean" %in% names(pbp_sub)) {
      p3da_v <- ensure_num("pbp_3da_clean")
    } else {
      p3da_raw <- ensure_num("pbp_3da")
      opp_v <- ensure_num("opp_avg", NA_real_)
      tier_v <- if ("tier" %in% names(pbp_sub)) as.character(pbp_sub$tier) else rep("", nrow(pbp_sub))
      tourn_v <- if ("tournament" %in% names(pbp_sub)) as.character(pbp_sub$tournament) else rep("", nrow(pbp_sub))
      if (!is.null(all_matches) && nrow(all_matches) > 0L && "match_id" %in% names(pbp_sub)) {
        am_dt <- data.table::as.data.table(all_matches)
        am_tr <- if ("tournament" %in% names(am_dt)) as.character(am_dt$tournament) else rep("", nrow(am_dt))
        am_ti <- if ("tier" %in% names(am_dt)) as.character(am_dt$tier) else rep("", nrow(am_dt))
        am_dd <- ifelse(am_tr %in% dido_slugs, dido_off, 0.0)
        a1_m  <- suppressWarnings(as.numeric(am_dt$p1_avg))
        a2_m  <- suppressWarnings(as.numeric(am_dt$p2_avg))
        a1_md <- ifelse(is.finite(a1_m) & a1_m > 40 & a1_m < 135, a1_m + am_dd, NA_real_)
        a2_md <- ifelse(is.finite(a2_m) & a2_m > 40 & a2_m < 135, a2_m + am_dd, NA_real_)
        am_opp_f <- unique(data.table::rbindlist(list(
          data.table::data.table(match_id = as.character(am_dt$match_id), player_key = as.character(am_dt$p1_key),
                                 .opp_m = a2_md, .tier_m = am_ti, .tourn_m = am_tr),
          data.table::data.table(match_id = as.character(am_dt$match_id), player_key = as.character(am_dt$p2_key),
                                 .opp_m = a1_md, .tier_m = am_ti, .tourn_m = am_tr)
        )), by = c("match_id", "player_key"))
        pbp_key_m <- data.table::data.table(
          match_id = as.character(pbp_sub$match_id),
          player_key = as.character(pbp_sub$player_key)
        )
        m_hit <- merge(pbp_key_m, am_opp_f, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)
        opp_v <- ifelse(is.finite(m_hit$.opp_m), m_hit$.opp_m, opp_v)
        tier_v <- ifelse(!is.na(m_hit$.tier_m) & nzchar(m_hit$.tier_m), m_hit$.tier_m, tier_v)
        tourn_v <- ifelse(!is.na(m_hit$.tourn_m) & nzchar(m_hit$.tourn_m), m_hit$.tourn_m, tourn_v)
      }
      dido_v <- ifelse(tourn_v %in% dido_slugs, dido_off, 0.0)
      opp_clean_v <- ifelse(is.finite(opp_v) & opp_v > 40 & opp_v < 135, opp_v, 90.0)
      p3da_v <- ifelse(
        is.finite(p3da_raw) & p3da_raw > 40 & p3da_raw < 135,
        p3da_raw + dido_v - 0.155 * (opp_clean_v - 90.0) - ifelse(tier_v == "players_championship", 0.50, 0.0),
        NA_real_
      )
    }

    agg_dt <- data.table::data.table(
      player_key = as.character(pbp_sub$player_key),
      wl_60 = w60 * legs_v, w180_60 = w60 * n180_v,
      wl_120 = w120 * legs_v, w180_120 = w120 * n180_v,
      wl_240 = w240 * legs_v, w180_240 = w240 * n180_v,
      wl_365 = w365 * legs_v, w180_365 = w365 * n180_v,
      wl_stg = w365 * legs_v * is_stg_r, w180_stg = w365 * n180_v * is_stg_r,
      wl_flr = w365 * legs_v * (1L - is_stg_r), w180_flr = w365 * n180_v * (1L - is_stg_r),
      wsv_365 = w365 * nsv_v, w140_365 = w365 * n140_v,
      w17x_365 = w365 * n17x_v, wt19_365 = w365 * nt19_v,
      sf9 = ifelse(is.finite(f9_v), w365 * f9_v * legs_v, 0.0),
      df9 = ifelse(is.finite(f9_v), w365 * legs_v, 0.0),
      sssd = ifelse(is.finite(ssd_v), w365 * ssd_v * legs_v, 0.0),
      dssd = ifelse(is.finite(ssd_v), w365 * legs_v, 0.0),
      scva = ifelse(is.finite(cva_v), w365 * cva_v, 0.0),
      dcva = ifelse(is.finite(co_att_v), w365 * co_att_v, 0.0),
      sdw = ifelse(is.finite(dw_v) & is.finite(lw_v), w365 * dw_v * lw_v, 0.0),
      ddw = ifelse(is.finite(dw_v) & is.finite(lw_v), w365 * lw_v, 0.0),
      s3da_60 = ifelse(is.finite(p3da_v), w60 * p3da_v * legs_v, 0.0),
      d3da_60 = ifelse(is.finite(p3da_v), w60 * legs_v, 0.0),
      s3da_120 = ifelse(is.finite(p3da_v), w120 * p3da_v * legs_v, 0.0),
      d3da_120 = ifelse(is.finite(p3da_v), w120 * legs_v, 0.0),
      s3da_240 = ifelse(is.finite(p3da_v), w240 * p3da_v * legs_v, 0.0),
      d3da_240 = ifelse(is.finite(p3da_v), w240 * legs_v, 0.0),
      s3da = ifelse(is.finite(p3da_v), w365 * p3da_v * legs_v, 0.0),
      d3da = ifelse(is.finite(p3da_v), w365 * legs_v, 0.0)
    )

    p_sum <- agg_dt[, .(
      wl_60 = sum(wl_60), w180_60 = sum(w180_60),
      wl_120 = sum(wl_120), w180_120 = sum(w180_120),
      wl_240 = sum(wl_240), w180_240 = sum(w180_240),
      wl_365 = sum(wl_365), w180_365 = sum(w180_365),
      wl_stg = sum(wl_stg), w180_stg = sum(w180_stg),
      wl_flr = sum(wl_flr), w180_flr = sum(w180_flr),
      wsv_365 = sum(wsv_365), w140_365 = sum(w140_365),
      w17x_365 = sum(w17x_365), wt19_365 = sum(wt19_365),
      sf9 = sum(sf9), df9 = sum(df9),
      sssd = sum(sssd), dssd = sum(dssd),
      scva = sum(scva), dcva = sum(dcva),
      sdw = sum(sdw), ddw = sum(ddw),
      s3da_60 = sum(s3da_60), d3da_60 = sum(d3da_60),
      s3da_120 = sum(s3da_120), d3da_120 = sum(d3da_120),
      s3da_240 = sum(s3da_240), d3da_240 = sum(d3da_240),
      s3da = sum(s3da), d3da = sum(d3da)
    ), by = player_key]
    p_sum[, `:=`(
      f9_avg = (sf9 + 30.0 * 96.0) / (df9 + 30.0),
      scoring_sd = (sssd + 30.0 * 35.0) / (dssd + 30.0),
      cva_eb_365 = scva / (dcva + 40.0),
      darts_won_avg = (sdw + 20.0 * 15.5) / (ddw + 20.0),
      pbp_avg_w = data.table::fifelse(d3da > 0, s3da / d3da, NA_real_),
      .s3da_h3 = kw[1L] * s3da_60 + kw[2L] * s3da_120 + kw[3L] * s3da_240 + kw[4L] * s3da,
      .d3da_h3 = kw[1L] * d3da_60 + kw[2L] * d3da_120 + kw[3L] * d3da_240 + kw[4L] * d3da
    )]
    p_sum[, pbp_avg_h3 := data.table::fifelse(.d3da_h3 > 0, .s3da_h3 / .d3da_h3, pbp_avg_w)]
    p_sum[, c("sf9", "df9", "sssd", "dssd", "scva", "dcva", "sdw", "ddw",
              "s3da_60", "d3da_60", "s3da_120", "d3da_120", "s3da_240", "d3da_240",
              "s3da", "d3da", ".s3da_h3", ".d3da_h3") := NULL]
    p_tbl <- tibble::as_tibble(p_sum)
  } else {
    p_tbl <- tibble::tibble(
      player_key = character(),
      wl_60 = numeric(), w180_60 = numeric(),
      wl_120 = numeric(), w180_120 = numeric(),
      wl_240 = numeric(), w180_240 = numeric(),
      wl_365 = numeric(), w180_365 = numeric(),
      wl_stg = numeric(), w180_stg = numeric(),
      wl_flr = numeric(), w180_flr = numeric(),
      wsv_365 = numeric(), w140_365 = numeric(),
      w17x_365 = numeric(), wt19_365 = numeric(),
      f9_avg = numeric(), scoring_sd = numeric(),
      cva_eb_365 = numeric(), darts_won_avg = numeric(),
      pbp_avg_w = numeric(), pbp_avg_h3 = numeric()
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
    vol_col <- if ("vol_sd_3da" %in% names(r_base)) r_base$vol_sd_3da else rep(5.8, nrow(r_base))
    out <- tibble::tibble(
      player_key = as.character(r_base$player_key),
      avg_for_h3 = dplyr::coalesce(as.numeric(avg_col), 83.0),
      vol_sd_h3 = dplyr::coalesce(as.numeric(vol_col), 5.8)
    ) |>
      dplyr::full_join(p_tbl, by = "player_key") |>
      dplyr::mutate(
        avg_for_h3 = dplyr::coalesce(avg_for_h3, pbp_avg_w, 83.0),
        vol_sd_h3 = dplyr::coalesce(vol_sd_h3, 5.8)
      )
  } else {
    out <- p_tbl |>
      dplyr::mutate(
        avg_for_h3 = dplyr::coalesce(pbp_avg_w, 83.0),
        vol_sd_h3 = 5.8
      )
  }

  zero_cols <- c(
    "wl_60", "w180_60", "wl_120", "w180_120",
    "wl_240", "w180_240", "wl_365", "w180_365",
    "wl_stg", "w180_stg", "wl_flr", "w180_flr",
    "wsv_365", "w140_365", "w17x_365", "wt19_365"
  )
  for (cn in zero_cols) {
    out[[cn]] <- dplyr::coalesce(as.numeric(out[[cn]]), 0.0)
  }

  out <- out |>
    dplyr::mutate(
      f9_avg = dplyr::coalesce(as.numeric(f9_avg), 96.0),
      scoring_sd = dplyr::coalesce(as.numeric(scoring_sd), 35.0),
      cva_eb_365 = dplyr::coalesce(as.numeric(cva_eb_365), 0.0),
      darts_won_avg = dplyr::coalesce(as.numeric(darts_won_avg), 15.5),
      t19_share = ifelse(wsv_365 > 0, wt19_365 / pmax(1.0, wsv_365), 0.08),
      t19_17x_share = ifelse(wsv_365 > 0, w17x_365 / pmax(1.0, wsv_365), 0.015),
      rate_140_plus_365 = ifelse(wsv_365 > 0, w140_365 / pmax(1.0, wsv_365), 0.16),
      ev_weight_180 = wsv_365 / (wsv_365 + 40.0),
      .wh_stg = ifelse(wl_stg > 0 & wl_flr > 0, 2.0 * wl_stg * wl_flr / (wl_stg + wl_flr), 0.0),
      stg_180_diff_eb = ifelse(
        .wh_stg > 0,
        (w180_stg / pmax(1.0, wl_stg) - w180_flr / pmax(1.0, wl_flr)) * (.wh_stg / (.wh_stg + 30.0)),
        0.0
      ),
      pbp_wl_f = 0.50 * wl_60 + 0.50 * wl_240,
      pbp_wl_h3 = kw[1L] * wl_60 + kw[2L] * wl_120 + kw[3L] * wl_240 + kw[4L] * wl_365,
      pbp_avg_h3 = dplyr::coalesce(as.numeric(pbp_avg_h3), avg_for_h3),
      .w180_h3 = kw[1L] * w180_60 + kw[2L] * w180_120 + kw[3L] * w180_240 + kw[4L] * w180_365,
      prior_180_per_leg_h3 = pmin(0.60, pmax(0.02, exp(pr_a + pr_b * avg_for_h3))),
      rate_180_base_h3 = (.w180_h3 + pl * prior_180_per_leg_h3) / (pbp_wl_h3 + pl)
    ) |>
    dplyr::select(
      player_key,
      wl_60, w180_60, wl_120, w180_120, wl_240, w180_240, wl_365, w180_365,
      wl_stg, w180_stg, wl_flr, w180_flr,
      wsv_365, w140_365, w17x_365, wt19_365,
      t19_share, t19_17x_share, rate_140_plus_365,
      f9_avg, scoring_sd, cva_eb_365, darts_won_avg,
      stg_180_diff_eb, ev_weight_180,
      pbp_wl_f, pbp_wl_h3, pbp_avg_h3, prior_180_per_leg_h3, rate_180_base_h3
    )

  attr(out, "as_of_date") <- as_of_d
  attr(out, "model_version") <- mod$model_version %||% MODEL_180S_H3_VERSION
  out
}

#' Predict Single-Matchup Total 180s & 3-Way Most 180s via the Wave 2 H3 Engine
#'
#' Evaluates the evidence-gated L2 Poisson log-rate residual and calibrated
#' DP leg-count + NB dispersion + GH form-shock engine for a single matchup,
#' guaranteeing exact symmetry under player swap, strict 3-way simplex validity,
#' monotonic Over/Under tail probabilities, and zero NaNs on unseen players.
#'
#' @param p1_feat,p2_feat Single-row data frames or named lists of per-player
#'   H3 features (from [compute_player_180s_features()] and/or `ratings`).
#' @param model Optional `"darts_180s_h3_model"` object (defaults to
#'   `MODEL_180S_H3_DEFAULTS`).
#' @param eta_skill Optional pre-match leg-logit skill differential (Player 1
#'   minus Player 2). When `NULL`, uses `0.088 * (avg1 - avg2)`.
#' @param first_to Legs (`is_sets = FALSE`) or sets (`is_sets = TRUE`) to win.
#' @param is_sets Logical; `TRUE` for set-play formats.
#' @param first_to_legs Integer legs per set when `is_sets = TRUE` (default `3L`).
#' @param is_stage Integer `1L` for TV/stage events, `0L` for floor events.
#' @param double_in Logical; `TRUE` for Double-In formats (World Grand Prix).
#' @param lines Numeric vector of Total 180s O/U lines (default `3.5..11.5`).
#' @return A list with `format`, `stage_m`, `k_disp`, `r_tot`, `exp_legs`,
#'   `exp_180_p1`, `exp_180_p2`, `exp_180_total`, `rate1_base`, `rate2_base`,
#'   `rate1_adj`, `rate2_adj`, `p_over`, `p_most_180_1`, `p_most_180_tie`,
#'   `p_most_180_2`, and `model_version`.
#' @export
predict_180s_h3_matchup <- function(p1_feat,
                                    p2_feat,
                                    model = NULL,
                                    eta_skill = NULL,
                                    first_to = 3L,
                                    is_sets = TRUE,
                                    first_to_legs = 3L,
                                    is_stage = 1L,
                                    double_in = FALSE,
                                    lines = seq(3.5, 11.5, by = 1.0)) {
  mod <- model %||% MODEL_180S_H3_DEFAULTS
  get_num <- function(obj, nm, default) {
    if (is.null(obj)) return(default)
    val <- if (is.data.frame(obj)) {
      if (nrow(obj) > 0L && nm %in% names(obj)) obj[[nm]][1L] else NA_real_
    } else if (is.list(obj)) {
      if (nm %in% names(obj)) obj[[nm]] else NA_real_
    } else {
      NA_real_
    }
    v <- suppressWarnings(as.numeric(val)[1L])
    if (length(v) == 1L && is.finite(v)) v else default
  }

  extract_side <- function(obj) {
    avg_v <- get_num(obj, "avg_skill", get_num(obj, "itg_rating", 83.0))
    af_v <- get_num(obj, "avg_fast", get_num(obj, "avg_90d", avg_v))
    as_v <- get_num(obj, "avg_slow", get_num(obj, "avg_365d", avg_v))
    vol_v <- get_num(obj, "vol_sd_3da", get_num(obj, "vol_sd", 5.8))
    wsv_v <- max(0.0, get_num(obj, "wsv_365", 0.0))
    w140_v <- get_num(obj, "w140_365", NA_real_)
    if (!is.finite(w140_v)) {
      r140_fb <- get_num(obj, "rate_140_plus_365", get_num(obj, "rate_140_plus", 0.16))
      w140_v <- if (wsv_v > 0) r140_fb * max(1.0, wsv_v) else 0.0
    }
    wt19_v <- get_num(obj, "wt19_365", NA_real_)
    if (!is.finite(wt19_v)) {
      t19_fb <- get_num(obj, "t19_share", 0.08)
      wt19_v <- if (wsv_v > 0) t19_fb * max(1.0, wsv_v) else 0.0
    }
    w17x_v <- get_num(obj, "w17x_365", NA_real_)
    if (!is.finite(w17x_v)) {
      t17x_fb <- get_num(obj, "t19_17x_share", 0.015)
      w17x_v <- if (wsv_v > 0) t17x_fb * max(1.0, wsv_v) else 0.0
    }
    list(
      avg_skill = avg_v,
      stage_split_eb = get_num(obj, "stage_split_eb", 0.0),
      live_tourn_mom = get_num(obj, "live_tourn_mom", 0.0),
      pbp_avg_h3 = get_num(obj, "pbp_avg_h3", get_num(obj, "pbp_avg_w", NA_real_)),
      avg_fast = af_v,
      avg_slow = as_v,
      vol_sd = vol_v,
      wl_60 = max(0.0, get_num(obj, "wl_60", 0.0)),
      w180_60 = max(0.0, get_num(obj, "w180_60", 0.0)),
      wl_120 = max(0.0, get_num(obj, "wl_120", 0.0)),
      w180_120 = max(0.0, get_num(obj, "w180_120", 0.0)),
      wl_240 = max(0.0, get_num(obj, "wl_240", 0.0)),
      w180_240 = max(0.0, get_num(obj, "w180_240", 0.0)),
      wl_365 = max(0.0, get_num(obj, "wl_365", 0.0)),
      w180_365 = max(0.0, get_num(obj, "w180_365", 0.0)),
      wl_stg = max(0.0, get_num(obj, "wl_stg", 0.0)),
      w180_stg = max(0.0, get_num(obj, "w180_stg", 0.0)),
      wl_flr = max(0.0, get_num(obj, "wl_flr", 0.0)),
      w180_flr = max(0.0, get_num(obj, "w180_flr", 0.0)),
      wsv_365 = wsv_v,
      w140_365 = max(0.0, w140_v),
      w17x_365 = max(0.0, w17x_v),
      wt19_365 = max(0.0, wt19_v),
      f9_eb = get_num(obj, "f9_avg", get_num(obj, "f9_eb", 96.0)),
      ssd_eb = get_num(obj, "scoring_sd", get_num(obj, "ssd_eb", 35.0)),
      cva_eb = get_num(obj, "cva_eb_365", get_num(obj, "cva_eb", get_num(obj, "finishing_cva", 0.0))),
      dw_eb = get_num(obj, "darts_won_avg", get_num(obj, "dw_eb", 15.5))
    )
  }

  s1 <- extract_side(p1_feat)
  s2 <- extract_side(p2_feat)
  is_s <- isTRUE(is_sets)
  is_d <- isTRUE(double_in)
  ft <- max(if (is_s) 2L else 1L, as.integer(first_to))
  ftl <- max(2L, as.integer(first_to_legs))
  is_stg <- as.integer(is_stage)

  ss_w <- as.numeric(mod$stage_split_180_weight %||% 0.60)
  mom_w <- as.numeric(mod$live_mom_180_weight %||% 0.25)
  avg1_eff <- s1$avg_skill + (if (is_stg == 1L) ss_w * s1$stage_split_eb else 0.0) + mom_w * s1$live_tourn_mom
  avg2_eff <- s2$avg_skill + (if (is_stg == 1L) ss_w * s2$stage_split_eb else 0.0) + mom_w * s2$live_tourn_mom
  pbp_avg1_eff <- if (is.finite(s1$pbp_avg_h3)) s1$pbp_avg_h3 else avg1_eff
  pbp_avg2_eff <- if (is.finite(s2$pbp_avg_h3)) s2$pbp_avg_h3 else avg2_eff

  eta_use <- if (!is.null(eta_skill) && is.finite(as.numeric(eta_skill)[1L])) {
    as.numeric(eta_skill)[1L]
  } else {
    0.088 * (avg1_eff - avg2_eff)
  }
  vol_mult <- sqrt(0.5 * (s1$vol_sd^2 + s2$vol_sd^2)) / 5.8

  row_df <- data.table::data.table(
    first_to = ft,
    first_to_legs = ftl,
    is_sets = is_s,
    is_stage = is_stg,
    eta_skill = eta_use,
    vol_mult = vol_mult,
    p1_avg_skill = avg1_eff, p2_avg_skill = avg2_eff,
    p1_pbp_avg_h3 = pbp_avg1_eff, p2_pbp_avg_h3 = pbp_avg2_eff,
    p1_avg_fast = s1$avg_fast, p1_avg_slow = s1$avg_slow, p1_vol_sd = s1$vol_sd,
    p2_avg_fast = s2$avg_fast, p2_avg_slow = s2$avg_slow, p2_vol_sd = s2$vol_sd,
    p1_wl_60 = s1$wl_60, p1_w180_60 = s1$w180_60,
    p1_wl_120 = s1$wl_120, p1_w180_120 = s1$w180_120,
    p1_wl_240 = s1$wl_240, p1_w180_240 = s1$w180_240,
    p1_wl_365 = s1$wl_365, p1_w180_365 = s1$w180_365,
    p1_wl_stg = s1$wl_stg, p1_w180_stg = s1$w180_stg,
    p1_wl_flr = s1$wl_flr, p1_w180_flr = s1$w180_flr,
    p1_wsv_365 = s1$wsv_365, p1_w140_365 = s1$w140_365,
    p1_w17x_365 = s1$w17x_365, p1_wt19_365 = s1$wt19_365,
    p1_f9_eb = s1$f9_eb, p1_ssd_eb = s1$ssd_eb, p1_cva_eb = s1$cva_eb, p1_dw_eb = s1$dw_eb,
    p2_wl_60 = s2$wl_60, p2_w180_60 = s2$w180_60,
    p2_wl_120 = s2$wl_120, p2_w180_120 = s2$w180_120,
    p2_wl_240 = s2$wl_240, p2_w180_240 = s2$w180_240,
    p2_wl_365 = s2$wl_365, p2_w180_365 = s2$w180_365,
    p2_wl_stg = s2$wl_stg, p2_w180_stg = s2$w180_stg,
    p2_wl_flr = s2$wl_flr, p2_w180_flr = s2$w180_flr,
    p2_wsv_365 = s2$wsv_365, p2_w140_365 = s2$w140_365,
    p2_w17x_365 = s2$w17x_365, p2_wt19_365 = s2$wt19_365,
    p2_f9_eb = s2$f9_eb, p2_ssd_eb = s2$ssd_eb, p2_cva_eb = s2$cva_eb, p2_dw_eb = s2$dw_eb
  )

  br <- .h3_base_rates(
    row_df, mod$pr_a, mod$pr_b, mod$kern_w, mod$prior_legs,
    beta_3da_transport = mod$beta_3da_transport %||% 0.0
  )
  rm <- .h3_resid_mats(row_df, mod$rm_stats)
  sh1 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M1 %*% as.numeric(mod$m_resid$w))))
  sh2 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M2 %*% as.numeric(mod$m_resid$w))))
  r1_adj <- pmin(0.65, pmax(0.02, br$r1 * exp(sh1)))
  r2_adj <- pmin(0.65, pmax(0.02, br$r2 * exp(sh2)))

  k_sets <- mod$k_disp_sets %||% 30.0
  k_legs_stg <- mod$k_disp_legs_stage %||% NULL
  k_3way_stg <- mod$k_disp_3way_stage %||% NULL
  s_sh_stg <- mod$stage_shared_sigma %||% 0.0
  nv_use <- mod$nv_visits %||% 5.0
  vda_use <- mod$vol_disp_alpha %||% 0.0
  dido_base <- mod$stage_m_dido %||% 0.733
  dido_phys <- if (is.null(mod$dido_sv_physics)) TRUE else isTRUE(mod$dido_sv_physics)
  r_tot_mult_eff <- if (as.integer(is_stage) == 1L && !is.null(mod$r_tot_mult_stage) && is.finite(mod$r_tot_mult_stage)) {
    as.numeric(mod$r_tot_mult_stage)
  } else {
    as.numeric(mod$r_tot_mult)
  }
  k_d_eff <- if (is_s || is_d) {
    k_sets
  } else if (as.integer(is_stage) == 1L && !is.null(k_legs_stg) && is.finite(as.numeric(k_legs_stg))) {
    as.numeric(k_legs_stg)
  } else {
    mod$k_disp_legs
  }
  sm_eff <- if (is_d) {
    if (dido_phys) .h3_dido_stage_m(s1$avg_skill, s2$avg_skill, default_m = dido_base)[1L] else as.numeric(dido_base)
  } else {
    1.00
  }
  max_legs_est <- if (is_s) (2L * ft - 1L) * (2L * ftl - 1L) else (2L * ft - 1L)
  z_hi_s <- if (as.integer(is_stage) == 1L && is.finite(s_sh_stg) && s_sh_stg > 0.0) exp(2.651961 * s_sh_stg - 0.5 * s_sh_stg^2) else 1.0
  m_hi <- max(r1_adj, r2_adj) * sm_eff * max_legs_est * z_hi_s
  k_tail_ref <- if (as.integer(is_stage) == 1L && !is.null(k_3way_stg) && is.finite(as.numeric(k_3way_stg))) {
    min(k_d_eff, as.numeric(k_3way_stg))
  } else {
    k_d_eff
  }
  kmax_use <- max(35L, min(140L, as.integer(ceiling(m_hi + 6.0 * sqrt(m_hi + m_hi^2 / max(1.0, k_tail_ref))))))

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  msd_s <- if (is_s) 0.35 else 0.25
  sd_m_s <- if (is_s && !is_d) 0.60 else 1.00
  fse_s <- msd_s * sd_m_s
  eta_s <- as.numeric(mod$eta_scale) * eta_use
  lm_list_s <- lapply(gh_z, function(z) {
    eta_g <- eta_s + fse_s * z
    .h3_dp_leg_dists_vec(
      stats::plogis(mod$b0 + eta_g), stats::plogis(mod$b0 - eta_g),
      ft, is_s,
      first_to_legs = ftl, round_ph = FALSE
    )
  })

  if (!is.null(mod$m_post) && !is.null(mod$pm_stats)) {
    ev0 <- .h3_eval_core(
      row_df, r1_adj, r2_adj,
      b0 = mod$b0,
      eta_scale = mod$eta_scale,
      k_disp_legs = mod$k_disp_legs,
      sd_form_mult = mod$sd_form_mult,
      r_tot_mult = r_tot_mult_eff,
      k_disp_sets = k_sets,
      k_disp_legs_stage = k_legs_stg,
      k_disp_3way_stage = k_3way_stg,
      stage_shared_sigma = s_sh_stg,
      nv_visits = nv_use,
      vol_disp_alpha = vda_use,
      double_in_v = is_d,
      stage_m_dido = dido_base,
      dido_sv_physics = dido_phys,
      first_to_legs = ftl,
      round_ph = FALSE,
      lm_list = lm_list_s,
      kmax = kmax_use,
      need_3way = FALSE
    )
    pm <- .h3_post_mats(row_df, r1_adj, r2_adj, ev0$e_m1, ev0$e_m2, mod$pm_stats)
    d1 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z1 %*% as.numeric(mod$m_post$w))))
    d2 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z2 %*% as.numeric(mod$m_post$w))))
    r1_adj <- pmin(0.65, pmax(0.02, r1_adj * exp(d1)))
    r2_adj <- pmin(0.65, pmax(0.02, r2_adj * exp(d2)))
  }

  ev <- .h3_eval_core(
    row_df, r1_adj, r2_adj,
    b0 = mod$b0,
    eta_scale = mod$eta_scale,
    k_disp_legs = mod$k_disp_legs,
    sd_form_mult = mod$sd_form_mult,
    r_tot_mult = r_tot_mult_eff,
    k_disp_sets = k_sets,
    k_disp_legs_stage = k_legs_stg,
    k_disp_3way_stage = k_3way_stg,
    stage_shared_sigma = s_sh_stg,
    nv_visits = nv_use,
    vol_disp_alpha = vda_use,
    double_in_v = is_d,
    stage_m_dido = dido_base,
    dido_sv_physics = dido_phys,
    first_to_legs = ftl,
    round_ph = FALSE,
    lm_list = lm_list_s,
    kmax = kmax_use,
    need_3way = TRUE
  )

  lines_num <- as.numeric(lines)
  k_cuts <- as.integer(floor(lines_num))
  p_over <- ifelse(
    k_cuts < 0L,
    1.0 - 1e-6,
    .h3_clip_p(1.0 - stats::pnbinom(pmax(0L, k_cuts), size = ev$r_tot[1L], mu = ev$e_tot[1L]))
  )
  names(p_over) <- sprintf("%.1f", lines_num)

  fmt <- if (is_d) "WGP_DIDO" else if (is_s) "SET_PLAY" else "LEG_PLAY"
  list(
    format = fmt,
    stage_m = sm_eff,
    k_disp = k_d_eff,
    r_tot = ev$r_tot[1L],
    exp_legs = ev$e_legs[1L],
    exp_180_p1 = ev$e_m1[1L],
    exp_180_p2 = ev$e_m2[1L],
    exp_180_total = ev$e_tot[1L],
    rate1_base = br$r1[1L],
    rate2_base = br$r2[1L],
    rate1_adj = r1_adj[1L],
    rate2_adj = r2_adj[1L],
    p_over = p_over,
    p_most_180_1 = ev$p1[1L],
    p_most_180_tie = ev$pt[1L],
    p_most_180_2 = ev$p2[1L],
    model_version = mod$model_version %||% MODEL_180S_H3_VERSION
  )
}

.h3_apply_player_tail_tilt_one <- function(mu_v,
                                           r_disp,
                                           wsv_365,
                                           w180_365,
                                           w140_365,
                                           w17x_365,
                                           wt19_365,
                                           tail_mod = NULL) {
  tm <- tail_mod %||% MODEL_180S_PLAYER_TAIL_DEFAULTS
  kmax <- as.integer(tm$kmax %||% 30L)
  k0 <- as.integer(tm$k0 %||% 3L)
  z_clip <- as.numeric(tm$z_clip %||% 4.0)
  th_clip <- as.numeric(tm$theta_clip %||% 0.6)

  wsv <- max(0.0, as.numeric(wsv_365))
  w_ev <- wsv / (wsv + 40.0)
  w180 <- max(0.0, as.numeric(w180_365))
  w140 <- max(0.0, as.numeric(w140_365))
  r140 <- if (wsv > 0) w140 / max(1.0, wsv) else 0.16
  rt19 <- if (wsv > 0) max(0.0, as.numeric(wt19_365)) / max(1.0, wsv) else 0.08
  r17x <- if (wsv > 0) max(0.0, as.numeric(w17x_365)) / max(1.0, wsv) else 0.015
  conv <- (w180 + 5.0 * 0.28) / (w140 + 5.0)

  raw_x <- c(
    ev_t19 = w_ev * (rt19 - 0.08),
    ev_17x = w_ev * (r17x - 0.015),
    ev_r140 = w_ev * (r140 - 0.16),
    ev_180_140 = w_ev * (conv - 0.28)
  )
  raw_x[!is.finite(raw_x)] <- 0.0
  z_x <- (raw_x - as.numeric(tm$mu_)) / pmax(1e-6, as.numeric(tm$sd_))
  z_x <- pmax(-z_clip, pmin(z_clip, z_x))
  theta <- max(-th_clip, min(th_clip, as.numeric(tm$b0) + sum(z_x * as.numeric(tm$w))))

  mu_c <- max(1e-4, as.numeric(mu_v))
  r_c <- min(5000.0, max(0.5, as.numeric(r_disp)))
  kk <- 0:(kmax - 1L)
  p_low <- stats::dnbinom(kk, size = r_c, mu = mu_c)
  p0 <- c(p_low, max(0.0, 1.0 - sum(p_low)))
  p0 <- p0 / max(1e-15, sum(p0))
  p0[p0 < 1e-15] <- 1e-15

  h_vec <- pmax(0.0, (0:kmax) - k0)
  lp <- log(p0) + theta * h_vec
  ex <- exp(lp - max(lp))
  pmf <- ex / max(1e-15, sum(ex))
  list(pmf = pmf, exp_180 = sum((0:kmax) * pmf), theta = theta)
}

#' Predict Single-Matchup Individual Player 180s O/U via Wave 3 + H5 Tail Tilt
#'
#' Evaluates the Wave 3 `m37c_player_vol_disp_opp_x_3da` individual player
#' marginals via [predict_180s_h3_matchup()] and applies the OOS-verified H5
#' T19 cover-shot right-tail exponential PMF tilt (`h(k) = pmax(0, k - 3)`)
#' to both players' discrete 180s count distributions, returning exact player
#' O/U probabilities (`0.5..5.5`), discrete PMFs (`0..30`), and calibrated
#' individual player expectations.
#'
#' @inheritParams predict_180s_h3_matchup
#' @param tail_model Optional `"darts_player_180s_tail_model"` object (defaults
#'   to `MODEL_180S_PLAYER_TAIL_DEFAULTS`).
#' @param player_lines Numeric vector of individual player O/U half-lines
#'   (default `c(0.5, 1.5, 2.5, 3.5, 4.5, 5.5)`).
#' @return A list with `format`, `r_p`, `exp_legs`, `exp_180_p1`, `exp_180_p2`,
#'   `exp_180_p1_raw`, `exp_180_p2_raw`, `p1_over`, `p2_over`, `pmf_1`,
#'   `pmf_2`, `theta_1`, `theta_2`, `model_version`, and `tail_model_version`.
#' @export
predict_player_180s_ou_h3 <- function(p1_feat,
                                      p2_feat,
                                      model = NULL,
                                      tail_model = NULL,
                                      eta_skill = NULL,
                                      first_to = 3L,
                                      is_sets = TRUE,
                                      first_to_legs = 3L,
                                      is_stage = 1L,
                                      double_in = FALSE,
                                      player_lines = c(0.5, 1.5, 2.5, 3.5, 4.5, 5.5)) {
  base_pred <- predict_180s_h3_matchup(
    p1_feat = p1_feat,
    p2_feat = p2_feat,
    model = model,
    eta_skill = eta_skill,
    first_to = first_to,
    is_sets = is_sets,
    first_to_legs = first_to_legs,
    is_stage = is_stage,
    double_in = double_in
  )
  tm <- tail_model %||% MODEL_180S_PLAYER_TAIL_DEFAULTS

  get_num <- function(obj, nm, default) {
    if (is.null(obj)) return(default)
    val <- if (is.data.frame(obj)) {
      if (nrow(obj) > 0L && nm %in% names(obj)) obj[[nm]][1L] else NA_real_
    } else if (is.list(obj)) {
      if (nm %in% names(obj)) obj[[nm]] else NA_real_
    } else {
      NA_real_
    }
    v <- suppressWarnings(as.numeric(val)[1L])
    if (length(v) == 1L && is.finite(v)) v else default
  }

  extract_tail_inputs <- function(obj) {
    wsv <- max(0.0, get_num(obj, "wsv_365", 0.0))
    w180 <- max(0.0, get_num(obj, "w180_365", 0.0))
    w140 <- get_num(obj, "w140_365", NA_real_)
    if (!is.finite(w140)) {
      r140_fb <- get_num(obj, "rate_140_plus_365", get_num(obj, "rate_140_plus", 0.16))
      w140 <- if (wsv > 0) r140_fb * max(1.0, wsv) else 0.0
    }
    wt19 <- get_num(obj, "wt19_365", NA_real_)
    if (!is.finite(wt19)) {
      t19_fb <- get_num(obj, "t19_share", 0.08)
      wt19 <- if (wsv > 0) t19_fb * max(1.0, wsv) else 0.0
    }
    w17x <- get_num(obj, "w17x_365", NA_real_)
    if (!is.finite(w17x)) {
      t17x_fb <- get_num(obj, "t19_17x_share", 0.015)
      w17x <- if (wsv > 0) t17x_fb * max(1.0, wsv) else 0.0
    }
    list(wsv_365 = wsv, w180_365 = w180, w140_365 = max(0.0, w140),
         w17x_365 = max(0.0, w17x), wt19_365 = max(0.0, wt19))
  }

  t1_in <- extract_tail_inputs(p1_feat)
  t2_in <- extract_tail_inputs(p2_feat)
  res1 <- .h3_apply_player_tail_tilt_one(
    base_pred$exp_180_p1, base_pred$r_tot,
    t1_in$wsv_365, t1_in$w180_365, t1_in$w140_365, t1_in$w17x_365, t1_in$wt19_365,
    tail_mod = tm
  )
  res2 <- .h3_apply_player_tail_tilt_one(
    base_pred$exp_180_p2, base_pred$r_tot,
    t2_in$wsv_365, t2_in$w180_365, t2_in$w140_365, t2_in$w17x_365, t2_in$wt19_365,
    tail_mod = tm
  )

  lines_num <- as.numeric(player_lines)
  k_cuts <- as.integer(floor(lines_num))
  kmax <- length(res1$pmf) - 1L
  cdf1 <- cumsum(res1$pmf)
  cdf2 <- cumsum(res2$pmf)
  p1_over <- vapply(k_cuts, function(kc) {
    if (kc < 0L) return(1.0 - 1e-6)
    if (kc >= kmax) return(1e-6)
    .h3_clip_p(1.0 - cdf1[kc + 1L])
  }, numeric(1L))
  p2_over <- vapply(k_cuts, function(kc) {
    if (kc < 0L) return(1.0 - 1e-6)
    if (kc >= kmax) return(1e-6)
    .h3_clip_p(1.0 - cdf2[kc + 1L])
  }, numeric(1L))
  names(p1_over) <- sprintf("%.1f", lines_num)
  names(p2_over) <- sprintf("%.1f", lines_num)

  list(
    format = base_pred$format,
    r_p = base_pred$r_tot,
    exp_legs = base_pred$exp_legs,
    exp_180_p1 = res1$exp_180,
    exp_180_p2 = res2$exp_180,
    exp_180_p1_raw = base_pred$exp_180_p1,
    exp_180_p2_raw = base_pred$exp_180_p2,
    p1_over = p1_over,
    p2_over = p2_over,
    pmf_1 = res1$pmf,
    pmf_2 = res2$pmf,
    theta_1 = res1$theta,
    theta_2 = res2$theta,
    model_version = base_pred$model_version,
    tail_model_version = tm$model_version %||% MODEL_180S_PLAYER_TAIL_VERSION
  )
}

#' Export Calibrated H3 180s Model Parameters to JSON
#'
#' Writes a self-contained JSON specification (`model_180s_v2.json`) containing
#' the fitted Wave 2 H3 parameters, ordered feature names, standardization SDs,
#' residual weights, format defaults, and GH quadrature nodes so downstream
#' Python consumers (`price_darts_dynamic.py`) reproduce R predictions exactly.
#'
#' @param model A `"darts_180s_h3_model"` object from [fit_180s_model_h3()]
#'   (defaults to `MODEL_180S_H3_DEFAULTS`).
#' @param path Output file path (parent directory created if needed).
#' @return Invisibly, `path`.
#' @export
write_180s_model_json <- function(model = NULL, path) {
  mod <- model %||% MODEL_180S_H3_DEFAULTS
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  payload <- list(
    schema_version = 2L,
    model_version = mod$model_version %||% MODEL_180S_H3_VERSION,
    legacy_compat_token = "dp_nb_gh_v29",
    fitted_at_utc = mod$fitted_at_utc %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    n_train = mod$n_train %||% NA_integer_,
    train_date_min = mod$train_date_min %||% NA_character_,
    train_date_max = mod$train_date_max %||% NA_character_,
    prior = list(
      pr_a = as.numeric(mod$pr_a),
      pr_b = as.numeric(mod$pr_b),
      prior_legs = as.numeric(mod$prior_legs),
      rate_min = 0.02,
      rate_max = 0.60
    ),
    decay_kernel = list(
      horizons_days = c(60L, 120L, 240L, 365L),
      weights = as.numeric(mod$kern_w)
    ),
    residual = list(
      features = MODEL_180S_H3_FEATURES,
      b0 = as.numeric(mod$m_resid$b0),
      w = as.numeric(mod$m_resid$w),
      sd = as.numeric(mod$rm_stats$sd_),
      best_l2 = as.numeric(mod$best_l2),
      z_clip = 4.0,
      shift_clip = 0.5,
      adj_rate_min = 0.02,
      adj_rate_max = 0.65,
      evidence_prior_visits = 40.0,
      stage_split_prior_legs = 30.0,
      centers = list(
        ssd = 35.0,
        r140 = 0.16,
        t19 = 0.08,
        t19_17x = 0.015,
        opp_avg = 88.0,
        opp_dw = 15.5,
        ft_ref = 6.0
      ),
      unseen_defaults = list(
        avg_skill = 83.0,
        vol_sd = 5.8,
        f9_avg = 96.0,
        scoring_sd = 35.0,
        cva_eb_365 = 0.0,
        darts_won_avg = 15.5,
        t19_share = 0.08,
        t19_17x_share = 0.015,
        rate_140_plus_365 = 0.16,
        stg_180_diff_eb = 0.0
      )
    ),
    post_residual = if (!is.null(mod$m_post) && !is.null(mod$pm_stats)) {
      list(
        features = MODEL_180S_POST_FEATURES,
        b0 = as.numeric(mod$m_post$b0),
        w = as.numeric(mod$m_post$w),
        sd = as.numeric(mod$pm_stats$sd_),
        best_l2 = as.numeric(mod$best_l2p %||% 60000.0),
        z_clip = 4.0,
        shift_clip = 0.35,
        centers = list(
          em_tot = 4.2,
          vol_sd = 5.8,
          avg = 88.0,
          opp_press_scale = 25.0
        )
      )
    } else {
      NULL
    },
    engine = list(
      b0 = as.numeric(mod$b0),
      eta_scale = as.numeric(mod$eta_scale),
      k_disp_legs = as.numeric(mod$k_disp_legs),
      k_disp_legs_stage = as.numeric(mod$k_disp_legs_stage %||% 20.0),
      k_disp_sets = as.numeric(mod$k_disp_sets %||% 30.0),
      k_disp_3way_stage = as.numeric(mod$k_disp_3way_stage %||% 20.0),
      stage_shared_sigma = as.numeric(mod$stage_shared_sigma %||% 0.20),
      beta_3da_transport = as.numeric(mod$beta_3da_transport %||% 0.06),
      stage_split_180_weight = as.numeric(mod$stage_split_180_weight %||% 0.60),
      live_mom_180_weight = as.numeric(mod$live_mom_180_weight %||% 0.25),
      sd_form_mult = as.numeric(mod$sd_form_mult),
      r_tot_mult = as.numeric(mod$r_tot_mult),
      r_tot_mult_stage = as.numeric(mod$r_tot_mult_stage %||% 1.00),
      nv_visits = if (is.finite(mod$nv_visits %||% 5.0)) as.numeric(mod$nv_visits %||% 5.0) else NULL,
      vol_disp_alpha = as.numeric(mod$vol_disp_alpha %||% 0.0),
      exact_dp_leg_mix_3way = TRUE,
      set_play_3way_binom_shared = TRUE,
      r_tot_min = 0.5,
      r_tot_max = 500.0,
      msd_legs = 0.25,
      msd_sets = 0.35,
      sd_sets_mult = 0.60,
      stage_m_leg_stage = 1.00,
      stage_m_leg_floor = 1.00,
      stage_m_sets = 1.00,
      stage_m_dido = as.numeric(mod$stage_m_dido %||% 0.733),
      dido_sv_physics = if (is.null(mod$dido_sv_physics)) TRUE else isTRUE(mod$dido_sv_physics),
      form_coupling_slope = 0.55,
      gh_z = gh_z,
      gh_w = gh_w
    ),
    player_tail = list(
      model_version = MODEL_180S_PLAYER_TAIL_DEFAULTS$model_version,
      k0 = as.integer(MODEL_180S_PLAYER_TAIL_DEFAULTS$k0),
      kmax = as.integer(MODEL_180S_PLAYER_TAIL_DEFAULTS$kmax),
      best_l2 = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$best_l2),
      z_clip = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$z_clip),
      theta_clip = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$theta_clip),
      features = MODEL_180S_PLAYER_TAIL_FEATURES,
      b0 = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$b0),
      w = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$w),
      mu = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$mu_),
      sd = as.numeric(MODEL_180S_PLAYER_TAIL_DEFAULTS$sd_),
      centers = MODEL_180S_PLAYER_TAIL_DEFAULTS$centers
    ),
    ratings_player_columns = c(
      "t19_share", "t19_17x_share", "f9_avg", "scoring_sd", "darts_won_avg",
      "cva_eb_365", "rate_140_plus_365", "wsv_365",
      "wl_60", "w180_60", "wl_120", "w180_120",
      "wl_240", "w180_240", "wl_365", "w180_365",
      "wl_stg", "w180_stg", "wl_flr", "w180_flr",
      "stg_180_diff_eb", "ev_weight_180", "pbp_wl_f", "pbp_wl_h3", "pbp_avg_h3", "rate_180_base_h3"
    )
  )
  jsonlite::write_json(payload, path, auto_unbox = TRUE, pretty = TRUE, digits = 10, na = "null")
  invisible(path)
}

#' Enrich an R1 match props table with Wave 2 H3 Total 180s & 3-Way Most 180s
#'
#' Evaluates the Wave 2 H3 champion (`h2_disp_k_b0_and_form_calib` +
#' `h3_evidence_gated_t19_f9_opp_tempo`) via [predict_180s_h3_matchup()] for
#' every matchup row in `r1_props`, exporting `exp_180_p1`, `exp_180_p2`,
#' `exp_180_total`, `r_tot_180`, `p_tot_180_o35`..`p_tot_180_o115`,
#' `p_most_180_1`, `p_most_180_tie`, `p_most_180_2`, `p1_180_rate_per_leg`,
#' `p2_180_rate_per_leg`, `p1_180_rate_base`, `p2_180_rate_base`,
#' `p1_pbp_wl_f`, `p2_pbp_wl_f`, `p1_pbp_wl_h3`, `p2_pbp_wl_h3`, `exp_legs_dp`,
#' `total_180s_model_version = "dp_nb_gh_v29"` (backward-compatible lineage
#' token), `model_180s_version = "h3_evidence_gated_t19_f9_opp_tempo"`, and
#' `engine = "h3_evidence_gated_t19_f9_opp_tempo"`.
#'
#' @param r1_props Tibble of R1 match props containing `p1_key` and `p2_key`.
#' @param ratings Tibble of player ratings from [estimate_player_ratings()].
#' @param match_pbp Tibble of per-player-match PBP metrics (from
#'   [compute_match_pbp_metrics()] joined with `match_date`).
#' @param leg_model Optional `"darts_leg_model"` object from [fit_leg_model()].
#' @param as_of_date Optional cutoff date passed to [compute_player_180s_features()].
#' @param first_to_sets Sets required to win (default `3L` for WC R1).
#' @param first_to_legs Legs per set (default `3L`).
#' @param double_in Logical; `TRUE` for Double-In formats (default `FALSE`).
#' @param model_180s Optional `"darts_180s_h3_model"` object from
#'   [fit_180s_model_h3()] (defaults to `MODEL_180S_H3_DEFAULTS`).
#' @param player_180s_features Optional precomputed tibble from
#'   [compute_player_180s_features()].
#' @param visits Optional visit-level PBP table passed to
#'   [compute_player_180s_features()] if `match_pbp` lacks T19 columns.
#' @param is_stage Integer `1L` for TV/stage events (default `1L`).
#' @param completed_results Optional data frame of completed matches from the
#'   current tournament passed to [apply_live_tournament_momentum()] before
#'   pricing (ensures live WC/Major R2+ 180s props include within-tournament
#'   3DA momentum).
#' @param current_date Optional target match `Date` forwarded to
#'   [apply_live_tournament_momentum()].
#' @param current_round Optional target match round label or integer rank
#'   forwarded to [apply_live_tournament_momentum()].
#' @param all_matches Optional full match table forwarded to
#'   [compute_player_180s_features()] for opp+DIDO+PC scale-matched `pbp_avg_h3`.
#' @return Updated `r1_props` tibble with Wave 2 H3 Total 180s & Most 180s columns.
#' @export
enrich_r1_props_total_180s <- function(r1_props,
                                       ratings,
                                       match_pbp,
                                       leg_model = NULL,
                                       as_of_date = NULL,
                                       first_to_sets = 3L,
                                       first_to_legs = 3L,
                                       double_in = FALSE,
                                       model_180s = NULL,
                                       player_180s_features = NULL,
                                       visits = NULL,
                                       is_stage = 1L,
                                       completed_results = NULL,
                                       current_date = NULL,
                                       current_round = NULL,
                                       all_matches = NULL) {
  df <- tibble::as_tibble(r1_props)
  if (nrow(df) == 0L) return(df)

  if (!is.null(completed_results) && nrow(completed_results) > 0L) {
    ratings <- apply_live_tournament_momentum(
      ratings,
      completed_results,
      current_date = current_date,
      current_round = current_round
    )
  }

  mod <- model_180s %||% MODEL_180S_H3_DEFAULTS
  p180_feats <- if (!is.null(player_180s_features)) {
    tibble::as_tibble(player_180s_features) |>
      dplyr::distinct(player_key, .keep_all = TRUE)
  } else {
    compute_player_180s_features(
      match_pbp = match_pbp,
      ratings = ratings,
      visits = visits,
      as_of_date = as_of_date,
      model = mod,
      all_matches = all_matches
    )
  }

  rat_df <- tibble::as_tibble(ratings) |>
    dplyr::distinct(player_key, .keep_all = TRUE)

  if (is.null(leg_model)) {
    leg_model <- fit_leg_model()
  }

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
  if ("p_most_180_1" %in% names(df) && !("p_most_180_1_v6" %in% names(df))) {
    df$p_most_180_1_v6 <- df$p_most_180_1
  }
  if ("p_most_180_2" %in% names(df) && !("p_most_180_2_v6" %in% names(df))) {
    df$p_most_180_2_v6 <- df$p_most_180_2
  }
  if ("p_most_180_tie" %in% names(df) && !("p_most_180_tie_v6" %in% names(df))) {
    df$p_most_180_tie_v6 <- df$p_most_180_tie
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
  out_r_tot <- numeric(n)
  out_r1 <- numeric(n)
  out_r2 <- numeric(n)
  out_r1_base <- numeric(n)
  out_r2_base <- numeric(n)
  out_wl1 <- numeric(n)
  out_wl2 <- numeric(n)
  out_wl1_h3 <- numeric(n)
  out_wl2_h3 <- numeric(n)
  out_m1 <- numeric(n)
  out_mt <- numeric(n)
  out_m2 <- numeric(n)
  out_p_mat <- matrix(NA_real_, nrow = n, ncol = length(lines_vec))
  colnames(out_p_mat) <- line_cols

  rat_idx <- stats::setNames(seq_len(nrow(rat_df)), rat_df$player_key)
  f_idx <- stats::setNames(seq_len(nrow(p180_feats)), p180_feats$player_key)

  get_col_val <- function(row_df, col_nm, default) {
    if (!is.null(row_df) && col_nm %in% names(row_df) && is.finite(row_df[[col_nm]][1L])) {
      as.numeric(row_df[[col_nm]][1L])
    } else {
      default
    }
  }

  build_side_feat <- function(pk, r_row, f_row) {
    out_l <- if (!is.null(f_row)) as.list(f_row[1L, , drop = FALSE]) else list()
    avg_fb <- get_col_val(r_row, "avg_skill", get_col_val(r_row, "itg_rating", 83.0))
    out_l$avg_skill <- avg_fb
    out_l$stage_split_eb <- get_col_val(r_row, "stage_split_eb", 0.0)
    out_l$live_tourn_mom <- 0.0
    out_l$avg_fast <- get_col_val(r_row, "avg_90d", avg_fb)
    out_l$avg_slow <- get_col_val(r_row, "avg_365d", avg_fb)
    out_l$vol_sd_3da <- get_col_val(r_row, "vol_sd_3da", 5.8)
    out_l
  }

  for (i in seq_len(n)) {
    k1 <- as.character(df$p1_key[i])
    k2 <- as.character(df$p2_key[i])
    ri1 <- rat_idx[k1]; ri2 <- rat_idx[k2]
    fi1 <- f_idx[k1]; fi2 <- f_idx[k2]
    r1_row <- if (!is.na(ri1)) rat_df[ri1, , drop = FALSE] else NULL
    r2_row <- if (!is.na(ri2)) rat_df[ri2, , drop = FALSE] else NULL
    f1_row <- if (!is.na(fi1)) p180_feats[fi1, , drop = FALSE] else NULL
    f2_row <- if (!is.na(fi2)) p180_feats[fi2, , drop = FALSE] else NULL

    avg1 <- get_col_val(r1_row, "avg_skill", get_col_val(r1_row, "itg_rating", 83.0))
    avg2 <- get_col_val(r2_row, "avg_skill", get_col_val(r2_row, "itg_rating", 83.0))
    bt1 <- get_col_val(r1_row, "bt_theta", -0.35)
    bt2 <- get_col_val(r2_row, "bt_theta", -0.35)
    cva1 <- get_col_val(r1_row, "finishing_cva", 0.0)
    cva2 <- get_col_val(r2_row, "finishing_cva", 0.0)
    stg1 <- get_col_val(r1_row, "stage_delta", 0.0)
    stg2 <- get_col_val(r2_row, "stage_delta", 0.0)
    maj1 <- get_col_val(r1_row, "major_exp", 0.0)
    maj2 <- get_col_val(r2_row, "major_exp", 0.0)

    lp <- predict_leg_probs(
      avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, maj1, maj2,
      model = leg_model
    )

    p1_f <- build_side_feat(k1, r1_row, f1_row)
    p2_f <- build_side_feat(k2, r2_row, f2_row)

    pred <- predict_180s_h3_matchup(
      p1_feat = p1_f,
      p2_feat = p2_f,
      model = mod,
      eta_skill = lp$eta_skill,
      first_to = first_to_sets,
      is_sets = TRUE,
      first_to_legs = first_to_legs,
      is_stage = is_stage,
      double_in = double_in,
      lines = lines_vec
    )

    out_exp_legs_dp[i] <- pred$exp_legs
    out_exp_p1[i] <- pred$exp_180_p1
    out_exp_p2[i] <- pred$exp_180_p2
    out_exp_tot[i] <- pred$exp_180_total
    out_r_tot[i] <- pred$r_tot
    out_r1[i] <- pred$rate1_adj
    out_r2[i] <- pred$rate2_adj
    out_r1_base[i] <- pred$rate1_base
    out_r2_base[i] <- pred$rate2_base
    out_wl1[i] <- get_col_val(f1_row, "pbp_wl_f", 0.0)
    out_wl2[i] <- get_col_val(f2_row, "pbp_wl_f", 0.0)
    out_wl1_h3[i] <- get_col_val(f1_row, "pbp_wl_h3", 0.0)
    out_wl2_h3[i] <- get_col_val(f2_row, "pbp_wl_h3", 0.0)
    out_m1[i] <- pred$p_most_180_1
    out_mt[i] <- pred$p_most_180_tie
    out_m2[i] <- pred$p_most_180_2
    out_p_mat[i, ] <- unname(pred$p_over)
  }

  df$exp_legs_dp <- out_exp_legs_dp
  df$exp_180_p1 <- out_exp_p1
  df$exp_180_p2 <- out_exp_p2
  df$exp_180_total <- out_exp_tot
  df$r_tot_180 <- out_r_tot
  for (ci in seq_along(line_cols)) {
    df[[line_cols[ci]]] <- out_p_mat[, ci]
  }
  df$p_most_180_1 <- out_m1
  df$p_most_180_tie <- out_mt
  df$p_most_180_2 <- out_m2
  df$p1_180_rate_per_leg <- out_r1
  df$p2_180_rate_per_leg <- out_r2
  df$p1_180_rate_base <- out_r1_base
  df$p2_180_rate_base <- out_r2_base
  df$p1_pbp_wl_f <- out_wl1
  df$p2_pbp_wl_f <- out_wl2
  df$p1_pbp_wl_h3 <- out_wl1_h3
  df$p2_pbp_wl_h3 <- out_wl2_h3
  df$total_180s_model_version <- "dp_nb_gh_v29"
  df$model_180s_version <- mod$model_version %||% MODEL_180S_H3_VERSION
  df$engine <- mod$model_version %||% MODEL_180S_H3_VERSION
  df
}
