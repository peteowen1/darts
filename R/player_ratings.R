#' Player Skill Estimation, Ridge Bradley-Terry, Dynamic Elo & Leg Model
#'
#' Estimates time-decayed Empirical Bayes player qualities from match-level
#' results and visit-by-visit PBP metrics, solves a global time-decayed sparse
#' Ridge Bradley-Terry rating (`compute_darts_bt()`), computes dynamic
#' tier-anchored Elo ratings (`compute_darts_elo()`), and fits/predicts
#' orthogonal leg hold & break probabilities.
#'
#' @name player-ratings
NULL

#' Compute time-decayed sparse Ridge Bradley-Terry ratings via IRLS
#'
#' Solves an L2-penalized logistic Bradley-Terry model over the full match graph
#' with exponential time decay (`half_life_days`), stage weights (TV Majors
#' `2.0x`, Euro Tour `1.4x`, Players Championship `1.0x`), and conservative
#' tour-tier prior means so disconnected lower-tier clusters shrink to their
#' empirical tier baseline rather than global zero.
#'
#' @param matches Tibble with `match_date`, `tier`, `p1_key`, `p2_key`,
#'   `p1_score`, `p2_score`, `is_sets` (optional).
#' @param as_of_date Reference date for exponential time decay.
#' @param half_life_days Exponential decay half-life in days (default `160`).
#' @param lambda L2 Ridge regularization strength toward tour-tier prior
#'   (default `14.0`).
#' @param max_iter Maximum IRLS Newton-Raphson iterations (default `6L`).
#' @param grace_days Active-play grace period in days before inactivity decay
#'   applies to `mu0` (default `60`).
#' @param tau_days Exponential Ornstein-Uhlenbeck decay time constant in days
#'   toward `replacement_bt` after `grace_days` of inactivity (default `540`,
#'   ~1-year half-life). Set to `Inf` to disable inactivity decay.
#' @param replacement_bt Tour replacement Bradley-Terry baseline for inactive
#'   decay (default `-0.50`).
#' @return A tibble with `player_key`, `bt_theta`, `bt_pro_matches`.
#' @export
compute_darts_bt <- function(matches,
                             as_of_date = NULL,
                             half_life_days = 160,
                             lambda = 14.0,
                             max_iter = 6L,
                             grace_days = 60,
                             tau_days = 540,
                             replacement_bt = -0.50) {
  if (is.null(as_of_date)) {
    as_of_date <- max(matches$match_date, na.rm = TRUE)
  }
  as_of_date <- as.Date(as_of_date)

  df <- matches |>
    dplyr::filter(!is.na(match_date), match_date <= as_of_date,
                  !is.na(p1_key), !is.na(p2_key),
                  nzchar(p1_key), nzchar(p2_key), p1_key != p2_key,
                  !is.na(p1_score), !is.na(p2_score),
                  (p1_score + p2_score) > 0L)

  n_m <- nrow(df)
  if (n_m == 0L) {
    return(tibble::tibble(player_key = character(), bt_theta = numeric(), bt_pro_matches = integer()))
  }

  players <- sort(unique(c(df$p1_key, df$p2_key)))
  n_p <- length(players)
  i1 <- match(df$p1_key, players)
  i2 <- match(df$p2_key, players)

  tier_w_lut <- c(
    major_tv = 2.8, euro_tour = 1.8, players_championship = 1.0,
    qualifier = 0.65, challenge_tour = 0.50, development_tour = 0.45,
    womens_series = 0.45, regional = 0.45, other = 0.45
  )
  tier_mu_lut <- c(
    major_tv = 0.20, euro_tour = 0.15, players_championship = 0.05,
    qualifier = -0.25, challenge_tour = -0.40, development_tour = -0.55,
    womens_series = -0.75, regional = -0.45, other = -0.50
  )

  days_ago <- pmax(0, as.numeric(as_of_date - df$match_date))
  time_w <- 0.50 * 0.5^(days_ago / (0.20 * half_life_days)) +
    0.50 * 0.5^(days_ago / (1.00 * half_life_days))
  is_s <- if ("is_sets" %in% names(df)) as.logical(df$is_sets) else rep(FALSE, n_m)
  tot_u <- as.numeric(df$p1_score + df$p2_score)
  eff_n <- ifelse(is_s, pmin(22, tot_u * 2.2), pmin(14, tot_u * 0.75))
  tw <- dplyr::coalesce(unname(tier_w_lut[as.character(df$tier)]), 0.45)
  w <- time_w * tw * eff_n

  y_win <- as.numeric(df$p1_score > df$p2_score)
  y_shr <- as.numeric(df$p1_score) / tot_u
  y <- 0.25 * y_win + 0.75 * y_shr

  # Conservative player-level tour-tier prior mean mu0 with inactivity decay
  # toward replacement_bt so retired stars do not floor at peak tier prior forever
  is_pro <- df$tier %in% c("major_tv", "euro_tour", "players_championship")
  pro_cnt <- tabulate(c(i1[is_pro], i2[is_pro]), nbins = n_p)
  t_mu <- dplyr::coalesce(unname(tier_mu_lut[as.character(df$tier)]), -0.55)
  idx_all <- c(i1, i2)
  tw_all <- c(time_w, time_w)
  mu_all <- c(t_mu, t_mu)
  rs_num <- rowsum(tw_all * mu_all, idx_all, reorder = FALSE)
  rs_den <- rowsum(tw_all, idx_all, reorder = FALSE)
  rs_pro <- rowsum(tw_all * as.numeric(c(is_pro, is_pro)), idx_all, reorder = FALSE)
  min_dt <- data.table::data.table(idx = idx_all, d = c(days_ago, days_ago))[, .(min_d = min(d)), by = idx]

  mu_raw <- numeric(n_p)
  mu_raw[as.integer(rownames(rs_num))] <- as.numeric(rs_num) / pmax(1e-9, as.numeric(rs_den))
  eff_pro <- numeric(n_p)
  eff_pro[as.integer(rownames(rs_pro))] <- as.numeric(rs_pro)
  days_since <- rep(Inf, n_p)
  days_since[min_dt$idx] <- min_dt$min_d

  pro_trust <- pmin(1, pro_cnt / 12, eff_pro / 6)
  mu0_active <- pro_trust * mu_raw + (1 - pro_trust) * pmin(mu_raw, -0.30)
  inact_decay <- if (is.finite(tau_days) && tau_days > 0) {
    exp(-pmax(0, days_since - grace_days) / tau_days)
  } else {
    rep(1.0, n_p)
  }
  mu0 <- ifelse(
    mu0_active > replacement_bt,
    replacement_bt + (mu0_active - replacement_bt) * inact_decay,
    mu0_active
  )

  X <- Matrix::sparseMatrix(
    i = c(seq_len(n_m), seq_len(n_m)),
    j = c(i1, i2),
    x = c(rep(1, n_m), rep(-1, n_m)),
    dims = c(n_m, n_p)
  )
  Xt <- Matrix::t(X)
  Xt_abs <- abs(Xt)

  theta <- mu0
  for (iter in seq_len(max_iter)) {
    eta <- as.numeric(X %*% theta)
    p <- stats::plogis(eta)
    W <- w * pmax(1e-4, p * (1 - p))
    grad <- as.numeric(Xt %*% (w * (y - p))) - lambda * (theta - mu0)

    # Matrix-free Jacobi-preconditioned Conjugate Gradient for SPD Hessian:
    # H %*% v = Xt %*% (W * (X %*% v)) + lambda * v  (~150x faster than sparse LU!)
    d_inv <- 1 / (as.numeric(Xt_abs %*% W) + lambda)
    step <- numeric(n_p)
    r <- grad
    z <- d_inv * r
    p_cg <- z
    rz <- sum(r * z)
    if (is.finite(rz) && rz > 1e-20) {
      for (cg_it in seq_len(80L)) {
        Ap <- as.numeric(Xt %*% (W * as.numeric(X %*% p_cg))) + lambda * p_cg
        denom <- sum(p_cg * Ap)
        if (!is.finite(denom) || denom <= 1e-20) break
        alpha <- rz / denom
        step <- step + alpha * p_cg
        r <- r - alpha * Ap
        if (max(abs(r)) < 1e-7) break
        z <- d_inv * r
        rz_new <- sum(r * z)
        if (!is.finite(rz_new) || rz_new <= 1e-20) break
        p_cg <- z + (rz_new / rz) * p_cg
        rz <- rz_new
      }
    }

    theta <- theta + step
    if (max(abs(step)) < 1e-5) break
  }

  tibble::tibble(
    player_key = players,
    bt_theta = theta,
    bt_pro_matches = pro_cnt
  )
}

#' Compute dynamic tier-anchored Elo ratings chronologically across all matches
#'
#' Processes matches in strict chronological order (zero look-ahead) with
#' tour-tier initial ratings and tier-scaled K-factors to prevent isolated
#' lower-tier cluster inflation.
#'
#' @param matches Tibble with columns `match_date`, `tier`, `p1_key`, `p2_key`,
#'   `p1_name`, `p2_name`, `p1_score`, `p2_score`, `is_sets` (optional).
#' @param k_base Base Elo K-factor (default `24`).
#' @param elo_scale Elo logistic scale (default `400`).
#' @param as_of_date Optional cutoff date.
#' @param elo_grace_days Active-play grace period in days before asymptotic Elo
#'   inactivity decay begins (default `60`).
#' @param elo_tau_days Exponential inactivity decay time constant in days toward
#'   `elo_baseline` (default `540`). Set to `Inf` to disable inactivity decay.
#' @param elo_baseline Replacement Elo floor toward which above-baseline
#'   inactive players decay asymptotically (default `1420`).
#' @return A list with `ratings` and `history`.
#' @export
compute_darts_elo <- function(matches,
                              k_base = DARTS_DEFAULTS$elo_k_base,
                              elo_scale = DARTS_DEFAULTS$elo_scale,
                              as_of_date = NULL,
                              elo_grace_days = 60,
                              elo_tau_days = 540,
                              elo_baseline = 1420) {
  df <- matches |>
    dplyr::filter(!is.na(p1_key), !is.na(p2_key),
                  nzchar(p1_key), nzchar(p2_key), p1_key != p2_key,
                  !is.na(p1_score), !is.na(p2_score),
                  (p1_score + p2_score) > 0L)
  if (!is.null(as_of_date)) {
    df <- df |> dplyr::filter(match_date <= as.Date(as_of_date))
  }
  df <- df |> dplyr::arrange(match_date)
  n <- nrow(df)
  if (n == 0L) {
    return(list(ratings = tibble::tibble(), history = df))
  }

  tier_elo_init <- c(
    major_tv = 1560, euro_tour = 1525, players_championship = 1490,
    qualifier = 1350, challenge_tour = 1320, development_tour = 1280,
    womens_series = 1210, regional = 1240, other = 1280
  )
  tier_k_mult <- c(
    major_tv = 1.35, euro_tour = 1.15, players_championship = 1.00,
    qualifier = 0.65, challenge_tour = 0.50, development_tour = 0.45,
    womens_series = 0.40, regional = 0.45, other = 0.45
  )

  p1_keys <- df$p1_key; p2_keys <- df$p2_key
  p1_nms <- df$p1_name; p2_nms <- df$p2_name
  s1 <- as.numeric(df$p1_score); s2 <- as.numeric(df$p2_score)
  tiers <- as.character(df$tier); dates <- df$match_date
  is_sets_vec <- if ("is_sets" %in% names(df)) as.logical(df$is_sets) else rep(FALSE, n)

  # Integer-indexed player vectors (bit-for-bit identical to hash env, 5-10x faster)
  all_keys <- unique(c(p1_keys, p2_keys))
  n_pl <- length(all_keys)
  i1_vec <- match(p1_keys, all_keys)
  i2_vec <- match(p2_keys, all_keys)

  elo_v <- rep(NA_real_, n_pl)
  games_v <- integer(n_pl)
  last_d <- rep(NA_real_, n_pl)
  name_v <- character(n_pl)

  dates_num <- as.numeric(dates)
  init_by_match <- ifelse(tiers == "major_tv", 1380, unname(tier_elo_init[tiers]))
  init_by_match[is.na(init_by_match)] <- 1300
  st_mult_vec <- unname(tier_k_mult[tiers])
  st_mult_vec[is.na(st_mult_vec)] <- 0.45

  # Precompute per-match constants vectorized outside the sequential Elo loop
  total_units_vec <- s1 + s2
  actual_win_vec <- ifelse(s1 > s2, 1.0, ifelse(s1 < s2, 0.0, 0.5))
  actual_blend_vec <- 0.65 * actual_win_vec + 0.35 * (s1 / total_units_vec)
  is_sets_clean <- !is.na(is_sets_vec) & is_sets_vec
  len_mult_vec <- ifelse(
    is_sets_clean,
    pmin(1.6, 0.85 + 0.12 * total_units_vec),
    pmin(1.5, 0.70 + 0.045 * total_units_vec)
  )
  k_base_match_vec <- k_base * st_mult_vec * len_mult_vec
  do_inact <- is.finite(elo_tau_days) && elo_tau_days > 0
  inv_elo_tau <- if (do_inact) 1.0 / elo_tau_days else 0.0
  inv_elo_scale <- 1.0 / elo_scale

  pre_e1 <- numeric(n); pre_e2 <- numeric(n); pre_exp1 <- numeric(n)

  for (i in seq_len(n)) {
    k1 <- i1_vec[i]; k2 <- i2_vec[i]
    e1 <- elo_v[k1]
    if (is.na(e1)) {
      e1 <- init_by_match[i]
      elo_v[k1] <- e1
    }
    e2 <- elo_v[k2]
    if (is.na(e2)) {
      e2 <- init_by_match[i]
      elo_v[k2] <- e2
    }
    name_v[k1] <- p1_nms[i]; name_v[k2] <- p2_nms[i]

    d_now <- dates_num[i]
    if (!is.na(d_now)) {
      ld1 <- last_d[k1]
      if (!is.na(ld1)) {
        gap1 <- d_now - ld1
        if (do_inact && gap1 > elo_grace_days && e1 > elo_baseline) {
          e1 <- elo_baseline + (e1 - elo_baseline) * exp(-(gap1 - elo_grace_days) * inv_elo_tau)
          elo_v[k1] <- e1
        }
      }
      last_d[k1] <- d_now

      ld2 <- last_d[k2]
      if (!is.na(ld2)) {
        gap2 <- d_now - ld2
        if (do_inact && gap2 > elo_grace_days && e2 > elo_baseline) {
          e2 <- elo_baseline + (e2 - elo_baseline) * exp(-(gap2 - elo_grace_days) * inv_elo_tau)
          elo_v[k2] <- e2
        }
      }
      last_d[k2] <- d_now
    }

    exp1 <- 1.0 / (1.0 + 10.0^((e2 - e1) * inv_elo_scale))
    pre_e1[i] <- e1; pre_e2[i] <- e2; pre_exp1[i] <- exp1

    g1 <- games_v[k1]; g2 <- games_v[k2]
    kb_m <- k_base_match_vec[i]
    k1_eff <- if (g1 < 15L) kb_m * 1.3 else kb_m
    k2_eff <- if (g2 < 15L) kb_m * 1.3 else kb_m

    delta <- actual_blend_vec[i] - exp1
    elo_v[k1] <- e1 + k1_eff * delta
    elo_v[k2] <- e2 - k2_eff * delta
    games_v[k1] <- g1 + 1L; games_v[k2] <- g2 + 1L
  }

  # Project asymptotic inactivity decay forward to as_of_date
  as_of_eff <- if (!is.null(as_of_date)) as.Date(as_of_date) else max(dates, na.rm = TRUE)
  as_of_num <- as.numeric(as_of_eff)
  if (is.finite(as_of_num) && is.finite(elo_tau_days) && elo_tau_days > 0) {
    gap_end <- pmax(0, as_of_num - last_d)
    excess_end <- pmax(0, gap_end - elo_grace_days)
    decay_idx <- !is.na(elo_v) & !is.na(last_d) & (elo_v > elo_baseline) & (excess_end > 0)
    if (any(decay_idx)) {
      phi_end <- exp(-excess_end[decay_idx] / elo_tau_days)
      elo_v[decay_idx] <- elo_baseline + (elo_v[decay_idx] - elo_baseline) * phi_end
    }
  }

  ord_keys <- order(all_keys)
  ratings <- tibble::tibble(
    player_key = all_keys[ord_keys],
    player_name = name_v[ord_keys],
    elo = elo_v[ord_keys],
    elo_matches = games_v[ord_keys],
    last_match_date = as.Date(last_d[ord_keys], origin = "1970-01-01")
  ) |>
    dplyr::arrange(dplyr::desc(elo))

  df$p1_elo_pre <- pre_e1; df$p2_elo_pre <- pre_e2; df$p1_elo_exp <- pre_exp1
  list(ratings = ratings, history = df)
}

#' Longitudinal Player-FE Concave Darts Age Curve
#'
#' Evaluates the empirically estimated longitudinal within-player fixed-effects
#' concave age curve for 3-dart average (`peak_age = 41.5`, `-1.7` 3DA at age
#' 50, `-4.3` at age 55, `-8.1` at age 60), fitted strictly on Tune seasons
#' (`<= 2023`) and validated out-of-sample across 2024-2026 (`M5_AgePure_1x`).
#'
#' @param age Numeric vector of player ages in years. Non-finite or `NA` values
#'   return `0.0`.
#' @param peak_age Peak performance age in years (default `41.5`).
#' @param c_young Pre-peak quadratic curvature in 3DA per squared year
#'   (default `0.0013553753942900048`).
#' @param c_old Post-peak quadratic curvature in 3DA per squared year
#'   (default `0.02354696831413344`).
#' @return Numeric vector of relative 3DA adjustments (`0.0` at `peak_age`).
#' @export
darts_age_curve_mu <- function(age,
                               peak_age = 41.5,
                               c_young = 0.0013553753942900048,
                               c_old = 0.02354696831413344) {
  a <- suppressWarnings(as.numeric(age))
  v <- -c_young * pmax(0, peak_age - a)^2 - c_old * pmax(0, a - peak_age)^2
  ifelse(is.finite(a), v, 0.0)
}

#' Additive Longitudinal Age Delta Between Two Ages
#'
#' Computes the additive 3DA age transition `mu(age_now) - mu(age_last)` using
#' [darts_age_curve_mu()], with graceful `0.0` fallback when either age is
#' missing/non-finite or `age_now <= age_last`. Defaults to `decline_only = TRUE`
#' (strictly `<= 0`) so idle young players below peak age do not accrue phantom
#' skill gains during layoffs.
#'
#' @param age_now Numeric vector of current/target ages in years.
#' @param age_last Numeric vector of prior/reference ages in years.
#' @param peak_age Peak performance age in years (default `41.5`).
#' @param c_young Pre-peak quadratic curvature (default `0.0013553753942900048`).
#' @param c_old Post-peak quadratic curvature (default `0.02354696831413344`).
#' @param decline_only Logical; if `TRUE` (default), clamps positive pre-peak
#'   deltas to `0.0` (matching validated `M5_AgePure_1x`).
#' @param max_penalty Lower bound on cumulative age penalty in 3DA points
#'   (default `-12.0`). Set to `-Inf` to disable.
#' @return Numeric vector of additive 3DA deltas (`0.0` when DOB is missing).
#' @export
darts_age_curve_delta <- function(age_now,
                                  age_last,
                                  peak_age = 41.5,
                                  c_young = 0.0013553753942900048,
                                  c_old = 0.02354696831413344,
                                  decline_only = TRUE,
                                  max_penalty = -12.0) {
  a_now  <- suppressWarnings(as.numeric(age_now))
  a_last <- suppressWarnings(as.numeric(age_last))
  n_out <- max(length(a_now), length(a_last))
  if (n_out == 0L) return(numeric(0))
  a_now  <- rep_len(a_now, n_out)
  a_last <- rep_len(a_last, n_out)

  ok <- is.finite(a_now) & is.finite(a_last) & (a_now > a_last)
  raw <- darts_age_curve_mu(a_now, peak_age = peak_age, c_young = c_young, c_old = c_old) -
    darts_age_curve_mu(a_last, peak_age = peak_age, c_young = c_young, c_old = c_old)
  if (isTRUE(decline_only)) {
    raw <- pmin(0.0, raw)
  }
  if (is.finite(max_penalty)) {
    raw <- pmax(as.numeric(max_penalty), raw)
  }
  ifelse(ok, raw, 0.0)
}

# Internal helper: normalize player DOB input (data.frame with player_key + dob,
# or named vector of Date/ISO strings) to a named numeric vector of epoch days.
.parse_player_dob <- function(player_dob) {
  empty <- stats::setNames(numeric(0), character(0))
  if (is.null(player_dob)) return(empty)
  if (is.data.frame(player_dob)) {
    if (nrow(player_dob) == 0L || !("dob" %in% names(player_dob))) return(empty)
    keys <- if ("player_key" %in% names(player_dob)) {
      as.character(player_dob$player_key)
    } else if ("player_name" %in% names(player_dob)) {
      make_player_key(normalize_player_name(player_dob$player_name))
    } else {
      return(empty)
    }
    dobs <- suppressWarnings(as.Date(player_dob$dob))
    ok <- !is.na(keys) & nzchar(keys) & !is.na(dobs)
    if (!any(ok)) return(empty)
    keys <- keys[ok]
    dobs <- as.numeric(dobs[ok])
    keep <- !duplicated(keys)
    return(stats::setNames(dobs[keep], keys[keep]))
  }
  nms <- names(player_dob)
  if (is.null(nms)) return(empty)
  dobs <- if (inherits(player_dob, "Date")) {
    as.numeric(player_dob)
  } else {
    as.numeric(suppressWarnings(as.Date(as.character(player_dob))))
  }
  ok <- !is.na(nms) & nzchar(nms) & is.finite(dobs)
  if (!any(ok)) return(empty)
  nms <- nms[ok]
  dobs <- dobs[ok]
  keep <- !duplicated(nms)
  stats::setNames(dobs[keep], nms[keep])
}

#' Compute strictly-causal Online Adaptive State-Space Kalman Filter 3DA ratings
#'
#' Processes matches chronologically with layoff-proportional process noise
#' (`P_t = min(30, P_{t-1} + q_day * dt_days) + q_match`), so players returning
#' from layoffs or breaking out adapt rapidly while established veterans remain
#' stable. Fair apples-to-apples benchmark (`08f_backtest_kalman_ratings.R`,
#' `n = 1,263` Betfair Closing markets, both arms `as_of_date = d - 1`):
#' 50/50 hybrid with 2-horizon 3DA shows a directional, non-significant lift
#' over fresh v6 (`0.60450` vs `0.60560`, `dLL = -0.00110`, 95% bootstrap CI
#' `[-0.00353, +0.00129]`, `p = 0.4005`; vs Betfair Close `0.60683`,
#' `dLL = -0.00233`, 95% CI `[-0.00981, +0.00468]`).
#'
#' @param matches Tibble with `match_date`, `p1_key`, `p2_key`, `p1_avg`,
#'   `p2_avg`, `p1_score`, `p2_score`.
#' @param as_of_date Optional cutoff date (inclusive).
#' @param q_day Process variance growth per calendar day of layoff (default `0.015`).
#' @param q_match Process variance added per match played (default `0.08`).
#' @param r_obs Baseline single-match 3DA observation variance (default `32.0`).
#' @param mu0 Initial prior 3DA mean for unseen players and replacement target
#'   for Ornstein-Uhlenbeck inactivity decay (default `84.0`).
#' @param p0 Initial prior 3DA variance for unseen players and stationary
#'   Ornstein-Uhlenbeck variance (default `25.0`).
#' @param grace_days Active-play grace period in days before Ornstein-Uhlenbeck
#'   inactivity mean reversion begins (default `60`).
#' @param tau_days Exponential Ornstein-Uhlenbeck mean-reversion time constant
#'   in days for above-replacement players after `grace_days` of inactivity
#'   (default `540`, ~1-year half-life). Set to `Inf` to disable mean reversion.
#' @param player_dob Optional player date-of-birth metadata (data frame with
#'   `player_key` and `dob`, or named vector of `Date`/ISO strings keyed by
#'   `player_key`). When supplied, layers the additive longitudinal concave age
#'   delta [darts_age_curve_delta()] on top of OU layoff decay; gracefully
#'   defaults to `0` delta when DOB is missing.
#' @param age_peak Peak age in years for [darts_age_curve_delta()] (default `41.5`).
#' @param age_c_young Pre-peak curvature for [darts_age_curve_delta()]
#'   (default `0.0013553753942900048`).
#' @param age_c_old Post-peak curvature for [darts_age_curve_delta()]
#'   (default `0.02354696831413344`).
#' @return A tibble with `player_key`, `kalman_3da`, `kalman_sd`.
#' @export
compute_kalman_3da <- function(matches,
                               as_of_date = NULL,
                               q_day = 0.015,
                               q_match = 0.08,
                               r_obs = 32.0,
                               mu0 = 84.0,
                               p0 = 25.0,
                               grace_days = 60,
                               tau_days = 540,
                               player_dob = NULL,
                               age_peak = 41.5,
                               age_c_young = 0.0013553753942900048,
                               age_c_old = 0.02354696831413344) {
  if (is.null(as_of_date)) {
    as_of_date <- max(matches$match_date, na.rm = TRUE)
  }
  as_of_date <- as.Date(as_of_date)

  dt <- data.table::as.data.table(matches)[
    !is.na(match_date) & as.Date(match_date) <= as_of_date &
      !is.na(p1_key) & !is.na(p2_key) & nzchar(p1_key) & nzchar(p2_key)
  ]
  if (nrow(dt) == 0L) {
    return(tibble::tibble(player_key = character(), kalman_3da = numeric(), kalman_sd = numeric()))
  }
  dt[, match_date := as.Date(match_date)]
  if ("match_id" %in% names(dt)) {
    data.table::setorder(dt, match_date, match_id)
  } else {
    data.table::setorder(dt, match_date)
  }

  p1k <- as.character(dt$p1_key)
  p2k <- as.character(dt$p2_key)
  md_num <- as.numeric(dt$match_date)
  n_m <- nrow(dt)

  dido_slugs <- DARTS_DEFAULTS$dido_tournaments
  dido_off   <- DARTS_DEFAULTS$dido_avg_offset
  tourn_col  <- if ("tournament" %in% names(dt)) as.character(dt$tournament) else rep("", n_m)
  tier_col   <- if ("tier" %in% names(dt)) as.character(dt$tier) else rep("", n_m)
  is_sets_v  <- if ("is_sets" %in% names(dt)) (!is.na(dt$is_sets) & as.logical(dt$is_sets)) else rep(FALSE, n_m)
  avg_shift  <- ifelse(tourn_col %in% dido_slugs, dido_off, 0.0) +
    ifelse(tier_col == "players_championship", -0.50, 0.0)

  a1 <- if ("p1_avg" %in% names(dt)) as.numeric(dt$p1_avg) + avg_shift else rep(NA_real_, n_m)
  a2 <- if ("p2_avg" %in% names(dt)) as.numeric(dt$p2_avg) + avg_shift else rep(NA_real_, n_m)
  s1 <- if ("p1_score" %in% names(dt)) as.numeric(dt$p1_score) else rep(5, n_m)
  s2 <- if ("p2_score" %in% names(dt)) as.numeric(dt$p2_score) else rep(5, n_m)
  tot_s <- pmax(5, ifelse(is.finite(s1 + s2), ifelse(is_sets_v, (s1 + s2) * 4.0, s1 + s2), 10))
  r_eff_vec <- r_obs / pmax(0.5, sqrt(tot_s / 10.0))
  ok1 <- is.finite(a1) & a1 >= 55 & a1 <= 130
  ok2 <- is.finite(a2) & a2 >= 55 & a2 <= 130

  # Dense integer player indexing (bit-for-bit identical to hash env, ~15-25x faster)
  all_keys <- sort(unique(c(p1k[ok1], p2k[ok2])))
  n_pl <- length(all_keys)
  if (n_pl == 0L) {
    return(tibble::tibble(player_key = character(), kalman_3da = numeric(), kalman_sd = numeric()))
  }
  i1_vec <- match(p1k, all_keys)
  i2_vec <- match(p2k, all_keys)

  dob_lut <- .parse_player_dob(player_dob)
  dob_v <- if (length(dob_lut) > 0L) unname(dob_lut[all_keys]) else rep(NA_real_, n_pl)
  has_dob_v <- is.finite(dob_v)

  seen_v <- logical(n_pl)
  mu_v <- rep(mu0, n_pl)
  p_v <- rep(p0, n_pl)
  d_v <- rep(NA_real_, n_pl)

  do_ou <- is.finite(tau_days) && tau_days > 0
  inv_tau <- if (do_ou) 1.0 / tau_days else 0.0
  inv_yr <- 1.0 / 365.25

  for (i in seq_len(n_m)) {
    cur_d <- md_num[i]
    re <- r_eff_vec[i]

    if (ok1[i]) {
      k <- i1_vec[i]
      if (!seen_v[k]) {
        mu_p <- mu0
        P_p <- p0
        seen_v[k] <- TRUE
      } else {
        prev_d <- d_v[k]
        dd <- cur_d - prev_d
        if (dd < 0) dd <- 0
        mu_prev <- mu_v[k]
        P_prev <- p_v[k]
        P_rw <- P_prev + q_day * dd
        if (P_rw > 30.0) P_rw <- 30.0
        if (do_ou && dd > grace_days) {
          phi <- exp(-(dd - grace_days) * inv_tau)
          mu_p <- if (mu_prev > mu0) mu0 + (mu_prev - mu0) * phi else mu_prev
          phi2 <- phi * phi
          P_ou <- phi2 * P_prev + p0 * (1.0 - phi2)
          P_p <- if (P_ou > P_rw) (if (P_ou > 30.0) 30.0 else P_ou) else P_rw
        } else {
          mu_p <- mu_prev
          P_p <- P_rw
        }
        if (has_dob_v[k] && cur_d > prev_d) {
          db <- dob_v[k]
          a_last <- (prev_d - db) * inv_yr
          a_now <- (cur_d - db) * inv_yr
          if (a_now > age_peak) {
            dy_now <- if (age_peak > a_now) age_peak - a_now else 0.0
            do_now <- a_now - age_peak
            dy_lst <- if (age_peak > a_last) age_peak - a_last else 0.0
            do_lst <- if (a_last > age_peak) a_last - age_peak else 0.0
            d_age <- (-age_c_young * dy_now * dy_now - age_c_old * do_now * do_now) -
              (-age_c_young * dy_lst * dy_lst - age_c_old * do_lst * do_lst)
            if (d_age < 0.0) {
              if (d_age < -12.0) d_age <- -12.0
              mu_p <- mu_p + d_age
              if (mu_p < 55.0) mu_p <- 55.0
            }
          }
        }
      }
      P_p <- P_p + q_match
      K <- P_p / (P_p + re)
      mu_v[k] <- mu_p + K * (a1[i] - mu_p)
      p_v[k] <- (1.0 - K) * P_p
      d_v[k] <- cur_d
    }

    if (ok2[i]) {
      k <- i2_vec[i]
      if (!seen_v[k]) {
        mu_p <- mu0
        P_p <- p0
        seen_v[k] <- TRUE
      } else {
        prev_d <- d_v[k]
        dd <- cur_d - prev_d
        if (dd < 0) dd <- 0
        mu_prev <- mu_v[k]
        P_prev <- p_v[k]
        P_rw <- P_prev + q_day * dd
        if (P_rw > 30.0) P_rw <- 30.0
        if (do_ou && dd > grace_days) {
          phi <- exp(-(dd - grace_days) * inv_tau)
          mu_p <- if (mu_prev > mu0) mu0 + (mu_prev - mu0) * phi else mu_prev
          phi2 <- phi * phi
          P_ou <- phi2 * P_prev + p0 * (1.0 - phi2)
          P_p <- if (P_ou > P_rw) (if (P_ou > 30.0) 30.0 else P_ou) else P_rw
        } else {
          mu_p <- mu_prev
          P_p <- P_rw
        }
        if (has_dob_v[k] && cur_d > prev_d) {
          db <- dob_v[k]
          a_last <- (prev_d - db) * inv_yr
          a_now <- (cur_d - db) * inv_yr
          if (a_now > age_peak) {
            dy_now <- if (age_peak > a_now) age_peak - a_now else 0.0
            do_now <- a_now - age_peak
            dy_lst <- if (age_peak > a_last) age_peak - a_last else 0.0
            do_lst <- if (a_last > age_peak) a_last - age_peak else 0.0
            d_age <- (-age_c_young * dy_now * dy_now - age_c_old * do_now * do_now) -
              (-age_c_young * dy_lst * dy_lst - age_c_old * do_lst * do_lst)
            if (d_age < 0.0) {
              if (d_age < -12.0) d_age <- -12.0
              mu_p <- mu_p + d_age
              if (mu_p < 55.0) mu_p <- 55.0
            }
          }
        }
      }
      P_p <- P_p + q_match
      K <- P_p / (P_p + re)
      mu_v[k] <- mu_p + K * (a2[i] - mu_p)
      p_v[k] <- (1.0 - K) * P_p
      d_v[k] <- cur_d
    }
  }

  # Vectorized final projection forward to as_of_date
  as_of_num <- as.numeric(as_of_date)
  dd_end <- pmax(0, as_of_num - d_v)
  P_rw_end <- pmin(30.0, p_v + q_day * dd_end)
  if (do_ou) {
    decay_m <- dd_end > grace_days
    phi_end <- ifelse(decay_m, exp(-pmax(0, dd_end - grace_days) * inv_tau), 1.0)
    mu_end <- ifelse(decay_m & mu_v > mu0, mu0 + (mu_v - mu0) * phi_end, mu_v)
    P_ou_end <- phi_end * phi_end * p_v + p0 * (1.0 - phi_end * phi_end)
    P_end <- ifelse(decay_m, pmin(30.0, pmax(P_rw_end, P_ou_end)), P_rw_end)
  } else {
    mu_end <- mu_v
    P_end <- P_rw_end
  }
  age_last_end <- ifelse(has_dob_v, (d_v - dob_v) * inv_yr, NA_real_)
  age_now_end <- ifelse(has_dob_v, (as_of_num - dob_v) * inv_yr, NA_real_)
  d_age_end <- darts_age_curve_delta(
    age_now = age_now_end,
    age_last = age_last_end,
    peak_age = age_peak,
    c_young = age_c_young,
    c_old = age_c_old
  )
  has_age_step <- has_dob_v & is.finite(d_v) & is.finite(as_of_num) & (as_of_num > d_v)
  mu_end <- ifelse(has_age_step, pmax(55.0, mu_end + d_age_end), mu_end)

  tibble::tibble(
    player_key = all_keys,
    kalman_3da = mu_end,
    kalman_sd = sqrt(P_end)
  )
}

#' Compute strictly-causal Opp+DIDO-adjusted Harmonic-EB TV/Euro Stage vs Floor 3DA split
#'
#' Separates each player's opponent- and DIDO-adjusted 3-dart average on TV/Euro
#' stage events (`major_tv`, `euro_tour`) from their floor performance using a
#' two-horizon slow decay (60d / 300d) and harmonic-mean Empirical Bayes
#' shrinkage `w_harm / (w_harm + prior_legs)` so sparse stage or floor samples
#' shrink cleanly to zero.
#'
#' Validated in `data-raw/08i_expA_match_odds_physics.R` across 12-fold strict
#' expanding walk-forward (`n = 1,263` Betfair Closing markets, 2024-2026):
#' improved both Tune (`< 2025-07-01`, `n = 545`, `dLL = -0.00468`, `p = 0.047`)
#' and Untouched Holdout (`>= 2025-07-01`, `n = 718`, `dLL = -0.00207`), flipping
#' full 12-fold WF vs Betfair Close from `+0.00201` to `-0.00028` LL.
#'
#' @param matches Tibble with `match_date`, `tier`, `p1_key`, `p2_key`,
#'   `p1_score`, `p2_score`, `p1_avg`, `p2_avg`, and optional `tournament`,
#'   `is_sets`.
#' @param as_of_date Optional cutoff date (inclusive). Defaults to max `match_date`.
#' @param half_life_fast Fast decay half-life in days (default `60`).
#' @param half_life_slow Slow decay half-life in days (default `300`).
#' @param prior_legs Harmonic-EB prior effective legs (default `120`).
#' @param min_legs Minimum effective legs required on both stage and floor sides
#'   before emitting a non-zero split (default `15`).
#' @param cap Symmetric cap in 3DA points on `stage_split_eb` (default `4.0`).
#' @return A tibble with `player_key`, `stage_split_eb`, `eff_legs_stage_eb`,
#'   and `eff_legs_floor_eb`.
#' @export
compute_stage_split_eb <- function(matches,
                                   as_of_date = NULL,
                                   half_life_fast = 60,
                                   half_life_slow = 300,
                                   prior_legs = 120,
                                   min_legs = 15,
                                   cap = 4.0) {
  if (is.null(matches) || nrow(matches) == 0L) {
    return(tibble::tibble(
      player_key = character(),
      stage_split_eb = numeric(),
      eff_legs_stage_eb = numeric(),
      eff_legs_floor_eb = numeric()
    ))
  }
  if (is.null(as_of_date)) {
    as_of_date <- max(matches$match_date, na.rm = TRUE)
  }
  as_of_date <- as.Date(as_of_date)

  dt <- data.table::as.data.table(matches)[
    !is.na(match_date) & as.Date(match_date) <= as_of_date
  ]
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      player_key = character(),
      stage_split_eb = numeric(),
      eff_legs_stage_eb = numeric(),
      eff_legs_floor_eb = numeric()
    ))
  }

  dt[, match_date := as.Date(match_date)]
  dido_slugs <- DARTS_DEFAULTS$dido_tournaments
  dido_off   <- DARTS_DEFAULTS$dido_avg_offset
  tourn_col  <- if ("tournament" %in% names(dt)) as.character(dt$tournament) else rep("", nrow(dt))
  is_dido_v  <- tourn_col %in% dido_slugs
  is_sets_v  <- if ("is_sets" %in% names(dt)) as.logical(dt$is_sets) else rep(FALSE, nrow(dt))
  is_sets_v[is.na(is_sets_v)] <- FALSE

  a1_raw <- if ("p1_avg" %in% names(dt)) suppressWarnings(as.numeric(dt$p1_avg)) else rep(NA_real_, nrow(dt))
  a2_raw <- if ("p2_avg" %in% names(dt)) suppressWarnings(as.numeric(dt$p2_avg)) else rep(NA_real_, nrow(dt))
  a1_adj <- ifelse(is.finite(a1_raw) & a1_raw >= 45 & a1_raw <= 135, a1_raw + ifelse(is_dido_v, dido_off, 0.0), NA_real_)
  a2_adj <- ifelse(is.finite(a2_raw) & a2_raw >= 45 & a2_raw <= 135, a2_raw + ifelse(is_dido_v, dido_off, 0.0), NA_real_)

  s1 <- if ("p1_score" %in% names(dt)) suppressWarnings(as.numeric(dt$p1_score)) else rep(5.0, nrow(dt))
  s2 <- if ("p2_score" %in% names(dt)) suppressWarnings(as.numeric(dt$p2_score)) else rep(5.0, nrow(dt))
  tot_u <- s1 + s2
  approx_legs_v <- pmax(1.0, ifelse(is.finite(tot_u), ifelse(is_sets_v, tot_u * 4.0, tot_u), 6.0))
  tier_v <- if ("tier" %in% names(dt)) as.character(dt$tier) else rep("other", nrow(dt))

  long_s <- data.table::rbindlist(list(
    data.table::data.table(
      player_key = as.character(dt$p1_key),
      match_date = dt$match_date,
      tier = tier_v,
      avg_adj = a1_adj,
      opp_avg_adj = a2_adj,
      approx_legs = approx_legs_v
    ),
    data.table::data.table(
      player_key = as.character(dt$p2_key),
      match_date = dt$match_date,
      tier = tier_v,
      avg_adj = a2_adj,
      opp_avg_adj = a1_adj,
      approx_legs = approx_legs_v
    )
  ))
  long_s <- long_s[!is.na(player_key) & nzchar(player_key)]
  if (nrow(long_s) == 0L) {
    return(tibble::tibble(
      player_key = character(),
      stage_split_eb = numeric(),
      eff_legs_stage_eb = numeric(),
      eff_legs_floor_eb = numeric()
    ))
  }

  long_s[, `:=`(
    days_ago = pmax(0.0, as.numeric(as_of_date - match_date)),
    is_stage = tier %in% c("major_tv", "euro_tour"),
    avg_clean = avg_adj - 0.155 * (data.table::fcoalesce(opp_avg_adj, 88.0) - 90.0) -
      data.table::fifelse(tier == "players_championship", 0.50, 0.0)
  )]
  long_s[, ew := (0.50 * 0.5^(days_ago / half_life_fast) + 0.50 * 0.5^(days_ago / half_life_slow)) * approx_legs]

  res <- long_s[, {
    ok_a <- is.finite(avg_clean)
    ok_s <- ok_a & is_stage
    ok_f <- ok_a & !is_stage
    ws <- sum(ew[ok_s])
    wf <- sum(ew[ok_f])
    sp <- 0.0
    if (ws >= min_legs && wf >= min_legs) {
      mu_s <- sum(ew[ok_s] * avg_clean[ok_s]) / ws
      mu_f <- sum(ew[ok_f] * avg_clean[ok_f]) / wf
      w_harm <- (ws * wf) / (ws + wf)
      sp <- max(-abs(cap), min(abs(cap), (w_harm / (w_harm + prior_legs)) * (mu_s - mu_f)))
    }
    list(
      stage_split_eb = sp,
      eff_legs_stage_eb = ws,
      eff_legs_floor_eb = wf
    )
  }, by = player_key]

  tibble::as_tibble(res)
}

#' Estimate time-decayed multi-dimensional player skills & composite ITG ratings
#'
#' Combines DIDO-adjusted Empirical Bayes 3DA (`avg_skill`), time-decayed
#' sparse Ridge Bradley-Terry (`bt_theta`), dynamic Elo (`elo`), visit-by-visit
#' PBP metrics (`scoring_skill`, `first9_skill`, `finishing_cva`, `rate_180`,
#' `hold_rate_eb`, `break_rate_eb`), and network connectivity (`pro_connectivity`)
#' into a single-source-of-truth composite `itg_rating` on the 3DA scale.
#'
#' @param matches Tibble of matches.
#' @param match_pbp Optional tibble from [compute_match_pbp_metrics()].
#' @param as_of_date Reference date for exponential time decay.
#' @param half_life_days Exponential decay half-life in days (default `180`).
#' @param leg_model Optional `"darts_leg_model"` from [fit_leg_model()].
#' @param include_elo Logical; if `TRUE` (default), computes chronological dynamic
#'   Elo alongside Ridge Bradley-Terry. Set to `FALSE` inside expanding-window
#'   backtests for a ~5-10x speedup (Model v6 uses `bt_theta`, not `elo`).
#' @param use_kalman Logical; if `TRUE` (default), blends `avg_skill` with the
#'   strictly-causal Online Adaptive Kalman 3DA estimate from
#'   [compute_kalman_3da()]. Set to `FALSE` for pure 2-horizon 30d/150d v6 ratings.
#' @param kalman_weight Blend weight in `[0, 1]` applied to `kalman_3da` when
#'   `use_kalman = TRUE` (default `0.50`).
#' @param inact_grace_days Active-play grace period in days before inactivity
#'   decay applies to Kalman 3DA, tier prior, BT prior, and Elo (default `60`).
#' @param inact_tau_days Exponential inactivity decay time constant in days
#'   toward tour replacement level (`84.0` 3DA / `-0.50` BT / `1420` Elo) after
#'   `inact_grace_days` of inactivity (default `540`, ~1-year half-life).
#' @param player_dob Optional player date-of-birth metadata (data frame with
#'   `player_key` and `dob`, or named vector of `Date`/ISO strings keyed by
#'   `player_key`). Layers the longitudinal concave age curve
#'   [darts_age_curve_delta()] (`peak_age = 41.5`) cleanly on top of directional
#'   OU layoff decay in both Kalman 3DA and 2-horizon `avg_skill_2h`, with
#'   graceful `0` fallback when DOB is missing.
#' @param age_peak Peak age in years for [darts_age_curve_delta()] (default `41.5`).
#' @param age_c_young Pre-peak curvature for [darts_age_curve_delta()]
#'   (default `0.0013553753942900048`).
#' @param age_c_old Post-peak curvature for [darts_age_curve_delta()]
#'   (default `0.02354696831413344`).
#' @return A tibble with one row per player.
#' @export
estimate_player_ratings <- function(matches,
                                    match_pbp = NULL,
                                    as_of_date = NULL,
                                    half_life_days = DARTS_DEFAULTS$half_life_days,
                                    leg_model = NULL,
                                    include_elo = TRUE,
                                    use_kalman = TRUE,
                                    kalman_weight = 0.35,
                                    inact_grace_days = 60,
                                    inact_tau_days = 540,
                                    player_dob = NULL,
                                    age_peak = 41.5,
                                    age_c_young = 0.0013553753942900048,
                                    age_c_old = 0.02354696831413344) {
  if (is.null(as_of_date)) {
    as_of_date <- max(matches$match_date, na.rm = TRUE)
  }
  as_of_date <- as.Date(as_of_date)

  df <- matches |>
    dplyr::filter(!is.na(match_date), match_date <= as_of_date)

  # 1. Global time-decayed Ridge Bradley-Terry + optional dynamic Elo
  bt_tbl  <- compute_darts_bt(
    df,
    as_of_date = as_of_date,
    half_life_days = max(150, half_life_days),
    grace_days = inact_grace_days,
    tau_days = inact_tau_days
  )
  elo_tbl <- if (isTRUE(include_elo)) {
    compute_darts_elo(
      df,
      as_of_date = as_of_date,
      elo_grace_days = inact_grace_days,
      elo_tau_days = inact_tau_days
    )$ratings
  } else {
    NULL
  }

  # 2. Long player-match table for DIDO-adjusted 3DA & connectivity
  stage_w <- DARTS_DEFAULTS$tier_stage_weight
  prior_3da_lut <- DARTS_DEFAULTS$tier_prior_3da
  dido_slugs <- DARTS_DEFAULTS$dido_tournaments
  dido_off <- DARTS_DEFAULTS$dido_avg_offset

  pro_core_keys <- unique(c(
    df$p1_key[df$tier %in% c("major_tv", "euro_tour", "players_championship")],
    df$p2_key[df$tier %in% c("major_tv", "euro_tour", "players_championship")]
  ))

  tourn_col <- if ("tournament" %in% names(df)) as.character(df$tournament) else rep("", nrow(df))
  is_dido_match <- tourn_col %in% dido_slugs
  is_sets_col <- if ("is_sets" %in% names(df)) as.logical(df$is_sets) else rep(FALSE, nrow(df))
  dido_add <- ifelse(is_dido_match, dido_off, 0.0)
  mid_c <- as.character(df$match_id)
  md_c <- df$match_date
  tr_c <- as.character(df$tier)
  s1_n <- as.numeric(df$p1_score)
  s2_n <- as.numeric(df$p2_score)
  a1_n <- as.numeric(df$p1_avg) + dido_add
  a2_n <- as.numeric(df$p2_avg) + dido_add

  dt <- data.table::rbindlist(list(
    data.table::data.table(
      match_id = mid_c, match_date = md_c, tier = tr_c,
      is_dido = is_dido_match, is_sets = is_sets_col,
      player_key = df$p1_key, player_name = df$p1_name, opp_key = df$p2_key,
      score_for = s1_n, score_against = s2_n,
      avg = a1_n, opp_avg = a2_n, won = s1_n > s2_n
    ),
    data.table::data.table(
      match_id = mid_c, match_date = md_c, tier = tr_c,
      is_dido = is_dido_match, is_sets = is_sets_col,
      player_key = df$p2_key, player_name = df$p2_name, opp_key = df$p1_key,
      score_for = s2_n, score_against = s1_n,
      avg = a2_n, opp_avg = a1_n, won = s2_n > s1_n
    )
  ))
  dt <- dt[!is.na(player_key) & nzchar(player_key)]
  dt[, `:=`(
    days_ago = pmax(0, as.numeric(as_of_date - match_date)),
    approx_legs = pmax(1, data.table::fcoalesce(
      data.table::fifelse(is_sets, (score_for + score_against) * 4.0, score_for + score_against),
      6.0
    )),
    s_w = data.table::fcoalesce(unname(stage_w[tier]), 0.70),
    tier_prior = data.table::fcoalesce(unname(prior_3da_lut[tier]), 81.5),
    is_stage = tier %in% c("major_tv", "euro_tour"),
    is_pro_tier = tier %in% c("major_tv", "euro_tour", "players_championship"),
    opp_in_core = opp_key %in% pro_core_keys,
    valid_avg = !is.na(avg) & avg >= 40 & avg <= 135
  )]
  dt[, time_w := 0.35 * 0.5^(days_ago / (0.27 * half_life_days)) +
       0.65 * 0.5^(days_ago / (1.33 * half_life_days))]
  dt[, eff_w := time_w * approx_legs * s_w]

  # Pre-mask columns for pure C GForce aggregation (eliminates per-player R loops & table() calls)
  dt[, `:=`(
    .m365 = as.integer(days_ago <= 365),
    .m90 = as.integer(days_ago <= 90),
    .pro_i = as.integer(is_pro_tier),
    .eff_pro = data.table::fifelse(is_pro_tier, time_w, 0.0),
    .maj_i = as.integer(tier == "major_tv"),
    .stg_i = as.integer(is_stage),
    .core_i = as.numeric(opp_in_core),
    .won_i = as.numeric(won),
    .va_i = as.integer(valid_avg),
    .ew_va = data.table::fifelse(valid_avg, eff_w, 0.0),
    .ew_d_va = data.table::fifelse(valid_avg, eff_w * days_ago, 0.0),
    .ew_a_va = data.table::fifelse(valid_avg, eff_w * avg, 0.0),
    .w90 = data.table::fifelse(valid_avg & days_ago <= 90, approx_legs, 0.0),
    .wa90 = data.table::fifelse(valid_avg & days_ago <= 90, approx_legs * avg, 0.0),
    .w365 = data.table::fifelse(valid_avg & days_ago <= 365, approx_legs, 0.0),
    .wa365 = data.table::fifelse(valid_avg & days_ago <= 365, approx_legs * avg, 0.0),
    .ew_stg = data.table::fifelse(valid_avg & is_stage, eff_w, 0.0),
    .ewa_stg = data.table::fifelse(valid_avg & is_stage, eff_w * avg, 0.0),
    .ew_flr = data.table::fifelse(valid_avg & !is_stage, eff_w, 0.0),
    .ewa_flr = data.table::fifelse(valid_avg & !is_stage, eff_w * avg, 0.0),
    .tw_pr = time_w * tier_prior
  )]

  prior_legs <- DARTS_DEFAULTS$prior_legs_avg
  avg_summary <- dt[, .(
    player_name = player_name[.N],
    n_matches = .N,
    n_matches_365 = sum(.m365),
    n_matches_90 = sum(.m90),
    n_pro_matches = sum(.pro_i),
    .eff_pro_matches = sum(.eff_pro),
    .days_since_last = min(days_ago),
    .ew_d_sum = sum(.ew_d_va),
    n_major_matches = sum(.maj_i),
    n_stage_matches = sum(.stg_i),
    pct_core_opp = mean(.core_i, na.rm = TRUE),
    win_rate = mean(.won_i, na.rm = TRUE),
    eff_legs_total = sum(.ew_va),
    .ew_a_sum = sum(.ew_a_va),
    .w90_sum = sum(.w90),
    .wa90_sum = sum(.wa90),
    .w365_sum = sum(.w365),
    .wa365_sum = sum(.wa365),
    eff_legs_stage = sum(.ew_stg),
    .ewa_stg_sum = sum(.ewa_stg),
    eff_legs_floor = sum(.ew_flr),
    .ewa_flr_sum = sum(.ewa_flr),
    .tw_sum = sum(time_w),
    .tw_pr_sum = sum(.tw_pr),
    n_valid_avg = sum(.va_i)
  ), by = player_key]

  avg_summary[, `:=`(
    .eff_days_ago = data.table::fifelse(eff_legs_total > 0, .ew_d_sum / eff_legs_total, .days_since_last),
    raw_w_avg = data.table::fifelse(eff_legs_total > 0, .ew_a_sum / eff_legs_total, NA_real_),
    avg_90d = data.table::fifelse(.w90_sum > 0, .wa90_sum / .w90_sum, NA_real_),
    avg_365d = data.table::fifelse(.w365_sum > 0, .wa365_sum / .w365_sum, NA_real_),
    stage_w_avg = data.table::fifelse(eff_legs_stage > 0, .ewa_stg_sum / eff_legs_stage, NA_real_),
    floor_w_avg = data.table::fifelse(eff_legs_floor > 0, .ewa_flr_sum / eff_legs_floor, NA_real_),
    raw_tier_prior = data.table::fifelse(.tw_sum > 0, .tw_pr_sum / .tw_sum, 81.5)
  )]
  avg_summary[, c(".ew_d_sum", ".ew_a_sum", ".w90_sum", ".wa90_sum", ".w365_sum", ".wa365_sum",
                  ".ewa_stg_sum", ".ewa_flr_sum", ".tw_sum", ".tw_pr_sum") := NULL]

  # Separate C GForce sd() on valid_avg subset + fast grouped primary_tier (replaces 3,500+ table() calls)
  # Match-assign in place to preserve exact avg_summary row order (zero tie-break drift in itg_rank)
  sd_tbl <- dt[valid_avg == TRUE, .(avg_sd = if (.N >= 4L) stats::sd(avg) else NA_real_), by = player_key]
  pt_tbl <- dt[, .N, by = .(player_key, tier)][order(player_key, -N, tier), .(primary_tier = tier[1L]), by = player_key]
  avg_summary[, `:=`(
    avg_sd = sd_tbl$avg_sd[match(player_key, sd_tbl$player_key)],
    primary_tier = pt_tbl$primary_tier[match(player_key, pt_tbl$player_key)]
  )]

  replacement_3da <- 84.0
  avg_summary[, `:=`(
    pro_trust = pmin(1, n_pro_matches / 15, .eff_pro_matches / 6),
    .inact_decay = if (is.finite(inact_tau_days) && inact_tau_days > 0) {
      exp(-pmax(0, .days_since_last - inact_grace_days) / inact_tau_days)
    } else {
      1.0
    }
  )]
  avg_summary[, .base_prior_3da := pro_trust * raw_tier_prior +
    (1 - pro_trust) * pmin(raw_tier_prior, 84.5)]
  avg_summary[, player_prior_3da := data.table::fifelse(
    .base_prior_3da > replacement_3da,
    replacement_3da + (.base_prior_3da - replacement_3da) * .inact_decay,
    .base_prior_3da
  )]
  avg_summary[, c(".eff_pro_matches", ".days_since_last", ".inact_decay", ".base_prior_3da") := NULL]
  avg_summary[, `:=`(
    raw_avg_skill = data.table::fifelse(
      !is.na(raw_w_avg),
      (eff_legs_total * raw_w_avg + prior_legs * player_prior_3da) / (eff_legs_total + prior_legs),
      player_prior_3da
    ),
    vol_sd_3da = (n_valid_avg * data.table::fifelse(is.na(avg_sd), 5.7, avg_sd) + 30 * 5.7) / (n_valid_avg + 30)
  )]

  # v6 Pass 2: Opponent- & Tier-Adjusted 3DA (removes +1.55 pts per +10 opp 3DA
  # double-truncation bias and +0.50 pts quiet-floor Players Championship offset!)
  opp_mu_lut <- stats::setNames(avg_summary$raw_avg_skill, avg_summary$player_key)
  dt[, opp_mu := data.table::fcoalesce(unname(opp_mu_lut[opp_key]), 84.0)]
  dt[, adj_avg_m := avg - 0.155 * (opp_mu - 90.0) - data.table::fifelse(tier == "players_championship", 0.50, 0.0)]
  adj_sum <- dt[, .(
    adj_w_avg = {
      w <- eff_w[valid_avg]; a <- adj_avg_m[valid_avg]
      if (sum(w) > 0) sum(w * a) / sum(w) else NA_real_
    }
  ), by = player_key]
  avg_summary <- merge(avg_summary, adj_sum, by = "player_key", all.x = TRUE, sort = FALSE)

  avg_summary[, avg_skill_2h := data.table::fifelse(
      !is.na(adj_w_avg),
      (eff_legs_total * adj_w_avg + prior_legs * player_prior_3da) / (eff_legs_total + prior_legs),
      raw_avg_skill
    )]
  avg_summary[, stage_delta := data.table::fifelse(
      !is.na(stage_w_avg) & !is.na(floor_w_avg) & eff_legs_stage >= 20,
      (eff_legs_stage / (eff_legs_stage + 140)) * (stage_w_avg - floor_w_avg),
      0
    )]

  # Layer longitudinal Player-FE concave age curve (peak = 41.5, graceful 0 when DOB missing)
  dob_lut <- .parse_player_dob(player_dob)
  as_of_num <- as.numeric(as_of_date)
  dob_vec <- if (length(dob_lut) > 0L) unname(dob_lut[avg_summary$player_key]) else rep(NA_real_, nrow(avg_summary))
  avg_summary[, `:=`(
    age = ifelse(is.finite(dob_vec), (as_of_num - dob_vec) / 365.25, NA_real_),
    age_delta_3da = darts_age_curve_delta(
      age_now = ifelse(is.finite(dob_vec), (as_of_num - dob_vec) / 365.25, NA_real_),
      age_last = ifelse(is.finite(dob_vec), (as_of_num - .eff_days_ago - dob_vec) / 365.25, NA_real_),
      peak_age = age_peak,
      c_young = age_c_young,
      c_old = age_c_old
    )
  )]
  avg_summary[, avg_skill_2h := pmax(55.0, avg_skill_2h + age_delta_3da)]
  avg_summary[, .eff_days_ago := NULL]
  avg_summary[, avg_skill := avg_skill_2h]
  avg_summary[, stage_delta := pmax(-3, pmin(3, stage_delta))]

  if (isTRUE(use_kalman) && is.finite(kalman_weight) && kalman_weight > 0) {
    kw <- min(1.0, max(0.0, as.numeric(kalman_weight)))
    kal_tbl <- compute_kalman_3da(
      df,
      as_of_date = as_of_date,
      grace_days = inact_grace_days,
      tau_days = inact_tau_days,
      player_dob = player_dob,
      age_peak = age_peak,
      age_c_young = age_c_young,
      age_c_old = age_c_old
    )
    if (nrow(kal_tbl) > 0L) {
      avg_summary <- merge(avg_summary, data.table::as.data.table(kal_tbl), by = "player_key", all.x = TRUE, sort = FALSE)
      avg_summary[, avg_skill := data.table::fifelse(
        is.finite(kalman_3da),
        (1.0 - kw) * avg_skill_2h + kw * kalman_3da,
        avg_skill_2h
      )]
    }
  }

  stage_split_tbl <- compute_stage_split_eb(df, as_of_date = as_of_date)

  ratings <- tibble::as_tibble(avg_summary) |>
    dplyr::left_join(bt_tbl |> dplyr::select(player_key, bt_theta), by = "player_key") |>
    dplyr::left_join(stage_split_tbl |> dplyr::select(player_key, stage_split_eb), by = "player_key") |>
    dplyr::mutate(
      stage_split_eb = dplyr::coalesce(stage_split_eb, 0.0)
    )
  if (!is.null(elo_tbl)) {
    ratings <- ratings |>
      dplyr::left_join(elo_tbl |> dplyr::select(player_key, elo, elo_matches, last_match_date), by = "player_key")
  } else {
    last_dt <- dt[, .(last_match_date = max(match_date, na.rm = TRUE)), by = player_key]
    ratings <- ratings |>
      dplyr::left_join(tibble::as_tibble(last_dt), by = "player_key") |>
      dplyr::mutate(
        elo = 1500 + 250 * dplyr::coalesce(bt_theta, 0),
        elo_matches = n_matches
      )
  }

  # 3. Visit-by-visit PBP skills
  if (!is.null(match_pbp) && nrow(match_pbp) > 0L) {
    pbp_dt <- data.table::as.data.table(match_pbp)
    if (!("match_date" %in% names(pbp_dt))) {
      m_dates <- unique(dt[, .(match_id, match_date)])
      pbp_dt <- merge(pbp_dt, m_dates, by = "match_id", all.x = TRUE, sort = FALSE)
    }
    pbp_dt <- pbp_dt[!is.na(match_date) & match_date <= as_of_date]
    pbp_dt[, days_ago := pmax(0, as.numeric(as_of_date - match_date))]
    pbp_dt[, time_w := 0.50 * 0.5^(days_ago / (0.20 * half_life_days)) +
             0.50 * 0.5^(days_ago / (1.00 * half_life_days))]
    # Finishing CVA is a persistent trait (r = 0.692) with sparse per-match attempts;
    # use a slower 300d half-life instead of the 30d/150d scoring-form kernel
    pbp_dt[, time_w_co := 0.5^(days_ago / 300.0)]

    pbp_sum <- pbp_dt[, .(
      pbp_matches = .N,
      w_scoring_v = sum(time_w * n_scoring_visits, na.rm = TRUE),
      sum_w_scoring = sum(time_w * sum_scoring, na.rm = TRUE),
      w_first9_v = sum(time_w * n_first9, na.rm = TRUE),
      sum_w_first9 = sum(time_w * sum_first9, na.rm = TRUE),
      w_180 = sum(time_w * n_180, na.rm = TRUE),
      w_140p = sum(time_w * n_140_plus, na.rm = TRUE),
      w_100p = sum(time_w * n_100_plus, na.rm = TRUE),
      w_co_att = sum(time_w_co * co_attempts, na.rm = TRUE),
      w_co_hits = sum(time_w_co * co_hits, na.rm = TRUE),
      w_exp_co = sum(time_w_co * exp_co_hits, na.rm = TRUE),
      w_legs_started = if ("legs_started" %in% names(.SD)) sum(time_w * legs_started, na.rm = TRUE) else 0,
      w_holds = if ("holds" %in% names(.SD)) sum(time_w * holds, na.rm = TRUE) else 0,
      w_legs_rec = if ("legs_received" %in% names(.SD)) sum(time_w * legs_received, na.rm = TRUE) else 0,
      w_breaks = if ("breaks" %in% names(.SD)) sum(time_w * breaks, na.rm = TRUE) else 0,
      pbp_scoring_sd = if (any(!is.na(scoring_sd))) mean(scoring_sd, na.rm = TRUE) else NA_real_,
      avg_co_darts = if (any(!is.na(avg_co_darts))) mean(avg_co_darts, na.rm = TRUE) else NA_real_
    ), by = player_key]

    # Skill-conditioned Empirical Bayes priors anchored to each player's avg_skill
    # (prevents high-3DA pros with sparse PBP from shrinking to a flat ~89 / 4% / 60% tour average)
    skill_lut <- data.table::as.data.table(ratings[, c("player_key", "avg_skill")])
    pbp_sum <- merge(pbp_sum, skill_lut, by = "player_key", all.x = TRUE, sort = FALSE)
    pbp_sum[, avg_skill := data.table::fifelse(is.na(avg_skill), 88.0, avg_skill)]

    fit_skill_prior <- function(y_num, w_den, min_w, fallback_fn, lo, hi) {
      ok <- !is.na(pbp_sum$avg_skill) & w_den >= min_w & !is.na(y_num)
      if (sum(ok) >= 25L) {
        y_rate <- y_num[ok] / w_den[ok]
        fit_df <- data.frame(y = y_rate, avg_skill = pbp_sum$avg_skill[ok], w = w_den[ok])
        m <- tryCatch(stats::lm(y ~ avg_skill, data = fit_df, weights = w), error = function(e) NULL)
        if (!is.null(m) && is.finite(stats::coef(m)[["avg_skill"]])) {
          preds <- as.numeric(stats::predict(m, newdata = data.frame(avg_skill = pbp_sum$avg_skill)))
          return(pmin(hi, pmax(lo, preds)))
        }
      }
      pmin(hi, pmax(lo, fallback_fn(pbp_sum$avg_skill)))
    }

    p_sc   <- DARTS_DEFAULTS$prior_visits_scoring
    p_180  <- DARTS_DEFAULTS$prior_visits_180 %||% 180
    p_140p <- DARTS_DEFAULTS$prior_visits_140p %||% 80
    p_100p <- DARTS_DEFAULTS$prior_visits_100p %||% 50
    p_co   <- DARTS_DEFAULTS$prior_attempts_checkout

    pr_scoring <- fit_skill_prior(pbp_sum$sum_w_scoring, pbp_sum$w_scoring_v, 120,
                                  function(a) a + 4.5, 68, 118)
    pr_first9  <- fit_skill_prior(pbp_sum$sum_w_first9, pbp_sum$w_first9_v, 60,
                                  function(a) a + 5.5, 68, 122)
    pr_co      <- fit_skill_prior(pbp_sum$w_co_hits, pbp_sum$w_co_att, 40,
                                  function(a) 0.35 + 0.006 * (a - 88), 0.15, 0.55)
    pr_180     <- fit_skill_prior(pbp_sum$w_180, pbp_sum$w_scoring_v, 120,
                                  function(a) 0.045 + 0.0035 * (a - 88), 0.005, 0.14)
    pr_140p    <- fit_skill_prior(pbp_sum$w_140p, pbp_sum$w_scoring_v, 120,
                                  function(a) 0.21 + 0.010 * (a - 88), 0.04, 0.45)
    pr_100p    <- fit_skill_prior(pbp_sum$w_100p, pbp_sum$w_scoring_v, 120,
                                  function(a) 0.50 + 0.015 * (a - 88), 0.18, 0.78)
    pr_hold    <- fit_skill_prior(pbp_sum$w_holds, pbp_sum$w_legs_started, 25,
                                  function(a) 0.60 + 0.008 * (a - 88), 0.40, 0.78)
    pr_break   <- fit_skill_prior(pbp_sum$w_breaks, pbp_sum$w_legs_rec, 25,
                                  function(a) 0.40 + 0.008 * (a - 88), 0.20, 0.60)

    pbp_sum[, `:=`(
      scoring_skill = (sum_w_scoring + p_sc * pr_scoring) / (w_scoring_v + p_sc),
      first9_skill = (sum_w_first9 + p_sc * pr_first9) / (w_first9_v + p_sc),
      finishing_cva = (w_co_hits - w_exp_co) / (w_co_att + p_co),
      co_pct_skill = (w_co_hits + p_co * pr_co) / (w_co_att + p_co),
      rate_180 = (w_180 + p_180 * pr_180) / (w_scoring_v + p_180),
      rate_140_plus = (w_140p + p_140p * pr_140p) / (w_scoring_v + p_140p),
      rate_100_plus = (w_100p + p_100p * pr_100p) / (w_scoring_v + p_100p),
      hold_rate_eb = (w_holds + 30 * pr_hold) / (w_legs_started + 30),
      break_rate_eb = (w_breaks + 30 * pr_break) / (w_legs_rec + 30)
    )]

    ratings <- ratings |>
      dplyr::left_join(
        tibble::as_tibble(pbp_sum[, .(
          player_key, pbp_matches, w_scoring_v, w_co_att,
          scoring_skill, first9_skill, finishing_cva, co_pct_skill,
          rate_180, rate_140_plus, rate_100_plus,
          hold_rate_eb, break_rate_eb, pbp_scoring_sd, avg_co_darts
        )]),
        by = "player_key"
      )
  } else {
    ratings <- ratings |>
      dplyr::mutate(
        pbp_matches = 0L, w_scoring_v = 0, w_co_att = 0,
        scoring_skill = NA_real_, first9_skill = NA_real_,
        finishing_cva = 0, co_pct_skill = NA_real_,
        rate_180 = NA_real_, rate_140_plus = NA_real_, rate_100_plus = NA_real_,
        hold_rate_eb = NA_real_, break_rate_eb = NA_real_,
        pbp_scoring_sd = NA_real_, avg_co_darts = NA_real_
      )
  }

  # 4. Network-connectivity shrinkage for bt_theta & Elo + single-source-of-truth ITG rating
  active <- ratings |>
    dplyr::filter(eff_legs_total >= 50, n_pro_matches >= 10, !is.na(bt_theta), !is.na(elo), !is.na(avg_skill))
  if (nrow(active) >= 20L) {
    lm_bt_to_3da <- stats::lm(avg_skill ~ bt_theta, data = active)
    lm_3da_to_bt <- stats::lm(bt_theta ~ avg_skill, data = active)
    lm_elo_to_3da <- stats::lm(avg_skill ~ elo, data = active)
    lm_3da_to_elo <- stats::lm(elo ~ avg_skill, data = active)
    bt_from_avg <- as.numeric(stats::predict(lm_3da_to_bt, newdata = ratings))
    elo_from_avg <- as.numeric(stats::predict(lm_3da_to_elo, newdata = ratings))
  } else {
    lm_bt_to_3da <- NULL; lm_elo_to_3da <- NULL
    bt_from_avg <- (ratings$avg_skill - 88) * 0.10
    elo_from_avg <- 1500 + (ratings$avg_skill - 88) * 35
  }

  pro_conn <- pmin(1, sqrt(pmin(1, ratings$n_pro_matches / 12) * pmax(0.15, dplyr::coalesce(ratings$pct_core_opp, 0))))
  bt_raw <- dplyr::coalesce(ratings$bt_theta, bt_from_avg)
  elo_raw <- dplyr::coalesce(ratings$elo, elo_from_avg)

  ratings$bt_theta_raw <- bt_raw
  ratings$bt_theta <- pro_conn * bt_raw + (1 - pro_conn) * bt_from_avg
  ratings$elo_raw <- elo_raw
  ratings$elo <- pro_conn * elo_raw + (1 - pro_conn) * elo_from_avg
  ratings$pro_connectivity <- pro_conn

  bt_3da_equiv <- if (!is.null(lm_bt_to_3da)) {
    as.numeric(stats::predict(lm_bt_to_3da, newdata = ratings))
  } else {
    88 + ratings$bt_theta * 10
  }
  elo_3da_equiv <- if (!is.null(lm_elo_to_3da)) {
    as.numeric(stats::predict(lm_elo_to_3da, newdata = ratings))
  } else {
    88 + (ratings$elo - 1500) / 35
  }

  # Single-source-of-truth composite ITG rating (on 3DA-equivalent scale)
  major_exp_vec <- log1p(dplyr::coalesce(ratings$n_major_matches, 0))
  if (!is.null(leg_model) && isTRUE(leg_model$fitted) && (leg_model$b_avg + leg_model$b_bt) > 0) {
    bt_per_3da <- if (!is.null(lm_bt_to_3da)) 1 / max(1e-3, as.numeric(stats::coef(lm_bt_to_3da)[["bt_theta"]])) else 0.10
    w_a <- max(0, leg_model$b_avg)
    w_b <- max(0, leg_model$b_bt) * bt_per_3da
    w_c <- max(0, leg_model$b_cva %||% 0)
    w_s <- max(0, leg_model$b_stage %||% 0)
    w_m <- max(0, leg_model$b_major_exp %||% 0)
    tot_w <- max(1e-6, w_a + w_b)
    # Center major_exp around median active pro (~log1p(10) = 2.4) so 3DA scale stays anchored
    itg_raw <- (w_a * ratings$avg_skill + w_b * bt_3da_equiv +
                  w_c * dplyr::coalesce(ratings$finishing_cva, 0) +
                  w_s * dplyr::coalesce(ratings$stage_delta, 0) +
                  w_m * (major_exp_vec - 2.4)) / tot_w
  } else {
    itg_raw <- 0.50 * ratings$avg_skill + 0.50 * bt_3da_equiv
  }

  cross_tier_sd <- DARTS_DEFAULTS$cross_tier_rating_sd %||% 4.0
  ratings |>
    dplyr::mutate(
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      scoring_skill = dplyr::coalesce(scoring_skill, avg_skill + 4.0),
      first9_skill = dplyr::coalesce(first9_skill, avg_skill + 5.0),
      major_exp = major_exp_vec,
      bt_3da_equiv = bt_3da_equiv,
      elo_3da_equiv = elo_3da_equiv,
      itg_rating = as.numeric(itg_raw),
      rating_sd = sqrt(0.80^2 + (24.0^2) / pmax(20, eff_legs_total + 12) +
        (cross_tier_sd^2) * (1 - dplyr::coalesce(pro_connectivity, 0))^2)
    ) |>
    dplyr::arrange(dplyr::desc(itg_rating)) |>
    dplyr::mutate(itg_rank = dplyr::row_number())
}

#' Fit an orthogonal logistic leg-outcome model on historical leg PBP
#'
#' Models `logit(P(starter wins leg)) = b0 + b_avg * d_avg + b_bt * d_bt +
#' b_cva * d_cva + b_stage * d_stage + b_major_exp * d_major_exp` directly on
#' non-collinear raw skill differentials (using time-decayed Ridge Bradley-Terry).
#'
#' @param leg_data Optional tibble of legs with `starter_won` (0/1) and
#'   strictly pre-match differences `d_avg`, `d_bt`, `d_cva`, `d_stage`.
#' @param default_b_avg Default slope on `avg_skill` difference (~0.055).
#' @param default_b_bt Default slope on `bt_theta` difference (~0.55).
#' @param default_b_cva Default slope on `finishing_cva` difference (~0.0).
#' @param default_b_stage Default slope on `stage_delta` difference (~0.0).
#' @param default_b_major_exp Default slope on `log1p(n_major_matches)` difference (~0.0).
#' @param base_hold_logit Default intercept (`logit(0.60) = 0.405`).
#' @param match_form_sd Match-day random form SD on leg-logit scale (legs).
#' @param match_form_sd_sets Match-day random form SD on leg-logit scale (WC sets).
#' @param epistemic_scale Multiplier converting player `rating_sd` (in 3DA pts)
#'   into match-level epistemic logit SD (default `0.85`).
#' @param stage_split_beta Match-logit offset slope on `stage_split_eb`
#'   differential applied ONLY on TV/Euro stage matches (`is_stage = TRUE`,
#'   zero on floor/Players Championship). Defaults to `0.1022` (Wave 4 `D3`
#'   zero-Betfair Tune `< 2025-07-01` fit after decoupling `stage_split_eb`
#'   from `avg_skill`). Set to `0.0` to disable stage-split adjustment.
#' @return A list of class `"darts_leg_model"`.
#' @export
fit_leg_model <- function(leg_data = NULL,
                          default_b_avg = 0.055,
                          default_b_bt = 0.55,
                          default_b_cva = 0.0,
                          default_b_stage = 0.0,
                          default_b_major_exp = 0.0,
                          base_hold_logit = DARTS_DEFAULTS$base_hold_logit,
                          match_form_sd = 0.35,
                          match_form_sd_sets = 0.35,
                          epistemic_scale = 0.85,
                          stage_split_beta = 0.1022) {
  msd_legs <- suppressWarnings(as.numeric(match_form_sd %||% 0.35))[1L]
  if (!is.finite(msd_legs)) msd_legs <- 0.20
  msd_legs <- max(0.20, msd_legs)

  msd_sets <- suppressWarnings(as.numeric(match_form_sd_sets %||% 0.35))[1L]
  if (!is.finite(msd_sets)) msd_sets <- 0.30
  msd_sets <- max(0.30, msd_sets)

  if (!is.null(leg_data) && nrow(leg_data) >= 500L) {
    fit <- stats::glm(
      starter_won ~ d_avg + d_bt + d_cva + d_stage,
      data = leg_data,
      family = stats::binomial()
    )
    cf <- stats::coef(fit)
    cf[is.na(cf)] <- 0
    return(structure(
      list(
        b0 = unname(cf[["(Intercept)"]]),
        b_avg = max(0, unname(cf[["d_avg"]])),
        b_bt = max(0, unname(cf[["d_bt"]])),
        b_cva = max(0, unname(cf[["d_cva"]])),
        b_stage = max(0, unname(cf[["d_stage"]])),
        b_major_exp = max(0, default_b_major_exp),
        match_form_sd = msd_legs,
        match_form_sd_sets = msd_sets,
        epistemic_scale = epistemic_scale,
        stage_split_beta = as.numeric(stage_split_beta),
        n_obs = nrow(leg_data),
        fitted = TRUE,
        glm = fit
      ),
      class = "darts_leg_model"
    ))
  }

  structure(
    list(
      b0 = base_hold_logit,
      b_avg = default_b_avg,
      b_bt = default_b_bt,
      b_cva = default_b_cva,
      b_stage = default_b_stage,
      b_major_exp = max(0, default_b_major_exp),
      match_form_sd = msd_legs,
      match_form_sd_sets = msd_sets,
      epistemic_scale = epistemic_scale,
      stage_split_beta = as.numeric(stage_split_beta),
      n_obs = 0L,
      fitted = FALSE,
      glm = NULL
    ),
    class = "darts_leg_model"
  )
}

#' Predict leg hold probabilities and bull-off probability from orthogonal skills
#'
#' @param p1_avg,p2_avg Numeric vectors of `avg_skill`.
#' @param p1_bt,p2_bt Optional numeric vectors of `bt_theta` (Ridge Bradley-Terry).
#' @param p1_cva,p2_cva Optional numeric vectors of `finishing_cva`.
#' @param p1_stage,p2_stage Optional numeric vectors of `stage_delta`.
#' @param p1_major_exp,p2_major_exp Optional numeric vectors of `log1p(n_major_matches)`.
#' @param model A `"darts_leg_model"` object from [fit_leg_model()].
#' @param form_shock Optional numeric vector of match-day form shock on leg-logit scale.
#' @param bull_slope Log-odds slope for bull-off advantage per unit leg-logit edge.
#' @return A list with `p_hold_1`, `p_hold_2`, `p_bull_1`, `eta_skill`.
#' @export
predict_leg_probs <- function(p1_avg,
                              p2_avg,
                              p1_bt = NULL,
                              p2_bt = NULL,
                              p1_cva = NULL,
                              p2_cva = NULL,
                              p1_stage = NULL,
                              p2_stage = NULL,
                              p1_major_exp = NULL,
                              p2_major_exp = NULL,
                              model = fit_leg_model(),
                              form_shock = 0,
                              bull_slope = 0.22) {
  d_avg <- p1_avg - p2_avg
  d_bt  <- if (!is.null(p1_bt) && !is.null(p2_bt)) (p1_bt - p2_bt) else 0
  d_cva <- if (!is.null(p1_cva) && !is.null(p2_cva)) (p1_cva - p2_cva) else 0
  d_stg <- if (!is.null(p1_stage) && !is.null(p2_stage)) (p1_stage - p2_stage) else 0
  d_maj <- if (!is.null(p1_major_exp) && !is.null(p2_major_exp)) (p1_major_exp - p2_major_exp) else 0

  b_maj <- model$b_major_exp %||% 0
  eta_sc <- model$eta_scale %||% 1.0
  eta_skill <- eta_sc * (model$b_avg * d_avg + model$b_bt * d_bt +
    model$b_cva * d_cva + model$b_stage * d_stg + b_maj * d_maj) + form_shock

  p_hold_1 <- stats::plogis(model$b0 + eta_skill)
  p_hold_2 <- stats::plogis(model$b0 - eta_skill)
  p_bull_1 <- pmin(0.60, pmax(0.40, stats::plogis(bull_slope * eta_skill)))

  list(p_hold_1 = p_hold_1, p_hold_2 = p_hold_2, p_bull_1 = p_bull_1, eta_skill = eta_skill)
}

# Internal helper: strict chronological round rank within a tournament
# (Prelim/L128/R1 = 1 < L96/L64/R2 = 2 < Last 48 = 3 < Last 32 = 4 <
#  Last 16 = 5 < QF = 6 < SF = 7 < Final = 8; unknown = 0L)
.darts_round_ord <- function(r) {
  if (is.null(r)) return(integer(0))
  if (is.numeric(r)) {
    v <- suppressWarnings(as.integer(r))
    v[is.na(v) | v < 0L] <- 0L
    return(v)
  }
  rl <- tolower(trimws(as.character(r)))
  out <- integer(length(rl))
  out[grepl("prelim|qualif|last 128|l128|round 1|\\br1\\b|group", rl)] <- 1L
  out[grepl("last 96|l96|last 64|l64|round 2|\\br2\\b", rl)] <- 2L
  out[grepl("last 48|\\bl48\\b", rl)] <- 3L
  out[grepl("last 32|\\bl32\\b|round 3|\\br3\\b", rl)] <- 4L
  out[grepl("last 16|\\bl16\\b|round 4|\\br4\\b", rl)] <- 5L
  out[grepl("quarter|\\bqf\\b", rl)] <- 6L
  out[grepl("semi|\\bsf\\b", rl)] <- 7L
  out[grepl("^final$|grand final|\\bfinal\\b", rl) & !grepl("quarter|semi", rl)] <- 8L
  out
}

#' Apply Within-Tournament Live 3DA Momentum to Player Ratings
#'
#' Updates each player's `avg_skill` using completed matches from the current
#' tournament (e.g. Friday/Saturday European Tour rounds and earlier Sunday
#' same-day rounds before QF/SF/Final pricing, or earlier World Championship
#' rounds). Supports strictly causal same-day prior-round filtering via
#' `round_ord < current_round_ord` (`Last 48 < Last 32 < Last 16 < QF < SF < Final`)
#' and opponent/DIDO-adjusted `avg_clean`.
#'
#' The adjustment uses shrinkage `weight * (n / (n + 1)) * (live_avg - pre_avg_skill)`
#' clamped to `[-cap, +cap]` (defaults: `weight = 0.22`, `cap = 2.5`), filtering
#' out anomalous/missing 3DAs outside `[45, 135]`.
#'
#' @param ratings Tibble of pre-tournament player ratings containing `player_key`
#'   and `avg_skill`.
#' @param completed_results Data frame of completed matches in the current event
#'   with columns `p1_key`, `p2_key`, `p1_avg`, `p2_avg` (or `player1`, `player2`
#'   which are normalized via [make_player_key()]), and optionally `match_date`,
#'   `round`, `round_ord`, `tournament`.
#' @param weight Shrinkage multiplier on the within-tournament 3DA residual
#'   (default `0.22`).
#' @param cap Symmetric cap in 3DA points on `live_delta` (default `2.5`).
#' @param current_date Optional target match `Date`. When provided alongside
#'   `completed_results$match_date`, enforces strict causality: keeps matches
#'   with `match_date < current_date`, or same-day matches strictly prior in
#'   round order (`match_date == current_date & round_ord > 0 & round_ord < current_round_ord`),
#'   within `max_days_back` days.
#' @param current_round Optional target match round label (e.g. `"Quarter-finals"`,
#'   `"SF"`, `"Final"`) or integer round rank used to derive `current_round_ord`.
#' @param current_round_ord Optional explicit integer round rank of the target
#'   match (`Last 48 = 3 < Last 32 = 4 < Last 16 = 5 < QF = 6 < SF = 7 < Final = 8`).
#' @param max_days_back Maximum calendar-day lookback window when `current_date`
#'   is supplied (default `21L`).
#' @param opp_adjust Logical; if `TRUE` (default), applies opponent-3DA
#'   adjustment `-0.155 * (opp_adj - 90.0)` alongside the DIDO `+7.8` offset
#'   to produce `avg_clean` (coalescing missing/invalid opponent 3DA to neutral
#'   `90.0`).
#' @return `ratings` with updated `avg_skill`, plus `pre_avg_skill`, `live_n`,
#'   `live_avg`, and `live_delta` columns.
#' @export
apply_live_tournament_momentum <- function(ratings,
                                           completed_results = NULL,
                                           weight = 0.22,
                                           cap = 2.5,
                                           current_date = NULL,
                                           current_round = NULL,
                                           current_round_ord = NULL,
                                           max_days_back = 21L,
                                           opp_adjust = TRUE) {
  out <- tibble::as_tibble(ratings)
  if (!("pre_avg_skill" %in% names(out))) {
    out$pre_avg_skill <- out$avg_skill
  }
  out$live_n <- 0L
  out$live_avg <- NA_real_
  out$live_delta <- 0.0

  if (is.null(completed_results) || nrow(completed_results) == 0L) {
    return(out)
  }

  cr <- tibble::as_tibble(completed_results)
  if (!("p1_key" %in% names(cr)) && "player1" %in% names(cr)) {
    cr$p1_key <- make_player_key(normalize_player_name(cr$player1))
  }
  if (!("p2_key" %in% names(cr)) && "player2" %in% names(cr)) {
    cr$p2_key <- make_player_key(normalize_player_name(cr$player2))
  }
  if (!all(c("p1_key", "p2_key", "p1_avg", "p2_avg") %in% names(cr))) {
    return(out)
  }

  # Strict causal date + same-day prior-round filtering
  cur_r_ord <- if (!is.null(current_round_ord)) {
    suppressWarnings(as.integer(current_round_ord)[1L])
  } else if (!is.null(current_round)) {
    .darts_round_ord(current_round)[1L]
  } else {
    NA_integer_
  }
  cr_r_ord <- if ("round_ord" %in% names(cr)) {
    v <- suppressWarnings(as.integer(cr$round_ord))
    v[is.na(v) | v < 0L] <- 0L
    v
  } else if ("round" %in% names(cr)) {
    .darts_round_ord(cr$round)
  } else {
    rep(0L, nrow(cr))
  }

  if (!is.null(current_date) && "match_date" %in% names(cr)) {
    cur_d <- as.Date(current_date)[1L]
    cr_d <- suppressWarnings(as.Date(cr$match_date))
    can_same_day <- !is.na(cur_r_ord) && cur_r_ord > 0L
    keep <- !is.na(cr_d) &
      (as.numeric(cur_d - cr_d) <= as.numeric(max_days_back)) &
      (cr_d < cur_d | (can_same_day & cr_d == cur_d & cr_r_ord > 0L & cr_r_ord < cur_r_ord))
    cr <- cr[keep, , drop = FALSE]
  } else if (!is.na(cur_r_ord) && cur_r_ord > 0L) {
    keep <- !is.na(cr_r_ord) & cr_r_ord > 0L & cr_r_ord < cur_r_ord
    cr <- cr[keep, , drop = FALSE]
  }

  if (nrow(cr) == 0L) {
    return(out)
  }

  dido_add <- if ("tournament" %in% names(cr)) {
    ifelse(as.character(cr$tournament) %in% DARTS_DEFAULTS$dido_tournaments,
           DARTS_DEFAULTS$dido_avg_offset, 0.0)
  } else {
    rep(0.0, nrow(cr))
  }

  a1_raw <- suppressWarnings(as.numeric(cr$p1_avg))
  a2_raw <- suppressWarnings(as.numeric(cr$p2_avg))
  a1_adj <- ifelse(is.finite(a1_raw) & a1_raw >= 45 & a1_raw <= 135, a1_raw + dido_add, NA_real_)
  a2_adj <- ifelse(is.finite(a2_raw) & a2_raw >= 45 & a2_raw <= 135, a2_raw + dido_add, NA_real_)

  if (isTRUE(opp_adjust)) {
    a1_clean <- a1_adj - 0.155 * (ifelse(is.finite(a2_adj), a2_adj, 90.0) - 90.0)
    a2_clean <- a2_adj - 0.155 * (ifelse(is.finite(a1_adj), a1_adj, 90.0) - 90.0)
  } else {
    a1_clean <- a1_adj
    a2_clean <- a2_adj
  }

  live_avgs <- dplyr::bind_rows(
    tibble::tibble(player_key = as.character(cr$p1_key), avg = a1_clean),
    tibble::tibble(player_key = as.character(cr$p2_key), avg = a2_clean)
  ) |>
    dplyr::filter(!is.na(player_key), nzchar(player_key), is.finite(avg)) |>
    dplyr::group_by(player_key) |>
    dplyr::summarise(
      live_n_new = dplyr::n(),
      live_avg_new = mean(avg),
      .groups = "drop"
    )

  if (nrow(live_avgs) == 0L) {
    return(out)
  }

  out |>
    dplyr::left_join(live_avgs, by = "player_key") |>
    dplyr::mutate(
      live_n = dplyr::coalesce(as.integer(live_n_new), 0L),
      live_avg = live_avg_new,
      live_delta = dplyr::if_else(
        !is.na(live_avg_new) & is.finite(pre_avg_skill),
        pmax(-abs(cap), pmin(abs(cap), weight * (live_n / (live_n + 1)) * (live_avg_new - pre_avg_skill))),
        0.0
      ),
      avg_skill = pre_avg_skill + live_delta
    ) |>
    dplyr::select(-live_n_new, -live_avg_new)
}

#' Predict exact (form + epistemic variance integrated) match win probability
#'
#' @param player1,player2 Character player names.
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param format `"sets"` or `"legs"`.
#' @param first_to Sets (if `format = "sets"`) or legs (if `format = "legs"`) to win.
#' @param first_to_legs Legs per set (only used when `format = "sets"`, default `3L`).
#' @param tiebreak_deciding_set Logical; deciding-set tie-break rule.
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param default_avg Fallback `avg_skill` if a player is unseen (default `83.0`).
#' @param default_bt Fallback `bt_theta` if a player is unseen (default `-0.35`).
#' @param default_sd Fallback `rating_sd` if a player is unseen (default `4.5`).
#' @param completed_results Optional data frame of earlier completed matches from
#'   the same tournament (e.g. Friday/Saturday European Tour matches or earlier
#'   same-day Sunday rounds) passed to [apply_live_tournament_momentum()] before
#'   pricing.
#' @param stage_split_beta Optional match-logit offset slope applied to
#'   `stage_split_eb` differential via [adjust_darts_stage_split()] ONLY when
#'   `is_stage` is `TRUE` (strictly zero on floor/Players Championship).
#'   Defaults to `NULL` (uses `model$stage_split_beta %||% 0.0`).
#' @param is_stage Logical; if `TRUE` (default for live TV/Euro stage markets),
#'   applies tier-conditioned `stage_split_eb` adjustment; if `FALSE` (floor /
#'   Players Championship), skips `stage_split_eb` cleanly. Overridden when
#'   `tier` is explicitly supplied.
#' @param tier Optional tour tier string (e.g. `"major_tv"`, `"euro_tour"`,
#'   `"players_championship"`). When supplied, sets stage conditioning to `TRUE`
#'   for TV/Euro/World Series tiers and `FALSE` for floor tiers.
#' @param current_date Optional target match `Date` forwarded to
#'   [apply_live_tournament_momentum()] for strictly causal same-day filtering.
#' @param current_round Optional target match round label or integer rank
#'   forwarded to [apply_live_tournament_momentum()].
#' @return A 1-row tibble with ratings, hold probabilities, `p_win_1`, `p_win_2`,
#'   `fair_odds_1`, `fair_odds_2`.
#' @export
predict_match <- function(player1,
                          player2,
                          ratings,
                          format = c("sets", "legs"),
                          first_to = 3L,
                          first_to_legs = 3L,
                          tiebreak_deciding_set = TRUE,
                          model = fit_leg_model(),
                          default_avg = 83.0,
                          default_bt = -0.35,
                          default_sd = 4.5,
                          completed_results = NULL,
                          stage_split_beta = NULL,
                          is_stage = TRUE,
                          tier = NULL,
                          current_date = NULL,
                          current_round = NULL) {
  format <- match.arg(format)
  if (!is.null(completed_results) && nrow(completed_results) > 0L) {
    ratings <- apply_live_tournament_momentum(
      ratings,
      completed_results,
      current_date = current_date,
      current_round = current_round
    )
  }
  k1 <- make_player_key(normalize_player_name(player1))
  k2 <- make_player_key(normalize_player_name(player2))

  r1 <- ratings[ratings$player_key == k1, , drop = FALSE]
  r2 <- ratings[ratings$player_key == k2, , drop = FALSE]

  avg1 <- if (nrow(r1) > 0L && !is.na(r1$avg_skill[1])) r1$avg_skill[1] else default_avg
  avg2 <- if (nrow(r2) > 0L && !is.na(r2$avg_skill[1])) r2$avg_skill[1] else default_avg
  bt1  <- if (nrow(r1) > 0L && "bt_theta" %in% names(r1) && !is.na(r1$bt_theta[1])) r1$bt_theta[1] else default_bt
  bt2  <- if (nrow(r2) > 0L && "bt_theta" %in% names(r2) && !is.na(r2$bt_theta[1])) r2$bt_theta[1] else default_bt
  cva1 <- if (nrow(r1) > 0L && !is.na(r1$finishing_cva[1])) r1$finishing_cva[1] else 0
  cva2 <- if (nrow(r2) > 0L && !is.na(r2$finishing_cva[1])) r2$finishing_cva[1] else 0
  stg1 <- if (nrow(r1) > 0L && "stage_delta" %in% names(r1) && !is.na(r1$stage_delta[1])) r1$stage_delta[1] else 0
  stg2 <- if (nrow(r2) > 0L && "stage_delta" %in% names(r2) && !is.na(r2$stage_delta[1])) r2$stage_delta[1] else 0
  ss1  <- if (nrow(r1) > 0L && "stage_split_eb" %in% names(r1) && is.finite(r1$stage_split_eb[1])) r1$stage_split_eb[1] else 0
  ss2  <- if (nrow(r2) > 0L && "stage_split_eb" %in% names(r2) && is.finite(r2$stage_split_eb[1])) r2$stage_split_eb[1] else 0
  maj1 <- if (nrow(r1) > 0L && "major_exp" %in% names(r1) && !is.na(r1$major_exp[1])) r1$major_exp[1] else 0
  maj2 <- if (nrow(r2) > 0L && "major_exp" %in% names(r2) && !is.na(r2$major_exp[1])) r2$major_exp[1] else 0
  sd1  <- if (nrow(r1) > 0L && "rating_sd" %in% names(r1) && !is.na(r1$rating_sd[1])) r1$rating_sd[1] else default_sd
  sd2  <- if (nrow(r2) > 0L && "rating_sd" %in% names(r2) && !is.na(r2$rating_sd[1])) r2$rating_sd[1] else default_sd
  itg1 <- if (nrow(r1) > 0L && !is.na(r1$itg_rating[1])) r1$itg_rating[1] else default_avg
  itg2 <- if (nrow(r2) > 0L && !is.na(r2$itg_rating[1])) r2$itg_rating[1] else default_avg

  vol1 <- if (nrow(r1) > 0L && "vol_sd_3da" %in% names(r1) && is.finite(r1$vol_sd_3da[1])) {
    r1$vol_sd_3da[1]
  } else if (nrow(r1) > 0L && "vol_sd" %in% names(r1) && is.finite(r1$vol_sd[1])) {
    r1$vol_sd[1]
  } else {
    5.8
  }
  vol2 <- if (nrow(r2) > 0L && "vol_sd_3da" %in% names(r2) && is.finite(r2$vol_sd_3da[1])) {
    r2$vol_sd_3da[1]
  } else if (nrow(r2) > 0L && "vol_sd" %in% names(r2) && is.finite(r2$vol_sd[1])) {
    r2$vol_sd[1]
  } else {
    5.8
  }
  vol_mult <- sqrt(0.5 * (vol1^2 + vol2^2)) / 5.8

  lp0 <- predict_leg_probs(avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, maj1, maj2, model = model)
  ft_int <- as.integer(first_to)
  msd_base <- if (format == "sets") {
    msd_s_raw <- suppressWarnings(as.numeric(model$match_form_sd_sets %||% model$match_form_sd %||% 0.30))[1L]
    if (!is.finite(msd_s_raw)) msd_s_raw <- 0.30
    max(0.30, msd_s_raw) * (3 / max(3, ft_int))^0.175 * vol_mult
  } else {
    msd_l_raw <- suppressWarnings(as.numeric(model$match_form_sd %||% 0.20))[1L]
    if (!is.finite(msd_l_raw)) msd_l_raw <- 0.20
    max(0.20, msd_l_raw) * (6 / max(6, ft_int))^0.12 * vol_mult
  }
  ep_sc <- model$epistemic_scale %||% 0.85
  eta_sc <- model$eta_scale %||% 1.0
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc
  msd_tot <- sqrt(msd_base^2 + (ep_sc * eta_per_3da)^2 * (sd1^2 + sd2^2))

  p1 <- prob_match_integrated(
    eta_skill = lp0$eta_skill,
    b0 = model$b0,
    match_form_sd = msd_tot,
    format = format,
    first_to = as.integer(first_to),
    first_to_legs = as.integer(first_to_legs),
    p_bull_1 = lp0$p_bull_1,
    tiebreak_deciding_set = tiebreak_deciding_set
  )

  stage_active <- if (!is.null(tier)) {
    tolower(trimws(as.character(tier)[1L])) %in% c("major_tv", "euro_tour", "world_series", "tv", "stage")
  } else {
    isTRUE(is_stage)
  }
  ss_beta <- if (isTRUE(stage_active)) {
    if (!is.null(stage_split_beta)) as.numeric(stage_split_beta) else (model$stage_split_beta %||% 0.0)
  } else {
    0.0
  }
  if (is.finite(ss_beta) && ss_beta != 0.0) {
    p1 <- adjust_darts_stage_split(p1, stage_split_1 = ss1, stage_split_2 = ss2, stage_split_beta = ss_beta)
  }

  tibble::tibble(
    player1 = normalize_player_name(player1),
    player2 = normalize_player_name(player2),
    rating_1 = itg1,
    rating_2 = itg2,
    p_hold_1 = lp0$p_hold_1,
    p_hold_2 = lp0$p_hold_2,
    p_bull_1 = lp0$p_bull_1,
    p_win_1 = p1,
    p_win_2 = 1 - p1,
    fair_odds_1 = 1 / p1,
    fair_odds_2 = 1 / (1 - p1)
  )
}

#' Adjust Darts Match Win Probability for Harmonic-EB Stage vs Floor 3DA Split
#'
#' Applies the orientation-antisymmetric match-logit offset for `stage_split_eb`
#' (`A1b: stage_split_eb` from `data-raw/08i_expA_match_odds_physics.R`).
#' Calibrated strictly on pre-2025-07-01 TV/Euro/Set match outcomes (`n = 3,911`,
#' zero Betfair odds): Ridge(25) `beta = 0.0779` (MLE `0.0803`, `z = +2.21`,
#' `p = 0.027`). Across 12-fold strict expanding WF (`n = 1,263`), flips Match
#' Odds vs Betfair Close from `+0.00201` to `-0.00028` LL (`+6.30%` Cap <= 8 ROI).
#'
#' Guaranteed orientation-antisymmetric (`P(A, B) + P(B, A) == 1.0`).
#'
#' @param p_win_1 Baseline pre-match win probability for Player 1 in `(0, 1)`.
#' @param stage_split_1,stage_split_2 Numeric vectors of `stage_split_eb` from
#'   [compute_stage_split_eb()] or [estimate_player_ratings()] (default `0.0`).
#' @param stage_split_beta Match-logit slope on `(stage_split_1 - stage_split_2)`
#'   (default `0.1022`, Wave 4 `D3` Tune `< 2025-07-01` zero-Betfair calibration).
#' @param cap Symmetric log-odds shift cap (default `0.80`).
#' @return Adjusted win probability for Player 1 in `(0, 1)`.
#' @export
adjust_darts_stage_split <- function(p_win_1,
                                     stage_split_1 = 0.0,
                                     stage_split_2 = 0.0,
                                     stage_split_beta = 0.1022,
                                     cap = 0.80) {
  p0 <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(p_win_1)))
  s1 <- ifelse(is.finite(stage_split_1), as.numeric(stage_split_1), 0.0)
  s2 <- ifelse(is.finite(stage_split_2), as.numeric(stage_split_2), 0.0)
  shift <- pmax(-abs(cap), pmin(abs(cap), as.numeric(stage_split_beta) * (s1 - s2)))
  stats::plogis(stats::qlogis(p0) + shift)
}

#' Adjust Darts Match Win Probability for Schedule Fatigue & On-Site Stage Acclimation
#'
#' Applies the strictly-causal, calendar-day schedule adjustment validated across
#' `n = 1,388` expanding OOS matches (`2023-2026`, Model v7 standalone
#' `LL 0.61956 -> 0.61854`, `dLL = -0.00102`):
#' \enumerate{
#'   \item Back-to-back turnaround fatigue (`b2b2_diff = is_b2b_p1 - is_b2b_p2`,
#'     where `is_b2b = 1` if the player competed on a prior calendar day within
#'     `<= 2` days; negative across all 4 OOS seasons `2023-2026`).
#'   \item On-site tournament acclimation (`prior_tourn_days_diff = pdays_p1 - pdays_p2`,
#'     number of strictly earlier calendar days already played in the same
#'     tournament, capped at `4`). Players arriving directly from another event
#'     (`b2b2 = 1, pdays = 0`) take the full fatigue penalty, while players
#'     already dialed in on the same TV stage (`b2b2 = 1, pdays >= 1`) offset
#'     part of the turnaround cost.
#' }
#'
#' Guaranteed orientation-antisymmetric (`P(A, B) + P(B, A) == 1.0`).
#'
#' @param p_win_1 Baseline pre-match win probability for Player 1 in `(0, 1)`.
#' @param b2b2_diff Player 1 minus Player 2 back-to-back indicator in `[-1, 1]`
#'   (default `0.0`).
#' @param prior_tourn_days_diff Player 1 minus Player 2 prior calendar days
#'   already played in the same tournament (default `0.0`, clamped to `[-4, 4]`).
#' @param b2b2_beta Log-odds penalty per unit `b2b2_diff` (default `-0.35`).
#' @param pdays_beta Log-odds boost per unit `prior_tourn_days_diff` (default `0.20`).
#' @return Adjusted win probability for Player 1 in `(0, 1)`.
#' @export
adjust_darts_schedule_context <- function(p_win_1,
                                          b2b2_diff = 0.0,
                                          prior_tourn_days_diff = 0.0,
                                          b2b2_beta = -0.35,
                                          pdays_beta = 0.20) {
  p0 <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(p_win_1)))
  b2b <- ifelse(is.finite(b2b2_diff), pmax(-1.0, pmin(1.0, as.numeric(b2b2_diff))), 0.0)
  pdy <- ifelse(is.finite(prior_tourn_days_diff), pmax(-4.0, pmin(4.0, as.numeric(prior_tourn_days_diff))), 0.0)
  shift <- pmax(-0.50, pmin(0.50, b2b2_beta * b2b + pdays_beta * pdy))
  stats::plogis(stats::qlogis(p0) + shift)
}
