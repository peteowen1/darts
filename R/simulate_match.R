#' Exact Dynamic Programming and Vectorized Monte Carlo Darts Match Engines
#'
#' Computes exact leg-by-leg and set-by-set match win probabilities using
#' dynamic programming, and provides fast vectorized Monte Carlo simulators
#' supporting PDC World Championship tie-break and bull-off mechanics.
#'
#' @name simulate-match
NULL

#' Exact probability Player 1 wins a single set (or leg-format match)
#'
#' Computes the exact probability via dynamic programming that Player 1 wins
#' a leg race given hold probabilities `p_hold_1` (P1 wins when throwing first)
#' and `p_hold_2` (P2 wins when throwing first). Throw alternates every leg.
#'
#' Supports PDC World Championship deciding-set tie-break rules: win by 2 clear
#' legs once `first_to_legs` is reached, with a sudden-death leg at
#' `(sudden_death_at, sudden_death_at)` decided by a bull-off (`p_bull_1`).
#'
#' @param p_hold_1 Probability Player 1 holds throw (wins leg when throwing first).
#' @param p_hold_2 Probability Player 2 holds throw (wins leg when throwing first).
#' @param first_to_legs Legs required to win (e.g., `3L` for a PDC set, `6L` for
#'   a best-of-11 Players Championship match).
#' @param p1_starts Logical; `TRUE` if Player 1 throws first in leg 1.
#' @param tiebreak Logical; if `TRUE`, win by 2 clear legs up to `sudden_death_at`.
#' @param sudden_death_at Integer; tied leg score triggering sudden death
#'   (default `5L`, i.e., 5-5 -> 11th deciding leg in PDC World Championship).
#' @param p_bull_1 Probability Player 1 throws first in a sudden-death bull-off leg.
#' @return Numeric scalar probability in `[0, 1]`.
#' @export
prob_set_exact <- function(p_hold_1,
                           p_hold_2,
                           first_to_legs = 3L,
                           p1_starts = TRUE,
                           tiebreak = FALSE,
                           sudden_death_at = 5L,
                           p_bull_1 = 0.5) {
  n_vec <- max(length(p_hold_1), length(p_hold_2), length(p_bull_1))
  if (length(p_hold_1) != n_vec) p_hold_1 <- rep_len(p_hold_1, n_vec)
  if (length(p_hold_2) != n_vec) p_hold_2 <- rep_len(p_hold_2, n_vec)
  if (length(p_bull_1) != n_vec) p_bull_1 <- rep_len(p_bull_1, n_vec)

  p1_on_throw <- p_hold_1
  p1_on_break <- 1 - p_hold_2
  n <- as.integer(first_to_legs)
  one_v <- rep(1, n_vec)
  zero_v <- numeric(n_vec)

  if (!tiebreak) {
    # Vectorized DP: dp[[l1 * stride + l2 + 1L]] = P(P1 wins from state (l1, l2))
    stride <- n + 1L
    dp <- vector("list", stride * stride)
    for (l2 in 0:(n - 1L)) dp[[n * stride + l2 + 1L]] <- one_v
    for (l1 in 0:(n - 1L)) dp[[l1 * stride + n + 1L]] <- zero_v

    for (l1 in (n - 1L):0L) {
      for (l2 in (n - 1L):0L) {
        p1_serves <- ((l1 + l2) %% 2L == 0L) == p1_starts
        p <- if (p1_serves) p1_on_throw else p1_on_break
        dp[[l1 * stride + l2 + 1L]] <-
          p * dp[[(l1 + 1L) * stride + l2 + 1L]] +
          (1 - p) * dp[[l1 * stride + (l2 + 1L) + 1L]]
      }
    }
    return(dp[[1L]])
  }

  # Tie-break deciding set: win by 2 clear legs, sudden death at (sd, sd)
  sd <- as.integer(sudden_death_at)
  max_l <- sd + 1L
  stride <- max_l + 1L
  dp <- vector("list", stride * stride)

  # Terminal states & sudden death at (sd, sd)
  p_sd <- p_bull_1 * p1_on_throw + (1 - p_bull_1) * p1_on_break
  dp[[sd * stride + sd + 1L]] <- p_sd

  # Fill backward by total legs played k = l1 + l2
  for (k in (2L * sd - 1L):0L) {
    l1_min <- max(0L, k - sd)
    l1_max <- min(sd, k)
    for (l1 in l1_min:l1_max) {
      l2 <- k - l1
      # Check if already terminal
      if (l1 >= n && (l1 - l2) >= 2L) {
        dp[[l1 * stride + l2 + 1L]] <- one_v
        next
      }
      if (l2 >= n && (l2 - l1) >= 2L) {
        dp[[l1 * stride + l2 + 1L]] <- zero_v
        next
      }
      # Next states
      v_win <- if ((l1 + 1L) >= n && ((l1 + 1L) - l2) >= 2L) one_v else dp[[(l1 + 1L) * stride + l2 + 1L]]
      v_los <- if ((l2 + 1L) >= n && ((l2 + 1L) - l1) >= 2L) zero_v else dp[[l1 * stride + (l2 + 1L) + 1L]]
      p1_serves <- (k %% 2L == 0L) == p1_starts
      p <- if (p1_serves) p1_on_throw else p1_on_break
      dp[[l1 * stride + l2 + 1L]] <- p * v_win + (1 - p) * v_los
    }
  }
  dp[[1L]]
}

#' Exact probability Player 1 wins a leg-format match (with bull-off)
#'
#' @inheritParams prob_set_exact
#' @param p_bull_1 Probability Player 1 wins the pre-match bull-off and throws first.
#' @return Numeric scalar probability in `[0, 1]`.
#' @export
prob_match_legs_exact <- function(p_hold_1,
                                  p_hold_2,
                                  first_to_legs = 6L,
                                  p_bull_1 = 0.5) {
  p_if_1 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs = first_to_legs,
                           p1_starts = TRUE, tiebreak = FALSE)
  p_if_2 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs = first_to_legs,
                           p1_starts = FALSE, tiebreak = FALSE)
  p_bull_1 * p_if_1 + (1 - p_bull_1) * p_if_2
}

#' Exact probability Player 1 wins a set-format PDC match
#'
#' Models alternating set starters (winner of bull-off throws first in odd sets;
#' opponent throws first in even sets) and optional PDC World Championship
#' deciding-set tie-break rules.
#'
#' @param p_hold_1 Probability Player 1 holds throw in a leg.
#' @param p_hold_2 Probability Player 2 holds throw in a leg.
#' @param first_to_sets Sets required to win the match (e.g., `3L` for R1/R2,
#'   `4L` for R3/R4, `5L` for QF, `6L` for SF, `7L` for Final).
#' @param first_to_legs Legs required to win a standard set (default `3L`).
#' @param p_bull_1 Probability Player 1 wins the pre-match bull-off.
#' @param tiebreak_deciding_set Logical; whether the deciding set uses win-by-2
#'   tie-break rules (TRUE from Round 2 onwards in PDC World Championship).
#' @param sudden_death_at Integer tied leg count for sudden death (default `5L`).
#' @return Numeric scalar match win probability for Player 1 in `[0, 1]`.
#' @export
prob_match_sets_exact <- function(p_hold_1,
                                  p_hold_2,
                                  first_to_sets = 3L,
                                  first_to_legs = 3L,
                                  p_bull_1 = 0.5,
                                  tiebreak_deciding_set = TRUE,
                                  sudden_death_at = 5L) {
  S <- as.integer(first_to_sets)
  q_p1_starts <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                                p1_starts = TRUE, tiebreak = FALSE)
  q_p2_starts <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                                p1_starts = FALSE, tiebreak = FALSE)

  if (tiebreak_deciding_set) {
    q_dec_p1 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                               p1_starts = TRUE, tiebreak = TRUE,
                               sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
    q_dec_p2 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                               p1_starts = FALSE, tiebreak = TRUE,
                               sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
  } else {
    q_dec_p1 <- q_p1_starts
    q_dec_p2 <- q_p2_starts
  }

  n_vec <- max(length(p_hold_1), length(p_hold_2), length(p_bull_1))
  if (length(p_bull_1) != n_vec) p_bull_1 <- rep_len(p_bull_1, n_vec)
  one_v <- rep(1, n_vec)
  zero_v <- numeric(n_vec)
  stride <- S + 1L

  solve_given_starter <- function(p1_starts_match) {
    dp <- vector("list", stride * stride)
    for (s2 in 0:(S - 1L)) dp[[S * stride + s2 + 1L]] <- one_v
    for (s1 in 0:(S - 1L)) dp[[s1 * stride + S + 1L]] <- zero_v
    for (s1 in (S - 1L):0L) {
      for (s2 in (S - 1L):0L) {
        p1_starts_set <- ((s1 + s2) %% 2L == 0L) == p1_starts_match
        is_dec <- (s1 == S - 1L) && (s2 == S - 1L)
        q <- if (is_dec) {
          if (p1_starts_set) q_dec_p1 else q_dec_p2
        } else {
          if (p1_starts_set) q_p1_starts else q_p2_starts
        }
        dp[[s1 * stride + s2 + 1L]] <-
          q * dp[[(s1 + 1L) * stride + s2 + 1L]] +
          (1 - q) * dp[[s1 * stride + (s2 + 1L) + 1L]]
      }
    }
    dp[[1L]]
  }

  p_bull_1 * solve_given_starter(TRUE) + (1 - p_bull_1) * solve_given_starter(FALSE)
}

#' Exact set-play scoreline distribution via forward dynamic programming
#'
#' Computes the exact probability of every terminal set scoreline
#' (`S-0, ..., S-(S-1)` for Player 1 wins and `0-S, ..., (S-1)-S` for Player 2
#' wins) under alternating set/leg throw-first advantage and optional PDC World
#' Championship deciding-set win-by-2 + sudden-death bull-off rules.
#'
#' Marginalizing over Player 1 win scorelines (`S-0 .. S-(S-1)`) matches
#' [prob_match_sets_exact()] to machine precision (`< 1e-12`).
#'
#' @inheritParams prob_match_sets_exact
#' @return Numeric matrix with `length(p_hold_1)` rows and `2 * first_to_sets`
#'   columns named `"S-0", ..., "S-(S-1)", "0-S", ..., "(S-1)-S"`.
#' @export
prob_set_scorelines_exact <- function(p_hold_1,
                                      p_hold_2,
                                      first_to_sets = 3L,
                                      first_to_legs = 3L,
                                      p_bull_1 = 0.5,
                                      tiebreak_deciding_set = TRUE,
                                      sudden_death_at = 5L) {
  S <- as.integer(first_to_sets)
  n_vec <- max(length(p_hold_1), length(p_hold_2), length(p_bull_1))
  if (length(p_hold_1) != n_vec) p_hold_1 <- rep_len(p_hold_1, n_vec)
  if (length(p_hold_2) != n_vec) p_hold_2 <- rep_len(p_hold_2, n_vec)
  if (length(p_bull_1) != n_vec) p_bull_1 <- rep_len(p_bull_1, n_vec)

  q_p1_starts <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                                p1_starts = TRUE, tiebreak = FALSE)
  q_p2_starts <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                                p1_starts = FALSE, tiebreak = FALSE)

  if (tiebreak_deciding_set) {
    q_dec_p1 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                               p1_starts = TRUE, tiebreak = TRUE,
                               sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
    q_dec_p2 <- prob_set_exact(p_hold_1, p_hold_2, first_to_legs,
                               p1_starts = FALSE, tiebreak = TRUE,
                               sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
  } else {
    q_dec_p1 <- q_p1_starts
    q_dec_p2 <- q_p2_starts
  }

  stride <- S + 1L
  solve_given_starter <- function(p1_starts_match) {
    dp <- vector("list", stride * stride)
    for (idx in seq_len(stride * stride)) dp[[idx]] <- numeric(n_vec)
    dp[[1L]] <- rep(1.0, n_vec)

    for (k in 0L:(2L * S - 2L)) {
      s1_min <- max(0L, k - (S - 1L))
      s1_max <- min(S - 1L, k)
      for (s1 in s1_min:s1_max) {
        s2 <- k - s1
        if (s2 < 0L || s2 >= S) next
        mass <- dp[[s1 * stride + s2 + 1L]]
        p1_starts_set <- ((s1 + s2) %% 2L == 0L) == p1_starts_match
        is_dec <- (s1 == S - 1L) && (s2 == S - 1L)
        q <- if (is_dec) {
          if (p1_starts_set) q_dec_p1 else q_dec_p2
        } else {
          if (p1_starts_set) q_p1_starts else q_p2_starts
        }
        dp[[(s1 + 1L) * stride + s2 + 1L]] <- dp[[(s1 + 1L) * stride + s2 + 1L]] + mass * q
        dp[[s1 * stride + (s2 + 1L) + 1L]] <- dp[[s1 * stride + (s2 + 1L) + 1L]] + mass * (1.0 - q)
      }
    }

    res <- matrix(0.0, nrow = n_vec, ncol = 2L * S)
    for (l in 0L:(S - 1L)) {
      res[, l + 1L]     <- dp[[S * stride + l + 1L]]
      res[, S + l + 1L] <- dp[[l * stride + S + 1L]]
    }
    res
  }

  out <- solve_given_starter(TRUE) * p_bull_1 + solve_given_starter(FALSE) * (1.0 - p_bull_1)
  colnames(out) <- c(paste0(S, "-", 0L:(S - 1L)), paste0(0L:(S - 1L), "-", S))
  out
}

#' Exact set-play scoreline probabilities integrated over form & epistemic variance
#'
#' Integrates [prob_set_scorelines_exact()] over a Normal(`0`, `match_form_sd^2`)
#' match-day form and epistemic rating differential on the leg-logit scale using
#' K-point Gauss-Hermite quadrature (Golub-Welsch). Eliminates Monte Carlo
#' sampling error and Laplace tail distortion at microsecond speed.
#'
#' @param eta_skill Expected leg-logit skill edge for Player 1 (scalar).
#' @param b0 Base leg-hold log-odds intercept.
#' @param match_form_sd Total SD (match-day form + epistemic uncertainty) on the
#'   leg-logit scale (`0` returns un-integrated exact DP scorelines).
#' @param first_to_sets Sets required to win the match.
#' @param first_to_legs Legs required to win a standard set (default `3L`).
#' @param tiebreak_deciding_set Logical; deciding-set win-by-2 tiebreak rule.
#' @param sudden_death_at Integer tied leg score triggering sudden death (default `5L`).
#' @param bull_slope Log-odds slope for bull-off advantage per unit leg-logit edge
#'   (default `0.22`, clamped to `[0.40, 0.60]`). Ignored when `p_bull_1` is
#'   supplied.
#' @param p_bull_1 Optional known pre-match bull-off probability for Player 1 in
#'   `[0, 1]` (e.g., `1.0` when Player 1 throws first in Set 1, `0.0` when
#'   Player 2 throws first). When `NULL` (default), uses `plogis(bull_slope * e)`
#'   clamped to `[0.40, 0.60]`.
#' @param gh_k Integer number of Gauss-Hermite quadrature nodes (default `11L`).
#' @return Named numeric vector of length `2 * first_to_sets` summing to `1.0`.
#' @export
prob_set_scorelines_integrated <- function(eta_skill,
                                           b0 = DARTS_DEFAULTS$base_hold_logit,
                                           match_form_sd = 0.40,
                                           first_to_sets = 3L,
                                           first_to_legs = 3L,
                                           tiebreak_deciding_set = TRUE,
                                           sudden_death_at = 5L,
                                           bull_slope = 0.22,
                                           p_bull_1 = NULL,
                                           gh_k = 11L) {
  msd <- if (is.null(match_form_sd) || is.na(match_form_sd) || match_form_sd <= 0) 0 else as.numeric(match_form_sd)
  if (msd == 0) {
    gh_z <- 0.0
    gh_w <- 1.0
  } else {
    K <- max(3L, as.integer(gh_k))
    J <- matrix(0.0, nrow = K, ncol = K)
    off <- sqrt(seq_len(K - 1L))
    J[cbind(seq_len(K - 1L), seq_len(K - 1L) + 1L)] <- off
    J[cbind(seq_len(K - 1L) + 1L, seq_len(K - 1L))] <- off
    eg <- eigen(J, symmetric = TRUE)
    gh_z <- eg$values
    gh_w <- eg$vectors[1L, ]^2
    gh_w <- gh_w / sum(gh_w)
  }

  e_nodes <- as.numeric(eta_skill)[1L] + msd * gh_z
  ph1 <- stats::plogis(b0 + e_nodes)
  ph2 <- stats::plogis(b0 - e_nodes)
  pb1 <- if (!is.null(p_bull_1) && is.finite(as.numeric(p_bull_1)[1L])) {
    rep_len(min(1.0, max(0.0, as.numeric(p_bull_1)[1L])), length(e_nodes))
  } else {
    pmin(0.60, pmax(0.40, stats::plogis(bull_slope * e_nodes)))
  }

  mat <- prob_set_scorelines_exact(
    p_hold_1 = ph1,
    p_hold_2 = ph2,
    first_to_sets = as.integer(first_to_sets),
    first_to_legs = as.integer(first_to_legs),
    p_bull_1 = pb1,
    tiebreak_deciding_set = isTRUE(tiebreak_deciding_set),
    sudden_death_at = as.integer(sudden_death_at)
  )
  out <- as.numeric(crossprod(gh_w, mat))
  out <- out / sum(out)
  names(out) <- colnames(mat)
  out
}

#' Exact leg-play scoreline distribution via forward dynamic programming
#'
#' Computes the exact probability of every terminal leg scoreline
#' (`L-0, ..., L-(L-1)` for Player 1 wins and `0-L, ..., (L-1)-L` for Player 2
#' wins) under alternating leg throw-first advantage and pre-match bull-off
#' probability `p_bull_1`.
#'
#' Marginalizing over Player 1 win scorelines (`L-0 .. L-(L-1)`) matches
#' [prob_match_legs_exact()] to machine precision (`< 1e-12`).
#'
#' @param p_hold_1 Probability Player 1 holds throw in a leg.
#' @param p_hold_2 Probability Player 2 holds throw in a leg.
#' @param first_to_legs Legs required to win the match (e.g., `6L` for Premier
#'   League / Euro Tour / Players Championship, `10L` for UK Open / Matchplay).
#' @param p_bull_1 Probability Player 1 throws first in Leg 1 (`1.0` or `0.0`
#'   when the pre-match bull-off winner is known; default `0.5`).
#' @return Numeric matrix with `length(p_hold_1)` rows and `2 * first_to_legs`
#'   columns named `"L-0", ..., "L-(L-1)", "0-L", ..., "(L-1)-L"`.
#' @export
prob_leg_scorelines_exact <- function(p_hold_1,
                                      p_hold_2,
                                      first_to_legs = 6L,
                                      p_bull_1 = 0.5) {
  L <- as.integer(first_to_legs)
  n_vec <- max(length(p_hold_1), length(p_hold_2), length(p_bull_1))
  if (length(p_hold_1) != n_vec) p_hold_1 <- rep_len(p_hold_1, n_vec)
  if (length(p_hold_2) != n_vec) p_hold_2 <- rep_len(p_hold_2, n_vec)
  if (length(p_bull_1) != n_vec) p_bull_1 <- rep_len(p_bull_1, n_vec)

  p1_break <- 1.0 - p_hold_2
  stride <- L + 1L

  solve_given_starter <- function(p1_starts_match) {
    dp <- vector("list", stride * stride)
    for (idx in seq_len(stride * stride)) dp[[idx]] <- numeric(n_vec)
    dp[[1L]] <- rep(1.0, n_vec)

    for (k in 0L:(2L * L - 2L)) {
      a_min <- max(0L, k - (L - 1L))
      a_max <- min(L - 1L, k)
      for (a in a_min:a_max) {
        b <- k - a
        if (b < 0L || b >= L) next
        mass <- dp[[a * stride + b + 1L]]
        p1_serves <- ((a + b) %% 2L == 0L) == p1_starts_match
        p <- if (p1_serves) p_hold_1 else p1_break
        dp[[(a + 1L) * stride + b + 1L]] <- dp[[(a + 1L) * stride + b + 1L]] + mass * p
        dp[[a * stride + (b + 1L) + 1L]] <- dp[[a * stride + (b + 1L) + 1L]] + mass * (1.0 - p)
      }
    }

    res <- matrix(0.0, nrow = n_vec, ncol = 2L * L)
    for (l in 0L:(L - 1L)) {
      res[, l + 1L]     <- dp[[L * stride + l + 1L]]
      res[, L + l + 1L] <- dp[[l * stride + L + 1L]]
    }
    res
  }

  out <- solve_given_starter(TRUE) * p_bull_1 + solve_given_starter(FALSE) * (1.0 - p_bull_1)
  colnames(out) <- c(paste0(L, "-", 0L:(L - 1L)), paste0(0L:(L - 1L), "-", L))
  out
}

#' Exact leg-play scoreline probabilities integrated over form & epistemic variance
#'
#' Integrates [prob_leg_scorelines_exact()] over a Normal(`0`, `match_form_sd^2`)
#' match-day form and epistemic rating differential on the leg-logit scale using
#' K-point Gauss-Hermite quadrature (Golub-Welsch). Uses an epistemic-aware
#' default `match_form_sd = 0.15` (calibrated strictly on pre-holdout TV/Euro
#' leg-play scorelines to avoid blowout over-dispersion when epistemic
#' uncertainty is added in quadrature) and supports an explicit `p_bull_1`
#' override when the pre-match bull-off winner is known.
#'
#' @param eta_skill Expected leg-logit skill edge for Player 1 (scalar).
#' @param b0 Base leg-hold log-odds intercept (default `DARTS_DEFAULTS$base_hold_logit`).
#' @param match_form_sd Total SD (match-day form + epistemic uncertainty) on the
#'   leg-logit scale (default `0.15`; `0` returns un-integrated exact DP scorelines).
#' @param first_to_legs Legs required to win the match (default `6L`).
#' @param bull_slope Log-odds slope for bull-off advantage per unit leg-logit edge
#'   (default `0.22`, clamped to `[0.40, 0.60]`). Ignored when `p_bull_1` is supplied.
#' @param p_bull_1 Optional known pre-match bull-off probability for Player 1 in
#'   `[0, 1]` (e.g., `1.0` when Player 1 throws first in Leg 1, `0.0` when
#'   Player 2 throws first). When `NULL` (default), uses `plogis(bull_slope * e)`
#'   clamped to `[0.40, 0.60]`.
#' @param gh_k Integer number of Gauss-Hermite quadrature nodes (default `11L`).
#' @return Named numeric vector of length `2 * first_to_legs` summing to `1.0`.
#' @export
prob_leg_scorelines_integrated <- function(eta_skill,
                                           b0 = DARTS_DEFAULTS$base_hold_logit,
                                           match_form_sd = 0.15,
                                           first_to_legs = 6L,
                                           bull_slope = 0.22,
                                           p_bull_1 = NULL,
                                           gh_k = 11L) {
  msd <- if (is.null(match_form_sd) || is.na(match_form_sd) || match_form_sd <= 0) 0 else as.numeric(match_form_sd)
  if (msd == 0) {
    gh_z <- 0.0
    gh_w <- 1.0
  } else {
    K <- max(3L, as.integer(gh_k))
    J <- matrix(0.0, nrow = K, ncol = K)
    off <- sqrt(seq_len(K - 1L))
    J[cbind(seq_len(K - 1L), seq_len(K - 1L) + 1L)] <- off
    J[cbind(seq_len(K - 1L) + 1L, seq_len(K - 1L))] <- off
    eg <- eigen(J, symmetric = TRUE)
    gh_z <- eg$values
    gh_w <- eg$vectors[1L, ]^2
    gh_w <- gh_w / sum(gh_w)
  }

  e_nodes <- as.numeric(eta_skill)[1L] + msd * gh_z
  ph1 <- stats::plogis(b0 + e_nodes)
  ph2 <- stats::plogis(b0 - e_nodes)
  pb1 <- if (!is.null(p_bull_1) && is.finite(as.numeric(p_bull_1)[1L])) {
    rep_len(min(1.0, max(0.0, as.numeric(p_bull_1)[1L])), length(e_nodes))
  } else {
    pmin(0.60, pmax(0.40, stats::plogis(bull_slope * e_nodes)))
  }

  mat <- prob_leg_scorelines_exact(
    p_hold_1 = ph1,
    p_hold_2 = ph2,
    first_to_legs = as.integer(first_to_legs),
    p_bull_1 = pb1
  )
  out <- as.numeric(crossprod(gh_w, mat))
  out <- out / sum(out)
  names(out) <- colnames(mat)
  out
}

#' Vectorized Monte Carlo simulation of set-format PDC matches
#'
#' Simulates `length(p_hold_1)` matches simultaneously on a leg-by-leg basis,
#' returning a logical vector (`TRUE` if Player 1 wins) — or full score details
#' when `return_scores = TRUE`.
#'
#' @param p_hold_1 Numeric vector of Player 1 leg-hold probabilities.
#' @param p_hold_2 Numeric vector of Player 2 leg-hold probabilities.
#' @param first_to_sets Integer sets to win.
#' @param first_to_legs Integer legs to win a set (default `3L`).
#' @param p_bull_1 Numeric scalar or vector of Player 1 bull-off win probability.
#' @param tiebreak_deciding_set Logical; win-by-2 tie-break in deciding set.
#' @param sudden_death_at Integer tied legs for sudden death (default `5L`).
#' @param return_scores Logical; if `TRUE`, returns a list with `p1_won`,
#'   `sets_1`, `sets_2`, `total_legs`.
#' @return Logical vector of length `length(p_hold_1)` (or list if `return_scores`).
#' @export
sim_match_sets_vec <- function(p_hold_1,
                               p_hold_2,
                               first_to_sets = 3L,
                               first_to_legs = 3L,
                               p_bull_1 = 0.5,
                               tiebreak_deciding_set = TRUE,
                               sudden_death_at = 5L,
                               return_scores = FALSE) {
  n_sim <- length(p_hold_1)
  if (length(p_bull_1) == 1L) p_bull_1 <- rep(p_bull_1, n_sim)
  p1_break <- 1 - p_hold_2

  S <- as.integer(first_to_sets)
  L <- as.integer(first_to_legs)
  sd <- as.integer(sudden_death_at)

  sets_1 <- integer(n_sim)
  sets_2 <- integer(n_sim)
  total_legs <- integer(n_sim)
  p1_starts_match <- stats::runif(n_sim) < p_bull_1

  active <- seq_len(n_sim)
  set_num <- 0L

  while (length(active) > 0L) {
    set_num <- set_num + 1L
    m <- length(active)
    p1_starts_set <- if ((set_num %% 2L) == 1L) p1_starts_match[active] else !p1_starts_match[active]
    is_dec_set <- rep(tiebreak_deciding_set, m) & (sets_1[active] == S - 1L) & (sets_2[active] == S - 1L)

    l1 <- integer(m)
    l2 <- integer(m)
    in_set <- seq_len(m)
    leg_num <- 0L

    while (length(in_set) > 0L) {
      leg_num <- leg_num + 1L
      idx <- active[in_set]
      dec_now <- is_dec_set[in_set]
      # Sudden-death leg at (sd, sd)
      is_sd <- dec_now & (l1[in_set] == sd) & (l2[in_set] == sd)

      reg_serves <- if ((leg_num %% 2L) == 1L) p1_starts_set[in_set] else !p1_starts_set[in_set]
      p1_serves <- reg_serves
      if (any(is_sd)) {
        sd_pos <- which(is_sd)
        p1_serves[sd_pos] <- stats::runif(length(sd_pos)) < p_bull_1[idx[sd_pos]]
      }
      p_leg <- ifelse(p1_serves, p_hold_1[idx], p1_break[idx])
      p1_win_leg <- stats::runif(length(in_set)) < p_leg

      l1[in_set] <- l1[in_set] + as.integer(p1_win_leg)
      l2[in_set] <- l2[in_set] + as.integer(!p1_win_leg)
      total_legs[idx] <- total_legs[idx] + 1L

      # Check which sets ended
      ended_std <- !dec_now & (l1[in_set] >= L | l2[in_set] >= L)
      ended_dec <- dec_now & (
        (l1[in_set] >= L & (l1[in_set] - l2[in_set]) >= 2L) |
        (l2[in_set] >= L & (l2[in_set] - l1[in_set]) >= 2L) |
        (l1[in_set] > sd | l2[in_set] > sd)
      )
      ended <- ended_std | ended_dec
      if (any(ended)) {
        done_local <- in_set[ended]
        done_global <- active[done_local]
        p1_won_set <- l1[done_local] > l2[done_local]
        sets_1[done_global] <- sets_1[done_global] + as.integer(p1_won_set)
        sets_2[done_global] <- sets_2[done_global] + as.integer(!p1_won_set)
        in_set <- in_set[!ended]
      }
    }

    active <- active[sets_1[active] < S & sets_2[active] < S]
  }

  p1_won <- sets_1 >= S
  if (return_scores) {
    return(list(p1_won = p1_won, sets_1 = sets_1, sets_2 = sets_2, total_legs = total_legs))
  }
  p1_won
}

#' Match win probability integrated over match-day form variance (Gauss-Hermite)
#'
#' Integrates exact DP match probabilities over a Normal(0, `match_form_sd^2`)
#' match-day form differential on the leg-logit scale using 7-point Gauss-Hermite
#' quadrature (exact for polynomials up to degree 13, microsecond speed).
#'
#' @param eta_skill Expected leg-logit skill edge for Player 1.
#' @param b0 Base leg-hold log-odds intercept.
#' @param match_form_sd SD of match-day form differential on leg-logit scale
#'   (`0` returns the un-integrated point DP probability).
#' @param format `"sets"` or `"legs"`.
#' @param first_to Sets (or legs) required to win.
#' @param first_to_legs Legs per set (default `3L`).
#' @param p_bull_1 Bull-off win probability for Player 1.
#' @param tiebreak_deciding_set Logical; deciding-set win-by-2 tiebreak.
#' @param sudden_death_at Sudden-death tie score (default `5L`).
#' @return Numeric scalar match win probability in `[0, 1]`.
#' @export
prob_match_integrated <- function(eta_skill,
                                  b0 = DARTS_DEFAULTS$base_hold_logit,
                                  match_form_sd = 0.18,
                                  format = c("sets", "legs"),
                                  first_to = 3L,
                                  first_to_legs = 3L,
                                  p_bull_1 = 0.5,
                                  tiebreak_deciding_set = TRUE,
                                  sudden_death_at = 5L) {
  format <- match.arg(format)
  n_vec <- max(length(eta_skill), length(p_bull_1),
               if (is.null(match_form_sd)) 1L else length(match_form_sd))
  eta_v <- rep_len(as.numeric(eta_skill), n_vec)
  pb_v <- rep_len(as.numeric(p_bull_1), n_vec)
  msd_v <- if (is.null(match_form_sd)) numeric(n_vec) else rep_len(as.numeric(match_form_sd), n_vec)
  msd_v[is.na(msd_v) | msd_v < 0] <- 0

  eval_vec <- function(e, pb) {
    ph1 <- stats::plogis(b0 + e)
    ph2 <- stats::plogis(b0 - e)
    if (format == "sets") {
      prob_match_sets_exact(
        ph1, ph2,
        first_to_sets = first_to,
        first_to_legs = first_to_legs,
        p_bull_1 = pb,
        tiebreak_deciding_set = tiebreak_deciding_set,
        sudden_death_at = sudden_death_at
      )
    } else {
      prob_match_legs_exact(ph1, ph2, first_to_legs = first_to, p_bull_1 = pb)
    }
  }

  if (all(msd_v == 0)) {
    return(eval_vec(eta_v, pb_v))
  }

  # 7-point physicist's Gauss-Hermite nodes/weights transformed to standard Normal N(0,1)
  gh_z <- c(-3.7504397177, -2.3667594107, -1.1544053947, 0.0,
             1.1544053947,  2.3667594107,  3.7504397177)
  gh_w <- c(0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571,
            0.2401231786, 0.0307571240, 0.0005482689)
  gh_w <- gh_w / sum(gh_w)

  e_all <- rep(eta_v, times = 7L) + rep(msd_v, times = 7L) * rep(gh_z, each = n_vec)
  pb_all <- rep(pb_v, times = 7L)
  vals <- eval_vec(e_all, pb_all)
  as.numeric(matrix(vals, nrow = n_vec, ncol = 7L) %*% gh_w)
}

#' Build a fast 1D Rao-Blackwellized match-win probability lookup table
#'
#' Precomputes exact `P(P1 wins | eta_diff)` integrated over match-day form
#' noise `N(0, match_sd^2)` with bull-off advantage evaluated at each shocked
#' leg-logit state, using exact K-point Gauss-Hermite quadrature (Golub-Welsch).
#'
#' @keywords internal
build_match_win_lut <- function(b0,
                                match_sd = 0,
                                format = c("sets", "legs"),
                                first_to = 3L,
                                first_to_legs = 3L,
                                tiebreak_deciding_set = TRUE,
                                sudden_death_at = 5L,
                                bull_slope = 0.22,
                                grid_lim = 6.0,
                                n_grid = 401L,
                                gh_k = 11L) {
  format <- match.arg(format)
  eta_grid <- seq(-grid_lim, grid_lim, length.out = as.integer(n_grid))
  msd <- if (is.null(match_sd) || is.na(match_sd) || match_sd <= 0) 0 else as.numeric(match_sd)

  if (msd == 0) {
    gh_z <- 0
    gh_w <- 1
    K <- 1L
  } else {
    K <- as.integer(gh_k)
    J <- matrix(0, nrow = K, ncol = K)
    off <- sqrt(seq_len(K - 1L))
    J[cbind(seq_len(K - 1L), seq_len(K - 1L) + 1L)] <- off
    J[cbind(seq_len(K - 1L) + 1L, seq_len(K - 1L))] <- off
    eg <- eigen(J, symmetric = TRUE)
    gh_z <- eg$values
    gh_w <- eg$vectors[1L, ]^2
    gh_w <- gh_w / sum(gh_w)
  }

  e_all <- rep(eta_grid, times = K) + msd * rep(gh_z, each = length(eta_grid))
  ph1 <- stats::plogis(b0 + e_all)
  ph2 <- stats::plogis(b0 - e_all)
  pb1 <- pmin(0.60, pmax(0.40, stats::plogis(bull_slope * e_all)))

  vals <- if (format == "sets") {
    prob_match_sets_exact(
      ph1, ph2,
      first_to_sets = as.integer(first_to),
      first_to_legs = as.integer(first_to_legs),
      p_bull_1 = pb1,
      tiebreak_deciding_set = isTRUE(tiebreak_deciding_set),
      sudden_death_at = if (is.na(sudden_death_at)) 5L else as.integer(sudden_death_at)
    )
  } else {
    prob_match_legs_exact(ph1, ph2, first_to_legs = as.integer(first_to), p_bull_1 = pb1)
  }

  p_grid <- as.numeric(matrix(vals, nrow = length(eta_grid), ncol = K) %*% gh_w)
  list(x = eta_grid, y = p_grid)
}

#' Exact live in-match win probability from any mid-match scoreline
#'
#' Computes Player 1's exact conditional match win probability from any live
#' mid-match state (`sets_1`, `sets_2`, `legs_1`, `legs_2`, and who throws
#' first in the current leg and next set), integrated over match-day form
#' variance (`match_form_sd`) via 7-point Gauss-Hermite quadrature. Optionally
#' applies Bayesian in-match form updating when live match 3-dart averages
#' (`live_3da_1`, `live_3da_2`) and `legs_played` are supplied.
#'
#' @param eta_skill Pre-match expected leg-logit skill edge for Player 1.
#' @param b0 Base leg-hold log-odds intercept.
#' @param format `"sets"` or `"legs"`.
#' @param first_to Sets (if `"sets"`) or legs (if `"legs"`) required to win.
#' @param first_to_legs Legs per set (default `3L`; ignored for `"legs"`).
#' @param sets_1,sets_2 Current sets won (for `"sets"` format; default `0L`).
#' @param legs_1,legs_2 Current legs won in the active set (or match for `"legs"`).
#' @param p1_serves_leg Logical; `TRUE` if Player 1 throws first in the next leg.
#' @param p1_serves_next_set Optional logical; `TRUE` if Player 1 throws first
#'   in the *next* set (`sets_1 + sets_2 + 1`). If `NULL`, inferred from
#'   alternating set parity starting from `p1_serves_leg` at `(0, 0)` of current set.
#' @param match_form_sd Pre-match SD of match-day form differential on leg-logit scale.
#' @param tiebreak_deciding_set Logical; deciding-set win-by-2 tiebreak rule.
#' @param sudden_death_at Sudden-death tie score in deciding set (default `5L`).
#' @param p_bull_1 Bull-off win probability for sudden-death leg (default `0.5`).
#' @param sudden_death_bull_decided Logical; when `TRUE` and the match is
#'   already at `(sudden_death_at, sudden_death_at)` in the deciding set,
#'   honours `p1_serves_leg` directly instead of averaging over `p_bull_1`.
#' @param live_3da_diff Optional observed `(live_3da_1 - live_3da_2) - (pre_3da_1 - pre_3da_2)`
#'   in-match 3DA residual for Bayesian form-shock updating.
#' @param legs_played Optional total completed legs played so far (used only when
#'   `live_3da_diff` is provided).
#' @return Numeric scalar live win probability for Player 1 in `[0, 1]`.
#' @export
prob_match_live_state <- function(eta_skill,
                                  b0 = DARTS_DEFAULTS$base_hold_logit,
                                  format = c("sets", "legs"),
                                  first_to = 3L,
                                  first_to_legs = 3L,
                                  sets_1 = 0L,
                                  sets_2 = 0L,
                                  legs_1 = 0L,
                                  legs_2 = 0L,
                                  p1_serves_leg = TRUE,
                                  p1_serves_next_set = NULL,
                                  match_form_sd = 0.25,
                                  tiebreak_deciding_set = TRUE,
                                  sudden_death_at = 5L,
                                  p_bull_1 = 0.5,
                                  sudden_death_bull_decided = FALSE,
                                  live_3da_diff = NULL,
                                  legs_played = NULL) {
  format <- match.arg(format)
  S <- as.integer(first_to)
  L <- as.integer(first_to_legs)
  s1 <- as.integer(sets_1); s2 <- as.integer(sets_2)
  l1 <- as.integer(legs_1); l2 <- as.integer(legs_2)

  # Terminal checks
  if (format == "legs") {
    if (l1 >= S) return(1.0)
    if (l2 >= S) return(0.0)
  } else {
    if (s1 >= S) return(1.0)
    if (s2 >= S) return(0.0)
  }

  # Optional Conjugate Normal-Normal Bayesian update of match-day form shock delta
  # Prior: delta ~ N(0, match_form_sd^2); live 3DA diff residual has SD ~ 16 / sqrt(legs_played)
  post_mean <- eta_skill
  post_sd   <- if (is.null(match_form_sd) || is.na(match_form_sd)) 0 else max(0, match_form_sd)
  if (!is.null(live_3da_diff) && is.finite(live_3da_diff) && post_sd > 0) {
    lp_n <- as.numeric(legs_played %||% (if (format == "legs") (l1 + l2) else ((s1 + s2) * 3.8 + l1 + l2)))
    if (lp_n >= 2) {
      # Map 3DA differential residual to leg-logit scale (~0.085 per 3DA pt); leg-level obs SD ~ 1.35/sqrt(n)
      obs_eta <- 0.085 * live_3da_diff
      obs_var <- (1.35^2) / lp_n
      prior_var <- post_sd^2
      kalman_k <- prior_var / (prior_var + obs_var)
      post_mean <- eta_skill + kalman_k * obs_eta
      post_sd   <- sqrt((1 - kalman_k) * prior_var)
    }
  }

  # Infer who serves next set from current set's starter parity if not supplied
  if (is.null(p1_serves_next_set)) {
    p1_started_cur_set <- if (((l1 + l2) %% 2L) == 0L) isTRUE(p1_serves_leg) else !isTRUE(p1_serves_leg)
    p1_serves_next_set <- !p1_started_cur_set
  }

  eval_live <- function(e) {
    ph1 <- stats::plogis(b0 + e)
    ph2 <- stats::plogis(b0 - e)
    p_brk1 <- 1 - ph2

    if (format == "legs") {
      # Exact backward DP from (l1, l2) to first_to = S
      dp0 <- matrix(0, nrow = S + 1L, ncol = S + 1L) # P1 serves
      dp1 <- matrix(0, nrow = S + 1L, ncol = S + 1L) # P2 serves
      dp0[S + 1L, seq_len(S)] <- 1
      dp1[S + 1L, seq_len(S)] <- 1
      for (i in seq(S - 1L, l1, by = -1L)) {
        for (j in seq(S - 1L, l2, by = -1L)) {
          dp0[i + 1L, j + 1L] <- ph1 * dp1[i + 2L, j + 1L] + (1 - ph1) * dp1[i + 1L, j + 2L]
          dp1[i + 1L, j + 1L] <- p_brk1 * dp0[i + 2L, j + 1L] + (1 - p_brk1) * dp0[i + 1L, j + 2L]
        }
      }
      return(if (isTRUE(p1_serves_leg)) dp0[l1 + 1L, l2 + 1L] else dp1[l1 + 1L, l2 + 1L])
    }

    # Set-format exact backward DP:
    # 1. Exact conditional probability of winning the CURRENT set from (l1, l2, p1_serves_leg)
    is_dec <- isTRUE(tiebreak_deciding_set) && (s1 == S - 1L) && (s2 == S - 1L)
    if (!is_dec) {
      # Standard first-to-L set
      if (l1 >= L) {
        p_cur_set <- 1.0
      } else if (l2 >= L) {
        p_cur_set <- 0.0
      } else {
        d0 <- matrix(0, nrow = L + 1L, ncol = L + 1L)
        d1 <- matrix(0, nrow = L + 1L, ncol = L + 1L)
        d0[L + 1L, seq_len(L)] <- 1; d1[L + 1L, seq_len(L)] <- 1
        for (i in seq(L - 1L, l1, by = -1L)) {
          for (j in seq(L - 1L, l2, by = -1L)) {
            d0[i + 1L, j + 1L] <- ph1 * d1[i + 2L, j + 1L] + (1 - ph1) * d1[i + 1L, j + 2L]
            d1[i + 1L, j + 1L] <- p_brk1 * d0[i + 2L, j + 1L] + (1 - p_brk1) * d0[i + 1L, j + 2L]
          }
        }
        p_cur_set <- if (isTRUE(p1_serves_leg)) d0[l1 + 1L, l2 + 1L] else d1[l1 + 1L, l2 + 1L]
      }
    } else {
      # Deciding set win-by-2 up to sudden_death_at (default 5-5)
      sd_n <- as.integer(sudden_death_at)
      if ((l1 >= L && (l1 - l2) >= 2L) || l1 > sd_n) return(1.0)
      if ((l2 >= L && (l2 - l1) >= 2L) || l2 > sd_n) return(0.0)
      p_sd <- p_bull_1 * ph1 + (1 - p_bull_1) * p_brk1
      if (l1 == sd_n && l2 == sd_n) {
        return(if (isTRUE(sudden_death_bull_decided)) {
          if (isTRUE(p1_serves_leg)) ph1 else p_brk1
        } else {
          p_sd
        })
      }
      max_l <- sd_n + 1L
      d0 <- matrix(0, nrow = max_l + 1L, ncol = max_l + 1L)
      d1 <- matrix(0, nrow = max_l + 1L, ncol = max_l + 1L)
      d0[sd_n + 1L, sd_n + 1L] <- p_sd
      d1[sd_n + 1L, sd_n + 1L] <- p_sd
      for (s_tot in seq(2L * sd_n - 1L, l1 + l2, by = -1L)) {
        for (i in max(0L, s_tot - max_l):min(max_l, s_tot)) {
          j <- s_tot - i
          if (i < 0L || j < 0L || i > max_l || j > max_l) next
          if ((i >= L && (i - j) >= 2L) || (i > sd_n && j == sd_n)) {
            d0[i + 1L, j + 1L] <- 1; d1[i + 1L, j + 1L] <- 1
          } else if ((j >= L && (j - i) >= 2L) || (j > sd_n && i == sd_n)) {
            d0[i + 1L, j + 1L] <- 0; d1[i + 1L, j + 1L] <- 0
          } else if (i < max_l && j < max_l) {
            w0 <- if ((i + 1L >= L && (i + 1L - j) >= 2L) || (i + 1L > sd_n)) 1 else d1[i + 2L, j + 1L]
            l0 <- if ((j + 1L >= L && (j + 1L - i) >= 2L) || (j + 1L > sd_n)) 0 else d1[i + 1L, j + 2L]
            d0[i + 1L, j + 1L] <- ph1 * w0 + (1 - ph1) * l0

            w1 <- if ((i + 1L >= L && (i + 1L - j) >= 2L) || (i + 1L > sd_n)) 1 else d0[i + 2L, j + 1L]
            l1v <- if ((j + 1L >= L && (j + 1L - i) >= 2L) || (j + 1L > sd_n)) 0 else d0[i + 1L, j + 2L]
            d1[i + 1L, j + 1L] <- p_brk1 * w1 + (1 - p_brk1) * l1v
          }
        }
      }
      return(if (isTRUE(p1_serves_leg)) d0[l1 + 1L, l2 + 1L] else d1[l1 + 1L, l2 + 1L])
    }

    # 2. Exact match DP over remaining sets from (s1 + 1, s2) and (s1, s2 + 1)
    p_set_s1 <- prob_set_exact(ph1, ph2, first_to_legs = L, p1_starts = TRUE, tiebreak = FALSE)
    p_set_s2 <- prob_set_exact(ph1, ph2, first_to_legs = L, p1_starts = FALSE, tiebreak = FALSE)
    p_dec_s1 <- if (tiebreak_deciding_set) {
      prob_set_exact(ph1, ph2, first_to_legs = L, p1_starts = TRUE, tiebreak = TRUE,
                     sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
    } else p_set_s1
    p_dec_s2 <- if (tiebreak_deciding_set) {
      prob_set_exact(ph1, ph2, first_to_legs = L, p1_starts = FALSE, tiebreak = TRUE,
                     sudden_death_at = sudden_death_at, p_bull_1 = p_bull_1)
    } else p_set_s2

    M0 <- matrix(0, nrow = S + 1L, ncol = S + 1L) # P1 serves next set
    M1 <- matrix(0, nrow = S + 1L, ncol = S + 1L) # P2 serves next set
    M0[S + 1L, seq_len(S)] <- 1; M1[S + 1L, seq_len(S)] <- 1
    for (i in seq(S - 1L, s1, by = -1L)) {
      for (j in seq(S - 1L, s2, by = -1L)) {
        ps0 <- if (i == S - 1L && j == S - 1L) p_dec_s1 else p_set_s1
        ps1 <- if (i == S - 1L && j == S - 1L) p_dec_s2 else p_set_s2
        M0[i + 1L, j + 1L] <- ps0 * M1[i + 2L, j + 1L] + (1 - ps0) * M1[i + 1L, j + 2L]
        M1[i + 1L, j + 1L] <- ps1 * M0[i + 2L, j + 1L] + (1 - ps1) * M0[i + 1L, j + 2L]
      }
    }

    p_if_win_set  <- if (isTRUE(p1_serves_next_set)) M0[s1 + 2L, s2 + 1L] else M1[s1 + 2L, s2 + 1L]
    p_if_lose_set <- if (isTRUE(p1_serves_next_set)) M0[s1 + 1L, s2 + 2L] else M1[s1 + 1L, s2 + 2L]
    p_cur_set * p_if_win_set + (1 - p_cur_set) * p_if_lose_set
  }

  if (post_sd <= 0) return(eval_live(post_mean))
  gh_z <- c(-3.7504397177, -2.3667594107, -1.1544053947, 0.0,
             1.1544053947,  2.3667594107,  3.7504397177)
  gh_w <- c(0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571,
            0.2401231786, 0.0307571240, 0.0005482689)
  gh_w <- gh_w / sum(gh_w)
  sum(gh_w * vapply(post_mean + post_sd * gh_z, eval_live, numeric(1)))
}

