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
  p1_on_throw <- p_hold_1
  p1_on_break <- 1 - p_hold_2
  n <- as.integer(first_to_legs)

  if (!tiebreak) {
    # DP table dp[l1 + 1, l2 + 1] = P(P1 wins from state (l1, l2))
    dp <- matrix(0, nrow = n + 1L, ncol = n + 1L)
    dp[n + 1L, 1:n] <- 1
    dp[1:n, n + 1L] <- 0

    for (l1 in (n - 1L):0L) {
      for (l2 in (n - 1L):0L) {
        p1_serves <- ((l1 + l2) %% 2L == 0L) == p1_starts
        p <- if (p1_serves) p1_on_throw else p1_on_break
        dp[l1 + 1L, l2 + 1L] <- p * dp[l1 + 2L, l2 + 1L] + (1 - p) * dp[l1 + 1L, l2 + 2L]
      }
    }
    return(dp[1L, 1L])
  }

  # Tie-break deciding set: win by 2 clear legs, sudden death at (sd, sd)
  sd <- as.integer(sudden_death_at)
  max_l <- sd + 1L
  dp <- matrix(NA_real_, nrow = max_l + 1L, ncol = max_l + 1L)

  # Terminal states & sudden death at (sd, sd)
  p_sd <- p_bull_1 * p1_on_throw + (1 - p_bull_1) * p1_on_break
  dp[sd + 1L, sd + 1L] <- p_sd

  # Fill backward by total legs played k = l1 + l2
  for (k in (2L * sd - 1L):0L) {
    l1_min <- max(0L, k - sd)
    l1_max <- min(sd, k)
    for (l1 in l1_min:l1_max) {
      l2 <- k - l1
      # Check if already terminal
      if (l1 >= n && (l1 - l2) >= 2L) {
        dp[l1 + 1L, l2 + 1L] <- 1
        next
      }
      if (l2 >= n && (l2 - l1) >= 2L) {
        dp[l1 + 1L, l2 + 1L] <- 0
        next
      }
      # Next states
      v_win <- if ((l1 + 1L) >= n && ((l1 + 1L) - l2) >= 2L) 1 else dp[l1 + 2L, l2 + 1L]
      v_los <- if ((l2 + 1L) >= n && ((l2 + 1L) - l1) >= 2L) 0 else dp[l1 + 1L, l2 + 2L]
      p1_serves <- (k %% 2L == 0L) == p1_starts
      p <- if (p1_serves) p1_on_throw else p1_on_break
      dp[l1 + 1L, l2 + 1L] <- p * v_win + (1 - p) * v_los
    }
  }
  dp[1L, 1L]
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

  solve_given_starter <- function(p1_starts_match) {
    dp <- matrix(0, nrow = S + 1L, ncol = S + 1L)
    dp[S + 1L, 1:S] <- 1
    dp[1:S, S + 1L] <- 0
    for (s1 in (S - 1L):0L) {
      for (s2 in (S - 1L):0L) {
        p1_starts_set <- ((s1 + s2) %% 2L == 0L) == p1_starts_match
        is_dec <- (s1 == S - 1L) && (s2 == S - 1L)
        q <- if (is_dec) {
          if (p1_starts_set) q_dec_p1 else q_dec_p2
        } else {
          if (p1_starts_set) q_p1_starts else q_p2_starts
        }
        dp[s1 + 1L, s2 + 1L] <- q * dp[s1 + 2L, s2 + 1L] + (1 - q) * dp[s1 + 1L, s2 + 2L]
      }
    }
    dp[1L, 1L]
  }

  p_bull_1 * solve_given_starter(TRUE) + (1 - p_bull_1) * solve_given_starter(FALSE)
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
      p1_serves <- ifelse(
        is_sd,
        stats::runif(length(in_set)) < p_bull_1[idx],
        reg_serves
      )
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
  eval_at <- function(e) {
    ph1 <- stats::plogis(b0 + e)
    ph2 <- stats::plogis(b0 - e)
    if (format == "sets") {
      prob_match_sets_exact(
        ph1, ph2,
        first_to_sets = first_to,
        first_to_legs = first_to_legs,
        p_bull_1 = p_bull_1,
        tiebreak_deciding_set = tiebreak_deciding_set,
        sudden_death_at = sudden_death_at
      )
    } else {
      prob_match_legs_exact(ph1, ph2, first_to_legs = first_to, p_bull_1 = p_bull_1)
    }
  }

  if (is.null(match_form_sd) || is.na(match_form_sd) || match_form_sd <= 0) {
    return(eval_at(eta_skill))
  }

  # 7-point physicist's Gauss-Hermite nodes/weights transformed to standard Normal N(0,1)
  gh_z <- c(-3.7504397177, -2.3667594107, -1.1544053947, 0.0,
             1.1544053947,  2.3667594107,  3.7504397177)
  gh_w <- c(0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571,
            0.2401231786, 0.0307571240, 0.0005482689)

  sum(gh_w * vapply(eta_skill + match_form_sd * gh_z, eval_at, numeric(1)))
}

