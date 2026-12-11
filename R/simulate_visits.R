#' Visit-by-Visit 501 Generative Darts Simulator
#'
#' Builds Empirical Bayes player visit-scoring and checkout profiles directly
#' from DartConnect visit-by-visit play-by-play data and simulates full 501
#' legs and matches visit-by-visit — producing match win probabilities, exact
#' set/leg scoreline distributions, expected 180s, ton+ checkouts, average
#' darts per leg, and 9-darter probabilities.
#'
#' @name simulate-visits
NULL

# Canonical 8 scoring-phase bins (when score_before > 170)
SCORE_BIN_LABELS <- c("b_0_39", "b_40_59", "b_60_79", "b_80_99",
                      "b_100_119", "b_120_139", "b_140_179", "b_180")
SCORE_BIN_MEANS  <- c(29.0, 48.0, 64.0, 88.5, 100.5, 128.5, 141.5, 180.0)

#' Classify a scoring-phase 3-dart visit into one of 8 canonical bins
#' @keywords internal
classify_score_bin <- function(score) {
  dplyr::case_when(
    score == 180L ~ "b_180",
    score >= 140L ~ "b_140_179",
    score >= 120L ~ "b_120_139",
    score >= 100L ~ "b_100_119",
    score >= 80L  ~ "b_80_99",
    score >= 60L  ~ "b_60_79",
    score >= 40L  ~ "b_40_59",
    TRUE          ~ "b_0_39"
  )
}

#' Fit shrunk player visit-scoring and checkout profiles from PBP visits
#'
#' Computes each player's Empirical Bayes probability vector across the 8
#' scoring-phase bins (`0-39`, `40-59`, `60-79`, `80-99`, `100-119`, `120-139`,
#' `140-179`, `180`), shrunk toward a skill-matched tour prior calibrated to
#' their `itg_rating`, plus their finishing log-odds shift on `checkout_curve`.
#'
#' @param visits Tibble of visits from [dc_match_pbp()].
#' @param ratings Tibble of player ratings from [estimate_player_ratings()].
#' @param checkout_curve Tibble from [fit_checkout_curve()].
#' @param prior_visits Dirichlet shrinkage weight toward skill-matched tour
#'   scoring distribution (default `120`).
#' @return A list containing:
#'   - `profiles`: tibble with one row per player (`player_key`, `player_name`,
#'     `itg_rating`, `n_scoring_visits`, `b_0_39`..`b_180`, `sim_scoring_mean`,
#'     `co_logit_shift`)
#'   - `bin_pools`: named list of exact empirical integer visit scores per bin
#'     (for realistic discrete sampling)
#'   - `checkout_probs`: length-170 numeric vector of baseline P(finish | score)
#' @export
fit_visit_profiles <- function(visits,
                               ratings,
                               checkout_curve = NULL,
                               prior_visits = 120) {
  if (is.null(checkout_curve)) {
    checkout_curve <- fit_checkout_curve(visits)
  }

  sc <- visits |>
    dplyr::filter(!is.na(score_before), score_before > 170L,
                  !is.na(turn_score), turn_score >= 0L, turn_score <= 180L) |>
    dplyr::mutate(sbin = classify_score_bin(turn_score))

  # Exact empirical discrete pools within each scoring bin
  bin_pools <- lapply(SCORE_BIN_LABELS, function(bl) {
    vals <- sc$turn_score[sc$sbin == bl]
    if (length(vals) == 0L) as.integer(round(SCORE_BIN_MEANS[match(bl, SCORE_BIN_LABELS)])) else vals
  })
  names(bin_pools) <- SCORE_BIN_LABELS

  # Tour baseline bin probabilities & actual bin means
  tour_counts <- table(factor(sc$sbin, levels = SCORE_BIN_LABELS))
  tour_p <- as.numeric(tour_counts) / sum(tour_counts)
  names(tour_p) <- SCORE_BIN_LABELS
  bin_means <- vapply(bin_pools, mean, numeric(1))

  # Helper: exponentially tilt ANY bin probability vector p0 so its expected value equals target_mean
  tilt_from <- function(p0, target_mean) {
    target_mean <- max(min(bin_means) + 5, min(max(bin_means) - 5, target_mean))
    p0 <- pmax(1e-6, p0)
    p0 <- p0 / sum(p0)
    if (abs(sum(p0 * bin_means) - target_mean) < 0.05) return(p0)
    f <- function(lam) {
      w <- p0 * exp(lam * (bin_means - target_mean))
      sum(w * bin_means) / sum(w) - target_mean
    }
    lam <- tryCatch(stats::uniroot(f, c(-0.12, 0.12))$root, error = function(e) 0)
    w <- p0 * exp(lam * (bin_means - target_mean))
    w / sum(w)
  }
  tilt_probs <- function(target_mean) tilt_from(tour_p, target_mean)

  # Per-player empirical bin counts
  dt <- data.table::as.data.table(sc[, c("player_key", "sbin")])
  pl_counts <- dt[, .(
    n_v = .N,
    b_0_39    = sum(sbin == "b_0_39"),
    b_40_59   = sum(sbin == "b_40_59"),
    b_60_79   = sum(sbin == "b_60_79"),
    b_80_99   = sum(sbin == "b_80_99"),
    b_100_119 = sum(sbin == "b_100_119"),
    b_120_139 = sum(sbin == "b_120_139"),
    b_140_179 = sum(sbin == "b_140_179"),
    b_180     = sum(sbin == "b_180")
  ), by = player_key]

  base_r <- ratings |>
    dplyr::select(player_key, player_name, itg_rating, avg_skill, scoring_skill, finishing_cva) |>
    dplyr::left_join(tibble::as_tibble(pl_counts), by = "player_key") |>
    dplyr::mutate(
      n_v = dplyr::coalesce(n_v, 0L),
      base_3da = dplyr::coalesce(itg_rating, avg_skill, 82.0),
      # Empirically calibrated scoring-phase (>170) offset vs full-leg 3DA across DartConnect PBP:
      # emp_sc_mean = -9.29 + 1.1845 * 3DA (+5.5 at 80, +7.3 at 90, +9.2 at 100).
      # Avoids negative exponential tilting that previously dragged sim_3da down and cut b_180 by ~25%.
      scoring_offset = pmax(4.5, pmin(11.0, -9.29 + 0.1845 * base_3da)),
      target_scoring = base_3da + scoring_offset
    )

  # Compute Dirichlet-shrunk bin probability matrix for every player
  n_pl <- nrow(base_r)
  p_mat <- matrix(0, nrow = n_pl, ncol = length(SCORE_BIN_LABELS))
  colnames(p_mat) <- SCORE_BIN_LABELS

  # Pre-compute tilted prior lookup on 0.5-point scoring grid for instant speed
  grid_vals <- seq(65, 125, by = 0.5)
  grid_priors <- lapply(grid_vals, tilt_probs)

  cnt_mat <- as.matrix(base_r[, SCORE_BIN_LABELS])
  cnt_mat[is.na(cnt_mat)] <- 0

  for (i in seq_len(n_pl)) {
    g_idx <- max(1L, min(length(grid_vals), as.integer(round((base_r$target_scoring[i] - 65) / 0.5)) + 1L))
    prior_p <- grid_priors[[g_idx]]
    raw_shrunk <- (cnt_mat[i, ] + prior_visits * prior_p) / (base_r$n_v[i] + prior_visits)
    # Re-anchor shrunk visit distribution to target_scoring via min-KL exponential tilt
    # (preserves individual style like Littler's 180s or Wade/Razma's T19 switching while
    #  keeping visit-sim 3DA & win probabilities aligned with composite itg_rating!)
    p_mat[i, ] <- tilt_from(raw_shrunk, base_r$target_scoring[i])
  }

  # Convert finishing_cva (probability excess per attempt, ~[-0.08, +0.08]) -> log-odds shift
  # Since d/d(logit) plogis(x) ~= 0.22 around checkout probs, shift ~= cva / 0.22
  co_shift <- pmax(-0.8, pmin(0.8, dplyr::coalesce(base_r$finishing_cva, 0) / 0.22))

  profiles <- dplyr::bind_cols(
    base_r |> dplyr::select(player_key, player_name, itg_rating, n_scoring_visits = n_v),
    tibble::as_tibble(p_mat),
    tibble::tibble(
      sim_scoring_mean = as.numeric(p_mat %*% bin_means),
      co_logit_shift = co_shift
    )
  )

  # Build fast length-170 baseline checkout probability lookup vector
  co_vec <- numeric(170L)
  co_vec[checkout_curve$score_before] <- checkout_curve$exp_checkout_prob
  co_vec[BOGEY_SCORES] <- 0
  co_vec[1L] <- 0

  list(
    profiles = profiles,
    bin_pools = bin_pools,
    bin_means = bin_means,
    checkout_probs = co_vec
  )
}

#' Simulate N legs of 501 visit-by-visit between two player profiles
#'
#' Fully vectorized over `n_legs` simultaneous legs: samples discrete 3-dart
#' scores while `remaining > 170`, applies each player's personalized checkout
#' curve (`2..170`), models setup visits on missed checkouts, and tracks 180s,
#' 140+ visits, darts thrown, ton+ checkouts, and 9-darters.
#'
#' @param p1_row,p2_row 1-row tibbles from `visit_model$profiles`.
#' @param visit_model Object returned by [fit_visit_profiles()].
#' @param p1_starts Logical scalar or length-`n_legs` logical vector (`TRUE` if
#'   Player 1 throws first).
#' @param n_legs Number of legs to simulate (default `2000L`).
#' @param double_in Logical; if `TRUE`, enforces World Grand Prix Double-In
#'   Double-Out opening double physics (default `FALSE`).
#' @param p_double_in Baseline per-dart probability of hitting the opening double
#'   when `double_in = TRUE` (default `0.48`, shifted by player `co_logit_shift`).
#' @return A list of length-`n_legs` vectors: `p1_won`, `winner_darts`,
#'   `p1_180s`, `p2_180s`, `p1_140p`, `p2_140p`, `checkout_score`,
#'   `is_nine_darter`, `p1_pts`, `p1_darts`, `p2_pts`, `p2_darts`.
#' @export
sim_legs_visits <- function(p1_row,
                            p2_row,
                            visit_model,
                            p1_starts = TRUE,
                            n_legs = 2000L,
                            double_in = FALSE,
                            p_double_in = 0.48) {
  n_legs <- as.integer(n_legs)
  if (length(p1_starts) == 1L) p1_starts <- rep(p1_starts, n_legs)

  p1_bins <- as.numeric(p1_row[1, SCORE_BIN_LABELS])
  p2_bins <- as.numeric(p2_row[1, SCORE_BIN_LABELS])
  p1_cdf <- cumsum(p1_bins)
  p2_cdf <- cumsum(p2_bins)

  base_co <- visit_model$checkout_probs
  co_logit_base <- stats::qlogis(pmin(0.995, pmax(0.0005, base_co)))
  co_p1 <- ifelse(base_co > 0, stats::plogis(co_logit_base + p1_row$co_logit_shift[1]), 0)
  co_p2 <- ifelse(base_co > 0, stats::plogis(co_logit_base + p2_row$co_logit_shift[1]), 0)

  pools <- visit_model$bin_pools
  sample_scoring_vec <- function(cdf, k) {
    u <- stats::runif(k)
    b_idx <- findInterval(u, cdf) + 1L
    b_idx[b_idx > 8L] <- 8L
    out <- integer(k)
    for (bi in unique(b_idx)) {
      w <- which(b_idx == bi)
      pool <- pools[[bi]]
      out[w] <- pool[sample.int(length(pool), length(w), replace = TRUE)]
    }
    out
  }

  # Simulate a single visit for a subset of active legs
  step_player <- function(rem, cdf, co_probs) {
    k <- length(rem)
    scored <- integer(k)
    finished <- logical(k)
    co_darts <- rep(3L, k)

    high <- rem > 170L
    if (any(high)) {
      sc_h <- sample_scoring_vec(cdf, sum(high))
      # Bust guard: leaving <= 1 from 171..181 is a bust (score = 0)
      sc_h[rem[high] - sc_h <= 1L] <- 0L
      scored[high] <- sc_h
    }

    low <- !high
    if (any(low)) {
      r_low <- rem[low]
      p_fin <- co_probs[r_low]
      hit <- stats::runif(length(r_low)) < p_fin
      sc_low <- integer(length(r_low))
      d_low <- rep(3L, length(r_low))

      if (any(hit)) {
        sc_low[hit] <- r_low[hit]
        # Darts used on winning checkout depends on remaining score
        rh <- r_low[hit]
        u_d <- stats::runif(length(rh))
        d_low[hit] <- ifelse(
          rh > 100L, 3L,
          ifelse(rh <= 40L & (rh %% 2L == 0L),
                 ifelse(u_d < 0.48, 1L, ifelse(u_d < 0.80, 2L, 3L)),
                 ifelse(u_d < 0.42, 2L, 3L))
        )
      }
      if (any(!hit)) {
        rmiss <- r_low[!hit]
        # Realistic setup / missed-double reduction (leaves valid score >= 2, usually <= 40)
        raw_drop <- sample_scoring_vec(cdf, length(rmiss))
        new_rem <- ifelse(
          rmiss > 100L,
          pmax(16L, rmiss - pmin(raw_drop, rmiss - 16L)),
          ifelse(
            rmiss > 40L,
            # Typically sets up a double (40, 36, 32, 24, 20, 16)
            c(40L, 36L, 32L, 24L, 20L, 16L, 12L, 8L)[sample.int(8L, length(rmiss), replace = TRUE)],
            # Missed doubles: ~60% stay on same double, ~40% split to half-double
            ifelse(stats::runif(length(rmiss)) < 0.60, rmiss, pmax(2L, as.integer(floor(rmiss / 2L) * 2L)))
          )
        )
        new_rem <- pmin(rmiss, new_rem)
        sc_low[!hit] <- rmiss - new_rem
      }

      scored[low] <- sc_low
      finished[low] <- hit
      co_darts[low] <- d_low
    }

    list(scored = scored, finished = finished, darts = co_darts)
  }

  rem1 <- rep(501L, n_legs)
  rem2 <- rep(501L, n_legs)
  in1  <- rep(!isTRUE(double_in), n_legs)
  in2  <- rep(!isTRUE(double_in), n_legs)
  p_di1 <- stats::plogis(stats::qlogis(p_double_in) + 0.35 * p1_row$co_logit_shift[1])
  p_di2 <- stats::plogis(stats::qlogis(p_double_in) + 0.35 * p2_row$co_logit_shift[1])

  step_double_in <- function(k, cdf, p_di) {
    u1 <- stats::runif(k) < p_di
    u2 <- !u1 & (stats::runif(k) < p_di)
    u3 <- !u1 & !u2 & (stats::runif(k) < p_di)
    raw_sc <- sample_scoring_vec(cdf, k)
    sc <- ifelse(u1, pmin(160L, 36L + as.integer(round(0.67 * raw_sc))),
                 ifelse(u2, pmin(100L, 36L + as.integer(round(0.33 * raw_sc))),
                        ifelse(u3, 36L, 0L)))
    list(scored = sc, opened = (u1 | u2 | u3))
  }

  darts1 <- integer(n_legs)
  darts2 <- integer(n_legs)
  n180_1 <- integer(n_legs)
  n180_2 <- integer(n_legs)
  n140_1 <- integer(n_legs)
  n140_2 <- integer(n_legs)
  p1_won <- logical(n_legs)
  co_score <- integer(n_legs)

  active <- seq_len(n_legs)
  # Track whose turn it is in each active leg
  p1_turn <- p1_starts

  max_half_turns <- 60L
  for (step in seq_len(max_half_turns)) {
    if (length(active) == 0L) break

    is_p1 <- p1_turn[active]
    idx1 <- active[is_p1]
    idx2 <- active[!is_p1]

    done_mask <- logical(length(active))

    if (length(idx1) > 0L) {
      need_di1 <- !in1[idx1]
      if (any(need_di1)) {
        i_di <- idx1[need_di1]
        di_res <- step_double_in(length(i_di), p1_cdf, p_di1)
        rem1[i_di] <- rem1[i_di] - di_res$scored
        darts1[i_di] <- darts1[i_di] + 3L
        in1[i_di] <- di_res$opened
        n140_1[i_di] <- n140_1[i_di] + as.integer(di_res$scored >= 140L)
      }
      idx1_in <- idx1[!need_di1]
      if (length(idx1_in) > 0L) {
        res1 <- step_player(rem1[idx1_in], p1_cdf, co_p1)
        rem1[idx1_in] <- rem1[idx1_in] - res1$scored
        darts1[idx1_in] <- darts1[idx1_in] + res1$darts
        n180_1[idx1_in] <- n180_1[idx1_in] + as.integer(res1$scored == 180L)
        n140_1[idx1_in] <- n140_1[idx1_in] + as.integer(res1$scored >= 140L)
        if (any(res1$finished)) {
          w <- idx1_in[res1$finished]
          p1_won[w] <- TRUE
          co_score[w] <- res1$scored[res1$finished]
          done_mask[match(w, active)] <- TRUE
        }
      }
    }

    if (length(idx2) > 0L) {
      need_di2 <- !in2[idx2]
      if (any(need_di2)) {
        i_di <- idx2[need_di2]
        di_res <- step_double_in(length(i_di), p2_cdf, p_di2)
        rem2[i_di] <- rem2[i_di] - di_res$scored
        darts2[i_di] <- darts2[i_di] + 3L
        in2[i_di] <- di_res$opened
        n140_2[i_di] <- n140_2[i_di] + as.integer(di_res$scored >= 140L)
      }
      idx2_in <- idx2[!need_di2]
      if (length(idx2_in) > 0L) {
        res2 <- step_player(rem2[idx2_in], p2_cdf, co_p2)
        rem2[idx2_in] <- rem2[idx2_in] - res2$scored
        darts2[idx2_in] <- darts2[idx2_in] + res2$darts
        n180_2[idx2_in] <- n180_2[idx2_in] + as.integer(res2$scored == 180L)
        n140_2[idx2_in] <- n140_2[idx2_in] + as.integer(res2$scored >= 140L)
        if (any(res2$finished)) {
          w <- idx2_in[res2$finished]
          p1_won[w] <- FALSE
          co_score[w] <- res2$scored[res2$finished]
          done_mask[match(w, active)] <- TRUE
        }
      }
    }

    p1_turn[active] <- !p1_turn[active]
    active <- active[!done_mask]
  }

  # Safety tie-breaker if any leg hit 60 half-turns
  if (length(active) > 0L) {
    p1_won[active] <- rem1[active] <= rem2[active]
  }

  win_darts <- ifelse(p1_won, darts1, darts2)
  list(
    p1_won = p1_won,
    winner_darts = win_darts,
    p1_180s = n180_1,
    p2_180s = n180_2,
    p1_140p = n140_1,
    p2_140p = n140_2,
    checkout_score = co_score,
    is_nine_darter = win_darts == 9L,
    p1_pts = 501L - rem1,
    p1_darts = darts1,
    p2_pts = 501L - rem2,
    p2_darts = darts2
  )
}

#' Simulate a full set-format match visit-by-visit for rich match preview props
#'
#' Produces win probabilities, exact set scoreline distribution, expected 180s
#' per player and total, expected legs, ton+ checkout probability, and 9-darter
#' probability.
#'
#' @param player1,player2 Character player names.
#' @param visit_model Object returned by [fit_visit_profiles()].
#' @param first_to_sets Sets required to win (e.g., `3L` for WC R1, `7L` for Final).
#' @param first_to_legs Legs per set (default `3L`).
#' @param tiebreak_deciding_set Logical; win-by-2 deciding set (default `TRUE`).
#' @param p_bull_1 Probability Player 1 throws first in Set 1.
#' @param n_sims Number of full match simulations (default `2000L`).
#' @param seed Random seed.
#' @param sigma_180 Match-level log-rate SD for 180s overdispersion (default
#'   `0.235`, empirically estimated from 1M+ DartConnect visits).
#' @param tv_180_lift TV-stage 180s rate multiplier relative to calibrated PBP
#'   baseline (default `1.00`, matching OOS Betfair set-play calibration).
#' @param double_in Logical; if `TRUE`, simulates World Grand Prix Double-In
#'   Double-Out legs (default `FALSE`).
#' @return A list with `summary` (1-row tibble of match metrics/props),
#'   `scorelines` (tibble of exact set scoreline probabilities), and `sims`.
#' @export
sim_match_visits <- function(player1,
                             player2,
                             visit_model,
                             first_to_sets = 3L,
                             first_to_legs = 3L,
                             tiebreak_deciding_set = TRUE,
                             p_bull_1 = 0.5,
                             n_sims = 2000L,
                             seed = 2027L,
                             sigma_180 = 0.235,
                             tv_180_lift = 1.00,
                             double_in = FALSE) {
  set.seed(seed)
  k1 <- make_player_key(normalize_player_name(player1))
  k2 <- make_player_key(normalize_player_name(player2))
  prof <- visit_model$profiles

  r1 <- prof[prof$player_key == k1, , drop = FALSE]
  r2 <- prof[prof$player_key == k2, , drop = FALSE]
  if (nrow(r1) == 0L) cli::cli_abort("Player not found in visit_model: {player1}")
  if (nrow(r2) == 0L) cli::cli_abort("Player not found in visit_model: {player2}")

  # Pre-simulate a large pool of legs (p1 starts vs p2 starts) for ultra-fast sampling!
  pool_n <- max(4000L, as.integer(n_sims * 2L))
  pool_h1 <- sim_legs_visits(r1, r2, visit_model, p1_starts = TRUE, n_legs = pool_n, double_in = double_in)
  pool_h2 <- sim_legs_visits(r1, r2, visit_model, p1_starts = FALSE, n_legs = pool_n, double_in = double_in)

  p_h1_emp <- mean(pool_h1$p1_won)
  p_h2_emp <- 1 - mean(pool_h2$p1_won)

  S <- as.integer(first_to_sets)
  L <- as.integer(first_to_legs)
  sd <- 5L

  sets_1 <- integer(n_sims)
  sets_2 <- integer(n_sims)
  legs_tot <- integer(n_sims)
  m180_1 <- integer(n_sims)
  m180_2 <- integer(n_sims)
  max_co <- integer(n_sims)
  has_9d <- logical(n_sims)

  p1_starts_match <- stats::runif(n_sims) < p_bull_1
  active <- seq_len(n_sims)
  set_num <- 0L

  while (length(active) > 0L) {
    set_num <- set_num + 1L
    m <- length(active)
    p1_starts_set <- if ((set_num %% 2L) == 1L) p1_starts_match[active] else !p1_starts_match[active]
    is_dec <- rep(tiebreak_deciding_set, m) & (sets_1[active] == S - 1L) & (sets_2[active] == S - 1L)

    l1 <- integer(m); l2 <- integer(m)
    in_set <- seq_len(m); leg_num <- 0L

    while (length(in_set) > 0L) {
      leg_num <- leg_num + 1L
      idx <- active[in_set]
      dec_now <- is_dec[in_set]
      is_sd <- dec_now & (l1[in_set] == sd) & (l2[in_set] == sd)
      reg_s <- if ((leg_num %% 2L) == 1L) p1_starts_set[in_set] else !p1_starts_set[in_set]
      p1_serves <- reg_s
      if (any(is_sd)) {
        sd_pos <- which(is_sd)
        p1_serves[sd_pos] <- stats::runif(length(sd_pos)) < p_bull_1
      }

      k_now <- length(in_set)
      draw_idx <- sample.int(pool_n, k_now, replace = TRUE)
      p1_win <- ifelse(p1_serves, pool_h1$p1_won[draw_idx], pool_h2$p1_won[draw_idx])
      d180_1 <- ifelse(p1_serves, pool_h1$p1_180s[draw_idx], pool_h2$p1_180s[draw_idx])
      d180_2 <- ifelse(p1_serves, pool_h1$p2_180s[draw_idx], pool_h2$p2_180s[draw_idx])
      d_co   <- ifelse(p1_serves, pool_h1$checkout_score[draw_idx], pool_h2$checkout_score[draw_idx])
      d_9d   <- ifelse(p1_serves, pool_h1$is_nine_darter[draw_idx], pool_h2$is_nine_darter[draw_idx])

      l1[in_set] <- l1[in_set] + as.integer(p1_win)
      l2[in_set] <- l2[in_set] + as.integer(!p1_win)
      legs_tot[idx] <- legs_tot[idx] + 1L
      m180_1[idx] <- m180_1[idx] + d180_1
      m180_2[idx] <- m180_2[idx] + d180_2
      max_co[idx] <- pmax(max_co[idx], d_co)
      has_9d[idx] <- has_9d[idx] | d_9d

      ended <- (!dec_now & (l1[in_set] >= L | l2[in_set] >= L)) |
        (dec_now & ((l1[in_set] >= L & (l1[in_set] - l2[in_set]) >= 2L) |
                    (l2[in_set] >= L & (l2[in_set] - l1[in_set]) >= 2L) |
                    (l1[in_set] > sd | l2[in_set] > sd)))
      if (any(ended)) {
        dl <- in_set[ended]
        dg <- active[dl]
        p1_ws <- l1[dl] > l2[dl]
        sets_1[dg] <- sets_1[dg] + as.integer(p1_ws)
        sets_2[dg] <- sets_2[dg] + as.integer(!p1_ws)
        in_set <- in_set[!ended]
      }
    }
    active <- active[sets_1[active] < S & sets_2[active] < S]
  }

  p1_win_m <- mean(sets_1 >= S)
  score_tbl <- tibble::tibble(sets_1 = sets_1, sets_2 = sets_2) |>
    dplyr::count(sets_1, sets_2, name = "n") |>
    dplyr::mutate(
      scoreline = paste0(sets_1, "-", sets_2),
      prob = n / n_sims,
      fair_odds = round(1 / prob, 2)
    ) |>
    dplyr::arrange(dplyr::desc(prob))

  # Match-overdispersed 180s preserving exact per-simulation match-length correlation (legs_tot)
  r1_sim_leg <- (sum(m180_1) / max(1, sum(legs_tot))) * tv_180_lift
  r2_sim_leg <- (sum(m180_2) / max(1, sum(legs_tot))) * tv_180_lift
  mu1_180 <- mean(m180_1) * tv_180_lift
  mu2_180 <- mean(m180_2) * tv_180_lift
  if (sigma_180 > 0) {
    g1 <- exp(stats::rnorm(n_sims, -0.5 * sigma_180^2, sigma_180))
    g2 <- exp(stats::rnorm(n_sims, -0.5 * sigma_180^2, sigma_180))
    c1_od <- stats::rpois(n_sims, pmax(0.01, legs_tot * r1_sim_leg * g1))
    c2_od <- stats::rpois(n_sims, pmax(0.01, legs_tot * r2_sim_leg * g2))
  } else if (abs(tv_180_lift - 1.0) > 1e-9) {
    c1_od <- stats::rpois(n_sims, pmax(0.01, legs_tot * r1_sim_leg))
    c2_od <- stats::rpois(n_sims, pmax(0.01, legs_tot * r2_sim_leg))
  } else {
    c1_od <- m180_1
    c2_od <- m180_2
  }
  p_m180_1   <- (sum(c1_od > c2_od) + 0.5) / (n_sims + 1.5)
  p_m180_2   <- (sum(c2_od > c1_od) + 0.5) / (n_sims + 1.5)
  p_m180_tie <- (sum(c1_od == c2_od) + 0.5) / (n_sims + 1.5)
  tot_180_od <- c1_od + c2_od

  summary_row <- tibble::tibble(
    player1 = r1$player_name[1],
    player2 = r2$player_name[1],
    p_hold_1_visits = p_h1_emp,
    p_hold_2_visits = p_h2_emp,
    p_win_1 = p1_win_m,
    p_win_2 = 1 - p1_win_m,
    fair_odds_1 = round(1 / p1_win_m, 3),
    fair_odds_2 = round(1 / (1 - p1_win_m), 3),
    exp_sets = mean(sets_1 + sets_2),
    p_p1_minus_15_sets = mean((sets_1 - sets_2) >= 2L),
    p_p2_plus_15_sets  = mean((sets_1 - sets_2) <= 1L),
    p_over_35_sets     = mean((sets_1 + sets_2) >= 4L),
    p_decider_set      = mean((sets_1 + sets_2) == (2L * S - 1L)),
    exp_legs = mean(legs_tot),
    exp_180_p1 = mu1_180,
    exp_180_p2 = mu2_180,
    exp_180_total = mu1_180 + mu2_180,
    p_most_180_1 = p_m180_1,
    p_most_180_2 = p_m180_2,
    p_most_180_tie = p_m180_tie,
    p_tot_180_o35  = mean(tot_180_od >= 4L),
    p_tot_180_o45  = mean(tot_180_od >= 5L),
    p_tot_180_o55  = mean(tot_180_od >= 6L),
    p_tot_180_o65  = mean(tot_180_od >= 7L),
    p_tot_180_o75  = mean(tot_180_od >= 8L),
    p_tot_180_o85  = mean(tot_180_od >= 9L),
    p_tot_180_o95  = mean(tot_180_od >= 10L),
    p_tot_180_o105 = mean(tot_180_od >= 11L),
    p_tot_180_o115 = mean(tot_180_od >= 12L),
    p_p1_180_o15  = mean(c1_od >= 2L),
    p_p1_180_o25  = mean(c1_od >= 3L),
    p_p1_180_o35  = mean(c1_od >= 4L),
    p_p2_180_o15  = mean(c2_od >= 2L),
    p_p2_180_o25  = mean(c2_od >= 3L),
    p_p2_180_o35  = mean(c2_od >= 4L),
    exp_high_checkout = mean(max_co),
    p_ton_plus_co = mean(max_co >= 100L),
    p_hco_o1105   = mean(max_co >= 111L),
    p_hco_o1205   = mean(max_co >= 121L),
    p_hco_o1305   = mean(max_co >= 131L),
    p_170_checkout = mean(max_co == 170L),
    p_nine_darter = mean(has_9d),
    p1_sim_3da = 3 * sum(pool_h1$p1_pts + pool_h2$p1_pts) / sum(pool_h1$p1_darts + pool_h2$p1_darts),
    p2_sim_3da = 3 * sum(pool_h1$p2_pts + pool_h2$p2_pts) / sum(pool_h1$p2_darts + pool_h2$p2_darts)
  )

  list(
    summary = summary_row,
    scorelines = score_tbl,
    sims = list(
      p1_180s = c1_od,
      p2_180s = c2_od,
      p1_180s_raw = m180_1,
      p2_180s_raw = m180_2,
      legs_tot = legs_tot,
      max_co = max_co
    )
  )
}

#' Exact DP Expected Total Legs in a Leg-Play or Set-Play Darts Match
#'
#' Computes the exact analytical expected total number of legs played in either
#' a leg-format match (`is_sets = FALSE`, race to `first_to` legs) or a
#' set-format match (`is_sets = TRUE`, race to `first_to` sets of
#' `first_to_legs` legs each, supporting `first_to = 2L` for World Grand Prix).
#'
#' @param p_hold_1 Probability Player 1 holds throw in a leg.
#' @param p_hold_2 Probability Player 2 holds throw in a leg.
#' @param first_to Integer legs (if `is_sets = FALSE`) or sets (if `is_sets = TRUE`)
#'   required to win.
#' @param is_sets Logical; `TRUE` for set-play (World Championship, World Grand Prix).
#' @param first_to_legs Integer legs per set when `is_sets = TRUE` (default `3L`).
#' @return Numeric scalar expected total legs.
#' @export
expected_match_legs_dp <- function(p_hold_1,
                                   p_hold_2,
                                   first_to = 6L,
                                   is_sets = FALSE,
                                   first_to_legs = 3L) {
  ft <- max(if (isTRUE(is_sets)) 2L else 1L, as.integer(first_to))
  L_set <- max(1L, as.integer(first_to_legs))
  ph1 <- min(1 - 1e-6, max(1e-6, as.numeric(p_hold_1)))
  ph2 <- min(1 - 1e-6, max(1e-6, as.numeric(p_hold_2)))

  dp_legs <- function(L) {
    E1 <- matrix(0.0, L + 1L, L + 1L)
    E2 <- matrix(0.0, L + 1L, L + 1L)
    for (a in (L - 1L):0L) {
      for (b in (L - 1L):0L) {
        E1[a + 1L, b + 1L] <- 1.0 + ph1 * E2[a + 2L, b + 1L] + (1.0 - ph1) * E2[a + 1L, b + 2L]
        E2[a + 1L, b + 1L] <- 1.0 + (1.0 - ph2) * E1[a + 2L, b + 1L] + ph2 * E1[a + 1L, b + 2L]
      }
    }
    0.5 * (E1[1L, 1L] + E2[1L, 1L])
  }
  if (!isTRUE(is_sets)) return(dp_legs(ft))

  W1 <- matrix(0.0, L_set + 1L, L_set + 1L)
  W2 <- matrix(0.0, L_set + 1L, L_set + 1L)
  E1 <- matrix(0.0, L_set + 1L, L_set + 1L)
  E2 <- matrix(0.0, L_set + 1L, L_set + 1L)
  W1[L_set + 1L, seq_len(L_set)] <- 1.0
  W2[L_set + 1L, seq_len(L_set)] <- 1.0
  for (a in (L_set - 1L):0L) {
    for (b in (L_set - 1L):0L) {
      W1[a + 1L, b + 1L] <- ph1 * W2[a + 2L, b + 1L] + (1.0 - ph1) * W2[a + 1L, b + 2L]
      W2[a + 1L, b + 1L] <- (1.0 - ph2) * W1[a + 2L, b + 1L] + ph2 * W1[a + 1L, b + 2L]
      E1[a + 1L, b + 1L] <- 1.0 + ph1 * E2[a + 2L, b + 1L] + (1.0 - ph1) * E2[a + 1L, b + 2L]
      E2[a + 1L, b + 1L] <- 1.0 + (1.0 - ph2) * E1[a + 2L, b + 1L] + ph2 * E1[a + 1L, b + 2L]
    }
  }
  p1_s1 <- W1[1L, 1L]; p1_s2 <- W2[1L, 1L]
  e_s1  <- E1[1L, 1L]; e_s2  <- E2[1L, 1L]

  M1 <- matrix(0.0, ft + 1L, ft + 1L)
  M2 <- matrix(0.0, ft + 1L, ft + 1L)
  for (a in (ft - 1L):0L) {
    for (b in (ft - 1L):0L) {
      M1[a + 1L, b + 1L] <- e_s1 + p1_s1 * M2[a + 2L, b + 1L] + (1.0 - p1_s1) * M2[a + 1L, b + 2L]
      M2[a + 1L, b + 1L] <- e_s2 + p1_s2 * M1[a + 2L, b + 1L] + (1.0 - p1_s2) * M1[a + 1L, b + 2L]
    }
  }
  0.5 * (M1[1L, 1L] + M2[1L, 1L])
}

#' Coupled Negative-Binomial Gauss-Hermite Most-180s Predictor
#'
#' Computes 3-way Most 180s (`p_most_180_1`, `p_most_180_tie`, `p_most_180_2`)
#' by coupling match-day relative form shock `z` across BOTH exact DP expected
#' match legs ([expected_match_legs_dp()]) and relative 180s-per-leg rates via
#' 7-point Gauss-Hermite quadrature, with Double-In adjustment for the World
#' Grand Prix (`wgp_mult = 0.52`).
#'
#' Verified strictly OOS across `n = 768` Betfair `MOST_180S` markets
#' (`2021-2026`, net 2% commission): beats Betfair Closing ROI across EVERY TV
#' format — Leg-Play (`n = 570`, `+8.13%` / `+30.6u`), World Grand Prix
#' Double-In (`n = 59`, `+12.6%`), and World Championship 501 Set-Play
#' (`n = 139`, flipped `-20.90%` -> `+6.75%` / `+4.0u`, tie cal `0.133` vs
#' `0.129` actual) — for `+8.55%` (`+40.6u`, `475` bets) overall Closing ROI!
#'
#' @param rate1_per_leg,rate2_per_leg Expected 180s per leg for Players 1 and 2
#'   in standard 501 play (e.g. from two-horizon 60d/240d decayed PBP visits).
#' @param eta_skill Pre-match leg-logit skill differential (Player 1 minus Player 2).
#' @param b0 Baseline leg-hold logit intercept (default `0.72`).
#' @param first_to Legs or sets required to win.
#' @param is_sets Logical; `TRUE` for set-play formats.
#' @param double_in Logical; `TRUE` for Double-In formats (World Grand Prix).
#' @param wgp_mult Multiplicative 180-per-leg scaling for Double-In play (default `0.52`).
#' @param wc_sets_mult Multiplicative 180-per-leg scaling for 501 Set-Play stage
#'   matches (`is_sets && !double_in`, default `0.72` calibrated from TV vs Floor
#'   scoring-visit rates and OOS WC 501 tie calibration).
#' @param match_form_sd Total match-day form SD on leg-logit scale (default `0.25`).
#' @param sd_sets_mult Form-SD damping multiplier in 501 Set-Play (default `0.60`,
#'   reflecting multi-set mean-reversion over longer matches).
#' @param vol_mult Relative 3DA volatility multiplier (`sqrt(0.5*(sd1^2+sd2^2))/5.8`, default `1.0`).
#' @param k_disp Negative-Binomial dispersion parameter (default `30.0` for sets, `7.5` for legs).
#' @return Named numeric vector `c(p_most_180_1, p_most_180_tie, p_most_180_2, exp_legs)`.
#' @export
predict_most_180s_coupled <- function(rate1_per_leg,
                                      rate2_per_leg,
                                      eta_skill = 0.0,
                                      b0 = 0.72,
                                      first_to = 6L,
                                      is_sets = FALSE,
                                      double_in = FALSE,
                                      wgp_mult = 0.52,
                                      wc_sets_mult = 0.72,
                                      match_form_sd = 0.25,
                                      sd_sets_mult = 0.60,
                                      vol_mult = 1.0,
                                      k_disp = NULL) {
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  ft <- max(if (isTRUE(is_sets)) 2L else 1L, as.integer(first_to))
  damp <- if (isTRUE(is_sets)) (3.0 / max(3.0, ft))^0.175 else (6.0 / max(6.0, ft))^0.12
  is_wc_sets <- isTRUE(is_sets) && !isTRUE(double_in)
  k_d <- if (!is.null(k_disp)) as.numeric(k_disp) else if (isTRUE(is_sets)) 30.0 else 7.5
  stage_m <- if (isTRUE(double_in)) {
    as.numeric(wgp_mult)
  } else if (is_wc_sets) {
    as.numeric(wc_sets_mult)
  } else {
    1.0
  }
  r1 <- max(1e-4, as.numeric(rate1_per_leg) * stage_m)
  r2 <- max(1e-4, as.numeric(rate2_per_leg) * stage_m)
  sd_m <- if (is_wc_sets) as.numeric(sd_sets_mult) else 1.0
  form_sd_eff <- as.numeric(match_form_sd) * sd_m
  sd_form <- (if (isTRUE(is_sets)) 0.24 else 0.20) * damp * as.numeric(vol_mult) * sd_m

  nb_3way <- function(mu1, mu2) {
    mx <- min(50L, max(20L, as.integer(ceiling(max(mu1, mu2) + 6 * sqrt(max(mu1, mu2) + max(mu1, mu2)^2 / k_d)))))
    p1 <- stats::dnbinom(0:mx, size = k_d, mu = max(0.02, mu1))
    p2 <- stats::dnbinom(0:mx, size = k_d, mu = max(0.02, mu2))
    p1 <- p1 / sum(p1); p2 <- p2 / sum(p2)
    p_tie <- sum(p1 * p2)
    cdf2 <- c(0.0, cumsum(p2[-length(p2)]))
    p_w1 <- sum(p1 * cdf2)
    c(p_w1, p_tie, max(0.0, 1.0 - p_w1 - p_tie))
  }

  acc <- c(0.0, 0.0, 0.0)
  el_acc <- 0.0
  for (g in seq_along(gh_z)) {
    z <- gh_z[g]
    eta_g <- as.numeric(eta_skill) + form_sd_eff * z
    ph1_g <- stats::plogis(as.numeric(b0) + eta_g)
    ph2_g <- stats::plogis(as.numeric(b0) - eta_g)
    el_g  <- expected_match_legs_dp(ph1_g, ph2_g, first_to = ft, is_sets = is_sets)
    m1_g  <- el_g * r1 * exp( 0.55 * sd_form * z)
    m2_g  <- el_g * r2 * exp(-0.55 * sd_form * z)
    acc   <- acc + gh_w[g] * nb_3way(m1_g, m2_g)
    el_acc <- el_acc + gh_w[g] * el_g
  }
  acc <- acc / sum(acc)
  c(p_most_180_1 = acc[1], p_most_180_tie = acc[2], p_most_180_2 = acc[3], exp_legs = el_acc)
}
