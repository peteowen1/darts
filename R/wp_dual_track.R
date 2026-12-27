#' Dual-Track Live Leg & Match Win Probability and Zero-Sum WPA
#'
#' Implements the Dual-Track in-game modeling architecture for 501 Darts:
#' - **Track A (`wp_neutral`, `wpa_neutral`)**: 100% player-blind exact 1D
#'   visit-to-finish + leg/set/match Dynamic Programming using tour-average
#'   visit and checkout kernels. Satisfies exact opening symmetry
#'   (`wp_neutral == 0.500000` pre-bull) and exact zero-sum telescoping
#'   conservation (`wpa_p1 + wpa_p2 == 0`) across every visit, leg, and match.
#'   Powers fair clutch WPA attribution regardless of favourite/underdog status.
#' - **Track B (`wp_full`, `wpa_full`)**: Combines strictly causal pre-match
#'   player strength (Model v6 leg-logit `eta_skill`, `match_form_sd` via
#'   7-point Gauss-Hermite quadrature, plus player-specific scoring/checkout
#'   visit-to-finish DP kernels) with exact live leg, set, and match state.
#'   Maintains exact zero-jump continuity across leg boundaries and exact
#'   zero-sum telescoping conservation.
#'
#' @name wp-dual-track
NULL

# Internal 7-point standard-Normal Gauss-Hermite nodes and weights
.WP_GH_Z <- c(-3.7504397177, -2.3667594107, -1.1544053947, 0.0,
               1.1544053947,  2.3667594107,  3.7504397177)
.WP_GH_W <- {
  w <- c(0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571,
         0.2401231786, 0.0307571240, 0.0005482689)
  w / sum(w)
}

#' Exponentially tilt a discrete score distribution to hit a target mean
#' @keywords internal
.tilt_discrete_pmf <- function(scores, probs, target_mean) {
  p0 <- pmax(1e-12, as.numeric(probs))
  p0 <- p0 / sum(p0)
  s <- as.numeric(scores)
  mu0 <- sum(s * p0)
  s_lo <- min(s) + 2.0
  s_hi <- max(s) - 2.0
  tgt <- max(s_lo, min(s_hi, as.numeric(target_mean)))
  if (abs(mu0 - tgt) < 1e-4) return(p0)
  f <- function(lam) {
    ex <- lam * (s - tgt)
    ex <- ex - max(ex)
    w <- p0 * exp(ex)
    sum(w * (s - tgt)) / sum(w)
  }
  lam <- tryCatch(stats::uniroot(f, c(-0.15, 0.15), tol = 1e-8)$root,
                  error = function(e) 0.0)
  ex <- lam * (s - tgt)
  ex <- ex - max(ex)
  w <- p0 * exp(ex)
  w / sum(w)
}

#' Solve 1D visit-to-finish PMF and survival matrices for states 1..501
#' @keywords internal
.solve_1d_leg_dp <- function(s_open, w_open, setup_list, miss_list, p_co,
                             max_visits = 20L, setup_tilt = 0.0) {
  # Build sparse 500x500 transition matrix M for non-absorbing transitions r -> r' (r, r' in 2..501)
  # Row i corresponds to remaining score r = i + 1 (i = 1..500 -> r = 2..501).
  # Entry M[r - 1, r' - 1] = P(rem moves from r to r' in 1 visit without finishing).
  n_st <- 500L
  ii <- vector("list", n_st)
  jj <- vector("list", n_st)
  xx <- vector("list", n_st)

  # r = 2..170: conditional on missing checkout (prob 1 - p_co[r])
  for (r in 2L:170L) {
    stay_p <- 1.0 - p_co[r]
    if (stay_p <= 0) next
    ml <- miss_list[[r]]
    ii[[r - 1L]] <- rep.int(r - 1L, length(ml$rem))
    jj[[r - 1L]] <- ml$rem - 1L
    xx[[r - 1L]] <- stay_p * ml$prob
  }

  # r = 171..220: setup zone
  for (r in 171L:220L) {
    sl <- setup_list[[r - 170L]]
    pr <- sl$prob
    if (abs(setup_tilt) > 1e-8 && length(pr) > 1L) {
      drops <- r - sl$rem
      ex <- setup_tilt * (drops - sum(drops * pr))
      ex <- ex - max(ex)
      pr <- pr * exp(ex)
      pr <- pr / sum(pr)
    }
    ii[[r - 1L]] <- rep.int(r - 1L, length(sl$rem))
    jj[[r - 1L]] <- sl$rem - 1L
    xx[[r - 1L]] <- pr
  }

  # r = 221..501: open scoring (translation-invariant)
  n_op <- length(s_open)
  for (r in 221L:501L) {
    ii[[r - 1L]] <- rep.int(r - 1L, n_op)
    jj[[r - 1L]] <- (r - s_open) - 1L
    xx[[r - 1L]] <- w_open
  }

  M <- Matrix::sparseMatrix(
    i = unlist(ii, use.names = FALSE),
    j = unlist(jj, use.names = FALSE),
    x = unlist(xx, use.names = FALSE),
    dims = c(n_st, n_st)
  )

  D <- matrix(0.0, nrow = 501L, ncol = max_visits)
  v <- numeric(n_st)
  v[1L:169L] <- p_co[2L:170L]
  D[2L:501L, 1L] <- v
  for (k in 2L:max_visits) {
    v <- as.numeric(M %*% v)
    D[2L:501L, k] <- v
  }

  # Absorb any tiny residual tail (> max_visits) into final column so every row is a proper PMF
  rem_mass <- pmax(0.0, 1.0 - rowSums(D))
  rem_mass[1L] <- 0.0
  D[2L:501L, max_visits] <- D[2L:501L, max_visits] + rem_mass[2L:501L]

  # Survival matrix S[r, k] = P(T >= k | r)
  S <- matrix(0.0, nrow = 501L, ncol = max_visits)
  S[, max_visits] <- D[, max_visits]
  for (k in (max_visits - 1L):1L) {
    S[, k] <- S[, k + 1L] + D[, k]
  }
  S[2L:501L, 1L] <- 1.0

  list(D = D, S = S)
}

#' Build a default calibrated tour-average 501 Leg DP Engine (no PBP required)
#'
#' Constructs a clean analytical tour-average 501 SIDO 1D visit-to-finish DP
#' engine using standard pro scoring-bin distributions and [default_checkout_curve()].
#' Useful for unit tests and live pricing when no DartConnect PBP archive is loaded.
#'
#' @param max_visits Maximum visit horizon for the 1D DP (default `20L`).
#' @param build_skill_grid Logical; precompute 2D `(scoring_mean, co_logit_shift)`
#'   skill lookup grid for Track B `wp_full` (default `TRUE`).
#' @return An object of class `"darts_leg_dp_engine"`.
#' @export
default_leg_dp_engine <- function(max_visits = 20L, build_skill_grid = TRUE) {
  # Realistic pro open-scoring discrete distribution (mean ~98.5, SD ~38)
  s_open <- c(26L, 41L, 45L, 58L, 60L, 81L, 85L, 96L, 100L, 121L, 125L, 134L, 140L, 180L)
  w_open <- c(0.025, 0.060, 0.085, 0.045, 0.125, 0.070, 0.085, 0.045, 0.165, 0.040, 0.045, 0.030, 0.130, 0.050)
  w_open <- w_open / sum(w_open)

  cc <- default_checkout_curve()
  p_co <- numeric(170L)
  p_co[cc$score_before] <- cc$exp_checkout_prob
  p_co[BOGEY_SCORES] <- 0.0
  p_co[1L] <- 0.0

  # Realistic setup transitions for 171..220
  setup_list <- vector("list", 50L)
  for (r in 171L:220L) {
    rem_cand <- r - s_open
    ok <- rem_cand >= 2L
    rem_valid <- c(rem_cand[ok], if (any(!ok)) r else integer(0))
    prob_valid <- c(w_open[ok], if (any(!ok)) sum(w_open[!ok]) else numeric(0))
    prob_valid <- prob_valid / sum(prob_valid)
    setup_list[[r - 170L]] <- list(rem = as.integer(rem_valid), prob = prob_valid)
  }

  # Realistic missed-checkout transitions for 2..170
  miss_list <- vector("list", 170L)
  for (r in 2L:170L) {
    if (r <= 40L && (r %% 2L == 0L)) {
      half_r <- max(2L, as.integer(r / 2L))
      if (half_r == r) {
        miss_list[[r]] <- list(rem = r, prob = 1.0)
      } else {
        miss_list[[r]] <- list(rem = c(r, half_r), prob = c(0.62, 0.38))
      }
    } else if (r <= 40L) {
      ev <- max(2L, r - 1L)
      ev2 <- max(2L, as.integer(floor(ev / 2L)))
      rems <- unique(c(r, ev, ev2))
      prs <- c(0.15, 0.60, 0.25)[seq_along(rems)]
      miss_list[[r]] <- list(rem = as.integer(rems), prob = prs / sum(prs))
    } else if (r <= 100L) {
      rems <- c(40L, 36L, 32L, 24L, 20L, 16L)
      rems <- rems[rems < r]
      if (length(rems) == 0L) rems <- max(2L, r - 20L)
      miss_list[[r]] <- list(rem = as.integer(rems), prob = rep(1.0 / length(rems), length(rems)))
    } else {
      # 101..170 missed finish typically leaves 16..60
      drops <- c(60L, 80L, 95L, 100L, 120L, 130L)
      rems <- pmax(16L, r - drops)
      rems <- unique(rems[rems < r])
      if (length(rems) == 0L) rems <- max(2L, r - 40L)
      miss_list[[r]] <- list(rem = as.integer(rems), prob = rep(1.0 / length(rems), length(rems)))
    }
  }

  .assemble_leg_dp_engine(
    s_open = s_open,
    w_open = w_open,
    setup_list = setup_list,
    miss_list = miss_list,
    p_co = p_co,
    max_visits = as.integer(max_visits),
    build_skill_grid = isTRUE(build_skill_grid),
    n_train_visits = 0L
  )
}

#' Fit a Tour-Average & Skill-Indexed 501 Leg Dynamic Programming Engine from PBP
#'
#' Estimates the exact player-blind 1D visit-to-finish transition kernel
#' (`score_before > 220` open scoring PMF, `171..220` setup transitions,
#' `2..170` EB-shrunk checkout curve and missed-checkout transitions) strictly
#' from training `visits` (zero future peek). Precomputes both the tour-average
#' Track A `(D_tour, S_tour)` matrices and a 2D skill-indexed lookup grid over
#' `(scoring_mean, co_logit_shift)` for Track B.
#'
#' @param visits Optional tibble/data.table of training visits from [dc_match_pbp()].
#'   If `NULL` or fewer than `500` rows, falls back to [default_leg_dp_engine()].
#' @param max_visits Maximum visit horizon for the 1D DP (default `20L`).
#' @param prior_n Empirical Bayes shrinkage prior weight for [fit_checkout_curve()]
#'   (default `25`).
#' @param build_skill_grid Logical; precompute 2D `(scoring_mean, co_logit_shift)`
#'   skill lookup grid for Track B (default `TRUE`).
#' @return An object of class `"darts_leg_dp_engine"`.
#' @export
fit_leg_dp_engine <- function(visits = NULL,
                              max_visits = 20L,
                              prior_n = 25,
                              build_skill_grid = TRUE) {
  if (is.null(visits) || nrow(visits) < 500L) {
    return(default_leg_dp_engine(max_visits = max_visits, build_skill_grid = build_skill_grid))
  }

  dt <- data.table::as.data.table(visits)
  max_visits <- as.integer(max_visits)

  # 1. Open scoring (> 220) discrete PMF
  op <- dt[!is.na(score_before) & score_before > 220L &
             !is.na(turn_score) & turn_score >= 0L & turn_score <= 180L,
           .N, by = .(ts = as.integer(round(turn_score)))]
  if (nrow(op) == 0L) {
    return(default_leg_dp_engine(max_visits = max_visits, build_skill_grid = build_skill_grid))
  }
  data.table::setorder(op, ts)
  s_open <- op$ts
  w_open <- op$N / sum(op$N)

  # 2. Tour-average EB-shrunk checkout curve
  cc <- fit_checkout_curve(dt, prior_n = prior_n)
  p_co <- numeric(170L)
  p_co[cc$score_before] <- cc$exp_checkout_prob
  p_co[BOGEY_SCORES] <- 0.0
  p_co[1L] <- 0.0

  # 3. Setup zone (171..220) transitions
  setup_dt <- dt[!is.na(score_before) & score_before >= 171L & score_before <= 220L &
                   !is.na(score_after) & score_after >= 2L & score_after <= score_before,
                 .(score_before = as.integer(score_before),
                   score_after = as.integer(score_after))]
  setup_dt[, drop := score_before - score_after]
  setup_list <- vector("list", 50L)
  for (r in 171L:220L) {
    sub <- setup_dt[abs(score_before - r) <= 3L]
    if (nrow(sub) < 30L) sub <- setup_dt
    tab <- sub[, .N, by = drop]
    tab <- tab[(r - drop) >= 2L & drop >= 0L]
    if (nrow(tab) == 0L) {
      rem_cand <- r - s_open
      ok <- rem_cand >= 2L
      rem_v <- c(rem_cand[ok], if (any(!ok)) r else integer(0))
      pr_v <- c(w_open[ok], if (any(!ok)) sum(w_open[!ok]) else numeric(0))
      setup_list[[r - 170L]] <- list(rem = as.integer(rem_v), prob = pr_v / sum(pr_v))
    } else {
      setup_list[[r - 170L]] <- list(rem = as.integer(r - tab$drop), prob = tab$N / sum(tab$N))
    }
  }

  # 4. Missed-checkout transitions (2..170)
  miss_dt <- dt[!is.na(score_before) & score_before >= 2L & score_before <= 170L &
                  !is.na(is_checkout) & !is_checkout &
                  !is.na(score_after) & score_after >= 2L & score_after <= score_before,
                .(score_before = as.integer(score_before),
                  score_after = as.integer(score_after))]
  miss_dt[, drop := score_before - score_after]
  # Pre-index by exact score_before for fast construction
  miss_exact <- split(miss_dt$score_after, miss_dt$score_before)
  miss_list <- vector("list", 170L)
  for (r in 2L:170L) {
    vec_r <- miss_exact[[as.character(r)]]
    if (!is.null(vec_r) && length(vec_r) >= 40L) {
      tb <- tabulate(vec_r, nbins = r)
      nz <- which(tb > 0L)
      miss_list[[r]] <- list(rem = as.integer(nz), prob = tb[nz] / sum(tb[nz]))
    } else {
      sub <- miss_dt[abs(score_before - r) <= 5L]
      if (nrow(sub) < 30L) sub <- miss_dt[abs(score_before - r) <= 15L]
      if (nrow(sub) == 0L) {
        miss_list[[r]] <- list(rem = r, prob = 1.0)
      } else {
        tab <- sub[, .N, by = drop]
        tab <- tab[(r - drop) >= 2L & drop >= 0L]
        if (nrow(tab) == 0L) {
          miss_list[[r]] <- list(rem = r, prob = 1.0)
        } else {
          miss_list[[r]] <- list(rem = as.integer(r - tab$drop), prob = tab$N / sum(tab$N))
        }
      }
    }
  }

  .assemble_leg_dp_engine(
    s_open = s_open,
    w_open = w_open,
    setup_list = setup_list,
    miss_list = miss_list,
    p_co = p_co,
    max_visits = max_visits,
    build_skill_grid = isTRUE(build_skill_grid),
    n_train_visits = nrow(dt)
  )
}

#' Assemble leg DP engine with optional 2D skill grid
#' @keywords internal
.assemble_leg_dp_engine <- function(s_open, w_open, setup_list, miss_list, p_co,
                                    max_visits, build_skill_grid, n_train_visits) {
  scoring_mean_tour <- sum(s_open * w_open)
  tour_dp <- .solve_1d_leg_dp(s_open, w_open, setup_list, miss_list, p_co, max_visits = max_visits)
  p_hold_tour <- sum(tour_dp$D[501L, ] * tour_dp$S[501L, ])
  b0_tour <- stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, p_hold_tour)))

  # Precompute 2D skill-indexed grid for Track B (wp_full)
  sc_grid <- seq(72.0, 118.0, by = 2.0)
  co_grid <- c(-0.60, -0.30, 0.0, 0.30, 0.60)
  grid_D <- NULL
  grid_S <- NULL

  if (isTRUE(build_skill_grid)) {
    n_sc <- length(sc_grid)
    n_co <- length(co_grid)
    grid_D <- vector("list", n_sc * n_co)
    grid_S <- vector("list", n_sc * n_co)
    p_co_logit <- ifelse(p_co > 0, stats::qlogis(pmin(0.995, pmax(0.0005, p_co))), -Inf)
    w_var <- max(100.0, sum(w_open * (s_open - scoring_mean_tour)^2))

    for (i_sc in seq_len(n_sc)) {
      mu_t <- sc_grid[i_sc]
      w_tilt <- .tilt_discrete_pmf(s_open, w_open, mu_t)
      # Approximate tilt slope for setup zone (~ (mu_t - mu0) / Var)
      lam_setup <- max(-0.025, min(0.025, (mu_t - scoring_mean_tour) / w_var))
      for (i_co in seq_len(n_co)) {
        cs <- co_grid[i_co]
        p_co_sh <- ifelse(p_co > 0, stats::plogis(p_co_logit + cs), 0.0)
        dp_ij <- .solve_1d_leg_dp(s_open, w_tilt, setup_list, miss_list, p_co_sh,
                                  max_visits = max_visits, setup_tilt = lam_setup)
        idx <- (i_co - 1L) * n_sc + i_sc
        grid_D[[idx]] <- dp_ij$D
        grid_S[[idx]] <- dp_ij$S
      }
    }
  }

  structure(
    list(
      D_tour = tour_dp$D,
      S_tour = tour_dp$S,
      p_hold_tour = p_hold_tour,
      b0_tour = b0_tour,
      scoring_mean_tour = scoring_mean_tour,
      p_co = p_co,
      s_open = s_open,
      w_open = w_open,
      max_visits = max_visits,
      sc_grid = sc_grid,
      co_grid = co_grid,
      grid_D = grid_D,
      grid_S = grid_S,
      n_train_visits = as.integer(n_train_visits)
    ),
    class = "darts_leg_dp_engine"
  )
}

#' Retrieve or bilinearly interpolate a player's 1D visit-to-finish DP tables
#'
#' @param engine A `"darts_leg_dp_engine"` from [fit_leg_dp_engine()].
#' @param scoring_mean Optional player scoring-phase mean (`> 170`). When `NULL`,
#'   uses `engine$scoring_mean_tour`.
#' @param co_logit_shift Optional player checkout log-odds shift (default `0.0`).
#' @return Named list with `D` and `S` (`501 x max_visits` numeric matrices).
#' @export
get_player_leg_dp <- function(engine, scoring_mean = NULL, co_logit_shift = 0.0) {
  if (is.null(engine$grid_D) ||
      (is.null(scoring_mean) && (!is.finite(co_logit_shift) || abs(co_logit_shift) < 1e-8))) {
    return(list(D = engine$D_tour, S = engine$S_tour))
  }
  mu <- if (is.null(scoring_mean) || !is.finite(scoring_mean)) engine$scoring_mean_tour else as.numeric(scoring_mean)[1L]
  cs <- if (is.null(co_logit_shift) || !is.finite(co_logit_shift)) 0.0 else as.numeric(co_logit_shift)[1L]

  sc_g <- engine$sc_grid
  co_g <- engine$co_grid
  n_sc <- length(sc_g)
  n_co <- length(co_g)

  mu_c <- max(sc_g[1L], min(sc_g[n_sc], mu))
  cs_c <- max(co_g[1L], min(co_g[n_co], cs))

  i1 <- max(1L, min(n_sc - 1L, findInterval(mu_c, sc_g)))
  i2 <- i1 + 1L
  tx <- (mu_c - sc_g[i1]) / (sc_g[i2] - sc_g[i1])

  j1 <- max(1L, min(n_co - 1L, findInterval(cs_c, co_g)))
  j2 <- j1 + 1L
  ty <- (cs_c - co_g[j1]) / (co_g[j2] - co_g[j1])

  w11 <- (1.0 - tx) * (1.0 - ty)
  w21 <- tx * (1.0 - ty)
  w12 <- (1.0 - tx) * ty
  w22 <- tx * ty

  k11 <- (j1 - 1L) * n_sc + i1
  k21 <- (j1 - 1L) * n_sc + i2
  k12 <- (j2 - 1L) * n_sc + i1
  k22 <- (j2 - 1L) * n_sc + i2

  D <- w11 * engine$grid_D[[k11]] + w21 * engine$grid_D[[k21]] +
    w12 * engine$grid_D[[k12]] + w22 * engine$grid_D[[k22]]
  S <- w11 * engine$grid_S[[k11]] + w21 * engine$grid_S[[k21]] +
    w12 * engine$grid_S[[k12]] + w22 * engine$grid_S[[k22]]
  list(D = D, S = S)
}

#' Exact In-Leg Win Probability from Remaining Scores `(rem_1, rem_2)`
#'
#' Computes Player 1's exact win probability in the current 501 leg using the
#' 1D visit-to-finish DP engine. Supports both Track A (player-blind when
#' `p1_dp = NULL, p2_dp = NULL` and `p1_scoring = NULL, p2_scoring = NULL`)
#' and Track B (causal player-specific `(scoring, co_shift)` with optional
#' seamless logit anchor `target_p_leg_start` so `(501, 501)` matches the
#' match-DP hold probability with zero discontinuity).
#'
#' @param rem_1,rem_2 Integer vectors of remaining points for Player 1 and
#'   Player 2 (`0` = already finished, `2..501` = active).
#' @param p1_throws_next Logical vector; `TRUE` if Player 1 throws next.
#' @param engine A `"darts_leg_dp_engine"` from [fit_leg_dp_engine()] or
#'   [default_leg_dp_engine()].
#' @param p1_scoring,p2_scoring Optional scalar scoring-phase means for Player 1
#'   and Player 2 (Track B). Leave `NULL` for Track A (`wp_neutral`).
#' @param p1_co_shift,p2_co_shift Optional scalar checkout log-odds shifts
#'   (default `0.0`).
#' @param p1_dp,p2_dp Optional pre-fetched `list(D, S)` from [get_player_leg_dp()]
#'   (avoids redundant interpolation inside tight loops).
#' @param p1_started_leg Optional logical vector indicating who threw first in
#'   the current leg (required only when `target_p_leg_start` is supplied).
#' @param target_p_leg_start Optional numeric scalar/vector of target leg win
#'   probability at `(501, 501)` for exact leg-boundary continuity with match DP.
#' @param rem_weight_pow Exponent controlling how anchor residual decays with
#'   remaining points `((rem_1 + rem_2) / 1002)^rem_weight_pow` (default `0.65`).
#' @return Numeric vector of Player 1 leg win probabilities in `[0, 1]`.
#' @export
prob_leg_live <- function(rem_1,
                          rem_2,
                          p1_throws_next,
                          engine = default_leg_dp_engine(build_skill_grid = FALSE),
                          p1_scoring = NULL,
                          p2_scoring = NULL,
                          p1_co_shift = 0.0,
                          p2_co_shift = 0.0,
                          p1_dp = NULL,
                          p2_dp = NULL,
                          p1_started_leg = NULL,
                          target_p_leg_start = NULL,
                          rem_weight_pow = 0.65) {
  n <- max(length(rem_1), length(rem_2), length(p1_throws_next))
  r1 <- rep_len(as.integer(rem_1), n)
  r2 <- rep_len(as.integer(rem_2), n)
  t1 <- rep_len(as.logical(p1_throws_next), n)

  if (is.null(p1_dp)) {
    p1_dp <- if (is.null(p1_scoring) && abs(p1_co_shift) < 1e-8) {
      list(D = engine$D_tour, S = engine$S_tour)
    } else {
      get_player_leg_dp(engine, p1_scoring, p1_co_shift)
    }
  }
  if (is.null(p2_dp)) {
    p2_dp <- if (is.null(p2_scoring) && abs(p2_co_shift) < 1e-8) {
      list(D = engine$D_tour, S = engine$S_tour)
    } else {
      get_player_leg_dp(engine, p2_scoring, p2_co_shift)
    }
  }

  out <- numeric(n)
  term1 <- r1 <= 0L & r2 > 0L
  term2 <- r2 <= 0L & r1 > 0L
  out[term1] <- 1.0
  out[term2] <- 0.0

  act <- !term1 & !term2
  if (!any(act)) return(out)

  idx_a <- which(act)
  ra1 <- pmax(2L, pmin(501L, r1[idx_a]))
  ra2 <- pmax(2L, pmin(501L, r2[idx_a]))
  ta1 <- t1[idx_a]

  p_raw <- numeric(length(idx_a))
  m1 <- ta1
  if (any(m1)) {
    p_raw[m1] <- rowSums(p1_dp$D[ra1[m1], , drop = FALSE] * p2_dp$S[ra2[m1], , drop = FALSE])
  }
  m2 <- !ta1
  if (any(m2)) {
    p_raw[m2] <- 1.0 - rowSums(p2_dp$D[ra2[m2], , drop = FALSE] * p1_dp$S[ra1[m2], , drop = FALSE])
  }
  p_raw <- pmin(1.0 - 1e-9, pmax(1e-9, p_raw))

  if (!is.null(target_p_leg_start)) {
    tgt <- rep_len(as.numeric(target_p_leg_start), n)[idx_a]
    st1 <- if (is.null(p1_started_leg)) ta1 else rep_len(as.logical(p1_started_leg), n)[idx_a]
    p0_if_1 <- sum(p1_dp$D[501L, ] * p2_dp$S[501L, ])
    p0_if_2 <- 1.0 - sum(p2_dp$D[501L, ] * p1_dp$S[501L, ])
    p0_raw <- ifelse(st1, p0_if_1, p0_if_2)
    p0_raw <- pmin(1.0 - 1e-9, pmax(1e-9, p0_raw))
    tgt_c  <- pmin(1.0 - 1e-9, pmax(1e-9, tgt))
    delta_cal <- stats::qlogis(tgt_c) - stats::qlogis(p0_raw)
    w_rem <- pmin(1.0, ((ra1 + ra2) / 1002.0)^rem_weight_pow)
    p_raw <- stats::plogis(stats::qlogis(p_raw) + w_rem * delta_cal)
  }

  out[idx_a] <- p_raw
  out
}

#' Build Full Backward-DP Match Continuation Tables (Vectorized Over GH Nodes)
#'
#' Precomputes exact `P(P1 wins match)` for every `(legs_1, legs_2, starter)` (for
#' `"legs"` format) or `(sets_1, sets_2, legs_1, legs_2, starter)` continuation
#' across a vector of `(p_hold_1, p_hold_2)` pairs (e.g., 7 Gauss-Hermite nodes).
#'
#' @param p_hold_1,p_hold_2 Numeric vectors (length `G`) of hold probabilities.
#' @param format `"legs"` or `"sets"`.
#' @param first_to Legs (if `"legs"`) or sets (if `"sets"`) required to win.
#' @param first_to_legs Legs per set (default `3L`, used when `format == "sets"`).
#' @param tiebreak_deciding_set Logical; deciding-set win-by-2 tiebreak.
#' @param sudden_death_at Integer tied legs for sudden death (default `5L`).
#' @param p_bull_1 Numeric scalar/vector of bull-off win probability for P1.
#' @return A list of vectorized DP arrays ready for O(1) lookup.
#' @keywords internal
.build_match_dp_tables <- function(p_hold_1,
                                   p_hold_2,
                                   format = c("legs", "sets"),
                                   first_to = 6L,
                                   first_to_legs = 3L,
                                   tiebreak_deciding_set = TRUE,
                                   sudden_death_at = 5L,
                                   p_bull_1 = 0.5) {
  format <- match.arg(format)
  G <- max(length(p_hold_1), length(p_hold_2), length(p_bull_1))
  ph1 <- rep_len(as.numeric(p_hold_1), G)
  ph2 <- rep_len(as.numeric(p_hold_2), G)
  pb1 <- rep_len(as.numeric(p_bull_1), G)
  pb1_brk <- 1.0 - ph2
  S <- as.integer(first_to)

  if (format == "legs") {
    # Arrays [l1 + 1, l2 + 1, g] for P1 serves next (dp0) and P2 serves next (dp1)
    dp0 <- array(0.0, dim = c(S + 1L, S + 1L, G))
    dp1 <- array(0.0, dim = c(S + 1L, S + 1L, G))
    dp0[S + 1L, seq_len(S), ] <- 1.0
    dp1[S + 1L, seq_len(S), ] <- 1.0
    for (i in seq(S - 1L, 0L, by = -1L)) {
      for (j in seq(S - 1L, 0L, by = -1L)) {
        dp0[i + 1L, j + 1L, ] <- ph1 * dp1[i + 2L, j + 1L, ] + (1.0 - ph1) * dp1[i + 1L, j + 2L, ]
        dp1[i + 1L, j + 1L, ] <- pb1_brk * dp0[i + 2L, j + 1L, ] + (1.0 - pb1_brk) * dp0[i + 1L, j + 2L, ]
      }
    }
    return(list(format = "legs", first_to = S, dp0 = dp0, dp1 = dp1, G = G))
  }

  # Sets format: build standard set leg DP, deciding set leg DP, and set-level match DP
  L <- as.integer(first_to_legs)
  sd_n <- as.integer(sudden_death_at)

  # Standard set leg DP: d0[l1+1, l2+1, g], d1[l1+1, l2+1, g]
  d0 <- array(0.0, dim = c(L + 1L, L + 1L, G))
  d1 <- array(0.0, dim = c(L + 1L, L + 1L, G))
  d0[L + 1L, seq_len(L), ] <- 1.0
  d1[L + 1L, seq_len(L), ] <- 1.0
  for (i in seq(L - 1L, 0L, by = -1L)) {
    for (j in seq(L - 1L, 0L, by = -1L)) {
      d0[i + 1L, j + 1L, ] <- ph1 * d1[i + 2L, j + 1L, ] + (1.0 - ph1) * d1[i + 1L, j + 2L, ]
      d1[i + 1L, j + 1L, ] <- pb1_brk * d0[i + 2L, j + 1L, ] + (1.0 - pb1_brk) * d0[i + 1L, j + 2L, ]
    }
  }
  p_set_s1 <- d0[1L, 1L, ]
  p_set_s2 <- d1[1L, 1L, ]

  # Deciding set leg DP
  if (isTRUE(tiebreak_deciding_set)) {
    max_l <- sd_n + 1L
    dec0 <- array(0.0, dim = c(max_l + 1L, max_l + 1L, G))
    dec1 <- array(0.0, dim = c(max_l + 1L, max_l + 1L, G))
    p_sd <- pb1 * ph1 + (1.0 - pb1) * pb1_brk
    dec0[sd_n + 1L, sd_n + 1L, ] <- p_sd
    dec1[sd_n + 1L, sd_n + 1L, ] <- p_sd
    for (s_tot in seq(2L * sd_n - 1L, 0L, by = -1L)) {
      for (i in max(0L, s_tot - max_l):min(max_l, s_tot)) {
        j <- s_tot - i
        if (i < 0L || j < 0L || i > max_l || j > max_l) next
        if ((i >= L && (i - j) >= 2L) || (i > sd_n && j == sd_n)) {
          dec0[i + 1L, j + 1L, ] <- 1.0
          dec1[i + 1L, j + 1L, ] <- 1.0
        } else if ((j >= L && (j - i) >= 2L) || (j > sd_n && i == sd_n)) {
          dec0[i + 1L, j + 1L, ] <- 0.0
          dec1[i + 1L, j + 1L, ] <- 0.0
        } else if (i < max_l && j < max_l) {
          w0 <- if ((i + 1L >= L && (i + 1L - j) >= 2L) || (i + 1L > sd_n)) rep(1.0, G) else dec1[i + 2L, j + 1L, ]
          l0 <- if ((j + 1L >= L && (j + 1L - i) >= 2L) || (j + 1L > sd_n)) rep(0.0, G) else dec1[i + 1L, j + 2L, ]
          dec0[i + 1L, j + 1L, ] <- ph1 * w0 + (1.0 - ph1) * l0

          w1 <- if ((i + 1L >= L && (i + 1L - j) >= 2L) || (i + 1L > sd_n)) rep(1.0, G) else dec0[i + 2L, j + 1L, ]
          l1v <- if ((j + 1L >= L && (j + 1L - i) >= 2L) || (j + 1L > sd_n)) rep(0.0, G) else dec0[i + 1L, j + 2L, ]
          dec1[i + 1L, j + 1L, ] <- pb1_brk * w1 + (1.0 - pb1_brk) * l1v
        }
      }
    }
    p_dec_s1 <- dec0[1L, 1L, ]
    p_dec_s2 <- dec1[1L, 1L, ]
  } else {
    dec0 <- d0
    dec1 <- d1
    p_dec_s1 <- p_set_s1
    p_dec_s2 <- p_set_s2
  }

  # Set-level match DP: M0[s1+1, s2+1, g] (P1 starts next set), M1 (P2 starts next set)
  M0 <- array(0.0, dim = c(S + 1L, S + 1L, G))
  M1 <- array(0.0, dim = c(S + 1L, S + 1L, G))
  M0[S + 1L, seq_len(S), ] <- 1.0
  M1[S + 1L, seq_len(S), ] <- 1.0
  for (i in seq(S - 1L, 0L, by = -1L)) {
    for (j in seq(S - 1L, 0L, by = -1L)) {
      ps0 <- if (i == S - 1L && j == S - 1L) p_dec_s1 else p_set_s1
      ps1 <- if (i == S - 1L && j == S - 1L) p_dec_s2 else p_set_s2
      M0[i + 1L, j + 1L, ] <- ps0 * M1[i + 2L, j + 1L, ] + (1.0 - ps0) * M1[i + 1L, j + 2L, ]
      M1[i + 1L, j + 1L, ] <- ps1 * M0[i + 2L, j + 1L, ] + (1.0 - ps1) * M0[i + 1L, j + 2L, ]
    }
  }

  list(
    format = "sets", first_to = S, first_to_legs = L,
    tiebreak_deciding_set = isTRUE(tiebreak_deciding_set),
    sudden_death_at = sd_n,
    d0 = d0, d1 = d1, dec0 = dec0, dec1 = dec1,
    M0 = M0, M1 = M1, G = G
  )
}

#' Lookup continuation match win probabilities `(W_win_leg, W_lose_leg)` for a state
#' @keywords internal
.lookup_leg_continuations <- function(tbl, s1, s2, l1, l2, p1_started_leg,
                                      p1_serves_next_set = NULL) {
  G <- tbl$G
  if (tbl$format == "legs") {
    S <- tbl$first_to
    if (l1 >= S) return(list(w_win = rep(1.0, G), w_lose = rep(1.0, G)))
    if (l2 >= S) return(list(w_win = rep(0.0, G), w_lose = rep(0.0, G)))
    # Next leg starter alternates from current leg starter
    p1_next_leg <- !isTRUE(p1_started_leg)
    w_win <- if (l1 + 1L >= S) {
      rep(1.0, G)
    } else if (p1_next_leg) {
      tbl$dp0[l1 + 2L, l2 + 1L, ]
    } else {
      tbl$dp1[l1 + 2L, l2 + 1L, ]
    }
    w_lose <- if (l2 + 1L >= S) {
      rep(0.0, G)
    } else if (p1_next_leg) {
      tbl$dp0[l1 + 1L, l2 + 2L, ]
    } else {
      tbl$dp1[l1 + 1L, l2 + 2L, ]
    }
    return(list(w_win = w_win, w_lose = w_lose))
  }

  # Sets format
  S <- tbl$first_to
  L <- tbl$first_to_legs
  if (s1 >= S) return(list(w_win = rep(1.0, G), w_lose = rep(1.0, G)))
  if (s2 >= S) return(list(w_win = rep(0.0, G), w_lose = rep(0.0, G)))

  if (is.null(p1_serves_next_set)) {
    p1_started_cur_set <- if (((l1 + l2) %% 2L) == 0L) isTRUE(p1_started_leg) else !isTRUE(p1_started_leg)
    p1_serves_next_set <- !p1_started_cur_set
  }

  p_if_win_set  <- if (isTRUE(p1_serves_next_set)) tbl$M0[s1 + 2L, s2 + 1L, ] else tbl$M1[s1 + 2L, s2 + 1L, ]
  p_if_lose_set <- if (isTRUE(p1_serves_next_set)) tbl$M0[s1 + 1L, s2 + 2L, ] else tbl$M1[s1 + 1L, s2 + 2L, ]

  is_dec <- isTRUE(tbl$tiebreak_deciding_set) && (s1 == S - 1L) && (s2 == S - 1L)
  p1_next_leg <- !isTRUE(p1_started_leg)

  if (!is_dec) {
    c_win <- if (l1 + 1L >= L) {
      rep(1.0, G)
    } else if (p1_next_leg) {
      tbl$d0[l1 + 2L, l2 + 1L, ]
    } else {
      tbl$d1[l1 + 2L, l2 + 1L, ]
    }
    c_lose <- if (l2 + 1L >= L) {
      rep(0.0, G)
    } else if (p1_next_leg) {
      tbl$d0[l1 + 1L, l2 + 2L, ]
    } else {
      tbl$d1[l1 + 1L, l2 + 2L, ]
    }
    return(list(
      w_win  = c_win * p_if_win_set + (1.0 - c_win) * p_if_lose_set,
      w_lose = c_lose * p_if_win_set + (1.0 - c_lose) * p_if_lose_set
    ))
  }

  # Deciding set (s1 == S - 1 && s2 == S - 1)
  sd_n <- tbl$sudden_death_at
  win_ends_set  <- ((l1 + 1L) >= L && ((l1 + 1L) - l2) >= 2L) || ((l1 + 1L) > sd_n)
  lose_ends_set <- ((l2 + 1L) >= L && ((l2 + 1L) - l1) >= 2L) || ((l2 + 1L) > sd_n)
  w_win <- if (win_ends_set) {
    rep(1.0, G)
  } else if (p1_next_leg) {
    tbl$dec0[l1 + 2L, l2 + 1L, ]
  } else {
    tbl$dec1[l1 + 2L, l2 + 1L, ]
  }
  w_lose <- if (lose_ends_set) {
    rep(0.0, G)
  } else if (p1_next_leg) {
    tbl$dec0[l1 + 1L, l2 + 2L, ]
  } else {
    tbl$dec1[l1 + 1L, l2 + 2L, ]
  }
  list(w_win = w_win, w_lose = w_lose)
}

#' Dual-Track Live Leg & Match Win Probability (`wp_neutral` + `wp_full`)
#'
#' Computes BOTH Track A (`wp_neutral`, 100% player-blind tour-average baseline)
#' and Track B (`wp_full`, strictly causal pre-match player strength integrated
#' over match-day/epistemic variance via 7-point Gauss-Hermite quadrature) from
#' any live in-leg and match state.
#'
#' When `pre_bull = TRUE` at `(sets = 0-0, legs = 0-0, rem = 501-501)`, averages
#' over both possible bull-off starters (`p_bull_1 = 0.5` for Track A, ensuring
#' exact opening symmetry `wp_neutral == 0.500000`).
#'
#' @param rem_1,rem_2 Remaining points for Player 1 and Player 2 (`0` or `2..501`).
#' @param p1_throws_next Logical; `TRUE` if Player 1 throws next in the current leg.
#' @param p1_started_leg Logical; `TRUE` if Player 1 threw first in the current leg
#'   (defaults to `p1_throws_next` when `rem_1 == 501L && rem_2 == 501L`).
#' @param format `"legs"` or `"sets"`.
#' @param first_to Legs (if `"legs"`) or sets (if `"sets"`) required to win.
#' @param first_to_legs Legs per set (default `3L`, used when `format == "sets"`).
#' @param sets_1,sets_2 Current sets won (for `"sets"` format; default `0L`).
#' @param legs_1,legs_2 Current legs won in active set (or match for `"legs"`).
#' @param p1_serves_next_set Optional logical; inferred from set parity if `NULL`.
#' @param tiebreak_deciding_set Logical; deciding-set win-by-2 tiebreak rule.
#' @param sudden_death_at Integer tied legs for sudden death (default `5L`).
#' @param pre_bull Logical; if `TRUE` (opening state before throw-first is known),
#'   averages over P1 vs P2 starting leg 1 (`0.5/0.5` for Track A; `p_bull_1` for Track B).
#' @param engine A `"darts_leg_dp_engine"` from [fit_leg_dp_engine()] or
#'   [default_leg_dp_engine()].
#' @param eta_skill Pre-match causal Model v6 leg-logit skill edge for Player 1
#'   (default `0.0`).
#' @param b0 Base leg-hold log-odds intercept for Track B (default `engine$b0_tour`).
#' @param match_form_sd Total match-day + epistemic SD on leg-logit scale for Track B
#'   (default `0.35`).
#' @param p_bull_1 Pre-match bull-off probability for Track B (default `0.5`).
#' @param p1_scoring,p2_scoring Optional causal pre-match scoring-phase means (`> 170`)
#'   for Track B's within-leg DP kernel.
#' @param p1_co_shift,p2_co_shift Optional causal pre-match checkout log-odds shifts
#'   for Track B's within-leg DP kernel.
#' @return A 1-row tibble with `leg_wp_neutral`, `leg_wp_full`, `wp_neutral`, `wp_full`.
#' @export
prob_match_wp_dual <- function(rem_1 = 501L,
                               rem_2 = 501L,
                               p1_throws_next = TRUE,
                               p1_started_leg = NULL,
                               format = c("legs", "sets"),
                               first_to = 6L,
                               first_to_legs = 3L,
                               sets_1 = 0L,
                               sets_2 = 0L,
                               legs_1 = 0L,
                               legs_2 = 0L,
                               p1_serves_next_set = NULL,
                               tiebreak_deciding_set = TRUE,
                               sudden_death_at = 5L,
                               pre_bull = FALSE,
                               engine = default_leg_dp_engine(),
                               eta_skill = 0.0,
                               b0 = NULL,
                               match_form_sd = 0.35,
                               p_bull_1 = 0.5,
                               p1_scoring = NULL,
                               p2_scoring = NULL,
                               p1_co_shift = 0.0,
                               p2_co_shift = 0.0) {
  format <- match.arg(format)
  r1 <- as.integer(rem_1)[1L]
  r2 <- as.integer(rem_2)[1L]
  s1 <- as.integer(sets_1)[1L]
  s2 <- as.integer(sets_2)[1L]
  l1 <- as.integer(legs_1)[1L]
  l2 <- as.integer(legs_2)[1L]
  S  <- as.integer(first_to)[1L]
  L  <- as.integer(first_to_legs)[1L]
  b0_use <- if (is.null(b0) || !is.finite(b0)) engine$b0_tour else as.numeric(b0)[1L]

  # Pre-bull opening state: average over starter 1 vs starter 2
  if (isTRUE(pre_bull)) {
    res1 <- prob_match_wp_dual(
      rem_1 = r1, rem_2 = r2, p1_throws_next = TRUE, p1_started_leg = TRUE,
      format = format, first_to = S, first_to_legs = L,
      sets_1 = s1, sets_2 = s2, legs_1 = l1, legs_2 = l2,
      p1_serves_next_set = p1_serves_next_set,
      tiebreak_deciding_set = tiebreak_deciding_set, sudden_death_at = sudden_death_at,
      pre_bull = FALSE, engine = engine, eta_skill = eta_skill, b0 = b0_use,
      match_form_sd = match_form_sd, p_bull_1 = p_bull_1,
      p1_scoring = p1_scoring, p2_scoring = p2_scoring,
      p1_co_shift = p1_co_shift, p2_co_shift = p2_co_shift
    )
    res2 <- prob_match_wp_dual(
      rem_1 = r1, rem_2 = r2, p1_throws_next = FALSE, p1_started_leg = FALSE,
      format = format, first_to = S, first_to_legs = L,
      sets_1 = s1, sets_2 = s2, legs_1 = l1, legs_2 = l2,
      p1_serves_next_set = p1_serves_next_set,
      tiebreak_deciding_set = tiebreak_deciding_set, sudden_death_at = sudden_death_at,
      pre_bull = FALSE, engine = engine, eta_skill = eta_skill, b0 = b0_use,
      match_form_sd = match_form_sd, p_bull_1 = p_bull_1,
      p1_scoring = p1_scoring, p2_scoring = p2_scoring,
      p1_co_shift = p1_co_shift, p2_co_shift = p2_co_shift
    )
    pb <- as.numeric(p_bull_1)[1L]
    return(tibble::tibble(
      leg_wp_neutral = 0.5 * res1$leg_wp_neutral + 0.5 * res2$leg_wp_neutral,
      leg_wp_full    = pb * res1$leg_wp_full + (1.0 - pb) * res2$leg_wp_full,
      wp_neutral     = 0.5 * res1$wp_neutral + 0.5 * res2$wp_neutral,
      wp_full        = pb * res1$wp_full + (1.0 - pb) * res2$wp_full
    ))
  }

  # Terminal match checks
  if ((format == "legs" && l1 >= S) || (format == "sets" && s1 >= S)) {
    return(tibble::tibble(leg_wp_neutral = 1.0, leg_wp_full = 1.0, wp_neutral = 1.0, wp_full = 1.0))
  }
  if ((format == "legs" && l2 >= S) || (format == "sets" && s2 >= S)) {
    return(tibble::tibble(leg_wp_neutral = 0.0, leg_wp_full = 0.0, wp_neutral = 0.0, wp_full = 0.0))
  }

  st_leg <- if (is.null(p1_started_leg)) isTRUE(p1_throws_next) else isTRUE(p1_started_leg)

  # --- Track A: 100% Player-Blind Neutral ---
  leg_neu <- prob_leg_live(r1, r2, isTRUE(p1_throws_next), engine = engine)
  tbl_neu <- .build_match_dp_tables(
    p_hold_1 = engine$p_hold_tour, p_hold_2 = engine$p_hold_tour,
    format = format, first_to = S, first_to_legs = L,
    tiebreak_deciding_set = tiebreak_deciding_set, sudden_death_at = sudden_death_at,
    p_bull_1 = 0.5
  )
  cont_neu <- .lookup_leg_continuations(tbl_neu, s1, s2, l1, l2, st_leg, p1_serves_next_set)
  wp_neu <- leg_neu * cont_neu$w_win[1L] + (1.0 - leg_neu) * cont_neu$w_lose[1L]

  # --- Track B: Causal Pre-Match Player-Aware + 7-pt GH Quadrature ---
  msd <- if (is.null(match_form_sd) || !is.finite(match_form_sd) || match_form_sd <= 0) 0.0 else as.numeric(match_form_sd)[1L]
  if (msd == 0.0) {
    gh_z <- 0.0
    gh_w <- 1.0
  } else {
    gh_z <- .WP_GH_Z
    gh_w <- .WP_GH_W
  }
  e_nodes <- as.numeric(eta_skill)[1L] + msd * gh_z
  ph1_g <- stats::plogis(b0_use + e_nodes)
  ph2_g <- stats::plogis(b0_use - e_nodes)
  tgt_leg_g <- if (st_leg) ph1_g else (1.0 - ph2_g)

  p1_dp <- get_player_leg_dp(engine, p1_scoring, p1_co_shift)
  p2_dp <- get_player_leg_dp(engine, p2_scoring, p2_co_shift)

  # Evaluate leg WP at each GH node anchored smoothly to tgt_leg_g at (501, 501)
  leg_full_g <- prob_leg_live(
    rem_1 = rep(r1, length(e_nodes)),
    rem_2 = rep(r2, length(e_nodes)),
    p1_throws_next = rep(isTRUE(p1_throws_next), length(e_nodes)),
    engine = engine, p1_dp = p1_dp, p2_dp = p2_dp,
    p1_started_leg = rep(st_leg, length(e_nodes)),
    target_p_leg_start = tgt_leg_g
  )

  tbl_full <- .build_match_dp_tables(
    p_hold_1 = ph1_g, p_hold_2 = ph2_g,
    format = format, first_to = S, first_to_legs = L,
    tiebreak_deciding_set = tiebreak_deciding_set, sudden_death_at = sudden_death_at,
    p_bull_1 = p_bull_1
  )
  cont_full <- .lookup_leg_continuations(tbl_full, s1, s2, l1, l2, st_leg, p1_serves_next_set)
  wp_full_g <- leg_full_g * cont_full$w_win + (1.0 - leg_full_g) * cont_full$w_lose

  tibble::tibble(
    leg_wp_neutral = as.numeric(leg_neu),
    leg_wp_full    = as.numeric(sum(gh_w * leg_full_g)),
    wp_neutral     = as.numeric(wp_neu),
    wp_full        = as.numeric(sum(gh_w * wp_full_g))
  )
}

#' Add Dual-Track Live Leg/Match Win Probability & Zero-Sum WPA to Visit PBP
#'
#' Fast vectorized scorer across arbitrary DartConnect visit-by-visit PBP tables
#' (scores 1,000,000+ visits in a few seconds). Automatically restores strict
#' chronological within-leg throw order (`match_id, leg_index, turn_index, -is_starter`),
#' reconstructs exact pre-visit and post-visit remaining scores and leg/set scorelines,
#' and computes:
#' - **Track A (Neutral, player-blind):** `leg_wp_neutral_before`, `leg_wp_neutral_after`,
#'   `wp_neutral_before`, `wp_neutral_after`, `wpa_neutral_p1`, `wpa_neutral_p2`,
#'   `wpa_neutral_thrower`.
#' - **Track B (Full, causal pre-match strength):** `leg_wp_full_before`, `leg_wp_full_after`,
#'   `wp_full_before`, `wp_full_after`, `wpa_full_p1`, `wpa_full_p2`, `wpa_full_thrower`.
#'
#' Enforces exact opening symmetry (`wp_neutral_open == 0.500000`), exact zero-sum
#' conservation (`wpa_p1 + wpa_p2 == 0`), and exact leg-boundary telescoping
#' (`wp_before[t+1] == wp_after[t]`).
#'
#' @param visits Tibble/data.table of visits from [dc_match_pbp()].
#' @param legs Optional tibble/data.table of legs from [dc_match_pbp()]. If `NULL`,
#'   leg starters and winners are reconstructed directly from `visits`.
#' @param matches Optional match-level table with `match_id`, `p1_score`, `p2_score`,
#'   `is_sets` (optional) used to determine race target `first_to`. If `NULL`,
#'   inferred as `max(home_legs_won, away_legs_won)` per match.
#' @param engine A `"darts_leg_dp_engine"` from [fit_leg_dp_engine()] or
#'   [default_leg_dp_engine()].
#' @param pre_match Optional per-match strictly causal Track B table with columns
#'   `match_id`, `eta_skill`, `match_form_sd` (optional), `b0` (optional),
#'   `p_bull_1` (optional), `p1_scoring`, `p2_scoring`, `p1_co_shift`, `p2_co_shift`.
#'   Matches absent from `pre_match` fall back cleanly to neutral (`eta_skill = 0`).
#' @param default_b0 Optional fallback `b0` for Track B (defaults to `engine$b0_tour`).
#' @param default_form_sd Default `match_form_sd` when not in `pre_match` (default `0.35`).
#' @param rem_weight_pow Remaining-points exponent for Track B leg-to-match continuity
#'   anchor (default `0.65`).
#' @return A `data.table` sorted chronologically with full Dual-Track WP and WPA columns.
#' @export
add_wp_dual_track <- function(visits,
                              legs = NULL,
                              matches = NULL,
                              engine = default_leg_dp_engine(),
                              pre_match = NULL,
                              default_b0 = NULL,
                              default_form_sd = 0.35,
                              rem_weight_pow = 0.65) {
  dt <- data.table::as.data.table(data.table::copy(visits))
  if (nrow(dt) == 0L) return(dt)

  # 1. Restore strict chronological throw order within every leg
  #    DartConnect stores home before away per turn_index even when away started!
  dt[, .orig_row := seq_len(.N)]
  dt[, .is_st_ord := as.integer(!is.na(is_starter) & is_starter)]
  data.table::setorder(dt, match_id, leg_index, turn_index, -.is_st_ord, .orig_row)
  dt[, c(".orig_row", ".is_st_ord") := NULL]

  # 2. Reconstruct exact pre-visit and post-visit remaining scores for home (p1) & away (p2)
  dt[, row_in_leg := seq_len(.N), by = .(match_id, leg_index)]
  dt[, opp_score_before := data.table::shift(score_after, 1L, fill = 501L), by = .(match_id, leg_index)]
  dt[, p1_throws_next := (side == "home")]
  dt[, p1_started_leg := (side[1L] == "home"), by = .(match_id, leg_index)]

  dt[, `:=`(
    rem_p1_before = data.table::fifelse(p1_throws_next, as.integer(score_before), as.integer(opp_score_before)),
    rem_p2_before = data.table::fifelse(p1_throws_next, as.integer(opp_score_before), as.integer(score_before)),
    rem_p1_after  = data.table::fifelse(p1_throws_next, as.integer(score_after), as.integer(opp_score_before)),
    rem_p2_after  = data.table::fifelse(p1_throws_next, as.integer(opp_score_before), as.integer(score_after)),
    p1_throws_after = !p1_throws_next
  )]

  # 3. Reconstruct leg winners, set scores (for set-play matches), & running scorelines
  has_set_col <- "set_index" %in% names(dt)
  leg_end <- dt[, .(
    leg_winner_home = as.integer(side[.N] == "home" & isTRUE(is_checkout[.N])),
    leg_winner_away = as.integer(side[.N] == "away" & isTRUE(is_checkout[.N])),
    leg_set_index   = if (has_set_col) as.integer(data.table::fcoalesce(set_index[1L], 1L)) else 1L,
    leg_p1_started  = (side[1L] == "home")
  ), by = .(match_id, leg_index)]
  if (!is.null(legs) && nrow(legs) > 0L) {
    lg_cols <- intersect(c("match_id", "leg_index", "winner_side", "set_index"), names(legs))
    lg_dt <- data.table::as.data.table(legs)[, ..lg_cols]
    leg_end <- merge(leg_end, lg_dt, by = c("match_id", "leg_index"), all.x = TRUE, sort = FALSE)
    leg_end[!is.na(winner_side), `:=`(
      leg_winner_home = as.integer(winner_side == "home"),
      leg_winner_away = as.integer(winner_side == "away")
    )]
    if ("set_index" %in% names(leg_end)) {
      leg_end[!is.na(set_index), leg_set_index := as.integer(set_index)]
      leg_end[, set_index := NULL]
    }
    leg_end[, winner_side := NULL]
  }
  data.table::setorder(leg_end, match_id, leg_index)

  # Detect set-play matches automatically from leg_set_index > 1
  m_set_flag <- leg_end[, .(is_set_match = max(leg_set_index, na.rm = TRUE) > 1L), by = match_id]
  leg_end <- merge(leg_end, m_set_flag, by = "match_id", all.x = TRUE, sort = FALSE)
  data.table::setorder(leg_end, match_id, leg_index)

  # Running legs within match (leg-play) AND within active set (set-play)
  leg_end[, `:=`(
    legs_p1_before = cumsum(leg_winner_home) - leg_winner_home,
    legs_p2_before = cumsum(leg_winner_away) - leg_winner_away
  ), by = .(match_id, leg_set_index)]

  # Set-level winners and running sets_p1_before / sets_p2_before
  set_end <- leg_end[, .(
    set_h_legs = sum(leg_winner_home),
    set_a_legs = sum(leg_winner_away),
    set_p1_started = leg_p1_started[1L]
  ), by = .(match_id, leg_set_index)]
  data.table::setorder(set_end, match_id, leg_set_index)
  set_end[, `:=`(
    set_winner_home = as.integer(set_h_legs > set_a_legs),
    set_winner_away = as.integer(set_a_legs > set_h_legs)
  )]
  set_end[, `:=`(
    sets_p1_before = cumsum(set_winner_home) - set_winner_home,
    sets_p2_before = cumsum(set_winner_away) - set_winner_away,
    next_set_p1_started = data.table::shift(set_p1_started, -1L)
  ), by = match_id]
  set_end[is.na(next_set_p1_started), next_set_p1_started := !set_p1_started]

  leg_end <- merge(
    leg_end,
    set_end[, .(match_id, leg_set_index, sets_p1_before, sets_p2_before,
                set_p1_started, next_set_p1_started)],
    by = c("match_id", "leg_set_index"),
    all.x = TRUE, sort = FALSE
  )
  data.table::setorder(leg_end, match_id, leg_index)

  # Match-level totals & race targets (first_to, first_to_legs)
  m_tot <- leg_end[, .(
    is_set_match = is_set_match[1L],
    tot_h = sum(leg_winner_home),
    tot_a = sum(leg_winner_away),
    n_legs_match = .N
  ), by = match_id]
  m_set_tot <- set_end[, .(
    tot_sets_h = sum(set_winner_home),
    tot_sets_a = sum(set_winner_away),
    ft_legs_set = max(pmax(set_h_legs, set_a_legs))
  ), by = match_id]
  m_tot <- merge(m_tot, m_set_tot, by = "match_id", all.x = TRUE, sort = FALSE)
  m_tot[, `:=`(
    first_to = data.table::fifelse(is_set_match,
                                   pmax(1L, pmax(tot_sets_h, tot_sets_a)),
                                   pmax(1L, pmax(tot_h, tot_a))),
    first_to_legs = data.table::fifelse(is_set_match, pmax(1L, ft_legs_set), 1L),
    p1_won_match = data.table::fifelse(is_set_match,
                                       as.integer(tot_sets_h > tot_sets_a),
                                       as.integer(tot_h > tot_a))
  )]

  leg_end <- merge(
    leg_end,
    m_tot[, .(match_id, first_to, first_to_legs, p1_won_match, n_legs_match)],
    by = "match_id", all.x = TRUE, sort = FALSE
  )

  dt <- merge(
    dt,
    leg_end[, .(match_id, leg_index, is_set_match, sets_p1_before, sets_p2_before,
                legs_p1_before, legs_p2_before, next_set_p1_started,
                leg_winner_home, first_to, first_to_legs, p1_won_match, n_legs_match)],
    by = c("match_id", "leg_index"),
    all.x = TRUE,
    sort = FALSE
  )
  # Preserve strict chronological order after merge
  dt[, .is_st_ord := as.integer(!is.na(is_starter) & is_starter)]
  data.table::setorder(dt, match_id, leg_index, turn_index, -.is_st_ord)
  dt[, .is_st_ord := NULL]

  # ---------------------------------------------------------------------------
  # 4. Track A: 100% Player-Blind Neutral Leg & Match WP (leg-play + set-play!)
  # ---------------------------------------------------------------------------
  dt[, leg_wp_neutral_before := prob_leg_live(rem_p1_before, rem_p2_before, p1_throws_next, engine = engine)]
  dt[, leg_wp_neutral_after  := prob_leg_live(rem_p1_after,  rem_p2_after,  p1_throws_after, engine = engine)]

  n_rows <- nrow(dt)
  w_win_neu  <- numeric(n_rows)
  w_lose_neu <- numeric(n_rows)
  l1_v <- dt$legs_p1_before
  l2_v <- dt$legs_p2_before
  s1_v <- dt$sets_p1_before
  s2_v <- dt$sets_p2_before
  ft_v <- dt$first_to
  ftl_v <- dt$first_to_legs
  is_sm_v <- dt$is_set_match
  p1_nxt_v <- !dt$p1_started_leg
  ns_p1_v  <- dt$next_set_p1_started

  # 4a. Fast vectorized leg-play Track A lookup (cached by first_to)
  lp_idx <- which(!is_sm_v)
  if (length(lp_idx) > 0L) {
    ft_vals <- sort(unique(ft_v[lp_idx]))
    for (ft in ft_vals) {
      idx <- lp_idx[ft_v[lp_idx] == ft]
      tbl <- .build_match_dp_tables(
        p_hold_1 = engine$p_hold_tour, p_hold_2 = engine$p_hold_tour,
        format = "legs", first_to = ft, p_bull_1 = 0.5
      )
      dp0 <- tbl$dp0[, , 1L]
      dp1 <- tbl$dp1[, , 1L]
      i1 <- pmin(ft, l1_v[idx])
      i2 <- pmin(ft, l2_v[idx])
      nx <- p1_nxt_v[idx]

      w_w <- rep(1.0, length(idx))
      m_nw <- (i1 + 1L) < ft
      if (any(m_nw)) {
        w_w[m_nw] <- ifelse(nx[m_nw], dp0[cbind(i1[m_nw] + 2L, i2[m_nw] + 1L)],
                            dp1[cbind(i1[m_nw] + 2L, i2[m_nw] + 1L)])
      }
      w_l <- rep(0.0, length(idx))
      m_nl <- (i2 + 1L) < ft
      if (any(m_nl)) {
        w_l[m_nl] <- ifelse(nx[m_nl], dp0[cbind(i1[m_nl] + 1L, i2[m_nl] + 2L)],
                            dp1[cbind(i1[m_nl] + 1L, i2[m_nl] + 2L)])
      }
      w_win_neu[idx]  <- w_w
      w_lose_neu[idx] <- w_l
    }
  }

  # 4b. Exact set-play Track A lookup (cached by (first_to, first_to_legs))
  sp_idx <- which(is_sm_v)
  if (length(sp_idx) > 0L) {
    sp_pairs <- unique(data.table::data.table(ft = ft_v[sp_idx], ftl = ftl_v[sp_idx]))
    for (pi_s in seq_len(nrow(sp_pairs))) {
      ft <- sp_pairs$ft[pi_s]
      ftl <- sp_pairs$ftl[pi_s]
      idx <- sp_idx[ft_v[sp_idx] == ft & ftl_v[sp_idx] == ftl]
      tbl <- .build_match_dp_tables(
        p_hold_1 = engine$p_hold_tour, p_hold_2 = engine$p_hold_tour,
        format = "sets", first_to = ft, first_to_legs = ftl,
        tiebreak_deciding_set = FALSE, p_bull_1 = 0.5
      )
      for (r_i in idx) {
        cc <- .lookup_leg_continuations(
          tbl, s1 = s1_v[r_i], s2 = s2_v[r_i], l1 = l1_v[r_i], l2 = l2_v[r_i],
          p1_started_leg = !p1_nxt_v[r_i], p1_serves_next_set = ns_p1_v[r_i]
        )
        w_win_neu[r_i]  <- cc$w_win[1L]
        w_lose_neu[r_i] <- cc$w_lose[1L]
      }
    }
  }

  dt[, `:=`(
    wp_neutral_open   = 0.5,
    wp_neutral_before = leg_wp_neutral_before * w_win_neu + (1.0 - leg_wp_neutral_before) * w_lose_neu,
    wp_neutral_after  = leg_wp_neutral_after  * w_win_neu + (1.0 - leg_wp_neutral_after)  * w_lose_neu
  )]
  dt[, `:=`(
    wpa_neutral_p1      = wp_neutral_after - wp_neutral_before,
    wpa_neutral_p2      = -(wp_neutral_after - wp_neutral_before),
    wpa_neutral_thrower = data.table::fifelse(p1_throws_next,
                                              wp_neutral_after - wp_neutral_before,
                                              -(wp_neutral_after - wp_neutral_before))
  )]

  # ---------------------------------------------------------------------------
  # 5. Track B: Strictly Causal Pre-Match Player Strength + 7-pt GH Quadrature
  # ---------------------------------------------------------------------------
  b0_def <- if (is.null(default_b0) || !is.finite(default_b0)) engine$b0_tour else as.numeric(default_b0)[1L]

  if (is.null(pre_match) || nrow(pre_match) == 0L) {
    dt[, `:=`(
      leg_wp_full_before = leg_wp_neutral_before,
      leg_wp_full_after  = leg_wp_neutral_after,
      wp_full_open       = 0.5,
      wp_full_before     = wp_neutral_before,
      wp_full_after      = wp_neutral_after,
      wpa_full_p1        = wpa_neutral_p1,
      wpa_full_p2        = wpa_neutral_p2,
      wpa_full_thrower   = wpa_neutral_thrower
    )]
    return(dt)
  }

  pm <- unique(data.table::as.data.table(pre_match), by = "match_id")
  if (!("eta_skill" %in% names(pm)))     pm[, eta_skill := 0.0]
  if (!("match_form_sd" %in% names(pm))) pm[, match_form_sd := as.numeric(default_form_sd)]
  if (!("b0" %in% names(pm)))            pm[, b0 := b0_def]
  if (!("p_bull_1" %in% names(pm)))      pm[, p_bull_1 := 0.5]
  if (!("p1_scoring" %in% names(pm)))    pm[, p1_scoring := engine$scoring_mean_tour]
  if (!("p2_scoring" %in% names(pm)))    pm[, p2_scoring := engine$scoring_mean_tour]
  if (!("p1_co_shift" %in% names(pm)))   pm[, p1_co_shift := 0.0]
  if (!("p2_co_shift" %in% names(pm)))   pm[, p2_co_shift := 0.0]

  m_ids <- dt$match_id
  rle_m <- rle(m_ids)
  m_ends <- cumsum(rle_m$lengths)
  m_starts <- m_ends - rle_m$lengths + 1L
  m_keys <- rle_m$values
  pm_idx <- match(m_keys, pm$match_id)

  leg_fb <- dt$leg_wp_neutral_before
  leg_fa <- dt$leg_wp_neutral_after
  wp_fo  <- rep(0.5, n_rows)
  wp_fb  <- dt$wp_neutral_before
  wp_fa  <- dt$wp_neutral_after

  r1b_all <- dt$rem_p1_before; r2b_all <- dt$rem_p2_before
  r1a_all <- dt$rem_p1_after;  r2a_all <- dt$rem_p2_after
  t1b_all <- dt$p1_throws_next; t1a_all <- dt$p1_throws_after
  st1_all <- dt$p1_started_leg
  gh_z <- .WP_GH_Z
  gh_w <- .WP_GH_W
  G <- length(gh_z)

  for (mi in seq_along(m_keys)) {
    pi <- pm_idx[mi]
    if (is.na(pi)) next
    i_lo <- m_starts[mi]
    i_hi <- m_ends[mi]
    idx <- i_lo:i_hi
    k_m <- length(idx)

    eta_m <- pm$eta_skill[pi]; if (!is.finite(eta_m)) eta_m <- 0.0
    msd_m <- pm$match_form_sd[pi]; if (!is.finite(msd_m) || msd_m < 0) msd_m <- as.numeric(default_form_sd)
    b0_m  <- pm$b0[pi]; if (!is.finite(b0_m)) b0_m <- b0_def
    pb_m  <- pm$p_bull_1[pi]; if (!is.finite(pb_m)) pb_m <- 0.5
    sc1_m <- pm$p1_scoring[pi]; if (!is.finite(sc1_m)) sc1_m <- engine$scoring_mean_tour
    sc2_m <- pm$p2_scoring[pi]; if (!is.finite(sc2_m)) sc2_m <- engine$scoring_mean_tour
    cs1_m <- pm$p1_co_shift[pi]; if (!is.finite(cs1_m)) cs1_m <- 0.0
    cs2_m <- pm$p2_co_shift[pi]; if (!is.finite(cs2_m)) cs2_m <- 0.0
    ft_m  <- ft_v[i_lo]
    ftl_m <- ftl_v[i_lo]
    is_sm <- is_sm_v[i_lo]

    p1_dp <- get_player_leg_dp(engine, sc1_m, cs1_m)
    p2_dp <- get_player_leg_dp(engine, sc2_m, cs2_m)

    p_raw_b <- prob_leg_live(r1b_all[idx], r2b_all[idx], t1b_all[idx], engine = engine, p1_dp = p1_dp, p2_dp = p2_dp)
    p_raw_a <- prob_leg_live(r1a_all[idx], r2a_all[idx], t1a_all[idx], engine = engine, p1_dp = p1_dp, p2_dp = p2_dp)

    p0_if_1 <- min(1.0 - 1e-9, max(1e-9, sum(p1_dp$D[501L, ] * p2_dp$S[501L, ])))
    p0_if_2 <- min(1.0 - 1e-9, max(1e-9, 1.0 - sum(p2_dp$D[501L, ] * p1_dp$S[501L, ])))
    q0_raw  <- ifelse(st1_all[idx], stats::qlogis(p0_if_1), stats::qlogis(p0_if_2))

    act_b <- r1b_all[idx] > 0L & r2b_all[idx] > 0L
    act_a <- r1a_all[idx] > 0L & r2a_all[idx] > 0L
    wb_rem <- pmin(1.0, ((r1b_all[idx] + r2b_all[idx]) / 1002.0)^rem_weight_pow)
    wa_rem <- pmin(1.0, ((r1a_all[idx] + r2a_all[idx]) / 1002.0)^rem_weight_pow)
    q_raw_b <- stats::qlogis(pmin(1.0 - 1e-9, pmax(1e-9, p_raw_b)))
    q_raw_a <- stats::qlogis(pmin(1.0 - 1e-9, pmax(1e-9, p_raw_a)))

    e_nodes <- eta_m + msd_m * gh_z
    ph1_g <- stats::plogis(b0_m + e_nodes)
    ph2_g <- stats::plogis(b0_m - e_nodes)
    q_ph1_g <- stats::qlogis(pmin(1.0 - 1e-9, pmax(1e-9, ph1_g)))
    q_brk_g <- stats::qlogis(pmin(1.0 - 1e-9, pmax(1e-9, 1.0 - ph2_g)))

    if (!is_sm) {
      tbl_m <- .build_match_dp_tables(ph1_g, ph2_g, format = "legs", first_to = ft_m, p_bull_1 = pb_m)
      wp_open_m <- sum(gh_w * (pb_m * tbl_m$dp0[1L, 1L, ] + (1.0 - pb_m) * tbl_m$dp1[1L, 1L, ]))
      wp_fo[idx] <- wp_open_m

      l1_m <- pmin(ft_m, l1_v[idx])
      l2_m <- pmin(ft_m, l2_v[idx])
      nx_m <- p1_nxt_v[idx]
      st_m <- st1_all[idx]
      m_nw <- (l1_m + 1L) < ft_m
      m_nl <- (l2_m + 1L) < ft_m

      acc_lb <- numeric(k_m)
      acc_la <- numeric(k_m)
      acc_wb <- numeric(k_m)
      acc_wa <- numeric(k_m)

      for (g in seq_len(G)) {
        wg <- gh_w[g]
        dp0_g <- tbl_m$dp0[, , g]
        dp1_g <- tbl_m$dp1[, , g]

        w_w <- rep(1.0, k_m)
        if (any(m_nw)) {
          w_w[m_nw] <- ifelse(nx_m[m_nw], dp0_g[cbind(l1_m[m_nw] + 2L, l2_m[m_nw] + 1L)],
                              dp1_g[cbind(l1_m[m_nw] + 2L, l2_m[m_nw] + 1L)])
        }
        w_l <- rep(0.0, k_m)
        if (any(m_nl)) {
          w_l[m_nl] <- ifelse(nx_m[m_nl], dp0_g[cbind(l1_m[m_nl] + 1L, l2_m[m_nl] + 2L)],
                              dp1_g[cbind(l1_m[m_nl] + 1L, l2_m[m_nl] + 2L)])
        }

        dcal <- ifelse(st_m, q_ph1_g[g], q_brk_g[g]) - q0_raw
        lb_g <- p_raw_b
        if (any(act_b)) lb_g[act_b] <- stats::plogis(q_raw_b[act_b] + wb_rem[act_b] * dcal[act_b])
        la_g <- p_raw_a
        if (any(act_a)) la_g[act_a] <- stats::plogis(q_raw_a[act_a] + wa_rem[act_a] * dcal[act_a])

        acc_lb <- acc_lb + wg * lb_g
        acc_la <- acc_la + wg * la_g
        acc_wb <- acc_wb + wg * (lb_g * w_w + (1.0 - lb_g) * w_l)
        acc_wa <- acc_wa + wg * (la_g * w_w + (1.0 - la_g) * w_l)
      }
    } else {
      # Exact set-play Track B match DP
      tbl_m <- .build_match_dp_tables(ph1_g, ph2_g, format = "sets", first_to = ft_m,
                                      first_to_legs = ftl_m, tiebreak_deciding_set = FALSE,
                                      p_bull_1 = pb_m)
      wp_open_m <- sum(gh_w * (pb_m * tbl_m$M0[1L, 1L, ] + (1.0 - pb_m) * tbl_m$M1[1L, 1L, ]))
      wp_fo[idx] <- wp_open_m

      w_w_mat <- matrix(0.0, nrow = k_m, ncol = G)
      w_l_mat <- matrix(0.0, nrow = k_m, ncol = G)
      for (pos in seq_len(k_m)) {
        ri <- idx[pos]
        cc <- .lookup_leg_continuations(
          tbl_m, s1 = s1_v[ri], s2 = s2_v[ri], l1 = l1_v[ri], l2 = l2_v[ri],
          p1_started_leg = st1_all[ri], p1_serves_next_set = ns_p1_v[ri]
        )
        w_w_mat[pos, ] <- cc$w_win
        w_l_mat[pos, ] <- cc$w_lose
      }

      st_m <- st1_all[idx]
      acc_lb <- numeric(k_m)
      acc_la <- numeric(k_m)
      acc_wb <- numeric(k_m)
      acc_wa <- numeric(k_m)

      for (g in seq_len(G)) {
        wg <- gh_w[g]
        dcal <- ifelse(st_m, q_ph1_g[g], q_brk_g[g]) - q0_raw
        lb_g <- p_raw_b
        if (any(act_b)) lb_g[act_b] <- stats::plogis(q_raw_b[act_b] + wb_rem[act_b] * dcal[act_b])
        la_g <- p_raw_a
        if (any(act_a)) la_g[act_a] <- stats::plogis(q_raw_a[act_a] + wa_rem[act_a] * dcal[act_a])

        acc_lb <- acc_lb + wg * lb_g
        acc_la <- acc_la + wg * la_g
        acc_wb <- acc_wb + wg * (lb_g * w_w_mat[, g] + (1.0 - lb_g) * w_l_mat[, g])
        acc_wa <- acc_wa + wg * (la_g * w_w_mat[, g] + (1.0 - la_g) * w_l_mat[, g])
      }
    }

    leg_fb[idx] <- acc_lb
    leg_fa[idx] <- acc_la
    wp_fb[idx]  <- acc_wb
    wp_fa[idx]  <- acc_wa
  }

  dt[, `:=`(
    leg_wp_full_before = leg_fb,
    leg_wp_full_after  = leg_fa,
    wp_full_open       = wp_fo,
    wp_full_before     = wp_fb,
    wp_full_after      = wp_fa,
    wpa_full_p1        = wp_fa - wp_fb,
    wpa_full_p2        = -(wp_fa - wp_fb),
    wpa_full_thrower   = data.table::fifelse(p1_throws_next, wp_fa - wp_fb, -(wp_fa - wp_fb))
  )]

  dt
}
