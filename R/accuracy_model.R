#' Implied 2D Board Accuracy & T20 Grouping Model (Camera-Free)
#'
#' Fits an anisotropic 2D Gaussian dartboard dispersion model
#' \eqn{(X, Y) \sim \mathcal{N}((\mu_x, 103), \mathrm{diag}(\sigma_x^2, \sigma_y^2))}
#' directly to each player's open scoring visit-score distribution
#' (`score_before >= 220`) over the exact BDO/PDC standard dartboard geometry.
#'
#' Conditioning strictly on the 16 unambiguous, left/right symmetric 20-neighborhood
#' visit scores (`180, 140, 100, 60, 135, 123, 125, 121, 85, 81, 45, 41, 30, 22, 66, 26`)
#' prevents T19 cover-switching from confounding T20 grouping precision and separates:
#' - `sigma_x_mm`: horizontal alignment spread (staying inside the 18-deg 20 wedge)
#' - `sigma_y_mm`: vertical height spread (hitting the 8 mm treble wire at r = 99..107 mm)
#' - `drift_x_mm`: horizontal aim/release bias (< 0 pulls left into 5; > 0 pushes right into 1)
#'
#' @name accuracy-model
NULL

# Strictly symmetric, unambiguous 20-neighborhood visit scores (zero T19 overlap)
ACCURACY_TARGET_SCORES <- c(
  180L, 140L, 100L, 60L,
  135L, 123L,
  125L, 121L,
  85L, 81L,
  45L, 41L,
  30L, 22L,
  66L, 26L
)
ACCURACY_CLEAN20_SCORES  <- c(180L, 140L, 100L, 60L)
ACCURACY_LEFT5_SCORES    <- c(135L, 125L, 85L, 45L, 30L)
ACCURACY_RIGHT1_SCORES   <- c(123L, 121L, 81L, 41L, 22L)
ACCURACY_SWITCH19_SCORES <- c(177L, 174L, 171L, 137L, 136L, 134L, 133L,
                              99L, 98L, 97L, 96L, 59L, 58L, 57L)

#' Build precomputed 2D dartboard geometry grid around T20 (0, 103 mm)
#' @keywords internal
build_t20_board_grid <- function(step_mm = 1.0) {
  xs <- seq(-65, 65, by = step_mm)
  ys <- seq(38, 168, by = step_mm)
  nx <- length(xs)
  ny <- length(ys)
  gx <- matrix(rep(xs, each = ny), nrow = ny, ncol = nx)
  gy <- matrix(rep(ys, times = nx), nrow = ny, ncol = nx)
  gr <- sqrt(gx * gx + gy * gy)
  gang <- atan2(gx, gy) * (180 / pi)

  in_treble <- (gr >= 99.0) & (gr <= 107.0)
  in_single <- ((gr > 15.9) & (gr < 99.0)) | ((gr > 107.0) & (gr < 162.0))
  in_20 <- (gang >= -9.0) & (gang <= 9.0)
  in_5  <- (gang >= -27.0) & (gang < -9.0)
  in_1  <- (gang > 9.0) & (gang <= 27.0)

  # Store each bed mask as a numeric (ny x nx) matrix for fast t(wy) %*% M %*% wx
  masks <- list(
    t20 = matrix(as.numeric(in_20 & in_treble), ny, nx),
    s20 = matrix(as.numeric(in_20 & in_single), ny, nx),
    t5  = matrix(as.numeric(in_5  & in_treble), ny, nx),
    s5  = matrix(as.numeric(in_5  & in_single), ny, nx),
    t1  = matrix(as.numeric(in_1  & in_treble), ny, nx),
    s1  = matrix(as.numeric(in_1  & in_single), ny, nx)
  )

  # Precompute 3-dart score combination indices (6 x 6 x 6 -> 16 target scores)
  scores_1d <- c(60L, 20L, 15L, 5L, 3L, 1L)
  ca <- integer(); cb <- integer(); cc <- integer(); cti <- integer()
  for (a in 1:6) {
    for (b in 1:6) {
      for (c in 1:6) {
        tot <- scores_1d[a] + scores_1d[b] + scores_1d[c]
        ti <- match(tot, ACCURACY_TARGET_SCORES)
        if (!is.na(ti)) {
          ca <- c(ca, a); cb <- c(cb, b); cc <- c(cc, c); cti <- c(cti, ti)
        }
      }
    }
  }

  list(
    xs = xs, ys = ys, masks = masks,
    ca = ca, cb = cb, cc = cc, cti = cti,
    n_targets = length(ACCURACY_TARGET_SCORES)
  )
}

#' Compute 1-dart bed probabilities around T20 for (sigma_x, sigma_y, drift_x)
#' @export
t20_dart_probs <- function(sigma_x, sigma_y, drift_x = 0.0, grid = NULL) {
  if (is.null(grid)) grid <- build_t20_board_grid()
  wx <- exp(-0.5 * ((grid$xs - drift_x) / sigma_x)^2)
  wx <- wx / sum(wx)
  wy <- exp(-0.5 * ((grid$ys - 103.0) / sigma_y)^2)
  wy <- wy / sum(wy)

  # Vectorized bilinear form: sum(wy_i * M_ij * wx_j)
  vapply(grid$masks, function(M) as.numeric(crossprod(wy, M %*% wx)), numeric(1))
}

#' Compute conditional 3-dart visit-score distribution over the 16 symmetric T20 scores
#' @export
t20_visit_distribution <- function(sigma_x, sigma_y, drift_x = 0.0, grid = NULL) {
  if (is.null(grid)) grid <- build_t20_board_grid()
  p <- t20_dart_probs(sigma_x, sigma_y, drift_x, grid)
  probs_3d <- p[grid$ca] * p[grid$cb] * p[grid$cc]
  out <- numeric(grid$n_targets)
  for (k in seq_along(probs_3d)) {
    ti <- grid$cti[k]
    out[ti] <- out[ti] + probs_3d[k]
  }
  s <- sum(out)
  if (s > 1e-12) out / s else rep(1 / grid$n_targets, grid$n_targets)
}

#' Fit 2D Gaussian T20 grouping parameters for one player's 16-score count vector
#'
#' @param counts Numeric vector of length 16 matching `ACCURACY_TARGET_SCORES`.
#' @param grid Precomputed board grid from [build_t20_board_grid()].
#' @return Named list with `sigma_x_mm`, `sigma_y_mm`, `sigma_r_mm`, `drift_x_mm`,
#'   `p_t20_est`, `exp_pts_1d`, or `NULL` if `sum(counts) < 20`.
#' @export
fit_single_player_accuracy <- function(counts, grid = NULL) {
  counts <- as.numeric(counts)
  n_v20 <- sum(counts, na.rm = TRUE)
  if (!is.finite(n_v20) || n_v20 < 20) return(NULL)
  if (is.null(grid)) grid <- build_t20_board_grid()

  # Analytical starting point for horizontal drift so optimizer never stalls at 0
  left_n  <- sum(counts[c(5L, 7L, 9L, 11L, 13L)])
  right_n <- sum(counts[c(6L, 8L, 10L, 12L, 14L)])
  lr_tot  <- left_n + right_n
  init_mux <- if (lr_tot >= 10) {
    max(-6.0, min(6.0, (0.5 - left_n / lr_tot) * 14.0))
  } else {
    0.0
  }

  nll <- function(theta) {
    sx <- theta[1]; sy <- theta[2]; mux <- theta[3]
    q <- pmax(t20_visit_distribution(sx, sy, mux, grid), 1e-9)
    # Mild Empirical-Bayes regularizer toward tour average (sx=10.2, sy=6.2, mux=0)
    prior <- 0.08 * ((sx - 10.2)^2 + (sy - 6.2)^2) + 0.18 * (mux^2)
    -sum(counts * log(q)) + prior
  }

  opt <- stats::optim(
    par = c(10.0, 6.0, init_mux),
    fn = nll,
    method = "L-BFGS-B",
    lower = c(4.0, 3.0, -9.0),
    upper = c(32.0, 32.0, 9.0),
    control = list(maxit = 120, factr = 1e7)
  )

  sx <- opt$par[1]
  sy <- opt$par[2]
  mux <- opt$par[3]
  sr <- sqrt(0.5 * (sx^2 + sy^2))
  p1 <- t20_dart_probs(sx, sy, mux, grid)
  # Expected single-dart points aiming at T20 (captures exact 3:1 vertical/horizontal board value)
  exp_pts_1d <- sum(p1 * c(60, 20, 15, 5, 3, 1))

  list(
    sigma_x_mm = round(sx, 2),
    sigma_y_mm = round(sy, 2),
    sigma_r_mm = round(sr, 2),
    drift_x_mm = round(mux, 2),
    p_t20_est  = round(unname(p1[["t20"]]), 4),
    exp_pts_1d = round(exp_pts_1d, 3)
  )
}

#' Fit Implied 2D Board Accuracy across all players in DartConnect visits PBP
#'
#' @param visits Tibble with `player_key`, `score_before`, `turn_score` (and optionally `player_name`).
#' @param ratings Optional ratings tibble with `player_key`, `player_name`, `itg_rating`.
#' @param min_open_visits Minimum open scoring visits (`score_before >= 220`) to fit.
#' @return A JS-safe tibble ready for `darts/player_accuracy.parquet`.
#' @export
fit_player_accuracy_table <- function(visits, ratings = NULL, min_open_visits = 80L) {
  open_v <- visits |>
    dplyr::filter(!is.na(player_key), !is.na(score_before), !is.na(turn_score),
                  score_before >= 220L) |>
    dplyr::mutate(ts = as.integer(round(turn_score)))

  if (nrow(open_v) == 0L) {
    return(tibble::tibble())
  }

  # Summary counts per player
  p_open <- open_v |>
    dplyr::group_by(player_key) |>
    dplyr::summarise(
      n_open_visits = as.integer(dplyr::n()),
      n_switch_19   = as.integer(sum(ts %in% ACCURACY_SWITCH19_SCORES)),
      n_left5       = as.integer(sum(ts %in% ACCURACY_LEFT5_SCORES)),
      n_right1      = as.integer(sum(ts %in% ACCURACY_RIGHT1_SCORES)),
      n_clean20     = as.integer(sum(ts %in% ACCURACY_CLEAN20_SCORES)),
      .groups = "drop"
    ) |>
    dplyr::filter(n_open_visits >= min_open_visits)

  if (nrow(p_open) == 0L) return(tibble::tibble())

  # Tabulate 16 symmetric target scores per eligible player
  sub_t <- open_v |>
    dplyr::filter(player_key %in% p_open$player_key, ts %in% ACCURACY_TARGET_SCORES)
  tab <- table(
    factor(sub_t$player_key, levels = p_open$player_key),
    factor(sub_t$ts, levels = ACCURACY_TARGET_SCORES)
  )

  grid <- build_t20_board_grid(step_mm = 1.0)
  out_list <- vector("list", nrow(p_open))

  for (i in seq_len(nrow(p_open))) {
    pk <- p_open$player_key[i]
    cnts <- as.numeric(tab[i, ])
    fit <- fit_single_player_accuracy(cnts, grid)
    if (is.null(fit)) next
    n_v20 <- as.integer(sum(cnts))
    l5 <- p_open$n_left5[i]
    r1 <- p_open$n_right1[i]
    lr_tot <- l5 + r1

    out_list[[i]] <- tibble::tibble(
      player_key    = pk,
      n_open_visits = p_open$n_open_visits[i],
      n_v20_visits  = n_v20,
      sigma_x_mm    = fit$sigma_x_mm,
      sigma_y_mm    = fit$sigma_y_mm,
      sigma_r_mm    = fit$sigma_r_mm,
      aspect_ratio  = round(fit$sigma_x_mm / fit$sigma_y_mm, 2),
      drift_x_mm    = fit$drift_x_mm,
      left5_share   = if (lr_tot > 0L) round(l5 / lr_tot, 4) else 0.5,
      p_t20_est     = fit$p_t20_est,
      exp_pts_1d    = fit$exp_pts_1d,
      clean_20_pct  = round(p_open$n_clean20[i] / max(1L, n_v20), 4),
      switch_19_pct = round(p_open$n_switch_19[i] / max(1L, p_open$n_open_visits[i]), 4)
    )
  }

  res <- dplyr::bind_rows(out_list)
  if (nrow(res) == 0L) return(res)

  # Attach canonical player_name from ratings (fallback to visits)
  if (!is.null(ratings) && "player_name" %in% names(ratings)) {
    name_lu <- ratings |>
      dplyr::distinct(player_key, .keep_all = TRUE) |>
      dplyr::select(player_key, player_name)
  } else if ("player_name" %in% names(visits)) {
    name_lu <- visits |>
      dplyr::filter(!is.na(player_name)) |>
      dplyr::distinct(player_key, .keep_all = TRUE) |>
      dplyr::select(player_key, player_name)
  } else {
    name_lu <- tibble::tibble(player_key = res$player_key, player_name = res$player_key)
  }

  # Calibrate ITG Implied Accuracy Rating (0-100 scale: 3 * exp_pts_1d on T20,
  # anchored so elite ~100, tour median ~85)
  res <- res |>
    dplyr::left_join(name_lu, by = "player_key") |>
    dplyr::mutate(
      player_name = dplyr::coalesce(player_name, player_key),
      accuracy_rating = round(pmax(50, pmin(99.9, 3 * exp_pts_1d * 0.805)), 1),
      drift_label = dplyr::case_when(
        drift_x_mm <= -1.2 ~ "Pulls left (5)",
        drift_x_mm >=  1.2 ~ "Pushes right (1)",
        TRUE               ~ "Centered"
      ),
      grouping_style = dplyr::case_when(
        sigma_y_mm <= 5.25 & sigma_x_mm <= 9.2 ~ "Laser All-Round",
        sigma_y_mm <= 5.25                     ~ "Treble-Wire Laser",
        sigma_x_mm <= 8.85                     ~ "Straight-Arm Sniper",
        sigma_r_mm <= 8.10                     ~ "Tight Grouper",
        TRUE                                   ~ "Wide-Spread Scorer"
      )
    )

  # Ranks among qualified players (n_open_visits >= 300)
  qual <- res$n_open_visits >= 300L
  res$rank_sigma_r <- NA_integer_
  res$rank_sigma_y <- NA_integer_
  res$rank_sigma_x <- NA_integer_
  if (any(qual)) {
    res$rank_sigma_r[qual] <- as.integer(rank(res$sigma_r_mm[qual], ties.method = "min"))
    res$rank_sigma_y[qual] <- as.integer(rank(res$sigma_y_mm[qual], ties.method = "min"))
    res$rank_sigma_x[qual] <- as.integer(rank(res$sigma_x_mm[qual], ties.method = "min"))
  }

  res |>
    dplyr::arrange(sigma_r_mm) |>
    dplyr::select(
      player_key, player_name, n_open_visits, n_v20_visits,
      sigma_x_mm, sigma_y_mm, sigma_r_mm, aspect_ratio,
      drift_x_mm, left5_share, p_t20_est, exp_pts_1d,
      clean_20_pct, switch_19_pct, accuracy_rating,
      drift_label, grouping_style,
      rank_sigma_r, rank_sigma_y, rank_sigma_x
    )
}
