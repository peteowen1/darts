# ==============================================================================
# candidate.R (EDITABLE during Darts 180s autoresearch)
#
# Move-37 #2 (m37c_player_vol_disp_opp_x_3da):
#   Adds player-specific match volatility dispersion scaling (vol_mult^alpha_vol
#   for Total 180s r_tot) and symmetric opponent-pressure x 3DA interaction
#   plus leg-win-share visit asymmetry inside the H9 post-DP ridge head,
#   strictly calibrated on pre-2025 OOF on top of m37b champion.
# ==============================================================================

.d_clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))

.d_ll_3way <- function(res, p1, pt, p2) {
  p <- data.table::fifelse(res == "p1", p1, data.table::fifelse(res == "tie", pt, p2))
  -log(.d_clip_p(p))
}

.d_resid_mats <- function(df, stats_obj = NULL) {
  mk <- function(pfx, opp) {
    wsv  <- pmax(0.0, as.numeric(df[[paste0(pfx, "wsv_365")]]))
    w_ev <- wsv / (wsv + 40.0)
    owsv <- pmax(0.0, as.numeric(df[[paste0(opp, "wsv_365")]]))
    ow_ev <- owsv / (owsv + 40.0)

    r140 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w140_365")]]) / pmax(1.0, wsv), 0.16)
    rt19 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "wt19_365")]]) / pmax(1.0, wsv), 0.08)
    r17x <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w17x_365")]]) / pmax(1.0, wsv), 0.015)

    wls <- pmax(0.0, as.numeric(df[[paste0(pfx, "wl_stg")]]))
    wlf <- pmax(0.0, as.numeric(df[[paste0(pfx, "wl_flr")]]))
    wh  <- ifelse(wls > 0 & wlf > 0, 2.0 * wls * wlf / (wls + wlf), 0.0)
    stg_diff <- ifelse(wh > 0,
                       (as.numeric(df[[paste0(pfx, "w180_stg")]]) / pmax(1.0, wls) -
                        as.numeric(df[[paste0(pfx, "w180_flr")]]) / pmax(1.0, wlf)) * (wh / (wh + 30.0)),
                       0.0)

    cbind(
      ev_f9_gap   = w_ev * (as.numeric(df[[paste0(pfx, "f9_eb")]]) - as.numeric(df[[paste0(pfx, "avg_skill")]])),
      ev_ssd      = w_ev * (as.numeric(df[[paste0(pfx, "ssd_eb")]]) - 35.0),
      ev_cva      = w_ev * as.numeric(df[[paste0(pfx, "cva_eb")]]),
      ev_r140     = w_ev * (r140 - 0.16),
      ev_t19      = w_ev * (rt19 - 0.08),
      ev_17x      = w_ev * (r17x - 0.015),
      opp_avg     = as.numeric(df[[paste0(opp, "avg_skill")]]) - 88.0,
      opp_dw      = ow_ev * (as.numeric(df[[paste0(opp, "dw_eb")]]) - 15.5),
      stg_180_eb  = as.numeric(df$is_stage) * stg_diff,
      log_ft      = log(pmax(3.0, as.numeric(df$first_to)) / 6.0)
    )
  }
  M1 <- mk("p1_", "p2_")
  M2 <- mk("p2_", "p1_")
  p  <- ncol(M1)
  if (is.null(stats_obj)) {
    Mb <- rbind(M1, M2)
    sd_ <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Mb[, j])
      s <- if (sum(ok) > 10L) stats::sd(Mb[ok, j]) else 1.0
      if (!is.finite(s) || s < 1e-6) 1.0 else s
    }, numeric(1L))
    stats_obj <- list(sd_ = sd_)
  }
  M1[!is.finite(M1)] <- 0.0; M2[!is.finite(M2)] <- 0.0
  M1 <- sweep(M1, 2L, stats_obj$sd_, "/")
  M2 <- sweep(M2, 2L, stats_obj$sd_, "/")
  M1[] <- pmax(-4.0, pmin(4.0, M1))
  M2[] <- pmax(-4.0, pmin(4.0, M2))
  list(M1 = M1, M2 = M2, stats = stats_obj)
}

.d_fit_pois_resid <- function(X, y, log_base_mu, l2) {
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
  list(b0 = opt$par[1L], w = opt$par[-1L])
}

.d_dp_leg_dists_vec <- function(ph1_v, ph2_v, ft_v, is_sets_v) {
  ph1_r <- round(pmin(0.96, pmax(0.04, ph1_v)), 3L)
  ph2_r <- round(pmin(0.96, pmax(0.04, ph2_v)), 3L)
  keys  <- paste(ft_v, as.integer(is_sets_v), ph1_r, ph2_r, sep = "_")
  ukeys <- unique(keys)
  first_idx <- match(ukeys, keys)
  u_mu <- numeric(length(ukeys))
  u_va <- numeric(length(ukeys))
  u_dist <- vector("list", length(ukeys))
  for (j in seq_along(ukeys)) {
    i <- first_idx[j]
    ld <- dp_match_legs_dist(ph1_r[i], ph2_r[i], first_to = ft_v[i], is_sets = is_sets_v[i], first_to_legs = 3L)
    pr <- ld$prob / sum(ld$prob)
    m  <- sum(ld$legs * pr)
    u_mu[j] <- m
    u_va[j] <- sum(((ld$legs - m)^2) * pr)
    nz <- which(pr > 1e-4)
    p_nz <- pr[nz]; p_nz <- p_nz / sum(p_nz)
    u_dist[[j]] <- list(legs = ld$legs[nz], prob = p_nz)
  }
  m_idx <- match(keys, ukeys)
  list(mu = u_mu[m_idx], var = u_va[m_idx], m_idx = m_idx, u_dist = u_dist)
}

.d_3way_exact_L <- function(r1_v, r2_v, dp_obj, nv_visits = 5.0, k_d = 1500.0) {
  n <- length(r1_v)
  u_len <- vapply(dp_obj$u_dist, function(x) length(x$legs), integer(1L))
  r_len <- u_len[dp_obj$m_idx]
  row_i <- rep.int(seq_len(n), r_len)
  u_L <- lapply(dp_obj$u_dist, `[[`, "legs")
  u_P <- lapply(dp_obj$u_dist, `[[`, "prob")
  L_all <- unlist(u_L[dp_obj$m_idx], use.names = FALSE)
  P_all <- unlist(u_P[dp_obj$m_idx], use.names = FALSE)

  p3_out <- matrix(0.0, nrow = n, ncol = 3L)
  uL_vals <- sort(unique(L_all))
  for (Lv in uL_vals) {
    sel <- which(L_all == Lv)
    ri  <- row_i[sel]
    wi  <- P_all[sel]
    m1  <- pmax(0.02, Lv * r1_v[ri])
    m2  <- pmax(0.02, Lv * r2_v[ri])
    m_max <- max(m1, m2)
    KMAX <- max(20L, min(60L, as.integer(ceiling(m_max + 6.0 * sqrt(m_max + 1.0)))))
    kk <- 0:KMAX
    ns <- length(ri)
    if (is.finite(nv_visits)) {
      sz <- max(1L, as.integer(round(nv_visits * Lv)))
      pr1 <- pmin(0.95, pmax(1e-5, m1 / sz))
      pr2 <- pmin(0.95, pmax(1e-5, m2 / sz))
      p1_m <- matrix(stats::dbinom(rep(kk, each = ns), size = sz, prob = rep(pr1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dbinom(rep(kk, each = ns), size = sz, prob = rep(pr2, times = KMAX + 1L)), nrow = ns)
    } else if (all(k_d >= 1000.0)) {
      p1_m <- matrix(stats::dpois(rep(kk, each = ns), lambda = rep(m1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dpois(rep(kk, each = ns), lambda = rep(m2, times = KMAX + 1L)), nrow = ns)
    } else {
      kv <- if (length(k_d) == 1L) rep(k_d, ns) else k_d[ri]
      p1_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = rep(kv, times = KMAX + 1L), mu = rep(m1, times = KMAX + 1L)), nrow = ns)
      p2_m <- matrix(stats::dnbinom(rep(kk, each = ns), size = rep(kv, times = KMAX + 1L), mu = rep(m2, times = KMAX + 1L)), nrow = ns)
    }
    p1_m <- p1_m / pmax(1e-15, rowSums(p1_m))
    p2_m <- p2_m / pmax(1e-15, rowSums(p2_m))
    pt  <- rowSums(p1_m * p2_m)
    if (ns == 1L) {
      cdf2 <- c(0.0, cumsum(p2_m[1L, -(KMAX + 1L)]))
      pw1  <- sum(p1_m[1L, ] * cdf2)
    } else {
      cdf2 <- cbind(0.0, t(apply(p2_m[, -(KMAX + 1L), drop = FALSE], 1L, cumsum)))
      pw1  <- rowSums(p1_m * cdf2)
    }
    pw2 <- pmax(0.0, 1.0 - pw1 - pt)
    p3_out[ri, 1L] <- p3_out[ri, 1L] + wi * pw1
    p3_out[ri, 2L] <- p3_out[ri, 2L] + wi * pt
    p3_out[ri, 3L] <- p3_out[ri, 3L] + wi * pw2
  }
  p3_out
}

.d_eval_core <- function(df, r1, r2, b0, eta_scale, k_disp_legs, sd_form_mult, r_tot_mult,
                         nv_visits = 5.0, vol_disp_alpha = 0.0, lm_list = NULL, need_3way = TRUE) {
  n <- nrow(df)
  stage_m <- data.table::fifelse(df$is_stage == 1L & !df$is_sets, 1.05, 1.00)
  k_d     <- data.table::fifelse(df$is_sets, 30.0, k_disp_legs)
  msd     <- data.table::fifelse(df$is_sets, 0.35, 0.25)
  sd_m    <- data.table::fifelse(df$is_sets, 0.60, 1.00)
  damp    <- data.table::fifelse(df$is_sets, (3.0 / pmax(3.0, df$first_to))^0.175,
                                 (6.0 / pmax(6.0, df$first_to))^0.12)
  sd_form <- sd_form_mult * data.table::fifelse(df$is_sets, 0.24, 0.20) * damp * df$vol_mult * sd_m
  form_sd_eff <- msd * sd_m

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  e_m1 <- numeric(n); e_m2 <- numeric(n); e_tot <- numeric(n)
  e_tot2 <- numeric(n); e_cond_var <- numeric(n)
  p3_acc <- matrix(0.0, nrow = n, ncol = 3L)
  eta_v  <- eta_scale * df$eta_skill

  for (g in seq_along(gh_z)) {
    z <- gh_z[g]; wg <- gh_w[g]
    if (!is.null(lm_list)) {
      lm_g <- lm_list[[g]]
    } else {
      eta_g <- eta_v + form_sd_eff * z
      lm_g  <- .d_dp_leg_dists_vec(stats::plogis(b0 + eta_g), stats::plogis(b0 - eta_g),
                                   df$first_to, df$is_sets)
    }
    rf1 <- r1 * stage_m * exp( 0.55 * sd_form * z)
    rf2 <- r2 * stage_m * exp(-0.55 * sd_form * z)
    m1_g <- pmax(0.02, lm_g$mu * rf1)
    m2_g <- pmax(0.02, lm_g$mu * rf2)
    mt_g <- m1_g + m2_g
    el2_g <- lm_g$var + lm_g$mu^2
    # Exact Law of Total Variance for Total Match 180s (match-level variance adds across N1 + N2)
    cond_var_g <- mt_g + el2_g * (rf1^2 + rf2^2) / k_d + lm_g$var * (rf1 + rf2)^2

    e_m1       <- e_m1 + wg * m1_g
    e_m2       <- e_m2 + wg * m2_g
    e_tot      <- e_tot + wg * mt_g
    e_tot2     <- e_tot2 + wg * (mt_g^2)
    e_cond_var <- e_cond_var + wg * cond_var_g
    if (isTRUE(need_3way)) {
      p3_acc   <- p3_acc + wg * .d_3way_exact_L(rf1, rf2, lm_g, nv_visits = nv_visits, k_d = k_d)
    }
  }
  var_tot <- e_cond_var + pmax(0.0, e_tot2 - e_tot^2)
  vol_sc  <- pmax(0.5, pmin(2.0, as.numeric(df$vol_mult)))^vol_disp_alpha
  r_tot   <- pmin(500.0, pmax(0.5, r_tot_mult * vol_sc * (e_tot^2) / pmax(1e-4, var_tot - e_tot)))
  if (isTRUE(need_3way)) {
    p3_acc <- p3_acc / rowSums(p3_acc)
    p1_o <- .d_clip_p(p3_acc[, 1]); pt_o <- .d_clip_p(p3_acc[, 2]); p2_o <- .d_clip_p(p3_acc[, 3])
  } else {
    p1_o <- rep(1 / 3, n); pt_o <- rep(1 / 3, n); p2_o <- rep(1 / 3, n)
  }

  list(e_tot = e_tot, e_m1 = e_m1, e_m2 = e_m2, r_tot = r_tot,
       p1 = p1_o, pt = pt_o, p2 = p2_o)
}

.d_base_rates <- function(df, pr_a, pr_b, kern_w, prior_legs) {
  pr1 <- pmin(0.60, pmax(0.02, exp(pr_a + pr_b * df$p1_avg_skill)))
  pr2 <- pmin(0.60, pmax(0.02, exp(pr_a + pr_b * df$p2_avg_skill)))
  wl1 <- kern_w[1] * df$p1_wl_60 + kern_w[2] * df$p1_wl_120 + kern_w[3] * df$p1_wl_240 + kern_w[4] * df$p1_wl_365
  w1  <- kern_w[1] * df$p1_w180_60 + kern_w[2] * df$p1_w180_120 + kern_w[3] * df$p1_w180_240 + kern_w[4] * df$p1_w180_365
  wl2 <- kern_w[1] * df$p2_wl_60 + kern_w[2] * df$p2_wl_120 + kern_w[3] * df$p2_wl_240 + kern_w[4] * df$p2_wl_365
  w2  <- kern_w[1] * df$p2_w180_60 + kern_w[2] * df$p2_w180_120 + kern_w[3] * df$p2_w180_240 + kern_w[4] * df$p2_w180_365
  list(r1 = (w1 + prior_legs * pr1) / (wl1 + prior_legs),
       r2 = (w2 + prior_legs * pr2) / (wl2 + prior_legs))
}

.d_post_mats <- function(df, r1, r2, e_m1, e_m2, stats_obj = NULL) {
  mk <- function(r_own, r_opp, em_own, em_opp, eta_s, pfx, opp) {
    a_own <- as.numeric(df[[paste0(pfx, "avg_skill")]]) - 88.0
    a_opp <- as.numeric(df[[paste0(opp, "avg_skill")]]) - 88.0
    cbind(
      log_r_ratio     = log(pmax(0.02, r_own) / pmax(0.02, r_opp)),
      eta_signed      = eta_s,
      eta_abs         = abs(eta_s),
      log_em_tot      = log(pmax(0.1, em_own + em_opp) / 4.2),
      mom_own         = as.numeric(df[[paste0(pfx, "avg_fast")]]) - as.numeric(df[[paste0(pfx, "avg_slow")]]),
      mom_opp         = as.numeric(df[[paste0(opp, "avg_fast")]]) - as.numeric(df[[paste0(opp, "avg_slow")]]),
      vol_own         = as.numeric(df[[paste0(pfx, "vol_sd")]]) - 5.8,
      vol_opp         = as.numeric(df[[paste0(opp, "vol_sd")]]) - 5.8,
      opp_press_x_3da = (a_own * a_opp) / 25.0,
      win_share_asym  = stats::plogis(eta_s) - 0.5
    )
  }
  Z1 <- mk(r1, r2, e_m1, e_m2,  df$eta_skill, "p1_", "p2_")
  Z2 <- mk(r2, r1, e_m2, e_m1, -df$eta_skill, "p2_", "p1_")
  p  <- ncol(Z1)
  if (is.null(stats_obj)) {
    Zb <- rbind(Z1, Z2)
    sd_ <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Zb[, j])
      s <- if (sum(ok) > 10L) stats::sd(Zb[ok, j]) else 1.0
      if (!is.finite(s) || s < 1e-6) 1.0 else s
    }, numeric(1L))
    stats_obj <- list(sd_ = sd_)
  }
  Z1[!is.finite(Z1)] <- 0.0; Z2[!is.finite(Z2)] <- 0.0
  Z1 <- sweep(Z1, 2L, stats_obj$sd_, "/"); Z2 <- sweep(Z2, 2L, stats_obj$sd_, "/")
  Z1[] <- pmax(-4.0, pmin(4.0, Z1)); Z2[] <- pmax(-4.0, pmin(4.0, Z2))
  list(Z1 = Z1, Z2 = Z2, stats = stats_obj)
}

fit_candidate <- function(train_df) {
  pr_df <- rbind(
    train_df[, .(n180 = n180_1, legs = actual_legs, avg = p1_avg_skill)],
    train_df[, .(n180 = n180_2, legs = actual_legs, avg = p2_avg_skill)]
  )[legs > 0 & is.finite(n180) & is.finite(avg)]
  m_pr <- stats::glm(n180 ~ offset(log(legs)) + avg, data = pr_df, family = stats::poisson())
  cc <- stats::coef(m_pr)
  pr_a <- unname(cc[1L]); pr_b <- unname(cc[2L])

  # Step 1: Calibrate (b0, eta_scale) on < 2025 actual_legs MSE
  best_lmse <- Inf; best_b0 <- 0.51; best_es <- 1.0
  for (b0 in c(0.45, 0.51, 0.58, 0.65)) {
    for (es in c(0.80, 0.95, 1.10, 1.25)) {
      lm <- .dp_leg_moments_vec(stats::plogis(b0 + es * train_df$eta_skill),
                                stats::plogis(b0 - es * train_df$eta_skill),
                                train_df$first_to, train_df$is_sets)
      mse <- mean((train_df$actual_legs - lm$mu)^2)
      if (mse < best_lmse) { best_lmse <- mse; best_b0 <- b0; best_es <- es }
    }
  }

  # Step 2: Tune structural decay kernel & prior_legs
  kern_grid <- list(
    k_60_240  = c(0.5, 0.0, 0.5, 0.0),
    k_120_365 = c(0.0, 0.4, 0.0, 0.6),
    k_365     = c(0.0, 0.0, 0.0, 1.0)
  )
  pl_grid <- c(35.0, 60.0, 90.0, 130.0)
  best_rnll <- Inf; best_kern <- kern_grid$k_60_240; best_pl <- 45.0
  for (knm in names(kern_grid)) {
    kw <- kern_grid[[knm]]
    for (pl in pl_grid) {
      br <- .d_base_rates(train_df, pr_a, pr_b, kw, pl)
      nll <- -0.5 * (mean(stats::dpois(train_df$n180_1, pmax(0.02, train_df$actual_legs * br$r1), log = TRUE)) +
                     mean(stats::dpois(train_df$n180_2, pmax(0.02, train_df$actual_legs * br$r2), log = TRUE)))
      if (nll < best_rnll) { best_rnll <- nll; best_kern <- kw; best_pl <- pl }
    }
  }
  br_tr <- .d_base_rates(train_df, pr_a, pr_b, best_kern, best_pl)

  # Step 3: Tune evidence-gated Poisson log-rate residual strictly via 4-fold tournament CV
  tourns  <- sort(unique(train_df$tournament))
  t_fold  <- stats::setNames(((seq_along(tourns) - 1L) %% 4L) + 1L, tourns)
  fold_id <- unname(t_fold[train_df$tournament])

  rm_all <- .d_resid_mats(train_df, NULL)
  l2_grid <- c(25.0, 100.0, 300.0, 1000.0, 4000.0)
  best_l2 <- 300.0; best_cv_nll <- Inf
  best_oof_r1 <- br_tr$r1; best_oof_r2 <- br_tr$r2

  for (l2 in l2_grid) {
    o_r1 <- numeric(nrow(train_df)); o_r2 <- numeric(nrow(train_df))
    for (f in 1:4) {
      va <- which(fold_id == f); tr <- which(fold_id != f)
      X_tr <- rbind(rm_all$M1[tr, , drop = FALSE], rm_all$M2[tr, , drop = FALSE])
      y_tr <- c(train_df$n180_1[tr], train_df$n180_2[tr])
      off_tr <- log(pmax(0.02, c(train_df$actual_legs[tr] * br_tr$r1[tr],
                                 train_df$actual_legs[tr] * br_tr$r2[tr])))
      mf <- .d_fit_pois_resid(X_tr, y_tr, off_tr, l2 = l2)
      o_r1[va] <- pmin(0.65, pmax(0.02, br_tr$r1[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M1[va, , drop = FALSE] %*% mf$w))))))
      o_r2[va] <- pmin(0.65, pmax(0.02, br_tr$r2[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M2[va, , drop = FALSE] %*% mf$w))))))
    }
    nll <- -0.5 * (mean(stats::dpois(train_df$n180_1, pmax(0.02, train_df$actual_legs * o_r1), log = TRUE)) +
                   mean(stats::dpois(train_df$n180_2, pmax(0.02, train_df$actual_legs * o_r2), log = TRUE)))
    if (nll < best_cv_nll) {
      best_cv_nll <- nll; best_l2 <- l2; best_oof_r1 <- o_r1; best_oof_r2 <- o_r2
    }
  }

  m_resid <- .d_fit_pois_resid(
    rbind(rm_all$M1, rm_all$M2),
    c(train_df$n180_1, train_df$n180_2),
    log(pmax(0.02, c(train_df$actual_legs * br_tr$r1, train_df$actual_legs * br_tr$r2))),
    l2 = best_l2
  )

  # Step 4: Calibrate exact DP leg-PMF finite-visit Binomial nv_visits for 3-way Most 180s,
  # plus sd_form_mult and bounded LTV r_tot_mult (preserving physical DP leg-count variance)
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  msd_tr <- data.table::fifelse(train_df$is_sets, 0.35, 0.25)
  sd_m_tr <- data.table::fifelse(train_df$is_sets, 0.60, 1.00)
  fse_tr <- msd_tr * sd_m_tr
  lm_list_tr <- lapply(gh_z, function(z) {
    eta_g <- best_es * train_df$eta_skill + fse_tr * z
    .d_dp_leg_dists_vec(stats::plogis(best_b0 + eta_g), stats::plogis(best_b0 - eta_g),
                        train_df$first_to, train_df$is_sets)
  })

  best_jll <- Inf; best_kd <- 1500.0; best_sfm <- 0.0; best_rtm <- 2.5; best_nv <- 5.0; best_vda <- 0.0
  vol_tr <- pmax(0.5, pmin(2.0, as.numeric(train_df$vol_mult)))
  for (nv in c(Inf, 8.0, 5.0, 3.5)) {
    for (sfm in c(0.0, 0.25, 0.55)) {
      ev <- .d_eval_core(train_df, best_oof_r1, best_oof_r2, best_b0, best_es, 1500.0, sfm, 1.0,
                         nv_visits = nv, vol_disp_alpha = 0.0, lm_list = lm_list_tr, need_3way = TRUE)
      ll_m <- mean(.d_ll_3way(train_df$most_180_outcome, ev$p1, ev$pt, ev$p2))
      for (rtm in c(0.75, 1.0, 1.35, 1.80, 2.50)) {
        for (vda in c(-1.5, -0.75, 0.0, 0.75)) {
          ll_t <- -mean(stats::dnbinom(as.integer(train_df$tot_180),
                                       size = pmin(500.0, pmax(0.5, ev$r_tot * rtm * (vol_tr^vda))),
                                       mu = ev$e_tot, log = TRUE))
          jll <- 0.5 * (ll_t + ll_m)
          if (jll < best_jll) {
            best_jll <- jll; best_nv <- nv; best_sfm <- sfm; best_rtm <- rtm; best_vda <- vda
          }
        }
      }
    }
  }

  # Step 5: H9 + Move-37 #2 symmetric (k1 <-> k2 exchangeable) L2 Poisson ridge post-DP residual head
  ev_oof <- .d_eval_core(train_df, best_oof_r1, best_oof_r2, best_b0, best_es, best_kd, best_sfm, best_rtm,
                         nv_visits = best_nv, vol_disp_alpha = best_vda, lm_list = lm_list_tr, need_3way = FALSE)
  pm_all <- .d_post_mats(train_df, best_oof_r1, best_oof_r2, ev_oof$e_m1, ev_oof$e_m2, NULL)
  best_l2p <- 10000.0; best_post_cv <- Inf
  for (l2p in c(200.0, 1000.0, 4000.0, 15000.0, 60000.0)) {
    om1 <- numeric(nrow(train_df)); om2 <- numeric(nrow(train_df))
    for (f in 1:4) {
      va <- which(fold_id == f); tr_i <- which(fold_id != f)
      Xp <- rbind(pm_all$Z1[tr_i, , drop = FALSE], pm_all$Z2[tr_i, , drop = FALSE])
      yp <- c(train_df$n180_1[tr_i], train_df$n180_2[tr_i])
      offp <- log(pmax(0.02, c(ev_oof$e_m1[tr_i], ev_oof$e_m2[tr_i])))
      mp <- .d_fit_pois_resid(Xp, yp, offp, l2 = l2p)
      om1[va] <- pmax(0.02, ev_oof$e_m1[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z1[va, , drop = FALSE] %*% mp$w)))))
      om2[va] <- pmax(0.02, ev_oof$e_m2[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z2[va, , drop = FALSE] %*% mp$w)))))
    }
    cv_t <- -mean(stats::dnbinom(as.integer(train_df$tot_180), size = ev_oof$r_tot, mu = om1 + om2, log = TRUE))
    if (cv_t < best_post_cv) { best_post_cv <- cv_t; best_l2p <- l2p }
  }
  m_post <- .d_fit_pois_resid(
    rbind(pm_all$Z1, pm_all$Z2),
    c(train_df$n180_1, train_df$n180_2),
    log(pmax(0.02, c(ev_oof$e_m1, ev_oof$e_m2))),
    l2 = best_l2p
  )

  list(
    name           = "m37c_player_vol_disp_opp_x_3da",
    pr_a           = pr_a,
    pr_b           = pr_b,
    kern_w         = best_kern,
    prior_legs     = best_pl,
    rm_stats       = rm_all$stats,
    m_resid        = m_resid,
    best_l2        = best_l2,
    b0             = best_b0,
    eta_scale      = best_es,
    k_disp_legs    = best_kd,
    sd_form_mult   = best_sfm,
    r_tot_mult     = best_rtm,
    nv_visits      = best_nv,
    vol_disp_alpha = best_vda,
    pm_stats       = pm_all$stats,
    m_post         = m_post,
    best_l2p       = best_l2p
  )
}

predict_candidate <- function(model, test_x) {
  br <- .d_base_rates(test_x, model$pr_a, model$pr_b, model$kern_w, model$prior_legs)
  rm <- .d_resid_mats(test_x, model$rm_stats)
  s1 <- pmin(0.5, pmax(-0.5, model$m_resid$b0 + as.vector(rm$M1 %*% model$m_resid$w)))
  s2 <- pmin(0.5, pmax(-0.5, model$m_resid$b0 + as.vector(rm$M2 %*% model$m_resid$w)))
  r1 <- pmin(0.65, pmax(0.02, br$r1 * exp(s1)))
  r2 <- pmin(0.65, pmax(0.02, br$r2 * exp(s2)))

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  msd_te <- data.table::fifelse(test_x$is_sets, 0.35, 0.25)
  sd_m_te <- data.table::fifelse(test_x$is_sets, 0.60, 1.00)
  fse_te <- msd_te * sd_m_te
  lm_list_te <- lapply(gh_z, function(z) {
    eta_g <- model$eta_scale * test_x$eta_skill + fse_te * z
    .d_dp_leg_dists_vec(stats::plogis(model$b0 + eta_g), stats::plogis(model$b0 - eta_g),
                        test_x$first_to, test_x$is_sets)
  })

  ev0 <- .d_eval_core(
    test_x, r1, r2, model$b0, model$eta_scale,
    model$k_disp_legs, model$sd_form_mult, model$r_tot_mult,
    nv_visits = model$nv_visits, vol_disp_alpha = model$vol_disp_alpha,
    lm_list = lm_list_te, need_3way = FALSE
  )
  pm <- .d_post_mats(test_x, r1, r2, ev0$e_m1, ev0$e_m2, model$pm_stats)
  d1 <- pmin(0.35, pmax(-0.35, model$m_post$b0 + as.vector(pm$Z1 %*% model$m_post$w)))
  d2 <- pmin(0.35, pmax(-0.35, model$m_post$b0 + as.vector(pm$Z2 %*% model$m_post$w)))
  r1_f <- pmin(0.65, pmax(0.02, r1 * exp(d1)))
  r2_f <- pmin(0.65, pmax(0.02, r2 * exp(d2)))

  ev <- .d_eval_core(
    test_x, r1_f, r2_f, model$b0, model$eta_scale,
    model$k_disp_legs, model$sd_form_mult, model$r_tot_mult,
    nv_visits = model$nv_visits, vol_disp_alpha = model$vol_disp_alpha,
    lm_list = lm_list_te, need_3way = TRUE
  )
  data.table::data.table(
    match_id    = as.character(test_x$match_id),
    exp_tot_180 = ev$e_tot,
    exp_180_1   = ev$e_m1,
    exp_180_2   = ev$e_m2,
    r_tot       = ev$r_tot,
    p_most_1    = ev$p1,
    p_most_tie  = ev$pt,
    p_most_2    = ev$p2
  )
}
