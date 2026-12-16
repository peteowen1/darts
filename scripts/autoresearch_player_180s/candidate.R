# ==============================================================================
# candidate.R (EDITABLE during Darts Individual Player 180s O/U autoresearch)
#
# H5 (h5_t19_cover_shot_tail_truncation):
#   Direct T19 cover-shot switch-rate (t19_share, t19_17x_share) + rate_140_plus
#   + 180-per-140 conversion ratio exponential right-tail tilt on the discrete
#   player-180s PMF for high-count blowups (h(k) = pmax(0, k - k0), k0 tuned
#   in {2, 3}), directly optimizing exact player_180s_joint_ll (0.5*count_nll +
#   0.5*mean_ou_ll) with analytical gradient via 4-fold tournament OOF CV < 2025!
# ==============================================================================

.p180_clip_p <- function(p) pmin(1.0 - 1e-6, pmax(1e-6, as.numeric(p)))

.p180_nb_pmf <- function(mu_v, r_v, kmax = 30L) {
  n <- length(mu_v)
  mu_c <- pmax(1e-4, as.numeric(mu_v))
  r_c  <- pmax(0.5, as.numeric(r_v))
  kk <- 0:(kmax - 1L)
  m_low <- matrix(
    stats::dnbinom(rep(kk, each = n), size = rep(r_c, times = kmax), mu = rep(mu_c, times = kmax)),
    nrow = n, ncol = kmax
  )
  tail_p <- pmax(0.0, 1.0 - rowSums(m_low))
  pmf <- cbind(m_low, tail_p)
  pmf / pmax(1e-15, rowSums(pmf))
}

.p180_fit_m37c_core <- function(train_df) {
  tr_dt <- data.table::as.data.table(train_df)
  pr_df <- data.table::rbindlist(list(
    tr_dt[, .(n180 = n180_1, legs = actual_legs, avg = p1_avg_skill)],
    tr_dt[, .(n180 = n180_2, legs = actual_legs, avg = p2_avg_skill)]
  ))[legs > 0 & is.finite(n180) & is.finite(avg)]
  m_pr <- stats::glm(n180 ~ offset(log(legs)) + avg, data = pr_df, family = stats::poisson())
  cc <- stats::coef(m_pr)
  pr_a <- unname(cc[1L]); pr_b <- unname(cc[2L])

  dp_cache <- new.env(hash = TRUE, parent = emptyenv())
  best_lmse <- Inf; best_b0 <- 0.51; best_es <- 1.0
  for (b0 in c(0.45, 0.51, 0.58, 0.65)) {
    for (es in c(0.80, 0.95, 1.10, 1.25)) {
      lm <- .h3_dp_leg_moments_vec(
        stats::plogis(b0 + es * tr_dt$eta_skill),
        stats::plogis(b0 - es * tr_dt$eta_skill),
        tr_dt$first_to, tr_dt$is_sets, cache_env = dp_cache
      )
      mse <- mean((tr_dt$actual_legs - lm$mu)^2)
      if (mse < best_lmse) { best_lmse <- mse; best_b0 <- b0; best_es <- es }
    }
  }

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
      br <- .h3_base_rates(tr_dt, pr_a, pr_b, kw, pl)
      nll <- -0.5 * (
        mean(stats::dpois(tr_dt$n180_1, pmax(0.02, tr_dt$actual_legs * br$r1), log = TRUE)) +
        mean(stats::dpois(tr_dt$n180_2, pmax(0.02, tr_dt$actual_legs * br$r2), log = TRUE))
      )
      if (nll < best_rnll) { best_rnll <- nll; best_kern <- kw; best_pl <- pl }
    }
  }
  br_tr <- .h3_base_rates(tr_dt, pr_a, pr_b, best_kern, best_pl)

  tourns <- sort(unique(as.character(tr_dt$tournament)))
  t_fold <- stats::setNames(((seq_along(tourns) - 1L) %% 4L) + 1L, tourns)
  fold_id <- unname(t_fold[as.character(tr_dt$tournament)])

  rm_all <- .h3_resid_mats(tr_dt, NULL)
  l2_grid <- c(25.0, 100.0, 300.0, 1000.0, 4000.0)
  best_l2 <- 300.0; best_cv_nll <- Inf
  best_oof_r1 <- br_tr$r1; best_oof_r2 <- br_tr$r2
  for (l2 in l2_grid) {
    o_r1 <- numeric(nrow(tr_dt)); o_r2 <- numeric(nrow(tr_dt))
    for (f in 1:4) {
      va <- which(fold_id == f); tr <- which(fold_id != f)
      X_tr <- rbind(rm_all$M1[tr, , drop = FALSE], rm_all$M2[tr, , drop = FALSE])
      y_tr <- c(tr_dt$n180_1[tr], tr_dt$n180_2[tr])
      off_tr <- log(pmax(0.02, c(tr_dt$actual_legs[tr] * br_tr$r1[tr], tr_dt$actual_legs[tr] * br_tr$r2[tr])))
      mf <- .h3_fit_pois_resid(X_tr, y_tr, off_tr, l2 = l2)
      o_r1[va] <- pmin(0.65, pmax(0.02, br_tr$r1[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M1[va, , drop = FALSE] %*% mf$w))))))
      o_r2[va] <- pmin(0.65, pmax(0.02, br_tr$r2[va] * exp(pmin(0.5, pmax(-0.5, mf$b0 + as.vector(rm_all$M2[va, , drop = FALSE] %*% mf$w))))))
    }
    nll <- -0.5 * (
      mean(stats::dpois(tr_dt$n180_1, pmax(0.02, tr_dt$actual_legs * o_r1), log = TRUE)) +
      mean(stats::dpois(tr_dt$n180_2, pmax(0.02, tr_dt$actual_legs * o_r2), log = TRUE))
    )
    if (nll < best_cv_nll) { best_cv_nll <- nll; best_l2 <- l2; best_oof_r1 <- o_r1; best_oof_r2 <- o_r2 }
  }
  m_resid <- .h3_fit_pois_resid(
    rbind(rm_all$M1, rm_all$M2),
    c(tr_dt$n180_1, tr_dt$n180_2),
    log(pmax(0.02, c(tr_dt$actual_legs * br_tr$r1, tr_dt$actual_legs * br_tr$r2))),
    l2 = best_l2
  )

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  is_sets_v <- as.logical(tr_dt$is_sets)
  fse_v <- data.table::fifelse(is_sets_v, 0.35 * 0.60, 0.25)
  eta_v <- best_es * tr_dt$eta_skill
  lm_pre <- lapply(gh_z, function(z) {
    eta_g <- eta_v + fse_v * z
    .h3_dp_leg_moments_vec(stats::plogis(best_b0 + eta_g), stats::plogis(best_b0 - eta_g),
                           tr_dt$first_to, is_sets_v, cache_env = dp_cache)
  })
  best_tll <- Inf; best_sfm <- 0.0; best_rtm <- 2.5; best_vda <- -1.5
  vol_tr <- pmax(0.5, pmin(2.0, as.numeric(tr_dt$vol_mult)))
  for (sfm in c(0.0, 0.25, 0.55)) {
    ev <- .h3_eval_core(tr_dt, best_oof_r1, best_oof_r2, best_b0, best_es, 1500.0, sfm, 1.0,
                        vol_disp_alpha = 0.0, lm_list = lm_pre, need_3way = FALSE)
    for (rtm in c(0.75, 1.0, 1.35, 1.80, 2.50)) {
      for (vda in c(-1.5, -0.75, 0.0, 0.75)) {
        ll_t <- -mean(stats::dnbinom(as.integer(tr_dt$tot_180),
                                     size = pmin(500.0, pmax(0.5, ev$r_tot * rtm * (vol_tr^vda))),
                                     mu = ev$e_tot, log = TRUE))
        if (ll_t < best_tll) { best_tll <- ll_t; best_sfm <- sfm; best_rtm <- rtm; best_vda <- vda }
      }
    }
  }
  ev_oof <- .h3_eval_core(tr_dt, best_oof_r1, best_oof_r2, best_b0, best_es, 1500.0, best_sfm, best_rtm,
                          vol_disp_alpha = best_vda, lm_list = lm_pre, need_3way = FALSE)
  pm_all <- .h3_post_mats(tr_dt, best_oof_r1, best_oof_r2, ev_oof$e_m1, ev_oof$e_m2, NULL)
  best_l2p <- 60000.0; best_post_cv <- Inf
  best_om1 <- ev_oof$e_m1; best_om2 <- ev_oof$e_m2
  for (l2p in c(200.0, 1000.0, 4000.0, 15000.0, 60000.0)) {
    om1 <- numeric(nrow(tr_dt)); om2 <- numeric(nrow(tr_dt))
    for (f in 1:4) {
      va <- which(fold_id == f); tr_i <- which(fold_id != f)
      Xp <- rbind(pm_all$Z1[tr_i, , drop = FALSE], pm_all$Z2[tr_i, , drop = FALSE])
      yp <- c(tr_dt$n180_1[tr_i], tr_dt$n180_2[tr_i])
      offp <- log(pmax(0.02, c(ev_oof$e_m1[tr_i], ev_oof$e_m2[tr_i])))
      mp <- .h3_fit_pois_resid(Xp, yp, offp, l2 = l2p)
      om1[va] <- pmax(0.02, ev_oof$e_m1[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z1[va, , drop = FALSE] %*% mp$w)))))
      om2[va] <- pmax(0.02, ev_oof$e_m2[va] * exp(pmin(0.35, pmax(-0.35, mp$b0 + as.vector(pm_all$Z2[va, , drop = FALSE] %*% mp$w)))))
    }
    cv_t <- -mean(stats::dnbinom(as.integer(tr_dt$tot_180), size = ev_oof$r_tot, mu = om1 + om2, log = TRUE))
    if (cv_t < best_post_cv) { best_post_cv <- cv_t; best_l2p <- l2p; best_om1 <- om1; best_om2 <- om2 }
  }
  m_post <- .h3_fit_pois_resid(
    rbind(pm_all$Z1, pm_all$Z2),
    c(tr_dt$n180_1, tr_dt$n180_2),
    log(pmax(0.02, c(ev_oof$e_m1, ev_oof$e_m2))),
    l2 = best_l2p
  )
  list(
    pr_a = pr_a, pr_b = pr_b, kern_w = best_kern, prior_legs = best_pl,
    rm_stats = rm_all$stats, m_resid = m_resid, best_l2 = best_l2,
    b0 = best_b0, eta_scale = best_es, k_disp_legs = 1500.0, k_disp_sets = 30.0,
    sd_form_mult = best_sfm, r_tot_mult = best_rtm, vol_disp_alpha = best_vda,
    pm_stats = pm_all$stats, m_post = m_post, best_l2p = best_l2p,
    oof = list(fold_id = fold_id, e_m1 = best_om1, e_m2 = best_om2, r_tot = ev_oof$r_tot)
  )
}

.p180_predict_m37c_means <- function(mod, nx) {
  br <- .h3_base_rates(nx, mod$pr_a, mod$pr_b, mod$kern_w, mod$prior_legs)
  rm <- .h3_resid_mats(nx, mod$rm_stats)
  s1 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M1 %*% as.numeric(mod$m_resid$w))))
  s2 <- pmin(0.5, pmax(-0.5, mod$m_resid$b0 + as.vector(rm$M2 %*% as.numeric(mod$m_resid$w))))
  r1 <- pmin(0.65, pmax(0.02, br$r1 * exp(s1)))
  r2 <- pmin(0.65, pmax(0.02, br$r2 * exp(s2)))

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  is_sets_v <- as.logical(nx$is_sets)
  fse_v <- data.table::fifelse(is_sets_v, 0.35 * 0.60, 0.25)
  eta_v <- mod$eta_scale * as.numeric(nx$eta_skill)
  dp_cache <- new.env(hash = TRUE, parent = emptyenv())
  lm_te <- lapply(gh_z, function(z) {
    eta_g <- eta_v + fse_v * z
    .h3_dp_leg_moments_vec(stats::plogis(mod$b0 + eta_g), stats::plogis(mod$b0 - eta_g),
                           nx$first_to, is_sets_v, cache_env = dp_cache)
  })
  ev0 <- .h3_eval_core(nx, r1, r2, mod$b0, mod$eta_scale, mod$k_disp_legs, mod$sd_form_mult,
                       mod$r_tot_mult, vol_disp_alpha = mod$vol_disp_alpha, lm_list = lm_te, need_3way = FALSE)
  pm <- .h3_post_mats(nx, r1, r2, ev0$e_m1, ev0$e_m2, mod$pm_stats)
  d1 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z1 %*% as.numeric(mod$m_post$w))))
  d2 <- pmin(0.35, pmax(-0.35, mod$m_post$b0 + as.vector(pm$Z2 %*% as.numeric(mod$m_post$w))))
  r1_f <- pmin(0.65, pmax(0.02, r1 * exp(d1)))
  r2_f <- pmin(0.65, pmax(0.02, r2 * exp(d2)))
  ev <- .h3_eval_core(nx, r1_f, r2_f, mod$b0, mod$eta_scale, mod$k_disp_legs, mod$sd_form_mult,
                      mod$r_tot_mult, vol_disp_alpha = mod$vol_disp_alpha, lm_list = lm_te, need_3way = FALSE)
  list(e_m1 = ev$e_m1, e_m2 = ev$e_m2, r_tot = ev$r_tot)
}

.p180_t19_tail_mats <- function(df, stats_obj = NULL) {
  mk <- function(pfx) {
    wsv  <- pmax(0.0, as.numeric(df[[paste0(pfx, "wsv_365")]]))
    w_ev <- wsv / (wsv + 40.0)
    r140 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w140_365")]]) / pmax(1.0, wsv), 0.16)
    rt19 <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "wt19_365")]]) / pmax(1.0, wsv), 0.08)
    r17x <- ifelse(wsv > 0, as.numeric(df[[paste0(pfx, "w17x_365")]]) / pmax(1.0, wsv), 0.015)
    w180 <- pmax(0.0, as.numeric(df[[paste0(pfx, "w180_365")]]))
    w140 <- pmax(0.0, as.numeric(df[[paste0(pfx, "w140_365")]]))
    conv_180_140 <- (w180 + 5.0 * 0.28) / (w140 + 5.0)
    cbind(
      ev_t19      = w_ev * (rt19 - 0.08),
      ev_17x      = w_ev * (r17x - 0.015),
      ev_r140     = w_ev * (r140 - 0.16),
      ev_180_140  = w_ev * (conv_180_140 - 0.28)
    )
  }
  T1 <- mk("p1_")
  T2 <- mk("p2_")
  p  <- ncol(T1)
  if (is.null(stats_obj)) {
    Tb <- rbind(T1, T2)
    mu_ <- colMeans(Tb, na.rm = TRUE)
    sd_ <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Tb[, j])
      s <- if (sum(ok) > 10L) stats::sd(Tb[ok, j]) else 1.0
      if (!is.finite(s) || s < 1e-6) 1.0 else s
    }, numeric(1L))
    stats_obj <- list(mu_ = mu_, sd_ = sd_, cols = colnames(T1))
  }
  T1[!is.finite(T1)] <- 0.0; T2[!is.finite(T2)] <- 0.0
  T1 <- sweep(sweep(T1, 2L, stats_obj$mu_, "-"), 2L, stats_obj$sd_, "/")
  T2 <- sweep(sweep(T2, 2L, stats_obj$mu_, "-"), 2L, stats_obj$sd_, "/")
  T1[] <- pmax(-4.0, pmin(4.0, T1)); T2[] <- pmax(-4.0, pmin(4.0, T2))
  list(T1 = T1, T2 = T2, stats = stats_obj)
}

.p180_apply_tail_tilt <- function(log_p0, theta, h_vec) {
  th <- pmax(-0.6, pmin(0.6, as.numeric(theta)))
  lp <- log_p0 + outer(th, h_vec)
  rmax <- apply(lp, 1L, max)
  ex <- exp(lp - rmax)
  ex / pmax(1e-15, rowSums(ex))
}

.p180_eval_pmf_joint_ll <- function(pmf, y, lines = c(0.5, 1.5, 2.5, 3.5, 4.5, 5.5), kmax = 30L) {
  n <- length(y)
  idx <- cbind(seq_len(n), pmin(kmax, pmax(0L, as.integer(y))) + 1L)
  cnt <- mean(-log(pmax(1e-9, pmf[idx])))
  ou_s <- 0.0
  for (L in lines) {
    kc <- as.integer(floor(L))
    po <- .p180_clip_p(1.0 - rowSums(pmf[, seq_len(kc + 1L), drop = FALSE]))
    z  <- as.numeric(y > L)
    ou_s <- ou_s + mean(-(z * log(po) + (1.0 - z) * log(1.0 - po)))
  }
  0.5 * cnt + 0.5 * (ou_s / length(lines))
}

.p180_fit_tail_tilt <- function(X, y, log_p0, h_vec, l2, lines = c(0.5, 1.5, 2.5, 3.5, 4.5, 5.5), kmax = 30L) {
  n <- length(y)
  k <- ncol(X)
  y_idx <- cbind(seq_len(n), pmin(kmax, pmax(0L, as.integer(y))) + 1L)
  h_y   <- h_vec[pmin(kmax, pmax(0L, as.integer(y))) + 1L]
  n_lines <- length(lines)
  z_mat <- sapply(lines, function(L) as.numeric(y > L))
  k_cuts <- as.integer(floor(lines))

  eval_fg <- function(par) {
    th <- pmax(-0.6, pmin(0.6, par[1L] + as.vector(X %*% par[-1L])))
    lp <- log_p0 + outer(th, h_vec)
    rmax <- apply(lp, 1L, max)
    ex <- exp(lp - rmax)
    pmf <- ex / pmax(1e-15, rowSums(ex))

    Eh <- as.vector(pmf %*% h_vec)
    cnt <- mean(-log(pmax(1e-9, pmf[y_idx])))
    d_cnt <- (Eh - h_y) / n

    ou_val <- 0.0
    d_ou <- numeric(n)
    for (li in seq_len(n_lines)) {
      cols_over <- (k_cuts[li] + 2L):(kmax + 1L)
      po_raw <- rowSums(pmf[, cols_over, drop = FALSE])
      po <- .p180_clip_p(po_raw)
      zv <- z_mat[, li]
      ou_val <- ou_val + mean(-(zv * log(po) + (1.0 - zv) * log(1.0 - po)))
      Eh_over <- as.vector(pmf[, cols_over, drop = FALSE] %*% h_vec[cols_over])
      dpo_dth <- Eh_over - po_raw * Eh
      d_ou <- d_ou + ((po - zv) / (po * (1.0 - po))) * dpo_dth
    }
    ou_val <- ou_val / n_lines
    d_ou   <- d_ou / (n * n_lines)

    val <- 0.5 * cnt + 0.5 * ou_val + (0.5 * l2 / n) * sum(par[-1L]^2) + (0.5 * l2 * 0.25 / n) * par[1L]^2
    g_th <- 0.5 * d_cnt + 0.5 * d_ou
    grad <- c(sum(g_th) + (l2 * 0.25 / n) * par[1L], as.vector(crossprod(X, g_th)) + (l2 / n) * par[-1L])
    list(val = val, grad = grad)
  }

  cache_e <- new.env(parent = emptyenv())
  fn <- function(par) {
    res <- eval_fg(par)
    cache_e$par <- par; cache_e$grad <- res$grad
    res$val
  }
  gr <- function(par) {
    if (!is.null(cache_e$par) && isTRUE(all.equal(par, cache_e$par, tolerance = 0))) return(cache_e$grad)
    eval_fg(par)$grad
  }
  opt <- stats::optim(rep(0.0, k + 1L), fn, gr, method = "BFGS", control = list(maxit = 60L))
  list(b0 = opt$par[1L], w = opt$par[-1L])
}

fit_candidate <- function(train_df) {
  core <- .p180_fit_m37c_core(train_df)
  tm <- .p180_t19_tail_mats(train_df, NULL)

  y_all  <- c(train_df$n180_1, train_df$n180_2)
  mu_all <- c(core$oof$e_m1, core$oof$e_m2)
  r_all  <- c(core$oof$r_tot, core$oof$r_tot)
  p0_all <- .p180_nb_pmf(mu_all, r_all, kmax = KMAX_PMF)
  p0_all[p0_all < 1e-15] <- 1e-15
  lp0    <- log(p0_all)
  X_all  <- rbind(tm$T1, tm$T2)
  fid    <- c(core$oof$fold_id, core$oof$fold_id)
  base_cv <- .p180_eval_pmf_joint_ll(p0_all, y_all, lines = OU_LINES, kmax = KMAX_PMF)

  best_cv <- Inf; best_k0 <- 3L; best_l2t <- 5000.0
  for (k0 in c(2L, 3L)) {
    h_vec <- pmax(0.0, (0:KMAX_PMF) - k0)
    for (l2t in c(20.0, 100.0, 500.0, 2500.0, 15000.0)) {
      pmf_oof <- matrix(0.0, nrow = length(y_all), ncol = KMAX_PMF + 1L)
      for (f in 1:4) {
        va <- which(fid == f); tr <- which(fid != f)
        mf <- .p180_fit_tail_tilt(X_all[tr, , drop = FALSE], y_all[tr], lp0[tr, , drop = FALSE],
                                  h_vec, l2 = l2t, lines = OU_LINES, kmax = KMAX_PMF)
        th_v <- mf$b0 + as.vector(X_all[va, , drop = FALSE] %*% mf$w)
        pmf_oof[va, ] <- .p180_apply_tail_tilt(lp0[va, , drop = FALSE], th_v, h_vec)
      }
      cv_ll <- .p180_eval_pmf_joint_ll(pmf_oof, y_all, lines = OU_LINES, kmax = KMAX_PMF)
      if (cv_ll < best_cv) { best_cv <- cv_ll; best_k0 <- k0; best_l2t <- l2t }
    }
  }
  h_best <- pmax(0.0, (0:KMAX_PMF) - best_k0)
  m_tail <- .p180_fit_tail_tilt(X_all, y_all, lp0, h_best, l2 = best_l2t, lines = OU_LINES, kmax = KMAX_PMF)
  cat(sprintf("  [H5 OOF CV] best_k0=%d best_l2t=%.1f cv_ll=%.6f (base_cv=%.6f, d=%+.6f) | b0=%+.4f w=(%s)\n",
              best_k0, best_l2t, best_cv, base_cv, best_cv - base_cv, m_tail$b0,
              paste(sprintf("%s=%+.4f", tm$stats$cols, m_tail$w), collapse = " ")))

  list(
    name = "h5_t19_cover_shot_tail_truncation",
    core = core,
    tm_stats = tm$stats,
    k0 = best_k0,
    h_vec = h_best,
    m_tail = m_tail,
    best_l2t = best_l2t
  )
}

predict_candidate <- function(model, test_x) {
  pr <- .p180_predict_m37c_means(model$core, test_x)
  tm <- .p180_t19_tail_mats(test_x, model$tm_stats)
  p1_0 <- .p180_nb_pmf(pr$e_m1, pr$r_tot, kmax = KMAX_PMF); p1_0[p1_0 < 1e-15] <- 1e-15
  p2_0 <- .p180_nb_pmf(pr$e_m2, pr$r_tot, kmax = KMAX_PMF); p2_0[p2_0 < 1e-15] <- 1e-15
  lp1 <- log(p1_0)
  lp2 <- log(p2_0)
  th1 <- model$m_tail$b0 + as.vector(tm$T1 %*% model$m_tail$w)
  th2 <- model$m_tail$b0 + as.vector(tm$T2 %*% model$m_tail$w)
  pmf1 <- .p180_apply_tail_tilt(lp1, th1, model$h_vec)
  pmf2 <- .p180_apply_tail_tilt(lp2, th2, model$h_vec)
  ks <- 0:KMAX_PMF
  list(
    pred = data.table::data.table(
      match_id  = as.character(test_x$match_id),
      exp_180_1 = as.vector(pmf1 %*% ks),
      exp_180_2 = as.vector(pmf2 %*% ks)
    ),
    pmf_1 = pmf1,
    pmf_2 = pmf2
  )
}
