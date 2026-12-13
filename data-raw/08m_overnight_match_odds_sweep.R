# ==============================================================================
# 08m_overnight_match_odds_sweep.R
# Strictly Zero-Leakage Match Odds Alpha Sweep (Betfair Close & Open)
#
# Protocol:
#   - Fit pool: causal TV/Euro/Set non-Betfair match outcomes strictly <= 2024-12-31
#   - TUNE evaluation: 2024 Betfair Match Odds (n=269 Close / n=264 Open)
#   - UNTOUCHED HOLDOUT (ONE-SHOT): 2025-2026 Betfair Match Odds (n=994 Close / n=988 Open)
#     using strictly locked <= 2024 weights (ZERO peeking, ZERO Betfair odds in fitting!)
#   - Features tested:
#       M1a: stage_split_eb (unconditional, existing PR#28/29 form)
#       M1b: stage_split_eb * is_tv_stage (interacted with TV/Euro stage flag)
#       M2a: finishing_cva (opponent/curve-adjusted PBP checkout value added)
#       M2b: co_pct_skill (strictly causal EB PBP checkout %)
#       M3a: n_matches_3d (matches played in last 3 calendar days [d-3, d-1])
#       M3b: sched_fatigue (b2b <=2d + prior same-tournament days)
#       Incremental tests ON TOP OF M1b (stage_split_eb * is_tv_stage)
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(cli)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")
HOLDOUT_START <- as.Date("2025-01-01")

cli_h1("1. Loading strict WF baseline predictions, causal TV pool, and match/PBP histories")
wf_base <- read_parquet(file.path(out_dir, "strict_wf_match_preds.parquet"))
tr_pool <- read_parquet(file.path(out_dir, "expA_causal_tv_pool.parquet"))
daily_r <- read_parquet(file.path(out_dir, "v6_daily_2024_2026.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))

for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    ex <- read_parquet(fp) |>
      transmute(
        match_id = as.character(match_id), source = "mastercaller", tournament = as.character(tournament),
        year = as.integer(year), tier = as.character(tier), round = as.character(round),
        match_date = as.Date(match_date),
        p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
        p1_score = as.integer(p1_score), p1_avg = as.numeric(p1_avg),
        p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
        p2_score = as.integer(p2_score), p2_avg = as.numeric(p2_avg),
        is_sets = as.logical(is_sets)
      ) |>
      filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)
    all_m <- bind_rows(all_m, ex)
  }
}
all_m <- all_m |>
  mutate(
    .src_pri = if_else(source == "mastercaller", 1L, 2L),
    .pair_lo = pmin(p1_key, p2_key), .pair_hi = pmax(p1_key, p2_key),
    .sc_hi   = pmax(p1_score, p2_score), .sc_lo = pmin(p1_score, p2_score)
  ) |>
  arrange(match_date, .src_pri, match_id) |>
  distinct(match_id, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, tournament, .keep_all = TRUE) |>
  select(-.src_pri, -.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
  arrange(match_date, match_id)

cli_alert_success("Loaded {nrow(wf_base)} Betfair WF matches (Tune <=2024: {sum(wf_base$match_date < HOLDOUT_START)}, Holdout 2025-26: {sum(wf_base$match_date >= HOLDOUT_START)}) | Pool <=2024: {sum(tr_pool$match_date < HOLDOUT_START)}")

# ------------------------------------------------------------------------------
# 2. Compute strictly causal (< match_date) features for test_df & tr_pool
# ------------------------------------------------------------------------------
cli_h1("2. Computing strictly causal (< match_date) features including co_pct_skill & is_tv_stage interaction")

dido_slugs <- DARTS_DEFAULTS$dido_tournaments
dido_off   <- DARTS_DEFAULTS$dido_avg_offset

m_dt <- as.data.table(all_m)
m_dt[, is_dido := tournament %in% dido_slugs]
m_dt[, a1_adj := fifelse(is.finite(p1_avg) & p1_avg >= 45 & p1_avg <= 135,
                         p1_avg + fifelse(is_dido, dido_off, 0), NA_real_)]
m_dt[, a2_adj := fifelse(is.finite(p2_avg) & p2_avg >= 45 & p2_avg <= 135,
                         p2_avg + fifelse(is_dido, dido_off, 0), NA_real_)]
m_dt[, tot_u := as.numeric(p1_score + p2_score)]
m_dt[, approx_legs := fifelse(is_sets, tot_u * 4.0, tot_u)]

long_dt <- rbind(
  m_dt[, .(match_id, match_date, tournament, year, tier, is_sets, is_dido,
           player_key = p1_key, avg_adj = a1_adj, opp_avg_adj = a2_adj, approx_legs)],
  m_dt[, .(match_id, match_date, tournament, year, tier, is_sets, is_dido,
           player_key = p2_key, avg_adj = a2_adj, opp_avg_adj = a1_adj, approx_legs)]
)[!is.na(player_key) & nzchar(player_key)]
long_dt[, `:=`(
  is_stage = tier %in% c("major_tv", "euro_tour"),
  avg_clean = avg_adj - 0.155 * (fcoalesce(opp_avg_adj, 88.0) - 90.0) - fifelse(tier == "players_championship", 0.50, 0.0)
)]
setkey(long_dt, player_key, match_date)

pbp_dt <- as.data.table(pbp_m)[!is.na(match_date) & !is.na(player_key)]
setkey(pbp_dt, player_key, match_date)

compute_causal_feats <- function(target_df) {
  n <- nrow(target_df)
  md_v  <- as.Date(target_df$match_date)
  trn_v <- as.character(target_df$tournament)
  yr_v  <- as.integer(target_df$year)
  k1_v  <- as.character(target_df$k_lo)
  k2_v  <- as.character(target_df$k_hi)

  need_keys <- unique(c(k1_v, k2_v))
  l_map <- split(long_dt[player_key %chin% need_keys], by = "player_key", keep.by = FALSE)
  p_map <- split(pbp_dt[player_key %chin% need_keys], by = "player_key", keep.by = FALSE)

  calc_p <- function(pk, d, trn, yr) {
    h <- l_map[[pk]]
    stage_split <- 0.0; b2b2 <- 0.0; load3d <- 0.0; pt_days <- 0.0
    max_d <- -Inf
    if (!is.null(h) && nrow(h) > 0L) {
      idx <- which(h$match_date < d)
      if (length(idx) > 0L) {
        hh <- h[idx]
        max_d <- as.numeric(max(hh$match_date))
        days_ago <- as.numeric(d - hh$match_date)
        tw <- 0.50 * 0.5^(days_ago / 60.0) + 0.50 * 0.5^(days_ago / 300.0)
        ew <- tw * hh$approx_legs
        ok_a <- is.finite(hh$avg_clean)
        ok_s <- ok_a & hh$is_stage
        ok_f <- ok_a & !hh$is_stage
        ws <- sum(ew[ok_s]); wf <- sum(ew[ok_f])
        if (ws >= 15 && wf >= 15) {
          mu_s <- sum(ew[ok_s] * hh$avg_clean[ok_s]) / ws
          mu_f <- sum(ew[ok_f] * hh$avg_clean[ok_f]) / wf
          w_harm <- (ws * wf) / (ws + wf)
          stage_split <- max(-4.0, min(4.0, (w_harm / (w_harm + 120.0)) * (mu_s - mu_f)))
        }
        b2b2 <- as.numeric(any(days_ago <= 2.0))
        load3d <- as.numeric(sum(days_ago <= 3.0))
        same_t <- (hh$tournament == trn) & (hh$year == yr) & (days_ago <= 14.0)
        pt_days <- min(4.0, as.numeric(length(unique(hh$match_date[same_t]))))
      }
    }

    cva <- 0.0; co_pct <- 0.37
    hp <- p_map[[pk]]
    if (!is.null(hp) && nrow(hp) > 0L) {
      ip <- which(hp$match_date < d)
      if (length(ip) > 0L) {
        hpp <- hp[ip]
        max_d <- max(max_d, as.numeric(max(hpp$match_date)))
        dp <- as.numeric(d - hpp$match_date)
        twp <- 0.5^(dp / 180.0)
        w_att <- sum(twp * hpp$co_attempts, na.rm = TRUE)
        w_hit <- sum(twp * hpp$co_hits, na.rm = TRUE)
        w_exp <- sum(twp * hpp$exp_co_hits, na.rm = TRUE)
        if (w_att > 0) {
          cva    <- (w_hit - w_exp) / (w_att + 100.0)
          co_pct <- (w_hit + 100.0 * 0.37) / (w_att + 100.0)
        }
      }
    }
    c(stage_split = stage_split, cva = cva, co_pct = co_pct,
      load3d = load3d, b2b2 = b2b2, pt_days = pt_days, max_d = max_d)
  }

  out <- matrix(0.0, nrow = n, ncol = 6L)
  colnames(out) <- c("d_stage_split", "d_cva_strict", "d_co_pct", "d_load3d", "d_b2b2", "d_pt_days")
  max_leak <- -Inf
  for (i in seq_len(n)) {
    f1 <- calc_p(k1_v[i], md_v[i], trn_v[i], yr_v[i])
    f2 <- calc_p(k2_v[i], md_v[i], trn_v[i], yr_v[i])
    if (is.finite(f1["max_d"])) max_leak <- max(max_leak, f1["max_d"] - as.numeric(md_v[i]))
    if (is.finite(f2["max_d"])) max_leak <- max(max_leak, f2["max_d"] - as.numeric(md_v[i]))
    out[i, ] <- f1[1:6] - f2[1:6]
  }
  stopifnot(max_leak <= -1.0)
  as_tibble(out)
}

test_df <- wf_base |>
  mutate(
    logit_base = qlogis(pmin(1 - 1e-6, pmax(1e-6, p_model_lo))),
    is_tv_stage = as.numeric(tier %in% c("major_tv", "euro_tour"))
  )
te_f <- compute_causal_feats(test_df)
test_df <- bind_cols(test_df, te_f) |>
  mutate(d_stage_tv = d_stage_split * is_tv_stage)

# Also compute strictly causal d_co_pct and d_cva_strict on tr_pool (reusing tr_pool's logit_base!)
tr_pool_aug <- tr_pool |>
  select(match_id, match_date, tournament, year, tier, is_sets, k_lo, k_hi, y_lo, p_base, logit_base) |>
  mutate(is_tv_stage = as.numeric(tier %in% c("major_tv", "euro_tour")))
tr_f <- compute_causal_feats(tr_pool_aug)
tr_pool_aug <- bind_cols(tr_pool_aug, tr_f) |>
  mutate(d_stage_tv = d_stage_split * is_tv_stage)

cli_alert_success("Strictly causal features verified (max_leak <= -1 day) on test_df ({nrow(test_df)}) and tr_pool ({nrow(tr_pool_aug)})")

# ------------------------------------------------------------------------------
# 3. Ridge Offset Logistic Fit (STRICTLY <= 2024-12-31, ZERO Betfair odds!)
# ------------------------------------------------------------------------------
fit_offset_ridge <- function(df_tr, cols, l2 = 25.0) {
  if (length(cols) == 0L) return(numeric(0))
  X <- as.matrix(df_tr[, cols, drop = FALSE])
  X[!is.finite(X)] <- 0.0
  off <- df_tr$logit_base
  y   <- df_tr$y_lo
  sds <- apply(X, 2, sd)
  sds[!is.finite(sds) | sds < 1e-6] <- 1.0
  Xs  <- sweep(X, 2, sds, "/")
  obj <- function(b) {
    eta <- off + as.numeric(Xs %*% b)
    p <- pmin(1 - 1e-6, pmax(1e-6, plogis(eta)))
    -sum(y * log(p) + (1 - y) * log(1 - p)) + 0.5 * l2 * sum(b^2)
  }
  gr <- function(b) {
    eta <- off + as.numeric(Xs %*% b)
    p <- plogis(eta)
    as.numeric(crossprod(Xs, p - y)) + l2 * b
  }
  opt <- optim(rep(0, ncol(X)), obj, gr, method = "BFGS")
  b_out <- opt$par / sds
  names(b_out) <- cols
  b_out
}

predict_offset <- function(df_te, cols, beta) {
  if (length(cols) == 0L) return(df_te$p_model_lo)
  X <- as.matrix(df_te[, cols, drop = FALSE])
  X[!is.finite(X)] <- 0.0
  shift <- pmax(-0.8, pmin(0.8, as.numeric(X %*% beta)))
  plogis(df_te$logit_base + shift)
}

tr_tune <- tr_pool_aug |> filter(match_date < HOLDOUT_START)
stopifnot(max(tr_tune$match_date) <= as.Date("2024-12-31"))

specs <- list(
  "0. Baseline (08g Strict WF)"             = character(0),
  "1a. stage_split_eb (unconditional)"      = c("d_stage_split"),
  "1b. stage_split_eb * is_tv_stage"        = c("d_stage_tv"),
  "2a. finishing_cva (curve-adj PBP)"       = c("d_cva_strict"),
  "2b. co_pct_skill (EB PBP CO%)"           = c("d_co_pct"),
  "3a. n_matches_3d (load last 3d)"         = c("d_load3d"),
  "3b. sched_fatigue (b2b2 + pt_days)"      = c("d_b2b2", "d_pt_days"),
  "4a. stage_tv + finishing_cva"            = c("d_stage_tv", "d_cva_strict"),
  "4b. stage_tv + co_pct_skill"             = c("d_stage_tv", "d_co_pct"),
  "4c. stage_tv + n_matches_3d"             = c("d_stage_tv", "d_load3d"),
  "4d. stage_tv + sched_fatigue"            = c("d_stage_tv", "d_b2b2", "d_pt_days"),
  "4e. ALL (stage_tv + cva + load3d)"       = c("d_stage_tv", "d_cva_strict", "d_load3d")
)

cat("\n=== TUNE <=2024 Non-Betfair Pool (n =", nrow(tr_tune), ") GLM Diagnostics & Locked Ridge(25) Weights ===\n")
locked_betas <- list()
for (nm in names(specs)) {
  cols <- specs[[nm]]
  beta <- fit_offset_ridge(tr_tune, cols, l2 = 25.0)
  locked_betas[[nm]] <- beta
  if (length(cols) > 0L) {
    fml <- as.formula(paste("y_lo ~ 0 + offset(logit_base) +", paste(cols, collapse = " + ")))
    fit <- glm(fml, data = tr_tune, family = binomial())
    sm  <- summary(fit)$coefficients
    cat(sprintf("  %-36s | MLE: %s | Ridge(25): %s\n",
                nm,
                paste(sprintf("%s=%+.4f(z=%+.2f,p=%.3f)", rownames(sm), sm[,1], sm[,3], sm[,4]), collapse="; "),
                paste(sprintf("%s=%+.4f", names(beta), beta), collapse="; ")))
  }
}

# ------------------------------------------------------------------------------
# 4. Evaluation Helpers (Close & Open, Paired Bootstrap 95% CI, Cap <= $8 ROI)
# ------------------------------------------------------------------------------
ll_i <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}

boot_paired <- function(x, n_boot = 2000L, seed = 20261213L) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < 2L) return(list(est = mean(x), lo = NA_real_, hi = NA_real_, p_val = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  bm  <- colMeans(matrix(x[idx], nrow = n, ncol = n_boot))
  qs  <- quantile(bm, c(0.025, 0.975), names = FALSE)
  p2  <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  list(est = mean(x), lo = qs[1], hi = qs[2], p_val = min(1.0, max(1 / n_boot, p2)))
}

eval_mkt <- function(df, p_new, p_ref_base, label, split_name, mkt_type = c("close", "open")) {
  mkt_type <- match.arg(mkt_type)
  if (mkt_type == "open") {
    ok <- !is.na(df$p_mkt_open_lo) & is.finite(df$p_mkt_open_lo)
    df <- df[ok, , drop = FALSE]
    p_new <- p_new[ok]
    p_ref_base <- p_ref_base[ok]
  }
  y   <- df$y_lo
  pm  <- pmin(1 - 1e-6, pmax(1e-6, p_new))
  pb  <- pmin(1 - 1e-6, pmax(1e-6, p_ref_base))
  pk  <- if (mkt_type == "close") df$p_mkt_close_lo else df$p_mkt_open_lo
  olo <- if (mkt_type == "close") df$bf_close_ltp_lo else df$bf_open_ltp_lo
  ohi <- if (mkt_type == "close") df$bf_close_ltp_hi else df$bf_open_ltp_hi

  llm <- ll_i(y, pm); llk <- ll_i(y, pk); llb <- ll_i(y, pb)
  b_mkt  <- boot_paired(llm - llk)
  b_base <- boot_paired(llm - llb)

  ba <- (pm - pk) > 0.03 & !is.na(olo) & olo > 1.01 & olo <= 8.0
  bb <- (pk - pm) > 0.03 & !is.na(ohi) & ohi > 1.01 & ohi <= 8.0
  pnl <- c(ifelse(y[ba] == 1L, (olo[ba] - 1) * 0.98, -1),
           ifelse(y[bb] == 0L, (ohi[bb] - 1) * 0.98, -1))
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  tibble::tibble(
    Split = split_name, Mkt = toupper(mkt_type), Model = label, n = nrow(df),
    mod_ll = mean(llm), mkt_ll = mean(llk),
    dll_mkt = b_mkt$est, ci_lo = b_mkt$lo, ci_hi = b_mkt$hi, p_mkt = b_mkt$p_val,
    dll_base = b_base$est, b_lo = b_base$lo, b_hi = b_base$hi, p_base = b_base$p_val,
    bets8 = length(pnl), roi8 = roi8
  )
}

te_tune <- test_df |> filter(match_date < HOLDOUT_START)
te_hold <- test_df |> filter(match_date >= HOLDOUT_START)

# Evaluate TUNE (<=2024) and ONE-SHOT UNTOUCHED HOLDOUT (2025-2026) on BOTH Close and Open
all_rows <- list()
for (mk in c("close", "open")) {
  for (nm in names(specs)) {
    cols <- specs[[nm]]
    p_tu <- predict_offset(te_tune, cols, locked_betas[[nm]])
    p_ho <- predict_offset(te_hold, cols, locked_betas[[nm]])
    all_rows[[length(all_rows) + 1L]] <- eval_mkt(te_tune, p_tu, te_tune$p_model_lo, nm, "TUNE (<=2024)", mk)
    all_rows[[length(all_rows) + 1L]] <- eval_mkt(te_hold, p_ho, te_hold$p_model_lo, nm, "HOLDOUT (2025-26, LOCKED)", mk)
  }
}

# Also compute incremental dLL vs Production M1b (stage_split_eb * is_tv_stage) on Holdout 2025-26!
p_hold_stage <- predict_offset(te_hold, specs[["1b. stage_split_eb * is_tv_stage"]], locked_betas[["1b. stage_split_eb * is_tv_stage"]])
inc_rows <- list()
for (mk in c("close", "open")) {
  for (nm in c("1b. stage_split_eb * is_tv_stage", "4a. stage_tv + finishing_cva",
               "4b. stage_tv + co_pct_skill", "4c. stage_tv + n_matches_3d",
               "4d. stage_tv + sched_fatigue", "4e. ALL (stage_tv + cva + load3d)")) {
    p_ho <- predict_offset(te_hold, specs[[nm]], locked_betas[[nm]])
    inc_rows[[length(inc_rows) + 1L]] <- eval_mkt(te_hold, p_ho, p_hold_stage, nm, "HOLDOUT INC vs STAGE_TV", mk)
  }
}

res_df <- bind_rows(all_rows, inc_rows)

fmt_m <- function(tb) {
  tb |> transmute(
    Model, n,
    ModLL = sprintf("%.5f", mod_ll),
    MktLL = sprintf("%.5f", mkt_ll),
    dMkt  = sprintf("%+.5f", dll_mkt),
    CI_Mkt = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
    pMkt  = sprintf("%.3f", p_mkt),
    dBase = sprintf("%+.5f", dll_base),
    pBase = sprintf("%.3f", p_base),
    B8    = bets8,
    ROI8  = sprintf("%+.1f%%", roi8)
  )
}

for (sp in c("TUNE (<=2024)", "HOLDOUT (2025-26, LOCKED)", "HOLDOUT INC vs STAGE_TV")) {
  for (mk in c("CLOSE", "OPEN")) {
    cat(sprintf("\n==================== MATCH ODDS | %s | BETFAIR %s ====================\n", sp, mk))
    print(as.data.frame(fmt_m(res_df |> filter(Split == sp, Mkt == mk))), row.names = FALSE, right = FALSE)
  }
}

write_parquet(res_df, file.path(out_dir, "overnight_match_odds_sweep.parquet"))
cli_alert_success("Saved -> data-raw/output/overnight_match_odds_sweep.parquet")
