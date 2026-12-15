#!/usr/bin/env Rscript
# ==============================================================================
# scripts/autoresearch/eval_oos.R
# Locked, zero-leakage out-of-sample evaluation harness for `darts`.
#
# Protocol:
#   - Training window (strictly pre-holdout): match_date < 2025-01-01
#     * Quarterly causal rating snapshots (2022-Q1..2024-Q4, as_of_date = cut - 1)
#     * Leg GLM (fit_leg_model) fitted strictly on < 2025-01-01 PBP legs
#     * eta_scale, match_form_sd, match_form_sd_sets calibrated strictly on
#       < 2025-01-01 non-Betfair TV/Euro/Set match outcomes (ZERO Betfair odds!)
#   - Locked holdout window: 2025-01-01 .. 2026-12-31 Betfair Closing MATCH_ODDS
#     * Monthly causal rating snapshots (as_of_date = month_start - 1) recomputed
#       live from current R/ source code (zero stale precomputed rating caches)
#     * Hard leakage assertions on every training and test slice
#   - Metrics:
#     * Primary: log_loss on locked holdout Betfair Closing MATCH_ODDS
#     * Secondary: brier, delta_ll_vs_market (Close & Open), paired bootstrap
#       p-value vs locked baseline_v0 (2,000 resamples, fixed seed)
#     * Acceptance gate: gate_pass = TRUE iff delta_ll_vs_baseline < 0 AND
#       bootstrap_p_value < 0.05 AND log_loss < best_kept_ll - 1e-9 AND
#       leakage_pass == TRUE
#
# Usage:
#   Rscript scripts/autoresearch/eval_oos.R
#   Rscript scripts/autoresearch/eval_oos.R --log "<hypothesis>"
#   Rscript scripts/autoresearch/eval_oos.R --init-baseline --log "baseline_v0"
# ==============================================================================

t_start_all <- proc.time()[[3]]

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(parallel)
  library(jsonlite)
})

# ---- CLI parsing -------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
log_hypothesis <- NULL
init_baseline  <- FALSE
update_baseline <- FALSE
quiet_mode     <- FALSE

i <- 1L
while (i <= length(args)) {
  a <- args[[i]]
  if (a == "--log" && i < length(args)) {
    log_hypothesis <- args[[i + 1L]]
    i <- i + 2L
  } else if (grepl("^--log=", a)) {
    log_hypothesis <- sub("^--log=", "", a)
    i <- i + 1L
  } else if (a == "--init-baseline") {
    init_baseline <- TRUE
    i <- i + 1L
  } else if (a == "--update-baseline") {
    update_baseline <- TRUE
    i <- i + 1L
  } else if (a == "--quiet") {
    quiet_mode <- TRUE
    i <- i + 1L
  } else {
    i <- i + 1L
  }
}

pkg_root <- if (file.exists("DESCRIPTION")) normalizePath(".", winslash = "/") else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

cache_dir  <- file.path(pkg_root, "data-raw/cache")
out_dir    <- file.path(pkg_root, "data-raw/output")
ar_dir     <- file.path(pkg_root, "scripts/autoresearch")
tsv_path   <- file.path(ar_dir, "experiments.tsv")
base_path  <- file.path(cache_dir, "autoresearch_baseline_preds.parquet")

HOLDOUT_START <- as.Date("2025-01-01")
HOLDOUT_END   <- as.Date("2026-12-31")
BOOT_REPS     <- 2000L
BOOT_SEED     <- 20261215L

say <- function(...) {
  if (!quiet_mode) cat(sprintf(...), "\n", sep = "")
}

git_sha <- tryCatch(
  trimws(system2("git", c("-C", pkg_root, "rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE)[1L]),
  error = function(e) "unknown"
)
if (length(git_sha) == 0L || is.na(git_sha) || !nzchar(git_sha)) git_sha <- "unknown"

# ---- 1. Load & deduplicate local match archive, PBP, and Betfair Closing -----
bf_raw  <- read_parquet(file.path(cache_dir, "betfair_historic_closing.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
legs_df <- read_parquet(file.path(cache_dir, "dc_pbp_legs.parquet"))

for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    ex <- read_parquet(fp) |>
      transmute(
        match_id = as.character(match_id),
        source = "mastercaller",
        tournament = as.character(tournament),
        year = as.integer(year),
        tier = as.character(tier),
        round = as.character(round),
        match_date = as.Date(match_date),
        p1_name = normalize_player_name(p1_name),
        p1_key = make_player_key(p1_name),
        p1_score = as.integer(p1_score),
        p1_avg = as.numeric(p1_avg),
        p2_name = normalize_player_name(p2_name),
        p2_key = make_player_key(p2_name),
        p2_score = as.integer(p2_score),
        p2_avg = as.numeric(p2_avg),
        is_sets = as.logical(is_sets)
      ) |>
      filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)
    all_m <- bind_rows(all_m, ex)
  }
}

all_m <- all_m |>
  mutate(
    match_date = as.Date(match_date),
    .src_pri = if_else(source == "mastercaller", 1L, 2L),
    .pair_lo = pmin(p1_key, p2_key),
    .pair_hi = pmax(p1_key, p2_key),
    .sc_hi   = pmax(p1_score, p2_score),
    .sc_lo   = pmin(p1_score, p2_score)
  ) |>
  arrange(match_date, .src_pri, match_id) |>
  distinct(match_id, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, tournament, .keep_all = TRUE) |>
  select(-.src_pri, -.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
  arrange(match_date, match_id)

# Locked 2025-2026 Betfair Closing MATCH_ODDS holdout
bf_mo <- bf_raw |>
  filter(market_type == "MATCH_ODDS", !is.na(closing_fair_p), !is.na(won), !is.na(match_date)) |>
  filter(market_overround >= 0.90, market_overround <= 1.15) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(as.Date(match_date)),
    event_name = first(event_name),
    k_lo = first(player_key),
    k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_ltp_lo = first(closing_ltp),
    bf_ltp_hi = last(closing_ltp),
    bf_open_lo = first(open_ltp),
    bf_open_hi = last(open_ltp),
    bf_won_lo = first(as.integer(won)),
    min_updates = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(
    pair_key = paste(k_lo, k_hi, sep = " || "),
    open_ok = !is.na(bf_open_lo) & !is.na(bf_open_hi) & bf_open_lo > 1.01 & bf_open_hi > 1.01,
    open_or = if_else(open_ok, 1 / bf_open_lo + 1 / bf_open_hi, NA_real_),
    bf_open_p_lo = if_else(open_ok & open_or >= 0.90 & open_or <= 1.15, (1 / bf_open_lo) / open_or, NA_real_)
  ) |>
  filter(bf_date >= HOLDOUT_START, bf_date <= HOLDOUT_END)

m_ho <- all_m |>
  filter(match_date >= HOLDOUT_START, match_date <= HOLDOUT_END, p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key),
    k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    first_to = pmax(3L, as.integer(pmax(p1_score, p2_score)))
  )

holdout <- m_ho |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, m_won_lo == bf_won_lo) |>
  arrange(date_diff, desc(min_updates)) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  arrange(match_date, match_id) |>
  mutate(
    month_cut = as.Date(format(match_date, "%Y-%m-01")),
    is_wc = grepl("world-championship", tournament, ignore.case = TRUE),
    is_et = tier == "euro_tour"
  )

# ---- 2. Build causal training (<2025) & holdout (2025-26) rating snapshots ---
# Training uses quarterly cutoffs 2022-Q1..2024-Q4; holdout uses monthly cutoffs
# 2025-01..2026-11. Every slice uses strictly as_of_date = cut_start - 1.
train_cuts <- seq(as.Date("2022-01-01"), as.Date("2024-10-01"), by = "3 months")
test_cuts  <- sort(unique(holdout$month_cut))

legs_clean <- legs_df |>
  filter(!is.na(starting_side), !is.na(winner_side)) |>
  select(match_id, starting_side, winner_side)

all_m_train <- all_m |> filter(match_date < HOLDOUT_START)
pbp_m_train <- pbp_m |> filter(as.Date(match_date) < HOLDOUT_START)

# Leakage guard #1: training archives strictly < HOLDOUT_START
leakage_pass <- TRUE
if (max(all_m_train$match_date, na.rm = TRUE) >= HOLDOUT_START) leakage_pass <- FALSE
if (max(as.Date(pbp_m_train$match_date), na.rm = TRUE) >= HOLDOUT_START) leakage_pass <- FALSE
if (min(holdout$match_date, na.rm = TRUE) < HOLDOUT_START) leakage_pass <- FALSE
stopifnot(leakage_pass)

eval_train_cut <- function(idx, cuts, all_m_tr, pbp_m_tr, legs_in) {
  d_cut <- cuts[idx]
  d_end <- if (idx < length(cuts)) cuts[idx + 1L] else as.Date("2025-01-01")
  m_sub <- all_m_tr |> filter(match_date >= d_cut, match_date < d_end, p1_score != p2_score)
  if (nrow(m_sub) == 0L) return(list(matches = NULL, legs = NULL, max_asof = d_cut - 1L, min_m = NA))

  asof <- d_cut - 1L
  rat <- estimate_player_ratings(
    all_m_tr, match_pbp = pbp_m_tr,
    as_of_date = asof,
    include_elo = FALSE
  )

  m_j <- m_sub |>
    left_join(rat |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta,
                            cva1 = finishing_cva, stg1 = stage_delta, sd1 = rating_sd, n1 = n_matches),
              by = "p1_key") |>
    left_join(rat |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta,
                            cva2 = finishing_cva, stg2 = stage_delta, sd2 = rating_sd, n2 = n_matches),
              by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L)

  if (nrow(m_j) == 0L) return(list(matches = NULL, legs = NULL, max_asof = asof, min_m = min(m_sub$match_date)))

  m_tv <- m_j |>
    filter(tier %in% c("major_tv", "euro_tour") | is_sets) |>
    transmute(
      match_id, match_date, tier, is_sets,
      first_to = pmax(3L, as.integer(pmax(p1_score, p2_score))),
      y_p1 = as.integer(p1_score > p2_score),
      avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, sd1, sd2
    )

  lg_j <- legs_in |>
    inner_join(m_j |> select(match_id, match_date, avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2),
               by = "match_id") |>
    transmute(
      match_date,
      starter_won = as.integer(starting_side == winner_side),
      d_avg = if_else(starting_side == "home", avg1 - avg2, avg2 - avg1),
      d_bt  = if_else(starting_side == "home", bt1 - bt2, bt2 - bt1),
      d_cva = if_else(starting_side == "home", cva1 - cva2, cva2 - cva1),
      d_stage = if_else(starting_side == "home", stg1 - stg2, stg2 - stg1)
    )

  list(matches = m_tv, legs = lg_j, max_asof = asof, min_m = min(m_j$match_date))
}

eval_test_cut <- function(d_cut, all_m_in, pbp_m_in, keys_by_cut) {
  asof <- d_cut - 1L
  keys_needed <- keys_by_cut[[as.character(d_cut)]]
  rat <- estimate_player_ratings(
    all_m_in, match_pbp = pbp_m_in,
    as_of_date = asof,
    include_elo = FALSE
  )
  rat |>
    filter(player_key %in% keys_needed) |>
    transmute(
      month_cut = d_cut,
      as_of_date = asof,
      player_key,
      avg_skill, bt_theta, finishing_cva, stage_delta, rating_sd, n_matches
    )
}

keys_by_cut <- lapply(split(holdout, as.character(holdout$month_cut)), function(df) {
  unique(c(df$k_lo, df$k_hi))
})

n_phys <- parallel::detectCores(logical = FALSE)
if (is.na(n_phys) || n_phys < 1L) n_phys <- 2L
n_cores <- max(1L, min(6L, n_phys - 1L))

say("[darts autoresearch] Running causal snapshots (%d train Q + %d holdout M) on %d workers...",
    length(train_cuts), length(test_cuts), n_cores)

if (n_cores > 1L) {
  cl <- parallel::makeCluster(n_cores)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  parallel::clusterExport(
    cl,
    c("pkg_root", "train_cuts", "all_m_train", "pbp_m_train", "legs_clean", "eval_train_cut",
      "all_m", "pbp_m", "keys_by_cut", "eval_test_cut"),
    envir = environment()
  )
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({
      library(dplyr)
      library(data.table)
      data.table::setDTthreads(1L)
      devtools::load_all(pkg_root, quiet = TRUE)
    })
  })
  # Combine train + test jobs in a single balanced worker pool
  jobs <- c(
    lapply(seq_along(train_cuts), function(k) list(kind = "tr", val = k)),
    lapply(test_cuts, function(d) list(kind = "te", val = d))
  )
  res_jobs <- parallel::parLapplyLB(cl, rev(jobs), function(job) {
    if (job$kind == "tr") {
      list(kind = "tr", out = eval_train_cut(job$val, train_cuts, all_m_train, pbp_m_train, legs_clean))
    } else {
      list(kind = "te", out = eval_test_cut(job$val, all_m, pbp_m, keys_by_cut))
    }
  })
  parallel::stopCluster(cl)
  on.exit(NULL)
} else {
  res_jobs <- c(
    lapply(seq_along(train_cuts), function(k) list(kind = "tr", out = eval_train_cut(k, train_cuts, all_m_train, pbp_m_train, legs_clean))),
    lapply(test_cuts, function(d) list(kind = "te", out = eval_test_cut(d, all_m, pbp_m, keys_by_cut)))
  )
}

tr_parts <- lapply(Filter(function(x) x$kind == "tr", res_jobs), `[[`, "out")
te_parts <- lapply(Filter(function(x) x$kind == "te", res_jobs), `[[`, "out")

pool_matches <- bind_rows(lapply(tr_parts, `[[`, "matches"))
pool_legs    <- bind_rows(lapply(tr_parts, `[[`, "legs"))
test_rat     <- bind_rows(te_parts)

# Leakage guard #2: verify every causal timestamp ordering
if (nrow(pool_matches) == 0L || max(pool_matches$match_date) >= HOLDOUT_START) leakage_pass <- FALSE
if (nrow(pool_legs) > 0L && max(pool_legs$match_date) >= HOLDOUT_START) leakage_pass <- FALSE
if (any(test_rat$as_of_date >= test_rat$month_cut)) leakage_pass <- FALSE
stopifnot(leakage_pass)

# ---- 3. Fit leg GLM & calibrate eta_scale / match_form_sd strictly < 2025 ----
predict_vec_grouped <- function(is_sets_v, first_to_v, eta_v, fsd_v, p_bull_v, b0) {
  n <- length(eta_v)
  ph <- numeric(n)
  ft_v <- pmax(3L, as.integer(first_to_v))
  tb_v <- is_sets_v & (ft_v >= 4L)
  grp_key <- paste(as.integer(is_sets_v), ft_v, as.integer(tb_v), sep = "_")
  split_idx <- split(seq_len(n), grp_key)
  for (idx in split_idx) {
    i1 <- idx[1L]
    ph[idx] <- prob_match_integrated(
      eta_skill = eta_v[idx],
      b0 = b0,
      match_form_sd = fsd_v[idx],
      format = if (isTRUE(is_sets_v[i1])) "sets" else "legs",
      first_to = ft_v[i1],
      first_to_legs = 3L,
      p_bull_1 = p_bull_v[idx],
      tiebreak_deciding_set = isTRUE(tb_v[i1])
    )
  }
  ph
}

eval_match_ll <- function(df_m, mod, es, msd_legs, msd_sets) {
  ep_sc <- mod$epistemic_scale %||% 0.85
  eta_per_3da <- max(0.08, mod$b_avg + 0.10 * mod$b_bt) * es
  eta_v <- es * (
    mod$b_avg * (df_m$avg1 - df_m$avg2) +
      mod$b_bt * (df_m$bt1 - df_m$bt2) +
      mod$b_cva * (df_m$cva1 - df_m$cva2) +
      mod$b_stage * (df_m$stg1 - df_m$stg2)
  )
  p_bull <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_v)))
  fsd_b <- ifelse(df_m$is_sets, msd_sets, msd_legs)
  fsd_t <- sqrt(fsd_b^2 + (ep_sc * eta_per_3da)^2 * (df_m$sd1^2 + df_m$sd2^2))
  ph <- predict_vec_grouped(df_m$is_sets, df_m$first_to, eta_v, fsd_t, p_bull, mod$b0)
  ph <- pmin(1 - 1e-6, pmax(1e-6, ph))
  -mean(df_m$y_p1 * log(ph) + (1 - df_m$y_p1) * log(1 - ph))
}

lm_fit <- fit_leg_model(
  if (nrow(pool_legs) >= 500L) pool_legs else NULL,
  match_form_sd = 0.0,
  match_form_sd_sets = 0.0,
  epistemic_scale = 0.85
)

sd_grid <- c(0.0, 0.10, 0.15, 0.20, 0.25, 0.30, 0.35, 0.40, 0.45, 0.50, 0.55)
es_grid <- seq(0.68, 1.08, by = 0.04)

tr_legs_tv <- pool_matches |> filter(!is_sets, tier %in% c("major_tv", "euro_tour"))
tr_sets    <- pool_matches |> filter(is_sets)
tr_tv_all  <- pool_matches |> filter(tier %in% c("major_tv", "euro_tour"))

msd_l  <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_legs_tv, lm_fit, 1.0, s, 0.35), numeric(1)))]
msd_s  <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_sets,    lm_fit, 1.0, msd_l, s), numeric(1)))]
es_opt <- es_grid[which.min(vapply(es_grid, function(e) eval_match_ll(tr_tv_all,  lm_fit, e, msd_l, msd_s), numeric(1)))]
msd_l  <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_legs_tv, lm_fit, es_opt, s, msd_s), numeric(1)))]
msd_s  <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_sets,    lm_fit, es_opt, msd_l, s), numeric(1)))]

# ---- 4. Score locked 2025-2026 Betfair Closing holdout -----------------------
te <- holdout |>
  left_join(test_rat |> rename(k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta,
                               cva_lo = finishing_cva, stg_lo = stage_delta,
                               sd_lo = rating_sd, n_lo = n_matches, asof_lo = as_of_date),
            by = c("month_cut", "k_lo")) |>
  left_join(test_rat |> rename(k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta,
                               cva_hi = finishing_cva, stg_hi = stage_delta,
                               sd_hi = rating_sd, n_hi = n_matches, asof_hi = as_of_date),
            by = c("month_cut", "k_hi")) |>
  mutate(
    avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
    bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
    cva_lo = coalesce(cva_lo, 0.0),  cva_hi = coalesce(cva_hi, 0.0),
    stg_lo = coalesce(stg_lo, 0.0),  stg_hi = coalesce(stg_hi, 0.0),
    sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
  )

# Leakage guard #3: verify rating date strictly < match_date for every joined row
if (any(!is.na(te$asof_lo) & te$asof_lo >= te$match_date)) leakage_pass <- FALSE
if (any(!is.na(te$asof_hi) & te$asof_hi >= te$match_date)) leakage_pass <- FALSE

ep_sc <- lm_fit$epistemic_scale %||% 0.85
eta_per_3da <- max(0.08, lm_fit$b_avg + 0.10 * lm_fit$b_bt) * es_opt
eta_te <- es_opt * (
  lm_fit$b_avg * (te$avg_lo - te$avg_hi) +
    lm_fit$b_bt * (te$bt_lo - te$bt_hi) +
    lm_fit$b_cva * (te$cva_lo - te$cva_hi) +
    lm_fit$b_stage * (te$stg_lo - te$stg_hi)
)
p_bull_te <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_te)))
fsd_b_te  <- ifelse(te$is_sets, msd_s, msd_l)
fsd_t_te  <- sqrt(fsd_b_te^2 + (ep_sc * eta_per_3da)^2 * (te$sd_lo^2 + te$sd_hi^2))
p_mod_te  <- predict_vec_grouped(te$is_sets, te$first_to, eta_te, fsd_t_te, p_bull_te, lm_fit$b0)

if (any(!is.finite(p_mod_te)) || any(p_mod_te <= 0) || any(p_mod_te >= 1)) leakage_pass <- FALSE

ll_vec <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}
brier_vec <- function(y, p) {
  (y - p)^2
}

te$p_model    <- p_mod_te
te$ll_model   <- ll_vec(te$m_won_lo, te$p_model)
te$ll_mkt     <- ll_vec(te$m_won_lo, te$bf_p_lo)
te$brier_mod  <- brier_vec(te$m_won_lo, te$p_model)
te$brier_mkt  <- brier_vec(te$m_won_lo, te$bf_p_lo)

# Paired bootstrap one-sided p-value: P_boot(mean(diff) >= 0) where diff = cand - ref
# Negative mean(diff) means candidate beats reference.
paired_boot_p <- function(diff_v, n_boot = BOOT_REPS, seed = BOOT_SEED) {
  diff_v <- diff_v[is.finite(diff_v)]
  n <- length(diff_v)
  if (n < 5L) return(1.0)
  if (all(abs(diff_v) < 1e-12)) return(1.0)
  set.seed(seed)
  idx_mat <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  boot_means <- colMeans(matrix(diff_v[idx_mat], nrow = n, ncol = n_boot))
  # One-sided p-value for candidate < reference (diff < 0)
  (sum(boot_means >= 0) + 1.0) / (n_boot + 1.0)
}

get_best_kept_ll <- function(tsv_file, fallback_ll) {
  best_ll <- if (is.finite(fallback_ll)) as.numeric(fallback_ll) else Inf
  if (!file.exists(tsv_file)) return(best_ll)
  fsize <- file.info(tsv_file)$size
  if (is.na(fsize) || fsize <= 0) return(best_ll)
  dt_prev <- tryCatch(
    utils::read.delim(tsv_file, sep = "\t", stringsAsFactors = FALSE,
                      quote = "", comment.char = "", check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(dt_prev) || !nrow(dt_prev) || !all(c("status", "log_loss") %in% names(dt_prev))) {
    return(best_ll)
  }
  st <- toupper(trimws(as.character(dt_prev$status)))
  ll <- suppressWarnings(as.numeric(dt_prev$log_loss))
  kept <- ll[st %in% c("BASELINE", "KEEP") & is.finite(ll)]
  if (length(kept) > 0L) best_ll <- min(best_ll, min(kept))
  best_ll
}

oos_n          <- nrow(te)
log_loss       <- mean(te$ll_model)
brier          <- mean(te$brier_mod)
mkt_log_loss   <- mean(te$ll_mkt)
mkt_brier      <- mean(te$brier_mkt)
delta_ll_mkt   <- log_loss - mkt_log_loss
market_p_value <- paired_boot_p(te$ll_model - te$ll_mkt)

# Secondary slice diagnostics
wc_sub <- te |> filter(is_wc)
et_sub <- te |> filter(is_et)
op_sub <- te |> filter(!is.na(bf_open_p_lo))
wc_dll <- if (nrow(wc_sub) > 0L) mean(wc_sub$ll_model - wc_sub$ll_mkt) else NA_real_
et_dll <- if (nrow(et_sub) > 0L) mean(et_sub$ll_model - et_sub$ll_mkt) else NA_real_
op_dll <- if (nrow(op_sub) > 0L) mean(op_sub$ll_model - ll_vec(op_sub$m_won_lo, op_sub$bf_open_p_lo)) else NA_real_

# ---- 5. Compare against locked baseline_v0 predictions -----------------------
if (init_baseline || update_baseline || !file.exists(base_path)) {
  base_tbl <- te |> select(match_id, market_id, match_date, y = m_won_lo, p_baseline = p_model, ll_baseline = ll_model)
  write_parquet(base_tbl, base_path)
}

base_tbl <- read_parquet(base_path)
cmp <- te |>
  select(match_id, market_id, ll_model) |>
  inner_join(base_tbl |> select(match_id, market_id, ll_baseline), by = c("match_id", "market_id"))

if (nrow(cmp) != oos_n) {
  stop(sprintf("Baseline alignment mismatch: current oos_n=%d vs baseline matched=%d", oos_n, nrow(cmp)))
}

baseline_log_loss    <- mean(cmp$ll_baseline)
delta_ll_vs_baseline <- log_loss - baseline_log_loss
bootstrap_p_value    <- paired_boot_p(cmp$ll_model - cmp$ll_baseline)

best_kept_ll         <- get_best_kept_ll(tsv_path, baseline_log_loss)
delta_ll_vs_champion <- log_loss - best_kept_ll
if (abs(delta_ll_vs_champion) < 1e-12) delta_ll_vs_champion <- 0.0
beats_champion       <- is.finite(log_loss) && is.finite(best_kept_ll) &&
  (round(log_loss, 6L) < round(best_kept_ll, 6L) - 1e-9)

gate_pass <- isTRUE(leakage_pass) &&
  is.finite(delta_ll_vs_baseline) && (delta_ll_vs_baseline < 0) &&
  is.finite(bootstrap_p_value) && (bootstrap_p_value < 0.05) &&
  beats_champion

is_baseline_run <- isTRUE(init_baseline) || (!is.null(log_hypothesis) && identical(log_hypothesis, "baseline_v0"))
status_str <- if (is_baseline_run) "BASELINE" else if (gate_pass) "KEEP" else "DISCARD"

runtime_sec <- round(proc.time()[[3]] - t_start_all, 2)
ts_utc      <- format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")
holdout_lbl <- sprintf("%s..%s", as.character(min(te$match_date)), as.character(max(te$match_date)))
notes_str   <- sprintf(
  "es=%.2f msd_l=%.2f msd_s=%.2f | brier_mkt=%.5f | wc_dll=%+.5f et_dll=%+.5f open_dll=%+.5f | champ=%.6f dChamp=%+.6f",
  es_opt, msd_l, msd_s, mkt_brier, wc_dll, et_dll, op_dll, best_kept_ll, delta_ll_vs_champion
)

res_obj <- list(
  repo                 = "darts",
  sport                = "darts",
  timestamp_utc        = ts_utc,
  git_sha              = git_sha,
  hypothesis           = if (is.null(log_hypothesis)) "ad_hoc_eval" else log_hypothesis,
  holdout_period       = holdout_lbl,
  primary_metric       = "log_loss",
  log_loss             = round(log_loss, 6),
  brier                = round(brier, 6),
  mae                  = NA_real_,
  rmse                 = NA_real_,
  market_log_loss      = round(mkt_log_loss, 6),
  delta_ll_vs_market   = round(delta_ll_mkt, 6),
  baseline_log_loss    = round(baseline_log_loss, 6),
  delta_ll_vs_baseline = round(delta_ll_vs_baseline, 6),
  best_kept_ll         = round(best_kept_ll, 6),
  delta_ll_vs_champion = round(delta_ll_vs_champion, 6),
  bootstrap_p_value    = round(bootstrap_p_value, 6),
  market_p_value       = round(market_p_value, 6),
  oos_n                = as.integer(oos_n),
  leakage_pass         = isTRUE(leakage_pass),
  gate_pass            = isTRUE(gate_pass),
  status               = status_str,
  runtime_sec          = runtime_sec,
  notes                = notes_str
)

# ---- 6. Append to experiments.tsv if --log passed ----------------------------
if (!is.null(log_hypothesis)) {
  dir.create(ar_dir, recursive = TRUE, showWarnings = FALSE)
  header <- paste(
    c("timestamp_utc", "git_sha", "hypothesis", "status", "gate_pass",
      "primary_metric", "log_loss", "brier", "mae", "rmse",
      "market_log_loss", "delta_ll_vs_market", "delta_ll_vs_baseline",
      "bootstrap_p_value", "oos_n", "runtime_sec", "notes"),
    collapse = "\t"
  )
  if (!file.exists(tsv_path) || file.info(tsv_path)$size == 0L) {
    writeLines(header, tsv_path, useBytes = TRUE)
  }
  clean_field <- function(x) gsub("[\t\r\n]+", " ", as.character(x))
  fmt_num <- function(x, digits = 6L) if (is.na(x) || !is.finite(x)) "NA" else sprintf(paste0("%.", digits, "f"), x)
  row_line <- paste(
    c(
      ts_utc,
      git_sha,
      clean_field(log_hypothesis),
      status_str,
      tolower(as.character(isTRUE(gate_pass))),
      "log_loss",
      fmt_num(log_loss, 6L),
      fmt_num(brier, 6L),
      "NA",
      "NA",
      fmt_num(mkt_log_loss, 6L),
      fmt_num(delta_ll_mkt, 6L),
      fmt_num(delta_ll_vs_baseline, 6L),
      fmt_num(bootstrap_p_value, 6L),
      as.character(as.integer(oos_n)),
      fmt_num(runtime_sec, 2L),
      clean_field(notes_str)
    ),
    collapse = "\t"
  )
  con <- file(tsv_path, open = "ab")
  writeLines(row_line, con, useBytes = TRUE)
  close(con)
}

say("------------------------------------------------------------------------")
say("DARTS LOCKED OOS (%s, n=%d Betfair Closing MATCH_ODDS)", holdout_lbl, oos_n)
say("  Model LL      : %.6f  (Brier: %.6f)", log_loss, brier)
say("  Market Close  : %.6f  (dLL vs mkt: %+.6f, p=%.4f)", mkt_log_loss, delta_ll_mkt, market_p_value)
say("  Baseline v0   : %.6f  (dLL vs base: %+.6f, champ: %.6f, dChamp: %+.6f, boot p=%.4f)", baseline_log_loss, delta_ll_vs_baseline, best_kept_ll, delta_ll_vs_champion, bootstrap_p_value)
say("  Slices        : %s", notes_str)
say("  Leakage / Gate: leakage_pass=%s | gate_pass=%s | status=%s | %.2fs",
    tolower(as.character(leakage_pass)), tolower(as.character(gate_pass)), status_str, runtime_sec)
say("------------------------------------------------------------------------")

cat("AUTORESEARCH_RESULT: ", jsonlite::toJSON(res_obj, auto_unbox = TRUE, na = "null", digits = 6), "\n", sep = "")
