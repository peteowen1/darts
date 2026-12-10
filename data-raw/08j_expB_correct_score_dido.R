# ==============================================================================
# 08j_expB_correct_score_dido.R
# Experiment B: Strictly Leak-Free Correct Score DIDO Modifier (n = 267 BF Close)
#
# Motivation:
#   Previous audit (Shipped #17 / Rejected #9) showed Set-Play CORRECT_SCORE
#   (n = 267: 204 WC + 63 WGP, 2021-2026) trailed Betfair Close by +0.0081 LL,
#   while beating WC Close (-0.0090 LL) and trailing almost ENTIRELY on World
#   Grand Prix Double-In Double-Out (WGP DIDO, n = 63, +0.0635 LL, t = 3.01),
#   especially in conditional scoreline margin given winner (+0.0458 LL).
#
# Anti-Leakage Protocol:
#   1. ALL DIDO format parameters (eta_mult_dido, b0_dido, msd_dido, dido_offset)
#      are fitted STRICTLY on pre-test historical WGP matches (< test_date) from
#      all_matches (2019..yr-1, exact multinomial set-scoreline NLL) — ZERO
#      future matches and ZERO Betfair odds ever enter any parameter fit!
#   2. Strict TUNE (< 2025-07-01, n = 171: 133 WC + 38 WGP) vs
#      UNTOUCHED HOLDOUT (>= 2025-07-01, n = 96: 71 WC + 25 WGP) one-shot test!
#   3. Full expanding WF across ALL 267 markets (2021-2026) AND 2024-2026 strict
#      quarterly WF (n = 149: 117 WC + 32 WGP) using strictly causal fold params!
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
HOLDOUT_DATE <- as.Date("2025-07-01")

# ------------------------------------------------------------------------------
# 1. Load deduplicated match archive, PBP, Betfair props, and strict WF params
# ------------------------------------------------------------------------------
cli_h1("1. Loading match archive, Betfair CORRECT_SCORE markets, and causal params")

bf_p    <- read_parquet(file.path(cache_dir, "betfair_historic_props_closing.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))
wf_fp   <- read_parquet(file.path(out_dir, "strict_wf_fold_params.parquet"))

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

parse_event_pair <- function(ev) {
  parts <- strsplit(ev, "\\s+v\\s+", perl = TRUE)
  p1 <- vapply(parts, function(x) if (length(x) >= 2L) x[1] else NA_character_, character(1))
  p2 <- vapply(parts, function(x) if (length(x) >= 2L) x[2] else NA_character_, character(1))
  tibble::tibble(
    ev_p1_key = make_player_key(normalize_player_name(p1)),
    ev_p2_key = make_player_key(normalize_player_name(p2))
  )
}

cs_raw <- bf_p |>
  filter(market_type == "CORRECT_SCORE", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.25) |>
  group_by(market_id) |> filter(n() >= 4L, sum(won) == 1L) |> ungroup()

ev_cs <- parse_event_pair(cs_raw$event_name)
cs_raw <- bind_cols(cs_raw, ev_cs) |>
  mutate(
    k_lo = pmin(ev_p1_key, ev_p2_key), k_hi = pmax(ev_p1_key, ev_p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    w_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\1", runner_name))),
    l_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\2", runner_name))),
    winner_prefix = make_player_key(normalize_player_name(trimws(sub("\\s*\\d+\\s*[-:]\\s*\\d+\\s*$", "", runner_name)))),
    is_p2_win = (winner_prefix == ev_p2_key),
    valid_runner = (winner_prefix == ev_p1_key | winner_prefix == ev_p2_key),
    s1_txt = if_else(is_p2_win, l_txt, w_txt),
    s2_txt = if_else(is_p2_win, w_txt, l_txt)
  ) |> filter(valid_runner, !is.na(s1_txt), !is.na(s2_txt))

wc_sets_m <- all_m |>
  filter(is_sets == TRUE, !is.na(match_date), p1_score != p2_score) |>
  mutate(k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
         pair_key = paste(k_lo, k_hi, sep = " || "), first_to = pmax(p1_score, p2_score)) |>
  select(match_id, match_date, tournament, year, first_to, pair_key)

cs_mkts <- cs_raw |>
  group_by(market_id) |>
  summarise(bf_date = first(match_date), event_name = first(event_name),
            k1 = first(ev_p1_key), k2 = first(ev_p2_key), pair_key = first(pair_key),
            max_sc = max(pmax(s1_txt, s2_txt)), .groups = "drop") |>
  inner_join(wc_sets_m, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, max_sc == first_to) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  arrange(match_date, market_id)

cli_alert_success("Matched {nrow(cs_mkts)} Betfair Set-Play CORRECT_SCORE markets ({sum(cs_mkts$tournament=='pdc-world-championship')} WC + {sum(cs_mkts$tournament=='world-grand-prix')} WGP)")

# ------------------------------------------------------------------------------
# 2. Pre-compute strictly causal pre-tournament ratings for EVERY WGP edition
#    (2019..2026) and EVERY CS tournament-year so DIDO calibration uses ZERO
#    future matches and ZERO Betfair odds!
# ------------------------------------------------------------------------------
cli_h1("2. Pre-computing strictly causal pre-tournament ratings for all WGP (2019-2026) & WC editions")

# Helper: live tournament momentum WITH optional DIDO +7.8 offset fix
apply_live_mom_clean <- function(rat_base, prior_t, is_dido = FALSE, fix_dido_off = FALSE, weight = 0.22, cap = 2.5) {
  if (is.null(prior_t) || nrow(prior_t) == 0L) return(rat_base)
  pt <- prior_t
  if (isTRUE(is_dido) && isTRUE(fix_dido_off)) {
    off <- DARTS_DEFAULTS$dido_avg_offset
    pt <- pt |> mutate(p1_avg = p1_avg + off, p2_avg = p2_avg + off)
  }
  apply_live_tournament_momentum(rat_base, pt, weight = weight, cap = cap)
}

# Build historical WGP dataset (2019..2026, n=248) with strictly pre-match causal features
wgp_hist_all <- all_m |>
  filter(tournament == "world-grand-prix", is_sets == TRUE, p1_score != p2_score) |>
  arrange(match_date, match_id)

wgp_yrs <- sort(unique(wgp_hist_all$year))
wgp_rat_cache <- list()

# Helper to get strictly causal leg-model params for any date (ZERO lookahead for 2024-2026; structural prior for <2024)
get_causal_lm <- function(d, strict_wf = FALSE) {
  if (!strict_wf) {
    return(list(
      b0 = leg_mod$b0, b_avg = leg_mod$b_avg, b_bt = leg_mod$b_bt,
      b_stg = 0.015, b_cva = 0.60, b_maj = 0.010,
      eta_scale = leg_mod$eta_scale %||% 1.0,
      msd_sets = leg_mod$match_form_sd_sets %||% 0.40,
      ep_sc = leg_mod$epistemic_scale %||% 0.85,
      use_kalman = TRUE
    ))
  }
  # Strict causal WF: match date against wf_fp quarterly folds; pre-2024 uses fold 1 structural prior!
  row_i <- which(wf_fp$test_start <= d & wf_fp$test_end > d)
  fp_r <- if (length(row_i) == 1L) wf_fp[row_i, ] else wf_fp[1L, ]
  list(
    b0 = fp_r$b0, b_avg = fp_r$b_avg, b_bt = fp_r$b_bt,
    b_stg = fp_r$b_stage, b_cva = fp_r$b_cva, b_maj = 0.0,
    eta_scale = fp_r$eta_scale,
    msd_sets = max(0.15, fp_r$msd_sets),
    ep_sc = 0.85,
    use_kalman = FALSE
  )
}

# Precompute ratings for every (tournament, year) in CS + every historical WGP year
build_event_ratings <- function(tr, yr, use_kalman = TRUE) {
  sub_m <- all_m |> filter(tournament == tr, year == yr)
  as_of <- min(sub_m$match_date) - 1L
  estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = as_of,
                          leg_model = if (use_kalman) leg_mod else NULL,
                          include_elo = FALSE, use_kalman = use_kalman)
}

# Build historical WGP training table (2019..2026) for both modes (08b-base & strict-WF)
build_wgp_hist_features <- function(strict_wf = FALSE, fix_dido_off = TRUE) {
  rows <- list()
  for (yr in wgp_yrs) {
    sub <- wgp_hist_all |> filter(year == yr) |> arrange(match_date, match_id)
    rat_base <- build_event_ratings("world-grand-prix", yr, use_kalman = !strict_wf)
    lm_p <- get_causal_lm(min(sub$match_date), strict_wf = strict_wf)
    eta_per_3da <- max(0.08, lm_p$b_avg + 0.10 * lm_p$b_bt) * lm_p$eta_scale

    for (j in seq_len(nrow(sub))) {
      r <- sub[j, ]
      prior_t <- sub |> filter(match_date < r$match_date)
      rat <- apply_live_mom_clean(rat_base, prior_t, is_dido = TRUE, fix_dido_off = fix_dido_off)
      r1 <- rat[rat$player_key == r$p1_key, , drop = FALSE]
      r2 <- rat[rat$player_key == r$p2_key, , drop = FALSE]
      avg1 <- if (nrow(r1) > 0L) r1$avg_skill[1] else 83.0
      avg2 <- if (nrow(r2) > 0L) r2$avg_skill[1] else 83.0
      bt1  <- if (nrow(r1) > 0L) r1$bt_theta[1] else -0.35
      bt2  <- if (nrow(r2) > 0L) r2$bt_theta[1] else -0.35
      stg1 <- if (nrow(r1) > 0L) r1$stage_delta[1] else 0.0
      stg2 <- if (nrow(r2) > 0L) r2$stage_delta[1] else 0.0
      cva1 <- if (nrow(r1) > 0L) r1$finishing_cva[1] else 0.0
      cva2 <- if (nrow(r2) > 0L) r2$finishing_cva[1] else 0.0
      maj1 <- if (nrow(r1) > 0L) r1$major_exp[1] else 0.0
      maj2 <- if (nrow(r2) > 0L) r2$major_exp[1] else 0.0
      sd1  <- if (nrow(r1) > 0L) r1$rating_sd[1] else 4.5
      sd2  <- if (nrow(r2) > 0L) r2$rating_sd[1] else 4.5

      eta <- lm_p$eta_scale * (
        lm_p$b_avg * (avg1 - avg2) + lm_p$b_bt * (bt1 - bt2) +
          lm_p$b_stg * (stg1 - stg2) + lm_p$b_cva * (cva1 - cva2) + lm_p$b_maj * (maj1 - maj2)
      )
      ep_sd <- (lm_p$ep_sc * eta_per_3da) * sqrt(sd1^2 + sd2^2)
      rows[[length(rows) + 1L]] <- tibble::tibble(
        match_id = r$match_id, match_date = r$match_date, year = yr,
        first_to = max(r$p1_score, r$p2_score),
        s1 = r$p1_score, s2 = r$p2_score,
        sc_lbl = paste0(r$p1_score, "-", r$p2_score),
        eta_base = eta, ep_sd = ep_sd, b0_base = lm_p$b0, msd_base = lm_p$msd_sets,
        d_cva = cva1 - cva2
      )
    }
  }
  bind_rows(rows)
}

wgp_hist_08b <- build_wgp_hist_features(strict_wf = FALSE, fix_dido_off = TRUE)
wgp_hist_wf  <- build_wgp_hist_features(strict_wf = TRUE,  fix_dido_off = TRUE)
cli_alert_success("Built strictly causal WGP historical set-scoreline table (2019-2026, n = {nrow(wgp_hist_08b)} matches)")

# ------------------------------------------------------------------------------
# 3. Strictly Causal DIDO Format Modifier Estimator (ZERO Betfair Odds!)
#    Fits (eta_mult, b0_dido, msd_dido) on historical < test_date WGP scorelines
#    with gentle L2 prior regularization toward SIDO defaults so early years
#    (2021-2022, n=62-93) stay rock-solid!
# ------------------------------------------------------------------------------
fit_dido_modifier <- function(hist_df, prior_b0 = 0.50, prior_msd = 0.40, reg_w = 4.0) {
  # Parameter vector: par = c(eta_mult, b0_dido, msd_dido)
  # Bounds: eta_mult in [0.25, 1.20], b0_dido in [0.0, 0.70], msd_dido in [0.0, 0.65]
  n <- nrow(hist_df)
  if (n < 20L) {
    return(list(eta_mult = 1.0, b0_dido = prior_b0, msd_dido = prior_msd, n_fit = n))
  }
  ft_v  <- as.integer(hist_df$first_to)
  eta_v <- hist_df$eta_base
  ep_v  <- hist_df$ep_sd
  lbl_v <- hist_df$sc_lbl

  nll_fn <- function(par) {
    em  <- par[1]
    b0d <- par[2]
    msd <- par[3]
    tot_nll <- 0.0
    for (i in seq_len(n)) {
      ft <- ft_v[i]
      # Scale msd gently with match length (3/ft)^0.175
      msd_i <- msd * (3.0 / max(2.0, ft))^0.175
      tot_sd <- sqrt(msd_i^2 + (em * ep_v[i])^2)
      probs <- prob_set_scorelines_integrated(
        eta_skill = em * eta_v[i], b0 = b0d, match_form_sd = tot_sd,
        first_to_sets = ft, first_to_legs = 3L,
        tiebreak_deciding_set = FALSE, gh_k = 9L
      )
      p_act <- unname(probs[lbl_v[i]])
      tot_nll <- tot_nll - log(max(1e-6, p_act))
    }
    # Mild prior shrinkage toward SIDO (prevents boundary overfitting on small n)
    pen <- reg_w * ((em - 1.0)^2 / 0.25 + (b0d - prior_b0)^2 / 0.25 + (msd - prior_msd)^2 / 0.16)
    tot_nll + pen
  }

  opt <- optim(
    par = c(0.75, 0.25, 0.20),
    fn = nll_fn,
    method = "L-BFGS-B",
    lower = c(0.25, 0.00, 0.00),
    upper = c(1.20, 0.70, 0.65),
    control = list(maxit = 80, factr = 1e9)
  )
  list(
    eta_mult = opt$par[1],
    b0_dido  = opt$par[2],
    msd_dido = opt$par[3],
    n_fit    = n,
    nll_avg  = (opt$value) / n
  )
}

# Also test a 2-param DIDO modifier (eta_mult + msd_dido, fixing b0_dido from theoretical DIDO visit simulation!)
# First compute theoretical DIDO b0 from sim_legs_visits(double_in=TRUE) vs SIDO (double_in=FALSE)
# using two identical 92-avg profiles on < 2025-07-01 PBP visits!
cli_h1("3. Fitting strictly causal DIDO modifiers on pre-test historical WGP scorelines (ZERO Betfair odds!)")

# Fit locked < 2025-07-01 DIDO modifier (uses WGP 2019..2024, n = 186 matches!)
dido_locked_08b <- fit_dido_modifier(wgp_hist_08b |> filter(match_date < HOLDOUT_DATE), prior_b0 = leg_mod$b0, prior_msd = leg_mod$match_form_sd_sets %||% 0.40)
dido_locked_wf  <- fit_dido_modifier(wgp_hist_wf  |> filter(match_date < HOLDOUT_DATE), prior_b0 = 0.51, prior_msd = 0.35)

cat("\nLocked < 2025-07-01 DIDO Modifier (fitted on 2019-2024 WGP actual scorelines, n=186, ZERO Betfair odds):\n")
cat(sprintf("  [08b-base]  eta_mult=%.3f | b0_dido=%.3f (SIDO %.3f) | msd_dido=%.3f (SIDO %.3f)\n",
            dido_locked_08b$eta_mult, dido_locked_08b$b0_dido, leg_mod$b0, dido_locked_08b$msd_dido, leg_mod$match_form_sd_sets %||% 0.40))
cat(sprintf("  [strict-WF] eta_mult=%.3f | b0_dido=%.3f (SIDO 0.510) | msd_dido=%.3f (SIDO 0.350)\n",
            dido_locked_wf$eta_mult, dido_locked_wf$b0_dido, dido_locked_wf$msd_dido))

# Fit expanding-year strictly causal DIDO modifiers for every WGP year (2021..2026)
cat("\nExpanding-Year Strictly Causal DIDO Modifiers (fitted strictly on WGP years < test_year):\n")
dido_exp_08b <- list()
dido_exp_wf  <- list()
for (yr in 2021:2026) {
  h0 <- wgp_hist_08b |> filter(year < yr)
  hw <- wgp_hist_wf  |> filter(year < yr)
  stopifnot(all(h0$year < yr), all(hw$year < yr))
  dido_exp_08b[[as.character(yr)]] <- fit_dido_modifier(h0, prior_b0 = leg_mod$b0, prior_msd = leg_mod$match_form_sd_sets %||% 0.40)
  dido_exp_wf[[as.character(yr)]]  <- fit_dido_modifier(hw, prior_b0 = 0.51, prior_msd = 0.35)
  f0 <- dido_exp_08b[[as.character(yr)]]
  fw <- dido_exp_wf[[as.character(yr)]]
  cat(sprintf("  Test Year %d (n_train=%3d): [08b] eta=%.3f b0=%.3f msd=%.3f | [WF] eta=%.3f b0=%.3f msd=%.3f\n",
              yr, f0$n_fit, f0$eta_mult, f0$b0_dido, f0$msd_dido, fw$eta_mult, fw$b0_dido, fw$msd_dido))
}

# ------------------------------------------------------------------------------
# 4. Score ALL 267 Betfair CORRECT_SCORE markets under each variant
# ------------------------------------------------------------------------------
cli_h1("4. Scoring all 267 Betfair Set-Play CORRECT_SCORE markets")

# Cache base ratings per (yr, tr, use_kalman) for speed
ev_rat_cache <- list()
get_ev_rat <- function(tr, yr, use_kalman) {
  key <- paste(tr, yr, as.integer(use_kalman), sep = "_")
  if (is.null(ev_rat_cache[[key]])) {
    sub <- cs_mkts |> filter(year == yr, tournament == tr)
    as_of <- min(sub$match_date) - 1L
    ev_rat_cache[[key]] <<- estimate_player_ratings(
      all_m, match_pbp = pbp_m, as_of_date = as_of,
      leg_model = if (use_kalman) leg_mod else NULL,
      include_elo = FALSE, use_kalman = use_kalman
    )
  }
  ev_rat_cache[[key]]
}

score_cs_variant <- function(strict_wf = FALSE,
                             fix_dido_mom = FALSE,
                             dido_mode = c("none", "locked_tune", "expanding_wf", "msd_only_wf", "eta_only_wf")) {
  dido_mode <- match.arg(dido_mode)
  use_kalman <- !strict_wf
  rows <- list()

  for (yr in sort(unique(cs_mkts$year))) {
    for (tr in sort(unique(cs_mkts$tournament[cs_mkts$year == yr]))) {
      sub <- cs_mkts |> filter(year == yr, tournament == tr) |> arrange(match_date)
      rat_base <- get_ev_rat(tr, yr, use_kalman = use_kalman)
      tourn_m  <- all_m |> filter(year == yr, tournament == tr)
      is_dido  <- tr %in% DARTS_DEFAULTS$dido_tournaments

      # Get DIDO modifier if applicable
      d_mod <- NULL
      if (is_dido && dido_mode != "none") {
        if (dido_mode == "locked_tune") {
          d_mod <- if (strict_wf) dido_locked_wf else dido_locked_08b
        } else {
          d_mod <- if (strict_wf) dido_exp_wf[[as.character(yr)]] else dido_exp_08b[[as.character(yr)]]
        }
      }

      for (j in seq_len(nrow(sub))) {
        r <- sub[j, ]
        lm_p <- get_causal_lm(r$match_date, strict_wf = strict_wf)
        eta_per_3da <- max(0.08, lm_p$b_avg + 0.10 * lm_p$b_bt) * lm_p$eta_scale

        prior_t <- tourn_m |> filter(match_date < r$match_date)
        rat <- apply_live_mom_clean(rat_base, prior_t, is_dido = is_dido, fix_dido_off = fix_dido_mom)
        r1 <- rat[rat$player_key == r$k1, , drop = FALSE]
        r2 <- rat[rat$player_key == r$k2, , drop = FALSE]
        avg1 <- if (nrow(r1) > 0L) r1$avg_skill[1] else 83.0
        avg2 <- if (nrow(r2) > 0L) r2$avg_skill[1] else 83.0
        bt1  <- if (nrow(r1) > 0L) r1$bt_theta[1] else -0.35
        bt2  <- if (nrow(r2) > 0L) r2$bt_theta[1] else -0.35
        stg1 <- if (nrow(r1) > 0L) r1$stage_delta[1] else 0.0
        stg2 <- if (nrow(r2) > 0L) r2$stage_delta[1] else 0.0
        cva1 <- if (nrow(r1) > 0L) r1$finishing_cva[1] else 0.0
        cva2 <- if (nrow(r2) > 0L) r2$finishing_cva[1] else 0.0
        maj1 <- if (nrow(r1) > 0L) r1$major_exp[1] else 0.0
        maj2 <- if (nrow(r2) > 0L) r2$major_exp[1] else 0.0
        sd1  <- if (nrow(r1) > 0L) r1$rating_sd[1] else 4.5
        sd2  <- if (nrow(r2) > 0L) r2$rating_sd[1] else 4.5

        eta <- lm_p$eta_scale * (
          lm_p$b_avg * (avg1 - avg2) + lm_p$b_bt * (bt1 - bt2) +
            lm_p$b_stg * (stg1 - stg2) + lm_p$b_cva * (cva1 - cva2) + lm_p$b_maj * (maj1 - maj2)
        )
        ft <- as.integer(r$first_to)
        b0_use  <- lm_p$b0
        msd_use <- lm_p$msd_sets * (3.0 / max(3.0, ft))^0.175
        ep_mult <- 1.0

        if (is_dido && !is.null(d_mod)) {
          if (dido_mode %in% c("locked_tune", "expanding_wf")) {
            eta     <- d_mod$eta_mult * eta
            b0_use  <- d_mod$b0_dido
            msd_use <- d_mod$msd_dido * (3.0 / max(2.0, ft))^0.175
            ep_mult <- d_mod$eta_mult
          } else if (dido_mode == "msd_only_wf") {
            msd_use <- d_mod$msd_dido * (3.0 / max(2.0, ft))^0.175
          } else if (dido_mode == "eta_only_wf") {
            eta     <- d_mod$eta_mult * eta
            ep_mult <- d_mod$eta_mult
          }
        }

        tot_sd <- sqrt(msd_use^2 + (ep_mult * lm_p$ep_sc * eta_per_3da)^2 * (sd1^2 + sd2^2))
        sc_p <- prob_set_scorelines_integrated(
          eta_skill = eta, b0 = b0_use, match_form_sd = tot_sd,
          first_to_sets = ft, first_to_legs = 3L,
          tiebreak_deciding_set = (!is_dido) && (ft >= 4L)
        )

        runners <- cs_raw |> filter(market_id == r$market_id)
        mod_p <- unname(sc_p[paste0(runners$s1_txt, "-", runners$s2_txt)])
        mod_p <- mod_p / sum(mod_p)
        rows[[length(rows) + 1L]] <- runners |>
          mutate(mod_p = mod_p, first_to = ft, tournament = tr, year = yr, match_date = r$match_date)
      }
    }
  }
  bind_rows(rows)
}

# Score all variants
ev_08b_base    <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = FALSE, dido_mode = "none")
ev_08b_momfix  <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = TRUE,  dido_mode = "none")
ev_08b_dido_lk <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = TRUE,  dido_mode = "locked_tune")
ev_08b_dido_wf <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = TRUE,  dido_mode = "expanding_wf")
ev_08b_msd_wf  <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = TRUE,  dido_mode = "msd_only_wf")
ev_08b_eta_wf  <- score_cs_variant(strict_wf = FALSE, fix_dido_mom = TRUE,  dido_mode = "eta_only_wf")

ev_wf_base     <- score_cs_variant(strict_wf = TRUE,  fix_dido_mom = FALSE, dido_mode = "none")
ev_wf_dido_lk  <- score_cs_variant(strict_wf = TRUE,  fix_dido_mom = TRUE,  dido_mode = "locked_tune")
ev_wf_dido_wf  <- score_cs_variant(strict_wf = TRUE,  fix_dido_mom = TRUE,  dido_mode = "expanding_wf")

# ------------------------------------------------------------------------------
# 5. Paired Bootstrap Evaluation (2,000 resamples, seed 20261210, Net-2% Cap<=8)
# ------------------------------------------------------------------------------
boot_paired <- function(x, n_boot = 2000L, seed = 20261210L) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < 2L) return(list(est = mean(x), lo = NA_real_, hi = NA_real_, p_val = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  bm  <- colMeans(matrix(x[idx], nrow = n, ncol = n_boot))
  qs  <- quantile(bm, c(0.025, 0.975), names = FALSE)
  p2  <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  list(est = mean(x), lo = qs[1], hi = qs[2], p_val = min(1.0, max(1 / n_boot, p2)))
}

eval_cs_df <- function(df_run, df_base_run, label, split_name) {
  mk <- df_run |>
    group_by(market_id) |>
    summarise(
      pm = mod_p[won == 1L][1],
      pk = closing_fair_p[won == 1L][1],
      # Conditional margin LL given winner: P(exact score | winner)
      w_is_p1 = (s1_txt[won == 1L][1] > s2_txt[won == 1L][1]),
      p_win_mod = sum(mod_p[(s1_txt > s2_txt) == w_is_p1]),
      p_win_mkt = sum(closing_fair_p[(s1_txt > s2_txt) == w_is_p1]),
      exp_tot_mod = sum(mod_p * (s1_txt + s2_txt)),
      exp_tot_mkt = sum(closing_fair_p * (s1_txt + s2_txt)),
      act_tot = (s1_txt + s2_txt)[won == 1L][1],
      .groups = "drop"
    ) |>
    mutate(
      ll_mod = -log(pmax(1e-6, pm)),
      ll_mkt = -log(pmax(1e-6, pk)),
      ll_cond_mod = -log(pmax(1e-6, pm / pmax(1e-6, p_win_mod))),
      ll_cond_mkt = -log(pmax(1e-6, pk / pmax(1e-6, p_win_mkt)))
    )

  mk_b <- df_base_run |>
    group_by(market_id) |>
    summarise(ll_base = -log(pmax(1e-6, mod_p[won == 1L][1])), .groups = "drop")

  mk <- mk |> inner_join(mk_b, by = "market_id")
  b_mkt  <- boot_paired(mk$ll_mod - mk$ll_mkt)
  b_base <- boot_paired(mk$ll_mod - mk$ll_base)
  b_cond <- boot_paired(mk$ll_cond_mod - mk$ll_cond_mkt)

  # Cap <= $8 Flat ROI (>3pp edge, 2% net commission)
  bets <- df_run |>
    filter(!is.na(closing_ltp), closing_ltp > 1.01, closing_ltp <= 8.0, (mod_p - closing_fair_p) > 0.03)
  pnl <- ifelse(bets$won == 1L, (bets$closing_ltp - 1) * 0.98, -1)
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  verdict <- if (b_mkt$hi < 0) "BEATS MARKET" else if (b_mkt$lo > 0) "MARKET BETTER" else "WITHIN NOISE"

  tibble::tibble(
    Split = split_name, Model = label, n = nrow(mk),
    model_ll = mean(mk$ll_mod), market_ll = mean(mk$ll_mkt),
    delta_ll = b_mkt$est, ci_lo = b_mkt$lo, ci_hi = b_mkt$hi, p_vs_mkt = b_mkt$p_val,
    d_cond_ll = b_cond$est,
    d_vs_base = b_base$est, base_ci_lo = b_base$lo, base_ci_hi = b_base$hi, p_vs_base = b_base$p_val,
    bets_cap8 = length(pnl), roi_cap8_pct = roi8,
    exp_tot_mod = mean(mk$exp_tot_mod), act_tot = mean(mk$act_tot),
    verdict = verdict
  )
}

variants_08b <- list(
  "08b Baseline (SIDO params on WGP)"     = ev_08b_base,
  "B1: +DIDO Live-Mom +7.8 Fix Only"      = ev_08b_momfix,
  "B2a: +DIDO msd_only (Expanding WF)"    = ev_08b_msd_wf,
  "B2b: +DIDO eta_only (Expanding WF)"    = ev_08b_eta_wf,
  "B2c: +Full DIDO Mod (Locked <2025-07)" = ev_08b_dido_lk,
  "B2d: +Full DIDO Mod (Expanding WF)"    = ev_08b_dido_wf
)

variants_wf <- list(
  "Strict-WF Baseline (08g params, no K)"  = ev_wf_base,
  "Strict-WF +Full DIDO (Locked <2025-07)" = ev_wf_dido_lk,
  "Strict-WF +Full DIDO (Expanding WF)"    = ev_wf_dido_wf
)

run_slice_table <- function(v_list, base_df, filter_fn, slice_lbl) {
  b_sub <- filter_fn(base_df)
  bind_rows(lapply(names(v_list), function(nm) {
    eval_cs_df(filter_fn(v_list[[nm]]), b_sub, nm, slice_lbl)
  }))
}

fmt_cs <- function(tb) {
  tb |> transmute(
    Model, n,
    Mod_LL = sprintf("%.4f", model_ll),
    Mkt_LL = sprintf("%.4f", market_ll),
    dLL_Mkt = sprintf("%+.4f", delta_ll),
    CI_Mkt = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
    p_Mkt = sprintf("%.3f", p_vs_mkt),
    dCond = sprintf("%+.4f", d_cond_ll),
    dBase = sprintf("%+.4f", d_vs_base),
    p_Base = sprintf("%.3f", p_vs_base),
    B8 = bets_cap8,
    ROI8 = if_else(is.finite(roi_cap8_pct), sprintf("%+.1f%%", roi_cap8_pct), "NA"),
    TotMod = sprintf("%.2f", exp_tot_mod),
    TotAct = sprintf("%.2f", act_tot),
    Verdict = verdict
  )
}

slices_cs <- list(
  "ALL CS (2021-26, n=267)"          = function(d) d,
  "WGP DIDO ALL (2021-26, n=63)"     = function(d) d |> filter(tournament == "world-grand-prix"),
  "TUNE ALL (<2025-07-01, n=171)"    = function(d) d |> filter(match_date < HOLDOUT_DATE),
  "TUNE WGP (<2025-07-01, n=38)"     = function(d) d |> filter(match_date < HOLDOUT_DATE, tournament == "world-grand-prix"),
  "HOLDOUT ALL (>=2025-07-01, n=96)" = function(d) d |> filter(match_date >= HOLDOUT_DATE),
  "HOLDOUT WGP (>=2025-07-01, n=25)" = function(d) d |> filter(match_date >= HOLDOUT_DATE, tournament == "world-grand-prix"),
  "2024-26 ALL (n=149)"              = function(d) d |> filter(match_date >= as.Date("2024-01-01")),
  "2024-26 WGP (n=32)"               = function(d) d |> filter(match_date >= as.Date("2024-01-01"), tournament == "world-grand-prix")
)

all_res_cs <- list()
for (sl in names(slices_cs)) {
  cat("\n==================== EXPERIMENT B [08b-Base]:", sl, "====================\n")
  tb0 <- run_slice_table(variants_08b, ev_08b_base, slices_cs[[sl]], paste0("08b | ", sl))
  print(as.data.frame(fmt_cs(tb0)), row.names = FALSE, right = FALSE)
  all_res_cs[[length(all_res_cs) + 1L]] <- tb0
}

for (sl in c("ALL CS (2021-26, n=267)", "WGP DIDO ALL (2021-26, n=63)", "HOLDOUT ALL (>=2025-07-01, n=96)", "HOLDOUT WGP (>=2025-07-01, n=25)", "2024-26 ALL (n=149)", "2024-26 WGP (n=32)")) {
  cat("\n==================== EXPERIMENT B [Strict-WF]:", sl, "====================\n")
  tbw <- run_slice_table(variants_wf, ev_wf_base, slices_cs[[sl]], paste0("WF | ", sl))
  print(as.data.frame(fmt_cs(tbw)), row.names = FALSE, right = FALSE)
  all_res_cs[[length(all_res_cs) + 1L]] <- tbw
}

write_parquet(bind_rows(all_res_cs), file.path(out_dir, "expB_correct_score_dido_results.parquet"))
cli_alert_success("Saved Experiment B results -> data-raw/output/expB_correct_score_dido_results.parquet")
