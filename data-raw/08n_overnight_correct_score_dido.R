# ==============================================================================
# 08n_overnight_correct_score_dido.R
# Strictly Zero-Leakage World Grand Prix DIDO Correct Score Sweep
# (Betfair Close & Open | Tune <= 2024 -> ONE-SHOT Untouched Holdout 2025-2026)
#
# Anti-Leakage Protocol:
#   - ALL DIDO parameters fitted STRICTLY on historical WGP set scorelines
#     with year <= 2024 (2019-2024, n = 186 matches) — ZERO Betfair odds and
#     ZERO 2025-2026 matches ever enter any fit!
#   - TUNE Betfair evaluation: year <= 2024 (n = 125: 87 WC + 38 WGP, Close & Open)
#   - UNTOUCHED HOLDOUT (ONE-SHOT): year >= 2025 (n = 142: 117 WC + 25 WGP, Close & Open)
#     using strictly locked <= 2024 DIDO parameters!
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
HOLDOUT_YEAR <- 2025L

cli_h1("1. Loading match archive, PBP metrics, Betfair CORRECT_SCORE (Close & Open), and causal params")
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

# Parse Betfair CS markets with BOTH closing_fair_p and open_fair_p
cs_raw <- bf_p |>
  filter(market_type == "CORRECT_SCORE", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.25) |>
  group_by(market_id) |> filter(n() >= 4L, sum(won) == 1L) |> ungroup()

parts <- strsplit(cs_raw$event_name, "\\s+v\\s+", perl = TRUE)
cs_raw <- cs_raw |> mutate(
  ev_p1_key = make_player_key(normalize_player_name(vapply(parts, function(x) if (length(x) >= 2L) x[1] else NA_character_, character(1)))),
  ev_p2_key = make_player_key(normalize_player_name(vapply(parts, function(x) if (length(x) >= 2L) x[2] else NA_character_, character(1)))),
  k_lo = pmin(ev_p1_key, ev_p2_key), k_hi = pmax(ev_p1_key, ev_p2_key),
  pair_key = paste(k_lo, k_hi, sep = " || "),
  w_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\1", runner_name))),
  l_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\2", runner_name))),
  winner_prefix = make_player_key(normalize_player_name(trimws(sub("\\s*\\d+\\s*[-:]\\s*\\d+\\s*$", "", runner_name)))),
  is_p2_win = (winner_prefix == ev_p2_key),
  valid_runner = (winner_prefix == ev_p1_key | winner_prefix == ev_p2_key),
  s1_txt = if_else(is_p2_win, l_txt, w_txt),
  s2_txt = if_else(is_p2_win, w_txt, l_txt),
  open_raw_p = if_else(!is.na(open_ltp) & open_ltp > 1.01, 1.0 / open_ltp, NA_real_)
) |>
  filter(valid_runner, !is.na(s1_txt), !is.na(s2_txt)) |>
  group_by(market_id) |>
  mutate(
    open_or = if_else(all(!is.na(open_raw_p)), sum(open_raw_p), NA_real_),
    open_fair_p = if_else(!is.na(open_or) & open_or >= 0.85 & open_or <= 1.35, open_raw_p / open_or, NA_real_)
  ) |>
  ungroup()

wc_sets_m <- all_m |>
  filter(is_sets == TRUE, !is.na(match_date), p1_score != p2_score) |>
  mutate(k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
         pair_key = paste(k_lo, k_hi, sep = " || "), first_to = pmax(p1_score, p2_score)) |>
  select(match_id, match_date, tournament, year, first_to, pair_key)

cs_mkts <- cs_raw |>
  group_by(market_id) |>
  summarise(bf_date = first(match_date), event_name = first(event_name),
            k1 = first(ev_p1_key), k2 = first(ev_p2_key), pair_key = first(pair_key),
            max_sc = max(pmax(s1_txt, s2_txt)), has_open = all(!is.na(open_fair_p)),
            .groups = "drop") |>
  inner_join(wc_sets_m, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, max_sc == first_to) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  arrange(match_date, market_id)

cli_alert_success(
  "Matched {nrow(cs_mkts)} CS markets | Tune <=2024: {sum(cs_mkts$year < HOLDOUT_YEAR)} ({sum(cs_mkts$year < HOLDOUT_YEAR & cs_mkts$tournament=='world-grand-prix')} WGP) | Holdout 2025-26: {sum(cs_mkts$year >= HOLDOUT_YEAR)} ({sum(cs_mkts$year >= HOLDOUT_YEAR & cs_mkts$tournament=='world-grand-prix')} WGP) | Valid Open: {sum(cs_mkts$has_open)}"
)

# ------------------------------------------------------------------------------
# 2. Hierarchical Set-Level + Match-Level Variance Exact DP+GH Scoreline Engine
#    Decomposes form variance into:
#      - match_form_sd: match-wide form + epistemic SD (correlates all sets)
#      - set_form_sd:   independent per-set form SD (compresses set win prob
#                       toward 0.50 WITHOUT inflating 3-0/0-3 shutouts!)
# ------------------------------------------------------------------------------
gh_nodes <- function(K) {
  K <- max(3L, as.integer(K))
  J <- matrix(0.0, nrow = K, ncol = K)
  off <- sqrt(seq_len(K - 1L))
  J[cbind(seq_len(K - 1L), seq_len(K - 1L) + 1L)] <- off
  J[cbind(seq_len(K - 1L) + 1L, seq_len(K - 1L))] <- off
  eg <- eigen(J, symmetric = TRUE)
  w <- eg$vectors[1L, ]^2
  list(z = eg$values, w = w / sum(w))
}

GH_9 <- gh_nodes(9L)
GH_7 <- gh_nodes(7L)

prob_set_scorelines_hier <- function(eta_skill,
                                     b0 = DARTS_DEFAULTS$base_hold_logit,
                                     match_form_sd = 0.40,
                                     set_form_sd = 0.0,
                                     first_to_sets = 3L,
                                     first_to_legs = 3L,
                                     tiebreak_deciding_set = TRUE,
                                     sudden_death_at = 5L,
                                     bull_slope = 0.22) {
  msd <- max(0.0, as.numeric(match_form_sd))
  ssd <- max(0.0, as.numeric(set_form_sd))
  if (ssd < 1e-8) {
    return(prob_set_scorelines_integrated(
      eta_skill = eta_skill, b0 = b0, match_form_sd = msd,
      first_to_sets = first_to_sets, first_to_legs = first_to_legs,
      tiebreak_deciding_set = tiebreak_deciding_set,
      sudden_death_at = sudden_death_at, bull_slope = bull_slope, gh_k = 9L
    ))
  }

  S <- as.integer(first_to_sets)
  L <- as.integer(first_to_legs)

  if (msd < 1e-8) {
    m_z <- 0.0; m_w <- 1.0
  } else {
    m_z <- GH_9$z; m_w <- GH_9$w
  }
  s_z <- GH_7$z; s_w <- GH_7$w

  e_m <- as.numeric(eta_skill)[1L] + msd * m_z
  n_m <- length(e_m)
  pb1 <- pmin(0.60, pmax(0.40, stats::plogis(bull_slope * e_m)))

  # For each match node e_m[i], integrate per-set win probs over independent z_s ~ N(0, ssd^2)
  # Vectorized over all n_m * length(s_z) combinations
  e_grid <- as.numeric(outer(s_z * ssd, e_m, "+"))  # length(s_z) x n_m
  ph1_g  <- stats::plogis(b0 + e_grid)
  ph2_g  <- stats::plogis(b0 - e_grid)

  q1_g <- matrix(prob_set_exact(ph1_g, ph2_g, first_to_legs = L, p1_starts = TRUE, tiebreak = FALSE),
                 nrow = length(s_z), ncol = n_m)
  q2_g <- matrix(prob_set_exact(ph1_g, ph2_g, first_to_legs = L, p1_starts = FALSE, tiebreak = FALSE),
                 nrow = length(s_z), ncol = n_m)

  q_p1 <- as.numeric(crossprod(s_w, q1_g))
  q_p2 <- as.numeric(crossprod(s_w, q2_g))

  if (isTRUE(tiebreak_deciding_set)) {
    pb_g <- rep(pb1, each = length(s_z))
    qd1_g <- matrix(prob_set_exact(ph1_g, ph2_g, first_to_legs = L, p1_starts = TRUE, tiebreak = TRUE,
                                   sudden_death_at = sudden_death_at, p_bull_1 = pb_g),
                    nrow = length(s_z), ncol = n_m)
    qd2_g <- matrix(prob_set_exact(ph1_g, ph2_g, first_to_legs = L, p1_starts = FALSE, tiebreak = TRUE,
                                   sudden_death_at = sudden_death_at, p_bull_1 = pb_g),
                    nrow = length(s_z), ncol = n_m)
    q_dec1 <- as.numeric(crossprod(s_w, qd1_g))
    q_dec2 <- as.numeric(crossprod(s_w, qd2_g))
  } else {
    q_dec1 <- q_p1
    q_dec2 <- q_p2
  }

  stride <- S + 1L
  solve_starter <- function(p1_starts_match) {
    dp <- vector("list", stride * stride)
    for (idx in seq_len(stride * stride)) dp[[idx]] <- numeric(n_m)
    dp[[1L]] <- rep(1.0, n_m)
    for (k in 0L:(2L * S - 2L)) {
      s1_min <- max(0L, k - (S - 1L))
      s1_max <- min(S - 1L, k)
      for (s1 in s1_min:s1_max) {
        s2 <- k - s1
        if (s2 < 0L || s2 >= S) next
        mass <- dp[[s1 * stride + s2 + 1L]]
        p1_starts_set <- ((s1 + s2) %% 2L == 0L) == p1_starts_match
        is_dec <- (s1 == S - 1L) && (s2 == S - 1L)
        q <- if (is_dec) { if (p1_starts_set) q_dec1 else q_dec2 } else { if (p1_starts_set) q_p1 else q_p2 }
        dp[[(s1 + 1L) * stride + s2 + 1L]] <- dp[[(s1 + 1L) * stride + s2 + 1L]] + mass * q
        dp[[s1 * stride + (s2 + 1L) + 1L]] <- dp[[s1 * stride + (s2 + 1L) + 1L]] + mass * (1.0 - q)
      }
    }
    res <- matrix(0.0, nrow = n_m, ncol = 2L * S)
    for (l in 0L:(S - 1L)) {
      res[, l + 1L]     <- dp[[S * stride + l + 1L]]
      res[, S + l + 1L] <- dp[[l * stride + S + 1L]]
    }
    res
  }

  mat <- solve_starter(TRUE) * pb1 + solve_starter(FALSE) * (1.0 - pb1)
  out <- as.numeric(crossprod(m_w, mat))
  out <- out / sum(out)
  names(out) <- c(paste0(S, "-", 0L:(S - 1L)), paste0(0L:(S - 1L), "-", S))
  out
}

# ------------------------------------------------------------------------------
# 3. Build strictly causal pre-2025 WGP training table (2019-2024, n = 186)
#    AND event rating cache for all Betfair CS editions
# ------------------------------------------------------------------------------
cli_h1("2. Pre-computing strictly causal ratings & <=2024 WGP training pool (ZERO Betfair odds!)")

ev_rat_cache <- list()
get_ev_rat <- function(tr, yr, use_kalman = TRUE) {
  key <- paste(tr, yr, as.integer(use_kalman), sep = "_")
  if (is.null(ev_rat_cache[[key]])) {
    sub <- all_m |> filter(tournament == tr, year == yr)
    as_of <- min(sub$match_date) - 1L
    ev_rat_cache[[key]] <<- estimate_player_ratings(
      all_m, match_pbp = pbp_m, as_of_date = as_of,
      leg_model = if (use_kalman) leg_mod else NULL,
      include_elo = FALSE, use_kalman = use_kalman
    )
  }
  ev_rat_cache[[key]]
}

apply_live_mom_dido <- function(rat_base, prior_t, is_dido = FALSE) {
  if (is.null(prior_t) || nrow(prior_t) == 0L) return(rat_base)
  pt <- prior_t
  if (isTRUE(is_dido)) {
    off <- DARTS_DEFAULTS$dido_avg_offset
    pt <- pt |> mutate(p1_avg = p1_avg + off, p2_avg = p2_avg + off)
  }
  apply_live_tournament_momentum(rat_base, pt, weight = 0.22, cap = 2.5)
}

get_lm <- function(d, strict_wf = FALSE) {
  if (!strict_wf) {
    return(list(
      b0 = leg_mod$b0, b_avg = leg_mod$b_avg, b_bt = leg_mod$b_bt,
      b_stg = 0.0, b_cva = leg_mod$b_cva %||% 0.60, b_maj = leg_mod$b_major_exp %||% 0.010,
      eta_scale = leg_mod$eta_scale %||% 0.92,
      msd_sets = leg_mod$match_form_sd_sets %||% 0.40,
      ep_sc = leg_mod$epistemic_scale %||% 0.85
    ))
  }
  row_i <- which(wf_fp$test_start <= d & wf_fp$test_end > d)
  fp_r <- if (length(row_i) == 1L) wf_fp[row_i, ] else wf_fp[1L, ]
  list(
    b0 = fp_r$b0, b_avg = fp_r$b_avg, b_bt = fp_r$b_bt,
    b_stg = fp_r$b_stage, b_cva = fp_r$b_cva, b_maj = 0.0,
    eta_scale = fp_r$eta_scale,
    msd_sets = max(0.15, fp_r$msd_sets),
    ep_sc = 0.85
  )
}

build_wgp_pre25 <- function(strict_wf = FALSE) {
  sub_all <- all_m |>
    filter(tournament == "world-grand-prix", is_sets == TRUE, year < HOLDOUT_YEAR, p1_score != p2_score) |>
    arrange(match_date, match_id)
  stopifnot(max(sub_all$year) <= 2024L)
  rows <- list()
  for (yr in sort(unique(sub_all$year))) {
    sub <- sub_all |> filter(year == yr)
    rat_base <- get_ev_rat("world-grand-prix", yr, use_kalman = !strict_wf)
    lm_p <- get_lm(min(sub$match_date), strict_wf = strict_wf)
    eta_per_3da <- max(0.08, lm_p$b_avg + 0.10 * lm_p$b_bt) * lm_p$eta_scale
    for (j in seq_len(nrow(sub))) {
      r <- sub[j, ]
      prior_t <- sub |> filter(match_date < r$match_date)
      rat <- apply_live_mom_dido(rat_base, prior_t, is_dido = TRUE)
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
      ft <- max(r$p1_score, r$p2_score)
      msd_b <- lm_p$msd_sets * (3.0 / max(3.0, ft))^0.175
      ep_sd <- (lm_p$ep_sc * eta_per_3da) * sqrt(sd1^2 + sd2^2)
      rows[[length(rows) + 1L]] <- tibble::tibble(
        match_id = r$match_id, year = yr, first_to = ft,
        sc_lbl = paste0(r$p1_score, "-", r$p2_score),
        eta_base = eta, b0_base = lm_p$b0, msd_base = msd_b, ep_sd = ep_sd
      )
    }
  }
  bind_rows(rows)
}

wgp_tr_prod <- build_wgp_pre25(strict_wf = FALSE)
wgp_tr_wf   <- build_wgp_pre25(strict_wf = TRUE)
cli_alert_success("Built strictly <=2024 WGP fitting table (n = {nrow(wgp_tr_prod)} matches, 2019-2024)")

# ------------------------------------------------------------------------------
# 4. Fit DIDO Modifiers STRICTLY on <= 2024 WGP Actual Scorelines (ZERO Betfair!)
# ------------------------------------------------------------------------------
cli_h1("3. Fitting DIDO modifiers strictly on 2019-2024 WGP actual scorelines (n = 186)")

eval_wgp_nll <- function(df, eta_mult = 1.0, b0_mult = 1.0, msd_mult = 1.0, set_sd_val = 0.0) {
  tot <- 0.0
  for (i in seq_len(nrow(df))) {
    msd_i <- sqrt((msd_mult * df$msd_base[i])^2 + (eta_mult * df$ep_sd[i])^2)
    probs <- prob_set_scorelines_hier(
      eta_skill = eta_mult * df$eta_base[i],
      b0 = b0_mult * df$b0_base[i],
      match_form_sd = msd_i,
      set_form_sd = set_sd_val,
      first_to_sets = df$first_to[i],
      first_to_legs = 3L,
      tiebreak_deciding_set = FALSE
    )
    tot <- tot - log(max(1e-6, unname(probs[df$sc_lbl[i]])))
  }
  tot
}

fit_all_dido <- function(df_tr, tag) {
  n <- nrow(df_tr)
  nll0 <- eval_wgp_nll(df_tr, 1.0, 1.0, 1.0, 0.0)

  # D1: msd_mult only (reduce match-wide form SD on DIDO)
  o1 <- optimize(function(mm) eval_wgp_nll(df_tr, 1.0, 1.0, mm, 0.0) + 2.0 * (mm - 1.0)^2, c(0.0, 1.5))

  # D2: eta_mult only (leg-win-probability compression toward 0.50)
  o2 <- optimize(function(em) eval_wgp_nll(df_tr, em, 1.0, 1.0, 0.0) + 2.0 * (em - 1.0)^2, c(0.35, 1.25))

  # D3a: Zero-parameter Independent-Set Variance (move 100% of form SD from match-wide to per-set!)
  # (uses set_sd = msd_base per match, match_form_sd = ep_sd only!)
  nll_d3a <- 0.0
  for (i in seq_len(n)) {
    probs <- prob_set_scorelines_hier(
      eta_skill = df_tr$eta_base[i], b0 = df_tr$b0_base[i],
      match_form_sd = df_tr$ep_sd[i], set_form_sd = df_tr$msd_base[i],
      first_to_sets = df_tr$first_to[i], first_to_legs = 3L, tiebreak_deciding_set = FALSE
    )
    nll_d3a <- nll_d3a - log(max(1e-6, unname(probs[df_tr$sc_lbl[i]])))
  }

  # D3b: 1-param variance decomposition rho_match in [0, 1] (match_sd^2 = rho*msd^2 + ep^2, set_sd^2 = (1-rho)*msd^2)
  eval_rho <- function(rho) {
    tot <- 0.0
    for (i in seq_len(n)) {
      msd_i <- sqrt(rho * df_tr$msd_base[i]^2 + df_tr$ep_sd[i]^2)
      ssd_i <- sqrt((1.0 - rho) * df_tr$msd_base[i]^2)
      probs <- prob_set_scorelines_hier(
        eta_skill = df_tr$eta_base[i], b0 = df_tr$b0_base[i],
        match_form_sd = msd_i, set_form_sd = ssd_i,
        first_to_sets = df_tr$first_to[i], first_to_legs = 3L, tiebreak_deciding_set = FALSE
      )
      tot <- tot - log(max(1e-6, unname(probs[df_tr$sc_lbl[i]])))
    }
    tot
  }
  o3b <- optimize(eval_rho, c(0.0, 1.0))

  # D3c: 2-param (eta_mult + rho_match=0 independent sets + fitted set_sd)
  o3c <- optim(
    c(0.90, 0.45),
    function(p) eval_wgp_nll(df_tr, p[1], 1.0, 0.0, p[2]) + 2.0 * (p[1] - 1.0)^2 + 2.0 * (p[2] - 0.40)^2,
    method = "L-BFGS-B", lower = c(0.45, 0.0), upper = c(1.20, 1.20)
  )

  # D4: 2-param (eta_mult + msd_mult, b0 fixed)
  o4 <- optim(
    c(0.85, 0.50),
    function(p) eval_wgp_nll(df_tr, p[1], 1.0, p[2], 0.0) + 2.0 * (p[1] - 1.0)^2 + 2.0 * (p[2] - 1.0)^2,
    method = "L-BFGS-B", lower = c(0.45, 0.0), upper = c(1.20, 1.50)
  )

  # D5: 3-param (eta_mult + b0_mult + msd_mult)
  o5 <- optim(
    c(0.85, 0.70, 0.50),
    function(p) eval_wgp_nll(df_tr, p[1], p[2], p[3], 0.0) + 3.0 * ((p[1]-1)^2 + (p[2]-1)^2 + (p[3]-1)^2),
    method = "L-BFGS-B", lower = c(0.45, 0.10, 0.0), upper = c(1.20, 1.40, 1.50)
  )

  cat(sprintf("\n[%s] <=2024 WGP Training NLL/match (n=%d):\n", tag, n))
  cat(sprintf("  S0  Baseline (SIDO)          : NLL=%.5f\n", nll0 / n))
  cat(sprintf("  D1  msd_only (msd_mult=%.3f): NLL=%.5f (d=%.5f)\n", o1$minimum, eval_wgp_nll(df_tr, 1, 1, o1$minimum, 0)/n, (eval_wgp_nll(df_tr, 1, 1, o1$minimum, 0)-nll0)/n))
  cat(sprintf("  D2  eta_only (eta_mult=%.3f): NLL=%.5f (d=%.5f)\n", o2$minimum, eval_wgp_nll(df_tr, o2$minimum, 1, 1, 0)/n, (eval_wgp_nll(df_tr, o2$minimum, 1, 1, 0)-nll0)/n))
  cat(sprintf("  D3a IndepSets (0-param rho=0): NLL=%.5f (d=%.5f)\n", nll_d3a/n, (nll_d3a-nll0)/n))
  cat(sprintf("  D3b VarDecomp (rho=%.3f)    : NLL=%.5f (d=%.5f)\n", o3b$minimum, o3b$objective/n, (o3b$objective-nll0)/n))
  cat(sprintf("  D3c IndepSets+eta (e=%.3f, s=%.3f): NLL=%.5f (d=%.5f)\n", o3c$par[1], o3c$par[2], eval_wgp_nll(df_tr, o3c$par[1], 1, 0, o3c$par[2])/n, (eval_wgp_nll(df_tr, o3c$par[1], 1, 0, o3c$par[2])-nll0)/n))
  cat(sprintf("  D4  eta+msd (e=%.3f, m=%.3f): NLL=%.5f (d=%.5f)\n", o4$par[1], o4$par[2], eval_wgp_nll(df_tr, o4$par[1], 1, o4$par[2], 0)/n, (eval_wgp_nll(df_tr, o4$par[1], 1, o4$par[2], 0)-nll0)/n))
  cat(sprintf("  D5  Full 3p (e=%.3f,b=%.3f,m=%.3f): NLL=%.5f (d=%.5f)\n", o5$par[1], o5$par[2], o5$par[3], eval_wgp_nll(df_tr, o5$par[1], o5$par[2], o5$par[3], 0)/n, (eval_wgp_nll(df_tr, o5$par[1], o5$par[2], o5$par[3], 0)-nll0)/n))

  list(
    d1_mm = o1$minimum,
    d2_em = o2$minimum,
    d3b_rho = o3b$minimum,
    d3c_em = o3c$par[1], d3c_ssd = o3c$par[2],
    d4_em = o4$par[1], d4_mm = o4$par[2],
    d5_em = o5$par[1], d5_bm = o5$par[2], d5_mm = o5$par[3]
  )
}

pars_prod <- fit_all_dido(wgp_tr_prod, "PROD-KALMAN")
pars_wf   <- fit_all_dido(wgp_tr_wf,   "STRICT-WF")

# ------------------------------------------------------------------------------
# 5. Score ALL 267 CS Markets under Locked <=2024 Modifiers (Close & Open!)
# ------------------------------------------------------------------------------
cli_h1("4. Scoring all 267 Betfair CS markets (Tune <=2024 & ONE-SHOT Holdout 2025-26, Close & Open)")

score_all_variants <- function(strict_wf = FALSE, pars) {
  use_kalman <- !strict_wf
  vnames <- c("S0: Baseline (SIDO on WGP)",
              "D1: DIDO msd_only",
              "D2: DIDO eta_compress_only",
              "D3a: DIDO IndepSets (0-param rho=0)",
              "D3b: DIDO VarDecomp (1-param rho)",
              "D3c: DIDO IndepSets + eta_mult",
              "D4: DIDO eta_mult + msd_mult",
              "D5: DIDO Full 3-param (eta+b0+msd)")
  out_lists <- setNames(vector("list", length(vnames)), vnames)

  for (yr in sort(unique(cs_mkts$year))) {
    for (tr in sort(unique(cs_mkts$tournament[cs_mkts$year == yr]))) {
      sub <- cs_mkts |> filter(year == yr, tournament == tr) |> arrange(match_date)
      rat_base <- get_ev_rat(tr, yr, use_kalman = use_kalman)
      tourn_m  <- all_m |> filter(year == yr, tournament == tr)
      is_dido  <- tr %in% DARTS_DEFAULTS$dido_tournaments

      for (j in seq_len(nrow(sub))) {
        r <- sub[j, ]
        lm_p <- get_lm(r$match_date, strict_wf = strict_wf)
        eta_per_3da <- max(0.08, lm_p$b_avg + 0.10 * lm_p$b_bt) * lm_p$eta_scale
        prior_t <- tourn_m |> filter(match_date < r$match_date)
        rat <- apply_live_mom_dido(rat_base, prior_t, is_dido = is_dido)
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

        eta0 <- lm_p$eta_scale * (
          lm_p$b_avg * (avg1 - avg2) + lm_p$b_bt * (bt1 - bt2) +
            lm_p$b_stg * (stg1 - stg2) + lm_p$b_cva * (cva1 - cva2) + lm_p$b_maj * (maj1 - maj2)
        )
        ft <- as.integer(r$first_to)
        b00 <- lm_p$b0
        msd0 <- lm_p$msd_sets * (3.0 / max(3.0, ft))^0.175
        ep0  <- (lm_p$ep_sc * eta_per_3da) * sqrt(sd1^2 + sd2^2)
        tb   <- (!is_dido) && (ft >= 4L)

        runners <- cs_raw |> filter(market_id == r$market_id)
        sc_keys <- paste0(runners$s1_txt, "-", runners$s2_txt)

        # Baseline SIDO scorelines (shared by WC across all variants!)
        sc_s0 <- prob_set_scorelines_hier(eta0, b00, sqrt(msd0^2 + ep0^2), 0.0, ft, 3L, tb)

        sc_map <- list()
        sc_map[["S0: Baseline (SIDO on WGP)"]] <- sc_s0
        if (!is_dido) {
          for (vn in vnames[-1]) sc_map[[vn]] <- sc_s0
        } else {
          sc_map[["D1: DIDO msd_only"]] <-
            prob_set_scorelines_hier(eta0, b00, sqrt((pars$d1_mm * msd0)^2 + ep0^2), 0.0, ft, 3L, FALSE)
          sc_map[["D2: DIDO eta_compress_only"]] <-
            prob_set_scorelines_hier(pars$d2_em * eta0, b00, sqrt(msd0^2 + (pars$d2_em * ep0)^2), 0.0, ft, 3L, FALSE)
          sc_map[["D3a: DIDO IndepSets (0-param rho=0)"]] <-
            prob_set_scorelines_hier(eta0, b00, ep0, msd0, ft, 3L, FALSE)
          sc_map[["D3b: DIDO VarDecomp (1-param rho)"]] <-
            prob_set_scorelines_hier(eta0, b00, sqrt(pars$d3b_rho * msd0^2 + ep0^2), sqrt((1 - pars$d3b_rho) * msd0^2), ft, 3L, FALSE)
          sc_map[["D3c: DIDO IndepSets + eta_mult"]] <-
            prob_set_scorelines_hier(pars$d3c_em * eta0, b00, pars$d3c_em * ep0, pars$d3c_ssd, ft, 3L, FALSE)
          sc_map[["D4: DIDO eta_mult + msd_mult"]] <-
            prob_set_scorelines_hier(pars$d4_em * eta0, b00, sqrt((pars$d4_mm * msd0)^2 + (pars$d4_em * ep0)^2), 0.0, ft, 3L, FALSE)
          sc_map[["D5: DIDO Full 3-param (eta+b0+msd)"]] <-
            prob_set_scorelines_hier(pars$d5_em * eta0, pars$d5_bm * b00, sqrt((pars$d5_mm * msd0)^2 + (pars$d5_em * ep0)^2), 0.0, ft, 3L, FALSE)
        }

        for (vn in vnames) {
          mp <- unname(sc_map[[vn]][sc_keys])
          mp <- mp / sum(mp)
          out_lists[[vn]][[length(out_lists[[vn]]) + 1L]] <- runners |>
            mutate(mod_p = mp, first_to = ft, tournament = tr, year = yr, match_date = r$match_date)
        }
      }
    }
  }
  lapply(out_lists, bind_rows)
}

ev_prod <- score_all_variants(strict_wf = FALSE, pars = pars_prod)
ev_wf   <- score_all_variants(strict_wf = TRUE,  pars = pars_wf)

# ------------------------------------------------------------------------------
# 6. Paired Bootstrap Evaluation (Close & Open, Tune <=2024 vs Holdout 2025-26)
# ------------------------------------------------------------------------------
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

eval_cs <- function(df_run, df_base, label, split_name, mkt = c("close", "open")) {
  mkt <- match.arg(mkt)
  p_col <- if (mkt == "close") "closing_fair_p" else "open_fair_p"
  ltp_col <- if (mkt == "close") "closing_ltp" else "open_ltp"
  if (mkt == "open") {
    valid_mids <- df_run |> group_by(market_id) |> summarise(ok = all(!is.na(open_fair_p)), .groups = "drop") |> filter(ok) |> pull(market_id)
    df_run <- df_run |> filter(market_id %in% valid_mids)
    df_base <- df_base |> filter(market_id %in% valid_mids)
  }

  mk <- df_run |>
    group_by(market_id) |>
    summarise(
      pm = mod_p[won == 1L][1],
      pk = .data[[p_col]][won == 1L][1],
      w_is_p1 = (s1_txt[won == 1L][1] > s2_txt[won == 1L][1]),
      p_win_mod = sum(mod_p[(s1_txt > s2_txt) == w_is_p1]),
      p_win_mkt = sum(.data[[p_col]][(s1_txt > s2_txt) == w_is_p1]),
      .groups = "drop"
    ) |>
    mutate(
      ll_mod = -log(pmax(1e-6, pm)),
      ll_mkt = -log(pmax(1e-6, pk)),
      ll_cond_mod = -log(pmax(1e-6, pm / pmax(1e-6, p_win_mod))),
      ll_cond_mkt = -log(pmax(1e-6, pk / pmax(1e-6, p_win_mkt)))
    )
  mk_b <- df_base |>
    group_by(market_id) |>
    summarise(ll_base = -log(pmax(1e-6, mod_p[won == 1L][1])), .groups = "drop")
  mk <- mk |> inner_join(mk_b, by = "market_id")

  b_mkt  <- boot_paired(mk$ll_mod - mk$ll_mkt)
  b_base <- boot_paired(mk$ll_mod - mk$ll_base)
  b_cond <- boot_paired(mk$ll_cond_mod - mk$ll_cond_mkt)

  bets <- df_run |> filter(!is.na(.data[[ltp_col]]), .data[[ltp_col]] > 1.01, .data[[ltp_col]] <= 8.0, (mod_p - .data[[p_col]]) > 0.03)
  pnl <- ifelse(bets$won == 1L, (bets[[ltp_col]] - 1) * 0.98, -1)
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  tibble::tibble(
    Split = split_name, Mkt = toupper(mkt), Model = label, n = nrow(mk),
    mod_ll = mean(mk$ll_mod), mkt_ll = mean(mk$ll_mkt),
    dll_mkt = b_mkt$est, ci_lo = b_mkt$lo, ci_hi = b_mkt$hi, p_mkt = b_mkt$p_val,
    d_cond = b_cond$est,
    dll_base = b_base$est, b_lo = b_base$lo, b_hi = b_base$hi, p_base = b_base$p_val,
    bets8 = length(pnl), roi8 = roi8
  )
}

slices <- list(
  "TUNE <=2024 WGP (n=38)"       = function(d) d |> filter(year < HOLDOUT_YEAR, tournament == "world-grand-prix"),
  "TUNE <=2024 ALL CS (n=125)"   = function(d) d |> filter(year < HOLDOUT_YEAR),
  "HOLDOUT 2025-26 WGP (n=25)"   = function(d) d |> filter(year >= HOLDOUT_YEAR, tournament == "world-grand-prix"),
  "HOLDOUT 2025-26 ALL CS (n=142)" = function(d) d |> filter(year >= HOLDOUT_YEAR),
  "ALL 2021-26 WGP (n=63)"       = function(d) d |> filter(tournament == "world-grand-prix"),
  "ALL 2021-26 ALL CS (n=267)"   = function(d) d
)

fmt_c <- function(tb) {
  tb |> transmute(
    Model, n,
    ModLL = sprintf("%.4f", mod_ll),
    MktLL = sprintf("%.4f", mkt_ll),
    dMkt  = sprintf("%+.4f", dll_mkt),
    CI_Mkt = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
    pMkt  = sprintf("%.3f", p_mkt),
    dCond = sprintf("%+.4f", d_cond),
    dBase = sprintf("%+.4f", dll_base),
    pBase = sprintf("%.3f", p_base),
    B8    = bets8,
    ROI8  = if_else(is.finite(roi8), sprintf("%+.1f%%", roi8), "NA")
  )
}

all_res <- list()
for (eng in list(list(name = "PROD-KALMAN", ev = ev_prod), list(name = "STRICT-WF", ev = ev_wf))) {
  base_df <- eng$ev[[1L]]
  for (sl in names(slices)) {
    for (mk in c("close", "open")) {
      tb <- bind_rows(lapply(names(eng$ev), function(vn) {
        eval_cs(slices[[sl]](eng$ev[[vn]]), slices[[sl]](base_df), vn, paste0(eng$name, " | ", sl), mk)
      }))
      all_res[[length(all_res) + 1L]] <- tb
      if (eng$name == "PROD-KALMAN" || grepl("HOLDOUT", sl)) {
        cat(sprintf("\n==================== CS %s | %s | BETFAIR %s ====================\n", eng$name, sl, toupper(mk)))
        print(as.data.frame(fmt_c(tb)), row.names = FALSE, right = FALSE)
      }
    }
  }
}

write_parquet(bind_rows(all_res), file.path(out_dir, "overnight_correct_score_dido.parquet"))
cli_alert_success("Saved -> data-raw/output/overnight_correct_score_dido.parquet")
