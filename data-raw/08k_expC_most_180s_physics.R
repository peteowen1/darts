# ==============================================================================
# 08k_expC_most_180s_physics.R
# Experiment C: Strictly Leak-Free Most 180s Physics Tests (2024-2026 BF Close)
#
# Tests strictly < match_date causal features on top of Coupled NB-GH Most-180s:
#   C0: Baseline Coupled NB-GH (two-horizon 60d/240d decayed rate_180_per_leg
#       with skill-conditioned EB prior + shipped predict_most_180s_coupled())
#   C1a: Slow-Decay 180s-per-Leg Residual Relative to Fast 3DA
#        (separates fast 30d/150d 3DA form from slow 365d structural 180-vs-3DA
#         rate, fitted strictly on < test_start PBP matches via Poisson GLM!)
#   C1b: + T19 Switching / Cover-Shot Tendency (171/174/177 treble-switch share
#        & 180/140+ ratio residual from 1.37M DartConnect PBP visits, fitted
#        strictly on < test_start PBP matches — ZERO Betfair odds!)
#   C2:  Format-Specific (Leg-Play vs WC Sets vs WGP DIDO) Dispersion & Stage
#        Multipliers (k_disp, stage_m, sd_form), fitted strictly on < test_start
#        actual 3-way match outcomes (won_role — ZERO Betfair odds!)
#   C3:  Combined C1b + C2
#
# Anti-Leakage Protocol:
#   - Strict TUNE (< 2025-07-01) -> lock all parameters -> ONE-SHOT UNTOUCHED
#     HOLDOUT (>= 2025-07-01) evaluation!
#   - Full 12-fold expanding quarterly WF (2024-Q1 .. 2026-Q4): every fold
#     refits PBP Poisson rate model & format dispersion strictly on < test_start!
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(parallel)
  library(cli)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")
HOLDOUT_DATE <- as.Date("2025-07-01")

# ------------------------------------------------------------------------------
# 1. Load match archive, PBP visits/metrics, and Betfair MOST_180S markets
# ------------------------------------------------------------------------------
cli_h1("1. Loading match archive, PBP visits/metrics, and Betfair MOST_180S markets")

bf_p   <- read_parquet(file.path(cache_dir, "betfair_historic_props_closing.parquet"))
all_m  <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m  <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
visits <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
wf_fp  <- read_parquet(file.path(out_dir, "strict_wf_fold_params.parquet"))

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
  mutate(.src_pri = if_else(source == "mastercaller", 1L, 2L),
         .pair_lo = pmin(p1_key, p2_key), .pair_hi = pmax(p1_key, p2_key),
         .sc_hi = pmax(p1_score, p2_score), .sc_lo = pmin(p1_score, p2_score)) |>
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

m180_raw <- bf_p |>
  filter(market_type == "MOST_180S", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.20) |>
  group_by(market_id) |> filter(n() == 3L, sum(won) == 1L) |> ungroup()

ev_180 <- parse_event_pair(m180_raw$event_name)
m180_mkts <- bind_cols(m180_raw, ev_180) |>
  mutate(
    is_tie = grepl("tie|draw", runner_name, ignore.case = TRUE),
    role = case_when(is_tie ~ "tie", player_key == ev_p1_key ~ "p1",
                     player_key == ev_p2_key ~ "p2", TRUE ~ NA_character_)
  ) |>
  filter(!is.na(role)) |>
  group_by(market_id) |>
  filter(n() == 3L, setequal(role, c("p1", "p2", "tie"))) |>
  summarise(
    bf_date = first(as.Date(match_date)), event_name = first(event_name),
    k1 = first(ev_p1_key), k2 = first(ev_p2_key),
    k_lo = min(first(ev_p1_key), first(ev_p2_key)),
    k_hi = max(first(ev_p1_key), first(ev_p2_key)),
    bf_p1 = closing_fair_p[role == "p1"], bf_p2 = closing_fair_p[role == "p2"],
    bf_tie = closing_fair_p[role == "tie"],
    ltp_1 = closing_ltp[role == "p1"], ltp_2 = closing_ltp[role == "p2"],
    ltp_tie = closing_ltp[role == "tie"],
    won_role = role[won == 1L][1], .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_lut <- all_m |>
  filter(!is.na(match_date), match_date >= as.Date("2024-02-15"), match_date <= as.Date("2026-12-31"),
         p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    first_to = pmax(p1_score, p2_score)
  ) |>
  select(match_id, match_date, tier, tournament, is_sets, first_to, pair_key)

m180_j <- m180_mkts |>
  inner_join(m_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  mutate(
    is_dido = tournament %in% DARTS_DEFAULTS$dido_tournaments,
    fmt = case_when(is_dido ~ "WGP_DIDO", is_sets ~ "WC_SETS", TRUE ~ "LEG_PLAY"),
    split = if_else(match_date < HOLDOUT_DATE, "TUNE", "HOLDOUT")
  ) |>
  arrange(match_date, market_id)

cli_alert_success("Matched {nrow(m180_j)} Betfair MOST_180S markets (2024-02-15..2026-11): TUNE={sum(m180_j$split=='TUNE')}, HOLDOUT={sum(m180_j$split=='HOLDOUT')}")
print(m180_j |> count(split, fmt))

# ------------------------------------------------------------------------------
# 2. Build per-(match_id, player_key) T19 cover-shot & 180s summary from 1.37M visits
# ------------------------------------------------------------------------------
cli_h1("2. Extracting per-match T19 cover-shot & 180s features from 1.37M PBP visits")

v_dt <- as.data.table(visits)[!is.na(score_before) & score_before > 170L & !is.na(turn_score)]
v_per_m <- v_dt[, .(
  n_sv_v     = .N,
  n_180_v    = sum(turn_score == 180L),
  n_17x_t19  = sum(turn_score %in% c(177L, 174L, 171L)),
  n_13x_t19  = sum(turn_score %in% c(137L, 134L, 133L, 131L)),
  n_low_t19  = sum(turn_score %in% c(95L, 57L))
), by = .(match_id, player_key)]

pbp_dt <- as.data.table(pbp_m)[!is.na(match_date) & !is.na(legs_played) & legs_played > 0]
pbp_dt <- merge(pbp_dt[, .(match_id, player_key, match_date = as.Date(match_date),
                           legs_played, n_scoring_visits, n_180, n_140_plus, pbp_3da)],
                v_per_m, by = c("match_id", "player_key"), all.x = TRUE)
pbp_dt[is.na(n_17x_t19), `:=`(n_sv_v = n_scoring_visits, n_180_v = n_180, n_17x_t19 = 0L, n_13x_t19 = 0L, n_low_t19 = 0L)]
setkey(pbp_dt, player_key, match_date)
cli_alert_success("Prepared {nrow(pbp_dt)} player-match PBP + T19 cover-shot rows")

# ------------------------------------------------------------------------------
# 3. Get strictly daily pre-match ratings (as_of_date = match_date - 1) for all
#    MOST_180S test dates (reusing v6_daily_2024_2026.parquet where available!)
# ------------------------------------------------------------------------------
cli_h1("3. Computing/loading fresh daily pre-match ratings (as_of_date = d - 1) for MOST_180S")

daily_180_fp <- file.path(out_dir, "expC_daily_ratings_180s.parquet")
if (file.exists(daily_180_fp)) {
  rat_180 <- read_parquet(daily_180_fp)
  cli_alert_success("Loaded cached daily ratings for MOST_180S ({nrow(rat_180)} player-dates)")
} else {
  t_r <- proc.time()[[3]]
  need_by_d <- split(m180_j |> select(match_date, k1, k2), m180_j$match_date)
  d_list <- rev(names(need_by_d))
  n_cores <- max(1L, min(4L, parallel::detectCores(logical = FALSE) - 1L))
  compute_one_d <- function(d_chr, all_m_in, pbp_m_in, keys_needed) {
    d <- as.Date(d_chr)
    rat <- estimate_player_ratings(all_m_in, match_pbp = pbp_m_in, as_of_date = d - 1L,
                                   include_elo = FALSE, use_kalman = FALSE)
    rat |> filter(player_key %in% keys_needed) |>
      transmute(match_date = d, player_key, avg_skill = avg_skill_2h, bt_theta,
                vol_sd = vol_sd_3da, rating_sd, n_matches)
  }
  cl <- parallel::makeCluster(n_cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, c("pkg_root", "all_m", "pbp_m", "need_by_d", "compute_one_d"), envir = environment())
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({ library(dplyr); library(data.table); data.table::setDTthreads(1L); devtools::load_all(pkg_root, quiet = TRUE) })
  })
  parts <- parallel::parLapplyLB(cl, d_list, function(d_chr) {
    sub <- need_by_d[[d_chr]]
    compute_one_d(d_chr, all_m, pbp_m, unique(c(sub$k1, sub$k2)))
  })
  parallel::stopCluster(cl)
  on.exit(NULL)
  rat_180 <- bind_rows(parts) |> arrange(match_date, player_key)
  write_parquet(rat_180, daily_180_fp)
  cli_alert_success("Computed & cached daily ratings for {length(d_list)} dates in {round(proc.time()[[3]] - t_r, 1)}s")
}

# Attach daily causal ratings + fold causal leg-model params (b0, b_avg, b_bt, eta_scale, msd)
m180_df <- m180_j |>
  left_join(rat_180 |> rename(k1 = player_key, avg1 = avg_skill, bt1 = bt_theta, vol1 = vol_sd, sd1 = rating_sd, n1 = n_matches),
            by = c("match_date", "k1")) |>
  left_join(rat_180 |> rename(k2 = player_key, avg2 = avg_skill, bt2 = bt_theta, vol2 = vol_sd, sd2 = rating_sd, n2 = n_matches),
            by = c("match_date", "k2")) |>
  mutate(
    avg1 = coalesce(avg1, 83.0), avg2 = coalesce(avg2, 83.0),
    bt1  = coalesce(bt1, -0.35), bt2  = coalesce(bt2, -0.35),
    vol1 = coalesce(vol1, 5.8),  vol2 = coalesce(vol2, 5.8),
    sd1  = coalesce(sd1, 4.5),   sd2  = coalesce(sd2, 4.5),
    vol_mult = sqrt(0.5 * (vol1^2 + vol2^2)) / 5.8
  )

# Assign each match its strictly causal quarterly fold leg-model params from wf_fp
m180_df$fold <- NA_character_
m180_df$b0_f <- 0.51
m180_df$eta_f <- 0.0
m180_df$msd_f <- 0.25
for (fi in seq_len(nrow(wf_fp))) {
  fp <- wf_fp[fi, ]
  idx <- which(m180_df$match_date >= fp$test_start & m180_df$match_date < fp$test_end)
  if (length(idx) == 0L) next
  m180_df$fold[idx]  <- fp$fold
  m180_df$b0_f[idx]  <- fp$b0
  m180_df$eta_f[idx] <- fp$eta_scale * (fp$b_avg * (m180_df$avg1[idx] - m180_df$avg2[idx]) +
                                          fp$b_bt * (m180_df$bt1[idx] - m180_df$bt2[idx]))
  m180_df$msd_f[idx] <- ifelse(m180_df$is_sets[idx], max(0.20, fp$msd_sets), max(0.20, fp$msd_legs))
}

# ------------------------------------------------------------------------------
# 4. Compute strictly < match_date causal 180s & T19 switching features for
#    BOTH PBP training matches AND all Betfair MOST_180S test matches!
# ------------------------------------------------------------------------------
cli_h1("4. Computing strictly < match_date causal 180s & T19 cover-shot features")

# Pre-split pbp_dt by player_key for instant lookup
pbp_map <- split(pbp_dt, by = "player_key", keep.by = FALSE)

# Function: for a player_key & date d, compute strictly < d causal 180s stats
# at BOTH fast two-horizon (60d/240d) AND slow structural horizon (365d)!
get_player_180_feats <- function(pk, d) {
  h <- pbp_map[[pk]]
  if (is.null(h) || nrow(h) == 0L) {
    return(c(w_legs_fast = 0, w_180_fast = 0, w_legs_slow = 0, w_180_slow = 0,
             w_sv_slow = 0, w_140p_slow = 0, w_17x_slow = 0, w_t19_all = 0,
             raw_sv = 0, max_d = -Inf))
  }
  idx <- which(h$match_date < d)
  if (length(idx) == 0L) {
    return(c(w_legs_fast = 0, w_180_fast = 0, w_legs_slow = 0, w_180_slow = 0,
             w_sv_slow = 0, w_140p_slow = 0, w_17x_slow = 0, w_t19_all = 0,
             raw_sv = 0, max_d = -Inf))
  }
  hh <- h[idx]
  da <- as.numeric(d - hh$match_date)
  wf <- 0.50 * 0.5^(da / 60.0) + 0.50 * 0.5^(da / 240.0)
  ws <- 0.5^(da / 365.0)
  c(
    w_legs_fast = sum(wf * hh$legs_played),
    w_180_fast  = sum(wf * hh$n_180),
    w_legs_slow = sum(ws * hh$legs_played),
    w_180_slow  = sum(ws * hh$n_180),
    w_sv_slow   = sum(ws * hh$n_scoring_visits),
    w_140p_slow = sum(ws * hh$n_140_plus),
    w_17x_slow  = sum(ws * hh$n_17x_t19),
    w_t19_all   = sum(ws * (hh$n_17x_t19 + hh$n_13x_t19 + hh$n_low_t19)),
    raw_sv      = sum(hh$n_scoring_visits),
    max_d       = as.numeric(max(hh$match_date))
  )
}

# Compute for all m180_df rows (both players)
n_m <- nrow(m180_df)
f1_mat <- matrix(0, nrow = n_m, ncol = 10L)
f2_mat <- matrix(0, nrow = n_m, ncol = 10L)
max_leak <- -Inf
for (i in seq_len(n_m)) {
  d_i <- m180_df$match_date[i]
  a1  <- get_player_180_feats(m180_df$k1[i], d_i)
  a2  <- get_player_180_feats(m180_df$k2[i], d_i)
  if (is.finite(a1[10])) max_leak <- max(max_leak, a1[10] - as.numeric(d_i))
  if (is.finite(a2[10])) max_leak <- max(max_leak, a2[10] - as.numeric(d_i))
  f1_mat[i, ] <- a1
  f2_mat[i, ] <- a2
}
stopifnot(max_leak <= -1.0) # ZERO same-day or future PBP leakage!
colnames(f1_mat) <- paste0("p1_", c("wl_f","w180_f","wl_s","w180_s","wsv_s","w140_s","w17x_s","wt19_s","raw_sv","max_d"))
colnames(f2_mat) <- paste0("p2_", c("wl_f","w180_f","wl_s","w180_s","wsv_s","w140_s","w17x_s","wt19_s","raw_sv","max_d"))
m180_df <- bind_cols(m180_df, as_tibble(f1_mat[, 1:9]), as_tibble(f2_mat[, 1:9])) |>
  mutate(min_pbp_v = pmin(p1_raw_sv, p2_raw_sv))

# Build strictly causal PBP training table (one row per player-match in pbp_dt >= 2024-04-01)
# to fit the Poisson 180s-per-leg rate model (C1a & C1b) strictly on < test_start PBP data (ZERO Betfair odds!)
cli_alert_info("Building strictly causal PBP player-match feature pool for Poisson rate fitting...")
pbp_eval <- pbp_dt[match_date >= as.Date("2024-04-01")]
# Compute running cumulative slow-decay/fast-decay causal stats per player directly via sorted group pass (O(N), ~0.5s!)
pbp_sorted <- copy(pbp_dt)[order(player_key, match_date, match_id)]
# Strictly < match_date: aggregate by (player_key, match_date) first so same-day matches NEVER leak!
pbp_daily <- pbp_sorted[, .(
  legs = sum(legs_played), n180 = sum(n_180), sv = sum(n_scoring_visits),
  n140 = sum(n_140_plus), n17x = sum(n_17x_t19),
  w_3da = sum(pbp_3da * legs_played, na.rm = TRUE),
  w_3da_den = sum(fifelse(is.finite(pbp_3da), legs_played, 0))
), by = .(player_key, match_date)]
setorder(pbp_daily, player_key, match_date)

# Exact recursive exponential decay across calendar days strictly < match_date
pbp_daily[, `:=`(
  pre_wl_f = 0, pre_w180_f = 0, pre_wl_s = 0, pre_w180_s = 0,
  pre_w140_s = 0, pre_w17x_s = 0, pre_avg = NA_real_
)]
# Vectorized per-player recursion
pbp_daily <- pbp_daily[, {
  m <- .N
  wl_f1 <- numeric(m); wl_f2 <- numeric(m); w180_f1 <- numeric(m); w180_f2 <- numeric(m)
  wl_s  <- numeric(m); w180_s <- numeric(m); w140_s <- numeric(m); w17x_s <- numeric(m)
  a_num <- numeric(m); a_den  <- numeric(m)
  out_wl_f <- numeric(m); out_w180_f <- numeric(m); out_wl_s <- numeric(m); out_w180_s <- numeric(m)
  out_w140_s <- numeric(m); out_w17x_s <- numeric(m); out_avg <- rep(NA_real_, m)
  d_num <- as.numeric(match_date)
  for (k in seq_len(m)) {
    if (k > 1L) {
      dd <- d_num[k] - d_num[k - 1L]
      df1 <- 0.5^(dd / 60.0); df2 <- 0.5^(dd / 240.0); ds <- 0.5^(dd / 365.0); da1 <- 0.5^(dd / 150.0)
      wl_f1[k]   <- wl_f1[k - 1L]   * df1
      wl_f2[k]   <- wl_f2[k - 1L]   * df2
      w180_f1[k] <- w180_f1[k - 1L] * df1
      w180_f2[k] <- w180_f2[k - 1L] * df2
      wl_s[k]    <- wl_s[k - 1L]    * ds
      w180_s[k]  <- w180_s[k - 1L]  * ds
      w140_s[k]  <- w140_s[k - 1L]  * ds
      w17x_s[k]  <- w17x_s[k - 1L]  * ds
      a_num[k]   <- a_num[k - 1L]   * da1
      a_den[k]   <- a_den[k - 1L]   * da1
    }
    # Record strictly pre-date values BEFORE adding day k!
    out_wl_f[k]   <- 0.5 * (wl_f1[k] + wl_f2[k])
    out_w180_f[k] <- 0.5 * (w180_f1[k] + w180_f2[k])
    out_wl_s[k]   <- wl_s[k]
    out_w180_s[k] <- w180_s[k]
    out_w140_s[k] <- w140_s[k]
    out_w17x_s[k] <- w17x_s[k]
    out_avg[k]    <- if (a_den[k] > 0) (a_num[k] + 40 * 88.0) / (a_den[k] + 40) else 88.0
    # Update with day k
    wl_f1[k]   <- wl_f1[k]   + legs[k]; wl_f2[k]   <- wl_f2[k]   + legs[k]
    w180_f1[k] <- w180_f1[k] + n180[k]; w180_f2[k] <- w180_f2[k] + n180[k]
    wl_s[k]    <- wl_s[k]    + legs[k]; w180_s[k]  <- w180_s[k]  + n180[k]
    w140_s[k]  <- w140_s[k]  + n140[k]; w17x_s[k]  <- w17x_s[k]  + n17x[k]
    a_num[k]   <- a_num[k]   + w_3da[k]; a_den[k]  <- a_den[k]   + w_3da_den[k]
  }
  .(match_date = match_date, legs = legs, n180 = n180,
    pre_wl_f = out_wl_f, pre_w180_f = out_w180_f, pre_wl_s = out_wl_s, pre_w180_s = out_w180_s,
    pre_w140_s = out_w140_s, pre_w17x_s = out_w17x_s, pre_avg = out_avg)
}, by = player_key]

# ------------------------------------------------------------------------------
# 5. Strictly Causal 180s-per-Leg Rate Estimator (C0 vs C1a vs C1b)
#    All rate parameters fitted STRICTLY on pbp_daily[match_date < cutoff_date]
#    (ZERO Betfair odds!)
# ------------------------------------------------------------------------------
fit_pbp_rate_model <- function(cutoff_date) {
  tr <- pbp_daily[match_date < cutoff_date & legs > 0]
  if (nrow(tr) < 500L) {
    return(list(
      pr_a = -4.2, pr_b = 0.030, n0_f = 45.0, n0_s = 60.0,
      b_c1a = c(int = 0, avg = 0, res = 1),
      b_c1b = c(int = 0, avg = 0, res = 1, t17x = 0, r180_140 = 0),
      fitted = FALSE
    ))
  }
  # Step 1: Skill-conditioned baseline log-rate prior E[r180_per_leg | avg_skill]
  m_pr <- glm(n180 ~ offset(log(legs)) + pre_avg, data = tr, family = poisson())
  pr_a <- unname(coef(m_pr)[1]); pr_b <- unname(coef(m_pr)[2])
  pr_rate <- exp(pr_a + pr_b * tr$pre_avg)

  # Step 2: Construct slow-decay EB residual vs 3DA & T19 cover-shot indices on tr
  n0_s <- 60.0
  eb_slow   <- (tr$pre_w180_s + n0_s * pr_rate) / (tr$pre_wl_s + n0_s)
  log_pr    <- log(pmax(0.01, pr_rate))
  res_180   <- log(pmax(0.01, eb_slow)) - log_pr
  # T19 treble-switch share: 171/174/177 / (180 + 171/174/177), EB shrunk toward tour mean (~0.105)
  t17x_base <- sum(tr$pre_w17x_s) / max(1, sum(tr$pre_w180_s + tr$pre_w17x_s))
  t17x_shr  <- (tr$pre_w17x_s + 15.0 * t17x_base) / (tr$pre_w180_s + tr$pre_w17x_s + 15.0) - t17x_base
  # 180-per-140+ commitment ratio, EB shrunk toward tour mean (~0.24)
  r140_base <- sum(tr$pre_w180_s) / max(1, sum(tr$pre_w140_s))
  r140_shr  <- (tr$pre_w180_s + 30.0 * r140_base) / (tr$pre_w140_s + 30.0) - r140_base

  tr_fit <- tr[pre_wl_s >= 5]
  idx_f  <- which(tr$pre_wl_s >= 5)
  fit_df <- data.frame(
    n180 = tr_fit$n180, legs = tr_fit$legs,
    log_pr = log_pr[idx_f], res_180 = res_180[idx_f],
    t17x_shr = t17x_shr[idx_f], r140_shr = r140_shr[idx_f]
  )
  m_c1a <- glm(n180 ~ offset(log(legs) + log_pr) + res_180, data = fit_df, family = poisson())
  m_c1b <- glm(n180 ~ offset(log(legs) + log_pr) + res_180 + t17x_shr + r140_shr, data = fit_df, family = poisson())

  list(
    pr_a = pr_a, pr_b = pr_b, n0_f = 45.0, n0_s = n0_s,
    t17x_base = t17x_base, r140_base = r140_base,
    c1a_cf = coef(m_c1a), c1b_cf = coef(m_c1b),
    c1b_sm = summary(m_c1b)$coefficients,
    fitted = TRUE
  )
}

predict_player_rates <- function(rmod, avg, wl_f, w180_f, wl_s, w180_s, w140_s, w17x_s, mode = c("C0", "C1a", "C1b")) {
  mode <- match.arg(mode)
  pr_rate <- pmin(0.60, pmax(0.03, exp(rmod$pr_a + rmod$pr_b * avg)))
  if (mode == "C0" || !isTRUE(rmod$fitted)) {
    return((w180_f + rmod$n0_f * pr_rate) / (wl_f + rmod$n0_f))
  }
  eb_slow  <- (w180_s + rmod$n0_s * pr_rate) / (wl_s + rmod$n0_s)
  log_pr   <- log(pr_rate)
  res_180  <- log(pmax(0.01, eb_slow)) - log_pr
  if (mode == "C1a") {
    cf <- rmod$c1a_cf
    return(pmin(0.65, pmax(0.02, exp(log_pr + cf[1] + cf["res_180"] * res_180))))
  }
  t17x_shr <- (w17x_s + 15.0 * rmod$t17x_base) / (w180_s + w17x_s + 15.0) - rmod$t17x_base
  r140_shr <- (w180_s + 30.0 * rmod$r140_base) / (w140_s + 30.0) - rmod$r140_base
  cf <- rmod$c1b_cf
  pmin(0.65, pmax(0.02, exp(log_pr + cf[1] + cf["res_180"] * res_180 +
                              cf["t17x_shr"] * t17x_shr + cf["r140_shr"] * r140_shr)))
}

# Print TUNE-ONLY (< 2025-07-01) PBP Poisson GLM coefficients (ZERO Betfair odds!)
rmod_tune <- fit_pbp_rate_model(HOLDOUT_DATE)
cat("\n=== TUNE-ONLY (< 2025-07-01) PBP Poisson Rate Model Coefficients (ZERO Betfair odds!) ===\n")
cat(sprintf("  Skill prior: log(rate_180_per_leg) = %.4f + %.4f * avg_skill\n", rmod_tune$pr_a, rmod_tune$pr_b))
print(rmod_tune$c1b_sm)

# ------------------------------------------------------------------------------
# 6. Format-Specific (Legs vs WC Sets vs WGP DIDO) Dispersion & Stage Calibrator
#    Fitted strictly on < cutoff_date ACTUAL 3-way outcomes (won_role, ZERO BF odds!)
# ------------------------------------------------------------------------------
score_most_180s_rows <- function(df, r1_vec, r2_vec, fmt_params) {
  n <- nrow(df)
  p1 <- numeric(n); pt <- numeric(n); p2 <- numeric(n)
  for (i in seq_len(n)) {
    fm <- df$fmt[i]
    fp <- fmt_params[[fm]]
    out <- predict_most_180s_coupled(
      rate1_per_leg = r1_vec[i],
      rate2_per_leg = r2_vec[i],
      eta_skill     = df$eta_f[i],
      b0            = df$b0_f[i],
      first_to      = df$first_to[i],
      is_sets       = isTRUE(df$is_sets[i]),
      double_in     = isTRUE(df$is_dido[i]),
      wgp_mult      = if (fm == "WGP_DIDO") fp$stage_m else 0.52,
      wc_sets_mult  = if (fm == "WC_SETS")  fp$stage_m else 0.72,
      match_form_sd = fp$form_sd,
      sd_sets_mult  = 1.0,
      vol_mult      = df$vol_mult[i],
      k_disp        = fp$k_disp
    )
    # Note: for LEG_PLAY, apply stage_m directly to r1/r2 since predict_most_180s_coupled hardcodes 1.0 for legs!
    if (fm == "LEG_PLAY" && abs(fp$stage_m - 1.0) > 1e-6) {
      out <- predict_most_180s_coupled(
        rate1_per_leg = r1_vec[i] * fp$stage_m,
        rate2_per_leg = r2_vec[i] * fp$stage_m,
        eta_skill     = df$eta_f[i],
        b0            = df$b0_f[i],
        first_to      = df$first_to[i],
        is_sets       = FALSE,
        double_in     = FALSE,
        match_form_sd = fp$form_sd,
        sd_sets_mult  = 1.0,
        vol_mult      = df$vol_mult[i],
        k_disp        = fp$k_disp
      )
    }
    p1[i] <- out[["p_most_180_1"]]
    pt[i] <- out[["p_most_180_tie"]]
    p2[i] <- out[["p_most_180_2"]]
  }
  tibble::tibble(mod_p1 = p1, mod_tie = pt, mod_p2 = p2)
}

DEFAULT_FMT_PARAMS <- list(
  LEG_PLAY = list(stage_m = 1.00, k_disp = 7.5,  form_sd = 0.25),
  WC_SETS  = list(stage_m = 0.72, k_disp = 30.0, form_sd = 0.15),
  WGP_DIDO = list(stage_m = 0.52, k_disp = 30.0, form_sd = 0.25)
)

fit_format_dispersion <- function(df_tr, r1_tr, r2_tr, reg_w = 2.0) {
  out_p <- DEFAULT_FMT_PARAMS
  for (fm in c("LEG_PLAY", "WC_SETS", "WGP_DIDO")) {
    idx <- which(df_tr$fmt == fm)
    if (length(idx) < 15L) next
    sub <- df_tr[idx, ]
    r1s <- r1_tr[idx]; r2s <- r2_tr[idx]
    wr  <- sub$won_role
    def <- DEFAULT_FMT_PARAMS[[fm]]

    # Grid search over clean physically-interpretable grid (avoids noisy Nelder-Mead local minima!)
    sm_grid <- if (fm == "WGP_DIDO") c(0.40, 0.50, 0.60, 0.75) else if (fm == "WC_SETS") c(0.70, 0.85, 1.00, 1.15) else c(0.85, 1.00, 1.15, 1.30)
    kd_grid <- c(5.0, 10.0, 20.0, 50.0, 200.0) # 200.0 ~= pure Poisson!
    sd_grid <- c(0.05, 0.15, 0.25, 0.35)

    best_loss <- Inf
    best_cfg  <- def
    for (sm in sm_grid) {
      for (kd in kd_grid) {
        for (fsd in sd_grid) {
          tmp_fp <- out_p
          tmp_fp[[fm]] <- list(stage_m = sm, k_disp = kd, form_sd = fsd)
          pr <- score_most_180s_rows(sub, r1s, r2s, tmp_fp)
          pw <- ifelse(wr == "p1", pr$mod_p1, ifelse(wr == "p2", pr$mod_p2, pr$mod_tie))
          nll <- -sum(log(pmax(1e-6, pw)))
          # Mild shrinkage toward default on small samples
          pen <- reg_w * ((sm - def$stage_m)^2 / 0.10 + (log(kd) - log(def$k_disp))^2 / 4.0 + (fsd - def$form_sd)^2 / 0.04)
          if (nll + pen < best_loss) {
            best_loss <- nll + pen
            best_cfg  <- list(stage_m = sm, k_disp = kd, form_sd = fsd)
          }
        }
      }
    }
    out_p[[fm]] <- best_cfg
  }
  out_p
}

# ------------------------------------------------------------------------------
# 7. Run Strict TUNE (< 2025-07-01) -> ONE-SHOT HOLDOUT (>= 2025-07-01)
#    AND Full 12-Fold Expanding Quarterly WF (2024-Q1 .. 2026-Q4)!
# ------------------------------------------------------------------------------
cli_h1("5. Fitting TUNE (<2025-07-01) models & evaluating ONE-SHOT Holdout + 12-Fold WF")

idx_tune <- which(m180_df$match_date < HOLDOUT_DATE)
idx_hold <- which(m180_df$match_date >= HOLDOUT_DATE)

# Compute TUNE-locked rates for C0, C1a, C1b across all rows (using rmod_tune fitted strictly < 2025-07-01)
get_rates_for_df <- function(df, rmod, mode) {
  r1 <- predict_player_rates(rmod, df$avg1, df$p1_wl_f, df$p1_w180_f, df$p1_wl_s, df$p1_w180_s, df$p1_w140_s, df$p1_w17x_s, mode)
  r2 <- predict_player_rates(rmod, df$avg2, df$p2_wl_f, df$p2_w180_f, df$p2_wl_s, df$p2_w180_s, df$p2_w140_s, df$p2_w17x_s, mode)
  list(r1 = r1, r2 = r2)
}

rt_c0_lk  <- get_rates_for_df(m180_df, rmod_tune, "C0")
rt_c1a_lk <- get_rates_for_df(m180_df, rmod_tune, "C1a")
rt_c1b_lk <- get_rates_for_df(m180_df, rmod_tune, "C1b")

# Fit format-specific dispersion strictly on TUNE (< 2025-07-01) actual 3-way outcomes!
fp_c2_lk <- fit_format_dispersion(m180_df[idx_tune, ], rt_c0_lk$r1[idx_tune],  rt_c0_lk$r2[idx_tune])
fp_c3_lk <- fit_format_dispersion(m180_df[idx_tune, ], rt_c1b_lk$r1[idx_tune], rt_c1b_lk$r2[idx_tune])

cat("\nTUNE-Locked (< 2025-07-01) Format Dispersion & Stage Multipliers (ZERO Betfair odds!):\n")
for (fm in c("LEG_PLAY", "WC_SETS", "WGP_DIDO")) {
  d0 <- DEFAULT_FMT_PARAMS[[fm]]; d2 <- fp_c2_lk[[fm]]; d3 <- fp_c3_lk[[fm]]
  cat(sprintf("  %-9s | Default: m=%.2f k=%5.1f sd=%.2f | C2(C0): m=%.2f k=%5.1f sd=%.2f | C3(C1b): m=%.2f k=%5.1f sd=%.2f\n",
              fm, d0$stage_m, d0$k_disp, d0$form_sd, d2$stage_m, d2$k_disp, d2$form_sd, d3$stage_m, d3$k_disp, d3$form_sd))
}

# Score TUNE & ONE-SHOT HOLDOUT (locked < 2025-07-01 parameters)
preds_lk <- list(
  "C0: Baseline Coupled NB-GH (Shipped)"       = score_most_180s_rows(m180_df, rt_c0_lk$r1,  rt_c0_lk$r2,  DEFAULT_FMT_PARAMS),
  "C1a: Slow-Decay 180s-vs-3DA Residual"       = score_most_180s_rows(m180_df, rt_c1a_lk$r1, rt_c1a_lk$r2, DEFAULT_FMT_PARAMS),
  "C1b: +T19 Switching & 180/140+ Style"       = score_most_180s_rows(m180_df, rt_c1b_lk$r1, rt_c1b_lk$r2, DEFAULT_FMT_PARAMS),
  "C2: Format-Specific Dispersion (on C0)"     = score_most_180s_rows(m180_df, rt_c0_lk$r1,  rt_c0_lk$r2,  fp_c2_lk),
  "C3: Combined (C1b + Format Dispersion)"     = score_most_180s_rows(m180_df, rt_c1b_lk$r1, rt_c1b_lk$r2, fp_c3_lk)
)

# FULL 12-FOLD EXPANDING QUARTERLY WF (2024-Q1 .. 2026-Q4): refit BOTH PBP rate model AND format dispersion strictly < fold_start!
cli_alert_info("Running 12-fold expanding quarterly walk-forward refit (2024-Q1..2026-Q4)...")
fold_starts <- seq(as.Date("2024-01-01"), as.Date("2026-10-01"), by = "3 months")
preds_wf <- lapply(names(preds_lk), function(x) tibble::tibble(mod_p1 = rep(NA_real_, n_m), mod_tie = rep(NA_real_, n_m), mod_p2 = rep(NA_real_, n_m)))
names(preds_wf) <- names(preds_lk)

for (fi in seq_along(fold_starts)) {
  t_s <- fold_starts[fi]
  t_e <- if (fi < length(fold_starts)) fold_starts[fi + 1L] else as.Date("2027-01-01")
  idx_te <- which(m180_df$match_date >= t_s & m180_df$match_date < t_e)
  if (length(idx_te) == 0L) next

  rm_f <- fit_pbp_rate_model(t_s)
  idx_tr <- which(m180_df$match_date < t_s)

  r_te_c0  <- get_rates_for_df(m180_df[idx_te, ], rm_f, "C0")
  r_te_c1a <- get_rates_for_df(m180_df[idx_te, ], rm_f, "C1a")
  r_te_c1b <- get_rates_for_df(m180_df[idx_te, ], rm_f, "C1b")

  if (length(idx_tr) >= 30L) {
    r_tr_c0  <- get_rates_for_df(m180_df[idx_tr, ], rm_f, "C0")
    r_tr_c1b <- get_rates_for_df(m180_df[idx_tr, ], rm_f, "C1b")
    fp_c2_f  <- fit_format_dispersion(m180_df[idx_tr, ], r_tr_c0$r1,  r_tr_c0$r2)
    fp_c3_f  <- fit_format_dispersion(m180_df[idx_tr, ], r_tr_c1b$r1, r_tr_c1b$r2)
  } else {
    fp_c2_f <- DEFAULT_FMT_PARAMS
    fp_c3_f <- DEFAULT_FMT_PARAMS
  }

  preds_wf[["C0: Baseline Coupled NB-GH (Shipped)"]][idx_te, ]   <- score_most_180s_rows(m180_df[idx_te, ], r_te_c0$r1,  r_te_c0$r2,  DEFAULT_FMT_PARAMS)
  preds_wf[["C1a: Slow-Decay 180s-vs-3DA Residual"]][idx_te, ]   <- score_most_180s_rows(m180_df[idx_te, ], r_te_c1a$r1, r_te_c1a$r2, DEFAULT_FMT_PARAMS)
  preds_wf[["C1b: +T19 Switching & 180/140+ Style"]][idx_te, ]   <- score_most_180s_rows(m180_df[idx_te, ], r_te_c1b$r1, r_te_c1b$r2, DEFAULT_FMT_PARAMS)
  preds_wf[["C2: Format-Specific Dispersion (on C0)"]][idx_te, ] <- score_most_180s_rows(m180_df[idx_te, ], r_te_c0$r1,  r_te_c0$r2,  fp_c2_f)
  preds_wf[["C3: Combined (C1b + Format Dispersion)"]][idx_te, ] <- score_most_180s_rows(m180_df[idx_te, ], r_te_c1b$r1, r_te_c1b$r2, fp_c3_f)
}

# ------------------------------------------------------------------------------
# 8. Paired Bootstrap Evaluation (2,000 resamples, Net-2% Cap<=8 >4pp ROI)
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

eval_180_preds <- function(df, pr, pr_base, label, split_name) {
  wr <- df$won_role
  pm <- ifelse(wr == "p1", pr$mod_p1,      ifelse(wr == "p2", pr$mod_p2,      pr$mod_tie))
  pb <- ifelse(wr == "p1", pr_base$mod_p1, ifelse(wr == "p2", pr_base$mod_p2, pr_base$mod_tie))
  pk <- ifelse(wr == "p1", df$bf_p1,       ifelse(wr == "p2", df$bf_p2,       df$bf_tie))

  llm <- -log(pmax(1e-6, pm))
  llb <- -log(pmax(1e-6, pb))
  llk <- -log(pmax(1e-6, pk))

  b_mkt  <- boot_paired(llm - llk)
  b_base <- boot_paired(llm - llb)

  # Cap <= $8 Flat ROI (>4pp edge, 2% net commission)
  bets <- bind_rows(
    tibble::tibble(edge = pr$mod_p1  - df$bf_p1,  odds = df$ltp_1,   won = as.integer(wr == "p1")),
    tibble::tibble(edge = pr$mod_p2  - df$bf_p2,  odds = df$ltp_2,   won = as.integer(wr == "p2")),
    tibble::tibble(edge = pr$mod_tie - df$bf_tie, odds = df$ltp_tie, won = as.integer(wr == "tie"))
  ) |> filter(!is.na(odds), odds > 1.01, odds <= 8.0, edge > 0.04)
  pnl <- ifelse(bets$won == 1L, (bets$odds - 1) * 0.98, -1)
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  verdict <- if (b_mkt$hi < 0) "BEATS MARKET" else if (b_mkt$lo > 0) "MARKET BETTER" else "WITHIN NOISE"

  tibble::tibble(
    Split = split_name, Model = label, n = nrow(df),
    model_ll = mean(llm), market_ll = mean(llk),
    delta_ll = b_mkt$est, ci_lo = b_mkt$lo, ci_hi = b_mkt$hi, p_vs_mkt = b_mkt$p_val,
    d_vs_base = b_base$est, base_ci_lo = b_base$lo, base_ci_hi = b_base$hi, p_vs_base = b_base$p_val,
    tie_mod = 100 * mean(pr$mod_tie), tie_mkt = 100 * mean(df$bf_tie), tie_act = 100 * mean(wr == "tie"),
    bets_cap8 = length(pnl), roi_cap8_pct = roi8,
    verdict = verdict
  )
}

fmt_180 <- function(tb) {
  tb |> transmute(
    Model, n,
    Mod_LL = sprintf("%.4f", model_ll),
    Mkt_LL = sprintf("%.4f", market_ll),
    dLL_Mkt = sprintf("%+.4f", delta_ll),
    CI_Mkt = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
    p_Mkt = sprintf("%.3f", p_vs_mkt),
    dBase = sprintf("%+.4f", d_vs_base),
    p_Base = sprintf("%.3f", p_vs_base),
    TieM = sprintf("%.1f%%", tie_mod),
    TieA = sprintf("%.1f%%", tie_act),
    B8 = bets_cap8,
    ROI8 = if_else(is.finite(roi_cap8_pct), sprintf("%+.1f%%", roi_cap8_pct), "NA"),
    Verdict = verdict
  )
}

run_180_table <- function(preds_list, idx, slice_lbl) {
  df_s <- m180_df[idx, ]
  base_s <- preds_list[[1]][idx, ]
  bind_rows(lapply(names(preds_list), function(nm) {
    eval_180_preds(df_s, preds_list[[nm]][idx, ], base_s, nm, slice_lbl)
  }))
}

all_180_res <- list()
slice_specs <- list(
  list(src = "LK", idx = idx_tune,                                          lbl = "TUNE ALL (<2025-07-01)"),
  list(src = "LK", idx = idx_hold,                                          lbl = "HOLDOUT_LOCKED ALL (>=2025-07-01)"),
  list(src = "LK", idx = intersect(idx_hold, which(m180_df$fmt=="LEG_PLAY")), lbl = "HOLDOUT_LOCKED LEG_PLAY (>=2025-07-01)"),
  list(src = "LK", idx = intersect(idx_hold, which(m180_df$fmt=="WC_SETS")),  lbl = "HOLDOUT_LOCKED WC_SETS (>=2025-07-01)"),
  list(src = "WF", idx = seq_len(n_m),                                      lbl = "WF12 ALL (2024-26)"),
  list(src = "WF", idx = which(m180_df$min_pbp_v >= 100L),                  lbl = "WF12 QUALITY (>=100 PBP visits)"),
  list(src = "WF", idx = which(m180_df$fmt == "LEG_PLAY"),                  lbl = "WF12 LEG_PLAY"),
  list(src = "WF", idx = which(m180_df$fmt == "WC_SETS"),                   lbl = "WF12 WC_SETS"),
  list(src = "WF", idx = which(m180_df$fmt == "WGP_DIDO"),                  lbl = "WF12 WGP_DIDO"),
  list(src = "WF", idx = idx_hold,                                          lbl = "WF12 HOLDOUT (>=2025-07-01)")
)

for (sp in slice_specs) {
  plist <- if (sp$src == "LK") preds_lk else preds_wf
  tb <- run_180_table(plist, sp$idx, sp$lbl)
  cat("\n==================== EXPERIMENT C:", sp$lbl, "====================\n")
  print(as.data.frame(fmt_180(tb)), row.names = FALSE, right = FALSE)
  all_180_res[[length(all_180_res) + 1L]] <- tb
}

write_parquet(bind_rows(all_180_res), file.path(out_dir, "expC_most_180s_results.parquet"))
cli_alert_success("Saved Experiment C results -> data-raw/output/expC_most_180s_results.parquet")
