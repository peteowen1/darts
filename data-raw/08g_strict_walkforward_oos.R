# ==============================================================================
# 08g_strict_walkforward_oos.R
# Strictly Walk-Forward Out-of-Sample Backtest (2024-2026)
#
# Fixes Audit Findings D1, D2, D5 (2026-12-10):
#   1. True expanding walk-forward refit across 12 quarterly folds (2024-Q1..2026-Q4):
#      In EVERY fold [test_start, test_end), fits:
#        - leg GLM (b0, b_avg, b_bt, b_cva, b_stage) strictly on < test_start PBP legs
#        - match_form_sd (legs) strictly on < test_start TV/Euro leg matches
#        - match_form_sd_sets (sets) strictly on < test_start set-play matches
#        - eta_scale strictly on < test_start TV/Euro matches
#      ZERO future matches, ZERO Betfair odds, ZERO hardcoded post-hoc floors!
#   2. Causal pre-match ratings:
#        - Training pool uses monthly causal cutoffs (as_of_date = month_start - 1)
#          aligned with quarterly fold starts so no match >= test_start ever enters.
#        - Scored Betfair matches use fresh daily ratings (as_of_date = match_date - 1,
#          use_kalman = TRUE, include_elo = FALSE).
#   3. Evaluates against BOTH Betfair Closing (n = 1,263) and Betfair Opening
#      (where valid), with 2% net commission.
#   4. Saves per-match predictions + Betfair probs + outcomes to
#      data-raw/output/strict_wf_match_preds.parquet (gitignored) so any claim
#      can be independently bootstrapped.
#   5. Computes paired bootstrap 95% CIs (2,000 resamples) on:
#        - dLL = model_ll - mkt_ll (Close & Open)
#        - Flat ROI (>3pp, Uncapped and Cap <= $8)
#        - 1/4-Kelly Cap <= $8 ROI (and compounded multiplier)
#      Overall, by Year (2024, 2025, 2026), by Format (WC Sets, WC FT4+,
#      All Set-Play, Leg-Play), and by Tour Tier.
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

# ------------------------------------------------------------------------------
# 1. Load & deduplicate match archive, PBP legs/metrics, and Betfair historic
# ------------------------------------------------------------------------------
cli_h1("1. Loading match archive, PBP legs, and Betfair historic markets")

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

n_raw <- nrow(all_m)
all_m <- all_m |>
  mutate(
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

cli_alert_info("Deduplicated match archive: {n_raw} -> {nrow(all_m)} matches ({min(all_m$match_date)} to {max(all_m$match_date)})")

# Clean 2-runner Betfair Closing + Opening MATCH_ODDS
bf_all_mo <- bf_raw |>
  filter(market_type == "MATCH_ODDS", !is.na(closing_fair_p), !is.na(won), !is.na(match_date))
bf_mo <- bf_all_mo |>
  filter(market_overround >= 0.90, market_overround <= 1.15) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(as.Date(match_date)),
    event_name = first(event_name),
    k_lo = first(player_key), k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_ltp_lo = first(closing_ltp), bf_ltp_hi = last(closing_ltp),
    bf_open_lo = first(open_ltp), bf_open_hi = last(open_ltp),
    bf_won_lo = first(as.integer(won)),
    overround = first(market_overround),
    min_updates = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(
    pair_key = paste(k_lo, k_hi, sep = " || "),
    open_ok = !is.na(bf_open_lo) & !is.na(bf_open_hi) & bf_open_lo > 1.01 & bf_open_hi > 1.01,
    open_or = if_else(open_ok, 1 / bf_open_lo + 1 / bf_open_hi, NA_real_),
    bf_open_p_lo = if_else(open_ok & open_or >= 0.90 & open_or <= 1.15, (1 / bf_open_lo) / open_or, NA_real_)
  ) |>
  filter(bf_date >= as.Date("2024-01-01"), bf_date <= as.Date("2026-12-31"))

m_2426 <- all_m |>
  filter(match_date >= as.Date("2024-01-01"), match_date <= as.Date("2026-12-31"), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    first_to = pmax(p1_score, p2_score)
  )

cand_join <- m_2426 |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3)

n_winner_mismatch <- sum(cand_join$m_won_lo != cand_join$bf_won_lo)
joined <- cand_join |>
  filter(m_won_lo == bf_won_lo) |>
  arrange(date_diff, desc(min_updates)) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  arrange(match_date, match_id)

cli_alert_success(
  "Matched {nrow(joined)} / {nrow(bf_mo)} 2024-2026 Betfair Closing markets ({sum(!is.na(joined$bf_open_p_lo))} with valid Opening; {n_winner_mismatch} candidate pair-date mismatches excluded)."
)

# ------------------------------------------------------------------------------
# 2. Build strictly causal monthly training pool (2022-01-01 .. 2026-10-01)
#    Every training match in [m_start, m_end) uses ratings strictly as of m_start - 1.
#    Because quarterly folds start on 1st of Jan/Apr/Jul/Oct, filtering
#    match_date < test_start guarantees ZERO future matches or legs enter!
# ------------------------------------------------------------------------------
cli_h1("2. Building strictly causal monthly training feature pool (2022-01 to 2026-10)")
t_pool <- proc.time()[[3]]
month_cuts <- seq(as.Date("2022-01-01"), as.Date("2026-10-01"), by = "1 month")
n_cores <- max(1L, min(4L, parallel::detectCores(logical = FALSE) - 1L))

# Keep only legs with valid starter/winner
legs_clean <- legs_df |>
  filter(!is.na(starting_side), !is.na(winner_side)) |>
  select(match_id, starting_side, winner_side)

build_month_slice <- function(idx, month_cuts_in, all_m_in, pbp_m_in, legs_in) {
  d_cut <- month_cuts_in[idx]
  d_end <- if (idx < length(month_cuts_in)) month_cuts_in[idx + 1L] else as.Date("2026-11-01")
  m_sub <- all_m_in |> filter(match_date >= d_cut, match_date < d_end, p1_score != p2_score)
  if (nrow(m_sub) == 0L) return(list(matches = NULL, legs = NULL))

  rat <- estimate_player_ratings(
    all_m_in, match_pbp = pbp_m_in,
    as_of_date = d_cut - 1L,
    include_elo = FALSE, use_kalman = TRUE
  )

  m_j <- m_sub |>
    left_join(rat |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta,
                            cva1 = finishing_cva, stg1 = stage_delta, sd1 = rating_sd, n1 = n_matches),
              by = "p1_key") |>
    left_join(rat |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta,
                            cva2 = finishing_cva, stg2 = stage_delta, sd2 = rating_sd, n2 = n_matches),
              by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L)

  if (nrow(m_j) == 0L) return(list(matches = NULL, legs = NULL))

  m_tv <- m_j |>
    filter(tier %in% c("major_tv", "euro_tour") | is_sets) |>
    transmute(
      match_id, match_date, tier, is_sets,
      first_to = pmax(3L, pmax(p1_score, p2_score)),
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

  list(matches = m_tv, legs = lg_j)
}

if (n_cores > 1L) {
  cl <- parallel::makeCluster(n_cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, c("pkg_root", "month_cuts", "all_m", "pbp_m", "legs_clean", "build_month_slice"),
                          envir = environment())
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({
      library(dplyr)
      library(data.table)
      data.table::setDTthreads(1L)
      devtools::load_all(pkg_root, quiet = TRUE)
    })
  })
  pool_parts <- parallel::parLapplyLB(cl, rev(seq_along(month_cuts)), function(i) {
    build_month_slice(i, month_cuts, all_m, pbp_m, legs_clean)
  })
  parallel::stopCluster(cl)
  on.exit(NULL)
} else {
  pool_parts <- lapply(seq_along(month_cuts), function(i) {
    build_month_slice(i, month_cuts, all_m, pbp_m, legs_clean)
  })
}

pool_matches <- bind_rows(lapply(pool_parts, `[[`, "matches"))
pool_legs    <- bind_rows(lapply(pool_parts, `[[`, "legs"))
cli_alert_success(
  "Built causal training pool in {round(proc.time()[[3]] - t_pool, 1)}s: {nrow(pool_matches)} TV/Euro/Set matches | {nrow(pool_legs)} PBP legs."
)

# ------------------------------------------------------------------------------
# 3. Compute fresh daily pre-match ratings (as_of_date = d - 1, use_kalman = TRUE)
#    for the 2024-2026 Betfair test matches
# ------------------------------------------------------------------------------
cli_h1("3. Computing fresh daily pre-match ratings for 2024-2026 Betfair test dates")
t_rat <- proc.time()[[3]]
needed_by_date <- split(joined |> select(match_date, k_lo, k_hi), joined$match_date)

compute_daily_rat <- function(d_chr, all_m_in, pbp_m_in, keys_needed) {
  d <- as.Date(d_chr)
  rat <- estimate_player_ratings(
    all_m_in, match_pbp = pbp_m_in,
    as_of_date = d - 1L,
    include_elo = FALSE, use_kalman = TRUE
  )
  rat |>
    filter(player_key %in% keys_needed) |>
    transmute(
      match_date = d, player_key,
      avg_skill, bt_theta, finishing_cva, stage_delta,
      major_exp, rating_sd, n_matches
    )
}

daily_cache_fp <- file.path(out_dir, "v6_kalman_daily_2024_2026.parquet")
if (file.exists(daily_cache_fp)) {
  daily_rat <- read_parquet(daily_cache_fp)
  cli_alert_success("Loaded cached fresh daily pre-match ratings ({nrow(daily_rat)} player-dates) from {daily_cache_fp}")
} else {
  date_order <- rev(names(needed_by_date))
  if (n_cores > 1L) {
    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterExport(cl, c("pkg_root", "all_m", "pbp_m", "needed_by_date", "compute_daily_rat"),
                            envir = environment())
    parallel::clusterEvalQ(cl, {
      suppressPackageStartupMessages({
        library(dplyr)
        library(data.table)
        data.table::setDTthreads(1L)
        devtools::load_all(pkg_root, quiet = TRUE)
      })
    })
    rat_parts <- parallel::parLapplyLB(cl, date_order, function(d_chr) {
      sub <- needed_by_date[[d_chr]]
      compute_daily_rat(d_chr, all_m, pbp_m, unique(c(sub$k_lo, sub$k_hi)))
    })
    parallel::stopCluster(cl)
    on.exit(NULL)
  } else {
    rat_parts <- lapply(date_order, function(d_chr) {
      sub <- needed_by_date[[d_chr]]
      compute_daily_rat(d_chr, all_m, pbp_m, unique(c(sub$k_lo, sub$k_hi)))
    })
  }
  daily_rat <- bind_rows(rat_parts) |> arrange(match_date, player_key)
  write_parquet(daily_rat, daily_cache_fp)
  cli_alert_success("Computed & cached daily causal test ratings across {length(needed_by_date)} dates in {round(proc.time()[[3]] - t_rat, 1)}s")
}

test_all <- joined |>
  left_join(daily_rat |> rename(k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta,
                                cva_lo = finishing_cva, stg_lo = stage_delta,
                                maj_lo = major_exp, sd_lo = rating_sd, n_lo = n_matches),
            by = c("match_date", "k_lo")) |>
  left_join(daily_rat |> rename(k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta,
                                cva_hi = finishing_cva, stg_hi = stage_delta,
                                maj_hi = major_exp, sd_hi = rating_sd, n_hi = n_matches),
            by = c("match_date", "k_hi")) |>
  mutate(
    avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
    bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
    cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
    stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
    maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
    sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5),
    n_lo   = coalesce(n_lo, 0L),     n_hi   = coalesce(n_hi, 0L)
  )

# ------------------------------------------------------------------------------
# 4. Strict Walk-Forward Quarterly Refit Loop (2024-Q1 .. 2026-Q4)
# ------------------------------------------------------------------------------
cli_h1("4. Running 12-Fold Expanding Walk-Forward Refit & Scoring (2024-Q1 to 2026-Q4)")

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

fold_starts <- seq(as.Date("2024-01-01"), as.Date("2026-10-01"), by = "3 months")
sd_grid_legs <- c(0.20, 0.25, 0.30, 0.35, 0.40, 0.45, 0.50, 0.55)
sd_grid_sets <- c(0.30, 0.35, 0.40, 0.45, 0.50, 0.55)
es_grid <- seq(0.68, 1.08, by = 0.04)

fold_param_rows <- list()
scored_folds <- list()

for (fi in seq_along(fold_starts)) {
  t_start <- fold_starts[fi]
  t_end   <- if (fi < length(fold_starts)) fold_starts[fi + 1L] else as.Date("2027-01-01")
  fold_lbl <- paste0(format(t_start, "%Y"), "-Q", ceiling(as.integer(format(t_start, "%m")) / 3))

  tr_m <- pool_matches |> filter(match_date < t_start)
  tr_l <- pool_legs    |> filter(match_date < t_start)
  te_m <- test_all     |> filter(match_date >= t_start, match_date < t_end)
  if (nrow(te_m) == 0L) next

  # Safety assertion: strictly zero future data in training
  stopifnot(all(tr_m$match_date < t_start))
  if (nrow(tr_l) > 0L) stopifnot(all(tr_l$match_date < t_start))

  # A. Fit leg GLM strictly on < test_start PBP legs (falls back to structural prior if <500 legs, i.e. 2024-Q1)
  lm_f <- fit_leg_model(
    if (nrow(tr_l) >= 500L) tr_l else NULL,
    match_form_sd = 0.20,
    match_form_sd_sets = 0.30,
    epistemic_scale = 0.85
  )

  # B. Calibrate eta_scale & form SDs strictly on < test_start TV/Euro & Set-Play matches (zero Betfair odds!)
  # Wave 5 Slice 2: enforce causal non-zero floor msd_legs >= 0.20, msd_sets >= 0.30 to prevent 0.00-MSD collapse.
  tr_legs_tv <- tr_m |> filter(!is_sets, tier %in% c("major_tv", "euro_tour"))
  tr_sets    <- tr_m |> filter(is_sets)
  tr_tv_all  <- tr_m |> filter(tier %in% c("major_tv", "euro_tour"))

  # Pass 1: initial form SDs at eta_scale = 1.0
  msd_l <- max(0.20, sd_grid_legs[which.min(vapply(sd_grid_legs, function(s) eval_match_ll(tr_legs_tv, lm_f, 1.0, s, 0.35), numeric(1)))])
  msd_s <- max(0.30, sd_grid_sets[which.min(vapply(sd_grid_sets, function(s) eval_match_ll(tr_sets,    lm_f, 1.0, msd_l, s), numeric(1)))])

  # Calibrate eta_scale on < test_start TV/Euro matches
  es_opt <- es_grid[which.min(vapply(es_grid, function(e) eval_match_ll(tr_tv_all, lm_f, e, msd_l, msd_s), numeric(1)))]

  # Pass 2: refine form SDs at calibrated eta_scale (still strictly < test_start)
  msd_l <- max(0.20, sd_grid_legs[which.min(vapply(sd_grid_legs, function(s) eval_match_ll(tr_legs_tv, lm_f, es_opt, s, msd_s), numeric(1)))])
  msd_s <- max(0.30, sd_grid_sets[which.min(vapply(sd_grid_sets, function(s) eval_match_ll(tr_sets,    lm_f, es_opt, msd_l, s), numeric(1)))])

  lm_f$eta_scale          <- es_opt
  lm_f$match_form_sd      <- msd_l
  lm_f$match_form_sd_sets <- msd_s

  # C. Score test fold [test_start, test_end)
  ep_sc <- lm_f$epistemic_scale
  eta_per_3da <- max(0.08, lm_f$b_avg + 0.10 * lm_f$b_bt) * es_opt
  eta_te <- es_opt * (
    lm_f$b_avg * (te_m$avg_lo - te_m$avg_hi) +
      lm_f$b_bt * (te_m$bt_lo - te_m$bt_hi) +
      lm_f$b_cva * (te_m$cva_lo - te_m$cva_hi) +
      lm_f$b_stage * (te_m$stg_lo - te_m$stg_hi)
  )
  p_bull_te <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_te)))
  fsd_b_te  <- ifelse(te_m$is_sets, msd_s, msd_l)
  fsd_t_te  <- sqrt(fsd_b_te^2 + (ep_sc * eta_per_3da)^2 * (te_m$sd_lo^2 + te_m$sd_hi^2))
  p_mod_te  <- predict_vec_grouped(te_m$is_sets, te_m$first_to, eta_te, fsd_t_te, p_bull_te, lm_f$b0)

  te_m$fold            <- fold_lbl
  te_m$p_model_lo      <- p_mod_te
  te_m$fold_b0         <- lm_f$b0
  te_m$fold_b_avg      <- lm_f$b_avg
  te_m$fold_b_bt       <- lm_f$b_bt
  te_m$fold_b_cva      <- lm_f$b_cva
  te_m$fold_b_stage    <- lm_f$b_stage
  te_m$fold_eta_scale  <- es_opt
  te_m$fold_msd_legs   <- msd_l
  te_m$fold_msd_sets   <- msd_s
  scored_folds[[fi]] <- te_m

  fold_param_rows[[fi]] <- tibble::tibble(
    fold = fold_lbl, test_start = t_start, test_end = t_end,
    n_test = nrow(te_m), n_tr_legs = nrow(tr_l),
    n_tr_tv = nrow(tr_tv_all), n_tr_sets = nrow(tr_sets),
    leg_fitted = isTRUE(lm_f$fitted),
    b0 = round(lm_f$b0, 4), b_avg = round(lm_f$b_avg, 4), b_bt = round(lm_f$b_bt, 4),
    b_cva = round(lm_f$b_cva, 3), b_stage = round(lm_f$b_stage, 4),
    eta_scale = es_opt, msd_legs = msd_l, msd_sets = msd_s
  )
}

fold_params <- bind_rows(fold_param_rows)
cat("\n=== Fold-by-Fold Strictly Causal Fitted Parameters (Zero Future Matches, Zero Betfair Odds) ===\n")
print(fold_params, n = 15, width = 160)

# ------------------------------------------------------------------------------
# 5. Assemble full per-match OOS predictions & save to parquet
# ------------------------------------------------------------------------------
ll_i <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}

set.seed(20261210L)
wf_df <- bind_rows(scored_folds) |>
  mutate(
    year = as.integer(format(match_date, "%Y")),
    is_wc = grepl("world-championship", tournament, ignore.case = TRUE),
    is_wc_ft4 = is_wc & is_sets & first_to >= 4L,
    tour_slice = case_when(
      is_wc ~ "World Championship",
      grepl("premier-league", tournament, ignore.case = TRUE) ~ "Premier League",
      grepl("world-series|darts-masters", tournament, ignore.case = TRUE) ~ "World Series",
      tier == "euro_tour" ~ "European Tour",
      tier == "major_tv" ~ "TV Major (Other)",
      TRUE ~ "Other PDC / Tour"
    ),
    format_slice = case_when(
      is_sets ~ "Set-Play (WC/WGP)",
      first_to >= 10L ~ "Long Leg-Play (FT10+)",
      TRUE ~ "Short Leg-Play (<=FT9)"
    ),
    ll_model     = ll_i(m_won_lo, p_model_lo),
    ll_mkt_close = ll_i(m_won_lo, bf_p_lo),
    ll_mkt_open  = if_else(!is.na(bf_open_p_lo), ll_i(m_won_lo, bf_open_p_lo), NA_real_),
    dll_close    = ll_model - ll_mkt_close,
    dll_open     = ll_model - ll_mkt_open,
    # Deterministic 50/50 randomized orientation for unbiased calibration checks
    flip = sample(c(FALSE, TRUE), n(), replace = TRUE),
    y_bal = if_else(flip, 1L - m_won_lo, m_won_lo),
    p_model_bal = if_else(flip, 1 - p_model_lo, p_model_lo),
    p_mkt_close_bal = if_else(flip, 1 - bf_p_lo, bf_p_lo)
  )

preds_save <- wf_df |>
  select(
    fold, match_id, market_id, match_date, year, tournament, tier, tour_slice,
    is_sets, is_wc, is_wc_ft4, first_to, format_slice,
    k_lo, k_hi, y_lo = m_won_lo,
    p_model_lo, p_mkt_close_lo = bf_p_lo, p_mkt_open_lo = bf_open_p_lo,
    bf_close_ltp_lo = bf_ltp_lo, bf_close_ltp_hi = bf_ltp_hi,
    bf_open_ltp_lo = bf_open_lo, bf_open_ltp_hi = bf_open_hi,
    ll_model, ll_mkt_close, ll_mkt_open, dll_close, dll_open,
    y_bal, p_model_bal, p_mkt_close_bal,
    fold_b0, fold_b_avg, fold_b_bt, fold_b_cva, fold_b_stage,
    fold_eta_scale, fold_msd_legs, fold_msd_sets
  )

preds_path <- file.path(out_dir, "strict_wf_match_preds.parquet")
write_parquet(preds_save, preds_path)
write_parquet(fold_params, file.path(out_dir, "strict_wf_fold_params.parquet"))
cli_alert_success("Saved {nrow(preds_save)} per-match strict WF predictions to {preds_path}")

# ------------------------------------------------------------------------------
# 6. Paired Bootstrap 95% CIs (2,000 resamples) on dLL, Flat ROI, and 1/4-Kelly Cap<=$8 ROI
# ------------------------------------------------------------------------------
cli_h1("5. Strictly Walk-Forward OOS Summary & Paired Bootstrap 95% CIs (2,000 resamples)")

boot_mean_ci <- function(x, n_boot = 2000L, seed = 20261210L) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  bm <- colMeans(matrix(x[idx], nrow = n, ncol = n_boot))
  qs <- stats::quantile(bm, c(0.025, 0.975), names = FALSE)
  c(est = mean(x), lo = qs[1], hi = qs[2])
}

boot_w_roi_ci <- function(stake, pnl_u, n_boot = 2000L, seed = 20261210L) {
  n <- length(stake)
  if (n == 0L || sum(stake) <= 0) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
  s_mat <- matrix(stake[idx], nrow = n, ncol = n_boot)
  p_mat <- matrix(pnl_u[idx], nrow = n, ncol = n_boot)
  rois <- 100 * colSums(p_mat) / pmax(1e-12, colSums(s_mat))
  qs <- stats::quantile(rois, c(0.025, 0.975), names = FALSE)
  c(est = 100 * sum(pnl_u) / sum(stake), lo = qs[1], hi = qs[2])
}

summarize_oos_slice <- function(df, label, p_mkt_col = "bf_p_lo",
                                odds_lo_col = "bf_ltp_lo", odds_hi_col = "bf_ltp_hi",
                                edge_thr = 0.03, comm = 0.02, max_odds = 8.0, n_boot = 2000L) {
  d <- df |> filter(!is.na(.data[[p_mkt_col]]))
  n <- nrow(d)
  if (n == 0L) return(NULL)
  y <- d$m_won_lo
  pm <- d$p_model_lo
  pk <- d[[p_mkt_col]]
  olo <- d[[odds_lo_col]]
  ohi <- d[[odds_hi_col]]

  llm <- ll_i(y, pm)
  llk <- ll_i(y, pk)
  dll <- llm - llk
  b_dll <- boot_mean_ci(dll, n_boot = n_boot)

  # Uncapped Flat >3pp
  ba_u <- (pm - pk) > edge_thr & !is.na(olo) & olo > 1.01
  bb_u <- (pk - pm) > edge_thr & !is.na(ohi) & ohi > 1.01
  pnl_u <- c(ifelse(y[ba_u] == 1L, (olo[ba_u] - 1) * (1 - comm), -1),
             ifelse(y[bb_u] == 0L, (ohi[bb_u] - 1) * (1 - comm), -1))
  b_flat_u <- if (length(pnl_u) > 0L) 100 * boot_mean_ci(pnl_u, n_boot = n_boot) else c(est = NA_real_, lo = NA_real_, hi = NA_real_)

  # Cap <= $8 Flat & 1/4-Kelly >3pp
  ba_c <- ba_u & olo <= max_odds
  bb_c <- bb_u & ohi <= max_odds
  odds_c <- c(olo[ba_c], ohi[bb_c])
  pm_c   <- c(pm[ba_c], 1 - pm[bb_c])
  won_c  <- c(y[ba_c] == 1L, y[bb_c] == 0L)
  bnet_c <- (odds_c - 1) * (1 - comm)
  pnl_c  <- ifelse(won_c, bnet_c, -1)

  # 1/4-Kelly stakes (capped at 5% bankroll per bet)
  f_qk <- if (length(odds_c) > 0L) pmin(0.05, pmax(0, 0.25 * (pm_c * (bnet_c + 1) - 1) / bnet_c)) else numeric(0)
  qk_pnl_u <- f_qk * pnl_c
  qk_mult  <- if (length(f_qk) > 0L) prod(pmax(1e-6, 1 + qk_pnl_u)) else 1.0

  b_flat_c <- if (length(pnl_c) > 0L) 100 * boot_mean_ci(pnl_c, n_boot = n_boot) else c(est = NA_real_, lo = NA_real_, hi = NA_real_)
  b_qk_c   <- boot_w_roi_ci(f_qk, qk_pnl_u, n_boot = n_boot)

  tibble::tibble(
    Slice = label,
    n = n,
    Mod_LL = sprintf("%.4f", mean(llm)),
    Mkt_LL = sprintf("%.4f", mean(llk)),
    dLL = sprintf("%+.4f", b_dll[["est"]]),
    dLL_CI = sprintf("[%+.4f, %+.4f]", b_dll[["lo"]], b_dll[["hi"]]),
    Bets_Uncap = length(pnl_u),
    Flat_ROI_Uncap = if (is.finite(b_flat_u[["est"]])) sprintf("%+.1f%%", b_flat_u[["est"]]) else "NA",
    Bets_Cap8 = length(pnl_c),
    Flat_Cap8_ROI = if (is.finite(b_flat_c[["est"]])) sprintf("%+.1f%%", b_flat_c[["est"]]) else "NA",
    Flat_Cap8_CI = if (is.finite(b_flat_c[["est"]])) sprintf("[%+.1f%%, %+.1f%%]", b_flat_c[["lo"]], b_flat_c[["hi"]]) else "NA",
    QK_Cap8_ROI = if (is.finite(b_qk_c[["est"]])) sprintf("%+.1f%%", b_qk_c[["est"]]) else "NA",
    QK_Cap8_CI = if (is.finite(b_qk_c[["est"]])) sprintf("[%+.1f%%, %+.1f%%]", b_qk_c[["lo"]], b_qk_c[["hi"]]) else "NA",
    QK_Cap8_Mult = sprintf("%.3fx", qk_mult)
  )
}

slices <- list(
  "All 2024-26"              = wf_df,
  "2024"                     = wf_df |> filter(year == 2024L),
  "2025"                     = wf_df |> filter(year == 2025L),
  "2026"                     = wf_df |> filter(year == 2026L),
  "2025-26 Pooled"           = wf_df |> filter(year >= 2025L),
  "WC Sets (All)"            = wf_df |> filter(is_wc & is_sets),
  "WC Sets (FT4+ / BO7-13)"  = wf_df |> filter(is_wc_ft4),
  "All Set-Play (WC/WGP)"    = wf_df |> filter(is_sets),
  "Leg-Play (All)"           = wf_df |> filter(!is_sets),
  "Long Leg-Play (FT10+)"    = wf_df |> filter(!is_sets & first_to >= 10L),
  "Short Leg-Play (<=FT9)"   = wf_df |> filter(!is_sets & first_to < 10L),
  "TV Major (Other)"         = wf_df |> filter(tour_slice == "TV Major (Other)"),
  "Premier League"           = wf_df |> filter(tour_slice == "Premier League"),
  "World Series"             = wf_df |> filter(tour_slice == "World Series"),
  "European Tour"            = wf_df |> filter(tour_slice == "European Tour")
)

tbl_close <- bind_rows(lapply(names(slices), function(nm) {
  summarize_oos_slice(slices[[nm]], nm, p_mkt_col = "bf_p_lo",
                      odds_lo_col = "bf_ltp_lo", odds_hi_col = "bf_ltp_hi")
}))

tbl_open <- bind_rows(lapply(c("All 2024-26", "2024", "2025", "2026", "WC Sets (All)", "WC Sets (FT4+ / BO7-13)", "Leg-Play (All)"), function(nm) {
  summarize_oos_slice(slices[[nm]], nm, p_mkt_col = "bf_open_p_lo",
                      odds_lo_col = "bf_open_lo", odds_hi_col = "bf_open_hi")
}))

cat("\n=== STRICT WALK-FORWARD OOS vs BETFAIR CLOSING (2% Net Commission, 2,000 Paired Bootstrap Resamples) ===\n")
print(as.data.frame(tbl_close), row.names = FALSE, right = FALSE)

cat("\n=== STRICT WALK-FORWARD OOS vs BETFAIR OPENING (2% Net Commission, 2,000 Paired Bootstrap Resamples) ===\n")
print(as.data.frame(tbl_open), row.names = FALSE, right = FALSE)

# Calibration & correlation summary on All 2024-26
cat(sprintf(
  "\nOverall 2024-26 Diagnostics (n = %d): Acc = %.1f%% (Mkt %.1f%%) | Corr(Mod, Close) = %.4f | MAE = %.2f pp | Brier = %.4f (Mkt %.4f)\n",
  nrow(wf_df),
  100 * mean((wf_df$p_model_bal >= 0.5) == (wf_df$y_bal == 1L)),
  100 * mean((wf_df$p_mkt_close_bal >= 0.5) == (wf_df$y_bal == 1L)),
  cor(wf_df$p_model_lo, wf_df$bf_p_lo),
  100 * mean(abs(wf_df$p_model_lo - wf_df$bf_p_lo)),
  mean((wf_df$y_bal - wf_df$p_model_bal)^2),
  mean((wf_df$y_bal - wf_df$p_mkt_close_bal)^2)
))
