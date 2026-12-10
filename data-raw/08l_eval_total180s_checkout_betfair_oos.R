# ==============================================================================
# 08l_eval_total180s_checkout_betfair_oos.R
# Track 4B: Strict OOS Betfair Benchmark for Match Total 180s & Highest Checkout
#
# Anti-Leakage Protocol:
#   - All player ratings strictly causal (as_of_date = match_date - 1), ZERO
#     future matches, ZERO Betfair odds in model fitting.
#   - All PBP 180s-per-leg & checkout-tail features strictly < match_date
#     (verified max_leak <= -1 day).
#   - Matched strictly to TV/Euro/World Series stage matches (prevents cross-
#     matching TV Betfair markets to next-day Players Championship floor games).
#   - Pre-match scheduled formats enforced cleanly:
#       * Winmau World Masters (the-masters, year >= 2025): Set-Play, Bo3 legs/set
#         (first_to_legs = 2L, first_to = 3..6 sets).
#       * World Matchplay 2-clear tiebreak: pre-match scheduled first_to by round
#         (10/11/16/17/18), preventing post-match tiebreak length leakage.
#   - Settlement integrity verified: 0 non-monotonic lines across all Betfair
#     Total 180s markets + exact cross-check vs DartConnect UK Open 2026 PBP.
#   - Strict TUNE (< 2025-07-01) -> lock all parameters -> ONE-SHOT UNTOUCHED
#     HOLDOUT (>= 2025-07-01), plus 12-fold expanding quarterly walk-forward.
#   - Benchmarked strictly against BOTH Betfair Closing & Opening (net 2% comm,
#     paired bootstrap 95% CIs, Cap <= $8 flat ROI).
#
# Data sources (strictly local, gitignored):
#   - C:/dev/local_odds_cache/betfair/betfair_darts_totals_checkouts_closing.parquet
#   - data-raw/cache/betfair_historic_props_closing.parquet
#   - data-raw/output/all_matches.parquet, match_pbp_metrics.parquet
#   - data-raw/cache/dc_pbp_visits.parquet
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
bf_local  <- "C:/dev/local_odds_cache/betfair/betfair_darts_totals_checkouts_closing.parquet"
HOLDOUT_DATE <- as.Date("2025-07-01")

if (!file.exists(bf_local)) {
  cli_abort("Missing local Betfair totals/checkouts parquet: {bf_local}")
}

# ==============================================================================
# 1. Load Unified Match Archive, PBP Metrics/Visits, and Betfair Markets
# ==============================================================================
cli_h1("1. Loading match archive, PBP visits/metrics, and Betfair Totals/Checkout markets")

all_m  <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m  <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
visits <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
wf_fp  <- read_parquet(file.path(out_dir, "strict_wf_fold_params.parquet"))
bt_raw <- read_parquet(bf_local)
bp_raw <- read_parquet(file.path(cache_dir, "betfair_historic_props_closing.parquet"))

for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    ex <- read_parquet(fp) |>
      transmute(
        match_id = as.character(match_id), source = "mastercaller",
        tournament = as.character(tournament), year = as.integer(year),
        tier = as.character(tier), round = as.character(round),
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

parse_ev_pair <- function(ev) {
  parts <- strsplit(ev, "\\s+v\\s+", perl = TRUE)
  p1 <- vapply(parts, function(x) if (length(x) >= 2L) x[1] else NA_character_, character(1))
  p2 <- vapply(parts, function(x) if (length(x) >= 2L) x[2] else NA_character_, character(1))
  tibble::tibble(
    k1 = make_player_key(normalize_player_name(p1)),
    k2 = make_player_key(normalize_player_name(p2))
  )
}

# Pre-match scheduled format mapping (fixes 2025+ World Masters Bo3-leg sets & Matchplay tiebreaks!)
stage_lut <- all_m |>
  filter(tier %in% c("major_tv", "euro_tour", "world_series"),
         match_date >= as.Date("2024-01-01"), match_date <= as.Date("2026-12-31"),
         p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    is_masters_sets = (tournament == "the-masters" & year >= 2025L),
    is_sets = is_sets | is_masters_sets,
    first_to_legs = if_else(is_masters_sets, 2L, 3L),
    first_to_raw = pmax(p1_score, p2_score),
    first_to = case_when(
      tournament == "world-matchplay" & round == "Last 32"        ~ 10L,
      tournament == "world-matchplay" & round == "Last 16"        ~ 11L,
      tournament == "world-matchplay" & round == "Quarter-finals" ~ 16L,
      tournament == "world-matchplay" & round == "Semi-finals"    ~ 17L,
      tournament == "world-matchplay" & round == "Final"          ~ 18L,
      TRUE ~ first_to_raw
    ),
    winner_key = if_else(p1_score > p2_score, p1_key, p2_key)
  ) |>
  select(match_id, match_date, year, tier, tournament, round, is_sets, first_to_legs, first_to, pair_key, winner_key)

# ==============================================================================
# 2. Parse, Match & Verify Total 180s Over/Under Markets (COMBINED_TOTAL)
# ==============================================================================
cli_h1("2. Parsing & settlement-verifying Betfair Total 180s (COMBINED_TOTAL)")

t180_lines <- bt_raw |>
  filter(market_type == "COMBINED_TOTAL", market_name == "Total 180s",
         !is.na(handicap), !is.na(won), !is.na(closing_fair_p),
         closing_overround >= 0.85, closing_overround <= 1.20) |>
  group_by(market_id, handicap) |>
  filter(n() == 2L, sum(won) == 1L, setequal(runner_name, c("Over", "Under"))) |>
  summarise(
    bf_date     = first(as.Date(match_date)),
    event_id    = first(event_id),
    event_name  = first(event_name),
    line        = first(handicap),
    bf_over_c   = closing_fair_p[runner_name == "Over"],
    bf_under_c  = closing_fair_p[runner_name == "Under"],
    ltp_over_c  = closing_ltp[runner_name == "Over"],
    ltp_under_c = closing_ltp[runner_name == "Under"],
    bf_over_o   = open_fair_p[runner_name == "Over"],
    bf_under_o  = open_fair_p[runner_name == "Under"],
    ltp_over_o  = open_ltp[runner_name == "Over"],
    ltp_under_o = open_ltp[runner_name == "Under"],
    ov_close    = first(closing_overround),
    ov_open     = first(open_overround),
    n_upd       = sum(n_pre_off_updates),
    over_won    = won[runner_name == "Over"],
    .groups = "drop"
  )

ep <- parse_ev_pair(t180_lines$event_name)
t180_lines <- bind_cols(t180_lines, ep) |>
  filter(!is.na(k1), !is.na(k2), k1 != k2) |>
  mutate(pair_key = paste(pmin(k1, k2), pmax(k1, k2), sep = " || "))

mono_chk <- t180_lines |>
  arrange(market_id, line) |>
  group_by(market_id) |>
  summarise(bad_won = any(diff(over_won) > 0), .groups = "drop")
stopifnot(sum(mono_chk$bad_won) == 0L)

t180_mkts <- t180_lines |>
  distinct(market_id, bf_date, event_id, event_name, k1, k2, pair_key) |>
  inner_join(stage_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 2) |>
  arrange(date_diff, market_id) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE) |>
  mutate(
    is_dido = tournament %in% DARTS_DEFAULTS$dido_tournaments,
    fmt = case_when(is_dido ~ "WGP_DIDO", is_sets ~ "SET_PLAY", TRUE ~ "LEG_PLAY"),
    split = if_else(match_date < HOLDOUT_DATE, "TUNE", "HOLDOUT")
  )

# Cross-verify settlement against DartConnect UK Open 2026 PBP actual 180s
pbp_tot180 <- pbp_m |>
  group_by(match_id) |>
  filter(n() == 2L) |>
  summarise(actual_180s = sum(n_180, na.rm = TRUE), .groups = "drop")
dc_uko <- all_m |>
  filter(source == "dartconnect", tournament == "pdcuko26") |>
  mutate(pair_key = paste(pmin(p1_key, p2_key), pmax(p1_key, p2_key), sep = " || ")) |>
  inner_join(pbp_tot180, by = "match_id") |>
  select(dc_date = match_date, pair_key, actual_180s)
ver_uko <- t180_lines |>
  inner_join(t180_mkts |> filter(tournament == "uk-open", match_date >= as.Date("2026-03-06")) |>
               select(market_id, match_date), by = "market_id") |>
  inner_join(dc_uko, by = "pair_key", relationship = "many-to-many") |>
  mutate(pbp_over = as.integer(actual_180s > line))
stopifnot(sum(ver_uko$over_won != ver_uko$pbp_over) == 0L)
cli_alert_success(
  "Settlement verification PASSED: 0/{nrow(mono_chk)} non-monotonic markets | UK Open 2026 PBP cross-check {nrow(ver_uko)}/{nrow(ver_uko)} exact (0 mismatches)!"
)

t180_all <- t180_lines |>
  inner_join(t180_mkts |> select(market_id, match_id, match_date, tier, tournament,
                                 is_sets, first_to_legs, is_dido, fmt, first_to, split),
             by = "market_id") |>
  arrange(match_date, market_id, line)

# Strictly pre-off PRIMARY line per match: highest pre-off update count, tie-break closest to 0.50
t180_primary <- t180_all |>
  group_by(market_id) |>
  arrange(desc(n_upd), abs(bf_over_c - 0.50), line) |>
  slice(1L) |>
  ungroup() |>
  arrange(match_date, market_id)

cli_alert_success(
  "Matched Total 180s: {nrow(t180_primary)} unique matches ({nrow(t180_all)} total priced lines) | TUNE={sum(t180_primary$split=='TUNE')} | HOLDOUT={sum(t180_primary$split=='HOLDOUT')}"
)
print(t180_primary |> count(split, fmt))

# ==============================================================================
# 3. Parse Checkout-Driven Betfair Markets (HIGHEST_CO_PLAYER, 170_CHECKOUT, WIN_MOST180_HICHECK)
# ==============================================================================
cli_h1("3. Parsing Betfair Checkout-Driven Markets")

hco_p_raw <- bt_raw |>
  filter(market_type == "HIGHEST_CO_PLAYER", !is.na(won), !is.na(closing_fair_p),
         closing_overround >= 0.85, closing_overround <= 1.25) |>
  group_by(market_id) |> filter(n() == 2L, sum(won) == 1L) |> ungroup()
ep_hco <- parse_ev_pair(hco_p_raw$event_name)
hco_p_mkts <- bind_cols(hco_p_raw, ep_hco) |>
  mutate(rkey = make_player_key(normalize_player_name(runner_name)),
         role = case_when(rkey == k1 ~ "p1", rkey == k2 ~ "p2", TRUE ~ NA_character_)) |>
  filter(!is.na(role)) |>
  group_by(market_id) |> filter(n() == 2L, setequal(role, c("p1", "p2"))) |>
  summarise(
    bf_date = first(as.Date(match_date)), event_name = first(event_name),
    k1 = first(k1), k2 = first(k2),
    pair_key = paste(min(first(k1), first(k2)), max(first(k1), first(k2)), sep = " || "),
    bf_p1_c = closing_fair_p[role == "p1"], bf_p1_o = open_fair_p[role == "p1"],
    ltp1_c = closing_ltp[role == "p1"], ltp2_c = closing_ltp[role == "p2"],
    ltp1_o = open_ltp[role == "p1"],    ltp2_o = open_ltp[role == "p2"],
    p1_won = won[role == "p1"], .groups = "drop"
  ) |>
  inner_join(stage_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 2) |> arrange(date_diff) |> distinct(market_id, .keep_all = TRUE) |>
  mutate(is_dido = tournament %in% DARTS_DEFAULTS$dido_tournaments,
         fmt = case_when(is_dido ~ "WGP_DIDO", is_sets ~ "SET_PLAY", TRUE ~ "LEG_PLAY"))

co170_raw <- bt_raw |>
  filter(market_type == "170_CHECKOUT", !is.na(won), !is.na(closing_fair_p),
         closing_overround >= 0.85, closing_overround <= 1.25) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L, setequal(tolower(runner_name), c("yes", "no"))) |>
  summarise(
    bf_date = first(as.Date(match_date)), event_name = first(event_name),
    bf_yes_c = closing_fair_p[tolower(runner_name) == "yes"],
    bf_yes_o = open_fair_p[tolower(runner_name) == "yes"],
    ltp_yes_c = closing_ltp[tolower(runner_name) == "yes"],
    ltp_no_c  = closing_ltp[tolower(runner_name) == "no"],
    ltp_yes_o = open_ltp[tolower(runner_name) == "yes"],
    ltp_no_o  = open_ltp[tolower(runner_name) == "no"],
    yes_won = won[tolower(runner_name) == "yes"], .groups = "drop"
  )
ep_170 <- parse_ev_pair(co170_raw$event_name)
co170_mkts <- bind_cols(co170_raw, ep_170) |>
  filter(!is.na(k1), !is.na(k2)) |>
  mutate(pair_key = paste(pmin(k1, k2), pmax(k1, k2), sep = " || ")) |>
  inner_join(stage_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 2) |> arrange(date_diff) |> distinct(market_id, .keep_all = TRUE) |>
  mutate(is_dido = tournament %in% DARTS_DEFAULTS$dido_tournaments,
         fmt = case_when(is_dido ~ "WGP_DIDO", is_sets ~ "SET_PLAY", TRUE ~ "LEG_PLAY"))

wmh_raw <- bp_raw |>
  filter(market_type == "WIN_MOST180_HICHECK", !is.na(won), !is.na(closing_ltp), closing_ltp > 1.01,
         as.Date(match_date) >= as.Date("2024-01-01"))
ep_wmh <- parse_ev_pair(wmh_raw$event_name)
wmh_mkts <- bind_cols(wmh_raw, ep_wmh) |>
  mutate(rkey = make_player_key(normalize_player_name(runner_name)),
         role = case_when(rkey == k1 ~ "p1", rkey == k2 ~ "p2", TRUE ~ NA_character_)) |>
  filter(!is.na(role)) |>
  group_by(market_id) |>
  filter(n() == 2L, setequal(role, c("p1", "p2")), sum(won) <= 1L) |>
  summarise(
    bf_date = first(as.Date(match_date)), event_name = first(event_name),
    k1 = first(k1), k2 = first(k2),
    pair_key = paste(min(first(k1), first(k2)), max(first(k1), first(k2)), sep = " || "),
    ltp1_c = closing_ltp[role == "p1"], ltp2_c = closing_ltp[role == "p2"],
    ltp1_o = open_ltp[role == "p1"],    ltp2_o = open_ltp[role == "p2"],
    w1 = won[role == "p1"], w2 = won[role == "p2"],
    won_role = if_else(won[role == "p1"] == 1L, "p1", if_else(won[role == "p2"] == 1L, "p2", "neither")),
    .groups = "drop"
  ) |>
  mutate(
    bf_p1_c = pmin(0.95, 0.985 / ltp1_c), bf_p2_c = pmin(0.95, 0.985 / ltp2_c),
    bf_ne_c = pmax(0.02, 1.0 - bf_p1_c - bf_p2_c),
    s_c     = bf_p1_c + bf_p2_c + bf_ne_c,
    bf_p1_c = bf_p1_c / s_c, bf_p2_c = bf_p2_c / s_c, bf_ne_c = bf_ne_c / s_c,
    bf_p1_o = if_else(!is.na(ltp1_o) & ltp1_o > 1.01, pmin(0.95, 0.985 / ltp1_o), NA_real_),
    bf_p2_o = if_else(!is.na(ltp2_o) & ltp2_o > 1.01, pmin(0.95, 0.985 / ltp2_o), NA_real_),
    bf_ne_o = if_else(!is.na(bf_p1_o) & !is.na(bf_p2_o), pmax(0.02, 1.0 - bf_p1_o - bf_p2_o), NA_real_),
    s_o     = bf_p1_o + bf_p2_o + bf_ne_o,
    bf_p1_o = bf_p1_o / s_o, bf_p2_o = bf_p2_o / s_o, bf_ne_o = bf_ne_o / s_o
  ) |>
  select(-s_c, -s_o) |>
  inner_join(stage_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 2) |> arrange(date_diff) |> distinct(market_id, .keep_all = TRUE) |>
  mutate(is_dido = tournament %in% DARTS_DEFAULTS$dido_tournaments,
         fmt = case_when(is_dido ~ "WGP_DIDO", is_sets ~ "SET_PLAY", TRUE ~ "LEG_PLAY"),
         split = if_else(match_date < HOLDOUT_DATE, "TUNE", "HOLDOUT"))

cli_alert_success(
  "Checkout markets matched: HIGHEST_CO_PLAYER n={nrow(hco_p_mkts)} | 170_CHECKOUT n={nrow(co170_mkts)} | WIN_MOST180_HICHECK (2024-25) n={nrow(wmh_mkts)} (TUNE={sum(wmh_mkts$split=='TUNE')}, HOLDOUT={sum(wmh_mkts$split=='HOLDOUT')})"
)

# ==============================================================================
# 4. Daily Strictly Causal Pre-Match Ratings (as_of_date = match_date - 1)
# ==============================================================================
cli_h1("4. Loading/computing strictly causal daily ratings (as_of_date = match_date - 1)")

need_pairs <- bind_rows(
  t180_primary |> select(match_date, k1, k2),
  hco_p_mkts   |> select(match_date, k1, k2),
  co170_mkts   |> select(match_date, k1, k2),
  wmh_mkts     |> select(match_date, k1, k2)
) |> distinct()

daily_4b_fp <- file.path(out_dir, "exp4b_daily_ratings.parquet")
rat_pool <- bind_rows(
  if (file.exists(file.path(out_dir, "expC_daily_ratings_180s.parquet")))
    read_parquet(file.path(out_dir, "expC_daily_ratings_180s.parquet")) |> mutate(match_date = as.Date(match_date))
  else tibble::tibble(),
  if (file.exists(daily_4b_fp))
    read_parquet(daily_4b_fp) |> mutate(match_date = as.Date(match_date))
  else tibble::tibble()
) |> distinct(match_date, player_key, .keep_all = TRUE)

need_keys_by_d <- bind_rows(
  need_pairs |> transmute(match_date, player_key = k1),
  need_pairs |> transmute(match_date, player_key = k2)
) |> distinct()

missing_kd <- if (nrow(rat_pool) > 0L) {
  anti_join(need_keys_by_d, rat_pool |> select(match_date, player_key), by = c("match_date", "player_key"))
} else {
  need_keys_by_d
}

if (nrow(missing_kd) > 0L) {
  miss_dates <- sort(unique(missing_kd$match_date))
  cli_alert_info("Computing causal daily ratings for {length(miss_dates)} missing date(s)...")
  need_by_d <- split(missing_kd$player_key, as.character(missing_kd$match_date))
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
    suppressPackageStartupMessages({
      library(dplyr); library(data.table); data.table::setDTthreads(1L); devtools::load_all(pkg_root, quiet = TRUE)
    })
  })
  parts <- parallel::parLapplyLB(cl, d_list, function(d_chr) {
    compute_one_d(d_chr, all_m, pbp_m, unique(need_by_d[[d_chr]]))
  })
  parallel::stopCluster(cl)
  on.exit(NULL)
  rat_pool <- bind_rows(rat_pool, bind_rows(parts)) |> distinct(match_date, player_key, .keep_all = TRUE)
  write_parquet(rat_pool, daily_4b_fp)
}
cli_alert_success("Daily causal ratings ready: {nrow(rat_pool)} player-dates across {length(unique(rat_pool$match_date))} dates")

attach_ratings_and_fold <- function(df) {
  out <- df |>
    left_join(rat_pool |> rename(k1 = player_key, avg1 = avg_skill, bt1 = bt_theta, vol1 = vol_sd, sd1 = rating_sd, n1 = n_matches),
              by = c("match_date", "k1")) |>
    left_join(rat_pool |> rename(k2 = player_key, avg2 = avg_skill, bt2 = bt_theta, vol2 = vol_sd, sd2 = rating_sd, n2 = n_matches),
              by = c("match_date", "k2")) |>
    mutate(
      avg1 = coalesce(avg1, 83.0), avg2 = coalesce(avg2, 83.0),
      bt1  = coalesce(bt1, -0.35), bt2  = coalesce(bt2, -0.35),
      vol1 = coalesce(vol1, 5.8),  vol2 = coalesce(vol2, 5.8),
      sd1  = coalesce(sd1, 4.5),   sd2  = coalesce(sd2, 4.5),
      vol_mult = sqrt(0.5 * (vol1^2 + vol2^2)) / 5.8
    )
  out$b0_f  <- 0.51
  out$eta_f <- 0.0
  out$msd_f <- 0.25
  for (fi in seq_len(nrow(wf_fp))) {
    fp <- wf_fp[fi, ]
    idx <- which(out$match_date >= fp$test_start & out$match_date < fp$test_end)
    if (length(idx) == 0L) next
    out$b0_f[idx]  <- fp$b0
    out$eta_f[idx] <- fp$eta_scale * (fp$b_avg * (out$avg1[idx] - out$avg2[idx]) +
                                        fp$b_bt * (out$bt1[idx] - out$bt2[idx]))
    out$msd_f[idx] <- ifelse(out$is_sets[idx], max(0.20, fp$msd_sets), max(0.20, fp$msd_legs))
  }
  out
}

# ==============================================================================
# 5. Strictly < match_date Causal PBP 180s & Checkout Tail Features
# ==============================================================================
cli_h1("5. Building strictly < match_date PBP 180s & Checkout Tail features")

v_dt <- as.data.table(visits)
v_sc <- v_dt[!is.na(score_before) & score_before > 170L & !is.na(turn_score)]
v_per_m <- v_sc[, .(
  n_sv_v    = .N,
  n_180_v   = sum(turn_score == 180L),
  n_17x_t19 = sum(turn_score %in% c(177L, 174L, 171L))
), by = .(match_id, player_key)]

pbp_dt <- as.data.table(pbp_m)[!is.na(match_date) & !is.na(legs_played) & legs_played > 0]
pbp_dt <- merge(
  pbp_dt[, .(match_id, player_key, match_date = as.Date(match_date),
             legs_played, legs_won, n_scoring_visits, n_180, n_140_plus, pbp_3da)],
  v_per_m, by = c("match_id", "player_key"), all.x = TRUE
)
pbp_dt[is.na(n_17x_t19), `:=`(n_sv_v = n_scoring_visits, n_180_v = n_180, n_17x_t19 = 0L)]
setkey(pbp_dt, player_key, match_date)
pbp_map <- split(pbp_dt, by = "player_key", keep.by = FALSE)

m_date_lut <- unique(pbp_dt[, .(match_id, match_date)])
v_co <- v_dt[is_checkout == TRUE & !is.na(score_before) & score_before >= 2L & score_before <= 170L,
             .(match_id, player_key, co_score = as.integer(score_before))]
v_co <- merge(v_co, m_date_lut, by = "match_id", all.x = FALSE)
v_co_per_m <- v_co[, .(
  n_co_legs = .N,
  n_ton_co  = sum(co_score >= 100L),
  n_120_co  = sum(co_score >= 121L),
  n_170_co  = sum(co_score == 170L)
), by = .(player_key, match_date)]
setkey(v_co_per_m, player_key, match_date)
co_map <- split(v_co_per_m, by = "player_key", keep.by = FALSE)
cli_alert_success("Prepared {nrow(v_co)} PBP checkout finishes across {nrow(v_co_per_m)} player-dates")

get_player_180_feats <- function(pk, d) {
  h <- pbp_map[[pk]]
  if (is.null(h) || nrow(h) == 0L) {
    return(c(wl_f = 0, w180_f = 0, wl_s = 0, w180_s = 0, w140_s = 0, w17x_s = 0, raw_sv = 0, max_d = -Inf))
  }
  idx <- which(h$match_date < d)
  if (length(idx) == 0L) {
    return(c(wl_f = 0, w180_f = 0, wl_s = 0, w180_s = 0, w140_s = 0, w17x_s = 0, raw_sv = 0, max_d = -Inf))
  }
  hh <- h[idx]
  da <- as.numeric(d - hh$match_date)
  wf <- 0.50 * 0.5^(da / 60.0) + 0.50 * 0.5^(da / 240.0)
  ws <- 0.5^(da / 365.0)
  c(
    wl_f = sum(wf * hh$legs_played), w180_f = sum(wf * hh$n_180),
    wl_s = sum(ws * hh$legs_played), w180_s = sum(ws * hh$n_180),
    w140_s = sum(ws * hh$n_140_plus), w17x_s = sum(ws * hh$n_17x_t19),
    raw_sv = sum(hh$n_scoring_visits), max_d = as.numeric(max(hh$match_date))
  )
}

get_player_co_feats <- function(pk, d) {
  h <- co_map[[pk]]
  if (is.null(h) || nrow(h) == 0L) return(c(w_co_n = 0, w_ton = 0, w_120 = 0, w_170 = 0, max_d = -Inf))
  idx <- which(h$match_date < d)
  if (length(idx) == 0L) return(c(w_co_n = 0, w_ton = 0, w_120 = 0, w_170 = 0, max_d = -Inf))
  hh <- h[idx]
  ws <- 0.5^(as.numeric(d - hh$match_date) / 365.0)
  c(w_co_n = sum(ws * hh$n_co_legs), w_ton = sum(ws * hh$n_ton_co),
    w_120 = sum(ws * hh$n_120_co), w_170 = sum(ws * hh$n_170_co), max_d = as.numeric(max(hh$match_date)))
}

attach_180_co_feats <- function(df) {
  n <- nrow(df)
  f1 <- matrix(0, n, 8L); f2 <- matrix(0, n, 8L)
  c1 <- matrix(0, n, 5L); c2 <- matrix(0, n, 5L)
  max_lk <- -Inf
  for (i in seq_len(n)) {
    d_i <- df$match_date[i]
    a1 <- get_player_180_feats(df$k1[i], d_i); a2 <- get_player_180_feats(df$k2[i], d_i)
    b1 <- get_player_co_feats(df$k1[i], d_i);  b2 <- get_player_co_feats(df$k2[i], d_i)
    for (md_v in c(a1[8], a2[8], b1[5], b2[5])) {
      if (is.finite(md_v)) max_lk <- max(max_lk, md_v - as.numeric(d_i))
    }
    f1[i, ] <- a1; f2[i, ] <- a2; c1[i, ] <- b1; c2[i, ] <- b2
  }
  stopifnot(max_lk <= -1.0)
  colnames(f1) <- paste0("p1_", c("wl_f","w180_f","wl_s","w180_s","w140_s","w17x_s","raw_sv","max_d"))
  colnames(f2) <- paste0("p2_", c("wl_f","w180_f","wl_s","w180_s","w140_s","w17x_s","raw_sv","max_d"))
  colnames(c1) <- paste0("p1_", c("w_co_n","w_ton","w_120","w_170","co_max_d"))
  colnames(c2) <- paste0("p2_", c("w_co_n","w_ton","w_120","w_170","co_max_d"))
  bind_cols(df, as_tibble(f1[, 1:7]), as_tibble(f2[, 1:7]), as_tibble(c1[, 1:4]), as_tibble(c2[, 1:4]))
}

pbp_daily <- pbp_dt[, .(
  legs = sum(legs_played), n180 = sum(n_180), sv = sum(n_scoring_visits),
  n140 = sum(n_140_plus), n17x = sum(n_17x_t19),
  w_3da = sum(pbp_3da * legs_played, na.rm = TRUE),
  w_3da_den = sum(fifelse(is.finite(pbp_3da), legs_played, 0))
), by = .(player_key, match_date)]
setorder(pbp_daily, player_key, match_date)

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
      wl_f1[k]   <- wl_f1[k - 1L]   * df1; wl_f2[k]   <- wl_f2[k - 1L]   * df2
      w180_f1[k] <- w180_f1[k - 1L] * df1; w180_f2[k] <- w180_f2[k - 1L] * df2
      wl_s[k]    <- wl_s[k - 1L]    * ds;  w180_s[k]  <- w180_s[k - 1L]  * ds
      w140_s[k]  <- w140_s[k - 1L]  * ds;  w17x_s[k]  <- w17x_s[k - 1L]  * ds
      a_num[k]   <- a_num[k - 1L]   * da1; a_den[k]   <- a_den[k - 1L]   * da1
    }
    out_wl_f[k]   <- 0.5 * (wl_f1[k] + wl_f2[k])
    out_w180_f[k] <- 0.5 * (w180_f1[k] + w180_f2[k])
    out_wl_s[k]   <- wl_s[k]; out_w180_s[k] <- w180_s[k]
    out_w140_s[k] <- w140_s[k]; out_w17x_s[k] <- w17x_s[k]
    out_avg[k]    <- if (a_den[k] > 0) (a_num[k] + 40 * 88.0) / (a_den[k] + 40) else 88.0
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

fit_pbp_rate_model <- function(cutoff_date) {
  tr <- pbp_daily[match_date < cutoff_date & legs > 0]
  if (nrow(tr) < 500L) return(list(pr_a = -4.2, pr_b = 0.030, n0_f = 45.0, n0_s = 60.0, fitted = FALSE))
  m_pr <- glm(n180 ~ offset(log(legs)) + pre_avg, data = tr, family = poisson())
  pr_a <- unname(coef(m_pr)[1]); pr_b <- unname(coef(m_pr)[2])
  pr_rate <- exp(pr_a + pr_b * tr$pre_avg)
  n0_s <- 60.0
  eb_slow   <- (tr$pre_w180_s + n0_s * pr_rate) / (tr$pre_wl_s + n0_s)
  log_pr    <- log(pmax(0.01, pr_rate))
  res_180   <- log(pmax(0.01, eb_slow)) - log_pr
  t17x_base <- sum(tr$pre_w17x_s) / max(1, sum(tr$pre_w180_s + tr$pre_w17x_s))
  t17x_shr  <- (tr$pre_w17x_s + 15.0 * t17x_base) / (tr$pre_w180_s + tr$pre_w17x_s + 15.0) - t17x_base
  r140_base <- sum(tr$pre_w180_s) / max(1, sum(tr$pre_w140_s))
  r140_shr  <- (tr$pre_w180_s + 30.0 * r140_base) / (tr$pre_w140_s + 30.0) - r140_base
  idx_f <- which(tr$pre_wl_s >= 5)
  fit_df <- data.frame(
    n180 = tr$n180[idx_f], legs = tr$legs[idx_f],
    log_pr = log_pr[idx_f], res_180 = res_180[idx_f],
    t17x_shr = t17x_shr[idx_f], r140_shr = r140_shr[idx_f]
  )
  m_c1b <- glm(n180 ~ offset(log(legs) + log_pr) + res_180 + t17x_shr + r140_shr, data = fit_df, family = poisson())
  list(pr_a = pr_a, pr_b = pr_b, n0_f = 45.0, n0_s = n0_s,
       t17x_base = t17x_base, r140_base = r140_base, c1b_cf = coef(m_c1b), fitted = TRUE)
}

predict_player_rates <- function(rmod, avg, wl_f, w180_f, wl_s, w180_s, w140_s, w17x_s, mode = c("2H", "C1b")) {
  mode <- match.arg(mode)
  pr_rate <- pmin(0.60, pmax(0.03, exp(rmod$pr_a + rmod$pr_b * avg)))
  if (mode == "2H" || !isTRUE(rmod$fitted)) return((w180_f + rmod$n0_f * pr_rate) / (wl_f + rmod$n0_f))
  eb_slow  <- (w180_s + rmod$n0_s * pr_rate) / (wl_s + rmod$n0_s)
  log_pr   <- log(pr_rate)
  res_180  <- log(pmax(0.01, eb_slow)) - log_pr
  t17x_shr <- (w17x_s + 15.0 * rmod$t17x_base) / (w180_s + w17x_s + 15.0) - rmod$t17x_base
  r140_shr <- (w180_s + 30.0 * rmod$r140_base) / (w140_s + 30.0) - rmod$r140_base
  cf <- rmod$c1b_cf
  pmin(0.65, pmax(0.02, exp(log_pr + cf[1] + cf["res_180"] * res_180 +
                              cf["t17x_shr"] * t17x_shr + cf["r140_shr"] * r140_shr)))
}

# ==============================================================================
# 6. Precomputed Exact DP Match-Legs Grids + Fast Coupled NB-GH Total 180s Engine
# ==============================================================================

dp_match_legs_dist <- function(ph1, ph2, first_to = 6L, is_sets = FALSE, first_to_legs = 3L) {
  ph1 <- min(1 - 1e-6, max(1e-6, as.numeric(ph1)))
  ph2 <- min(1 - 1e-6, max(1e-6, as.numeric(ph2)))
  ft  <- max(if (isTRUE(is_sets)) 2L else 1L, as.integer(first_to))

  dp_legs_term <- function(L, p1_starts) {
    P <- matrix(0.0, L + 1L, L + 1L)
    P[1L, 1L] <- 1.0
    for (leg in seq_len(2L * L - 1L)) {
      p1_srv <- if ((leg %% 2L) == 1L) p1_starts else !p1_starts
      pw1 <- if (p1_srv) ph1 else (1.0 - ph2)
      a_lo <- max(0L, (leg - 1L) - (L - 1L))
      a_hi <- min(L - 1L, leg - 1L)
      if (a_lo <= a_hi) {
        for (a in a_lo:a_hi) {
          b <- (leg - 1L) - a
          pr <- P[a + 1L, b + 1L]
          if (pr > 0) {
            P[a + 2L, b + 1L] <- P[a + 2L, b + 1L] + pr * pw1
            P[a + 1L, b + 2L] <- P[a + 1L, b + 2L] + pr * (1.0 - pw1)
            P[a + 1L, b + 1L] <- 0.0
          }
        }
      }
    }
    P
  }

  if (!isTRUE(is_sets)) {
    P <- 0.5 * (dp_legs_term(ft, TRUE) + dp_legs_term(ft, FALSE))
    max_L <- 2L * ft - 1L
    p_L <- numeric(max_L)
    for (b in 0:(ft - 1L)) p_L[ft + b] <- p_L[ft + b] + P[ft + 1L, b + 1L]
    for (a in 0:(ft - 1L)) p_L[a + ft] <- p_L[a + ft] + P[a + 1L, ft + 1L]
    return(list(legs = seq_len(max_L), prob = p_L))
  }

  Ls <- max(2L, as.integer(first_to_legs))
  max_sl <- 2L * Ls - 1L
  get_set_vecs <- function(p1_starts) {
    Ps <- dp_legs_term(Ls, p1_starts)
    w1_v <- numeric(max_sl); w2_v <- numeric(max_sl)
    for (b in 0:(Ls - 1L)) w1_v[Ls + b] <- Ps[Ls + 1L, b + 1L]
    for (a in 0:(Ls - 1L)) w2_v[a + Ls] <- Ps[a + 1L, Ls + 1L]
    list(w1 = w1_v, w2 = w2_v)
  }
  sv1 <- get_set_vecs(TRUE); sv2 <- get_set_vecs(FALSE)
  max_L <- (2L * ft - 1L) * max_sl

  run_set_dp <- function(p1_starts_match) {
    cur <- list("0_0" = numeric(max_L))
    out_p <- numeric(max_L)
    for (sn in seq_len(2L * ft - 1L)) {
      p1_srv_set <- if ((sn %% 2L) == 1L) p1_starts_match else !p1_starts_match
      sv <- if (p1_srv_set) sv1 else sv2
      nxt <- list()
      for (nm in names(cur)) {
        ab <- as.integer(strsplit(nm, "_", fixed = TRUE)[[1]])
        s1 <- ab[1]; s2 <- ab[2]
        vec <- cur[[nm]]
        if (sn == 1L) {
          v_w1 <- numeric(max_L); v_w1[seq_len(max_sl)] <- sv$w1
          v_w2 <- numeric(max_L); v_w2[seq_len(max_sl)] <- sv$w2
        } else {
          nz <- which(vec > 1e-12)
          if (!length(nz)) next
          v_w1 <- numeric(max_L); v_w2 <- numeric(max_L)
          for (d_l in Ls:max_sl) {
            if (sv$w1[d_l] > 0) v_w1[nz + d_l] <- v_w1[nz + d_l] + vec[nz] * sv$w1[d_l]
            if (sv$w2[d_l] > 0) v_w2[nz + d_l] <- v_w2[nz + d_l] + vec[nz] * sv$w2[d_l]
          }
        }
        if (s1 + 1L >= ft) out_p <- out_p + v_w1 else {
          k_nxt <- paste0(s1 + 1L, "_", s2)
          nxt[[k_nxt]] <- if (is.null(nxt[[k_nxt]])) v_w1 else (nxt[[k_nxt]] + v_w1)
        }
        if (s2 + 1L >= ft) out_p <- out_p + v_w2 else {
          k_nxt <- paste0(s1, "_", s2 + 1L)
          nxt[[k_nxt]] <- if (is.null(nxt[[k_nxt]])) v_w2 else (nxt[[k_nxt]] + v_w2)
        }
      }
      cur <- nxt
    }
    out_p
  }
  list(legs = seq_len(max_L), prob = 0.5 * (run_set_dp(TRUE) + run_set_dp(FALSE)))
}

# Precompute per-match (w_gl, l_gl, z_gl) exact DP leg grids ONCE (100x faster, identical math!)
precompute_match_leg_grids <- function(df) {
  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  n <- nrow(df)
  grids <- vector("list", n)
  for (i in seq_len(n)) {
    is_s <- isTRUE(df$is_sets[i])
    is_d <- isTRUE(df$is_dido[i])
    ft   <- max(if (is_s) 2L else 1L, as.integer(df$first_to[i]))
    ftl  <- as.integer(df$first_to_legs[i])
    is_wc <- is_s && !is_d
    sd_m <- if (is_wc) 0.60 else 1.0
    form_sd_eff <- df$msd_f[i] * sd_m
    damp <- if (is_s) (3.0 / max(3.0, ft))^0.175 else (6.0 / max(6.0, ft))^0.12
    sd_form <- (if (is_s) 0.24 else 0.20) * damp * df$vol_mult[i] * sd_m

    w_ex <- numeric(); l_ex <- numeric(); f1_ex <- numeric(); f2_ex <- numeric()
    w_el <- numeric(7L); l_el <- numeric(7L); f1_el <- numeric(7L); f2_el <- numeric(7L)

    for (g in seq_along(gh_z)) {
      z <- gh_z[g]
      eta_g <- df$eta_f[i] + form_sd_eff * z
      ph1_g <- stats::plogis(df$b0_f[i] + eta_g)
      ph2_g <- stats::plogis(df$b0_f[i] - eta_g)
      ef1   <- exp( 0.55 * sd_form * z)
      ef2   <- exp(-0.55 * sd_form * z)

      ld <- dp_match_legs_dist(ph1_g, ph2_g, first_to = ft, is_sets = is_s, first_to_legs = ftl)
      nz <- which(ld$prob > 1e-4)
      pw <- ld$prob[nz]; pw <- pw / sum(pw)
      w_ex  <- c(w_ex,  gh_w[g] * pw)
      l_ex  <- c(l_ex,  ld$legs[nz])
      f1_ex <- c(f1_ex, rep(ef1, length(nz)))
      f2_ex <- c(f2_ex, rep(ef2, length(nz)))

      w_el[g]  <- gh_w[g]
      l_el[g]  <- sum(ld$legs * ld$prob)
      f1_el[g] <- ef1
      f2_el[g] <- ef2
    }
    grids[[i]] <- list(
      w_ex = w_ex, l_ex = l_ex, f1_ex = f1_ex, f2_ex = f2_ex,
      w_el = w_el, l_el = l_el, f1_el = f1_el, f2_el = f2_el
    )
  }
  grids
}

# Fast exact P(N1 + N2 > line) from precomputed leg grid!
# Exact property: when N1 ~ NB(mu1, k_d) and N2 ~ NB(mu2, k_d), we evaluate exact convolution
# of P(N1) and P(N2) for small grids, or exact P(N1+N2 > k_cut) directly in O(max_n) vectorized!
prob_over_from_grid <- function(grid, r1, r2, stage_m, k_disp, line, use_exact_legs = TRUE) {
  w  <- if (use_exact_legs) grid$w_ex  else grid$w_el
  ll <- if (use_exact_legs) grid$l_ex  else grid$l_el
  f1 <- if (use_exact_legs) grid$f1_ex else grid$f1_el
  f2 <- if (use_exact_legs) grid$f2_ex else grid$f2_el

  mu1_v <- pmax(0.01, ll * r1 * stage_m * f1)
  mu2_v <- pmax(0.01, ll * r2 * stage_m * f2)
  k_cut <- as.integer(floor(line)) # Over wins iff N1 + N2 >= k_cut + 1, i.e., 1 - P(N1 + N2 <= k_cut)
  if (k_cut < 0L) return(1 - 1e-6)
  kk <- 0:k_cut
  p_le <- 0.0
  # Exact P(N1 + N2 <= k_cut) = sum_{j=0}^{k_cut} P(N1 = j) * P(N2 <= k_cut - j) in O(k_cut) without FFT overhead!
  for (m in seq_along(w)) {
    p1 <- stats::dnbinom(kk, size = k_disp, mu = mu1_v[m])
    F2 <- stats::pnbinom(k_cut - kk, size = k_disp, mu = mu2_v[m])
    p_le <- p_le + w[m] * sum(p1 * F2)
  }
  pmin(1 - 1e-6, pmax(1e-6, 1.0 - p_le))
}

# ==============================================================================
# 7. Attach Features, Precompute DP Grids, & Evaluate Total 180s OOS
# ==============================================================================
cli_h1("6. Evaluating Match Total 180s Over/Under (TUNE <2025-07-01 -> UNTOUCHED HOLDOUT >=2025-07-01 + 12-Fold WF)")

t180_p_df <- attach_180_co_feats(attach_ratings_and_fold(t180_primary))
mkt_feat_cols <- setdiff(names(t180_p_df), names(t180_all))
t180_all_df <- t180_all |>
  inner_join(t180_p_df |> select(market_id, all_of(mkt_feat_cols)), by = "market_id")

t_g <- proc.time()[[3]]
leg_grids <- precompute_match_leg_grids(t180_p_df)
cli_alert_success("Precomputed exact DP leg-count distributions for {length(leg_grids)} matches in {round(proc.time()[[3]] - t_g, 2)}s!")

score_tot180_vec <- function(df, grids, r1_vec, r2_vec, fmt_params, use_exact_legs = TRUE) {
  n <- nrow(df)
  out <- numeric(n)
  for (i in seq_len(n)) {
    fp <- fmt_params[[df$fmt[i]]]
    out[i] <- prob_over_from_grid(grids[[i]], r1_vec[i], r2_vec[i], fp$stage_m, fp$k_disp, df$line[i], use_exact_legs)
  }
  out
}

DEFAULT_T180_PARAMS <- list(
  LEG_PLAY = list(stage_m = 1.00, k_disp = 7.5),
  SET_PLAY = list(stage_m = 0.72, k_disp = 30.0),
  WGP_DIDO = list(stage_m = 0.52, k_disp = 30.0)
)

fit_tot180_format_params <- function(df_tr, grids_tr, r1_tr, r2_tr, reg_w = 2.0) {
  out_p <- DEFAULT_T180_PARAMS
  for (fm in c("LEG_PLAY", "SET_PLAY", "WGP_DIDO")) {
    idx <- which(df_tr$fmt == fm)
    if (length(idx) < 15L) next
    sub <- df_tr[idx, ]; gs <- grids_tr[idx]; r1s <- r1_tr[idx]; r2s <- r2_tr[idx]; y <- sub$over_won
    def <- DEFAULT_T180_PARAMS[[fm]]

    sm_grid <- if (fm == "WGP_DIDO") {
      c(0.50, 0.60, 0.70, 0.80, 0.90)
    } else if (fm == "SET_PLAY") {
      c(0.80, 0.90, 1.00, 1.10, 1.20)
    } else {
      c(0.90, 1.00, 1.05, 1.10, 1.15, 1.20)
    }
    kd_grid <- c(4.0, 8.0, 15.0, 40.0, 200.0)

    best_loss <- Inf; best_cfg <- def
    for (sm in sm_grid) {
      for (kd in kd_grid) {
        po <- vapply(seq_len(nrow(sub)), function(k) {
          prob_over_from_grid(gs[[k]], r1s[k], r2s[k], sm, kd, sub$line[k], TRUE)
        }, numeric(1))
        nll <- -sum(y * log(po) + (1 - y) * log(1 - po))
        pen <- reg_w * ((sm - def$stage_m)^2 / 0.25 + (log(kd) - log(def$k_disp))^2 / 6.0)
        if (nll + pen < best_loss) {
          best_loss <- nll + pen
          best_cfg  <- list(stage_m = sm, k_disp = kd)
        }
      }
    }
    out_p[[fm]] <- best_cfg
  }
  out_p
}

get_rates <- function(df, rmod, mode) {
  r1 <- predict_player_rates(rmod, df$avg1, df$p1_wl_f, df$p1_w180_f, df$p1_wl_s, df$p1_w180_s, df$p1_w140_s, df$p1_w17x_s, mode)
  r2 <- predict_player_rates(rmod, df$avg2, df$p2_wl_f, df$p2_w180_f, df$p2_wl_s, df$p2_w180_s, df$p2_w140_s, df$p2_w17x_s, mode)
  list(r1 = r1, r2 = r2)
}

idx_tune <- which(t180_p_df$match_date < HOLDOUT_DATE)
idx_hold <- which(t180_p_df$match_date >= HOLDOUT_DATE)

rmod_tune <- fit_pbp_rate_model(HOLDOUT_DATE)
rt_2h_lk  <- get_rates(t180_p_df, rmod_tune, "2H")
rt_c1b_lk <- get_rates(t180_p_df, rmod_tune, "C1b")

fp_t1_lk <- fit_tot180_format_params(t180_p_df[idx_tune, ], leg_grids[idx_tune], rt_2h_lk$r1[idx_tune],  rt_2h_lk$r2[idx_tune])
fp_t2_lk <- fit_tot180_format_params(t180_p_df[idx_tune, ], leg_grids[idx_tune], rt_c1b_lk$r1[idx_tune], rt_c1b_lk$r2[idx_tune])

cat("\nTUNE-Locked (< 2025-07-01) Total 180s Format Params (ZERO Betfair odds!):\n")
for (fm in c("LEG_PLAY", "SET_PLAY", "WGP_DIDO")) {
  d0 <- DEFAULT_T180_PARAMS[[fm]]; d1 <- fp_t1_lk[[fm]]; d2 <- fp_t2_lk[[fm]]
  cat(sprintf("  %-9s | T0(def): m=%.2f k=%5.1f | T1(2H+DP): m=%.2f k=%5.1f | T2(C1b+DP): m=%.2f k=%5.1f\n",
              fm, d0$stage_m, d0$k_disp, d1$stage_m, d1$k_disp, d2$stage_m, d2$k_disp))
}

preds_t180_lk <- list(
  "T0: Shipped E[L] NB-GH (Defaults)"    = score_tot180_vec(t180_p_df, leg_grids, rt_2h_lk$r1,  rt_2h_lk$r2,  DEFAULT_T180_PARAMS, FALSE),
  "T1: Exact DP Legs NB-GH (2H PBP)"     = score_tot180_vec(t180_p_df, leg_grids, rt_2h_lk$r1,  rt_2h_lk$r2,  fp_t1_lk,            TRUE),
  "T2: Exact DP Legs NB-GH + C1b Style"  = score_tot180_vec(t180_p_df, leg_grids, rt_c1b_lk$r1, rt_c1b_lk$r2, fp_t2_lk,            TRUE)
)

cli_alert_info("Running 12-fold expanding quarterly walk-forward refit for Total 180s...")
fold_starts <- seq(as.Date("2024-01-01"), as.Date("2026-10-01"), by = "3 months")
preds_t180_wf <- lapply(names(preds_t180_lk), function(x) rep(NA_real_, nrow(t180_p_df)))
names(preds_t180_wf) <- names(preds_t180_lk)

for (fi in seq_along(fold_starts)) {
  t_s <- fold_starts[fi]
  t_e <- if (fi < length(fold_starts)) fold_starts[fi + 1L] else as.Date("2027-01-01")
  idx_te <- which(t180_p_df$match_date >= t_s & t180_p_df$match_date < t_e)
  if (!length(idx_te)) next
  rm_f   <- fit_pbp_rate_model(t_s)
  idx_tr <- which(t180_p_df$match_date < t_s)
  r_te_2h  <- get_rates(t180_p_df[idx_te, ], rm_f, "2H")
  r_te_c1b <- get_rates(t180_p_df[idx_te, ], rm_f, "C1b")
  if (length(idx_tr) >= 40L) {
    r_tr_2h  <- get_rates(t180_p_df[idx_tr, ], rm_f, "2H")
    r_tr_c1b <- get_rates(t180_p_df[idx_tr, ], rm_f, "C1b")
    fp1_f    <- fit_tot180_format_params(t180_p_df[idx_tr, ], leg_grids[idx_tr], r_tr_2h$r1,  r_tr_2h$r2)
    fp2_f    <- fit_tot180_format_params(t180_p_df[idx_tr, ], leg_grids[idx_tr], r_tr_c1b$r1, r_tr_c1b$r2)
  } else {
    fp1_f <- DEFAULT_T180_PARAMS; fp2_f <- DEFAULT_T180_PARAMS
  }
  preds_t180_wf[["T0: Shipped E[L] NB-GH (Defaults)"]][idx_te]   <- score_tot180_vec(t180_p_df[idx_te, ], leg_grids[idx_te], r_te_2h$r1,  r_te_2h$r2,  DEFAULT_T180_PARAMS, FALSE)
  preds_t180_wf[["T1: Exact DP Legs NB-GH (2H PBP)"]][idx_te]    <- score_tot180_vec(t180_p_df[idx_te, ], leg_grids[idx_te], r_te_2h$r1,  r_te_2h$r2,  fp1_f,               TRUE)
  preds_t180_wf[["T2: Exact DP Legs NB-GH + C1b Style"]][idx_te] <- score_tot180_vec(t180_p_df[idx_te, ], leg_grids[idx_te], r_te_c1b$r1, r_te_c1b$r2, fp2_f,               TRUE)
}

# ==============================================================================
# 8. Bootstrap & ROI Evaluation Helpers (Closing + Opening, Net 2% Comm, Cap <= $8)
# ==============================================================================
boot_paired <- function(x, cluster_id = NULL, n_boot = 2000L, seed = 20261210L) {
  ok <- is.finite(x)
  x <- x[ok]
  if (!is.null(cluster_id)) cluster_id <- cluster_id[ok]
  n <- length(x)
  if (n < 2L) return(list(est = mean(x), lo = NA_real_, hi = NA_real_, p_val = NA_real_))
  set.seed(seed)
  if (is.null(cluster_id)) {
    idx <- matrix(sample.int(n, n * n_boot, replace = TRUE), nrow = n, ncol = n_boot)
    bm  <- colMeans(matrix(x[idx], nrow = n, ncol = n_boot))
  } else {
    cl_u <- unique(cluster_id)
    nc   <- length(cl_u)
    grp_sum <- tapply(x, cluster_id, sum)
    grp_cnt <- tapply(x, cluster_id, length)
    s_v <- as.numeric(grp_sum); c_v <- as.numeric(grp_cnt)
    idx <- matrix(sample.int(nc, nc * n_boot, replace = TRUE), nrow = nc, ncol = n_boot)
    bm  <- colSums(matrix(s_v[idx], nrow = nc, ncol = n_boot)) /
           colSums(matrix(c_v[idx], nrow = nc, ncol = n_boot))
  }
  qs <- quantile(bm, c(0.025, 0.975), names = FALSE)
  p2 <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  list(est = mean(x), lo = qs[1], hi = qs[2], p_val = min(1.0, max(1 / n_boot, p2)))
}

eval_binary_ou <- function(y, p_mod, p_mkt, ltp_yes, ltp_no, label, split_name, bench_name,
                           cluster_id = NULL, edge_thr = 0.04) {
  ok <- is.finite(p_mod) & is.finite(p_mkt) & !is.na(y)
  y <- y[ok]; p_mod <- pmin(1 - 1e-6, pmax(1e-6, p_mod[ok])); p_mkt <- pmin(1 - 1e-6, pmax(1e-6, p_mkt[ok]))
  ltp_yes <- ltp_yes[ok]; ltp_no <- ltp_no[ok]
  if (!is.null(cluster_id)) cluster_id <- cluster_id[ok]

  llm <- -(y * log(p_mod) + (1 - y) * log(1 - p_mod))
  llk <- -(y * log(p_mkt) + (1 - y) * log(1 - p_mkt))
  bp  <- boot_paired(llm - llk, cluster_id = cluster_id)

  bets <- bind_rows(
    tibble::tibble(edge = p_mod - p_mkt,             odds = ltp_yes, won = as.integer(y == 1L)),
    tibble::tibble(edge = (1 - p_mod) - (1 - p_mkt), odds = ltp_no,  won = as.integer(y == 0L))
  ) |> filter(is.finite(odds), odds > 1.01, odds <= 8.0, edge > edge_thr)
  pnl  <- ifelse(bets$won == 1L, (bets$odds - 1) * 0.98, -1)
  roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_

  verdict <- if (is.na(bp$lo)) "INSUFFICIENT N" else if (bp$hi < 0) "BEATS MARKET" else if (bp$lo > 0) "MARKET BETTER" else "WITHIN NOISE"

  tibble::tibble(
    Split = split_name, Bench = bench_name, Model = label, n = length(y),
    model_ll = mean(llm), mkt_ll = mean(llk),
    dLL = bp$est, ci_lo = bp$lo, ci_hi = bp$hi, p_val = bp$p_val,
    cal_mod = 100 * mean(p_mod), cal_mkt = 100 * mean(p_mkt), cal_act = 100 * mean(y),
    bets_cap8 = length(pnl), roi_cap8_pct = roi8, verdict = verdict
  )
}

fmt_res <- function(tb) {
  tb |> transmute(
    Bench, Model, n,
    Mod_LL = sprintf("%.4f", model_ll),
    Mkt_LL = sprintf("%.4f", mkt_ll),
    dLL    = sprintf("%+.4f", dLL),
    CI_95  = sprintf("[%+.4f,%+.4f]", ci_lo, ci_hi),
    p_val  = sprintf("%.3f", p_val),
    CalM   = sprintf("%.1f%%", cal_mod),
    CalA   = sprintf("%.1f%%", cal_act),
    B8     = bets_cap8,
    ROI8   = if_else(is.finite(roi_cap8_pct), sprintf("%+.1f%%", roi_cap8_pct), "NA"),
    Verdict = verdict
  )
}

t180_slices <- list(
  list(src = "LK", idx = idx_tune,                                              lbl = "TUNE ALL (<2025-07-01)"),
  list(src = "LK", idx = idx_hold,                                              lbl = "HOLDOUT_LOCKED ALL (>=2025-07-01)"),
  list(src = "LK", idx = intersect(idx_hold, which(t180_p_df$fmt == "LEG_PLAY")), lbl = "HOLDOUT_LOCKED LEG_PLAY"),
  list(src = "LK", idx = intersect(idx_hold, which(t180_p_df$fmt == "SET_PLAY")), lbl = "HOLDOUT_LOCKED SET_PLAY (WC + Masters)"),
  list(src = "LK", idx = intersect(idx_hold, which(t180_p_df$fmt == "WGP_DIDO")), lbl = "HOLDOUT_LOCKED WGP_DIDO"),
  list(src = "WF", idx = seq_len(nrow(t180_p_df)),                              lbl = "WF12 ALL (2024-2026)"),
  list(src = "WF", idx = idx_hold,                                              lbl = "WF12 HOLDOUT (>=2025-07-01)")
)

all_t180_tbls <- list()
for (sp in t180_slices) {
  plist <- if (sp$src == "LK") preds_t180_lk else preds_t180_wf
  sub <- t180_p_df[sp$idx, ]
  rows_b <- list()
  for (nm in names(plist)) {
    p_v <- plist[[nm]][sp$idx]
    rows_b[[length(rows_b) + 1L]] <- eval_binary_ou(sub$over_won, p_v, sub$bf_over_c, sub$ltp_over_c, sub$ltp_under_c, nm, sp$lbl, "BF_CLOSE")
    rows_b[[length(rows_b) + 1L]] <- eval_binary_ou(sub$over_won, p_v, sub$bf_over_o, sub$ltp_over_o, sub$ltp_under_o, nm, sp$lbl, "BF_OPEN")
  }
  tb <- bind_rows(rows_b)
  cat("\n==================== TOTAL 180s:", sp$lbl, "====================\n")
  print(as.data.frame(fmt_res(tb)), row.names = FALSE, right = FALSE)
  all_t180_tbls[[length(all_t180_tbls) + 1L]] <- tb
}

# ALL priced lines in UNTOUCHED HOLDOUT (match-clustered bootstrap!)
idx_all_hold <- which(t180_all_df$match_date >= HOLDOUT_DATE)
sub_ah <- t180_all_df[idx_all_hold, ]
mkt_pos <- match(sub_ah$market_id, t180_p_df$market_id)
p_all_t1 <- vapply(seq_len(nrow(sub_ah)), function(i) {
  k <- mkt_pos[i]; fp <- fp_t1_lk[[sub_ah$fmt[i]]]
  prob_over_from_grid(leg_grids[[k]], rt_2h_lk$r1[k], rt_2h_lk$r2[k], fp$stage_m, fp$k_disp, sub_ah$line[i], TRUE)
}, numeric(1))
p_all_t2 <- vapply(seq_len(nrow(sub_ah)), function(i) {
  k <- mkt_pos[i]; fp <- fp_t2_lk[[sub_ah$fmt[i]]]
  prob_over_from_grid(leg_grids[[k]], rt_c1b_lk$r1[k], rt_c1b_lk$r2[k], fp$stage_m, fp$k_disp, sub_ah$line[i], TRUE)
}, numeric(1))

tb_all_lines <- bind_rows(
  eval_binary_ou(sub_ah$over_won, p_all_t1, sub_ah$bf_over_c, sub_ah$ltp_over_c, sub_ah$ltp_under_c,
                 "T1: Exact DP Legs NB-GH (2H PBP)", "HOLDOUT_ALL_LINES (Clustered CI)", "BF_CLOSE", cluster_id = sub_ah$market_id),
  eval_binary_ou(sub_ah$over_won, p_all_t1, sub_ah$bf_over_o, sub_ah$ltp_over_o, sub_ah$ltp_under_o,
                 "T1: Exact DP Legs NB-GH (2H PBP)", "HOLDOUT_ALL_LINES (Clustered CI)", "BF_OPEN",  cluster_id = sub_ah$market_id),
  eval_binary_ou(sub_ah$over_won, p_all_t2, sub_ah$bf_over_c, sub_ah$ltp_over_c, sub_ah$ltp_under_c,
                 "T2: Exact DP Legs NB-GH + C1b Style", "HOLDOUT_ALL_LINES (Clustered CI)", "BF_CLOSE", cluster_id = sub_ah$market_id),
  eval_binary_ou(sub_ah$over_won, p_all_t2, sub_ah$bf_over_o, sub_ah$ltp_over_o, sub_ah$ltp_under_o,
                 "T2: Exact DP Legs NB-GH + C1b Style", "HOLDOUT_ALL_LINES (Clustered CI)", "BF_OPEN",  cluster_id = sub_ah$market_id)
)
cat("\n==================== TOTAL 180s: HOLDOUT ALL PRICED LINES (Clustered CI) ====================\n")
print(as.data.frame(fmt_res(tb_all_lines)), row.names = FALSE, right = FALSE)
all_t180_tbls[[length(all_t180_tbls) + 1L]] <- tb_all_lines

# ==============================================================================
# 9. Empirical-Bayes Causal PBP Checkout Tail Model & Checkout Benchmarks
# ==============================================================================
cli_h1("7. Evaluating Empirical-Bayes PBP Checkout Tail Model on Checkout-Driven Betfair Markets")

fit_checkout_tail_model <- function(cutoff_date) {
  sub <- v_co[match_date < cutoff_date]
  cnts <- tabulate(sub$co_score, nbins = 170L)
  q0 <- cnts / max(1, sum(cnts))
  p_ton_base <- sum(q0[100:170]); p_170_base <- q0[170L]
  p_co_tr <- merge(
    v_co_per_m[match_date < cutoff_date],
    pbp_dt[match_date < cutoff_date, .(avg_3da = mean(pbp_3da, na.rm = TRUE)), by = .(player_key, match_date)],
    by = c("player_key", "match_date")
  )[is.finite(avg_3da) & n_co_legs > 0]
  cf_ton <- if (nrow(p_co_tr) >= 200L) {
    coef(glm(cbind(n_ton_co, n_co_legs - n_ton_co) ~ avg_3da, data = p_co_tr, family = binomial()))
  } else {
    c(`(Intercept)` = stats::qlogis(p_ton_base), avg_3da = 0.025)
  }
  list(q0 = q0, p_ton_base = p_ton_base, p_170_base = p_170_base, cf_ton = cf_ton, n_co_obs = nrow(sub))
}

build_player_co_pmf <- function(co_mod, avg_skill, w_co_n, w_ton, prior_n = 80.0) {
  pr_ton <- min(0.25, max(0.02, as.numeric(stats::plogis(co_mod$cf_ton[1] + co_mod$cf_ton[2] * avg_skill))))
  p_ton_i <- (w_ton + prior_n * pr_ton) / (w_co_n + prior_n)
  q <- co_mod$q0
  lo_sum <- sum(q[1:99]); hi_sum <- sum(q[100:170])
  if (hi_sum > 0 && lo_sum > 0) {
    q[100:170] <- q[100:170] * (p_ton_i / hi_sum)
    q[1:99]    <- q[1:99]    * ((1.0 - p_ton_i) / lo_sum)
  }
  q / sum(q)
}

predict_checkout_match <- function(q1, q2, r1_180, r2_180, eta_skill, b0, first_to, is_sets, first_to_legs,
                                   is_dido, match_form_sd, vol_mult, stage_m, k_disp) {
  F1 <- cumsum(q1); F2 <- cumsum(q2)
  p170_1 <- q1[170L]; p170_2 <- q2[170L]

  hco_given_w <- function(w1, w2) {
    if (w1 <= 0 && w2 <= 0) return(c(0, 1, 0))
    if (w1 <= 0) return(c(0, 0, 1))
    if (w2 <= 0) return(c(1, 0, 0))
    G1 <- F1^w1; G2 <- F2^w2
    pmf1 <- c(G1[1L], diff(G1)); pmf2 <- c(G2[1L], diff(G2))
    p_tie <- sum(pmf1 * pmf2)
    p_w1  <- sum(pmf1 * c(0.0, G2[-length(G2)]))
    c(p_w1, p_tie, max(0.0, 1.0 - p_w1 - p_tie))
  }

  gh_z <- c(-2.651961, -1.673552, -0.816288, 0.0, 0.816288, 1.673552, 2.651961)
  gh_w <- c(0.000972, 0.054516, 0.425607, 0.810265, 0.425607, 0.054516, 0.000972)
  gh_w <- gh_w / sum(gh_w)

  ft <- max(if (isTRUE(is_sets)) 2L else 1L, as.integer(first_to))
  ftl <- max(2L, as.integer(first_to_legs))
  is_wc_sets <- isTRUE(is_sets) && !isTRUE(is_dido)
  sd_m <- if (is_wc_sets) 0.60 else 1.0
  form_sd_eff <- match_form_sd * sd_m
  damp <- if (isTRUE(is_sets)) (3.0 / max(3.0, ft))^0.175 else (6.0 / max(6.0, ft))^0.12
  sd_form <- (if (isTRUE(is_sets)) 0.24 else 0.20) * damp * vol_mult * sd_m

  p_hco1 <- 0.0; p_170 <- 0.0; p_koto1 <- 0.0; p_koto2 <- 0.0
  for (g in seq_along(gh_z)) {
    z <- gh_z[g]; wg <- gh_w[g]
    eta_g <- eta_skill + form_sd_eff * z
    ph1_g <- stats::plogis(b0 + eta_g); ph2_g <- stats::plogis(b0 - eta_g)
    p_win1_g <- prob_match_integrated(eta_g, b0, 0.0, if (isTRUE(is_sets)) "sets" else "legs",
                                      ft, ftl, 0.5, tiebreak_deciding_set = (isTRUE(is_sets) && ft >= 4L && ftl == 3L))
    el_g <- expected_match_legs_dp(ph1_g, ph2_g, first_to = ft, is_sets = is_sets, first_to_legs = ftl)
    p_leg1_g <- 0.5 * (ph1_g + (1.0 - ph2_g))
    if (!isTRUE(is_sets)) {
      w1_if1 <- ft; w2_if1 <- max(0.5, el_g - ft)
      w2_if2 <- ft; w1_if2 <- max(0.5, el_g - ft)
    } else {
      w1_if1 <- max(ftl * ft, el_g * min(0.85, max(0.54, p_leg1_g + 0.08)))
      w2_if1 <- max(1.0, el_g - w1_if1)
      w2_if2 <- max(ftl * ft, el_g * min(0.85, max(0.54, (1.0 - p_leg1_g) + 0.08)))
      w1_if2 <- max(1.0, el_g - w2_if2)
    }

    h_if1 <- hco_given_w(w1_if1, w2_if1); h_if2 <- hco_given_w(w1_if2, w2_if2)
    p_hco1 <- p_hco1 + wg * (p_win1_g * (h_if1[1] + 0.5 * h_if1[2]) + (1.0 - p_win1_g) * (h_if2[1] + 0.5 * h_if2[2]))
    p_no170_if1 <- (1.0 - p170_1)^w1_if1 * (1.0 - p170_2)^w2_if1
    p_no170_if2 <- (1.0 - p170_1)^w1_if2 * (1.0 - p170_2)^w2_if2
    p_170 <- p_170 + wg * (1.0 - (p_win1_g * p_no170_if1 + (1.0 - p_win1_g) * p_no170_if2))

    m1_g <- max(0.02, el_g * r1_180 * stage_m * exp( 0.55 * sd_form * z))
    m2_g <- max(0.02, el_g * r2_180 * stage_m * exp(-0.55 * sd_form * z))
    mx <- min(50L, max(20L, as.integer(ceiling(max(m1_g, m2_g) + 6 * sqrt(max(m1_g, m2_g) + max(m1_g, m2_g)^2 / k_disp)))))
    d1 <- stats::dnbinom(0:mx, size = k_disp, mu = m1_g); d1 <- d1 / sum(d1)
    d2 <- stats::dnbinom(0:mx, size = k_disp, mu = m2_g); d2 <- d2 / sum(d2)
    p_m180_1_g <- sum(d1 * c(0.0, cumsum(d2[-length(d2)])))
    p_m180_2_g <- sum(d2 * c(0.0, cumsum(d1[-length(d1)])))

    p_koto1 <- p_koto1 + wg * (p_win1_g * p_m180_1_g * h_if1[1])
    p_koto2 <- p_koto2 + wg * ((1.0 - p_win1_g) * p_m180_2_g * h_if2[3])
  }
  c(p_hco1 = pmin(1 - 1e-6, pmax(1e-6, p_hco1)),
    p_170  = pmin(1 - 1e-6, pmax(1e-6, p_170)),
    p_koto1 = pmin(0.95, pmax(1e-6, p_koto1)),
    p_koto2 = pmin(0.95, pmax(1e-6, p_koto2)))
}

co_mod_tune <- fit_checkout_tail_model(HOLDOUT_DATE)
cat(sprintf("\nCausal PBP Checkout Tail Model (< 2025-07-01, n=%d finishes): base ton+ rate=%.2f%%, 170 rate=%.3f%%, 3DA slope=%.4f\n",
            co_mod_tune$n_co_obs, 100 * co_mod_tune$p_ton_base, 100 * co_mod_tune$p_170_base, co_mod_tune$cf_ton[2]))

score_checkout_df <- function(df_in) {
  df <- attach_180_co_feats(attach_ratings_and_fold(df_in))
  n <- nrow(df)
  res <- matrix(NA_real_, n, 4L)
  colnames(res) <- c("p_hco1", "p_170", "p_koto1", "p_koto2")
  cm_cache <- list(); rm_cache <- list()
  for (i in seq_len(n)) {
    d_i <- df$match_date[i]
    cut_d <- if (d_i >= HOLDOUT_DATE) HOLDOUT_DATE else as.Date(cut(d_i, "quarter"))
    ck <- as.character(cut_d)
    if (is.null(cm_cache[[ck]])) {
      cm_cache[[ck]] <- fit_checkout_tail_model(cut_d)
      rm_cache[[ck]] <- fit_pbp_rate_model(cut_d)
    }
    cm <- cm_cache[[ck]]; rm <- rm_cache[[ck]]
    r1 <- predict_player_rates(rm, df$avg1[i], df$p1_wl_f[i], df$p1_w180_f[i], df$p1_wl_s[i], df$p1_w180_s[i], df$p1_w140_s[i], df$p1_w17x_s[i], "2H")
    r2 <- predict_player_rates(rm, df$avg2[i], df$p2_wl_f[i], df$p2_w180_f[i], df$p2_wl_s[i], df$p2_w180_s[i], df$p2_w140_s[i], df$p2_w17x_s[i], "2H")
    q1 <- build_player_co_pmf(cm, df$avg1[i], df$p1_w_co_n[i], df$p1_w_ton[i])
    q2 <- build_player_co_pmf(cm, df$avg2[i], df$p2_w_co_n[i], df$p2_w_ton[i])
    fp <- DEFAULT_T180_PARAMS[[df$fmt[i]]]
    res[i, ] <- predict_checkout_match(
      q1, q2, r1, r2,
      eta_skill = df$eta_f[i], b0 = df$b0_f[i],
      first_to = df$first_to[i], is_sets = isTRUE(df$is_sets[i]), first_to_legs = df$first_to_legs[i],
      is_dido = isTRUE(df$is_dido[i]), match_form_sd = df$msd_f[i], vol_mult = df$vol_mult[i],
      stage_m = fp$stage_m, k_disp = fp$k_disp
    )
  }
  bind_cols(df, as_tibble(res))
}

co_res_list <- list()
if (nrow(hco_p_mkts) > 0L) {
  hco_sc <- score_checkout_df(hco_p_mkts)
  tb_hco <- bind_rows(
    eval_binary_ou(hco_sc$p1_won, hco_sc$p_hco1, hco_sc$bf_p1_c, hco_sc$ltp1_c, hco_sc$ltp2_c,
                   "EB PBP Checkout Tail", "HIGHEST_CO_PLAYER (ALL AVAILABLE)", "BF_CLOSE"),
    eval_binary_ou(hco_sc$p1_won, hco_sc$p_hco1, hco_sc$bf_p1_o, hco_sc$ltp1_o, hco_sc$ltp2_o,
                   "EB PBP Checkout Tail", "HIGHEST_CO_PLAYER (ALL AVAILABLE)", "BF_OPEN")
  )
  cat("\n==================== HIGHEST_CO_PLAYER (ALL AVAILABLE, WC 2025 KO) ====================\n")
  print(as.data.frame(fmt_res(tb_hco)), row.names = FALSE, right = FALSE)
  co_res_list[[length(co_res_list) + 1L]] <- tb_hco
}

if (nrow(co170_mkts) > 0L) {
  c170_sc <- score_checkout_df(co170_mkts)
  tb_170 <- bind_rows(
    eval_binary_ou(c170_sc$yes_won, c170_sc$p_170, c170_sc$bf_yes_c, c170_sc$ltp_yes_c, c170_sc$ltp_no_c,
                   "EB PBP Checkout Tail", "170_CHECKOUT (ALL AVAILABLE)", "BF_CLOSE"),
    eval_binary_ou(c170_sc$yes_won, c170_sc$p_170, c170_sc$bf_yes_o, c170_sc$ltp_yes_o, c170_sc$ltp_no_o,
                   "EB PBP Checkout Tail", "170_CHECKOUT (ALL AVAILABLE)", "BF_OPEN")
  )
  cat("\n==================== 170_CHECKOUT (ALL AVAILABLE) ====================\n")
  print(as.data.frame(fmt_res(tb_170)), row.names = FALSE, right = FALSE)
  co_res_list[[length(co_res_list) + 1L]] <- tb_170
}

if (nrow(wmh_mkts) > 0L) {
  wmh_sc <- score_checkout_df(wmh_mkts) |>
    mutate(p_ne = pmax(1e-4, 1.0 - p_koto1 - p_koto2))

  eval_wmh_3way <- function(sub, split_lbl, bench_lbl) {
    wr <- sub$won_role
    pm <- ifelse(wr == "p1", sub$p_koto1, ifelse(wr == "p2", sub$p_koto2, sub$p_ne))
    if (bench_lbl == "BF_CLOSE") {
      pk <- ifelse(wr == "p1", sub$bf_p1_c, ifelse(wr == "p2", sub$bf_p2_c, sub$bf_ne_c))
      o1 <- sub$ltp1_c; o2 <- sub$ltp2_c; m1 <- sub$bf_p1_c; m2 <- sub$bf_p2_c
    } else {
      pk <- ifelse(wr == "p1", sub$bf_p1_o, ifelse(wr == "p2", sub$bf_p2_o, sub$bf_ne_o))
      o1 <- sub$ltp1_o; o2 <- sub$ltp2_o; m1 <- sub$bf_p1_o; m2 <- sub$bf_p2_o
    }
    ok <- is.finite(pm) & is.finite(pk) & pk > 0
    llm <- -log(pmax(1e-6, pm[ok])); llk <- -log(pmax(1e-6, pk[ok]))
    bp  <- boot_paired(llm - llk)
    bets <- bind_rows(
      tibble::tibble(edge = sub$p_koto1[ok] - m1[ok], odds = o1[ok], won = as.integer(wr[ok] == "p1")),
      tibble::tibble(edge = sub$p_koto2[ok] - m2[ok], odds = o2[ok], won = as.integer(wr[ok] == "p2"))
    ) |> filter(is.finite(odds), odds > 1.01, odds <= 8.0, edge > 0.04)
    pnl <- ifelse(bets$won == 1L, (bets$odds - 1) * 0.98, -1)
    roi8 <- if (length(pnl) > 0L) 100 * mean(pnl) else NA_real_
    verdict <- if (is.na(bp$lo)) "INSUFFICIENT N" else if (bp$hi < 0) "BEATS MARKET" else if (bp$lo > 0) "MARKET BETTER" else "WITHIN NOISE"

    tibble::tibble(
      Split = split_lbl, Bench = bench_lbl, Model = "Coupled Win+180+CO Tail", n = sum(ok),
      model_ll = mean(llm), mkt_ll = mean(llk),
      dLL = bp$est, ci_lo = bp$lo, ci_hi = bp$hi, p_val = bp$p_val,
      cal_mod = 100 * mean(sub$p_koto1[ok] + sub$p_koto2[ok]),
      cal_mkt = 100 * mean(m1[ok] + m2[ok]),
      cal_act = 100 * mean(wr[ok] != "neither"),
      bets_cap8 = length(pnl), roi_cap8_pct = roi8, verdict = verdict
    )
  }

  for (sp_nm in c("TUNE", "HOLDOUT", "ALL_2024_25")) {
    sub_w <- if (sp_nm == "ALL_2024_25") wmh_sc else wmh_sc |> filter(split == sp_nm)
    tb_w <- bind_rows(
      eval_wmh_3way(sub_w, paste0("WIN_MOST180_HICHECK ", sp_nm), "BF_CLOSE"),
      eval_wmh_3way(sub_w, paste0("WIN_MOST180_HICHECK ", sp_nm), "BF_OPEN")
    )
    cat("\n==================== WIN_MOST180_HICHECK:", sp_nm, "====================\n")
    print(as.data.frame(fmt_res(tb_w)), row.names = FALSE, right = FALSE)
    co_res_list[[length(co_res_list) + 1L]] <- tb_w
  }
}

res_all <- bind_rows(bind_rows(all_t180_tbls), bind_rows(co_res_list))
write_parquet(res_all, file.path(out_dir, "exp4b_total180s_checkout_oos_results.parquet"))
cli_alert_success("Saved Track 4B OOS benchmark results -> data-raw/output/exp4b_total180s_checkout_oos_results.parquet")
