# 08c_backtest_handicaps_and_caps.R
# 1. Strictly Out-of-Sample Backtest of Model v5 Leg & Set Spread Probabilities
#    against Betfair Exchange ASIAN_HANDICAP_DOUBLE_LINE Closing Lines (2021-2026)
# 2. Odds-Capped (<= 5.0 and <= 8.0) Match Odds ROI Sensitivity Check (2024-2026)
#
# Personal Use Only — reads strictly local gitignored Betfair closing-line parquets.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_p    <- read_parquet(file.path(cache_dir, "betfair_historic_props_closing.parquet"))
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

# Merge 2019-2026 historical Mastercaller backfills
extra_mc <- list()
for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    extra_mc[[length(extra_mc) + 1L]] <- read_parquet(fp) |>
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
  }
}
if (length(extra_mc) > 0L) {
  all_m <- bind_rows(all_m, bind_rows(extra_mc)) |>
    distinct(match_id, .keep_all = TRUE) |>
    arrange(match_date)
}

logloss <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
logit <- function(p) qlogis(pmin(1 - 1e-5, pmax(1e-5, p)))

# Vectorized exact leg-format match scoreline simulator (returns margin = legs1 - legs2)
sim_leg_margins <- function(b0, eta, fsd, first_to, n_sims = 3000L, seed = 1L) {
  set.seed(seed)
  delta <- if (fsd > 0) stats::rnorm(n_sims, 0, fsd) else rep(0, n_sims)
  p_h1 <- stats::plogis(b0 + eta + delta)
  p_h2 <- stats::plogis(b0 - eta - delta)
  l1 <- integer(n_sims); l2 <- integer(n_sims)
  p1_start <- stats::runif(n_sims) < 0.5
  active <- seq_len(n_sims)
  max_l <- 2L * first_to - 1L
  for (lg in seq_len(max_l)) {
    if (length(active) == 0L) break
    srv1 <- if ((lg %% 2L) == 1L) p1_start[active] else !p1_start[active]
    p1w  <- ifelse(srv1, p_h1[active], 1 - p_h2[active])
    w1   <- stats::runif(length(active)) < p1w
    l1[active] <- l1[active] + as.integer(w1)
    l2[active] <- l2[active] + as.integer(!w1)
    active <- active[l1[active] < first_to & l2[active] < first_to]
  }
  l1 - l2
}

# Vectorized exact set-format match scoreline simulator (returns margin = sets1 - sets2)
sim_set_margins <- function(b0, eta, fsd, first_to_sets, first_to_legs = 3L,
                            tiebreak_deciding_set = TRUE, n_sims = 3000L, seed = 1L) {
  set.seed(seed)
  delta <- if (fsd > 0) stats::rnorm(n_sims, 0, fsd) else rep(0, n_sims)
  p_h1 <- stats::plogis(b0 + eta + delta)
  p_h2 <- stats::plogis(b0 - eta - delta)
  # Use existing fast vectorized set simulator via discrete Gauss-Hermite grid or direct leg loop
  S <- as.integer(first_to_sets)
  L <- as.integer(first_to_legs)
  s1 <- integer(n_sims); s2 <- integer(n_sims)
  p1_m <- stats::runif(n_sims) < 0.5
  active <- seq_len(n_sims)
  snum <- 0L
  while (length(active) > 0L) {
    snum <- snum + 1L
    m <- length(active)
    p1_set <- if ((snum %% 2L) == 1L) p1_m[active] else !p1_m[active]
    is_dec <- rep(tiebreak_deciding_set, m) & (s1[active] == S - 1L) & (s2[active] == S - 1L)
    l1 <- integer(m); l2 <- integer(m)
    in_s <- seq_len(m); lnum <- 0L
    while (length(in_s) > 0L) {
      lnum <- lnum + 1L
      idx <- active[in_s]
      dec_now <- is_dec[in_s]
      is_sd <- dec_now & (l1[in_s] == 5L) & (l2[in_s] == 5L)
      srv1 <- ifelse(is_sd, stats::runif(length(in_s)) < 0.5,
                     if ((lnum %% 2L) == 1L) p1_set[in_s] else !p1_set[in_s])
      p1w <- ifelse(srv1, p_h1[idx], 1 - p_h2[idx])
      w1 <- stats::runif(length(in_s)) < p1w
      l1[in_s] <- l1[in_s] + as.integer(w1)
      l2[in_s] <- l2[in_s] + as.integer(!w1)
      done_reg <- !dec_now & (l1[in_s] >= L | l2[in_s] >= L)
      done_dec <- dec_now & ((l1[in_s] >= L & (l1[in_s] - l2[in_s]) >= 2L) |
                               (l2[in_s] >= L & (l2[in_s] - l1[in_s]) >= 2L) |
                               (l1[in_s] >= 6L | l2[in_s] >= 6L))
      ended <- done_reg | done_dec
      if (any(ended)) {
        dg <- active[in_s[ended]]
        w1s <- l1[in_s[ended]] > l2[in_s[ended]]
        s1[dg] <- s1[dg] + as.integer(w1s)
        s2[dg] <- s2[dg] + as.integer(!w1s)
        in_s <- in_s[!ended]
      }
    }
    active <- active[s1[active] < S & s2[active] < S]
  }
  s1 - s2
}

# ==============================================================================
# PART 1: Betfair ASIAN_HANDICAP_DOUBLE_LINE Closing Lines (2021-2026)
# ==============================================================================
cli_h1("1. Building clean Betfair HANDICAP closing-line table (2021-2026)")
hc_raw <- bf_p |>
  filter(
    market_type == "HANDICAP",
    !is.na(handicap),
    !is.na(closing_fair_p),
    !is.na(won),
    !is.na(match_date),
    market_overround >= 0.90, market_overround <= 1.15
  ) |>
  group_by(market_id) |>
  mutate(k_lo = min(player_key), k_hi = max(player_key)) |>
  ungroup() |>
  mutate(
    # Canonical line signed from k_lo's perspective
    signed_hc_lo = if_else(player_key == k_lo, handicap, -handicap)
  ) |>
  group_by(market_id, signed_hc_lo) |>
  filter(n() == 2L, sum(won) == 1L, n_distinct(player_key) == 2L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(match_date),
    event_name = first(event_name),
    k_lo = first(player_key),
    k_hi = last(player_key),
    hc_lo = first(handicap),
    bf_p_lo = first(closing_fair_p),
    ltp_lo = first(closing_ltp),
    ltp_hi = last(closing_ltp),
    won_lo = first(won),
    n_upd = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

cli_alert_success("Clean 2-runner Betfair HANDICAP lines: {nrow(hc_raw)} lines across {n_distinct(hc_raw$market_id)} markets!")

m_lut <- all_m |>
  filter(!is.na(match_date), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    first_to = pmax(p1_score, p2_score),
    sc_lo = if_else(p1_key == k_lo, p1_score, p2_score),
    sc_hi = if_else(p1_key == k_lo, p2_score, p1_score)
  ) |>
  select(match_id, match_date, tier, tournament, is_sets, first_to, pair_key, sc_lo, sc_hi)

hc_j <- hc_raw |>
  inner_join(m_lut, by = "pair_key", relationship = "many-to-many") |>
  mutate(
    date_diff = abs(as.numeric(match_date - bf_date)),
    exp_won_lo = as.integer((sc_lo + hc_lo) > sc_hi)
  ) |>
  filter(date_diff <= 3, exp_won_lo == won_lo) |>
  arrange(date_diff, desc(n_upd)) |>
  distinct(market_id, hc_lo, .keep_all = TRUE) |>
  # Keep the most liquid / primary line per match so matches aren't double-counted in DM test
  group_by(match_id) |>
  slice_max(order_by = n_upd, n = 1L, with_ties = FALSE) |>
  ungroup()

cli_alert_success("Matched {nrow(hc_j)} primary Betfair HANDICAP closing lines with 100% settlement agreement ({min(hc_j$match_date)} to {max(hc_j$match_date)})!")
print(hc_j |> count(is_sets, era = if_else(match_date >= as.Date("2024-01-01"), "2024-26", "2021-23")))

# Expanding-window strictly OOS spread predictions (30-day windows)
win_hc <- seq(min(hc_j$match_date), max(hc_j$match_date), by = "30 days")
ep_sc <- 0.85
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt)
hc_out <- list()

for (wi in seq_along(win_hc)) {
  d0 <- win_hc[wi]
  d1 <- if (wi < length(win_hc)) win_hc[wi + 1L] else max(hc_j$match_date) + 1L
  sub <- hc_j |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next

  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)
  sub_r <- sub |>
    left_join(rat |> select(k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta,
                            cva_lo = finishing_cva, stg_lo = stage_delta, maj_lo = major_exp, sd_lo = rating_sd), by = "k_lo") |>
    left_join(rat |> select(k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta,
                            cva_hi = finishing_cva, stg_hi = stage_delta, maj_hi = major_exp, sd_hi = rating_sd), by = "k_hi") |>
    mutate(
      avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
      bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
      cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
      stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
      maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
      sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
    )

  p_mod <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    eta <- leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
      leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
      0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
      0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
      0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    fsd_base <- if (isTRUE(sub_r$is_sets[j])) leg_mod$match_form_sd_sets else leg_mod$match_form_sd
    fsd_tot <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    margins <- if (isTRUE(sub_r$is_sets[j])) {
      sim_set_margins(leg_mod$b0, eta, fsd_tot, first_to_sets = ft,
                      tiebreak_deciding_set = (ft >= 4L), n_sims = 3000L, seed = 700L + j)
    } else {
      sim_leg_margins(leg_mod$b0, eta, fsd_tot, first_to = ft, n_sims = 3000L, seed = 700L + j)
    }
    p_mod[j] <- (sum((margins + sub_r$hc_lo[j]) > 0) + 0.5) / (length(margins) + 1.0)
  }
  sub_r$mod_p_lo <- p_mod
  hc_out[[length(hc_out) + 1L]] <- sub_r
}

ev_hc <- bind_rows(hc_out) |>
  mutate(
    era = if_else(match_date >= as.Date("2024-01-01"), "2024-2026 (Full ProTour + PBP)", "2021-2023 (TV/ET only)"),
    fmt = if_else(is_sets, "Set-Play Handicap", "Leg-Play Handicap"),
    p_blend = plogis(0.30 * logit(mod_p_lo) + 0.70 * logit(bf_p_lo)),
    ll_mod_i = -(won_lo * log(pmax(1e-6, mod_p_lo)) + (1 - won_lo) * log(pmax(1e-6, 1 - mod_p_lo))),
    ll_mkt_i = -(won_lo * log(pmax(1e-6, bf_p_lo))  + (1 - won_lo) * log(pmax(1e-6, 1 - bf_p_lo)))
  )

cli_h1("2. HANDICAP RESULTS: Model v5 Spread Probs vs Betfair Closing Lines")
rep_hc <- function(d, lbl) {
  dm <- stats::t.test(d$ll_mod_i - d$ll_mkt_i)
  b1 <- (d$mod_p_lo - d$bf_p_lo) > 0.03 & !is.na(d$ltp_lo) & d$ltp_lo > 1.01
  b2 <- (d$bf_p_lo - d$mod_p_lo) > 0.03 & !is.na(d$ltp_hi) & d$ltp_hi > 1.01
  pnl <- c(ifelse(d$won_lo[b1] == 1L, (d$ltp_lo[b1] - 1) * 0.98, -1),
           ifelse(d$won_lo[b2] == 0L, (d$ltp_hi[b2] - 1) * 0.98, -1))
  tibble::tibble(
    Slice = lbl, N = nrow(d),
    Mod_Acc = round(100 * mean((d$mod_p_lo >= 0.5) == (d$won_lo == 1L)), 1),
    Mkt_Acc = round(100 * mean((d$bf_p_lo >= 0.5) == (d$won_lo == 1L)), 1),
    Mod_LL = round(logloss(d$won_lo, d$mod_p_lo), 4),
    Mkt_LL = round(logloss(d$won_lo, d$bf_p_lo), 4),
    dLL = round(logloss(d$won_lo, d$mod_p_lo) - logloss(d$won_lo, d$bf_p_lo), 4),
    DM_p = round(dm$p.value, 3),
    Blend30_LL = round(logloss(d$won_lo, d$p_blend), 4),
    Corr = round(cor(d$mod_p_lo, d$bf_p_lo), 4),
    MAE_pp = round(100 * mean(abs(d$mod_p_lo - d$bf_p_lo)), 2),
    Bets_3pp = length(pnl),
    ROI_3pp = if (length(pnl) > 0L) round(100 * mean(pnl), 1) else NA_real_
  )
}

print(bind_rows(
  rep_hc(ev_hc, "All 2021-2026"),
  rep_hc(ev_hc |> filter(match_date >= as.Date("2024-01-01")), "2024-2026 Full Data"),
  rep_hc(ev_hc |> filter(match_date <  as.Date("2024-01-01")), "2021-2023 TV/ET only"),
  rep_hc(ev_hc |> filter(is_sets), "Set-Play Handicap"),
  rep_hc(ev_hc |> filter(!is_sets), "Leg-Play Handicap")
), width = 160)
