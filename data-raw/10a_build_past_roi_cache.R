# 10a_build_past_roi_cache.R
# Builds strictly out-of-sample Model v6 Past ROI & Calibration Cuts across all 4 validated
# Betfair Exchange Historical markets (2021-2026):
#   1. MATCH_ODDS (n ~ 1,967 all / 1,263 full-data 2024-2026)
#   2. MOST_180S (3-way, 2024-2026)
#   3. HANDICAP (ASIAN_HANDICAP_DOUBLE_LINE, 2021-2026)
#   4. CORRECT_SCORE (Set-Play WC/WGP, 2021-2026)
#
# Personal Use Only — reads strictly local gitignored Betfair closing-line parquets and
# caches results to data-raw/cache/past_roi_cuts_v6.parquet & past_oos_bets_v6.parquet.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

bf_mo_file    <- file.path(cache_dir, "betfair_historic_closing.parquet")
bf_props_file <- file.path(cache_dir, "betfair_historic_props_closing.parquet")
if (!file.exists(bf_mo_file) || !file.exists(bf_props_file)) {
  cli_abort("Missing local Betfair historic parquets in {cache_dir}. Run 07 & 07b first.")
}

bf_raw  <- read_parquet(bf_mo_file)
bf_p    <- read_parquet(bf_props_file)
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
visits  <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

# Merge optional 2019-2026 Mastercaller historical backfills
extra_parts <- list()
for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    extra_parts[[length(extra_parts) + 1L]] <- read_parquet(fp) |>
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
if (length(extra_parts) > 0L) {
  all_m <- bind_rows(all_m, bind_rows(extra_parts)) |>
    mutate(
      .pair_lo = pmin(p1_key, p2_key), .pair_hi = pmax(p1_key, p2_key),
      .sc_hi = pmax(p1_score, p2_score), .sc_lo = pmin(p1_score, p2_score)
    ) |>
    distinct(match_id, .keep_all = TRUE) |>
    distinct(source, match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
    select(-.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
    arrange(match_date)
}

logloss <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
logit <- function(p) qlogis(pmin(1 - 1e-5, pmax(1e-5, p)))

# Exact Betfair Exchange Kelly + Flat ROI calculator (net of commission = 2%)
calc_bet_metrics <- function(p_mod, p_mkt, odds, won, edge_thr = 0.03,
                             comm = 0.02, max_odds = Inf, qkelly_cap = 0.05) {
  edge <- p_mod - p_mkt
  ok <- !is.na(odds) & is.finite(odds) & odds > 1.01 & odds <= max_odds &
    !is.na(edge) & edge > edge_thr & !is.na(won)
  n_b <- sum(ok)
  if (n_b == 0L) {
    return(list(
      bets = 0L, win_pct = NA_real_, avg_odds = NA_real_, avg_edge_pp = NA_real_,
      profit_u = 0, flat_roi_pct = NA_real_, p_val = NA_real_, qkelly_mult = 1.0
    ))
  }
  pm <- p_mod[ok]; oo <- odds[ok]; ww <- won[ok]; ee <- edge[ok]
  b_net <- (oo - 1) * (1 - comm)
  pnl <- ifelse(ww == 1L, b_net, -1)
  profit_u <- sum(pnl)
  flat_roi <- 100 * mean(pnl)
  p_val <- if (n_b >= 5L && stats::sd(pnl) > 0) {
    stats::t.test(pnl, alternative = "greater")$p.value
  } else {
    NA_real_
  }
  # Quarter-Kelly compounding
  f_full <- pmax(0, (pm * (b_net + 1) - 1) / b_net)
  f_qk   <- pmin(qkelly_cap, 0.25 * f_full)
  mult   <- prod(pmax(1e-6, 1 + f_qk * pnl))
  list(
    bets = n_b,
    win_pct = round(100 * mean(ww), 1),
    avg_odds = round(mean(oo), 2),
    avg_edge_pp = round(100 * mean(ee), 2),
    profit_u = round(profit_u, 2),
    flat_roi_pct = round(flat_roi, 1),
    p_val = round(p_val, 3),
    qkelly_mult = round(mult, 2)
  )
}

parse_event_pair <- function(ev) {
  parts <- strsplit(ev, "\\s+v\\s+", perl = TRUE)
  p1 <- vapply(parts, function(x) if (length(x) >= 2L) x[1] else NA_character_, character(1))
  p2 <- vapply(parts, function(x) if (length(x) >= 2L) x[2] else NA_character_, character(1))
  tibble::tibble(
    ev_p1_key = make_player_key(normalize_player_name(p1)),
    ev_p2_key = make_player_key(normalize_player_name(p2))
  )
}

ep_sc  <- leg_mod$epistemic_scale %||% 0.85
eta_sc <- leg_mod$eta_scale %||% 1.0
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc

roi_rows <- list()
bet_ledger <- list()

add_roi_row <- function(market, era_scope, cut_group, slice, n_matches,
                        mod_ll, mkt_ll, corr, mae_pp, edge_thr,
                        m_uncap, m_cap8 = NULL, notes = "") {
  roi_rows[[length(roi_rows) + 1L]] <<- tibble::tibble(
    market = market,
    era_scope = era_scope,
    cut_group = cut_group,
    slice = as.character(slice),
    n_matches = as.integer(n_matches),
    edge_thr_pp = round(100 * edge_thr, 1),
    mod_ll = round(mod_ll, 4),
    mkt_ll = round(mkt_ll, 4),
    dll = round(mod_ll - mkt_ll, 4),
    corr = round(corr, 4),
    mae_pp = round(mae_pp, 2),
    bets = as.integer(m_uncap$bets),
    win_pct = m_uncap$win_pct,
    avg_odds = m_uncap$avg_odds,
    profit_u = m_uncap$profit_u,
    flat_roi_pct = m_uncap$flat_roi_pct,
    p_val = m_uncap$p_val,
    qkelly_mult = m_uncap$qkelly_mult,
    cap8_bets = if (!is.null(m_cap8)) as.integer(m_cap8$bets) else NA_integer_,
    cap8_profit_u = if (!is.null(m_cap8)) m_cap8$profit_u else NA_real_,
    cap8_roi_pct = if (!is.null(m_cap8)) m_cap8$flat_roi_pct else NA_real_,
    cap8_p_val = if (!is.null(m_cap8)) m_cap8$p_val else NA_real_,
    notes = notes
  )
}

# ==============================================================================
# 1. MATCH_ODDS (2021-2026) — Strictly OOS 14-Day Expanding Window
# ==============================================================================
cli_h1("1. Computing strictly OOS MATCH_ODDS ROI cuts (2021-2026)")

bf_mo <- bf_raw |>
  filter(
    market_type == "MATCH_ODDS",
    !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
    market_overround >= 0.90, market_overround <= 1.15
  ) |>
  group_by(market_id) |>
  filter(n() == 2L, sum(won) == 1L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(match_date),
    event_name = first(event_name),
    k_lo = first(player_key), k_hi = last(player_key),
    bf_p_lo = first(closing_fair_p),
    bf_ltp_lo = first(closing_ltp), bf_ltp_hi = last(closing_ltp),
    bf_won_lo = first(won),
    min_updates = min(n_pre_off_updates),
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_prep <- all_m |>
  filter(!is.na(match_date), match_date >= min(bf_mo$bf_date) - 5L, p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    m_won_lo = as.integer(if_else(p1_key == k_lo, p1_score > p2_score, p2_score > p1_score)),
    first_to = pmax(p1_score, p2_score)
  )

joined <- m_prep |>
  inner_join(bf_mo, by = c("pair_key", "k_lo", "k_hi"), relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, m_won_lo == bf_won_lo) |>
  arrange(date_diff, desc(min_updates)) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

d_min <- min(joined$match_date); d_max <- max(joined$match_date)
win_dates <- seq(d_min, d_max, by = "14 days")
oos_rows <- list()

for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else d_max + 1L
  sub <- joined |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next
  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)
  sub_r <- sub |>
    left_join(rat |> select(
      k_lo = player_key, avg_lo = avg_skill, bt_lo = bt_theta, itg_lo = itg_rating,
      cva_lo = finishing_cva, stg_lo = stage_delta, n_lo = n_matches, maj_lo = major_exp, sd_lo = rating_sd
    ), by = "k_lo") |>
    left_join(rat |> select(
      k_hi = player_key, avg_hi = avg_skill, bt_hi = bt_theta, itg_hi = itg_rating,
      cva_hi = finishing_cva, stg_hi = stage_delta, n_hi = n_matches, maj_hi = major_exp, sd_hi = rating_sd
    ), by = "k_hi") |>
    mutate(
      avg_lo = coalesce(avg_lo, 83.0), avg_hi = coalesce(avg_hi, 83.0),
      bt_lo  = coalesce(bt_lo, -0.35), bt_hi  = coalesce(bt_hi, -0.35),
      itg_lo = coalesce(itg_lo, 83.0), itg_hi = coalesce(itg_hi, 83.0),
      cva_lo = coalesce(cva_lo, 0),    cva_hi = coalesce(cva_hi, 0),
      stg_lo = coalesce(stg_lo, 0),    stg_hi = coalesce(stg_hi, 0),
      n_lo   = coalesce(n_lo, 0L),     n_hi   = coalesce(n_hi, 0L),
      maj_lo = coalesce(maj_lo, 0),    maj_hi = coalesce(maj_hi, 0),
      sd_lo  = coalesce(sd_lo, 4.5),   sd_hi  = coalesce(sd_hi, 4.5)
    )
  p_mod <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    eta <- eta_sc * (
      leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    fsd_base <- if (isTRUE(sub_r$is_sets[j])) leg_mod$match_form_sd_sets else leg_mod$match_form_sd
    fsd_tot <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    p_mod[j] <- prob_match_integrated(
      b0 = leg_mod$b0, eta_skill = eta, match_form_sd = fsd_tot,
      format = if (isTRUE(sub_r$is_sets[j])) "sets" else "legs",
      first_to = ft, first_to_legs = 3L,
      tiebreak_deciding_set = (isTRUE(sub_r$is_sets[j]) && ft >= 4L)
    )
  }
  sub_r$mod_p_lo <- p_mod
  oos_rows[[length(oos_rows) + 1L]] <- sub_r
}

eval_mo <- bind_rows(oos_rows) |>
  arrange(match_date, market_id) |>
  mutate(
    flip = rep(c(FALSE, TRUE), length.out = n()),
    y = if_else(flip, 1L - bf_won_lo, bf_won_lo),
    p_mod = if_else(flip, 1 - mod_p_lo, mod_p_lo),
    p_mkt = if_else(flip, 1 - bf_p_lo, bf_p_lo),
    odds_a = if_else(flip, bf_ltp_hi, bf_ltp_lo),
    odds_b = if_else(flip, bf_ltp_lo, bf_ltp_hi),
    min_itg = pmin(itg_lo, itg_hi), max_itg = pmax(itg_lo, itg_hi),
    min_n = pmin(n_lo, n_hi),
    matchup_class = case_when(
      min_itg >= 89 ~ "Pro vs Pro (both >=89)",
      max_itg >= 89 & min_itg < 89 ~ "Pro vs Underdog (<89)",
      TRUE ~ "Underdog vs Underdog"
    ),
    format_class = case_when(
      is_sets ~ "Set-Play (WC/WGP)",
      first_to >= 10L ~ "Long Leg-Play (FT10+)",
      TRUE ~ "Short Leg-Play (<=FT9)"
    ),
    sample_class = case_when(
      min_n >= 40L ~ "Established (min_n >=40)",
      min_n >= 15L ~ "Medium (min_n 15-39)",
      TRUE ~ "Sparse (min_n <15)"
    ),
    tier_clean = case_when(
      grepl("world[- ]championship", tournament, ignore.case = TRUE) ~ "World Championship",
      grepl("premier[- ]league", tournament, ignore.case = TRUE) ~ "Premier League",
      tier == "world_series" | grepl("world[- ]series|australian-darts|bahrain-darts|new-zealand-darts|nordic-darts|u-s-darts|dutch-darts-masters", tournament, ignore.case = TRUE) ~ "World Series",
      tier %in% c("major_tv", "major") ~ "TV Major (Other)",
      tier == "euro_tour" ~ "European Tour",
      tier == "players_championship" ~ "Players Championship",
      TRUE ~ "Other PDC / Tour"
    ),
    year_str = as.character(format(match_date, "%Y")),
    era = if_else(match_date >= as.Date("2024-01-01"),
                  "2024-2026 (Full ProTour + PBP)",
                  "2021-2023 (TV Majors + ET only)"),
    p_mkt_fav = pmax(p_mkt, 1 - p_mkt),
    mkt_bucket = as.character(cut(
      p_mkt_fav, breaks = c(0.50, 0.60, 0.70, 0.80, 0.90, 1.00),
      labels = c("50-60%", "60-70%", "70-80%", "80-90%", "90%+"), include.lowest = TRUE
    ))
  )

# Expand to 2-sided bet candidates for clean slice evaluation
mo_sides <- function(d) {
  bind_rows(
    d |> transmute(match_date, event_name, p_mod = p_mod, p_mkt = p_mkt, odds = odds_a, won = y),
    d |> transmute(match_date, event_name, p_mod = 1 - p_mod, p_mkt = 1 - p_mkt, odds = odds_b, won = 1L - y)
  ) |>
    mutate(
      odds_bucket = case_when(
        odds <= 1.50 ~ "Heavy Fav (<= 1.50)",
        odds <= 2.00 ~ "Favourite (1.51 - 2.00)",
        odds <= 3.50 ~ "Slight Dog (2.01 - 3.50)",
        odds <= 8.00 ~ "Mid Dog (3.51 - 8.00)",
        TRUE ~ "Longshot (> 8.00)"
      )
    )
}

eval_mo_slice <- function(d, era_scope, cut_group, slice, edge_thr = 0.03, notes = "") {
  if (nrow(d) < 5L) return(invisible(NULL))
  s <- mo_sides(d)
  m_u <- calc_bet_metrics(s$p_mod, s$p_mkt, s$odds, s$won, edge_thr = edge_thr, max_odds = Inf)
  m_c <- calc_bet_metrics(s$p_mod, s$p_mkt, s$odds, s$won, edge_thr = edge_thr, max_odds = 8.0)
  add_roi_row(
    "MATCH_ODDS", era_scope, cut_group, slice, nrow(d),
    logloss(d$y, d$p_mod), logloss(d$y, d$p_mkt),
    stats::cor(d$p_mod, d$p_mkt), 100 * mean(abs(d$p_mod - d$p_mkt)),
    edge_thr, m_u, m_c, notes
  )
}

mo_2426 <- eval_mo |> filter(match_date >= as.Date("2024-01-01"))
mo_2123 <- eval_mo |> filter(match_date <  as.Date("2024-01-01"))

# Overview & Era
eval_mo_slice(eval_mo, "2021-2026", "Overall / Era", "All Matched (2021-2026)", 0.03, "All 6 years")
eval_mo_slice(mo_2426, "2024-2026", "Overall / Era", "Full Data (2024-2026)", 0.03, "ProTour + 1.37M PBP visits")
eval_mo_slice(mo_2123, "2021-2023", "Overall / Era", "Early Data (2021-2023)", 0.03, "TV Majors + Euro Tour only")

# Year
for (yr in sort(unique(eval_mo$year_str))) {
  eval_mo_slice(eval_mo |> filter(year_str == yr), yr, "Year", yr, 0.03)
}

# Edge Threshold Ladder (2024-2026 Full Data)
for (thr in c(0.02, 0.03, 0.04, 0.05, 0.07)) {
  eval_mo_slice(mo_2426, "2024-2026", "Edge Threshold", sprintf("Edge > %dpp", round(100 * thr)), thr)
}

# Tour Tier (2024-2026)
for (tr in names(sort(table(mo_2426$tier_clean), decreasing = TRUE))) {
  eval_mo_slice(mo_2426 |> filter(tier_clean == tr), "2024-2026", "Tour Tier", tr, 0.03)
}

# Format (2024-2026)
for (fm in c("Set-Play (WC/WGP)", "Long Leg-Play (FT10+)", "Short Leg-Play (<=FT9)")) {
  eval_mo_slice(mo_2426 |> filter(format_class == fm), "2024-2026", "Format", fm, 0.03)
}

# Matchup Class (2024-2026)
for (mc in c("Pro vs Pro (both >=89)", "Pro vs Underdog (<89)", "Underdog vs Underdog")) {
  eval_mo_slice(mo_2426 |> filter(matchup_class == mc), "2024-2026", "Matchup Class", mc, 0.03)
}

# Sample Quality (2024-2026)
for (sc in c("Established (min_n >=40)", "Medium (min_n 15-39)", "Sparse (min_n <15)")) {
  eval_mo_slice(mo_2426 |> filter(sample_class == sc), "2024-2026", "Sample Quality", sc, 0.03)
}

# Market Favourite Bucket (2024-2026)
for (bk in c("50-60%", "60-70%", "70-80%", "80-90%", "90%+")) {
  eval_mo_slice(mo_2426 |> filter(mkt_bucket == bk), "2024-2026", "Market Fav Prob", bk, 0.03)
}

# Bet Odds Bucket (2024-2026, >3pp edge) — crucial for knowing which price range actually profits!
s_2426 <- mo_sides(mo_2426)
for (ob in c("Heavy Fav (<= 1.50)", "Favourite (1.51 - 2.00)", "Slight Dog (2.01 - 3.50)",
             "Mid Dog (3.51 - 8.00)", "Longshot (> 8.00)")) {
  sub_s <- s_2426 |> filter(odds_bucket == ob)
  m_u <- calc_bet_metrics(sub_s$p_mod, sub_s$p_mkt, sub_s$odds, sub_s$won, edge_thr = 0.03, max_odds = Inf)
  add_roi_row(
    "MATCH_ODDS", "2024-2026", "Backed Odds Range", ob, nrow(sub_s),
    logloss(sub_s$won, sub_s$p_mod), logloss(sub_s$won, sub_s$p_mkt),
    stats::cor(sub_s$p_mod, sub_s$p_mkt), 100 * mean(abs(sub_s$p_mod - sub_s$p_mkt)),
    0.03, m_u, NULL, "Runner-level odds slice"
  )
}

# Save per-bet ledger for MATCH_ODDS (>3pp, 2024-2026)
bet_ledger[[length(bet_ledger) + 1L]] <- s_2426 |>
  filter(!is.na(odds), odds > 1.01, (p_mod - p_mkt) > 0.03) |>
  transmute(
    market = "MATCH_ODDS", match_date, event_name,
    p_mod, p_mkt, edge_pp = 100 * (p_mod - p_mkt),
    odds, won = as.integer(won),
    pnl_u = if_else(won == 1L, (odds - 1) * 0.98, -1)
  )

cli_alert_success("MATCH_ODDS done: {nrow(eval_mo)} total ({nrow(mo_2426)} in 2024-2026)")

# ==============================================================================
# 2. HANDICAP (ASIAN_HANDICAP_DOUBLE_LINE, 2021-2026)
# ==============================================================================
cli_h1("2. Computing strictly OOS HANDICAP ROI cuts (2021-2026)")

sim_leg_margins <- function(b0, eta, fsd, first_to, n_sims = 3000L, seed = 1L) {
  set.seed(seed)
  delta <- if (fsd > 0) stats::rnorm(n_sims, 0, fsd) else rep(0, n_sims)
  p_h1 <- stats::plogis(b0 + eta + delta)
  p_h2 <- stats::plogis(b0 - eta - delta)
  l1 <- integer(n_sims); l2 <- integer(n_sims)
  p1_start <- stats::runif(n_sims) < 0.5
  active <- seq_len(n_sims)
  for (lg in seq_len(2L * first_to - 1L)) {
    if (length(active) == 0L) break
    srv1 <- if ((lg %% 2L) == 1L) p1_start[active] else !p1_start[active]
    w1   <- stats::runif(length(active)) < ifelse(srv1, p_h1[active], 1 - p_h2[active])
    l1[active] <- l1[active] + as.integer(w1)
    l2[active] <- l2[active] + as.integer(!w1)
    active <- active[l1[active] < first_to & l2[active] < first_to]
  }
  l1 - l2
}

sim_set_margins <- function(b0, eta, fsd, first_to_sets, first_to_legs = 3L,
                            tiebreak_deciding_set = TRUE, n_sims = 3000L, seed = 1L) {
  set.seed(seed)
  delta <- if (fsd > 0) stats::rnorm(n_sims, 0, fsd) else rep(0, n_sims)
  ph1 <- stats::plogis(b0 + eta + delta)
  ph2 <- stats::plogis(b0 - eta - delta)
  pb  <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * (eta + delta))))
  sim_s <- sim_match_sets_vec(ph1, ph2, first_to_sets = first_to_sets, first_to_legs = first_to_legs,
                              p_bull_1 = pb, tiebreak_deciding_set = tiebreak_deciding_set, return_scores = TRUE)
  sim_s$sets_1 - sim_s$sets_2
}

hc_raw <- bf_p |>
  filter(market_type == "HANDICAP", !is.na(handicap), !is.na(closing_fair_p),
         !is.na(won), !is.na(match_date), market_overround >= 0.90, market_overround <= 1.15) |>
  group_by(market_id) |>
  mutate(k_lo = min(player_key), k_hi = max(player_key)) |>
  ungroup() |>
  mutate(signed_hc_lo = if_else(player_key == k_lo, handicap, -handicap)) |>
  group_by(market_id, signed_hc_lo) |>
  filter(n() == 2L, sum(won) == 1L, n_distinct(player_key) == 2L) |>
  arrange(player_key, .by_group = TRUE) |>
  summarise(
    bf_date = first(match_date), event_name = first(event_name),
    k_lo = first(player_key), k_hi = last(player_key),
    hc_lo = first(handicap), bf_p_lo = first(closing_fair_p),
    ltp_lo = first(closing_ltp), ltp_hi = last(closing_ltp),
    won_lo = first(won), n_upd = min(n_pre_off_updates), .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_lut_hc <- all_m |>
  filter(!is.na(match_date), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    first_to = pmax(p1_score, p2_score),
    margin_lo = if_else(p1_key == k_lo, p1_score - p2_score, p2_score - p1_score)
  ) |>
  select(match_id, match_date, tier, tournament, is_sets, first_to, pair_key, margin_lo)

hc_j <- hc_raw |>
  inner_join(m_lut_hc, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date)),
         expected_won = as.integer((margin_lo + hc_lo) > 0)) |>
  filter(date_diff <= 3, expected_won == won_lo) |>
  arrange(date_diff, desc(n_upd)) |>
  distinct(market_id, hc_lo, .keep_all = TRUE)

hc_rows <- list()
win_hc <- seq(min(hc_j$match_date), max(hc_j$match_date), by = "30 days")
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
      bt_lo = coalesce(bt_lo, -0.35), bt_hi = coalesce(bt_hi, -0.35),
      cva_lo = coalesce(cva_lo, 0), cva_hi = coalesce(cva_hi, 0),
      stg_lo = coalesce(stg_lo, 0), stg_hi = coalesce(stg_hi, 0),
      maj_lo = coalesce(maj_lo, 0), maj_hi = coalesce(maj_hi, 0),
      sd_lo = coalesce(sd_lo, 4.5), sd_hi = coalesce(sd_hi, 4.5)
    )
  mod_p <- numeric(nrow(sub_r))
  for (j in seq_len(nrow(sub_r))) {
    eta <- eta_sc * (
      leg_mod$b_avg * (sub_r$avg_lo[j] - sub_r$avg_hi[j]) +
        leg_mod$b_bt * (sub_r$bt_lo[j] - sub_r$bt_hi[j]) +
        0.015 * (sub_r$stg_lo[j] - sub_r$stg_hi[j]) +
        0.60  * (sub_r$cva_lo[j] - sub_r$cva_hi[j]) +
        0.010 * (sub_r$maj_lo[j] - sub_r$maj_hi[j])
    )
    fsd_base <- if (isTRUE(sub_r$is_sets[j])) leg_mod$match_form_sd_sets else leg_mod$match_form_sd
    fsd_tot <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 * (sub_r$sd_lo[j]^2 + sub_r$sd_hi[j]^2))
    ft <- max(3L, as.integer(sub_r$first_to[j]))
    margins <- if (isTRUE(sub_r$is_sets[j])) {
      sim_set_margins(leg_mod$b0, eta, fsd_tot, ft, 3L, ft >= 4L, n_sims = 3000L, seed = 7000L + wi * 100L + j)
    } else {
      sim_leg_margins(leg_mod$b0, eta, fsd_tot, ft, n_sims = 3000L, seed = 7000L + wi * 100L + j)
    }
    mod_p[j] <- (sum((margins + sub_r$hc_lo[j]) > 0) + 0.5) / (length(margins) + 1.0)
  }
  sub_r$mod_p_lo <- mod_p
  hc_rows[[length(hc_rows) + 1L]] <- sub_r
}

eval_hc <- bind_rows(hc_rows) |>
  arrange(match_date, market_id) |>
  mutate(
    flip = rep(c(FALSE, TRUE), length.out = n()),
    y = if_else(flip, 1L - won_lo, won_lo),
    p_mod = if_else(flip, 1 - mod_p_lo, mod_p_lo),
    p_mkt = if_else(flip, 1 - bf_p_lo, bf_p_lo),
    odds_a = if_else(flip, ltp_hi, ltp_lo),
    odds_b = if_else(flip, ltp_lo, ltp_hi)
  )

eval_hc_slice <- function(d, era_scope, cut_group, slice, edge_thr = 0.03, notes = "") {
  if (nrow(d) < 5L) return(invisible(NULL))
  s <- bind_rows(
    d |> transmute(p_mod = p_mod, p_mkt = p_mkt, odds = odds_a, won = y),
    d |> transmute(p_mod = 1 - p_mod, p_mkt = 1 - p_mkt, odds = odds_b, won = 1L - y)
  )
  m_u <- calc_bet_metrics(s$p_mod, s$p_mkt, s$odds, s$won, edge_thr = edge_thr, max_odds = Inf)
  m_c <- calc_bet_metrics(s$p_mod, s$p_mkt, s$odds, s$won, edge_thr = edge_thr, max_odds = 8.0)
  add_roi_row(
    "HANDICAP", era_scope, cut_group, slice, nrow(d),
    logloss(d$y, d$p_mod), logloss(d$y, d$p_mkt),
    stats::cor(d$p_mod, d$p_mkt), 100 * mean(abs(d$p_mod - d$p_mkt)),
    edge_thr, m_u, m_c, notes
  )
}

eval_hc_slice(eval_hc, "2021-2026", "Overall / Era", "All Handicaps (2021-2026)", 0.03, "Leg & Set Spreads")
eval_hc_slice(eval_hc |> filter(match_date >= as.Date("2024-01-01")), "2024-2026", "Overall / Era", "Full Data (2024-2026)", 0.03)
eval_hc_slice(eval_hc |> filter(is_sets), "2021-2026", "Format", "Set-Play Spreads", 0.03)
eval_hc_slice(eval_hc |> filter(!is_sets), "2021-2026", "Format", "Leg-Play Spreads", 0.03)
for (thr in c(0.02, 0.03, 0.04, 0.05)) {
  eval_hc_slice(eval_hc, "2021-2026", "Edge Threshold", sprintf("Edge > %dpp", round(100 * thr)), thr)
}

hc_sides <- bind_rows(
  eval_hc |> transmute(match_date, event_name, p_mod = p_mod, p_mkt = p_mkt, odds = odds_a, won = y),
  eval_hc |> transmute(match_date, event_name, p_mod = 1 - p_mod, p_mkt = 1 - p_mkt, odds = odds_b, won = 1L - y)
)
bet_ledger[[length(bet_ledger) + 1L]] <- hc_sides |>
  filter(!is.na(odds), odds > 1.01, (p_mod - p_mkt) > 0.03) |>
  transmute(
    market = "HANDICAP", match_date, event_name,
    p_mod, p_mkt, edge_pp = 100 * (p_mod - p_mkt),
    odds, won = as.integer(won),
    pnl_u = if_else(won == 1L, (odds - 1) * 0.98, -1)
  )

cli_alert_success("HANDICAP done: {nrow(eval_hc)} matched lines")

# ==============================================================================
# 3. MOST_180S (3-way, 2024-2026) — Visit-by-Visit 501 Simulator
# ==============================================================================
cli_h1("3. Computing strictly OOS MOST_180S ROI cuts (2024-2026)")

v_dates <- all_m |> distinct(match_id, match_date)
visits_dated <- visits |> left_join(v_dates, by = "match_id")

m180_raw <- bf_p |>
  filter(market_type == "MOST_180S", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.20) |>
  group_by(market_id) |> filter(n() == 3L, sum(won) == 1L) |> ungroup()

ev_pairs <- parse_event_pair(m180_raw$event_name)
m180_mkts <- bind_cols(m180_raw, ev_pairs) |>
  mutate(
    is_tie = grepl("tie|draw", runner_name, ignore.case = TRUE),
    role = case_when(is_tie ~ "tie", player_key == ev_p1_key ~ "p1",
                     player_key == ev_p2_key ~ "p2", TRUE ~ NA_character_)
  ) |>
  filter(!is.na(role)) |>
  group_by(market_id) |>
  filter(n() == 3L, setequal(role, c("p1", "p2", "tie"))) |>
  summarise(
    bf_date = first(match_date), event_name = first(event_name),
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

m_lut_180 <- all_m |>
  filter(!is.na(match_date), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    first_to = pmax(p1_score, p2_score)
  ) |>
  select(match_id, match_date, tier, tournament, is_sets, first_to, pair_key)

m180_j <- m180_mkts |>
  inner_join(m_lut_180, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

win_180 <- seq(min(m180_j$match_date), max(m180_j$match_date), by = "60 days")
sim180_rows <- list()

for (wi in seq_along(win_180)) {
  d0 <- win_180[wi]
  d1 <- if (wi < length(win_180)) win_180[wi + 1L] else max(m180_j$match_date) + 1L
  sub <- m180_j |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next
  v_sub <- visits_dated |> filter(!is.na(match_date), match_date < d0)
  if (nrow(v_sub) < 5000L) next
  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)
  cc  <- fit_checkout_curve(v_sub)
  vm  <- fit_visit_profiles(v_sub, rat, checkout_curve = cc)
  sub <- sub |> filter(k1 %in% vm$profiles$player_key, k2 %in% vm$profiles$player_key)
  if (nrow(sub) == 0L) next

  out_sub <- bind_rows(lapply(seq_len(nrow(sub)), function(j) {
    r <- sub[j, ]
    nm1 <- vm$profiles$player_name[match(r$k1, vm$profiles$player_key)]
    nm2 <- vm$profiles$player_name[match(r$k2, vm$profiles$player_key)]
    ft <- max(3L, as.integer(r$first_to))
    if (isTRUE(r$is_sets)) {
      sv <- sim_match_visits(nm1, nm2, vm, first_to_sets = ft, first_to_legs = 3L,
                             tiebreak_deciding_set = (ft >= 4L), n_sims = 1000L, seed = 180L + j)
      s180_1 <- sv$sims$p1_180s; s180_2 <- sv$sims$p2_180s
    } else {
      p1_row <- vm$profiles[vm$profiles$player_key == r$k1, , drop = FALSE][1, ]
      p2_row <- vm$profiles[vm$profiles$player_key == r$k2, , drop = FALSE][1, ]
      n_sim <- 900L
      w1 <- integer(n_sim); w2 <- integer(n_sim)
      c1 <- integer(n_sim); c2 <- integer(n_sim)
      p1_start_m <- runif(n_sim) < 0.5
      active <- seq_len(n_sim)
      for (lg in seq_len(2L * ft - 1L)) {
        if (length(active) == 0L) break
        p1_srv <- if ((lg %% 2L) == 1L) p1_start_m[active] else !p1_start_m[active]
        lv <- sim_legs_visits(p1_row, p2_row, vm, p1_starts = p1_srv, n_legs = length(active))
        w1[active] <- w1[active] + as.integer(lv$p1_won)
        w2[active] <- w2[active] + as.integer(!lv$p1_won)
        c1[active] <- c1[active] + lv$p1_180s
        c2[active] <- c2[active] + lv$p2_180s
        active <- active[w1[active] < ft & w2[active] < ft]
      }
      s180_1 <- c1; s180_2 <- c2
    }
    n_s <- length(s180_1)
    nv1 <- vm$profiles$n_scoring_visits[match(r$k1, vm$profiles$player_key)]
    nv2 <- vm$profiles$n_scoring_visits[match(r$k2, vm$profiles$player_key)]
    r |> mutate(
      mod_p1 = (sum(s180_1 > s180_2) + 0.5) / (n_s + 1.5),
      mod_p2 = (sum(s180_2 > s180_1) + 0.5) / (n_s + 1.5),
      mod_tie = (sum(s180_1 == s180_2) + 0.5) / (n_s + 1.5),
      min_pbp_v = min(nv1, nv2, na.rm = TRUE)
    )
  }))
  sim180_rows[[length(sim180_rows) + 1L]] <- out_sub
}

ev180 <- bind_rows(sim180_rows)
ev180_q <- ev180 |> filter(min_pbp_v >= 100L)

eval_180_slice <- function(d, era_scope, cut_group, slice, edge_thr = 0.04, side_filter = "all", notes = "") {
  if (nrow(d) < 5L) return(invisible(NULL))
  p_mod_w <- ifelse(d$won_role == "p1", d$mod_p1, ifelse(d$won_role == "p2", d$mod_p2, d$mod_tie))
  p_mkt_w <- ifelse(d$won_role == "p1", d$bf_p1,  ifelse(d$won_role == "p2", d$bf_p2,  d$bf_tie))
  s_all <- bind_rows(
    d |> transmute(side = "player", p_mod = mod_p1, p_mkt = bf_p1, odds = ltp_1, won = as.integer(won_role == "p1")),
    d |> transmute(side = "player", p_mod = mod_p2, p_mkt = bf_p2, odds = ltp_2, won = as.integer(won_role == "p2")),
    d |> transmute(side = "tie",    p_mod = mod_tie, p_mkt = bf_tie, odds = ltp_tie, won = as.integer(won_role == "tie"))
  )
  if (side_filter != "all") s_all <- s_all |> filter(side == side_filter)
  m_u <- calc_bet_metrics(s_all$p_mod, s_all$p_mkt, s_all$odds, s_all$won, edge_thr = edge_thr, max_odds = Inf)
  m_c <- calc_bet_metrics(s_all$p_mod, s_all$p_mkt, s_all$odds, s_all$won, edge_thr = edge_thr, max_odds = 8.0)
  add_roi_row(
    "MOST_180S", era_scope, cut_group, slice, nrow(d),
    -mean(log(pmax(1e-6, p_mod_w))), -mean(log(pmax(1e-6, p_mkt_w))),
    stats::cor(d$mod_p1, d$bf_p1), 100 * mean(abs(d$mod_p1 - d$bf_p1)),
    edge_thr, m_u, m_c, notes
  )
}

eval_180_slice(ev180,   "2024-2026", "Overall / Era", "All Matched (2024-2026)", 0.04)
eval_180_slice(ev180_q, "2024-2026", "Overall / Era", "Quality Filter (>=100 PBP visits)", 0.04, "all", "Recommended filter")
eval_180_slice(ev180_q, "2024-2026", "Side", "Player 1 / Player 2 Only", 0.04, "player")
eval_180_slice(ev180_q, "2024-2026", "Side", "Tie Only", 0.04, "tie")
for (thr in c(0.03, 0.04, 0.05, 0.07)) {
  eval_180_slice(ev180_q, "2024-2026", "Edge Threshold", sprintf("Edge > %dpp (>=100 visits)", round(100 * thr)), thr)
}

s180_q <- bind_rows(
  ev180_q |> transmute(match_date, event_name, p_mod = mod_p1, p_mkt = bf_p1, odds = ltp_1, won = as.integer(won_role == "p1")),
  ev180_q |> transmute(match_date, event_name, p_mod = mod_p2, p_mkt = bf_p2, odds = ltp_2, won = as.integer(won_role == "p2")),
  ev180_q |> transmute(match_date, event_name, p_mod = mod_tie, p_mkt = bf_tie, odds = ltp_tie, won = as.integer(won_role == "tie"))
)
bet_ledger[[length(bet_ledger) + 1L]] <- s180_q |>
  filter(!is.na(odds), odds > 1.01, (p_mod - p_mkt) > 0.04) |>
  transmute(
    market = "MOST_180S", match_date, event_name,
    p_mod, p_mkt, edge_pp = 100 * (p_mod - p_mkt),
    odds, won = as.integer(won),
    pnl_u = if_else(won == 1L, (odds - 1) * 0.98, -1)
  )

cli_alert_success("MOST_180S done: {nrow(ev180)} total ({nrow(ev180_q)} >=100 visits)")

# ==============================================================================
# 4. CORRECT_SCORE (Set-Play WC/WGP, 2021-2026)
# ==============================================================================
cli_h1("4. Computing strictly OOS CORRECT_SCORE ROI cuts (2021-2026)")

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
  ) |>
  filter(valid_runner, !is.na(s1_txt), !is.na(s2_txt))

wc_sets_m <- all_m |>
  filter(is_sets == TRUE, !is.na(match_date), p1_score != p2_score) |>
  mutate(
    k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    first_to = pmax(p1_score, p2_score)
  ) |>
  select(match_id, match_date, tournament, year, first_to, pair_key)

cs_mkts <- cs_raw |>
  group_by(market_id) |>
  summarise(
    bf_date = first(match_date), event_name = first(event_name),
    k1 = first(ev_p1_key), k2 = first(ev_p2_key), pair_key = first(pair_key),
    max_sc = max(pmax(s1_txt, s2_txt)), .groups = "drop"
  ) |>
  inner_join(wc_sets_m, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, max_sc == first_to) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

cs_eval_rows <- list()
for (yr in sort(unique(cs_mkts$year))) {
  for (tr in sort(unique(cs_mkts$tournament[cs_mkts$year == yr]))) {
    sub <- cs_mkts |> filter(year == yr, tournament == tr) |> arrange(match_date)
    as_of <- min(sub$match_date) - 1L
    rat_base <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = as_of, leg_model = leg_mod, include_elo = FALSE)
    tourn_m  <- all_m |> filter(year == yr, tournament == tr)
    is_dido  <- tr %in% DARTS_DEFAULTS$dido_tournaments
    for (j in seq_len(nrow(sub))) {
      r <- sub[j, ]
      prior_t <- tourn_m |> filter(match_date < r$match_date)
      rat <- if (nrow(prior_t) > 0L) {
        apply_live_tournament_momentum(rat_base, prior_t, weight = 0.22, cap = 2.5)
      } else {
        rat_base
      }
      r1 <- rat[rat$player_key == r$k1, , drop = FALSE]
      r2 <- rat[rat$player_key == r$k2, , drop = FALSE]
      avg1 <- if (nrow(r1) > 0L) r1$avg_skill[1] else 83.0
      avg2 <- if (nrow(r2) > 0L) r2$avg_skill[1] else 83.0
      bt1  <- if (nrow(r1) > 0L) r1$bt_theta[1] else -0.35
      bt2  <- if (nrow(r2) > 0L) r2$bt_theta[1] else -0.35
      stg1 <- if (nrow(r1) > 0L) r1$stage_delta[1] else 0
      stg2 <- if (nrow(r2) > 0L) r2$stage_delta[1] else 0
      cva1 <- if (nrow(r1) > 0L) r1$finishing_cva[1] else 0
      cva2 <- if (nrow(r2) > 0L) r2$finishing_cva[1] else 0
      maj1 <- if (nrow(r1) > 0L) r1$major_exp[1] else 0
      maj2 <- if (nrow(r2) > 0L) r2$major_exp[1] else 0
      sd1  <- if (nrow(r1) > 0L) r1$rating_sd[1] else 4.5
      sd2  <- if (nrow(r2) > 0L) r2$rating_sd[1] else 4.5

      eta <- eta_sc * (
        leg_mod$b_avg * (avg1 - avg2) + leg_mod$b_bt * (bt1 - bt2) +
          0.015 * (stg1 - stg2) + 0.60 * (cva1 - cva2) + 0.010 * (maj1 - maj2)
      )
      ft <- as.integer(r$first_to)
      msd_sets <- leg_mod$match_form_sd_sets * (3 / max(3, ft))^0.175
      tot_sd <- sqrt(msd_sets^2 + (ep_sc * eta_per_3da)^2 * (sd1^2 + sd2^2))
      sc_p <- prob_set_scorelines_integrated(
        eta_skill = eta, b0 = leg_mod$b0, match_form_sd = tot_sd,
        first_to_sets = ft, first_to_legs = 3L,
        tiebreak_deciding_set = (!is_dido) && (ft >= 4L)
      )
      runners <- cs_raw |> filter(market_id == r$market_id)
      mod_p <- unname(sc_p[paste0(runners$s1_txt, "-", runners$s2_txt)])
      mod_p <- mod_p / sum(mod_p)
      cs_eval_rows[[length(cs_eval_rows) + 1L]] <- runners |>
        mutate(mod_p = mod_p, first_to = ft, tournament = tr, year = yr)
    }
  }
}

ev_cs_all <- bind_rows(cs_eval_rows)
eval_cs_slice <- function(d, era_scope, cut_group, slice, edge_thr = 0.03, notes = "") {
  if (nrow(d) < 10L) return(invisible(NULL))
  mk <- d |> group_by(market_id) |> summarise(
    pm = mod_p[won == 1L][1], pk = closing_fair_p[won == 1L][1], .groups = "drop"
  )
  m_u <- calc_bet_metrics(d$mod_p, d$closing_fair_p, d$closing_ltp, d$won, edge_thr = edge_thr, max_odds = Inf)
  m_c <- calc_bet_metrics(d$mod_p, d$closing_fair_p, d$closing_ltp, d$won, edge_thr = edge_thr, max_odds = 8.0)
  add_roi_row(
    "CORRECT_SCORE", era_scope, cut_group, slice, nrow(mk),
    -mean(log(pmax(1e-6, mk$pm))), -mean(log(pmax(1e-6, mk$pk))),
    stats::cor(d$mod_p, d$closing_fair_p), 100 * mean(abs(d$mod_p - d$closing_fair_p)),
    edge_thr, m_u, m_c, notes
  )
}

eval_cs_slice(ev_cs_all, "2021-2026", "Overall / Era", "All Set-Play CS (2021-2026)", 0.03, "WC & WGP Set-Play (Gated standalone; strong 35/65 blend)")
eval_cs_slice(ev_cs_all |> filter(match_date >= as.Date("2024-01-01")), "2024-2026", "Overall / Era", "Full Data (2024-2026)", 0.03)
eval_cs_slice(ev_cs_all |> filter(tournament == "pdc-world-championship"), "2021-2026", "Tournament", "PDC World Championship", 0.03, "Beats Close LL; Cap<=8 ROI negative")
eval_cs_slice(ev_cs_all |> filter(tournament == "world-grand-prix"), "2021-2026", "Tournament", "World Grand Prix (DIDO)", 0.03, "DIDO + late pre-off bull-off gap")
for (thr in c(0.02, 0.03, 0.04, 0.05)) {
  eval_cs_slice(ev_cs_all, "2021-2026", "Edge Threshold", sprintf("Edge > %dpp", round(100 * thr)), thr)
}

bet_ledger[[length(bet_ledger) + 1L]] <- ev_cs_all |>
  filter(!is.na(closing_ltp), closing_ltp > 1.01, (mod_p - closing_fair_p) > 0.03) |>
  transmute(
    market = "CORRECT_SCORE", match_date, event_name = paste(event_name, "-", runner_name),
    p_mod = mod_p, p_mkt = closing_fair_p, edge_pp = 100 * (mod_p - closing_fair_p),
    odds = closing_ltp, won = as.integer(won),
    pnl_u = if_else(won == 1L, (closing_ltp - 1) * 0.98, -1)
  )

cli_alert_success("CORRECT_SCORE done: {length(unique(ev_cs_all$market_id))} markets ({nrow(ev_cs_all)} scorelines)")

# Save both caches cleanly
roi_tbl <- bind_rows(roi_rows)
ledger_tbl <- bind_rows(bet_ledger) |> arrange(match_date)

write_parquet(roi_tbl, file.path(cache_dir, "past_roi_cuts_v6.parquet"))
write_parquet(ledger_tbl, file.path(cache_dir, "past_oos_bets_v6.parquet"))

cli_h1("Cached Past OOS ROI Cuts Summary")
print(roi_tbl |> select(market, cut_group, slice, n_matches, dll, bets, win_pct, flat_roi_pct, cap8_roi_pct, p_val, qkelly_mult), n = 60, width = 180)
cli_alert_success("Saved {nrow(roi_tbl)} ROI cuts -> data-raw/cache/past_roi_cuts_v6.parquet")
cli_alert_success("Saved {nrow(ledger_tbl)} OOS bets -> data-raw/cache/past_oos_bets_v6.parquet")
