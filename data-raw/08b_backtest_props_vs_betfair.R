# 08b_backtest_props_vs_betfair.R
# Strictly Out-of-Sample Backtest of:
#   1. Visit-by-Visit 501 Simulator (sim_match_visits) vs Betfair MOST_180S (3-way) closing lines
#   2. Set-Play Exact Scoreline Simulator (sim_match_sets_vec) vs Betfair CORRECT_SCORE closing lines
#
# Personal Use Only — reads strictly local gitignored betfair_historic_props_closing.parquet.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

props_file <- file.path(cache_dir, "betfair_historic_props_closing.parquet")
if (!file.exists(props_file)) {
  cli_abort("Missing {props_file}. Run 07b_betfair_historic_props.R first.")
}

bf_p    <- read_parquet(props_file)
all_m   <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m   <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
visits  <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
leg_mod <- readRDS(file.path(out_dir, "leg_model_final.rds"))

# Merge optional 2019-2026 Mastercaller backfills so 2021-2026 prop markets match cleanly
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

# Attach match_date to visits for strict zero-leakage filtering
v_dates <- all_m |> distinct(match_id, match_date)
visits_dated <- visits |> left_join(v_dates, by = "match_id")

# Helper: extract clean (p1_key, p2_key) from Betfair event_name ("Player A v Player B")
parse_event_pair <- function(ev) {
  parts <- strsplit(ev, "\\s+v\\s+", perl = TRUE)
  p1 <- vapply(parts, function(x) if (length(x) >= 2L) x[1] else NA_character_, character(1))
  p2 <- vapply(parts, function(x) if (length(x) >= 2L) x[2] else NA_character_, character(1))
  tibble::tibble(
    ev_p1_key = make_player_key(normalize_player_name(p1)),
    ev_p2_key = make_player_key(normalize_player_name(p2))
  )
}

# ==============================================================================
# PART 1: MOST_180S (3-way: Player 1 / Player 2 / Tie) vs Betfair Closing Lines
# ==============================================================================
cli_h1("PART 1: Visit-by-Visit 501 Simulator vs Betfair MOST_180S Closing Lines")

m180_raw <- bf_p |>
  filter(market_type == "MOST_180S", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.20) |>
  group_by(market_id) |>
  filter(n() == 3L, sum(won) == 1L) |>
  ungroup()

ev_pairs <- parse_event_pair(m180_raw$event_name)
m180_raw <- bind_cols(m180_raw, ev_pairs) |>
  mutate(
    is_tie = grepl("tie|draw", runner_name, ignore.case = TRUE),
    role = case_when(
      is_tie ~ "tie",
      player_key == ev_p1_key ~ "p1",
      player_key == ev_p2_key ~ "p2",
      TRUE ~ NA_character_
    )
  )

m180_mkts <- m180_raw |>
  filter(!is.na(role)) |>
  group_by(market_id) |>
  filter(n() == 3L, setequal(role, c("p1", "p2", "tie"))) |>
  summarise(
    bf_date = first(match_date),
    event_name = first(event_name),
    k1 = first(ev_p1_key),
    k2 = first(ev_p2_key),
    k_lo = min(first(ev_p1_key), first(ev_p2_key)),
    k_hi = max(first(ev_p1_key), first(ev_p2_key)),
    bf_p1 = closing_fair_p[role == "p1"],
    bf_p2 = closing_fair_p[role == "p2"],
    bf_tie = closing_fair_p[role == "tie"],
    ltp_1 = closing_ltp[role == "p1"],
    ltp_2 = closing_ltp[role == "p2"],
    ltp_tie = closing_ltp[role == "tie"],
    won_role = role[won == 1L][1],
    .groups = "drop"
  ) |>
  mutate(pair_key = paste(k_lo, k_hi, sep = " || "))

m_lut <- all_m |>
  filter(!is.na(match_date), p1_score != p2_score) |>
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
  distinct(match_id, .keep_all = TRUE)

cli_alert_success("Matched {nrow(m180_j)} Betfair 3-way MOST_180S markets ({min(m180_j$match_date)} to {max(m180_j$match_date)})")

# Expanding-window strictly OOS visit-by-visit 180s simulation (quarterly windows for speed)
win_180 <- seq(min(m180_j$match_date), max(m180_j$match_date), by = "60 days")
sim180_rows <- list()

for (wi in seq_along(win_180)) {
  d0 <- win_180[wi]
  d1 <- if (wi < length(win_180)) win_180[wi + 1L] else max(m180_j$match_date) + 1L
  sub <- m180_j |> filter(match_date >= d0, match_date < d1)
  if (nrow(sub) == 0L) next

  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, leg_model = leg_mod, include_elo = FALSE)
  v_sub <- visits_dated |> filter(!is.na(match_date), match_date < d0)
  if (nrow(v_sub) < 5000L) next
  cc <- fit_checkout_curve(v_sub)
  vm <- fit_visit_profiles(v_sub, rat, checkout_curve = cc)

  # Only score matches where BOTH players exist in ratings
  sub <- sub |> filter(k1 %in% vm$profiles$player_key, k2 %in% vm$profiles$player_key)
  if (nrow(sub) == 0L) next

  out_sub <- bind_rows(lapply(seq_len(nrow(sub)), function(j) {
    r <- sub[j, ]
    nm1 <- vm$profiles$player_name[match(r$k1, vm$profiles$player_key)]
    nm2 <- vm$profiles$player_name[match(r$k2, vm$profiles$player_key)]
    ft <- max(3L, as.integer(r$first_to))
    # Simulate 1,200 matches visit-by-visit using exact format!
    if (isTRUE(r$is_sets)) {
      sv <- sim_match_visits(nm1, nm2, vm, first_to_sets = ft, first_to_legs = 3L,
                             tiebreak_deciding_set = (ft >= 4L), n_sims = 1200L, seed = 180L + j)
      s180_1 <- sv$sims$p1_180s
      s180_2 <- sv$sims$p2_180s
    } else {
      # Leg-format visit simulation: simulate match legs via sim_legs_visits
      # Average legs in a first-to-ft leg match approximated by simulating 2*ft-1 legs and stopping at ft wins
      p1_row <- vm$profiles[vm$profiles$player_key == r$k1, , drop = FALSE][1, ]
      p2_row <- vm$profiles[vm$profiles$player_key == r$k2, , drop = FALSE][1, ]
      n_sim <- 1000L
      max_l <- 2L * ft - 1L
      w1 <- integer(n_sim); w2 <- integer(n_sim)
      c1 <- integer(n_sim); c2 <- integer(n_sim)
      p1_start_m <- runif(n_sim) < 0.5
      active <- seq_len(n_sim)
      for (lg in seq_len(max_l)) {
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
    # Laplace smoothing (+0.5) so 0-count outcomes never produce -Inf log
    n_s <- length(s180_1)
    mp1 <- (sum(s180_1 > s180_2) + 0.5) / (n_s + 1.5)
    mp2 <- (sum(s180_2 > s180_1) + 0.5) / (n_s + 1.5)
    mpt <- (sum(s180_1 == s180_2) + 0.5) / (n_s + 1.5)
    nv1 <- vm$profiles$n_scoring_visits[match(r$k1, vm$profiles$player_key)]
    nv2 <- vm$profiles$n_scoring_visits[match(r$k2, vm$profiles$player_key)]
    r |> mutate(mod_p1 = mp1, mod_p2 = mp2, mod_tie = mpt,
                exp180_1 = mean(s180_1), exp180_2 = mean(s180_2),
                min_pbp_v = min(nv1, nv2, na.rm = TRUE))
  }))
  sim180_rows[[length(sim180_rows) + 1L]] <- out_sub
}

ev180 <- bind_rows(sim180_rows)
if (nrow(ev180) > 0L) {
  report_180 <- function(d, label) {
    if (nrow(d) < 10L) return(invisible(NULL))
    p_mod_won <- ifelse(d$won_role == "p1", d$mod_p1, ifelse(d$won_role == "p2", d$mod_p2, d$mod_tie))
    p_mkt_won <- ifelse(d$won_role == "p1", d$bf_p1,  ifelse(d$won_role == "p2", d$bf_p2,  d$bf_tie))
    p_bld_won <- 0.30 * p_mod_won + 0.70 * p_mkt_won
    bets <- bind_rows(
      d |> transmute(edge = mod_p1 - bf_p1, won = as.integer(won_role == "p1"), odds = ltp_1),
      d |> transmute(edge = mod_p2 - bf_p2, won = as.integer(won_role == "p2"), odds = ltp_2),
      d |> transmute(edge = mod_tie - bf_tie, won = as.integer(won_role == "tie"), odds = ltp_tie)
    ) |> filter(!is.na(odds), odds > 1.01, edge > 0.04)
    roi <- if (nrow(bets) > 0L) 100 * mean(ifelse(bets$won == 1L, (bets$odds - 1) * 0.98, -1)) else NA_real_
    cat(sprintf(
      "\nMOST_180S [%s] (n=%d matches):\n  Uniform (1/3) LL = %.4f | Model Visits LL = %.4f | Betfair Close LL = %.4f (dLL = %+.4f) | Blend(30/70) LL = %.4f\n  Corr(p1)=%.4f | Corr(tie)=%.4f | MAE(p1)=%.2f pp | Exp180s/match=%.2f | Tie: Mod=%.1f%% vs Mkt=%.1f%% vs Act=%.1f%%\n  Flat ROI (>4pp edge, %d bets, net 2%% comm): %+.1f%%\n",
      label, nrow(d), log(3),
      -mean(log(pmax(1e-6, p_mod_won))),
      -mean(log(pmax(1e-6, p_mkt_won))),
      -mean(log(pmax(1e-6, p_mod_won))) - (-mean(log(pmax(1e-6, p_mkt_won)))),
      -mean(log(pmax(1e-6, p_bld_won))),
      cor(d$mod_p1, d$bf_p1), cor(d$mod_tie, d$bf_tie),
      100 * mean(abs(d$mod_p1 - d$bf_p1)),
      mean(d$exp180_1 + d$exp180_2),
      100 * mean(d$mod_tie), 100 * mean(d$bf_tie), 100 * mean(d$won_role == "tie"),
      nrow(bets), roi
    ))
  }
  report_180(ev180, "ALL 2025-2026")
  report_180(ev180 |> filter(min_pbp_v >= 100L), "BOTH PLAYERS >=100 PRE-MATCH PBP VISITS")
}

# ==============================================================================
# PART 2: CORRECT_SCORE (Exact Set Scorelines on 2025 + 2026 PDC World Championships)
# ==============================================================================
cli_h1("PART 2: Set-Play Simulator vs Betfair CORRECT_SCORE Closing Lines (WC 2025 + 2026)")

cs_raw <- bf_p |>
  filter(market_type == "CORRECT_SCORE", !is.na(closing_fair_p), !is.na(won), !is.na(match_date),
         market_overround >= 0.85, market_overround <= 1.25) |>
  group_by(market_id) |>
  filter(n() >= 4L, sum(won) == 1L) |>
  ungroup()

ev_cs <- parse_event_pair(cs_raw$event_name)
cs_raw <- bind_cols(cs_raw, ev_cs) |>
  mutate(
    k_lo = pmin(ev_p1_key, ev_p2_key),
    k_hi = pmax(ev_p1_key, ev_p2_key),
    pair_key = paste(k_lo, k_hi, sep = " || "),
    # Betfair CORRECT_SCORE labels are "Player Name W-L" (e.g. "Ryan Joyce 3-1", "Darius Labanauskas 3-1")
    w_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\1", runner_name))),
    l_txt = suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\2", runner_name))),
    winner_prefix = make_player_key(normalize_player_name(trimws(sub("\\s*\\d+\\s*[-:]\\s*\\d+\\s*$", "", runner_name)))),
    is_p2_win = (winner_prefix == ev_p2_key),
    valid_runner = (winner_prefix == ev_p1_key | winner_prefix == ev_p2_key),
    s1_txt = if_else(is_p2_win, l_txt, w_txt),
    s2_txt = if_else(is_p2_win, w_txt, l_txt)
  ) |>
  filter(valid_runner, !is.na(s1_txt), !is.na(s2_txt))

# Match to WC set-play matches (is_sets == TRUE)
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
    n_runners = n(),
    max_sc = max(pmax(s1_txt, s2_txt)),
    .groups = "drop"
  ) |>
  inner_join(wc_sets_m, by = "pair_key", relationship = "many-to-many") |>
  mutate(date_diff = abs(as.numeric(match_date - bf_date))) |>
  filter(date_diff <= 3, max_sc == first_to) |>
  arrange(date_diff) |>
  distinct(market_id, .keep_all = TRUE) |>
  distinct(match_id, .keep_all = TRUE)

cli_alert_success("Matched {nrow(cs_mkts)} Betfair Set-Play CORRECT_SCORE markets ({min(cs_mkts$match_date)} to {max(cs_mkts$match_date)})")

# Score strictly causally for each WC/WGP year (v6.1 Kalman + live momentum + Exact GH DP)
cs_eval_rows <- list()
ep_sc  <- leg_mod$epistemic_scale %||% 0.85
eta_sc <- leg_mod$eta_scale %||% 1.0
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc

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
      msd_sets <- (leg_mod$match_form_sd_sets %||% 0.40) * (3 / max(3, ft))^0.175
      tot_sd <- sqrt(msd_sets^2 + (ep_sc * eta_per_3da)^2 * (sd1^2 + sd2^2))

      sc_p <- prob_set_scorelines_integrated(
        eta_skill = eta, b0 = leg_mod$b0, match_form_sd = tot_sd,
        first_to_sets = ft, first_to_legs = 3L,
        tiebreak_deciding_set = (!is_dido) && (ft >= 4L)
      )

      runners <- cs_raw |> filter(market_id == r$market_id)
      mod_p <- unname(sc_p[paste0(runners$s1_txt, "-", runners$s2_txt)])
      mod_p <- mod_p / sum(mod_p)

      runners <- runners |> mutate(mod_p = mod_p, first_to = ft, tournament = tr, year = yr)
      cs_eval_rows[[length(cs_eval_rows) + 1L]] <- runners
    }
  }
}

ev_cs_all <- bind_rows(cs_eval_rows)
if (nrow(ev_cs_all) > 0L) {
  mkt_summary <- ev_cs_all |>
    group_by(market_id, first_to) |>
    summarise(
      k = n(),
      p_mod_win = mod_p[won == 1L][1],
      p_mkt_win = closing_fair_p[won == 1L][1],
      top1_mod = as.integer(which.max(mod_p) == which(won == 1L)[1]),
      top1_mkt = as.integer(which.max(closing_fair_p) == which(won == 1L)[1]),
      exp_tot_mod = sum(mod_p * (s1_txt + s2_txt)),
      exp_tot_mkt = sum(closing_fair_p * (s1_txt + s2_txt)),
      act_tot = (s1_txt + s2_txt)[won == 1L][1],
      .groups = "drop"
    )
  bets_cs <- ev_cs_all |>
    filter(!is.na(closing_ltp), closing_ltp > 1.01, (mod_p - closing_fair_p) > 0.03)
  roi_cs <- if (nrow(bets_cs) > 0L) 100 * mean(ifelse(bets_cs$won == 1L, (bets_cs$closing_ltp - 1) * 0.98, -1)) else NA_real_

  cat(sprintf(
    "\nCORRECT_SCORE Exact Set Scorelines (n=%d WC/WGP matches, %d total scoreline runners):\n  Uniform (1/K) LL = %.4f\n  Model v5 LL      = %.4f\n  Betfair Close LL = %.4f (dLL = %+.4f)\n  Blend (35/65) LL = %.4f\n  Runner-level Corr(mod_p, bf_p) = %.4f | Runner MAE = %.2f pp\n  Top-1 Exact Scoreline Hit Rate: Model=%.1f%% vs Betfair=%.1f%%\n  Total Sets Calibration: Actual=%.2f | Model=%.2f (RMSE=%.3f) | Betfair=%.2f (RMSE=%.3f)\n  Flat ROI (>3pp edge, %d bets, net 2%% comm): %+.1f%%\n",
    nrow(mkt_summary), nrow(ev_cs_all),
    mean(log(mkt_summary$k)),
    -mean(log(pmax(1e-6, mkt_summary$p_mod_win))),
    -mean(log(pmax(1e-6, mkt_summary$p_mkt_win))),
    -mean(log(pmax(1e-6, mkt_summary$p_mod_win))) - (-mean(log(pmax(1e-6, mkt_summary$p_mkt_win)))),
    -mean(log(pmax(1e-6, 0.35 * mkt_summary$p_mod_win + 0.65 * mkt_summary$p_mkt_win))),
    cor(ev_cs_all$mod_p, ev_cs_all$closing_fair_p),
    100 * mean(abs(ev_cs_all$mod_p - ev_cs_all$closing_fair_p)),
    100 * mean(mkt_summary$top1_mod), 100 * mean(mkt_summary$top1_mkt),
    mean(mkt_summary$act_tot),
    mean(mkt_summary$exp_tot_mod), sqrt(mean((mkt_summary$act_tot - mkt_summary$exp_tot_mod)^2)),
    mean(mkt_summary$exp_tot_mkt), sqrt(mean((mkt_summary$act_tot - mkt_summary$exp_tot_mkt)^2)),
    nrow(bets_cs), roi_cs
  ))
}
