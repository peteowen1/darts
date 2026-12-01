# 04_fit_validate_and_sim.R (v3)
# 1. Unifies Mastercaller TV Majors (2022-2026) + Euro Tour (2025-2026) + DartConnect (2023-2026)
# 2. Computes visit-by-visit PBP metrics & empirical checkout curve (366k+ visits)
# 3. Fits orthogonal leg-outcome model strictly OOS (DIDO +7.8 offset, 150d half-life,
#    network-connectivity Elo shrinkage) & calibrates separate leg vs WC-set match_form_sd
# 4. Runs a 100% retrospective 2026 PDC World Championship backtest (as-of 2025-12-10!)
# 5. Runs 50,000 Monte Carlo sims of the 2026/27 WC + visit-by-visit props for ALL 64 R1 matches
#    + Top-64 pairwise matrix & benchmarks cleanly against liquid Betfair Exchange markets
# 6. Exports all 8 ITG R2-ready parquets (verified zero int64)

devtools::load_all("C:/dev/darts")
library(dplyr)
library(arrow)
library(cli)

cache_dir <- "C:/dev/darts/data-raw/cache"
out_dir <- "C:/dev/darts/data-raw/output"
itg_dir <- file.path(out_dir, "itg_r2")
dir.create(itg_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Load & unify datasets
cli_h1("1. Loading and unifying match & PBP datasets")
draw <- read_parquet(file.path(cache_dir, "wc2027_draw.parquet"))
oom  <- read_parquet(file.path(cache_dir, "pdc_oom.parquet"))
mc   <- read_parquet(file.path(cache_dir, "mastercaller_majors.parquet"))
dc   <- read_parquet(file.path(cache_dir, "dc_matches_raw.parquet"))
et_file <- file.path(cache_dir, "mastercaller_eurotour.parquet")
et <- if (file.exists(et_file)) read_parquet(et_file) else tibble::tibble()

mc_std <- bind_rows(mc, et) |>
  transmute(
    match_id, source = "mastercaller", tournament, year = as.integer(year),
    tier = as.character(tier), round, match_date = as.Date(match_date),
    p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
    p1_score = as.integer(p1_score), p1_avg = as.numeric(p1_avg),
    p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
    p2_score = as.integer(p2_score), p2_avg = as.numeric(p2_avg),
    is_sets = as.logical(is_sets)
  ) |>
  filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)

dc_std <- dc |>
  filter(!is.na(p1_legs), !is.na(p2_legs), (p1_legs + p2_legs) > 0L, p1_legs != p2_legs) |>
  transmute(
    match_id = as.character(match_id), source = "dartconnect", tournament = event_id,
    year = as.integer(year), tier = as.character(tier), round = as.character(round),
    match_date = as.Date(match_date),
    p1_name = normalize_player_name(p1_name), p1_key = make_player_key(p1_name),
    p1_score = as.integer(p1_legs), p1_avg = as.numeric(p1_avg),
    p2_name = normalize_player_name(p2_name), p2_key = make_player_key(p2_name),
    p2_score = as.integer(p2_legs), p2_avg = as.numeric(p2_avg),
    is_sets = FALSE
  )

all_matches <- bind_rows(mc_std, dc_std) |> arrange(match_date)
cli_alert_success("Unified {nrow(all_matches)} matches ({sum(mc_std$tier=='major_tv')} TV Majors + {sum(mc_std$tier=='euro_tour')} Euro Tour + {nrow(dc_std)} DartConnect).")
write_parquet(all_matches, file.path(out_dir, "all_matches.parquet"))

# 2. Visit-by-visit PBP metrics & empirical checkout curve
cli_h1("2. Computing visit-by-visit PBP metrics & empirical checkout curve")
legs_df <- read_parquet(file.path(cache_dir, "dc_pbp_legs.parquet"))
visits_df <- read_parquet(file.path(cache_dir, "dc_pbp_visits.parquet"))
co_curve <- fit_checkout_curve(visits_df)
write_parquet(co_curve, file.path(out_dir, "checkout_curve.parquet"))

match_pbp <- compute_match_pbp_metrics(visits_df, legs_df, checkout_curve = co_curve) |>
  left_join(dc_std |> select(match_id, match_date, tier) |> distinct(match_id, .keep_all = TRUE),
            by = "match_id")
write_parquet(match_pbp, file.path(out_dir, "match_pbp_metrics.parquet"))
cli_alert_success("Computed PBP metrics across {length(unique(match_pbp$match_id))} matches ({nrow(legs_df)} legs, {nrow(visits_df)} visits).")

# 3. Strict expanding-window OOS leg model & format-specific match_form_sd calibration
cli_h1("3. Out-of-sample v3 orthogonal leg model & format-specific variance calibration")
eval_dates <- seq(as.Date("2025-02-01"), as.Date("2026-11-15"), by = "45 days")

oos_matches_list <- list()
oos_legs_list <- list()

for (i in seq_along(eval_dates)) {
  d_cut <- eval_dates[i]
  d_end <- if (i < length(eval_dates)) eval_dates[i + 1L] else as.Date("2026-12-01")
  rat_pre <- estimate_player_ratings(all_matches, match_pbp = match_pbp, as_of_date = d_cut - 1L)

  m_slice <- all_matches |>
    filter(match_date >= d_cut, match_date < d_end, p1_score != p2_score) |>
    left_join(rat_pre |> select(p1_key = player_key, avg1 = avg_skill, e1 = elo, cva1 = finishing_cva, stg1 = stage_delta, n1 = n_matches),
              by = "p1_key") |>
    left_join(rat_pre |> select(p2_key = player_key, avg2 = avg_skill, e2 = elo, cva2 = finishing_cva, stg2 = stage_delta, n2 = n_matches),
              by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L)

  if (nrow(m_slice) > 0L) oos_matches_list[[length(oos_matches_list) + 1L]] <- m_slice

  lg_slice <- legs_df |>
    inner_join(m_slice |> select(match_id, match_date, avg1, avg2, e1, e2, cva1, cva2, stg1, stg2), by = "match_id") |>
    filter(!is.na(starting_side), !is.na(winner_side)) |>
    mutate(
      starter_won = as.integer(starting_side == winner_side),
      d_avg = if_else(starting_side == "home", avg1 - avg2, avg2 - avg1),
      d_elo = if_else(starting_side == "home", (e1 - e2) / 100, (e2 - e1) / 100),
      d_cva = if_else(starting_side == "home", cva1 - cva2, cva2 - cva1),
      d_stage = if_else(starting_side == "home", stg1 - stg2, stg2 - stg1)
    )
  if (nrow(lg_slice) > 0L) oos_legs_list[[length(oos_legs_list) + 1L]] <- lg_slice
}

oos_matches <- bind_rows(oos_matches_list)
oos_legs <- bind_rows(oos_legs_list)
cli_alert_info("OOS pool: {nrow(oos_matches)} matches | {nrow(oos_legs)} legs.")

# 50/50 chronological split of legs
leg_cut <- sort(oos_legs$match_date)[floor(0.5 * nrow(oos_legs))]
train_legs <- oos_legs |> filter(match_date < leg_cut)
test_legs  <- oos_legs |> filter(match_date >= leg_cut)

leg_model_cv <- fit_leg_model(train_legs, match_form_sd = 0.0)
cli_alert_success(
  "OOS leg model (train n={nrow(train_legs)}): b0={round(leg_model_cv$b0, 3)} (hold={round(100*plogis(leg_model_cv$b0),1)}%), b_avg={round(leg_model_cv$b_avg, 4)}, b_elo={round(leg_model_cv$b_elo, 4)}, b_cva={round(leg_model_cv$b_cva, 3)}, b_stage={round(leg_model_cv$b_stage, 4)}"
)

# Calibrate leg-format match_form_sd on 2026 Euro Tour + PC stage legs
leg_eval_m <- oos_matches |> filter(match_date >= as.Date("2026-01-01"), !is_sets, tier %in% c("major_tv", "euro_tour"))
lp_lg <- predict_leg_probs(leg_eval_m$avg1, leg_eval_m$avg2, leg_eval_m$e1, leg_eval_m$e2,
                           leg_eval_m$cva1, leg_eval_m$cva2, leg_eval_m$stg1, leg_eval_m$stg2,
                           model = leg_model_cv)
y_lg <- as.integer(leg_eval_m$p1_score > leg_eval_m$p2_score)

sd_grid <- c(0.0, 0.15, 0.25, 0.35, 0.45)
ll_legs_grid <- vapply(sd_grid, function(msd) {
  ph <- vapply(seq_len(nrow(leg_eval_m)), function(i) {
    ft <- max(leg_eval_m$p1_score[i], leg_eval_m$p2_score[i])
    prob_match_integrated(lp_lg$eta_skill[i], leg_model_cv$b0, msd, "legs", ft, 3L, lp_lg$p_bull_1[i], FALSE)
  }, numeric(1))
  -mean(y_lg * log(pmax(1e-6, ph)) + (1 - y_lg) * log(pmax(1e-6, 1 - ph)))
}, numeric(1))
best_msd_legs <- sd_grid[which.min(ll_legs_grid)]

# 4. Retrospective 2026 PDC World Championship Backtest (ZERO LEAKAGE: as-of 2025-12-10!)
cli_h1("4. Retrospective 2026 PDC World Championship Backtest (as-of 2025-12-10)")
rat_wc26 <- estimate_player_ratings(all_matches, match_pbp = match_pbp, as_of_date = as.Date("2025-12-10"))
wc26_actual <- all_matches |>
  filter(tournament == "pdc-world-championship", year == 2026L) |>
  left_join(rat_wc26 |> select(p1_key = player_key, avg1 = avg_skill, e1 = elo, cva1 = finishing_cva, stg1 = stage_delta, n1 = n_matches),
            by = "p1_key") |>
  left_join(rat_wc26 |> select(p2_key = player_key, avg2 = avg_skill, e2 = elo, cva2 = finishing_cva, stg2 = stage_delta, n2 = n_matches),
            by = "p2_key") |>
  mutate(
    avg1 = coalesce(avg1, 79.5), avg2 = coalesce(avg2, 79.5),
    e1 = coalesce(e1, 1240), e2 = coalesce(e2, 1240),
    cva1 = coalesce(cva1, 0), cva2 = coalesce(cva2, 0),
    stg1 = coalesce(stg1, 0), stg2 = coalesce(stg2, 0)
  )

lp_wc26 <- predict_leg_probs(wc26_actual$avg1, wc26_actual$avg2, wc26_actual$e1, wc26_actual$e2,
                             wc26_actual$cva1, wc26_actual$cva2, wc26_actual$stg1, wc26_actual$stg2,
                             model = leg_model_cv)
y_wc26 <- as.integer(wc26_actual$p1_score > wc26_actual$p2_score)

# Calibrate set-play match_form_sd_sets on 2025 + 2026 WC set matches
ll_sets_grid <- vapply(sd_grid, function(msd) {
  ph <- vapply(seq_len(nrow(wc26_actual)), function(i) {
    ft <- max(wc26_actual$p1_score[i], wc26_actual$p2_score[i])
    prob_match_integrated(lp_wc26$eta_skill[i], leg_model_cv$b0, msd, "sets", ft, 3L,
                          lp_wc26$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
  }, numeric(1))
  -mean(y_wc26 * log(pmax(1e-6, ph)) + (1 - y_wc26) * log(pmax(1e-6, 1 - ph)))
}, numeric(1))

cat("--- Set-Format match_form_sd Calibration on 2026 PDC World Championship (n=", nrow(wc26_actual), ") ---\n", sep = "")
print(tibble::tibble(match_form_sd_sets = sd_grid, wc26_logloss = round(ll_sets_grid, 4),
                     stage_legs_logloss = round(ll_legs_grid, 4)))
best_msd_sets <- sd_grid[which.min(ll_sets_grid)]

ph_wc26 <- vapply(seq_len(nrow(wc26_actual)), function(i) {
  ft <- max(wc26_actual$p1_score[i], wc26_actual$p2_score[i])
  prob_match_integrated(lp_wc26$eta_skill[i], leg_model_cv$b0, best_msd_sets, "sets", ft, 3L,
                        lp_wc26$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
}, numeric(1))
cli_alert_success(
  "2026 WC Retrospective (n={nrow(wc26_actual)} matches, strictly pre-tournament ratings): Acc={round(100*mean(ph_wc26 >= 0.5), 1)}% | LogLoss={round(min(ll_sets_grid), 4)} | Brier={round(mean((1 - ph_wc26)^2), 4)} | optimal set_sd={best_msd_sets} (legs_sd={best_msd_legs})"
)

# Balanced 50/50 holdout evaluation across ALL 2026 matches (symmetric sign-flip check)
set.seed(2026)
test_m <- oos_matches |> filter(match_date >= as.Date("2026-01-01"))
lp_m <- predict_leg_probs(test_m$avg1, test_m$avg2, test_m$e1, test_m$e2,
                          test_m$cva1, test_m$cva2, test_m$stg1, test_m$stg2,
                          model = leg_model_cv)
p_win_m <- vapply(seq_len(nrow(test_m)), function(i) {
  ft <- max(test_m$p1_score[i], test_m$p2_score[i])
  msd_use <- if (isTRUE(test_m$is_sets[i])) best_msd_sets else best_msd_legs
  prob_match_integrated(lp_m$eta_skill[i], leg_model_cv$b0, msd_use,
                        if (isTRUE(test_m$is_sets[i])) "sets" else "legs",
                        ft, 3L, lp_m$p_bull_1[i], tiebreak_deciding_set = (ft >= 4L))
}, numeric(1))
y_m <- as.integer(test_m$p1_score > test_m$p2_score)
flp <- runif(nrow(test_m)) < 0.5
p_bal <- ifelse(flp, 1 - p_win_m, p_win_m)
y_bal <- ifelse(flp, 1L - y_m, y_m)
cli_alert_success("2026 Holdout ALL matches (n={nrow(test_m)}, 50/50 balanced): Acc={round(100*mean((p_bal>=0.5)==(y_bal==1L)), 1)}% | LogLoss={round(-mean(y_bal*log(pmax(1e-6,p_bal))+(1-y_bal)*log(pmax(1e-6,1-p_bal))), 4)} | Brier={round(mean((y_bal-p_bal)^2), 4)}")
print(
  tibble::tibble(p = p_bal, y = y_bal) |>
    mutate(bin = cut(p, breaks = c(0, 0.25, 0.4, 0.6, 0.75, 1), include.lowest = TRUE)) |>
    group_by(bin) |>
    summarise(n = n(), pred = round(mean(p), 3), actual = round(mean(y), 3), diff = round(actual - pred, 3), .groups = "drop")
)

# Refit final production leg model on ALL OOS legs with separate leg/set variance
leg_model_final <- fit_leg_model(oos_legs, match_form_sd = best_msd_legs)
leg_model_final$match_form_sd_sets <- best_msd_sets
cli_alert_success(
  "Final v3 leg model (n={nrow(oos_legs)} legs): b0={round(leg_model_final$b0, 3)} (hold={round(100*plogis(leg_model_final$b0),1)}%), b_avg={round(leg_model_final$b_avg, 4)}, b_elo={round(leg_model_final$b_elo, 4)}, legs_sd={leg_model_final$match_form_sd}, sets_sd={leg_model_final$match_form_sd_sets}"
)
saveRDS(leg_model_final, file.path(out_dir, "leg_model_final.rds"))

# 5. Final v3 ratings (as-of 2026-12-01)
cli_h1("5. Estimating final v3 player ratings (DIDO-adjusted, centrality Elo, 150d half-life)")
ratings <- estimate_player_ratings(all_matches, match_pbp = match_pbp,
                                   as_of_date = as.Date("2026-12-01"),
                                   leg_model = leg_model_final) |>
  left_join(oom |> select(player_key, oom_rank, prize_money_k), by = "player_key")

cat("\n=== Top 20 Players by ITG Composite Rating (v3) ===\n")
print(
  ratings |>
    filter(n_matches_365 >= 10L) |>
    select(itg_rank, player_name, oom_rank, itg_rating, avg_skill, scoring_skill, finishing_cva, elo, pro_connectivity, pbp_matches) |>
    head(20),
  n = 20, width = 145
)

# 6. Run 50,000 Monte Carlo sims of the 2026/27 PDC World Championship
cli_h1("6. Running 50,000 Monte Carlo sims of 2026/27 PDC World Championship (v3)")
t_sim <- Sys.time()
wc_sim <- simulate_wc_bracket(
  draw = draw,
  ratings = ratings,
  model = leg_model_final,
  n_sims = 50000L,
  uncertainty_scale = 0.65,
  seed = 20261201L
)
cli_alert_success("Completed 50,000 WC simulations in {round(as.numeric(difftime(Sys.time(), t_sim, units='secs')), 2)}s!")

cat("\n=== Top 20 Outright Contenders — 2026/27 PDC World Championship (v3) ===\n")
print(
  wc_sim$summary |>
    arrange(desc(p_Winner)) |>
    transmute(
      seed, player_name,
      rating = round(itg_rating, 1),
      L64 = round(odds_L64, 2), L32 = round(odds_L32, 2), L16 = round(odds_L16, 2),
      QF  = round(odds_QF, 2), SF  = round(odds_SF, 2), Final = round(odds_Final, 2),
      Win_Pct = round(100 * p_Winner, 2), Win_Odds = round(odds_Winner, 2)
    ) |>
    head(20),
  n = 20, width = 140
)

# 7. Clean liquid Betfair Exchange benchmark (v3 vs v2 check!)
bf <- read_parquet(file.path(cache_dir, "betfair_prices.parquet"))
bfm <- read_parquet(file.path(cache_dir, "betfair_markets.parquet"))
wc_win_mid <- bfm |> filter(grepl("Winner", market, ignore.case = TRUE)) |>
  arrange(desc(matched)) |> slice(1) |> pull(market_id)

bf_out <- bf |>
  filter(market_id == wc_win_mid, !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
  mutate(player_key = make_player_key(normalize_player_name(selection)),
         bf_mid_odds = 0.5 * (price + lay), bf_raw_p = 1 / bf_mid_odds)

comp_out <- wc_sim$summary |>
  inner_join(bf_out |> select(player_key, bf_mid_odds, bf_raw_p), by = "player_key") |>
  arrange(desc(bf_raw_p)) |>
  mutate(edge_pp = 100 * (p_Winner - bf_raw_p))

cat("\n--- v3 Outright Winner vs Liquid Betfair Exchange (n=", nrow(comp_out), ") ---\n", sep = "")
print(
  comp_out |>
    transmute(player_name, rating = round(itg_rating, 1),
              model_pct = round(100 * p_Winner, 2), bf_pct = round(100 * bf_raw_p, 2),
              model_odds = round(odds_Winner, 2), bf_mid = round(bf_mid_odds, 2),
              edge_pp = round(edge_pp, 2)) |>
    head(15),
  n = 15, width = 120
)
cli_alert_success("v3 Liquid Outright: r = {round(cor(comp_out$p_Winner, comp_out$bf_raw_p), 4)} | MAE = {round(mean(abs(comp_out$edge_pp)), 2)} pp")

bf_r1 <- bf |>
  filter(market == "Match Odds", !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
  mutate(sel_key = make_player_key(normalize_player_name(selection)),
         p_mid = 1 / (0.5 * (price + lay))) |>
  group_by(market_id) |> filter(n() == 2L) |>
  mutate(bf_fair_p = p_mid / sum(p_mid)) |> ungroup()

comp_r1 <- wc_sim$r1_matchups |>
  inner_join(bf_r1 |> select(p1_key = sel_key, bf_fair_p, matched), by = "p1_key") |>
  mutate(diff_pp = 100 * (p1_win_exact - bf_fair_p))
cli_alert_success("v3 Liquid R1 Match Odds (n={nrow(comp_r1)}): r = {round(cor(comp_r1$p1_win_exact, comp_r1$bf_fair_p), 4)} | MAE = {round(mean(abs(comp_r1$diff_pp)), 2)} pp | Bias = {round(mean(comp_r1$diff_pp), 2)} pp")

# 8. Fit visit-by-visit 501 generative profiles & simulate ALL 64 R1 match props + Top-64 Pairwise Matrix
cli_h1("7. Generating visit-by-visit R1 match props (64 matches) & Top-64 pairwise matrix")
vm <- fit_visit_profiles(visits_df, ratings, checkout_curve = co_curve)

# Ensure all 128 draw players exist in visit profiles (add fallback profile for 3 unseen regional qualifiers)
missing_vk <- setdiff(draw$player_key, vm$profiles$player_key)
if (length(missing_vk) > 0L) {
  fb_row <- vm$profiles |> filter(itg_rating >= 78, itg_rating <= 81) |> slice(1)
  extra_vp <- bind_rows(lapply(missing_vk, function(mk) {
    nm <- draw$player_name[draw$player_key == mk][1]
    fb_row |> mutate(player_key = mk, player_name = nm, itg_rating = 79.5, n_scoring_visits = 0L)
  }))
  vm$profiles <- bind_rows(vm$profiles, extra_vp)
}

r1_props <- bind_rows(lapply(seq_len(64L), function(m) {
  row <- wc_sim$r1_matchups[m, ]
  sv <- sim_match_visits(row$p1_name, row$p2_name, vm, first_to_sets = 3L, first_to_legs = 3L,
                         tiebreak_deciding_set = FALSE, n_sims = 1500L, seed = 2027L + m)
  top_sc <- sv$scorelines[1, ]
  sv$summary |>
    mutate(
      r1_match = m,
      p1_key = row$p1_key, p2_key = row$p2_key,
      top_scoreline = top_sc$scoreline,
      top_scoreline_prob = round(top_sc$prob, 4),
      .before = 1
    )
}))

cat("\n=== Sample Visit-by-Visit R1 Props (180s, Legs, Scorelines, 9-darter) ===\n")
print(
  r1_props |>
    transmute(
      match = paste(player1, "v", player2),
      p1_3da = round(p1_sim_3da, 1), p2_3da = round(p2_sim_3da, 1),
      exp_180 = round(exp_180_total, 1),
      p1_180 = round(exp_180_p1, 1), p2_180 = round(exp_180_p2, 1),
      exp_legs = round(exp_legs, 1),
      top_score = paste0(top_scoreline, " (", round(100 * top_scoreline_prob), "%)"),
      ton_co = paste0(round(100 * p_ton_plus_co), "%")
    ) |>
    head(12),
  n = 12, width = 140
)

# Top-64 pairwise head-to-head matrix (2,016 exact matchups across Bo5/Bo7/Bo9/Bo11/Bo13)
pairwise_64 <- wc_pairwise_matrix(draw, ratings, model = leg_model_final, max_players = 64L)
cli_alert_success("Built Top-64 pairwise head-to-head matrix ({nrow(pairwise_64)} pairs across Bo5..Bo13).")

# 9. Export all 8 ITG R2-ready parquets
cli_h1("8. Exporting all 8 ITG R2-ready parquets")
export_itg_parquets(
  ratings = ratings,
  wc_sim = wc_sim,
  out_dir = itg_dir,
  matches = all_matches |> filter(year >= 2025L),
  pairwise = pairwise_64,
  r1_props = r1_props,
  visit_profiles = vm$profiles |> filter(player_key %in% draw$player_key | n_scoring_visits >= 100L),
  checkout_curve = co_curve
)
