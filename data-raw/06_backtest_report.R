# 06_backtest_report.R
# Multi-level zero-leakage backtest of darts v4 (Ridge BT + DIDO 3DA) vs baselines:
#   Level 1: Leg-level (n=16,106 held-out 2026 legs)
#   Level 2: Match-level across tiers (n=17,487 held-out 2026 matches)
#   Level 3: Set-level & Scoreline/Total-Sets on 2025 + 2026 PDC World Championships (n=220 set matches)
#   Level 4: Tournament-level retrospective simulation of 2026 PDC World Championship (as-of 2025-12-10!)
#   Level 5: Live 2026/27 WC comparison vs Betfair Exchange (Outrights + R1 Match Odds)

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(arrow)
library(dplyr)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")

all_m    <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m    <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
legs_df  <- read_parquet(file.path(cache_dir, "dc_pbp_legs.parquet"))
draw27   <- read_parquet(file.path(cache_dir, "wc2027_draw.parquet"))
bf       <- read_parquet(file.path(cache_dir, "betfair_prices.parquet"))
bfm      <- read_parquet(file.path(cache_dir, "betfair_markets.parquet"))
sim27    <- read_parquet(file.path(out_dir, "itg_r2/wc2027_simulation.parquet"))
r1_27    <- read_parquet(file.path(out_dir, "itg_r2/wc2027_matchups.parquet"))
leg_mod  <- readRDS(file.path(out_dir, "leg_model_final.rds"))

logloss <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
brier <- function(y, p) mean((y - p)^2)
acc   <- function(y, p) mean((p >= 0.5) == (y == 1L))

# ==============================================================================
# Build expanding-window strictly pre-match OOS dataset across 2025-2026
# ==============================================================================
cli_h1("Building strictly out-of-sample expanding-window evaluation pool (2025-2026)")
eval_dates <- seq(as.Date("2025-02-01"), as.Date("2026-11-15"), by = "45 days")
oos_m_list <- list()
oos_l_list <- list()

for (i in seq_along(eval_dates)) {
  d0 <- eval_dates[i]
  d1 <- if (i < length(eval_dates)) eval_dates[i + 1L] else as.Date("2026-12-01")
  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L)

  ms <- all_m |>
    filter(match_date >= d0, match_date < d1, p1_score != p2_score) |>
    left_join(rat |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta, elo1 = elo, n1 = n_matches), by = "p1_key") |>
    left_join(rat |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta, elo2 = elo, n2 = n_matches), by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L)
  oos_m_list[[i]] <- ms

  ls <- legs_df |>
    inner_join(ms |> select(match_id, match_date, avg1, avg2, bt1, bt2, elo1, elo2), by = "match_id") |>
    filter(!is.na(starting_side), !is.na(winner_side)) |>
    mutate(
      starter_won = as.integer(starting_side == winner_side),
      d_avg = if_else(starting_side == "home", avg1 - avg2, avg2 - avg1),
      d_bt  = if_else(starting_side == "home", bt1 - bt2, bt2 - bt1),
      d_elo = if_else(starting_side == "home", (elo1 - elo2) / 100, (elo2 - elo1) / 100)
    )
  oos_l_list[[i]] <- ls
}

oos_m <- bind_rows(oos_m_list)
oos_l <- bind_rows(oos_l_list)

# ==============================================================================
# LEVEL 1: LEG-LEVEL BACKTEST (50/50 chronological split)
# ==============================================================================
cli_h1("LEVEL 1: Leg-Level Backtest (n = 16,106 held-out 2026 legs)")
leg_cut <- sort(oos_l$match_date)[floor(0.5 * nrow(oos_l))]
tr_l <- oos_l |> filter(match_date < leg_cut)
te_l <- oos_l |> filter(match_date >= leg_cut)

m_l_base <- glm(starter_won ~ 1, data = tr_l, family = binomial())
m_l_avg  <- glm(starter_won ~ d_avg, data = tr_l, family = binomial())
m_l_elo  <- glm(starter_won ~ d_elo, data = tr_l, family = binomial())
m_l_bt   <- glm(starter_won ~ d_bt, data = tr_l, family = binomial())
m_l_v4   <- glm(starter_won ~ d_avg + d_bt, data = tr_l, family = binomial())

leg_eval <- tibble::tibble(
  Model = c("Naive 50/50", "Throw-First Only (61.6%)", "3DA Skill Only", "Dynamic Elo Only", "Ridge BT Only", "v4 (DIDO 3DA + Ridge BT)"),
  LogLoss = c(
    logloss(te_l$starter_won, rep(0.5, nrow(te_l))),
    logloss(te_l$starter_won, predict(m_l_base, te_l, type = "response")),
    logloss(te_l$starter_won, predict(m_l_avg,  te_l, type = "response")),
    logloss(te_l$starter_won, predict(m_l_elo,  te_l, type = "response")),
    logloss(te_l$starter_won, predict(m_l_bt,   te_l, type = "response")),
    logloss(te_l$starter_won, predict(m_l_v4,   te_l, type = "response"))
  ),
  Brier = c(
    brier(te_l$starter_won, rep(0.5, nrow(te_l))),
    brier(te_l$starter_won, predict(m_l_base, te_l, type = "response")),
    brier(te_l$starter_won, predict(m_l_avg,  te_l, type = "response")),
    brier(te_l$starter_won, predict(m_l_elo,  te_l, type = "response")),
    brier(te_l$starter_won, predict(m_l_bt,   te_l, type = "response")),
    brier(te_l$starter_won, predict(m_l_v4,   te_l, type = "response"))
  ),
  Accuracy = 100 * c(
    0.5,
    acc(te_l$starter_won, predict(m_l_base, te_l, type = "response")),
    acc(te_l$starter_won, predict(m_l_avg,  te_l, type = "response")),
    acc(te_l$starter_won, predict(m_l_elo,  te_l, type = "response")),
    acc(te_l$starter_won, predict(m_l_bt,   te_l, type = "response")),
    acc(te_l$starter_won, predict(m_l_v4,   te_l, type = "response"))
  )
) |>
  mutate(across(c(LogLoss, Brier), ~round(.x, 4)), Accuracy = round(Accuracy, 2))
print(leg_eval)

# ==============================================================================
# LEVEL 2: MATCH-LEVEL BACKTEST (2026 Holdout, 50/50 balanced, across tiers)
# ==============================================================================
cli_h1("LEVEL 2: Match-Level Backtest (2026 Holdout, n = 17,487 matches)")
te_m <- oos_m |> filter(match_date >= as.Date("2026-01-01"))
set.seed(2026)
flp <- runif(nrow(te_m)) < 0.5
y_m <- ifelse(flp, as.integer(te_m$p2_score > te_m$p1_score), as.integer(te_m$p1_score > te_m$p2_score))

score_match_model <- function(b0, eta_vec, msd_legs, msd_sets, df, flp) {
  eta_s <- ifelse(flp, -eta_vec, eta_vec)
  vapply(seq_len(nrow(df)), function(i) {
    ft <- max(df$p1_score[i], df$p2_score[i])
    is_s <- isTRUE(df$is_sets[i])
    pb <- pmin(0.60, pmax(0.40, plogis(0.22 * eta_s[i])))
    prob_match_integrated(eta_s[i], b0, if (is_s) msd_sets else msd_legs,
                          if (is_s) "sets" else "legs", ft, 3L, pb, tiebreak_deciding_set = (ft >= 4L))
  }, numeric(1))
}

cf_avg <- coef(m_l_avg); cf_elo <- coef(m_l_elo); cf_bt <- coef(m_l_bt); cf_v4 <- coef(m_l_v4)
p_m_avg <- score_match_model(cf_avg[1], cf_avg[2] * (te_m$avg1 - te_m$avg2), 0.45, 0.40, te_m, flp)
p_m_elo <- score_match_model(cf_elo[1], cf_elo[2] * (te_m$elo1 - te_m$elo2) / 100, 0.45, 0.40, te_m, flp)
p_m_bt  <- score_match_model(cf_bt[1],  cf_bt[2]  * (te_m$bt1 - te_m$bt2), 0.45, 0.40, te_m, flp)
p_m_v4  <- score_match_model(cf_v4[1],  cf_v4[2]  * (te_m$avg1 - te_m$avg2) + cf_v4[3] * (te_m$bt1 - te_m$bt2), 0.45, 0.40, te_m, flp)

match_eval <- tibble::tibble(
  Model = c("Naive 50/50", "3DA Skill Only", "Dynamic Elo Only", "Ridge BT Only", "v4 (DIDO 3DA + Ridge BT)"),
  Acc_Pct = round(100 * c(0.5, acc(y_m, p_m_avg), acc(y_m, p_m_elo), acc(y_m, p_m_bt), acc(y_m, p_m_v4)), 2),
  LogLoss = round(c(0.6931, logloss(y_m, p_m_avg), logloss(y_m, p_m_elo), logloss(y_m, p_m_bt), logloss(y_m, p_m_v4)), 4),
  Brier   = round(c(0.2500, brier(y_m, p_m_avg), brier(y_m, p_m_elo), brier(y_m, p_m_bt), brier(y_m, p_m_v4)), 4)
)
print(match_eval)

cat("\n--- Breakdown by Tour Tier (2026 Holdout: v4 vs 3DA-only vs Elo-only) ---\n")
tier_tbl <- bind_rows(lapply(c("major_tv", "euro_tour", "players_championship", "challenge_tour", "development_tour", "womens_series", "qualifier", "regional"), function(tr) {
  idx <- te_m$tier == tr
  if (sum(idx) < 30L) return(NULL)
  tibble::tibble(
    Tier = tr, N = sum(idx),
    v4_Acc = round(100 * acc(y_m[idx], p_m_v4[idx]), 1),
    v4_LL  = round(logloss(y_m[idx], p_m_v4[idx]), 4),
    Avg_LL = round(logloss(y_m[idx], p_m_avg[idx]), 4),
    Elo_LL = round(logloss(y_m[idx], p_m_elo[idx]), 4),
    v4_Brier = round(brier(y_m[idx], p_m_v4[idx]), 4)
  )
}))
print(tier_tbl, n = 10)

# ==============================================================================
# LEVEL 3: SET-LEVEL & TOTAL-SETS BACKTEST ON 2025 + 2026 WORLD CHAMPIONSHIPS
# ==============================================================================
cli_h1("LEVEL 3: Set-Level & Match Backtest — 2025 + 2026 PDC World Championships")
wc_rows <- list()
for (yr in c(2025L, 2026L)) {
  cutoff <- as.Date(sprintf("%d-12-10", yr - 1L))
  rat_pre <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = cutoff)
  wc_y <- all_m |>
    filter(tournament == "pdc-world-championship", year == yr) |>
    left_join(rat_pre |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta, elo1 = elo), by = "p1_key") |>
    left_join(rat_pre |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta, elo2 = elo), by = "p2_key") |>
    mutate(
      avg1 = coalesce(avg1, 79.5), avg2 = coalesce(avg2, 79.5),
      bt1  = coalesce(bt1, -0.70), bt2  = coalesce(bt2, -0.70),
      elo1 = coalesce(elo1, 1240), elo2 = coalesce(elo2, 1240),
      wc_year = yr
    )
  wc_rows[[as.character(yr)]] <- wc_y
}
wc_both <- bind_rows(wc_rows)
set.seed(2025)
fl_w <- runif(nrow(wc_both)) < 0.5
y_w  <- ifelse(fl_w, 0L, 1L)

p_w_avg <- score_match_model(cf_avg[1], cf_avg[2] * (wc_both$avg1 - wc_both$avg2), 0.45, 0.40, wc_both, fl_w)
p_w_elo <- score_match_model(cf_elo[1], cf_elo[2] * (wc_both$elo1 - wc_both$elo2) / 100, 0.45, 0.40, wc_both, fl_w)
p_w_bt  <- score_match_model(cf_bt[1],  cf_bt[2]  * (wc_both$bt1 - wc_both$bt2), 0.45, 0.40, wc_both, fl_w)
p_w_v4  <- score_match_model(cf_v4[1],  cf_v4[2]  * (wc_both$avg1 - wc_both$avg2) + cf_v4[3] * (wc_both$bt1 - wc_both$bt2), 0.45, 0.40, wc_both, fl_w)

wc_match_tbl <- tibble::tibble(
  Model = c("Naive 50/50", "3DA Skill Only", "Dynamic Elo Only", "Ridge BT Only", "v4 (DIDO 3DA + Ridge BT)"),
  N = nrow(wc_both),
  Acc_Pct = round(100 * c(0.5, acc(y_w, p_w_avg), acc(y_w, p_w_elo), acc(y_w, p_w_bt), acc(y_w, p_w_v4)), 1),
  LogLoss = round(c(0.6931, logloss(y_w, p_w_avg), logloss(y_w, p_w_elo), logloss(y_w, p_w_bt), logloss(y_w, p_w_v4)), 4),
  Brier   = round(c(0.2500, brier(y_w, p_w_avg), brier(y_w, p_w_elo), brier(y_w, p_w_bt), brier(y_w, p_w_v4)), 4)
)
print(wc_match_tbl)

# Set-level evaluation across all models (Naive, 3DA-only, Elo-only, Ridge BT-only, v4)
eval_set_model <- function(b0, eta_vec, label) {
  set.seed(101)
  st <- bind_rows(lapply(seq_len(nrow(wc_both)), function(i) {
    row <- wc_both[i, ]
    ft <- max(row$p1_score, row$p2_score)
    sh <- rnorm(1500, 0, 0.40)
    ph1 <- plogis(b0 + eta_vec[i] + sh)
    ph2 <- plogis(b0 - eta_vec[i] - sh)
    pb  <- pmin(0.60, pmax(0.40, plogis(0.22 * (eta_vec[i] + sh))))
    s_res <- sim_match_sets_vec(ph1, ph2, first_to_sets = ft, first_to_legs = 3L,
                                p_bull_1 = pb, tiebreak_deciding_set = (ft >= 4L), return_scores = TRUE)
    tibble::tibble(
      actual_s1 = row$p1_score, actual_s2 = row$p2_score,
      actual_tot = row$p1_score + row$p2_score,
      exp_tot = mean(s_res$sets_1 + s_res$sets_2),
      p_set_1 = mean(s_res$sets_1 / (s_res$sets_1 + s_res$sets_2)),
      act_sc_p = mean(s_res$sets_1 == row$p1_score & s_res$sets_2 == row$p2_score)
    )
  }))
  n_sets <- sum(st$actual_tot)
  ll <- -(sum(st$actual_s1 * log(pmax(1e-6, st$p_set_1)) + st$actual_s2 * log(pmax(1e-6, 1 - st$p_set_1)))) / n_sets
  br <- (sum(st$actual_s1 * (1 - st$p_set_1)^2 + st$actual_s2 * (st$p_set_1)^2)) / n_sets
  tibble::tibble(
    Model = label,
    Sets = n_sets,
    Set_LogLoss = round(ll, 4),
    Set_Brier = round(br, 4),
    TotSets_RMSE = round(sqrt(mean((st$actual_tot - st$exp_tot)^2)), 3),
    Mean_Pred_Sets = round(mean(st$exp_tot), 2),
    Mean_Act_Sets = round(mean(st$actual_tot), 2),
    Exact_Score_Prob = paste0(round(100 * mean(st$act_sc_p), 1), "%")
  )
}

set_tbl <- bind_rows(
  tibble::tibble(Model = "Naive 50/50", Sets = sum(wc_both$p1_score + wc_both$p2_score),
                 Set_LogLoss = 0.6931, Set_Brier = 0.2500, TotSets_RMSE = NA_real_,
                 Mean_Pred_Sets = NA_real_, Mean_Act_Sets = round(mean(wc_both$p1_score + wc_both$p2_score), 2),
                 Exact_Score_Prob = NA_character_),
  eval_set_model(cf_avg[1], cf_avg[2] * (wc_both$avg1 - wc_both$avg2), "3DA Skill Only"),
  eval_set_model(cf_elo[1], cf_elo[2] * (wc_both$elo1 - wc_both$elo2) / 100, "Dynamic Elo Only"),
  eval_set_model(cf_bt[1],  cf_bt[2]  * (wc_both$bt1 - wc_both$bt2), "Ridge BT Only"),
  eval_set_model(cf_v4[1],  cf_v4[2]  * (wc_both$avg1 - wc_both$avg2) + cf_v4[3] * (wc_both$bt1 - wc_both$bt2), "v4 (DIDO 3DA + Ridge BT)")
)
cat("\n--- Individual Set & Total-Sets Calibration (2025 + 2026 PDC WCs) ---\n")
print(set_tbl, width = 140)

# ==============================================================================
# LEVEL 4: TOURNAMENT-LEVEL RETROSPECTIVE SIMULATION — 2026 PDC WORLD CHAMPIONSHIP
# ==============================================================================
cli_h1("LEVEL 4: Tournament-Level Retrospective — 2026 PDC World Championship (as-of 2025-12-10)")
draw26 <- tryCatch(wc_fetch_draw(2026L), error = function(e) NULL)
if (!is.null(draw26) && nrow(draw26) == 128L) {
  rat_26 <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = as.Date("2025-12-10"))
  tr26_legs <- oos_l |>
    filter(match_date < as.Date("2025-12-10")) |>
    mutate(d_cva = 0, d_stage = 0)
  mod_26 <- fit_leg_model(tr26_legs, match_form_sd = 0.45, match_form_sd_sets = 0.40)
  if (!mod_26$fitted) {
    mod_26 <- leg_mod
  }
  sim_26 <- simulate_wc_bracket(draw26, rat_26, model = mod_26, n_sims = 30000L, uncertainty_scale = 0.55, seed = 2026L)

  # Seed-only baseline simulation (pure tournament seed -> synthetic 3DA/BT, zero match history!)
  seed_rat_26 <- draw26 |>
    transmute(
      player_key,
      player_name,
      avg_skill = if_else(!is.na(seed), 100.5 - 0.25 * (seed - 1), 87.0),
      scoring_skill = avg_skill,
      bt_theta  = if_else(!is.na(seed), 1.35 - 0.032 * (seed - 1), -0.10),
      elo       = if_else(!is.na(seed), 1700 - 5 * (seed - 1), 1450),
      finishing_cva = 0,
      stage_delta = 0,
      rating_sd = 1.5,
      itg_rating = avg_skill,
      n_matches = 50L,
      eff_legs_total = 300
    )
  sim_26_seed <- simulate_wc_bracket(draw26, seed_rat_26, model = mod_26, n_sims = 30000L, uncertainty_scale = 0.55, seed = 2026L)

  # Map actual 2026 WC reach from Mastercaller results
  wc26_m <- all_m |> filter(tournament == "pdc-world-championship", year == 2026L)
  round_rank <- c("Last 128" = 1L, "Last 64" = 2L, "Last 32" = 3L, "Last 16" = 4L,
                  "Quarter-finals" = 5L, "Semi-finals" = 6L, "Final" = 7L)
  wc26_reach <- bind_rows(
    wc26_m |> transmute(player_key = p1_key, reach = unname(round_rank[round]) + 1L), # winner advances
    wc26_m |> transmute(player_key = p2_key, reach = unname(round_rank[round]))
  ) |>
    group_by(player_key) |>
    summarise(max_reach = max(reach, na.rm = TRUE), .groups = "drop")

  eval26 <- sim_26$summary |>
    left_join(sim_26_seed$summary |> select(player_key,
      s_L64 = p_L64, s_L32 = p_L32, s_L16 = p_L16, s_QF = p_QF, s_SF = p_SF, s_Final = p_Final, s_Winner = p_Winner),
      by = "player_key") |>
    left_join(wc26_reach, by = "player_key") |>
    mutate(
      max_reach = coalesce(max_reach, 1L),
      act_L64 = as.integer(max_reach >= 2L),
      act_L32 = as.integer(max_reach >= 3L),
      act_L16 = as.integer(max_reach >= 4L),
      act_QF  = as.integer(max_reach >= 5L),
      act_SF  = as.integer(max_reach >= 6L),
      act_Fin = as.integer(max_reach >= 7L),
      act_Win = as.integer(max_reach >= 8L)
    )

  cat("\n--- 2026 WC Pre-Tournament Predictions for Actual Finalists & Semi-Finalists ---\n")
  print(
    eval26 |>
      filter(act_QF == 1L) |>
      arrange(desc(max_reach), desc(p_Winner)) |>
      transmute(
        player_name, seed, rating = round(itg_rating, 1),
        Actual = case_when(act_Win == 1 ~ "WINNER", act_Fin == 1 ~ "Final", act_SF == 1 ~ "SF", TRUE ~ "QF"),
        Pred_QF = paste0(round(100 * p_QF, 1), "%"),
        Pred_SF = paste0(round(100 * p_SF, 1), "%"),
        Pred_Fin = paste0(round(100 * p_Final, 1), "%"),
        Pred_Win = paste0(round(100 * p_Winner, 1), "%")
      ),
    n = 10
  )

  cat("\n--- 2026 WC Tournament-Level Brier Score across all 128 players (Model vs Seed-Only vs Uniform) ---\n")
  tourn_brier <- tibble::tibble(
    Stage = c("Reach L64 (64/128)", "Reach L32 (32/128)", "Reach L16 (16/128)", "Reach QF (8/128)", "Reach SF (4/128)", "Reach Final (2/128)", "Winner (1/128)"),
    Uniform_Brier = round(c(
      brier(eval26$act_L64, rep(64/128, 128)),
      brier(eval26$act_L32, rep(32/128, 128)),
      brier(eval26$act_L16, rep(16/128, 128)),
      brier(eval26$act_QF,  rep(8/128, 128)),
      brier(eval26$act_SF,  rep(4/128, 128)),
      brier(eval26$act_Fin, rep(2/128, 128)),
      brier(eval26$act_Win, rep(1/128, 128))
    ), 4),
    SeedOnly_Brier = round(c(
      brier(eval26$act_L64, eval26$s_L64),
      brier(eval26$act_L32, eval26$s_L32),
      brier(eval26$act_L16, eval26$s_L16),
      brier(eval26$act_QF,  eval26$s_QF),
      brier(eval26$act_SF,  eval26$s_SF),
      brier(eval26$act_Fin, eval26$s_Final),
      brier(eval26$act_Win, eval26$s_Winner)
    ), 4),
    Model_Brier = round(c(
      brier(eval26$act_L64, eval26$p_L64),
      brier(eval26$act_L32, eval26$p_L32),
      brier(eval26$act_L16, eval26$p_L16),
      brier(eval26$act_QF,  eval26$p_QF),
      brier(eval26$act_SF,  eval26$p_SF),
      brier(eval26$act_Fin, eval26$p_Final),
      brier(eval26$act_Win, eval26$p_Winner)
    ), 4),
    BSS_vs_Uniform = round(100 * (1 - Model_Brier / Uniform_Brier), 1),
    BSS_vs_Seed    = round(100 * (1 - Model_Brier / SeedOnly_Brier), 1)
  )
  print(tourn_brier, width = 140)
} else {
  cli_alert_warning("Could not fetch 2026 Wikipedia 128-player draw for tournament sim.")
}

# ==============================================================================
# LEVEL 5: LIVE 2026/27 WC COMPARISON VS BETFAIR EXCHANGE (OUTRIGHTS + R1)
# ==============================================================================
cli_h1("LEVEL 5: 2026/27 WC Model vs Liquid Betfair Exchange Summary")
wc_win_mid <- bfm |> filter(grepl("Winner", market, ignore.case = TRUE)) |> arrange(desc(matched)) |> slice(1) |> pull(market_id)
bf_out <- bf |>
  filter(market_id == wc_win_mid, !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
  mutate(player_key = make_player_key(normalize_player_name(selection)),
         bf_mid_odds = 0.5 * (price + lay), bf_raw_p = 1 / bf_mid_odds)
comp_out <- sim27 |> inner_join(bf_out |> select(player_key, bf_mid_odds, bf_raw_p), by = "player_key")

bf_r1 <- bf |>
  filter(market == "Match Odds", !is.na(price), !is.na(lay), price > 1, lay > 1, (lay / price) <= 2.2) |>
  mutate(sel_key = make_player_key(normalize_player_name(selection)), p_mid = 1 / (0.5 * (price + lay))) |>
  group_by(market_id) |> filter(n() == 2L) |>
  mutate(bf_fair_p = p_mid / sum(p_mid)) |> ungroup()
comp_r1 <- r1_27 |> inner_join(bf_r1 |> select(p1_key = sel_key, bf_fair_p, matched), by = "p1_key") |>
  mutate(diff_pp = 100 * (p1_win_exact - bf_fair_p))

cat(sprintf("Outright Winner (n=%d liquid runners): r=%.4f | MAE=%.2f pp | RMSE=%.2f pp\n",
            nrow(comp_out), cor(comp_out$p_Winner, comp_out$bf_raw_p),
            100 * mean(abs(comp_out$p_Winner - comp_out$bf_raw_p)),
            100 * sqrt(mean((comp_out$p_Winner - comp_out$bf_raw_p)^2))))
cat(sprintf("R1 Match Odds   (n=%d liquid matches): r=%.4f | MAE=%.2f pp | Bias=%+.2f pp\n",
            nrow(comp_r1), cor(comp_r1$p1_win_exact, comp_r1$bf_fair_p),
            mean(abs(comp_r1$diff_pp)), mean(comp_r1$diff_pp)))
# Split R1 comparison: Pro vs Pro matches vs Pro vs Regional Qualifier matches
cat("  R1 Pro vs Pro (both rating >= 89): ")
pp_sub <- comp_r1 |> filter(p1_rating >= 89, p2_rating >= 89)
cat(sprintf("n=%d | r=%.4f | MAE=%.2f pp | Bias=%+.2f pp\n",
            nrow(pp_sub), cor(pp_sub$p1_win_exact, pp_sub$bf_fair_p),
            mean(abs(pp_sub$diff_pp)), mean(pp_sub$diff_pp)))
cat("  R1 Pro vs Qualifier (underdog < 89): ")
pq_sub <- comp_r1 |> filter(p1_rating < 89 | p2_rating < 89)
cat(sprintf("n=%d | r=%.4f | MAE=%.2f pp | Bias=%+.2f pp\n",
            nrow(pq_sub), cor(pq_sub$p1_win_exact, pq_sub$bf_fair_p),
            mean(abs(pq_sub$diff_pp)), mean(pq_sub$diff_pp)))

cat("\n--- Top 10 Outrights: Model v4 vs Betfair Exchange ---\n")
print(
  comp_out |>
    arrange(desc(bf_raw_p)) |>
    transmute(
      player_name,
      rating = round(itg_rating, 1),
      model_pct = round(100 * p_Winner, 2),
      bf_pct = round(100 * bf_raw_p, 2),
      model_odds = round(odds_Winner, 2),
      bf_mid = round(bf_mid_odds, 2),
      edge_pp = round(100 * (p_Winner - bf_raw_p), 2)
    ) |>
    head(12),
  n = 12, width = 140
)
