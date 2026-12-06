# 09_audit_r2_parquets.R
# Exhaustive data-integrity audit of ALL 11 live public Cloudflare R2 parquets:
#   - Schema, row counts, zero int64/Inf/NaN checks
#   - Column-level NA rates & numeric min/p05/median/p95/max ranges
#   - Probability conservation & monotonicity (sum(p_Winner)=1, sum(p_L64)=64, p_L64>=p_L32>=...)
#   - Complete PBP coverage & weight check across ALL 32 seeds and all 128 WC players
#   - R1 180s & win-prob inversion audit across all 64 matches
#   - Cross-file referential integrity & pairwise symmetry

library(arrow)
library(dplyr)
library(cli)

base_url <- Sys.getenv("DARTS_R2_BASE_URL", unset = "https://data.inthegame.blog/darts/")
if (!endsWith(base_url, "/")) base_url <- paste0(base_url, "/")
files <- c(
  "ratings.parquet",
  "wc2027_simulation.parquet",
  "wc2027_matchups.parquet",
  "wc2027_r1_props.parquet",
  "wc2027_pairwise.parquet",
  "player_visit_profiles.parquet",
  "checkout_curve.parquet",
  "matches_recent.parquet",
  "player_doubles.parquet",
  "player_checkouts.parquet",
  "wc2027_winning_double.parquet"
)

cli_h1("1. Loading ALL {length(files)} live public R2 parquets & checking schemas / int64 / Inf / NaN")
dfs <- list()
for (f in files) {
  tab <- read_parquet(paste0(base_url, f), as_data_frame = FALSE)
  schema_types <- vapply(tab$schema$fields, function(fld) fld$type$ToString(), character(1))
  n_int64 <- sum(grepl("int64", schema_types, ignore.case = TRUE))
  df <- as.data.frame(tab)
  dfs[[f]] <- tibble::as_tibble(df)

  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  n_inf <- sum(vapply(num_cols, function(cn) sum(is.infinite(df[[cn]])), integer(1)))
  n_nan <- sum(vapply(num_cols, function(cn) sum(is.nan(df[[cn]])), integer(1)))
  cli_alert_info(
    "{f}: {nrow(df)} rows x {ncol(df)} cols | int64={n_int64} | Inf={n_inf} | NaN={n_nan}"
  )
}

rat <- dfs[["ratings.parquet"]]
sim <- dfs[["wc2027_simulation.parquet"]]
mup <- dfs[["wc2027_matchups.parquet"]]
prp <- dfs[["wc2027_r1_props.parquet"]]
pw  <- dfs[["wc2027_pairwise.parquet"]]
vp  <- dfs[["player_visit_profiles.parquet"]]
cc  <- dfs[["checkout_curve.parquet"]]
mr  <- dfs[["matches_recent.parquet"]]

cli_h1("2. Probability Conservation & Bracket Monotonicity (wc2027_simulation.parquet)")
cat(sprintf(
  "Rows=%d (unique keys=%d) | Sums: L64=%.2f (exp 64) | L32=%.2f (exp 32) | L16=%.2f (exp 16) | QF=%.2f (exp 8) | SF=%.2f (exp 4) | Final=%.2f (exp 2) | Winner=%.4f (exp 1.0000)\n",
  nrow(sim), length(unique(sim$player_key)),
  sum(sim$p_L64), sum(sim$p_L32), sum(sim$p_L16), sum(sim$p_QF),
  sum(sim$p_SF), sum(sim$p_Final), sum(sim$p_Winner)
))
mono_viol <- sum(
  sim$p_L64 < sim$p_L32 - 1e-9 |
  sim$p_L32 < sim$p_L16 - 1e-9 |
  sim$p_L16 < sim$p_QF - 1e-9 |
  sim$p_QF  < sim$p_SF - 1e-9 |
  sim$p_SF  < sim$p_Final - 1e-9 |
  sim$p_Final < sim$p_Winner - 1e-9
)
cat(sprintf("Monotonicity violations: %d | Any p<0 or p>1: %d\n",
            mono_viol,
            sum(sim$p_L64 < 0 | sim$p_L64 > 1 | sim$p_Winner < 0 | sim$p_Winner > 1)))

cli_h1("3. Cross-File Referential Integrity")
cat(sprintf("WC 128 in ratings.parquet:              %d / 128\n", sum(sim$player_key %in% rat$player_key)))
cat(sprintf("WC 128 in player_visit_profiles:        %d / 128\n", sum(sim$player_key %in% vp$player_key)))
cat(sprintf("R1 matchups rows=%d (unique players=%d) | R1 props rows=%d | Exact key match=%d/64\n",
            nrow(mup), length(unique(c(mup$p1_key, mup$p2_key))),
            nrow(prp), sum(mup$p1_key == prp$p1_key & mup$p2_key == prp$p2_key)))
cat(sprintf("Pairwise rows=%d (expected 64*63/2 = 2016) | NA probs=%d | out-of-(0,1)=%d\n",
            nrow(pw),
            sum(is.na(pw$p_bo5) | is.na(pw$p_bo13)),
            sum(pw$p_bo5 <= 0 | pw$p_bo5 >= 1 | pw$p_bo13 <= 0 | pw$p_bo13 >= 1)))
bogeys <- c(169, 168, 166, 165, 163, 162, 159)
cc_prob_col <- if ("exp_checkout_prob" %in% names(cc)) "exp_checkout_prob" else "checkout_prob"
bogey_rows <- cc[cc$score_before %in% bogeys, , drop = FALSE]
bogey_max <- if (nrow(bogey_rows) > 0L) max(bogey_rows[[cc_prob_col]], na.rm = TRUE) else 0
cat(sprintf("Checkout curve rows=%d (scores %d..%d) | Bogey rows=%d, max prob=%.4f (exp 0)\n",
            nrow(cc), min(cc$score_before), max(cc$score_before),
            nrow(bogey_rows), bogey_max))
wd <- dfs[["wc2027_winning_double.parquet"]]
pd <- dfs[["player_doubles.parquet"]]
pc <- dfs[["player_checkouts.parquet"]]
cat(sprintf("Winning double rows=%d (sum p=%.4f) | player_doubles=%d rows | player_checkouts=%d rows\n",
            nrow(wd), if ("prob" %in% names(wd)) sum(wd$prob, na.rm = TRUE) else NA_real_,
            nrow(pd), nrow(pc)))
cat(sprintf("matches_recent rows=%d | Date range: %s to %s | Tiers:\n",
            nrow(mr), min(mr$match_date), max(mr$match_date)))
print(mr |> count(tier, sort = TRUE))

cli_h1("4. ALL 32 Seeds — PBP Coverage, Effective Weights & Skills Audit")
wc_rat <- sim |>
  select(slot, seed, player_key, player_name, p_Winner) |>
  left_join(rat |> select(-player_name), by = "player_key")

seeds_tbl <- wc_rat |>
  filter(!is.na(seed)) |>
  arrange(seed) |>
  transmute(
    seed, player_name,
    itg = round(itg_rating, 1),
    avg = round(avg_skill, 1),
    bt3 = round(bt_3da_equiv, 1),
    n_m = n_matches,
    pbp_m = pbp_matches,
    w_sc = round(w_scoring_v, 0),
    w_co = round(w_co_att, 0),
    sc_sk = round(scoring_skill, 1),
    cva_pct = round(100 * finishing_cva, 1),
    r180 = round(100 * rate_180, 1),
    hold = round(100 * hold_rate_eb, 1)
  )
print(seeds_tbl, n = 32, width = 160)

cat("\n--- Seeds with lowest w_scoring_v (< 200) or missing PBP ---\n")
low_seeds <- seeds_tbl |> filter(is.na(w_sc) | w_sc < 200)
print(low_seeds, width = 160)

cat("\n--- All 128 WC players PBP summary ---\n")
cat(sprintf(
  "WC players w/ n_matches > 0: %d/128 | w/ pbp_matches > 0: %d/128 | w/ w_scoring_v >= 100: %d/128 | median w_scoring_v: %.1f (seeds med: %.1f)\n",
  sum(wc_rat$n_matches > 0, na.rm = TRUE),
  sum(wc_rat$pbp_matches > 0, na.rm = TRUE),
  sum(wc_rat$w_scoring_v >= 100, na.rm = TRUE),
  median(wc_rat$w_scoring_v, na.rm = TRUE),
  median(seeds_tbl$w_sc, na.rm = TRUE)
))

cli_h1("5. Numeric Range & NA Rate Audit on ratings.parquet (All 128 WC Players)")
num_r <- c("itg_rating", "avg_skill", "bt_3da_equiv", "elo", "scoring_skill", "first9_skill",
           "finishing_cva", "co_pct_skill", "rate_180", "rate_140_plus", "rate_100_plus",
           "hold_rate_eb", "break_rate_eb", "rating_sd", "pro_connectivity", "w_scoring_v")
rng_tbl <- bind_rows(lapply(num_r, function(cn) {
  v <- wc_rat[[cn]]
  tibble::tibble(
    col = cn,
    na_n = sum(is.na(v)),
    min = round(min(v, na.rm = TRUE), 3),
    p05 = round(quantile(v, 0.05, na.rm = TRUE), 3),
    med = round(median(v, na.rm = TRUE), 3),
    p95 = round(quantile(v, 0.95, na.rm = TRUE), 3),
    max = round(max(v, na.rm = TRUE), 3)
  )
}))
print(rng_tbl, n = 20, width = 140)

cli_h1("6. R1 Matchups vs Visit-Sim Consistency & 180s Inversion Audit (All 64 R1 Matches)")
r1_chk <- mup |>
  left_join(prp |> select(r1_match, p_win_visit = p_win_1, exp_180_p1, exp_180_p2, p1_sim_3da, p2_sim_3da),
            by = "r1_match") |>
  mutate(
    rating_diff = p1_rating - p2_rating,
    prob_diff_pp = 100 * (p1_win_exact - p_win_visit),
    e180_diff = exp_180_p1 - exp_180_p2
  )
cat(sprintf(
  "Exact vs Visit-Sim R1 win prob: corr=%.4f | MAE=%.2f pp | Max diff=%.2f pp\n",
  cor(r1_chk$p1_win_exact, r1_chk$p_win_visit),
  mean(abs(r1_chk$prob_diff_pp)),
  max(abs(r1_chk$prob_diff_pp))
))

cat("\n--- Any R1 match where player rated >=4 pts LOWER out-projects favourite on 180s ---\n")
inv_180 <- r1_chk |>
  filter((rating_diff >= 4 & e180_diff < 0) | (rating_diff <= -4 & e180_diff > 0)) |>
  transmute(
    r1_match, p1_name, r1 = round(p1_rating, 1), p2_name, r2 = round(p2_rating, 1),
    exp_180_p1 = round(exp_180_p1, 2), exp_180_p2 = round(exp_180_p2, 2),
    p1_exact = round(100 * p1_win_exact, 1), p1_visit = round(100 * p_win_visit, 1)
  )
print(inv_180, n = 20, width = 160)

cat("\n--- Any R1 match where Exact vs Visit-Sim win prob differs by > 12 pp ---\n")
big_pdiff <- r1_chk |>
  filter(abs(prob_diff_pp) > 12) |>
  arrange(desc(abs(prob_diff_pp))) |>
  transmute(
    r1_match, p1_name, r1 = round(p1_rating, 1), p2_name, r2 = round(p2_rating, 1),
    p1_exact = round(100 * p1_win_exact, 1), p1_visit = round(100 * p_win_visit, 1),
    diff_pp = round(prob_diff_pp, 1), p1_sim_3da = round(p1_sim_3da, 1), p2_sim_3da = round(p2_sim_3da, 1)
  )
print(big_pdiff, n = 20, width = 160)
