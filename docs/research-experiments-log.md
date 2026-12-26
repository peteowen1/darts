# Research & Modeling Experiments Log (`darts`)

A structured scientific ledger of every modeling hypothesis tested during **Model v4 -> v6** development, recording out-of-sample (OOS) evidence, sample sizes, and whether each idea was **SHIPPED** or **REJECTED** so future work never re-tests dead ends. Note: rows 1-17 preserve original dev-set notes; see the **2026-12-10 Independent Audit & Strict Walk-Forward Re-Validation** section appended below for leak-free quarterly walk-forward numbers with 95% bootstrap CIs.

---

## Shipped Improvements (Empirically Validated)

| # | Feature / Upgrade | Validation Sample | OOS Result / Effect Size | Verdict |
|---|---|---|---|---|
| 1 | **Matrix-Free Jacobi-PCG Ridge Bradley-Terry** (`compute_darts_bt()`) | `15,001` players / `90,827` matches | `146.9s → 0.89s` (**165× faster**), `1e-9` precision | `SHIPPED` |
| 2 | **Opponent- & Tier-Adjusted 3DA** (`avg_skill` Pass 2) | `90,827` matches | Removes `+1.55` pts / `+10` opp 3DA double-truncation bias ($t = +20.86$) and `+0.50` pts PC floor offset ($t = +4.80$); cuts market-residual $R^2$ from `0.207 → 0.012` | `SHIPPED` |
| 3 | **Two-Horizon Time Decay** (`50%` 30d + `50%` 150d) | `2024–2026` OOS (`n = 1,263`) | Improves calibration & responsiveness over single 180d kernel without overreacting to 1-day noise | `SHIPPED` |
| 4 | **Pure-PDC TV-Stage Temperature (`eta_scale = 0.92`)** | OOS TV Majors + Euro Tour (`n = 1,263`) | Eliminates floor-to-TV sharpness bias; **2026-12-10 strict walk-forward audit (`08g`, 12 quarterly refit folds)** gives Full-Data `2024-2026` LL `0.6088` vs Betfair Close `0.6068` (`n = 1,263`, `dLL = +0.0020`, 95% CI `[-0.0060, +0.0096]`, parity within noise; earlier doc note of `0.606 vs 0.607` was from an unarchived fixed-`.rds` run) | `SHIPPED` |
| 5 | **Match-Level 180s Overdispersion (`sigma_180 = 0.235`) + `1.08x` TV Lift** | `763` Betfair `MOST_180S` (`>=100` visits, `595` bets) | Matches empirical 180s variance (`Var/Mean > 1`) and raises 3-way `MOST_180S` correlation to `r = 0.869`, **but betting ROI is UNPROVEN** (2026-12-10 audit): `+6.4%` uncapped ROI has 95% bootstrap CI `[-11.7%, +26.5%]`, drops to `-3.2%` without top 3 longshot winners, Cap <= `$8` ROI is `-0.7%` (`489` bets), and model 3-way LL trails market (`0.955` vs `0.935`, `dLL = +0.0193`) | `SHIPPED (CALIBRATION ONLY; BETTING UNPROVEN)` |
| 6 | **Within-Tournament Live 3DA Momentum (`0.22 * n/(n+1)`, cap `±2.5`)** | `2,497` TV Major next-round matches + `1,086` Betfair TV Majors | Next-round 3DA $t = +17.52$ ($p = 6.7\times 10^{-65}$); win signal $p = 0.0006$; TV Major Betfair `dLL = -0.0043` (`r = 0.970`, `MAE = 4.03 pp`; note weight `0.22` was tuned on the same `1,086`-match Betfair TV sample, pending 2027 frozen holdout) | `SHIPPED` |
| 7 | **Long-Format Variance Dampening `(3 / first_to_sets)^0.175`** | `205` WC `2024-2026` Betfair lines (`67` `FT4+`) | Aligns `wc_pairwise_matrix()` with `simulate_wc_bracket()`; **2026-12-10 strict walk-forward audit (`08g`, zero WC 2026 tuning)** shows `WC FT4+` LL `0.5370` vs Betfair `0.5383` (`n = 67`, `dLL = -0.0013`, 95% CI `[-0.0458, +0.0355]`, parity within noise; earlier `0.528 vs 0.538` reflected WC 2026 `set_sd` and exponent tuning) | `SHIPPED` |
| 8 | **Live Wikipedia Bracket 3DA Extraction (`|avg=...|`)** | `126` 2026 WC matches | `126/126` live averages parsed cleanly (mean `91.98`), activating within-tournament momentum automatically during WC 2027 | `SHIPPED` |
| 9 | **Skill-Conditioned EB Priors for Sparse PBP** | `15,022` PBP matches (`1.37M` visits) | Eliminates flat-prior bias on low-visit players; R1 Exact-vs-Visit correlation `r = 0.9791` | `SHIPPED` |
| 10 | **Match-to-Match 3DA Volatility (`vol_sd_3da`)** | Split-half PBP reliability | Persistent player trait (`r = 0.374`): separates Metronomes (Noppert `SD = 5.01`) from Bombers (Chisnall `6.82`, Anderson `6.78`) | `SHIPPED` |
| 11 | **Optional `include_elo = FALSE` for Expanding-Window Backtests** | `90,827` matches | Removes redundant pure-R Elo loop from 120-window backtests (5–10× faster with `0.000000` difference in `itg_rating`) | `SHIPPED` |
| 12 | **WC 501 Set-Play Coupled 180s Physics Fix (`wc_sets_mult = 1.0`)** | `768` Betfair `MOST_180S` + `61` live Sportsbet WC 2027 R1 markets | Fixed double-scaling of `wc_sets_mult` in `data-raw/04_fit_validate_and_sim.R`; doubled ALL-768 Close ROI to **`+8.6%`** and improved WC R1 Tie vs Sportsbet (`r: 0.6681 → 0.7263`, `MAE: 1.87 pp → 1.55 pp`, `Bias: +0.02 pp`) | `SHIPPED` |
| 13 | **Reusable Live Within-Tournament 3DA Momentum (`apply_live_tournament_momentum()`)** | `200/200` package tests (`test-live-momentum.R`) | Extracted `0.22 * n/(n+1)` momentum update into shared helper in `R/player_ratings.R` and wired into both `simulate_wc_bracket()` and `predict_match(..., completed_results = ...)` for Euro Tour Sunday L16→Final & live Major pricing | `SHIPPED` |
| 14 | **Rare-Event `rate_180` EB Shrinkage Calibration (`prior_visits_180 = 180`, `140p = 80`, `100p = 50`)** | `24,731` future PBP player-matches + `785` Betfair Closing `MOST_180S` (`2024–2026`) | Replaced under-shrunk `n0 = 25` prior on 4.5%-incidence `rate_180`: slashes future PBP Poisson NLL `1.65673 → 1.65237` (`Δ = −0.00436`), slashes Betfair Closing `MOST_180S` 3-way LL `0.94127 → 0.93867` (`Δ = −0.00260`), improves 50/50 market blend (`0.92737 → 0.92653`), dead-on Tie cal (`0.139 vs 0.140`), lifts `>=3pp` Close ROI `+3.64% → +4.51%` (`+24.5u`) | `SHIPPED` |
| 15 | **Checkout EB Shrinkage Calibration (`prior_attempts_checkout = 60 → 100`)** | `309,253` OOS `2024–2026` PBP checkout attempts | Strict causal sweep across `n0 ∈ {20..500}` found clean concave NLL minimum at `n0 = 100` (`0.656497 → 0.656471` per attempt) | `SHIPPED` |
| 16 | **Calendar-Day Schedule & Stage-Acclimation Context (`adjust_darts_schedule_context()`)** | `1,388` expanding OOS matches (`2023–2026`, zero same-day leakage) | Combining `b2b2_diff` (`rest_days ≤ 2`, negative 4/4 seasons) + `prior_tourn_days_diff` (prior days on same TV stage) cuts standalone Model v7 OOS LL `0.61956 → 0.61854` (`Δ = −0.00102`) | `SHIPPED` |
| 17 | **Exact DP + 11-pt Gauss-Hermite Set-Play Scorelines (`prob_set_scorelines_exact()`, `prob_set_scorelines_integrated()`) + v6.1 Kalman + Causal Live Momentum + Long-Format Dampening** | `267` Betfair Closing Set-Play `CORRECT_SCORE` markets (`204` WC + `63` WGP, `2021–2026`) | Eliminates 4,000-draw MC noise & Laplace `+0.5` tail bias (~100× faster); cuts overall `CORRECT_SCORE` OOS gap vs Betfair Close by **>58%** (`dLL: +0.0195 → +0.0081`; `2024–2026: +0.0207 → +0.0125`), **beats Betfair Close on PDC World Championship** (`n = 204`: `1.7583` vs `1.7673`, **`dLL = −0.0090`**), beats Betfair Open (`−0.0115`), delivers strong `35/65` market blend lift (`1.7088 → 1.6999`, **`−0.0089` LL**), and halves `Cap≤8` ROI drag (`−17.7% → −8.2%`; `2024–2026: −12.0% → −4.7%`). Standalone betting remains **GATED** (see Rejected #9). | `SHIPPED` |

---

## Tested & Rejected Hypotheses (Do Not Re-Add Without New Evidence)

| # | Hypothesis Tested | Evidence / Sample | Why Rejected | Verdict |
|---|---|---|---|---|
| 1 | **Deciding-Leg "Clutch" Factor** | `95,573` PBP legs (`115` pros with `≥16` deciders) | Overall leg win rate persists at `r = 0.809`, but close-leg delta is `r = 0.105` and deciding-leg delta is **`r = 0.063`** (pure noise). Real finishing skill is already captured unconditionally by `finishing_cva` (`r = 0.692`). | `REJECTED` |
| 2 | **Leg-to-Leg In-Match "Hot Hand"** | `95,573` PBP legs (Lags 1-8 within match) | Autocorrelation flat across Lags 1-8 (`r ~ +0.022`); form operates at the *match/tournament* level (`match_form_sd`), not individual leg streaks. | `REJECTED` |
| 3 | **First-9 Average Excess (`b_f9`) on Top of Model v6** | `2024–2026` Betfair OOS (`scratch/05_f9_and_eurotour_momentum_oos.R`) | Collinear with Opp-Adjusted `avg_skill` + `finishing_cva`; zero OOS LogLoss improvement and slight variance inflation. | `REJECTED` |
| 4 | **Linear `scoring_skill` Additive Term in Leg GLM** | `2024–2026` Betfair OOS (`scratch/02_v6_ablation_oos.R`) | Redundant once `avg_skill` + `bt_theta` + `finishing_cva` are in the model; worsened OOS LogLoss. | `REJECTED` |
| 5 | **Standalone Uncapped Longshot Kelly on `CORRECT_SCORE`** | `267` WC/WGP `CORRECT_SCORE` markets (`2021–2026`) | Headline `+203%` at `>2pp` was driven by one `950.0` hit (`Chisnall 5-0 MvG`); Odds-Capped (`≤ 8.0`) ROI is **`−2.3%` (`>2pp`) to `−21.1%` (`>4pp`)**. Use `CORRECT_SCORE` as a blend/fair-odds reference, not a core standalone Kelly market. | `REJECTED` |
| 6 | **Setup-Zone (`171–250`) Double-Leaving Efficiency vs Market** | `1,274` Betfair Closing `MATCH_ODDS` (`1.37M`-visit archive) | Strictly-causal orthogonal X-ray vs Betfair Closing: entry rate `z = +0.28` (`p = 0.78`), bogey avoidance `z = +0.97` (`p = 0.33`), prime-double leave `z = −1.68` (`p = 0.09`). No positive orthogonal signal beyond `avg_skill` + `finishing_cva`. | `REJECTED` |
| 7 | **`140–179`-Conditioned Poisson Prior for `rate_180`** | `24,731` PBP matches + `785` Betfair Closing `MOST_180S` | At matched shrinkage (`n0 = 180`), adding non-overlapping `log(rate_140_179)` to the `avg_skill` prior slightly worsened both PBP Poisson NLL (`1.65242 → 1.65262`) and Betfair Closing LL (`0.93867 → 0.93874`); all genuine gain came from raising `n0` from `25 → 180`. | `REJECTED` |
| 8 | **Player Age Differential (`age_diff`) in Darts `MATCH_ODDS` / `MOST_180S`** | `1,417` Betfair `MATCH_ODDS` + `1,046` `MOST_180S` (`2022–2026`) | Full-sample sign matched Tennis/T20 (`z = −1.40` Close / `−1.56` Open; `MOST_180S z = +0.01`), but strictly expanding OOS walk-forward (`2023–2026`) worsened LL (`+0.00284` vs BF Close, `+0.00252` on Model v7) due to high variance on 20-year age spreads. Do not ship. | `REJECTED` |
| 9 | **Un-Gating Standalone Set-Play `CORRECT_SCORE` via 2D GH (`sigma_match` + `sigma_set`), Hold-Rate `b0` Shifts, or Temperature Scaling** | `267` Betfair Closing Set-Play `CORRECT_SCORE` (`204` WC + `63` WGP, `2021–2026`) | Even after shipping Exact GH DP + v6.1 Kalman + Live Momentum + Long-Format Dampening (Shipped #17, which beats WC Close `dLL = −0.0090`), two structural barriers prevent standalone un-gating: (1) **World Grand Prix (`n = 63`, DIDO)** trails Close by `+0.0635` LL (`t = +3.01, p = 0.0038`), concentrated in **conditional margin given winner (`dLL_cond = +0.0458`, `t = +3.76`)** with a `−0.0470` Open→Close jump (4× WC) and `39.7%` of markets trading `>5 min` past `marketTime` (pre-off bull-off revelation + thin-book late ticks); (2) lowering `sigma_match` (`0.40 → 0.25`) or adding independent `sigma_set` (`0.30–0.45`), shifting `b0` (`0.40–0.60`), or temperature scaling (`0.90–1.05`) never turns `Cap≤8` ROI positive (`−8.2%` to `−29.4%` all; `−4.7%` to `−9.1%` WC/2024–26). Keep Set-Play `CORRECT_SCORE` **GATED** for standalone Kelly; use strictly as a `35/65` fair-odds blend reference (`−0.0089` LL vs Close). | `REJECTED` |
| 10 | **Kalman Variance/Responsiveness Tweaks (`h_exp = 1.0`, `r_stage_mult = 0.60`, `q_match = 0.16`, CUSUM `q_adapt = 2.0`, `pc_off = −0.80`, `kalman_weight = 0.50`, `stage_split_w = 0.90`, combo)** (`exp14a–exp18`, 2026-12-27 Autoresearch) | Pre-2025 TUNE (`n = 699` BF Close + 1-pass seq `2022–2024`) → Locked `2025–2026` Betfair Close (`n = 994`) | Despite directional gains on pre-2025 1-pass sequential 3DA RMSE/LL, **every tweak failed to beat unmodified `0ef45ed` (`LL = 0.588883`, `dMkt = −0.000541`, `1/4K = +5.2%`, `exB = +4.0%`, refreshed `all_matches.parquet`)**: `h_exp=1.0` (`+0.000271`, `p = 0.918`), `r_stage=0.60` (`+0.000894`, `p = 0.977`), `q_match=0.16` (`+0.001072`, `p = 0.970`), `cusumQ2` (`+0.000895`, `p = 0.969`), `ss_w=0.90` (`+0.000326`, `p = 0.798`), `pc_off=−0.80` (`−0.000027`, `p = 0.297` noise), `kw=0.50` (`+0.000055`, `p = 0.557`), combo (`+0.001671`, `p = 0.955`). Current `exp13` defaults sit at a flat optimum. | `REJECTED` |
| 11 | **Orthogonal PBP Residuals (`rate_100_plus`, `rate_140_plus`, `scoring_skill`, `first9_skill`) in Leg GLM / `avg_skill`** (`exp19a–exp20d`, 2026-12-27 Autoresearch) | Pre-2025 `24,190` legs + `2024-Q4` BF Close (`n = 153`) → Locked `2025–2026` Betfair Close (`n = 994`) | `d_r100` (`z = +2.16` on 2024 legs, `t = +3.26` on 2024-Q4 BF Close) collapsed once orthogonal `scoring_skill` (`d_sc`) entered (`t = +0.60` vs `d_sc t = +3.83–5.28`); `d_sc` itself was `cor = −0.873` with `stage_split_eb` on 2024 floor legs (because `+0.80 * stage_split_eb` is baked unconditionally into `avg_skill`). All 7 arms worsened locked OOS vs `0ef45ed`: `r100` (`+0.000039`), `r140` (`+0.000174`), `r100_orth_sc` (`+0.000018`), `d_sc` (`+0.000383`), `d_f9` (`+0.000601`), `sc_in_avg 0.30/0.50` (`+0.000944` / `+0.002910`). | `REJECTED` |

---

## Known Open Findings & Future Research Queue

1. **European Tour Sunday Finals-Day Gap (`n = 163`, `ΔLL = +0.0171`)**:
   `162/163` matched Betfair Euro Tour markets are Sunday `Last 16 → Final` matches where Betfair has already priced Friday/Saturday same-weekend form. `apply_live_tournament_momentum()` is now wired directly into `predict_match(..., completed_results = ...)` (Shipped #13); live Euro Tour Sunday betting scripts just need to pass Fri/Sat DartConnect results in `completed_results`.
2. **Historical WC Outright Futures Calibration**:
   Checked via `data-raw/07c_betfair_historic_outrights.R` (8 Dec 2026): Betfair Basic Plan historic downloads contain `0` Darts `OUTRIGHT_WINNER` or Quarter Winner files (only `305` match-level `SPECIAL` markets). Outright calibration requires either Betfair Pro/Advanced historic data or live forward snapshot archiving starting with WC 2027.
3. **Visit Tempo / Inter-Throw Rhythm & Double-Specific Accuracy Matrix**:
   DartConnect visit logs track exact double attempted / hit (`D20/D16/D8/D10/Bull`); worth testing whether player-specific double-preference mismatch (or visit tempo under TV walk-on pressure) adds orthogonal lift to Checkout / Highest-Checkout props.

---

## 2026-12-10 Independent Audit & Strict Walk-Forward Re-Validation

Following the independent 2026-12-10 review (`D1-D5`), two dedicated reproducible scripts were built/fixed and run on deduplicated match history (`94,681 -> 93,394` matches, `2018-12-13` to `2026-11-29`) with per-match predictions archived locally so every claim can be independently bootstrapped.

### 1. Strict Expanding Walk-Forward OOS Backtest (`data-raw/08g_strict_walkforward_oos.R`)

- **Protocol:** 12 expanding quarterly folds (`2024-Q1` through `2026-Q4`). In every fold `[test_start, test_end)`, the leg GLM (`b0, b_avg, b_bt, b_cva, b_stage`), `eta_scale`, `match_form_sd` (legs), and `match_form_sd_sets` (sets) are refitted strictly on `< test_start` data ONLY (zero future matches, zero Betfair odds, zero post-hoc floors). Test matches are priced with fresh day-before causal ratings (`as_of_date = match_date - 1`, `use_kalman = FALSE`).
- **Saved per-match predictions:** `data-raw/output/strict_wf_match_preds.parquet` (`n = 1,263` Closing; `n = 1,252` valid Opening).
- **Uncertainty:** 2,000 paired bootstrap resamples (seed `20261210`); 2% net Betfair commission; betting edge threshold `> 3pp`.

#### Strict Walk-Forward vs Betfair Closing

| Slice | `n` | Model LL | Betfair Close LL | `dLL` (Mod - Mkt) | 95% Boot CI (`dLL`) | Cap <= `$8` Flat ROI (bets, 95% CI) | Cap <= `$8` 1/4-Kelly ROI (95% CI, Mult) |
|---|---:|---:|---:|---:|---|---|---|
| **All 2024-26** | `1,263` | `0.6088` | `0.6068` | `+0.0020` | `[-0.0060, +0.0096]` | `+3.4%` (`650`, `[-7.3%, +13.7%]`) | `+3.2%` (`[-7.8%, +13.9%]`, `1.163x`) |
| **2024** | `269` | `0.6648` | `0.6711` | `-0.0063` | `[-0.0277, +0.0128]` | `+18.2%` (`145`, `[-3.6%, +40.1%]`) | `+17.4%` (`[-5.1%, +38.7%]`, `1.849x`) |
| **2025** | `620` | `0.5898` | `0.5866` | `+0.0032` | `[-0.0089, +0.0136]` | `+0.2%` (`325`, `[-15.0%, +15.9%]`) | `+0.7%` (`[-16.0%, +17.5%]`, `0.871x`) |
| **2026** | `374` | `0.6001` | `0.5940` | `+0.0061` | `[-0.0067, +0.0189]` | `-2.5%` (`180`, `[-20.3%, +16.3%]`) | `-5.3%` (`[-20.6%, +10.8%]`, `0.722x`) |
| **2025-26 Pooled** | `994` | `0.5937` | `0.5894` | `+0.0043` | `[-0.0043, +0.0123]` | `-0.8%` (`505`, `[-12.2%, +12.0%]`) | `-1.6%` (`[-13.3%, +10.9%]`, `0.629x`) |
| **WC Sets (All)** | `205` | `0.5981` | `0.6074` | `-0.0093` | `[-0.0428, +0.0184]` | `-4.1%` (`106`, `[-28.0%, +23.1%]`) | `+0.7%` (`[-20.6%, +24.4%]`, `0.958x`) |
| **WC Sets (FT4+ / BO7-13)** | `67` | `0.5370` | `0.5383` | `-0.0013` | `[-0.0458, +0.0355]` | `-22.1%` (`32`, `[-55.7%, +13.2%]`) | `-11.4%` (`[-48.3%, +25.8%]`, `0.890x`) |
| **All Set-Play (WC/WGP)** | `267` | `0.6078` | `0.6104` | `-0.0027` | `[-0.0297, +0.0191]` | `-4.9%` (`140`, `[-25.2%, +16.0%]`) | `-3.3%` (`[-22.3%, +16.1%]`, `0.814x`) |
| **Leg-Play (All)** | `996` | `0.6091` | `0.6059` | `+0.0033` | `[-0.0039, +0.0108]` | `+5.7%` (`510`, `[-6.4%, +17.6%]`) | `+5.2%` (`[-7.3%, +17.4%]`, `1.429x`) |
| **European Tour** | `163` | `0.6437` | `0.6281` | `+0.0156` | `[+0.0023, +0.0294]` | `-14.7%` (`82`, `[-36.4%, +8.6%]`) | `-17.4%` (`[-40.3%, +7.8%]`, `0.702x`) |

#### Strict Walk-Forward vs Betfair Opening (`n = 1,252`)

| Slice | `n` | Model LL | Betfair Open LL | `dLL` (Mod - Open) | 95% Boot CI (`dLL`) | Cap <= `$8` Flat ROI (bets, 95% CI) | Cap <= `$8` 1/4-Kelly ROI (95% CI, Mult) |
|---|---:|---:|---:|---:|---|---|---|
| **All 2024-26** | `1,252` | `0.6098` | `0.6092` | `+0.0006` | `[-0.0069, +0.0084]` | `+9.7%` (`632`, `[-0.6%, +20.6%]`) | `+9.9%` (`[-0.2%, +19.8%]`, `3.518x`) |
| **WC Sets (All)** | `202` | `0.6024` | `0.6069` | `-0.0045` | `[-0.0282, +0.0200]` | `+33.3%` (`115`, `[+5.0%, +63.2%]`) | `+16.0%` (`[-5.0%, +37.8%]`, `1.647x`) |
| **Leg-Play (All)** | `989` | `0.6095` | `0.6087` | `+0.0008` | `[-0.0071, +0.0091]` | `+4.9%` (`495`, `[-7.0%, +17.1%]`) | `+8.5%` (`[-2.9%, +20.5%]`, `2.163x`) |

### 2. Fair Apples-to-Apples Kalman Comparison (`data-raw/08f_backtest_kalman_ratings.R`, Fixes D4)

- **Protocol:** Fixed the 28-day stale v6 confound and within-day `match_id` ordering ambiguity. Both v6 (`use_kalman = FALSE`, 30d/150d) and Kalman arms now use strictly identical `as_of_date = match_date - 1` freshness on the deduplicated archive (`94,681 -> 93,394`, removing `1,287` dupes across `match_id`, `(date, pair, score)`, and `(date, pair, tournament)`). Per-match predictions saved to `data-raw/output/kalman_fair_preds.parquet` (`n = 1,263`); 108-config sweep saved to `data-raw/output/kalman_sweep_results.parquet`. Note: `08f` holds `leg_model_final.rds` fixed across arms to isolate the 3DA estimator difference.

| Arm (`n = 1,263`, `as_of_date = d - 1`) | Mod LL | `dLL` vs BF Close (`0.60683`) | 95% Boot CI (vs BF) | `dLL` vs Fresh v6 | 95% Boot CI (vs Fresh v6) | Paired `p` vs v6 | Cap <= `$8` Flat ROI (`>3pp`) |
|---|---:|---:|---|---:|---|---:|---|
| **v6 Fresh (`30d/150d`, `use_kalman = FALSE`)** | `0.60560` | `-0.00123` | `[-0.00897, +0.00595]` | `0.00000` | `[0.00000, 0.00000]` | - | `+10.36%` (`636` bets, `+65.9u`) |
| **Kalman Only (Fresh)** | `0.60538` | `-0.00145` | `[-0.00950, +0.00626]` | `-0.00022` | `[-0.00496, +0.00449]` | `0.9324` | `+4.13%` (`652` bets, `+26.9u`) |
| **Hybrid 50/50 (`eta` blend)** | `0.60447` | `-0.00236` | `[-0.00982, +0.00471]` | `-0.00113` | `[-0.00352, +0.00125]` | `0.3777` | `+4.86%` (`619` bets, `+30.1u`) |
| **Hybrid 50/50 (shipped `avg_skill` blend)** | `0.60450` | `-0.00233` | `[-0.00981, +0.00468]` | `-0.00110` | `[-0.00353, +0.00129]` | `0.4005` | `+4.52%` (`621` bets, `+28.1u`) |

- **Logged hyperparameter sweep (`108` configs: `q_day in {0.005, 0.015, 0.030}`, `q_match in {0.04, 0.08, 0.16}`, `r_obs in {24, 32, 44}`, `w in {0.25, 0.50, 0.75, 1.00}`):** Default `(0.015, 0.08, 32, 0.50)` ranks `16/108`; `92/108` configs beat fresh v6 directionally (best in-sample grid point `-0.00143` vs default `-0.00110`, flat surface), **but the incremental gain over fresh v6 is NOT statistically significant (`p = 0.4005`, CI `[-0.00353, +0.00129]`)**. The earlier `-0.0019` headline was confounded by 28-day staleness on the v6 baseline. Treat Kalman as directional/unproven until graded on the frozen 2027 PDC season holdout.
