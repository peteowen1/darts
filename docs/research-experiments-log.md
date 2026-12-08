# Research & Modeling Experiments Log (`darts`)

A structured scientific ledger of every modeling hypothesis tested during **Model v4 → v6** development — recording exact strictly out-of-sample (OOS) evidence, sample sizes, and whether each idea was **SHIPPED** or **REJECTED** so future work never re-tests dead ends.

---

## Shipped Improvements (Empirically Validated)

| # | Feature / Upgrade | Validation Sample | OOS Result / Effect Size | Verdict |
|---|---|---|---|---|
| 1 | **Matrix-Free Jacobi-PCG Ridge Bradley-Terry** (`compute_darts_bt()`) | `15,001` players / `90,827` matches | `146.9s → 0.89s` (**165× faster**), `1e-9` precision | `SHIPPED` |
| 2 | **Opponent- & Tier-Adjusted 3DA** (`avg_skill` Pass 2) | `90,827` matches | Removes `+1.55` pts / `+10` opp 3DA double-truncation bias ($t = +20.86$) and `+0.50` pts PC floor offset ($t = +4.80$); cuts market-residual $R^2$ from `0.207 → 0.012` | `SHIPPED` |
| 3 | **Two-Horizon Time Decay** (`50%` 30d + `50%` 150d) | `2024–2026` OOS (`n = 1,263`) | Improves calibration & responsiveness over single 180d kernel without overreacting to 1-day noise | `SHIPPED` |
| 4 | **Pure-PDC TV-Stage Temperature (`eta_scale = 0.92`)** | OOS TV Majors + Euro Tour | Eliminates floor-to-TV sharpness bias; brings Full-Data `2024–2026` LL to `0.606` vs Betfair `0.607` (`ΔLL = −0.0003`) | `SHIPPED` |
| 5 | **Match-Level 180s Overdispersion (`sigma_180 = 0.235`) + `1.08×` TV Lift** | `763` Betfair `MOST_180S` (`≥100` visits) | Matches empirical 180s variance (`Var/Mean > 1`), raises 3-way `MOST_180S` correlation to `r = 0.869`, `+6.4%` uncapped ROI | `SHIPPED` |
| 6 | **Within-Tournament Live 3DA Momentum (`0.22 * n/(n+1)`, cap `±2.5`)** | `2,497` TV Major next-round matches + `1,086` Betfair TV Majors | Next-round 3DA $t = +17.52$ ($p = 6.7\times 10^{-65}$); win signal $p = 0.0006$; TV Major Betfair **`ΔLL = −0.0043`** (`r = 0.970`, `MAE = 4.03 pp`) | `SHIPPED` |
| 7 | **Long-Format Variance Dampening `(3 / first_to_sets)^0.175`** | `205` WC `2024–2026` Betfair lines (`67` `FT4+`) | Improves `BO7–BO13` LL `0.530 → 0.528` (vs Betfair `0.538`); aligns `wc_pairwise_matrix()` with `simulate_wc_bracket()` | `SHIPPED` |
| 8 | **Live Wikipedia Bracket 3DA Extraction (`|avg=...|`)** | `126` 2026 WC matches | `126/126` live averages parsed cleanly (mean `91.98`), activating within-tournament momentum automatically during WC 2027 | `SHIPPED` |
| 9 | **Skill-Conditioned EB Priors for Sparse PBP** | `15,022` PBP matches (`1.37M` visits) | Eliminates flat-prior bias on low-visit players; R1 Exact-vs-Visit correlation `r = 0.9791` | `SHIPPED` |
| 10 | **Match-to-Match 3DA Volatility (`vol_sd_3da`)** | Split-half PBP reliability | Persistent player trait (`r = 0.374`): separates Metronomes (Noppert `SD = 5.01`) from Bombers (Chisnall `6.82`, Anderson `6.78`) | `SHIPPED` |
| 11 | **Optional `include_elo = FALSE` for Expanding-Window Backtests** | `90,827` matches | Removes redundant pure-R Elo loop from 120-window backtests (5–10× faster with `0.000000` difference in `itg_rating`) | `SHIPPED` |
| 12 | **WC 501 Set-Play Coupled 180s Physics Fix (`wc_sets_mult = 1.0`)** | `768` Betfair `MOST_180S` + `61` live Sportsbet WC 2027 R1 markets | Fixed double-scaling of `wc_sets_mult` in `data-raw/04_fit_validate_and_sim.R`; doubled ALL-768 Close ROI to **`+8.6%`** and improved WC R1 Tie vs Sportsbet (`r: 0.6681 → 0.7263`, `MAE: 1.87 pp → 1.55 pp`, `Bias: +0.02 pp`) | `SHIPPED` |
| 13 | **Reusable Live Within-Tournament 3DA Momentum (`apply_live_tournament_momentum()`)** | `200/200` package tests (`test-live-momentum.R`) | Extracted `0.22 * n/(n+1)` momentum update into shared helper in `R/player_ratings.R` and wired into both `simulate_wc_bracket()` and `predict_match(..., completed_results = ...)` for Euro Tour Sunday L16→Final & live Major pricing | `SHIPPED` |
| 14 | **Rare-Event `rate_180` EB Shrinkage Calibration (`prior_visits_180 = 180`, `140p = 80`, `100p = 50`)** | `24,731` future PBP player-matches + `785` Betfair Closing `MOST_180S` (`2024–2026`) | Replaced under-shrunk `n0 = 25` prior on 4.5%-incidence `rate_180`: slashes future PBP Poisson NLL `1.65673 → 1.65237` (`Δ = −0.00436`), slashes Betfair Closing `MOST_180S` 3-way LL `0.94127 → 0.93867` (`Δ = −0.00260`), improves 50/50 market blend (`0.92737 → 0.92653`), dead-on Tie cal (`0.139 vs 0.140`), lifts `>=3pp` Close ROI `+3.64% → +4.51%` (`+24.5u`) | `SHIPPED` |
| 15 | **Checkout EB Shrinkage Calibration (`prior_attempts_checkout = 60 → 100`)** | `309,253` OOS `2024–2026` PBP checkout attempts | Strict causal sweep across `n0 ∈ {20..500}` found clean concave NLL minimum at `n0 = 100` (`0.656497 → 0.656471` per attempt) | `SHIPPED` |
| 16 | **Calendar-Day Schedule & Stage-Acclimation Context (`adjust_darts_schedule_context()`)** | `1,388` expanding OOS matches (`2023–2026`, zero same-day leakage) | Combining `b2b2_diff` (`rest_days ≤ 2`, negative 4/4 seasons) + `prior_tourn_days_diff` (prior days on same TV stage) cuts standalone Model v7 OOS LL `0.61956 → 0.61854` (`Δ = −0.00102`) | `SHIPPED` |

---

## Tested & Rejected Hypotheses (Do Not Re-Add Without New Evidence)

| # | Hypothesis Tested | Evidence / Sample | Why Rejected | Verdict |
|---|---|---|---|---|
| 1 | **Deciding-Leg "Clutch" Factor** | `95,573` PBP legs (`115` pros with `≥16` deciders) | Overall leg win rate persists at `r = 0.809`, but close-leg delta is `r = 0.105` and deciding-leg delta is **`r = 0.063`** (pure noise). Real finishing skill is already captured unconditionally by `finishing_cva` (`r = 0.692`). | `REJECTED` |
| 2 | **Leg-to-Leg In-Match "Hot Hand"** | `95,573` PBP legs (Lags 1–8 within match) | Autocorrelation flat across Lags 1–8 (`r ≈ +0.022`) — form operates at the *match/tournament* level (`match_form_sd`), not individual leg streaks. | `REJECTED` |
| 3 | **First-9 Average Excess (`b_f9`) on Top of Model v6** | `2024–2026` Betfair OOS (`scratch/05_f9_and_eurotour_momentum_oos.R`) | Collinear with Opp-Adjusted `avg_skill` + `finishing_cva`; zero OOS LogLoss improvement and slight variance inflation. | `REJECTED` |
| 4 | **Linear `scoring_skill` Additive Term in Leg GLM** | `2024–2026` Betfair OOS (`scratch/02_v6_ablation_oos.R`) | Redundant once `avg_skill` + `bt_theta` + `finishing_cva` are in the model; worsened OOS LogLoss. | `REJECTED` |
| 5 | **Standalone Uncapped Longshot Kelly on `CORRECT_SCORE`** | `267` WC/WGP `CORRECT_SCORE` markets (`2021–2026`) | Headline `+203%` at `>2pp` was driven by one `950.0` hit (`Chisnall 5-0 MvG`); Odds-Capped (`≤ 8.0`) ROI is **`−2.3%` (`>2pp`) to `−21.1%` (`>4pp`)**. Use `CORRECT_SCORE` as a blend/fair-odds reference, not a core standalone Kelly market. | `REJECTED` |
| 6 | **Setup-Zone (`171–250`) Double-Leaving Efficiency vs Market** | `1,274` Betfair Closing `MATCH_ODDS` (`1.37M`-visit archive) | Strictly-causal orthogonal X-ray vs Betfair Closing: entry rate `z = +0.28` (`p = 0.78`), bogey avoidance `z = +0.97` (`p = 0.33`), prime-double leave `z = −1.68` (`p = 0.09`). No positive orthogonal signal beyond `avg_skill` + `finishing_cva`. | `REJECTED` |
| 7 | **`140–179`-Conditioned Poisson Prior for `rate_180`** | `24,731` PBP matches + `785` Betfair Closing `MOST_180S` | At matched shrinkage (`n0 = 180`), adding non-overlapping `log(rate_140_179)` to the `avg_skill` prior slightly worsened both PBP Poisson NLL (`1.65242 → 1.65262`) and Betfair Closing LL (`0.93867 → 0.93874`); all genuine gain came from raising `n0` from `25 → 180`. | `REJECTED` |
| 8 | **Player Age Differential (`age_diff`) in Darts `MATCH_ODDS` / `MOST_180S`** | `1,417` Betfair `MATCH_ODDS` + `1,046` `MOST_180S` (`2022–2026`) | Full-sample sign matched Tennis/T20 (`z = −1.40` Close / `−1.56` Open; `MOST_180S z = +0.01`), but strictly expanding OOS walk-forward (`2023–2026`) worsened LL (`+0.00284` vs BF Close, `+0.00252` on Model v7) due to high variance on 20-year age spreads. Do not ship. | `REJECTED` |

---

## Known Open Findings & Future Research Queue

1. **European Tour Sunday Finals-Day Gap (`n = 163`, `ΔLL = +0.0171`)**:
   `162/163` matched Betfair Euro Tour markets are Sunday `Last 16 → Final` matches where Betfair has already priced Friday/Saturday same-weekend form. `apply_live_tournament_momentum()` is now wired directly into `predict_match(..., completed_results = ...)` (Shipped #13); live Euro Tour Sunday betting scripts just need to pass Fri/Sat DartConnect results in `completed_results`.
2. **Historical WC Outright Futures Calibration**:
   Checked via `data-raw/07c_betfair_historic_outrights.R` (8 Dec 2026): Betfair Basic Plan historic downloads contain `0` Darts `OUTRIGHT_WINNER` or Quarter Winner files (only `305` match-level `SPECIAL` markets). Outright calibration requires either Betfair Pro/Advanced historic data or live forward snapshot archiving starting with WC 2027.
3. **Visit Tempo / Inter-Throw Rhythm & Double-Specific Accuracy Matrix**:
   DartConnect visit logs track exact double attempted / hit (`D20/D16/D8/D10/Bull`); worth testing whether player-specific double-preference mismatch (or visit tempo under TV walk-on pressure) adds orthogonal lift to Checkout / Highest-Checkout props.
