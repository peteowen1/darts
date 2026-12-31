# darts <img src="man/figures/logo.png" align="right" height="139" alt="oche hex logo" />

R package for professional PDC darts analytics, visit-by-visit play-by-play physics (**1.37M visits** across **15,022 PBP matches** and **93,394 deduplicated unified matches**), multi-dimensional **Model v6** player ratings, exact dynamic programming and Monte Carlo match/tournament simulation, and automated Cloudflare R2 publishing for **[In The Game (ITG)](https://inthegame.blog/)**.

---

## Model v6 Headline Benchmarks (Strict Walk-Forward Refit, Zero Market Inputs)

All `2024-2026` exchange comparisons below come from `data-raw/08g_strict_walkforward_oos.R`: 12 expanding quarterly folds (`2024-Q1` to `2026-Q4`) where the leg GLM, `eta_scale`, and leg/set form SDs are refitted strictly on `< test_start` data only (zero future matches, zero Betfair odds), scored with fresh day-before (`as_of_date = d - 1`) ratings, and paired-bootstrapped with `2,000` resamples. Per-match predictions are archived locally to `data-raw/output/strict_wf_match_preds.parquet`. The untouched frozen holdout is the **2027 PDC season (post-2026-12-10)**.

| Benchmark | Sample (`n`) | Model v6 | Market / Baseline | Gap & 95% Bootstrap CI |
|---|---:|---:|---:|---|
| **Betfair Closing (`2024-2026` Strict WF)** | `1,263` matches | **0.6088 LL \| r = 0.968** | `0.6068 LL` | `dLL = +0.0020` `[-0.0060, +0.0096]` (market parity within noise); Cap <= `$8` Flat ROI `+3.4%` (`650` bets, `[-7.3%, +13.7%]`); 1/4-Kelly `+3.2%` (`[-7.8%, +13.9%]`) |
| **Betfair Opening (`2024-2026` Strict WF)** | `1,252` matches | **0.6098 LL** | `0.6092 LL` | `dLL = +0.0006` `[-0.0069, +0.0084]`; Cap <= `$8` Flat ROI `+9.7%` (`632` bets, `[-0.6%, +20.6%]`); 1/4-Kelly `+9.9%` (`[-0.2%, +19.8%]`) |
| **By Year vs Close: `2024` / `2025` / `2026`** | `269` / `620` / `374` | `0.6648` / `0.5898` / `0.6001` | `0.6711` / `0.5866` / `0.5940` | `2024`: `-0.0063` `[-0.0277, +0.0128]`; `2025`: `+0.0032` `[-0.0089, +0.0136]`; `2026`: `+0.0061` `[-0.0067, +0.0189]` |
| **World Championship Sets (`2024-2026` Strict WF)** | `205` matches (`67` `FT4+`) | **0.5981 LL** (`0.5370` `FT4+`) | `0.6074 LL` (`0.5383` `FT4+`) | All WC: `dLL = -0.0093` `[-0.0428, +0.0184]`; `FT4+`: `dLL = -0.0013` `[-0.0458, +0.0355]` (parity within noise) |
| **Leg-Play (`2024-2026` Strict WF)** | `996` matches | **0.6091 LL** | `0.6059 LL` | `dLL = +0.0033` `[-0.0039, +0.0108]`; Cap <= `$8` Flat ROI `+5.7%` (`510` bets, `[-6.4%, +17.6%]`) |
| **Visit-by-Visit `MOST_180S` (3-way, >=100 visits)** | `763` markets (`595` bets) | `0.955 LL` (`r = 0.869`) | `0.935 LL` | **Unproven**: `dLL = +0.0193` (worse than market); `+6.4%` uncapped ROI has 95% CI `[-11.7%, +26.5%]` and Cap <= `$8` ROI `-0.7%` (`489` bets) |
| **Exact Set-Play `CORRECT_SCORE` (Gated)** | `267` markets (`204` WC) | `1.7583 LL` (WC) | `1.7673 LL` (WC) | **Gated standalone**: WC `dLL = -0.0090` (`n = 204`); Cap <= `$8` ROI `-8.2%` overall (`-12.5%` in earlier MC run, CI `[-27%, +61%]`); blend/reference only |

**Bottom line:** As a strictly market-free ratings and simulation model, Model v6 achieves near-parity with Betfair Exchange pre-off closing lines (`r = 0.968`, `dLL = +0.0020`, 95% CI `[-0.0060, +0.0096]`, `n = 1,263`) and opening lines (`dLL = +0.0006`, 95% CI `[-0.0069, +0.0084]`, `n = 1,252`). Neither `MATCH_ODDS` nor `MOST_180S` has a statistically proven standalone betting edge over closing prices; genuine edge testing starts on the frozen **2027 PDC season** forward archive.

---

## Architecture

1. **Data Acquisition (`R/scrape_*.R`, `R/live_wc.R`)**
   - **DartConnect TV & Recap**: Full match archive + turn-by-turn 501 visit & leg play-by-play (`1,367,245` visits).
   - **Mastercaller**: Televised PDC Majors, European Tour, and World Series of Darts back to 2019.
   - **PDC API, DartsRankings & Wikipedia**: Order of Merit, 128-player WC bracket draw, and live completed match locking **with live match 3DAs** (`wc_fetch_live_results()`).

2. **Play-by-Play Physics (`R/pbp_metrics.R`, `R/player_dna.R`)**
   - `fit_checkout_curve()`: Empirical Bayes 1-visit checkout completion probability for every finishable score `2..170`.
   - `compute_match_pbp_metrics()`: Decomposes players into **Scoring**, **First-9**, **Finishing (Checkout Value Added / CVA)**, **180 / 140+ / 100+ rates**, and **Hold / Break rates**.
   - `compute_setup_metrics()`, `classify_player_archetypes()`, `find_player_comps()`: `171-250` setup-zone double-leaving & bogey-avoidance analytics, player style archetypes, and nearest-neighbor statistical comps.

3. **Model v6 Ratings & Core Leg Model (`R/player_ratings.R`)**
   - **Matrix-Free PCG Ridge Bradley-Terry** (`compute_darts_bt()`): Solves 15,000+ players in `0.89s` (`165x` faster than sparse LU).
   - **Opponent- & Tier-Adjusted 3DA** (`avg_skill`): Two-horizon decay (`50%` 30-day fast + `50%` 150-day structural) removing double-truncation bias (`+1.55` pts per `+10` opp 3DA) and Players Championship floor offset (`+0.50` pts), plus EB volatility (`vol_sd_3da`), optional Online Adaptive Kalman blend (`compute_kalman_3da()`), and posterior `rating_sd`.
   - **Core Leg-Hold GLM** (`fit_leg_model()`): Fitted strictly causally on pre-match PBP legs (`b0 ~ 0.51`, ~`62.5%` hold rate).

4. **Exact DP, Live In-Play & Multi-Tournament Simulators (`R/simulate_match.R`, `R/simulate_tournament.R`, `R/simulate_tour.R`, `R/simulate_visits.R`)**
   - `prob_match_integrated()`: Exact alternating-throw leg/set DP (including 5-5 sudden-death tiebreak) integrated over match-day form + epistemic `rating_sd` via 7-point Gauss-Hermite quadrature.
   - `prob_match_live_state()`: Exact mid-set / mid-match live win probability with live Bayesian 3DA form updating.
   - `simulate_wc_bracket()`: Vectorized 50,000-sim 128-player WC simulator with live match locking, within-tournament 3DA momentum (`0.22 * n/(n+1)`), long-match variance dampening `(3/S)^0.175`, draw difficulty, and R1 title leverage.
   - `simulate_knockout_bracket()` & `simulate_premier_league()`: Generalized year-round PDC Major & Premier League simulators.
   - `sim_match_visits()` & `sim_legs_visits()`: Visit-by-visit 501 simulator (including **Double-In** World Grand Prix mode) powering **Most 180s**, **Total/Player 180s O/U**, **Highest Checkout O/U**, **Set Handicaps**, **Correct Score**, **170 Checkout**, and **9-Darter** forecasts.

5. **Visuals, ITG Export & Documentation (`R/preview_card.R`, `R/export_itg.R`, `docs/`)**
   - `generate_match_preview_svg()`: Publication-ready dark-slate "Tale of the Tape" SVG match preview cards.
   - `export_itg_parquets()`: Exports browser-safe (`hyparquet`-verified, zero `int64`/`NaN`/`Inf`) parquets to Cloudflare R2 (`data.inthegame.blog/darts/`).

---

## Documentation & Registries

- **[Model v6 Technical Whitepaper](docs/model-v6-explainer.md)**: Full 5-stage methodology, equations, and format variance physics.
- **[Research Experiments Log](docs/research-experiments-log.md)**: Kept vs. rejected modeling hypotheses with exact OOS dLL, sample sizes, and bootstrap CIs.
- **[Decisions Log](docs/DECISIONS.md)**: Key architectural, benchmarking, and holdout decisions.
- **[Next Steps](docs/NEXT-STEPS.md)**: Prioritized research and forward-validation roadmap.
- **[R2 Parquet Schema Reference](docs/r2-schema-reference.md)**: Authoritative data contract for all public R2 parquets.
- **[ITG Editorial & Blog Ideas Registry](docs/blog-ideas-registry.md)**: 15+ data-backed darts story cards ready for `inthegame.blog`.

---

## Quick Start

```r
library(darts)

# Exact Bo7 Set-Play prediction integrated over form & rating uncertainty
predict_match("Luke Littler", "Luke Humphries", ratings, format = "sets", first_to = 4L, model = leg_model)

# Live mid-match win probability (Sets 2-1, Legs 1-2, P1 throwing next, live 3DA 104 vs 98)
prob_match_live_state(
  eta_skill = 0.14, b0 = 0.504, match_form_sd = 0.38,
  format = "sets", first_to = 4L,
  sets_1 = 2L, sets_2 = 1L, legs_1 = 1L, legs_2 = 2L,
  p1_throws_next_leg = TRUE, p1_started_current_set = TRUE,
  live_avg_diff = 6.0, pre_avg_diff = 1.5, legs_completed = 14L
)

# 50,000-sim PDC World Championship with live results + momentum
sim <- simulate_wc_bracket(draw, ratings, model = leg_model, completed_results = live_res, n_sims = 50000L)

# Publication-ready Tale-of-the-Tape SVG preview card
generate_match_preview_svg("James Wade", "Beau Greaves", ratings, vm, leg_model, file = "wade_vs_greaves.svg")
```
