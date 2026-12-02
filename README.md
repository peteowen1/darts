# darts

R package for professional PDC darts analytics, visit-by-visit play-by-play physics (**1.37M visits** across **15,022 PBP matches** and **90,827 unified matches**), multi-dimensional **Model v6** player ratings, exact dynamic programming & Monte Carlo match/tournament simulation, and automated Cloudflare R2 publishing for **[In The Game (ITG)](https://inthegame.blog/)**.

---

## Model v6 Headline Benchmarks (Strictly Out-of-Sample, Zero Leakage)

| Benchmark | Sample | Model v6 | Market / Baseline | Notes |
|---|---:|---:|---:|---|
| **2026 WC Retrospective** (as-of Dec 10, 2025) | `126` matches | **73.0% acc \| 0.5568 LL** | — | Brier `0.1899` |
| **2026 Holdout ALL Matches** (50/50 balanced) | `26,714` matches | **66.6% acc \| 0.6118 LL** | — | Brier `0.2122` |
| **Exchange Closing Lines (`2024–2026` Full Data)** | `1,263` matches | **0.606 LL \| r = 0.967** | `0.607 LL` | `ΔLL = −0.0003`; with live momentum `−0.0043` on TV Majors |
| **World Championship Tier (`2024–2026`)** | `205` matches | **0.592 LL** | `0.609 LL` | **`ΔLL = −0.0167`**; `FT4+` `0.528` vs `0.538` |
| **Visit-by-Visit `MOST_180S` (3-way, ≥100 visits)** | `763` matches | **r = 0.869** | — | `sigma_180 = 0.235` + `1.08×` TV 180 lift |
| **Exact Set-Play `CORRECT_SCORE`** | `267` matches | **r = 0.887** | — | Total Sets RMSE `0.838` beats closing line (`0.844`) |

---

## Architecture

1. **Data Acquisition (`R/scrape_*.R`, `R/live_wc.R`)**
   - **DartConnect TV & Recap**: Full match archive + turn-by-turn 501 visit & leg play-by-play (`1,367,245` visits).
   - **Mastercaller**: Televised PDC Majors, European Tour, and World Series of Darts back to 2019.
   - **PDC API, DartsRankings & Wikipedia**: Order of Merit, 128-player WC bracket draw, and live completed match locking **with live match 3DAs** (`wc_fetch_live_results()`).

2. **Play-by-Play Physics (`R/pbp_metrics.R`, `R/player_dna.R`)**
   - `fit_checkout_curve()` — Empirical Bayes 1-visit checkout completion probability for every finishable score `2..170`.
   - `compute_match_pbp_metrics()` — Decomposes players into **Scoring**, **First-9**, **Finishing (Checkout Value Added / CVA)**, **180 / 140+ / 100+ rates**, and **Hold / Break rates**.
   - `compute_setup_metrics()`, `classify_player_archetypes()`, `find_player_comps()` — `171–250` setup-zone double-leaving & bogey-avoidance analytics, player style archetypes, and nearest-neighbor statistical comps.

3. **Model v6 Ratings & Core Leg Model (`R/player_ratings.R`, `R/leg_model.R`)**
   - **Matrix-Free PCG Ridge Bradley-Terry** (`compute_darts_bt()`): Solves 15,000+ players in `0.89s` (`165×` faster than sparse LU).
   - **Opponent- & Tier-Adjusted 3DA** (`avg_skill`): Two-horizon decay (`50%` 30-day fast + `50%` 150-day structural) removing double-truncation bias (`+1.55` pts per `+10` opp 3DA) and Players Championship floor offset (`+0.50` pts), plus EB volatility (`vol_sd_3da`) and posterior `rating_sd`.
   - **Core Leg-Hold GLM** (`fit_leg_model()`): `b0 = 0.504` (`62.3%` hold rate), TV-calibrated `eta_scale = 0.92`.

4. **Exact DP, Live In-Play & Multi-Tournament Simulators (`R/simulate_match.R`, `R/simulate_tournament.R`, `R/simulate_tour.R`, `R/simulate_visits.R`)**
   - `prob_match_integrated()` — Exact alternating-throw leg/set DP (including 5–5 sudden-death tiebreak) integrated over match-day form (`set_sd = 0.40`, `leg_sd = 0.25`) + epistemic `rating_sd` via 7-point Gauss-Hermite quadrature.
   - `prob_match_live_state()` — Exact mid-set / mid-match live win probability with live Bayesian 3DA form updating.
   - `simulate_wc_bracket()` — Vectorized 50,000-sim 128-player WC simulator with live match locking, within-tournament 3DA momentum (`0.22 * n/(n+1)`), long-match variance dampening `(3/S)^0.175`, draw difficulty, and R1 title leverage.
   - `simulate_knockout_bracket()` & `simulate_premier_league()` — Generalized year-round PDC Major & Premier League simulators.
   - `sim_match_visits()` & `sim_legs_visits()` — Visit-by-visit 501 simulator (including **Double-In** World Grand Prix mode!) powering **Most 180s**, **Total/Player 180s O/U**, **Highest Checkout O/U**, **Set Handicaps**, **Correct Score**, **170 Checkout**, and **9-Darter** forecasts.

5. **Visuals, ITG Export & Documentation (`R/preview_card.R`, `R/export_itg.R`, `docs/`)**
   - `generate_match_preview_svg()` — Publication-ready dark-slate "Tale of the Tape" SVG match preview cards.
   - `export_itg_parquets()` — Exports 8 browser-safe (`hyparquet`-verified, zero `int64`/`NaN`/`Inf`) parquets to Cloudflare R2 (`data.inthegame.blog/darts/`).

---

## Documentation & Registries

- **[Model v6 Technical Whitepaper](docs/model-v6-explainer.md)** — Full 5-stage methodology, equations, and format variance physics.
- **[Research Experiments Log](docs/research-experiments-log.md)** — Kept vs. rejected modeling hypotheses with exact OOS ΔLL and p-values.
- **[R2 Parquet Schema Reference](docs/r2-schema-reference.md)** — Authoritative data contract for all 8 public R2 parquets.
- **[ITG Editorial & Blog Ideas Registry](docs/blog-ideas-registry.md)** — 15+ data-backed darts story cards ready for `inthegame.blog`.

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
