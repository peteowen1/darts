# darts

R package for professional darts analytics, visit-by-visit play-by-play metrics,
multi-dimensional player ratings, exact & Monte Carlo match probabilities, and
PDC World Darts Championship simulation for **In The Game (ITG)**.

## Architecture

1. **Data Acquisition (`R/scrape_*.R`)**
   - **DartConnect TV & Recap** (`dc_archive_events()`, `dc_event_matches()`, `dc_match_pbp()`, `dc_fetch_pbp_batch()`): PDC ProTour (Players Championships), Challenge Tour, Development Tour, Women's Series, World Championship Qualifiers, and international tours — down to **every 3-dart visit and leg**.
   - **Mastercaller** (`mc_tournament_results()`): Televised PDC Majors (World Championship, Premier League, World Matchplay, Grand Prix, Grand Slam, UK Open, Players Championship Finals, European Championship, Masters, World Series Finals) with match scores and 3-dart averages.
   - **Official PDC API, DartsRankings & Wikipedia** (`pdc_fetch_participants()`, `dr_order_of_merit()`, `wc_fetch_draw()`): Player profiles, live Order of Merit, and official 128-player World Championship draw brackets.
   - **Market Benchmarking** (`oddsdata`): Live Betfair Exchange R1 match odds and Outright Winner markets.

2. **Play-by-Play Metrics (`R/pbp_metrics.R`)**
   - `fit_checkout_curve()` — Empirical Bayes baseline checkout completion probability for every finishable score (`2..170`, excluding bogeys).
   - `compute_match_pbp_metrics()` — Decomposes player performance into **Scoring** (First-9, >170 scoring 3DA, 180 / 140+ / 100+ rates, visit SD), **Finishing** (Checkout %, **Checkout Value Added / CVA** vs expected, checkout darts), and **Leg Mechanics** (Hold rate, Break rate, 12-darter & 15-darter rates).

3. **Player Skill & Rating Models (`R/player_ratings.R`)**
   - `compute_darts_elo()` — Chronological leg/set-share-aware dynamic Elo with tour-tier initialization and stage weights.
   - `estimate_player_ratings()` — Time-decayed Empirical Bayes latent skills (`avg_skill`, `scoring_skill`, `finishing_cva`, `stage_delta`, `elo`) combined into a single interpretable **`itg_rating`** (3DA-equivalent scale) and posterior **`rating_sd`**.
   - `fit_leg_model()` & `predict_leg_probs()` — Logistic leg-outcome model calibrated strictly out-of-sample on historical leg PBP (`p_hold_1`, `p_hold_2`, `p_bull_1`).

4. **Match & Tournament Simulation (`R/simulate_match.R`, `R/simulate_tournament.R`)**
   - `prob_set_exact()`, `prob_match_legs_exact()`, `prob_match_sets_exact()` — Machine-precision dynamic programming for alternating-throw legs, sets, bull-off advantage, and PDC deciding-set win-by-2 tie-break rules (sudden death at 5-5).
   - `sim_match_sets_vec()` & `simulate_wc_bracket()` — Vectorized 50,000+ Monte Carlo 128-player World Championship simulator with posterior skill uncertainty and live-state locking for completed matches.

5. **ITG Export (`R/export_itg.R`)**
   - `export_itg_parquets()` — Exports Cloudflare R2 / `hyparquet`-safe parquet files (`ratings.parquet`, `wc2027_simulation.parquet`, `wc2027_matchups.parquet`, `matches_recent.parquet`).

## Quick Start

```r
library(darts)

# Predict any matchup (e.g., Best of 7 sets)
predict_match("Luke Littler", "Luke Humphries", ratings, format = "sets", first_to = 4L, model = leg_model)

# Run 50,000 World Championship simulations
sim <- simulate_wc_bracket(draw, ratings, model = leg_model, n_sims = 50000L)
```
