# Next Steps & Roadmap (`darts`)

Prioritized engineering and research roadmap following the 2026-12-10 independent audit and strict walk-forward re-validation.

## P0: Frozen Holdout & Forward Grading (2027 PDC Season)

1. **Grade the frozen `2027 PDC season (post-2026-12-10)` forward archive without peeking or retuning:**
   - Continue archiving timestamped pre-off Betfair snapshots (`data-raw/cache/wc2027_odds_history.parquet` and subsequent 2027 PDC TV Majors / Euro Tour events) alongside stamped pre-off model predictions.
   - Grade Closing Line Value (CLV), pre-off LL vs Betfair Close and Open, and Cap <= `$8` Flat & 1/4-Kelly ROI with 2,000-resample paired bootstrap 95% CIs once a meaningful 2027 sample (`n >= 200` matches) accumulates.
   - Do **not** tune `eta_scale`, `match_form_sd`, `kalman_weight`, or `live_momentum` weights on 2027 matches.

2. **Resolve `use_kalman` default on the 2027 holdout:**
   - **Wave 5 (`D-15`) shipped:** enforced `use_kalman = TRUE` (clean Kalman `avg_skill`) in `08g_strict_walkforward_oos.R` and `04_fit_validate_and_sim.R` alongside causal non-zero form-SD floors (`msd_legs >= 0.20`, `msd_sets >= 0.30` in `fit_leg_model()` / `predict_match()`), flipping locked Holdout (`>= 2025-07-01`, `n = 718`) ALL Match Odds from `+25.7 bps` (`rob=False`) to `-13.6 bps` (`+27.63%` 1/3K ROI, `exB +3.10%`, `cap8 +5.80%`, `rob=True`) and WC to `-74.7 bps`.
   - Continue logging BOTH `use_kalman = FALSE` and `use_kalman = TRUE` side by side on 2027 forward predictions to confirm persistence on the untouched 2027 holdout.

## P1: High-Signal Model & Benchmark Fixes

3. **Close the European Tour Sunday Finals gap (`n = 163`, strict WF `dLL = +0.0156`, 95% CI `[+0.0023, +0.0294]`):**
   - **Wave 4 (`D-14`) shipped:** decoupled `stage_split_eb` from floor `avg_skill`, gated `stage_split_beta = 0.1022` strictly on `is_stage = TRUE` / TV-Euro `tier` in `predict_match()`, and added strictly causal same-day `round_ord < current_round_ord` filtering with opp+DIDO-adjusted `avg_clean` in `apply_live_tournament_momentum()` (cutting Holdout Euro Tour `dLL` by `-24.8 bps` and ALL Match Odds by `-24.2 bps`).
   - Wire Friday/Saturday + Sunday earlier-round DartConnect European Tour results automatically into `predict_match(..., completed_results = ..., current_date = ..., current_round = ...)` in live betting/sheet scripts, and evaluate forward lift on 2027 European Tour Sundays.

4. **Upgrade historical Betfair benchmark definition (`R/betfair_historic.R`):**
   - Add a sensitivity check comparing single-runner Last Traded Price (LTP) against last-N-minute volume-weighted mid and requiring both runners to trade within a short pre-off window.
   - Apply the `1.01` spoof-bid guard historically (currently only in `10_build_wc2027_betting_sheet.R`) and log dropped-market counts explicitly in every backtest script.

5. **Replace fixed-pool production refit (`data-raw/04_fit_validate_and_sim.R`) with clean temporal cutoffs:**
   - Keep `04_fit_validate_and_sim.R` explicitly labeled as fitting the **production** model for future matches (`> max_train_date`), and ensure all historical evaluation scripts (`08_*.R`, `10a_*.R`) never score training-period matches using a single post-period `.rds` (use `08g_strict_walkforward_oos.R` as the canonical OOS harness).

## P2: Props & Feature Research (Gate on Strict OOS LL First)

6. **180s props (`MOST_180S`) & Highest Checkout O/U calibration before any staking:**
   - **Wave 4 (`D-14`) + Wave 5 (`D-15`) shipped:**
     - `MOST_180S`: Set-Play (`is_sets_v == TRUE`) now routes to exact `Binomial(round(nv_visits * Lv)) + stage_shared_sigma(0.20)` in `.h3_3way_exact_L()` / `.h3_eval_core()` (cutting WC/Masters Set-Play `dLL` by `-41.0 bps` and ALL Set-Play by `-30.8 bps`) while keeping Leg-Play `k_disp_3way_stage = 20` 100% untouched (`-30.1 bps` vs BF Close, `+23.07%` 1/3K ROI, `rob=True`).
     - Highest Checkout O/U: extended `MATCH_CO_LINES` to 10 lines (`100.5..159.5`) and `PLAYER_CO_LINES` to 6 lines (`99.5..140.5`) with `tail_beta_avg = +0.08019` (`co_h5_ext10_tba_w4dp`).
   - Re-verify forward 2027 PDC `MOST_180S` CLV & 3-way LL on untouched 2027 markets before unlocking Set-Play `MOST_180S` Kelly sizing.

7. **Double-specific accuracy matrix & visit tempo:**
   - Evaluate whether player-specific double-preference mismatch (`D20/D16/D8/D10/Bull`) from DartConnect visit logs adds strictly causal LL lift on Checkout / Highest-Checkout props.

8. **Wire Dual-Track `SOAE`/`COAE` & Live `wp_neutral`/`wp_full` into ITG exports (`2027` forward):**
   - Core modules shipped on `dev` (`R/wp_dual_track.R`, `R/visit_dual_track.R`, `data-raw/12_validate_dual_track_wp_visits.R`, `D-11`).
   - Optionally expose Track A `SOAE`/`COAE` and clutch `wpa_neutral` leaderboards in `export_itg.R` / `darts/ratings.parquet` after `dev -> main` merge.
