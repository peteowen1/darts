# Next Steps & Roadmap (`darts`)

Prioritized engineering and research roadmap following the 2026-12-10 independent audit and strict walk-forward re-validation.

## P0: Frozen Holdout & Forward Grading (2027 PDC Season)

1. **Grade the frozen `2027 PDC season (post-2026-12-10)` forward archive without peeking or retuning:**
   - Continue archiving timestamped pre-off Betfair snapshots (`data-raw/cache/wc2027_odds_history.parquet` and subsequent 2027 PDC TV Majors / Euro Tour events) alongside stamped pre-off model predictions.
   - Grade Closing Line Value (CLV), pre-off LL vs Betfair Close and Open, and Cap <= `$8` Flat & 1/4-Kelly ROI with 2,000-resample paired bootstrap 95% CIs once a meaningful 2027 sample (`n >= 200` matches) accumulates.
   - Do **not** tune `eta_scale`, `match_form_sd`, `kalman_weight`, or `live_momentum` weights on 2027 matches.

2. **Resolve `use_kalman` default on the 2027 holdout:**
   - Log BOTH `use_kalman = FALSE` (pure 2-horizon 30d/150d v6) and `use_kalman = TRUE` (50/50 Kalman hybrid) side by side on every 2027 forward prediction.
   - Decide whether to retain `use_kalman = TRUE` as default only after comparing paired 2027 holdout LL (current 2024-2026 fair gap is `-0.00110`, 95% CI `[-0.00353, +0.00129]`, `p = 0.4005`, `n = 1,263`).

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

6. **180s props (`MOST_180S`) model LL improvement before any staking:**
   - **Wave 4 (`D-14`) shipped:** clean opp+DIDO+PC `avg_clean` + stage-conditioned `+0.60 * stage_split_eb` + causal `+0.25 * live_tourn_mom`, scale-matched `pbp_avg_h3`, `beta_3da_transport = 0.06`, and per-match Masters `first_to_legs = 2L` wired into `.h3_eval_core()`, flipping locked 2025-26 Betfair 3-way `MOST_180S` (`n = 526`) from `+55.3 bps` trailing Close to `-21.8 bps` beating Close (`-74.0 bps` on Leg-Play `n = 402`, `-123.7 bps` improvement on Set-Play `n = 124`).
   - Re-verify forward 2027 PDC `MOST_180S` CLV & 3-way LL on untouched 2027 markets before unlocking Set-Play `MOST_180S` Kelly sizing.

7. **Double-specific accuracy matrix & visit tempo:**
   - Evaluate whether player-specific double-preference mismatch (`D20/D16/D8/D10/Bull`) from DartConnect visit logs adds strictly causal LL lift on Checkout / Highest-Checkout props.

8. **Wire Dual-Track `SOAE`/`COAE` & Live `wp_neutral`/`wp_full` into ITG exports (`2027` forward):**
   - Core modules shipped on `dev` (`R/wp_dual_track.R`, `R/visit_dual_track.R`, `data-raw/12_validate_dual_track_wp_visits.R`, `D-11`).
   - Optionally expose Track A `SOAE`/`COAE` and clutch `wpa_neutral` leaderboards in `export_itg.R` / `darts/ratings.parquet` after `dev -> main` merge.
