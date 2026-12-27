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
   - This is the only statistically significant model-vs-market deficit in the strict walk-forward audit (`162/163` markets are Sunday `L16 -> Final` matches where Betfair prices Fri/Sat form).
   - Wire Friday/Saturday DartConnect European Tour results automatically into `predict_match(..., completed_results = ...)` in live betting/sheet scripts, and evaluate its forward lift on 2027 European Tour Sundays.

4. **Upgrade historical Betfair benchmark definition (`R/betfair_historic.R`):**
   - Add a sensitivity check comparing single-runner Last Traded Price (LTP) against last-N-minute volume-weighted mid and requiring both runners to trade within a short pre-off window.
   - Apply the `1.01` spoof-bid guard historically (currently only in `10_build_wc2027_betting_sheet.R`) and log dropped-market counts explicitly in every backtest script.

5. **Replace fixed-pool production refit (`data-raw/04_fit_validate_and_sim.R`) with clean temporal cutoffs:**
   - Keep `04_fit_validate_and_sim.R` explicitly labeled as fitting the **production** model for future matches (`> max_train_date`), and ensure all historical evaluation scripts (`08_*.R`, `10a_*.R`) never score training-period matches using a single post-period `.rds` (use `08g_strict_walkforward_oos.R` as the canonical OOS harness).

## P2: Props & Feature Research (Gate on Strict OOS LL First)

6. **180s props (`MOST_180S`) model LL improvement before any staking:**
   - Current 3-way LL (`0.955` vs Betfair `0.935`, `dLL = +0.0193`, `n = 763`) trails closing lines and `+6.4%` uncapped ROI (`[-11.7%, +26.5%]`, Cap <= `$8` `-0.7%`) is noise.
   - Test opponent-pace / expected-legs interaction and tournament-specific TV stage 180 multipliers inside a strict walk-forward loop before re-evaluating staking.

7. **Double-specific accuracy matrix & visit tempo:**
   - Evaluate whether player-specific double-preference mismatch (`D20/D16/D8/D10/Bull`) from DartConnect visit logs adds strictly causal LL lift on Checkout / Highest-Checkout props.

8. **Wire Dual-Track `SOAE`/`COAE` & Live `wp_neutral`/`wp_full` into ITG exports (`2027` forward):**
   - Core modules shipped on `dev` (`R/wp_dual_track.R`, `R/visit_dual_track.R`, `data-raw/12_validate_dual_track_wp_visits.R`, `D-11`).
   - Optionally expose Track A `SOAE`/`COAE` and clutch `wpa_neutral` leaderboards in `export_itg.R` / `darts/ratings.parquet` after `dev -> main` merge.
