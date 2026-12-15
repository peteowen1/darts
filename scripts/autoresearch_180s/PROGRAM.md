# DARTS 180s Autoresearch Protocol (Total Match 180s & 3-Way Most 180s)

Autonomous model-improvement protocol for `darts` 180s derivative markets (our #3 live CLV market at `+0.75% CLV`), targeting both Total Match 180s and 3-Way Most 180s simultaneously on locked DartConnect PBP holdouts.

## 1. Locked Evaluation Contract

- **Branch**: `dev` ONLY (never commit to `master`/`main`).
- **Editable file**: `scripts/autoresearch_180s/candidate.R` ONLY (`fit_candidate(train_df)` and `predict_candidate(model, test_x)`).
- **Locked harness**: `scripts/autoresearch_180s/eval_oos.R` (DO NOT EDIT during search).
- **Dataset Provenance**: DartConnect PBP (`match_pbp_metrics.parquet` + `dc_pbp_visits.parquet` + `all_matches.parquet`), with canonical alphabetical player ordering (`k1 < k2`) and strictly date-batched (`< match_date`, verified `max_leak <= -1d`) causal features. ZERO Betfair odds ever enter features or training.
- **Training / Tuning Split**: 2024 DartConnect PBP (`match_date < 2025-01-01`, `n ~ 3,800` matches).
- **Locked Holdout**: 2025-2026 DartConnect PBP (`2025-01-01` to `2026-12-31`, `n ~ 11,100` matches across ~300 tournaments).
- **Primary Metric**: Joint 180s OOS `log_loss = 0.5 * (tot180_ll + most180_ll)` combining Total Match 180s Negative-Binomial count NLL (`tot180_ll`) and 3-Way Most 180s multiclass log-loss (`most180_ll`), lower is better.
- **Companion Metrics**: `tot180_ll`, `most180_ll`, 3-Way Most 180s `brier`, Total Match 180s `mae` and `rmse`.
- **Cluster Bootstrap Unit**: `tournament` (4,000 deterministic cluster resamples, seed `20261215`).
- **Strict Acceptance Gate**: `gate_pass == true` ONLY IF ALL FOUR hold:
  1. All 6 leakage checks pass (`causal_hist`, `temporal`, `no_targets`, `no_odds`, `slice_inv`, `valid_out`).
  2. `delta_ll_vs_baseline < -1e-6` (strictly lower joint log-loss than locked `dp_nb_gh_v29` baseline).
  3. `cluster_bootstrap_p_value < 0.05` (tournament-clustered bootstrap).
  4. `round(log_loss, 6) < round(best_kept_ll, 6) - 1e-9` (strictly beats the running champion in `experiments.tsv`).

## 2. Exact Run Commands

Quick dry-run without logging:
```powershell
Rscript --vanilla C:/dev/darts/scripts/autoresearch_180s/eval_oos.R
```

Log a candidate trial to `scripts/autoresearch_180s/experiments.tsv`:
```powershell
Rscript --vanilla C:/dev/darts/scripts/autoresearch_180s/eval_oos.R --tag <exp_tag> --log "<concise hypothesis>"
```

## 3. Keep / Revert Loop

1. Verify `git status` is clean on `dev`. Never modify `eval_oos.R`.
2. Formulate one focused market-free hypothesis from Section 4 and implement it in `candidate.R` (tune all regularization/hyperparameters strictly on `train_df` `< 2025-01-01` via tournament-blocked or chronological CV).
3. Run `eval_oos.R --tag <exp_tag> --log "<hypothesis>"`.
4. Parse `AUTORESEARCH_RESULT: {...}`:
   - If `gate_pass == true`: keep `candidate.R`, stage explicitly (`git add scripts/autoresearch_180s/candidate.R scripts/autoresearch_180s/experiments.tsv`), and commit on `dev`.
   - Else (`gate_pass == false`): revert `candidate.R` immediately (`git checkout -- scripts/autoresearch_180s/candidate.R`) while preserving the `DISCARD` row in `experiments.tsv`.

## 4. High-ROI Darts 180s Hypotheses Queue

1. **H1 - Dual-Horizon Slow-Decay 180s Kernel & Empirical-Bayes Prior Tuning**: `baseline_v0` uses fixed 50/50 60d/240d decay with `prior_legs = 45.0`. Because 180s/leg is a lower-frequency structural trait (~0.24/leg) than 3DA, test slower structural horizons (`120d/365d` or `365d`) and tune `(prior_legs, w_fast, w_slow)` plus a richer multi-feature Poisson prior (`avg_skill`, `f9_eb`, `ssd_eb`, `w140/wsv`) strictly on `< 2025` CV.
2. **H2 - T19 Switch-Rate & Cover-Shot Adjustment (`dc_pbp_visits` Physics)**: Players who frequently switch to T19 after a blocked T20 (`171/174/177`, `131/133/134/137`, `95/57`) convert fewer 140+ visits into 180s at the same 3DA. Fit an L2-regularized log-rate offset using EB-shrunk `t19_switch_share = wt19_365 / (wsv_365 + k)`, `17x_share = w17x_365 / (wsv_365 + k)`, and `180_to_140_ratio` strictly on `< 2025` PBP.
3. **H3 - Opponent Pressure, Tempo & Leg-Length Physics Interaction**: Facing a rapid high-scoring opponent (`p2_avg_skill`, `p2_dw_eb`, `p2_f9_eb`) shortens average visits per leg (fewer scoring visits before checkout, lowering 180s/leg) while simultaneously raising match intensity. Model per-player 180s/leg as a function of both own rate and opponent darts-to-finish (`opp_dw_eb`, `opp_avg_skill`, `opp_f9_eb`) plus `eta_skill` calibration!
4. **H4 - Dispersion `k_disp` & Form-Shock Coupling Calibration by Format**: `baseline_v0` uses a fixed `k_disp = 8.0` for all leg-play formats and `sd_form = 0.20 * damp * vol_mult`. Calibrate `k_disp` (and separate per-player NB dispersion vs total-180s dispersion `r_tot` scaling) and Gauss-Hermite form-shock correlation `rho_form` strictly on `< 2025` PBP CV to sharpen both NB count NLL and 3-way tie probabilities!
5. **H5 - Stage-vs-Floor 180-Rate Split (`stage_180_eb`)**: Separate each player's causal TV/Euro stage 180s/leg (`w180_stg / wl_stg`) from floor Pro Tour 180s/leg (`w180_flr / wl_flr`) with harmonic-weight EB shrinkage, plus `stage_3da_delta`, activated when `is_stage == 1`.
6. **H6 - Format-Length Leg-Count Fatigue & Rhythm Drift**: Longer race lengths (`first_to >= 7`, TV majors, set-play) exhibit different 180s/leg rhythm and leg-count distribution variance than short FT4/FT5/FT6 floor matches. Fit a penalized `log(first_to)` rate and dispersion curve strictly on `< 2025` PBP.
7. **H7 - Scoring Variance (`ssd_eb`) & First-9 Bombing Profile**: Two players with identical 3DA can have vastly different 180 ceilings: a high-variance T20 bomber (high `f9_eb`, high `ssd_eb`, low `cva_eb`) hits far more 180s than a steady 100/140 metronome with elite finishing (`cva_eb > 0`). Wire `f9_eb - avg_skill`, `ssd_eb`, and `cva_eb` into the player 180s/leg Poisson prior!
8. **H8 - Exact Coupled Leg-Logit `b0` / `eta_skill` Calibration for Expected Legs**: `baseline_v0` uses fixed `b0 = 0.51` and `eta_skill = 0.088 * d_avg` across all tiers (Pro Tour, Regional, Dev Tour, Women's, Majors). Calibrate `b0` (using player `hold_eb` and `cva_eb`) and `eta_scale` strictly on `< 2025` actual `legs_played` so `exp_legs_dp` and `var_legs_dp` are unbiased across every tier and format!
9. **H9 - Joint Poisson-NB Residual Ensemble for Total & Most 180s**: Combine the physical `dp_nb_gh_v29` predictions with a symmetric (player-exchangeable `k1 <-> k2` mirrored!) L2 ridge residual head on top of `log(exp_180_1)` and `log(exp_180_2)` so that exact player symmetry holds while capturing cross-feature interactions.
