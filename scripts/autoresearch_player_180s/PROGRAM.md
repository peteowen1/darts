# DARTS Individual Player 180s O/U Autoresearch Protocol

Autonomous model-improvement protocol for `darts` Individual Player 180s O/U (our highest-volume live Hub market: 89 OOS-proven Tab 2 rows during the PDC World Championship), targeting exact individual player 180s discrete count NLL and active AU bookmaker half-line O/U binary log-loss (`O0.5`..`O5.5`) simultaneously on the locked 2025-2026 DartConnect PBP holdout.

## 1. Locked Evaluation Contract

- **Branch**: `dev` ONLY (never commit to `master`/`main`).
- **Editable file**: `scripts/autoresearch_player_180s/candidate.R` ONLY (`fit_candidate(train_df)` and `predict_candidate(model, test_x)`).
- **Locked harness**: `scripts/autoresearch_player_180s/eval_oos.R` (DO NOT EDIT during search).
- **Dataset Provenance**: DartConnect PBP (`match_pbp_metrics.parquet` + `dc_pbp_visits.parquet` + `all_matches.parquet`), canonical alphabetical player ordering (`k1 < k2`), strictly date-batched (`< match_date`, verified `max_leak <= -1d`) causal features. ZERO Betfair or bookmaker odds ever enter features or training.
- **Training / Tuning Split**: 2024 DartConnect PBP (`match_date < 2025-01-01`, `n = 3,821` matches = `7,642` individual player-match counts).
- **Locked Holdout**: 2025-2026 DartConnect PBP (`2025-01-01` to `2026-12-31`, `n = 11,102` matches = `22,204` individual player-match counts across `305` tournaments).
- **Primary Strictly-Proper Metric**:
  `player_180s_joint_ll = 0.5 * player_count_nll + 0.5 * mean_ou_halfline_ll`
  where `player_count_nll` is exact discrete PMF/NB negative log-likelihood on observed individual player 180s count `y_p` and `mean_ou_halfline_ll` is the average binary log-loss across active AU bookie half-lines `>0.5, >1.5, >2.5, >3.5, >4.5, >5.5`, lower is better.
- **Companion Metrics**: `player_count_nll`, `mean_ou_halfline_ll`, per-line O/U LL (`O0.5`..`O5.5`), `mae`, Calibration Bias `mean(mu - y)`.
- **Cluster Bootstrap Unit**: `tournament` (`B = 4,000` deterministic cluster resamples, seed `20261216`), paired against BOTH locked `baseline_v0` (`m37c_player_vol_disp_opp_x_3da`) and the current running champion.
- **Strict Acceptance Gate**: `gate_pass == true` ONLY IF ALL FIVE hold:
  1. All 6 leakage checks pass (`causal_hist`, `temporal`, `no_targets`, `no_odds`, `slice_inv`, `valid_out`).
  2. `delta_ll_vs_baseline < -1e-6` (strictly lower joint LL than locked Wave 3 `m37c` baseline).
  3. `p_vs_baseline < 0.05` (tournament-clustered paired bootstrap vs baseline).
  4. `p_vs_champion < 0.05` (tournament-clustered paired bootstrap vs running champion).
  5. `round(log_loss, 6) < round(best_kept_ll, 6) - 1e-9` (strictly beats running champion in `experiments.tsv`).

## 2. Exact Run Commands

Quick dry-run without logging:
```powershell
Rscript --vanilla C:/dev/darts/scripts/autoresearch_player_180s/eval_oos.R
```

Log a candidate trial to `scripts/autoresearch_player_180s/experiments.tsv`:
```powershell
Rscript --vanilla C:/dev/darts/scripts/autoresearch_player_180s/eval_oos.R --tag <exp_tag> --log "<concise hypothesis>"
```

## 3. Keep / Revert Loop

1. Verify `git status` is clean on `dev`. Never modify `eval_oos.R`.
2. Formulate one focused market-free hypothesis from Section 4 and implement it in `candidate.R` (tune all regularization and hyperparameters strictly on `train_df` `< 2025-01-01` via tournament-blocked CV).
3. Run `eval_oos.R --tag <exp_tag> --log "<hypothesis>"`.
4. Parse `AUTORESEARCH_RESULT: {...}`:
   - If `gate_pass == true`: keep `candidate.R`, stage explicitly (`git add scripts/autoresearch_player_180s/candidate.R scripts/autoresearch_player_180s/experiments.tsv`), and commit on `dev`.
   - Else (`gate_pass == false`): revert `candidate.R` immediately (`git checkout -- scripts/autoresearch_player_180s/candidate.R`) while preserving the `DISCARD` row in `experiments.tsv`.

## 4. High-ROI Individual Player 180s O/U Hypotheses Queue

1. **H1 - Exact DP Leg-PMF x Finite-Visit Binomial Marginal (`h1_exact_dp_leg_pmf_binom_marginal`)**: In 501 darts, a single leg allows at most 2 maximums (`180 + 180 = 360`, leaving `141 < 180`), and typical legs yield only ~2-5 scoring visits (`> 170`). A Negative Binomial distribution has `Var(Y) > E[Y]` by construction and can never express sub-Poisson conditional counts. Convolve the exact DP leg-count distribution `P(L)` (integrated over GH nodes) with `Binomial(round(nv * L), r_p / nv)` (tuning `nv` strictly on `< 2025` OOF) to capture both the exact 501 finite-visit cap and exact discrete shared-L variance!
2. **H2 - Player-Specific Overdispersion / Visit-Cap Modulation (`h2_player_specific_overdispersion`)**: Streaky power scorers (high `vol_sd`, high `ssd_eb`, high `rate_180_base`, low `t19_share`) vs steady low-variance grinders have materially different conditional count tail shapes. Modulate per-player dispersion `k_p` (or finite-visit dispersion/overdispersion mixture) as a smooth penalized log-linear function of `vol_sd`, `t19_share`, `ssd_eb`, and `rate_180_base`, tuned strictly on `< 2025` tournament-blocked CV.
3. **H3 - Asymmetric Favorite-Truncation vs Underdog-Survival Leg Exposure (`h3_asymmetric_fav_dog_leg_exposure`)**: When a heavy favorite wins quickly (e.g. 6-1), they throw first in half of legs and close legs in fewer darts (`dw_eb`), while an underdog who survives longer faces break pressure and fewer final visits in lost legs (`hold_eb`, `opp_dw_eb`, `eta_skill`). Model asymmetric exposure adjustment by interacting signed `eta_skill` / `p_win` with own `dw_eb`, opponent `dw_eb`, and `hold_eb`, tuned strictly on `< 2025` CV.
4. **H4 - Multi-Horizon Player 180s Decay Kernel & EB Prior Tuning (`h4_dual_horizon_player_180_kernel`)**: Optimize the 5-horizon decay kernel `[30d, 60d, 120d, 240d, 365d]` + `prior_legs` specifically for individual player 180s Joint LL (instead of Total Match 180s + 3-way Most 180s), strictly via `< 2025` tournament-blocked CV.
5. **H5 - T19 Cover-Shot Tail Truncation (`h5_t19_cover_shot_tail_truncation`)**: Players with high T19 switch rates (`t19_share`, `t19_17x_share`) and high `rate_140_plus` relative to 180s systematically switch off blocked T20s, capping right-tail blowup games (`P(180s >= 4)`, `O3.5`, `O4.5`, `O5.5`). Fit an exponential tail-tilting adjustment on the discrete PMF for `k >= 3` / `k >= 4` driven by evidence-gated `t19_share`, `t19_17x_share`, and `rate_140_plus`, tuned strictly on `< 2025` CV.
6. **H6 - Compound Best Player 180s Head (`h6_compound_best_player_180_head`)**: Combine all surviving H1-H5 wins with an exchangeable individual-player L2 ridge residual head directly optimized on individual player 180s Joint LL (`0.5 * count_nll + 0.5 * mean_ou_ll`) strictly via `< 2025` tournament-blocked CV.
7. **H7 - Per-Leg Hold-Rate DP Calibration (`h7_player_hold_dp_leg_pmf`)**: Incorporate each player's causal `hold_eb` directly into the DP hold probabilities `ph1 = plogis(b0 + eta_s + b_h * (hold1 - 0.62))` so elite holders play longer matches with tighter leg distributions than break-heavy matchups.
8. **H8 - Format-Length & Stage Visit-Cap Physics (`h8_format_stage_visit_cap`)**: Longer matches (`first_to >= 8` or set-play) and TV stage matches (`is_stage == 1`) have higher scoring averages (fewer darts/leg, slightly tighter per-leg visit cap) and distinct player-level rhythm dynamics; tune `nv(first_to, avg_skill)` strictly on `< 2025` CV.
9. **H9 - Exact Convolved Beta-Binomial / Conway-Maxwell-Poisson Leg Marginal (`h9_com_poisson_exact_L`)**: Generalize the per-leg count distribution conditional on `L` from pure Binomial to a continuous dispersion parameter `nu` (supporting both sub-Poisson `nu > 1` and overdispersed `nu < 1` per player) convolved over exact DP `P(L)`.
