# Autoresearch Program: `darts` (Professional Darts OOS Loop)

Karpathy-style autonomous overnight research protocol for `C:\dev\darts` (PDC / WDF professional darts modeling engine).

## 1. Locked Evaluation Contract

- **Locked Holdout Window:** `2025-01-01` to `2026-11-22` (`n = 994` Betfair Exchange Closing `MATCH_ODDS` markets across PDC TV Majors, World Championship, European Tour, Premier League, and World Series; `n = 988` with valid Betfair Opening lines).
- **Strict Causal Training Cutoff:** `match_date < 2025-01-01` ONLY. Quarterly causal rating snapshots (`2022-Q1` to `2024-Q4`) train `fit_leg_model()`, `eta_scale`, `match_form_sd` (legs), and `match_form_sd_sets` (sets) strictly on non-Betfair PDC match outcomes and PBP legs. ZERO Betfair odds ever enter fitting or calibration.
- **Holdout Rating Recompute:** Every holdout month (`2025-01` to `2026-11`) recomputes `estimate_player_ratings()` live from current `R/` source code at `as_of_date = month_start - 1`. Hard assertions fail the run if any rating timestamp or training match violates strict temporal causality.
- **Primary Metric:** Out-of-sample binary `log_loss` on the 994 locked 2025-2026 Betfair Closing `MATCH_ODDS` markets (lower is better).
- **Secondary Diagnostics:** `brier`, `delta_ll_vs_market` (vs Betfair Close and Open), World Championship Set-Play `dLL`, and European Tour `dLL`.

## 2. Exact Command to Run

```powershell
# Run evaluation without logging (quick check)
Rscript --vanilla scripts/autoresearch/eval_oos.R

# Run evaluation and append a row to scripts/autoresearch/experiments.tsv
Rscript --vanilla scripts/autoresearch/eval_oos.R --log "<short_hypothesis_slug>"

# Only after a KEEP breakthrough is merged/promoted to become the new reference:
Rscript --vanilla scripts/autoresearch/eval_oos.R --update-baseline --log "promote_<slug>"
```

Every run prints a standardized machine-readable line:
```text
AUTORESEARCH_RESULT: {...}
```

## 3. Strict Acceptance Gate & Keep/Revert Loop

A candidate change passes the gate (`gate_pass = true`) **ONLY IF ALL THREE** hold:
1. `delta_ll_vs_baseline < 0` (strictly lowers locked 2025-2026 OOS `log_loss` vs `baseline_v0`).
2. `bootstrap_p_value < 0.05` (2,000-resample paired match bootstrap one-sided p-value vs locked `baseline_v0`).
3. `leakage_pass == true` (all temporal cutoff assertions pass, zero Betfair odds used in training, zero NA/invalid probabilities).

**Autonomous Iteration Loop:**
1. Check `git status` is clean on branch `dev`. Never touch `master`/`main` and never modify `scripts/autoresearch/eval_oos.R` or `data-raw/cache/autoresearch_baseline_preds.parquet`.
2. Pick ONE focused hypothesis from Section 4 (or a logical refinement of a previous `KEEP`).
3. Implement the change cleanly in `R/` (e.g., `R/player_ratings.R`, `R/simulate_match.R`, `R/pbp_metrics.R`, `R/constants.R`).
4. Run `Rscript --vanilla scripts/autoresearch/eval_oos.R --log "<hypothesis>"`.
5. Also run `Rscript --vanilla -e "devtools::test()"` on any candidate that passes the gate.
6. **Decision Rule:**
   - If `gate_pass == true` AND unit tests pass: mark `KEEP` (already logged in `experiments.tsv`), commit ONLY the changed `R/` files + `scripts/autoresearch/experiments.tsv` via explicit-path `git add`, and optionally run `--update-baseline` only if chaining dependent hypotheses (record baseline SHA in `notes`).
   - If `gate_pass == false`: log `DISCARD` (already appended by `--log`), revert all `R/` edits (`git checkout -- R/`), keep the `DISCARD` row in `scripts/autoresearch/experiments.tsv` so dead ends are permanently recorded, and move to the next hypothesis.

**Do NOT re-test already refuted hypotheses** (see `docs/research-experiments-log.md`): deciding-leg clutch (`r = 0.063`), leg-to-leg hot hand (`r ~ 0.022`), additive `b_f9` or `scoring_skill` collinear with `avg_skill`, setup-zone `171-250` leaves, and raw `age_diff` linear differential in `MATCH_ODDS`.

## 4. Queued High-ROI Research Hypotheses (Overnight Backlog)

1. **H1 - Stage-Tier Split Interacted with TV/Euro Stage (`stage_split_eb * is_tv_stage`):**
   Separate each player's causal TV/Euro stage 3DA vs Pro Tour floor 3DA with harmonic-weight Empirical Bayes shrinkage (`w_harm / (w_harm + k)`), and activate the adjustment strictly when the target match is `major_tv` or `euro_tour` (not floor). Target: close the floor-to-stage overreaction gap on TV newcomers vs seasoned stage performers.
2. **H2 - Causal Within-Tournament Momentum on European Tour & Multi-Day Majors:**
   European Tour (`dLL = +0.0156` in strict WF) is the single largest model-vs-market deficit because Betfair prices Fri/Sat form before Sunday L16-Final. Wire strictly causal same-tournament prior-day (`match_date < d`, same `tournament` and `year`, `days_ago <= 14`) 3DA residual updates into `estimate_player_ratings()` or the scoring bridge with EB shrinkage `n / (n + k)`.
3. **H3 - Visit-by-Visit Doubling Pressure & Checkout-Attempt Context (`pbp_metrics.R`):**
   Separate unpressured checkouts (opponent score `> 170`) from pressured checkouts (opponent score `<= 170` or `<= 100`) in `finishing_cva`. Test whether pressure-weighted CVA beats flat `finishing_cva` in the leg GLM without overfitting sparse PBP samples.
4. **H4 - Opponent-Tempo / Pace-Mismatch Volatility Interaction:**
   Compute each player's causal PBP darts-per-leg and scoring-tempo profile from `dc_pbp_visits.parquet`. Test whether large scoring-vs-finishing style mismatch (high-180 bomber vs slow-tempo metronome) alters effective `match_form_sd` or break probability in `prob_match_integrated()`.
5. **H5 - Player-Specific Match-to-Match Volatility (`vol_sd_3da`) in Gauss-Hermite Integration:**
   `vol_sd_3da` is already a persistent trait (`r = 0.374`, Bombers `6.8` vs Metronomes `5.0`), yet `prob_match_integrated()` currently uses a single format-level `match_form_sd`. Replace the constant `match_form_sd` with a shrunk player-pair volatility term `sqrt(w * base_sd^2 + (1-w) * eta_per_3da^2 * (vol1^2 + vol2^2))` to properly price underdog variance in short formats.
6. **H6 - Asymmetric Kalman Process Noise by Tour Tier & Format Length:**
   In `compute_kalman_3da()`, scale observation variance `R_m` by `1 / eff_legs` and test whether separating floor (`players_championship`) observation noise from TV stage (`major_tv` / `euro_tour`) observation noise improves the 50/50 Kalman + 2-horizon hybrid (`kalman_weight` and `q_daily` sweep strictly on `< 2025` training pool).
7. **H7 - Break-vs-Hold Asymmetry (`b_avg_hold` vs `b_avg_break`) in Leg GLM:**
   Test whether superior scoring (3DA) matters more on break legs (forcing opponent onto uncomfortable checkouts) while `finishing_cva` matters disproportionately on hold legs, replacing symmetric `eta_skill` with separate hold/break linear predictors in `prob_match_integrated()`.
8. **H8 - Format-Adaptive Recency Kernel (`half_life_days` & `bt_theta` Weight):**
   Test whether Ridge Bradley-Terry (`bt_theta`, which directly captures winning ability on stage) deserves a shorter/dual decay kernel (`30d / 160d`) or higher stage weight (`major_tv` vs `players_championship`) when predicting Betfair TV matches, and whether long-format sets (`FT4+`) benefit from slower decay than short-format legs (`<= FT6`).
9. **H9 - Schedule Fatigue & Prior-Stage Acclimation (`adjust_darts_schedule_context`):**
   Wire causal back-to-back fatigue (`rest_days <= 2`, negative across 4/4 seasons) and same-tournament stage acclimation (`prior_tourn_days`) directly into the match scoring path with `< 2025` CV-fitted coefficients and verify paired bootstrap lift on 2025-2026 holdout.
10. **H10 - 180s NegBin Overdispersion & Double-Preference Companion Audit (Secondary Props Track):**
    After Match Odds breakthroughs settle, evaluate whether player-specific `D20/D16/D8/Bull` hit rates and NegBin dispersion shrinkage (`sigma_180`) improve paired OOS LL on `betfair_historic_props_closing.parquet` (`MOST_180S`, `HIGHEST_CHECKOUT`) in a dedicated secondary check without degrading Match Odds.
