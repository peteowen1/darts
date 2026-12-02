# Model v6 — Technical Methodology & Pipeline Explainer

This document explains every stage of the `darts` **Model v6** forecasting system: how we move from raw 3-dart visit records to calibrated probabilities across **any** darts format (Players Championship FT6 legs through PDC World Championship BO13 sets), **live in-play states**, **50,000-sim tournament brackets**, and **visit-by-visit 180s & checkout props**.

---

## Design Principle: One Leg-Level Core, Exact Format Physics

We do **not** fit separate black-box classifiers for BO5, BO7, BO9, BO11, BO13, or FT6/FT10/FT16 leg matches. Instead:

1. Estimate **5 orthogonal player skill dimensions** + **epistemic uncertainty (`rating_sd`)** strictly as-of the forecast date.
2. Predict **single-leg hold probabilities** (`p_hold_1`, `p_hold_2`) via one unified binomial GLM.
3. Map leg-hold probabilities to **any** match ruleset via **exact Dynamic Programming** integrated over **correlated match-day form variance** + **epistemic rating uncertainty** using 7-point Gauss-Hermite quadrature.
4. Feed the same calibrated skills into **50,000 vectorized Monte Carlo bracket simulations** (futures) and a **visit-by-visit 501 simulator** (180s, checkouts, spreads, scorelines).

---

## Stage 1 — Unified Match & Play-by-Play Dataset

| Source | Coverage | Volume |
|---|---|---|
| DartConnect ProTour / Tour / Qualifiers | 2024–2026 matches + clean WDF steel-tip singles | `86,105` matches |
| Mastercaller Televised PDC Majors & World Series | 2019–2026 WC, PL, Matchplay, WGP, UK Open, Grand Slam, PCF, EC, Masters, World Series | `3,366` matches (+2019–21 backfill) |
| Mastercaller European Tour | 2021–2026 Euro Tour events | `1,358` matches (+2021–24 backfill) |
| DartConnect Visit-by-Visit 501 PBP | 100% of 2024–2026 Players Championships + WC qualifiers (`126/128` WC 2027 players) | `15,022` matches / `130,458` legs / **`1,367,245` visits** |

---

## Stage 2 — Multi-Dimensional Player Ratings (`R/player_ratings.R`)

For any target date $t_0$ (strictly zero leakage: `match_date <= t_0`), each player receives:

### 2.1 Two-Horizon Exponential Time Decay
Every historical match $k$ played $\Delta_k = t_0 - t_k$ days ago receives weight:
$$w_{\text{time}}(\Delta_k) = 0.50 \cdot 2^{-\Delta_k / 30} + 0.50 \cdot 2^{-\Delta_k / 150}$$
Combining a 30-day fast form kernel with a 150-day structural baseline captures genuine hot/cold stretches without overreacting to a single weekend.

### 2.2 Opponent- & Tier-Adjusted 3-Dart Average (`avg_skill`)
Raw 3-dart average suffers from **double-truncation physics**: facing a stronger opponent finishes legs faster, preventing you from spending extra darts missing doubles at the end of a leg. Empirically across pro PDC matches:
- `+1.55` pts higher raw 3DA per `+10` pts opponent season average ($t = +20.86$).
- `+0.50` pts higher raw 3DA in quiet Players Championship floor rooms vs TV/Euro Tour stages ($t = +4.80$).

We run a two-pass adjustment:
$$\text{adj\_avg}_m = \text{raw\_avg}_m - 0.155\,(\hat{\mu}_{\text{opp}} - 90.0) - 0.50 \cdot \mathbb{I}(\text{Players Championship})$$
followed by Empirical Bayes shrinkage toward a tier-informed prior (`83.0` for unseen qualifiers; higher for established Tour Card holders). Match-to-match 3DA volatility (`vol_sd_3da`, split-half reliability $r = 0.374$) and Double-In Double-Out (World Grand Prix) adjustments are also preserved.

### 2.3 Time-Decayed Ridge Bradley-Terry (`bt_theta`)
Solved globally across all 15,000+ players via **matrix-free Jacobi-preconditioned Conjugate Gradient** (`0.89s`, `1e-9` precision, `165×` faster than sparse LU):
$$\min_{\boldsymbol{\theta}} \sum_{m} w_m \log\!\big(1 + e^{-y_m(\theta_{i_m} - \theta_{j_m})}\big) + \frac{\lambda}{2}\|\boldsymbol{\theta}\|_2^2$$
This captures schedule-adjusted *who beats whom* independently of raw scoring averages.

### 2.4 Play-by-Play Finishing (`finishing_cva`), Stage Delta & Epistemic Uncertainty
- **Checkout Value Added (`finishing_cva`)**: Empirical Bayes shrunk excess checkout hits above our global 170→2 checkout curve (`fit_checkout_curve()`, reliability $r = 0.692$).
- **TV Stage Delta (`stage_delta`)**: Shrunk difference between televised stage 3DA and floor 3DA (reliability $r = +0.291$ across 77 pros).
- **Major Experience (`major_exp`)**: $\log(1 + n_{\text{major}})$.
- **Posterior Rating Uncertainty (`rating_sd`, in 3DA points)**: Shrinks with effective legs played (`~0.9–1.3` for top pros, up to `4.5` for unseen qualifiers).

---

## Stage 3 — Core Leg-Hold GLM (`R/leg_model.R`)

Fit strictly out-of-sample across `90,935` legs:
$$\text{logit}(p_{\text{hold},1}) = b_0 + \eta_{\text{skill}}, \qquad \text{logit}(p_{\text{hold},2}) = b_0 - \eta_{\text{skill}}$$
Production Model v6 parameters:
- **Throw advantage**: $b_0 = 0.504$ (equal players hold throw **62.3%** of the time, break **37.7%**).
- **Skill linear predictor**:
$$\eta_{\text{skill}} = 0.92 \times \Big(0.0575\,\Delta\text{avg} + 0.3216\,\Delta\text{bt} + 0.015\,\Delta\text{stage} + 0.60\,\Delta\text{cva} + 0.010\,\Delta\text{maj}\Big)$$
where `eta_scale = 0.92` is temperature-calibrated purely on out-of-sample Mastercaller TV/Euro Tour matches (zero market peeking).

---

## Stage 4 — Format Physics & Uncertainty Integration (`R/simulate_match.R`)

### 4.1 Exact Format Dynamic Programming
- `prob_set_exact()`: Backward DP over leg states `(l1, l2)` with alternating throw and optional **PDC deciding-set win-by-2 tie-break up to 5–5 sudden death** (bull-off `p_bull_1`).
- `prob_match_sets_exact()` / `prob_match_legs_exact()`: Exact match win probability for any `first_to_sets` (BO5–BO13) or `first_to_legs` (FT6–FT18).
- `prob_match_live_state()`: Exact mid-set & mid-match DP from any live `(sets_1, sets_2, legs_1, legs_2, server)` state.

### 4.2 Why BO13 Only Moves Gently Above BO5 (Gauss-Hermite Integration)
Legs within a match are **not** independent coin flips: players exhibit correlated match-day form swings ($\sigma_{\text{form}} = 0.25$ for leg-play, $0.40$ for set-play on the leg-logit scale) plus epistemic skill uncertainty (`rating_sd`). Total match-level variance is:
$$\sigma_{\text{tot}}(S) = \sqrt{\big(\sigma_{\text{form}} \cdot (3/S)^{0.175}\big)^2 + (0.85 \cdot \eta_{\text{per 3DA}})^2 (\text{rating\_sd}_1^2 + \text{rating\_sd}_2^2)}$$
We integrate the exact DP deterministically over $\delta \sim \mathcal{N}(0, \sigma_{\text{tot}}^2)$ using **7-point Gauss-Hermite quadrature**:
$$P(\text{P1 wins}) = \sum_{k=1}^{7} w_k \, P_{\text{DP}}\!\big(\eta_{\text{skill}} + \sigma_{\text{tot}} z_k\big)$$
In a short BO5 match, both leg luck and match-day form variance pull favourites toward 50%. As the match lengthens to BO13, leg luck washes out while correlated match-day form persists — so win probability rises cleanly toward $\Phi(\eta_{\text{skill}} / \sigma_{\text{tot}}(S))$ without the unrealistic overconfidence of i.i.d. leg math (validated on `205` WC matches: `FT4+` LL `0.528` vs Betfair `0.538`).

---

## Stage 5 — Downstream Forecasting Engines

1. **50,000-Sim WC Bracket (`R/simulate_tournament.R`)**:
   - Draws each player's **tournament-week epistemic skill** once per simulation (`0.85 * rating_sd`).
   - Draws an independent **match-day form shock** per match with `(3/S)^0.175` dampening.
   - Locks completed live results and applies our empirically validated **within-tournament 3DA momentum** (`0.22 * n / (n + 1)` capped `±2.5` 3DA pts) from live Wikipedia bracket averages (`|avg=...|`).
   - Exports round-reach odds (`L64..Winner`), draw difficulty (`path_difficulty_qf`, `quarter_strength`, `half_strength`), and `r1_title_leverage_pp`.
2. **Visit-by-Visit 501 Props Simulator (`R/simulate_visits.R`)**:
   - Samples each player's Empirical-Bayes shrunk 8-bin scoring distribution (`180`, `140+`, `120+`, `100+`, `80+`, `60+`, `40+`, `<40`) while `remaining > 170`, switches to their CVA-shifted 170→2 checkout curve below `170`, and supports **Double-In** (World Grand Prix) opening legs.
   - Applies empirically calibrated **match-level 180s overdispersion** (`sigma_180 = 0.235`, `1.08×` TV 180 lift) to price **Most 180s (3-way)**, **Total/Player 180s O/U**, **Highest Checkout O/U**, **170 Checkout**, **9-Darter**, **Set Spreads**, and **Exact Correct Score**.
3. **Year-Round PDC Tour Simulators (`R/simulate_tour.R`)**:
   - `simulate_knockout_bracket()` handles any 8/16/32/64/128-player knockout major (World Matchplay, UK Open, European Championship, Masters, WGP).
   - `simulate_premier_league()` models the 8-player 16-night Premier League format (weekly QF/SF/F points `5/3/2/0` + Top-4 Playoff Finals).
