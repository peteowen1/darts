# Cloudflare R2 Parquet Schema Reference (`inthegame-data/darts/`)

Authoritative data contract for all **11 public production parquets** published by [04_fit_validate_and_sim.R](file:///C:/dev/darts/data-raw/04_fit_validate_and_sim.R) and consumed by `inthegame-blog` via `hyparquet`.

- **Public CDN URL**: `https://data.inthegame.blog/darts/<filename>.parquet`
- **Headers**: `Content-Type: application/vnd.apache.parquet`, `Cache-Control: public, max-age=300` (5-minute edge TTL)
- **Browser Safety Guarantees** (enforced by automated post-export binary audit):
  - **0 `int64` columns** (all integer columns coerced to `int32` / `double` so JS `hyparquet` never emits `BigInt`)
  - **0 `NaN` or `Inf` values** across all numeric columns
  - **Strictly public model outputs only** — zero Betfair Exchange prices or private data ever uploaded to R2.

---

## 1. `ratings.parquet` (~2,989 rows, ~1.72 MB)
Active PDC/WC/Tour players ranked by `itg_rank` (all `90,827` matches used in training; web export trimmed to active/WC/pro players for fast browser load).

| Column | Type | Description |
|---|---|---|
| `player_key`, `player_name` | string | Canonical lowercase key & display name |
| `itg_rank`, `itg_rating`, `rating_sd` | int32 / double | Headline Model v6 composite rating (3DA scale) & epistemic uncertainty |
| `avg_skill`, `raw_avg_skill`, `vol_sd_3da` | double | Opponent+Tier-adjusted 3DA, unadjusted 3DA, and EB match-to-match volatility SD |
| `avg_tv_stage`, `avg_floor` | double | Empirical-Bayes shrunk TV stage vs floor (Players Championship) 3DA splits (`prior_legs = 30` toward `avg_skill`) |
| `bt_theta`, `bt_3da_equiv`, `elo`, `elo_3da_equiv` | double | Time-decayed Ridge Bradley-Terry & dynamic Elo (plus 3DA-scale equivalents) |
| `scoring_skill`, `first9_skill`, `finishing_cva`, `co_pct_skill` | double | Visit-by-visit PBP scoring, First-9, Checkout Value Added, and Checkout % |
| `rate_180`, `rate_140_plus`, `rate_100_plus` | double | Per-scoring-visit (`>170`) rates for 180s, 140+, and 100+ |
| `p_visit_180`, `p_visit_140`, `p_visit_100`, `p_visit_60`, `p_visit_sub60` | double | Shrunk 5-bucket scoring-phase (`>170`) visit distribution summing to `1.0` (powers browser 501 Leg Lab) |
| `pct_ton_plus_co`, `career_9darters`, `p_9darter_leg` | double / int32 | EB-shrunk `100..170` 1-visit checkout rate (`0..1`), DartConnect PBP 9-darters hit, and EB per-leg 9-darter probability |
| `fav_double_1`, `fav_double_2`, `fav_double_3`, `fav_double_1_share` | string / double | Top-3 most-targeted doubles (e.g. `"D20"`, `"D10"`, `"D8"`) & share of double-bed attempts on `fav_double_1` (`0..1`) |
| `p_win_double_red`, `double_style` | double / string | Share of winning checkouts on Red doubles (`0..1`) & double-style label (`"D20 Purist"`, `"Tops & D10 Specialist"`, `"D16 & D8 Specialist"`, etc.) |
| `hold_rate_eb`, `break_rate_eb`, `stage_delta`, `major_exp` | double | Empirical-Bayes hold/break rates, TV stage delta, `log1p(n_major_matches)` |
| `n_matches`, `n_matches_365`, `n_pro_matches`, `pbp_matches` | int32 | Match counts & PBP coverage |
| `oom_rank`, `prize_money_k` | int32 / double | Live PDC Order of Merit rank & prize money (£k) |
| `archetype`, `style_tag` | string | Darts DNA quadrant archetype (e.g. `"Elite All-Rounder"`, `"Power Bomber"`) & 3-axis style tag |
| `z_scoring`, `z_finishing`, `z_volatility` | double | Pro-pool standardized DNA z-scores for Power Scoring, Clinical Finishing, and Volatility |
| `n_setups`, `pct_prime_2dart`, `pct_bogey_given_enter`, `pct_fav_double` | int32 / double | `171–250` setup-zone efficiency (`<=100` 2-dart leave %, bogey leave % on entry, favourite-double leave %) |
| `top_comps` | string | Top-3 nearest-neighbor statistical comps separated by ` · ` (pre-computed via `enrich_ratings_dna()`) |

---

## 2. `wc2027_simulation.parquet` (128 rows, ~53 KB)
50,000-simulation PDC World Championship 2027 forecast for all 128 draw slots.

| Column | Type | Description |
|---|---|---|
| `slot`, `quarter`, `section`, `r1_match`, `seed` | int32 | Bracket position (`1..128`, quarters `1..4`, sections `1..8`, R1 match `1..64`) |
| `player_key`, `player_name`, `itg_rating`, `rating_sd`, `is_unseen` | mixed | Player ratings & unseen-qualifier flag (`2/128` unseen) |
| `p_L64`, `p_L32`, `p_L16`, `p_QF`, `p_SF`, `p_Final`, `p_Winner` | double | Exact Monte Carlo probabilities of reaching/winning each round (sum to `64, 32, 16, 8, 4, 2, 1`) |
| `odds_L64` .. `odds_Winner` | double | Decimal fair odds (`1 / p`) |
| `r1_opp_rating`, `path_difficulty_qf`, `quarter_strength`, `half_strength` | double | Draw difficulty analytics (mean expected opponent rating to QF, quarter/half top-4 strength) |
| `r1_title_leverage_pp` | double | Title-probability swing (`pp`) between winning vs losing Round 1 |
| `rounds_won`, `is_eliminated` | int32 / bool | Live tournament lock state (`0..7` completed real-world wins & elimination flag) for automatic bracket locking on `world-championship.qmd` |
| `n_matches_completed`, `last_updated_utc` | int32 / string | Total completed WC matches locked (`0..127`) & ISO-8601 UTC timestamp for live `"Updated after X matches"` UI badge |

---

## 3. `wc2027_matchups.parquet` (64 rows, ~18 KB)
Exact Gauss-Hermite DP predictions for all 64 Round 1 matches.

| Column | Type | Description |
|---|---|---|
| `r1_match`, `quarter`, `section` | int32 | Bracket identifiers |
| `p1_seed`, `p1_name`, `p1_key`, `p1_rating`, `p2_*` | mixed | Match participants & ratings |
| `p_hold_1`, `p_hold_2` | double | Single-leg throw hold probabilities |
| `p1_win_exact`, `p1_win_sim`, `p1_fair_odds`, `p2_fair_odds` | double | Exact integrated DP win prob, 50k sim check, and decimal fair odds |
| `match_title_leverage_pp` | double | Combined title-equity swing (`pp`) hanging on the R1 match outcome |

---

## 4. `wc2027_pairwise.parquet` (2,016 rows, ~84 KB)
Pre-computed Top-64 head-to-head matrix powering the interactive **Head-to-Head Matchup Calculator** (`BO5` through `BO13` with synced `(3 / first_to_sets)^0.175` long-match dampening).

| Column | Type | Description |
|---|---|---|
| `p1_key`, `p1_name`, `p2_key`, `p2_name` | string | Ordered Top-64 player pairs (`i < j`) |
| `p_hold_1`, `p_hold_2` | double | Single-leg throw hold probabilities |
| `p_bo5`, `p_bo7`, `p_bo9`, `p_bo11`, `p_bo13` | double | Exact integrated DP win probability for Player 1 across WC rounds (`FT3..FT7` sets) |

---

## 5. `wc2027_r1_props.parquet` (64 rows, ~38 KB)
Visit-by-visit 501 simulation props (`1,500` sims/match, `sigma_180 = 0.235`, `1.08×` TV 180 lift) for all 64 Round 1 matches.

| Column | Type | Description |
|---|---|---|
| `r1_match`, `p1_key`, `p2_key`, `player1`, `player2` | mixed | Match identifiers |
| `p_win_1`, `p_win_2`, `fair_odds_1`, `fair_odds_2`, `exp_sets`, `exp_legs` | double | Visit-sim match odds & expected match length |
| `p_p1_minus_15_sets`, `p_p2_plus_15_sets`, `p_over_35_sets`, `p_decider_set` | double | Set-handicap & total-sets probabilities |
| `top_scoreline`, `top_scoreline_prob` | string / double | Most likely exact set scoreline (e.g. `"3-0"`) & probability |
| `exp_180_p1`, `exp_180_p2`, `exp_180_total` | double | Expected 180 counts (TV-lifted) |
| `p_most_180_1`, `p_most_180_2`, `p_most_180_tie` | double | 3-way Most 180s probabilities |
| `p_tot_180_o35` .. `p_tot_180_o75` | double | Match Total 180s Over 3.5 / 4.5 / 5.5 / 6.5 / 7.5 probabilities |
| `p_p1_180_o15` .. `p_p1_180_o35`, `p_p2_180_o15` .. `p_p2_180_o35` | double | Player 1 & Player 2 Individual 180s Over 1.5 / 2.5 / 3.5 probabilities |
| `exp_high_checkout`, `p_ton_plus_co`, `p_hco_o1105`, `p_hco_o1205`, `p_hco_o1305`, `p_170_checkout`, `p_nine_darter` | double | Highest Checkout O/U (`100+`, `110.5`, `120.5`, `130.5`, `170`) & 9-Darter probability |

---

## 6. `player_visit_profiles.parquet` (~53 KB)
Per-player 8-bin Empirical-Bayes scoring distributions (`180`, `140+`, `120+`, `100+`, `80+`, `60+`, `40+`, `<40`), `sim_scoring_mean`, and `co_logit_shift`.

## 7. `checkout_curve.parquet` (162 rows, ~7.4 KB)
Global Empirical-Bayes 1-visit checkout completion probability (`exp_checkout_prob`) for every finishable score `2..170` (excluding bogeys `169, 168, 166, 165, 163, 162, 159`).

## 8. `matches_recent.parquet` (~1.43 MB)
Recent `2025–2026` PDC/WC match log powering player form sparklines and recent-results tables on `inthegame.blog`.

---

## 9. `player_doubles.parquet` (2,090 rows, ~41.8 KB)
Per-double-bed attempt shares, winning checkout shares, and Empirical-Bayes hit rates for the WC 2027 field + Top 150 active pros (`189` players) plus `_tour_avg` baseline across all 11 beds (`D20`, `D16`, `D10`, `D8`, `D12`, `D18`, `D4`, `D6`, `D14`, `Bull`, `Other`), powering the heat-mapped SVG dartboard double ring and live Winning Double calculators.

| Column | Type | Description |
|---|---|---|
| `player_key` | string | Canonical player key (or `"_tour_avg"` for tour baseline) |
| `double_bed`, `bed_color` | string | Double bed (`"D20"`..`"Bull"`, `"Other"`) and dartboard colour (`"Red"`, `"Green"`, `"Mixed"`) |
| `n_attempts`, `n_hits` | int32 | Direct double-bed visits & 1-visit checkouts |
| `hit_rate_eb` | double | EB-shrunk 1-visit conversion rate (`prior_n = 15` toward tour bed rate) |
| `attempt_share`, `hit_share` | double | Share of player's direct double-bed attempts & EB-shrunk share of winning checkouts on this bed (`0..1`) |

---

## 10. `player_checkouts.parquet` (26,959 rows, ~164.6 KB)
Compact player-specific checkout & setup tendencies (`score_rem` `2..170` excluding bogeys + `171..220` setup zone where `n_visits >= 3`) for the WC 2027 field + Top 150 active pros (`189` players), plus a complete `_tour_avg` baseline across all `212` valid scores `2..220`.

| Column | Type | Description |
|---|---|---|
| `player_key` | string | Canonical player key (or `"_tour_avg"` for full `2..220` empirical baseline) |
| `score_rem` | int32 | Remaining score at start of visit (`2..220`, excluding bogeys `159, 162, 163, 165, 166, 168, 169`) |
| `n_visits` | int32 | Observed visits at this exact remaining score |
| `p_checkout_eb` | double | EB-shrunk 1-visit checkout probability (`prior_n = 12` toward `plogis(qlogis(tour_p) + 2.5 * finishing_cva)`; `0.0` for `171..220`) |
| `top_leave` | int32 | Most common non-bust remaining score left when not checking out (nullable) |
| `preferred_route` | string | Personalized dart route (e.g. `"T20 · S20 · D20"`, `"S12 · D20"`, `"Leave 40 (D20)"`) |

---

## 11. `wc2027_winning_double.parquet` (11 rows, ~1.9 KB)
Tournament-wide **2026/27 WC Championship-Winning Double** forecast weighted by every contender's `p_Winner` and EB `hit_share` across all 11 double beds.

| Column | Type | Description |
|---|---|---|
| `double_bed`, `bed_color` | string | Double bed (`"D20"`..`"Bull"`, `"Other"`) and colour (`"Red"`, `"Green"`, `"Mixed"`) |
| `prob`, `fair_odds` | double | Championship-winning double probability (`0..1`, sums to `1.0`) & decimal fair odds (`1 / prob`) |
| `top_driver` | string | Contender contributing the largest probability mass to that double bed |
