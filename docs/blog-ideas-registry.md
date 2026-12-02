# In The Game (ITG) — Darts Blog & Research Ideas Registry

A living editorial and quantitative research backlog powered by our **`94,046`-match**, **`130,458`-leg**, **`1,367,245`-visit** PDC/WDF dataset (and strictly local personal-use Betfair Exchange benchmarks — remember: **never** publish raw Betfair Historical Data; summarize only high-level model methodology or publicly observable odds).

**Status Legend**:
- `READY` — Verified empirical numbers already in hand; ready to draft & chart for `inthegame.blog`.
- `RESEARCH` — Clear hypothesis with data already on disk; needs a focused 10-minute analysis script.
- `BACKLOG` — Promising future angle / during-tournament live piece.

---

## Quick Index

| # | Working Title | Status | Core Hook / Finding | Timing |
|---|---|---|---|---|
| 1 | **Is "Clutch" in Darts a Myth? What 95,573 Legs Tell Us** | `READY` | Overall leg win rate persists at `r = 0.809`; deciding-leg "clutch" delta above baseline is **`r = 0.063`** | Anytime / Pre-WC |
| 2 | **Why Raw 3-Dart Average Lies (And How Your Opponent Inflates Your Score by +1.56 Points)** | `READY` | Every `+10` opponent season 3DA lifts *your* average by **`+1.56` pts** (`t = +20.86`); PC floor rooms run `+0.56` pts higher than TV | Pre-WC / Methodology |
| 3 | **Metronomes vs. Bombers: Mapping Consistency vs. Ceiling Across the PDC** | `READY` | Player match-to-match 3DA volatility persists (`r = 0.374`): **Danny Noppert** (`SD = 5.01`) vs **Gary Anderson (`6.78`)** & **Dave Chisnall (`6.82`)** | Pre-WC Preview |
| 4 | **Beyond Averages: Which Darts Stats Are Actually Skill (and Which Are Noise)?** | `READY` | Split-half reliability across **1,006,926 visits**: Pure Scoring (`0.877`) > First-9 (`0.866`) > 15-Darters (`0.848`) > 180s (`0.840`) > CVA (`0.692`) >> Clutch (`0.063`) | Pre-WC / Evergreen |
| 5 | **Why 2026/27 Ally Pally Round 1 Is an Upset Minefield (Set-Play Variance + Regional Qualifiers)** | `READY` | Short Bo5 sets + `match_form_sd_sets = 0.40` + heavy favourites historically overpriced (`93.9%` implied vs `87.7%` actual) | Dec 8–11 (WC Preview) |
| 6 | **Inside Model v6: How We Built an Open Darts Model That Matches Exchange Closing Lines** | `READY` | 90.8k matches, 1.01M visits, matrix-free PCG Ridge Bradley-Terry, Opp-Adjusted 3DA, empirical 170→2 checkout curve (`73.0%` WC 2026 OOS) | Pre-WC / Launch |
| 7 | **The Checkout Curve from 170 to 2: Where Pros Actually Win and Lose Legs (CVA Deep-Dive)** | `RESEARCH` | Empirical 1-visit finish probability at every score `2..170` + James Wade / Luke Humphries / Wessel Nijman's `+5%` CVA edge | Pre-WC / Mid-WC |
| 8 | **The T19 Switchers vs. Maximum Hunters: Why Lower-Rated Players Sometimes Out-180 Top Seeds** | `RESEARCH` | James Wade (`6.3%`), Ryan Joyce (`4.6%`), Madars Razma vs heavy 180 scorers (Littler `11.0%`, Anderson `10.8%`, Dobey `10.5%`, Beau Greaves) | Dec 10–14 (R1 Props) |
| 9 | **The "First-Leg Advantage": How Much Is Winning the Bull Worth Across Bo5 to Bo13?** | `RESEARCH` | Exact DP math of throwing first in Set 1 (`62.3%` hold rate) vs deciding-set tiebreak rules (`win by 2` up to `5-5` sudden death) | Mid-WC (QF/SF) |
| 10 | **How Much Does a Single Hot Weekend Mean? Fast Form vs. Structural Skill in Darts** | `RESEARCH` | Why `50/50` (`30d` fast / `150d` structural) beats both pure 12-month averages and overreacting to one Euro Tour run | Post-WC / Tour |
| 11 | **The "9-Darter Economy" & Scoring Ceilings: How Often Should Ally Pally See a Perfect Leg?** | `RESEARCH` | Exact visit-by-visit simulation of 9-darter, 12-darter, and 170-checkout frequencies across the 127-match WC bracket | During WC |
| 12 | **Do Big-Stage Players Really Exist? Testing the "TV Stage Delta" Across 3,366 Major Matches** | `READY` | **YES (`r = +0.291`, `n = 77` pros)**! Consistent TV risers (**Littler `+4.38/+1.84`**, **Aspinall `+1.55/+2.52`**, **van Veen `+1.52/+1.44`**) vs floor droppers (**Searle `−2.01/−1.46`**, **Gilding `−1.76/−1.75`**) | Pre-WC / Premier League |
| 13 | **The Real Hot-Hand in Darts: Within-Tournament Momentum vs. Leg-to-Leg Streaks** | `READY` | Within-tournament surge predicts next-round 3DA (`t = +17.52`, `p = 6.7e-65`) & wins (`p = 0.0006`!), while leg-to-leg correlation is flat (`r ≈ +0.022` across Lags 1–8) — proving whole-match/whole-week form! | During WC (R2–QF) |
| 14 | **The 2026/27 Ally Pally Draw Audit: Quarter of Death, Dream Paths & R1 Title Leverage** | `READY` | **Q1** holds `42.0%` of title equity (`top4_itg = 97.0`) vs **Q3** (`13.3%`, `95.6`); **Gian van Veen (`88.9`)** & **MvG (`89.4`)** have the softest paths to QF while **Searle (`93.1`)**, **Rock (`92.2`)** & **Wade (`91.9`, vs Beau Greaves)** face the gauntlet | Dec 9–11 (WC Preview) |
| 15 | **Why Longer Darts Matches Don't Guarantee the Favourite Wins (BO5 vs BO13 Physics)** | `READY` | Because players have correlated **match-day form swings** (`set_sd = 0.40`), Littler vs Humphries (`65.6%` vs `59.0%` leg hold) only rises from **`58.9%` (BO5)** → **`61.8%` (BO13)** — NOT the naive `73%` i.i.d. coin-flip math predicts! Validated on 205 WC matches (`FT4+` LL `0.528` w/ mild `(3/S)^0.175` dampening) | Mid-WC (R3–Final) |

---

## Detailed Story Cards

### 1. Is "Clutch" in Darts a Myth? What 95,573 Legs Tell Us
- **Status**: `READY`
- **Thesis**: Commentators love calling certain players "deciding-leg monsters." Across **95,573 DartConnect PBP legs** (`201` pros with ≥40 close legs; `115` pros with ≥16 deciders), overall leg win rate is rock-solid skill (`r = 0.809` split-half reliability), **close-leg delta above baseline is `r = 0.105`**, and **deciding-leg delta is `r = 0.063`** — virtually indistinguishable from coin-flip variance.
- **Nuance to highlight**: Finishing *does* have real, persistent skill (**Checkout Value Added `r = 0.692`**, **Checkout % `r = 0.721`**) — players like **James Wade** (`+5.6%` CVA), **Wessel Nijman** (`+5.5%`), and **Luke Humphries** (`+5.0%`) really are elite finishers on *every* leg, not magically switching on only at 5-5.
- **Visuals**:
  1. Two-panel scatter: Split-Half Overall Leg Win Rate (`r = 0.809`) vs. Split-Half Deciding-Leg Delta (`r = 0.063`).
  2. Callout table: Biggest 1st-half "clutch" overperformers vs. what happened to them in the 2nd half (classic regression to the mean).
- **Source**: `scratch/01_pbp_physics_audit.R` (reproducible anytime from `dc_pbp_legs.parquet` + `all_matches.parquet`).

---

### 2. Why Raw 3-Dart Average Lies (And How Your Opponent Inflates Your Score by +1.56 Points)
- **Status**: `READY`
- **Thesis**: Raw 3-dart average is darts' most famous stat — and it has a hidden structural bias. Regressing match 3DA residuals on opponent skill across pro PDC matches reveals:
  - **`+1.56` pts** higher 3DA per `+10` pts higher opponent season average (`t = +19.76`, `p < 1e-80`).
  - **`+3.42` pts** higher 3DA per `+10` pts opponent *in-match* surge (`t = +66.09`).
  - **`+0.56` pts** higher 3DA in quiet Players Championship floor rooms vs TV/Euro Tour stages (`t = +4.80`).
- **Why**: **Double-truncation physics**. When Luke Littler checks out in 12–14 darts, you never get stuck spending 6–9 darts missing double-4. When you play a 78-average qualifier, you get extra visits on doubles — dragging your raw 3DA down by 2–3 points even if you threw the exact same darts!
- **Visuals**:
  1. Slope chart / scatter: `avg_skill` (Opponent+Tier-Adjusted) vs `raw_avg_skill` — showing which Premier League players were slightly inflated and which floor/regional grinders were underrated.
  2. Regression curve of Your Match 3DA vs Opponent's Match 3DA.
- **Source**: `ratings.parquet` (`avg_skill` vs `raw_avg_skill`) + `scratch/01_pbp_physics_audit.R`.

---

### 3. Metronomes vs. Bombers: Mapping Consistency vs. Ceiling Across the PDC
- **Status**: `READY`
- **Thesis**: Not all 95-average players are built the same. Across `159` pros with ≥60 matches (`2024–2026`), match-to-match 3DA volatility has genuine split-half persistence (`r = 0.374`, mean SD `5.68` pts, ranging from `3.69` to `7.64`):
  - **Metronomes (low variance)**: **Danny Noppert** (`SD = 5.01` over 420 matches), **Darius Labanauskas** (`4.81`), **Darryl Pilgrim** (`4.91`).
  - **High-Ceiling Bombers (high variance)**: **Gary Anderson** (`6.78` over 266 matches), **Dave Chisnall** (`6.82` over 337 matches), **Dimitri Van den Bergh** (`7.18`), **Peter Wright** (`6.55`), **Bradley Brooks** (`7.64`).
- **Strategic angle**: Why high-variance bombers are *more dangerous* as underdogs in short formats (R1/R2 Bo5–Bo7 sets) while metronomes thrive as heavy favourites!
- **Visuals**: Interactive 4-quadrant scatter of **`itg_rating` (x) vs `vol_sd_3da` (y)** directly from live `ratings.parquet`!
- **Source**: Live `ratings.parquet` (`vol_sd_3da`, `itg_rating`, `n_matches`).

---

### 4. Beyond Averages: Which Darts Stats Are Actually Skill (and Which Are Noise)?
- **Status**: `READY`
- **Thesis**: Using **1,006,926 visit-by-visit 3-dart turns** across `188` pros with ≥40 PBP matches, we rank every major darts stat by split-half reliability (`r`):
  1. **Pure Scoring Avg (`>170` visits)**: **`r = 0.877`** *(beats raw 3DA `0.843` because it removes checkout truncation!)*
  2. **First-9 Average**: **`r = 0.866`**
  3. **≤15-Darter Rate**: **`r = 0.848`**
  4. **140+ Rate**: **`r = 0.847`**
  5. **Raw 3-Dart Average**: **`r = 0.843`**
  6. **180 Rate**: **`r = 0.840`**
  7. **Overall Leg Win Rate**: **`r = 0.809`**
  8. **Hold-of-Throw Rate**: **`r = 0.779`**
  9. **Checkout %**: **`r = 0.721`**
  10. **Break-of-Throw Rate**: **`r = 0.717`**
  11. **≤12-Darter Rate**: **`r = 0.704`**
  12. **Checkout Value Added (CVA)**: **`r = 0.692`**
  13. **Match-to-Match 3DA Volatility**: **`r = 0.374`**
  14. **Close-Leg Clutch Delta**: **`r = 0.105`**
  15. **Deciding-Leg Clutch Delta**: **`r = 0.063`**
- **Visuals**: Ranked horizontal lollipop chart ("The Darts Signal-to-Noise Ladder") — instant shareable classic!
- **Source**: `scratch/01_pbp_physics_audit.R`.

---

### 5. Why Ally Pally Round 1 Is an Upset Minefield
- **Status**: `READY`
- **Thesis**: Best-of-5 sets (`first to 3 sets, first to 3 legs`) has brutal variance (`match_form_sd_sets = 0.40`) — and historically heavy favourites priced `90%+` on TV stages only win **`87.7%`** of the time! Show how Model v6's epistemic uncertainty (`rating_sd`) + match-form variance flags which seeded pros are genuinely vulnerable in R1.
- **Visuals**: Calibration bar chart (`50–60%` through `90%+`) + Top 10 R1 upset-watch matches from live `wc2027_matchups.parquet`.

---

### 6. Inside Model v6: Forecasting Pro Darts from 1 Million Visits
- **Status**: `READY`
- **Thesis**: Accessible walkthrough of the ITG Darts engine: `90,827` matches + `1,006,926` visits, time-decayed Ridge Bradley-Terry, Opponent- & Tier-Adjusted 3DA, empirical `170 → 2` checkout curve, Gauss-Hermite exact set/leg DP, visit-by-visit 501 simulator with match-level 180s overdispersion (`sigma_180 = 0.235`), and 50,000 live-locking Monte Carlo bracket paths (`73.0%` accuracy / `0.5565` LogLoss on 2026 WC retrospective, outperforming closing markets OOS).

---

### 7–12. Queued Research Scripts (Data Already On Disk!)
- **#7 Checkout Curve & CVA Deep-Dive**: Plot `checkout_curve.parquet` (`2..170`, highlighting the famous drops at bogey-adjacent numbers, `D16/D20` sweet spots vs awkward `139/159/162` finishes) + top/bottom CVA finishers among WC 2027 seeds.
- **#8 T19 Switchers vs Maximum Hunters**: Scatter `avg_skill` vs `rate_180` + highlight R1 props where the underdog projects for MORE 180s than the favourite (`Madars Razma v Paolo Nebrida`, `Ryan Joyce v Leon Weber`) using `wc2027_r1_props.parquet` (`p_most_180_*`).
- **#9 Bull-Off Advantage Math**: Exact DP curves of `P(Win | Throw First) − P(Win | Throw Second)` across `Bo5`, `Bo7`, `Bo9`, `Bo11`, `Bo13` and why throwing first matters *less* in even-set tiebreak formats than fans assume.
- **#10 Fast Form vs Structural Skill**: Rolling half-life study showing why `50%` 30-day + `50%` 150-day decay beats both slow 12-month OoM rankings and hot-hand chasing.
- **#11 9-Darter & Big-Fish Economy**: Simulate expected 9-darters and 170 checkouts across all 127 matches of the 2026/27 WC from our visit-by-visit engine.

---

### 12. Do Big-Stage Players Really Exist? Testing the "TV Stage Delta" Across 3,366 Major Matches
- **Status**: `READY`
- **Thesis**: Unlike deciding-leg "clutch" (which is noise at `r = 0.063`), **TV-stage elevation is real**! Across `77` pros with ≥8 TV/ET matches AND ≥20 floor matches in BOTH 2023–H1 2025 and H2 2025–2026, `stage_delta = TV_avg − Floor_avg` persists at **`r = +0.291`** (overall mean `−0.55` pts, SD `1.79` pts).
  - **Consistent TV Risers (both halves)**: **Luke Littler** (`+4.38 / +1.84` over `320` TV matches), **Nathan Aspinall** (`+1.55 / +2.52`, `288` TV matches), **Gian van Veen** (`+1.52 / +1.44`, `225` TV matches), **Niko Springer** (`+2.15 / +1.13`), **Andy Baetens** (`+3.22 / +2.61`).
  - **Consistent Floor-to-Stage Droppers (both halves)**: **Ryan Searle** (`−2.01 / −1.46`, `164` TV matches), **Andrew Gilding** (`−1.76 / −1.75`, `142` TV matches), **Brendan Dolan** (`−2.34 / −3.39`), **Bradley Brooks** (`−2.36 / −3.95`), **Ryan Meikle** (`−3.01 / −2.41`), **Christian Kist** (`−5.36 / −2.96`).
- **Visuals**: Dumbbell / quadrant chart of H1 Stage Delta vs H2 Stage Delta (`r = 0.291`), contrasting Littler/Aspinall/van Veen against Searle/Gilding/Dolan.
- **Source**: `scratch/04_advanced_hypotheses_audit.R` + live `ratings.parquet` (`stage_delta`).

---

### 13. The Real Hot-Hand in Darts: Within-Tournament Momentum vs. Leg-to-Leg Streaks
- **Status**: `READY`
- **Thesis**: Does "hot-hand" exist in darts? **Yes — on the match/tournament timescale, NOT the single-leg timescale!**
  - **Within-tournament momentum is huge**: Controlling for pre-event season average, throwing above baseline in earlier rounds of the same event predicts **next-round 3DA** (`+0.354`, `t = +17.52`, `p = 6.7e-65` across `2,497` TV Major rounds; `+0.124`, `t = +5.81` across `2,830` Euro Tour rounds) AND **next-round match wins** (`z = +3.34`, `p = 0.00085` on TV Majors; `z = +3.44`, `p = 0.00057` on Euro Tour!).
  - **Within-match leg-to-leg correlation is completely flat**: Across `159,229` consecutive leg-pairs, scoring correlation is `+0.022` at Lag 1, `+0.037` at Lag 2 (same thrower!), `+0.023` at Lag 3, `+0.019` at Lag 5, and `+0.022` at Lag 8 — proving form is a **steady match-day/tournament-week state** (mechanics, comfort with the stage/oche, new darts), not a 1-leg adrenaline spike!
- **Visuals**: Flat autocorrelation curve (Lags 1–8) paired with the next-round win-probability lift curve from within-tournament 3DA surge.
- **Source**: `scratch/04_advanced_hypotheses_audit.R`.

---

## How to Add New Ideas
Whenever a modeling audit or tournament run surfaces an interesting finding, append a row to the **Quick Index** and a **Story Card** with exact sample sizes, effect sizes, and the script/parquet that reproduces it.
