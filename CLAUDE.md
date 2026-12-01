# CLAUDE.md — darts

R package for professional darts analytics, visit-by-visit play-by-play metrics,
multi-dimensional player ratings, exact + Monte Carlo match probabilities, and
PDC World Darts Championship simulation for In The Game (ITG).

## Repo topology & git workflow

- **Single repo** (`peteowen1/darts`), `dev` for development, `main` via reviewed PR.
- Data files (`*.parquet`, `*.rds`, `data-raw/raw/`, `data-raw/cache/`, `data-raw/output/`)
  are gitignored and published via GitHub Releases / Cloudflare R2 (`darts/*`).
- Never automate around bot protection (e.g., DartsOrakel Cloudflare challenge).
  Use clean public endpoints: DartConnect TV/Recap, Mastercaller, official PDC web API,
  DartsRankings, Wikipedia draws, and `oddsdata` (Betfair / Sportsbet).

## Package modules (`R/`)

- `constants.R` — PDC WC formats, tour tier weights, API URLs, model defaults
- `utils.R` — player name normalization, canonical alias resolution, HTTP retry helpers
- `scrape_dartconnect.R` — DartConnect TV archive/events/matches + Recap visit-by-visit PBP
- `scrape_mastercaller.R` — Mastercaller TV majors & Euro Tour match results + 3DA
- `scrape_pdc.R` — official PDC participants/tournaments API, DartsRankings OoM, WC draw parser
- `pbp_metrics.R` — visit-by-visit scoring (First-9, >170 avg, 180/140+/100+ rates) & finishing (checkout %, CVA)
- `player_ratings.R` — time-decayed shrinkage skill estimates, dynamic leg-aware Elo, hold/break model
- `simulate_match.R` — exact DP & vectorized MC leg/set/visit match engines
- `simulate_tournament.R` — 128-player WC bracket simulator (supports live-state locking)
- `export_itg.R` — ITG / R2 parquet export (strict JS-safe types: int32/double, no accidental int64)

## Pipeline (`data-raw/`)

1. `01_scrape_dartconnect.R` — PDC events, completed matches, and visit-by-visit PBP
2. `02_scrape_majors_and_draw.R` — Mastercaller PDC TV majors + PDC API + DartsRankings + 2026/27 WC draw + Betfair odds
3. `03_build_metrics_and_ratings.R` — PBP metrics, time-decayed player skills, Elo, out-of-sample & market validation
4. `04_simulate_wc2027.R` — 50,000+ MC tournament simulations + exact R1 matchup probs + market comparison
5. `05_export_itg.R` — R2-ready parquets (`darts/ratings.parquet`, `darts/wc2027_simulation.parquet`, etc.)

## Editorial & Research Registry

- Keep `docs/blog-ideas-registry.md` updated whenever modeling audits, PBP physics checks,
  or tournament simulations surface compelling empirical findings for **In The Game (ITG)**
  (include exact sample sizes, metrics, visual ideas, and reproducible script/parquet sources;
  never publish raw Betfair Historical Data).

## Dev commands

```r
devtools::document()
devtools::test()
devtools::check()
```
