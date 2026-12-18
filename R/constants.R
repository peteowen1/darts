#' Package constants and PDC tournament format specifications
#'
#' @keywords internal
#' @name darts-constants
NULL

# Endpoints
DC_TV_BASE <- "https://tv.dartconnect.com"
DC_RECAP_BASE <- "https://recap.dartconnect.com"
MC_BASE <- "https://mastercaller.com"
PDC_PARTICIPANTS_URL <- "https://participants.darts.web.gc.pdcservices.co.uk/v2/"
PDC_TOURNAMENTS_URL <- "https://tournaments.darts.web.gc.pdcservices.co.uk/v2/"
DARTSRANKINGS_URL <- "https://www.dartsrankings.com/"
DEFAULT_USER_AGENT <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"

#' PDC World Darts Championship 2026/27 format by round
#'
#' 128-player bracket (Round 1 = L128 through Round 7 = Final).
#' Sets are best of 5 legs (first to 3 legs). From Round 2 onwards, the
#' deciding set requires winning by 2 clear legs with a sudden-death leg at 5-5.
#'
#' @return A tibble with columns `round`, `round_name`, `best_of_sets`,
#'   `first_to_sets`, `first_to_legs`, `tiebreak_deciding_set`, `sudden_death_at`.
#' @export
wc_format_2027 <- function() {
  tibble::tibble(
    round = 1:7,
    round_name = c("R1", "R2", "R3", "R4", "QF", "SF", "F"),
    stage_label = c("L128", "L64", "L32", "L16", "QF", "SF", "Final"),
    best_of_sets = c(5L, 5L, 7L, 7L, 9L, 11L, 13L),
    first_to_sets = c(3L, 3L, 4L, 4L, 5L, 6L, 7L),
    first_to_legs = rep(3L, 7),
    tiebreak_deciding_set = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
    sudden_death_at = c(NA_integer_, 5L, 5L, 5L, 5L, 5L, 5L)
  )
}

#' PDC TV Major tournament slugs on Mastercaller
#'
#' @return Named character vector mapping Mastercaller slug to tour tier.
#' @export
mc_pdc_major_slugs <- function() {
  c(
    "pdc-world-championship" = "major_tv",
    "premier-league" = "major_tv",
    "world-matchplay" = "major_tv",
    "world-grand-prix" = "major_tv",
    "grand-slam-of-darts" = "major_tv",
    "uk-open" = "major_tv",
    "players-championship-finals" = "major_tv",
    "european-championship" = "major_tv",
    "the-masters" = "major_tv",
    "world-series-of-darts-finals" = "major_tv"
  )
}

# Modeling defaults
DARTS_DEFAULTS <- list(
  # Exponential decay half-life in days (empirically optimal on 2026 OOS stage/WC)
  half_life_days = 150,
  # Empirical within-player Double-In Double-Out (World Grand Prix) 3DA offset (+7.8 pts)
  dido_tournaments = c("world-grand-prix"),
  dido_avg_offset = 7.8,
  # Empirical Bayes shrinkage prior strength (effective legs / visits)
  prior_legs_avg = 60,
  prior_visits_scoring = 250,
  prior_visits_180 = 180,
  prior_visits_140p = 80,
  prior_visits_100p = 50,
  # Empirically optimal across 309,253 OOS 2024-2026 PBP checkout attempts (NLL/att min at n0=100)
  prior_attempts_checkout = 100,
  # Baseline leg hold advantage (in log-odds) when equal players meet:
  # ~0.58-0.62 hold rate in pro darts -> logit(0.60) ~= 0.405
  base_hold_logit = 0.405,
  # Elo defaults
  elo_start = 1500,
  elo_k_base = 24,
  elo_scale = 400,
  # Tour tier 3DA priors (calibrated on 2024-2026 strict WF OOS vs Betfair Close:
  # avoids dragging 75-85%-win-rate regional/Dev Tour qualifiers 4-5 pts below
  # true stage level while keeping Pro Tour tiers anchored)
  tier_prior_3da = c(
    major_tv = 93.0,
    euro_tour = 91.5,
    players_championship = 90.0,
    qualifier = 85.0,
    challenge_tour = 85.0,
    development_tour = 84.5,
    womens_series = 77.5,
    regional = 84.0,
    other = 83.5
  ),
  # Cross-tier epistemic transfer SD (3DA pts) added in quadrature via
  # (1 - pro_connectivity)^2 into rating_sd: 0 for connected Pro Tour regulars,
  # +4.0 pts for zero-Pro-Tour regional/Dev qualifiers (-71 bps LL on 1-15 Pro
  # Tour OOS matches across 2024-2026 Betfair Closing, zero Tour-vs-Tour drift)
  cross_tier_rating_sd = 4.0,
  tier_stage_weight = c(
    major_tv = 1.40,
    euro_tour = 1.20,
    players_championship = 1.00,
    qualifier = 0.85,
    challenge_tour = 0.80,
    development_tour = 0.75,
    womens_series = 0.75,
    regional = 0.70,
    other = 0.65
  )
)

# Bogey scores in 501 (cannot be finished in 3 darts)
BOGEY_SCORES <- c(169L, 168L, 166L, 165L, 163L, 162L, 159L)
