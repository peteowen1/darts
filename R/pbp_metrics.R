#' Visit-by-Visit & Leg-Level Darts Play-by-Play Metrics
#'
#' Computes granular scoring, finishing (Checkout Value Added / CVA), and
#' leg-hold/break metrics from DartConnect visit-by-visit and leg-level tables.
#'
#' @name pbp-metrics
NULL

#' Fit an empirical baseline checkout probability curve by starting score
#'
#' Estimates P(finish in a single 3-dart visit | `score_before`) across all
#' finishable scores (`2..170`, excluding bogeys) using Empirical Bayes
#' shrinkage toward score-band means so rare scores (e.g., 167, 158) stay smooth.
#'
#' @param visits Tibble of visits from [dc_match_pbp()].
#' @param prior_n Shrinkage strength (pseudo-attempts toward band mean).
#' @return A tibble with columns `score_before`, `band`, `attempts`, `hits`,
#'   `raw_prob`, `exp_checkout_prob`.
#' @export
fit_checkout_curve <- function(visits, prior_n = 25) {
  att <- visits |>
    dplyr::filter(is_checkout_attempt, !is.na(score_before),
                  score_before >= 2L, score_before <= 170L,
                  !(score_before %in% BOGEY_SCORES)) |>
    dplyr::mutate(band = checkout_score_band(score_before))

  if (nrow(att) == 0L) {
    return(default_checkout_curve())
  }

  band_rates <- att |>
    dplyr::group_by(band) |>
    dplyr::summarise(
      band_attempts = dplyr::n(),
      band_hits = sum(is_checkout, na.rm = TRUE),
      band_prob = (band_hits + 1) / (band_attempts + 2),
      .groups = "drop"
    )

  score_rates <- att |>
    dplyr::group_by(score_before, band) |>
    dplyr::summarise(
      attempts = dplyr::n(),
      hits = sum(is_checkout, na.rm = TRUE),
      .groups = "drop"
    )

  all_scores <- tibble::tibble(
    score_before = setdiff(2:170, BOGEY_SCORES),
    band = checkout_score_band(setdiff(2:170, BOGEY_SCORES))
  )

  all_scores |>
    dplyr::left_join(score_rates, by = c("score_before", "band")) |>
    dplyr::left_join(band_rates, by = "band") |>
    dplyr::mutate(
      attempts = dplyr::coalesce(attempts, 0L),
      hits = dplyr::coalesce(hits, 0L),
      band_prob = dplyr::coalesce(band_prob, default_band_prob(band)),
      raw_prob = dplyr::if_else(attempts > 0L, hits / attempts, NA_real_),
      exp_checkout_prob = (hits + prior_n * band_prob) / (attempts + prior_n)
    ) |>
    dplyr::select(score_before, band, attempts, hits, raw_prob, exp_checkout_prob)
}

#' Map finishable scores (2..170) to structured checkout bands
#' @keywords internal
checkout_score_band <- function(score) {
  dplyr::case_when(
    score %in% c(40L, 32L, 36L, 24L, 16L, 20L, 8L, 4L, 2L) ~ "01_fav_double",
    score <= 40L & score %% 2L == 0L ~ "02_other_even_le40",
    score <= 40L & score %% 2L == 1L ~ "03_odd_le40",
    score == 50L ~ "04_bull_50",
    score <= 60L ~ "05_41_60",
    score <= 80L ~ "06_61_80",
    score <= 100L ~ "07_81_100",
    score <= 120L ~ "08_101_120",
    score <= 140L ~ "09_121_140",
    score <= 160L ~ "10_141_160",
    TRUE ~ "11_161_170"
  )
}

#' Fallback pro checkout probabilities by band when no PBP is loaded
#' @keywords internal
default_band_prob <- function(band) {
  lut <- c(
    "01_fav_double" = 0.68,
    "02_other_even_le40" = 0.62,
    "03_odd_le40" = 0.54,
    "04_bull_50" = 0.45,
    "05_41_60" = 0.46,
    "06_61_80" = 0.36,
    "07_81_100" = 0.24,
    "08_101_120" = 0.14,
    "09_121_140" = 0.08,
    "10_141_160" = 0.04,
    "11_161_170" = 0.02
  )
  unname(lut[band])
}

#' Default checkout curve fallback
#' @keywords internal
default_checkout_curve <- function() {
  sc <- setdiff(2:170, BOGEY_SCORES)
  b <- checkout_score_band(sc)
  tibble::tibble(
    score_before = sc,
    band = b,
    attempts = 0L,
    hits = 0L,
    raw_prob = NA_real_,
    exp_checkout_prob = default_band_prob(b)
  )
}

#' Compute per-player-match PBP metrics from visits and legs
#'
#' Produces one row per `(match_id, player_key)` with:
#' - **Scoring**: `first9_avg`, `scoring_avg` (>170), `scoring_sd`, `rate_180`,
#'   `rate_140_plus`, `rate_100_plus`, `n_scoring_visits`
#' - **Finishing**: `co_attempts`, `co_hits`, `co_pct`, `exp_co_hits`,
#'   `cva` (Checkout Value Added = actual minus expected finishes),
#'   `cva_per_attempt`, `co_pct_le40`, `co_pct_41_100`, `co_pct_ton_plus`,
#'   `avg_co_darts`
#' - **Leg mechanics**: `legs_played`, `legs_won`, `legs_started`, `holds`,
#'   `legs_received`, `breaks`, `avg_darts_won`, `rate_12_darter`, `rate_15_darter`
#'
#' @param visits Tibble of visits from [dc_match_pbp()].
#' @param legs Tibble of legs from [dc_match_pbp()].
#' @param checkout_curve Optional curve from [fit_checkout_curve()]; if `NULL`,
#'   fitted directly from `visits`.
#' @return A tibble with one row per `(match_id, player_key)`.
#' @export
compute_match_pbp_metrics <- function(visits, legs = NULL, checkout_curve = NULL) {
  if (nrow(visits) == 0L) return(tibble::tibble())
  if (is.null(checkout_curve)) {
    checkout_curve <- fit_checkout_curve(visits)
  }

  v <- data.table::as.data.table(visits)
  cc <- data.table::as.data.table(checkout_curve[, c("score_before", "exp_checkout_prob")])
  v <- merge(v, cc, by = "score_before", all.x = TRUE, sort = FALSE)
  v[is.na(exp_checkout_prob) | !is_checkout_attempt, exp_checkout_prob := 0]

  v_sum <- v[, .(
    player_name = player_name[1L],
    n_visits = .N,
    n_first9 = sum(turn_index <= 3L & !is.na(turn_score)),
    sum_first9 = sum(turn_score[turn_index <= 3L], na.rm = TRUE),
    n_scoring_visits = sum(!is.na(score_before) & score_before > 170L & !is.na(turn_score)),
    sum_scoring = sum(turn_score[!is.na(score_before) & score_before > 170L], na.rm = TRUE),
    scoring_sd = {
      sc <- turn_score[!is.na(score_before) & score_before > 170L & !is.na(turn_score)]
      if (length(sc) >= 2L) stats::sd(sc) else NA_real_
    },
    n_180 = sum(is_180 & score_before > 170L, na.rm = TRUE),
    n_140_plus = sum(is_140_plus & score_before > 170L, na.rm = TRUE),
    n_100_plus = sum(is_100_plus & score_before > 170L, na.rm = TRUE),
    co_attempts = sum(is_checkout_attempt, na.rm = TRUE),
    co_hits = sum(is_checkout & is_checkout_attempt, na.rm = TRUE),
    exp_co_hits = sum(exp_checkout_prob[is_checkout_attempt == TRUE], na.rm = TRUE),
    co_att_le40 = sum(is_checkout_attempt & score_before <= 40L, na.rm = TRUE),
    co_hit_le40 = sum(is_checkout & is_checkout_attempt & score_before <= 40L, na.rm = TRUE),
    co_att_41_100 = sum(is_checkout_attempt & score_before >= 41L & score_before <= 100L, na.rm = TRUE),
    co_hit_41_100 = sum(is_checkout & is_checkout_attempt & score_before >= 41L & score_before <= 100L, na.rm = TRUE),
    co_att_ton = sum(is_checkout_attempt & score_before > 100L, na.rm = TRUE),
    co_hit_ton = sum(is_checkout & is_checkout_attempt & score_before > 100L, na.rm = TRUE),
    sum_co_darts = sum(checkout_darts[is_checkout == TRUE], na.rm = TRUE),
    n_co_darts = sum(is_checkout == TRUE & !is.na(checkout_darts)),
    total_points = sum(turn_score, na.rm = TRUE),
    total_darts = sum(darts_in_visit, na.rm = TRUE)
  ), by = .(match_id, player_key)]

  v_sum[, `:=`(
    first9_avg = data.table::fifelse(n_first9 > 0L, sum_first9 / n_first9, NA_real_),
    scoring_avg = data.table::fifelse(n_scoring_visits > 0L, sum_scoring / n_scoring_visits, NA_real_),
    pbp_3da = data.table::fifelse(total_darts > 0L, 3 * total_points / total_darts, NA_real_),
    rate_180 = data.table::fifelse(n_scoring_visits > 0L, n_180 / n_scoring_visits, NA_real_),
    rate_140_plus = data.table::fifelse(n_scoring_visits > 0L, n_140_plus / n_scoring_visits, NA_real_),
    rate_100_plus = data.table::fifelse(n_scoring_visits > 0L, n_100_plus / n_scoring_visits, NA_real_),
    co_pct = data.table::fifelse(co_attempts > 0L, co_hits / co_attempts, NA_real_),
    cva = co_hits - exp_co_hits,
    cva_per_attempt = data.table::fifelse(co_attempts > 0L, (co_hits - exp_co_hits) / co_attempts, NA_real_),
    co_pct_le40 = data.table::fifelse(co_att_le40 > 0L, co_hit_le40 / co_att_le40, NA_real_),
    co_pct_41_100 = data.table::fifelse(co_att_41_100 > 0L, co_hit_41_100 / co_att_41_100, NA_real_),
    co_pct_ton_plus = data.table::fifelse(co_att_ton > 0L, co_hit_ton / co_att_ton, NA_real_),
    avg_co_darts = data.table::fifelse(n_co_darts > 0L, sum_co_darts / n_co_darts, NA_real_)
  )]

  if (!is.null(legs) && nrow(legs) > 0L) {
    lg <- data.table::as.data.table(legs)
    # Build long player-leg table (home + away)
    lg_home <- lg[, .(
      match_id,
      player_key = p1_key,
      started = starting_side == "home",
      won = winner_side == "home",
      darts_won = data.table::fifelse(winner_side == "home", as.numeric(winner_darts), NA_real_)
    )]
    lg_away <- lg[, .(
      match_id,
      player_key = p2_key,
      started = starting_side == "away",
      won = winner_side == "away",
      darts_won = data.table::fifelse(winner_side == "away", as.numeric(winner_darts), NA_real_)
    )]
    lg_long <- data.table::rbindlist(list(lg_home, lg_away))
    lg_sum <- lg_long[, .(
      legs_played = .N,
      legs_won = sum(won, na.rm = TRUE),
      legs_started = sum(started, na.rm = TRUE),
      holds = sum(started & won, na.rm = TRUE),
      legs_received = sum(!started, na.rm = TRUE),
      breaks = sum(!started & won, na.rm = TRUE),
      avg_darts_won = if (any(!is.na(darts_won))) mean(darts_won, na.rm = TRUE) else NA_real_,
      n_12_darter = sum(darts_won <= 12, na.rm = TRUE),
      n_15_darter = sum(darts_won <= 15, na.rm = TRUE)
    ), by = .(match_id, player_key)]
    lg_sum[, `:=`(
      hold_rate = data.table::fifelse(legs_started > 0L, holds / legs_started, NA_real_),
      break_rate = data.table::fifelse(legs_received > 0L, breaks / legs_received, NA_real_),
      rate_12_darter = data.table::fifelse(legs_won > 0L, n_12_darter / legs_won, NA_real_),
      rate_15_darter = data.table::fifelse(legs_won > 0L, n_15_darter / legs_won, NA_real_)
    )]
    v_sum <- merge(v_sum, lg_sum, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)
  }

  tibble::as_tibble(v_sum)
}
