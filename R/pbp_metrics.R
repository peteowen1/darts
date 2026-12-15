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
  sb <- visits$score_before
  ca <- visits$is_checkout_attempt
  ok <- !is.na(ca) & ca & !is.na(sb) & sb >= 2L & sb <= 170L & !(sb %in% BOGEY_SCORES)
  if (!any(ok)) {
    return(default_checkout_curve())
  }
  att <- data.table::data.table(
    score_before = as.integer(sb[ok]),
    is_checkout = visits$is_checkout[ok]
  )

  all_sc <- setdiff(2:170, BOGEY_SCORES)
  all_scores <- data.table::data.table(
    score_before = all_sc,
    band = checkout_score_band(all_sc)
  )

  score_rates <- att[, .(
    attempts = .N,
    hits = sum(is_checkout, na.rm = TRUE)
  ), by = score_before]
  score_rates <- merge(all_scores, score_rates, by = "score_before", all.x = TRUE, sort = TRUE)
  score_rates[, `:=`(
    attempts = data.table::fcoalesce(attempts, 0L),
    hits = data.table::fcoalesce(hits, 0L)
  )]

  band_rates <- score_rates[attempts > 0L, .(
    band_attempts = sum(attempts),
    band_hits = sum(hits)
  ), by = band]
  band_rates[, band_prob := (band_hits + 1) / (band_attempts + 2)]

  res <- merge(score_rates, band_rates[, .(band, band_prob)], by = "band", all.x = TRUE, sort = FALSE)
  data.table::setorder(res, score_before)
  res[, `:=`(
    band_prob = data.table::fcoalesce(band_prob, default_band_prob(band)),
    raw_prob = data.table::fifelse(attempts > 0L, hits / attempts, NA_real_)
  )]
  res[, exp_checkout_prob := (hits + prior_n * band_prob) / (attempts + prior_n)]
  tibble::as_tibble(res[, .(score_before, band, attempts, hits, raw_prob, exp_checkout_prob)])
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

  # Direct O(1) score_before -> exp_checkout_prob lookup (avoids full 1.37M-row merge copy)
  exp_lut <- numeric(170L)
  cc_sc <- as.integer(checkout_curve$score_before)
  cc_ok <- !is.na(cc_sc) & cc_sc >= 1L & cc_sc <= 170L
  exp_lut[cc_sc[cc_ok]] <- as.numeric(checkout_curve$exp_checkout_prob[cc_ok])

  sb <- as.integer(visits$score_before)
  ts <- as.numeric(visits$turn_score)
  ti <- as.integer(visits$turn_index)
  co_att <- as.logical(visits$is_checkout_attempt)
  co_hit <- as.logical(visits$is_checkout)
  f_180 <- as.logical(visits$is_180)
  f_140 <- as.logical(visits$is_140_plus)
  f_100 <- as.logical(visits$is_100_plus)
  co_darts <- as.numeric(visits$checkout_darts)
  d_in_v <- as.numeric(visits$darts_in_visit)

  co_att_t <- !is.na(co_att) & co_att
  co_hit_t <- !is.na(co_hit) & co_hit
  sb_ok <- !is.na(sb)
  ts_ok <- !is.na(ts)
  ts0 <- ifelse(ts_ok, ts, 0.0)

  in_lut <- co_att_t & sb_ok & sb >= 1L & sb <= 170L
  exp_co <- numeric(length(sb))
  exp_co[in_lut] <- exp_lut[sb[in_lut]]

  m_f9 <- !is.na(ti) & ti <= 3L & ts_ok
  m_sc <- sb_ok & sb > 170L & ts_ok
  m_gt170 <- sb_ok & sb > 170L
  m_17x_t19 <- m_sc & (ts %in% c(177, 174, 171))
  m_t19 <- m_sc & (ts %in% c(177, 174, 171, 137, 134, 133, 131, 95, 57))
  m_le40 <- co_att_t & sb_ok & sb <= 40L
  m_41_100 <- co_att_t & sb_ok & sb >= 41L & sb <= 100L
  m_ton <- co_att_t & sb_ok & sb > 100L
  m_co_d <- co_hit_t & !is.na(co_darts)

  v <- data.table::data.table(
    match_id = visits$match_id,
    player_key = visits$player_key,
    player_name = visits$player_name,
    n_f9 = as.integer(m_f9),
    sum_f9 = ifelse(m_f9, ts0, 0.0),
    n_sc = as.integer(m_sc),
    sum_sc = ifelse(m_sc, ts0, 0.0),
    is_180_sc = as.integer(!is.na(f_180) & f_180 & m_gt170),
    is_140_sc = as.integer(!is.na(f_140) & f_140 & m_gt170),
    is_100_sc = as.integer(!is.na(f_100) & f_100 & m_gt170),
    is_17x_t19 = as.integer(m_17x_t19),
    is_t19 = as.integer(m_t19),
    co_att = as.integer(co_att_t),
    co_hit = as.integer(co_hit_t & co_att_t),
    exp_co = exp_co,
    co_att_le40 = as.integer(m_le40),
    co_hit_le40 = as.integer(co_hit_t & m_le40),
    co_att_41_100 = as.integer(m_41_100),
    co_hit_41_100 = as.integer(co_hit_t & m_41_100),
    co_att_ton = as.integer(m_ton),
    co_hit_ton = as.integer(co_hit_t & m_ton),
    sum_co_d = ifelse(m_co_d, co_darts, 0.0),
    n_co_d = as.integer(m_co_d),
    ts0 = ts0,
    d0 = ifelse(is.na(d_in_v), 0.0, d_in_v)
  )

  # Pure C GForce aggregation across all additive visit metrics
  v_sum <- v[, .(
    player_name = player_name[1L],
    n_visits = .N,
    n_first9 = sum(n_f9),
    sum_first9 = sum(sum_f9),
    n_scoring_visits = sum(n_sc),
    sum_scoring = sum(sum_sc),
    n_180 = sum(is_180_sc),
    n_140_plus = sum(is_140_sc),
    n_100_plus = sum(is_100_sc),
    n_17x_t19 = sum(is_17x_t19),
    n_t19 = sum(is_t19),
    co_attempts = sum(co_att),
    co_hits = sum(co_hit),
    exp_co_hits = sum(exp_co),
    co_att_le40 = sum(co_att_le40),
    co_hit_le40 = sum(co_hit_le40),
    co_att_41_100 = sum(co_att_41_100),
    co_hit_41_100 = sum(co_hit_41_100),
    co_att_ton = sum(co_att_ton),
    co_hit_ton = sum(co_hit_ton),
    sum_co_darts = sum(sum_co_d),
    n_co_darts = sum(n_co_d),
    total_points = sum(ts0),
    total_darts = sum(d0)
  ), by = .(match_id, player_key)]

  # Separate GForce C sd() on scoring visits only (avoids disabling GForce on all 22 sums above)
  sc_dt <- data.table::data.table(
    match_id = visits$match_id[m_sc],
    player_key = visits$player_key[m_sc],
    turn_score = ts[m_sc]
  )
  sc_sd <- sc_dt[, .(scoring_sd = stats::sd(turn_score)), by = .(match_id, player_key)]
  v_sum <- merge(v_sum, sc_sd, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)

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
    avg_co_darts = data.table::fifelse(n_co_darts > 0L, sum_co_darts / n_co_darts, NA_real_),
    t19_share = data.table::fifelse(n_scoring_visits > 0L, n_t19 / n_scoring_visits, NA_real_),
    t19_17x_share = data.table::fifelse(n_scoring_visits > 0L, n_17x_t19 / n_scoring_visits, NA_real_)
  )]

  # Preserve exact legacy column order, appending T19 cover-shot metrics at end
  data.table::setcolorder(v_sum, c(
    "match_id", "player_key", "player_name", "n_visits",
    "n_first9", "sum_first9", "n_scoring_visits", "sum_scoring", "scoring_sd",
    "n_180", "n_140_plus", "n_100_plus",
    "co_attempts", "co_hits", "exp_co_hits",
    "co_att_le40", "co_hit_le40", "co_att_41_100", "co_hit_41_100", "co_att_ton", "co_hit_ton",
    "sum_co_darts", "n_co_darts", "total_points", "total_darts",
    "first9_avg", "scoring_avg", "pbp_3da",
    "rate_180", "rate_140_plus", "rate_100_plus",
    "co_pct", "cva", "cva_per_attempt", "co_pct_le40", "co_pct_41_100", "co_pct_ton_plus", "avg_co_darts",
    "n_17x_t19", "n_t19", "t19_share", "t19_17x_share"
  ))

  if (!is.null(legs) && nrow(legs) > 0L) {
    lg <- data.table::as.data.table(legs)
    w_home <- lg$winner_side == "home"
    w_away <- lg$winner_side == "away"
    wd <- as.numeric(lg$winner_darts)
    lg_home <- data.table::data.table(
      match_id = lg$match_id,
      player_key = lg$p1_key,
      started = lg$starting_side == "home",
      won = w_home,
      darts_won = ifelse(w_home, wd, NA_real_)
    )
    lg_away <- data.table::data.table(
      match_id = lg$match_id,
      player_key = lg$p2_key,
      started = lg$starting_side == "away",
      won = w_away,
      darts_won = ifelse(w_away, wd, NA_real_)
    )
    lg_long <- data.table::rbindlist(list(lg_home, lg_away))
    lg_long[, `:=`(
      st_i = as.integer(!is.na(started) & started),
      wn_i = as.integer(!is.na(won) & won),
      hl_i = as.integer(!is.na(started) & !is.na(won) & started & won),
      rc_i = as.integer(!is.na(started) & !started),
      bk_i = as.integer(!is.na(started) & !is.na(won) & !started & won),
      d12_i = as.integer(!is.na(darts_won) & darts_won <= 12),
      d15_i = as.integer(!is.na(darts_won) & darts_won <= 15),
      dw_ok = as.integer(!is.na(darts_won)),
      dw_0 = ifelse(is.na(darts_won), 0.0, darts_won)
    )]
    lg_sum <- lg_long[, .(
      legs_played = .N,
      legs_won = sum(wn_i),
      legs_started = sum(st_i),
      holds = sum(hl_i),
      legs_received = sum(rc_i),
      breaks = sum(bk_i),
      .dw_sum = sum(dw_0),
      .dw_n = sum(dw_ok),
      n_12_darter = sum(d12_i),
      n_15_darter = sum(d15_i)
    ), by = .(match_id, player_key)]
    lg_sum[, `:=`(
      avg_darts_won = data.table::fifelse(.dw_n > 0L, .dw_sum / .dw_n, NA_real_),
      hold_rate = data.table::fifelse(legs_started > 0L, holds / legs_started, NA_real_),
      break_rate = data.table::fifelse(legs_received > 0L, breaks / legs_received, NA_real_),
      rate_12_darter = data.table::fifelse(legs_won > 0L, n_12_darter / legs_won, NA_real_),
      rate_15_darter = data.table::fifelse(legs_won > 0L, n_15_darter / legs_won, NA_real_)
    )]
    lg_sum[, c(".dw_sum", ".dw_n") := NULL]
    data.table::setcolorder(lg_sum, c(
      "match_id", "player_key", "legs_played", "legs_won", "legs_started", "holds",
      "legs_received", "breaks", "avg_darts_won", "n_12_darter", "n_15_darter",
      "hold_rate", "break_rate", "rate_12_darter", "rate_15_darter"
    ))
    v_sum <- merge(v_sum, lg_sum, by = c("match_id", "player_key"), all.x = TRUE, sort = FALSE)
  }

  tibble::as_tibble(v_sum)
}
