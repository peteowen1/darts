#' Darts DNA: Player Style Archetypes, Nearest Comps & Setup-Zone Analytics
#'
#' Tools for profiling how players win legs from visit-by-visit 501 data:
#' - [compute_setup_metrics()]: `171-250` setup-zone efficiency & bogey avoidance
#' - [classify_player_archetypes()]: Scoring vs. Finishing & Metronome vs. Bomber quadrants
#' - [find_player_comps()]: Nearest-neighbor statistical player comparison finder
#'
#' @name player-dna
NULL

#' Analyze 171-250 setup-zone leaving & bogey-avoidance skill from visit PBP
#'
#' Measures how effectively each player transitions from the setup zone
#' (`score_before` in `171..250`) into finishable checkouts (`<= 170`),
#' tracking bogey leaves (`169, 168, 166, 165, 163, 162, 159`), 2-dart finish
#' leaves (`<= 100`, excluding `99`), and favourite-double leaves (`32, 40, 36, 24, 20, 16`).
#'
#' @param visits Tibble of raw visits with `player_key`, `score_before`, `turn_score`.
#' @param min_setups Minimum setup-zone visits to include a player (default `50L`).
#' @return A tibble with one row per qualifying player sorted by `pct_prime_2dart` descending.
#' @export
compute_setup_metrics <- function(visits, min_setups = 50L) {
  dt <- data.table::as.data.table(visits)
  sub <- dt[!is.na(player_key) & nzchar(player_key) &
              !is.na(score_before) & !is.na(turn_score) &
              score_before >= 171L & score_before <= 250L]
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      player_key = character(), n_setups = integer(), mean_setup_score = numeric(),
      pct_enter_finish = numeric(), pct_bogey_given_enter = numeric(),
      pct_prime_2dart = numeric(), pct_fav_double = numeric()
    ))
  }

  bogeys <- c(169L, 168L, 166L, 165L, 163L, 162L, 159L)
  fav_dbls <- c(40L, 36L, 32L, 24L, 20L, 16L)

  sub[, score_after := score_before - turn_score]
  sub[, entered_fin := score_after >= 2L & score_after <= 170L]
  sub[, left_bogey  := score_after %in% bogeys]
  sub[, left_2dart  := score_after >= 2L & score_after <= 100L & score_after != 99L]
  sub[, left_fav_d  := score_after %in% fav_dbls]

  res <- sub[, .(
    n_setups = .N,
    mean_setup_score = round(mean(turn_score), 2),
    pct_enter_finish = round(100 * mean(entered_fin), 2),
    pct_bogey_given_enter = round(
      if (sum(entered_fin) > 0L) 100 * sum(left_bogey) / sum(entered_fin) else NA_real_,
      2
    ),
    pct_prime_2dart = round(100 * mean(left_2dart), 2),
    pct_fav_double = round(100 * mean(left_fav_d), 2)
  ), by = player_key][n_setups >= as.integer(min_setups)]

  tibble::as_tibble(res) |>
    dplyr::arrange(dplyr::desc(pct_prime_2dart))
}

#' Classify players into interpretable Darts DNA style archetypes
#'
#' Maps each player onto standardized axes of **Power Scoring** (`scoring_skill`
#' & `rate_180`), **Clinical Finishing** (`finishing_cva` & `co_pct_skill`), and
#' **Volatility / Ceiling** (`vol_sd_3da`) relative to the pro tour pool.
#'
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param min_matches Minimum matches to define the tour standardization pool (default `20L`).
#' @param min_rating Minimum `itg_rating` for the pro reference pool (default `88.0`,
#'   roughly PDC Tour Card level, so archetypes distinguish styles among pros).
#' @return Tibble with `player_key`, `player_name`, `itg_rating`, `z_scoring`,
#'   `z_finishing`, `z_volatility`, `archetype`, and `style_tag`.
#' @export
classify_player_archetypes <- function(ratings, min_matches = 20L, min_rating = 88.0) {
  r <- tibble::as_tibble(ratings)
  if (!("vol_sd_3da" %in% names(r))) r$vol_sd_3da <- 5.7
  if (!("rate_180" %in% names(r))) r$rate_180 <- 0.05
  if (!("scoring_skill" %in% names(r))) r$scoring_skill <- r$avg_skill + 4.0
  if (!("finishing_cva" %in% names(r))) r$finishing_cva <- 0

  pool <- r |> dplyr::filter(
    dplyr::coalesce(n_matches, 0L) >= as.integer(min_matches),
    dplyr::coalesce(itg_rating, 0) >= min_rating,
    !is.na(scoring_skill)
  )
  if (nrow(pool) < 10L) {
    pool <- r |> dplyr::filter(dplyr::coalesce(n_matches, 0L) >= as.integer(min_matches), !is.na(scoring_skill))
  }
  if (nrow(pool) < 10L) pool <- r

  z_fn <- function(x, ref) {
    mu <- mean(ref, na.rm = TRUE)
    sdv <- stats::sd(ref, na.rm = TRUE)
    if (is.na(sdv) || sdv < 1e-6) return(rep(0, length(x)))
    (dplyr::coalesce(x, mu) - mu) / sdv
  }

  z_sc  <- 0.60 * z_fn(r$scoring_skill, pool$scoring_skill) + 0.40 * z_fn(r$rate_180, pool$rate_180)
  z_fin <- z_fn(r$finishing_cva, pool$finishing_cva)
  z_vol <- z_fn(r$vol_sd_3da, pool$vol_sd_3da)

  arch <- dplyr::case_when(
    z_sc >= 0.75 & z_fin >= 0.50 ~ "Elite All-Rounder",
    z_sc >= 0.60 & z_vol >= 0.35 ~ "Power Bomber",
    z_sc >= 0.60 & z_vol <  0.35 ~ "Relentless Scorer",
    z_fin >= 0.65 & z_sc <  0.60 ~ "Clinical Finisher",
    z_vol <= -0.50               ~ "Metronome Grinder",
    z_vol >= 0.65                ~ "High-Variance Dark Horse",
    TRUE                         ~ "Balanced Tour Pro"
  )

  style_tag <- paste0(
    ifelse(z_sc >= 0.4, "Heavy Scorer", ifelse(z_sc <= -0.4, "Light Scorer", "Mid Scorer")),
    " / ",
    ifelse(z_fin >= 0.4, "Sharp Doubles", ifelse(z_fin <= -0.4, "Leaky Doubles", "Avg Doubles")),
    " / ",
    ifelse(z_vol >= 0.4, "High Ceiling", ifelse(z_vol <= -0.4, "Metronome", "Steady"))
  )

  tibble::tibble(
    player_key = r$player_key,
    player_name = r$player_name,
    itg_rating = round(r$itg_rating, 1),
    z_scoring = round(z_sc, 2),
    z_finishing = round(z_fin, 2),
    z_volatility = round(z_vol, 2),
    archetype = arch,
    style_tag = style_tag
  )
}

#' Find the closest statistical PDC player comps ("Darts DNA" nearest neighbors)
#'
#' Computes standardized Euclidean similarity across `avg_skill`, `scoring_skill`,
#' `finishing_cva`, `rate_180`, `rate_140_plus`, `vol_sd_3da`, and `hold_rate_eb`.
#'
#' @param player Character player name (or key).
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param n Number of nearest comps to return (default `5L`).
#' @param min_matches Minimum matches for candidate comps (default `15L`).
#' @return A tibble of the `n` closest players with `similarity_pct` (`0-100`)
#'   and core skill columns.
#' @export
find_player_comps <- function(player, ratings, n = 5L, min_matches = 15L) {
  target_key <- make_player_key(normalize_player_name(player))
  r <- tibble::as_tibble(ratings) |> dplyr::distinct(player_key, .keep_all = TRUE)
  idx <- which(r$player_key == target_key)
  if (length(idx) == 0L) cli::cli_abort("Player not found in ratings: {player}")

  feat_cols <- intersect(
    c("avg_skill", "scoring_skill", "finishing_cva", "rate_180", "rate_140_plus", "vol_sd_3da", "hold_rate_eb"),
    names(r)
  )
  weights <- c(
    avg_skill = 1.2, scoring_skill = 1.2, finishing_cva = 1.4,
    rate_180 = 1.1, rate_140_plus = 0.8, vol_sd_3da = 1.0, hold_rate_eb = 0.8
  )[feat_cols]

  cand <- r |> dplyr::filter(player_key == target_key | dplyr::coalesce(n_matches, 0L) >= as.integer(min_matches))
  mat <- matrix(0, nrow = nrow(cand), ncol = length(feat_cols))
  for (j in seq_along(feat_cols)) {
    v <- as.numeric(cand[[feat_cols[j]]])
    mu <- mean(v, na.rm = TRUE)
    sdv <- stats::sd(v, na.rm = TRUE)
    if (is.na(sdv) || sdv < 1e-6) sdv <- 1
    mat[, j] <- sqrt(weights[j]) * ((dplyr::coalesce(v, mu) - mu) / sdv)
  }

  t_row <- which(cand$player_key == target_key)[1]
  diffs <- sweep(mat, 2L, mat[t_row, ], FUN = "-")
  dists <- sqrt(rowSums(diffs^2) / sum(weights))

  out <- cand |>
    dplyr::mutate(
      dist = dists,
      similarity_pct = round(100 * exp(-0.65 * dist), 1)
    ) |>
    dplyr::filter(player_key != target_key) |>
    dplyr::arrange(dist) |>
    dplyr::slice_head(n = as.integer(n))

  keep_cols <- intersect(
    c("player_name", "similarity_pct", "itg_rating", "avg_skill", "scoring_skill",
      "finishing_cva", "rate_180", "vol_sd_3da"),
    names(out)
  )
  out[, keep_cols, drop = FALSE]
}

#' Enrich a ratings table with pre-computed Darts DNA & profile columns for web export
#'
#' Appends [classify_player_archetypes()] (`archetype`, `style_tag`, `z_scoring`,
#' `z_finishing`, `z_volatility`), optional [compute_setup_metrics()] (`n_setups`,
#' `pct_prime_2dart`, `pct_bogey_given_enter`, `pct_fav_double`), EB-shrunk
#' `avg_tv_stage` / `avg_floor`, top-3 favourite doubles (`fav_double_1..3`,
#' `fav_double_1_share`), 5-bucket scoring visit kernel (`p_visit_180..sub60`),
#' `pct_ton_plus_co`, `career_9darters`, `p_9darter_leg`, and vectorized `top_comps`.
#'
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param visits Optional raw visit-by-visit tibble for setup-zone, doubles & kernel metrics.
#' @param legs Optional raw legs tibble for 9-darter statistics.
#' @param doubles_tbl Optional pre-computed tibble from [compute_player_doubles()].
#' @param n_comps Number of nearest comps to include in `top_comps` (default `3L`).
#' @param min_matches_comps Minimum matches for candidate comps (default `15L`).
#' @param min_setups Minimum setup-zone visits for [compute_setup_metrics()] (default `50L`).
#' @return Enriched ratings tibble with Darts DNA & profile columns appended.
#' @export
enrich_ratings_dna <- function(ratings,
                               visits = NULL,
                               legs = NULL,
                               doubles_tbl = NULL,
                               n_comps = 3L,
                               min_matches_comps = 15L,
                               min_setups = 50L) {
  r <- tibble::as_tibble(ratings)
  if (nrow(r) == 0L) return(r)

  # 1. Archetypes & z-scores
  arch <- classify_player_archetypes(r) |>
    dplyr::select(player_key, archetype, style_tag, z_scoring, z_finishing, z_volatility) |>
    dplyr::distinct(player_key, .keep_all = TRUE)

  drop_existing <- intersect(
    c("archetype", "style_tag", "z_scoring", "z_finishing", "z_volatility",
      "n_setups", "pct_prime_2dart", "pct_bogey_given_enter", "pct_fav_double",
      "top_comps", "avg_tv_stage", "avg_floor",
      "fav_double_1", "fav_double_2", "fav_double_3", "fav_double_1_share",
      "p_win_double_red", "double_style",
      "p_visit_180", "p_visit_140", "p_visit_100", "p_visit_60", "p_visit_sub60",
      "pct_ton_plus_co", "career_9darters", "p_9darter_leg"),
    names(r)
  )
  if (length(drop_existing) > 0L) r <- r[, setdiff(names(r), drop_existing), drop = FALSE]
  r <- dplyr::left_join(r, arch, by = "player_key")

  # 1b. EB-shrunk TV stage vs floor 3DA splits
  has_stage_cols <- all(c("stage_w_avg", "eff_legs_stage", "avg_skill") %in% names(r))
  has_floor_cols <- all(c("floor_w_avg", "eff_legs_floor", "avg_skill") %in% names(r))
  r$avg_tv_stage <- if (has_stage_cols) {
    el_s <- dplyr::coalesce(as.numeric(r$eff_legs_stage), 0)
    sw_s <- dplyr::coalesce(as.numeric(r$stage_w_avg), as.numeric(r$avg_skill))
    round((el_s * sw_s + 30 * as.numeric(r$avg_skill)) / (el_s + 30), 2)
  } else {
    round(as.numeric(r$avg_skill), 2)
  }
  r$avg_floor <- if (has_floor_cols) {
    el_f <- dplyr::coalesce(as.numeric(r$eff_legs_floor), 0)
    fw_f <- dplyr::coalesce(as.numeric(r$floor_w_avg), as.numeric(r$avg_skill))
    round((el_f * fw_f + 30 * as.numeric(r$avg_skill)) / (el_f + 30), 2)
  } else {
    round(as.numeric(r$avg_skill), 2)
  }

  # 2. Optional 171-250 setup-zone metrics, favourite doubles & scoring visit kernel
  if (!is.null(visits) && nrow(visits) > 0L) {
    setup_tbl <- compute_setup_metrics(visits, min_setups = min_setups) |>
      dplyr::select(player_key, n_setups, pct_prime_2dart, pct_bogey_given_enter, pct_fav_double) |>
      dplyr::distinct(player_key, .keep_all = TRUE)
    r <- dplyr::left_join(r, setup_tbl, by = "player_key")

    if (is.null(doubles_tbl)) {
      doubles_tbl <- compute_player_doubles(visits, player_keys = r$player_key)
    }
    fav_dbl <- summarize_fav_doubles(doubles_tbl)
    tour_fb <- doubles_tbl |>
      dplyr::filter(player_key == "_tour_avg", double_bed != "Other") |>
      dplyr::arrange(dplyr::desc(attempt_share))
    fb1 <- if (nrow(tour_fb) >= 1L) tour_fb$double_bed[1L] else "D20"
    fb2 <- if (nrow(tour_fb) >= 2L) tour_fb$double_bed[2L] else "D16"
    fb3 <- if (nrow(tour_fb) >= 3L) tour_fb$double_bed[3L] else "D10"
    fb_sh <- if (nrow(tour_fb) >= 1L) tour_fb$attempt_share[1L] else 0.25

    r <- dplyr::left_join(r, fav_dbl, by = "player_key") |>
      dplyr::mutate(
        fav_double_1 = dplyr::coalesce(fav_double_1, fb1),
        fav_double_2 = dplyr::coalesce(fav_double_2, fb2),
        fav_double_3 = dplyr::coalesce(fav_double_3, fb3),
        fav_double_1_share = dplyr::coalesce(fav_double_1_share, fb_sh),
        p_win_double_red = dplyr::coalesce(p_win_double_red, 0.69),
        double_style = dplyr::coalesce(double_style, "Balanced Finisher")
      )

    kern <- compute_scoring_kernel(visits, legs = legs)
    r <- dplyr::left_join(r, kern, by = "player_key") |>
      dplyr::mutate(
        p_visit_180   = dplyr::coalesce(p_visit_180,   round(stats::median(kern$p_visit_180, na.rm = TRUE), 4)),
        p_visit_140   = dplyr::coalesce(p_visit_140,   round(stats::median(kern$p_visit_140, na.rm = TRUE), 4)),
        p_visit_100   = dplyr::coalesce(p_visit_100,   round(stats::median(kern$p_visit_100, na.rm = TRUE), 4)),
        p_visit_60    = dplyr::coalesce(p_visit_60,    round(stats::median(kern$p_visit_60, na.rm = TRUE), 4)),
        p_visit_sub60 = dplyr::coalesce(p_visit_sub60, round(stats::median(kern$p_visit_sub60, na.rm = TRUE), 4)),
        pct_ton_plus_co = dplyr::coalesce(pct_ton_plus_co, round(stats::median(kern$pct_ton_plus_co, na.rm = TRUE), 4)),
        career_9darters = as.integer(dplyr::coalesce(career_9darters, 0L)),
        p_9darter_leg = dplyr::coalesce(p_9darter_leg, round(stats::median(kern$p_9darter_leg, na.rm = TRUE), 6))
      )
  } else {
    r$n_setups <- NA_integer_
    r$pct_prime_2dart <- NA_real_
    r$pct_bogey_given_enter <- NA_real_
    r$pct_fav_double <- NA_real_
    r$fav_double_1 <- "D20"
    r$fav_double_2 <- "D16"
    r$fav_double_3 <- "D10"
    r$fav_double_1_share <- 0.25
    r$p_win_double_red <- 0.69
    r$double_style <- "Balanced Finisher"
    r$p_visit_180 <- 0.045
    r$p_visit_140 <- 0.145
    r$p_visit_100 <- 0.250
    r$p_visit_60  <- 0.340
    r$p_visit_sub60 <- 0.220
    r$pct_ton_plus_co <- 0.105
    r$career_9darters <- 0L
    r$p_9darter_leg <- 0.0004
  }

  # 3. Vectorized nearest-neighbor top_comps (matching find_player_comps weights)
  feat_cols <- intersect(
    c("avg_skill", "scoring_skill", "finishing_cva", "rate_180", "rate_140_plus", "vol_sd_3da", "hold_rate_eb"),
    names(r)
  )
  w_map <- c(
    avg_skill = 1.2, scoring_skill = 1.2, finishing_cva = 1.4,
    rate_180 = 1.1, rate_140_plus = 0.8, vol_sd_3da = 1.0, hold_rate_eb = 0.8
  )[feat_cols]

  cand_idx <- which(dplyr::coalesce(r$n_matches, 0L) >= as.integer(min_matches_comps))
  if (length(cand_idx) < (as.integer(n_comps) + 1L) || length(feat_cols) == 0L) {
    r$top_comps <- NA_character_
    return(r)
  }

  mat_all <- matrix(0, nrow = nrow(r), ncol = length(feat_cols))
  for (j in seq_along(feat_cols)) {
    v <- as.numeric(r[[feat_cols[j]]])
    v_c <- v[cand_idx]
    mu <- mean(v_c, na.rm = TRUE)
    sdv <- stats::sd(v_c, na.rm = TRUE)
    if (is.na(mu)) mu <- 0
    if (is.na(sdv) || sdv < 1e-6) sdv <- 1
    mat_all[, j] <- sqrt(w_map[j]) * ((dplyr::coalesce(v, mu) - mu) / sdv)
  }

  mat_cand <- mat_all[cand_idx, , drop = FALSE]
  cand_keys <- r$player_key[cand_idx]
  cand_names <- r$player_name[cand_idx]
  cand_norm2 <- rowSums(mat_cand^2)
  all_norm2 <- rowSums(mat_all^2)
  # Squared Euclidean distance matrix: nrow(r) x length(cand_idx)
  d2_mat <- outer(all_norm2, cand_norm2, "+") - 2 * (mat_all %*% t(mat_cand))

  n_c <- as.integer(n_comps)
  top_comps <- rep(NA_character_, nrow(r))
  has_obs <- dplyr::coalesce(r$n_matches, 0L) >= 3L
  for (i in which(has_obs)) {
    d2 <- d2_mat[i, ]
    self_pos <- match(r$player_key[i], cand_keys)
    if (!is.na(self_pos)) d2[self_pos] <- Inf
    ord <- order(d2)[seq_len(min(n_c, length(d2)))]
    ord <- ord[is.finite(d2[ord])]
    if (length(ord) > 0L) {
      top_comps[i] <- paste(cand_names[ord], collapse = " \u00b7 ")
    }
  }
  r$top_comps <- top_comps
  r
}
