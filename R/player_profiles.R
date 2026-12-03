#' Player-Specific Doubles, Checkout Tendencies & Scoring Visit Kernels
#'
#' Granular visit-by-visit profiling for interactive dartboard and 501 Leg Lab
#' visualizations:
#' - [compute_player_doubles()]: Per-double bed (`D20`, `D16`, `D10`, ..., `Bull`)
#'   attempt shares and Empirical-Bayes checkout conversion rates.
#' - [compute_player_checkouts()]: Per-score (`2..170` + `171..220` setup zone)
#'   EB checkout probabilities, top leaves, and inferred preferred routes.
#' - [compute_scoring_kernel()]: Shrunk 5-bucket scoring-phase (`>170`) visit
#'   kernel, ton-plus checkout conversion rate, and 9-darter statistics.
#'
#' @name player-profiles
NULL

# Canonical double-bed mapping for direct double visits
map_double_bed <- function(score_before) {
  dplyr::case_when(
    score_before == 40L ~ "D20",
    score_before == 32L ~ "D16",
    score_before == 20L ~ "D10",
    score_before == 16L ~ "D8",
    score_before == 24L ~ "D12",
    score_before == 36L ~ "D18",
    score_before == 8L  ~ "D4",
    score_before == 12L ~ "D6",
    score_before == 28L ~ "D14",
    score_before == 50L ~ "Bull",
    score_before >= 2L & score_before <= 38L & (score_before %% 2L) == 0L ~ "Other",
    TRUE ~ NA_character_
  )
}

double_bed_levels <- function() {
  c("D20", "D16", "D10", "D8", "D12", "D18", "D4", "D6", "D14", "Bull", "Other")
}

double_bed_color <- function(bed) {
  cols <- c(
    D20 = "Red", D16 = "Green", D10 = "Red", D8 = "Red", D12 = "Red",
    D18 = "Red", D4 = "Green", D6 = "Green", D14 = "Red", Bull = "Red",
    Other = "Mixed"
  )
  unname(cols[bed])
}

double_bed_value <- function(bed) {
  vals <- c(D20 = 40L, D16 = 32L, D10 = 20L, D8 = 16L, D12 = 24L,
            D18 = 36L, D4 = 8L, D6 = 12L, D14 = 28L, Bull = 50L)
  unname(vals[bed])
}

#' Compute player-specific double-bed attempt shares and EB hit rates
#'
#' Analyzes direct double-bed visits (`score_before` in even `2..40` or `50`)
#' across the 11 canonical beds (`D20`, `D16`, `D10`, `D8`, `D12`, `D18`, `D4`,
#' `D6`, `D14`, `Bull`, `Other`). Always includes a `_tour_avg` baseline.
#'
#' @param visits Tibble of raw visits with `player_key`, `score_before`, `is_checkout`.
#' @param player_keys Optional character vector of `player_key`s to include
#'   (in addition to `_tour_avg`). If `NULL`, includes all players with `>= 10`
#'   double-bed visits.
#' @param prior_n Empirical-Bayes prior strength (visits) toward tour bed rate
#'   (default `15`).
#' @return A tibble with `player_key`, `double_bed`, `n_attempts`, `n_hits`,
#'   `hit_rate_eb`, `attempt_share`.
#' @export
compute_player_doubles <- function(visits, player_keys = NULL, prior_n = 15) {
  beds <- double_bed_levels()
  dt <- data.table::as.data.table(visits)
  sub <- dt[!is.na(player_key) & nzchar(player_key) &
              !is.na(score_before) &
              ((score_before >= 2L & score_before <= 40L & (score_before %% 2L) == 0L) |
                 score_before == 50L)]

  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      player_key = character(), double_bed = character(), bed_color = character(),
      n_attempts = integer(), n_hits = integer(),
      hit_rate_eb = numeric(), attempt_share = numeric(), hit_share = numeric()
    ))
  }

  sub[, double_bed := map_double_bed(score_before)]
  sub[, hit := as.integer(isTRUE(is_checkout) | (!is.na(is_checkout) & is_checkout))]

  # Tour baseline across all 11 beds
  tour_agg <- sub[, .(n_attempts = .N, n_hits = sum(hit)), by = double_bed]
  tour_tbl <- tibble::tibble(double_bed = beds) |>
    dplyr::left_join(tibble::as_tibble(tour_agg), by = "double_bed") |>
    dplyr::mutate(
      bed_color = double_bed_color(double_bed),
      n_attempts = as.integer(dplyr::coalesce(n_attempts, 0L)),
      n_hits = as.integer(dplyr::coalesce(n_hits, 0L)),
      tour_hit_rate = ifelse(n_attempts > 0L, n_hits / n_attempts, 0.35),
      attempt_share = ifelse(sum(n_attempts) > 0L, n_attempts / sum(n_attempts), 1 / length(beds)),
      tour_hit_share = ifelse(sum(n_hits) > 0L, n_hits / sum(n_hits), 1 / length(beds))
    )

  tour_out <- tour_tbl |>
    dplyr::transmute(
      player_key = "_tour_avg",
      double_bed,
      bed_color,
      n_attempts = as.integer(n_attempts),
      n_hits = as.integer(n_hits),
      hit_rate_eb = round(tour_hit_rate, 4),
      attempt_share = round(attempt_share, 4),
      hit_share = round(tour_hit_share, 4)
    )

  # Per-player aggregation
  p_agg <- sub[, .(n_attempts = .N, n_hits = sum(hit)), by = .(player_key, double_bed)]
  p_tot <- p_agg[, .(tot_att = sum(n_attempts), tot_hits = sum(n_hits)), by = player_key]

  if (is.null(player_keys)) {
    keep_keys <- p_tot[tot_att >= 10L]$player_key
  } else {
    keep_keys <- unique(as.character(player_keys))
    keep_keys <- keep_keys[!is.na(keep_keys) & nzchar(keep_keys) & keep_keys != "_tour_avg"]
  }

  if (length(keep_keys) == 0L) return(tour_out)

  grid <- tibble::tibble(
    player_key = rep(keep_keys, each = length(beds)),
    double_bed = rep(beds, times = length(keep_keys))
  )

  p_tbl <- grid |>
    dplyr::left_join(tibble::as_tibble(p_agg), by = c("player_key", "double_bed")) |>
    dplyr::left_join(tibble::as_tibble(p_tot), by = "player_key") |>
    dplyr::left_join(
      tour_tbl |> dplyr::select(double_bed, bed_color, tour_hit_rate, tour_share = attempt_share, tour_hit_share),
      by = "double_bed"
    ) |>
    dplyr::mutate(
      n_attempts = as.integer(dplyr::coalesce(n_attempts, 0L)),
      n_hits = as.integer(dplyr::coalesce(n_hits, 0L)),
      tot_att = as.integer(dplyr::coalesce(tot_att, 0L)),
      tot_hits = as.integer(dplyr::coalesce(tot_hits, 0L)),
      hit_rate_eb = round((n_hits + prior_n * tour_hit_rate) / (n_attempts + prior_n), 4),
      attempt_share = round(
        ifelse(tot_att > 0L, n_attempts / tot_att, tour_share),
        4
      ),
      hit_share = round((n_hits + prior_n * tour_hit_share) / (tot_hits + prior_n), 4)
    ) |>
    dplyr::select(player_key, double_bed, bed_color, n_attempts, n_hits, hit_rate_eb, attempt_share, hit_share)

  dplyr::bind_rows(tour_out, p_tbl)
}

#' Summarize top-3 favourite doubles per player from a doubles table
#'
#' @param doubles_tbl Tibble from [compute_player_doubles()].
#' @param min_attempts Minimum total double-bed attempts to use player-specific
#'   top-3 instead of tour baseline (default `5L`).
#' @return Tibble with `player_key`, `fav_double_1`, `fav_double_2`,
#'   `fav_double_3`, `fav_double_1_share`.
#' @keywords internal
summarize_fav_doubles <- function(doubles_tbl, min_attempts = 5L) {
  d <- tibble::as_tibble(doubles_tbl)
  tour_top <- d |>
    dplyr::filter(player_key == "_tour_avg", double_bed != "Other") |>
    dplyr::arrange(dplyr::desc(attempt_share))
  fb1 <- if (nrow(tour_top) >= 1L) tour_top$double_bed[1L] else "D20"
  fb2 <- if (nrow(tour_top) >= 2L) tour_top$double_bed[2L] else "D16"
  fb3 <- if (nrow(tour_top) >= 3L) tour_top$double_bed[3L] else "D10"
  fb_share <- if (nrow(tour_top) >= 1L) tour_top$attempt_share[1L] else 0.25

  p_only <- d |> dplyr::filter(player_key != "_tour_avg")
  if (nrow(p_only) == 0L) {
    return(tibble::tibble(
      player_key = character(), fav_double_1 = character(),
      fav_double_2 = character(), fav_double_3 = character(),
      fav_double_1_share = numeric(), p_win_double_red = numeric(),
      double_style = character()
    ))
  }

  tot_map <- p_only |>
    dplyr::group_by(player_key) |>
    dplyr::summarise(
      tot_att = sum(n_attempts),
      # Red share from named beds + 0.52 of Other (even red beds in Other: D2, D3, D7, D13 -> ~45%)
      p_red = sum(ifelse(bed_color == "Red", hit_share, ifelse(bed_color == "Mixed", 0.45 * hit_share, 0))),
      d20_sh = sum(ifelse(double_bed == "D20", attempt_share, 0)),
      d16_sh = sum(ifelse(double_bed == "D16", attempt_share, 0)),
      d10_sh = sum(ifelse(double_bed == "D10", attempt_share, 0)),
      d8_sh  = sum(ifelse(double_bed == "D8",  attempt_share, 0)),
      .groups = "drop"
    )

  ranked <- p_only |>
    dplyr::filter(double_bed != "Other") |>
    dplyr::arrange(player_key, dplyr::desc(n_attempts), dplyr::desc(attempt_share)) |>
    dplyr::group_by(player_key) |>
    dplyr::summarise(
      d1 = dplyr::first(double_bed),
      d2 = dplyr::nth(double_bed, 2L, default = fb2),
      d3 = dplyr::nth(double_bed, 3L, default = fb3),
      s1 = dplyr::first(attempt_share),
      .groups = "drop"
    ) |>
    dplyr::left_join(tot_map, by = "player_key") |>
    dplyr::transmute(
      player_key,
      fav_double_1 = ifelse(tot_att >= as.integer(min_attempts), d1, fb1),
      fav_double_2 = ifelse(tot_att >= as.integer(min_attempts), d2, fb2),
      fav_double_3 = ifelse(tot_att >= as.integer(min_attempts), d3, fb3),
      fav_double_1_share = round(ifelse(tot_att >= as.integer(min_attempts), s1, fb_share), 4),
      p_win_double_red = round(pmin(0.95, pmax(0.30, p_red)), 4),
      double_style = dplyr::case_when(
        tot_att < as.integer(min_attempts) ~ "Balanced Finisher",
        d20_sh >= 0.36                     ~ "D20 Purist",
        d20_sh + d10_sh >= 0.48 & d10_sh >= 0.16 ~ "Tops & D10 Specialist",
        d16_sh >= 0.28                     ~ "D16 Classic",
        d16_sh + d8_sh >= 0.36 & d16_sh >= 0.18  ~ "D16 & D8 Specialist",
        d10_sh >= 0.22                     ~ "D10 Specialist",
        p_red >= 0.76                      ~ "Red-Bed Specialist",
        p_red <= 0.63                      ~ "Green-Side Finisher",
        TRUE                               ~ "Balanced Finisher"
      )
    )
  ranked
}

# Standard PDC 3-dart outshot chart for 99 and 101..170 (excluding bogeys)
pdc_3dart_route <- function(s, fav_double = "D20") {
  tbl <- c(
    "99" = "T20 \u00b7 S7 \u00b7 D16",
    "101" = "T20 \u00b7 S9 \u00b7 D16", "102" = "T20 \u00b7 S10 \u00b7 D16",
    "103" = "T19 \u00b7 S6 \u00b7 D20", "104" = "T18 \u00b7 S18 \u00b7 D16",
    "105" = "T20 \u00b7 S13 \u00b7 D16", "106" = "T20 \u00b7 S14 \u00b7 D16",
    "107" = "T19 \u00b7 S18 \u00b7 D16", "108" = "T20 \u00b7 S16 \u00b7 D16",
    "109" = "T20 \u00b7 S17 \u00b7 D16", "110" = "T20 \u00b7 S18 \u00b7 D16",
    "111" = "T20 \u00b7 S19 \u00b7 D16", "112" = "T20 \u00b7 S12 \u00b7 D20",
    "113" = "T20 \u00b7 S13 \u00b7 D20", "114" = "T20 \u00b7 S14 \u00b7 D20",
    "115" = "T20 \u00b7 S15 \u00b7 D20", "116" = "T20 \u00b7 S16 \u00b7 D20",
    "117" = "T20 \u00b7 S17 \u00b7 D20", "118" = "T20 \u00b7 S18 \u00b7 D20",
    "119" = "T19 \u00b7 T12 \u00b7 D13", "120" = "T20 \u00b7 S20 \u00b7 D20",
    "121" = "T20 \u00b7 T11 \u00b7 D14", "122" = "T18 \u00b7 T18 \u00b7 D7",
    "123" = "T19 \u00b7 T16 \u00b7 D9", "124" = "T20 \u00b7 T16 \u00b7 D8",
    "125" = "25 \u00b7 T20 \u00b7 D20", "126" = "T19 \u00b7 T19 \u00b7 D6",
    "127" = "T20 \u00b7 T17 \u00b7 D8", "128" = "T18 \u00b7 T14 \u00b7 D16",
    "129" = "T19 \u00b7 T16 \u00b7 D12", "130" = "T20 \u00b7 T20 \u00b7 D5",
    "131" = "T20 \u00b7 T13 \u00b7 D16", "132" = "Bull \u00b7 Bull \u00b7 D16",
    "133" = "T20 \u00b7 T19 \u00b7 D8", "134" = "T20 \u00b7 T14 \u00b7 D16",
    "135" = "Bull \u00b7 T15 \u00b7 D20", "136" = "T20 \u00b7 T20 \u00b7 D8",
    "137" = "T20 \u00b7 T19 \u00b7 D10", "138" = "T20 \u00b7 T18 \u00b7 D12",
    "139" = "T19 \u00b7 T14 \u00b7 D20", "140" = "T20 \u00b7 T20 \u00b7 D10",
    "141" = "T20 \u00b7 T19 \u00b7 D12", "142" = "T20 \u00b7 T14 \u00b7 D20",
    "143" = "T20 \u00b7 T17 \u00b7 D16", "144" = "T20 \u00b7 T20 \u00b7 D12",
    "145" = "T20 \u00b7 T15 \u00b7 D20", "146" = "T20 \u00b7 T18 \u00b7 D16",
    "147" = "T20 \u00b7 T17 \u00b7 D18", "148" = "T20 \u00b7 T16 \u00b7 D20",
    "149" = "T20 \u00b7 T19 \u00b7 D16", "150" = "T20 \u00b7 T18 \u00b7 D18",
    "151" = "T20 \u00b7 T17 \u00b7 D20", "152" = "T20 \u00b7 T20 \u00b7 D16",
    "153" = "T20 \u00b7 T19 \u00b7 D18", "154" = "T20 \u00b7 T18 \u00b7 D20",
    "155" = "T20 \u00b7 T19 \u00b7 D19", "156" = "T20 \u00b7 T20 \u00b7 D18",
    "157" = "T20 \u00b7 T19 \u00b7 D20", "158" = "T20 \u00b7 T20 \u00b7 D19",
    "160" = "T20 \u00b7 T20 \u00b7 D20", "161" = "T20 \u00b7 T17 \u00b7 Bull",
    "164" = "T20 \u00b7 T18 \u00b7 Bull", "167" = "T20 \u00b7 T19 \u00b7 Bull",
    "170" = "T20 \u00b7 T20 \u00b7 Bull"
  )
  # Player-specific tweaks for D20/D10 specialists
  if (fav_double %in% c("D20", "D10")) {
    tbl["101"] <- "T17 \u00b7 S10 \u00b7 D20"
    tbl["102"] <- "T20 \u00b7 S2 \u00b7 D20"
    tbl["104"] <- "T18 \u00b7 S10 \u00b7 D20"
    tbl["105"] <- "T19 \u00b7 S8 \u00b7 D20"
    tbl["106"] <- "T20 \u00b7 S6 \u00b7 D20"
    tbl["107"] <- "T19 \u00b7 S10 \u00b7 D20"
    tbl["108"] <- "T20 \u00b7 S8 \u00b7 D20"
    tbl["110"] <- "T20 \u00b7 S10 \u00b7 D20"
    tbl["120"] <- "T20 \u00b7 S20 \u00b7 D20"
    if (fav_double == "D10") {
      tbl["120"] <- "T20 \u00b7 S20 \u00b7 D20"
      tbl["140"] <- "T20 \u00b7 T20 \u00b7 D10"
    }
  }
  res <- unname(tbl[as.character(s)])
  ifelse(is.na(res), paste0("Setup ", s), res)
}

#' Infer a player-personalized preferred checkout or setup route
#'
#' Combines the remaining score `score_rem`, observed `top_leave`, and the
#' player's favourite double (`fav_double`) into a concise dart route string.
#'
#' @param score_rem Integer vector of remaining scores (`2..220`).
#' @param fav_double Character vector of player's favourite double (e.g. `"D20"`, `"D16"`, `"D10"`).
#' @param top_leave Integer vector of most common remaining score left when not checking out.
#' @return Character vector of preferred routes.
#' @export
infer_checkout_route <- function(score_rem, fav_double = "D20", top_leave = NA_integer_) {
  n <- length(score_rem)
  if (length(fav_double) == 1L) fav_double <- rep(fav_double, n)
  if (length(top_leave) == 1L) top_leave <- rep(top_leave, n)

  out <- character(n)
  for (i in seq_len(n)) {
    s <- as.integer(score_rem[i])
    fd <- if (is.na(fav_double[i]) || !nzchar(fav_double[i])) "D20" else fav_double[i]
    tl <- as.integer(top_leave[i])
    d_val <- double_bed_value(fd)
    if (is.na(d_val)) d_val <- 40L

    if (s > 170L) {
      if (!is.na(tl) && tl >= 2L) {
        bed_lbl <- map_double_bed(tl)
        out[i] <- if (!is.na(bed_lbl) && bed_lbl != "Other") {
          paste0("Leave ", tl, " (", bed_lbl, ")")
        } else {
          paste0("Leave ", tl)
        }
      } else {
        out[i] <- paste0("Setup ", fd)
      }
    } else if (s == 50L) {
      if (!is.na(tl) && tl == 40L) out[i] <- "S10 \u00b7 D20"
      else if (!is.na(tl) && tl == 32L) out[i] <- "S18 \u00b7 D16"
      else out[i] <- "Bull"
    } else if (s <= 40L && (s %% 2L) == 0L) {
      out[i] <- paste0("D", s %/% 2L)
    } else if (s < 40L && (s %% 2L) == 1L) {
      # Odd <= 39: check empirical top_leave first if it's a valid even double
      if (!is.na(tl) && tl >= 2L && tl < s && (tl %% 2L) == 0L && (s - tl) <= 20L) {
        out[i] <- paste0("S", s - tl, " \u00b7 D", tl %/% 2L)
      } else {
        # Prefer player's fav double if reachable in 1 single, else highest standard power-of-2 double
        cand_dbls <- unique(c(d_val, 32L, 20L, 16L, 8L, 4L, 2L))
        cand_dbls <- cand_dbls[cand_dbls < s & (s - cand_dbls) >= 1L & (s - cand_dbls) <= 20L]
        pick <- if (length(cand_dbls) > 0L) cand_dbls[1L] else 2L
        out[i] <- paste0("S", s - pick, " \u00b7 D", pick %/% 2L)
      }
    } else if (s >= 41L && s <= 60L) {
      # 2-dart single + double
      if (!is.na(tl) && tl >= 2L && tl <= 40L && (tl %% 2L) == 0L && (s - tl) >= 1L && (s - tl) <= 20L) {
        out[i] <- paste0("S", s - tl, " \u00b7 D", tl %/% 2L)
      } else {
        cand_dbls <- unique(c(d_val, 40L, 32L, 20L, 36L, 24L))
        cand_dbls <- cand_dbls[(s - cand_dbls) >= 1L & (s - cand_dbls) <= 20L]
        pick <- if (length(cand_dbls) > 0L) cand_dbls[1L] else 40L
        out[i] <- paste0("S", s - pick, " \u00b7 D", pick %/% 2L)
      }
    } else if (s >= 61L && s <= 100L && s != 99L) {
      # 2-dart treble + double (try fav_double first, then standard D20/D16/D18/D10/D12/D8)
      cand_dbls <- unique(c(d_val, 40L, 32L, 20L, 36L, 24L, 16L, 38L, 34L, 30L, 28L, 26L, 22L, 18L, 14L, 12L, 10L, 8L, 50L))
      found <- NA_character_
      for (dv in cand_dbls) {
        rem <- s - dv
        if (rem >= 3L && rem <= 60L && (rem %% 3L) == 0L) {
          tr <- rem %/% 3L
          if (tr >= 1L && tr <= 20L) {
            dbl_str <- if (dv == 50L) "Bull" else paste0("D", dv %/% 2L)
            found <- paste0("T", tr, " \u00b7 ", dbl_str)
            break
          }
        }
      }
      out[i] <- if (!is.na(found)) found else pdc_3dart_route(s, fd)
    } else {
      out[i] <- pdc_3dart_route(s, fd)
    }
  }
  out
}

#' Compute player-specific checkout & setup tendencies (`2..220`)
#'
#' Produces a compact table for interactive 501 Leg Lab & SVG dartboard
#' overlays: includes `_tour_avg` for every valid score `2..220` (excluding
#' bogeys `169, 168, 166, 165, 163, 162, 159`) plus individual players for
#' scores where `n_visits >= min_visits`.
#'
#' @param visits Tibble of raw visits (`player_key`, `score_before`, `score_after`,
#'   `is_checkout`, `is_bust`).
#' @param ratings Tibble from [estimate_player_ratings()] (for `finishing_cva`).
#' @param checkout_curve Optional tibble from [fit_checkout_curve()].
#' @param doubles_summary Optional tibble from `summarize_fav_doubles()`.
#' @param player_keys Character vector of target `player_key`s (e.g. WC 2027
#'   field + Top 150 pros).
#' @param min_visits Minimum visits at a score to emit a player-specific row
#'   (default `3L`).
#' @param prior_n Empirical-Bayes prior strength for `p_checkout_eb` (default `12`).
#' @return Tibble with `player_key`, `score_rem`, `n_visits`, `p_checkout_eb`,
#'   `top_leave`, `preferred_route`.
#' @export
compute_player_checkouts <- function(visits,
                                     ratings,
                                     checkout_curve = NULL,
                                     doubles_summary = NULL,
                                     player_keys = NULL,
                                     min_visits = 3L,
                                     prior_n = 12) {
  bogeys <- c(169L, 168L, 166L, 165L, 163L, 162L, 159L)
  dt <- data.table::as.data.table(visits)
  sub <- dt[!is.na(player_key) & nzchar(player_key) &
              !is.na(score_before) & score_before >= 2L & score_before <= 220L &
              !(score_before %in% bogeys)]
  if (nrow(sub) == 0L) {
    return(tibble::tibble(
      player_key = character(), score_rem = integer(), n_visits = integer(),
      p_checkout_eb = numeric(), top_leave = integer(), preferred_route = character()
    ))
  }

  sub[, hit := as.integer(!is.na(is_checkout) & is_checkout)]
  sub[, valid_leave := (!is.na(is_checkout) & !is_checkout) &
        (is.na(is_bust) | !is_bust) &
        !is.na(score_after) & score_after >= 2L]

  # Tour baseline checkout probabilities (use fit_checkout_curve if supplied for smooth 2..170)
  if (is.null(checkout_curve)) {
    if (!("is_checkout_attempt" %in% names(visits))) {
      visits$is_checkout_attempt <- (!is.na(visits$score_before) & visits$score_before <= 170L)
    }
    checkout_curve <- fit_checkout_curve(visits)
  }
  cc_map <- checkout_curve |>
    dplyr::transmute(score_rem = as.integer(score_before), p_tour = as.numeric(exp_checkout_prob))

  # Tour-level counts & modal leave for 2..220
  tour_cnt <- sub[, .(n_visits = .N, n_hits = sum(hit)), by = .(score_rem = score_before)]
  tour_leaves <- sub[valid_leave == TRUE, .N, by = .(score_rem = score_before, score_after)]
  data.table::setorder(tour_leaves, score_rem, -N, score_after)
  tour_top_leave <- tour_leaves[, .(top_leave = as.integer(score_after[1L])), by = score_rem]

  all_scores <- setdiff(2L:220L, bogeys)
  tour_tbl <- tibble::tibble(score_rem = as.integer(all_scores)) |>
    dplyr::left_join(tibble::as_tibble(tour_cnt), by = "score_rem") |>
    dplyr::left_join(cc_map, by = "score_rem") |>
    dplyr::left_join(tibble::as_tibble(tour_top_leave), by = "score_rem") |>
    dplyr::mutate(
      n_visits = as.integer(dplyr::coalesce(n_visits, 0L)),
      p_tour = dplyr::if_else(
        score_rem <= 170L,
        dplyr::coalesce(p_tour, ifelse(n_visits > 0L, n_hits / n_visits, 0.05)),
        0.0
      ),
      player_key = "_tour_avg",
      p_checkout_eb = round(p_tour, 4),
      preferred_route = infer_checkout_route(score_rem, fav_double = "D20", top_leave = top_leave)
    )

  tour_out <- tour_tbl |>
    dplyr::select(player_key, score_rem, n_visits, p_checkout_eb, top_leave, preferred_route)

  # Filter to target player_keys
  if (is.null(player_keys)) {
    player_keys <- unique(sub$player_key)
  } else {
    player_keys <- unique(as.character(player_keys))
    player_keys <- player_keys[!is.na(player_keys) & nzchar(player_keys) & player_keys != "_tour_avg"]
  }
  if (length(player_keys) == 0L) return(tour_out)

  sub_p <- sub[player_key %in% player_keys]
  if (nrow(sub_p) == 0L) return(tour_out)

  p_cnt <- sub_p[, .(n_visits = .N, n_hits = sum(hit)), by = .(player_key, score_rem = score_before)]
  p_cnt <- p_cnt[n_visits >= as.integer(min_visits)]
  if (nrow(p_cnt) == 0L) return(tour_out)

  p_leaves <- sub_p[valid_leave == TRUE, .N, by = .(player_key, score_rem = score_before, score_after)]
  data.table::setorder(p_leaves, player_key, score_rem, -N, score_after)
  p_top_leave <- p_leaves[, .(top_leave = as.integer(score_after[1L])), by = .(player_key, score_rem)]

  cva_map <- tibble::as_tibble(ratings) |>
    dplyr::select(player_key, finishing_cva) |>
    dplyr::distinct(player_key, .keep_all = TRUE)

  if (is.null(doubles_summary)) {
    dbl_tbl <- compute_player_doubles(visits, player_keys = player_keys)
    doubles_summary <- summarize_fav_doubles(dbl_tbl)
  }

  p_out <- tibble::as_tibble(p_cnt) |>
    dplyr::left_join(tibble::as_tibble(p_top_leave), by = c("player_key", "score_rem")) |>
    dplyr::left_join(tour_tbl |> dplyr::select(score_rem, p_tour), by = "score_rem") |>
    dplyr::left_join(cva_map, by = "player_key") |>
    dplyr::left_join(doubles_summary |> dplyr::select(player_key, fav_double_1), by = "player_key") |>
    dplyr::mutate(
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      fav_double_1 = dplyr::coalesce(fav_double_1, "D20"),
      p_prior = dplyr::if_else(
        score_rem <= 170L,
        stats::plogis(stats::qlogis(pmin(0.995, pmax(0.005, p_tour))) + 2.5 * finishing_cva),
        0.0
      ),
      p_checkout_eb = dplyr::if_else(
        score_rem <= 170L,
        round((n_hits + prior_n * p_prior) / (n_visits + prior_n), 4),
        0.0
      ),
      score_rem = as.integer(score_rem),
      n_visits = as.integer(n_visits),
      top_leave = as.integer(top_leave),
      preferred_route = infer_checkout_route(score_rem, fav_double = fav_double_1, top_leave = top_leave)
    ) |>
    dplyr::select(player_key, score_rem, n_visits, p_checkout_eb, top_leave, preferred_route) |>
    dplyr::arrange(player_key, score_rem)

  dplyr::bind_rows(tour_out, p_out)
}

#' Compute player-level 5-bucket scoring visit kernel, ton+ CO rate & 9-darters
#'
#' Computes shrunk scoring-phase (`score_before > 170`) visit probabilities
#' (`p_visit_180`, `p_visit_140`, `p_visit_100`, `p_visit_60`, `p_visit_sub60`,
#' summing to `1.0`), `pct_ton_plus_co` (`100..170` 1-visit checkout conversion
#' rate, `0..1`), and optional `career_9darters` & `p_9darter_leg` from `legs`.
#'
#' @param visits Tibble of raw visits.
#' @param legs Optional tibble of raw legs (`p1_key`, `p2_key`, `winner_side`,
#'   `is_nine_darter`).
#' @param prior_n Empirical-Bayes prior strength for scoring buckets (default `40`).
#' @return Tibble keyed by `player_key`.
#' @export
compute_scoring_kernel <- function(visits, legs = NULL, prior_n = 40) {
  dt <- data.table::as.data.table(visits)
  sc <- dt[!is.na(player_key) & nzchar(player_key) &
             !is.na(score_before) & score_before > 170L &
             !is.na(turn_score) & turn_score >= 0L & turn_score <= 180L]

  if (nrow(sc) == 0L) {
    return(tibble::tibble(
      player_key = character(),
      p_visit_180 = numeric(), p_visit_140 = numeric(), p_visit_100 = numeric(),
      p_visit_60 = numeric(), p_visit_sub60 = numeric(),
      pct_ton_plus_co = numeric(), career_9darters = integer(), p_9darter_leg = numeric()
    ))
  }

  sc[, `:=`(
    b180 = as.integer(turn_score == 180L),
    b140 = as.integer(turn_score >= 140L & turn_score <= 179L),
    b100 = as.integer(turn_score >= 100L & turn_score <= 139L),
    b60  = as.integer(turn_score >= 60L & turn_score <= 99L),
    bsub = as.integer(turn_score < 60L)
  )]

  t_p180 <- mean(sc$b180)
  t_p140 <- mean(sc$b140)
  t_p100 <- mean(sc$b100)
  t_p60  <- mean(sc$b60)
  t_psub <- mean(sc$bsub)

  p_sc <- sc[, .(
    n_sc = .N,
    c180 = sum(b180), c140 = sum(b140), c100 = sum(b100),
    c60 = sum(b60), csub = sum(bsub)
  ), by = player_key]

  p_sc[, `:=`(
    p_visit_180   = (c180 + prior_n * t_p180) / (n_sc + prior_n),
    p_visit_140   = (c140 + prior_n * t_p140) / (n_sc + prior_n),
    p_visit_100   = (c100 + prior_n * t_p100) / (n_sc + prior_n),
    p_visit_60    = (c60  + prior_n * t_p60)  / (n_sc + prior_n),
    p_visit_sub60 = (csub + prior_n * t_psub) / (n_sc + prior_n)
  )]
  # Normalize exact sum to 1.0000
  p_sc[, p_sum := p_visit_180 + p_visit_140 + p_visit_100 + p_visit_60 + p_visit_sub60]
  p_sc[, `:=`(
    p_visit_180   = round(p_visit_180 / p_sum, 4),
    p_visit_140   = round(p_visit_140 / p_sum, 4),
    p_visit_100   = round(p_visit_100 / p_sum, 4),
    p_visit_60    = round(p_visit_60  / p_sum, 4),
    p_visit_sub60 = round(1 - round(p_visit_180 / p_sum, 4) -
                            round(p_visit_140 / p_sum, 4) -
                            round(p_visit_100 / p_sum, 4) -
                            round(p_visit_60 / p_sum, 4), 4)
  )]

  # Ton-plus (100..170 excluding bogeys) 1-visit checkout conversion rate
  bogeys <- c(169L, 168L, 166L, 165L, 163L, 162L, 159L)
  tp <- dt[!is.na(player_key) & nzchar(player_key) &
             !is.na(score_before) & score_before >= 100L & score_before <= 170L &
             !(score_before %in% bogeys)]
  t_tp_rate <- if (nrow(tp) > 0L) mean(!is.na(tp$is_checkout) & tp$is_checkout) else 0.105
  p_tp <- tp[, .(n_tp = .N, h_tp = sum(!is.na(is_checkout) & is_checkout)), by = player_key]
  p_tp[, pct_ton_plus_co := round((h_tp + 25 * t_tp_rate) / (n_tp + 25), 4)]

  res <- tibble::as_tibble(p_sc[, .(player_key, p_visit_180, p_visit_140, p_visit_100, p_visit_60, p_visit_sub60)]) |>
    dplyr::left_join(tibble::as_tibble(p_tp[, .(player_key, pct_ton_plus_co)]), by = "player_key") |>
    dplyr::mutate(pct_ton_plus_co = dplyr::coalesce(pct_ton_plus_co, round(t_tp_rate, 4)))

  # Career 9-darters & per-leg 9-darter rate from legs
  if (!is.null(legs) && nrow(legs) > 0L && all(c("p1_key", "p2_key", "winner_side", "is_nine_darter") %in% names(legs))) {
    lg <- data.table::as.data.table(legs)
    lg_long <- data.table::rbindlist(list(
      lg[!is.na(p1_key) & nzchar(p1_key), .(
        player_key = p1_key,
        hit_9d = as.integer(!is.na(is_nine_darter) & is_nine_darter & winner_side == "home")
      )],
      lg[!is.na(p2_key) & nzchar(p2_key), .(
        player_key = p2_key,
        hit_9d = as.integer(!is.na(is_nine_darter) & is_nine_darter & winner_side == "away")
      )]
    ))
    p_9d <- lg_long[, .(
      n_pbp_legs = .N,
      career_9darters = as.integer(sum(hit_9d))
    ), by = player_key]
    tour_9d_rate <- if (sum(p_9d$n_pbp_legs) > 0L) {
      max(0.0002, sum(p_9d$career_9darters) / sum(p_9d$n_pbp_legs))
    } else {
      0.0004
    }
    p_9d[, p_9darter_leg := round((career_9darters + 2500 * tour_9d_rate) / (n_pbp_legs + 2500), 6)]
    res <- res |>
      dplyr::left_join(tibble::as_tibble(p_9d[, .(player_key, career_9darters, p_9darter_leg)]),
                       by = "player_key") |>
      dplyr::mutate(
        career_9darters = as.integer(dplyr::coalesce(career_9darters, 0L)),
        p_9darter_leg = dplyr::coalesce(p_9darter_leg, round(tour_9d_rate, 6))
      )
  } else {
    res$career_9darters <- 0L
    res$p_9darter_leg <- 0.0004
  }

  res
}

#' Predict Match-Level Winning Double & Checkout Colour (Red vs Green) Fair Odds
#'
#' Computes the probability distribution over which double bed (`D20`, `D16`,
#' `D10`, ..., `Bull`, `Other`) closes the match, weighting each player's
#' Empirical-Bayes `hit_share` by their match win probability (`p1_win` and
#' `1 - p1_win`), plus the implied Red vs Green winning checkout colour odds.
#'
#' @param p1 Player 1 name or `player_key`.
#' @param p2 Player 2 name or `player_key`.
#' @param p1_win Probability Player 1 wins the match (`0..1`).
#' @param player_doubles Tibble from [compute_player_doubles()].
#' @return A list with `doubles` (11-row tibble of `double_bed`, `bed_color`,
#'   `prob`, `fair_odds`, `p1_share`, `p2_share`) and `color` (2-row tibble of
#'   `Red` and `Green` winning checkout probabilities & fair odds).
#' @export
predict_winning_double <- function(p1, p2, p1_win, player_doubles) {
  k1 <- make_player_key(normalize_player_name(p1))
  k2 <- make_player_key(normalize_player_name(p2))
  d <- tibble::as_tibble(player_doubles)
  tour <- d |> dplyr::filter(player_key == "_tour_avg")

  get_prof <- function(k) {
    sub <- d |> dplyr::filter(player_key == k)
    if (nrow(sub) == 0L) tour else sub
  }

  d1 <- get_prof(k1) |> dplyr::select(double_bed, bed_color, p1_share = hit_share)
  d2 <- get_prof(k2) |> dplyr::select(double_bed, p2_share = hit_share)

  out <- d1 |>
    dplyr::left_join(d2, by = "double_bed") |>
    dplyr::mutate(
      prob = p1_win * p1_share + (1 - p1_win) * p2_share,
      prob = prob / sum(prob),
      fair_odds = round(1 / pmax(1e-6, prob), 2),
      prob = round(prob, 4)
    ) |>
    dplyr::arrange(dplyr::desc(prob))

  p_red <- sum(ifelse(out$bed_color == "Red", out$prob, ifelse(out$bed_color == "Mixed", 0.45 * out$prob, 0)))
  p_red <- min(0.99, max(0.01, p_red))
  color_tbl <- tibble::tibble(
    color = c("Red", "Green"),
    prob = round(c(p_red, 1 - p_red), 4),
    fair_odds = round(1 / c(p_red, 1 - p_red), 2)
  )

  list(doubles = out, color = color_tbl)
}

#' Predict Tournament-Wide Championship-Winning Double Market
#'
#' Aggregates every contender's `p_Winner` from [simulate_wc_bracket()] against
#' their Empirical-Bayes winning double distribution (`hit_share`) to produce
#' fair probabilities and odds for the tournament's Championship-Winning Double.
#'
#' @param wc_sim_summary 128-row summary tibble from [simulate_wc_bracket()].
#' @param player_doubles Tibble from [compute_player_doubles()].
#' @return 11-row tibble with `double_bed`, `bed_color`, `prob`, `fair_odds`,
#'   and `top_driver` (contender contributing the most probability mass to that bed).
#' @export
predict_tournament_winning_double <- function(wc_sim_summary, player_doubles) {
  sim <- tibble::as_tibble(wc_sim_summary) |>
    dplyr::select(player_key, player_name, p_Winner)
  d <- tibble::as_tibble(player_doubles)
  tour <- d |>
    dplyr::filter(player_key == "_tour_avg") |>
    dplyr::select(double_bed, bed_color, tour_hs = hit_share)

  p_only <- d |>
    dplyr::filter(player_key != "_tour_avg") |>
    dplyr::select(player_key, double_bed, hit_share)

  grid <- dplyr::cross_join(sim, tour) |>
    dplyr::left_join(p_only, by = c("player_key", "double_bed")) |>
    dplyr::mutate(
      hs = dplyr::coalesce(hit_share, tour_hs),
      contrib = p_Winner * hs
    )

  tot_w <- sum(sim$p_Winner, na.rm = TRUE)
  if (tot_w <= 0) tot_w <- 1

  grid |>
    dplyr::arrange(double_bed, dplyr::desc(contrib)) |>
    dplyr::group_by(double_bed, bed_color) |>
    dplyr::summarise(
      prob = sum(contrib, na.rm = TRUE) / tot_w,
      top_driver = dplyr::first(player_name),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      prob = prob / sum(prob),
      fair_odds = round(1 / pmax(1e-6, prob), 2),
      prob = round(prob, 4)
    ) |>
    dplyr::arrange(dplyr::desc(prob))
}
