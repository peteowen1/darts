#' Generalized Year-Round PDC Tournament & Premier League Simulators
#'
#' Extends the World Championship engine to simulate **any** PDC Major knockout
#' bracket (8, 16, 32, 64, or 128 players; leg-play or set-play — e.g., World
#' Matchplay, World Grand Prix, European Championship, UK Open, Masters) and the
#' 8-player, 16-night **PDC Premier League Darts** season + Finals Night Playoffs.
#'
#' @name simulate-tour
NULL

#' Vectorized leg-format match simulator (fast helper for tournament loops)
#'
#' @keywords internal
sim_match_legs_vec <- function(p_hold_1,
                               p_hold_2,
                               first_to_legs = 10L,
                               p_bull_1 = 0.5) {
  n_sims <- length(p_hold_1)
  L <- as.integer(first_to_legs)
  if (length(p_bull_1) == 1L) p_bull_1 <- rep(p_bull_1, n_sims)
  p1_starts <- stats::runif(n_sims) < p_bull_1
  l1 <- integer(n_sims)
  l2 <- integer(n_sims)
  active <- seq_len(n_sims)
  for (lg in seq_len(2L * L - 1L)) {
    if (length(active) == 0L) break
    srv1 <- if ((lg %% 2L) == 1L) p1_starts[active] else !p1_starts[active]
    p1w <- ifelse(srv1, p_hold_1[active], 1 - p_hold_2[active])
    w1 <- stats::runif(length(active)) < p1w
    l1[active] <- l1[active] + as.integer(w1)
    l2[active] <- l2[active] + as.integer(!w1)
    active <- active[l1[active] < L & l2[active] < L]
  }
  l1 >= L
}

#' Extract Model v6 skill table for a vector of player names or keys
#'
#' @keywords internal
prepare_tour_players <- function(players, ratings, default_avg = 85.0,
                                 default_bt = -0.25, default_sd = 3.5) {
  if (is.character(players)) {
    dr <- tibble::tibble(
      slot = seq_along(players),
      player_name = players,
      player_key = make_player_key(normalize_player_name(players))
    )
  } else {
    dr <- tibble::as_tibble(players)
    if (!("slot" %in% names(dr))) dr$slot <- seq_len(nrow(dr))
    if (!("player_key" %in% names(dr))) {
      dr$player_key <- make_player_key(normalize_player_name(dr$player_name))
    }
    dr <- dplyr::arrange(dr, slot)
  }

  r_use <- ratings
  if (!("stage_delta" %in% names(r_use))) r_use$stage_delta <- 0
  if (!("bt_theta" %in% names(r_use))) r_use$bt_theta <- (r_use$itg_rating - 88) * 0.10
  if (!("major_exp" %in% names(r_use))) {
    r_use$major_exp <- if ("n_major_matches" %in% names(r_use)) log1p(dplyr::coalesce(r_use$n_major_matches, 0)) else 0
  }
  if (!("rating_sd" %in% names(r_use))) r_use$rating_sd <- 1.5

  dr |>
    dplyr::left_join(
      r_use |>
        dplyr::distinct(player_key, .keep_all = TRUE) |>
        dplyr::select(player_key, itg_rating, rating_sd, bt_theta, avg_skill,
                      finishing_cva, stage_delta, major_exp),
      by = "player_key"
    ) |>
    dplyr::mutate(
      avg_skill = dplyr::coalesce(avg_skill, default_avg),
      itg_rating = dplyr::coalesce(itg_rating, default_avg),
      rating_sd = dplyr::coalesce(rating_sd, default_sd),
      bt_theta = dplyr::coalesce(bt_theta, default_bt),
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      stage_delta = dplyr::coalesce(stage_delta, 0),
      major_exp = dplyr::coalesce(major_exp, 0)
    )
}

#' Simulate any power-of-2 PDC knockout tournament (8 to 128 players)
#'
#' Supports both leg-format majors (World Matchplay, European Championship,
#' Masters, Players Championship Finals) and set-format majors (World Grand
#' Prix, World Championship).
#'
#' @param players Character vector of bracket-ordered player names (length must
#'   be a power of 2: `8, 16, 32, 64, 128`) or a draw tibble with `slot`,
#'   `player_name`, `player_key`.
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param round_formats Tibble with `round` (`1..log2(N)`), `format` (`"legs"`
#'   or `"sets"`), `first_to` (legs or sets required to win), and optional
#'   `first_to_legs` (default `3L` for sets) & `tiebreak` (default `FALSE`).
#'   If `NULL`, defaults to standard World Matchplay / PDC leg-play formats.
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param n_sims Number of Monte Carlo tournament simulations (default `20000L`).
#' @param uncertainty_scale Multiplier on `rating_sd` for tournament-week skill
#'   draws (default `0.85`).
#' @param seed Random seed for reproducibility.
#' @return A list with `summary` (one row per player with round-reach probs &
#'   `odds_Winner`) and `n_sims`.
#' @export
simulate_knockout_bracket <- function(players,
                                      ratings,
                                      round_formats = NULL,
                                      model = fit_leg_model(),
                                      n_sims = 20000L,
                                      uncertainty_scale = 0.85,
                                      seed = 2027L) {
  dr <- prepare_tour_players(players, ratings)
  n_pl <- nrow(dr)
  n_rds <- as.integer(round(log2(n_pl)))
  if (n_pl < 4L || 2L^n_rds != n_pl) {
    cli::cli_abort("Bracket size must be a power of 2 (4..128), got {n_pl}.")
  }

  if (is.null(round_formats)) {
    # Sensible default leg-play major ladder (e.g. World Matchplay / Euro Championship)
    default_ft <- utils::tail(c(6L, 6L, 10L, 11L, 16L, 17L, 18L), n_rds)
    round_formats <- tibble::tibble(
      round = seq_len(n_rds),
      format = rep("legs", n_rds),
      first_to = as.integer(default_ft),
      first_to_legs = rep(3L, n_rds),
      tiebreak = rep(FALSE, n_rds)
    )
  }
  if (!("first_to_legs" %in% names(round_formats))) round_formats$first_to_legs <- 3L
  if (!("tiebreak" %in% names(round_formats))) round_formats$tiebreak <- FALSE

  set.seed(seed)
  n_sims <- as.integer(n_sims)
  eta_sc <- model$eta_scale %||% 1.0
  b_maj <- model$b_major_exp %||% 0
  base_eta <- eta_sc * (
    model$b_avg * dr$avg_skill +
      model$b_bt * dr$bt_theta +
      model$b_cva * dr$finishing_cva +
      model$b_stage * dr$stage_delta +
      b_maj * dr$major_exp
  )
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc
  eta_mat <- matrix(base_eta, nrow = n_pl, ncol = n_sims)
  if (uncertainty_scale > 0) {
    eta_mat <- eta_mat + matrix(
      stats::rnorm(n_pl * n_sims, 0, rep(uncertainty_scale * dr$rating_sd * eta_per_3da, n_sims)),
      nrow = n_pl, ncol = n_sims
    )
  }

  alive <- matrix(rep(seq_len(n_pl), times = n_sims), nrow = n_pl, ncol = n_sims)
  reach <- matrix(0L, nrow = n_pl, ncol = n_rds)
  rd_labels <- vapply(seq_len(n_rds), function(rd) {
    rem <- n_pl / (2L^rd)
    if (rem == 1L) "Winner" else if (rem == 2L) "Final" else if (rem == 4L) "SF" else if (rem == 8L) "QF" else paste0("L", rem)
  }, character(1))
  colnames(reach) <- rd_labels

  col_idx <- seq_len(n_sims)
  for (rd in seq_len(n_rds)) {
    fmt <- round_formats[round_formats$round == rd, , drop = FALSE][1, ]
    n_m <- nrow(alive) / 2L
    is_sets <- identical(as.character(fmt$format), "sets")
    ft <- as.integer(fmt$first_to)
    msd <- if (is_sets) {
      (model$match_form_sd_sets %||% 0.40) * sqrt(3 / ft)^0.35
    } else {
      (model$match_form_sd %||% 0.25) * sqrt(6 / max(6, ft))^0.25
    }
    next_alive <- matrix(0L, nrow = n_m, ncol = n_sims)

    for (m in seq_len(n_m)) {
      p1_idx <- alive[2L * m - 1L, ]
      p2_idx <- alive[2L * m, ]
      eta_diff <- eta_mat[cbind(p1_idx, col_idx)] - eta_mat[cbind(p2_idx, col_idx)]
      if (msd > 0) eta_diff <- eta_diff + stats::rnorm(n_sims, 0, msd)
      ph1 <- stats::plogis(model$b0 + eta_diff)
      ph2 <- stats::plogis(model$b0 - eta_diff)
      pb1 <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_diff)))

      p1_won <- if (is_sets) {
        sim_match_sets_vec(ph1, ph2, first_to_sets = ft,
                           first_to_legs = as.integer(fmt$first_to_legs),
                           p_bull_1 = pb1, tiebreak_deciding_set = isTRUE(fmt$tiebreak))
      } else {
        sim_match_legs_vec(ph1, ph2, first_to_legs = ft, p_bull_1 = pb1)
      }
      w_idx <- ifelse(p1_won, p1_idx, p2_idx)
      next_alive[m, ] <- w_idx
      reach[, rd] <- reach[, rd] + tabulate(w_idx, nbins = n_pl)
    }
    alive <- next_alive
  }

  prob_df <- tibble::as_tibble(reach / n_sims)
  names(prob_df) <- paste0("p_", rd_labels)
  out <- dplyr::bind_cols(
    dr |> dplyr::select(slot, player_name, player_key, itg_rating, rating_sd),
    prob_df
  ) |>
    dplyr::mutate(
      odds_Winner = round(1 / pmax(1e-5, p_Winner), 2)
    ) |>
    dplyr::arrange(dplyr::desc(p_Winner))

  list(summary = out, n_sims = n_sims)
}

#' Simulate an 8-player PDC Premier League Darts season + Finals Night Playoffs
#'
#' Models `n_nights` (default `16`) weekly 8-player knockout mini-tournaments
#' (`first_to_legs = 6L`; points: `5` Winner, `3` Runner-Up, `2` SF, `0` QF),
#' followed by the Top-4 Finals Night Playoffs (`1 vs 4` & `2 vs 3` `FT10`,
#' Final `FT11`).
#'
#' @param players Character vector of 8 player names (or 8-row tibble).
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param n_nights Number of regular-season nights (default `16L`).
#' @param first_to_legs Legs required per regular-night match (default `6L`).
#' @param playoff_sf_legs Legs required in Finals Night semi-finals (default `10L`).
#' @param playoff_final_legs Legs required in Finals Night final (default `11L`).
#' @param n_sims Number of season simulations (default `5000L`).
#' @param uncertainty_scale Multiplier on `rating_sd` for season-level skill draw.
#' @param seed Random seed for reproducibility.
#' @return A list with `summary` (8-row tibble: `exp_points`, `exp_night_wins`,
#'   `p_top4`, `p_final`, `p_winner`, `odds_top4`, `odds_winner`) and `n_sims`.
#' @export
simulate_premier_league <- function(players,
                                    ratings,
                                    model = fit_leg_model(),
                                    n_nights = 16L,
                                    first_to_legs = 6L,
                                    playoff_sf_legs = 10L,
                                    playoff_final_legs = 11L,
                                    n_sims = 5000L,
                                    uncertainty_scale = 0.70,
                                    seed = 2027L) {
  dr <- prepare_tour_players(players, ratings)
  if (nrow(dr) != 8L) {
    cli::cli_abort("Premier League requires exactly 8 players, got {nrow(dr)}.")
  }
  set.seed(seed)
  n_sims <- as.integer(n_sims)
  n_nights <- as.integer(n_nights)

  eta_sc <- model$eta_scale %||% 1.0
  b_maj <- model$b_major_exp %||% 0
  base_eta <- eta_sc * (
    model$b_avg * dr$avg_skill + model$b_bt * dr$bt_theta +
      model$b_cva * dr$finishing_cva + model$b_stage * dr$stage_delta +
      b_maj * dr$major_exp
  )
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc
  eta_mat <- matrix(base_eta, nrow = 8L, ncol = n_sims)
  if (uncertainty_scale > 0) {
    eta_mat <- eta_mat + matrix(
      stats::rnorm(8L * n_sims, 0, rep(uncertainty_scale * dr$rating_sd * eta_per_3da, n_sims)),
      nrow = 8L, ncol = n_sims
    )
  }

  msd_reg <- model$match_form_sd %||% 0.25
  msd_po  <- msd_reg * sqrt(6 / playoff_sf_legs)^0.25
  col_idx <- seq_len(n_sims)

  sim_pair <- function(p1_v, p2_v, ft, msd) {
    ed <- eta_mat[cbind(p1_v, col_idx)] - eta_mat[cbind(p2_v, col_idx)] + stats::rnorm(n_sims, 0, msd)
    ph1 <- stats::plogis(model$b0 + ed)
    ph2 <- stats::plogis(model$b0 - ed)
    pb1 <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * ed)))
    w1 <- sim_match_legs_vec(ph1, ph2, first_to_legs = ft, p_bull_1 = pb1)
    list(win = ifelse(w1, p1_v, p2_v), lose = ifelse(w1, p2_v, p1_v))
  }

  pts <- matrix(0, nrow = 8L, ncol = n_sims)
  night_wins <- matrix(0L, nrow = 8L, ncol = n_sims)

  for (nt in seq_len(n_nights)) {
    # Randomize 8-player bracket order each night (approximating balanced PDC rotation)
    perm <- sample.int(8L)
    qf1 <- sim_pair(rep(perm[1], n_sims), rep(perm[2], n_sims), first_to_legs, msd_reg)
    qf2 <- sim_pair(rep(perm[3], n_sims), rep(perm[4], n_sims), first_to_legs, msd_reg)
    qf3 <- sim_pair(rep(perm[5], n_sims), rep(perm[6], n_sims), first_to_legs, msd_reg)
    qf4 <- sim_pair(rep(perm[7], n_sims), rep(perm[8], n_sims), first_to_legs, msd_reg)

    sf1 <- sim_pair(qf1$win, qf2$win, first_to_legs, msd_reg)
    sf2 <- sim_pair(qf3$win, qf4$win, first_to_legs, msd_reg)
    fin <- sim_pair(sf1$win, sf2$win, first_to_legs, msd_reg)

    # Award PDC Premier League night points: 2 (SF loser), 3 (Runner-up), 5 (Night Winner)
    pts[cbind(sf1$lose, col_idx)] <- pts[cbind(sf1$lose, col_idx)] + 2
    pts[cbind(sf2$lose, col_idx)] <- pts[cbind(sf2$lose, col_idx)] + 2
    pts[cbind(fin$lose, col_idx)] <- pts[cbind(fin$lose, col_idx)] + 3
    pts[cbind(fin$win, col_idx)]  <- pts[cbind(fin$win, col_idx)] + 5
    night_wins[cbind(fin$win, col_idx)] <- night_wins[cbind(fin$win, col_idx)] + 1L
  }

  # Add tiny random tie-break jitter representing leg difference
  pts_tb <- pts + matrix(stats::runif(8L * n_sims, 0, 0.01), nrow = 8L, ncol = n_sims)
  ord_mat <- apply(pts_tb, 2L, function(x) order(x, decreasing = TRUE))
  s1 <- ord_mat[1L, ]; s2 <- ord_mat[2L, ]; s3 <- ord_mat[3L, ]; s4 <- ord_mat[4L, ]

  top4_cnt <- tabulate(c(s1, s2, s3, s4), nbins = 8L)
  po_sf1 <- sim_pair(s1, s4, playoff_sf_legs, msd_po)
  po_sf2 <- sim_pair(s2, s3, playoff_sf_legs, msd_po)
  po_fin <- sim_pair(po_sf1$win, po_sf2$win, playoff_final_legs, msd_po)

  fin_cnt <- tabulate(c(po_sf1$win, po_sf2$win), nbins = 8L)
  win_cnt <- tabulate(po_fin$win, nbins = 8L)

  out <- dr |>
    dplyr::select(player_name, player_key, itg_rating) |>
    dplyr::mutate(
      exp_points = round(rowMeans(pts), 2),
      exp_night_wins = round(rowMeans(night_wins), 2),
      p_top4 = round(top4_cnt / n_sims, 4),
      p_final = round(fin_cnt / n_sims, 4),
      p_winner = round(win_cnt / n_sims, 4),
      odds_top4 = round(1 / pmax(1e-4, p_top4), 2),
      odds_winner = round(1 / pmax(1e-4, p_winner), 2)
    ) |>
    dplyr::arrange(dplyr::desc(p_winner))

  list(summary = out, n_sims = n_sims)
}
