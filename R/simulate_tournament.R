#' PDC World Darts Championship 128-Player Bracket Simulator
#'
#' Simulates the full 128-player (7-round) tournament bracket via fast vectorized
#' leg-by-leg/set-by-set Monte Carlo (50,000+ simulations) incorporating:
#' - Orthogonal player skills (`avg_skill`, `elo`, `finishing_cva`, `stage_delta`)
#' - Epistemic & tournament-week player form uncertainty (`uncertainty_scale * rating_sd`)
#' - Match-day form variance (`model$match_form_sd`, drawn independently per match!)
#' - Official PDC World Championship round formats & deciding-set tie-break rules
#' - Optional live-state locking of completed matches
#'
#' @name simulate-tournament
NULL

#' Simulate the 128-player PDC World Championship via Monte Carlo
#'
#' @param draw 128-row ordered bracket tibble from [wc_fetch_draw()].
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param format_tbl Round format table (defaults to [wc_format_2027()]).
#' @param n_sims Number of Monte Carlo tournament simulations (default `50000L`).
#' @param uncertainty_scale Multiplier on `rating_sd` (in 3DA points) for
#'   tournament-week / epistemic player skill draws (default `0.75`).
#' @param completed_results Optional tibble of locked completed matches with
#'   columns `round` (1..7), `match_num` (1..64), `winner_key`.
#' @param seed Random seed for reproducibility.
#' @param default_avg Fallback `avg_skill` for unseen regional qualifiers.
#' @param default_bt Fallback `bt_theta` for unseen regional qualifiers.
#' @param default_sd Fallback `rating_sd` for unseen qualifiers.
#' @return A list with `summary` (128-row tibble), `r1_matchups` (64-row tibble),
#'   and `n_sims`.
#' @export
simulate_wc_bracket <- function(draw,
                                ratings,
                                model = fit_leg_model(),
                                format_tbl = wc_format_2027(),
                                n_sims = 50000L,
                                uncertainty_scale = 0.85,
                                completed_results = NULL,
                                seed = 2027L,
                                default_avg = 83.0,
                                default_bt = -0.35,
                                default_sd = 4.5) {
  if (nrow(draw) != 128L) {
    cli::cli_abort("Expected 128-row draw tibble, got {nrow(draw)}.")
  }
  set.seed(seed)
  n_sims <- as.integer(n_sims)

  # Ensure optional columns exist in ratings
  if (!("stage_delta" %in% names(ratings))) ratings$stage_delta <- 0
  if (!("stage_split_eb" %in% names(ratings))) ratings$stage_split_eb <- 0
  if (!("bt_theta" %in% names(ratings))) ratings$bt_theta <- (ratings$itg_rating - 88) * 0.10
  if (!("major_exp" %in% names(ratings))) {
    ratings$major_exp <- if ("n_major_matches" %in% names(ratings)) log1p(dplyr::coalesce(ratings$n_major_matches, 0)) else 0
  }

  dr <- draw |>
    dplyr::arrange(slot) |>
    dplyr::left_join(
      ratings |>
        dplyr::select(player_key, itg_rating, rating_sd, bt_theta, elo, avg_skill,
                      scoring_skill, finishing_cva, stage_delta, stage_split_eb, major_exp, n_matches, eff_legs_total),
      by = "player_key"
    ) |>
    dplyr::mutate(
      is_unseen = is.na(avg_skill) | dplyr::coalesce(n_matches, 0L) <= 0L,
      avg_skill = dplyr::coalesce(avg_skill, default_avg),
      itg_rating = dplyr::coalesce(itg_rating, default_avg),
      rating_sd = dplyr::coalesce(rating_sd, default_sd),
      bt_theta = dplyr::coalesce(bt_theta, default_bt),
      elo = dplyr::coalesce(elo, 1340),
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      stage_delta = dplyr::coalesce(stage_delta, 0),
      stage_split_eb = dplyr::coalesce(stage_split_eb, 0),
      major_exp = dplyr::coalesce(major_exp, 0),
      pre_avg_skill = avg_skill,
      live_n = 0L,
      live_avg = NA_real_,
      live_delta = 0
    )

  # Optional live within-tournament momentum update via shared helper in R/player_ratings.R
  dr <- apply_live_tournament_momentum(dr, completed_results)

  # Pre-compute each player's baseline leg-logit skill contribution (with v6 eta_scale!)
  b_maj <- model$b_major_exp %||% 0
  eta_sc <- model$eta_scale %||% 1.0
  base_eta <- eta_sc * (
    model$b_avg * dr$avg_skill +
      model$b_bt * dr$bt_theta +
      model$b_cva * dr$finishing_cva +
      model$b_stage * dr$stage_delta +
      b_maj * dr$major_exp
  )

  # Tournament-week + epistemic skill draw on leg-logit scale
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc
  if (uncertainty_scale > 0) {
    eta_mat <- matrix(base_eta, nrow = 128L, ncol = n_sims) +
      matrix(
        stats::rnorm(128L * n_sims, 0, rep(uncertainty_scale * dr$rating_sd * eta_per_3da, n_sims)),
        nrow = 128L, ncol = n_sims
      )
  } else {
    eta_mat <- matrix(base_eta, nrow = 128L, ncol = n_sims)
  }

  # Use set-format calibrated match_form_sd_sets when available (scales down slightly for longer Bo7-Bo13 matches)
  match_sd_base <- model$match_form_sd_sets %||% model$match_form_sd %||% 0
  alive <- matrix(rep(1:128, times = n_sims), nrow = 128L, ncol = n_sims)
  reach_counts <- matrix(0L, nrow = 128L, ncol = 7L)
  colnames(reach_counts) <- c("L64", "L32", "L16", "QF", "SF", "Final", "Winner")

  locked_map <- list()
  r1_completed_map <- list()
  rounds_won <- integer(128L)
  is_eliminated <- rep(FALSE, 128L)
  unmatched_winners <- character()
  if (!is.null(completed_results) && nrow(completed_results) > 0L) {
    has_scores <- all(c("score1", "score2") %in% names(completed_results))
    for (ri in seq_len(nrow(completed_results))) {
      rd_i <- as.integer(completed_results$round[ri])
      m_i <- as.integer(completed_results$match_num[ri])
      key <- paste0(rd_i, "_", m_i)
      wk <- as.character(completed_results$winner_key[ri])
      w_idx <- match(wk, dr$player_key)
      if (!is.na(w_idx)) {
        locked_map[[key]] <- w_idx
        if (rd_i > rounds_won[w_idx]) rounds_won[w_idx] <- rd_i
        if (rd_i == 1L) {
          r1_completed_map[[as.character(m_i)]] <- list(
            winner_key = wk,
            score1 = if (has_scores) as.integer(completed_results$score1[ri]) else NA_integer_,
            score2 = if (has_scores) as.integer(completed_results$score2[ri]) else NA_integer_
          )
        }
      } else {
        unmatched_winners <- c(unmatched_winners, sprintf("R%d M%d (%s)", rd_i, m_i, wk))
      }
      if (all(c("p1_key", "p2_key") %in% names(completed_results)) && !is.na(w_idx)) {
        p1_i <- match(completed_results$p1_key[ri], dr$player_key)
        p2_i <- match(completed_results$p2_key[ri], dr$player_key)
        loser_i <- if (!is.na(p1_i) && p1_i != w_idx) p1_i else if (!is.na(p2_i) && p2_i != w_idx) p2_i else NA_integer_
        if (!is.na(loser_i)) is_eliminated[loser_i] <- TRUE
      }
    }
    if (length(unmatched_winners) > 0L) {
      cli::cli_warn(
        "Unmatched winner_key in completed_results (not locked): {paste(unmatched_winners, collapse = ', ')}"
      )
    }
  }

  # Rao-Blackwellized round simulation: precompute exact 1D match-win LUT per round
  # Conditional on eta_mat[, s], independent per-match form noise + leg-by-leg play
  # collapses exactly to Bernoulli(f_rd(eta_diff)) - ~50-100x faster, identical distribution!
  col_offsets <- (seq_len(n_sims) - 1L) * 128L
  ss_beta <- model$stage_split_beta %||% 0.0
  use_ss  <- is.finite(ss_beta) && ss_beta != 0.0
  ss_vec  <- dr$stage_split_eb

  for (rd in 1:7) {
    n_matches <- nrow(alive) / 2L
    fmt <- format_tbl[format_tbl$round == rd, , drop = FALSE]
    # Mild format-length scaling: longer Bo9-Bo13 matches average out short-term form noise slightly
    match_sd <- match_sd_base * sqrt(3 / fmt$first_to_sets)^0.35
    lut <- build_match_win_lut(
      b0 = model$b0,
      match_sd = match_sd,
      format = "sets",
      first_to = fmt$first_to_sets,
      first_to_legs = fmt$first_to_legs,
      tiebreak_deciding_set = fmt$tiebreak_deciding_set,
      sudden_death_at = if (is.na(fmt$sudden_death_at)) 5L else fmt$sudden_death_at
    )

    odd_rows <- seq.int(1L, 2L * n_matches - 1L, by = 2L)
    p1_mat <- alive[odd_rows, , drop = FALSE]
    p2_mat <- alive[odd_rows + 1L, , drop = FALSE]

    # Identify locked vs unlocked matches in this round
    locked_m <- integer()
    for (m in seq_len(n_matches)) {
      if (!is.null(locked_map[[paste0(rd, "_", m)]])) {
        locked_m <- c(locked_m, m)
      }
    }
    unlocked_m <- setdiff(seq_len(n_matches), locked_m)

    next_alive <- matrix(0L, nrow = n_matches, ncol = n_sims)

    if (length(unlocked_m) > 0L) {
      u_p1 <- p1_mat[unlocked_m, , drop = FALSE]
      u_p2 <- p2_mat[unlocked_m, , drop = FALSE]
      off_mat <- rep(col_offsets, each = length(unlocked_m))
      eta_diff <- eta_mat[as.integer(u_p1) + off_mat] - eta_mat[as.integer(u_p2) + off_mat]
      p_win <- stats::approx(lut$x, lut$y, xout = eta_diff, rule = 2)$y
      if (use_ss) {
        p_win <- adjust_darts_stage_split(
          p_win,
          stage_split_1 = ss_vec[as.integer(u_p1)],
          stage_split_2 = ss_vec[as.integer(u_p2)],
          stage_split_beta = ss_beta
        )
      }
      p1_won <- stats::runif(length(p_win)) < p_win
      next_alive[unlocked_m, ] <- ifelse(p1_won, u_p1, u_p2)
    }

    for (m in locked_m) {
      w_scalar <- locked_map[[paste0(rd, "_", m)]]
      next_alive[m, ] <- w_scalar
      p1_v <- p1_mat[m, ]
      p2_v <- p2_mat[m, ]
      if (p1_v[1L] == p1_v[n_sims] && p2_v[1L] == p2_v[n_sims]) {
        loser_scalar <- if (w_scalar == p1_v[1L]) p2_v[1L] else if (w_scalar == p2_v[1L]) p1_v[1L] else NA_integer_
        if (!is.na(loser_scalar)) is_eliminated[loser_scalar] <- TRUE
      }
    }

    reach_counts[, rd] <- tabulate(next_alive, nbins = 128L)
    alive <- next_alive
  }

  probs <- reach_counts / n_sims
  safe_odds <- function(p) ifelse(p > 0, round(1 / p, 2), NA_real_)

  # Bracket Path Difficulty & Title Leverage analytics (deterministic, 0 extra MC cost!)
  itg_v <- dr$itg_rating
  r1_opp_r <- numeric(128L)
  exp_opp_r2 <- numeric(128L)
  exp_opp_r3 <- numeric(128L)
  exp_opp_r4 <- numeric(128L)
  q_str <- numeric(128L)
  h_str <- numeric(128L)

  w_avg_safe <- function(idx, w) {
    sw <- sum(w, na.rm = TRUE)
    if (sw > 0) sum(w * itg_v[idx], na.rm = TRUE) / sw else mean(itg_v[idx], na.rm = TRUE)
  }

  for (i in seq_len(128L)) {
    # R1 partner in 2-slot pod
    pair_base <- ((i - 1L) %/% 2L) * 2L
    r1_opp <- if ((i %% 2L) == 1L) i + 1L else i - 1L
    r1_opp_r[i] <- itg_v[r1_opp]

    # R2 potential opponents: the other 2 slots in the 4-slot pod
    pod4_base <- ((i - 1L) %/% 4L) * 4L
    pod4 <- (pod4_base + 1L):(pod4_base + 4L)
    opp2 <- setdiff(pod4, c(i, r1_opp))
    exp_opp_r2[i] <- w_avg_safe(opp2, probs[opp2, "L64"])

    # R3 potential opponents: the other 4 slots in the 8-slot pod
    pod8_base <- ((i - 1L) %/% 8L) * 8L
    pod8 <- (pod8_base + 1L):(pod8_base + 8L)
    opp3 <- setdiff(pod8, pod4)
    exp_opp_r3[i] <- w_avg_safe(opp3, probs[opp3, "L32"])

    # R4 potential opponents: the other 8 slots in the 16-slot section
    pod16_base <- ((i - 1L) %/% 16L) * 16L
    pod16 <- (pod16_base + 1L):(pod16_base + 16L)
    opp4 <- setdiff(pod16, pod8)
    exp_opp_r4[i] <- w_avg_safe(opp4, probs[opp4, "L16"])

    # Quarter & Half top-4 contender strength (excluding self)
    q_idx <- setdiff(which(dr$quarter == dr$quarter[i]), i)
    q_str[i] <- mean(sort(itg_v[q_idx], decreasing = TRUE)[seq_len(min(4L, length(q_idx)))])
    h_grp <- if (i <= 64L) seq_len(64L) else 65L:128L
    h_idx <- setdiff(h_grp, i)
    h_str[i] <- mean(sort(itg_v[h_idx], decreasing = TRUE)[seq_len(min(4L, length(h_idx)))])
  }
  path_diff_qf <- (r1_opp_r + exp_opp_r2 + exp_opp_r3 + exp_opp_r4) / 4
  r1_lev_pp <- ifelse(probs[, "L64"] > 1e-6, 100 * probs[, "Winner"] / probs[, "L64"], 0)

  summary_tbl <- dr |>
    dplyr::select(-pre_avg_skill) |>
    dplyr::mutate(
      p_L64 = probs[, "L64"],
      p_L32 = probs[, "L32"],
      p_L16 = probs[, "L16"],
      p_QF = probs[, "QF"],
      p_SF = probs[, "SF"],
      p_Final = probs[, "Final"],
      p_Winner = probs[, "Winner"],
      odds_L64 = safe_odds(p_L64),
      odds_L32 = safe_odds(p_L32),
      odds_L16 = safe_odds(p_L16),
      odds_QF = safe_odds(p_QF),
      odds_SF = safe_odds(p_SF),
      odds_Final = safe_odds(p_Final),
      odds_Winner = safe_odds(p_Winner),
      r1_opp_rating = round(r1_opp_r, 2),
      path_difficulty_qf = round(path_diff_qf, 2),
      quarter_strength = round(q_str, 2),
      half_strength = round(h_str, 2),
      r1_title_leverage_pp = round(r1_lev_pp, 3),
      rounds_won = rounds_won,
      is_eliminated = is_eliminated,
      n_matches_completed = as.integer(if (!is.null(completed_results)) nrow(completed_results) else 0L),
      last_updated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    )

  # Exact (match-form-integrated) Round 1 matchup table (64 matches, pre-match skill — no post-match leakage)
  fmt1 <- format_tbl[format_tbl$round == 1L, , drop = FALSE]
  i1_all <- seq.int(1L, 127L, by = 2L)
  i2_all <- i1_all + 1L
  lp1 <- predict_leg_probs(
    dr$pre_avg_skill[i1_all], dr$pre_avg_skill[i2_all],
    dr$bt_theta[i1_all], dr$bt_theta[i2_all],
    dr$finishing_cva[i1_all], dr$finishing_cva[i2_all],
    dr$stage_delta[i1_all], dr$stage_delta[i2_all],
    dr$major_exp[i1_all], dr$major_exp[i2_all],
    model = model
  )
  tot_sd_r1 <- sqrt(match_sd_base^2 + (uncertainty_scale * eta_per_3da)^2 * (dr$rating_sd[i1_all]^2 + dr$rating_sd[i2_all]^2))
  p1_exact_r1 <- prob_match_integrated(
    eta_skill = lp1$eta_skill,
    b0 = model$b0,
    match_form_sd = tot_sd_r1,
    format = "sets",
    first_to = fmt1$first_to_sets,
    first_to_legs = fmt1$first_to_legs,
    p_bull_1 = lp1$p_bull_1,
    tiebreak_deciding_set = fmt1$tiebreak_deciding_set
  )
  if (use_ss) {
    p1_exact_r1 <- adjust_darts_stage_split(
      p1_exact_r1,
      stage_split_1 = dr$stage_split_eb[i1_all],
      stage_split_2 = dr$stage_split_eb[i2_all],
      stage_split_beta = ss_beta
    )
  }
  r1_done <- vapply(seq_len(64L), function(m) !is.null(r1_completed_map[[as.character(m)]]), logical(1))
  r1_wkey <- vapply(seq_len(64L), function(m) {
    info <- r1_completed_map[[as.character(m)]]
    if (is.null(info)) NA_character_ else info$winner_key
  }, character(1))
  r1_sc1 <- vapply(seq_len(64L), function(m) {
    info <- r1_completed_map[[as.character(m)]]
    if (is.null(info)) NA_integer_ else info$score1
  }, integer(1))
  r1_sc2 <- vapply(seq_len(64L), function(m) {
    info <- r1_completed_map[[as.character(m)]]
    if (is.null(info)) NA_integer_ else info$score2
  }, integer(1))

  r1_tbl <- tibble::tibble(
    r1_match = seq_len(64L),
    quarter = dr$quarter[i1_all],
    section = dr$section[i1_all],
    p1_seed = dr$seed[i1_all],
    p1_name = dr$player_name[i1_all],
    p1_key = dr$player_key[i1_all],
    p1_rating = dr$itg_rating[i1_all],
    p2_seed = dr$seed[i2_all],
    p2_name = dr$player_name[i2_all],
    p2_key = dr$player_key[i2_all],
    p2_rating = dr$itg_rating[i2_all],
    p_hold_1 = lp1$p_hold_1,
    p_hold_2 = lp1$p_hold_2,
    p1_win_exact = p1_exact_r1,
    p1_win_sim = probs[i1_all, "L64"],
    p1_fair_odds = round(1 / p1_exact_r1, 3),
    p2_fair_odds = round(1 / (1 - p1_exact_r1), 3),
    match_title_leverage_pp = round(r1_lev_pp[i1_all] + r1_lev_pp[i2_all], 3),
    is_completed = r1_done,
    winner_key = r1_wkey,
    score1 = r1_sc1,
    score2 = r1_sc2
  )

  list(
    summary = summary_tbl,
    r1_matchups = r1_tbl,
    n_sims = n_sims
  )
}

#' Compute exact pairwise matchup probability table for ITG
#'
#' Generates head-to-head match win probabilities between all ordered pairs of
#' players in `players` (or the top-N / seeded players in the draw) across
#' standard PDC World Championship set formats (`Bo5`, `Bo7`, `Bo9`, `Bo11`,
#' `Bo13`), matching the ITG `pairwise.parquet` contract.
#'
#' @param draw_or_players Tibble with `player_key` and `player_name` (e.g.,
#'   seeded 32 or full 128 WC draw).
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param max_players Optional cap on players (sorted by `itg_rating`, default
#'   `32L` for compact ~1 KB ITG table; pass `128L` for full 128x128).
#' @return A tibble with `p1_key`, `p1_name`, `p2_key`, `p2_name`,
#'   `p_hold_1`, `p_hold_2`, `p_bo5`, `p_bo7`, `p_bo9`, `p_bo11`, `p_bo13`.
#' @export
wc_pairwise_matrix <- function(draw_or_players,
                               ratings,
                               model = fit_leg_model(),
                               max_players = 32L) {
  if (!("stage_delta" %in% names(ratings))) ratings$stage_delta <- 0
  if (!("stage_split_eb" %in% names(ratings))) ratings$stage_split_eb <- 0
  if (!("bt_theta" %in% names(ratings))) ratings$bt_theta <- (ratings$itg_rating - 88) * 0.10
  if (!("major_exp" %in% names(ratings))) {
    ratings$major_exp <- if ("n_major_matches" %in% names(ratings)) log1p(dplyr::coalesce(ratings$n_major_matches, 0)) else 0
  }
  if (!("rating_sd" %in% names(ratings))) ratings$rating_sd <- 1.5
  if (!("vol_sd_3da" %in% names(ratings))) {
    ratings$vol_sd_3da <- if ("vol_sd" %in% names(ratings)) ratings$vol_sd else 5.8
  }
  pl <- draw_or_players |>
    dplyr::select(player_key, player_name) |>
    dplyr::distinct(player_key, .keep_all = TRUE) |>
    dplyr::left_join(
      ratings |> dplyr::select(player_key, itg_rating, avg_skill, bt_theta, finishing_cva, stage_delta, stage_split_eb, major_exp, rating_sd, vol_sd_3da),
      by = "player_key"
    ) |>
    dplyr::mutate(
      avg_skill = dplyr::coalesce(avg_skill, 83.0),
      itg_rating = dplyr::coalesce(itg_rating, avg_skill),
      bt_theta = dplyr::coalesce(bt_theta, -0.35),
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      stage_delta = dplyr::coalesce(stage_delta, 0),
      stage_split_eb = dplyr::coalesce(stage_split_eb, 0),
      major_exp = dplyr::coalesce(major_exp, 0),
      rating_sd = dplyr::coalesce(rating_sd, 4.5),
      vol_sd_3da = dplyr::coalesce(vol_sd_3da, 5.8)
    ) |>
    dplyr::arrange(dplyr::desc(itg_rating)) |>
    dplyr::slice_head(n = as.integer(max_players))

  n <- nrow(pl)
  pairs <- expand.grid(i = seq_len(n), j = seq_len(n))
  pairs <- pairs[pairs$i < pairs$j, , drop = FALSE]

  msd <- model$match_form_sd %||% 0
  msd_sets <- model$match_form_sd_sets %||% msd
  ep_sc <- model$epistemic_scale %||% 0.85
  eta_sc <- model$eta_scale %||% 1.0
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc

  ii <- pairs$i
  jj <- pairs$j
  lp <- predict_leg_probs(
    pl$avg_skill[ii], pl$avg_skill[jj],
    pl$bt_theta[ii], pl$bt_theta[jj],
    pl$finishing_cva[ii], pl$finishing_cva[jj],
    pl$stage_delta[ii], pl$stage_delta[jj],
    pl$major_exp[ii], pl$major_exp[jj],
    model = model
  )
  vol_mult <- sqrt(0.5 * (pl$vol_sd_3da[ii]^2 + pl$vol_sd_3da[jj]^2)) / 5.8
  ep_var <- (ep_sc * eta_per_3da)^2 * (pl$rating_sd[ii]^2 + pl$rating_sd[jj]^2)
  sd_for <- function(ft_sets) {
    # Same empirically validated long-match dampening as simulate_wc_bracket()
    sqrt((msd_sets * sqrt(3 / ft_sets)^0.35 * vol_mult)^2 + ep_var)
  }
  p5  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(3L), "sets", 3L, 3L, lp$p_bull_1, FALSE)
  p7  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(4L), "sets", 4L, 3L, lp$p_bull_1, TRUE)
  p9  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(5L), "sets", 5L, 3L, lp$p_bull_1, TRUE)
  p11 <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(6L), "sets", 6L, 3L, lp$p_bull_1, TRUE)
  p13 <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(7L), "sets", 7L, 3L, lp$p_bull_1, TRUE)

  ss_beta <- model$stage_split_beta %||% 0.0
  if (is.finite(ss_beta) && ss_beta != 0.0) {
    ss1 <- pl$stage_split_eb[ii]; ss2 <- pl$stage_split_eb[jj]
    p5  <- adjust_darts_stage_split(p5,  ss1, ss2, stage_split_beta = ss_beta)
    p7  <- adjust_darts_stage_split(p7,  ss1, ss2, stage_split_beta = ss_beta)
    p9  <- adjust_darts_stage_split(p9,  ss1, ss2, stage_split_beta = ss_beta)
    p11 <- adjust_darts_stage_split(p11, ss1, ss2, stage_split_beta = ss_beta)
    p13 <- adjust_darts_stage_split(p13, ss1, ss2, stage_split_beta = ss_beta)
  }

  tibble::tibble(
    p1_key = pl$player_key[ii], p1_name = pl$player_name[ii],
    p2_key = pl$player_key[jj], p2_name = pl$player_name[jj],
    p_hold_1 = round(lp$p_hold_1, 4), p_hold_2 = round(lp$p_hold_2, 4),
    p_bo5 = round(p5, 4), p_bo7 = round(p7, 4),
    p_bo9 = round(p9, 4), p_bo11 = round(p11, 4), p_bo13 = round(p13, 4)
  )
}

