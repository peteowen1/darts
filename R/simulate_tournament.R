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
  if (!("bt_theta" %in% names(ratings))) ratings$bt_theta <- (ratings$itg_rating - 88) * 0.10
  if (!("major_exp" %in% names(ratings))) {
    ratings$major_exp <- if ("n_major_matches" %in% names(ratings)) log1p(dplyr::coalesce(ratings$n_major_matches, 0)) else 0
  }

  dr <- draw |>
    dplyr::arrange(slot) |>
    dplyr::left_join(
      ratings |>
        dplyr::select(player_key, itg_rating, rating_sd, bt_theta, elo, avg_skill,
                      scoring_skill, finishing_cva, stage_delta, major_exp, n_matches, eff_legs_total),
      by = "player_key"
    ) |>
    dplyr::mutate(
      is_unseen = is.na(avg_skill),
      avg_skill = dplyr::coalesce(avg_skill, default_avg),
      itg_rating = dplyr::coalesce(itg_rating, default_avg),
      rating_sd = dplyr::coalesce(rating_sd, default_sd),
      bt_theta = dplyr::coalesce(bt_theta, default_bt),
      elo = dplyr::coalesce(elo, 1340),
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      stage_delta = dplyr::coalesce(stage_delta, 0),
      major_exp = dplyr::coalesce(major_exp, 0)
    )

  # Optional live within-tournament momentum update when completed_results includes live 3DAs
  # Empirically validated across 2,497 TV Major next-round performances (t=+17.52, z=+3.34, ratio ~0.15)
  if (!is.null(completed_results) && nrow(completed_results) > 0L &&
      all(c("p1_key", "p2_key", "p1_avg", "p2_avg") %in% names(completed_results))) {
    live_avgs <- dplyr::bind_rows(
      completed_results |> dplyr::transmute(player_key = p1_key, avg = as.numeric(p1_avg)),
      completed_results |> dplyr::transmute(player_key = p2_key, avg = as.numeric(p2_avg))
    ) |>
      dplyr::filter(!is.na(player_key), !is.na(avg), avg >= 50, avg <= 130) |>
      dplyr::group_by(player_key) |>
      dplyr::summarise(live_n = dplyr::n(), live_avg = mean(avg), .groups = "drop")
    if (nrow(live_avgs) > 0L) {
      dr <- dr |>
        dplyr::left_join(live_avgs, by = "player_key") |>
        dplyr::mutate(
          live_delta = dplyr::if_else(
            !is.na(live_avg),
            pmax(-2.5, pmin(2.5, 0.22 * (live_n / (live_n + 1)) * (live_avg - avg_skill))),
            0
          ),
          avg_skill = avg_skill + live_delta
        )
    }
  }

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
  rounds_won <- integer(128L)
  is_eliminated <- rep(FALSE, 128L)
  if (!is.null(completed_results) && nrow(completed_results) > 0L) {
    for (ri in seq_len(nrow(completed_results))) {
      rd_i <- as.integer(completed_results$round[ri])
      m_i <- as.integer(completed_results$match_num[ri])
      key <- paste0(rd_i, "_", m_i)
      w_idx <- match(completed_results$winner_key[ri], dr$player_key)
      if (!is.na(w_idx)) {
        locked_map[[key]] <- w_idx
        if (rd_i > rounds_won[w_idx]) rounds_won[w_idx] <- rd_i
      }
      if (all(c("p1_key", "p2_key") %in% names(completed_results)) && !is.na(w_idx)) {
        p1_i <- match(completed_results$p1_key[ri], dr$player_key)
        p2_i <- match(completed_results$p2_key[ri], dr$player_key)
        loser_i <- if (!is.na(p1_i) && p1_i != w_idx) p1_i else if (!is.na(p2_i) && p2_i != w_idx) p2_i else NA_integer_
        if (!is.na(loser_i)) is_eliminated[loser_i] <- TRUE
      }
    }
  }

  col_idx <- seq_len(n_sims)

  for (rd in 1:7) {
    n_matches <- nrow(alive) / 2L
    fmt <- format_tbl[format_tbl$round == rd, , drop = FALSE]
    # Mild format-length scaling: longer Bo9-Bo13 matches average out short-term form noise slightly
    match_sd <- match_sd_base * sqrt(3 / fmt$first_to_sets)^0.35
    next_alive <- matrix(0L, nrow = n_matches, ncol = n_sims)

    for (m in seq_len(n_matches)) {
      p1_idx <- alive[2L * m - 1L, ]
      p2_idx <- alive[2L * m, ]

      lock_key <- paste0(rd, "_", m)
      if (!is.null(locked_map[[lock_key]])) {
        w_scalar <- locked_map[[lock_key]]
        w_idx <- rep(w_scalar, n_sims)
        if (p1_idx[1L] == p1_idx[n_sims] && p2_idx[1L] == p2_idx[n_sims]) {
          loser_scalar <- if (w_scalar == p1_idx[1L]) p2_idx[1L] else if (w_scalar == p2_idx[1L]) p1_idx[1L] else NA_integer_
          if (!is.na(loser_scalar)) is_eliminated[loser_scalar] <- TRUE
        }
      } else {
        eta_diff <- eta_mat[cbind(p1_idx, col_idx)] - eta_mat[cbind(p2_idx, col_idx)]
        if (match_sd > 0) {
          eta_diff <- eta_diff + stats::rnorm(n_sims, 0, match_sd)
        }
        p_h1 <- stats::plogis(model$b0 + eta_diff)
        p_h2 <- stats::plogis(model$b0 - eta_diff)
        p_bull <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_diff)))

        p1_won <- sim_match_sets_vec(
          p_h1, p_h2,
          first_to_sets = fmt$first_to_sets,
          first_to_legs = fmt$first_to_legs,
          p_bull_1 = p_bull,
          tiebreak_deciding_set = fmt$tiebreak_deciding_set,
          sudden_death_at = if (is.na(fmt$sudden_death_at)) 5L else fmt$sudden_death_at
        )
        w_idx <- ifelse(p1_won, p1_idx, p2_idx)
      }
      next_alive[m, ] <- w_idx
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

  # Exact (match-form-integrated) Round 1 matchup table (64 matches)
  fmt1 <- format_tbl[format_tbl$round == 1L, , drop = FALSE]
  r1_list <- lapply(seq_len(64L), function(m) {
    i1 <- 2L * m - 1L
    i2 <- 2L * m
    lp <- predict_leg_probs(
      dr$avg_skill[i1], dr$avg_skill[i2],
      dr$bt_theta[i1], dr$bt_theta[i2],
      dr$finishing_cva[i1], dr$finishing_cva[i2],
      dr$stage_delta[i1], dr$stage_delta[i2],
      dr$major_exp[i1], dr$major_exp[i2],
      model = model
    )
    # Include both tournament epistemic SD and R1 set match_form_sd
    r1_match_sd <- match_sd_base
    tot_sd <- sqrt(r1_match_sd^2 + (uncertainty_scale * eta_per_3da)^2 * (dr$rating_sd[i1]^2 + dr$rating_sd[i2]^2))
    p1_exact <- prob_match_integrated(
      eta_skill = lp$eta_skill,
      b0 = model$b0,
      match_form_sd = tot_sd,
      format = "sets",
      first_to = fmt1$first_to_sets,
      first_to_legs = fmt1$first_to_legs,
      p_bull_1 = lp$p_bull_1,
      tiebreak_deciding_set = fmt1$tiebreak_deciding_set
    )
    tibble::tibble(
      r1_match = m,
      quarter = dr$quarter[i1],
      section = dr$section[i1],
      p1_seed = dr$seed[i1],
      p1_name = dr$player_name[i1],
      p1_key = dr$player_key[i1],
      p1_rating = dr$itg_rating[i1],
      p2_seed = dr$seed[i2],
      p2_name = dr$player_name[i2],
      p2_key = dr$player_key[i2],
      p2_rating = dr$itg_rating[i2],
      p_hold_1 = lp$p_hold_1,
      p_hold_2 = lp$p_hold_2,
      p1_win_exact = p1_exact,
      p1_win_sim = probs[i1, "L64"],
      p1_fair_odds = round(1 / p1_exact, 3),
      p2_fair_odds = round(1 / (1 - p1_exact), 3),
      match_title_leverage_pp = round(r1_lev_pp[i1] + r1_lev_pp[i2], 3)
    )
  })

  list(
    summary = summary_tbl,
    r1_matchups = dplyr::bind_rows(r1_list),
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
  if (!("bt_theta" %in% names(ratings))) ratings$bt_theta <- (ratings$itg_rating - 88) * 0.10
  if (!("major_exp" %in% names(ratings))) {
    ratings$major_exp <- if ("n_major_matches" %in% names(ratings)) log1p(dplyr::coalesce(ratings$n_major_matches, 0)) else 0
  }
  if (!("rating_sd" %in% names(ratings))) ratings$rating_sd <- 1.5
  pl <- draw_or_players |>
    dplyr::distinct(player_key, .keep_all = TRUE) |>
    dplyr::left_join(
      ratings |> dplyr::select(player_key, itg_rating, avg_skill, bt_theta, finishing_cva, stage_delta, major_exp, rating_sd),
      by = "player_key"
    ) |>
    dplyr::mutate(
      avg_skill = dplyr::coalesce(avg_skill, 83.0),
      itg_rating = dplyr::coalesce(itg_rating, avg_skill),
      bt_theta = dplyr::coalesce(bt_theta, -0.35),
      finishing_cva = dplyr::coalesce(finishing_cva, 0),
      stage_delta = dplyr::coalesce(stage_delta, 0),
      major_exp = dplyr::coalesce(major_exp, 0),
      rating_sd = dplyr::coalesce(rating_sd, 4.5)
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

  rows <- lapply(seq_len(nrow(pairs)), function(idx) {
    i <- pairs$i[idx]; j <- pairs$j[idx]
    lp <- predict_leg_probs(
      pl$avg_skill[i], pl$avg_skill[j],
      pl$bt_theta[i], pl$bt_theta[j],
      pl$finishing_cva[i], pl$finishing_cva[j],
      pl$stage_delta[i], pl$stage_delta[j],
      pl$major_exp[i], pl$major_exp[j],
      model = model
    )
    ep_var <- (ep_sc * eta_per_3da)^2 * (pl$rating_sd[i]^2 + pl$rating_sd[j]^2)
    sd_for <- function(ft_sets) {
      # Same empirically validated long-match dampening as simulate_wc_bracket()
      sqrt((msd_sets * sqrt(3 / ft_sets)^0.35)^2 + ep_var)
    }
    p5  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(3L), "sets", 3L, 3L, lp$p_bull_1, FALSE)
    p7  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(4L), "sets", 4L, 3L, lp$p_bull_1, TRUE)
    p9  <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(5L), "sets", 5L, 3L, lp$p_bull_1, TRUE)
    p11 <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(6L), "sets", 6L, 3L, lp$p_bull_1, TRUE)
    p13 <- prob_match_integrated(lp$eta_skill, model$b0, sd_for(7L), "sets", 7L, 3L, lp$p_bull_1, TRUE)

    tibble::tibble(
      p1_key = pl$player_key[i], p1_name = pl$player_name[i],
      p2_key = pl$player_key[j], p2_name = pl$player_name[j],
      p_hold_1 = round(lp$p_hold_1, 4), p_hold_2 = round(lp$p_hold_2, 4),
      p_bo5 = round(p5, 4), p_bo7 = round(p7, 4),
      p_bo9 = round(p9, 4), p_bo11 = round(p11, 4), p_bo13 = round(p13, 4)
    )
  })
  dplyr::bind_rows(rows)
}

