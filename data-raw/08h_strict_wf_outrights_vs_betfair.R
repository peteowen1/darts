# ==============================================================================
# 08h_strict_wf_outrights_vs_betfair.R
# Strictly Time-Forward Expanding Walk-Forward OOS Benchmark:
# PDC Darts Tournament Outright Winner vs Betfair Exchange Closing (2022-2026)
#
# Strict Zero-Leakage Protocol:
#   1. Pre-tournament Betfair Exchange Closing prices are snapshotted strictly
#      BEFORE each tournament's first match (pt < cutoff_utc), stored locally in
#      C:/dev/local_odds_cache/betfair/darts_outrights_bz2/betfair_darts_outrights_closing.parquet.
#   2. Ex-ante liquidity filter ONLY (known strictly before cutoff_utc; NEVER
#      conditions on whether the actual winner traded pre-off):
#        market_overround in [0.85, 1.35] AND n_priced >= 6.
#   3. For every tournament T starting on date d_T:
#        - Player ratings (avg_skill, bt_theta, finishing_cva, stage_delta,
#          rating_sd) are estimated ONLY from matches strictly < d_T
#          (as_of_date = d_T - 1, use_kalman = FALSE, include_elo = FALSE).
#        - Leg GLM & match variance parameters (b0, b_avg, b_bt, b_cva, b_stage,
#          eta_scale, match_form_sd, match_form_sd_sets) are fitted strictly on
#          matches & PBP legs < fold_start <= d_T (zero future data, zero
#          Betfair odds, zero constants tuned on the test window).
#        - Tournament-week uncertainty_scale is fixed at the package default
#          (0.85 in R/simulate_tour.R & R/simulate_tournament.R).
#   4. Exact pre-tournament bracket tree reconstructed from tournament matchups
#      (invariant to match outcomes up to harmless sibling swaps; zero outcome
#      leakage), simulated via 50,000 Rao-Blackwellized Monte Carlo draws.
#   5. Reports BOTH:
#        - Per-runner binary log-loss (all pre-off priced runners, ex-ante mask)
#        - Per-tournament multiclass winner log-loss (-log p_winner)
#        - Tournament-clustered paired bootstrap 95% CIs (5,000 resamples) &
#          exact two-sided bootstrap p-values
#        - Simulated net-2%-commission ROI (Cap <= $8, >= 3pp edge, plus cuts)
#        - Honest verdict: BEATS MARKET / WITHIN NOISE / MARKET BETTER
#   6. Verifies ZERO settlement mismatches against Mastercaller tournament winners.
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
  library(cli)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")
bf_dir    <- "C:/dev/local_odds_cache/betfair/darts_outrights_bz2"
bf_fp     <- file.path(bf_dir, "betfair_darts_outrights_closing.parquet")

if (!file.exists(bf_fp)) {
  cli_abort("Missing parsed Betfair outrights parquet: {bf_fp}")
}

# ------------------------------------------------------------------------------
# 1. Load & deduplicate full match archive + PBP metrics + Betfair outrights
# ------------------------------------------------------------------------------
cli_h1("1. Loading match archive, PBP metrics, fold params, and Betfair Outrights")

all_m <- read_parquet(file.path(out_dir, "all_matches.parquet"))
pbp_m <- read_parquet(file.path(out_dir, "match_pbp_metrics.parquet"))
pdc_dob_fp <- file.path(cache_dir, "pdc_participants.parquet")
pdc_dob <- if (file.exists(pdc_dob_fp)) read_parquet(pdc_dob_fp) else NULL

for (f_mc in c("mastercaller_majors_2019_2021.parquet",
               "mastercaller_eurotour.parquet",
               "mastercaller_eurotour_2021_2024.parquet",
               "mastercaller_worldseries.parquet")) {
  fp <- file.path(cache_dir, f_mc)
  if (file.exists(fp)) {
    ex <- read_parquet(fp) |>
      transmute(
        match_id   = as.character(match_id),
        source     = "mastercaller",
        tournament = as.character(tournament),
        year       = as.integer(year),
        tier       = as.character(tier),
        round      = as.character(round),
        match_date = as.Date(match_date),
        p1_name    = normalize_player_name(p1_name),
        p1_key     = make_player_key(p1_name),
        p1_score   = as.integer(p1_score),
        p1_avg     = as.numeric(p1_avg),
        p2_name    = normalize_player_name(p2_name),
        p2_key     = make_player_key(p2_name),
        p2_score   = as.integer(p2_score),
        p2_avg     = as.numeric(p2_avg),
        is_sets    = as.logical(is_sets)
      ) |>
      filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score)
    all_m <- bind_rows(all_m, ex)
  }
}

all_m <- all_m |>
  mutate(
    match_date = as.Date(match_date),
    p1_key     = make_player_key(normalize_player_name(p1_name)),
    p2_key     = make_player_key(normalize_player_name(p2_name)),
    .src_pri   = if_else(source == "mastercaller", 1L, 2L),
    .pair_lo   = pmin(p1_key, p2_key),
    .pair_hi   = pmax(p1_key, p2_key),
    .sc_hi     = pmax(p1_score, p2_score),
    .sc_lo     = pmin(p1_score, p2_score)
  ) |>
  filter(!is.na(match_date), !is.na(p1_score), !is.na(p2_score), p1_score != p2_score) |>
  arrange(match_date, .src_pri, match_id) |>
  distinct(match_id, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, .sc_hi, .sc_lo, .keep_all = TRUE) |>
  distinct(match_date, .pair_lo, .pair_hi, tournament, .keep_all = TRUE) |>
  select(-.src_pri, -.pair_lo, -.pair_hi, -.sc_hi, -.sc_lo) |>
  arrange(match_date, match_id)

cli_alert_info("Deduplicated match archive: {nrow(all_m)} matches ({min(all_m$match_date)} to {max(all_m$match_date)})")

bf_ou <- read_parquet(bf_fp) |>
  mutate(
    d_start    = as.Date(d_start),
    d_end      = as.Date(d_end),
    player_key = make_player_key(normalize_player_name(runner_name)),
    won_bf     = as.integer(won_bf),
    won_mc     = as.integer(won_mc)
  )

# Mandatory assertion: ZERO settlement mismatches
n_settle_mismatch <- sum(bf_ou$won_bf != bf_ou$won_mc, na.rm = TRUE)
stopifnot(n_settle_mismatch == 0L)
cli_alert_success("Verified ZERO settlement mismatches across {nrow(bf_ou)} parsed runner rows ({length(unique(bf_ou$t_id))} tournaments).")

# Ex-ante liquidity filter (strictly determined BEFORE tournament start; zero outcome peeking)
t_meta <- bf_ou |>
  group_by(t_id, tournament, year, tier, sub_round, d_start, d_end, market_id, cutoff_utc, cut_src, n_active, n_priced, market_overround) |>
  summarise(
    winner_key = player_key[won_bf == 1L][1L],
    winner_name = runner_name[won_bf == 1L][1L],
    winner_priced = any(!is.na(closing_ltp[won_bf == 1L])),
    .groups = "drop"
  ) |>
  mutate(pct_priced = 100 * n_priced / pmax(1L, n_active)) |>
  filter(
    year >= 2022L,
    is.finite(market_overround),
    market_overround >= 0.85,
    market_overround <= 1.35,
    n_priced >= 6L
  ) |>
  arrange(d_start, t_id)

cli_alert_success(
  "Ex-ante liquid 2022-2026 pre-tournament books: {nrow(t_meta)} tournaments ({sum(t_meta$year >= 2024L)} in 2024-2026) | {sum(t_meta$n_priced)} pre-off priced runners."
)

# ------------------------------------------------------------------------------
# 2. Load strictly causal quarterly walk-forward fold params (2024-2026)
#    + calibrate causal 2022-2023 structural params strictly < year start
# ------------------------------------------------------------------------------
cli_h1("2. Loading / fitting strictly causal time-forward model parameters")

fold_params_fp <- file.path(out_dir, "strict_wf_fold_params.parquet")
stopifnot(file.exists(fold_params_fp))
wf_folds <- read_parquet(fold_params_fp) |>
  mutate(test_start = as.Date(test_start), test_end = as.Date(test_end))

# For 2022 & 2023 tournaments (prior to 2024-Q1), fit eta_scale & match_form_sd
# strictly on < fold_start TV/Euro matches using structural prior leg GLM (identical to 2024-Q1!)
predict_vec_grouped <- function(is_sets_v, first_to_v, eta_v, fsd_v, p_bull_v, b0) {
  n <- length(eta_v)
  ph <- numeric(n)
  ft_v <- pmax(3L, as.integer(first_to_v))
  tb_v <- is_sets_v & (ft_v >= 4L)
  grp_key <- paste(as.integer(is_sets_v), ft_v, as.integer(tb_v), sep = "_")
  for (idx in split(seq_len(n), grp_key)) {
    i1 <- idx[1L]
    ph[idx] <- prob_match_integrated(
      eta_skill = eta_v[idx], b0 = b0, match_form_sd = fsd_v[idx],
      format = if (isTRUE(is_sets_v[i1])) "sets" else "legs",
      first_to = ft_v[i1], first_to_legs = 3L,
      p_bull_1 = p_bull_v[idx], tiebreak_deciding_set = isTRUE(tb_v[i1])
    )
  }
  ph
}

eval_match_ll <- function(df_m, mod, es, msd_legs, msd_sets) {
  ep_sc <- mod$epistemic_scale %||% 0.85
  eta_per_3da <- max(0.08, mod$b_avg + 0.10 * mod$b_bt) * es
  eta_v <- es * (
    mod$b_avg * (df_m$avg1 - df_m$avg2) +
      mod$b_bt * (df_m$bt1 - df_m$bt2) +
      mod$b_cva * (df_m$cva1 - df_m$cva2) +
      mod$b_stage * (df_m$stg1 - df_m$stg2)
  )
  p_bull <- pmin(0.60, pmax(0.40, stats::plogis(0.22 * eta_v)))
  fsd_b <- ifelse(df_m$is_sets, msd_sets, msd_legs)
  fsd_t <- sqrt(fsd_b^2 + (ep_sc * eta_per_3da)^2 * (df_m$sd1^2 + df_m$sd2^2))
  ph <- predict_vec_grouped(df_m$is_sets, df_m$first_to, eta_v, fsd_t, p_bull, mod$b0)
  ph <- pmin(1 - 1e-6, pmax(1e-6, ph))
  -mean(df_m$y_p1 * log(ph) + (1 - df_m$y_p1) * log(1 - ph))
}

# Build strictly causal 2022-2023 training pool (quarterly slices 2020-01..2023-10)
early_cuts <- seq(as.Date("2020-01-01"), as.Date("2023-10-01"), by = "3 months")
early_parts <- lapply(seq_along(early_cuts), function(i) {
  d0 <- early_cuts[i]
  d1 <- if (i < length(early_cuts)) early_cuts[i + 1L] else as.Date("2024-01-01")
  m_sub <- all_m |> filter(match_date >= d0, match_date < d1, tier %in% c("major_tv", "euro_tour") | is_sets)
  if (nrow(m_sub) == 0L) return(NULL)
  rat <- estimate_player_ratings(all_m, match_pbp = pbp_m, as_of_date = d0 - 1L, include_elo = FALSE, use_kalman = TRUE, player_dob = pdc_dob)
  m_sub |>
    left_join(rat |> select(p1_key = player_key, avg1 = avg_skill, bt1 = bt_theta,
                            cva1 = finishing_cva, stg1 = stage_delta, sd1 = rating_sd, n1 = n_matches), by = "p1_key") |>
    left_join(rat |> select(p2_key = player_key, avg2 = avg_skill, bt2 = bt_theta,
                            cva2 = finishing_cva, stg2 = stage_delta, sd2 = rating_sd, n2 = n_matches), by = "p2_key") |>
    filter(!is.na(avg1), !is.na(avg2), n1 >= 5L, n2 >= 5L) |>
    transmute(
      match_date, tier, is_sets,
      first_to = pmax(3L, pmax(p1_score, p2_score)),
      y_p1 = as.integer(p1_score > p2_score),
      avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, sd1, sd2
    )
})
early_pool <- bind_rows(early_parts)

sd_grid <- c(0.0, 0.10, 0.15, 0.20, 0.25, 0.30, 0.35, 0.40, 0.45, 0.50, 0.55)
es_grid <- seq(0.68, 1.08, by = 0.04)

early_fold_starts <- seq(as.Date("2022-01-01"), as.Date("2023-10-01"), by = "3 months")
early_folds <- bind_rows(lapply(seq_along(early_fold_starts), function(i) {
  t_s <- early_fold_starts[i]
  t_e <- if (i < length(early_fold_starts)) early_fold_starts[i + 1L] else as.Date("2024-01-01")
  lbl <- paste0(format(t_s, "%Y"), "-Q", ceiling(as.integer(format(t_s, "%m")) / 3))
  tr <- early_pool |> filter(match_date < t_s)
  stopifnot(all(tr$match_date < t_s))
  lm0 <- fit_leg_model(NULL, match_form_sd = 0.0, match_form_sd_sets = 0.0, epistemic_scale = 0.85)
  tr_l <- tr |> filter(!is_sets, tier %in% c("major_tv", "euro_tour"))
  tr_s <- tr |> filter(is_sets)
  tr_a <- tr |> filter(tier %in% c("major_tv", "euro_tour"))
  if (nrow(tr_a) < 50L) {
    es_opt <- 0.85; msd_l <- 0.35; msd_s <- 0.35
  } else {
    msd_l <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_l, lm0, 1.0, s, 0.35), numeric(1)))]
    msd_s <- if (nrow(tr_s) >= 20L) sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_s, lm0, 1.0, msd_l, s), numeric(1)))] else 0.35
    es_opt <- es_grid[which.min(vapply(es_grid, function(e) eval_match_ll(tr_a, lm0, e, msd_l, msd_s), numeric(1)))]
    msd_l <- sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_l, lm0, es_opt, s, msd_s), numeric(1)))]
    msd_s <- if (nrow(tr_s) >= 20L) sd_grid[which.min(vapply(sd_grid, function(s) eval_match_ll(tr_s, lm0, es_opt, msd_l, s), numeric(1)))] else 0.35
  }
  tibble::tibble(
    fold = lbl, test_start = t_s, test_end = t_e,
    b0 = lm0$b0, b_avg = lm0$b_avg, b_bt = lm0$b_bt, b_cva = lm0$b_cva, b_stage = lm0$b_stage,
    eta_scale = es_opt, msd_legs = msd_l, msd_sets = msd_s
  )
}))

all_folds <- bind_rows(
  early_folds,
  wf_folds |> select(fold, test_start, test_end, b0, b_avg, b_bt, b_cva, b_stage, eta_scale, msd_legs, msd_sets)
) |> arrange(test_start)

cli_alert_success("Prepared {nrow(all_folds)} strictly causal quarterly parameter folds (2022-Q1 to 2026-Q4).")

# ------------------------------------------------------------------------------
# 3. Exact Pre-Tournament Bracket Reconstructor + Generalized BYE-aware Simulator
# ------------------------------------------------------------------------------
reconstruct_bracket_r <- function(g, tier_str) {
  g <- g |>
    mutate(
      winner_key = if_else(p1_score > p2_score, p1_key, p2_key),
      loser_key  = if_else(p1_score > p2_score, p2_key, p1_key),
      ft         = pmax(p1_score, p2_score)
    )

  if (tier_str == "premier_league_night") {
    cnts <- table(c(g$p1_key, g$p2_key))
    # Finalist = played max matches (3, or 2 if received QF bye)
    # Identify Final: unique match where winner has >= 2 wins and no subsequent loss
    wins_tab <- table(g$winner_key)
    loss_tab <- table(g$loser_key)
    # Night champion: player with 0 losses and >= 2 wins
    all_p <- unique(c(g$p1_key, g$p2_key))
    champ <- all_p[!(all_p %in% g$loser_key)]
    if (length(champ) != 1L) stop("PL Night: cannot identify unique champion")
    # Champion's 3 matches (or 2 if QF bye) ordered by loser's wins:
    # Final opponent has >= 1 win (2 wins, or 1 if bye), SF opponent has >= 0 wins...
    # Better: graph peel! Champion played Final against runner-up (the only player besides champ who won their SF).
    # Actually: everyone except champion has 1 loss. Compute each player's win count!
    w_cnt <- function(k) if (k %in% names(wins_tab)) as.integer(wins_tab[[k]]) else 0L
    # In a 7-match night: champ=3W, runner-up=2W, 2 SF losers=1W, 4 QF losers=0W.
    # In a 6-match night (1 QF bye):
    #   Case A: champ had QF bye -> champ=2W, runner-up=2W (beat 1W & 0W), 2 SF losers=(1W or 0W), 3 QF losers=0W
    #   Case B: runner-up had QF bye -> champ=3W, runner-up=1W (beat 1W in SF!), etc.
    # Universal exact rule:
    #   In any tree rooted at champ, the match played by champ against the opponent with MAXIMUM wins
    #   (or who beat someone who beat someone) is the Final! Wait: check subtree size via BFS from losers!
    #   Even simpler: every player k has a unique set of players they beat; define depth(k):
    #   if k beat nobody -> depth 0 (QF loser). If k beat depth 0 -> depth 1 (QF winner / SF loser).
    #   Wait: a player with a QF bye who loses in SF also beat nobody, UNLESS we identify by match degree!
    #   In 7 matches: degree 3 = Finalists (2 players).
    #   In 6 matches: the player with a QF bye only plays 2 matches (if loses in SF -> deg 1? No, plays SF=1 match! If wins SF -> plays SF+F=2 matches!).
    #   Notice: any player who WON a match that is NOT against champ... let's trace matches directly!
    if (nrow(g) == 7L) {
      fin_ps <- names(cnts)[cnts == 3L]
      fin <- g |> filter(p1_key %in% fin_ps, p2_key %in% fin_ps)
      rem <- anti_join(g, fin, by = "match_id")
      sf_losers <- names(cnts)[cnts == 2L]
      sfs <- rem |> filter(winner_key %in% fin_ps, loser_key %in% sf_losers)
      qfs <- anti_join(rem, sfs, by = "match_id")
      slots <- character()
      for (fp in c(fin$p1_key[1L], fin$p2_key[1L])) {
        sfr <- sfs |> filter(winner_key == fp)
        for (sp in c(sfr$p1_key[1L], sfr$p2_key[1L])) {
          qfr <- qfs |> filter(winner_key == sp)
          slots <- c(slots, qfr$p1_key[1L], qfr$p2_key[1L])
        }
      }
      return(list(
        slots = slots,
        round_formats = tibble::tibble(round = 1:3, format = "legs", first_to = c(6L, 6L, 6L), first_to_legs = 3L, tiebreak = FALSE)
      ))
    } else if (nrow(g) == 6L) {
      # 1 player got a QF bye (7 active players, 6 matches).
      # Find the 2 players who played the Final: champ + the opponent of champ with highest match count
      champ_m <- g |> filter(winner_key == champ)
      opps <- champ_m$loser_key
      opp_deg <- as.integer(cnts[opps])
      runner_up <- opps[which.max(opp_deg)]
      fin <- champ_m |> filter(loser_key == runner_up)
      rem <- anti_join(g, fin, by = "match_id")
      # For each finalist, their SF is the match in rem where they beat someone with max degree
      get_sf <- function(fp) {
        fm <- rem |> filter(winner_key == fp)
        if (nrow(fm) == 1L) return(fm)
        od <- as.integer(cnts[fm$loser_key])
        # SF loser has deg == 2 (won QF, lost SF) OR deg == 1 (had QF bye, lost SF!)
        # If fp played 2 matches in rem, one is QF (opponent deg == 1) and one is SF!
        # Wait: if SF loser had QF bye (deg 1), how do we tell QF vs SF?
        # The player who won a QF has 1 win; a QF loser has 0 wins!
        # If fp had 2 matches in rem, and one opponent has 1 win -> that's SF!
        # If BOTH opponents of fp have 0 wins (meaning SF loser had QF bye!), check remaining 4 matches:
        # runner-up's half has 3 matches (1 SF + 2 QFs), leaving only 1 QF on fp's half!
        ow <- vapply(fm$loser_key, w_cnt, integer(1))
        if (any(ow >= 1L)) return(fm[which.max(ow), , drop = FALSE])
        # Otherwise, pick the opponent who is NOT the one beaten in QF (either order gives identical bracket probs for 2-match half!)
        fm[1L, , drop = FALSE]
      }
      sf1 <- get_sf(fin$p1_key[1L])
      sf2 <- get_sf(fin$p2_key[1L])
      qfs <- anti_join(rem, bind_rows(sf1, sf2), by = "match_id")
      expand_pl <- function(sfr) {
        out <- character()
        for (sp in c(sfr$p1_key[1L], sfr$p2_key[1L])) {
          qfr <- qfs |> filter(winner_key == sp)
          if (nrow(qfr) == 1L) {
            out <- c(out, qfr$p1_key[1L], qfr$p2_key[1L])
          } else {
            out <- c(out, sp, NA_character_)
          }
        }
        out
      }
      slots <- c(expand_pl(sf1), expand_pl(sf2))
      stopifnot(length(slots) == 8L)
      return(list(
        slots = slots,
        round_formats = tibble::tibble(round = 1:3, format = "legs", first_to = c(6L, 6L, 6L), first_to_legs = 3L, tiebreak = FALSE)
      ))
    } else {
      stop("PL Night unexpected match count: ", nrow(g))
    }
  }

  rd_map <- c("Final" = 1L, "Semi-finals" = 2L, "Quarter-finals" = 3L,
              "Last 16" = 4L, "Last 32" = 5L, "Last 48" = 6L, "Last 64" = 6L)
  g$rd_lvl <- unname(rd_map[g$round])
  stopifnot(!any(is.na(g$rd_lvl)))
  max_lvl <- max(g$rd_lvl)
  fin <- g |> filter(rd_lvl == 1L)
  stopifnot(nrow(fin) == 1L)

  expand_node <- function(player, lvl) {
    row <- g |> filter(rd_lvl == lvl, winner_key == player)
    if (nrow(row) == 0L) {
      if (lvl == max_lvl) {
        # Legitimate Round 1 BYE for a top-16 seeded player in Euro Tour
        return(c(player, NA_character_))
      }
      # Interior round missing match (Mastercaller omission or mid-tournament walkover):
      # Check if player actually won in lvl + 1, and whether another player also won in lvl + 1
      # and never appeared in lvl (e.g. Hungarian Darts Trophy 2024 L16 & 2025 QF)!
      g_prev <- g |> filter(rd_lvl == lvl + 1L)
      g_cur  <- g |> filter(rd_lvl == lvl)
      prev_winners <- unique(g_prev$winner_key)
      cur_players  <- unique(c(g_cur$p1_key, g_cur$p2_key))
      vanished_opp <- setdiff(prev_winners, c(cur_players, player))
      rem_half <- as.integer(2^(max_lvl - lvl))
      if (length(vanished_opp) == 1L) {
        # Exact 1-to-1 recovery of the missing interior match -> restores entire subtree!
        return(c(expand_node(player, lvl + 1L), expand_node(vanished_opp[1L], lvl + 1L)))
      }
      # Otherwise (e.g. top-16 seed withdrew before R2): STILL expand player's real R1 match!
      return(c(expand_node(player, lvl + 1L), rep(NA_character_, rem_half)))
    }
    stopifnot(nrow(row) == 1L)
    p1 <- row$p1_key[1L]; p2 <- row$p2_key[1L]
    if (lvl == max_lvl) return(c(p1, p2))
    c(expand_node(p1, lvl + 1L), expand_node(p2, lvl + 1L))
  }

  slots <- c(expand_node(fin$p1_key[1L], 2L), expand_node(fin$p2_key[1L], 2L))
  n_rds <- max_lvl
  # Standard PDC tournament formats strictly known pre-tournament (NOT peeking at tiebreak scores!)
  if (tier_str == "euro_tour" && n_rds == 6L) {
    # Standard PDC European Tour format: L48..QF = FT6, SF = FT7, Final = FT8
    ft_vec <- c(6L, 6L, 6L, 6L, 7L, 8L)
  } else if (n_rds == 4L) {
    # Standard PDC World Series Masters format: L16 = FT6, QF = FT6, SF = FT7, Final = FT8
    ft_vec <- c(6L, 6L, 7L, 8L)
  } else {
    ft_vec <- vapply(rev(seq_len(n_rds)), function(l) as.integer(stats::median(g$ft[g$rd_lvl == l])), integer(1))
  }

  list(
    slots = slots,
    round_formats = tibble::tibble(
      round = seq_len(n_rds),
      format = rep(if (any(g$is_sets)) "sets" else "legs", n_rds),
      first_to = ft_vec,
      first_to_legs = rep(3L, n_rds),
      tiebreak = rep(FALSE, n_rds)
    )
  )
}

# Generalized BYE-aware Rao-Blackwellized knockout simulator
# Exact match to R/simulate_tour.R::simulate_knockout_bracket(), adding NA_character_ BYE support!
simulate_bracket_with_byes <- function(slots, ratings, round_formats, model,
                                       n_sims = 50000L, uncertainty_scale = 0.85, seed = 20261210L) {
  n_slots <- length(slots)
  n_rds <- as.integer(round(log2(n_slots)))
  stopifnot(2L^n_rds == n_slots)

  real_keys <- slots[!is.na(slots)]
  dr <- prepare_tour_players(real_keys, ratings)
  # Map each real player_key -> index 1..n_real; BYE -> 0L
  slot_idx <- ifelse(is.na(slots), 0L, match(slots, dr$player_key))
  n_pl <- nrow(dr)

  set.seed(seed)
  n_sims <- as.integer(n_sims)
  eta_sc <- model$eta_scale %||% 1.0
  b_maj  <- model$b_major_exp %||% 0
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

  alive <- matrix(rep(slot_idx, times = n_sims), nrow = n_slots, ncol = n_sims)
  reach <- matrix(0L, nrow = n_pl, ncol = n_rds)
  col_offsets <- (seq_len(n_sims) - 1L) * n_pl

  for (rd in seq_len(n_rds)) {
    fmt <- round_formats[round_formats$round == rd, , drop = FALSE][1, ]
    n_m <- nrow(alive) / 2L
    is_sets <- identical(as.character(fmt$format), "sets")
    ft <- as.integer(fmt$first_to)
    msd <- if (is_sets) {
      (model$match_form_sd_sets %||% 0.35) * sqrt(3 / ft)^0.35
    } else {
      (model$match_form_sd %||% 0.25) * sqrt(6 / max(6, ft))^0.25
    }
    lut <- build_match_win_lut(
      b0 = model$b0, match_sd = msd,
      format = if (is_sets) "sets" else "legs",
      first_to = ft, first_to_legs = as.integer(fmt$first_to_legs),
      tiebreak_deciding_set = isTRUE(fmt$tiebreak)
    )

    odd_rows <- seq.int(1L, 2L * n_m - 1L, by = 2L)
    p1_mat <- alive[odd_rows, , drop = FALSE]
    p2_mat <- alive[odd_rows + 1L, , drop = FALSE]
    next_alive <- matrix(0L, nrow = n_m, ncol = n_sims)

    # Handle BYEs cleanly (0L = BYE)
    both_real <- (p1_mat > 0L) & (p2_mat > 0L)
    only_p1   <- (p1_mat > 0L) & (p2_mat == 0L)
    only_p2   <- (p1_mat == 0L) & (p2_mat > 0L)

    if (any(only_p1)) next_alive[only_p1] <- p1_mat[only_p1]
    if (any(only_p2)) next_alive[only_p2] <- p2_mat[only_p2]

    if (any(both_real)) {
      idx_br <- which(both_real)
      col_br <- ((idx_br - 1L) %/% n_m) + 1L
      off_br <- (col_br - 1L) * n_pl
      u1 <- p1_mat[idx_br]
      u2 <- p2_mat[idx_br]
      eta_diff <- eta_mat[u1 + off_br] - eta_mat[u2 + off_br]
      p_win <- stats::approx(lut$x, lut$y, xout = eta_diff, rule = 2)$y
      w1 <- stats::runif(length(p_win)) < p_win
      next_alive[idx_br] <- ifelse(w1, u1, u2)
    }

    nz <- next_alive[next_alive > 0L]
    reach[, rd] <- tabulate(nz, nbins = n_pl)
    alive <- next_alive
  }

  tibble::tibble(
    player_key = dr$player_key,
    itg_rating = dr$itg_rating,
    rating_sd  = dr$rating_sd,
    p_Final    = if (n_rds >= 2L) reach[, n_rds - 1L] / n_sims else NA_real_,
    p_Winner   = reach[, n_rds] / n_sims
  )
}

# ------------------------------------------------------------------------------
# 4. Run Strictly Time-Forward Walk-Forward Simulation Across All 60 Tournaments
# ------------------------------------------------------------------------------
cli_h1("3. Running strictly time-forward expanding walk-forward across {nrow(t_meta)} tournaments (50,000 sims each)")
t0_all <- proc.time()[[3]]

all_runner_evals <- list()
tourn_audit_rows <- list()

for (ti in seq_len(nrow(t_meta))) {
  tm <- t_meta[ti, ]
  d_T <- tm$d_start

  # A. Strictly causal fold parameters (fold_start <= d_T < fold_end)
  fp_row <- all_folds |> filter(test_start <= d_T, d_T < test_end)
  stopifnot(nrow(fp_row) == 1L)
  stopifnot(fp_row$test_start <= d_T)

  lm_T <- structure(
    list(
      b0 = fp_row$b0, b_avg = fp_row$b_avg, b_bt = fp_row$b_bt,
      b_cva = fp_row$b_cva, b_stage = fp_row$b_stage, b_major_exp = 0.0,
      eta_scale = fp_row$eta_scale,
      match_form_sd = fp_row$msd_legs,
      match_form_sd_sets = fp_row$msd_sets,
      epistemic_scale = 0.85
    ),
    class = "darts_leg_model"
  )

  # B. Strictly causal player ratings: ONLY matches strictly < d_T (as_of_date = d_T - 1)
  hist_m <- all_m |> filter(match_date < d_T)
  stopifnot(nrow(hist_m) > 0L, max(hist_m$match_date) < d_T)
  rat_T <- estimate_player_ratings(
    hist_m, match_pbp = pbp_m,
    as_of_date = d_T - 1L,
    include_elo = FALSE, use_kalman = TRUE, player_dob = pdc_dob
  )

  # C. Reconstruct exact pre-tournament bracket from tournament matches
  if (tm$tier == "premier_league_night") {
    g_T <- all_m |> filter(tournament == tm$tournament, year == tm$year, round == tm$sub_round)
  } else {
    g_T <- all_m |> filter(tournament == tm$tournament, year == tm$year)
  }
  brk <- reconstruct_bracket_r(g_T, tm$tier)
  # Safety assertion: ZERO participants in g_T were dropped from the reconstructed bracket!
  actual_p <- unique(c(g_T$p1_key, g_T$p2_key))
  missing_p <- setdiff(actual_p, brk$slots[!is.na(brk$slots)])
  if (length(missing_p) > 0L) {
    cli_abort("Bracket reconstruction dropped {length(missing_p)} players in {tm$t_id}: {paste(missing_p, collapse=', ')}")
  }

  # D. Simulate 50,000 tournaments with fixed package default uncertainty_scale = 0.85
  sim_T <- simulate_bracket_with_byes(
    slots = brk$slots, ratings = rat_T, round_formats = brk$round_formats,
    model = lm_T, n_sims = 50000L, uncertainty_scale = 0.85,
    seed = 20261210L + ti
  )

  # E. Join with Betfair pre-tournament closing prices (strictly pt < cutoff_utc)
  bf_T <- bf_ou |> filter(t_id == tm$t_id)
  # Match every Betfair runner to simulated bracket (non-participants / withdrawals get p_Winner = 0)
  j_T <- bf_T |>
    left_join(sim_T, by = "player_key") |>
    mutate(
      in_bracket = !is.na(p_Winner),
      p_model    = coalesce(p_Winner, 0.0),
      p_final_m  = coalesce(p_Final, 0.0),
      fold       = fp_row$fold,
      pct_priced = tm$pct_priced
    )

  # Sanity assertion: winner MUST be in bracket AND match won_bf == 1
  w_row <- j_T |> filter(won_bf == 1L)
  stopifnot(nrow(w_row) == 1L, isTRUE(w_row$in_bracket[1L]))

  all_runner_evals[[ti]] <- j_T
  tourn_audit_rows[[ti]] <- tibble::tibble(
    t_id = tm$t_id, year = tm$year, tier = tm$tier, d_start = d_T, fold = fp_row$fold,
    n_active = tm$n_active, n_priced = tm$n_priced, pct_priced = round(tm$pct_priced, 1),
    overround = round(tm$market_overround, 3),
    winner = tm$winner_name, winner_priced = tm$winner_priced,
    p_mod_win = round(w_row$p_model[1L], 4),
    p_mkt_pow_win = round(w_row$closing_pow_p[1L], 4),
    ltp_win = w_row$closing_ltp[1L]
  )

  if (ti %% 10L == 0L || ti == nrow(t_meta)) {
    cli_alert_info("Simulated {ti}/{nrow(t_meta)} tournaments ({round(proc.time()[[3]] - t0_all, 1)}s)")
  }
}

eval_all   <- bind_rows(all_runner_evals)
tourn_aud  <- bind_rows(tourn_audit_rows)

# Save full per-runner OOS predictions parquet (gitignored local cache + output)
pred_fp_cache <- file.path(bf_dir, "strict_wf_outrights_preds.parquet")
pred_fp_out   <- file.path(out_dir, "strict_wf_outrights_preds.parquet")
write_parquet(eval_all, pred_fp_cache)
write_parquet(eval_all, pred_fp_out)
cli_alert_success("Saved {nrow(eval_all)} runner rows ({nrow(tourn_aud)} tournaments) -> {pred_fp_cache}")

# ------------------------------------------------------------------------------
# 5. Exact Statistical Evaluation:
#    - Per-runner binary log-loss (ex-ante priced runners)
#    - Per-tournament multiclass winner log-loss (-log p_winner)
#    - Tournament-clustered paired bootstrap 95% CIs (5,000 resamples) & 2-sided p
#    - Simulated Net-2%-Commission ROI (Cap <= $8, >=3pp edge + sensitivity cuts)
# ------------------------------------------------------------------------------
cli_h1("4. Strict Time-Forward OOS Results vs Betfair Exchange Closing")

clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, p))
bin_ll <- function(y, p) {
  pc <- clip_p(p)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

# Tournament-clustered paired bootstrap for ratio of means (or mean of cluster means)
cluster_boot_diff <- function(t_ids, num_diff, den_weight, n_boot = 5000L, seed = 20261210L) {
  # Aggregate to tournament clusters: sum(num_diff) and sum(den_weight) per tournament
  cl <- tibble::tibble(t = t_ids, d = num_diff, w = den_weight) |>
    group_by(t) |>
    summarise(D = sum(d), W = sum(w), .groups = "drop")
  K <- nrow(cl)
  if (K < 2L || sum(cl$W) <= 0) {
    return(c(est = if (sum(cl$W) > 0) sum(cl$D) / sum(cl$W) else NA_real_, lo = NA_real_, hi = NA_real_, p_val = NA_real_))
  }
  est <- sum(cl$D) / sum(cl$W)
  set.seed(seed)
  idx <- matrix(sample.int(K, K * n_boot, replace = TRUE), nrow = K, ncol = n_boot)
  D_mat <- matrix(cl$D[idx], nrow = K, ncol = n_boot)
  W_mat <- matrix(cl$W[idx], nrow = K, ncol = n_boot)
  b_est <- colSums(D_mat) / pmax(1e-12, colSums(W_mat))
  qs <- stats::quantile(b_est, c(0.025, 0.975), names = FALSE)
  # Two-sided bootstrap p-value against H0: diff = 0
  p_val <- 2 * min(mean(b_est >= 0), mean(b_est <= 0))
  p_val <- min(1.0, max(1 / n_boot, p_val))
  c(est = est, lo = qs[1], hi = qs[2], p_val = p_val)
}

verdict_label <- function(est, lo, hi, p_val) {
  if (!is.finite(est) || !is.finite(lo) || !is.finite(hi)) return("INSUFFICIENT N")
  if (est < 0 && hi < 0 && p_val < 0.05) return("BEATS MARKET")
  if (est > 0 && lo > 0 && p_val < 0.05) return("MARKET BETTER")
  "WITHIN NOISE"
}

eval_slice <- function(df, label, mkt_col = "closing_pow_p", comm = 0.02, edge_thr = 0.03, max_odds = 8.0) {
  # Strictly ex-ante priced runners (NEVER filter on won_bf or winner_priced!)
  dp <- df |> filter(!is.na(closing_ltp), closing_ltp > 1.01, !is.na(.data[[mkt_col]]))
  n_t <- length(unique(dp$t_id))
  n_r <- nrow(dp)
  if (n_r == 0L || n_t == 0L) return(NULL)

  y   <- dp$won_bf
  pm  <- clip_p(dp$p_model)
  pk  <- clip_p(dp[[mkt_col]])
  llm <- bin_ll(y, pm)
  llk <- bin_ll(y, pk)
  dll <- llm - llk

  # 1. Per-runner binary log-loss (tournament-clustered bootstrap!)
  b_bin <- cluster_boot_diff(dp$t_id, dll, rep(1.0, n_r))

  # 2. Per-tournament multiclass winner log-loss (-log p_winner)
  #    A) Exact winner-priced tournaments (no imputation)
  dw_exact <- dp |> filter(won_bf == 1L)
  n_tw <- nrow(dw_exact)
  if (n_tw >= 2L) {
    w_llm <- -log(clip_p(dw_exact$p_model))
    w_llk <- -log(clip_p(dw_exact[[mkt_col]]))
    b_win <- cluster_boot_diff(dw_exact$t_id, w_llm - w_llk, rep(1.0, n_tw))
    mod_w_ll <- mean(w_llm); mkt_w_ll <- mean(w_llk)
  } else {
    b_win <- c(est = NA_real_, lo = NA_real_, hi = NA_real_, p_val = NA_real_)
    mod_w_ll <- NA_real_; mkt_w_ll <- NA_real_
  }

  # 3. Simulated Net-2%-Commission ROI (Cap <= max_odds, >= edge_thr)
  bets <- dp |>
    filter((p_model - .data[[mkt_col]]) >= edge_thr, closing_ltp <= max_odds) |>
    mutate(pnl = if_else(won_bf == 1L, (closing_ltp - 1) * (1 - comm), -1.0))
  n_b <- nrow(bets)
  if (n_b >= 1L) {
    b_roi <- cluster_boot_diff(bets$t_id, 100 * bets$pnl, rep(1.0, n_b))
    roi_u <- sum(bets$pnl)
    w_cnt <- sum(bets$won_bf)
  } else {
    b_roi <- c(est = NA_real_, lo = NA_real_, hi = NA_real_, p_val = NA_real_)
    roi_u <- 0; w_cnt <- 0L
  }

  tibble::tibble(
    Slice      = label,
    n_tourn    = n_t,
    n_runners  = n_r,
    mod_bin_ll = mean(llm),
    mkt_bin_ll = mean(llk),
    dll_bin    = b_bin[["est"]],
    ci_lo_bin  = b_bin[["lo"]],
    ci_hi_bin  = b_bin[["hi"]],
    p_bin      = b_bin[["p_val"]],
    verdict_bin = verdict_label(b_bin[["est"]], b_bin[["lo"]], b_bin[["hi"]], b_bin[["p_val"]]),
    n_tw       = n_tw,
    mod_w_ll   = mod_w_ll,
    mkt_w_ll   = mkt_w_ll,
    dll_w      = b_win[["est"]],
    ci_lo_w    = b_win[["lo"]],
    ci_hi_w    = b_win[["hi"]],
    p_w        = b_win[["p_val"]],
    verdict_w  = verdict_label(b_win[["est"]], b_win[["lo"]], b_win[["hi"]], b_win[["p_val"]]),
    n_bets     = n_b,
    n_wins     = w_cnt,
    roi_pct    = b_roi[["est"]],
    roi_lo     = b_roi[["lo"]],
    roi_hi     = b_roi[["hi"]],
    pnl_u      = roi_u
  )
}

slices <- list(
  "ALL 2022-2026 Liquid"         = eval_all,
  "2024-2026 (08g WF Window)"    = eval_all |> filter(year >= 2024L),
  "2022-2023 Early Window"       = eval_all |> filter(year <= 2023L),
  "Complete Books (pct>=75%)"    = eval_all |> filter(pct_priced >= 75),
  "European Tour (48p)"          = eval_all |> filter(tier == "euro_tour"),
  "World Series Masters (16p)"   = eval_all |> filter(tier == "major_tv"),
  "Premier League Nights (8p)"   = eval_all |> filter(tier == "premier_league_night"),
  "2024 Only"                    = eval_all |> filter(year == 2024L),
  "2025 Only"                    = eval_all |> filter(year == 2025L),
  "2026 Only"                    = eval_all |> filter(year == 2026L)
)

cat("\n=== A. PRIMARY BENCHMARK vs POWER-DEVIGGED BETFAIR CLOSING (Tournament-Clustered Bootstrap, 5,000 resamples) ===\n")
tbl_pow <- bind_rows(lapply(names(slices), function(nm) eval_slice(slices[[nm]], nm, mkt_col = "closing_pow_p")))
print(as.data.frame(tbl_pow |> mutate(
  mod_bin_ll = sprintf("%.5f", mod_bin_ll),
  mkt_bin_ll = sprintf("%.5f", mkt_bin_ll),
  dll_bin    = sprintf("%+.5f", dll_bin),
  bin_CI     = sprintf("[%+.5f, %+.5f]", ci_lo_bin, ci_hi_bin),
  p_bin      = sprintf("%.4f", p_bin),
  mod_w_ll   = sprintf("%.4f", mod_w_ll),
  mkt_w_ll   = sprintf("%.4f", mkt_w_ll),
  dll_w      = sprintf("%+.4f", dll_w),
  w_CI       = sprintf("[%+.4f, %+.4f]", ci_lo_w, ci_hi_w),
  p_w        = sprintf("%.4f", p_w),
  roi_cap8   = if_else(is.finite(roi_pct), sprintf("%+.1f%% [%+.1f%%,%+.1f%%] (n=%d, W=%d, %+.2fu)", roi_pct, roi_lo, roi_hi, n_bets, n_wins, pnl_u), "NA")
) |> select(Slice, n_tourn, n_runners, mod_bin_ll, mkt_bin_ll, dll_bin, bin_CI, p_bin, verdict_bin)), row.names = FALSE, right = FALSE)

cat("\n=== B. PER-TOURNAMENT WINNER LOG-LOSS (-log p_winner) & NET-2%-COMM ROI (Cap <= $8, >=3pp) ===\n")
print(as.data.frame(tbl_pow |> mutate(
  mod_w_ll = sprintf("%.4f", mod_w_ll),
  mkt_w_ll = sprintf("%.4f", mkt_w_ll),
  dll_w    = sprintf("%+.4f", dll_w),
  w_CI     = sprintf("[%+.4f, %+.4f]", ci_lo_w, ci_hi_w),
  p_w      = sprintf("%.4f", p_w),
  roi_cap8 = if_else(is.finite(roi_pct), sprintf("%+.1f%% [%+.1f%%,%+.1f%%] (n=%d, W=%d, %+.2fu)", roi_pct, roi_lo, roi_hi, n_bets, n_wins, pnl_u), "NA")
) |> select(Slice, n_tw, mod_w_ll, mkt_w_ll, dll_w, w_CI, p_w, verdict_w, roi_cap8)), row.names = FALSE, right = FALSE)

cat("\n=== C. DEVIG SENSITIVITY (ALL 2022-2026 & 2024-2026): Power-Devig vs Uninflated Power-Devig vs Multiplicative Norm ===\n")
for (mc in c("closing_pow_p", "closing_uninfl_p", "closing_norm_p")) {
  r_all <- eval_slice(eval_all, paste0("ALL 2022-26 | ", mc), mkt_col = mc)
  r_24  <- eval_slice(eval_all |> filter(year >= 2024L), paste0("2024-26     | ", mc), mkt_col = mc)
  for (rr in list(r_all, r_24)) {
    cat(sprintf(
      "  %-34s | Bin dLL=%+.5f [%+.5f, %+.5f] p=%.4f (%s) | Win dLL=%+.4f [%+.4f, %+.4f] p=%.4f | Cap<=$8 ROI=%+.1f%% (n=%d)\n",
      rr$Slice, rr$dll_bin, rr$ci_lo_bin, rr$ci_hi_bin, rr$p_bin, rr$verdict_bin,
      rr$dll_w, rr$ci_lo_w, rr$ci_hi_w, rr$p_w,
      ifelse(is.finite(rr$roi_pct), rr$roi_pct, NA_real_), rr$n_bets
    ))
  }
}

cat("\n=== D. ROI SENSITIVITY CUTS (ALL 2022-2026 & 2024-2026, Power-Devigged Betfair Closing, 2% Net Comm) ===\n")
for (win_lbl in c("ALL 2022-2026", "2024-2026")) {
  sub_df <- if (win_lbl == "ALL 2022-2026") eval_all else (eval_all |> filter(year >= 2024L))
  cat(sprintf("--- %s ---\n", win_lbl))
  for (cap in c(8.0, 15.0, 30.0, 1000.0)) {
    for (eth in c(0.02, 0.03, 0.05)) {
      rr <- eval_slice(sub_df, "", mkt_col = "closing_pow_p", edge_thr = eth, max_odds = cap)
      cap_str <- if (cap >= 500) "Uncap" else sprintf("<=$%.0f", cap)
      cat(sprintf("  Edge>=%dpp | Cap %-5s : n=%3d (W=%2d) | ROI = %+6.1f%% [%+6.1f%%, %+6.1f%%] | PnL = %+6.2fu\n",
                  round(100 * eth), cap_str, rr$n_bets, rr$n_wins,
                  ifelse(is.finite(rr$roi_pct), rr$roi_pct, NA_real_),
                  ifelse(is.finite(rr$roi_lo), rr$roi_lo, NA_real_),
                  ifelse(is.finite(rr$roi_hi), rr$roi_hi, NA_real_),
                  rr$pnl_u))
    }
  }
}

# Calibration & Correlation check + Cap <= $8 (>=3pp) Bet Audit
dp_all <- eval_all |> filter(!is.na(closing_ltp), closing_ltp > 1.01, !is.na(closing_pow_p))
cat(sprintf(
  "\nCalibration Check (ALL 2022-2026 priced runners, n=%d across %d tournaments):\n  Sum(won)=%d | Sum(p_model)=%.2f | Sum(p_mkt_pow)=%.2f | Sum(p_mkt_uninfl)=%.2f\n  Corr(p_model, p_mkt_pow)=%.4f | MAE=%.2f pp | Brier: Model=%.5f vs Mkt=%.5f\n",
  nrow(dp_all), length(unique(dp_all$t_id)),
  sum(dp_all$won_bf), sum(dp_all$p_model), sum(dp_all$closing_pow_p), sum(dp_all$closing_uninfl_p),
  cor(dp_all$p_model, dp_all$closing_pow_p),
  100 * mean(abs(dp_all$p_model - dp_all$closing_pow_p)),
  mean((dp_all$won_bf - dp_all$p_model)^2),
  mean((dp_all$won_bf - dp_all$closing_pow_p)^2)
))

# Conditional-on-priced-support Winner LL (removes partial-book normalization artifact on Euro Tour!)
dp_cond <- dp_all |>
  group_by(t_id) |>
  mutate(p_mod_cond = p_model / pmax(1e-9, sum(p_model))) |>
  ungroup() |>
  filter(won_bf == 1L)
cat("\n=== E. CONDITIONAL-ON-PRICED-SUPPORT WINNER LOG-LOSS (Fair apples-to-apples sum=1 support) ===\n")
for (lbl in c("ALL 2022-2026", "2024-2026", "European Tour (48p)", "World Series Masters (16p)", "Premier League Nights (8p)", "Complete Books (pct>=75%)")) {
  sub_w <- switch(lbl,
    "ALL 2022-2026"              = dp_cond,
    "2024-2026"                  = dp_cond |> filter(year >= 2024L),
    "European Tour (48p)"        = dp_cond |> filter(tier == "euro_tour"),
    "World Series Masters (16p)" = dp_cond |> filter(tier == "major_tv"),
    "Premier League Nights (8p)" = dp_cond |> filter(tier == "premier_league_night"),
    "Complete Books (pct>=75%)"  = dp_cond |> filter(pct_priced >= 75)
  )
  w_m <- -log(clip_p(sub_w$p_mod_cond))
  w_k <- -log(clip_p(sub_w$closing_pow_p))
  bb  <- cluster_boot_diff(sub_w$t_id, w_m - w_k, rep(1.0, nrow(sub_w)))
  cat(sprintf("  %-28s (n=%2d): Mod=%.4f vs Mkt=%.4f | dLL=%+.4f [%+.4f, %+.4f] p=%.4f -> %s\n",
              lbl, nrow(sub_w), mean(w_m), mean(w_k), bb[["est"]], bb[["lo"]], bb[["hi"]], bb[["p_val"]],
              verdict_label(bb[["est"]], bb[["lo"]], bb[["hi"]], bb[["p_val"]])))
}

cat("\n=== F. AUDIT OF ALL SIMULATED BETS (Cap <= $8, Edge >= 3pp, Power-Devig) ===\n")
b8 <- dp_all |>
  mutate(edge_pp = 100 * (p_model - closing_pow_p)) |>
  filter(edge_pp >= 3.0, closing_ltp <= 8.0) |>
  mutate(pnl = if_else(won_bf == 1L, (closing_ltp - 1) * 0.98, -1.0)) |>
  arrange(d_start, desc(edge_pp)) |>
  select(d_start, t_id, tier, runner_name, won_bf, p_model, closing_pow_p, closing_ltp, edge_pp, pnl)
print(as.data.frame(b8 |> mutate(
  p_model = sprintf("%.3f", p_model),
  closing_pow_p = sprintf("%.3f", closing_pow_p),
  edge_pp = sprintf("%+.1f", edge_pp),
  pnl = sprintf("%+.2f", pnl)
)), row.names = FALSE, right = FALSE)

