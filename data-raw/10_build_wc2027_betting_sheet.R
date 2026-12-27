# 10_build_wc2027_betting_sheet.R
# One-command reproducible generator for Pete's strictly personal-use
# PDC World Championship 2027 Betfair Exchange Betting Sheet & Past OOS ROI Dashboard.
#
# Outputs (all strictly local & gitignored in data-raw/output/betting_sheet/):
#   1. wc2027_betting_sheet.html  — Interactive sortable/filterable dark-desk dashboard
#   2. wc2027_betting_sheet.xlsx  — Formula-driven 5-tab Excel workbook (+ Bet Log)
#
# Usage:
#   Rscript data-raw/10_build_wc2027_betting_sheet.R                # fast live refresh (~15s)
#   Rscript data-raw/10_build_wc2027_betting_sheet.R --rebuild-roi  # also recompute 6-yr OOS ROI cache
#
# STRICTLY PERSONAL USE ONLY — never commit Betfair data or upload to R2 / ITG.

args <- commandArgs(trailingOnly = TRUE)
rebuild_roi <- "--rebuild-roi" %in% args
keep_tmp    <- "--keep-tmp" %in% args
use_cache   <- "--use-cache" %in% args

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root, quiet = TRUE)
library(arrow)
library(dplyr)
library(jsonlite)
library(oddsdata)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
out_dir   <- file.path(pkg_root, "data-raw/output")
itg_dir   <- file.path(out_dir, "itg_r2")
sheet_dir <- file.path(out_dir, "betting_sheet")
dir.create(sheet_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Ensure Past OOS ROI Cache exists (or rebuild on request)
# ------------------------------------------------------------------------------
roi_cache_fp    <- file.path(cache_dir, "past_roi_cuts_v6.parquet")
ledger_cache_fp <- file.path(cache_dir, "past_oos_bets_v6.parquet")

if (rebuild_roi || !file.exists(roi_cache_fp) || !file.exists(ledger_cache_fp)) {
  cli_h1("Rebuilding Model v6 Past OOS ROI Cache (10a_build_past_roi_cache.R)")
  source(file.path(pkg_root, "data-raw/10a_build_past_roi_cache.R"), local = new.env())
}

roi_tbl    <- read_parquet(roi_cache_fp)
ledger_tbl <- read_parquet(ledger_cache_fp)

# ------------------------------------------------------------------------------
# 2. Load Model v6 WC 2027 Outputs
# ------------------------------------------------------------------------------
cli_h1("Loading Model v6 WC 2027 forecasts & ratings")
sim_df   <- read_parquet(file.path(itg_dir, "wc2027_simulation.parquet")) |>
  mutate(quarter = ifelse(grepl("^Q", as.character(quarter)), as.character(quarter), paste0("Q", quarter)))
match_df <- read_parquet(file.path(itg_dir, "wc2027_matchups.parquet")) |>
  mutate(quarter = ifelse(grepl("^Q", as.character(quarter)), as.character(quarter), paste0("Q", quarter)))
props_df <- read_parquet(file.path(itg_dir, "wc2027_r1_props.parquet"))
rat_df   <- read_parquet(file.path(itg_dir, "ratings.parquet"))
leg_mod  <- readRDS(file.path(out_dir, "leg_model_final.rds"))
pbp_m_fp <- file.path(out_dir, "match_pbp_metrics.parquet")
pbp_180_lut <- if (file.exists(pbp_m_fp)) {
  compute_pbp_180_rates_2h(read_parquet(pbp_m_fp), ratings = rat_df)
} else {
  NULL
}

wc_keys <- unique(sim_df$player_key)
cli_alert_success("Loaded {nrow(sim_df)} WC players, {nrow(match_df)} R1 matches, {nrow(props_df)} R1 prop sheets")

# Live in-tournament momentum & schedule-context tracker (updates rat_df automatically once WC 2027 starts Dec 11!)
live_wc_res <- tryCatch(wc_fetch_live_results(2027L), error = function(e) NULL)
live_wc_sched <- list()
if (!is.null(live_wc_res) && nrow(live_wc_res) > 0L) {
  rat_df <- apply_live_tournament_momentum(rat_df, live_wc_res, weight = 0.22, cap = 2.5)
  n_shifted <- sum(!is.na(rat_df$live_n) & rat_df$live_n > 0L)
  cli_alert_success("Applied live WC 2027 momentum from {nrow(live_wc_res)} completed match(es) ({n_shifted} player ratings updated)")
  if ("match_date" %in% names(live_wc_res)) {
    for (ri in seq_len(nrow(live_wc_res))) {
      md <- suppressWarnings(as.Date(live_wc_res$match_date[ri]))
      if (is.na(md)) next
      for (pk_i in c(live_wc_res$p1_key[ri], live_wc_res$p2_key[ri])) {
        if (!is.na(pk_i) && nzchar(pk_i)) {
          live_wc_sched[[pk_i]] <- sort(unique(c(live_wc_sched[[pk_i]], md)))
        }
      }
    }
  }
}

# ------------------------------------------------------------------------------
# 3. Discover & Fetch Live Betfair Exchange WC 2027 Markets + Top-of-Book Depth
# ------------------------------------------------------------------------------
cli_h1("Fetching live Betfair Exchange PDC World Championship markets & orderbook depth")

discover_bf_wc_markets <- function() {
  body <- list(
    filter = list(
      productTypes = list("EXCHANGE"),
      eventTypeIds = list(3503L),
      maxResults = 1000L
    ),
    facets = list(list(type = "MARKET", maxValues = 1000L)),
    currencyCode = "AUD",
    locale = "en"
  )
  r <- oddsdata:::http_text(oddsdata:::bf_nav, body)
  if (is.null(r$status) || r$status != 200L) {
    cli_abort("Betfair scan API failed with HTTP {r$status}")
  }
  j <- jsonlite::fromJSON(r$text, simplifyVector = FALSE)
  ev <- j$attachments$events
  cp <- j$attachments$competitions
  mk <- j$attachments$markets
  if (!length(mk)) return(tibble::tibble())

  bind_rows(lapply(mk, function(m) {
    eid <- as.character(m$eventId %||% "")
    cid <- as.character(m$competitionId %||% "")
    ev_name <- if (!is.null(ev[[eid]])) ev[[eid]]$name %||% NA_character_ else NA_character_
    cp_name <- if (!is.null(cp[[cid]])) cp[[cid]]$name %||% NA_character_ else NA_character_
    tibble::tibble(
      competition_id = cid,
      competition    = as.character(cp_name),
      event_id       = eid,
      event          = trimws(as.character(ev_name)),
      market_id      = as.character(m$marketId),
      market         = trimws(as.character(m$marketName %||% NA_character_)),
      market_type    = as.character(m$marketType %||% NA_character_),
      market_time    = as.character(m$marketTime %||% NA_character_),
      total_matched  = as.numeric(m$totalMatched %||% 0),
      n_runners      = as.integer(m$numberOfRunners %||% NA_integer_)
    )
  }))
}

fetch_bf_orderbook <- function(market_ids, chunk_size = 5L) {
  ids <- unique(market_ids)
  chunks <- split(ids, ceiling(seq_along(ids) / chunk_size))
  parse_ero <- function(text) {
    j <- jsonlite::fromJSON(text, simplifyVector = FALSE)
    out <- list()
    for (et in j$eventTypes) {
      for (n in et$eventNodes) {
        ev_id   <- as.character(n$eventId %||% "")
        ev_name <- trimws(as.character(n[["event"]][["eventName"]] %||% NA_character_))
        ev_open <- as.character(n[["event"]][["openDate"]] %||% NA_character_)
        for (m in n$marketNodes) {
          m_id   <- as.character(m$marketId %||% "")
          m_name <- trimws(as.character(m$description$marketName %||% NA_character_))
          m_type <- as.character(m$description$marketType %||% NA_character_)
          m_stat <- as.character(m$state$status %||% NA_character_)
          m_mtch <- as.numeric(m$state$totalMatched %||% 0)
          runs <- Filter(function(r) !identical(r$state$status, "REMOVED"), m$runners)
          if (!length(runs)) next
          for (rr in runs) {
            atb <- rr$exchange$availableToBack
            atl <- rr$exchange$availableToLay
            bp  <- if (length(atb) >= 1L) as.numeric(atb[[1]]$price) else NA_real_
            bs  <- if (length(atb) >= 1L) as.numeric(atb[[1]]$size)  else 0
            bd3 <- if (length(atb) >= 1L) sum(vapply(atb, function(z) as.numeric(z$size %||% 0), numeric(1))) else 0
            lp  <- if (length(atl) >= 1L) as.numeric(atl[[1]]$price) else NA_real_
            ls  <- if (length(atl) >= 1L) as.numeric(atl[[1]]$size)  else 0
            ld3 <- if (length(atl) >= 1L) sum(vapply(atl, function(z) as.numeric(z$size %||% 0), numeric(1))) else 0
            out[[length(out) + 1L]] <- tibble::tibble(
              event_id = ev_id, event = ev_name, start_utc = ev_open,
              market_id = m_id, market = m_name, market_type = m_type,
              market_status = m_stat, total_matched = m_mtch,
              selection_id = as.character(rr$selectionId %||% ""),
              selection = trimws(as.character(rr$description$runnerName %||% "")),
              handicap = as.numeric(rr$handicap %||% 0),
              back_price = bp, back_size = round(bs, 2), back_depth3 = round(bd3, 2),
              lay_price  = lp, lay_size  = round(ls, 2), lay_depth3  = round(ld3, 2),
              ltp = as.numeric(rr$state$lastPriceTraded %||% NA_real_)
            )
          }
        }
      }
    }
    bind_rows(out)
  }

  build_ero_url <- function(mids) {
    paste0(
      oddsdata:::bf_ero,
      "?alt=json&currencyCode=AUD&locale=en&marketIds=",
      paste(mids, collapse = ","),
      "&types=MARKET_STATE,MARKET_DESCRIPTION,EVENT,RUNNER_DESCRIPTION,RUNNER_STATE,RUNNER_EXCHANGE_PRICES_BEST"
    )
  }

  fetch_one <- function(mids) {
    r <- oddsdata:::http_text(build_ero_url(mids))
    if (!is.null(r$status) && r$status == 200L) return(parse_ero(r$text))
    NULL
  }

  # Parallel chunked fetch via httr2 (6-8x faster when 100-300+ WC prop markets open!)
  res <- list()
  reqs <- lapply(chunks, function(ch) httr2::request(build_ero_url(ch)) |> httr2::req_timeout(15))
  resps <- tryCatch(
    httr2::req_perform_parallel(reqs, on_error = "continue", max_active = 8L),
    error = function(e) NULL
  )
  if (!is.null(resps) && length(resps) == length(chunks)) {
    for (ci in seq_along(chunks)) {
      rp <- resps[[ci]]
      got <- if (inherits(rp, "httr2_response") && httr2::resp_status(rp) == 200L) {
        tryCatch(parse_ero(httr2::resp_body_string(rp)), error = function(e) NULL)
      } else NULL
      if (!is.null(got) && nrow(got) > 0L) {
        res[[length(res) + 1L]] <- got
      } else {
        for (mid in chunks[[ci]]) {
          g1 <- tryCatch(fetch_one(mid), error = function(e) NULL)
          if (!is.null(g1) && nrow(g1) > 0L) res[[length(res) + 1L]] <- g1
        }
      }
    }
  } else {
    for (ch in chunks) {
      got <- tryCatch(fetch_one(ch), error = function(e) NULL)
      if (!is.null(got) && nrow(got) > 0L) {
        res[[length(res) + 1L]] <- got
      } else {
        for (mid in ch) {
          g1 <- tryCatch(fetch_one(mid), error = function(e) NULL)
          if (!is.null(g1) && nrow(g1) > 0L) res[[length(res) + 1L]] <- g1
        }
      }
    }
  }
  bind_rows(res)
}

hist_fp <- file.path(cache_dir, "wc2027_odds_history.parquet")
bf_snap_fp <- file.path(sheet_dir, "wc2027_bf_snapshots.parquet")
live_bf_ok <- FALSE
bf_book <- NULL

if (!use_cache) {
  bf_try <- tryCatch({
    all_bf_mkts <- discover_bf_wc_markets()
    wc_mkts <- all_bf_mkts |>
      filter(
        competition_id == "10474272" |
          grepl("PDC World Championship", competition, ignore.case = TRUE) |
          grepl("PDC World Championship", event, ignore.case = TRUE)
      ) |>
      distinct(market_id, .keep_all = TRUE)

    cli_alert_success("Discovered {nrow(wc_mkts)} live Betfair Exchange PDC World Championship markets (excluded {nrow(all_bf_mkts) - nrow(wc_mkts)} non-PDC/WDF markets)")
    print(wc_mkts |> count(market_type, market, sort = TRUE))

    book <- fetch_bf_orderbook(wc_mkts$market_id, chunk_size = 5L) |>
      left_join(wc_mkts |> select(market_id, competition, market_time), by = "market_id") |>
      mutate(
        start_iso = coalesce(market_time, start_utc),
        start_posix = suppressWarnings(as.POSIXct(sub("\\.\\d+Z$", "Z", start_iso), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
        start_local = ifelse(!is.na(start_posix), format(start_posix, "%b %d %H:%M", tz = "Australia/Sydney"), "")
      )
    list(ok = TRUE, book = book)
  }, error = function(e) {
    cli_alert_warning("Live Betfair fetch unavailable ({conditionMessage(e)}); falling back to latest cached snapshot.")
    list(ok = FALSE, book = NULL)
  })
  live_bf_ok <- isTRUE(bf_try$ok) && !is.null(bf_try$book) && nrow(bf_try$book) > 0L
  if (live_bf_ok) bf_book <- bf_try$book
}

if (!live_bf_ok) {
  if (!file.exists(hist_fp)) {
    cli_abort("Cannot fall back to cached Betfair snapshot: missing {hist_fp}")
  }
  h_all <- tibble::as_tibble(read_parquet(hist_fp))
  latest_ts <- max(h_all$snapshot_utc, na.rm = TRUE)
  bf_book <- h_all |>
    filter(snapshot_utc == latest_ts) |>
    mutate(
      competition = "PDC World Championship",
      market_time = NA_character_,
      start_utc = NA_character_,
      start_iso = NA_character_,
      start_posix = as.POSIXct(NA, tz = "UTC"),
      start_local = "",
      back_depth3 = back_size,
      lay_depth3 = lay_size
    )
  # Restore market labels from previous priced snapshot if available
  if (file.exists(bf_snap_fp)) {
    s_prev <- tibble::as_tibble(read_parquet(bf_snap_fp)) |>
      filter(snapshot_utc == max(snapshot_utc, na.rm = TRUE)) |>
      distinct(market_id, market)
    bf_book <- bf_book |> left_join(s_prev, by = "market_id")
  }
  if (!("market" %in% names(bf_book))) bf_book$market <- NA_character_
  bf_book <- bf_book |>
    mutate(market = coalesce(market, case_when(
      market_type == "COMBINED_TOTAL" ~ "Total 180s",
      market_type == "MOST_180S" ~ "Most 180s",
      market_type == "MATCH_ODDS" ~ "Match Odds",
      market_type == "HANDICAP" ~ "Set Handicap",
      market_type == "CORRECT_SCORE" ~ "Correct Score",
      market_type == "OUTRIGHT_WINNER" ~ "Winner",
      market_type == "TO_REACH_FINAL" ~ "To Reach The Final",
      TRUE ~ market_type
    )))
  cli_alert_info("Loaded cached Betfair snapshot ({latest_ts}): {nrow(bf_book)} runner lines across {length(unique(bf_book$market_id))} markets")
}

# Compute market-level clean fair implied probabilities & overround
# Ignore dummy Exchange placeholder ticks (back <= 1.02 on unformed/wide/unmatched books, or lay >= 500 when back <= 20)
bf_book <- bf_book |>
  mutate(
    is_junk_back = !is.na(back_price) & back_price <= 1.02 & (is.na(lay_price) | lay_price >= 1.15 | coalesce(total_matched, 0) < 50),
    is_junk_lay  = !is.na(lay_price)  & lay_price  >= 500  & !is.na(back_price) & back_price <= 20,
    raw_back_p = if_else(!is.na(back_price) & back_price > 1.0 & !is_junk_back, 1 / back_price, NA_real_),
    raw_lay_p  = if_else(!is.na(lay_price)  & lay_price  > 1.0 & !is_junk_lay,  1 / lay_price,  NA_real_),
    raw_mid_p  = case_when(
      !is.na(raw_back_p) & !is.na(raw_lay_p) ~ 0.5 * (raw_back_p + raw_lay_p),
      !is.na(raw_back_p) ~ raw_back_p,
      !is.na(raw_lay_p)  ~ raw_lay_p,
      !is.na(ltp) & ltp > 1.0 ~ 1 / ltp,
      TRUE ~ NA_real_
    )
  ) |>
  select(-is_junk_back, -is_junk_lay) |>
  group_by(market_id, abs_hc = abs(handicap)) |>
  mutate(
    mkt_sum_mid  = sum(raw_mid_p, na.rm = TRUE),
    mkt_overround = sum(raw_back_p, na.rm = TRUE),
    # Only compute bf_fair_p on genuinely formed liquid books (prevents 1.01 spoof books from fabricating ~30% fair probs)
    bf_fair_p    = if_else(mkt_sum_mid > 0 & mkt_sum_mid <= 1.35 & coalesce(total_matched, 0) >= 50, raw_mid_p / mkt_sum_mid, NA_real_)
  ) |>
  ungroup() |>
  select(-abs_hc, -mkt_sum_mid)

cli_alert_success("Ready {nrow(bf_book)} Betfair runner lines across {length(unique(bf_book$market_id))} WC markets")

# Append timestamped line-movement snapshot to local gitignored history (only on live fetch)
if (live_bf_ok) {
  snap_now <- bf_book |>
    transmute(
      snapshot_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      market_id, market_type, event, selection, handicap,
      back_price, back_size, lay_price, lay_size, ltp, bf_fair_p, total_matched
    )
  if (file.exists(hist_fp)) {
    old_h <- tibble::as_tibble(read_parquet(hist_fp))
    tmp_h <- paste0(hist_fp, ".tmp")
    write_parquet(bind_rows(old_h, snap_now), tmp_h)
    rm(old_h); gc()
    file.rename(tmp_h, hist_fp)
  } else {
    write_parquet(snap_now, hist_fp)
  }
}

# ------------------------------------------------------------------------------
# 4. Price EVERY Open Betfair WC Market with Model v6
# ------------------------------------------------------------------------------
cli_h1("Pricing live Betfair WC 2027 runners with Model v6")

sim_lut <- sim_df |>
  select(
    player_key, player_name, quarter, seed, r1_match, itg_rating, rating_sd,
    n_matches, is_unseen, p_L64, p_L32, p_L16, p_QF, p_SF, p_Final, p_Winner,
    path_difficulty_qf, r1_title_leverage_pp
  )

# Dynamic remaining-tournament P(>=1 nine-darter) from live bracket state & player 3DA.
# Empirical per-player-leg hazard fitted on 260,916 DartConnect PBP player-legs (84 nine-darters):
#   lambda(3DA) = exp(-7.8668 + 0.1997 * (3DA - 95.0))
compute_dynamic_9darter_prob <- function(sim_tbl, already_hit = FALSE) {
  if (isTRUE(already_hit)) return(1.0)
  if (is.null(sim_tbl) || nrow(sim_tbl) == 0L) return(0.701)
  req_cols <- c("p_L64", "p_L32", "p_L16", "p_QF", "p_SF", "p_Final")
  if (!all(req_cols %in% names(sim_tbl))) return(0.701)
  round_spec <- list(
    list(col = NULL,      min_rw = 1L, e_legs = 15.4),
    list(col = "p_L64",   min_rw = 2L, e_legs = 15.4),
    list(col = "p_L32",   min_rw = 3L, e_legs = 21.8),
    list(col = "p_L16",   min_rw = 4L, e_legs = 22.0),
    list(col = "p_QF",    min_rw = 5L, e_legs = 27.5),
    list(col = "p_SF",    min_rw = 6L, e_legs = 33.2),
    list(col = "p_Final", min_rw = 7L, e_legs = 39.0)
  )
  has_elim <- "is_eliminated" %in% names(sim_tbl)
  has_rw   <- "rounds_won" %in% names(sim_tbl)
  total_exp <- 0.0
  for (ri in seq_len(nrow(sim_tbl))) {
    if (has_elim && isTRUE(sim_tbl$is_eliminated[ri])) next
    rw <- if (has_rw && !is.na(sim_tbl$rounds_won[ri])) as.integer(sim_tbl$rounds_won[ri]) else 0L
    rem_legs <- 0.0
    for (sp in round_spec) {
      if (rw < sp$min_rw) {
        p_play <- if (is.null(sp$col)) 1.0 else as.numeric(sim_tbl[[sp$col]][ri])
        if (!is.na(p_play) && p_play > 0.0) rem_legs <- rem_legs + p_play * sp$e_legs
      }
    }
    if (rem_legs <= 0.0) next
    sk <- NA_real_
    if ("avg_skill" %in% names(sim_tbl)) sk <- suppressWarnings(as.numeric(sim_tbl$avg_skill[ri]))
    if (is.na(sk) && "itg_rating" %in% names(sim_tbl)) sk <- suppressWarnings(as.numeric(sim_tbl$itg_rating[ri]))
    if (is.na(sk)) sk <- 93.0
    sk <- max(75.0, min(110.0, sk))
    lam <- exp(-7.8668 + 0.1997 * (sk - 95.0))
    total_exp <- total_exp + rem_legs * lam
  }
  if (total_exp <= 0.0) return(0.0)
  max(0.001, min(0.999, 1.0 - exp(-total_exp)))
}

p_9d_tourn_dyn <- compute_dynamic_9darter_prob(sim_df, already_hit = FALSE)

# Winning Quarter & Half probabilities from simulation
qtr_probs <- sim_df |>
  group_by(quarter) |>
  summarise(p_win_qtr = sum(p_Winner, na.rm = TRUE), .groups = "drop")

half_probs <- tibble::tibble(
  half = c("Top Half", "Bottom Half"),
  p_win_half = c(
    sum(sim_df$p_Winner[sim_df$quarter %in% c("Q1", "Q2")], na.rm = TRUE),
    sum(sim_df$p_Winner[sim_df$quarter %in% c("Q3", "Q4")], na.rm = TRUE)
  )
)

# Helper: dynamic production match win prob (for any R2+ match not in R1 matchups table)
ep_sc   <- leg_mod$epistemic_scale %||% 0.85
eta_sc  <- leg_mod$eta_scale %||% 1.0
b_stg   <- leg_mod$b_stage %||% 0.0
b_cva   <- leg_mod$b_cva %||% 0.60
b_maj   <- leg_mod$b_major_exp %||% 0.010
ss_beta <- leg_mod$stage_split_beta %||% 0.0
eta_per_3da <- max(0.08, leg_mod$b_avg + 0.10 * leg_mod$b_bt) * eta_sc

calc_pair_win_prob <- function(k1, k2, first_to_sets = 3L, match_date = NULL) {
  r1 <- rat_df[rat_df$player_key == k1, , drop = FALSE]
  r2 <- rat_df[rat_df$player_key == k2, , drop = FALSE]
  avg1 <- if (nrow(r1) > 0L) r1$avg_skill[1] else 83.0
  avg2 <- if (nrow(r2) > 0L) r2$avg_skill[1] else 83.0
  bt1  <- if (nrow(r1) > 0L) r1$bt_theta[1] else -0.35
  bt2  <- if (nrow(r2) > 0L) r2$bt_theta[1] else -0.35
  stg1 <- if (nrow(r1) > 0L) r1$stage_delta[1] else 0
  stg2 <- if (nrow(r2) > 0L) r2$stage_delta[1] else 0
  ss1  <- if (nrow(r1) > 0L && "stage_split_eb" %in% names(r1) && is.finite(r1$stage_split_eb[1])) r1$stage_split_eb[1] else 0
  ss2  <- if (nrow(r2) > 0L && "stage_split_eb" %in% names(r2) && is.finite(r2$stage_split_eb[1])) r2$stage_split_eb[1] else 0
  cva1 <- if (nrow(r1) > 0L) r1$finishing_cva[1] else 0
  cva2 <- if (nrow(r2) > 0L) r2$finishing_cva[1] else 0
  maj1 <- if (nrow(r1) > 0L) r1$major_exp[1] else 0
  maj2 <- if (nrow(r2) > 0L) r2$major_exp[1] else 0
  sd1  <- if (nrow(r1) > 0L) r1$rating_sd[1] else 4.5
  sd2  <- if (nrow(r2) > 0L) r2$rating_sd[1] else 4.5

  eta <- eta_sc * (
    leg_mod$b_avg * (avg1 - avg2) + leg_mod$b_bt * (bt1 - bt2) +
      b_stg * (stg1 - stg2) + b_cva * (cva1 - cva2) + b_maj * (maj1 - maj2)
  )
  fsd <- sqrt(leg_mod$match_form_sd_sets^2 + (ep_sc * eta_per_3da)^2 * (sd1^2 + sd2^2))
  p_raw <- prob_match_integrated(
    b0 = leg_mod$b0, eta_skill = eta, match_form_sd = fsd,
    format = "sets", first_to = first_to_sets, first_to_legs = 3L,
    tiebreak_deciding_set = (first_to_sets >= 4L)
  )
  if (is.finite(ss_beta) && ss_beta != 0.0) {
    p_raw <- adjust_darts_stage_split(p_raw, stage_split_1 = ss1, stage_split_2 = ss2, stage_split_beta = ss_beta)
  }
  # Apply OOS-validated schedule context (B2B turnaround fatigue & on-site acclimation) when live WC match dates exist
  if (length(live_wc_sched) > 0L && !is.null(match_date) && !is.na(match_date)) {
    md <- as.Date(match_date)
    d1 <- live_wc_sched[[k1]]; d1 <- if (!is.null(d1)) d1[d1 < md] else as.Date(character())
    d2 <- live_wc_sched[[k2]]; d2 <- if (!is.null(d2)) d2[d2 < md] else as.Date(character())
    b2b1 <- as.integer(length(d1) > 0L && as.numeric(md - max(d1)) <= 1)
    b2b2 <- as.integer(length(d2) > 0L && as.numeric(md - max(d2)) <= 1)
    pd1 <- min(length(d1), 5L); pd2 <- min(length(d2), 5L)
    if (b2b1 != b2b2 || pd1 != pd2) {
      p_raw <- adjust_darts_schedule_context(p_raw, b2b2_diff = b2b1 - b2b2, prior_tourn_days_diff = pd1 - pd2)
    }
  }
  p_raw
}

# Helper: Memoized Exact DP Leg-Distribution NB-GH Total 180s Over probability for any pair/line
t180_cache <- new.env(parent = emptyenv())
calc_pair_total_180s_over <- function(k1, k2, line_val, first_to_sets = 3L, first_to_legs = 3L) {
  ckey <- paste(min(k1, k2), max(k1, k2), first_to_sets, first_to_legs, sep = "|")
  lkey <- sprintf("%.1f", as.numeric(line_val))
  if (exists(ckey, envir = t180_cache, inherits = FALSE)) {
    pv <- get(ckey, envir = t180_cache, inherits = FALSE)
    if (lkey %in% names(pv)) return(unname(pv[lkey]))
  }

  r1 <- rat_df[rat_df$player_key == k1, , drop = FALSE]
  r2 <- rat_df[rat_df$player_key == k2, , drop = FALSE]
  avg1 <- if (nrow(r1) > 0L && is.finite(r1$avg_skill[1])) r1$avg_skill[1] else 83.0
  avg2 <- if (nrow(r2) > 0L && is.finite(r2$avg_skill[1])) r2$avg_skill[1] else 83.0
  bt1  <- if (nrow(r1) > 0L && is.finite(r1$bt_theta[1])) r1$bt_theta[1] else -0.35
  bt2  <- if (nrow(r2) > 0L && is.finite(r2$bt_theta[1])) r2$bt_theta[1] else -0.35
  stg1 <- if (nrow(r1) > 0L && is.finite(r1$stage_delta[1])) r1$stage_delta[1] else 0.0
  stg2 <- if (nrow(r2) > 0L && is.finite(r2$stage_delta[1])) r2$stage_delta[1] else 0.0
  cva1 <- if (nrow(r1) > 0L && is.finite(r1$finishing_cva[1])) r1$finishing_cva[1] else 0.0
  cva2 <- if (nrow(r2) > 0L && is.finite(r2$finishing_cva[1])) r2$finishing_cva[1] else 0.0
  maj1 <- if (nrow(r1) > 0L && is.finite(r1$major_exp[1])) r1$major_exp[1] else 0.0
  maj2 <- if (nrow(r2) > 0L && is.finite(r2$major_exp[1])) r2$major_exp[1] else 0.0
  vol1 <- if (nrow(r1) > 0L && "vol_sd_3da" %in% names(r1) && is.finite(r1$vol_sd_3da[1])) r1$vol_sd_3da[1] else 5.8
  vol2 <- if (nrow(r2) > 0L && "vol_sd_3da" %in% names(r2) && is.finite(r2$vol_sd_3da[1])) r2$vol_sd_3da[1] else 5.8

  lp <- predict_leg_probs(avg1, avg2, bt1, bt2, cva1, cva2, stg1, stg2, maj1, maj2, model = leg_mod)

  get_r180_leg <- function(pk, avg_fallback) {
    if (!is.null(pbp_180_lut)) {
      h <- pbp_180_lut[pbp_180_lut$player_key == pk, , drop = FALSE]
      if (nrow(h) >= 1L && is.finite(h$rate_180_per_leg[1])) return(h$rate_180_per_leg[1])
    }
    pr_a <- if (!is.null(pbp_180_lut)) (attr(pbp_180_lut, "pr_a") %||% -7.97) else -7.97
    pr_b <- if (!is.null(pbp_180_lut)) (attr(pbp_180_lut, "pr_b") %||% 0.071) else 0.071
    pmin(0.60, pmax(0.03, exp(pr_a + pr_b * avg_fallback)))
  }

  rate1 <- get_r180_leg(k1, avg1)
  rate2 <- get_r180_leg(k2, avg2)
  grid_lines <- sort(unique(c(seq(0.5, 24.5, by = 1.0), as.numeric(line_val))))
  pred <- predict_total_180s_dp_nb_gh(
    rate1_per_leg = rate1,
    rate2_per_leg = rate2,
    eta_skill = lp$eta_skill,
    b0 = leg_mod$b0 %||% 0.51,
    first_to = first_to_sets,
    is_sets = TRUE,
    first_to_legs = first_to_legs,
    double_in = FALSE,
    match_form_sd = leg_mod$match_form_sd_sets %||% 0.35,
    vol_mult = sqrt(0.5 * (vol1^2 + vol2^2)) / 5.8,
    lines = grid_lines
  )
  assign(ckey, pred$p_over, envir = t180_cache)
  unname(pred$p_over[lkey])
}

# Build R1 lookup by player pair
r1_pair_lut <- match_df |>
  mutate(k_lo = pmin(p1_key, p2_key), k_hi = pmax(p1_key, p2_key), pair_key = paste(k_lo, k_hi, sep = " || ")) |>
  left_join(props_df |> select(
    r1_match, p_p1_minus_15_sets, p_p2_plus_15_sets, p_most_180_1, p_most_180_2, p_most_180_tie,
    p_over_35_sets, p_decider_set, p_170_checkout, p_nine_darter,
    any_of(c(
      "exp_180_total", "p1_180_rate_per_leg", "p2_180_rate_per_leg",
      "p_tot_180_o35", "p_tot_180_o45", "p_tot_180_o55", "p_tot_180_o65",
      "p_tot_180_o75", "p_tot_180_o85", "p_tot_180_o95", "p_tot_180_o105", "p_tot_180_o115"
    ))
  ), by = "r1_match")

# Helper to parse event "A v B"
parse_ev <- function(ev_str) {
  parts <- strsplit(ev_str, "\\s+v\\s+", perl = TRUE)[[1]]
  if (length(parts) < 2L) return(c(NA_character_, NA_character_))
  c(make_player_key(normalize_player_name(parts[1])), make_player_key(normalize_player_name(parts[2])))
}

priced_rows <- vector("list", nrow(bf_book))

for (i in seq_len(nrow(bf_book))) {
  row <- bf_book[i, ]
  mt  <- toupper(coalesce(row$market_type, ""))
  mn  <- tolower(coalesce(row$market, ""))
  sel <- row$selection
  sel_key <- make_player_key(normalize_player_name(sel))

  category <- "Other / Specials"
  mod_p    <- NA_real_
  qtr      <- ""
  itg_rat  <- NA_real_
  n_m      <- NA_integer_
  opp_n_m  <- NA_integer_
  unseen   <- FALSE
  opp_unseen <- FALSE
  in_draw  <- TRUE
  extra_note <- ""

  # --- CASE 1: OUTRIGHT WINNER ---
  if (mt == "OUTRIGHT_WINNER" || mn == "winner") {
    category <- "Futures"
    hit <- sim_lut[sim_lut$player_key == sel_key, , drop = FALSE]
    if (nrow(hit) >= 1L) {
      mod_p   <- hit$p_Winner[1]
      qtr     <- hit$quarter[1]
      itg_rat <- hit$itg_rating[1]
      n_m     <- hit$n_matches[1]
      unseen  <- isTRUE(hit$is_unseen[1])
    } else {
      in_draw <- FALSE
      mod_p   <- NA_real_
    }

  # --- CASE 2: TO REACH FINAL / QUARTER WINNER / QF / L16 / 9-DARTER ---
  } else if (mt == "TO_REACH_FINAL" || (grepl("reach.*final|finalist", mn) && !grepl("name the", mn))) {
    category <- "Futures"
    hit <- sim_lut[sim_lut$player_key == sel_key, , drop = FALSE]
    if (nrow(hit) >= 1L) {
      mod_p <- hit$p_Final[1]; qtr <- hit$quarter[1]; itg_rat <- hit$itg_rating[1]
      n_m <- hit$n_matches[1]; unseen <- isTRUE(hit$is_unseen[1])
    } else in_draw <- FALSE

  } else if (mt %in% c("1ST_QUARTER", "2ND_QUARTER", "3RD_QUARTER", "4TH_QUARTER") ||
             grepl("(quarter\\s*[1-4]|[1-4](st|nd|rd|th)\\s*quarter|win.*quarter)", mn)) {
    category <- "Futures"
    hit <- sim_lut[sim_lut$player_key == sel_key, , drop = FALSE]
    if (nrow(hit) >= 1L) {
      mod_p <- hit$p_SF[1]; qtr <- hit$quarter[1]; itg_rat <- hit$itg_rating[1]
      n_m <- hit$n_matches[1]; unseen <- isTRUE(hit$is_unseen[1])
    } else in_draw <- FALSE

  } else if (mt == "9_DARTER" || grepl("9\\s*darter|nine\\s*darter", mn)) {
    category <- "Specials"
    sl <- tolower(trimws(sel))
    if (sl == "yes") {
      mod_p <- p_9d_tourn_dyn
    } else if (sl == "no") {
      mod_p <- 1.0 - p_9d_tourn_dyn
    }

  } else if (grepl("winning quarter", mn)) {
    category <- "Specials"
    qm <- regmatches(sel, regexpr("[1-4]", sel))
    if (length(qm) == 1L && nzchar(qm)) {
      qlabel <- paste0("Q", qm)
      mod_p <- qtr_probs$p_win_qtr[qtr_probs$quarter == qlabel][1]
      qtr <- qlabel
    }

  } else if (grepl("winning half", mn)) {
    category <- "Specials"
    if (grepl("top|1st|first", sel, ignore.case = TRUE)) {
      mod_p <- half_probs$p_win_half[1]; qtr <- "Q1-Q2"
    } else if (grepl("bottom|2nd|second", sel, ignore.case = TRUE)) {
      mod_p <- half_probs$p_win_half[2]; qtr <- "Q3-Q4"
    }

  # --- CASE 3: MATCH ODDS ---
  } else if (mt == "MATCH_ODDS" || mn == "match odds") {
    category <- "Match Odds"
    ev_keys <- parse_ev(row$event)
    if (!anyNA(ev_keys)) {
      pk <- paste(min(ev_keys), max(ev_keys), sep = " || ")
      mhit <- r1_pair_lut[r1_pair_lut$pair_key == pk, , drop = FALSE]
      if (nrow(mhit) >= 1L) {
        qtr <- mhit$quarter[1]
        if (sel_key == mhit$p1_key[1]) {
          mod_p <- mhit$p1_win_exact[1]
        } else if (sel_key == mhit$p2_key[1]) {
          mod_p <- 1 - mhit$p1_win_exact[1]
        }
      } else {
        # Dynamic R2+ match pricing (incorporating live momentum + schedule context)!
        other_key <- if (sel_key == ev_keys[1]) ev_keys[2] else ev_keys[1]
        m_dt <- if (!is.null(row$start_posix) && !is.na(row$start_posix)) as.Date(row$start_posix, tz = "UTC") else Sys.Date()
        mod_p <- calc_pair_win_prob(sel_key, other_key, first_to_sets = 4L, match_date = m_dt)
        extra_note <- if (length(live_wc_sched) > 0L) "R2+ Live Momentum" else "R2+ Dynamic"
      }
    }
    hit <- sim_lut[sim_lut$player_key == sel_key, , drop = FALSE]
    if (nrow(hit) >= 1L) {
      itg_rat <- hit$itg_rating[1]; n_m <- hit$n_matches[1]; unseen <- isTRUE(hit$is_unseen[1])
      if (!nzchar(qtr)) qtr <- hit$quarter[1]
    }
    if (!anyNA(ev_keys)) {
      opp_k <- if (sel_key == ev_keys[1]) ev_keys[2] else ev_keys[1]
      ohit <- sim_lut[sim_lut$player_key == opp_k, , drop = FALSE]
      if (nrow(ohit) >= 1L) {
        opp_n_m <- ohit$n_matches[1]; opp_unseen <- isTRUE(ohit$is_unseen[1])
      }
    }

  # --- CASE 4: MOST 180S (3-WAY, v7.1 Coupled NB-GH) ---
  } else if ((mt == "MOST_180S" || grepl("^most 180", mn)) && !grepl("checkout|win match| and ", mn)) {
    category <- "Match Props"
    ev_keys <- parse_ev(row$event)
    if (!anyNA(ev_keys)) {
      pk <- paste(min(ev_keys), max(ev_keys), sep = " || ")
      mhit <- r1_pair_lut[r1_pair_lut$pair_key == pk, , drop = FALSE]
      if (nrow(mhit) >= 1L) {
        qtr <- mhit$quarter[1]
        if (grepl("tie|draw", sel, ignore.case = TRUE)) {
          mod_p <- mhit$p_most_180_tie[1]
        } else if (sel_key == mhit$p1_key[1]) {
          mod_p <- mhit$p_most_180_1[1]
        } else if (sel_key == mhit$p2_key[1]) {
          mod_p <- mhit$p_most_180_2[1]
        }
      } else {
        # Dynamic R2+ Most-180s pricing via v7.1 predict_most_180s_coupled()
        r1 <- rat_df[rat_df$player_key == ev_keys[1], , drop = FALSE]
        r2 <- rat_df[rat_df$player_key == ev_keys[2], , drop = FALSE]
        avg1_m <- if (nrow(r1) > 0L && is.finite(r1$avg_skill[1])) r1$avg_skill[1] else 83.0
        avg2_m <- if (nrow(r2) > 0L && is.finite(r2$avg_skill[1])) r2$avg_skill[1] else 83.0
        r180_1 <- if (nrow(r1) > 0L && is.finite(r1$rate_180[1])) r1$rate_180[1] else pmin(0.14, pmax(0.005, 0.045 + 0.0035 * (avg1_m - 88)))
        r180_2 <- if (nrow(r2) > 0L && is.finite(r2$rate_180[1])) r2$rate_180[1] else pmin(0.14, pmax(0.005, 0.045 + 0.0035 * (avg2_m - 88)))
        # Approximate 4.5 scoring visits per leg in 501 set play, using default wc_sets_mult = 0.72
        m_dt <- if (!is.null(row$start_posix) && !is.na(row$start_posix)) as.Date(row$start_posix, tz = "UTC") else Sys.Date()
        p1_dyn <- calc_pair_win_prob(ev_keys[1], ev_keys[2], first_to_sets = 4L, match_date = m_dt)
        eta_dyn <- stats::qlogis(pmin(0.999, pmax(0.001, p1_dyn))) * 0.25
        c180_dyn <- predict_most_180s_coupled(
          rate1_per_leg = max(0.02, r180_1 * 4.5),
          rate2_per_leg = max(0.02, r180_2 * 4.5),
          eta_skill = eta_dyn, b0 = leg_mod$b0,
          first_to = 4L, is_sets = TRUE, double_in = FALSE,
          match_form_sd = leg_mod$match_form_sd_sets %||% 0.35
        )
        if (grepl("tie|draw", sel, ignore.case = TRUE)) {
          mod_p <- unname(c180_dyn["p_most_180_tie"])
        } else if (sel_key == ev_keys[1]) {
          mod_p <- unname(c180_dyn["p_most_180_1"])
        } else if (sel_key == ev_keys[2]) {
          mod_p <- unname(c180_dyn["p_most_180_2"])
        }
        extra_note <- "R2+ Coupled 180s"
      }
    }

  # --- CASE 5: SET HANDICAP ---
  } else if (mt == "HANDICAP" || grepl("handicap", mn)) {
    category <- "Match Props"
    ev_keys <- parse_ev(row$event)
    if (!anyNA(ev_keys) && !is.na(row$handicap) && row$handicap != 0) {
      pk <- paste(min(ev_keys), max(ev_keys), sep = " || ")
      mhit <- r1_pair_lut[r1_pair_lut$pair_key == pk, , drop = FALSE]
      if (nrow(mhit) >= 1L) {
        qtr <- mhit$quarter[1]
        if (sel_key == mhit$p1_key[1] && row$handicap == -1.5) {
          mod_p <- mhit$p_p1_minus_15_sets[1]
        } else if (sel_key == mhit$p2_key[1] && row$handicap == 1.5) {
          mod_p <- mhit$p_p2_plus_15_sets[1]
        } else {
          # Exact GH set-play scorelines for any other handicap line (e.g. +1.5 P1, -2.5/+2.5)
          other_key <- if (sel_key == ev_keys[1]) ev_keys[2] else ev_keys[1]
          r1 <- rat_df[rat_df$player_key == sel_key, , drop = FALSE]
          r2 <- rat_df[rat_df$player_key == other_key, , drop = FALSE]
          eta <- eta_sc * (
            leg_mod$b_avg * ((if (nrow(r1)) r1$avg_skill[1] else 83) - (if (nrow(r2)) r2$avg_skill[1] else 83)) +
              leg_mod$b_bt * ((if (nrow(r1)) r1$bt_theta[1] else -0.35) - (if (nrow(r2)) r2$bt_theta[1] else -0.35)) +
              b_stg * ((if (nrow(r1)) r1$stage_delta[1] else 0) - (if (nrow(r2)) r2$stage_delta[1] else 0)) +
              b_cva * ((if (nrow(r1)) r1$finishing_cva[1] else 0) - (if (nrow(r2)) r2$finishing_cva[1] else 0)) +
              b_maj * ((if (nrow(r1)) r1$major_exp[1] else 0) - (if (nrow(r2)) r2$major_exp[1] else 0))
          )
          fsd <- sqrt(leg_mod$match_form_sd_sets^2 + (ep_sc * eta_per_3da)^2 *
                        ((if (nrow(r1)) r1$rating_sd[1] else 4.5)^2 + (if (nrow(r2)) r2$rating_sd[1] else 4.5)^2))
          sc_p <- prob_set_scorelines_integrated(
            eta_skill = eta, b0 = leg_mod$b0, match_form_sd = fsd,
            first_to_sets = 3L, first_to_legs = 3L, tiebreak_deciding_set = FALSE
          )
          sc_parts <- strsplit(names(sc_p), "-", fixed = TRUE)
          sc_margin <- vapply(sc_parts, function(x) as.integer(x[1]) - as.integer(x[2]), integer(1))
          mod_p <- sum(sc_p[(sc_margin + row$handicap) > 0])
        }
      }
    }

  # --- CASE 6: CORRECT SCORE (Exact Set Scorelines e.g. "Player A 3-1") ---
  } else if (mt == "CORRECT_SCORE" || grepl("correct score", mn)) {
    category <- "Match Props"
    ev_keys <- parse_ev(row$event)
    if (!anyNA(ev_keys) && grepl("\\d+\\s*[-:]\\s*\\d+\\s*$", sel)) {
      w_sc <- suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\1", sel)))
      l_sc <- suppressWarnings(as.integer(sub("^.*?(\\d+)\\s*[-:]\\s*(\\d+)\\s*$", "\\2", sel)))
      w_key <- make_player_key(normalize_player_name(trimws(sub("\\s*\\d+\\s*[-:]\\s*\\d+\\s*$", "", sel))))
      if (!is.na(w_sc) && !is.na(l_sc) && (w_key == ev_keys[1] || w_key == ev_keys[2])) {
        ft_s <- max(w_sc, l_sc)
        s1_t <- if (w_key == ev_keys[1]) w_sc else l_sc
        s2_t <- if (w_key == ev_keys[1]) l_sc else w_sc
        r1 <- rat_df[rat_df$player_key == ev_keys[1], , drop = FALSE]
        r2 <- rat_df[rat_df$player_key == ev_keys[2], , drop = FALSE]
        eta <- eta_sc * (
          leg_mod$b_avg * ((if (nrow(r1)) r1$avg_skill[1] else 83) - (if (nrow(r2)) r2$avg_skill[1] else 83)) +
            leg_mod$b_bt * ((if (nrow(r1)) r1$bt_theta[1] else -0.35) - (if (nrow(r2)) r2$bt_theta[1] else -0.35)) +
            b_stg * ((if (nrow(r1)) r1$stage_delta[1] else 0) - (if (nrow(r2)) r2$stage_delta[1] else 0)) +
            b_cva * ((if (nrow(r1)) r1$finishing_cva[1] else 0) - (if (nrow(r2)) r2$finishing_cva[1] else 0)) +
            b_maj * ((if (nrow(r1)) r1$major_exp[1] else 0) - (if (nrow(r2)) r2$major_exp[1] else 0))
        )
        msd_sets <- leg_mod$match_form_sd_sets * (3 / max(3, ft_s))^0.175
        fsd <- sqrt(msd_sets^2 + (ep_sc * eta_per_3da)^2 *
                      ((if (nrow(r1)) r1$rating_sd[1] else 4.5)^2 + (if (nrow(r2)) r2$rating_sd[1] else 4.5)^2))
        sc_p <- prob_set_scorelines_integrated(
          eta_skill = eta, b0 = leg_mod$b0, match_form_sd = fsd,
          first_to_sets = ft_s, first_to_legs = 3L,
          tiebreak_deciding_set = (ft_s >= 4L)
        )
        mod_p <- unname(sc_p[paste0(s1_t, "-", s2_t)])
        h1 <- sim_lut[sim_lut$player_key == ev_keys[1], , drop = FALSE]
        h2 <- sim_lut[sim_lut$player_key == ev_keys[2], , drop = FALSE]
        if (nrow(h1) >= 1L) { qtr <- h1$quarter[1]; n_m <- h1$n_matches[1]; unseen <- isTRUE(h1$is_unseen[1]) }
        if (nrow(h2) >= 1L) { opp_n_m <- h2$n_matches[1]; opp_unseen <- isTRUE(h2$is_unseen[1]) }
      }
    }

  # --- CASE 7: TOTAL 180S OVER/UNDER (COMBINED_TOTAL, Exact DP NB-GH v29) ---
  } else if ((mt == "COMBINED_TOTAL" || (grepl("^total 180", mn) && !grepl("^EVE_", mt))) &&
             !grepl("player|first|set|leg|170|checkout|win match", mn)) {
    category <- "Match Props"
    ev_keys <- parse_ev(row$event)
    is_over <- grepl("^over\\b", sel, ignore.case = TRUE)
    is_under <- grepl("^under\\b", sel, ignore.case = TRUE)
    line_val <- if (!is.na(row$handicap) && row$handicap > 0) {
      as.numeric(row$handicap)
    } else {
      m_num <- regmatches(sel, regexpr("\\d+(?:\\.\\d+)?", sel, perl = TRUE))
      if (length(m_num) == 1L && nzchar(m_num)) suppressWarnings(as.numeric(m_num)) else NA_real_
    }
    if (!anyNA(ev_keys) && is.finite(line_val) && (is_over || is_under)) {
      pk <- paste(min(ev_keys), max(ev_keys), sep = " || ")
      mhit <- r1_pair_lut[r1_pair_lut$pair_key == pk, , drop = FALSE]
      col_key <- paste0("p_tot_180_o", gsub("\\.", "", sprintf("%.1f", line_val)))
      p_over_val <- NA_real_
      if (nrow(mhit) >= 1L) {
        qtr <- mhit$quarter[1]
        if (col_key %in% names(mhit) && is.finite(mhit[[col_key]][1])) {
          p_over_val <- as.numeric(mhit[[col_key]][1])
        } else {
          p_over_val <- calc_pair_total_180s_over(ev_keys[1], ev_keys[2], line_val, first_to_sets = 3L)
        }
        extra_note <- "DP NB-GH v29"
      } else {
        p_over_val <- calc_pair_total_180s_over(ev_keys[1], ev_keys[2], line_val, first_to_sets = 4L)
        extra_note <- "R2+ DP NB-GH v29"
      }
      if (is.finite(p_over_val)) {
        mod_p <- if (is_over) p_over_val else (1.0 - p_over_val)
      }
      h1 <- sim_lut[sim_lut$player_key == ev_keys[1], , drop = FALSE]
      h2 <- sim_lut[sim_lut$player_key == ev_keys[2], , drop = FALSE]
      if (nrow(h1) >= 1L) {
        if (!nzchar(qtr)) qtr <- h1$quarter[1]
        n_m <- h1$n_matches[1]; unseen <- isTRUE(h1$is_unseen[1])
      }
      if (nrow(h2) >= 1L) { opp_n_m <- h2$n_matches[1]; opp_unseen <- isTRUE(h2$is_unseen[1]) }
    }
  }

  # Compute default 2% commission Exchange Back & Lay metrics
  comm <- 0.02
  bp <- row$back_price; lp <- row$lay_price
  mod_fair <- if (!is.na(mod_p) && mod_p > 1e-6) round(1 / mod_p, 2) else NA_real_

  back_edge <- if (!is.na(mod_p) && !is.na(bp) && bp > 1.01) 100 * (mod_p - 1 / bp) else NA_real_
  back_ev   <- if (!is.na(mod_p) && !is.na(bp) && bp > 1.01) 100 * (mod_p * (bp - 1) * (1 - comm) - (1 - mod_p)) else NA_real_
  back_kf   <- if (!is.na(mod_p) && !is.na(bp) && bp > 1.01) max(0, (mod_p * ((bp - 1) * (1 - comm) + 1) - 1) / ((bp - 1) * (1 - comm))) else 0

  lay_edge  <- if (!is.na(mod_p) && !is.na(lp) && lp > 1.01 && lp <= 100) 100 * (1 / lp - mod_p) else NA_real_
  lay_ev    <- if (!is.na(mod_p) && !is.na(lp) && lp > 1.01 && lp <= 100) 100 * (((1 - mod_p) * (1 - comm) - mod_p * (lp - 1)) / (lp - 1)) else NA_real_
  lay_kf    <- if (!is.na(mod_p) && !is.na(lp) && lp > 1.01 && lp <= 100) max(0, ((1 - mod_p) * (1 - comm) - mod_p * (lp - 1)) / (1 - comm)) else 0

  best_side <- "PASS"
  best_edge <- NA_real_
  best_ev   <- NA_real_
  best_kf   <- 0
  action_odds <- NA_real_
  action_size <- 0

  if (is.na(mod_p)) {
    best_side <- "INFO"
  } else {
    bev <- if (is.na(back_ev)) -999 else back_ev
    lev <- if (is.na(lay_ev))  -999 else lay_ev
    if (bev > 0 && bev >= lev) {
      best_side <- "BACK"; best_edge <- back_edge; best_ev <- back_ev; best_kf <- back_kf
      action_odds <- bp; action_size <- row$back_size
    } else if (lev > 0 && lev > bev) {
      best_side <- "LAY"; best_edge <- lay_edge; best_ev <- lay_ev; best_kf <- lay_kf
      action_odds <- lp; action_size <- row$lay_size
    } else {
      # Show whichever edge is closer to 0 so PASS rows still sort informatively
      be <- if (is.na(back_edge)) -999 else back_edge
      le <- if (is.na(lay_edge))  -999 else lay_edge
      if (be >= le && be > -900) {
        best_edge <- back_edge; best_ev <- back_ev; action_odds <- bp; action_size <- row$back_size
      } else if (le > -900) {
        best_edge <- lay_edge; best_ev <- lay_ev; action_odds <- lp; action_size <- row$lay_size
      }
    }
  }

  # Risk & liquidity flags (include opponent sample quality on Match Odds!)
  match_unseen <- unseen || opp_unseen
  min_n_match  <- suppressWarnings(min(c(n_m, opp_n_m), na.rm = TRUE))
  if (!is.finite(min_n_match)) min_n_match <- NA_integer_
  match_sparse <- !is.na(min_n_match) && min_n_match < 15L && !match_unseen

  fl <- character()
  if (!in_draw) fl <- c(fl, "NOT_IN_DRAW")
  if (unseen)     fl <- c(fl, "UNSEEN")
  if (opp_unseen) fl <- c(fl, "OPP_UNSEEN")
  if (!is.na(n_m) && n_m < 15L && !unseen) fl <- c(fl, "SPARSE")
  if (!is.na(opp_n_m) && opp_n_m < 15L && !opp_unseen) fl <- c(fl, "OPP_SPARSE")
  if (!is.na(action_size) && action_size < 20) fl <- c(fl, "THIN_BOOK")
  if (!is.na(action_odds) && action_odds > 8.0) fl <- c(fl, "LONGSHOT")
  if (!is.na(bp) && !is.na(lp) && bp > 1.01 && lp > 1.01 && ((1 / bp - 1 / lp) > 0.08)) fl <- c(fl, "WIDE_SPREAD")
  if (nzchar(extra_note)) fl <- c(fl, extra_note)

  # Market-Aware Bayesian Edge Shrinkage (shrinks model toward Betfair fair prob proportional to epistemic rating_sd)
  sd_self <- NA_real_; sd_opp <- NA_real_
  h_sd <- sim_lut[sim_lut$player_key == sel_key, , drop = FALSE]
  if (nrow(h_sd) >= 1L) sd_self <- h_sd$rating_sd[1]
  if (category %in% c("Match Odds", "Match Props") && !is.na(row$event) && grepl("\\s+v\\s+", row$event)) {
    ek_sd <- parse_ev(row$event)
    if (!anyNA(ek_sd)) {
      ok_sd <- if (sel_key == ek_sd[1]) ek_sd[2] else ek_sd[1]
      oh_sd <- sim_lut[sim_lut$player_key == ok_sd, , drop = FALSE]
      if (nrow(oh_sd) >= 1L) sd_opp <- oh_sd$rating_sd[1]
    }
  }
  comb_sd <- if (!is.na(sd_self) && !is.na(sd_opp)) sqrt(sd_self^2 + sd_opp^2) else coalesce(sd_self, 2.5)
  w_mod <- if (match_unseen) 0.10 else max(0.15, min(0.70, 1 / (1 + (comb_sd / 2.2)^2)))
  bf_fp <- row$bf_fair_p
  shrunk_p <- if (!is.na(mod_p) && !is.na(bf_fp) && mod_p > 1e-5 && mod_p < 1 - 1e-5 && bf_fp > 1e-5 && bf_fp < 1 - 1e-5) {
    stats::plogis(w_mod * stats::qlogis(mod_p) + (1 - w_mod) * stats::qlogis(bf_fp))
  } else {
    mod_p
  }
  shrunk_edge <- if (!is.na(shrunk_p) && !is.na(action_odds) && action_odds > 1.01) {
    if (best_side == "LAY") 100 * (1 / action_odds - shrunk_p) else 100 * (shrunk_p - 1 / action_odds)
  } else {
    NA_real_
  }

  priced_rows[[i]] <- tibble::tibble(
    category      = category,
    market        = row$market,
    market_type   = row$market_type,
    market_id     = row$market_id,
    event         = row$event,
    selection     = if (!is.na(row$handicap) && row$handicap != 0) {
      if (mt == "COMBINED_TOTAL" || grepl("^total 180", mn)) sprintf("%s %.1f", sel, row$handicap) else sprintf("%s (%+.1f)", sel, row$handicap)
    } else sel,
    start_local   = as.character(row$start_local),
    quarter       = as.character(qtr),
    itg_rating    = round(itg_rat, 1),
    n_matches     = n_m,
    min_n_match   = as.integer(min_n_match),
    is_unseen     = match_unseen,
    is_sparse     = match_sparse,
    in_draw       = in_draw,
    model_prob    = round(mod_p, 5),
    model_fair_odds = mod_fair,
    back_price    = bp,
    back_size     = row$back_size,
    back_depth3   = row$back_depth3,
    lay_price     = lp,
    lay_size      = row$lay_size,
    lay_depth3    = row$lay_depth3,
    bf_fair_p     = round(row$bf_fair_p, 5),
    total_matched = round(row$total_matched, 0),
    best_side     = best_side,
    action_odds   = action_odds,
    action_size   = action_size,
    edge_pp       = round(best_edge, 2),
    ev_pct        = round(best_ev, 2),
    kelly_full    = round(best_kf, 5),
    qkelly_1k     = round(min(0.05, 0.25 * best_kf) * 1000, 2),
    flags         = paste(fl, collapse = ", "),
    shrunk_prob   = round(shrunk_p, 5),
    shrunk_edge_pp = round(shrunk_edge, 2),
    w_mod         = round(w_mod, 2)
  )
}

live_board <- bind_rows(priced_rows) |>
  # Keep all Match Odds / Props / Specials + all 128 in-draw Outright runners (drop non-draw dead outright runners cleanly)
  filter(in_draw | category != "Futures") |>
  arrange(
    desc(best_side %in% c("BACK", "LAY") & coalesce(edge_pp, -99) >= 3.0 & !is_unseen),
    desc(coalesce(edge_pp, -999)),
    desc(coalesce(ev_pct, -999))
  )

cli_alert_success("Priced {nrow(live_board)} live Betfair runners (in-draw): {sum(live_board$best_side == 'BACK')} BACK, {sum(live_board$best_side == 'LAY')} LAY, {sum(live_board$best_side == 'PASS')} PASS")

# Append timestamped priced Betfair WC 2027 snapshot (only on live fetch)
if (live_bf_ok) {
  bf_snap_now <- live_board |>
    transmute(
      snapshot_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      category, market, market_id, market_type, event, selection,
      model_prob = round(model_prob, 5),
      model_fair_odds = round(model_fair_odds, 3),
      back_price, back_size, lay_price, lay_size, bf_fair_p = round(bf_fair_p, 5),
      total_matched, best_side, edge_pp, ev_pct
    )
  if (file.exists(bf_snap_fp)) {
    old_s <- tibble::as_tibble(read_parquet(bf_snap_fp))
    tmp_s <- paste0(bf_snap_fp, ".tmp")
    write_parquet(bind_rows(old_s, bf_snap_now), tmp_s)
    rm(old_s); gc()
    file.rename(tmp_s, bf_snap_fp)
  } else {
    write_parquet(bf_snap_now, bf_snap_fp)
  }
  cli_alert_success("Archived {nrow(bf_snap_now)} priced WC 2027 Betfair snapshots -> {bf_snap_fp}")
}

# ------------------------------------------------------------------------------
# 5. Build Model v6 Fair Price Cards (R1 Props, Futures & Tournament Specials)
# ------------------------------------------------------------------------------
cli_h1("Building Model v6 Fair Price Cards (R1 Props, Futures & Tournament Specials)")

# Attach live Betfair Match Odds to R1 Props Card
bf_mo_live <- live_board |>
  filter(category == "Match Odds") |>
  mutate(sel_key = make_player_key(normalize_player_name(selection))) |>
  distinct(sel_key, .keep_all = TRUE)

r1_card <- match_df |>
  left_join(props_df |> select(
    r1_match, top_scoreline, top_scoreline_prob, exp_sets,
    p_p1_minus_15_sets, p_p2_plus_15_sets, p_over_35_sets, p_decider_set,
    exp_180_p1, exp_180_p2, exp_180_total,
    p_most_180_1, p_most_180_2, p_most_180_tie,
    any_of(c("p_tot_180_o45", "p_tot_180_o55", "p_tot_180_o65",
             "p_tot_180_o75", "p_tot_180_o85", "p_tot_180_o95", "p_hco_o1205")),
    p_170_checkout, p_nine_darter
  ), by = "r1_match") |>
  left_join(bf_mo_live |> select(p1_key = sel_key, P1_BF_Back = back_price, P1_BF_Lay = lay_price, Matched_AUD = total_matched, Start_Local = start_local), by = "p1_key") |>
  left_join(bf_mo_live |> select(p2_key = sel_key, P2_BF_Back = back_price, P2_BF_Lay = lay_price), by = "p2_key") |>
  mutate(
    e1 = if_else(!is.na(P1_BF_Back) & P1_BF_Back > 1.01, 100 * (p1_win_exact - 1 / P1_BF_Back), NA_real_),
    e2 = if_else(!is.na(P2_BF_Back) & P2_BF_Back > 1.01, 100 * ((1 - p1_win_exact) - 1 / P2_BF_Back), NA_real_),
    Best_MO_Edge_pp = round(pmax(coalesce(e1, -99), coalesce(e2, -99)), 2),
    Best_MO_Edge_pp = if_else(Best_MO_Edge_pp < -90, NA_real_, Best_MO_Edge_pp),
    .o45 = if ("p_tot_180_o45" %in% names(props_df)) p_tot_180_o45 else NA_real_,
    .o55 = if ("p_tot_180_o55" %in% names(props_df)) p_tot_180_o55 else NA_real_,
    .o65 = if ("p_tot_180_o65" %in% names(props_df)) p_tot_180_o65 else NA_real_,
    .o75 = if ("p_tot_180_o75" %in% names(props_df)) p_tot_180_o75 else NA_real_,
    .o85 = if ("p_tot_180_o85" %in% names(props_df)) p_tot_180_o85 else NA_real_,
    .o95 = if ("p_tot_180_o95" %in% names(props_df)) p_tot_180_o95 else NA_real_,
    .hco = if ("p_hco_o1205" %in% names(props_df)) p_hco_o1205 else NA_real_
  ) |>
  transmute(
    R1_Match = r1_match,
    Quarter = quarter,
    Start_Local = coalesce(Start_Local, ""),
    Player_1 = p1_name,
    P1_Rating = round(p1_rating, 1),
    Player_2 = p2_name,
    P2_Rating = round(p2_rating, 1),
    P1_Mod_Prob = round(p1_win_exact, 4),
    P1_Fair = round(p1_fair_odds, 2),
    P2_Fair = round(p2_fair_odds, 2),
    P1_BF_Back = P1_BF_Back,
    P2_BF_Back = P2_BF_Back,
    Best_MO_Edge_pp = Best_MO_Edge_pp,
    P1_M15_Fair = round(1 / pmax(1e-4, p_p1_minus_15_sets), 2),
    P2_P15_Fair = round(1 / pmax(1e-4, p_p2_plus_15_sets), 2),
    Over35_Fair = round(1 / pmax(1e-4, p_over_35_sets), 2),
    Decider_Fair = round(1 / pmax(1e-4, p_decider_set), 2),
    Exp_180s = round(exp_180_total, 2),
    M180_P1_Fair = round(1 / pmax(1e-4, p_most_180_1), 2),
    M180_P2_Fair = round(1 / pmax(1e-4, p_most_180_2), 2),
    M180_Tie_Fair = round(1 / pmax(1e-4, p_most_180_tie), 2),
    Tot180_O45_Fair = if_else(!is.na(.o45), round(1 / pmax(1e-4, .o45), 2), NA_real_),
    Tot180_O55_Fair = if_else(!is.na(.o55), round(1 / pmax(1e-4, .o55), 2), NA_real_),
    Tot180_O65_Fair = if_else(!is.na(.o65), round(1 / pmax(1e-4, .o65), 2), NA_real_),
    Tot180_O75_Fair = if_else(!is.na(.o75), round(1 / pmax(1e-4, .o75), 2), NA_real_),
    Tot180_O85_Fair = if_else(!is.na(.o85), round(1 / pmax(1e-4, .o85), 2), NA_real_),
    Tot180_O95_Fair = if_else(!is.na(.o95), round(1 / pmax(1e-4, .o95), 2), NA_real_),
    HCO_O1205_Fair  = if_else(!is.na(.hco), round(1 / pmax(1e-4, .hco), 2), NA_real_),
    Top_Score = sprintf("%s (%.0f%%)", top_scoreline, 100 * top_scoreline_prob),
    CO170_Fair = round(1 / pmax(1e-4, p_170_checkout), 1),
    Title_Lev_pp = round(match_title_leverage_pp, 2)
  ) |>
  arrange(R1_Match)

# Futures Card (All 128 Players)
bf_win_live <- live_board |>
  filter(category == "Futures", market == "Winner") |>
  mutate(player_key = make_player_key(normalize_player_name(selection))) |>
  distinct(player_key, .keep_all = TRUE)

futures_card <- sim_df |>
  left_join(bf_win_live |> select(player_key, BF_Back = back_price, BF_Lay = lay_price, Edge_pp = edge_pp), by = "player_key") |>
  transmute(
    Player = player_name,
    Seed = seed,
    Quarter = quarter,
    ITG_Rating = round(itg_rating, 1),
    P_Winner = round(p_Winner, 5),
    Fair_Winner = round(odds_Winner, 1),
    BF_Back = BF_Back,
    BF_Lay = BF_Lay,
    Edge_pp = Edge_pp,
    P_Final = round(p_Final, 4),
    Fair_Final = round(odds_Final, 1),
    P_Qtr_Win = round(p_SF, 4),
    Fair_Qtr_Win = round(odds_SF, 1),
    P_QF = round(p_QF, 4),
    Fair_QF = round(odds_QF, 1),
    P_L16 = round(p_L16, 4),
    Path_Diff_QF = round(path_difficulty_qf, 1),
    Status = if_else(is_unseen, "UNSEEN", if_else(n_matches < 15L, "SPARSE", "OK"))
  ) |>
  arrange(desc(P_Winner))

# Tournament Specials Card (Winning Quarter, Winning Half, 9-Darter, 170 Checkout, Total 180s)
p_9d_r1_any <- 1 - prod(1 - pmin(0.25, coalesce(props_df$p_nine_darter, 0.002)))
lam_9d_r1   <- -sum(log(pmax(1e-6, 1 - coalesce(props_df$p_nine_darter, 0.002))))
p_9d_tourn  <- p_9d_tourn_dyn
lam_9d_rem  <- -log(pmax(1e-6, 1 - p_9d_tourn))
p_170_r1_mean <- mean(coalesce(props_df$p_170_checkout, 0.03))
exp_180_r1 <- sum(coalesce(props_df$exp_180_total, 5.5))
exp_180_tourn <- round(exp_180_r1 * 2.85) # R2-F has higher 3DA & longer formats

specials_card <- bind_rows(
  qtr_probs |> transmute(
    Market_Group = "Winning Quarter",
    Selection = paste("Quarter", sub("^Q", "", quarter), "Winner Takes Title"),
    Model_Prob = round(p_win_qtr, 4),
    Model_Fair_Odds = round(1 / pmax(1e-4, p_win_qtr), 2),
    BF_Back = NA_real_, Edge_pp = NA_real_,
    Notes = case_when(
      quarter == "Q1" ~ "Littler, Clayton, Schindler, Woodhouse",
      quarter == "Q2" ~ "Price, van Veen, Bunting, Rock",
      quarter == "Q3" ~ "van Gerwen, Noppert, Nijman, Anderson",
      TRUE ~ "Humphries, Dobey, Ross Smith, Searle"
    )
  ),
  half_probs |> transmute(
    Market_Group = "Winning Half",
    Selection = half,
    Model_Prob = round(p_win_half, 4),
    Model_Fair_Odds = round(1 / pmax(1e-4, p_win_half), 2),
    BF_Back = NA_real_, Edge_pp = NA_real_,
    Notes = if_else(half == "Top Half", "Q1 + Q2 (Littler, Price, van Veen)", "Q3 + Q4 (Humphries, MvG, Noppert)")
  ),
  tibble::tibble(
    Market_Group = c("Tournament Specials", "Tournament Specials", "Tournament Specials", "Tournament Specials"),
    Selection = c(
      "9-Darter in Tournament (Yes)",
      "9-Darter in Round 1 (Yes)",
      "Expected Round 1 Total 180s",
      "Expected Full Tournament 180s"
    ),
    Model_Prob = c(round(p_9d_tourn, 4), round(p_9d_r1_any, 4), NA_real_, NA_real_),
    Model_Fair_Odds = c(round(1 / p_9d_tourn, 2), round(1 / p_9d_r1_any, 2), round(exp_180_r1, 0), exp_180_tourn),
    BF_Back = NA_real_, Edge_pp = NA_real_,
    Notes = c(
      sprintf("Dynamic remaining-legs PBP hazard (~%.2f exp 9-darters remaining)", lam_9d_rem),
      sprintf("Across all 64 R1 matches (~%.2f exp 9-darters)", lam_9d_r1),
      sprintf("Value col = Expected Count (avg %.2f per R1 match)", exp_180_r1 / 64),
      "Value col = Projected Total 180s across 127 matches (2025/26 PDC avg ~900-960)"
    )
  )
)

# ------------------------------------------------------------------------------
# 6. Export Temp CSVs & Build Formula-Driven Excel Workbook (.xlsx)
# ------------------------------------------------------------------------------
cli_h1("Exporting multi-sheet Excel workbook (wc2027_betting_sheet.xlsx)")

updated_local <- format(Sys.time(), "%Y-%m-%d %H:%M %Z", tz = "Australia/Sydney")
meta_list <- list(
  updated_local = updated_local,
  n_bf_markets  = length(unique(bf_book$market_id)),
  n_live_rows   = nrow(live_board),
  n_back_ev     = sum(live_board$best_side == "BACK", na.rm = TRUE),
  n_lay_ev      = sum(live_board$best_side == "LAY", na.rm = TRUE),
  open_market_types = paste(sort(unique(bf_book$market)), collapse = ", ")
)

write.csv(live_board,    file.path(sheet_dir, "_tmp_live_board.csv"), row.names = FALSE, na = "")
write.csv(r1_card,       file.path(sheet_dir, "_tmp_r1_props.csv"), row.names = FALSE, na = "")
write.csv(futures_card,  file.path(sheet_dir, "_tmp_futures_card.csv"), row.names = FALSE, na = "")
write.csv(specials_card, file.path(sheet_dir, "_tmp_specials_card.csv"), row.names = FALSE, na = "")
write.csv(roi_tbl,       file.path(sheet_dir, "_tmp_past_roi.csv"), row.names = FALSE, na = "")
writeLines(toJSON(meta_list, auto_unbox = TRUE, pretty = TRUE), file.path(sheet_dir, "_tmp_meta.json"))

py_script <- file.path(pkg_root, "data-raw/10b_export_betting_sheet_xlsx.py")
py_status <- system2("python", args = c(shQuote(py_script), shQuote(sheet_dir)))
if (py_status != 0L) cli_alert_warning("Excel export returned exit code {py_status}")

# Clean up temporary CSV bridge files unless --keep-tmp (used before 10c_sync_google_sheet.py)
if (!keep_tmp) {
  unlink(file.path(sheet_dir, c("_tmp_live_board.csv", "_tmp_r1_props.csv", "_tmp_futures_card.csv",
                                "_tmp_specials_card.csv", "_tmp_past_roi.csv", "_tmp_meta.json")))
}

# ------------------------------------------------------------------------------
# 7. Build Equity Curves from Past OOS Bet Ledger & Render Interactive HTML
# ------------------------------------------------------------------------------
cli_h1("Rendering interactive HTML Betting Sheet Dashboard (wc2027_betting_sheet.html)")

build_curve <- function(df_b, max_o = Inf) {
  d <- df_b |> filter(odds <= max_o) |> arrange(match_date)
  if (nrow(d) == 0L) return(list())
  d <- d |> mutate(idx = row_number(), cum_u = round(cumsum(pnl_u), 2))
  # Downsample cleanly if >160 points so HTML stays snappy
  if (nrow(d) > 160L) {
    keep <- unique(c(1L, round(seq(1, nrow(d), length.out = 160L)), nrow(d)))
    d <- d[keep, ]
  }
  d |> transmute(i = idx, d = as.character(match_date), u = cum_u)
}

curves_obj <- list(
  MATCH_ODDS = list(
    all  = build_curve(ledger_tbl |> filter(market == "MATCH_ODDS"), Inf),
    cap8 = build_curve(ledger_tbl |> filter(market == "MATCH_ODDS"), 8.0)
  ),
  MOST_180S = list(
    all  = build_curve(ledger_tbl |> filter(market == "MOST_180S"), Inf),
    cap8 = build_curve(ledger_tbl |> filter(market == "MOST_180S"), 8.0)
  ),
  HANDICAP = list(
    all  = build_curve(ledger_tbl |> filter(market == "HANDICAP"), Inf),
    cap8 = build_curve(ledger_tbl |> filter(market == "HANDICAP"), 8.0)
  ),
  CORRECT_SCORE = list(
    all  = build_curve(ledger_tbl |> filter(market == "CORRECT_SCORE"), Inf),
    cap8 = build_curve(ledger_tbl |> filter(market == "CORRECT_SCORE"), 8.0)
  )
)

# Build Live In-Play Trading Calculator payload (128 WC players + Model v6 params)
inplay_players <- sim_df |>
  arrange(desc(itg_rating)) |>
  transmute(
    name = player_name, key = player_key, seed = seed, qtr = quarter,
    itg = round(itg_rating, 1), avg = round(avg_skill, 2), bt = round(bt_theta, 4),
    cva = round(finishing_cva, 4), stg = round(stage_delta, 2),
    maj = round(major_exp, 3), sd = round(rating_sd, 2)
  )
inplay_params <- list(
  b0 = leg_mod$b0, b_avg = leg_mod$b_avg, b_bt = leg_mod$b_bt,
  b_stage = leg_mod$b_stage, b_cva = leg_mod$b_cva, b_maj = leg_mod$b_major_exp %||% 0.010,
  eta_scale = leg_mod$eta_scale %||% 0.92,
  leg_sd = leg_mod$match_form_sd %||% 0.25,
  set_sd = leg_mod$match_form_sd_sets %||% 0.40,
  ep_sc  = leg_mod$epistemic_scale %||% 0.85
)

# Build What-If Bracket Shock Simulator payload (128 draw slots + live Betfair Winner odds)
whatif_slots <- sim_df |>
  arrange(slot) |>
  left_join(bf_win_live |> select(player_key, bf_back = back_price, bf_lay = lay_price), by = "player_key") |>
  mutate(
    base_eta = round(eta_sc * (
      leg_mod$b_avg * avg_skill + leg_mod$b_bt * bt_theta +
        b_stg * stage_delta + b_cva * finishing_cva + b_maj * major_exp
    ), 5)
  ) |>
  transmute(
    slot = as.integer(slot), r1 = as.integer(r1_match), qtr = quarter, seed = seed,
    name = player_name, key = player_key, itg = round(itg_rating, 1),
    eta = base_eta, sd = round(rating_sd, 2),
    p_win_base = round(p_Winner, 5), p_sf_base = round(p_SF, 5),
    bf_back = bf_back, bf_lay = bf_lay
  )

payload_json <- toJSON(
  list(
    meta     = meta_list,
    live     = live_board,
    roi      = roi_tbl,
    curves   = curves_obj,
    r1_card  = r1_card,
    futures  = futures_card,
    specials = specials_card,
    inplay   = list(players = inplay_players, params = inplay_params),
    whatif   = whatif_slots
  ),
  auto_unbox = TRUE, na = "null", digits = 5
)

html_template <- '<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8" />
<meta name="viewport" content="width=device-width, initial-scale=1.0" />
<title>WC 2027 Betfair Exchange Betting Sheet — Model v6</title>
<style>
  :root {
    --bg: #0b1120;
    --panel: #111827;
    --panel2: #1e293b;
    --border: #263348;
    --text: #e2e8f0;
    --muted: #94a3b8;
    --accent: #38bdf8;
    --green: #22c55e;
    --green-bg: rgba(34, 197, 94, 0.14);
    --blue: #60a5fa;
    --blue-bg: rgba(96, 165, 250, 0.15);
    --red: #f87171;
    --red-bg: rgba(248, 113, 113, 0.14);
    --amber: #fbbf24;
    --amber-bg: rgba(251, 191, 36, 0.14);
  }
  * { box-sizing: border-box; }
  body {
    margin: 0; font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Inter, Roboto, sans-serif;
    background: var(--bg); color: var(--text); font-size: 13px; line-height: 1.4;
  }
  header {
    background: linear-gradient(135deg, #0f172a 0%, #111c33 100%);
    border-bottom: 1px solid var(--border); padding: 14px 22px;
    display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 12px;
  }
  .brand h1 { margin: 0; font-size: 18px; font-weight: 700; letter-spacing: -0.01em; color: #f8fafc; }
  .brand .sub { font-size: 12px; color: var(--muted); margin-top: 2px; }
  .badge-priv {
    background: var(--amber-bg); color: var(--amber); border: 1px solid rgba(251,191,36,0.35);
    padding: 3px 9px; border-radius: 999px; font-size: 11px; font-weight: 600;
  }
  .wrap { max-width: 1620px; margin: 0 auto; padding: 16px 20px 40px; }

  /* Tabs */
  .tabs { display: flex; gap: 8px; border-bottom: 1px solid var(--border); margin-bottom: 16px; flex-wrap: wrap; }
  .tab-btn {
    background: transparent; color: var(--muted); border: none; border-bottom: 2px solid transparent;
    padding: 10px 16px; font-size: 13px; font-weight: 600; cursor: pointer; transition: all 0.15s;
  }
  .tab-btn:hover { color: #fff; }
  .tab-btn.active { color: var(--accent); border-bottom-color: var(--accent); }
  .tab-panel { display: none; }
  .tab-panel.active { display: block; }

  /* KPI Strip */
  .kpis { display: grid; grid-template-columns: repeat(auto-fit, minmax(185px, 1fr)); gap: 10px; margin-bottom: 14px; }
  .kpi {
    background: var(--panel); border: 1px solid var(--border); border-radius: 10px; padding: 11px 14px;
  }
  .kpi .lbl { font-size: 11px; color: var(--muted); text-transform: uppercase; letter-spacing: 0.04em; }
  .kpi .val { font-size: 20px; font-weight: 700; margin-top: 3px; color: #f8fafc; font-variant-numeric: tabular-nums; }
  .kpi .sub { font-size: 11px; color: var(--muted); margin-top: 2px; }
  .kpi .val.pos { color: var(--green); }

  /* Controls bar */
  .controls {
    background: var(--panel); border: 1px solid var(--border); border-radius: 10px;
    padding: 12px 14px; margin-bottom: 14px; display: flex; flex-wrap: wrap; gap: 12px; align-items: flex-end;
  }
  .ctrl { display: flex; flex-direction: column; gap: 4px; }
  .ctrl label { font-size: 11px; color: var(--muted); font-weight: 600; text-transform: uppercase; letter-spacing: 0.03em; }
  .ctrl input, .ctrl select {
    background: var(--panel2); color: #f8fafc; border: 1px solid #334155; border-radius: 6px;
    padding: 6px 9px; font-size: 13px; outline: none; min-width: 90px;
  }
  .ctrl input:focus, .ctrl select:focus { border-color: var(--accent); }
  .ctrl.search input { min-width: 210px; }
  .chips { display: flex; gap: 6px; flex-wrap: wrap; align-items: center; }
  .chip {
    background: var(--panel2); color: var(--muted); border: 1px solid #334155;
    padding: 5px 10px; border-radius: 999px; font-size: 12px; font-weight: 600; cursor: pointer;
  }
  .chip.active { background: rgba(56,189,248,0.18); color: var(--accent); border-color: var(--accent); }
  .toggle-lbl { display: flex; align-items: center; gap: 6px; font-size: 12px; color: #cbd5e1; cursor: pointer; padding: 6px 2px; }

  /* Notice banner */
  .notice {
    background: rgba(56, 189, 248, 0.08); border: 1px solid rgba(56, 189, 248, 0.28);
    border-radius: 8px; padding: 9px 13px; margin-bottom: 14px; font-size: 12px; color: #bae6fd;
  }
  .notice strong { color: #fff; }

  /* Tables */
  .tbl-wrap {
    background: var(--panel); border: 1px solid var(--border); border-radius: 10px;
    overflow: auto; max-height: 70vh;
  }
  table { width: 100%; border-collapse: collapse; font-variant-numeric: tabular-nums; }
  thead th {
    position: sticky; top: 0; z-index: 2; background: #0f172a; color: #94a3b8;
    font-size: 11px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.03em;
    padding: 9px 10px; border-bottom: 1px solid #334155; text-align: right; cursor: pointer; user-select: none; white-space: nowrap;
  }
  thead th.left { text-align: left; }
  thead th.center { text-align: center; }
  thead th:hover { color: #fff; }
  thead th.sorted-asc::after { content: " ▲"; color: var(--accent); }
  thead th.sorted-desc::after { content: " ▼"; color: var(--accent); }
  tbody td {
    padding: 7px 10px; border-bottom: 1px solid #1e293b; text-align: right; white-space: nowrap;
  }
  tbody td.left { text-align: left; }
  tbody td.center { text-align: center; }
  tbody tr:hover { background: rgba(56, 189, 248, 0.06); }

  .pill { display: inline-block; padding: 2px 8px; border-radius: 999px; font-size: 11px; font-weight: 700; }
  .pill-back { background: var(--green-bg); color: var(--green); border: 1px solid rgba(34,197,94,0.35); }
  .pill-lay  { background: var(--blue-bg);  color: var(--blue);  border: 1px solid rgba(96,165,250,0.35); }
  .pill-pass { background: rgba(148,163,184,0.12); color: #94a3b8; }
  .pill-cat  { background: #1e293b; color: #cbd5e1; border: 1px solid #334155; font-weight: 600; }
  .flag-tag  {
    display: inline-block; padding: 1px 6px; border-radius: 4px; font-size: 10px; font-weight: 600; margin-right: 3px;
    background: var(--amber-bg); color: var(--amber);
  }
  .flag-red { background: var(--red-bg); color: var(--red); }

  .pos { color: var(--green); font-weight: 600; }
  .neg { color: var(--red); }
  .dim { color: var(--muted); font-size: 11px; }
  .odds-pair { display: inline-flex; flex-direction: column; align-items: flex-end; line-height: 1.15; }
  .odds-sz { font-size: 10px; color: var(--muted); }

  /* Chart card */
  .chart-card {
    background: var(--panel); border: 1px solid var(--border); border-radius: 10px;
    padding: 14px 16px; margin-bottom: 14px;
  }
  .chart-hdr { display: flex; justify-content: space-between; align-items: center; margin-bottom: 8px; flex-wrap: wrap; gap: 8px; }
  .chart-hdr h3 { margin: 0; font-size: 14px; color: #f8fafc; }
  .legend { display: flex; gap: 14px; font-size: 12px; color: var(--muted); }
  .dot { display: inline-block; width: 10px; height: 10px; border-radius: 50%; margin-right: 5px; vertical-align: middle; }
  .subtabs { display: flex; gap: 8px; margin-bottom: 12px; flex-wrap: wrap; }
</style>
</head>
<body>
<header>
  <div class="brand">
    <h1>PDC World Championship 2027 — Betfair Exchange Betting Sheet</h1>
    <div class="sub" id="meta-sub">Loading...</div>
  </div>
  <span class="badge-priv">Model v6 &bull; Personal Use Only</span>
</header>

<div class="wrap">
  <div class="tabs">
    <button class="tab-btn active" data-tab="live">1. Live Betfair WC 2027 Board</button>
    <button class="tab-btn" data-tab="roi">2. Past OOS ROI &amp; Calibration Cuts (2021–2026)</button>
    <button class="tab-btn" data-tab="card">3. Model Fair Price Card (Futures, R1 Props &amp; Specials)</button>
    <button class="tab-btn" data-tab="inplay">4. Live In-Play Trading Calculator</button>
    <button class="tab-btn" data-tab="whatif">5. What-If Bracket Shock Simulator</button>
  </div>

  <!-- ================= TAB 1: LIVE BETFAIR BOARD ================= -->
  <section id="tab-live" class="tab-panel active">
    <div class="notice" id="live-notice"></div>

    <div class="kpis">
      <div class="kpi"><div class="lbl">Open WC Markets</div><div class="val" id="kpi-mkts">-</div><div class="sub" id="kpi-mkts-sub">-</div></div>
      <div class="kpi"><div class="lbl">Filtered Actionable (+EV)</div><div class="val pos" id="kpi-act">-</div><div class="sub" id="kpi-act-sub">-</div></div>
      <div class="kpi"><div class="lbl">Suggested Total Risk</div><div class="val" id="kpi-risk">-</div><div class="sub" id="kpi-risk-sub">-</div></div>
      <div class="kpi"><div class="lbl">Portfolio Expected Value</div><div class="val pos" id="kpi-ev">-</div><div class="sub" id="kpi-ev-sub">Net of commission</div></div>
      <div class="kpi"><div class="lbl">Best Live Edge</div><div class="val pos" id="kpi-best">-</div><div class="sub" id="kpi-best-sub">-</div></div>
    </div>

    <div class="controls">
      <div class="ctrl">
        <label>Prob Mode</label>
        <select id="in-probmode">
          <option value="raw" selected>Raw Model v6</option>
          <option value="shrunk">Market-Shrunk (Bayesian)</option>
        </select>
      </div>
      <div class="ctrl"><label>Bankroll ($ AUD)</label><input type="number" id="in-bankroll" value="1000" min="50" step="100" /></div>
      <div class="ctrl"><label>BF Comm (%)</label><input type="number" id="in-comm" value="2.0" min="0" max="10" step="0.5" /></div>
      <div class="ctrl">
        <label>Kelly Fraction</label>
        <select id="in-kelly">
          <option value="0.125">0.125x (Eighth)</option>
          <option value="0.25" selected>0.25x (Quarter)</option>
          <option value="0.50">0.50x (Half)</option>
          <option value="1.00">1.00x (Full)</option>
        </select>
      </div>
      <div class="ctrl">
        <label>Max Single Bet</label>
        <select id="in-cap">
          <option value="0.02">2% Bankroll</option>
          <option value="0.05" selected>5% Bankroll</option>
          <option value="0.10">10% Bankroll</option>
        </select>
      </div>
      <div class="ctrl"><label>Min Edge (pp)</label><input type="number" id="in-minedge" value="0" step="0.5" style="width:82px" /></div>
      <div class="ctrl">
        <label>Odds Cap</label>
        <select id="in-maxodds">
          <option value="9999">Uncapped</option>
          <option value="8">Max 8.0 (OOS Sweet Spot)</option>
          <option value="5">Max 5.0</option>
        </select>
      </div>
      <div class="ctrl search"><label>Search Player / Event / Quarter</label><input type="text" id="in-search" placeholder="e.g. Littler, Q2, Match Odds..." /></div>
      <div class="ctrl">
        <label>Quality Filters</label>
        <div style="display:flex; gap:10px; flex-wrap:wrap;">
          <label class="toggle-lbl"><input type="checkbox" id="chk-dedupe" checked /> 1 Side / Match</label>
          <label class="toggle-lbl"><input type="checkbox" id="chk-liq" /> Hide Thin (&lt;$20)</label>
          <label class="toggle-lbl"><input type="checkbox" id="chk-unseen" checked /> Hide Unseen</label>
          <label class="toggle-lbl"><input type="checkbox" id="chk-sparse" /> Hide Sparse (&lt;15m)</label>
        </div>
      </div>
    </div>

    <div class="controls" style="padding:8px 14px; justify-content:space-between; align-items:center;">
      <div class="chips" id="cat-chips">
        <button class="chip active" data-cat="ALL">All Live</button>
        <button class="chip" data-cat="Match Odds">R1 Match Odds</button>
        <button class="chip" data-cat="Futures">Outright / Futures</button>
        <button class="chip" data-cat="Match Props">Match Props</button>
        <button class="chip" data-cat="Specials">Specials</button>
      </div>
      <div class="chips" id="side-chips">
        <button class="chip active" data-side="ALL">All Sides</button>
        <button class="chip" data-side="EV">+EV Only</button>
        <button class="chip" data-side="BACK">BACK Only</button>
        <button class="chip" data-side="LAY">LAY Only</button>
      </div>
    </div>

    <div class="tbl-wrap">
      <table id="tbl-live">
        <thead>
          <tr>
            <th class="left" data-k="category">Category</th>
            <th class="left" data-k="event">Event / Market</th>
            <th class="left" data-k="selection">Selection</th>
            <th class="center" data-k="quarter">Qtr</th>
            <th class="left" data-k="start_local">Start (AEDT)</th>
            <th data-k="itg_rating">ITG</th>
            <th data-k="model_prob">Mod %</th>
            <th data-k="model_fair_odds">Mod Fair</th>
            <th data-k="back_price">BF Back ($)</th>
            <th data-k="lay_price">BF Lay ($)</th>
            <th data-k="total_matched">Matched</th>
            <th class="center" data-k="dyn_side">Side</th>
            <th data-k="dyn_edge">Edge (pp)</th>
            <th data-k="dyn_ev">Net EV %</th>
            <th data-k="dyn_stake">Kelly Risk ($)</th>
            <th class="left" data-k="flags">Flags</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>
  </section>

  <!-- ================= TAB 2: PAST OOS ROI CUTS ================= -->
  <section id="tab-roi" class="tab-panel">
    <div class="notice">
      <strong>Strictly Out-of-Sample Model v6 Evaluation (2021–2026, zero leakage, net 2% Betfair commission):</strong>
      Always inspect <strong>Cap &le; 8.0 ROI</strong> alongside Uncapped ROI so fat-tail longshot hits (e.g. 55.0 upsets) never disguise real base-rate alpha.
      Full-data era (<strong>2024–2026</strong>, with complete PDC ProTour + 1.37M PBP visits) is the apples-to-apples benchmark for WC 2027.
    </div>

    <div class="chart-card">
      <div class="chart-hdr">
        <h3 id="chart-title">Cumulative Strictly-OOS Flat-Stake P&amp;L (Units, Net 2% Commission)</h3>
        <div style="display:flex; gap:14px; align-items:center; flex-wrap:wrap;">
          <div class="chips" id="curve-mkt-chips">
            <button class="chip active" data-cmkt="MATCH_ODDS">Match Odds (2024–26 &gt;3pp)</button>
            <button class="chip" data-cmkt="MOST_180S">Most 180s (&gt;4pp)</button>
            <button class="chip" data-cmkt="HANDICAP">Handicaps (&gt;3pp)</button>
            <button class="chip" data-cmkt="CORRECT_SCORE">Correct Score (&gt;3pp)</button>
          </div>
          <div class="legend">
            <span><span class="dot" style="background:#38bdf8"></span>Uncapped</span>
            <span><span class="dot" style="background:#22c55e"></span>Odds &le; 8.0 Capped</span>
          </div>
        </div>
      </div>
      <svg id="svg-equity" viewBox="0 0 960 210" style="width:100%; height:210px; display:block;"></svg>
    </div>

    <div class="controls" style="padding:10px 14px;">
      <div class="ctrl">
        <label>Market</label>
        <select id="roi-mkt">
          <option value="ALL">All 4 Validated Markets</option>
          <option value="MATCH_ODDS">MATCH_ODDS</option>
          <option value="MOST_180S">MOST_180S (3-Way)</option>
          <option value="HANDICAP">HANDICAP (Asian Double Line)</option>
          <option value="CORRECT_SCORE">CORRECT_SCORE (Set-Play)</option>
        </select>
      </div>
      <div class="ctrl">
        <label>Cut Group</label>
        <select id="roi-cut">
          <option value="ALL">All Cuts</option>
        </select>
      </div>
      <div class="ctrl search">
        <label>Filter Slice</label>
        <input type="text" id="roi-search" placeholder="e.g. Set-Play, 2025, Edge > 4pp..." />
      </div>
    </div>

    <div class="tbl-wrap">
      <table id="tbl-roi">
        <thead>
          <tr>
            <th class="left" data-k="market">Market</th>
            <th class="center" data-k="era_scope">Era</th>
            <th class="left" data-k="cut_group">Cut Group</th>
            <th class="left" data-k="slice">Slice</th>
            <th data-k="n_matches">Matches</th>
            <th data-k="edge_thr_pp">Edge&gt;</th>
            <th data-k="mod_ll">Mod LL</th>
            <th data-k="mkt_ll">BF LL</th>
            <th data-k="dll">&Delta;LL</th>
            <th data-k="corr">Corr</th>
            <th data-k="bets">Bets</th>
            <th data-k="win_pct">Win %</th>
            <th data-k="profit_u">Profit (u)</th>
            <th data-k="flat_roi_pct">Flat ROI</th>
            <th data-k="p_val">p-val</th>
            <th data-k="qkelly_mult">Q-Kelly</th>
            <th data-k="cap8_bets">&le;8 Bets</th>
            <th data-k="cap8_roi_pct">&le;8 ROI</th>
            <th data-k="cap8_p_val">&le;8 p</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>
  </section>

  <!-- ================= TAB 3: MODEL FAIR PRICE CARD ================= -->
  <section id="tab-card" class="tab-panel">
    <div class="notice">
      <strong>Complete WC 2027 Model v6 Fair Odds Reference:</strong> Use this card for upcoming Betfair Exchange markets
      (Quarter Winners, To Reach Final, Set Handicaps, Most 180s, Over 3.5 Sets, Correct Score &amp; Tournament Specials).
      Re-run <code>Rscript data-raw/10_build_wc2027_betting_sheet.R</code> as soon as Betfair opens props/futures and they will automatically appear on Tab 1 with live Edge &amp; Kelly!
    </div>

    <div class="subtabs">
      <button class="chip active" data-sub="r1">All 64 R1 Matches &amp; Props Card</button>
      <button class="chip" data-sub="fut">All 128 Players Futures Card (Winner / Final / Quarter / QF)</button>
      <button class="chip" data-sub="spec">Winning Quarter, Winning Half &amp; Tournament Specials</button>
      <input type="text" id="card-search" placeholder="Search player / quarter..." style="margin-left:auto; background:var(--panel2); color:#fff; border:1px solid #334155; border-radius:6px; padding:5px 10px; min-width:200px;" />
    </div>

    <div id="card-r1" class="tbl-wrap">
      <table id="tbl-r1">
        <thead>
          <tr>
            <th class="center">M#</th><th class="center">Qtr</th><th class="left">Start</th>
            <th class="left">Player 1 (ITG)</th><th class="left">Player 2 (ITG)</th>
            <th>P1 Fair</th><th>P2 Fair</th><th>BF Back 1/2</th>
            <th>P1 -1.5</th><th>P2 +1.5</th><th>O 3.5 Sets</th><th>Decider</th>
            <th>Exp 180s</th><th>180s P1</th><th>180s P2</th><th>180s Tie</th>
            <th>O4.5 180s</th><th>O5.5 180s</th><th>O6.5 180s</th><th>O7.5 180s</th><th>O8.5 180s</th><th>O9.5 180s</th><th>HCO O120.5</th>
            <th class="left">Top Score</th><th>170 CO</th><th>Title Lev</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>

    <div id="card-fut" class="tbl-wrap" style="display:none;">
      <table id="tbl-fut">
        <thead>
          <tr>
            <th class="left">Player</th><th class="center">Seed</th><th class="center">Qtr</th><th>ITG</th>
            <th>Win %</th><th>Win Fair</th><th>BF Back</th><th>BF Lay</th><th>Edge pp</th>
            <th>Final %</th><th>Final Fair</th><th>Win Qtr %</th><th>Qtr Fair</th><th>QF %</th><th>QF Fair</th><th>L16 %</th><th>QF Path</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>

    <div id="card-spec" class="tbl-wrap" style="display:none;">
      <table id="tbl-spec">
        <thead>
          <tr>
            <th class="left">Market Group</th><th class="left">Selection</th>
            <th>Model Prob</th><th>Model Fair / Proj</th><th class="left">Notes &amp; Key Contenders</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>
  </section>

  <!-- ================= TAB 4: LIVE IN-PLAY TRADING CALCULATOR ================= -->
  <section id="tab-inplay" class="tab-panel">
    <div class="notice">
      <strong>Exact Model v6 Live In-Play Engine (<code>prob_match_live_state()</code>):</strong>
      Exact mid-set &amp; mid-match Dynamic Programming (with 5–5 deciding-set tiebreak) integrated via 7-point Gauss-Hermite quadrature + live Bayesian 3DA form updating.
      Enter the live Ally Pally score and optional Betfair in-play odds for instant live Fair Odds, Edge &amp; Quarter-Kelly!
    </div>
    <div class="controls">
      <div class="ctrl"><label>Player 1</label><select id="ip-p1" style="min-width:190px;"></select></div>
      <div class="ctrl"><label>Player 2</label><select id="ip-p2" style="min-width:190px;"></select></div>
      <div class="ctrl">
        <label>Format</label>
        <select id="ip-fmt">
          <option value="sets:3:0">WC R1 / R2 (BO5, FT3 Sets)</option>
          <option value="sets:4:1">WC R3 / R4 (BO7, FT4 Sets + TB)</option>
          <option value="sets:5:1">WC QF (BO9, FT5 Sets + TB)</option>
          <option value="sets:6:1">WC SF (BO11, FT6 Sets + TB)</option>
          <option value="sets:7:1">WC Final (BO13, FT7 Sets + TB)</option>
          <option value="legs:6:0">Legs FT6 (Euro Tour / PC)</option>
          <option value="legs:10:0">Legs FT10 (TV Major)</option>
          <option value="legs:16:0">Legs FT16 (Matchplay/GS)</option>
        </select>
      </div>
      <div class="ctrl"><label>P1 Sets</label><input type="number" id="ip-s1" value="0" min="0" max="6" style="width:70px;" /></div>
      <div class="ctrl"><label>P2 Sets</label><input type="number" id="ip-s2" value="0" min="0" max="6" style="width:70px;" /></div>
      <div class="ctrl"><label>P1 Legs</label><input type="number" id="ip-l1" value="0" min="0" max="15" style="width:70px;" /></div>
      <div class="ctrl"><label>P2 Legs</label><input type="number" id="ip-l2" value="0" min="0" max="15" style="width:70px;" /></div>
      <div class="ctrl">
        <label>Next Leg Throw</label>
        <select id="ip-srv"><option value="1">Player 1</option><option value="2">Player 2</option></select>
      </div>
      <div class="ctrl">
        <label>Current Set Starter</label>
        <select id="ip-setsrv"><option value="1">Player 1</option><option value="2">Player 2</option></select>
      </div>
    </div>
    <div class="controls">
      <div class="ctrl"><label>P1 Live 3DA (opt)</label><input type="number" id="ip-avg1" placeholder="e.g. 102.5" step="0.5" style="width:110px;" /></div>
      <div class="ctrl"><label>P2 Live 3DA (opt)</label><input type="number" id="ip-avg2" placeholder="e.g. 96.0" step="0.5" style="width:110px;" /></div>
      <div class="ctrl"><label>Total Legs Done</label><input type="number" id="ip-legs" value="0" min="0" max="60" style="width:95px;" /></div>
      <div class="ctrl"><label>Live BF Back P1</label><input type="number" id="ip-bf1" placeholder="e.g. 1.75" step="0.02" style="width:110px;" /></div>
      <div class="ctrl"><label>Live BF Back P2</label><input type="number" id="ip-bf2" placeholder="e.g. 2.24" step="0.02" style="width:110px;" /></div>
      <div class="ctrl"><label>Bankroll ($)</label><input type="number" id="ip-bank" value="1000" step="100" style="width:100px;" /></div>
    </div>
    <div class="kpis" id="ip-kpis">
      <div class="kpi"><div class="lbl" id="ip-lbl1">Player 1 Live Win %</div><div class="val pos" id="ip-p1-win">-</div><div class="sub" id="ip-p1-fair">-</div></div>
      <div class="kpi"><div class="lbl" id="ip-lbl2">Player 2 Live Win %</div><div class="val" id="ip-p2-win">-</div><div class="sub" id="ip-p2-fair">-</div></div>
      <div class="kpi"><div class="lbl">Live Leg Hold (P1 / P2)</div><div class="val" id="ip-holds">-</div><div class="sub" id="ip-form-note">Pre-match baseline</div></div>
      <div class="kpi"><div class="lbl">Best Live Betfair Signal</div><div class="val pos" id="ip-signal">-</div><div class="sub" id="ip-signal-sub">Enter live BF odds to calculate edge</div></div>
    </div>
  </section>

  <!-- ================= TAB 5: WHAT-IF BRACKET SHOCK SIMULATOR ================= -->
  <section id="tab-whatif" class="tab-panel">
    <div class="notice">
      <strong>Interactive 4,000-Sim What-If Bracket Shock Simulator:</strong>
      Lock any R1 upset (or eliminate any top seed in R1/R2) to instantly see how all 128 players&#39; WC 2027 title odds, quarter odds, and live Betfair Outright edges shift!
    </div>
    <div class="controls" style="align-items:center;">
      <div class="ctrl">
        <label>Quick Preset Shocks</label>
        <div class="chips" id="wi-presets">
          <button class="chip active" data-preset="none">Baseline (No Shocks)</button>
          <button class="chip" data-preset="littler_out">Littler Out R1!</button>
          <button class="chip" data-preset="humphries_out">Humphries Out R1!</button>
          <button class="chip" data-preset="price_out">Price Out R1!</button>
          <button class="chip" data-preset="greaves_win">Beau Greaves Beats Wade</button>
        </div>
      </div>
      <div class="ctrl">
        <label>Custom R1 Shock (Force Winner)</label>
        <select id="wi-custom" style="min-width:260px;"><option value="">-- Select any R1 match winner --</option></select>
      </div>
      <div class="ctrl">
        <label>Action</label>
        <button class="chip active" id="wi-add-btn" style="padding:7px 14px;">+ Add Lock</button>
      </div>
      <div class="ctrl">
        <label>Clear</label>
        <button class="chip" id="wi-clear-btn" style="padding:7px 12px;">Reset All</button>
      </div>
    </div>
    <div id="wi-locks-bar" style="margin-bottom:10px; font-size:12px; color:#cbd5e1;">Active locks: <strong>None (Baseline)</strong></div>
    <div class="tbl-wrap">
      <table id="tbl-whatif">
        <thead>
          <tr>
            <th class="left">Player</th><th class="center">Seed</th><th class="center">Qtr</th><th>ITG</th>
            <th>Base Win %</th><th>What-If Win %</th><th>&Delta; Title (pp)</th>
            <th>What-If Fair</th><th>Live BF Back</th><th>What-If Edge</th><th>What-If Win Qtr %</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
    </div>
  </section>
</div>

<script>
const DATA = __PAYLOAD_JSON__;

// State
let state = {
  cat: "ALL", side: "ALL",
  sortK: "dyn_ev", sortDir: -1,
  roiSortK: null, roiSortDir: -1,
  curveMkt: "MATCH_ODDS"
};

const fmtNum = (v, d=2) => (v === null || v === undefined || Number.isNaN(v)) ? "-" : Number(v).toFixed(d);
const fmtPct = (v, d=1) => (v === null || v === undefined || Number.isNaN(v)) ? "-" : (Number(v)*100).toFixed(d) + "%";
const fmtSigned = (v, d=1, suf="") => (v === null || v === undefined || Number.isNaN(v)) ? "-" : (v >= 0 ? "+" : "") + Number(v).toFixed(d) + suf;
const fmtAud = (v, d=0) => (v === null || v === undefined || Number.isNaN(v)) ? "-" : "$" + Number(v).toLocaleString("en-AU", {minimumFractionDigits:d, maximumFractionDigits:d});

// Populate Header & Notice
document.getElementById("meta-sub").textContent =
  `Refreshed ${DATA.meta.updated_local}  •  ${DATA.meta.n_bf_markets} open Betfair Exchange WC markets (${DATA.meta.open_market_types})  •  ${DATA.meta.n_live_rows} priced runners`;
document.getElementById("live-notice").innerHTML =
  `<strong>Live Betfair Exchange Coverage right now:</strong> ${DATA.meta.n_bf_markets} PDC World Championship markets open (<strong>${DATA.meta.open_market_types}</strong>). ` +
  `As Betfair opens Quarter Winners, To Reach Final, Set Handicaps, Most 180s, Correct Score &amp; Specials closer to Dec 11, re-run <code>Rscript data-raw/10_build_wc2027_betting_sheet.R</code> and they auto-populate here. ` +
  `Meanwhile, check <strong>Tab 3</strong> for Model v6 fair odds across all upcoming Futures, Props &amp; Specials!`;

// Compute dynamic Exchange Back/Lay edge, EV & Kelly for each live row
function evalLiveRows() {
  const probMode = document.getElementById("in-probmode").value;
  const bankroll = Math.max(10, parseFloat(document.getElementById("in-bankroll").value) || 1000);
  const comm     = Math.max(0, Math.min(0.2, (parseFloat(document.getElementById("in-comm").value) || 2) / 100));
  const kMult    = parseFloat(document.getElementById("in-kelly").value) || 0.25;
  const maxCap   = parseFloat(document.getElementById("in-cap").value) || 0.05;

  return DATA.live.map(r => {
    const pm = (probMode === "shrunk" && r.shrunk_prob !== null && r.shrunk_prob !== undefined) ? r.shrunk_prob : r.model_prob;
    const dyn_fair = (pm !== null && pm > 1e-6) ? (1 / pm) : r.model_fair_odds;
    const bp = r.back_price;
    const lp = r.lay_price;
    let dyn_side = "PASS", dyn_edge = null, dyn_ev = null, dyn_kf = 0, dyn_stake = 0, dyn_odds = null, dyn_sz = 0;

    if (pm === null || pm === undefined) {
      dyn_side = "INFO";
    } else {
      const hasB = bp !== null && bp > 1.01;
      const hasL = lp !== null && lp > 1.01 && lp <= 100;
      const b_edge = hasB ? 100 * (pm - 1 / bp) : -999;
      const b_net  = hasB ? (bp - 1) * (1 - comm) : 0;
      const b_ev   = hasB ? 100 * (pm * b_net - (1 - pm)) : -999;
      const b_kf   = (hasB && b_net > 0) ? Math.max(0, (pm * (b_net + 1) - 1) / b_net) : 0;

      const l_edge = hasL ? 100 * (1 / lp - pm) : -999;
      const l_liab = hasL ? (lp - 1) : 1;
      const l_ev   = hasL ? 100 * (((1 - pm) * (1 - comm) - pm * l_liab) / l_liab) : -999;
      const l_kf   = hasL ? Math.max(0, ((1 - pm) * (1 - comm) - pm * l_liab) / (1 - comm)) : 0;

      if (b_ev > 0 && b_ev >= l_ev) {
        dyn_side = "BACK"; dyn_edge = b_edge; dyn_ev = b_ev; dyn_kf = b_kf; dyn_odds = bp; dyn_sz = r.back_size || 0;
      } else if (l_ev > 0 && l_ev > b_ev) {
        dyn_side = "LAY"; dyn_edge = l_edge; dyn_ev = l_ev; dyn_kf = l_kf; dyn_odds = lp; dyn_sz = r.lay_size || 0;
      } else if (b_edge >= l_edge && b_edge > -900) {
        dyn_edge = b_edge; dyn_ev = b_ev; dyn_odds = bp; dyn_sz = r.back_size || 0;
      } else if (l_edge > -900) {
        dyn_edge = l_edge; dyn_ev = l_ev; dyn_odds = lp; dyn_sz = r.lay_size || 0;
      }
      if (dyn_side === "BACK" || dyn_side === "LAY") {
        dyn_stake = Math.min(maxCap, kMult * dyn_kf) * bankroll;
      }
    }
    return { ...r, model_prob: pm, model_fair_odds: dyn_fair, dyn_side, dyn_edge, dyn_ev, dyn_kf, dyn_stake, dyn_odds, dyn_sz };
  });
}

function renderLive() {
  const minEdge  = parseFloat(document.getElementById("in-minedge").value) || 0;
  const maxOdds  = parseFloat(document.getElementById("in-maxodds").value) || 9999;
  const q        = (document.getElementById("in-search").value || "").trim().toLowerCase();
  const dedupe   = document.getElementById("chk-dedupe").checked;
  const hideThin = document.getElementById("chk-liq").checked;
  const hideUn   = document.getElementById("chk-unseen").checked;
  const hideSp   = document.getElementById("chk-sparse").checked;

  let allEval = evalLiveRows();

  // Dedupe 2-way Match Odds mirrors (keep single best EV side per market_id so exposure is never double-counted)
  if (dedupe) {
    const bestByMkt = new Map();
    allEval.forEach(r => {
      if (r.category !== "Match Odds") return;
      const cur = bestByMkt.get(r.market_id);
      const score = (r.dyn_ev ?? -999) + (r.dyn_sz >= 20 ? 0.01 : 0);
      const curScore = cur ? ((cur.dyn_ev ?? -999) + (cur.dyn_sz >= 20 ? 0.01 : 0)) : -9999;
      if (!cur || score > curScore) bestByMkt.set(r.market_id, r);
    });
    const keepSet = new Set(bestByMkt.values());
    allEval = allEval.filter(r => r.category !== "Match Odds" || keepSet.has(r));
  }

  let rows = allEval.filter(r => {
    if (state.cat !== "ALL" && r.category !== state.cat) return false;
    if (state.side === "EV" && !(r.dyn_side === "BACK" || r.dyn_side === "LAY")) return false;
    if (state.side === "BACK" && r.dyn_side !== "BACK") return false;
    if (state.side === "LAY" && r.dyn_side !== "LAY") return false;
    if (minEdge > 0 && (r.dyn_edge === null || r.dyn_edge < minEdge)) return false;
    if (maxOdds < 9000 && r.dyn_odds !== null && r.dyn_odds > maxOdds) return false;
    if (hideThin && r.dyn_sz < 20) return false;
    if (hideUn && r.is_unseen) return false;
    if (hideSp && r.is_sparse) return false;
    if (q) {
      const hay = `${r.category} ${r.market} ${r.event} ${r.selection} ${r.quarter} ${r.flags}`.toLowerCase();
      if (!hay.includes(q)) return false;
    }
    return true;
  });

  // Sort
  const k = state.sortK, dir = state.sortDir;
  rows.sort((a, b) => {
    const va = a[k], vb = b[k];
    const na = (va === null || va === undefined || va === ""), nb = (vb === null || vb === undefined || vb === "");
    if (na && nb) return 0;
    if (na) return 1;
    if (nb) return -1;
    if (typeof va === "string") return dir * va.localeCompare(vb);
    return dir * (va - vb);
  });

  // Update KPIs
  const act = rows.filter(r => r.dyn_side === "BACK" || r.dyn_side === "LAY");
  const totRisk = act.reduce((s, r) => s + r.dyn_stake, 0);
  const totEv   = act.reduce((s, r) => s + r.dyn_stake * (r.dyn_ev / 100), 0);
  const bestRow = act.slice().sort((a, b) => (b.dyn_edge || -99) - (a.dyn_edge || -99))[0];

  document.getElementById("kpi-mkts").textContent = DATA.meta.n_bf_markets;
  document.getElementById("kpi-mkts-sub").textContent = `${rows.length} runners shown`;
  document.getElementById("kpi-act").textContent = act.length;
  document.getElementById("kpi-act-sub").textContent = `${act.filter(r=>r.dyn_side==="BACK").length} BACK • ${act.filter(r=>r.dyn_side==="LAY").length} LAY`;
  document.getElementById("kpi-risk").textContent = fmtAud(totRisk, 0);
  document.getElementById("kpi-risk-sub").textContent = `${((totRisk / (parseFloat(document.getElementById("in-bankroll").value)||1000))*100).toFixed(1)}% of bankroll`;
  document.getElementById("kpi-ev").textContent = (totEv >= 0 ? "+" : "") + fmtAud(totEv, 2);
  document.getElementById("kpi-best").textContent = bestRow ? fmtSigned(bestRow.dyn_edge, 1, " pp") : "-";
  document.getElementById("kpi-best-sub").textContent = bestRow ? `${bestRow.dyn_side} ${bestRow.selection} @ ${fmtNum(bestRow.dyn_odds)}` : "No +EV in current filter";

  // Render table
  const tb = document.querySelector("#tbl-live tbody");
  tb.innerHTML = rows.map(r => {
    const sideCls = r.dyn_side === "BACK" ? "pill-back" : (r.dyn_side === "LAY" ? "pill-lay" : "pill-pass");
    const edgeCls = r.dyn_edge >= 3 ? "pos" : (r.dyn_edge < 0 ? "neg" : "");
    const evCls   = r.dyn_ev > 0 ? "pos" : (r.dyn_ev < 0 ? "neg" : "");
    const flagsHtml = (r.flags || "").split(",").map(s => s.trim()).filter(Boolean).map(f => {
      const cls = (f === "UNSEEN" || f === "NOT_IN_DRAW") ? "flag-tag flag-red" : "flag-tag";
      return `<span class="${cls}">${f}</span>`;
    }).join("");
    const evLabel = r.category === "Futures" ? `${r.market}` : r.event;
    return `<tr>
      <td class="left"><span class="pill pill-cat">${r.category}</span></td>
      <td class="left" title="${r.event} — ${r.market}">${evLabel}</td>
      <td class="left" style="font-weight:600; color:#f8fafc;">${r.selection}</td>
      <td class="center"><span class="dim">${r.quarter || "-"}</span></td>
      <td class="left"><span class="dim">${r.start_local || "-"}</span></td>
      <td>${fmtNum(r.itg_rating, 1)}</td>
      <td>${fmtPct(r.model_prob, 1)}</td>
      <td style="font-weight:600;">${fmtNum(r.model_fair_odds, 2)}</td>
      <td><div class="odds-pair"><span style="color:#86efac; font-weight:600;">${fmtNum(r.back_price, 2)}</span><span class="odds-sz">${r.back_size ? fmtAud(r.back_size,0) : "-"}</span></div></td>
      <td><div class="odds-pair"><span style="color:#93c5fd; font-weight:600;">${fmtNum(r.lay_price, 2)}</span><span class="odds-sz">${r.lay_size ? fmtAud(r.lay_size,0) : "-"}</span></div></td>
      <td><span class="dim">${fmtAud(r.total_matched, 0)}</span></td>
      <td class="center"><span class="pill ${sideCls}">${r.dyn_side}</span></td>
      <td class="${edgeCls}">${fmtSigned(r.dyn_edge, 1, "pp")}</td>
      <td class="${evCls}">${fmtSigned(r.dyn_ev, 1, "%")}</td>
      <td style="font-weight:700; color:${r.dyn_stake > 0 ? "#f8fafc" : "#64748b"};">${r.dyn_stake > 0 ? fmtAud(r.dyn_stake, 2) : "-"}</td>
      <td class="left">${flagsHtml}</td>
    </tr>`;
  }).join("");

  // Sort indicators
  document.querySelectorAll("#tbl-live thead th").forEach(th => {
    th.classList.remove("sorted-asc", "sorted-desc");
    if (th.dataset.k === state.sortK) th.classList.add(state.sortDir === 1 ? "sorted-asc" : "sorted-desc");
  });
}

// ================= TAB 2: PAST OOS ROI =================
function populateRoiCuts() {
  const cuts = [...new Set(DATA.roi.map(r => r.cut_group))];
  const sel = document.getElementById("roi-cut");
  cuts.forEach(c => {
    const o = document.createElement("option");
    o.value = c; o.textContent = c; sel.appendChild(o);
  });
}

function renderEquityChart(mktKey) {
  const svg = document.getElementById("svg-equity");
  const pack = DATA.curves[mktKey] || { all: [], cap8: [] };
  const cAll = pack.all || [], cCap = pack.cap8 || [];
  if (!cAll.length) { svg.innerHTML = `<text x="20" y="100" fill="#94a3b8">No bets in ledger for ${mktKey}</text>`; return; }

  const W = 960, H = 210, padL = 54, padR = 22, padT = 16, padB = 28;
  const maxX = Math.max(cAll[cAll.length-1].i, cCap.length ? cCap[cCap.length-1].i : 1);
  const allY = [0, ...cAll.map(p=>p.u), ...cCap.map(p=>p.u)];
  const minY = Math.min(...allY) - 5, maxY = Math.max(...allY) + 5;
  const sx = x => padL + (x / Math.max(1, maxX)) * (W - padL - padR);
  const sy = y => padT + (1 - (y - minY) / Math.max(1, maxY - minY)) * (H - padT - padB);

  const pathFor = arr => arr.map((p, idx) => `${idx===0?"M":"L"}${sx(p.i).toFixed(1)},${sy(p.u).toFixed(1)}`).join(" ");
  const y0 = sy(0);
  const lastAll = cAll[cAll.length-1], lastCap = cCap[cCap.length-1];

  svg.innerHTML = `
    <line x1="${padL}" y1="${y0}" x2="${W-padR}" y2="${y0}" stroke="#475569" stroke-dasharray="4,4" />
    <text x="${padL-8}" y="${y0+4}" fill="#94a3b8" font-size="11" text-anchor="end">0u</text>
    <text x="${padL-8}" y="${padT+8}" fill="#94a3b8" font-size="11" text-anchor="end">${maxY>0?"+":""}${Math.round(maxY)}u</text>
    <text x="${padL-8}" y="${H-padB}" fill="#94a3b8" font-size="11" text-anchor="end">${Math.round(minY)}u</text>
    <path d="${pathFor(cAll)}" fill="none" stroke="#38bdf8" stroke-width="2.2" />
    ${cCap.length ? `<path d="${pathFor(cCap)}" fill="none" stroke="#22c55e" stroke-width="2.2" />` : ""}
    <text x="${sx(lastAll.i)-4}" y="${Math.max(14, sy(lastAll.u)-7)}" fill="#38bdf8" font-size="11" font-weight="700" text-anchor="end">${lastAll.u>=0?"+":""}${lastAll.u}u (${lastAll.i} bets)</text>
    ${lastCap ? `<text x="${sx(lastCap.i)-4}" y="${Math.min(H-padB-4, sy(lastCap.u)+14)}" fill="#22c55e" font-size="11" font-weight="700" text-anchor="end">&le;8: ${lastCap.u>=0?"+":""}${lastCap.u}u (${lastCap.i} bets)</text>` : ""}
    <text x="${padL}" y="${H-6}" fill="#64748b" font-size="11">${cAll[0].d}</text>
    <text x="${W-padR}" y="${H-6}" fill="#64748b" font-size="11" text-anchor="end">${lastAll.d}</text>
  `;
}

function renderRoi() {
  const mkt = document.getElementById("roi-mkt").value;
  const cut = document.getElementById("roi-cut").value;
  const q   = (document.getElementById("roi-search").value || "").trim().toLowerCase();

  let rows = DATA.roi.filter(r => {
    if (mkt !== "ALL" && r.market !== mkt) return false;
    if (cut !== "ALL" && r.cut_group !== cut) return false;
    if (q && !`${r.market} ${r.era_scope} ${r.cut_group} ${r.slice} ${r.notes}`.toLowerCase().includes(q)) return false;
    return true;
  });

  if (state.roiSortK) {
    const k = state.roiSortK, dir = state.roiSortDir;
    rows = rows.slice().sort((a, b) => {
      const va = a[k], vb = b[k];
      if (va === null || va === undefined) return 1;
      if (vb === null || vb === undefined) return -1;
      if (typeof va === "string") return dir * va.localeCompare(vb);
      return dir * (va - vb);
    });
  }

  const tb = document.querySelector("#tbl-roi tbody");
  tb.innerHTML = rows.map(r => {
    const dllCls = r.dll < 0 ? "pos" : (r.dll > 0.01 ? "neg" : "");
    const roiCls = r.flat_roi_pct > 0 ? "pos" : (r.flat_roi_pct < 0 ? "neg" : "");
    const capCls = r.cap8_roi_pct > 0 ? "pos" : (r.cap8_roi_pct < 0 ? "neg" : "");
    return `<tr>
      <td class="left"><span class="pill pill-cat">${r.market}</span></td>
      <td class="center"><span class="dim">${r.era_scope}</span></td>
      <td class="left"><span class="dim">${r.cut_group}</span></td>
      <td class="left" style="font-weight:600; color:#f8fafc;">${r.slice}</td>
      <td>${r.n_matches}</td>
      <td>&gt;${fmtNum(r.edge_thr_pp,0)}pp</td>
      <td>${fmtNum(r.mod_ll, 4)}</td>
      <td>${fmtNum(r.mkt_ll, 4)}</td>
      <td class="${dllCls}">${fmtSigned(r.dll, 4)}</td>
      <td>${fmtNum(r.corr, 3)}</td>
      <td>${r.bets}</td>
      <td>${r.win_pct !== null ? fmtNum(r.win_pct,1)+"%" : "-"}</td>
      <td class="${roiCls}">${fmtSigned(r.profit_u, 1, "u")}</td>
      <td class="${roiCls}">${fmtSigned(r.flat_roi_pct, 1, "%")}</td>
      <td>${fmtNum(r.p_val, 3)}</td>
      <td>${r.qkelly_mult !== null ? fmtNum(r.qkelly_mult, 2)+"x" : "-"}</td>
      <td>${r.cap8_bets ?? "-"}</td>
      <td class="${capCls}">${r.cap8_roi_pct !== null && r.cap8_roi_pct !== undefined ? fmtSigned(r.cap8_roi_pct, 1, "%") : "-"}</td>
      <td>${r.cap8_p_val !== null && r.cap8_p_val !== undefined ? fmtNum(r.cap8_p_val, 3) : "-"}</td>
    </tr>`;
  }).join("");
}

// ================= TAB 3: MODEL FAIR PRICE CARDS =================
function renderCards() {
  const q = (document.getElementById("card-search").value || "").trim().toLowerCase();

  const r1Rows = DATA.r1_card.filter(r => !q || `${r.Player_1} ${r.Player_2} ${r.Quarter}`.toLowerCase().includes(q));
  document.querySelector("#tbl-r1 tbody").innerHTML = r1Rows.map(r => `<tr>
    <td class="center dim">${r.R1_Match}</td>
    <td class="center dim">${r.Quarter}</td>
    <td class="left dim">${r.Start_Local || "-"}</td>
    <td class="left" style="font-weight:600;">${r.Player_1} <span class="dim">(${fmtNum(r.P1_Rating,1)})</span></td>
    <td class="left" style="font-weight:600;">${r.Player_2} <span class="dim">(${fmtNum(r.P2_Rating,1)})</span></td>
    <td style="font-weight:600;">${fmtNum(r.P1_Fair,2)}</td>
    <td style="font-weight:600;">${fmtNum(r.P2_Fair,2)}</td>
    <td><span style="color:#86efac">${fmtNum(r.P1_BF_Back,2)}</span> / <span style="color:#86efac">${fmtNum(r.P2_BF_Back,2)}</span></td>
    <td>${fmtNum(r.P1_M15_Fair,2)}</td>
    <td>${fmtNum(r.P2_P15_Fair,2)}</td>
    <td>${fmtNum(r.Over35_Fair,2)}</td>
    <td>${fmtNum(r.Decider_Fair,2)}</td>
    <td>${fmtNum(r.Exp_180s,2)}</td>
    <td>${fmtNum(r.M180_P1_Fair,2)}</td>
    <td>${fmtNum(r.M180_P2_Fair,2)}</td>
    <td>${fmtNum(r.M180_Tie_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O45_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O55_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O65_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O75_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O85_Fair,2)}</td>
    <td>${fmtNum(r.Tot180_O95_Fair,2)}</td>
    <td>${fmtNum(r.HCO_O1205_Fair,2)}</td>
    <td class="left dim">${r.Top_Score}</td>
    <td>${fmtNum(r.CO170_Fair,1)}</td>
    <td>${fmtNum(r.Title_Lev_pp,2)}</td>
  </tr>`).join("");

  const futRows = DATA.futures.filter(r => !q || `${r.Player} ${r.Quarter} ${r.Status}`.toLowerCase().includes(q));
  document.querySelector("#tbl-fut tbody").innerHTML = futRows.map(r => {
    const eCls = r.Edge_pp >= 1 ? "pos" : (r.Edge_pp < 0 ? "neg" : "");
    return `<tr>
      <td class="left" style="font-weight:600; color:#f8fafc;">${r.Player} ${r.Status !== "OK" ? `<span class="flag-tag">${r.Status}</span>` : ""}</td>
      <td class="center dim">${r.Seed ?? "-"}</td>
      <td class="center dim">${r.Quarter}</td>
      <td>${fmtNum(r.ITG_Rating,1)}</td>
      <td>${fmtPct(r.P_Winner,2)}</td>
      <td style="font-weight:600;">${fmtNum(r.Fair_Winner,1)}</td>
      <td style="color:#86efac;">${fmtNum(r.BF_Back,1)}</td>
      <td style="color:#93c5fd;">${fmtNum(r.BF_Lay,1)}</td>
      <td class="${eCls}">${fmtSigned(r.Edge_pp,2)}</td>
      <td>${fmtPct(r.P_Final,1)}</td>
      <td>${fmtNum(r.Fair_Final,1)}</td>
      <td>${fmtPct(r.P_Qtr_Win,1)}</td>
      <td style="font-weight:600;">${fmtNum(r.Fair_Qtr_Win,1)}</td>
      <td>${fmtPct(r.P_QF,1)}</td>
      <td>${fmtNum(r.Fair_QF,1)}</td>
      <td>${fmtPct(r.P_L16,1)}</td>
      <td class="dim">${fmtNum(r.Path_Diff_QF,1)}</td>
    </tr>`;
  }).join("");

  document.querySelector("#tbl-spec tbody").innerHTML = DATA.specials.map(r => `<tr>
    <td class="left"><span class="pill pill-cat">${r.Market_Group}</span></td>
    <td class="left" style="font-weight:600; color:#f8fafc;">${r.Selection}</td>
    <td>${r.Model_Prob !== null ? fmtPct(r.Model_Prob,1) : "-"}</td>
    <td style="font-weight:700; color:#38bdf8;">${fmtNum(r.Model_Fair_Odds,2)}</td>
    <td class="left dim">${r.Notes || ""}</td>
  </tr>`).join("");
}

// Event Listeners
document.querySelectorAll(".tab-btn").forEach(btn => {
  btn.addEventListener("click", () => {
    document.querySelectorAll(".tab-btn, .tab-panel").forEach(el => el.classList.remove("active"));
    btn.classList.add("active");
    document.getElementById("tab-" + btn.dataset.tab).classList.add("active");
  });
});

document.querySelectorAll("#cat-chips .chip").forEach(ch => {
  ch.addEventListener("click", () => {
    document.querySelectorAll("#cat-chips .chip").forEach(c => c.classList.remove("active"));
    ch.classList.add("active"); state.cat = ch.dataset.cat; renderLive();
  });
});
document.querySelectorAll("#side-chips .chip").forEach(ch => {
  ch.addEventListener("click", () => {
    document.querySelectorAll("#side-chips .chip").forEach(c => c.classList.remove("active"));
    ch.classList.add("active"); state.side = ch.dataset.side; renderLive();
  });
});
["in-probmode","in-bankroll","in-comm","in-kelly","in-cap","in-minedge","in-maxodds","in-search","chk-dedupe","chk-liq","chk-unseen","chk-sparse"].forEach(id => {
  document.getElementById(id).addEventListener("input", renderLive);
  document.getElementById(id).addEventListener("change", renderLive);
});
document.querySelectorAll("#tbl-live thead th[data-k]").forEach(th => {
  th.addEventListener("click", () => {
    const k = th.dataset.k;
    if (state.sortK === k) state.sortDir *= -1;
    else { state.sortK = k; state.sortDir = -1; }
    renderLive();
  });
});

document.querySelectorAll("#curve-mkt-chips .chip").forEach(ch => {
  ch.addEventListener("click", () => {
    document.querySelectorAll("#curve-mkt-chips .chip").forEach(c => c.classList.remove("active"));
    ch.classList.add("active"); state.curveMkt = ch.dataset.cmkt; renderEquityChart(state.curveMkt);
  });
});
["roi-mkt","roi-cut","roi-search"].forEach(id => {
  document.getElementById(id).addEventListener("input", renderRoi);
  document.getElementById(id).addEventListener("change", renderRoi);
});
document.querySelectorAll("#tbl-roi thead th[data-k]").forEach(th => {
  th.addEventListener("click", () => {
    const k = th.dataset.k;
    if (state.roiSortK === k) state.roiSortDir *= -1;
    else { state.roiSortK = k; state.roiSortDir = -1; }
    document.querySelectorAll("#tbl-roi thead th").forEach(h => h.classList.remove("sorted-asc","sorted-desc"));
    th.classList.add(state.roiSortDir > 0 ? "sorted-asc" : "sorted-desc");
    renderRoi();
  });
});

// Generic click-to-sort for all remaining sheet tables (#tbl-r1, #tbl-fut, #tbl-spec, #tbl-whatif)
function wireSimpleTableSort(tblId) {
  const tbl = document.getElementById(tblId);
  if (!tbl) return;
  const ths = tbl.querySelectorAll("thead th");
  ths.forEach((th, idx) => {
    th.addEventListener("click", () => {
      const prev = Number(th.dataset.sdir || 0);
      const dir = prev ? -prev : (th.classList.contains("left") ? 1 : -1);
      ths.forEach(h => { h.dataset.sdir = ""; h.classList.remove("sorted-asc","sorted-desc"); });
      th.dataset.sdir = String(dir);
      th.classList.add(dir > 0 ? "sorted-asc" : "sorted-desc");
      const tb = tbl.querySelector("tbody");
      if (!tb) return;
      const parseV = (td) => {
        const s = (td ? td.textContent : "").trim();
        if (!s || s === "-" || s === "—") return null;
        const m = s.replace(/,/g, "").match(/^[$A£€+]?(-?\\d+(?:\\.\\d+)?)%?$/);
        if (m) return parseFloat(m[1]);
        const m2 = s.replace(/,/g, "").match(/^(-?\\d+(?:\\.\\d+)?)\\s*\\//);
        if (m2) return parseFloat(m2[1]);
        return s.toLowerCase();
      };
      const rows = Array.from(tb.querySelectorAll("tr"));
      rows.sort((a, b) => {
        const va = parseV(a.children[idx]), vb = parseV(b.children[idx]);
        if (va === null && vb === null) return 0;
        if (va === null) return 1;
        if (vb === null) return -1;
        if (typeof va === "number" && typeof vb === "number") return (va - vb) * dir;
        return String(va).localeCompare(String(vb)) * dir;
      });
      rows.forEach(tr => tb.appendChild(tr));
    });
  });
}
["tbl-r1", "tbl-fut", "tbl-spec", "tbl-whatif"].forEach(wireSimpleTableSort);

document.querySelectorAll("#tab-card .subtabs .chip").forEach(ch => {
  ch.addEventListener("click", () => {
    document.querySelectorAll("#tab-card .subtabs .chip").forEach(c => c.classList.remove("active"));
    ch.classList.add("active");
    ["r1","fut","spec"].forEach(s => document.getElementById("card-" + s).style.display = (s === ch.dataset.sub) ? "block" : "none");
  });
});
document.getElementById("card-search").addEventListener("input", renderCards);

// ================= TAB 4: LIVE IN-PLAY TRADING CALCULATOR =================
const plogis = x => 1 / (1 + Math.exp(-x));
const GH_Z = [-3.7504397177, -2.3667594107, -1.1544053947, 0.0, 1.1544053947, 2.3667594107, 3.7504397177];
const GH_W_RAW = [0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571, 0.2401231786, 0.0307571240, 0.0005482689];
const GH_W = GH_W_RAW.map(w => w / GH_W_RAW.reduce((a,b)=>a+b, 0));

function probLegRaceFrom(ph1, ph2, l1_0, l2_0, target, p1ServesNow, tiebreak, pBull) {
  const pOn = ph1, pBrk = 1 - ph2;
  if (!tiebreak) {
    if (l1_0 >= target) return 1;
    if (l2_0 >= target) return 0;
    const dp = Array.from({length: target + 1}, () => new Float64Array(target + 1));
    for (let j = 0; j < target; j++) dp[target][j] = 1;
    const k0 = l1_0 + l2_0;
    for (let i = target - 1; i >= l1_0; i--) {
      for (let j = target - 1; j >= l2_0; j--) {
        const srv1 = (((i + j - k0) % 2 === 0) ? p1ServesNow : !p1ServesNow);
        const p = srv1 ? pOn : pBrk;
        dp[i][j] = p * dp[i + 1][j] + (1 - p) * dp[i][j + 1];
      }
    }
    return dp[l1_0][l2_0];
  }
  const sd = 5;
  if (l1_0 >= target && l1_0 - l2_0 >= 2) return 1;
  if (l2_0 >= target && l2_0 - l1_0 >= 2) return 0;
  if (l1_0 >= sd && l2_0 >= sd) return pBull * pOn + (1 - pBull) * pBrk;
  const dp = Array.from({length: sd + 2}, () => new Float64Array(sd + 2));
  dp[sd][sd] = pBull * pOn + (1 - pBull) * pBrk;
  const k0 = l1_0 + l2_0;
  for (let k = 2 * sd - 1; k >= k0; k--) {
    const lo = Math.max(0, k - sd), hi = Math.min(sd, k);
    for (let i = lo; i <= hi; i++) {
      const j = k - i;
      if (i >= target && i - j >= 2) { dp[i][j] = 1; continue; }
      if (j >= target && j - i >= 2) { dp[i][j] = 0; continue; }
      const vW = (i + 1 >= target && (i + 1) - j >= 2) ? 1 : dp[i + 1][j];
      const vL = (j + 1 >= target && (j + 1) - i >= 2) ? 0 : dp[i][j + 1];
      const srv1 = (((k - k0) % 2 === 0) ? p1ServesNow : !p1ServesNow);
      const p = srv1 ? pOn : pBrk;
      dp[i][j] = p * vW + (1 - p) * vL;
    }
  }
  return dp[l1_0][l2_0];
}

function probMatchLiveStateJS(eta, b0, totSd, fmtType, firstTo, tbDec, s1, s2, l1, l2, p1NextLeg, p1SetStart) {
  const evalAt = e => {
    const ph1 = plogis(b0 + e), ph2 = plogis(b0 - e);
    const pBull = Math.min(0.60, Math.max(0.40, plogis(0.22 * e)));
    if (fmtType === "legs") {
      return probLegRaceFrom(ph1, ph2, l1, l2, firstTo, p1NextLeg, false, pBull);
    }
    const S = firstTo;
    if (s1 >= S) return 1;
    if (s2 >= S) return 0;
    const q1 = probLegRaceFrom(ph1, ph2, 0, 0, 3, true, false, pBull);
    const q2 = probLegRaceFrom(ph1, ph2, 0, 0, 3, false, false, pBull);
    const qd1 = tbDec ? probLegRaceFrom(ph1, ph2, 0, 0, 3, true, true, pBull) : q1;
    const qd2 = tbDec ? probLegRaceFrom(ph1, ph2, 0, 0, 3, false, true, pBull) : q2;
    const dp = Array.from({length: S + 1}, () => new Float64Array(S + 1));
    for (let j = 0; j < S; j++) dp[S][j] = 1;
    const s0 = s1 + s2;
    for (let i = S - 1; i >= s1; i--) {
      for (let j = S - 1; j >= s2; j--) {
        if (i === s1 && j === s2) continue;
        const p1St = (((i + j - s0) % 2 === 0) ? p1SetStart : !p1SetStart);
        const isDec = (i === S - 1 && j === S - 1);
        const q = isDec ? (p1St ? qd1 : qd2) : (p1St ? q1 : q2);
        dp[i][j] = q * dp[i + 1][j] + (1 - q) * dp[i][j + 1];
      }
    }
    const isDecNow = (s1 === S - 1 && s2 === S - 1);
    const pCurSet = probLegRaceFrom(ph1, ph2, l1, l2, 3, p1NextLeg, tbDec && isDecNow, pBull);
    return pCurSet * dp[s1 + 1][s2] + (1 - pCurSet) * dp[s1][s2 + 1];
  };
  let acc = 0;
  for (let i = 0; i < GH_Z.length; i++) acc += GH_W[i] * evalAt(eta + totSd * GH_Z[i]);
  return acc;
}

function initInPlay() {
  const pls = (DATA.inplay && DATA.inplay.players) || [];
  const s1 = document.getElementById("ip-p1"), s2 = document.getElementById("ip-p2");
  pls.forEach((p, idx) => {
    const lbl = `${p.name} (${p.itg}${p.seed ? ", #" + p.seed : ""})`;
    s1.add(new Option(lbl, p.key));
    s2.add(new Option(lbl, p.key));
  });
  if (pls.length >= 2) { s1.selectedIndex = 0; s2.selectedIndex = 1; }
  ["ip-p1","ip-p2","ip-fmt","ip-s1","ip-s2","ip-l1","ip-l2","ip-srv","ip-setsrv","ip-avg1","ip-avg2","ip-legs","ip-bf1","ip-bf2","ip-bank"].forEach(id => {
    document.getElementById(id).addEventListener("input", renderInPlay);
    document.getElementById(id).addEventListener("change", renderInPlay);
  });
  renderInPlay();
}

function renderInPlay() {
  const pls = DATA.inplay.players, par = DATA.inplay.params;
  const p1 = pls.find(p => p.key === document.getElementById("ip-p1").value) || pls[0];
  const p2 = pls.find(p => p.key === document.getElementById("ip-p2").value) || pls[1];
  const [fmtType, ftStr, tbStr] = document.getElementById("ip-fmt").value.split(":");
  const firstTo = parseInt(ftStr, 10), tbDec = tbStr === "1";
  const s1 = Math.max(0, parseInt(document.getElementById("ip-s1").value, 10) || 0);
  const s2 = Math.max(0, parseInt(document.getElementById("ip-s2").value, 10) || 0);
  const l1 = Math.max(0, parseInt(document.getElementById("ip-l1").value, 10) || 0);
  const l2 = Math.max(0, parseInt(document.getElementById("ip-l2").value, 10) || 0);
  const p1Next = document.getElementById("ip-srv").value === "1";
  const p1SetS = document.getElementById("ip-setsrv").value === "1";
  const avg1 = parseFloat(document.getElementById("ip-avg1").value);
  const avg2 = parseFloat(document.getElementById("ip-avg2").value);
  const legsDone = Math.max(0, parseInt(document.getElementById("ip-legs").value, 10) || 0);

  let eta = par.eta_scale * (
    par.b_avg * (p1.avg - p2.avg) + par.b_bt * (p1.bt - p2.bt) +
    par.b_stage * (p1.stg - p2.stg) + par.b_cva * (p1.cva - p2.cva) +
    par.b_maj * (p1.maj - p2.maj)
  );
  const etaPer3da = Math.max(0.08, par.b_avg + 0.10 * par.b_bt) * par.eta_scale;
  let formNote = "Pre-match Model v6 baseline";
  let liveW = 0;
  if (!Number.isNaN(avg1) && !Number.isNaN(avg2) && legsDone > 0) {
    liveW = legsDone / (legsDone + 14.0);
    const liveDelta = (avg1 - avg2) - (p1.avg - p2.avg);
    const shift = Math.max(-0.55, Math.min(0.55, liveW * par.eta_scale * par.b_avg * liveDelta));
    eta += shift;
    formNote = `Bayesian live 3DA shift (${(liveW*100).toFixed(0)}% wt, Δ=${liveDelta>=0?"+":""}${liveDelta.toFixed(1)} 3DA)`;
  }
  const baseSd = (fmtType === "sets") ? (par.set_sd * Math.pow(3 / firstTo, 0.175)) : par.leg_sd;
  const remSd  = baseSd * Math.sqrt(Math.max(0.15, 1 - liveW));
  const totSd  = Math.sqrt(remSd * remSd + Math.pow(par.ep_sc * etaPer3da, 2) * (p1.sd * p1.sd + p2.sd * p2.sd));

  const pWin1 = probMatchLiveStateJS(eta, par.b0, totSd, fmtType, firstTo, tbDec, s1, s2, l1, l2, p1Next, p1SetS);
  const pWin2 = 1 - pWin1;
  document.getElementById("ip-lbl1").textContent = `${p1.name} Live Win %`;
  document.getElementById("ip-lbl2").textContent = `${p2.name} Live Win %`;
  document.getElementById("ip-p1-win").textContent = (pWin1 * 100).toFixed(1) + "%";
  document.getElementById("ip-p2-win").textContent = (pWin2 * 100).toFixed(1) + "%";
  document.getElementById("ip-p1-fair").textContent = `Fair Odds: ${pWin1 > 0.001 ? (1 / pWin1).toFixed(2) : ">999"}`;
  document.getElementById("ip-p2-fair").textContent = `Fair Odds: ${pWin2 > 0.001 ? (1 / pWin2).toFixed(2) : ">999"}`;
  document.getElementById("ip-holds").textContent = `${(plogis(par.b0 + eta)*100).toFixed(1)}% / ${(plogis(par.b0 - eta)*100).toFixed(1)}%`;
  document.getElementById("ip-form-note").textContent = formNote;

  // Optional Betfair Live Edge & Quarter-Kelly
  const bf1 = parseFloat(document.getElementById("ip-bf1").value);
  const bf2 = parseFloat(document.getElementById("ip-bf2").value);
  const bank = Math.max(10, parseFloat(document.getElementById("ip-bank").value) || 1000);
  const comm = 0.02;
  let bestTxt = "PASS", bestSub = "Enter live BF Back odds to calculate edge";
  const evalSide = (nm, pm, o) => {
    if (Number.isNaN(o) || o <= 1.01) return null;
    const bn = (o - 1) * (1 - comm);
    const ev = 100 * (pm * bn - (1 - pm));
    const edge = 100 * (pm - 1 / o);
    const kf = Math.max(0, (pm * (bn + 1) - 1) / bn);
    return { nm, o, edge, ev, stake: Math.min(0.05, 0.25 * kf) * bank };
  };
  const c1 = evalSide(p1.name, pWin1, bf1), c2 = evalSide(p2.name, pWin2, bf2);
  const picks = [c1, c2].filter(Boolean).sort((a, b) => b.ev - a.ev);
  if (picks.length) {
    const top = picks[0];
    if (top.ev > 0) {
      bestTxt = `BACK ${top.nm} @ ${top.o.toFixed(2)}`;
      bestSub = `Edge +${top.edge.toFixed(1)}pp • Net EV +${top.ev.toFixed(1)}% • Q-Kelly ${fmtAud(top.stake, 2)}`;
    } else {
      bestTxt = "NO +EV";
      bestSub = `Best edge: ${top.nm} ${top.edge >= 0 ? "+" : ""}${top.edge.toFixed(1)}pp (EV ${top.ev.toFixed(1)}%)`;
    }
  }
  document.getElementById("ip-signal").textContent = bestTxt;
  document.getElementById("ip-signal-sub").textContent = bestSub;
}

// ================= TAB 5: WHAT-IF BRACKET SHOCK SIMULATOR =================
let wiLocks = new Map(); // r1_match (1..64) -> winning slot index (0..127)
let wiBaseCache = null;

function mulberry32(seed) {
  let a = seed >>> 0;
  return function() {
    a |= 0; a = (a + 0x6D2B79F5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}
function randn(rng) {
  let u = 0, v = 0;
  while (u === 0) u = rng();
  while (v === 0) v = rng();
  return Math.sqrt(-2.0 * Math.log(u)) * Math.cos(2.0 * Math.PI * v);
}

function simBracketFast(locksMap, nSims = 4000) {
  const slots = DATA.whatif;
  const par = DATA.inplay.params;
  const etaPer3da = Math.max(0.08, par.b_avg + 0.10 * par.b_bt) * par.eta_scale;
  // Calibrated match-level logistic slope per WC round (BO5, BO5, BO7, BO7, BO9, BO11, BO13)
  const rdSlopes = [2.62, 2.62, 2.94, 2.94, 3.18, 3.38, 3.55];
  const winCnt = new Int32Array(128);
  const sfCnt  = new Int32Array(128);
  const rng = mulberry32(202701);

  for (let s = 0; s < nSims; s++) {
    // Draw tournament-week epistemic skill once per sim
    const eSim = new Float64Array(128);
    for (let i = 0; i < 128; i++) {
      eSim[i] = slots[i].eta + par.ep_sc * slots[i].sd * etaPer3da * randn(rng);
    }
    let alive = new Int32Array(128);
    for (let i = 0; i < 128; i++) alive[i] = i;

    for (let rd = 0; rd < 7; rd++) {
      const nM = alive.length >> 1;
      const next = new Int32Array(nM);
      const k = rdSlopes[rd];
      for (let m = 0; m < nM; m++) {
        const i1 = alive[2 * m], i2 = alive[2 * m + 1];
        let w;
        if (rd === 0 && locksMap.has(m + 1)) {
          w = locksMap.get(m + 1);
          rng(); // keep PRNG stream aligned (Common Random Numbers!)
        } else {
          const p1 = plogis(k * (eSim[i1] - eSim[i2]));
          w = (rng() < p1) ? i1 : i2;
        }
        next[m] = w;
        if (rd === 4) sfCnt[w]++; // winning QF = reaching SF (Quarter Winner)
      }
      alive = next;
    }
    winCnt[alive[0]]++;
  }
  return {
    pWin: Array.from(winCnt, c => c / nSims),
    pSf:  Array.from(sfCnt,  c => c / nSims)
  };
}

function renderWhatIf() {
  const slots = DATA.whatif;
  if (!wiBaseCache) wiBaseCache = simBracketFast(new Map(), 4000);
  const sim = wiLocks.size === 0 ? wiBaseCache : simBracketFast(wiLocks, 4000);

  // Update active locks summary
  const bar = document.getElementById("wi-locks-bar");
  if (wiLocks.size === 0) {
    bar.innerHTML = `Active locks: <strong>None (Baseline 4,000-sim Common Random Numbers)</strong>`;
  } else {
    const tags = [];
    wiLocks.forEach((slotIdx, r1m) => {
      const w = slots[slotIdx];
      const opp = slots[(slotIdx % 2 === 0) ? slotIdx + 1 : slotIdx - 1];
      tags.push(`<span class="pill pill-back" style="margin-right:6px;">R1 M${r1m}: ${w.name} def. ${opp.name}</span>`);
    });
    bar.innerHTML = `Active locks (${wiLocks.size}): ${tags.join("")}`;
  }

  // Anchor delta cleanly onto 50k R baseline p_win_base
  const rows = slots.map((pl, idx) => {
    const delta = sim.pWin[idx] - wiBaseCache.pWin[idx];
    const pNew = Math.max(0, Math.min(1, pl.p_win_base + delta));
    const pSfNew = Math.max(0, Math.min(1, pl.p_sf_base + (sim.pSf[idx] - wiBaseCache.pSf[idx])));
    const edge = (pl.bf_back && pl.bf_back > 1.01) ? 100 * (pNew - 1 / pl.bf_back) : null;
    return { ...pl, pNew, deltaPp: 100 * delta, pSfNew, edge };
  }).sort((a, b) => (wiLocks.size > 0 ? Math.abs(b.deltaPp) - Math.abs(a.deltaPp) : b.pNew - a.pNew));

  const tb = document.querySelector("#tbl-whatif tbody");
  tb.innerHTML = rows.slice(0, 40).map(r => {
    const dCls = r.deltaPp > 0.2 ? "pos" : (r.deltaPp < -0.2 ? "neg" : "dim");
    const eCls = r.edge >= 1 ? "pos" : (r.edge < -1 ? "neg" : "");
    return `<tr>
      <td class="left" style="font-weight:600; color:#f8fafc;">${r.name}</td>
      <td class="center dim">${r.seed ?? "-"}</td>
      <td class="center dim">${r.qtr}</td>
      <td>${fmtNum(r.itg, 1)}</td>
      <td>${fmtPct(r.p_win_base, 2)}</td>
      <td style="font-weight:700; color:#f8fafc;">${fmtPct(r.pNew, 2)}</td>
      <td class="${dCls}">${fmtSigned(r.deltaPp, 2, "pp")}</td>
      <td style="font-weight:600;">${r.pNew > 0.0005 ? (1 / r.pNew).toFixed(1) : "-"}</td>
      <td style="color:#86efac;">${fmtNum(r.bf_back, 1)}</td>
      <td class="${eCls}">${r.edge !== null ? fmtSigned(r.edge, 2, "pp") : "-"}</td>
      <td>${fmtPct(r.pSfNew, 1)}</td>
    </tr>`;
  }).join("");
}

function initWhatIf() {
  const slots = DATA.whatif || [];
  const sel = document.getElementById("wi-custom");
  for (let m = 0; m < slots.length; m += 2) {
    const a = slots[m], b = slots[m + 1];
    sel.add(new Option(`M${a.r1}: ${a.name} beats ${b.name}`, `${a.r1}:${m}`));
    sel.add(new Option(`M${a.r1}: ${b.name} beats ${a.name} (Upset)`, `${a.r1}:${m + 1}`));
  }

  const findSlot = key => slots.findIndex(s => s.key === key);
  const oppSlot = idx => (idx % 2 === 0) ? idx + 1 : idx - 1;

  document.querySelectorAll("#wi-presets .chip").forEach(ch => {
    ch.addEventListener("click", () => {
      document.querySelectorAll("#wi-presets .chip").forEach(c => c.classList.remove("active"));
      ch.classList.add("active");
      wiLocks.clear();
      const pr = ch.dataset.preset;
      if (pr === "littler_out") { const i = findSlot("luke littler"); if (i >= 0) wiLocks.set(slots[i].r1, oppSlot(i)); }
      if (pr === "humphries_out") { const i = findSlot("luke humphries"); if (i >= 0) wiLocks.set(slots[i].r1, oppSlot(i)); }
      if (pr === "price_out") { const i = findSlot("gerwyn price"); if (i >= 0) wiLocks.set(slots[i].r1, oppSlot(i)); }
      if (pr === "greaves_win") { const i = findSlot("beau greaves"); if (i >= 0) wiLocks.set(slots[i].r1, i); }
      renderWhatIf();
    });
  });

  document.getElementById("wi-add-btn").addEventListener("click", () => {
    const v = sel.value;
    if (!v) return;
    const [r1m, sIdx] = v.split(":").map(Number);
    wiLocks.set(r1m, sIdx);
    document.querySelectorAll("#wi-presets .chip").forEach(c => c.classList.remove("active"));
    renderWhatIf();
  });

  document.getElementById("wi-clear-btn").addEventListener("click", () => {
    wiLocks.clear();
    document.querySelectorAll("#wi-presets .chip").forEach(c => c.classList.remove("active"));
    document.querySelector("#wi-presets .chip[data-preset=\'none\']").classList.add("active");
    renderWhatIf();
  });

  renderWhatIf();
}

// Init
populateRoiCuts();
renderLive();
renderEquityChart(state.curveMkt);
renderRoi();
renderCards();
initInPlay();
initWhatIf();
</script>
</body>
</html>'

html_out <- sub("__PAYLOAD_JSON__", payload_json, html_template, fixed = TRUE)
html_path <- file.path(sheet_dir, "wc2027_betting_sheet.html")
writeLines(html_out, html_path, useBytes = TRUE)

cli_h1("TOP LIVE BETFAIR EXCHANGE WC 2027 EDGES (Model v6 | 1 Best Side/Match | Liquid >=$20 | Excl. Unseen)")
top_edges <- live_board |>
  filter(best_side %in% c("BACK", "LAY"), !is_unseen, action_size >= 20) |>
  arrange(desc(ev_pct), desc(edge_pp)) |>
  group_by(dedupe_key = if_else(category == "Match Odds", market_id, paste(market_id, selection, sep = "||"))) |>
  slice_head(n = 1L) |>
  ungroup() |>
  arrange(desc(edge_pp)) |>
  select(category, event, selection, model_fair_odds, back_price, back_size, lay_price, lay_size, best_side, edge_pp, ev_pct, qkelly_1k, flags)
print(top_edges, n = 25, width = 180)

cli_h1("MODEL v6 SPECIALS & WINNING QUARTER FAIR ODDS CARD")
print(specials_card |> select(Market_Group, Selection, Model_Prob, Model_Fair_Odds, Notes), n = 15, width = 180)

cli_alert_success("HTML Dashboard : {html_path}")
cli_alert_success("Excel Workbook : {file.path(sheet_dir, 'wc2027_betting_sheet.xlsx')}")
