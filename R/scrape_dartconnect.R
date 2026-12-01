#' DartConnect TV and Match Recap Scrapers
#'
#' Functions to fetch PDC (and WDF/other) tournament archives, completed match
#' lists, and visit-by-visit / leg-by-leg play-by-play data from DartConnect TV
#' (`tv.dartconnect.com`) and DartConnect Recap (`recap.dartconnect.com`).
#'
#' @name scrape-dartconnect
NULL

#' Create an authenticated session for DartConnect TV POST endpoints
#'
#' Visits `tv.dartconnect.com/events/{category}` to acquire session cookies
#' and the Laravel `XSRF-TOKEN` required by the public JSON POST endpoints.
#'
#' @param category DartConnect category (`"pdc"`, `"wdf"`, `"dartconnect"`).
#' @return A list containing `cookie_file`, `xsrf`, and `category`.
#' @export
dc_session <- function(category = "pdc") {
  cookie_file <- tempfile(pattern = "dc_cookies_", fileext = ".txt")
  url <- paste0(DC_TV_BASE, "/events/", category)
  resp <- httr2::request(url) |>
    httr2::req_user_agent(DEFAULT_USER_AGENT) |>
    httr2::req_options(cookiejar = cookie_file, cookiefile = cookie_file) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()

  if (httr2::resp_status(resp) != 200L) {
    cli::cli_abort("Failed to initialize DartConnect session (HTTP {httr2::resp_status(resp)}).")
  }

  cookies_txt <- readLines(cookie_file, warn = FALSE)
  xsrf_line <- grep("XSRF-TOKEN", cookies_txt, value = TRUE)
  xsrf <- if (length(xsrf_line) > 0L) {
    parts <- strsplit(xsrf_line[1], "\t", fixed = TRUE)[[1]]
    if (length(parts) >= 7L) utils::URLdecode(parts[7]) else ""
  } else {
    ""
  }

  list(cookie_file = cookie_file, xsrf = xsrf, category = category)
}

#' Internal helper for DartConnect JSON POST requests
#' @keywords internal
dc_post_json <- function(path, body = list(), session = NULL, referer = NULL) {
  if (is.null(session)) session <- dc_session()
  if (is.null(referer)) referer <- paste0(DC_TV_BASE, "/events/", session[["category"]])

  resp <- httr2::request(paste0(DC_TV_BASE, path)) |>
    httr2::req_user_agent(DEFAULT_USER_AGENT) |>
    httr2::req_headers(
      "Accept" = "application/json",
      "X-Requested-With" = "XMLHttpRequest",
      "X-XSRF-TOKEN" = session[["xsrf"]],
      "Referer" = referer
    ) |>
    httr2::req_options(
      cookiejar = session[["cookie_file"]],
      cookiefile = session[["cookie_file"]]
    ) |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(
      max_tries = 3,
      is_transient = \(r) httr2::resp_status(r) %in% c(429L, 500L, 502L, 503L, 504L),
      backoff = ~ 1.5 ^ .x
    ) |>
    httr2::req_error(is_error = \(r) FALSE) |>
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  if (status != 200L) {
    return(list(ok = FALSE, status = status, data = NULL))
  }
  txt <- httr2::resp_body_string(resp)
  parsed <- tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = FALSE),
    error = function(e) NULL
  )
  list(ok = !is.null(parsed), status = status, data = parsed)
}

#' Fetch available archived event counts by year on DartConnect
#'
#' @param category DartConnect category (`"pdc"` or `"wdf"`).
#' @param session Optional session object from [dc_session()].
#' @return A tibble with columns `year` and `count`.
#' @export
dc_archive_counts <- function(category = "pdc", session = NULL) {
  if (is.null(session)) session <- dc_session(category)
  res <- dc_post_json(paste0("/api/events/", category, "/archive/count"), list(), session = session)
  if (!res[["ok"]] || length(res[["data"]]) == 0L) {
    return(tibble::tibble(year = integer(), count = integer()))
  }
  dplyr::bind_rows(lapply(res[["data"]], function(x) {
    tibble::tibble(
      year = safe_int(x[["years"]]),
      count = safe_int(x[["count"]])
    )
  }))
}

#' Fetch archived events for one or more years from DartConnect
#'
#' @param years Integer vector of years (e.g., `2023:2026`).
#' @param category DartConnect category (`"pdc"` or `"wdf"`).
#' @param session Optional session object from [dc_session()].
#' @param page_size Number of events per page (default 100).
#' @param delay Polite delay in seconds between page requests.
#' @return A tibble of events with `event_id`, `title`, `year`, `start_date`,
#'   `country`, `avg_ppr`, `tier`, `category`.
#' @export
dc_archive_events <- function(years = 2023:2026,
                              category = "pdc",
                              session = NULL,
                              page_size = 100L,
                              delay = 0.15) {
  if (is.null(session)) session <- dc_session(category)
  rows <- list()

  for (yr in years) {
    offset <- 0L
    repeat {
      res <- dc_post_json(
        paste0("/api/events/", category, "/archive"),
        list(year = as.integer(yr), offset = offset, limit = as.integer(page_size)),
        session = session
      )
      if (!res[["ok"]] || length(res[["data"]]) == 0L) break

      batch <- res[["data"]]
      rows[[length(rows) + 1L]] <- dplyr::bind_rows(lapply(batch, function(e) {
        title <- as.character(e[["dctv_title"]] %||% e[["name"]] %||% "")
        sd_raw <- as.character(e[["start_date"]] %||% "")
        tibble::tibble(
          event_id = as.character(e[["id"]] %||% NA_character_),
          title = title,
          year = safe_int(e[["year"]] %||% yr),
          start_date = suppressWarnings(as.Date(substr(sd_raw, 1, 10))),
          country = as.character(e[["country_code"]] %||% NA_character_),
          avg_ppr = safe_num(e[["avg_ppr"]]),
          tier = classify_tour_tier(title),
          category = category
        )
      }))

      if (length(batch) < page_size) break
      offset <- offset + page_size
      if (delay > 0) Sys.sleep(delay)
    }
  }

  if (length(rows) == 0L) {
    return(tibble::tibble(
      event_id = character(), title = character(), year = integer(),
      start_date = as.Date(character()), country = character(),
      avg_ppr = numeric(), tier = character(), category = character()
    ))
  }
  dplyr::distinct(dplyr::bind_rows(rows), event_id, .keep_all = TRUE)
}

#' Fetch events belonging to a DartConnect series group (e.g. Players Championship)
#'
#' Calls `POST https://tv.dartconnect.com/api/events/{category}/group` for
#' series groups such as `"players-championship"`, `"challenge-tour"`,
#' `"development-tour"`, and `"womens-series"`, returning exact event IDs and
#' dates.
#'
#' @param group Group key (`"players-championship"`, `"challenge-tour"`,
#'   `"development-tour"`, `"womens-series"`).
#' @param season Integer season year (default `2026L`).
#' @param category DartConnect category (default `"pdc"`).
#' @param session Optional session object from [dc_session()].
#' @return A tibble of events with `event_id`, `title`, `year`, `start_date`,
#'   `country`, `avg_ppr`, `tier`, `category`.
#' @export
dc_group_events <- function(group = "players-championship",
                            season = 2026L,
                            category = "pdc",
                            session = NULL) {
  if (is.null(session)) session <- dc_session(category)
  res <- dc_post_json(
    paste0("/api/events/", category, "/group"),
    list(key = group, group = group, season = as.integer(season)),
    session = session
  )
  empty_ev <- tibble::tibble(
    event_id = character(), title = character(), year = integer(),
    start_date = as.Date(character()), country = character(),
    avg_ppr = numeric(), tier = character(), category = character()
  )
  if (!res[["ok"]] || !is.list(res[["data"]])) return(empty_ev)

  evs <- c(
    res[["data"]][["archivedEvents"]] %||% list(),
    res[["data"]][["recentEvents"]] %||% list(),
    res[["data"]][["liveEvents"]] %||% list()
  )
  if (length(evs) == 0L) return(empty_ev)

  dplyr::bind_rows(lapply(evs, function(e) {
    title <- as.character(e[["dctv_title"]] %||% e[["name"]] %||% "")
    sd_raw <- as.character(e[["start_date"]] %||% e[["expiration_date"]] %||% "")
    tibble::tibble(
      event_id = as.character(e[["id"]] %||% NA_character_),
      title = title,
      year = safe_int(e[["year"]] %||% season),
      start_date = suppressWarnings(as.Date(substr(sd_raw, 1, 10))),
      country = as.character(e[["country_code"]] %||% NA_character_),
      avg_ppr = safe_num(e[["avg_ppr"]]),
      tier = classify_tour_tier(title),
      category = category
    )
  })) |>
    dplyr::distinct(event_id, .keep_all = TRUE)
}

#' Generate known PDC ProTour / Series DartConnect event IDs
#'
#' DartConnect groups recurring PDC series (Players Championship, Challenge Tour,
#' Development Tour, Women's Series) into `eventGroups` with deterministic event
#' slugs like `pdcpc26e01`, `pdcct26e01`, `pdcdt26e01`, `pdcws26e01`.
#'
#' @param years Integer vector of years (e.g., `2023:2026`).
#' @param series Character vector of series codes: `"pc"` (Players Championship),
#'   `"ct"` (Challenge Tour), `"dt"` (Development Tour), `"ws"` (Women's Series).
#' @return A tibble with `event_id`, `series`, `year`, `event_num`, `tier`.
#' @export
dc_known_pdc_series_ids <- function(years = 2023:2026,
                                    series = c("pc", "ct", "dt", "ws")) {
  max_events <- c(pc = 34L, ct = 24L, dt = 24L, ws = 24L)
  tier_map <- c(
    pc = "players_championship",
    ct = "challenge_tour",
    dt = "development_tour",
    ws = "womens_series"
  )
  out <- list()
  for (yr in years) {
    yy <- sprintf("%02d", yr %% 100L)
    for (s in series) {
      nums <- seq_len(max_events[[s]])
      out[[length(out) + 1L]] <- tibble::tibble(
        event_id = sprintf("pdc%s%se%02d", s, yy, nums),
        series = s,
        year = as.integer(yr),
        event_num = nums,
        tier = unname(tier_map[[s]])
      )
    }
  }
  dplyr::bind_rows(out)
}

#' Fetch all completed matches for a DartConnect event
#'
#' Calls `POST https://tv.dartconnect.com/api/event/{event_id}/matches` and
#' extracts completed match records including permanent player IDs, leg scores,
#' 3-dart averages, round codes, and recap match IDs (`match_id`).
#'
#' @param event_id DartConnect tournament/event ID (e.g., `"pdcpc26e01"`).
#' @param session Optional session object from [dc_session()].
#' @return A tibble of completed matches (0 rows if event not found or empty).
#' @export
dc_event_matches <- function(event_id, session = NULL) {
  if (is.null(session)) session <- dc_session("pdc")
  res <- dc_post_json(
    paste0("/api/event/", event_id, "/matches"),
    list(),
    session = session,
    referer = paste0(DC_TV_BASE, "/event/", event_id, "/matches")
  )
  empty_tbl <- tibble::tibble(
    event_id = character(), match_id = character(), event_label = character(),
    round = character(), round_order = integer(),
    p1_name = character(), p1_key = character(), p1_id = character(), p1_country = character(),
    p1_legs = integer(), p1_avg = numeric(),
    p2_name = character(), p2_key = character(), p2_id = character(), p2_country = character(),
    p2_legs = integer(), p2_avg = numeric(),
    winner_index = integer()
  )
  if (!res[["ok"]]) return(empty_tbl)

  payload <- res[["data"]][["payload"]]
  comp <- if (is.list(payload)) payload[["completed"]] else NULL
  if (is.null(comp) || length(comp) == 0L) return(empty_tbl)

  dplyr::bind_rows(lapply(comp, function(m) {
    p1_raw <- as.character(m[["hc"]] %||% m[["hcf"]] %||% "")
    p2_raw <- as.character(m[["ac"]] %||% m[["acf"]] %||% "")
    p1 <- normalize_player_name(p1_raw)
    p2 <- normalize_player_name(p2_raw)
    p1_avg <- safe_num(m[["hp5"]])
    p2_avg <- safe_num(m[["ap5"]])
    if (!is.na(p1_avg) && p1_avg <= 0) p1_avg <- NA_real_
    if (!is.na(p2_avg) && p2_avg <= 0) p2_avg <- NA_real_

    tibble::tibble(
      event_id = as.character(event_id),
      match_id = as.character(m[["mi"]] %||% NA_character_),
      event_label = as.character(m[["el"]] %||% NA_character_),
      round = as.character(m[["r"]] %||% NA_character_),
      round_order = safe_int(m[["ro"]]),
      p1_name = p1,
      p1_key = make_player_key(p1),
      p1_id = as.character(m[["hmi"]] %||% m[["hci"]] %||% NA_character_),
      p1_country = as.character(m[["hic"]] %||% NA_character_),
      p1_legs = safe_int(m[["hs"]]),
      p1_avg = p1_avg,
      p2_name = p2,
      p2_key = make_player_key(p2),
      p2_id = as.character(m[["ami"]] %||% m[["aci"]] %||% NA_character_),
      p2_country = as.character(m[["aic"]] %||% NA_character_),
      p2_legs = safe_int(m[["as"]]),
      p2_avg = p2_avg,
      winner_index = safe_int(m[["wo"]])
    )
  }))
}

#' Fetch and parse visit-by-visit play-by-play for a single DartConnect match
#'
#' Scrapes `https://recap.dartconnect.com/games/{match_id}` (Inertia JSON) and
#' returns both leg-level summaries (`legs`) and visit-by-visit 3-dart turn logs
#' (`visits`), including throw-first indicators, remaining scores, checkout
#' attempts, and darts used on winning doubles (`DO (1)`, `DO (2)`, `DO (3)`).
#'
#' @param match_id DartConnect recap match ID (`mi` from [dc_event_matches()]).
#' @return A list with `match_info` (1-row tibble), `legs` (tibble), and
#'   `visits` (tibble), or `NULL` if unavailable.
#' @export
dc_match_pbp <- function(match_id) {
  url <- paste0(DC_RECAP_BASE, "/games/", match_id)
  resp <- http_get_retry(url, timeout = 25, max_tries = 3)
  if (httr2::resp_status(resp) != 200L) return(NULL)

  obj <- extract_inertia_json(httr2::resp_body_string(resp))
  if (is.null(obj) || is.null(obj[["props"]])) return(NULL)
  parse_dc_games_payload(obj[["props"]], match_id = match_id)
}

#' Parse DartConnect Games/Show Inertia props into legs and visits tibbles
#'
#' Pure parser separated from HTTP fetching for easy unit testing on fixtures.
#'
#' @param props Parsed `props` list from `recap.dartconnect.com/games/{id}`.
#' @param match_id Optional fallback match ID string.
#' @return A list with `match_info`, `legs`, and `visits`.
#' @export
parse_dc_games_payload <- function(props, match_id = NA_character_) {
  mi <- props[["matchInfo"]] %||% list()
  mid <- as.character(mi[["id"]] %||% match_id)
  tour_id <- as.character(mi[["tournament_id"]] %||% NA_character_)
  comp_title <- as.character(mi[["competition_title"]] %||% NA_character_)
  ev_title <- as.character(mi[["event_title"]] %||% NA_character_)
  tm <- mi[["tournament_match"]] %||% list()
  start_time <- as.character(tm[["start_time"]] %||% mi[["start_time"]] %||% NA_character_)

  segs <- props[["segments"]]
  if (is.null(segs) || length(segs) == 0L) {
    return(list(match_info = tibble::tibble(match_id = mid), legs = tibble::tibble(), visits = tibble::tibble()))
  }

  # Flatten segments -> sets -> legs
  raw_legs <- list()
  for (seg_item in segs) {
    if (!is.list(seg_item)) next
    for (set_item in seg_item) {
      if (!is.list(set_item)) next
      # set_item is usually a list of leg dicts
      if (!is.null(set_item[["turns"]]) || !is.null(set_item[["game_name"]])) {
        raw_legs[[length(raw_legs) + 1L]] <- set_item
      } else {
        for (lg in set_item) {
          if (is.list(lg)) raw_legs[[length(raw_legs) + 1L]] <- lg
        }
      }
    }
  }

  # Pre-allocate atomic vectors for speed (~20x faster than per-visit tibble())
  n_raw <- length(raw_legs)
  if (n_raw == 0L) {
    return(list(match_info = tibble::tibble(match_id = mid, n_legs = 0L),
                legs = tibble::tibble(), visits = tibble::tibble()))
  }

  # Estimate max visits across match (~24 visits per leg)
  est_v <- n_raw * 28L
  v_leg <- integer(est_v); v_set <- integer(est_v); v_turn <- integer(est_v)
  v_side <- character(est_v); v_pname <- character(est_v); v_pkey <- character(est_v)
  v_start <- logical(est_v); v_sbef <- integer(est_v); v_tscore <- integer(est_v)
  v_saft <- integer(est_v); v_not <- character(est_v); v_cod <- integer(est_v)
  v_darts <- integer(est_v); v_isco <- logical(est_v); v_isatt <- logical(est_v)
  v_180 <- logical(est_v); v_140 <- logical(est_v); v_100 <- logical(est_v)
  v_bust <- logical(est_v)
  vi <- 0L

  l_idx <- integer(n_raw); l_set <- integer(n_raw); l_num <- integer(n_raw)
  l_gname <- character(n_raw); l_p1n <- character(n_raw); l_p1k <- character(n_raw)
  l_p2n <- character(n_raw); l_p2k <- character(n_raw); l_sside <- character(n_raw)
  l_wside <- character(n_raw); l_hold <- logical(n_raw); l_p1ppr <- numeric(n_raw)
  l_p2ppr <- numeric(n_raw); l_p1d <- integer(n_raw); l_p2d <- integer(n_raw)
  l_p1r <- integer(n_raw); l_p2r <- integer(n_raw); l_wd <- integer(n_raw)
  l_9d <- logical(n_raw); l_dur <- character(n_raw)
  leg_counter <- 0L

  # Cache normalized names per match (same 2 players across all legs!)
  home_nm_cache <- NA_character_; home_key_cache <- NA_character_
  away_nm_cache <- NA_character_; away_key_cache <- NA_character_

  for (lg in raw_legs) {
    game_name <- as.character(lg[["game_name"]] %||% "")
    if (!grepl("501", game_name, fixed = TRUE)) next
    leg_counter <- leg_counter + 1L

    set_idx <- safe_int(lg[["set_index"]] %||% 1L)
    leg_num <- safe_int(lg[["set_game_number"]] %||% leg_counter)
    win_idx <- safe_int(lg[["winner_index"]])
    start_idx <- safe_int(lg[["starting_opponent_index"]])
    home_stat <- lg[["home"]] %||% list()
    away_stat <- lg[["away"]] %||% list()
    turns <- lg[["turns"]] %||% list()

    if (is.na(home_nm_cache) && length(turns) > 0L) {
      t1 <- turns[[1]]
      if (is.list(t1[["home"]]) && !is.null(t1[["home"]][["name"]])) {
        home_nm_cache <- normalize_player_name(t1[["home"]][["name"]])
        home_key_cache <- make_player_key(home_nm_cache)
      }
      if (is.list(t1[["away"]]) && !is.null(t1[["away"]][["name"]])) {
        away_nm_cache <- normalize_player_name(t1[["away"]][["name"]])
        away_key_cache <- make_player_key(away_nm_cache)
      }
    }
    p1_nm <- if (!is.na(home_nm_cache)) home_nm_cache else normalize_player_name(mi[["home_label"]] %||% NA_character_)
    p1_k  <- if (!is.na(home_key_cache)) home_key_cache else make_player_key(p1_nm)
    p2_nm <- if (!is.na(away_nm_cache)) away_nm_cache else normalize_player_name(mi[["away_label"]] %||% NA_character_)
    p2_k  <- if (!is.na(away_key_cache)) away_key_cache else make_player_key(p2_nm)

    home_darts <- safe_int(home_stat[["darts_thrown"]])
    away_darts <- safe_int(away_stat[["darts_thrown"]])
    win_darts <- if (!is.na(win_idx) && win_idx == 0L) home_darts else if (!is.na(win_idx) && win_idx == 1L) away_darts else NA_integer_

    l_idx[leg_counter] <- leg_counter
    l_set[leg_counter] <- set_idx
    l_num[leg_counter] <- leg_num
    l_gname[leg_counter] <- game_name
    l_p1n[leg_counter] <- p1_nm; l_p1k[leg_counter] <- p1_k
    l_p2n[leg_counter] <- p2_nm; l_p2k[leg_counter] <- p2_k
    l_sside[leg_counter] <- if (is.na(start_idx)) NA_character_ else if (start_idx == 0L) "home" else "away"
    l_wside[leg_counter] <- if (is.na(win_idx)) NA_character_ else if (win_idx == 0L) "home" else "away"
    l_hold[leg_counter] <- !is.na(start_idx) && !is.na(win_idx) && (start_idx == win_idx)
    l_p1ppr[leg_counter] <- safe_num(home_stat[["ppr"]])
    l_p2ppr[leg_counter] <- safe_num(away_stat[["ppr"]])
    l_p1d[leg_counter] <- home_darts; l_p2d[leg_counter] <- away_darts
    l_p1r[leg_counter] <- safe_int(home_stat[["ending_points"]])
    l_p2r[leg_counter] <- safe_int(away_stat[["ending_points"]])
    l_wd[leg_counter] <- win_darts
    l_9d[leg_counter] <- isTRUE(lg[["is_nine_darter"]])
    l_dur[leg_counter] <- as.character(lg[["duration"]] %||% NA_character_)

    if (length(turns) > 0L) {
      prev_h <- 501L; prev_a <- 501L
      for (ti in seq_along(turns)) {
        trn <- turns[[ti]]
        for (si in 1:2) {
          side <- if (si == 1L) "home" else "away"
          s_obj <- trn[[side]]
          if (!is.list(s_obj)) next
          t_score <- safe_int(s_obj[["turn_score"]])
          c_score <- safe_int(s_obj[["current_score"]])
          if (is.na(t_score) && is.na(c_score)) next

          s_before <- if (si == 1L) prev_h else prev_a
          if (!is.na(c_score)) {
            if (si == 1L) prev_h <- c_score else prev_a <- c_score
          }

          notable_raw <- s_obj[["notable"]]
          notable_chr <- if (is.null(notable_raw)) NA_character_ else as.character(notable_raw)
          is_co <- !is.na(c_score) && c_score == 0L
          co_darts <- NA_integer_
          if (is_co && !is.na(notable_chr)) {
            if (grepl("(1)", notable_chr, fixed = TRUE)) co_darts <- 1L
            else if (grepl("(2)", notable_chr, fixed = TRUE)) co_darts <- 2L
            else if (grepl("(3)", notable_chr, fixed = TRUE)) co_darts <- 3L
          }
          vi <- vi + 1L
          v_leg[vi] <- leg_counter; v_set[vi] <- set_idx; v_turn[vi] <- ti
          v_side[vi] <- side
          v_pname[vi] <- if (si == 1L) p1_nm else p2_nm
          v_pkey[vi] <- if (si == 1L) p1_k else p2_k
          v_start[vi] <- isTRUE(s_obj[["is_starting_opponent"]])
          v_sbef[vi] <- s_before; v_tscore[vi] <- t_score; v_saft[vi] <- c_score
          v_not[vi] <- notable_chr; v_cod[vi] <- co_darts
          v_darts[vi] <- if (is_co && !is.na(co_darts)) co_darts else 3L
          v_isco[vi] <- is_co
          v_isatt[vi] <- !is.na(s_before) && s_before <= 170L && !(s_before %in% BOGEY_SCORES)
          v_180[vi] <- !is.na(t_score) && t_score == 180L
          v_140[vi] <- !is.na(t_score) && t_score >= 140L
          v_100[vi] <- !is.na(t_score) && t_score >= 100L
          v_bust[vi] <- !is.na(t_score) && t_score == 0L && !is.na(s_before) && !is.na(c_score) && (s_before == c_score) && s_before <= 180L
        }
      }
    }
  }

  legs_tbl <- if (leg_counter > 0L) {
    idx <- seq_len(leg_counter)
    tibble::tibble(
      match_id = rep(mid, leg_counter),
      tournament_id = rep(tour_id, leg_counter),
      leg_index = l_idx[idx], set_index = l_set[idx], set_leg_num = l_num[idx],
      game_name = l_gname[idx],
      p1_name = l_p1n[idx], p1_key = l_p1k[idx],
      p2_name = l_p2n[idx], p2_key = l_p2k[idx],
      starting_side = l_sside[idx], winner_side = l_wside[idx], is_hold = l_hold[idx],
      p1_ppr = l_p1ppr[idx], p2_ppr = l_p2ppr[idx],
      p1_darts = l_p1d[idx], p2_darts = l_p2d[idx],
      p1_rem = l_p1r[idx], p2_rem = l_p2r[idx],
      winner_darts = l_wd[idx], is_nine_darter = l_9d[idx], duration = l_dur[idx]
    )
  } else tibble::tibble()

  visits_tbl <- if (vi > 0L) {
    idx <- seq_len(vi)
    tibble::tibble(
      match_id = rep(mid, vi),
      leg_index = v_leg[idx], set_index = v_set[idx], turn_index = v_turn[idx],
      side = v_side[idx], player_name = v_pname[idx], player_key = v_pkey[idx],
      is_starter = v_start[idx], score_before = v_sbef[idx],
      turn_score = v_tscore[idx], score_after = v_saft[idx],
      notable = v_not[idx], checkout_darts = v_cod[idx],
      darts_in_visit = v_darts[idx], is_checkout = v_isco[idx],
      is_checkout_attempt = v_isatt[idx], is_180 = v_180[idx],
      is_140_plus = v_140[idx], is_100_plus = v_100[idx], is_bust = v_bust[idx]
    )
  } else tibble::tibble()

  match_info <- tibble::tibble(
    match_id = mid,
    tournament_id = tour_id,
    competition_title = comp_title,
    event_title = ev_title,
    start_time = start_time,
    n_legs = leg_counter
  )

  list(match_info = match_info, legs = legs_tbl, visits = visits_tbl)
}

#' Batch-fetch DartConnect visit-by-visit PBP with polite concurrency and caching
#'
#' Uses `httr2::req_perform_parallel()` in chunks to scrape
#' `recap.dartconnect.com/games/{match_id}` cleanly and resumably.
#'
#' @param match_ids Character vector of unique DartConnect recap match IDs.
#' @param chunk_size Number of matches per parallel chunk (default `100L`).
#' @param max_active Maximum concurrent connections (default `10L`, polite).
#' @param pause_sec Delay in seconds between chunks (default `0.5`).
#' @param verbose Logical; print progress updates.
#' @return A list with `legs` (tibble) and `visits` (tibble).
#' @export
dc_fetch_pbp_batch <- function(match_ids,
                               chunk_size = 100L,
                               max_active = 10L,
                               pause_sec = 0.5,
                               verbose = TRUE) {
  ids <- unique(stats::na.omit(as.character(match_ids)))
  ids <- ids[nzchar(ids)]
  n_total <- length(ids)
  if (n_total == 0L) {
    return(list(legs = tibble::tibble(), visits = tibble::tibble()))
  }

  all_legs <- list()
  all_visits <- list()
  n_chunks <- ceiling(n_total / chunk_size)
  n_ok <- 0L

  for (ci in seq_len(n_chunks)) {
    idx_start <- (ci - 1L) * chunk_size + 1L
    idx_end <- min(ci * chunk_size, n_total)
    batch_ids <- ids[idx_start:idx_end]

    reqs <- lapply(batch_ids, function(mid) {
      httr2::request(paste0(DC_RECAP_BASE, "/games/", mid)) |>
        httr2::req_user_agent(DEFAULT_USER_AGENT) |>
        httr2::req_timeout(25) |>
        httr2::req_error(is_error = \(r) FALSE)
    })

    resps <- httr2::req_perform_parallel(
      reqs,
      max_active = max_active,
      on_error = "continue",
      progress = FALSE
    )

    chunk_legs <- list()
    chunk_visits <- list()

    for (k in seq_along(resps)) {
      resp <- resps[[k]]
      if (inherits(resp, "error") || !inherits(resp, "httr2_response")) next
      if (httr2::resp_status(resp) != 200L) next
      txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
      obj <- tryCatch(extract_inertia_json(txt), error = function(e) NULL)
      if (is.null(obj) || is.null(obj[["props"]])) next
      parsed <- tryCatch(
        parse_dc_games_payload(obj[["props"]], match_id = batch_ids[k]),
        error = function(e) NULL
      )
      if (is.null(parsed)) next
      if (nrow(parsed$legs) > 0L) {
        chunk_legs[[length(chunk_legs) + 1L]] <- parsed$legs
        n_ok <- n_ok + 1L
      }
      if (nrow(parsed$visits) > 0L) {
        chunk_visits[[length(chunk_visits) + 1L]] <- parsed$visits
      }
    }

    if (length(chunk_legs) > 0L) all_legs[[length(all_legs) + 1L]] <- dplyr::bind_rows(chunk_legs)
    if (length(chunk_visits) > 0L) all_visits[[length(all_visits) + 1L]] <- dplyr::bind_rows(chunk_visits)

    if (verbose && (ci == 1L || ci %% 5L == 0L || ci == n_chunks)) {
      cli::cli_alert_info("PBP chunk {ci}/{n_chunks} ({idx_end}/{n_total} IDs, {n_ok} parsed)")
    }
    if (pause_sec > 0 && ci < n_chunks) Sys.sleep(pause_sec)
  }

  list(
    legs = if (length(all_legs) > 0L) dplyr::bind_rows(all_legs) else tibble::tibble(),
    visits = if (length(all_visits) > 0L) dplyr::bind_rows(all_visits) else tibble::tibble()
  )
}

