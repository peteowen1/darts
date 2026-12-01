#' Betfair Historical Data API Client & Darts Closing-Line Parser
#'
#' Programmatically queries and downloads Betfair Historical Data packages that
#' have already been unlocked in your Betfair `My Data` account (including the
#' free Basic tier for `"Other Sports"`, which contains Darts `eventTypeId = 3503`),
#' and parses compressed `.bz2` / `.tar` market streams into pre-off Exchange
#' closing prices for strictly internal backtesting and model diagnostics.
#'
#' @details
#' Per Betfair Historical Data Terms & Conditions, downloaded files and derived
#' closing-line tables are for personal/internal research use only and must not
#' be redistributed or published publicly.
#'
#' @name betfair-historic
NULL

#' Resolve Betfair Historical Data session token (`ssoid`)
#' @keywords internal
bf_get_ssoid <- function(ssoid = NULL) {
  tok <- if (!is.null(ssoid) && nzchar(ssoid)) ssoid else Sys.getenv("BETFAIR_SSOID", unset = "")
  tok <- trimws(tok)
  if (!nzchar(tok)) {
    cli::cli_abort(c(
      "Missing Betfair session token (`BETFAIR_SSOID`).",
      "i" = "Copy your `ssoid` cookie from DevTools while logged into historicdata.betfair.com.au,",
      "i" = "then set `$env:BETFAIR_SSOID = '<token>'` in PowerShell or `BETFAIR_SSOID=<token>` in `~/.Renviron`."
    ))
  }
  tok
}

#' List purchased/unlocked Betfair Historical Data packages (`GetMyData`)
#'
#' @param ssoid Betfair session token. Defaults to `Sys.getenv("BETFAIR_SSOID")`.
#' @param base_url Historical Data API root (default `"https://historicdata.betfair.com.au/api"`).
#' @return A tibble of available sport/plan/month packages in your account.
#' @export
bf_historic_my_data <- function(ssoid = NULL,
                                base_url = "https://historicdata.betfair.com.au/api") {
  tok <- bf_get_ssoid(ssoid)
  url <- paste0(sub("/+$", "", base_url), "/GetMyData")
  resp <- httr2::request(url) |>
    httr2::req_method("GET") |>
    httr2::req_headers("ssoid" = tok, "Accept" = "application/json") |>
    httr2::req_timeout(30) |>
    httr2::req_error(is_error = \(r) FALSE) |>
    httr2::req_perform()

  sc <- httr2::resp_status(resp)
  if (sc != 200L) {
    cli::cli_abort("Betfair GetMyData failed (HTTP {sc}): {httr2::resp_body_string(resp)}")
  }
  parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp), flatten = TRUE)
  if (is.data.frame(parsed)) tibble::as_tibble(parsed) else tibble::tibble()
}

#' Query available filter options (`GetCollectionOptions`) for a Betfair date range
#'
#' Useful for discovering exact `marketTypesCollection` names (e.g. Darts-only
#' market types such as `MOST_180S`, `HIGHEST_CHECKOUT`, `TOTAL_180S`) so you
#' can pre-filter `Other Sports` to Darts `eventId`s before downloading.
#'
#' @param from_date,to_date Date or `YYYY-MM-DD` strings.
#' @param sport Package sport name (default `"Other Sports"`).
#' @param plan Package tier name (default `"Basic Plan"`).
#' @param ssoid Betfair session token. Defaults to `Sys.getenv("BETFAIR_SSOID")`.
#' @param base_url Historical Data API root.
#' @return Named list returned by Betfair (`marketTypesCollection`, `countriesCollection`, `fileTypeCollection`).
#' @export
bf_historic_collection_options <- function(from_date = "2025-12-01",
                                           to_date = "2025-12-31",
                                           sport = "Other Sports",
                                           plan = "Basic Plan",
                                           ssoid = NULL,
                                           base_url = "https://historicdata.betfair.com.au/api") {
  tok <- bf_get_ssoid(ssoid)
  d_start <- as.Date(from_date)
  d_end   <- as.Date(to_date)
  body <- list(
    sport = sport,
    plan = plan,
    fromDay = as.integer(format(d_start, "%d")),
    fromMonth = as.integer(format(d_start, "%m")),
    fromYear = as.integer(format(d_start, "%Y")),
    toDay = as.integer(format(d_end, "%d")),
    toMonth = as.integer(format(d_end, "%m")),
    toYear = as.integer(format(d_end, "%Y")),
    eventId = NULL,
    eventName = NULL,
    marketTypesCollection = list(),
    countriesCollection = list(),
    fileTypeCollection = list("M")
  )
  # Betfair uses GetCollectionOptions (singular); fall back to plural if needed
  for (ep in c("GetCollectionOptions", "GetCollectionsOptions")) {
    url <- paste0(sub("/+$", "", base_url), "/", ep)
    resp <- httr2::request(url) |>
      httr2::req_method("POST") |>
      httr2::req_headers(
        "ssoid" = tok,
        "Content-Type" = "application/json",
        "Accept" = "application/json"
      ) |>
      httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
      httr2::req_timeout(60) |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) == 200L) {
      return(jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE))
    }
  }
  cli::cli_abort("Betfair GetCollectionOptions failed (HTTP {httr2::resp_status(resp)}).")
}

#' Extract Betfair event IDs from historical file paths
#' @param file_paths Character vector of paths like `"/xds_nfs/hdfs_supreme/BASIC/2025/Dec/15/33912345/1.234567.bz2"`.
#' @return Character vector of event IDs (same length as `file_paths`).
#' @export
bf_extract_event_ids <- function(file_paths) {
  vapply(file_paths, function(fp) {
    parts <- strsplit(sub("^/+", "", fp), "/", fixed = TRUE)[[1]]
    if (length(parts) >= 2L) parts[length(parts) - 1L] else NA_character_
  }, character(1), USE.NAMES = FALSE)
}

#' Query Betfair Historical Data file paths (`DownloadListOfFiles`)
#'
#' Automatically splits multi-month date ranges into monthly requests to avoid
#' Betfair API timeouts.
#'
#' @param from_date,to_date Date or `YYYY-MM-DD` strings defining the date range.
#' @param sport Package sport name (default `"Other Sports"`, where Darts lives).
#' @param plan Package tier name (default `"Basic Plan"`).
#' @param market_types Character vector of market types (default `c("MATCH_ODDS", "SET_BETTING")`).
#' @param file_types Character vector of file types (default `"M"` for Market files only).
#' @param countries Optional character vector of ISO country codes (default `character()`).
#' @param event_id Optional scalar event ID filter.
#' @param event_name Optional scalar event name substring filter.
#' @param ssoid Betfair session token. Defaults to `Sys.getenv("BETFAIR_SSOID")`.
#' @param base_url Historical Data API root.
#' @param delay Polite delay between monthly queries (seconds).
#' @return Character vector of unique Betfair internal file paths.
#' @export
bf_historic_list_files <- function(from_date,
                                   to_date,
                                   sport = "Other Sports",
                                   plan = "Basic Plan",
                                   market_types = c("MATCH_ODDS", "SET_BETTING"),
                                   file_types = "M",
                                   countries = character(),
                                   event_id = NULL,
                                   event_name = NULL,
                                   ssoid = NULL,
                                   base_url = "https://historicdata.betfair.com.au/api",
                                   delay = 0.25) {
  tok <- bf_get_ssoid(ssoid)
  d_start <- as.Date(from_date)
  d_end   <- as.Date(to_date)
  if (is.na(d_start) || is.na(d_end) || d_start > d_end) {
    cli::cli_abort("Invalid date range: {from_date} to {to_date}.")
  }

  # Build monthly windows
  month_starts <- seq(as.Date(format(d_start, "%Y-%m-01")),
                      as.Date(format(d_end, "%Y-%m-01")),
                      by = "1 month")
  url <- paste0(sub("/+$", "", base_url), "/DownloadListOfFiles")

  all_files <- character()
  for (ms in month_starts) {
    ms <- as.Date(ms, origin = "1970-01-01")
    next_m <- seq(ms, by = "1 month", length.out = 2L)[2L]
    me <- min(next_m - 1L, d_end)
    w_start <- max(ms, d_start)

    body <- list(
      sport = sport,
      plan = plan,
      fromDay = as.integer(format(w_start, "%d")),
      fromMonth = as.integer(format(w_start, "%m")),
      fromYear = as.integer(format(w_start, "%Y")),
      toDay = as.integer(format(me, "%d")),
      toMonth = as.integer(format(me, "%m")),
      toYear = as.integer(format(me, "%Y")),
      eventId = event_id,
      eventName = event_name,
      marketTypesCollection = as.list(market_types),
      countriesCollection = as.list(countries),
      fileTypeCollection = as.list(file_types)
    )

    resp <- httr2::request(url) |>
      httr2::req_method("POST") |>
      httr2::req_headers(
        "ssoid" = tok,
        "Content-Type" = "application/json",
        "Accept" = "application/json"
      ) |>
      httr2::req_body_json(body, auto_unbox = TRUE, null = "null") |>
      httr2::req_timeout(60) |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform()

    sc <- httr2::resp_status(resp)
    if (sc != 200L) {
      cli::cli_warn("DownloadListOfFiles HTTP {sc} for {w_start}..{me}: {substr(httr2::resp_body_string(resp), 1, 200)}")
    } else {
      txt <- httr2::resp_body_string(resp)
      fl <- tryCatch(jsonlite::fromJSON(txt), error = function(e) character())
      if (is.character(fl) && length(fl) > 0L) {
        all_files <- c(all_files, fl)
      }
    }
    if (delay > 0) Sys.sleep(delay)
  }

  unique(all_files)
}

#' Download Betfair Historical Data `.bz2` market files in parallel
#'
#' Downloads files listed by [bf_historic_list_files()] into `dest_dir`, skipping
#' files already cached locally. Optionally filters on-the-fly to Darts
#' (`eventTypeId == "3503"`) and deletes non-darts `.bz2` files immediately to
#' save disk space.
#'
#' @param file_paths Character vector of Betfair file paths from [bf_historic_list_files()].
#' @param dest_dir Local directory to save downloaded `.bz2` files.
#' @param darts_only Logical; if `TRUE` (default), inspects each downloaded `.bz2`
#'   and keeps only Darts (`eventTypeId == "3503"`), writing a small marker list
#'   of already-checked non-darts paths so they are never re-downloaded.
#' @param ssoid Betfair session token. Defaults to `Sys.getenv("BETFAIR_SSOID")`.
#' @param base_url Historical Data API root.
#' @param max_active Concurrent downloads (default `6L`; keep moderate for Betfair rate limits).
#' @param chunk_size Files per parallel batch (default `60L`).
#' @param chunk_delay Pause between batches in seconds (default `0.4`).
#' @return Character vector of local `.bz2` file paths retained in `dest_dir`.
#' @export
bf_historic_download_files <- function(file_paths,
                                       dest_dir = "data-raw/raw/betfair_historic",
                                       darts_only = TRUE,
                                       ssoid = NULL,
                                       base_url = "https://historicdata.betfair.com.au/api",
                                       max_active = 6L,
                                       chunk_size = 60L,
                                       chunk_delay = 0.4) {
  tok <- bf_get_ssoid(ssoid)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  skip_log <- file.path(dest_dir, ".non_darts_seen.txt")
  seen_non_darts <- if (file.exists(skip_log)) readLines(skip_log, warn = FALSE) else character()

  # Map remote path -> flat safe local filename preserving event_id + market_id
  to_local_name <- function(fp) {
    parts <- strsplit(sub("^/+", "", fp), "/", fixed = TRUE)[[1]]
    if (length(parts) >= 2L) {
      paste0(parts[length(parts) - 1L], "_", parts[length(parts)])
    } else {
      basename(fp)
    }
  }
  local_names <- vapply(file_paths, to_local_name, character(1))
  local_paths <- file.path(dest_dir, local_names)

  need <- !file.exists(local_paths) & !(file_paths %in% seen_non_darts)
  todo_fp <- file_paths[need]
  todo_lp <- local_paths[need]

  if (length(todo_fp) > 0L) {
    dl_url <- paste0(sub("/+$", "", base_url), "/DownloadFile")
    n_chunks <- ceiling(length(todo_fp) / chunk_size)
    new_non_darts <- character()
    n_kept <- 0L
    t0 <- Sys.time()

    for (ci in seq_len(n_chunks)) {
      i1 <- (ci - 1L) * chunk_size + 1L
      i2 <- min(ci * chunk_size, length(todo_fp))
      fps <- todo_fp[i1:i2]
      lps <- todo_lp[i1:i2]

      reqs <- lapply(fps, function(fp) {
        httr2::request(dl_url) |>
          httr2::req_url_query(filePath = fp) |>
          httr2::req_headers("ssoid" = tok) |>
          httr2::req_timeout(30) |>
          httr2::req_error(is_error = \(r) FALSE)
      })

      resps <- httr2::req_perform_parallel(
        reqs,
        max_active = as.integer(max_active),
        on_error = "continue",
        progress = FALSE
      )

      for (k in seq_along(resps)) {
        r <- resps[[k]]
        if (inherits(r, "error") || httr2::resp_status(r) != 200L) next
        raw_bytes <- httr2::resp_body_raw(r)
        if (length(raw_bytes) < 20L) next
        writeBin(raw_bytes, lps[k])

        if (darts_only) {
          is_darts <- bf_bz2_is_event_type(lps[k], event_type_id = "3503")
          if (!is_darts) {
            unlink(lps[k])
            new_non_darts <- c(new_non_darts, fps[k])
          } else {
            n_kept <- n_kept + 1L
          }
        } else {
          n_kept <- n_kept + 1L
        }
      }

      if (length(new_non_darts) > 0L) {
        cat(new_non_darts, file = skip_log, sep = "\n", append = TRUE)
        new_non_darts <- character()
      }
      elap <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
      cli::cli_alert_info("Batch {ci}/{n_chunks}: checked {i2}/{length(todo_fp)} files | Darts kept={n_kept} ({elap}s)")
      if (chunk_delay > 0) Sys.sleep(chunk_delay)
    }
  }

  list.files(dest_dir, pattern = "\\.bz2$", full.names = TRUE, recursive = TRUE)
}

#' Fast check whether a Betfair `.bz2` market stream belongs to a given eventTypeId
#' @keywords internal
bf_bz2_is_event_type <- function(path, event_type_id = "3503") {
  con <- bzfile(path, open = "rt")
  on.exit(close(con), add = TRUE)
  first_lines <- tryCatch(readLines(con, n = 5L, warn = FALSE), error = function(e) character())
  if (length(first_lines) == 0L) return(FALSE)
  pat <- paste0('"eventTypeId"\\s*:\\s*"', event_type_id, '"')
  any(grepl(pat, first_lines, perl = TRUE))
}

#' Parse a single Betfair Historical Data `.bz2` market file into closing prices
#'
#' Extracts pre-off Exchange closing prices (the last traded price `ltp` before
#' `inPlay` turns `TRUE`), opening prices, and final settlement status (`WINNER` /
#' `LOSER`) for every runner in a Darts (`eventTypeId == "3503"`) market.
#'
#' @param path Path to a `.bz2` (or uncompressed JSON-lines) Betfair market file.
#' @param event_type_id Betfair eventTypeId filter (default `"3503"` for Darts;
#'   pass `NULL` to parse any sport).
#' @return A tibble with one row per runner, or `NULL` if filtered out / empty.
#' @export
bf_parse_market_bz2 <- function(path, event_type_id = "3503") {
  is_bz <- grepl("\\.bz2$", path, ignore.case = TRUE)
  con <- if (is_bz) bzfile(path, open = "rt") else file(path, open = "rt")
  on.exit(close(con), add = TRUE)

  lines <- tryCatch(readLines(con, warn = FALSE), error = function(e) character())
  if (length(lines) == 0L) return(NULL)

  if (!is.null(event_type_id)) {
    pat <- paste0('"eventTypeId"\\s*:\\s*"', event_type_id, '"')
    if (!any(grepl(pat, lines[seq_len(min(5L, length(lines)))], perl = TRUE))) {
      return(NULL)
    }
  }

  meta <- list(
    market_id = NA_character_,
    event_id = NA_character_,
    event_name = NA_character_,
    event_type_id = NA_character_,
    market_type = NA_character_,
    market_name = NA_character_,
    betting_type = NA_character_,
    market_time = NA_character_,
    open_date = NA_character_,
    country_code = NA_character_
  )
  runners_id     <- character()
  runners_hc     <- numeric()
  runners_name   <- character()
  runners_status <- character()
  open_ltp       <- numeric()
  pre_off_ltp    <- numeric()
  n_updates      <- integer()
  in_play        <- FALSE
  market_closed  <- FALSE
  is_ah          <- FALSE

  make_rkey <- function(id, hc) {
    if (is_ah && !is.null(hc)) {
      paste0(as.character(id), "@", format(as.numeric(hc), trim = TRUE, scientific = FALSE))
    } else {
      as.character(id)
    }
  }

  for (ln in lines) {
    if (!nzchar(ln)) next
    msg <- tryCatch(jsonlite::fromJSON(ln, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(msg) || is.null(msg$mc)) next

    for (mc in msg$mc) {
      if (!is.null(mc$id) && is.na(meta$market_id)) meta$market_id <- as.character(mc$id)

      md <- mc$marketDefinition
      if (!is.null(md)) {
        if (!is.null(md$eventTypeId)) meta$event_type_id <- as.character(md$eventTypeId)
        if (!is.null(md$eventId))     meta$event_id      <- as.character(md$eventId)
        if (!is.null(md$eventName))   meta$event_name    <- as.character(md$eventName)
        if (!is.null(md$marketType))  meta$market_type   <- as.character(md$marketType)
        if (!is.null(md$name))        meta$market_name   <- as.character(md$name)
        if (!is.null(md$bettingType)) {
          meta$betting_type <- as.character(md$bettingType)
          if (grepl("ASIAN_HANDICAP", meta$betting_type, fixed = TRUE)) is_ah <- TRUE
        }
        if (!is.null(md$marketTime))  meta$market_time   <- as.character(md$marketTime)
        if (!is.null(md$openDate))    meta$open_date     <- as.character(md$openDate)
        if (!is.null(md$countryCode)) meta$country_code  <- as.character(md$countryCode)

        if (isTRUE(md$inPlay)) in_play <- TRUE
        if (identical(md$status, "CLOSED")) market_closed <- TRUE

        if (!is.null(md$runners)) {
          for (rn in md$runners) {
            rkey <- make_rkey(rn$id, rn$hc)
            runners_id[rkey] <- as.character(rn$id)
            runners_hc[rkey] <- if (!is.null(rn$hc)) suppressWarnings(as.numeric(rn$hc)) else NA_real_
            if (!is.null(rn$name)) runners_name[rkey] <- as.character(rn$name)
            if (!is.null(rn$status)) runners_status[rkey] <- as.character(rn$status)
          }
        }
      }

      # Only record pre-off prices (before inPlay turns TRUE and before CLOSED)
      if (!in_play && !market_closed && !is.null(mc$rc)) {
        for (rc in mc$rc) {
          rkey <- make_rkey(rc$id, rc$hc)
          ltp <- suppressWarnings(as.numeric(rc$ltp))
          if (!is.na(ltp) && ltp > 1.0) {
            if (is.na(open_ltp[rkey])) open_ltp[rkey] <- ltp
            pre_off_ltp[rkey] <- ltp
            n_updates[rkey] <- (if (is.na(n_updates[rkey])) 0L else n_updates[rkey]) + 1L
          }
        }
      }
    }
  }

  rkeys <- names(runners_name)
  if (length(rkeys) == 0L) return(NULL)
  if (!is.null(event_type_id) && !identical(meta$event_type_id, event_type_id)) return(NULL)

  rids      <- unname(runners_id[rkeys])
  hc_vec    <- unname(runners_hc[rkeys])
  ltp_close <- unname(pre_off_ltp[rkeys])
  ltp_open  <- unname(open_ltp[rkeys])
  n_upd     <- unname(n_updates[rkeys])
  n_upd[is.na(n_upd)] <- 0L
  st        <- unname(runners_status[rkeys])
  nm        <- unname(runners_name[rkeys])

  raw_p <- ifelse(!is.na(ltp_close) & ltp_close > 1.0, 1 / ltp_close, NA_real_)
  active_mask <- !(st %in% c("REMOVED", "REMOVED_VACANT"))
  if (is_ah && any(!is.na(hc_vec))) {
    overround <- rep(NA_real_, length(rkeys))
    fair_p    <- rep(NA_real_, length(rkeys))
    id_first  <- unique(rids)[1]
    signed_line <- ifelse(rids == id_first, hc_vec, -hc_vec)
    for (lg in unique(signed_line[!is.na(signed_line)])) {
      idx <- which(!is.na(signed_line) & signed_line == lg & active_mask)
      if (length(idx) == 2L && length(unique(rids[idx])) == 2L && all(!is.na(raw_p[idx]))) {
        ov <- sum(raw_p[idx])
        if (ov > 0) {
          overround[idx] <- ov
          fair_p[idx] <- raw_p[idx] / ov
        }
      }
    }
  } else {
    ov <- if (all(!is.na(raw_p[active_mask])) && sum(active_mask) >= 2L) {
      sum(raw_p[active_mask])
    } else {
      NA_real_
    }
    overround <- rep(ov, length(rkeys))
    fair_p <- if (!is.na(ov) && ov > 0) raw_p / ov else rep(NA_real_, length(rkeys))
  }

  match_date <- suppressWarnings(as.Date(substr(
    if (!is.na(meta$market_time)) meta$market_time else meta$open_date, 1, 10
  )))

  tibble::tibble(
    market_id = meta$market_id,
    event_id = meta$event_id,
    event_name = meta$event_name,
    market_type = meta$market_type,
    market_name = meta$market_name,
    market_time = meta$market_time,
    match_date = match_date,
    selection_id = rids,
    handicap = hc_vec,
    runner_name = nm,
    player_key = make_player_key(normalize_player_name(nm)),
    settlement_status = st,
    won = ifelse(st == "WINNER", 1L, ifelse(st == "LOSER", 0L, NA_integer_)),
    open_ltp = ltp_open,
    closing_ltp = ltp_close,
    closing_raw_p = raw_p,
    closing_fair_p = fair_p,
    market_overround = overround,
    n_pre_off_updates = as.integer(n_upd)
  )
}

#' Parse a directory of Betfair Historical Data `.bz2` and/or `.tar` archives
#'
#' Handles both individual `.bz2` files downloaded via [bf_historic_download_files()]
#' and `.tar` bundles downloaded manually from `historicdata.betfair.com.au/mydata`.
#'
#' @param path Directory containing `.bz2` and/or `.tar` files.
#' @param event_type_id Betfair eventTypeId filter (default `"3503"` for Darts).
#' @return A tidy tibble of pre-off closing prices across all matched markets.
#' @export
bf_parse_historic_dir <- function(path = "data-raw/raw/betfair_historic",
                                  event_type_id = "3503") {
  tars <- list.files(path, pattern = "\\.tar$", full.names = TRUE, recursive = TRUE)
  tmp_extract <- NULL
  if (length(tars) > 0L) {
    tmp_extract <- tempfile("bf_tar_")
    dir.create(tmp_extract, recursive = TRUE)
    on.exit(unlink(tmp_extract, recursive = TRUE), add = TRUE)
    for (tf in tars) {
      utils::untar(tf, exdir = tmp_extract)
    }
  }

  bz_files <- c(
    list.files(path, pattern = "\\.bz2$", full.names = TRUE, recursive = TRUE),
    if (!is.null(tmp_extract)) list.files(tmp_extract, pattern = "\\.bz2$", full.names = TRUE, recursive = TRUE) else character()
  )
  bz_files <- unique(bz_files)
  if (length(bz_files) == 0L) {
    cli::cli_warn("No .bz2 or .tar files found in {path}.")
    return(tibble::tibble())
  }

  cli::cli_alert_info("Scanning {length(bz_files)} Betfair market files for eventTypeId={event_type_id}...")
  parsed <- lapply(bz_files, bf_parse_market_bz2, event_type_id = event_type_id)
  parsed <- Filter(Negate(is.null), parsed)
  if (length(parsed) == 0L) return(tibble::tibble())

  dplyr::bind_rows(parsed) |>
    dplyr::distinct(market_id, selection_id, .keep_all = TRUE)
}
