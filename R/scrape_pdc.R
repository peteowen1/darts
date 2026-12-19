#' PDC Official API, DartsRankings Order of Merit, and World Championship Draw
#'
#' @name scrape-pdc
NULL

#' Fetch PDC player profiles from the official PDC web API
#'
#' Queries `https://participants.darts.web.gc.pdcservices.co.uk/v2/` across
#' pages to retrieve player names, slugs, DOB, nationality, ranking, and
#' career prize money.
#'
#' @param max_pages Maximum number of 100-player pages to fetch (default 10).
#' @param delay Polite delay between pages in seconds.
#' @param raw_dir Optional directory; when set, each raw page response is saved
#'   there gzipped, exactly as received.
#' @return A tibble of PDC player profiles.
#' @export
pdc_fetch_participants <- function(max_pages = 10L, delay = 0.1, raw_dir = NULL) {
  out <- list()
  if (!is.null(raw_dir)) dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  for (pg in seq_len(max_pages)) {
    url <- sprintf("%s?page.size=100&page.number=%d", PDC_PARTICIPANTS_URL, pg)
    resp <- http_get_retry(url, headers = c("Accept" = "application/json"))
    if (httr2::resp_status(resp) != 200L) break
    body <- httr2::resp_body_string(resp)
    if (!is.null(raw_dir)) {
      con <- gzfile(file.path(raw_dir, sprintf("page_%04d.json.gz", pg)), "wb")
      writeLines(body, con, useBytes = TRUE)
      close(con)
    }
    j <- tryCatch(jsonlite::fromJSON(body, simplifyVector = FALSE),
                  error = function(e) NULL)
    dat <- if (is.list(j)) j[["data"]] else NULL
    if (is.null(dat) || length(dat) == 0L) break

    out[[length(out) + 1L]] <- dplyr::bind_rows(lapply(dat, function(item) {
      a <- item[["attributes"]] %||% list()
      full_nm <- normalize_player_name(paste(a[["firstName"]] %||% "", a[["lastName"]] %||% ""))
      tibble::tibble(
        pdc_id = as.character(item[["id"]] %||% NA_character_),
        player_name = full_nm,
        player_key = make_player_key(full_nm),
        nickname = as.character(a[["nickname"]] %||% NA_character_),
        slug = as.character(a[["participantSlug"]] %||% NA_character_),
        dob = suppressWarnings(as.Date(as.character(a[["dob"]] %||% NA_character_))),
        country = as.character(a[["countryCode"]] %||% NA_character_),
        pdc_ranking = safe_int(a[["ranking"]]),
        career_prize_money = safe_num(a[["prizeMoney"]])
      )
    }))
    # A short page is NOT the last page: the live API returned 100, 41, 17 rows on
    # pages 1-3 of 19,108. Stop only on an empty page or once totalCount is reached.
    total <- suppressWarnings(as.integer(j[["meta"]][["totalCount"]] %||% NA_integer_))
    if (!is.na(total) && pg * 100L >= total) break
    if (delay > 0) Sys.sleep(delay)
  }
  if (length(out) == 0L) return(tibble::tibble())
  dplyr::distinct(dplyr::bind_rows(out), pdc_id, .keep_all = TRUE)
}

#' Scrape live PDC Order of Merit from dartsrankings.com
#'
#' @return A tibble with `rank`, `player_name`, `player_key`, `prize_money_k`.
#' @export
dr_order_of_merit <- function() {
  resp <- http_get_retry(DARTSRANKINGS_URL)
  if (httr2::resp_status(resp) != 200L) {
    cli::cli_abort("Failed to fetch dartsrankings.com (HTTP {httr2::resp_status(resp)}).")
  }
  doc <- xml2::read_html(httr2::resp_body_string(resp))
  tbls <- rvest::html_table(doc, fill = TRUE)
  if (length(tbls) == 0L) return(tibble::tibble())

  raw <- tbls[[1]]
  nm_col <- which(grepl("name|player", names(raw), ignore.case = TRUE))[1]
  rk_col <- which(grepl("^rk|rank", names(raw), ignore.case = TRUE))[1]
  pm_col <- which(grepl("prize|money", names(raw), ignore.case = TRUE))[1]
  if (is.na(nm_col)) nm_col <- 3L
  if (is.na(rk_col)) rk_col <- 1L
  if (is.na(pm_col)) pm_col <- 4L

  p_nm <- normalize_player_name(raw[[nm_col]])
  tibble::tibble(
    oom_rank = safe_int(raw[[rk_col]]),
    player_name = p_nm,
    player_key = make_player_key(p_nm),
    prize_money_k = safe_num(gsub("[^0-9.]", "", as.character(raw[[pm_col]])))
  ) |>
    dplyr::filter(!is.na(oom_rank), nzchar(player_name))
}

#' Fetch and parse the 128-player PDC World Darts Championship draw bracket
#'
#' Parses the official Wikipedia raw wikitext bracket (`Section 1` through
#' `Section 8`, 16 slots each = 128 ordered bracket slots) so adjacent slots
#' `(1,2), (3,4), ..., (127,128)` form the 64 Round 1 matches and standard
#' binary-tree pairing reproduces the exact official bracket through the Final.
#'
#' @param year Edition year (e.g., `2027` for the 2026/27 Championship).
#' @return A 128-row tibble with `slot`, `quarter`, `section`, `r1_match`,
#'   `seed`, `player_name`, `player_key`.
#' @export
wc_fetch_draw <- function(year = 2027L) {
  url <- sprintf(
    "https://en.wikipedia.org/w/index.php?title=%d_PDC_World_Darts_Championship&action=raw",
    as.integer(year)
  )
  resp <- http_get_retry(url)
  if (httr2::resp_status(resp) != 200L) {
    cli::cli_abort("Failed to fetch Wikipedia draw for {year} (HTTP {httr2::resp_status(resp)}).")
  }
  parse_wc_draw_wikitext(httr2::resp_body_string(resp))
}

#' Parse PDC World Championship draw from Wikipedia raw wikitext
#'
#' @param wikitext Character scalar raw wikitext.
#' @return A 128-row ordered bracket tibble.
#' @export
parse_wc_draw_wikitext <- function(wikitext) {
  # Split by === Section N === headers (Sections 1..8)
  sec_matches <- gregexpr("===\\s*Section\\s+([1-8])\\s*===", wikitext, perl = TRUE)[[1]]
  if (length(sec_matches) < 8L || sec_matches[1] == -1L) {
    cli::cli_abort("Could not locate all 8 bracket sections in wikitext.")
  }

  starts <- as.integer(sec_matches)
  ends <- c(starts[-1] - 1L, nchar(wikitext))

  rows <- list()
  slot_counter <- 0L

  for (s_idx in seq_len(8L)) {
    chunk <- substr(wikitext, starts[s_idx], ends[s_idx])
    # Extract RD1-seed01..16 and RD1-team01..16 in order
    for (k in seq_len(16L)) {
      slot_counter <- slot_counter + 1L
      kk <- sprintf("%02d", k)
      pat_team <- sprintf("RD1-team%s[ \\t]*=[ \\t]*([^\\r\\n]*)", kk)
      pat_seed <- sprintf("RD1-seed%s[ \\t]*=[ \\t]*([^\\r\\n]*)", kk)

      m_team <- regmatches(chunk, regexec(pat_team, chunk, perl = TRUE))[[1]]
      m_seed <- regmatches(chunk, regexec(pat_seed, chunk, perl = TRUE))[[1]]

      raw_team <- if (length(m_team) >= 2L) trimws(m_team[2]) else NA_character_
      raw_seed <- if (length(m_seed) >= 2L) trimws(m_seed[2]) else NA_character_

      # Clean {{PDCFlag|Luke Littler|avg=}}, {{#invoke:DartsRankings|PDCFlag|...}}, or [[Player]]
      clean_nm <- extract_wikitext_player(raw_team)
      seed_int <- if (!is.na(raw_seed) && grepl("^\\d{1,2}$", raw_seed)) as.integer(raw_seed) else NA_integer_

      rows[[slot_counter]] <- tibble::tibble(
        slot = slot_counter,
        quarter = as.integer(ceiling(s_idx / 2)),
        section = s_idx,
        r1_match = as.integer(ceiling(slot_counter / 2)),
        seed = seed_int,
        player_name = clean_nm,
        player_key = make_player_key(clean_nm)
      )
    }
  }

  out <- dplyr::bind_rows(rows)
  if (nrow(out) != 128L) {
    cli::cli_abort("Expected 128 draw slots, parsed {nrow(out)}.")
  }
  out
}

#' Extract clean player name from Wikipedia bracket wikitext cell
#' @keywords internal
extract_wikitext_player <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NA_character_)
  # Pattern 1: {{PDCFlag|Player Name|...}} or {{#invoke:DartsRankings|PDCFlag|Player Name|avg=...}}
  m1 <- regmatches(x, regexec("\\{\\{\\s*(?:#invoke:[^|]+\\|\\s*)?(?:PDCFlag|PDCflag)\\s*\\|\\s*([^|\\}]+)", x, perl = TRUE))[[1]]
  if (length(m1) >= 2L) {
    nm <- m1[2]
  } else {
    # Pattern 2: [[Target|Display]] or [[Player Name]]
    m2 <- regmatches(x, regexec("\\[\\[([^|\\]]+\\|)?([^\\]]+)\\]\\]", x, perl = TRUE))[[1]]
    if (length(m2) >= 3L) {
      nm <- m2[3]
    } else {
      nm <- gsub("\\{\\{[^}]*\\}\\}", "", x)
    }
  }
  # Strip <ref>...</ref> footnotes before generic HTML tag stripping so footnote text never leaks
  nm <- gsub("<ref\\b[^>]*>.*?</ref>", "", nm, ignore.case = TRUE, perl = TRUE)
  nm <- gsub("<ref\\b[^>]*/>", "", nm, ignore.case = TRUE, perl = TRUE)
  # Strip wiki italics/bold/tags and template params like txt=
  nm <- gsub("'''|''|<[^>]+>", "", nm)
  nm <- gsub("^\\s*[a-zA-Z0-9_]+\\s*=\\s*", "", nm)
  nm <- gsub("\\s*\\(darts player\\)", "", nm, ignore.case = TRUE)
  normalize_player_name(nm)
}
