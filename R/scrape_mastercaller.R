#' Mastercaller TV Major & Tournament Results Scraper
#'
#' Scrapes match results and 3-dart averages from `mastercaller.com` for PDC
#' televised majors (World Championship, Premier League, World Matchplay,
#' World Grand Prix, Grand Slam, UK Open, Players Championship Finals,
#' European Championship, Masters, World Series Finals).
#'
#' @name scrape-mastercaller
NULL

#' Scrape match results for a Mastercaller tournament and year
#'
#' Parses `https://mastercaller.com/tournaments/{slug}/{year}/results` into a
#' clean match-level tibble with round labels, scores, and 3-dart averages.
#'
#' @param slug Tournament slug on Mastercaller (e.g., `"pdc-world-championship"`).
#' @param year Integer tournament year (e.g., `2026`).
#' @param tier Optional tour tier label (defaults via [classify_tour_tier()]).
#' @return A tibble of matches (0 rows if page is unavailable or has no results).
#' @export
mc_tournament_results <- function(slug, year, tier = NULL) {
  url <- sprintf("%s/tournaments/%s/%d/results", MC_BASE, slug, as.integer(year))
  resp <- http_get_retry(url, timeout = 30, max_tries = 3)
  if (httr2::resp_status(resp) != 200L) {
    return(empty_mc_results())
  }
  parse_mc_results_html(
    httr2::resp_body_string(resp),
    slug = slug,
    year = as.integer(year),
    tier = tier
  )
}

#' Parse Mastercaller tournament results HTML into a match tibble
#'
#' @param html_txt Character scalar HTML from `/tournaments/{slug}/{year}/results`.
#' @param slug Tournament slug.
#' @param year Integer tournament year.
#' @param tier Optional tour tier label.
#' @return A tibble of matches.
#' @export
parse_mc_results_html <- function(html_txt, slug, year, tier = NULL) {
  doc <- tryCatch(xml2::read_html(html_txt), error = function(e) NULL)
  if (is.null(doc)) return(empty_mc_results())

  if (is.null(tier)) {
    tier <- classify_tour_tier(gsub("-", " ", slug))
  }

  # Each round lives inside a card container with an <h3> round title
  cards <- rvest::html_elements(doc, "div.bg-\\[\\#181818\\]")
  if (length(cards) == 0L) {
    cards <- rvest::html_elements(doc, "div:has(> div > div > h3)")
  }

  rows <- list()
  for (card in cards) {
    h3 <- rvest::html_element(card, "h3")
    if (inherits(h3, "xml_missing")) next
    round_label <- trimws(rvest::html_text2(h3))
    if (!nzchar(round_label)) next
    # Skip non-round sidebar cards
    if (grepl("Next|Overview|Tournament|Prize|PDC World Championship \\d{4}", round_label)) next

    # Match rows are div.flex.flex-col containing a 2-column grid
    match_nodes <- rvest::html_elements(card, "div.space-y-4 > div.flex.flex-col")
    if (length(match_nodes) == 0L) next

    for (mn in match_nodes) {
      # Date/time header if present
      dt_node <- rvest::html_element(mn, "div.font-semibold.bg-\\[\\#181818\\]")
      dt_raw <- if (!inherits(dt_node, "xml_missing")) trimws(rvest::html_text2(dt_node)) else NA_character_

      # Two player halves inside the match grid
      player_links <- rvest::html_elements(mn, "a[href*='/players/']")
      if (length(player_links) < 2L) next

      p1_raw <- trimws(rvest::html_text2(player_links[[1]]))
      p2_raw <- trimws(rvest::html_text2(player_links[[2]]))
      p1 <- normalize_player_name(p1_raw)
      p2 <- normalize_player_name(p2_raw)

      # Averages are in div.text-base adjacent to each player link (excluding score badges)
      avg_nodes <- rvest::html_elements(mn, "div.leading-none > div.text-base")
      avgs <- vapply(avg_nodes, function(x) safe_num(trimws(rvest::html_text2(x))), numeric(1))
      p1_avg <- if (length(avgs) >= 1L) avgs[1] else NA_real_
      p2_avg <- if (length(avgs) >= 2L) avgs[2] else NA_real_

      # Score badges are w-7 h-7 rounded-md boxes
      score_nodes <- rvest::html_elements(mn, "div.w-7.h-7")
      scores <- vapply(score_nodes, function(x) safe_int(trimws(rvest::html_text2(x))), integer(1))
      if (length(scores) < 2L || any(is.na(scores[1:2]))) next

      # Parse approximate match date from header like "Sat 3 Jan - 21:00"
      m_date <- parse_mc_match_date(dt_raw, year = year, slug = slug)

      rows[[length(rows) + 1L]] <- tibble::tibble(
        source = "mastercaller",
        tournament = slug,
        year = as.integer(year),
        tier = tier,
        round = round_label,
        match_date = m_date,
        date_raw = dt_raw,
        p1_name = p1,
        p1_key = make_player_key(p1),
        p1_score = scores[1],
        p1_avg = p1_avg,
        p2_name = p2,
        p2_key = make_player_key(p2),
        p2_score = scores[2],
        p2_avg = p2_avg,
        is_sets = grepl("world-championship|world-grand-prix", slug) |
          (slug == "the-masters" & as.integer(year) >= 2025L)
      )
    }
  }

  if (length(rows) == 0L) return(empty_mc_results())
  dplyr::bind_rows(rows)
}

#' Parse Mastercaller date string ("Sat 3 Jan - 21:00") with year context
#' @keywords internal
parse_mc_match_date <- function(dt_raw, year, slug) {
  if (is.na(dt_raw) || !nzchar(dt_raw)) return(as.Date(NA))
  m <- regmatches(dt_raw, regexpr("\\b(\\d{1,2})\\s+([A-Za-z]{3})\\b", dt_raw))
  if (length(m) == 0L || !nzchar(m)) return(as.Date(NA))
  parts <- strsplit(m, "\\s+")[[1]]
  day_n <- safe_int(parts[1])
  mon_idx <- match(tolower(parts[2]), tolower(month.abb))
  if (is.na(day_n) || is.na(mon_idx)) return(as.Date(NA))
  # World Championship spans Dec (year - 1) into Jan (year)
  actual_yr <- if (grepl("world-championship", slug) && mon_idx == 12L) year - 1L else year
  suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", actual_yr, mon_idx, day_n)))
}

#' Empty Mastercaller results tibble
#' @keywords internal
empty_mc_results <- function() {
  tibble::tibble(
    source = character(), tournament = character(), year = integer(),
    tier = character(), round = character(), match_date = as.Date(character()),
    date_raw = character(), p1_name = character(), p1_key = character(),
    p1_score = integer(), p1_avg = numeric(), p2_name = character(),
    p2_key = character(), p2_score = integer(), p2_avg = numeric(),
    is_sets = logical()
  )
}
