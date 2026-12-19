#' Live World Championship Results Fetcher
#'
#' Scrapes completed match results during an active PDC World Darts Championship
#' so [simulate_wc_bracket()] can lock finished rounds and recompute live title
#' and round-reach probabilities daily.
#'
#' @name live-wc
NULL

#' Fetch completed match results from the live PDC World Championship bracket
#'
#' Reads Wikipedia's raw wikitext bracket for `year` (e.g., `2027` for the
#' 2026/27 Championship) and extracts every completed match across Rounds 1–7.
#' Before the tournament starts, returns a clean 0-row tibble.
#'
#' @param year Edition year (default `2027L`).
#' @return A tibble with columns `round`, `match_num`, `p1_name`, `p1_key`,
#'   `p2_name`, `p2_key`, `score1`, `score2`, `winner_name`, `winner_key`.
#' @export
wc_fetch_live_results <- function(year = 2027L) {
  url <- sprintf(
    "https://en.wikipedia.org/w/index.php?title=%d_PDC_World_Darts_Championship&action=raw",
    as.integer(year)
  )
  resp <- http_get_retry(url)
  if (httr2::resp_status(resp) != 200L) {
    cli::cli_abort("Failed to fetch live Wikipedia bracket for {year} (HTTP {httr2::resp_status(resp)}).")
  }
  parse_wc_live_wikitext(httr2::resp_body_string(resp))
}

#' Parse completed match scores from Wikipedia WC bracket wikitext
#'
#' @param wikitext Character scalar raw wikitext.
#' @return A tibble of completed matches (`round`, `match_num`, `winner_key`, etc.).
#' @export
parse_wc_live_wikitext <- function(wikitext) {
  empty_res <- tibble::tibble(
    round = integer(), match_num = integer(),
    p1_name = character(), p1_key = character(), p1_avg = numeric(),
    p2_name = character(), p2_key = character(), p2_avg = numeric(),
    score1 = integer(), score2 = integer(),
    winner_name = character(), winner_key = character()
  )

  # Sections 1..8 hold Rounds 1..4 (8, 4, 2, 1 matches per section); accept ==, ===, or ==== headers
  sec_matches <- gregexpr("={2,4}\\s*Section\\s+([1-8])\\s*={2,4}", wikitext, perl = TRUE)[[1]]
  if (length(sec_matches) < 8L || sec_matches[1] == -1L) {
    n_found <- sum(sec_matches != -1L)
    cli::cli_warn("Found {n_found} of 8 'Section N' headers in the WC wikitext; no matches locked (Wikipedia layout change, or bracket not published yet).")
    return(empty_res)
  }

  starts <- as.integer(sec_matches)
  fin_pos <- regexpr("={2,4}\\s*Finals\\s*={2,4}", wikitext, perl = TRUE)
  last_end <- if (fin_pos > 0L && fin_pos > starts[8L]) fin_pos - 1L else nchar(wikitext)
  ends <- c(starts[-1] - 1L, last_end)

  fmt <- wc_format_2027()
  rows <- list()

  parse_block_round <- function(chunk, rd_tag, n_matches_in_block, global_rd, match_offset, req_sets) {
    for (m in seq_len(n_matches_in_block)) {
      idx1 <- 2L * m - 1L
      idx2 <- 2L * m
      get_val <- function(prefix, idx) {
        # Match both zero-padded (RD1-team01 in 16TeamBracket) and unpadded (RD1-team1 in 8TeamBracket Finals)
        pat <- sprintf("%s-%s0?%d(?![0-9])[ \\t]*=[ \\t]*([^\\r\\n]*)", rd_tag, prefix, idx)
        mm <- regmatches(chunk, regexec(pat, chunk, perl = TRUE))[[1]]
        if (length(mm) >= 2L) trimws(mm[2]) else ""
      }
      raw_t1 <- get_val("team", idx1)
      raw_t2 <- get_val("team", idx2)
      raw_s1 <- get_val("score", idx1)
      raw_s2 <- get_val("score", idx2)
      # Accept strictly numeric completed scores (e.g. "3" or "'''3'''") OR walkovers ("w/o")
      clean_s1 <- gsub("'''|''|\\s+", "", raw_s1)
      clean_s2 <- gsub("'''|''|\\s+", "", raw_s2)
      is_wo1 <- grepl("^w/?o\\.?$", clean_s1, ignore.case = TRUE)
      is_wo2 <- grepl("^w/?o\\.?$", clean_s2, ignore.case = TRUE)
      is_num <- grepl("^\\d{1,2}$", clean_s1) && grepl("^\\d{1,2}$", clean_s2)
      if (!is_num && !xor(is_wo1, is_wo2)) next

      extract_avg <- function(raw_cell) {
        # Handles {{#invoke:DartsRankings|PDCFlag|Player|avg=101.54}} and legacy ''101.54'' / (101.54)
        m_a <- regmatches(raw_cell, regexec("avg\\s*=\\s*([0-9]{2,3}(?:\\.[0-9]+)?)", raw_cell, perl = TRUE))[[1]]
        if (length(m_a) >= 2L) return(as.numeric(m_a[2]))
        m_b <- regmatches(raw_cell, regexec("(?:''|\\()([0-9]{2,3}\\.[0-9]+)(?:''|\\))", raw_cell, perl = TRUE))[[1]]
        if (length(m_b) >= 2L) return(as.numeric(m_b[2]))
        NA_real_
      }

      t1 <- extract_wikitext_player(raw_t1)
      t2 <- extract_wikitext_player(raw_t2)
      a1 <- extract_avg(raw_t1)
      a2 <- extract_avg(raw_t2)

      if (is_num) {
        s1 <- as.integer(clean_s1)
        s2 <- as.integer(clean_s2)
        valid_res <- !is.na(t1) && !is.na(t2) && !is.na(s1) && !is.na(s2) &&
          max(s1, s2) >= req_sets && s1 != s2
        w_nm <- if (valid_res) (if (s1 > s2) t1 else t2) else NA_character_
      } else {
        # Walkover: winner has w/o, opponent withdrew
        s1 <- if (is_wo1) as.integer(req_sets) else 0L
        s2 <- if (is_wo2) as.integer(req_sets) else 0L
        valid_res <- !is.na(t1) && !is.na(t2)
        w_nm <- if (valid_res) (if (is_wo1) t1 else t2) else NA_character_
      }

      if (valid_res) {
        rows[[length(rows) + 1L]] <<- tibble::tibble(
          round = as.integer(global_rd),
          match_num = as.integer(match_offset + m),
          p1_name = t1, p1_key = make_player_key(t1), p1_avg = a1,
          p2_name = t2, p2_key = make_player_key(t2), p2_avg = a2,
          score1 = s1, score2 = s2,
          winner_name = w_nm, winner_key = make_player_key(w_nm)
        )
      }
    }
  }

  # Rounds 1..4 inside Sections 1..8
  rd_counts <- c(8L, 4L, 2L, 1L)
  for (s_idx in seq_len(8L)) {
    chunk <- substr(wikitext, starts[s_idx], ends[s_idx])
    for (rd in 1:4) {
      n_m <- rd_counts[rd]
      parse_block_round(
        chunk, paste0("RD", rd), n_m, global_rd = rd,
        match_offset = (s_idx - 1L) * n_m,
        req_sets = fmt$first_to_sets[rd]
      )
    }
  }

  # Finals section (QF = RD1, SF = RD2, F = RD3 in the === Finals === 8-team bracket)
  if (fin_pos > 0L) {
    fin_chunk <- substr(wikitext, fin_pos, min(nchar(wikitext), fin_pos + 12000L))
    parse_block_round(fin_chunk, "RD1", 4L, global_rd = 5L, match_offset = 0L, req_sets = fmt$first_to_sets[5])
    parse_block_round(fin_chunk, "RD2", 2L, global_rd = 6L, match_offset = 0L, req_sets = fmt$first_to_sets[6])
    parse_block_round(fin_chunk, "RD3", 1L, global_rd = 7L, match_offset = 0L, req_sets = fmt$first_to_sets[7])
  }

  if (length(rows) == 0L) return(empty_res)
  dplyr::bind_rows(rows) |> dplyr::arrange(round, match_num)
}
