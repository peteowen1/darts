# 02c_backfill_pdc_wdf_matches.R
# Backfills all missing 2024-2026 PDC competitive events (Challenge Tour 2024-25,
# Development Tour 2024-25, Women's Series 2024-25, ANZ Premier League, Qualifiers,
# Regional Tours) plus flagship 2024-2026 WDF events (World Masters, World Open,
# World Cup, Darts Australia Pacific Masters, Lakeside, Dutch Open) from DartConnect,
# appending cleanly to data-raw/cache/dc_matches_raw.parquet.

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(httr2)
library(jsonlite)
library(cli)

cache_dir  <- file.path(pkg_root, "data-raw/cache")
cache_file <- file.path(cache_dir, "dc_matches_raw.parquet")

existing <- if (file.exists(cache_file)) read_parquet(cache_file) else tibble::tibble()
done_events <- if (nrow(existing) > 0L) unique(existing$event_id) else character()
cli_alert_info("Starting from cached dc_matches_raw: {nrow(existing)} matches across {length(done_events)} events.")

# 1. Discover missing 2024-2026 PDC archive events
cli_h1("1. Discovering missing 2024-2026 PDC DartConnect events")
sess_pdc <- dc_session("pdc")
arch_pdc <- dc_archive_events(years = 2024:2026, category = "pdc", session = sess_pdc, delay = 0.08)

keep_pdc <- arch_pdc |>
  filter(
    !(event_id %in% done_events),
    !grepl("city league|unsigned|junior|jdc|youth weekend|amateur|local|pub|blind draw", title, ignore.case = TRUE),
    tier %in% c("players_championship", "challenge_tour", "development_tour", "womens_series",
                "qualifier", "regional", "euro_tour", "major_tv") |
      grepl("world|qualifier|q-school|tour card|super league|european tour|anz premier|dpa|dpnz|nordic|baltic|asian|china|cdc|african|latin|cdlc|india|japan|philippines|challenge|development|women|players",
            title, ignore.case = TRUE)
  ) |>
  distinct(event_id, .keep_all = TRUE)

cli_alert_info("Found {nrow(keep_pdc)} missing 2024-2026 competitive PDC events.")

# 2. Discover flagship 2024-2026 WDF events (targets ANZ/African/WDF WC qualifiers!)
cli_h1("2. Discovering flagship 2024-2026 WDF DartConnect events")
sess_wdf <- dc_session("wdf")
arch_wdf <- dc_archive_events(years = 2024:2026, category = "wdf", session = sess_wdf, delay = 0.08)

keep_wdf <- arch_wdf |>
  filter(
    !(event_id %in% done_events),
    !grepl("youth|junior|jdc|boys|girls|under 18|u18|u21|pairs|doubles|mixed|blind draw", title, ignore.case = TRUE),
    grepl("world|lakeside|dutch open|pacific masters|australian|oceania|african|south africa|portug|iberian|german|open|classic|masters|trophy|championship|grand prix",
          title, ignore.case = TRUE)
  ) |>
  mutate(tier = "regional") |>
  distinct(event_id, .keep_all = TRUE)

cli_alert_info("Found {nrow(keep_wdf)} flagship 2024-2026 WDF events.")

# Helper to parallel-fetch completed matches for an event list
fetch_dc_events <- function(ev_tbl, sess, label) {
  if (nrow(ev_tbl) == 0L) return(tibble::tibble())
  parse_ev <- function(resp, ev_row) {
    if (inherits(resp, "error") || !inherits(resp, "httr2_response")) return(NULL)
    if (resp_status(resp) != 200L) return(NULL)
    parsed <- tryCatch(fromJSON(resp_body_string(resp), simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(parsed)) return(NULL)
    payload <- parsed[["payload"]]
    comp <- if (is.list(payload)) payload[["completed"]] else NULL
    if (is.null(comp) || length(comp) == 0L) return(NULL)

    bind_rows(lapply(comp, function(m) {
      p1 <- normalize_player_name(as.character(m[["hc"]] %||% m[["hcf"]] %||% ""))
      p2 <- normalize_player_name(as.character(m[["ac"]] %||% m[["acf"]] %||% ""))
      p1_avg <- suppressWarnings(as.numeric(m[["hp5"]]))
      p2_avg <- suppressWarnings(as.numeric(m[["ap5"]]))
      if (length(p1_avg) == 0L || is.na(p1_avg) || p1_avg <= 0) p1_avg <- NA_real_
      if (length(p2_avg) == 0L || is.na(p2_avg) || p2_avg <= 0) p2_avg <- NA_real_
      tibble::tibble(
        event_id = ev_row$event_id,
        match_id = as.character(m[["mi"]] %||% NA_character_),
        event_label = as.character(m[["el"]] %||% NA_character_),
        round = as.character(m[["r"]] %||% NA_character_),
        round_order = suppressWarnings(as.integer(m[["ro"]] %||% NA_integer_)),
        p1_name = p1,
        p1_key = make_player_key(p1),
        p1_id = as.character(m[["hmi"]] %||% m[["hci"]] %||% NA_character_),
        p1_country = as.character(m[["hic"]] %||% NA_character_),
        p1_legs = suppressWarnings(as.integer(m[["hs"]] %||% NA_integer_)),
        p1_avg = p1_avg,
        p2_name = p2,
        p2_key = make_player_key(p2),
        p2_id = as.character(m[["ami"]] %||% m[["aci"]] %||% NA_character_),
        p2_country = as.character(m[["aic"]] %||% NA_character_),
        p2_legs = suppressWarnings(as.integer(m[["as"]] %||% NA_integer_)),
        p2_avg = p2_avg,
        winner_index = suppressWarnings(as.integer(m[["wo"]] %||% NA_integer_)),
        event_title = ev_row$title,
        year = as.integer(ev_row$year),
        event_start_date = as.Date(ev_row$start_date),
        tier = as.character(ev_row$tier),
        match_date = as.Date(ev_row$start_date)
      )
    }))
  }

  chunk_sz <- 40L
  n_chunks <- ceiling(nrow(ev_tbl) / chunk_sz)
  out <- list()
  n_hits <- 0L
  t0 <- Sys.time()

  for (ci in seq_len(n_chunks)) {
    i1 <- (ci - 1L) * chunk_sz + 1L
    i2 <- min(ci * chunk_sz, nrow(ev_tbl))
    sub <- ev_tbl[i1:i2, , drop = FALSE]

    reqs <- lapply(seq_len(nrow(sub)), function(k) {
      ev_id <- sub$event_id[k]
      request(paste0("https://tv.dartconnect.com/api/event/", ev_id, "/matches")) |>
        req_user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36") |>
        req_headers(
          "Accept" = "application/json",
          "X-Requested-With" = "XMLHttpRequest",
          "X-XSRF-TOKEN" = sess[["xsrf"]],
          "Referer" = paste0("https://tv.dartconnect.com/event/", ev_id, "/matches")
        ) |>
        req_options(cookiejar = sess[["cookie_file"]], cookiefile = sess[["cookie_file"]]) |>
        req_body_json(list(), auto_unbox = TRUE) |>
        req_timeout(25) |>
        req_error(is_error = \(r) FALSE)
    })

    resps <- req_perform_parallel(reqs, max_active = 10L, on_error = "continue", progress = FALSE)
    for (k in seq_along(resps)) {
      tbl <- parse_ev(resps[[k]], sub[k, , drop = FALSE])
      if (!is.null(tbl) && nrow(tbl) > 0L) {
        out[[length(out) + 1L]] <- tbl
        n_hits <- n_hits + 1L
      }
    }
    elap <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    cli_alert_info("  [{label}] Chunk {ci}/{n_chunks} ({i2}/{nrow(ev_tbl)} events, {n_hits} non-empty, {elap}s)")
    Sys.sleep(0.15)
  }
  bind_rows(out)
}

cli_h1("3. Fetching missing 2024-2026 PDC events")
new_pdc <- fetch_dc_events(keep_pdc, sess_pdc, "PDC")
cli_alert_success("Fetched {nrow(new_pdc)} new PDC matches across {length(unique(new_pdc$event_id))} events!")

cli_h1("4. Fetching flagship 2024-2026 WDF events")
new_wdf <- fetch_dc_events(keep_wdf, sess_wdf, "WDF")
cli_alert_success("Fetched {nrow(new_wdf)} new WDF matches across {length(unique(new_wdf$event_id))} events!")

# 5. Merge cleanly into dc_matches_raw.parquet & filter WDF to clean steel-tip singles
new_all <- bind_rows(new_pdc, new_wdf)
if (nrow(new_all) > 0L) {
  draw <- read_parquet(file.path(cache_dir, "wc2027_draw.parquet"))
  pdc_tiers <- c("players_championship", "challenge_tour", "development_tour",
                 "womens_series", "qualifier", "major_tv", "other")
  combined_raw <- bind_rows(existing, new_all) |>
    distinct(match_id, .keep_all = TRUE)
  pdc_keys <- unique(c(
    draw$player_key,
    combined_raw$p1_key[combined_raw$tier %in% pdc_tiers],
    combined_raw$p2_key[combined_raw$tier %in% pdc_tiers]
  ))
  combined <- combined_raw |>
    filter(
      tier %in% pdc_tiers |
        (!is.na(p1_avg) & !is.na(p2_avg) &
           !grepl("/|&", p1_name) & !grepl("/|&", p2_name) &
           (p1_key %in% pdc_keys | p2_key %in% pdc_keys | (p1_avg >= 72 & p2_avg >= 72)))
    )
  write_parquet(combined, cache_file)
  cli_alert_success("Updated dc_matches_raw.parquet: {nrow(existing)} -> {nrow(combined)} clean matches (filtered {nrow(combined_raw) - nrow(combined)} amateur/pairs WDF rows) across {length(unique(combined$event_id))} events!")
  print(combined |> count(year, tier) |> tidyr::pivot_wider(names_from = year, values_from = n, values_fill = 0L))

  # Check newly uncovered WC 2027 thin players!
  thin <- c("mal cuming", "david munyua", "frederick krueger", "rudie van staden", "raymond smith", "jose marques")
  cat("\n=== Coverage for previously thin WC 2027 qualifiers ===\n")
  for (tk in thin) {
    n_found <- sum(combined$p1_key == tk | combined$p2_key == tk, na.rm = TRUE)
    cat(sprintf("  %-22s: %d DartConnect matches\n", tk, n_found))
  }
} else {
  cli_alert_warning("No new DartConnect matches returned.")
}
