# 02_scrape_dartconnect_matches.R
# Fast parallel harvest of DartConnect PDC completed match records across 2023-2026:
#   - All PDC Players Championships (PC 1..34, 2023-2026)
#   - PDC Challenge Tour, Development Tour, Women's Series (2024-2026)
#   - High-signal archive events 2024-2026: WC Qualifiers, Euro Tour Qualifiers,
#     Q-School, CDC, ANZ Premier League, DPA, DPNZ, Nordic & Baltic, China Champ/ProTour,
#     Asian Tour, Europe Super League, Latin America, African qualifiers

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(httr2)
library(jsonlite)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

sess <- dc_session("pdc")

# 1. Fetch DartConnect PDC archive event index (2024-2026)
cli_h1("1. Fetching DartConnect PDC archive index (2024-2026)")
arch <- dc_archive_events(years = 2024:2026, category = "pdc", session = sess, delay = 0.08)
cli_alert_info("Archive returned {nrow(arch)} PDC events across 2024-2026.")

# Keep competitive pro / WC qualifier / international tour events
keep_arch <- arch |>
  filter(
    grepl(
      "world championship|qualifier|q-school|tour card|super league|european tour|et\\d|anz premier|dpa |dpnz|nordic|baltic|asian|china championship|china pro tour|cdc |championship darts|african|latin|cdlc|india|japan|philippines|grand slam|world series|players|challenge|development|women",
      title, ignore.case = TRUE
    ),
    !grepl("city league|unsigned|junior|jdc|youth weekend|amateur|local|pub", title, ignore.case = TRUE)
  )
cli_alert_info("Filtered archive to {nrow(keep_arch)} high-signal PDC/qualifier/international events.")

# 2. Deterministic PDC series slugs (PC 2023-2026; CT/DT/WS 2025-2026)
series_pc <- dc_known_pdc_series_ids(years = 2023:2026, series = "pc")
series_sub <- dc_known_pdc_series_ids(years = 2025:2026, series = c("ct", "dt", "ws"))
series_all <- bind_rows(series_pc, series_sub) |>
  mutate(
    title = sprintf("PDC %s %d Event %02d", toupper(series), year, event_num),
    start_date = as.Date(NA)
  ) |>
  select(event_id, title, year, start_date, tier)

events_todo <- bind_rows(
  series_all,
  keep_arch |> select(event_id, title, year, start_date, tier)
) |>
  distinct(event_id, .keep_all = TRUE)

write_parquet(events_todo, file.path(cache_dir, "dc_events_index.parquet"))
cli_alert_info("Total unique high-signal DartConnect events to query: {nrow(events_todo)}")

# 3. Parallel fetch of completed matches per event (resumable cache)
cache_file <- file.path(cache_dir, "dc_matches_raw.parquet")
done_events <- character()
existing <- tibble::tibble()
if (file.exists(cache_file)) {
  existing <- read_parquet(cache_file)
  done_events <- unique(existing$event_id)
  cli_alert_info("Resuming from cache: {nrow(existing)} matches across {length(done_events)} events.")
}

remaining <- events_todo |> filter(!(event_id %in% done_events))
cli_alert_info("Querying {nrow(remaining)} remaining events in parallel chunks...")

parse_event_resp <- function(resp, ev_row) {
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
      year = ev_row$year,
      event_start_date = ev_row$start_date,
      tier = ev_row$tier
    )
  }))
}

chunk_sz <- 40L
n_chunks <- ceiling(nrow(remaining) / chunk_sz)
new_chunks <- list()
n_hits <- 0L
t0 <- Sys.time()

for (ci in seq_len(n_chunks)) {
  i1 <- (ci - 1L) * chunk_sz + 1L
  i2 <- min(ci * chunk_sz, nrow(remaining))
  sub <- remaining[i1:i2, , drop = FALSE]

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

  resps <- req_perform_parallel(
    reqs,
    max_active = 10L,
    on_error = "continue",
    progress = FALSE
  )

  for (k in seq_along(resps)) {
    tbl <- parse_event_resp(resps[[k]], sub[k, , drop = FALSE])
    if (!is.null(tbl) && nrow(tbl) > 0L) {
      new_chunks[[length(new_chunks) + 1L]] <- tbl
      n_hits <- n_hits + 1L
    }
  }

  elap <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  cli_alert_info("  Chunk {ci}/{n_chunks} ({i2}/{nrow(remaining)} events, {n_hits} non-empty, {elap}s)")
  Sys.sleep(0.2)
}

all_dc <- bind_rows(existing, bind_rows(new_chunks)) |>
  distinct(match_id, .keep_all = TRUE) |>
  mutate(
    match_date = dplyr::case_when(
      !is.na(event_start_date) ~ event_start_date,
      TRUE ~ as.Date(sprintf("%d-01-20", year)) +
        as.integer(pmin(305, round(
          dplyr::coalesce(suppressWarnings(as.numeric(sub(".*e(\\d{2})$", "\\1", event_id))), 15) *
            dplyr::if_else(tier == "players_championship", 8.8, 12.0)
        )))
    )
  )

write_parquet(all_dc, cache_file)
cli_alert_success("Saved {nrow(all_dc)} unique DartConnect matches across {length(unique(all_dc$event_id))} events!")
