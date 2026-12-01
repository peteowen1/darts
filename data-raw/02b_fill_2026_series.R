# 02b_fill_2026_series.R
# Backfills ALL 2026 DartConnect PDC series groups (Players Championship 1..34,
# Challenge Tour, Development Tour, Women's Series) with exact start_dates!

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
cache_file <- file.path(cache_dir, "dc_matches_raw.parquet")

sess <- dc_session("pdc")
groups <- c("players-championship", "challenge-tour", "development-tour", "womens-series")

grp_evs <- bind_rows(lapply(groups, function(g) {
  ev <- dc_group_events(g, season = 2026L, category = "pdc", session = sess)
  cli_alert_info("Group '{g}' (2026): {nrow(ev)} events")
  ev
})) |>
  distinct(event_id, .keep_all = TRUE)

existing <- read_parquet(cache_file)
# Update exact start_dates on existing matches where we have exact group dates
date_lut <- grp_evs |> select(event_id, exact_date = start_date) |> filter(!is.na(exact_date))
existing <- existing |>
  left_join(date_lut, by = "event_id") |>
  mutate(match_date = coalesce(exact_date, match_date)) |>
  select(-exact_date)

missing_evs <- grp_evs |> filter(!(event_id %in% unique(existing$event_id)))
cli_alert_info("Fetching {nrow(missing_evs)} missing 2026 series events...")

new_rows <- list()
for (i in seq_len(nrow(missing_evs))) {
  eid <- missing_evs$event_id[i]
  m <- tryCatch(dc_event_matches(eid, session = sess), error = function(e) NULL)
  if (!is.null(m) && nrow(m) > 0L) {
    m$event_title <- missing_evs$title[i]
    m$year <- missing_evs$year[i]
    m$event_start_date <- missing_evs$start_date[i]
    m$tier <- missing_evs$tier[i]
    m$match_date <- missing_evs$start_date[i]
    new_rows[[length(new_rows) + 1L]] <- m
  }
  if (i %% 15L == 0L || i == nrow(missing_evs)) {
    cli_alert_info("  [{i}/{nrow(missing_evs)}] fetched ({length(new_rows)} non-empty)")
  }
  Sys.sleep(0.12)
}

if (length(new_rows) > 0L) {
  combined <- bind_rows(existing, bind_rows(new_rows)) |>
    distinct(match_id, .keep_all = TRUE)
  write_parquet(combined, cache_file)
  cli_alert_success("Updated dc_matches_raw.parquet: {nrow(combined)} matches across {length(unique(combined$event_id))} events!")
} else {
  write_parquet(existing, cache_file)
  cli_alert_info("No new rows added; updated exact dates on {nrow(existing)} matches.")
}
