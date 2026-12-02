# 03_scrape_dartconnect_pbp.R
# Harvests visit-by-visit & leg-by-leg play-by-play from recap.dartconnect.com
# Prioritizes ALL 2025-2026 DartConnect matches involving any of the 128
# World Championship 2026/27 players, so every participant in the bracket has
# rich visit-by-visit scoring (First-9, >170, 180s), finishing (CVA, CO%), and
# leg hold/break telemetry!

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
devtools::load_all(pkg_root)
library(dplyr)
library(arrow)
library(cli)

cache_dir <- file.path(pkg_root, "data-raw/cache")
draw <- read_parquet(file.path(cache_dir, "wc2027_draw.parquet"))
dc_matches <- read_parquet(file.path(cache_dir, "dc_matches_raw.parquet"))

wc_keys <- unique(draw$player_key)

# Select priority matches for rich visit-by-visit PBP (~14,800+ matches / ~1.35M+ visits):
#   1. 100% of 2024-2026 PDC Players Championship matches (~12,435 floor ProTour matches)
#   2. Up to 55 most recent 2025-2026 matches per WC 2027 player (including new WDF/regional!)
#   3. Up to 25 older (2023-2024) matches for WC players with <20 matches in 2025-2026
dc_valid <- dc_matches |>
  filter(!is.na(p1_legs), !is.na(p2_legs), (p1_legs + p2_legs) > 0L,
         !is.na(match_id), nzchar(match_id))

pc2426_ids <- dc_valid |>
  filter(year %in% c(2024L, 2025L, 2026L), tier == "players_championship") |>
  pull(match_id)

dc_wc_recent <- dc_valid |>
  filter((p1_key %in% wc_keys | p2_key %in% wc_keys), year >= 2025L)

long_ids <- bind_rows(
  dc_wc_recent |> filter(p1_key %in% wc_keys) |> transmute(player_key = p1_key, match_id, match_date, tier),
  dc_wc_recent |> filter(p2_key %in% wc_keys) |> transmute(player_key = p2_key, match_id, match_date, tier)
) |>
  arrange(desc(match_date)) |>
  group_by(player_key) |>
  slice_head(n = 55L) |>
  ungroup()

# Also pull up to 25 older (2023-2024) matches for WC players with <20 matches in 2025-2026
counts_recent <- long_ids |> count(player_key)
sparse_keys <- setdiff(wc_keys, counts_recent$player_key[counts_recent$n >= 20L])
if (length(sparse_keys) > 0L) {
  dc_sparse <- dc_valid |>
    filter((p1_key %in% sparse_keys | p2_key %in% sparse_keys), year < 2025L)
  extra_ids <- bind_rows(
    dc_sparse |> filter(p1_key %in% sparse_keys) |> transmute(player_key = p1_key, match_id, match_date, tier),
    dc_sparse |> filter(p2_key %in% sparse_keys) |> transmute(player_key = p2_key, match_id, match_date, tier)
  ) |>
    arrange(desc(match_date)) |>
    group_by(player_key) |>
    slice_head(n = 25L) |>
    ungroup()
  target_ids <- unique(c(pc2426_ids, long_ids$match_id, extra_ids$match_id))
} else {
  target_ids <- unique(c(pc2426_ids, long_ids$match_id))
}

cli_h1("Harvesting visit-by-visit PBP for {length(target_ids)} priority WC-field matches")

legs_file <- file.path(cache_dir, "dc_pbp_legs.parquet")
visits_file <- file.path(cache_dir, "dc_pbp_visits.parquet")

done_ids <- character()
old_legs <- tibble::tibble()
old_visits <- tibble::tibble()
if (file.exists(legs_file) && file.exists(visits_file)) {
  old_legs <- read_parquet(legs_file)
  old_visits <- read_parquet(visits_file)
  done_ids <- unique(old_legs$match_id)
  cli_alert_info("Resuming PBP cache: {length(done_ids)} matches already scraped.")
}

todo_ids <- setdiff(target_ids, done_ids)
cli_alert_info("Fetching {length(todo_ids)} new matches from recap.dartconnect.com...")

# Process in checkpoint batches of 500 matches
batch_n <- 500L
n_batches <- ceiling(length(todo_ids) / batch_n)

for (b in seq_len(n_batches)) {
  i1 <- (b - 1L) * batch_n + 1L
  i2 <- min(b * batch_n, length(todo_ids))
  sub_ids <- todo_ids[i1:i2]
  cli_h2("PBP Batch {b}/{n_batches} ({i1}..{i2} of {length(todo_ids)})")
  res <- dc_fetch_pbp_batch(sub_ids, chunk_size = 50L, max_active = 12L, pause_sec = 0.25, verbose = TRUE)

  if (nrow(res$legs) > 0L) {
    old_legs <- bind_rows(old_legs, res$legs)
    write_parquet(old_legs, legs_file)
  }
  if (nrow(res$visits) > 0L) {
    old_visits <- bind_rows(old_visits, res$visits)
    write_parquet(old_visits, visits_file)
  }
}

cli_alert_success("PBP harvest complete: {length(unique(old_legs$match_id))} matches | {nrow(old_legs)} legs | {nrow(old_visits)} 3-dart visits!")
