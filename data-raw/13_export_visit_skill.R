# ==============================================================================
# 13_export_visit_skill.R
# Build & export Darts Dual-Track Visit Skill Parquets (SNAPPY, JS/hyparquet-safe):
#   1. data-raw/output/itg_r2/visit-skill.parquet
#   2. data-raw/output/itg_r2/visit-skill-weekly.parquet
#
# Combines local DartConnect PBP (`dc_pbp_visits.parquet` + `dc_pbp_legs.parquet`
# + `all_matches.parquet`) with WC 2027 explorer visits (`wc2027_explorer_visits.parquet`)
# and fits Track A (player-blind `xscore_geo` / `xcheckout_geo`) via
# `fit_visit_quality_geo()` / `predict_visit_quality_geo()` from `R/visit_dual_track.R`.
#
# Runs cleanly from repo root (`Rscript data-raw/13_export_visit_skill.R`) on
# both Windows and Linux GitHub Actions runners.
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(dplyr)
  library(tibble)
})

resolve_pkg_root <- function() {
  if (file.exists("DESCRIPTION") && dir.exists("R")) return(normalizePath(".", winslash = "/", mustWork = TRUE))
  if (file.exists("../DESCRIPTION") && dir.exists("../R")) return(normalizePath("..", winslash = "/", mustWork = TRUE))
  stop("Run 13_export_visit_skill.R from the darts repository root or data-raw/ directory.")
}

pkg_root <- resolve_pkg_root()
out_dir <- Sys.getenv("DARTS_ITG_OUT_DIR", unset = file.path(pkg_root, "data-raw", "output", "itg_r2"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

R2_PUBLIC_BASE <- "https://pub-ee4bf5b599a047f9ac2b9facc1587008.r2.dev"
ALLOW_NETWORK <- !identical(Sys.getenv("DARTS_OFFLINE", "0"), "1")

devtools::load_all(pkg_root, quiet = TRUE)

load_fresh_or_r2 <- function(local_path, r2_key, max_local_age_hours = 2.0) {
  has_local <- file.exists(local_path) && isTRUE(file.info(local_path)$size > 0)
  if (has_local) {
    age_hrs <- as.numeric(difftime(Sys.time(), file.info(local_path)$mtime, units = "hours"))
    if (is.finite(age_hrs) && age_hrs <= max_local_age_hours) {
      cat(sprintf("  Using fresh local %s (age %.2f h)\n", basename(local_path), age_hrs))
      return(as.data.table(read_parquet(local_path)))
    }
  }

  local_dt <- if (has_local) as.data.table(read_parquet(local_path)) else NULL

  if (ALLOW_NETWORK) {
    tmp_fp <- tempfile(fileext = ".parquet")
    on.exit(unlink(tmp_fp), add = TRUE)
    url <- paste0(R2_PUBLIC_BASE, "/", r2_key)
    ok <- tryCatch({
      utils::download.file(
        url, tmp_fp, mode = "wb", quiet = TRUE,
        headers = c("User-Agent" = "InTheGame-DartsPipeline/1.0")
      )
      file.exists(tmp_fp) && isTRUE(file.info(tmp_fp)$size > 0)
    }, error = function(e) {
      warning(sprintf("R2 download failed for %s (%s); using local fallback.", r2_key, conditionMessage(e)))
      FALSE
    })
    if (isTRUE(ok)) {
      r2_dt <- tryCatch(as.data.table(read_parquet(tmp_fp)), error = function(e) NULL)
      if (!is.null(r2_dt) && nrow(r2_dt) > 0L) {
        if (is.null(local_dt) || nrow(r2_dt) >= nrow(local_dt)) {
          cat(sprintf("  Using live R2 %s (%s rows)\n", r2_key, format(nrow(r2_dt), big.mark = ",")))
          return(r2_dt)
        }
      }
    }
  }

  if (!is.null(local_dt)) {
    cat(sprintf("  Using local fallback %s (%s rows)\n", basename(local_path), format(nrow(local_dt), big.mark = ",")))
    return(local_dt)
  }
  NULL
}

cat("=== 1. Loading DartConnect PBP + WC 2027 Explorer Visits ===\n")
visits_path <- file.path(pkg_root, "data-raw", "cache", "dc_pbp_visits.parquet")
legs_path   <- file.path(pkg_root, "data-raw", "cache", "dc_pbp_legs.parquet")
matches_path <- file.path(pkg_root, "data-raw", "output", "all_matches.parquet")

for (req_p in c(visits_path, legs_path, matches_path)) {
  if (!file.exists(req_p)) {
    stop(sprintf("Required input missing: %s (run 01-04 pipeline scripts first)", req_p))
  }
}

visits_dc <- as.data.table(read_parquet(visits_path))
legs_dc   <- as.data.table(read_parquet(legs_path))
all_m     <- as.data.table(read_parquet(matches_path))

r2_rat <- load_fresh_or_r2(
  file.path(out_dir, "ratings.parquet"),
  "darts/ratings.parquet"
)
wc_v_raw <- load_fresh_or_r2(
  file.path(out_dir, "wc2027_explorer_visits.parquet"),
  "darts/wc2027_explorer_visits.parquet"
)

max_allowed_date <- Sys.Date() + 1L

m_meta <- unique(all_m[, .(match_id, match_date = as.Date(match_date))], by = "match_id")
sido_ids <- unique(legs_dc[game_name == "501 SIDO"]$match_id)

v_dc <- merge(visits_dc[match_id %in% sido_ids], m_meta, by = "match_id", all.x = FALSE)
v_dc <- v_dc[!is.na(match_date) & match_date <= max_allowed_date]
v_dc <- darts:::.prepare_visits_context(v_dc)
v_dc_std <- v_dc[, .(
  match_id         = as.character(match_id),
  match_date       = as.Date(match_date),
  player_key       = tolower(trimws(as.character(player_key))),
  player_name      = as.character(player_name),
  leg_index        = as.integer(leg_index),
  turn_index       = as.integer(turn_index),
  is_starter       = as.logical(is_starter),
  score_before     = as.integer(score_before),
  turn_score       = as.integer(turn_score),
  score_after      = as.integer(score_after),
  opp_score_before = as.integer(opp_score_before),
  is_checkout      = as.logical(is_checkout),
  darts_in_hand    = 3L
)]

if (!is.null(wc_v_raw) && nrow(wc_v_raw) > 0L) {
  wc_std <- wc_v_raw[, .(
    match_id         = paste0("wc2027_", as.character(match_id)),
    match_date       = as.Date(match_date),
    player_key       = tolower(trimws(as.character(player_key))),
    player_name      = as.character(player_name),
    leg_index        = as.integer(leg_num),
    turn_index       = as.integer(ceiling(as.numeric(visit_num) / 2.0)),
    is_starter       = as.logical(with_throw),
    score_before     = as.integer(rem_before),
    turn_score       = as.integer(score),
    score_after      = as.integer(rem_after),
    opp_score_before = as.integer(opp_rem),
    is_checkout      = as.logical(is_co),
    darts_in_hand    = 3L
  )]
  wc_std <- wc_std[!is.na(match_date) & match_date <= max_allowed_date &
                     !is.na(score_before) & !is.na(turn_score)]
  v_all <- rbindlist(list(v_dc_std, wc_std), use.names = TRUE)
} else {
  wc_std <- v_dc_std[0]
  v_all <- v_dc_std
}

cat(sprintf("Combined visits: %s DC + %s WC2027 = %s total (%s to %s, %d players)\n",
            format(nrow(v_dc_std), big.mark = ","),
            format(nrow(wc_std), big.mark = ","),
            format(nrow(v_all), big.mark = ","),
            as.character(min(v_all$match_date)),
            as.character(max(v_all$match_date)),
            uniqueN(v_all$player_key)))

cat("=== 2. Fitting Track A (Player-Blind xscore_geo & xcheckout_geo) ===\n")
geo_mod <- fit_visit_quality_geo(v_all, prior_n_co = 25, prior_n_sc = 50, include_turn_index_sc = FALSE)
cat(sprintf("Tour scoring mean (>170): %.2f (n_sc=%s, n_co=%s)\n",
            geo_mod$tour_sc_mean,
            format(geo_mod$n_train_scoring, big.mark = ","),
            format(geo_mod$n_train_checkout, big.mark = ",")))

v_geo <- predict_visit_quality_geo(v_all, geo_mod)

# Aggregate strictly by (player_key, match_date)
daily_v <- v_geo[!is.na(player_key) & nzchar(player_key), .(
  player_name = player_name[.N],
  n_sc        = sum(!is.na(soae_visit)),
  sum_so      = sum(soae_visit, na.rm = TRUE),
  n_co        = sum(!is.na(coae_visit)),
  sum_co      = sum(coae_visit, na.rm = TRUE)
), by = .(player_key, match_date)]
setorder(daily_v, player_key, match_date)

# Canonical name map from darts/ratings.parquet
canon_map <- if (!is.null(r2_rat) && nrow(r2_rat) > 0L) {
  setNames(as.character(r2_rat$player_name), tolower(trimws(as.character(r2_rat$player_key))))
} else {
  character(0)
}

# Decay parameters matching compute_daily_causal_visit_skills()
prior_sc <- 45.0
prior_co <- 100.0
lam_f <- log(2) / 45.0
lam_s <- log(2) / 365.0
lam_c <- log(2) / 300.0

max_dt <- max(daily_v$match_date)
max_num <- as.numeric(max_dt)

# End-of-month snapshot grid from first available month through month of max_dt
first_ym <- as.Date(format(min(daily_v$match_date), "%Y-%m-01"))
last_ym  <- as.Date(format(max_dt, "%Y-%m-01"))
month_seq <- seq(first_ym, last_ym, by = "1 month")
snap_dates <- seq(first_ym, by = "1 month", length.out = length(month_seq) + 1L)[-1L] - 1L
snap_dates[length(snap_dates)] <- min(snap_dates[length(snap_dates)], max_dt)
snap_nums <- as.numeric(snap_dates)
snap_yms  <- format(month_seq, "%Y-%m")
snap_strs <- as.character(snap_dates)

cat(sprintf("=== 3. Computing Causal Snapshots across %d months (%s .. %s) ===\n",
            length(snap_yms), snap_yms[1L], snap_yms[length(snap_yms)]))

pl_splits <- split(daily_v, by = "player_key", keep.by = TRUE)

latest_list <- vector("list", length(pl_splits))
weekly_list <- vector("list", length(pl_splits))

for (pi in seq_along(pl_splits)) {
  sub <- pl_splits[[pi]]
  pk <- sub$player_key[1L]
  pnm <- if (pk %in% names(canon_map)) canon_map[[pk]] else sub$player_name[nrow(sub)]

  d_num <- as.numeric(sub$match_date)
  n_sc  <- sub$n_sc
  s_so  <- sub$sum_so
  n_co  <- sub$n_co
  s_co  <- sub$sum_co
  k <- nrow(sub)

  nf <- 0.0; sf <- 0.0
  ns <- 0.0; ss <- 0.0
  nc <- 0.0; sc <- 0.0
  cum_sc <- 0L
  cum_co <- 0L
  last_d <- -1e9
  prev_d <- d_num[1L]
  row_i <- 1L

  w_ym <- character(0); w_md <- character(0)
  w_soae <- numeric(0); w_coae <- numeric(0); w_cum <- integer(0)

  for (si in seq_along(snap_nums)) {
    sd <- snap_nums[si]
    while (row_i <= k && d_num[row_i] <= sd) {
      dt_d <- max(0.0, d_num[row_i] - prev_d)
      if (dt_d > 0.0) {
        df <- exp(-lam_f * dt_d)
        ds <- exp(-lam_s * dt_d)
        dc <- exp(-lam_c * dt_d)
        nf <- nf * df; sf <- sf * df
        ns <- ns * ds; ss <- ss * ds
        nc <- nc * dc; sc <- sc * dc
      }
      nf <- nf + n_sc[row_i]; sf <- sf + s_so[row_i]
      ns <- ns + n_sc[row_i]; ss <- ss + s_so[row_i]
      nc <- nc + n_co[row_i]; sc <- sc + s_co[row_i]
      cum_sc <- cum_sc + as.integer(n_sc[row_i])
      cum_co <- cum_co + as.integer(n_co[row_i])
      last_d <- d_num[row_i]
      prev_d <- d_num[row_i]
      row_i <- row_i + 1L
    }

    if (last_d > -1e8 && (sd - last_d) <= 365.0) {
      dt_s <- max(0.0, sd - prev_d)
      df_s <- exp(-lam_f * dt_s)
      ds_s <- exp(-lam_s * dt_s)
      dc_s <- exp(-lam_c * dt_s)
      w_sc <- 0.35 * (nf * df_s) + 0.65 * (ns * ds_s)
      s_sc <- 0.35 * (sf * df_s) + 0.65 * (ss * ds_s)
      if (w_sc >= 60.0) {
        w_ym   <- c(w_ym, snap_yms[si])
        w_md   <- c(w_md, snap_strs[si])
        w_soae <- c(w_soae, round(s_sc / (w_sc + prior_sc), 3))
        w_coae <- c(w_coae, round(100.0 * (sc * dc_s) / (nc * dc_s + prior_co), 3))
        w_cum  <- c(w_cum, cum_sc)
      }
    }
  }

  while (row_i <= k) {
    dt_d <- max(0.0, d_num[row_i] - prev_d)
    if (dt_d > 0.0) {
      df <- exp(-lam_f * dt_d); ds <- exp(-lam_s * dt_d); dc <- exp(-lam_c * dt_d)
      nf <- nf * df; sf <- sf * df; ns <- ns * ds; ss <- ss * ds; nc <- nc * dc; sc <- sc * dc
    }
    nf <- nf + n_sc[row_i]; sf <- sf + s_so[row_i]
    ns <- ns + n_sc[row_i]; ss <- ss + s_so[row_i]
    nc <- nc + n_co[row_i]; sc <- sc + s_co[row_i]
    cum_sc <- cum_sc + as.integer(n_sc[row_i])
    cum_co <- cum_co + as.integer(n_co[row_i])
    last_d <- d_num[row_i]
    prev_d <- d_num[row_i]
    row_i <- row_i + 1L
  }

  dt_end <- max(0.0, max_num - prev_d)
  nf_e <- nf * exp(-lam_f * dt_end); sf_e <- sf * exp(-lam_f * dt_end)
  ns_e <- ns * exp(-lam_s * dt_end); ss_e <- ss * exp(-lam_s * dt_end)
  nc_e <- nc * exp(-lam_c * dt_end); sc_e <- sc * exp(-lam_c * dt_end)

  w_sc_e <- 0.35 * nf_e + 0.65 * ns_e
  s_sc_e <- 0.35 * sf_e + 0.65 * ss_e
  soae_v <- s_sc_e / (w_sc_e + prior_sc)
  soae_45 <- sf_e / (nf_e + prior_sc)
  coae_p <- 100.0 * (sc_e / (nc_e + prior_co))
  dual_3da <- 89.5 + soae_v + 0.45 * coae_p

  latest_list[[pi]] <- data.table(
    player_key      = pk,
    player_name     = pnm,
    last_match_date = as.character(sub$match_date[k]),
    is_active       = (max_num - last_d) <= 365.0,
    n_visits        = as.integer(cum_sc),
    n_co_attempts   = as.integer(cum_co),
    soae_per_visit  = round(soae_v, 3),
    soae_45d        = round(soae_45, 3),
    coae_pct        = round(coae_p, 3),
    dual_skill_3da  = round(dual_3da, 2)
  )

  if (length(w_ym) > 0L) {
    weekly_list[[pi]] <- data.table(
      player_key     = pk,
      player_name    = pnm,
      ym             = w_ym,
      match_date     = w_md,
      soae_per_visit = w_soae,
      coae_pct       = w_coae,
      cum_visits     = as.integer(w_cum)
    )
  }
}

latest_dt <- rbindlist(latest_list)[n_visits >= 10L][order(-dual_skill_3da)]
weekly_dt <- rbindlist(weekly_list)[order(ym, -soae_per_visit)]

# Hard sanity gates BEFORE writing any output parquet
if (nrow(latest_dt) < 500L) {
  stop(sprintf("Sanity gate FAILED: latest_dt has only %d rows (expected >= 500)", nrow(latest_dt)))
}
if (nrow(weekly_dt) < 2000L) {
  stop(sprintf("Sanity gate FAILED: weekly_dt has only %d rows (expected >= 2000)", nrow(weekly_dt)))
}
n_active <- sum(latest_dt$is_active, na.rm = TRUE)
if (n_active < 100L) {
  stop(sprintf("Sanity gate FAILED: only %d active players (expected >= 100)", n_active))
}
for (col in c("soae_per_visit", "soae_45d", "coae_pct", "dual_skill_3da")) {
  if (any(!is.finite(latest_dt[[col]]))) {
    stop(sprintf("Sanity gate FAILED: non-finite values in visit-skill$%s", col))
  }
}
for (col in c("soae_per_visit", "coae_pct")) {
  if (any(!is.finite(weekly_dt[[col]]))) {
    stop(sprintf("Sanity gate FAILED: non-finite values in visit-skill-weekly$%s", col))
  }
}

# Strict JS/hyparquet-safe Arrow schemas (int32, float64, utf8, bool — ZERO int64!)
sch_latest <- arrow::schema(
  player_key = arrow::utf8(),
  player_name = arrow::utf8(),
  last_match_date = arrow::utf8(),
  is_active = arrow::boolean(),
  n_visits = arrow::int32(),
  n_co_attempts = arrow::int32(),
  soae_per_visit = arrow::float64(),
  soae_45d = arrow::float64(),
  coae_pct = arrow::float64(),
  dual_skill_3da = arrow::float64()
)
sch_weekly <- arrow::schema(
  player_key = arrow::utf8(),
  player_name = arrow::utf8(),
  ym = arrow::utf8(),
  match_date = arrow::utf8(),
  soae_per_visit = arrow::float64(),
  coae_pct = arrow::float64(),
  cum_visits = arrow::int32()
)

write_and_verify_snappy <- function(dt, schema, dest_path) {
  if (!isTRUE(arrow::codec_is_available("snappy"))) {
    stop("Arrow SNAPPY codec is not available in this build; refusing to write non-SNAPPY parquet.")
  }
  tmp_path <- paste0(dest_path, ".tmp")
  arrow::write_parquet(arrow::arrow_table(dt, schema = schema), tmp_path, compression = "snappy")

  tab <- arrow::read_parquet(tmp_path, as_data_frame = FALSE)
  n_out <- nrow(tab)
  stypes <- vapply(tab$schema$fields, function(fld) fld$type$ToString(), character(1))
  df_chk <- as.data.frame(tab)
  rm(tab)
  invisible(gc(FALSE))

  if (n_out != nrow(dt)) {
    unlink(tmp_path)
    stop(sprintf("Post-write check FAILED on %s: row count mismatch (%d vs %d)",
                 basename(dest_path), n_out, nrow(dt)))
  }
  if (any(grepl("int64", stypes, ignore.case = TRUE))) {
    unlink(tmp_path)
    stop(sprintf("Post-write check FAILED on %s: JS-unsafe int64 found", basename(dest_path)))
  }
  for (cn in names(df_chk)) {
    if (is.numeric(df_chk[[cn]]) && any(is.nan(df_chk[[cn]]) | is.infinite(df_chk[[cn]]))) {
      unlink(tmp_path)
      stop(sprintf("Post-write check FAILED on %s: NaN/Inf in %s", basename(dest_path), cn))
    }
  }

  ok_mv <- file.rename(tmp_path, dest_path)
  if (!isTRUE(ok_mv)) {
    file.copy(tmp_path, dest_path, overwrite = TRUE)
    unlink(tmp_path)
  }
  invisible(dest_path)
}

p_latest <- file.path(out_dir, "visit-skill.parquet")
p_weekly <- file.path(out_dir, "visit-skill-weekly.parquet")

write_and_verify_snappy(latest_dt, sch_latest, p_latest)
write_and_verify_snappy(weekly_dt, sch_weekly, p_weekly)

cat(sprintf("\nWrote %s: %s rows (%.1f KB, SNAPPY)\n",
            p_latest, format(nrow(latest_dt), big.mark = ","), file.info(p_latest)$size / 1024))
cat(sprintf("Wrote %s: %s rows across %d months (%.1f KB, SNAPPY)\n",
            p_weekly, format(nrow(weekly_dt), big.mark = ","), uniqueN(weekly_dt$ym), file.info(p_weekly)$size / 1024))

cat("\n=== TOP 5 ACTIVE DARTS (Dual Skill 3DA) ===\n")
print(head(latest_dt[is_active == TRUE & n_visits >= 300L], 5L))
