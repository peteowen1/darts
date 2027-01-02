#' Export ITG / Cloudflare R2 Parquet Tables
#'
#' Writes clean, JS/hyparquet-safe parquet files (strict `int32` / `double` /
#' `utf8` types, avoiding accidental `int64` BigInt issues in Observable JS).
#'
#' @name export-itg
NULL

#' Coerce a data frame to hyparquet-safe Arrow types (no int64)
#' @keywords internal
sanitize_for_itg <- function(df) {
  df <- tibble::as_tibble(df)
  for (nm in names(df)) {
    col <- df[[nm]]
    if (inherits(col, "integer64")) {
      col <- as.double(col)
      col[is.nan(col) | is.infinite(col)] <- NA_real_
      df[[nm]] <- col
    } else if (inherits(col, "Date")) {
      df[[nm]] <- format(col, "%Y-%m-%d")
    } else if (inherits(col, "POSIXt")) {
      df[[nm]] <- format(col, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    } else if (is.double(col)) {
      bad <- is.nan(col) | is.infinite(col)
      if (any(bad)) col[bad] <- NA_real_
      df[[nm]] <- col
    }
  }
  df
}

#' Export ratings, World Championship simulations, props, and pairwise tables for ITG
#'
#' Writes standardized parquet files into `out_dir` ready for Cloudflare R2
#' upload under `darts/`:
#' - `ratings.parquet`
#' - `wc2027_simulation.parquet`
#' - `wc2027_matchups.parquet`
#' - `wc2027_pairwise.parquet` (optional)
#' - `wc2027_r1_props.parquet` (optional: visit-by-visit props + DP NB-GH Total 180s)
#' - `player_visit_profiles.parquet` (optional)
#' - `checkout_curve.parquet` (optional)
#' - `matches_recent.parquet` (optional)
#'
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param wc_sim List returned by [simulate_wc_bracket()].
#' @param out_dir Output directory (created if missing).
#' @param matches Optional recent matches tibble.
#' @param pairwise Optional pairwise head-to-head tibble from [wc_pairwise_matrix()].
#' @param r1_props Optional visit-by-visit R1 match props tibble. When `match_pbp`
#'   is also supplied and `r1_props` has not already been enriched with
#'   `total_180s_model_version == "dp_nb_gh_v29"`, [enrich_r1_props_total_180s()]
#'   is applied automatically before exporting `wc2027_r1_props.parquet`.
#' @param visit_profiles Optional player visit profiles tibble from [fit_visit_profiles()].
#' @param checkout_curve Optional checkout curve tibble from [fit_checkout_curve()].
#' @param player_doubles Optional per-double breakdown tibble from [compute_player_doubles()].
#' @param player_checkouts Optional per-score checkout/setup tibble from [compute_player_checkouts()].
#' @param wc_winning_double Optional tournament winning-double tibble from [predict_tournament_winning_double()].
#' @param player_accuracy Optional player board-accuracy table from [fit_player_accuracy_table()].
#' @param match_pbp Optional per-player-match PBP metrics tibble (with `match_date`,
#'   `legs_played`, `n_180`) used to compute Exact DP NB-GH Total 180s props when
#'   `r1_props` is provided.
#' @param leg_model Optional `"darts_leg_model"` object passed to
#'   [enrich_r1_props_total_180s()].
#' @param model_180s Optional `"darts_180s_h3_model"` object from
#'   [fit_180s_model_h3()]. When supplied, also writes `model_180s_v2.json` into
#'   `out_dir`.
#' @param player_180s_features Optional precomputed tibble from
#'   [compute_player_180s_features()].
#' @return Invisibly, character vector of written parquet file paths.
#' @export
export_itg_parquets <- function(ratings,
                                wc_sim,
                                out_dir,
                                matches = NULL,
                                pairwise = NULL,
                                r1_props = NULL,
                                visit_profiles = NULL,
                                checkout_curve = NULL,
                                player_doubles = NULL,
                                player_checkouts = NULL,
                                wc_winning_double = NULL,
                                player_accuracy = NULL,
                                match_pbp = NULL,
                                leg_model = NULL,
                                model_180s = NULL,
                                player_180s_features = NULL) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  written <- character()

  if (!is.null(r1_props) && nrow(r1_props) > 0L && !is.null(match_pbp) && nrow(match_pbp) > 0L) {
    already_h3 <- "model_180s_version" %in% names(r1_props) &&
      all(r1_props$model_180s_version == MODEL_180S_H3_VERSION, na.rm = TRUE)
    if (!isTRUE(already_h3)) {
      r1_props <- enrich_r1_props_total_180s(
        r1_props = r1_props,
        ratings = ratings,
        match_pbp = match_pbp,
        leg_model = leg_model,
        model_180s = model_180s,
        player_180s_features = player_180s_features
      )
    }
  }

  write_one <- function(df, fname) {
    if (!is.null(df) && nrow(df) > 0L) {
      fp <- file.path(out_dir, fname)
      arrow::write_parquet(sanitize_for_itg(df), fp, compression = "snappy")
      written <<- c(written, fp)
    }
  }

  write_one(ratings, "ratings.parquet")
  write_one(wc_sim$summary, "wc2027_simulation.parquet")
  write_one(wc_sim$r1_matchups, "wc2027_matchups.parquet")
  write_one(pairwise, "wc2027_pairwise.parquet")
  write_one(r1_props, "wc2027_r1_props.parquet")
  write_one(visit_profiles, "player_visit_profiles.parquet")
  write_one(checkout_curve, "checkout_curve.parquet")
  write_one(matches, "matches_recent.parquet")
  write_one(player_doubles, "player_doubles.parquet")
  write_one(player_checkouts, "player_checkouts.parquet")
  write_one(wc_winning_double, "wc2027_winning_double.parquet")
  write_one(player_accuracy, "player_accuracy.parquet")

  if (!is.null(model_180s)) {
    write_180s_model_json(model_180s, file.path(out_dir, "model_180s_v2.json"))
  }

  if (!is.null(leg_model) && is.list(leg_model)) {
    leg_spec <- list(
      model_version = "darts_leg_model_v5_wave5",
      b0 = as.numeric(leg_model$b0 %||% 0.504)[1L],
      b_avg = as.numeric(leg_model$b_avg %||% 0.063)[1L],
      b_bt = as.numeric(leg_model$b_bt %||% 0.3046)[1L],
      b_cva = as.numeric(leg_model$b_cva %||% 0.60)[1L],
      b_stage = as.numeric(leg_model$b_stage %||% 0.0)[1L],
      b_major_exp = as.numeric(leg_model$b_major_exp %||% 0.01)[1L],
      eta_scale = as.numeric(leg_model$eta_scale %||% 0.92)[1L],
      match_form_sd_legs = max(0.20, as.numeric(leg_model$match_form_sd %||% 0.25)[1L]),
      match_form_sd_sets = max(0.30, as.numeric(leg_model$match_form_sd_sets %||% 0.40)[1L]),
      epistemic_scale = as.numeric(leg_model$epistemic_scale %||% 0.85)[1L],
      stage_split_beta = as.numeric(leg_model$stage_split_beta %||% 0.1022)[1L],
      stage_split_cap = as.numeric(leg_model$stage_split_cap %||% 0.80)[1L],
      bull_slope = as.numeric(leg_model$bull_slope %||% 0.22)[1L],
      n_obs = as.integer(leg_model$n_obs %||% 0L)[1L]
    )
    jsonlite::write_json(
      leg_spec,
      file.path(out_dir, "model_leg_v1.json"),
      auto_unbox = TRUE,
      digits = 8,
      pretty = TRUE
    )
  }

  cli::cli_alert_success("Exported {length(written)} ITG parquet file(s) to {.path {out_dir}}.")
  invisible(written)
}
