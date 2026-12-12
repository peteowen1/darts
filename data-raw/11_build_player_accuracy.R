# 11_build_player_accuracy.R
# Fit Camera-Free Implied 2D Board Accuracy (sigma_x, sigma_y, drift_x) across
# all DartConnect players, export JS-safe data-raw/output/itg_r2/player_accuracy.parquet,
# and print WC 2027 rankings + key stats for blog/site audit.

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(cli)
})

source("R/accuracy_model.R")
source("R/export_itg.R")

cli_h1("Loading DartConnect visits PBP & ratings")
visits  <- read_parquet("data-raw/cache/dc_pbp_visits.parquet",
                        col_select = c("player_key", "player_name", "score_before", "turn_score"))
ratings <- read_parquet("data-raw/output/itg_r2/ratings.parquet",
                        col_select = c("player_key", "player_name", "itg_rating", "avg_skill", "scoring_skill"))
wc_sim  <- read_parquet("data-raw/output/itg_r2/wc2027_simulation.parquet",
                        col_select = c("player_key", "player_name", "seed"))

t0 <- proc.time()[["elapsed"]]
acc <- fit_player_accuracy_table(visits, ratings = ratings, min_open_visits = 80L)
cli_alert_success("Fitted {nrow(acc)} players in {round(proc.time()[['elapsed']] - t0, 1)}s ({sum(acc$player_key %in% wc_sim$player_key)}/128 WC players)")

out_path <- "data-raw/output/itg_r2/player_accuracy.parquet"
write_parquet(sanitize_for_itg(acc), out_path)

# Strict int64 / Inf / NaN audit
tab <- read_parquet(out_path, as_data_frame = FALSE)
schema_types <- vapply(tab$schema$fields, function(fld) fld$type$ToString(), character(1))
n_int64 <- sum(grepl("int64", schema_types, ignore.case = TRUE))
stopifnot(n_int64 == 0L)
cli_alert_success("Wrote {out_path} ({round(file.info(out_path)$size / 1024, 1)} KB, int64={n_int64})")

wc_acc <- acc |>
  inner_join(wc_sim |> select(player_key, seed), by = "player_key") |>
  left_join(ratings |> select(player_key, itg_rating, avg_skill, scoring_skill), by = "player_key")

cat(sprintf("\nTour-wide (n=%d): median sigma_x=%.2fmm, sigma_y=%.2fmm, sigma_r=%.2fmm, drift_x=%.2fmm, left5=%.1f%%\n",
            nrow(acc), median(acc$sigma_x_mm), median(acc$sigma_y_mm), median(acc$sigma_r_mm),
            median(acc$drift_x_mm), 100 * median(acc$left5_share)))
cat(sprintf("WC Corr(accuracy_rating, scoring_skill) = %.4f (R2 = %.3f)\n",
            cor(wc_acc$accuracy_rating, wc_acc$scoring_skill, use = "complete.obs"),
            cor(wc_acc$accuracy_rating, wc_acc$scoring_skill, use = "complete.obs")^2))
cat(sprintf("WC Corr(sigma_y_mm, scoring_skill)      = %.4f (R2 = %.3f)\n",
            cor(wc_acc$sigma_y_mm, wc_acc$scoring_skill, use = "complete.obs"),
            cor(wc_acc$sigma_y_mm, wc_acc$scoring_skill, use = "complete.obs")^2))
cat(sprintf("WC Corr(sigma_x_mm, scoring_skill)      = %.4f (R2 = %.3f)\n",
            cor(wc_acc$sigma_x_mm, wc_acc$scoring_skill, use = "complete.obs"),
            cor(wc_acc$sigma_x_mm, wc_acc$scoring_skill, use = "complete.obs")^2))

cat("\n=== TOP 15 OVERALL GROUPING (WC 2027, n_open >= 500) ===\n")
print(wc_acc |> filter(n_open_visits >= 500L) |> arrange(sigma_r_mm) |>
        select(player_name, itg_rating, sigma_r_mm, sigma_x_mm, sigma_y_mm, drift_x_mm, accuracy_rating, clean_20_pct, grouping_style) |>
        head(15), n = 15, width = 140)

cat("\n=== TOP 12 VERTICAL TREBLE-WIRE LASERS (sigma_y_mm, n_open >= 500) ===\n")
print(wc_acc |> filter(n_open_visits >= 500L) |> arrange(sigma_y_mm) |>
        select(player_name, itg_rating, sigma_y_mm, sigma_x_mm, p_t20_est, drift_x_mm, accuracy_rating, n_open_visits) |>
        head(12), n = 12, width = 140)

cat("\n=== TOP 10 STRAIGHTEST HORIZONTAL ARMS (sigma_x_mm, n_open >= 500) ===\n")
print(wc_acc |> filter(n_open_visits >= 500L) |> arrange(sigma_x_mm) |>
        select(player_name, itg_rating, sigma_x_mm, sigma_y_mm, clean_20_pct, drift_x_mm, n_open_visits) |>
        head(10), n = 10, width = 140)

cat("\n=== BIGGEST LEFT-5 PULLERS vs RIGHT-1 PUSHERS (WC, n_open >= 800) ===\n")
print(wc_acc |> filter(n_open_visits >= 800L) |> arrange(drift_x_mm) |>
        select(player_name, drift_x_mm, left5_share, sigma_x_mm, sigma_y_mm, drift_label, n_open_visits) |>
        head(6), n = 6, width = 140)
print(wc_acc |> filter(n_open_visits >= 800L) |> arrange(desc(drift_x_mm)) |>
        select(player_name, drift_x_mm, left5_share, sigma_x_mm, sigma_y_mm, drift_label, n_open_visits) |>
        head(6), n = 6, width = 140)
