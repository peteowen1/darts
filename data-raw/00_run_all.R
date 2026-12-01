# 00_run_all.R — Full darts data harvest, modeling, validation & WC 2027 simulation pipeline
# Run sequentially from repo root (works on Windows and Linux/GitHub Actions)

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/darts"
source(file.path(pkg_root, "data-raw/01_scrape_majors_draw_odds.R"))
source(file.path(pkg_root, "data-raw/01b_scrape_eurotour.R"))
source(file.path(pkg_root, "data-raw/02_scrape_dartconnect_matches.R"))
source(file.path(pkg_root, "data-raw/02b_fill_2026_series.R"))
source(file.path(pkg_root, "data-raw/03_scrape_dartconnect_pbp.R"))
source(file.path(pkg_root, "data-raw/04_fit_validate_and_sim.R"))
