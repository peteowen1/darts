# 00_run_all.R — Full darts data harvest, modeling, validation & WC 2027 simulation pipeline
# Run sequentially from C:/dev/darts

source("C:/dev/darts/data-raw/01_scrape_majors_draw_odds.R")
source("C:/dev/darts/data-raw/02_scrape_dartconnect_matches.R")
source("C:/dev/darts/data-raw/03_scrape_dartconnect_pbp.R")
source("C:/dev/darts/data-raw/04_fit_validate_and_sim.R")
