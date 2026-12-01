test_that("parse_dc_games_payload and compute_match_pbp_metrics parse legs and visits accurately", {
  mock_props <- list(
    matchInfo = list(
      id = "mock_m1",
      tournament_id = "pdcpc26e01",
      competition_title = "Players Championship 01",
      event_title = "PC01",
      home_label = "Littler",
      away_label = "Humphries"
    ),
    segments = list(
      list(
        list(
          list(
            set_index = 1L,
            set_game_number = 1L,
            game_name = "501 SIDO",
            winner_index = 0L,
            starting_opponent_index = 0L,
            duration = "01:15",
            is_nine_darter = FALSE,
            home = list(ppr = "125.25", darts_thrown = 12L, ending_points = 0L),
            away = list(ppr = "100.00", darts_thrown = 9L, ending_points = 201L),
            turns = list(
              list(
                home = list(name = "Luke Littler", is_starting_opponent = TRUE, current_score = 321L, turn_score = 180L, notable = 180L),
                away = list(name = "Luke Humphries", is_starting_opponent = FALSE, current_score = 401L, turn_score = 100L, notable = NULL)
              ),
              list(
                home = list(name = "Luke Littler", is_starting_opponent = TRUE, current_score = 181L, turn_score = 140L, notable = 140L),
                away = list(name = "Luke Humphries", is_starting_opponent = FALSE, current_score = 261L, turn_score = 140L, notable = 140L)
              ),
              list(
                home = list(name = "Luke Littler", is_starting_opponent = TRUE, current_score = 41L, turn_score = 140L, notable = 140L),
                away = list(name = "Luke Humphries", is_starting_opponent = FALSE, current_score = 201L, turn_score = 60L, notable = NULL)
              ),
              list(
                home = list(name = "Luke Littler", is_starting_opponent = TRUE, current_score = 0L, turn_score = 41L, notable = "DO (3)"),
                away = list(name = "Luke Humphries", is_starting_opponent = FALSE, current_score = NULL, turn_score = NULL, notable = NULL)
              )
            )
          )
        )
      )
    )
  )

  parsed <- parse_dc_games_payload(mock_props)
  expect_equal(nrow(parsed$legs), 1L)
  expect_true(parsed$legs$is_hold[1])
  expect_equal(parsed$legs$winner_darts[1], 12L)
  expect_equal(nrow(parsed$visits), 7L)

  m <- compute_match_pbp_metrics(parsed$visits, parsed$legs)
  lit <- m[m$player_key == "luke littler", ]
  expect_equal(lit$n_180, 1L)
  expect_equal(lit$first9_avg, (180 + 140 + 140) / 3)
  expect_equal(lit$co_attempts, 1L)
  expect_equal(lit$co_hits, 1L)
  expect_equal(lit$avg_co_darts, 3)
  expect_equal(lit$holds, 1L)
})
