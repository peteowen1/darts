test_that("bf_parse_market_bz2 extracts pre-off closing LTP and ignores in-play ticks", {
  tf <- tempfile(fileext = ".bz2")
  on.exit(unlink(tf), add = TRUE)

  lines <- c(
    '{"op":"mcm","pt":1000,"mc":[{"id":"1.999999","marketDefinition":{"eventId":"33001","eventTypeId":"3503","eventName":"Luke Littler v Michael van Gerwen","marketType":"MATCH_ODDS","name":"Match Odds","marketTime":"2025-12-28T20:00:00.000Z","inPlay":false,"status":"OPEN","runners":[{"id":101,"name":"Luke Littler","status":"ACTIVE"},{"id":102,"name":"Michael van Gerwen","status":"ACTIVE"}]},"rc":[{"id":101,"ltp":1.50},{"id":102,"ltp":3.00}]}]}',
    '{"op":"mcm","pt":2000,"mc":[{"id":"1.999999","rc":[{"id":101,"ltp":1.40},{"id":102,"ltp":3.40}]}]}',
    '{"op":"mcm","pt":3000,"mc":[{"id":"1.999999","marketDefinition":{"eventId":"33001","eventTypeId":"3503","inPlay":true,"status":"OPEN"},"rc":[{"id":101,"ltp":1.05},{"id":102,"ltp":18.0}]}]}',
    '{"op":"mcm","pt":4000,"mc":[{"id":"1.999999","marketDefinition":{"eventId":"33001","eventTypeId":"3503","inPlay":true,"status":"CLOSED","runners":[{"id":101,"name":"Luke Littler","status":"WINNER"},{"id":102,"name":"Michael van Gerwen","status":"LOSER"}]}}]}'
  )
  con <- bzfile(tf, open = "wt")
  writeLines(lines, con)
  close(con)

  res <- bf_parse_market_bz2(tf, event_type_id = "3503")
  expect_equal(nrow(res), 2L)
  expect_equal(res$open_ltp, c(1.50, 3.00))
  # Must capture 1.40 / 3.40 (last pre-off price), NOT 1.05 / 18.0 (in-play!)
  expect_equal(res$closing_ltp, c(1.40, 3.40))
  expect_equal(res$won, c(1L, 0L))
  expect_equal(sum(res$closing_fair_p), 1, tolerance = 1e-9)
  expect_equal(res$n_pre_off_updates, c(2L, 2L))

  # Non-darts eventTypeId must be skipped cleanly
  expect_null(bf_parse_market_bz2(tf, event_type_id = "7522"))
})

test_that("bf_parse_market_bz2 parses ASIAN_HANDICAP_DOUBLE_LINE multi-line pairs cleanly", {
  tf <- tempfile(fileext = ".bz2")
  on.exit(unlink(tf), add = TRUE)

  lines <- c(
    '{"op":"mcm","pt":1000,"mc":[{"id":"1.888888","marketDefinition":{"eventId":"33002","eventTypeId":"3503","eventName":"Player A v Player B","bettingType":"ASIAN_HANDICAP_DOUBLE_LINE","marketType":"HANDICAP","name":"Handicap","marketTime":"2025-12-20T20:00:00.000Z","inPlay":false,"status":"OPEN","runners":[{"id":10,"hc":-1.5,"name":"Player A","status":"ACTIVE"},{"id":20,"hc":1.5,"name":"Player B","status":"ACTIVE"},{"id":10,"hc":1.5,"name":"Player A","status":"ACTIVE"},{"id":20,"hc":-1.5,"name":"Player B","status":"ACTIVE"}]},"rc":[{"id":10,"hc":-1.5,"ltp":1.90},{"id":20,"hc":1.5,"ltp":2.00}]}]}',
    '{"op":"mcm","pt":2000,"mc":[{"id":"1.888888","marketDefinition":{"eventId":"33002","eventTypeId":"3503","inPlay":true,"status":"CLOSED","runners":[{"id":10,"hc":-1.5,"name":"Player A","status":"WINNER"},{"id":20,"hc":1.5,"name":"Player B","status":"LOSER"},{"id":10,"hc":1.5,"name":"Player A","status":"WINNER"},{"id":20,"hc":-1.5,"name":"Player B","status":"LOSER"}]}}]}'
  )
  con <- bzfile(tf, open = "wt")
  writeLines(lines, con)
  close(con)

  res <- bf_parse_market_bz2(tf, event_type_id = "3503")
  expect_equal(nrow(res), 4L)
  priced <- res[!is.na(res$closing_fair_p), ]
  expect_equal(nrow(priced), 2L)
  expect_equal(priced$handicap, c(-1.5, 1.5))
  expect_equal(sum(priced$closing_fair_p), 1, tolerance = 1e-9)
  expect_equal(priced$won, c(1L, 0L))
})
