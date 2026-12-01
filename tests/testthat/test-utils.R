test_that("normalize_player_name handles Last, First and aliases cleanly", {
  expect_equal(normalize_player_name("Littler, Luke"), "Luke Littler")
  expect_equal(normalize_player_name("van Gerwen, Michael"), "Michael van Gerwen")
  expect_equal(normalize_player_name("O'Connor, William"), "William O'Connor")
  expect_equal(normalize_player_name("De Decker, Mike"), "Mike De Decker")
  expect_equal(normalize_player_name("(1) Luke Littler (ENG)"), "Luke Littler")
  expect_equal(make_player_key("José de Sousa"), "jose de sousa")
  expect_equal(make_player_key("Jeffrey De Zwaan"), make_player_key("Jeffrey de Zwaan"))
})

test_that("classify_tour_tier assigns expected tiers", {
  expect_equal(classify_tour_tier("PDC World Championship 2026"), "major_tv")
  expect_equal(classify_tour_tier("Players Championship 01"), "players_championship")
  expect_equal(classify_tour_tier("PDC Netherlands/Belgium World Championship Qualifier 2026"), "qualifier")
  expect_equal(classify_tour_tier("PDC Challenge Tour 2026 Event 04"), "challenge_tour")
  expect_equal(classify_tour_tier("PDC Women's Series 2026 Event 12"), "womens_series")
  expect_equal(classify_tour_tier("PDC China Pro Tour - 2026"), "regional")
})
