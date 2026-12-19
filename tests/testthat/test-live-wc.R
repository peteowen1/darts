test_that("parse_wc_live_wikitext ignores blank scores and locks real completed matches", {
  # Build minimal 8-section wikitext with blank scores in sections 2..8 and 1 real match in section 1
  sec1 <- paste(
    "=== Section 1 ===",
    "| RD1-seed01 = 1",
    "| RD1-team01 = {{PDCFlag|Luke Littler|avg=}}",
    "| RD1-score01 = '''3'''",
    "| RD1-seed02 = &nbsp;",
    "| RD1-team02 = {{PDCFlag|Christian Kist|avg=}}",
    "| RD1-score02 = 1",
    "| RD1-seed03 = 32",
    "| RD1-team03 = {{PDCFlag|Joe Cullen|avg=}}",
    "| RD1-score03 =",
    "| RD1-seed04 = &nbsp;",
    "| RD1-team04 = {{PDCFlag|Tommy Morris|avg=}}",
    "| RD1-score04 =",
    sep = "\n"
  )
  other_secs <- paste(sprintf("=== Section %d ===\n| RD1-score01=\n| RD1-seed02 = 16\n", 2:8), collapse = "\n")
  res <- parse_wc_live_wikitext(paste(sec1, other_secs, sep = "\n"))

  expect_equal(nrow(res), 1L)
  expect_equal(res$round[1], 1L)
  expect_equal(res$match_num[1], 1L)
  expect_equal(res$winner_key[1], "luke littler")
  expect_equal(res$score1[1], 3L)
  expect_equal(res$score2[1], 1L)
})

test_that("extract_wikitext_player handles #invoke:DartsRankings|PDCFlag with live avg=", {
  expect_equal(
    darts:::extract_wikitext_player("{{#invoke:DartsRankings|PDCFlag|Luke Littler|avg=101.54}}"),
    "Luke Littler"
  )
  expect_equal(
    darts:::extract_wikitext_player("{{#invoke:DartsRankings|PDCFlag|Gian van Veen|avg=97.81}}"),
    "Gian van Veen"
  )
})

test_that("parse_wc_live_wikitext parses unpadded Finals 8TeamBracket (QF/SF/Final)", {
  secs <- paste(sprintf("=== Section %d ===\n| RD1-score01=\n", 1:8), collapse = "\n")
  finals <- paste(
    "===Finals===",
    "| RD1-team1 = {{#invoke:DartsRankings|PDCFlag|Luke Littler|avg=100.04}}",
    "| RD1-score1 = 5",
    "| RD1-team2 = {{#invoke:DartsRankings|PDCFlag|Krzysztof Ratajski|avg=96.75}}",
    "| RD1-score2 = 0",
    "| RD2-team1 = {{#invoke:DartsRankings|PDCFlag|Luke Littler|avg=105.35}}",
    "| RD2-score1 = 6",
    "| RD2-team2 = {{#invoke:DartsRankings|PDCFlag|Ryan Searle|avg=93.31}}",
    "| RD2-score2 = 1",
    "| RD3-team1 = {{#invoke:DartsRankings|PDCFlag|Luke Littler|avg=106.00}}",
    "| RD3-score1 = 7",
    "| RD3-team2 = {{#invoke:DartsRankings|PDCFlag|Gian van Veen|avg=99.00}}",
    "| RD3-score2 = 1",
    sep = "\n"
  )
  res <- parse_wc_live_wikitext(paste(secs, finals, sep = "\n"))
  expect_equal(nrow(res), 3L)
  expect_equal(res$round, c(5L, 6L, 7L))
  expect_equal(res$winner_key, c("luke littler", "luke littler", "luke littler"))
  expect_equal(res$p1_avg, c(100.04, 105.35, 106.00), tolerance = 1e-6)
  expect_equal(res$p2_avg, c(96.75, 93.31, 99.00), tolerance = 1e-6)
})

test_that("parse_wc_live_wikitext warns when the Section headers are missing", {
  expect_warning(res <- parse_wc_live_wikitext("== Section 1 ==\nnothing else"), "of 8")
  expect_equal(nrow(res), 0L)
})
