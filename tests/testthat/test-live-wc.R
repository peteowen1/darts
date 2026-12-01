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
