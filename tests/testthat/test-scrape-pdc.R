test_that("pdc_fetch_participants keeps paging past a short page", {
  pages <- list(100L, 41L, 17L, 0L)
  mk <- function(n, start) {
    list(data = lapply(seq_len(n), function(i) list(
      id = start + i,
      attributes = list(firstName = "A", lastName = paste0("P", start + i))
    )), meta = list(totalCount = 19108L))
  }
  calls <- 0L
  testthat::local_mocked_bindings(
    http_get_retry = function(url, ...) {
      calls <<- calls + 1L
      httr2::response(status_code = 200L,
        headers = list(`Content-Type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(mk(pages[[calls]], (calls - 1L) * 1000L), auto_unbox = TRUE)))
    }
  )
  res <- pdc_fetch_participants(max_pages = 10L, delay = 0)
  expect_equal(nrow(res), 158L)
  expect_equal(calls, 4L)
})
