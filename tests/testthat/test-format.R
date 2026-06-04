make_peaks <- function() {
  data.frame(
    wn        = c(3320, 2956, 1714, 698),
    tm        = c(35,   60,   12,   30),
    intensity = c("s",  "m",  "vs", "s"),
    stringsAsFactors = FALSE
  )
}

test_that("format_peaks() returns a single character string", {
  out <- format_peaks(make_peaks())
  expect_type(out, "character")
  expect_length(out, 1L)
})

test_that("format_peaks() ends with a full stop", {
  expect_true(endsWith(format_peaks(make_peaks()), "."))
})

test_that("format_peaks() contains all wavenumbers", {
  out <- format_peaks(make_peaks())
  for (wn in c("3320", "2956", "1714", "698"))
    expect_true(grepl(wn, out, fixed = TRUE))
})

test_that("format_peaks() contains all intensity labels", {
  out <- format_peaks(make_peaks())
  expect_true(grepl("vs", out, fixed = TRUE))
  expect_true(grepl("(s)", out, fixed = TRUE))
  expect_true(grepl("(m)", out, fixed = TRUE))
})

test_that("format_peaks() errors on empty data.frame", {
  empty <- data.frame(wn = numeric(0), tm = numeric(0),
                      intensity = character(0))
  expect_error(format_peaks(empty))
})

test_that("format_peaks() starts with the nu-tilde symbol", {
  out <- format_peaks(make_peaks())
  expect_true(startsWith(out, "\u03bd\u0303max"))
})
