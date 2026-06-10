make_peaks <- function() {
  data.frame(
    wn        = c(3320, 2956, 1714, 698),
    tm        = c(35,   60,   12,   30),
    intensity = c("s",  "m",  "vs", "s"),
    stringsAsFactors = FALSE
  )
}

# Helper: format with assignment disabled so tests are independent of the
# built-in functional-group table (which is tested separately in test-params.R).
no_assign_params <- function() ir_params(assignment_table = NULL)

test_that("format_peaks() returns a single character string", {
  out <- format_peaks(make_peaks(), no_assign_params())
  expect_type(out, "character")
  expect_length(out, 1L)
})

test_that("format_peaks() ends with a full stop", {
  expect_true(endsWith(format_peaks(make_peaks(), no_assign_params()), "."))
})

test_that("format_peaks() contains all wavenumbers", {
  out <- format_peaks(make_peaks(), no_assign_params())
  for (wn in c("3320", "2956", "1714", "698"))
    expect_true(grepl(wn, out, fixed = TRUE))
})

test_that("format_peaks() contains all intensity labels (no assignment)", {
  out <- format_peaks(make_peaks(), no_assign_params())
  expect_true(grepl("vs",  out, fixed = TRUE))
  expect_true(grepl("(s)", out, fixed = TRUE))
  expect_true(grepl("(m)", out, fixed = TRUE))
})

test_that("format_peaks() appends group labels when assignment_table is set", {
  out <- format_peaks(make_peaks(), ir_params())
  # With the default table, 2956 cm-1 falls in the C-H aliph region
  expect_true(grepl("C-H", out, fixed = TRUE))
  # Intensity labels still present, now followed by a comma and the group
  expect_true(grepl("(s,", out, fixed = TRUE))
  expect_true(grepl("(m,", out, fixed = TRUE))
})

test_that("format_peaks() errors on empty data.frame", {
  empty <- data.frame(wn = numeric(0), tm = numeric(0),
                      intensity = character(0))
  expect_error(format_peaks(empty, no_assign_params()))
})

test_that("format_peaks() starts with the nu-tilde symbol", {
  out <- format_peaks(make_peaks(), no_assign_params())
  expect_true(startsWith(out, "\u03bd\u0303max"))
})
