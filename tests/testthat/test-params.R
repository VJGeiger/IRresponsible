test_that("ir_params() returns a list with all expected names", {
  p <- ir_params()
  expect_type(p, "list")
  expect_named(p, c("peak_m", "threshold_high_wn_mult", "threshold_low_wn_mult",
                    "cutoff_vs", "cutoff_s", "cutoff_m",
                    "csv_sep", "csv_skip", "col_wn", "col_tm"))
})

test_that("ir_params() defaults are correct", {
  p <- ir_params()
  expect_equal(p$peak_m,    5L)
  expect_equal(p$cutoff_vs, 20)
  expect_equal(p$cutoff_s,  40)
  expect_equal(p$cutoff_m,  65)
  expect_equal(p$csv_sep,   ";")
})

test_that("ir_params() coerces peak_m and csv_skip to integer", {
  p <- ir_params(peak_m = 7, csv_skip = 3)
  expect_type(p$peak_m,   "integer")
  expect_type(p$csv_skip, "integer")
})

test_that("ir_params() validates cutoff ordering", {
  expect_error(ir_params(cutoff_vs = 50, cutoff_s = 40), "cutoff_s must be > cutoff_vs")
  expect_error(ir_params(cutoff_s  = 50, cutoff_m = 40), "cutoff_m must be > cutoff_s")
  expect_error(ir_params(cutoff_m  = 100),               "cutoff_m must be < 100")
})

test_that("ir_params() validates peak_m", {
  expect_error(ir_params(peak_m = 0), "peak_m must be a positive integer")
})

test_that("ir_params() validates col_wn != col_tm", {
  expect_error(ir_params(col_wn = 1, col_tm = 1), "col_wn and col_tm must differ")
})

test_that("ir_params() accepts overrides", {
  p <- ir_params(peak_m = 10, cutoff_vs = 15, cutoff_s = 30, cutoff_m = 55)
  expect_equal(p$peak_m,    10L)
  expect_equal(p$cutoff_vs, 15)
  expect_equal(p$cutoff_s,  30)
  expect_equal(p$cutoff_m,  55)
})
