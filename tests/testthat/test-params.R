test_that("ir_params() returns a list with all expected names", {
  p <- ir_params()
  expect_type(p, "list")
  expect_named(p, c("peak_m", "anchor_vs", "anchor_s", "anchor_m",
                    "clip_ceiling", "baseline_drift_thr", "smooth_span",
                    "ch_region_mult", "assignment_table",
                    "report_peaks", "report_tolerance", "correct_baseline"),
               ignore.order = TRUE)
})

test_that("ir_params() defaults are correct", {
  p <- ir_params()
  expect_equal(p$peak_m,             5L)
  expect_equal(p$anchor_vs,          25)
  expect_equal(p$anchor_s,           50)
  expect_equal(p$anchor_m,           75)
  expect_equal(p$clip_ceiling,       100)
  expect_equal(p$baseline_drift_thr, 5)
  expect_equal(p$smooth_span,        0.5)
  expect_equal(p$ch_region_mult,     0.33)
  expect_null(p$report_peaks)
  expect_equal(p$report_tolerance,   15)
})

test_that("ir_params() coerces peak_m to integer", {
  p <- ir_params(peak_m = 7)
  expect_type(p$peak_m, "integer")
})

test_that("ir_params() validates anchor ordering", {
  expect_error(ir_params(anchor_vs = 80, anchor_s = 70), "anchor_s must be > anchor_vs")
  expect_error(ir_params(anchor_s  = 80, anchor_m = 70), "anchor_m must be > anchor_s")
  expect_error(ir_params(anchor_m  = 100),               "anchor_m must be < 100")
})

test_that("ir_params() validates peak_m", {
  expect_error(ir_params(peak_m = 0), "peak_m must be a positive integer")
})

test_that("ir_params() validates clip_ceiling >= 100", {
  expect_error(ir_params(clip_ceiling = 99), "clip_ceiling must be >= 100")
})

test_that("ir_params() validates smooth_span in (0, 1]", {
  expect_error(ir_params(smooth_span = 0),   "smooth_span must be in")
  expect_error(ir_params(smooth_span = 1.1), "smooth_span must be in")
})

test_that("ir_params() accepts anchor overrides", {
  p <- ir_params(peak_m = 10, anchor_vs = 40, anchor_s = 65, anchor_m = 85)
  expect_equal(p$peak_m,    10L)
  expect_equal(p$anchor_vs, 40)
})

test_that("ir_params() accepts report_peaks as numeric vector", {
  p <- ir_params(report_peaks = c(2924, 1714, 698))
  expect_equal(p$report_peaks, c(2924, 1714, 698))
})

test_that("ir_params() accepts report_peaks = NULL", {
  expect_null(ir_params(report_peaks = NULL)$report_peaks)
})

test_that("ir_params() validates report_peaks is numeric", {
  expect_error(ir_params(report_peaks = "1714"), "report_peaks must be a numeric vector")
})

test_that("ir_params() validates report_tolerance is positive", {
  expect_error(ir_params(report_tolerance = 0),  "report_tolerance must be a positive number")
  expect_error(ir_params(report_tolerance = -5), "report_tolerance must be a positive number")
})

test_that("ir_params() validates assignment_table structure", {
  expect_error(ir_params(assignment_table = data.frame(a = 1)),
               "assignment_table needs columns wn_high, wn_low, label")
})

test_that("ir_params() accepts assignment_table = NULL", {
  expect_null(ir_params(assignment_table = NULL)$assignment_table)
})
