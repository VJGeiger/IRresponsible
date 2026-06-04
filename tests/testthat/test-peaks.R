# ---------------------------------------------------------------------------
# find_peaks_ir
# ---------------------------------------------------------------------------

test_that("find_peaks_ir() returns integer vector", {
  x <- c(100, 90, 70, 90, 100)
  expect_type(find_peaks_ir(x, m = 1), "integer")
})

test_that("find_peaks_ir() finds a single clear minimum", {
  x   <- c(100, 99, 100, 99, 100, 99, 100, 30, 100, 99, 100, 99, 100)
  idx <- find_peaks_ir(x, m = 3)
  expect_true(8L %in% idx)
})

test_that("find_peaks_ir() finds multiple minima", {
  x   <- c(100, 90, 60, 90, 100, 90, 50, 90, 100)
  idx <- find_peaks_ir(x, m = 2)
  expect_true(3L %in% idx)
  expect_true(7L %in% idx)
})

test_that("find_peaks_ir() returns integer(0) on a flat vector", {
  expect_length(find_peaks_ir(rep(100, 25), m = 3), 0L)
})

test_that("find_peaks_ir() respects m: large m misses shallow peaks", {
  # Shallow dip at position 8 flanked by only 3 elevated points on each side
  x    <- c(100, 99, 100, 99, 100, 99, 100, 80, 100, 99, 100, 99, 100)
  idx_small <- find_peaks_ir(x, m = 2)
  idx_large <- find_peaks_ir(x, m = 6)
  expect_true(8L %in% idx_small)
  expect_false(8L %in% idx_large)
})

test_that("find_peaks_ir() errors on vector too short for m", {
  expect_error(find_peaks_ir(c(100, 50, 100), m = 5))
})


# ---------------------------------------------------------------------------
# assign_intensity
# ---------------------------------------------------------------------------

test_that("assign_intensity() returns correct labels with defaults", {
  labels <- assign_intensity(c(10, 30, 55, 80))
  expect_equal(labels, c("vs", "s", "m", "w"))
})

test_that("assign_intensity() boundary: value exactly at cutoff_vs → s", {
  p <- ir_params(cutoff_vs = 20)
  expect_equal(assign_intensity(20, p), "s")
})

test_that("assign_intensity() respects custom cutoffs", {
  p <- ir_params(cutoff_vs = 10, cutoff_s = 30, cutoff_m = 50)
  expect_equal(assign_intensity(c(5, 20, 40, 60), p), c("vs", "s", "m", "w"))
})


# ---------------------------------------------------------------------------
# pick_peaks — helpers
# ---------------------------------------------------------------------------

make_toy_spec <- function() {
  wn <- seq(4000, 500, by = -2)
  tm <- rep(98, length(wn))
  # Strong absorption near 3000 cm-1 (high-WN region)
  tm[which(abs(wn - 3000) < 40)] <- 15
  # Medium absorption near 1700 cm-1 (low-WN region)
  tm[which(abs(wn - 1700) < 25)] <- 50
  data.frame(wn = wn, tm = tm)
}

test_that("pick_peaks() returns data.frame with correct columns", {
  peaks <- pick_peaks(make_toy_spec())
  expect_s3_class(peaks, "data.frame")
  expect_named(peaks, c("wn", "tm", "intensity"))
})

test_that("pick_peaks() detects the strong high-WN peak", {
  peaks <- pick_peaks(make_toy_spec())
  expect_true(any(peaks$wn > 2900 & peaks$wn < 3100))
})

test_that("pick_peaks() detects the medium low-WN peak", {
  peaks <- pick_peaks(make_toy_spec())
  expect_true(any(peaks$wn > 1600 & peaks$wn < 1800))
})

test_that("pick_peaks() labels the strong peak as 'vs'", {
  peaks <- pick_peaks(make_toy_spec())
  high  <- peaks[peaks$wn > 2900 & peaks$wn < 3100, ]
  expect_true(all(high$intensity == "vs"))
})

test_that("pick_peaks() returns zero-row data.frame when nothing passes", {
  flat  <- data.frame(wn = seq(4000, 500, -4), tm = rep(98, 876))
  peaks <- pick_peaks(flat)
  expect_equal(nrow(peaks), 0L)
  expect_named(peaks, c("wn", "tm", "intensity"))
})

test_that("pick_peaks() output is sorted descending by wn", {
  peaks <- pick_peaks(make_toy_spec())
  if (nrow(peaks) > 1)
    expect_true(all(diff(peaks$wn) < 0))
})
