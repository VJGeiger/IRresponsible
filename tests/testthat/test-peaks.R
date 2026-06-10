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
  # Shallow dip at position 5 (tm=85), deeper dip at position 9 (tm=20).
  # m=2 only looks 2 steps from pos 5 and accepts it.
  # m=6 looks 6 steps and sees the deeper dip at pos 9, so pos 5 is rejected.
  x <- c(100, 100, 100, 100, 85, 100, 100, 100, 20, 100,
         100, 100, 100, 100, 100, 100, 100, 100, 100, 100)
  idx_small <- find_peaks_ir(x, m = 2)
  idx_large <- find_peaks_ir(x, m = 6)
  expect_true(5L  %in% idx_small)
  expect_false(5L %in% idx_large)
})

test_that("find_peaks_ir() errors on vector too short for m", {
  expect_error(find_peaks_ir(c(100, 50, 100), m = 5))
})


# ---------------------------------------------------------------------------
# assign_intensity
# ---------------------------------------------------------------------------

test_that("assign_intensity() returns correct labels", {
  # Flat spectrum mean ~95 -> diffcrit = 5
  # thr_vs = 50 - 10 = 40, thr_s = 75 - 10 = 65, thr_m = 90 - 10 = 80
  spec_tm <- rep(95, 400)
  labels  <- assign_intensity(c(10, 50, 70, 85), spec_tm)
  expect_equal(labels, c("vs", "s", "m", "w"))
})

test_that("assign_intensity() shifts thresholds for highly absorbing spectrum", {
  # Heavy absorber: mean ~60 -> diffcrit = 40
  # thr_vs = 50 - 80 = -30, thr_s = 75 - 80 = -5, thr_m = 90 - 80 = 10
  # Everything above 10 is labelled w
  spec_tm <- c(rep(95, 100), rep(5, 100))  # mean ~50, diffcrit ~50
  labels  <- assign_intensity(c(15, 30, 60), spec_tm)
  expect_true(all(labels == "w"))
})

test_that("assign_intensity() respects custom anchors", {
  spec_tm <- rep(95, 400)   # diffcrit = 5
  p       <- ir_params(anchor_vs = 40, anchor_s = 60, anchor_m = 80)
  # thr_vs=30, thr_s=50, thr_m=70
  labels  <- assign_intensity(c(10, 40, 60, 75), spec_tm, p)
  expect_equal(labels, c("vs", "s", "m", "w"))
})


# ---------------------------------------------------------------------------
# pick_peaks
# ---------------------------------------------------------------------------

make_toy_spec <- function() {
  wn <- seq(4000, 500, by = -2)
  tm <- rep(98, length(wn))
  # Strong V-shaped absorption near 3000 cm-1 (high-WN region)
  idx_high <- which(abs(wn - 3000) < 40)
  tm[idx_high] <- 98 - (40 - abs(wn[idx_high] - 3000)) * (83 / 40)
  # Medium V-shaped absorption near 1700 cm-1 (low-WN region)
  idx_low <- which(abs(wn - 1700) < 25)
  tm[idx_low] <- 98 - (25 - abs(wn[idx_low] - 1700)) * (48 / 25)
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

# ---------------------------------------------------------------------------
# pick_peaks -- report_peaks filtering
# ---------------------------------------------------------------------------

test_that("pick_peaks() with report_peaks restricts output to matching wavenumbers", {
  spec  <- make_toy_spec()
  p     <- ir_params(report_peaks = 3000, report_tolerance = 50)
  peaks <- pick_peaks(spec, p)
  expect_true(nrow(peaks) >= 1L)
  expect_true(all(peaks$wn > 2950 & peaks$wn < 3050))
})

test_that("pick_peaks() with report_peaks = NULL returns all peaks", {
  spec       <- make_toy_spec()
  peaks_all  <- pick_peaks(spec, ir_params(report_peaks = NULL))
  peaks_filt <- pick_peaks(spec, ir_params(report_peaks = 3000,
                                           report_tolerance = 50))
  expect_gte(nrow(peaks_all), nrow(peaks_filt))
})

test_that("pick_peaks() returns empty frame when no peak matches report_peaks", {
  spec  <- make_toy_spec()
  p     <- ir_params(report_peaks = 500, report_tolerance = 5)
  peaks <- pick_peaks(spec, p)
  expect_equal(nrow(peaks), 0L)
})
