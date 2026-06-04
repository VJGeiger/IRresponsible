# Integration tests against the example spectra in inst/example_data/
# These test the full read → pick → format pipeline on realistic data.

ex_dir <- system.file("example_data", package = "IRresponsible")

skip_if_no_examples <- function() {
  skip_if(
    !nzchar(ex_dir) || !file.exists(file.path(ex_dir, "ethanol.csv")),
    "Example data not found — run devtools::install() first"
  )
}

# ── Ethanol ──────────────────────────────────────────────────────────────────

test_that("read_ir() parses ethanol example without NAs", {
  skip_if_no_examples()
  spec <- read_ir(file.path(ex_dir, "ethanol.csv"))
  expect_false(anyNA(spec$wn))
  expect_false(anyNA(spec$tm))
  expect_equal(max(spec$tm), 100, tolerance = 0.1)
})

test_that("pick_peaks() finds the ethanol C-O peak near 1089 cm-1", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "ethanol.csv"))
  peaks <- pick_peaks(spec)
  expect_true(any(peaks$wn > 1060 & peaks$wn < 1110),
              label = "Expected C-O stretch near 1089 cm-1")
})

test_that("the ethanol C-O peak is labelled vs", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "ethanol.csv"))
  peaks <- pick_peaks(spec)
  co    <- peaks[peaks$wn > 1060 & peaks$wn < 1110, ]
  expect_true(nrow(co) >= 1)
  expect_equal(co$intensity[1], "vs")
})

test_that("format_peaks() produces a string for ethanol", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "ethanol.csv"))
  peaks <- pick_peaks(spec)
  out   <- format_peaks(peaks)
  expect_true(grepl("ATR", out, fixed = TRUE))
  expect_true(endsWith(out, "."))
})

# ── Acetone ──────────────────────────────────────────────────────────────────

test_that("pick_peaks() finds the acetone C=O peak near 1715 cm-1", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "acetone.csv"))
  peaks <- pick_peaks(spec)
  expect_true(any(peaks$wn > 1700 & peaks$wn < 1730),
              label = "Expected C=O stretch near 1715 cm-1")
})

test_that("the acetone C=O peak is labelled vs", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "acetone.csv"))
  peaks <- pick_peaks(spec)
  co    <- peaks[peaks$wn > 1700 & peaks$wn < 1730, ]
  expect_true(nrow(co) >= 1)
  expect_equal(co$intensity[1], "vs")
})

test_that("acetone peak list contains no O-H peak (no broad band near 3300)", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "acetone.csv"))
  peaks <- pick_peaks(spec)
  # Acetone has no O-H; nothing should appear in 3100-3600 region
  expect_equal(nrow(peaks[peaks$wn > 3100 & peaks$wn < 3600, ]), 0L)
})

# ── Caffeine ─────────────────────────────────────────────────────────────────

test_that("pick_peaks() finds both caffeine C=O peaks", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "caffeine.csv"))
  peaks <- pick_peaks(spec)
  # C2 carbonyl ~1699
  expect_true(any(peaks$wn > 1685 & peaks$wn < 1715),
              label = "Expected C=O (C2) near 1699 cm-1")
  # C6 carbonyl ~1659
  expect_true(any(peaks$wn > 1645 & peaks$wn < 1675),
              label = "Expected C=O (C6) near 1659 cm-1")
})

test_that("both caffeine C=O peaks are labelled vs", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "caffeine.csv"))
  peaks <- pick_peaks(spec)
  carbonyl_region <- peaks[peaks$wn > 1640 & peaks$wn < 1720, ]
  expect_true(nrow(carbonyl_region) >= 2)
  expect_true(all(carbonyl_region$intensity == "vs"))
})

test_that("caffeine ring out-of-plane bend near 745 cm-1 is detected", {
  skip_if_no_examples()
  spec  <- read_ir(file.path(ex_dir, "caffeine.csv"))
  peaks <- pick_peaks(spec)
  expect_true(any(peaks$wn > 730 & peaks$wn < 760),
              label = "Expected ring OOP bend near 745 cm-1")
})

# ── Batch ────────────────────────────────────────────────────────────────────

test_that("batch_process() runs on example_data without error", {
  skip_if_no_examples()
  tmp <- tempdir()
  expect_no_error(
    batch_process(ex_dir, out_dir = tmp, save_png = FALSE, verbose = FALSE)
  )
  txt_files <- list.files(tmp, pattern = "_IRpeaks\\.txt$")
  expect_gte(length(txt_files), 3L)
})
