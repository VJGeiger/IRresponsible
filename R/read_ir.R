#' Read, preprocess, and normalise an IR spectrum from a CSV file
#'
#' Reads a two-column CSV and auto-detects the format: separator (comma,
#' semicolon, or tab), number format (European or standard), and the number
#' of non-data header lines (0-3). Then runs the preprocessing pipeline:
#'
#' 1. **Clip** values above `params$clip_ceiling`.
#' 2. **Shift** maximum to 100% by subtracting an offset from the whole spectrum.
#' 3. **Baseline correction** (only when baseline drift in transparent regions
#'    exceeds `params$baseline_drift_thr`). THIS IS STILL EXPERIMENTAL
#'
#' @param path   Character. Full path to a CSV file.
#' @param params A parameter list from [IRresponsible::ir_params()].
#'
#' @return A `data.frame` with columns `wn` and `tm` (range 0-100).
#'
#' @examples
#' \dontrun{
#' spec <- read_ir("spectrum.csv")
#' }
#'
#' @importFrom stats smooth.spline predict
#' @export
read_ir <- function(path, params = ir_params()) {
  if (!file.exists(path))
    stop("File not found: ", path)

  # ----Auto-detect format---------------------------------------------------
  raw_lines <- readLines(path, n = 10, warn = FALSE)

  # Detect separator: try ";", ",", "\t" in that order of preference
  sep <- .detect_sep(raw_lines)

  # Detect number of non-data header lines (0-3): a data line has two numeric
  # fields after splitting. Walk from top until we find a numeric-looking line.
  skip <- .detect_skip(raw_lines, sep)

  # Read with detected sep, no header (header lines already counted in skip)
  raw <- read.csv(
    path,
    header           = FALSE,
    stringsAsFactors = FALSE,
    sep              = sep,
    skip             = skip
  )

  if (ncol(raw) < 2L)
    stop(
      "Could not parse two columns from: ", basename(path), "\n",
      "  Detected sep = '", sep, "', skip = ", skip, ".\n",
      "  Check the file format."
    )

  # Detect number format: European ("1.234,56") vs standard ("1234.56")
  sample_val <- as.character(raw[[1L]][1L])
  parse_num  <- .detect_number_format(sample_val)

  wn <- parse_num(as.character(raw[[1L]]))
  tm <- parse_num(as.character(raw[[2L]]))

  if (any(is.na(wn)) || any(is.na(tm)))
    warning(
      "NAs after numeric conversion in: ", basename(path), "\n",
      "  Detected sep = '", sep, "', skip = ", skip, ".\n",
      "  If incorrect, the file format may be unusual."
    )
  
  # Auto-scale: if transmission is in 0-1 range, convert to percentage
  if (max(tm, na.rm = TRUE) < 2) tm <- tm * 100
  
  # ----Preprocessing--------------------------------------------------------

  # Step 1: clip artefact spikes
  tm[tm > params$clip_ceiling] <- params$clip_ceiling
  
  # Step 2: baseline offset correction
  # If the baseline sits above 100 (instrument drift), shift everything down.
  # The highest three are used to not be deterred by one noise.
  highest3_mean <- mean(sort(tm, decreasing = TRUE)[1:3], na.rm = TRUE)
  offset    <- highest3_mean - 100
  if (offset > 0) tm <- tm - offset

  # Step 3: optional baseline slope correction
  # Only correct when there is a genuine slope across the spectrum, not just
  # noise variance. Slope is measured as the difference between spline
  # predictions at the lowest and highest transparent-region wavenumbers.
  transparent <- (wn < 700) | (wn > 1850 & wn < 2100) |
    (wn > 2200 & wn < 2700) | (wn > 3700)
  n_pts <- sum(transparent, na.rm = TRUE)
  
  if (params$correct_baseline && n_pts >= 20L) {
    tm_transp <- tm[transparent]
    wn_transp <- wn[transparent]
    
    # Fit a simple linear trend through transparent regions
    lin_fit     <- lm(tm_transp ~ wn_transp)
    slope       <- coef(lin_fit)[2]
    # How much does the linear baseline drift across the full spectral range?
    wn_range    <- max(wn) - min(wn)
    linear_drift <- abs(slope * wn_range)
    
    if (linear_drift > params$baseline_drift_thr) {
      # Subtract only the linear component
      baseline <- coef(lin_fit)[1] + coef(lin_fit)[2] * wn
      tm       <- tm - (baseline - mean(baseline))
      tm[tm < 0] <- 0
    }
  }
  
  data.frame(wn = wn, tm = tm)
}

# -----Internal helpers for format auto-detection----------------------------

### detect the separator of a file from the standard , ; \t
#' @keywords internal
.detect_sep <- function(lines) {
  # Count occurrences in first few non-empty lines
  non_empty <- lines[nzchar(trimws(lines))]
  if (length(non_empty) == 0L) return(";")
  sample    <- paste(non_empty[seq_len(min(4L, length(non_empty)))],
                     collapse = "\n")
  counts    <- c(
    ";"  = nchar(sample) - nchar(gsub(";",  "", sample, fixed = TRUE)),
    ","  = nchar(sample) - nchar(gsub(",",  "", sample, fixed = TRUE)),
    "\t" = nchar(sample) - nchar(gsub("\t", "", sample, fixed = TRUE))
  )
  names(which.max(counts))
}

### detects how many lines are on top of the actual spectrum
#' @keywords internal
.detect_skip <- function(lines, sep) {
  for (i in seq_along(lines)) {
    parts <- trimws(strsplit(lines[[i]], sep, fixed = TRUE)[[1L]])
    if (length(parts) >= 2L) {
      # Strip European formatting and try to parse both fields
      v1 <- suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", parts[1L]))))
      v2 <- suppressWarnings(as.numeric(gsub(",", ".", gsub("\\.", "", parts[2L]))))
      if (is.finite(v1) && is.finite(v2)) return(i - 1L)
    }
  }
  0L
}

### detects the numbering format and converts
#' @keywords internal
.detect_number_format <- function(sample_val) {
  # European: period as thousands separator, comma as decimal
  # e.g. "1.234,56" or "4000,00"
  # Standard: plain decimal point, e.g. "4000.00"
  if (grepl(",", sample_val, fixed = TRUE)) {
    # Has a comma -- European decimal
    function(x) as.numeric(gsub(",", ".", gsub("\\.", "", x)))
  } else {
    # Standard
    function(x) as.numeric(x)
  }
}
