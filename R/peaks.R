#' Find local minima in a transmission spectrum
#'
#' A point is accepted as a local minimum (i.e. an absorption peak) when all
#' `m` neighbouring points on each side have strictly higher transmission.
#' This is equivalent to finding local maxima in absorbance without converting
#' the data.
#'
#' @param x Numeric vector of transmission values, as in the `tm` column
#'   returned by [IRresponsible::read_ir()].
#' @param m Integer half-window size. All `m` points immediately to the left
#'   **and** right of a candidate must be strictly greater. Larger values
#'   suppress noise peaks and shallow shoulders; smaller values catch subtle
#'   features. Defaults to `ir_params()$peak_m` (= 5).
#'
#' @return Integer vector of indices into `x` at local minima.
#'   Returns `integer(0)` if no minima are found.
#'
#' @examples
#' # Three clear dips at positions 3, 7, and 11
#' x <- c(100, 90, 70, 90, 100, 95, 40, 95, 100, 88, 60, 88, 100)
#' find_peaks_ir(x, m = 2)
#'
#' @export
find_peaks_ir <- function(x, m = ir_params()$peak_m) {
  stopifnot(
    "x must be numeric"               = is.numeric(x),
    "x must have at least 2*m+2 pts"  = length(x) > 2L * m + 1L,
    "m must be >= 1"                  = m >= 1L
  )

  y          <- -x    # invert: minima in x become maxima in y
  shape      <- diff(sign(diff(y, na.pad = FALSE)))
  candidates <- which(shape < 0L) + 1L

  keep <- vapply(candidates, function(i) {
    lo       <- max(1L,          i - m)
    hi       <- min(length(y),   i + m)
    left_ok  <- all(y[lo:(i - 1L)] <= y[i])
    right_ok <- all(y[(i + 1L):hi] <= y[i])
    if (left_ok && right_ok) i else NA_integer_
  }, integer(1L))

  sort(keep[!is.na(keep)])
}


#' Assign intensity labels to absorption peaks
#'
#' Each peak is classified individually by its absolute transmission value
#' after normalisation to 100 %. The four classes and their default
#' transmission boundaries are:
#'
#' | Label | Meaning     | Default range (% T) |
#' |-------|-------------|---------------------|
#' | vs    | very strong | < `cutoff_vs` (20)  |
#' | s     | strong      | `cutoff_vs`–`cutoff_s` (20–40) |
#' | m     | medium      | `cutoff_s`–`cutoff_m` (40–65) |
#' | w     | weak        | ≥ `cutoff_m` (65)   |
#'
#' All cutoffs are set via [IRresponsible::ir_params()].
#'
#' @param tm     Numeric vector of transmission values (0–100) for each peak.
#' @param params A parameter list from [IRresponsible::ir_params()].
#'
#' @return Character vector of the same length as `tm`, with values `"vs"`,
#'   `"s"`, `"m"`, or `"w"`.
#'
#' @examples
#' assign_intensity(c(10, 30, 55, 80))
#'
#' # Custom cutoffs
#' p <- ir_params(cutoff_vs = 15, cutoff_s = 35, cutoff_m = 60)
#' assign_intensity(c(10, 30, 55, 80), params = p)
#'
#' @export
assign_intensity <- function(tm, params = ir_params()) {
  stopifnot("tm must be numeric" = is.numeric(tm))
  ifelse(tm < params$cutoff_vs, "vs",
    ifelse(tm < params$cutoff_s,  "s",
      ifelse(tm < params$cutoff_m, "m", "w")))
}


#' Pick significant absorption peaks from a normalised IR spectrum
#'
#' Calls [IRresponsible::find_peaks_ir()] to locate all local minima, then applies a
#' mean-based significance filter separately for wavenumbers above and below
#' 2000 cm\eqn{^{-1}}. The split is necessary because the 2000–2500
#' cm\eqn{^{-1}} window is routinely suppressed in ATR spectra; a single
#' global threshold would either reject real fingerprint peaks or pass noise in
#' the high-wavenumber region.
#'
#' Loosen or tighten the filters via `threshold_high_wn_mult` and
#' `threshold_low_wn_mult` in [IRresponsible::ir_params()].
#'
#' @param spec   A `data.frame` with columns `wn` and `tm`, as returned by
#'   [IRresponsible::read_ir()].
#' @param params A parameter list from [IRresponsible::ir_params()].
#'
#' @return A `data.frame` with columns:
#'   \describe{
#'     \item{`wn`}{Wavenumber (cm\eqn{^{-1}}), sorted descending.}
#'     \item{`tm`}{Transmission (%) at the peak minimum.}
#'     \item{`intensity`}{Intensity label: `"vs"`, `"s"`, `"m"`, or `"w"`.}
#'   }
#'   Returns a zero-row `data.frame` (with the same columns) when no peaks
#'   survive the filter.
#'
#' @examples
#' \dontrun{
#' spec  <- read_ir("spectrum.csv")
#' peaks <- pick_peaks(spec)
#' peaks
#'
#' # If too few peaks are found, loosen the fingerprint threshold
#' p     <- ir_params(threshold_low_wn_mult = 1.15)
#' peaks <- pick_peaks(spec, params = p)
#' }
#'
#' @export
pick_peaks <- function(spec, params = ir_params()) {
  stopifnot(
    "spec must be a data.frame"              = is.data.frame(spec),
    "spec must have columns 'wn' and 'tm'"   = all(c("wn", "tm") %in% names(spec))
  )

  idx        <- find_peaks_ir(spec$tm, m = params$peak_m)
  candidates <- data.frame(wn = spec$wn[idx], tm = spec$tm[idx])

  mean_high <- mean(spec$tm[spec$wn > 2000], na.rm = TRUE)
  mean_low  <- mean(spec$tm[spec$wn < 2000], na.rm = TRUE)

  thr_high  <- mean_high * params$threshold_high_wn_mult
  thr_low   <- mean_low  * params$threshold_low_wn_mult

  kept <- candidates[
    (candidates$wn > 2000 & candidates$tm < thr_high) |
    (candidates$wn < 2000 & candidates$tm < thr_low),
  ]

  if (nrow(kept) == 0L) {
    return(data.frame(wn        = numeric(0),
                      tm        = numeric(0),
                      intensity = character(0)))
  }

  kept$intensity <- assign_intensity(kept$tm, params)
  kept[order(kept$wn, decreasing = TRUE), ]
}
