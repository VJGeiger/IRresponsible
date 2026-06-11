#' Find local minima in a transmission spectrum
#'
#' A point is accepted as a local minimum (absorption peak) when all `m`
#' neighbouring points on each side have strictly higher transmission.
#'
#' @param x Numeric vector of transmission values.
#' @param m Integer. Number of neighbouring points on each side that must have
#'   strictly higher transmission for a point to qualify as a peak. Default `5`.
#'
#' @return Integer vector of indices into `x` at local minima.
#'
#' @examples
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

  y          <- -x
  shape      <- diff(sign(diff(y, na.pad = FALSE)))
  candidates <- which(shape < 0L) + 1L

  keep <- vapply(candidates, function(i) {
    lo       <- max(1L,        i - m)
    hi       <- min(length(y), i + m)
    left_ok  <- all(y[lo:(i - 1L)] < y[i])
    right_ok <- all(y[(i + 1L):hi] < y[i])
    if (left_ok && right_ok) i else NA_integer_
  }, integer(1L))

  sort(keep[!is.na(keep)])
}


#' Assign intensity labels to absorption peaks
#'
#' Uses the spectrum mean to compute a per-spectrum correction factor
#' `diffcrit = median(spec_tm) - mean(spec_tm)`, then applies it to the anchor points:
#'
#' | Label | Effective cutoff              |
#' |-------|-------------------------------|
#' | vs    | < `anchor_vs - 2 * diffcrit`  |
#' | s     | < `anchor_s  - 2 * diffcrit`  |
#' | m     | < `anchor_m  - 2 * diffcrit`  |
#' | w     | >= effective medium cutoff    |
#'
#' This mirrors the original script logic: a highly absorbing spectrum
#' (low mean, large diffcrit) shifts all thresholds down so that peaks
#' are labelled relative to the spectrum's own absorption level rather
#' than against fixed global values.
#'
#' @param tm       Numeric vector of transmission values for each peak.
#' @param spec_tm  Numeric vector of transmission values for the full spectrum,
#'   used to compute the correction factor.
#' @param params   A parameter list from [IRresponsible::ir_params()].
#'
#' @return Character vector of the same length as `tm`.
#'
#' @examples
#' spec_tm <- c(rep(95, 200), rep(15, 10), rep(95, 200))
#' assign_intensity(c(10, 40, 70, 90), spec_tm)
#'
#' @export
assign_intensity <- function(tm, spec_tm, params = ir_params()) {
  stopifnot(
    "tm (transmission) must be numeric"      = is.numeric(tm),
    "spec_tm must be numeric" = is.numeric(spec_tm)
  )
  
  diffcrit <- median(spec_tm, na.rm = TRUE) - mean(spec_tm, na.rm = TRUE)
  thr_vs   <- params$anchor_vs - 2 * diffcrit # 25%
  thr_s    <- params$anchor_s  - 2 * diffcrit # 50%
  thr_m    <- params$anchor_m  - 2 * diffcrit # 75%
  ifelse(tm < thr_vs, "vs",
    ifelse(tm < thr_s, "s",
      ifelse(tm < thr_m, "m", "w")))
}


#' Pick significant absorption peaks from a preprocessed IR spectrum
#'
#' Locates local minima with [IRresponsible::find_peaks_ir()], filters them
#' using a spectrum-relative significance threshold derived from the spectrum
#' mean (`crit`), then assigns intensity labels with
#' [IRresponsible::assign_intensity()].
#'
#' The C-H region (2800-3150 cm\eqn{^{-1}}) uses a looser filter controlled
#' by `params$ch_region_mult`, matching the original script behaviour.
#'
#' @param spec   A `data.frame` with columns `wn` and `tm`, as returned by
#'   [IRresponsible::read_ir()].
#' @param params A parameter list from [IRresponsible::ir_params()].
#'
#' @return A `data.frame` with columns `wn`, `tm`, and `intensity`, sorted
#'   by descending wavenumber. Returns a zero-row data.frame if no peaks pass.
#'
#' @examples
#' \dontrun{
#' spec  <- read_ir("spectrum.csv")
#' peaks <- pick_peaks(spec)
#' }
#'
#' @export
pick_peaks <- function(spec, params = ir_params()) {
  stopifnot(
    "spec must be a data.frame"            = is.data.frame(spec),
    "spec must have columns 'wn' and 'tm'" = all(c("wn", "tm") %in% names(spec))
  )

  idx        <- find_peaks_ir(spec$tm, m = params$peak_m)
  candidates <- data.frame(wn = spec$wn[idx], tm = spec$tm[idx])

  # Spectrum-relative significance threshold (original: crit = mean of spectrum)
  crit <- mean(spec$tm, na.rm = TRUE)

  # C-H region gets a looser filter; everything else must be below crit
  ch_thr <- crit + params$ch_region_mult * (100 - crit)

  in_ch  <- candidates$wn >= 2800 & candidates$wn <= 3150
  kept   <- candidates[
    (in_ch  & candidates$tm < ch_thr) |
    (!in_ch & candidates$tm < crit),
  ]

  if (nrow(kept) == 0L)
    return(data.frame(wn = numeric(0), tm = numeric(0),
                      intensity = character(0)))

  kept$intensity <- assign_intensity(kept$tm, spec$tm, params)
  result <- kept[order(kept$wn, decreasing = TRUE), ]

  .filter_to_report_peaks(result, params)
}
