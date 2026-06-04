#' Format a peak list as publication-ready text
#'
#' Produces the standard IR reporting string used in journals such as
#' *Organic Letters*, *JACS*, and *Angewandte Chemie*:
#'
#' ```
#' ν̃max (ATR) / cm⁻¹: 3320 (s), 2956 (m), 1714 (vs), 1254 (m), 698 (s).
#' ```
#'
#' Peaks are listed in **decreasing** wavenumber order (as returned by
#' [IRresponsible::pick_peaks()]). The final entry is followed by a full stop.
#'
#' @param peaks A `data.frame` with columns `wn`, `tm`, and `intensity`, as
#'   returned by [IRresponsible::pick_peaks()].
#'
#' @return A single character string ready to paste into a manuscript or ESI.
#'
#' @examples
#' peaks <- data.frame(
#'   wn        = c(3320, 2956, 1714, 1254, 698),
#'   tm        = c(35,   60,   12,   55,   30),
#'   intensity = c("s",  "m",  "vs", "m",  "s"),
#'   stringsAsFactors = FALSE
#' )
#' cat(format_peaks(peaks), "\n")
#'
#' @export
format_peaks <- function(peaks) {
  if (!is.data.frame(peaks) || nrow(peaks) == 0L)
    stop(
      "peaks is empty or not a data.frame. ",
      "Check pick_peaks() output or loosen threshold params."
    )
  stopifnot(all(c("wn", "intensity") %in% names(peaks)))

  # Non-breaking space between number and label keeps them together in PDF/HTML
  entries <- paste0(round(peaks$wn), "\u00a0(", peaks$intensity, ")")
  body    <- paste(entries, collapse = ", ")

  # ν̃  = U+03BD U+0303 (combining tilde),  ⁻¹ = U+207B U+00B9
  paste0("\u03bd\u0303max (ATR) / cm\u207b\u00b9: ", body, ".")
}
