#' Format a peak list as publication-ready text
#'
#' Produces the standard IR reporting string used in journals such as
#' *Organic Letters*, *JACS*, and *Angewandte Chemie*:
#'
#' ```
#' v~max (ATR) / cm-1: 3320 (s), 2956 (m), 1714 (vs), 1254 (m), 698 (s).
#' ```
#'
#' When a functional-group assignment table is supplied via `params`, each
#' peak entry is extended with the matched label:
#'
#' ```
#' v~max (ATR) / cm-1: 3320 (s, O-H str (free)), 1714 (vs, C=O str (ester/acid)).
#' ```
#'
#' The actual output string uses the correct Unicode characters
#' (\code{\\u03bd\\u0303} for the tilde-nu symbol and \code{\\u207b\\u00b9}
#' for the superscript minus-one) and is ready to paste into a manuscript.
#'
#' Peaks are listed in **decreasing** wavenumber order (as returned by
#' [IRresponsible::pick_peaks()]). The final entry is followed by a full stop.
#'
#' @param peaks  A `data.frame` with columns `wn`, `tm`, and `intensity`, as
#'   returned by [IRresponsible::pick_peaks()].
#' @param params A parameter list from [IRresponsible::ir_params()]. The field
#'   `assignment_table` is used here; pass `ir_params(assignment_table = NULL)`
#'   to suppress functional-group labels.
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
#' # With functional-group labels (default)
#' p <- ir_params()
#' cat(format_peaks(peaks, params = p), "\n")
#'
#' @export
format_peaks <- function(peaks, params = ir_params()) {
  if (!is.data.frame(peaks) || nrow(peaks) == 0L)
    stop(
      "peaks is empty or not a data.frame. ",
      "Check pick_peaks() output or loosen threshold params."
    )
  stopifnot(all(c("wn", "intensity") %in% names(peaks)))

  # Optionally assign functional-group labels
  if (!is.null(params$assignment_table)) {
    grp <- assign_groups(peaks$wn, tbl = params$assignment_table)
    entries <- ifelse(
      is.na(grp),
      paste0(round(peaks$wn), "\u00a0(", peaks$intensity, ")"),
      paste0(round(peaks$wn), "\u00a0(", peaks$intensity, ", ", grp, ")")
    )
  } else {
    entries <- paste0(round(peaks$wn), "\u00a0(", peaks$intensity, ")")
  }

  body <- paste(entries, collapse = ", ")

  # prefix: tilde-nu = \u03bd\u0303, superscript -1 = \u207b\u00b9
  paste0("\u03bd\u0303max (ATR) / cm\u207b\u00b9: ", body, ".")
}
