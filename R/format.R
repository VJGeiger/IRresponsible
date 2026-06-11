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


#' Add a custom functional-group label to an assignment table
#'
#' A convenience wrapper to add one or more wavenumber regions with custom
#' labels to an existing assignment table without editing any files. Returns
#' the updated table ready to pass to [IRresponsible::ir_params()].
#'
#' @param wn_high Numeric. Upper wavenumber boundary (cm\eqn{^{-1}}).
#' @param wn_low  Numeric. Lower wavenumber boundary (cm\eqn{^{-1}}).
#' @param label   Character. Label to assign (e.g. `"P=O str"`).
#' @param table   A `data.frame` assignment table to append to. Defaults to
#'   the package built-in table.
#'
#' @return A `data.frame` with the new row appended, suitable for
#'   `ir_params(assignment_table = ...)`.
#'
#' @examples
#' # Add a single custom label
#' tbl <- peak_custom_label(1320, 1250, "P=O str")
#'
#' # Chain multiple additions
#' tbl <- peak_custom_label(1320, 1250, "P=O str")
#' tbl <- peak_custom_label(1720, 1630, "C=O str (thioester)", table = tbl)
#'
#' p <- ir_params(assignment_table = tbl)
#'
#' @export
peak_custom_label <- function(wn_high, wn_low, label,
                              table = ir_params()$assignment_table) {
  stopifnot(
    "wn_high must be numeric"        = is.numeric(wn_high),
    "wn_low must be numeric"         = is.numeric(wn_low),
    "wn_high must be > wn_low"       = wn_high > wn_low,
    "label must be a character"      = is.character(label),
    "table must be a data.frame"     = is.data.frame(table)
  )
  rbind(table, data.frame(wn_high = wn_high, wn_low = wn_low,
                          label = label, stringsAsFactors = FALSE))
}


#' Remove a functional-group label from an assignment table
#'
#' @param label Character. The label to remove (exact match).
#' @param table A `data.frame` assignment table. Defaults to the package
#'   built-in table.
#'
#' @return The table with all rows matching `label` removed.
#'
#' @examples
#' tbl <- peak_remove_label("fingerprint region")
#' p   <- ir_params(assignment_table = tbl)
#'
#' @export
peak_remove_label <- function(label, table = ir_params()$assignment_table) {
  stopifnot(
    "label must be a character"  = is.character(label),
    "table must be a data.frame" = is.data.frame(table)
  )
  result <- table[table$label != label, , drop = FALSE]
  if (nrow(result) == nrow(table))
    warning("Label '", label, "' not found in table -- nothing removed.")
  result
}


#' Edit the wavenumber region of an existing label
#'
#' @param label   Character. The label to edit (exact match).
#' @param wn_high Numeric. New upper wavenumber boundary (cm\eqn{^{-1}}).
#' @param wn_low  Numeric. New lower wavenumber boundary (cm\eqn{^{-1}}).
#' @param table   A `data.frame` assignment table. Defaults to the package
#'   built-in table.
#'
#' @return The table with the matching row(s) updated.
#'
#' @examples
#' # Shift the C=O region slightly
#' tbl <- peak_edit_label("C=O str", wn_high = 1780, wn_low = 1640)
#' p   <- ir_params(assignment_table = tbl)
#'
#' @export
peak_edit_label <- function(label, wn_high, wn_low,
                            table = ir_params()$assignment_table) {
  stopifnot(
    "label must be a character"  = is.character(label),
    "wn_high must be numeric"    = is.numeric(wn_high),
    "wn_low must be numeric"     = is.numeric(wn_low),
    "wn_high must be > wn_low"   = wn_high > wn_low,
    "table must be a data.frame" = is.data.frame(table)
  )
  idx <- which(table$label == label)
  if (length(idx) == 0L) {
    warning("Label '", label, "' not found in table -- nothing changed.")
    return(table)
  }
  table$wn_high[idx] <- wn_high
  table$wn_low[idx]  <- wn_low
  table
}


#' List all labels in an assignment table
#'
#' Prints the current assignment table sorted by decreasing wavenumber,
#' so users can see what labels exist and what regions they cover before
#' adding, removing, or editing entries.
#'
#' @param table A `data.frame` assignment table. Defaults to the package
#'   built-in table.
#'
#' @return The table invisibly (primarily called for its printed output).
#'
#' @examples
#' list_labels()
#'
#' # After customisation
#' tbl <- peak_custom_label(1320, 1250, "P=O str")
#' list_labels(tbl)
#'
#' @export
list_labels <- function(table = ir_params()$assignment_table) {
  stopifnot("table must be a data.frame" = is.data.frame(table))
  out <- table[order(table$wn_high, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  print(out)
  invisible(out)
}