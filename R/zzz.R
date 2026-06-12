# zzz.R - package-level globals and shared internal utilities

# ---- Default functional-group assignment table-----------------------------
# Loaded from inst/extdata/ir_group_assignments.csv at package load time.
# Users can edit that file or supply their own table via
# ir_params(assignment_table = read.csv("my_table.csv")).

#' @keywords internal
.default_assignment_table <- read.csv(
  system.file("extdata", "ir_group_assignments.csv",
              package = "IRresponsible", mustWork = TRUE),
  stringsAsFactors = FALSE,
  comment.char     = "#"
)

# ----Internal helpers shared across files-----------------------------------
#' Match a single wavenumber to all overlapping functional group labels
#' Returns NA when nothing matches, a single label, or "label1 / label2" etc.
#' 
#' @keywords internal
.assign_group <- function(wn, tbl) {
  matches <- tbl$label[wn <= tbl$wn_high & wn >= tbl$wn_low]
  if (length(matches) == 0L) return(NA_character_)
  paste(unique(matches), collapse = " / ")
}

#' Vectorised wrapper around .assign_group
#' @keywords internal
assign_groups <- function(wn_vec, tbl = .default_assignment_table) {
  vapply(wn_vec, .assign_group, character(1L), tbl = tbl)
}

#' Filter a peaks data frame to only those near report_peaks wavenumbers
#' @keywords internal
.filter_to_report_peaks <- function(peaks, params) {
  rp <- params$report_peaks
  if (is.null(rp) || nrow(peaks) == 0L) return(peaks)
  keep <- vapply(peaks$wn, function(w) {
    any(abs(w - rp) <= params$report_tolerance)
  }, logical(1L))
  peaks[keep, , drop = FALSE]
}
