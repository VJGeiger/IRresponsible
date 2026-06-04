#' IRresponsible: IR Spectra Peak Picker and Formatter
#'
#' @description
#' `IRresponsible` reads ATR-FTIR spectra exported as CSV files (Spectragryph
#' format), normalises transmission to 100 %, detects absorption peaks,
#' assigns intensity labels (vs / s / m / w), and exports:
#'
#' - A **formatted text file** (ν̃max, ATR, cm⁻¹) ready to paste into a
#'   manuscript or ESI.
#' - A **verification PNG** showing all picked peaks colour-coded by intensity.
#'
#' All processing parameters are controlled through a single [IRresponsible::ir_params()]
#' call, which validates inputs and can be passed to every function.
#'
#' ## Typical workflow
#'
#' ```r
#' library(IRresponsible)
#'
#' # 1. Adjust parameters if the defaults do not suit your instrument / compound
#' p <- ir_params(peak_m = 6, cutoff_vs = 18)
#'
#' # 2a. Single file — inspect before committing to a batch
#' spec  <- read_ir("compound_A.csv", p)
#' peaks <- pick_peaks(spec, p)
#' ir_plot(spec, peaks, title = "Compound A")  # verify in the plot pane
#' cat(format_peaks(peaks), "\n")
#'
#' # 2b. Batch — process an entire folder
#' batch_process("path/to/spectra/", params = p)
#' ```
#'
#' ## Function overview
#'
#' | Function | Purpose |
#' |---|---|
#' | [IRresponsible::ir_params()] | Create / customise the parameter list |
#' | [IRresponsible::read_ir()] | Read and normalise a Spectragryph CSV |
#' | [IRresponsible::find_peaks_ir()] | Detect local minima in a transmission vector |
#' | [IRresponsible::assign_intensity()] | Assign vs / s / m / w labels per peak |
#' | [IRresponsible::pick_peaks()] | Filter and label significant peaks |
#' | [IRresponsible::format_peaks()] | Format peak list as publication-ready text |
#' | [IRresponsible::ir_plot()] | ggplot2 verification plot |
#' | [IRresponsible::process_file()] | Full pipeline for a single file |
#' | [IRresponsible::batch_process()] | Full pipeline for a whole folder |
#'
#' @keywords internal
"_PACKAGE"
