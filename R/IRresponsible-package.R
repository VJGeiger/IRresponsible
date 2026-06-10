#' IRresponsible: IR Spectra Peak Picker and Formatter
#'
#' @description
#' `IRresponsible` reads ATR-FTIR spectra exported as CSV files from any
#' IR software, normalises transmission to 100 %, detects absorption peaks,
#' assigns intensity labels (vs / s / m / w) and optional functional-group
#' labels, and exports:
#'
#' - A **formatted text file** (v~max, ATR, cm-1) ready to paste into a
#'   manuscript or ESI.
#' - A **verification PNG** showing all picked peaks colour-coded by intensity.
#'
#' An optional **consensus workflow** overlays many spectra and highlights
#' the wavenumber bins that appear as peaks in a user-defined fraction of
#' them -- useful for selecting which peaks to report from a compound series.
#'
#' All processing parameters are controlled through a single [IRresponsible::ir_params()]
#' call, which validates inputs and can be passed to every function.
#'
#' ## Typical workflow
#'
#' ```r
#' library(IRresponsible)
#'
#' # --- Step 1: adjust parameters if defaults don't suit your data ----------
#' p <- ir_params(peak_m = 6, cutoff_vs = 18)
#'
#' # --- Step 2a (optional): explore consensus peaks across a series ---------
#' all_spec <- load_spectra("path/to/spectra/", params = p)
#' freq     <- consensus_peaks(all_spec, min_fraction = 0.9)
#' consensus_plot(all_spec, freq, interactive = TRUE)   # needs plotly
#'
#' # --- Step 2b: feed consensus peaks into the batch run -------------------
#' # Only peaks that appear in >=90% of spectra will be plotted and reported.
#' # Pass NULL (or omit report_peaks) to report everything instead.
#' p2 <- ir_params(peak_m = 6, report_peaks = consensus_to_wn(freq))
#' batch_process("path/to/spectra/", params = p2)
#'
#' # --- Or: specify peaks manually -----------------------------------------
#' p3 <- ir_params(report_peaks = c(2924, 1714, 1254), report_tolerance = 20)
#' batch_process("path/to/spectra/", params = p3)
#'
#' # --- Step 2c: single file -- inspect before committing to a batch --------
#' spec  <- read_ir("compound_A.csv", p)
#' peaks <- pick_peaks(spec, p)
#' ir_plot(spec, peaks, title = "Compound A")
#' cat(format_peaks(peaks, p), "\n")
#' ```
#'
#' ## CSV format options
#'
#' Use [IRresponsible::ir_params()] to match your instrument's export format:
#'
#' | Software export style        | Key params                                               |
#' |------------------------------|----------------------------------------------------------|
#' | European decimal (`,` = dec) | `number_format = "european"` (default), `csv_sep = ";"` |
#' | English / standard           | `number_format = "standard"`, `csv_sep = ","` or `"\t"` |
#' | Custom parser                | `number_format = "custom"`, `number_parse_fn = myFn`     |
#'
#' ## Function overview
#'
#' | Function | Purpose |
#' |---|---|
#' | [IRresponsible::ir_params()] | Create / customise the parameter list |
#' | [IRresponsible::read_ir()] | Read and normalise a CSV spectrum |
#' | [IRresponsible::find_peaks_ir()] | Detect local minima in a transmission vector |
#' | [IRresponsible::assign_intensity()] | Assign vs / s / m / w labels per peak |
#' | [IRresponsible::pick_peaks()] | Filter and label significant peaks |
#' | [IRresponsible::format_peaks()] | Format peak list as publication-ready text |
#' | [IRresponsible::ir_plot()] | ggplot2 verification plot with circles |
#' | [IRresponsible::process_file()] | Full pipeline for a single file |
#' | [IRresponsible::batch_process()] | Full pipeline for a whole folder |
#' | [IRresponsible::load_spectra()] | Load all CSVs in a folder into a long data frame |
#' | [IRresponsible::consensus_peaks()] | Find peaks shared across a spectrum series |
#' | [IRresponsible::consensus_plot()] | Overlay plot with consensus regions highlighted |
#' | [IRresponsible::consensus_to_wn()] | Extract consensus wavenumbers for use in `ir_params(report_peaks=)` |
#'
#' @keywords internal
"_PACKAGE"
