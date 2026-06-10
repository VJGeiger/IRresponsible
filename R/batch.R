#' Process a single IR CSV file through the full pipeline
#'
#' Reads the spectrum with [IRresponsible::read_ir()], picks peaks with [IRresponsible::pick_peaks()],
#' writes a formatted text file with [IRresponsible::format_peaks()], and optionally saves a
#' verification PNG with [IRresponsible::ir_plot()]. This is the workhorse called by
#' [IRresponsible::batch_process()], but can also be used interactively for one-off files.
#'
#' Output file names are derived from the input file stem:
#' - `<stem>_IRpeaks.txt` -- publication-ready peak string.
#' - `<stem>_IRpeaks.png` -- verification plot (if `save_png = TRUE`).
#'
#' @param in_path  Character. Full path to the input CSV.
#' @param out_dir  Character. Directory to write outputs into. Created
#'   recursively if it does not exist.
#' @param params   A parameter list from [IRresponsible::ir_params()].
#' @param save_png Logical. Also save a verification PNG? Default `TRUE`.
#' @param verbose  Logical. Print a progress message? Default `TRUE`.
#'
#' @return Invisibly returns the formatted peak string, or `NULL` if no peaks
#'   survived the filter.
#'
#' @examples
#' \dontrun{
#' process_file(
#'   in_path  = "compound_A.csv",
#'   out_dir  = "results/",
#'   params   = ir_params(peak_m = 7)
#' )
#' }
#'
#' @importFrom tools file_path_sans_ext
#' @export
process_file <- function(in_path, out_dir,
                         params   = ir_params(),
                         save_png = TRUE,
                         verbose  = TRUE) {

  stem <- tools::file_path_sans_ext(basename(in_path))
  if (verbose) message("  Processing: ", stem)

  if (!dir.exists(out_dir))
    dir.create(out_dir, recursive = TRUE)

  spec  <- read_ir(in_path, params)
  peaks <- pick_peaks(spec, params)

  if (nrow(peaks) == 0L) {
    hint <- if (!is.null(params$report_peaks))
      paste0(
        "  No detected peaks fell within report_tolerance (",
        params$report_tolerance, " cm-1) of report_peaks.\n",
        "  Try widening report_tolerance or check that report_peaks",
        " wavenumbers are correct."
      )
    else
      paste0(
        "  Try: increasing threshold_*_wn_mult, decreasing peak_m, ",
        "or adjusting cutoff_* in ir_params()."
      )
    warning("No peaks to report in '", stem, "'.\n", hint)
    return(invisible(NULL))
  }

  text_out <- format_peaks(peaks)

  writeLines(
    text_out,
    file.path(out_dir, paste0(stem, "_IRpeaks.txt"))
  )

  if (save_png) {
    p <- ir_plot(spec, peaks, title = stem)
    ggplot2::ggsave(
      filename = file.path(out_dir, paste0(stem, "_IRpeaks.png")),
      plot     = p,
      width    = 18,
      height   = 10,
      units    = "cm",
      dpi      = 150
    )
  }

  invisible(text_out)
}


#' Batch-process all IR CSV files in a folder
#'
#' Scans `in_dir` for CSV files matching `pattern`, runs [IRresponsible::process_file()] on
#' each, and writes all outputs into `out_dir`. Progress and any warnings are
#' printed to the console.
#'
#' **Workflow for a new batch:**
#' 1. Run on one representative file with [IRresponsible::process_file()] and inspect the
#'    verification PNG.
#' 2. Adjust [IRresponsible::ir_params()] if needed (peak sensitivity, thresholds, cutoffs).
#' 3. Call `batch_process()` with the tuned params.
#'
#' @param in_dir   Character. Folder containing the IR CSV files.
#' @param out_dir  Character. Output folder. Defaults to a sub-folder named
#'   `IR_output` inside `in_dir`.
#' @param params   A parameter list from [IRresponsible::ir_params()].
#' @param save_png Logical. Save verification PNGs for each file? Default `TRUE`.
#' @param pattern  Regular expression to match input files.
#'   Default `"\\.csv$"` (case-insensitive).
#' @param verbose  Logical. Print progress messages? Default `TRUE`.
#'
#' @return Invisibly returns a named list of formatted peak strings (one per
#'   file; `NULL` for files where no peaks were found). Names are the input
#'   file basenames.
#'
#' @examples
#' \dontrun{
#' # Default: pick up all CSV files, save text + PNG
#' batch_process("path/to/spectra/")
#'
#' # Custom params
#' p <- ir_params(peak_m = 8, threshold_low_wn_mult = 0.9)
#' batch_process("path/to/spectra/", params = p)
#'
#' # Text files only, no plots
#' batch_process("path/to/spectra/", save_png = FALSE)
#'
#' # Capture results for further use
#' res <- batch_process("path/to/spectra/")
#' res[["compound_A.csv"]]
#' }
#'
#' @export
batch_process <- function(in_dir,
                          out_dir   = file.path(in_dir, "IR_output"),
                          params    = ir_params(),
                          save_png  = TRUE,
                          pattern   = "\\.csv$",
                          recursive = TRUE,
                          verbose   = TRUE) {

  files <- list.files(in_dir,
                      pattern     = pattern,
                      full.names  = TRUE,
                      ignore.case = TRUE,
                      recursive   = recursive)

  if (length(files) == 0L)
    stop("No CSV files found in: ", in_dir)

  if (!dir.exists(out_dir))
    dir.create(out_dir, recursive = TRUE)

  if (verbose)
    message("IRresponsible: ", length(files), " file(s) found.\n",
            "  Output \u2192 ", out_dir)

  results <- lapply(files, process_file,
                    out_dir  = out_dir,
                    params   = params,
                    save_png = save_png,
                    verbose  = verbose)

  names(results) <- basename(files)

  n_ok   <- sum(!vapply(results, is.null, logical(1L)))
  n_fail <- length(results) - n_ok

  if (verbose) {
    message("Done. ", n_ok, " file(s) processed successfully",
            if (n_fail > 0) paste0(", ", n_fail, " with warnings.") else ".")
  }

  invisible(results)
}
