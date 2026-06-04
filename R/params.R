#' Create a parameter list for IRresponsible
#'
#' Returns a named list of all tunable settings used by IRresponsible
#' functions. Modify individual arguments and pass the result to any function
#' via its `params` argument. All inputs are validated on creation so mistakes
#' surface immediately.
#'
#' @param peak_m Integer. Half-window size for peak detection. A candidate
#'   absorption minimum is accepted only when all `peak_m` neighbouring points
#'   on **both** sides have strictly higher transmission. Increase to suppress
#'   noise and shoulders; decrease to catch subtle features. Default `5`.
#' @param threshold_high_wn_mult Numeric. Multiplier applied to the mean
#'   transmission of the region **above** 2000 cm\eqn{^{-1}}. A peak is
#'   retained only when its transmission is below `mean × multiplier`. Values
#'   below 1 are stricter (fewer peaks); above 1 are more permissive.
#'   Default `1.0`.
#' @param threshold_low_wn_mult  Same as above for the region **below**
#'   2000 cm\eqn{^{-1}} (fingerprint region). Default `1.0`.
#' @param cutoff_vs Numeric. Transmission (%) below which a peak is labelled
#'   **vs** (very strong). Default `20`.
#' @param cutoff_s  Numeric. Transmission (%) below which a peak is labelled
#'   **s** (strong). Must be greater than `cutoff_vs`. Default `40`.
#' @param cutoff_m  Numeric. Transmission (%) below which a peak is labelled
#'   **m** (medium). Must be greater than `cutoff_s`. Peaks at or above this
#'   value are labelled **w** (weak). Default `65`.
#' @param csv_sep   Character. Column separator in the input CSV.
#'   Default `";"` (Spectragryph default).
#' @param csv_skip  Integer. Number of header rows to discard at the top of
#'   each CSV. Default `2L`.
#' @param col_wn    Integer. Column index for wavenumber data. Default `1L`.
#' @param col_tm    Integer. Column index for transmission data. Default `2L`.
#'
#' @return A named list of parameters suitable for passing to [IRresponsible::read_ir()],
#'   [IRresponsible::pick_peaks()], [IRresponsible::process_file()], or [IRresponsible::batch_process()].
#'
#' @examples
#' # Default parameters
#' p <- ir_params()
#'
#' # Stricter peak detection, tighter intensity cutoffs
#' p <- ir_params(peak_m = 8, cutoff_vs = 15, cutoff_s = 35, cutoff_m = 60)
#'
#' # Looser fingerprint threshold — useful when the baseline is high
#' p <- ir_params(threshold_low_wn_mult = 1.2)
#'
#' @export
ir_params <- function(
    peak_m                 = 5,
    threshold_high_wn_mult = 1.0,
    threshold_low_wn_mult  = 1.0,
    cutoff_vs              = 20,
    cutoff_s               = 40,
    cutoff_m               = 65,
    csv_sep                = ";",
    csv_skip               = 2L,
    col_wn                 = 1L,
    col_tm                 = 2L
) {
  stopifnot(
    "peak_m must be a positive integer"           = peak_m >= 1,
    "threshold_high_wn_mult must be positive"     = threshold_high_wn_mult > 0,
    "threshold_low_wn_mult must be positive"      = threshold_low_wn_mult  > 0,
    "cutoff_vs must be in (0, 100)"               = cutoff_vs > 0  & cutoff_vs < 100,
    "cutoff_s must be > cutoff_vs"                = cutoff_s  > cutoff_vs,
    "cutoff_m must be > cutoff_s"                 = cutoff_m  > cutoff_s,
    "cutoff_m must be < 100"                      = cutoff_m  < 100,
    "csv_skip must be a non-negative integer"     = csv_skip  >= 0,
    "col_wn must be a positive integer"           = col_wn    >= 1,
    "col_tm must be a positive integer"           = col_tm    >= 1,
    "col_wn and col_tm must differ"               = col_wn    != col_tm
  )

  list(
    peak_m                 = as.integer(peak_m),
    threshold_high_wn_mult = threshold_high_wn_mult,
    threshold_low_wn_mult  = threshold_low_wn_mult,
    cutoff_vs              = cutoff_vs,
    cutoff_s               = cutoff_s,
    cutoff_m               = cutoff_m,
    csv_sep                = csv_sep,
    csv_skip               = as.integer(csv_skip),
    col_wn                 = as.integer(col_wn),
    col_tm                 = as.integer(col_tm)
  )
}
