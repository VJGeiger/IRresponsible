#' Create a parameter list for IRresponsible
#'
#' Returns a named list of all tunable analysis settings. CSV format is
#' auto-detected by [IRresponsible::read_ir()] and does not need to be
#' configured here.
#'
#' @param peak_m Integer. Half-window size for peak detection. A candidate
#'   absorption minimum is accepted only when all `peak_m` neighbouring points
#'   on **both** sides have strictly higher transmission. Increase to suppress
#'   noise and shoulders; decrease to catch subtle features. Default `5`.
#' @param anchor_vs Numeric. Transmission anchor point (% T) for the
#'   **vs** (very strong) label. The effective per-spectrum cutoff is
#'   `anchor_vs - 2 * diffcrit`, where `diffcrit = 100 - mean(spectrum$tm)`.
#'   Default `25`.
#' @param anchor_s  Numeric. Anchor point for **s** (strong). Default `50`.
#' @param anchor_m  Numeric. Anchor point for **m** (medium). Peaks above the
#'   effective medium cutoff are labelled **w** (weak). Default `75`.
#' @param clip_ceiling Numeric. Transmission values above this are clipped
#'   before normalisation. Removes instrument artefact spikes. Default `100`.
#' @param baseline_drift_thr Numeric. Minimum range of transmission (% T) in
#'   the transparent regions required to trigger baseline correction. Spectra
#'   with an already-flat baseline are left untouched. Default `5`.
#' @param smooth_span Numeric in (0, 1]. Smoothing parameter (`spar`) for
#'   `stats::smooth.spline` baseline fitting. Default `0.5`.
#' @param ch_region_mult Numeric in (0, 1]. Looser significance multiplier for
#'   the C-H region (2800-3150 cm\eqn{^{-1}}). A peak there is retained when
#'   its transmission is below `crit + ch_region_mult * (100 - crit)`.
#'   Default `0.33`.
#' @param assignment_table A `data.frame` with columns `wn_high`, `wn_low`,
#'   and `label` for functional-group assignments. Pass `NULL` to disable.
#'   Default: the package built-in table from `inst/extdata/`.
#' @param report_peaks Numeric vector of wavenumbers (cm\eqn{^{-1}}) or
#'   `NULL` (default, report all peaks).
#' @param report_tolerance Numeric. Half-window in cm\eqn{^{-1}} for matching
#'   detected peaks to `report_peaks`. Default `15`.
#'
#' @return A named list of parameters.
#'
#' @examples
#' p <- ir_params()
#' p <- ir_params(peak_m = 8, anchor_vs = 45)
#' p <- ir_params(assignment_table = NULL)
#'
#' \dontrun{
#' freq <- consensus_peaks(load_spectra("spectra/"), min_fraction = 0.9)
#' p    <- ir_params(report_peaks = consensus_to_wn(freq))
#' batch_process("spectra/", params = p)
#' }
#'
#' @export
ir_params <- function(
    peak_m               = 5, # sets a noise cut-off
    anchor_vs            = 25,# multiplied with the diffcrit which is spectrum specific
    anchor_s             = 50,# same as achor_vs
    anchor_m             = 75,# same as achor_vs
    clip_ceiling         = 100, # values above are usually shifted
    baseline_drift_thr   = 5,
    smooth_span          = 0.5,
    ch_region_mult       = 0.33,
    assignment_table     = .default_assignment_table,
    report_peaks         = NULL,
    report_tolerance     = 15,
    correct_baseline = FALSE
) {
  stopifnot(
    "peak_m must be a positive integer"        = peak_m >= 1,
    "anchor_vs must be in (0, 100)"            = anchor_vs > 0  & anchor_vs < 100,
    "anchor_s must be > anchor_vs"             = anchor_s  > anchor_vs,
    "anchor_m must be > anchor_s"              = anchor_m  > anchor_s,
    "anchor_m must be < 100"                   = anchor_m  < 100,
    "clip_ceiling must be >= 100"              = clip_ceiling >= 100,
    "baseline_drift_thr must be positive"      = baseline_drift_thr > 0,
    "smooth_span must be in (0, 1]"            = smooth_span > 0 & smooth_span <= 1,
    "ch_region_mult must be in (0, 1]"         = ch_region_mult > 0 & ch_region_mult <= 1
  )

  if (!is.null(assignment_table)) {
    stopifnot(
      "assignment_table must be a data.frame" = is.data.frame(assignment_table),
      "assignment_table needs columns wn_high, wn_low, label" =
        all(c("wn_high", "wn_low", "label") %in% names(assignment_table))
    )
  }

  if (!is.null(report_peaks))
    stopifnot(
      "report_peaks must be a numeric vector"     = is.numeric(report_peaks),
      "report_peaks must have at least one value" = length(report_peaks) >= 1L
    )

  stopifnot("report_tolerance must be a positive number" = report_tolerance > 0)

  list(
    peak_m             = as.integer(peak_m),
    anchor_vs          = anchor_vs,
    anchor_s           = anchor_s,
    anchor_m           = anchor_m,
    clip_ceiling       = clip_ceiling,
    baseline_drift_thr = baseline_drift_thr,
    smooth_span        = smooth_span,
    ch_region_mult     = ch_region_mult,
    assignment_table   = assignment_table,
    report_peaks       = report_peaks,
    report_tolerance   = report_tolerance,roxy
    correct_baseline   = correct_baseline
  )
}
