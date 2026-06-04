#' Read and normalise an IR spectrum from a Spectragryph CSV
#'
#' Parses the European number format written by Spectragryph (period as
#' thousands separator, comma as decimal separator), discards the file header,
#' and normalises the transmission axis so the highest point sits at exactly
#' 100 %.
#'
#' @param path   Character. Full path to a CSV file exported from Spectragryph.
#' @param params A parameter list from [IRresponsible::ir_params()]. The fields `csv_sep`,
#'   `csv_skip`, `col_wn`, and `col_tm` are used here.
#'
#' @return A `data.frame` with two numeric columns:
#'   \describe{
#'     \item{`wn`}{Wavenumber (cm\eqn{^{-1}}).}
#'     \item{`tm`}{Normalised transmission (%), maximum value = 100.}
#'   }
#'
#' @examples
#' \dontrun{
#' spec <- read_ir("path/to/spectrum.csv")
#' head(spec)
#' plot(spec, type = "l", xlim = rev(range(spec$wn)))
#' }
#'
#' @export
read_ir <- function(path, params = ir_params()) {
  if (!file.exists(path))
    stop("File not found: ", path)

  raw <- read.csv(
    path,
    header           = FALSE,
    stringsAsFactors = FALSE,
    sep              = params$csv_sep
  )

  # Drop header rows; keep only the two relevant columns
  n_col <- max(params$col_wn, params$col_tm)
  if (ncol(raw) < n_col)
    stop("CSV has fewer columns than expected. Check col_wn / col_tm in params.")

  raw <- raw[-seq_len(params$csv_skip), seq_len(n_col), drop = FALSE]

  # European number format: "1.234,56" → 1234.56
  fix_num <- function(x) {
    as.numeric(gsub(",", ".", gsub("\\.", "", as.character(x))))
  }

  wn <- fix_num(raw[[params$col_wn]])
  tm <- fix_num(raw[[params$col_tm]])

  if (any(is.na(wn)) || any(is.na(tm)))
    warning(
      "NAs introduced during numeric conversion in: ", basename(path), "\n",
      "  Check csv_sep, csv_skip, col_wn, col_tm in ir_params()."
    )

  # Normalise: vertical shift so max(tm) == 100
  tm <- tm - (max(tm, na.rm = TRUE) - 100)

  data.frame(wn = wn, tm = tm)
}
