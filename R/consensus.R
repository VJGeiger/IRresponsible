#' Load all IR spectra from a folder into a single long data frame
#'
#' A lightweight helper used by [IRresponsible::consensus_plot()] and
#' interactively. Each spectrum is read with [IRresponsible::read_ir()] and a
#' `sample` column (the file stem) is appended.
#'
#' @param in_dir    Character. Folder containing the CSV files.
#' @param params    A parameter list from [IRresponsible::ir_params()].
#' @param pattern   Regular expression to match input files. Default `"\\.csv$"`.
#' @param recursive Logical. Search subfolders recursively. Default `TRUE`.
#'
#' @return A `data.frame` with columns `wn`, `tm`, and `sample`.
#'
#' @examples
#' \dontrun{
#' all_spec <- load_spectra("path/to/spectra/")
#' head(all_spec)
#' }
#'
#' @importFrom tools file_path_sans_ext
#' @export
load_spectra <- function(in_dir,
                         params    = ir_params(),
                         pattern   = "\\.csv$",
                         recursive = TRUE) {
  files <- list.files(in_dir, pattern = pattern,
                      full.names = TRUE, ignore.case = TRUE,
                      recursive = recursive)
  if (length(files) == 0L)
    stop("No CSV files found in: ", in_dir,
         if (recursive) " (searched recursively)" else " (non-recursive)")

  spec_list <- lapply(files, function(f) {
    sp        <- read_ir(f, params)
    sp$sample <- tools::file_path_sans_ext(basename(f))
    sp
  })
  do.call(rbind, spec_list)
}


#' Find consensus wavenumber regions across a set of spectra
#'
#' For each spectrum, peaks are detected with [IRresponsible::pick_peaks()].
#' All peak wavenumbers are then binned at `tolerance` cm\eqn{^{-1}} resolution
#' and the bin frequency (= number of spectra contributing a peak to that bin)
#' is returned. Bins that appear in at least `min_fraction` of the spectra are
#' flagged as consensus regions.
#'
#' @param all_spec    Long `data.frame` as returned by
#'   [IRresponsible::load_spectra()], with columns `wn`, `tm`, `sample`.
#' @param params      A parameter list from [IRresponsible::ir_params()].
#' @param tolerance   Numeric. Bin width in cm\eqn{^{-1}}. Peaks within
#'   `tolerance / 2` of a bin centre are merged. Default `10`.
#' @param min_fraction Numeric in (0, 1]. Minimum fraction of spectra a bin
#'   must appear in to be considered a consensus peak. Default `0.9` (= 90 %).
#'
#' @return A `data.frame` with columns:
#'   \describe{
#'     \item{`wn`}{Bin centre wavenumber.}
#'     \item{`n`}{Number of spectra contributing a peak to this bin.}
#'     \item{`fraction`}{`n / total_spectra`.}
#'     \item{`consensus`}{Logical: `TRUE` when `fraction >= min_fraction`.}
#'   }
#'
#' @examples
#' \dontrun{
#' all_spec <- load_spectra("path/to/spectra/")
#' freq     <- consensus_peaks(all_spec, min_fraction = 0.8)
#' freq[freq$consensus, ]
#' }
#'
#' @export
consensus_peaks <- function(all_spec,
                            params       = ir_params(),
                            tolerance    = 10,
                            min_fraction = 0.9) {
  stopifnot(
    "all_spec must have columns wn, tm, sample" =
      all(c("wn", "tm", "sample") %in% names(all_spec)),
    "min_fraction must be in (0, 1]" = min_fraction > 0 & min_fraction <= 1,
    "tolerance must be positive"     = tolerance > 0
  )

  samples <- unique(all_spec$sample)
  n_total <- length(samples)

  peak_wns <- unlist(lapply(samples, function(s) {
    sp <- all_spec[all_spec$sample == s, ]
    pk <- pick_peaks(sp, params)
    pk$wn
  }))

  if (length(peak_wns) == 0L) {
    return(data.frame(wn       = numeric(0),
                      n        = integer(0),
                      fraction = numeric(0),
                      consensus = logical(0)))
  }

  binned    <- round(peak_wns / tolerance) * tolerance
  freq_tbl  <- as.data.frame(table(binned), stringsAsFactors = FALSE)
  names(freq_tbl) <- c("wn", "n")
  freq_tbl$wn       <- as.numeric(freq_tbl$wn)
  freq_tbl$n        <- as.integer(freq_tbl$n)
  freq_tbl$fraction <- freq_tbl$n / n_total
  freq_tbl$consensus <- freq_tbl$fraction >= min_fraction

  freq_tbl[order(freq_tbl$wn, decreasing = TRUE), ]
}


#' Overlay plot with consensus peak regions highlighted
#'
#' Draws all spectra as grey lines with consensus wavenumber bins highlighted
#' as coloured tiles. The tile colour encodes how many spectra share a peak
#' in that bin. Directly mirrors the original `highlight_minima` approach:
#' frequency is merged back onto the full spectral data so tiles sit on the
#' spectrum line rather than as a separate background layer.
#'
#' @param all_spec     Long `data.frame` from [IRresponsible::load_spectra()].
#' @param freq         `data.frame` from [IRresponsible::consensus_peaks()].
#' @param tolerance    Numeric. Tile width (cm\eqn{^{-1}}), should match the
#'   value used in [IRresponsible::consensus_peaks()]. Default `10`.
#' @param wn_range     Numeric length-2 vector `c(upper, lower)`. Default
#'   `c(4000, 500)`.
#' @param show_all     Logical. When `FALSE` (default) only consensus bins
#'   are highlighted. When `TRUE` all bins are shown scaled by frequency.
#' @param interactive  Logical. When `TRUE` wraps the plot with
#'   `plotly::ggplotly()`. Requires the \pkg{plotly} package. Default `FALSE`.
#'
#' @return A `ggplot` object (or a `plotly` object when `interactive = TRUE`).
#'
#' @examples
#' \dontrun{
#' all_spec <- load_spectra("path/to/spectra/")
#' freq     <- consensus_peaks(all_spec, min_fraction = 0.8)
#' consensus_plot(all_spec, freq)
#' consensus_plot(all_spec, freq, interactive = TRUE)
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_tile geom_line scale_fill_gradient
#' @importFrom ggplot2 scale_alpha_continuous scale_x_reverse labs
#' @importFrom ggplot2 theme_minimal theme element_blank
#' @export
consensus_plot <- function(all_spec,
                           freq,
                           tolerance   = 10,
                           wn_range    = c(4000, 500),
                           show_all    = FALSE,
                           interactive = FALSE) {

  stopifnot(
    "all_spec must have columns wn, tm, sample" =
      all(c("wn", "tm", "sample") %in% names(all_spec)),
    "freq must have columns wn, n, consensus" =
      all(c("wn", "n", "consensus") %in% names(freq))
  )

  # Keep only consensus bins unless show_all
  freq_plot <- if (show_all) freq else freq[freq$consensus, ]

  g <- ggplot2::ggplot(
      all_spec,
      ggplot2::aes(x = .data$wn, y = .data$tm)
    ) +
    ggplot2::geom_tile(
      data        = freq_plot,
      ggplot2::aes(x = .data$wn, y = 50, fill = .data$n, alpha = .data$n),
      height      = Inf,
      width       = tolerance,
      inherit.aes = FALSE
    ) +
    ggplot2::scale_fill_gradient(
      low      = "grey",
      high     = "red",
      na.value = "white",
      name     = "# spectra\nwith peak"
    ) +
    ggplot2::scale_alpha_continuous(guide = "none", range = c(0, 0.6)) +
    ggplot2::geom_line(
      ggplot2::aes(group = .data$sample),
      colour    = "grey30",
      alpha     = 0.5,
      linewidth = 0.4
    ) +
    ggplot2::scale_x_reverse(
      limits = wn_range,
      breaks = seq(min(wn_range), max(wn_range), by = 500)
    ) +
    ggplot2::labs(
      x     = expression(tilde(nu) ~ "(cm"^{-1}*")"),
      y     = "Transmission (%)",
      title = paste0(length(unique(all_spec$sample)),
                     " spectra -- consensus regions highlighted")
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.y      = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    )

  if (interactive) {
    if (!requireNamespace("plotly", quietly = TRUE))
      stop("Package 'plotly' is required for interactive = TRUE.")
    return(plotly::ggplotly(g))
  }

  g
}


#' Extract consensus wavenumbers for use in ir_params
#'
#' Convenience function that pulls the wavenumbers of consensus bins from the
#' output of [IRresponsible::consensus_peaks()] and returns them as a plain
#' numeric vector ready to pass to `ir_params(report_peaks = ...)`.
#'
#' This is the intended bridge between the exploratory consensus workflow and
#' the automated batch pipeline:
#'
#' ```r
#' freq <- consensus_peaks(load_spectra("spectra/"), min_fraction = 0.9)
#' p    <- ir_params(report_peaks = consensus_to_wn(freq))
#' batch_process("spectra/", params = p)
#' ```
#'
#' @param freq  `data.frame` returned by [IRresponsible::consensus_peaks()].
#' @param only_consensus Logical. When `TRUE` (default) only rows where
#'   `freq$consensus == TRUE` are returned. Set to `FALSE` to return all
#'   binned wavenumbers regardless of threshold.
#'
#' @return Numeric vector of wavenumbers sorted in decreasing order, or
#'   `NULL` if no consensus peaks exist (so the result can be passed directly
#'   to `report_peaks` without further checking -- `NULL` means report all).
#'
#' @examples
#' \dontrun{
#' all_spec <- load_spectra("path/to/spectra/")
#' freq     <- consensus_peaks(all_spec, min_fraction = 0.9)
#' consensus_to_wn(freq)
#' # [1] 2924 2854 1714 1254  698
#' }
#'
#' @export
consensus_to_wn <- function(freq, only_consensus = TRUE) {
  stopifnot(
    "freq must be a data.frame with columns wn and consensus" =
      is.data.frame(freq) && all(c("wn", "consensus") %in% names(freq))
  )

  rows <- if (only_consensus) freq[freq$consensus, ] else freq
  if (nrow(rows) == 0L) return(NULL)
  sort(rows$wn, decreasing = TRUE)
}
