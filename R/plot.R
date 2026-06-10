#' Plot an IR spectrum with picked peaks highlighted
#'
#' Produces a `ggplot2` verification plot showing the full normalised spectrum
#' as a line and the selected absorption peaks as open, colour-coded circles.
#' Wavenumber labels are printed beneath each circle. The colour scale encodes
#' intensity class: red = vs, orange = s, gold = m, blue = w.
#'
#' The returned `ggplot` object can be further modified with standard `ggplot2`
#' calls before saving.
#'
#' @param spec     A `data.frame` with columns `wn` and `tm` (full spectrum),
#'   as returned by [IRresponsible::read_ir()].
#' @param peaks    A `data.frame` with columns `wn`, `tm`, and `intensity`,
#'   as returned by [IRresponsible::pick_peaks()].
#' @param title    Character string used as the plot title. Typically the
#'   sample name or file stem. Default `""`.
#' @param wn_range Numeric vector of length 2: `c(upper_wn, lower_wn)`.
#'   The x-axis is reversed (high to low) following IR convention.
#'   Default `c(4000, 500)`.
#' @param tm_range Numeric vector of length 2 for the y-axis limits.
#'   Default `c(0, 105)`.
#'
#' @return A `ggplot` object. Returned invisibly when called internally by
#'   [IRresponsible::process_file()] or [IRresponsible::batch_process()], visibly otherwise.
#'
#' @examples
#' \dontrun{
#' spec  <- read_ir("spectrum.csv")
#' peaks <- pick_peaks(spec)
#'
#' # Interactive preview
#' ir_plot(spec, peaks, title = "Compound A")
#'
#' # Save with custom dimensions
#' p <- ir_plot(spec, peaks, title = "Compound A")
#' ggplot2::ggsave("compound_A_IR.png", plot = p,
#'                 width = 18, height = 10, units = "cm", dpi = 300)
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_text
#' @importFrom ggplot2 scale_colour_manual scale_x_reverse scale_y_continuous
#' @importFrom ggplot2 labs theme_bw theme element_blank ggsave
#' @importFrom rlang .data
#' @export
ir_plot <- function(spec, peaks,
                    title    = "",
                    wn_range = c(4000, 500),
                    tm_range = c(0, 105)) {

  stopifnot(
    "spec must be a data.frame with columns wn, tm"  =
      is.data.frame(spec)  && all(c("wn", "tm") %in% names(spec)),
    "peaks must be a data.frame with columns wn, tm, intensity" =
      is.data.frame(peaks) && all(c("wn", "tm", "intensity") %in% names(peaks)),
    "wn_range must be length 2" = length(wn_range) == 2L,
    "tm_range must be length 2" = length(tm_range) == 2L
  )

  intensity_colours <- c(
    vs = "#d73027",
    s  = "#fc8d59",
    m  = "#d4a017",
    w  = "#4393c3"
  )

  label_drop <- abs(diff(tm_range)) * 0.04

  ggplot(spec, aes(x = .data$wn, y = .data$tm)) +
    geom_line(colour = "#333333", linewidth = 0.6) +
    geom_point(
      data   = peaks,
      aes(x = .data$wn, y = .data$tm, colour = .data$intensity),
      shape  = 21,
      size   = 4,
      stroke = 1.3,
      fill   = NA
    ) +
    geom_text(
      data   = peaks,
      aes(x = .data$wn, y = .data$tm - label_drop, label = round(.data$wn)),
      size   = 2.7,
      angle  = 90,
      hjust  = 1,
      colour = "grey25"
    ) +
    scale_colour_manual(
      values = intensity_colours,
      name   = "Intensity",
      limits = c("vs", "s", "m", "w")
    ) +
    scale_x_reverse(
      limits = wn_range,
      breaks = seq(min(wn_range), max(wn_range), by = 500)
    ) +
    scale_y_continuous(
      limits = tm_range,
      breaks = seq(0, 100, by = 20)
    ) +
    labs(
      title = title,
      x     = expression(tilde(nu) ~ "(cm"^{-1}*")"),
      y     = "Transmission (%)"
    ) +
    theme_bw(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position  = "right"
    )
}
