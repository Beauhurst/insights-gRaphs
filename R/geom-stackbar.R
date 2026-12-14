#' Stacked bars with a label centred in every segment
#'
#' One call for the stacked bar chart with a value in each segment - the
#' bars, labels centred in their segments, text that turns white on dark
#' fills, and no labels crammed into slivers too thin to hold them. It
#' replaces the usual pairing:
#'
#' ```
#' geom_col() +
#'   geom_text(
#'     aes(label = scales::comma(n), colour = ...),
#'     position = position_stack(vjust = 0.5)
#'   ) +
#'   scale_colour_manual(values = c("white", "black"))
#' ```
#'
#' with:
#'
#' ```
#' geom_stackbar()
#' ```
#'
#' Map `x`, `y` and `fill` as you would for [ggplot2::geom_col()]. Labels show
#' the `y` value by default; set `percent = TRUE` for a 100% stacked bar
#' labelled with each segment's share of its bar, or map your own `label` for
#' complete control.
#'
#' @section Labels:
#' In order of precedence:
#'
#' 1. If `label` is mapped - in `ggplot(aes(...))` or in this layer's
#'    `mapping` - it's used as-is.
#' 2. Otherwise, `label_format` is applied to the value: each segment's share
#'    of its bar when `percent = TRUE`, otherwise its `y` value.
#' 3. With no `label_format`, shares are whole percentages
#'    (`label_pct(digits = 0)`) and values use [label_num()]: `85`, `1.12k`,
#'    `2.50m`.
#'
#' For pounds, pass `label_format = label_gbp()` (`£1.23m`, `£7.37bn`); see
#' [fmt_gbp()] for the house number rules and the other options.
#'
#' Shares are computed from the data, so with `percent = TRUE` you can pass raw
#' counts or amounts - there's no need to compute `n / sum(n)` per bar first.
#' Passing shares you've already computed also works; they're re-normalised
#' to the same values.
#'
#' @section Keeping bars and labels in step:
#' Both layers are built from the same `reverse` and `percent` settings, which
#' is the point - a `position_stack(reverse = TRUE)` on the bars but not the
#' labels puts every label in the wrong segment. Change stacking order here,
#' not with separate position arguments.
#'
#' @param mapping,data As for [ggplot2::geom_col()], applied to both the bars
#'   and the labels.
#' @param ... Other arguments passed to the bars ([ggplot2::geom_col()]),
#'   e.g. `width = 0.7`, or `colour = "white", linewidth = 0.3` for a thin
#'   gap between segments.
#' @param percent Logical; if `TRUE`, draw a 100% stacked bar
#'   ([ggplot2::position_fill()]) and label each segment with its share of
#'   the bar. Defaults to `FALSE`. You'll probably want
#'   `scale_y_continuous(labels = label_pct(axis = TRUE))` alongside.
#' @param label_format A function that turns numbers into label text, e.g.
#'   [label_gbp()] for pounds. Ignored if `label` is mapped. Defaults to
#'   `NULL`, meaning [label_num()], or whole percentages when
#'   `percent = TRUE`.
#' @param label_colour Label text colour. Defaults to `"auto"`, which picks
#'   `bh_black_purple` or white per segment for legibility on its fill (see
#'   [text_contrast()]). Pass any colour to use it for every label instead.
#' @param label_size Label text size in mm, as for `geom_text(size = )`.
#'   Defaults to `3` (about 8.5pt).
#' @param hide_below Drop the labels on segments thinner than this fraction
#'   of the panel height, so they don't spill over into their neighbours.
#'   Defaults to `0.04`, i.e. 4% of the panel. Measured on the chart itself,
#'   so it holds whatever the axis units. Set to `0` to label everything.
#' @param reverse Logical; if `TRUE`, reverse the stacking order, so the first
#'   fill level is at the bottom instead of the top. Applied to bars and
#'   labels alike. Defaults to `FALSE`.
#' @param na.rm,show.legend,inherit.aes As for [ggplot2::geom_col()]. The
#'   labels never add to the legend.
#'
#' @return A list of two ggplot2 layers (bars, then labels), added to a plot
#'   with `+` like any single layer.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' deals <- data.frame(
#'   year  = rep(2021:2025, each = 3),
#'   stage = rep(c("Seed", "Venture", "Growth"), times = 5),
#'   n     = c(420, 260, 80, 450, 280, 95, 390, 240, 70, 360, 230, 60, 380, 250, 9)
#' )
#'
#' # Counts, labelled with their values
#' ggplot(deals, aes(year, n, fill = stage)) +
#'   geom_stackbar() +
#'   scale_y_continuous(labels = label_num(axis = TRUE)) +
#'   scale_fill_manual(values = unname(bh_palettes$purple[c("1", "4", "7")])) +
#'   theme_beauhurst()
#'
#' # 100% stacked, labelled with each stage's share of the year
#' ggplot(deals, aes(year, n, fill = stage)) +
#'   geom_stackbar(percent = TRUE) +
#'   scale_y_continuous(labels = label_pct(axis = TRUE)) +
#'   theme_beauhurst()
#'
#' # Horizontal, first level at the left, thin white gaps between segments
#' ggplot(deals, aes(n, factor(year), fill = stage)) +
#'   geom_stackbar(reverse = TRUE, colour = "white", linewidth = 0.3) +
#'   theme_beauhurst()
#'
#' # Your own labels
#' ggplot(deals, aes(year, n, fill = stage, label = paste0(n, " deals"))) +
#'   geom_stackbar(label_size = 2.5) +
#'   theme_beauhurst()
#' }
geom_stackbar <- function(
  mapping = NULL,
  data = NULL,
  ...,
  percent = FALSE,
  label_format = NULL,
  label_colour = "auto",
  label_size = 3,
  hide_below = 0.04,
  reverse = FALSE,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  stopifnot(
    is.logical(percent), length(percent) == 1,
    is.null(label_format) || is.function(label_format),
    length(label_colour) == 1,
    is.numeric(hide_below), length(hide_below) == 1, hide_below >= 0
  )

  # The same position, with and without centring, for bars and labels - so
  # they can't disagree about which segment is where.
  stack <- if (isTRUE(percent)) ggplot2::position_fill else ggplot2::position_stack
  bar_position <- stack(reverse = reverse)
  label_position <- stack(vjust = 0.5, reverse = reverse)

  # `label` means nothing to the bars and would trigger an "Ignoring unknown
  # aesthetics" warning, so only the label layer gets it.
  bar_mapping <- mapping
  if (!is.null(bar_mapping)) bar_mapping$label <- NULL

  if (is.null(label_format)) {
    label_format <- if (isTRUE(percent)) label_pct(digits = 0) else label_num()
  }

  auto_colour <- identical(label_colour, "auto")
  label_params <- list(
    percent = percent,
    label_format = label_format,
    contrast = auto_colour,
    hide_below = hide_below,
    size = label_size,
    na.rm = na.rm
  )
  if (!auto_colour) label_params$colour <- label_colour

  list(
    ggplot2::geom_col(
      mapping = bar_mapping,
      data = data,
      position = bar_position,
      ...,
      na.rm = na.rm,
      show.legend = show.legend,
      inherit.aes = inherit.aes
    ),
    ggplot2::layer(
      data = data,
      mapping = mapping,
      stat = StatStackLabel,
      geom = GeomTextContrast,
      position = label_position,
      show.legend = FALSE,
      inherit.aes = inherit.aes,
      params = label_params
    )
  )
}

# Works out each segment's share of its bar and, unless the user mapped
# their own, writes the label text. Runs per panel so that shares are taken
# within each facet's bars, not across the whole plot.
StatStackLabel <- ggplot2::ggproto(
  "StatStackLabel",
  ggplot2::Stat,

  required_aes = c("x", "y"),

  setup_params = function(data, params) {
    # Same orientation test geom_col() uses, so a horizontal bar chart
    # (`aes(x = n, y = category)`) totals along the right axis.
    params$flipped_aes <- ggplot2::has_flipped_aes(data, params)
    params
  },

  extra_params = c("na.rm", "orientation"),

  compute_panel = function(data, scales, flipped_aes = FALSE, percent = FALSE,
                           label_format = format) {
    data <- ggplot2::flip_data(data, flipped_aes)

    # abs() so a bar with negative segments still has shares that add to
    # 100% in magnitude, rather than cancelling out towards zero.
    total <- stats::ave(abs(data$y), data$x, FUN = function(v) sum(v, na.rm = TRUE))
    data$prop <- ifelse(total > 0, data$y / total, NA_real_)

    if (is.null(data$label)) {
      data$label <- label_format(if (isTRUE(percent)) data$prop else data$y)
    }

    data$flipped_aes <- flipped_aes
    ggplot2::flip_data(data, flipped_aes)
  }
)
