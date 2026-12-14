#' Text labels that switch colour to stay legible on their fill
#'
#' A drop-in for [ggplot2::geom_text()] for labels that sit on top of filled
#' shapes - bar segments, heatmap tiles, treemap cells. Each label picks dark
#' or white text for whatever fill is underneath it (see [text_contrast()]),
#' so you no longer need a hand-built `colour` column and
#' `scale_colour_manual(values = c("white", "black"))` to keep labels readable
#' as the fill gets darker.
#'
#' The layer needs to know each label's fill, so map `fill` to the same
#' variable as the shape underneath - usually by putting it in the top-level
#' `ggplot(aes(...))`, where this layer inherits it automatically:
#'
#' ```
#' ggplot(df, aes(sector, year, fill = n)) +
#'   geom_tile() +
#'   geom_text_contrast(aes(label = n))
#' ```
#'
#' If the shape has a fixed fill rather than a mapped one, pass the same
#' colour here as a constant: `geom_text_contrast(fill = bh_purple)`.
#'
#' For stacked bars, [geom_stackbar()] does the bars, the centred labels and
#' the contrast in one call.
#'
#' @inheritParams ggplot2::geom_text
#' @param dark,light The two text colours to choose between. Default to
#'   `bh_black_purple` (on light fills) and `"white"` (on dark ones).
#' @param hide_below Drop labels on stacked segments thinner than this
#'   fraction of the panel, e.g. `0.04` for 4%. Only applies when the layer
#'   uses [ggplot2::position_stack()] or [ggplot2::position_fill()];
#'   otherwise ignored. Defaults to `0`, i.e. keep everything.
#' @param show.legend Defaults to `FALSE`, since the labels are reading the
#'   fill scale rather than adding anything to it - left on, they'd stamp a
#'   letter "a" onto every fill legend key.
#' @param ... Other arguments passed to [ggplot2::layer()], usually fixed
#'   aesthetics such as `size = 3` or `fontface = "bold"`.
#'
#' @return A ggplot2 layer.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # Heatmap: the labels flip to white as the tiles darken
#' tiles <- expand.grid(x = letters[1:5], y = 1:4)
#' tiles$n <- seq_len(nrow(tiles))
#' ggplot(tiles, aes(x, y, fill = n)) +
#'   geom_tile() +
#'   geom_text_contrast(aes(label = n)) +
#'   scale_fill_gradientn(colours = bh_pal("teal", reverse = TRUE)) +
#'   theme_beauhurst()
#'
#' # Single-colour bars with labels inside
#' ggplot(mtcars, aes(factor(cyl), mpg)) +
#'   stat_summary(geom = "col", fun = mean) +
#'   geom_text_contrast(
#'     aes(label = after_stat(round(y))),
#'     stat = "summary", fun = mean, vjust = 1.5, fill = bh_purple
#'   ) +
#'   theme_beauhurst()
#' }
geom_text_contrast <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  dark = bh_black_purple,
  light = "white",
  hide_below = 0,
  na.rm = FALSE,
  show.legend = FALSE,
  inherit.aes = TRUE
) {
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomTextContrast,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      dark = dark,
      light = light,
      hide_below = hide_below,
      na.rm = na.rm,
      ...
    )
  )
}

# ggplot2's text geom, plus a `fill` aesthetic it never draws but reads to
# choose each label's colour. Declaring `fill` here (rather than just reading
# an inherited column) is what lets the layer pick it up from the plot's
# top-level aes() and run it through the same fill scale as the bars.
GeomTextContrast <- ggplot2::ggproto(
  "GeomTextContrast",
  ggplot2::GeomText,

  default_aes = local({
    aes <- ggplot2::GeomText$default_aes
    aes$fill <- NA
    aes
  }),

  draw_panel = function(self, data, panel_params, coord, parse = FALSE,
                        na.rm = FALSE, check_overlap = FALSE,
                        size.unit = "mm", contrast = TRUE,
                        dark = bh_black_purple, light = "white",
                        hide_below = 0) {
    if (hide_below > 0) {
      data <- data[!bh_thin_segment(data, panel_params, coord, hide_below), ,
        drop = FALSE
      ]
      # A panel where every segment is too thin has nothing left to draw.
      if (nrow(data) == 0) {
        return(ggplot2::zeroGrob())
      }
    }

    # `fill` arrives here already through the fill scale, so it's a real
    # colour whatever the user mapped - a factor, a number, a gradient.
    if (isTRUE(contrast)) {
      data$colour <- text_contrast(data$fill, dark = dark, light = light)
    }

    ggplot2::ggproto_parent(ggplot2::GeomText, self)$draw_panel(
      data, panel_params, coord,
      parse = parse,
      na.rm = na.rm,
      check_overlap = check_overlap,
      size.unit = size.unit
    )
  }
)

#' Which stacked label segments are too thin to hold a label?
#'
#' Works in the panel's own 0-1 coordinates, after the coord has transformed
#' the data, so the cut-off means the same thing on a count axis, a share
#' axis, a log axis, or after `coord_flip()`. Stacking leaves a `ymin`/`ymax`
#' (or, for horizontal bars, `xmin`/`xmax`) on each label giving the extent of
#' the segment it labels.
#'
#' Horizontal stacks carry a zero-height `ymin`/`ymax` as well as the real
#' `xmin`/`xmax`, so rather than guess the orientation we measure both and
#' take the larger: the stacking axis is the one with any extent.
#'
#' @return Logical vector, `TRUE` for rows to drop.
#' @keywords internal
#' @noRd
bh_thin_segment <- function(data, panel_params, coord, hide_below) {
  npc <- coord$transform(data, panel_params)

  span <- function(lo, hi) {
    if (all(c(lo, hi) %in% names(npc))) abs(npc[[hi]] - npc[[lo]]) else NULL
  }
  y_extent <- span("ymin", "ymax")
  x_extent <- span("xmin", "xmax")

  # Not stacked, so there's no segment to measure.
  if (is.null(y_extent) && is.null(x_extent)) {
    return(rep(FALSE, nrow(data)))
  }

  if (is.null(y_extent)) y_extent <- 0
  if (is.null(x_extent)) x_extent <- 0
  extent <- pmax(y_extent, x_extent, na.rm = TRUE)
  !is.na(extent) & extent < hide_below
}
