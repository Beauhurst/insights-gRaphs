#' Beauhurst-branded ggplot2 theme
#'
#' Returns a `ggplot2` theme matching the Beauhurst brand: Public Sans
#' font, no gridlines, bold left-aligned black title, bold facet strip
#' labels, top-left legend, white background. Calling this function also
#' updates default geom colours so that bars, columns, points, and lines
#' render in `bh_purple` and text/labels render in `bh_black_purple` by
#' default.
#'
#' Gridlines are off by default; add them back per axis with [add_x_grid()]
#' and [add_y_grid()], and shade facet panels with [facet_fill()].
#'
#' Apply it the same way you would any other ggplot2 theme:
#'
#' ```
#' library(ggplot2)
#' theme_set(theme_beauhurst())
#' # or
#' ggplot(mtcars, aes(mpg, wt)) + geom_point() + theme_beauhurst()
#' ```
#'
#' Calling `theme_beauhurst()` more than once is safe; the geom defaults
#' will simply be re-applied.
#'
#' @param base_size Base font size in points. Defaults to 10.
#' @param base_family Base font family. Defaults to `"Public Sans"`.
#'   Falls back gracefully to the system default if the font is not
#'   installed.
#' @param set_geom_defaults Logical; if `TRUE` (the default), updates
#'   default colours for common geoms to match the brand palette. Set
#'   to `FALSE` if you want the theme without the colour side effect.
#'
#' @return A `ggplot2` theme object.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(mpg, wt)) +
#'   geom_point() +
#'   labs(title = "Fuel economy") +
#'   theme_beauhurst()
#'
#' # Horizontal gridlines and shaded panels on a faceted chart.
#' ggplot(mtcars, aes(mpg, wt, colour = factor(gear))) +
#'   geom_point() +
#'   facet_wrap(~cyl) +
#'   theme_beauhurst() +
#'   add_y_grid() +
#'   facet_fill()
#' }
theme_beauhurst <- function(
  base_size = 10,
  base_family = "Public Sans",
  set_geom_defaults = TRUE
) {
  if (isTRUE(set_geom_defaults)) {
    # Fill-based geoms: solid purple fill, no outline noise
    ggplot2::update_geom_defaults("col", list(fill = bh_purple, colour = NA))
    ggplot2::update_geom_defaults("bar", list(fill = bh_purple, colour = NA))

    # Stroke-based geoms: purple stroke
    ggplot2::update_geom_defaults("point", list(colour = bh_purple))
    ggplot2::update_geom_defaults("line", list(colour = bh_purple))

    # Text geoms: dark purple for legibility
    ggplot2::update_geom_defaults("text", list(colour = bh_black_purple))
    ggplot2::update_geom_defaults("label", list(colour = bh_black_purple))
  }

  ggplot2::theme_minimal(base_family = base_family, base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = 11, colour = "black"),
      plot.title.position = "plot",
      plot.background = ggplot2::element_rect(fill = "white", colour = "white"),
      strip.text = ggplot2::element_text(face = "bold"),
      legend.position = "top",
      legend.justification = "left",
      axis.text = ggplot2::element_text(size = 9),
      axis.title = ggplot2::element_text(size = 9)
    )
}
