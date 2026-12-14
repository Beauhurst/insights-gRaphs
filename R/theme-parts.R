#' Add gridlines back to one axis
#'
#' [theme_beauhurst()] ships with no gridlines, on the grounds that most
#' charts don't need them and the ones that do only need them on one axis.
#' These add them back, one axis at a time, in a weight and colour light
#' enough to sit behind the data rather than compete with it.
#'
#' Add them after the theme, since they modify it:
#'
#' ```
#' ggplot(df, aes(year, value)) + geom_col() + theme_beauhurst() + add_y_grid()
#' ```
#'
#' `add_y_grid()` is the common case - horizontal lines behind a bar or line
#' chart, letting the reader trace a value across to the axis. `add_x_grid()`
#' is for the rotated equivalent (horizontal bars, or a dot plot).
#'
#' @param linewidth Gridline width. Defaults to `0.3`.
#' @param colour Gridline colour. Defaults to `"gray93"`.
#' @param ... Further arguments passed to [ggplot2::element_line()], e.g.
#'   `linetype = "dashed"`.
#'
#' @return A `ggplot2` theme object, to be added to a plot.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(factor(cyl), mpg)) +
#'   geom_col() +
#'   theme_beauhurst() +
#'   add_y_grid()
#'
#' # Heavier, darker lines
#' add_y_grid(linewidth = 0.5, colour = "gray80")
#' }
add_y_grid <- function(linewidth = 0.3, colour = "gray93", ...) {
  ggplot2::theme(
    panel.grid.major.y = ggplot2::element_line(
      linewidth = linewidth,
      colour = colour,
      ...
    )
  )
}

#' @rdname add_y_grid
#' @export
add_x_grid <- function(linewidth = 0.3, colour = "gray93", ...) {
  ggplot2::theme(
    panel.grid.major.x = ggplot2::element_line(
      linewidth = linewidth,
      colour = colour,
      ...
    )
  )
}

#' Shade the plotting panels
#'
#' Fills the panel background with a light grey, which on a faceted chart
#' makes the individual panels read as distinct cells rather than as one
#' continuous field. Also works on an unfaceted plot, where it simply
#' shades the single panel.
#'
#' Add it after the theme, since it modifies it:
#'
#' ```
#' ggplot(df, aes(x, y)) + geom_point() + facet_wrap(~g) +
#'   theme_beauhurst() + facet_fill()
#' ```
#'
#' If you're combining this with [add_y_grid()], note that grey-on-grey
#' gridlines lose contrast - pass a darker `colour` to the grid function.
#'
#' @param fill Panel fill colour. Defaults to `"gray95"`.
#' @param colour Panel border colour. Defaults to `NA` (no border) - without
#'   this, `element_rect()` inherits a black border from the base theme.
#'   Pass e.g. `"gray80"` if you do want the panels outlined.
#' @param ... Further arguments passed to [ggplot2::element_rect()].
#'
#' @return A `ggplot2` theme object, to be added to a plot.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(mpg, wt)) +
#'   geom_point() +
#'   facet_wrap(~cyl) +
#'   theme_beauhurst() +
#'   facet_fill()
#' }
facet_fill <- function(fill = "gray95", colour = NA, ...) {
  ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = fill, colour = colour, ...)
  )
}
