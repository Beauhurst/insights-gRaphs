#' bhstyle: Beauhurst Chart Styling for ggplot2
#'
#' Brand colours, a ggplot2 theme, house number formats and chart helpers
#' for Beauhurst Insights work. Styling only: nothing here reads or writes
#' data.
#'
#' @section Getting started:
#' ```
#' library(ggplot2)
#' library(bhstyle)
#'
#' theme_set(theme_beauhurst())
#'
#' ggplot(mtcars, aes(factor(cyl), mpg)) +
#'   geom_col() +
#'   scale_y_continuous(labels = label_num(axis = TRUE)) +
#'   add_y_grid()
#' ```
#'
#' @keywords internal
#' @importFrom rlang .data
#' @importFrom stats ave
"_PACKAGE"
