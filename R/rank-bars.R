#' Ranked horizontal bar chart
#'
#' The "top 10 investors / sectors / local authorities" chart in one call:
#' one horizontal bar per row, largest at the top, each with its value
#' printed beside it, and optionally one or more bars picked out in a
#' highlight colour.
#'
#' ```
#' bh_rank_bars(investors, investor_name, n_deals, n = 10)
#' ```
#'
#' It returns an ordinary ggplot, so finish it off as usual with
#' `+ labs(title = ...)`, `+ theme(...)` and [save_chart()].
#'
#' @section What it does for you:
#' - Sorts the bars (largest at the top) and keeps the top `n`.
#' - Wraps long names onto several lines rather than squeezing the bars.
#' - Labels every bar with `label_format`, house-style numbers by default.
#' - Hides the value axis, since every bar carries its value.
#' - Stops if a name appears twice, because a ranking with a repeated name
#'   is a sign the data wasn't summarised first (one row per company per
#'   year, say) and the bars would be wrong.
#'
#' @section Labels inside the bars:
#' With `labels_inside = TRUE` each value sits inside the end of its bar, in
#' white or dark text to suit the bar colour (see [text_contrast()]). Bars
#' shorter than a fifth of the longest are too short to hold a label, so
#' those labels sit just past the end of the bar instead.
#'
#' @param data A data frame with one row per bar.
#' @param label,value Columns holding each bar's name and length. Expressions
#'   work too, e.g. `value = amount / 1e6`.
#' @param n Keep only the `n` largest bars. Defaults to `NULL` (all rows).
#' @param highlight Names (values of `label`) to pick out in
#'   `highlight_fill`, e.g. `highlight = "Scotland"`. Defaults to `NULL`.
#' @param fill,highlight_fill Bar colours. Default to `bh_purple` and
#'   `bh_yellow`.
#' @param label_format A function that turns the values into label text.
#'   Defaults to [label_num()]; use [label_gbp()] for pounds or
#'   [label_pct()] for shares.
#' @param labels_inside Logical; put the values inside the ends of the bars
#'   rather than just past them. Defaults to `FALSE`.
#' @param wrap Wrap names longer than this many characters onto a new line.
#'   Defaults to `40`.
#' @param label_size Value label size in mm, as for `geom_text(size = )`.
#'   Defaults to `3` (about 8.5pt).
#' @param width Bar thickness, as for [ggplot2::geom_col()]. Defaults to
#'   `0.7`.
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' \dontrun{
#' investors <- data.frame(
#'   investor = c("Fund A", "Fund B", "A rather long investor name Ltd",
#'                "Fund D", "Fund E"),
#'   n_deals  = c(48, 35, 31, 12, 9),
#'   amount   = c(120e6, 95e6, 410e6, 8e6, 30e6)
#' )
#'
#' # Top 3 by deal count
#' bh_rank_bars(investors, investor, n_deals, n = 3) +
#'   ggplot2::labs(title = "Most active investors")
#'
#' # Amounts in pounds, one investor picked out, values inside the bars
#' bh_rank_bars(
#'   investors, investor, amount,
#'   highlight     = "Fund B",
#'   label_format  = label_gbp(),
#'   labels_inside = TRUE
#' )
#' }
bh_rank_bars <- function(
  data,
  label,
  value,
  n = NULL,
  highlight = NULL,
  fill = bh_purple,
  highlight_fill = bh_yellow,
  label_format = label_num(),
  labels_inside = FALSE,
  wrap = 40,
  label_size = 3,
  width = 0.7
) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame, one row per bar.", call. = FALSE)
  }
  stopifnot(
    is.null(n) || (is.numeric(n) && length(n) == 1 && n >= 1),
    is.function(label_format),
    is.logical(labels_inside), length(labels_inside) == 1
  )

  names_raw <- as.character(rlang::eval_tidy(rlang::enquo(label), data))
  values <- rlang::eval_tidy(rlang::enquo(value), data)
  if (!is.numeric(values)) {
    stop(
      "`value` must be numeric, but it's ", class(values)[1], ".",
      call. = FALSE
    )
  }

  bars <- data.frame(name = names_raw, value = values)

  # A bar with no value has no length and no rank; say so rather than
  # drawing an unexplained gap.
  missing <- is.na(bars$value) | is.na(bars$name)
  if (any(missing)) {
    message(
      "bh_rank_bars(): dropping ", sum(missing),
      " row(s) with a missing name or value."
    )
    bars <- bars[!missing, , drop = FALSE]
  }
  if (nrow(bars) == 0) {
    stop("There are no rows left to plot.", call. = FALSE)
  }

  dupes <- unique(bars$name[duplicated(bars$name)])
  if (length(dupes) > 0) {
    stop(
      "Each bar needs its own row, but ", length(dupes), " name(s) appear ",
      "more than once (e.g. \"", dupes[1], "\").\n",
      "Summarise first, e.g. ",
      "`df |> dplyr::summarise(n = dplyr::n(), .by = name)`.",
      call. = FALSE
    )
  }

  # Largest first; ties broken by name so the order is the same every run.
  bars <- bars[order(-bars$value, bars$name), , drop = FALSE]
  if (!is.null(n)) {
    bars <- utils::head(bars, n)
  }

  if (!is.null(highlight)) {
    absent <- setdiff(highlight, bars$name)
    if (length(absent) > 0) {
      warning(
        "Can't highlight ", paste0("\"", absent, "\"", collapse = ", "),
        ": not among the bars shown.",
        call. = FALSE
      )
    }
  }
  bars$fill <- ifelse(bars$name %in% highlight, highlight_fill, fill)

  # Value labels, just past the end of each bar (or just inside it). Bars
  # pointing left (negative values) get their labels mirrored.
  longest <- max(abs(bars$value))
  pad <- 0.01 * longest
  direction <- ifelse(bars$value < 0, -1, 1)
  inside <- labels_inside & abs(bars$value) >= 0.2 * longest

  bars$text <- label_format(bars$value)
  bars$text_x <- bars$value + ifelse(inside, -1, 1) * direction * pad
  bars$hjust <- ifelse(xor(inside, direction < 0), 1, 0)
  bars$text_colour <- ifelse(inside, text_contrast(bars$fill), bh_black_purple)

  # Wrapped names, as a factor running from the smallest bar (bottom of the
  # chart) to the largest (top).
  bars$wrapped <- vapply(
    strwrap(bars$name, width = wrap, simplify = FALSE),
    paste, character(1),
    collapse = "\n"
  )
  bars$wrapped <- factor(bars$wrapped, levels = rev(unique(bars$wrapped)))

  # Room past the bars for the labels on either side the bars point to.
  room <- c(if (any(bars$value < 0)) 0.15 else 0, 0.15)

  # I() hands the colours straight to the geoms, so a fill or colour scale
  # added by the user later doesn't recolour the bars.
  ggplot2::ggplot(bars, ggplot2::aes(x = .data$value, y = .data$wrapped)) +
    ggplot2::geom_col(ggplot2::aes(fill = I(.data$fill)), width = width) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = .data$text_x,
        label = .data$text,
        hjust = .data$hjust,
        colour = I(.data$text_colour)
      ),
      size = label_size
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = room)) +
    # A label on the longest bar can still run a little past the panel edge.
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )
}
