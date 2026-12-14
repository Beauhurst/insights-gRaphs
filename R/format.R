#' Format pounds, counts and percentages in house style
#'
#' One set of number formats for chart labels, axis labels and tables, so the
#' same figure reads the same way on every page of every report:
#'
#' ```
#' fmt_gbp(c(412, 85300, 1.234e6, 999.6e6, 7.37e9))
#' #> "£412" "£85.3k" "£1.23m" "£1.00bn" "£7.37bn"
#'
#' fmt_num(c(85, 999, 1123, 2.5e6))
#' #> "85" "999" "1.12k" "2.50m"
#'
#' fmt_pct(c(0.412, 0.0705, 0.77, 1))
#' #> "41.2%" "7.05%" "77.0%" "100%"
#' ```
#'
#' The `fmt_*()` functions format a vector you already have, e.g. inside
#' `mutate()` or `paste0()`. The `label_*()` functions return a formatter for
#' ggplot2 to call - for a scale's `labels =` or [geom_stackbar()]'s
#' `label_format =`.
#'
#' @section The house rules:
#' - **Three significant figures, at most two decimal places**: `£1.23m`,
#'   `£12.3m`, `£123m`; `0.412` reads `0.41`.
#' - **Trailing zeros stay**, so figures line up and the precision is visibly
#'   the same everywhere: `£1.10m`, `£1.00bn`, `77.0%`.
#' - **Lowercase `k`, `m`, `bn`**. From 1,000 up every number takes a unit,
#'   so no label needs more than three digits.
#' - **The unit is chosen after rounding**, so £999.6m reads `£1.00bn`, never
#'   `£1,000m`.
#' - Whole counts below 1,000 stay whole in `fmt_num()`: `85`, not `85.0`.
#'   In a sentence, `fmt_num(x, unit = "none")` gives `2,140` rather than
#'   `2.14k`.
#' - Zero is `£0` / `0` / `0%`; negatives are `-£1.20m`; `NA` stays `NA`.
#'
#' For a fixed two decimals in millions or billions instead, use `digits = 2`:
#' `fmt_gbp(x, digits = 2)` gives `£1.23m`, `£12.30m`, `£7.37bn`.
#'
#' @section Axis labels:
#' A chart axis needs different rules from data labels. Formatting each tick on
#' its own gives mixed units (`£500m £1.00bn £1.50bn`) and false precision
#' (`25.0% 50.0% 75.0%`). With `axis = TRUE`, a `label_*()` formatter picks
#' **one unit for the whole axis** (from its largest tick) and **the fewest
#' decimals that show every tick exactly**, the same on every tick:
#'
#' ```
#' label_gbp(axis = TRUE)(c(0, 5e8, 1e9, 1.5e9))
#' #> "£0" "£0.5bn" "£1.0bn" "£1.5bn"
#' label_pct(axis = TRUE)(c(0, 0.25, 0.5, 0.75))
#' #> "0%" "25%" "50%" "75%"
#' ```
#'
#' @param x A numeric vector. For `fmt_pct()`, shares: `0.25` means 25%.
#' @param sig Significant figures. Defaults to `3`. Values of 1,000 or more
#'   in the chosen unit (e.g. `£1,234m` with `unit = "m"`) are shown whole.
#' @param digits Optional fixed number of decimal places, used instead of
#'   `sig` - e.g. `digits = 2` for `£1.23m` / `£12.30m`, or `digits = 0` for
#'   whole percentages. Defaults to `NULL` (use `sig`).
#' @param unit Which unit to show amounts in. `"auto"` (the default) picks
#'   `k`, `m` or `bn` for each number separately. `"none"` writes the number
#'   out in full with commas (`£1,234,567`). `"k"`, `"m"` or `"bn"` puts every
#'   number in that unit.
#' @param prefix Currency symbol. Defaults to £ (written `"\u00a3"` above,
#'   because R package code has to be plain ASCII); use `"€"` or `"$"` for
#'   other currencies.
#' @param axis Logical; use the axis rules described above. Defaults to
#'   `FALSE`. Set it to `TRUE` when the formatter goes in a scale's
#'   `labels =`, and leave it `FALSE` for data labels.
#'
#' @return `fmt_*()`: a character vector the same length as `x`.
#'   `label_*()`: a function that takes a numeric vector and returns one.
#' @export
#'
#' @examples
#' fmt_gbp(c(412, 85300, 1.234e6, 999.6e6, 7.37e9))
#' fmt_gbp(c(1.234e6, 12.3e6), digits = 2)
#' fmt_gbp(1234567, unit = "none")
#' fmt_gbp(2.5e6, prefix = "€")
#'
#' fmt_num(c(85, 999, 1123, 2.5e6))
#' fmt_pct(c(0.412, 0.0705, 0.77, 1))
#' fmt_pct(0.412, digits = 0)
#'
#' # In running text, counts usually read better written out in full
#' paste0(
#'   "Companies raised ", fmt_gbp(3.2e9), " across ",
#'   fmt_num(2140, unit = "none"), " deals"
#' )
#'
#' \dontrun{
#' library(ggplot2)
#'
#' ggplot(deals, aes(year, amount, fill = stage)) +
#'   geom_stackbar(label_format = label_gbp()) +
#'   scale_y_continuous(labels = label_gbp(axis = TRUE))
#' }
fmt_gbp <- function(x, sig = 3, digits = NULL, unit = "auto",
                    prefix = "\u00a3") {
  bh_format(x, sig = sig, digits = digits, unit = unit, prefix = prefix)
}

#' @rdname fmt_gbp
#' @export
fmt_num <- function(x, sig = 3, digits = NULL, unit = "auto") {
  bh_format(x, sig = sig, digits = digits, unit = unit, whole = TRUE)
}

#' @rdname fmt_gbp
#' @export
fmt_pct <- function(x, sig = 3, digits = NULL) {
  bh_format(x * 100, sig = sig, digits = digits, unit = "none", suffix = "%")
}

#' @rdname fmt_gbp
#' @export
label_gbp <- function(sig = 3, digits = NULL, unit = "auto", prefix = "\u00a3",
                      axis = FALSE) {
  # Check now, so a bad argument errors where it's written rather than later,
  # inside ggplot2, when the plot is drawn.
  bh_check_format_args(sig, digits, unit)
  force(prefix)
  force(axis)
  function(x) {
    bh_format(x, sig = sig, digits = digits, unit = unit, prefix = prefix,
              axis = axis)
  }
}

#' @rdname fmt_gbp
#' @export
label_num <- function(sig = 3, digits = NULL, unit = "auto", axis = FALSE) {
  bh_check_format_args(sig, digits, unit)
  force(axis)
  function(x) {
    bh_format(x, sig = sig, digits = digits, unit = unit, whole = TRUE,
              axis = axis)
  }
}

#' @rdname fmt_gbp
#' @export
label_pct <- function(sig = 3, digits = NULL, axis = FALSE) {
  bh_check_format_args(sig, digits, "none")
  force(axis)
  function(x) {
    bh_format(x * 100, sig = sig, digits = digits, unit = "none",
              suffix = "%", axis = axis)
  }
}

# The size of each unit, as a power of 1,000, and how it's written.
bh_unit_power <- c(none = 0, k = 1, m = 2, bn = 3)
bh_unit_suffix <- c("", "k", "m", "bn")

bh_check_format_args <- function(sig, digits, unit) {
  if (!is.numeric(sig) || length(sig) != 1 || is.na(sig) || sig < 1) {
    stop("`sig` must be a single whole number of 1 or more.", call. = FALSE)
  }
  if (!is.null(digits) &&
      (!is.numeric(digits) || length(digits) != 1 || is.na(digits) ||
       digits < 0)) {
    stop("`digits` must be NULL or a single whole number of 0 or more.",
         call. = FALSE)
  }
  ok_units <- c("auto", names(bh_unit_power))
  if (!is.character(unit) || length(unit) != 1 || !unit %in% ok_units) {
    stop(
      "`unit` must be one of ",
      paste0("\"", ok_units, "\"", collapse = ", "), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' The engine behind every fmt_*() and label_*() function
#'
#' @param x Numeric vector, already scaled (percentages arrive as 0-100).
#' @param whole Logical; show whole numbers below 1,000 without decimals.
#' @param suffix Text after the number, e.g. "%".
#' @param axis Logical; one unit and one number of decimals for all of `x`.
#' @return Character vector.
#' @keywords internal
#' @noRd
bh_format <- function(x, sig = 3, digits = NULL, unit = "auto", prefix = "",
                      suffix = "", whole = FALSE, axis = FALSE) {
  bh_check_format_args(sig, digits, unit)
  if (!is.numeric(x)) {
    stop(
      "Expected numbers to format, got ", class(x)[1], ". ",
      "If these are numbers stored as text, convert them first with ",
      "as.numeric().",
      call. = FALSE
    )
  }

  out <- rep(NA_character_, length(x))
  ok <- is.finite(x)
  if (!any(ok)) {
    return(out)
  }
  v <- x[ok]

  # Which power of 1,000 each number is shown in.
  power <- if (unit != "auto") {
    rep(bh_unit_power[[unit]], length(v))
  } else if (axis) {
    rep(bh_auto_power(max(abs(v)), sig, digits), length(v))
  } else {
    bh_auto_power(abs(v), sig, digits)
  }
  scaled <- v / 1000^power

  # How many decimals each number gets.
  dp <- if (axis) {
    rep(bh_axis_decimals(scaled, digits), length(scaled))
  } else {
    bh_decimals(scaled, sig, digits)
  }
  if (whole) {
    # A whole count below 1,000 is exact; "85.0" would suggest it isn't.
    is_whole <- power == 0 & scaled == round(scaled)
    dp[is_whole] <- 0
  }

  rounded <- round(scaled, dp)
  # Zero needs no unit or decimals; "£0.00m" says nothing "£0" doesn't.
  is_zero <- rounded == 0
  dp[is_zero] <- 0

  body <- prettyNum(
    sprintf("%.*f", as.integer(dp), abs(rounded)),
    big.mark = ",",
    preserve.width = "none"
  )
  unit_txt <- ifelse(is_zero, "", bh_unit_suffix[power + 1])
  sign <- ifelse(rounded < 0, "-", "")

  out[ok] <- paste0(sign, prefix, body, unit_txt, suffix)
  out
}

#' Which unit (power of 1,000) to show a number in
#'
#' Chosen on the number as it would print, not as it is: £999.6m rounds to
#' "£1,000m" at three significant figures, so it is moved up to "£1.00bn".
#' @keywords internal
#' @noRd
bh_auto_power <- function(a, sig, digits) {
  power <- pmin(findInterval(a, c(1e3, 1e6, 1e9)), 3)
  scaled <- a / 1000^power
  printed <- round(scaled, bh_decimals(scaled, sig, digits))
  bump <- printed >= 1000 & power < 3
  power[bump] <- power[bump] + 1
  power
}

#' Decimal places for each number, by the significant-figure or fixed rule
#' @keywords internal
#' @noRd
bh_decimals <- function(scaled, sig, digits) {
  if (!is.null(digits)) {
    return(rep(digits, length(scaled)))
  }
  a <- abs(scaled)
  # Round to `sig` figures first: 9.996 is "10.0", which needs one decimal,
  # not the two that 9.996 itself would suggest.
  a <- signif(a, sig)
  magnitude <- ifelse(a > 0, floor(log10(a)), 0)
  # At most two decimals, whatever `sig` says: 0.412 reads 0.41, not 0.412.
  pmin(2, pmax(0, sig - 1 - magnitude))
}

#' Decimal places for an axis: the fewest (up to 2) that show every tick
#' exactly, unless `digits` fixes it
#' @keywords internal
#' @noRd
bh_axis_decimals <- function(scaled, digits) {
  if (!is.null(digits)) {
    return(digits)
  }
  for (d in 0:1) {
    shifted <- scaled * 10^d
    if (all(abs(shifted - round(shifted)) < 1e-6 * pmax(1, abs(shifted)))) {
      return(d)
    }
  }
  2
}
