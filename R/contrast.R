#' Pick a legible text colour for a given fill
#'
#' For each fill colour, returns whichever of `dark` or `light` has the higher
#' WCAG contrast ratio against it - so dark text on pale fills, white text on
#' deep ones. Vectorised, so it can colour a whole column of labels at once.
#'
#' ```
#' text_contrast(c(bh_purple_0, bh_purple_4, bh_purple_8, bh_yellow))
#' #> "white" "white" "#211E52" "#211E52"
#' ```
#'
#' Most of the time you won't call this directly: [geom_text_contrast()] and
#' [geom_stackbar()] call it for you on whatever fill each label sits on.
#'
#' @details
#' Rather than a fixed brightness cut-off, the choice is made by comparing the
#' two candidate contrast ratios, so it adapts if you pass a different `dark`
#' or `light`. A fill with transparency is judged as it appears over a white
#' page, since that is what the reader sees. `NA` fills get `dark`, on the
#' assumption that the label sits on the (white) plot background.
#'
#' @param fill Character vector of colours - hex codes (`"#6B67DA"`) or any
#'   name R recognises (`"grey80"`).
#' @param dark Colour to use on light fills. Defaults to `bh_black_purple`,
#'   the colour [theme_beauhurst()] uses for text.
#' @param light Colour to use on dark fills. Defaults to `"white"`.
#'
#' @return A character vector the same length as `fill`, each element either
#'   `dark` or `light`.
#' @export
#'
#' @examples
#' text_contrast(bh_pal("teal"))
#'
#' # Plain black instead of the brand dark purple
#' text_contrast(bh_pal("pink", 5), dark = "black")
text_contrast <- function(fill, dark = bh_black_purple, light = "white") {
  stopifnot(length(dark) == 1, length(light) == 1)

  out <- rep(dark, length(fill))
  ok <- !is.na(fill)
  if (!any(ok)) {
    return(out)
  }

  l_fill <- bh_luminance(fill[ok])
  l_dark <- bh_luminance(dark)
  l_light <- bh_luminance(light)

  out[ok] <- ifelse(
    bh_contrast_ratio(l_fill, l_dark) >= bh_contrast_ratio(l_fill, l_light),
    dark,
    light
  )
  out
}

#' WCAG relative luminance of a colour
#'
#' Any alpha channel is composited over white first, so a half-transparent
#' purple is scored as the lilac a reader actually sees on the page.
#'
#' @param col Character vector of colours, no `NA`s.
#' @return Numeric vector of luminances in `[0, 1]`.
#' @keywords internal
#' @noRd
bh_luminance <- function(col) {
  rgba <- grDevices::col2rgb(col, alpha = TRUE) / 255
  a <- rep(rgba[4, ], each = 3)
  rgb <- rgba[1:3, , drop = FALSE] * a + (1 - a)

  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  as.vector(c(0.2126, 0.7152, 0.0722) %*% lin)
}

#' WCAG contrast ratio between two luminances, from 1 (none) to 21
#' @keywords internal
#' @noRd
bh_contrast_ratio <- function(l1, l2) {
  (pmax(l1, l2) + 0.05) / (pmin(l1, l2) + 0.05)
}
