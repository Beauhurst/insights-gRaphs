#' Beauhurst brand colour ramps
#'
#' The full Beauhurst palette, as four hue ramps. Every ramp is ordered
#' **darkest first**: index `0` is the darkest shade and the highest index is
#' the lightest, so `bh_teal_0` is near-black and `bh_teal_10` is near-white.
#'
#' `bh_palettes` is the source of truth — a named list of four character
#' vectors, each with names `"0"`, `"1"`, ... Each individual shade is also
#' exported as a constant so you can reference it directly:
#'
#' ```
#' bh_palettes$teal          # the whole ramp
#' bh_palettes$teal[["3"]]   # "#246E75"
#' bh_teal_3                 # "#246E75"
#' ```
#'
#' Use [bh_pal()] to pull an evenly spaced subset for a scale.
#'
#' @section Ramp lengths:
#' Purple has 10 shades (`0`-`9`); teal, blue, and pink have 11 (`0`-`10`).
#' There is no `bh_purple_10`.
#'
#' @section Legacy names:
#' The six original brand constants still work and are unchanged, so existing
#' code keeps running. Five of them are positions on the new purple ramp:
#'
#' \describe{
#'   \item{`bh_black_purple`}{`#211E52` = `bh_purple_0`}
#'   \item{`bh_dark_purple`}{`#38358E` = `bh_purple_1`}
#'   \item{`bh_purple`}{`#6B67DA` = `bh_purple_4`, the primary brand colour}
#'   \item{`bh_light_purple`}{`#BBBAF6` = `bh_purple_7`}
#'   \item{`bh_white_purple`}{`#EAEAFF` = `bh_purple_9`}
#'   \item{`bh_yellow`}{`#FFB914`, the contrast/highlight colour. Not part of
#'     any ramp.}
#'   \item{`bh_colors`}{A named vector of exactly those six. Left at length 6
#'     on purpose — code passing it to `scale_fill_manual()` would silently
#'     change behaviour if the new shades were folded in.}
#' }
#'
#' @format `bh_palettes` is a named list of four character vectors; each
#'   individual `bh_<hue>_<n>` constant is a single hex string.
#' @name bh_palettes
#' @export
bh_palettes <- list(
  purple = c(
    "#211E52", "#38358E", "#4441AC", "#4F4CCA", "#6B67DA",
    "#8C8AED", "#A4A2F2", "#BBBAF6", "#D3D2FB", "#EAEAFF"
  ),
  teal = c(
    "#09191B", "#112F32", "#1A4D51", "#246E75", "#3098A1", "#43BCC7",
    "#75CFD7", "#A2E1E6", "#C9F0F3", "#E5F9FB", "#F6FDFE"
  ),
  # Supplied lightest-first; reversed here so 0 is the darkest, as with the
  # other ramps.
  blue = c(
    "#062045", "#0B2E61", "#0F3D7D", "#144B99", "#1859B5", "#3175CC",
    "#4E91E6", "#72A7EA", "#96BEEF", "#BAD4F3", "#DEEAF7"
  ),
  pink = c(
    "#3D0824", "#5A0E36", "#781349", "#95185B", "#B31E6D", "#D23086",
    "#EB4DA1", "#EF72B4", "#F397C8", "#F8BCDB", "#FCE1EF"
  )
)

# Index each ramp from 0 so the names match the constant suffixes.
bh_palettes <- lapply(bh_palettes, function(x) {
  names(x) <- as.character(seq_along(x) - 1L)
  x
})

#' Pull colours from a Beauhurst ramp
#'
#' Returns a hue ramp, or an evenly spaced subset of it. Handy for feeding a
#' scale without hand-picking indices.
#'
#' The subset always spans the whole ramp, so it includes the darkest and
#' lightest shades. Those extremes are near-black and near-white, which is
#' what you want for a sequential fill but usually too much contrast for
#' categorical series — for those, index the ramp directly
#' (`unname(bh_palettes$teal[c("3", "5", "7")])`) and pick shades that sit
#' apart from each other without hitting the ends.
#'
#' The result is unnamed on purpose. `scale_fill_manual()` and friends match
#' *named* `values` against your data's categories, so ramp positions like
#' `"3"` would match nothing and every bar would come out grey. The same goes
#' for indexing `bh_palettes` yourself, which is why the example above wraps
#' it in `unname()`.
#'
#' @param hue One of `"purple"`, `"teal"`, `"blue"`, or `"pink"`.
#' @param n Number of colours to return. Defaults to `NULL`, meaning the whole
#'   ramp.
#' @param reverse Logical; if `TRUE`, return lightest first instead of
#'   darkest first. Defaults to `FALSE`.
#'
#' @return An unnamed character vector of hex codes, darkest first unless
#'   `reverse = TRUE`.
#' @export
#'
#' @examples
#' bh_pal("teal")
#' bh_pal("pink", 4)
#' bh_pal("blue", 3, reverse = TRUE)
#'
#' \dontrun{
#' library(ggplot2)
#' ggplot(df, aes(x, y, fill = grp)) +
#'   geom_col() +
#'   scale_fill_manual(values = bh_pal("teal", 4))
#' }
bh_pal <- function(hue = c("purple", "teal", "blue", "pink"), n = NULL,
                   reverse = FALSE) {
  hue <- match.arg(hue)
  ramp <- bh_palettes[[hue]]

  if (!is.null(n)) {
    stopifnot(is.numeric(n), length(n) == 1, n >= 1)
    if (n > length(ramp)) {
      stop(
        sprintf(
          "bh_pal(): the %s ramp has %d shades; asked for %d.",
          hue, length(ramp), n
        ),
        call. = FALSE
      )
    }
    ramp <- ramp[round(seq(1, length(ramp), length.out = n))]
  }

  if (isTRUE(reverse)) ramp <- rev(ramp)
  unname(ramp)
}


# ---- Individual shade constants ------------------------------------------
# Derived from bh_palettes rather than re-typed, so the two can't drift apart.

#' @rdname bh_palettes
#' @export
bh_purple_0 <- bh_palettes$purple[["0"]]
#' @rdname bh_palettes
#' @export
bh_purple_1 <- bh_palettes$purple[["1"]]
#' @rdname bh_palettes
#' @export
bh_purple_2 <- bh_palettes$purple[["2"]]
#' @rdname bh_palettes
#' @export
bh_purple_3 <- bh_palettes$purple[["3"]]
#' @rdname bh_palettes
#' @export
bh_purple_4 <- bh_palettes$purple[["4"]]
#' @rdname bh_palettes
#' @export
bh_purple_5 <- bh_palettes$purple[["5"]]
#' @rdname bh_palettes
#' @export
bh_purple_6 <- bh_palettes$purple[["6"]]
#' @rdname bh_palettes
#' @export
bh_purple_7 <- bh_palettes$purple[["7"]]
#' @rdname bh_palettes
#' @export
bh_purple_8 <- bh_palettes$purple[["8"]]
#' @rdname bh_palettes
#' @export
bh_purple_9 <- bh_palettes$purple[["9"]]

#' @rdname bh_palettes
#' @export
bh_teal_0 <- bh_palettes$teal[["0"]]
#' @rdname bh_palettes
#' @export
bh_teal_1 <- bh_palettes$teal[["1"]]
#' @rdname bh_palettes
#' @export
bh_teal_2 <- bh_palettes$teal[["2"]]
#' @rdname bh_palettes
#' @export
bh_teal_3 <- bh_palettes$teal[["3"]]
#' @rdname bh_palettes
#' @export
bh_teal_4 <- bh_palettes$teal[["4"]]
#' @rdname bh_palettes
#' @export
bh_teal_5 <- bh_palettes$teal[["5"]]
#' @rdname bh_palettes
#' @export
bh_teal_6 <- bh_palettes$teal[["6"]]
#' @rdname bh_palettes
#' @export
bh_teal_7 <- bh_palettes$teal[["7"]]
#' @rdname bh_palettes
#' @export
bh_teal_8 <- bh_palettes$teal[["8"]]
#' @rdname bh_palettes
#' @export
bh_teal_9 <- bh_palettes$teal[["9"]]
#' @rdname bh_palettes
#' @export
bh_teal_10 <- bh_palettes$teal[["10"]]

#' @rdname bh_palettes
#' @export
bh_blue_0 <- bh_palettes$blue[["0"]]
#' @rdname bh_palettes
#' @export
bh_blue_1 <- bh_palettes$blue[["1"]]
#' @rdname bh_palettes
#' @export
bh_blue_2 <- bh_palettes$blue[["2"]]
#' @rdname bh_palettes
#' @export
bh_blue_3 <- bh_palettes$blue[["3"]]
#' @rdname bh_palettes
#' @export
bh_blue_4 <- bh_palettes$blue[["4"]]
#' @rdname bh_palettes
#' @export
bh_blue_5 <- bh_palettes$blue[["5"]]
#' @rdname bh_palettes
#' @export
bh_blue_6 <- bh_palettes$blue[["6"]]
#' @rdname bh_palettes
#' @export
bh_blue_7 <- bh_palettes$blue[["7"]]
#' @rdname bh_palettes
#' @export
bh_blue_8 <- bh_palettes$blue[["8"]]
#' @rdname bh_palettes
#' @export
bh_blue_9 <- bh_palettes$blue[["9"]]
#' @rdname bh_palettes
#' @export
bh_blue_10 <- bh_palettes$blue[["10"]]

#' @rdname bh_palettes
#' @export
bh_pink_0 <- bh_palettes$pink[["0"]]
#' @rdname bh_palettes
#' @export
bh_pink_1 <- bh_palettes$pink[["1"]]
#' @rdname bh_palettes
#' @export
bh_pink_2 <- bh_palettes$pink[["2"]]
#' @rdname bh_palettes
#' @export
bh_pink_3 <- bh_palettes$pink[["3"]]
#' @rdname bh_palettes
#' @export
bh_pink_4 <- bh_palettes$pink[["4"]]
#' @rdname bh_palettes
#' @export
bh_pink_5 <- bh_palettes$pink[["5"]]
#' @rdname bh_palettes
#' @export
bh_pink_6 <- bh_palettes$pink[["6"]]
#' @rdname bh_palettes
#' @export
bh_pink_7 <- bh_palettes$pink[["7"]]
#' @rdname bh_palettes
#' @export
bh_pink_8 <- bh_palettes$pink[["8"]]
#' @rdname bh_palettes
#' @export
bh_pink_9 <- bh_palettes$pink[["9"]]
#' @rdname bh_palettes
#' @export
bh_pink_10 <- bh_palettes$pink[["10"]]


# ---- Legacy brand constants ----------------------------------------------
# Unchanged, so existing code keeps working. See the "Legacy names" section
# of ?bh_palettes for where these sit on the new purple ramp.

#' Beauhurst brand colours (original six)
#'
#' A named character vector of the six original brand colours. Kept at exactly
#' six entries so that code passing it straight to a ggplot2 scale doesn't
#' silently change behaviour now that the fuller ramps exist. Each is also
#' exported as an individual constant:
#'
#' ```
#' bh_colors[["purple"]]   # "#6B67DA"
#' bh_purple               # "#6B67DA"
#' ```
#'
#' For the full palette, see [bh_palettes] and [bh_pal()].
#'
#' Used by [theme_beauhurst()] for default geom colours.
#'
#' @format A named character vector with 6 elements:
#' \describe{
#'   \item{purple}{`#6B67DA` - primary brand colour}
#'   \item{black_purple}{`#211E52` - darkest accent, good for text}
#'   \item{dark_purple}{`#38358E` - secondary dark accent}
#'   \item{light_purple}{`#BBBAF6` - secondary light accent}
#'   \item{white_purple}{`#EAEAFF` - palest tint, good for backgrounds}
#'   \item{yellow}{`#FFB914` - contrast / highlight colour}
#' }
#' @export
bh_colors <- c(
  purple       = "#6B67DA",
  black_purple = "#211E52",
  dark_purple  = "#38358E",
  light_purple = "#BBBAF6",
  white_purple = "#EAEAFF",
  yellow       = "#FFB914"
)

#' @rdname bh_colors
#' @export
bh_purple <- "#6B67DA"

#' @rdname bh_colors
#' @export
bh_black_purple <- "#211E52"

#' @rdname bh_colors
#' @export
bh_dark_purple <- "#38358E"

#' @rdname bh_colors
#' @export
bh_light_purple <- "#BBBAF6"

#' @rdname bh_colors
#' @export
bh_white_purple <- "#EAEAFF"

#' @rdname bh_colors
#' @export
bh_yellow <- "#FFB914"
