#' Save a chart to several file formats at once
#'
#' Writes the same chart out in each requested format, one subdirectory per
#' format, so a single call produces both the raster version you paste into a
#' deck and the vector version a designer can edit:
#'
#' ```
#' save_chart("my_chart")
#' #> png/my_chart.png
#' #> svg/my_chart.svg
#' ```
#'
#' The only directories created are the per-format ones. Anything else comes
#' from you: put a path in `file_name` (or in `dir`) and the format folder is
#' slotted in just above the file.
#'
#' ```
#' save_chart("reports/q3/my_chart")
#' #> reports/q3/png/my_chart.png
#' #> reports/q3/svg/my_chart.svg
#' ```
#'
#' `dpi` is only meaningful for raster formats and is ignored for vector ones.
#'
#' @param file_name Name for the output file, without extension. May include
#'   a directory path, which is used as-is.
#' @param chart A ggplot object. Defaults to [ggplot2::last_plot()], so you
#'   can call this straight after printing a chart.
#' @param width,height Dimensions in inches. Default 8 x 5.
#' @param formats Character vector of file extensions to write. Defaults to
#'   `c("png", "svg")`. Anything `ggplot2::ggsave()` supports works, e.g.
#'   `c("png", "pdf")` or just `"png"`.
#' @param dir Optional directory to write into, prepended to any path in
#'   `file_name`. Defaults to `"."`, i.e. the working directory. Useful for
#'   sending a batch of charts to one place without pasting paths together.
#' @param subdir_by_format Logical; if `TRUE` (the default) files go into a
#'   `<format>/` subfolder. Set to `FALSE` to write them all side by side.
#' @param dpi Resolution for raster formats. Defaults to 350.
#' @param ... Further arguments passed to [ggplot2::ggsave()], e.g.
#'   `bg = "transparent"`.
#'
#' @details
#' PDF output uses [grDevices::cairo_pdf()] where available, because the base
#' `pdf()` device only supports a fixed set of fonts and errors on the brand
#' font that [theme_beauhurst()] asks for. Pass `device` explicitly to
#' override. Note that on macOS, cairo requires XQuartz - without it, PDF
#' output of a chart using the brand font will fail, and `"svg"` is the
#' better vector format to reach for. The `"png"` and `"svg"` defaults work
#' regardless.
#'
#' @return Invisibly, a character vector of the paths written.
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(mpg, wt)) + geom_point() + theme_beauhurst()
#' save_chart("fuel_economy")
#'
#' # Into a folder of your choosing
#' save_chart("outputs/figs/fuel_economy")
#'
#' # Just a PNG, wider
#' save_chart("fuel_economy", formats = "png", width = 12)
#' }
save_chart <- function(
  file_name,
  chart = ggplot2::last_plot(),
  width = 8,
  height = 5,
  formats = c("png", "svg"),
  dir = ".",
  subdir_by_format = TRUE,
  dpi = 350,
  ...
) {
  stopifnot(is.character(file_name), length(file_name) == 1, nzchar(file_name))
  stopifnot(is.character(formats), length(formats) >= 1)

  # Tolerate a leading dot, and normalise case, so both "png" and ".PNG" work.
  formats <- tolower(sub("^\\.", "", formats))

  # ggsave() only honours dpi for raster devices; passing it to a vector
  # device is harmless but we keep it explicit about which is which.
  raster_formats <- c("png", "jpg", "jpeg", "tiff", "tif", "bmp")

  dots <- list(...)
  paths <- character(length(formats))

  # Any directory the user put in `file_name` is theirs; we only ever add the
  # per-format folder, immediately above the file itself.
  base_name <- basename(file_name)
  name_dir <- dirname(file_name)

  for (i in seq_along(formats)) {
    fmt <- formats[i]

    parts <- c(dir, name_dir, if (isTRUE(subdir_by_format)) fmt)
    parts <- parts[nzchar(parts) & parts != "."]
    out_dir <- if (length(parts) > 0) do.call(file.path, as.list(parts)) else "."
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

    path <- file.path(out_dir, paste0(base_name, ".", fmt))

    args <- c(list(filename = path, plot = chart, width = width, height = height), dots)
    if (fmt %in% raster_formats) {
      args$dpi <- dpi
    }

    # The base pdf() device can only use a fixed set of fonts, so it errors on
    # the brand font. cairo_pdf can use any installed system font.
    if (fmt == "pdf" && is.null(dots$device)) {
      if (bh_cairo_works()) {
        args$device <- grDevices::cairo_pdf
      } else {
        warning(
          "save_chart(): cairo is unavailable, so PDF output falls back to the ",
          "base pdf() device, which only supports a fixed set of fonts. If your ",
          "chart uses a custom font (theme_beauhurst() asks for Public Sans) ",
          "this will fail with \"invalid font type\".\n",
          "Install XQuartz (https://www.xquartz.org) for cairo support, or use ",
          "formats = \"svg\" for a vector format that works without it.",
          call. = FALSE
        )
      }
    }

    do.call(ggplot2::ggsave, args)

    paths[i] <- path
  }

  invisible(paths)
}
