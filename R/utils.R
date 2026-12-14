# Cache for bh_cairo_works(), so we only probe the device once per session.
bh_cache <- new.env(parent = emptyenv())

#' Is a working cairo graphics device actually available?
#'
#' `capabilities("cairo")` only reports that cairo was compiled into R. On
#' macOS without XQuartz the shared library then fails to load at runtime and
#' `cairo_pdf()` silently degrades to the base `pdf()` device, which can't use
#' arbitrary system fonts. So we open a throwaway device and see what happens.
#'
#' @return `TRUE` if a cairo device opens cleanly.
#' @keywords internal
#' @noRd
bh_cairo_works <- function() {
  if (!is.null(bh_cache$cairo)) {
    return(bh_cache$cairo)
  }

  ok <- isTRUE(capabilities("cairo"))
  if (ok) {
    tmp <- tempfile(fileext = ".pdf")
    n_open <- length(grDevices::dev.list())

    # The DLL failure surfaces as a warning, not an error, so catch both.
    withCallingHandlers(
      tryCatch(
        grDevices::cairo_pdf(tmp),
        error = function(e) ok <<- FALSE
      ),
      warning = function(w) {
        ok <<- FALSE
        invokeRestart("muffleWarning")
      }
    )

    if (length(grDevices::dev.list()) > n_open) {
      grDevices::dev.off()
    }
    unlink(tmp)
  }

  bh_cache$cairo <- ok
  ok
}

