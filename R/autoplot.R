#' Plot a crossmap with sensible defaults
#'
#' A one-line way to plot an `xmap_tbl`: `autoplot()` draws it as a
#' bigraph with [plot_xmap_bigraph()] or as an incidence matrix with
#' [plot_xmap_matrix()]. Every other argument is passed on, so anything
#' those functions accept -- `order`, or a list argument such as `.weights`
#' -- works here too.
#'
#' To diagnose links or data that don't form a valid crossmap, use
#' [plot_xmap_tbl_diagnosis()] or [plot_apply_xmap_diagnosis()] instead:
#' they need the original inputs, which an `xmap_tbl` (always valid) or a
#' diagnosis object (offending rows only) doesn't hold.
#'
#' @param object An `xmap_tbl`.
#' @param type Which plot to draw: `"bigraph"` (the default) or `"matrix"`.
#' @param ... Arguments passed on to [plot_xmap_bigraph()] or
#'   [plot_xmap_matrix()].
#' @return A ggplot object.
#' @exportS3Method ggplot2::autoplot
#' @examplesIf rlang::is_installed(c("ggforce", "ggrepel"))
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#'
#' autoplot(simple_xmap)
#' autoplot(simple_xmap, type = "matrix", order = "barycentre")
autoplot.xmap_tbl <- function(object, type = c("bigraph", "matrix"), ...) {
  type <- rlang::arg_match(type)
  switch(
    type,
    bigraph = plot_xmap_bigraph(object, ...),
    matrix = plot_xmap_matrix(object, ...)
  )
}

#' @importFrom ggplot2 autoplot
#' @export
ggplot2::autoplot
