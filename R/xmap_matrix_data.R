#' Compute incidence matrix data for a crossmap
#'
#' Expands an `xmap_tbl` into every source-by-target cell of its incidence
#' matrix, i.e. the weight matrix with sources as rows and targets as
#' columns. Cells that hold a link carry its weight and link type; the rest
#' are empty. Returns the result as a tibble without plotting it, so it can
#' be inspected, tested, or drawn with your own ggplot2 code.
#' `plot_xmap_matrix()` calls this function.
#'
#' @details
#' Steps:
#' 1. Classify links with [xmap_link_types()].
#' 2. Order the source and target codes with `order`, as for
#'    [xmap_bigraph_data()]; see [xmap_order] for the options.
#' 3. Complete every `.from` x `.to` combination, marking cells without a
#'    link as `"empty"`.
#'
#' `.from` and `.to` are returned as factors whose levels follow `order`, so
#' discrete ggplot2 scales draw rows and columns in that order. Use
#' `ggplot2::scale_y_discrete(limits = rev)` to put the first source at the
#' top.
#'
#' @inheritParams xmap_bigraph_data
#' @return A tibble with one row per `.from` x `.to` cell, ordered by row
#' then column, and columns:
#' - `.element`: `"link"` if the cell holds a link, otherwise `"empty"`.
#' - `.from`, `.to`: the cell's source and target codes, as factors.
#' - `.weight_by`, `.weight_type`, `.relation`, `.from_outdegree`,
#'   `.to_indegree`: as returned by [xmap_link_types()] for link cells;
#'   `NA` for empty cells.
#' @export
#' @examples
#' abc_xmap <- as_xmap_tbl(demo$abc_links, lower, upper, share)
#' xmap_matrix_data(abc_xmap)
#'
#' # links only, via the same selector used for bigraphs
#' xmap_links()(xmap_matrix_data(abc_xmap))
xmap_matrix_data <- function(.xmap, order = "appearance") {
  links <- xmap_link_types(.xmap)
  ord <- resolve_xmap_order(order, links)

  cells <- tidyr::expand_grid(.from = ord$from, .to = ord$to)
  out <- dplyr::left_join(cells, links, by = c(".from", ".to"))
  out$.element <- ifelse(is.na(out$.weight_by), "empty", "link")
  out$.from <- factor(out$.from, levels = ord$from)
  out$.to <- factor(out$.to, levels = ord$to)

  dplyr::relocate(out, ".element")
}
