#' Plot a crossmap as an incidence matrix
#'
#' Draws an `xmap_tbl` as a grid, with source codes as rows, target codes
#' as columns, and a tile for each link. It does this by:
#' - computing every source-by-target cell with [xmap_matrix_data()], and
#' - returning a ggplot built as described in Details.
#'
#' Unlike [plot_xmap_bigraph()], which needs a row for every code, the
#' matrix shows every possible link, so empty cells make it easy to see
#' which codes don't connect. It grows with the number of sources *times*
#' the number of targets, so it suits small crossmaps, or a subset of a
#' larger one.
#'
#' @details
#' ## Fixed components
#' These depend on the computed cells, so they can't be swapped out:
#' - `ggplot(data = xmap_matrix_data(.xmap, order), aes(x = .to, y = .from))`:
#'   the plot data has one row per cell. See [xmap_matrix_data()] for its
#'   columns.
#' - `scale_y_discrete(limits = rev)` and
#'   `scale_x_discrete(position = "top")`, so the first source and target
#'   in `order` are at the top left, as when reading a matrix.
#' - `coord_fixed()`, for square cells.
#' - `labs()` setting the axis titles to `.xmap`'s source and target column
#'   names. Override them with `+ labs()`.
#'
#' ## Customisable components
#' Each list argument holds the ggplot2 components that draw one visual
#' element. Layers inherit the fixed `x`/`y` mapping.
#'
#' `.tiles`: one tile per cell, filled by link type.
#' ```
#' list(
#'   geom_tile(aes(fill = .weight_type), colour = "grey70", linewidth = 0.3),
#'   scale_fill_manual(
#'     values = c(unit = "#67a9cf", fractional = "#ef8a62"),
#'     breaks = c("unit", "fractional"),
#'     na.value = "white",
#'     name = "weight"
#'   )
#' )
#' ```
#' Empty cells have no link type and are drawn in white.
#'
#' `.weights`: the weight of each link, written in its tile.
#' ```
#' list(geom_text(data = xmap_links(), aes(label = .weight_by), size = 3))
#' ```
#'
#' `.theme`:
#' ```
#' list(
#'   theme_minimal(),
#'   theme(
#'     panel.grid = element_blank(),
#'     axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5),
#'     legend.position = "bottom"
#'   )
#' )
#' ```
#'
#' `.other`: `list()`. Components here are added last, after `.theme`.
#'
#' ## Modifying the plot
#' - **Change an element:** replace its argument. Copy the default from
#'   above as a starting point. Layers for links only need
#'   `data = xmap_links()`; without it they draw on every cell, empty ones
#'   included.
#' - **Remove an element:** set its argument to `list()`, e.g.
#'   `.weights = list()` keeps only the coloured tiles. Every element can be
#'   removed this way and the plot stays correct, just plainer.
#' - **Add components:** use `+` as usual, or `.other` when a component
#'   needs a fixed position in the `+` chain.
#'
#' @inheritParams xmap_bigraph_data
#' @param .tiles,.weights,.theme,.other Lists of ggplot2 components that
#'   draw each visual element of the plot. See Details for the defaults. Use
#'   `list()` to leave an element out.
#' @return A ggplot object.
#' @seealso [xmap_matrix_data()] for the cells on their own;
#'   [plot_xmap_bigraph()] for the same crossmap as a node-link diagram.
#' @export
#' @examples
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#'
#' plot_xmap_matrix(simple_xmap)
#'
#' # pull links towards the diagonal, and drop the weights
#' plot_xmap_matrix(simple_xmap, order = "barycentre", .weights = list())
#'
#' # show relation type instead of link type
#' plot_xmap_matrix(
#'   simple_xmap,
#'   .tiles = list(
#'     ggplot2::geom_tile(ggplot2::aes(fill = .relation), colour = "grey70"),
#'     ggplot2::scale_fill_brewer(palette = "Set2", na.value = "white",
#'                                na.translate = FALSE)
#'   )
#' )
plot_xmap_matrix <- function(
  .xmap,
  order = "appearance",
  .tiles = list(
    ggplot2::geom_tile(
      ggplot2::aes(fill = .data$.weight_type),
      colour = "grey70",
      linewidth = 0.3
    ),
    ggplot2::scale_fill_manual(
      values = c(unit = "#67a9cf", fractional = "#ef8a62"),
      breaks = c("unit", "fractional"),
      na.value = "white",
      name = "weight"
    )
  ),
  .weights = list(
    ggplot2::geom_text(
      data = xmap_links(),
      ggplot2::aes(label = .data$.weight_by),
      size = 3
    )
  ),
  .theme = list(
    ggplot2::theme_minimal(),
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x.top = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5),
      legend.position = "bottom"
    )
  ),
  .other = list()
) {
  cells <- xmap_matrix_data(.xmap, order = order)

  ggplot2::ggplot(cells, ggplot2::aes(x = .data$.to, y = .data$.from)) +
    .tiles +
    .weights +
    ggplot2::scale_y_discrete(limits = rev) +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::coord_fixed() +
    ggplot2::labs(x = get_name_to(.xmap), y = get_name_from(.xmap)) +
    .theme +
    .other
}
