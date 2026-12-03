#' Plot a crossmap as a bigraph
#'
#' Draws an `xmap_tbl` as a two-column node-link diagram (a bigraph), with
#' source codes on the left, target codes on the right, and one arrow per
#' link. It does this by:
#' - computing the layout with [xmap_bigraph_data()], and
#' - returning a ggplot built as described in Details.
#'
#' @details
#' ## Fixed components
#' These depend on the computed layout, so they can't be swapped out:
#' - `ggplot(data = xmap_bigraph_data(.xmap, order), aes(x = .x, y = .y))`:
#'   the plot data has one row per node and per link. See
#'   [xmap_bigraph_data()] for its columns.
#' - `scale_y_reverse()`, so the first code in `order` is at the top.
#' - `scale_x_continuous(expand = expansion(add = 0.15))`, which leaves room
#'   for the node labels at x = 0 and x = 1. Override it with `+` if
#'   long labels are clipped.
#'
#' ## Customisable components
#' Each list argument holds the ggplot2 components that draw one visual
#' element. The defaults use selector helpers ([xmap_links()],
#' [xmap_nodes()], [xmap_weight_labels()]) as each layer's `data`, so each
#' layer draws only its own rows.
#'
#' `.links`: the arrows from each source to its targets.
#' ```
#' list(
#'   ggforce::geom_diagonal(
#'     data = xmap_links(),
#'     aes(xend = .xend - 0.08, yend = .yend, group = .link_id,
#'         linetype = .weight_type, alpha = .weight_by, colour = .from),
#'     linewidth = 0.6, n = 100,
#'     arrow = grid::arrow(length = grid::unit(0.15, "cm"), type = "closed")
#'   ),
#'   scale_colour_discrete(aesthetics = c("colour", "fill")),
#'   scale_linetype_manual(values = c(unit = "solid", fractional = "dashed")),
#'   scale_alpha_continuous(range = c(0.4, 1))
#' )
#' ```
#' The colour scale is shared with `fill`, so the weight labels in
#' `.weights` take the colour of their source's arrows.
#' Dashed arrows carry part of a split source. Each arrow stops short of
#' its target (`.xend - 0.08`) so the head sits beside the label rather than
#' under it.
#'
#' `.nodes`: the code labels in both columns.
#' ```
#' list(
#'   geom_label(
#'     data = xmap_nodes(),
#'     aes(label = .code,
#'         fontface = ifelse(.side == "from" & .n_links > 1, "italic", "plain")),
#'     linewidth = 0, fill = "grey95"
#'   )
#' )
#' ```
#' Split sources are set in italics.
#'
#' `.weights`: the weight of each fractional link.
#' ```
#' list(
#'   ggrepel::geom_label_repel(
#'     data = xmap_weight_labels(),
#'     aes(x = .xmid, y = .ymid, label = .weight_by, fill = .from),
#'     size = 3, linewidth = 0, colour = "white", seed = 1,
#'     direction = "x", max.overlaps = Inf, min.segment.length = 0
#'   )
#' )
#' ```
#' Labels are filled with their source's arrow colour (via the shared scale
#' in `.links`).
#'
#' `.theme`: `list(theme_void(), theme(legend.position = "none"))`.
#'
#' `.other`: `list()`. Components here are added last, after `.theme`.
#'
#' ## Modifying the plot
#' - **Change an element:** replace its argument. Copy the default from
#'   above as a starting point; each layer needs a selector as its `data`.
#' - **Remove an element:** set its argument to `list()`, e.g.
#'   `.weights = list()` drops the weight labels. Every element can be
#'   removed this way and the plot stays correct, just plainer.
#' - **Add components:** use `+` as usual. Use `.other` instead when a
#'   component needs a fixed position in the `+` chain, e.g. an interactive
#'   layer from ggiraph. A layer added without a selector `data` draws over
#'   every row, nodes and links together.
#'
#' The default `.links` needs ggforce and the default `.weights` needs
#' ggrepel. You are prompted to install them only if you use those defaults.
#'
#' @inheritParams xmap_bigraph_data
#' @param .links,.nodes,.weights,.theme,.other Lists of ggplot2 components
#'   that draw each visual element of the plot. See Details for the
#'   defaults. Use `list()` to leave an element out.
#' @return A ggplot object.
#' @seealso [xmap_bigraph_data()] for the layout on its own.
#' @export
#' @examplesIf rlang::is_installed(c("ggforce", "ggrepel"))
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#'
#' plot_xmap_bigraph(simple_xmap)
#'
#' # reduce crossings, and drop the weight labels
#' plot_xmap_bigraph(simple_xmap, order = "barycentre", .weights = list())
#'
#' # restyle one element, then keep composing with `+`
#' plot_xmap_bigraph(
#'   simple_xmap,
#'   .nodes = list(
#'     ggplot2::geom_text(data = xmap_nodes(), ggplot2::aes(label = .code))
#'   )
#' ) +
#'   ggplot2::labs(title = "simple_links")
plot_xmap_bigraph <- function(
  .xmap,
  order = "appearance",
  .links = list(
    ggforce::geom_diagonal(
      data = xmap_links(),
      ggplot2::aes(
        xend = .data$.xend - 0.08,
        yend = .data$.yend,
        group = .data$.link_id,
        linetype = .data$.weight_type,
        alpha = .data$.weight_by,
        colour = .data$.from
      ),
      linewidth = 0.6,
      n = 100,
      arrow = grid::arrow(length = grid::unit(0.15, "cm"), type = "closed")
    ),
    ggplot2::scale_colour_discrete(aesthetics = c("colour", "fill")),
    ggplot2::scale_linetype_manual(
      values = c(unit = "solid", fractional = "dashed")
    ),
    ggplot2::scale_alpha_continuous(range = c(0.4, 1))
  ),
  .nodes = list(
    ggplot2::geom_label(
      data = xmap_nodes(),
      ggplot2::aes(
        label = .data$.code,
        fontface = ifelse(
          .data$.side == "from" & .data$.n_links > 1,
          "italic",
          "plain"
        )
      ),
      linewidth = 0,
      fill = "grey95"
    )
  ),
  .weights = list(
    ggrepel::geom_label_repel(
      data = xmap_weight_labels(),
      ggplot2::aes(
        x = .data$.xmid,
        y = .data$.ymid,
        label = .data$.weight_by,
        fill = .data$.from
      ),
      size = 3,
      linewidth = 0,
      colour = "white",
      seed = 1,
      direction = "x",
      max.overlaps = Inf,
      min.segment.length = 0
    )
  ),
  .theme = list(
    ggplot2::theme_void(),
    ggplot2::theme(legend.position = "none")
  ),
  .other = list()
) {
  # defaults use Suggests packages: only require them if the default is used
  if (missing(.links)) rlang::check_installed("ggforce", "for the default `.links`.")
  if (missing(.weights)) rlang::check_installed("ggrepel", "for the default `.weights`.")

  layout <- xmap_bigraph_data(.xmap, order = order)

  ggplot2::ggplot(layout, ggplot2::aes(x = .data$.x, y = .data$.y)) +
    .links +
    .nodes +
    .weights +
    ggplot2::scale_y_reverse() +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.15)) +
    .theme +
    .other
}
