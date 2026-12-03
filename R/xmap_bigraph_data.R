#' Compute bigraph layout data for a crossmap
#'
#' Lays out an `xmap_tbl` as a two-column node-link diagram (a bigraph):
#' source codes in a left-hand column, target codes in a right-hand column,
#' and one link per crossmap row. Returns the layout as a single long tibble,
#' without plotting it, so the layout can be inspected, tested, or drawn with
#' your own ggplot2 code. `plot_xmap_bigraph()` calls this function.
#'
#' @details
#' Steps:
#' 1. Classify links with [xmap_link_types()].
#' 2. Order the source and target codes with `order` (see below).
#' 3. Place sources at `.x = 0` and targets at `.x = 1`, at `.y` = their rank
#'    in that order. The shorter column is shifted to centre it against the
#'    longer one.
#' 4. Bind node rows and link rows into one tibble, marked by `.element`.
#'
#' `.y` increases down the order, so draw with `ggplot2::scale_y_reverse()` to
#' put the first code at the top.
#'
#' ## Ordering nodes
#' `order` controls the vertical order of codes in each column, which
#' determines how many links cross. It can be:
#' - a string naming a built-in ordering: `"appearance"` ([order_appearance()]),
#'   `"split_first"` ([order_split_first()]), or `"barycentre"`
#'   ([order_barycentre()]);
#' - a function taking the output of [xmap_link_types()] and returning a list
#'   with elements `from` and `to`, each a vector of every source / target code
#'   exactly once, in display order. Use this to supply your own algorithm, or
#'   a built-in with non-default arguments, e.g.
#'   `\(links) order_barycentre(links, sweeps = 10)`;
#' - such a list directly, to fix the order by hand.
#'
#' ## Selecting rows for layers
#' Use [xmap_nodes()], [xmap_links()] and [xmap_weight_labels()] as a layer's
#' `data` argument to draw only some elements, e.g.
#' `geom_label(data = xmap_nodes(), aes(label = .code))`.
#'
#' @param .xmap An `xmap_tbl`, as created by [as_xmap_tbl()].
#' @param order How to order codes within each column: a built-in name, an
#'   ordering function, or a list of `from` and `to` codes. See Details.
#'
#' @return A tibble with one row per node and one row per link. Columns:
#' - `.element`: `"node"` or `"link"`.
#' - `.x`, `.y`: node position, or link start (at its source).
#'
#' Node rows only (`NA` for links):
#' - `.side`: `"from"` (source column) or `"to"` (target column).
#' - `.code`: the code, as character, so source and target codes share a
#'   column even when their types differ.
#' - `.n_links`: number of links at the node -- out-degree for sources,
#'   in-degree for targets.
#'
#' Link rows only (`NA` for nodes):
#' - `.from`, `.to`, `.weight_by`, `.weight_type`, `.relation`,
#'   `.from_outdegree`, `.to_indegree`: as returned by [xmap_link_types()].
#' - `.xend`, `.yend`: link end (at its target).
#' - `.xmid`, `.ymid`: link midpoint, for placing weight labels.
#' - `.link_id`: the link's row number in `.xmap`, for grouping.
#' @export
#' @examples
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#' xmap_bigraph_data(simple_xmap)
#'
#' # reduce crossings
#' xmap_bigraph_data(simple_xmap, order = "barycentre")
#'
#' # supply your own order
#' xmap_bigraph_data(
#'   simple_xmap,
#'   order = \(links) list(
#'     from = sort(unique(links$.from), decreasing = TRUE),
#'     to = sort(unique(links$.to), decreasing = TRUE)
#'   )
#' )
xmap_bigraph_data <- function(.xmap, order = "appearance") {
  links <- xmap_link_types(.xmap)
  ord <- resolve_xmap_order(order, links)

  n_from <- length(ord$from)
  n_to <- length(ord$to)
  from_y <- seq_len(n_from) + max(0, n_to - n_from) / 2
  to_y <- seq_len(n_to) + max(0, n_from - n_to) / 2

  from_nodes <- tibble::tibble(
    .element = "node",
    .x = 0,
    .y = from_y,
    .side = "from",
    .code = as.character(ord$from),
    .n_links = as.integer(table(factor(links$.from, levels = ord$from)))
  )
  to_nodes <- tibble::tibble(
    .element = "node",
    .x = 1,
    .y = to_y,
    .side = "to",
    .code = as.character(ord$to),
    .n_links = as.integer(table(factor(links$.to, levels = ord$to)))
  )

  link_y <- from_y[vctrs::vec_match(links$.from, ord$from)]
  link_yend <- to_y[vctrs::vec_match(links$.to, ord$to)]
  link_rows <- tibble::tibble(
    .element = "link",
    .x = 0,
    .y = link_y,
    links,
    .xend = 1,
    .yend = link_yend,
    .xmid = 0.5,
    .ymid = (link_y + link_yend) / 2,
    .link_id = seq_len(nrow(links))
  )

  dplyr::bind_rows(from_nodes, to_nodes, link_rows)
}

# ordering ------------------------------------------------------------------

#' Built-in code orderings for crossmap plots
#'
#' Ordering functions for the `order` argument of [xmap_bigraph_data()] and
#' [xmap_matrix_data()] (and so of [plot_xmap_bigraph()] and
#' [plot_xmap_matrix()]). They set the order of source codes (bigraph left
#' column, matrix rows) and target codes (bigraph right column, matrix
#' columns). Each
#' takes the output of [xmap_link_types()] and returns a list with elements
#' `from` and `to`: every source and target code exactly once, in display
#' order (top to bottom). Write your own function with the same contract to
#' use a different algorithm.
#'
#' - `order_appearance()` keeps codes in the order they first appear in the
#'   crossmap. Predictable, but makes no attempt to avoid crossings.
#' - `order_split_first()` puts split sources (more than one outgoing link)
#'   at the top, then the remaining sources, each group in appearance order.
#'   Targets follow the order of the first source that links to them.
#' - `order_barycentre()` reduces bigraph crossings, and pulls matrix links
#'   towards the diagonal, with the barycentre heuristic:
#'   starting from appearance order, it repeatedly sorts targets by the mean
#'   position of their sources, then sources by the mean position of their
#'   targets. Ties keep the previous order. It is fast and needs no graph
#'   packages, but does not guarantee the minimum number of crossings.
#'
#' @param links A tibble of links, as returned by [xmap_link_types()].
#' @param sweeps Number of source-and-target sorting passes. More passes can
#'   reduce crossings further; it stops early once the order stops changing.
#' @return A list with elements `from` and `to`.
#' @name xmap_order
#' @examples
#' links <- demo$simple_links |>
#'   as_xmap_tbl(xcode, alphacode, weight) |>
#'   xmap_link_types()
#' order_appearance(links)
#' order_split_first(links)
#' order_barycentre(links)
NULL

#' @rdname xmap_order
#' @export
order_appearance <- function(links) {
  list(from = vctrs::vec_unique(links$.from), to = vctrs::vec_unique(links$.to))
}

#' @rdname xmap_order
#' @export
order_split_first <- function(links) {
  from <- vctrs::vec_unique(links$.from)
  is_split <- from %in% links$.from[links$.from_outdegree > 1L]
  from <- c(from[is_split], from[!is_split])
  links_sorted <- links[order(vctrs::vec_match(links$.from, from)), ]
  list(from = from, to = vctrs::vec_unique(links_sorted$.to))
}

#' @rdname xmap_order
#' @export
order_barycentre <- function(links, sweeps = 4L) {
  ord <- order_appearance(links)
  for (i in seq_len(sweeps)) {
    prev <- ord
    ord$to <- sort_by_barycentre(ord$to, links$.to, links$.from, ord$from)
    ord$from <- sort_by_barycentre(ord$from, links$.from, links$.to, ord$to)
    if (identical(prev, ord)) break
  }
  ord
}

#' Sort `codes` by the mean position of the codes they link to
#' @noRd
sort_by_barycentre <- function(codes, own, other, other_order) {
  other_pos <- vctrs::vec_match(other, other_order)
  own_idx <- vctrs::vec_match(own, codes)
  bary <- vapply(
    seq_along(codes),
    \(i) mean(other_pos[own_idx == i]),
    numeric(1)
  )
  codes[order(bary, seq_along(codes))]
}

#' Turn the `order` argument into a validated list of `from` / `to` codes
#' @noRd
resolve_xmap_order <- function(order, links, call = rlang::caller_env()) {
  builtins <- list(
    appearance = order_appearance,
    split_first = order_split_first,
    barycentre = order_barycentre
  )

  if (is.character(order)) {
    order <- rlang::arg_match0(
      order,
      names(builtins),
      arg_nm = "order",
      error_call = call
    )
    ord <- builtins[[order]](links)
  } else if (is.function(order)) {
    ord <- order(links)
  } else if (is.list(order)) {
    ord <- order
  } else {
    cli::cli_abort(
      "{.arg order} must be a string, a function, or a list,
       not {.obj_type_friendly {order}}.",
      call = call
    )
  }

  check_order_side(ord, "from", links$.from, call)
  check_order_side(ord, "to", links$.to, call)
  ord
}

#' @noRd
check_order_side <- function(ord, side, codes, call) {
  if (!is.list(ord) || is.null(ord[[side]])) {
    cli::cli_abort(
      "{.arg order} must give a list with elements {.field from} and
       {.field to}.",
      call = call
    )
  }
  given <- ord[[side]]
  expected <- vctrs::vec_unique(codes)
  missing_codes <- setdiff(expected, given)
  extra_codes <- setdiff(given, expected)
  if (
    length(missing_codes) > 0 ||
      length(extra_codes) > 0 ||
      anyDuplicated(given) > 0
  ) {
    cli::cli_abort(
      c(
        "x" = "{.arg order}'s {.field {side}} must list every
               {.field .{side}} code exactly once.",
        "i" = if (length(missing_codes) > 0) {
          "Missing: {.val {missing_codes}}."
        },
        "i" = if (length(extra_codes) > 0) {
          "Not in the crossmap: {.val {extra_codes}}."
        },
        "i" = if (anyDuplicated(given) > 0) {
          "Duplicated: {.val {unique(given[duplicated(given)])}}."
        }
      ),
      call = call
    )
  }
}

# selectors -----------------------------------------------------------------

#' Select plot data rows for a layer
#'
#' Helpers to use as a ggplot2 layer's `data` argument when drawing the
#' output of [xmap_bigraph_data()] or [xmap_matrix_data()], so each layer
#' draws only the elements it is meant to. `xmap_nodes()` applies to
#' bigraph data only; `xmap_links()` and `xmap_weight_labels()` select link
#' rows (bigraph links, or matrix cells that hold a link) in both. Each returns a function, which ggplot2 applies to the plot's
#' data.
#'
#' A layer added without one of these selectors receives every row -- for a
#' bigraph, nodes and links together; for a matrix, empty cells as well as
#' links -- so, for example, a bare `+ geom_text()` would draw over all of
#' them.
#'
#' @param side Which node column(s) to keep: `"from"`, `"to"`, or both.
#' @param weight_type Which links to keep: `"unit"`, `"fractional"`, or both.
#' @return A function that takes a bigraph layout tibble and returns the
#'   matching rows.
#' @name xmap_selectors
#' @examplesIf rlang::is_installed("ggplot2")
#' library(ggplot2)
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#'
#' ggplot(xmap_bigraph_data(simple_xmap), aes(.x, .y)) +
#'   geom_segment(
#'     data = xmap_links(),
#'     aes(xend = .xend, yend = .yend, linetype = .weight_type)
#'   ) +
#'   geom_label(data = xmap_nodes(), aes(label = .code)) +
#'   geom_label(data = xmap_weight_labels(), aes(.xmid, .ymid, label = .weight_by)) +
#'   scale_y_reverse()
NULL

#' @rdname xmap_selectors
#' @export
xmap_nodes <- function(side = c("from", "to")) {
  side <- rlang::arg_match(side, c("from", "to"), multiple = TRUE)
  function(data) data[data$.element == "node" & data$.side %in% side, ]
}

#' @rdname xmap_selectors
#' @export
xmap_links <- function(weight_type = c("unit", "fractional")) {
  weight_type <- rlang::arg_match(
    weight_type,
    c("unit", "fractional"),
    multiple = TRUE
  )
  function(data) {
    data[data$.element == "link" & data$.weight_type %in% weight_type, ]
  }
}

#' @rdname xmap_selectors
#' @export
xmap_weight_labels <- function() {
  xmap_links("fractional")
}

#' @rdname xmap_selectors
#' @details
#' `xmap_problems()` and `xmap_row_sums()` are for the diagnostics plots:
#' `xmap_problems()` keeps rows flagged by a failed check (a non-missing
#' `.problem`), in the output of [xmap_tbl_diagnosis_data()] or
#' [apply_xmap_diagnosis_data()]; `xmap_row_sums()` keeps the row-sum cells
#' of [xmap_tbl_diagnosis_data()].
#' @export
xmap_problems <- function() {
  function(data) data[!is.na(data$.problem), ]
}

#' @rdname xmap_selectors
#' @export
xmap_row_sums <- function() {
  function(data) data[data$.element == "row_sum", ]
}
