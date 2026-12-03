# Invalid links: matrix view ------------------------------------------------

#' Compute diagnostics matrix data for candidate crossmap links
#'
#' Runs [diagnose_as_xmap_tbl()] on a set of candidate links and lays the
#' links out as an incidence matrix (as [xmap_matrix_data()] does for a valid
#' crossmap), with every cell flagged by a failed check, plus a row-sum
#' column. `plot_xmap_tbl_diagnosis()` calls this function.
#'
#' @details
#' Because the links may not form a valid crossmap, this works on the raw
#' links rather than an `xmap_tbl`:
#' - codes are converted to character, and missing codes are shown as
#'   `"(missing)"`;
#' - duplicate `.from`-`.to` pairs share one cell, whose `.weight_by` is the
#'   sum of their weights and whose `.n_links` counts them;
#' - each source gets a `"row_sum"` cell in an extra `"(row sum)"` column,
#'   holding the sum of its weights (`NA` if any weight is missing).
#'
#' Each check that [diagnose_as_xmap_tbl()] reports as failed flags the
#' cells it applies to, via `.problem`: duplicate pairs, missing codes,
#' missing weights and non-positive weights flag link cells; sources whose
#' weights don't sum to one flag their row-sum cell. If a cell fails more
#' than one check, `.problem` names the first, in the order the diagnosis
#' reports them.
#'
#' @inheritParams diagnose_as_xmap_tbl
#' @inheritParams xmap_bigraph_data
#' @param x A data frame of candidate links.
#' @param from,to,weight_by The columns in `x` holding each link's source,
#'   target and weight (tidyselect; one column each).
#' @return A tibble with one row per cell, and columns:
#' - `.element`: `"link"`, `"empty"` or `"row_sum"`.
#' - `.from`, `.to`: factors; `.to` has an extra last level, `"(row sum)"`.
#' - `.weight_by`: the link weight (summed over duplicates), or the row sum.
#' - `.n_links`: number of candidate links in the cell.
#' - `.weight_type`, `.from_outdegree`, `.to_indegree`: as for
#'   [xmap_link_types()], counting distinct pairs.
#' - `.problem`: the failed check flagging this cell, or `NA`.
#' The diagnosis itself is attached as the `"diagnosis"` attribute.
#' @export
#' @examples
#' bad_links <- tibble::tibble(
#'   from = c("a", "a", "b", "c", "c", NA),
#'   to = c("X", "Y", "Y", "Z", "Z", "X"),
#'   w = c(0.5, 0.4, 1, 0.5, 0.5, 1)
#' )
#' xmap_tbl_diagnosis_data(bad_links, from, to, w)
xmap_tbl_diagnosis_data <- function(
  x,
  from,
  to,
  weight_by,
  ...,
  tol = .Machine$double.eps^0.5,
  order = "appearance"
) {
  diagnosis <- diagnose_as_xmap_tbl(
    x,
    {{ from }},
    {{ to }},
    {{ weight_by }},
    tol = tol
  )

  rows <- tibble::tibble(
    .from = as_diagnosis_code(x[[tidyselect::eval_select(enquo(from), x)[[1]]]]),
    .to = as_diagnosis_code(x[[tidyselect::eval_select(enquo(to), x)[[1]]]]),
    .weight_by = x[[tidyselect::eval_select(enquo(weight_by), x)[[1]]]]
  )

  cells <- rows |>
    dplyr::summarise(
      .weight_by = sum(.data$.weight_by),
      .n_links = dplyr::n(),
      .by = c(".from", ".to")
    ) |>
    dplyr::mutate(.from_outdegree = dplyr::n(), .by = ".from") |>
    dplyr::mutate(.to_indegree = dplyr::n(), .by = ".to") |>
    dplyr::mutate(
      .weight_type = ifelse(.data$.from_outdegree == 1L, "unit", "fractional")
    )
  ord <- resolve_xmap_order(order, cells)

  ## flag cells by the diagnosis's failed checks, first failure wins
  cell_key <- function(f, t) paste(f, t, sep = "\r")
  problem_keys <- diagnosis_cell_keys(diagnosis, cell_key)
  problem_labels <- vapply(
    diagnosis$labels,
    \(l) gsub("`", "", l[["fail"]]),
    character(1)
  )
  first_problem <- function(keys) {
    out <- rep(NA_character_, length(keys))
    for (check in rev(names(problem_keys))) {
      out[keys %in% problem_keys[[check]]] <- problem_labels[[check]]
    }
    out
  }

  grid <- tidyr::expand_grid(.from = ord$from, .to = ord$to) |>
    dplyr::left_join(cells, by = c(".from", ".to"))
  grid$.element <- ifelse(is.na(grid$.n_links), "empty", "link")
  grid$.n_links[is.na(grid$.n_links)] <- 0L
  grid$.problem <- first_problem(cell_key(grid$.from, grid$.to))

  row_sums <- rows |>
    dplyr::summarise(.weight_by = sum(.data$.weight_by), .by = ".from") |>
    dplyr::mutate(
      .element = "row_sum",
      .to = "(row sum)",
      .n_links = 0L,
      .problem = first_problem(cell_key(.data$.from, "(row sum)"))
    )

  out <- dplyr::bind_rows(grid, row_sums)
  out$.from <- factor(out$.from, levels = ord$from)
  out$.to <- factor(out$.to, levels = c(ord$to, "(row sum)"))
  out <- dplyr::relocate(
    out,
    ".element", ".from", ".to", ".weight_by", ".n_links"
  )
  attr(out, "diagnosis") <- diagnosis
  out
}

#' Plot the problems in candidate crossmap links
#'
#' Diagnoses whether a set of candidate links forms a valid crossmap, as
#' [diagnose_as_xmap_tbl()] does, and draws the links as an incidence
#' matrix with every problem outlined: duplicate pairs, missing codes,
#' missing or non-positive weights, and sources whose weights don't sum to
#' one (shown in a row-sum column). It does this by:
#' - computing the cells and their problems with [xmap_tbl_diagnosis_data()],
#'   and
#' - returning a ggplot built as described in Details.
#'
#' @details
#' ## Fixed components
#' - `ggplot(data = xmap_tbl_diagnosis_data(...), aes(x = .to, y = .from))`.
#' - `scale_y_discrete(limits = rev)`, `scale_x_discrete(position = "top")`
#'   and `coord_fixed()`, as in [plot_xmap_matrix()].
#' - `labs()` setting the axis titles to the `from` and `to` column names,
#'   and a title stating whether the links are valid and how many checks
#'   failed. Override them with `+ labs()`.
#'
#' ## Customisable components
#' `.tiles`: one tile per cell, shaded by kind of cell.
#' ```
#' list(
#'   geom_tile(aes(fill = .element), colour = "grey70", linewidth = 0.3),
#'   scale_fill_manual(
#'     values = c(link = "grey85", empty = "white", row_sum = "grey97"),
#'     guide = "none"
#'   )
#' )
#' ```
#'
#' `.weights`: each link's weight, with the number of links where a pair
#' is duplicated.
#' ```
#' list(geom_text(
#'   data = xmap_links(),
#'   aes(label = paste0(.weight_by, ifelse(.n_links > 1, paste0(" (x", .n_links, ")"), ""))),
#'   size = 3
#' ))
#' ```
#'
#' `.row_sums`: each source's weight total.
#' ```
#' list(geom_text(
#'   data = xmap_row_sums(),
#'   aes(label = paste0(round(.weight_by, 3))),
#'   size = 3, fontface = "bold"
#' ))
#' ```
#'
#' `.problems`: an outline on each cell that fails a check, coloured by the
#' check.
#' ```
#' list(
#'   geom_tile(data = xmap_problems(), aes(colour = .problem),
#'             fill = NA, linewidth = 1.2),
#'   scale_colour_brewer(palette = "Set1", name = NULL),
#'   guides(colour = guide_legend(ncol = 1))
#' )
#' ```
#'
#' `.theme`: as for [plot_xmap_matrix()], plus
#' `theme(plot.title.position = "plot")` so the title isn't clipped by the
#' narrow, square-celled panel.
#'
#' `.other`: `list()`. Components here are added last, after `.theme`.
#'
#' Replace, remove (`list()`) or add components as described for
#' [plot_xmap_matrix()].
#'
#' @inheritParams xmap_tbl_diagnosis_data
#' @param .tiles,.weights,.row_sums,.problems,.theme,.other Lists of ggplot2
#'   components that draw each visual element of the plot. See Details for
#'   the defaults. Use `list()` to leave an element out.
#' @return A ggplot object.
#' @seealso [diagnose_as_xmap_tbl()] for the same checks as a printed report.
#' @export
#' @examples
#' bad_links <- tibble::tibble(
#'   from = c("a", "a", "b", "c", "c", NA),
#'   to = c("X", "Y", "Y", "Z", "Z", "X"),
#'   w = c(0.5, 0.4, 1, 0.5, 0.5, 1)
#' )
#' plot_xmap_tbl_diagnosis(bad_links, from, to, w)
plot_xmap_tbl_diagnosis <- function(
  x,
  from,
  to,
  weight_by,
  ...,
  tol = .Machine$double.eps^0.5,
  order = "appearance",
  .tiles = list(
    ggplot2::geom_tile(
      ggplot2::aes(fill = .data$.element),
      colour = "grey70",
      linewidth = 0.3
    ),
    ggplot2::scale_fill_manual(
      values = c(link = "grey85", empty = "white", row_sum = "grey97"),
      guide = "none"
    )
  ),
  .weights = list(
    ggplot2::geom_text(
      data = xmap_links(),
      ggplot2::aes(
        label = paste0(
          .data$.weight_by,
          ifelse(.data$.n_links > 1, paste0(" (x", .data$.n_links, ")"), "")
        )
      ),
      size = 3
    )
  ),
  .row_sums = list(
    ggplot2::geom_text(
      data = xmap_row_sums(),
      ggplot2::aes(label = paste0(round(.data$.weight_by, 3))),
      size = 3,
      fontface = "bold"
    )
  ),
  .problems = list(
    ggplot2::geom_tile(
      data = xmap_problems(),
      ggplot2::aes(colour = .data$.problem),
      fill = NA,
      linewidth = 1.2
    ),
    ggplot2::scale_colour_brewer(palette = "Set1", name = NULL),
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 1))
  ),
  .theme = list(
    ggplot2::theme_minimal(),
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x.top = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5),
      legend.position = "bottom",
      plot.title.position = "plot"
    )
  ),
  .other = list()
) {
  cells <- xmap_tbl_diagnosis_data(
    x,
    {{ from }},
    {{ to }},
    {{ weight_by }},
    tol = tol,
    order = order
  )
  diagnosis <- attr(cells, "diagnosis")

  ggplot2::ggplot(cells, ggplot2::aes(x = .data$.to, y = .data$.from)) +
    .tiles +
    .weights +
    .row_sums +
    .problems +
    ggplot2::scale_y_discrete(limits = rev) +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::coord_fixed() +
    ggplot2::labs(
      x = names(tidyselect::eval_select(enquo(to), x)),
      y = names(tidyselect::eval_select(enquo(from), x)),
      title = diagnosis_title(diagnosis, "Links form a valid crossmap", "Links do not form a valid crossmap")
    ) +
    .theme +
    .other
}

# Data that doesn't fit a crossmap: bigraph view -----------------------------

#' Compute diagnostics bigraph data for applying a crossmap to data
#'
#' Runs [diagnose_apply_xmap()] and adds its findings to the bigraph layout
#' of `.xmap` from [xmap_bigraph_data()]. `plot_apply_xmap_diagnosis()` calls
#' this function.
#'
#' @details
#' - Keys in `.data` that `.xmap` doesn't cover are added as extra source
#'   nodes below the crossmap's own, with no links, and `.problem` set to
#'   `"not in crossmap"`.
#' - Source nodes whose key has a missing value in `.data` get `.problem`
#'   `"missing value"`. A key with both problems is flagged as not in the
#'   crossmap.
#'
#' Keys are compared as character, so the diagnosis is drawn for a single
#' key column.
#'
#' @inheritParams diagnose_apply_xmap
#' @inheritParams xmap_bigraph_data
#' @param .data The data to check against `.xmap`.
#' @param .xmap An `xmap_tbl`.
#' @return The output of [xmap_bigraph_data()], with any extra source nodes
#'   and a `.problem` column (`NA` where nothing failed). The diagnosis
#'   itself is attached as the `"diagnosis"` attribute.
#' @export
#' @examples
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#' stats <- rbind(demo$simple_stats, data.frame(xcode = "x9999", count = 5))
#' stats$count[2] <- NA
#' apply_xmap_diagnosis_data(stats, simple_xmap, values_from = count)
apply_xmap_diagnosis_data <- function(
  .data,
  .xmap,
  values_from,
  keys_from = names(.xmap$.from),
  ...,
  order = "appearance"
) {
  diagnosis <- if (missing(keys_from)) {
    diagnose_apply_xmap(.data, .xmap, values_from = {{ values_from }})
  } else {
    diagnose_apply_xmap(
      .data,
      .xmap,
      values_from = {{ values_from }},
      keys_from = {{ keys_from }}
    )
  }
  layout <- xmap_bigraph_data(.xmap, order = order)
  layout$.problem <- NA_character_

  key_codes <- function(check) {
    detail <- diagnosis$details[[check]]
    if (is.null(detail)) character() else unique(as.character(detail$.key[[1]]))
  }
  not_covered <- key_codes("not_covered")
  missing_values <- key_codes("missing_values")

  is_from_node <- layout$.element == "node" & layout$.side == "from"
  flag_missing <- is_from_node & layout$.code %in% missing_values
  layout$.problem[flag_missing] <- "missing value"

  if (length(not_covered) > 0) {
    from_y <- layout$.y[is_from_node]
    extra <- tibble::tibble(
      .element = "node",
      .x = 0,
      .y = max(from_y) + seq_along(not_covered),
      .side = "from",
      .code = not_covered,
      .n_links = 0L,
      .problem = "not in crossmap"
    )
    layout <- dplyr::bind_rows(layout, extra)
  }

  attr(layout, "diagnosis") <- diagnosis
  layout
}

#' Plot the problems in applying a crossmap to data
#'
#' Diagnoses whether `.data` can be transformed by `.xmap`, as
#' [diagnose_apply_xmap()] does, and draws the crossmap as a bigraph with
#' the problems marked on its source side: keys in `.data` the crossmap
#' doesn't cover (whose values would be lost), and keys with missing
#' values. It does this by:
#' - computing the layout and problems with [apply_xmap_diagnosis_data()],
#'   and
#' - drawing it with [plot_xmap_bigraph()], plus the `.problems` layer and a
#'   title.
#'
#' @details
#' All of [plot_xmap_bigraph()]'s fixed and customisable components apply;
#' pass its list arguments (`.links`, `.nodes`, `.weights`, `.theme`,
#' `.other`) through `...`. Uncovered keys are drawn as extra source nodes
#' with no links.
#'
#' `.problems`: a red label over each flagged source node, naming the
#' problem.
#' ```
#' list(geom_label(
#'   data = xmap_problems(),
#'   aes(label = paste0(.code, "\n", .problem)),
#'   colour = "firebrick", fill = "white", size = 3, lineheight = 0.9
#' ))
#' ```
#' It is added after the bigraph's own components, so it draws over the
#' plain node labels. Use `list()` to leave it out.
#'
#' @inheritParams apply_xmap_diagnosis_data
#' @param ... List arguments passed on to [plot_xmap_bigraph()].
#' @param .problems A list of ggplot2 components marking the problems. See
#'   Details for the default.
#' @return A ggplot object.
#' @seealso [diagnose_apply_xmap()] for the same checks as a printed report.
#' @export
#' @examplesIf rlang::is_installed(c("ggforce", "ggrepel"))
#' simple_xmap <- as_xmap_tbl(demo$simple_links, xcode, alphacode, weight)
#' stats <- rbind(demo$simple_stats, data.frame(xcode = "x9999", count = 5))
#' stats$count[2] <- NA
#' plot_apply_xmap_diagnosis(stats, simple_xmap, values_from = count)
plot_apply_xmap_diagnosis <- function(
  .data,
  .xmap,
  values_from,
  keys_from = names(.xmap$.from),
  ...,
  order = "appearance",
  .problems = list(
    ggplot2::geom_label(
      data = xmap_problems(),
      ggplot2::aes(label = paste0(.data$.code, "\n", .data$.problem)),
      colour = "firebrick",
      fill = "white",
      size = 3,
      lineheight = 0.9
    )
  )
) {
  layout <- if (missing(keys_from)) {
    apply_xmap_diagnosis_data(.data, .xmap, values_from = {{ values_from }}, order = order)
  } else {
    apply_xmap_diagnosis_data(
      .data,
      .xmap,
      values_from = {{ values_from }},
      keys_from = {{ keys_from }},
      order = order
    )
  }
  diagnosis <- attr(layout, "diagnosis")

  plot_xmap_bigraph(.xmap, order = order, ...) +
    layout +
    .problems +
    ggplot2::labs(
      title = diagnosis_title(
        diagnosis,
        "Data can be transformed by the crossmap",
        "Data cannot be transformed by the crossmap"
      )
    )
}

# internal helpers -----------------------------------------------------------

#' @noRd
as_diagnosis_code <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "(missing)"
  x
}

#' For each failed check of a `diagnose_as_xmap_tbl()` result, the keys of
#' the cells it flags (row-sum cells for `bad_froms`)
#' @noRd
diagnosis_cell_keys <- function(diagnosis, cell_key) {
  keys <- lapply(names(diagnosis$details), function(check) {
    detail <- diagnosis$details[[check]]
    if (is.null(detail)) {
      return(character())
    }
    from <- as_diagnosis_code(detail$.from[[1]])
    if (check == "bad_froms") {
      return(cell_key(from, "(row sum)"))
    }
    cell_key(from, as_diagnosis_code(detail$.to[[1]]))
  })
  names(keys) <- names(diagnosis$details)
  keys
}

#' @noRd
diagnosis_title <- function(diagnosis, valid, invalid) {
  if (diagnosis$valid) {
    return(valid)
  }
  n_failed <- sum(!vapply(diagnosis$details, is.null, logical(1)))
  paste0(invalid, ": ", n_failed, " check", if (n_failed > 1) "s", " failed")
}
