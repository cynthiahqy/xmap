#' Classify the links of a crossmap
#'
#' Flattens an `xmap_tbl` into one row per link and annotates each link with
#' how it moves mass: whether its weight is a unit or fractional share, how
#' many links leave its source and enter its target, and the resulting
#' relation type. This is the shared data-preparation step behind the
#' `plot_xmap_*()` helpers, but is useful on its own for summarising or
#' filtering a crossmap without plotting it.
#'
#' @details
#' Because weights are positive and each `.from`'s outgoing weights sum to
#' one, a link has a unit weight exactly when its source has a single
#' outgoing link. `.weight_type` is therefore derived from
#' `.from_outdegree` rather than by comparing weights to 1, so it is not
#' affected by floating point tolerance.
#'
#' `.relation` combines the two degrees:
#'
#' | `.from_outdegree` | `.to_indegree` | `.relation`     | what the link does |
#' |---|---|---|---|
#' | 1  | 1  | `"one-to-one"`   | recodes a source to a target |
#' | >1 | 1  | `"one-to-many"`  | carries part of a split source |
#' | 1  | >1 | `"many-to-one"`  | aggregates a whole source into a shared target |
#' | >1 | >1 | `"many-to-many"` | carries part of a split source into a shared target |
#'
#' @param .xmap An `xmap_tbl`, as created by [as_xmap_tbl()].
#'
#' @return A tibble with one row per link, in the same order as `.xmap`,
#' and columns:
#' - `.from`, `.to`, `.weight_by`: the link's source, target and weight,
#'   flattened out of `.xmap`'s packed columns under these standard names
#'   (the original column names are not kept).
#' - `.weight_type`: `"unit"` or `"fractional"`.
#' - `.from_outdegree`: number of links leaving the link's `.from`.
#' - `.to_indegree`: number of links entering the link's `.to`.
#' - `.relation`: one of `"one-to-one"`, `"one-to-many"`, `"many-to-one"`,
#'   `"many-to-many"`; see Details.
#' @export
#' @examples
#' demo$abc_links |>
#'   as_xmap_tbl(from = lower, to = upper, weight_by = share) |>
#'   xmap_link_types()
xmap_link_types <- function(.xmap) {
  if (!inherits(.xmap, "xmap_tbl")) {
    cli::cli_abort(
      c(
        "x" = "{.arg .xmap} must be an {.cls xmap_tbl}, not {.obj_type_friendly {(.xmap)}}.",
        "i" = "Use {.fn as_xmap_tbl} to create one."
      )
    )
  }

  links <- tibble::tibble(
    .from = .xmap$.from[[1]],
    .to = .xmap$.to[[1]],
    .weight_by = .xmap$.weight_by[[1]]
  )

  links |>
    dplyr::mutate(.from_outdegree = dplyr::n(), .by = ".from") |>
    dplyr::mutate(.to_indegree = dplyr::n(), .by = ".to") |>
    dplyr::mutate(
      .weight_type = dplyr::if_else(
        .data$.from_outdegree == 1L,
        "unit",
        "fractional"
      ),
      .relation = dplyr::case_when(
        .data$.from_outdegree == 1L & .data$.to_indegree == 1L ~ "one-to-one",
        .data$.from_outdegree > 1L & .data$.to_indegree == 1L ~ "one-to-many",
        .data$.from_outdegree == 1L & .data$.to_indegree > 1L ~ "many-to-one",
        .default = "many-to-many"
      ),
      .after = ".weight_by"
    )
}
