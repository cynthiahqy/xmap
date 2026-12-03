abc_xmap <- as_xmap_tbl(demo$abc_links, lower, upper, share)

test_that("xmap_bigraph_data() returns one row per node and per link", {
  out <- xmap_bigraph_data(simple_xmap)
  nodes <- out[out$.element == "node", ]
  links <- out[out$.element == "link", ]

  expect_equal(nrow(links), nrow(simple_xmap))
  expect_equal(nodes$.code[nodes$.side == "from"], unique(demo$simple_links$xcode))
  expect_equal(nodes$.code[nodes$.side == "to"], unique(demo$simple_links$alphacode))
  expect_equal(links$.link_id, seq_len(nrow(simple_xmap)))
  expect_equal(links$.from, demo$simple_links$xcode)
})

test_that("xmap_bigraph_data() places and centres the two columns", {
  # simple_links: 7 sources, 6 targets -> targets shifted down by half a row
  out <- xmap_bigraph_data(simple_xmap)
  nodes <- out[out$.element == "node", ]

  expect_equal(unique(nodes$.x[nodes$.side == "from"]), 0)
  expect_equal(unique(nodes$.x[nodes$.side == "to"]), 1)
  expect_equal(nodes$.y[nodes$.side == "from"], 1:7)
  expect_equal(nodes$.y[nodes$.side == "to"], 1:6 + 0.5)
})

test_that("link coordinates match their nodes", {
  out <- xmap_bigraph_data(simple_xmap, order = "barycentre")
  nodes <- out[out$.element == "node", ]
  links <- out[out$.element == "link", ]
  from_y <- setNames(nodes$.y[nodes$.side == "from"], nodes$.code[nodes$.side == "from"])
  to_y <- setNames(nodes$.y[nodes$.side == "to"], nodes$.code[nodes$.side == "to"])

  expect_equal(links$.y, unname(from_y[links$.from]))
  expect_equal(links$.yend, unname(to_y[links$.to]))
  expect_equal(links$.ymid, (links$.y + links$.yend) / 2)
})

test_that(".n_links counts out-degree for sources and in-degree for targets", {
  out <- xmap_bigraph_data(abc_xmap)
  nodes <- out[out$.element == "node", ]

  expect_equal(nodes$.n_links[nodes$.side == "from"], c(1L, 1L, 1L, 3L))
  expect_equal(nodes$.n_links[nodes$.side == "to"], c(1L, 2L, 1L, 1L, 1L))
})

test_that("built-in orders return every code exactly once", {
  links <- xmap_link_types(simple_xmap)
  for (f in list(order_appearance, order_split_first, order_barycentre)) {
    ord <- f(links)
    expect_setequal(ord$from, unique(links$.from))
    expect_setequal(ord$to, unique(links$.to))
    expect_false(anyDuplicated(ord$from) > 0)
    expect_false(anyDuplicated(ord$to) > 0)
  }
})

test_that("order_split_first() puts split sources on top", {
  ord <- order_split_first(xmap_link_types(simple_xmap))
  expect_equal(ord$from[1:3], c("x2222", "x5555", "x6666"))
})

count_crossings <- function(layout) {
  l <- layout[layout$.element == "link", ]
  pairs <- utils::combn(nrow(l), 2)
  sum((l$.y[pairs[1, ]] - l$.y[pairs[2, ]]) *
    (l$.yend[pairs[1, ]] - l$.yend[pairs[2, ]]) < 0)
}

test_that("order_barycentre() removes crossings that appearance order has", {
  # c -> X crosses b -> Y in appearance order; barycentre moves c above b
  crossed <- as_xmap_tbl(
    tibble::tibble(
      from = c("a", "b", "c"),
      to = c("X", "Y", "X"),
      w = 1
    ),
    from, to, w
  )
  expect_gt(count_crossings(xmap_bigraph_data(crossed)), 0)
  expect_equal(count_crossings(xmap_bigraph_data(crossed, "barycentre")), 0)
})

test_that("order accepts a function or an explicit list", {
  rev_order <- \(links) lapply(order_appearance(links), rev)
  by_fun <- xmap_bigraph_data(abc_xmap, order = rev_order)
  by_list <- xmap_bigraph_data(abc_xmap, order = rev_order(xmap_link_types(abc_xmap)))

  expect_equal(by_fun, by_list)
  expect_equal(by_fun$.code[by_fun$.side %in% "from"], c("d", "c", "b", "a"))
})

test_that("invalid orders give informative errors", {
  expect_snapshot(error = TRUE, {
    xmap_bigraph_data(abc_xmap, order = "random")
    xmap_bigraph_data(abc_xmap, order = 1)
    xmap_bigraph_data(abc_xmap, order = list(from = c("a", "b")))
    xmap_bigraph_data(
      abc_xmap,
      order = list(from = c("a", "b", "c", "zz"), to = c("AA", "BB", "CC", "DD", "EE"))
    )
  })
})

test_that("selectors return functions that filter the layout", {
  out <- xmap_bigraph_data(simple_xmap)

  expect_true(all(xmap_nodes()(out)$.element == "node"))
  expect_equal(nrow(xmap_nodes("from")(out)), 7)
  expect_equal(nrow(xmap_nodes("to")(out)), 6)
  expect_equal(nrow(xmap_links()(out)), 10)
  expect_equal(nrow(xmap_links("unit")(out)), 4)
  expect_equal(xmap_weight_labels()(out), xmap_links("fractional")(out))
  expect_error(xmap_nodes("middle"))
})

test_that("selectors work as ggplot2 layer data", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::ggplot(xmap_bigraph_data(simple_xmap), ggplot2::aes(.data$.x, .data$.y)) +
    ggplot2::geom_point(data = xmap_nodes("from"))
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$data[[1]]), 7)
})
