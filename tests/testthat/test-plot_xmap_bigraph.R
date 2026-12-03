skip_if_not_installed("ggforce")
skip_if_not_installed("ggrepel")

layer_rows <- function(p) {
  vapply(ggplot2::ggplot_build(p)$data, nrow, integer(1))
}

test_that("plot_xmap_bigraph() returns a ggplot drawing each element once", {
  p <- plot_xmap_bigraph(simple_xmap)

  expect_s3_class(p, "ggplot")
  # geom_diagonal draws n = 100 points per link; labels one row per node / split
  rows <- layer_rows(p)
  expect_equal(rows[[1]], 10 * 100)
  expect_equal(rows[[2]], 13)
  expect_equal(rows[[3]], 6)
})

test_that("list arguments can be emptied without breaking the plot", {
  p <- plot_xmap_bigraph(
    simple_xmap,
    .links = list(), .weights = list(), .theme = list()
  )
  expect_equal(layer_rows(p), 13L)
})

test_that("order is passed through to the layout", {
  p <- plot_xmap_bigraph(simple_xmap, order = "barycentre")
  expect_equal(p$data, xmap_bigraph_data(simple_xmap, order = "barycentre"))
})

test_that("split sources are italic, everything else plain", {
  nodes <- ggplot2::ggplot_build(plot_xmap_bigraph(simple_xmap))$data[[2]]
  italic <- nodes$label[nodes$fontface == "italic"]
  expect_setequal(italic, c("x2222", "x5555", "x6666"))
})

test_that("weight labels share their source's arrow colour", {
  built <- ggplot2::ggplot_build(plot_xmap_bigraph(simple_xmap))
  links <- unique(built$data[[1]][c("group", "colour")])
  layout <- xmap_bigraph_data(simple_xmap)
  link_rows <- xmap_links()(layout)
  link_colour <- setNames(links$colour, link_rows$.from[links$group])
  labels <- built$data[[3]]
  label_from <- xmap_weight_labels()(layout)$.from

  expect_equal(labels$fill, unname(link_colour[label_from]))
})

test_that("fixed y scale keeps the first code on top", {
  p <- plot_xmap_bigraph(simple_xmap, .links = list(), .weights = list())
  built <- ggplot2::ggplot_build(p)
  nodes <- built$data[[1]]
  top <- nodes$label[nodes$x == 0][which.max(nodes$y[nodes$x == 0])]
  expect_equal(top, "x1111")
})

test_that("plot_xmap_bigraph() renders as expected", {
  skip_if_not_installed("vdiffr")
  vdiffr::expect_doppelganger(
    "simple-bigraph-appearance",
    plot_xmap_bigraph(simple_xmap)
  )
  vdiffr::expect_doppelganger(
    "simple-bigraph-barycentre",
    plot_xmap_bigraph(simple_xmap, order = "barycentre")
  )
})
