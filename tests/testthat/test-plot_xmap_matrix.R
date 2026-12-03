abc_xmap <- as_xmap_tbl(demo$abc_links, lower, upper, share)

# xmap_matrix_data() ---------------------------------------------------------

test_that("xmap_matrix_data() has one row per cell, links marked", {
  out <- xmap_matrix_data(abc_xmap)

  expect_equal(nrow(out), 4 * 5)
  expect_equal(sum(out$.element == "link"), nrow(abc_xmap))
  expect_true(all(is.na(out$.weight_by[out$.element == "empty"])))
  expect_equal(names(out)[1:3], c(".element", ".from", ".to"))
})

test_that("xmap_matrix_data() keeps link weights and types", {
  out <- xmap_matrix_data(abc_xmap)
  links <- xmap_links()(out)

  expect_equal(as.character(links$.from), demo$abc_links$lower)
  expect_equal(as.character(links$.to), demo$abc_links$upper)
  expect_equal(links$.weight_by, demo$abc_links$share)
  expect_equal(links$.relation, xmap_link_types(abc_xmap)$.relation)
})

test_that("xmap_matrix_data() orders factor levels by `order`", {
  out <- xmap_matrix_data(simple_xmap, order = "barycentre")
  ord <- order_barycentre(xmap_link_types(simple_xmap))

  expect_equal(levels(out$.from), ord$from)
  expect_equal(levels(out$.to), ord$to)
})

test_that("xmap_matrix_data() validates order like the bigraph", {
  expect_snapshot(
    xmap_matrix_data(abc_xmap, order = list(from = "a", to = "AA")),
    error = TRUE
  )
})

# plot_xmap_matrix() ---------------------------------------------------------

test_that("plot_xmap_matrix() draws every cell and labels only links", {
  p <- plot_xmap_matrix(simple_xmap)
  built <- ggplot2::ggplot_build(p)

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(built$data[[1]]), 7 * 6)
  expect_equal(nrow(built$data[[2]]), 10)
})

test_that("plot_xmap_matrix() titles axes with the original column names", {
  p <- plot_xmap_matrix(simple_xmap)
  expect_equal(p$labels$x, "alphacode")
  expect_equal(p$labels$y, "xcode")
})

test_that("first source is the top row and first target the left column", {
  built <- ggplot2::ggplot_build(plot_xmap_matrix(simple_xmap))
  y_scale <- built$layout$panel_scales_y[[1]]
  x_scale <- built$layout$panel_scales_x[[1]]

  expect_equal(utils::tail(y_scale$get_limits(), 1), "x1111")
  expect_equal(x_scale$get_limits()[1], "A1")
})

test_that("list arguments can be emptied without breaking the plot", {
  p <- plot_xmap_matrix(simple_xmap, .tiles = list(), .theme = list())
  built <- ggplot2::ggplot_build(p)
  expect_length(built$data, 1)
  expect_equal(nrow(built$data[[1]]), 10)
})

test_that("plot_xmap_matrix() renders as expected", {
  skip_if_not_installed("vdiffr")
  vdiffr::expect_doppelganger(
    "simple-matrix-appearance",
    plot_xmap_matrix(simple_xmap)
  )
  vdiffr::expect_doppelganger(
    "simple-matrix-barycentre",
    plot_xmap_matrix(simple_xmap, order = "barycentre")
  )
})
