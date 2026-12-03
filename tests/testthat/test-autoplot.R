test_that("autoplot() draws a bigraph by default", {
  skip_if_not_installed("ggforce")
  skip_if_not_installed("ggrepel")
  expect_equal(
    ggplot2::ggplot_build(autoplot(simple_xmap))$data,
    ggplot2::ggplot_build(plot_xmap_bigraph(simple_xmap))$data
  )
})

test_that("autoplot(type = 'matrix') draws the incidence matrix", {
  p <- autoplot(simple_xmap, type = "matrix")
  expect_equal(p$data, xmap_matrix_data(simple_xmap))
})

test_that("autoplot() passes other arguments on", {
  p <- autoplot(simple_xmap, type = "matrix", order = "barycentre", .weights = list())
  expect_equal(p$data, xmap_matrix_data(simple_xmap, order = "barycentre"))
  expect_length(ggplot2::ggplot_build(p)$data, 1)
})

test_that("autoplot() rejects unknown types", {
  expect_snapshot(autoplot(simple_xmap, type = "sankey"), error = TRUE)
})

test_that("autoplot is available without attaching ggplot2", {
  expect_true("autoplot" %in% getNamespaceExports("xmap"))
})
