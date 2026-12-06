bad_links <- tibble::tibble(
  from = c("a", "a", "b", "c", "c", NA),
  to = c("X", "Y", "Y", "Z", "Z", "X"),
  w = c(0.5, 0.4, 1, 0.5, 0.5, 1)
)

bad_stats <- rbind(demo$simple_stats, data.frame(xcode = "x9999", count = 5))
bad_stats$count[2] <- NA

# xmap_tbl_diagnosis_data() --------------------------------------------------

test_that("xmap_tbl_diagnosis_data() lays out cells plus a row-sum column", {
  out <- xmap_tbl_diagnosis_data(bad_links, from, to, w)

  expect_equal(levels(out$.from), c("a", "b", "c", "(missing)"))
  expect_equal(levels(out$.to), c("X", "Y", "Z", "(row sum)"))
  expect_equal(sum(out$.element == "row_sum"), 4)
  expect_equal(nrow(out), 4 * 3 + 4)
  expect_s3_class(attr(out, "diagnosis"), "xmap_diagnosis_tbl")
})

test_that("duplicate pairs share a cell with summed weight and a count", {
  out <- xmap_tbl_diagnosis_data(bad_links, from, to, w)
  cz <- out[out$.from == "c" & out$.to == "Z", ]

  expect_equal(cz$.weight_by, 1)
  expect_equal(cz$.n_links, 2L)
})

test_that("problems flag exactly the cells the diagnosis reports", {
  out <- xmap_tbl_diagnosis_data(bad_links, from, to, w)
  flagged <- out[!is.na(out$.problem), ]
  key <- paste(flagged$.from, flagged$.to)

  expect_setequal(key, c("c Z", "(missing) X", "a (row sum)"))
  expect_equal(
    flagged$.problem[key == "c Z"],
    "Duplicate .from-.to pairs"
  )
  expect_match(flagged$.problem[key == "a (row sum)"], "not near enough to one")
})

test_that("valid links have no problems", {
  out <- xmap_tbl_diagnosis_data(demo$abc_links, lower, upper, share)
  expect_true(all(is.na(out$.problem)))
  expect_true(attr(out, "diagnosis")$valid)
})

test_that("missing and non-positive weights flag their cells", {
  links <- tibble::tibble(f = c("a", "a", "b"), t = c("X", "Y", "Y"), w = c(NA, 1, -1))
  out <- xmap_tbl_diagnosis_data(links, f, t, w)
  flagged <- out[!is.na(out$.problem), ]

  expect_equal(flagged$.problem[flagged$.from == "a" & flagged$.to == "X"], "Missing values in .weight_by")
  expect_equal(
    flagged$.problem[flagged$.from == "b" & flagged$.to == "Y"],
    ".weight_by values that are zero or negative"
  )
})

# plot_xmap_tbl_diagnosis() --------------------------------------------------

test_that("plot_xmap_tbl_diagnosis() draws cells, labels and outlines", {
  p <- plot_xmap_tbl_diagnosis(bad_links, from, to, w)
  built <- ggplot2::ggplot_build(p)
  rows <- vapply(built$data, nrow, integer(1))

  expect_equal(rows, c(16L, 5L, 4L, 3L))
  expect_equal(p$labels$title, "Links do not form a valid crossmap: 3 checks failed")
  expect_equal(p$labels$x, "to")
})

test_that("plot_xmap_tbl_diagnosis() titles valid links as valid", {
  p <- plot_xmap_tbl_diagnosis(demo$abc_links, lower, upper, share)
  expect_equal(p$labels$title, "Links form a valid crossmap")
})

test_that("plot_xmap_tbl_diagnosis() renders as expected", {
  skip_if_not_installed("vdiffr")
  vdiffr::expect_doppelganger(
    "bad-links-diagnosis",
    plot_xmap_tbl_diagnosis(bad_links, from, to, w)
  )
})

# apply_xmap_diagnosis_data() ------------------------------------------------

test_that("uncovered keys become extra unlinked source nodes", {
  out <- apply_xmap_diagnosis_data(bad_stats, simple_xmap, values_from = count)
  extra <- out[out$.code %in% "x9999", ]

  expect_equal(nrow(extra), 1)
  expect_equal(extra$.problem, "not in crossmap")
  expect_equal(extra$.n_links, 0L)
  expect_equal(extra$.y, 8)
  expect_s3_class(attr(out, "diagnosis"), "xmap_diagnosis_apply")
})

test_that("keys with missing values are flagged on their source node", {
  out <- apply_xmap_diagnosis_data(bad_stats, simple_xmap, values_from = count)
  flagged <- out[!is.na(out$.problem), ]
  expect_setequal(flagged$.code, c("x2222", "x9999"))
  expect_equal(flagged$.problem[flagged$.code == "x2222"], "missing value")
})

test_that("conformable data has no problems and keeps the plain layout", {
  out <- apply_xmap_diagnosis_data(demo$simple_stats, simple_xmap, values_from = count)
  expect_true(all(is.na(out$.problem)))
  expect_equal(out[names(out) != ".problem"], xmap_bigraph_data(simple_xmap), ignore_attr = TRUE)
})

test_that("keys_from is passed through", {
  # diagnose_apply_xmap() currently matches keys by column name as well as
  # value, so keys_from must share .xmap$.from's name
  out <- apply_xmap_diagnosis_data(bad_stats, simple_xmap, values_from = count, keys_from = xcode)
  expect_setequal(out$.code[!is.na(out$.problem)], c("x2222", "x9999"))
})

# plot_apply_xmap_diagnosis() ------------------------------------------------

test_that("plot_apply_xmap_diagnosis() adds a problems layer over the bigraph", {
  skip_if_not_installed("ggforce")
  skip_if_not_installed("ggrepel")
  p <- plot_apply_xmap_diagnosis(bad_stats, simple_xmap, values_from = count)
  built <- ggplot2::ggplot_build(p)

  expect_length(built$data, 4)
  expect_equal(nrow(built$data[[2]]), 14) # 7 + 6 crossmap nodes + x9999
  expect_equal(nrow(built$data[[4]]), 2)
  expect_equal(p$labels$title, "Data cannot be transformed by the crossmap: 2 checks failed")
})

test_that("bigraph list arguments pass through `...`", {
  skip_if_not_installed("ggforce")
  p <- plot_apply_xmap_diagnosis(
    bad_stats, simple_xmap,
    values_from = count,
    .weights = list(), .links = list()
  )
  expect_length(ggplot2::ggplot_build(p)$data, 2)
})

test_that("plot_apply_xmap_diagnosis() renders as expected", {
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggforce")
  skip_if_not_installed("ggrepel")
  vdiffr::expect_doppelganger(
    "bad-stats-diagnosis",
    plot_apply_xmap_diagnosis(bad_stats, simple_xmap, values_from = count)
  )
})
