test_that("xmap_link_types() flattens links in order with standard names", {
  abc_xmap <- as_xmap_tbl(demo$abc_links, lower, upper, share)
  out <- xmap_link_types(abc_xmap)

  expect_s3_class(out, "tbl_df")
  expect_false(inherits(out, "xmap_tbl"))
  expect_named(
    out,
    c(
      ".from", ".to", ".weight_by", ".weight_type", ".relation",
      ".from_outdegree", ".to_indegree"
    )
  )
  expect_equal(out$.from, demo$abc_links$lower)
  expect_equal(out$.to, demo$abc_links$upper)
  expect_equal(out$.weight_by, demo$abc_links$share)
})

test_that("xmap_link_types() classifies every relation type", {
  # abc_links: a->AA recode, b,c->BB aggregate, d->CC/DD/EE split
  out <- xmap_link_types(as_xmap_tbl(demo$abc_links, lower, upper, share))

  expect_equal(out$.from_outdegree, c(1L, 1L, 1L, 3L, 3L, 3L))
  expect_equal(out$.to_indegree, c(1L, 2L, 2L, 1L, 1L, 1L))
  expect_equal(
    out$.weight_type,
    c("unit", "unit", "unit", "fractional", "fractional", "fractional")
  )
  expect_equal(
    out$.relation,
    c(
      "one-to-one", "many-to-one", "many-to-one",
      "one-to-many", "one-to-many", "one-to-many"
    )
  )
})

test_that("xmap_link_types() detects many-to-many links", {
  # simple_links: x5555 and x6666 both split into D6/D7, which x7777 also feeds
  out <- xmap_link_types(simple_xmap)
  d_links <- out[out$.from %in% c("x5555", "x6666"), ]

  expect_true(all(d_links$.relation == "many-to-many"))
  expect_equal(out$.to_indegree[out$.from == "x7777"], 3L)
  expect_equal(out$.relation[out$.from == "x7777"], "many-to-one")
})

test_that("xmap_link_types() rejects non-xmap input", {
  expect_snapshot(xmap_link_types(demo$abc_links), error = TRUE)
})
