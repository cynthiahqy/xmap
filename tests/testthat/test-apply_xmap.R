test_that("Tests can access test data", {
  expect_s3_class(simple_links, "data.frame")
  expect_s3_class(simple_data, "data.frame")
})

test_that("apply_xmap() works for single value column", {
  expect_s3_class(
    apply_xmap(
      .data = simple_data,
      .xmap = simple_xmap,
      values_from = xcode_mass,
      keys_from = xcode
    ),
    "tbl_df"
  )
})

test_that("diagnose_apply_xmap() reports conformable data as passing", {
  diagnostics <- diagnose_apply_xmap(
    .data = simple_data,
    .xmap = simple_xmap,
    values_from = xcode_mass,
    keys_from = xcode
  )
  expect_s3_class(diagnostics, "xmap_diagnosis")
  expect_true(diagnostics$valid)
  expect_true(all(vapply(diagnostics$details, is.null, logical(1))))
})

test_that("coverage check in apply_xmap() works", {
  expect_error(
    apply_xmap(
      .data = simple_data,
      .xmap = simple_xmap[1:3, ],
      values_from = xcode_mass,
      keys_from = xcode
    ),
    class = "coverage_error"
  )
})

test_that("apply_xmap() works for multiple value columns", {
  mod_data <- simple_data |>
    dplyr::mutate(
      xcode_rmass = trunc(runif(dplyr::n(), 100, 1000))
    )
  out_obj <- apply_xmap(
    .data = mod_data,
    .xmap = simple_xmap,
    values_from = c(xcode_mass, xcode_rmass),
    keys_from = xcode
  )
  expect_s3_class(
    out_obj,
    class = "data.frame"
  )
  # expect_equal(names(out_obj), c(".to", ".out"))
  expect_equal(
    ncol(mod_data),
    ncol(out_obj)
  )
})

test_that("apply_xmap() detects NAs in value columns", {
  na_data <- simple_data
  na_data$xcode_mass[[3]] <- NA
  expect_error(
    apply_xmap(
      .xmap = simple_xmap,
      .data = na_data,
      values_from = xcode_mass,
      keys_from = xcode
    ),
    class = "missing_mass_values"
  )
  diagnostics <- diagnose_apply_xmap(
    .xmap = simple_xmap,
    .data = na_data,
    values_from = xcode_mass,
    keys_from = xcode
  )
  expect_s3_class(diagnostics, "xmap_diagnosis")
  expect_false(diagnostics$valid)
  expect_equal(nrow(diagnostics$details$missing_values), 1)
  expect_null(diagnostics$details$not_covered)
})

test_that("validate_apply_xmap() returns TRUE for conformable data", {
  expect_true(
    validate_apply_xmap(
      .data = simple_data,
      .xmap = simple_xmap,
      values_from = xcode_mass,
      keys_from = xcode
    )
  )
})

test_that("validate_apply_xmap() returns FALSE for uncovered keys", {
  expect_false(
    validate_apply_xmap(
      .data = simple_data,
      .xmap = simple_xmap[1:3, ],
      values_from = xcode_mass,
      keys_from = xcode
    )
  )
})

test_that("validate_apply_xmap() returns FALSE for missing values", {
  na_data <- simple_data
  na_data$xcode_mass[[3]] <- NA
  expect_false(
    validate_apply_xmap(
      .data = na_data,
      .xmap = simple_xmap,
      values_from = xcode_mass,
      keys_from = xcode
    )
  )
})

test_that("diagnose_apply_xmap() detects not covered keys", {
  diagnostics <- diagnose_apply_xmap(
    .data = simple_data,
    .xmap = simple_xmap[1:3, ],
    values_from = xcode_mass,
    keys_from = xcode
  )
  expect_s3_class(diagnostics, "xmap_diagnosis")
  expect_false(diagnostics$valid)
  expect_equal(nrow(diagnostics$details$not_covered), 5)
  expect_null(diagnostics$details$missing_values)
})

# keys_from named differently from .xmap$.from (#66) ---------------------------

renamed_data <- dplyr::rename(simple_data, code = xcode)

test_that("apply_xmap() matches keys by value, not column name (#66)", {
  expect_equal(
    apply_xmap(renamed_data, simple_xmap, values_from = xcode_mass, keys_from = code),
    apply_xmap(simple_data, simple_xmap, values_from = xcode_mass, keys_from = xcode)
  )
})

test_that("validate_apply_xmap() matches keys by value, not column name (#66)", {
  expect_true(
    validate_apply_xmap(renamed_data, simple_xmap, values_from = xcode_mass, keys_from = code)
  )
})

test_that("diagnose_apply_xmap() matches keys by value, not column name (#66)", {
  diagnosis <- diagnose_apply_xmap(
    renamed_data,
    simple_xmap,
    values_from = xcode_mass,
    keys_from = code
  )
  expect_true(diagnosis$valid)
})

test_that("renamed keys still report genuinely uncovered keys (#66)", {
  extra <- rbind(renamed_data, data.frame(code = "x9999", xcode_mass = 1))
  expect_error(
    apply_xmap(extra, simple_xmap, values_from = xcode_mass, keys_from = code),
    class = "coverage_error"
  )
  expect_false(
    validate_apply_xmap(extra, simple_xmap, values_from = xcode_mass, keys_from = code)
  )
  diagnosis <- diagnose_apply_xmap(extra, simple_xmap, values_from = xcode_mass, keys_from = code)
  expect_equal(diagnosis$details$not_covered$.key[[1]], "x9999")
})

test_that("keys_from must select one column; multi-column keys are combined", {
  two_keys <- dplyr::mutate(simple_data, code = xcode)
  expect_snapshot(error = TRUE, {
    apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(xcode, code))
    validate_apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(xcode, code))
    diagnose_apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(xcode, code))
  })
})

# repeated keys in .data (#70) ------------------------------------------------

test_that("repeated keys are rejected consistently across apply, validate, and diagnose (#70)", {
  dup_data <- dplyr::bind_rows(simple_data, dplyr::slice(simple_data, 1))

  expect_error(
    apply_xmap(dup_data, simple_xmap, values_from = xcode_mass, keys_from = xcode),
    class = "duplicate_keys_error"
  )
  expect_error(
    apply_xmap(dup_data, simple_xmap, values_from = xcode_mass, keys_from = xcode),
    regexp = "group_by.*group_modify"
  )
  expect_false(
    validate_apply_xmap(dup_data, simple_xmap, values_from = xcode_mass, keys_from = xcode)
  )

  diagnostics <- diagnose_apply_xmap(
    dup_data,
    simple_xmap,
    values_from = xcode_mass,
    keys_from = xcode
  )
  expect_s3_class(diagnostics, "xmap_diagnosis")
  expect_false(diagnostics$valid)
  expect_equal(nrow(diagnostics$details$duplicate_keys), 2)
  expect_equal(
    diagnostics$details$duplicate_keys$.key[[1]],
    rep(simple_data$xcode[[1]], 2)
  )
  expect_null(diagnostics$details$not_covered)
  expect_null(diagnostics$details$missing_values)
})

test_that("conflicting values for a repeated key are rejected and diagnosed with both rows (#70)", {
  abc_xmap <- as_xmap_tbl(demo$abc_links, from = lower, to = upper, weight_by = share)
  y2024 <- tibble::tibble(lower = c("a", "b", "c", "d"), n = c(10, 20, 30, 100))
  conflict_2024 <- dplyr::bind_rows(y2024, tibble::tibble(lower = "a", n = 12))

  expect_error(
    apply_xmap(conflict_2024, abc_xmap, values_from = n, keys_from = lower),
    class = "duplicate_keys_error"
  )
  expect_false(
    validate_apply_xmap(conflict_2024, abc_xmap, values_from = n, keys_from = lower)
  )

  diagnostics <- diagnose_apply_xmap(
    conflict_2024,
    abc_xmap,
    values_from = n,
    keys_from = lower
  )
  expect_false(diagnostics$valid)
  expect_equal(diagnostics$details$duplicate_keys$.key$lower, c("a", "a"))
  expect_equal(diagnostics$details$duplicate_keys$.value$n, c(10, 12))
})

test_that("panel data fails pooled apply_xmap() and succeeds via group_by() + group_modify() (#70)", {
  abc_xmap <- as_xmap_tbl(demo$abc_links, from = lower, to = upper, weight_by = share)
  y2024 <- tibble::tibble(lower = c("a", "b", "c", "d"), n = c(10, 20, 30, 100))
  y2025 <- tibble::tibble(lower = c("a", "b", "c", "d"), n = c(15, 25, 35, 200))
  panel <- dplyr::bind_rows(`2024` = y2024, `2025` = y2025, .id = "year")

  expect_error(
    apply_xmap(panel, abc_xmap, values_from = n, keys_from = lower),
    class = "duplicate_keys_error"
  )

  by_year <- panel |>
    dplyr::group_by(year) |>
    dplyr::group_modify(\(df, key) apply_xmap(df, abc_xmap, values_from = n, keys_from = lower))
  expect_equal(nrow(by_year), 10)
  expect_equal(
    by_year |> dplyr::summarise(total = sum(n), .groups = "drop") |> dplyr::pull(total),
    c(160, 275)
  )
})
