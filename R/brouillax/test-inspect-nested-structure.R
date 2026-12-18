# .inspect_nested_structure(): one row per node of the structure.
# The input is ONE list-column: one element per parent row.

test_that("a column of records gives a record node and one scalar node per field", {
  d <- .inspect_nested_structure(list(
    list(id = 1L, name = "Alice"),
    list(id = 2L, name = "Bob")
  ))

  expect_identical(nrow(d), 3L)
  expect_true(d$is_record[1])
  expect_identical(d$name[2:3], c("id", "name"))
  expect_true(all(d$is_scalar[2:3]))
  expect_identical(d$parent_id[2:3], c(1L, 1L))
})

test_that("paths follow nested fields", {
  d <- .inspect_nested_structure(list(list(a = list(b = 1L))))

  expect_identical(d$path, c("", "a", "a.b"))
})

test_that("an unnamed list of length 1 is a singleton wrapper and is unwrapped", {
  d <- .inspect_nested_structure(list(list(list(a = 1L)), list(list(a = 2L))))

  expect_true(d$is_singleton[1])
  expect_true(d$is_record[2])
  expect_true(d$is_scalar[3])
})

test_that("vectors and lists of several items are collections, not expanded", {
  d <- .inspect_nested_structure(list(c("x", "y"), c("z", "w")))

  expect_identical(nrow(d), 1L)
  expect_true(d$is_collection)
})

test_that("mixed shapes are flagged incompatible", {
  d <- .inspect_nested_structure(list(list(a = 1L), 42L))

  expect_true(d$is_incompatible)
})

test_that("missing values are counted and do not hide fields of other rows", {
  d <- .inspect_nested_structure(list(list(a = 1L), NULL, list(a = 3L, b = "x")))

  expect_identical(d$n_present[1], 2L)
  expect_identical(d$n_missing[1], 1L)
  expect_identical(d$name[2:3], c("a", "b"))
})

test_that("a field that is always missing still gets a node", {
  d <- .inspect_nested_structure(list(list(a = 1L, b = NULL), list(a = 2L, b = NULL)))

  b <- d[d$name %in% "b", ]
  expect_identical(b$n_present, 0L)
  expect_false(b$is_scalar)
})

test_that("terminal values are stored in the `values` attribute, not expanded nodes", {
  d <- .inspect_nested_structure(list(list(id = 1L), list(id = 2L)))
  values <- attr(d, "values")

  expect_length(values, nrow(d))
  expect_null(values[[1]])                                  # the record: expanded
  expect_identical(unlist(values[[2]]), 1:2)                # the scalar field
})

test_that("max_depth stops the expansion and flags the node", {
  x <- list(list(a = list(b = 1L)))

  deep <- .inspect_nested_structure(x, max_depth = 10L)
  shallow <- .inspect_nested_structure(x, max_depth = 1L)

  expect_identical(nrow(deep), 3L)
  expect_identical(nrow(shallow), 2L)
  expect_true(shallow$is_depth_limit[2])
  expect_false(any(deep$is_depth_limit))
})

test_that("empty input gives an empty diagnostic, a data.frame input is rejected", {
  d <- .inspect_nested_structure(list())

  expect_identical(nrow(d), 0L)
  expect_true("is_record" %in% names(d))
  expect_error(.inspect_nested_structure(data.frame(a = 1)), "list-column")
  expect_error(.inspect_nested_structure(list(), max_depth = 0), "max_depth")
})
