
test_that("singleton lists are recursively inspected", {

  x <- list(
    list("https://openalex.org/I4200000001")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(out$is_singleton, c(TRUE, FALSE))
  expect_equal(out$is_scalar, c(FALSE, TRUE))
  expect_equal(out$depth, c(1L, 2L))
  expect_equal(out$parent_id, c(NA_integer_, 1L))
})


test_that("collections with multiple elements are preserved", {

  x <- list(
    list("A", "B"),
    list("C", "D"),
    list("E", "F")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(nrow(out), 1L)
  expect_true(out$is_collection)
  expect_false(out$is_record)
  expect_false(out$is_singleton)
  expect_false(out$is_scalar)

  expect_equal(out$min_length, 2L)
  expect_equal(out$max_length, 2L)
  expect_equal(out$n_present, 3L)
  expect_equal(out$n_missing, 0L)
})


test_that("collections with variable lengths are preserved", {

  x <- list(
    list("A"),
    list("B", "C"),
    list("D")
  )

  out <- .inspect_nested_structure(x)

  expect_true(out$is_collection)
  expect_equal(out$min_length, 1L)
  expect_equal(out$max_length, 2L)
  expect_false(out$min_length == out$max_length)
})


test_that("named records are recursively inspected", {

  x <- list(
    list(id = 1L, metadata = list(city = "London")),
    list(id = 2L, metadata = list(city = "Paris"))
  )

  out <- .inspect_nested_structure(x)

  expect_equal(
    out$path,
    c("", "id", "metadata", "metadata.city")
  )

  expect_equal(
    out$is_record,
    c(TRUE, FALSE, TRUE, FALSE)
  )

  expect_equal(
    out$is_scalar,
    c(FALSE, TRUE, FALSE, TRUE)
  )

  expect_equal(
    out$parent_id,
    c(NA_integer_, 1L, 1L, 3L)
  )

  expect_equal(
    out$depth,
    c(1L, 2L, 2L, 3L)
  )
})


test_that("missing records do not prevent field detection", {

  x <- list(
    list(id = 1L, name = "Ada"),
    NULL,
    list(id = 3L, name = "Grace")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(
    out$path,
    c("", "id", "name")
  )

  expect_true(out$is_record[1L])
  expect_equal(out$n_present[1L], 2L)
  expect_equal(out$n_missing[1L], 1L)

  expect_true(all(out$is_scalar[-1L]))
  expect_equal(out$n_present[-1L], c(2L, 2L))
  expect_equal(out$n_missing[-1L], c(1L, 1L))
})


test_that("missing values are ignored when detecting singleton lists", {

  x <- list(
    list("A"),
    NULL,
    list("C")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(out$is_singleton, c(TRUE, FALSE))
  expect_equal(out$is_scalar, c(FALSE, TRUE))
  expect_equal(out$n_present, c(2L, 2L))
  expect_equal(out$n_missing, c(1L, 1L))
})


test_that("all missing values are detected", {

  x <- list(NULL, NULL, NULL)

  out <- .inspect_nested_structure(x)

  expect_equal(nrow(out), 1L)
  expect_equal(out$n_present, 0L)
  expect_equal(out$n_missing, 3L)

  expect_false(out$is_record)
  expect_false(out$is_singleton)
  expect_false(out$is_collection)
  expect_false(out$is_scalar)
  expect_false(out$is_incompatible)
  expect_false(out$is_depth_limit)
})


test_that("incompatible structures are preserved", {

  x <- list(
    list(id = 1L),
    "text",
    list(id = 3L)
  )

  out <- .inspect_nested_structure(x)

  expect_equal(nrow(out), 1L)
  expect_true(out$is_incompatible)
  expect_equal(out$n_present, 3L)
  expect_equal(out$n_missing, 0L)
})


test_that("atomic scalar values can be materialized", {

  x <- list("A", "B", "C")

  out <- .inspect_nested_structure(x)

  expect_true(out$is_scalar)
  expect_false(out$is_collection)
  expect_equal(out$n_present, 3L)
  expect_equal(out$min_length, 1L)
  expect_equal(out$max_length, 1L)
})


test_that("depth limit stops recursive inspection", {

  x <- list(
    list(
      list(city = "London")
    )
  )

  out <- .inspect_nested_structure(x, max_depth = 1L)

  expect_equal(nrow(out), 2L)
  expect_true(out$is_singleton[1L])
  expect_true(out$is_depth_limit[2L])
  expect_equal(out$depth, c(1L, 2L))
  expect_equal(out$parent_id, c(NA_integer_, 1L))
})


test_that("one-row data frames are recognized as records", {

  x <- list(
    data.frame(id = 1L, name = "Ada"),
    data.frame(id = 2L, name = "Grace")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(out$path, c("", "id", "name"))
  expect_equal(
    out$is_record,
    c(TRUE, FALSE, FALSE)
  )
  expect_equal(
    out$is_scalar,
    c(FALSE, TRUE, TRUE)
  )
})


test_that("invalid inputs are rejected", {

  expect_error(
    .inspect_nested_structure("A"),
    "`x` must be a list-column"
  )

  expect_error(
    .inspect_nested_structure(data.frame(id = 1L)),
    "`x` must be a list-column"
  )

  expect_error(
    .inspect_nested_structure(list("A"), max_depth = 0L),
    "`max_depth` must be a positive integer"
  )

  expect_error(
    .inspect_nested_structure(list("A"), max_depth = 1.5),
    "`max_depth` must be a positive integer"
  )

  expect_error(
    .inspect_nested_structure(list("A"), max_depth = Inf),
    "`max_depth` must be a positive integer"
  )
})


test_that("records with different fields are inspected safely", {

  x <- list(
    list(id = 1L, name = "Ada"),
    list(id = 2L),
    list(id = 3L, name = "Grace")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(
    out$path,
    c("", "id", "name")
  )

  expect_equal(
    out$is_record,
    c(TRUE, FALSE, FALSE)
  )

  expect_equal(
    out$is_scalar,
    c(FALSE, TRUE, TRUE)
  )

  expect_equal(out$n_present, c(3L, 3L, 2L))
  expect_equal(out$n_missing, c(0L, 0L, 1L))
})


test_that("one-row data frames with list-columns are inspected", {

  x <- list(
    data.frame(id = 1L),
    data.frame(id = 2L)
  )

  x[[1]]$metadata <- I(list(list(city = "London")))
  x[[2]]$metadata <- I(list(list(city = "Paris")))

  out <- .inspect_nested_structure(x)

  expect_equal(
    out$path,
    c("", "id", "metadata", "metadata", "metadata.city")
  )

  expect_equal(
    out$name,
    c(NA_character_, "id", "metadata", "metadata", "city")
  )

  expect_equal(
    out$depth,
    c(1L, 2L, 2L, 3L, 4L)
  )

  expect_equal(
    out$is_record,
    c(TRUE, FALSE, FALSE, TRUE, FALSE)
  )

  expect_equal(
    out$is_singleton,
    c(FALSE, FALSE, TRUE, FALSE, FALSE)
  )

  expect_equal(
    out$is_scalar,
    c(FALSE, TRUE, FALSE, FALSE, TRUE)
  )

  expect_equal(
    out$parent_id,
    c(NA_integer_, 1L, 1L, 3L, 4L)
  )
})


test_that("atomic vectors with multiple elements are collections", {

  x <- list(
    c("A", "B"),
    c("C", "D")
  )

  out <- .inspect_nested_structure(x)

  expect_equal(nrow(out), 1L)
  expect_true(out$is_collection)
  expect_equal(out$min_length, 2L)
  expect_equal(out$max_length, 2L)
})


test_that("empty lists are treated as missing", {

  x <- list(
    list(id = 1L),
    list(),
    list(id = 3L)
  )

  out <- .inspect_nested_structure(x)

  expect_true(out$is_record[1L])
  expect_equal(out$n_present[1L], 2L)
  expect_equal(out$n_missing[1L], 1L)
})


test_that("scalar NA values are treated as missing", {

  x <- list(
    list(id = 1L),
    NA_integer_,
    list(id = 3L)
  )

  out <- .inspect_nested_structure(x)

  expect_true(out$is_record[1L])
  expect_equal(out$n_present[1L], 2L)
  expect_equal(out$n_missing[1L], 1L)
})


test_that("empty input returns an empty diagnostic data frame", {

  out <- .inspect_nested_structure(list())

  expect_equal(nrow(out), 0L)
  expect_true(all(c(
    "node_id", "parent_id", "name", "path", "depth",
    "is_record", "is_singleton", "is_collection", "is_scalar",
    "is_incompatible", "is_depth_limit"
  ) %in% names(out)))
})
