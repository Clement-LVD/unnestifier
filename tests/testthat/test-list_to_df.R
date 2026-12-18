# list_to_df(): a list of records becomes a data.frame.
# Scalars become normal columns, anything else becomes a list-column.

test_that("scalars become atomic columns, in the order of first appearance", {
  df <- list_to_df(list(
    list(id = 1L, name = "Alice"),
    list(id = 2L, name = "Bob")
  ))

  expect_s3_class(df, "data.frame")
  expect_identical(names(df), c("id", "name"))
  expect_identical(df$id, 1:2)
  expect_identical(df$name, c("Alice", "Bob"))
})

test_that("a field missing from a record becomes NA", {
  df <- list_to_df(list(
    list(id = 1L, note = "hello"),
    list(id = 2L)
  ))

  expect_identical(df$note, c("hello", NA))
})

test_that("vectors and nested records become list-columns, values untouched", {
  df <- list_to_df(list(
    list(id = 1L, tags = c("a", "b"), who = list(name = "Alice")),
    list(id = 2L, tags = "c",         who = list(name = "Bob"))
  ))

  expect_type(df$tags, "list")
  expect_identical(unclass(df$tags), list(c("a", "b"), "c"))
  expect_identical(df$who[[2]], list(name = "Bob"))
})

test_that("compatible types are promoted, Date is preserved", {
  df <- list_to_df(list(
    list(age = 30L,  born = as.Date("1994-05-01")),
    list(age = 41.5, born = as.Date("1983-02-10"))
  ))

  expect_identical(df$age, c(30, 41.5))
  expect_s3_class(df$born, "Date")
})

test_that("empty input and empty records are handled", {
  expect_identical(nrow(list_to_df(list())), 0L)

  df <- list_to_df(list(list(), list()))
  expect_identical(dim(df), c(2L, 0L))
})

test_that("invalid input is rejected", {
  expect_error(list_to_df("a"), "list of records")
  expect_error(list_to_df(list(1, 2)), "list of records")
  expect_error(list_to_df(list(list(a = 1, a = 2))), "unique")
  expect_error(list_to_df(list(list(1, 2))), "non-empty and unique")
})

test_that("nested_to_tables preserves missing collection entries", {
  x <- list_to_df(list(
    list(id = 1L, records = list(
      list(name = "Ada"),
      NULL,
      list(name = "Alan")
    )),
    list(id = 2L, values = list("math", NULL, "logic"))
  ))

  out <- nested_to_tables(x, verbose = FALSE)

  expect_equal(nrow(out$main_records), 3L)
  expect_equal(out$main_records$name, c("Ada", NA, "Alan"))

  expect_equal(nrow(out$main_values), 3L)
  expect_equal(out$main_values$value, c("math", NA, "logic"))
})

# NULL collection
test_that("nested_to_tables preserves missing entries in collections", {

  x <- list_to_df(list(
    list(
      records = list(
        list(name = "Ada"),
        NULL,
        list(name = "Alan")
      ),
      values = list("math", NULL, "logic")
    ),
    list(
      records = NULL,
      values = NULL
    )
  ))

  out <- nested_to_tables(x, verbose = FALSE)

  # NULL inside a record collection preserves its position.
  expect_equal(nrow(out$main_records), 3L)
  expect_equal(out$main_records$name, c("Ada", NA, "Alan"))
  expect_equal(out$main_records$parent_row_id, rep(1L, 3L))

  # NULL inside a scalar collection also preserves its position.
  expect_equal(nrow(out$main_values), 3L)
  expect_equal(out$main_values$value, c("math", NA, "logic"))
  expect_equal(out$main_values$parent_row_id, rep(1L, 3L))

  # A NULL collection produces no child rows.
  expect_false( "main_records_1" %in% names(out))
  expect_false("main_values_1" %in% names(out))
})