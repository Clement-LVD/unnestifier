# list_to_data_frame(): a list of records becomes a data.frame.
# Scalars become normal columns, anything else becomes a list-column.

test_that("scalars become atomic columns, in the order of first appearance", {
  df <- list_to_data_frame(list(
    list(id = 1L, name = "Alice"),
    list(id = 2L, name = "Bob")
  ))

  expect_s3_class(df, "data.frame")
  expect_identical(names(df), c("id", "name"))
  expect_identical(df$id, 1:2)
  expect_identical(df$name, c("Alice", "Bob"))
})

test_that("a field missing from a record becomes NA", {
  df <- list_to_data_frame(list(
    list(id = 1L, note = "hello"),
    list(id = 2L)
  ))

  expect_identical(df$note, c("hello", NA))
})

test_that("vectors and nested records become list-columns, values untouched", {
  df <- list_to_data_frame(list(
    list(id = 1L, tags = c("a", "b"), who = list(name = "Alice")),
    list(id = 2L, tags = "c",         who = list(name = "Bob"))
  ))

  expect_type(df$tags, "list")
  expect_identical(unclass(df$tags), list(c("a", "b"), "c"))
  expect_identical(df$who[[2]], list(name = "Bob"))
})

test_that("compatible types are promoted, Date is preserved", {
  df <- list_to_data_frame(list(
    list(age = 30L,  born = as.Date("1994-05-01")),
    list(age = 41.5, born = as.Date("1983-02-10"))
  ))

  expect_identical(df$age, c(30, 41.5))
  expect_s3_class(df$born, "Date")
})

test_that("empty input and empty records are handled", {
  expect_identical(nrow(list_to_data_frame(list())), 0L)

  df <- list_to_data_frame(list(list(), list()))
  expect_identical(dim(df), c(2L, 0L))
})

test_that("invalid input is rejected", {
  expect_error(list_to_data_frame("a"), "list of records")
  expect_error(list_to_data_frame(list(1, 2)), "list of records")
  expect_error(list_to_data_frame(list(list(a = 1, a = 2))), "unique")
  expect_error(list_to_data_frame(list(list(1, 2))), "non-empty and unique")
})
