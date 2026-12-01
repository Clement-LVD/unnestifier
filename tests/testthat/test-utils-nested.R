# Shared helpers: small building blocks, one idea per test.

test_that(".is_missing flags empty things, not real values", {
  expect_true(.is_missing(NULL))
  expect_true(.is_missing(character()))
  expect_true(.is_missing(list()))
  expect_true(.is_missing(NA))
  expect_true(.is_missing(data.frame(a = integer())))

  expect_false(.is_missing("a"))
  expect_false(.is_missing(0L))
  expect_false(.is_missing(c(NA, 1)))          # a vector is never "missing"
  expect_false(.is_missing(list(1)))
  expect_false(.is_missing(data.frame(a = 1L)))
})

test_that(".is_record accepts named lists and one-row data.frames only", {
  expect_true(.is_record(list(a = 1, b = "x")))
  expect_true(.is_record(data.frame(a = 1L, b = "x")))

  expect_false(.is_record(list(1, 2)))                 # unnamed
  expect_false(.is_record(list(a = 1, a = 2)))         # duplicated names
  expect_false(.is_record(data.frame(a = 1:2)))        # two rows
  expect_false(.is_record("a"))
  expect_false(.is_record(NULL))
})

test_that(".get_field reads a record field or a data.frame row", {
  expect_equal(.get_field(list(a = 1, b = "x"), "b"), "x")
  expect_null(.get_field(list(a = 1), "zzz"))
  expect_null(.get_field(NULL, "a"))

  df <- data.frame(n = c(10L, 20L))
  df$tags <- list("p", c("q", "r"))

  expect_equal(.get_field(df, "n", i = 2L), 20L)
  expect_equal(.get_field(df, "tags", i = 2L), c("q", "r"))   # list-column
})

test_that(".combine_scalars promotes types and turns NULL into NA", {
  expect_identical(.combine_scalars(list(1L, 2L, NULL)), c(1L, 2L, NA))
  expect_identical(.combine_scalars(list(1L, 2.5)), c(1, 2.5))
  expect_identical(.combine_scalars(list(1L, "a")), c("1", "a"))
  expect_identical(.combine_scalars(list(TRUE, NA, FALSE)), c(TRUE, NA, FALSE))
})

test_that(".combine_scalars keeps Date and refuses what is not scalar", {
  dates <- .combine_scalars(list(as.Date("2024-01-01"), NULL))
  expect_s3_class(dates, "Date")
  expect_true(is.na(dates[2]))

  expect_null(.combine_scalars(list(1L, c(2L, 3L))))             # a vector
  expect_null(.combine_scalars(list(1L, list(2L))))              # a list
  expect_null(.combine_scalars(list(NULL, NULL)))                # nothing
  expect_null(.combine_scalars(list(as.Date("2024-01-01"), 1)))  # mixed classes
  expect_null(.combine_scalars(list(factor("a"))))               # other class
})

test_that(".list_columns ignores atomic columns, data.frame columns and exclusions", {
  df <- data.frame(id = 1:2)
  df$a <- list(1, 2)
  df$b <- list("x", "y")
  df$d <- data.frame(z = 1:2)

  expect_identical(.list_columns(df), c("a", "b"))
  expect_identical(.list_columns(df, exclude = "a"), "b")
})

test_that("argument checks give readable errors", {
  expect_error(.check_df(1), "data.frame")
  expect_error(.check_flag(NA, "verbose"), "`verbose` must be TRUE or FALSE")
  expect_error(.check_count(0, "max_depth"), "`max_depth` must be one positive integer")
  expect_error(.check_count(1.5, "max_depth"), "positive integer")
  expect_error(.check_strings(1, "exclude"), "character vector")

  expect_silent(.check_count(3L, "max_depth"))
})
