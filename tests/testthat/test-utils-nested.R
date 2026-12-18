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

test_that(".list_columns ignores atomic columns, data.frame columns and exclusions", {
  df <- data.frame(id = 1:2)
  df$a <- list(1, 2)
  df$b <- list("x", "y")
  df$d <- data.frame(z = 1:2)

  expect_identical(.list_columns(df), c("a", "b"))
  expect_identical(.list_columns(df, exclude = "a"), "b")
})

test_that(".is_missing and .is_record", {
  expect_true(all(vapply(list(NULL, character(), list(), NA, data.frame()), .is_missing, NA)))
  expect_false(any(vapply(list("a", 0L, c(NA, 1), list(1)), .is_missing, NA)))
  expect_true(.is_record(list(a = 1)))
  expect_false(.is_record(list(a = 1, a = 2)))
  expect_false(.is_record(data.frame(a = 1:2)))
})

test_that(".simplify promotes scalars, keeps Date, otherwise keeps the list", {
  expect_identical(.simplify(list(1L, 2.5, NULL)), c(1, 2.5, NA))
  expect_s3_class(.simplify(list(as.Date("2024-01-01"), NULL)), "Date")
  expect_type(.simplify(list(1L, 2:3)), "list")
  expect_type(.simplify(list(factor("a"))), "list")
})

test_that("data.table-classed input does not break drop_empty", {
  df <- list_to_data_frame(list(list(p = list(a = 1L, b = NA))))
  class(df) <- c("data.table", "data.frame")
  out <- expand_aligned_lists(df, drop_empty = TRUE, verbose = FALSE)
  expect_identical(names(out), "p_a")
})

test_that("child table names stay unique", {
  df <- list_to_data_frame(list(list(a = list(b = list(1, 2)), a_b = list(3, 4))))
  expect_false(anyDuplicated(names(normalize_nested_data(df, verbose = FALSE))) > 0)
})
