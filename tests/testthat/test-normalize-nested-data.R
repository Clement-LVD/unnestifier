# normalize_nested_data(): collections move to their own tables, linked to
# their parent by an identifier. This one returns a LIST of data.frames.

shop <- function() {
  list_to_data_frame(list(
    list(id = 1L, tags = c("a", "b"),
         events = list(list(type = "login"), list(type = "buy"))),
    list(id = 2L, tags = "c", events = list())
  ))
}

test_that("each collection becomes a child table with a parent identifier", {
  out <- normalize_nested_data(shop(), verbose = FALSE)

  expect_identical(names(out), c("main", "main_tags", "main_events"))
  expect_identical(names(out$main), c("id", "row_id"))
  expect_identical(nrow(out$main_events), 2L)
  expect_identical(out$main_events$type, c("login", "buy"))
  expect_identical(out$main_events$parent_row_id, c(1L, 1L))
})

test_that("a vector becomes a table with a `value` column", {
  out <- normalize_nested_data(shop(), verbose = FALSE)

  expect_identical(out$main_tags$value, c("a", "b", "c"))
  expect_identical(out$main_tags$parent_row_id, c(1L, 1L, 2L))
})

test_that("a multi-row data.frame in a list-column gives one row per data.frame row", {
  df <- list_to_data_frame(list(
    list(id = 1L, authors = data.frame(n = c("a", "b"), pos = 1:2)),
    list(id = 2L, authors = data.frame(n = "c", pos = 1L)),
    list(id = 3L, authors = NULL)
  ))

  out <- normalize_nested_data(df, verbose = FALSE)

  expect_identical(out$main_authors$n, c("a", "b", "c"))
  expect_identical(out$main_authors$parent_row_id, c(1L, 1L, 2L))
})

test_that("extraction is recursive and ids chain from child to parent", {
  df <- list_to_data_frame(list(
    list(id = 1L, orders = list(
      list(ref = "o1", lines = list(list(sku = "x"), list(sku = "y"))),
      list(ref = "o2", lines = list(list(sku = "z")))
    ))
  ))

  out <- normalize_nested_data(df, verbose = FALSE)

  expect_identical(names(out), c("main", "main_orders", "main_orders_lines"))
  expect_identical(out$main_orders_lines$sku, c("x", "y", "z"))
  expect_identical(out$main_orders_lines$parent_row_id, c(1L, 1L, 2L))
  expect_identical(out$main_orders$row_id, 1:2)
})

test_that("unsupported structures stay in their table, unchanged", {
  df <- list_to_data_frame(list(
    list(id = 1L, odd = list(list(valid = TRUE), 42L)),
    list(id = 2L, odd = list(list(valid = FALSE), "x"))
  ))

  out <- normalize_nested_data(df, verbose = FALSE)

  expect_identical(names(out), "main")
  expect_identical(out$main$odd, df$odd)
})

test_that("`exclude` keeps a column in place", {
  out <- normalize_nested_data(shop(), exclude = "tags", verbose = FALSE)

  expect_identical(names(out), c("main", "main_events"))
  expect_true("tags" %in% names(out$main))
})

test_that("custom identifier names are used", {
  out <- normalize_nested_data(shop(), id_col = "rid", parent_col = "pid",
                               verbose = FALSE)

  expect_true(all(c("rid", "pid") %in% names(out$main_events)))
})

test_that("verbose reports each extraction", {
  expect_message(normalize_nested_data(shop()), "extracting `events`")
  expect_silent(normalize_nested_data(shop(), verbose = FALSE))
})

test_that("invalid identifier names are rejected", {
  expect_error(normalize_nested_data(shop(), id_col = "a", parent_col = "a"),
               "Invalid identifier")
  expect_error(normalize_nested_data(shop(), id_col = "id"), "Reserved ID column")
  expect_error(normalize_nested_data(1), "data.frame")
})
