# nested_to_tables(): collections move to their own tables, linked to
# their parent by an identifier. This one returns a LIST of data.frames.

shop <- function() {
  list_to_df(list(
    list(id = 1L, tags = c("a", "b"),
         events = list(list(type = "login"), list(type = "buy"))),
    list(id = 2L, tags = "c", events = list())
  ))
}

test_that("each collection becomes a child table with a parent identifier", {
  out <- nested_to_tables(shop(), verbose = FALSE)

  expect_identical(names(out), c("main", "main_tags", "main_events"))
  expect_identical(names(out$main), c("id", "row_id"))
  expect_identical(nrow(out$main_events), 2L)
  expect_identical(out$main_events$type, c("login", "buy"))
  expect_identical(out$main_events$parent_row_id, c(1L, 1L))
})

test_that("a vector becomes a table with a `value` column", {
  out <- nested_to_tables(shop(), verbose = FALSE)

  expect_identical(out$main_tags$value, c("a", "b", "c"))
  expect_identical(out$main_tags$parent_row_id, c(1L, 1L, 2L))
})

test_that("a multi-row data.frame in a list-column gives one row per data.frame row", {
  df <- list_to_df(list(
    list(id = 1L, authors = data.frame(n = c("a", "b"), pos = 1:2)),
    list(id = 2L, authors = data.frame(n = "c", pos = 1L)),
    list(id = 3L, authors = NULL)
  ))

  out <- nested_to_tables(df, verbose = FALSE)

  expect_identical(out$main_authors$n, c("a", "b", "c"))
  expect_identical(out$main_authors$parent_row_id, c(1L, 1L, 2L))
})

test_that("extraction is recursive and ids chain from child to parent", {
  df <- list_to_df(list(
    list(id = 1L, orders = list(
      list(ref = "o1", lines = list(list(sku = "x"), list(sku = "y"))),
      list(ref = "o2", lines = list(list(sku = "z")))
    ))
  ))

  out <- nested_to_tables(df, verbose = FALSE)

  expect_identical(names(out), c("main", "main_orders", "main_orders_lines"))
  expect_identical(out$main_orders_lines$sku, c("x", "y", "z"))
  expect_identical(out$main_orders_lines$parent_row_id, c(1L, 1L, 2L))
  expect_identical(out$main_orders$row_id, 1:2)
})

test_that("unsupported structures stay in their table, unchanged", {
  df <- list_to_df(list(
    list(id = 1L, odd = list(list(valid = TRUE), 42L)),
    list(id = 2L, odd = list(list(valid = FALSE), "x"))
  ))

  out <- nested_to_tables(df, verbose = FALSE)

  expect_identical(names(out), "main")
  expect_identical(out$main$odd, df$odd)
})

test_that("`exclude` keeps a column in place", {
  out <- nested_to_tables(shop(), exclude = "tags", verbose = FALSE)

  expect_identical(names(out), c("main", "main_events"))
  expect_true("tags" %in% names(out$main))
})

test_that("custom identifier names are used", {
  out <- nested_to_tables(shop(), id_col = "rid", parent_col = "pid",
                               verbose = FALSE)

  expect_true(all(c("rid", "pid") %in% names(out$main_events)))
})

test_that("verbose reports each extraction", {
  expect_output(nested_to_tables(shop()), "extracting `events`")
  expect_silent(nested_to_tables(shop(), verbose = FALSE))
})

test_that("invalid identifier names are rejected", {
  expect_error(nested_to_tables(shop(), id_col = "a", parent_col = "a"),
               "Invalid identifier")
  expect_error(nested_to_tables(shop(), id_col = "id"), "Reserved ID column")
  expect_error(nested_to_tables(1), "data.frame")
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
  expect_identical( names(out), c("main", "main_records", "main_values"))
})