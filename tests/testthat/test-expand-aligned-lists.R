# expand_aligned_lists(): list-columns holding ONE record per row are replaced
# by one column per field. Everything else stays as it is.

people <- function() {
  list_to_df(list(
    list(id = 1L, person = list(name = "Alice", age = 30L)),
    list(id = 2L, person = list(name = "Bob",   age = NA_integer_))
  ))
}

test_that("a record column is replaced by its fields, at the same position", {
  out <- expand_aligned_lists(people(), verbose = FALSE)

  expect_identical(names(out), c("id", "person_name", "person_age"))
  expect_identical(out$person_name, c("Alice", "Bob"))
  expect_identical(out$person_age, c(30L, NA))
  expect_identical(nrow(out), 2L)
})

test_that("columns after the expanded one keep their place", {
  df <- list_to_df(list(
    list(a = list(x = 1L), z = "p"),
    list(a = list(x = 2L), z = "q")
  ))

  expect_identical(names(expand_aligned_lists(df, verbose = FALSE)), c("a_x", "z"))
})

test_that("jsonlite-style singleton wrappers are unwrapped", {
  df <- list_to_df(list(
    list(person = list(list(name = "Alice"))),
    list(person = list(list(name = "Bob")))
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(names(out), "person_name")
  expect_identical(out$person_name, c("Alice", "Bob"))
})

test_that("nested records are flattened recursively", {
  df <- list_to_df(list(
    list(p = list(name = "A", address = list(city = "Paris"))),
    list(p = list(name = "B", address = list(city = "Lyon")))
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(names(out), c("p_name", "p_address_city"))
  expect_identical(out$p_address_city, c("Paris", "Lyon"))
})

test_that("collections stay as list-columns with their exact values", {
  df <- list_to_df(list(
    list(id = 1L, events = list(list(t = "login"), list(t = "buy"))),
    list(id = 2L, events = list())
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(names(out), names(df))
  expect_identical(out$events, df$events)
})

test_that("a collection inside a record is kept as a list-column, NULL where absent", {
  df <- list_to_df(list(
    list(p = list(name = "A", aliases = c("a1", "a2"))),
    list(p = NULL)
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(out$p_name, c("A", NA))
  expect_identical(unclass(out$p_aliases), list(c("a1", "a2"), NULL))
})

test_that("Date columns keep their class", {
  df <- list_to_df(list(
    list(p = list(born = as.Date("2000-01-01"))),
    list(p = list(born = as.Date("2001-06-15")))
  ))

  expect_s3_class(expand_aligned_lists(df, verbose = FALSE)$p_born, "Date")
})

test_that("a field that is never filled still gets a column of NA", {
  df <- list_to_df(list(
    list(p = list(a = 1L, b = NA_character_)),
    list(p = list(a = 2L, b = NA_character_))
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(out$p_b, c(NA_character_, NA_character_))
})

test_that("a single generated column may reuse the original name", {
  df <- list_to_df(list(
    list(id = 1L, lineage = list(list("x")), z = 1L),
    list(id = 2L, lineage = list(list("y")), z = 2L)
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(names(out), c("id", "lineage", "z"))
  expect_identical(out$lineage, c("x", "y"))
})

test_that("colliding generated names are renamed, or the column is kept nested", {
  df <- list_to_df(list(
    list(meta = list(a = list(b = 1L), a_b = 10L)),
    list(meta = list(a = list(b = 2L), a_b = 20L))
  ))

  renamed <- expand_aligned_lists(df, verbose = FALSE)
  expect_identical(names(renamed), c("meta_a_b", "meta_a_b_2"))
  expect_identical(renamed$meta_a_b, 1:2)
  expect_identical(renamed$meta_a_b_2, c(10L, 20L))

  kept <- expand_aligned_lists(df, rename_collisions = FALSE, verbose = FALSE)
  expect_identical(names(kept), "meta")
  expect_identical(kept$meta, df$meta)
})

test_that("limits keep the original column nested", {
  out <- expand_aligned_lists(people(), max_columns_per_entry = 1L, verbose = FALSE)
  expect_identical(out, people())

  out <- expand_aligned_lists(people(), max_columns_total = 2L, verbose = FALSE)
  expect_identical(out, people())
})

test_that("max_depth keeps deeper structures as list-columns", {
  df <- list_to_df(list(
    list(a = list(b = list(c = 1L))),
    list(a = list(b = list(c = 2L)))
  ))

  # `a` is level 1, `b` is level 2: with max_depth = 1, `b` is not opened
  expect_identical(
    names(expand_aligned_lists(df, max_depth = 10L, verbose = FALSE)), "a_b_c")
  expect_identical(
    names(expand_aligned_lists(df, max_depth = 1L, verbose = FALSE)), "a_b")
})

test_that("`exclude` leaves a column untouched", {
  out <- expand_aligned_lists(people(), exclude = "person", verbose = FALSE)

  expect_identical(out, people())
})

test_that("input columns are never dropped, even when empty", {
  df <- list_to_df(list(
    list(id = 1L, junk = NA_character_, p = list(a = 1L)),
    list(id = 2L, junk = NA_character_, p = list(a = 2L))
  ))

  out <- expand_aligned_lists(df, drop_empty = TRUE, verbose = FALSE)

  expect_identical(names(out), c("id", "junk", "p_a"))
})

test_that("drop_empty removes only generated columns that are entirely empty", {
  df <- list_to_df(list(
    list(p = list(a = 1L, b = NA_character_)),
    list(p = list(a = 2L, b = NA_character_))
  ))

  expect_identical(
    names(expand_aligned_lists(df, drop_empty = FALSE, verbose = FALSE)),
    c("p_a", "p_b"))
  expect_identical(
    names(expand_aligned_lists(df, drop_empty = TRUE, verbose = FALSE)),
    "p_a")
})

test_that("verbose reports what happens", {
  expect_output(expand_aligned_lists(people(), verbose = T))
  expect_silent(expand_aligned_lists(people(), verbose = FALSE))
})

test_that("a data.frame without rows or columns is returned as is", {
  expect_identical(expand_aligned_lists(data.frame()), data.frame())
  empty <- people()[0, ]
  expect_identical(expand_aligned_lists(empty, verbose = FALSE), empty)
})

test_that("invalid arguments are rejected", {
  expect_error(expand_aligned_lists(1), "data.frame")
  expect_error(expand_aligned_lists(people(), max_depth = 0), "positive integer")
  expect_error(expand_aligned_lists(people(), drop_empty = NA), "TRUE or FALSE")
  expect_error(expand_aligned_lists(people(), exclude = 1), "character vector")
})


test_that("the original column can be retained after expansion", {
  df <- list_to_df(list(
    list(id = 1L, person = list(name = "Alice", age = 30L)),
    list(id = 2L, person = list(name = "Bob", age = NA_integer_))
  ))

  out <- expand_aligned_lists(
    df, suppress_unnested_var = FALSE, verbose = FALSE
  )

  expect_identical(
    names(out),
    c("id", "person", "person_name", "person_age")
  )
  expect_identical(out$person, df$person)
  expect_identical(out$person_name, c("Alice", "Bob"))
  expect_identical(out$person_age, c(30L, NA_integer_))
})


test_that("the original column is removed after expansion", {
  df <- list_to_df(list(
    list(id = 1L, person = list(name = "Alice", age = 30L)),
    list(id = 2L, person = list(name = "Bob", age = NA_integer_))
  ))

  out <- expand_aligned_lists( df, suppress_unnested_var = TRUE, verbose = FALSE)

  expect_identical(
    names(out),
    c("id", "person_name", "person_age")
  )
  expect_false("person" %in% names(out))
  expect_identical(out$person_name, c("Alice", "Bob"))
  expect_identical(out$person_age, c(30L, NA_integer_))
})

test_that("missing records do not prevent aligned expansion", {
  df <- list_to_df(list(
    list(p = list(a = 1L, b = "x")),
    list(p = NULL),
    list(p = list(a = 3L, b = "z"))
  ))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(out$p_a, c(1L, NA_integer_, 3L))
  expect_identical(out$p_b, c("x", NA_character_, "z"))
})

# 20 000 rows with missing values
test_that("large aligned records preserve row order and missing values", {
  n <- 20000L

  payload <- lapply(seq_len(n), function(i) {
    list(
      id = as.integer(i),
      profile = list(
        code = paste0("C", i),
        year = as.integer(2000L + i %% 25L)
      )
    )
  })

  missing <- seq.int(100L, n, by = 100L)
  payload[missing] <- rep(list(NULL), length(missing))

  x <- data.frame(row_id = seq_len(n))
  x$payload <- I(payload)

  out <- expand_aligned_lists(x, verbose = FALSE)

  expected_id <- seq_len(n)
  expected_id[missing] <- NA_integer_

  expected_code <- paste0("C", seq_len(n))
  expected_code[missing] <- NA_character_

  expected_year <- as.integer(2000L + seq_len(n) %% 25L)
  expected_year[missing] <- NA_integer_

  expect_identical(nrow(out), n)
  expect_identical(
    names(out),
    c("row_id", "payload_id", "payload_profile_code",
      "payload_profile_year")
  )

  expect_identical(out$row_id, seq_len(n))
  expect_identical(out$payload_id, expected_id)
  expect_identical(out$payload_profile_code, expected_code)
  expect_identical(out$payload_profile_year, expected_year)
})

# suppress column count the limit 
test_that("max_columns_total is respected when the original column is retained", {
  df <- list_to_df(list(
    list(id = 1L, p = list(value = 1L)),
    list(id = 2L, p = list(value = 2L))
  ))

  out <- expand_aligned_lists(
    df,
    max_columns_total = 2L,
    suppress_unnested_var = FALSE,
    verbose = FALSE
  )

  expect_identical(out, df)
})

test_that("duplicated input column names are made unique", {
  df <- structure(
    list(
      a = 1:2,
      a = 3:4,
      a = I(list(list(x = 1L), list(x = 2L)))
    ),
    class = "data.frame",
    row.names = 1:2
  )

  expect_identical(names(df), c("a", "a", "a"))

  out <- expand_aligned_lists(df, verbose = FALSE)

  expect_identical(names(out), c("a", "a_2", "a_3_x"))
  expect_identical(out$a_3_x, 1:2)
})