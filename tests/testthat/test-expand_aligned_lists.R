
test_that("expand_aligned_lists expands aligned records without changing rows", {

  x <- data.frame(id = 1:4)

  x$metadata <- list(
    data.frame(name = "Ada", city = "London"),
    data.frame(name = "Alan", city = "Manchester"),
    NULL,
    data.frame(name = "Grace", city = "New York")
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(nrow(out), 4L)
  expect_equal(out$id, x$id)

  expect_equal(out$metadata_name, c("Ada", "Alan", NA, "Grace"))
  expect_equal(out$metadata_city, c("London", "Manchester", NA, "New York"))
})


test_that("expand_aligned_lists expands nested records recursively", {

  x <- data.frame(id = 1:3)

  x$metadata <- list(
    data.frame(
      name = "Ada",
      details = I(list(data.frame(city = "London", country = "UK")))
    ),
    data.frame(
      name = "Alan"
    ),
    data.frame(
      name = "Grace",
      details = I(list(data.frame(city = "New York", country = "USA")))
    )
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(nrow(out), 3L)
  expect_equal(out$metadata_name, c("Ada", "Alan", "Grace"))
  expect_equal(
    out$metadata_details_city,
    c("London", NA, "New York")
  )
  expect_equal(
    out$metadata_details_country,
    c("UK", NA, "USA")
  )
})


test_that("expand_aligned_lists preserves rows with missing records", {

  x <- data.frame(id = 1:3)

  x$metadata <- list(
    data.frame(name = "Ada", city = "London"),
    data.frame(),
    NULL
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(nrow(out), 3L)
  expect_equal(out$metadata_name, c("Ada", NA_character_, NA_character_))
  expect_equal(out$metadata_city, c("London", NA_character_, NA_character_))
})


test_that("expand_aligned_lists preserves unaligned collections", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    list(
      data.frame(name = "Ada"),
      data.frame(name = "Alan")
    ),
    list(
      data.frame(name = "Grace")
    )
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(nrow(out), 2L)
  expect_true("metadata" %in% names(out))
  expect_equal(out$metadata, x$metadata)
})

# messy var' case:
test_that("expand_aligned_lists fills fields missing from some records", {

  x <- data.frame(id = 1:3)

  x$metadata <- list(
    list(name = "Ada", city = "London"),
    list(name = "Alan"),
    list(name = "Grace", country = "USA")
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(out$metadata_name, c("Ada", "Alan", "Grace"))
  expect_equal(out$metadata_city, c("London", NA, NA))
  expect_equal(out$metadata_country, c(NA, NA, "USA"))
})

test_that("expand_aligned_lists respects excluded columns", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    data.frame(name = "Ada"),
    data.frame(name = "Alan")
  )
# EXCLUDE A COLUMN :
  out <- expand_aligned_lists(
    x,
    exclude = "metadata",
    verbose = FALSE
  )

  expect_named(out, names(x))
  expect_equal(out$metadata, x$metadata)
})

# colnames collision and auto renaming
test_that("expand_aligned_lists renames colliding columns", {

  x <- data.frame(
    id = 1:2,
    metadata_name = c("original_1", "original_2")
  )

  x$metadata <- list(
    data.frame(name = "Ada"),
    data.frame(name = "Alan")
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(
    out$metadata_name,
    c("original_1", "original_2")
  )

  expect_equal(
    out$metadata_name_2,
    c("Ada", "Alan")
  )

  expect_false("metadata" %in% names(out))
})


test_that("expand_aligned_lists preserves colliding list-columns when renaming is disabled", {

  x <- data.frame(
    id = 1:2,
    metadata_name = c("original_1", "original_2")
  )

  x$metadata <- list(
    data.frame(name = "Ada"),
    data.frame(name = "Alan")
  )

  out <- expand_aligned_lists(
    x,
    rename_collisions = FALSE,
    verbose = FALSE
  )

  expect_equal(out$metadata_name, x$metadata_name)
  expect_equal(out$metadata, x$metadata)
  expect_true("metadata" %in% names(out))
})

test_that("expand_aligned_lists generates unique suffixes", {

  x <- data.frame(
    id = 1:2,
    metadata_name = c("original_1", "original_2"),
    metadata_name_2 = c("existing_1", "existing_2")
  )

  x$metadata <- list(
    data.frame(name = "Ada"),
    data.frame(name = "Alan")
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(
    out$metadata_name_3,
    c("Ada", "Alan")
  )

  expect_equal(
    out$metadata_name_2,
    c("existing_1", "existing_2")
  )
})


# FRONTTEEERS !
test_that("expand_aligned_lists expands named-list records", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    list(name = "Ada", age = 36L),
    list(name = "Alan", age = 42L)
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(out$metadata_name, c("Ada", "Alan"))
  expect_equal(out$metadata_age, c(36L, 42L))
  expect_false("metadata" %in% names(out))
})

#TOO COPMPLX STRUCTURE
test_that("expand_aligned_lists preserves heterogeneous collections", {

  x <- data.frame(id = 1:3)

  x$metadata <- list(
    list(name = "Ada"),
    "not a record",
    list(name = "Grace")
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_named(out, names(x))
  expect_equal(out$metadata, x$metadata)
})

test_that("expand_aligned_lists respects max_columns_per_entry", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    list(name = "Ada", city = "London"),
    list(name = "Alan", city = "Manchester")
  )

  out <- expand_aligned_lists(
    x,
    max_columns_per_entry = 1L,
    verbose = FALSE
  )

  expect_named(out, names(x))
  expect_equal(out$metadata, x$metadata)
})

# max_depth parameter
test_that("expand_aligned_lists respects max_depth", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    list(
      name = "Ada",
      details = list(city = "London")
    ),
    list(
      name = "Alan",
      details = list(city = "Manchester")
    )
  )

  out <- expand_aligned_lists(
    x,
    max_depth = 1L,
    verbose = FALSE
  )

  expect_equal(out$metadata_name, c("Ada", "Alan"))

  expect_true("metadata_details" %in% names(out))
  expect_equal(
  unclass(out$metadata_details),
  list(
    list(city = "London"),
    list(city = "Manchester")
  )
)
})
# dont work

test_that("expand_aligned_lists respects max_columns_total", {

  x <- data.frame(id = 1:2)

  x$metadata <- list(
    list(name = "Ada", city = "London"),
    list(name = "Alan", city = "Manchester")
  )

  out <- expand_aligned_lists(
    x,
    max_columns_total = 2L,
    verbose = FALSE
  )

  expect_named(out, names(x))
  expect_equal(out$metadata, x$metadata)
})

test_that("expand_aligned_lists preserves rows with missing records", {

  x <- data.frame(id = 1:4)

  x$metadata <- list(
    data.frame(name = "Ada", city = "London"),
    data.frame(),
    NULL,
    NA
  )

  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_equal(nrow(out), 4L)

  expect_equal(
    out$metadata_name,
    c("Ada", NA_character_, NA_character_, NA_character_)
  )

  expect_equal(
    out$metadata_city,
    c("London", NA_character_, NA_character_, NA_character_)
  )
})


# real data test

test_that("OpenAlex works can be expanded from raw API data", {

  skip_on_cran()
  skip_if_not_installed("jsonlite")

  url <- paste0(
    "https://api.openalex.org/works/",
    "W2741809807"
  )

  raw <- tryCatch(
    jsonlite::fromJSON(
      url,
      simplifyVector = FALSE
    ),
    error = function(e) skip("OpenAlex API is unavailable")
  )

  # Convert the raw record into a one-row data frame
  x <- list_to_data_frame(raw)

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 1L)

  # Expand nested records while preserving collections
  out <- expand_aligned_lists(x, verbose = FALSE)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1L)

  # The OpenAlex work should retain its main identifier
  expect_true("id" %in% names(out))
  expect_identical(out$id, raw$id)

  # Nested single records should have been expanded
  expect_true("open_access_is_oa" %in% names(out))

  # Authorships are a collection, not an aligned record
  expect_true("authorships" %in% names(out))
  expect_type(out$authorships, "list")
  expect_gt(length(out$authorships[[1]]), 0L)
})
