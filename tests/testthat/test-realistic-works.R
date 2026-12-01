# End-to-end on the mini API-like dataset of helper-works.R:
# raw list -> list_to_data_frame() -> expand_aligned_lists() / normalize_nested_data().

works <- function() list_to_data_frame(make_works())

test_that("the raw list becomes one row per work, scalars already atomic", {
  df <- works()

  expect_identical(nrow(df), 3L)
  expect_identical(df$id, c("W1", "W2", "W3"))
  expect_identical(df$doi, c("10.1/a", NA, NA))                # NULL -> NA
  expect_identical(df$publication_year, c(2023L, 2024L, NA))
  expect_type(df$ids, "list")
  expect_type(df$authorships, "list")
})

test_that("expansion flattens aligned records into columns", {
  out <- expand_aligned_lists(works(), exclude = "abstract_inverted_index",
                              verbose = FALSE)

  expect_identical(nrow(out), 3L)
  expect_identical(out$ids_openalex, c("W1", "W2", "W3"))
  expect_identical(out$ids_pmid, c("111", NA, NA))
  expect_identical(out$open_access_oa_status, c("gold", "closed", "closed"))
  expect_identical(out$open_access_is_oa, c(TRUE, FALSE, FALSE))

  # W3 has no primary_location: its columns are NA, not an error
  expect_identical(out$primary_location_source_display_name,
                   c("Journal of Open Things", "Revue Ouverte", NA))
  expect_false(any(c("ids", "open_access", "primary_location") %in% names(out)))
})

test_that("expansion keeps collections as list-columns with every value", {
  df <- works()
  out <- expand_aligned_lists(df, exclude = "abstract_inverted_index",
                              verbose = FALSE)

  expect_identical(lengths(out$authorships), c(2L, 1L, 0L))
  expect_identical(out$authorships, df$authorships)
  expect_identical(out$topics, df$topics)
  expect_identical(out$counts_by_year, df$counts_by_year)
  expect_identical(out$referenced_works, df$referenced_works)

  # issn is a vector for W1 and a string for W2: still a list-column, intact
  expect_type(out$primary_location_source_issn, "list")
  expect_identical(out$primary_location_source_issn[[1]],
                   c("1111-1111", "2222-2222"))
  expect_identical(out$primary_location_source_issn[[2]], "3333-3333")
  expect_null(out$primary_location_source_issn[[3]])
})

test_that("the word-keyed abstract looks like a record: one column per word", {
  out <- expand_aligned_lists(works(), verbose = FALSE)

  words <- grep("^abstract_inverted_index_", names(out), value = TRUE)
  expect_setequal(words, paste0("abstract_inverted_index_",
                                c("Open", "science", "matters", "Science", "too")))
  expect_identical(out$abstract_inverted_index_Open, c(0L, NA, NA))
})

test_that("limits and `exclude` keep the abstract as one nested column", {
  df <- works()

  by_limit <- expand_aligned_lists(df, max_columns_per_entry = 3L, verbose = FALSE)
  expect_identical(by_limit$abstract_inverted_index, df$abstract_inverted_index)

  by_exclude <- expand_aligned_lists(df, exclude = "abstract_inverted_index",
                                     verbose = FALSE)
  expect_identical(by_exclude$abstract_inverted_index, df$abstract_inverted_index)
})

test_that("expansion never changes the number or the order of rows", {
  out <- expand_aligned_lists(works(), verbose = FALSE)

  expect_identical(nrow(out), 3L)
  expect_identical(out$id, c("W1", "W2", "W3"))
})

test_that("normalization builds the related tables with the expected sizes", {
  out <- normalize_nested_data(works(), verbose = FALSE)

  rows <- vapply(out, nrow, integer(1))

  expect_identical(rows[["main"]], 3L)
  expect_identical(rows[["main_authorships"]], 3L)                 # 2 + 1 + 0
  expect_identical(rows[["main_authorships_institutions"]], 3L)    # 2 + 1 + 0
  expect_identical(rows[["main_topics"]], 3L)                      # 1 + 2 + 0
  expect_identical(rows[["main_counts_by_year"]], 3L)              # 2 + 1 + 0
  expect_identical(rows[["main_referenced_works"]], 3L)            # 2 + 1 + 0
})

test_that("child rows point to the right parent", {
  out <- normalize_nested_data(works(), verbose = FALSE)

  expect_identical(out$main_authorships$parent_row_id, c(1L, 1L, 2L))
  expect_identical(out$main_topics$parent_row_id, c(1L, 2L, 2L))

  # an author's institutions point to the authorship row, not to the work
  expect_identical(out$main_authorships_institutions$parent_row_id, c(1L, 1L, 2L))
  expect_identical(out$main_authorships_institutions$country_code, c("FR", "DE", "FR"))
})

test_that("a record nested in each authorship gets its own one-to-one table", {
  out <- normalize_nested_data(works(), verbose = FALSE)

  expect_identical(out$main_authorships$author_position, c("first", "last", "first"))
  expect_false("author" %in% names(out$main_authorships))   # moved to its table

  author <- out[["main_authorships_author"]]
  expect_identical(author$display_name,
                   c("Alice Martin", "Bob Durand", "Chloe Petit"))
  expect_identical(author$orcid, c("0000-0001", NA, "0000-0003"))  # NULL -> NA
  expect_identical(author$parent_row_id, 1:3)
})

test_that("normalization and expansion agree on what the works contain", {
  df <- works()

  topics <- normalize_nested_data(df, verbose = FALSE)$main_topics
  from_expand <- expand_aligned_lists(df, verbose = FALSE)$topics

  expect_identical(sum(lengths(from_expand)), nrow(topics))
})
