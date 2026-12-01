# Mini realistic dataset: three "works" shaped like a raw API response
# (what jsonlite::fromJSON(..., simplifyVector = FALSE) would return).
# Plain base R, no dependency.
#
#   W1: complete. Two authors, one with two institutions, one without ORCID.
#   W2: partial. Missing DOI/PMID, one author without institution or country.
#   W3: sparse. No location, no authors, no topics, no abstract.
#
# Deliberate traps:
#   * `orcid = NULL` and `doi = NULL` are present but empty.
#   * `issn` is a vector in W1 and a single string in W2 (not a clean scalar).
#   * `abstract_inverted_index` is a named list whose names are words, so it
#     looks like a record with a different set of fields in every work.
make_works <- function() {

  list(

    # ---- W1 ----------------------------------------------------------------
    list(
      id = "W1",
      doi = "10.1/a",
      title = "Open science in practice",
      publication_year = 2023L,
      ids = list(openalex = "W1", doi = "10.1/a", pmid = "111"),
      primary_location = list(
        is_oa = TRUE,
        source = list(
          id = "S1",
          display_name = "Journal of Open Things",
          issn = c("1111-1111", "2222-2222"),
          is_oa = TRUE
        )
      ),
      open_access = list(is_oa = TRUE, oa_status = "gold"),
      authorships = list(
        list(
          author_position = "first",
          author = list(id = "A1", display_name = "Alice Martin",
                        orcid = "0000-0001"),
          institutions = list(
            list(id = "I1", ror = "ror-aaa", country_code = "FR"),
            list(id = "I2", ror = "ror-bbb", country_code = "DE")
          ),
          countries = c("FR", "DE")
        ),
        list(
          author_position = "last",
          author = list(id = "A2", display_name = "Bob Durand", orcid = NULL),
          institutions = list(
            list(id = "I1", ror = "ror-aaa", country_code = "FR")
          ),
          countries = "FR"
        )
      ),
      topics = list(
        list(id = "T1", display_name = "Open science", score = 0.98)
      ),
      referenced_works = c("W9", "W8"),
      counts_by_year = list(
        list(year = 2024L, cited_by_count = 3L),
        list(year = 2023L, cited_by_count = 1L)
      ),
      abstract_inverted_index = list(Open = 0L, science = 1L, matters = 2L)
    ),

    # ---- W2 ----------------------------------------------------------------
    list(
      id = "W2",
      doi = NULL,
      title = "Data sharing habits",
      publication_year = 2024L,
      ids = list(openalex = "W2", doi = NULL, pmid = NULL),
      primary_location = list(
        is_oa = FALSE,
        source = list(
          id = "S2",
          display_name = "Revue Ouverte",
          issn = "3333-3333",
          is_oa = FALSE
        )
      ),
      open_access = list(is_oa = FALSE, oa_status = "closed"),
      authorships = list(
        list(
          author_position = "first",
          author = list(id = "A3", display_name = "Chloe Petit",
                        orcid = "0000-0003"),
          institutions = list(),
          countries = character()
        )
      ),
      topics = list(
        list(id = "T1", display_name = "Open science", score = 0.80),
        list(id = "T2", display_name = "Data management", score = 0.55)
      ),
      referenced_works = "W7",
      counts_by_year = list(
        list(year = 2024L, cited_by_count = 2L)
      ),
      abstract_inverted_index = list(Science = 0L, matters = 1L, too = 2L)
    ),

    # ---- W3 ----------------------------------------------------------------
    list(
      id = "W3",
      doi = NULL,
      title = "Untitled",
      publication_year = NA_integer_,
      ids = list(openalex = "W3"),
      primary_location = NULL,
      open_access = list(is_oa = FALSE, oa_status = "closed"),
      authorships = list(),
      topics = list(),
      referenced_works = character(),
      counts_by_year = list(),
      abstract_inverted_index = NULL
    )
  )
}
