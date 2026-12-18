
<!-- README.md is generated from README.Rmd. Please edit that file -->

# unnestifier

<!-- badges: start -->

[![R-CMD-check](https://github.com/Clement-LVD/unnestifier/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Clement-LVD/unnestifier/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/Clement-LVD/unnestifier/graph/badge.svg)](https://app.codecov.io/gh/Clement-LVD/unnestifier)
[![CRAN
status](https://img.shields.io/badge/CRAN-not%20published-lightgrey.svg)](https://cran.r-project.org/package=unnestifier)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

unnestifier unnests nested R lists and data frames into flat or
relational structured data frames. It uses base R only. Use it on nested
lists such as raw JSON from an API.

## Installation

``` r
# install.packages("pak")
pak::pak("Clement-LVD/unnestifier")
```

## Example

`expand_aligned_lists()` expands nested records that are aligned with
the rows of the input data frame. It recursively turns their fields into
columns while preserving the original number and order of rows.

``` r

library(unnestifier)

# create fake datas : 'ids' holds one record per work, 'authors' holds a collection
works <- list(
  list(id = "W1", ids = list(doi = "10.1/a", pmid = "111"),
       authors = list(list(name = "Ada"), list(name = "Alan"))),
  list(id = "W2", ids = list(doi = NULL, pmid = "222"),
       authors = list(list(name = "Grace")))
)

x <- list_to_df(works)

x
#>   id         ids      authors
#> 1 W1 10.1/a, 111 list(nam....
#> 2 W2   NULL, 222 list(nam....
```

Aligned records become columns. Collections stay list-columns, with
their values untouched. One data frame comes back, with the same rows in
the same order.

`expand_aligned_lists()` expands nested records that are aligned with
the rows of the input data frame. It recursively turns their fields into
columns while preserving the original number and order of rows.

Collections containing multiple elements per row, such as a paper’s
authors or references, remain in list-columns. They are not expanded
based on their length.

To extract these one-to-many collections into separate related data
frames, use `nested_to_tables()` instead.

``` r

expand_aligned_lists(x, verbose = FALSE)
#>   id ids_doi ids_pmid      authors
#> 1 W1  10.1/a      111 list(nam....
#> 2 W2    <NA>      222 list(nam....
```

To get collections as several related tables instead:

``` r

tables <- nested_to_tables(x)
#>   -> extracting `ids` into `main_ids` (2 rows)
#>   -> extracting `authors` into `main_authors` (3 rows)

names(tables)
#> [1] "main"         "main_ids"     "main_authors"

tables$main_authors
#>    name parent_row_id row_id
#> 1   Ada             1      1
#> 2  Alan             1      2
#> 3 Grace             2      3
```

## Main functions

| Function | What it does |
|----|----|
| `list_to_df()` | Converts a list of records into a data frame: scalars become columns, anything else a list-column. |
| `expand_aligned_lists()` | Expands list-columns holding one record per row into columns, recursively. Returns one data frame. |
| `nested_to_tables()` | Extracts nested collections into related data frames linked by `row_id` / `parent_row_id`. Returns a list of data frames. |

`expand_aligned_lists()` can be tuned with `exclude`, `max_depth`,
`max_columns_per_entry`, `rename_collisions` and `drop_empty`; see
`?expand_aligned_lists`.
