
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

Hereafter a raw API-like `list` turned into a nested `data.frame`.

``` r
library(unnestifier)
# create fake datas : 'ids' holds one record per work, 'authors' holds a collection
works <- list(
  list(id = "W1", ids = list(doi = "10.1/a", pmid = "111"),
       authors = list(list(name = "Ada"), list(name = "Alan"))),
  list(id = "W2", ids = list(doi = NULL, pmid = "222"),
       authors = list(list(name = "Grace")))
)

x <- list_to_data_frame(works)

x
#>   id         ids      authors
#> 1 W1 10.1/a, 111 list(nam....
#> 2 W2   NULL, 222 list(nam....
```

Aligned records become columns. Collections stay list-columns, with
their values untouched. One data frame comes back, with the same rows in
the same order. In order to completely unnest it and get a flat
data.frame, `use expand_aligned_lists()`.

``` r

expand_aligned_lists(x, verbose = FALSE)
#>   id ids_doi ids_pmid      authors
#> 1 W1  10.1/a      111 list(nam....
#> 2 W2    <NA>      222 list(nam....
```

To get collections as several related tables instead:

``` r

tables <- normalize_nested_data(x)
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

Hereafter a real-life example.

``` r

url <- "https://api.openalex.org/works/W2741809807"

raw_work <- tryCatch(jsonlite::fromJSON( url,  simplifyVector = FALSE ),
    error = function(e) skip("OpenAlex API is unavailable")   )

  # Convert the raw record into a one-row data frame.
oa <- list_to_data_frame(list(raw_work))

results <- expand_aligned_lists(oa, verbose = FALSE)
```

## Main functions

| Function | What it does |
|----|----|
| `list_to_data_frame()` | Converts a list of records into a data frame: scalars become columns, anything else a list-column. |
| `expand_aligned_lists()` | Expands list-columns holding one record per row into columns, recursively. Returns one data frame. |
| `normalize_nested_data()` | Extracts nested collections into related data frames linked by `row_id` / `parent_row_id`. Returns a list of data frames. |

`expand_aligned_lists()` can be tuned with `exclude`, `max_depth`,
`max_columns_per_entry`, `rename_collisions` and `drop_empty`; see
`?expand_aligned_lists`.
