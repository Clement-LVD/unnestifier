
<!-- README.md is generated from README.Rmd. Please edit that file -->

# unnestifier

<!-- badges: start -->

<!-- badges: end -->

unnestifier provides lightweight tools to convert nested R lists and
data frames into flat or relational data structures.

It uses base R only.

## Installation

You can install the development version from GitHub:

``` r

# install.packages("pak")
pak::pak("Clement-LVD/unnestifier")
```

## Examples

``` r
library(unnestifier)

x <- data.frame(id = 1:3)

x$metadata <- list(
  list(name = "Ada", city = "London"),
  list(name = "Alan", city = "Manchester"),
  list(name = "Grace", city = "New York")
)

# Convert aligned nested records into columns
expand_aligned_lists(x)
#> => Expanding `metadata` into 2 column(s) (total: 3).
#>   id metadata_name metadata_city
#> 1  1           Ada        London
#> 2  2          Alan    Manchester
#> 3  3         Grace      New York
```

## Main functions

`list_to_data_frame()`: converts a list of records into a data frame.

`expand_aligned_lists()`: recursively expands aligned nested records
into columns while preserving the number and order of rows.

`normalize_nested_data()`: extracts nested collections into related data
frames.
