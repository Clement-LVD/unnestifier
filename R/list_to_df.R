
#' Convert a List of Records to a Data Frame
#'
#' Converts a list of named records into a data frame. Each element of `x`
#' represents one row, and fields are matched by name across records.
#'
#' Compatible scalar values are combined into atomic columns, with common
#' types promoted when necessary. Missing fields are represented by `NA`.
#' Values that cannot be safely combined remain in list-columns.
#'
#' @param x A list of named lists, with one element per record.
#'   Records may contain different fields or be empty. Field names
#'   must be non-empty and unique within each record.
#'
#' @return A data frame with one row per input record. Compatible
#'   scalar fields become atomic columns; other values are preserved
#'   in list-columns.
#'
#' @examples
#' records <- list(
#'   list(id = 1L, name = "Ada", tags = c("math", "logic")),
#'   list(id = 2L, name = "Alan", tags = "computing")
#' )
#'
#' x <- list_to_df(records)
#' x
#'
#' @export
list_to_df <- function(x) {
  .need(is.list(x) && !is.data.frame(x) &&
          all(vapply(x, function(r) is.list(r) && !is.data.frame(r), NA)),
        "`x` must be a list of records.")
  .need(all(vapply(x, function(r) !length(r) || .valid_names(names(r)), NA)),
        "All variable names must be non-empty and unique.")
  n <- length(x)
  if (!n) return(data.frame())
  .data_frame(lapply(.pivot(x, seq_len(n), n), .simplify), n)
}
