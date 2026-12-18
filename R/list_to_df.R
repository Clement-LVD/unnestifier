
#' Convert a list of records to a data.frame
#'
#' @param x `list` of named records.
#' @return Return a `data.frame` - Compatible scalars become atomic columns, everything
#'   else becomes a list-column.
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
