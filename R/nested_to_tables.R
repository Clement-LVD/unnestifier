# One nested value as a list of records: list() = empty, NULL = unsupported.
.records <- function(x) {
  if (.is_missing(x)) return(list())
  if (.is_record(x)) return(list(.as_record(1L, x)))
  if (is.data.frame(x)) return(lapply(seq_len(nrow(x)), .as_record, x = x))
  as_values <- function(v) lapply(unname(as.list(v)), function(e) list(value = e))
  if (is.atomic(x)) {
    if (!is.null(dim(x)) || (is.object(x) && length(x) == 1L)) return(NULL)
    return(as_values(x))
  }
  if (!is.list(x)) return(NULL)
  present <- unname(x[!vapply(x, .is_missing, NA)])
  if (all(vapply(present, .is_record, NA))) return(lapply(present, .as_record, i = 1L))
  if (all(vapply(present, function(v) is.atomic(v) && length(v) == 1L, NA))) as_values(x)
}

#' Normalize Nested Data into Related Tables
#'
#' Recursively extracts nested collections into related data.frames. Each child
#' table references its immediate parent. Unsupported list-columns are left
#' unchanged.
#'
#' @param x A data.frame.
#' @param id_col Name of the row identifier column.
#' @param parent_col Name of the parent identifier column.
#' @param exclude Names of list-columns to leave unchanged.
#' @param verbose Print a message for every extracted table.
#' @return A named list of related data.frames.
#' @export
nested_to_tables <- function(x, id_col = "row_id",
                                  parent_col = "parent_row_id",
                                  exclude = character(), verbose = TRUE) {
  .need(is.data.frame(x), "`x` must be a data.frame.")
  ids <- c(id_col, parent_col)
  .need(is.character(ids) && length(ids) == 2L && .valid_names(ids),
        "Invalid identifier column names.")
  .need(!any(ids %in% names(x)), "Reserved ID column already exists.")
  .need(is.character(exclude) && !anyNA(exclude), "`exclude` must be a character vector.")
  .need(.is_flag(verbose), "`verbose` must be TRUE or FALSE.")

  class(x) <- setdiff(class(x), "data.table")
  x[[id_col]] <- seq_len(nrow(x))

  walk <- function(data, table_name) {
    children <- list()
    for (nm in .list_columns(data, exclude)) {
      found <- lapply(data[[nm]], .records)
      counts <- lengths(found)
      if (any(vapply(found, is.null, NA)) || !sum(counts)) next

      child <- list_to_data_frame(unlist(found, recursive = FALSE, use.names = FALSE))
      .need(!any(ids %in% names(child)),
            "Reserved identifier name found in nested field `", nm, "`.")
      child[[parent_col]] <- rep(data[[id_col]], counts)
      child[[id_col]] <- seq_len(nrow(child))
      data[[nm]] <- NULL

      child_name <- paste(table_name, nm, sep = "_")
      if (verbose) {
        cat("  -> extracting `", nm, "` into `", child_name, "` (",
            nrow(child), " rows)\n", sep = "")
      }
      children <- c(children, walk(child, child_name))
    }
    c(stats::setNames(list(data), table_name), children)
  }

  out <- walk(x, "main")
  # e.g. column `a_b` and field `b` of `a` would give the same table name
  names(out) <- make.unique(names(out), sep = "_")
  out
}
