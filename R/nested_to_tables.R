# NULL and empty values represent empty collections.
.records <- function(x) {
  if (.is_missing(x)) return(list())

  if (.is_record(x)) return(list(.as_record(1L, x)))

  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), .as_record, x = x))
  }

  as_values <- function(v) {
    lapply(unname(as.list(v)), function(e) {
      list(value = if (is.null(e)) NA else e)
    })
  }

  if (is.atomic(x)) {
    if (!is.null(dim(x)) || (is.object(x) && length(x) == 1L)) {
      return(NULL)
    }
    return(as_values(x))
  }

  if (!is.list(x)) return(NULL)

  present <- unname(x[!vapply(x, .is_missing, NA)])

  if (length(present) && all(vapply(present, .is_record, NA))) {
    return(lapply(x, function(v) {
      if (.is_missing(v)) list() else .as_record(1L, v)
    }))
  }

  if (all(vapply(present, function(v) {
    is.atomic(v) && length(v) == 1L
  }, NA))) {
    return(as_values(x))
  }
}

#' Normalize Nested Data into Related Tables
#'
#' Recursively extracts nested collections from a data frame into
#' separate related data frames.
#'
#' Each extracted table represents a collection found in a list-column.
#' Child tables contain an identifier linking each row to its immediate
#' parent row. Nested collections are extracted recursively.
#'
#' Named records become columns in the corresponding child table.
#' Atomic vectors are converted into records with a `value` column.
#' Unsupported or incompatible structures remain in their original
#' list-columns.
#'
#' Tables are named from their position in the nested structure,
#' starting with `main` for the input data frame.
#'
#' @param x A data frame to normalize.
#' @param id_col Name of the identifier column generated for each table.
#' @param parent_col Name of the column linking child rows to their
#'   immediate parent rows.
#' @param exclude Character vector of list-column names to leave unchanged
#'   during extraction.
#' @param verbose If `TRUE`, prints a message for each extracted table.
#'
#' @return A named list of related data frames. The first element,
#'   `main`, contains the original data at the top level, with generated
#'   row identifiers. Child tables contain their own row identifiers
#'   and parent identifiers.
#'
#' @examples
#' x <- list_to_df(list(
#'   list(id = 1L, authors = list(
#'     list(name = "Ada"),
#'     list(name = "Alan")
#'   )),
#'   list(id = 2L, authors = list(
#'     list(name = "Grace")
#'   ))
#' ))
#'
#' tables <- nested_to_tables(x, verbose = FALSE)
#'
#' tables$main
#' tables$main_authors
#'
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
  excluded <- names(x) %in% exclude
  names(x) <- .make_unique_names(names(x))
  exclude_top <- names(x)[excluded]

  .need(.is_flag(verbose), "`verbose` must be TRUE or FALSE.")

  class(x) <- setdiff(class(x), "data.table")
  x[[id_col]] <- seq_len(nrow(x))

  walk <- function(data, table_name, skip = exclude) {
    children <- list()
    for (nm in .list_columns(data, skip)) {
      found <- lapply(data[[nm]], .records)
      counts <- lengths(found)
      if (any(vapply(found, is.null, NA)) || !sum(counts)) next

      child <- list_to_df(unlist(found, recursive = FALSE, use.names = FALSE))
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
    c(structure(list(data), names = table_name), children)
  }

  out <- walk(x, "main", exclude_top)
  # e.g. column `a_b` and field `b` of `a` would give the same table name
  names(out) <- make.unique(names(out), sep = "_")
  out
}
