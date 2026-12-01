# =============================================================================
# (d) Relational normalization (base R): extracts nested collections into
#     related tables. Independent from the expansion; depends only on
#     utils-nested.R.
# =============================================================================

# Row `i` of a data.frame as a named list.
.row_record <- function(x, i = 1L) {
  stats::setNames(lapply(names(x), function(f) .get_field(x, f, i)), names(x))
}

# Record as a named list, or NULL.
.as_record <- function(x) {
  if (!.is_record(x)) {
    return(NULL)
  }
  if (is.data.frame(x)) .row_record(x) else x
}

# Convert one nested value into a list of records.
# list() = valid but empty; NULL = unsupported structure.
.records_from_value <- function(x) {

  if (.is_missing(x)) {
    return(list())
  }

  record <- .as_record(x)
  if (!is.null(record)) {
    return(list(record))
  }

  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), .row_record, x = x))
  }

  # Atomic collection: one row per value. Classed scalars are leaves.
  if (is.atomic(x) && is.null(dim(x))) {
    if (is.object(x) && length(x) == 1L) {
      return(NULL)
    }
    return(lapply(as.list(x), function(v) list(value = v)))
  }

  if (!is.list(x)) {
    return(NULL)
  }

  miss <- vapply(x, .is_missing, NA)
  records <- lapply(unname(x), .as_record)

  if (all(miss | !vapply(records, is.null, NA))) {
    return(Filter(Negate(is.null), records))
  }

  if (all(miss | vapply(x, .is_scalar, NA))) {
    return(lapply(unname(x), function(v) list(value = v)))
  }

  NULL
}


#' Normalize Nested Data into Related Tables
#'
#' Recursively extracts nested collections into related data.frames. Each
#' child table holds an identifier referencing its immediate parent.
#' List-columns whose structure is not supported are left unchanged.
#'
#' This function does not use the structural diagnostic of the expansion: that
#' diagnostic deliberately stops at collections and flags mixed row shapes
#' (e.g. one-row and multi-row data.frames) as incompatible, which this
#' function accepts.
#'
#' @param x A data.frame.
#' @param id_col Name of the row identifier column.
#' @param parent_col Name of the parent identifier column.
#' @param exclude Names of list-columns to leave unchanged.
#' @param verbose Print a message for every extracted table.
#' @return A named list of related data.frames.
#' @export
normalize_nested_data <- function(
  x,
  id_col = "row_id",
  parent_col = "parent_row_id",
  exclude = character(),
  verbose = TRUE
) {

  .check_df(x)

  if (!is.character(id_col) || length(id_col) != 1L || is.na(id_col) ||
      !nzchar(id_col) || !is.character(parent_col) ||
      length(parent_col) != 1L || is.na(parent_col) || !nzchar(parent_col) ||
      identical(id_col, parent_col)) {
    stop("Invalid identifier column names.", call. = FALSE)
  }

  if (any(c(id_col, parent_col) %in% names(x))) {
    stop("Reserved ID column already exists.", call. = FALSE)
  }

  .check_strings(exclude, "exclude")
  .check_flag(verbose, "verbose")

  x[[id_col]] <- seq_len(nrow(x))

  normalize_table <- function(data, table_name, depth = 0L) {

    if (depth > 20L) {
      stop("Maximum recursion depth exceeded at table `", table_name, "`.",
           call. = FALSE)
    }

    children <- list()

    for (nm in .list_columns(data, exclude)) {

      extracted <- lapply(data[[nm]], .records_from_value)
      counts <- lengths(extracted)

      # Unsupported structures and empty columns stay unchanged.
      if (any(vapply(extracted, is.null, NA)) || !sum(counts)) {
        next
      }

      child <- list_to_data_frame(unlist(extracted, recursive = FALSE))

      if (any(c(id_col, parent_col) %in% names(child))) {
        stop("Reserved identifier name found in nested field `", nm, "`.",
             call. = FALSE)
      }

      child[[parent_col]] <- data[[id_col]][rep(seq_along(extracted), counts)]
      child[[id_col]] <- seq_len(nrow(child))
      data[[nm]] <- NULL

      child_name <- paste(table_name, nm, sep = "_")

      if (verbose) {
        message("  -> extracting `", nm, "` into `", child_name,
                "` (", nrow(child), " rows)")
      }

      children <- c(children, normalize_table(child, child_name, depth + 1L))
    }

    c(stats::setNames(list(data), table_name), children)
  }

  normalize_table(x, "main")
}
