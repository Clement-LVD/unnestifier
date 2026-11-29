#' Inspect Nested Values in a List-Column
#'
#' Recursively identifies records, singleton wrappers, collections and
#' scalar values in a list-column without modifying or materializing
#' the input.
#'
#' @param x A list-column represented as a list, with one element per
#'   parent row. Elements may be named lists, one-row data frames,
#'   atomic scalars or unnamed collections. A data frame itself is
#'   not accepted as input.
#' @param max_depth Maximum depth at which records and singleton wrappers
#'   can be recursively expanded. Values at greater depths are still
#'   classified, but nested structures are preserved.
#'
#' @return A data frame containing one row per inspected structural node,
#'   in depth-first order.
#'
#'   \code{node_id} and \code{parent_id} identify the structural hierarchy.
#'   \code{name} stores the immediate field name, while \code{path} and
#'   \code{parent} provide readable field paths.
#'
#'   Logical columns identify records, singleton wrappers, collections,
#'   scalar values, incompatible structures and depth limits.
#'   \code{n_present} and \code{n_missing} count the available values.
#'   \code{min_length} and \code{max_length} describe their minimum
#'   and maximum lengths.
#'
#' @details
#' Named lists and one-row data frames are treated as records.
#' Unnamed lists containing one element are treated as singleton
#' wrappers and inspected recursively.
#' Unnamed lists and atomic vectors containing multiple elements
#' are treated as collections and are not recursively expanded.
#' Atomic scalars are identified for later materialization.
#'
#' NULL values, zero-length values, zero-row data frames and scalar
#' NA values are treated as missing. Missing values do not prevent
#' fields from being identified in other records.
#'
#' Each structural level receives its own node identifier.
#' Consequently, paths may repeat when singleton wrappers are removed;
#' \code{node_id} and \code{parent_id} should be used to navigate
#' the structure.
#' 
#' The depth limit does not prevent scalar or collection classification.
#' A node can therefore be both a record or singleton and a depth limit.
#' 
#' @examples
#' unnestifier:::.inspect_nested_structure(list(list(id = 1L), list(id = 2L)))
#'
#' @keywords internal
.inspect_nested_structure <- function(x, max_depth = 10L) {

  if (!is.list(x) || is.data.frame(x)) {
    stop("`x` must be a list-column.", call. = FALSE)
  }

  if (!is.numeric(max_depth) || length(max_depth) != 1L ||
      is.na(max_depth) || !is.finite(max_depth) ||
      max_depth < 1 || max_depth != floor(max_depth) ||
      max_depth > .Machine$integer.max) {
    stop("`max_depth` must be a positive integer.", call. = FALSE)
  }

  max_depth <- as.integer(max_depth)

  if (!length(x)) {
    return(data.frame(
      node_id = integer(),
      parent_id = integer(),
      name = character(),
      path = character(),
      parent = character(),
      depth = integer(),
      is_record = logical(),
      is_singleton = logical(),
      is_collection = logical(),
      is_scalar = logical(),
      is_incompatible = logical(),
      is_depth_limit = logical(),
      n_present = integer(),
      n_missing = integer(),
      min_length = integer(),
      max_length = integer()
    ))
  }

  rows <- list()

  is_missing <- function(z) {
    if (is.data.frame(z)) {
      return(nrow(z) == 0L)
    }

    !length(z) ||
      (is.atomic(z) && length(z) == 1L && is.na(z))
  }

  is_record <- function(z) {

   if (is.data.frame(z)) {
  nm <- names(z)

  return(
    nrow(z) == 1L &&
      ncol(z) > 0L &&
      !is.null(nm) &&
      all(!is.na(nm) & nzchar(nm)) &&
      !anyDuplicated(nm)
  )
}

    if (!is.list(z) || !is.null(dim(z))) {
      return(FALSE)
    }

    nm <- names(z)

    !is.null(nm) &&
      all(!is.na(nm) & nzchar(nm)) &&
      !anyDuplicated(nm)
  }

  is_unnamed_container <- function(z) {

    if (is.data.frame(z) || !is.null(dim(z))) {
      return(FALSE)
    }

    if (is.list(z)) {
      nm <- names(z)

      return(
        is.null(nm) ||
          all(is.na(nm) | !nzchar(nm))
      )
    }

    if (is.atomic(z) && length(z) > 1L) {
      nm <- names(z)

      return(
        is.null(nm) ||
          all(is.na(nm) | !nzchar(nm))
      )
    }

    FALSE
  }

  get_field <- function(z, field) {

    if (!(field %in% names(z))) {
      return(NULL)
    }

    if (is.data.frame(z)) {
      z[[field]][1L]
    } else {
      z[[field]]
    }
  }

  add_row <- function(
    name, path, parent, depth, parent_id,
    is_record = FALSE,
    is_singleton = FALSE,
    is_collection = FALSE,
    is_scalar = FALSE,
    is_incompatible = FALSE,
    is_depth_limit = FALSE,
    n_present = 0L,
    n_missing = 0L,
    min_length = NA_integer_,
    max_length = NA_integer_
  ) {

    node_id <- length(rows) + 1L

    rows[[node_id]] <<- list(
      node_id = node_id,
      parent_id = parent_id,
      name = name,
      path = path,
      parent = parent,
      depth = depth,
      is_record = is_record,
      is_singleton = is_singleton,
      is_collection = is_collection,
      is_scalar = is_scalar,
      is_incompatible = is_incompatible,
      is_depth_limit = is_depth_limit,
      n_present = n_present,
      n_missing = n_missing,
      min_length = min_length,
      max_length = max_length
    )

    node_id
  }

  inspect <- function(
    values,
    name = NA_character_,
    path = "",
    parent = NA_character_,
    depth = 1L,
    parent_id = NA_integer_
  ) {

    missing <- vapply(values, is_missing, logical(1))
    present <- values[!missing]

    np <- length(present)
    nm <- length(values) - np

    if (!np) {
      add_row(
        name, path, parent, depth, parent_id,
        n_missing = nm
      )

      return(invisible(NULL))
    }

    lens <- lengths(present)
    min_len <- min(lens)
    max_len <- max(lens)

     records <- vapply(present, is_record, logical(1))

    if (all(records)) {

  depth_limit <- depth > max_depth

  node_id <- add_row(
    name, path, parent, depth, parent_id,
    is_record = TRUE,
    is_depth_limit = depth_limit,
    n_present = np,
    n_missing = nm,
    min_length = min_len,
    max_length = max_len
  )

  if (depth_limit) {
    return(invisible(NULL))
  }

  fields <- unique(unlist(
    lapply(present, names),
    use.names = FALSE
  ))

  for (field in fields) {

    field_values <- lapply(seq_along(values), function(i) {
      if (missing[i]) {
        NULL
      } else {
        get_field(values[[i]], field)
      }
    })

    field_path <- if (nzchar(path)) {
      paste(path, field, sep = ".")
    } else {
      field
    }

    inspect(
      field_values,
      name = field,
      path = field_path,
      parent = path,
      depth = depth + 1L,
      parent_id = node_id
    )
  }

  return(invisible(NULL))
}

    unnamed <- vapply(
      present,
      is_unnamed_container,
      logical(1)
    )

  if (all(unnamed)) {

  singleton <- max_len == 1L
  depth_limit <- singleton && depth > max_depth

  node_id <- add_row(
    name, path, parent, depth, parent_id,
    is_singleton = singleton,
    is_collection = !singleton,
    is_depth_limit = depth_limit,
    n_present = np,
    n_missing = nm,
    min_length = min_len,
    max_length = max_len
  )

  if (singleton && !depth_limit) {

    unwrapped <- lapply(seq_along(values), function(i) {
      if (missing[i]) {
        NULL
      } else {
        values[[i]][[1L]]
      }
    })

    inspect(
      unwrapped,
      name = name,
      path = path,
      parent = path,
      depth = depth + 1L,
      parent_id = node_id
    )
  }

  return(invisible(NULL))
}

    scalar <- vapply(
      present,
      function(z) {
        is.atomic(z) &&
          is.null(dim(z)) &&
          length(z) == 1L
      },
      logical(1)
    )

    if (all(scalar)) {

      add_row(
        name, path, parent, depth, parent_id,
        is_scalar = TRUE,
        n_present = np,
        n_missing = nm,
        min_length = 1L,
        max_length = 1L
      )

    } else {

      add_row(
        name, path, parent, depth, parent_id,
        is_incompatible = TRUE,
        n_present = np,
        n_missing = nm,
        min_length = min_len,
        max_length = max_len
      )
    }
  }

  inspect(x)

  out <- data.frame(
    node_id = vapply(rows, `[[`, integer(1), "node_id"),
    parent_id = vapply(rows, `[[`, integer(1), "parent_id"),
    name = vapply(rows, `[[`, character(1), "name"),
    path = vapply(rows, `[[`, character(1), "path"),
    parent = vapply(rows, `[[`, character(1), "parent"),
    depth = vapply(rows, `[[`, integer(1), "depth"),
    is_record = vapply(rows, `[[`, logical(1), "is_record"),
    is_singleton = vapply(rows, `[[`, logical(1), "is_singleton"),
    is_collection = vapply(rows, `[[`, logical(1), "is_collection"),
    is_scalar = vapply(rows, `[[`, logical(1), "is_scalar"),
    is_incompatible = vapply(rows, `[[`, logical(1), "is_incompatible"),
    is_depth_limit = vapply(rows, `[[`, logical(1), "is_depth_limit"),
    n_present = vapply(rows, `[[`, integer(1), "n_present"),
    n_missing = vapply(rows, `[[`, integer(1), "n_missing"),
    min_length = vapply(rows, `[[`, integer(1), "min_length"),
    max_length = vapply(rows, `[[`, integer(1), "max_length"),
    stringsAsFactors = FALSE
  )

  rownames(out) <- NULL
  out
}