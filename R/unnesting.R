
# =============================================================================
# Generic nested-data unnesting
#
# Base R only.
#
# Public functions:
#   list_to_data_frame()
#   expand_aligned_lists()
#   normalize_nested_data()
#
# =============================================================================


# -----------------------------------------------------------------------------
# Internal helpers
# -----------------------------------------------------------------------------
# Make generated names unique against existing names.
.make_unique_names <- function(x, existing) {

  out <- x

  for (i in seq_along(out)) {

    if (!out[i] %in% existing) {
      existing <- c(existing, out[i])
      next
    }

    base <- out[i]
    suffix <- 2L

    repeat {
      candidate <- paste0(base, "_", suffix)

      if (!candidate %in% existing) {
        break
      }

      suffix <- suffix + 1L
    }

    out[i] <- candidate
    existing <- c(existing, candidate)
  }

  out
}

# Identify missing or empty values.

.is_missing_value <- function(x) {

  if (is.null(x) || length(x) == 0L) {
    return(TRUE)
  }

  if (is.data.frame(x)) {
    return(nrow(x) == 0L)
  }

  if (is.atomic(x) && length(x) == 1L) {
    return(is.na(x))
  }

  FALSE
}



# Identify a named record.
.is_named_record <- function(x) {

  is.list(x) &&
    !is.data.frame(x) &&
    length(x) > 0L &&
    !is.null(names(x)) &&
    !anyNA(names(x)) &&
    all(nzchar(names(x))) &&
    !anyDuplicated(names(x))
}


# Identify a one-row data.frame.
.is_one_row_record <- function(x) {

  is.data.frame(x) &&
    nrow(x) == 1L &&
    ncol(x) > 0L &&
    !is.null(names(x)) &&
    !anyNA(names(x)) &&
    all(nzchar(names(x))) &&
    !anyDuplicated(names(x))
}


# Convert a record to a named list.
.as_record_list <- function(x) {

  if (.is_missing_value(x)) {
    return(NULL)
  }

  if (.is_named_record(x)) {
    return(x)
  }

  if (.is_one_row_record(x)) {

    out <- lapply(names(x), function(nm) {

      column <- x[[nm]]

      if (is.list(column)) {
        column[[1L]]
      } else {
        column[1L]
      }

    })

    names(out) <- names(x)

    return(out)
  }

  NULL
}


# Combine compatible scalar values.
# Promotions: logical -> integer -> double -> character.
.combine_scalar_values <- function(values) {

  is_scalar <- vapply(values, function(x) {

    is.null(x) ||
      (
        is.atomic(x) &&
          length(x) == 1L &&
          is.null(dim(x)) &&
          is.null(names(x)) &&
          !is.object(x)
      )

  }, logical(1))

  if (!all(is_scalar)) {
    return(NULL)
  }

  present <- values[!vapply(values, is.null, logical(1))]

  if (!length(present)) {
    return(NULL)
  }

  types <- unique(vapply(present, typeof, character(1)))

  allowed <- c("logical", "integer", "double", "character")

  if (!all(types %in% allowed)) {
    return(NULL)
  }

  target <- if ("character" %in% types) {
    "character"
  } else if ("double" %in% types) {
    "double"
  } else if ("integer" %in% types) {
    "integer"
  } else {
    "logical"
  }

  out <- switch(
    target,
    character = rep(NA_character_, length(values)),
    double = rep(NA_real_, length(values)),
    integer = rep(NA_integer_, length(values)),
    logical = rep(NA, length(values))
  )

  for (i in seq_along(values)) {

    if (is.null(values[[i]])) {
      next
    }

    out[i] <- switch(
      target,
      character = as.character(values[[i]]),
      double = as.double(values[[i]]),
      integer = as.integer(values[[i]]),
      logical = as.logical(values[[i]])
    )
  }

  out
}


# -----------------------------------------------------------------------------
# 1. List of records -> data.frame
# -----------------------------------------------------------------------------


#' Convert a List of Records to a Data Frame
#'
#' @param x A list of named records.
#'
#' @return A data.frame.
#' @export
list_to_data_frame <- function(x) {

  if (!is.list(x) || is.data.frame(x)) {
    stop("`x` must be a list of records.", call. = FALSE)
  }

  n <- length(x)

  if (!n) {
    return(data.frame())
  }

  for (i in seq_len(n)) {

    if (!is.list(x[[i]]) || is.data.frame(x[[i]])) {
      stop("Each record must be a named list.", call. = FALSE)
    }

    nm <- names(x[[i]])

    if (length(x[[i]]) &&
        (
          is.null(nm) ||
            anyNA(nm) ||
            any(!nzchar(nm)) ||
            anyDuplicated(nm)
        )) {
      stop(
        "All variable names must be non-empty and unique.",
        call. = FALSE
      )
    }
  }

  column_names <- unique(unlist(
    lapply(x, names),
    use.names = FALSE
  ))

  if (!length(column_names)) {
    return(data.frame(row.names = seq_len(n)))
  }

  out <- lapply(column_names, function(nm) {

    values <- lapply(x, function(record) {
      record[[nm]]
    })

    simplified <- .combine_scalar_values(values)

    if (!is.null(simplified)) {
      return(simplified)
    }

    I(values)
  })

  names(out) <- column_names

  structure(
    out,
    class = "data.frame",
    row.names = seq_len(n)
  )
}


# -----------------------------------------------------------------------------
# 2. Recursive horizontal expansion
# -----------------------------------------------------------------------------


# Build a recursive expansion plan.
#
# Each field is classified once:
#   scalar : compatible atomic values
#   nested : aligned records
#   list   : everything else
#
# The plan stores the values needed for the construction phase.

# Build an expansion plan from a structural diagnostic.
.plan_record_rows <- function(values, diagnostic, prefix) {

  entries <- list()

  # Index child nodes by parent ID.
  children <- split(
    which(!is.na(diagnostic$parent_id)),
    diagnostic$parent_id[!is.na(diagnostic$parent_id)]
  )

  get_children <- function(node_id) {
    children[[as.character(node_id)]]
  }

  # Extract one field from a record without changing its structure.
  get_field <- function(record, field) {

    if (is.null(record)) {
      return(NULL)
    }

    if (is.data.frame(record)) {
      if (!field %in% names(record)) {
        return(NULL)
      }

      return(record[[field]][1L])
    }

    if (!is.list(record) || is.null(names(record)) ||
        !field %in% names(record)) {
      return(NULL)
    }

    record[[field]]
  }

  visit <- function(node_id, current_values, current_prefix) {

    i <- match(node_id, diagnostic$node_id)

    if (is.na(i) || diagnostic$n_present[i] == 0L) {
      return(invisible(NULL))
    }

    # Singleton wrappers are removed without adding a column.
    if (diagnostic$is_singleton[i]) {

      unwrapped <- lapply(current_values, function(value) {
        if (is.null(value) || !length(value)) {
          NULL
        } else {
          value[[1L]]
        }
      })

      child_ids <- get_children(node_id)

      for (child_id in child_ids) {
        visit(child_id, unwrapped, current_prefix)
      }

      return(invisible(NULL))
    }

    # Records are expanded into their fields.
    if (diagnostic$is_record[i]) {

      child_ids <- get_children(node_id)

      for (child_id in child_ids) {

        j <- match(child_id, diagnostic$node_id)
        field <- diagnostic$name[j]

        field_values <- lapply(
          current_values,
          get_field,
          field = field
        )

        column_name <- paste(current_prefix, field, sep = "_")

        visit(child_id, field_values, column_name)
      }

      return(invisible(NULL))
    }

    # Scalar values become regular columns.
    if (diagnostic$is_scalar[i]) {

      column <- .combine_scalar_values(current_values)

      if (!is.null(column)) {
        entries[[current_prefix]] <<- list(
          kind = "scalar",
          value = column
        )
      } else {
        entries[[current_prefix]] <<- list(
          kind = "list",
          values = current_values
        )
      }

      return(invisible(NULL))
    }

    # Collections, incompatible values and depth limits stay nested.
    entries[[current_prefix]] <<- list(
      kind = "list",
      values = current_values
    )

    invisible(NULL)
  }

  root_id <- diagnostic$node_id[is.na(diagnostic$parent_id)]

  if (length(root_id) && diagnostic$is_record[match(root_id, diagnostic$node_id)]) {
    visit(root_id, values, prefix)
  } else if (length(root_id) &&
             diagnostic$is_singleton[match(root_id, diagnostic$node_id)]) {
    visit(root_id, values, prefix)
  }

  list(
    entries = entries,
    ncol = length(entries)
  )
}

# Build columns from the flat expansion plan.
.build_expansion <- function(plan) {

  lapply(plan$entries, function(entry) {

    if (entry$kind == "scalar") {
      return(entry$value)
    }

    I(entry$values)
  })
}



# Check whether a column contains only missing or empty values.
.is_empty_column <- function(column) {

  if (is.list(column)) {

    return(all(vapply(column, function(x) {

      if (is.null(x) || length(x) == 0L) {
        return(TRUE)
      }

      if (is.atomic(x)) {
        return(all(
          is.na(x) |
            (is.character(x) & !nzchar(x))
        ))
      }

      if (is.list(x)) {
        return(length(x) == 0L)
      }

      if (is.data.frame(x)) {
        return(nrow(x) == 0L)
      }

      FALSE

    }, logical(1))))
  }

  if (is.atomic(column)) {
    return(all(
      is.na(column) |
        (is.character(column) & !nzchar(column))
    ))
  }

  FALSE
}


#' Recursively Expand Aligned Nested Records
#'
#' Expands list-columns containing one record per parent row.
#' Records may be named lists or one-row data.frames.
#'
#' Expansion is recursive and preserves the number and order of rows.
#'
#' @param x A data.frame.
#' @param exclude Names of columns to leave unchanged.
#' @param max_depth Maximum recursive depth.
#' @param max_columns_total Maximum number of output columns.
#' @param max_columns_per_entry Maximum number of columns generated
#'   from one original list-column.
#' @param drop_empty Remove entirely empty columns.
#' @param verbose Print expansion messages.
#' @param rename_collisions If `TRUE`, rename generated columns when their
#'   names collide with existing or other generated columns. If `FALSE`,
#'   keep the original list-column unchanged.
#' @return A data.frame.
#' @export
expand_aligned_lists <- function(
  x,
  exclude = character(),
  max_depth = 10L,
  max_columns_total = 500L,
  max_columns_per_entry = 100L,
  rename_collisions = TRUE,
  drop_empty = TRUE,
  verbose = TRUE
) {

  if (!is.data.frame(x)) {
    stop("`x` must be a data.frame.", call. = FALSE)
  }

  if (!is.logical(rename_collisions) ||
    length(rename_collisions) != 1L ||
    is.na(rename_collisions)) {
  stop("`rename_collisions` must be TRUE or FALSE.", call. = FALSE)
}

  check_limit <- function(value, name) {

    if (length(value) != 1L ||
        !is.numeric(value) ||
        is.na(value) ||
        !is.finite(value) ||
        value < 1 ||
        value != as.integer(value)) {

      stop(
        "`", name, "` must be one positive integer.",
        call. = FALSE
      )
    }
  }

  check_limit(max_depth, "max_depth")
  check_limit(max_columns_total, "max_columns_total")
  check_limit(max_columns_per_entry, "max_columns_per_entry")

  if (!is.character(exclude) || anyNA(exclude)) {
    stop("`exclude` must be a character vector.", call. = FALSE)
  }

  if (!is.logical(drop_empty) ||
      length(drop_empty) != 1L ||
      is.na(drop_empty)) {
    stop("`drop_empty` must be TRUE or FALSE.", call. = FALSE)
  }

  if (!is.logical(verbose) ||
      length(verbose) != 1L ||
      is.na(verbose)) {
    stop("`verbose` must be TRUE or FALSE.", call. = FALSE)
  }

  original_n <- nrow(x)

  if (!original_n || !ncol(x)) {
    return(x)
  }

  # Only original list-columns are considered here.
  # Recursive expansion is already handled by the plan.
  list_cols <- setdiff(
    names(x)[vapply(x, is.list, logical(1))],
    exclude
  )

  for (nm in list_cols) {

    values <- x[[nm]]

    if (length(values) != original_n) {
      next
    }

    # Inspect all entries and validate alignment.
    diagnostic <- .inspect_nested_structure(
  values,
  max_depth = as.integer(max_depth)
)

if (!nrow(diagnostic)) {
  next
}

root <- which(is.na(diagnostic$parent_id))

if (length(root) != 1L ||
    !diagnostic$is_record[root] &&
    !diagnostic$is_singleton[root]) {
  next
}

plan <- .plan_record_rows(
  values,
  diagnostic,
  prefix = nm
)

    if (!plan$ncol) {
      next
    }

    # Per-entry limit.
    if (plan$ncol > max_columns_per_entry) {

      if (verbose) {
        message(
          "=> Keeping `", nm, "` nested: ",
          plan$ncol, " columns exceed max_columns_per_entry (",
          max_columns_per_entry, ")."
        )
      }

      next
    }

    new_names <- names(plan$entries)
existing_names <- setdiff(names(x), nm)

has_collisions <- anyDuplicated(new_names) ||
  any(new_names %in% existing_names)

if (has_collisions) {

  if (!rename_collisions) {

    if (verbose) {  message(  "=> Keeping `", nm,  "` nested: generated column names would collide." )
    }

    next
  }

  new_names <- .make_unique_names( new_names, existing_names )
}

    projected_ncol <- ncol(x) - 1L + plan$ncol

    # Global limit.
    if (projected_ncol > max_columns_total) {

      if (verbose) {
        message(
          "=> Keeping `", nm, "` nested: projected table would have ",
          projected_ncol, " columns (max_columns_total = ",
          max_columns_total, ")."
        )
      }

      next
    }

    # Build only after complete validation.
    expanded <- .build_expansion(plan)

    names(expanded) <- new_names

    if (!all(vapply(expanded, length, integer(1)) == original_n)) {
      stop("Internal error: invalid expansion length.", call. = FALSE)
    }

    if (verbose) { message( "=> Expanding `", nm, "` into ", plan$ncol, " column(s) (total: ", projected_ncol, ")." ) }

    old_names <- names(x)

    for (new_name in new_names) { x[[new_name]] <- expanded[[new_name]] }

    x[[nm]] <- NULL

  # Insert generated columns where the original column was located.
desired_names <- unlist(lapply(old_names, function(old) {

  if (old == nm) new_names else old

}), use.names = FALSE)

x <- x[desired_names]
  }

  if (drop_empty && ncol(x)) {

    empty <- names(x)[vapply(
      x,
      .is_empty_column,
      logical(1)
    )]

    if (length(empty)) {

      if (verbose) {
        message(
          "=> Removing ", length(empty),
          " empty column(s): ",
          paste(empty, collapse = ", ")
        )
      }

      x[empty] <- NULL
    }
  }

  if (nrow(x) != original_n) {
    stop("Internal error: row count changed.", call. = FALSE)
  }

  x
}


# -----------------------------------------------------------------------------
# 3. Recursive relational normalization
# -----------------------------------------------------------------------------


# Convert one nested value into a collection of records.
#
# NULL return: unsupported structure.
# list() return: valid but empty collection.

.records_from_value <- function(x) {

  if (.is_missing_value(x)) {
    return(list())
  }

  # One record.
  record <- .as_record_list(x)

  if (!is.null(record)) {
    return(list(record))
  }

  # Multi-row data.frame: one record per row.
  if (is.data.frame(x)) {

    if (nrow(x) == 0L) {
      return(list())
    }

    return(lapply(seq_len(nrow(x)), function(i) {

      out <- lapply(names(x), function(nm) {

        column <- x[[nm]]

        if (is.list(column)) {
          column[[i]]
        } else {
          column[i]
        }

      })

      names(out) <- names(x)
      out
    }))
  }

  # Atomic collection: one value per child row.
  if (is.atomic(x) && is.null(dim(x))) {

    return(lapply(as.list(x), function(value) {
      list(value = value)
    }))
  }

  if (!is.list(x)) {
    return(NULL)
  }

  # Collection of records.
  records <- lapply(x, .as_record_list)

  valid_records <- vapply(seq_along(x), function(i) {

    .is_missing_value(x[[i]]) ||
      !is.null(records[[i]])

  }, logical(1))

  if (all(valid_records)) {
    return(Filter(Negate(is.null), records))
  }

  # Collection of scalar values.
  valid_scalars <- vapply(x, function(value) {

    .is_missing_value(value) ||
      (
        is.atomic(value) &&
          length(value) == 1L &&
          is.null(dim(value))
      )

  }, logical(1))

  if (all(valid_scalars)) {

    return(lapply(x, function(value) {
      list(value = value)
    }))
  }

  # Do not silently discard unsupported structures.
  NULL
}


#' Normalize Nested Data into Related Tables
#'
#' Recursively extracts nested collections into related data.frames.
#' Each child table contains an identifier referencing its immediate parent.
#'
#' @param x A data.frame.
#' @param id_col Name of the row identifier column.
#' @param parent_col Name of the parent identifier column.
#' @param exclude Names of list-columns to leave unchanged.
#'
#' @return A named list of related data.frames.
#' @export
normalize_nested_data <- function(
    x,
    id_col = "row_id",
    parent_col = "parent_row_id",
    exclude = character()
) {

  if (!is.data.frame(x)) {
    stop("`x` must be a data.frame.", call. = FALSE)
  }

  if (!is.character(id_col) ||
      length(id_col) != 1L ||
      is.na(id_col) ||
      !nzchar(id_col) ||
      !is.character(parent_col) ||
      length(parent_col) != 1L ||
      is.na(parent_col) ||
      !nzchar(parent_col) ||
      identical(id_col, parent_col)) {

    stop("Invalid identifier column names.", call. = FALSE)
  }

  if (any(c(id_col, parent_col) %in% names(x))) {
    stop("Reserved ID column already exists.", call. = FALSE)
  }

  if (!is.character(exclude) || anyNA(exclude)) {
    stop("`exclude` must be a character vector.", call. = FALSE)
  }

  x[[id_col]] <- seq_len(nrow(x))

  normalize_table <- function(data, table_name) {

    list_cols <- setdiff(
      names(data)[vapply(data, is.list, logical(1))],
      exclude
    )

    children <- list()

    for (nm in list_cols) {

      extracted <- lapply(
        data[[nm]],
        .records_from_value
      )

      # Keep unsupported structures unchanged.
      if (any(vapply(extracted, is.null, logical(1)))) {
        next
      }

      counts <- lengths(extracted)

      if (!sum(counts)) {
        next
      }

      records <- unlist(extracted, recursive = FALSE)

      parents <- rep(
        seq_along(extracted),
        counts
      )

      child <- list_to_data_frame(records)

      if (any(c(id_col, parent_col) %in% names(child))) {
        stop(
          "Reserved identifier name found in nested field `",
          nm, "`.",
          call. = FALSE
        )
      }

      child[[parent_col]] <- data[[id_col]][parents]
      child[[id_col]] <- seq_len(nrow(child))

      data[[nm]] <- NULL

      child_name <- paste(table_name, nm, sep = "_")

      children <- c(
        children,
        normalize_table(child, child_name)
      )
    }

    out <- c(list(data), children)

    names(out)[1L] <- table_name

return(out)
  }

  normalize_table(x, "main")
}
