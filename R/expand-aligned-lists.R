# =============================================================================
# (b) Horizontal expansion of aligned list-columns (base R).
#     Depends on utils-nested.R and inspect-nested-structure.R.
# =============================================================================

# Output columns of an expansion, read from the inspector's diagnostic.
# Records add their field name to the column name; singleton wrappers add
# nothing. Parents always precede children, so one pass is enough.
.plan_columns <- function(d, prefix) {

  col_name <- character(nrow(d))
  col_name[1L] <- prefix

  for (i in seq_len(nrow(d))[-1L]) {
    p <- d$parent_id[i]
    col_name[i] <- if (d$is_record[p]) {
      paste(col_name[p], d$name[i], sep = "_")
    } else {
      col_name[p]
    }
  }

  expanded <- (d$is_record | d$is_singleton) & !d$is_depth_limit
  nodes <- which(!expanded)

  list(nodes = nodes, names = col_name[nodes])
}

# Materialize columns from the values stored by the inspector: an atomic
# column when the values are compatible scalars, a list-column otherwise.
.build_columns <- function(d, nodes) {

  store <- attr(d, "values")

  lapply(nodes, function(i) {
    column <- .combine_scalars(store[[i]])
    if (is.null(column)) I(store[[i]]) else column
  })
}

# Make generated names unique against `existing` and against each other.
.make_unique_names <- function(x, existing) {
  for (i in seq_along(x)) {
    base <- x[i]
    k <- 1L
    while (x[i] %in% existing) {
      k <- k + 1L
      x[i] <- paste0(base, "_", k)
    }
    existing <- c(existing, x[i])
  }
  x
}

# Empty everywhere: NULL, zero length, zero rows, NA or "".
.is_empty <- function(x) {
  if (is.data.frame(x)) {
    return(nrow(x) == 0L)
  }
  if (is.list(x)) {
    return(!length(x))
  }
  !length(x) || all(is.na(x) | (is.character(x) & !nzchar(x)))
}

.is_empty_column <- function(x) {
  if (is.list(x) && !is.data.frame(x)) {
    all(vapply(x, .is_empty, NA))
  } else {
    .is_empty(x)
  }
}


#' Recursively Expand Aligned Nested Records
#'
#' Expands list-columns containing one record per parent row (named lists,
#' one-row data.frames, or singleton wrappers around them). Expansion is
#' recursive and preserves the number and order of rows. Everything that is
#' not an aligned record (collections, incompatible structures, deeper levels,
#' fields that are entirely missing) is kept as is, as a list-column or an
#' atomic column; the only value changes are the removal of singleton
#' wrappers and the promotion of compatible scalars to a common type.
#'
#' @param x A data.frame.
#' @param exclude Names of columns to leave unchanged.
#' @param max_depth Maximum recursive depth.
#' @param max_columns_total Maximum number of output columns.
#' @param max_columns_per_entry Maximum number of columns generated from one
#'   original list-column.
#' @param rename_collisions If `TRUE`, rename generated columns whose names
#'   collide with existing or other generated columns. If `FALSE`, keep the
#'   original list-column unchanged.
#' @param drop_empty If `TRUE`, remove the generated columns that are
#'   entirely empty. Columns of `x` are never removed.
#' @param verbose Print expansion messages.
#' @return A data.frame.
#' @export
expand_aligned_lists <- function(
  x,
  exclude = character(),
  max_depth = 10L,
  max_columns_total = 500L,
  max_columns_per_entry = 100L,
  rename_collisions = TRUE,
  drop_empty = FALSE,
  verbose = TRUE
) {

  .check_df(x)
  .check_flag(rename_collisions, "rename_collisions")
  .check_count(max_depth, "max_depth")
  .check_count(max_columns_total, "max_columns_total")
  .check_count(max_columns_per_entry, "max_columns_per_entry")
  .check_strings(exclude, "exclude")
  .check_flag(drop_empty, "drop_empty")
  .check_flag(verbose, "verbose")

  note <- function(...) if (verbose) message(...)

  if (!nrow(x) || !ncol(x)) {
    return(x)
  }

  row_names <- attr(x, "row.names")
  generated_names <- character()

  for (nm in .list_columns(x, exclude)) {

    d <- .inspect_nested_structure(x[[nm]], max_depth)

    if (!nrow(d) || !(d$is_record[1L] || d$is_singleton[1L])) {
      next
    }

    plan <- .plan_columns(d, nm)
    new_names <- plan$names
    k <- length(new_names)

    if (!k) {
      next
    }

    if (k > max_columns_per_entry) {
      note("=> Keeping `", nm, "` nested: ", k,
           " columns exceed max_columns_per_entry (", max_columns_per_entry, ").")
      next
    }

    others <- setdiff(names(x), nm)

    if (anyDuplicated(new_names) || any(new_names %in% others)) {
      if (!rename_collisions) {
        note("=> Keeping `", nm, "` nested: generated column names would collide.")
        next
      }
      new_names <- .make_unique_names(new_names, others)
    }

    total <- ncol(x) - 1L + k

    if (total > max_columns_total) {
      note("=> Keeping `", nm, "` nested: projected table would have ", total,
           " columns (max_columns_total = ", max_columns_total, ").")
      next
    }

    note("=> Expanding `", nm, "` into ", k, " column(s) (total: ", total, ").")

    # The generated columns replace the original one, at the same position.
    pos <- match(nm, names(x))
    parts <- as.list(x)
    generated <- stats::setNames(.build_columns(d, plan$nodes), new_names)

    x <- structure(
      c(parts[seq_len(pos - 1L)], generated, parts[-seq_len(pos)]),
      class = class(x),
      row.names = row_names
    )

    generated_names <- c(generated_names, new_names)
  }

  if (drop_empty) {

    candidates <- intersect(names(x), generated_names)
    empty <- candidates[vapply(x[candidates], .is_empty_column, NA)]

    if (length(empty)) {
      note("=> Removing ", length(empty), " empty generated column(s): ",
           paste(empty, collapse = ", "))
      x <- x[setdiff(names(x), empty)]
    }
  }

  x
}
