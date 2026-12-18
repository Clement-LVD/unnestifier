# How a column (one value per row) can be opened: "record", "wrapper" or "leaf".
.shape <- function(present) {
  if (!length(present)) return("leaf")
  if (all(vapply(present, .is_record, NA))) return("record")
  wrapper <- function(z) {
    is.list(z) && is.null(dim(z)) && length(z) == 1L &&
      !any(nzchar(names(z)) & !is.na(names(z)))
  }
  if (all(vapply(present, wrapper, NA))) "wrapper" else "leaf"
}

# Named list of output columns, or NULL as soon as there are more than `limit`.
.flatten <- function(values, name, depth, max_depth, limit) {
  here <- which(!vapply(values, .is_missing, NA))
  shape <- if (depth > max_depth) "leaf" else .shape(values[here])

  if (shape == "leaf") return(stats::setNames(list(values), name))

  if (shape == "wrapper") {
    inner <- vector("list", length(values))
    inner[here] <- lapply(values[here], `[[`, 1L)
    return(.flatten(inner, name, depth + 1L, max_depth, limit))
  }

  fields <- .pivot(lapply(values[here], .as_record, i = 1L), here, length(values))
  # Each field gives at least one column: give up before recursing.
  if (length(fields) > limit) return(NULL)

  out <- list()
  for (f in names(fields)) {
    sub <- .flatten(fields[[f]], paste(name, f, sep = "_"),
                    depth + 1L, max_depth, limit - length(out))
    if (is.null(sub) || length(out) + length(sub) > limit) return(NULL)
    out <- c(out, sub)
  }
  out
}

# Suffix names already taken with _2, _3, ...
.make_unique_names <- function(x, taken) {
  for (i in seq_along(x)) {
    base <- x[i]
    k <- 1L
    while (x[i] %in% taken) {
      k <- k + 1L
      x[i] <- paste0(base, "_", k)
    }
    taken <- c(taken, x[i])
  }
  x
}


#' Recursively Expand Aligned Nested Records
#'
#' Recursively expands list-columns containing one record per row into
#' regular data frame columns.
#'
#' Named lists, one-row data frames and singleton wrappers around
#' records are expanded. Generated column names are built from the
#' original column name and nested field names, separated by underscores.
#'
#' Collections, incompatible structures and other non-record values
#' remain in list-columns. Compatible scalar values are simplified
#' into atomic columns.
#'
#' The number and order of rows are preserved. When an expansion
#' exceeds the configured column limits, the original list-column
#' is kept unchanged.
#'
#' @param x A data frame. Objects inheriting from `data.table` are
#'   converted to plain data frames.
#' @param exclude Character vector of column names to leave unchanged.
#' @param max_depth Maximum nesting depth at which records are expanded.
#' @param max_columns_total Maximum number of columns allowed in the
#'   resulting data frame, including existing columns.
#' @param max_columns_per_entry Maximum number of columns that can be
#'   generated from a single original list-column.
#' @param rename_collisions If `TRUE`, generated column names that
#'   collide with existing or other generated names are made unique.
#'   Otherwise, the corresponding original list-column is kept unchanged.
#' @param drop_empty If `TRUE`, removes generated columns containing
#'   only missing or empty values. Original columns are never removed.
#' @param verbose If `TRUE`, prints messages describing expansions
#'   and columns that are kept unchanged.
#'
#' @return A data frame with aligned nested records expanded into columns.
#'   Collections and unsupported structures remain in list-columns.
#'
#' @examples
#' x <- list_to_df(list(
#'   list(id = 1L, person = list(
#'     name = "Ada",
#'     address = list(city = "London")
#'   )),
#'   list(id = 2L, person = list(
#'     name = "Alan",
#'     address = list(city = "Manchester")
#'   ))
#' ))
#'
#' expand_aligned_lists(x, verbose = FALSE)
#'
#' @export
expand_aligned_lists <- function(x, exclude = character(), max_depth = 10L,
                                 max_columns_total = 500L,
                                 max_columns_per_entry = 100L,
                                 rename_collisions = TRUE, drop_empty = FALSE,
                                 verbose = TRUE) {
  .need(is.data.frame(x), "`x` must be a data.frame.")
  .need(is.character(exclude) && !anyNA(exclude), "`exclude` must be a character vector.")
  
  class(x) <- setdiff(class(x), "data.table")

  for (arg in c("max_depth", "max_columns_total", "max_columns_per_entry")) {
    v <- get(arg)
    .need(is.numeric(v) && length(v) == 1L && is.finite(v) && v >= 1 && v == floor(v),
          "`", arg, "` must be one positive integer.")
  }
  for (arg in c("rename_collisions", "drop_empty", "verbose")) {
    .need(.is_flag(get(arg)), "`", arg, "` must be TRUE or FALSE.")
  }
  if (!nrow(x) || !ncol(x)) return(x)

  note <- function(...) if (verbose) cat(..., "\n", sep = "")
  # data.table indexes differently: work on (and return) a data.frame.
  
  cls <- class(x)
  n <- nrow(x)
  row_names <- attr(x, "row.names")
  columns <- as.list(x)
  generated <- character()

  for (nm in .list_columns(x, exclude)) {
    values <- columns[[nm]]
    if (.shape(values[!vapply(values, .is_missing, NA)]) == "leaf") next

    room <- max_columns_total - length(columns) + 1L
    new <- .flatten(values, nm, 1L, max_depth, min(max_columns_per_entry, room))
    if (is.null(new)) {
      note("=> Keeping `", nm, "` nested: too many columns (max_columns_per_entry = ",
           max_columns_per_entry, ", max_columns_total = ", max_columns_total, ").")
      next
    }
    if (!length(new)) next

    others <- setdiff(names(columns), nm)
    if (anyDuplicated(c(others, names(new)))) {
      if (!rename_collisions) {
        note("=> Keeping `", nm, "` nested: generated column names would collide.")
        next
      }
      names(new) <- .make_unique_names(names(new), others)
    }

    pos <- match(nm, names(columns))
    columns <- append(columns[-pos], lapply(new, .simplify), after = pos - 1L)
    generated <- c(generated, names(new))
    note("=> Expanding `", nm, "` into ", length(new), " column(s) (total: ",
         length(columns), ").")
  }

  if (drop_empty) {
    blank <- function(v) {
      if (is.data.frame(v)) return(!nrow(v))
      if (is.list(v)) !length(v) else all(is.na(v) | v %in% "")
    }
    empty <- Filter(function(g) {
      v <- columns[[g]]
      if (is.list(v)) all(vapply(v, blank, NA)) else blank(v)
    }, generated)
    if (length(empty)) {
      note("=> Removing ", length(empty), " empty generated column(s): ",
           paste(empty, collapse = ", "))
      columns[empty] <- NULL
    }
  }

  structure(columns, class = cls, row.names = row_names)
}
