
.is_wrapper <- function(x) {
  is.list(x) && is.null(dim(x)) && length(x) == 1L &&
    !any(nzchar(names(x)) & !is.na(names(x)))
}


# HELPER TO UNWRAP ONLY IF IT'S POSSIBLE 
# Classify values for recursive flattening:
# 0 = missing, 1 = wrapper, 2 = record, 3 = unsupported.
.classify_flatten <- function(x) {
  if (is.data.frame(x)) {
    nr <- nrow(x)
    if (nr == 0L) return(0L)
    if (nr == 1L && .valid_names(names(x))) return(2L)
    return(3L)
  }

  n <- length(x)

  if (!n || (is.atomic(x) && n == 1L && is.na(x)))
    return(0L)

  if (!is.list(x) || !is.null(dim(x)))
    return(3L)

  nm <- names(x)

  if (n == 1L && !any(nzchar(nm) & !is.na(nm)))
    return(1L)

  if (.valid_names(nm))
    return(2L)

  3L
}


# Collect record fields into aligned list-columns.
.collect_fields <- function(values, rows, n, limit) {
  first <- values[[rows[1L]]]
  nm <- names(first)

  # Fast path for records sharing the same fields.
  same_schema <- TRUE
  for (i in rows[-1L]) {
    if (!identical(names(values[[i]]), nm)) {
      same_schema <- FALSE
      break
    }
  }

  if (same_schema) {
    if (length(nm) > limit) return(NULL)

    fields <- lapply(nm, function(x) vector("list", n))
    names(fields) <- nm

    for (i in rows) {
      record <- values[[i]]
      if (is.data.frame(record))
        record <- .as_record(1L, record)

      for (j in seq_along(nm))
        fields[[j]][i] <- list(record[[j]])
    }

    return(fields)
  }

  # General path for records with different fields.
  fields <- list()
  field_names <- character()
  index <- new.env(hash = TRUE, parent = emptyenv())

  for (i in rows) {
    record <- values[[i]]
    if (is.data.frame(record))
      record <- .as_record(1L, record)

    nm <- names(record)

    for (j in seq_along(nm)) {
      key <- nm[j]
      k <- index[[key]]

      if (is.null(k)) {
        if (length(fields) >= limit) return(NULL)
        k <- length(fields) + 1L
        index[[key]] <- k
        field_names[k] <- key
        fields[[k]] <- vector("list", n)
      }

      fields[[k]][i] <- list(record[[j]])
    }
  }

  names(fields) <- field_names
  fields
}


# Recursively flatten aligned records and singleton wrappers.
.flatten <- function(values, name, depth, max_depth, limit) {
  if (depth > max_depth)
    return(stats::setNames(list(values), name))

  type <- vapply(values, .classify_flatten, integer(1))
  counts <- tabulate(type + 1L, nbins = 4L)
  n_here <- length(values) - counts[1L]

  if (!n_here)
    return(stats::setNames(list(values), name))

  if (counts[2L] == n_here) {
    here <- which(type == 1L)
    inner <- vector("list", length(values))

    for (i in here)
      inner[i] <- list(values[[i]][[1L]])

    return(.flatten(inner, name, depth + 1L, max_depth, limit))
  }

  if (counts[3L] != n_here)
    return(stats::setNames(list(values), name))

  here <- which(type == 2L)

  fields <- .collect_fields(values, here, length(values), limit)
  if (is.null(fields)) return(NULL)

  out <- list()
  field_names <- names(fields)

  for (f in seq_along(fields)) {
    sub <- .flatten(
      fields[[f]], paste(name, field_names[f], sep = "_"),
      depth + 1L, max_depth, limit - length(out)
    )

    if (is.null(sub) || length(out) + length(sub) > limit)
      return(NULL)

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
#' @param suppress_unnested_var If `TRUE`, removes unnested columns from the returned data.frame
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
                                 rename_collisions = TRUE, drop_empty = FALSE
                                 , suppress_unnested_var = TRUE,
                                 verbose = TRUE) {
  .need(is.data.frame(x), "`x` must be a data.frame.")
  .need(is.character(exclude) && !anyNA(exclude), "`exclude` must be a character vector.")
  
  class(x) <- setdiff(class(x), "data.table")

  for (arg in c("max_depth", "max_columns_total", "max_columns_per_entry")) {
    v <- get(arg)
    .need(is.numeric(v) && length(v) == 1L && is.finite(v) && v >= 1 && v == floor(v),
          "`", arg, "` must be one positive integer.")
  }
 for (arg in c("rename_collisions", "drop_empty",
              "suppress_unnested_var", "verbose")) {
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

    room <- max_columns_total - length(columns) + 1L
    new <- .flatten(values, nm, 1L, max_depth, min(max_columns_per_entry, room))
    if (is.null(new)) {
      note("=> Keeping `", nm, "` nested: too many columns (max_columns_per_entry = ",
           max_columns_per_entry, ", max_columns_total = ", max_columns_total, ").")
      next
    }
    if (!length(new)) next

  
others <- if (suppress_unnested_var) setdiff(names(columns), nm) else names(columns)

if (anyDuplicated(c(others, names(new)))) {
  if (!rename_collisions) {
    note("=> Keeping `", nm, "` nested: generated column names would collide.")
    next
  }
  names(new) <- .make_unique_names(names(new), others)
}

pos <- match(nm, names(columns))
new <- lapply(new, .simplify)
    
if (suppress_unnested_var) {
  columns <- append(columns[-pos], new, after = pos - 1L)
} else {
  columns <- append(columns, new, after = pos)
}

generated <- c(generated, names(new))

    
  note("=> Expanding `", nm, "` into ", length(new), " column(s) (total: ",
         length(columns), ")")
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
