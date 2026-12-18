# Shared internal helpers (base R).

.need <- function(ok, ...) if (!isTRUE(ok)) stop(..., call. = FALSE)

.is_flag <- function(x) isTRUE(x) || isFALSE(x)

# NULL, zero length, zero-row data.frame or scalar NA.
.is_missing <- function(x) {
  if (is.data.frame(x)) return(nrow(x) == 0L)
  !length(x) || (is.atomic(x) && length(x) == 1L && is.na(x))
}

.valid_names <- function(nm) {
  length(nm) > 0L && !anyNA(nm) && all(nzchar(nm)) && !anyDuplicated(nm)
}

# Named list or one-row data.frame.
.is_record <- function(x) {
  (if (is.data.frame(x)) nrow(x) == 1L else is.list(x) && is.null(dim(x))) &&
    .valid_names(names(x))
}

# Row `i` of a data.frame as a named list; a list is returned unchanged.
.as_record <- function(i = 1L, x) {
  if (!is.data.frame(x)) return(x)
  lapply(x, function(v) {
    if (is.data.frame(v)) v[i, , drop = FALSE] else if (is.list(v)) v[[i]] else v[i]
  })
}

# Pivot records into columns, visiting each cell only once.
# `rows` gives the output row of each record; absent cells stay NULL.
.pivot <- function(records, rows, n) {
  keys <- as.character(unlist(lapply(records, names), use.names = FALSE))
  cells <- unlist(unname(records), recursive = FALSE, use.names = FALSE)
  rows <- rep(rows, lengths(records))
  lapply(split(seq_along(keys), factor(keys, unique(keys))), function(i) {
    column <- vector("list", n)
    column[rows[i]] <- cells[i]
    column
  })
}

# Atomic vector if all non-NULL values are compatible scalars, else list-column.
.simplify <- function(values) {
  keep <- !vapply(values, is.null, NA)
  p <- unname(values[keep])
  if (!length(p) || any(lengths(p) != 1L) ||
      !all(vapply(p, function(v) is.atomic(v) && is.null(dim(v)), NA)) ||
      !all(vapply(p, typeof, "") %in% c("logical", "integer", "double", "character"))) {
    return(I(values))
  }
  if (any(vapply(p, is.object, NA))) {
    if (length(unique(lapply(p, class))) != 1L ||
        !inherits(p[[1L]], c("Date", "POSIXct"))) return(I(values))
    flat <- do.call(c, p)
  } else {
    flat <- unlist(p)
  }
  out <- rep(flat[NA_integer_], length(values))
  out[keep] <- flat
  out
}

.data_frame <- function(columns, n) {
  structure(columns, class = "data.frame", row.names = .set_row_names(n))
}

.list_columns <- function(x, exclude = character()) {
  is_list <- vapply(x, function(z) is.list(z) && !is.data.frame(z), NA)
  setdiff(names(x)[is_list], exclude)
}

#' Convert a List of Records to a Data Frame
#'
#' @param x A list of named records.
#' @return A data.frame. Compatible scalars become atomic columns, everything
#'   else becomes a list-column.
#' @export
list_to_data_frame <- function(x) {
  .need(is.list(x) && !is.data.frame(x) &&
          all(vapply(x, function(r) is.list(r) && !is.data.frame(r), NA)),
        "`x` must be a list of records.")
  .need(all(vapply(x, function(r) !length(r) || .valid_names(names(r)), NA)),
        "All variable names must be non-empty and unique.")
  n <- length(x)
  if (!n) return(data.frame())
  .data_frame(lapply(.pivot(x, seq_len(n), n), .simplify), n)
}
