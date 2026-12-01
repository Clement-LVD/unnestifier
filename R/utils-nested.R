# =============================================================================
# (c) Shared internal helpers (base R), used by the inspector, the expansion
#     and the normalization.
# =============================================================================

# Missing or empty: NULL, zero length, zero-row data.frame, scalar NA.
.is_missing <- function(x) {
  if (is.data.frame(x)) {
    return(nrow(x) == 0L)
  }
  !length(x) || (is.atomic(x) && length(x) == 1L && is.na(x))
}

# Non-empty, non-NA and unique names.
.valid_names <- function(nm) {
  length(nm) > 0L && !anyNA(nm) && all(nzchar(nm)) && !anyDuplicated(nm)
}

.is_scalar <- function(x) {
  is.atomic(x) && length(x) == 1L && is.null(dim(x))
}

# Named list or one-row data.frame with valid names.
.is_record <- function(x) {
  (is.data.frame(x) && nrow(x) == 1L || is.list(x) && is.null(dim(x))) &&
    .valid_names(names(x))
}

# One field of a record (or of row `i` of a data.frame), structure preserved.
.get_field <- function(x, field, i = 1L) {
  if (!is.list(x) || !field %in% names(x)) {
    return(NULL)
  }
  v <- x[[field]]
  if (!is.data.frame(x)) {
    v
  } else if (is.data.frame(v)) {
    v[i, , drop = FALSE]
  } else if (is.list(v)) {
    v[[i]]
  } else {
    v[i]
  }
}

# Combine scalars (NULL = missing) into one atomic vector, or NULL if they
# cannot be combined. Promotion: logical -> integer -> double -> character.
# Homogeneous Date and POSIXct values keep their class.
.combine_scalars <- function(values) {

  keep <- !vapply(values, is.null, NA)
  present <- unname(values[keep])

  if (!length(present) || !all(vapply(present, .is_scalar, NA))) {
    return(NULL)
  }

  if (any(vapply(present, is.object, NA))) {
    same <- length(unique(lapply(present, class))) == 1L
    if (!(same && inherits(present[[1L]], c("Date", "POSIXct")))) {
      return(NULL)
    }
  }

  allowed <- c("logical", "integer", "double", "character")
  if (!all(vapply(present, typeof, "") %in% allowed)) {
    return(NULL)
  }

  out <- do.call(c, present)
  res <- rep(out[NA_integer_], length(values))
  res[keep] <- out
  res
}

# List-columns of a data.frame (data.frame columns excluded).
.list_columns <- function(x, exclude = character()) {
  is_list_col <- vapply(x, function(z) is.list(z) && !is.data.frame(z), NA)
  setdiff(names(x)[is_list_col], exclude)
}

# Argument checks.
.check_df <- function(x) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data.frame.", call. = FALSE)
  }
}

.check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("`", name, "` must be TRUE or FALSE.", call. = FALSE)
  }
}

.check_count <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 1 ||
      x != floor(x) || x > .Machine$integer.max) {
    stop("`", name, "` must be one positive integer.", call. = FALSE)
  }
}

.check_strings <- function(x, name) {
  if (!is.character(x) || anyNA(x)) {
    stop("`", name, "` must be a character vector.", call. = FALSE)
  }
}


#' Convert a List of Records to a Data Frame
#'
#' @param x A list of named records.
#' @return A data.frame. Compatible scalars become atomic columns, everything
#'   else becomes a list-column.
#' @export
list_to_data_frame <- function(x) {

  if (!is.list(x) || is.data.frame(x) ||
      !all(vapply(x, function(r) is.list(r) && !is.data.frame(r), NA))) {
    stop("`x` must be a list of records.", call. = FALSE)
  }

  if (!all(vapply(x, function(r) !length(r) || .valid_names(names(r)), NA))) {
    stop("All variable names must be non-empty and unique.", call. = FALSE)
  }

  n <- length(x)
  if (!n) {
    return(data.frame())
  }

  x <- unname(x)
  cols <- unique(unlist(lapply(x, names), use.names = FALSE))

  if (!length(cols)) {
    return(data.frame(row.names = seq_len(n)))
  }

  out <- lapply(cols, function(nm) {
    values <- lapply(x, `[[`, nm)
    column <- .combine_scalars(values)
    if (is.null(column)) I(values) else column
  })

  structure(
    stats::setNames(out, cols),
    class = "data.frame",
    row.names = seq_len(n)
  )
}
