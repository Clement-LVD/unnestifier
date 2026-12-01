#' Inspect Nested Values in a List-Column
#'
#' Recursively classifies the nodes of a list-column (one element per parent
#' row) in a single pass. The values of every node that is not expanded
#' further (scalars, collections, incompatible structures, entirely missing
#' fields, depth limits) are kept in the `"values"` attribute of the result,
#' so that callers never have to traverse the input again.
#'
#' @param x A list-column represented as a list (a data.frame is rejected).
#' @param max_depth Maximum depth at which records and singleton wrappers
#'   are expanded. Deeper nodes are classified but not expanded.
#'
#' @return A data.frame with one row per node, in depth-first order:
#'   `node_id`, `parent_id`, `name`, `path`, `parent`, `depth`, the flags
#'   `is_record`, `is_singleton`, `is_collection`, `is_scalar`,
#'   `is_incompatible`, `is_depth_limit`, and the counts `n_present`,
#'   `n_missing`, `min_length`, `max_length`. The `"values"` attribute is a
#'   list indexed by `node_id` (`NULL` for expanded nodes).
#'
#' @details
#' Named lists and one-row data.frames are records. Unnamed lists of length
#' one are singleton wrappers and are unwrapped. Other unnamed lists and
#' atomic vectors of length > 1 are collections. NULL, zero-length values,
#' zero-row data.frames and scalar NA are missing.
#'
#' @examples
#' unnestifier:::.inspect_nested_structure(list(list(id = 1L), list(id = 2L)))
#'
#' @keywords internal
.inspect_nested_structure <- function(x, max_depth = 10L) {

  if (!is.list(x) || is.data.frame(x)) {
    stop("`x` must be a list-column.", call. = FALSE)
  }

  .check_count(max_depth, "max_depth")
  max_depth <- as.integer(max_depth)

  rows <- list()
  store <- list()

  unnamed <- function(z) {
    is.null(dim(z)) &&
      (is.list(z) || (is.atomic(z) && length(z) > 1L)) &&
      !any(nzchar(names(z)) & !is.na(names(z)))
  }

  inspect <- function(values, name = NA_character_, path = "",
                      parent = NA_character_, depth = 1L,
                      parent_id = NA_integer_) {

    miss <- vapply(values, .is_missing, NA)
    present <- values[!miss]
    np <- length(present)
    lens <- lengths(present)

    add <- function(kind, limit = FALSE) {
      id <- length(rows) + 1L
      rows[[id]] <<- list(
        node_id = id, parent_id = parent_id, name = name, path = path,
        parent = parent, depth = depth,
        is_record = kind == "record", is_singleton = kind == "singleton",
        is_collection = kind == "collection", is_scalar = kind == "scalar",
        is_incompatible = kind == "incompatible", is_depth_limit = limit,
        n_present = np, n_missing = length(values) - np,
        min_length = if (np) min(lens) else NA_integer_,
        max_length = if (np) max(lens) else NA_integer_
      )
      if (!(kind %in% c("record", "singleton") && !limit)) {
        store[id] <<- list(values)
      }
      id
    }

    if (!np) {
      add("none")
      return(invisible())
    }

    if (all(vapply(present, .is_record, NA))) {

      limit <- depth > max_depth
      id <- add("record", limit)

      if (!limit) {
        for (f in unique(unlist(lapply(present, names), use.names = FALSE))) {
          inspect(
            lapply(seq_along(values), function(i) {
              if (miss[i]) NULL else .get_field(values[[i]], f)
            }),
            name = f,
            path = if (nzchar(path)) paste(path, f, sep = ".") else f,
            parent = path,
            depth = depth + 1L,
            parent_id = id
          )
        }
      }
      return(invisible())
    }

    if (all(vapply(present, unnamed, NA))) {

      single <- max(lens) == 1L
      limit <- single && depth > max_depth
      id <- add(if (single) "singleton" else "collection", limit)

      if (single && !limit) {
        inspect(
          lapply(seq_along(values), function(i) {
            if (miss[i]) NULL else values[[i]][[1L]]
          }),
          name = name, path = path, parent = path,
          depth = depth + 1L, parent_id = id
        )
      }
      return(invisible())
    }

    add(if (all(vapply(present, .is_scalar, NA))) "scalar" else "incompatible")
    invisible()
  }

  if (length(x)) {
    inspect(x)
  }

  proto <- list(
    node_id = integer(), parent_id = integer(), name = character(),
    path = character(), parent = character(), depth = integer(),
    is_record = logical(), is_singleton = logical(),
    is_collection = logical(), is_scalar = logical(),
    is_incompatible = logical(), is_depth_limit = logical(),
    n_present = integer(), n_missing = integer(),
    min_length = integer(), max_length = integer()
  )

  out <- lapply(names(proto), function(k) {
    v <- unlist(lapply(rows, `[[`, k), use.names = FALSE)
    if (is.null(v)) proto[[k]] else v
  })

  length(store) <- length(rows)

  structure(
    stats::setNames(out, names(proto)),
    class = "data.frame",
    row.names = seq_along(rows),
    values = store
  )
}
