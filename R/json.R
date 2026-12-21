# State goes to the frontend as JSON, with raw vectors as binary buffers,
# following the Jupyter widgets message protocol (ipywidgets
# packages/schema/messages.md). jsonlite writes it with auto_unbox = TRUE, as
# the kernel does: arrays are wrapped in I().

widget_reference <- function(widget) {
  paste0("IPY_MODEL_", widget$model_id %||% "")
}

widget_from_reference <- function(json) {
  if (!is.character(json) || !startsWith(json, "IPY_MODEL_")) {
    return(NULL)
  }
  widget_get(sub("^IPY_MODEL_", "", json))
}

# Takes raw vectors out of `x`, a list, and returns the list without them,
# the buffers, and their paths: the keys and 0-based indices that lead to them.
# A buffer in an object is removed, one in an array is replaced by null.
json_remove_buffers <- function(x) {
  buffers <- list()
  paths <- list()

  walk <- function(value, path) {
    if (is.raw(value)) {
      buffers[[length(buffers) + 1L]] <<- value
      paths[[length(paths) + 1L]] <<- path
      return(NULL)
    }
    if (!is.list(value) || is.data.frame(value)) {
      return(value)
    }
    keys <- names(value)
    out <- value
    drop <- logical(length(value))
    for (i in seq_along(value)) {
      key <- if (is.null(keys) || !nzchar(keys[[i]])) i - 1L else keys[[i]]
      element <- value[[i]]
      result <- walk(element, c(path, list(key)))
      if (is.raw(element) && is.character(key)) {
        drop[[i]] <- TRUE
      } else if (is.null(result)) {
        out[i] <- list(NULL)
      } else {
        out[[i]] <- result
      }
    }
    if (any(drop)) {
      out <- out[!drop]
      if (inherits(value, "AsIs")) out <- I(out)
    }
    out
  }

  state <- walk(x, list())
  list(state = state, buffers = buffers, paths = paths)
}

# The paths of buffers as the kernel parses them: an array of arrays that
# jsonlite may have simplified to a matrix.
json_buffer_paths <- function(paths) {
  if (is.null(paths) || length(paths) == 0L) {
    return(list())
  }
  if (is.matrix(paths)) {
    return(lapply(seq_len(nrow(paths)), function(i) as.list(paths[i, ])))
  }
  lapply(paths, as.list)
}

# Puts buffers back in `x` at their paths. An index is 0-based, as in
# JavaScript, possibly as a string when jsonlite simplified a path to a
# character matrix.
json_insert_buffers <- function(x, paths, buffers) {
  paths <- json_buffer_paths(paths)
  for (i in seq_along(paths)) {
    if (i > length(buffers)) {
      break
    }
    path <- lapply(paths[[i]], function(key) {
      if (is.numeric(key)) {
        as.integer(key) + 1L
      } else if (grepl("^[0-9]+$", key)) {
        as.integer(key) + 1L
      } else {
        key
      }
    })
    x <- json_set_path(x, path, buffers[[i]])
  }
  x
}

json_set_path <- function(x, path, value) {
  key <- path[[1]]
  if (is.null(x)) {
    x <- list()
  }
  if (is.data.frame(x)) {
    x <- json_elements(x)
  } else if (is.atomic(x)) {
    x <- as.list(x)
  }
  if (length(path) == 1L) {
    x[[key]] <- value
  } else {
    inner <- if (is.numeric(key) && key > length(x)) NULL else x[[key]]
    x[[key]] <- json_set_path(inner, path[-1], value)
  }
  x
}

namedlist <- function() {
  stats::setNames(list(), character())
}
