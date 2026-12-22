#' Traits: the synchronised attributes of a widget
#'
#' @description
#' A widget's state is a set of traits, as in ipywidgets: named values kept
#' in sync with the widget's model in the frontend. A trait says what values
#' are valid, its default, and how it goes to and from JSON. Each widget class
#' lists its traits in its private `traits()` method; see [Widget].
#'
#' * `trait_bool()`, `trait_int()`, `trait_float()`, `trait_string()`: a
#'   single value. `trait_string()` can be limited to `enum`.
#' * `trait_array()`: a vector or a list, of `items` if given.
#' * `trait_widget()`: another widget, sent as a reference to its model.
#' * `trait_bytes()`: a raw vector, sent as a binary buffer.
#' * `trait_date()`, `trait_datetime()`, `trait_time()`: a `Date`, a
#'   `POSIXct` and a time of day, as a string such as `"13:45:30"`.
#' * `trait_union()`: the first of several traits that accepts the value.
#' * `trait_any()`: any value, sent as it is.
#'
#' @param default The default value. A function is called, with no
#'   arguments, for each new widget: a new instance for each widget.
#' @param allow_none Whether `NULL` is valid.
#' @param help What the trait is for.
#' @param read_only Whether only the frontend sets it.
#' @param enum Accepted values.
#' @param items A trait for each element of the array.
#' @param length The length of the array, if fixed.
#' @param class The class the widget must inherit from.
#' @param naive Whether the date and time is naive: shown as it is,
#'   without a time zone. Otherwise it is sent in UTC.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Traits to choose
#'   from.
#'
#' @returns A trait, an object of class `jupyter_widget_trait`.
#'
#' @examples
#' trait_int(0L, help = "Int value")
#' trait_string("", enum = c("", "primary", "success"))
#' trait_widget("jupyter.widget.Layout", default = Layout)
#'
#' @name traits
NULL

new_trait <- function(
  type,
  default = NULL,
  allow_none = FALSE,
  help = "",
  read_only = FALSE,
  check = function(value, arg, call) value,
  to_json = function(value) value,
  from_json = function(json) json,
  ...
) {
  structure(
    list(
      type = type,
      default = default,
      allow_none = allow_none,
      help = help,
      read_only = read_only,
      check = check,
      to_json = to_json,
      from_json = from_json,
      ...
    ),
    class = "jupyter_widget_trait"
  )
}

#' @export
print.jupyter_widget_trait <- function(x, ...) {
  default <- if (is.function(x$default)) {
    "a new instance"
  } else {
    paste(deparse(x$default), collapse = " ")
  }
  cat(
    cli::format_inline("<trait: {x$type}> default: {default}"),
    if (isTRUE(x$allow_none) && !is.null(x$default)) " (or NULL)",
    if (isTRUE(x$read_only)) " (read only)",
    if (isFALSE(x$sync)) " (local)",
    "\n",
    sep = ""
  )
  if (nzchar(x$help)) {
    cat(x$help, "\n", sep = "")
  }
  invisible(x)
}

is_trait <- function(x) inherits(x, "jupyter_widget_trait")

# The trait's default value, a new one for each widget when it is a function.
trait_default <- function(trait) {
  if (is.function(trait$default)) trait$default() else trait$default
}

# Checks a value for a trait and returns it as the widget keeps it.
trait_check <- function(trait, value, arg, call = caller_env()) {
  if (is.null(value)) {
    if (is.function(trait$default)) {
      return(trait$default())
    }
    if (isTRUE(trait$allow_none)) {
      return(NULL)
    }
    cli::cli_abort("{.arg {arg}} can't be {.code NULL}.", call = call)
  }
  trait$check(value, arg, call)
}

# JSON of a value, as jsonlite writes it with auto_unbox = TRUE, the way the
# kernel does. NULL is sent as null.
trait_to_json <- function(trait, value) {
  if (is.null(value)) NULL else trait$to_json(value)
}

trait_from_json <- function(trait, json) {
  if (is.null(json)) NULL else trait$from_json(json)
}

#' @rdname traits
#' @export
trait_bool <- function(
  default = FALSE,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "bool",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (!rlang::is_bool(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      value
    }
  )
}

#' @rdname traits
#' @export
trait_int <- function(
  default = 0L,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "int",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (!rlang::is_scalar_integerish(value, finite = TRUE)) {
        if (is.numeric(value) && length(value) == 1L) {
          cli::cli_abort(
            "{.arg {arg}} must be a whole number, not {value}.",
            call = call
          )
        }
        cli::cli_abort(
          "{.arg {arg}} must be a whole number, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      as.integer(value)
    },
    from_json = function(json) if (is.numeric(json)) as.integer(json) else json
  )
}

#' @rdname traits
#' @export
trait_float <- function(
  default = 0,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "float",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a number, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      as.double(value)
    },
    from_json = function(json) if (is.numeric(json)) as.double(json) else json
  )
}

#' @rdname traits
#' @export
trait_string <- function(
  default = "",
  enum = NULL,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "string",
    default,
    allow_none,
    help,
    read_only,
    enum = enum,
    check = function(value, arg, call) {
      if (!rlang::is_string(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a single string, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      if (!is.null(enum) && !value %in% enum) {
        cli::cli_abort(
          c(
            "{.arg {arg}} must be one of {.or {.val {enum}}}.",
            x = "It is {.val {value}}."
          ),
          call = call
        )
      }
      value
    }
  )
}

#' @rdname traits
#' @export
trait_array <- function(
  default = list(),
  items = NULL,
  length = NULL,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "array",
    default,
    allow_none,
    help,
    read_only,
    items = items,
    length = length,
    check = function(value, arg, call) {
      if (!is.atomic(value) && !is.list(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a vector or a list, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      if (!is.null(length) && length(value) != length) {
        cli::cli_abort(
          "{.arg {arg}} must have length {length}, not {length(value)}.",
          call = call
        )
      }
      if (is.null(items)) {
        return(value)
      }
      if (!length(value)) {
        return(empty_of(items))
      }
      checked <- lapply(seq_along(value), function(i) {
        trait_check(items, value[[i]], paste0(arg, "[[", i, "]]"), call)
      })
      if (is.atomic(value) && !identical(items$type, "widget")) {
        checked <- unlist(checked, use.names = FALSE)
        if (is.null(checked)) checked <- value[0]
      }
      checked
    },
    to_json = function(value) {
      json <- if (is.null(items)) {
        json_any(value)
      } else {
        lapply(value, function(x) trait_to_json(items, x))
      }
      if (is.atomic(json)) I(json) else json
    },
    from_json = function(json) {
      if (is.null(items)) {
        return(json)
      }
      values <- lapply(json_elements(json), function(x) {
        trait_from_json(items, x)
      })
      if (!identical(items$type, "widget") && all(lengths(values) == 1L)) {
        values <- unlist(values, recursive = FALSE, use.names = FALSE)
      }
      if (!length(values)) empty_of(items) else values
    }
  )
}

# The outputs of an Output widget, as nbformat has them. The frontend sends
# those it captures, which can be large, as plots: they are not echoed.
trait_outputs <- function(help = "") {
  trait <- trait_array(list(), items = trait_any(), help = help)
  trait$from_json <- outputs_from_json
  trait$echo <- FALSE
  trait
}

# jsonlite makes a data frame of the outputs, with the fields of them all, NA
# where an output has none: takes each output's own back.
outputs_from_json <- function(json) {
  lapply(json_elements(json), function(output) {
    fields <- switch(
      json_row(output$output_type) %||% "",
      stream = c("output_type", "name", "text"),
      error = c("output_type", "ename", "evalue", "traceback"),
      names(output)
    )
    if (identical(json_row(output$output_type), "error")) {
      output$traceback <- list(as.list(unlist(output$traceback)))
    } else if (!identical(json_row(output$output_type), "stream")) {
      fields <- setdiff(
        fields,
        c("name", "text", "ename", "evalue", "traceback")
      )
    }
    output <- json_row(output[intersect(fields, names(output))])
    # Metadata by MIME type, of the other outputs' types too
    if (length(output$metadata)) {
      kept <- intersect(names(output$metadata), names(output$data))
      output$metadata <- output$metadata[kept]
    }
    output
  })
}

# A row of the data frame that jsonlite makes of an array of objects, as the
# object it was, at any depth: without its missing fields.
json_row <- function(x) {
  if (is.data.frame(x) || (is.list(x) && !is.null(names(x)))) {
    fields <- lapply(as.list(x), json_row)
    fields <- fields[!vapply(fields, is.null, TRUE)]
    if (length(fields)) fields else namedlist()
  } else if (is.list(x) && length(x) == 1L) {
    x[[1]]
  } else if (is.matrix(x)) {
    as.list(x[1, ])
  } else if (length(x) == 1L && is.na(x)) {
    NULL
  } else {
    x
  }
}

# An empty array of items of a type.
empty_of <- function(items) {
  switch(
    items$type,
    int = integer(),
    float = double(),
    string = character(),
    bool = logical(),
    list()
  )
}

# Elements of an array as the kernel parses it: jsonlite simplifies arrays of
# scalars to vectors and arrays of objects to data frames.
json_elements <- function(json) {
  if (is.data.frame(json)) {
    lapply(seq_len(nrow(json)), function(i) as.list(json[i, , drop = FALSE]))
  } else if (is.atomic(json)) {
    as.list(json)
  } else {
    json
  }
}

#' @rdname traits
#' @export
trait_widget <- function(
  class = "jupyter.widget.Widget",
  default = NULL,
  allow_none = is.null(default),
  help = "",
  read_only = FALSE
) {
  new_trait(
    "widget",
    default,
    allow_none,
    help,
    read_only,
    class = class,
    check = function(value, arg, call) {
      if (!inherits(value, class)) {
        cli::cli_abort(
          "{.arg {arg}} must be a {.cls {class}} widget, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      value
    },
    to_json = widget_reference,
    from_json = widget_from_reference
  )
}

#' @rdname traits
#' @export
trait_bytes <- function(
  default = raw(),
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "bytes",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (is.character(value) && length(value) == 1L && file.exists(value)) {
        return(readBin(value, "raw", file.size(value)))
      }
      if (!is.raw(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a raw vector or the path of a file, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      value
    },
    from_json = function(json) if (is.raw(json)) json else raw()
  )
}

#' @rdname traits
#' @export
trait_date <- function(
  default = NULL,
  allow_none = TRUE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "Date",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (is.character(value)) {
        value <- tryCatch(as.Date(value), error = function(e) NA)
      }
      if (!inherits(value, "Date") || length(value) != 1L || is.na(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a date, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      value
    },
    to_json = function(value) {
      lt <- as.POSIXlt(value)
      list(year = lt$year + 1900L, month = lt$mon, date = lt$mday)
    },
    from_json = function(json) {
      as.Date(sprintf("%04d-%02d-%02d", json$year, json$month + 1L, json$date))
    }
  )
}

#' @rdname traits
#' @export
trait_datetime <- function(
  default = NULL,
  naive = FALSE,
  allow_none = TRUE,
  help = "",
  read_only = FALSE
) {
  tz <- if (naive) "" else "UTC"
  new_trait(
    "Datetime",
    default,
    allow_none,
    help,
    read_only,
    naive = naive,
    check = function(value, arg, call) {
      if (is.character(value) || inherits(value, "Date")) {
        value <- tryCatch(as.POSIXct(value, tz = tz), error = function(e) NA)
      }
      if (!inherits(value, "POSIXt") || length(value) != 1L || is.na(value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a date and time, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      as.POSIXct(value)
    },
    to_json = function(value) {
      lt <- as.POSIXlt(
        value,
        tz = if (naive) attr(value, "tzone") %||% "" else "UTC"
      )
      seconds <- floor(lt$sec)
      list(
        year = lt$year + 1900L,
        month = lt$mon,
        date = lt$mday,
        hours = lt$hour,
        minutes = lt$min,
        seconds = as.integer(seconds),
        milliseconds = as.integer(round((lt$sec - seconds) * 1000))
      )
    },
    from_json = function(json) {
      ISOdatetime(
        json$year,
        json$month + 1L,
        json$date,
        json$hours,
        json$minutes,
        json$seconds + (json$milliseconds %||% 0) / 1000,
        tz = tz
      )
    }
  )
}

#' @rdname traits
#' @export
trait_time <- function(
  default = NULL,
  allow_none = TRUE,
  help = "",
  read_only = FALSE
) {
  pattern <- "^([01]?[0-9]|2[0-3]):([0-5][0-9])(:([0-5][0-9])([.][0-9]{1,3})?)?$"
  new_trait(
    "Time",
    default,
    allow_none,
    help,
    read_only,
    check = function(value, arg, call) {
      if (!rlang::is_string(value) || !grepl(pattern, value)) {
        cli::cli_abort(
          "{.arg {arg}} must be a time of day such as {.val 13:45} or {.val 13:45:30.5}, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      value
    },
    to_json = function(value) {
      parts <- strsplit(value, ":", fixed = TRUE)[[1]]
      seconds <- if (length(parts) > 2L) as.double(parts[[3]]) else 0
      list(
        hours = as.integer(parts[[1]]),
        minutes = as.integer(parts[[2]]),
        seconds = as.integer(floor(seconds)),
        milliseconds = as.integer(round((seconds - floor(seconds)) * 1000))
      )
    },
    from_json = function(json) {
      time <- sprintf("%02d:%02d:%02d", json$hours, json$minutes, json$seconds)
      if (!is.null(json$milliseconds) && json$milliseconds > 0) {
        time <- sprintf("%s.%03d", time, as.integer(json$milliseconds))
      }
      time
    }
  )
}

#' @rdname traits
#' @export
trait_union <- function(
  ...,
  default = NULL,
  allow_none = FALSE,
  help = "",
  read_only = FALSE
) {
  traits <- rlang::list2(...)
  which_trait <- function(value) {
    for (trait in traits) {
      ok <- tryCatch(
        {
          trait$check(value, "value", NULL)
          TRUE
        },
        error = function(e) FALSE
      )
      if (ok) return(trait)
    }
    NULL
  }
  new_trait(
    "union",
    default,
    allow_none,
    help,
    read_only,
    traits = traits,
    check = function(value, arg, call) {
      trait <- which_trait(value)
      if (is.null(trait)) {
        types <- vapply(traits, trait_describe, "")
        cli::cli_abort(
          "{.arg {arg}} must be {.or {types}}, not {.obj_type_friendly {value}}.",
          call = call
        )
      }
      trait$check(value, arg, call)
    },
    to_json = function(value) which_trait(value)$to_json(value),
    from_json = function(json) {
      for (trait in traits) {
        value <- tryCatch(trait$from_json(json), error = function(e) NULL)
        if (!is.null(value) && !is.null(which_trait(value))) {
          return(value)
        }
      }
      json
    }
  )
}

trait_describe <- function(trait) {
  switch(
    trait$type,
    int = "a whole number",
    float = "a number",
    bool = "TRUE or FALSE",
    string = if (is.null(trait$enum)) {
      "a string"
    } else {
      paste(encodeString(trait$enum, quote = "\""), collapse = " or ")
    },
    paste("a", trait$type)
  )
}

#' @rdname traits
#' @export
trait_any <- function(
  default = NULL,
  allow_none = TRUE,
  help = "",
  read_only = FALSE
) {
  new_trait(
    "any",
    default,
    allow_none,
    help,
    read_only,
    to_json = json_any
  )
}

# Any value as JSON: widgets as references to their model, vectors of length
# one as scalars.
json_any <- function(value) {
  if (inherits(value, "jupyter.widget.Widget")) {
    widget_reference(value)
  } else if (is.list(value) && !is.data.frame(value)) {
    lapply(value, json_any)
  } else {
    value
  }
}

#' A trait of the R object only
#'
#' `trait_local()` makes a trait that the frontend doesn't have, as a trait
#' of ipywidgets without `sync=True`: it is checked, set and observed as the
#' others, but never sent to the frontend, nor taken from it. Layout
#' templates such as [AppLayout()] keep the widgets of their areas so.
#'
#' @param trait A trait, such as `trait_bool()`.
#'
#' @returns The trait, marked as local.
#'
#' @examples
#' trait_local(trait_bool(TRUE))
#'
#' @export
trait_local <- function(trait) {
  if (!is_trait(trait)) {
    cli::cli_abort(
      "{.arg trait} must be a trait, not {.obj_type_friendly {trait}}."
    )
  }
  trait$sync <- FALSE
  trait
}
