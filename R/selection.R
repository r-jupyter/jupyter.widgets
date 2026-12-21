#' Selection widgets
#'
#' @description
#' The widgets that select among options, such as [Dropdown()] and
#' [SelectMultiple()], inherit from `jupyter.widget.Selection` (one option)
#' or `jupyter.widget.MultipleSelection` (several). The frontend only knows
#' the labels of the options, and the index of the selection; the widget
#' keeps the options' values in R.
#'
#' * `$options`: the options. A vector or a list. Its names, if any, are the
#'   labels shown; otherwise the values are, as text.
#' * `$value`: the selected value, or values.
#' * `$label`: the label of the selected value, or values.
#' * `$index`: the position of the selection, from 0, as the frontend has it.
#'
#' Observers of `"value"` and `"label"` are notified when the index changes.
#'
#' @param options The options: a vector or a list, whose names are the
#'   labels if it has names.
#' @param value The selected value, or values.
#' @param label The label of the selected value, or values.
#' @param index The position of the selection, from 0.
#' @param ... Other traits, by name.
#' @param .call The call that errors refer to.
#'
#' @examples
#' dropdown <- Dropdown(c(Small = 1, Medium = 2, Large = 3), value = 2)
#' dropdown$label
#' dropdown$value <- 3
#' dropdown$index
#'
#' @name Selection
#' @aliases jupyter.widget.Selection jupyter.widget.MultipleSelection
NULL

#' @export
jupyter.widget.Selection <- R6::R6Class(
  "jupyter.widget.Selection",
  inherit = jupyter.widget.DOMWidget,
  cloneable = FALSE,

  public = list(
    initialize = function(
      options = character(),
      value = NULL,
      label = NULL,
      index = NULL,
      ...,
      .call = caller_env()
    ) {
      private$.options <- selection_options(options, .call)
      private$.named <- !is.null(names(options))
      if (is.null(index) && is.null(value) && is.null(label)) {
        index <- private$.default_index()
      } else {
        index <- private$.find_index(value, label, index, .call)
      }
      if (is.null(index) && !isTRUE(private$traits()$index$allow_none)) {
        name <- sub("^jupyter[.]widget[.]", "", class(self)[[1]])
        cli::cli_abort("{.fn {name}} needs at least one option.", call = .call)
      }
      super$initialize(
        `_options_labels` = names(private$.options),
        index = index,
        ...,
        .call = .call
      )
    }
  ),

  active = list(
    options = function(value) {
      if (missing(value)) {
        return(selection_values(private$.options, private$.named))
      }
      current <- self$value
      private$.options <- selection_options(value, NULL)
      private$.named <- !is.null(names(value))
      index <- tryCatch(
        private$.find_index(current, NULL, NULL, NULL),
        error = function(e) NULL
      )
      if (is.null(index) || !length(index)) {
        index <- private$.default_index()
      }
      private$.set(
        list(`_options_labels` = names(private$.options), index = index),
        call = NULL,
        check_read_only = FALSE
      )
    },
    value = function(value) {
      if (missing(value)) {
        return(private$.value_at(private$.state$index))
      }
      private$.set(
        list(index = private$.find_index(value, NULL, NULL, NULL)),
        call = NULL
      )
    },
    label = function(value) {
      if (missing(value)) {
        return(private$.label_at(private$.state$index))
      }
      private$.set(
        list(index = private$.find_index(NULL, value, NULL, NULL)),
        call = NULL
      )
    },
    index = function(value) private$.binding("index", value)
  ),

  private = list(
    .options = NULL,
    .named = FALSE,
    .multiple = FALSE,

    .default_index = function() {
      if (length(private$.options)) 0L else NULL
    },

    .value_at = function(index) {
      if (is.null(index)) NULL else private$.options[[index + 1L]]
    },

    .label_at = function(index) {
      if (is.null(index)) NULL else names(private$.options)[[index + 1L]]
    },

    .find_index = function(value, label, index, call) {
      n <- length(private$.options)
      if (!is.null(index)) {
        if (!rlang::is_scalar_integerish(index) || index < 0 || index >= n) {
          cli::cli_abort(
            "{.arg index} must be a whole number between 0 and {n - 1}.",
            call = call
          )
        }
        return(as.integer(index))
      }
      if (!is.null(label)) {
        i <- match(label, names(private$.options))
        if (is.na(i)) {
          cli::cli_abort(
            "{.arg label} must be one of {.or {.val {names(private$.options)}}}.",
            call = call
          )
        }
        return(i - 1L)
      }
      if (is.null(value)) {
        return(NULL)
      }
      i <- selection_match(value, private$.options)
      if (is.na(i)) {
        cli::cli_abort("{.arg value} must be one of the options.", call = call)
      }
      i - 1L
    },

    .notify = function(name, old, new) {
      super$.notify(name, old, new)
      if (identical(name, "index")) {
        super$.notify("value", private$.value_at(old), private$.value_at(new))
        super$.notify("label", private$.label_at(old), private$.label_at(new))
      }
    }
  )
)

#' @export
jupyter.widget.MultipleSelection <- R6::R6Class(
  "jupyter.widget.MultipleSelection",
  inherit = jupyter.widget.Selection,
  cloneable = FALSE,

  private = list(
    .multiple = TRUE,

    .default_index = function() {
      trait_default(private$traits()$index)
    },

    .value_at = function(index) {
      # Indexing all the values keeps their type when none is selected.
      selection_values(private$.options, private$.named)[index + 1L]
    },

    .label_at = function(index) {
      names(private$.options)[index + 1L]
    },

    .find_index = function(value, label, index, call) {
      n <- length(private$.options)
      if (!is.null(index)) {
        if (!rlang::is_integerish(index) || any(index < 0 | index >= n)) {
          cli::cli_abort(
            "{.arg index} must be whole numbers between 0 and {n - 1}.",
            call = call
          )
        }
        return(as.integer(index))
      }
      if (!is.null(label)) {
        i <- match(label, names(private$.options))
        if (anyNA(i)) {
          cli::cli_abort(
            "{.arg label} must be among {.val {names(private$.options)}}.",
            call = call
          )
        }
        return(i - 1L)
      }
      if (is.null(value)) {
        return(NULL)
      }
      i <- vapply(
        seq_along(value),
        function(j) selection_match(value[[j]], private$.options),
        integer(1)
      )
      if (anyNA(i)) {
        cli::cli_abort("{.arg value} must be among the options.", call = call)
      }
      i - 1L
    }
  )
)

# Options as a list of values named by their labels.
selection_options <- function(options, call) {
  if (is.factor(options)) {
    options <- as.character(options)
  }
  if (!is.atomic(options) && !is.list(options)) {
    cli::cli_abort(
      "{.arg options} must be a vector or a list, not {.obj_type_friendly {options}}.",
      call = call
    )
  }
  labels <- names(options)
  if (is.null(labels)) {
    labels <- vapply(
      options,
      function(x) paste(format(x), collapse = " "),
      character(1)
    )
  }
  values <- as.list(options)
  names(values) <- labels
  values
}

# The values of options, as a vector when they are all scalars of a type,
# named by their labels if the options had names.
selection_values <- function(options, named = TRUE) {
  if (!named) {
    names(options) <- NULL
  }
  if (length(options) && all(lengths(options) == 1L)) {
    values <- unlist(options, use.names = named)
    if (is.atomic(values)) {
      return(values)
    }
  }
  options
}

selection_match <- function(value, options) {
  for (i in seq_along(options)) {
    if (identical(options[[i]], value)) {
      return(i)
    }
  }
  # Numbers match whatever their type, as 2 and 2L.
  for (i in seq_along(options)) {
    if (
      is.numeric(value) &&
        is.numeric(options[[i]]) &&
        isTRUE(all.equal(options[[i]], value))
    ) {
      return(i)
    }
  }
  NA_integer_
}
