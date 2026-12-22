#' Interact with a function
#'
#' @description
#' `interact()` shows controls for the arguments of a function, and its
#' result, updated when they change, as ipywidgets' `interact()` does.
#' `interactive_widget()` creates the widget without showing it. It is
#' ipywidgets' `interactive()`, renamed so as not to mask [base::interactive()].
#' `interact_manual()` updates the result only when its button is clicked.
#'
#' Each argument is a control, given in `...` or by the function's default
#' value, from an abbreviation:
#'
#' * a widget is used as it is;
#' * `TRUE` or `FALSE`: a [Checkbox()];
#' * a string: a [Text()];
#' * a number: a slider, [IntSlider()] for a whole number, [FloatSlider()]
#'   otherwise, around the value;
#' * `c(min, max)` or `c(min, max, step)`: a slider over that range, of whole
#'   numbers if they all are;
#' * a vector of several strings, a factor, or a list: a [Dropdown()] of its
#'   elements, labelled by their names if they have any;
#' * a date: a [DatePicker()];
#' * `fixed(value)`: no control, `value` is passed as it is.
#'
#' The result is shown in an [Output()] widget, as a cell shows it: what the
#' function prints, its messages, its plot, and its value.
#'
#' @param f A function.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Controls or
#'   abbreviations, named by argument of `f`.
#' @param .manual Whether to update only when a button is clicked.
#' @param .button The label of that button.
#' @param x A value.
#'
#' @returns `interactive_widget()`, `interact_manual()`: a
#'   `jupyter.widget.Interactive` widget, a [VBox()] of the controls and the
#'   output, with the fields `$controls`, a named list of widgets, `$output`,
#'   `$args`, the current arguments, and `$result`, the last value of `f`, and
#'   the method `$run()`. `interact()` shows it and returns it invisibly.
#'   `fixed()`: `x`, marked not to have a control.
#'
#' @examples
#' f <- function(n = 10L, colour = c("red", "blue"), title = "Hello") {
#'   cat(title, "\n")
#'   n * 2
#' }
#' w <- interactive_widget(f, n = c(1, 100))
#' w$controls$n$value <- 20
#' w$result
#'
#' @export
interact <- function(f, ..., .manual = FALSE, .button = "Run") {
  widget <- interactive_widget(f, ..., .manual = .manual, .button = .button)
  hera::display(widget)
  invisible(widget)
}

#' @rdname interact
#' @export
interactive_widget <- function(
  f,
  ...,
  .manual = FALSE,
  .button = "Run"
) {
  jupyter.widget.Interactive$new(
    f,
    ...,
    .manual = .manual,
    .button = .button,
    .call = current_env()
  )
}

#' @rdname interact
#' @export
interact_manual <- function(f, ..., .button = "Run") {
  interact(f, ..., .manual = TRUE, .button = .button)
}

#' @rdname interact
#' @export
fixed <- function(x) {
  structure(list(value = x), class = "jupyter_widgets_fixed")
}

#' Output updated from controls
#'
#' `interactive_output()` shows the result of a function in an [Output()]
#' widget, and shows it again whenever one of the controls changes. Lay the
#' controls out as you like: unlike [interactive_widget()], it only makes the
#' output.
#'
#' @param f A function.
#' @param controls A named list of widgets, each the control of the argument
#'   of `f` of its name, which gets its `$value`.
#'
#' @returns An `Output` widget.
#'
#' @examples
#' a <- IntSlider(value = 1)
#' b <- IntSlider(value = 2)
#' out <- interactive_output(function(a, b) a + b, list(a = a, b = b))
#' HBox(VBox(a, b), out)
#'
#' @export
interactive_output <- function(f, controls) {
  f <- rlang::as_function(f)
  check_controls(controls)
  out <- Output()
  run <- function(...) {
    args <- lapply(controls, function(control) control$value)
    out$hold_sync({
      out$clear_output()
      out$capture(do.call(f, args))
    })
  }
  for (control in controls) {
    control$observe("value", run)
  }
  run()
  out
}

check_controls <- function(controls, call = caller_env()) {
  ok <- is.list(controls) &&
    rlang::is_named(controls) &&
    all(vapply(controls, inherits, TRUE, "jupyter.widget.Widget"))
  if (!ok) {
    cli::cli_abort(
      "{.arg controls} must be a list of widgets, named by argument.",
      call = call
    )
  }
}

#' @rdname interact
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.Interactive <- R6::R6Class(
  "jupyter.widget.Interactive",
  inherit = jupyter.widget.VBox,
  cloneable = FALSE,

  public = list(
    initialize = function(
      f,
      ...,
      .manual = FALSE,
      .button = "Run",
      .call = caller_env()
    ) {
      private$.f <- rlang::as_function(f, call = .call)
      abbreviations <- interact_abbreviations(
        private$.f,
        rlang::list2(...),
        .call
      )
      private$.fixed <- Filter(
        function(x) inherits(x, "jupyter_widgets_fixed"),
        abbreviations
      )
      controls <- abbreviations[
        !names(abbreviations) %in% names(private$.fixed)
      ]
      private$.controls <- Map(
        widget_from_abbreviation,
        controls,
        names(controls),
        MoreArgs = list(call = .call)
      )
      private$.output <- Output()

      children <- unname(private$.controls)
      if (.manual) {
        button <- Button(.button)
        button$on_click(function() self$run())
        children <- c(children, list(button))
      } else {
        for (control in private$.controls) {
          control$observe("value", function(...) self$run())
        }
      }
      super$initialize(
        children = c(children, list(private$.output)),
        .call = .call
      )
      if (!.manual) {
        self$run()
      }
    },

    run = function() {
      private$.result <- NULL
      out <- private$.output
      out$hold_sync({
        out$clear_output()
        private$.result <- out$capture(do.call(private$.f, self$args))
      })
      invisible(private$.result)
    }
  ),

  active = list(
    controls = function(value) read_only(private$.controls, value),
    output = function(value) read_only(private$.output, value),
    result = function(value) read_only(private$.result, value),
    args = function(value) {
      args <- c(
        lapply(private$.controls, function(control) control$value),
        lapply(private$.fixed, function(x) x$value)
      )
      read_only(args, value)
    }
  ),

  private = list(
    .f = NULL,
    .controls = NULL,
    .fixed = NULL,
    .output = NULL,
    .result = NULL
  )
)

# The abbreviation of each argument: given in `...`, or the default value of
# the argument. Arguments without either are an error.
interact_abbreviations <- function(f, given, call) {
  if (length(given) && !rlang::is_named(given)) {
    cli::cli_abort("The controls in {.arg ...} must be named.", call = call)
  }
  formals <- formals(f)
  if (!"..." %in% names(formals)) {
    unknown <- setdiff(names(given), names(formals))
    if (length(unknown)) {
      cli::cli_abort(
        "{.arg f} has no argument{?s} {.arg {unknown}}.",
        call = call
      )
    }
  }
  names <- union(setdiff(names(formals), "..."), names(given))
  out <- list()
  for (name in names) {
    if (name %in% names(given)) {
      out[name] <- list(given[[name]])
    } else if (!rlang::is_missing(formals[[name]])) {
      out[name] <- list(eval(formals[[name]], environment(f)))
    } else {
      cli::cli_abort(
        "Argument {.arg {name}} of {.arg f} needs a control, or a default value.",
        call = call
      )
    }
  }
  out
}

widget_from_abbreviation <- function(x, name, call) {
  if (inherits(x, "jupyter.widget.Widget")) {
    return(x)
  }
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (inherits(x, "Date") && length(x) == 1L) {
    return(DatePicker(value = x, description = name))
  }
  if (rlang::is_bool(x)) {
    return(Checkbox(value = x, description = name))
  }
  if (rlang::is_string(x)) {
    return(Text(value = x, description = name))
  }
  if (is.numeric(x) && length(x) %in% 1:3 && !anyNA(x)) {
    return(slider_from_abbreviation(x, name))
  }
  if ((is.atomic(x) || is.list(x)) && length(x) > 1L) {
    return(Dropdown(x, description = name))
  }
  cli::cli_abort(
    c(
      "Can't make a control for {.arg {name}} from {.obj_type_friendly {x}}.",
      i = "Give a widget, or see {.help jupyter.widgets::interact} for the abbreviations."
    ),
    call = call
  )
}

# As ipywidgets: a value v gives a slider from -v to 3v, a range one over it.
slider_from_abbreviation <- function(x, name) {
  whole <- rlang::is_integerish(x)
  if (length(x) == 1L) {
    value <- x
    range <- if (x > 0) {
      c(-x, 3 * x)
    } else if (x < 0) {
      c(3 * x, -x)
    } else {
      c(0, 1)
    }
    step <- if (whole) 1 else (range[[2]] - range[[1]]) / 100
  } else {
    range <- x[1:2]
    if (range[[1]] >= range[[2]]) {
      cli::cli_abort(
        "The range of {.arg {name}} must go from a smaller to a larger number."
      )
    }
    step <- if (length(x) == 3L) {
      x[[3]]
    } else if (whole) {
      1
    } else {
      (range[[2]] - range[[1]]) / 100
    }
    value <- range[[1]] + floor((range[[2]] - range[[1]]) / 2 / step) * step
  }
  if (whole) {
    IntSlider(
      value = value,
      min = range[[1]],
      max = range[[2]],
      step = step,
      description = name
    )
  } else {
    FloatSlider(
      value = value,
      min = range[[1]],
      max = range[[2]],
      step = step,
      description = name
    )
  }
}

# A read-only field. Assigning it the value it has is allowed, as R does when
# a field is changed in place, such as `w$controls$n$value <- 3`.
read_only <- function(current, value, call = caller_env()) {
  if (!missing(value) && !identical(value, current)) {
    cli::cli_abort("This field is read only.", call = NULL)
  }
  current
}
