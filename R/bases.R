#' Buttons
#'
#' @description
#' [Button()] widgets inherit from `jupyter.widget.ButtonBase`, which adds
#' to [Widget]:
#'
#' * `$on_click(handler)`: calls `handler` when the button is clicked, with
#'   the button if it takes an argument. Returns a function that removes the
#'   handler, invisibly.
#' * `$click()`: as if the user clicked the button.
#'
#' @param ... Traits, by name.
#'
#' @examples
#' button <- Button("Click me")
#' button$on_click(function(button) cat("clicked\n"))
#' button$click()
#'
#' @name ButtonBase
#' @aliases jupyter.widget.ButtonBase
NULL

#' @export
jupyter.widget.ButtonBase <- R6::R6Class(
  "jupyter.widget.ButtonBase",
  inherit = jupyter.widget.DOMWidget,
  cloneable = FALSE,

  public = list(
    on_click = function(handler) {
      handler <- rlang::as_function(handler)
      button <- self
      self$on_custom(function(content, buffers) {
        if (identical(content$event, "click")) {
          if (length(formals(handler))) handler(button) else handler()
        }
      })
    },

    click = function() {
      for (handler in private$.custom_handlers) {
        handler(list(event = "click"), list())
      }
      invisible(self)
    }
  )
)

#' Output widgets
#'
#' @description
#' [Output()] widgets show outputs, as a cell does. They inherit from
#' `jupyter.widget.OutputBase`, which adds to [Widget]:
#'
#' * `$display(x)`: shows `x`, with its richest representation, as
#'   [hera::display()] would.
#' * `$append_stdout(text)`, `$append_stderr(text)`: shows text, as printed
#'   output or as messages.
#' * `$capture(code)`: runs `code`, and shows what it prints, its messages,
#'   and its value if visible.
#' * `$clear_output()`: removes the outputs.
#'
#' @name OutputBase
#' @aliases jupyter.widget.OutputBase
#'
#' @examples
#' out <- Output()
#' out$append_stdout("Hello\n")
#' out$display(head(mtcars))
#' length(out$outputs)
#' out$clear_output()
NULL

#' @export
jupyter.widget.OutputBase <- R6::R6Class(
  "jupyter.widget.OutputBase",
  inherit = jupyter.widget.DOMWidget,
  cloneable = FALSE,

  public = list(
    display = function(x) {
      bundle <- hera::mime_bundle(x)
      private$.append(list(
        output_type = "display_data",
        data = if (length(bundle$data)) bundle$data else namedlist(),
        metadata = if (length(bundle$metadata)) bundle$metadata else namedlist()
      ))
    },

    append_stdout = function(text) {
      private$.append(stream_output("stdout", text))
    },

    append_stderr = function(text) {
      private$.append(stream_output("stderr", text))
    },

    capture = function(code) {
      messages <- character()
      text <- utils::capture.output({
        result <- withCallingHandlers(
          withVisible(code),
          message = function(m) {
            messages <<- c(messages, conditionMessage(m))
            invokeRestart("muffleMessage")
          }
        )
      })
      if (length(text)) {
        self$append_stdout(paste0(text, "\n", collapse = ""))
      }
      if (length(messages)) {
        self$append_stderr(paste(messages, collapse = ""))
      }
      if (result$visible) {
        self$display(result$value)
      }
      invisible(result$value)
    },

    clear_output = function() {
      self$outputs <- list()
      invisible(self)
    }
  ),

  private = list(
    .append = function(output) {
      self$outputs <- c(self$outputs, list(output))
      invisible(self)
    }
  )
)

stream_output <- function(name, text) {
  list(output_type = "stream", name = name, text = paste(text, collapse = ""))
}

#' Link traits of widgets in the frontend
#'
#' `jslink()` keeps two traits in sync, both ways, and `jsdlink()` copies the
#' source trait to the target, in the frontend, without R. They return a
#' [Link()] or [DirectionalLink()] widget: close it to stop.
#'
#' @param source,target A list of a widget and the name of one of its traits.
#'
#' @returns A `jupyter.widget.Link` or `jupyter.widget.DirectionalLink`
#'   widget.
#'
#' @examples
#' slider <- IntSlider()
#' text <- IntText()
#' link <- jslink(list(slider, "value"), list(text, "value"))
#'
#' @export
jslink <- function(source, target) {
  Link(
    source = link_end(source, rlang::caller_env()),
    target = link_end(target, rlang::caller_env())
  )
}

#' @rdname jslink
#' @export
jsdlink <- function(source, target) {
  DirectionalLink(
    source = link_end(source, rlang::caller_env()),
    target = link_end(target, rlang::caller_env())
  )
}

link_end <- function(x, call, arg = rlang::caller_arg(x)) {
  ok <- is.list(x) &&
    length(x) == 2L &&
    inherits(x[[1]], "jupyter.widget.Widget") &&
    rlang::is_string(x[[2]])
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a list of a widget and the name of one of its traits.",
      call = call
    )
  }
  if (!x[[2]] %in% x[[1]]$keys()) {
    cli::cli_abort(
      "{.arg {arg}}: the widget has no trait {.val {x[[2]]}}.",
      call = call
    )
  }
  list(x[[1]], x[[2]])
}
