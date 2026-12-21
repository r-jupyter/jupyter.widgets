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
#' * `$capture(code)`: runs `code`, and shows what it prints, its messages
#'   and warnings, the plot it draws, and its value if visible, as a cell
#'   would. An error is shown, and `$capture()` returns `NULL`.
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
      result <- output_capture(code)
      for (output in result$outputs) {
        private$.append(output)
      }
      if (!is.null(result$rich)) {
        self$display(result$rich)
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

# Runs code as a cell does: what it prints, its messages and warnings, the
# plot it draws on a PNG device, then its value if visible and it has a rich
# representation; otherwise the value is printed, which draws ggplot2 plots.
output_capture <- function(code) {
  file <- tempfile(fileext = ".png")
  width <- getOption("jupyter.widgets.plot.width", 6)
  height <- getOption("jupyter.widgets.plot.height", 4)
  res <- 144
  grDevices::png(file, width = width * res, height = height * res, res = res)
  device <- grDevices::dev.cur()
  grDevices::dev.control("enable")
  on.exit({
    if (device %in% grDevices::dev.list()) {
      grDevices::dev.off(device)
    }
    unlink(file)
  })

  conditions <- character()
  value <- NULL
  rich <- NULL
  text <- utils::capture.output({
    error <- tryCatch(
      withCallingHandlers(
        {
          result <- withVisible(code)
          value <- result$value
          if (result$visible) {
            if (has_rich_representation(result$value)) {
              rich <- result$value
            } else {
              print(result$value)
            }
          }
          NULL
        },
        message = function(m) {
          conditions <<- c(conditions, conditionMessage(m))
          invokeRestart("muffleMessage")
        },
        warning = function(w) {
          conditions <<- c(
            conditions,
            paste0("Warning: ", conditionMessage(w), "\n")
          )
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) e
    )
  })

  outputs <- list()
  if (length(text)) {
    outputs <- c(
      outputs,
      list(stream_output("stdout", paste0(text, "\n", collapse = "")))
    )
  }
  if (!is.null(error)) {
    conditions <- c(
      conditions,
      paste0("Error: ", conditionMessage(error), "\n")
    )
  }
  if (length(conditions)) {
    outputs <- c(
      outputs,
      list(stream_output("stderr", paste(conditions, collapse = "")))
    )
  }

  grDevices::dev.set(device)
  plotted <- length(grDevices::recordPlot()[[1]]) > 0
  grDevices::dev.off(device)
  if (plotted && file.exists(file)) {
    png <- readBin(file, "raw", file.size(file))
    outputs <- c(
      outputs,
      list(list(
        output_type = "display_data",
        data = list(
          "image/png" = jsonlite::base64_enc(png),
          "text/plain" = "<plot>"
        ),
        metadata = list(
          "image/png" = list(width = width * 96, height = height * 96)
        )
      ))
    )
  }

  list(outputs = outputs, value = value, rich = rich)
}

has_rich_representation <- function(x) {
  length(setdiff(hera::mime_types(x), "text/plain")) > 0
}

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
