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
#' * `$clear_output(wait = FALSE)`: removes the outputs, or with `wait`, only
#'   when the next output comes, so that replacing it doesn't flicker.
#'
#' In a kernel that says which request it handles (the `parent_header`
#' capability, see [hera::xeusr_capabilities()]), the frontend captures the
#' outputs, as with ipywidgets: they show while the code runs, with all its
#' plots, and what it shows with [hera::display()]. `$outputs` is then what
#' the frontend sends back, so it is up to date from the next cell or event
#' only. Elsewhere, R captures them and shows them when the code is done,
#' with the last plot only.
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
      if (private$.live()) {
        private$.route(hera::display(x))
        return(invisible(self))
      }
      bundle <- hera::mime_bundle(x)
      private$.append(list(
        output_type = "display_data",
        data = if (length(bundle$data)) bundle$data else namedlist(),
        metadata = if (length(bundle$metadata)) bundle$metadata else namedlist()
      ))
    },

    append_stdout = function(text) {
      if (private$.live()) {
        private$.route(cat(text, sep = ""))
        return(invisible(self))
      }
      private$.append(stream_output("stdout", text))
    },

    append_stderr = function(text) {
      if (private$.live()) {
        private$.route(cat(text, sep = "", file = stderr()))
        return(invisible(self))
      }
      private$.append(stream_output("stderr", text))
    },

    capture = function(code) {
      if (private$.live()) {
        return(invisible(private$.route(output_run(code))))
      }
      result <- output_capture(code)
      for (output in result$outputs) {
        private$.append(output)
      }
      if (!is.null(result$rich)) {
        self$display(result$rich)
      }
      invisible(result$value)
    },

    clear_output = function(wait = FALSE) {
      if (private$.live()) {
        private$.route(hera::clear_output(wait = wait))
      } else {
        self$outputs <- list()
      }
      invisible(self)
    }
  ),

  private = list(
    .append = function(output) {
      self$outputs <- c(self$outputs, list(output))
      invisible(self)
    },

    # Whether the frontend captures the outputs, from the id of the request
    # they belong to.
    .live = function() {
      !is.null(self$comm) &&
        !private$.closed &&
        hera::xeusr_has_capability("parent_header")
    },

    # Runs code while the frontend sends the outputs of the current request
    # here. Text, displays and comm messages reach it in the order R sends
    # them, so what comes before and after stays out.
    .route = function(code) {
      # In a callback, the frontend's message rather than the widget's cell:
      # the frontend always knows it, also after the page is reloaded.
      request <- the$request %||% hera::parent_header()
      previous <- self$msg_id
      private$.set_msg_id(request$msg_id)
      on.exit(private$.set_msg_id(previous))
      hera::with_parent_header(request, code)
    },

    # Sent at once, even within $hold_sync(): the outputs follow.
    .set_msg_id = function(id) {
      changes <- private$.assign(list(msg_id = id), call = NULL)
      if (length(changes)) {
        private$.send_state(private$.json_state("msg_id"))
        private$.notify_all(changes)
      }
    }
  )
)

# Runs code as a cell does, publishing as it goes: its messages and warnings
# when they come, each plot when the next page starts or the code ends, then
# its value if visible. An error is shown, and the value is then NULL.
output_run <- function(code) {
  flush_plots <- local_plots()
  tryCatch(
    withCallingHandlers(
      {
        result <- withVisible(code)
        if (result$visible) {
          if (has_rich_representation(result$value)) {
            hera::display(result$value)
          } else {
            print(result$value)
          }
        }
        result$value
      },
      warning = function(w) {
        cat("Warning: ", conditionMessage(w), "\n", sep = "", file = stderr())
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      flush_plots()
      cat("Error: ", conditionMessage(e), "\n", sep = "", file = stderr())
      NULL
    }
  )
}

# Until the calling function returns, plots go to a device of their own,
# which is published page by page: outside a cell, in a widget's callback,
# the kernel has none. Returns a function that publishes the current page.
local_plots <- function(frame = parent.frame()) {
  previous <- grDevices::dev.cur()
  size <- plot_size()
  grDevices::pdf(NULL, width = size$width, height = size$height)
  device <- grDevices::dev.cur()
  grDevices::dev.control("enable")

  published <- NULL
  publish <- function() {
    if (grDevices::dev.cur() != device) {
      return(invisible())
    }
    plot <- grDevices::recordPlot()
    if (!draws(plot) || identical(plot[[1]], published)) {
      return(invisible())
    }
    published <<- plot[[1]]
    hera::display_data(
      data = list(
        "image/png" = plot_png(plot, size),
        "text/plain" = "<plot>"
      ),
      metadata = list(
        "image/png" = list(width = size$width * 96, height = size$height * 96)
      )
    )
  }
  # Only when the next plot starts a page: not between the panels of
  # par(mfrow =) or layout().
  before_plot <- function(...) {
    if (grDevices::dev.cur() == device && graphics::par("page")) {
      new_page()
    }
  }
  new_page <- function(...) {
    publish()
    published <<- NULL
  }
  setHook("before.plot.new", before_plot)
  setHook("before.grid.newpage", new_page)

  withr::defer(
    {
      remove_hook("before.plot.new", before_plot)
      remove_hook("before.grid.newpage", new_page)
      tryCatch(
        publish(),
        finally = {
          if (device %in% grDevices::dev.list()) {
            grDevices::dev.off(device)
          }
          if (previous %in% grDevices::dev.list()) {
            grDevices::dev.set(previous)
          }
        }
      )
    },
    envir = frame
  )
  invisible(publish)
}

remove_hook <- function(name, hook) {
  hooks <- getHook(name)
  setHook(name, Filter(function(h) !identical(h, hook), hooks), "replace")
}

plot_size <- function() {
  list(
    width = getOption("jupyter.widgets.plot.width", 6),
    height = getOption("jupyter.widgets.plot.height", 4),
    res = 144
  )
}

# Whether a recorded plot draws: par(), layout() and palette() alone are
# recorded too, and Windows makes a blank page of them.
draws <- function(plot) {
  settings <- c("C_par", "C_layout", "palette", "palette2")
  for (entry in plot[[1]]) {
    # The routine for graphics, and a function or a call for some of grid
    routine <- entry[[2]][[1]]
    if (!is.list(routine) || !routine$name %in% settings) {
      return(TRUE)
    }
  }
  FALSE
}

# A recorded plot as a PNG, in base64.
plot_png <- function(plot, size) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  device <- grDevices::dev.cur()
  grDevices::png(
    file,
    width = size$width * size$res,
    height = size$height * size$res,
    res = size$res
  )
  tryCatch(
    grDevices::replayPlot(plot),
    finally = {
      grDevices::dev.off()
      grDevices::dev.set(device)
    }
  )
  jsonlite::base64_enc(readBin(file, "raw", file.size(file)))
}

# Runs code as a cell does: what it prints, its messages and warnings, the
# plot it draws on a PNG device, then its value if visible and it has a rich
# representation; otherwise the value is printed, which draws ggplot2 plots.
output_capture <- function(code) {
  file <- tempfile(fileext = ".png")
  size <- plot_size()
  width <- size$width
  height <- size$height
  res <- size$res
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
