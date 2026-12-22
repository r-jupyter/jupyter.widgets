# The widgets whose comm is open, by model id, as ipywidgets'
# `Widget.widgets`: the frontend may ask for their state at any time, and
# refers to them by id.
the <- new.env(parent = emptyenv())
the$widgets <- new.env(parent = emptyenv())
the$manager <- NULL
# The header of the frontend's message that callbacks are running for.
the$request <- NULL

# The header of the cell that runs, or whose widget's callbacks run, or NULL
# if the kernel doesn't say.
request_cell <- function() {
  if (hera::xeusr_has_capability("parent_header")) hera::parent_header()
}

widget_get <- function(model_id) {
  the$widgets[[model_id]]
}

widget_register <- function(widget) {
  assign(widget$model_id, widget, envir = the$widgets)
}

widget_unregister <- function(model_id) {
  if (exists(model_id, envir = the$widgets, inherits = FALSE)) {
    rm(list = model_id, envir = the$widgets)
  }
}

#' The open widgets
#'
#' @description
#' `widgets()` lists the widgets whose comm is open, by model id. They stay
#' alive, even with no R variable referring to them, until they are closed:
#' the frontend may show them, or ask for their state, at any time.
#' `widgets_close_all()` closes them all.
#'
#' @returns `widgets()`: a list of widgets, named by model id.
#'   `widgets_close_all()`: `NULL`, invisibly.
#'
#' @export
widgets <- function() {
  as.list(the$widgets, all.names = TRUE, sorted = TRUE)
}

#' @rdname widgets
#' @export
widgets_close_all <- function() {
  for (widget in widgets()) {
    widget$close()
  }
  invisible(NULL)
}

# A new comm for a widget, or NULL outside a kernel, where widgets work
# without a frontend. The comm targets are registered with the first comm of
# each comm manager: a new kernel, or a new mock kernel in tests, starts
# with no widgets.
widget_comm_new <- function(description = "") {
  if (!hera::xeusr_has_capability("comm")) {
    return(NULL)
  }
  manager <- hera::CommManager
  if (!identical(manager, the$manager)) {
    the$manager <- manager
    the$widgets <- new.env(parent = emptyenv())
    widget_register_targets()
  }
  hera::comm_new("jupyter.widget", description)
}

widget_register_targets <- function() {
  # The frontend does not create widget models in the kernel: R does.
  hera::comm_register_target("jupyter.widget", function(comm, message) {})
  hera::comm_register_target("jupyter.widget.control", control_comm_open)
}

# The control comm, through which a frontend asks for the state of all the
# widgets at once, for example when a notebook is reloaded.
control_comm_open <- function(comm, message) {
  comm$on_message(function(message) {
    method <- message$content$data$method
    if (identical(method, "request_states")) {
      control_send_states(comm)
    }
  })
}

control_send_states <- function(comm) {
  states <- namedlist()
  for (widget in widgets()) {
    private <- widget$.__enclos_env__$private
    states[[widget$model_id]] <- list(
      model_name = private$.state[["_model_name"]],
      model_module = private$.state[["_model_module"]],
      model_module_version = private$.state[["_model_module_version"]],
      state = private$.json_state()
    )
  }
  json <- json_remove_buffers(states)
  comm$send(
    data = list(
      method = "update_states",
      states = if (length(json$state)) json$state else namedlist(),
      buffer_paths = json$paths
    ),
    buffers = json$buffers
  )
}
