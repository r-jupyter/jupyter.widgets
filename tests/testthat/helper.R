# The last message R sent through a widget's comm, as the frontend gets it.
last_sent <- function(kernel, widget) {
  sent <- kernel$sent(widget$comm)
  sent[[length(sent)]]
}

frontend_update <- function(
  kernel,
  widget,
  ...,
  buffer_paths = list(),
  buffers = list()
) {
  kernel$frontend_send(
    widget$comm,
    list(method = "update", state = list(...), buffer_paths = buffer_paths),
    buffers = buffers
  )
}

# The frontend clicks a button.
frontend_click <- function(kernel, button) {
  kernel$frontend_send(
    button$comm,
    list(method = "custom", content = list(event = "click"))
  )
}

# The outputs that R last sent for an Output widget, as the frontend shows
# them.
sent_outputs <- function(kernel, output) {
  sent <- kernel$sent(output$comm)
  for (message in rev(sent)) {
    state <- if (message$type == "open") {
      message$data$state
    } else {
      message$data$state
    }
    if ("outputs" %in% names(state)) {
      return(state$outputs)
    }
  }
  NULL
}

# What a cell displayed, by MIME type.
displayed <- function(kernel) {
  lapply(kernel$outputs(), function(output) output$data)
}

# A kernel that doesn't say which request it handles, so that R captures the
# outputs of Output widgets rather than the frontend.
local_kernel_without_capture <- function(frame = parent.frame()) {
  capabilities <- hera::xeusr_capabilities()$capability
  hera::local_mock_kernel(
    capabilities = setdiff(capabilities, "parent_header"),
    .local_envir = frame
  )
}

# The function of a model: its name without "Model", but for the date and time
# pickers, named as in ipywidgets.
widget_name <- function(model) {
  sub("(Datetime|^Time)$", "\\1Picker", sub("Model$", "", model))
}
