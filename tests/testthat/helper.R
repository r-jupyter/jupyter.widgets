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
