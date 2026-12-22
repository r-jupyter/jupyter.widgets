#' @importFrom hera mime_types
#' @export
mime_types.jupyter.widget.DOMWidget <- function(x) {
  c("application/vnd.jupyter.widget-view+json", "text/plain")
}

#' @importFrom hera mime_bundle
#' @export
mime_bundle.jupyter.widget.DOMWidget <- function(
  x,
  mimetypes = mime_types(x),
  ...
) {
  data <- namedlist()
  view <- "application/vnd.jupyter.widget-view+json"
  if (view %in% mimetypes && !is.null(x$model_id)) {
    x$.__enclos_env__$private$.show_in(request_cell())
    data[[view]] <- list(
      version_major = 2L,
      version_minor = 1L,
      model_id = x$model_id
    )
  }
  if ("text/plain" %in% mimetypes) {
    data[["text/plain"]] <- widget_label(x)
  }
  list(data = data, metadata = namedlist())
}
