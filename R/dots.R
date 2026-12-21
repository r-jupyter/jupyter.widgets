# The widgets given by position in the `...` of a container's function,
# such as `VBox(a, b)`, with rlang's splicing: `VBox(!!!widgets)`. Named
# arguments are most likely misspelled ones, and a bare list was meant to be
# spliced: both are errors that say so.
dots_widgets <- function(..., .call = caller_env()) {
  widgets <- rlang::list2(...)
  fn <- rlang::call_name(rlang::frame_call(.call)) %||% "f"
  named <- rlang::have_name(widgets)
  if (any(named)) {
    cli::cli_abort(
      c(
        "{.arg ...} takes widgets, by position.",
        x = "Can't use the named argument{?s} {.arg {names(widgets)[named]}}.",
        i = "Is it a misspelled argument of {.fn {fn}}?"
      ),
      call = .call
    )
  }
  is_list <- vapply(
    widgets,
    function(x) is.list(x) && !inherits(x, "jupyter.widget.Widget"),
    TRUE
  )
  if (any(is_list)) {
    cli::cli_abort(
      c(
        "{.arg ...} takes widgets, not a list.",
        i = "Splice a list of widgets with {.code !!!}: {.code {fn}(!!!widgets)}."
      ),
      call = .call
    )
  }
  widgets
}
