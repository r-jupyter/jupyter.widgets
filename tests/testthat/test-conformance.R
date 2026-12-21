# The protocol is ipywidgets': each widget's state, as R sends it to the
# frontend, conforms to the specification of ipywidgets' models, the
# schema ipywidgets publishes (fixtures/, as jupyter.widgets.generate ships
# it), and not only to what the generator made of it.

schema <- jsonlite::fromJSON(
  test_path("fixtures", "ipywidgets-8.1.9.json"),
  simplifyVector = FALSE
)

# Arguments that some widgets need.
needs <- list(SelectionSlider = list(options = c("a", "b")))

# The R function of each model of the schema that R has.
model_functions <- function() {
  exports <- getNamespaceExports("jupyter.widgets")
  out <- list()
  for (model in schema) {
    name <- sub("Model$", "", model$model$name)
    if (name %in% exports) {
      out[[model$model$name]] <- name
    }
  }
  out
}

# Whether a value, as the frontend gets it, has the type of an attribute.
conforms <- function(value, spec, comms) {
  type <- spec$type
  if (is.null(value)) {
    return(isTRUE(spec$allow_none))
  }
  if (is.list(type)) {
    return(any(vapply(
      type,
      function(t) conforms(value, list(type = t), comms),
      TRUE
    )))
  }
  scalar <- length(value) == 1L && !is.list(value)
  switch(
    type,
    string = scalar &&
      is.character(value) &&
      (is.null(spec$enum) || value %in% unlist(spec$enum)),
    bool = scalar && is.logical(value),
    int = scalar && is.numeric(value) && value == round(value),
    float = scalar && is.numeric(value),
    reference = scalar &&
      is.character(value) &&
      sub("^IPY_MODEL_", "", value) %in% comms,
    array = (is.list(value) || is.atomic(value)) &&
      (is.null(spec$items) ||
        all(vapply(
          as.list(value),
          function(item) conforms(item, spec$items, comms),
          TRUE
        ))) &&
      (is.null(spec$length) || length(value) == spec$length),
    Date = is.list(value) &&
      setequal(names(value), c("year", "month", "date")),
    Datetime = is.list(value) &&
      all(
        c("year", "month", "date", "hours", "minutes", "seconds") %in%
          names(value)
      ),
    Time = is.list(value) &&
      setequal(names(value), c("hours", "minutes", "seconds", "milliseconds")),
    FALSE
  )
}

test_that("R has a widget for each model of ipywidgets with a view", {
  with_view <- vapply(
    Filter(function(m) !is.null(m$view$name), schema),
    function(m) m$model$name,
    ""
  )
  expect_setequal(intersect(with_view, names(model_functions())), with_view)
})

test_that("each widget opens its comm as the protocol says, with ipywidgets' state", {
  kernel <- hera::local_mock_kernel()
  functions <- model_functions()
  for (model in schema) {
    name <- functions[[model$model$name]]
    if (is.null(name)) {
      next
    }
    widget <- do.call(name, needs[[name]] %||% list())
    open <- kernel$sent(widget$comm)[[1]]
    comms <- vapply(kernel$comms("jupyter.widget"), function(comm) comm$id, "")

    expect_identical(open$type, "open", label = name)
    expect_identical(open$metadata, list(version = "2.1.0"), label = name)
    expect_named(open$data, c("state", "buffer_paths"), label = name)

    state <- open$data$state
    # Binary values are buffers, given by their path in the state
    buffers <- vapply(open$data$buffer_paths, function(path) path[[1]], "")
    attributes <- vapply(model$attributes, function(a) a$name, "")
    # `_view_count` is a trait of ipywidgets' base Widget, which Python
    # syncs too, but that the schema leaves out.
    expect_setequal(
      setdiff(c(names(state), buffers), "_view_count"),
      attributes
    )
    expect_true("_view_count" %in% names(state), label = name)

    for (spec in model$attributes) {
      if (spec$name %in% buffers) {
        expect_identical(spec$type, "bytes", label = paste(name, spec$name))
        next
      }
      expect_true(
        conforms(state[[spec$name]], spec, comms),
        label = paste0(name, "$", spec$name, " is a ", spec$type)
      )
    }
    expect_identical(state$`_model_name`, model$model$name, label = name)
    expect_identical(state$`_model_module`, model$model$module, label = name)
    expect_identical(
      state$`_model_module_version`,
      model$model$version,
      label = name
    )
    expect_identical(state$`_view_name`, model$view$name, label = name)
  }
})

test_that("each widget starts with ipywidgets' defaults", {
  kernel <- hera::local_mock_kernel()
  functions <- model_functions()
  # Where R starts elsewhere, on purpose. A selection's options come first,
  # and a slider of selections needs them.
  deviations <- list(
    SelectionSlider = c("_options_labels", "index")
  )
  for (model in schema) {
    name <- functions[[model$model$name]]
    if (is.null(name)) {
      next
    }
    widget <- do.call(name, needs[[name]] %||% list())
    state <- kernel$sent(widget$comm)[[1]]$data$state
    for (spec in model$attributes) {
      default <- spec$default
      if (
        identical(default, "reference to new instance") ||
          identical(spec$type, "bytes") ||
          spec$name %in% deviations[[name]]
      ) {
        next
      }
      expect_equal(
        state[[spec$name]],
        default,
        label = paste0(name, "$", spec$name),
        ignore_attr = TRUE
      )
    }
  }
})
