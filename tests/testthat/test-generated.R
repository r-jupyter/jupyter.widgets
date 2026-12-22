# Every generated widget can be created, outside a kernel and in one, and
# sends its state as JSON.
# Arguments that some widgets need.
needs <- list(SelectionSlider = list(options = c("a", "b")))

create <- function(name) {
  fun <- get(name, asNamespace("jupyter.widgets"))
  do.call(fun, needs[[name]] %||% list())
}

generated <- function() {
  exports <- getNamespaceExports("jupyter.widgets")
  classes <- grep("^jupyter[.]widget[.]", exports, value = TRUE)
  bases <- paste0(
    "jupyter.widget.",
    c(
      "Widget",
      "DOMWidget",
      "Selection",
      "MultipleSelection",
      "ButtonBase",
      "Interactive",
      "LayoutTemplate",
      # Not generated: GridBox widgets, tested in test-templates.R
      "AppLayout",
      "TwoByTwoLayout",
      "GridspecLayout",
      "OutputBase",
      "Media",
      # Not generated: tested in test-anywidget.R
      "AnyWidget"
    )
  )
  sort(sub("^jupyter[.]widget[.]", "", setdiff(classes, bases)))
}

test_that("each widget has a function and a class", {
  names <- generated()
  expect_gt(length(names), 60)
  for (name in names) {
    expect_true(
      is.function(get(name, asNamespace("jupyter.widgets"))),
      label = name
    )
  }
})

test_that("each widget is created with its defaults, outside a kernel", {
  for (name in generated()) {
    widget <- create(name)
    expect_s3_class(widget, paste0("jupyter.widget.", name))
    for (key in widget$keys()) {
      expect_no_error(widget$state(key))
    }
  }
})

test_that("each widget opens its comm in a kernel", {
  kernel <- hera::local_mock_kernel()
  for (name in generated()) {
    widget <- create(name)
    open <- kernel$sent(widget$comm)[[1]]
    expect_identical(open$type, "open", label = name)
    expect_identical(
      widget_name(open$data$state$`_model_name`),
      name,
      label = name
    )
  }
})
