test_that("widgets work outside a kernel, without a frontend", {
  slider <- IntSlider(value = 5, max = 10)
  expect_null(slider$model_id)
  expect_identical(slider$value, 5L)
  slider$value <- 7
  expect_identical(slider$value, 7L)
  expect_s3_class(slider$layout, "jupyter.widget.Layout")
  expect_s3_class(slider$style, "jupyter.widget.SliderStyle")
  expect_snapshot(slider)
})

test_that("values are checked, and invalid ones never sent", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  n <- length(kernel$sent(slider$comm))
  expect_snapshot(error = TRUE, {
    IntSlider(value = 1.5)
    IntSlider(orientation = "diagonal")
    IntSlider(nope = 1)
    slider$value <- "a"
    slider$update(value = 1, nope = 2)
    slider$`_model_name` <- "x"
  })
  # Nothing changed, nothing sent
  expect_identical(slider$value, 0L)
  expect_length(kernel$sent(slider$comm), n)
})

test_that("$update() sets several traits, in one message", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  n <- length(kernel$sent(slider$comm))
  slider$update(min = 10, max = 20, value = 15)
  expect_length(kernel$sent(slider$comm), n + 1L)
  expect_identical(
    last_sent(kernel, slider)$data,
    list(
      method = "update",
      state = list(min = 10L, max = 20L, value = 15L),
      buffer_paths = list()
    )
  )
  expect_identical(
    slider$state()[c("min", "max", "value")],
    list(min = 10L, max = 20L, value = 15L)
  )
  expect_identical(slider$state("value"), 15L)
  expect_true(all(c("value", "layout", "_model_name") %in% slider$keys()))
})

test_that("observers are called with the changes, of R and of the frontend", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  changes <- list()
  remove <- slider$observe(
    c("value", "max"),
    function(name, old, new, owner, ...) {
      changes[[length(changes) + 1L]] <<- list(
        name = name,
        old = old,
        new = new
      )
      expect_identical(owner, slider)
    }
  )
  slider$value <- 3
  slider$value <- 3
  frontend_update(kernel, slider, max = 50L)
  slider$min <- 1
  expect_identical(
    changes,
    list(
      list(name = "value", old = 0L, new = 3L),
      list(name = "max", old = 100L, new = 50L)
    )
  )
  remove()
  slider$value <- 4
  expect_length(changes, 2)
})

test_that("observers can take only what they need", {
  slider <- IntSlider()
  seen <- NULL
  slider$observe("value", function(new, ...) seen <<- new)
  slider$value <- 2
  expect_identical(seen, 2L)
})

test_that("traits can be NULL when they allow it", {
  slider <- IntSlider(tooltip = "hello")
  slider$tooltip <- NULL
  expect_null(slider$tooltip)
  expect_snapshot(error = TRUE, slider$value <- NULL)
})

test_that("non-syntactic traits have bindings", {
  play <- Play(`repeat` = TRUE)
  expect_true(play$`repeat`)
  box <- Box()
  box$add_class("a")
  box$add_class(c("b", "a"))
  expect_identical(box$`_dom_classes`, c("a", "b"))
  box$remove_class("a")
  expect_identical(box$`_dom_classes`, "b")
})

test_that("containers hold widgets, sent as references", {
  kernel <- hera::local_mock_kernel()
  a <- IntSlider()
  b <- Text()
  box <- VBox(a, b)
  expect_identical(box$children, list(a, b))
  expect_identical(
    unlist(kernel$sent(box$comm)[[1]]$data$state$children),
    paste0("IPY_MODEL_", c(a$model_id, b$model_id))
  )
  # A reference from the frontend is the widget
  frontend_update(
    kernel,
    box,
    children = list(paste0("IPY_MODEL_", b$model_id))
  )
  expect_identical(box$children, list(b))
  expect_snapshot(error = TRUE, VBox(a, 1))
})

test_that("containers take their children by position, or spliced", {
  kernel <- hera::local_mock_kernel()
  a <- IntSlider()
  b <- Text()
  widgets <- list(a, b)
  box <- HBox(!!!widgets, box_style = "info")
  expect_identical(box$children, widgets)
  expect_identical(box$box_style, "info")
  expect_identical(
    unlist(kernel$sent(box$comm)[[1]]$data$state$children),
    paste0("IPY_MODEL_", c(a$model_id, b$model_id))
  )
  expect_identical(VBox()$children, list())
  tab <- Tab(a, b, titles = c("A", "B"))
  expect_identical(tab$children, widgets)
  expect_identical(tab$titles, c("A", "B"))

  # A list, and named arguments, which are most likely misspelled
  expect_snapshot(error = TRUE, {
    VBox(widgets)
    VBox(a, box_styl = "info")
  })
})

test_that("widgets of other packages extend the classes, and open their own models", {
  kernel <- hera::local_mock_kernel()
  Counter <- R6::R6Class(
    "Counter",
    cloneable = FALSE,
    inherit = jupyter.widget.DOMWidget,
    active = list(count = function(value) private$.binding("count", value)),
    private = list(
      traits = function() {
        traits_extend(
          super$traits(),
          `_model_name` = trait_string("CounterModel", read_only = TRUE),
          `_model_module` = trait_string("my-counter", read_only = TRUE),
          count = trait_int(0L)
        )
      }
    )
  )
  counter <- Counter$new(count = 2)
  expect_identical(counter$count, 2L)
  expect_identical(counter$`_model_name`, "CounterModel")
  expect_s3_class(counter$layout, "jupyter.widget.Layout")
  state <- kernel$sent(counter$comm)[[1]]$data$state
  expect_identical(state$`_model_name`, "CounterModel")
  expect_identical(state$`_model_module`, "my-counter")
  expect_identical(state$count, 2L)
})

test_that("callbacks publish in the cell that shows the widget", {
  kernel <- hera::local_mock_kernel()
  as_cell <- function(id, code) {
    hera::with_parent_header(
      list(msg_id = id, msg_type = "execute_request"),
      code
    )
  }
  seen <- NULL
  as_cell("created", {
    button <- Button("Go")
    slider <- IntSlider()
    button$on_click(function() seen <<- hera::parent_header()$msg_id)
    slider$observe("value", function(...) {
      seen <<- hera::parent_header()$msg_id
    })
    other <- Button("Not shown")
    other$on_click(function() seen <<- hera::parent_header()$msg_id)
  })
  as_cell("shown", hera::display(VBox(HBox(button), slider)))

  frontend_click(kernel, button)
  expect_identical(seen, "shown")
  seen <- NULL
  frontend_update(kernel, slider, value = 3L)
  expect_identical(seen, "shown")
  frontend_click(kernel, other)
  expect_identical(seen, "created")

  # Output widgets capture with the frontend's message, which it always knows
  out <- Output()
  button$on_click(function() out$capture(seen <<- out$msg_id))
  frontend_click(kernel, button)
  expect_match(seen, "^0msg")
  expect_null(the$request)
})

test_that("callbacks run in a kernel that doesn't say its request", {
  kernel <- local_kernel_without_capture()
  button <- Button("Go")
  clicked <- FALSE
  button$on_click(function() clicked <<- TRUE)
  hera::display(button)
  frontend_click(kernel, button)
  expect_true(clicked)
})

test_that("$focus() and $blur() ask the frontend", {
  kernel <- hera::local_mock_kernel()
  text <- Text()
  expect_identical(text$focus(), text)
  expect_identical(last_sent(kernel, text)$data$content, list(do = "focus"))
  text$blur()
  expect_identical(last_sent(kernel, text)$data$content, list(do = "blur"))
})
