test_that("a widget opens a comm with its state", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider(value = 5, description = "x")
  expect_type(slider$model_id, "character")

  open <- kernel$sent(slider$comm)[[1]]
  expect_identical(open$type, "open")
  expect_identical(open$metadata, list(version = "2.1.0"))
  state <- open$data$state
  expect_identical(state$value, 5L)
  expect_identical(state$`_model_name`, "IntSliderModel")
  expect_identical(state$`_view_name`, "IntSliderView")
  expect_identical(state$`_model_module`, "@jupyter-widgets/controls")
  expect_identical(state$layout, paste0("IPY_MODEL_", slider$layout$model_id))
  expect_identical(state$`_dom_classes`, list())
  expect_true("tabbable" %in% names(state))
  expect_null(state$tabbable)

  # The layout was opened before the slider that refers to it
  ids <- vapply(kernel$comms("jupyter.widget"), function(comm) comm$id, "")
  expect_lt(match(slider$layout$model_id, ids), match(slider$model_id, ids))
})

test_that("setting a trait sends an update", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  slider$value <- 6
  expect_identical(
    last_sent(kernel, slider)$data,
    list(method = "update", state = list(value = 6L), buffer_paths = list())
  )
  slider$update(min = 1, max = 9)
  expect_identical(
    last_sent(kernel, slider)$data$state,
    list(min = 1L, max = 9L)
  )

  # No change, no message
  n <- length(kernel$sent(slider$comm))
  slider$value <- 6
  expect_length(kernel$sent(slider$comm), n)
})

test_that("$hold_sync() sends changes in one message", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  n <- length(kernel$sent(slider$comm))
  slider$hold_sync({
    slider$value <- 3
    slider$max <- 10
    slider$value <- 4
  })
  sent <- kernel$sent(slider$comm)
  expect_length(sent, n + 1L)
  expect_identical(sent[[n + 1L]]$data$state, list(value = 4L, max = 10L))
})

test_that("the frontend's updates are echoed, assigned and observed", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  seen <- NULL
  slider$observe("value", function(new, ...) seen <<- new)
  frontend_update(kernel, slider, value = 9L)
  expect_identical(slider$value, 9L)
  expect_identical(seen, 9L)
  expect_identical(
    last_sent(kernel, slider)$data,
    list(
      method = "echo_update",
      state = list(value = 9L),
      buffer_paths = list()
    )
  )
})

test_that("an observer's changes are sent after the echo", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  slider$observe("value", function(new, ...) slider$max <- new * 2L)
  frontend_update(kernel, slider, value = 60L)
  sent <- kernel$sent(slider$comm)
  n <- length(sent)
  expect_identical(sent[[n - 1L]]$data$method, "echo_update")
  expect_identical(sent[[n]]$data$state, list(max = 120L))
})

test_that("echoes can be turned off", {
  kernel <- hera::local_mock_kernel()
  withr::local_options(jupyter.widgets.echo = FALSE)
  slider <- IntSlider()
  n <- length(kernel$sent(slider$comm))
  frontend_update(kernel, slider, value = 9L)
  expect_length(kernel$sent(slider$comm), n)
  expect_identical(slider$value, 9L)
})

test_that("invalid values from the frontend are sent back", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider(value = 2)
  expect_snapshot(frontend_update(kernel, slider, value = "a"))
  expect_identical(slider$value, 2L)
  expect_identical(last_sent(kernel, slider)$data$state, list(value = 2L))
})

test_that("the frontend can ask for the state", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  kernel$frontend_send(slider$comm, list(method = "request_state"))
  sent <- last_sent(kernel, slider)$data
  expect_identical(sent$method, "update")
  expect_setequal(names(sent$state), slider$keys())
})

test_that("the control comm sends the state of all widgets", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  image <- Image(value = as.raw(1:3))
  control <- kernel$frontend_open("jupyter.widget.control")
  kernel$frontend_send(control, list(method = "request_states"))
  sent <- kernel$sent(control)[[1]]
  states <- sent$data$states
  expect_identical(sent$data$method, "update_states")
  expect_true(all(c(slider$model_id, image$model_id) %in% names(states)))
  expect_identical(states[[slider$model_id]]$model_name, "IntSliderModel")
  expect_identical(states[[slider$model_id]]$state$value, 0L)
  expect_identical(
    sent$data$buffer_paths,
    list(list(image$model_id, "state", "value"))
  )
  expect_identical(sent$buffers, list(as.raw(1:3)))
})

test_that("bytes are binary buffers, both ways", {
  kernel <- hera::local_mock_kernel()
  image <- Image(value = as.raw(1:3))
  open <- kernel$sent(image$comm)[[1]]
  expect_false("value" %in% names(open$data$state))
  expect_identical(open$data$buffer_paths, list(list("value")))
  expect_identical(open$buffers, list(as.raw(1:3)))

  frontend_update(
    kernel,
    image,
    buffer_paths = list(list("value")),
    buffers = list(as.raw(4:6))
  )
  expect_identical(image$value, as.raw(4:6))
})

test_that("custom messages go both ways", {
  kernel <- hera::local_mock_kernel()
  button <- Button()
  received <- NULL
  button$on_custom(function(content, buffers) received <<- content)
  kernel$frontend_send(
    button$comm,
    list(method = "custom", content = list(a = 1L))
  )
  expect_identical(received, list(a = 1L))

  button$send(list(b = 2L))
  expect_identical(
    last_sent(kernel, button)$data,
    list(method = "custom", content = list(b = 2L))
  )
})

test_that("widgets are closed by R or by the frontend", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  text <- Text()
  closed <- character()
  slider$on_close(function() closed <<- c(closed, "slider"))
  text$on_close(function() closed <<- c(closed, "text"))
  expect_true(slider$model_id %in% names(widgets()))

  slider$close()
  expect_identical(last_sent(kernel, slider)$type, "close")
  expect_false(slider$model_id %in% names(widgets()))
  expect_snapshot(print(slider))

  kernel$frontend_close(text$comm)
  expect_false(text$model_id %in% names(widgets()))
  expect_identical(closed, c("slider", "text"))

  # Closed widgets send nothing
  n <- length(kernel$sent(slider$comm))
  slider$value <- 3
  expect_length(kernel$sent(slider$comm), n)
})

test_that("widgets_close_all() closes all widgets", {
  kernel <- hera::local_mock_kernel()
  IntSlider()
  Text()
  expect_gt(length(widgets()), 0)
  widgets_close_all()
  expect_length(widgets(), 0)
})

test_that("a new kernel starts with no widgets", {
  local({
    kernel <- hera::local_mock_kernel()
    IntSlider()
  })
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  expect_setequal(
    names(widgets()),
    c(slider$model_id, slider$layout$model_id, slider$style$model_id)
  )
})

test_that("DOM widgets show as widget views", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  hera::display(slider)
  output <- kernel$outputs()[[1]]
  expect_identical(
    output$data$`application/vnd.jupyter.widget-view+json`,
    list(version_major = 2L, version_minor = 1L, model_id = slider$model_id)
  )
  expect_match(output$data$`text/plain`, "IntSlider widget")
})

test_that("local traits are never sent, nor taken from the frontend", {
  kernel <- hera::local_mock_kernel()
  Local <- R6::R6Class(
    "Local",
    inherit = jupyter.widget.DOMWidget,
    cloneable = FALSE,
    active = list(
      secret = function(value) private$.binding("secret", value)
    ),
    private = list(
      traits = function() {
        traits_extend(super$traits(), secret = trait_local(trait_int(1L)))
      }
    )
  )
  w <- Local$new()
  expect_false("secret" %in% names(kernel$sent(w$comm)[[1]]$data$state))
  n <- length(kernel$sent(w$comm))
  seen <- NULL
  w$observe("secret", function(new, ...) seen <<- new)
  w$secret <- 2
  expect_identical(seen, 2L)
  expect_length(kernel$sent(w$comm), n)

  frontend_update(kernel, w, secret = 3L)
  expect_identical(w$secret, 2L)

  kernel$frontend_send(w$comm, list(method = "request_state"))
  expect_false("secret" %in% names(last_sent(kernel, w)$data$state))
  expect_snapshot(trait_local(trait_int(1L)))
})
