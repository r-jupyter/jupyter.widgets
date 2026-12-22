test_that("buttons call their click handlers", {
  kernel <- hera::local_mock_kernel()
  button <- Button("Go")
  expect_identical(button$description, "Go")
  clicks <- 0
  clicked <- NULL
  button$on_click(function() clicks <<- clicks + 1)
  button$on_click(function(b) clicked <<- b)
  kernel$frontend_send(
    button$comm,
    list(method = "custom", content = list(event = "click"))
  )
  button$click()
  expect_identical(clicks, 2)
  expect_identical(clicked, button)
})

test_that("output widgets show outputs", {
  kernel <- local_kernel_without_capture()
  out <- Output()
  out$append_stdout("hello\n")
  out$append_stderr("oops\n")
  out$display(1:3)
  outputs <- last_sent(kernel, out)$data$state$outputs
  expect_length(outputs, 3)
  expect_identical(
    outputs[[1]],
    list(output_type = "stream", name = "stdout", text = "hello\n")
  )
  expect_identical(outputs[[2]]$name, "stderr")
  expect_identical(outputs[[3]]$output_type, "display_data")
  expect_match(outputs[[3]]$data$`text/plain`, "1 2 3")

  out$clear_output()
  expect_identical(last_sent(kernel, out)$data$state$outputs, list())
})

test_that("$capture() shows printed output, messages and the value", {
  out <- Output()
  value <- out$capture({
    print("printed")
    message("a message")
    42
  })
  expect_identical(value, 42)
  types <- vapply(out$outputs, function(x) x$name %||% x$output_type, "")
  expect_identical(types, c("stdout", "stderr"))
  expect_identical(out$outputs[[1]]$text, "[1] \"printed\"\n[1] 42\n")
  expect_identical(out$outputs[[2]]$text, "a message\n")
})

test_that("jslink() links traits in the frontend", {
  kernel <- hera::local_mock_kernel()
  slider <- IntSlider()
  text <- IntText()
  link <- jslink(list(slider, "value"), list(text, "value"))
  expect_s3_class(link, "jupyter.widget.Link")
  state <- kernel$sent(link$comm)[[1]]$data$state
  expect_identical(
    state$source,
    list(paste0("IPY_MODEL_", slider$model_id), "value")
  )
  expect_identical(
    state$target,
    list(paste0("IPY_MODEL_", text$model_id), "value")
  )

  expect_s3_class(
    jsdlink(list(slider, "value"), list(text, "value")),
    "jupyter.widget.DirectionalLink"
  )
  expect_snapshot(error = TRUE, {
    jslink(slider, list(text, "value"))
    jslink(list(slider, "nope"), list(text, "value"))
  })
})

# The ids the frontend is told to capture, in order.
sent_msg_ids <- function(kernel, output) {
  sent <- Filter(function(m) m$type == "send", kernel$sent(output$comm))
  unlist(lapply(sent, function(m) m$data$state$msg_id))
}

test_that("the frontend captures outputs, from the id of the request", {
  kernel <- hera::local_mock_kernel()
  out <- Output()
  id <- kernel$parent_header()$msg_id

  during <- NULL
  value <- expect_output(
    out$capture({
      during <- out$msg_id
      cat("printed\n")
      invisible(42)
    }),
    "printed"
  )
  expect_identical(during, id)
  expect_identical(sent_msg_ids(kernel, out), c(id, ""))
  expect_length(out$outputs, 0)

  out$display(1:3)
  out$clear_output(wait = TRUE)
  expect_identical(sent_msg_ids(kernel, out), rep(c(id, ""), 3))
  expect_identical(
    vapply(kernel$outputs(), function(x) x$type, ""),
    c("display_data", "clear_output")
  )
})

test_that("$capture() returns the value of the code", {
  hera::local_mock_kernel()
  out <- Output()
  expect_identical(out$capture(invisible(42)), 42)
})

test_that("$capture() stops capturing after an error, and nests", {
  kernel <- hera::local_mock_kernel()
  id <- kernel$parent_header()$msg_id
  out <- Output()
  expect_null(out$capture(stop("boom")))
  expect_identical(out$msg_id, "")

  out$capture({
    out$capture(invisible())
    inner <- out$msg_id
  })
  expect_identical(inner, id)
  expect_identical(out$msg_id, "")
})

test_that("the id is sent at once, even within $hold_sync()", {
  kernel <- hera::local_mock_kernel()
  out <- Output()
  out$hold_sync(out$capture(invisible()))
  expect_identical(
    sent_msg_ids(kernel, out),
    c(kernel$parent_header()$msg_id, "")
  )
})

test_that("$capture() publishes each page of plots, and restores the device", {
  kernel <- hera::local_mock_kernel()
  out <- Output()
  devices <- grDevices::dev.list()
  hooks <- getHook("before.plot.new")

  out$capture({
    plot(1:3)
    plot(3:1)
  })
  expect_length(kernel$outputs(), 2)
  expect_match(kernel$outputs()[[1]]$data$`image/png`, "^iVBOR")
  expect_false(identical(
    kernel$outputs()[[1]]$data$`image/png`,
    kernel$outputs()[[2]]$data$`image/png`
  ))

  # Panels are one page, with what is added to them.
  value <- out$capture({
    graphics::par(mfrow = c(1, 2))
    plot(1:3)
    plot(3:1)
    graphics::abline(h = 2)
    "done"
  })
  expect_identical(value, "done")
  expect_length(kernel$outputs(), 3)

  # Plots drawn before an error are kept, once.
  out$capture({
    plot(1:3)
    stop("boom")
  })
  expect_length(kernel$outputs(), 4)

  # No plot, no output
  out$capture(invisible())
  out$capture({
    graphics::par(mar = c(1, 1, 1, 1))
    graphics::layout(matrix(1:2, 1))
    grDevices::palette("R3")
    grDevices::palette("default")
  })
  expect_length(kernel$outputs(), 4)

  # Without plot.new()
  out$capture(grid::grid.rect())
  expect_length(kernel$outputs(), 5)

  expect_identical(grDevices::dev.list(), devices)
  expect_identical(getHook("before.plot.new"), hooks)
})

test_that("the outputs the frontend captured come back as they were", {
  kernel <- hera::local_mock_kernel()
  out <- Output()
  outputs <- list(
    list(output_type = "stream", name = "stdout", text = "one\n"),
    list(
      output_type = "display_data",
      data = list("image/png" = "iVBOR", "text/plain" = "<plot>"),
      metadata = list("image/png" = list(width = 576L, height = 384L))
    ),
    list(
      output_type = "display_data",
      data = list("text/plain" = "x"),
      metadata = namedlist()
    ),
    list(
      output_type = "error",
      ename = "simpleError",
      evalue = "boom",
      traceback = list("a", "b")
    )
  )
  sent <- length(kernel$sent(out$comm))
  frontend_update(kernel, out, outputs = outputs)
  expect_identical(out$outputs, outputs)
  # Not echoed: they can be large
  expect_length(kernel$sent(out$comm), sent)

  # Alone, or without any
  for (i in seq_along(outputs)) {
    frontend_update(kernel, out, outputs = outputs[i])
    expect_identical(out$outputs, outputs[i])
  }
  frontend_update(kernel, out, outputs = list())
  expect_identical(out$outputs, list())
})
