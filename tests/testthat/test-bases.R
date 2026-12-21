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
  kernel <- hera::local_mock_kernel()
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
