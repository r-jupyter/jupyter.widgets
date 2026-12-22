# interact() and its family, through the mock kernel, as the frontend sees
# them: the messages R sends, and those the frontend sends back.

test_that("interact() displays a box of controls and an output", {
  kernel <- local_kernel_without_capture()
  w <- interact(function(n = 2L) n * 10)

  view <- displayed(kernel)[[1]][["application/vnd.jupyter.widget-view+json"]]
  expect_identical(view$model_id, w$model_id)

  open <- kernel$sent(w$comm)[[1]]
  expect_identical(open$type, "open")
  expect_identical(open$data$state$`_model_name`, "VBoxModel")
  expect_identical(
    unlist(open$data$state$children),
    paste0("IPY_MODEL_", c(w$controls$n$model_id, w$output$model_id))
  )

  # The output shows the result, as a cell would
  outputs <- sent_outputs(kernel, w$output)
  expect_identical(outputs[[1]]$output_type, "stream")
  expect_identical(outputs[[1]]$text, "[1] 20\n")
})

test_that("interact() splices controls", {
  kernel <- local_kernel_without_capture()
  controls <- list(n = 3L, label = "a")
  w <- interact(function(n, label) paste(label, n), !!!controls)

  expect_named(w$controls, c("n", "label"))
  outputs <- sent_outputs(kernel, w$output)
  expect_identical(outputs[[1]]$text, '[1] "a 3"\n')
})

test_that("a control changed in the frontend runs the function again", {
  kernel <- local_kernel_without_capture()
  w <- interactive_widget(function(n = 2L) {
    cat("n is", n, "\n")
    n * 10
  })
  frontend_update(kernel, w$controls$n, value = 3L)
  expect_identical(w$result, 30)
  outputs <- sent_outputs(kernel, w$output)
  expect_length(outputs, 1L)
  expect_identical(outputs[[1]]$text, "n is 3 \n[1] 30\n")

  # One update of the outputs at each run, not one for clearing and one
  # for showing
  updates <- Filter(
    function(m) m$type == "send" && "outputs" %in% names(m$data$state),
    kernel$sent(w$output$comm)
  )
  expect_length(updates, 2L)
})

test_that("controls come from abbreviations and default values", {
  kernel <- local_kernel_without_capture()
  f <- function(
    n = 10L,
    x = 0.5,
    flag = TRUE,
    name = "a",
    colour = c("red", "blue"),
    day = as.Date("2026-12-21")
  ) {
    NULL
  }
  w <- interactive_widget(f, n = c(1, 100))
  model <- function(name) {
    kernel$sent(w$controls[[name]]$comm)[[1]]$data$state$`_model_name`
  }
  expect_identical(
    vapply(names(w$controls), model, ""),
    c(
      n = "IntSliderModel",
      x = "FloatSliderModel",
      flag = "CheckboxModel",
      name = "TextModel",
      colour = "DropdownModel",
      day = "DatePickerModel"
    )
  )
  n <- kernel$sent(w$controls$n$comm)[[1]]$data$state
  expect_identical(
    n[c("min", "max", "value", "description")],
    list(min = 1L, max = 100L, value = 50L, description = "n")
  )
  x <- kernel$sent(w$controls$x$comm)[[1]]$data$state
  expect_identical(c(x$min, x$max), c(-0.5, 1.5))
  colour <- kernel$sent(w$controls$colour$comm)[[1]]$data$state
  expect_identical(unlist(colour$`_options_labels`), c("red", "blue"))
  day <- kernel$sent(w$controls$day$comm)[[1]]$data$state
  expect_identical(day$value, list(year = 2026L, month = 11L, date = 21L))
})

test_that("abbreviations follow ipywidgets for sliders", {
  slider <- function(x) widget_from_abbreviation(x, "x", NULL)
  expect_identical(c(slider(10)$min, slider(10)$max), c(-10L, 30L))
  expect_identical(c(slider(-2)$min, slider(-2)$max), c(-6L, 2L))
  expect_identical(c(slider(0)$min, slider(0)$max), c(0L, 1L))
  s <- slider(c(0, 1, 0.1))
  expect_s3_class(s, "jupyter.widget.FloatSlider")
  expect_identical(s$step, 0.1)
  expect_identical(s$value, 0.5)
})

test_that("widgets and fixed values are used as they are", {
  kernel <- local_kernel_without_capture()
  slider <- IntSlider(value = 3)
  w <- interactive_widget(function(a, b) a * b, a = slider, b = fixed(2))
  expect_identical(w$controls, list(a = slider))
  expect_identical(
    kernel$sent(w$comm)[[1]]$data$state$children[[1]],
    paste0("IPY_MODEL_", slider$model_id)
  )
  frontend_update(kernel, slider, value = 4L)
  expect_identical(w$args, list(a = 4L, b = 2))
  expect_identical(sent_outputs(kernel, w$output)[[1]]$text, "[1] 8\n")
})

test_that("interact_manual() runs when the frontend clicks its button", {
  kernel <- local_kernel_without_capture()
  w <- interact_manual(function(n = 2L) n * 10)
  button <- w$children[[2]]
  expect_identical(
    kernel$sent(button$comm)[[1]]$data$state$description,
    "Run"
  )
  expect_length(sent_outputs(kernel, w$output), 0L)

  frontend_update(kernel, w$controls$n, value = 4L)
  expect_null(w$result)

  frontend_click(kernel, button)
  expect_identical(w$result, 40)
  expect_identical(sent_outputs(kernel, w$output)[[1]]$text, "[1] 40\n")
})

test_that("errors, warnings and plots show in the output", {
  kernel <- local_kernel_without_capture()
  w <- interactive_widget(function(n = 2L) {
    if (n > 2) {
      stop("too big")
    }
    if (n < 2) {
      warning("small")
    }
    plot(seq_len(n))
    invisible(n)
  })
  outputs <- sent_outputs(kernel, w$output)
  expect_length(outputs, 1L)
  expect_identical(outputs[[1]]$output_type, "display_data")
  png <- jsonlite::base64_dec(outputs[[1]]$data$`image/png`)
  expect_identical(png[2:4], charToRaw("PNG"))

  frontend_update(kernel, w$controls$n, value = 3L)
  outputs <- sent_outputs(kernel, w$output)
  expect_identical(
    outputs,
    list(list(
      output_type = "stream",
      name = "stderr",
      text = "Error: too big\n"
    ))
  )

  frontend_update(kernel, w$controls$n, value = 1L)
  outputs <- sent_outputs(kernel, w$output)
  expect_identical(outputs[[1]]$text, "Warning: small\n")
  expect_identical(outputs[[2]]$output_type, "display_data")
})

test_that("bad abbreviations are errors", {
  expect_snapshot(error = TRUE, {
    interactive_widget(function(x) x)
    interactive_widget(function(x = mean) x)
    interactive_widget(function(x = 1) x, y = 2)
    interactive_widget(function(x = 1) x, 2)
  })
})

test_that("interactive_output() follows its controls", {
  kernel <- local_kernel_without_capture()
  a <- IntSlider(value = 1)
  b <- IntSlider(value = 2)
  out <- interactive_output(function(a, b) a + b, list(a = a, b = b))
  expect_identical(sent_outputs(kernel, out)[[1]]$text, "[1] 3\n")
  frontend_update(kernel, b, value = 5L)
  expect_identical(sent_outputs(kernel, out)[[1]]$text, "[1] 6\n")
  expect_snapshot(error = TRUE, interactive_output(identity, list(a)))
})

test_that("the frontend captures what interact() shows, in the message that runs it", {
  kernel <- hera::local_mock_kernel()
  output <- NULL
  seen <- NULL
  w <- interactive_widget(
    function(n = c(0L, 10L)) {
      seen <<- output$msg_id
      invisible(n)
    },
    n = 3L
  )
  output <- w$output
  frontend_update(kernel, w$controls$n, value = 4L)
  expect_match(seen, "^0msg")
  expect_identical(output$msg_id, "")
})
