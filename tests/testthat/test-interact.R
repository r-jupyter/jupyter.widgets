test_that("controls come from abbreviations and default values", {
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
  controls <- w$controls
  expect_named(controls, c("n", "x", "flag", "name", "colour", "day"))
  expect_s3_class(controls$n, "jupyter.widget.IntSlider")
  expect_identical(
    c(controls$n$min, controls$n$max, controls$n$value),
    c(1L, 100L, 50L)
  )
  expect_s3_class(controls$x, "jupyter.widget.FloatSlider")
  expect_identical(c(controls$x$min, controls$x$max), c(-0.5, 1.5))
  expect_s3_class(controls$flag, "jupyter.widget.Checkbox")
  expect_s3_class(controls$name, "jupyter.widget.Text")
  expect_s3_class(controls$colour, "jupyter.widget.Dropdown")
  expect_s3_class(controls$day, "jupyter.widget.DatePicker")
  expect_identical(controls$n$description, "n")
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
  slider <- IntSlider(value = 3)
  w <- interactive_widget(function(a, b) a * b, a = slider, b = fixed(2))
  expect_identical(w$controls$a, slider)
  expect_named(w$controls, "a")
  expect_identical(w$args, list(a = 3L, b = 2))
  expect_identical(w$result, 6)
})

test_that("the result follows the controls", {
  w <- interactive_widget(function(n = 2L) {
    cat("n is", n, "\n")
    n * 10
  })
  expect_identical(w$result, 20)
  w$controls$n$value <- 3
  expect_identical(w$result, 30)
  outputs <- w$output$outputs
  expect_identical(outputs[[1]]$text, "n is 3 \n[1] 30\n")
  expect_s3_class(w, "jupyter.widget.VBox")
  expect_identical(w$children[[2]], w$output)
})

test_that("interact_manual() waits for its button", {
  kernel <- hera::local_mock_kernel()
  w <- interact_manual(function(n = 2L) n * 10)
  expect_null(w$result)
  w$controls$n$value <- 4
  expect_null(w$result)
  button <- w$children[[2]]
  expect_s3_class(button, "jupyter.widget.Button")
  button$click()
  expect_identical(w$result, 40)
  # interact() shows the widget
  expect_identical(
    kernel$outputs()[[
      1
    ]]$data$`application/vnd.jupyter.widget-view+json`$model_id,
    w$model_id
  )
})

test_that("errors and plots show in the output", {
  w <- interactive_widget(function(n = 2L) {
    if (n > 2) {
      stop("too big")
    }
    plot(seq_len(n))
    invisible(n)
  })
  types <- vapply(w$output$outputs, function(x) x$output_type, "")
  expect_identical(types, "display_data")
  expect_true("image/png" %in% names(w$output$outputs[[1]]$data))

  w$controls$n$value <- 3
  expect_identical(w$output$outputs[[1]]$text, "Error: too big\n")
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
  a <- IntSlider(value = 1)
  b <- IntSlider(value = 2)
  out <- interactive_output(function(a, b) a + b, list(a = a, b = b))
  expect_identical(out$outputs[[1]]$text, "[1] 3\n")
  b$value <- 5
  expect_identical(out$outputs[[1]]$text, "[1] 6\n")
  expect_snapshot(error = TRUE, interactive_output(identity, list(a)))
})
