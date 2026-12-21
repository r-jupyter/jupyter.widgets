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

test_that("values are checked", {
  slider <- IntSlider()
  expect_snapshot(error = TRUE, {
    IntSlider(value = 1.5)
    IntSlider(orientation = "diagonal")
    IntSlider(nope = 1)
    slider$value <- "a"
    slider$update(value = 1, nope = 2)
    slider$`_model_name` <- "x"
  })
  # Nothing changed
  expect_identical(slider$value, 0L)
})

test_that("$update() sets several traits", {
  slider <- IntSlider()
  slider$update(min = 10, max = 20, value = 15)
  expect_identical(
    slider$state()[c("min", "max", "value")],
    list(min = 10L, max = 20L, value = 15L)
  )
  expect_identical(slider$state("value"), 15L)
  expect_true(all(c("value", "layout", "_model_name") %in% slider$keys()))
})

test_that("observers are called with the changes", {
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
  slider$max <- 50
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
  box <- Box(`_dom_classes` = "a")
  box$add_class(c("b", "a"))
  expect_identical(box$`_dom_classes`, c("a", "b"))
  box$remove_class("a")
  expect_identical(box$`_dom_classes`, "b")
})

test_that("containers hold widgets", {
  a <- IntSlider()
  b <- Text()
  box <- VBox(list(a, b))
  expect_identical(box$children, list(a, b))
  expect_snapshot(error = TRUE, VBox(list(a, 1)))
})

test_that("widgets of other packages extend the classes", {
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
})
