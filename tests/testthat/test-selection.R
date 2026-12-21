test_that("selections keep values in R and labels in the frontend", {
  dropdown <- Dropdown(c(Small = 1, Medium = 2, Large = 3), value = 2)
  expect_identical(dropdown$index, 1L)
  expect_identical(dropdown$label, "Medium")
  expect_identical(dropdown$value, 2)
  expect_identical(
    dropdown$state("_options_labels"),
    c("Small", "Medium", "Large")
  )

  dropdown$value <- 3
  expect_identical(dropdown$index, 2L)
  dropdown$label <- "Small"
  expect_identical(dropdown$value, 1)
  dropdown$index <- 1
  expect_identical(dropdown$label, "Medium")
})

test_that("the first option is selected by default", {
  expect_identical(Dropdown(c("a", "b"))$value, "a")
  expect_null(Dropdown()$value)
  expect_identical(Select(letters, label = "c")$index, 2L)
})

test_that("options without names are their own labels", {
  dropdown <- RadioButtons(1:3)
  expect_identical(dropdown$state("_options_labels"), c("1", "2", "3"))
  expect_identical(dropdown$options, 1:3)
  expect_identical(dropdown$value, 1L)
})

test_that("options can be any values", {
  models <- list(lm = "a model", glm = list(1, 2))
  dropdown <- Dropdown(models, value = list(1, 2))
  expect_identical(dropdown$label, "glm")
})

test_that("changing the options keeps the value if it is still there", {
  kernel <- hera::local_mock_kernel()
  dropdown <- Dropdown(c("a", "b", "c"), value = "b")
  dropdown$options <- c("b", "c")
  expect_identical(dropdown$value, "b")
  expect_identical(
    last_sent(kernel, dropdown)$data$state,
    list(`_options_labels` = list("b", "c"), index = 0L)
  )
  dropdown$options <- c("x", "y")
  expect_identical(dropdown$value, "x")
})

test_that("observers of value and label follow the index", {
  kernel <- hera::local_mock_kernel()
  dropdown <- Dropdown(c(a = 10, b = 20))
  seen <- list()
  dropdown$observe(c("value", "label"), function(name, new, ...) {
    seen[[name]] <<- new
  })
  frontend_update(kernel, dropdown, index = 1L)
  expect_identical(seen, list(value = 20, label = "b"))
})

test_that("invalid selections are errors", {
  expect_snapshot(error = TRUE, {
    Dropdown(c("a", "b"), value = "c")
    Dropdown(c("a", "b"), label = "c")
    Dropdown(c("a", "b"), index = 2)
    Dropdown(mean)
    SelectionSlider()
  })
})

test_that("multiple selections", {
  kernel <- hera::local_mock_kernel()
  select <- SelectMultiple(letters[1:4], value = c("b", "d"))
  expect_identical(select$index, c(1L, 3L))
  expect_identical(select$value, c("b", "d"))
  expect_identical(select$label, c("b", "d"))

  frontend_update(kernel, select, index = c(0L, 2L))
  expect_identical(select$value, c("a", "c"))
  frontend_update(kernel, select, index = list())
  expect_identical(select$value, character())

  expect_identical(SelectMultiple(letters[1:3])$value, character())
})

test_that("selection range sliders select two options", {
  slider <- SelectionRangeSlider(month.abb, value = c("Mar", "Jun"))
  expect_identical(slider$index, c(2L, 5L))
  expect_identical(SelectionRangeSlider(month.abb)$value, c("Jan", "Jan"))
})
