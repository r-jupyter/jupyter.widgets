test_that("link() keeps traits in sync both ways", {
  a <- IntSlider(value = 1)
  b <- IntText(value = 5)
  l <- link(list(a, "value"), list(b, "value"))
  expect_identical(b$value, 1L)
  a$value <- 3
  expect_identical(b$value, 3L)
  b$value <- 7
  expect_identical(a$value, 7L)
  l$unlink()
  a$value <- 9
  expect_identical(b$value, 7L)
})

test_that("dlink() copies one way, transformed", {
  celsius <- FloatText(value = 20)
  fahrenheit <- FloatText()
  dlink(list(celsius, "value"), list(fahrenheit, "value"), function(x) {
    x * 9 / 5 + 32
  })
  expect_identical(fahrenheit$value, 68)
  celsius$value <- 100
  expect_identical(fahrenheit$value, 212)
  fahrenheit$value <- 0
  expect_identical(celsius$value, 100)
})

test_that("links follow the frontend's changes", {
  kernel <- hera::local_mock_kernel()
  a <- IntSlider()
  b <- IntText()
  link(list(a, "value"), list(b, "value"))
  frontend_update(kernel, a, value = 4L)
  expect_identical(b$value, 4L)
  expect_identical(last_sent(kernel, b)$data$state, list(value = 4L))
})
