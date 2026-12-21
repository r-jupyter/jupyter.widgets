# link() and dlink() go through R: the frontend changes one end, and R sends
# the other end its new value.

test_that("link() keeps traits in sync both ways", {
  kernel <- hera::local_mock_kernel()
  a <- IntSlider(value = 1)
  b <- IntText(value = 5)
  l <- link(list(a, "value"), list(b, "value"))
  expect_identical(last_sent(kernel, b)$data$state, list(value = 1L))

  frontend_update(kernel, a, value = 3L)
  expect_identical(last_sent(kernel, b)$data$state, list(value = 3L))
  frontend_update(kernel, b, value = 7L)
  expect_identical(last_sent(kernel, a)$data$state, list(value = 7L))

  # The update doesn't come back to the end it started from
  n <- length(kernel$sent(b$comm))
  frontend_update(kernel, a, value = 8L)
  sent <- kernel$sent(b$comm)
  expect_length(sent, n + 1L)

  l$unlink()
  n <- length(kernel$sent(b$comm))
  frontend_update(kernel, a, value = 9L)
  expect_length(kernel$sent(b$comm), n)
  expect_identical(b$value, 8L)
})

test_that("dlink() copies one way, transformed", {
  kernel <- hera::local_mock_kernel()
  celsius <- FloatText(value = 20)
  fahrenheit <- FloatText()
  dlink(
    list(celsius, "value"),
    list(fahrenheit, "value"),
    function(x) x * 9 / 5 + 32
  )
  expect_equal(last_sent(kernel, fahrenheit)$data$state, list(value = 68))
  frontend_update(kernel, celsius, value = 100)
  expect_equal(last_sent(kernel, fahrenheit)$data$state, list(value = 212))

  n <- length(kernel$sent(celsius$comm))
  frontend_update(kernel, fahrenheit, value = 0)
  expect_identical(celsius$value, 100)
  # Only the echo of the frontend's own update
  expect_identical(
    vapply(
      kernel$sent(celsius$comm)[-seq_len(n)],
      function(m) m$data$method,
      ""
    ),
    character()
  )
})
