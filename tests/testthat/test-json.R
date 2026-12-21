test_that("buffers are taken out of the state, with their paths", {
  json <- jsonlite::toJSON(1)
  state <- list(
    a = 1L,
    value = as.raw(1:3),
    files = list(list(name = "x", content = as.raw(4:5)))
  )
  out <- json_remove_buffers(state)
  expect_named(out$state, c("a", "files"))
  expect_identical(out$buffers, list(as.raw(1:3), as.raw(4:5)))
  expect_identical(out$paths, list(list("value"), list("files", 0L, "content")))

  back <- json_insert_buffers(out$state, out$paths, out$buffers)
  expect_identical(back$value, as.raw(1:3))
  expect_identical(back$files[[1]]$content, as.raw(4:5))
})

test_that("buffers in arrays leave null in their place", {
  out <- json_remove_buffers(list(x = list(as.raw(1), 2)))
  expect_identical(out$state$x, list(NULL, 2))
  expect_identical(out$paths, list(list("x", 0L)))
})

test_that("buffer paths can be a matrix, as jsonlite simplifies them", {
  paths <- jsonlite::fromJSON('[["value"]]')
  expect_true(is.matrix(paths))
  back <- json_insert_buffers(list(a = 1), paths, list(as.raw(9)))
  expect_identical(back$value, as.raw(9))

  paths <- jsonlite::fromJSON('[["files", 0, "content"]]')
  back <- json_insert_buffers(
    list(files = data.frame(name = "x")),
    paths,
    list(as.raw(9))
  )
  expect_identical(back$files[[1]]$content, as.raw(9))
  expect_identical(back$files[[1]]$name, "x")
})
