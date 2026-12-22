esm <- "export default { render({ model, el }) {} };"

test_that("anywidget() opens a model of anywidget with its traits", {
  kernel <- hera::local_mock_kernel()
  w <- anywidget(esm, count = trait_int(1L), label = "a", css = "p { }")
  state <- w$state()
  expect_identical(state$`_model_name`, "AnyModel")
  expect_identical(state$`_model_module`, "anywidget")
  expect_identical(state$`_view_name`, "AnyView")
  expect_identical(state$`_esm`, esm)
  expect_identical(state$`_css`, "p { }")
  expect_identical(w$count, 1L)
  expect_identical(w$label, "a")
  expect_s3_class(w$layout, "jupyter.widget.Layout")
})

test_that("the traits of an anywidget() are checked, sent and observed", {
  kernel <- hera::local_mock_kernel()
  w <- anywidget(esm, count = trait_int(0L), layout = Layout(width = "50%"))
  expect_identical(w$layout$width, "50%")
  seen <- NULL
  w$observe("count", function(new, ...) seen <<- c(seen, new))
  w$count <- 2
  frontend_update(kernel, w, count = 3L)
  expect_identical(w$count, 3L)
  expect_identical(seen, c(2L, 3L))
  expect_error(w$count <- "a", "count")
  # A typo is an error, not a new field
  expect_error(w$cuont <- 1)
  expect_error(w$`_esm` <- "other")
})

test_that("two widgets have their own traits", {
  a <- anywidget(esm, x = 1)
  b <- anywidget(esm, y = 2)
  expect_null(b[["x"]])
  a$x <- 3
  expect_identical(b$y, 2)
})

test_that("anywidget() reads files, again with $reload()", {
  js <- withr::local_tempfile(fileext = ".js")
  css <- withr::local_tempfile(fileext = ".css")
  writeLines("// \u00e9 1", js, useBytes = TRUE)
  writeLines("p {}", css)
  w <- anywidget(js, css = css, count = trait_int(0L))
  id <- w$state("_anywidget_id")
  w$count <- 4L
  expect_identical(w$state("_esm"), "// \u00e9 1")
  writeLines("// 2", js)
  w$reload()
  expect_identical(w$state("_esm"), "// 2")
  expect_identical(w$state("_css"), "p {}")
  expect_identical(w$state("_anywidget_id"), id)
  expect_identical(w$count, 4L)

  expect_false(identical(anywidget(esm)$state("_anywidget_id"), id))
  url <- "https://example.com/widget.js"
  expect_identical(anywidget(url)$state("_esm"), url)
})

test_that("anywidget() says what is wrong", {
  expect_error(anywidget("missing.js"), "missing.js")
  expect_error(anywidget(system.file("no.js", package = "stats")), "empty")
  expect_error(anywidget(1), "source code")
  expect_error(anywidget(esm, 1), "unique names")
  expect_error(anywidget(esm, a = 1, a = 2), "unique names")
  expect_error(anywidget(esm, send = 1), "send")
  expect_error(anywidget(esm, `_x` = 1), "_x")
})

test_that("$on_command() answers the module", {
  kernel <- hera::local_mock_kernel()
  w <- anywidget(esm)
  remove <- w$on_command("add", function(msg, buffers) msg$a + msg$b)
  w$on_command("other", function(...) stop("not called"))
  ask <- function() {
    before <- length(kernel$sent(w$comm))
    kernel$frontend_send(
      w$comm,
      list(
        method = "custom",
        content = list(
          id = "1",
          kind = "anywidget-command",
          name = "add",
          msg = list(a = 1, b = 2)
        )
      )
    )
    kernel$sent(w$comm)[-seq_len(before)]
  }
  sent <- ask()
  expect_length(sent, 1)
  expect_equal(
    sent[[1]]$data$content,
    list(id = "1", kind = "anywidget-command-response", response = 3)
  )
  remove()
  expect_length(ask(), 0)
})
