local_media <- function(name, frame = parent.frame()) {
  file <- file.path(withr::local_tempdir(.local_envir = frame), name)
  writeBin(as.raw(1:3), file)
  file
}

test_that("media widgets take a file, with its format", {
  image <- Image(local_media("a.JPG"))
  expect_identical(image$value, as.raw(1:3))
  expect_identical(image$format, "jpeg")
  expect_identical(Image(local_media("a.svg"))$format, "svg+xml")
  expect_identical(Audio(local_media("a.mp3"))$format, "mpeg")
  expect_identical(Video(local_media("a.webm"))$format, "webm")
  # A given format, and an extension that isn't known
  expect_identical(Image(local_media("a.jpg"), format = "gif")$format, "gif")
  expect_identical(Image(local_media("a.xyz"))$format, "png")
})

test_that("media widgets keep their defaults", {
  expect_identical(Image()$format, "png")
  expect_identical(Audio()$format, "mp3")
  expect_identical(Video()$format, "mp4")
  expect_identical(Image(as.raw(1))$value, as.raw(1))
})

test_that("media widgets take a URL", {
  url <- "https://example.com/caf\u00e9.png"
  image <- Image(url)
  expect_identical(image$format, "url")
  expect_identical(image$value, charToRaw(enc2utf8(url)))
})

test_that("setting the value sets the format, in one message", {
  kernel <- hera::local_mock_kernel()
  image <- Image()
  before <- length(kernel$sent(image$comm))
  image$value <- local_media("a.gif")
  expect_length(kernel$sent(image$comm), before + 1)
  expect_identical(image$format, "gif")
  image$value <- "https://example.com/a.png"
  expect_identical(image$format, "url")
  # Bytes aren't a URL
  image$value <- as.raw(1:2)
  expect_identical(image$format, "png")
  image$update(value = local_media("b.jpg"), format = "webp")
  expect_identical(image$format, "webp")
})

test_that("media widgets say what is wrong", {
  expect_error(Image("missing.png"), "missing.png")
  expect_error(Image(tempdir()), "no file")
  expect_error(Image(c("a", "b")), "one file or URL")
  expect_error(Image(1), "raw vector")
  image <- Image()
  expect_error(image$value <- "missing.png", "missing.png")
})
