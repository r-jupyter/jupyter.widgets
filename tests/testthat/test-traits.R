test_that("traits check values", {
  expect_identical(trait_check(trait_int(), 3, "x"), 3L)
  expect_identical(trait_check(trait_float(), 3L, "x"), 3)
  expect_identical(trait_check(trait_bool(), TRUE, "x"), TRUE)
  expect_identical(trait_check(trait_string(enum = c("a", "b")), "a", "x"), "a")
  expect_identical(
    trait_check(trait_array(items = trait_int()), c(1, 2), "x"),
    c(1L, 2L)
  )

  expect_snapshot(error = TRUE, {
    trait_check(trait_int(), 1.5, "x")
    trait_check(trait_int(), "a", "x")
    trait_check(trait_float(), NA_real_, "x")
    trait_check(trait_bool(), NA, "x")
    trait_check(trait_string(), c("a", "b"), "x")
    trait_check(trait_string(enum = c("a", "b")), "c", "x")
    trait_check(trait_array(length = 2L), 1:3, "x")
    trait_check(trait_widget("jupyter.widget.Layout"), 1, "x")
    trait_check(trait_int(), NULL, "x")
    trait_check(trait_time(), "25:00", "x")
    trait_check(
      trait_union(trait_int(), trait_string(enum = "any")),
      "all",
      "x"
    )
  })
})

test_that("NULL is the default instance, or allowed, or an error", {
  expect_s3_class(
    trait_check(
      trait_widget("jupyter.widget.Layout", default = Layout),
      NULL,
      "x"
    ),
    "jupyter.widget.Layout"
  )
  expect_null(trait_check(trait_int(NULL, allow_none = TRUE), NULL, "x"))
})

test_that("traits go to JSON and back", {
  round_trip <- function(trait, value) {
    json <- jsonlite::toJSON(
      trait_to_json(trait, value),
      auto_unbox = TRUE,
      null = "null",
      digits = NA
    )
    trait_from_json(trait, jsonlite::fromJSON(json))
  }

  expect_identical(round_trip(trait_int(), 3L), 3L)
  expect_identical(round_trip(trait_float(), 0.5), 0.5)
  expect_identical(round_trip(trait_string(), "a"), "a")
  expect_identical(round_trip(trait_bool(), FALSE), FALSE)
  expect_identical(
    round_trip(trait_array(items = trait_string()), "a"),
    "a"
  )
  expect_identical(
    round_trip(trait_array(items = trait_int()), c(1L, 2L)),
    c(1L, 2L)
  )
  expect_identical(
    round_trip(trait_date(), as.Date("2026-12-21")),
    as.Date("2026-12-21")
  )
  datetime <- as.POSIXct("2026-12-21 13:45:30.25", tz = "UTC")
  expect_equal(round_trip(trait_datetime(), datetime), datetime)
  expect_identical(round_trip(trait_time(), "13:45:30.250"), "13:45:30.250")
  expect_identical(round_trip(trait_time(), "13:45:30"), "13:45:30")
  union <- trait_union(trait_int(), trait_string(enum = "any"))
  expect_identical(round_trip(union, 2L), 2L)
  expect_identical(round_trip(union, "any"), "any")
  spliced <- trait_union(!!!list(trait_int(), trait_string(enum = "any")))
  expect_identical(round_trip(spliced, 2L), 2L)
  expect_identical(round_trip(spliced, "any"), "any")
})

test_that("arrays of one element stay arrays", {
  json <- jsonlite::toJSON(
    trait_to_json(trait_array(items = trait_string()), "a"),
    auto_unbox = TRUE
  )
  expect_equal(as.character(json), '["a"]')
})

test_that("dates are sent as ipywidgets sends them", {
  expect_identical(
    trait_to_json(trait_date(), as.Date("2026-12-21")),
    list(year = 2026L, month = 11L, date = 21L)
  )
  expect_identical(
    trait_to_json(trait_time(), "07:05"),
    list(hours = 7L, minutes = 5L, seconds = 0L, milliseconds = 0L)
  )
  datetime <- as.POSIXct("2026-12-21 13:45:30", tz = "Europe/Paris")
  expect_identical(
    trait_to_json(trait_datetime(), datetime)$hours,
    12L
  )
})

test_that("traits print", {
  expect_snapshot({
    trait_int(0L, help = "Int value")
    trait_widget("jupyter.widget.Layout", default = Layout)
    trait_string(NULL, allow_none = TRUE, read_only = TRUE)
  })
})

test_that("traits_extend() adds and replaces traits", {
  traits <- traits_extend(
    list(a = trait_int()),
    a = trait_float(),
    b = trait_bool()
  )
  expect_named(traits, c("a", "b"))
  expect_identical(traits$a$type, "float")
  expect_snapshot(error = TRUE, traits_extend(list(), a = 1))
})
