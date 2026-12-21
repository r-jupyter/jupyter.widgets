# traits check values

    Code
      trait_check(trait_int(), 1.5, "x")
    Condition
      Error:
      ! `x` must be a whole number, not 1.5.
    Code
      trait_check(trait_int(), "a", "x")
    Condition
      Error:
      ! `x` must be a whole number, not a string.
    Code
      trait_check(trait_float(), NA_real_, "x")
    Condition
      Error:
      ! `x` must be a number, not a numeric `NA`.
    Code
      trait_check(trait_bool(), NA, "x")
    Condition
      Error:
      ! `x` must be `TRUE` or `FALSE`, not `NA`.
    Code
      trait_check(trait_string(), c("a", "b"), "x")
    Condition
      Error:
      ! `x` must be a single string, not a character vector.
    Code
      trait_check(trait_string(enum = c("a", "b")), "c", "x")
    Condition
      Error:
      ! `x` must be one of "a" or "b".
      x It is "c".
    Code
      trait_check(trait_array(length = 2L), 1:3, "x")
    Condition
      Error:
      ! `x` must have length 2, not 3.
    Code
      trait_check(trait_widget("jupyter.widget.Layout"), 1, "x")
    Condition
      Error:
      ! `x` must be a <jupyter.widget.Layout> widget, not a number.
    Code
      trait_check(trait_int(), NULL, "x")
    Condition
      Error:
      ! `x` can't be `NULL`.
    Code
      trait_check(trait_time(), "25:00", "x")
    Condition
      Error:
      ! `x` must be a time of day such as "13:45" or "13:45:30.5", not a string.
    Code
      trait_check(trait_union(trait_int(), trait_string(enum = "any")), "all", "x")
    Condition
      Error:
      ! `x` must be a whole number or "any", not a string.

# traits print

    Code
      trait_int(0L, help = "Int value")
    Output
      <trait: int> default: 0L
      Int value
    Code
      trait_widget("jupyter.widget.Layout", default = Layout)
    Output
      <trait: widget> default: a new instance
    Code
      trait_string(NULL, allow_none = TRUE, read_only = TRUE)
    Output
      <trait: string> default: NULL (or NULL) (read only)

# traits_extend() adds and replaces traits

    Code
      traits_extend(list(), a = 1)
    Condition
      Error in `traits_extend()`:
      ! `...` must be traits.

