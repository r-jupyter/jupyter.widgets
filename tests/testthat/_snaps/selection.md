# invalid selections are errors

    Code
      Dropdown(c("a", "b"), value = "c")
    Condition
      Error in `Dropdown()`:
      ! `value` must be one of the options.
    Code
      Dropdown(c("a", "b"), label = "c")
    Condition
      Error in `Dropdown()`:
      ! `label` must be one of "a" or "b".
    Code
      Dropdown(c("a", "b"), index = 2)
    Condition
      Error in `Dropdown()`:
      ! `index` must be a whole number between 0 and 1.
    Code
      Dropdown(mean)
    Condition
      Error in `Dropdown()`:
      ! `options` must be a vector or a list, not a function.
    Code
      SelectionSlider()
    Condition
      Error in `SelectionSlider()`:
      ! `SelectionSlider()` needs at least one option.

