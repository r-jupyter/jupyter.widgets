# widgets work outside a kernel, without a frontend

    Code
      slider
    Output
      <IntSlider widget> no frontend

# values are checked, and invalid ones never sent

    Code
      IntSlider(value = 1.5)
    Condition
      Error in `IntSlider()`:
      ! `value` must be a whole number, not 1.5.
    Code
      IntSlider(orientation = "diagonal")
    Condition
      Error in `IntSlider()`:
      ! `orientation` must be one of "horizontal" or "vertical".
      x It is "diagonal".
    Code
      IntSlider(nope = 1)
    Condition
      Error in `IntSlider()`:
      ! Unknown trait `nope`.
      i <jupyter.widget.IntSlider> has the traits `layout`, `tabbable`, `tooltip`, `behavior`, `continuous_update`, `description`, `description_allow_html`, `disabled`, `max`, `min`, `orientation`, `readout`, `readout_format`, `step`, `style`, and `value`.
    Code
      slider$value <- "a"
    Condition
      Error:
      ! `value` must be a whole number, not a string.
    Code
      slider$update(value = 1, nope = 2)
    Condition
      Error:
      ! <jupyter.widget.IntSlider> has no trait `nope`.
    Code
      slider$`_model_name` <- "x"
    Condition
      Error:
      ! `_model_name` is read only.

# traits can be NULL when they allow it

    Code
      slider$value <- NULL
    Condition
      Error:
      ! `value` can't be `NULL`.

# containers hold widgets, sent as references

    Code
      VBox(a, 1)
    Condition
      Error in `VBox()`:
      ! `children[[2]]` must be a <jupyter.widget.Widget> widget, not a number.

# containers take their children by position, or spliced

    Code
      VBox(widgets)
    Condition
      Error in `VBox()`:
      ! `...` takes widgets, not a list.
      i Splice a list of widgets with `!!!`: `VBox(!!!widgets)`.
    Code
      VBox(a, box_styl = "info")
    Condition
      Error in `VBox()`:
      ! `...` takes widgets, by position.
      x Can't use the named argument `box_styl`.
      i Is it a misspelled argument of `VBox()`?

