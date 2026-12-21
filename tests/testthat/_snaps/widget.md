# widgets work outside a kernel, without a frontend

    Code
      slider
    Output
      <IntSlider widget> no frontend

# values are checked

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
      i <jupyter.widget.IntSlider> has the traits `_model_module`, `_model_module_version`, `_model_name`, `_view_module`, `_view_module_version`, `_view_name`, `_view_count`, `_dom_classes`, `layout`, `tabbable`, `tooltip`, `behavior`, `continuous_update`, `description`, `description_allow_html`, `disabled`, `max`, `min`, ..., `style`, and `value`.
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

# containers hold widgets

    Code
      VBox(list(a, 1))
    Condition
      Error in `VBox()`:
      ! `children[[2]]` must be a <jupyter.widget.Widget> widget, not a number.

