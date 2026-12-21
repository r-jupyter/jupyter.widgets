# jslink() links traits in the frontend

    Code
      jslink(slider, list(text, "value"))
    Condition
      Error:
      ! `source` must be a list of a widget and the name of one of its traits.
    Code
      jslink(list(slider, "nope"), list(text, "value"))
    Condition
      Error:
      ! `source`: the widget has no trait "nope".

