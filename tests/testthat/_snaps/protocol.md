# invalid values from the frontend are sent back

    Code
      frontend_update(kernel, slider, value = "a")
    Condition
      Warning:
      The frontend sent an invalid `value`: `value` must be a whole number, not a string.

# widgets are closed by R or by the frontend

    Code
      print(slider)
    Output
      <IntSlider widget> closed

