# an AppLayout follows its areas and sizes

    Code
      AppLayout(pane_widths = c(1, 2))
    Condition
      Error in `AppLayout()`:
      ! `pane_widths` must be 3 sizes.
      i Numbers, fractions of the space, such as `c(1, 2, 1)`, or sizes in `fr`, `px` or `%`, such as `c("200px", "1fr", "20%")`.
    Code
      AppLayout(header = 1)
    Condition
      Error in `AppLayout()`:
      ! `header` must be a <jupyter.widget.DOMWidget> widget, not a number.

# a GridspecLayout is set with R's indexing

    Code
      grid[c(1, 3), 1] <- Button()
    Condition
      Error:
      ! The rows of a grid of 3 rows must be a range, such as `1` or `2:3`.
    Code
      grid[4, 1] <- Button()
    Condition
      Error:
      ! The rows of a grid of 3 rows must be a range, such as `1` or `2:3`.
    Code
      grid[1:2, 1]
    Condition
      Error:
      ! These cells have several widgets: they can be taken one at a time.
    Code
      grid[1, 1] <- "a"
    Condition
      Error:
      ! Can't put a string in a grid: it takes widgets.
    Code
      GridspecLayout(0, 2)
    Condition
      Error in `GridspecLayout()`:
      ! `n_rows` must be a positive whole number.

