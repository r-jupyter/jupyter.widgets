# bad abbreviations are errors

    Code
      interactive_widget(function(x) x)
    Condition
      Error in `interactive_widget()`:
      ! Argument `x` of `f` needs a control, or a default value.
    Code
      interactive_widget(function(x = mean) x)
    Condition
      Error in `interactive_widget()`:
      ! Can't make a control for `x` from a function.
      i Give a widget, or see `?jupyter.widgets::interact()` for the abbreviations.
    Code
      interactive_widget(function(x = 1) x, y = 2)
    Condition
      Error in `interactive_widget()`:
      ! `f` has no argument `y`.
    Code
      interactive_widget(function(x = 1) x, 2)
    Condition
      Error in `interactive_widget()`:
      ! The controls in `...` must be named.

# interactive_output() follows its controls

    Code
      interactive_output(identity, list(a))
    Condition
      Error in `interactive_output()`:
      ! `controls` must be a list of widgets, named by argument.

