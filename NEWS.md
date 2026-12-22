# jupyter.widgets (development version)

* jupyter.widgets needs R 4.6.0 or later, as hera and xeus-r do.

* First version. It replaces jupyter.widgets.base and
  jupyter.widgets.controls:

  * The widgets of ipywidgets 8.1.9 are generated from its widget model
    specification, by jupyter.widgets.generate, as R6 classes that declare
    their traits. The classes of jupyter.widgets do the work: checking
    values, and the Jupyter widgets message protocol 2.1.0 with the
    frontend, including echoes, state requests, the control comm and binary
    buffers.
  * Traits (`trait_int()`, `trait_widget()`, ...) let other packages define
    widgets of their own, as ipywidgets does in Python.
  * Selection widgets keep the options' values in R (`$value`, `$label`,
    `$options`); buttons have `$on_click()`, output widgets `$display()` and
    `$capture()`; `jslink()` and `jsdlink()` link traits in the frontend.
  * Widgets work outside a kernel, without a frontend.
  * `interact()`, `interactive_widget()` (ipywidgets' `interactive()`),
    `interact_manual()`, `fixed()` and `interactive_output()` make controls
    for a function's arguments from abbreviations, as in ipywidgets, and
    show its result.
  * `link()` and `dlink()` link traits through R, with a transformation.
  * `Output$capture()` shows what code prints, its messages, warnings and
    errors, and its plots, as a cell does. In a kernel with the
    `parent_header` capability, the frontend captures them, as with
    ipywidgets: they show while the code runs.
  * Containers (`VBox()`, `HBox()`, `Box()`, `GridBox()`, `Tab()`,
    `Accordion()`, `Stack()`) take their children in `...`, by position,
    with rlang's splicing: `VBox(a, b)`, `VBox(!!!widgets)`. Their other
    arguments are given by name. `$children` is still the trait.
  * Layout templates, as in ipywidgets: `AppLayout()`, `TwoByTwoLayout()`
    and `GridspecLayout()`, whose areas are set with R's indexing
    (`grid[1, ] <- widget`). They are `GridBox` widgets: the frontend needs
    nothing more.
  * `trait_local()` makes traits of the R object only, never synced with
    the frontend, as traits of ipywidgets without `sync=True`.
  * What the callbacks of a widget print, display and raise shows in the
    output of the cell that shows the widget.
  * `anywidget()` makes a widget from a JavaScript module and its traits, as
    [anywidget](https://anywidget.dev) does in Python: a file of a package,
    or a string in a notebook. `$reload()` reads the files again, and
    `$on_command()` answers the module's `experimental.invoke()`.
  * `Image()`, `Audio()` and `Video()` take a file or a URL, also when setting
    `$value`, and find the format.
  * `$focus()` and `$blur()`, as in ipywidgets.
  * `DatetimePicker()`, `NaiveDatetimePicker()` and `TimePicker()` have the
    names of ipywidgets. They were `Datetime()`, `NaiveDatetime()` and
    `Time()`.
