# jupyter.widgets (development version)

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
