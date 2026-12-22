# jupyter.widgets <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/r-jupyter/jupyter.widgets/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-jupyter/jupyter.widgets/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

[Jupyter widgets](https://ipywidgets.readthedocs.io/) for R, in notebooks
run by the [xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel:
sliders, buttons, text boxes, dropdowns, boxes and the rest of
ipywidgets' controls, rendered by JupyterLab's own widget manager.

> [!NOTE]
> Experimental, and not released. It needs the next release of xeus-r,
> 1.0.0, and of hera, which are not out yet either.

```r
library(jupyter.widgets)

slider <- IntSlider(value = 5, min = 0, max = 10, description = "Slider")
text <- IntText(description = "Text")
jslink(list(slider, "value"), list(text, "value"))
HBox(slider, text)
```

Each widget is an [R6](https://r6.r-lib.org/) object that holds the comm
of its model, and keeps its traits in sync with the frontend:

```r
slider$value          # what the user chose
slider$value <- 8     # moves the slider

slider$observe("value", function(new, ...) {
  cat("The slider is at", new, "\n")
})

button <- Button("Click me", button_style = "success")
button$on_click(function() slider$value <- 0)
button
```

Selection widgets keep their options' values in R, and show their labels:

```r
size <- Dropdown(c(Small = 1, Medium = 2, Large = 3), value = 2)
size$value    # 2
size$label    # "Medium"
```

`interact()` makes controls for a function's arguments, as in ipywidgets,
and shows its result, plots included:

```r
interact(
  function(n = c(10, 500), colour = c("steelblue", "tomato")) {
    hist(rnorm(n), col = colour, main = NULL)
  }
)
```

Layout templates place widgets in CSS grids, as in ipywidgets:

```r
grid <- GridspecLayout(3, 3, height = "300px")
grid[1, ] <- Button("Top")
grid[2:3, 1] <- Button("Left")
grid[2:3, 2:3] <- Textarea()
grid
```

`AppLayout()` has a header, a footer and sidebars; `TwoByTwoLayout()` four
areas.

`link()` and `dlink()` connect traits through R, with a transformation;
`jslink()` and `jsdlink()` in the frontend, without R.

## How it works

The classes of the widgets, such as `jupyter.widget.IntSlider`, are
generated from ipywidgets' widget model specification by
[jupyter.widgets.generate](https://github.com/r-jupyter/jupyter.widgets.generate):
each declares its traits, the model it is in the frontend, and an active
binding per trait. The base classes, `jupyter.widget.Widget` and
`jupyter.widget.DOMWidget`, do the work: they check values, and speak the
[Jupyter widgets message protocol](https://github.com/jupyter-widgets/ipywidgets/blob/main/packages/schema/messages.md)
through [hera](https://github.com/r-jupyter/hera)'s comms.

`anywidget()` makes a widget from a JavaScript module and the traits it
shares with R, as [anywidget](https://anywidget.dev) does in Python. The
module is a file, of a package for instance, or a string in a notebook:

```r
counter <- anywidget(esm = "counter.js", count = trait_int(0L))
```

[Your own widgets with anywidget](https://r-jupyter.github.io/jupyter.widgets/articles/anywidget.html)
shows how to write one.

Other packages can also define widgets with frontend models of
their own, the way Python packages do with ipywidgets: a class that
inherits from `jupyter.widget.DOMWidget` and lists its traits. See
`?Widget`.

Outside a kernel, widgets work without a frontend: their values can be set
and read, but nothing shows them.

## Installation

```r
pak::pak("r-jupyter/jupyter.widgets")
```

JupyterLab needs the widget manager of ipywidgets, the `jupyterlab_widgets`
package, as for Python's widgets, and `anywidget()` needs the `anywidget`
package. jupyter.widgets is not one of the core
packages of [jupyter](https://github.com/r-jupyter/jupyter): attach it when
a notebook uses widgets.

To try this checkout in JupyterLab, with xeus-r and the widget manager,
without installing anything else: `pixi run preview`. See
[preview/README.md](https://github.com/r-jupyter/jupyter.widgets/blob/main/preview/README.md).
