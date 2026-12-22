# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.widgets`: Jupyter widgets (ipywidgets' models and
protocol) for R, through the [xeus-r](https://github.com/jupyter-xeus/xeus-r)
kernel and [hera](https://github.com/r-jupyter/hera)'s comms.

- `R/Widget.R`: the base classes, `jupyter.widget.Widget` and
  `jupyter.widget.DOMWidget`: traits, the comm, the message protocol.
- `R/traits.R`: traits, which check values and convert them to and from
  JSON.
- `R/json.R`: binary buffers and widget references in the state.
- `R/registry.R`: the open widgets, the comm targets and the control comm.
- `R/selection.R`, `R/bases.R`: hand-written classes that generated
  classes extend (selections, buttons, output), and `jslink()`.
- `R/mime_bundle.R`: how DOM widgets show, as hera methods.
- `R/generated.R`: the widget classes, generated. Never edit it by hand.

## Generated code

`R/generated.R` is written by `data-raw/generate.R` with
[jupyter.widgets.generate](https://github.com/r-jupyter/jupyter.widgets.generate),
from the ipywidgets specification that it ships. The script's specs say what
the specification doesn't: which hand-written class a widget extends, and
better types for some traits.

- To change the widget classes, change the generator or the specs, then
  `Rscript data-raw/generate.R` and document.
- Commit the change and the regenerated file together. The file's first line
  says the generator and ipywidgets versions.
- Generated classes declare: traits, model and view, active bindings. Any
  behaviour goes in the hand-written base classes.

## Build and check

```r
devtools::document()
devtools::test()
devtools::check()
```

Format with [Air](https://posit-dev.github.io/air/) (`air format .`); CI
checks it. Air leaves `R/generated.R` alone. Run R with `LANGUAGE=en`, so
that messages are in English.

roxygen2 is configured with `r6 = FALSE`: classes are documented with their
function, or in a topic of their own (`?Widget`, `?Selection`), by hand.

## Integration test

`preview/` (with `pixi.toml` and `ui-tests/`) is the integration test, and
a preview of the checkout in JupyterLab: `pixi run check` runs
`preview/widgets.ipynb` on xeus-r, `pixi run ui-check` in JupyterLab with
Playwright. It is not part of the R package: keep it in `.Rbuildignore`,
and out of testthat and `R CMD check`. It runs locally and in CI
(`integration.yaml`). A new feature worth showing gets a section in the
notebook, checked in `preview/check.py` and `ui-tests/tests/widgets.spec.ts`,
which find cells by how their source starts. See `preview/README.md`.

## Website

https://r-jupyter.github.io/jupyter.widgets/ is built by `pkgdown.yaml`,
with the theme of
[jupyter.pkgdown](https://github.com/r-jupyter/jupyter.pkgdown). A new help
topic, generated ones included, goes in the reference of `_pkgdown.yml`:
`pkgdown::check_pkgdown()` fails otherwise.

## Invariants

- The comm target `jupyter.widget`, the control comm
  `jupyter.widget.control`, and the messages follow the Jupyter widgets
  message protocol 2.1.0 (ipywidgets `packages/schema/messages.md`):
  JupyterLab's widget manager relies on them.
- The kernel writes JSON with `auto_unbox = TRUE`: arrays are wrapped in
  `I()`, `NULL` is null. It parses the frontend's JSON with jsonlite's
  defaults: arrays of scalars arrive as vectors, arrays of objects as data
  frames, paths of buffers possibly as a matrix.
- Widgets work outside a kernel, without a comm. Use the kernel only
  through hera's exported functions. Tests use `hera::local_mock_kernel()`.
- Comm targets are registered with the first widget of each comm manager,
  not in `.onLoad()`.
- `R (>= 4.6.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.
