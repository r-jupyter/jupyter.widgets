# Preview and integration test

Not part of the R package: `.Rbuildignore` leaves this folder, `ui-tests/`
and the pixi files out of it, and `R CMD check` doesn't run them. They run
locally, and in CI (`.github/workflows/integration.yaml`).

[pixi](https://pixi.sh) installs R, JupyterLab and its widget manager
(`jupyterlab_widgets`), and builds xeus-r and hera at the commits of
[pins.txt](pins.txt), then installs jupyter.widgets from this checkout, all
in `.pixi/`, apart from your own R and Jupyter setup.

| Command | What it does |
| --- | --- |
| `pixi run preview` | Installs, then opens a copy of [widgets.ipynb](widgets.ipynb) in JupyterLab |
| `pixi run setup` | Installs what is missing, and jupyter.widgets from the checkout |
| `pixi run check` | Runs the notebook on the kernel, and checks its widgets |
| `pixi run ui-check` | Runs it in JupyterLab with Playwright (`ui-tests/`) |

`preview` opens a copy of the notebook, in `.build/notebook/`, which git
ignores: what you run and change there is not kept, and each preview
starts from `preview/widgets.ipynb` again. Change that file to change the
notebook.

The first `setup` takes a few minutes, mostly building xeus-r; the next
ones only reinstall jupyter.widgets. Move the pins to newer commits of the
main branches when the integration needs them, as
[r-jupyter/preview](https://github.com/r-jupyter/preview) does.

The checks find cells by how their source starts: keep those starts when
editing the notebook, and check what a new section shows in `check.py`
and `ui-tests/tests/widgets.spec.ts`.
