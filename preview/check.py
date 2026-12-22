"""Runs preview/widgets.ipynb on the xr kernel, without a browser, and checks
that its widgets show, with the state the kernel gave them. Writes the
notebook it ran to .build/widgets.ipynb."""

import subprocess
import sys
from pathlib import Path

import nbformat
from nbclient import NotebookClient

root = Path(__file__).resolve().parent.parent
failures = []
WIDGET_VIEW = "application/vnd.jupyter.widget-view+json"


def check(ok, what):
    print(("ok    " if ok else "FAIL  ") + what)
    if not ok:
        failures.append(what)


listing = subprocess.run(
    ["jupyter", "labextension", "list"], check=True, capture_output=True, text=True
)
line = next(
    (
        l
        for l in (listing.stdout + listing.stderr).splitlines()
        if "@jupyter-widgets/jupyterlab-manager " in l
    ),
    "",
)
check("enabled" in line and "OK" in line, "the widget manager is enabled")

notebook = nbformat.read(root / "preview" / "widgets.ipynb", as_version=4)
client = NotebookClient(
    notebook, kernel_name="xr", timeout=120, resources={"metadata": {"path": str(root)}}
)
try:
    client.execute()
    check(True, "the notebook runs")
except Exception as error:  # noqa: BLE001
    check(False, f"the notebook runs: {error}")
out = root / ".build" / "widgets.ipynb"
out.parent.mkdir(exist_ok=True)
nbformat.write(notebook, out)

code = [cell for cell in notebook.cells if cell.cell_type == "code"]
for cell in code:
    first = cell.source.splitlines()[0]
    errors = [o for o in cell.get("outputs", []) if o.output_type == "error"]
    check(not errors, f"runs: {first}")


def outputs(start):
    cell = next((c for c in code if c.source.startswith(start)), None)
    return cell.get("outputs", []) if cell else []


def text(start):
    return "".join(
        o.get("text", "") + o.get("data", {}).get("text/plain", "")
        for o in outputs(start)
    )


for start in [
    "slider <- IntSlider(",
    "button <- Button(",
    "interact(",
    "Tab(",
    "app <- AppLayout(",
    "grid <- GridspecLayout(",
]:
    check(
        any(WIDGET_VIEW in o.get("data", {}) for o in outputs(start)),
        f"a widget shows: {start}",
    )
check("[1] 5" in text("slider$value"), "R reads the slider's value")

# The models' state, which nbclient keeps in the notebook's metadata.
state = (
    notebook.metadata.get("widgets", {})
    .get("application/vnd.jupyter.widget-state+json", {})
    .get("state", {})
)
models = list(state.values())
output_models = [m for m in models if m.get("model_name") == "OutputModel"]
check(
    any(
        "image/png" in o.get("data", {})
        for m in output_models
        for o in m.get("state", {}).get("outputs", [])
    ),
    "interact() shows the plot",
)
check(
    any(
        "x + y = 3" in o.get("text", "")
        for m in output_models
        for o in m.get("state", {}).get("outputs", [])
    ),
    "interactive_output() shows the result",
)
check(
    any(
        m.get("model_name") == "FloatTextModel" and m["state"].get("value") == 68
        for m in models
    ),
    "dlink() converts 20 \u00b0C to 68 \u00b0F",
)

# $capture(): the frontend, here nbclient, routes the outputs to the widget.
captured = next(
    (
        m["state"]["outputs"]
        for m in output_models
        if any("one\n" in o.get("text", "") for o in m.get("state", {}).get("outputs", []))
    ),
    [],
)
check(
    [o["output_type"] for o in captured]
    == ["stream", "display_data", "display_data", "stream", "display_data"],
    "$capture() shows text, a plot, a table, conditions, then the last plot",
)
check(
    text('cat("before').split() == ["before", "after"],
    "what is outside $capture() stays in the cell",
)

# Image(): the format of its file.
images = [m["state"] for m in models if m.get("model_name") == "ImageModel"]
check([i["format"] for i in images] == ["svg+xml"], "Image() finds the format")

# anywidget(): the model of anywidget's extension, with the module.
anywidgets = [m["state"] for m in models if m.get("model_name") == "AnyModel"]
check(
    len(anywidgets) == 1
    and anywidgets[0]["count"] == 10
    and "export default" in anywidgets[0]["_esm"],
    "anywidget() sends its module and its traits",
)

# Layout templates are grids of their layouts' CSS: the sidebar set in R
# changed the areas of the AppLayout.
layouts = [m["state"] for m in models if m.get("model_name") == "LayoutModel"]
check(
    any(
        (s.get("grid_template_areas") or "").startswith('"header header header"\n"left-sidebar center center"')
        for s in layouts
    ),
    "the AppLayout follows its sidebar",
)
check(
    any(
        s.get("grid_template_areas")
        == '"widget001 widget001 widget001"\n"widget002 widget003 widget003"\n"widget002 widget003 widget003"'
        for s in layouts
    ),
    "the GridspecLayout has its areas",
)

print()
if failures:
    print(f"{len(failures)} check(s) failed. The notebook that ran: {out}")
    sys.exit(1)
print(f"All checks pass. The notebook that ran: {out}")
