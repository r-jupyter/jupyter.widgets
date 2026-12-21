#!/usr/bin/env bash
# Opens a copy of preview/widgets.ipynb in JupyterLab, in .build/notebook/,
# which git ignores: what you run and change there is not kept, and the next
# preview starts from the notebook again.
set -euo pipefail
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
dir="$root/.build/notebook"
rm -rf "$dir"
mkdir -p "$dir"
cp "$root/preview/widgets.ipynb" "$dir/"
cd "$dir"
exec jupyter lab --ServerApp.root_dir="$dir" widgets.ipynb "$@"
