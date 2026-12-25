#!/usr/bin/env bash
# Installs jupyter.widgets from this checkout, each time, as the checkout
# changes. The rest comes from conda-forge (pixi.toml), xeus-r and hera
# included.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
: "${CONDA_PREFIX:?Run it through pixi: pixi run setup}"

R CMD INSTALL "$root"

printf '\n\033[1m== Ready: pixi run preview\033[0m\n'
