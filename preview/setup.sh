#!/usr/bin/env bash
# Installs xeus-r and hera at the commits of preview/pins.txt, then
# jupyter.widgets from this checkout. A pinned component already installed
# at its commit, with the same R and Python, is skipped; jupyter.widgets is
# installed each time, as the checkout changes.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
: "${CONDA_PREFIX:?Run it through pixi: pixi run setup}"
build="$root/.build"
stamps="$CONDA_PREFIX/share/jupyter-widgets-preview"
mkdir -p "$build" "$stamps"

toolchain="R $(Rscript -e 'cat(format(getRversion()))'), Python $(python -c 'import platform; print(platform.python_version())')"

step() { printf '\n\033[1m== %s\033[0m\n' "$*"; }

fetch() {
    local repo=$1 commit=$2 dir="$build/src/${1//\//-}-$2"
    if [[ ! -d "$dir" ]]; then
        mkdir -p "$dir.tmp"
        curl -fsSL "https://codeload.github.com/$repo/tar.gz/$commit" |
            tar -xz -C "$dir.tmp" --strip-components 1
        mv "$dir.tmp" "$dir"
    fi
    echo "$dir"
}

install_kernel() {
    cmake -S "$1" -B "$1/build" -G Ninja \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_PREFIX_PATH="$CONDA_PREFIX" \
        -DCMAKE_INSTALL_PREFIX="$CONDA_PREFIX" \
        -DCMAKE_INSTALL_LIBDIR=lib
    cmake --build "$1/build" --parallel
    cmake --install "$1/build"
}

install_r() {
    R CMD INSTALL "$1"
}

grep -vE '^\s*(#|$)' "$root/preview/pins.txt" | while read -r kind repo commit; do
    name="${repo#*/}"
    stamp="$stamps/$name"
    if [[ -f "$stamp" && "$(cat "$stamp")" == "$commit $toolchain" ]]; then
        echo "$name: installed at ${commit:0:7}"
        continue
    fi
    step "$name at ${commit:0:7}"
    src="$(fetch "$repo" "$commit")"
    "install_$kind" "$src"
    echo "$commit $toolchain" > "$stamp"
done

step "jupyter.widgets from this checkout"
R CMD INSTALL "$root"

step "Ready: pixi run preview"
