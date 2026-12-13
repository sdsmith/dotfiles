#!/usr/bin/env bash
# build-utils.sh — build the C utilities in utils/ and install them into
# <INSTALL_ROOT>/.local/bin (task 15).
#
# Invoked by scripts/os/{linux,darwin}.sh (from scripts/post-update.sh or the
# chezmoi apply/update hooks). Install root override: $1 > $DOTFILES_HOME >
# $HOME, so this can run against a temp dir for testing.
#
# Build: `make -C <REPO_ROOT>/utils all` (the Makefile builds in place; the
# artifacts are .gitignore-covered, so the repo tree stays clean). Outputs
# are discovered by diffing the utils/ file list against a pre-build
# snapshot (git-independent — the outputs are git-IGNORED, so they would not
# show up as untracked), so the script follows whatever `make all` produces
# without hardcoding names.
# Install: each built executable is copied into <INSTALL_ROOT>/.local/bin
# with the exec bit, create-if-absent — a second run is a no-op.
#
# The one-shot setup scripts in utils/ (install_google_benchmark.sh,
# setup_pyre.sh) are out of scope and never referenced here.
#
# set -euo pipefail: a failed build aborts loudly.
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
REPO_ROOT="${CHEZMOI_SOURCE_DIR:-$(cd -- "${script_dir}/../.." && pwd -P)}"
INSTALL_ROOT="${1:-${DOTFILES_HOME:-$HOME}}"

# build_utils — build `make all` targets in utils/ (in place) and install
# each resulting executable into <INSTALL_ROOT>/.local/bin, create-if-absent.
build_utils() {
    local utils_dir="${REPO_ROOT}/utils"
    local bin_dir="${INSTALL_ROOT}/.local/bin"
    if [ ! -f "${utils_dir}/Makefile" ]; then
        echo "build_utils: no Makefile in ${utils_dir} (skipping)"
        return 0
    fi
    if ! command -v make >/dev/null 2>&1; then
        echo "build_utils: make not found — cannot build utils/ (skipping)" >&2
        return 0
    fi
    # in_hg.c has a hard compiler guard (#if not __clang__) that rejects gcc,
    # so clang is required. The Makefile's plain `CC = clang` assignment makes
    # clang the real default (GNU make's builtin `CC = cc` is not overridden
    # by `?=`), and an exported CC still overrides it via make's
    # environment-variable precedence. A failed build aborts loudly via
    # set -e below.
    if [ -z "${CC:-}" ] && ! command -v clang >/dev/null 2>&1; then
        echo "build_utils: clang not found — in_hg.c requires clang (skipping; set CC to override)" >&2
        return 0
    fi
    mkdir -p -- "$bin_dir"
    # Snapshot the utils/ file list, build, then diff: the files that appear
    # after the build are the build outputs. (git-independent: the outputs are
    # .gitignore-covered, so `git ls-files --others` would not see them.)
    local before after rel name src dst
    before="$(mktemp)"
    after="$(mktemp)"
    (cd "$utils_dir" && find . -type f | LC_ALL=C sort) > "$before"
    make -C "$utils_dir" all
    (cd "$utils_dir" && find . -type f | LC_ALL=C sort) > "$after"
    while IFS= read -r rel; do
        rel="${rel#./}"
        name="$(basename -- "$rel")"
        src="${utils_dir}/${rel}"
        dst="${bin_dir}/${name}"
        [ -f "$src" ] || continue
        if [ -e "$dst" ]; then
            echo "build_utils: skip existing ${dst}"
            continue
        fi
        # The build output must be an executable (skip stray archive or
        # source artifacts a Makefile might produce).
        [ -x "$src" ] || { echo "build_utils: ${src} is not executable (skipping)"; continue; }
        cp -p -- "$src" "$dst"
        chmod +x -- "$dst"
        echo "build_utils: installed ${dst}"
    done < <(LC_ALL=C comm -13 "$before" "$after")
    rm -f -- "$before" "$after"
}

build_utils
