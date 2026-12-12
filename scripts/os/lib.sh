#!/usr/bin/env bash
# Shared helpers for scripts/os/*.sh. Sourced, never executed directly.
#
# Expects caller to have set: set -euo pipefail, and defined:
#   REPO_ROOT       absolute path to the dotfiles repo root
#   INSTALL_ROOT    install root (override for $HOME; e.g. a temp dir for tests)
#
# All installs are create-if-absent: existing user-modified files are never
# clobbered. Re-running is a no-op.

# install_os_tree <os> — copy <REPO_ROOT>/os/<os>/* into <INSTALL_ROOT>/*
# (hidden and non-hidden entries), create-if-absent, creating parent dirs.
install_os_tree() {
    local os="$1"
    local src_dir="${REPO_ROOT}/os/${os}"
    if [ ! -d "$src_dir" ]; then
        echo "install_os_tree: source tree not found: ${src_dir} (skipping)"
        return 0
    fi
    local src rel dst
    while IFS= read -r src; do
        rel="${src#"${src_dir}"/}"
        dst="${INSTALL_ROOT}/${rel}"
        if [ -d "$src" ]; then
            mkdir -p -- "$dst"
        elif [ -e "$dst" ]; then
            echo "install_os_tree: skip existing ${dst}"
        else
            mkdir -p -- "$(dirname -- "$dst")"
            cp -p -- "$src" "$dst"
            echo "install_os_tree: installed ${dst}"
        fi
    done < <(find "$src_dir" -mindepth 1)
}

# install_executable <src> <dst> — copy a tracked script into place with the
# exec bit set, create-if-absent, creating parent dirs as needed.
install_executable() {
    local src="$1"
    local dst="$2"
    if [ ! -f "$src" ]; then
        echo "install_executable: source not found: ${src} (skipping)"
        return 0
    fi
    if [ -e "$dst" ]; then
        echo "install_executable: skip existing ${dst}"
        return 0
    fi
    mkdir -p -- "$(dirname -- "$dst")"
    cp -p -- "$src" "$dst"
    chmod +x -- "$dst"
    echo "install_executable: installed ${dst}"
}
