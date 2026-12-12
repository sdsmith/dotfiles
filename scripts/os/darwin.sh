#!/usr/bin/env bash
# darwin.sh — macOS (darwin) install steps for this dotfiles repo.
#
# Invoked by scripts/post-update.sh (directly, or via the chezmoi apply/update
# hooks). Install root override: $1 > $DOTFILES_HOME > $HOME, so this can run
# against a temp dir for testing.
#
# Installs the OS-specific tree from os/darwin/ (task 09) and the tracked
# scripts/local-bin/run_remote helper (not a chezmoi target — see task 13).
# Idempotent: create-if-absent throughout; a second run changes nothing.
set -euo pipefail

lib_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
source "${lib_dir}/lib.sh"

REPO_ROOT="${CHEZMOI_SOURCE_DIR:-$(cd -- "${lib_dir}/../.." && pwd -P)}"
INSTALL_ROOT="${1:-${DOTFILES_HOME:-$HOME}}"

# OS-specific tree: os/darwin/* -> <INSTALL_ROOT>/*
install_os_tree "darwin"

# scripts/local-bin/run_remote -> <INSTALL_ROOT>/.local/bin/run_remote
# (never a chezmoi target; the run_ basename collides with the run_ script
# prefix in this chezmoi build.)
install_executable "${REPO_ROOT}/scripts/local-bin/run_remote" \
    "${INSTALL_ROOT}/.local/bin/run_remote"

# --- hooks for later tasks -----------------------------------------------
# Task 14 (oh-my-zsh + plugins) will add its clone/install steps here.
# Task 15 (fonts / utils / packages) will add its install steps here.
# Each step must stay idempotent (create-if-absent / no-op-if-present).
