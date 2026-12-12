#!/usr/bin/env bash
# windows.sh — native Windows (MINGW/MSYS2/Cygwin) install steps for this
# dotfiles repo. WSL is unaffected: WSL is a Linux distro and goes through
# linux.sh. On native Windows, the OS-specific tree lands under
# %LOCALAPPDATA% instead of $HOME, because dotfiles conventionally live under
# the user's AppData on native Windows.
#
# Invoked by scripts/post-update.sh (directly, or via the chezmoi apply/update
# hooks). Install root override: $1 > $DOTFILES_HOME > $HOME (or
# %LOCALAPPDATA% when no override is given).
#
# Idempotent: create-if-absent throughout; a second run changes nothing.
set -euo pipefail

lib_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
source "${lib_dir}/lib.sh"

REPO_ROOT="${CHEZMOI_SOURCE_DIR:-$(cd -- "${lib_dir}/../.." && pwd -P)}"

# Native Windows installs the OS tree under %LOCALAPPDATA%; the override
# ($1 / $DOTFILES_HOME) takes precedence for testing.
if [ -n "${1:-}" ] || [ -n "${DOTFILES_HOME:-}" ]; then
    INSTALL_ROOT="${1:-${DOTFILES_HOME}}"
else
    INSTALL_ROOT="${LOCALAPPDATA:-$HOME}"
fi

# OS-specific tree: os/windows/* -> <INSTALL_ROOT>/*
install_os_tree "windows"

# run_remote is a bash helper (ssh) and is not installed on native Windows.

# --- hooks for later tasks -----------------------------------------------
# Task 14 (oh-my-zsh + plugins) will add its clone/install steps here
# (no-op on native Windows: oh-my-zsh is a bash/zsh framework).
# Task 15 (fonts / utils / packages) will add its install steps here.
# Each step must stay idempotent (create-if-absent / no-op-if-present).
