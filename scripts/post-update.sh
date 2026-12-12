#!/usr/bin/env bash
# post-update.sh — single install-time entry point for this dotfiles repo.
#
# Replaces the old install.sh / install_helper.sh / zsh_install.sh /
# install.bat scripts (deleted in task 02). Wired to the chezmoi apply and
# update hooks via the repo-internal chezmoi.toml (task 13).
#
# Dispatches to scripts/os/<os>.sh based on `uname -s`.
#
# Install root override (so this can run against a temp dir for testing):
#   1. $1 (if given and non-empty)
#   2. $DOTFILES_HOME env var (if set)
#   3. $HOME (default)
#
# Idempotent: every step is create-if-absent / no-op-if-present, so a second
# run changes nothing. set -euo pipefail: any failed step (including a failed
# download) aborts loudly.
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"

# Repo root: when run from a chezmoi hook, the hook executes
# `bash scripts/post-update.sh` with cwd=sourceDir, so BASH_SOURCE points
# into <dest>/scripts — the repo root is $CHEZMOI_SOURCE_DIR instead.
# When run standalone (testing), the repo root is the parent of scripts/.
if [ -n "${CHEZMOI_SOURCE_DIR:-}" ]; then
    repo_root="${CHEZMOI_SOURCE_DIR}"
else
    repo_root="$(cd -- "${script_dir}/.." && pwd -P)"
fi
script_dir="${repo_root}/scripts"

# install root override: $1 > DOTFILES_HOME > $HOME
install_root="${1:-${DOTFILES_HOME:-$HOME}}"

os_name="$(uname -s)"
case "$os_name" in
    Darwin) os="darwin" ;;
    Linux)  os="linux" ;;
    MINGW*|MSYS*|CYGWIN*) os="windows" ;;
    *)
        echo "post-update.sh: unsupported OS '$os_name' (expected Darwin, Linux, or MINGW*)" >&2
        exit 1
        ;;
esac

os_script="${script_dir}/os/${os}.sh"
if [ ! -f "$os_script" ]; then
    echo "post-update.sh: missing OS dispatch script: $os_script" >&2
    exit 1
fi

bash "$os_script" "${install_root}"
