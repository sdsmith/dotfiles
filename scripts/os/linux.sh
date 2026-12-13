#!/usr/bin/env bash
# linux.sh — Linux install steps for this dotfiles repo.
#
# Invoked by scripts/post-update.sh (directly, or via the chezmoi apply/update
# hooks). Install root override: $1 > $DOTFILES_HOME > $HOME, so this can run
# against a temp dir for testing.
#
# Installs the OS-specific tree from os/linux/ (task 09) and the tracked
# scripts/local-bin/run_remote helper (not a chezmoi target — see task 13).
# Idempotent: create-if-absent throughout; a second run changes nothing.
set -euo pipefail

lib_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
# shellcheck source=lib.sh
source "${lib_dir}/lib.sh"

REPO_ROOT="${CHEZMOI_SOURCE_DIR:-$(cd -- "${lib_dir}/../.." && pwd -P)}"
INSTALL_ROOT="${1:-${DOTFILES_HOME:-$HOME}}"

# OS-specific tree: os/linux/* -> <INSTALL_ROOT>/*
install_os_tree "linux"

# scripts/local-bin/run_remote -> <INSTALL_ROOT>/.local/bin/run_remote
# (never a chezmoi target; the run_ basename collides with the run_ script
# prefix in this chezmoi build.)
install_executable "${REPO_ROOT}/scripts/local-bin/run_remote" \
    "${INSTALL_ROOT}/.local/bin/run_remote"

# --- fonts + utils (task 15) ---------------------------------------------
# Guarded steps: fonts into <INSTALL_ROOT>/.local/share/fonts, utils/in_hg
# built and installed into <INSTALL_ROOT>/.local/bin (on PATH via the rc
# files' $HOME/.local/bin entry).
"${lib_dir}/install-fonts.sh" "${INSTALL_ROOT}"
"${lib_dir}/build-utils.sh" "${INSTALL_ROOT}"

# --- oh-my-zsh + plugins (task 14) --------------------------------------
# All steps create-if-absent; a second run is a no-op. Failed clones abort
# loudly (set -euo pipefail).

# 1. oh-my-zsh -> <INSTALL_ROOT>/.oh-my-zsh (unattended installer,
#    --keep-zshrc so the managed dot_zshrc survives).
install_oh_my_zsh

# 2. Community plugins -> <INSTALL_ROOT>/.oh-my-zsh/custom/plugins/.
#    zsh-completions needs no per-repo symlink: oh-my-zsh auto-loads it from
#    $ZSH_CUSTOM when present.
install_zsh_custom_plugin zsh-syntax-highlighting https://github.com/zsh-users/zsh-syntax-highlighting
install_zsh_custom_plugin zsh-completions https://github.com/zsh-users/zsh-completions
install_zsh_custom_plugin powerlevel10k https://github.com/romkatv/powerlevel10k

# 3. Custom plugins/themes -> $ZSH_CUSTOM (symlinks into the repo, folding in
#    the old oh-my-zsh-custom/install.sh).
install_oh_my_zsh_custom

# 4. tpm + tmux plugins -> <INSTALL_ROOT>/.tmux/plugins/ (no-op when every
#    plugin from dot_tmux.conf is already installed).
install_tpm

# --- OS packages (task 15) -----------------------------------------------
# Each package is guarded by `command -v`: on a machine that already has it
# the step is a no-op; a missing package is installed via sudo apt-get, and
# a failed apt run aborts loudly (set -euo pipefail).
install_linux_package() {
    local name="$1"
    if command -v "$name" >/dev/null 2>&1; then
        echo "install_linux_package: skip existing ${name}"
        return 0
    fi
    # A package that is missing means the package lists may be absent or stale
    # (fresh machine), so refresh them once before the first install; the
    # marker keeps re-runs idempotent (no needless `apt-get update`).
    if [ ! -e /var/lib/apt/lists/apt-get-updated-for-dotfiles ]; then
        echo "install_linux_package: refreshing package lists (apt-get update)"
        sudo -n apt-get update
        touch /var/lib/apt/lists/apt-get-updated-for-dotfiles
    fi
    echo "install_linux_package: installing ${name} via apt"
    # DEBIAN_FRONTEND=noninteractive: never prompt (no TTY from a chezmoi
    # hook). sudo -n: no password prompt — when sudo is unavailable this
    # line fails and set -e aborts the run loudly (a failed apt must abort).
    DEBIAN_FRONTEND=noninteractive sudo -n \
        apt-get install -y --no-install-recommends "${name}"
}
install_linux_package fzf
install_linux_package emacs
install_linux_package tmux
install_linux_package make
# Powerline glyphs for p10k (dot_zsh/.p10k.zsh runs with nerdfont-complete +
# powerline): guard on fc-list output rather than command -v (fonts are not
# on PATH). fc-list itself is only present where fontconfig exists; when it
# is absent the check cannot run, so the step is a loud no-op (the font is
# either provided by another package on that system, or missing — neither
# case is diagnosable without fontconfig).
if ! command -v fc-list >/dev/null 2>&1; then
    echo "install_linux_package: fc-list not found — cannot check powerline fonts (skipping)"
elif fc-list | grep -qi powerline; then
    echo "install_linux_package: skip existing powerline fonts (fc-list)"
else
    echo "install_linux_package: installing fonts-powerline via apt"
    DEBIAN_FRONTEND=noninteractive sudo -n \
        apt-get install -y --no-install-recommends fonts-powerline
fi

# --- p10k instant prompt (task 15) ---------------------------------------
# p10k's instant prompt writes its snapshot to
# <INSTALL_ROOT>/.cache/p10k-instant-prompt/POWERLEVEL9K_INSTANT_PROMPT.zsh
# on the first prompt load; the config checks for the file, not the dir. This
# step only guarantees the parent directory exists so that first write can
# never fail (the snapshot is populated by p10k itself on first load).
# mkdir -p is inherently idempotent. The interactive `p10k configure` wizard
# itself is task 12 (out of scope).
mkdir -p -- "${INSTALL_ROOT}/.cache/p10k-instant-prompt"
echo "linux.sh: install steps complete"
