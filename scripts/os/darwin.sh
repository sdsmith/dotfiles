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
