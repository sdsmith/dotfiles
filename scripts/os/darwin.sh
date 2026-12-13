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

# --- fonts + utils (task 15) ---------------------------------------------
# Guarded steps: fonts via brew cask into the real ~/Library/Fonts (does not
# honor INSTALL_ROOT — see install-fonts.sh), utils/in_hg built and installed
# into <INSTALL_ROOT>/.local/bin (on PATH via the rc files' $HOME/.local/bin
# entry).
"${lib_dir}/install-fonts.sh" "${INSTALL_ROOT}"
"${lib_dir}/build-utils.sh" "${INSTALL_ROOT}"

# --- OS packages (task 15) -----------------------------------------------
# Each package is guarded by `command -v`: on a machine that already has it
# the step is a no-op; a missing package is installed via brew, and a failed
# brew run aborts loudly (set -euo pipefail).
# NOTE: untested on darwin from this environment (no brew here).
install_darwin_package() {
    local name="$1"
    if command -v "$name" >/dev/null 2>&1; then
        echo "install_darwin_package: skip existing ${name}"
        return 0
    fi
    echo "install_darwin_package: installing ${name} via brew"
    brew install "${name}"
}
install_darwin_package fzf
install_darwin_package emacs
install_darwin_package tmux
install_darwin_package make
# Powerline glyphs for p10k (dot_zsh/.p10k.zsh runs with nerdfont-complete +
# powerline): guard on font presence under <INSTALL_ROOT>/Library/Fonts rather
# than fc-list (macOS typically has no fontconfig, so the fc-list branch would
# be unreachable and the font would never be installed); loud no-op if neither
# a font file nor brew is present. Untested on darwin here.
if compgen -G "${INSTALL_ROOT}/Library/Fonts/*owerline*" > /dev/null; then
    echo "install_darwin_package: skip existing powerline fonts (~/Library/Fonts)"
elif ! command -v brew >/dev/null 2>&1; then
    echo "install_darwin_package: brew not found — cannot install powerline fonts (skipping)"
else
    echo "install_darwin_package: installing font-powerline via brew (untested)"
    brew install font-powerline
fi

# --- p10k instant prompt (task 15) ---------------------------------------
# p10k's instant prompt writes its snapshot to
# <INSTALL_ROOT>/.cache/p10k-instant-prompt/POWERLEVEL9K_INSTANT_PROMPT.zsh
# on the first prompt load; this step only guarantees the parent directory
# exists so that first write can never fail (the snapshot is populated by
# p10k itself on first load). mkdir -p is inherently idempotent. The
# interactive `p10k configure` wizard itself is task 12 (out of scope).
mkdir -p -- "${INSTALL_ROOT}/.cache/p10k-instant-prompt"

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

echo "darwin.sh: install steps complete"
