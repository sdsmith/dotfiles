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

# install_oh_my_zsh — clone oh-my-zsh into <INSTALL_ROOT>/.oh-my-zsh via the
# unattended installer, create-if-absent. The installer honors HOME, so the
# install root override is passed as HOME. --keep-zshrc preserves the managed
# dot_zshrc (task 14). A failed download/clone aborts loudly (set -e).
install_oh_my_zsh() {
    local zsh_dir="${INSTALL_ROOT}/.oh-my-zsh"
    if [ -d "$zsh_dir" ]; then
        echo "install_oh_my_zsh: skip existing ${zsh_dir}"
        return 0
    fi
    mkdir -p -- "$INSTALL_ROOT"
    HOME="$INSTALL_ROOT" sh -c "$(curl -fsSL https://raw.githubusercontent.com/ohmyzsh/ohmyzsh/master/tools/install.sh)" "" --unattended --keep-zshrc
    echo "install_oh_my_zsh: installed ${zsh_dir}"
}

# install_zsh_custom_plugin <name> <url> — clone a plugin into
# <INSTALL_ROOT>/.oh-my-zsh/custom/plugins/<name>, create-if-absent (task 14).
# No re-pull: an existing clone is left untouched.
install_zsh_custom_plugin() {
    local name="$1"
    local url="$2"
    local dst="${INSTALL_ROOT}/.oh-my-zsh/custom/plugins/${name}"
    if [ -d "$dst" ]; then
        echo "install_zsh_custom_plugin: skip existing ${dst}"
        return 0
    fi
    mkdir -p -- "$(dirname -- "$dst")"
    git clone --depth 1 "$url" "$dst"
    echo "install_zsh_custom_plugin: installed ${dst}"
}

# install_oh_my_zsh_custom_symlink <rel> — symlink
# <REPO_ROOT>/oh-my-zsh-custom/<rel> into <INSTALL_ROOT>/.oh-my-zsh/custom/<rel>,
# create-if-absent (folds in the old oh-my-zsh-custom/install.sh, task 14).
# Fails loudly if a regular file already occupies the destination.
install_oh_my_zsh_custom_symlink() {
    local rel="$1"
    local src="${REPO_ROOT}/oh-my-zsh-custom/${rel}"
    local dst="${INSTALL_ROOT}/.oh-my-zsh/custom/${rel}"
    if [ -h "$dst" ]; then
        echo "install_oh_my_zsh_custom_symlink: skip existing symlink ${dst}"
        return 0
    fi
    if [ -e "$dst" ]; then
        echo "install_oh_my_zsh_custom_symlink: ${dst} exists and is not a symlink" >&2
        return 1
    fi
    mkdir -p -- "$(dirname -- "$dst")"
    ln -s -- "$src" "$dst"
    echo "install_oh_my_zsh_custom_symlink: installed ${dst}"
}

# install_oh_my_zsh_custom — symlink every custom plugin dir and theme file
# from oh-my-zsh-custom/ into $ZSH_CUSTOM (task 14).
install_oh_my_zsh_custom() {
    local custom_src="${REPO_ROOT}/oh-my-zsh-custom"
    local entry
    for entry in "${custom_src}"/plugins/*; do
        [ -e "$entry" ] || continue
        install_oh_my_zsh_custom_symlink "plugins/${entry##*/}"
    done
    for entry in "${custom_src}"/themes/*; do
        [ -e "$entry" ] || continue
        install_oh_my_zsh_custom_symlink "themes/${entry##*/}"
    done
}

# install_tpm — clone tpm into <INSTALL_ROOT>/.tmux/plugins/tpm (create-if-
# absent), seed <INSTALL_ROOT>/.tmux.conf from the repo's dot_tmux.conf when
# missing (the hook may run before chezmoi targets land), then install the
# tmux.conf @plugin set via tpm's install_plugins — a no-op when every
# expected plugin dir already exists (task 14).
install_tpm() {
    local plugins_dir="${INSTALL_ROOT}/.tmux/plugins"
    local tpm_dir="${plugins_dir}/tpm"
    if [ ! -d "$tpm_dir" ]; then
        mkdir -p -- "$plugins_dir"
        git clone --depth 1 https://github.com/tmux-plugins/tpm "$tpm_dir"
        echo "install_tpm: installed ${tpm_dir}"
    else
        echo "install_tpm: skip existing ${tpm_dir}"
    fi
    local conf="${INSTALL_ROOT}/.tmux.conf"
    if [ ! -e "$conf" ]; then
        mkdir -p -- "${INSTALL_ROOT}/.tmux"
        cp -p -- "${REPO_ROOT}/dot_tmux.conf" "$conf"
        echo "install_tpm: seeded ${conf} from repo dot_tmux.conf"
    fi
    local plugin missing=""
    while IFS= read -r plugin; do
        [ -n "$plugin" ] || continue
        if [ ! -d "${plugins_dir}/${plugin##*/}" ]; then
            missing=1
        fi
    done < <(grep -oE "^set[[:space:]]+-g[[:space:]]+@plugin[[:space:]]+'[^']*'" -- "$conf" | sed -E "s/^set -g @plugin '//; s/'$//")
    if [ -z "$missing" ]; then
        echo "install_tpm: all tmux plugins already installed, skipping"
        return 0
    fi
    # tpm reads $HOME/.tmux.conf, hence the HOME override. tpm clones via
    # ssh-style "github:org/repo.git" URLs, so seed the per-user git config
    # under the overridden HOME with an https rewrite (no-op if already set).
    local home_git="${INSTALL_ROOT}/.config/git/config"
    if [ ! -f "$home_git" ] || ! grep -q "url\.https://github.com/" -- "$home_git"; then
        mkdir -p -- "$(dirname -- "$home_git")"
        printf '[url "https://github.com/"]\n\tinsteadOf = github:\n\tinsteadOf = https://git::@github.com/\n' > "$home_git"
    fi
    HOME="$INSTALL_ROOT" bash "$tpm_dir/bin/install_plugins"
    echo "install_tpm: installed tmux plugins from ${conf}"
}
