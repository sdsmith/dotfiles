#!/usr/bin/env bash
# install-fonts.sh — install terminal fonts (task 15).
#
# Invoked by scripts/os/{linux,darwin}.sh (from scripts/post-update.sh or the
# chezmoi apply/update hooks). Install root override: $1 > $DOTFILES_HOME >
# $HOME, so this can run against a temp dir for testing.
#
# linux:  extract the fonts/*.tar.gz Nerd Fonts into
#         <INSTALL_ROOT>/.local/share/fonts, file-by-file create-if-absent.
# darwin: Homebrew cask path for the MesloLGS Nerd Font (p10k's documented
#         macOS font route). NOTE: untested in this environment (no brew
#         here); a brew cask writes to the real ~/Library/Fonts and does not
#         honor the INSTALL_ROOT override.
#
# Idempotent: every step is create-if-absent / no-op-if-present, so a second
# run changes nothing. set -euo pipefail: a failed step aborts loudly.
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
REPO_ROOT="${CHEZMOI_SOURCE_DIR:-$(cd -- "${script_dir}/../.." && pwd -P)}"
INSTALL_ROOT="${1:-${DOTFILES_HOME:-$HOME}}"

# install_fonts_linux — extract every member of every fonts/*.tar.gz into
# <INSTALL_ROOT>/.local/share/fonts, skipping fonts already present.
install_fonts_linux() {
    local fonts_dir="${INSTALL_ROOT}/.local/share/fonts"
    local tarball member dst
    if ! compgen -G "${REPO_ROOT}/fonts/*.tar.gz" > /dev/null; then
        echo "install_fonts_linux: no fonts/*.tar.gz in ${REPO_ROOT}/fonts (skipping)"
        return 0
    fi
    mkdir -p -- "$fonts_dir"
    for tarball in "${REPO_ROOT}"/fonts/*.tar.gz; do
        while IFS= read -r member; do
            dst="${fonts_dir}/${member}"
            if [ -e "$dst" ]; then
                echo "install_fonts_linux: skip existing ${dst}"
                continue
            fi
            tar -xzf "$tarball" -C "$fonts_dir" "$member"
            echo "install_fonts_linux: installed ${dst}"
        done < <(tar -tzf "$tarball")
    done
}

# install_fonts_darwin — install the MesloLGS Nerd Font via a Homebrew cask
# (p10k's documented macOS route). Guarded: no-op if a MesloLGS font is
# already present under <INSTALL_ROOT>/Library/Fonts, loud skip if brew is
# missing. Untested here (no brew in this environment).
install_fonts_darwin() {
    local fonts_dir="${INSTALL_ROOT}/Library/Fonts"
    local entry
    for entry in "${fonts_dir}"/MesloLGS*; do
        if [ -e "$entry" ]; then
            echo "install_fonts_darwin: skip existing ${entry}"
            return 0
        fi
    done
    if ! command -v brew >/dev/null 2>&1; then
        echo "install_fonts_darwin: brew not found — skipping MesloLGS Nerd Font install" >&2
        return 0
    fi
    # NOTE: this cask installs into the real ~/Library/Fonts regardless of
    # INSTALL_ROOT (brew does not support per-user install roots). Untested
    # on darwin from this environment.
    brew install --cask font-meslo-lg-nerd
    echo "install_fonts_darwin: installed font-meslo-lg-nerd"
}

os_name="$(uname -s)"
case "$os_name" in
    Linux)  install_fonts_linux ;;
    Darwin) install_fonts_darwin ;;
    *)
        echo "install-fonts.sh: unsupported OS '$os_name' (expected Darwin or Linux)" >&2
        exit 1
        ;;
esac
