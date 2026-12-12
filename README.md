# Installation

```sh
git clone <repo_link> ~/.dotfiles
```

The old hand-rolled install scripts (`install.sh`, `zsh_install.sh`,
`install.bat`) have been removed as part of the chezmoi migration; the
chezmoi-based install instructions will land with that migration (see
`chezmoi-migration.md`). The `wsl/` scripts remain available as manual
helpers for Windows/WSL.

The output will warn you if you are missing anything that is needed as part of setup. Add what is missing yourself (how will depend on the OS and distro) and then re-run the script until it's happy :).

Make sure to install the fonts  on the system hosting your terminal that are used as part of the configuration. See the "Font" section.

# Fonts
- Editor: [Liberation Mono](https://www.fontsquirrel.com/fonts/liberation-mono) (the one with the dotted zero)
- Terminal: [MesloLGS NF](https://github.com/romkatv/powerlevel10k#automatic-font-installation)
