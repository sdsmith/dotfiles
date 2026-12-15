# Dotfiles (chezmoi)

This repo is a [chezmoi](https://www.chezmoi.io/) source repository: every
dotfile is a managed target, and `chezmoi` is the only install path.

## Onboarding a fresh machine

```sh
git clone <repo_link> ~/.dotfiles
cd ~/.dotfiles
chezmoi -S ~/.dotfiles init
chezmoi apply
```

- `chezmoi -S ~/.dotfiles init` renders the active config from
  `.chezmoi.toml.tmpl` (written to `~/.config/chezmoi/chezmoi.toml`) and
  pins `sourceDir` to the clone. The root `chezmoi.toml` in the repo is
  only a reference copy.
- **`-S ~/.dotfiles` is required.** A bare `chezmoi init` does NOT adopt the
  directory you are in: with no existing source dir it creates a NEW empty
  git repo at the default source dir (`~/.local/share/chezmoi`) and renders
  `.chezmoi.toml.tmpl` from your CWD into the config — leaving every later
  `chezmoi` command pointed at that empty repo. Verified against this
  chezmoi build (v2.75.0); the `-S` flag is the fix, which is why the
  rendered config pins `sourceDir` explicitly.
- `chezmoi apply` materializes every target in `$HOME` and then runs the
  `apply` hook — `scripts/post-update.sh` — which does the install-time
  work: OS-specific trees, the `run_remote` helper, oh-my-zsh + zsh
  plugins (powerlevel10k, zsh-syntax-highlighting, zsh-completions), tpm +
  tmux plugins, fonts, the `utils/` build, and required packages. Every
  step is idempotent, so re-running it is safe.
- Day 2:

  ```sh
  cd ~/.dotfiles
  chezmoi update   # git pull + re-apply, runs the same hook
  ```

### tmux plugins need GitHub SSH access

Only the tmux plugin step (tpm) requires SSH to GitHub — tpm rewrites
`@plugin 'org/repo'` lines to `github:org/repo.git` URLs. All other clones
run over HTTPS. The hook probes `ssh -T git@github.com` and, if access
is unavailable, **skips only the tmux step loudly** (naming both fixes):

1. forward an ssh-agent holding a GitHub key into the machine, or
2. register a machine-local key with GitHub first.

No key ever lives in this repo. Once access exists, a later `chezmoi
apply` or `chezmoi update` completes the tmux step automatically — there
is no manual re-run step. (See
`.agents.local/adr/0001-ssh-access-is-a-nonblocking-precondition-for-tmux.md`.)

## Machine-local overrides

Per-machine files that should not be shared go in `~/.dotfiles.machine/`
(untracked, machine-local). The shell rc sources
`~/.dotfiles.machine/.zshrc` when present, so they shadow the managed
files for whatever they contain.

## Alternative install path: the sandbox provisioner

For sbx sandboxes, the ansible provisioner (`provision/ansible/`, its own
PRD) remains a valid install path: it provisions the sandbox and installs
the dotfiles, machine files, and the Shelley service directly, without
running the chezmoi pipeline. On regular machines, `chezmoi` is the path.

## Fonts

- Editor: [Liberation Mono](https://www.fontsquirrel.com/fonts/liberation-mono)
  (the one with the dotted zero)
- Terminal: [MesloLGS NF](https://github.com/romkatv/powerlevel10k#automatic-font-installation)

On Linux the install hook unpacks the bundled `fonts/*.tar.gz` into
`~/.local/share/fonts`, so a fresh machine gets them automatically.
Otherwise install them on the system hosting your terminal.

## WSL helpers

The `wsl/` scripts remain available as manual helpers for
Windows/WSL drive mounting.
