# 11: Neutralize old $HOME state, review diff, then apply

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

HITL — the user must review `chezmoi diff` and the `chezmoi apply -n` output before `chezmoi apply` runs.

## Phase

2 (chezmoi tree conversion)

## What to build

Land the migration on this machine. Remove the old `$HOME` symlinks that point
into the repo under their old names (bashrc, zshrc, bash_profile, tmux.conf,
gdbinit, vimrc, inputrc, ptconfig.toml, .gitignore, .gitconfig, .vnc, .emacs.d,
.config/espanso, .zsh/.p10k.zsh, and any others `chezmoi list` reveals), run
`chezmoi diff` and `chezmoi apply -n` for review, then — after user approval —
run `chezmoi apply`. The rename (task 07) and apply must happen in one sitting
because `$HOME` symlinks are dangling between the steps. The end state on this
machine: `$HOME` symlinks point into the repo under the new names; the machine
is fully chezmoi-managed with zero data loss for already-configured files.
Existing machine files (`.dotfiles.machine/` shadowing) must not be treated as
errors.

## Acceptance criteria

- [ ] `chezmoi diff` reviewed by the user before apply
- [ ] `chezmoi apply` completes; `chezmoi diff` is then empty
- [ ] `$HOME` symlinks resolve into the repo under the new chezmoi names; interactive bash and zsh start cleanly
- [ ] Existing files with local edits were not clobbered (zero data loss)
- [ ] `chezmoi list` matches the expected target set

## Blocked by

- [08-go-templates](./08-go-templates.md)
- [09-os-prefixed-targets](./09-os-prefixed-targets.md)
- [10-create-local-bin-utilities](./10-create-local-bin-utilities.md)
