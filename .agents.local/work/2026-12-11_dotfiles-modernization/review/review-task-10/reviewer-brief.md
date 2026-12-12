# Reviewer brief — task 10

## Thesis

The small PATH utilities scattered across `bash/`, `shell/`, `zsh/`, and
`utils/` become real chezmoi-managed executables: `create_local/bin/<name>`
targets that `chezmoi apply` installs as ordinary files in `~/.local/bin`
(PRD goal 15), replacing the old convention of putting the repo's source
directories on PATH. With all 11 utilities relocated, the now-degenerate PATH
entries (`$DOTFILES/bash`, `$DOTFILES/shell`, `$DOTFILES/zsh`) are dropped
from both rc templates; `bash/dates.sh` is a *sourced* library (referenced by
absolute path), so it is the only legitimate resident of `bash/` and does not
need PATH presence.

## Invariants a fresh reviewer cannot re-derive from code

- `create_local/bin/` is a chezmoi *create* target: it must be a real
  executable file in `~/.local/bin` after apply, not a symlink into the repo.
  The exec bit in the git index (100755) is what makes chezmoi install it as
  executable — `git_get_latest_release_tag` arrived at 100644 and had to be
  promoted with `git update-index --chmod=+x` (a plain `chmod` would leave
  the index stale and install a non-executable file).
- `bash/dates.sh` must stay at `bash/dates.sh`: `dot_bashrc.tmpl` sources it
  by the absolute path `${HOME}/.dotfiles/bash/dates.sh`; it is never looked
  up via PATH.
- `utils/Makefile` and `utils/in_hg.c` are the C build tree consumed by task
  15's `build-utils.sh` (outputs to `~/.local/bin`); `utils/install_google_benchmark.sh`
  and `utils/setup_pyre.sh` are parked as a follow-up
  (`tasks/follow-ups/setup-scripts-follow-up.md`) and intentionally untouched.
- The dropped PATH fragments are load-bearing only because *nothing else* is
  expected to land in `bash/`, `shell/`, or `zsh/` at the old location in the
  future: p10k lives at `dot_zsh/.p10k.zsh` (task 07) and is sourced from
  `~/.zsh/`, not `$DOTFILES/zsh`. If a later task re-adds executables to
  `bash/` or `shell/`, that decision would need revisiting.
- `chezmoi apply` is NOT run in this repo (it is the live dotfiles checkout,
  `$HOME == sourceDir`); verification is dry (`chezmoi diff`/`chezmoi list`
  only). So "lands in `~/.local/bin`" is verified as a chezmoi target
  declaration, not by inspecting `~/.local/bin`.
- Bookkeeping (task file in `tasks/done/`, this brief) is untracked until a
  follow-up bookkeeping commit — the implementation commit `f02dcca` contains
  only the 11 renames and the 2 rc template edits.

## Facts already verified

- `bash -n dot_bashrc.tmpl` — pass
- `zsh -n executable_dot_zshrc.tmpl` — pass
- `chezmoi diff` — exit 0; diff shows all 11 new `create_local/bin/*` targets
  (rendered at `~/.local/bin/<name>`), alongside pre-existing diffs from
  earlier tasks (`.bashrc`, `.gdbinit`, p10k, etc.).
- `git ls-files -s create_local/bin` — all 11 at mode 100755.
- `git status` — clean staged state pre-commit: 11 renames + 2 modified rc
  templates; `bash/` holds only `dates.sh`; `shell/` and `zsh/` removed;
  `utils/` untouched apart from `shelley-move-repo` leaving.
- No in-tree reference to the moved utilities' old paths remains (grep across
  tracked tree; only stale prose in `chezmoi-migration.md` and task docs,
  which are not part of this change).
- Commit: `f02dcca` ("Move PATH utilities to create_local/bin targets; tidy
  rc PATH entries"). No Co-authored-by trailer added (global git config
  handles it).
