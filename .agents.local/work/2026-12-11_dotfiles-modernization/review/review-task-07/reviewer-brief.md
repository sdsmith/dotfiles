# Reviewer brief — task 07

## Thesis

This is the pure rename pass of the chezmoi migration: point chezmoi at the repo
itself as the source tree (`chezmoi init` in place, source = repo root, dest = $HOME)
and rename every tracked dotfile into chezmoi's `dot_*`/`private_*` layout in ONE
`git mv` commit, exactly per the rename table (chezmoi-migration.md §3, mirrored in
the task file). No content changes to the renamed files (except one line in
AGENTS.md's documented test command) — all content work (templates, dot_gitignore
content) is deliberately deferred to tasks 08/16. The commit must be a clean,
100%-similarity rename set that is fully rollback-able with `git reset --hard`.

## Invariants a fresh reviewer cannot re-derive from code

- The rename table in the task file / chezmoi-migration.md §3 is authoritative.
  `.vimrc` is already gone (task 06) — its absence from this commit is correct,
  not a miss.
- `dot_zshrc` MUST keep mode 100755 (executable bit). chezmoi applies with the
  user's umask, not git's stored mode, so the exec bit only survives the
  migration if git preserves it here.
- `dot_gitignore` (from `.gitignore_global`) MUST be byte-identical to the old
  file — content changes are task 16's job, and this file becomes `~/.gitignore`,
  global to every repo via `core.excludesfile`.
- `$HOME` symlinks dangle after this commit by design (rename + `chezmoi apply`
  happen together in task 11). `chezmoi diff` therefore shows large diffs right
  now — that is expected, not a defect.
- The commit must contain ONLY the renames (+ the AGENTS.md test-command line).
  Untracked files (`.agents.local/`, `agents/`, `*.local.md`,
  `private_emacs.d/{elpa,eln-cache,artifacts}`, `private_config/espanso/espanso`)
  must NOT be staged.
- chezmoi state lives OUTSIDE the repo: `~/.config/chezmoi/chezmoi.toml`
  (`sourceDir = "/home/agent/.dotfiles"`) + `chezmoistate.boltdb`. No `.chezmoi/`
  dir should appear in the repo or the commit.

## Facts already verified

- `bash -n dot_bashrc` → OK; `zsh -n dot_zshrc` → OK.
- `chezmoi source-path` → `/home/agent/.dotfiles`; `chezmoi list` shows the
  renamed targets; `chezmoi diff` → rc=0 (large but clean diffs, pre-apply).
- `git ls-files -s dot_zshrc` → mode 100755; `git show --stat` on the commit shows
  18 renames at 100% similarity + 1 modification (AGENTS.md).
- Commit carries no `Co-authored-by: Shelley` trailer.

## Deviations / notes the reviewer needs

- Environment quirk: after `chezmoi init -S <repo> -D $HOME`, chezmoi v2.75.0
  did not persist the source path (configState in `chezmoistate.boltdb` was
  empty and `chezmoi source-path` still reported the default
  `~/.local/share/chezmoi`, so `chezmoi diff` failed). `~/.config/chezmoi/chezmoi.toml`
  was therefore written BY HAND (`sourceDir = "/home/agent/.dotfiles"`) to make
  `chezmoi` work. This file is outside the repo and not part of the diff — flag
  it only if the repo's own `chezmoi.toml` (task 09/10) is expected to supersede
  it, or if it should be created differently.
- An untracked, dangling self-referential symlink
  `private_config/espanso/espanso` (leftover from the old self-recursive
  installer; pointed at the old `.config/espanso` path) was DELETED from disk
  because it made `chezmoi list`/`diff` crash. It was never tracked or
  committed; the repo tree is unchanged by this.
