# Reviewer brief — task 06

## Thesis

Two coordinated, independent changes for consistent editor identity and
gdb printer loading under all shells: (1) `.gdbinit` resolves its printer
path from `$DOTFILES` with a fallback to `~/.dotfiles` when unset, so
pretty printers load under bash and IDE-launched gdb, not just zsh; (2)
the tracked `.vimrc` is deleted (dropped, not ported) and `.bashrc`'s
`EDITOR` is changed from `"nano"` to `"emacsclient -a='' -t"`, making
`.bashrc` and `.zshrc` export byte-identical `EDITOR` and `VISUAL`
lines.

## Invariants a fresh reviewer cannot re-derive from code

- The `~/.dotfiles` fallback assumes the dotfiles repo lives at `~/.dotfiles`
  (it does on this machine: `~` = repo root). This is the documented
  fallback location from the task brief, not a re-derivable fact.
- The vendored `gdb/printers/` tree was deleted in task 01 and has no
  decided home yet (parked follow-up `gdb-printers-home.md`). The `.gdbinit`
  fallback path is intentionally correct under any of the eventual
  outcomes (restore / install-time / drop); no printers were restored or
  relocated in this task.
- `.bashrc:47` `VISUAL` was uncommented (not newly added) to match
  `.zshrc:464` exactly; the line existed, commented, before this change.
- `ALTERNATE_EDITOR=""` in `.bashrc:45` is intentional and was left
  untouched — it controls nano/ALTERNATE_EDITOR semantics, not the primary
  editor.
- The two changes are in separate commits (`544ab53` for `.gdbinit`,
  `2294fc3` for `.vimrc` + `.bashrc`) per the task's "Separate commits"
  acceptance criterion.
- `chezmoi diff` is not run: the tree is not yet chezmoi-converted
  (task 07). Test suite for this task is `bash -n .bashrc` + `zsh -n .zshrc`
  only, per AGENTS.md pre-conversion.

## Facts already verified

- `bash -n .bashrc` — pass
- `zsh -n .zshrc` — pass
- Python `ast.parse` on the `.gdbinit` `python`…`end` block — pass
- Runtime check: unset `DOTFILES` resolves to `/home/agent/.dotfiles`;
  set `DOTFILES` wins
- `git diff HEAD~2...HEAD` shows only `.gdbinit`, `.vimrc` (deleted),
  `.bashrc`, and the bookkeeping/reviewer-brief files; no unrelated
  changes, no `Co-authored-by` trailer on either commit
- Untracked `.config/espanso/espanso` was never staged or committed
