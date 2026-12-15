# Decide where deleted gdb printers live after the chezmoi migration

## Parent

Noted during 01-delete-stale-artifacts (2026-12-11).

## Type

FOLLOW-UP — needs user review; nothing executes it until the user converts it.

## What to build

Task 01 deleted the vendored `gdb/printers/` tree (audit finding: it carried
stray `.svn` metadata and was orphaned). `.gdbinit` still references
`$DOTFILES/gdb/printers/...` (with a `~/.dotfiles` fallback coming in task 06).
Task 06's spec only covers the fallback and editor identity — it does not say
whether the printers are (a) restored from git history into the chezmoi tree,
(b) installed to `~/.dotfiles` or `~/.local/share` at install time by
`scripts/post-update.sh` (task 13), or (c) dropped from `.gdbinit` entirely.
The user should pick one; task 06 or 13 implementer then acts on it.

## Acceptance criteria

- [ ] Reviewed by the user and converted into a real task (or rejected) — this file is a parking place, not a plan

Note (task 06 review, 2026-12-11): with the `~/.dotfiles` fallback in place,
bash/IDE-launched gdb now hits an ImportError at startup (printer dir absent)
instead of silently no-op-ing, until this decision lands.
