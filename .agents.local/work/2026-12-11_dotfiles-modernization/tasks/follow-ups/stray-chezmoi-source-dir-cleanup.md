# Follow-up: remove stray chezmoi source-dir artifacts (user OK required)

Created 2026-12-15 (source-dir resolution investigation).

`chezmoi init` (bare, no repo arg) run in the repo root on 2026-12-14 left:

- `~/.local/share/chezmoi` — an EMPTY git working tree (no commits, no
  remote), created by `chezmoi init`'s "no existing source dir → init a new
  git repo at the default source dir" step. Evidence recorded in
  `.agents.local/work/2026-12-11_dotfiles-modernization/evidence-stray-local-share-chezmoi.txt`.
- `~/.cache/chezmoi/chezmoistate.boltdb` — empty state DB, created by the
  same init.

Both are harmless today because the live config pins
`sourceDir = "/home/agent/.dotfiles"`. But if that line ever goes away
(config re-rendered wrong, key misplaced under a `[section]` header — the
2026-12-14 bug), chezmoi would silently fall back to the empty
`~/.local/share/chezmoi` and report 0 targets.

Proposed cleanup (after user OK):
1. `chezmoi state reset` (removes the empty boltdb state file)
2. `rm -rf ~/.local/share/chezmoi` (confirmed empty: no commits, no remote,
   no files)

Neither action touches dotfiles or $HOME targets.
