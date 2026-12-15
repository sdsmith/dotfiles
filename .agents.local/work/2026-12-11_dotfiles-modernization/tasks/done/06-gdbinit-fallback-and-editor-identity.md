# 06: .gdbinit DOTFILES fallback + consistent Emacs editor identity

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

Two coordinated changes (user stories 16 + 17):

1. `.gdbinit` resolves its gdb printer path from `$DOTFILES`, which is only set
   under zsh. Add a fallback to `~/.dotfiles` when `DOTFILES` is unset, so
   printers load under bash and IDE-launched gdb too.
2. Emacs is the single primary editor: delete the tracked `.vimrc` (dropped,
   not ported) and set `EDITOR` consistently to `emacsclient` (with the
   existing `-a='' -t` args) in both `.bashrc` and `.zshrc`.

## Acceptance criteria

- [ ] `.gdbinit` works with `DOTFILES` unset (printer path resolves to `~/.dotfiles/...`)
- [ ] `.vimrc` removed from tree and index
- [ ] `EDITOR` is set identically in `.bashrc` and `.zshrc` to `emacsclient` with the `-a='' -t` args
- [ ] `bash -n` / `zsh -n` pass on both rc files
- [ ] Separate commits

## Blocked by

- None - can start immediately

## COMMENTS

**What was done.** Two coordinated changes, in two commits: (1) `.gdbinit` now
resolves its printer path as `os.getenv("DOTFILES") or
os.path.expanduser("~/.dotfiles")`, so pretty-printer registration no longer
silently no-ops under bash and IDE-launched gdb; (2) deleted the tracked
`.vimrc` (dropped, not ported) and changed `.bashrc`'s `EDITOR` from `"nano"`
to `"emacsclient -a='' -t"`, uncommenting the matching `VISUAL` line, so
`.bashrc` and `.zshrc` export byte-identical `EDITOR`/`VISUAL` lines.

**Assumptions.**
- The `~/.dotfiles` fallback is the live dotfiles checkout (`~` = repo root),
  per the task brief; no printers were restored or relocated (parked
  follow-up `gdb-printers-home.md` governs that separately).
- The `.bashrc` `VISUAL` line was uncommented (not just added) so both rc
  files match the PRD's "set `EDITOR` consistently" intent while keeping
  identical editor identity in both shells.

**DEVIATIONS.**
- One: the `.bashrc` `VISUAL` line was uncommented to `"emacsclient -c -a
  emacs"` to match `.zshrc` exactly (the task text only mandates `EDITOR`;
  the PRD says "set `EDITOR` consistently" but the PRD's acceptance
  criteria also list a consistent editor identity, and matching `VISUAL` is
  the minimal way to make both rc files identical on that point). No
  behavior was lost: the line was already present, commented out.

**FOLLOW-UPS.**
- The vendored `gdb/printers/` tree's eventual home (restore /
  install-time / drop) remains a parked user decision
  (`follow-ups/gdb-printers-home.md`); the `.gdbinit` fallback is correct
  under any of those outcomes.
- `.bashrc:71` alias `enw="emacsclient -a='' -t"` and `.zshrc:323` alias
  `e="emacsclient -a='' -t"` now duplicate the `EDITOR` value; harmless,
  could be consolidated in a later hygiene pass (task 16 territory).

**Test command + result.**
- `bash -n .bashrc` — pass
- `zsh -n .zshrc` — pass
- `chezmoi diff` — not applicable (pre-conversion; task 07)
- Python parse check on the `.gdbinit` `python`…`end` block — pass; runtime
  check confirms unset `DOTFILES` resolves to `/home/agent/.dotfiles` and a
  set `DOTFILES` wins.

**Commits:** `544ab53` (`.gdbinit` fallback), `2294fc3` (`.vimrc` deletion +
`.bashrc` editor identity). Neither carries a `Co-authored-by` trailer.
