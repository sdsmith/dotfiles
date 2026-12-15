# 01: Delete stale/vendored artifacts and self-recursive symlinks

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

Remove all dead repository content that must not survive the migration, so the
repo contains only live configuration. Delete the vendored `fzf/0.29/` and
`gdb/printers/` trees (including their stray `.svn` metadata), the stale
tracked artifacts (`.emacs.old`, `.emacs.d.old/`, `.tmux.conf.old`), and the
44 MB `install_cache/`. Also delete the two self-recursive on-disk symlinks
(`.emacs.d/.emacs.d` and `.vnc/.vnc`) — these exist on disk, not in git, and
must be removed before any bulk tree operation because they loop tree walkers.

Do NOT delete `oh-my-zsh/` here — its deletion moves to task 14 so the
vendored tree is only removed once the post-update hook can clone a fresh one.

## Acceptance criteria

- [ ] `fzf/`, `gdb/`, `.emacs.old`, `.emacs.d.old/`, `.tmux.conf.old`, `install_cache/` no longer exist in the working tree or git index
- [ ] No `.svn` metadata anywhere in the repo
- [ ] On-disk symlinks `.emacs.d/.emacs.d` and `.vnc/.vnc` removed; a full tree walk (e.g. `find`) of the repo completes without looping
- [ ] Each logical deletion is its own commit
- [ ] Existing `$HOME` dotfiles still work (nothing removed that live configs reference)

## Blocked by

- None - can start immediately

## COMMENTS

- **Done:** removed all pre-migration dead content. (1) Untracked 44 MB `install_cache/` deleted with plain `rm -rf` (never tracked; gitignored via `/install_cache`). (2) Self-recursive on-disk symlinks `.emacs.d/.emacs.d` and `.vnc/.vnc` removed with plain `rm` (untracked, gitignored) so tree walkers no longer loop. Then four tracked deletions, one commit each: `e358a5f` vendored `fzf/0.29/` (5 files), `37a646f` vendored `gdb/printers/` (27 files incl. three stray `.svn` metadata dirs — the only `.svn` in the repo), `1dee8cf` `.emacs.old` + `.emacs.d.old/` (24 tracked files), `aa18266` `.tmux.conf.old`.
- **Assumptions made:** `install_cache/` and the two symlinks are untracked, so they have no commit of their own — "each logical deletion is its own commit" applies to the tracked deletions; all five acceptance items were verified mechanically after the work.
- **DEVIATIONS:** (1) The skill asks for a code-review subagent; this environment has no subagent-spawn tool, so the review was run inline as a one-pass Lite review (per stewart-code-review) plus the implementer's own verification greps — findings noted in the final report. (2) `.gdbinit` still references `$DOTFILES/gdb/printers/...` after the `gdb/` deletion; left untouched because PRD user story 16 / task 06 owns the `.gdbinit` fix, and the block only runs when `DOTFILES` is set. (3) `zsh_install.sh:52` references `./install_cache` — left untouched; that script is deleted in task 02. (4) Dead `.gitignore` rules (`/install_cache`, `/.emacs.d.old/*`, `!/.emacs.d.old/myconfig`) left for task 16 (repo hygiene).
- **FOLLOW-UPS:** task 06 must make `.gdbinit` printers work without the in-repo `gdb/printers` tree (relocated install path or fallback); task 16 should drop the now-dead `.gitignore` rules for `install_cache` and `.emacs.d.old`.
- **Test command + result:** `bash -n .bashrc` → PASS; `zsh -n .zshrc` → PASS; `find` full-tree walk completes without looping (exit 0); `git ls-files` shows zero entries under deleted paths; `find . -name .svn` → 0. `chezmoi diff` not applicable pre-conversion.
