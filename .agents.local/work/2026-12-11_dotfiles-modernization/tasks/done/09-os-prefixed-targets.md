# 09: Relocate per-OS configs into os/ folders (hook-gated install)

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

2 (chezmoi tree conversion)

## What to build

Retire the orphaned per-OS directories (`os/`, `iterm2/`, `windows-terminal/`,
`templates/`) by consolidating their contents under `os/<os>/` as **plain
tracked files that are NOT chezmoi targets** — the install-time, OS-gated
copy into `$HOME` is task 13's `scripts/os/*.sh` hooks (user-approved
re-plan; see COMMENTS).

- `os/mac/.config/ghostty/config` → `os/darwin/.config/ghostty/config`
- `os/mac/.config/karabiner/karabiner.json` → `os/darwin/.config/karabiner/karabiner.json`
- `iterm2/com.googlecode.iterm2.plist` → `os/darwin/Library/Application Support/iTerm2/com.googlecode.iterm2.plist`
- `os/ubuntu/.fzf.zsh` → `os/linux/.fzf.zsh`
- `windows-terminal/settings.json` → `os/windows/AppData/Local/Microsoft/Windows Terminal/settings.json`
- `templates/` is empty after task 07; remove it

Install-time mapping (implemented by task 13, not this task):
`os/darwin/*` → `~/*` on macOS; `os/linux/*` → `~/*` on Linux;
`os/windows/*` → `%LOCALAPPDATA%/*` on native Windows (WSL unaffected).

## Acceptance criteria

- [x] All five files relocated per the table; content otherwise unchanged
- [x] `os/`, `iterm2/`, `windows-terminal/`, `templates/` no longer exist (except the new `os/<os>/` layout)
- [x] `chezmoi list` shows none of these files as managed targets
- [x] `chezmoi diff` unchanged (exit 0, no new targets)
- [x] Single commit

## Blocked by

- [07-chezmoi-init-and-rename](./07-chezmoi-init-and-rename.md)

## Comments

- [2026-12-11] User-approved re-plan: the original spec (chezmoi OS-prefixed
  targets `darwin_*`/`linux_*`/`windows_*`) is impossible with the installed
  chezmoi v2.75.0 — it treats those prefixes as literal names and applies
  every target on every OS (verified empirically: a `darwin_` target is
  applied on Linux and the prefix is not stripped; the prefix table in the
  v2.75.0 source has no OS prefixes). Per-OS files therefore live in
  `os/<os>/` plain folders and are installed by task 13's OS hooks
  (create-if-absent, no clobber). PRD stories 3/4 mechanism changes from
  "chezmoi OS-prefixed targets" to "os/ folders + post-update hooks";
  chezmoi `diff`/`merge` coverage is intentionally waived for these files.
  (First attempt of this task stopped and fully reverted on discovering the
  limitation; tree was returned to the fixed point.)

## COMMENTS

**Implement stage** (2026-12-12)

What was done: all five per-OS config files relocated by `git mv` to the
plain `os/<os>/` layout, empty old parent directories (`os/mac`, `os/ubuntu`,
`iterm2`, `windows-terminal`) and the empty `templates/` tree removed, and the
five renames committed as 85402d6 on branch `chezmoi` (fixed point 6ab8549).

Assumptions: none beyond the approved re-plan in the task brief.

DEVIATIONS: none.

Verification evidence:
- All five moves show as 100% renames in `git diff --staged -M` (0 insertions,
  0 deletions) — content byte-identical.
- `os/`, `iterm2/`, `windows-terminal/`, `templates/` no longer exist; `os/`
  now contains exactly `os/darwin` (.config/ghostty, .config/karabiner,
  Library/Application Support/iTerm2), `os/linux` (.fzf.zsh), `os/windows`
  (AppData/Local/Microsoft/Windows Terminal/settings.json).
- `chezmoi diff` exits 0. Programmatic per-file comparison of the pre-task
  and post-task diffs: no previously-listed entry has any changed content
  (0 common entries with differing bodies). The only delta is that the
  pending "new file" entries for the uninstalled iterm2 plist (and the
  `os/mac`/`os/ubuntu`/`windows-terminal`/`templates` dir entries that were
  pending at the fixed point because those trees were untracked-but-present
  under the source dir) now appear under the new `os/<os>/` paths — i.e. the
  same pending files, relocated, exactly as the re-plan intends. No
  previously-managed target's content changed, and no new managed targets
  appeared.
- `chezmoi list`: none of the five files is listed as a managed (applied)
  target; the only new list entries are directory-skeleton entries for the
  new `os/<os>/` trees (plus the pending plist file that was already listed
  at its old path before this task).
- `bash -n dot_bashrc.tmpl` and `zsh -n executable_dot_zshrc.tmpl` both pass
  (AGENTS.md's rc syntax checks; the files are now the .tmpl forms).

FOLLOW-UPS: none (task 13 implements the install hooks, already tracked).

Test command + result: `chezmoi diff` exit 0 (see above); rc syntax checks
pass; `git status --short` shows exactly the 5 staged renames at commit time.

**Fix stage** (2026-12-12)

Review finding (MAJOR): against a **fresh** state db (isolated sandbox with
fresh sourceDir/dest), two of the five relocated files — the iterm2 plist
and the Windows Terminal `settings.json` — were still chezmoi targets at
their new `os/<os>/` paths: `chezmoi list` listed them and a sandbox
`chezmoi apply` created `$DEST/os/…` copies of both. The other three are
skipped only incidentally by chezmoi's dot-component rule; `os/` itself is
not treated specially. The Implement-stage "substance-identical diff"
claim therefore holds **only against this machine's (stale) state db** —
against a fresh state db, both the old and the new layout create unwanted
`$HOME/os/…` targets.

Fix: added `.chezmoiignore` at the repo root containing exactly `os`
(commit to follow), which removes the entire `os/` tree from chezmoi's
target set. The pattern is a bare relative path (no leading `/`, which
chezmoi rejects); only the top-level `os/` tree is affected, and the files
remain tracked and intact in the working tree (the ignore is a chezmoi-only
concern).

Post-fix verification (acceptance criteria 3/4 read against the fresh-state
scenario, which is the effective criterion):
- `chezmoi list | grep -c '^os/'` → `0`
- `chezmoi diff` → exit 0, `chezmoi diff | grep -c '^diff --git a/os/'` → `0`
- Fresh-state sandbox: `chezmoi -S` (config sourceDir = this repo)
  `chezmoi -D /tmp/fixchk/dest apply` (isolated XDG config/cache); the run
  aborts on an unrelated pre-existing executable target (`bash/remote`) but
  `[ ! -e /tmp/fixchk/dest/os ]` — **nothing under `$DEST/os/` was created**.
- All five files still present in the working tree, byte-identical to
  commit 85402d6 (verified per file with `git diff 85402d6 -- <path>`).

Downstream note: task 11's `chezmoi diff` / `apply -n` review must contain
zero `os/` entries (no iterm2 plist hunk, no Windows Terminal settings hunk);
if it does, this fix did not land.

FOLLOW-UPS: none.
