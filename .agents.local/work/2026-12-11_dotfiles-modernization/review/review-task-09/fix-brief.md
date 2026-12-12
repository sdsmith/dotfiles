# Fix brief — task 09 (review stage 2026-12-12)

Commit under review: 85402d6 on branch `chezmoi` (parent 6ab8549).

## Issue 1 (MAJOR — blocks gate): two of the five relocated files are still
## chezmoi targets in the fresh-state scenario

### Finding

chezmoi v2.75.0 treats **any** plain (non-`_`-prefixed) file under the source
dir as a target for the same-named `$HOME` path — including files in
`os/<os>/` subdirectories. `os/` is NOT treated specially (verified
empirically per the review checklist). Two of the five files leak through
because their target paths contain no dot-component; the other three
(`.config/ghostty/config`, `.config/karabiner/karabiner.json`, `.fzf.zsh`)
are silently skipped by chezmoi's dot-component rule:

- `chezmoi list` lists (both on this machine and with a fresh isolated
  state db):
  - `os/darwin/Library/Application Support/iTerm2/com.googlecode.iterm2.plist`
  - `os/windows/AppData/Local/Microsoft/Windows Terminal/settings.json`
  - plus the directory skeletons (`os`, `os/darwin`, `os/windows`, …).
- A **real `chezmoi apply` in an isolated sandbox** (fresh state db,
  sourceDir = this repo, destination = a /tmp dir) created
  `$DEST/os/darwin/Library/…/com.googlecode.iterm2.plist` and
  `$DEST/os/windows/…/settings.json`. Consequences:
  - Fresh clone (PRD story 2: clone → init → apply) and task 11's apply
    would install these two files at `$HOME/os/…` — unintended duplicates
    of what task 13's `os/<os>` hooks install at the real locations
    (`~/Library/…`, `%LOCALAPPDATA%/…`).
  - On THIS machine (sourceDir == $HOME), an apply would write them back
    into the repo tree, and task 11's acceptance criterion "chezmoi diff
    is then empty" would be satisfied only by silently adopting these two
    files as managed targets.

This contradicts the task thesis ("these files must NOT be chezmoi
targets") and acceptance criteria 3/4 in the fresh-state reading.

### Adjudication of the implementer's deviation claim

The claim "post-task `chezmoi diff` is substance-identical to the 6ab8549
fixed point (same pending files, paths moved old→new; 0 previously-managed
targets changed)" is **TRUE against this machine's (stale) state db** —
re-verified: the fixed point had `iterm2/…plist` +
`windows-terminal/settings.json` pending; post-task the same two files are
pending at the new `os/…` paths, and no other common diff entry changed.
But it is true only against *this machine's* state db: against a **fresh**
state db, both the old and the new layout create unwanted `$HOME/…`
targets. The relocation therefore did not make the two non-hidden files
"not chezmoi targets", and the task file's COMMENTS (which cite only the
stale-state diff/list) do not disclose this.

### Remediation (exact)

1. Create `/home/agent/.dotfiles/.chezmoiignore` containing exactly:

   ```
   os
   ```

   chezmoi matches ignore patterns against the full source-relative path,
   so `os` excludes only the top-level `os` tree (a nested directory named
   `os` elsewhere would still be a target — none exists). Do NOT use a
   leading `/` (chezmoi rejects `/os` as an invalid path). Do NOT rename to
   `_os/` — that would change the user-approved `os/<os>` layout.
   Verified: with this file present, `chezmoi list` shows zero `os/`
   entries, `chezmoi diff` has zero `os/` entries (exit 0), and a fresh-
   state sandbox `chezmoi apply` creates nothing under `$DEST/os`.

2. Verify (run after adding the file, from /home/agent/.dotfiles):
   - `chezmoi list | grep -c '^os/'` → `0`
   - `chezmoi diff` → exit 0, and `chezmoi diff | grep -c '^diff --git a/os/'` → `0`
   - Fresh-state sandbox apply (NEVER apply against $HOME):
     ```sh
     mkdir -p /tmp/fixchk/{cfg/chezmoi,cc,dest}
     echo 'sourceDir = "/home/agent/.dotfiles"' > /tmp/fixchk/cfg/chezmoi/chezmoi.toml
     XDG_CONFIG_HOME=/tmp/fixchk/cfg XDG_CACHE_HOME=/tmp/fixchk/cc \
       chezmoi -D /tmp/fixchk/dest apply
     [ ! -e /tmp/fixchk/dest/os ]
     rm -rf /tmp/fixchk
     ```
     (Apply may fail earlier on unrelated pre-existing targets, e.g.
     `bash/remote`; that is fine — assert only that no `os/` was created.)

3. Update the task 09 file
   (`.agents.local/work/2026-12-11_dotfiles-modernization/tasks/done/09-os-prefixed-targets.md`):
   - In the Implement-stage COMMENTS, add a note that the reviewer found the
     two non-hidden per-OS files (iTerm2 plist, Windows Terminal
     settings.json) were still chezmoi targets at the new paths in the
     fresh-state scenario (chezmoi does not treat `os/` specially; the
     other three are skipped only by the dot-component rule), and that
     `.chezmoiignore` (pattern `os`) was added to fix it; state that the
     "substance-identical diff" claim holds only against this machine's
     state db.
   - The acceptance checkboxes may stay checked once step 2 passes, but the
     COMMENTS must present the fresh-state check as the effective
     criterion for criteria 3/4.

4. Commit discipline: one new commit on `chezmoi` adding `.chezmoiignore`
   (task-file COMMENTS update may ride in the same or a bookkeeping
   commit), message stating the why (fresh `chezmoi apply` would otherwise
   create `$HOME/os/…` copies of the two per-OS files); no
   `Co-authored-by: Shelley` trailer.

### Downstream note for task 11

After the fix, task 11's user-facing `chezmoi diff` / `apply -n` review must
contain NO `os/` entries (no 3,293-line plist hunk, no Windows Terminal
settings hunk). If task 11's diff still shows them, the fix did not land.

## Issue 2 (MINOR): task-file acceptance claims describe the stale state, not the fresh state

Covered by remediation step 3 above. Criteria 3/4 as written ("chezmoi list
shows none of these files as managed targets", "chezmoi diff unchanged, no
new targets") are only true against this machine's pre-existing state db.
The COMMENTS already hint at it ("pending new-file entries … at the fixed
point") but read as if the pending entries are expected/harmless — they are
the bug. One sentence of correction is sufficient once Issue 1 is fixed.

## Observation (NOT a gate issue, not a fix here)

Commit 197a04b (`Update AGENTS.md test command to chezmoi-converted
template names`) sits between 85402d6 and the bookkeeping commits and
touches `AGENTS.md` + two `agents/skills/*.md` files. It was not among the
commits flagged for this review, does not touch `os/` or any of the five
files, and its content is consistent with tasks 07/08 naming. Flagged for
the orchestrator's awareness only.

## Items verified OK (no action)

- 85402d6 is exactly 5 renames, 100% similarity, 0 insertions/0 deletions;
  all five files byte-identical to `git show 85402d6^:<oldpath>` (all five
  spot-checked, including both "deviation" files).
- Old paths gone: `os/mac`, `os/ubuntu`, `iterm2`, `windows-terminal`,
  `templates` all absent; `os/` contains exactly the darwin/linux/windows
  subtrees.
- `chezmoi source-path` reports the two non-hidden files as "not managed"
  on this machine only because of the stale state db — see Issue 1; the
  fresh-state `chezmoi list`/`apply` evidence is the correct criterion.
- `bash -n dot_bashrc.tmpl` and `zsh -n executable_dot_zshrc.tmpl` pass.
- Bookkeeping commits 9b88802 and 48ea0d7 touched only `.agents.local` task
  files.
- No `Co-authored-by: Shelley` trailer on 85402d6, 9b88802, or 48ea0d7.
