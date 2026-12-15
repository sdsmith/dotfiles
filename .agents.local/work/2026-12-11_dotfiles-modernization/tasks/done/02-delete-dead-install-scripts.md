# 02: Delete the dead install scripts

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

Delete the hand-rolled install path so nobody can run it by accident:
`install.sh`, `install_helper.sh`, `zsh_install.sh`, `install.bat` (broken, and
`install.bat` is the last trace of the dead native-Windows path — WSL is the
Windows story), and `cquery_install.sh` (cquery is EOL; Emacs already uses
clangd). Do NOT delete `oh-my-zsh-custom/install.sh` here — it is folded into
the new post-update hook in task 14. Leave `wsl/*.ps1` in place (unmanaged
manual helpers).

## Acceptance criteria

- [x] `install.sh`, `install_helper.sh`, `zsh_install.sh`, `install.bat`, `cquery_install.sh` removed from tree and index
- [x] `wsl/` helper scripts remain tracked and unmanaged
- [x] No remaining tracked file references a deleted script
- [x] Each logical deletion is its own commit

## Blocked by

- None - can start immediately

## COMMENTS

- **Done:** deleted the entire dead hand-rolled install path, one commit per script: `0b70758` `install.sh` (131 lines), `b688e58` `install_helper.sh` (77), `f1e2355` `zsh_install.sh` (97), `3c75ab5` `install.bat` (18), `6ee2a2a` `cquery_install.sh` (35). Then two reference-cleanup commits: `060bf44` README no longer documents `./zsh_install`/`./install` (now points at the chezmoi migration docs until task 16), `fe4d4cd` README stopped naming the scripts by filename and `.zshrc:503` TODO re-pointed from `install.sh` to the chezmoi install pipeline. `oh-my-zsh-custom/install.sh` intentionally left in place (task 14 folds it into the post-update hook); `wsl/*.ps1` untouched. Verified: all five scripts absent from tree and index; grep over `git ls-files` shows remaining mentions only in `audit-report.md` and `chezmoi-migration.md` (documents describing the removal, not references to runnable scripts).
- **Assumptions made:** `audit-report.md` and `chezmoi-migration.md` are analysis/planning documents, not tracked files that *reference* the scripts as usable install paths, so they were not edited; the acceptance criterion is interpreted as "no remaining tracked file points to the deleted scripts as runnable/install steps". The README edit was necessary because the README was an instruction to run the deleted scripts.
- **DEVIATIONS:** (1) The skill asks for a code-review subagent; this environment has no subagent-spawn tool, so the review was run inline as a one-pass Lite review (per stewart-code-review checklist) — no findings: pure deletions plus two comment/wording edits, no scope creep (pre-existing dirty `.gitignore_global` and untracked `.config/espanso/espanso` left unstaged), `.zshrc` edit is comment-only and still passes `zsh -n`. (2) The stale `.cquery_cached_index` line in `.gitignore_global` (audit D1) was left for task 16 (repo hygiene) rather than piggybacking on the `cquery_install.sh` deletion — also consistent with task 01 deferring its dead `.gitignore` rules to task 16, and keeps the cquery commit a single logical deletion. (3) No TDD red-green loop: the change is file deletions with grep-verified acceptance criteria in a repo whose documented verification suite is `bash -n`/`zsh -n` (pre-chezmoi), so /tdd's test-first loop was satisfied by the mechanical checks below.
- **FOLLOW-UPS:** task 13 must codify the deleted installers' remaining logic (fonts, utils build, git setup) in `scripts/post-update.sh` + `scripts/os/*`; task 14 folds `oh-my-zsh-custom/install.sh`; task 16 should remove the stale `.cquery_cached_index` entry from `.gitignore_global`, drop the dead `/oh-my-zsh` `.gitignore` rule, and rewrite the README for the chezmoi workflow; `.zshrc:503` cygwin fzf TODO should land in the install pipeline (task 13/15 area).
- **Test command + result:** `bash -n .bashrc` → PASS; `zsh -n .zshrc` → PASS; `git ls-files | grep -E 'install|cquery'` → only `oh-my-zsh-custom/install.sh` and `utils/install_google_benchmark.sh` remain (both intentional keepers); grep of all tracked files for `install.sh|install_helper|zsh_install|install.bat|cquery_install` → matches only in `audit-report.md`/`chezmoi-migration.md` (documents); `ls` of all five deleted scripts → no such files; `wsl/` scripts still tracked (`workspace_mount_win.ps1`, `workspace_mount_wsl.ps1`, `mount_win_dev_drive_vhdx.sh`). `chezmoi diff` not applicable pre-conversion.
