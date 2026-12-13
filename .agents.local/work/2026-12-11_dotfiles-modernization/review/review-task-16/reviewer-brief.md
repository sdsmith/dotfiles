# Reviewer brief — task 16

## Thesis

Make the repo's git and chezmoi ignore/attribute surface honest for the
post-migration layout: `.gitignore` holds only repo-local rules, `dot_gitignore`
(chezmoi target → `~/.gitignore` global via `core.excludesfile`) holds only
generic rules, `agents/`/`.agents.local/`/root `*.local.md` are git-tracked
repo tooling that can NEVER become chezmoi targets applied to `$HOME`, line
endings are explicit (LF default, CRLF for Windows/WSL helpers), and the
README documents only the chezmoi onboarding path.

## Invariants a fresh reviewer cannot re-derive from code

- **chezmoi ignore patterns are Go regexps, not gitignore globs.** The
  `.chezmoiignore` entry `^.*\.local\.md$` is deliberately root-level-only
  (a leading `.` would also match `agents/CONTEXT.local.md` — harmless but
  imprecise); `*.local.md` as written in the task brief would not parse.
- **The blanket `.agents.local/` / `*.local.md` rules in `dot_gitignore` are
  deliberate** (option b), reconciled with the tracked exceptions by the git
  rule that ignore rules never affect tracked files. The alternative
  (`!`-exceptions) was rejected because it enumerates tracked paths and rots
  when new tracked subtrees appear. Consequence: `git add -f` for NEW files
  under those paths. Decision recorded in the task's COMMENTS, not an ADR.
- **Generic-vs-repo split rule** (documented in comments at the top of both
  ignore files): a rule belongs in `dot_gitignore` iff it would make sense in
  an unrelated repo. So `*.swp`/`*.elc`/`*~`/`*.pyc`/`.DS_Store`/Emacs
  lockfile forms are GLOBAL; `/utils/in_hg`, `/utils/benchmark`, the
  `/\.vnc/` block are REPO-local.
- **`dot_gitignore` must stay generic** — it is applied to every repo on the
  machine via `core.excludesfile` in `dot_gitconfig`. No repo-specific paths
  may ever enter it.
- **`wsl/*.ps1` blobs are LF in history**; `eol=crlf` only sets the
  checked-out form (CRLF). History was deliberately NOT rewritten — if a
  reviewer sees LF blobs with `eol: crlf`, that is the intended state.
- **Fixed point for this task: a107800** (before task 16 work).
- Verification ran in fresh isolated chezmoi states (`env
  HOME=XDG_CONFIG_HOME=XDG_CACHE_HOME=/tmp/cmoXX chezmoi --source <repo>
  ...`); `chezmoi diff` there shows every target as a new-file add into the
  empty isolated `$HOME` — exit 0 is the pass criterion, not an empty diff.
- Machine-state `chezmoi diff` on this box shows the pre-existing
  `.bash_profile` drift family (task 11's residual); this task must leave it
  UNCHANGED, not fix it.

## Facts already verified

- Test command + result: `bash -n dot_bashrc.tmpl` pass; `zsh -n
  executable_dot_zshrc.tmpl` pass; machine `chezmoi diff` exit 0 (drift
  family unchanged); fresh-isolated `chezmoi init` + `list` (77 targets —
  exactly the 49 `agents/` + root `*.local.md` entries removed from the
  fixed-point list, no other delta) + `diff` exit 0.
- `git check-attr text eol wsl/workspace_mount_wsl.ps1` → `text: set, eol:
  crlf`; `git check-ignore utils/in_hg` → ignored by `.gitignore`;
  `agents/foo` → not git-ignored, not in `chezmoi list`; a scratch-repo
  test confirms `dot_gitignore`'s rules ignore `notes.local.md`/
  `.agents.local/x`/`foo.swp` globally (and correctly not `utils/in_hg` or
  `agents/foo`).
- `git status` clean apart from the intended files + pre-existing untracked
  agent-tooling noise; `git ls-files` 117 → 118 (`.gitattributes` only).
- Deviations the reviewer needs: (1) `^.*\.local\.md$` regexp vs the brief's
  literal glob; (2) ps1 blobs stay LF in history (no history rewrite per
  brief); (3) task 11 is not yet under `tasks/done/` (HITL bookkeeping lag —
  the apply did happen) so the `Blocked by` link still points at
  `./11-neutralize-and-apply.md`.
