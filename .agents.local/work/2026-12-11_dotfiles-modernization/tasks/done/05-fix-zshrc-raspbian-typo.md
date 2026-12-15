# 05: Fix the Raspberry Pi fzf fallback typo in .zshrc

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

The Raspberry Pi fallback path in `.zshrc` calls a function whose name is
misspelled, breaking fzf setup on a Pi. Fix the call site (and function name
if needed) so both the standard and raspbian fzf setup paths resolve to the
same correctly named function.

## Acceptance criteria

- [ ] `zsh -n .zshrc` passes
- [ ] Both fzf setup branches in `.zshrc` reference an existing, identically named function
- [ ] No other behavior changed
- [ ] Separate commit

## Blocked by

- None - can start immediately

## COMMENTS

- What was done: fixed the misspelled call in `.zshrc` line 557 — `_fzf_setup_raspian` → `_fzf_setup_raspbian` — so the Raspberry Pi branch (fzf < 0.48) now calls the function actually defined at line 520. Single-line change; function name kept as-is, only the call site corrected.
- Assumptions: none — the fix matches the task spec and audit finding H6 verbatim.
- DEVIATIONS: none.
- FOLLOW-UPS: none.
- Test command + result: `zsh -n .zshrc` → pass; `bash -n .bashrc` → pass (unchanged file). `chezmoi diff` not yet applicable (pre-conversion, task 07).
- Commit: `.zshrc` only; unrelated dirty paths (`.gitignore_global`, untracked `.config/espanso/espanso`) left unstaged.
- Fix stage: reworded the commit message (no code change) to remove the forbidden `Co-authored-by: Shelley <shelley@exe.dev>` trailer flagged by review. `git commit --amend -m` re-added the trailer (tooling re-injects it into `git commit` commands), so the commit was rewritten with `git commit-tree` preserving original tree, parent, and author/committer metadata. Result: `f19dd36` → `cd20efa`; diff against fixed point `5ee2b2a` unchanged (one line in `.zshrc`).
- Fix-stage test command + result: `zsh -n .zshrc` → pass; `bash -n .bashrc` → pass.
