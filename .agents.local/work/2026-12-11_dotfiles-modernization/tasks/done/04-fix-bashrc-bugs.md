# 04: Fix the verified .bashrc bugs

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

Fix two verified bugs in `.bashrc`:

1. A `local` keyword is used outside a function, printing `local: can only be
   used in a function` on every interactive bash startup — remove or move it
   so shell start is clean.
2. `tmk`, `tma`, and `p4o` are defined as aliases whose `$*` expands at
   alias-definition time, so they always run with no arguments. Convert them
   to shell functions (or equivalent) that forward their arguments, so session
   management works.

## Acceptance criteria

- [ ] `bash -n .bashrc` passes
- [ ] Starting an interactive bash prints no `local:` error
- [ ] `tmk <args>`, `tma <args>`, `p4o <args>` invoke the underlying commands with the arguments forwarded (verified by dry-run/echo or a safe invocation)
- [ ] Separate commit

## Blocked by

- None - can start immediately

## COMMENTS

- What was done: removed the top-level `local GDB_CACHE_PATH=...` in .bashrc
  (plain assignment; variable is only consumed inside .bashrc and the
  following `export` uses it quoted), and converted `tmk`, `tma`, and `p4o`
  from `$*`-bearing aliases to functions using `"$@"` so arguments forward
  at call time. Added a short comment explaining the alias pitfall.
- Assumptions made: none beyond the task's stated bug context. `tmk`/`tma`
  keep the same single-argument shape (`-t "$@"`) as the original aliases.
- DEVIATIONS:
  - Code review was performed inline (single-pass stewart-code-review
    checklist) because subagents could not be spawned in this repo's
    environment (same limitation prior runs hit).
  - The patch tool mangled `$*` literals in file text (corrupted remnants
    left behind); those were cleaned up with sed/python and the final
    file state was verified line-by-line before committing.
- FOLLOW-UPS:
  - `alias tmca='tmux -CC new-session -AD -s $*'` (.bashrc line 116) has the
    same `$*`-at-definition-time bug; out of scope for this task.
  - `function p4c` still uses `$*` (function context, so args do forward,
    but without per-argument word boundaries; harmless, could be `"$@"`).
  - The repo's .bashrc has no trailing newline (pre-existing; preserved).
- Test command + result: `bash -n .bashrc` + `zsh -n .zshrc` → green;
  `bash -ic 'echo DONE'` → no `local:` error; stub `tmux`/`p4` on PATH →
  `tmk work extra` / `tma "my session"` / `p4o a.go b.cc` all forwarded
  arguments correctly.
