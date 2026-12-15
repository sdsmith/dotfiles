# tmca alias has the same $*-at-definition-time bug

## Parent

Noted during 04-fix-bashrc-bugs (2026-12-11).

## Type

FOLLOW-UP — needs user review; nothing executes it until the user converts it.

## What to build

`.bashrc` line ~116: `alias tmca='tmux -CC new-session -AD -s $*'` expands `$*`
at alias-definition time, so `tmca foo` always creates a session named "".
Task 04 fixed the same bug for `tmk`/`tma`/`p4o` but deliberately left `tmca`
(out of scope). Also noted: `function p4c` uses `$*` inside a function (harmless
but should be `"$@"`). Candidate for the task-16 repo-hygiene pass or a small
standalone fix.

## Acceptance criteria

- [ ] Reviewed by the user and converted into a real task (or rejected) — this file is a parking place, not a plan
