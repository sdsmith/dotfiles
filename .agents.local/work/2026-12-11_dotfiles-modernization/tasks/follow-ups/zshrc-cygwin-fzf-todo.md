# Cygwin fzf TODO in .zshrc

## Parent

Noted during 02-delete-dead-install-scripts (2026-12-11).

## Type

FOLLOW-UP — needs user review; nothing executes it until the user converts it.

## What to build

`.zshrc` (around line 503) carries a TODO about fzf under Cygwin that was
previously satisfied by `zsh_install.sh` steps. Task 02 re-pointed the TODO
from the deleted script to the chezmoi install pipeline, but no task in the
queue owns actually handling fzf setup on Windows/Cygwin machines. Decide
whether the post-update pipeline (task 13 area) handles it or the TODO stays
documented as a known limitation.

## Acceptance criteria

- [ ] Reviewed by the user and converted into a real task (or rejected) — this file is a parking place, not a plan
