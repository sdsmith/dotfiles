# dot_bash_profile still references legacy .workdotfiles / .dotfiles.machine paths

## Parent

Noted during 08-go-templates (2026-12-11).

## Type

FOLLOW-UP — needs user review; nothing executes it until the user converts it.

## What to build

`dot_bash_profile` still references the historical `.workdotfiles` / `.dotfiles.machine`
bootstrap paths (the old machine-files mechanism). This was out of scope for task 08
(which only touched the four machine-specific templates). Decide whether the
post-chezmoi machine-files override mechanism (CONTEXT.local.md "Machine files")
should keep, replace, or drop these references. Candidate for a Phase 3 task or the
task-16 repo-hygiene pass.

## Acceptance criteria

- [ ] Reviewed by the user and converted into a real task (or rejected) — this file is a parking place, not a plan
