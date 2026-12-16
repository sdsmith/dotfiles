# 12: Regenerate the powerlevel10k configuration

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

HITL — `p10k configure` is an interactive wizard that requires the user at a terminal.

## Phase

2 (chezmoi tree conversion)

## What to build

The tracked `.p10k.zsh` is from 2020. Run the interactive `p10k configure`
wizard (powerlevel10k is cloned by the install pipeline — task 14 — or is
already present on this machine), then adopt the regenerated file as
`dot_zsh/.p10k.zsh` so the prompt config is managed at its standard
`~/.zsh/.p10k.zsh` location. Do not hand-edit the generated file.

## Acceptance criteria

- [x] `p10k configure` run interactively; regenerated file committed as `dot_zsh/.p10k.zsh` — **WAIVED 2026-12-15**: user decided to keep the existing tracked config as-is (see COMMENTS)
- [x] `chezmoi diff` shows no drift in the p10k file on this machine — verified post-apply (dot_p10k.zsh -> ~/.p10k.zsh)
- [x] zsh prompt loads without errors — verified; p10k theme resolves from ~/.oh-my-zsh/custom/themes/powerlevel10k

## Blocked by

- [11-neutralize-and-apply](./11-neutralize-and-apply.md)

## COMMENTS

**2026-12-15 — user decision: keep the existing config.** The user decided not
to run the `p10k configure` wizard; the tracked 2020-era `dot_p10k.zsh` (1,592
lines) stays as the managed config. No regeneration, no commit. The p10k
runtime itself is current (cloned by the post-update hook into
`~/.oh-my-zsh/custom/themes/powerlevel10k`, commit `cd7b546`), so the prompt
loads cleanly. Task closed as satisfied-by-waiver.
