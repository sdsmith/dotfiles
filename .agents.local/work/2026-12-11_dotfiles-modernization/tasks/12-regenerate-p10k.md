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

- [ ] `p10k configure` run interactively; regenerated file committed as `dot_zsh/.p10k.zsh`
- [ ] `chezmoi diff` shows no drift in the p10k file on this machine
- [ ] zsh prompt loads without errors

## Blocked by

- [11-neutralize-and-apply](./11-neutralize-and-apply.md)
