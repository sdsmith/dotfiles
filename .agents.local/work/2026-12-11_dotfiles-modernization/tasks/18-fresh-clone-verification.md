# 18: Fresh-clone end-to-end verification

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

4 (Verification)

## What to build

The regression test covering all phases. In a clean environment
(`HOME=$(mktemp -d)`-style with `chezmoi init --dest`), clone `main` and run
the full onboarding sequence: `chezmoi init`, `chezmoi apply`, and the
post-update hook. Assert the expected end state:

- All expected targets exist and are correct (symlink targets, executable
  bits, `~/.local/bin` utilities present and executable)
- `git config --global` includes resolve (absolute paths from the template)
- An interactive zsh starts without error in the fresh home
- On this machine: `chezmoi diff` empty, `chezmoi apply -n` no-ops,
  `chezmoi list` matches the expected target count
- The machine-files mechanism (`.dotfiles.machine/` shadowing shared dotfiles)
  coexists with chezmoi-managed files without conflicts
- Document any deviations found in the task file

This is the final gate: on success, `main` is the only supported install path.

## Acceptance criteria

- [ ] Fresh-clone sequence completes unattended in a clean home
- [ ] All assertions above pass; results recorded in this task's Comments
- [ ] `chezmoi list` count matches expectation on both fresh and this machine
- [ ] No machine-files conflicts; deviations documented

## Blocked by

- [17-rename-branch-to-main](./17-rename-branch-to-main.md)
- [12-regenerate-p10k](./12-regenerate-p10k.md)

## COMMENTS

- [2026-12-15] Scope note (source-dir investigation): the fresh-clone
  onboarding sequence in "What to build" must use `chezmoi -S <clone> init`
  (clone to `~/.dotfiles`), NOT bare `chezmoi init` — a bare init in this
  build creates a NEW empty git repo at `~/.local/share/chezmoi` and renders
  the config from the CWD, so bare `chezmoi init` + `chezmoi apply` would
  apply an empty source dir. The repo's `.chezmoi.toml.tmpl` pins
  `sourceDir = "{{ .chezmoi.sourceDir }}"` (top of file), so the -S form
  renders correctly. See handoff-source-dir.md.
