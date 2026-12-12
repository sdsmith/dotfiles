# 13: scripts/post-update.sh + OS dispatch + chezmoi hook wiring

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

3 (Install pipeline + repo hygiene)

## What to build

The single install-time entry point replacing all four deleted install
scripts. Create `scripts/post-update.sh` (with `scripts/os/darwin.sh` and
`scripts/os/linux.sh` dispatch on `uname -s`) that is the orchestrator for
install-time work: os/omz cloning steps come from tasks 14/15. This task
establishes the skeleton and wiring:

- `set -euo pipefail` in every script; a failed download aborts loudly
  instead of sailing on to unpack a missing file
- Every step guarded with `[ -d ]` / `command -v` checks so re-runs are no-ops
  (idempotent)
- Scripts take an override for the home/install root (no hardcoded `~`) so
  they can run against a temp dir for testing
- `chezmoi.toml` wires `postUpdate` and `postApply` to `scripts/post-update.sh`
  (repo-internal `chezmoi.toml`; it supersedes the machine-local config at
  `~/.config/chezmoi/chezmoi.toml` that task 07's environment workaround wrote)
- `scripts/os/*.sh` also installs the OS-specific trees from `os/<os>/`
  (relocated in task 09): `os/darwin/*` → `~/*` on macOS, `os/linux/*` → `~/*`
  on Linux, `os/windows/*` → `%LOCALAPPDATA%/*` on native Windows (WSL
  unaffected). Copy is create-if-absent (never clobber a user-modified file),
  creating parent dirs as needed. This is the only OS-gating mechanism —
  chezmoi applies every managed target on every OS, so OS-specific whole
  files must be installed here, not via chezmoi targets
- `shellcheck` clean on all `scripts/`
- **`scripts/local-bin/run_remote` install**: `run_remote` is *not* a chezmoi target — its
  basename starts with `run_`, which this chezmoi build (v2.75.0) treats as the
  `run`-script prefix, so a source named `create_local/bin/run_remote` would be
  *executed* as a script and never written (phantom target `create_local/bin/remote`
  appeared in `chezmoi list`). It is instead a plain tracked file at
  `scripts/local-bin/run_remote` (ignored via `.chezmoiignore` entry `scripts/local-bin`),
  installed by the OS hooks (same create-if-absent, hook-gated pattern as `os/`):
  `scripts/os/linux.sh` (and `darwin.sh`) must copy `scripts/local-bin/run_remote` →
  `$HOME/.local/bin/run_remote`, creating `~/.local/bin` as needed, set the exec
  bit, and NOT clobber an existing `~/.local/bin/run_remote` (never overwrite a
  user-modified file). Idempotent on re-run.

## Acceptance criteria

- [ ] `scripts/post-update.sh` + `scripts/os/{darwin,linux,windows}.sh` exist, shellcheck-clean, `set -euo pipefail`
- [ ] OS-specific tree install: with a temp home override, only the matching `os/<os>/` subtree is copied (create-if-absent; second run of a populated home changes nothing)
- [ ] Script is idempotent: a second run makes no changes
- [ ] Running with a temp home override exercises the guards (no hardcoded `~`)
- [ ] `chezmoi update` / `chezmoi apply` triggers the hook per `chezmoi.toml`
- [ ] Separate commit

## Blocked by

- [11-neutralize-and-apply](./11-neutralize-and-apply.md)
