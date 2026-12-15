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

- [x] `scripts/post-update.sh` + `scripts/os/{darwin,linux,windows}.sh` exist, shellcheck-clean, `set -euo pipefail`
- [x] OS-specific tree install: with a temp home override, only the matching `os/<os>/` subtree is copied (create-if-absent; second run of a populated home changes nothing)
- [x] Script is idempotent: a second run makes no changes
- [x] Running with a temp home override exercises the guards (no hardcoded `~`)
- [x] `chezmoi update` / `chezmoi apply` triggers the hook per `chezmoi.toml`
- [x] Separate commit

## Blocked by

- [11-neutralize-and-apply](./11-neutralize-and-apply.md)

## COMMENTS

### Implement (fixed point `ba8856e1fb1a5e8124473d44250d108de289b002`, commit `db0721b`)

What was done, end to end:

- `scripts/post-update.sh`: install-time entry point. Dispatches on `uname -s`
  (Darwin→darwin, Linux→linux, MINGW*/MSYS*/CYGWIN*→windows) to
  `scripts/os/<os>.sh`. Install-root override `$1 > $DOTFILES_HOME > $HOME`.
- `scripts/os/{darwin,linux,windows}.sh` + shared `scripts/os/lib.sh`
  (`install_os_tree`, `install_executable`): copy the `os/<os>/` tree into the
  install root (create-if-absent, parent dirs created, never clobber a
  user-modified file) and install `scripts/local-bin/run_remote` →
  `<root>/.local/bin/run_remote` with the exec bit (linux+darwin only). Left
  placeholder comments for task 14 (oh-my-zsh/plugins) and task 15
  (fonts/utils/packages) steps. Every script: `set -euo pipefail`, idempotent.
- Hook wiring (see DEVIATIONS for the two build-specific findings that shaped
  this): `.chezmoi.toml.tmpl` is the source of the ACTIVE config, generated
  into `~/.config/chezmoi/chezmoi.toml` by `chezmoi init` (fresh machine) — it
  supersedes task 07's machine-local config. The root `chezmoi.toml` is a
  reference copy, added to `.chezmoiignore` (a root sourceDir `chezmoi.toml` is
  not the active config in this build). `.shellcheckrc` sets
  `source-path=scripts/os` so shellcheck follows the sourced `lib.sh` from the
  repo root.

Assumptions made:

- The hook entry point `scripts/post-update.sh` is found because the hook runs
  with cwd=destDir and `scripts/` is a chezmoi target (applied to
  `$HOME/scripts/`). Verified: hook runs with `cwd=destDir`,
  `$CHEZMOI_SOURCE_DIR` set, `BASH_SOURCE=scripts/post-update.sh`.
- `run_remote` is installed on darwin+linux only (windows.sh does not install
  it — it's a bash/ssh helper; the task lists linux+darwin explicitly).

DEVIATIONS:

- **MAJOR — hook event keys differ from the task/PRD.** The task and PRD say to
  wire `postUpdate`/`postApply`. This chezmoi build (v2.75.0) does NOT execute
  `hooks.postApply`/`hooks.postUpdate` — those keys parse without error but
  never run (verified empirically: no side effect, no verbose output, no error,
  across apply AND update with a real pull). The keys that DO execute are
  `hooks.apply` (fires after `chezmoi apply`) and `hooks.update` (fires after
  `chezmoi update`). So `chezmoi.toml`/`.chezmoi.toml.tmpl` use
  `[hooks.apply.post]` and `[hooks.update.post]`. This changes the config
  artifact from what the PRD literally specifies; task 16 (README) and task 18
  (fresh-clone verification) depend on this, so it needs orchestrator sign-off.
- **MAJOR — the repo-internal `chezmoi.toml` is not the active config.** A
  `chezmoi.toml` at the sourceDir root is not loaded by this build (`chezmoi
  doctor` flags it "suspicious-entries"; it would also be wrongly installed as
  `~/chezmoi.toml`). Fix: `.chezmoi.toml.tmpl` is the source of the active
  config — `chezmoi init` (fresh machine, PRD user story 2) reads it and writes
  `~/.config/chezmoi/chezmoi.toml`, which supersedes task 07's machine-local
  config. The root `chezmoi.toml` is kept as a human-readable reference copy and
  ignored. On an already-migrated machine (this one, with a task-07 machine-
  local config) the hooks are dormant until `chezmoi init` regenerates the
  config from the template; task 16 should document this bootstrap step. The
  task authorizes "repo-internal chezmoi.toml ... supersedes the machine-local
  one" — this achieves that intent via the template, the only mechanism this
  build supports. Flagged because it changes how the active config is created
  vs. a single in-repo `chezmoi.toml`.
- Minor: the hook uses `command = "bash"` `args = ["scripts/post-update.sh"]`
  rather than a `script =` key, so it does not depend on the exec bit and
  resolves relative to sourceDir from any cwd.

FOLLOW-UPS:

- Task 16 (repo hygiene/README) must document the fresh-machine bootstrap
  (`chezmoi init && chezmoi apply`) and that on an already-migrated machine the
  hooks activate by regenerating the config from `.chezmoi.toml.tmpl`.
- Task 14/15 plug their steps into `scripts/os/*.sh` (placeholders left in
  place); keep them idempotent.
- Optional: `chezmoi doctor` still reports the root `chezmoi.toml` as a
  suspicious entry even though it is ignored (no longer a target). Cosmetic; a
  future task could delete the reference copy in favor of keeping only the
  template if the warning is unwanted.

Test command + result:

- AGENTS.md suite: `bash -n dot_bashrc.tmpl` (OK), `zsh -n
  executable_dot_zshrc.tmpl` (OK), `chezmoi diff` (exit 0; adds zero new
  targets vs. fixed point — only pre-existing untracked doc files differ).
- `shellcheck scripts/` (shellcheck 0.10.0, installed to `~/.local/bin`): clean.
- Hook wiring verified in an isolated env (`HOME`/`XDG_*` scratch, fresh
  clone): (a) `chezmoi init --apply` fires the apply hook → only the
  `os/linux/` subtree copied; (b) `run_remote` lands at `<override>/.local/bin/
  run_remote` with the exec bit; (c) a second `chezmoi apply` makes no changes
  (idempotent); (d) `chezmoi update` (with a real pull) fires the update hook
  and reinstalls `run_remote` when removed. Standalone temp-home override also
  verified for all three OS scripts (only the matching `os/<os>/` subtree
  copied; `$1` and `$DOTFILES_HOME` overrides honored; user-modified files
  preserved on re-run).

### Implement gate signal

- STATUS: done-and-green (work committed; implementer context-maxed before emitting signal — orchestrator independently re-verified both MAJOR deviations)
- Fixed point: ba8856e; Commit: db0721b
- Verification: AGENTS.md suite green; `shellcheck scripts/` clean (shellcheck 0.10.0); hook wiring verified in isolated env.
- MAJOR deviation #1 re-verified: `hooks.apply.post` fires on `chezmoi apply`; `postApply`/`postUpdate` do not fire (per-key scratch test). Config uses `apply.post`/`update.post`.
- MAJOR deviation #2 re-verified: root sourceDir `chezmoi.toml` is NOT the active config (`chezmoi doctor` → `suspicious-entries`); `.chezmoi.toml.tmpl` is regenerated into the XDG config by `chezmoi init`, which supersedes task 07's machine-local config. (Note: `chezmoi init -u none` is not a valid flag in this build.)
- Follow-ups: task 16 must document fresh-machine bootstrap (`chezmoi init && chezmoi apply`) and that hooks activate by regenerating the config from `.chezmoi.toml.tmpl`; tasks 14/15 plug steps into `scripts/os/*.sh`; optional cosmetic `chezmoi doctor` warning about the ignored root reference `chezmoi.toml`.

- [2026-12-12] User approved: (1) hook keys `hooks.apply`/`hooks.update` instead of `postApply`/`postUpdate` (build does not execute the latter); (2) active config generated from `.chezmoi.toml.tmpl` via `chezmoi init` into XDG config (superseding task 07's machine-local config), root `chezmoi.toml` kept as ignored reference. Task 16 must document the fresh-machine bootstrap.

- [2026-12-15] Investigation correction (source-dir resolution handoff): the
  "fresh machine" story verified in this task's isolated tests was incomplete.
  (1) This chezmoi build does NOT read `sourceDir` from the state DB or
  `CHEZMOISOURCEDIR` env var; resolution is flag (-S) > config `sourceDir` >
  default `~/.local/share/chezmoi`. (2) A bare `chezmoi init` (no repo arg, no
  existing source dir) creates a NEW empty git repo at the default source dir
  and renders `.chezmoi.toml.tmpl` from the CWD — it does NOT adopt the CWD as
  the source dir. The working onboarding command is `chezmoi -S <clone> init`.
  (3) The template's `sourceDir` key must sit ABOVE the first `[hooks...]`
  header — TOML nests later key=value lines under the last section, which is
  exactly the bug that broke the live machine config on 2026-12-14.
  Fixed in `.chezmoi.toml.tmpl` (now `sourceDir = "{{ .chezmoi.sourceDir }}"`,
  top-of-file) and README. See handoff-source-dir.md.
