# Handoff: chezmoi source-dir resolution broken after user's `chezmoi init`

Created by orchestrator, 2026-12-15 (UTC). This is a live investigation handoff:
continue the diagnosis, fix the machine, correct the onboarding docs, commit.

## Environment facts (all verified)
- chezmoi v2.75.0 CUSTOM build (`~/.local/bin/chezmoi`, commit 2db10fbbe519c47a6dededc29389ab90549dc44f).
  - Template namespace `.chezmoi.*`; only `.tmpl` files template.
  - Hook keys that actually execute: `hooks.apply` / `hooks.update` (NOT postApply/postUpdate).
  - No OS-prefixed targets; `run_` basename prefix = run-script.
- Repo = `/home/agent/.dotfiles` = $HOME = intended sourceDir. Branch is now `main`
  (task 17 renamed it; no upstream, no `origin/main` — push creds unavailable, parked).
- Task 11 (HITL `chezmoi apply` on this machine) is still PENDING. $HOME has old
  regular files (.bashrc/.bash_profile/.gitconfig) and dangling symlinks to old repo
  names. NEVER run `chezmoi apply` against $HOME in this investigation.
- AGENTS.md suite must stay green: `bash -n dot_bashrc.tmpl`, `zsh -n
  executable_dot_zshrc.tmpl`, `chezmoi diff` (with a working source dir).

## Timeline
1. Task 07: machine config `~/.config/chezmoi/chezmoi.toml` hand-written with
   `sourceDir = "/home/agent/.dotfiles"` (v2.75.0 did not persist source path from
   `chezmoi init`). Machine chezmoi worked: 77 targets, `chezmoi status` showed
   M/A drift (init done, apply not).
2. Task 13: added `.chezmoi.toml.tmpl` (repo template) + root reference `chezmoi.toml`
   (ignored). Claimed flow: `chezmoi init` renders the template into the XDG config.
   (Isolated verifications used hand-written XDG configs — they never tested the
   bare `chezmoi init` flow.)
3. User ran `chezmoi init` in the repo root. Result:
   - XDG config REPLACED with the rendered template (hooks, NO sourceDir) →
     user's `chezmoi diff` failed: `stat /home/agent/.local/share/chezmoi: no such
     file or directory` (source dir fell back to the default).
   - Side effect: `~/.local/share/chezmoi` now EXISTS as a clean git working tree
     (created ~2026-12-14 20:31, presumably by that init). Inspect its contents.

## What I already did (uncommitted, in the working tree)
- Added `sourceDir = "{{ .chezmoi.homeDir }}/.dotfiles"` to BOTH
  `.chezmoi.toml.tmpl` and the root reference `chezmoi.toml`. UNCOMMITTED.
  Verify whether that line even helps (see open question #1) and keep/fix/drop it.
- Appended `sourceDir = "/home/agent/.dotfiles"` to the live machine config.
  (Machine config is outside the repo; fine to edit, not committable.)

## The open problem (start here)
Even WITH `sourceDir` in the XDG config, `chezmoi list` returns 0 targets and
`chezmoi doctor` reports source-dir = `~/.local/share/chezmoi`. So this build is
NOT reading `sourceDir` from the config — or something else overrides it.
`chezmoi -S /home/agent/.dotfiles list` → 77 targets (works).
`CHEZMOISOURCEDIR` env var → ignored (0 targets).

Key leads / hypotheses (test in order):
1. **State DB override**: `~/.cache/chezmoi/` (XDG_CACHE_HOME) likely gained state
   during the user's `chezmoi init` (and/or the creation of `~/.local/share/chezmoi`).
   Standard chezmoi persists the source dir in the state DB and PREFERs it over
   config. Test: `env XDG_CACHE_HOME=/tmp/freshcache chezmoi list` with the CURRENT
   machine config — if it suddenly shows 77, the state DB is the culprit.
   Inspect `~/.cache/chezmoi/` (sqlite state.db — `chezmoi state` if available).
   Check git/contents of `~/.local/share/chezmoi` (empty repo? cloned master? how was
   it made? what does `chezmoi init` do with no args in this build — run
   `chezmoi init --help` and probe in a sandbox home).
2. **Config key semantics**: maybe this build's config key is different, or the
   config must be at a different path, or `sourceDir` is only read at `init` time.
   But note: in the task-07 era the SAME config shape (sourceDir only, no state
   DB) worked — so config DID work before the user's init. The state-DB lead is
   the prime suspect.
3. Minimal isolated tests I ran (fresh home, fresh XDG dirs, config in
   `XDG_CONFIG_HOME/chezmoi.toml`): `sourceDir` alone → 0; `sourceDir`+hooks → 0;
   empty config → 0. I.e. fresh config alone never worked in isolated tests.
   Reconcile: did the task-07-era "working" machine actually rely on the state
   DB created by the ORIGINAL `chezmoi init` of that era (which was run and
   persisted sourceDir=/home/agent/.dotfiles), with the hand-written config being
   just belt-and-braces? That would make everything consistent. Verify by testing:
   fresh home + `chezmoi -S /tmp/livedot init` (livedot = copy of the working
   tree) then `chezmoi list` WITHOUT -S, and compare state DB contents before/after.

## Goals (in order)
1. Establish how this build resolves the source dir (flag > state DB > config? what
   does `chezmoi init` with no args do?), with evidence.
2. Leave the LIVE machine in a working state WITHOUT applying: `chezmoi list`/
   `chezmoi diff` (no -S) show the 77 targets from `/home/agent/.dotfiles`, hooks
   wired in the config, and the user can review `chezmoi diff` for task 11.
   (May require fixing the config, clearing/pointing the state DB, or removing
   the stray `~/.local/share/chezmoi` git repo — but only after understanding why
   it exists; don't delete evidence before recording it. `~/.local/share/chezmoi`
   may need removal or repointing — decide based on findings, document either way.)
3. Fix the ONBOARDING story for a fresh machine (PRD user story 2), given the real
   resolution mechanics. This may change: `.chezmoi.toml.tmpl` (my uncommitted
   sourceDir line — keep/drop), the README onboarding section (task 16 wrote
   "clone → init → apply"), task 13/16/17 COMMENTS and parked follow-ups, and the
   provisioner-facing note. The README is the user-facing contract — get it right.
   Likely-correct flow candidates: `chezmoi init github:sdsmith/dotfiles main`
   (or the repo URL + branch) which clones into the DEFAULT source dir
   `~/.local/share/chezmoi` — that may actually be the INTENDED design (default
   source dir, not repo-at-home); in that case the whole "repo IS the sourceDir"
   layout changes and that is a MAJOR finding to report, not decide.
4. Commit repo-side fixes with clear messages (no `Co-authored-by: Shelley`).
   Update bookkeeping: task 13 COMMENTS, task 16 COMMENTS (README accuracy), task 17
   follow-ups, and a follow-up file if anything needs user input (e.g. whether the
   fresh-machine layout should be `~/.local/share/chezmoi` clone vs `~/.dotfiles`).
5. Report back: the resolution mechanics (one paragraph), what you changed,
   machine state after (must be: list/diff work without -S, no apply run),
   commits, follow-ups, and any MAJOR deviation needing orchestrator/user gate.

## Constraints
- NEVER `chezmoi apply`/`update` against $HOME (task 11, pending).
- No git push (no credentials). No system package changes.
- Isolate tests: `env HOME=/tmp/<x> XDG_CONFIG_HOME=/tmp/<x> XDG_CACHE_HOME=/tmp/<x>`.
- Scratch source copies: `cp -a /home/agent/.dotfiles /tmp/<x>` (or clone).
- AGENTS.md suite green before you finish (run `chezmoi diff` with -S or once the
  machine config is fixed).

## Investigation outcome (2026-12-15)

### Resolution mechanics (goal 1) — verified in isolated envs
- Precedence: `-S/--source` flag > config `sourceDir` > default
  `~/.local/share/chezmoi`. There is NO state-DB source-dir override in this
  build and `CHEZMOISOURCEDIR` env var is inert (state DB here holds only
  entry/content state; `chezmoi state data` confirms).
- The handoff's isolated tests that saw 0 targets used the wrong config path:
  `XDG_CONFIG_HOME/chezmoi.toml` instead of `XDG_CONFIG_HOME/chezmoi/chezmoi.toml`
  (doctor: `~/cfg/chezmoi/chezmoi.toml: not found`). With the correct path, a
  config with only `sourceDir` yields the full target list.
- **Root cause of the live failure**: TOML section scoping. The live machine
  config had `sourceDir = ...` appended AFTER the `[hooks.update.post]`
  section, so it was parsed as `hooks.update.post.sourceDir` (an ignored
  unknown field) — the top-level `sourceDir` was absent, and chezmoi fell
  back to the default `~/.local/share/chezmoi`. Reproduced exactly in
  isolation (misplaced key → 0 targets; key moved above the first section →
  targets appear).
- `chezmoi init` (no repo arg, no existing source dir): (1) `git init`s a NEW
  empty repo at the default source dir `~/.local/share/chezmoi`, (2) renders
  `.chezmoi.toml.tmpl` found in the CWD into `~/.config/chezmoi/chezmoi.toml`.
  It does NOT adopt the CWD as the source dir. This explains the stray
  empty git repo (evidence: `evidence-stray-local-share-chezmoi.txt`).
  `chezmoi -S <dir> init` uses `<dir>` as the source dir (no git clone,
  repo kept as-is) and renders the template with `.chezmoi.sourceDir` set
  to `<dir>`.

### Fixes applied (goals 2–4)
- Live config `~/.config/chezmoi/chezmoi.toml`: `sourceDir =
  "/home/agent/.dotfiles"` moved to top of file (above `[hooks]`). Result:
  `chezmoi list` (no -S) → 77 targets; `chezmoi diff` exit 0; `chezmoi doctor`
  source-dir = `~/.dotfiles`. No apply/update run.
- `.chezmoi.toml.tmpl`: `sourceDir = "{{ .chezmoi.sourceDir }}"` at top of
  file (was `{{ .chezmoi.homeDir }}/.dotfiles`, and the uncommitted draft
  sat after the hooks section, which would have reproduced the same TOML
  bug). Comment block documents the TOML gotcha and why onboarding needs
  `-S`. Root reference `chezmoi.toml` kept in sync.
- README onboarding: `chezmoi init` → `chezmoi -S ~/.dotfiles init`, with a
  note explaining why bare init is wrong in this build.
- Bookkeeping: tasks 13/16/17 COMMENTS corrections, task 18 scope note,
  follow-up `stray-chezmoi-source-dir-cleanup.md` (removal of the stray
  `~/.local/share/chezmoi` + empty `chezmoistate.boltdb` is parked for
  user OK), evidence file for the stray repo.
- AGENTS.md suite green: `bash -n dot_bashrc.tmpl`, `zsh -n
  executable_dot_zshrc.tmpl`, `chezmoi diff` (no -S) all pass.

### Machine state after (goal 2)
`chezmoi list`/`diff`/`status` (no -S) operate on `/home/agent/.dotfiles`
(77 targets, pre-existing drift M/A, unchanged). Hooks wired in config.
`chezmoi apply`/`update` NOT run. Stray `~/.local/share/chezmoi` still
present (removal guarded; documented in follow-up).

### Open for user/orchestrator (goal 5)
- **No MAJOR deviation from the intended design**: the repo-at-`~/.dotfiles`
  layout (repo IS the sourceDir) stands; the fresh-machine flow is
  `git clone <repo> ~/.dotfiles && cd ~/.dotfiles && chezmoi -S ~/.dotfiles
  init && chezmoi apply`. The default-source-dir clone alternative
  (`chezmoi init <repo-url>` into `~/.local/share/chezmoi`) was NOT adopted;
  flagging it here in case the user prefers it — that would change the
  template's sourceDir pin, the README, and the hooks' cwd assumptions
  (hooks run from destDir with `scripts/` as a chezmoi target, which also
  holds for the default-dir clone, so it would mostly be docs + template).
- Follow-up: remove stray `~/.local/share/chezmoi` + empty state DB
  (`chezmoi state reset` + `rm -rf`, both confirmed empty).
- Task 11 (HITL apply) still pending; `chezmoi diff` is now viewable
  without `-S`.
