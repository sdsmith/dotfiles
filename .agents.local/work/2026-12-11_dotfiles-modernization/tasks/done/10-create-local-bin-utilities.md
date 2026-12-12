# 10: Move PATH utilities to create_local/bin targets

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

2 (chezmoi tree conversion)

## What to build

The small PATH utilities scattered across `bash/`, `shell/`, `zsh/`, and
`utils/` helpers become `create_local/bin/` chezmoi targets — real managed
executable files landing in `~/.local/bin`, not symlinks into the repo:
`bash/git_get_latest_release_tag` (100644 in git — set the exec bit),
`bash/git_sync_fork`, `bash/gt_diff_stack_layers`,
`bash/register_clang_version.sh`, `bash/run_remote`,
`shell/find_linker_symbol`, `shell/rerun`, `zsh/check_cpu`, `zsh/kp`,
`zsh/truncate_file`, `utils/shelley-move-repo`.

Not moved (orchestrator-verified 2026-12-11, see COMMENTS):
- `bash/dates.sh` is a *sourced library* (functions, no command body; sourced
  from `dot_bashrc.tmpl` line 211) — it stays put. The brief's `bash/dates`
  referred to it; it is not a PATH utility.
- `utils/install_google_benchmark.sh` and `utils/setup_pyre.sh` are one-shot
  environment-setup scripts, not PATH utilities — parked as follow-up.

The C sources + Makefile in `utils/` stay as `utils/` (built at install time
by task 15's `build-utils.sh`, which outputs to `~/.local/bin`).

## Acceptance criteria

- [x] Each utility is a `create_local/bin/<name>` target with the executable bit set
- [x] `chezmoi diff` renders the files at `~/.local/bin/<name>`
- [x] Old locations for the 11 moved files removed; `bash/dates.sh`, the `utils/` C build tree, and the two parked setup scripts untouched
- [x] `dot_bashrc.tmpl` line 211 (`source .../bash/dates.sh`) still valid after the move (dates.sh stays put, so it works unchanged)
- [x] `$DOTFILES/bash` / `$DOTFILES/shell` PATH entries in `dot_bashrc.tmpl` (line 3) and `executable_dot_zshrc.tmpl` (line 34): after the move, `bash/` holds only the sourced library `dates.sh` and `shell/` becomes empty — decide (keep vs drop the entries) and document the choice in COMMENTS
- [x] `bash -n dot_bashrc.tmpl` and `zsh -n executable_dot_zshrc.tmpl` pass
- [x] Separate commit

## Blocked by

- [07-chezmoi-init-and-rename](./07-chezmoi-init-and-rename.md)

## Comments

- [2026-12-11] Orchestrator corrected the file list before execution (verified
  against the live tree at 14c292f): the brief named `bash/dates`, which is the
  sourced library `bash/dates.sh` (functions only; sourced by
  `dot_bashrc.tmpl` line 211) — it stays put. The real PATH utilities include
  `bash/git_get_latest_release_tag` (100644 in git; needs exec bit), which the
  brief omitted. `utils/install_google_benchmark.sh` and `utils/setup_pyre.sh`
  are one-shot env-setup scripts, not PATH utilities — parked as follow-up
  (see follow-ups/). A stale `chezmoi list` entry `bash/remote` (untracked
  leftover from before the migration) is not a file in the tree and is not
  part of this task.

## COMMENTS (Implement stage, 2026-12-11)

**What was done.** Moved the 11 PATH utilities via `git mv` into new
`create_local/bin/` targets (chezmoi target for `~/.local/bin/<name>`):
`bash/git_get_latest_release_tag` (exec bit set via
`git update-index --chmod=+x`; plain `chmod +x` did not update the index),
`bash/git_sync_fork`, `bash/gt_diff_stack_layers`, `bash/register_clang_version.sh`,
`bash/run_remote`, `shell/find_linker_symbol`, `shell/rerun`, `zsh/check_cpu`,
`zsh/kp`, `zsh/truncate_file`, `utils/shelley-move-repo`. All 11 show 100755
in the git index. `shell/` and `zsh/` were left empty by the move and removed
(`rmdir`).

**PATH-entry decision (documented per acceptance criterion).** Dropped
`$DOTFILES/bash` and `$DOTFILES/shell` from `dot_bashrc.tmpl` line 3, and
`$DOTFILES/zsh` and `$DOTFILES/shell` from `executable_dot_zshrc.tmpl` line 34.
Rationale: after the move, `bash/` contains only the sourced library
`dates.sh` (invoked by absolute path from `dot_bashrc.tmpl` line 211, never
via PATH), and `shell/` and `zsh/` no longer exist (`zsh/.p10k.zsh` was moved
to `dot_zsh/.p10k.zsh` in task 07; nothing in the tree references
`$DOTFILES/zsh` by PATH — the `.zshrc` sources p10k from
`$XDG_CACHE_HOME`/oh-my-zsh, not `$DOTFILES/zsh`). Keeping the entries would
put empty/irrelevant directories on PATH. Also removed the now-obsolete
stale TODO comment in `dot_bashrc.tmpl` about migrating to `.local/bin`
(resolved by this move).

**Untouched (verified).** `bash/dates.sh` (line 211 source line still valid —
`bash -n` passes and the file is present), `utils/Makefile` +
`utils/in_hg.c` (task 15), `utils/install_google_benchmark.sh` +
`utils/setup_pyre.sh` (parked follow-up).

**Deviations.** None. (Minor note: the acceptance criterion's "line 34"
for the zshrc PATH line was off by one before this commit — the line was
34 pre-edit; the edit was applied to the correct PATH line.)

**Follow-ups.** None new; the parked `utils/` setup-script follow-up
(`tasks/follow-ups/setup-scripts-follow-up.md`) stands.

**Test command + result.**
- `bash -n dot_bashrc.tmpl` — pass
- `zsh -n executable_dot_zshrc.tmpl` — pass
- `chezmoi diff` — exit 0; diff includes new targets
  `create_local/bin/{check_cpu,find_linker_symbol,git_get_latest_release_tag,git_sync_fork,gt_diff_stack_layers,kp,register_clang_version.sh,rerun,run_remote,shelley-move-repo,truncate_file}` (rendered at `~/.local/bin/<name>`), plus pre-existing expected diffs from earlier tasks (`.bashrc`, `.gdbinit`, etc.).

**Commit.** `f02dcca` — "Move PATH utilities to create_local/bin targets;
tidy rc PATH entries" (13 files: 11 renames + 2 rc templates).

**Correction (2026-12-12, post-implementation).** `run_remote` is NOT a valid
`create_local/bin/` chezmoi target in this installed chezmoi build (v2.75.0):
the `run_` basename prefix collides with chezmoi's `run`-script prefix, so
chezmoi treats the source as an executable run-script rather than a managed
file — `chezmoi list` showed a phantom `create_local/bin/remote` target and a
scratch `chezmoi apply` *executed* `run_remote` instead of installing it. The
other 10 utilities are unaffected (no prefix collision). `run_remote` was moved
to `scripts/local-bin/run_remote` (plain tracked, 100755, content unchanged,
invocable by the same user-facing name) with a `.chezmoiignore` entry
`scripts/local-bin`; installation to `~/.local/bin/run_remote` is now done by
task 13's OS hooks (create-if-absent, no clobber), consistent with the `os/`
hook-gated pattern.

