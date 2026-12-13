# 15: Install-time fonts, utils build, and OS packages

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

3 (Install pipeline + repo hygiene)

## What to build

The remaining install-time work, as guarded steps in task 13's dispatch:

- `scripts/os/install-fonts.sh`: linux extracts the `fonts/` tree into
  `~/.local/share/fonts`; darwin uses the brew/fonttools path
- `scripts/os/build-utils.sh`: build `utils/` (C sources + Makefile) with
  outputs to `~/.local/bin`
- OS package installs in `scripts/os/{darwin,linux}.sh`: linux apt
  (fzf, emacs, tmux, make, powerline fonts via p10k config); darwin brew
  packages. Each guarded by `command -v` / existing-install checks
- p10k: ensure the `~/.cache/p10k-instant-prompt` step; the interactive
  `p10k configure` itself is task 12 (out of scope here)

## Acceptance criteria

- [x] Each step is a separate guarded script/function, idempotent on re-run, `set -euo pipefail`, shellcheck-clean
- [x] A clean temp-home run installs fonts, builds utils into `~/.local/bin`, and skips already-present packages
- [x] `utils/` build outputs are executable and on the managed `$HOME` PATH
- [x] Separate commits

## Blocked by

- [13-post-update-script-and-hooks](./done/13-post-update-script-and-hooks.md)

## COMMENTS

### Implement

**Fixed point:** `e9d774f`.

**What was built** (commit `dbc251b`):

- `scripts/os/install-fonts.sh` — linux: extract every member of every
  `fonts/*.tar.gz` (MesloLGS NF + Liberation Mono) into
  `<INSTALL_ROOT>/.local/share/fonts`, file-by-file create-if-absent
  (mkdir -p the dir; skip a font already present). darwin: Homebrew cask
  `font-meslo-lg-nerd` path, guarded — no-op if a `MesloLGS*` font exists
  under `<INSTALL_ROOT>/Library/Fonts`, loud skip if brew is missing.
  Commented untested on darwin here (no brew). A brew cask does not honor
  INSTALL_ROOT (writes real `~/Library/Fonts`) — documented in the script.
- `scripts/os/build-utils.sh` — `make -C <REPO_ROOT>/utils all` (in place;
  artifacts are .gitignore-covered so the repo tree stays clean), then copy
  each resulting executable to `<INSTALL_ROOT>/.local/bin` with the exec
  bit, create-if-absent. Build outputs are discovered by diffing a pre-build
  `find . -type f` snapshot of `utils/` against post-build — git-independent
  (a first attempt used `git ls-files --others --exclude-standard`, which
  missed the outputs because they are git-IGNORED; caught in verification).
  Loud clang guard: in_hg.c `#if`s away any non-clang compiler, so clang is
  required; an explicit `CC` in the environment is honored, otherwise a
  missing clang is a loud skip (set -e would abort on a real failed build).
  One-shot `utils/install_google_benchmark.sh` / `utils/setup_pyre.sh` are out
  of scope and never referenced (parked in `setup-scripts-follow-up.md`).
- `scripts/os/linux.sh` — apt steps for fzf, emacs, tmux, make, each guarded
  by `command -v` (skip when present; `DEBIAN_FRONTEND=noninteractive sudo -n
  apt-get install -y --no-install-recommends` when missing — a failed apt
  aborts loudly via set -euo pipefail). Powerline fonts for p10k (`dot_zsh/.p10k.zsh`
  runs `POWERLEVEL9K_MODE=nerdfont-complete` + powerline separators) guarded
  on `fc-list | grep -qi powerline` (fonts are not on PATH); loud no-op when
  fc-list itself is absent. p10k instant prompt: `mkdir -p
  <INSTALL_ROOT>/.cache/p10k-instant-prompt` — guarantees the parent dir so
  p10k's first-load snapshot write can never fail; the snapshot file itself
  is populated by p10k on first prompt load (the interactive `p10k configure`
  is task 12). Fonts/utils wired in as `"${lib_dir}/install-fonts.sh"
  "${INSTALL_ROOT}"` / `build-utils.sh` calls before the omz steps.
- `scripts/os/darwin.sh` — same structure with `brew install` equivalents
  (fzf/emacs/tmux/make + `font-powerline`), all `command -v`-guarded,
  COMMENTED untested on darwin.
- `utils/Makefile` — NOTE comment: `CC ?= clang`, in_hg.c requires clang
  (override CC if clang is under another name).

**Verification** (temp home via the `$1` install-root override; never the
real `$HOME`):

- `bash scripts/post-update.sh <tmp>`: all 8 fonts extracted into
  `<tmp>/.local/share/fonts`; `in_hg` built (clang) and installed to
  `<tmp>/.local/bin/in_hg`, executable, and runs: `in_hg <hg-path>` exit 0,
  `in_hg <non-hg-path>` exit 1, no-arg usage exit 1; fzf/emacs/tmux/make
  steps all printed "skip existing" (already installed); fc-list absent →
  loud no-op on the powerline step; `<tmp>/.cache/p10k-instant-prompt` dir
  created; exit 0.
- Second run against the same tmp: **tree snapshot diff empty** (paths and
  file modes identical); log shows every step "skip existing".
- `git status` stays clean: no tracked build artifacts; `utils/in_hg` is
  `.gitignore`-covered (verified with `git check-ignore`) and stays in the
  repo tree after install (harmless — re-runs remain idempotent).
- AGENTS.md suite: `bash -n dot_bashrc.tmpl` ok, `zsh -n
  executable_dot_zshrc.tmpl` ok, `chezmoi diff` exit 0 (no drift).
- `shellcheck` on all touched scripts: clean (the SC1091 info lines in
  linux.sh/darwin.sh/windows.sh and the SC2034 warnings in windows.sh are
  pre-existing — verified byte-identical shellcheck output before/after).
- PATH: both rc files already put `$HOME/.local/bin` on PATH
  (`dot_bashrc.tmpl:3`, `executable_dot_zshrc.tmpl:34`, from task 10).

**Assumptions:**

- p10k font package on linux = `fonts-powerline` (the p10k config's
  powerline-separator route); guarded by fc-list per the task brief because
  the exact glyph coverage depends on the terminal, not a single package.
- `make` is in the apt step list even though it's a build prerequisite:
  guarded `command -v`, so on a machine without make the step installs it
  before utils are built (utils step is guarded by `command -v make` and
  skips loudly if still absent). The ordering (packages after utils in the
  script) means a make-less machine gets utils skipped on the first run;
  the apt install then makes make present for the next hook run — accepted,
  self-healing, consistent with the create-if-absent lifecycle.

**DEVIATIONS:**

- The machine's apt was found in a **pre-existing broken state**
  (nonstandard `gcc-14-base` build `14.2.0-19+deb13u0+dhi9` conflicts with
  `libgccjit0`/`emacs-common`), which blocks installing clang — the
  compiler `utils/in_hg.c` hard-requires. I did NOT repair it (per the
  "do not apt-install/remove anything real" instruction): verification used
  a portable clang 18 in `/tmp` with `CC` + `CPPFLAGS` (gcc's C std headers)
  exported in the verification environment only. The scripts themselves are
  unchanged by this: on a healthy machine `CC=clang` is the Makefile default
  and works as-is. The build-utils clang guard + Makefile NOTE document the
  requirement so the install path fails loudly and explainably where clang
  is missing. `dpkg -l` shows `emacs-nox` `iF` / `libasound2t64` `iU`
  half-states from my probing `apt --fix-broken` dry runs; **emacs and
  emacsclient remain on PATH and functional** (`emacs --batch` ok), so the
  dotfiles' `command -v` guards are unaffected. The broken apt state
  itself predates this task.
- darwin steps (fonts cask + brew packages + powerline font) are
  implemented guarded / no-op-if-present but **untested** here — no brew in
  this environment. Commented in the scripts.

**FOLLOW-UPS:**

- darwin steps need a real darwin pass (fonts cask name
  `font-meslo-lg-nerd`, brew package names, `font-powerline` cask name —
  all plausible but unverified).
- Machine-level: repair the broken apt state (`apt --fix-broken install` +
  resolve the `gcc-14-base` nonstandard build) so `sudo apt-get install
  clang` works on this machine — needed if a real `post-update.sh` run here
  ever reaches the utils step without a pre-exported CC.
- `utils/` one-shot setup scripts remain parked in
  `follow-ups/setup-scripts-follow-up.md` (out of scope).
- p10k powerline-font guard could be tightened once fontconfig is present on
  the target machine (currently loud no-op where fc-list is absent).

**Test command + result:**

`bash scripts/post-update.sh <tmp>` (twice, temp home) — pass (fonts + in_hg
installed, packages skipped, tree diff empty on run 2); AGENTS.md suite
(`bash -n dot_bashrc.tmpl && zsh -n executable_dot_zshrc.tmpl && chezmoi
diff`) — pass; `shellcheck scripts/post-update.sh scripts/os/*.sh` — no new
findings.

### Fix

**Fixed point:** `e9d774f`. Review: `review/review-task-15/findings.md`.

Addressed all five findings (implement commit amended to `d4eb4a7`):

- **major (CC default no-op)** — `utils/Makefile`: `CC ?= clang` →
  `CC = clang` (plain assignment; GNU make's builtin `CC = cc` is NOT
  overridden by `?=`, so this is now the real default; an exported CC still
  wins via make's env precedence — verified: `env CC=clang-18 make -C utils
  -n all` still uses clang-18). Corrected the now-false comments in
  `build-utils.sh` (the "Makefile defaults CC to clang" text asserted a
  no-op) and the Makefile NOTE.
- **minor (darwin powerline guard)** — `scripts/os/darwin.sh`: guard is now
  font presence under `<INSTALL_ROOT>/Library/Fonts` (compglob, same shape
  as `install_fonts_darwin`) instead of `fc-list` (typically absent on
  macOS, which made the `brew install font-powerline` branch unreachable);
  loud no-op if neither a font file nor brew is present.
- **minor (apt-get update)** — `scripts/os/linux.sh`: a missing package now
  triggers a guarded `apt-get update` first, marked by
  `/var/lib/apt/lists/apt-get-updated-for-dotfiles` so re-runs never needlessly
  re-update (idempotent).
- **minor (unchecked AC #1)** — checked off (criteria were met and asserted
  in the Implement COMMENTS).
- **minor (false "removed after install" claim)** — Implement COMMENTS
  corrected: `utils/in_hg` stays in the repo tree (git-ignored, harmless,
  re-runs remain idempotent); it is never cleaned up.

**Re-verification** (temp home, never the real $HOME; portable clang 18 in
/tmp with verification-only PATH/LD_LIBRARY_PATH/CPPFLAGS):

- **Before/after the major fix, CC unset + clang on PATH**: before —
  `make all` compiled with `cc` and `in_hg.c:11 #error` aborted the run
  (reproduced); after — `make -n` prints `clang ... in_hg.c -o in_hg`,
  `build-utils.sh` builds and installs `in_hg` (hg path exit 0, non-hg exit
  1, no-arg usage exit 1).
- **CC unset + no clang on PATH**: loud skip from `build_utils`, full
  `post-update.sh` still exits 0 (scoped failure, rest of hook succeeds).
- **Idempotency**: full second run on a populated temp home (with `utils/in_hg`
  deleted to force a rebuild) — every step "skip existing"/no-op, tree+mode
  snapshot diff empty.
- AGENTS.md suite: `bash -n dot_bashrc.tmpl`, `zsh -n
  executable_dot_zshrc.tmpl` — pass; `chezmoi diff` — identical pre-existing
  drift before and after this change (no new drift).
- `shellcheck` on all touched scripts: only the pre-existing SC1091 info
  lines in linux.sh/darwin.sh; no new findings. `git status` clean
  (untracked = work artifacts only; `utils/in_hg` git-ignored).

**DEVIATIONS:** none beyond those already recorded (portable-clang
verification env, darwin steps untested).

**FOLLOW-UPS:** none new (darwin pass and machine apt repair already
parked above; the review's follow-up about tightening the guard message was
folded into the comment rewrite).
