# Reviewer brief — task 15

## Thesis

Add the remaining install-time work (fonts, utils build, OS packages, p10k
instant-prompt dir) as **guarded, idempotent, `set -euo pipefail`** steps wired
into task 13's OS dispatch, so a fresh machine gets a complete environment on
`chezmoi apply`/`update` and a re-run changes nothing. The whole point is
create-if-absent / no-op-if-present with loud failure on a genuinely failed
step — never clobber user state, never abort the install on a non-blocking
missing tool.

## Invariants a fresh reviewer cannot re-derive from code

- **Never install into the real `$HOME`.** Every step uses the
  `$1`/`$DOTFILES_HOME`/`$HOME` install-root override; all verification was
  against a temp dir. A reviewer running the scripts here must pass a temp
  dir as `$1`.
- **OS package steps are machine-global (apt/brew), so they cannot honor
  INSTALL_ROOT.** They are pure `command -v` no-ops on an already-provisioned
  machine (fzf/emacs/tmux/make are all present here). On this machine they
  must never actually apt/brew install — the guards ensure that.
- **`utils/in_hg.c` hard-requires clang** (its `#if !defined(__clang__)`
  guard rejects gcc, which is what `cc` resolves to here). The build is
  in-place and its output `utils/in_hg` is `.gitignore`-covered, so the repo
  tree must stay clean. build-utils.sh discovers build outputs by **diffing a
  pre/post `find` snapshot** — NOT `git ls-files --others` (those outputs are
  git-IGNORED and would be invisible to git). Do not "simplify" back to git.
- **Darwin steps are untested** (no brew here). They are guarded
  no-op-if-present, not fake — but they have never actually run. The brew
  cask/package names (`font-meslo-lg-nerd`, `fzf`, `emacs`, `tmux`, `make`,
  `font-powerline`) are plausible but unverified.
- **p10k instant-prompt step only `mkdir -p`s the parent dir.** The
  `POWERLEVEL9K_INSTANT_PROMPT.zsh` snapshot is written by p10k itself on the
  first prompt load — this step only guarantees the parent exists so that
  write can't fail. The interactive `p10k configure` is task 12 (out of scope).
- **One-shot scripts in `utils/` (`install_google_benchmark.sh`,
  `setup_pyre.sh`) are out of scope** and must never be referenced by
  build-utils.sh.
- **Powerline fonts** for p10k: `dot_zsh/.p10k.zsh` runs
  `POWERLEVEL9K_MODE=nerdfont-complete` with powerline separators. The guard
  is `fc-list | grep -qi powerline` (fonts aren't on PATH), and it is a loud
  no-op when `fc-list` itself is absent (this machine has no fontconfig).
  Package chosen: `fonts-powerline` (linux) / `font-powerline` (darwin).

## Facts already verified

- `bash scripts/post-update.sh <tmp>` (temp home): 8 fonts extracted to
  `<tmp>/.local/share/fonts`; `in_hg` built with clang and installed to
  `<tmp>/.local/bin/in_hg`, executable, runs correctly (hg path exit 0,
  non-hg exit 1, no-arg usage exit 1); fzf/emacs/tmux/make all "skip
  existing"; fc-list absent → loud no-op on powerline;
  `<tmp>/.cache/p10k-instant-prompt` created; exit 0.
- **Second run: tree snapshot diff empty** (paths + file modes identical);
  every step "skip existing".
- `git status` clean (no tracked build artifacts; `utils/in_hg` is
  `.gitignore`-covered — `git check-ignore` confirmed).
- AGENTS.md suite green: `bash -n dot_bashrc.tmpl`, `zsh -n
  executable_dot_zshrc.tmpl`, `chezmoi diff` exit 0.
- `shellcheck` on all touched scripts: clean; the only findings are
  pre-existing (SC1091 info in the source lines, SC2034 in untouched
  windows.sh) — byte-identical shellcheck output before/after the change.
- PATH: both rc files already put `$HOME/.local/bin` on PATH (task 10).

## Deviations / notes the reviewer needs

- **Machine apt was found in a pre-existing broken state** (nonstandard
  `gcc-14-base` build conflicts with `libgccjit0`/`emacs-common`), blocking
  `apt install clang`. I did NOT repair it (instruction: don't apt-install/
  remove anything real). Verification used a portable clang 18 in `/tmp`
  with `CC`+`CPPFLAGS` exported in the verification env only — no script
  change resulted. `dpkg -l` now shows `emacs-nox` `iF` / `libasound2t64`
  `iU` from my `apt --fix-broken` *dry* runs; **emacs/emacsclient remain on
  PATH and functional**, so the dotfiles' `command -v` guards are unaffected.
  The broken apt state predates this task.
- Darwin steps untested (no brew).
