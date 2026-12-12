# Findings — task 08

## Findings

- `executable_dot_zshrc.tmpl:236` — minor — `cygwin_pkg_installed` is now dead
  code: its only caller was `_fzf_setup_cygwin`, which commit 18f1784 deleted
  along with the `is_platform_cygwin` branch. The function still ships in the
  Windows render (harmless, and inside the `{{ if eq .chezmoi.os "windows" }}`
  gate, so Linux is unaffected). Suggested direction: delete it too, or keep
  it deliberately and note it as reserved for the chezmoi install pipeline
  (its own TODO comment). Not blocking; a fix-stage judgment call.
- `dot_gitconfig.tmpl` — minor (observation, not a fix target) — the
  explanatory comment claims "relative paths and ~ expansion from the
  repo's perspective no longer work"; the actual mechanism is simpler and
  worth knowing: git config includes resolve `~` against `$HOME`, and the
  old `./git/...` relative paths resolved against `$HOME`, so both worked
  only while `~/.gitconfig` symlinked into the repo. The rendered absolute
  paths are correct regardless; comment is imprecise but directionally fine.
- Commit 761d86f message typo "templats" — trivial; would require rewriting
  history to fix, not worth a Fix stage.

## Verified (re-derived from the diff against the installed binary, not from
the implementer's claims)

- chezmoi v2.75.0 (commit 2db10fb, built 2026-12-09) confirmed as the
  installed binary; `.chezmoi.*` namespace + `.tmpl`-only templating is the
  real API, so the documented deviation from the PRD's classic
  `.OS`/`.HomeDir` model is sound, not a scope change.
- Rendered `~/.gitconfig` has absolute include paths
  (`/home/agent/.dotfiles/git/{base,personal}.gitconfig`) and absolute
  `core.excludesfile` (`/home/agent/.gitignore`, the managed
  `dot_gitignore` target, exists on disk).
- Include chain verified end-to-end: with
  `GIT_CONFIG_GLOBAL=<rendered .gitconfig>`, plain `git config` resolves
  `user.name`/`user.email` (personal.gitconfig) and `core.excludesfile`
  through the absolute includes. (Note for future runs: `git config --global`
  scopes to that one file and does NOT follow includes — earlier probes with
  `--global` were a probe artifact, not a defect.)
- `chezmoi cat ~/.bashrc` → `bash -n` pass; `chezmoi cat ~/.zshrc` →
  `zsh -n` pass; zero `{{` markers in all four rendered targets.
- Windows block strips cleanly: rendered Linux `.zshrc` contains no
  `cygwin`/`wslpath`/`explorer` executable code (one `cygwin64` string inside
  `vsdevenv` remains, matching the documented follow-up) and no blank-line
  residue where the gate trimmed.
- Remaining platform detection is distro-level only
  (`get_linux_distro`/`is_os_ubuntu`/`is_os_raspbian`/`is_os_fedora`), all
  with live call sites in the fzf <0.48 fallback chain; justified in the
  commit message per the acceptance criterion. The only remaining
  `is_platform_*` hits in the tree are inside a commented-out WSL block and
  a commented-out definition in `bash/dates.sh`.
- Four separate commits, one per template (761d86f, 02763bc, 18f1784,
  6ab8549); the 5th commit in range, 85042cf, is the orchestrator's
  `base.gitconfig` no-trailer change, correctly outside this task's diff.
- `chezmoi diff` exits 0; remaining `{{` hits in the full diff are
  pre-existing literal content (espanso, emacs snippets, migration doc),
  correctly not templated.

## FOLLOW-UPS

- None beyond the implementer's already-recorded follow-ups (unguarded
  Cygwin-only `vsdevenv`, commented WSL DISPLAY block, `dot_bash_profile`
  machine-path references).
