# Reviewer brief — task 08

## Thesis

Make the four files that need machine/OS-specific content (`.gitconfig`,
`.gdbinit`, `.zshrc`, `.bashrc`) chezmoi Go templates so OS branching is
declarative, and replace the hand-rolled `is_platform_*`/`is_running_*`
shell detection with chezmoi mechanisms — while keeping git config working
identically after `~/.gitconfig` stops being a symlink into the repo.

## Invariants a fresh reviewer cannot re-derive from code

- **The installed chezmoi is v2.75.0, a 2026-12 future release whose template
  API differs from the classic one the task text/PRD assumes.** Verified two
  ways: (a) official docs (www.chezmoi.io — `.chezmoi.os`, `.chezmoi.homeDir`,
  `.chezmoi.sourceDir`, `.chezmoi.osRelease`, `.chezmoi.kernel`; `.tmpl` suffix
  is the template marker), (b) the binary's own commit `2db10fb` source at
  `internal/chezmoi/attr.go` (only `HasSuffix(name, ".tmpl")` sets
  `Template: true`) and isolated `chezmoi apply` tests in `/tmp` (a plain
  `dot_` file with `{{ .chezmoi.os }}` applies verbatim; the same content in a
  `.tmpl` file renders). So:
  - every template in this change MUST be `.tmpl`-suffixed or it renders
    nothing;
  - template keys are `.chezmoi.*` (lowercase), NOT `.OS`/`.HomeDir`/`.SourceDir`
    — the latter raise `map has no entry` and `chezmoi status` errors loudly.
- **Distro checks are intentionally kept.** `is_os_ubuntu`/`is_os_raspbian`/
  `is_os_fedora`/`get_linux_distro` in `executable_dot_zshrc.tmpl` select on the
  Linux *distro* (`/etc/os-release` NAME), which chezmoi does not expose as an
  OS-level concept (`.chezmoi.os` == "linux" everywhere on Linux). The PRD's
  OS strategy (OS-prefixed targets + `.chezmoi.os` guards) covers OS, not
  distro, so these stay runtime-detected. Do not flag them as missed
  `is_platform_*` — they are the justified remainder.
- **`dot_gitconfig.tmpl` include paths must be absolute and derived from
  `{{ .chezmoi.sourceDir }}`** (the repo, which is also the chezmoi source
  dir per `chezmoi.toml`), because `~/.gitconfig` will be a regular managed
  file; relative `./git/...` would be resolved against `$HOME` and fail.
  `excludesfile` uses `{{ .chezmoi.homeDir }}/.gitignore` (the managed
  `dot_gitignore` target), keeping the machine-wide global ignore working.
- **Whitespace-trim directives matter in `executable_dot_zshrc.tmpl`:**
  `{{ if eq .chezmoi.os "windows" -}}` / `{{ end -}}` are chosen so the
  Linux render has no blank-line residue where the Windows block is
  stripped. Non-trimmed `{{ if }}...{{ end }}` leaves two blank lines.
- **The four rendered targets must contain zero `{{` after rendering**
  (verified via `chezmoi diff` extraction). Other files in the repo (espanso,
  emacs snippets, `chezmoi-migration.md`) legitimately contain literal
  `{{` as content — they are not templates and must not be converted.
- **Commit hygiene:** no `Co-authored-by: Shelley <shelley@exe.dev>` trailers
  (verified `grep -c` == 0 on all four commits); the four commits are one
  per template as the task requires.

## Facts already verified

- `bash -n dot_bashrc.tmpl`, `zsh -n executable_dot_zshrc.tmpl`,
  `bash -n dot_bash_profile` → all pass.
- `chezmoi cat` renders all four targets: rendered `.bashrc` passes `bash -n`,
  rendered `.zshrc` passes `zsh -n`, rendered `.gdbinit` python block passes
  `ast.parse`, rendered `.gitconfig` loads under `GIT_CONFIG_GLOBAL` with both
  includes resolving on disk (git pulls user.name/email + aliases through the
  include chain; `core.excludesfile=/home/agent/.gitignore`).
- `chezmoi diff` exits 0; `chezmoi status` shows only the four expected
  modified targets (plus pre-existing pending renames from task 07 that task 11
  will apply).
- Commits: 761d86f (gitconfig), 02763bc (gdbinit), 18f1784 (zshrc),
  6ab8549 (bashrc).
- Untracked `.config/espanso/espanso` was never staged or committed;
  `.agents.local/` bookkeeping is untracked by repo design (not committed).
