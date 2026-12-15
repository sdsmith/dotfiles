# 08: Convert machine-specific files to Go templates

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

2 (chezmoi tree conversion)

## What to build

Turn the few chezmoi targets that need machine/OS-specific content into Go
templates, and replace hand-rolled `is_platform_*` shell detection with
declarative chezmoi branching:

- `dot_gitconfig`: `core.excludesfile` and other includes must use absolute
  paths built from `{{ .HomeDir }}`, because `~/.gitconfig` will no longer be
  a symlink into the repo — git config must work identically after migration.
- `dot_gdbinit`: the `DOTFILES` fallback logic from task 06 expressed as a
  template where useful.
- `dot_zshrc` / `dot_bashrc`: replace `is_platform_*` where practical with
  `{{ if eq .OS ... }}` sections, or delegate the genuinely OS-specific bits to
  OS-prefixed targets (task 09). Do not mix both strategies for the same
  concern.

## Acceptance criteria

- [ ] `chezmoi diff` (rendered) produces valid gitconfig with absolute include paths resolving on disk
- [ ] `chezmoi diff` for `dot_zshrc`/`dot_bashrc` renders valid shell for the current OS (`bash -n` / `zsh -n` on rendered output)
- [ ] No remaining `is_platform_*` branches that a chezmoi mechanism replaces (remaining ones must be justified in the commit message)
- [ ] Separate commits per template

## COMMENTS

### Implement — 2026-12-12

**What was done (end to end).** Converted the four machine/OS-specific
files to chezmoi Go templates, one commit each:

1. `dot_gitconfig` → `dot_gitconfig.tmpl` (commit 761d86f): `[include]`
   paths rendered from `{{ .chezmoi.sourceDir }}/git/{base,personal}.gitconfig`
   and `[core] excludesfile` from `{{ .chezmoi.homeDir }}/.gitignore`, so git
   config works identically now that `~/.gitconfig` is a managed file rather
   than a symlink into the repo.
2. `dot_gdbinit` → `dot_gdbinit.tmpl` (commit 02763bc): the task-06
   `DOTFILES` fallback now renders `{{ .chezmoi.sourceDir }}` instead of the
   hard-coded `~/.dotfiles` expanduser, so printers load for bash/IDE-launched
   gdb even where the checkout is not at the historical location.
3. `dot_zshrc` → `executable_dot_zshrc.tmpl` (commit 18f1784): dropped
   `is_platform_cygwin`, `is_platform_wsl`, `is_platform_wsl_v1` and all
   callers; the Cygwin fzf helpers, `cygwin_pkg_installed`, and the WSL-only
   `o()` opener now sit in a `{{ if eq .chezmoi.os "windows" }}` section
   (whitespace-trimmed directives so Linux renders leave no residue).
4. `dot_bashrc` → `dot_bashrc.tmpl` (commit 6ab8549): deleted the three
   `is_running_*` functions, which had no call sites anywhere in the tree —
   pure dead platform detection.

**Assumptions made.**

- The task text and PRD assume the classic chezmoi template namespace
  (`.OS`, `.HomeDir`, `.SourceDir`, every file templated). The installed
  chezmoi v2.75.0 (2026-12 future release, verified against both the
  official docs and the binary's own commit `2db10fb`) uses a `.chezmoi.*`
  namespace (`.chezmoi.os`, `.chezmoi.homeDir`, `.chezmoi.sourceDir`,
  `.chezmoi.osRelease`, `.chezmoi.kernel`) and only templates
  `.tmpl`-suffixed source files (verified in `internal/chezmoi/attr.go`
  and isolated apply tests). Implemented to the v2.75.0 reality instead:
  all four files are `.tmpl` and use `.chezmoi.*` keys.
- The `~/.dotfiles` → source-dir substitution in `.gdbinit` was chosen as
  `{{ .chezmoi.sourceDir }}` (the repo itself) rather than a fixed
  `~/.dotfiles`, which is strictly more correct on machines whose checkout
  lives elsewhere.

**DEVIATIONS.**

- Templates use `{{ .chezmoi.os }}` / `{{ .chezmoi.homeDir }}` /
  `{{ .chezmoi.sourceDir }}` and require `.tmpl` suffixes, rather than the
  `.OS`/`.HomeDir`/`.SourceDir` and template-everything behavior the task
  text describes. Root cause: the installed chezmoi is a future release
  whose template API the PRD predates. This is a deliberate, verified
  adaptation, not a scope change — the intent (declarative OS branching,
  absolute include paths, DOTFILES fallback) is fully met.
- `dot_bashrc` became a `.tmpl` file containing no template directives at
  all (its only machine-specific content was the dead `is_running_*`
  functions, deleted outright). Renamed for uniformity; no rendering
  happens.
- Distro-level checks `is_os_ubuntu` / `is_os_raspbian` / `is_os_fedora` /
  `get_linux_distro` were deliberately KEPT in `dot_zshrc`: they select on
  the Linux distro (`/etc/os-release` NAME), which no chezmoi mechanism
  replaces (`.chezmoi.os` is just "linux"; the PRD's OS strategy is
  OS-prefixed targets + `.chezmoi.os` guards). Justified in the commit
  message as required by the task.

**FOLLOW-UPS.**

- `vsdevenv`/`_get_env_vsdevenv` in `dot_zshrc` is Cygwin-only by nature
  (hard-coded cygdrive/cygwin64 paths) but was left unguarded: it only
  runs when called, and its strings are not platform *checks*. Could be
  moved into the `{{ if eq .chezmoi.os "windows" }}` section if desired.
- The WSL DISPLAY-forwarding block was already commented out before this
  task; it was kept as a comment inside the windows-gated section rather
  than resurrected. If WSL2 X11 forwarding ever returns, `{{ .chezmoi.kernel
  }}` (osrelease string) is the v2.75.0 way to detect WSL.
- `dot_bash_profile` still references the historical `.workdotfiles`/
  `.dotfiles.machine` paths (machine-files mechanism, PRD user story 27);
  left alone as out of scope — revisit if machine files become templates.

**Test command + result.**

- `bash -n dot_bashrc.tmpl` → OK
- `zsh -n executable_dot_zshrc.tmpl` → OK
- `bash -n dot_bash_profile` → OK (unchanged file, suite still green)
- `chezmoi cat` rendered all four targets; `bash -n`/`zsh -n` on the
  rendered `.bashrc`/`.zshrc` → OK; rendered `.gdbinit` python block
  `ast.parse` → OK
- Rendered `.gitconfig` loaded via `GIT_CONFIG_GLOBAL` → git resolved both
  absolute includes on disk (user.name/email + aliases via the include
  chain) and `core.excludesfile=/home/agent/.gitignore`
- `chezmoi diff` → exit 0; zero `{{` markers in any of the four rendered
  targets (remaining `{{` hits in the full diff are pre-existing literal
  content in espanso/emacs/docs files)
- `chezmoi status` shows only the expected M/A entries; `chezmoi list`
  unchanged in target count for the four files

**Commits.** 761d86f (gitconfig), 02763bc (gdbinit), 18f1784 (zshrc),
6ab8549 (bashrc) — one per template, as required.

## Blocked by

- [07-chezmoi-init-and-rename](./07-chezmoi-init-and-rename.md)
