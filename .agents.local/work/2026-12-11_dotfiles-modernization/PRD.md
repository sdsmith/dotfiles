# PRD: Dotfiles Modernization + Chezmoi Migration

Working branch: `chezmoi`. Detailed source material: [audit-report.md](../../audit-report.md)
(findings referenced as H*/M*/L* below) and [chezmoi-migration.md](../../chezmoi-migration.md)
(target tree, step-by-step procedure, gotchas). Both are committed on this branch.

## Problem Statement

The dotfiles repo is a manual-install git repo with hand-rolled symlink scripts. It has
drifted into a state where:

- Fresh-machine installs are unreliable: `install.bat` is broken, `install.sh`
  hardcodes a linux_amd64 binary, the vendored `oh-my-zsh/` tree masks the real
  install logic, and several shell rc files have verified bugs (a `local` outside a
  function that errors on every bash startup, aliases that silently drop arguments,
  a broken Emacs `init.el` string literal, a function-name typo that breaks fzf on
  Raspberry Pi).
- The repo carries ~26 MB of third-party code (oh-my-zsh, fzf, gdb printers with stray
  `.svn` metadata), stale `.old` artifacts, a 44 MB `install_cache`, and orphaned
  per-OS directories (`os/`, `iterm2/`, `windows-terminal/`, `templates/`) that no
  installer references.
- There is no dotfile manager: per-machine state is hand-rolled, per-OS variants are
  unimplemented, and `core.excludesfile` points at a repo-local file installed
  machine-wide.

The user wants the dotfiles modernized (bugs fixed, cruft removed, best practices
applied) and migrated to **chezmoi** as the single source of truth.

## Solution

Convert the repo in place to a chezmoi source repository, using the migration to
simultaneously fix the audit findings:

- Files become chezmoi-managed targets: `dot_*`/`private_*` renames, `create_*`
  targets for PATH utilities, OS-prefixed targets for per-OS configs, and Go
  templates for the few files that need machine-specific content.
- Vendored third-party trees, stale artifacts, and the four broken install scripts
  are removed; a `scripts/post-update.sh` hook (with `scripts/os/*.sh` dispatch)
  performs install-time work (oh-my-zsh clone, plugins, tpm, fonts, utils build,
  packages) wired to chezmoi's `postUpdate`/`postApply` hooks.
- All verified bugs in the rc files are fixed as part of the migration.
- The end state on every machine: `chezmoi update && chezmoi apply` is the only
  install path; `$HOME` symlinks point into the repo under the new names; the
  branch is renamed `chezmoi` → `main` so fresh clones default to it.

## User Stories

1. As the user, I want `chezmoi update && chezmoi apply` to be the only way to
   install or update my dotfiles on any machine, so that I never touch the old
   install scripts again.
2. As the user, I want a fresh machine to be set up by cloning the repo, running
   `chezmoi init` and `chezmoi apply`, with the post-update hook installing
   oh-my-zsh, plugins, tmux plugins, fonts, and built utilities, so that
   onboarding is one script invocation.
3. As the user, I want macOS-specific configs (ghostty, karabiner, iTerm2) to be
   applied only on macOS, so that my Linux machines are not littered with
   Darwin-only files and vice versa.
4. As the user, I want the orphaned `os/`, `iterm2/`, `windows-terminal/`, and
   `templates/` directories to be retired in favor of chezmoi OS-prefixed targets,
   so that per-OS config actually gets installed for the first time.
5. As the user, I want my Emacs `init.el` to load without a syntax error (the gnu
   elpa archive URL string is currently split across a hard newline), so that
   the package archive list works.
6. As the user, I want my interactive bash to start without printing `local: can
   only be used in a function`, so that every shell start is clean.
7. As the user, I want the `tmk`, `tma`, and `p4o` commands in bash to forward
   their arguments (they currently expand `$*` at alias-definition time and
   always run with no argument), so that session management works.
8. As the user, I want the Raspberry Pi fzf fallback path in `.zshrc` to call the
   correctly named function (`_fzf_setup_raspbian`), so that fzf setup works on a
   Pi.
9. As the user, I want the vendored `oh-my-zsh/` tree removed from the repo and
   cloned into `~/.oh-my-zsh` at install time, so that the repo stops carrying
   ~26 MB of third-party code and `oh-my-zsh` updates work via its own tools.
10. As the user, I want the stale tracked artifacts (`.emacs.old`,
    `.emacs.d.old/`, `.tmux.conf.old`, the vendored `fzf/0.29/` and `gdb/printers/`
    trees with their `.svn` metadata, `install_cache/`) deleted, so that the repo
    contains only live configuration.
11. As the user, I want the self-recursive on-disk symlinks (`.emacs.d/.emacs.d`,
    `.vnc/.vnc`) removed, so that tree-walking tools don't loop.
12. As the user, I want the old install scripts (`install.sh`,
    `install_helper.sh`, `zsh_install.sh`, `install.bat`, `cquery_install.sh`)
    deleted, so that no one can run the broken manual path by accident (including
    the EOL cquery build — Emacs already uses clangd).
13. As the user, I want my `~/.gitconfig` to be a chezmoi template whose includes
    use absolute paths (since `~/.gitconfig` will no longer be a symlink into the
    repo), so that git config works identically after migration.
14. As the user, I want the machine-wide git global-ignore file to keep working
    via `core.excludesfile`, with its content restricted to genuinely global
    ignores, so that repo-local rules stop leaking into every repository.
15. As the user, I want my small PATH utilities (currently scattered across
    `bash/`, `shell/`, `zsh/`, `utils/` helpers) to be `create_` targets landing
    in `~/.local/bin`, so that they are real managed files on PATH rather than
    symlinked repo files.
16. As the user, I want the gdb printer path in `.gdbinit` to fall back to
    `~/.dotfiles` when `DOTFILES` is unset, so that printers load under bash and
    IDE-launched gdb, not just zsh.
17. As the user, I want a single consistent primary editor: Emacs is the primary
    editor, the tracked `.vimrc` is dropped, and `EDITOR` is set consistently in
    both `.bashrc` and `.zshrc`, so that the editor identity is unambiguous.
18. As the user, I want the repo's `.gitignore` rewritten (dead rules removed,
    global-vs-repo split fixed) and a `.gitattributes` added, so that git
    behavior is clean and cross-platform (e.g., CRLF for `.ps1` files).
19. As the user, I want the README to document the chezmoi workflow (clone, init,
    apply, update) instead of the nonexistent old script names, so that the
    documented onboarding path actually exists.
20. As the user, I want the migration to be fully git-tracked (renames via
    `git mv`) so that any step can be rolled back with `git reset --hard`, and the
    whole migration can be reviewed in commits.
21. As the user, I want `chezmoi diff` and `chezmoi apply -n` to be run and
    reviewed before `chezmoi apply`, so that the `$HOME` end state is verified
    before old symlinks are replaced.
22. As the user, I want the agent-tool material (`agents/`, `.agents.local/`,
    root `*.local.md` files) to remain unmanaged by chezmoi (not applied to
    `$HOME`), while staying in the repo, so that dotfiles and agent tooling don't
    tangle.
23. As the user, I want the branch renamed `chezmoi` → `main` after migration,
    so that `chezmoi update` (which does `git pull`) defaults to the migrated
    branch on fresh machines.
24. As the user, I want the WSL story to be explicit: chezmoi inside a WSL distro
    manages the Linux `~`; Windows-only targets apply to native Windows; the
    broken `install.bat` is deleted, so that there is no misleading Windows
    install path.
25. As the user, I want the old `is_platform_*` hand-rolled detection in the rc
    files to be replaced by chezmoi templates (`{{ if eq .OS ... }}`) or OS-
    prefixed targets for the genuinely OS-specific bits, so that OS branching is
    declarative instead of duplicated shell code.
26. As the user, I want install-time scripts to use `set -euo pipefail` and
    idempotent guards, so that a failed download (e.g., dead release URL) aborts
    loudly instead of sailing on to unpack a missing file.
27. As the user, I want machine-specific overrides to continue working via the
    existing **machine files** mechanism (`~/.dotfiles.machine/` shadowing shared
    dotfiles), so that per-machine tweaks survive the migration.
28. As the user, I want the sandbox provisioner (see
    `.agents.local/work/2026-12-11_sandbox-provisioner/PRD.md`) to remain valid,
    i.e. the migration not to silently break the ansible play's assumptions about
    dotfiles install behavior (the play codifies `install.sh` steps directly).
29. As the user, I want the 2020-dated `.p10k.zsh` to be re-generated via
    `p10k configure` and managed at its standard `~/.zsh/.p10k.zsh` location, so
    that the prompt config is current.
30. As the user, I want the repo to keep working for my existing machines with
    zero data loss on first apply, so that migration is a no-op for already-
    configured files and only re-points symlinks.

## Implementation Decisions

### Modules

1. **Tree conversion** — rename tracked files into chezmoi naming; convert
   machine-specific files to Go templates; add OS-prefixed targets replacing the
   orphaned per-OS directories. Pure `git mv` + content edits; no tooling.
2. **Cleanup & bug fixes** — delete stale/vendored artifacts and the self-
   recursive on-disk symlinks; fix all verified bugs in the rc files and delete
   the dead install scripts. Independent of chezmoi mechanics (applies while the
   files still have their old names, before the rename commit).
3. **Install pipeline** — `scripts/post-update.sh` plus `scripts/os/*.sh` and
   `scripts/os/{install-fonts,build-utils,setup-git}.sh`, wired to chezmoi
   `postUpdate`/`postApply` hooks in `chezmoi.toml`. Replaces all four old
   install scripts and `oh-my-zsh-custom/install.sh`.
4. **Repo hygiene** — new `.gitignore`, `.gitattributes`, README rewrite, decision
   for `agents/`/`*.local.md` handling, branch rename to `main`.
5. **Verification pass** — `chezmoi diff`/`apply -n`/`apply`/`list` on this
   machine plus a fresh-clone end-to-end test in a clean environment.

### Key decisions

- **Migrate in place, no fresh init.** `chezmoi init --source=$PWD --dest=$HOME`
  pointed at this repo; conversion is `git mv` inside the source tree. `chezmoi
  import`/`add` only for files newly adopted from `$HOME`.
- **Renames** (full table in [chezmoi-migration.md §2.1](../../chezmoi-migration.md)):
  `.bashrc`→`dot_bashrc`, `.bash_profile`→`dot_bash_profile`,
  `.gdbinit`→`dot_gdbinit`, `.inputrc`→`dot_inputrc`,
  `.ptconfig.toml`→`dot_ptconfig.toml`, `.tmux.conf`→`dot_tmux.conf`,
  `.zshrc`→`dot_zshrc` (keep executable bit), `.config/`→`private_config/`,
  `.emacs.d/`→`private_emacs.d/`, `.vnc/config.d/Xvnc`→`dot_vnc/config.d/Xvnc`,
  `zsh/.p10k.zsh`→`dot_zsh/.p10k.zsh`, `.gitignore_global`→`dot_gitignore`
  (target `~/.gitignore`), `.gitconfig`→`dot_gitconfig` (template),
  `templates/.ssh/config`→`private_ssh/config`. `.vimrc` is **dropped**, not
  renamed (editor decision, user story 17).
- **OS-variant strategy: OS-prefixed targets for whole files**
  (`darwin_dot_config/ghostty/config`, `linux_dot_fzf_zsh`, `windows_create_...`),
  Go templates (`{{ if eq .OS ... }}`) only inside the few shared files that need
  conditional content. Do not mix both strategies for the same concern.
- **Templates needed:** `dot_gitconfig` (absolute include paths via `{{ .HomeDir }}`),
  `dot_gdbinit` (`DOTFILES` fallback), and OS-conditional sections in `dot_zshrc`/
  `dot_bashrc` replacing `is_platform_*` where practical.
- **Drops:** `oh-my-zsh/` (cloned to `~/.oh-my-zsh` at install time; `.zshrc`
  changes `ZSH` accordingly), `fzf/0.29/` (distro/brew package),
  `gdb/printers/` (vendored code, deleted), `.emacs.old`, `.emacs.d.old/`,
  `.tmux.conf.old`, `install_cache/`, `cquery_install.sh` (project is EOL), all
  four install scripts plus `oh-my-zsh-custom/install.sh` (logic folded into
  `scripts/`).
- **PATH utilities** (`bash/dates`, `shell/find_linker_symbol`, `zsh/kp`,
  `utils/shelley-move-repo`, etc.) become `create_local/bin/` targets — real
  executable files in `~/.local/bin`, not symlinks into the repo.
- **`dot_gitignore` is global to every repo** via `core.excludesfile` — its
  content is restricted to genuinely global ignores; repo-local rules live in
  the repo's own `.gitignore` (chezmoi uses that to stage `chezmoi add`).
- **Agent tooling stays in the repo but unmanaged:** `agents/`, `.agents.local/`,
  and root `*.local.md` are not chezmoi targets; the blanket `*.local.md`
  gitignore rule is reconciled (deliberate exceptions where files are tracked).
- **WSL:** chezmoi inside the WSL distro manages the Linux `~`; the
  `windows_*` targets serve a native-Windows install only; `wsl/*.ps1` remain
  manual helper scripts. `install.bat` is deleted.
- **Editor:** Emacs is primary; `EDITOR` set consistently to `emacsclient`
  (with the existing `-a='' -t` args) in both `dot_bashrc` and `dot_zshrc`.
- **Machine files** continue to be created by the sandbox/container mechanism, not
  by dotfiles; the post-update hook must not treat existing machine files as
  errors (chezmoi refuses to overwrite regular files that aren't its own targets).
- **Sandbox provisioner interplay:** the ansible provisioner (separate PRD)
  codifies the old `install.sh` steps directly and does not call the install
  scripts; it is unaffected as long as it keeps installing packages + fonts +
  utils itself. No changes to the provisioner are in scope here; note in the
  README that the provisioner remains a valid path.
- **Ordering constraint:** the rename commit leaves `$HOME` symlinks dangling
  until `chezmoi apply` — rename + apply happen in one sitting, immediately
  after the self-recursive links are deleted.

### Architectural Decision Records

No ADRs exist in `.agents.local/adr/` for this area; the decisions above are
recorded in this PRD and should be treated as non-negotiable by implementers.
If any decision changes during implementation, record it here and in the task
comments.

## Testing Decisions

What makes a good test: external behavior only — "does the command produce the
right end state?" — not script internals. There is no existing test infrastructure
in this repo (closest prior art: the sandbox provisioner's final verification
steps, which assert observable end state — service running, version endpoint
responds).

- **Module 2 (bug fixes):** syntax gates — `bash -n`, `zsh -n` on all rc files;
  `emacs --batch` load-check on `init.el`; a `tmux -f dot_tmux.conf` smoke check;
  verification that the `tmk`/`tma`/`p4o` commands forward arguments.
- **Module 3 (install pipeline):** `shellcheck` on all `scripts/`; every script
  uses `set -euo pipefail` and must be idempotent; scripts take an override for
  the home/install root (no hardcoded `~`) so they can run against a temp dir;
  each step (omz clone, plugins, tpm, fonts, utils build) guards with
  `[ -d ]`/`command -v` checks so re-runs are no-ops.
- **Modules 1/4:** no unit tests; verification is the `chezmoi diff` review and
  the fresh-clone test (module 5).
- **Module 5 (verification):** fresh-clone end-to-end: clone into a clean
  environment (`HOME=$(mktemp -d)`-style with `chezmoi init --dest`), run the
  full onboarding sequence, assert expected targets exist and are correct
  (symlink targets, executable bits, git config includes resolve, zsh starts
  without error). This is the regression test covering all phases.

## Phases

1. **Cleanup + bug fixes.** Delete stale/vendored artifacts and the self-recursive
   on-disk symlinks; fix all verified bugs in the rc files (init.el string,
   bash `local`, `$*` aliases, raspbian typo, redirection order, `DOTFILES`
   fallback, `EDITOR` consistency); delete the dead install scripts including
   `cquery_install.sh` and `install.bat`. Each change is a separate commit.
2. **chezmoi tree conversion.** `chezmoi init` in place; `git mv` renames per the
   rename table; templates (`dot_gitconfig`, `dot_gdbinit`, OS-conditional rc
   sections); OS-prefixed targets for ghostty/karabiner/iTerm2/Windows
   Terminal; `create_local/bin/` utilities; neutralize the old `$HOME` symlinks,
   then `chezmoi diff` → `apply -n` → `apply` in one sitting. End state fully
   chezmoi-managed on this machine.
3. **Install pipeline + repo hygiene.** `scripts/post-update.sh` +
   `scripts/os/*.sh` + `chezmoi.toml` hooks; `oh-my-zsh-custom/` install folded
   in; new `.gitignore`, `.gitattributes`, README rewrite; branch rename
   `chezmoi` → `main`.
4. **Verification.** `chezmoi list` sanity; fresh-clone end-to-end test in a
   clean environment; document any deviations in the task files. Final state:
   the `main` branch is the only supported install path.

## Out of Scope

- Modernizing the Emacs init beyond the syntax fix (no migration to `straight`/
  `use-package :ensure` restructure — the second half of audit M6 stays
  deferred).
- Keeping or improving `.vimrc` — it is dropped, not ported.
- Native-Windows dotfile support beyond the OS-prefixed target files already in
  the repo (`install.bat` is dead; WSL is the Windows story).
- Changes to the sandbox provisioner (`provision/ansible/shelley-sandbox/`) —
  separate PRD; interplay is documented only.
- Moving `agents/` or `.agents.local/` out of the repo (they stay, unmanaged).
- Re-running `p10k configure` interactively — the 2020-dated file is regenerated
  as a normal step when its standard location is set.
- Submodule-pinning vendored third-party code — the decision is "delete and
  install at install-time", not submodules.

## Further Notes

- Full finding details with line numbers: [audit-report.md](../../audit-report.md).
- Full target tree, rename table, deletion table, step-by-step shell procedure,
  and gotchas: [chezmoi-migration.md](../../chezmoi-migration.md).
- Gotchas worth repeating for implementers:
  - Rename + `chezmoi apply` must happen in one sitting (dangling `$HOME`
    symlinks between the steps).
  - Delete `.emacs.d/.emacs.d` and `.vnc/.vnc` before any bulk tree operation
    (they loop tree walkers).
  - `dot_gitignore` lands at `~/.gitignore` and is global to every repo — keep it
    generic.
  - chezmoi applies with the user's umask, not git's stored mode; nothing here
    depends on 600, but `dot_zshrc`'s executable bit must be preserved.
  - `chezmoi update` does `git pull` on the source repo — hence the `main`
    branch rename in phase 3.
- User-confirmed decisions: the module list and phase split above; Emacs is the
  primary editor and `.vimrc` is dropped; no test suite beyond the gates listed
  in Testing Decisions.