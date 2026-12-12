# Chezmoi Migration Plan — sdsmith/dotfiles

Branch: `chezmoi`. Builds on `audit-report.md` (2026-12-11) — findings referenced by ID.

Goal: replace the hand-rolled symlink installers (`install.sh`, `install_helper.sh`,
`zsh_install.sh`, `install.bat`) with **chezmoi** as the single source of truth, and
use the migration to fix the audit's H1/H8/M11/L1 findings at the same time.

---

## 1. How chezmoi fits here

Chezmoi stores managed files in a plain git repo and "applies" them to `$HOME` as
symlinks (the default; `chezmoi apply --copy` also exists). Key conventions:

- **Naming prefixes** (repo filename → target in `$HOME`):
  - `dot_bashrc` → `~/.bashrc` (`dot_` replaces a leading `.`)
  - `private_ssh` → `~/.ssh` (`private_` = private *directory*; chezmoi still
    creates the `.ssh` directory — the prefix is about "not for public display",
    but the target name still keeps the dot)
  - `create_bin/foo.sh` → creates the **real directory** `~/.local/bin`/`~/bin`
    and a regular executable file inside (no symlink to the repo) — this is how
    PATH utilities should be managed
  - `create_.cache/...` → real (not symlinked) directory under `~/.cache`
  - Magic file prefixes (prefix + `dot_` name): `executable_dot_bashrc`,
    `rename_dot_vimrc_to_vimrc.bak`, `empty_dot_vimrc` (creates an empty file),
    `remove_dot_foo`, `copy_dot_foo`
  - **OS-specific targets**: `linux_dot_bashrc`, `darwin_dot_bashrc`,
    `windows_dot_gitconfig` (and `freebsd_`, `sunos_`) — the file is a
    normal template only applied on that OS. This is the cleanest way to do
    per-OS variants without `{{ if eq .OS "linux" }}` guards sprinkled in files.
- **Templates**: any file is a Go `text/template`; useful variables:
  `.OS` (`linux`/`darwin`/`windows`), `.Hostname`, `.UserName`, `.HomeDir`,
  `.Env.X` (any env var), `.Config.data` (from a `.config/*.json`/`.toml` file
  in the repo), `.Version` (chezmoi version).
- **Scripts**: repo-level `scripts/*.sh` are not applied to `$HOME` (or can be, if
  you `chezmoi add` them as `create_` targets). Hooks in `chezmoi.toml` /
  `.config/chezmoi.toml` run them at lifecycle points:
  - `postUpdate` — after `chezmoi update` (best place for post-clone setup:
    package installs, plugin clones, builds)
  - `postApply` — after every `chezmoi apply`
- **Onboarding an existing repo**: there is no "adopt in place" command. The
  standard flow is: `chezmoi init <youruser>` (or `chezmoi init --source ...`),
  then move/copy files from the old repo into the source tree under
  `dot_`/`private_` names (`chezmoi import <path>` copies a single *installed*
  file from `$HOME` into the source tree with the right prefix; `chezmoi add
  --force` is the same for a specific path). Since our repo *is* the files
  (not installed-from-home), this becomes a **file-move inside the repo**:
  `git mv .bashrc dot_bashrc`, etc., then let `chezmoi apply` re-create the
  symlinks in `$HOME`. `chezmoi import` is still handy per-file to get the
  prefix exactly right when hand-moving is ambiguous.

## 2. Target tree

Proposed post-migration layout (tracked files only):

```
dot_bash_profile              dot_bashrc              dot_gdbinit
dot_inputrc                   dot_ptconfig.toml       dot_tmux.conf
dot_vimrc                     dot_zshrc
dot_gitignore_global          → target ~/.gitignore (see gotchas; base.gitconfig reads ~/.gitignore)
private_config/
    espanso/...               ghostty/config          karabiner/karabiner.json
dot_vnc/config.d/Xvnc
dot_zsh/.p10k.zsh             (target ~/.zsh/.p10k.zsh — .zshrc sources it; see note)
private_zsh_env/ ...          (only if we add a generated .zshenv, see templates)
private_emacs.d/              (was .emacs.d/)
private_ssh/config            (from templates/.ssh/config, reviewed per audit L4)
create_local/
    bin/dates                 bin/git_sync_fork       bin/gt_diff_stack_layers
    bin/register_clang_version.sh
    bin/find_linker_symbol    bin/rerun               bin/check_cpu
    bin/kp                    bin/truncate_file       bin/shelley-move-repo
create_windows/               (only applies on Windows; see WSL note)
    /AppData/Local/Microsoft/Windows Terminal/settings.json
darwin_config/karabiner/...   (alternative to per-OS guards — pick ONE strategy, §2.4)
scripts/
    post-update.sh            (main hook: omz, plugins, tpm, fonts, utils build, packages)
    os/
        darwin.sh             linux.sh                wsl.sh
        install-fonts.sh      build-utils.sh          setup-git.sh
git/
    base.gitconfig
    gpg_1password.gitconfig
    personal.gitconfig
private_git/ ...              (optional; keep plain dir, see gotchas)
wsl/
    mount_win_dev_drive_vhdx.sh
    workspace_mount_win.ps1   workspace_mount_wsl.ps1
agents/                       (agent toolchain — see gotchas; keep in repo, managed via hook or symlinked)
chezmoi.toml / .config/chezmoi.toml
.gitattributes
.gitignore                   (chezmoi repo rules; replace the old one)
```

### 2.1 Renames (`dot_` / `private_`)

| Old (repo) | New (chezmoi source) | Target | Notes |
|---|---|---|---|
| `.bash_profile` | `dot_bash_profile` | `~/.bash_profile` | |
| `.bashrc` | `dot_bashrc` | `~/.bashrc` | apply audit H5/M5/H11 fixes while migrating |
| `.gdbinit` | `dot_gdbinit` | `~/.gdbinit` | apply M4 fallback fix |
| `.inputrc` | `dot_inputrc` | `~/.inputrc` | |
| `.ptconfig.toml` | `dot_ptconfig.toml` | `~/.ptconfig.toml` | |
| `.tmux.conf` | `dot_tmux.conf` | `~/.tmux.conf` | apply M9 fix |
| `.vimrc` | `dot_vimrc` | `~/.vimrc` | **decision: drop** (audit M2/M8) — recommend deletion |
| `.zshrc` | `dot_zshrc` | `~/.zshrc` | keep executable bit (`executable_dot_zshrc` — it's tracked 100755); strip omz/vendor logic |
| `.config/espanso/...` | `private_config/espanso/...` | `~/.config/espanso/...` | |
| `.vnc/config.d/Xvnc` | `dot_vnc/config.d/Xvnc` | `~/.vnc/config.d/Xvnc` | old script symlinked the whole `.vnc` dir; chezmoi manages the one real file instead (cleaner). Delete the self-recursive on-disk symlink (audit H4). |
| `zsh/.p10k.zsh` | `dot_zsh/.p10k.zsh` | `~/.zsh/.p10k.zsh` | `.zshrc` already loads `~/.zsh/.p10k.zsh`? It sources `$DOTFILES/zsh/.p10k.zsh` in places — verify and make it the standard location. Re-run `p10k configure` (audit M1). |
| `.emacs.d/` | `private_emacs.d/` | `~/.emacs.d/` | fix init.el:64 (audit M6); old repo symlinked the whole dir — chezmoi does the same via directory target. `.gitignore`'s elc-ignoring moves to the new repo `.gitignore`. |
| `.gitignore_global` | `dot_gitignore` | `~/.gitignore` | **name change is required**: `git/base.gitconfig` sets `core.excludesfile = ~/.gitignore`. The old script symlinked it as `~/.gitignore`. Keeping the filename `.gitignore_global` would collide with the chezmoi repo's own `.gitignore` semantics and confuse readers; `dot_gitignore` is the honest name. Content: keep only *global* ignores (audit M10). |
| `.gitconfig` | `dot_gitconfig` (as **template**, §2.3) | `~/.gitconfig` | |
| `os/mac/.config/ghostty/config` | `darwin_dot_config/ghostty/config` or `private_config/ghostty/config` w/ darwin guard | `~/.config/ghostty/config` | §2.4 |
| `os/mac/.config/karabiner/karabiner.json` | same pattern | `~/.config/karabiner/karabiner.json` | §2.4 |
| `os/ubuntu/.fzf.zsh` | `linux_dot_fzf_zsh` (target `~/.fzf.zsh`) | sourced from `.zshrc` | only meaningful when fzf comes from apt (audit L4); keep as linux-only |
| `iterm2/com.googlecode.iterm2.plist` | `darwin_create_Library/Application Support/iTerm2/com.googlecode.iterm2.plist` | `~/Library/Application Support/iTerm2/...` | old repo path matched nothing real; chezmoi's `create_` target fixes where it lands |
| `windows-terminal/settings.json` | `windows_dot_...` — Windows home target: `windows_create_AppData/Local/Microsoft/Windows Terminal/settings.json` | `%LOCALAPPDATA%/.../settings.json` | §3.5/§4 WSL note |
| `templates/.ssh/config` | `private_ssh/config` | `~/.ssh/config` | review `ControlMaster auto`/`ControlPersist 10m` first (audit L4) |
| `wsl/*.sh|ps1` | keep as `wsl/` (non-target dir, not applied) | — | invoked manually; optionally `create_` targets if they should land in `~/wsl` |
| `oh-my-zsh-custom/plugins/mercurial/*`, `oh-my-zsh-custom/themes/zeta.zsh-theme` | keep plain dir `oh-my-zsh-custom/`; installed by `scripts/os/*.sh` into `$ZSH_CUSTOM` after omz is cloned | `~/.oh-my-zsh/custom/...` | replaces `oh-my-zsh-custom/install.sh` (which had the same readlink/absolute-path bugs) |

### 2.2 Dropped from the repo (replaced by install-time steps)

| Path | Replacement |
|---|---|
| `oh-my-zsh/` (~26 MB, audit H1) | `scripts/` clones `ohmyzsh/ohmyzsh` into `~/.oh-my-zsh` (standard location; `.zshrc` changes `ZSH="$DOTFILES/oh-my-zsh"` → `ZSH="$HOME/.oh-my-zsh"`) |
| `fzf/0.29/` (dead, audit L4) | delete; fzf via distro/brew (package step) |
| `gdb/printers/*` (incl. `.svn` junk, audit H1) | delete (or: `scripts` clone upstream repos into `~/.gdb/printers`; `.gdbinit` gets the M4 fallback). Recommend **delete** — printers are vendored vendor code. |
| `.emacs.old`, `.emacs.d.old/`, `.tmux.conf.old` (tracked cruft, audit M1) | delete |
| `install.sh`, `install_helper.sh`, `zsh_install.sh`, `cquery_install.sh` (audit H2/H7/H8/H12) | replaced by `scripts/post-update.sh` + hooks |
| `install.bat` (broken, audit H10) | delete — see §4 WSL story |
| `utils/Makefile` + sources | keep sources; build moved to `scripts/os/build-utils.sh`, outputs land in `create_local/bin/` instead of `$DOTFILES/utils`. (If you prefer not to manage built binaries in `$HOME`, keep `utils/` as a build dir invoked by the script and drop the `PATH` entries — §2.5.) |
| `fonts/*.tar.gz` (2 × ~10 MB) | keep archives (they *are* the install payload), extracted by `scripts/os/install-fonts.sh` into `~/.local/share/fonts` (linux) / via brew/fonttool (darwin) |
| `oh-my-zsh-custom/install.sh` | logic folded into post-update script |

### 2.3 Templates

Files that should become chezmoi templates (name + `{{ ... }}` markers):

1. **`dot_gitconfig`** — the current file uses *relative* includes (`./git/base.gitconfig`)
   which only work when `~/.gitconfig` is a symlink into the repo. As a
   chezmoi-generated file the includes must be absolute:
   ```
   [include]
       path = {{ .HomeDir }}/.dotfiles/git/base.gitconfig
       path = {{ .HomeDir }}/.dotfiles/git/personal.gitconfig
   ```
   (Repo path assumption `~/.dotfiles` — or read it from a chezmoi data
   variable / `.Env.DOTFILES`.) This replaces `try_create_machine_gitconfig`
   (audit M11) and makes the 1Password gpg include explicit rather than a TODO.
2. **`dot_gdbinit`** — `DOTFILES` fallback fix (audit M4):
   `dotfiles_path = os.getenv("DOTFILES") or os.path.expanduser("~/.dotfiles")`.
3. **`dot_zshrc` / `dot_bashrc`** — replace the hand-rolled `is_platform_*`
   functions (audit M11) with `{{ if eq .OS "darwin" }}` / `{{ if eq .OS "linux" }}`
   where they exist, *or* leave the runtime `uname` checks and rely on
   OS-specific target files for the truly OS-specific parts. Recommendation:
   keep the rc files **OS-agnostic where possible** and use
   `linux_dot_…`/`darwin_dot_…` sibling targets (e.g. `darwin_dot_fzf_zsh`
   no-ops, `linux_dot_fzf_zsh` the apt snippet) rather than template
   spaghetti. Use `{{ .Hostname }}`/`{{ .Env.* }}` only for genuine
   machine-specific values (currently: none — the machine-specific bits
   (vhdx UUID, cifs credentials, audit M13/L5) should stay *outside* the repo).
4. **`private_git/base.gitconfig`** — `core.excludesfile = ~/.gitignore` stays as-is
   (works, since `dot_gitignore` → `~/.gitignore`).
5. Optional: `private_ssh/config` can use `{{ .Hostname }}` for Host-specific
   blocks if desired.

### 2.4 Per-OS strategy — pick one, consistently

Two mechanisms:

- **OS-prefixed targets** (`linux_dot_fzf_zsh`, `darwin_config/...`,
  `windows_create_AppData/...`): file-level, self-documenting, no template
  cost; best for files that *exist on one OS only* (ghostty, karabiner,
  iTerm2, Windows Terminal, ubuntu fzf snippet).
- **`{{ if eq .OS "darwin" }}`** templates: for shared files with
  small OS-specific hunks (e.g. PATH entries, font install differences).

Rule for this repo: **OS-prefixed target for whole files, template conditional
for shared files.** Then `os/`, `iterm2/`, `windows-terminal/`, `templates/`
(orphan dirs, audit L1) are retired entirely.

### 2.5 PATH strategy for helper scripts

Today `PATH` includes `$DOTFILES/bash`, `$DOTFILES/shell`, `$DOTFILES/zsh`,
`$DOTFILES/utils`. After migration those directories are chezmoi *targets*:

- Recommended: `create_local/bin/...` (real files in `~/.local/bin`, already on
  PATH in the rc files), and change `.zshrc`/`.bashrc` PATH lines to drop
  `$DOTFILES/{bash,shell,zsh,utils}`.
- Alternative: keep them as plain target dirs `dot_local/...` + `create_bin` —
  more churn. Go with `~/.local/bin`.

## 3. Migration procedure

Prereq decisions (audit items that need a call first — do these as small
commits *before* the chezmoi move so the move is mechanical):
- Editor: keep emacs, delete `.vimrc` (audit M2/M8).
- Keep `wsl/` scripts as unmanaged; delete `install.bat` (audit H10).
- Approve `templates/.ssh/config` contents (audit L4).

### Step 1 — Install chezmoi
```sh
# linux:
curl -fsSL https://chezmoi.io/get | bash -s - /usr/local/bin
# or: go install github.com/twpayne/chezmoi/v2@latest
chezmoi --version
```
(Homebrew on darwin: `brew install chezmoi`.)

### Step 2 — Point chezmoi at this repo
The repo already exists and is where we want the source tree, so **don't**
`chezmoi init` a fresh directory. Instead:
```sh
chezmoi init --source=/home/agent/.dotfiles --dest="$HOME" sdsmith
chezmoi source-path   # → /home/agent/.dotfiles  (verify)
```

### Step 3 — Rename tracked files into chezmoi layout (in git, one logical commit)
```sh
git mv .bash_profile  dot_bash_profile
git mv .bashrc        dot_bashrc
git mv .gdbinit       dot_gdbinit
git mv .inputrc       dot_inputrc
git mv .ptconfig.toml dot_ptconfig.toml
git mv .tmux.conf     dot_tmux.conf
git mv .zshrc         dot_zshrc
git mv .gitconfig     dot_gitconfig
git mv .gitignore_global dot_gitignore
git mv .config        private_config
git mv .emacs.d       private_emacs.d
git mv .vnc           dot_vnc
git mv templates/.ssh/config private_ssh/config
git mv zsh/.p10k.zsh  dot_zsh/.p10k.zsh
git mv oh-my-zsh-custom oh-my-zsh-custom   # stays plain (installed by script)
git mv windows-terminal/settings.json windows_create_AppData/Local/Microsoft/Windows\ Terminal/settings.json
git mv os/mac/.config/ghostty/config darwin_dot_config/ghostty/config
git mv os/mac/.config/karabiner/karabiner.json darwin_dot_config/karabiner/karabiner.json
git mv os/ubuntu/.fzf.zsh linux_dot_fzf_zsh
git mv iterm2/com.googlecode.iterm2.plist darwin_create_Library/Application\ Support/iTerm2/com.googlecode.iterm2.plist
```
Helper scripts → `create_local/bin/`:
```sh
mkdir -p create_local/bin
git mv bash/dates bash/git_sync_fork bash/gt_diff_stack_layers \
         bash/register_clang_version.sh bash/run_remote \
         shell/find_linker_symbol shell/rerun \
         zsh/check_cpu zsh/kp zsh/truncate_file utils/shelley-move-repo \
         create_local/bin/
```
Then delete (audit cleanup, separate commit):
```sh
git rm -r oh-my-zsh fzf gdb .emacs.old .emacs.d.old .tmux.conf.old
git rm install.sh install_helper.sh zsh_install.sh install.bat cquery_install.sh
git rm oh-my-zsh-custom/install.sh
```
`utils/` (C sources + Makefile + install_google_benchmark.sh + setup_pyre.sh)
→ keep as `utils/`, built by `scripts/os/build-utils.sh` (outputs to
`~/.local/bin`).

**Important**: `chezmoi add`/`import` is not needed for these moves — we rename
*inside* the source tree, which is exactly what chezmoi expects. Use
`chezmoi import` only for anything new you want to adopt *from $HOME*.

### Step 4 — Neutralize old $HOME state, then verify
```sh
# The old install left $HOME symlinks pointing INTO /home/agent/.dotfiles.
# Remove the ones about to be re-created (chezmoi apply will replace them):
rm "$HOME/.bashrc" "$HOME/.zshrc" "$HOME/.bash_profile" "$HOME/.tmux.conf" \
   "$HOME/.gdbinit" "$HOME/.vimrc" "$HOME/.inputrc" "$HOME/.ptconfig.toml" \
   "$HOME/.gitignore" "$HOME/.gitconfig" "$HOME/.vnc" \
   "$HOME/.emacs.d" "$HOME/.config/espanso" \
   "$HOME/.zsh/.p10k.zsh" 2>/dev/null
# Also delete the self-recursive on-disk links (audit H4):
rm .emacs.d/.emacs.d .vnc/.vnc   # (on-disk only, not in git)
```
Then:
```sh
chezmoi diff          # review every target change before applying
chezmoi apply -n      # dry run: shows which symlinks will be created
chezmoi apply
chezmoi list          # sanity: all expected targets present
```
On this machine the end state: `$HOME/*.symlinks → /home/agent/.dotfiles/dot_*`,
identical to before, but managed.

### Step 5 — Scripts + hooks
Create `scripts/post-update.sh` (set -euo pipefail, idempotent):
```sh
# - clone ohmyzsh into ~/.oh-my-zsh if missing (--unattended --keep-zshrc)
# - clone zsh-syntax-highlighting, zsh-completions, powerlevel10k into $ZSH_CUSTOM
# - install oh-my-zsh-custom plugins/themes into $ZSH_CUSTOM (symlinks OK —
#   the old script did this; the readlink bug is gone)
# - clone tpm; tmux run-shell install_plugins (guard: only if tmux server not running, or use 'tmux run-shell')
# - install fonts (linux: extract to ~/.local/share/fonts; darwin: brew/fonttools path)
# - build utils/ → ~/.local/bin
# - OS dispatch:
#     case "$(uname -s)" in
#       Darwin) scripts/os/darwin.sh ;;   # brew packages, ghostty/karabiner already applied
#       Linux)  scripts/os/linux.sh ;;    # apt: fzf emacs tmux make; powerline fonts via p10k config
#     esac
# - p10k: ensure ~/.cache/p10k-instant-prompt; prompt user to run 'p10k configure' once
```
Hook wiring — in the source repo, `.config/chezmoi.toml`:
```toml
[exec]
  postUpdate = ["scripts/post-update.sh"]
  postApply  = ["scripts/post-update.sh"]
```
(`postUpdate` covers fresh `chezmoi update` clones; `postApply` keeps things in
sync after plain `apply`. Make the script cheap/idempotent so postApply on
every apply is acceptable; or split into `postApply` = fast checks only.)
Also `chezmoi.toml`:
```toml
[cache]
  dir = ...  # default fine
[format]
  # keep .gitignore rules; chezmoi reads repo .gitignore for add
```
Note: chezmoi **respects the repo's `.gitignore`** when you `chezmoi add` —
the old `.gitignore` (which ignored `/.emacs.d/*`, `/oh-my-zsh`, etc.) must be
rewritten for the new layout *before* adding files, or `chezmoi add` will
silently skip content. New `.gitignore`:
```
*.swp
*~
*.elc
*.pyc
.DS_Store
__pycache__/
/utils/in_hg
/utils/benchmark
/agents/.agents.local/   # (see gotchas)
```
(Delete all dead entries; `/install_cache`, `/oh-my-zsh`, `.emacs.d.old`
rules go away with the directories. Repo-local vs global split per audit M10.)
Add `.gitattributes`:
```
* text=auto eol=lf
*.tar.gz binary
*.ps1 text eol=crlf
*.bat text eol=crlf
```

### Step 6 — Verification checklist
```sh
chezmoi diff            # empty after apply (on a clean state)
chezmoi apply -n        # no-ops
chezmoi list | wc -l    # matches expected target count
git status              # only intended renames/deletions
# fresh-clone test (the real test):
git clone <repo> /tmp/fresh-dotfiles
chezmoi init --source=/tmp/fresh-dotfiles --dest="$HOME" sdsmith
chezmoi update          # runs postUpdate hook; verify omz, plugins, fonts, utils
```
Also: `bash -lc 'echo $EDITOR'` / `zsh -lc` startup clean (audit H5 should be
gone), tmux loads, `emacs --batch -l ~/.emacs.d/init.el` (audit M6).

## 4. Gotchas specific to this repo

1. **`$HOME` symlinks currently point *into the source repo*** (old installer
   behavior, e.g. `~/.bashrc → /home/agent/.dotfiles/.bashrc`). During
   migration the repo filenames change (`.bashrc` → `dot_bashrc`), so every
   old home symlink dangles **in the middle of the migration** until step 4
   runs. Order matters: do the rename commit and `chezmoi apply` in the same
   sitting, not two days apart.
2. **Self-recursive links** `.emacs.d/.emacs.d → repo/.emacs.d` and
   `.vnc/.vnc → repo/.vnc` (audit H4): any tool that walks the repo tree
   (`chezmoi add .`, `find`, backups) will loop or double-see files. Delete
   them *before* any bulk `chezmoi add`.
3. **`core.excludesfile = ~/.gitignore`** (in `git/base.gitconfig`) means
   `dot_gitignore`'s content applies to *every* repo — including the chezmoi
   repo itself. If you put `/oh-my-zsh`-style rules there to protect the
   source tree, you'd be globally polluting ignores. Keep global file
   generic; repo-specific rules live in the repo's own `.gitignore`, which
   chezmoi uses for `chezmoi add`.
4. **Tracked agent-tool dirs** (`agents/`, `.agents.local/` (ignored),
   `AGENTS.local.md`/`CONTEXT.local.md`): these are *tooling*, not dotfiles,
   and shouldn't be applied to every machine's `$HOME` as if they were
   settings. Options: (a) keep in repo, don't make them targets, and have
   `scripts/post-update.sh` symlink `~/agents → $DOTFILES/agents` (mirrors the
   old `DOTFILES` layout the tooling expects); (b) move to a separate repo.
   Recommended (a) — minimal change. Note `agents/skills/*/task-tracker-local.md`
   is tracked while `*.local.md` is ignored — reconcile the ignore rule
   (audit M3) when rewriting `.gitignore`.
5. **Windows/WSL path**: chezmoi on a WSL distro manages the **Linux**
   `$HOME` (`~/` in the distro). The `windows_*` targets only apply when
   chezmoi itself runs on native Windows (chezmoi's Windows home is
   `C:\Users\<you>`). There is no clean "manage Windows files from WSL" —
   so: run chezmoi in WSL for everything Linux-side; for the Windows
   Terminal settings.json, either (i) keep a *second* tiny native-Windows
   chezmoi state (overkill), or (ii) ship `windows_create_...` target in the
   same repo for the rare native-Windows machine, and otherwise treat
   `windows-terminal/settings.json` as documentation + manual copy, and drop
   `install.bat` (audit H10 says it's broken anyway). The `wsl/*.ps1` scripts
   can be *invoked* from WSL (`wsl.exe`, or from a Windows host into the
   distro's filesystem) — they're scripts, not dotfiles.
6. **oh-my-zsh as external dep**: after un-vendoring, `.zshrc` must stop
   referencing `$DOTFILES/oh-my-zsh` (lines 39, 470, 337-era) and use
   `~/.oh-my-zsh`; the post-update hook owns the clone. `p10k configure`
   output goes to `~/.cache/p10k-instant-prompt-*.zsh` (already XDG-based,
   fine); the checked-in `zsh/.p10k.zsh` (audit M1, stale 2020) moves to
   `dot_zsh/.p10k.zsh` and should be regenerated before shipping.
7. **Permissions**: chezmoi applies targets with your **umask**, not the
   repo's stored mode — fresh clones previously gave `644`/`755` (audit H13),
   which is actually *more* correct than the hand installer. `dot_zshrc` is
   100755 in git; use `executable_dot_zshrc` (or `chezmoi add --executable`)
   to preserve the exec bit in the managed state. Nothing in the repo
   depends on `600`-ness of configs (audit H13 confirms no secrets), so
   umask-derived modes are safe; if you want strict `600`, use
   `chezmoi chmod 600 dot_gitconfig dot_gdbinit ...` in post-update.
8. **`.gitignore` semantics during `chezmoi add`**: as above — rewrite
   `.gitignore` first; the old file's `!/.emacs.d/*.el` negation dance is
   unnecessary with `private_emacs.d/` (just ignore `*.elc` globally).
9. **`templates/` is an orphan** (audit L1) and the name collides conceptually
   with chezmoi templating — it *isn't* a chezmoi template dir; chezmoi
   templates are ordinary files with `{{ }}` syntax, no special directory.
10. **`chsh -s zsh`** (in old `zsh_install.sh`): chezmoi does *not* change the
    login shell. Decide: put `chsh` in `scripts/os/linux.sh` once (it's
    interactive-ish; guard it), or document it in the README. Don't do it in
    a hook that runs non-interactively — it can hang on password prompt.
11. **`exec env zsh -l`** in old installer (audit L3) — gone with the script;
    nothing to do, just don't re-add.
12. **Git remote/`chezmoi update`**: chezmoi's `update` pulls the *source* repo
    via git. If the repo's default branch is `chezmoi` (it is, currently),
    fresh machines will pull `chezmoi` — decide whether to rename the branch
    to `main` for the post-migration world (recommend: yes, once migrated),
    or set `chezmoi init`'s ref. Also `git/pull.rebase = true` in
    `personal.gitconfig` only affects `$HOME/.gitconfig`-scoped repos, not the
    source repo's own checkout — the source checkout uses the repo's own
    config; no conflict, but keep in mind `chezmoi update` runs `git pull`.

## 5. Proposed changes (ordered, actionable)

Pre-migration cleanup commits (each independently reviewable):
1. Fix `.emacs.d/init.el:64` broken string (audit M6).
2. Delete tracked cruft: `.emacs.old`, `.emacs.d.old/`, `.tmux.conf.old`;
   delete on-disk `install_cache/`; delete self-recursive symlinks
   `.emacs.d/.emacs.d`, `.vnc/.vnc` (audit H4/M1).
3. Delete vendored third-party trees: `oh-my-zsh/`, `fzf/0.29/`, `gdb/printers/`
   (audit H1); delete dead `.gitignore` entries pointing at them.
4. Delete dead/buggy installers: `install.sh`, `install_helper.sh`,
   `zsh_install.sh`, `install.bat`, `cquery_install.sh`,
   `oh-my-zsh-custom/install.sh` (audit H2/H7/H8/H10/H12) — *after* step 6
   exists (or in the same PR as it).
5. Content fixes in rc files that survive: `.bashrc` (`local` bug H5, alias→
   functions H11, interactive guard M5, `EDITOR` M2, drop `$DOTFILES/utils`
   PATH entry), `.zshrc` (`_fzf_setup_raspbian` H6, `ZSH` path →
   `~/.oh-my-zsh`, plugin sources point to `$ZSH_CUSTOM`, drop WSL1 block),
   `.tmux.conf` (`-s` → `-g` M9), `.gdbinit` (`DOTFILES` fallback M4),
   `.vimrc` — delete if emacs-wins decision holds (M2/M8).
6. Add `.gitattributes`.
7. **The chezmoi move**:
   a. `chezmoi init --source=$PWD --dest=$HOME sdsmith`; add
      `.config/chezmoi.toml` (hooks) — commit.
   b. `git mv` renames per §2.1 + §3 step 3 — one commit: "convert to
      chezmoi layout".
   c. Rewrite `.gitignore` for new layout (drop dead rules; move repo rules
      out of `.gitignore_global` → `dot_gitignore` keeps only truly-global
      entries; reconcile `*.local.md` — audit M10/M3).
   d. Template-ize `dot_gitconfig` (absolute includes, §2.3); fix
      `dot_gitignore` target name semantics.
   e. Move helper scripts to `create_local/bin/`; move `wsl/` stays;
      retire `os/`, `iterm2/`, `windows-terminal/`, `templates/` via the
      OS-prefixed targets (§2.4) — including reviewing
      `templates/.ssh/config` first.
   f. Write `scripts/post-update.sh` + `scripts/os/{darwin,linux}.sh` +
      `install-fonts.sh` + `build-utils.sh` (consolidates all of
      `install.sh`/`zsh_install.sh` logic, with `set -euo pipefail`, OS
      dispatch, idempotency; audit M11).
   g. `chezmoi diff` → `chezmoi apply`; remove the dangling `$HOME` symlinks
      first (§3 step 4); verify with `chezmoi list`, `chezmoi apply -n`,
      shell startups, emacs batch load, tmux load.
   h. Fresh-clone test on a scratch dir / second machine (§3 step 6).
8. Post-migration: update `README.md` (commands: `chezmoi init`/`chezmoi
   apply`/`chezmoi update`, omz note, WSL/Windows story, p10k configure,
   chsh, 1Password signing opt-in — audit M12); rename branch to `main`
   (optional, §4.12); decide `.agents.local`/`agents/` handling (§4.4) and
   implement the `~/agents` symlink in the hook.

Rollback: every step is a git commit on `chezmoi` branch; worst case `git
reset --hard` back to pre-move state and re-create home symlinks from the old
`install_helper.sh` (which still works, per audit).

