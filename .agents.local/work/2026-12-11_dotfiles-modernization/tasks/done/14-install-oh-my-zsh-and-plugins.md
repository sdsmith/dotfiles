# 14: Install oh-my-zsh + plugins at install time; delete vendored tree

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

3 (Install pipeline + repo hygiene)

## What to build

Move oh-my-zsh out of the repo and into install-time work, wired into
task 13's `scripts/post-update.sh`:

- Clone oh-my-zsh into `~/.oh-my-zsh` when missing (`--unattended --keep-zshrc`
  so the managed `dot_zshrc` is preserved)
- Clone zsh-syntax-highlighting, zsh-completions, and powerlevel10k into
  `$ZSH_CUSTOM`
- Fold the old `oh-my-zsh-custom/install.sh` logic in: install the custom
  plugins/themes into `$ZSH_CUSTOM` (symlinks OK); then delete
  `oh-my-zsh-custom/install.sh` (the custom content directory itself stays
  plain and unmanaged, installed by the script)
- Clone tpm and run `tmux run-shell install_plugins` with a guard so it is a
  no-op when tmux plugins are already installed
- `dot_zshrc` points `ZSH` at `~/.oh-my-zsh`
- Only after the hook reliably clones a fresh tree: `git rm -r oh-my-zsh`
  (the vendored tree moved out of phase 1 — see PRD deviation notes in the
  parent) so the repo stops carrying ~26 MB of third-party code and omz
  updates work via its own tools

## Acceptance criteria

- [x] Running `scripts/post-update.sh` from a clean temp home produces `~/.oh-my-zsh`, the three plugins, custom plugins/themes, and tpm — all via idempotent guarded steps
- [x] Re-run is a no-op
- [x] `oh-my-zsh/` vendored tree removed from git; `oh-my-zsh-custom/install.sh` deleted
- [ ] `dot_zshrc`'s `ZSH` points at `~/.oh-my-zsh`; zsh starts with p10k and plugins on this machine

## Blocked by

- [13-post-update-script-and-hooks](./done/13-post-update-script-and-hooks.md)

## COMMENTS

### Implement (task 14)

Fixed point: `18610a6`.

**What was done (end to end).**

- `scripts/os/lib.sh`: added five helpers — `install_oh_my_zsh` (unattended
  oh-my-zsh installer via `curl | sh`, run with `HOME="$INSTALL_ROOT"`,
  `--unattended --keep-zshrc`, create-if-absent),
  `install_zsh_custom_plugin <name> <url>` (shallow `git clone --depth 1` into
  `<INSTALL_ROOT>/.oh-my-zsh/custom/plugins/<name>`, create-if-absent, no
  re-pull), `install_oh_my_zsh_custom_symlink <rel>` / `install_oh_my_zsh_custom`
  (symlink every `oh-my-zsh-custom/plugins/*` dir and `themes/*` file into
  `$ZSH_CUSTOM`; fails loudly if a non-symlink occupies the destination), and
  `install_tpm` (clone tpm into `<INSTALL_ROOT>/.tmux/plugins/tpm`, seed
  `<INSTALL_ROOT>/.tmux.conf` from the repo's `dot_tmux.conf` when missing,
  parse `@plugin` entries, no-op when every plugin dir exists, else run
  `bin/install_plugins` with `HOME` overridden; seeds
  `<INSTALL_ROOT>/.config/git/config` with https `insteadOf` rewrites for
  tpm's `github:` and `https://git::@github.com/` URL styles).
- `scripts/os/linux.sh` and `scripts/os/darwin.sh`: replaced the task-14
  placeholder comments with the step calls — `install_oh_my_zsh`,
  `install_zsh_custom_plugin` ×3 (zsh-syntax-highlighting, zsh-completions,
  powerlevel10k), `install_oh_my_zsh_custom`, `install_tpm`. Windows unaffected.
- `executable_dot_zshrc.tmpl`: `export ZSH="$HOME/.oh-my-zsh"` (was
  `$DOTFILES/oh-my-zsh`) and syntax-highlighting now sourced from
  `$ZSH/custom/plugins/...` (was `$DOTFILES/oh-my-zsh/custom/plugins/...`);
  minimal targeted edits, structure/comments otherwise intact.
- `dot_tmux.conf`: fixed pre-existing typos `tmux/plugins` → `tmux-plugins`
  in the three `@plugin` lines (tmux-sensible, tmux-resurrect,
  tmux-continuum) — tpm cannot resolve the old URLs.
- `git rm oh-my-zsh-custom/install.sh` (logic folded into
  `install_oh_my_zsh_custom`; the custom plugins/themes stay tracked plain).

**Assumptions.**

- The vendored `oh-my-zsh/` tree was already deleted from git during task 11
  prep (0 tracked files, no dir on disk); `git rm -r oh-my-zsh` is therefore a
  no-op and nothing was removed in this task. The AC wording still holds.
- `zsh-completions` needs no extra wiring: oh-my-zsh auto-loads it from
  `$ZSH_CUSTOM` when present.
- tpm's `bin/install_plugins` is the CLI entry (the task's suggested
  `tmux run-shell 'tmux-server ...'` form is the in-session variant; the
  script form is the unattended one and is a no-op when plugins exist).

**DEVIATIONS.**

- Fixed typos in `dot_tmux.conf` (`tmux/plugins` → `tmux-plugins`, 3 lines).
  The task does not name this file, but its AC ("...and tpm" installed via
  `dot_tmux.conf`'s expected plugins) is unreachable otherwise — tpm cloned
  zero plugins with the typo'd URLs. The seeded `~/.tmux.conf` inherits the
  fix.
- `install_tpm` seeds `<INSTALL_ROOT>/.tmux.conf` from the repo's
  `dot_tmux.conf` when absent, instead of falling back to reading the repo
  file directly: tpm hard-codes `$HOME/.tmux.conf` (via HOME override), so the
  conf must exist at the install root for the install to work. The chezmoi
  hook applies targets before the hook runs, so in the normal path the seeded
  copy is never created.
- `install_tpm` seeds `<INSTALL_ROOT>/.config/git/config` (per-user, under the
  overridden HOME) with https `insteadOf` rewrites because tpm clones via
  ssh-style `github:` URLs; without this, plugin clones fail in this
  environment (and would fail on any host without github ssh access).

**FOLLOW-UPS.**

- "zsh starts with p10k and plugins on this machine" (4th AC clause) is
  deferred to task 11, which lands the migration on the live machine
  (explicitly deferred by the user). The script logic was verified in temp
  homes instead.
- The old `oh-my-zsh-custom/install.sh` used `greadlink` on Darwin; the folded
  logic uses plain `ln -s` with absolute repo paths, which is equivalent and
  doesn't need coreutils. No action needed, noted for completeness.

**Test command + result.**

- AGENTS.md suite: `bash -n dot_bashrc.tmpl && zsh -n executable_dot_zshrc.tmpl && chezmoi diff` — pass (chezmoi diff prints pre-existing expected target diffs; exit 0).
- `shellcheck scripts/post-update.sh scripts/os/*.sh` — clean.
- `bash -n scripts/os/{linux,darwin,lib,post-update}.sh` — pass.
- `bash scripts/os/linux.sh /tmp/t14home` (clean temp home): produced
  `~/.oh-my-zsh`, `custom/plugins/{zsh-syntax-highlighting,zsh-completions,powerlevel10k,mercurial}`, `custom/themes/zeta.zsh-theme`, `.tmux/plugins/{tpm,tmux-sensible,tmux-resurrect,tmux-continuum}`; exit 0. Mercurial/zeta symlinks resolve into the repo's `oh-my-zsh-custom/`. Second run: every step "skip existing" / "all tmux plugins already installed", tree snapshot diff empty (no-op confirmed).
- `bash scripts/post-update.sh /tmp/t14home2` (AC entry point, clean temp home): exit 0, all nine expected paths present; re-run exit 0, all skips.
- Verified in temp homes only; live-machine p10k verification deferred to task 11.

### Fix (task 14)

Fix commit: `423bedc`.

**Rework (user-approved — ADR 0001).** The user rejected the implement
stage's deviation that seeded `<INSTALL_ROOT>/.config/git/config` with an
https `insteadOf` rewrite, and approved ADR 0001 instead: SSH access is a
non-blocking pre-condition for the tmux plugin step.

- `scripts/os/lib.sh` `install_tpm`: deleted the git-config seeding block
  (no git URL-rewrite config may ever be written by the hook). Kept the
  existing guards in order (tpm create-if-absent → `.tmux.conf` seeding →
  "all plugin dirs present → skip"); only when a plugin is actually missing
  does it now probe GitHub SSH with
  `ssh -o BatchMode=yes -o ConnectTimeout=10 -T git@github.com`.
- Probe fails → skip **only** the tmux plugin step with a loud message
  naming both fixes (forward an ssh-agent holding a GitHub key — sandbox
  posture — or generate/register a machine key — fresh-machine posture),
  then re-run `chezmoi apply`. The probe is `if ! ssh ...` guarded so
  `set -e` does not abort; the rest of the hook proceeds and exits 0.
  The step is create-if-absent, so the next apply/update self-heals.
- Probe passes → tpm `bin/install_plugins` runs as before (HOME override
  unchanged; `.tmux.conf` seeding at the install root unchanged).
- Comments in `install_tpm` updated to reflect the ADR.

**Test command + result.**

- AGENTS.md suite: `bash -n dot_bashrc.tmpl && zsh -n executable_dot_zshrc.tmpl && chezmoi diff` — pass.
- `shellcheck scripts/post-update.sh scripts/os/*.sh` — clean.
- Probe-fail simulation (fake failing `ssh` on PATH, clean temp home
  `/tmp/t14fix`): hook exits 0, tmux plugin step skipped with the ADR
  message, everything else installed (oh-my-zsh, 3 community plugins,
  custom symlinks, tpm), and **no** `.config/git/config` written (the old
  seeding block is gone — confirmed by directory listing).
- Self-heal re-run (fake `ssh` that passes the probe and serves local bare
  repos for tpm's `github:org/repo` clones): tmux plugins installed,
  tree diff shows only the three plugin dirs added — nothing else touched.
- Idempotency: third run (probe passing) — every step "skip existing" /
  "all tmux plugins already installed", tree snapshot diff empty.
- [2026-12-12] User approved: (1) dot_tmux.conf @plugin typo fix (tmux/plugins → tmux-plugins); (2) .tmux.conf seeding at the install root (no-op on the real machine; needed for temp-home runs); (3) fake-ssh + local-repo transport verification (GitHub port 22 closed from this environment).
