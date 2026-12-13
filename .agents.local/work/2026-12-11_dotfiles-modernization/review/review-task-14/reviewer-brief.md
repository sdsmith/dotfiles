# Reviewer brief — task 14

## Thesis

oh-my-zsh and its community/custom plugins move out of the repo into install-time
work wired into task 13's post-update hook. `scripts/os/{linux,darwin}.sh` call
new create-if-absent helpers in `scripts/os/lib.sh`: the unattended oh-my-zsh
installer (`--keep-zshrc`, HOME pointed at the install root), shallow clones of
zsh-syntax-highlighting / zsh-completions / powerlevel10k into
`<INSTALL_ROOT>/.oh-my-zsh/custom/plugins/`, symlinks of the repo's
`oh-my-zsh-custom/plugins|themes` into `$ZSH_CUSTOM` (folding in the deleted
`oh-my-zsh-custom/install.sh`), and tpm clone + `bin/install_plugins` with a
per-plugin-dir guard. `executable_dot_zshrc.tmpl` now points `ZSH` at
`$HOME/.oh-my-zsh` and sources syntax-highlighting from `$ZSH_CUSTOM`.

## Invariants a fresh reviewer cannot re-derive from code

- Every step must be idempotent (create-if-absent); the hook runs on every
  `chezmoi apply`/`update`, so a second run must be a strict no-op.
- The hook runs with HOME/install root overridable ($1 / $DOTFILES_HOME) for
  temp-home testing; nothing may target the real $HOME (task 11 is the HITL
  landing on this machine and is deliberately not done).
- The oh-my-zsh installer only honors HOME (no dest argument), hence the
  `HOME="$INSTALL_ROOT"` prefix — this is why the installer is correct only
  when INSTALL_ROOT is the effective home.
- `install_tpm` seeds `<INSTALL_ROOT>/.tmux.conf` from the repo's
  `dot_tmux.conf` because the hook may run before chezmoi targets land. It
  never writes any git config (the earlier `~/.config/git/config` seeding was
  removed per ADR 0001, see below).
- `dot_tmux.conf` had pre-existing `tmux/plugins` typos fixed (tpm cannot
  resolve those URLs); the seeded conf therefore carries the fixed URLs.
- Failed clones must abort loudly (set -euo pipefail); no `|| true` swallowing.
  The one exception: the GitHub SSH probe in `install_tpm` (ADR 0001).
- The vendored `oh-my-zsh/` tree was already deleted during task 11 prep
  (0 tracked files), so "git rm -r oh-my-zsh" was a no-op in this task.
- ADR 0001 (recorded in `.agents.local/adr/`): SSH access is a non-blocking
  pre-condition for the tmux plugin step. `install_tpm` probes GitHub SSH
  only when a plugin is actually missing; on probe failure it skips only
  that step (loud message naming both fixes: forward an ssh-agent, or
  register a machine key), the hook still exits 0, and the create-if-absent
  step self-heals on the next `chezmoi apply`/`update`. The implement stage's
  `~/.config/git/config` insteadOf seeding was rejected by the user and
  removed in the fix commit (`423bedc`) — review that state.

## Fix-stage verification (post-rework)

- AGENTS.md suite + shellcheck: pass (post-fix).
- Probe-fail simulation (fake failing `ssh` on PATH, clean temp home):
  hook exits 0, only the tmux plugin step is skipped, no `.config/git/config`
  created, everything else installed.
- Self-heal re-run (probe passing, tpm clones served locally): tmux plugins
  installed, tree diff shows only the three plugin dirs added.
- Idempotency re-run: all steps "skip existing", tree diff empty.

## Facts already verified

- Test command (AGENTS.md): `bash -n dot_bashrc.tmpl && zsh -n executable_dot_zshrc.tmpl && chezmoi diff` — pass.
- `shellcheck` clean on scripts/post-update.sh and scripts/os/*.sh.
- `bash scripts/os/linux.sh /tmp/t14home` on a clean temp home: produces
  ~/.oh-my-zsh, the three community plugins, mercurial plugin + zeta theme
  (symlinks resolving into the repo), tpm + the three tmux plugins. Second
  run: all steps print "skip existing" / "already installed", tree diff empty.
- `bash scripts/post-update.sh /tmp/t14home2` (AC entry point) clean temp
  home: exit 0, all nine expected paths present; rerun exit 0.
- "zsh starts with p10k on this machine" AC deferred to task 11 (live landing).
