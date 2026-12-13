# 1: SSH access is a non-blocking pre-condition for tmux plugin install

Date: 2026-12-12

## Status

Accepted

## Context

The install-time hook (`scripts/post-update.sh`) clones third-party code.
Only the tmux plugin step (tpm) requires SSH to GitHub: tpm rewrites
`@plugin 'org/repo'` lines to ssh-style `github:org/repo.git` URLs. Every
other clone (oh-my-zsh, powerlevel10k, zsh-syntax-highlighting,
zsh-completions, tpm itself) works over HTTPS.

Fresh machines arrive in one of two postures (see CONTEXT.local.md):

1. **Agent-forwarded key** — a sandbox forwards a host ssh-agent holding a
   GitHub key; no key lives on the machine.
2. **Machine key** — the machine generates its own key, registered with
   GitHub, before chezmoi runs.

In neither posture is the private key part of the dotfiles repo: keys are
per-machine, untracked, and never committed.

An earlier implementation (task 14) worked around missing SSH by having the
hook write a per-user `~/.config/git/config` containing an `insteadOf`
rewrite from `github:` to `https://github.com/`. That silently created a
user-level git config outside the repo, visible in no `chezmoi diff`, that
would persist and apply to all of the user's git operations.

## Decision

- The hook probes GitHub SSH with
  `ssh -o BatchMode=yes -o ConnectTimeout=10 -T git@github.com`, run only
  when a tmux plugin is actually missing.
- If the probe fails, the hook **skips only the tmux plugin step** and
  prints a message naming both fixes (forward an ssh-agent, or register a
  machine key). It never aborts the rest of the install, and never writes
  any git URL-rewrite config.
- The step is create-if-absent, so a later `chezmoi apply` or
  `chezmoi update` re-runs the hook and completes the tmux step alone once
  access exists. The normal chezmoi lifecycle self-heals; there is no
  manual re-run step.
- The task-14 `~/.config/git/config` seeding is removed.

## Consequences

- A machine without GitHub SSH ends a setup run with everything configured
  except tmux plugins; the skip is loud and the tmux.conf `@plugin` lines
  are inert until access exists.
- The dotfiles repo remains the single source of user-managed git config
  (`dot_gitconfig`); no install-time side effect writes git config.
