# SSH access for install-time clones

Decision (grill, 2026-12-12): the private SSH key is **per-machine, never committed**
to the dotfiles repo. Two bootstrap postures:

1. **Agent-forwarded key** — sandbox forwards a host ssh-agent with a GitHub key
   (this machine). No key lives on the machine; `ssh git@github.com` works via the agent.
2. **Machine key** — a fresh machine generates a new key before chezmoi runs;
   the key stays untracked, only `~/.ssh/config` is repo-managed.

Implication under review: if SSH access to GitHub is a *pre-condition* (present by the
time the post-update hook runs), then tpm's ssh-style `github:org/repo.git` URLs work
as-is and the hook does **not** need to seed `~/.config/git/config` with an `insteadOf`
https rewrite. That removes the task-14 side-effect of writing a user-level git config.

Decision (Q2/Q3): the hook **skips the tpm step** when GitHub SSH access is
unavailable, with a loud message naming both fixes (forward an ssh-agent, or
register a machine key). All other clone steps stay HTTPS. The step is
create-if-absent, so a later `chezmoi apply`/`chezmoi update` completes tpm
alone once access exists — the normal chezmoi lifecycle self-heals; no manual
re-run of a script.

Consequence: the task-14 git-config seeding (write `~/.config/git/config`
`insteadOf` rewrite) is deleted entirely.
