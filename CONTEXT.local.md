# CONTEXT.local.md

Glossary for the dotfiles repo (see .agents.local/ for session notes and ADRs).

## Glossary

- **Machine files**: per-machine dotfile overrides stored in `~/.dotfiles.machine/`,
  untracked and machine-local, that shadow the shared dotfiles for the files they
  contain.
- **Provisioner**: an ansible play and host wrapper under `provision/ansible/` that
  creates a fresh sbx sandbox and installs a stack (dotfiles plus the Shelley
  service) into it.
- **Agent-forwarded key**: the sandbox posture where no key lives on the machine;
  GitHub SSH access comes from a host ssh-agent forwarded into the sandbox.
- **Machine key**: a private SSH key generated on and for a single machine, kept
  untracked and never committed to the dotfiles repo.
