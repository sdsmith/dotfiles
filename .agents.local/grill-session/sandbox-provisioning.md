# Sandbox provisioning design (grill session)

Goal: ansible play (+ host wrapper) that creates a fresh sbx sandbox and sets it up
to match the current sandbox: dotfiles (~/.dotfiles) + Shelley (custom build) under
supervisord. One-command bring-up from the host.

## Settled decisions

- Scope: fresh-sandbox provisioning; idempotent-ish but optimized for cold start.
  Never touches an existing shelley.db's provider rows; model providers are added
  manually by the user in the Shelley UI.
- Shelley source: https://github.com/sdsmith/shelley branch `custom` (externally
  maintained; another session updates it; this work makes no changes to that repo).
- Control node: the host. A host-side wrapper (run.sh) does the sbx lifecycle, then
  execs into the sandbox; the play itself targets localhost inside the container.
- sbx lifecycle (docker docs CLI reference):
  - create: `sbx create --name shelley --publish 17777:17777 shell` (no workspace
    mount; no template flag).
  - reuse: if a sandbox named `shelley` exists, skip create and proceed.
  - exec: `sbx exec shelley <cmd>` (command's exit status; sandbox started first if
    stopped).
  - state: `sbx ls --format json` / `sbx inspect --format json`.
  - readiness: poll `sbx exec shelley true` (~60s) after create.
- Play location: ~/.dotfiles, `provision/ansible/shelley-sandbox/` subdir (run.sh,
  site.yml, templates/). Dotfiles origin must be current (user pushes 77d4f03
  themselves). Path nests under provision/ansible so future provisioners (other
  machines, other stacks) sit as siblings.
- Dotfiles: play codifies install.sh steps directly: apt prerequisite packages,
  pt from GitHub release, symlinks, TPM clone, fonts, utils build.
- Machine files (.bashrc, .bash_profile): created by the default sandbox container's
  sandbox-persistent.sh hook, NOT by the provisioner. install.sh is verified NOT to
  overwrite them: create_symlink (install_helper.sh) refuses to replace an existing
  regular file (prints a WARNING, returns 1, leaves the file intact); install.sh's
  symlink list doesn't include .bash_profile at all. The play must not treat that
  WARNING as a failure.
- shelley service: /etc/supervisor/conf.d/shelley.conf (program runs
  /usr/local/bin/shelley -db ~/.config/shelley/shelley.db serve -port 17777, user
  agent, autostart+autorestart, logs /var/log/shelley.{out,err}); boot guard written
  to /etc/sandbox-persistent.sh (sudo -n supervisorctl status || start supervisord,
  silent no-op when up). /etc/sandbox-persistent.sh is a DHI-image hook sourced by
  /etc/bash.bashrc, /etc/profile.d, and ~/.bashrc (BASH_ENV for non-interactive bash).
- Build deps NOT in the base image (dpkg dates: image layer Nov 28; golang+compiler
  chain Dec 1; git Dec 5; sqlite3 Dec 6; supervisor Dec 10): play apt-installs its
  own idempotent list: golang-go, git, jq, curl, python3, sqlite3, supervisor,
  ansible-core, plus dotfiles prereqs (xclip, fzf, make, emacs…).
- Shelley build: full (tagged) clone --branch custom into
  ~/.config/shelley/shelley-customization (canonical path build-custom warns about),
  `make build-custom` (exe-scroll fetch + ui build via scripts/with-node, which
  self-installs pinned mise/node/pnpm — no system deps), install bin/shelley to
  /usr/local/bin/shelley. No test gates in the play.
- Ansible in the sandbox: `apt install ansible-core`.
- User/sudo: play ensures (idempotently) an `agent` user (uid 1000, home
  /home/agent, bash shell), the sudo package, and a NOPASSWD sudoers drop-in for
  agent.
- Verification: final tasks assert supervisorctl shows shelley RUNNING and
  `curl http://localhost:17777/version-check` returns customized true with
  -custom.<sha>; run.sh prints summary + http://localhost:17777. Idempotent: if the
  running version matches the built one, skip install/restart; else replace binary +
  supervisorctl restart shelley.
- Task execution: play connects as agent; system-scoped tasks carry `become: yes`
  (sudo -n, passwordless); user-scoped tasks run plain as agent.
- XDG_RUNTIME_DIR=/run/user/1000 (supervisor program env) only exists while agent has
  a login session; a boot-time supervisord start before any login would miss it.
  Play keeps the env var (matches live state); verify shelley tolerates a missing
  XDG dir in implementation (its socket lives in ~/.config/shelley).

## Deliverable

PRD only (user implements/executes). Repo: ~/.dotfiles, provision/ansible/shelley-sandbox/ subdir: run.sh (host),
site.yml (play, localhost target), templates/ (gitconfig, gitignore_global, git scoping helpers, supervisor conf,
sandbox-persistent hook). No model provider setup.
