# PRD: Sandbox Provisioner (shelley-sandbox)

## Problem Statement

Recreating a working coding sandbox from scratch is currently a long, error-prone manual
process. A prior attempt to get the Shelley server to start on sandbox boot did so without
permission by nesting a docker container inside the sandbox; undoing it and rebuilding the
service with supervisord took multiple sessions. There is no single, repeatable path from
"fresh sandbox" to "working sandbox" (dotfiles + Shelley custom build + auto-starting
service). The user wants to be able to bring one up from the host with a single command.

## Solution

A provisioner — an ansible play plus a host-side wrapper, living in the dotfiles repo at
`provision/ansible/shelley-sandbox/` — that, run from the host:

1. creates the sandbox with the `sbx` CLI (`sbx create --name shelley --publish 17777:17777
   shell`; reuses an existing sandbox named `shelley` if present),
2. waits until it accepts commands,
3. runs the in-sandbox ansible play (target `localhost`, connected as the `agent` user),
   which installs the system packages, dotfiles, machine files, and the Shelley service
   exactly as the current sandbox is configured,
4. verifies end-to-end and reports the URL (`http://localhost:17777`).

## User Stories

1. As the user, I want to type one command on the host to get a fully working sandbox,
   so that I never repeat the multi-session manual setup.
2. As the user, I want the sandbox to be named `shelley` and publish port 17777 to
   host loopback, so that the UI is reachable at `http://localhost:17777` in my browser.
3. As the user, I want to re-run the provisioner against an existing sandbox to repair a
   half-broken one, so that re-runs are safe and converging.
4. As the user, I want a fresh sandbox's login shell to have my dotfiles active
   (git config, editor configs, tmux, fonts, PATH), so that I can start working
   immediately without per-machine configuration.
5. As the user, I want the machine-specific `.bashrc` and `.bash_profile` (status-glyph
   prompt + sandbox boot hook) to be created by the default sandbox container's
   sandbox-persistent.sh mechanism, so that my prompt configuration is owned by the
   sandbox, not by the provisioner.
6. As the user, I want the provisioner to never overwrite the machine's `.bashrc` or
   `.bash_profile` (the dotfiles installer's symlink helper refuses to replace an existing
   regular file), so that machine-owned files survive dotfiles installation.
7. As the user, I want the machine-local git files (machine `.gitconfig` block,
   global gitignore, git scoping helpers) installed from templates, so that fresh
   sandboxes have exactly the git behavior of my working machine.
8. As the user, I want Shelley installed from the `custom` branch of my shelley repo,
   built with `make build-custom`, so that the sandbox runs my customized build including
   the UI.
9. As the user, I want the running Shelley to be managed by supervisord
   (`/etc/supervisor/conf.d/shelley.conf`, `autostart`/`autorestart`), so that a crashed
   server restarts itself.
10. As the user, I want a boot guard written to the DHI image's `/etc/sandbox-persistent.sh`
    hook so that supervisord is started on the first shell after a container restart,
    making the sandbox self-starting without systemd.
11. As the user, I want the provisioner to verify at the end that the service is running
    and serving the customized binary (via the version-check endpoint), so that failure
    is loud and unambiguous.
12. As the user, I want the provisioner to skip the binary install/restart when the
    running version already matches the built one, so that re-runs don't interrupt a
    healthy running server.
13. As the user, I want the provisioner to install the Go toolchain and all build
    dependencies itself (they are not in the base image), so that a fresh sandbox needs
    nothing pre-installed.
14. As the user, I want the provisioner to ensure the `agent` user, the sudo package,
    and passwordless sudo for `agent` (idempotently), so that it works regardless of what
    the base image or the sandbox kit already provides.
15. As the user, I want the provisioner to state as a precondition that the dotfiles
    origin is current (with the pending commit pushed), so that a fresh sandbox gets
    published dotfiles rather than a stale clone.
16. As the user, I want model providers to remain manually configured in the Shelley UI
    (the provisioner does not seed the database's provider rows), so that provider setup
    stays an explicit, visible user action.
17. As the user, I want the provisioner to make no changes to the shelley repo, so that
    the externally-maintained `custom` branch stays authoritative.
18. As the user, I want future provisioners for other machines or stacks to live as
    siblings under `provision/ansible/`, so that the naming scales.

## Implementation Decisions

### Modules

Five modules, each testable in isolation:

1. **Host wrapper (`run.sh`)** — host-side, run from the host shell. Responsibilities:
   discover/reuse-or-create the sandbox (`sbx ls --format json`; `sbx create --name
   shelley --publish 17777:17777 shell`, no workspace mount, no template flag); poll
   `sbx exec shelley true` for readiness (≈60s); copy the play directory into the
   sandbox (`sbx cp`); run `ansible-playbook -i localhost,` via `sbx exec`; print the
   verification summary and URL. Exit status mirrors the play's.
2. **Base module (play role)** — ensure (idempotently, with elevation for system scope):
   the `agent` user (uid 1000, home `/home/agent`, `/bin/bash`); the `sudo` package;
   a NOPASSWD sudoers drop-in for `agent`; `ansible-core`; and the apt package set:
   golang-go (plus the compiler chain it pulls), git, jq, curl, python3, sqlite3,
   supervisor, xclip, fzf, make, emacs, wget. (None of the Go chain is in the base
   image — verified by package install dates.)
3. **Dotfiles module (play role)** — clone or refresh the dotfiles origin into
   `~/.dotfiles`; install `pt` from the latest GitHub release into `~/.local/bin` (as the
   dotfiles installer does); create the dotfiles symlink set (editor/shell/inputrc/vnc/
   espanso/tmux configs, `.gitignore` → `.gitignore_global`); clone the tmux plugin
   manager; install the font tarballs into `~/.local/share/fonts`; build `utils/` with
   make (warning-only on failure, matching installer semantics). Must not clobber
   machine-owned files: the installer's symlink helper refuses to replace an existing
   regular file (prints a WARNING and returns non-zero), and the play must treat that
   WARNING as success, not failure.
4. **Machine-files module (play role)** — render templates into the machine-local
   locations: the machine `.gitconfig` (machine block — `safe.directory`, global
   gitignore pointer — plus the two dotfiles gitconfig includes), the global gitignore
   (shared content plus the local additions), the two small git-scoping helper files,
   and the gitignore template file. Never touches `.bashrc`/`.bash_profile` (those are
   owned by the sandbox's sandbox-persistent.sh mechanism).
5. **Shelley module (play role)** — full (tagged, non-shallow) clone of the shelley repo
   `custom` branch into the canonical customization path
   (`~/.config/shelley/shelley-customization`; the Makefile's build target warns if
   built outside it and requires tags, which a shallow clone lacks); run
   `make build-custom` (its exe-scroll fetch and UI build self-provision pinned
   node/pnpm/mise via the repo's with-node script — no extra system deps); install the
   built binary to `/usr/local/bin/shelley` only when it differs from the version the
   running server reports; write the supervisor program file and the sandbox boot guard
   from templates; start supervisord (or restart the shelley program when the binary
   changed); verify `supervisorctl status` shows the program RUNNING and the
   version-check endpoint reports `customized: true` with a `-custom.<sha>` version.

### Play shape and execution model

- One play targeting `localhost` inside the sandbox, run as `agent`; system-scoped
  tasks are elevated per-task (sudo, passwordless), user-scoped tasks run plain.
- Ansible is installed inside the sandbox by the base module (apt `ansible-core`);
  the host wrapper handles getting the play's first run started (the wrapper itself
  does not require ansible on the host).
- Operational defaults: sandbox name `shelley`; UI port 17777 bound to host loopback;
  service DB at `~/.config/shelley/shelley.db`; service logs to
  `/var/log/shelley.{out,err}`; the supervisor program runs with the user's home and a
  runtime-dir environment variable set (known gap: that runtime dir only exists once
  the user has a login session — the service's socket lives in the user's config dir,
  so a missing runtime dir at boot is expected to be tolerated; verify at
  implementation).
- No model-provider seeding: the database's provider rows are out of scope by decision;
  the user adds models manually via the Shelley UI.
- Precondition: dotfiles origin is current (the implementer/user has pushed pending
  commits). The provisioner clones origin; it never pushes.

### Architectural Decision Records

None. All decisions in this PRD are reversible (repo layout, ansible choice, package
list, service manager) and none was a hard trade-off worth an ADR; the docker-container
undo is documented in `~/docker-container-undo.md` and `~/opencode-container-undo.md`
outside this repo.

## Testing Decisions

- No automated test suite exists in this repo; tests are behavioral checks, not
  unit tests:
  - `ansible-playbook --syntax-check` and `--check` on the play (base and dotfiles roles
    are fully check-mode friendly).
  - Idempotency: a second run of the play against a provisioned sandbox reports zero
    changed tasks.
  - `bash -n` on the host wrapper.
  - End-to-end acceptance (manual, from the host): remove the sandbox, run the wrapper,
    confirm the UI at `http://localhost:17777` serves the customized build, dotfiles are
    active in a login shell, and the service survives a stop (`supervisorctl stop
    shelley` → autorestart) and a container restart (boot guard starts supervisord on
    first shell).
- Modules with dedicated checks: all five; the Shelley module additionally verifies the
  version-check contract (customized flag + version string shape).

## Phases

1. **Base.** Play skeleton (localhost, agent, elevated tasks) plus the base module
   (user, sudo, sudoers drop-in, ansible-core, apt packages). A fresh sandbox becomes
   reachable and the play runs to green.
2. **Dotfiles.** Dotfiles and machine-files modules. A fresh sandbox's login shell and
   git/editor/tmux configuration match the working machine (the machine `.bashrc` comes
   from the sandbox's own hook, not the play).
3. **Shelley.** Shelley module. The custom build is installed, supervised, verified via
   the version-check endpoint, and survives service and container restarts.
4. **Host wrapper.** `run.sh` plus README/precondition notes. End-to-end from the host:
   one command → working sandbox at `http://localhost:17777`.

## Out of Scope

- Model-provider configuration (manual, via the Shelley UI).
- Any modification to the shelley repo or its `custom` branch.
- Converging partially-broken sandboxes beyond what idempotent re-runs give free.
- Cloud sandboxes, other sbx agents, other host machines or stacks (siblings under
  `provision/ansible/` are future work).
- Installing dotfiles prerequisites that the sandbox image or user already provides.
- An override mechanism inside the dotfiles installer (the machine files coexist with it
  as-is; any clash is handled when it occurs).

## Further Notes

- Background on the prior failed attempt (unauthorized nested docker container, now
  removed) and the supervisord replacement is in `~/docker-container-undo.md` and
  `~/opencode-container-undo.md` (outside this repo, on the machine).
- The design session notes that this PRD was distilled from live in
  `.agents.local/grill-session/sandbox-provisioning.md`; keep them until the PRD is
  finalized and the user confirms deletion.
- `sbx` CLI reference used for the host wrapper: `sbx create|exec|ls|cp|rm|inspect`
  (docs.docker.com/reference/cli/sbx/).
- The DHI image's `/etc/sandbox-persistent.sh` hook is sourced by `/etc/bash.bashrc`,
  `/etc/profile.d/sandbox-persistent.sh`, and the user's `.bashrc` (also exported as
  BASH_ENV for non-interactive bash); the boot guard must be silent and a no-op when
  supervisord is already running.
