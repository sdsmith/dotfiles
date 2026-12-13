# Reviewer brief — task 17

## Thesis

`chezmoi update` does `git pull` on the source repo, so the migrated branch must become the default. This task renames the local branch `chezmoi` → `main` and — because this sandbox has no GitHub credentials — parks the remote push and the GitHub default-branch flip as follow-ups. Key design finding: this chezmoi build (v2.75.0) has **no `track`/branch config key**, so `chezmoi update` follows the source repo's checked-out branch's tracking branch; therefore no `.chezmoi.toml.tmpl` change is needed, and fresh machines track the remote default branch automatically. No repo file changes were made — the behavioral change is a git ref operation.

## Invariants a fresh reviewer cannot re-derive from code

- **No remote state was changed**: `origin/main` does not exist; GitHub's default branch is still `master` (verified via `git ls-remote --symref origin HEAD` → `refs/heads/master`). `git push` fails in this environment (no credentials: no credential helper, `gh` not logged in, no token in env, no `~/.netrc`/`~/.ssh`). Push + default-branch flip are PARKED, not guessed — per the task brief's explicit fallback instruction.
- **`git remote set-head` is a no-op for GitHub**: it only updates the local `refs/remotes/origin/HEAD` symref; the actual GitHub default-branch setting requires the API or Settings → Branches. Do not treat a local symref change as satisfying the AC.
- **Local branch inventory after the task**: `main` at `3bd41d6` (checked out, no upstream set), `master` at `77d4f03` (1 ahead of `origin/master` — that commit is "Add flat-depth execution skills", an unpushed local-only commit). `chezmoi` no longer exists. Remote: `master` (default) + stale `emacs-tramp`, `emacs_completion`, `ubuntu_auto_setup`, `zsh`. None may be deleted without an explicit user decision.
- **Isolation verification method**: fresh `chezmoi init --source <scratch> sdsmith/dotfiles` with `HOME`/`XDG_CONFIG_HOME`/`XDG_CACHE_HOME` redirected to `/tmp/chezmoi-iso` clones the remote and checks out the remote default branch (`master` today). This confirms `chezmoi update` will follow `main` once the remote default flips. The live `chezmoi update` on the real machine is deferred to task 11 (HITL); the real machine's chezmoi config is untouched (still `sourceDir` only).
- **AGENTS.md suite run green**: `bash -n dot_bashrc.tmpl`, `zsh -n executable_dot_zshrc.tmpl`, `chezmoi diff` all pass. The `chezmoi diff` warning ("config file template has changed") is pre-existing and handled by task 11.

## Facts already verified

- `git branch --show-current` → `main`; `git branch -m chezmoi main` succeeded; `chezmoi` branch gone.
- `git push -u origin main` → `fatal: could not read Username for 'https://github.com'` (exit 128); `gh auth status` → not logged in; `git credential fill` prompts for username — no credentials in environment.
- `git ls-remote origin`: remote branches `emacs-tramp`, `emacs_completion`, `master`, `ubuntu_auto_setup`, `zsh`; HEAD → `refs/heads/master`. No `main`.
- `strings` on the chezmoi binary + `chezmoi help init/update`: no `track` or branch-selection config in this build; `chezmoi update` = `git pull --autostash --rebase [--recurse-submodules]` (or `update.command`).
- Isolation: fresh clone in `/tmp/chezmoi-iso` lands on `master` (remote default). `chezmoi doctor` runs clean in the isolated env.
- AGENTS.md suite: all three commands pass.
- DEVIATION to note: remote push + GitHub default-branch flip blocked by missing credentials (parked follow-up, sanctioned by the task brief). No repo commit for behavioral change (ref op only); bookkeeping committed separately.
