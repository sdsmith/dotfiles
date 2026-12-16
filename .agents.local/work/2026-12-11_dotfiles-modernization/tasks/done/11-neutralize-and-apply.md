# 11: Neutralize old $HOME state, review diff, then apply

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

HITL — the user must review `chezmoi diff` and the `chezmoi apply -n` output before `chezmoi apply` runs.

## Phase

2 (chezmoi tree conversion)

## What to build

Land the migration on this machine. Remove the old `$HOME` symlinks that point
into the repo under their old names (bashrc, zshrc, bash_profile, tmux.conf,
gdbinit, vimrc, inputrc, ptconfig.toml, .gitignore, .gitconfig, .vnc, .emacs.d,
.config/espanso, .zsh/.p10k.zsh, and any others `chezmoi list` reveals), run
`chezmoi diff` and `chezmoi apply -n` for review, then — after user approval —
run `chezmoi apply`. The rename (task 07) and apply must happen in one sitting
because `$HOME` symlinks are dangling between the steps. The end state on this
machine: `$HOME` symlinks point into the repo under the new names; the machine
is fully chezmoi-managed with zero data loss for already-configured files.
Existing machine files (`.dotfiles.machine/` shadowing) must not be treated as
errors.

## Acceptance criteria

- [x] `chezmoi diff` reviewed by the user before apply — user reviewed across 2026-12-15 (asked about makefiles/windows files in diff, prefix issues)
- [x] `chezmoi apply` completes; `chezmoi diff` is then empty — apply ran 2026-12-15 20:11 (file copies); a second apply after the prefix fix (commit 733408e) landed everything at the correct dotted dests; diff exit 0
- [x] `$HOME` symlinks resolve into the repo under the new chezmoi names; interactive bash and zsh start cleanly — chezmoi now renders real files (this build does not install symlinks for these targets); old broken pre-migration symlinks (.vimrc, .p10k.zsh, .emacs.d, .config/espanso) removed 2026-12-15; `zsh -ic`/`bash -ic` start clean (p10k theme resolves after cd7b546)
- [x] Existing files with local edits were not clobbered (zero data loss) — the 4 pre-migration symlinks were removed deliberately (dangling, zero content); no other local edits existed
- [x] `chezmoi list` matches the expected target set — 40 targets; wrong-dest dirs (~/config, ~/create_local, ~/emacs.d, ~/ssh from the first apply) removed; bins in ~/.local/bin incl. hook-installed run_remote; oh-my-zsh + plugins + fonts installed by the post-update hook

## Blocked by

- [08-go-templates](./08-go-templates.md)
- [09-os-prefixed-targets](./09-os-prefixed-targets.md)
- [10-create-local-bin-utilities](./10-create-local-bin-utilities.md)

## COMMENTS

**2026-12-15 — closed.** The apply surfaced two latent bugs, both fixed before
closing: (1) hook ran relative to CWD -> commit d1b4641 pins
`{{ .chezmoi.sourceDir }}/scripts/post-update.sh`; (2) task 07's `private_`
renames did not render leading dots on this build -> commit 733408e
(`dot_` prefixes) plus removal of the 4 broken pre-migration symlinks and the
first apply's wrong-dest dirs. p10k theme location fixed in cd7b546 (task 12
followed: user kept the existing config).
