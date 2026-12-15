# Follow-up: chezmoi target baseline corrected 77 -> 39

Two `.chezmoiignore` fixes (commits `95ca5b7`, `7b13beb`) removed repo tooling
and source-dir-only helpers from chezmoi targets: `fonts/`, `git/`, `scripts/`,
`utils/`, `wsl/`, `bash/`, `oh-my-zsh-custom/`, and the root `AGENTS.md`,
`README.md`, `audit-report.md`, `chezmoi-migration.md`.

Earlier task records (13, 16, source-dir handoff) cite "77 targets" — that
baseline included these leaks. The correct fresh/installed baseline is **39
targets**, all genuine `$HOME` dotfiles. No functional change: hook scripts run
from the source dir and templates reference `$HOME/.dotfiles` (the repo
itself), so nothing broke.

Remaining work: none — this is a record correction, not an action item.
