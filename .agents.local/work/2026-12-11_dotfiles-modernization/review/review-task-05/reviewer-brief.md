# Reviewer brief — task 05

## Thesis

Single-line bug fix (audit finding H6): in `.zshrc`, the old-fzf (< 0.48)
Raspberry Pi fallback branch called `_fzf_setup_raspian`, but the function is
defined as `_fzf_setup_raspbian` (line 520). The call site was corrected to the
existing function name so both fzf setup paths resolve to the same, correctly
named function. No function was renamed, and nothing else changed — the task
requires zero behavioral change beyond the typo.

## Invariants a fresh reviewer cannot re-derive from code

- The diff must be exactly one line in `.zshrc` (line 557): `_fzf_setup_raspian` → `_fzf_setup_raspbian`. Any other change is out of scope ("No other behavior changed" is an acceptance criterion).
- This repo is the user's live dotfiles (unconverted to chezmoi yet); `chezmoi diff` is not a valid test yet (task 07 converts the tree).
- The repo contains unrelated dirty paths that must NOT appear in this commit: modified `.gitignore_global`, untracked `.config/espanso/espanso`.
- Commit convention: no `Co-authored-by` trailer on any commit.

## Facts already verified

- `zsh -n .zshrc` → pass (post-change); `bash -n .bashrc` → pass (file unchanged).
- `git grep _fzf_setup` confirms all four setup functions (cygwin, ubuntu, raspbian, fedora) now match their call sites.
- Commit `f19dd36` stages only `.zshrc` (1 insertion, 1 deletion); no trailers in the commit message.
