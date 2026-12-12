# Reviewer brief — task 09

## Thesis

chezmoi v2.75.0 does not support OS-prefixed targets (darwin_/linux_/windows_
are treated as literal names), so per-OS configs cannot be OS-gated chezmoi
targets. The approved re-plan (user decision recorded in the task file's
Comments) relocates the 5 per-OS config files by `git mv` into plain tracked
(non-chezmoi) folders `os/darwin/`, `os/linux/`, `os/windows/`; task 13's
post-update hooks will install the matching OS subtree at update time.
Commit 85402d6 (parent 6ab8549) is five 100% renames and nothing else;
old empty parents (os/mac, os/ubuntu, iterm2, windows-terminal) and the
empty templates/ tree were removed with rmdir (git does not track empty
dirs).

## Invariants a fresh reviewer cannot re-derive from code

- The five files were NEVER installed chezmoi targets at $HOME (they were
  orphaned dirs in the source tree). chezmoi's source dir is the repo root
  itself and $HOME == the checkout, so chezmoi treats plain files under the
  source tree as potential targets for the same-named $HOME paths — which
  is precisely why they must not be chezmoi targets: `chezmoi apply` would
  try to write them into $HOME (i.e. back into the source tree itself).
- Expected chezmoi behavior (observed, and unchanged from the 6ab8549 fixed
  point): `chezmoi diff` lists the iterm2 plist and the windows-terminal
  settings.json as pending "new file" entries (they sit under the source
  tree and map to non-existent $HOME destinations), while
  os/darwin/.config/ghostty/config, os/darwin/.config/karabiner/karabiner.json,
  and os/linux/.fzf.zsh are NOT in `chezmoi list` (same as at the fixed
  point, when their equivalents under os/mac/os/ubuntu were also absent).
  The correct check is therefore: post-task chezmoi diff/list equals the
  pre-task capture with only the path strings moved old→new, and no
  previously-managed target's content changed. (Verified: 0 common diff
  entries with changed bodies; the only path delta is the 7 old pending
  entries replaced by 12 new-path entries covering the same files.)
- Install-time mapping is task 13's job: os/darwin/* -> ~/* (macOS),
  os/linux/* -> ~/* (Linux), os/windows/* -> %LOCALAPPDATA%/* (native
  Windows; WSL unaffected). Not implemented in this commit.
- AGENTS.md's rc test commands reference dot_bashrc / .zshrc, which are
  now .tmpl files (dot_bashrc.tmpl, executable_dot_zshrc.tmpl) after task 08;
  this task touches no rc files, and `bash -n dot_bashrc.tmpl` /
  `zsh -n executable_dot_zshrc.tmpl` pass.

## Facts already verified

- `git diff --staged -M` at commit time: exactly 5 renames, 100% similarity,
  0 insertions / 0 deletions.
- `git status --short` at commit time: only the 5 staged renames (untracked
  noise in .agents.local/, private_emacs.d/ etc. left unstaged, per commit
  discipline).
- Working tree after commit: `ls -d iterm2 windows-terminal templates` all
  absent; `os/` contains exactly os/darwin, os/linux, os/windows subtrees.
- `chezmoi diff` exits 0 before and after; per-file comparison of the two
  captures: no content change to any previously-managed target.
- Single commit 85402d6 on branch `chezmoi`.
