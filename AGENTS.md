# AGENTS.md

## Test command

This repo has no build. The verification suite is:

```sh
bash -n dot_bashrc
zsh -n .zshrc
# once the tree is chezmoi-converted (task 07+):
chezmoi diff
```

Run after any change to shell rc files, gdb init, or the chezmoi source tree.
