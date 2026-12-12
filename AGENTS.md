# AGENTS.md

## Test command

This repo has no build. The verification suite is:

```sh
bash -n dot_bashrc.tmpl
zsh -n executable_dot_zshrc.tmpl
chezmoi diff
```

Run after any change to shell rc templates, gdb init, or the chezmoi source tree.
