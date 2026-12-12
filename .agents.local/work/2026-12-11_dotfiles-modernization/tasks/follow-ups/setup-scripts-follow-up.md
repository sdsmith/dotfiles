# utils/ one-shot setup scripts

`utils/install_google_benchmark.sh` and `utils/setup_pyre.sh` were in task 10's
original scope but are one-shot environment-setup scripts (clone a repo, run a
build), not PATH utilities. Task 10 does not move them.

Decision needed: delete (stale infra), keep where they are, or move to
`scripts/` alongside the install-time scripts from task 13.

- [ ] resolve
