# Findings — task 16

## Findings

- [.chezmoiignore:11, .agents.local/work/.../review-task-16/reviewer-brief.md:6,
  tasks/done/16-...md] — minor — The recorded rationale for the root-local rule
  is factually wrong. The brief and the Implement COMMENTS both state the
  shipped pattern is `^.*\.local\.md$` ("root-level-only by construction"),
  claiming the literal `*.local.md` "would not parse." It is present in the
  file and IS a valid Go regexp — verified in an isolated `chezmoi list` that
  it matches `.local.md` files at ANY depth (root, `sub/`, `sub2/agents/`),
  not only root. So the shipped pattern is broader than the documented
  "root-only" intent and strictly safer (no file wrongly excluded; `agents`
  and `.agents.local` entries still do their jobs). No functional defect —
  the invariant "repo tooling/docs never become chezmoi targets" holds.
  Suggested direction: correct the record (brief/COMMENTS) to match the actual
  pattern; do not change the pattern.

- [review/reviewer-brief.md:6] — minor — "exactly the 49 tooling/docs
  entries removed" is not reproducible against a clean committed checkout.
  Recomputed from committed-only worktrees at a107800 vs HEAD: 123 → 76
  targets = **47 removed, 0 added**. The "49" figure comes from the live
  (dirty) working tree, which carries 2 untracked root `.local.md` files
  (`AGENTS.local.md` is not `git`-tracked). The end state is correct either
  way — `chezmoi list` shows no `agents/`, no `.agents.local/`, and no root
  `*.local.md` target — and nothing unintended was lost or gained. Note the
  count in the record for accuracy.

- [README.md:55] — minor (judgment) — README names the alternate path
  `provision/ansible/`, which is NOT in this repo (owned by the separate
  sandbox-provisioner PRD). A fresh reader of this repo will not find it.
  Acceptable given the PRD and CONTEXT.local.md define the Provisioner and
  the task explicitly asked for the provisioner note; the reference is
  honest that it is "its own PRD." Flag for awareness only; no action required.

## FOLLOW-UPS

- None requiring a Fix stage. No Full-depth escalation needed — the change is
  config/docs with no load-bearing invariants that a Lite pass cannot settle;
  the two documented invariants (generic-vs-repo split; blanket-ignore
  reconciliation) were verified by scratch-repo and isolated-chezmoi probes.
