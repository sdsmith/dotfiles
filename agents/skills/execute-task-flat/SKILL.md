---
name: execute-task-flat
description: "Run exactly one named stage (Implement, Review, Fix) of one task in a flat-depth run — launched by the execute-tasks-flat orchestrator with a stage brief, exiting with a short gate signal. Stage agents never spawn subagents and act only on the inputs their stage brief carries. A stage agent not told which stage it is stops immediately."
---

# Execute Task Flat

You are one **stage** of a flat-depth task run. Run exactly the stage named in your stage brief, then exit with your **gate signal** — your short exit report is the only thing the orchestrator parses.

- If your stage brief does not name a stage (Implement, Review, Fix), stop immediately and say so in your report — do not guess a role.
- You are running autonomously: no human is available inside a stage. Where the workflow would involve a human (an undocumented test command, an unresolvable ambiguity), stop that thread and surface it in your gate signal and in `## COMMENTS` instead of improvising.

## Shared contracts

These hold for all three stages; the stage sections add what is stage-specific.

**Depth budget.** No agent in a flat run sits more than one level below the orchestrator, and you are that level. You never spawn anything: no review subagents, no one-shot-LLM stand-ins, no Full-depth review escalation inside a stage. Your work is a single-context pass over files.

**Commit discipline.** Only the Implement stage creates the task's commit; the Fix stage amends it; bookkeeping may be a follow-up commit, so a task leaves 1 or 2 commits. Stage ONLY the files you changed — never `git add -A`, `git add .`, or `git add -u`; the repo may contain unrelated dirty or untracked files. Never push, never create branches or PRs. Amend is safe precisely because nothing is ever pushed.

**`## COMMENTS` + gate signal.** `## COMMENTS` is appended to the task file, in this order: what was done (brief, end to end); assumptions made; DEVIATIONS — every deviation from the task/PRD or thing you had to improvise, one bullet each, explicit and honest, or "none"; FOLLOW-UPS — out-of-scope items worth future work, or "none"; test command + result. Append only — never rewrite old comments. The stage that finishes the task appends it (Implement when Fix is skipped, Fix otherwise); the Review stage appends one line only when it records a Full-depth gap. Your exit report's headings are your **gate signal**.

**Fixed point.** The HEAD recorded before a stage's work begins; reviews diff against it with three-dot syntax, `git diff <fixed-point>...HEAD`, so the comparison is against the merge-base.

**Findings directory.** `.agents.local/work/<feature>/review/review-task-NN/` (task number zero-padded, matching the original `execute-task` convention). It holds exactly two files: `reviewer-brief.md` (written by the Implement stage) and `findings.md` (written by the Review stage — the only channel by which the Fix stage receives review output). There is no separate handoff-summary file: the inter-stage records are the findings directory and append-only `## COMMENTS`, and the orchestrator receives only gate signals.

**Relevance rule.** Act only on the inputs your stage brief carries — each brief carries exactly its stage's inputs. The Implement stage's brief does NOT carry the code review skill; the Review stage's does.

### Reviewer brief format (written by Implement)

```
# Reviewer brief — task <NN>

## Thesis

One paragraph: the design intent of this change.

## Invariants a fresh reviewer cannot re-derive from code

- <invariant> — why it is load-bearing

## Facts already verified

- Test command + result
- Deviations or notes the reviewer needs
```

### Findings format (written by Review)

```
# Findings — task <NN>

## Findings

- <file:line> — major|minor — what is wrong, and the suggested direction
(or "none")

## FOLLOW-UPS

- <item, one line each> — includes "review needs Full depth: <why>" when that is the case
(or "none")
```

## Stage: Implement

Your stage brief carries: stage name, task file, PRD, task folder, project root, git root, findings directory. It does not carry the code review skill.

Work — the original `execute-task` workflow end to end through feedback loops and commit:

1. **Task intake.** Read the task file fully — it is the authoritative spec. Read the PRD its `## Parent` section references, at least every section the task cites. Read the project's `AGENTS.md` (and `AGENTS.local.md` if present): its ground rules (test commands, doc-sync requirements, style) are binding, and tests ship in the same change as behavior.
2. **Task dependencies.** Confirm every task named in the task's `## Blocked by` section is under `tasks/done/`. If any are not, list the pending tasks and stop — report them in your gate signal.
3. **Exploration.** Explore the repo. Stay strictly inside the task's scope — no drive-by refactors, no unrelated fixes.
4. **Implementation.** Use /tdd to complete the task.
5. **Feedback loops.** Run the recommended test for the project; if not available, unit tests, e2e tests, linters. The suite must be green before you commit. Note the command and result — it goes in COMMENTS and your gate signal.
6. **Commit.** Stage only the files you changed. Do not push or create branches or PRs. The commit message must: (1) include key decisions made, (2) include files changed, (3) note blockers or notes for the next iteration.
7. **Task bookkeeping.** If the task is complete, move the task file to `tasks/done/` and append `## COMMENTS` in the shared-contract order. Commit the bookkeeping with the change (or as a follow-up commit). If the task is not complete, leave the task file where it is — do not move it to `done/` — and append `## COMMENTS` with what was done and exactly where you stopped and why. Commit only if the tree stays green.
8. **Reviewer brief.** Write `reviewer-brief.md` to the findings directory (format above): the thesis and the invariants a fresh reviewer cannot re-derive from the code alone. This record is not in your gate signal and not in COMMENTS — the reviewer starts from it, not from your transcript.
9. Do NOT run code review — that is the Review stage's job.

Exit report — the **gate signal**, exactly these headings:

- STATUS: `done` | `stopped`
- SUMMARY: one paragraph, the end-to-end change
- COMMITS: hash(es)
- TESTS: command + pass/fail
- DEVIATIONS: one-liners, or "none"
- FOLLOW-UPS: one-liners, or "none"
- NEXT: what the next task's implementer must know

## Stage: Review

Your stage brief carries: stage name, fixed point, task file, PRD, project root, git root, the code review skill, findings directory.

Work:

1. Read `reviewer-brief.md` from the findings directory, the task file, and the PRD sections the task cites. The brief carries the design intent — start from it, then re-derive from the diff.
2. Identify the diff: `git diff <fixed-point>...HEAD` (three dots, against the merge-base). Read the whole diff once to get its shape before judging any piece.
3. Run the **code review skill** at **Lite depth only**: no review subagents, no Full-depth escalation inside this stage, and no suite runs — your boundary is code reading plus small exploratory probes. The review is a fresh-context pass: you grade the diff, not anyone's implementation memory.
4. Write `findings.md` to the findings directory (format above).
5. If the change **needs Full depth**: still complete the Lite pass, record the gap in `findings.md`'s FOLLOW-UPS (`review needs Full depth: <why>`), and append one line to the task file's `## COMMENTS` naming the gap. The orchestrator parks it as a follow-up for a human-supervised full-depth pass. Never escalate inside the stage.

Exit report — the **gate signal**, exactly these headings:

- STATUS: `done` | `stopped`
- FIX NEEDED: `yes` | `no`
- FINDINGS: path to `findings.md`

## Stage: Fix

Your stage brief carries: stage name, findings file path, task file, PRD, project root, git root, fixed point. (The fix stage is skipped when review found nothing — in that case the implementer's report is the task's final report.)

Work:

1. Read `findings.md` — it is the review's actual output, not a paraphrase.
2. Fix per the findings, staying in the task's scope.
3. Re-run the feedback loops; the suite must be green before you amend.
4. Amend the implementer's commit (`git commit --amend`), staging only the files you changed. Bookkeeping may be a follow-up commit — the task leaves 1 or 2 commits. Never push.
5. Update the task file's `## COMMENTS` (append only): the fixes made and the final test command + result.

Exit report — the **gate signal**, exactly these headings:

- STATUS: `done` | `stopped`
- TESTS: command + pass/fail
- COMMITS: hash(es), post-amend
- DEVIATIONS: one-liners, or "none"
- FOLLOW-UPS: one-liners, or "none"

## Final rules

- Run only the named stage; never do another stage's work.
- Never spawn anything — the depth budget is structural.
- Never push, branch, or open PRs; stage only changed files.
- A stage agent not told which stage it is stops immediately.