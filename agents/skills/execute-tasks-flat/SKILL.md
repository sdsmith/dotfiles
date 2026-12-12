---
name: execute-tasks-flat
description: "Orchestrate every remaining implementation task in a task folder serially with flat depth — the orchestrator launches each task's stages (implement, review, fix) as its own depth-1 subagents running the execute-task-flat skill, gates only on each stage's gate signal, and ends with a shape-first final check (one review sibling plus one fix sibling). A drop-in flat replacement for execute-tasks. Use when the user passes a task-folder path (from prd-to-tasks) and asks for flat execution, or wants a depth-capped run that cannot stall on a spawn the platform cannot provide."
---

# Execute Tasks Flat

Orchestrate execution of every remaining task in a task folder: serial, one **stage** per task phase, all depth 1. Each task runs as a flat chain of sibling stages, launched by you and run one at a time:

```
orchestrator -> implement(task N) -> review(task N) -> fix(task N) -> next task
```

The gates are the point of this skill: **major** deviations stop for approval, failures stop, HITL tasks stop; minor and procedural deviations are recorded and reported, never gated. Follow-ups are parked for review, never auto-executed.

Division of labor: you own the queue, the gates, the stage briefs, and the follow-up parking. Each stage runs the `/execute-task-flat` skill on its named stage; you never inline a stage's work. You are a parser of **gate signals**, never a re-deriver — you trust a done-and-green signal and gate on signals only (the **trust model**); a wrong report self-corrects at the next stage because every stage re-derives from files.

## Depth budget (structural)

Your sanctioned spawns are exactly three per-task stages plus two final siblings — all depth 1. Stage agents never spawn anything: no review subagents, no one-shot-LLM stand-ins, no Full-depth escalation inside a stage. If a review needs Full depth, it parks the gap as a follow-up and the run degrades gracefully instead of stalling.

## Input

The user passes the path to a task folder or a PRD's path produced from `prd-to-tasks`. The user may optionally specify the code review skill to use.

## Conventions

- **`/execute-task-flat`**: the per-task stage skill each stage runs; it owns the stage workflow, the `## COMMENTS` order, and the gate-signal headings you parse.
- **Executable tasks**: files directly in the task folder named `<NN>-<slug>.md` (`NN` = digits), not yet in `done/`.
- **`done/`**: completed tasks. Re-invoking on the same folder resumes — done tasks are skipped.
- **`follow-ups/`**: parked items that need user review. This skill creates them; it never executes them.
- **PRD**: `../PRD.md` relative to the task folder, if it exists — the source plan the tasks were broken down from.
- Task files follow the `prd-to-tasks` template (`## Parent`, `## Type` (AFK or HITL), `## Phase`, `## What to build`, `## Acceptance criteria`, `## Blocked by`). Parse `## Type` for HITL; parse `## Blocked by` for dependencies (task numbers or filenames).
- **Fixed point**: the HEAD recorded before a stage's work begins; reviews diff `git diff <fixed-point>...HEAD` (three dots).
- **Findings directory**: `.agents.local/work/<feature>/review/review-task-NN/` (zero-padded), holding `reviewer-brief.md` and `findings.md`.

## Setup

Carried over from `execute-tasks` unchanged:

1. Resolve **code review skill**: use the user's choice if given; otherwise the default in `AGENTS.local.md`; if that file doesn't exist, prompt the user to run `setup-my-skills`; if still unresolved, ask the user.
2. Resolve the path. Be forgiving: if it contains a `tasks/` subdirectory (and a `PRD.md`), use `<path>/tasks`. It must exist and contain at least one `<NN>-<slug>.md` file — if only done tasks exist, report "nothing to do" and stop.
3. Discover the surroundings:
   - PRD: `../PRD.md` (may be absent — tasks then stand alone).
   - Git root: `git -C <task folder> rev-parse --show-toplevel`.
   - Project root: the nearest ancestor of the task folder (at or below the git root) containing `AGENTS.md`; if none, the git root.
4. Build the queue: every executable task, ascending numeric order. A task is **ready** when every task its `## Blocked by` names is in `done/`. Execute ready tasks in ascending order — always serial, never two stages or tasks at once.
5. Sanity-check the graph: a blocker referencing an unknown task (check `done/` too) or a dependency cycle → stop and report it.
6. Establish a green baseline: run the project's test command (from its `AGENTS.md`; ask the user if undocumented). If red, stop — never build on a broken baseline.
7. Create a todo list with one item per queued task and keep it updated through the run.

Also record the **run start**: the HEAD at the start of the run (`git -C <project root> rev-parse HEAD`) — the final check diffs against it.

## Per-task loop

For each ready task, in order:

1. **HITL gate** — unchanged from `execute-tasks`: if the task's Type is HITL, stop and tell the user what the task needs from them. No stage is ever sent a HITL task. Resume when they resolve it (they handle it themselves and move it to `done/`, or edit it to AFK).
2. Verify blockers are in `done/` (they should be, by ordering — if not, stop and report).
3. Record the **fixed point**: `git -C <project root> rev-parse HEAD`, before any stage's work begins.
4. Launch the **Implement** stage — one depth-1 subagent — with its stage brief. Wait for the gate signal.
5. Launch the **Review** stage with its stage brief. Wait for the gate signal.
6. If `FIX NEEDED` is `yes`, launch the **Fix** stage. Otherwise skip the fix — the implementer's gate signal is the task's final report.
7. **Trust model** — you trust a done-and-green gate signal and do NOT re-verify: no `git log` spot-checks, no suite re-runs, no `done/` checks. You gate only on the signals that matter:
   - `STATUS: stopped` → failure/relaunch handling (step 10).
   - `TESTS` red → failure/relaunch handling (step 10).
   - **Major deviations** in the gate signal → deviation gate (step 8).
   - **Follow-ups that materially affect remaining tasks** → stop and ask (step 9).
   - `FIX NEEDED: yes` → launch the fix stage.
   Everything else is recorded in COMMENTS and the checkpoint line and never re-derived.
8. **Deviation gate — major deviations only**, exactly as in `execute-tasks`: a deviation is **major** when it (a) changes behavior, an artifact, or an interface beyond what the task/PRD authorizes, (b) contradicts a PRD decision or crosses an out-of-scope boundary, or (c) changes something a later task depends on — an interface, artifact shape, file layout, naming scheme, or convention another task builds on. On a major deviation: **stop**. Present the task, commit hash, each major deviation (in the agent's words), and the options (approve / rework / reject). Do not start the next task until the user answers.
   - Approved → append to the done task's COMMENTS: `- [<date>] User approved: <deviation summary>`; continue.
   - Rework/reject → follow the user's direction (typically: move the task back out of `done/`, relaunch the relevant stage with their corrective instructions quoted verbatim).
   - Minor and procedural deviations never gate — record them in the checkpoint line and keep going.
9. **Follow-ups**: for each follow-up noted in the gate signal, create `<task folder>/follow-ups/<slug>.md` from the follow-up template below and commit it. Never execute them. A follow-up that materially affects remaining tasks (contradicts the plan or changes something later tasks build on) stops the run and asks the user.
10. **Failure / relaunch handling:** if a stage reports `stopped` or red `TESTS`, re-launch the **same** stage with a corrective prompt that quotes the reported reason — the stage re-reads files, not a transcript, so nothing is lost. Cap of **one relaunch** per stage: two consecutive `stopped` on the same stage is the **failure gate** — stop, present the failure (task, the reports, repo state) to the user, and ask how to proceed.
11. **Checkpoint**: one short line to the user — task number, commit short hash, deviations (none / recorded / gated+approved), follow-ups added (count). Update the todo list. **When launching the next task, state how many executable tasks remain** (count of `<NN>-<slug>.md` files left in the task folder, done/ excluded) — the count only, not a list of names. Continue.

## Stage brief templates

Fill in every `<...>` and send as the subagent prompt. Each brief is self-contained — the stage agent sees nothing of this conversation — and each names its stage. Omitted inputs are deliberately absent (the relevance rule): a stage agent that is not told which stage it is stops immediately. Stages run autonomously: where the workflow would involve a human, the stage stops that thread and surfaces it in its gate signal / COMMENTS instead of improvising.

**Implement**

```
You are the IMPLEMENT stage of the execute-task-flat skill. Run only that stage, per the skill.

Task file: <abs path to the task file>
PRD: <abs path to the PRD, or "none — the task file is the whole spec">
Task folder: <abs path to the task folder>
Project root: <project root>
Git root: <git root>
Findings directory: <abs path>  — .agents.local/work/<feature>/review/review-task-NN/

Report back using the skill's gate signal: STATUS / SUMMARY / COMMITS / TESTS / DEVIATIONS / FOLLOW-UPS / NEXT.
```

**Review**

```
You are the REVIEW stage of the execute-task-flat skill. Run only that stage, per the skill.

Task file: <abs path to the task file>
PRD: <abs path to the PRD, or "none — the task file is the whole spec">
Project root: <project root>
Git root: <git root>
Fixed point: <HEAD sha recorded before the stage's work began>
Code review skill: <code review skill>
Findings directory: <abs path>  — .agents.local/work/<feature>/review/review-task-NN/

Report back using the skill's gate signal: STATUS / FIX NEEDED / FINDINGS.
```

**Fix**

```
You are the FIX stage of the execute-task-flat skill. Run only that stage, per the skill.

Task file: <abs path to the task file>
PRD: <abs path to the PRD, or "none — the task file is the whole spec">
Project root: <project root>
Git root: <git root>
Fixed point: <HEAD sha recorded before the stage's work began>
Findings file: <abs path to findings.md>

Report back using the skill's gate signal: STATUS / TESTS / COMMITS / DEVIATIONS / FOLLOW-UPS.
```

## Final check

Once all tasks are complete, your only final spawns are two siblings — the `execute-task-flat` **Review** stage and **Fix** stage, run with a run-wide scope instead of a per-task one.

1. Launch the **Review sibling** (review stage, run-wide scope) with its stage brief, filled run-wide: fixed point = the run start; task file = "none — the per-task findings and COMMENTS are the spec"; findings directory = `.agents.local/work/<feature>/review/review-run/`. It is **shape-first** — it does NOT read the whole diff. It starts with `git diff --stat <run-start>...HEAD` (file list + line counts), then reads every per-task `findings.md` and `reviewer-brief.md`, then the PRD and the task COMMENTS. It reviews whole-run shape: files touched by multiple tasks (interface drift), PRD decisions vs. claims, accumulated deviations.
   - **Small-run shortcut**: for runs under roughly 200 diff lines, the reviewer simply reads the whole diff; the shape-first path is machinery for large runs.
   - For flagged areas it pulls targeted hunks only: `git diff <run-start>...HEAD -- <file>`.
2. If `FIX NEEDED` is `yes`, launch the **Fix sibling** (fix stage, run-wide scope) with task file = "none — the per-task findings and COMMENTS are the spec" and findings file = `.agents.local/work/<feature>/review/review-run/findings.md`. It addresses only the flagged areas, targeted. Same amend-and-bookkeep discipline as the per-task fix stage (stage only changed files, re-run tests, 1 or 2 commits, never push).

## Follow-up task template

`<task folder>/follow-ups/<slug>.md` — carried over from `execute-tasks` unchanged:

```
# <title>

## Parent

Noted during <source task number> (<source task filename>), <date>.

## Type

FOLLOW-UP — needs user review; nothing executes it until the user converts it.

## What to build

<the noted item, in the noting agent's words, lightly edited to read standalone>

## Acceptance criteria

- [ ] Reviewed by the user and converted into a real task (or rejected) — this file is a parking place, not a plan
```

Commit follow-up files as they're created (only those files).

## Final report

When the queue is empty, report:

- every task completed (number, slug, commit short hash), in execution order
- the major deviations that gated the queue and were approved along the way (task + one-liner each), plus the minor/procedural deviations recorded without gating
- the follow-ups awaiting user review (`follow-ups/` listing) — including any parked "needs Full depth" review passes
- HITL items the user resolved, and anything still open
- the final check's outcome (findings, fixes, post-run commit hash)
- overall test status

## Rules

- Serial execution, always. One stage at a time. Never start task N+1 before task N is done and gated.
- Depth budget is structural: your spawns are exactly 3 per-task stages plus 2 final siblings, all depth 1; stage agents never spawn anything.
- The stage workflow lives in `/execute-task-flat` — hand off a stage brief, never inline or duplicate the stage's work.
- Trust the done-and-green gate signal; gate on signals only — never re-verify (no `git log` spot-checks, no suite re-runs, no `done/` checks).
- The deviation gate is for **major** deviations: an agent's "I had to improvise" stops the queue when it leaves the PRD's scope or changes something a later task builds on, and is a checkpoint footnote when it does not.
- Never auto-execute follow-ups, and never convert them to executable tasks yourself — the user reviews them.
- Never modify the PRD. Completed task content is append-only (COMMENTS, approval notes).
- Never push; never branch; never open PRs; never commit unrelated files.
- Resume-safe: re-invocation skips `done/`.
- At a gate with no user answer, wait — that is the design, not a stall.