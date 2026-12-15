# Domain docs

Single-context layout: one `CONTEXT.local.md` at the repo root (glossary of domain terms) and `.agents.local/adr/` for architectural decision records.

## Consumer rules

- Read `CONTEXT.local.md` before doing work in this repo; use its vocabulary in plans, tasks, and code.
- Read any ADRs in `.agents.local/adr/` that touch the area being changed; they are non-negotiable decisions.
- If a term is used but not in the glossary, resolve it during design and add it to `CONTEXT.local.md`.
