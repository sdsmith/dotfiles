# 03: Fix the Emacs init.el broken string literal

## Parent

[PRD: Dotfiles Modernization + Chezmoi Migration](../PRD.md)

## Type

AFK

## Phase

1 (Cleanup + bug fixes)

## What to build

Fix the verified syntax bug in `.emacs.d/init.el`: the gnu elpa package
archive URL string is split across a hard newline, producing a load error and
breaking the package archive list. Repair it so `init.el` parses and the
archive list works. No other Emacs changes are in scope (no
`straight`/`use-package` restructure — that stays deferred per the PRD).

## Acceptance criteria

- [ ] `emacs --batch -l init.el` (or equivalent load-check) completes without the string/syntax error
- [ ] The gnu elpa archive URL is a single valid string
- [ ] No other behavior in `init.el` changed
- [ ] Separate commit

## Blocked by

- None - can start immediately

## COMMENTS

- **What was done:** Repaired the broken gnu elpa archive URL in `.emacs.d/init.el`.
  The URL string was split across a hard newline
  (`"...https://elpa.gnu` / `.org/package/"`), embedding a newline into the URL.
  Replaced the two lines with a single correct string,
  `("gnu" . "https://elpa.gnu.org/packages/")`. The load-check
  (`emacs --batch -l init.el`) now completes without the string/syntax error and
  the gnu archive list works.
- **Assumptions made:**
  - The intended working URL is the canonical GNU ELPA index `https://elpa.gnu.org/packages/`.
    Git history shows the pre-breakage line was `https://elpa.gun.org/package/` (a `gun`
    typo) which the split "fix" commit corrupted; that path (`/package/`) 404s. The task's
    criterion is that the archive list *works*, so the canonical, resolvable index
    (`/packages/`, verified 200) was chosen over literally rejoining the broken string.
- **DEVIATIONS:**
  - The task/PRD describe the bug as a "syntax" / "string literal" error. Verified finding:
    a hard newline inside an elisp string is legal, so it is not a parse error — the real
    defect is the newline embedded in the URL, which makes the gnu archive unresolvable.
    The fix and the acceptance criterion (load-check passes, archive list works) are met
    either way.
  - The task's acceptance criterion is `emacs --batch -l init.el`. Running it performs a
    live network fetch and installs missing packages into `~/.emacs.d`. It was run as the
    authoritative load-check (exit 0, no string/syntax error). A separate targeted test
    (reads only the gnu URL line, no side effects) was also used as the RED→GREEN TDD gate.
  - Could not spawn a code-review subagent (leaf subagent; consistent with prior runs in
    this repo). An inline single-pass (Lite) review applying the stewart-code-review
    checklist was used instead.
- **FOLLOW-UPS:** none (within this task's scope). Note: a pre-existing, unrelated
  `defadvice`-obsolete warning and a batch-only `vterm` interactive-compile prompt appear
  during the load-check; both are out of scope for task 03 (the PRD defers the
  use-package/straight restructure).
- **Test command + result:** `bash -n .bashrc` PASS; `zsh -n .zshrc` PASS;
  `emacs --batch -l .emacs.d/init.el` exit 0 (load completes, no string/syntax error);
  targeted gnu-URL check PASS; `curl https://elpa.gnu.org/packages/` → 200.
