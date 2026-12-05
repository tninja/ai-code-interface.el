# SPEC — Issue #509: choose the Org section scope for AI prompts

Status: approved design (10 decisions confirmed by the maintainer), pending implementation.

## Problem

`ai-code--implement-todo--get-org-todo-section-info` (`ai-code-change.el`) hard-codes the
prompt scope to the *deepest* Org heading at point. There is no way to send a parent
section, and a point inside a section body is rejected outright. All four entry points
(`ai-code-code-change`, `ai-code-ask-question`, `ai-code-implement-todo`,
`ai-code-prompt-send-block`) funnel through that one function.

## Behaviour contract

### B1 — Candidate enumeration

In `org-mode`, the candidate set is the chain of Org sections enclosing point, ordered
leaf first (innermost) to root (outermost). Point may sit on a headline or anywhere in a
section body. Sections whose entry is DONE are excluded. Outside `org-mode`, or before
the first headline, the candidate set is empty.

### B2 — Selection

- 0 candidates → no Org scope; the caller takes its existing non-Org path.
- 1 candidate → used directly, with **zero** user interaction.
- \>1 candidates → `completing-read` with `require-match`, the leaf as default.

Candidate label is the raw headline line including stars, suffixed with the subtree line
span: `** TODO Build backend switcher (L12-L48)`. The suffix also disambiguates
identically named headings.

### B3 — Inline vs reference

Subtree size is `end-line - begin-line + 1`, counting the headline line through the last
line of the subtree inclusive.

The section body is inlined when **any** of:

- size ≤ `ai-code-org-section-inline-max-lines` (new defcustom, default 10), or
- `(buffer-modified-p)` is non-nil — the on-disk range would be stale, or
- no `path#Lstart-Lend` reference can be produced (file is outside a Git repository).

Otherwise the prompt carries the headline plus the reference plus
`Read <ref> in the file for the full section content.` — no body, no preview.

The `path#Lstart-Lend` reference is emitted in the scope line in **all** cases, inline or
not.

### B4 — Region wins

When a region is active, the Org section path is skipped entirely, so `C-c a c`
(`ai-code-code-change`) and `C-c a i` (`ai-code-implement-todo`) behave identically.

### B5 — Result-summary anchor

When a section was selected and the user answers yes to
`Append result summary to current section?`, the instruction names the section and
anchors at the **end line of the selected subtree**, not the line at point. With no
selected section the existing point-line wording is unchanged, so the other 150+
`ai-code--insert-prompt` call sites are unaffected.

## Acceptance scenarios

| # | Test name | Scenario |
|---|---|---|
| 1 | `...-org-section-candidates-leaf-first` | Given a 3-level Org tree and point in the deepest body, candidates are leaf→root with correct `L..-L..` spans. |
| 2 | `...-org-section-selection-uses-ancestor` | Given >1 candidates, `completing-read` runs and choosing the ancestor scopes the prompt to the ancestor. |
| 3 | `...-org-section-single-candidate-no-prompt` | Given a lone level-1 headline, no `completing-read` for scope selection runs. |
| 4 | `...-org-section-done-leaf-skipped` | Given a DONE leaf inside a TODO parent, the parent is the only candidate and no selection prompt runs. |
| 5 | `...-code-change-all-done-chain-falls-back` | Given every enclosing section DONE, `ai-code-code-change` takes `ai-code--handle-regular-code-change`. |
| 6 | `...-org-section-body-point-resolves-to-section` | Given point on a body line, the enclosing section is used (previously a `user-error`). |
| 7 | `...-org-section-preamble-has-no-candidates` | Given point before the first headline, there is no Org scope. |
| 8 | `...-org-section-short-inlines-with-reference` | Given a ≤10-line section, the body is inlined and the scope carries `path#L..-L..`. |
| 9 | `...-org-section-long-uses-reference` | Given a >10-line unmodified section, the prompt has the reference and the read instruction but not the body. |
| 10 | `...-org-section-long-modified-buffer-inlines` | Given a >10-line section in a modified buffer, the body is inlined anyway. |
| 11 | `...-org-section-region-wins` | Given an active region with point on a headline, both entry points take the region path. |
| 12 | `...-insert-prompt-org-summary-anchor-uses-section-end` | Given a selected section, the summary instruction names it and cites the subtree end line. |
| 13 | `...-org-section-threshold-is-customizable` | Given `ai-code-org-section-inline-max-lines` = 1, a 3-line section uses the reference. |

## Test that must change

`test/test_ai-code-change.el:558`
`ai-code-test-ai-code-implement-todo-org-body-line-is-not-headline` asserts that a body
line raises `user-error`. B1 deliberately reverses that. The test encodes the old
intended behaviour, not an implementation bug; it is replaced by scenario 6.

## Out of scope (separate issues)

`ai-code-explain`, `ai-code-take-notes`, `ai-code-send-dwim` do not gain an Org-section
branch here.

## Deviation from the approved design (disclosed, not pre-approved)

B4 ("region wins") introduces a regression that the approved 10 decisions did not cover.
`ai-code-prompt-send-block` tests `org-at-heading-p` **before** `use-region-p`, so once
the Org path defers to the region, `C-c C-c` on a headline with an active region reaches
`ai-code--implement-todo--validate-prompt-context` and fails its
"Selected region must be a comment block" check — Org prose is not a comment block.

Fix applied: one extra `(derived-mode-p 'org-mode)` clause exempting Org buffers from the
comment-block requirement. This repairs a regression this change would otherwise
introduce; it is not a new feature.

## Verification baseline (recorded before any edit)

- Source: `e79f1af6820ac18278c2ff60458a0bcbc733216b`
- Emacs: GNU Emacs 31.1 (fac653279dcb, 2026-08-24); deps in `/tmp/ai-code-el-elpa`
- ERT, first measurement: `Ran 1492 tests, 1440 results as expected, 39 unexpected, 13 skipped`
  — all 39 pre-existing, all outside the touched area (mcp-http-server, backends-infra,
  editor-viewport, harness, session-dashboard)
- ERT, corrected measurement (the one the gauntlet gates on):
  `Ran 1492 tests, 1466 results as expected, 13 unexpected, 13 skipped`.
  26 of the original 39 were `ai-code-mcp-http-server` / `ai-code-mcp-agent` failures
  caused by a port already bound by a concurrent run, not by the repository. Re-measured
  on a stashed (pristine) tree with no concurrent Emacs; the surviving 13 names are
  byte-for-byte the ones listed in `test/run_ai_code_org_section_scope_gauntlet.sh`.
- checkdoc on `ai-code-change.el`, `ai-code-discussion.el`, `ai-code-prompt-mode.el`: clean
- byte-compile warnings: `ai-code-change.el` **0**; `ai-code-prompt-mode.el` 9 pre-existing
  `when-let`/`if-let` obsolescence warnings (Emacs 31.1 only; CI runs an older Emacs).
  `byte-compile-error-on-warn` therefore cannot gate locally — warning **counts** are
  compared against this baseline instead.
