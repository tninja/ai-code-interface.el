# Prompt Editing Enhancements — Approved Specification

- Date: 2026-08-25
- Harness: Uncle Bob's Coding Agent Harness+ (Tier 2)
- Source state at approval: `e9d1981`
- Spec approval: obtained (human approved before implementation)

## Motivation

The user's primary future workflow is prompt editing inside Emacs, in task files
under `.ai.code.files/`. Measured facts from real usage (not this repository):

- 91 task files in one repository; largest 1923 lines.
- Heading depth: 758 x `****`, 100 x `*****`, 17 x `******`, 5 x `*******`.
- 218 `src` blocks and 76 `example`/`quote` blocks.
- Cross-repository prompt corpus: 30,557 lines (24,015 in one repository).
- Zero CJK characters across all 91 task files.
- TODO keywords used ~18 times total, so agenda-style workflows add little value.
- `@` tokens are dominated by Java annotations: `@Ignore` 41, `@Override` 26,
  `@Deprecated` 19, `@NotNull` 17, `@Bean` 9. Roughly half of all `@` tokens are
  not file references.

Current behavior: every typed `@` fires a blocking `completing-read`, including
inside pasted Java code.

## Environment facts verified before implementation

| Fact | Value |
|---|---|
| `helm-mode` | `t`; `completion-in-region-function` wrapped by `helm--completion-in-region` |
| `helm-mode-handle-completion-in-region` | `t` |
| `helm-mode-no-completion-in-region-in-modes` | `nil` (supported opt-out, `helm-mode.el:1937`) |
| `company` 0.10.1 | loaded, includes `company-capf`; `global-company-mode` is `nil` |
| `completion-styles` | `(basic partial-completion emacs22 initials)`; `flex` available built-in |
| `flyspell-mode` | `t` in org buffers |
| `writegood-mode` 2.2.0 | already active in derived modes; `org-mode-hook` runs for derived modes (verified) |
| `org-startup-folded` | `showeverything` |
| `helm-imenu` | available; `org-mode-hook` sets `imenu-create-index-function` to `org-imenu-get-tree` |
| `visual-fill-column`, `olivetti` | installed |
| `rg` | `/opt/homebrew/bin/rg` |
| `helm-org`, corfu, tempel, jinx, org-modern | not installed |

Org primitives verified `fboundp`: `org-in-src-block-p`, `org-element-context`,
`org-get-outline-path`, `org-narrow-to-subtree`, `org-tree-to-indirect-buffer`,
`org-content`, `org-num-mode`, `org-indent-mode`,
`org-insert-structure-template`.

## Baseline (must not regress)

```
Ran 1419 tests, 1393 results as expected, 13 unexpected, 13 skipped (40.18 sec)
```

Pre-existing failures, unrelated to prompt editing:

```
ai-code-test-grill-autoloaded-entry-loads-harness
ai-code-test-harness-loads-after-agile-without-recursion
ai-code-test-session-dashboard-open-diff-uses-magit-status-setup-buffer
test-ai-code-backends-infra--toggle-or-create-session-reuse-cleans-unused-launch
test-ai-code-backends-infra-resolve-session-context-includes-runtime-state
test-ai-code-backends-infra-resolve-session-target-does-not-prefill-prompt-buffer-filename
test-ai-code-backends-infra-resolve-session-target-first-session-defaults-outside-git
test-ai-code-backends-infra-resolve-session-target-first-session-uses-branch
test-ai-code-backends-infra-resolve-session-target-prefers-explicit-instance
test-ai-code-backends-infra-toggle-or-create-session-default-process-table
test-ai-code-editor-viewport--display-below-from-side-uses-normal-window
test-ai-code-editor-viewport--display-side-from-horizontal-side-uses-normal-window
test-ai-code-editor-viewport--display-side-from-wide-lateral-side-uses-normal-window
```

Acceptance: still exactly 13 unexpected results, with the same names.

### Known pre-existing tooling bug (out of scope)

`test/test_00-bootstrap.el:23` passes full directory paths to `version<`, which
signals `Invalid version syntax` when more than one version of `transient` is
installed. CI installs exactly one version, so CI is unaffected. Local runs use
an isolated `package-user-dir` as a workaround. This file is not modified by this
work.

## Dependencies

No new dependencies. `Package-Requires` is unchanged. Every capability uses a
built-in or an already-installed soft dependency, gated with `fboundp` or
`(require ... nil t)` following existing repository convention.

## File placement

`ai-code-prompt-mode.el` is already 903 lines, above the 800-line maximum in the
coding style rules. Rather than growing it, four cohesive modules are added:

| File | Group |
|---|---|
| `ai-code-prompt-reference.el` | A: `@` gating and inline completion |
| `ai-code-prompt-nav.el` | B: navigation |
| `ai-code-prompt-writing.el` | C: writing experience |
| `ai-code-prompt-reuse.el` | D: corpus and snippet reuse |

Trade-off: four new files add four `require` statements, but keep each module
under the size limit and confine each group's change radius.

## Scenarios

```gherkin
Feature: A - @ reference gating and inline completion
  Scenario: Java annotation inside a src block does not trigger
    Given point is inside "#+begin_src java" after typing "@Override"
    When  the reference guard is consulted
    Then  it returns nil and no completion UI appears

  Scenario: Annotation in an example block does not trigger
    Given point is inside "#+begin_example" after "@Deprecated"
    Then  the guard returns nil

  Scenario: Email-like text does not trigger
    Given the buffer contains "mail tninja@" with point after "@"
    Then  the guard returns nil because "@" follows a word character

  Scenario: Real reference at word start triggers
    Given point follows whitespace or beginning-of-line and then "@"
    Then  the guard returns t and candidates are offered

  Scenario: Inline, non-blocking completion inside prompt mode
    Given ai-code-prompt-mode is enabled and helm-mode is on
    Then  the mode symbol is present in helm-mode-no-completion-in-region-in-modes
    And   completion-styles includes flex buffer-locally
    And   other buffers' helm behavior is unchanged

  Scenario: Explicit blocking selector remains available
    When  ai-code-prompt-complete-reference is invoked
    Then  the full helm selector opens regardless of the guard

Feature: B - navigation in deep task files
  Scenario: Jump to a heading by outline path
    Given a task file with a 4-level-deep heading
    Then  candidates present the full outline path and jumping moves point

  Scenario: Focus and restore a subtree
    When  ai-code-prompt-focus-subtree runs then runs again
    Then  the buffer narrows to the subtree, then is restored

  Scenario: Task files fold by default, other org files do not
    Given org-startup-folded is showeverything globally
    When  a file under .ai.code.files is opened in prompt mode
    Then  it folds to the configured level
    And   a plain org file outside that directory stays fully expanded

Feature: C - long-form writing
  Scenario: flyspell ignores code inside blocks
    Given flyspell is active in a task file
    Then  the check predicate returns nil inside src and example blocks
    And   returns t in ordinary prose

  Scenario: Wrap pasted logs in an example block
    Given a region of pasted log text
    When  ai-code-prompt-wrap-region-in-block runs
    Then  the region is enclosed in #+begin_example/#+end_example

  Scenario: Block marking is reachable
    Then  ai-code--mark-prompt-block has a binding in ai-code-prompt-mode-map

Feature: D - reuse from the existing corpus
  Scenario: Search current repo corpus by default
    Then  the search root is the current repository's .ai.code.files

  Scenario: Prefix argument widens to all known corpora
    When  invoked with a prefix argument
    Then  all known .ai.code.files roots are searched

  Scenario: Selected historical prompt is inserted at point
    Then  the chosen text is inserted into the current buffer at point

  Scenario: Snippets are discoverable by description
    Then  candidates show snippet descriptions, not key abbreviations

  Scenario: Context helpers return live values
    Then  file, branch, and defun helpers return current context or nil safely
```

## Negative constraints

1. Global helm behavior unchanged. No edit to `helm-mode`, its advice, or
   `helm-mode-handle-completion-in-region`; opt-out is by mode symbol only.
2. Global `org-startup-folded` unchanged. Folding applies only to prompt-mode
   task files.
3. `global-company-mode` stays `nil`. Company is enabled buffer-locally only.
4. No new hard dependency. `Package-Requires` unchanged.
5. Send path untouched: `ai-code--send-prompt`, `ai-code--insert-prompt`,
   `ai-code--write-prompt-to-file-and-send`, and the suffix providers.
6. `ai-code-prompt-send-block` behavior on `C-c C-c` preserved.
7. No new binding may shadow an existing `org-mode` command in
   `ai-code-prompt-mode-map`; asserted by test.
8. All existing prompt-mode and input tests keep passing unchanged, including the
   four existing capf and auto-trigger tests.
9. Every enhancement is opt-in or degrades silently when its soft dependency is
   absent.
10. The existing 58 snippets are neither modified nor removed.

## Gauntlet plan

| Layer | Command |
|---|---|
| Full test suite | ERT batch with isolated `package-user-dir` |
| Byte compilation | `batch-byte-compile` on new and changed files; no new warnings |
| Lint and documentation | `checkdoc` on new and changed files |
| Mutation | Persisted script, 5 scripted mutants on guard and folding predicates |
| Real execution | Live Emacs, real 1900-line task file, `@Override` in a src block and `@` at word start |
| Whitespace | `git diff --check` |

Entry point: `test/run_ai_code_prompt_editing_gauntlet.sh`, following the
existing `test/run_ai_code_issue_478_gauntlet.sh` pattern.

Negative control: before trusting the guard tests, confirm the suite fails when
the guard is stubbed to always return `t`.

## Out of scope

CJK typography; TODO/agenda workflows; retiring existing snippets; new hard
dependencies; changes to the backend send path; fixing the bootstrap
`version<` bug; `writegood-mode` enablement (already active).

## Revisions during implementation (append-only)

Recorded as they happened, so the spec reflects what was actually built rather
than only what was intended.

1. **Void `helm` option aborted mode activation.** `ai-code--prompt-setup-inline-completion`
   referenced `helm-mode-no-completion-in-region-in-modes`, which is unbound
   until helm loads, so activating the major mode signalled `void-variable`
   and left the buffer in `fundamental-mode`. The unit tests did not catch
   this because the *test file* declared the variable, masking the defect —
   a false green in my own harness. Fixed by declaring the variable in the
   implementation with a docstring, adding a `boundp` fail-safe, and removing
   the masking declaration from the test file. Covered by
   `ai-code-test-prompt-inline-completion-survives-void-helm-option`, which
   `makunbound`s the option first. Found only by the real-execution layer.

2. **Mutant M6 rewritten, then a genuine coverage gap fixed.** The original
   minimum-length mutant did not apply (over-escaped regex through
   `bash` + `perl`), which the gauntlet correctly reported as an error rather
   than a kill. The replacement mutant then *survived*, exposing that no test
   covered the corpus minimum-length filter. Fixed by adding
   `ai-code-test-prompt-reuse-excludes-short-fragments`, not by weakening the
   mutant.

3. **Mutant M2 was a vacuous kill.** It removed a `(not ...)` in a way that
   left unbalanced parens, so the "kill" was the suite failing to load, not the
   suite detecting a behavior change. Replaced with a paren-balanced mutant
   (`(or t (= sigil-pos (point-min)) ...)`) that keeps the file loadable and is
   killed by the existing word-boundary test
   `ai-code-test-prompt-reference-rejects-email-like-at`. The gauntlet's
   `MISSING -> KILLED` branch that permitted this is now a hard failure, in both
   the mutation layer and the negative control: a run that cannot complete is
   uninterpretable, never evidence.

4. **Negative control was initially blind.** Stubbing the guard via `perl`
   inserted `t` into the docstring slot rather than the function body, so the
   control stayed green while claiming to prove detection. Replaced with an
   appended overriding `defun` (verified to override even after `provide`), plus
   an explicit pre-check that the stub really makes the guard permissive before
   the control result is trusted. Now yields `unexpected=5`.

5. **Keybindings moved out of the mode body to load time**, so `describe-mode`
   and `where-is` report them before the mode has ever been activated.
   Bindings added: `C-c @`, `C-c j`, `C-c f`, `C-c b`, `C-c w`, `C-c h`,
   `C-c s`, alongside the existing `C-c C-c` and `C-c m`.

6. **Byte-compile layer was under-reporting.** It grepped only for `Warning:`,
   so a compile that *errored* on `Cannot open load file: magit` was reported as
   clean. Fixed by loading the bootstrap for `load-path` and adding an explicit
   `Error:` count plus a check that each `.elc` was actually produced.

7. **Unused `cl-lib` requires removed** from `ai-code-prompt-reference.el`,
   `ai-code-prompt-nav.el`, and `ai-code-prompt-writing.el` during the refactor
   review; none of the three uses a `cl-` symbol.

## Modularity review outcome

- `ai-code--prompt-inside-literal-block-p` has exactly one definition, in
  `ai-code-prompt-reference.el`, reused by the writing module's flyspell
  predicate — no semantic duplication of block detection.
- Both the capf and the `post-self-insert-hook` trigger call the single guard
  `ai-code--prompt-reference-position-p`, so the two paths cannot diverge.
- Dependency direction holds: the four new modules sit *below*
  `ai-code-prompt-mode.el` and none requires it. `ai-code-prompt-reuse.el`
  reaches `ai-code--git-root` through `declare-function` deliberately, because
  `ai-code-git.el` already requires `ai-code-prompt-mode`, so a `require` here
  would create a cycle.
- `ai-code--prompt-task-directory-name` prefers `ai-code-files-dir-name` from
  `ai-code-utils` and only falls back to the literal when that is unbound,
  which happens under isolated test loading, not in production.

## Revision 8: four modules merged into one

The spec originally split the work across four files, one per group. On review
each landed under 200 lines, which is small enough that the split cost more in
navigation and `require` bookkeeping than it bought in cohesion.

Merged as requested:

| Was | Now |
|---|---|
| `ai-code-prompt-reference.el` (129) | `ai-code-prompt-editing.el` (494) |
| `ai-code-prompt-nav.el` (130) | — same file, `;;;; Navigation` section |
| `ai-code-prompt-writing.el` (89) | — same file, `;;;; Writing` section |
| `ai-code-prompt-reuse.el` (193) | — same file, `;;;; Reuse` section |
| 4 test files (62 tests) | `test/test_ai-code-prompt-editing.el` (654, 62 tests) |

Both merged files sit well inside the 800-line ceiling, and the sections are
ordered by dependency so the reference guard still precedes its consumers.

Preserved deliberately:

- All 62 test names, verified identical to the pre-merge set by diffing the
  extracted `ert-deftest` names (62 before, 62 after, no delta).
- All 42 top-level definitions, verified the same way.
- The three `defgroup`s (`ai-code-prompt-nav`, `-writing`, `-reuse`), so
  existing `M-x customize-group` paths and any saved user settings keep working.
- `cl-lib` is required again, because the merged file inherits
  `ai-code--prompt-corpus-files`, which uses `cl-loop`. Revision 7 removed it
  only from the three modules that genuinely had no `cl-` call site.

Consumers updated: `ai-code-prompt-mode.el` now has a single
`(require 'ai-code-prompt-editing)` in place of four requires. The gauntlet's
file lists, all six mutant targets, and the negative-control target were
repointed at the merged file; no manifest, autoload file, or CI config listed
the old names, so nothing else needed changing.

Re-verified after the merge: gauntlet PASSED 8/8 with numbers identical to the
pre-merge run — focused ran=62 unexpected=0, full suite ran=1482 unexpected=13
(baseline 13), 6/6 mutants killed by failing assertions, negative control
unexpected=5, checkdoc 0, 7/7 real-execution assertions.
