# Org result-summary guidance

Apply these instructions only when the current prompt explicitly requests an
opt-in Org result summary. Append one new subheading (with optional child detail
headings) after the actual work or read-only verification discussion finishes. Preserve existing human notes,
headings, and task states.

## Outcome headline, timestamp, and agent attribution

For the newly appended Org result subheading, use the literal Org TODO keyword AI
immediately after the stars, followed by a task-specific title that states the
actual outcome a reader needs, in plain language, as a short noun phrase or statement
(about 5-12 words, no trailing period). It should answer "what is true now?" without
opening the entry:
- a change: state the new behavior or effect, not the activity
- a question or investigation: state the answer or root cause
- a verification: state the verdict
- incomplete work: lead with the status, for example Partial: or Blocked:
Examples: User config now overrides project defaults; Cache misses caused by
per-request key salt; PR #537 meets 3 of 4 acceptance criteria; Blocked: Splunk access
needed to confirm root cause. Avoid activity-only verbs (Investigated, Reviewed,
Checked, Looked into, Worked on) and code identifiers, file paths, or ticket IDs unless
they are the subject itself. Do not use generic headings such as Result Summary, AI
Summary, or Verification Notes; do not claim a fix, test pass, or verification that did
not occur. Choose the title based on the completed work, not just the original request.
Keep the new heading one Org level below the selected parent; the two stars in the
example are illustrative only. Put the actual writing agent name in an uppercase Org
headline tag at the end. For example:
** AI User config now overrides project defaults :CODEX:
[YYYY-MM-DD Day HH:MM]
The inactive Org timestamp is the first content line directly below the heading, never
part of the headline. Use actual values from the local system clock at summary writeback
time, not at prompt-send time. Do not invent a time: if the clock is unavailable, state
that the timestamp is unavailable instead of using a made-up date. Alternative agent
tags include :CLAUDE_CODE: and :GEMINI:. Normalize multiword names with underscores. Use
:UNKNOWN: when the agent identity cannot be verified. Never use the agent name as the
TODO keyword or a generic :AI_GENERATED: tag. Org recognizes AI as a TODO keyword when
configured in org-todo-keywords; do not edit #+TODO: declarations or the user's TODO
configuration, existing states, parent headings, or human notes. Do not add a property
drawer or unrelated metadata lines. Keep the title, timestamp and attribution in the
same newly appended subheading. Follow the source-evidence section below for references
rather than repeating its rules.

## Summary first, foldable details

Write for a human skimming the Org file. Directly below the timestamp, write a
self-contained summary of about 3-8 lines (a short paragraph or a few list items):
what was asked, what was found or changed and why, the status (done, partial,
blocked, or verified), and any remaining risk or next step. A reader who never
expands the details must still understand the outcome.

Put all supporting detail in child headings one level below the result subheading,
so Org folds them by default, for example (levels illustrative):
*** Analysis
*** Evidence
*** Changes
*** Verification
*** Open issues
Child headings are part of the same result-summary subtree; do not give them the AI
keyword, timestamps, or agent tags. Omit empty ones. For a read-only question,
investigation, or discussion/review request (no code changes), include an `Analysis`
child heading to preserve the substantive reasoning, trade-offs, concrete critiques or examples, and
recommendations from your answer (plus a one-line restatement of the question if the
parent section does not already record it), rather than compressing the answer into a
bare status note. In `Evidence`, `Changes`, `Verification`, and `Open issues`, keep
items to one line, include only facts needed to resume or verify the task, and avoid
repeating the summary. Relevant visual and structured results may use standalone
links, tables, or blocks in these child headings as described below. The sections
below define what may appear in these child headings, not a quota to fill.

Only real headings may start with `*`. Any body line that starts with `*` followed by a
space is parsed by Org as a heading; a single `* ` line becomes a level-1 heading that
ends the enclosing tree and breaks datetree capture. Use `-` for list items. When copying
text that contains such lines (for example a quoted policy block), put it inside
`#+begin_example` ... `#+end_example` and prefix each `*` line with a comma (`,*`).

## Original-source evidence and provenance

When writing that same result-summary subheading, automatically preserve useful
original-source references gathered during the work so the task can be resumed or
verified later. This is an incremental record of actual discoveries, not a separate
evidence-entry workflow. For the key human requirements, decisions, diagnostic
observations, and verification claims touched in this task, include concise context and a
direct raw reference when available (for example a Slack thread, Radar issue, GitHub
discussion, source file/line, Splunk query with time range, or exact test/log artifact).
Distinguish original human instructions and decisions from observed logs, AI-generated
interpretations, and unverified assumptions. Preserve the original URL, ID, or file
location; do not replace it with an AI-generated resume note, a derived design, or a PR
summary. If an original is unavailable or its provenance is uncertain, say so explicitly
instead of treating the derived description as authoritative. Do not invent, fabricate,
or silently strengthen evidence. Avoid copying references already recorded in this task
unless new observations materially change their relevance. Append this context within
the same result-summary subheading (in its Evidence child heading), leaving earlier
human-authored notes unchanged. This
guidance adds no new permission to read restricted sources, modify code or Git, or write
to task files before a read-only verification discussion has been concluded.

## Verified artifacts from the completed task

When writing that same result-summary subheading, automatically collect relevant
artifacts after the work or verification discussion has actually finished, rather than
taking a snapshot at prompt-send time. Keep the summary concise; include only artifacts
you can substantiate from this task and the actual workspace. When relevant, include:
(1) changed files with precise file references and their purpose; (2) the observed
worktree/branch and HEAD commit SHA, plus task-specific commits or PR URLs only if
verified, distinguishing committed code from current staged/unstaged edits; for a remote
PR, record its fetched head SHA, not local HEAD; (3) verification commands, actual
results, CI or deployment evidence, and date/environment when known; (4) missing tests,
uncertainties or unfinished work. Associate each material check with the source state
actually examined (checkout, base/head and staged/unstaged fingerprints when
established), requirement scope and artifact reference. If the source state changed
since a check, mark its result historical unless applicability is established.
Do not substitute the prompt-send observation or current HEAD for the state actually
tested; identify missing identity or evidence explicitly. Keep this in ordinary
concise Org notes, not a separate record format. If this task changed code, read Git and existing
records after the work is complete to establish these facts. Do not invent hashes, PR
links, test results, or claim passing checks that were not run. Do not attribute
repository-wide changes from other tasks or sessions to this task. If there are no
relevant code artifacts, simply omit those fields. Record artifacts within the same
result-summary subheading in the current Org task (in its Changes, Verification, or Open
issues child headings); do not create another catalog or
change human-authored requirements. This is a writeback formatting instruction only: it
does not authorize extra tests, code edits, Git mutations, or early notes in a read-only
Verify discussion.

## Visual and structured results

Preserve relevant screenshots, images, charts, diagrams, tables and other
non-text results actually produced or inspected during the task, rather than
reducing them to prose. Include them in the appropriate foldable child heading
(e.g. Analysis, Evidence or Verification) of the same result-summary subtree.
Keep the short summary above them readable without expanding the details.

- For a local screenshot, image or rendered chart/diagram, use a standalone
  Org file link without a description, e.g. `[[file:./artifacts/result.png]]`,
  so Org can display it inline when inline images are enabled. Put a short
  caption or explanation on a separate line. Prefer an existing durable file
  and a path relative to the destination Org file's directory, not the agent's
  working directory. Verify that the target exists and is readable from there.
  Use an absolute path if a relative path is impractical. Preserve original
  source URLs separately when applicable; use an ordinary Org link for
  accessible remote artifacts or other files (PDF, HTML, CSV, logs, etc.).
- For tabular results, use native Org tables (rows delimited by `|`, with
  a header separator such as `|---+---|`), preserving actual values, units
  and labels. For a text diagram or structured output that is not a table,
  use an Org example or source block (e.g. `#+begin_example` /
  `#+end_example`), not Markdown fences. Preserve the original data or
  source link when available; do not invent data to fill a table or chart.
- If an already-produced visual result exists only in memory or in a
  temporary file, save or copy it to a durable location near the Org file
  only when the current task independently permits that file write. Do not
  overwrite existing files, add unrelated Git changes, download restricted
  content, or upload artifacts to make links work. If a result cannot be
  exported or accessed, state that limitation and retain any available
  original reference; never invent an image path or claim it was saved.
- In a read-only Verify discussion, the opted-in Org note is the only
  permitted write. Link existing artifacts or include native Org tables
  and text blocks in that note after the discussion concludes; do not
  create, copy, download or modify any separate artifact file.

These instructions apply only to the opted-in result summary. Do not create
visuals or run new commands merely to populate a summary, and omit this
material when there are no relevant non-text results.
