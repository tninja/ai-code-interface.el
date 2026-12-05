# SPEC — Pi Out-of-the-Box UX & MCP Codemode (Tier 2)

Status: approved by the maintainer, under TDD + Gauntlet verification.

## Goal

Improve the out-of-the-box Pi (`ai-code-pi.el` + `ai-code-mcp-agent.el`) user
experience—especially tool-calling stability and parallel batching on Gemini
models, plus Pilish-inspired Emacs compose and follow-up ergonomics—without
auto-detecting credentials or auto-injecting model/thinking/trust flags at
startup.

## Behaviour contract

### B1 — Pi MCP `codemode` exposure with direct harness anchors (`ai-code-mcp-agent.el`)

- `ai-code-mcp-agent-pi-exposure` (defcustom, default `"codemode"`): server-level
  exposure passed to `pi.registerMcpServer` (`"codemode"`, `"deferred"`,
  `"direct"`, or `"hidden"`).
- `ai-code-mcp-agent-pi-tool-exposure` (defcustom, default
  `'(("diagnostics_baseline" . "direct") ("get_diagnostics" . "direct") ("get_org_heading_context" . "direct"))`):
  alist of `(TOOL-OR-PATTERN . EXPOSURE)` emitted as `toolExposure` when
  non-empty and omitted when `nil`.
- Invalid exposure strings or malformed entries signal `error` rather than
  emitting invalid JavaScript or unsupported Pi MCP values.
- Bearer token continues to be read from `process.env[TOKEN_ENV_VAR]` at runtime
  with zero secret material written to disk.

### B2 — Startup switches remain model-neutral and trust-neutral by default (`ai-code-pi.el`)

- `ai-code-pi-project-trust` (defcustom, default `nil`):
  - `nil` appends no project-trust flag.
  - `'approve` appends `"--approve"`.
  - `'no-approve` appends `"--no-approve"`.
- Explicit `-a`, `--approve`, `-na`, or `--no-approve` in switches takes
  precedence and suppresses appending a second flag.
- Startup switches never inspect `GEMINI_API_KEY` or other credential variables
  and never auto-append `--model`, `--models`, `--provider`, or `--thinking`.

### B3 — Follow-up queueing and session keybinding (`ai-code-backends-infra.el`, `ai-code-pi.el`)

- `ai-code-backends-infra--submit-return-function` (internal dynamic variable,
  default `nil`): when bound to a function, `ai-code-backends-infra--submit-prompt`
  calls it instead of `ai-code-backends-infra--terminal-send-return`, sharing
  the single prompt-submission pipeline (MCP source refresh, paste policy,
  submission delay, prompt history note, last-accessed buffer).
- `ai-code-pi-follow-up-sequence` (defcustom, default `"\e[13;3u"`): Kitty
  `Alt+Enter` sequence recognized by Pi (`app.message.followUp`, which submits
  immediately when idle and queues a follow-up when streaming or compacting).
- `ai-code-pi-send-while-busy` (defcustom, default `'steer`):
  - `'steer`: `ai-code-pi-send-command` submits with standard Return.
  - `'follow-up`: `ai-code-pi-send-command` submits with
    `ai-code-pi-terminal-send-follow-up`.
  - Any other value signals `user-error`.
- `ai-code-pi-send-follow-up` (autoloaded interactive command): always submits
  its line with `ai-code-pi-terminal-send-follow-up`.
- Session `:post-start-fn` chains MCP's `:post-start-fn`, binds `M-<return>` in
  `ai-code-backends-infra--session-keymap` to `ai-code-pi-terminal-send-follow-up`,
  and wires `ai-code-editor-viewport--submit-function` so viewport submissions
  also respect `ai-code-pi-send-while-busy`.

### B4 — Compose viewport trigger and slash command helper (`ai-code-pi.el`)

- `ai-code-pi-compose-sequence` (defcustom, default `"\x07"`): `Ctrl+G`, opening
  Pi's external editor (`ai-code-editor-viewport`) without Emacs `C-g`
  (`keyboard-quit`) interception.
- `ai-code-pi-compose` (autoloaded interactive command): resolves the target Pi
  session buffer (using the current buffer when already in a live Pi session
  without `FORCE-PROMPT`, otherwise resolving via
  `ai-code-backends-infra--resolve-session-buffer`), refreshes MCP source
  context when invoked from a non-session buffer, remembers the session, touches
  the MCP session token, and sends `ai-code-pi-compose-sequence`. Signals
  `user-error` (`"No Pi session for this project"`) when no session exists.
- `ai-code-pi-slash-command` (autoloaded interactive command): reads or accepts a
  Pi slash command, prefixes `"/"` when missing, rejects blank input with
  `user-error`, and sends with standard Return even when
  `ai-code-pi-send-while-busy` is `'follow-up`.

### B5 — Documentation (`README.org`)

- Document Pi's `codemode` + direct-anchor `toolExposure` MCP setup,
  `ai-code-pi-compose`, `M-<return>` / `ai-code-pi-send-follow-up` /
  `ai-code-pi-send-while-busy`, `ai-code-pi-slash-command`,
  `ai-code-pi-project-trust`, and a manual copy-paste Gemini setup recipe.

## Acceptance scenarios

| # | Test name | Scenario |
|---|---|---|
| S1 | `ai-code-test-mcp-agent-pi-extension-source-reads-token-from-env` | Default extension sets `exposure: "codemode"`, emits the 3 direct anchors in `toolExposure`, and reads token from `process.env`. |
| S2 | `ai-code-test-mcp-agent-pi-extension-source-respects-custom-exposure` | Custom `exposure: "direct"` and `nil` `toolExposure` emit `exposure: "direct"` and omit `toolExposure`. |
| S3 | `ai-code-test-mcp-agent-pi-extension-source-rejects-invalid-exposure` | Unsupported exposure values or malformed `toolExposure` entries fail closed with `error`; valid patterns serialize cleanly as valid JS. |
| S4 | `ai-code-test-pi-startup-switches-stay-model-and-trust-neutral` | Default switches stay `("--tui-mode" "regular")` even when `GEMINI_API_KEY` is set. |
| S5 | `ai-code-test-pi-startup-switches-project-trust-and-precedence` | `approve` / `no-approve` append `--approve` / `--no-approve`; explicit `-a`/`--approve`/`-na`/`--no-approve` win without duplication. |
| S6 | `ai-code-test-pi-send-command-respects-busy-policy-and-follow-up` | `steer` uses Return, `follow-up` and `ai-code-pi-send-follow-up` send `Alt+Enter` and touch MCP token; invalid policy signals `user-error`. |
| S7 | `ai-code-test-pi-post-start-chains-mcp-and-binds-follow-up-key` | `:post-start-fn` invokes MCP post-start, binds `M-<return>`, and wires viewport submit to respect `ai-code-pi-send-while-busy`. |
| S8 | `ai-code-test-pi-compose-sends-ctrl-g-and-refreshes-context` | `ai-code-pi-compose` refreshes source context from source buffers, skips self-refresh inside session buffers, touches MCP, sends `\x07`, and errors when missing. |
| S9 | `ai-code-test-pi-slash-command-normalizes-and-uses-standard-return` | `ai-code-pi-slash-command` normalizes `"model"` -> `"/model"`, rejects blank input, and forces standard Return even under `follow-up` policy. |

## Disclosed existing test update

`test/test_ai-code-mcp-agent.el:872`
(`ai-code-test-mcp-agent-pi-extension-source-reads-token-from-env`) asserted the
previous `exposure: "direct"` default and is updated for S1; S2 explicitly
covers `"direct"`.

## Negative constraints

- Zero automatic Gemini or provider flag/config injection or startup auth probes.
- Existing public function signatures and default CLI argv remain compatible.
- Concurrent Pi sessions retain isolated extension files and bearer tokens.
- Zero new external packages.

## Pre-edit verification baseline

- Base commit: `faad9277ba7db7759a6c3a351b65eeaf8d6abbe5`
- Emacs MCP `diagnostics_baseline`: 0 diagnostics across open project buffers.
- Focused ERT (`test_ai-code-pi.el` + `test_ai-code-mcp-agent.el`): 35/35 passed.
- Full ERT suite: `Ran 2010 tests, 1995 results as expected, 2 unexpected, 13 skipped`
  (`test-ai-code-editor-viewport-transport--auto-submit-waits-for-helper-release`,
  `test-ai-code-editor-viewport-transport--ensure-helper-round-trips-through-pty`).
- Byte-compile warnings on `ai-code-mcp-agent.el`, `ai-code-backends-infra.el`,
  `ai-code-pi.el`, `test_ai-code-pi.el`: 0; `test_ai-code-mcp-agent.el`: 5
  pre-existing `when-let` obsolescence warnings on Emacs 31.1.

## Appendix: Visible SPEC revision from Gauntlet finding

During the full-suite Gauntlet run,
`ai-code-session-link-test-linkify-session-region-prefilters-elisp-hyphen-symbols`
failed because quoting the bare symbol `'follow-up` in `ai-code-pi-send-while-busy`
interned `"follow-up"` into Emacs's global `obarray`. Because
`ai-code-session-link--elisp-symbol-candidate-p` checks `(intern-soft candidate)`,
interning bare `follow-up` caused ordinary English prose `"follow-up"` in
session transcripts to be falsely linkified as an Elisp symbol.

Revision applied (append-only): `ai-code-pi-send-while-busy` uses the
unhyphenated symbol `'followup` (matching Pilish's `followup` naming) instead of
`'follow-up`, and S6 additionally asserts `(null (intern-soft "follow-up"))`
after loading `ai-code-pi`.
