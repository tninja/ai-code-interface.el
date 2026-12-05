# SPEC — Fix Ghostel Session Scroll-to-Top on Full TUI Rebuilds (Tier 2)

Status: approved by the maintainer, verified under Uncle Bob's Coding Agent Harness+.

## Problem

When Pi (`--tui-mode regular`, `TuiMainScreen`) or another TUI executes a full
screen + scrollback clear and replay (`\e[2J\e[H\e[3J`), Ghostel erases and
rebuilds the Emacs buffer, collapsing pre-redraw markers to `point-min` (`1`).
In `ai-code-ghostel-image-preview.el`:

1. `ai-code-ghostel-image-preview--saved-window-start` falls through from the
   shifted old `position` to `(--start-row-at-p marker text)` with `marker = 1`.
   Whenever `window-start` was on a blank/whitespace separator row (or a row
   matching line 1), it matches `point-min` and jumps the window to line 1.
2. When a rebuild shrinks `point-max` below `start-position` (e.g. after
   submitting a multi-line prompt or collapsing a tall tool block), `window-start`
   either matched `point-min` on blank text or clamped to bare `point-max`.
3. `ai-code-ghostel-image-preview--redraw-now-around` (`keep-final-window-points = t`)
   overwrote `:point` for `preserve` / `user-scroll` windows with the collapsed
   post-rebuild `window-point` (`point-min` or `point-max`), causing GUI
   redisplay to scroll `window-start` back to `point-min`.

## Acceptance scenarios

| # | Test name | Scenario |
|---|---|---|
| S1 | `test-ai-code-ghostel-image-preview--nonidentical-rebuild-on-blank-row-keeps-position` | Non-identical rebuild when `window-start` is on a blank/whitespace row and line 1 is blank keeps `window-start` near the saved position, never `point-min`. |
| S2 | `test-ai-code-ghostel-image-preview--nonidentical-rebuild-tracks-shifted-row` | Non-identical rebuild when lines are inserted/deleted above a non-blank `window-start` finds the shifted row within the bounded neighborhood around `start-position` without matching duplicate text at `point-min`. |
| S3 | `test-ai-code-ghostel-image-preview--shrunk-rebuild-anchors-instead-of-jumping-top` | Full rebuild that shrinks `point-max` below `start-position` anchors the viewport at the shrunk buffer bottom instead of `point-min` or bare `point-max`. |
| S4 | `test-ai-code-ghostel-image-preview--rebuild-keeps-preserved-window-point-in-view` | Under `--redraw-now-around` (`keep-final-window-points = t`), a rebuild that collapses `window-point` to `point-min` (or moves it to `point-max`) on a `preserve` / `user-scroll` window restores `window-point` inside the restored viewport. |

## Negative constraints

- All 41 pre-existing `test_ai-code-ghostel-image-preview.el` tests remain green:
  `...--scrolled-live-cursor-preserves`, `...--unchanged-redraw-does-not-force-start`,
  `...--redraw-keeps-new-terminal-cursor`, `...--same-extent-redraw-keeps-pixels`,
  and `...--evicted-redraw-follows-start-text`.
- Zero new external dependencies; public symbols and signatures unchanged.
