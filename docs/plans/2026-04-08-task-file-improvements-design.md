# Task File Improvements Design

## Summary

Two improvements to `ai-code-create-or-open-task-file` in `ai-code-prompt-mode.el`:

1. **Enhanced completing-read** - Show branch, date metadata as annotations
2. **Template selector** - Choose task type (bug/feature/investigation/review/default) at creation

## Motivation

Task files in `.ai.code.files/` serve as development logs and knowledge base for AI-assisted coding sessions. Current pain points:

- **Discovery**: Only filename and modification time are visible when selecting tasks; no metadata context
- **Template rigidity**: All tasks use the same template (Task Description / Investigation / Code Change), but different task types need different structures

## Design

### 1. Enhanced completing-read Annotations

**Current behavior**: Candidates show only filenames sorted by modification time.

```
fix_auth_bug.org
task_20260401_add_caching.org
scratch.org
```

**New behavior**: Append branch and date as right-aligned annotations via `completion-extra-properties :annotation-function`.

```
fix_auth_bug.org                [kang_feat_11]  2026-04-08
task_20260401_add_caching.org   [main]          2026-04-01
scratch.org
```

**Implementation**:

- New function `ai-code--task-file-annotation` that reads `#+BRANCH:` and `#+DATE:` from file headers
- Cache parsed metadata in a local hash table during the completing-read call to avoid repeated file I/O
- Only parse the first 10 lines of each file (all metadata is in the header)
- Pass `:annotation-function` via `completion-extra-properties` in `ai-code--read-task-name`
- Gracefully handle missing metadata (no annotation if headers absent)

**Affected functions**:

- `ai-code--read-task-name` - Add annotation support
- `ai-code--task-file-candidates` - No change (still returns filename strings)

New functions:

- `ai-code--task-file-read-metadata (file)` - Parse #+BRANCH: and #+DATE: from first 10 lines
- `ai-code--task-file-annotation-function (metadata-cache ai-code-files-dir)` - Return closure for annotation

### 2. Template Selector

**Current behavior**: All tasks get the same template via `ai-code--initialize-task-file-content`.

**New behavior**: After entering task name, prompt for template type. Each type generates different org sections.

**Template definitions**:

```elisp
(defcustom ai-code-task-templates
  '((default      . "Default")
    (bug          . "Bug Fix")
    (feature      . "Feature")
    (investigation . "Investigation")
    (review       . "Code Review"))
  "Alist of task template types.
Keys are symbols, values are display labels for completing-read."
  :type '(alist :key-type symbol :value-type string)
  :group 'ai-code)
```

**Template sections by type**:

| Type | Sections |
|------|----------|
| `default` | Task Description, Investigation, Code Change (current behavior) |
| `bug` | Bug Description, Reproduction Steps, Root Cause Analysis, Fix, Verification |
| `feature` | Requirements, Design, Implementation, Testing |
| `investigation` | Question, Findings, Conclusion |
| `review` | PR Link, Review Notes, Action Items |

**Implementation**:

- New function `ai-code--read-task-template-type` - completing-read from `ai-code-task-templates`, default to `default` on empty input
- New function `ai-code--task-template-sections (type)` - Return list of section headings for given type
- Modify `ai-code--initialize-task-file-content` to accept a `template-type` parameter
- Add `#+TEMPLATE:` header to generated files for future reference
- Modify `ai-code-create-or-open-task-file` to call template selection between task name and URL prompts

**New creation flow**:

```
1. Enter task name          (existing)
2. Select template type     (NEW - completing-read, default on empty)
3. Enter URL                (existing)
4. Confirm filename         (existing)
5. Select directory         (existing)
6. Generate file            (modified - template-aware sections)
```

## File Changes

All changes in `ai-code-prompt-mode.el`:

| Function | Change |
|----------|--------|
| `ai-code--read-task-name` | Add `:annotation-function` |
| `ai-code--initialize-task-file-content` | Accept `template-type` param, dispatch to template sections |
| `ai-code-create-or-open-task-file` | Add template selection step |
| `ai-code--open-or-create-task-file` | Pass template-type through |

New functions (all in `ai-code-prompt-mode.el`):

| Function | Purpose |
|----------|---------|
| `ai-code--task-file-read-metadata` | Parse #+BRANCH: / #+DATE: from file header |
| `ai-code--task-file-annotation-function` | Annotation closure for completing-read |
| `ai-code--read-task-template-type` | Prompt user for template type |
| `ai-code--task-template-sections` | Return section headings for template type |

## Backward Compatibility

- Existing task files are unaffected (no metadata = no annotation, opens normally)
- `default` template produces identical output to current behavior
- Empty input at template selection = `default` (zero friction for users who don't care)
- `ai-code-task-templates` is customizable; users can add/remove types

## Out of Scope

- Task status tracking (TODO/DONE states)
- Automatic session ID extraction (backends too heterogeneous)
- Session log auto-appending
- Reverse links from notes to task files
- Tag/category system
- Task search beyond completing-read
