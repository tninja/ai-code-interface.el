# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

ai-code-interface is an Emacs package that provides AI programming assistance through intelligent prompt generation and management. It's designed to work with Claude Code and other AI programming tools, offering context-aware code analysis, modification, and review capabilities.

## Architecture

### Core Module Structure

The package follows a modular architecture with specialized modules for different aspects of AI-assisted programming:

- **`ai-code-interface.el`**: Main entry point and transient menu system. Provides the unified interface (`C-c a`) and configuration options.
- **`ai-code-prompt-mode.el`**: Org-mode derived major mode for editing AI prompt files (`.ai.code.prompt.org`). Handles prompt insertion, formatting, and sending.
- **`ai-code-input.el`**: Input handling with Helm integration and history management. Provides `ai-code-read-string` function used throughout the package.
- **`ai-code-change.el`**: Code modification operations including context-aware changes, TODO implementation, and Flycheck error fixing.
- **`ai-code-discussion.el`**: Code analysis and explanation features including multi-level code explanation and exception investigation.
- **`ai-code-git.el`**: Git integration for diff analysis, blame investigation, and code review workflows.
- **`ai-code-agile.el`**: Agile development support including TDD cycles and refactoring guidance.

### Key Design Patterns

1. **Context-Aware Prompts**: All functions check for selected regions, current function context, and file information to generate intelligent prompts.

2. **Unified Prompt System**: All modules use `ai-code--insert-prompt` which:
   - Inserts prompts into repository-specific `.ai.code.prompt.org` files
   - Optionally auto-sends to Claude Code if `ai-code-auto-send-to-ai` is enabled
   - Adds timestamps and optional GPTel-generated headlines

3. **Modular Function Architecture**: Each module exports specific functions that follow the pattern:
   - Interactive functions with `;;;###autoload`
   - Helper functions with `--` naming convention
   - Context detection (region, function, file scope)

## Claude Code Integration

The package integrates with Claude Code through these aliases:
- `ai-code-cli-start` → `claude-code`
- `ai-code-cli-switch-to-buffer` → `claude-code-switch-to-buffer`
- `ai-code-cli-send-command` → `claude-code-send-command`

Key configuration variables:
- `ai-code-auto-send-to-ai` (default: t) - Auto-send prompts to Claude Code
- `ai-code-use-gptel-headline` (default: nil) - Generate smart headlines
- `ai-code-prompt-suffix` (default: nil) - Append text to all prompts

## Development Commands

### Testing and Validation

Since this is an Emacs package, testing is primarily done through manual testing in Emacs:

1. **Load the package**: `M-x eval-buffer` in each module file
2. **Test functions**: Use `M-x <function-name>` to test individual functions
3. **Check integration**: Use `C-c a` to test the main menu system

### Linting

Use Emacs built-in linting:
- `M-x checkdoc` - Check documentation strings
- `M-x elint-current-buffer` - Check for Emacs Lisp issues
- `M-x flycheck-mode` - Enable real-time syntax checking

### Building/Compilation

Byte-compile files for performance:
```elisp
(byte-compile-file "ai-code-interface.el")
(byte-compile-file "ai-code-change.el")
;; etc. for each module
```

## Key Implementation Details

### Prompt Generation Pattern

All prompt-generating functions follow this pattern:
1. Detect context (region, function, file)
2. Generate contextual information
3. Create formatted prompt with file paths and context
4. Call `ai-code--insert-prompt` to handle insertion and sending

### Context Detection

The package uses these Emacs functions for context awareness:
- `region-active-p` and `region-beginning/end` for selected text
- `which-function` for current function context
- `buffer-file-name` for file context
- `bounds-of-thing-at-point` for symbol/function boundaries

### YASnippet Integration

The package includes 49 predefined snippets in `snippets/ai-prompt-mode/` covering:
- Code generation (`codegen`, `create-function`, `create-class`)
- Code review (`code-review`, `review-logical-errors`)
- Documentation (`add-documentation`, `explain-code`)
- Architecture (`architecture-diagram`, `mermaid-architecture-diagram`)
- Performance (`optimize`, `improve-performance`)

### Git Integration Architecture

The Git module (`ai-code-git.el`) provides sophisticated diff analysis:
- Multiple diff types (staged, branch-range, commit-range)
- Magit transient integration
- Blame and log analysis
- Context-aware code review prompts

### Error Handling

The package includes comprehensive error handling:
- `user-error` for user-facing errors
- `unless` guards for required conditions (file existence, Git repository)
- `ignore-errors` for optional functionality
- Graceful fallbacks (e.g., Helm → completing-read)

## Working with This Codebase

### Adding New Features

1. **Choose the appropriate module** based on functionality
2. **Follow the naming convention**: `ai-code-<module>-<function>` for public functions
3. **Use context detection** to make prompts intelligent
4. **Add to transient menu** in `ai-code-interface.el`
5. **Include `;;;###autoload`** for interactive functions

### Extending Functionality

- **New snippets**: Add to `snippets/ai-prompt-mode/`
- **New AI integrations**: Modify aliases in `ai-code-interface.el`
- **New Git workflows**: Extend `ai-code-git.el` with Magit integration
- **New refactoring patterns**: Add to `ai-code-agile.el`

### Code Style

- Use `lexical-binding: t` in all files
- Follow Emacs Lisp conventions for docstrings
- Use `--` for internal functions
- Include comprehensive error handling
- Make functions context-aware when possible