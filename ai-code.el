;;; ai-code.el --- Agentic development environment (ADE) for Emacs -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; Assisted-by:
;; - CodexCLI:GPT-6.2
;; - AntigravityCLI:Gemini-4-Neon
;; - ClaudeCode:Opus-5.5
;; - PI:Gemini-4-Carbon
;; - GithubCopilotCLI:GPT-5.4
;; - MuseCode:Muse-Spark-1.2
;; - GeminiCLI:gemini-flash-3.5
;;
;; Version: 2.04
;; Package-Requires: ((emacs "29.1") (transient "0.9.0") (magit "2.1.0"))
;; URL: https://github.com/tninja/ai-code-interface.el

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; AI Code Interface is a lightweight, backend-agnostic Agentic Development
;; Environment (ADE) for Emacs.  It helps developers work with one or more
;; coding agents, manage their tasks and sessions, and review and verify
;; the resulting changes.
;;
;; Switch agents.  Keep your workflow.  Verify their work.
;;
;; Emacs editor context, Git worktrees, Magit and Org task files
;; provide a common development workflow across agents.  Native CLIs keep
;; their terminal UI, while external Emacs integrations can use their own
;; interfaces and protocols.  Each agent controls its runtime, tool
;; permissions and conversation history.
;;
;; URL: https://github.com/tninja/ai-code-interface.el
;;
;; Supported AI coding CLIs include:
;;   - OpenAI Codex
;;   - Pi
;;   - Antigravity CLI
;;   - Opencode
;;   - Claude Code
;;   - Muse Code
;;   - GitHub Copilot CLI
;;   - Kilo
;;   - Grok CLI
;;   - Goose CLI
;;   - Atlassian Rovo CLI
;;   - Cursor CLI
;;   - Kiro CLI
;;   - Open Interpreter CLI (Codex-compatible)
;;   - CodeBuddy Code CLI
;;   - Aider CLI
;;   - Gemini CLI
;;   - agent-shell
;;   - ECA (Editor Code Assistant)
;;
;; New User Quick Start:
;;   Install Ghostel (the default terminal backend) before starting a native
;;   CLI session, or explicitly select another installed terminal backend.
;;   1) Minimal setup:
;;
;;      (use-package ai-code
;;        :config
;;        (ai-code-set-backend 'codex)
;;        ;; Optional: use a narrower transient menu on smaller frames.
;;        ;; (setq ai-code-menu-layout 'two-columns)
;;        ;; Optional: hide session counts and tab badges.
;;        ;; (ai-code-session-attention-mode -1)
;;        (global-set-key (kbd "C-c a") #'ai-code-menu))
;;
;;   2) First 60 seconds:
;;      - C-c a a : Start the selected AI CLI session
;;      - C-c a c : Ask AI to change current function/region
;;      - C-c a q : Ask question only (no code change)
;;      - C-c a z : Jump back to active AI session buffer
;;
;; Basic configuration example:
;;
;; (use-package ai-code
;;   :config
;;   ;; use codex as backend, other options are 'pi, 'gemini, 'github-copilot-cli, 'open-interpreter, 'opencode, 'kilo, 'grok, 'goose, 'rovo, 'claude-code-ide, 'claude-code-el, 'claude-code, 'cursor, 'kiro, 'codebuddy, 'aider, 'agent-shell, 'eca
;;   (ai-code-set-backend 'codex) ;; set your preferred backend
;;   ;; Optional: use a narrower transient menu on smaller frames
;;   ;; (setq ai-code-menu-layout 'two-columns)
;;   (global-set-key (kbd "C-c a") #'ai-code-menu)
;;   ;; Optional: Use vterm or eat instead of the default Ghostel terminal.
;;   ;; (setq ai-code-backends-infra-terminal-backend 'vterm) ;; 'eat is another option
;;   ;; Optional: Disable @ file completion in comments and AI sessions
;;   ;; (ai-code-prompt-filepath-completion-mode -1)
;;   ;; Optional: Configure AI test prompting mode (e.g., ask about running tests/TDD) for a tighter build-test loop
;;   (setq ai-code-auto-test-type 'ask-me)
;;   ;; Optional: Disable numbered next steps for discussion prompts at send time
;;   ;; (setq ai-code-discussion-auto-follow-up-enabled nil)
;;   ;; Optional: Show candidates as you type in task file, using company
;;   ;; (add-hook 'ai-code-prompt-mode-hook #'ai-code-prompt-completion-setup)
;;   ;; Optional: Turn on auto-revert buffer, so that the AI code change automatically appears in the buffer
;;   (global-auto-revert-mode 1)
;;   (setq auto-revert-interval 1) ;; set to 1 second for faster update
;;   )
;;
;; Key Features:
;;   - Workspaces and sessions: Git worktrees, Emacs frame/tab actions,
;;     multiple concurrent sessions across backends, session tabs, a
;;     dashboard, and mode-line attention indicators.
;;   - Context engineering: editable prompts, source/region/function and
;;     Magit hunk context, Dired selections, file/symbol completion, and
;;     an optional built-in Emacs MCP server for supported agents.
;;   - Task continuity: Org task files for requirements, decisions, notes
;;     and evidence, with design, resume, handoff and independent review
;;     workflows that work across agents.
;;   - Human-supervised development: context-aware code changes, TDD,
;;     acceptance tests, refactoring, Magit diff and hunk annotations,
;;     PR review, and verification against original requirements.
;;   - One consistent interface: the C-c a transient menu provides agent
;;     and terminal selection, code actions and project utilities.
;;
;; Future Direction:
;;   Make workspaces easier to set up and revisit, improve session
;;   attention signals, and help developers inspect changes and reuse
;;   review and verification evidence.  Strengthen Org and MCP continuity
;;   across agents.  Build on Emacs, Git and Magit, keeping the everyday
;;   single-agent workflow simple as multi-agent supervision improves.
;;
;; Many of the context-aware code actions and agile workflows originated
;; in aider.el.

;;; Code:

(require 'org)
(require 'project)
(require 'tab-bar)
(require 'which-func)
(require 'magit)
(require 'transient)
(require 'seq)
(require 'subr-x)

(defgroup ai-code nil
  "Unified interface for multiple AI coding CLIs."
  :group 'tools)

;;;###autoload
(defcustom ai-code-menu-layout 'default
  "Layout used by `ai-code-menu`.
`default' keeps the original wide multi-column transient.
`two-columns' uses a narrower two-column transient with the same commands."
  :type '(choice (const :tag "Default multi-column menu" default)
                 (const :tag "Narrower two-column menu" two-columns))
  :group 'ai-code)

(require 'ai-code-backends)
(require 'ai-code-backends-infra)
(require 'ai-code-session)
(require 'ai-code-input)
(require 'ai-code-task)
(require 'ai-code-prompt-mode)
(require 'ai-code-prompt-completion)
(require 'ai-code-send)
(require 'ai-code-agile)
(require 'ai-code-grow)
(require 'ai-code-git)
(require 'ai-code-github)
(require 'ai-code-change)
(require 'ai-code-annotation)
(require 'ai-code-discussion)
(require 'ai-code-verify)
(require 'ai-code-design)
(require 'ai-code-codex-cli)
(require 'ai-code-aider-cli)
(require 'ai-code-github-copilot-cli)
(require 'ai-code-opencode)
(require 'ai-code-kilo)
(require 'ai-code-grok-cli)
(require 'ai-code-codebuddy-cli)
(require 'ai-code-utils)
(require 'ai-code-file)
(require 'ai-code-doc)
(require 'ai-code-harness)
(require 'ai-code-ai)
(require 'ai-code-mcp-server)
(require 'ai-code-notifications)
(require 'ai-code-onboarding)

;; Forward declarations for dynamically defined backend functions
(declare-function ai-code-cli-start "ai-code-backends")
(declare-function ai-code-cli-resume "ai-code-backends")
(declare-function ai-code-cli-switch-to-buffer "ai-code-backends")
(declare-function ai-code-cli-send-command "ai-code-backends" (command))
(declare-function ai-code-current-backend-label "ai-code-backends")
(declare-function ai-code-set-backend "ai-code-backends")
(declare-function ai-code-select-backend "ai-code-backends")
(declare-function ai-code-open-backend-config "ai-code-backends")
(declare-function ai-code-open-backend-agent-file "ai-code-backends")
(declare-function ai-code-upgrade-backend "ai-code-backends")

(defvar ai-code-mcp-agent-enabled-backends)
(declare-function ai-code-install-backend-skills "ai-code-backends")
(declare-function ai-code-backends-infra--session-buffer-p "ai-code-backends-infra" (buffer))
(declare-function ai-code-search-notes-with-ai "ai-code-prompt-mode")

;; Default aliases are set when a backend is applied via `ai-code-select-backend`.

;;;###autoload
(defcustom ai-code-use-gptel-headline nil
  "Whether to use GPTel to generate headlines for prompt sections.
If non-nil, call `gptel-get-answer` from gptel-assistant.el to generate
headlines instead of using the current time string."
  :type 'boolean
  :group 'ai-code)

;;;###autoload
(defcustom ai-code-prompt-suffix nil
  "Suffix text to append to prompts after a new line.
If non-nil, this text will be appended to the end of each prompt
with a newline separator."
  :type '(choice (const nil) string)
  :group 'ai-code)

;;;###autoload
(defcustom ai-code-use-prompt-suffix t
  "When non-nil, append `ai-code-prompt-suffix` where supported."
  :type 'boolean
  :group 'ai-code)

;;;###autoload
(defcustom ai-code-quick-prompts nil
  "List of pre-defined prompt strings for quick sending to AI.
Each entry is a string that can be selected via `ai-code-send-quick-prompt`
and sent to the current AI session."
  :type '(repeat string)
  :group 'ai-code)

;;;###autoload
(defcustom ai-code-cli "claude"
  "The command-line AI tool to use for `ai-code-apply-prompt-on-current-file`."
  :type 'string
  :group 'ai-code)

;;;###autoload
(defun ai-code-send-command (arg)
  "Read a prompt from the user and send it to the AI service.
With \\[universal-argument], append files and repo context.
With \\[universal-argument] \\[universal-argument], also append clipboard context.
ARG is the prefix argument."
  ;; Prefix levels control whether files/repo and clipboard context are included,
  ;; and the prompt label reflects the selected context.
  (interactive "P")
  (let* ((initial-input (when (use-region-p)
                          (string-trim-right
                           (buffer-substring-no-properties (region-beginning)
                                                           (region-end))
                           "\n")))
         (prefix-value (when arg (prefix-numeric-value arg)))
         (include-files-and-repo (and arg (>= prefix-value 4)))
         (include-clipboard (and arg (>= prefix-value 16)))
         (files-context-string (when include-files-and-repo
                                 (ai-code--get-context-files-string)))
         (repo-context-string (when include-files-and-repo
                                (ai-code--format-repo-context-info)))
         (clipboard-context (when include-clipboard
                              (ai-code--get-clipboard-text)))
         (prompt-label
          (cond
           (include-clipboard "Send to AI (files/repo/clipboard context): ")
           (include-files-and-repo "Send to AI (files/repo context): ")
           (t "Send to AI: "))))
    (when-let* ((prompt (ai-code-read-string prompt-label initial-input)))
      (let ((final-prompt
             (concat prompt
                     (or files-context-string "")
                     (or repo-context-string "")
                     (when (and clipboard-context
                                (string-match-p "\\S-" clipboard-context))
                       (concat "\n\nClipboard context:\n"
                               clipboard-context)))))
         (ai-code--insert-prompt final-prompt)))))

;;;###autoload
(defun ai-code-send-quick-prompt ()
  "Select and send a pre-defined prompt from `ai-code-quick-prompts`."
  ;; DONE: use ai-code-read-string to allow user to modify the prompt before sending
  (interactive)
  (unless ai-code-quick-prompts
    (user-error "No quick prompts configured; customize `ai-code-quick-prompts' first"))
  (let ((selected (completing-read "Quick prompt: " ai-code-quick-prompts nil t)))
    (ai-code--confirm-and-send "Edit quick prompt: " selected)))

;;;###autoload
(defun ai-code-send-last-prompt ()
  "Review the last AI Code prompt in Compose and send it to the current session.
Restore mandatory workflow rules after editing the saved draft.
Omit optional suffixes and summary instructions, but offer a fresh
sub-agent choice when enabled.  Require a live terminal session in the
current buffer or one associated with it."
  (interactive)
  (unless ai-code--last-sent-prompt
    (user-error "No AI Code prompt has been sent in this Emacs session"))
  (when (and (bound-and-true-p ai-code-backends-infra--session-terminal-backend)
             (not (ai-code--live-session-buffer-p (current-buffer))))
    (user-error "The current AI session is no longer running"))
  (let ((request (ai-code-prompt-request-for-replay))
        (target (or (ai-code-backends-infra-current-buffer-session)
                    (user-error "Switch to the AI session that should receive this prompt"))))
    (ai-code--confirm-and-send
     (format "Send last prompt to %s%s" (buffer-name target)
             (if (ai-code-prompt-request-constraints request)
                 " (workflow rules appended)" ""))
     (ai-code-prompt-request-draft request)
     :force-compose t
     :constraints (ai-code-prompt-request-constraints request)
     :preprocess nil
     :org-summary nil
     :policy (lambda (send)
               (ai-code-with-prompt-policy (:allow-subagent t)
                 (funcall send)))
     :before-send
     (lambda (_text)
       (unless (ai-code--live-session-buffer-p target)
         (user-error "The destination AI session is no longer running"))
       t)
     :send-function
     (lambda (text)
       (ai-code--send-prompt-to-session-buffer text target)))))

(defconst ai-code-session-checkpoint-prompt
  (concat
   "Please stop and output a CHECKPOINT:\n"
   "- Goal\n"
   "- Files changed\n"
   "- Current hypothesis\n"
   "- Tests/build result\n"
   "- Blockers\n"
   "- Recommended next action\n"
   "Do not continue editing after this checkpoint")
  "Prompt sent by `ai-code-session-checkpoint'.")

;;;###autoload
(defun ai-code-session-checkpoint ()
  "Ask the active AI session to summarize its current state and stop editing."
  (interactive)
  (ai-code-with-prompt-policy ()
    (ai-code--confirm-and-send "Edit checkpoint prompt: "
                               ai-code-session-checkpoint-prompt)))

(defconst ai-code--handoff-or-checkpoint-choices
  '(("Agent handoff" . ai-code-agent-handoff)
    ("Session checkpoint" . ai-code-session-checkpoint))
  "Fallback choices offered by `ai-code-agent-handoff-or-checkpoint'.")

(defun ai-code--read-handoff-or-checkpoint-command ()
  "Ask which handoff or checkpoint command to run and return its symbol."
  (let ((choice (completing-read
                 "Neither an Org nor an AI session buffer; choose action: "
                 (mapcar #'car ai-code--handoff-or-checkpoint-choices)
                 nil t)))
    (cdr (assoc choice ai-code--handoff-or-checkpoint-choices))))

;;;###autoload
(defun ai-code-agent-handoff-or-checkpoint (&optional arg)
  "Run agent handoff or session checkpoint based on the current buffer.
In an Org buffer, run `ai-code-agent-handoff' and forward ARG to it.  In an
AI session buffer, run `ai-code-session-checkpoint'.  Anywhere else, ask
which of the two commands to run."
  (interactive "P")
  (cond
   ((derived-mode-p 'org-mode)
    (ai-code-agent-handoff arg))
   ((ai-code-backends-infra--session-buffer-p (current-buffer))
    (ai-code-session-checkpoint))
   ((eq (ai-code--read-handoff-or-checkpoint-command) 'ai-code-agent-handoff)
    (ai-code-agent-handoff arg))
   (t
    (ai-code-session-checkpoint))))

(defconst ai-code--task-file-action-choices
  '(("Create/Open task file" . ai-code-create-or-open-task-file)
    ("Resume task briefing" . ai-code-task-resume)
    ("Verify branch / PR vs requirements" . ai-code-verify-current-work)
    ("Grow next step" . ai-code-grow-next-step)
    ("Design" . ai-code-design-solution)
    ("Implement the design" . ai-code-implement-design)
    ("Handoff / checkpoint" . ai-code-agent-handoff-or-checkpoint)
    ("Generate deployment verification document" . ai-code-verify-generate-deployment-document)
    ;; DONE: Add a sub task: Generate verification document. Example document: /Users/kangtu/feldspar/dataeng-docs/docs/knowledge_base/analysis/xedge/rdar_189661427_cors_options_support_news_edge_v1_configs/verify.org
    ;; The command should ask user the directory to generate the document, the default filename is verify.org. Test cases can came from (and / or) the current task file, context of ai coding session, or user provided document list (it might ask user to provide, enter to bypass), as optional.
    ;; The generated document should be in org-mode format, for each test case, if possible have the embedded link to source. Each test case need to be verified so that the doc contains if the test case pass or not. Make sure verify.org cover most of major test cases.
    ("Verify with a different agent" . ai-code-verify-org-section))
  "Choices offered by `ai-code-task-file-action'.")

;;;###autoload
(defun ai-code-task-file-action ()
  "Choose a task file action and run it interactively.
The selected command keeps its own prefix argument and region handling."
  (interactive)
  (let* ((labels (mapcar #'car ai-code--task-file-action-choices))
         (default-choice (car labels))
         (choice (completing-read "Task file action: "
                                  (ai-code--backend-completion-table labels)
                                  nil t nil nil default-choice))
         (command (alist-get choice ai-code--task-file-action-choices
                             nil nil #'string=)))
    (call-interactively command)))

(defun ai-code--window-state-selected-buffer (state)
  "Return the selected buffer or buffer name saved in window STATE, or nil."
  (let ((buf-entry (assq 'buffer state)))
    (if (and buf-entry (alist-get 'selected (cddr buf-entry)))
        (cadr buf-entry)
      (seq-some (lambda (item)
                  (when (and (consp item) (memq (car item) '(leaf vc hc)))
                    (ai-code--window-state-selected-buffer item)))
                (if (consp (car-safe state))
                    (list (cdr state))
                  (cdr-safe state))))))

(defun ai-code--tab-project-name (tab)
  "Return the first project name found in TAB's window buffers.
Prefer TAB's selected window buffer, and skip disconnected remote buffers."
  (let ((buffers (if (eq (car tab) 'current-tab)
                     (mapcar #'window-buffer (window-list nil 'no-minibuf))
                   (when-let* ((state (alist-get 'ws tab)))
                     (let ((selected (ai-code--window-state-selected-buffer state))
                           (all (window-state-buffers state)))
                       (mapcar #'get-buffer
                               (if selected (cons selected all) all)))))))
    (seq-some (lambda (buffer)
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (when (or (not (file-remote-p default-directory))
                              (file-remote-p default-directory nil t))
                      (when-let* ((project (ignore-errors (project-current nil))))
                        (project-name project))))))
              buffers)))

(defun ai-code--find-tab-in-current-frame ()
  "Switch to a tab in the selected frame by group, project, or tab name."
  (interactive)
  (let* ((candidates
          (seq-map-indexed
           (lambda (tab index)
             (let ((number (1+ index))
                   (group (or (funcall tab-bar-tab-group-function tab)
                              (ai-code--tab-project-name tab)
                              "-")))
               (cons (format "%2d  [%s]  %s" number group
                             (or (alist-get 'name tab) ""))
                     number)))
           (funcall tab-bar-tabs-function)))
         (table (ai-code--backend-completion-table candidates))
         (completion-styles (if (memq 'flex completion-styles)
                                completion-styles
                              (append completion-styles '(flex))))
         (choice (completing-read "Switch to tab: " table nil t)))
    (when-let* ((number (cdr (assoc choice candidates))))
      (tab-bar-select-tab number))))

;;;###autoload
(defun ai-code-frame-tab-action ()
  "Create an Emacs frame or tab, or find a tab in the current frame."
  (interactive)
  (let* ((choices '(("New tab" . tab-bar-new-tab)
                    ("Find tab in current frame" . ai-code--find-tab-in-current-frame)
                    ("New frame" . make-frame-command)))
         (choice (completing-read
                  "Frame / tab action: "
                  (ai-code--backend-completion-table (mapcar #'car choices))
                  nil t)))
    (when-let* ((command (cdr (assoc choice choices))))
      (call-interactively command))))

;;;###autoload
(defun ai-code-cli-resume-with-session-checkpoint (&optional arg prompt-for-checkpoint)
  "Resume the current backend's CLI session and optionally request a checkpoint.
Argument ARG is passed to `ai-code-cli-resume'; with a prefix argument
\\[universal-argument], it is non-nil and preserves the backend's
interactive resume behavior.
PROMPT-FOR-CHECKPOINT is non-nil for interactive calls that should ask
whether to print a checkpoint after resuming.  Noninteractive callers
normally omit it, which skips the prompt."
  (interactive (list current-prefix-arg t))
  (if (called-interactively-p 'any)
      (let ((current-prefix-arg arg))
        (call-interactively #'ai-code-cli-resume))
    (ai-code-cli-resume arg))
  ;; (when (and prompt-for-checkpoint
  ;;            (y-or-n-p "Print AI session checkpoint? "))
  ;;   (ai-code-session-checkpoint))
  )

(defun ai-code--emacs-runtime-debug-prompt (description eval-available-p
                                                       &optional region-text
                                                       region-location-info
                                                       buffer-scope
                                                       function-name
                                                       files-context-string
                                                       repo-context-string
                                                       clipboard-context
                                                       semantic-scope)
  "Return an Emacs runtime debugging prompt from DESCRIPTION.
EVAL-AVAILABLE-P reports whether `eval_elisp' is globally enabled.
Optional REGION-TEXT and REGION-LOCATION-INFO add selected-region context.
BUFFER-SCOPE, FUNCTION-NAME, FILES-CONTEXT-STRING, REPO-CONTEXT-STRING,
CLIPBOARD-CONTEXT, and SEMANTIC-SCOPE add broader debugging context."
  (let ((scope-string
         (ai-code--emacs-runtime-debug-scope-string
          buffer-scope function-name files-context-string semantic-scope))
        (context-string
         (ai-code--emacs-runtime-debug-context-string
          repo-context-string clipboard-context)))
    (format
     "Use the Emacs MCP tools available in this session to debug my Emacs runtime.\n\
The issue may involve an interactive function or a key binding.\n\
%s\n\n\
Inspect the relevant runtime state first: keymaps, command metadata,\n\
variables, recent messages, load state, and the last backtrace when useful.\n\
Explain what you find, then recommend the smallest fix or next step.\n\n\
Runtime issue description:\n\
%s%s%s%s"
     (if eval-available-p
         "eval_elisp is enabled in your Emacs MCP config."
       "eval_elisp is disabled in your Emacs MCP config, so rely on non-eval inspection tools unless you first enable ai-code-mcp-debug-tools-enable-eval-elisp.")
     description
     (if (string-empty-p scope-string)
         ""
       (concat "\n\nScope:\n" scope-string))
     (if region-text
         (concat
          "\n\nSelected region:\n"
          (when region-location-info
            (concat region-location-info "\n"))
          region-text)
       "")
     (if (string-empty-p context-string)
         ""
       (concat "\n\nContext:\n" context-string)))))

(defun ai-code--emacs-runtime-debug-scope-string (buffer-scope function-name
                                                              files-context-string
                                                              &optional semantic-scope)
  "Return scope text for one Emacs runtime debug prompt.
BUFFER-SCOPE describes the current file or buffer.  FUNCTION-NAME,
FILES-CONTEXT-STRING, and SEMANTIC-SCOPE are optional additional levels."
  (string-trim
   (concat
    (or buffer-scope "")
    (cond
     ((and semantic-scope (not (string-empty-p semantic-scope)))
      (concat "\n" semantic-scope))
     (function-name (format "\nFunction: %s" function-name)))
    (or files-context-string ""))))

(defun ai-code--emacs-runtime-debug-context-string (repo-context-string
                                                    clipboard-context)
  "Return context text for one Emacs runtime debug prompt.
REPO-CONTEXT-STRING is stored repository context.  CLIPBOARD-CONTEXT is
optional runtime/debugging text from the clipboard."
  (string-trim
   (concat
    (or repo-context-string "")
    (when (and repo-context-string
               clipboard-context)
      "\n\n")
    (when clipboard-context
      (concat "Clipboard context:\n" clipboard-context)))))

;;;###autoload
(defun ai-code-debug-emacs-runtime ()
  "Assemble and send an Emacs runtime debugging prompt for the current AI session."
  (interactive)
  ;; DONE: similar to ai-code-investigate-exception, this function should support multiple level of context: file, function, selected region, clipboard, etc
  (unless (bound-and-true-p ai-code-mcp-debug-tools-enabled)
    (user-error
     "Enable ai-code-mcp-debug-tools-enabled before using Emacs runtime debugging"))
  (let* ((description
          (ai-code-read-string
           "Describe the Emacs runtime issue (it can be an interactive function or a key binding): "))
         (region-text (when (use-region-p)
                        (buffer-substring-no-properties (region-beginning) (region-end))))
         (region-location-info (when region-text
                                 (ai-code--get-region-location-info
                                  (region-beginning)
                                  (region-end))))
         (buffer-scope (if buffer-file-name
                           (format "Current file: %s" buffer-file-name)
                         (format "Current buffer: %s" (buffer-name))))
         (scope-context
          (if region-text
              (ai-code--scope-context-for-region
               (region-beginning) (region-end))
            (ai-code--current-line-scope-context)))
         (function-name (plist-get scope-context :function-name))
         (semantic-scope (ai-code--format-scope-context scope-context))
         (files-context-string (ai-code--get-context-files-string))
         (repo-context-string (ai-code--format-repo-context-info))
         (clipboard-context (when current-prefix-arg
                              (let ((text (ai-code--get-clipboard-text)))
                                (when (and text
                                           (string-match-p "\\S-" text))
                                  text))))
         (eval-available-p
          (bound-and-true-p ai-code-mcp-debug-tools-enable-eval-elisp)))
    (if eval-available-p
        (message
         "eval_elisp is enabled in your Emacs MCP config. Emacs can use it for debugging.")
      (message
       "eval_elisp is disabled in your Emacs MCP config. It is better to turn it on to improve debugging capability."))
    (when description
      (ai-code--confirm-and-send
       "Confirm and edit Emacs runtime debug prompt: "
       (ai-code--emacs-runtime-debug-prompt
        description
        eval-available-p
        region-text
        region-location-info
        buffer-scope
        function-name
        files-context-string
        repo-context-string
        clipboard-context
        semantic-scope)))))

;;;###autoload
(defun ai-code-cli-switch-to-buffer-or-hide ()
  "Hide the current buffer when its name both begins and ends with '*'.
Otherwise switch to AI CLI buffer."
  (interactive)
  (if (and current-prefix-arg
           (ai-code-backends-infra--session-buffer-p (current-buffer)))
      (quit-window)
    ;; Try with argument first; fall back to no-arg call if function doesn't accept it
    (condition-case nil
        (ai-code-cli-switch-to-buffer t)
      (wrong-number-of-arguments ;; will be triggered during calling corresponding function in external backends such as claude-code-ide.el, claude-code.el, since the corresponding function doesn't have parameter
       (ai-code-cli-switch-to-buffer)))))

(defclass ai-code--use-prompt-suffix-type (transient-lisp-variable)
  ((variable :initform 'ai-code-use-prompt-suffix)
   (format :initform "%k %d %v")
   (reader :initform #'transient-lisp-variable--read-value))
  "Toggle helper for `ai-code-use-prompt-suffix`.")

(transient-define-infix ai-code--infix-toggle-suffix ()
  "Toggle `ai-code-use-prompt-suffix`."
  :class 'ai-code--use-prompt-suffix-type
  :key "^"
  :description "Use prompt suffix:"
  :reader (lambda (_prompt _initial-input _history)
            (not ai-code-use-prompt-suffix)))

(defclass ai-code--auto-commit-enabled-type (transient-lisp-variable)
  ((variable :initform 'ai-code-auto-commit-enabled)
   (format :initform "%k %d %v"))
  "Toggle helper for `ai-code-auto-commit-enabled`.")

(transient-define-infix ai-code--infix-toggle-auto-commit ()
  "Toggle `ai-code-auto-commit-enabled`."
  :class 'ai-code--auto-commit-enabled-type
  :key "C"
  :description "Agent commit:"
  :reader (lambda (_prompt _initial-input _history)
            (not ai-code-auto-commit-enabled)))

(defclass ai-code--code-change-auto-test-type (transient-lisp-variable)
  ((variable :initform 'ai-code-auto-test-type)
   (format :initform "%k %d %v")
   (reader :initform #'transient-lisp-variable--read-value))
  "Selection helper for `ai-code-auto-test-type`.")

(transient-define-infix ai-code--infix-select-code-change-auto-test ()
  "Select `ai-code-auto-test-type` mode."
  :class 'ai-code--code-change-auto-test-type
  :key "T"
  :description "Auto test type:"
  :reader (lambda (_prompt _initial-input _history)
            (let ((next-val (ai-code--cycle-auto-test-type-value ai-code-auto-test-type)))
              (ai-code--apply-auto-test-type next-val)
              (message "Auto test type set to %s; prompt suffix is now %s"
                       (or next-val "off")
                       (if (eq next-val 'ask-me)
                           "ask each send"
                         (or ai-code-auto-test-suffix "cleared")))
              next-val)))

(defclass ai-code--discussion-auto-follow-up-enabled-type (transient-lisp-variable)
  ((variable :initform 'ai-code-discussion-auto-follow-up-enabled)
   (format :initform "%k %d %v")
   (reader :initform #'transient-lisp-variable--read-value))
  "Selection helper for `ai-code-discussion-auto-follow-up-enabled`.")

(transient-define-infix ai-code--infix-toggle-auto-follow-up ()
  "Toggle `ai-code-discussion-auto-follow-up-enabled`."
  :class 'ai-code--discussion-auto-follow-up-enabled-type
  :key "F"
  :description "Discussion follow-up:"
  :reader (lambda (_prompt _initial-input _history)
            (ai-code--apply-discussion-auto-follow-up-enabled
             (ai-code--cycle-discussion-auto-follow-up-value
              ai-code-discussion-auto-follow-up-enabled))))

(defun ai-code--select-backend-description (&rest _)
  "Dynamic description for the Select Backend menu item.
Shows the current backend label to the right."
  (format "Select Backend (%s)" (ai-code-current-backend-label)))

(defconst ai-code--terminal-backend-choices
  '(("ghostel" . ghostel)
    ("vterm" . vterm)
    ("eat" . eat)
    ("mistty" . mistty))
  "Display choices for `ai-code-backends-infra-terminal-backend'.")

(defun ai-code--ordered-terminal-backend-choices ()
  "Return terminal backend choices with the current backend first."
  (let ((current-label
         (car (seq-find
               (lambda (it)
                 (eq (cdr it) ai-code-backends-infra-terminal-backend))
               ai-code--terminal-backend-choices))))
    (if current-label
        (let ((current (assoc current-label ai-code--terminal-backend-choices)))
          (cons current
                (seq-remove (lambda (it)
                              (equal (car it) current-label))
                            ai-code--terminal-backend-choices)))
      ai-code--terminal-backend-choices)))

(defun ai-code-select-terminal ()
  "Interactively select the terminal backend for AI sessions."
  (interactive)
  (let* ((ordered-choices (ai-code--ordered-terminal-backend-choices))
         (current-label (caar ordered-choices))
         (choice (completing-read "Select terminal: "
                                  (mapcar #'car ordered-choices)
                                  nil t nil nil current-label))
         (backend (cdr (assoc choice ordered-choices))))
    (setq ai-code-backends-infra-terminal-backend backend)
    (ai-code-backends-infra--sync-reflow-filter-advice)
    (message "AI Code terminal backend switched to: %s" choice)))

(defun ai-code--select-terminal-description (&rest _)
  "Dynamic description for the Select Terminal menu item."
  (format "Select Terminal (%s)"
          (symbol-name ai-code-backends-infra-terminal-backend)))




(defun ai-code--migration-source-choices ()
  "Return source backend choices excluding the current agent and duplicate CLIs."
  (let* ((current (ai-code--effective-backend))
         (current-cli (plist-get (cdr (ai-code--backend-spec current)) :cli))
         (seen-clis (make-hash-table :test #'equal))
         result)
    (when (and (stringp current-cli) (not (string-empty-p current-cli)))
      (puthash current-cli t seen-clis))
    (dolist (choice (ai-code--ordered-backend-choices) (nreverse result))
      (let* ((source (cdr choice))
             (source-cli (plist-get (cdr (ai-code--backend-spec source)) :cli))
             (has-cli (and (stringp source-cli)
                           (not (string-empty-p source-cli)))))
        (unless (or (eq source current)
                    (and has-cli (gethash source-cli seen-clis)))
          (when has-cli
            (puthash source-cli t seen-clis))
          (push choice result))))))

(defun ai-code--migration-agent-description (backend)
  "Describe BACKEND using its label and known CLI/config hints."
  (let* ((spec (cdr (ai-code--backend-spec backend)))
         (label (or (plist-get spec :label) (symbol-name backend)))
         (cli (plist-get spec :cli))
         (config (plist-get spec :config)))
    (format "%s%s%s"
            label
            (if (and (stringp cli) (not (string-empty-p cli)))
                (format " (CLI: %s)" cli)
              "")
            (if (and (stringp config) (not (string-empty-p config)))
                (format ", config hint: %s" config)
              ""))))

(defun ai-code--migration-prompt (source target)
  "Build a safe MCP/plugin migration prompt from SOURCE to TARGET."
  (format
   (concat
    "Migrate my MCP server configurations and plugins/extensions from %s "
    "to %s (the current coding agent). Include related skills where supported.\n\n"
    "1. Inspect both agents' user-level and current-project configurations, "
    "including plugin/extension locations. Configuration paths above are "
    "hints; verify the actual paths before using them.\n"
    "2. Compare the integrations, check the destination's supported formats, "
    "and identify what can be migrated, skipped, or needs manual setup.\n"
    "3. Show a concise migration plan and ask me to approve it before "
    "modifying files or installing anything.\n"
    "4. Leave the source untouched. Preserve destination settings, avoid "
    "duplicates, and back up files before editing. Do not copy, print, or "
    "expose secrets (tokens, API keys, passwords); ask me to configure "
    "credentials securely when required.\n"
    "5. After approval, apply supported changes, validate the migrated "
    "integrations, and summarize changes and manual follow-up steps.")
   (ai-code--migration-agent-description source)
   (ai-code--migration-agent-description target)))

;;;###autoload
(defun ai-code-migrate-agent-integrations ()
  "Ask the current coding agent to migrate MCPs/plugins from another agent.
The generated prompt can be edited before sending; this command does not
directly modify agent configurations."
  (interactive)
  (let* ((target (ai-code--effective-backend))
         (target-spec (ai-code--backend-spec target)))
    (unless target-spec
      (user-error "No current AI backend is configured"))
    (let ((choices (ai-code--migration-source-choices)))
      (unless choices
        (user-error "No other AI coding agent is available as a source"))
      (let* ((selection
              (completing-read
               (format "Migrate MCP/plugins to %s from: "
                       (or (plist-get (cdr target-spec) :label)
                           (symbol-name target)))
               (ai-code--backend-completion-table (mapcar #'car choices))
               nil t nil nil (caar choices)))
             (source (cdr (assoc selection choices)))
             ;; Keep config paths verbatim and never hijack an unrelated visible session.
             (ai-code-prompt-preprocess-filepaths nil)
             (ai-code--prompt-project-only t))
        (when source
          (ai-code-with-prompt-policy ()
            (ai-code--confirm-and-send
             "Review MCP/plugin migration prompt: "
             (ai-code--migration-prompt source target))))))))

;; Mirror aider.el's reusable-section approach using `transient-define-group`.
(transient-define-group ai-code--menu-ai-cli-session
  (ai-code--infix-toggle-suffix)
  ("a" "Start AI CLI (C-u: args)" ai-code-cli-start)
  ("R" "Resume AI CLI (C-u: args)" ai-code-cli-resume-with-session-checkpoint)
  ("z" "Switch to AI CLI (C-u: hide)" ai-code-cli-switch-to-buffer-or-hide)
  ("L" "Rename session label" ai-code-session-rename-label
   :if (lambda () (ai-code-session-get (current-buffer))))
  ("Z" ai-code-cycle-session-dashboard
   :description ai-code-session-dashboard-description
   :transient t)
  ("s" ai-code-select-backend :description ai-code--select-backend-description)
  ;; DONE: similar to ai-code-select-backend, add ai-code-select-terminal, it will use ai-code-backends-infra-terminal-backend to select between different terminal emulators for AI sessions, such as vterm, eat, and ghostel.
  ("u" "Install / Upgrade AI CLI" ai-code-upgrade-backend)
  ("S" "(Un)Install skills for backend" ai-code-install-backend-skills)
  ("g" "Open backend config (eg. add mcp)" ai-code-open-backend-config)
  ("G" "Open backend repo agent file" ai-code-open-backend-agent-file)
  ("l" ai-code-select-terminal :description ai-code--select-terminal-description))

(transient-define-group ai-code--menu-actions-with-context
  (ai-code--infix-toggle-auto-commit)
  ("k" "Task file action" ai-code-task-file-action)
  ("c" "Code change (C-u: clipboard)" ai-code-code-change)
  ("i" "Implement TODO (C-u: clipboard)" ai-code-implement-todo)
  ("q" "Ask question (C-u: clipboard)" ai-code-ask-question)
  ("x" "Explain code in scope" ai-code-explain)
  ("m" "Address code annotation" ai-code-address-code-annotation)
  ("<SPC>" "Send command (C-u: context)" ai-code-send-command)
  ("I" "Insert to session..." ai-code-insert-menu)
  ("@" "Context (copy/add/show/clear)" ai-code-context-action)
  ("Q" "Send quick prompt" ai-code-send-quick-prompt)
  ;; ("y" "Send last prompt" ai-code-send-last-prompt)
  )

;;;###autoload (autoload 'ai-code-insert-menu "ai-code" nil t)
(transient-define-prefix ai-code-insert-menu ()
  "Insert files and editor selections into an AI Code session or viewport."
  ["Insert"
   ["Files" :class transient-column
    :setup-children ai-code-send-setup-menu-children
    ("f" "File" ai-code-send-file)
    ("F" "File to..." ai-code-send-file-to)
    ("c" "Current file" ai-code-send-current-file)
    ("o" "Other file" ai-code-send-other-file)]
   ["Code" :class transient-column
    :setup-children ai-code-send-setup-menu-children
    ("r" "Region" ai-code-send-region)
    ("R" "Region to..." ai-code-send-region-to)
    ("d" "DWIM" ai-code-send-dwim)
    ("D" "DWIM to..." ai-code-send-dwim-to)]
   ["Attachments" :class transient-column
    :setup-children ai-code-send-setup-menu-children
    ("s" "Screenshot" ai-code-send-screenshot)
    ("S" "Screenshot to..." ai-code-send-screenshot-to)
    ("i" "Clipboard image" ai-code-send-clipboard-image)
    ("I" "Clipboard image to..." ai-code-send-clipboard-image-to)]]
  (interactive)
  (ai-code-send-prepare-menu)
  (transient-setup 'ai-code-insert-menu))

(transient-define-group ai-code--menu-agile-development
  (ai-code--infix-select-code-change-auto-test)
  ("r" "Refactor Code" ai-code-refactor-book-method)
  ("t" "Test Driven Development" ai-code-tdd-cycle)
  ("v" "GitHub PR AI Action" ai-code-pull-or-review-diff-file)
  ;; DONE: Move ai-code-derive-architecture-guardrails ai-code-file.el. Add a new menu item: "Derive architecture document", bind to D. It let user choose from complet-reading: Derive Architecture Guardrails, and Derive DDD Context for Repo. No need to keep other two separate menu items
  ("d" "Derive Repo Document" ai-code-derive-architecture-document)
  ("!" "Run Current File or Command" ai-code-run-current-file-or-shell-cmd)
  ("b" "Build/Test/Diagnostics (AI follow-up)" ai-code-build-or-test-project)
  ("e" "Investigate exception (C-u: clipboard)" ai-code-investigate-exception)
  ("j" "Debug Emacs runtime" ai-code-debug-emacs-runtime)
  ("." "Init projectile and gtags" ai-code-init-project)
  ("w" "Git worktree actions" ai-code-git-worktree-action)
  )

(transient-define-group ai-code--menu-other-tools
  (ai-code--infix-toggle-auto-follow-up)
  ("f" "Frame / tab-bar actions" ai-code-frame-tab-action)
  ("/" "Search notes with AI" ai-code-search-notes-with-ai)
  ("n" "Take notes from AI session" ai-code-take-notes)
  (":" "Speech to text input" ai-code-speech-to-text-input)
  ("p" "Open prompt history file" ai-code-open-prompt-file)
  ("+" "Create file or dir with AI" ai-code-create-file-or-dir)
  ("P" "Migrate MCPs/plugins from agent" ai-code-migrate-agent-integrations)
  ;; ("m" "Debug python MCP server" ai-code-debug-mcp)
  ;; DONE: Add a menu item here: Given a new customized variable, which suppose to be a list of strings, by default it is nil. User can choose one from it, probably with complet-reading, and it will be sent to AI session with ai-code--insert-prompt. This is useful for user to quickly send some pre-defined prompt templates or instructions to AI, like a shortcut.
  ;; ("o" "Open recent file (C-u: insert)" ai-code-git-repo-recent-modified-files)
  ("|" "Apply prompt on file" ai-code-apply-prompt-on-current-file)
  ("h" "Help / Quick Start" ai-code-onboarding-open-quickstart))

(transient-define-prefix ai-code-menu-default ()
  "Default transient menu for AI Code Interface interactive functions."
  ["AI Code Commands"
   ["AI CLI session" ai-code--menu-ai-cli-session]
   ["AI Code Actions With Context" ai-code--menu-actions-with-context]
   ["AI Agile Development With Harness" ai-code--menu-agile-development]
   ["Other Tools" ai-code--menu-other-tools]])

(transient-define-prefix ai-code-menu-2-columns ()
  "Narrower two-column transient menu for AI Code Interface interactive functions."
  ["AI Code Commands"
   ["AI CLI session" ai-code--menu-ai-cli-session]
   ["AI Code Actions With Context" ai-code--menu-actions-with-context]]
  [["AI Agile Development With Harness" ai-code--menu-agile-development]
   ["Other Tools" ai-code--menu-other-tools]])

(defun ai-code--menu-prefix-command ()
  "Return the transient prefix command selected by `ai-code-menu-layout`."
  (pcase ai-code-menu-layout
    ('two-columns #'ai-code-menu-2-columns)
    ('default #'ai-code-menu-default)
    (_ #'ai-code-menu-default)))

;;;###autoload
(defun ai-code-menu ()
  "Show the AI Code transient menu selected by `ai-code-menu-layout`."
  (interactive)
  (ai-code-onboarding-maybe-show-quickstart)
  (call-interactively (ai-code--menu-prefix-command)))


(provide 'ai-code)

;;; ai-code.el ends here
