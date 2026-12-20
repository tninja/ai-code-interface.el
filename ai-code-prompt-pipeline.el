;;; ai-code-prompt-pipeline.el --- Prepare, record, and dispatch prompts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Shared prompt editing, preparation, history, and delivery stages.  Optional
;; prompt-mode behavior is integrated through registered stage functions.

;;; Code:

(require 'ai-code-prompt-request)
(require 'cl-lib)
(require 'org)
(require 'subr-x)
(require 'ai-code-utils)

(defvar ai-code--prompt-already-edited nil
  "Non-nil when the complete prompt has already been edited for this send.")
(defvar ai-code--suppress-org-summary-prompt nil)
(defvar ai-code-prompt-suffix-functions nil)
(defvar ai-code-prompt-preprocess-filepaths t)
(defvar ai-code-prompt-suffix nil)
(defvar ai-code-use-prompt-suffix t)
(defvar ai-code-use-compose-buffer nil)
(defvar ai-code-backends-infra--session-terminal-backend)

(autoload 'ai-code--read-prompt "ai-code-input")
(autoload 'ai-code--preprocess-prompt-text "ai-code-prompt-mode")
(autoload 'ai-code--prompt-org-summary-instruction "ai-code-prompt-mode")
(autoload 'ai-code--direct-command-p "ai-code-prompt-mode")
(autoload 'ai-code--execute-command "ai-code-prompt-mode")
(autoload 'ai-code--record-prompt-history "ai-code-prompt-mode")
(autoload 'ai-code--apply-prompt-suffixes "ai-code-prompt-mode")

(defvar ai-code-prompt-pipeline-read-prompt-function #'ai-code--read-prompt
  "Function used to edit a complete prompt before preparation.")
(defvar ai-code-prompt-pipeline-preprocess-function
  #'ai-code--preprocess-prompt-text
  "Function used to rewrite repository file paths before sending.")
(defvar ai-code-prompt-pipeline-org-summary-function
  #'ai-code--prompt-org-summary-instruction
  "Zero-argument function returning the Org result-summary instruction.")
(defvar ai-code-prompt-pipeline-direct-command-predicate
  #'ai-code--direct-command-p
  "Predicate returning non-nil when a prompt is a direct slash command.")
(defvar ai-code-prompt-pipeline-direct-command-function
  #'ai-code--execute-command
  "Function used to execute a direct slash command.")
(defvar ai-code-prompt-pipeline-history-function
  #'ai-code--record-prompt-history
  "Function used to record the prepared prompt in the history file.")
(defvar ai-code-prompt-pipeline-suffix-function
  #'ai-code--apply-prompt-suffixes
  "Function used to append enabled prompt suffixes before history and dispatch.")
(defvar ai-code--prompt-project-only nil
  "When non-nil, always use default dispatch for the current backend.
Bind this for workflows that explicitly choose their working directory or
address the current backend, so visible, associated, or current session
buffers of another project or backend cannot capture the prompt.")

(declare-function ai-code--session-project-root "ai-code-utils" (&optional project-only))
(declare-function ai-code-backends-infra--session-buffer-p "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra--session-buffer-matches-directory-p
                  "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--preferred-session "ai-code-backends-infra" (sessions))
(declare-function ai-code-backends-infra--associated-session-for-buffer
                  "ai-code-backends-infra" (&optional source-buffer))
(declare-function ai-code-backends-infra-current-buffer-session
                  "ai-code-backends-infra" (&optional buffer))
(declare-function ai-code-backends-infra--live-terminal-session-p
                  "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra--submit-prompt
                  "ai-code-backends-infra" (buffer prompt &optional source-buffer))
(declare-function ai-code-backends-infra--remember-associated-session
                  "ai-code-backends-infra" (source-buffer session-buffer))
(declare-function ai-code-backends-infra--display-buffer-in-side-window
                  "ai-code-backends-infra" (buffer))
(declare-function ai-code-cli-send-command "ai-code-backends")
(declare-function ai-code-cli-switch-to-buffer "ai-code-backends")

(defun ai-code--long-prompt-p (text)
  "Return non-nil when TEXT spans more than two lines.
Such text is edited with the multi-line editor instead of the default
reader, and with a compose buffer when `ai-code-use-compose-buffer' is set."
  (and (stringp text)
       (> (length (split-string text "\n")) 2)))
(defun ai-code--call-with-prompt-policy (thunk &optional org-summary)
  "Call THUNK without automatic suffixes.
ORG-SUMMARY permits the opt-in Org result-summary question.  An enclosing
summary suppression remains in effect."
  (let ((ai-code-use-prompt-suffix nil)
        (ai-code-prompt-suffix-functions nil)
        (ai-code--suppress-org-summary-prompt
         (or ai-code--suppress-org-summary-prompt (not org-summary))))
    (funcall thunk)))

(cl-defmacro ai-code-with-prompt-policy ((&key org-summary) &body body)
  "Run BODY without automatic prompt suffixes.
Custom suffixes, test/commit harnesses, and extension suffix providers
are disabled for this send.  ORG-SUMMARY permits the existing opt-in Org
summary question; by default it is suppressed so BODY owns any writeback.
An enclosing summary suppression remains in effect.  Bindings are restored
when BODY returns or signals an error.
This controls prompt additions, not agent permissions or filesystem access."
  (declare (indent 1))
  `(let ((ai-code-use-prompt-suffix nil)
         (ai-code-prompt-suffix-functions nil)
         (ai-code--suppress-org-summary-prompt
          (or ai-code--suppress-org-summary-prompt (not ,org-summary))))
     ,@body))

(defun ai-code--find-visible-session-buffers ()
  "Return live terminal-managed AI session buffers visible in the current frame."
  (let (buffers)
    (dolist (win (window-list nil 'no-minibuffer))
      (let ((buf (window-buffer win)))
        (when (and (ai-code--live-session-buffer-p buf)
                   (not (memq buf buffers)))
          (push buf buffers))))
    (nreverse buffers)))

(defun ai-code--find-project-session-buffers ()
  "Return terminal-managed AI session buffers associated with the current project."
  (when-let* ((workspace-root (ai-code--session-project-root)))
    (cl-remove-if-not
     (lambda (buf)
       (and (ai-code-backends-infra--session-buffer-p buf)
            (buffer-local-value
             'ai-code-backends-infra--session-terminal-backend buf)
            (ai-code-backends-infra--session-buffer-matches-directory-p buf workspace-root)))
     (buffer-list))))

(defun ai-code--prompt-completion-table (candidates)
  "Return a completion table preserving the order of CANDIDATES."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        '(metadata
          (display-sort-function . identity)
          (cycle-sort-function . identity))
      (complete-with-action action candidates string predicate))))

(defun ai-code--prompt-associated-session ()
  "Return the live associated session for the current buffer, or nil.
Prefer the buffer's explicit association.  Otherwise use the session
attached to its file or the unambiguous session of its project, so a
visible session from another project does not silently take the prompt."
  (when (fboundp 'ai-code-backends-infra--associated-session-for-buffer)
    (or (ai-code-backends-infra--associated-session-for-buffer (current-buffer))
        (ai-code-backends-infra-current-buffer-session))))

(defun ai-code--prompt-select-session-choice (visible-sessions associated)
  "Prompt user to choose among VISIBLE-SESSIONS and optional ASSOCIATED."
  (let* ((visible-choices
          (mapcar (lambda (buf)
                    (cons (format "Visible: %s" (buffer-name buf)) buf))
                  visible-sessions))
         (associated-choice
          (when (and associated (not (memq associated visible-sessions)))
            (list (cons (format "Associated: %s" (buffer-name associated))
                        associated))))
         (choice-alist (append visible-choices associated-choice))
         (candidates (mapcar #'car choice-alist))
         (default-choice (car candidates))
         (selection (completing-read
                     "Send prompt to AI session: "
                     (ai-code--prompt-completion-table candidates)
                     nil t nil nil default-choice)))
    (cdr (assoc selection choice-alist))))

(defun ai-code--prompt-choose-target-session ()
  "Choose AI session buffer to send prompt to.
Return a session buffer, or nil for default backend dispatch.
Use default dispatch when `ai-code--prompt-project-only' is non-nil or no
live session is visible, so a hidden associated session cannot override it."
  (cond
   (ai-code--prompt-project-only nil)
   ((ai-code--live-session-buffer-p (current-buffer))
    (current-buffer))
   (t
    (let* ((visible-sessions (ai-code--find-visible-session-buffers))
           (associated (ai-code--prompt-associated-session))
           (resolved-visible
            (ai-code-backends-infra--preferred-session visible-sessions)))
      (cond
       ((null visible-sessions) nil)
       (resolved-visible
        (if (or (null associated) (eq associated resolved-visible))
            resolved-visible
          (ai-code--prompt-select-session-choice
           (list resolved-visible) associated)))
       (t
        (ai-code--prompt-select-session-choice
         visible-sessions associated)))))))

(defun ai-code--live-session-buffer-p (buffer)
  "Return non-nil when BUFFER is a live terminal-managed AI session."
  (if (fboundp 'ai-code-backends-infra--live-terminal-session-p)
      (ai-code-backends-infra--live-terminal-session-p buffer)
    (and (buffer-live-p buffer)
         (buffer-local-value
          'ai-code-backends-infra--session-terminal-backend buffer)
         (let ((process (get-buffer-process buffer)))
           (and process (process-live-p process))))))

(defun ai-code--send-prompt-to-session-buffer (prompt buffer &optional remember-association)
  "Send PROMPT directly to session BUFFER and display it.  Return t.
When REMEMBER-ASSOCIATION is non-nil, update the current buffer's
associated session after submission succeeds."
  (let ((source-buffer (current-buffer)))
    (ai-code-backends-infra--submit-prompt buffer prompt source-buffer)
    (when (and remember-association
               (fboundp 'ai-code-backends-infra--remember-associated-session))
      (ai-code-backends-infra--remember-associated-session source-buffer buffer))
    (let ((window (get-buffer-window buffer)))
      (if window
          (select-window window)
        (ai-code-backends-infra--display-buffer-in-side-window buffer)))
    t))

(defun ai-code--send-prompt (full-prompt)
  "Send FULL-PROMPT to AI.
Route directly to a resolved visible AI session buffer, or to the
associated session when the user picks it on conflict; otherwise fall back
to default backend dispatch.
Return t when sent, nil when the user cancelled."
  (let ((target (ai-code--prompt-choose-target-session)))
    (if target
        (ai-code--send-prompt-to-session-buffer full-prompt target t)
      (when (ai-code-cli-send-command full-prompt)
        (ai-code-cli-switch-to-buffer)
        t))))

(defun ai-code--send-and-remember-prompt (prompt draft &optional send-function)
  "Dispatch PROMPT via SEND-FUNCTION and remember DRAFT on success.
Use the ordinary AI Code transport when SEND-FUNCTION is nil."
  (when-let* ((sent (funcall (or send-function #'ai-code--send-prompt) prompt)))
    (ai-code-prompt-request-remember draft)
    sent))

(defun ai-code--write-prompt-to-file-and-send (prompt-text &optional send-function)
  "Prepare PROMPT-TEXT, record the final text, and send it to the AI.
Apply ordered suffix providers exactly once before either side effect.
SEND-FUNCTION, when non-nil, receives that same final text instead of
the ordinary session transport.
Provider errors abort both history and sending; history write errors
are reported but do not prevent sending."
  (let* ((final-prompt (if ai-code-prompt-pipeline-suffix-function
                           (funcall ai-code-prompt-pipeline-suffix-function prompt-text)
                         prompt-text))
         (full-prompt (concat final-prompt "\n"))
         (original-default-directory default-directory))
    (when ai-code-prompt-pipeline-history-function
      (funcall ai-code-prompt-pipeline-history-function final-prompt))
    (let ((default-directory original-default-directory))
      (ai-code--send-and-remember-prompt
       full-prompt
       (if ai-code--prompt-request
           (ai-code-prompt-request-draft ai-code--prompt-request)
         prompt-text)
       send-function))))

(defun ai-code--insert-prompt (prompt-text &optional send-function &rest options)
  "Preprocess and insert PROMPT-TEXT into the AI prompt file.
With compose enabled, edit the complete generated prompt before adding
notes, suffixes, or history, unless it was already edited for this send.
SEND-FUNCTION selects an alternate transport.  Direct slash commands
use the command path when no alternate transport is supplied.
OPTIONS can disable path preprocessing or the Org summary question for
workflow-specific sends."
  (when (and (not ai-code--prompt-already-edited)
             (bound-and-true-p ai-code-use-compose-buffer)
             (ai-code--long-prompt-p prompt-text)
             ai-code-prompt-pipeline-read-prompt-function)
    (setq prompt-text (funcall ai-code-prompt-pipeline-read-prompt-function
                               "Edit complete prompt: " prompt-text)))
  (when prompt-text
    (let* ((preprocess
            (if (plist-member options :preprocess)
                (plist-get options :preprocess)
              ai-code-prompt-preprocess-filepaths))
           (org-summary
            (if (plist-member options :org-summary)
                (plist-get options :org-summary)
              t))
           (processed-prompt (if (and preprocess
                                       ai-code-prompt-pipeline-preprocess-function)
                                 (funcall ai-code-prompt-pipeline-preprocess-function
                                          prompt-text)
                               prompt-text)))
      (if (and (not send-function)
               ai-code-prompt-pipeline-direct-command-predicate
               (funcall ai-code-prompt-pipeline-direct-command-predicate
                        processed-prompt))
          (when ai-code-prompt-pipeline-direct-command-function
            (funcall ai-code-prompt-pipeline-direct-command-function processed-prompt))
        (let* ((append-summary-p (and (not ai-code--suppress-org-summary-prompt)
                                      org-summary
                                      ai-code-prompt-pipeline-org-summary-function
                                      (derived-mode-p 'org-mode)
                                      (ignore-errors (save-excursion (org-back-to-heading t) t))
                                      (y-or-n-p "Append result summary to current section? ")))
               (final-prompt
                (if append-summary-p
                    (concat processed-prompt
                            (funcall ai-code-prompt-pipeline-org-summary-function))
                  processed-prompt))
               (ai-code--prompt-request
                (or ai-code--prompt-request
                    (make-ai-code-prompt-request :draft prompt-text))))
          (if send-function
              (ai-code--write-prompt-to-file-and-send final-prompt send-function)
            (ai-code--write-prompt-to-file-and-send final-prompt)))))))

(provide 'ai-code-prompt-pipeline)
;;; ai-code-prompt-pipeline.el ends here
