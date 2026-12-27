;;; ai-code-prompt-request.el --- Separate drafts from delivery context -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Retain only the editable draft and mandatory workflow instructions.
;; Never keep a session, transport closure or runtime observation for replay.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst ai-code--subagent-prefix "Use a sub-agent for this task.\n\n"
  "Instruction added to prompts when delegation is requested.")

(cl-defstruct ai-code-prompt-request draft constraints)

(defvar ai-code--prompt-request nil
  "Request being delivered through the existing prompt and advice API.")

(defvar ai-code--last-prompt-request nil
  "Request from the most recent successful delivery.")

(defvar ai-code--last-sent-prompt nil
  "Plain editable draft of the last successful request.")

(defun ai-code-prompt-request-text (request &optional prepared)
  "Render REQUEST with its constraints after editing.
PREPARED can include one-time context for the first delivery."
  (let ((text (or prepared (ai-code-prompt-request-draft request)))
        (rules (ai-code-prompt-request-constraints request)))
    (if (or (null rules) (string-suffix-p rules text))
        text
      (concat text rules))))

(defun ai-code-prompt-request-remember (draft)
  "Remember DRAFT and its workflow rules after successful delivery."
  (unless (string-blank-p draft)
    (let ((plain (substring-no-properties draft)))
      (setq ai-code--last-sent-prompt plain
            ai-code--last-prompt-request
            (make-ai-code-prompt-request
             :draft plain
             :constraints (and ai-code--prompt-request
                               (ai-code-prompt-request-constraints ai-code--prompt-request)))))))

(defun ai-code-prompt-request-for-replay ()
  "Return the last successful request, accepting legacy plain drafts."
  (if (and ai-code--last-prompt-request
           (eq ai-code--last-sent-prompt
               (ai-code-prompt-request-draft ai-code--last-prompt-request)))
      ai-code--last-prompt-request
    (make-ai-code-prompt-request :draft ai-code--last-sent-prompt)))

(provide 'ai-code-prompt-request)
;;; ai-code-prompt-request.el ends here
