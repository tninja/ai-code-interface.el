;;; ai-code-rovo-cli.el --- Atlassian Rovo CLI sessions -*- lexical-binding: t; -*-

;; Author: Shubham Raizada
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Run the standalone Rovo CLI in AI Code's shared terminal sessions.

;;; Code:

(require 'ai-code-backends)
(require 'ai-code-backends-infra)
(require 'browse-url)

(defgroup ai-code-rovo-cli nil
  "Atlassian Rovo CLI integration."
  :group 'ai-code
  :prefix "ai-code-rovo-cli-")

(defcustom ai-code-rovo-cli-program "rovo"
  "Path to the standalone Rovo CLI executable."
  :type 'string
  :group 'ai-code-rovo-cli)

(defcustom ai-code-rovo-cli-program-switches nil
  "Additional options to pass after the Rovo run subcommand."
  :type '(repeat string)
  :group 'ai-code-rovo-cli)

(defconst ai-code-rovo-cli--session-prefix "rovo"
  "Buffer name prefix for Rovo sessions.")

(defvar ai-code-rovo-cli--processes (make-hash-table :test 'equal)
  "Map Rovo session keys to terminal processes.")

;;;###autoload
(defun ai-code-rovo-cli-install ()
  "Open Atlassian's platform-specific Rovo CLI installation instructions."
  (interactive)
  (browse-url "https://community.atlassian.com/forums/discussion/3315222/introducing-rovo-cli-beta"))

;;;###autoload
(defun ai-code-rovo-cli-upgrade ()
  "Upgrade the executable configured in `ai-code-rovo-cli-program'."
  (interactive)
  ;; The compilation shell's PATH can differ from Emacs's `exec-path'.
  (let ((program (executable-find ai-code-rovo-cli-program)))
    (unless program
      (user-error "Cannot find Rovo CLI executable %s" ai-code-rovo-cli-program))
    (compile (concat (shell-quote-argument program) " upgrade"))))

;;;###autoload
(defun ai-code-rovo-cli (&optional arg)
  "Start an interactive Rovo session.
With prefix ARG, prompt for arguments, directory and session name."
  (interactive "P")
  (ai-code-backends-infra--start-cli-session
   (list :program ai-code-rovo-cli-program
         :switches (cons "run" ai-code-rovo-cli-program-switches)
         :label "Rovo"
         :process-table ai-code-rovo-cli--processes
         :session-prefix ai-code-rovo-cli--session-prefix)
   arg))

;;;###autoload
(defun ai-code-rovo-cli-resume (&optional arg)
  "Restore the selected session UUID or the last Rovo session in this workspace.
With prefix ARG, prompt for arguments instead of using the selection."
  (interactive "P")
  (let* ((session-id (and (null arg)
                          (ai-code-backends-infra--selected-session-id)))
         (ai-code-rovo-cli-program-switches
          (append ai-code-rovo-cli-program-switches
                  '("--restore") (when session-id (list session-id)))))
    (ai-code-rovo-cli arg)))

;;;###autoload
(defun ai-code-rovo-cli-switch-to-buffer (&optional force-prompt)
  "Switch to a Rovo session buffer.
When FORCE-PROMPT is non-nil, prompt to select a session."
  (interactive "P")
  (ai-code-backends-infra--cli-switch-to-buffer
   "Rovo" ai-code-rovo-cli--session-prefix force-prompt))

;;;###autoload
(defun ai-code-rovo-cli-send-command (line)
  "Send LINE to the current Rovo session."
  (interactive "sRovo> ")
  (ai-code-backends-infra--cli-send-command
   "Rovo" ai-code-rovo-cli--session-prefix line))

(provide 'ai-code-rovo-cli)

;;; ai-code-rovo-cli.el ends here
