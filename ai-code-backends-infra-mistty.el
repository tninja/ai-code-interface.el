;;; ai-code-backends-infra-mistty.el --- Experimental MisTTY terminal -*- lexical-binding: t; -*-

;; Author: AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Optional Alacritty-based MisTTY support.  Leave interactive editing
;; and rendering to MisTTY; reuse AI Code's session infrastructure.

;;; Code:

(require 'ai-code-session-link)

(declare-function mistty-mode "mistty" ())
(declare-function mistty-exec "mistty" (program &rest args))
(declare-function mistty-alacritty-load "mistty-alacritty" (&optional noerror))
(declare-function mistty-cursor "mistty" ())
(declare-function mistty-translate-key "mistty-kbd" (key &optional n noerror))
(declare-function mistty--queue-empty-p "mistty-queue" (queue))
(declare-function mistty--queue-more-interacts "mistty-queue" (queue))
(declare-function mistty-terminal-size-tracks-window "mistty" ())
(declare-function ai-code-backends-infra--configure-session-input-shortcuts "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--install-navigation-cursor-sync "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--sync-terminal-cursor "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--set-session-directory "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--reset-program-status-state "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-program-status-output "ai-code-backends-infra" (process output))
(declare-function ai-code-backends-infra--output-meaningful-p "ai-code-backends-infra" (output))
(declare-function ai-code-backends-infra--note-meaningful-output "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--send-string-with-paste "ai-code-backends-infra"
                  (string paste send-function paste-function paste-active-p backend-name))
(declare-function ai-code-editor-viewport-filter-output "ai-code-editor-viewport-transport" (process output))

(defvar mistty-proc)
(defvar mistty-terminal-type)
(defvar mistty-at-end)
(defvar mistty-sync-marker)
(defvar mistty-bracketed-paste)
(defvar mistty--queue)
(defvar mistty--changesets)
(defvar mistty--inhibit)
(defvar mistty--inhibit-refresh)
(defvar ai-code-backends-infra--session-terminal-backend)
(defvar ai-code-editor-viewport-source-cursor-function)

(defun ai-code-backends-infra-mistty-ensure-backend ()
  "Require MisTTY with the Alacritty module and replay guards."
  (unless (and (require 'mistty nil t)
               (fboundp 'mistty-exec)
               (fboundp 'mistty--queue-empty-p)
               (fboundp 'mistty--queue-more-interacts)
               (fboundp 'mistty-alacritty-load)
               (mistty-alacritty-load 'noerror))
    (user-error "Install current MisTTY and its Alacritty module (M-x mistty-install-dwim)")))

(defun ai-code-backends-infra-mistty-navigation-mode-p ()
  "Return non-nil when point is in the MisTTY scrollback region."
  (or buffer-read-only
      (and (bound-and-true-p mistty-sync-marker)
           (< (point) mistty-sync-marker))))

(defun ai-code-backends-infra-mistty-install-navigation-cursor-sync ()
  "Install cursor synchronization for the MisTTY work buffer."
  (add-hook 'post-command-hook
            #'ai-code-backends-infra--sync-terminal-cursor nil t))

(defun ai-code-backends-infra-mistty--write (string)
  "Write STRING to a live MisTTY PTY only when no edit replay is pending.
The public MisTTY input command can enqueue text or edit the local
buffer instead of sending bytes.  AI Code records submission after I/O
returns, so reject concurrent edits rather than silently enqueue them."
  (unless (and (bound-and-true-p mistty-proc)
               (process-live-p mistty-proc))
    (user-error "MisTTY session is no longer running"))
  (unless (and (bound-and-true-p mistty--queue)
               (mistty--queue-empty-p mistty--queue)
               (not (mistty--queue-more-interacts mistty--queue))
               (not (bound-and-true-p mistty--changesets))
               (not (bound-and-true-p mistty--inhibit))
               (not (bound-and-true-p mistty--inhibit-refresh)))
    (user-error "MisTTY is synchronizing input; finish the edit and retry"))
  (process-send-string mistty-proc string))

(defun ai-code-backends-infra-mistty-send-string (string &optional paste)
  "Send STRING to MisTTY, using bracketed PASTE when requested."
  (ai-code-backends-infra--send-string-with-paste
   string paste #'ai-code-backends-infra-mistty--write
   (lambda (text)
     (when (string-match-p (regexp-quote "\e[201~") text)
       (user-error "MisTTY paste contains a bracketed-paste terminator"))
     (ai-code-backends-infra-mistty--write
      (concat "\e[200~" text "\e[201~")))
   (lambda () (bound-and-true-p mistty-bracketed-paste))
   "MisTTY"))

(defun ai-code-backends-infra-mistty--send-key (key)
  "Translate KEY using MisTTY's terminal keyboard protocol and send it."
  (ai-code-backends-infra-mistty--write (mistty-translate-key key)))

(defun ai-code-backends-infra-mistty-send-return ()
  "Send Return to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "RET")))

(defun ai-code-backends-infra-mistty-send-escape ()
  "Send Escape to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "ESC")))

(defun ai-code-backends-infra-mistty-send-backspace ()
  "Send Backspace to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "DEL")))

(defun ai-code-backends-infra-mistty-resize-handler ()
  "Return nil because MisTTY manages terminal model and PTY resizing."
  nil)

(defun ai-code-backends-infra-mistty-sync-dimensions ()
  "Let MisTTY size both its terminal model and PTY to its windows."
  (mistty-terminal-size-tracks-window))

(defun ai-code-backends-infra-mistty--filter (buffer original process output)
  "Observe OUTPUT for AI Code before passing it to ORIGINAL.
BUFFER is the MisTTY work buffer and PROCESS is its PTY.  Do not strip
alternate-screen transitions: MisTTY uses them to manage edit replay."
  (if (not (buffer-live-p buffer))
      (funcall original process output)
    (let ((filtered (with-current-buffer buffer
                      (ai-code-editor-viewport-filter-output process output))))
      (with-current-buffer buffer
        (ai-code-backends-infra--note-program-status-output process filtered))
      (funcall original process filtered)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (ai-code-backends-infra--output-meaningful-p filtered)
            (ai-code-backends-infra--note-meaningful-output))
          (ai-code-session-link--linkify-recent-output filtered))))))

(defun ai-code-backends-infra-mistty-create-session
    (buffer-name working-dir command env-vars)
  "Create MisTTY BUFFER-NAME in WORKING-DIR with COMMAND and ENV-VARS.
COMMAND is an argv list.  Require Alacritty rather than silently falling
back to eterm, whose process belongs to a separate internal buffer."
  (let* ((working-dir (file-name-as-directory (expand-file-name working-dir)))
         (buffer (get-buffer-create buffer-name))
         (process-environment (append env-vars process-environment)))
    (with-current-buffer buffer
      (setq-local default-directory working-dir)
      (mistty-mode)
      (setq-local default-directory working-dir)
      (setq-local mistty-terminal-type 'alacritty)
      (setq-local mistty-at-end nil)
      (setq-local ai-code-backends-infra--session-terminal-backend 'mistty)
      (ai-code-backends-infra--set-session-directory buffer working-dir)
      (ai-code-backends-infra--reset-program-status-state)
      (mistty-exec command)
      (let ((proc mistty-proc))
        (unless (and (processp proc) (eq proc (get-buffer-process buffer)))
          (when (processp proc) (delete-process proc))
          (user-error "MisTTY did not create an Alacritty work-buffer process"))
        (setq-local ai-code-editor-viewport-source-cursor-function #'mistty-cursor)
        (ai-code-backends-infra--configure-session-input-shortcuts)
        (ai-code-backends-infra--install-navigation-cursor-sync)
        (process-put proc 'ai-code-backends-infra--mistty-sentinel
                     (process-sentinel proc))
        (let ((original (process-filter proc)))
          (set-process-filter
           proc (lambda (process output)
                  (ai-code-backends-infra-mistty--filter
                   buffer original process output))))
        (cons buffer proc)))))

(provide 'ai-code-backends-infra-mistty)
;;; ai-code-backends-infra-mistty.el ends here
