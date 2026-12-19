;;; ai-code-session-lifecycle.el --- Manage terminal session ownership -*- lexical-binding: t; -*-

;; Author: Yoav Orot, Kang Tu, Silex, Steve Molitor, AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Keep the original infra entry points for backend callers.  A session's
;; process owns its table entry and buffer.  Names are for selection only.
;; The registry tracks live sessions and the directory map is a preference.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ai-code-session-registry)
(require 'ai-code-startup-diagnostics)

(defvar ai-code-backends-infra--directory-buffer-map)
(declare-function ai-code-backends-infra--configure-session-buffer
                  "ai-code-backends-infra" (buffer &optional escape-fn sequence))
(declare-function ai-code-backends-infra--display-buffer-in-side-window
                  "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra-ghostel-child-exit-event
                  "ai-code-backends-infra-ghostel" (process event))

(defvar-local ai-code-backends-infra--session-directory nil
  "Normalized working directory associated with the current session buffer.")

(defvar-local ai-code-backends-infra--session-prefix nil
  "Backend prefix associated with the current session buffer.")

(defvar-local ai-code-backends-infra--session-process-table nil
  "Process hash table associated with the current session buffer.")

(defvar-local ai-code-backends-infra--session-process nil
  "Process object associated with the current session buffer.")

(defvar-local ai-code-backends-infra--session-task-file nil
  "Task file associated with the current session buffer, when available.")

(defun ai-code-backends-infra--normalize-session-directory (directory)
  "Return DIRECTORY normalized for robust session matching."
  (file-name-as-directory (file-truename (expand-file-name directory))))

(defun ai-code-backends-infra--set-session-directory (buffer directory)
  "Store DIRECTORY on BUFFER for exact session matching."
  (when (and (buffer-live-p buffer) (stringp directory))
    (with-current-buffer buffer
      (setq-local ai-code-backends-infra--session-directory
                  (ai-code-backends-infra--normalize-session-directory directory)))))

(defun ai-code-backends-infra-session-directory (buffer)
  "Return BUFFER session directory, using legacy `default-directory' as fallback."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (cond
       ((and (stringp ai-code-backends-infra--session-directory)
             (> (length ai-code-backends-infra--session-directory) 0))
        (ai-code-backends-infra--normalize-session-directory
         ai-code-backends-infra--session-directory))
        ((and (stringp default-directory)
              (> (length default-directory) 0))
         (ai-code-backends-infra--normalize-session-directory
          default-directory))
        (t nil)))))

(defun ai-code-backends-infra--sync-session-registry (buffer working-dir prefix
                                                             &optional task-file)
  "Register or update BUFFER in the AI session registry.
WORKING-DIR is the session root.  PREFIX identifies the backend.
TASK-FILE records the originating AI task file when available."
  (when (buffer-live-p buffer)
    (let ((resolved-task-file
           (or task-file
               (with-current-buffer buffer
                 ai-code-backends-infra--session-task-file))))
      (with-current-buffer buffer
        (setq-local ai-code-backends-infra--session-prefix prefix)
        (setq-local ai-code-backends-infra--session-task-file resolved-task-file))
      (ai-code-session-register
       :buffer buffer
       :backend prefix
       :repo-root working-dir
       :task-file resolved-task-file))))

(defun ai-code-backends-infra--format-session-buffer-name (prefix label instance-name)
  "Return the session buffer name for PREFIX and LABEL.
When INSTANCE-NAME is non-nil and not \"default\", include it in the name."
  (let ((instance (and instance-name
                       (not (string= instance-name ""))
                       (not (string= instance-name "default"))
                       instance-name)))
    (format "*%s[%s%s]*"
            prefix
            label
            (if instance (format ":%s" instance) ""))))

(defun ai-code-backends-infra--session-buffer-name (prefix directory &optional instance-name)
  "Return a session buffer name for PREFIX in DIRECTORY.
When INSTANCE-NAME is non-nil and not \"default\", include it in the name."
  (ai-code-backends-infra--format-session-buffer-name
   prefix
   (file-name-nondirectory (directory-file-name directory))
   instance-name))

(defun ai-code-backends-infra--session-buffer-foreign-p (buffer directory)
  "Return non-nil when the session in BUFFER is not for DIRECTORY."
  (when-let* ((owner (ai-code-backends-infra-session-directory buffer)))
    (not (string= owner
                  (ai-code-backends-infra--normalize-session-directory directory)))))

(defun ai-code-backends-infra--unique-session-buffer-name (prefix directory &optional instance-name)
  "Return a session buffer name for PREFIX that no other directory holds.
Try the plain name of DIRECTORY first, then add its parent directories, then
a number for identical paths on different hosts.  INSTANCE-NAME is handled as
in `ai-code-backends-infra--session-buffer-name'."
  (let ((plain-name (ai-code-backends-infra--session-buffer-name
                     prefix directory instance-name)))
    (if (not (ai-code-backends-infra--session-buffer-foreign-p
              (get-buffer plain-name) directory))
        plain-name
      (let* ((parts (split-string
                     (replace-regexp-in-string
                      "[]:]" "-" (file-local-name (expand-file-name directory)) t t)
                     "/" t))
             (path (string-join parts "/")))
        (cl-loop for depth from 2
                 for label = (if (<= depth (length parts))
                                 (string-join (last parts depth) "/")
                               (format "%s-%d" path (1+ (- depth (length parts)))))
                 for name = (ai-code-backends-infra--format-session-buffer-name
                             prefix label instance-name)
                 unless (ai-code-backends-infra--session-buffer-foreign-p
                         (get-buffer name) directory)
                 return name)))))

(defun ai-code-backends-infra--normalize-instance-name (instance-name)
  "Return a normalized INSTANCE-NAME, defaulting to \"default\"."
  (if (and instance-name (not (string= instance-name "")))
      instance-name
    "default"))

(defun ai-code-backends-infra--session-key (directory instance-name)
  "Return a session key for DIRECTORY and INSTANCE-NAME."
  (cons (ai-code-backends-infra--normalize-session-directory directory)
        (ai-code-backends-infra--normalize-instance-name instance-name)))

(defun ai-code-backends-infra--session-map-key (prefix directory)
  "Return a map key for PREFIX and DIRECTORY."
  (cons prefix (ai-code-backends-infra--normalize-session-directory directory)))

(defun ai-code-backends-infra--parse-session-buffer-name (buffer-name prefix)
  "Parse BUFFER-NAME for PREFIX.
Return a cons of (base-name . instance-name) or nil."
  (when (string-match
         (format "\\`\\*%s\\[\\([^]:]+\\)\\(?::\\([^]]+\\)\\)?\\]\\*\\'"
                 (regexp-quote prefix))
         buffer-name)
    (cons (match-string 1 buffer-name)
          (match-string 2 buffer-name))))

(defun ai-code-backends-infra--session-instance-name (buffer-name prefix)
  "Return instance name for BUFFER-NAME with PREFIX."
  (when-let* ((parsed (ai-code-backends-infra--parse-session-buffer-name buffer-name prefix)))
    (ai-code-backends-infra--normalize-instance-name (cdr parsed))))

(defun ai-code-backends-infra-rename-session-buffer (buffer prefix working-dir label)
  "Rename managed session BUFFER for PREFIX and WORKING-DIR to LABEL.
Update the session's `process-table' key when tracked.  Return the new
buffer name, or nil when BUFFER does not use managed session naming."
  (when-let* (((buffer-live-p buffer))
              ((stringp prefix))
              (parsed (ai-code-backends-infra--parse-session-buffer-name
                       (buffer-name buffer) prefix)))
    (let* ((base (car parsed))
           (old-instance (ai-code-backends-infra--normalize-instance-name
                          (cdr parsed)))
           (new-instance (ai-code-backends-infra--normalize-instance-name label))
           (dir (or (ai-code-backends-infra-session-directory buffer)
                    working-dir))
           (candidate (ai-code-backends-infra--format-session-buffer-name
                       prefix base new-instance))
           (target-name
            (if (and dir
                     (get-buffer candidate)
                     (not (eq (get-buffer candidate) buffer))
                     (ai-code-backends-infra--session-buffer-foreign-p
                      (get-buffer candidate) dir))
                (ai-code-backends-infra--unique-session-buffer-name
                 prefix dir new-instance)
              candidate)))
      (when-let* ((existing (get-buffer target-name))
                  ((not (eq existing buffer))))
        (if-let* ((proc (get-buffer-process existing))
                  ((process-live-p proc)))
            (user-error "Session buffer '%s' is already running" target-name)
          (with-current-buffer existing
            (rename-buffer (generate-new-buffer-name (buffer-name existing))))))
      (with-current-buffer buffer
        (rename-buffer target-name))
      (when-let* ((dir dir)
                  (table (buffer-local-value
                          'ai-code-backends-infra--session-process-table
                          buffer)))
        (let ((old-key (ai-code-backends-infra--session-key dir old-instance))
              (new-key (ai-code-backends-infra--session-key dir new-instance))
              (proc (or (get-buffer-process buffer)
                        (buffer-local-value
                         'ai-code-backends-infra--session-process buffer))))
          (unless (equal old-key new-key)
            (when (and proc (eq (gethash old-key table) proc))
              (remhash old-key table))
            (when proc
              (puthash new-key proc table)))))
      target-name)))

(defun ai-code-backends-infra--remember-session-buffer (prefix directory buffer)
  "Remember BUFFER as the last selected session for PREFIX and DIRECTORY."
  (when (and prefix directory buffer)
    (puthash (ai-code-backends-infra--session-map-key prefix directory)
             buffer
             ai-code-backends-infra--directory-buffer-map)))

(defun ai-code-backends-infra--forget-session-buffer (prefix directory buffer)
  "Forget BUFFER if it's the remembered session for PREFIX and DIRECTORY."
  (when (and prefix directory buffer)
    (let* ((key (ai-code-backends-infra--session-map-key prefix directory))
           (existing (gethash key ai-code-backends-infra--directory-buffer-map)))
      (when (eq existing buffer)
        (remhash key ai-code-backends-infra--directory-buffer-map)))))

(defun ai-code-backends-infra--cleanup-session (directory buffer-name process-table
                                                          &optional instance-name prefix event)
  "Clean up a session for DIRECTORY using BUFFER-NAME and PROCESS-TABLE.
INSTANCE-NAME and PREFIX identify the session map entry to remove.
EVENT is the process sentinel event string.  When EVENT is non-nil and does
not start with \"finished\", the buffer is preserved so the user can inspect
any error output left behind by the CLI."
  (let* ((resolved-instance (or instance-name
                                (and prefix
                                     (ai-code-backends-infra--session-instance-name
                                      buffer-name
                                      prefix))
                                 "default"))
         (key (ai-code-backends-infra--session-key directory resolved-instance)))
    (remhash key process-table))
  (when-let* ((buffer (get-buffer buffer-name)))
    (ai-code-backends-infra--forget-session-buffer prefix directory buffer)
    (ai-code-session-unregister buffer)
    (when (buffer-live-p buffer)
      (when (or (null event)
                (string-prefix-p "finished" event))
        (kill-buffer buffer)))))

(defun ai-code-backends-infra--install-session-sentinel (process working-dir buffer-name
                                                                 process-table resolved-instance
                                                                 prefix cleanup-fn &optional buffer)
  "Install exit cleanup sentinel on PROCESS, preserving backend sentinels.
WORKING-DIR, BUFFER-NAME, PROCESS-TABLE, RESOLVED-INSTANCE, PREFIX,
CLEANUP-FN, and optional BUFFER identify the session resources to clean
up when PROCESS exits."
  (let ((previous-sentinel
         (ignore-errors
           (or (process-get process 'ai-code-backends-infra--ghostel-sentinel)
               (process-get process 'ai-code-backends-infra--mistty-sentinel))))
        (mistty-sentinel (ignore-errors
                           (process-get process 'ai-code-backends-infra--mistty-sentinel))))
    (set-process-sentinel
     process
     (lambda (proc event)
       (when (or (not mistty-sentinel)
                 (memq (process-status proc) '(exit signal failed closed)))
         (when previous-sentinel
           (ignore-errors
             (funcall previous-sentinel proc event)))
         (let* ((target-buffer
                 (or (and (buffer-live-p buffer) buffer)
                     (let ((proc-buf (and (processp proc) (process-buffer proc))))
                       (and (buffer-live-p proc-buf) proc-buf))))
                (current-name (if target-buffer
                                  (buffer-name target-buffer)
                                buffer-name))
                (current-instance
                 (or (and target-buffer prefix
                          (ai-code-backends-infra--session-instance-name
                           current-name prefix))
                     resolved-instance)))
           (ai-code-backends-infra--cleanup-session
            working-dir
            current-name
            process-table
            current-instance
            prefix
            (ai-code-backends-infra-ghostel-child-exit-event proc event)))
         (when cleanup-fn
           (funcall cleanup-fn)))))))

(defun ai-code-backends-infra--install-session-kill-hook (buffer process working-dir buffer-name
                                                                  process-table resolved-instance
                                                                  prefix)
  "Install buffer-local `kill-buffer-hook' in BUFFER to clean session state.
Removes the `process-table' entry only if it still points to PROCESS, using
WORKING-DIR, BUFFER-NAME, PROCESS-TABLE, RESOLVED-INSTANCE, and PREFIX."
  (with-current-buffer buffer
    (add-hook 'kill-buffer-hook
              (lambda ()
                (when process-table
                  (let ((key (ai-code-backends-infra--session-key
                              working-dir
                              (or (and prefix
                                       (ai-code-backends-infra--session-instance-name
                                        (buffer-name (current-buffer))
                                        prefix))
                                  resolved-instance
                                  (and prefix
                                       (ai-code-backends-infra--session-instance-name
                                        buffer-name
                                        prefix))
                                  "default"))))
                    ;; Only remove if the table still points to this buffer's process.
                    (when (eq (gethash key process-table) process)
                      (remhash key process-table))))
                (ai-code-session-unregister (current-buffer))
                (ai-code-backends-infra--forget-session-buffer
                 prefix
                 working-dir
                 (current-buffer)))
              nil t)))

(defun ai-code-backends-infra--finalize-started-session (buffer process
                                                                 working-dir buffer-name
                                                                 process-table resolved-instance
                                                                 prefix escape-fn cleanup-fn
                                                                 multiline-input-sequence
                                                                 post-start-fn
                                                                 &optional task-file)
  "Finalize a successfully started session BUFFER and PROCESS.
WORKING-DIR, BUFFER-NAME, PROCESS-TABLE, RESOLVED-INSTANCE, and PREFIX
identify the session for cleanup and reuse.  ESCAPE-FN, CLEANUP-FN,
MULTILINE-INPUT-SEQUENCE, POST-START-FN, and TASK-FILE install session
behavior."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local ai-code-backends-infra--session-process-table process-table
                  ai-code-backends-infra--session-process process)))
  (ai-code-backends-infra--install-session-sentinel
   process working-dir buffer-name process-table resolved-instance prefix cleanup-fn buffer)
  (ai-code-backends-infra--configure-session-buffer
   buffer escape-fn multiline-input-sequence)
  (when post-start-fn
    (funcall post-start-fn buffer process resolved-instance))
  (ai-code-backends-infra--install-session-kill-hook
   buffer process working-dir buffer-name process-table resolved-instance prefix)
  (ai-code-backends-infra--remember-session-buffer prefix working-dir buffer)
  (ai-code-backends-infra--sync-session-registry
   buffer working-dir prefix task-file)
  (ai-code-backends-infra--display-buffer-in-side-window buffer))

(defun ai-code-backends-infra--handle-session-start-failure
    (buffer session-key process-table &optional prefix command working-dir)
  "Handle startup failure for BUFFER and SESSION-KEY in PROCESS-TABLE.
PREFIX, COMMAND, and WORKING-DIR identify the failed launch."
  (let ((process (gethash session-key process-table)))
    (remhash session-key process-table)
    (ai-code-startup-diagnostics-report
     buffer process
     (or prefix
         (when (buffer-live-p buffer)
           (buffer-local-value 'ai-code-backends-infra--session-prefix buffer)))
     command working-dir)))

(provide 'ai-code-session-lifecycle)
;;; ai-code-session-lifecycle.el ends here
