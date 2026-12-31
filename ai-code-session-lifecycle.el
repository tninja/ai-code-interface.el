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
  "Return DIRECTORY normalized for robust session matching.
Remote TRAMP paths are normalized lexically without remote `file-truename'
round trips."
  (let ((expanded (expand-file-name directory)))
    (file-name-as-directory
     (if (file-remote-p expanded)
         expanded
       (file-truename expanded)))))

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
      (when-let* ((dir dir)
                  (table (buffer-local-value
                          'ai-code-backends-infra--session-process-table buffer))
                  (owner (gethash (ai-code-backends-infra--session-key dir new-instance)
                                  table))
                  ((not (eq owner (buffer-local-value
                                   'ai-code-backends-infra--session-process buffer))))
                  ((process-live-p owner)))
        (user-error "Session label '%s' is already running" label))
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
              (proc (or (buffer-local-value
                         'ai-code-backends-infra--session-process buffer)
                        (get-buffer-process buffer))))
          (unless (equal old-key new-key)
            (when (and proc (eq (gethash old-key table) proc))
              (remhash old-key table)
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

(defun ai-code-session-lifecycle--release
    (buffer process table prefix directory &optional close-buffer)
  "Release PROCESS entries in TABLE and detach its BUFFER for PREFIX and DIRECTORY.
Return non-nil if BUFFER still belongs to this session.  Match by object
identity even if a rename changed the key or a new session reused the name.
When CLOSE-BUFFER is non-nil, kill it before unregistering so the session
kill hook can still find its workspace peers."
  (when (and table process)
    (maphash (lambda (key owner)
               (when (eq process owner) (remhash key table)))
             table))
  (when (and (buffer-live-p buffer)
             (or (null process)
                 (eq process (buffer-local-value
                              'ai-code-backends-infra--session-process buffer))))
    (ai-code-backends-infra--forget-session-buffer prefix directory buffer)
    (unwind-protect
        (when close-buffer (kill-buffer buffer))
      (ai-code-session-unregister buffer))
    t))

(defun ai-code-backends-infra--cleanup-session
    (directory buffer-name process-table &optional instance-name prefix event process buffer)
  "Clean up the session in DIRECTORY and PROCESS-TABLE after EVENT.
Use the original PROCESS and BUFFER for asynchronous cleanup.  Synchronous
callers without a process use BUFFER-NAME, INSTANCE-NAME and PREFIX.
Keep abnormal exits visible for diagnostics."
  (unless process
    (setq buffer (get-buffer buffer-name))
    (remhash (ai-code-backends-infra--session-key
              directory (or instance-name
                            (and prefix (ai-code-backends-infra--session-instance-name
                                         buffer-name prefix))))
             process-table))
  (ai-code-session-lifecycle--release
   buffer process process-table prefix directory
   (or (null event) (string-prefix-p "finished" event))))

(defun ai-code-backends-infra--install-session-sentinel
    (process working-dir buffer-name process-table resolved-instance prefix
             cleanup-fn &optional buffer)
  "Chain the native sentinel and run CLEANUP-FN once on PROCESS exit.
Capture BUFFER at installation, using BUFFER-NAME as a fallback.
WORKING-DIR, PROCESS-TABLE, RESOLVED-INSTANCE and PREFIX describe the launch."
  (let* ((target (or buffer (get-buffer buffer-name)))
         (mistty (ignore-errors
                   (process-get process 'ai-code-backends-infra--mistty-sentinel)))
         (native (or (ignore-errors
                       (process-get process 'ai-code-backends-infra--ghostel-sentinel))
                     mistty))
         finished)
    (set-process-sentinel
     process
     (lambda (proc event)
       (let ((exited (memq (ignore-errors (process-status proc))
                           '(exit signal failed closed nil))))
         (unless finished
           (setq finished exited)
           (when (and native (or exited (not mistty)))
             (ignore-errors (funcall native proc event)))
           (when exited
             (unwind-protect
                 (ai-code-backends-infra--cleanup-session
                  working-dir buffer-name process-table resolved-instance prefix
                  (ai-code-backends-infra-ghostel-child-exit-event proc event)
                  proc target)
               (when cleanup-fn (funcall cleanup-fn))))))))))

(defun ai-code-backends-infra--install-session-kill-hook
    (buffer process working-dir _buffer-name process-table _resolved-instance prefix)
  "Release PROCESS in PROCESS-TABLE when BUFFER is killed.
Forget the selection for WORKING-DIR and PREFIX only if BUFFER owns it."
  (with-current-buffer buffer
    (add-hook 'kill-buffer-hook
              (lambda ()
                (ai-code-session-lifecycle--release
                 (current-buffer) process process-table prefix working-dir))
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

(cl-defun ai-code-backends-infra--handle-session-start-failure
    (buffer session-key process-table &optional prefix command working-dir
            (failed-process (gethash session-key process-table)))
  "Handle startup failure for BUFFER and SESSION-KEY in PROCESS-TABLE.
PREFIX, COMMAND, and WORKING-DIR identify the launch of FAILED-PROCESS."
  (let ((process failed-process))
    (when (eq process (gethash session-key process-table))
      (remhash session-key process-table))
    (ai-code-startup-diagnostics-report
     buffer process
     (or prefix
         (when (buffer-live-p buffer)
           (buffer-local-value 'ai-code-backends-infra--session-prefix buffer)))
     command working-dir)))

(provide 'ai-code-session-lifecycle)
;;; ai-code-session-lifecycle.el ends here
