;;; ai-code-session-registry.el --- Track AI sessions and worktree metadata -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Track AI sessions and worktree metadata.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function ai-code--session-project-root "ai-code-utils" (&optional project-only))
(declare-function ai-code--worktree-main-repo-root "ai-code-utils" (&optional dir))
(declare-function ai-code-backends-infra--session-instance-name "ai-code-backends-infra" (buffer-name prefix))
(declare-function ai-code-backends-infra-rename-session-buffer
                  "ai-code-backends-infra" (buffer prefix working-dir label))
(declare-function magit-get-current-branch "magit-git" ())
(declare-function magit-git-lines "magit-git" (&rest args))

(cl-defstruct ai-code-session
  id
  buffer
  backend
  repo-root
  task-file
  created-at
  updated-at
  metadata)

(defvar ai-code-session--sessions (make-hash-table :test 'equal)
  "Hash table mapping AI session ids to `ai-code-session' objects.")

(defvar ai-code-session-rename-label-history nil
  "Minibuffer history for renaming AI session labels.")

(defvar ai-code-session-changed-hook nil
  "Functions called with EVENT and DATA after a registry change.
EVENT is `registered', `removed', `metadata' or `refreshed'.  DATA is the
previous buffer, removed buffer, changed plist or nil respectively.")

(defvar ai-code-session-before-kill-hook nil
  "Hook run before killing a registered session buffer.
The session is still registered, and its buffer is current.  Run only
after Emacs has accepted its kill-buffer queries.")

(defun ai-code-session--on-buffer-kill ()
  "Notify session views and unregister the buffer before it is destroyed."
  (when-let* ((session (ai-code-session-get (current-buffer))))
    (run-hooks 'ai-code-session-before-kill-hook)
    (ai-code-session-unregister (ai-code-session-id session))))

(defvar ai-code-session--next-id 0
  "Counter used to generate lightweight AI session ids.")

(defvar ai-code-session--in-refresh nil
  "Non-nil while refreshing sessions or the session dashboard.")

(defvar ai-code-session--project-root-cache (make-hash-table :test 'equal)
  "Map normalized workspace directories to their main repository roots.
Resolving a linked worktree runs Git, so lightweight dashboard redraws
reuse this cache.  `ai-code-session-refresh' clears it.")

(defun ai-code-session--generate-id ()
  "Return a new AI session id."
  (format "S%s" (cl-incf ai-code-session--next-id)))

(defun ai-code-session--normalize-backend (backend)
  "Return BACKEND normalized for storage."
  (cond
   ((symbolp backend) (symbol-name backend))
   ((stringp backend) backend)
   (t nil)))

(defun ai-code-session--normalize-directory (directory)
  "Return DIRECTORY as a canonical absolute directory path.
Remote TRAMP paths are normalized lexically without remote `file-truename'
round trips."
  (when (and (stringp directory)
             (not (string-empty-p directory)))
    (let ((expanded (expand-file-name directory)))
      (file-name-as-directory
       (if (file-remote-p expanded)
           expanded
         (file-truename expanded))))))

(defun ai-code-session--project-root (directory)
  "Return the main Git repository root for DIRECTORY, or normalized DIRECTORY.
Linked Git worktrees resolve to their shared main repository so `project'
scope groups all branches and worktrees of the same repository together.
Results are cached in `ai-code-session--project-root-cache'."
  (when-let* ((norm (ai-code-session--normalize-directory directory)))
    (with-memoization (gethash norm ai-code-session--project-root-cache)
      (ai-code-session--normalize-directory
       (or (and (fboundp 'ai-code--worktree-main-repo-root)
                (ai-code--worktree-main-repo-root norm))
           (when-let* ((dot-git (locate-dominating-file norm ".git"))
                       (git-file (expand-file-name ".git" dot-git))
                       ((file-regular-p git-file))
                       (gitdir
                        (with-temp-buffer
                          (insert-file-contents git-file)
                          (and (looking-at "gitdir:[ \t]*\\(.+\\)")
                               (expand-file-name (string-trim (match-string 1))
                                                 dot-git))))
                       (commondir-file (expand-file-name "commondir" gitdir))
                       ((file-readable-p commondir-file))
                       (common
                        (with-temp-buffer
                          (insert-file-contents commondir-file)
                          (file-truename (expand-file-name (string-trim (buffer-string))
                                                           gitdir)))))
             (if (equal (file-name-nondirectory (directory-file-name common)) ".git")
                 (expand-file-name ".." common)
               common))
           norm)))))

(defun ai-code-session--normalize-file (file)
  "Return FILE normalized as an absolute file path."
  (when (and (stringp file)
             (not (string-empty-p file)))
    (expand-file-name file)))

(defun ai-code-session--find-by-buffer (buffer)
  "Return the session object associated with BUFFER, or nil."
  (when (buffer-live-p buffer)
    (cl-find-if (lambda (session)
                  (eq (ai-code-session-buffer session) buffer))
                (hash-table-values ai-code-session--sessions))))

(defun ai-code-session--merge-plists (base plist)
  "Return BASE with the plist values from PLIST applied."
  (let ((result (copy-sequence (or base '()))))
    (while plist
      (setq result (plist-put result (pop plist) (pop plist))))
    result))

(cl-defun ai-code-session-register (&key buffer backend repo-root task-file metadata id)
  "Register or update an AI session and return it.
BUFFER is the session buffer.  BACKEND, REPO-ROOT, TASK-FILE, and METADATA
describe the session.  ID is optional and mainly useful when restoring state."
  (unless (buffer-live-p buffer)
    (user-error "Cannot register session without a live buffer"))
  (let* ((now (current-time))
         (session (or (and id (gethash id ai-code-session--sessions))
                      (ai-code-session--find-by-buffer buffer)))
         (old-buffer (and session (ai-code-session-buffer session)))
         (normalized-backend (and backend (ai-code-session--normalize-backend backend)))
         (normalized-root (and repo-root (ai-code-session--normalize-directory repo-root)))
         (normalized-task (and task-file (ai-code-session--normalize-file task-file)))
         (changed (or (null session)
                      (and normalized-backend
                           (not (equal normalized-backend
                                       (ai-code-session-backend session))))
                      (and normalized-root
                           (not (equal normalized-root
                                       (ai-code-session-repo-root session))))
                      (and normalized-task
                           (not (equal normalized-task
                                       (ai-code-session-task-file session)))))))
    (if session
        (progn
          (setf (ai-code-session-buffer session) buffer
                (ai-code-session-updated-at session) now)
          (when normalized-backend
            (setf (ai-code-session-backend session) normalized-backend))
          (when normalized-root
            (setf (ai-code-session-repo-root session) normalized-root))
          (when normalized-task
            (setf (ai-code-session-task-file session) normalized-task))
          (when metadata
            (setf (ai-code-session-metadata session)
                  (ai-code-session--merge-plists
                   (ai-code-session-metadata session)
                   metadata))))
      (setq session
            (make-ai-code-session
             :id (or id (ai-code-session--generate-id))
             :buffer buffer
             :backend (ai-code-session--normalize-backend backend)
             :repo-root (ai-code-session--normalize-directory repo-root)
             :task-file (ai-code-session--normalize-file task-file)
             :created-at now
             :updated-at now
             :metadata (copy-sequence metadata)))
      (puthash (ai-code-session-id session) session ai-code-session--sessions))
    ;; Run before terminal-specific kill hooks can unregister this session.
    (when (and (buffer-live-p old-buffer) (not (eq old-buffer buffer)))
      (with-current-buffer old-buffer
        (remove-hook 'kill-buffer-hook #'ai-code-session--on-buffer-kill t)))
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook #'ai-code-session--on-buffer-kill -90 t))
    (when (or changed
              (not (eq old-buffer buffer))
              (plist-member metadata :branch))
      (run-hook-with-args 'ai-code-session-changed-hook 'registered
                          (unless (eq old-buffer buffer) old-buffer)))
    session))

(defun ai-code-session-unregister (id-or-buffer)
  "Remove the session identified by ID-OR-BUFFER from the registry."
  (when-let* ((session (ai-code-session-get id-or-buffer)))
    (remhash (ai-code-session-id session) ai-code-session--sessions)
    (when (buffer-live-p (ai-code-session-buffer session))
      (with-current-buffer (ai-code-session-buffer session)
        (remove-hook 'kill-buffer-hook #'ai-code-session--on-buffer-kill t)))
    (run-hook-with-args 'ai-code-session-changed-hook 'removed
                        (ai-code-session-buffer session))))

(defun ai-code-session-get (id-or-buffer)
  "Return the registered session identified by ID-OR-BUFFER."
  (cond
   ((bufferp id-or-buffer)
    (ai-code-session--find-by-buffer id-or-buffer))
   ((and (stringp id-or-buffer)
         (not (string-empty-p id-or-buffer)))
    (gethash id-or-buffer ai-code-session--sessions))
   (t nil)))

(defun ai-code-session-list ()
  "Return the current registered AI sessions ordered by recent activity."
  (sort (copy-sequence (hash-table-values ai-code-session--sessions))
        (lambda (left right)
          (time-less-p (ai-code-session-updated-at right)
                       (ai-code-session-updated-at left)))))

(defun ai-code-session-update-metadata (id-or-buffer metadata)
  "Merge METADATA into the session identified by ID-OR-BUFFER."
  (when-let* ((session (ai-code-session-get id-or-buffer)))
    (setf (ai-code-session-metadata session)
          (ai-code-session--merge-plists
           (ai-code-session-metadata session)
           metadata)
          (ai-code-session-updated-at session) (current-time))
    (run-hook-with-args 'ai-code-session-changed-hook 'metadata metadata)
    session))

(defun ai-code-session-label (session)
  "Return the display label for SESSION, falling back to its CLI instance name."
  (let ((buffer (ai-code-session-buffer session))
        (backend (ai-code-session-backend session)))
    (or (plist-get (ai-code-session-metadata session) :label)
        (and (buffer-live-p buffer)
             backend
             (fboundp 'ai-code-backends-infra--session-instance-name)
             (ai-code-backends-infra--session-instance-name
              (buffer-name buffer) backend)))))

;;;###autoload
(defun ai-code-session-rename-label ()
  "Rename the current AI session's display label.
The new label must be unique among existing AI sessions."
  (interactive)
  (let* ((buffer (current-buffer))
         (session (or (ai-code-session-get buffer)
                      (user-error "Current buffer is not an AI coding session")))
         (label (let ((history-add-new-input nil))
                  (string-trim
                   (read-string "Rename session label: "
                                (ai-code-session-label session)
                                'ai-code-session-rename-label-history)))))
    (unless (eq (ai-code-session-get buffer) session)
      (user-error "AI session is no longer available"))
    (when (or (string-empty-p label) (string-match-p "[][:cntrl:]]" label))
      (user-error "Enter a non-empty session label without ']' on one line"))
    (unless (equal label (ai-code-session-label session))
      (when (cl-some (lambda (other)
                       (and (not (eq session other))
                            (buffer-live-p (ai-code-session-buffer other))
                            (equal label (ai-code-session-label other))))
                     (hash-table-values ai-code-session--sessions))
        (user-error "Session label '%s' is already in use" label))
      (let ((renamed (and (fboundp 'ai-code-backends-infra-rename-session-buffer)
                          (ai-code-backends-infra-rename-session-buffer
                           buffer
                           (ai-code-session-backend session)
                           (ai-code-session-repo-root session)
                           label))))
        (ai-code-session-update-metadata buffer (list :label (unless renamed label))))
      (add-to-history 'ai-code-session-rename-label-history label)
      (message "Session label renamed to '%s'" label))))

(defun ai-code-session--status (session)
  "Return a simple status string for SESSION."
  (let ((buffer (ai-code-session-buffer session)))
    (if (and (buffer-live-p buffer)
             (when-let* ((process (get-buffer-process buffer)))
               (process-live-p process)))
        "running"
      "stopped")))

(defun ai-code-session--branch (repo-root)
  "Return the current branch for REPO-ROOT, or nil."
  (when (and repo-root (file-directory-p repo-root))
    (let ((default-directory repo-root))
      (ignore-errors
        (magit-get-current-branch)))))

(defun ai-code-session--dirty-count (repo-root)
  "Return the dirty file count for REPO-ROOT, or nil."
  (when (and repo-root (file-directory-p repo-root))
    (let ((default-directory repo-root))
      (ignore-errors
        (length
         (magit-git-lines "status" "--porcelain" "--untracked-files=normal"))))))

(defun ai-code-session--parse-shortstat (line)
  "Return (INSERTIONS . DELETIONS) from a `git diff --shortstat' LINE, or nil."
  (when (and (stringp line) (string-match-p "changed" line))
    (cl-flet ((count (regexp)
                (if (string-match regexp line)
                    (string-to-number (match-string 1 line))
                  0)))
      (cons (count "\\([0-9]+\\) insertion")
            (count "\\([0-9]+\\) deletion")))))

(defun ai-code-session--diff-stat (repo-root)
  "Return (INSERTIONS . DELETIONS) of uncommitted changes in REPO-ROOT, or nil."
  (when (and repo-root (file-directory-p repo-root))
    (let ((default-directory repo-root))
      (ignore-errors
        (ai-code-session--parse-shortstat
         (car (magit-git-lines "diff" "--shortstat" "HEAD")))))))

(defun ai-code-session--default-metadata (session &optional cache)
  "Return refreshed metadata for SESSION, using CACHE for Git data."
  (let* ((root (ai-code-session-repo-root session))
         (metadata (ai-code-session-metadata session))
         (git (or (and cache (gethash root cache))
                  (let ((snapshot (list (ai-code-session--branch root)
                                        (ai-code-session--dirty-count root)
                                        (ai-code-session--diff-stat root))))
                    (when cache (puthash root snapshot cache))
                    snapshot))))
    (pcase-let ((`(,branch ,dirty-count ,diff-stat) git))
      (list :branch (or branch (plist-get metadata :branch))
            :status (ai-code-session--status session)
            :dirty-count (or dirty-count (plist-get metadata :dirty-count) 0)
            :insertions (car diff-stat)
            :deletions (cdr diff-stat)))))

(defun ai-code-session-refresh ()
  "Refresh session state and return the live session list."
  (clrhash ai-code-session--project-root-cache)
  (let ((ai-code-session--in-refresh t)
        (cache (make-hash-table :test #'equal)))
    (dolist (session (copy-sequence (hash-table-values ai-code-session--sessions)))
      (let ((buffer (ai-code-session-buffer session)))
        (if (not (buffer-live-p buffer))
            (ai-code-session-unregister (ai-code-session-id session))
          ;; Observation is not activity.  Keep the session's sort key.
          (setf (ai-code-session-metadata session)
                (ai-code-session--merge-plists
                 (ai-code-session-metadata session)
                 (ai-code-session--default-metadata session cache)))))))
  (unless ai-code-session--in-refresh
    (run-hook-with-args 'ai-code-session-changed-hook 'refreshed nil))
  (ai-code-session-list))

(defun ai-code-session-close (buffer)
  "Close registered session BUFFER, confirming a live process once.
Respect all other kill-buffer queries; a refusal leaves the session intact."
  (let* ((session (or (ai-code-session-get buffer)
                      (user-error "No live AI session")))
         (process (get-buffer-process buffer))
         (live (and process (process-live-p process)))
         (query (and live (process-query-on-exit-flag process))))
    (when (and live
               (not (y-or-n-p (format "Kill AI session %s? "
                                      (or (ai-code-session-label session)
                                          (ai-code-session-id session))))))
      (user-error "Session kill canceled"))
    (unwind-protect
        (progn
          ;; The explicit confirmation replaces only Emacs's process prompt.
          ;; Leave other buffer-local query functions in effect.
          (when (and query (process-live-p process))
            (set-process-query-on-exit-flag process nil))
          (when (buffer-live-p buffer)
            (unless (and (eq (ai-code-session-get buffer) session)
                         (eq (get-buffer-process buffer) process))
              (user-error "AI session changed while confirming close"))
            (unless (kill-buffer buffer)
              (user-error "Session kill canceled")))
          ;; kill-buffer sends subprocesses SIGHUP.  Explicit session
          ;; close also terminates a process that has not exited yet,
          ;; but never before the buffer's kill queries have succeeded.
          (when (and process (process-live-p process))
            (delete-process process))
          t)
      (when (and query (process-live-p process))
        (set-process-query-on-exit-flag process t)))))

;;; Prompts

(defconst ai-code-session--prompt-max-chars 2000
  "Most characters of a sent prompt kept in session metadata.")

(defun ai-code-session-note-prompt (buffer prompt)
  "Remember PROMPT as the latest prompt sent to the session in BUFFER."
  (when (stringp prompt)
    (ai-code-session-update-metadata
     buffer
     (list :last-prompt (substring prompt 0 (min (length prompt)
                                                  ai-code-session--prompt-max-chars))
           :last-prompt-at (float-time)))))

(defun ai-code-session--matches-workspace-p (session workspace branch)
  "Return non-nil if SESSION matches WORKSPACE and BRANCH.
Unknown branch metadata does not exclude a session in the same worktree.
Use only stored session data; this is also used during tab-line redisplay."
  (let ((session-branch (plist-get (ai-code-session-metadata session) :branch)))
    (and workspace
         (equal workspace (ai-code-session-repo-root session))
         (or (null branch)
             (null session-branch)
             (equal branch session-branch)))))

(defun ai-code-session--workspace-buffers (buffer)
  "Return live session buffers in BUFFER's branch/worktree, in creation order.
Use stored metadata only, so this is safe during tab-line redisplay."
  (when-let* ((session (ai-code-session-get buffer))
              (workspace (ai-code-session-repo-root session)))
    (let ((branch (plist-get (ai-code-session-metadata session) :branch)))
      (mapcar
       #'ai-code-session-buffer
       (sort
        (cl-remove-if-not
         (lambda (candidate)
           (and (buffer-live-p (ai-code-session-buffer candidate))
                (ai-code-session--matches-workspace-p candidate workspace branch)))
         (hash-table-values ai-code-session--sessions))
        (lambda (left right)
          (let ((a (ai-code-session-created-at left))
                (b (ai-code-session-created-at right)))
            (if (time-equal-p a b)
                (string-version-lessp (ai-code-session-id left)
                                      (ai-code-session-id right))
              (time-less-p a b)))))))))

(provide 'ai-code-session-registry)
;;; ai-code-session-registry.el ends here
