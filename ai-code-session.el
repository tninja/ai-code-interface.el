;;; ai-code-session.el --- AI session registry and dashboard -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; This library tracks active AI coding sessions and provides a small query/update
;; API plus a simple dashboard for returning to active work.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'tab-line)
(require 'face-remap)
(require 'hl-line)

(declare-function ai-code--session-project-root "ai-code-utils" (&optional project-only))
(declare-function ai-code--worktree-main-repo-root "ai-code-utils" (&optional dir))
(declare-function ai-code-backends-infra--source-task-file "ai-code-backends-infra" (source-buffer))
(declare-function ai-code-backends-infra--session-instance-name "ai-code-backends-infra" (buffer-name prefix))
(declare-function ai-code-backends-infra-rename-session-buffer
                  "ai-code-backends-infra" (buffer prefix working-dir label))
(declare-function ai-code-session-attention--session-marker "ai-code-session-attention" (session))
(defvar ai-code-session-attention-mode)
(defvar transient--original-buffer)
(defvar transient-current-prefix)
(defvar transient--window)
(defvar transient-post-exit-hook)
(defvar evil-local-mode)
(defvar evil-state)
(defvar ai-code-backends-infra--last-accessed-buffer)

(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function evil-exit-visual-state "evil-states" (&optional later buffer) t)
(declare-function magit-get-current-branch "magit-git" ())
(declare-function magit-git-lines "magit-git" (&rest args))
(declare-function magit-status-setup-buffer "magit-status" (directory))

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

(defcustom ai-code-session-tab-line-enabled t
  "Whether to show AI session tabs for the current branch/worktree.
Only groups of two or more registered live buffers get session tabs.
This does not affect the frame-level tab bar or ordinary editor tabs."
  :type 'boolean
  :group 'ai-code
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (fboundp 'ai-code-session-tab-line--sync)
           (ai-code-session-tab-line--sync))))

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
  "Return DIRECTORY as a canonical absolute directory path."
  (when (and (stringp directory)
             (not (string-empty-p directory)))
    (file-name-as-directory
     (file-truename (expand-file-name directory)))))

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
    (when (and (buffer-live-p old-buffer) (not (eq old-buffer buffer)))
      (with-current-buffer old-buffer
        (ai-code-session-tab-line--restore)))
    (when (or changed
              (not (eq old-buffer buffer))
              (plist-member metadata :branch))
      (ai-code-session-tab-line--sync))
    (when changed
      (ai-code-session-dashboard--refresh-visible))
    session))

(defun ai-code-session-unregister (id-or-buffer)
  "Remove the session identified by ID-OR-BUFFER from the registry."
  (when-let* ((session (ai-code-session-get id-or-buffer)))
    (remhash (ai-code-session-id session) ai-code-session--sessions)
    (when (buffer-live-p (ai-code-session-buffer session))
      (with-current-buffer (ai-code-session-buffer session)
        (ai-code-session-tab-line--restore)))
    (unless ai-code-session--in-refresh
      (ai-code-session-tab-line--sync))
    (ai-code-session-dashboard--refresh-visible)))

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
    (when (and (plist-member metadata :branch)
               (not ai-code-session--in-refresh))
      (ai-code-session-tab-line--sync))
    (when (plist-member metadata :label)
      (force-mode-line-update t))
    (when (cl-some (lambda (key) (plist-member metadata key))
                   '(:label :last-prompt :attention :working :status))
      (ai-code-session-dashboard--refresh-visible t))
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

(defun ai-code-session--default-metadata (session)
  "Return refreshed metadata plist for SESSION."
  (let* ((repo-root (ai-code-session-repo-root session))
         (metadata (ai-code-session-metadata session))
         (branch (ai-code-session--branch repo-root))
         (dirty-count (ai-code-session--dirty-count repo-root))
         (diff-stat (ai-code-session--diff-stat repo-root)))
    (list :branch (or branch (plist-get metadata :branch))
          :status (ai-code-session--status session)
          :dirty-count (or dirty-count (plist-get metadata :dirty-count) 0)
          :insertions (car diff-stat)
          :deletions (cdr diff-stat))))

(defun ai-code-session-refresh ()
  "Refresh session state and return the live session list."
  (clrhash ai-code-session--project-root-cache)
  (let ((ai-code-session--in-refresh t))
    (dolist (session (copy-sequence (hash-table-values ai-code-session--sessions)))
      (let ((buffer (ai-code-session-buffer session)))
        (if (not (buffer-live-p buffer))
            (ai-code-session-unregister (ai-code-session-id session))
          (ai-code-session-update-metadata
           (ai-code-session-id session)
           (ai-code-session--default-metadata session))))))
  (ai-code-session-tab-line--sync)
  (ai-code-session-list))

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

(defun ai-code-session--label-line-p (line)
  "Return non-nil when LINE is only a section label such as \"Scope:\"."
  (string-match-p "\\`[A-Z][A-Za-z ]*:\\'" line))

(defun ai-code-session--line-after (lines index)
  "Return the first non-empty line in LINES after INDEX, or nil."
  (seq-find (lambda (line) (not (string-empty-p line))) (nthcdr (1+ index) lines)))

(defun ai-code-session--prompt-goal (lines)
  "Return the first line of the Goal section in LINES, or nil."
  (when-let* ((index (seq-position lines "Goal:" (lambda (line _) (string-prefix-p "Goal:" line))))
              (rest (string-trim (substring (nth index lines) (length "Goal:")))))
    (if (string-empty-p rest)
        (ai-code-session--line-after lines index)
      rest)))

(defun ai-code-session--prompt-subject (lines)
  "Return the headline or comment a Scope section in LINES points at, or nil.
A subject follows a location line ending in a colon, such as
\"Org headline on line 2 (notes.org):\"."
  (when-let* ((index (seq-position lines "Scope:"))
              (location (ai-code-session--line-after lines index))
              ((string-suffix-p ":" location))
              ((not (ai-code-session--label-line-p location)))
              (subject (ai-code-session--line-after
                        lines (seq-position lines location))))
    (replace-regexp-in-string "\\`\\(?:\\*+\\|-\\)[ \t]+" "" subject)))

(defun ai-code-session--prompt-summary (prompt)
  "Return a one-line summary of PROMPT.
Structured prompts use their Goal line, preceded by the headline or
comment their Scope points at; other prompts use their first line."
  (let* ((lines (mapcar #'string-trim (split-string prompt "\n")))
         (main (or (ai-code-session--prompt-goal lines)
                   (seq-find (lambda (line)
                               (not (or (string-empty-p line)
                                        (ai-code-session--label-line-p line))))
                             lines)
                   ""))
         (subject (ai-code-session--prompt-subject lines)))
    (replace-regexp-in-string
     "[ \t]+" " " (string-join (delq nil (list subject main)) " — "))))

(defconst ai-code-session-dashboard-buffer-name "*AI Code Sessions*"
  "Buffer name used by the AI session dashboard.")

(defconst ai-code-session-dashboard-shortcuts-hint
  "Keys: Z cycle   RET/double-click visit   S-↑/↓ move+visit   r/g refresh   k kill   D magit"
  "Shortcut hint shown in the dashboard mode line.")

(defun ai-code-session-dashboard--repo-name (session)
  "Return a short repository name for SESSION."
  (when-let* ((repo-root (ai-code-session--project-root
                          (ai-code-session-repo-root session))))
    (file-name-nondirectory (directory-file-name repo-root))))

(defun ai-code-session-dashboard--task-name (session)
  "Return a display task file name for SESSION."
  (when-let* ((task-file (ai-code-session-task-file session)))
    (file-name-nondirectory task-file)))

(defun ai-code-session-dashboard--backend-label (backend)
  "Return a human-friendly label for BACKEND."
  (let ((text (cond
               ((symbolp backend) (symbol-name backend))
               ((stringp backend) backend)
               (t ""))))
    (capitalize (replace-regexp-in-string "[-_]+" " " text))))

(defconst ai-code-session-dashboard--attention-labels
  '((waiting . "needs input")
    (done . "done unseen"))
  "Status labels for sessions that need the user's attention.")

(defun ai-code-session-dashboard--status-label (metadata)
  "Return the Status column text for session METADATA.
It uses the same states as the tab-bar badge."
  (let ((status (plist-get metadata :status)))
    (cond
     ((equal status "stopped") "stopped")
     ((alist-get (plist-get metadata :attention)
                 ai-code-session-dashboard--attention-labels))
     ((plist-get metadata :working) "working")
     (status "idle")
     (t ""))))

(defun ai-code-session--format-age (seconds)
  "Return SECONDS as a short age such as \"45s\", \"3m\", \"2h\" or \"1d\"."
  (let ((seconds (max 0 (floor seconds))))
    (cond ((< seconds 60) (format "%ds" seconds))
          ((< seconds 3600) (format "%dm" (/ seconds 60)))
          ((< seconds 86400) (format "%dh" (/ seconds 3600)))
          (t (format "%dd" (/ seconds 86400))))))

(defun ai-code-session-dashboard--since (metadata &optional now)
  "Return how long the session in METADATA has been in its state, at NOW."
  (let ((time (cond ((equal (plist-get metadata :status) "stopped") nil)
                    ((plist-get metadata :attention)
                     (plist-get metadata :attention-since))
                    ((plist-get metadata :working)
                     (plist-get metadata :working-since))
                    (t (plist-get metadata :quiet-since)))))
    (if time
        (ai-code-session--format-age (- (or now (float-time)) time))
      "")))

(defun ai-code-session-dashboard--changes (metadata)
  "Return the uncommitted change size recorded in METADATA."
  (let ((files (or (plist-get metadata :dirty-count) 0))
        (insertions (or (plist-get metadata :insertions) 0))
        (deletions (or (plist-get metadata :deletions) 0)))
    (cond
     ((zerop files) "clean")
     ((and (zerop insertions) (zerop deletions))
      (format "%d file%s" files (if (= files 1) "" "s")))
     (t (format "%d file%s +%d −%d" files (if (= files 1) "" "s")
                insertions deletions)))))

(defconst ai-code-session-dashboard--prompt-width 60
  "Width of the last prompt summary in the dashboard.")

(defconst ai-code-session-dashboard--prompt-preview-lines 20
  "Most prompt lines shown in the dashboard tooltip.")

(defun ai-code-session-dashboard--prompt-preview (prompt)
  "Return the start of PROMPT for a tooltip, one short line per line."
  (let* ((lines (split-string (string-trim prompt) "\n"))
         (shown (seq-take lines ai-code-session-dashboard--prompt-preview-lines)))
    (concat (mapconcat (lambda (line) (truncate-string-to-width line 120 nil nil "…"))
                       shown "\n")
            (if (> (length lines) (length shown)) "\n…" ""))))

(defun ai-code-session-dashboard--prompt-cell (prompt)
  "Return the dashboard cell for the last PROMPT, with the prompt as tooltip."
  (if (or (not (stringp prompt)) (string-blank-p prompt))
      ""
    (propertize (truncate-string-to-width
                 (ai-code-session--prompt-summary prompt)
                 ai-code-session-dashboard--prompt-width nil nil "…")
                'help-echo (ai-code-session-dashboard--prompt-preview prompt))))

(defconst ai-code-session-dashboard--columns
  [("Session" 10 t)
   ("Repo" 18 t)
   ("Task file" 24 t)
   ("Backend" 14 t)
   ("Label" 24 t)
   ("Branch" 20 t)
   ("Status" 12 t)
   ("Since" 6 t)
   ("Changes" 18 t)
   ("Last prompt" 60 nil)]
  "Full dashboard columns; the project scope selects from these columns.")

(defvar-local ai-code-session-dashboard--scope 'global)
(defvar-local ai-code-session-dashboard--context-data nil
  "Plist with `:project' for filtering and `:workspace' for window selection.")

(defun ai-code-session-dashboard--column-indices (scope)
  "Return the ordered column indices for SCOPE."
  (pcase scope
    ('project '(0 3 4 5 2 6 7))
    (_ (number-sequence 0 (1- (length ai-code-session-dashboard--columns))))))

(defun ai-code-session-dashboard--select-columns (row scope)
  "Select columns from ROW according to SCOPE."
  (vconcat (mapcar (lambda (index) (aref row index))
                   (ai-code-session-dashboard--column-indices scope))))

(defun ai-code-session-dashboard--entry (session)
  "Return the `tabulated-list-mode' entry for SESSION."
  (let* ((metadata (ai-code-session-metadata session))
         (branch (or (plist-get metadata :branch) ""))
         (status (ai-code-session-dashboard--status-label metadata)))
    (list (ai-code-session-id session)
          (vector
           (ai-code-session-id session)
           (or (ai-code-session-dashboard--repo-name session) "")
           (or (ai-code-session-dashboard--task-name session) "")
           (ai-code-session-dashboard--backend-label
            (ai-code-session-backend session))
           (or (ai-code-session-label session) "")
           branch
           status
           (ai-code-session-dashboard--since metadata)
           (ai-code-session-dashboard--changes metadata)
           (ai-code-session-dashboard--prompt-cell
            (plist-get metadata :last-prompt))))))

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

(defun ai-code-session-dashboard--matches-p (session scope context)
  "Return whether SESSION belongs to SCOPE for CONTEXT."
  (pcase scope
    ('project
     (when-let* ((project (plist-get context :project)))
       (equal project
              (ai-code-session--project-root (ai-code-session-repo-root session)))))
    (_ t)))

(defun ai-code-session-dashboard--entries (&optional lightweight)
  "Return dashboard entries for the current scope.
When LIGHTWEIGHT is non-nil, reuse cached Git metadata instead of running Git."
  (let ((scope ai-code-session-dashboard--scope)
        (context ai-code-session-dashboard--context-data)
        (sessions (if lightweight
                      (ai-code-session-list)
                    (ai-code-session-refresh))))
    (cl-loop for session in sessions
             when (and (buffer-live-p (ai-code-session-buffer session))
                       (ai-code-session-dashboard--matches-p
                        session scope context))
             collect (let ((entry (ai-code-session-dashboard--entry session)))
                       (list (car entry)
                             (ai-code-session-dashboard--select-columns
                              (cadr entry) scope))))))

(defun ai-code-session-dashboard--session-at-point ()
  "Return the dashboard session at point."
  (ai-code-session-get (tabulated-list-get-id)))

(defun ai-code-session-dashboard--highlight-range ()
  "Return the current session row range, or an empty range off entries."
  (if (tabulated-list-get-id)
      (cons (line-beginning-position) (line-beginning-position 2))
    (cons (point) (point))))

(defun ai-code-session-dashboard--sync-columns (&optional force)
  "Sync `tabulated-list-format' for `ai-code-session-dashboard--scope'.
When FORCE is nil, preserve custom column widths if column names match."
  (let ((expected (ai-code-session-dashboard--select-columns
                   ai-code-session-dashboard--columns
                   ai-code-session-dashboard--scope)))
    (when (or force
              (not (equal (mapcar #'car (append tabulated-list-format nil))
                          (mapcar #'car (append expected nil)))))
      (setq tabulated-list-format expected)
      (unless (assoc (car tabulated-list-sort-key)
                     (append tabulated-list-format nil))
        (setq tabulated-list-sort-key nil))
      (setq-local header-line-format nil)
      (tabulated-list-init-header))))

(defun ai-code-session-dashboard-refresh (&optional lightweight)
  "Refresh the AI session dashboard.
When LIGHTWEIGHT is non-nil, redraw from in-memory session state without
spawning Git subprocesses."
  (interactive)
  (let ((ai-code-session--in-refresh t))
    (ai-code-session-dashboard--sync-columns)
    (setq tabulated-list-entries
          (ai-code-session-dashboard--entries lightweight))
    (tabulated-list-print t)
    (when (and (not (tabulated-list-get-id))
               (save-excursion (forward-line 1) (tabulated-list-get-id)))
      (forward-line 1))
    (when hl-line-mode
      (hl-line-highlight)))
  (unless lightweight
    (ai-code-session-tab-line--sync)))

(declare-function ai-code-backends-infra--display-buffer-in-side-window
                  "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra--sync-terminal-dimensions
                  "ai-code-backends-infra" (buffer window))
(defvar ai-code-backends-infra--last-accessed-buffer)

(defun ai-code-session-dashboard--visit-window (dashboard)
  "Return the existing AI session window to reuse for DASHBOARD.
Prefer its remembered agent window, then a visible session in scope."
  (let ((anchor (and (window-live-p dashboard)
                     (window-parameter dashboard
                                       'ai-code-session-dashboard-anchor))))
    (if (and (window-live-p anchor)
             (eq (window-frame anchor) (selected-frame))
             (ai-code-session-get (window-buffer anchor)))
        anchor
      (ai-code-session-dashboard--session-window
       nil ai-code-session-dashboard--context-data))))

(defun ai-code-session-dashboard--replace-session-window (window buffer)
  "Display BUFFER in existing session WINDOW without changing its geometry."
  (let ((dedicated (window-dedicated-p window)))
    (unwind-protect
        (progn
          (set-window-dedicated-p window nil)
          (set-window-buffer window buffer))
      (set-window-dedicated-p window dedicated)))
  (when (and (fboundp 'ai-code-backends-infra--sync-terminal-dimensions)
             (when-let* ((process (get-buffer-process buffer)))
               (process-live-p process)))
    (ai-code-backends-infra--sync-terminal-dimensions buffer window))
  window)

(defun ai-code-session-dashboard--visit-existing-tab (buffer)
  "Select an existing tab displaying BUFFER and return its window, or nil.
Prefer the selected frame over other visible frames.  Never create a tab."
  (when (bound-and-true-p tab-bar-mode)
    (when-let* ((tab (or (tab-bar-get-buffer-tab buffer (selected-frame))
                         (tab-bar-get-buffer-tab buffer 'visible))))
      (let ((frame (alist-get 'frame tab))
            (index (alist-get 'index tab)))
        (when (and frame (not (eq frame (selected-frame))))
          (select-frame-set-input-focus frame))
        (when index
          (tab-bar-select-tab (1+ index)))
        (get-buffer-window buffer frame)))))

(defun ai-code-session-dashboard--open-session-window (buffer)
  "Display BUFFER in a side window without creating a `tab-bar' tab."
  (if (fboundp 'ai-code-backends-infra--display-buffer-in-side-window)
      (ai-code-backends-infra--display-buffer-in-side-window buffer)
    (display-buffer buffer '((display-buffer-in-side-window)
                             (side . right)
                             (slot . 0)))))

(defun ai-code-session-dashboard--task-editor-window ()
  "Find a non-dedicated editor window without disturbing agent panels."
  (let ((editors
         (cl-loop for window in (window-list nil 'nomini)
                  for buffer = (window-buffer window)
                  when (and (not (window-dedicated-p window))
                            (not (window-parameter window 'window-side))
                            (not (ai-code-session-get buffer))
                            (not (with-current-buffer buffer
                                   (derived-mode-p 'ai-code-session-dashboard-mode))))
                  collect window)))
    (or (and (fboundp 'ai-code-backends-infra--source-task-file)
             (cl-find-if (lambda (w)
                           (ai-code-backends-infra--source-task-file (window-buffer w)))
                         editors))
        (car editors))))

(defun ai-code-session-dashboard--show-task (task)
  "Display associated TASK in an existing editor window, if possible.
Do not split windows or create a missing task file."
  (when task
    (let ((buffer (find-buffer-visiting task)))
      (unless (and buffer (get-buffer-window buffer))
        (if-let* ((editor (ai-code-session-dashboard--task-editor-window)))
            (if (or buffer (and (file-regular-p task) (file-readable-p task)))
                (set-window-buffer editor (or buffer (find-file-noselect task)))
              (message "Associated task file is unavailable: %s" task))
          (message "No existing editor window for associated task: %s" task))))))

(defconst ai-code-session-dashboard--display-action
  '((display-buffer-reuse-window ai-code-session-dashboard--display-buffer)
    (window-height . fit-window-to-buffer)
    (preserve-size . (nil . t)))
  "Show the dashboard in a full-width non-side bottom window.")

(defun ai-code-session-visit (session &optional dashboard)
  "Visit SESSION and its task, reusing the layout anchored by DASHBOARD.
Return the selected session window."
  (let ((buffer (ai-code-session-buffer session))
        window)
    (unless (buffer-live-p buffer)
      (user-error "No live AI session on this line"))
    (setq window
          (or (get-buffer-window buffer)
              (ai-code-session-dashboard--visit-existing-tab buffer)
              (when-let* ((anchor (ai-code-session-dashboard--visit-window
                                   dashboard)))
                (ai-code-session-dashboard--replace-session-window
                 anchor buffer))
              (ai-code-session-dashboard--open-session-window buffer)))
    (unless (window-live-p window)
      (user-error "Cannot display AI session window"))
    (when (boundp 'ai-code-backends-infra--last-accessed-buffer)
      (setq ai-code-backends-infra--last-accessed-buffer buffer))
    (select-window window)
    (ai-code-session-dashboard--show-task (ai-code-session-task-file session))
    window))

(defun ai-code-session-dashboard-visit (&optional keep-panel)
  "Visit the selected session and its associated task, preserving layout.
Prefer a visible session in the current tab, then an existing session tab,
then the current AI session window, and finally open a session side window
without creating a full-screen tab.  When KEEP-PANEL is non-nil, keep
focus in the session dashboard window."
  (interactive)
  (let* ((session (or (ai-code-session-dashboard--session-at-point)
                      (user-error "No live AI session on this line")))
         (session-id (ai-code-session-id session))
         (dashboard-buffer (current-buffer))
         (dashboard-pt (point))
         (dashboard (get-buffer-window dashboard-buffer))
         (dashboard-hscroll (and dashboard (window-hscroll dashboard)))
         window)
    (when hl-line-mode
      (hl-line-highlight))
    (setq window (ai-code-session-visit session dashboard))
    (let ((panel (or (get-buffer-window dashboard-buffer)
                     (get-buffer-window ai-code-session-dashboard-buffer-name)
                     (and keep-panel
                          dashboard
                          (buffer-live-p dashboard-buffer)
                          (with-current-buffer dashboard-buffer
                            (derived-mode-p 'ai-code-session-dashboard-mode))
                          (ignore-errors
                            (display-buffer
                             dashboard-buffer
                             ai-code-session-dashboard--display-action))))))
      (when (window-live-p panel)
        (set-window-parameter panel 'ai-code-session-dashboard-anchor window)
        (when keep-panel
          (select-window panel)
          (if (and (<= dashboard-pt (point-max))
                   (equal (tabulated-list-get-id dashboard-pt) session-id))
              (goto-char dashboard-pt)
            (goto-char (point-min))
            (while (and (not (eobp))
                        (not (equal (tabulated-list-get-id) session-id)))
              (forward-line 1)))
          (when dashboard-hscroll
            (set-window-hscroll panel dashboard-hscroll))
          (when hl-line-mode
            (hl-line-highlight)))))))

(defun ai-code-session-dashboard--move-and-visit (direction)
  "Move by DIRECTION lines and visit an adjacent session, keeping panel focus.
Keep point unchanged at the list boundaries."
  (let ((origin (point)))
    (if (and (zerop (forward-line direction)) (tabulated-list-get-id))
        (ai-code-session-dashboard-visit t)
      (goto-char origin))))

(defun ai-code-session-dashboard-visit-previous ()
  "Move to and visit the previous session while keeping dashboard focus."
  (interactive)
  (ai-code-session-dashboard--move-and-visit -1))

(defun ai-code-session-dashboard-visit-next ()
  "Move to and visit the next session while keeping dashboard focus."
  (interactive)
  (ai-code-session-dashboard--move-and-visit 1))

(defun ai-code-session-dashboard-mouse-visit (event)
  "Visit the session at mouse EVENT, preserving header sort on double-click."
  (interactive "e")
  (mouse-set-point event)
  (deactivate-mark)
  (when (and (bound-and-true-p evil-local-mode)
             (eq (bound-and-true-p evil-state) 'visual)
             (fboundp 'evil-exit-visual-state))
    (evil-exit-visual-state))
  (when (derived-mode-p 'ai-code-session-dashboard-mode)
    (cond
     ((tabulated-list-get-id)
      (ai-code-session-dashboard-visit))
     ((eq (get-text-property (point) 'keymap) tabulated-list-sort-button-map)
      (tabulated-list-col-sort event)))))

(defun ai-code-session-dashboard-kill-session ()
  "Kill the session on the current line, after confirmation when needed."
  (interactive)
  (let* ((session (or (ai-code-session-dashboard--session-at-point)
                      (user-error "No AI session on this line")))
         (buffer (ai-code-session-buffer session))
         (process (and (buffer-live-p buffer) (get-buffer-process buffer))))
    (when (and process
               (process-live-p process)
               (not (y-or-n-p (format "Kill AI session %s? "
                                      (ai-code-session-id session)))))
      (user-error "Session kill canceled"))
    (when (and process (process-live-p process))
      (delete-process process))
    (let ((ai-code-session--in-refresh t))
      (ai-code-session-unregister (ai-code-session-id session))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (ai-code-session-dashboard-refresh)))

(defun ai-code-session-dashboard-open-diff ()
  "Open Magit status for the repository on the current line."
  (interactive)
  (if-let* ((session (ai-code-session-dashboard--session-at-point))
            (repo-root (ai-code-session-repo-root session)))
      (magit-status-setup-buffer repo-root)
    (user-error "No repository is associated with this session")))

(defvar ai-code-session-dashboard-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "Z") #'ai-code-cycle-session-dashboard)
    (define-key map (kbd "q") #'ai-code-session-dashboard-quit)
    (define-key map (kbd "RET") #'ai-code-session-dashboard-visit)
    (define-key map (kbd "<S-up>") #'ai-code-session-dashboard-visit-previous)
    (define-key map (kbd "<S-down>") #'ai-code-session-dashboard-visit-next)
    (define-key map (kbd "<double-mouse-1>") #'ai-code-session-dashboard-mouse-visit)
    (define-key map (kbd "r") #'ai-code-session-dashboard-refresh)
    (define-key map (kbd "g") #'ai-code-session-dashboard-refresh)
    (define-key map (kbd "k") #'ai-code-session-dashboard-kill-session)
    (define-key map (kbd "D") #'ai-code-session-dashboard-open-diff)
    map)
  "Keymap used by `ai-code-session-dashboard-mode'.")

;; Evil is optional.  Give dashboard commands precedence over Normal-state
;; bindings without changing the state of other buffers.
(with-eval-after-load 'evil
  (dolist (key '("Z" "q" "RET" "r" "g" "k" "D" "<S-up>" "<S-down>" "<double-mouse-1>"))
    (let ((binding (kbd key)))
      (evil-define-key* 'normal ai-code-session-dashboard-mode-map
                        binding
                        (lookup-key ai-code-session-dashboard-mode-map binding)))))

(defun ai-code-session-dashboard--format-line (cells &optional header)
  "Format CELLS on one shared column grid for headers and data.
HEADER indicates sortable column labels.  Use actual width after
truncation, not the original width or the requested truncation width.
Keep literal spaces for scrolling, with identical display alignment
anchors for both header and rows to compensate for font glyph widths."
  (let ((offset (max 0 tabulated-list-padding))
        (parts (list (make-string (max 0 tabulated-list-padding) ?\s))))
    (dotimes (i (length tabulated-list-format))
      (let* ((column (aref tabulated-list-format i))
             (name (car column))
             (width (cadr column))
             (raw (aref cells i))
             (tooltip (and (not header) (> (length raw) 0)
                           (get-text-property 0 'help-echo raw)))
             (text (replace-regexp-in-string
                    "[[:cntrl:]]" " " (substring-no-properties raw)))
             (sort-mark (and header (equal name (car tabulated-list-sort-key))
                             (if (cdr tabulated-list-sort-key) " v" " ^")))
             (label (truncate-string-to-width
                     (concat text sort-mark) width nil nil "..."))
             (pad (+ (max 0 (- width (string-width label)))
                     (or (plist-get (nthcdr 3 column) :pad-right) 1))))
        (add-text-properties
         0 (length label)
         (append (list 'tabulated-list-column-name name)
                 (cond
                  ((and header (nth 2 column))
                   (list 'help-echo "Click to sort by column"
                         'mouse-face 'header-line-highlight
                         'keymap tabulated-list-sort-button-map))
                  ((not header)
                   (list 'help-echo (or tooltip (concat name ": " raw))))))
         label)
        (push label parts)
        (unless (= i (1- (length tabulated-list-format)))
          (cl-incf offset (+ width (or (plist-get (nthcdr 3 column) :pad-right) 1)))
          (push (propertize (make-string pad ?\s)
                            'tabulated-list-column-name name
                            'display (list 'space :align-to (cons offset 'width)))
                parts))))
    (apply #'concat (nreverse parts))))

(defun ai-code-session-dashboard--print-fake-header (original &rest args)
  "Render dashboard column names with the same formatter as rows.
Let ORIGINAL, called with ARGS, insert the header and retain the normal
Tabulated List overlay and sorting behavior.  Leave all other modes
unchanged."
  (if (derived-mode-p 'ai-code-session-dashboard-mode)
      (let ((tabulated-list--header-string
             (ai-code-session-dashboard--format-line
              (vconcat (mapcar #'car tabulated-list-format)) t)))
        (apply original args))
    (apply original args)))

(advice-add 'tabulated-list-print-fake-header :around
            #'ai-code-session-dashboard--print-fake-header)

(defun ai-code-session-dashboard--print-entry (id columns)
  "Print ID and COLUMNS using the same column grid as the header."
  (let ((start (point))
        (inhibit-read-only t))
    (insert (ai-code-session-dashboard--format-line columns) "\n")
    (add-text-properties start (point)
                         (list 'tabulated-list-id id
                               'tabulated-list-entry columns))))

(define-derived-mode ai-code-session-dashboard-mode tabulated-list-mode "AI Sessions"
  "Major mode for the AI session dashboard."
  (setq tabulated-list-format ai-code-session-dashboard--columns)
  (setq tabulated-list-padding 2)
  ;; Use the built-in in-buffer header so it scrolls horizontally with rows.
  (setq-local tabulated-list-use-header-line nil)
  (setq-local truncate-lines t)
  (setq-local header-line-format nil)
  (setq-local tabulated-list-printer #'ai-code-session-dashboard--print-entry)
  ;; Headers and rows share a monospaced grid even under variable-pitch themes.
  (setq-local display-line-numbers nil)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (face-remap-add-relative 'default 'fixed-pitch)
  (face-remap-add-relative 'tabulated-list-fake-header
                           '(:weight normal :slant normal) 'fixed-pitch)
  ;; Keep shortcut hints visible at the bottom of the dashboard window.
  (setq-local mode-line-format
              (list " " (propertize ai-code-session-dashboard-shortcuts-hint
                                    'face 'mode-line)))
  (setq-local hl-line-range-function #'ai-code-session-dashboard--highlight-range)
  (setq-local hl-line-sticky-flag t)
  (hl-line-mode 1)
  (add-hook 'tabulated-list-revert-hook #'ai-code-session-dashboard-refresh nil t)
  (tabulated-list-init-header))

(defun ai-code-session-dashboard--transient-bottom-window ()
  "Return the active Transient window if it occupies a bottom slot here."
  (when (and (boundp 'transient--window)
             (window-live-p transient--window)
             (eq (window-frame transient--window) (selected-frame))
             (eq (window-parameter transient--window 'window-side) 'bottom))
    transient--window))

(defun ai-code-session-dashboard--split-target (&optional bottom-side)
  "Return the window to split below for the dashboard.
When BOTTOM-SIDE is a bottom side window, return the window directly
above the bottom side-window container so the dashboard stacks above
BOTTOM-SIDE instead of sharing a horizontal bottom row with it."
  (if (window-live-p bottom-side)
      (let ((bottom-root bottom-side))
        (while (and (window-parent bottom-root)
                    (window-combined-p bottom-root t))
          (setq bottom-root (window-parent bottom-root)))
        (or (window-prev-sibling bottom-root)
            (frame-root-window)))
    (frame-root-window)))

(defun ai-code-session-dashboard--fit-panel (panel)
  "Fit PANEL height to its contents and preserve it across Transient display."
  (when (window-live-p panel)
    (ignore-errors
      (fit-window-to-buffer panel 8 3)
      (window-preserve-size panel nil t))))

(defun ai-code-session-dashboard--split-bottom (buffer &optional bottom-side)
  "Split below the frame root or above BOTTOM-SIDE to show BUFFER."
  (let* ((target (ai-code-session-dashboard--split-target bottom-side))
         (available (window-total-height target))
         (desired (min 5 (max window-min-height (/ available 3))))
         (size (or (and (>= (- available desired) window-min-height)
                        (- desired))
                   (user-error "Cannot open dashboard in the current bottom layout")))
         ;; Bind `ignore-window-parameters' so Emacs 30+ splits `frame-root-window'
         ;; full-width rather than redirecting to `window-main-window' (Bug#73627).
         (panel (condition-case nil
                    (let ((ignore-window-parameters t))
                      (split-window target size 'below))
                  (error
                   (user-error "Cannot open dashboard in the current bottom layout")))))
    (set-window-buffer panel buffer)
    (set-window-dedicated-p panel t)
    (set-window-parameter panel 'ai-code-session-dashboard-panel t)
    (ai-code-session-dashboard--fit-panel panel)
    panel))

(defun ai-code-session-dashboard--display-buffer (buffer _alist)
  "Display BUFFER in a full-width non-side bottom window.
Stack above an active bottom Transient menu or bottom AI session side
window so both stay full-width, and never overwrite an unrelated bottom
side window."
  (let* ((menu (ai-code-session-dashboard--transient-bottom-window))
         (bottom (cl-remove-if-not
                  (lambda (w) (eq (window-parameter w 'window-side) 'bottom))
                  (window-list nil 'nomini))))
    (when (cl-some (lambda (w)
                     (not (or (eq w menu)
                              (ai-code-session-get (window-buffer w)))))
                   bottom)
      (user-error "Close the existing bottom side window before opening the dashboard"))
    (ai-code-session-dashboard--split-bottom buffer (car bottom))))

(defun ai-code-session-dashboard--after-transient ()
  "Restore compact dashboard height after the Transient menu closes."
  (when-let* ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
    (when (window-parameter panel 'ai-code-session-dashboard-panel)
      (ai-code-session-dashboard--fit-panel panel))))

(with-eval-after-load 'transient
  (add-hook 'transient-post-exit-hook
            #'ai-code-session-dashboard--after-transient))

(defun ai-code-session-dashboard--context (buffer)
  "Return scope context plist for BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((session (ai-code-session-get buffer))
             (workspace
              (or (and session (ai-code-session-repo-root session))
                  (and (fboundp 'ai-code--session-project-root)
                       (ai-code-session--normalize-directory
                        (ai-code--session-project-root t)))))
             (project (and workspace (ai-code-session--project-root workspace))))
        (list :project project :workspace workspace)))))

(defun ai-code-session-dashboard--available-scopes (context)
  "Return available visible scopes for CONTEXT in cycle order."
  (if (plist-get context :project) '(project global) '(global)))

(defun ai-code-session-dashboard--next-scope (scope context &optional visible-only)
  "Return the scope after SCOPE for CONTEXT.
Cycle order: `project', `global', then `hidden'.
When VISIBLE-ONLY is non-nil, wrap `global' to the first available scope."
  (let* ((scopes (ai-code-session-dashboard--available-scopes context))
         (tail (cdr (memq scope scopes))))
    (cond
     (tail (car tail))
     ((eq scope 'global) (if visible-only (car scopes) 'hidden))
     (t (car scopes)))))

(defun ai-code-session-dashboard--refresh-visible (&optional lightweight)
  "Refresh any visible session dashboard windows.
When LIGHTWEIGHT is non-nil, skip Git queries and keep window height fixed."
  (when-let* (((not ai-code-session--in-refresh))
              (buffer (get-buffer ai-code-session-dashboard-buffer-name))
              (windows (get-buffer-window-list buffer nil t)))
    (when (with-current-buffer buffer
            (derived-mode-p 'ai-code-session-dashboard-mode))
      (let ((hscrolls (mapcar (lambda (w) (cons w (window-hscroll w))) windows)))
        (with-selected-window (car windows)
          (ai-code-session-dashboard-refresh lightweight))
        (dolist (pair hscrolls)
          (when (window-live-p (car pair))
            (set-window-hscroll (car pair) (cdr pair))))
        (unless lightweight
          (dolist (window windows)
            (when (window-parameter window 'ai-code-session-dashboard-panel)
              (ai-code-session-dashboard--fit-panel window))))))))

(defun ai-code-session-dashboard--scope-label (scope context)
  "Return the mode-line scope label for SCOPE and CONTEXT."
  (if (eq scope 'project)
      (concat "Project: " (abbreviate-file-name (plist-get context :project)))
    "All projects"))

(defun ai-code-session-dashboard--set-scope (scope context)
  "Render the dashboard for SCOPE and CONTEXT."
  (setq ai-code-session-dashboard--scope scope
        ai-code-session-dashboard--context-data context)
  (ai-code-session-dashboard--sync-columns t)
  (setq-local mode-line-buffer-identification
              (list (format " Sessions [%s] "
                            (ai-code-session-dashboard--scope-label scope context))))
  (setq-local mode-line-format
              (list mode-line-buffer-identification
                    ai-code-session-dashboard-shortcuts-hint))
  (ai-code-session-dashboard-refresh))

(defun ai-code-session-dashboard-description ()
  "Return a Transient description reflecting the visible dashboard scope."
  (let* ((buffer (get-buffer ai-code-session-dashboard-buffer-name))
         (window (and buffer (get-buffer-window buffer))))
    (format "Session dashboard [%s]"
            (if window
                (pcase (buffer-local-value
                        'ai-code-session-dashboard--scope buffer)
                  ('global "All")
                  (scope (capitalize (symbol-name scope))))
              "Hidden"))))

(defun ai-code-session-dashboard--session-window (source context)
  "Find a visible AI session window on this frame for SOURCE and CONTEXT.
Prefer SOURCE itself, then the same worktree, then the same repo."
  (let ((workspace (plist-get context :workspace))
        (project (plist-get context :project))
        (windows (cl-remove-if-not
                  (lambda (window)
                    (ai-code-session-get (window-buffer window)))
                  (window-list nil 'nomini))))
    (or (cl-find-if (lambda (window)
                      (eq source (window-buffer window)))
                    windows)
        (and workspace
             (cl-find-if (lambda (window)
                           (equal workspace
                                  (ai-code-session-repo-root
                                   (ai-code-session-get (window-buffer window)))))
                         windows))
        (and project
             (cl-find-if (lambda (window)
                           (equal project
                                  (ai-code-session--project-root
                                   (ai-code-session-repo-root
                                    (ai-code-session-get (window-buffer window))))))
                         windows))
        (car windows))))

(defun ai-code-session-dashboard-quit ()
  "Close the selected dashboard window."
  (interactive)
  (ai-code-session-dashboard--hide (selected-window)))

(defun ai-code-session-dashboard--hide (window)
  "Hide dashboard WINDOW without closing its AI session."
  (if (window-parameter window 'ai-code-session-dashboard-panel)
      (delete-window window)
    (quit-window nil window)))

;;;###autoload
(defun ai-code-session-dashboard ()
  "Toggle the AI session dashboard at the bottom of the frame."
  (interactive)
  (let ((buffer (get-buffer-create ai-code-session-dashboard-buffer-name)))
    (if-let* ((window (get-buffer-window buffer)))
        (ai-code-session-dashboard--hide window)
      (let* ((source (current-buffer))
             (context (ai-code-session-dashboard--context source))
             (anchor (ai-code-session-dashboard--session-window source context)))
        (with-current-buffer buffer
          (ai-code-session-dashboard-mode)
          (ai-code-session-dashboard--set-scope 'global context))
        (pop-to-buffer buffer ai-code-session-dashboard--display-action)
        (when-let* ((panel (get-buffer-window buffer)))
          (when anchor
            (set-window-parameter panel 'ai-code-session-dashboard-anchor anchor)))))))

;;;###autoload
(defun ai-code-cycle-session-dashboard ()
  "Cycle the bottom session dashboard: project, all, hidden.
Skip unavailable scopes.  Inside the dashboard, cycle only visible scopes;
use q to close it.  Keep focus in the original window, including when
invoked as a non-exiting Transient suffix."
  (interactive)
  (let* ((buffer (get-buffer-create ai-code-session-dashboard-buffer-name))
         (window (get-buffer-window buffer))
         (in-dashboard (eq (current-buffer) buffer))
         (source (cond
                  (in-dashboard buffer)
                  ((and (bound-and-true-p transient-current-prefix)
                        (boundp 'transient--original-buffer)
                        (buffer-live-p transient--original-buffer))
                   transient--original-buffer)
                  (t (current-buffer))))
         (saved (buffer-local-value 'ai-code-session-dashboard--context-data buffer))
         (old-scope (and window
                         (buffer-local-value 'ai-code-session-dashboard--scope buffer)))
         (context (if in-dashboard
                      (or (and (plist-get saved :project) saved)
                          (when-let* ((anchor (ai-code-session-dashboard--visit-window window)))
                            (ai-code-session-dashboard--context (window-buffer anchor))))
                    (ai-code-session-dashboard--context source)))
         (same-context
          (or in-dashboard
              (equal (plist-get context :project) (plist-get saved :project))))
         (next (ai-code-session-dashboard--next-scope
                (if (and window same-context) old-scope 'hidden)
                context in-dashboard)))
    (if (eq next 'hidden)
        (ai-code-session-dashboard--hide window)
      (let ((active (unless in-dashboard
                      (ai-code-session-dashboard--session-window source context))))
        (cl-flet ((apply-scope ()
                    (unless (derived-mode-p 'ai-code-session-dashboard-mode)
                      (ai-code-session-dashboard-mode))
                    (ai-code-session-dashboard--set-scope next context)))
          (if (window-live-p window)
              (with-selected-window window (apply-scope))
            (with-current-buffer buffer (apply-scope))))
        (save-selected-window
          (let ((panel (or window
                           (display-buffer buffer
                                           ai-code-session-dashboard--display-action))))
            (when active
              (set-window-parameter panel 'ai-code-session-dashboard-anchor active))
            (set-window-hscroll panel 0)
            (ai-code-session-dashboard--fit-panel panel)))))))

;;; Branch/worktree session tabs

(defvar-local ai-code-session-tab-line--saved-state nil
  "Tab-line settings saved before AI Code took ownership of this buffer.")

(defun ai-code-session-tab-line--buffers ()
  "Return live buffers in the current session's branch/worktree.
Return them in creation order, independent of prompt activity.
Do not query Git or refresh the dashboard during redisplay."
  (when-let* ((session (ai-code-session-get (current-buffer)))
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

(defun ai-code-session-tab-line--name (buffer &optional _buffers)
  "Return the optional state badge and short session label for BUFFER."
  (if-let* ((session (ai-code-session-get buffer)))
      (let ((backend (ai-code-session-dashboard--backend-label
                      (ai-code-session-backend session)))
            (label (ai-code-session-label session)))
        (concat (when (and (bound-and-true-p ai-code-session-attention-mode)
                           (fboundp 'ai-code-session-attention--session-marker))
                  (concat (ai-code-session-attention--session-marker session) " "))
                backend
                (when label (concat ": " label))))
    (buffer-name buffer)))

(defun ai-code-session-tab-line--format (tab tabs)
  "Format TAB among TABS and restore its badge face over the native face."
  (let ((name (tab-line-tab-name-format-default tab tabs)))
    (when-let* ((face (get-text-property 0 'ai-code-badge-face name)))
      (add-face-text-property 0 1 face nil name))
    name))

(defun ai-code-session-tab-line--cache-key (tabs)
  "Return native cache key for TABS, including their current labels."
  (append (tab-line-cache-key-default tabs)
          (list (mapcar #'ai-code-session-tab-line--name tabs))))

(defun ai-code-session-tab-line--restore ()
  "Restore the current buffer's previous tab-line settings, if owned."
  (when ai-code-session-tab-line--saved-state
    (dolist (entry ai-code-session-tab-line--saved-state)
      (if (nth 1 entry)
          (set (make-local-variable (car entry)) (nth 2 entry))
        (kill-local-variable (car entry))))
    (setq ai-code-session-tab-line--saved-state nil)
    (force-mode-line-update)))

(defun ai-code-session-tab-line--enable ()
  "Set up native session tabs in the current buffer."
  (unless ai-code-session-tab-line--saved-state
    (setq ai-code-session-tab-line--saved-state
          (mapcar (lambda (symbol)
                    (list symbol (local-variable-p symbol) (symbol-value symbol)))
                  '(tab-line-mode tab-line-format tab-line-tabs-function
                    tab-line-tab-name-function tab-line-tab-name-format-function
                    tab-line-cache-key-function tab-line-new-button-show
                    tab-line-close-button-show tab-line-close-tab-function)))
    (setq-local tab-line-format nil)
    (tab-line-mode 1)
    (setq-local tab-line-tabs-function #'ai-code-session-tab-line--buffers
                tab-line-tab-name-function #'ai-code-session-tab-line--name
                tab-line-tab-name-format-function #'ai-code-session-tab-line--format
                tab-line-cache-key-function #'ai-code-session-tab-line--cache-key
                tab-line-new-button-show nil
                tab-line-close-button-show nil
                tab-line-close-tab-function #'ignore)))

(defun ai-code-session-tab-line--sync ()
  "Synchronize session tabs with the registry and branch metadata.
Preserve ordinary tab-line settings when the feature is not needed."
  (unless ai-code-session--in-refresh
    (dolist (session (hash-table-values ai-code-session--sessions))
      (when (buffer-live-p (ai-code-session-buffer session))
        (with-current-buffer (ai-code-session-buffer session)
          (if (and ai-code-session-tab-line-enabled
                   (cdr (ai-code-session-tab-line--buffers)))
              (ai-code-session-tab-line--enable)
            (ai-code-session-tab-line--restore)))))
    (force-mode-line-update t)))

(defun ai-code-session-tab-line--active-p (window)
  "Return non-nil if WINDOW displays AI Code session tabs."
  (and (window-live-p window)
       ai-code-session-tab-line-enabled
       (buffer-local-value 'tab-line-mode (window-buffer window))
       (buffer-local-value 'ai-code-session-tab-line--saved-state
                           (window-buffer window))))

(defun ai-code-session-tab-line--select (window buffer)
  "Switch WINDOW to BUFFER if it is still in the same session group.
Do not visit another frame tab, change the editor, or resize the layout."
  (with-selected-window window
    (when (and (memq buffer (ai-code-session-tab-line--buffers))
               (not (eq buffer (window-buffer window))))
      (ai-code-session-dashboard--replace-session-window window buffer)
      (when (boundp 'ai-code-backends-infra--last-accessed-buffer)
        (setq ai-code-backends-infra--last-accessed-buffer buffer))
      (force-mode-line-update t))))

(defun ai-code-session-tab-line--select-advice (original buffer &optional window)
  "Route native tab selection through the session window helper.
ORIGINAL handles BUFFER and WINDOW unchanged outside session tabs and
for buffers that are not AI sessions.  A stale tab for a session that
left this group is ignored by `ai-code-session-tab-line--select'."
  (let ((target (or window (selected-window))))
    (if (and (ai-code-session-tab-line--active-p target)
             (ai-code-session-get buffer))
        (ai-code-session-tab-line--select target buffer)
      (funcall original buffer window))))

(defun ai-code-session-tab-line--step (original direction args)
  "Handle native tab navigation in DIRECTION, or call ORIGINAL with ARGS.
Emacs 30 passes an optional numeric prefix after the event."
  (let* ((event (car args))
         (window (or (and (consp event) (posn-window (event-start event)))
                     (selected-window))))
    (if (not (ai-code-session-tab-line--active-p window))
        (apply original args)
      (with-selected-window window
        (let* ((buffers (ai-code-session-tab-line--buffers))
               (position (cl-position (current-buffer) buffers))
               (length (length buffers)))
          (when position
            (let* ((index (+ position (* direction (or (cadr args) 1))))
                   (target (if tab-line-switch-cycling
                               (mod index length)
                             (max 0 (min index (1- length))))))
              (ai-code-session-tab-line--select window (nth target buffers)))))))))

(defun ai-code-session-tab-line--previous-advice (original &rest args)
  "Use session-safe previous tab navigation, or call ORIGINAL with ARGS."
  (ai-code-session-tab-line--step original -1 args))

(defun ai-code-session-tab-line--next-advice (original &rest args)
  "Use session-safe next tab navigation, or call ORIGINAL with ARGS."
  (ai-code-session-tab-line--step original 1 args))

;; The native mouse and keyboard paths use switch-to-buffer, which can
;; reject a dedicated side window or obey user display actions.  Keep the
;; native UI and intercept only navigation from managed session tab lines.
(advice-add 'tab-line-select-tab-buffer :around
            #'ai-code-session-tab-line--select-advice)
(advice-add 'tab-line-switch-to-prev-tab :around
            #'ai-code-session-tab-line--previous-advice)
(advice-add 'tab-line-switch-to-next-tab :around
            #'ai-code-session-tab-line--next-advice)

(provide 'ai-code-session)

;;; ai-code-session.el ends here
