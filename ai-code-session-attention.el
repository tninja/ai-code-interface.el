;;; ai-code-session-attention.el --- Show AI sessions that need attention -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Badge session window tabs and AI tabs in the tab bar with the session's
;; state: idle, working, finished while hidden, or waiting for input.
;; Signals come from the terminal layer, so this works for every AI coding
;; CLI backend.  The session dashboard shows the same state.
;;
;; Global counts appear by default.  Click them to visit a session.
;; Enable tab badges separately with (ai-code-session-attention-mode 1).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ai-code-session)

(defvar tab-bar-tab-name-format-functions)
(defvar ai-code-session-attention-mode)
(defvar ai-code-session-mode-line-mode)

(defgroup ai-code-session-attention nil
  "Show AI sessions that need the user's attention."
  :group 'ai-code)

(defface ai-code-session-attention-waiting
  '((t :inherit warning :weight bold))
  "Face for sessions waiting for user input."
  :group 'ai-code-session-attention)

(defface ai-code-session-attention-done
  '((t :inherit success :weight bold))
  "Face for sessions that finished while hidden."
  :group 'ai-code-session-attention)

(defface ai-code-session-attention-working
  '((t :inherit font-lock-keyword-face))
  "Face for sessions that are working."
  :group 'ai-code-session-attention)

(defface ai-code-session-attention-idle
  '((t :inherit shadow))
  "Face for sessions with nothing going on."
  :group 'ai-code-session-attention)

(defconst ai-code-session-attention--markers
  '((waiting "?" ai-code-session-attention-waiting)
    (done "✓" ai-code-session-attention-done)
    (working "◐" ai-code-session-attention-working)
    (idle "○" ai-code-session-attention-idle))
  "Badge text and face for each session state, most important first.
Symbols mark states that need the user; circles are ambient status.")

;;; State

(defun ai-code-session-attention--state (session)
  "Return the attention state of SESSION, or nil."
  (plist-get (ai-code-session-metadata session) :attention))

(defun ai-code-session-attention--visible-p (buffer)
  "Return non-nil when BUFFER is shown in a live window."
  (and (get-buffer-window-list buffer nil t) t))

(defun ai-code-session-attention--set (session state)
  "Record attention STATE for SESSION and update the displays."
  (ai-code-session-update-metadata
   (ai-code-session-buffer session)
   (append (list :attention state :attention-since (and state (float-time)))
           (unless state (list :quiet-since (float-time)))))
  (ai-code-session-attention--redraw))

(defun ai-code-session-attention--redraw ()
  "Refresh enabled session displays after a state change."
  (when (or ai-code-session-attention-mode ai-code-session-mode-line-mode)
    (force-mode-line-update t)))

(defun ai-code-session-attention-mark (buffer state)
  "Mark the session in BUFFER as needing attention with STATE.
STATE is `waiting' or `done'.  Visible sessions are ignored, and `done'
never replaces `waiting'."
  (when-let* ((session (ai-code-session-get buffer)))
    (let ((current (ai-code-session-attention--state session)))
      (unless (or (eq current state)
                  (and (eq state 'done) (eq current 'waiting))
                  (ai-code-session-attention--visible-p buffer))
        (ai-code-session-attention--set session state)))))

(defun ai-code-session-attention-clear (buffer &optional state)
  "Clear the attention state of the session in BUFFER.
When STATE is non-nil, clear only that state."
  (when-let* ((session (ai-code-session-get buffer))
              (current (ai-code-session-attention--state session))
              ((or (null state) (eq state current))))
    (ai-code-session-attention--set session nil)))

(defun ai-code-session-attention-resolve-waiting (buffer)
  "Turn a waiting session in BUFFER into a finished, unseen one.
Use this when the question was answered elsewhere or the agent moved
on without working.  A visible session is left with no state."
  (when-let* ((session (ai-code-session-get buffer))
              ((eq (ai-code-session-attention--state session) 'waiting)))
    (ai-code-session-attention-clear buffer 'waiting)
    (ai-code-session-attention-mark buffer 'done)))

(defun ai-code-session-attention-set-working (buffer working)
  "Record whether the session in BUFFER is WORKING.
Redraw only when the displayed state changes."
  (when-let* ((session (ai-code-session-get buffer))
              ((not (eq (and working t)
                        (plist-get (ai-code-session-metadata session) :working)))))
    (ai-code-session-update-metadata
     buffer (list :working (and working t)
                  (if working :working-since :quiet-since) (float-time)))
    (unless (ai-code-session-attention--state session)
      (ai-code-session-attention--redraw))))

(defun ai-code-session-attention-note-program-state (buffer state)
  "Update the session in BUFFER from the program's reported STATE.
STATE is `working', `blocked', `error', `done' or `idle', as the program
reports it through the terminal, or nil once the report is cleared.  A
blocked or failed program waits for the user and working ends that wait.
Any other state ends it too, even though the agent never went back to
working: the question was answered or dismissed."
  (ai-code-session-attention-set-working buffer (eq state 'working))
  (pcase state
    ((or 'blocked 'error) (ai-code-session-attention-mark buffer 'waiting))
    ('working (ai-code-session-attention-clear buffer 'waiting))
    (_ (ai-code-session-attention-resolve-waiting buffer))))

(defun ai-code-session-attention--clear-visible (&optional _frame)
  "Clear attention for sessions now shown in a live window."
  (dolist (session (ai-code-session-list))
    (let ((buffer (ai-code-session-buffer session)))
      (when (and (ai-code-session-attention--state session)
                 (buffer-live-p buffer)
                 (ai-code-session-attention--visible-p buffer))
        (ai-code-session-attention--set session nil)))))

(defun ai-code-session-attention--display-state (session)
  "Return the badge state of SESSION: `waiting', `done', `working' or `idle'."
  (or (ai-code-session-attention--state session)
      (and (plist-get (ai-code-session-metadata session) :working) 'working)
      'idle))

(defun ai-code-session-attention--rank (state)
  "Return the importance rank of badge STATE; lower is more important."
  (cl-position state ai-code-session-attention--markers :key #'car))

;;; Display

(defun ai-code-session-attention--marker (state)
  "Return the propertized marker for attention STATE."
  (pcase-let ((`(,_ ,text ,face) (assq state ai-code-session-attention--markers)))
    (propertize text 'face face)))

(defun ai-code-session-attention--session-marker (session)
  "Return the badge for SESSION on its window tab."
  (let ((marker (ai-code-session-attention--marker
                 (ai-code-session-attention--display-state session))))
    ;; Native tab-line formatting replaces the name's face.
    (propertize marker 'ai-code-badge-face (get-text-property 0 'face marker))))

(defun ai-code-session-attention--tab-has-buffer-p (tab buffer)
  "Return non-nil when TAB shows BUFFER."
  (if (eq (car tab) 'current-tab)
      (get-buffer-window buffer)
    (when-let* ((state (alist-get 'ws tab)))
      (let ((buffers (window-state-buffers state)))
        (or (memq buffer buffers)
            (member (buffer-name buffer) buffers))))))

(defun ai-code-session-attention--tab-state (tab)
  "Return the most important badge state of the sessions TAB shows, or nil."
  (let (best)
    (dolist (session (ai-code-session-list))
      (let ((buffer (ai-code-session-buffer session)))
        (when (and (buffer-live-p buffer)
                   (ai-code-session-attention--tab-has-buffer-p tab buffer))
          (let ((state (ai-code-session-attention--display-state session)))
            (when (or (null best)
                      (< (ai-code-session-attention--rank state)
                         (ai-code-session-attention--rank best)))
              (setq best state))))))
    best))

(defun ai-code-session-attention--tab-name-format (name tab _index)
  "Prefix NAME with a badge when TAB shows an AI session."
  (if-let* ((state (ai-code-session-attention--tab-state tab)))
      (concat (ai-code-session-attention--marker state) " " name)
    name))

;;; Session navigation

(defun ai-code-session-attention--ordered ()
  "List running sessions by priority, oldest alert first within a group."
  (cl-stable-sort
   (cl-remove-if-not (lambda (s) (equal (ai-code-session--status s) "running"))
                     (ai-code-session-list))
   (lambda (a b)
     (let ((left (ai-code-session-attention--display-state a))
           (right (ai-code-session-attention--display-state b)))
       (if (eq left right)
           (< (or (plist-get (ai-code-session-metadata a) :attention-since) 0)
              (or (plist-get (ai-code-session-metadata b) :attention-since) 0))
         (< (ai-code-session-attention--rank left)
            (ai-code-session-attention--rank right)))))))

;;;###autoload
(defun ai-code-session-jump-to-attention ()
  "Visit the oldest waiting session, then the oldest unseen result."
  (interactive)
  (if-let* ((session (car (ai-code-session-attention--ordered)))
            ((ai-code-session-attention--state session)))
      (ai-code-session-visit session)
    (message "No AI session needs attention")))

(defun ai-code-session-attention--menu-item (session)
  "Build a popup item for SESSION with its stable ID as the value."
  (let* ((metadata (ai-code-session-metadata session))
         (state (ai-code-session-attention--display-state session))
         (label (ai-code-session-dashboard--instance-label session))
         (id (ai-code-session-id session))
         (backend (ai-code-session-dashboard--backend-label
                   (ai-code-session-backend session)))
         (project (ai-code-session-dashboard--repo-name session))
         (branch (plist-get metadata :branch))
         (age (ai-code-session-dashboard--since metadata))
         (status (pcase state
                   ('waiting "Needs input")
                   ('done "Done unseen")
                   ('working "Working")
                   ('idle "Idle"))))
    (cons (string-join
           (delq nil
                 (list (concat (ai-code-session-attention--marker state)
                               " " status)
                       (if (and project branch) (concat project " / " branch)
                         (or project branch))
                       (if (string-empty-p label) backend
                         (format "%s [%s]" backend label))
                       (unless (string-empty-p age) age)
                       id))
           "  ·  ")
          id)))

(defun ai-code-session-attention-menu (event)
  "Show sessions in priority order at mouse EVENT and visit the selection."
  (interactive "e")
  (let* ((items (mapcar #'ai-code-session-attention--menu-item
                        (ai-code-session-attention--ordered)))
         (id (x-popup-menu event (list "AI sessions" (cons "AI sessions" items)))))
    (when id
      (if-let* ((session (ai-code-session-get id))
                ((equal (ai-code-session--status session) "running")))
          (ai-code-session-visit session)
        (message "That AI session has stopped")))))

;;; Mode line

(defvar ai-code-session-attention--mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] #'ai-code-session-attention-menu)
    map)
  "Mouse bindings for the session counts.")

(defun ai-code-session-attention--summary ()
  "Return live session counts in menu order, or nil if none are running."
  ;; Redisplay needs neither the activity sort nor a Git metadata refresh.
  (when (> (hash-table-count ai-code-session--sessions) 0)
    (let ((counts (make-vector (length ai-code-session-attention--markers) 0)))
      (maphash
       (lambda (_id session)
         (when (equal (ai-code-session--status session) "running")
           (let ((state (ai-code-session-attention--display-state session)))
             (cl-incf (aref counts (ai-code-session-attention--rank state))))))
       ai-code-session--sessions)
      (when-let* ((parts
                   (cl-loop for (state) in ai-code-session-attention--markers
                            for count across counts
                            when (> count 0)
                            collect (concat (ai-code-session-attention--marker state)
                                            (number-to-string count)))))
        (propertize
         (concat " AI: " (string-join parts " "))
         'help-echo "? needs input, ✓ unseen, ◐ working, ○ idle. Click to choose a session"
         'mouse-face 'mode-line-highlight
         'keymap ai-code-session-attention--mode-line-map)))))

(defun ai-code-session-attention--sync-visibility-hook ()
  "Clear seen badges while either attention display is active."
  (if (or ai-code-session-attention-mode ai-code-session-mode-line-mode)
      (add-hook 'window-buffer-change-functions
                #'ai-code-session-attention--clear-visible)
    (remove-hook 'window-buffer-change-functions
                 #'ai-code-session-attention--clear-visible)))

;;;###autoload
(define-minor-mode ai-code-session-mode-line-mode
  "Show counts of live AI sessions across projects.
The summary uses `global-mode-string' independently of tab badges.
Each session counts once as waiting (?), unseen (✓), working (◐) or idle (○)."
  :global t
  :init-value t
  :group 'ai-code-session-attention
  (let ((entry '(:eval (ai-code-session-attention--summary))))
    (if ai-code-session-mode-line-mode
        (add-to-list 'global-mode-string entry t)
      (setq global-mode-string (delete entry global-mode-string))))
  (ai-code-session-attention--sync-visibility-hook)
  (force-mode-line-update t))

;;;###autoload
(define-minor-mode ai-code-session-attention-mode
  "Show session state on window tabs and in the tab bar.
○ idle, ◐ working, ✓ finished while hidden, ? waiting for input.
Showing a session clears ✓ and ?."
  :global t
  :group 'ai-code-session-attention
  (ai-code-session-attention--sync-visibility-hook)
  (if ai-code-session-attention-mode
      ;; Load tab-bar before extending its default formatters.
      (when (and (require 'tab-bar nil t)
                 (boundp 'tab-bar-tab-name-format-functions))
        (add-hook 'tab-bar-tab-name-format-functions
                  #'ai-code-session-attention--tab-name-format))
    (when (boundp 'tab-bar-tab-name-format-functions)
      (remove-hook 'tab-bar-tab-name-format-functions
                   #'ai-code-session-attention--tab-name-format)))
  (force-mode-line-update t))

(when ai-code-session-mode-line-mode
  (ai-code-session-mode-line-mode 1))

(provide 'ai-code-session-attention)

;;; ai-code-session-attention.el ends here
