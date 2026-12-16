;;; test_ai-code-session-attention.el --- Tests for ai-code-session-attention.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for tracking AI sessions that need the user's attention.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tab-bar)
(require 'ai-code-session)
(require 'ai-code-session-attention)

(defmacro ai-code-test-attention--with-sessions (names &rest body)
  "Bind NAMES to fresh registered session buffers, then run BODY.
The selected window shows a scratch buffer, so the sessions start hidden."
  (declare (indent 1))
  `(let ((ai-code-session--sessions (make-hash-table :test 'equal))
         (ai-code-session--next-id 0)
         ,@(mapcar (lambda (name)
                     `(,name (generate-new-buffer
                              ,(format " *ai-code-attention-%s*" name))))
                   names))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (set-window-buffer (selected-window)
                              (get-buffer-create " *ai-code-attention-other*"))
           ,@(mapcar (lambda (name)
                       `(ai-code-session-register :buffer ,name
                                                  :backend "codex"
                                                  :repo-root "/tmp/repo/"))
                     names)
           ,@body)
       ,@(mapcar (lambda (name) `(kill-buffer ,name)) names))))

(defun ai-code-test-attention--state (buffer)
  "Return the attention state recorded for BUFFER."
  (plist-get (ai-code-session-metadata (ai-code-session-get buffer))
             :attention))

(ert-deftest ai-code-test-attention-mark-hidden-session-done ()
  "A hidden session that finishes becomes done."
  (ai-code-test-attention--with-sessions (a)
    (ai-code-session-attention-mark a 'done)
    (should (eq (ai-code-test-attention--state a) 'done))))

(ert-deftest ai-code-test-attention-mark-ignores-visible-session ()
  "A session the user is already looking at needs no attention."
  (ai-code-test-attention--with-sessions (a)
    (set-window-buffer (selected-window) a)
    (ai-code-session-attention-mark a 'done)
    (should-not (ai-code-test-attention--state a))))

(ert-deftest ai-code-test-attention-done-does-not-downgrade-waiting ()
  "An idle signal must not hide that the agent is waiting for input."
  (ai-code-test-attention--with-sessions (a)
    (ai-code-session-attention-mark a 'waiting)
    (ai-code-session-attention-mark a 'done)
    (should (eq (ai-code-test-attention--state a) 'waiting))))

(ert-deftest ai-code-test-attention-clear-kind-keeps-other-state ()
  "New output clears done, but keeps a waiting state."
  (ai-code-test-attention--with-sessions (a b)
    (ai-code-session-attention-mark a 'done)
    (ai-code-session-attention-mark b 'waiting)
    (ai-code-session-attention-clear a 'done)
    (ai-code-session-attention-clear b 'done)
    (should-not (ai-code-test-attention--state a))
    (should (eq (ai-code-test-attention--state b) 'waiting))))

(ert-deftest ai-code-test-attention-resolve-waiting-becomes-done-when-hidden ()
  "A resolved question on a hidden session leaves an unseen result."
  (ai-code-test-attention--with-sessions (a b c)
    (ai-code-session-attention-mark a 'waiting)
    (ai-code-session-attention-mark b 'done)
    (ai-code-session-attention-resolve-waiting a)
    (ai-code-session-attention-resolve-waiting b)
    (ai-code-session-attention-resolve-waiting c)
    (should (eq (ai-code-test-attention--state a) 'done))
    (should (eq (ai-code-test-attention--state b) 'done))
    (should-not (ai-code-test-attention--state c))))

(ert-deftest ai-code-test-attention-resolve-waiting-clears-visible-session ()
  "A resolved question on a session the user sees leaves no marker."
  (ai-code-test-attention--with-sessions (a)
    (ai-code-session-attention-mark a 'waiting)
    (set-window-buffer (selected-window) a)
    (ai-code-session-attention-resolve-waiting a)
    (should-not (ai-code-test-attention--state a))))

(ert-deftest ai-code-test-attention-clear-visible-marks-seen ()
  "Showing a session buffer clears its attention state."
  (ai-code-test-attention--with-sessions (a b)
    (ai-code-session-attention-mark a 'done)
    (ai-code-session-attention-mark b 'waiting)
    (set-window-buffer (selected-window) b)
    (ai-code-session-attention--clear-visible)
    (should (eq (ai-code-test-attention--state a) 'done))
    (should-not (ai-code-test-attention--state b))))

(ert-deftest ai-code-test-attention-display-state-priority ()
  "Waiting beats done, done beats working, and a quiet session is idle."
  (ai-code-test-attention--with-sessions (a)
    (let ((session (ai-code-session-get a)))
      (should (eq (ai-code-session-attention--display-state session) 'idle))
      (ai-code-session-attention-set-working a t)
      (should (eq (ai-code-session-attention--display-state session) 'working))
      (ai-code-session-attention-mark a 'done)
      (should (eq (ai-code-session-attention--display-state session) 'done))
      (ai-code-session-attention-mark a 'waiting)
      (should (eq (ai-code-session-attention--display-state session) 'waiting)))))

(ert-deftest ai-code-test-attention-set-working-redraws-only-on-change ()
  "Repeated output must not redraw the tab bar each time."
  (ai-code-test-attention--with-sessions (a)
    (let ((ai-code-session-attention-mode t)
          (redraws 0))
      (cl-letf (((symbol-function 'force-mode-line-update)
                 (lambda (&rest _) (setq redraws (1+ redraws)))))
        (ai-code-session-attention-set-working a t)
        (ai-code-session-attention-set-working a t)
        (ai-code-session-attention-set-working a nil)
        (ai-code-session-attention-set-working a nil))
      (should (= redraws 2)))))

(ert-deftest ai-code-test-attention-records-state-without-redraw-when-mode-off ()
  "With the mode off, state changes are recorded without redrawing mode lines.
A global redraw on every working/idle flip can change mode-line heights,
which resizes terminal windows and makes AI CLIs repaint their screen."
  (ai-code-test-attention--with-sessions (a)
    (let ((ai-code-session-attention-mode nil)
          (ai-code-session-mode-line-mode nil)
          (redraws 0))
      (cl-letf (((symbol-function 'force-mode-line-update)
                 (lambda (&rest _) (setq redraws (1+ redraws)))))
        (ai-code-session-attention-set-working a t)
        (ai-code-session-attention-set-working a nil)
        (ai-code-session-attention-mark a 'done)
        (should (eq (ai-code-test-attention--state a) 'done))
        (ai-code-session-attention-clear a))
      (should-not (ai-code-test-attention--state a))
      (should (= redraws 0)))))

(ert-deftest ai-code-test-attention-records-state-timestamps ()
  "State changes record when working started and when the session went quiet."
  (ai-code-test-attention--with-sessions (a)
    (cl-flet ((meta (key) (plist-get (ai-code-session-metadata (ai-code-session-get a)) key)))
      (ai-code-session-attention-set-working a t)
      (should (numberp (meta :working-since)))
      (ai-code-session-attention-set-working a nil)
      (should (numberp (meta :quiet-since)))
      (ai-code-session-update-metadata a '(:quiet-since nil))
      (ai-code-session-attention-mark a 'done)
      (ai-code-session-attention-clear a)
      (should (numberp (meta :quiet-since))))))

(ert-deftest ai-code-test-attention-tab-badges-every-ai-tab ()
  "Every tab showing an AI session has a badge; other tabs have none."
  (ai-code-test-attention--with-sessions (a b)
    (let ((tab-bar-tabs-function #'tab-bar-tabs))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) a)
            (tab-bar-new-tab)
            (switch-to-buffer b)
            (tab-bar-new-tab)
            (switch-to-buffer (get-buffer-create " *ai-code-attention-other*"))
            (ai-code-session-attention-set-working b t)
            (let ((tabs (funcall tab-bar-tabs-function)))
              (should (equal (substring-no-properties
                              (ai-code-session-attention--tab-name-format
                               "idle-tab" (nth 0 tabs) 1))
                             "○ idle-tab"))
              (should (equal (substring-no-properties
                              (ai-code-session-attention--tab-name-format
                               "busy-tab" (nth 1 tabs) 2))
                             "◐ busy-tab"))
              (should (equal (ai-code-session-attention--tab-name-format
                              "notes" (nth 2 tabs) 3)
                             "notes"))))
        (tab-bar-close-other-tabs)))))

(ert-deftest ai-code-test-attention-tab-badge-shows-most-important-session ()
  "A tab with several sessions shows the most important state."
  (ai-code-test-attention--with-sessions (a b)
    (let ((tab-bar-tabs-function #'tab-bar-tabs))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) a)
            (set-window-buffer (split-window) b)
            (tab-bar-new-tab)
            (delete-other-windows)
            (switch-to-buffer (get-buffer-create " *ai-code-attention-other*"))
            (ai-code-session-attention-set-working a t)
            (ai-code-session-attention-mark b 'done)
            (should (equal (substring-no-properties
                            (ai-code-session-attention--tab-name-format
                             "work" (nth 0 (funcall tab-bar-tabs-function)) 1))
                           "✓ work")))
        (tab-bar-close-other-tabs)))))

(ert-deftest ai-code-test-attention-tab-name-badges-owning-tab ()
  "Tabs showing a session that needs attention get a badge."
  (ai-code-test-attention--with-sessions (a)
    (let ((tab-bar-tabs-function #'tab-bar-tabs))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) a)
            (tab-bar-new-tab)
            (switch-to-buffer (get-buffer-create " *ai-code-attention-other*"))
            (ai-code-session-attention-mark a 'waiting)
            (let ((tabs (funcall tab-bar-tabs-function)))
              (should (equal (substring-no-properties
                              (ai-code-session-attention--tab-name-format
                               "work" (nth 0 tabs) 1))
                             "? work"))
              (should (equal (ai-code-session-attention--tab-name-format
                              "notes" (nth 1 tabs) 2)
                             "notes"))))
        (tab-bar-close-other-tabs)))))

(ert-deftest ai-code-test-attention-mode-installs-and-removes-display ()
  "The global mode adds and removes its tab-bar and window hooks."
  (let ((window-buffer-change-functions nil)
        (ai-code-session-mode-line-mode nil)
        (tab-bar-tab-name-format-functions (list #'tab-bar-tab-name-format-face)))
    (ai-code-session-attention-mode 1)
    (unwind-protect
        (progn
          (should (memq #'ai-code-session-attention--clear-visible
                        window-buffer-change-functions))
          (should (memq #'ai-code-session-attention--tab-name-format
                        tab-bar-tab-name-format-functions))
          (should (memq #'tab-bar-tab-name-format-face
                        tab-bar-tab-name-format-functions)))
      (ai-code-session-attention-mode -1))
    (should-not window-buffer-change-functions)
    (should (equal tab-bar-tab-name-format-functions
                   (list #'tab-bar-tab-name-format-face)))))

(ert-deftest ai-code-test-attention-mode-line-counts-live-sessions ()
  "Count each running session once, including working and idle sessions."
  (ai-code-test-attention--with-sessions (a b c d)
    (dolist (buffer (list a b c))
      (set-process-query-on-exit-flag
       (make-pipe-process :name "attention" :buffer buffer) nil))
    (ai-code-session-attention-set-working a t)
    (ai-code-session-attention-mark d 'waiting)
    (should (equal (ai-code-session-attention--summary) " AI: ◐1 ○2"))
    (ai-code-session-attention-mark a 'done)
    (should (equal (ai-code-session-attention--summary) " AI: ✓1 ○2"))
    (ai-code-session-attention-mark b 'waiting)
    (ai-code-session-attention-mark c 'waiting)
    (should (equal (ai-code-session-attention--summary) " AI: ?2 ✓1"))
    (set-window-buffer (selected-window) a)
    (ai-code-session-attention--clear-visible)
    (should (equal (ai-code-session-attention--summary) " AI: ?2 ◐1"))
    (ai-code-session-unregister b)
    (delete-process (get-buffer-process c))
    (should (equal (ai-code-session-attention--summary) " AI: ◐1"))
    (ai-code-session-attention-set-working a nil)
    (let ((idle (ai-code-session-attention--summary)))
      (should (equal idle " AI: ○1"))
      (should (eq (lookup-key (get-text-property 5 'keymap idle)
                              [mode-line down-mouse-1])
                  #'ai-code-session-attention-menu)))
    (ai-code-session-unregister a)
    (should-not (ai-code-session-attention--summary))))

(ert-deftest ai-code-test-attention-mode-line-default ()
  "Refresh counts on transitions but never for repeated output."
  (should ai-code-session-mode-line-mode)
  (should (member '(:eval (ai-code-session-attention--summary)) global-mode-string))
  (ai-code-test-attention--with-sessions (a)
    (let ((ai-code-session-attention-mode nil)
          (redraws 0))
      (cl-letf (((symbol-function 'force-mode-line-update)
                 (lambda (&rest _) (cl-incf redraws))))
        (ai-code-session-attention-set-working a t)
        (ai-code-session-attention-set-working a nil)
        (ai-code-session-attention-set-working a nil)
        (should (= redraws 2))
        (ai-code-session-attention-mark a 'done)
        (should (= redraws 3))))))

(ert-deftest ai-code-test-attention-mode-line-independent ()
  "Either display can keep the visibility hook active on its own."
  (let ((window-buffer-change-functions nil)
        (tab-bar-tab-name-format-functions nil)
        (global-mode-string (list "clock"))
        (ai-code-session-attention-mode nil)
        (ai-code-session-mode-line-mode nil))
    (unwind-protect
        (progn
          (ai-code-session-mode-line-mode 1)
          (ai-code-session-mode-line-mode 1)
          (should (= (length global-mode-string) 2))
          (should-not tab-bar-tab-name-format-functions)
          (ai-code-session-attention-mode 1)
          (ai-code-session-attention-mode -1)
          (should (memq #'ai-code-session-attention--clear-visible
                        window-buffer-change-functions))
          (ai-code-session-attention-mode 1)
          (ai-code-session-mode-line-mode -1)
          (should (equal global-mode-string '("clock")))
          (should (memq #'ai-code-session-attention--clear-visible
                        window-buffer-change-functions)))
      (ai-code-session-mode-line-mode -1)
      (ai-code-session-attention-mode -1))
    (should-not window-buffer-change-functions)))

(ert-deftest ai-code-test-attention-jump-by-priority-and-age ()
  "Prefer older waits, then unseen results, ignoring stopped sessions."
  (ai-code-test-attention--with-sessions (a b c d)
    (dolist (buffer (list a b c))
      (set-process-query-on-exit-flag
       (make-pipe-process :name "attention" :buffer buffer) nil))
    (cl-loop for buffer in (list d a b c)
             for state in '(waiting done waiting waiting)
             for since from 1 do
             (ai-code-session-update-metadata
              buffer (list :attention state :attention-since since)))
    (let (visited)
      (cl-letf (((symbol-function 'ai-code-session-visit)
                 (lambda (session &optional _dashboard)
                   (let ((buffer (ai-code-session-buffer session)))
                     (push buffer visited)
                     (ai-code-session-attention-clear buffer)))))
        (dotimes (_ 4) (ai-code-session-jump-to-attention))
        (should (equal (reverse visited) (list b c a)))))))

(ert-deftest ai-code-test-attention-popup ()
  "Order live sessions and only visit an explicit, still live selection."
  (ai-code-test-attention--with-sessions (a b c d)
    (dolist (buffer (list a b c d))
      (set-process-query-on-exit-flag
       (make-pipe-process :name "attention" :buffer buffer) nil))
    (ai-code-session-attention-set-working a t)
    (ai-code-session-attention-mark b 'done)
    (ai-code-session-attention-mark c 'waiting)
    (let* ((summary (ai-code-session-attention--summary))
           (map (get-text-property 1 'keymap summary))
           (command (lookup-key map [mode-line down-mouse-1]))
           selection visited ids)
      (cl-letf (((symbol-function 'x-popup-menu)
                 (lambda (_event menu)
                   (setq ids (mapcar #'cdr (cdadr menu)))
                   selection))
                ((symbol-function 'ai-code-session-visit)
                 (lambda (s &optional _dashboard)
                   (push (ai-code-session-buffer s) visited))))
        (funcall command 'click)
        (should (equal ids '("S3" "S2" "S1" "S4")))
        (should-not visited)
        (setq selection "S2")
        (funcall command 'click)
        (should (equal visited (list b)))
        (ai-code-session-unregister b)
        (funcall command 'click)
        (should (equal visited (list b)))))))

(provide 'test_ai-code-session-attention)

;;; test_ai-code-session-attention.el ends here
