;;; test_ai-code-session-tab-line.el --- Session tab-line tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Exercise branch/worktree grouping and native tab-line navigation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-session)
(require 'ai-code-session-attention)
(require 'ai-code-backends-infra)
(require 'ai-code-send)
(require 'ai-code-prompt-mode)
(require 'tab-line)

(defvar ai-code-backends-infra--last-accessed-buffer)

(defmacro ai-code-test-tab-line--with-sessions (&rest body)
  "Run BODY with isolated registered buffers and an unchanged window layout."
  (declare (indent 0) (debug t))
  `(let ((ai-code-session--sessions (make-hash-table :test 'equal))
         (ai-code-session--project-root-cache (make-hash-table :test 'equal))
         (ai-code-session--next-id 0)
         (ai-code-session-tab-line-enabled t)
         (ai-code-session-attention-mode nil)
         (ai-code-backends-infra--last-accessed-buffer nil)
         (buffers nil))
     (save-window-excursion
       (unwind-protect
           (cl-letf (((symbol-function 'ai-code-session-dashboard--refresh-visible)
                      #'ignore))
             (cl-flet ((session (backend root &optional branch task)
                         (let ((buffer (generate-new-buffer
                                        (format " *tab-test-%s*" backend))))
                           (push buffer buffers)
                           (ai-code-session-register
                            :buffer buffer :backend backend :repo-root root
                            :task-file task :metadata (list :branch branch))
                           buffer)))
               ,@body))
         (mapc (lambda (buffer)
                 (when (buffer-live-p buffer) (kill-buffer buffer)))
               buffers)))))

(ert-deftest ai-code-test-tab-line-groups-worktree-not-task-or-branch-name ()
  "Only matching workspaces and branches share tabs, without task restrictions."
  (ai-code-test-tab-line--with-sessions
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature" "/tmp/a.org"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature" "/tmp/b.org"))
           (c (session "pi" "/tmp/ai-tab-main/" "feature"))
           (other (session "codex" "/tmp/ai-tab-other/" "feature"))
           (different (session "codex" "/tmp/ai-tab-main/" "other"))
           (unknown (session "pi" nil "feature")))
      (cl-letf (((symbol-function 'ai-code-session--branch)
                 (lambda (&rest _) (ert-fail "Git called during tab lookup")))
                ((symbol-function 'ai-code-session--project-root)
                 (lambda (&rest _) (ert-fail "Project lookup during tab lookup"))))
        (with-current-buffer a
          (should tab-line-mode)
          (should (equal (funcall tab-line-tabs-function) (list a b c)))
          (should tab-line-close-button-show)
          (should-not tab-line-new-button-show)
          (should (equal (funcall tab-line-tab-name-function b) "Claude")))
        (dolist (buffer (list other different unknown))
          (with-current-buffer buffer
            (should-not ai-code-session-tab-line--saved-state)))))))

(ert-deftest ai-code-test-tab-line-session-badges ()
  "Track each session independently and invalidate cached labels on changes."
  (ai-code-test-tab-line--with-sessions
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (ai-code-session-attention-mode t))
      (with-current-buffer a
        (let* ((tabs (funcall tab-line-tabs-function))
               (idle-key (funcall tab-line-cache-key-function tabs)))
          (should (equal (funcall tab-line-tab-name-function b) "○ Claude"))
          (ai-code-session-attention-set-working b t)
          (should-not (equal idle-key (funcall tab-line-cache-key-function tabs)))
          (should (equal (funcall tab-line-tab-name-function b) "◐ Claude"))
          (ai-code-session-attention-set-working b nil)
          (ai-code-session-attention-mark b 'done)
          (should (equal (funcall tab-line-tab-name-function b) "✓ Claude"))
          (ai-code-session-attention-mark b 'waiting)
          (should (equal (funcall tab-line-tab-name-function b) "? Claude"))
          (let ((name (funcall tab-line-tab-name-format-function b tabs)))
            (should (memq 'ai-code-session-attention-waiting
                          (get-text-property 0 'face name)))
            (should (eq (get-text-property 0 'tab name) b)))
          (should (equal (funcall tab-line-tab-name-function a) "○ Codex"))
          (let ((ai-code-session-attention-mode nil))
            (should (equal (funcall tab-line-tab-name-function b) "Claude"))))))))

(ert-deftest ai-code-test-tab-line-rename-session-label ()
  "Rename a session buffer in place and refresh tabs, dashboard, and pickers."
  (ai-code-test-tab-line--with-sessions
    (let* ((root "/tmp/ai-tab-main/")
           (a (session "codex" root "feature"))
           (b (session "codex" root "feature" "/tmp/review.org"))
           (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal))
           (ai-code-session-rename-label-history nil)
           (ai-code-session-label-history '("startup-label"))
           (dashboard-refreshed nil)
           (mode-line-forced nil)
           (registered (ai-code-session-get b)))
      (with-current-buffer a
        (rename-buffer "*codex[ai-tab-main:implement]*")
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel))
      (with-current-buffer b
        (rename-buffer "*codex[ai-tab-main:review]*")
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel))
      (dolist (buffer (list a b))
        (ai-code-backends-infra--set-session-directory buffer root))
      (let* ((tabs (with-current-buffer a (funcall tab-line-tabs-function)))
             (old-key (with-current-buffer a (funcall tab-line-cache-key-function tabs)))
             (orig-force (symbol-function 'force-mode-line-update)))
        (with-current-buffer a
          (should (equal (funcall tab-line-tab-name-function b) "Codex: review")))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_prompt initial history &rest _)
                     (should (equal initial "review"))
                     (should (eq history 'ai-code-session-rename-label-history))
                     "  Check results  "))
                  ((symbol-function 'force-mode-line-update)
                   (lambda (&optional all)
                     (when all (setq mode-line-forced t))
                     (funcall orig-force all)))
                  ((symbol-function 'ai-code-session-dashboard--refresh-visible)
                   (lambda (&optional lightweight)
                     (setq dashboard-refreshed (or lightweight 'full)))))
          (with-current-buffer b
            (call-interactively #'ai-code-session-rename-label)))
        (should mode-line-forced)
        (should (eq dashboard-refreshed t))
        (should (equal ai-code-session-rename-label-history '("Check results")))
        (should (equal ai-code-session-label-history '("startup-label")))
        (should (equal (buffer-name b) "*codex[ai-tab-main:Check results]*"))
        (should (eq (ai-code-session-get b) registered))
        (should (equal (ai-code-session-task-file registered) "/tmp/review.org"))
        (should (equal (aref (cadr (ai-code-session-dashboard--entry registered)) 4)
                       "Check results"))
        (should (string-match-p "Codex \\[Check results\\]"
                                (car (ai-code-session-attention--menu-item registered))))
        (with-current-buffer a
          (should-not (equal (funcall tab-line-cache-key-function tabs) old-key))
          (should (equal (funcall tab-line-tab-name-function b) "Codex: Check results")))
        (cl-letf (((symbol-function 'get-buffer-process)
                   (lambda (buf) (and (memq buf (list a b)) 'live-proc)))
                  ((symbol-function 'process-live-p)
                   (lambda (_proc) t)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt candidates &rest _)
                       (should (member "Check results" candidates))
                       (should-not (member "review" candidates))
                       "Check results"))
                    ((symbol-function 'ai-code-backends-infra--prompt-for-instance-name)
                     (lambda (reserved &rest _)
                       (should (member "Check results" reserved))
                       (should (member "implement" reserved))
                       (should-not (member "review" reserved))
                       "review")))
            (should (eq (ai-code-backends-infra--select-session-buffer "codex" root t)
                        b))
            (should (equal (ai-code-backends-infra--resolve-instance-name
                            "codex" (list a b) nil t)
                           "review")))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt candidates &rest _)
                       (should (member "*codex[ai-tab-main:Check results]*" candidates))
                       "*codex[ai-tab-main:Check results]*")))
            (should (eq (ai-code-send--select-session "Insert into session: ") b)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _)
                       (let ((candidates (all-completions "" table)))
                         (should (member "Visible: *codex[ai-tab-main:Check results]*"
                                         candidates))
                         "Visible: *codex[ai-tab-main:Check results]*"))))
            (should (eq (ai-code--prompt-select-session-choice (list b) a) b))))))))

(ert-deftest ai-code-test-tab-line-rename-rejects-unavailable-labels ()
  "Require a session buffer, ignore unchanged input, and reject invalid or occupied labels."
  (ai-code-test-tab-line--with-sessions
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-other/" "other"))
           (ai-code-session-rename-label-history nil))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) (ert-fail "Prompted outside a session"))))
        (with-temp-buffer
          (should-error (ai-code-session-rename-label) :type 'user-error)))
      (with-current-buffer b
        (rename-buffer "*claude[ai-tab-other:review]*"))
      (with-current-buffer a
        (dolist (label '(" " "a\nb" "bad]label" "review"))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) label)))
            (should-error (ai-code-session-rename-label) :type 'user-error)))
        (should-not (ai-code-session-label (ai-code-session-get a)))
        (should-not ai-code-session-rename-label-history))
      ;; Unchanged label is a clean no-op without polluting history.
      (with-current-buffer b
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "  review  ")))
          (ai-code-session-rename-label))
        (should (equal (buffer-name b) "*claude[ai-tab-other:review]*"))
        (should-not ai-code-session-rename-label-history)))))

(ert-deftest ai-code-test-session-label-round-trip-and-fallback ()
  "Preserve exact labels across standard, widened, default, and non-infra buffers."
  (ai-code-test-tab-line--with-sessions
    (let* ((dir-a "/tmp/alpha/shared-repo/")
           (dir-b "/tmp/beta/shared-repo/")
           (foreign (session "codex" dir-a "main"))
           (target (session "codex" dir-b "main"))
           (external (session "custom-agent" nil "main"))
           (ai-code-session-rename-label-history nil))
      (with-current-buffer foreign
        (rename-buffer "*codex[shared-repo:taken-here]*")
        (ai-code-backends-infra--set-session-directory foreign dir-a))
      (with-current-buffer target
        (rename-buffer "*codex[shared-repo:initial]*")
        (ai-code-backends-infra--set-session-directory target dir-b)
        (dolist (candidate '("Check results" "fix:auth/v2" "feat_12-rc.1" "default"))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) candidate)))
            (ai-code-session-rename-label))
          (should (equal (ai-code-session-label (ai-code-session-get target))
                         candidate)))
        (should (equal (buffer-name target) "*codex[shared-repo]*")))
      ;; Foreign directory collision on same base widens target without losing label.
      (let ((stopped (get-buffer-create "*codex[shared-repo:probe]*")))
        (unwind-protect
            (progn
              (ai-code-backends-infra--set-session-directory stopped dir-a)
              (with-current-buffer target
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "probe")))
                  (ai-code-session-rename-label))
                (should (equal (ai-code-session-label (ai-code-session-get target))
                               "probe"))
                (should (string-match-p
                         "\\`\\*codex\\[.+:probe\\]\\*\\'"
                         (buffer-name target)))))
          (when (buffer-live-p stopped) (kill-buffer stopped))))
      ;; Non-infra buffer name falls back to metadata without mutating buffer-name.
      (let ((ext-original (buffer-name external)))
        (with-current-buffer external
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "custom-label")))
            (ai-code-session-rename-label)))
        (should (equal (buffer-name external) ext-original))
        (should (equal (ai-code-session-label (ai-code-session-get external))
                       "custom-label"))))))

(ert-deftest ai-code-test-tab-line-lifecycle-and-stable-order ()
  "Adding, updating, unregistering and killing sessions refresh the tabs."
  (ai-code-test-tab-line--with-sessions
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature")))
      (with-current-buffer a (should-not tab-line-mode))
      (let ((b (session "claude" "/tmp/ai-tab-main/" "feature"))
            (c (session "pi" "/tmp/ai-tab-main/" "feature")))
        (ai-code-session-update-metadata a '(:last-prompt "recent"))
        (with-current-buffer a
          (should (equal (funcall tab-line-tabs-function) (list a b c))))
        (ai-code-session-update-metadata b '(:branch "other"))
        (with-current-buffer a
          (should (equal (funcall tab-line-tabs-function) (list a c))))
        (with-current-buffer b (should-not tab-line-mode))
        (ai-code-session-update-metadata b '(:branch "feature"))
        (with-current-buffer b
          (should (equal (funcall tab-line-tabs-function) (list a b c))))
        (ai-code-session-unregister b)
        (with-current-buffer b (should-not tab-line-mode))
        ;; Real sessions are unregistered on kill by infra's kill hook.
        (ai-code-backends-infra--install-session-kill-hook
         c nil "/tmp/ai-tab-main/" (buffer-name c) nil nil nil)
        (kill-buffer c)
        (with-current-buffer a
          (should-not tab-line-mode)
          (should-not ai-code-session-tab-line--saved-state))))))

(ert-deftest ai-code-test-tab-line-native-switch-preserves-dedicated-window ()
  "Native mouse-selection path and keyboard commands reuse the same window."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((editor (selected-window))
           (original (window-buffer editor))
           (a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (foreign (session "pi" "/tmp/ai-tab-other/" "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (edges (window-edges panel))
           (count (length (window-list)))
           synced)
      (set-window-dedicated-p panel t)
      (cl-letf (((symbol-function 'get-buffer-process)
                 (lambda (buffer) (and (memq buffer (list a b)) 'mock-process)))
                ((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'ai-code-backends-infra--sync-terminal-dimensions)
                 (lambda (buffer window) (push (cons buffer window) synced))))
        ;; The click may originate in an unselected window.
        (tab-line-select-tab-buffer b panel)
        (should (eq (window-buffer panel) b))
        (should (eq ai-code-backends-infra--last-accessed-buffer b))
        (should (equal (car synced) (cons b panel)))
        (should (eq (selected-window) editor))
        ;; Ignore a stale click on a session that no longer belongs here.
        (tab-line-select-tab-buffer foreign panel)
        (should (eq (window-buffer panel) b))
        (with-selected-window panel
          (tab-line-switch-to-prev-tab)
          (should (eq (window-buffer panel) a))
          (tab-line-switch-to-next-tab)
          (should (eq (window-buffer panel) b)))
        (should (window-dedicated-p panel))
        (should (equal (window-edges panel) edges))
        (should (= (length (window-list)) count))
        (should (eq (window-buffer editor) original))))))

(ert-deftest ai-code-test-tab-line-close-active-preserves-side-window ()
  "Close the selected tab, preferring the next tab, then the previous one."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((editor (selected-window))
           (original (window-buffer editor))
           (a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (c (session "pi" "/tmp/ai-tab-main/" "feature"))
           (panel (display-buffer-in-side-window
                   b '((side . right) (slot . 0))))
           (edges (window-edges panel))
           (count (length (window-list))))
      (set-window-dedicated-p panel t)
      (select-window panel)
      (setq ai-code-backends-infra--last-accessed-buffer b)
      (with-selected-window panel
        (funcall tab-line-close-tab-function b))
      (should-not (buffer-live-p b))
      (should (eq (window-buffer panel) c))
      (should (eq (selected-window) panel))
      (should (eq ai-code-backends-infra--last-accessed-buffer c))
      (with-selected-window panel
        (should (equal (ai-code-session-tab-line--buffers) (list a c)))
        (funcall tab-line-close-tab-function c))
      (should-not (buffer-live-p c))
      (should (eq (window-buffer panel) a))
      (should-not (buffer-local-value 'tab-line-mode a))
      (should (eq (selected-window) panel))
      (should (equal (window-edges panel) edges))
      (should (eq (window-dedicated-p panel) t))
      (should (= (length (window-list)) count))
      (should (eq (window-buffer editor) original))
      (should (= (length (ai-code-session-list)) 1)))))

(ert-deftest ai-code-test-tab-line-close-inactive-and-ignore-stale-tab ()
  "Close only the clicked session; do not switch the selected session."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (foreign (session "pi" "/tmp/ai-tab-other/" "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (edges (window-edges panel)))
      (setq ai-code-backends-infra--last-accessed-buffer a)
      (with-selected-window panel
        (funcall tab-line-close-tab-function foreign)
        (should (buffer-live-p foreign))
        (funcall tab-line-close-tab-function b))
      (should-not (buffer-live-p b))
      (should (eq (window-buffer panel) a))
      (should (eq ai-code-backends-infra--last-accessed-buffer a))
      (should (equal (window-edges panel) edges))
      (should (ai-code-session-get foreign))
      (should-not (buffer-local-value 'tab-line-mode a)))))

(ert-deftest ai-code-test-session-kill-buffer-preserves-all-displaying-windows ()
  "Plain kill-buffer replaces the session in every window that displays it."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (foreign (session "pi" "/tmp/ai-tab-main/" "other"))
           (editor (selected-window))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (other-window (split-window editor nil 'below))
           (edges (window-edges panel))
           (other-edges (window-edges other-window)))
      (set-window-buffer other-window a)
      (set-window-dedicated-p panel t)
      (set-window-dedicated-p other-window t)
      (kill-buffer a)
      (should-not (buffer-live-p a))
      (should (eq (window-buffer panel) b))
      (should (eq (window-buffer other-window) b))
      (should (eq (selected-window) editor))
      (should (equal (window-edges panel) edges))
      (should (equal (window-edges other-window) other-edges))
      (should (window-dedicated-p panel))
      (should (window-dedicated-p other-window))
      (should (buffer-live-p foreign)))))

(ert-deftest ai-code-test-session-close-cancellation-preserves-buffer-and-window ()
  "Both a refused process confirmation and a kill query veto are non-destructive."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (process (make-pipe-process :name "ai-code-tab-close" :buffer a))
           (edges (window-edges panel))
           (registered (ai-code-session-get a)))
      (unwind-protect
          (progn
            (set-process-query-on-exit-flag process t)
            (with-selected-window panel
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
                (should-error (funcall tab-line-close-tab-function a)
                              :type 'user-error))
              (add-hook 'kill-buffer-query-functions #'ignore nil t)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (should-error (funcall tab-line-close-tab-function a)
                              :type 'user-error))
              (remove-hook 'kill-buffer-query-functions #'ignore t))
            (should (buffer-live-p a))
            (should (buffer-live-p b))
            (should (process-live-p process))
            (should (process-query-on-exit-flag process))
            (should (eq (ai-code-session-get a) registered))
            (should (eq (window-buffer panel) a))
            (should (equal (window-edges panel) edges)))
        (when (process-live-p process)
          (delete-process process))))))

(ert-deftest ai-code-test-session-close-normal-exit-preserves-side-window ()
  "A normal CLI exit keeps the session group available until buffer kill."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((root "/tmp/ai-tab-main/")
           (a (session "codex" root "feature"))
           (b (session "claude" root "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (table (make-hash-table :test 'equal)))
      (set-window-dedicated-p panel t)
      (ai-code-backends-infra--cleanup-session
       root (buffer-name a) table nil nil "finished\\n")
      (should-not (buffer-live-p a))
      (should (eq (window-buffer panel) b))
      (should (buffer-live-p b))
      (should-not (buffer-local-value 'tab-line-mode b)))))

(ert-deftest ai-code-test-session-kill-last-does-not-switch-to-other-worktree ()
  "Leave the last-session window to Emacs instead of displaying an unrelated AI."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (foreign (session "pi" "/tmp/ai-tab-other/" "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0)))))
      (set-window-dedicated-p panel t)
      (kill-buffer a)
      (should-not (buffer-live-p a))
      (should-not (window-live-p panel))
      (should (buffer-live-p foreign)))))

(ert-deftest ai-code-test-tab-line-non-session-buffer-keeps-native-selection ()
  "Selecting a non-session buffer from a session tab window stays native.
Only AI session buffers are routed through the session window helper."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((a (session "codex" "/tmp/ai-tab-main/" "feature"))
           (_b (session "claude" "/tmp/ai-tab-main/" "feature"))
           (plain (generate-new-buffer " *tab-test-plain*"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0)))))
      (push plain buffers)
      (cl-letf (((symbol-function 'ai-code-session-dashboard--replace-session-window)
                 (lambda (&rest _)
                   (ert-fail "Non-session buffers must not use the session helper"))))
        (tab-line-select-tab-buffer plain panel)
        (should (eq (window-buffer panel) plain))))))

(ert-deftest ai-code-test-tab-line-opt-out-restores-existing-local-settings ()
  "Disabling the feature restores the user's previous tab-line settings."
  (ai-code-test-tab-line--with-sessions
    (let ((a (session "codex" "/tmp/ai-tab-main/" "feature")))
      (with-current-buffer a
        (setq-local tab-line-tabs-function #'ignore)
        (setq-local tab-line-close-button-show nil
                    tab-line-close-tab-function #'bury-buffer)
        (tab-line-mode 1))
      (let ((b (session "claude" "/tmp/ai-tab-main/" "feature")))
        (with-current-buffer a
          (should (equal (funcall tab-line-tabs-function) (list a b))))
        (let ((ai-code-session-tab-line-enabled nil))
          (ai-code-session-tab-line--sync)
          (with-current-buffer a
            (should tab-line-mode)
            (should (eq tab-line-tabs-function #'ignore))
            (should-not tab-line-close-button-show)
            (should (eq tab-line-close-tab-function #'bury-buffer)))
          (with-current-buffer b
            (should-not tab-line-mode)))))))

(ert-deftest ai-code-test-tab-line-dashboard-kill-restores-survivor ()
  "Dashboard kill keeps the session window and restores the survivor's tabs."
  (ai-code-test-tab-line--with-sessions
    (delete-other-windows)
    (let* ((root (make-temp-file "ai-tab-dashboard-kill-" t))
           (a (session "codex" root "feature"))
           (b (session "claude" root "feature"))
           (panel (display-buffer-in-side-window
                   a '((side . right) (slot . 0))))
           (id (ai-code-session-id (ai-code-session-get a))))
      (unwind-protect
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'magit-get-current-branch)
                     (lambda () "feature"))
                    ((symbol-function 'magit-git-lines) (lambda (&rest _) nil)))
            (with-current-buffer a (should tab-line-mode))
            (with-current-buffer b (should tab-line-mode))
            (ai-code-session-dashboard)
            (with-current-buffer ai-code-session-dashboard-buffer-name
              (goto-char (point-min))
              (while (and (not (eobp))
                          (not (equal (tabulated-list-get-id) id)))
                (forward-line 1))
              (should (equal (tabulated-list-get-id) id))
              (ai-code-session-dashboard-kill-session))
            (should-not (buffer-live-p a))
            (should (window-live-p panel))
            (should (eq (window-buffer panel) b))
            (with-current-buffer b
              (should-not tab-line-mode)
              (should-not ai-code-session-tab-line--saved-state)))
        (when-let* ((dashboard (get-buffer ai-code-session-dashboard-buffer-name)))
          (kill-buffer dashboard))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest ai-code-test-tab-line-dashboard-refresh-syncs-branch-changes ()
  "Dashboard refresh updates session tabs when Git branch metadata changes."
  (ai-code-test-tab-line--with-sessions
    (let* ((root (make-temp-file "ai-tab-dashboard-refresh-" t))
           (a (session "codex" root "old-branch"))
           (b (session "claude" root "new-branch"))
           (current-branch "new-branch"))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-get-current-branch)
                     (lambda () current-branch))
                    ((symbol-function 'magit-git-lines) (lambda (&rest _) nil)))
            (with-current-buffer a (should-not tab-line-mode))
            (with-current-buffer b (should-not tab-line-mode))
            (ai-code-session-dashboard)
            (with-current-buffer a
              (should tab-line-mode)
              (should (equal (funcall tab-line-tabs-function) (list a b))))
            (with-current-buffer b
              (should tab-line-mode)
              (should (equal (funcall tab-line-tabs-function) (list a b)))))
        (when-let* ((dashboard (get-buffer ai-code-session-dashboard-buffer-name)))
          (kill-buffer dashboard))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest ai-code-test-tab-line-enable-overrides-tab-line-mode-hook ()
  "Enabling session tabs overrides conflicting `tab-line-mode-hook' settings."
  (ai-code-test-tab-line--with-sessions
    (let ((hook (lambda ()
                  (setq-local tab-line-tabs-function #'tab-line-tabs-window-buffers
                              tab-line-close-button-show t
                              tab-line-close-tab-function #'kill-buffer))))
      (add-hook 'tab-line-mode-hook hook)
      (unwind-protect
          (let* ((a (session "codex" "/tmp/ai-tab-hook/" "feature"))
                 (b (session "claude" "/tmp/ai-tab-hook/" "feature")))
            (dolist (buffer (list a b))
              (with-current-buffer buffer
                (should tab-line-mode)
                (should (eq tab-line-tabs-function
                            #'ai-code-session-tab-line--buffers))
                (should tab-line-close-button-show)
                (should (eq tab-line-close-tab-function #'ai-code-session-tab-line--close)))))
        (remove-hook 'tab-line-mode-hook hook)))))

(provide 'test_ai-code-session-tab-line)
;;; test_ai-code-session-tab-line.el ends here
