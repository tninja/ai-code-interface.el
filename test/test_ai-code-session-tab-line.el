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
          (should-not tab-line-close-button-show)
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
        (setq-local tab-line-close-button-show t)
        (tab-line-mode 1))
      (let ((b (session "claude" "/tmp/ai-tab-main/" "feature")))
        (with-current-buffer a
          (should (equal (funcall tab-line-tabs-function) (list a b))))
        (let ((ai-code-session-tab-line-enabled nil))
          (ai-code-session-tab-line--sync)
          (with-current-buffer a
            (should tab-line-mode)
            (should (eq tab-line-tabs-function #'ignore))
            (should tab-line-close-button-show))
          (with-current-buffer b
            (should-not tab-line-mode)))))))

(ert-deftest ai-code-test-tab-line-dashboard-kill-restores-survivor ()
  "Killing one of two sessions from the dashboard restores the survivor."
  (ai-code-test-tab-line--with-sessions
    (let* ((root (make-temp-file "ai-tab-dashboard-kill-" t))
           (a (session "codex" root "feature"))
           (b (session "claude" root "feature")))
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
              (while (and (not (eobp)) (not (tabulated-list-get-id)))
                (forward-line 1))
              (should (tabulated-list-get-id))
              (ai-code-session-dashboard-kill-session))
            (let ((survivor (if (buffer-live-p a) a b)))
              (should (buffer-live-p survivor))
              (with-current-buffer survivor
                (should-not tab-line-mode)
                (should-not ai-code-session-tab-line--saved-state))))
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
                (should-not tab-line-close-button-show)
                (should (eq tab-line-close-tab-function #'ignore)))))
        (remove-hook 'tab-line-mode-hook hook)))))

(provide 'test_ai-code-session-tab-line)
;;; test_ai-code-session-tab-line.el ends here
