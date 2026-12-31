;;; test_ai-code-session.el --- Tests for ai-code-session.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for the AI session registry and dashboard.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-session)
(require 'tab-bar)
(require 'transient)

(defvar evil-state)
(defvar evil-mode-buffers)
(declare-function evil-local-mode "evil-core" (&optional arg))
(declare-function evil-normal-state "evil-states" (&optional arg))
(declare-function ai-code--set-session-project-root "ai-code-utils" (root))

(defmacro ai-code-test-session--with-clean-registry (&rest body)
  "Run BODY with a fresh session registry."
  `(let ((ai-code-session--sessions (make-hash-table :test 'equal))
         (ai-code-session--project-root-cache (make-hash-table :test 'equal))
         (ai-code-session--next-id 0))
     ,@body))

(ert-deftest ai-code-test-session-register-reuses-existing-buffer-entry ()
  "Registering the same buffer twice should update the existing session."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (get-buffer-create "*codex[test]*")))
     (unwind-protect
         (let* ((first (ai-code-session-register
                        :buffer buffer
                        :backend "codex"
                        :repo-root "/tmp/repo/"
                        :task-file "/tmp/repo/.ai.code.files/task-a.org"))
                (second (ai-code-session-register
                         :buffer buffer
                         :backend "codex"
                         :repo-root "/tmp/repo/"
                         :task-file "/tmp/repo/.ai.code.files/task-b.org")))
           (should (equal (ai-code-session-id first)
                          (ai-code-session-id second)))
           (should (= (length (ai-code-session-list)) 1))
           (should (equal (ai-code-session-task-file second)
                          "/tmp/repo/.ai.code.files/task-b.org")))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(ert-deftest ai-code-test-session-register-canonicalizes-repo-root-alias ()
  "Store one canonical repository identity for a symlinked root."
  (ai-code-test-session--with-clean-registry
   (let* ((root (make-temp-file "ai-code-registry-root-" t))
          (alias-parent (make-temp-file "ai-code-registry-alias-" t))
          (alias-root (expand-file-name "repo" alias-parent))
          (buffer (generate-new-buffer " *ai-code-registry-session*")))
     (unwind-protect
         (progn
           (make-symbolic-link root alias-root)
           (let ((session (ai-code-session-register
                           :buffer buffer
                           :backend "codex"
                           :repo-root alias-root)))
             (should (equal (ai-code-session-repo-root session)
                            (file-name-as-directory
                             (file-truename root))))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (ignore-errors (delete-directory alias-parent t))
       (ignore-errors (delete-directory root t))))))

(ert-deftest ai-code-test-session-refresh-populates-branch-status-and-dirty-count ()
  "Refreshing should populate simple git/process metadata."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (get-buffer-create "*codex[test-refresh]*"))
         (repo-root (make-temp-file "ai-code-session-refresh-" t)))
     (unwind-protect
         (cl-letf (((symbol-function 'get-buffer-process)
                    (lambda (_buffer) 'mock-process))
                   ((symbol-function 'process-live-p)
                    (lambda (_process) t))
                   ((symbol-function 'magit-get-current-branch)
                    (lambda () "feature/dashboard"))
                   ((symbol-function 'magit-git-lines)
                    (lambda (&rest _args) '("a" "b" "c"))))
           (let ((session (ai-code-session-register
                           :buffer buffer
                           :backend "codex"
                           :repo-root repo-root
                           :task-file "/tmp/repo/.ai.code.files/task.org")))
             (ai-code-session-refresh)
             (setq session (ai-code-session-get (ai-code-session-id session)))
             (should (equal (plist-get (ai-code-session-metadata session) :branch)
                            "feature/dashboard"))
             (should (equal (plist-get (ai-code-session-metadata session) :status)
                            "running"))
             (should (= (plist-get (ai-code-session-metadata session) :dirty-count)
                        3))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))))))

(ert-deftest ai-code-test-session-refresh-prunes-dead-buffers ()
  "Refreshing should drop sessions whose buffers are no longer live."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (get-buffer-create "*codex[test-dead]*")))
     (ai-code-session-register
      :buffer buffer
      :backend "codex"
      :repo-root "/tmp/repo/")
     (kill-buffer buffer)
     (ai-code-session-refresh)
     (should-not (ai-code-session-list)))))

(ert-deftest ai-code-test-session-get-invalid-targets-return-nil ()
  "Invalid `ai-code-session-get' targets should return nil."
  (ai-code-test-session--with-clean-registry
   (should-not (ai-code-session-get nil))
   (should-not (ai-code-session-get "missing-session-id"))))

(defun ai-code-test-session-dashboard-goto-first-entry ()
  "Move point to the first dashboard entry."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (tabulated-list-get-id)))
    (forward-line 1))
  (should (tabulated-list-get-id)))

(defun ai-code-test-session--full-width-p (window)
  "Return non-nil when WINDOW spans the entire frame width."
  (and (window-live-p window)
       (let ((edges (window-edges window))
             (root (window-edges (frame-root-window (window-frame window)))))
         (and (= (nth 0 edges) (nth 0 root))
              (= (nth 2 edges) (nth 2 root))))))

(defun ai-code-test-session--bottom-window-p (window &optional menu)
  "Return non-nil when WINDOW sits at the bottom edge or directly above MENU."
  (and (window-live-p window)
       (let ((edges (window-edges window))
             (root (window-edges (frame-root-window (window-frame window)))))
         (if (window-live-p menu)
             (<= (nth 3 edges) (nth 1 (window-edges menu)))
           (= (nth 3 edges) (nth 3 root))))))

(ert-deftest ai-code-test-session-dashboard-entry-shows-attention ()
  "The Status column shows the same states as the tab badge."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (generate-new-buffer " *codex[attention]*")))
     (unwind-protect
         (cl-flet ((status (metadata)
                     (let ((session (ai-code-session-register
                                     :buffer buffer :backend "codex"
                                     :metadata metadata)))
                       (aref (cadr (ai-code-session-dashboard--entry session)) 6))))
           (should (equal (status '(:status "running")) "idle"))
           (should (equal (status '(:working t)) "working"))
           (should (equal (status '(:attention done)) "done unseen"))
           (should (equal (status '(:attention waiting)) "needs input"))
           (should (equal (status '(:status "stopped" :attention nil :working nil))
                          "stopped")))
       (kill-buffer buffer)))))

(ert-deftest ai-code-test-session-prompt-summary-uses-goal-line ()
  "A structured prompt is summarized by the first line of its Goal."
  (should (equal (ai-code-session--prompt-summary
                  "Goal:\nRename the   helper\nand its callers\n\nScope:\nFile: a.el\n")
                 "Rename the helper")))

(ert-deftest ai-code-test-session-prompt-summary-puts-subject-first ()
  "A scope that names a headline or comment puts that subject first."
  (should (equal (ai-code-session--prompt-summary
                  (concat "Goal:\nPlease answer my question about this Org headline. ultrathink\n\n"
                          "Scope:\nOrg headline on line 2 (notes.org#L2-L3):\n"
                          "** Boris Cherny start talking\n- what are his tips?\n"
                          "Function: Boris Cherny start talking\n\nInstruction:\nAnswer only."))
                 "Boris Cherny start talking — Please answer my question about this Org headline. ultrathink")))

(ert-deftest ai-code-test-session-prompt-summary-plain-text ()
  "A plain prompt is summarized by its first non-empty line."
  (should (equal (ai-code-session--prompt-summary "\n\n  fix the flaky login test  \nmore detail\n")
                 "fix the flaky login test")))

(ert-deftest ai-code-test-session-prompt-summary-ignores-subagent-prefix ()
  "Summarize the task rather than its automatic delegation instruction."
  (let* ((prompt "Use a sub-agent for this task.\n\nFix the login bug\nMore detail")
         (cell (ai-code-session-dashboard--prompt-cell prompt)))
    (should (equal (substring-no-properties cell) "Fix the login bug"))
    (should (equal (get-text-property 0 'help-echo cell) prompt))
    (should (equal (ai-code-session--prompt-summary
                    "Use a sub-agent for this task.\n\nGoal:\nFix the cache\nScope:\nFile: a.el")
                   "Fix the cache"))
    (should (equal (ai-code-session--prompt-summary
                    "Explain this text\nUse a sub-agent for this task.\n\n")
                   "Explain this text"))))

(ert-deftest ai-code-test-session-note-prompt-keeps-bounded-copy ()
  "Recording a prompt keeps at most a bounded prefix of it."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (generate-new-buffer " *codex[prompt]*")))
     (unwind-protect
         (progn
           (ai-code-session-register :buffer buffer :backend "codex")
           (ai-code-session-note-prompt buffer (make-string 5000 ?x))
           (should (= (length (plist-get (ai-code-session-metadata
                                          (ai-code-session-get buffer))
                                         :last-prompt))
                      ai-code-session--prompt-max-chars)))
       (kill-buffer buffer)))))

(ert-deftest ai-code-test-session-diff-shortstat-parsing ()
  "Insertions and deletions are read from git's shortstat line."
  (should (equal (ai-code-session--parse-shortstat
                  " 3 files changed, 120 insertions(+), 34 deletions(-)")
                 '(120 . 34)))
  (should (equal (ai-code-session--parse-shortstat " 1 file changed, 2 insertions(+)")
                 '(2 . 0)))
  (should (equal (ai-code-session--parse-shortstat " 1 file changed, 5 deletions(-)")
                 '(0 . 5)))
  (should-not (ai-code-session--parse-shortstat nil)))

(ert-deftest ai-code-test-session-dashboard-entry-shows-since-changes-and-prompt ()
  "The dashboard shows time in state, change size, and the last prompt."
  (ai-code-test-session--with-clean-registry
   (let ((buffer (generate-new-buffer " *codex[columns]*"))
         (now (float-time))
         (prompt (concat "Goal:\n" (make-string 100 ?y) "\n\nScope:\nFile: a.el")))
     (unwind-protect
         (let* ((session (ai-code-session-register
                          :buffer buffer :backend "codex"
                          :metadata (list :status "running" :attention 'done
                                          :attention-since (- now 180)
                                          :dirty-count 3 :insertions 120 :deletions 34
                                          :last-prompt prompt)))
                (row (cadr (ai-code-session-dashboard--entry session)))
                (prompt-cell (aref row 9)))
           (should (equal (aref row 7) "3m"))
           (should (equal (aref row 8) "3 files +120 −34"))
           (should (= (string-width prompt-cell) ai-code-session-dashboard--prompt-width))
           (should (string-suffix-p "…" prompt-cell))
           (should (string-match-p "Scope:" (get-text-property 0 'help-echo prompt-cell))))
       (kill-buffer buffer)))))

(ert-deftest ai-code-test-session-dashboard-since-and-changes-formats ()
  "Since follows the current state; Changes says clean when nothing changed."
  (let ((now (float-time)))
    (should (equal (ai-code-session-dashboard--since
                    (list :working t :working-since (- now 45)) now)
                   "45s"))
    (should (equal (ai-code-session-dashboard--since
                    (list :quiet-since (- now 7200)) now)
                   "2h"))
    (should (equal (ai-code-session-dashboard--since (list :status "stopped") now) ""))
    (should (equal (ai-code-session-dashboard--changes (list :dirty-count 0)) "clean"))
    (should (equal (ai-code-session-dashboard--changes (list :dirty-count 2)) "2 files"))))

(ert-deftest ai-code-test-session-dashboard-toggles-bottom-window ()
  "The dashboard opens in a full-width bottom window and toggles closed."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (unwind-protect
         (progn
           (ai-code-session-dashboard)
           (let ((window (get-buffer-window ai-code-session-dashboard-buffer-name)))
             (should window)
             (should (ai-code-test-session--full-width-p window))
             (should (ai-code-test-session--bottom-window-p window))
             (should-not (window-parameter window 'window-side))
             (should (eq (selected-window) window))
             ;; The key hint lives in the mode line only.
             (should-not (string-match-p
                          (regexp-quote ai-code-session-dashboard-shortcuts-hint)
                          (with-current-buffer (window-buffer window)
                            (buffer-string)))))
           (ai-code-session-dashboard)
           (should-not (get-buffer-window ai-code-session-dashboard-buffer-name)))
       (when (get-buffer ai-code-session-dashboard-buffer-name)
         (kill-buffer ai-code-session-dashboard-buffer-name))))))

(ert-deftest ai-code-test-session-dashboard-renders-mvp-columns ()
  "Dashboard should render the MVP session information."
  (ai-code-test-session--with-clean-registry
   (let ((session-buffer (get-buffer-create "*codex[demo]*"))
         (repo-root (make-temp-file "ai-code-dashboard-demo-" t))
         dashboard-buffer)
     (unwind-protect
         (progn
           (ai-code-session-register
            :buffer session-buffer
            :backend "codex"
            :repo-root repo-root
            :task-file "/tmp/demo-repo/.ai.code.files/task_x.org"
            :metadata '(:branch "feature/x" :status "running" :dirty-count 3))
           (cl-letf (((symbol-function 'get-buffer-process)
                      (lambda (_buffer) 'mock-process))
                     ((symbol-function 'process-live-p)
                      (lambda (_process) t))
                     ((symbol-function 'magit-get-current-branch)
                      (lambda () "feature/x"))
                     ((symbol-function 'magit-git-lines)
                      (lambda (&rest _args) '("a" "b" "c")))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (buffer &rest _args)
                        (setq dashboard-buffer buffer)
                        (get-buffer-window buffer))))
            (ai-code-session-dashboard))
            (with-current-buffer dashboard-buffer
              (should (derived-mode-p 'ai-code-session-dashboard-mode))
              (should (equal (length tabulated-list-entries) 1))
              (should
               (equal
                (substring-no-properties
                 (cadr (buffer-local-value 'mode-line-format
                                           dashboard-buffer)))
                ai-code-session-dashboard-shortcuts-hint))
              (let ((entry (cadar tabulated-list-entries)))
                (should (equal (aref entry 1)
                               (file-name-nondirectory
                                (directory-file-name repo-root))))
               (should (equal (aref entry 2) "task_x.org"))
               (should (equal (aref entry 3) "Codex"))
               (should (equal (aref entry 5) "feature/x"))
               (should (equal (aref entry 6) "idle"))
               (should (equal (aref entry 8) "3 files")))))
       (when (buffer-live-p session-buffer)
         (kill-buffer session-buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))
       (when (buffer-live-p dashboard-buffer)
         (kill-buffer dashboard-buffer))))))

(ert-deftest ai-code-test-session-dashboard-visit-switches-to-session-buffer ()
  "RET selects a visible session window without redisplaying it."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((tab-bar-mode nil)
           (session-buffer (generate-new-buffer " *dashboard-visit*")))
       (unwind-protect
           (let ((session-window (split-window-right)))
             (set-window-buffer session-window session-buffer)
             (ai-code-session-register :buffer session-buffer :backend "codex")
             (ai-code-session-dashboard)
             (ai-code-test-session-dashboard-goto-first-entry)
             (cl-letf (((symbol-function 'pop-to-buffer)
                        (lambda (&rest _) (ert-fail "RET must not redisplay"))))
               (ai-code-session-dashboard-visit))
             (should (eq (selected-window) session-window))
             (should (eq (current-buffer) session-buffer)))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer session-buffer))))))

(defmacro ai-code-test-session--with-tabs (&rest body)
  "Run BODY with isolated tabs and a registered session buffer."
  (declare (indent 0) (debug t))
  `(ai-code-test-session--with-clean-registry
    (save-window-excursion
      (let ((original-tabs (frame-parameter nil 'tabs))
            (tab-bar-mode t)
            (tab-bar-show nil)
            (tab-bar-tabs-function #'tab-bar-tabs)
            (tab-bar-new-tab-choice t)
            (session-buffer (generate-new-buffer " *dashboard-session*"))
            (editor-buffer (generate-new-buffer " *dashboard-editor*"))
            (source-buffer (generate-new-buffer " *dashboard-source*")))
        (unwind-protect
            (progn
              ;; Batch frames can carry window sizes that disagree with the
              ;; frame until a tab switch refits them; settle them first.
              (tab-bar-new-tab)
              (tab-bar-select-tab 1)
              (set-frame-parameter nil 'tabs nil)
              (delete-other-windows)
              (switch-to-buffer source-buffer)
              (ai-code-session-register :buffer session-buffer :backend "codex")
              ,@body)
          (set-frame-parameter nil 'tabs original-tabs)
          (dolist (buffer (list session-buffer editor-buffer source-buffer
                                (get-buffer ai-code-session-dashboard-buffer-name)))
            (when (buffer-live-p buffer)
              (kill-buffer buffer))))))))

(defun ai-code-test-session--window-layout ()
  "Return displayed buffers, geometry and dedication of the current windows."
  (mapcar (lambda (window)
            (list (window-buffer window) (window-edges window)
                  (window-dedicated-p window)
                  (window-parameter window 'window-side)))
          (window-list nil 'nomini (frame-first-window))))

(ert-deftest ai-code-test-session-dashboard-visit-restores-existing-tab ()
  "RET restores the session tab and preserves both tabs' window layouts."
  (ai-code-test-session--with-tabs
    (switch-to-buffer editor-buffer)
    (let ((session-window (split-window-right)))
      (set-window-buffer session-window session-buffer)
      (set-window-dedicated-p session-window t)
      (let ((session-layout (ai-code-test-session--window-layout)))
        (tab-bar-new-tab)
        (switch-to-buffer source-buffer)
        (ai-code-session-dashboard)
        (ai-code-test-session-dashboard-goto-first-entry)
        (let ((source-layout (ai-code-test-session--window-layout))
              ;; A general buffer rule must not override tab navigation.
              (display-buffer-alist '(("." display-buffer-same-window))))
          (ai-code-session-dashboard-visit)
          (should (eq (current-buffer) session-buffer))
          (should (eq (selected-window) session-window))
          (should (= (length (tab-bar-tabs)) 2))
          (should (equal (ai-code-test-session--window-layout) session-layout))
          (tab-bar-select-tab 2)
          (should (equal (ai-code-test-session--window-layout) source-layout)))))))

(ert-deftest ai-code-test-session-dashboard-visit-prefers-current-tab ()
  "If several tabs show the session, RET stays in the current tab."
  (ai-code-test-session--with-tabs
    (switch-to-buffer session-buffer)
    (tab-bar-new-tab)
    (switch-to-buffer session-buffer)
    (set-window-buffer (split-window-right) editor-buffer)
    (ai-code-session-dashboard)
    (ai-code-test-session-dashboard-goto-first-entry)
    (let ((layout (ai-code-test-session--window-layout)))
      (ai-code-session-dashboard-visit)
      (should (eq (current-buffer) session-buffer))
      (should (= (length (tab-bar-tabs)) 2))
      (should (eq (car (nth 1 (tab-bar-tabs))) 'current-tab))
      (should (equal (ai-code-test-session--window-layout) layout)))))

(ert-deftest ai-code-test-session-dashboard-visit-searches-selected-frame-first ()
  "A session shown in the selected frame must not be looked up in other frames.
`frame-list' order is unspecified, so searching all frames could select
another frame's tab first."
  (ai-code-test-session--with-tabs
    (switch-to-buffer session-buffer)
    (ai-code-session-dashboard)
    (ai-code-test-session-dashboard-goto-first-entry)
    (let* ((original (symbol-function 'tab-bar-get-buffer-tab))
           scopes)
      (cl-letf (((symbol-function 'tab-bar-get-buffer-tab)
                 (lambda (buffer &optional all-frames &rest args)
                   (push all-frames scopes)
                   (apply original buffer all-frames args))))
        (ai-code-session-dashboard-visit))
      (should (eq (current-buffer) session-buffer))
      ;; A visible target is selected directly, without looking up tabs.
      (should-not scopes))))

(ert-deftest ai-code-test-session-dashboard-visit-does-not-create-missing-tab ()
  "With no existing AI window, RET opens a side window without creating a tab."
  (ai-code-test-session--with-tabs
    (set-window-buffer (split-window-right) editor-buffer)
    (ai-code-session-dashboard)
    ;; Initial open places point directly on the first session row, not the header.
    (should (tabulated-list-get-id))
    (let ((count (length (tab-bar-tabs))))
      (ai-code-session-dashboard-visit)
      (should (eq (current-buffer) session-buffer))
      (should (= (length (tab-bar-tabs)) count))
      (should (get-buffer-window source-buffer))
      (should (get-buffer-window editor-buffer)))))

(ert-deftest ai-code-test-session-dashboard-visit-reuses-anchor-and-opens-task ()
  "A hidden session reuses its agent window and opens its task in the editor."
  (ai-code-test-session--with-tabs
    (let ((target (generate-new-buffer " *dashboard-hidden-target*"))
          (task (make-temp-file "ai-code-dashboard-task-" nil ".org"))
          (root (ai-code-session--normalize-directory temporary-file-directory))
          (window-sides-slots '(nil nil nil nil)))
      (unwind-protect
          (let* ((editor (selected-window))
                 (anchor (display-buffer-in-side-window
                          session-buffer '((side . right) (slot . 0))))
                 (target-session (ai-code-session-register
                                  :buffer target :backend "claude" :repo-root root
                                  :task-file task)))
            (ai-code-session-register :buffer session-buffer :repo-root root)
            (with-selected-window anchor
              (ai-code-cycle-session-dashboard))
            (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name))
                  (count (length (tab-bar-tabs))))
              (select-window panel)
              (let ((layout (ai-code-test-session--window-layout)))
                (cl-letf (((symbol-function 'ai-code-session-dashboard--session-at-point)
                           (lambda () target-session))
                          ((symbol-function 'pop-to-buffer)
                           (lambda (&rest _) (ert-fail "RET must not redisplay"))))
                  (ai-code-session-dashboard-visit))
                (should (eq (selected-window) anchor))
                (should (eq (window-buffer anchor) target))
                (should (equal (buffer-file-name (window-buffer editor)) task))
                (should (window-live-p panel))
                (should (= count (length (tab-bar-tabs))))
                (should (equal (mapcar #'cdr (ai-code-test-session--window-layout))
                               (mapcar #'cdr layout))))))
        (when-let* ((buffer (find-buffer-visiting task)))
          (kill-buffer buffer))
        (delete-file task)
        (kill-buffer target)))))

(ert-deftest ai-code-test-session-dashboard-visit-prefers-existing-other-tab-and-task ()
  "A session in another tab wins over reusing the current agent window."
  (ai-code-test-session--with-tabs
    (let ((other (generate-new-buffer " *dashboard-current-agent*"))
          (task (make-temp-file "ai-code-dashboard-tab-task-" nil ".org")))
      (unwind-protect
          (progn
            (switch-to-buffer editor-buffer)
            (let ((target-window (split-window-right))
                  (target-session (ai-code-session-register
                                   :buffer session-buffer :task-file task)))
              (set-window-buffer target-window session-buffer)
              (let ((geometry (mapcar #'cdr (ai-code-test-session--window-layout))))
                (tab-bar-new-tab)
                (switch-to-buffer source-buffer)
                (let ((anchor (split-window-right)))
                  (set-window-buffer anchor other)
                  (ai-code-session-register :buffer other :backend "claude")
                  (ai-code-session-dashboard)
                  (let ((source-layout (ai-code-test-session--window-layout)))
                    (cl-letf (((symbol-function 'ai-code-session-dashboard--session-at-point)
                               (lambda () target-session)))
                      (ai-code-session-dashboard-visit))
                    (should (eq (current-buffer) session-buffer))
                    (should (= 2 (length (tab-bar-tabs))))
                    (should (get-buffer-window (find-buffer-visiting task)))
                    (should (equal geometry
                                   (mapcar #'cdr (ai-code-test-session--window-layout))))
                    (tab-bar-select-tab 2)
                    (should (equal source-layout
                                   (ai-code-test-session--window-layout))))))))
        (when-let* ((buffer (find-buffer-visiting task)))
          (kill-buffer buffer))
        (delete-file task)
        (kill-buffer other)))))

(ert-deftest ai-code-test-session-dashboard-refresh-preserves-selected-entry ()
  "Refreshing should keep point on the selected dashboard entry."
  (ai-code-test-session--with-clean-registry
   (let ((session-buffer (get-buffer-create "*codex[refresh-point]*"))
         (repo-root (make-temp-file "ai-code-dashboard-refresh-point-" t))
         dashboard-buffer
         session-id)
     (unwind-protect
         (progn
           (setq session-id
                 (ai-code-session-id
                  (ai-code-session-register
                   :buffer session-buffer
                   :backend "codex"
                   :repo-root repo-root
                   :metadata '(:status "running" :dirty-count 0))))
           (cl-letf (((symbol-function 'get-buffer-process)
                      (lambda (_buffer) 'mock-process))
                     ((symbol-function 'process-live-p)
                      (lambda (_process) t))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (buffer &rest _args)
                        (setq dashboard-buffer buffer)
                        (get-buffer-window buffer))))
             (ai-code-session-dashboard)
             (with-current-buffer dashboard-buffer
               (ai-code-test-session-dashboard-goto-first-entry)
               (ai-code-session-dashboard-refresh)
               (should (equal (tabulated-list-get-id) session-id)))))
       (when (buffer-live-p session-buffer)
         (kill-buffer session-buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))
       (when (buffer-live-p dashboard-buffer)
         (kill-buffer dashboard-buffer))))))

(ert-deftest ai-code-test-session-dashboard-open-diff-uses-magit-status-setup-buffer ()
  "D should open Magit status setup for the session repository."
  (ai-code-test-session--with-clean-registry
   (let ((session-buffer (get-buffer-create "*codex[diff]*"))
         ;; Resolve the temporary directory, because the dashboard reports the
         ;; repository root canonicalized and /var is a symlink on macOS.
         (repo-root (file-truename (make-temp-file "ai-code-dashboard-diff-" t)))
         dashboard-buffer
         opened-repo)
     (unwind-protect
         (progn
           (ai-code-session-register
            :buffer session-buffer
            :backend "codex"
            :repo-root repo-root
            :metadata '(:status "running" :dirty-count 0))
           (cl-letf (((symbol-function 'get-buffer-process)
                      (lambda (_buffer) 'mock-process))
                     ((symbol-function 'process-live-p)
                      (lambda (_process) t))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (buffer &rest _args)
                        (setq dashboard-buffer buffer)
                        (get-buffer-window buffer)))
                     ((symbol-function 'magit-status)
                      (lambda (&rest _args)
                        (ert-fail
                         "Dashboard should avoid interactive `magit-status'")))
                     ((symbol-function 'magit-status-setup-buffer)
                      (lambda (directory &rest _args)
                        (setq opened-repo directory))))
             (ai-code-session-dashboard)
             (with-current-buffer dashboard-buffer
                (ai-code-test-session-dashboard-goto-first-entry)
                (ai-code-session-dashboard-open-diff))
             (should (equal opened-repo
                            (file-name-as-directory repo-root)))))
       (when (buffer-live-p session-buffer)
         (kill-buffer session-buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))
       (when (buffer-live-p dashboard-buffer)
         (kill-buffer dashboard-buffer))))))

(ert-deftest ai-code-test-session-dashboard-kill-session-veto-keeps-live-buffer ()
  "A refused buffer kill must not terminate or unregister the session."
  (ai-code-test-session--with-clean-registry
   (let ((session-buffer (get-buffer-create "*codex[kill-live-buffer]*"))
         (repo-root (make-temp-file "ai-code-dashboard-kill-live-buffer-" t))
         dashboard-buffer
         process)
     (unwind-protect
         (progn
           (setq process (start-process "ai-code-dashboard-kill-live-buffer"
                                        session-buffer
                                        "sleep"
                                        "60"))
           (set-process-query-on-exit-flag process nil)
           (ai-code-session-register
            :buffer session-buffer
            :backend "codex"
            :repo-root repo-root
            :metadata '(:status "running" :dirty-count 0))
           (cl-letf (((symbol-function 'y-or-n-p)
                      (lambda (&rest _args) t))
                     ((symbol-function 'kill-buffer)
                      (lambda (&rest _args) nil))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (buffer &rest _args)
                        (setq dashboard-buffer buffer)
                        (get-buffer-window buffer))))
             (ai-code-session-dashboard)
             (with-current-buffer dashboard-buffer
               (ai-code-test-session-dashboard-goto-first-entry)
               (should-error (ai-code-session-dashboard-kill-session)
                             :type 'user-error))
             (should (buffer-live-p session-buffer))
             (should (ai-code-session-get session-buffer))
             (should (process-live-p process))))
       (when (and process (process-live-p process))
         (delete-process process))
       (when (buffer-live-p session-buffer)
         (kill-buffer session-buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))
       (when (buffer-live-p dashboard-buffer)
         (kill-buffer dashboard-buffer))))))

(ert-deftest ai-code-test-session-dashboard-kill-session-removes-registry-entry ()
  "Killing a running dashboard session should unregister it."
  (ai-code-test-session--with-clean-registry
   (let ((session-buffer (get-buffer-create "*codex[kill]*"))
         (repo-root (make-temp-file "ai-code-dashboard-kill-" t))
         dashboard-buffer
         process)
     (unwind-protect
         (progn
           (setq process (start-process "ai-code-dashboard-kill" session-buffer
                                        "sleep" "60"))
           (set-process-query-on-exit-flag process nil)
           (ai-code-session-register
            :buffer session-buffer
            :backend "codex"
            :repo-root repo-root
            :metadata '(:status "running" :dirty-count 0))
           (cl-letf (((symbol-function 'y-or-n-p)
                      (lambda (&rest _args) t))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (buffer &rest _args)
                        (setq dashboard-buffer buffer)
                        (get-buffer-window buffer))))
             (ai-code-session-dashboard)
             (with-current-buffer dashboard-buffer
                (ai-code-test-session-dashboard-goto-first-entry)
                (ai-code-session-dashboard-kill-session))
             (should-not (ai-code-session-list))
             (should-not (buffer-live-p session-buffer))
             (should-not (process-live-p process))))
       (when (and process (process-live-p process))
         (delete-process process))
       (when (buffer-live-p session-buffer)
         (kill-buffer session-buffer))
       (when (file-directory-p repo-root)
         (delete-directory repo-root t))
       (when (buffer-live-p dashboard-buffer)
         (kill-buffer dashboard-buffer))))))


(ert-deftest ai-code-test-session-dashboard-scope-cycle ()
  (let ((workspace '(:project "/tmp/" :workspace "/tmp/" :branch "main"))
        (project-only '(:project "/tmp/")))
    (should (equal '(project global)
                   (ai-code-session-dashboard--available-scopes workspace)))
    (should (eq 'project (ai-code-session-dashboard--next-scope 'hidden workspace)))
    (should (eq 'global (ai-code-session-dashboard--next-scope 'project workspace)))
    (should (eq 'hidden (ai-code-session-dashboard--next-scope 'global workspace)))
    (should (eq 'project (ai-code-session-dashboard--next-scope 'hidden project-only)))
    (should (eq 'global (ai-code-session-dashboard--next-scope 'project project-only)))
    (should (eq 'global (ai-code-session-dashboard--next-scope 'hidden nil)))
    (should (eq 'hidden (ai-code-session-dashboard--next-scope 'global nil)))))

(defun ai-code-test-session--require-utils ()
  "Load `ai-code-utils', falling back to `test/stubs' when Magit is absent."
  (unless (featurep 'ai-code-utils)
    (let* ((repo-file (locate-library "ai-code-session"))
           (stubs-dir (and repo-file
                           (expand-file-name "test/stubs"
                                             (file-name-directory repo-file))))
           (load-path (if (and (not (locate-library "magit"))
                               stubs-dir
                               (file-directory-p stubs-dir))
                          (append load-path (list stubs-dir))
                        load-path)))
      (require 'ai-code-utils))))

(ert-deftest ai-code-test-session-dashboard-cycle-from-bound-task-and-code ()
  "Continue the cycle from a bound task to code in the main checkout."
  (ai-code-test-session--require-utils)
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((repo (ai-code-session--normalize-directory "/tmp/project/"))
           (wt (ai-code-session--normalize-directory "/tmp/project-wt/"))
           (task-buffer (generate-new-buffer " *dashboard-task-source*"))
           (code-buffer (generate-new-buffer " *dashboard-code-source*"))
           (transient-current-prefix nil))
       (unwind-protect
           (cl-letf (((symbol-function 'ai-code--git-root)
                      (lambda (&rest _) repo))
                     ((symbol-function 'ai-code-session--project-root)
                      (lambda (_) repo))
                     ((symbol-function 'ai-code-session--branch)
                      (lambda (_) (ert-fail "Dashboard context queried Git branch")))
                     ((symbol-function 'ai-code-session-refresh)
                      (lambda () nil)))
             (with-current-buffer task-buffer
               (org-mode)
               (setq buffer-file-name (expand-file-name ".ai.code.files/task.org" repo))
               (ai-code--set-session-project-root wt))
             (switch-to-buffer task-buffer)
             (ai-code-cycle-session-dashboard)
             (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
               (should panel)
               (with-current-buffer (window-buffer panel)
                 (should (eq ai-code-session-dashboard--scope 'project))
                 (should (equal (plist-get ai-code-session-dashboard--context-data
                                           :workspace) wt))
                 (should-not (plist-member ai-code-session-dashboard--context-data :task)))
               (switch-to-buffer code-buffer)
               (ai-code-cycle-session-dashboard)
               (with-current-buffer (window-buffer panel)
                 (should (eq ai-code-session-dashboard--scope 'global)))
               (switch-to-buffer task-buffer)
               (ai-code-cycle-session-dashboard)
               (should-not (get-buffer-window ai-code-session-dashboard-buffer-name))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (mapc #'kill-buffer (list task-buffer code-buffer)))))))

(ert-deftest ai-code-test-session-dashboard-scope-filter-and-columns ()
  (let* ((repo "/tmp/project/")
         (wt "/tmp/project-wt/")
         (task "/tmp/project/.ai.code.files/task.org")
         (ctx (list :project repo :workspace wt :branch "feat"))
         (a (make-ai-code-session :repo-root wt :task-file task
                                  :metadata '(:branch "feat")))
         (b (make-ai-code-session :repo-root wt :metadata '(:branch "feat")))
         (c (make-ai-code-session :repo-root repo :metadata '(:branch "main")))
         (d (make-ai-code-session :repo-root "/tmp/other/" :task-file task)))
    (cl-letf (((symbol-function 'ai-code-session--project-root)
               (lambda (dir)
                 (if (member dir (list repo wt)) repo dir))))
      (should (ai-code-session-dashboard--matches-p a 'project ctx))
      (should (ai-code-session-dashboard--matches-p b 'project ctx))
      (should (ai-code-session-dashboard--matches-p c 'project ctx))
      (should-not (ai-code-session-dashboard--matches-p d 'project ctx))
      (should (ai-code-session-dashboard--matches-p d 'global nil)))
    (should (equal (mapcar #'car (append ai-code-session-dashboard--columns nil))
                   '("Session" "Repo" "Task file" "Backend" "Label"
                     "Branch" "Status" "Since" "Changes" "Last prompt")))
    (should (equal (ai-code-session-dashboard--column-indices 'project)
                   '(0 3 4 5 2 6 7)))
    (should (equal (ai-code-session-dashboard--select-columns
                    ai-code-session-dashboard--columns 'global)
                   ai-code-session-dashboard--columns))))

(ert-deftest ai-code-test-session-dashboard-cycle-keeps-editor-focus ()
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((editor (selected-window))
            (root "/tmp/project/")
            (task "/tmp/project/.ai.code.files/task.org")
            (session-buffer (generate-new-buffer " *dashboard-cycle-session*"))
            (session-window (split-window-right)))
       (unwind-protect
           (progn
             (set-window-buffer session-window session-buffer)
             (let* ((session (ai-code-session-register :buffer session-buffer
                                                       :repo-root root
                                                       :task-file task))
                    (norm-root (ai-code-session-repo-root session)))
               (cl-letf (((symbol-function 'ai-code-session-dashboard--context)
                          (lambda (_buffer)
                            (list :project norm-root :workspace norm-root
                                  :branch "main")))
                         ((symbol-function 'ai-code-session-refresh)
                          #'ai-code-session-list))
                 (dolist (step '((project . "Session dashboard [Project]")
                                 (global . "Session dashboard [All]")))
                   (ai-code-cycle-session-dashboard)
                   (let ((window (get-buffer-window ai-code-session-dashboard-buffer-name)))
                     (should window)
                     (should (eq editor (selected-window)))
                     (should (ai-code-test-session--full-width-p window))
                     (should (ai-code-test-session--bottom-window-p window))
                     (should-not (window-parameter window 'window-side))
                     (should (window-live-p session-window))
                     (should (eq (car step)
                                 (buffer-local-value 'ai-code-session-dashboard--scope
                                                     (window-buffer window))))
                     (with-current-buffer (window-buffer window)
                       (should (equal (tabulated-list-get-id (window-point window))
                                      (ai-code-session-id session)))
                       (should (= (overlay-start hl-line-overlay)
                                  (save-excursion
                                    (goto-char (window-point window))
                                    (line-beginning-position)))))
                     (should (equal (cdr step)
                                    (ai-code-session-dashboard-description)))))
                 (ai-code-cycle-session-dashboard)
                 (should-not (get-buffer-window ai-code-session-dashboard-buffer-name))
                 (should (equal "Session dashboard [Hidden]"
                                (ai-code-session-dashboard-description))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer session-buffer))))))


(ert-deftest ai-code-test-session-dashboard-key-and-scrollable-header ()
  (with-temp-buffer
    (ai-code-session-dashboard-mode)
    (should (eq (lookup-key (current-local-map) (kbd "Z"))
                #'ai-code-cycle-session-dashboard))
    (should-not tabulated-list-use-header-line)
    (should-not header-line-format)
    (should truncate-lines)
    (let ((tabulated-list-entries nil))
      (tabulated-list-print)
      (should (string-match-p "Last prompt" (buffer-string))))))

(ert-deftest ai-code-test-session-dashboard-highlights-session-row ()
  "Highlight the current entry, not the in-buffer header or empty space."
  (with-temp-buffer
    (ai-code-session-dashboard-mode)
    (let ((row (make-vector (length tabulated-list-format) "value")))
      (setq tabulated-list-entries (list (list "one" row) (list "two" row)))
      (tabulated-list-print)
      (should hl-line-mode)
      (ai-code-test-session-dashboard-goto-first-entry)
      (hl-line-highlight)
      (should (= (overlay-start hl-line-overlay) (line-beginning-position)))
      (should (= (overlay-end hl-line-overlay) (line-beginning-position 2)))
      (forward-line 1)
      (hl-line-highlight)
      (should (= (overlay-start hl-line-overlay) (line-beginning-position)))
      (should (= (overlay-end hl-line-overlay) (line-beginning-position 2)))
      (goto-char (point-min))
      (should-not (tabulated-list-get-id))
      (hl-line-highlight)
      (should (= (overlay-start hl-line-overlay) (overlay-end hl-line-overlay)))
      (goto-char (point-max))
      (hl-line-highlight)
      (should (= (overlay-start hl-line-overlay) (overlay-end hl-line-overlay))))))

(ert-deftest ai-code-test-session-dashboard-shift-navigation-visits-adjacent-row ()
  "Shift arrows switch sessions across multiple rows while keeping panel focus."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((tab-bar-mode nil)
           (root (ai-code-session--normalize-directory temporary-file-directory))
           (buffers (list (generate-new-buffer " *shift-nav-1*")
                          (generate-new-buffer " *shift-nav-2*")
                          (generate-new-buffer " *shift-nav-3*"))))
       (unwind-protect
           (let ((session-window (split-window-right)))
             (dolist (buf buffers)
               (ai-code-session-register :buffer buf :backend "codex"
                                         :repo-root root))
             (set-window-buffer session-window (car (last buffers)))
             (cl-letf (((symbol-function 'ai-code-session-refresh)
                        #'ai-code-session-list))
               (ai-code-session-dashboard))
             (let* ((panel (get-buffer-window ai-code-session-dashboard-buffer-name))
                    (ordered (mapcar #'car tabulated-list-entries))
                    (buf-for (lambda (id)
                               (ai-code-session-buffer (ai-code-session-get id)))))
               (should (= (length ordered) 3))
               (should (eq (selected-window) panel))
               (ai-code-test-session-dashboard-goto-first-entry)
               ;; Top boundary: keep point and current session window unchanged.
               (let ((start (point))
                     (shown (window-buffer session-window)))
                 (call-interactively (lookup-key (current-local-map) (kbd "<S-up>")))
                 (should (= (point) start))
                 (should (eq (selected-window) panel))
                 (should (eq (window-buffer session-window) shown)))
               ;; Step down twice consecutively without losing dashboard focus.
               (call-interactively (lookup-key (current-local-map) (kbd "<S-down>")))
               (should (eq (selected-window) panel))
               (should (equal (tabulated-list-get-id) (nth 1 ordered)))
               (should (eq (window-buffer session-window)
                           (funcall buf-for (nth 1 ordered))))
               (should (= (overlay-start hl-line-overlay) (line-beginning-position)))
               (call-interactively (lookup-key (current-local-map) (kbd "<S-down>")))
               (should (eq (selected-window) panel))
               (should (equal (tabulated-list-get-id) (nth 2 ordered)))
               (should (eq (window-buffer session-window)
                           (funcall buf-for (nth 2 ordered))))
               ;; Bottom boundary: keep point and current session window unchanged.
               (let ((start (point)))
                 (call-interactively (lookup-key (current-local-map) (kbd "<S-down>")))
                 (should (= (point) start))
                 (should (eq (selected-window) panel))
                 (should (eq (window-buffer session-window)
                             (funcall buf-for (nth 2 ordered)))))
               ;; Step back up while still inside the dashboard.
               (call-interactively (lookup-key (current-local-map) (kbd "<S-up>")))
               (should (eq (selected-window) panel))
               (should (equal (tabulated-list-get-id) (nth 1 ordered)))
               (should (eq (window-buffer session-window)
                           (funcall buf-for (nth 1 ordered))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (mapc #'kill-buffer buffers))))))

(ert-deftest ai-code-test-session-dashboard-shift-navigation-keeps-panel-across-tabs ()
  "Shift arrows keep the dashboard open and focused when switching tabs."
  (ai-code-test-session--with-tabs
    (let ((second-session (generate-new-buffer " *dashboard-tab2-session*"))
          (root (ai-code-session--normalize-directory temporary-file-directory)))
      (unwind-protect
          (progn
            (ai-code-session-register :buffer session-buffer :backend "codex"
                                      :repo-root root)
            (switch-to-buffer session-buffer)
            (tab-bar-new-tab)
            (switch-to-buffer second-session)
            (ai-code-session-register :buffer second-session :backend "claude"
                                      :repo-root root)
            (cl-letf (((symbol-function 'ai-code-session-refresh)
                       #'ai-code-session-list))
              (ai-code-session-dashboard))
            (let ((first-id (ai-code-session-id
                             (ai-code-session-get session-buffer)))
                  (second-id (ai-code-session-id
                              (ai-code-session-get second-session))))
              (ai-code-test-session-dashboard-goto-first-entry)
              (should (equal (tabulated-list-get-id) second-id))
              ;; Move to the session in tab 1: panel stays open and focused.
              (call-interactively (lookup-key (current-local-map) (kbd "<S-down>")))
              (should (get-buffer-window session-buffer))
              (should (eq (current-buffer)
                          (get-buffer ai-code-session-dashboard-buffer-name)))
              (should (equal (tabulated-list-get-id) first-id))
              ;; Move back to the session in tab 2: panel point updates to second-id.
              (call-interactively (lookup-key (current-local-map) (kbd "<S-up>")))
              (should (get-buffer-window second-session))
              (should (eq (current-buffer)
                          (get-buffer ai-code-session-dashboard-buffer-name)))
              (should (equal (tabulated-list-get-id) second-id))))
        (kill-buffer second-session)))))

(ert-deftest ai-code-test-session-dashboard-double-click-visits-clicked-row ()
  "Double-click visits session rows, preserves header sort, and exits Evil visual."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((tab-bar-mode nil)
            (root (ai-code-session--normalize-directory temporary-file-directory))
            (sess1 (generate-new-buffer " *dbl-click-1*"))
            (sess2 (generate-new-buffer " *dbl-click-2*"))
            (sess-win (split-window-right)))
       (unwind-protect
           (progn
             (ai-code-session-register :buffer sess1 :backend "codex" :repo-root root)
             (ai-code-session-register :buffer sess2 :backend "claude" :repo-root root)
             (set-window-buffer sess-win sess2)
             (cl-letf (((symbol-function 'ai-code-session-refresh)
                        #'ai-code-session-list))
               (ai-code-session-dashboard))
             (let* ((panel (get-buffer-window ai-code-session-dashboard-buffer-name))
                    (dash-buf (window-buffer panel)))
               ;; 1. Fast double-click on a sortable column header reverses sort.
               (let* ((hdr-pt 4)
                      (posn (list panel hdr-pt (cons 4 0) 0 nil hdr-pt nil nil (cons 4 0) nil))
                      (ev-down1 (list 'down-mouse-1 posn 1))
                      (ev-up1   (list 'mouse-1 posn 1))
                      (ev-down2 (list 'double-down-mouse-1 posn 2))
                      (ev-up2   (list 'double-mouse-1 posn 2)))
                 (execute-kbd-macro (vector ev-down1 ev-up1))
                 (should (equal (buffer-local-value 'tabulated-list-sort-key dash-buf)
                                '("Session")))
                 (execute-kbd-macro (vector ev-down2 ev-up2))
                 (should (equal (buffer-local-value 'tabulated-list-sort-key dash-buf)
                                '("Session" . t))))
               ;; 2. Double-clicking a row (with Evil if available) visits it and
               ;;    does not leave the dashboard stuck in Visual state.
               (let ((evil-loaded (require 'evil nil t))
                     (evil-mode-buffers (and (boundp 'evil-mode-buffers)
                                             evil-mode-buffers)))
                 (when evil-loaded
                   (with-current-buffer dash-buf
                     (evil-local-mode 1)
                     (evil-normal-state)))
                 (let* ((target-pt (with-current-buffer dash-buf
                                     (goto-char (point-min))
                                     (forward-line 2)
                                     (+ (point) 3)))
                        (target-id (with-current-buffer dash-buf
                                     (save-excursion
                                       (goto-char target-pt)
                                       (tabulated-list-get-id))))
                        (target-buf (ai-code-session-buffer
                                     (ai-code-session-get target-id)))
                        (posn (list panel target-pt (cons 6 2) 0 nil
                                    target-pt nil nil (cons 6 2) nil))
                        (ev-down1 (list 'down-mouse-1 posn 1))
                        (ev-up1   (list 'mouse-1 posn 1))
                        (ev-down2 (list 'double-down-mouse-1 posn 2))
                        (ev-up2   (list 'double-mouse-1 posn 2)))
                   (select-window (frame-first-window))
                   (execute-kbd-macro (vector ev-down1 ev-up1 ev-down2 ev-up2))
                   (should (eq (selected-window) sess-win))
                   (should (eq (window-buffer sess-win) target-buf))
                   (with-current-buffer dash-buf
                     (should-not mark-active)
                     (when evil-loaded
                       (should (eq evil-state 'normal))
                       (should (eq (key-binding (kbd "RET"))
                                   #'ai-code-session-dashboard-visit))
                       (should (eq (key-binding (kbd "k"))
                                   #'ai-code-session-dashboard-kill-session)))))
                 ;; 3. Non-session lines are ignored without visiting.
                 (with-current-buffer dash-buf
                   (let ((visits 0))
                     (cl-letf (((symbol-function 'mouse-set-point)
                                (lambda (_event) (goto-char (point-max))))
                               ((symbol-function 'ai-code-session-dashboard-visit)
                                (lambda (&rest _) (cl-incf visits))))
                       (ai-code-session-dashboard-mouse-visit 'mock-event)
                       (should (zerop visits))))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer sess1)
         (kill-buffer sess2))))))

(ert-deftest ai-code-test-session-dashboard-cycle-from-panel ()
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (save-current-buffer
       (delete-other-windows)
       (let ((session (generate-new-buffer " *dashboard-anchor*"))
             (stale-origin (generate-new-buffer " *dashboard-stale-transient*"))
             (transient-current-prefix nil)
             (root "/tmp/project/")
             (task "/tmp/project/task.org"))
         (unwind-protect
             (progn
               (set-window-buffer (selected-window) session)
               (set-buffer session)
               (ai-code-session-register :buffer session :repo-root root :task-file task)
               (cl-letf (((symbol-function 'ai-code-session-refresh)
                          (lambda () nil)))
                 (let ((transient--original-buffer stale-origin))
                   (ai-code-cycle-session-dashboard)
                   (select-window (get-buffer-window ai-code-session-dashboard-buffer-name))
                   (should (eq ai-code-session-dashboard--scope 'project))
                   (should (equal (plist-get ai-code-session-dashboard--context-data :workspace)
                                  (ai-code-session-repo-root
                                   (ai-code-session-get session))))
                   (should (equal (ai-code-session-task-file
                                   (ai-code-session-get session))
                                  (expand-file-name task)))
                   (call-interactively (lookup-key (current-local-map) (kbd "Z"))))
                 (should (eq ai-code-session-dashboard--scope 'global))
                 (call-interactively (lookup-key (current-local-map) (kbd "Z")))
                 (should (eq ai-code-session-dashboard--scope 'project))
                 (should (get-buffer-window ai-code-session-dashboard-buffer-name))
                 (should (get-buffer-window session))
                 (call-interactively (lookup-key (current-local-map) (kbd "q")))
                 (should-not (get-buffer-window ai-code-session-dashboard-buffer-name))))
           (when (get-buffer ai-code-session-dashboard-buffer-name)
             (kill-buffer ai-code-session-dashboard-buffer-name))
           (kill-buffer stale-origin)
           (kill-buffer session)))))))

(ert-deftest ai-code-test-session-dashboard-full-width-below-right-side-session ()
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((session (generate-new-buffer " *dashboard-side-session*"))
           (window-sides-slots '(nil nil nil nil)))
       (unwind-protect
           (let ((anchor (display-buffer-in-side-window
                          session '((side . right) (slot . 0)))))
             (ai-code-session-register :buffer session :repo-root "/tmp/project/")
             (with-selected-window anchor
               (cl-letf (((symbol-function 'ai-code-session-refresh)
                          (lambda () nil)))
                 (ai-code-cycle-session-dashboard)
                 (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
                   (should (ai-code-test-session--full-width-p panel))
                   (should (ai-code-test-session--bottom-window-p panel))
                   (should-not (window-parameter panel 'window-side))
                   (should (<= (nth 3 (window-edges anchor))
                               (nth 1 (window-edges panel))))
                   (should (eq (window-buffer anchor) session))
                   (should (eq (window-parameter panel 'ai-code-session-dashboard-anchor) anchor))
                   (should (eq (selected-window) anchor))
                   (ai-code-session-dashboard--hide panel)
                   (should (window-live-p anchor))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer session))))))

(ert-deftest ai-code-test-session-dashboard-shares-bottom-with-transient ()
  "The dashboard stacks full-width above an open bottom Transient menu."
  (save-window-excursion
    (delete-other-windows)
    (let ((menu (generate-new-buffer " *dashboard-transient-test*"))
          (panel (generate-new-buffer " *dashboard-transient-panel*"))
          (window-sides-vertical nil)
          (window-sides-slots '(nil nil nil nil))
          (transient--window nil)
          (transient-display-buffer-action
           '(display-buffer-in-side-window (side . bottom) (slot . 0))))
      (unwind-protect
          (progn
            (setq transient--window
                  (display-buffer-in-side-window menu '((side . bottom) (slot . 0))))
            (let ((dashboard (display-buffer
                              panel ai-code-session-dashboard--display-action)))
              (should-not (window-parameter dashboard 'window-side))
              (should (ai-code-test-session--full-width-p dashboard))
              (should (ai-code-test-session--full-width-p transient--window))
              (should (<= (nth 3 (window-edges dashboard))
                          (nth 1 (window-edges transient--window))))
              (should (eq (window-parameter transient--window 'window-side) 'bottom))
              (should (eq (window-buffer transient--window) menu))
              (should (eq (window-buffer dashboard) panel))
              (delete-window transient--window)
              (should (ai-code-test-session--full-width-p dashboard))
              (should (ai-code-test-session--bottom-window-p dashboard))))
        (kill-buffer panel)
        (kill-buffer menu)))))

(ert-deftest ai-code-test-session-dashboard-transient-can-open-after-panel ()
  "Opening the bottom Transient menu stacks it full-width below the dashboard."
  (save-window-excursion
    (delete-other-windows)
    (let ((menu (generate-new-buffer " *dashboard-transient-later*"))
          (panel (generate-new-buffer " *dashboard-panel-first*"))
          (session (generate-new-buffer " *dashboard-right-session*"))
          (window-sides-vertical nil)
          (window-sides-slots '(nil nil nil nil))
          (transient--window nil)
          (transient-display-buffer-action
           '(display-buffer-in-side-window (side . bottom))))
      (unwind-protect
          (let* ((_anchor (display-buffer-in-side-window
                           session '((side . right) (slot . 0))))
                 (dashboard (display-buffer
                             panel ai-code-session-dashboard--display-action)))
            (should (ai-code-test-session--full-width-p dashboard))
            (setq transient--window
                  (display-buffer menu transient-display-buffer-action))
            (should (eq (window-buffer dashboard) panel))
            (should (eq (window-buffer transient--window) menu))
            (should (eq (window-parameter transient--window 'window-side) 'bottom))
            (should (ai-code-test-session--full-width-p dashboard))
            (should (ai-code-test-session--full-width-p transient--window))
            (should (<= (nth 3 (window-edges dashboard))
                        (nth 1 (window-edges transient--window))))
            (delete-window transient--window)
            (should (ai-code-test-session--full-width-p dashboard))
            (should (ai-code-test-session--bottom-window-p dashboard)))
        (kill-buffer session)
        (kill-buffer panel)
        (kill-buffer menu)))))

(ert-deftest ai-code-test-session-dashboard-keeps-existing-bottom-window ()
  "Do not overwrite an unrelated bottom side window."
  (save-window-excursion
    (delete-other-windows)
    (let ((other (generate-new-buffer " *dashboard-bottom-other*"))
          (panel (generate-new-buffer " *dashboard-bottom-test*")))
      (unwind-protect
          (let ((bottom (display-buffer-in-side-window
                         other '((side . bottom) (slot . 0)))))
            (should-error (display-buffer
                           panel ai-code-session-dashboard--display-action)
                          :type 'user-error)
            (should (eq (window-buffer bottom) other))
            (should-not (get-buffer-window panel)))
        (kill-buffer panel)
        (kill-buffer other)))))

(ert-deftest ai-code-test-session-dashboard-stacks-above-bottom-session-window ()
  "A bottom AI session side window is not unrelated: stack above it."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((session (generate-new-buffer " *claude[bottom-side]*"))
           (panel (generate-new-buffer " *dashboard-bottom-session*")))
       (unwind-protect
           (progn
             (ai-code-session-register :buffer session :backend "claude"
                                       :repo-root temporary-file-directory)
             (let* ((side (display-buffer-in-side-window
                           session '((side . bottom) (slot . 0))))
                    (dashboard (display-buffer
                                panel ai-code-session-dashboard--display-action)))
               (should-not (window-parameter dashboard 'window-side))
               (should (ai-code-test-session--full-width-p dashboard))
               (should (ai-code-test-session--bottom-window-p dashboard side))
               (should (eq (window-buffer side) session))
               (should (eq (window-buffer dashboard) panel))))
         (kill-buffer panel)
         (kill-buffer session))))))

(ert-deftest ai-code-test-session-dashboard-lightweight-redraw-caches-project-root ()
  "Lightweight redraws reuse cached project roots; full refresh re-resolves."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let ((buffers (list (generate-new-buffer " *claude[cache:a]*")
                          (generate-new-buffer " *codex[cache:b]*")))
           (root (ai-code-session--normalize-directory temporary-file-directory))
           (lookups 0))
       (unwind-protect
           (cl-letf (((symbol-function 'ai-code--worktree-main-repo-root)
                      (lambda (&optional _dir) (cl-incf lookups) nil)))
             (ai-code-session-register :buffer (nth 0 buffers)
                                       :backend "claude" :repo-root root)
             (ai-code-session-register :buffer (nth 1 buffers)
                                       :backend "codex" :repo-root root)
             (ai-code-session-dashboard)
             (should (> lookups 0))
             (setq lookups 0)
             (ai-code-session-note-prompt (nth 0 buffers) "Check the cache")
             (should (zerop lookups))
             (with-current-buffer ai-code-session-dashboard-buffer-name
               (should (string-match-p "Check the cache" (buffer-string)))
               (ai-code-session-dashboard-refresh))
             (should (> lookups 0)))
         (when-let* ((window (get-buffer-window
                              ai-code-session-dashboard-buffer-name)))
           (delete-window window))
         (mapc #'kill-buffer buffers))))))

(ert-deftest ai-code-test-session-dashboard-project-rows-include-all-task-associations ()
  (ai-code-test-session--with-clean-registry
   (let* ((root (ai-code-session--normalize-directory temporary-file-directory))
          (task (expand-file-name ".ai.code.files/task.org" root))
          (other (expand-file-name ".ai.code.files/other.org" root))
          (buffers (mapcar #'generate-new-buffer '(" *task-1*" " *task-2*" " *other*" " *unassigned*")))
          (sessions (cl-loop for buffer in buffers
                            for file in (list task task other nil)
                            collect (ai-code-session-register
                                     :buffer buffer :repo-root root
                                     :backend "codex" :task-file file))))
     (unwind-protect
         (with-temp-buffer
           (ai-code-session-dashboard-mode)
           (let ((ctx (list :project root :workspace root :branch "main")))
             (cl-letf (((symbol-function 'ai-code-session-refresh)
                        (lambda () sessions)))
               (ai-code-session-dashboard--set-scope 'project ctx)
               (should (= 4 (length tabulated-list-entries)))
               (cl-loop for session in sessions
                        for expected in '("task.org" "task.org" "other.org" "")
                        for entry = (assoc (ai-code-session-id session)
                                           tabulated-list-entries)
                        do (should entry)
                        do (should (equal (aref (cadr entry) 4) expected)))
               (ai-code-session-dashboard-refresh)
               (should (= 4 (length tabulated-list-entries))))))
       (mapc #'kill-buffer buffers)))))

(defun ai-code-test-session--column-offsets (line)
  "Return the character offsets and display alignment anchors in LINE."
  (let ((pos 0) offsets anchors previous)
    (while (< pos (length line))
      (let ((name (get-text-property pos 'tabulated-list-column-name line))
            (display (get-text-property pos 'display line)))
        (when (and name (not (equal name previous)))
          (push (cons name (string-width (substring line 0 pos))) offsets))
        (when (and display
                   (or (= pos 0)
                       (not (equal display (get-text-property (1- pos) 'display line)))))
          (push display anchors))
        (setq previous name)
        (cl-incf pos)))
    (list (nreverse offsets) (nreverse anchors))))

(ert-deftest ai-code-test-session-dashboard-header-and-row-columns-align ()
  "Realistic long, Unicode and control-containing values share the header grid."
  (with-temp-buffer
    (ai-code-session-dashboard-mode)
    (let* ((full-rows
            (list
             ["S1" "a-very-long-repository-name-for-testing"
              "任务文件非常长而且包含中文字符和路径.org"
              "Claude Code" "very-long-review-label-for-this-session"
              "feature/a-very-long-branch-with-测试"
              "needs input" "12s" "125 files +123456 −789012"
              "Fix the alignment for long prompts. 请检查这个问题，并且确保没有回归。"]
             ["S2" "repo" "task.org" "Codex" "review" "main"
              "idle" "1m" "clean" "short prompt"]
             ["S3" "repo-with-a-tab\tinside" "task\nname.org" "Gemini" "测试"
              "feature/修复问题" "working" "3m" "1 file"
              "中文测试中文测试中文测试中文测试中文测试中文测试中文测试中文测试中文测试"])))
      (dolist (scope '(project global))
        (let* ((tabulated-list-format (ai-code-session-dashboard--select-columns
                                       ai-code-session-dashboard--columns scope))
               (tabulated-list-entries
                (cl-loop for row in full-rows
                         collect (list (aref row 0)
                                       (ai-code-session-dashboard--select-columns row scope))))
               (tabulated-list-sort-key nil))
          (dolist (sort-key
                   (cons nil
                         (cl-loop for column across tabulated-list-format
                                  when (nth 2 column)
                                  append (list (cons (car column) nil)
                                               (cons (car column) t)))))
            (setq tabulated-list-sort-key sort-key)
            (tabulated-list-init-header)
            (tabulated-list-print)
            (goto-char (point-min))
            (let ((header (ai-code-test-session--column-offsets
                           (buffer-substring (line-beginning-position)
                                             (line-end-position)))))
              (should (= (length (car header)) (length tabulated-list-format)))
              (forward-line 1)
              (dotimes (_ (length full-rows))
                (should (tabulated-list-get-id))
                (should (equal header
                               (ai-code-test-session--column-offsets
                                (buffer-substring (line-beginning-position)
                                                  (line-end-position)))))
                (forward-line 1))
              (should (eobp)))))))))

(ert-deftest ai-code-test-session-dashboard-global-preserves-prompt-tooltip ()
  "Truncating a displayed cell does not discard the original prompt tooltip."
  (with-temp-buffer
    (ai-code-session-dashboard-mode)
    (let* ((prompt "Full prompt\nsecond line")
           (cells (make-vector (length tabulated-list-format) "x"))
           (cell (propertize (make-string 90 ?a) 'help-echo prompt)))
      (aset cells 9 cell)
      (let* ((line (ai-code-session-dashboard--format-line cells))
             (pos (string-match "aaaa" line)))
        (should pos)
        (should (equal (get-text-property pos 'help-echo line) prompt))
        (should (equal (aref cells 9) cell))))))

(ert-deftest ai-code-test-session-dashboard-visible-only-cycle ()
  (let ((workspace '(:project "/tmp/" :workspace "/tmp/" :branch "main"))
        (project-only '(:project "/tmp/")))
    (should (eq 'project (ai-code-session-dashboard--next-scope
                         'global workspace t)))
    (should (eq 'project (ai-code-session-dashboard--next-scope
                          'global project-only t)))
    (should (eq 'global (ai-code-session-dashboard--next-scope
                         'global nil t)))
    (should (eq 'hidden (ai-code-session-dashboard--next-scope
                         'global workspace)))))

(ert-deftest ai-code-test-session-dashboard-evil-normal-bindings ()
  (skip-unless (require 'evil nil t))
  (with-temp-buffer
    (ai-code-session-dashboard-mode)
    (evil-local-mode 1)
    (evil-normal-state)
    (dolist (key '("Z" "q" "RET" "r" "g" "k" "D" "<S-up>" "<S-down>" "<double-mouse-1>"))
      (should (eq (key-binding (kbd key))
                  (lookup-key ai-code-session-dashboard-mode-map (kbd key)))))))

(ert-deftest ai-code-test-session-dashboard-standalone-full-width-and-cycles ()
  "Standalone toggle spans full width beside a side window and supports Z."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((root (ai-code-session--normalize-directory "/tmp/project/"))
            (task "/tmp/project/.ai.code.files/task.org")
            (session (generate-new-buffer " *dashboard-standalone-side*"))
            (window-sides-slots '(nil nil nil nil)))
       (unwind-protect
           (let ((side (display-buffer-in-side-window
                        session '((side . right) (slot . 0)))))
             (ai-code-session-register :buffer session :backend "codex"
                                       :repo-root root :task-file task)
             (cl-letf (((symbol-function 'ai-code-session-dashboard--context)
                        (lambda (_buf)
                          (list :project root :workspace root
                                :branch "main")))
                       ((symbol-function 'ai-code-session-refresh)
                        #'ai-code-session-list))
               (ai-code-session-dashboard)
               (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
                 (should (ai-code-test-session--full-width-p panel))
                 (should (ai-code-test-session--bottom-window-p panel))
                 (should (eq (window-parameter panel 'ai-code-session-dashboard-anchor) side))
                 (should (equal (tabulated-list-get-id)
                                (ai-code-session-id (ai-code-session-get session))))
                 (ai-code-cycle-session-dashboard)
                 (should (eq ai-code-session-dashboard--scope 'project))
                 (ai-code-cycle-session-dashboard)
                 (should (eq ai-code-session-dashboard--scope 'global)))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer session))))))

(ert-deftest ai-code-test-session-dashboard-cycle-works-without-visible-session ()
  "Cycling opens the dashboard from a code tab when sessions live in another tab."
  (ai-code-test-session--with-tabs
    (let ((root (ai-code-session--normalize-directory "/tmp/project/")))
      (switch-to-buffer session-buffer)
      (tab-bar-new-tab)
      (switch-to-buffer source-buffer)
      (cl-letf (((symbol-function 'ai-code-session-dashboard--context)
                 (lambda (_buf)
                   (list :project root :workspace root :branch "main")))
                ((symbol-function 'ai-code-session-refresh)
                 #'ai-code-session-list))
        (ai-code-session-register :buffer session-buffer :repo-root root)
        (ai-code-cycle-session-dashboard)
        (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
          (should panel)
          (select-window panel)
          (ai-code-session-dashboard-visit)
          (should (eq (current-buffer) session-buffer))
          (should (= (length (tab-bar-tabs)) 2)))))))

(ert-deftest ai-code-test-session-dashboard-cycle-switches-project-context-and-anchor ()
  "Cycling from a second workspace updates both scope and session anchor."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((root-a (ai-code-session--normalize-directory "/tmp/proj-a/"))
            (root-b (ai-code-session--normalize-directory "/tmp/proj-b/"))
            (ed-b (generate-new-buffer " *ed-b*"))
            (sess-a (generate-new-buffer " *sess-a*"))
            (sess-b (generate-new-buffer " *sess-b*"))
            (win-a (split-window-right))
            (win-b (split-window win-a nil 'below)))
       (unwind-protect
           (progn
             (set-window-buffer win-a sess-a)
             (set-window-buffer win-b sess-b)
             (ai-code-session-register :buffer sess-a :repo-root root-a)
             (ai-code-session-register :buffer sess-b :repo-root root-b)
             (cl-letf (((symbol-function 'ai-code-session-refresh)
                        #'ai-code-session-list)
                       ((symbol-function 'ai-code-session-dashboard--context)
                        (lambda (buf)
                          (let ((r (if (eq buf ed-b) root-b root-a)))
                            (list :project r :workspace r :branch "main")))))
               (with-selected-window win-a
                 (ai-code-cycle-session-dashboard))
               (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name)))
                 (should (eq (window-parameter panel 'ai-code-session-dashboard-anchor) win-a))
                 (set-window-buffer (selected-window) ed-b)
                 (with-current-buffer ed-b
                   (ai-code-cycle-session-dashboard))
                 (with-current-buffer (window-buffer panel)
                   (should (eq ai-code-session-dashboard--scope 'project))
                   (should (equal (plist-get ai-code-session-dashboard--context-data :project)
                                  root-b)))
                 (should (eq (window-parameter panel 'ai-code-session-dashboard-anchor) win-b)))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (mapc #'kill-buffer (list ed-b sess-a sess-b)))))))

(ert-deftest ai-code-test-session-dashboard-auto-updates-on-session-lifecycle ()
  "Visible dashboard updates automatically when sessions start or exit."
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((root (ai-code-session--normalize-directory "/tmp/auto-refresh/"))
            (first (generate-new-buffer "*codex[auto:impl]*"))
            (second (generate-new-buffer "*claude[auto:review]*")))
       (unwind-protect
           (cl-letf (((symbol-function 'ai-code-session-refresh)
                      #'ai-code-session-list)
                     ((symbol-function 'ai-code-session-dashboard--context)
                      (lambda (_buf)
                        (list :project root :workspace root :branch "main"))))
             (ai-code-session-register :buffer first :backend "codex" :repo-root root)
             (ai-code-cycle-session-dashboard)
             (let ((dashboard (get-buffer ai-code-session-dashboard-buffer-name)))
               (with-current-buffer dashboard
                 (should (= 1 (length tabulated-list-entries))))
               ;; Starting a new session refreshes the visible dashboard automatically.
               (ai-code-session-register :buffer second :backend "claude" :repo-root root)
               (with-current-buffer dashboard
                 (should (= 2 (length tabulated-list-entries)))
                 (should (string-match-p "Claude" (buffer-string))))
               ;; Unregistering a session updates the visible dashboard automatically.
               (ai-code-session-unregister second)
               (with-current-buffer dashboard
                 (should (= 1 (length tabulated-list-entries)))
                 (should-not (string-match-p "Claude" (buffer-string))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer first)
         (kill-buffer second))))))

(ert-deftest ai-code-test-session-dashboard-project-includes-linked-worktrees ()
  "Project scope includes linked worktrees and excludes other repositories."
  (skip-unless (executable-find "git"))
  (ai-code-test-session--with-clean-registry
   (let* ((parent (make-temp-file "ai-code-wt-test-" t))
          (main-dir (expand-file-name "demo-repo" parent))
          (wt-dir (expand-file-name "wt-feature" parent))
          (other-dir (expand-file-name "other-repo" parent))
          (buffers (mapcar #'generate-new-buffer
                           '("*claude[demo-repo:task]*"
                             "*codex[demo-repo:extra]*"
                             "*gemini[demo-repo:main]*"
                             "*pi[other-repo:main]*"))))
     (unwind-protect
         (progn
           (make-directory main-dir t)
           (make-directory other-dir t)
           (let ((default-directory main-dir))
             (should (zerop (call-process "git" nil nil nil "init" "-b" "main")))
             (should (zerop (call-process "git" nil nil nil "config" "user.email" "test@example.com")))
             (should (zerop (call-process "git" nil nil nil "config" "user.name" "Test")))
             (should (zerop (call-process "git" nil nil nil "commit" "--allow-empty" "-m" "init")))
             (should (zerop (call-process "git" nil nil nil "worktree" "add" "-b" "feat-wt" wt-dir "HEAD"))))
           (let* ((main-root (ai-code-session--normalize-directory main-dir))
                  (wt-root (ai-code-session--normalize-directory wt-dir))
                  (other-root (ai-code-session--normalize-directory other-dir))
                  (task (expand-file-name ".ai.code.files/task.org" main-root))
                  (s-wt-task (ai-code-session-register
                              :buffer (nth 0 buffers) :backend "claude"
                              :repo-root wt-root :task-file task
                              :metadata '(:branch "feat-wt")))
                  (s-wt-extra (ai-code-session-register
                               :buffer (nth 1 buffers) :backend "codex"
                               :repo-root wt-root
                               :metadata '(:branch "feat-wt")))
                  (s-main (ai-code-session-register
                           :buffer (nth 2 buffers) :backend "gemini"
                           :repo-root main-root
                           :metadata '(:branch "main")))
                  (s-other (ai-code-session-register
                            :buffer (nth 3 buffers) :backend "pi"
                            :repo-root other-root
                            :metadata '(:branch "main")))
                  (ctx (list :project main-root :workspace wt-root
                             :branch "feat-wt")))
             ;; Linked worktree resolves to the main repository root and name.
             (should (equal (ai-code-session--project-root wt-root) main-root))
             (should (equal (ai-code-session-dashboard--repo-name s-wt-task) "demo-repo"))
             (with-temp-buffer
               (ai-code-session-dashboard-mode)
               (cl-letf (((symbol-function 'ai-code-session-refresh)
                          #'ai-code-session-list))
                 ;; 1. project (git repo): main checkout + linked worktree, excluding other-repo
                 (ai-code-session-dashboard--set-scope 'project ctx)
                 (should (equal (sort (mapcar #'car tabulated-list-entries) #'string<)
                                (sort (list (ai-code-session-id s-wt-task)
                                            (ai-code-session-id s-wt-extra)
                                            (ai-code-session-id s-main))
                                      #'string<)))
                 ;; 2. global (all): all four sessions
                 (ai-code-session-dashboard--set-scope 'global ctx)
                 (should (= 4 (length tabulated-list-entries)))
                 (should (member (ai-code-session-id s-other)
                                 (mapcar #'car tabulated-list-entries)))))))
       (mapc #'kill-buffer buffers)
       (delete-directory parent t)))))

(ert-deftest ai-code-test-session-dashboard-refresh-syncs-reloaded-columns ()
  "Manual refresh updates stale column headers in an already-open dashboard."
  (ai-code-test-session--with-clean-registry
   (with-temp-buffer
     (ai-code-session-dashboard-mode)
     (setq tabulated-list-format [("Session" 10 t) ("Old" 10 t)]
           tabulated-list-sort-key '("Old" . nil))
     (tabulated-list-init-header)
     (cl-letf (((symbol-function 'ai-code-session-refresh) (lambda () nil)))
       (ai-code-session-dashboard-refresh))
     (should (equal tabulated-list-format ai-code-session-dashboard--columns))
     (should-not tabulated-list-sort-key)
     (goto-char (point-min))
     (should (string-match-p "Backend[[:space:]]+Label[[:space:]]+Branch"
                             (buffer-substring (line-beginning-position)
                                               (line-end-position)))))))

(ert-deftest ai-code-test-session-dashboard-lightweight-updates-on-prompt-and-attention ()
  "Prompt and attention updates redraw visible rows without spawning Git."
  (require 'ai-code-session-attention)
  (ai-code-test-session--with-clean-registry
   (save-window-excursion
     (delete-other-windows)
     (let* ((editor (selected-window))
            (root (ai-code-session--normalize-directory "/tmp/lightweight/"))
            (hidden-session (generate-new-buffer "*claude[lw:worker]*"))
            (second-session (generate-new-buffer "*codex[lw:idle]*"))
            (git-refreshes 0))
       (unwind-protect
           (progn
             (ai-code-session-register
              :buffer hidden-session :backend "claude" :repo-root root
              :metadata '(:status "running" :branch "main"))
             (ai-code-session-register
              :buffer second-session :backend "codex" :repo-root root
              :metadata '(:status "running" :branch "main"))
             (cl-letf (((symbol-function 'ai-code-session-refresh)
                        (lambda ()
                          (cl-incf git-refreshes)
                          (ai-code-session-list))))
               ;; Open global dashboard and keep focus in editor window.
               (ai-code-session-dashboard)
               (let ((panel (get-buffer-window ai-code-session-dashboard-buffer-name))
                     (dashboard (get-buffer ai-code-session-dashboard-buffer-name))
                     (second-id (ai-code-session-id (ai-code-session-get second-session))))
                 (with-selected-window panel
                   (goto-char (point-min))
                   (while (and (not (eobp))
                               (not (equal (tabulated-list-get-id) second-id)))
                     (forward-line 1))
                   (set-window-hscroll panel 7))
                 (select-window editor)
                 (setq git-refreshes 0)
                 ;; 1. Sending a prompt updates Last prompt without calling Git.
                 (ai-code-session-note-prompt
                  hidden-session "Goal:\nInvestigate flaky test\n\nScope:\nFile: a.el")
                 (should (zerop git-refreshes))
                 (with-current-buffer dashboard
                   (should (string-match-p "Investigate flaky test" (buffer-string))))
                 ;; 2. Attention transitions (working -> waiting -> done -> cleared) update Status.
                 (ai-code-session-attention-set-working hidden-session t)
                 (with-current-buffer dashboard
                   (should (string-match-p "working" (buffer-string))))
                 (ai-code-session-attention-set-working hidden-session nil)
                 (ai-code-session-attention-mark hidden-session 'waiting)
                 (with-current-buffer dashboard
                   (should (string-match-p "needs input" (buffer-string))))
                 (ai-code-session-attention-resolve-waiting hidden-session)
                 (with-current-buffer dashboard
                   (should (string-match-p "done unseen" (buffer-string))))
                 (ai-code-session-attention-clear hidden-session)
                 (with-current-buffer dashboard
                   (should-not (string-match-p "done unseen\\|needs input" (buffer-string))))
                 ;; Zero Git refreshes, editor focus kept, unselected point & hscroll preserved.
                 (should (zerop git-refreshes))
                 (should (eq (selected-window) editor))
                 (should (= 7 (window-hscroll panel)))
                 (with-selected-window panel
                   (should (equal (tabulated-list-get-id) second-id))))))
         (when (get-buffer ai-code-session-dashboard-buffer-name)
           (kill-buffer ai-code-session-dashboard-buffer-name))
         (kill-buffer hidden-session)
         (kill-buffer second-session))))))

(ert-deftest test-ai-code-session--normalize-directory-skips-remote-truename ()
  "Remote TRAMP session roots should normalize lexically without `file-truename'."
  (let ((truename-called nil))
    (cl-letf (((symbol-function 'file-remote-p)
               (lambda (path &rest _args)
                 (and (stringp path) (string-prefix-p "/scp:" path) "/scp:taphonomy:")))
              ((symbol-function 'file-truename)
               (lambda (path &rest _args)
                 (setq truename-called t)
                 path)))
      (should (equal "/scp:taphonomy:/var/repo/"
                     (ai-code-session--normalize-directory
                      "/scp:taphonomy:/var/repo")))
      (should-not truename-called))))

(ert-deftest ai-code-test-session-refresh-shares-git-without-changing-activity ()
  "Share Git data within one worktree and one refresh only."
  (ai-code-test-session--with-clean-registry
   (let ((buffers (cl-loop repeat 3 collect (generate-new-buffer " *refresh*")))
         (calls nil))
     (unwind-protect
         (progn
           (cl-loop for buffer in buffers
                    for root in '("/tmp/one" "/tmp/one/" "/tmp/two/")
                    for time from 1
                    do (setf (ai-code-session-updated-at
                              (ai-code-session-register :buffer buffer :repo-root root))
                             (seconds-to-time time)))
           (cl-letf (((symbol-function 'ai-code-session--branch)
                      (lambda (root) (push (cons 'branch root) calls) root))
                     ((symbol-function 'ai-code-session--dirty-count)
                      (lambda (root) (push (cons 'dirty root) calls) 0))
                     ((symbol-function 'ai-code-session--diff-stat)
                      (lambda (root) (push (cons 'diff root) calls) nil)))
             (dotimes (_ 2)
               (setq calls nil)
               (let ((sessions (ai-code-session-refresh)))
                 (should (equal (mapcar #'ai-code-session-buffer sessions)
                                (reverse buffers)))
                 (should (equal (mapcar #'ai-code-session-updated-at sessions)
                                (mapcar #'seconds-to-time '(3 2 1))))
                 (should (= 6 (length calls) (length (delete-dups calls))))))))
       (mapc #'kill-buffer buffers)))))

(provide 'test_ai-code-session)

;;; test_ai-code-session.el ends here
