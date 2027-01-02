;;; test_ai-code-agile.el --- Tests for ai-code-agile.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-agile.el, focusing on TDD workflow helper functions.

;;; Code:

(require 'ert)
(require 'ai-code-agile)

;;; Tests for ai-code--tdd-source-function-context-p

(ert-deftest ai-code-test-tdd-source-function-context-p-source-file ()
  "Return non-nil for a non-test source file in `prog-mode' with a function name."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (should (ai-code--tdd-source-function-context-p "my-function"))))

(ert-deftest ai-code-test-tdd-source-function-context-p-test-file ()
  "Return nil when variable `buffer-file-name' contains \"test\"."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/test/test_my-module.el")
    (should-not (ai-code--tdd-source-function-context-p "my-function"))))

(ert-deftest ai-code-test-tdd-source-function-context-p-no-file ()
  "Return nil when buffer has no associated file."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name nil)
    (should-not (ai-code--tdd-source-function-context-p "my-function"))))

(ert-deftest ai-code-test-tdd-source-function-context-p-nil-function ()
  "Return nil when function-name is nil."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (should-not (ai-code--tdd-source-function-context-p nil))))

(ert-deftest ai-code-test-tdd-source-function-context-p-non-prog-mode ()
  "Return nil when buffer is not in a `prog-mode' derived mode."
  (with-temp-buffer
    (text-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (should-not (ai-code--tdd-source-function-context-p "my-function"))))

;;; Tests for ai-code--write-test

(ert-deftest ai-code-test-write-test-prompt-includes-function-name ()
  "Verify prompt passed to ai-code--insert-prompt contains the function name."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--write-test "my-function")
        (should (string-match-p "my-function" captured-prompt))))))

(ert-deftest ai-code-test-write-test-prompt-uses-structured-code-change-brief ()
  "Verify `ai-code--write-test' uses the structured code-change brief."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nFiles:\n/project/src/my-module.el"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--write-test "my-function")
        (should (string-match-p "^Goal:\nWrite test for 'my-function'" captured-prompt))
        (should (string-match-p "\n\nScope:\n" captured-prompt))
        (should (string-match-p "Function: my-function" captured-prompt))
        (should (string-match-p "Boundaries:\nFollow TDD principles" captured-prompt))
        (should (string-match-p "Agent responsibilities:" captured-prompt))
        (should (string-match-p "Verification evidence:" captured-prompt))))))

(ert-deftest ai-code-test-write-test-prompt-includes-source-file-hint ()
  "Verify prompt includes a hint about the source file when buffer has a file name."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--write-test "my-function")
        (should (string-match-p "my-module.el" captured-prompt))))))

(ert-deftest ai-code-test-write-test-prompt-no-file-fallback ()
  "Verify fallback hint when buffer has no file name."
  (with-temp-buffer
    (setq-local buffer-file-name nil)
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--write-test "my-function")
        (should (string-match-p "corresponding test file" captured-prompt))))))

(ert-deftest ai-code-test-write-test-prompt-includes-tdd-instruction ()
  "Verify TDD instruction appears in the final prompt."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--write-test "my-function")
        (should (string-match-p "TDD" captured-prompt))
        (should (string-match-p "small set of high-value tests" captured-prompt))
        (should (string-match-p "duplicate tests" captured-prompt))
        (should (string-match-p "fixing the random seed" captured-prompt))
        (should (string-match-p "deterministic fixtures" captured-prompt))))))

;;; Tests for ai-code-tdd-cycle

(ert-deftest ai-code-test-tdd-cycle-includes-red-green-blue-choice ()
  "Verify TDD cycle stage choices include Red + Green + Blue option."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-choices)
      (cl-letf (((symbol-function 'which-function) (lambda () "my-function"))
                ((symbol-function 'ai-code--tdd-source-function-context-p) (lambda (_) nil))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq captured-choices collection)
                   "0. Run unit-tests"))
                ((symbol-function 'ai-code-run-test) (lambda () t)))
        (ai-code-tdd-cycle)
        (should (member "5. Red + Green + Blue (One prompt)" captured-choices))))))

(ert-deftest ai-code-test-tdd-cycle-stage-5-dispatches-red-green-blue-handler ()
  "Verify selecting stage 5 dispatches to Red + Green + Blue handler."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((called-function-name nil))
      (cl-letf (((symbol-function 'which-function) (lambda () "my-function"))
                ((symbol-function 'ai-code--tdd-source-function-context-p) (lambda (_) nil))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "5. Red + Green + Blue (One prompt)"))
                ((symbol-function 'ai-code--tdd-red-green-blue-stage)
                 (lambda (function-name) (setq called-function-name function-name))))
        (ai-code-tdd-cycle)
        (should (equal called-function-name "my-function"))))))

(ert-deftest ai-code-test-tdd-cycle-choice-6-derives-learning-tests ()
  "Keep learning tests at stage 6 when acceptance tests are added."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-choices called)
      (cl-letf (((symbol-function 'ai-code--tdd-source-function-context-p)
                 (lambda (_) nil))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq captured-choices collection)
                   "6. Learning tests (Derive unit tests as a tutorial for a topic)"))
                ((symbol-function 'ai-code-derive-topic-unit-tests)
                 (lambda () (setq called t))))
        (ai-code-tdd-cycle)
        (should (member
                 "6. Learning tests (Derive unit tests as a tutorial for a topic)"
                 captured-choices))
        (should called)))))

(ert-deftest ai-code-test-tdd-cycle-choice-7-dispatches-acceptance-tests ()
  "Stage 7 invokes acceptance tests without changing prior TDD stages."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (seen)
      (cl-letf (((symbol-function 'ai-code--current-line-scope-context)
                 (lambda () '(:function-name "feature-fn")))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (should (member "7. Acceptance tests (Verify feature requirements)"
                                   choices))
                   "7. Acceptance tests (Verify feature requirements)"))
                ((symbol-function 'ai-code--acceptance-test-stage)
                 (lambda (&rest args) (setq seen args))))
        (ai-code-tdd-cycle)
        (should (equal seen '("feature-fn" nil nil)))))))

(ert-deftest ai-code-test-acceptance-prompt-explicit-criteria-not-code-inference ()
  "An explicit issue reference outranks implementation or AI summaries."
  (with-temp-buffer
    (emacs-lisp-mode)
    (cl-letf (((symbol-function 'ai-code--acceptance-test-task-references)
               (lambda () nil))
              ((symbol-function 'ai-code--session-project-root)
               (lambda (&optional _) "/repo/worktree/"))
              ((symbol-function 'ai-code--agile-current-scope-string)
               (lambda (&rest _) "Function: parse-input"))
              ((symbol-function 'ai-code--get-context-files-string)
               (lambda () "")))
      (let ((prompt
             (ai-code--acceptance-test-prompt
              "https://github.com/example/repo/issues/17"
              "parse-input" nil "def parse_input(): pass")))
        (dolist (part '("https://github.com/example/repo/issues/17"
                        "/repo/worktree/" "Function: parse-input"
                        "Selected code (scope, not requirements)"
                        "original linked issues" "AI summaries"
                        "end-to-end tests" "integration or unit"
                        "test-only fixtures" "original requirement/reference"
                        "exact commands"))
          (should (string-match-p (regexp-quote part) prompt)))))))

(ert-deftest ai-code-test-acceptance-prompt-no-input-uses-org-context ()
  "A blank optional input keeps a raw Org selection in the prompt."
  (with-temp-buffer
    (org-mode)
    (cl-letf (((symbol-function 'ai-code--acceptance-test-task-references)
               (lambda () "Current Org file: @/tmp/feature.org"))
              ((symbol-function 'ai-code--session-project-root)
               (lambda (&optional _) "/repo/"))
              ((symbol-function 'ai-code--agile-current-scope-string)
               (lambda (&rest _) "Current file: /tmp/feature.org"))
              ((symbol-function 'ai-code--get-context-files-string)
               (lambda () "")))
      (let ((prompt (ai-code--acceptance-test-prompt
                     "" nil "Human: support empty input" nil)))
        (should (string-match-p "(not supplied)" prompt))
        (should (string-match-p "Human: support empty input" prompt))
        (should (string-match-p
                 (regexp-quote "@/tmp/feature.org") prompt))
        (should (string-match-p "ask the user" prompt))))))

(ert-deftest ai-code-test-acceptance-task-reference-prefers-current-org ()
  "Use the invoking Org section rather than an unrelated active session."
  (with-temp-buffer
    (org-mode)
    (setq-local buffer-file-name "/tmp/current-task.org")
    (insert "* TODO Original acceptance notes\nSource: radar://42\n")
    (goto-char (point-max))
    (let ((result (ai-code--acceptance-test-task-references)))
      (should (string-match-p
               (regexp-quote "@/tmp/current-task.org") result))
      (should (string-match-p "section begins at line 1" result))
      (should (string-match-p "Unsaved Org edits" result)))))

(ert-deftest ai-code-test-acceptance-task-reference-uses-absolute-line-when-narrowed ()
  "The @file reference must point at the real heading line under narrowing."
  (with-temp-buffer
    (org-mode)
    (setq-local buffer-file-name "/tmp/current-task.org")
    (insert "* Unrelated\nOther notes\n* TODO Original acceptance notes\nSource: radar://42\n")
    (goto-char (point-max))
    (org-back-to-heading t)
    (org-narrow-to-subtree)
    (goto-char (point-max))
    (let ((result (ai-code--acceptance-test-task-references)))
      (should (string-match-p "section begins at line 3" result)))))

(ert-deftest ai-code-test-acceptance-task-reference-is-worktree-scoped ()
  "Do not pick the active task file from a different worktree."
  (let* ((root (make-temp-file "acceptance-root-" t))
         (other (make-temp-file "acceptance-other-" t))
         (task (make-temp-file "acceptance-task-" nil ".org"))
         (wrong (make-temp-file "acceptance-wrong-" nil ".org")))
    (unwind-protect
        (with-temp-buffer
          (emacs-lisp-mode)
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _) root))
                    ((symbol-function 'ai-code-session-list)
                     (lambda ()
                       (list
                        (make-ai-code-session :repo-root other :task-file wrong)
                        (make-ai-code-session :repo-root root :task-file task)))))
            (let ((result (ai-code--acceptance-test-task-references)))
              (should (string-match-p (regexp-quote (concat "@" task)) result))
              (should-not (string-match-p (regexp-quote wrong) result)))))
      (delete-directory root)
      (delete-directory other)
      (delete-file task)
      (delete-file wrong))))

(ert-deftest ai-code-test-acceptance-task-reference-reports-ambiguity ()
  "Multiple session tasks in one worktree must not be silently conflated."
  (let* ((root (make-temp-file "acceptance-root-" t))
         (a (make-temp-file "acceptance-a-" nil ".org"))
         (b (make-temp-file "acceptance-b-" nil ".org")))
    (unwind-protect
        (with-temp-buffer
          (emacs-lisp-mode)
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _) root))
                    ((symbol-function 'ai-code-session-list)
                     (lambda ()
                       (list
                        (make-ai-code-session :repo-root root :task-file a)
                        (make-ai-code-session :repo-root root :task-file b)))))
            (let ((result (ai-code--acceptance-test-task-references)))
              (should (string-match-p "Multiple tasks" result))
              (should (string-match-p (regexp-quote a) result))
              (should (string-match-p (regexp-quote b) result)))))
      (delete-directory root)
      (delete-file a)
      (delete-file b))))

(ert-deftest ai-code-test-acceptance-stage-uses-compose-and-suppresses-suffixes ()
  "The acceptance command is test-only and always editable before send."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (prompt options)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) ""))
                ((symbol-function 'ai-code--acceptance-test-prompt)
                 (lambda (&rest _) "Review raw requirements"))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label text &rest args)
                   (setq prompt text options args)
                   (should-not ai-code-use-prompt-suffix)
                   (should ai-code--suppress-org-summary-prompt)
                   ;; Reviewed text must reach the agent's own project unchanged.
                   (should-not ai-code-prompt-preprocess-filepaths)
                   (should ai-code--prompt-project-only))))
        (let ((ai-code-use-prompt-suffix t)
              (ai-code--suppress-org-summary-prompt nil)
              (ai-code-prompt-preprocess-filepaths t)
              (ai-code--prompt-project-only nil))
          (ai-code--acceptance-test-stage "feature-fn"))
        (should (equal prompt "Review raw requirements"))
        (should (plist-get options :force-compose))
        (should (string-match-p
                 "Change only test code"
                 (plist-get options :constraints)))))))

(ert-deftest ai-code-test-run-test-always-delegates-to-ai-assisted-runner ()
  "Verify `ai-code-run-test' always delegates to the AI-assisted test runner."
  (dolist (mode-setup '(emacs-lisp-mode
                        python-mode
                        js-mode
                        text-mode))
    (ert-info ((format "Mode setup: %S" mode-setup))
      (with-temp-buffer
        (funcall mode-setup)
        (let ((ai-assisted-call-count 0))
          (cl-letf (((symbol-function 'ai-code--run-test-ai-assisted)
                     (lambda ()
                       (setq ai-assisted-call-count (1+ ai-assisted-call-count)))))
            (ai-code-run-test)
            (should (= ai-assisted-call-count 1))))))))

(ert-deftest ai-code-test-run-test-prompt-omits-empty-scope-details ()
  "Never render a nil semantic scope as the literal string \"nil\"."
  (dolist (case '((nil . "current file") ("run" . "current function")))
    (ert-info ((format "Function name: %S" (car case)))
      (with-temp-buffer
        (insert "x = 1\n")
        (goto-char (point-min))
        (let (captured-prompt)
          (cl-letf (((symbol-function 'ai-code--current-line-scope-context)
                     (lambda () (list :function-name (car case))))
                    ((symbol-function 'ai-code--format-scope-context)
                     (lambda (_context) ""))
                    ((symbol-function 'ai-code--get-context-files-string)
                     (lambda () ""))
                    ((symbol-function 'ai-code--read-prompt)
                     (lambda (_prompt initial &rest _) initial))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (prompt) (setq captured-prompt prompt))))
            (ai-code--run-test-ai-assisted))
          (should (string-match-p (cdr case) captured-prompt))
          (should-not (string-match-p "nil" captured-prompt)))))))

(ert-deftest ai-code-test-run-test-prompt-includes-scope-details ()
  "Include semantic scope details in the run-test prompt when present."
  (with-temp-buffer
    (insert "x = 1\n")
    (goto-char (point-min))
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code--current-line-scope-context)
                 (lambda () (list :function-name "run")))
                ((symbol-function 'ai-code--format-scope-context)
                 (lambda (_context) "Enclosing class: Service"))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--read-prompt)
                 (lambda (_prompt initial &rest _) initial))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured-prompt prompt))))
        (ai-code--run-test-ai-assisted))
      (should (string-match-p "Enclosing class: Service" captured-prompt))
      (should-not (string-match-p "nil" captured-prompt)))))

(ert-deftest ai-code-test-agile-current-scope-includes-semantic-context ()
  "Include class, signature, and range context in agile prompts."
  (with-temp-buffer
    (setq-local buffer-file-name "/project/src/service.py")
    (insert "first line\nsecond line\n")
    (cl-letf (((symbol-function 'ai-code--current-line-scope-context)
               (lambda ()
                 (list :function-name "find_user"
                       :class-name "UserService"
                       :class-header "class UserService:"
                       :function-header "def find_user(self):"
                       :range (cons (point-min) (1- (point-max)))))))
      (let ((scope (ai-code--agile-current-scope-string
                    "find_user" "\nFiles:\n/project/src/service.py")))
        (should (string-match-p "Class definition: class UserService:" scope))
        (should (string-match-p "Function definition: def find_user(self):" scope))
        (should (string-match-p "Function range: lines 1-2" scope))))))

(ert-deftest ai-code-test-tdd-red-green-blue-stage-prompt-includes-xp-rules ()
  "Verify Red + Green + Blue prompt includes TDD flow and XP simplicity rules."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-red-green-blue-stage "my-function")
        (should (string-match-p "Do not skip stages" captured-prompt))
        (should (string-match-p "Stage 1 - Red" captured-prompt))
        (should (string-match-p "Stage 2 - Green" captured-prompt))
        (should (string-match-p "Stage 3 - Blue" captured-prompt))
        (should (string-match-p "Do not refactor during Green" captured-prompt))
        (should (string-match-p "refactor only the files changed in Red/Green" captured-prompt))
        (should (string-match-p "first review the code diff (including tests)" captured-prompt))
        (should (string-match-p "highest-impact cleanup" captured-prompt))))))

(ert-deftest ai-code-test-tdd-red-stage-prompt-includes-test-run-and-change-summary ()
  "Verify Red stage prompt asks to run test and summarize key changes."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code--ensure-test-buffer-visible) (lambda () t))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-red-stage "my-function")
        (should (string-match-p "Run test after this stage" captured-prompt))
        (should (string-match-p "summary of test result" captured-prompt))
        (should (string-match-p "List the public API / log key / config key change if there is" captured-prompt))))))

(ert-deftest ai-code-test-tdd-green-stage-prompt-includes-test-run-and-change-summary ()
  "Verify Green stage prompt asks to run test and summarize key changes."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (setq-local buffer-file-name "/project/src/my-module.el")
      (cl-letf (((symbol-function 'ai-code--ensure-test-buffer-visible) (lambda () t))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-green-stage "my-function")
        (should (string-match-p "Run test after this stage" captured-prompt))
        (should (string-match-p "summary of test result" captured-prompt))
        (should (string-match-p "List the public API / log key / config key change if there is" captured-prompt))))))

(ert-deftest ai-code-test-tdd-green-stage-uses-structured-code-change-brief ()
  "Verify Green stage uses the structured code-change brief."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (setq-local buffer-file-name "/project/src/my-module.el")
      (cl-letf (((symbol-function 'ai-code--ensure-test-buffer-visible) (lambda () t))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nFiles:\n/project/src/my-module.el"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-green-stage "my-function")
        (should (string-match-p "^Goal:\nImplement function 'my-function'" captured-prompt))
        (should (string-match-p "\n\nScope:\n" captured-prompt))
        (should (string-match-p "Function: my-function" captured-prompt))
        (should (string-match-p "Boundaries:\nFollow TDD principles" captured-prompt))
        (should (string-match-p "Agent responsibilities:" captured-prompt))
        (should (string-match-p "Verification evidence:" captured-prompt))))))

(ert-deftest ai-code-test-tdd-red-green-stage-prompt-includes-stage-test-run-and-change-summary ()
  "Verify Red + Green stage prompt asks to run test after each stage and summarize key changes."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-red-green-stage "my-function")
        (should (string-match-p "Do not skip stages" captured-prompt))
        (should (string-match-p "Stage 1 - Red" captured-prompt))
        (should (string-match-p "Stage 2 - Green" captured-prompt))
        (should (string-match-p "Do not refactor during Green" captured-prompt))
        (should (string-match-p "Run test after each stage" captured-prompt))
        (should (string-match-p "summary of test result" captured-prompt))
        (should (string-match-p "List the public API / log key / config key change if there is" captured-prompt))
        (should (string-match-p "fixing the random seed" captured-prompt))))))

(ert-deftest ai-code-test-tdd-red-green-blue-stage-prompt-includes-stage-test-run-and-change-summary ()
  "Verify Red + Green + Blue stage prompt asks to run test after each stage and summarize key changes."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-red-green-blue-stage "my-function")
        (should (string-match-p "Run test after each stage" captured-prompt))
        (should (string-match-p "summary of test result" captured-prompt))
        (should (string-match-p "List the public API / log key / config key change if there is" captured-prompt))))))

(ert-deftest ai-code-test-tdd-red-green-blue-stage-uses-structured-code-change-brief ()
  "Verify Red + Green + Blue stage uses the structured code-change brief."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (captured-prompt)
      (setq-local buffer-file-name "/project/src/my-module.el")
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nFiles:\n/project/src/my-module.el"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text) (setq captured-prompt text))))
        (ai-code--tdd-red-green-blue-stage "my-function")
        (should (string-match-p "^Goal:\nImplement test functions" captured-prompt))
        (should (string-match-p "\n\nScope:\n" captured-prompt))
        (should (string-match-p "Function: my-function" captured-prompt))
        (should (string-match-p "Boundaries:\nFollow strict TDD stages" captured-prompt))
        (should (string-match-p "Agent responsibilities:" captured-prompt))
        (should (string-match-p "Verification evidence:" captured-prompt))))))

(ert-deftest ai-code-test-specific-refactoring-uses-structured-code-change-brief ()
  "Verify specific refactoring requests use the structured code-change brief."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local buffer-file-name "/project/src/my-module.el")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) initial))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nFiles:\n/project/src/my-module.el"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text)
                   (setq captured-prompt text)
                   t)))
        (ai-code--handle-specific-refactoring
         "Extract Method"
         '(("Extract Method" . "Extract the selected code into a new method named helper."))
         '(:region-active nil
           :region-text nil
           :current-function "my-function"
           :file-name "my-module.el"
           :dired-targets nil
           :context-description "in function 'my-function'")
         nil)
        (should (string-match-p "^Goal:\nExtract Method in function 'my-function'" captured-prompt))
        (should (string-match-p "\n\nScope:\n" captured-prompt))
        (should (string-match-p "Function: my-function" captured-prompt))
        (should (string-match-p "Boundaries:\nPreserve existing behavior" captured-prompt))
        (should (string-match-p "Agent responsibilities:" captured-prompt))
        (should (string-match-p "Verification evidence:" captured-prompt))))))

(ert-deftest ai-code-test-refactor-book-method-dired-skips-technique-selection ()
  "Verify Dired refactoring jumps straight to suggestion mode."
  (with-temp-buffer
    (let ((captured-context nil)
          (captured-tdd-mode nil))
      (cl-letf (((symbol-function 'derived-mode-p)
                 (lambda (&rest modes) (memq 'dired-mode modes)))
                ((symbol-function 'dired-get-marked-files)
                 (lambda (&rest _) '("/repo/src/foo.el" "/repo/test/bar.el")))
                ((symbol-function 'dired-get-filename)
                 (lambda (&optional _localp _no-error) "/repo/src/foo.el"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (ert-fail "completing-read should not be called for Dired refactoring")))
                ((symbol-function 'ai-code--handle-ask-llm-suggestion)
                 (lambda (context tdd-mode)
                   (setq captured-context context)
                   (setq captured-tdd-mode tdd-mode))))
        (ai-code-refactor-book-method)
        (should (equal (plist-get captured-context :dired-targets)
                       '("/repo/src/foo.el" "/repo/test/bar.el")))
        (should (equal (plist-get captured-context :context-description)
                       "for selected files/directories"))
        (should-not captured-tdd-mode)))))

(ert-deftest ai-code-test-value-simplification-second-menu-choice ()
  "Offer value simplification after strategy and dispatch it separately."
  (with-temp-buffer
    (let (choices called)
      (cl-letf (((symbol-function 'ai-code--get-refactoring-context)
                 (lambda () '(:region-active nil)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (setq choices candidates)
                   "Value-driven Simplification"))
                ((symbol-function 'ai-code--handle-value-driven-simplification)
                 (lambda () (setq called t))))
        (ai-code-refactor-book-method)
        (should called)
        (should (equal (cl-subseq choices 0 3)
                       '("Suggest Refactoring Strategy"
                         "Value-driven Simplification" "Extract Method")))))))

(ert-deftest ai-code-test-value-simplification-branch-prompt ()
  "Branch scope records merge-base and worktree choice without editing."
  (with-temp-buffer
    (let (captured)
      (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/repo"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "Current Branch"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feature"))
                ((symbol-function 'ai-code--value-simplification-default-base)
                 (lambda () "origin/main"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional initial _candidates)
                   (if (string-prefix-p "Compare" prompt) initial "merge rules")))
                ((symbol-function 'magit-rev-verify)
                 (lambda (&rest _) t))
                ((symbol-function 'magit-git-string)
                 (lambda (&rest _) "abc123"))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured prompt) t)))
        (ai-code--handle-value-driven-simplification)
        (should (string-match-p "Merge-base commit: abc123" captured))
        (should (string-match-p "Uncommitted changes: excluded" captured))
        (should (string-match-p "Do not include index, working tree" captured))
        (should (string-match-p "Topic: merge rules" captured))
        (should (string-match-p "user makes the keep/simplify/delete decision" captured))
        (should (string-match-p "do not edit code" captured))))))

(ert-deftest ai-code-test-value-simplification-topic-requires-topic ()
  "Repository topic mode asks for a topic and avoids branch operations."
  (with-temp-buffer
    (let (captured)
      (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/repo"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "Repository Topic"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) "config merge"))
                ((symbol-function 'magit-git-string)
                 (lambda (&rest _) (ert-fail "Topic mode should not read branch history")))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured prompt) t)))
        (ai-code--handle-value-driven-simplification)
        (should (string-match-p "Scope: Repository Topic" captured))
        (should (string-match-p "Topic: config merge" captured))
        (should-not (string-match-p "Merge-base commit" captured))))))

(ert-deftest ai-code-test-value-simplification-rejects-empty-topic ()
  "Do not send a repository-wide request with no specified topic."
  (with-temp-buffer
    (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/repo"))
              ((symbol-function 'completing-read) (lambda (&rest _) "Repository Topic"))
              ((symbol-function 'ai-code-read-string) (lambda (&rest _) "  "))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (&rest _) (ert-fail "An empty topic must not be sent"))))
      (should-error (ai-code--handle-value-driven-simplification)
                    :type 'user-error))))

(ert-deftest ai-code-test-value-simplification-includes-worktree-when-chosen ()
  "Make staged, unstaged, and untracked changes explicit when included."
  (with-temp-buffer
    (let (captured)
      (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _dir) "/repo"))
                ((symbol-function 'completing-read) (lambda (&rest _) "Current Branch"))
                ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
                ((symbol-function 'ai-code--value-simplification-default-base)
                 (lambda () "main"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial _candidates) (or initial "")))
                ((symbol-function 'magit-rev-verify) (lambda (&rest _) t))
                ((symbol-function 'magit-git-string) (lambda (&rest _) "abc123"))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'ai-code--get-context-files-string) (lambda () ""))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured prompt) t)))
        (ai-code--handle-value-driven-simplification)
        (should (string-match-p "Uncommitted changes: included" captured))
        (should (string-match-p "staged and unstaged changes" captured))
        (should (string-match-p "relevant untracked files" captured))))))

(ert-deftest ai-code-test-handle-ask-llm-suggestion-dired-includes-selected-files ()
  "Verify Dired refactoring suggestions include selected files."
  (with-temp-buffer
    (let (captured-prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Improve readability and testability"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial-input _candidates)
                   initial-input))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _dir) "/repo/"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text)
                   (setq captured-prompt text)
                   t)))
        (ai-code--handle-ask-llm-suggestion
         '(:region-active nil
           :current-function nil
           :file-name nil
           :dired-targets ("/repo/src/foo.el" "/repo/test/bar.el")
           :context-description "for selected files/directories")
         nil)
        (should (string-match-p "Analyze the code context below" captured-prompt))
        (should (string-match-p "Context: Selected files/directories" captured-prompt))
        (should (string-match-p "\nFiles:\n@src/foo\\.el\n@test/bar\\.el"
                                (subst-char-in-string ?\\ ?/ captured-prompt)))))))

(ert-deftest ai-code-test-handle-ask-llm-suggestion-offers-common-refactoring-goals ()
  "Verify refactoring suggestion prompt selects a short description first."
  (with-temp-buffer
    (let (captured-short-descriptions captured-selected-description
          captured-read-string-initial-input captured-prompt)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial-input _candidates)
                   (setq captured-read-string-initial-input initial-input)
                   "Custom edited prompt"))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq captured-short-descriptions collection)
                   (setq captured-selected-description "Reduce complexity")
                   captured-selected-description))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (text)
                   (setq captured-prompt text)
                   t)))
        (ai-code--handle-ask-llm-suggestion
         '(:region-active nil
           :current-function "my-function"
           :file-name "/repo/src/foo.el"
           :dired-targets nil)
         nil)
        (should (equal captured-short-descriptions
                       '("General refactoring analysis"
                         "Improve readability and testability"
                         "Reduce complexity"
                         "Remove duplication"
                         "Clarify naming and responsibilities"
                         "Improve architectural coherence")))
        (should (equal captured-selected-description "Reduce complexity"))
        (should (equal captured-read-string-initial-input
                       "Analyze the code context below. Focus on reducing complexity and simplifying control flow. Do not change code logic. Suggest the most impactful refactoring technique and explain why."))
        (should (string-match-p "Custom edited prompt Context: Function 'my-function'"
                                captured-prompt))))))

(ert-deftest ai-code-test-handle-ask-llm-suggestion-default-prompt-mentions-easy-to-understand ()
  "Verify the default refactoring prompt mentions making code easy to understand."
  (with-temp-buffer
    (let (captured-read-string-initial-input)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) ai-code--refactoring-suggestion-default-label))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional initial-input _candidates)
                   (setq captured-read-string-initial-input initial-input)
                   initial-input))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (_text) t)))
        (ai-code--handle-ask-llm-suggestion
         '(:region-active nil
           :current-function "my-function"
           :file-name "/repo/src/foo.el"
           :dired-targets nil)
         nil)
        (should (string-match-p "easy to understand"
                                captured-read-string-initial-input))))))

(ert-deftest ai-code-test-architectural-coherence-suggestion ()
  "Coherence analysis keeps editable input concise and appends shared guidance."
  (with-temp-buffer
    (let (captured initial)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _)
                   (should (member "Improve architectural coherence" candidates))
                   "Improve architectural coherence"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt &optional value &rest _)
                   (setq initial value)))
                ((symbol-function 'ai-code--refactoring-context-files-string)
                 (lambda (_context) "\nFiles:\n@src/foo.el"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured prompt) t)))
        (ai-code--handle-ask-llm-suggestion
         '(:region-active t :region-text "(foo)" :current-function "foo")
         t)
        (should (< (length initial) 300))
        (should-not (string-match-p "\n" initial))
        (dolist (text '("architectural coherence" "future change cost"
                        "no change"))
          (should (string-match-p (regexp-quote text) initial)))
        (dolist (text '("future change cost" "competing models"
                        "unfinished migrations" "intentional differences"
                        "guardrails" "actual code" "no change"
                        "do not edit code"
                        "Selected code region" "@src/foo.el" "(foo)"
                        "tests that would verify"))
          (should (string-match-p (regexp-quote text) captured)))))))

(ert-deftest ai-code-test-coherence-guidance-reused-in-value-simplification ()
  "Value simplification reuses the same coherence lens and keeps human control."
  (should (string-match-p
           (regexp-quote ai-code--architectural-coherence-guidance)
           ai-code--value-simplification-discussion))
  (should (string-match-p "Ask ONE high-value question at a time"
                          ai-code--value-simplification-discussion))
  (should (string-match-p "user makes the keep/simplify/delete decision"
                          ai-code--value-simplification-discussion))
  (should (string-match-p "coherence"
                          ai-code--refactoring-suggestion-default-instruction)))

(ert-deftest ai-code-test-value-simplification-compares-only-real-trade-offs ()
  "Give direct advice for clear cases and let users weigh real alternatives."
  (dolist (expected '("user effort" "recommend it directly"
                      "two viable options" "without ranking them"
                      "Wait for the user's answer before recommending"
                      "do not invent alternatives"))
    (should (string-match-p (regexp-quote expected)
                            ai-code--value-simplification-discussion))))

(ert-deftest ai-code-test-tdd-cycle-choice-8-dispatches-simplify-tests ()
  "The new branch-scoped action is appended without renumbering stages."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let (called)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (should (equal (car (last choices)) "8. Simplify Test"))
                   "8. Simplify Test"))
                ((symbol-function 'ai-code--simplify-tests-stage)
                 (lambda () (setq called t))))
        (ai-code-tdd-cycle)
        (should called)))))

(ert-deftest ai-code-test-simplify-tests-scope-and-prompt-policy ()
  "Send an editable, merge-base-scoped request without TDD suffixes."
  (with-temp-buffer
    (let (sent)
      (cl-letf (((symbol-function 'ai-code--git-root)
                 (lambda (&rest _) "/repo/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feature"))
                ((symbol-function 'ai-code--value-simplification-default-base)
                 (lambda () "origin/main"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_prompt initial &rest _)
                   (should (equal initial "origin/main"))
                   "origin/develop"))
                ((symbol-function 'magit-rev-verify)
                 (lambda (ref)
                   (should (equal ref "origin/develop"))
                   t))
                ((symbol-function 'magit-git-string)
                 (lambda (&rest args)
                   (should (equal default-directory "/repo/"))
                   (should (equal args '("merge-base" "origin/develop" "HEAD")))
                   "abc123"))
                ((symbol-function 'ai-code--read-prompt)
                 (lambda (_label prompt &optional _force)
                   (dolist (needle '("Current branch: feature"
                                     "Selected base: origin/develop"
                                     "Merge-base commit: abc123"
                                     "staged and unstaged"
                                     "untracked"
                                     "distinct behaviors"
                                     "before and after"
                                     "mutation"
                                     "pre-existing tests"))
                     (should (string-search needle prompt)))
                   "Edited request"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt &rest _)
                   (should ai-code--prompt-project-only)
                   (should-not ai-code-use-prompt-suffix)
                   (should-not ai-code-prompt-preprocess-filepaths)
                   (setq sent prompt))))
        (let ((ai-code-use-prompt-suffix t)
              (ai-code-prompt-preprocess-filepaths t))
          (ai-code--simplify-tests-stage)
          (should ai-code-use-prompt-suffix)
          (should ai-code-prompt-preprocess-filepaths))
        (should (string-prefix-p "Edited request" sent))
        (should (string-search "abc123" sent))
        (should (string-search "Do not modify production code" sent))
        (should (string-search "do not weaken assertions" sent))))))

(ert-deftest ai-code-test-simplify-tests-invalid-scope-does-not-send ()
  "Reject missing repositories, detached HEAD and invalid comparison bases."
  (with-temp-buffer
    (cl-letf (((symbol-function 'ai-code--read-prompt)
               (lambda (&rest _) (ert-fail "Invalid scope reached prompt")))
              ((symbol-function 'ai-code--git-root) (lambda (&rest _) nil)))
      (should-error (ai-code--simplify-tests-stage) :type 'user-error))
    (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&rest _) "/repo/"))
              ((symbol-function 'magit-get-current-branch) (lambda () nil))
              ((symbol-function 'ai-code--read-prompt)
               (lambda (&rest _) (ert-fail "Detached HEAD reached prompt"))))
      (should-error (ai-code--simplify-tests-stage) :type 'user-error))
    (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&rest _) "/repo/"))
              ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
              ((symbol-function 'ai-code--value-simplification-default-base)
               (lambda () nil))
              ((symbol-function 'ai-code-read-string) (lambda (&rest _) "bad"))
              ((symbol-function 'magit-rev-verify) (lambda (&rest _) nil))
              ((symbol-function 'ai-code--read-prompt)
               (lambda (&rest _) (ert-fail "Invalid base reached prompt"))))
      (should-error (ai-code--simplify-tests-stage) :type 'user-error))))

(ert-deftest ai-code-test-simplify-tests-no-merge-base-or-cancel ()
  "No prompt is sent without a merge-base or after cancellation."
  (with-temp-buffer
    (let (merge-base)
      (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&rest _) "/repo/"))
                ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
                ((symbol-function 'ai-code--value-simplification-default-base)
                 (lambda () "main"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_label initial &rest _) initial))
                ((symbol-function 'magit-rev-verify) (lambda (&rest _) t))
                ((symbol-function 'magit-git-string)
                 (lambda (&rest _) merge-base))
                ((symbol-function 'ai-code--read-prompt)
                 (lambda (&rest _) nil))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _) (ert-fail "Invalid or cancelled request sent"))))
        (should-error (ai-code--simplify-tests-stage) :type 'user-error)
        (setq merge-base "abc123")
        (ai-code--simplify-tests-stage)))))

(provide 'test_ai-code-agile)
;;; test_ai-code-agile.el ends here
