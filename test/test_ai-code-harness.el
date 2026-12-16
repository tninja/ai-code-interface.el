;;; test_ai-code-harness.el --- Tests for ai-code-harness.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for harness generation and prompt suffix helpers.

;;; Code:

(require 'ert)
(require 'cl-lib)

(require 'ai-code-harness)

(defvar ai-code-mcp-agent-enabled-backends nil)
(defvar ai-code--tdd-run-test-after-each-stage-instruction)
(defvar ai-code-use-prompt-suffix)
(defvar ai-code-prompt-suffix)
(defvar ai-code-grill-me-enabled)
(defvar ai-code--prompt-origin-command)

(ert-deftest ai-code-test-grill-is-owned-by-harness ()
  "Test that the Grill provider is implemented by the harness module."
  (should (featurep 'ai-code-harness))
  (should (fboundp 'ai-code--grill-me-suffix-provider))
  (should-not (locate-library "ai-code-grill")))

;;;; Grill Harness

(ert-deftest ai-code-test-grill-bundled-prompt-keeps-safety-and-rounds ()
  "Bundled Grill prompt supports rounds and independent fact-finding."
  (with-temp-buffer
    (insert-file-contents (ai-code--grill-me-harness-file))
    (let ((prompt (buffer-string)))
      (dolist (phrase '("design tree" "frontier" "❓" "➡️"
                        "replying \"yes\"" "fresh context windows"
                        "Do not delay independent frontier questions"
                        "important branches" "Do not modify code"
                        "explicitly confirms"))
        (should (string-match-p (regexp-quote phrase) prompt))))))


(defun ai-code-harness-test--clean-emacs-result (form)
  "Run FORM in a clean batch Emacs and return its exit code and output."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (root (file-name-as-directory
                (expand-file-name default-directory)))
         (stubs (expand-file-name "test/stubs" root)))
    (with-temp-buffer
      (let ((exit-code
             (call-process emacs nil (current-buffer) nil
                           "-Q" "--batch"
                           "-L" root
                           "-L" stubs
                           "--eval" form)))
        (list exit-code (buffer-string))))))

(defun ai-code-harness-test--error-reported-p (output)
  "Return non-nil when OUTPUT contains an Emacs \"Error:\" report.
The match is case sensitive on purpose: `case-fold-search' defaults to t
in batch mode, so a case-insensitive search also matches lower-case
\"error:\" text in platform noise the inferior Emacs writes to stderr."
  (let ((case-fold-search nil))
    (string-match-p "Error:" output)))

(defun ai-code-harness-test--grill-context (origin-command)
  "Return a Grill prompt context for ORIGIN-COMMAND."
  (ai-code--make-prompt-context
   :prompt-text "prompt"
   :origin-command origin-command))

(ert-deftest ai-code-test-harness-loads-after-agile-without-recursion ()
  "Loading Agile first should install Harness without recursive loads."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-harness-test--clean-emacs-result
         (concat
          "(progn "
          "(setq load-prefer-newer t) "
          "(setq ai-code-test--agile-load-count 0) "
          "(add-hook 'after-load-functions "
          "(lambda (file) "
          "(when (string= (file-name-base file) \"ai-code-agile\") "
          "(setq ai-code-test--agile-load-count "
          "(1+ ai-code-test--agile-load-count))))) "
          "(require 'ai-code-agile) "
          "(unless (= ai-code-test--agile-load-count 1) "
          "(error \"Expected ai-code-agile to load once, got %d\" "
          "ai-code-test--agile-load-count)) "
          "(unless (and (featurep 'ai-code-agile) "
          "(featurep 'ai-code-change) "
          "(featurep 'ai-code-harness) "
          "(memq #'ai-code--grill-me-suffix-provider "
          "ai-code-prompt-suffix-functions) "
          "(advice-member-p #'ai-code--with-grill-me-origin "
          "'ai-code-code-change)) "
          "(kill-emacs 1)))"))))
    (should (equal exit-code 0))
    (should-not (ai-code-harness-test--error-reported-p output))))

(ert-deftest ai-code-test-grill-autoloaded-entry-loads-harness ()
  "Loading an autoloaded entry module should install the Grill provider."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-harness-test--clean-emacs-result
         (concat
          "(progn "
          "(setq load-prefer-newer t) "
          "(load \"ai-code-autoloads.el\" nil nil t) "
          "(require 'ai-code-change) "
          "(unless (and (featurep 'ai-code-harness) "
          "(not (featurep 'ai-code-grill)) "
          "(memq #'ai-code--grill-me-suffix-provider "
          "ai-code-prompt-suffix-functions) "
          "(fboundp 'ai-code--apply-prompt-suffixes) "
          "(advice-member-p #'ai-code--with-grill-me-origin "
          "'ai-code-code-change)) "
          "(kill-emacs 1)))"))))
    (should (equal exit-code 0))
    (should-not (ai-code-harness-test--error-reported-p output))))

(ert-deftest ai-code-test-grill-harness-reload-removes-legacy-prompt-advice ()
  "Reloading the harness should remove legacy Grill prompt advice."
  (let ((was-fboundp (fboundp 'ai-code--with-optional-grill-me))
        (original-function
         (when (fboundp 'ai-code--with-optional-grill-me)
           (symbol-function 'ai-code--with-optional-grill-me))))
    (unwind-protect
        (progn
          (fset 'ai-code--with-optional-grill-me
                (lambda (orig-fun prompt-text)
                  (funcall orig-fun prompt-text)))
          (advice-add 'ai-code--insert-prompt
                      :around #'ai-code--with-optional-grill-me)
          (load (locate-library "ai-code-harness") nil nil t)
          (should-not
           (advice-member-p #'ai-code--with-optional-grill-me
                            'ai-code--insert-prompt)))
      (advice-remove 'ai-code--insert-prompt
                     #'ai-code--with-optional-grill-me)
      (if was-fboundp
          (fset 'ai-code--with-optional-grill-me original-function)
        (fmakunbound 'ai-code--with-optional-grill-me)))))

(ert-deftest ai-code-test-grill-disabled-keeps-prompt ()
  "Disabling Grill should omit its prompt suffix."
  (let ((ai-code-grill-me-enabled nil)
        (context (ai-code-harness-test--grill-context
                  'ai-code-code-change)))
    (should-not (ai-code--grill-me-suffix-provider context))))

(ert-deftest ai-code-test-grill-ignores-other-commands ()
  "Commands outside the Grill set should not ask about clarification."
  (let ((ai-code-grill-me-enabled t)
        (context (ai-code-harness-test--grill-context 'ai-code-explain)))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _args)
                 (ert-fail "Should not ask for unrelated commands"))))
      (should-not (ai-code--grill-me-suffix-provider context)))))

(ert-deftest ai-code-test-grill-declined-keeps-prompt ()
  "Declining Grill should omit its prompt suffix."
  (let ((ai-code-grill-me-enabled t)
        (context (ai-code-harness-test--grill-context
                  'ai-code-ask-question)))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _args) nil)))
      (should-not (ai-code--grill-me-suffix-provider context)))))

(ert-deftest ai-code-test-grill-accepted-returns-reference ()
  "Accepting Grill should reference the bundled interview and docs guidance."
  (let ((ai-code-grill-me-enabled t)
        (context (ai-code-harness-test--grill-context
                  'ai-code-send-command))
        (harness-file (ai-code--grill-me-harness-file))
        questions)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question) (push question questions) t))
              ((symbol-function 'ai-code--git-root) (lambda (&rest _) nil)))
      (should (string-search (concat "@" harness-file ".")
                             (ai-code--grill-me-suffix-provider context)))
      (should (equal questions '("Grill me before acting? "))))
    (with-temp-buffer
      (insert-file-contents harness-file)
      (let ((prompt (buffer-string)))
        (dolist (phrase '("current worktree" "GLOSSARY-MAP.md" "GLOSSARY.md"
                          "CONTEXT.md" "docs/adr/" "continue the interview"
                          "read-only requests" "explicit permission"
                          "hard to reverse" "surprising without context"
                          "genuine trade-off" "does not authorize implementation"))
          (should (string-search phrase prompt)))))))

(ert-deftest ai-code-test-grill-direct-command-bypasses-question ()
  "A direct slash command should bypass Grill unchanged."
  (let ((ai-code-grill-me-enabled t)
        (this-command 'ai-code-send-command)
        executed-command)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _args)
                 (ert-fail "Direct commands should not ask about Grill")))
              ((symbol-function 'ai-code--execute-command)
               (lambda (command) (setq executed-command command))))
      (ai-code--insert-prompt "/status")
      (should (equal executed-command "/status")))))

(ert-deftest ai-code-test-grill-preserves-origin-across-prompt-editing ()
  "Grill should retain the entry command while the prompt is edited."
  (let ((ai-code-grill-me-enabled t)
        (this-command 'ai-code-ask-question)
        asked)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _args)
                 (setq asked t)
                 nil)))
      (ai-code--with-grill-me-origin
       (lambda ()
         (setq this-command 'helm-maybe-exit-minibuffer)
         (ai-code--grill-me-suffix-provider
          (ai-code--prompt-context-for-text "prompt"))))
      (should asked))))

(ert-deftest ai-code-test-grill-installs-entry-advice-idempotently ()
  "Installing Grill entry advice twice should still ask only once."
  (let ((ai-code--grill-me-commands '(ai-code--test-grill-entry))
        (ai-code-grill-me-enabled t)
        (this-command 'ai-code--test-grill-entry)
        (ask-count 0))
    (unwind-protect
        (progn
          (fset 'ai-code--test-grill-entry
                (lambda ()
                  (setq this-command 'helm-maybe-exit-minibuffer)
                  (ai-code--grill-me-suffix-provider
                   (ai-code--prompt-context-for-text "prompt"))))
          (ai-code--install-grill-me-command-advice)
          (ai-code--install-grill-me-command-advice)
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _args)
                       (cl-incf ask-count)
                       nil)))
            (funcall (symbol-function 'ai-code--test-grill-entry)))
          (should (= ask-count 1)))
      (advice-remove 'ai-code--test-grill-entry
                     #'ai-code--with-grill-me-origin)
      (fmakunbound 'ai-code--test-grill-entry))))

(ert-deftest ai-code-test-grill-installs-entry-advice-after-late-command-loading ()
  "Loading a Grill command later should install its entry advice."
  (let ((was-fboundp (fboundp 'ai-code-send-command))
        (original-function (when (fboundp 'ai-code-send-command)
                             (symbol-function 'ai-code-send-command)))
        (original-features features)
        (after-load-alist (copy-tree after-load-alist))
        (ai-code--grill-me-commands '(ai-code-send-command)))
    (unwind-protect
        (progn
          (setq features (delq 'ai-code (copy-sequence features)))
          (fset 'ai-code-send-command (lambda (&optional _arg)))
          (provide 'ai-code)
          (should (advice-member-p #'ai-code--with-grill-me-origin
                                   'ai-code-send-command)))
      (setq features original-features)
      (advice-remove 'ai-code-send-command #'ai-code--with-grill-me-origin)
      (if was-fboundp
          (fset 'ai-code-send-command original-function)
        (fmakunbound 'ai-code-send-command)))))

(ert-deftest ai-code-test-resolve-tdd-suffix-includes-strict-stage-contract ()
  "Test that TDD suffix names Red and Green stages and forbids skipping."
  (let ((ai-code--tdd-test-pattern-instruction ""))
    (let ((suffix (ai-code--test-after-code-change--resolve-tdd-suffix)))
      (should (string-match-p "Do not skip stages" suffix))
      (should (string-match-p "Stage 1 - Red" suffix))
      (should (string-match-p "Stage 2 - Green" suffix))
      (should (string-match-p "Do not refactor during Green" suffix)))))

(ert-deftest ai-code-test-resolve-tdd-suffix-requires-reproducible-random-tests ()
  "Test that TDD suffix requires deterministic handling of random test data."
  (let ((suffix (ai-code--test-after-code-change--resolve-tdd-suffix)))
    (should (string-match-p "small set of high-value tests" suffix))
    (should (string-match-p "duplicate tests" suffix))
    (should (string-match-p "fixing the random seed" suffix))
    (should (string-match-p "random numbers or UUIDs" suffix))
    (should (string-match-p "deterministic fixtures" suffix))))

(ert-deftest ai-code-test-resolve-tdd-suffix-reuses-shared-each-stage-instruction ()
  "Test that TDD suffix can reuse shared each-stage instruction when available."
  (let ((ai-code--tdd-test-pattern-instruction "")
        (ai-code--tdd-run-test-after-each-stage-instruction
         " SHARED_EACH_STAGE_TEST_INSTRUCTION"))
    (should (string-match-p "SHARED_EACH_STAGE_TEST_INSTRUCTION"
                            (ai-code--test-after-code-change--resolve-tdd-suffix)))))

(ert-deftest ai-code-test-auto-test-harness-reference-suffix-tells-ai-to-use-local-harness ()
  "Test that harness reference prompt tells AI to read and use the harness."
  (let* ((temp-root (make-temp-file "ai-code-harness-root-" t))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (project-root (expand-file-name "project/" temp-root))
         (ai-code-mcp-agent-enabled-backends '(codex))
         (ai-code-selected-backend 'codex)
         (ai-code--tdd-test-pattern-instruction ""))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (make-directory project-root t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file)))
                  ((symbol-function 'ai-code--git-root)
                   (lambda (&optional _dir) project-root)))
            (let ((suffix (ai-code--auto-test-harness-reference-suffix 'tdd-with-refactoring))
                  (expected-file (expand-file-name
                                  "prompt/tdd-with-refactoring-diagnostics.v1.md"
                                  package-dir)))
              (should (string-match-p "Read the local harness file:" suffix))
              (should (string-match-p "Read the local harness file: @" suffix))
              (should (string-match-p "Use its instructions for this work\\." suffix))
              (should (string-match-p (regexp-quote expected-file) suffix))
              (should (file-exists-p expected-file))
              (should-not (file-directory-p
                           (expand-file-name ".ai.code.files/harness/" project-root))))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-resolve-tdd-suffix-includes-diagnostics-first-loop ()
  "Test that TDD suffix requires diagnostics checks before completion."
  (let ((ai-code--tdd-test-pattern-instruction "")
        (case-fold-search nil)
        (ai-code-mcp-agent-enabled-backends '(codex))
        (ai-code-selected-backend 'codex))
    (let ((suffix (ai-code--test-after-code-change--resolve-tdd-suffix)))
      (should (string-match-p "get_diagnostics" suffix))
      (should (string-match-p "get_diagnostics MCP tool" suffix))
      (should (string-match-p "baseline" suffix))
      (should (string-match-p "no new diagnostics" suffix))
      (should (string-match-p "diagnostics_baseline" suffix))
      (should (string-match-p "since=\"baseline\"" suffix))
      (should (string-match-p "clean" suffix)))))

(ert-deftest ai-code-test-resolve-tdd-suffix-omits-diagnostics-for-non-mcp-backend ()
  "Test that TDD suffix omits diagnostics for unsupported backends."
  (let ((ai-code--tdd-test-pattern-instruction "")
        (ai-code-mcp-agent-enabled-backends '(codex))
        (ai-code-selected-backend 'gemini))
    (let ((suffix (ai-code--test-after-code-change--resolve-tdd-suffix)))
      (should-not (string-match-p "get_diagnostics" suffix))
      (should-not (string-match-p "no new diagnostics" suffix)))))

(ert-deftest ai-code-test-maybe-append-diagnostics-harness-instruction-preserves-nil-suffix ()
  "Test that diagnostics harness logic preserves a nil suffix."
  (let ((ai-code-selected-backend 'codex)
        (ai-code-mcp-agent-enabled-backends '(codex)))
    (should-not (ai-code--maybe-append-diagnostics-harness-instruction nil))
    (should-not (ai-code--maybe-append-diagnostics-harness-instruction nil t))))

(ert-deftest ai-code-test-auto-test-harness-directory-defaults-to-package-prompt ()
  "Test that harness directory defaults to the package `prompt/' directory."
  (let* ((temp-root (file-truename (make-temp-file "ai-code-harness-root-" t)))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir)))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file))))
            (should (equal (expand-file-name "prompt/" package-dir)
                           (ai-code--auto-test-harness-directory)))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-ensure-auto-test-harness-prompt-directory-creates-package-prompt ()
  "Test that harness directory creation creates package `prompt/'."
  (let* ((temp-root (file-truename (make-temp-file "ai-code-harness-root-" t)))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (expected-directory (expand-file-name "prompt/" package-dir)))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file))))
            (should (equal expected-directory
                           (ai-code--ensure-auto-test-harness-prompt-directory)))
            (should (file-directory-p expected-directory))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-ensure-auto-test-harness-file-preserves-bundled-prompt ()
  "Test that existing package prompt files are not overwritten."
  (let* ((temp-root (file-truename (make-temp-file "ai-code-harness-root-" t)))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (prompt-file (expand-file-name "prompt/test-after-change.v1.md"
                                        package-dir))
         (bundled-content "Bundled prompt content\n")
         (ai-code-selected-backend 'gemini))
    (unwind-protect
        (progn
          (make-directory (file-name-directory prompt-file) t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (with-temp-file prompt-file
            (insert bundled-content))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file))))
            (should (equal prompt-file
                           (ai-code--ensure-auto-test-harness-file
                            'test-after-change)))
            (with-temp-buffer
              (insert-file-contents prompt-file)
              (should (equal bundled-content (buffer-string))))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-ensure-auto-test-harness-file-generates-missing-prompt ()
  "Test that missing package prompt files are generated on demand."
  (let* ((temp-root (file-truename (make-temp-file "ai-code-harness-root-" t)))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (prompt-file (expand-file-name "prompt/test-after-change.v1.md"
                                        package-dir))
         (ai-code-selected-backend 'gemini))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (should-not (file-exists-p prompt-file))
          (let ((ai-code-mcp-agent-enabled-backends nil))
            (let ((expected-content
                   (concat (ai-code--auto-test-inline-suffix-for-type
                            'test-after-change)
                           "\n")))
              (cl-letf (((symbol-function 'locate-library)
                         (lambda (library &rest _args)
                           (and (string= library "ai-code") package-main-file))))
                (should (equal prompt-file
                               (ai-code--ensure-auto-test-harness-file
                                'test-after-change)))
                (should (file-exists-p prompt-file))
                (with-temp-buffer
                  (insert-file-contents prompt-file)
                  (should (equal expected-content (buffer-string))))))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-auto-test-harness-reference-suffix-falls-back-on-file-error ()
  "Test that harness suffix falls back to inline text when file generation fails."
  (let ((ai-code-mcp-agent-enabled-backends nil)
        (ai-code-selected-backend 'gemini)
        (ai-code--tdd-test-pattern-instruction ""))
    (cl-letf (((symbol-function 'ai-code--ensure-auto-test-harness-file)
               (lambda (&rest _args)
                 (signal 'file-error '("Permission denied")))))
      (let ((inline-suffix (ai-code--auto-test-inline-suffix-for-type
                            'test-after-change)))
        (should (equal inline-suffix
                       (ai-code--auto-test-harness-reference-suffix
                        'test-after-change)))))))

(ert-deftest ai-code-test-auto-test-inline-test-after-change-suffix-requires-reproducible-random-tests ()
  "Test that test-after-change suffix requires deterministic random test data."
  (let ((suffix (ai-code--auto-test-inline-suffix-for-type 'test-after-change)))
    (should (string-match-p "small set of high-value tests" suffix))
    (should (string-match-p "duplicate tests" suffix))
    (should (string-match-p "fixing the random seed" suffix))
    (should (string-match-p "random numbers or UUIDs" suffix))
    (should (string-match-p "deterministic fixtures" suffix))))

(ert-deftest ai-code-test-auto-test-harness-prompt-path-uses-repo-relative-path ()
  "Test that harness prompt path becomes a repo-relative path."
  (let* ((temp-root (make-temp-file "ai-code-harness-root-" t))
         (harness-file (expand-file-name "prompt/tdd.v1.md" temp-root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory harness-file) t)
          (with-temp-file harness-file
            (insert "harness"))
          (cl-letf (((symbol-function 'ai-code--git-root)
                     (lambda (&optional _dir) temp-root)))
            (should (equal "prompt/tdd.v1.md"
                           (ai-code--auto-test-harness-prompt-path harness-file)))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-auto-test-harness-prompt-path-keeps-sibling-path-absolute ()
  "Test that sibling paths with a shared prefix are not treated as repo-local."
  (let* ((temp-root (make-temp-file "ai-code-harness-parent-" t))
         (git-root (directory-file-name (expand-file-name "repo/" temp-root)))
         (external-root (expand-file-name "repo-cache/" temp-root))
         (harness-file (expand-file-name "harness/tdd.v1.md" external-root)))
    (unwind-protect
        (progn
          (make-directory git-root t)
          (make-directory (file-name-directory harness-file) t)
          (with-temp-file harness-file
            (insert "harness"))
          (cl-letf (((symbol-function 'ai-code--git-root)
                     (lambda (&optional _dir) git-root)))
            (should (equal harness-file
                           (ai-code--auto-test-harness-prompt-path harness-file)))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-auto-test-harness-directory-docs-avoid-project-cache ()
  "Test that harness directory docs do not mention project-local cache fallback."
  (should (string-match-p "package installation"
                          (documentation 'ai-code--auto-test-harness-directory)))
  (should-not
   (string-match-p ".ai.code.files"
                   (documentation 'ai-code--auto-test-harness-directory))))

(ert-deftest ai-code-test-autoloads-load-with-harness-custom-omitted ()
  "Test that loading autoloads does not bind harness-only test suffix customs."
  (let* ((autoload-file (expand-file-name "ai-code-autoloads.el" default-directory))
         (symbols '(ai-code-auto-test-suffix
                    ai-code-test-after-code-change-suffix))
         (saved-states
          (mapcar (lambda (symbol)
                    (list symbol
                          (boundp symbol)
                          (when (boundp symbol)
                            (symbol-value symbol))))
                  symbols)))
    (unwind-protect
        (progn
          (mapc #'makunbound symbols)
          (should
           (eq 'loaded
               (condition-case nil
                   (progn
                     (load autoload-file nil t)
                     'loaded)
                 (error 'failed))))
          (should-not (boundp 'ai-code-auto-test-suffix))
          (should-not (boundp 'ai-code-test-after-code-change-suffix)))
      (dolist (state saved-states)
        (pcase-let ((`(,symbol ,was-bound ,value) state))
          (if was-bound
              (set symbol value)
            (makunbound symbol)))))))

(ert-deftest ai-code-test-set-auto-test-type-ask-me-clears-persistent-suffix ()
  "Test that setting auto test type to ask-me clears the persistent suffix."
  (let ((ai-code-auto-test-suffix "old")
        (ai-code-auto-test-type nil)
        (ai-code--tdd-test-pattern-instruction nil))
    (ai-code--apply-auto-test-type 'ask-me)
    (should (eq 'ask-me ai-code-auto-test-type))
    (should-not ai-code-auto-test-suffix)))

(ert-deftest ai-code-test-set-auto-test-type-off-clears-persistent-suffix ()
  "Test that turning off auto test type clears the persistent suffix."
  (let ((ai-code-auto-test-suffix "old")
        (ai-code-auto-test-type 'ask-me))
    (ai-code--apply-auto-test-type nil)
    (should-not ai-code-auto-test-type)
    (should-not ai-code-auto-test-suffix)))

(ert-deftest ai-code-test-resolve-test-after-change-suffix-includes-diagnostics-for-mcp-backend ()
  "Test that test-after-change suffix points to the diagnostics harness file."
  (let* ((temp-root (make-temp-file "ai-code-harness-root-" t))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (project-root (expand-file-name "project/" temp-root))
         (ai-code-auto-test-type 'test-after-change)
         (ai-code-mcp-agent-enabled-backends '(codex))
         (ai-code-selected-backend 'codex))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (make-directory project-root t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file)))
                  ((symbol-function 'ai-code--git-root)
                   (lambda (&optional _dir) project-root)))
            (let ((suffix (ai-code--resolve-auto-test-suffix-for-send))
                  (expected-file (expand-file-name
                                  "prompt/test-after-change-diagnostics.v1.md"
                                  package-dir)))
              (should (string-match-p (regexp-quote expected-file) suffix))
              (should (file-exists-p expected-file))
              (should-not (file-directory-p
                           (expand-file-name ".ai.code.files/harness/" project-root))))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-resolve-test-after-change-suffix-omits-diagnostics-for-non-mcp-backend ()
  "Test that unsupported backends use the non-diagnostics harness variant."
  (let* ((temp-root (make-temp-file "ai-code-harness-root-" t))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (project-root (expand-file-name "project/" temp-root))
         (ai-code-auto-test-type 'test-after-change)
         (ai-code-mcp-agent-enabled-backends '(codex))
         (ai-code-selected-backend 'gemini))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (make-directory project-root t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file)))
                  ((symbol-function 'ai-code--git-root)
                   (lambda (&optional _dir) project-root)))
            (let ((suffix (ai-code--resolve-auto-test-suffix-for-send))
                  (expected-file (expand-file-name
                                  "prompt/test-after-change.v1.md"
                                  package-dir)))
              (should (string-match-p (regexp-quote expected-file) suffix))
              (should-not (string-match-p "diagnostics.v1.md" suffix))
              (should (file-exists-p expected-file)))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-off ()
  "Test that off mode never resolves a send-time auto test type."
  (let ((ai-code-auto-test-type nil))
    (should-not (ai-code--resolve-auto-test-type-for-send))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-legacy-persistent-modes ()
  "Test that legacy persistent auto test modes still resolve at send time."
  (dolist (mode '(test-after-change tdd tdd-with-refactoring))
    (let ((ai-code-auto-test-type mode))
      (should (eq mode
                  (ai-code--resolve-auto-test-type-for-send))))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-ask-me ()
  "Test that ask-me mode resolves by interactive per-send selection."
  (let ((ai-code-auto-test-type 'ask-me))
    (cl-letf (((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () 'tdd)))
      (should (eq 'tdd (ai-code--resolve-auto-test-type-for-send))))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-ask-me-gptel-non-code-change ()
  "Test that ask-me mode skips selection when GPTel classifies non-code change."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt t))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'non-code-change))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () (ert-fail "Should not ask test type for non-code prompts."))))
      (should (eq nil (ai-code--resolve-auto-test-type-for-send "Explain this function"))))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-ask-me-gptel-code-change ()
  "Test that ask-me mode prompts user to select test type when GPTel classifies code change."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt t))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'code-change))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () 'test-after-change)))
      (should (eq 'test-after-change
                  (ai-code--resolve-auto-test-type-for-send "Refactor this function"))))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-ask-me-gptel-unknown-fallback ()
  "Test that ask-me mode falls back to interactive selection when GPTel is unknown."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt t))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'unknown))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () 'test-after-change)))
      (should (eq 'test-after-change
                  (ai-code--resolve-auto-test-type-for-send "Please update code"))))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-ask-me-simple-question-match-skips-gptel ()
  "Test that question-only prompt markers skip GPTel classification."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt t))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text)
                 (ert-fail "Should not call GPTel for question-only prompt markers.")))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda ()
                 (ert-fail "Should not ask test type for question-only prompts."))))
      (should-not
       (ai-code--resolve-auto-test-type-for-send
        "Explain this function\nNote: This is a question only - please do not modify the code.")))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-question-skips-when-gptel-disabled ()
  "Test that local question markers bypass ask-me without GPTel."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt nil))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text)
                 (ert-fail "Should not call GPTel for a local question marker.")))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda ()
                 (ert-fail "Should not ask test type for a question."))))
      (should-not
       (ai-code--resolve-auto-test-type-for-send
        "Explain this function\nNote: This is a question only - please do not modify the code.")))))

(ert-deftest ai-code-test-resolve-auto-test-type-for-send-unknown-asks-without-gptel ()
  "Test that an unknown prompt preserves ask-me when GPTel is disabled."
  (let ((ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt nil)
        (choice-count 0))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text)
                 (ert-fail "Should not call GPTel when classification is disabled.")))
              ((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda ()
                 (cl-incf choice-count)
                 'test-after-change)))
      (should (eq 'test-after-change
                  (ai-code--resolve-auto-test-type-for-send
                   "Take a look at this repository.")))
      (should (= 1 choice-count)))))

(ert-deftest ai-code-test-simple-classifier-treats-todo-question-brief-as-non-code-change ()
  "Test that the TODO Ask question brief bypasses code-change routing."
  (let ((prompt (ai-code--compose-question-brief
                 :goal "Why does this TODO exist?"
                 :scope "Current file: ai-code-change.el"
                 :instruction ai-code-change--ask-question-note)))
    (should (eq 'non-code-change
                (ai-code--simple-classify-prompt-code-change prompt)))))

(defconst ai-code-test--github-non-prompt-review-modes
  '(review-current-branch-with-difftastic
    generate-diff-file
    explain-code-change)
  "Review modes that do not build a GitHub analysis prompt themselves.")

(defun ai-code-test--github-prompt-for-review-mode (review-mode)
  "Return the generated init prompt for REVIEW-MODE."
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _args) nil)))
    (if (eq review-mode 'send-current-branch-pr)
        (ai-code--build-send-current-branch-pr-init-prompt
         'gh-cli "feature" "main")
      (ai-code--build-pr-init-prompt
       'gh-cli "https://example.test/owner/repo/pull/1" review-mode))))

(defun ai-code-test--github-analysis-prompts ()
  "Return one generated prompt per analysis-only GitHub review mode."
  (mapcar #'ai-code-test--github-prompt-for-review-mode
          (seq-remove
           (lambda (review-mode)
             (memq review-mode ai-code-test--github-non-prompt-review-modes))
           (mapcar #'cdr ai-code-github--pull-or-review-pr-mode-alist))))

(ert-deftest ai-code-test-github-review-modes-all-carry-analysis-only-note ()
  "Test that every prompt-building GitHub review mode marks its prompt.
This guards against drift when a new review mode is added."
  (dolist (review-mode (mapcar #'cdr ai-code-github--pull-or-review-pr-mode-alist))
    (unless (memq review-mode ai-code-test--github-non-prompt-review-modes)
      (let ((prompt (ai-code-test--github-prompt-for-review-mode review-mode)))
        (should (seq-some (lambda (note) (string-match-p (regexp-quote note) prompt))
                          ai-code-github--analysis-only-notes))
        (should (eq 'non-code-change
                    (ai-code--simple-classify-prompt-code-change prompt)))))))

(ert-deftest ai-code-test-github-analysis-workflows-bypass-auto-test-routing ()
  "Test that generated GitHub analysis prompts never offer a test harness."
  (dolist (prompt (ai-code-test--github-analysis-prompts))
    (let ((ai-code--grill-me-workflow nil)
          (ai-code-auto-test-type 'ask-me)
          (ai-code-use-gptel-classify-prompt nil))
      (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
                 (lambda (_prompt-text)
                   (ert-fail "Should not call GPTel for a GitHub analysis prompt.")))
                ((symbol-function 'ai-code--read-auto-test-type-choice)
                 (lambda ()
                   (ert-fail "Should not ask test type for a GitHub analysis prompt."))))
        (should (eq 'non-code-change
                    (ai-code--classify-prompt-for-send prompt)))
        (should-not (ai-code--resolve-auto-test-type-for-send prompt))))))

(ert-deftest ai-code-test-github-workflow-classification-follows-edited-prompt-text ()
  "Test that editing out the analysis-only note restores code-change routing."
  (let* ((generated
          (ai-code--build-pr-review-init-prompt 'gh-cli "https://example.test/pull/1"))
         (edited
          (replace-regexp-in-string
           (concat "^\\([0-9]+\\)\\. "
                   (regexp-quote ai-code-github--analysis-only-note) "$")
           "\\1. Fix every issue you find and add unit tests for it."
           generated)))
    (should-not (string-equal generated edited))
    ;; The workflow variable stays bound, as it does during `ai-code--confirm-and-send'.
    (let ((ai-code--grill-me-workflow 'review-pr)
          (ai-code-auto-test-type 'ask-me)
          (ai-code-use-gptel-classify-prompt nil))
      (should (eq 'unknown
                  (ai-code--simple-classify-prompt-code-change edited)))
      (cl-letf (((symbol-function 'ai-code--read-auto-test-type-choice)
                 (lambda () 'test-after-change)))
        (should (eq 'test-after-change
                    (ai-code--resolve-auto-test-type-for-send edited)))))))

(ert-deftest ai-code-test-diff-file-review-prompt-bypasses-auto-test-routing ()
  "Test that the .diff review prompt is classified as analysis only."
  (let ((ai-code-default-review-source 'github-mcp)
        (ai-code-auto-test-type 'ask-me)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-grill-me-enabled nil)
        (ai-code-prompt-preprocess-filepaths nil)
        (captured-prompt nil))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/ai-code-test-review.diff")
      (unwind-protect
          (cl-letf (((symbol-function 'ai-code-read-string)
                     (lambda (_prompt &optional initial-input &rest _args)
                       initial-input))
                    ((symbol-function 'read-string)
                     (lambda (_prompt &optional initial-input &rest _args)
                       initial-input))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (prompt) (setq captured-prompt prompt))))
            (ai-code-pull-or-review-diff-file))
        (setq buffer-file-name nil)))
    (should captured-prompt)
    (cl-letf (((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda ()
                 (ert-fail "Should not ask test type for a diff review prompt."))))
      (should (eq 'non-code-change
                  (ai-code--simple-classify-prompt-code-change captured-prompt)))
      (should-not (ai-code--resolve-auto-test-type-for-send captured-prompt)))))

(ert-deftest ai-code-test-read-auto-test-type-choice-allow-no-test ()
  "Test that ask choices support selecting no test run."
  (let ((ai-code--auto-test-type-ask-choices
         '(("Run tests after code change" . test-after-change)
           ("TDD Red + Green (write failing test, then make it pass)" . tdd)
           ("TDD Red + Green + Blue (refactor after Green)" . tdd-with-refactoring)
           ("Do not write or run tests" . no-test))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Do not write or run tests")))
      (should (eq 'no-test (ai-code--read-auto-test-type-choice))))))

(ert-deftest ai-code-test-read-auto-test-type-choice-allow-tdd-with-refactoring ()
  "Test that ask choices support selecting tdd-with-refactoring."
  (let ((ai-code--auto-test-type-ask-choices
         '(("Run tests after code change" . test-after-change)
           ("TDD Red + Green (write failing test, then make it pass)" . tdd)
           ("TDD Red + Green + Blue (refactor after Green)" . tdd-with-refactoring)
           ("Do not write or run tests" . no-test))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "TDD Red + Green + Blue (refactor after Green)")))
      (should (eq 'tdd-with-refactoring (ai-code--read-auto-test-type-choice))))))

(ert-deftest ai-code-test-read-auto-follow-up-choice-uses-y-or-n-p ()
  "Test that follow-up choice reads a y/n decision."
  (let ((asked-prompt nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (setq asked-prompt prompt)
                 t))
              ((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (ert-fail "Should not use completing-read for follow-up y/n choice."))))
      (should (eq t (ai-code--read-auto-follow-up-choice)))
      (should (string-match-p
               "\\`Discussion follow-up suggestions\\(?: (y/n)\\)?\\? \\'"
               asked-prompt)))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-off ()
  "Test that off mode never resolves a discussion follow-up suffix."
  (let ((ai-code-discussion-auto-follow-up-enabled nil)
        (this-command 'ai-code-ask-question))
    (should-not (ai-code--resolve-auto-follow-up-suffix-for-send "Explain this function"))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-ask-me-non-code-change ()
  "Test that ask-me mode can append next-step suggestions for discussion prompts."
  (let ((ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t)
        (this-command 'ai-code-ask-question))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'non-code-change))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args) t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () ai-code-next-step-suggestion-suffix)))
      (should (string-match-p
               "3-4 numbered candidate next[[:space:]\n]+steps"
               (ai-code--resolve-auto-follow-up-suffix-for-send
                "Explain this function")))
      (should (string-match-p
               "At least 2 candidates must[[:space:]\n]+be AI-actionable items"
               (ai-code--resolve-auto-follow-up-suffix-for-send
                "Explain this function"))))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-calls-choice-reader-without-args ()
  "Test that follow-up choice reader is called without extra arguments."
  (let ((ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-next-step-suggestion-suffix "FOLLOW-UP")
        (ai-code-use-gptel-classify-prompt nil))
    (cl-letf (((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda () t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () ai-code-next-step-suggestion-suffix)))
      (should (equal "FOLLOW-UP"
                     (ai-code--resolve-auto-follow-up-suffix-for-send
                      "Explain this function"))))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-ask-me-code-change-skips ()
  "Test that ask-me mode does not offer next-step suggestions for code-change prompts."
  (let ((ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t)
        (this-command 'ai-code-ask-question)
        (asked nil))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'code-change))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args)
                 (setq asked t)
                 t)))
      (should-not
       (ai-code--resolve-auto-follow-up-suffix-for-send
        "Please update the code"))
      (should-not asked))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-simple-code-change-match-skips-gptel ()
  "Test that code-change prompt markers skip GPTel classification."
  (let ((ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t)
        (asked nil))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text)
                 (ert-fail "Should not call GPTel for code-change prompt markers.")))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args)
                 (setq asked t)
                 t)))
      (should-not
       (ai-code--resolve-auto-follow-up-suffix-for-send
        "Refactor this function\nNote: Please make the code change described above."))
      (should-not asked))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-enabled-for-any-non-code-change-prompt ()
  "Test that the feature affects any prompt classified as non-code-change."
  (let ((ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'non-code-change))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args) t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () ai-code-next-step-suggestion-suffix)))
      (let ((this-command 'ai-code-ask-question))
        (should (string-match-p
                 "The user may also[[:space:]\n]+ignore these options"
                 (ai-code--resolve-auto-follow-up-suffix-for-send
                  "Explain this function"))))
      (let ((this-command 'ai-code-send-command))
        (should (string-match-p
                 "The user may also[[:space:]\n]+ignore these options"
                 (ai-code--resolve-auto-follow-up-suffix-for-send
                  "Summarize this design")))))))

(ert-deftest ai-code-test-auto-commit-provider-toggle ()
  "Commit guidance is opt-in and respects the prompt suffix master switch."
  (let ((context (ai-code--prompt-context-for-text "Prompt"))
        (ai-code-use-prompt-suffix t))
    (should-not (default-value 'ai-code-auto-commit-enabled))
    (let ((ai-code-auto-commit-enabled nil))
      (should-not (ai-code--auto-commit-suffix-provider context)))
    (let ((ai-code-auto-commit-enabled t))
      (should (equal (ai-code--auto-commit-suffix-provider context)
                     ai-code--auto-commit-instruction))
      (let ((ai-code-use-prompt-suffix nil))
        (should-not (ai-code--auto-commit-suffix-provider context))))))

(ert-deftest ai-code-test-auto-commit-history-send-appends-once ()
  "History sends carry commit guidance exactly once."
  (let ((ai-code-prompt-suffix-functions
         '(ai-code--auto-commit-suffix-provider))
        (ai-code-use-prompt-suffix t)
        (ai-code-auto-commit-enabled t)
        sent)
    (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (ai-code--write-prompt-to-file-and-send "Fix the bug")
      (should (equal sent (concat "Fix the bug\n" ai-code--auto-commit-instruction "\n"))))))

(ert-deftest ai-code-test-built-in-prompt-suffix-provider-order ()
  "Enabled built-in providers should preserve their configured order."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix "CUSTOM")
        (ai-code-grill-me-enabled nil)
        (ai-code--prompt-origin-command 'ai-code-code-change)
        (ai-code-auto-test-type 'test-after-change)
        (ai-code-discussion-auto-follow-up-enabled 'always))
    (cl-letf (((symbol-function 'ai-code--resolve-auto-test-suffix-for-send)
               (lambda (&rest _args) "AUTO"))
              ((symbol-function 'ai-code--resolve-auto-follow-up-suffix-for-send)
               (lambda (&rest _args) "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nCUSTOM\nAUTO\nFOLLOW")))))

(ert-deftest ai-code-test-grill-accepted-allows-discussion-follow-up ()
  "Grill and follow-up can both be accepted on the same send."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-ask-question)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-auto-test-type 'test-after-change)
        (ai-code-discussion-auto-follow-up-enabled 'ask-me)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 t))
              ((symbol-function 'ai-code--grill-me-reference-suffix)
               (lambda () "GRILL"))
              ((symbol-function 'ai-code--resolve-auto-test-suffix-for-send)
               (lambda (&rest _args) "AUTO"))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nGRILL\nAUTO\nFOLLOW"))
      (should (equal (nreverse questions)
                     '("Grill me before acting? "
                       "Discussion follow-up suggestions? "))))))

(ert-deftest ai-code-test-grill-accepted-can-decline-follow-up ()
  "Accepting Grill must not force accepting next-step suggestions."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-ask-question)
        (ai-code-auto-test-type nil)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-discussion-auto-follow-up-enabled 'ask-me)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 (string-prefix-p "Grill me" question)))
              ((symbol-function 'ai-code--grill-me-reference-suffix)
               (lambda () "GRILL"))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nGRILL"))
      (should (equal (nreverse questions)
                     '("Grill me before acting? "
                       "Discussion follow-up suggestions? "))))))

(ert-deftest ai-code-test-grill-declined-allows-discussion-follow-up ()
  "Declining Grill must not prevent accepting next-step suggestions."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-ask-question)
        (ai-code-auto-test-type nil)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-discussion-auto-follow-up-enabled 'ask-me)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 (string-prefix-p "Discussion follow-up" question)))
              ((symbol-function 'ai-code--grill-me-reference-suffix)
               (lambda () "GRILL"))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nFOLLOW"))
      (should (equal (nreverse questions)
                     '("Grill me before acting? "
                       "Discussion follow-up suggestions? "))))))

(ert-deftest ai-code-test-grill-accepted-preserves-always-follow-up ()
  "Always-enabled follow-up remains active after accepting Grill."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-ask-question)
        (ai-code-auto-test-type nil)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-discussion-auto-follow-up-enabled 'always)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 (should (string-prefix-p "Grill me" question))
                 t))
              ((symbol-function 'ai-code--grill-me-reference-suffix)
               (lambda () "GRILL"))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nGRILL\nFOLLOW"))
      (should (equal questions '("Grill me before acting? "))))))

(ert-deftest ai-code-test-grill-ineligible-keeps-discussion-follow-up ()
  "Unrelated commands still offer follow-up when Grill is enabled."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-explain)
        (ai-code-auto-test-type nil)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-discussion-auto-follow-up-enabled 'ask-me)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 (should (string-prefix-p "Discussion follow-up" question))
                 t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nFOLLOW"))
      (should (equal questions '("Discussion follow-up suggestions? "))))))

(ert-deftest ai-code-test-grill-disabled-keeps-discussion-follow-up ()
  "Turning off Grill does not affect the follow-up choice on eligible commands."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled nil)
        (ai-code--prompt-origin-command 'ai-code-ask-question)
        (ai-code-auto-test-type nil)
        (ai-code-use-gptel-classify-prompt nil)
        (ai-code-discussion-auto-follow-up-enabled 'ask-me)
        (questions nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question questions)
                 (should (string-prefix-p "Discussion follow-up" question))
                 t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nFOLLOW"))
      (should (equal questions '("Discussion follow-up suggestions? "))))))

(ert-deftest ai-code-test-harness-reload-removes-legacy-send-advice ()
  "Reloading the harness should remove its legacy send-time advice."
  (let ((was-fboundp (fboundp 'ai-code--with-auto-test-suffix-for-send))
        (original-function
         (when (fboundp 'ai-code--with-auto-test-suffix-for-send)
           (symbol-function 'ai-code--with-auto-test-suffix-for-send))))
    (unwind-protect
        (progn
          (fset 'ai-code--with-auto-test-suffix-for-send
                (lambda (orig-fun prompt-text)
                  (funcall orig-fun prompt-text)))
          (advice-add 'ai-code--write-prompt-to-file-and-send
                      :around #'ai-code--with-auto-test-suffix-for-send)
          (load (locate-library "ai-code-harness") nil nil t)
          (should-not
           (advice-member-p #'ai-code--with-auto-test-suffix-for-send
                            'ai-code--write-prompt-to-file-and-send)))
      (advice-remove 'ai-code--write-prompt-to-file-and-send
                     #'ai-code--with-auto-test-suffix-for-send)
      (if was-fboundp
          (fset 'ai-code--with-auto-test-suffix-for-send original-function)
        (fmakunbound 'ai-code--with-auto-test-suffix-for-send)))))

(ert-deftest ai-code-test-use-prompt-suffix-does-not-disable-grill ()
  "The legacy suffix switch should not become a Grill master switch."
  (let ((ai-code-use-prompt-suffix nil)
        (ai-code-prompt-suffix "CUSTOM")
        (ai-code-grill-me-enabled t)
        (ai-code--prompt-origin-command 'ai-code-code-change)
        (ai-code-auto-test-type 'test-after-change)
        (ai-code-discussion-auto-follow-up-enabled 'always))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _args) t))
              ((symbol-function 'ai-code--grill-me-reference-suffix)
               (lambda () "GRILL"))
              ((symbol-function 'ai-code--resolve-auto-test-suffix-for-send)
               (lambda (&rest _args)
                 (ert-fail "Auto-test provider should be disabled")))
              ((symbol-function 'ai-code--resolve-auto-follow-up-suffix-for-send)
               (lambda (&rest _args)
                 (ert-fail "Follow-up provider should be disabled"))))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nGRILL")))))

(ert-deftest ai-code-test-harness-providers-share-prompt-classification ()
  "Auto-test and follow-up providers should classify a prompt once."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-grill-me-enabled nil)
        (ai-code-use-gptel-classify-prompt t)
        (ai-code-auto-test-type 'ask-me)
        (ai-code-discussion-auto-follow-up-enabled 'always)
        (classify-count 0)
        classifications)
    (cl-letf (((symbol-function 'ai-code--classify-prompt-code-change)
               (lambda (_prompt)
                 (cl-incf classify-count)
                 'non-code-change))
              ((symbol-function 'ai-code--resolve-auto-test-suffix-for-send)
               (lambda (_prompt classification)
                 (push classification classifications)
                 "AUTO"))
              ((symbol-function 'ai-code--resolve-auto-follow-up-suffix-for-send)
               (lambda (_prompt classification)
                 (push classification classifications)
                 "FOLLOW")))
      (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                     "Prompt\nAUTO\nFOLLOW"))
      (should (= classify-count 1))
      (should (equal classifications
                     '(non-code-change non-code-change))))))

(ert-deftest ai-code-test-write-prompt-appends-follow-up-suffix-for-discussion-prompts ()
  "Test that discussion prompts can append next-step suggestions."
  (let ((sent-command nil)
        (ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t)
        (ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix "BASE SUFFIX")
        (this-command 'ai-code-ask-question))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'non-code-change))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args) t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () ai-code-next-step-suggestion-suffix))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil))
              ((symbol-function 'ai-code--prompt-choose-target-session)
               (lambda () nil))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (command) (setq sent-command command)))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda (&rest _args) nil)))
      (ai-code--write-prompt-to-file-and-send "Explain this function")
      (should (string-match-p "BASE SUFFIX" sent-command))
      (should (string-match-p "3-4 numbered candidate next[[:space:]\n]+steps"
                               sent-command))
      (should (string-match-p
               "At least 2 candidates must[[:space:]\n]+be AI-actionable items"
               sent-command))
      (should (string-match-p
               "If the user replies with[[:space:]\n]+only a number"
               sent-command)))))

(ert-deftest ai-code-test-write-prompt-records-follow-up-suffix-in-prompt-file ()
  "Test that discussion follow-up suffix is also recorded in the prompt file."
  (let* ((temp-dir (make-temp-file "ai-code-prompt-" t))
         (prompt-file (expand-file-name ".ai.code.prompt.org" temp-dir))
         (ai-code-discussion-auto-follow-up-enabled t)
         (ai-code-use-gptel-classify-prompt t)
         (ai-code-use-prompt-suffix t)
         (ai-code-prompt-suffix "BASE SUFFIX")
         (this-command 'ai-code-ask-question))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
                   (lambda (_prompt-text) 'non-code-change))
                  ((symbol-function 'ai-code--read-auto-follow-up-choice)
                   (lambda (&rest _args) t))
                  ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
                   (lambda () ai-code-next-step-suggestion-suffix))
                  ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                   (lambda () prompt-file))
                  ((symbol-function 'ai-code--prompt-choose-target-session)
                   (lambda () nil))
                  ((symbol-function 'ai-code-cli-send-command)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-cli-switch-to-buffer)
                   (lambda (&rest _args) nil)))
          (ai-code--write-prompt-to-file-and-send "Explain this function")
          (with-temp-buffer
            (insert-file-contents prompt-file)
            (let ((contents (buffer-string)))
              (should (string-match-p "Explain this function" contents))
              (should (string-match-p "BASE SUFFIX" contents))
              (should (string-match-p "3-4 numbered candidate next[[:space:]\n]+steps"
                                       contents))
              (should (string-match-p
                       "At least 2 candidates must[[:space:]\n]+be AI-actionable items"
                       contents)))))
      (delete-directory temp-dir t))))

(ert-deftest ai-code-test-write-prompt-appends-follow-up-suffix-for-send-command-non-code-change ()
  "Test that send-command also gets next-step suggestions when classified non-code-change."
  (let ((sent-command nil)
        (ai-code-discussion-auto-follow-up-enabled t)
        (ai-code-use-gptel-classify-prompt t)
        (ai-code-use-prompt-suffix t)
        (this-command 'ai-code-send-command))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text) 'non-code-change))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda (&rest _args) t))
              ((symbol-function 'ai-code--discussion-follow-up-reference-suffix)
               (lambda () ai-code-next-step-suggestion-suffix))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil))
              ((symbol-function 'ai-code--prompt-choose-target-session)
               (lambda () nil))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (command) (setq sent-command command)))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda (&rest _args) nil)))
      (ai-code--write-prompt-to-file-and-send "Summarize this design")
      (should (string-match-p "3-4 numbered candidate next[[:space:]\n]+steps"
                               sent-command))
      (should (string-match-p
               "either a code change or tool usage"
               sent-command)))))

(ert-deftest ai-code-test-classify-prompt-for-send-simple-explain-match-skips-gptel ()
  "Test that explain prompts use simple non-code-change heuristics first."
  (let ((ai-code-use-gptel-classify-prompt t)
        (ai-code-auto-test-type 'ask-me))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (_prompt-text)
                 (ert-fail "Should not call GPTel for explain prompts."))))
      (should (eq 'non-code-change
                  (ai-code--classify-prompt-for-send
                   "Please explain the following file:\nFile: ai-code.el"))))))

(ert-deftest ai-code-test-classify-prompt-for-send-mixed-explain-edit-falls-back-to-gptel ()
  "Test that mixed explain/edit prompts still fall back to GPTel."
  (let ((ai-code-use-gptel-classify-prompt t)
        (ai-code-auto-test-type 'ask-me)
        (captured-prompt nil))
    (cl-letf (((symbol-function 'ai-code--gptel-classify-prompt-code-change)
               (lambda (prompt-text)
                 (setq captured-prompt prompt-text)
                 'code-change)))
      (should (eq 'code-change
                  (ai-code--classify-prompt-for-send
                   "Please explain why this fails, then update the implementation.")))
      (should (equal "Please explain why this fails, then update the implementation."
                     captured-prompt)))))

(ert-deftest ai-code-test-gptel-classifier-prompt-treats-document-edits-as-non-code-change ()
  "Test that GPTel instructions reserve CODE_CHANGE for program code edits."
  (let ((captured-prompt nil)
        (original-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional filename noerror)
                 (if (eq feature 'gptel)
                     t
                   (funcall original-require feature filename noerror))))
              ((symbol-function 'ai-code-call-gptel-sync)
               (lambda (prompt)
                 (setq captured-prompt prompt)
                 "NOT_CODE_CHANGE")))
      (should (eq 'non-code-change
                  (ai-code--gptel-classify-prompt-code-change
                   "Please update the README and other docs.")))
      (should
       (string-match-p
        "Return CODE_CHANGE only for changes to program code or test code\\."
        captured-prompt))
      (should
       (string-match-p
        "Treat documentation changes and any other non-program-code actions as NOT_CODE_CHANGE\\."
        captured-prompt)))))

(ert-deftest ai-code-test-gptel-classifier-requires-explicit-edit-intent-and-exact-token ()
  "Test that GPTel classifies code changes only from explicit edit requests."
  (let ((captured-prompt nil)
        (original-require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional filename noerror)
                 (if (eq feature 'gptel)
                     t
                   (funcall original-require feature filename noerror))))
              ((symbol-function 'ai-code-call-gptel-sync)
               (lambda (prompt)
                 (setq captured-prompt prompt)
                 "CODE_CHANGE because the prompt mentions code")))
      (should (eq 'unknown
                  (ai-code--gptel-classify-prompt-code-change
                   "Explain @ai-code-harness.el.")))
      (should
       (string-match-p
        "Only return CODE_CHANGE when the prompt explicitly asks to"
        captured-prompt))
      (should
       (string-match-p
        "Do not infer a code change merely because the prompt mentions or includes code"
        captured-prompt)))))

(ert-deftest ai-code-test-simple-classifier-reuses-shared-prompt-markers ()
  "Test that classifier markers reuse shared prompt-builder constants."
  (should (boundp 'ai-code-change--selected-region-note))
  (should (boundp 'ai-code-change--generic-note))
  (should (boundp 'ai-code-change--selected-files-note))
  (should (boundp 'ai-code-change--ask-question-note))
  (should (boundp 'ai-code-change--question-brief-default-boundaries))
  (should (boundp 'ai-code-discussion--question-only-note))
  (should (boundp 'ai-code-discussion--selected-region-note))
  (should (boundp 'ai-code-discussion--exception-investigation-boundaries))
  (should (boundp 'ai-code-discussion--explain-prompt-prefixes))
  (should (boundp 'ai-code-github--analysis-only-notes))
  (should (equal ai-code--code-change-prompt-markers
                 (mapcar #'downcase
                         (list ai-code-change--selected-region-note
                               ai-code-change--generic-note
                               ai-code-change--selected-files-note))))
  (should (equal ai-code--non-code-change-prompt-markers
                 (append
                  (mapcar #'downcase
                          (list ai-code-change--ask-question-note
                                ai-code-change--question-brief-default-boundaries
                                ai-code-discussion--question-only-note
                                ai-code-discussion--selected-region-note
                                ai-code-discussion--exception-investigation-boundaries))
                  (mapcar #'downcase
                          ai-code-discussion--explain-prompt-prefixes)
                  (mapcar #'downcase
                          ai-code-github--analysis-only-notes)))))

(ert-deftest ai-code-test-simple-classifier-treats-exception-investigation-as-non-code-change ()
  "Test that exception investigation prompts skip code-change routing."
  (let ((prompt (ai-code--compose-question-brief
                 :goal "Investigate this error."
                 :scope "Current file: /tmp/project/test.el"
                 :boundaries ai-code-discussion--exception-investigation-boundaries
                 :instruction ai-code-discussion--exception-investigation-note)))
    (should (eq 'non-code-change
                (ai-code--simple-classify-prompt-code-change prompt)))))

(ert-deftest ai-code-test-prompt-classification-docstrings-are-not-gptel-specific ()
  "Test that prompt classification docstrings are not GPTel-specific."
  (should-not
   (string-match-p "GPTel prompt classification"
                   (documentation 'ai-code--classify-prompt-for-send)))
  (dolist (fn '(ai-code--resolve-auto-test-type-for-send
                ai-code--resolve-ask-auto-test-type-for-send
                ai-code--resolve-auto-follow-up-suffix-for-send
                ai-code--resolve-auto-test-suffix-for-send))
    (should-not
     (string-match-p "optional GPTel prompt classification result"
                     (documentation fn)))))

(ert-deftest ai-code-test-next-step-suggestion-suffix-requires-actionable-items ()
  "Test that numbered next-step suggestions require actionable AI items."
  (should (string-match-p
           "3-4 numbered candidate next[[:space:]\n]+steps"
           ai-code-next-step-suggestion-suffix))
  (should (string-match-p
           "At least 2 candidates must[[:space:]\n]+be AI-actionable items"
           ai-code-next-step-suggestion-suffix))
  (should (string-match-p
           "either a code change or tool usage"
           ai-code-next-step-suggestion-suffix)))

(ert-deftest ai-code-test-auto-test-type-ask-choices-use-explicit-red-green-blue-labels ()
  "Test that default ask choices use explicit staged TDD labels."
  (should (assoc "TDD Red + Green (write failing test, then make it pass)"
                 ai-code--auto-test-type-ask-choices))
  (should (assoc "TDD Red + Green + Blue (refactor after Green)"
                 ai-code--auto-test-type-ask-choices))
  (should-not (assoc "Test driven development: Write test first"
                     ai-code--auto-test-type-ask-choices))
  (should-not (assoc "Test driven development, follow up with refactoring"
                     ai-code--auto-test-type-ask-choices)))

(ert-deftest ai-code-test-auto-test-type-ask-choices-include-uncle-bob-harnesses ()
  "Test that ask-me offers both Uncle Bob coding agent harnesses."
  (dolist (choice '(("Uncle Bob's coding agent harness"
                     . uncle-bob-coding-agent-harness)
                    ("Uncle Bob's coding agent harness+"
                     . uncle-bob-coding-agent-harness-plus)))
    (should (eq (cdr choice)
                (cdr (assoc (car choice)
                            ai-code--auto-test-type-ask-choices))))))

(ert-deftest ai-code-test-uncle-bob-harness-uses-self-contained-local-prompts ()
  "Test that both Uncle Bob harnesses use their bundled prompt variants."
  (dolist (case '((gemini nil uncle-bob-coding-agent-harness
                         "uncle-bob-coding-agent-harness.v1.md" nil nil)
                  (codex (codex) uncle-bob-coding-agent-harness
                         "uncle-bob-coding-agent-harness-diagnostics.v1.md"
                         t nil)
                  (gemini nil uncle-bob-coding-agent-harness-plus
                          "uncle-bob-coding-agent-harness-plus.v1.md" nil t)
                  (codex (codex) uncle-bob-coding-agent-harness-plus
                         "uncle-bob-coding-agent-harness-plus-diagnostics.v1.md"
                         t t)))
    (let* ((ai-code-selected-backend (nth 0 case))
           (ai-code-mcp-agent-enabled-backends (nth 1 case))
           (type (nth 2 case))
           (file-name (nth 3 case))
           (diagnostics-p (nth 4 case))
           (maintainability-sensors-p (nth 5 case))
           (file-path (expand-file-name
                       file-name
                       (ai-code--auto-test-harness-directory)))
           (suffix (ai-code--auto-test-suffix-for-type type)))
      (should (file-readable-p file-path))
      (should (string-match-p "Read the local harness file: @" suffix))
      (should (string-match-p (regexp-quote file-name) suffix))
      (with-temp-buffer
        (insert-file-contents file-path)
        (let ((content (buffer-string)))
          (should (string-match-p "Uncle Bob's Coding Agent Harness" content))
          (should (string-match-p "SPEC.*RED.*GREEN.*REFACTOR.*GAUNTLET.*EVIDENCE"
                                  content))
          (should (string-match-p "Gauntlet Tooling by Ecosystem" content))
          (should-not (string-match-p "/home/tninja/git/old-coder" content))
          (should-not (string-match-p "references/gauntlet\\.md" content))
          (if diagnostics-p
              (should (string-match-p "diagnostics_baseline" content))
            (should-not (string-match-p "diagnostics_baseline" content)))
          (if maintainability-sensors-p
              (should (string-match-p "Maintainability sensors" content))
            (should-not (string-match-p "Maintainability sensors" content))))))))

(ert-deftest ai-code-test-auto-test-type-custom-options-are-ask-or-off ()
  "Test that persistent auto test type choices only expose ask-me and off."
  (should
   (equal
    '(choice (const :tag "Ask every time" ask-me)
             (const :tag "Off" nil))
    (get 'ai-code-auto-test-type 'custom-type))))

(ert-deftest ai-code-test-auto-test-type-persistent-choices-are-ask-or-off ()
  "Test that persistent auto test type choices are shared and limited."
  (should (equal '(("Ask every time" . ask-me)
                   ("Off" . nil))
                 ai-code--auto-test-type-persistent-choices)))

(ert-deftest ai-code-test-discussion-auto-follow-up-enabled-custom-option-is-choice ()
  "Test that discussion auto follow-up setting is a choice option."
  (should
   (equal
    '(choice (const :tag "Ask each send" ask-me)
             (const :tag "Always" always)
             (const :tag "Off" nil))
    (get 'ai-code-discussion-auto-follow-up-enabled 'custom-type))))

(ert-deftest ai-code-test-discussion-auto-follow-up-enabled-default-is-on ()
  "Test that discussion auto follow-up defaults to enabled."
  (should (eq t (default-value 'ai-code-discussion-auto-follow-up-enabled))))

(ert-deftest ai-code-test-resolve-auto-test-suffix-for-send-ask-me-tdd-with-refactoring ()
  "Test that ask-me resolves to the repo-local TDD harness reference."
  (let* ((temp-root (make-temp-file "ai-code-harness-root-" t))
         (package-dir (expand-file-name "package/" temp-root))
         (package-main-file (expand-file-name "ai-code.el" package-dir))
         (project-root (expand-file-name "project/" temp-root))
         (ai-code-auto-test-type 'ask-me)
         (ai-code-mcp-agent-enabled-backends '(codex))
         (ai-code-selected-backend 'codex)
         (ai-code--tdd-test-pattern-instruction ""))
    (unwind-protect
        (progn
          (make-directory package-dir t)
          (make-directory project-root t)
          (with-temp-file package-main-file
            (insert "package marker"))
          (cl-letf (((symbol-function 'locate-library)
                     (lambda (library &rest _args)
                       (and (string= library "ai-code") package-main-file)))
                  ((symbol-function 'ai-code--git-root)
                   (lambda (&optional _dir) project-root))
                  ((symbol-function 'ai-code--read-auto-test-type-choice)
                   (lambda () 'tdd-with-refactoring)))
            (let ((suffix (ai-code--resolve-auto-test-suffix-for-send))
                  (expected-file (expand-file-name
                                  "prompt/tdd-with-refactoring-diagnostics.v1.md"
                                  package-dir)))
              (should (string-match-p (regexp-quote expected-file) suffix))
              (should (file-exists-p expected-file))
              (should-not (file-directory-p
                           (expand-file-name ".ai.code.files/harness/" project-root))))))
      (delete-directory temp-root t))))

(ert-deftest ai-code-test-resolve-auto-test-suffix-for-send-ask-me-no-test ()
  "Test that ask-me can resolve to explicit no-test suffix."
  (let ((ai-code-auto-test-type 'ask-me))
    (cl-letf (((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () 'no-test)))
      (should (equal "Do not write or run any test."
                     (ai-code--resolve-auto-test-suffix-for-send))))))

(ert-deftest ai-code-test-write-prompt-ask-me-no-test-appends-explicit-no-test-instruction ()
  "Test that ask-me no-test choice appends explicit no-test instruction."
  (let ((sent-command nil)
        (ai-code-auto-test-type 'ask-me)
        (ai-code-discussion-auto-follow-up-enabled nil)
        (ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix "BASE SUFFIX")
        (ai-code-auto-test-suffix "SHOULD NOT APPEAR"))
    (cl-letf (((symbol-function 'ai-code--read-auto-test-type-choice)
               (lambda () 'no-test))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil))
              ((symbol-function 'ai-code--prompt-choose-target-session)
               (lambda () nil))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (command) (setq sent-command command)))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda (&rest _args) nil)))
      (ai-code--write-prompt-to-file-and-send "Implement feature")
      (should (string-match-p "BASE SUFFIX" sent-command))
      (should (string-match-p "Do not write or run any test\\." sent-command))
      (should-not (string-match-p "SHOULD NOT APPEAR" sent-command)))))

(ert-deftest ai-code-test-ensure-discussion-follow-up-harness-file ()
  "Test that discussion follow-up harness file is written and returned."
  (let* ((ai-code-next-step-suggestion-suffix "TEST SUFFIX CONTENT")
         (temp-dir (make-temp-file "ai-code-test-prompt-" t))
         (file-path (expand-file-name "discussion-follow-up.v1.md" temp-dir)))
    (cl-letf (((symbol-function 'ai-code--ensure-auto-test-harness-prompt-directory)
               (lambda () temp-dir)))
      (unwind-protect
          (let ((result (ai-code--ensure-discussion-follow-up-harness-file)))
            (should (equal file-path result))
            (should (file-exists-p result))
            (with-temp-buffer
              (insert-file-contents result)
              (should (equal "TEST SUFFIX CONTENT\n" (buffer-string)))))
        (when (file-exists-p file-path)
          (delete-file file-path))
        (delete-directory temp-dir)))))

(ert-deftest ai-code-test-discussion-follow-up-reference-suffix-resolves-path ()
  "Test that discussion follow-up reference suffix returns the correct format."
  (let* ((ai-code-next-step-suggestion-suffix "TEST SUFFIX CONTENT")
         (temp-dir (make-temp-file "ai-code-test-prompt-" t))
         (file-path (expand-file-name "discussion-follow-up.v1.md" temp-dir)))
    (cl-letf (((symbol-function 'ai-code--ensure-auto-test-harness-prompt-directory)
               (lambda () temp-dir))
              ((symbol-function 'ai-code--auto-test-harness-prompt-path)
               (lambda (path) path)))
      (unwind-protect
          (let ((suffix (ai-code--discussion-follow-up-reference-suffix)))
            (should (string-match-p (regexp-quote file-path) suffix)))
        (when (file-exists-p file-path)
          (delete-file file-path))
        (delete-directory temp-dir)))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-for-send-always ()
  "Test that always mode returns follow-up suffix without asking."
  (let ((ai-code-discussion-auto-follow-up-enabled 'always)
        (ai-code-next-step-suggestion-suffix "FOLLOW-UP")
        (temp-dir (make-temp-file "ai-code-test-prompt-" t)))
    (cl-letf (((symbol-function 'ai-code--ensure-auto-test-harness-prompt-directory)
               (lambda () temp-dir))
              ((symbol-function 'ai-code--read-auto-follow-up-choice)
               (lambda () (ert-fail "Should not ask in always mode"))))
      (unwind-protect
          (let ((result (ai-code--resolve-auto-follow-up-suffix-for-send "Explain this function")))
            (should (string-match-p "Read the local harness file: @.*discussion-follow-up.v1.md" result)))
        (let ((file-path (expand-file-name "discussion-follow-up.v1.md" temp-dir)))
          (when (file-exists-p file-path) (delete-file file-path)))
        (delete-directory temp-dir)))))

(ert-deftest ai-code-test-resolve-auto-follow-up-suffix-on-code-change-enabled ()
  "Test that code-change prompts are allowed when on-code-change variable is non-nil."
  (let ((ai-code-discussion-auto-follow-up-enabled 'always)
        (ai-code-discussion-auto-follow-up-on-code-change t)
        (ai-code-next-step-suggestion-suffix "FOLLOW-UP")
        (temp-dir (make-temp-file "ai-code-test-prompt-" t)))
    (cl-letf (((symbol-function 'ai-code--ensure-auto-test-harness-prompt-directory)
               (lambda () temp-dir))
              ((symbol-function 'ai-code--classify-prompt-code-change)
               (lambda (_) 'code-change)))
      (unwind-protect
          (let ((result (ai-code--resolve-auto-follow-up-suffix-for-send "Modify this function")))
            (should (string-match-p "Read the local harness file: @.*discussion-follow-up.v1.md" result)))
        (let ((file-path (expand-file-name "discussion-follow-up.v1.md" temp-dir)))
          (when (file-exists-p file-path) (delete-file file-path)))
        (delete-directory temp-dir)))))

(ert-deftest ai-code-test-toggle-auto-follow-up-cycles ()
  "Test that cycling auto follow-up value works nil -> ask-me -> always -> nil."
  (should (eq 'ask-me (ai-code--cycle-discussion-auto-follow-up-value nil)))
  (should (eq 'always (ai-code--cycle-discussion-auto-follow-up-value t)))
  (should (eq 'always (ai-code--cycle-discussion-auto-follow-up-value 'ask-me)))
  (should (eq nil (ai-code--cycle-discussion-auto-follow-up-value 'always))))

(ert-deftest ai-code-test-cycle-auto-test-type-value ()
  "Test that cycling auto test type value works nil -> ask-me -> nil."
  (should (eq 'ask-me (ai-code--cycle-auto-test-type-value nil)))
  (should (eq nil (ai-code--cycle-auto-test-type-value 'ask-me))))

(ert-deftest ai-code-test-org-summary-does-not-trigger-send-time-classification ()
  "Org summary references do not trigger send-time classification or read-only mislabeling."
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-auto-commit-enabled nil)
        (ai-code-grill-me-enabled nil)
        (ai-code-auto-test-type nil)
        (ai-code-discussion-auto-follow-up-enabled nil)
        (ai-code-use-gptel-classify-prompt t)
        (summary-ref (ai-code--org-summary-reference-instruction)))
    (cl-letf (((symbol-function 'ai-code--classify-prompt-code-change)
               (lambda (_)
                 (ert-fail "Org summary reference alone must not classify prompts"))))
      (let ((applied (ai-code--apply-prompt-suffixes
                      (concat "Update README.org and setup docs." summary-ref))))
        (should-not (string-search "Because this request is a read-only question" applied))
        (should (string-search "foldable Analysis" applied))))))

(ert-deftest ai-code-test-org-summary-anchor-lazy-loads-change-module ()
  "Nested Org summary anchor lazy-loads `ai-code-change' when not yet loaded."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-harness-test--clean-emacs-result
         (concat
          "(progn "
          "(setq load-prefer-newer t "
          "native-comp-enable-subr-trampolines nil) "
          "(require 'ai-code-prompt-mode) "
          "(when (featurep 'ai-code-change) (kill-emacs 2)) "
          "(with-temp-buffer "
          "(setq buffer-file-name \"/tmp/lazy-nested.org\") "
          "(insert \"* Parent section\\n** Child section\\nBody\\n\") "
          "(org-mode) "
          "(goto-char (point-max)) "
          "(let ((completing-read-function "
          "(lambda (_prompt collection &rest _) (nth 1 collection)))) "
          "(let ((anchor (ai-code--resolve-org-summary-anchor))) "
          "(unless (and (featurep 'ai-code-change) "
          "(equal anchor '(:name \"Parent section\" :end-line 3))) "
          "(kill-emacs 1))))))"))))
    (should (equal exit-code 0))
    (should-not (ai-code-harness-test--error-reported-p output))))

(provide 'test_ai-code-harness)

;;; test_ai-code-harness.el ends here
