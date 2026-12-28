;;; test_ai-code-prompt-mode.el --- Tests for ai-code-prompt-mode -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-prompt-mode.

;;; Code:

(require 'ert)
(require 'ai-code-prompt-mode)
(require 'ai-code-git)
(require 'ai-code-backends-infra)
(require 'ai-code-mcp-agent)
(require 'magit)
(require 'cl-lib)

(defvar ai-code-prompt-suffix)
(defvar ai-code-auto-test-type)
(defvar ai-code-auto-test-suffix)
(defvar ai-code-discussion-auto-follow-up-enabled)
(defvar ai-code-discussion-auto-follow-up-suffix)
(defvar ai-code-use-prompt-suffix)
(defvar org-roam-directory)
;; Declared special so `let' binds them dynamically here, the way gptel's own
;; defcustoms do when gptel is loaded.
(defvar gptel-use-tools)
(defvar gptel-tools)

(ert-deftest ai-code-test-send-prompt-refreshes-mcp-source-before-terminal-io ()
  "Sending a prompt should snapshot its source before terminal output."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "prompt-source-refresh")
        (source-buffer (generate-new-buffer " *ai-code-prompt-source*"))
        (agent-buffer (generate-new-buffer "*codex[prompt-source]*"))
        snapshot-at-send)
    (unwind-protect
        (progn
          (with-current-buffer source-buffer
            (insert "first\nsecond\n")
            (goto-char (point-min)))
          (ai-code-mcp-register-session session-id "/tmp/" source-buffer)
          (ai-code-mcp-attach-agent-buffer session-id agent-buffer)
          (with-current-buffer agent-buffer
            (setq-local ai-code-mcp-agent--session-id session-id))
          (with-current-buffer source-buffer
            (forward-line 1)
            (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-send-string)
                       (lambda (&rest _args)
                         (setq snapshot-at-send
                               (plist-get
                                (ai-code-mcp-get-session-context session-id)
                                :source-snapshot))))
                      ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                       #'ignore)
                      ((symbol-function 'get-buffer-window)
                       (lambda (&rest _args) nil))
                      ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                       #'ignore)
                      ((symbol-function 'sit-for) #'ignore))
              (ai-code--send-prompt-to-session-buffer "Inspect this" agent-buffer)))
          (should (eq source-buffer (plist-get snapshot-at-send :buffer)))
          (should (= 2 (plist-get snapshot-at-send :line))))
      (dolist (buffer (list source-buffer agent-buffer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest ai-code-test-direct-command-p-accepts-single-token-command ()
  "A single-token slash command should use direct command routing."
  (should (ai-code--direct-command-p "/status")))

(ert-deftest ai-code-test-direct-command-p-rejects-whitespace ()
  "Slash-prefixed text containing whitespace should be a normal prompt."
  (dolist (prompt '("/review this file"
                    "/review\tthis-file"
                    "/review\nthis-file"))
    (should-not (ai-code--direct-command-p prompt))))

(ert-deftest ai-code-test-direct-command-p-rejects-normal-prompt ()
  "Text without a slash prefix should be a normal prompt."
  (should-not (ai-code--direct-command-p "explain this file")))

(ert-deftest ai-code-test-execute-command-skips-switch-when-send-cancelled ()
  "Do not switch to a session after direct command sending is cancelled."
  (let ((switch-called nil))
    (cl-letf (((symbol-function 'ai-code-cli-send-command)
               (lambda (_command) nil))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda () (setq switch-called t))))
      (ai-code--execute-command "/status")
      (should-not switch-called))))

(ert-deftest ai-code-test-apply-prompt-suffixes-preserves-provider-order ()
  "Prompt suffix providers should run in hook order."
  (let ((ai-code-prompt-suffix-functions
         (list (lambda (_context) "FIRST")
               (lambda (_context) nil)
               (lambda (_context) "SECOND"))))
    (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                   "Prompt\nFIRST\nSECOND"))))

(ert-deftest ai-code-test-apply-prompt-suffixes-skips-suffixes-already-present ()
  "Replayed prompts should not receive the same suffix twice."
  (let ((ai-code-prompt-suffix-functions
         (list (lambda (_context) "FIRST")
               (lambda (_context) "SECOND"))))
    (should (equal (ai-code--apply-prompt-suffixes "Prompt\nFIRST")
                   "Prompt\nFIRST\nSECOND"))
    (should (equal (ai-code--apply-prompt-suffixes "Prompt\nFIRST\nSECOND")
                   "Prompt\nFIRST\nSECOND"))))

(ert-deftest ai-code-test-subagent-choice-applies-only-to-this-send ()
  "Save and send the same prefix without changing the editable draft."
  (let ((ai-code-ask-to-use-subagent t)
        (ai-code-prompt-suffix-functions (list (lambda (_) "Rules")))
        (ai-code--last-sent-prompt nil)
        (ai-code--last-prompt-request nil)
        (choices '(t nil))
        saved sent)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (question)
                 (should (equal question "Use a sub-agent for this prompt? "))
                 (pop choices)))
              ((symbol-function 'ai-code--record-prompt-history)
               (lambda (text) (push text saved))))
      (dotimes (_ 2)
        (ai-code--insert-prompt "Check this" (lambda (text) (push text sent))
                                :preprocess nil)
        (should (equal ai-code--last-sent-prompt "Check this")))
      (should-not choices)
      (should (equal saved '("Check this\nRules"
                             "Use a sub-agent for this task.\n\nCheck this\nRules")))
      (should (equal sent (mapcar (lambda (text) (concat text "\n")) saved))))))

(ert-deftest ai-code-test-subagent-skips-disabled-restricted-and-slash-sends ()
  "Leave ordinary sends alone by default and respect prompt policies."
  (let ((ai-code-ask-to-use-subagent nil)
        (ai-code-prompt-suffix-functions nil)
        (ai-code--last-sent-prompt nil)
        (ai-code--last-prompt-request nil)
        sent)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (ert-fail "Unexpected question")))
              ((symbol-function 'ai-code--record-prompt-history) #'ignore)
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (push text sent))))
      (ai-code--write-prompt-to-file-and-send "Default")
      (let ((ai-code-ask-to-use-subagent t))
        (ai-code-with-prompt-policy ()
          (ai-code--write-prompt-to-file-and-send "Restricted"))
        (ai-code--call-with-prompt-policy
         (lambda () (ai-code--write-prompt-to-file-and-send "Policy")))
        (ai-code--write-prompt-to-file-and-send "/review branch")
        (ai-code--write-prompt-to-file-and-send "Use a sub-agent for this task.\n\nReplay"))
      (should (equal sent '("Use a sub-agent for this task.\n\nReplay\n"
                            "/review branch\n" "Policy\n" "Restricted\n" "Default\n"))))))

(ert-deftest ai-code-test-subagent-policy-opt-in-respects-enclosing-suppression ()
  "Permit a fresh choice only when the setting is active outside the policy."
  (let ((ai-code-ask-to-use-subagent t))
    (ai-code--call-with-prompt-policy
     (lambda () (should ai-code-ask-to-use-subagent)) nil nil t)
    (ai-code-with-prompt-policy (:allow-subagent t)
      (should ai-code-ask-to-use-subagent))
    (ai-code-with-prompt-policy ()
      (ai-code--call-with-prompt-policy
       (lambda () (should-not ai-code-ask-to-use-subagent)) nil nil t)
      (ai-code-with-prompt-policy (:allow-subagent t)
        (should-not ai-code-ask-to-use-subagent)))
    (should ai-code-ask-to-use-subagent))
  (let ((ai-code-ask-to-use-subagent nil))
    (ai-code--call-with-prompt-policy
     (lambda () (should-not ai-code-ask-to-use-subagent)) nil nil t)
    (ai-code-with-prompt-policy (:allow-subagent t)
      (should-not ai-code-ask-to-use-subagent))))

(ert-deftest ai-code-test-submit-prompt-uses-one-prepared-text ()
  "Persist and send the same prepared prompt, evaluating providers once."
  (let* ((suffix-calls 0)
        (saved-prompt nil)
        (sent-prompt nil)
        (ai-code-prompt-suffix-functions
         (list (lambda (context)
                 (cl-incf suffix-calls)
                 (should (equal (ai-code-prompt-context-prompt-text context)
                                "Original"))
                 "SUFFIX"))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                 (lambda () "/tmp/ai-code-test-history.org"))
                ((symbol-function 'ai-code--get-prompt-buffer)
                 (lambda (_file) (current-buffer)))
                ((symbol-function 'ai-code--append-prompt-to-buffer)
                 (lambda (prompt) (setq saved-prompt prompt)))
                ((symbol-function 'save-buffer) #'ignore)
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (prompt) (setq sent-prompt prompt) t)))
        (should (ai-code--write-prompt-to-file-and-send "Original"))
        (should (= suffix-calls 1))
        (should (equal saved-prompt "Original\nSUFFIX"))
        (should (equal sent-prompt "Original\nSUFFIX\n"))))))

(ert-deftest ai-code-test-submit-prompt-alternate-transport-shares-pipeline ()
  "Alternate transports still receive the prepared prompt exactly once."
  (let* ((suffix-calls 0)
        (sent-prompt nil)
        (ai-code-prompt-suffix-functions
         (list (lambda (_context) (cl-incf suffix-calls) "REVIEW"))))
    (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil))
              ((symbol-function 'ai-code--send-prompt)
               (lambda (_prompt)
                 (ert-fail "Default transport must not run"))))
      (should
       (ai-code--write-prompt-to-file-and-send
        "Verify"
        (lambda (prompt) (setq sent-prompt prompt) t)))
      (should (= suffix-calls 1))
      (should (equal sent-prompt "Verify\nREVIEW\n")))))

(ert-deftest ai-code-test-prompt-context-memoize-caches-nil-values ()
  "Prompt context memoization should evaluate each key once."
  (let ((context (ai-code--make-prompt-context :prompt-text "Prompt"))
        (calls 0))
    (dotimes (_ 2)
      (should-not
       (ai-code-prompt-context-memoize
        context 'classification
        (lambda ()
          (cl-incf calls)
          nil))))
    (should (= calls 1))))

(defmacro ai-code-test-with-stub-gptel (request-fn &rest body)
  "Evaluate BODY with `gptel-request' stubbed by REQUEST-FN.
GPTel is reported as available and blocking helpers are neutralized."
  (declare (indent 1))
  `(let ((ai-code-gptel-sync-timeout 1)
         (original-featurep (symbol-function 'featurep)))
     (cl-letf (((symbol-function 'featurep)
                (lambda (feature &optional subfeature)
                  (or (eq feature 'gptel)
                      (funcall original-featurep feature subfeature))))
               ((symbol-function 'gptel-request) ,request-fn)
               ((symbol-function 'gptel-abort) #'ignore)
               ((symbol-function 'sit-for) #'ignore))
       ,@body)))

(defun ai-code-test--gptel-sync-error-message (question)
  "Return the error message raised by `ai-code-call-gptel-sync' for QUESTION."
  (condition-case err
      (progn (ai-code-call-gptel-sync question) nil)
    (error (error-message-string err))))

(ert-deftest ai-code-test-call-gptel-sync-ignores-reasoning-before-final-response ()
  "A reasoning callback should not complete a synchronous GPTel request."
  (let ((aborted nil))
    (ai-code-test-with-stub-gptel
        (lambda (_question &rest args)
          (let ((callback (plist-get args :callback)))
            (funcall callback '(reasoning . "")
                     '(:status "HTTP/2 200" :error nil))
            (funcall callback '(reasoning . "more thinking")
                     '(:status "HTTP/2 200" :error nil))
            (funcall callback "NOT_CODE_CHANGE"
                     '(:status "HTTP/2 200" :error nil))))
      (cl-letf (((symbol-function 'gptel-abort)
                 (lambda (&rest _args) (setq aborted t))))
        (should (equal "NOT_CODE_CHANGE"
                       (ai-code-call-gptel-sync "Classify this prompt")))))
    (should-not aborted)))

(ert-deftest ai-code-test-call-gptel-sync-disables-tools-for-the-request ()
  "The synchronous request must not let the caller's GPTel tools run.
A background classification or headline request should never execute
tools on the user's machine, so tool use is suppressed for the request."
  (let ((gptel-use-tools t)
        (gptel-tools '(placeholder))
        (tools-enabled 'unset))
    (ai-code-test-with-stub-gptel
        (lambda (_question &rest args)
          (setq tools-enabled (and gptel-use-tools gptel-tools t))
          (funcall (plist-get args :callback)
                   "NO_TOOLS" '(:status "HTTP/2 200" :error nil)))
      (should (equal "NO_TOOLS" (ai-code-call-gptel-sync "Classify this prompt"))))
    (should-not tools-enabled)
    ;; The caller's configuration must be restored afterwards.
    (should gptel-use-tools)
    (should (equal gptel-tools '(placeholder)))))

(ert-deftest ai-code-test-call-gptel-sync-reports-abort ()
  "An aborted synchronous GPTel request should report the abort."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 'abort '(:status "abort" :error nil)))
    (let ((error-message
           (ai-code-test--gptel-sync-error-message "Abort this prompt")))
      (should (string-match-p "aborted" error-message)))))

(ert-deftest ai-code-test-call-gptel-sync-reports-empty-response-with-status ()
  "A nil response without an error field should report GPTel's status."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 nil '(:status "HTTP/2 200" :error nil)))
    (let ((error-message
           (ai-code-test--gptel-sync-error-message "Empty this prompt")))
      (should (string-match-p "HTTP/2 200" error-message)))))

(ert-deftest ai-code-test-call-gptel-sync-reports-gptel-error-field ()
  "A failed synchronous GPTel request should report INFO's error field."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 nil
                 '(:status "HTTP/2 500" :error "Backend failed")))
    (should (string-match-p
             "Backend failed"
             (ai-code-test--gptel-sync-error-message "Fail this prompt")))))

(ert-deftest ai-code-test-call-gptel-sync-error-includes-gptel-status ()
  "A failed request should surface INFO's status alongside the error."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 nil
                 '(:status "HTTP/2 429" :error "Rate limited")))
    (let ((error-message
           (ai-code-test--gptel-sync-error-message "Throttle this prompt")))
      (should (string-match-p "Rate limited" error-message))
      (should (string-match-p "HTTP/2 429" error-message)))))

(ert-deftest ai-code-test-call-gptel-sync-reports-error-arriving-with-reasoning ()
  "An error reported alongside a reasoning block must end the request."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 '(reasoning . "partial thought")
                 '(:status "HTTP/2 500" :error "Backend died mid-stream")))
    (should (string-match-p
             "Backend died mid-stream"
             (ai-code-test--gptel-sync-error-message "Break this prompt")))))

(ert-deftest ai-code-test-call-gptel-sync-rejects-string-response-with-error ()
  "A string response reported with an error must not be treated as an answer."
  (ai-code-test-with-stub-gptel
      (lambda (_question &rest args)
        (funcall (plist-get args :callback)
                 "partial output"
                 '(:status "HTTP/2 500" :error "Truncated")))
    (should (string-match-p
             "Truncated"
             (ai-code-test--gptel-sync-error-message "Truncate this prompt")))))

(ert-deftest ai-code-test-call-gptel-sync-shows-waiting-message ()
  "The blocking wait should show progress and clear it afterwards.
The progress message must stay out of the *Messages* log."
  (let ((callback nil)
        (messages nil)
        (logged-waiting nil))
    (ai-code-test-with-stub-gptel
        (lambda (_question &rest args)
          (setq callback (plist-get args :callback)))
      (cl-letf (((symbol-function 'sit-for)
                 (lambda (&rest _args)
                   (funcall callback "ANSWER"
                            '(:status "HTTP/2 200" :error nil))))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (let ((text (and format-string
                                    (apply #'format format-string args))))
                     (when (and text message-log-max
                                (string-match-p "GPTel" text))
                       (setq logged-waiting t))
                     (push text messages)))))
        (should (equal "ANSWER" (ai-code-call-gptel-sync "Question")))))
    (should (cl-some (lambda (text)
                       (and text (string-match-p "Waiting for GPTel" text)))
                     messages))
    (should-not logged-waiting)
    ;; The most recent message call clears the echo area.
    (should (null (car messages)))))

(ert-deftest ai-code-test-custom-prompt-suffix-provider-respects-switch ()
  "The custom suffix provider should honor the legacy suffix switch."
  (let ((ai-code-prompt-suffix-functions
         '(ai-code--custom-prompt-suffix-provider))
        (ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix "CUSTOM"))
    (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                   "Prompt\nCUSTOM"))
    (setq ai-code-use-prompt-suffix nil)
    (should (equal (ai-code--apply-prompt-suffixes "Prompt")
                   "Prompt"))))

(ert-deftest ai-code-test-prompt-suffix-provider-error-aborts-send ()
  "A failing suffix provider should stop the send operation."
  (let ((ai-code-prompt-suffix-functions
         (list (lambda (_context) (error "Broken provider"))))
        (ai-code-prompt-suffix nil)
        (ai-code-auto-test-type nil)
        (ai-code-auto-test-suffix nil)
        (ai-code-discussion-auto-follow-up-enabled nil)
        (ai-code-discussion-auto-follow-up-suffix nil)
        (ai-code-use-prompt-suffix t)
        sent-prompt)
    (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil))
              ((symbol-function 'ai-code--send-prompt)
               (lambda (prompt) (setq sent-prompt prompt))))
      (should-error (ai-code--write-prompt-to-file-and-send "Prompt")
                    :type 'user-error)
      (should-not sent-prompt))))

;; Helper macro to set up and tear down the test environment
(defmacro ai-code-with-test-repo (&rest body)
  "Set up a temporary git repository environment for testing.
This macro creates a temporary directory structure, mocks `magit-toplevel`,
evaluates BODY, and ensures everything is cleaned up afterward."
  `(let* ((git-root (expand-file-name "test-repo/" (file-truename temporary-file-directory)))
          (mock-file-in-repo (expand-file-name "src/main.js" git-root))
          (outside-file (expand-file-name "other-file.txt" (file-truename temporary-file-directory))))
     (unwind-protect
         (progn
           ;; Setup: Create dummy files and directories
           (make-directory (file-name-directory mock-file-in-repo) t)
           (with-temp-file mock-file-in-repo (insert "content"))
           (with-temp-file outside-file (insert "content"))
           ;; Execute test body with mocks
           (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) git-root))
                     ((symbol-function 'ai-code--git-root) (lambda (&optional dir) git-root))
                     ;; Keep the fake repo isolated when tests run inside a git worktree.
                     ((symbol-function 'ai-code--worktree-main-repo-root) #'ignore)
                     ((symbol-function 'magit-git-lines)
                      (lambda (&rest _args)
                        (let ((default-directory git-root))
                          (mapcar (lambda (f) (file-relative-name f git-root))
                                  (directory-files-recursively git-root ""))))))
             ,@body))
       ;; Teardown: Clean up dummy files and directories
       (when (file-exists-p mock-file-in-repo) (delete-file mock-file-in-repo))
       (when (file-exists-p outside-file) (delete-file outside-file))
       (when (file-directory-p (file-name-directory mock-file-in-repo))
         (delete-directory (file-name-directory mock-file-in-repo) t))
       (when (file-directory-p git-root) (delete-directory git-root t)))))

(ert-deftest ai-code-test-preprocess-path-in-repo ()
  "Test that a file path inside the git repo is made relative with an @-prefix."
  (ai-code-with-test-repo
   (let ((prompt (format "check file %s" mock-file-in-repo)))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      "check file @src/main.js")))))

(ert-deftest ai-code-test-preprocess-path-outside-repo ()
  "Test that a file path outside the git repo remains unchanged."
  (ai-code-with-test-repo
   (let ((prompt (format "check file %s" outside-file)))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      prompt)))))

(ert-deftest ai-code-test-preprocess-non-existent-path ()
  "Test that a non-existent file path remains unchanged."
  (ai-code-with-test-repo
   (let ((prompt "check file /tmp/non-existent-file.txt"))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      prompt)))))

(ert-deftest ai-code-test-preprocess-prompt-without-path ()
  "Test that a prompt with no file paths remains unchanged."
  (ai-code-with-test-repo
   (let ((prompt "this is a simple prompt"))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      prompt)))))

(ert-deftest ai-code-test-preprocess-multiple-paths ()
  "Test a prompt with multiple file paths (inside and outside the repo)."
  (ai-code-with-test-repo
   (let ((prompt (format "compare %s and %s" mock-file-in-repo outside-file)))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      (format "compare @src/main.js and %s" outside-file))))))

(ert-deftest ai-code-test-preprocess-preserves-whitespace ()
  "Test that original whitespace (including newlines) is preserved."
  (ai-code-with-test-repo
   (let ((prompt (format "check file %s\nand also\n  %s" mock-file-in-repo outside-file)))
     (should (string= (ai-code--preprocess-prompt-text prompt)
                      (format "check file @src/main.js\nand also\n  %s" outside-file))))))

(ert-deftest ai-code-test-preprocess-not-in-git-repo ()
  "Test that paths are not modified when not in a git repository."
  (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) nil)))
    (let ((prompt "check file /some/file.txt"))
      (should (string= (ai-code--preprocess-prompt-text prompt)
                       prompt)))))

(ert-deftest ai-code-test-prompt-send-block-in-prompt-file-sends-directly ()
  "Send block directly when current buffer is the prompt file."
  (let ((sent-prompt nil)
        (read-called nil)
        (insert-called nil))
    (with-temp-buffer
      (insert "line one\nline two\n\nline three")
      (goto-char (point-min))
      (setq-local buffer-file-name
                  (expand-file-name ai-code-prompt-file-name temporary-file-directory))
      (cl-letf (((symbol-function 'ai-code--send-prompt)
                 (lambda (prompt)
                   (setq sent-prompt prompt)))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _args)
                   (setq read-called t)
                   "edited prompt"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _args)
                   (setq insert-called t)))
                ((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'region-beginning) (lambda () (point-min)))
                ((symbol-function 'region-end) (lambda () (+ (point-min) 17))))
        (ai-code-prompt-send-block)))
    (should (string= sent-prompt "line one\nline two"))
    (should-not read-called)
    (should-not insert-called)))

(ert-deftest ai-code-test-prompt-send-block-in-other-buffer-confirms-before-send ()
  "Ask confirmation and edit prompt before sending when not in prompt file."
  (let ((read-args nil)
        (inserted-prompt nil)
        (sent-directly nil))
    (with-temp-buffer
      (insert "line one\nline two\n\nline three")
      (goto-char (point-min))
      (setq-local buffer-file-name (expand-file-name "notes.org" temporary-file-directory))
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional initial-input candidate-list)
                   (setq read-args (list prompt initial-input candidate-list))
                   "edited prompt"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt)
                   (setq inserted-prompt prompt)))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (&rest _args)
                   (setq sent-directly t)))
                ((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'region-beginning) (lambda () (point-min)))
                ((symbol-function 'region-end) (lambda () (+ (point-min) 17))))
        (ai-code-prompt-send-block)))
    (should (equal read-args
                   '("Confirm and edit prompt before sending: "
                     "line one\nline two"
                     nil)))
    (should (string= inserted-prompt "edited prompt"))
    (should-not sent-directly)))

(ert-deftest ai-code-test-prompt-send-block-on-org-headline-calls-implement-todo ()
  "Test that running send block on Org headline triggers `ai-code-implement-todo`."
  (let ((implement-called nil))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Implement feature x")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'ai-code-implement-todo)
                 (lambda (&rest _args)
                   (interactive)
                   (setq implement-called t))))
        (ai-code-prompt-send-block)))
    (should implement-called)))

(ert-deftest ai-code-test-prompt-send-block-fallback-to-org-ctrl-c-ctrl-c ()
  "Test that running send block without headline or region falls back to `org-ctrl-c-ctrl-c`."
  (let ((fallback-called nil))
    (with-temp-buffer
      (org-mode)
      (insert "some random text")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'org-ctrl-c-ctrl-c)
                 (lambda (&rest _args)
                   (interactive)
                   (setq fallback-called t))))
        (ai-code-prompt-send-block)))
    (should fallback-called)))

(ert-deftest ai-code-test-search-notes-with-ai-includes-task-and-additional-scopes ()
  "Test that note search always includes task files and can add note paths."
  (ai-code-with-test-repo
   (let* ((files-dir (expand-file-name ".ai.code.files" git-root))
          (roam-dir (expand-file-name "roam" git-root))
          (external-dir (file-truename (make-temp-file "ai-code-external-notes" t)))
          (org-roam-directory roam-dir)
          (ai-code-note-search-additional-paths (list 'org-roam-directory external-dir))
          (asked-scopes nil)
          (inserted-prompt nil))
     (make-directory roam-dir t)
     (unwind-protect
         (progn
             (cl-letf (((symbol-function 'y-or-n-p)
                        (lambda (prompt)
                          (push prompt asked-scopes)
                          t))
                      ((symbol-function 'ai-code-read-string)
                       (lambda (prompt &optional initial-input _candidate-list)
                         (cond
                          ((string-match-p "Search notes for" prompt)
                          "auth design notes")
                         ((string-match-p "Confirm search prompt" prompt)
                          initial-input)
                         (t
                          (ert-fail (format "Unexpected prompt: %s" prompt))))))
                      ((symbol-function 'read-string)
                       (lambda (prompt &optional initial-input &rest _)
                         (should (string-match-p "Confirm search prompt" prompt))
                         initial-input))
                     ((symbol-function 'ai-code--insert-prompt)
                      (lambda (prompt)
                        (setq inserted-prompt prompt)))
                     ((symbol-function 'message)
                      (lambda (&rest _args) nil)))
             (let ((ai-code-prompt-suffix nil)
                   (ai-code-auto-test-type nil)
                   (ai-code-auto-test-suffix nil)
                   (ai-code-discussion-auto-follow-up-enabled nil)
                   (ai-code-discussion-auto-follow-up-suffix nil)
                    (ai-code-use-prompt-suffix nil))
                (ai-code-search-notes-with-ai))
              (should inserted-prompt)
              (should (= (length asked-scopes) 1))
              (should (string-match-p
                       (regexp-quote "Include additional note search paths from `ai-code-note-search-additional-paths`")
                       (car asked-scopes)))
              (should (string-match-p (regexp-quote files-dir) (car asked-scopes)))
              (should (string-match-p
                       (regexp-quote (concat "Search my notes and related files for: auth design notes\n"
                                             "Search scope paths:\n"
                                             "- @" (file-relative-name files-dir git-root) "\n"
                                             "- @" (file-relative-name roam-dir git-root) "\n"
                                             "- " external-dir "\n"
                                             "Use the available search tools to inspect the selected paths.\n"
                                             "Focus on relevant information inside files, not just file names.\n"
                                             "Return the most relevant paths, matched excerpts, and a concise answer."))
                       inserted-prompt))))
        (when (file-directory-p external-dir)
          (delete-directory external-dir t))))))

(ert-deftest ai-code-test-search-notes-with-ai-keeps-task-files-when-additional-scopes-declined ()
  "Test that note search still searches task files when extras are declined."
  (ai-code-with-test-repo
   (let* ((files-dir (expand-file-name ".ai.code.files" git-root))
          (external-dir (file-truename (make-temp-file "ai-code-external-notes" t)))
          (ai-code-note-search-additional-paths (list external-dir))
          (asked-scopes nil)
          (sent-command nil))
     (cl-letf (((symbol-function 'y-or-n-p)
                (lambda (prompt)
                  (push prompt asked-scopes)
                  nil))
               ((symbol-function 'ai-code-read-string)
                (lambda (prompt &optional initial-input _candidate-list)
                  (cond
                   ((string-match-p "Search notes for" prompt)
                    "base only")
                   ((string-match-p "Confirm search prompt" prompt)
                    initial-input)
                   (t
                    (ert-fail (format "Unexpected prompt: %s" prompt))))))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _)
                  (should (string-match-p "Confirm search prompt" prompt))
                  initial-input))
               ((symbol-function 'ai-code-cli-send-command)
                (lambda (command)
                  (setq sent-command command)))
                ((symbol-function 'ai-code-cli-switch-to-buffer)
                 (lambda ()))
               ((symbol-function 'message)
                (lambda (&rest _args) nil)))
       (unwind-protect
           (progn
             (let ((ai-code-prompt-suffix nil)
                   (ai-code-auto-test-type nil)
                   (ai-code-auto-test-suffix nil)
                   (ai-code-discussion-auto-follow-up-enabled nil)
                   (ai-code-discussion-auto-follow-up-suffix nil)
                   (ai-code-use-prompt-suffix nil))
               (ai-code-search-notes-with-ai))
             (should (= (length asked-scopes) 1))
             (should (string-match-p (regexp-quote files-dir) (car asked-scopes)))
             (should (string-match-p
                      (regexp-quote (concat "Search my notes and related files for: base only\n"
                                            "Search scope paths:\n"
                                            "- @" (file-relative-name files-dir git-root) "\n"
                                            "Use the available search tools to inspect the selected paths.\n"
                                            "Focus on relevant information inside files, not just file names.\n"
                                            "Return the most relevant paths, matched excerpts, and a concise answer.\n"))
                      sent-command))
             (should-not (string-match-p (regexp-quote external-dir) sent-command)))
         (when (file-directory-p external-dir)
           (delete-directory external-dir t)))))))

(ert-deftest ai-code-test-search-notes-with-ai-includes-region-context ()
  "Test that note search includes selected region text as context."
  (ai-code-with-test-repo
   (let ((sent-command nil))
     (cl-letf (((symbol-function 'y-or-n-p) (lambda (_prompt) nil))
               ((symbol-function 'ai-code-read-string)
                (lambda (prompt &optional initial-input _candidate-list)
                  (cond
                   ((string-match-p "Search notes for" prompt) "find auth")
                   ((string-match-p "Confirm search prompt" prompt) initial-input)
                   (t (ert-fail (format "Unexpected prompt: %s" prompt))))))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _)
                  (should (string-match-p "Confirm search prompt" prompt))
                  initial-input))
               ((symbol-function 'ai-code-cli-send-command)
                (lambda (command) (setq sent-command command)))
               ((symbol-function 'ai-code-cli-switch-to-buffer) (lambda ()))
               ((symbol-function 'message) (lambda (&rest _args) nil))
               ((symbol-function 'use-region-p) (lambda () t))
               ((symbol-function 'region-beginning) (lambda () 1))
               ((symbol-function 'region-end) (lambda () 20))
               ((symbol-function 'buffer-substring-no-properties)
                (lambda (_beg _end) "selected region text")))
       (let ((ai-code-prompt-suffix nil)
             (ai-code-auto-test-type nil)
             (ai-code-auto-test-suffix nil)
             (ai-code-discussion-auto-follow-up-enabled nil)
             (ai-code-discussion-auto-follow-up-suffix nil)
             (ai-code-use-prompt-suffix nil))
         (ai-code-search-notes-with-ai))
       (should sent-command)
       (should (string-match-p "selected region text" sent-command))
       (should (string-match-p "Context:" sent-command))))))

(ert-deftest ai-code-test-search-notes-with-ai-includes-clipboard-with-prefix-arg ()
  "Test that note search includes clipboard with a prefix argument."
  (ai-code-with-test-repo
   (let* ((files-dir (expand-file-name ".ai.code.files" git-root))
          (sent-command nil))
     (cl-letf (((symbol-function 'y-or-n-p) (lambda (_prompt) nil))
               ((symbol-function 'ai-code-read-string)
                (lambda (prompt &optional initial-input _candidate-list)
                  (cond
                   ((string-match-p "Search notes for" prompt) "find errors")
                   ((string-match-p "Confirm search prompt" prompt) initial-input)
                   (t (ert-fail (format "Unexpected prompt: %s" prompt))))))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _)
                  (should (string-match-p "Confirm search prompt" prompt))
                  initial-input))
               ((symbol-function 'ai-code-cli-send-command)
                (lambda (command) (setq sent-command command)))
               ((symbol-function 'ai-code-cli-switch-to-buffer) (lambda ()))
               ((symbol-function 'message) (lambda (&rest _args) nil))
               ((symbol-function 'use-region-p) (lambda () nil))
               ((symbol-function 'ai-code--get-clipboard-text)
                (lambda () "clipboard content here")))
       (let ((ai-code-prompt-suffix nil)
             (ai-code-auto-test-type nil)
             (ai-code-auto-test-suffix nil)
             (ai-code-discussion-auto-follow-up-enabled nil)
             (ai-code-discussion-auto-follow-up-suffix nil)
             (ai-code-use-prompt-suffix nil))
         (ai-code-search-notes-with-ai '(4)))
       (should sent-command)
       (should (string-match-p "clipboard content here" sent-command))
       (should (string-match-p "Clipboard context:" sent-command))))))

(ert-deftest ai-code-test-setup-snippets-finds-directory ()
  "Test that ai-code--setup-snippets can locate the snippets directory."
  ;; This test verifies that locate-library can find the correct library
  ;; and that the snippets directory path is constructed correctly
  (let ((lib-path (locate-library "ai-code")))
    ;; Library should be found
    (should lib-path)
    ;; Construct expected snippet directory path
    (let ((snippet-dir (expand-file-name "snippets"
                                         (file-name-directory (file-truename lib-path)))))
      ;; Snippet directory should exist
      (should (file-directory-p snippet-dir))
      ;; Snippet directory should contain the ai-code-prompt-mode subdirectory
      (let ((ai-code-prompt-mode-dir (expand-file-name "ai-code-prompt-mode" snippet-dir)))
        (should (file-directory-p ai-code-prompt-mode-dir))))))

(ert-deftest ai-code-test-auto-mode-alist-pattern ()
  "Test that `auto-mode-alist` correctly matches .ai.code.prompt.org."
  (let ((entry (assoc "/\\.ai\\.code\\.files/.*\\.org\\'" auto-mode-alist)))
    (should entry)
    (should (eq (cdr entry) 'ai-code-prompt-mode))))

;;; Tests for filepath completion functionality

(ert-deftest ai-code-test-dedupe-preserve-order ()
  "Test that ai-code--dedupe-preserve-order removes duplicates while preserving order."
  ;; Test basic deduplication
  (let ((items '("a" "b" "c" "b" "a" "d")))
    (should (equal (ai-code--dedupe-preserve-order items)
                   '("a" "b" "c" "d"))))
  
  ;; Test empty list
  (should (equal (ai-code--dedupe-preserve-order '()) '()))
  
  ;; Test list with no duplicates
  (let ((items '("x" "y" "z")))
    (should (equal (ai-code--dedupe-preserve-order items)
                   '("x" "y" "z"))))
  
  ;; Test all duplicates
  (let ((items '("same" "same" "same")))
    (should (equal (ai-code--dedupe-preserve-order items)
                   '("same")))))

(ert-deftest ai-code-test-file-in-git-repo-p ()
  "Test that ai-code--file-in-git-repo-p correctly identifies files in git repo."
  (ai-code-with-test-repo
   ;; File in repo should return non-nil
   (should (ai-code--file-in-git-repo-p mock-file-in-repo git-root))
   
   ;; File outside repo should return nil
   (should-not (ai-code--file-in-git-repo-p outside-file git-root))
   
   ;; Non-existent file should return nil
   (should-not (ai-code--file-in-git-repo-p "/tmp/non-existent-file.txt" git-root))
   
   ;; nil file should return nil
   (should-not (ai-code--file-in-git-repo-p nil git-root))))

(ert-deftest ai-code-test-relative-filepath ()
  "Test that ai-code--relative-filepath returns correct relative paths with @ prefix."
  (ai-code-with-test-repo
   ;; Test file in subdirectory
   (let ((result (ai-code--relative-filepath mock-file-in-repo git-root)))
     (should (string= result "@src/main.js")))))

(ert-deftest ai-code-test-buffer-file-list ()
  "Test that ai-code--buffer-file-list returns buffer files excluding skip-files."
  (ai-code-with-test-repo
   (let ((test-file-1 (expand-file-name "buf1.el" git-root))
         (test-file-2 (expand-file-name "buf2.el" git-root))
         (test-file-3 (expand-file-name "buf3.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test files
           (with-temp-file test-file-1 (insert "content1"))
           (with-temp-file test-file-2 (insert "content2"))
           (with-temp-file test-file-3 (insert "content3"))
           
           ;; Mock ai-code--git-ignored-repo-file-p
           (cl-letf (((symbol-function 'ai-code--git-ignored-repo-file-p)
                      (lambda (file root) nil)))
             
             ;; Open files in buffers
             (let ((buf1 (find-file-noselect test-file-1))
                   (buf2 (find-file-noselect test-file-2))
                   (buf3 (find-file-noselect test-file-3)))
               (unwind-protect
                   (progn
                     ;; Test without skip-files
                     (let ((result (ai-code--buffer-file-list git-root)))
                       (should (member test-file-1 result))
                       (should (member test-file-2 result))
                       (should (member test-file-3 result)))
                     
                     ;; Test with skip-files
                     (let ((result (ai-code--buffer-file-list
                                   git-root
                                   (list (file-truename test-file-1)))))
                       (should-not (member test-file-1 result))
                       (should (member test-file-2 result))
                       (should (member test-file-3 result))))

                 ;; Kill buffers
                 (when (buffer-live-p buf1) (kill-buffer buf1))
                 (when (buffer-live-p buf2) (kill-buffer buf2))
                 (when (buffer-live-p buf3) (kill-buffer buf3))))))
       
       ;; Cleanup files
       (when (file-exists-p test-file-1) (delete-file test-file-1))
       (when (file-exists-p test-file-2) (delete-file test-file-2))
       (when (file-exists-p test-file-3) (delete-file test-file-3))))))

(ert-deftest ai-code-test-normalize-path ()
  "Test that ai-code--normalize-path returns correct normalized paths."
  (ai-code-with-test-repo
   (let ((existing-file mock-file-in-repo)
         (non-existing-file (expand-file-name "non-existent.el" git-root)))
     ;; Test with existing file - should return truename
     (let ((result (ai-code--normalize-path existing-file)))
       (should (string= result (file-truename existing-file))))

     ;; Test with non-existing file - should return expanded path
     (let ((result (ai-code--normalize-path non-existing-file)))
       (should (string= result (expand-file-name non-existing-file)))))))

(ert-deftest ai-code-test-candidate-path-in-repo ()
  "Test that ai-code--candidate-path returns relative path for in-repo files."
  (ai-code-with-test-repo
   (let ((test-file (expand-file-name "src/test.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test file
           (make-directory (file-name-directory test-file) t)
           (with-temp-file test-file (insert "content"))
           
           (let ((result (ai-code--candidate-path test-file (file-truename git-root))))
             ;; Should return relative path with @ prefix
             (should (string= result "@src/test.el"))))
       
       ;; Cleanup
       (when (file-exists-p test-file) (delete-file test-file))))))

(ert-deftest ai-code-test-candidate-path-out-of-repo ()
  "Test that ai-code--candidate-path returns absolute path for out-of-repo files."
  (ai-code-with-test-repo
   (let ((out-file (expand-file-name "outside.el" temporary-file-directory)))
     (unwind-protect
         (progn
           ;; Create file outside repo
           (with-temp-file out-file (insert "content"))
           
           (let ((result (ai-code--candidate-path out-file (file-truename git-root))))
             ;; Should return absolute path (truename)
             (should (string= result (file-truename out-file)))))
       
       ;; Cleanup
       (when (file-exists-p out-file) (delete-file out-file))))))

(ert-deftest ai-code-test-visible-window-files ()
  "Test that ai-code--visible-window-files returns files from visible windows."
  (ai-code-with-test-repo
   (let ((test-file-1 (expand-file-name "file1.el" git-root))
         (test-file-2 (expand-file-name "file2.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test files
           (with-temp-file test-file-1 (insert "content1"))
           (with-temp-file test-file-2 (insert "content2"))
           
           ;; Open files in buffers
           (let ((buf1 (find-file-noselect test-file-1))
                 (buf2 (find-file-noselect test-file-2)))
             (unwind-protect
                 (progn
                   ;; Mock window-list to simulate visible windows
                   (cl-letf (((symbol-function 'window-list)
                              (lambda (&optional _frame _no-minibuf &rest _args)
                                (list (selected-window))))
                            ((symbol-function 'window-buffer)
                             (lambda (win)
                               (if (eq win (selected-window))
                                   buf1
                                 buf2)))
                            ((symbol-function 'selected-window)
                             (lambda () 'mock-window)))
                     (let ((result (ai-code--visible-window-files)))
                       ;; Should contain the file from the mocked window
                       (should (member test-file-1 result))
                       ;; Should not filter by git repo (unlike old implementation)
                       (should (= 1 (length result))))))
               
               ;; Kill buffers
               (when (buffer-live-p buf1) (kill-buffer buf1))
               (when (buffer-live-p buf2) (kill-buffer buf2)))))
       
       ;; Cleanup
       (when (file-exists-p test-file-1) (delete-file test-file-1))
       (when (file-exists-p test-file-2) (delete-file test-file-2))))))

(ert-deftest ai-code-test-recent-buffer-paths ()
  "Test that ai-code--recent-buffer-paths returns recent buffer paths."
  (ai-code-with-test-repo
   (let ((test-file-1 (expand-file-name "recent1.el" git-root))
         (test-file-2 (expand-file-name "recent2.el" git-root))
         (test-file-3 (expand-file-name "recent3.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test files
           (with-temp-file test-file-1 (insert "content1"))
           (with-temp-file test-file-2 (insert "content2"))
           (with-temp-file test-file-3 (insert "content3"))
           
           ;; Open files in buffers (most recent first in buffer-list)
           (let ((buf1 (find-file-noselect test-file-1))
                 (buf2 (find-file-noselect test-file-2))
                 (buf3 (find-file-noselect test-file-3)))
             (unwind-protect
                 (progn
                   (cl-letf (((symbol-function 'buffer-list)
                              (lambda (&rest _args) (list buf3 buf2 buf1))))
                     (let ((result
                            (ai-code--recent-buffer-paths
                             (file-truename git-root))))
                     ;; Should return candidate paths (relative with @ prefix for in-repo)
                     (should (member "@recent1.el" result))
                     (should (member "@recent2.el" result))
                     (should (member "@recent3.el" result))
                     ;; Should limit to 5 files
                     (should (<= (length result) 5)))))

                 ;; Kill buffers
                 (when (buffer-live-p buf1) (kill-buffer buf1))
                 (when (buffer-live-p buf2) (kill-buffer buf2))
               (when (buffer-live-p buf3) (kill-buffer buf3)))))
       
       ;; Cleanup
       (when (file-exists-p test-file-1) (delete-file test-file-1))
       (when (file-exists-p test-file-2) (delete-file test-file-2))
       (when (file-exists-p test-file-3) (delete-file test-file-3))))))

(ert-deftest ai-code-test-recent-buffer-paths-includes-dired ()
  "Test that ai-code--recent-buffer-paths includes Dired directories."
  (ai-code-with-test-repo
   (let ((dired-dir (expand-file-name "testdir/" git-root))
         (dired-buf nil))
     (unwind-protect
         (progn
           ;; Create test directory
           (make-directory dired-dir t)
           
           ;; Open dired buffer
           (setq dired-buf (dired-noselect dired-dir))
           
           (cl-letf (((symbol-function 'buffer-list)
                      (lambda (&rest _args) (list dired-buf))))
             (let ((result (ai-code--recent-buffer-paths (file-truename git-root))))
               ;; Should include the dired directory
               (should (member "@testdir/" result)))))
       
       ;; Cleanup
       (when (buffer-live-p dired-buf) (kill-buffer dired-buf))
       (when (file-directory-p dired-dir) (delete-directory dired-dir))))))

(ert-deftest ai-code-test-current-frame-dired-paths ()
  "Test that ai-code--current-frame-dired-paths returns Dired directories."
  (ai-code-with-test-repo
   (let ((dired-dir-1 (expand-file-name "src/" git-root))
         (dired-dir-2 (expand-file-name "test/" git-root))
         (dired-buf-1 nil)
         (dired-buf-2 nil))
     (unwind-protect
         (progn
           ;; Create test directories
           (make-directory dired-dir-1 t)
           (make-directory dired-dir-2 t)
           
           ;; Open dired buffers
           (setq dired-buf-1 (dired-noselect dired-dir-1))
           (setq dired-buf-2 (dired-noselect dired-dir-2))
           
           ;; Mock window-list and git-ignored check
           (cl-letf (((symbol-function 'window-list)
                      (lambda (&optional _frame _no-minibuf &rest _args)
                        (list 'win1 'win2)))
                     ((symbol-function 'window-buffer)
                      (lambda (win)
                        (if (eq win 'win1) dired-buf-1 dired-buf-2)))
                     ((symbol-function 'ai-code--git-ignored-repo-file-p)
                      (lambda (file root) nil)))
             
             (let ((result (ai-code--current-frame-dired-paths (file-truename git-root))))
               ;; Should include both dired directories
               (should (member "@src/" result))
               (should (member "@test/" result)))))
       
       ;; Cleanup
       (when (buffer-live-p dired-buf-1) (kill-buffer dired-buf-1))
       (when (buffer-live-p dired-buf-2) (kill-buffer dired-buf-2))
       (when (file-directory-p dired-dir-1) (delete-directory dired-dir-1 t))
       (when (file-directory-p dired-dir-2) (delete-directory dired-dir-2 t))))))

(ert-deftest ai-code-test-prompt-filepath-candidates-prioritizes-visible-windows ()
  "Test that ai-code--prompt-filepath-candidates prioritizes visible window files."
  (ai-code-with-test-repo
   (let ((visible-file (expand-file-name "visible.el" git-root))
         (buffer-file (expand-file-name "buffer.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test files
           (with-temp-file visible-file (insert "visible"))
           (with-temp-file buffer-file (insert "buffer"))
           
           ;; Mock dependencies
           (cl-letf (((symbol-function 'ai-code--git-ignored-repo-file-p)
                      (lambda (file root) nil))
                     ((symbol-function 'ai-code--visible-window-files)
                      (lambda () (list visible-file)))
                     ((symbol-function 'ai-code--current-frame-dired-paths)
                      (lambda (root) '()))
                     ((symbol-function 'ai-code--recent-buffer-paths)
                      (lambda (root) '()))
                     ((symbol-function 'ai-code--buffer-file-list)
                      (lambda (root skip) (list buffer-file)))
                     ((symbol-function 'ai-code--repo-recent-files)
                      (lambda (root) '())))
             
             (let ((candidates (ai-code--prompt-filepath-candidates)))
               ;; Visible file should come before buffer file
               (should (equal candidates '("@visible.el" "@buffer.el"))))))
       
       ;; Cleanup
       (when (file-exists-p visible-file) (delete-file visible-file))
       (when (file-exists-p buffer-file) (delete-file buffer-file))))))

(ert-deftest ai-code-test-prompt-filepath-candidates-includes-dired-directories ()
  "Test that ai-code--prompt-filepath-candidates includes Dired directories."
  (ai-code-with-test-repo
   (let ((test-file (expand-file-name "file.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test file
           (with-temp-file test-file (insert "content"))
           
           ;; Mock dependencies
                   (cl-letf (((symbol-function 'ai-code--git-ignored-repo-file-p)
                              (lambda (_file _root) nil))
                     ((symbol-function 'ai-code--visible-window-files)
                      (lambda () '()))
                     ((symbol-function 'ai-code--current-frame-dired-paths)
                      (lambda (_root) '("@src/" "@test/")))
                     ((symbol-function 'ai-code--recent-buffer-paths)
                      (lambda (_root) '()))
                     ((symbol-function 'ai-code--buffer-file-list)
                      (lambda (_root _skip) (list test-file)))
                     ((symbol-function 'ai-code--repo-recent-files)
                      (lambda (_root) '())))
             
             (let ((candidates (ai-code--prompt-filepath-candidates)))
               ;; Both dired directories should be included in candidates
               (should (member "@src/" candidates))
               (should (member "@test/" candidates))
               ;; Test file should also be included
               (should (member "@file.el" candidates))
               ;; Dired directories should come before buffer files
               (let ((src-pos (cl-position "@src/" candidates :test #'string=))
                     (test-pos (cl-position "@test/" candidates :test #'string=))
                     (file-pos (cl-position "@file.el" candidates :test #'string=)))
                 (should (< src-pos file-pos))
                 (should (< test-pos file-pos))))))
       
       ;; Cleanup
       (when (file-exists-p test-file) (delete-file test-file))))))

(ert-deftest ai-code-test-prompt-filepath-candidates-excludes-current-file ()
  "Test that ai-code--prompt-filepath-candidates excludes the current file."
  (ai-code-with-test-repo
   (let ((test-file (expand-file-name "current.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test file
           (with-temp-file test-file (insert "content"))
           
           ;; Mock dependencies
           (cl-letf (((symbol-function 'ai-code--git-ignored-repo-file-p)
                      (lambda (file root) nil))
                     ((symbol-function 'ai-code--repo-recent-files)
                      (lambda (root) (list test-file))))
             
             ;; Test with current buffer being the test file
             (with-current-buffer (find-file-noselect test-file)
               (unwind-protect
                   (let ((candidates (ai-code--prompt-filepath-candidates)))
                     ;; Current file should be excluded
                     (should-not (member "@current.el" candidates)))
                 (kill-buffer)))))
       
       ;; Cleanup
       (when (file-exists-p test-file) (delete-file test-file))))))

(ert-deftest ai-code-test-prompt-filepath-candidates-excludes-ai-code-files ()
  "Test that ai-code--prompt-filepath-candidates excludes files under .ai.code.files."
  (ai-code-with-test-repo
   (let ((ai-files-dir (expand-file-name ".ai.code.files" git-root))
         (task-file (expand-file-name ".ai.code.files/task.org" git-root))
         (normal-file (expand-file-name "normal.el" git-root)))
     (unwind-protect
         (progn
           ;; Create test files
           (make-directory ai-files-dir t)
           (with-temp-file task-file (insert "task"))
           (with-temp-file normal-file (insert "normal"))
           
           ;; Mock dependencies
           (cl-letf (((symbol-function 'ai-code--git-ignored-repo-file-p)
                      (lambda (file root) nil))
                     ((symbol-function 'ai-code--repo-recent-files)
                      (lambda (root) (list task-file normal-file))))
             
             (let ((candidates (ai-code--prompt-filepath-candidates)))
               ;; Task file should be excluded
               (should-not (cl-some (lambda (c) (string-prefix-p "@.ai.code.files/" c))
                                    candidates))
               ;; Normal file should be included
               (should (member "@normal.el" candidates)))))
       
       ;; Cleanup
       (when (file-exists-p task-file) (delete-file task-file))
       (when (file-exists-p normal-file) (delete-file normal-file))
       (when (file-directory-p ai-files-dir) (delete-directory ai-files-dir))))))

(ert-deftest ai-code-test-prompt-filepath-capf-returns-candidates-after-at ()
  "Test that ai-code--prompt-filepath-capf returns candidates when '@' is typed."
  (ai-code-with-test-repo
   (with-temp-buffer
     ;; Insert text with @ symbol
     (insert "Check @")
     
     ;; Mock dependencies
     (cl-letf (((symbol-function 'ai-code--prompt-filepath-candidates)
                (lambda () '("@file1.el" "@file2.el"))))
       
       (let* ((result (ai-code--prompt-filepath-capf))
              (start (nth 0 result))
              (end (nth 1 result))
              (candidates (nth 2 result))
              (props (nthcdr 3 result)))
         ;; Should return completion table
         (should result)
         (should (= start (- (point) 1)))  ; start position at @
         (should (= end (point)))          ; end position at current point
         (should (equal candidates '("@file1.el" "@file2.el"))) ; candidates
         (should (eq (plist-get props :exclusive) 'no)))))))

(ert-deftest ai-code-test-prompt-filepath-capf-no-candidates-without-at ()
  "Test that ai-code--prompt-filepath-capf returns nil when '@' is not present."
  (ai-code-with-test-repo
   (with-temp-buffer
     ;; Insert text without @ symbol
     (insert "Check file")
     
     ;; Should return nil
     (should-not (ai-code--prompt-filepath-capf)))))

(ert-deftest ai-code-test-prompt-filepath-capf-partial-match ()
  "Test that ai-code--prompt-filepath-capf works with partial file paths after '@'."
  (ai-code-with-test-repo
   (with-temp-buffer
     (insert "Check @src/ma")
     (let ((at-position (- (point) (length "src/ma"))))
       (cl-letf (((symbol-function 'ai-code--prompt-filepath-candidates)
                  (lambda () '("@src/main.el" "@src/main.js"))))
         (let* ((result (ai-code--prompt-filepath-capf))
                (start (nth 0 result))
                (end (nth 1 result))
                (candidates (nth 2 result)))
           (should result)
           (should (= start (1- at-position)))
           (should (= end (point)))
           (should (equal candidates '("@src/main.el" "@src/main.js")))))))))

(ert-deftest ai-code-test-prompt-auto-trigger-filepath-completion ()
  "Test that ai-code--prompt-auto-trigger-filepath-completion triggers completion after '@'."
  (ai-code-with-test-repo
   (with-temp-buffer
     ;; Insert @ symbol
     (insert "@")
     
     ;; Mock filepath candidates and selection
     (cl-letf (((symbol-function 'ai-code--prompt-filepath-candidates)
                (lambda () '("@src/main.el")))
               ((symbol-function 'completing-read)
                (lambda (_prompt candidates &rest _args)
                  (car candidates))))
       
       ;; Call auto-trigger function
       (ai-code--prompt-auto-trigger-filepath-completion)
       
       ;; Should replace @ with chosen candidate
       (should (string= (buffer-string) "@src/main.el"))))))

(ert-deftest ai-code-test-prompt-auto-trigger-no-trigger-without-at ()
  "Test that ai-code--prompt-auto-trigger-filepath-completion doesn't trigger without '@'."
  (ai-code-with-test-repo
   (with-temp-buffer
     ;; Insert text without @
     (insert "text")
     
     ;; Mock completion-at-point
     (let ((completion-called nil))
       (cl-letf (((symbol-function 'completion-at-point)
                  (lambda () (setq completion-called t))))
         
         ;; Call auto-trigger function
         (ai-code--prompt-auto-trigger-filepath-completion)
         
         ;; Should NOT have called completion-at-point
         (should-not completion-called))))))

;;; Tests for # symbol completion in prompt mode

(ert-deftest ai-code-test-prompt-auto-trigger-hash-with-file ()
  "Test that # auto-trigger completes symbols from @file in prompt mode."
  (let ((git-root (expand-file-name "test-repo/" temporary-file-directory))
        (test-file (expand-file-name "src/test.el" (expand-file-name "test-repo/" temporary-file-directory))))
    (unwind-protect
        (progn
          ;; Setup: Create test file with symbols
          (make-directory (file-name-directory test-file) t)
          (with-temp-file test-file
            (insert "(defun prompt-test-symbol () nil)\n"))
          
          (require 'ai-code-input nil t)
          (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) git-root))
                    ((symbol-function 'completing-read)
                     (lambda (prompt candidates &rest args)
                       "prompt-test-symbol")))
            (with-temp-buffer
              (insert "@src/test.el#")
              
              ;; Call auto-trigger
              (ai-code--prompt-auto-trigger-filepath-completion)
              
              ;; Should have replaced # with #symbol
              (should (string-match-p "#prompt-test-symbol" (buffer-string))))))
      ;; Cleanup
      (when (file-exists-p test-file) (delete-file test-file))
      (when (file-directory-p (file-name-directory test-file))
        (delete-directory (file-name-directory test-file)))
      (when (file-directory-p git-root) (delete-directory git-root)))))

(ert-deftest ai-code-test-prompt-auto-trigger-hash-without-file ()
  "Test that # auto-trigger does nothing without valid @file in prompt mode."
  (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) "/tmp/repo/")))
    (with-temp-buffer
      (insert "#")
      
      (let ((original-content (buffer-string)))
        (ai-code--prompt-auto-trigger-filepath-completion)
        
        ;; Content should be unchanged (no completion without @file)
        (should (string= original-content (buffer-string)))))))

(ert-deftest ai-code-test-prompt-auto-trigger-hash-nonexistent-file ()
  "Test that # auto-trigger handles nonexistent files gracefully in prompt mode."
  (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) "/tmp/repo/")))
    (with-temp-buffer
      (insert "@nonexistent/file.el#")
      
      (let ((original-content (buffer-string)))
        (ai-code--prompt-auto-trigger-filepath-completion)
        
        ;; Content should be unchanged (file doesn't exist)
        (should (string= original-content (buffer-string)))))))

(ert-deftest ai-code-test-prompt-auto-trigger-hash-no-symbols ()
  "Test that # auto-trigger handles files with no symbols in prompt mode."
  (let ((git-root (expand-file-name "test-repo/" temporary-file-directory))
        (test-file (expand-file-name "src/empty.txt" (expand-file-name "test-repo/" temporary-file-directory))))
    (unwind-protect
        (progn
          ;; Setup: Create empty test file
          (make-directory (file-name-directory test-file) t)
          (with-temp-file test-file
            (insert "no symbols here"))
          
          (require 'ai-code-input nil t)
          (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) git-root)))
            (with-temp-buffer
              (insert "@src/empty.txt#")
              
              (let ((original-content (buffer-string)))
                (ai-code--prompt-auto-trigger-filepath-completion)
                
                ;; Content should be unchanged (no symbols to complete)
                (should (string= original-content (buffer-string)))))))
      ;; Cleanup
      (when (file-exists-p test-file) (delete-file test-file))
      (when (file-directory-p (file-name-directory test-file))
        (delete-directory (file-name-directory test-file)))
      (when (file-directory-p git-root) (delete-directory git-root)))))

(ert-deftest ai-code-test-prompt-auto-trigger-hash-user-quit ()
  "Test that # auto-trigger handles user quit gracefully in prompt mode."
  (let ((git-root (expand-file-name "test-repo/" temporary-file-directory))
        (test-file (expand-file-name "src/test.el" (expand-file-name "test-repo/" temporary-file-directory))))
    (unwind-protect
        (progn
          ;; Setup: Create test file
          (make-directory (file-name-directory test-file) t)
          (with-temp-file test-file
            (insert "(defun some-func () nil)\n"))
          
          (require 'ai-code-input nil t)
          (cl-letf (((symbol-function 'magit-toplevel) (lambda (&optional dir) git-root))
                    ((symbol-function 'completing-read)
                     (lambda (prompt candidates &rest args)
                       (signal 'quit nil))))
            (with-temp-buffer
              (insert "@src/test.el#")
              
              (let ((original-content (buffer-string)))
                (ai-code--prompt-auto-trigger-filepath-completion)
                
                ;; Content should be unchanged (user quit)
                (should (string= original-content (buffer-string)))))))
      ;; Cleanup
      (when (file-exists-p test-file) (delete-file test-file))
      (when (file-directory-p (file-name-directory test-file))
        (delete-directory (file-name-directory test-file)))
      (when (file-directory-p git-root) (delete-directory git-root)))))

(ert-deftest ai-code-test-prompt-auto-trigger-hash-in-minibuffer ()
  "Test that # auto-trigger doesn't work in minibuffer in prompt mode."
  (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _args) t)))
    (with-temp-buffer
      (insert "@src/test.el#")
      
      (let ((original-content (buffer-string)))
        (ai-code--prompt-auto-trigger-filepath-completion)
        
        ;; Should be unchanged in minibuffer
        (should (string= original-content (buffer-string)))))))

(ert-deftest ai-code-test-prompt-filepath-capf-at-completion ()
  "Test that @ filepath completion works via capf in prompt mode."
  (ai-code-with-test-repo
   (with-temp-buffer
     (insert "@src/")
     (goto-char (point-max))
     
     ;; Get completion candidates
     (let ((result (ai-code--prompt-filepath-capf)))
       ;; Should return completion list
       (should result)
       (should (listp result))
       ;; First element should be start position
       (should (numberp (car result)))
       ;; Second element should be end position
       (should (numberp (cadr result)))
       ;; Third element should be candidate list
       (should (listp (caddr result)))))))

(ert-deftest ai-code-test-prompt-filepath-capf-no-at ()
  "Test that capf returns nil without @ prefix in prompt mode."
  (ai-code-with-test-repo
   (with-temp-buffer
     (insert "src/")
     (goto-char (point-max))
     
     ;; Get completion candidates
     (let ((result (ai-code--prompt-filepath-capf)))
       ;; Should return nil (no @ prefix)
       (should-not result)))))

(ert-deftest ai-code-test-prompt-filepath-capf-in-minibuffer ()
  "Test that capf returns nil in minibuffer in prompt mode."
  (ai-code-with-test-repo
   (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _args) t)))
     (with-temp-buffer
       (insert "@src/")
       (goto-char (point-max))
       
       ;; Get completion candidates
       (let ((result (ai-code--prompt-filepath-capf)))
         ;; Should return nil (in minibuffer)
         (should-not result))))))

(ert-deftest ai-code-test-insert-backend-label-drawer ()
  "Test that ai-code--insert-backend-label-drawer inserts a PROPERTIES drawer with AGENT."
  (cl-letf (((symbol-function 'ai-code-current-backend-label)
             (lambda () "codex")))
    (with-temp-buffer
      (ai-code--insert-backend-label-drawer)
      (let ((content (buffer-string)))
        (should (string-match-p (regexp-quote ":PROPERTIES:") content))
        (should (string-match-p (regexp-quote ":AGENT: codex") content))
        (should (string-match-p (regexp-quote ":END:") content))))))

(ert-deftest ai-code-test-insert-backend-label-drawer-unknown-on-error ()
  "Test that ai-code--insert-backend-label-drawer falls back to 'Unknown'."
  (cl-letf (((symbol-function 'ai-code-current-backend-label)
             (lambda () (error "No backend"))))
    (with-temp-buffer
      (ai-code--insert-backend-label-drawer)
      (let ((content (buffer-string)))
        (should (string-match-p (regexp-quote ":AGENT: unknown") content))))))

(ert-deftest ai-code-test-append-prompt-to-buffer-includes-drawer ()
  "Test that ai-code--append-prompt-to-buffer inserts PROPERTIES drawer with AGENT."
  (cl-letf (((symbol-function 'ai-code-current-backend-label)
             (lambda () "gemini"))
            ((symbol-function 'ai-code--generate-prompt-headline)
             (lambda (_prompt-text) (insert "** test headline\n"))))
    (with-temp-buffer
      (ai-code--append-prompt-to-buffer "Fix the bug")
      (let ((content (buffer-string)))
        (should (string-match-p (regexp-quote ":PROPERTIES:") content))
        (should (string-match-p (regexp-quote ":AGENT: gemini") content))
        (should (string-match-p (regexp-quote ":END:") content))))))

;;; Tests for visible session routing in ai-code--send-prompt

(ert-deftest ai-code-test-find-visible-session-buffers-returns-session ()
  "Find a live session buffer in visible windows."
  (let ((session-buf (get-buffer-create "*claude[test-project]*")))
    (unwind-protect
        (with-current-buffer session-buf
          (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
          (cl-letf (((symbol-function 'window-list)
                     (lambda (&rest _args)
                       '(win1 win2)))
                    ((symbol-function 'window-buffer)
                     (lambda (win)
                       (if (eq win 'win1) (get-buffer "*scratch*") session-buf)))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf)
                       (and (eq buf session-buf) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc))))
            (should (equal (ai-code--find-visible-session-buffers) (list session-buf)))))
      (kill-buffer session-buf))))

(ert-deftest ai-code-test-find-visible-session-buffers-ignores-stopped-session ()
  "Ignore a visible terminal session buffer whose process has stopped."
  (let ((session-buf (get-buffer-create "*claude[stopped-project]*")))
    (unwind-protect
        (with-current-buffer session-buf
          (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
          (cl-letf (((symbol-function 'window-list)
                     (lambda (&rest _args) '(win1)))
                    ((symbol-function 'window-buffer)
                     (lambda (_win) session-buf))
                    ((symbol-function 'get-buffer-process)
                     (lambda (_buf) 'dead-proc))
                    ((symbol-function 'process-live-p)
                     (lambda (_proc) nil)))
            (should-not (ai-code--find-visible-session-buffers))))
      (kill-buffer session-buf))))

(ert-deftest ai-code-test-find-visible-session-buffers-nil-when-no-sessions ()
  "Return nil when no session buffers are visible."
  (cl-letf (((symbol-function 'window-list)
             (lambda (&rest _args) '(win1)))
            ((symbol-function 'window-buffer)
             (lambda (_win) (get-buffer "*scratch*"))))
    (should-not (ai-code--find-visible-session-buffers))))

(ert-deftest ai-code-test-find-visible-session-buffers-ignores-non-terminal-sessions ()
  "Ignore visible session-like buffers that are not terminal managed."
  (let ((session-buf (get-buffer-create "*claude[test-project]*")))
    (unwind-protect
        (cl-letf (((symbol-function 'window-list)
                   (lambda (&rest _args) '(win1)))
                  ((symbol-function 'window-buffer)
                   (lambda (_win) session-buf)))
          (should-not (ai-code--find-visible-session-buffers)))
      (kill-buffer session-buf))))

(ert-deftest ai-code-test-find-project-session-buffers-finds-matching ()
  "Find session buffers matching the current project directory."
  (ai-code-with-test-repo
   (let ((session-buf (get-buffer-create "*claude[test-repo]*")))
     (unwind-protect
          (with-current-buffer session-buf
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (cl-letf (((symbol-function 'ai-code-backends-infra--session-buffer-matches-directory-p)
                      (lambda (_buf _dir) (eq _buf session-buf))))
              (should (memq session-buf (ai-code--find-project-session-buffers)))))
        (kill-buffer session-buf)))))

(ert-deftest ai-code-test-find-project-session-buffers-excludes-other-projects ()
  "Exclude session buffers for other projects."
  (ai-code-with-test-repo
   (let ((other-buf (get-buffer-create "*claude[other-project]*")))
     (unwind-protect
          (with-current-buffer other-buf
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (cl-letf (((symbol-function 'ai-code-backends-infra--session-buffer-matches-directory-p)
                      (lambda (_buf _dir) nil)))
              (should-not (memq other-buf (ai-code--find-project-session-buffers)))))
        (kill-buffer other-buf)))))

(ert-deftest ai-code-test-find-project-session-buffers-excludes-non-terminal-sessions ()
  "Exclude project sessions that are not terminal managed."
  (ai-code-with-test-repo
   (let ((session-buf (get-buffer-create "*claude[test-repo]*")))
     (unwind-protect
         (cl-letf (((symbol-function 'ai-code-backends-infra--session-buffer-matches-directory-p)
                    (lambda (_buf _dir) t)))
           (should-not (memq session-buf (ai-code--find-project-session-buffers))))
       (kill-buffer session-buf)))))

(ert-deftest ai-code-test-prompt-choose-target-session-nil-when-no-visible ()
  "Return nil when no visible session buffers."
  (cl-letf (((symbol-function 'ai-code--find-visible-session-buffers)
             (lambda () nil)))
    (should-not (ai-code--prompt-choose-target-session))))

(ert-deftest ai-code-test-prompt-choose-target-session-returns-visible-when-only-option ()
  "Return visible session directly for unassociated or matching same-project files."
  (let ((repo "/tmp/ai-code-target-same-proj/")
        (source (generate-new-buffer " *same-proj-source*"))
        (session-buf (get-buffer-create "*claude[test]*"))
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
        (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "app.el" repo)))
          (with-current-buffer session-buf
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "claude")
            (setq-local ai-code-backends-infra--session-directory repo))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) session-buf))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (eq buf session-buf) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _args)
                         (ert-fail "Should not prompt when unassociated or matching"))))
              ;; Unassociated file buffer -> direct to visible session (S1).
              (should (eq (ai-code--prompt-choose-target-session) session-buf))
              ;; Associated == visible -> direct to visible session (S2).
              (ai-code-backends-infra--remember-associated-session source session-buf)
              (should (eq (ai-code--prompt-choose-target-session) session-buf)))))
      (kill-buffer source)
      (kill-buffer session-buf))))

(ert-deftest ai-code-test-prompt-choose-target-session-returns-visible-when-no-project-session ()
  "Return visible session buffer when current project has no sessions."
  (let ((visible-buf (get-buffer-create "*gemini[other-project]*"))
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal)))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code--find-visible-session-buffers)
                   (lambda () (list visible-buf)))
                  ((symbol-function 'ai-code--find-project-session-buffers)
                   (lambda () nil)))
          (should (eq (ai-code--prompt-choose-target-session) visible-buf)))
      (kill-buffer visible-buf))))

(ert-deftest ai-code-test-prompt-choose-target-session-asks-when-sessions-differ ()
  "Prompt with Visible first/default then Associated when they differ."
  (let ((repo "/tmp/ai-code-target-conflict/")
        (source (generate-new-buffer " *conflict-source*"))
        (visible-buf (get-buffer-create "*codex[repo:feat]*"))
        (associated-buf (get-buffer-create "*claude[repo:main]*"))
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
        (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
        offered-choices
        offered-default)
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "conflict.el" repo)))
          (dolist (pair (list (cons visible-buf "codex") (cons associated-buf "claude")))
            (with-current-buffer (car pair)
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-prefix (cdr pair))
              (setq-local ai-code-backends-infra--session-directory repo)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) visible-buf))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf)
                         (and (memq buf (list visible-buf associated-buf)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc))))
              (ai-code-backends-infra--remember-associated-session source associated-buf)
              ;; Pick Associated.
              (let (offered-metadata)
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt collection _pred _req _init _hist def)
                             (setq offered-choices (all-completions "" collection)
                                   offered-metadata (completion-metadata "" collection nil)
                                   offered-default def)
                             (concat "Associated: " (buffer-name associated-buf)))))
                  (should (eq (ai-code--prompt-choose-target-session) associated-buf))
                  (should (equal offered-choices
                                 (list (concat "Visible: " (buffer-name visible-buf))
                                       (concat "Associated: " (buffer-name associated-buf)))))
                  (should (equal offered-default
                                 (concat "Visible: " (buffer-name visible-buf))))
                  (should (eq (completion-metadata-get offered-metadata 'display-sort-function)
                              #'identity))
                  (should (eq (completion-metadata-get offered-metadata 'cycle-sort-function)
                              #'identity))))
              ;; Pick Visible (default).
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt _collection _pred _req _init _hist def)
                           def)))
                (should (eq (ai-code--prompt-choose-target-session) visible-buf))))))
      (mapc #'kill-buffer (list source visible-buf associated-buf)))))

(ert-deftest ai-code-test-prompt-choose-target-session-unassociated-cross-project-asks ()
  "An unassociated file treats its project's session as the implicit association.
A foreign-project visible session must not silently receive the prompt while
the file's own project has a live session; without one, use the visible session."
  (let* ((repo-a "/tmp/ai-code-cross-proj-a/")
         (repo-b "/tmp/ai-code-cross-proj-b/")
         (source (generate-new-buffer " *cross-source*"))
         (hidden-a (get-buffer-create "*claude[cross-a]*"))
         (visible-b (get-buffer-create "*codex[cross-b]*"))
         (live (list hidden-a visible-b))
         (ai-code--prompt-project-only nil)
         (ai-code-backends-infra--last-accessed-buffer nil)
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         offered)
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo-a
                  buffer-file-name (expand-file-name "a.el" repo-a)))
          (with-current-buffer hidden-a
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (with-current-buffer visible-b
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-directory repo-b))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo-a))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) visible-b))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (memq buf live) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (_prompt collection &rest _args)
                         (setq offered (all-completions "" collection))
                         (format "Associated: %s" (buffer-name hidden-a)))))
              (should (eq (ai-code--prompt-choose-target-session) hidden-a))
              (should (equal offered
                             (list (format "Visible: %s" (buffer-name visible-b))
                                   (format "Associated: %s" (buffer-name hidden-a)))))
              ;; The file's project has no live session: send to visible directly.
              (setq live (list visible-b)
                    offered nil)
              (should (eq (ai-code--prompt-choose-target-session) visible-b))
              (should-not offered))))
      (with-current-buffer source (setq buffer-file-name nil))
      (mapc #'kill-buffer (list source hidden-a visible-b)))))

(ert-deftest ai-code-test-prompt-choose-target-session-multiple-visible-prompts-when-ambiguous ()
  "Prompt across visible sessions and distinct associated session when last-accessed is unset."
  (let ((repo "/tmp/ai-code-multi-ambig/")
        (source (generate-new-buffer " *multi-ambig-source*"))
        (vis-1 (get-buffer-create "*claude[ambig-1]*"))
        (vis-2 (get-buffer-create "*codex[ambig-2]*"))
        (assoc-buf (get-buffer-create "*gemini[ambig-3]*"))
        (ai-code-backends-infra--last-accessed-buffer nil)
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
        offered-choices
        offered-default)
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "ambig.el" repo)))
          (dolist (buf (list vis-1 vis-2 assoc-buf))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-directory repo)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1 win2)))
                      ((symbol-function 'window-buffer)
                       (lambda (win) (if (eq win 'win1) vis-1 vis-2)))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf)
                         (and (memq buf (list vis-1 vis-2 assoc-buf)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (_prompt collection _pred _req _init _hist def)
                         (setq offered-choices (all-completions "" collection)
                               offered-default def)
                         (concat "Visible: " (buffer-name vis-2)))))
              (ai-code-backends-infra--remember-associated-session source assoc-buf)
              (should (eq (ai-code--prompt-choose-target-session) vis-2))
              (should (equal offered-choices
                             (list (concat "Visible: " (buffer-name vis-1))
                                   (concat "Visible: " (buffer-name vis-2))
                                   (concat "Associated: " (buffer-name assoc-buf)))))
              (should (equal offered-default
                             (concat "Visible: " (buffer-name vis-1)))))))
      (mapc #'kill-buffer (list source vis-1 vis-2 assoc-buf)))))

(ert-deftest ai-code-test-prompt-choose-target-session-multiple-visible-uses-last-accessed ()
  "Use last-accessed visible session without prompting when multiple sessions are visible."
  (let ((repo "/tmp/ai-code-multi-last/")
        (source (generate-new-buffer " *multi-last-source*"))
        (vis-1 (get-buffer-create "*claude[last-1]*"))
        (vis-2 (get-buffer-create "*codex[last-2]*"))
        (ai-code-backends-infra--last-accessed-buffer nil)
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "last.el" repo)))
          (dolist (buf (list vis-1 vis-2))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-directory repo)))
          (setq ai-code-backends-infra--last-accessed-buffer vis-2)
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1 win2)))
                      ((symbol-function 'window-buffer)
                       (lambda (win) (if (eq win 'win1) vis-1 vis-2)))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (memq buf (list vis-1 vis-2)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _args)
                         (ert-fail "Should not prompt when last-accessed disambiguates"))))
              (should (eq (ai-code--prompt-choose-target-session) vis-2)))))
      (mapc #'kill-buffer (list source vis-1 vis-2)))))

(ert-deftest ai-code-test-prompt-choose-target-session-defers-to-backend-when-no-visible ()
  "With no visible session, use default dispatch even if the file has an association.
A hidden associated session must not override an explicit backend switch."
  (let ((repo "/tmp/ai-code-novis/")
        (source (generate-new-buffer " *novis-source*"))
        (old-backend (get-buffer-create "*claude[novis]*"))
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "novis.el" repo)))
          (with-current-buffer old-backend
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-directory repo))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) source))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (eq buf old-backend) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc))))
              (ai-code-backends-infra--remember-associated-session source old-backend)
              (should (eq (ai-code-backends-infra--associated-session-for-buffer source)
                          old-backend))
              (should-not (ai-code--prompt-choose-target-session)))))
      (with-current-buffer source (setq buffer-file-name nil))
      (mapc #'kill-buffer (list source old-backend)))))

(ert-deftest ai-code-test-prompt-choose-target-session-project-only-uses-default-dispatch ()
  "Project-only workflows always use default dispatch for the current backend.
This holds for a visible in-project session of another backend and when the
command is invoked from inside a live session buffer."
  (let ((repo "/tmp/ai-code-project-only/")
        (other-backend (get-buffer-create "*codex[project-only]*"))
        (ai-code--prompt-project-only t))
    (unwind-protect
        (progn
          (with-current-buffer other-backend
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-directory repo))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _project-only) repo))
                    ((symbol-function 'window-list)
                     (lambda (&rest _args) '(win1)))
                    ((symbol-function 'window-buffer)
                     (lambda (_win) other-backend))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (eq buf other-backend) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc)))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args)
                       (ert-fail "Project-only routing must not prompt"))))
            (with-temp-buffer
              (should-not (ai-code--prompt-choose-target-session)))
            (with-current-buffer other-backend
              (should-not (ai-code--prompt-choose-target-session)))
            ;; Ordinary prompts still follow the visible session.
            (let ((ai-code--prompt-project-only nil))
              (with-temp-buffer
                (should (eq (ai-code--prompt-choose-target-session) other-backend))))))
      (kill-buffer other-backend))))

(ert-deftest ai-code-test-prompt-choose-target-session-evicts-dead-associated ()
  "Evict a stopped associated session and target the live visible session directly."
  (let ((repo "/tmp/ai-code-evict-assoc/")
        (source (generate-new-buffer " *evict-assoc-source*"))
        (dead-assoc (get-buffer-create "*claude[dead-assoc]*"))
        (visible-buf (get-buffer-create "*codex[live-vis]*"))
        (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "stale.el" repo)))
          (dolist (buf (list dead-assoc visible-buf))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-directory repo)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) visible-buf))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf)
                         (if (eq buf visible-buf) 'live-proc 'dead-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _args)
                         (ert-fail "Should not prompt for a dead associated session"))))
              (ai-code-backends-infra--remember-associated-session source dead-assoc)
              (should (eq (ai-code--prompt-choose-target-session) visible-buf))
              (should (= 0 (hash-table-count ai-code-backends-infra--associated-file-session-map))))))
      (mapc #'kill-buffer (list source dead-assoc visible-buf)))))

(ert-deftest ai-code-test-send-prompt-updates-association-without-changing-repo-backend ()
  "Sending to a chosen visible session binds association without mutating repo backend."
  (let* ((repo-a "/tmp/ai-code-send-bind-a/")
         (repo-b "/tmp/ai-code-send-bind-b/")
         (source (generate-new-buffer " *send-bind-source*"))
         (nonfile (generate-new-buffer " *send-bind-nonfile*"))
         (claude (get-buffer-create "*claude[bind-a]*"))
         (codex (get-buffer-create "*codex[bind-b]*"))
         (ai-code-selected-backend 'claude-code)
         (ai-code--repo-backend-alist (list (cons repo-a 'claude-code)))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal))
         sent-targets)
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo-a
                  buffer-file-name (expand-file-name "bind.el" repo-a)))
          (with-current-buffer claude
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "claude")
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (with-current-buffer codex
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "codex")
            (setq-local ai-code-backends-infra--session-directory repo-b))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _project-only) repo-a))
                    ((symbol-function 'window-list)
                     (lambda (&rest _args) '(win1)))
                    ((symbol-function 'window-buffer)
                     (lambda (_win) codex))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf)
                       (and (memq buf (list claude codex)) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc)))
                    ((symbol-function 'ai-code-mcp-agent-refresh-source-context) #'ignore)
                    ((symbol-function 'ai-code-session-note-prompt) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args) (push (current-buffer) sent-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return) #'ignore)
                    ((symbol-function 'sit-for) #'ignore)
                    ((symbol-function 'get-buffer-window) (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window) #'ignore))
            ;; 1. Unassociated file: its project's claude session is the implicit
            ;; association, so the foreign visible codex is offered first and,
            ;; once chosen, becomes the file's association (S1/S7a).
            (with-current-buffer source
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p _c _pr _r _i _h def) def)))
                (should (eq t (ai-code--send-prompt "first\n"))))
              (should (eq (ai-code-backends-infra--associated-session-for-buffer source) codex)))
            ;; 2. Rebind back to claude, then conflict with visible codex: pick Associated (S3b).
            (ai-code-backends-infra--remember-associated-session source claude)
            (with-current-buffer source
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _args)
                           (concat "Associated: " (buffer-name claude)))))
                (should (eq t (ai-code--send-prompt "second\n")))
                (should (eq (ai-code-backends-infra--associated-session-for-buffer source) claude))))
            ;; 3. Conflict again: pick Visible codex -> updates association (S3a/S7b).
            (with-current-buffer source
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p _c _pr _r _i _h def) def)))
                (should (eq t (ai-code--send-prompt "third\n")))
                (should (eq (ai-code-backends-infra--associated-session-for-buffer source) codex))))
            ;; 4. Non-file buffer sends to visible without creating a file association (S5).
            (with-current-buffer nonfile
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p _c _pr _r _i _h def) def)))
                (should (eq t (ai-code--send-prompt "nonfile\n"))))
              (should-not (ai-code-backends-infra--associated-session-for-buffer nonfile)))
            (should (equal (nreverse sent-targets) (list codex claude codex codex)))
            ;; Repo backend affinity must remain untouched (Q5).
            (should (eq ai-code-selected-backend 'claude-code))
            (should (equal ai-code--repo-backend-alist (list (cons repo-a 'claude-code))))))
      (mapc #'kill-buffer (list source nonfile claude codex)))))

(ert-deftest ai-code-test-send-prompt-cancel-preserves-association ()
  "Cancelling the session picker with quit must not send or change association."
  (let* ((repo "/tmp/ai-code-cancel-assoc/")
         (source (generate-new-buffer " *cancel-source*"))
         (claude (get-buffer-create "*claude[cancel]*"))
         (codex (get-buffer-create "*codex[cancel]*"))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (sent nil))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "cancel.el" repo)))
          (dolist (buf (list claude codex))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-directory repo)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) codex))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (memq buf (list claude codex)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _args) (signal 'quit nil)))
                      ((symbol-function 'ai-code-backends-infra--submit-prompt)
                       (lambda (&rest _args) (setq sent t))))
              (ai-code-backends-infra--remember-associated-session source claude)
              (let ((cancelled nil))
                (condition-case nil
                    (progn
                      (ai-code--send-prompt "aborted\n")
                      (ert-fail "Expected quit when cancelling session picker"))
                  (quit (setq cancelled t)))
                (should cancelled))
              (should-not sent)
              (should (eq (ai-code-backends-infra--associated-session-for-buffer source) claude)))))
      (mapc #'kill-buffer (list source claude codex)))))

(ert-deftest ai-code-test-prompt-choose-target-session-current-live-session ()
  "Targeting from inside a live session buffer selects that buffer without prompting."
  (let ((vis-1 (get-buffer-create "*claude[self-target-1]*"))
        (vis-2 (get-buffer-create "*codex[self-target-2]*"))
        (ai-code-backends-infra--last-accessed-buffer nil))
    (unwind-protect
        (progn
          (dolist (buf (list vis-1 vis-2))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)))
          (with-current-buffer vis-2
            (cl-letf (((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1 win2)))
                      ((symbol-function 'window-buffer)
                       (lambda (win) (if (eq win 'win1) vis-1 vis-2)))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (memq buf (list vis-1 vis-2)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _args)
                         (ert-fail "Should not prompt when invoked inside a live session"))))
              (should (eq (ai-code--prompt-choose-target-session) vis-2)))))
      (mapc #'kill-buffer (list vis-1 vis-2)))))

(ert-deftest ai-code-test-send-prompt-to-session-buffer-keeps-association-by-default ()
  "Explicit direct sends without remember-association preserve existing file association."
  (let* ((repo "/tmp/ai-code-explicit-direct/")
         (source (generate-new-buffer " *explicit-source*"))
         (primary (get-buffer-create "*claude[explicit-primary]*"))
         (reviewer (get-buffer-create "*codex[explicit-reviewer]*"))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "review.org" repo)))
          (dolist (pair (list (cons primary "claude") (cons reviewer "codex")))
            (with-current-buffer (car pair)
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-prefix (cdr pair))
              (setq-local ai-code-backends-infra--session-directory repo)))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _project-only) repo))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (memq buf (list primary reviewer)) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc)))
                    ((symbol-function 'ai-code-mcp-agent-refresh-source-context) #'ignore)
                    ((symbol-function 'ai-code-session-note-prompt) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return) #'ignore)
                    ((symbol-function 'sit-for) #'ignore)
                    ((symbol-function 'get-buffer-window) (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window) #'ignore))
            (ai-code-backends-infra--remember-associated-session source primary)
            (with-current-buffer source
              (ai-code--send-prompt-to-session-buffer "verify this" reviewer)
              (should (eq (ai-code-backends-infra--associated-session-for-buffer source)
                          primary)))))
      (mapc #'kill-buffer (list source primary reviewer)))))

(ert-deftest ai-code-test-execute-command-uses-visible-and-associated-routing ()
  "Direct slash commands should use visible/associated routing and skip history."
  (let* ((repo "/tmp/ai-code-slash-route/")
         (source (generate-new-buffer " *slash-source*"))
         (claude (get-buffer-create "*claude[slash]*"))
         (codex (get-buffer-create "*codex[slash]*"))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal))
         (ai-code-prompt-preprocess-filepaths nil)
         (ai-code-use-compose-buffer nil)
         (history-written nil)
         (cli-send-called nil)
         sent-calls)
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo
                  buffer-file-name (expand-file-name "slash.el" repo)))
          (dolist (pair (list (cons claude "claude") (cons codex "codex")))
            (with-current-buffer (car pair)
              (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
              (setq-local ai-code-backends-infra--session-prefix (cdr pair))
              (setq-local ai-code-backends-infra--session-directory repo)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'ai-code--session-project-root)
                       (lambda (&optional _project-only) repo))
                      ((symbol-function 'window-list)
                       (lambda (&rest _args) '(win1)))
                      ((symbol-function 'window-buffer)
                       (lambda (_win) codex))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (memq buf (list claude codex)) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                       (lambda (&rest _args) (setq history-written t)))
                      ((symbol-function 'ai-code-cli-send-command)
                       (lambda (&rest _args) (setq cli-send-called t)))
                      ((symbol-function 'ai-code-mcp-agent-refresh-source-context) #'ignore)
                      ((symbol-function 'ai-code-session-note-prompt) #'ignore)
                      ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                       (lambda (str &optional _paste)
                         (push (cons (current-buffer) str) sent-calls)))
                      ((symbol-function 'ai-code-backends-infra--terminal-send-return) #'ignore)
                      ((symbol-function 'sit-for) #'ignore)
                      ((symbol-function 'get-buffer-window) (lambda (&rest _args) nil))
                      ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window) #'ignore))
              (ai-code-backends-infra--remember-associated-session source claude)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_p _c _pr _r _i _h def) def)))
                (ai-code--insert-prompt "/compact"))
              (should-not history-written)
              (should-not cli-send-called)
              (should (equal sent-calls (list (cons codex "/compact"))))
              (should (eq (ai-code-backends-infra--associated-session-for-buffer source) codex)))))
      (mapc #'kill-buffer (list source claude codex)))))

(ert-deftest ai-code-test-send-prompt-uses-visible-session-directly ()
  "Send prompt directly to visible session when target is resolved."
  (let ((session-buf (get-buffer-create "*claude[test]*"))
        (sent-string nil)
        (return-sent nil)
        (displayed-buffer nil)
        (cli-send-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code--prompt-choose-target-session)
                   (lambda () session-buf))
                  ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                   (lambda (str) (setq sent-string str)))
                  ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                   (lambda () (setq return-sent t)))
                  ((symbol-function 'get-buffer-window)
                   (lambda (_buf &rest _) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (buf) (setq displayed-buffer buf)))
                  ((symbol-function 'ai-code-cli-send-command)
                   (lambda (_cmd) (setq cli-send-called t)))
                  ((symbol-function 'ai-code-cli-switch-to-buffer)
                   (lambda () nil))
                  ((symbol-function 'sit-for)
                   (lambda (_secs) nil)))
          (should (eq t (ai-code--send-prompt "test prompt")))
          (should (string= sent-string "test prompt"))
          (should return-sent)
          (should (eq displayed-buffer session-buf))
          (should-not cli-send-called))
      (kill-buffer session-buf))))

(ert-deftest ai-code-test-send-prompt-falls-through-when-no-visible-session ()
  "Use default path when no visible session is chosen."
  (let ((cli-send-called nil)
        (switch-called nil))
    (cl-letf (((symbol-function 'ai-code--prompt-choose-target-session)
               (lambda () nil))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (cmd) (setq cli-send-called cmd)))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda () (setq switch-called t) nil)))
      (should (eq t (ai-code--send-prompt "test prompt")))
      (should (string= cli-send-called "test prompt"))
      (should switch-called))))

(ert-deftest ai-code-test-send-prompt-skips-switch-when-send-cancelled ()
  "Do not switch to a session after prompt sending is cancelled."
  (let ((switch-called nil))
    (cl-letf (((symbol-function 'ai-code--prompt-choose-target-session)
               (lambda () nil))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (_command) nil))
              ((symbol-function 'ai-code-cli-switch-to-buffer)
               (lambda () (setq switch-called t))))
      (should-not (ai-code--send-prompt "test prompt"))
      (should-not switch-called))))

(ert-deftest test-prompt-mode--suppress-summary-for-explicit-output-location ()
  "Do not offer a second summary location when a workflow supplies its own."
  (with-temp-buffer
    (org-mode)
    (insert "* Investigation\nNotes.\n")
    (goto-char (point-max))
    (let ((ai-code--suppress-org-summary-prompt t)
          (ai-code-prompt-preprocess-filepaths nil)
          sent)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _args) (ert-fail "Unexpected summary prompt")))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code--insert-prompt "Append to the new Task Resume subtree."))
      (should (equal sent "Append to the new Task Resume subtree.")))))

(ert-deftest test-prompt-mode--task-prompt-ignores-visible-unrelated-session ()
  "Task resumption must use project dispatch even if another session is visible."
  (let ((visible (generate-new-buffer " *unrelated-session*"))
        (ai-code--prompt-project-only t))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code--find-visible-session-buffers)
                   (lambda () (list visible)))
                  ((symbol-function 'ai-code--find-project-session-buffers)
                   (lambda () nil)))
          (should-not (ai-code--prompt-choose-target-session))
          ;; The default routing behavior stays available to other commands.
          (let ((ai-code--prompt-project-only nil))
            (should (eq (ai-code--prompt-choose-target-session) visible))))
      (kill-buffer visible))))

(ert-deftest test-prompt-mode--suffix-variables-are-special-without-ai-code ()
  "Prompt suffix variables must be dynamic even before `ai-code' loads."
  (should (special-variable-p 'ai-code-use-prompt-suffix))
  (should (special-variable-p 'ai-code-prompt-suffix))
  (let ((ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix "EXTRA"))
    (ai-code-with-prompt-policy ()
      (should-not (symbol-value 'ai-code-use-prompt-suffix))
      (should (equal (symbol-value 'ai-code-prompt-suffix) "EXTRA")))
    (should (eq (symbol-value 'ai-code-use-prompt-suffix) t))))

(provide 'test-ai-code-prompt-mode)
;;; test_ai-code-prompt-mode.el ends here
