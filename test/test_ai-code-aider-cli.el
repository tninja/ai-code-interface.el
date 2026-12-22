;;; test_ai-code-aider-cli.el --- Tests for ai-code-aider-cli.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for the ai-code-aider-cli module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-aider-cli)

(defvar eat-terminal)

(ert-deftest ai-code-test-aider-cli-start-uses-generic-helper ()
  "Aider startup should delegate session setup to the shared helper."
  (let (captured-options
        captured-arg)
    (cl-letf (((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (options arg)
                 (setq captured-options options
                       captured-arg arg)))
              ((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda () "/tmp/test"))
              ((symbol-function 'ai-code-backends-infra--resolve-start-command)
               (lambda (&rest _args) '(:command "aider --debug")))
              ((symbol-function 'ai-code-backends-infra--toggle-or-create-session)
               (lambda (&rest _args) nil)))
      (let ((ai-code-aider-cli-program "aider-test")
            (ai-code-aider-cli-program-switches '("--debug"))
            (ai-code-aider-cli-multiline-input-sequence "\e\r"))
        (ai-code-aider-cli 'prefix-arg)))
    (should (eq captured-arg 'prefix-arg))
    (should (equal (plist-get captured-options :program) "aider-test"))
    (should (equal (plist-get captured-options :switches) '("--debug")))
    (should (equal (plist-get captured-options :label) "Aider"))
    (should (eq (plist-get captured-options :process-table)
                ai-code-aider-cli--processes))
    (should (equal (plist-get captured-options :session-prefix) "aider"))
    (should (eq (plist-get captured-options :escape-function)
                #'ai-code-aider-cli-send-escape))
    (should (equal (plist-get captured-options :multiline-input-sequence)
                   "\e\r"))))

(ert-deftest ai-code-test-aider-cli-multiline-paste-default ()
  "The default shared submission policy should paste Aider prompts."
  (should (member "aider"
                  (default-value 'ai-code-backends-infra-use-paste-backends))))

(ert-deftest ai-code-test-aider-cli-eat-multiline-prompt-uses-bracketed-paste ()
  "Multiline prompts sent to an Eat Aider session should use bracketed paste."
  (let ((buffer (generate-new-buffer "*aider[test]*"))
        (prompt "Please explain the following file:\nFile: foo.el\n")
        sent-yanks
        sent-strings)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'eat)
            (setq-local ai-code-backends-infra--session-prefix "aider")
            (setq-local eat-terminal 'fake-eat-terminal))
          (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&rest _args) "/tmp/test"))
                    ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                     (lambda (&rest _args) buffer))
                    ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                     #'ignore)
                    ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                     #'ignore)
                    ((symbol-function 'ai-code-session-note-prompt) #'ignore)
                    ((symbol-function 'sit-for) #'ignore)
                    ((symbol-function 'eat--t-term-bracketed-yank)
                     (lambda (term) (eq term 'fake-eat-terminal)))
                    ((symbol-function 'eat-term-send-string-as-yank)
                     (lambda (term args) (push (list term args) sent-yanks)))
                    ((symbol-function 'eat-term-send-string)
                     (lambda (term text) (push (list term text) sent-strings))))
            (ai-code-aider-cli-send-command prompt))
          (should (equal sent-yanks
                         (list (list 'fake-eat-terminal (list prompt)))))
          (should (equal sent-strings
                         '((fake-eat-terminal "\r")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(provide 'test_ai-code-aider-cli)

;;; test_ai-code-aider-cli.el ends here
