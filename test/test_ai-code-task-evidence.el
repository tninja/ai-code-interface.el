;;; test_ai-code-task-evidence.el --- Automatic provenance summary tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Original sources should accumulate within an existing Org result summary
;; without asking the user to maintain a separate evidence database.

;;; Code:

(require 'ert)
(require 'org)
(require 'cl-lib)
(require 'ai-code-prompt-mode)

(defun ai-code-test-summary-evidence--send (accept &optional summary-format)
  "Return dispatched prompt with Org result-summary choice ACCEPT.
Use SUMMARY-FORMAT when supplied, or accept the default format."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/task-evidence.org")
    (insert "* TODO Fix config merge\n"
            "Human reference: https://example.org/issue/123\n")
    (org-mode)
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (let ((ai-code--prompt-already-edited t)
          (ai-code-use-compose-buffer nil)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code--suppress-org-summary-prompt nil)
          (ai-code--org-summary-anchor nil)
          sent)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (question)
                   (should (equal question "Append result summary to current section? "))
                   accept))
                ((symbol-function 'completing-read)
                 (lambda (question choices _predicate require-match
                                   _initial _history default)
                   (should accept)
                   (should (equal question "Org summary format: "))
                   (should (equal choices '("Evidence-based" "No template")))
                   (should require-match)
                   (should (equal default "Evidence-based"))
                   (or summary-format default)))
                ((symbol-function 'read-string)
                 (lambda (_prompt _initial _history default) default))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (text &optional _transport) (setq sent text))))
        (ai-code--insert-prompt "Implement the requirement and check it."))
      (should-not (buffer-modified-p))
      sent)))

(defun ai-code-test-summary-evidence--guidance ()
  "Read the bundled Org result-summary guidance used by the prompt."
  (with-temp-buffer
    (insert-file-contents (ai-code--org-summary-guidance-path))
    (buffer-string)))

(ert-deftest ai-code-test-summary-evidence-original-sources-are-automatic ()
  "Adding a result summary references guidance on original human sources."
  (let ((prompt (ai-code-test-summary-evidence--send t))
        (guidance (ai-code-test-summary-evidence--guidance)))
    (should (string-search "append a result summary as one new direct child heading" prompt))
    (should (string-search "Preserve the substance of your final CLI answer" prompt))
    (should (string-match-p "org-result-summary\\.v1\\.md" prompt))
    (should-not (string-match-p "original human" prompt))
    (should (string-match-p "original human" guidance))
    (should (string-match-p "Slack" guidance))
    (should (string-match-p "Radar" guidance))
    (should (string-match-p "Splunk" guidance))
    (should (string-match-p "AI-generated" guidance))
    (should (string-match-p "raw" guidance))
    (should (string-match-p "unavailable" guidance))
    (should (string-match-p "same result-summary" guidance))
    (should (string-match-p "do not invent" guidance))))

(ert-deftest ai-code-test-summary-evidence-no-template ()
  "Untemplated writebacks retain the result details without loading the template."
  (cl-letf (((symbol-function 'ai-code--org-summary-guidance-path)
             (lambda () (ert-fail "No template should be needed"))))
    (let ((prompt (ai-code-test-summary-evidence--send t "No template")))
      (should (string-search "at the end of the current section in file /tmp/task-evidence.org" prompt))
      (should (string-search "Preserve existing notes and task states" prompt))
      (should (string-search "never start non-heading lines with `* `" prompt))
      (should (string-search "Preserve the substance of your final CLI answer" prompt))
      (should (string-search "choose the structure that fits the result" prompt))
      (should-not (string-search "org-result-summary.v1.md" prompt)))))

(ert-deftest ai-code-test-summary-evidence-declined-no-writeback ()
  "A declined summary never adds evidence capture instructions."
  (should (equal (ai-code-test-summary-evidence--send nil)
                 "Implement the requirement and check it.")))

(ert-deftest ai-code-test-summary-evidence-disabled-for-other-buffers ()
  "Evidence writeback should not silently affect non-Org buffers."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((ai-code--prompt-already-edited t)
          (ai-code-prompt-preprocess-filepaths nil)
          sent)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (ert-fail "No Org summary question")))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (text &optional _transport) (setq sent text))))
        (ai-code--insert-prompt "Explain this code."))
      (should (equal sent "Explain this code.")))))

(provide 'test_ai-code-task-evidence)
;;; test_ai-code-task-evidence.el ends here
