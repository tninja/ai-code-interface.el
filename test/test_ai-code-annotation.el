;;; test_ai-code-annotation.el --- Annotation action unit tests -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Optional dependency and menu tests, without requiring annotate.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-annotation)
(require 'ai-code-input)

(ert-deftest ai-code-annotation-compose-blank-cancels-before-history-or-send ()
  "A blank reviewed annotation prompt has no history or send side effects."
  (let ((history-lookups 0)
        (ai-code-prompt-suffix-functions
         (list (lambda (_) (ert-fail "Blank annotation prompt ran suffixes")))))
    (with-temp-buffer
      (org-mode)
      (insert "* Review\n")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) ""))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                 (lambda () (cl-incf history-lookups) nil))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (&rest _) (ert-fail "Blank annotation prompt was sent"))))
        (should-not (ai-code--annotation-send nil "Annotation report")))
      (should (= history-lookups 0)))))

(ert-deftest ai-code-annotation-compose-uses-shared-gateway-without-context-rewrites ()
  "Annotation review uses the gateway but keeps its original source context."
  (let ((ai-code-prompt-preprocess-filepaths t)
        (ai-code-prompt-suffix-functions
         (list (lambda (_) (ert-fail "Annotation review ran suffixes"))))
        gateway-arguments source-buffer sent)
    (with-temp-buffer
      (org-mode)
      (insert "* Review\n")
      (goto-char (point-min))
      (let ((original (symbol-function 'ai-code--confirm-and-send)))
        (cl-letf (((symbol-function 'ai-code-compose-read)
                   (lambda (_label _prompt) "Reviewed annotation request"))
                  ((symbol-function 'ai-code--preprocess-prompt-text)
                   (lambda (&rest _) (ert-fail "Annotation paths were rewritten")))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (ert-fail "Annotation review asked for Org summary")))
                  ((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
                  ((symbol-function 'ai-code--send-prompt)
                   (lambda (text) (setq source-buffer (current-buffer)
                                        sent text)
                     t))
                  ((symbol-function 'ai-code--confirm-and-send)
                   (lambda (&rest args)
                     (setq gateway-arguments args)
                     (apply original args))))
          (should (ai-code--annotation-send nil "Annotation report"))))
      (should gateway-arguments)
      (should (eq source-buffer (current-buffer)))
      (should (equal sent "Reviewed annotation request\n"))
      (should (plist-get (nthcdr 2 gateway-arguments) :force-compose))
      (should-not (plist-get (nthcdr 2 gateway-arguments) :preprocess))
      (should-not (plist-get (nthcdr 2 gateway-arguments) :org-summary))
      (should (plist-get (nthcdr 2 gateway-arguments) :policy)))))

(ert-deftest ai-code-annotation-missing-package-explains-installation ()
  "Missing annotate.el must stop before any AI handoff."
  (let ((original (symbol-function 'require)) sent)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (if (eq feature 'annotate) nil (apply original feature args))))
              ((symbol-function 'ai-code--write-prompt-to-file-and-send)
               (lambda (&rest _) (setq sent t))))
      (should (string-match-p "Install annotate.el"
                              (error-message-string
                               (should-error (ai-code-address-code-annotation)
                                             :type 'user-error))))
      (should-not sent))))

(ert-deftest ai-code-annotation-context-menu-exposes-action ()
  "The shared context action group exposes the new entry."
  (with-temp-buffer
    (insert-file-contents "ai-code.el")
    (goto-char (point-min))
    (re-search-forward "^(transient-define-group ai-code--menu-actions-with-context")
    (goto-char (match-beginning 0))
    (should (member '("m" "Address code annotation" ai-code-address-code-annotation)
                    (read (current-buffer))))))

(provide 'test_ai-code-annotation)
;;; test_ai-code-annotation.el ends here
