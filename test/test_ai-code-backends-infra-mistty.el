;;; test_ai-code-backends-infra-mistty.el --- MisTTY adapter tests -*- lexical-binding: t; -*-

;; Author: AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Test the optional MisTTY adapter without requiring its native module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-backends-infra)

(defvar mistty-proc)
(defvar mistty--queue)
(defvar mistty--changesets)
(defvar mistty--inhibit)
(defvar mistty--inhibit-refresh)
(defvar mistty-bracketed-paste)

(ert-deftest test-ai-code-mistty--send-and-paste ()
  (with-temp-buffer
    (let ((mistty-proc 'proc)
          (mistty--queue 'queue)
          (mistty--changesets nil)
          (mistty--inhibit nil)
          (mistty--inhibit-refresh nil)
          (mistty-bracketed-paste t)
          sent)
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'mistty--queue-empty-p) (lambda (_) t))
                ((symbol-function 'mistty--queue-more-interacts) (lambda (_) nil))
                ((symbol-function 'process-send-string)
                 (lambda (proc str)
                   (should (eq proc 'proc))
                   (push str sent))))
        (ai-code-backends-infra-mistty-send-string "hello")
        (ai-code-backends-infra-mistty-send-string "a\nb" t)
        (should (equal (nreverse sent)
                       '("hello" "\e[200~a\nb\e[201~")))))))

(ert-deftest test-ai-code-mistty--reject-pending-edit ()
  (with-temp-buffer
    (let ((mistty-proc 'proc)
          (mistty--queue 'queue)
          (mistty--changesets '(pending))
          (mistty--inhibit nil)
          (mistty--inhibit-refresh nil))
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'mistty--queue-empty-p) (lambda (_) t))
                ((symbol-function 'mistty--queue-more-interacts) (lambda (_) nil))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (ert-fail "Unexpected write"))))
        (should-error (ai-code-backends-infra-mistty-send-string "hello")
                      :type 'user-error)))))

(ert-deftest test-ai-code-mistty--reject-busy-queue ()
  (with-temp-buffer
    (let ((mistty-proc 'proc)
          (mistty--queue 'queue)
          (mistty--changesets nil)
          (mistty--inhibit nil)
          (mistty--inhibit-refresh nil))
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'mistty--queue-empty-p) (lambda (_) nil))
                ((symbol-function 'mistty-translate-key) (lambda (&rest _) "\r"))
                ((symbol-function 'process-send-string)
                 (lambda (&rest _) (ert-fail "Unexpected write"))))
        (should-error (ai-code-backends-infra-mistty-send-return)
                      :type 'user-error)))))

(ert-deftest test-ai-code-mistty--reject-unsafe-paste ()
  (with-temp-buffer
    (let ((mistty-bracketed-paste nil))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (&rest _) (ert-fail "Unexpected write"))))
        (should-error (ai-code-backends-infra-mistty-send-string "a\nb" t)
                      :type 'user-error)))))

(ert-deftest test-ai-code-mistty--translated-keys ()
  (let (keys writes)
    (cl-letf (((symbol-function 'mistty-translate-key)
               (lambda (key &rest _) (push key keys) "translated"))
              ((symbol-function 'ai-code-backends-infra-mistty--write)
               (lambda (str) (push str writes))))
      (ai-code-backends-infra-mistty-send-return)
      (ai-code-backends-infra-mistty-send-escape)
      (ai-code-backends-infra-mistty-send-backspace)
      (should (equal (nreverse keys)
                     (mapcar #'kbd '("RET" "ESC" "DEL"))))
      (should (equal writes '("translated" "translated" "translated"))))))

(ert-deftest test-ai-code-mistty--raw-output-keeps-alternate-screen ()
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (output "\e[?1049hhello")
          events)
      (cl-letf (((symbol-function 'ai-code-editor-viewport-filter-output)
                 (lambda (_proc text) text))
                ((symbol-function 'ai-code-backends-infra--note-program-status-output)
                 (lambda (_proc text) (push (list 'status text) events)))
                ((symbol-function 'ai-code-backends-infra--output-meaningful-p)
                 (lambda (_) t))
                ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                 (lambda () (push 'meaningful events)))
                ((symbol-function 'ai-code-session-link--linkify-recent-output)
                 (lambda (_) nil)))
        (ai-code-backends-infra-mistty--filter
         buffer (lambda (_proc text) (push (list 'render text) events))
         'proc output)
        (should (equal (nreverse events)
                       (list (list 'status output)
                             (list 'render output)
                             'meaningful)))))))

(ert-deftest test-ai-code-mistty--dispatch-is-buffer-local ()
  (with-temp-buffer
    (let ((ai-code-backends-infra-terminal-backend 'vterm)
          (ai-code-backends-infra--session-terminal-backend 'mistty))
      (cl-letf (((symbol-function 'ai-code-backends-infra-mistty-send-string)
                 (lambda (str &optional paste) (list str paste))))
        (should (equal (ai-code-backends-infra--terminal-send-string "hi" t)
                       '("hi" t)))))))

(ert-deftest test-ai-code-mistty--sentinel-preserves-upstream-cleanup ()
  (let (installed events (status 'stop))
    (cl-letf (((symbol-function 'process-get)
               (lambda (_proc property)
                 (when (eq property 'ai-code-backends-infra--mistty-sentinel)
                   (lambda (&rest _) (push 'mistty events)))))
              ((symbol-function 'set-process-sentinel)
               (lambda (_proc fn) (setq installed fn)))
              ((symbol-function 'process-status) (lambda (_) status))
              ((symbol-function 'ai-code-backends-infra--cleanup-session)
               (lambda (&rest _) (push 'ai-code events)))
              ((symbol-function 'ai-code-backends-infra-ghostel-child-exit-event)
               (lambda (_proc event) event)))
      (ai-code-backends-infra--install-session-sentinel
       'proc "/tmp/" "*test*" (make-hash-table) "default" "codex"
       (lambda () (push 'cleanup events)))
      (funcall installed 'proc "stopped\n")
      (should-not events)
      (setq status 'exit)
      (funcall installed 'proc "finished\n")
      (should (equal (nreverse events) '(mistty ai-code cleanup))))))

(provide 'test-ai-code-backends-infra-mistty)
;;; test_ai-code-backends-infra-mistty.el ends here
