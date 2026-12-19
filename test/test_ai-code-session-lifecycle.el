;;; test_ai-code-session-lifecycle.el --- Session ownership tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Exercise late process events and reused buffers.

;;; Code:

(require 'ert)
(require 'ai-code-backends-infra)

(ert-deftest ai-code-lifecycle-late-exit-cannot-close-replacement ()
  "Protect both a reused buffer and a new buffer with the same name."
  (dolist (reuse '(nil t))
    (let* ((ai-code-session--sessions (make-hash-table :test 'equal))
           (table (make-hash-table :test 'equal))
           (key (ai-code-backends-infra--session-key "/tmp/" "default"))
           (buffer (generate-new-buffer "*codex[late]*"))
           (name (buffer-name buffer))
           (count 0)
           sentinel)
      (unwind-protect
          (cl-letf (((symbol-function 'set-process-sentinel)
                     (lambda (_ fn) (setq sentinel fn))))
            (puthash key 'old table)
            (ai-code-backends-infra--install-session-sentinel
             'old "/tmp/" name table "default" "codex" (lambda () (cl-incf count)) buffer)
            (unless reuse
              (kill-buffer buffer)
              (setq buffer (get-buffer-create name)))
            (puthash key 'new table)
            (with-current-buffer buffer
              (setq-local ai-code-backends-infra--session-process 'new))
            (ai-code-session-register :buffer buffer :backend "codex" :repo-root "/tmp/")
            (funcall sentinel 'old "finished\n")
            (funcall sentinel 'old "finished\n")
            (should (eq (gethash key table) 'new))
            (should (buffer-live-p buffer))
            (should (ai-code-session-get buffer))
            (should (= count 1)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest ai-code-lifecycle-failed-start-preserves-new-owner ()
  "Report the failed process even when a new process owns the key."
  (let ((table (make-hash-table)) reported)
    (puthash 'key 'new table)
    (cl-letf (((symbol-function 'ai-code-startup-diagnostics-report)
               (lambda (_buffer process &rest _) (setq reported process))))
      (ai-code-backends-infra--handle-session-start-failure
       nil 'key table "codex" nil "/tmp/" 'old)
      (should (eq reported 'old))
      (should (eq (gethash 'key table) 'new)))))

(provide 'test_ai-code-session-lifecycle)
;;; test_ai-code-session-lifecycle.el ends here
