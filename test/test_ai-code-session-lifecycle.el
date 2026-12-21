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

(ert-deftest ai-code-lifecycle-real-pipe-retains-diagnostics ()
  "Ignore live notifications, then detach a failed pipe exactly once."
  (let* ((buffer (generate-new-buffer "*codex[pipe]*"))
         (proc (make-pipe-process :name "ai-code-exit" :buffer buffer :noquery t))
         (table (make-hash-table :test 'equal))
         (key (ai-code-backends-infra--session-key "/tmp/" "default"))
         (count 0))
    (unwind-protect
        (progn
          (puthash key proc table)
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-process proc))
          (ai-code-session-register :buffer buffer :backend "codex" :repo-root "/tmp/")
          (ai-code-backends-infra--install-session-sentinel
           proc "/tmp/" (buffer-name buffer) table "default" "codex"
           (lambda () (cl-incf count)) buffer)
          (let ((callback (process-sentinel proc)))
            (funcall callback proc "open\n")
            (should (eq (gethash key table) proc))
            (should (zerop count))
            ;; A Ghostel pipe reports "finished" even for a failed child.
            (process-put proc 'ghostel--exit-status 1)
            (delete-process proc)
            (funcall callback proc "failed\n")
            (should (= count 1))
            (should-not (gethash key table))
            (should-not (ai-code-session-get buffer))
            (should (buffer-live-p buffer))))
      (when (process-live-p proc) (delete-process proc))
      (ai-code-session-unregister buffer)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest ai-code-lifecycle-late-exit-during-startup-sleep-preserves-reused-buffer ()
  "An old exit sentinel during startup sleep must not kill a reused buffer."
  (let* ((ai-code-session--sessions (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal))
         (buffer (generate-new-buffer "*eat[startup-race]*"))
         (name (buffer-name buffer))
         (proc1 (make-pipe-process :name "ai-code-old" :buffer buffer :noquery t))
         (table (make-hash-table :test 'equal))
         (key (ai-code-backends-infra--session-key "/tmp/" "default"))
         old-sentinel proc2)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   #'ignore)
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   #'ignore)
                  ((symbol-function 'ai-code-startup-diagnostics-report)
                   #'ignore))
          (puthash key proc1 table)
          (ai-code-backends-infra--finalize-started-session
           buffer proc1 "/tmp/" name table "default" "codex" nil nil nil nil)
          (setq old-sentinel (process-sentinel proc1))
          (set-process-sentinel proc1 nil)
          (delete-process proc1)
          (cl-letf (((symbol-function 'ai-code-backends-infra--create-terminal-session)
                     (lambda (&rest _)
                       (setq proc2 (make-pipe-process
                                    :name "ai-code-new" :buffer buffer :noquery t))
                       (cons buffer proc2)))
                    ((symbol-function 'sleep-for)
                     (lambda (&rest _)
                       (funcall old-sentinel proc1 "finished\n"))))
            (ai-code-backends-infra--create-new-session
             name "/tmp/" '("codex") nil key table "default" "codex"
             nil nil nil nil nil nil))
          (should (buffer-live-p buffer))
          (should (process-live-p proc2))
          (should (eq (gethash key table) proc2))
          (should (ai-code-session-get buffer)))
      (when (and proc1 (process-live-p proc1)) (delete-process proc1))
      (when (and proc2 (process-live-p proc2)) (delete-process proc2))
      (ai-code-session-unregister buffer)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'test_ai-code-session-lifecycle)
;;; test_ai-code-session-lifecycle.el ends here
