;;; test_ai-code-dual-panel.el --- Dual side-window tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Regression tests for independent, explicit dual session display.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-backends-infra)
(require 'ai-code-prompt-mode)

(ert-deftest ai-code-test-dual-panel-native-slots ()
  "Open the second buffer without replacing the first on either axis."
  (dolist (side '(right bottom))
    (let ((first (generate-new-buffer "*test[dual-first]*"))
          (second (generate-new-buffer "*test[dual-second]*"))
          (ai-code-backends-infra-window-side side)
          (ai-code-backends-infra-use-side-window t)
          (ai-code-backends-infra-window-width 24)
          (ai-code-backends-infra-window-height 8)
          (window-sides-slots '(nil nil nil nil))
          (ai-code-backends-infra-focus-on-open nil)
          (ai-code-backends-infra--last-accessed-buffer nil))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--live-terminal-session-p)
                       (lambda (buffer) (memq buffer (list first second))))
                      ((symbol-function
                        'ai-code-backends-infra--sync-terminal-dimensions)
                       #'ignore)
                      ((symbol-function
                        'ai-code-backends-infra--restore-side-window-sizes)
                       #'ignore)
                      ((symbol-function
                        'ai-code-backends-infra--configure-side-window-size)
                       (lambda (window)
                         (set-window-parameter
                          window 'ai-code-backends-infra-side-window t))))
              (let* ((editor (selected-window))
                     (panel (ai-code-backends-infra--show-buffer-in-side-window first))
                     (other (ai-code-backends-infra--display-session-alongside second)))
                (should (eq (window-buffer panel) first))
                (should (eq (window-buffer other) second))
                (should (eq (window-parameter other 'window-side) side))
                (should (= (window-parameter other 'window-slot) 1))
                (should (eq (selected-window) editor))
                (should (eq (ai-code-backends-infra--display-session-alongside second)
                            other))
                (should (eq (window-buffer panel) first)))))
        (kill-buffer first)
        (kill-buffer second)))))

(ert-deftest ai-code-test-dual-panel-refuses-occupied-slot ()
  "Do not overwrite an unrelated side window to make room."
  (let ((first (generate-new-buffer "*test[dual-first]*"))
        (second (generate-new-buffer "*test[dual-second]*"))
        (unrelated (generate-new-buffer " *unrelated-panel*"))
        (ai-code-backends-infra-window-side 'right)
        (ai-code-backends-infra-use-side-window t)
        (window-sides-slots '(nil nil nil nil)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((panel (display-buffer-in-side-window
                        first '((side . right) (slot . 0))))
                (foreign (display-buffer-in-side-window
                          unrelated '((side . right) (slot . 1)))))
            (set-window-parameter panel 'ai-code-backends-infra-side-window t)
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--live-terminal-session-p)
                       (lambda (_buffer) t)))
              (should-error
               (ai-code-backends-infra--display-session-alongside second)
               :type 'user-error))
            (should (eq (window-buffer panel) first))
            (should (eq (window-buffer foreign) unrelated))))
      (mapc #'kill-buffer (list first second unrelated)))))

(ert-deftest ai-code-test-dual-panel-prompt-target-is-explicit ()
  "Choose one recipient when two sessions are visible."
  (let ((first (generate-new-buffer "*test[dual-first]*"))
        (second (generate-new-buffer "*test[dual-second]*")))
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'ai-code--prompt-multiple-visible-sessions)
                     (lambda () (list first second)))
                    ((symbol-function 'ai-code--find-project-session-buffers)
                     (lambda () (list first second)))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args) (buffer-name second))))
            (should (eq (ai-code--prompt-choose-target-session) second))))
      (kill-buffer first)
      (kill-buffer second))))

(provide 'test_ai-code-dual-panel)
;;; test_ai-code-dual-panel.el ends here
