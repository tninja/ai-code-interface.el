;;; test_ai-code-rovo-cli.el --- Test the Rovo CLI backend -*- lexical-binding: t; -*-

;; Author: Shubham Raizada
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Exercise Rovo command construction without a terminal or an account.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ai-code-backends)
(require 'ai-code-backends-infra)
(require 'ai-code-behaviors)
(require 'ai-code-rovo-cli)

(ert-deftest ai-code-rovo-cli-registration ()
  "The Rovo backend should load all four session commands."
  (let ((spec (ai-code--backend-spec 'rovo))
        (ai-code-selected-backend 'rovo))
    (should spec)
    (should (eq (plist-get (cdr spec) :require) 'ai-code-rovo-cli))
    (ai-code--ensure-backend-loaded spec)
    (should (equal (plist-get (cdr spec) :cli) "rovo"))
    (should (equal (plist-get (cdr spec) :config) "~/.rovo/config.yml"))
    (should (equal (ai-code--get-session-prefix) "rovo"))
    (dolist (key '(:start :resume :switch :send))
      (should (commandp (plist-get (cdr spec) key))))))

(ert-deftest ai-code-rovo-cli-launch-and-restore ()
  "Restore only on request and keep custom arguments intact."
  (let ((ai-code-rovo-cli-program "/some path/rovo")
        (ai-code-rovo-cli-program-switches '("--config-file" "/custom path/config.yml"))
        (id "01234567-89ab-cdef-0123-456789abcdef"))
    (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda () default-directory))
              ((symbol-function 'ai-code-backends-infra--toggle-or-create-session)
               (lambda (_dir _buffer table argv &rest options)
                 (should (eq table ai-code-rovo-cli--processes))
                 (should (equal (nth 3 options) "rovo"))
                 argv)))
      (with-temp-buffer
        (let ((transient-mark-mode t)
              (base '("/some path/rovo" "run" "--config-file" "/custom path/config.yml")))
          (should (equal (ai-code-rovo-cli-resume) (append base '("--restore"))))
          (insert id)
          (set-mark (point-min))
          (should (equal (ai-code-rovo-cli-resume) (append base (list "--restore" id))))
          (should (equal (ai-code-rovo-cli) base))
          (insert " not a UUID")
          (should (equal (ai-code-rovo-cli-resume) (append base '("--restore")))))))))

(ert-deftest ai-code-rovo-cli-prefix-arguments ()
  "A prefix should allow editing the restore command without a selection."
  (let ((ai-code-rovo-cli-program-switches '("--model" "auto")))
    (cl-letf (((symbol-function 'ai-code-backends-infra--selected-session-id)
               (lambda () (ert-fail "Unexpected region lookup")))
              ((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (options arg)
                 (should (equal arg '(4)))
                 (plist-get options :switches))))
      (should (equal (ai-code-rovo-cli-resume '(4))
                     '("run" "--model" "auto" "--restore"))))))

(ert-deftest ai-code-rovo-cli-switch-and-send ()
  "Route session selection and multiline prompts to Rovo."
  (cl-letf (((symbol-function 'ai-code-backends-infra--cli-switch-to-buffer) #'list)
            ((symbol-function 'ai-code-backends-infra--cli-send-command) #'list))
    (should (equal (ai-code-rovo-cli-switch-to-buffer '(4)) '("Rovo" "rovo" (4))))
    (should (equal (ai-code-rovo-cli-send-command "first\nsecond")
                   '("Rovo" "rovo" "first\nsecond")))
    (should (member "rovo" (default-value 'ai-code-backends-infra-use-paste-backends)))))

(ert-deftest ai-code-rovo-cli-install-and-upgrade ()
  "Offer setup instructions until the CLI is available for upgrade."
  (let ((ai-code-selected-backend 'rovo)
        (ai-code-backend-install-upgrade-commands nil)
        installed url command)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _) (and (equal name "rovo") installed)))
              ((symbol-function 'browse-url) (lambda (link &rest _) (setq url link)))
              ((symbol-function 'compile) (lambda (cmd &rest _) (setq command cmd))))
      (ai-code-upgrade-backend)
      (should (string-prefix-p "https://community.atlassian.com/" url))
      (should-not command)
      (setq installed "/bin/rovo")
      (ai-code-upgrade-backend)
      (should (equal command (concat (shell-quote-argument installed) " upgrade"))))))

(ert-deftest ai-code-rovo-cli-upgrade-custom-program ()
  "Upgrade the session executable even when it is outside PATH."
  (let ((ai-code-selected-backend 'rovo)
        (ai-code-rovo-cli-program "/custom path/Rovo & tools/rovo")
        (ai-code-rovo-cli-program-switches '("--model" "auto"))
        (ai-code-backend-install-upgrade-commands nil)
        command)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _)
                 (and (equal name ai-code-rovo-cli-program) name)))
              ((symbol-function 'browse-url)
               (lambda (&rest _) (ert-fail "Unexpected install guide")))
              ((symbol-function 'compile)
               (lambda (cmd &rest _) (setq command cmd))))
      (ai-code-upgrade-backend)
      (should (equal command
                     (concat (shell-quote-argument ai-code-rovo-cli-program)
                             " upgrade")))
      (let ((ai-code-backend-install-upgrade-commands
             '((rovo :upgrade "custom upgrade"))))
        (ai-code-upgrade-backend)
        (should (equal command "custom upgrade"))))))

(ert-deftest ai-code-rovo-cli-upgrade-missing-custom-program ()
  "A different Rovo on PATH must not replace a missing configured one."
  (let ((ai-code-selected-backend 'rovo)
        (ai-code-rovo-cli-program "/missing/rovo")
        (ai-code-backend-install-upgrade-commands nil)
        url)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _) (and (equal name "rovo") "/bin/rovo")))
              ((symbol-function 'browse-url) (lambda (link &rest _) (setq url link)))
              ((symbol-function 'compile)
               (lambda (&rest _) (ert-fail "Unexpected upgrade"))))
      (ai-code-upgrade-backend)
      (should (string-prefix-p "https://community.atlassian.com/" url))
      (should-error (ai-code-rovo-cli-upgrade) :type 'user-error))))

(provide 'test_ai-code-rovo-cli)

;;; test_ai-code-rovo-cli.el ends here
