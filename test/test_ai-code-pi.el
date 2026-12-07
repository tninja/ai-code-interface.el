;;; test_ai-code-pi.el --- Tests for ai-code-pi.el -*- lexical-binding: t; -*-

;; Author: realazy
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for the Pi coding agent backend.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-pi)

(ert-deftest ai-code-test-pi-start-uses-generic-helper ()
  "Pi startup should delegate session setup to the shared helper."
  (let (captured-options
        captured-arg)
    (cl-letf (((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (options arg)
                 (setq captured-options options
                       captured-arg arg))))
      (let ((ai-code-pi-program "pi-test")
            (ai-code-pi-program-switches '("--offline"))
            (ai-code-pi-tui-mode 'regular)
            (ai-code-pi-multiline-input-sequence "\e[13;2u"))
        (ai-code-pi-start 'prefix-arg)))
    (should (eq captured-arg 'prefix-arg))
    (should (equal (plist-get captured-options :program) "pi-test"))
    (should (equal (plist-get captured-options :switches)
                   '("--offline" "--tui-mode" "regular")))
    (should (equal (plist-get captured-options :label) "Pi"))
    (should (eq (plist-get captured-options :process-table)
                ai-code-pi--processes))
    (should (equal (plist-get captured-options :session-prefix) "pi"))
    (should (eq (plist-get captured-options :escape-function)
                #'ai-code-pi-send-escape))
    (should (equal (plist-get captured-options :multiline-input-sequence)
                   "\e[13;2u"))))

(ert-deftest ai-code-test-pi-start-defaults-to-regular-tui-mode ()
  "Pi should default to its normal-screen TUI so Emacs keeps scrollback."
  (should (eq (default-value 'ai-code-pi-tui-mode) 'regular)))

(ert-deftest ai-code-test-pi-startup-switches-respect-nil-tui-mode ()
  "A nil TUI mode should leave Pi's configured mode untouched."
  (let ((ai-code-pi-tui-mode nil))
    (should (equal (ai-code-pi--startup-switches '("--offline"))
                   '("--offline")))))

(ert-deftest ai-code-test-pi-startup-switches-keep-explicit-tui-mode ()
  "An explicit --tui-mode switch should take precedence over the option."
  (let ((ai-code-pi-tui-mode 'regular))
    (should (equal (ai-code-pi--startup-switches
                    '("--tui-mode" "fullscreen"))
                   '("--tui-mode" "fullscreen")))
    (should (equal (ai-code-pi--startup-switches
                    '("--tui-mode=fullscreen"))
                   '("--tui-mode=fullscreen")))
    (should (equal (ai-code-pi--startup-switches '("--tui-modes"))
                   '("--tui-modes" "--tui-mode" "regular")))))

(ert-deftest ai-code-test-pi-startup-switches-stay-model-and-trust-neutral ()
  "Default startup switches must not auto-inject Gemini or trust flags."
  (let ((process-environment (cons "GEMINI_API_KEY=test-key"
                                   process-environment))
        (ai-code-pi-tui-mode 'regular)
        (ai-code-pi-project-trust nil))
    (should (equal (ai-code-pi--startup-switches nil)
                   '("--tui-mode" "regular")))))

(ert-deftest ai-code-test-pi-startup-switches-project-trust-and-precedence ()
  "Project trust option should append flags unless switches already set trust."
  (let ((ai-code-pi-tui-mode 'regular))
    (let ((ai-code-pi-project-trust 'approve))
      (should (equal (ai-code-pi--startup-switches '("--offline"))
                     '("--offline" "--tui-mode" "regular" "--approve")))
      (dolist (explicit '("-a" "--approve" "-na" "--no-approve"))
        (should (equal (ai-code-pi--startup-switches (list explicit))
                       (list explicit "--tui-mode" "regular")))))
    (let ((ai-code-pi-project-trust 'no-approve))
      (should (equal (ai-code-pi--startup-switches nil)
                     '("--tui-mode" "regular" "--no-approve"))))
    (let ((ai-code-pi-project-trust 'invalid))
      (should-error (ai-code-pi--startup-switches nil)))))

(ert-deftest ai-code-test-pi-resume-passes-tui-mode-after-resume ()
  "Pi resume should keep --resume and still apply the TUI mode."
  (let ((ai-code-pi--processes (make-hash-table :test 'equal))
        captured-options)
    (cl-letf (((symbol-function 'ai-code-backends-infra--selected-session-id)
               (lambda () nil))
              ((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (options _arg)
                 (setq captured-options options)))
              ((symbol-function 'ai-code-backends-infra--cli-show-resume-picker)
               #'ignore))
      (let ((ai-code-pi-program-switches nil)
            (ai-code-pi-tui-mode 'regular))
        (ai-code-pi-resume)))
    (should (equal (plist-get captured-options :switches)
                   '("--resume" "--tui-mode" "regular")))))

(ert-deftest ai-code-test-pi-resume-opens-session-picker ()
  "Pi resume should launch with --resume and display its picker."
  (let ((ai-code-pi--processes (make-hash-table :test 'equal))
        captured-switches
        captured-arg
        captured-prefix)
    (cl-letf (((symbol-function 'ai-code-backends-infra--selected-session-id)
               (lambda () nil))
              ((symbol-function 'ai-code-pi-start)
               (lambda (&optional arg)
                 (setq captured-switches ai-code-pi-program-switches
                       captured-arg arg)))
              ((symbol-function 'ai-code-backends-infra--cli-show-resume-picker)
               (lambda (prefix)
                 (setq captured-prefix prefix))))
      (let ((ai-code-pi-program-switches '("--offline")))
        (ai-code-pi-resume)))
    (should (equal captured-switches '("--offline" "--resume")))
    (should-not captured-arg)
    (should (equal captured-prefix "pi"))))

(ert-deftest ai-code-test-pi-resume-selected-session-uses-session-flag ()
  "Pi resume should pass a selected UUID through --session."
  (let ((ai-code-pi--processes (make-hash-table :test 'equal))
        (session-id "12345678-1234-1234-1234-123456789abc")
        captured-switches
        captured-arg
        picker-shown)
    (cl-letf (((symbol-function 'ai-code-backends-infra--selected-session-id)
               (lambda () session-id))
              ((symbol-function 'ai-code-pi-start)
               (lambda (&optional arg)
                 (setq captured-switches ai-code-pi-program-switches
                       captured-arg arg)))
              ((symbol-function 'ai-code-backends-infra--cli-show-resume-picker)
               (lambda (_prefix)
                 (setq picker-shown t))))
      (let ((ai-code-pi-program-switches '("--offline")))
        (ai-code-pi-resume)))
    (should (equal captured-switches
                   (list "--offline" "--session" session-id)))
    (should-not captured-arg)
    (should-not picker-shown)))

(ert-deftest ai-code-test-pi-start-wires-mcp-prepare-launch ()
  "Pi startup should delegate MCP launch preparation for the pi backend."
  (let (captured-options captured-call)
    (cl-letf (((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (options _arg) (setq captured-options options)))
              ((symbol-function 'ai-code-mcp-agent-prepare-launch)
               (lambda (backend working-dir argv)
                 (setq captured-call (list backend working-dir argv))
                 '(:argv ("pi" "--extension" "x.js")))))
      (ai-code-pi-start)
      (let ((prepare (plist-get captured-options :prepare-launch)))
        (should (functionp prepare))
        (should (equal (funcall prepare "/tmp/" '("pi"))
                       '(:argv ("pi" "--extension" "x.js"))))
        (should (equal captured-call '(pi "/tmp/" ("pi"))))))))

(ert-deftest ai-code-test-pi-default-follow-up-sequence-matches-pi-platform-keys ()
  "Follow-up should use Ctrl+Q where Pi uses Windows keybindings."
  (let ((process-environment
         (cl-remove-if (lambda (entry)
                         (string-match-p "\\`WSL_\\(?:DISTRO_NAME\\|INTEROP\\)="
                                         entry))
                       process-environment)))
    (should (equal (ai-code-pi--default-follow-up-sequence 'darwin)
                   "\e[13;3u"))
    (should (equal (ai-code-pi--default-follow-up-sequence 'gnu/linux)
                   "\e[13;3u"))
    (should (equal (ai-code-pi--default-follow-up-sequence 'windows-nt)
                   "\x11"))
    (dolist (var '("WSL_DISTRO_NAME" "WSL_INTEROP"))
      (let ((process-environment (cons (concat var "=x") process-environment)))
        (should (equal (ai-code-pi--default-follow-up-sequence 'gnu/linux)
                       "\x11"))
        (should (equal (ai-code-pi--default-follow-up-sequence 'darwin)
                       "\e[13;3u"))))))

(ert-deftest ai-code-test-pi-send-command-respects-busy-policy-and-follow-up ()
  "Send commands should use Return for steer and Alt+Enter for followup."
  ;; Loading `ai-code-pi' must not intern bare `follow-up' into `obarray',
  ;; which would make `ai-code-session-link' linkify English prose "follow-up".
  (should-not (intern-soft "follow-up"))
  (let ((session-buffer (generate-new-buffer " *pi[test-send]*"))
        sent-events
        touched-buffers)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt) "/tmp/proj/"))
                    ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                     (lambda (&rest _args) session-buffer))
                    ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                     #'ignore)
                    ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                     #'ignore)
                    ((symbol-function 'ai-code-mcp-agent-touch-session)
                     (lambda (buf) (push buf touched-buffers)))
                    ((symbol-function 'ai-code-session-note-prompt)
                     #'ignore)
                    ((symbol-function 'sit-for)
                     #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (str &optional _paste)
                       (push (cons 'string str) sent-events)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda ()
                       (push '(return) sent-events))))
            (let ((ai-code-pi-send-while-busy 'steer)
                  (ai-code-pi-follow-up-sequence "\e[13;3u"))
              (ai-code-pi-send-command "fix bug")
              (should (equal (nreverse sent-events)
                             '((string . "fix bug") (return))))
              (setq sent-events nil
                    touched-buffers nil)
              (ai-code-pi-send-follow-up "queued item")
              (should (equal (nreverse sent-events)
                             '((string . "queued item")
                               (string . "\e[13;3u"))))
              (should (equal touched-buffers (list session-buffer))))
            (setq sent-events nil
                  touched-buffers nil)
            (let ((ai-code-pi-send-while-busy 'followup)
                  (ai-code-pi-follow-up-sequence "\e[13;3u"))
              (ai-code-pi-send-command "next step")
              (should (equal (nreverse sent-events)
                             '((string . "next step")
                               (string . "\e[13;3u"))))
              (should (equal touched-buffers (list session-buffer))))
            (let ((ai-code-pi-send-while-busy 'bogus))
              (should-error (ai-code-pi-send-command "bad")
                            :type 'user-error))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-post-start-chains-mcp-and-binds-follow-up-key ()
  "Pi startup should chain MCP post-start, bind M-RET, and wire viewport submit."
  (let ((session-buffer (generate-new-buffer " *pi[test-post-start]*"))
        captured-post-start
        mcp-post-start-args
        sent-events)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'ai-code-backends-infra--resolve-start-command)
                     (lambda (program switches _arg _label)
                       (list :argv (cons program switches))))
                    ((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt) "/tmp/proj/"))
                    ((symbol-function 'ai-code-mcp-agent-prepare-launch)
                     (lambda (_backend _dir argv)
                       (list :argv argv
                             :post-start-fn
                             (lambda (buf proc inst)
                               (setq mcp-post-start-args
                                     (list buf proc inst))))))
                    ((symbol-function 'ai-code-backends-infra--create-new-session)
                     (lambda (_buffer-name _working-dir _command _env-vars
                                           _session-key _process-table
                                           _resolved-instance _prefix
                                           _escape-fn _cleanup-fn
                                           _multiline-input-sequence
                                           post-start-fn
                                           &rest _rest)
                       (setq captured-post-start post-start-fn)
                       nil))
                    ((symbol-function 'ai-code-mcp-agent-touch-session)
                     #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (str &optional _paste)
                       (push (cons 'string str) sent-events)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda ()
                       (push '(return) sent-events))))
            (let ((ai-code-pi--processes (make-hash-table :test 'equal)))
              (ai-code-pi-start))
            (should (functionp captured-post-start))
            (ai-code-backends-infra--configure-session-buffer
             session-buffer #'ai-code-pi-send-escape "\e[13;2u")
            (funcall captured-post-start session-buffer 'fake-proc "main")
            (should (equal mcp-post-start-args
                           (list session-buffer 'fake-proc "main")))
            (with-current-buffer session-buffer
              (should (eq (lookup-key (ai-code-backends-infra--session-keymap)
                                      (kbd "M-<return>"))
                          #'ai-code-pi-terminal-send-follow-up))
              (should (eq (lookup-key (ai-code-backends-infra--session-keymap)
                                      (kbd "C-c '"))
                          #'ai-code-pi-compose))
              (should (eq ai-code-backends-infra--paste-prompt-function
                          #'ai-code-pi--paste-prompt-p))
              (should (eq ai-code-editor-viewport--follow-up-submit-function
                          #'ai-code-pi-terminal-send-follow-up))
              (let ((ai-code-pi-send-while-busy 'steer)
                    (ai-code-pi-follow-up-sequence "\e[13;3u"))
                (funcall ai-code-editor-viewport--submit-function)
                (should (equal sent-events '((return))))
                (setq sent-events nil)
                (funcall ai-code-editor-viewport--follow-up-submit-function)
                (should (equal sent-events '((string . "\e[13;3u")))))
              (setq sent-events nil)
              (let ((ai-code-pi-send-while-busy 'followup)
                    (ai-code-pi-follow-up-sequence "\e[13;3u"))
                (funcall ai-code-editor-viewport--submit-function)
                (should (equal sent-events '((string . "\e[13;3u"))))))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-compose-sends-ctrl-g-and-refreshes-context ()
  "Compose command should send Ctrl+G, refresh source context, and fail cleanly."
  (let ((session-buffer (generate-new-buffer "*pi[proj]*"))
        refreshed
        touched
        sent-in-buffer)
    (unwind-protect
        (progn
          (with-current-buffer session-buffer
            (setq-local ai-code-backends-infra--session-prefix "pi"))
          (with-temp-buffer
            (let ((source-buffer (current-buffer))
                  (ai-code-pi-compose-sequence "\x07"))
              (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                         (lambda (&optional _prompt) "/tmp/proj/"))
                        ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                         (lambda (_buf-name missing-msg &rest _rest)
                           (or session-buffer (user-error "%s" missing-msg))))
                        ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                         #'ignore)
                        ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                         (lambda (agent-buf src-buf)
                           (push (list agent-buf src-buf) refreshed)))
                        ((symbol-function 'ai-code-mcp-agent-touch-session)
                         (lambda (buf) (push buf touched)))
                        ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                         (lambda (str &optional _paste)
                           (push (list (current-buffer) str) sent-in-buffer))))
                (ai-code-pi-compose)
                (should (equal refreshed
                               (list (list session-buffer source-buffer))))
                (should (equal touched (list session-buffer)))
                (should (equal sent-in-buffer
                               (list (list session-buffer "\x07"))))
                ;; Invoking directly inside the Pi session buffer should not
                ;; overwrite source context with the terminal buffer itself.
                (setq refreshed nil
                      touched nil
                      sent-in-buffer nil)
                (with-current-buffer session-buffer
                  (ai-code-pi-compose))
                (should-not refreshed)
                (should (equal touched (list session-buffer)))
                (should (equal sent-in-buffer
                               (list (list session-buffer "\x07"))))
                ;; Missing session should signal user-error.
                (setq session-buffer nil)
                (should-error (ai-code-pi-compose) :type 'user-error)))))
      (when (and session-buffer (buffer-live-p session-buffer))
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-slash-command-normalizes-and-uses-standard-return ()
  "Slash commands should prefix `/', reject blanks, and always use Return."
  (let ((session-buffer (generate-new-buffer " *pi[test-slash]*"))
        sent-events)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt) "/tmp/proj/"))
                    ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                     (lambda (&rest _args) session-buffer))
                    ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                     #'ignore)
                    ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                     #'ignore)
                    ((symbol-function 'ai-code-session-note-prompt)
                     #'ignore)
                    ((symbol-function 'sit-for)
                     #'ignore)
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (str &optional _paste)
                       (push (cons 'string str) sent-events)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda ()
                       (push '(return) sent-events))))
            (let ((ai-code-pi-send-while-busy 'followup))
              (ai-code-pi-slash-command "model")
              (should (equal (nreverse sent-events)
                             '((string . "/model") (return))))
              (setq sent-events nil)
              (ai-code-pi-slash-command "  /compact focus  ")
              (should (equal (nreverse sent-events)
                             '((string . "/compact focus") (return))))
              (setq sent-events nil)
              (should-error (ai-code-pi-slash-command "   ")
                            :type 'user-error)
              (should-not sent-events))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-paste-policy-protects-multiline-refs-and-backslash ()
  "Pi should default to bracketed paste for multiline, @/# refs, and trailing \\."
  (should (member "pi"
                  (default-value 'ai-code-backends-infra-use-paste-backends)))
  (let ((session-buffer (generate-new-buffer " *pi[test-paste]*"))
        sent)
    (unwind-protect
        (progn
          (with-current-buffer session-buffer
            (setq-local ai-code-backends-infra--session-prefix "pi"))
          (ai-code-backends-infra--configure-session-buffer
           session-buffer #'ai-code-pi-send-escape "\e[13;2u")
          (ai-code-pi--configure-session-buffer session-buffer nil "main")
          (with-temp-buffer
            (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                       (lambda (&optional _prompt) "/tmp/proj/"))
                      ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                       (lambda (&rest _args) session-buffer))
                      ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                       #'ignore)
                      ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                       #'ignore)
                      ((symbol-function 'ai-code-mcp-agent-touch-session)
                       #'ignore)
                      ((symbol-function 'ai-code-session-note-prompt)
                       #'ignore)
                      ((symbol-function 'sit-for)
                       #'ignore)
                      ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                       (lambda (str &optional paste)
                         (push (list str paste) sent)))
                      ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                       #'ignore))
              (let ((ai-code-backends-infra-use-paste-backends '("pi"))
                    (ai-code-pi-send-while-busy 'steer))
                (dolist (case '(("plain single line" nil)
                                ("first\nsecond" t)
                                ("explain @ai-code-pi.el" t)
                                ("@ai-code-pi.el" t)
                                ("inspect #symbol" t)
                                ("user@example.com" nil)
                                ("continue\\" t)
                                ("/model @ignored" nil)))
                  (setq sent nil)
                  (ai-code-pi-send-command (car case))
                  (should (equal sent (list (list (car case) (cadr case))))))
                ;; Removing "pi" from `ai-code-backends-infra-use-paste-backends'
                ;; disables both multiline and single-line paste overrides.
                (let ((ai-code-backends-infra-use-paste-backends nil))
                  (setq sent nil)
                  (ai-code-pi-send-command "explain @ai-code-pi.el\nmore")
                  (should (equal sent
                                 '(("explain @ai-code-pi.el\nmore" nil)))))))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-resume-and-continue-handle-live-and-cold-sessions ()
  "Resume/continue should handle running sessions without hiding them."
  (let ((ai-code-pi--processes (make-hash-table :test 'equal))
        (session-buffer (generate-new-buffer "*pi[proj]*"))
        slash-sent
        switched
        new-switches
        started-switches
        picker-shown)
    (unwind-protect
        (progn
          ;; Cold start with `--continue' skips the resume picker poke.
          (cl-letf (((symbol-function 'ai-code-backends-infra--selected-session-id)
                     (lambda () nil))
                    ((symbol-function 'ai-code-pi-start)
                     (lambda (&optional _arg)
                       (setq started-switches ai-code-pi-program-switches)))
                    ((symbol-function 'ai-code-backends-infra--cli-show-resume-picker)
                     (lambda (_prefix) (setq picker-shown t))))
            (let ((ai-code-pi-program-switches '("--offline")))
              (ai-code-pi-continue))
            (should (equal started-switches '("--offline" "--continue")))
            (should-not picker-shown))
          ;; Live session without selected UUID sends `/resume' instead of toggling.
          (puthash "/tmp/proj/::default" 'live-proc ai-code-pi--processes)
          (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                     #'ignore)
                    ((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt) "/tmp/proj/"))
                    ((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (_prefix _dir) (list session-buffer)))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (eq buf session-buffer) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc)))
                    ((symbol-function 'ai-code-backends-infra--selected-session-id)
                     (lambda () nil))
                    ((symbol-function 'ai-code-pi-slash-command)
                     (lambda (cmd) (setq slash-sent cmd)))
                    ((symbol-function 'ai-code-pi-switch-to-buffer)
                     (lambda (&optional _force) (setq switched t)))
                    ((symbol-function 'ai-code-pi-start)
                     (lambda (&rest _)
                       (ert-fail "Should not toggle live session via ai-code-pi-start"))))
            (ai-code-pi-resume)
            (should (equal slash-sent "/resume"))
            (ai-code-pi-continue)
            (should switched))
          ;; Live session WITH a selected UUID opens a new instance for that UUID.
          (let ((uuid "12345678-1234-1234-1234-123456789abc"))
            (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                       #'ignore)
                      ((symbol-function 'ai-code-backends-infra--session-working-directory)
                       (lambda (&optional _prompt) "/tmp/proj/"))
                      ((symbol-function 'ai-code-backends-infra--find-session-buffers)
                       (lambda (_prefix _dir) (list session-buffer)))
                      ((symbol-function 'get-buffer-process)
                       (lambda (buf) (and (eq buf session-buffer) 'live-proc)))
                      ((symbol-function 'process-live-p)
                       (lambda (proc) (eq proc 'live-proc)))
                      ((symbol-function 'ai-code-backends-infra--selected-session-id)
                       (lambda () uuid))
                      ((symbol-function 'ai-code-pi--start-new-session-with-switches)
                       (lambda (extra) (setq new-switches extra))))
              (ai-code-pi-resume)
              (should (equal new-switches (list "--session" uuid))))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer)))))

(ert-deftest ai-code-test-pi-slash-discovery-and-interactive-focus ()
  "Slash command completion should discover skills/templates and focus TUI pickers."
  (let* ((root (make-temp-file "ai-code-pi-slash-" t))
         (agent-dir (expand-file-name "agent" root))
         (home-dir (expand-file-name "home" root))
         (repo-dir (expand-file-name "repo" root))
         (sub-dir (expand-file-name "packages/app" repo-dir))
         (session-buffer (generate-new-buffer " *pi[test-focus]*"))
         focused)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "prompts" agent-dir) t)
          (make-directory (expand-file-name "skills/dir-skill" agent-dir) t)
          (make-directory (expand-file-name "skills/nested/custom-dir" agent-dir) t)
          (make-directory (expand-file-name ".agents/skills/user-agent-skill" home-dir) t)
          (make-directory (expand-file-name ".pi/prompts" repo-dir) t)
          (make-directory (expand-file-name ".agents/skills/repo-skill" repo-dir) t)
          (make-directory (expand-file-name ".pi/skills/sub-skill" sub-dir) t)
          (with-temp-file (expand-file-name "prompts/review.md" agent-dir)
            (insert "Review staged changes\n"))
          (with-temp-file (expand-file-name ".pi/prompts/deploy-check.md" repo-dir)
            (insert "Verify rollout\n"))
          (with-temp-file (expand-file-name "skills/dir-skill/SKILL.md" agent-dir)
            (insert "# Plain skill without frontmatter\n"))
          (with-temp-file (expand-file-name "skills/nested/custom-dir/SKILL.md" agent-dir)
            (insert "---\nname: declared-skill\ndescription: Custom name\n---\n"))
          (with-temp-file (expand-file-name ".agents/skills/user-agent-skill/SKILL.md" home-dir)
            (insert "---\nname: user-agent-skill\n---\n"))
          (with-temp-file (expand-file-name ".agents/skills/repo-skill/SKILL.md" repo-dir)
            (insert "---\nname: repo-skill\n---\n"))
          (with-temp-file (expand-file-name ".pi/skills/sub-skill/SKILL.md" sub-dir)
            (insert "---\nname: sub-skill\n---\n"))
          (let ((process-environment
                 (append (list (concat "PI_CODING_AGENT_DIR=" agent-dir)
                               (concat "HOME=" home-dir))
                         process-environment)))
            (cl-letf (((symbol-function 'ai-code--git-root)
                       (lambda (&optional _d) repo-dir)))
              (let ((candidates (ai-code-pi--slash-command-candidates sub-dir)))
                (dolist (expected '("/model" "/name" "/session" "/clone"
                                    "/review" "/deploy-check"
                                    "/skill:dir-skill"
                                    "/skill:declared-skill"
                                    "/skill:user-agent-skill"
                                    "/skill:repo-skill"
                                    "/skill:sub-skill"))
                  (should (member expected candidates))))))
          ;; Reject bare "/" and focus session window only on interactive TUI commands.
          (should-error (ai-code-pi-slash-command "/") :type 'user-error)
          (with-temp-buffer
            (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                       (lambda (&optional _prompt) "/tmp/proj/"))
                      ((symbol-function 'ai-code-backends-infra--resolve-session-buffer)
                       (lambda (&rest _args) session-buffer))
                      ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                       #'ignore)
                      ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                       #'ignore)
                      ((symbol-function 'ai-code-session-note-prompt)
                       #'ignore)
                      ((symbol-function 'sit-for) #'ignore)
                      ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                       #'ignore)
                      ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                       #'ignore)
                      ((symbol-function 'ai-code-pi--focus-session-buffer)
                       (lambda (buf) (push buf focused))))
              (let ((ai-code-pi-focus-on-slash-command t))
                (ai-code-pi-slash-command "/model")
                (should (equal focused (list session-buffer)))
                (setq focused nil)
                (ai-code-pi-slash-command "/model sonnet:high")
                (should-not focused)
                (ai-code-pi-slash-command "/tree")
                (should (equal focused (list session-buffer)))
                (setq focused nil)
                (ai-code-pi-slash-command "/compact focus")
                (should-not focused))
              (let ((ai-code-pi-focus-on-slash-command nil))
                (setq focused nil)
                (ai-code-pi-slash-command "/tree")
                (should-not focused)))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory root t))))

(ert-deftest ai-code-test-pi-open-config-and-package-skills-commands ()
  "Pi config picker and native package install/remove helpers should work cleanly."
  (let* ((root (make-temp-file "ai-code-pi-cfg-" t))
         (agent-dir (expand-file-name "agent" root))
         (proj-dir (expand-file-name "proj" root))
         opened
         compiled)
    (unwind-protect
        (let ((process-environment
               (cons (concat "PI_CODING_AGENT_DIR=" agent-dir)
                     process-environment))
              (ai-code-pi-program "pi"))
          (make-directory agent-dir t)
          (make-directory (expand-file-name ".pi" proj-dir) t)
          (with-temp-file (expand-file-name "settings.json" agent-dir)
            (insert "{\"packages\": [\"npm:pi-lens\", {\"source\": \"git:github.com/badlogic/pi-skills\"}]}\n"))
          (with-temp-file (expand-file-name ".pi/settings.json" proj-dir)
            (insert "{\"packages\": [\"./local-pkg\"]}\n"))
          (let ((choices (ai-code-pi--config-choices proj-dir)))
            (should (= (length choices) 6))
            (should (equal (cdr (nth 1 choices))
                           (expand-file-name "mcp.json" agent-dir)))
            (should (equal (cdr (nth 4 choices))
                           (expand-file-name ".pi/mcp.json" proj-dir))))
          (cl-letf (((symbol-function 'ai-code-pi--local-working-directory)
                     (lambda () proj-dir))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt coll &rest _rest)
                       (car (cl-remove-if-not
                             (lambda (item)
                               (string-prefix-p "User MCP servers" item))
                             coll))))
                    ((symbol-function 'find-file-other-window)
                     (lambda (path) (setq opened path)))
                    ((symbol-function 'message) #'ignore))
            (call-interactively #'ai-code-pi-open-config)
            (should (equal opened (expand-file-name "mcp.json" agent-dir))))
          (should (equal (ai-code-pi--configured-package-sources nil proj-dir)
                         '("npm:pi-lens" "git:github.com/badlogic/pi-skills")))
          (should (equal (ai-code-pi--configured-package-sources t proj-dir)
                         '("./local-pkg")))
          (cl-letf (((symbol-function 'compile)
                     (lambda (cmd) (setq compiled cmd))))
            (ai-code-pi-install-skills "https://github.com/badlogic/pi-skills")
            (should (equal (split-string-shell-command compiled)
                           '("pi" "install" "https://github.com/badlogic/pi-skills")))
            (ai-code-pi-install-skills "npm:@scope/pkg" t)
            (should (equal (split-string-shell-command compiled)
                           '("pi" "install" "--local" "npm:@scope/pkg")))
            (ai-code-pi-uninstall-skills "npm:pi-lens")
            (should (equal (split-string-shell-command compiled)
                           '("pi" "remove" "npm:pi-lens")))
            (should-error (ai-code-pi-install-skills "   ")
                          :type 'user-error)))
      (delete-directory root t))))

(ert-deftest ai-code-test-pi-package-commands-run-from-project-root ()
  "Pi package commands should run in the project root, where --local writes."
  (let* ((root (file-name-as-directory (make-temp-file "ai-code-pi-pkg-root-" t)))
         (sub (file-name-as-directory (expand-file-name "src/deep" root)))
         dirs)
    (unwind-protect
        (progn
          (make-directory sub t)
          (with-temp-buffer
            (setq default-directory sub)
            (cl-letf (((symbol-function 'ai-code-pi--local-working-directory)
                       (lambda () root))
                      ((symbol-function 'compile)
                       (lambda (_cmd) (push default-directory dirs))))
              (ai-code-pi-install-skills "npm:foo" t)
              (ai-code-pi-uninstall-skills "npm:foo" t)))
          (should (equal dirs (list root root))))
      (delete-directory root t))))

(ert-deftest ai-code-test-pi-focus-selects-hidden-session-window ()
  "Focusing a hidden Pi session selects it even when focus-on-open is nil."
  (let ((session-buffer (generate-new-buffer " *pi[test-hidden-focus]*"))
        (ai-code-backends-infra-focus-on-open nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (cl-letf (((symbol-function 'ai-code-backends-infra--show-buffer-in-side-window)
                     (lambda (buffer)
                       (let ((window (split-window)))
                         (set-window-buffer window buffer)
                         window)))
                    ((symbol-function 'ai-code-backends-infra--sync-terminal-dimensions)
                     #'ignore))
            (ai-code-pi--focus-session-buffer session-buffer)
            (should (eq (window-buffer (selected-window)) session-buffer))))
      (kill-buffer session-buffer))))

(provide 'test_ai-code-pi)

;;; test_ai-code-pi.el ends here
