;;; test_ai-code-backends.el --- Tests for ai-code-backends.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-backends.el behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defvar helm-completion-styles-alist)
(defvar ivy-sort-functions-alist)
(defvar vertico-sort-override-function)

(unless (featurep 'magit)
  (defun magit-toplevel (&optional _dir) nil)
  (defun magit-get-current-branch () nil)
  (defun magit-git-lines (&rest _args) nil)
  (provide 'magit))

(require 'ai-code-backends)

(ert-deftest ai-code-test-open-backend-agent-file-opens-path ()
  "Test that agent file opens from git root using backend config."
  (let* ((temp-dir (make-temp-file "ai-code-agent-" t))
         (backend-key 'test-backend)
         (ai-code-backends `((,backend-key
                              :label "Test Backend"
                              :agent-file "AGENTS.md")))
         (ai-code-selected-backend backend-key)
         (opened-path nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code--validate-git-repository)
                   (lambda () temp-dir))
                  ((symbol-function 'find-file-other-window)
                   (lambda (path) (setq opened-path path))))
          (ai-code-open-backend-agent-file)
          (should (string= opened-path
                           (expand-file-name "AGENTS.md" temp-dir))))
      (when (and temp-dir (file-directory-p temp-dir))
        (delete-directory temp-dir t)))))

(ert-deftest ai-code-test-cli-send-command-nil-errors-noninteractive ()
  "Ensure nil COMMAND errors in noninteractive calls."
  (let ((ai-code--cli-send-fn (lambda (_command)
                                (ert-fail "Should not be called"))))
    (should-error (ai-code-cli-send-command nil)
                  :type 'user-error)))

(ert-deftest ai-code-test-cli-send-command-retries-after-start-confirmation ()
  "Start a missing session and retry the original command after confirmation."
  (let* ((backend-key 'test-missing-session)
         (ai-code-backends
          `((,backend-key
             :label "Test Backend"
             :require nil
             :start ai-code-test-start-missing-session
             :switch ai-code-test-switch-missing-session
             :send ai-code-test-send-missing-session
             :resume nil
             :cli "test")))
         (ai-code-selected-backend backend-key)
         (ai-code-select-agent-on-start-or-resume t)
         (ai-code--repo-backend-alist nil)
         (ai-code--cli-start-fn ai-code--cli-start-fn)
         (ai-code--cli-switch-fn ai-code--cli-switch-fn)
         (ai-code--cli-send-fn ai-code--cli-send-fn)
         (ai-code--cli-resume-fn ai-code--cli-resume-fn)
         (ai-code-cli nil)
         (attempt-count 0)
         (answers '(t t))
         (events nil))
    (cl-letf (((symbol-function 'ai-code-test-start-missing-session)
               (lambda (&optional _arg)
                 (setq events (append events '((start))))))
              ((symbol-function 'ai-code-test-switch-missing-session)
               (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-send-missing-session)
               (lambda (command)
                 (setq attempt-count (1+ attempt-count)
                       events (append events (list (list 'send command))))
                 (when (= attempt-count 1)
                   (user-error "No Test Backend session for this project"))))
              ((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (ert-fail "Automatic recovery must not select an agent")))
              ((symbol-function 'y-or-n-p)
               (lambda (question)
                 (setq events (append events (list (list 'ask question))))
                 (pop answers))))
      (ai-code-set-backend backend-key)
      (should (ai-code-cli-send-command "original prompt"))
      (should
       (equal events
              '((send "original prompt")
                (ask "No Test Backend session for this project.  Start one? ")
                (start)
                (ask "Ready to send prompt? ")
                (send "original prompt")))))))

(ert-deftest ai-code-test-cli-resume-preserves-prefix-arg ()
  "Ensure `current-prefix-arg' reaches backend resume when ARG is nil."
  (let* ((backend-key 'test-backend)
         (ai-code-backends `((,backend-key
                              :label "Test Backend"
                              :start ai-code-test-start
                              :switch ai-code-test-switch
                              :send ai-code-test-send
                              :resume ai-code-test-resume
                              :cli "test")))
         (saved-start ai-code--cli-start-fn)
         (saved-switch ai-code--cli-switch-fn)
         (saved-send ai-code--cli-send-fn)
         (saved-resume ai-code--cli-resume-fn)
         (saved-backend ai-code-selected-backend)
         (saved-cli (and (boundp 'ai-code-cli) ai-code-cli))
         (resume-arg nil))
    (cl-letf (((symbol-function 'ai-code-test-start) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-switch) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-send) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-resume)
               (lambda (&optional arg)
                 (interactive "P")
                 (setq resume-arg arg))))
      (unwind-protect
          (progn
            (ai-code--apply-backend backend-key)
            (let ((current-prefix-arg '(4)))
              (ai-code-cli-resume nil))
            (should (equal resume-arg '(4))))
        (setq ai-code--cli-start-fn saved-start
              ai-code--cli-switch-fn saved-switch
              ai-code--cli-send-fn saved-send
              ai-code--cli-resume-fn saved-resume
              ai-code-selected-backend saved-backend
              ai-code-cli saved-cli)))))

(ert-deftest ai-code-test-cli-resume-zero-arg-resume-fn ()
  "Ensure resume works for backends with zero-argument resume functions (e.g. claude-code-ide-resume)."
  (let* ((backend-key 'test-backend-zero-arg)
         (ai-code-backends `((,backend-key
                              :label "Test Backend Zero Arg"
                              :start ai-code-test-start
                              :switch ai-code-test-switch
                              :send ai-code-test-send
                              :resume ai-code-test-resume-zero-arg
                              :cli "test")))
         (saved-start ai-code--cli-start-fn)
         (saved-switch ai-code--cli-switch-fn)
         (saved-send ai-code--cli-send-fn)
         (saved-resume ai-code--cli-resume-fn)
         (saved-backend ai-code-selected-backend)
         (saved-cli (and (boundp 'ai-code-cli) ai-code-cli))
         (resume-called nil))
    (cl-letf (((symbol-function 'ai-code-test-start) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-switch) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-send) (lambda (&optional _arg)))
              ((symbol-function 'ai-code-test-resume-zero-arg)
               (lambda ()
                 (interactive)
                 (setq resume-called t))))
      (unwind-protect
          (progn
            (ai-code--apply-backend backend-key)
            (should (progn (ai-code-cli-resume nil) t))
            (should resume-called))
        (setq ai-code--cli-start-fn saved-start
              ai-code--cli-switch-fn saved-switch
              ai-code--cli-send-fn saved-send
              ai-code--cli-resume-fn saved-resume
              ai-code-selected-backend saved-backend
              ai-code-cli saved-cli)))))

(ert-deftest ai-code-test-agent-shell-backend-spec-contract ()
  "Ensure the agent-shell backend entry exposes required integration keys."
  (let ((spec (ai-code--backend-spec 'agent-shell)))
    (should spec)
    (should (eq (plist-get (cdr spec) :require) 'ai-code-agent-shell))
    (should (eq (plist-get (cdr spec) :start) 'ai-code-agent-shell))
    (should (eq (plist-get (cdr spec) :switch) 'ai-code-agent-shell-switch-to-buffer))
    (should (eq (plist-get (cdr spec) :send) 'ai-code-agent-shell-send-command))
    (should (eq (plist-get (cdr spec) :resume) 'ai-code-agent-shell-resume))))

(ert-deftest ai-code-test-eca-backend-spec-contract ()
  "Ensure the eca backend entry exposes required integration keys."
  (let ((spec (ai-code--backend-spec 'eca)))
    (should spec)
    (should (eq (plist-get (cdr spec) :require) 'ai-code-eca))
    (should (eq (plist-get (cdr spec) :start) 'ai-code-eca-start))
    (should (eq (plist-get (cdr spec) :switch) 'ai-code-eca-switch))
    (should (eq (plist-get (cdr spec) :send) 'ai-code-eca-send))
    (should (eq (plist-get (cdr spec) :resume) 'ai-code-eca-resume))
    (should (eq (plist-get (cdr spec) :install) 'ai-code-eca-upgrade))
    (should-not (plist-get (cdr spec) :upgrade))
    (should (eq (plist-get (cdr spec) :install-skills) 'ai-code-eca-install-skills))
    (should (null (plist-get (cdr spec) :cli)))))

(ert-deftest ai-code-test-backend-install-metadata-migrates-upgrade-defaults ()
  "Ensure default upgrade commands migrate to install metadata."
  (let ((claude-spec (ai-code--backend-spec 'claude-code)))
    (should (equal (plist-get (cdr claude-spec) :install)
                   "npm install -g @anthropic-ai/claude-code@latest"))
    (should-not (plist-get (cdr claude-spec) :upgrade))))

(ert-deftest ai-code-test-antigravity-backend-spec-contract ()
  "Ensure the Antigravity backend entry exposes required integration keys."
  (let ((spec (ai-code--backend-spec 'antigravity)))
    (should spec)
    (should (eq (plist-get (cdr spec) :require) 'ai-code-antigravity-cli))
    (should (eq (plist-get (cdr spec) :start) 'ai-code-antigravity-cli))
    (should (eq (plist-get (cdr spec) :switch) 'ai-code-antigravity-cli-switch-to-buffer))
    (should (eq (plist-get (cdr spec) :send) 'ai-code-antigravity-cli-send-command))
    (should (eq (plist-get (cdr spec) :resume) 'ai-code-antigravity-cli-resume))
    (should (equal (plist-get (cdr spec) :config) "~/.gemini/antigravity-cli/settings.json"))
    (should (equal (plist-get (cdr spec) :agent-file) "AGENTS.md"))
    (should (equal (plist-get (cdr spec) :install)
                   "curl -fsSL https://antigravity.google/cli/install.sh | bash"))
    (should (equal (plist-get (cdr spec) :upgrade) "agy update"))
    (should (equal (plist-get (cdr spec) :cli) "agy"))))

(ert-deftest ai-code-test-pi-backend-spec-contract ()
  "Ensure the Pi backend entry exposes required integration keys."
  (let ((spec (ai-code--backend-spec 'pi)))
    (should spec)
    (should (eq (plist-get (cdr spec) :require) 'ai-code-pi))
    (should (eq (plist-get (cdr spec) :start) 'ai-code-pi-start))
    (should (eq (plist-get (cdr spec) :switch) 'ai-code-pi-switch-to-buffer))
    (should (eq (plist-get (cdr spec) :send) 'ai-code-pi-send-command))
    (should (eq (plist-get (cdr spec) :resume) 'ai-code-pi-resume))
    (should (equal (plist-get (cdr spec) :config)
                   "~/.pi/agent/settings.json"))
    (should (equal (plist-get (cdr spec) :agent-file) "AGENTS.md"))
    (should (equal (plist-get (cdr spec) :install)
                   "npm install -g --ignore-scripts @earendil-works/pi-coding-agent"))
    (should (equal (plist-get (cdr spec) :upgrade) "pi update --self"))
    (should (equal (plist-get (cdr spec) :cli) "pi"))))

(ert-deftest ai-code-test-backend-selection-keeps-repo-session-backend ()
  "Switching backend in one repo should not overwrite started backend in another repo."
  (let* ((ai-code-backends
          '((backend-a
             :label "Backend A"
             :start ai-code-test-backend-a-start
             :switch ai-code-test-backend-a-switch
             :send ai-code-test-backend-a-send
             :resume nil
             :cli "a")
            (backend-b
             :label "Backend B"
             :start ai-code-test-backend-b-start
             :switch ai-code-test-backend-b-switch
             :send ai-code-test-backend-b-send
             :resume nil
             :cli "b")))
         (ai-code-selected-backend 'backend-a)
         (ai-code--cli-start-fn #'ignore)
         (ai-code--cli-switch-fn #'ignore)
         (ai-code--cli-send-fn #'ignore)
         (ai-code--cli-resume-fn #'ignore)
         (repo-root "/repo-a/")
         (start-calls nil))
    (cl-letf (((symbol-function 'ai-code-test-backend-a-start)
               (lambda (&optional _arg)
                 (push 'backend-a start-calls)))
              ((symbol-function 'ai-code-test-backend-b-start)
               (lambda (&optional _arg)
                 (push 'backend-b start-calls)))
              ((symbol-function 'ai-code-test-backend-a-switch)
               (lambda (&optional _arg) nil))
              ((symbol-function 'ai-code-test-backend-b-switch)
               (lambda (&optional _arg) nil))
              ((symbol-function 'ai-code-test-backend-a-send)
               (lambda (&optional _arg) nil))
              ((symbol-function 'ai-code-test-backend-b-send)
               (lambda (&optional _arg) nil))
              ((symbol-function 'ai-code--git-root)
               (lambda (&optional _dir) repo-root))
              ((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (if (string= repo-root "/repo-a/")
                     "Backend A"
                   "Backend B")))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      ;; Start in repo A using Backend A.
      (ai-code-select-backend)
      (ai-code-cli-start)

      ;; Switch to repo B and use Backend B.
      (setq repo-root "/repo-b/")
      (ai-code-select-backend)
      (ai-code-cli-start)
      (should (string= (ai-code-current-backend-label) "Backend B"))

      ;; Returning to repo A should keep using Backend A.
      (setq repo-root "/repo-a/")
      (should (string= (ai-code-current-backend-label) "Backend A"))
      (ai-code-cli-start)

      (should (eq (car start-calls) 'backend-a))
      (should (equal (reverse start-calls)
                     '(backend-a backend-b backend-a))))))

(ert-deftest ai-code-test-upgrade-backend-installs-when-cli-missing ()
  "A missing CLI should run the backend install command."
  (let* ((compiled-command nil)
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install "install command"
                              :upgrade "upgrade command"
                              :cli "test-cli")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli) nil))
              ((symbol-function 'compile)
               (lambda (command)
                 (setq compiled-command command)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-upgrade-backend)
      (should (equal compiled-command "install command")))))

(ert-deftest ai-code-test-upgrade-backend-upgrades-when-cli-available ()
  "An available CLI should run the backend upgrade command."
  (let* ((checked-cli nil)
         (compiled-command nil)
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install "install command"
                              :upgrade "upgrade command"
                              :cli "test-cli")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (cli)
                 (setq checked-cli cli)
                 "/usr/bin/test-cli"))
              ((symbol-function 'compile)
               (lambda (command)
                 (setq compiled-command command)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-upgrade-backend)
      (should (equal checked-cli "test-cli"))
      (should (equal compiled-command "upgrade command")))))

(ert-deftest ai-code-test-upgrade-backend-uses-per-backend-overrides ()
  "Use independent install/upgrade overrides without changing the registry."
  (let* ((ai-code-backends
          '((backend-a :label "A" :cli "a"
                       :install "default install a" :upgrade "default upgrade a")
            (backend-b :label "B" :cli "b"
                       :install "default install b" :upgrade "default upgrade b")
            (backend-c :label "C" :cli "c"
                       :install "default install c" :upgrade nil)))
         (original (copy-tree ai-code-backends))
         (ai-code-backend-install-upgrade-commands
          '((backend-a :install "custom install a" :upgrade "custom upgrade a")
            (backend-b :upgrade "custom upgrade b")
            (backend-c :install "custom install c")))
         (ai-code-selected-backend 'backend-a)
         available compiled)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli) available))
              ((symbol-function 'compile)
               (lambda (command) (setq compiled command))))
      (dolist (case '((backend-a nil "custom install a")
                      (backend-a t "custom upgrade a")
                      (backend-b nil "default install b")
                      (backend-b t "custom upgrade b")
                      (backend-c t "custom install c")))
        (setq ai-code-selected-backend (nth 0 case)
              available (nth 1 case)
              compiled nil)
        (ai-code-upgrade-backend)
        (should (equal compiled (nth 2 case)))))
    (should (equal ai-code-backends original))))

(ert-deftest ai-code-test-upgrade-backend-keeps-omitted-overrides-default ()
  "An omitted property or backend retains its registered command."
  (let ((ai-code-backends
         '((backend-a :label "A" :cli "a"
                      :install "default install" :upgrade "default upgrade")
           (backend-b :label "B" :cli "b" :install "default b")))
        (ai-code-backend-install-upgrade-commands
         '((backend-a :install "custom install")))
        (ai-code-selected-backend 'backend-a)
        compiled)
    (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
              ((symbol-function 'compile)
               (lambda (command) (setq compiled command))))
      (ai-code-upgrade-backend)
      (should (equal compiled "default upgrade"))
      (setq ai-code-selected-backend 'backend-b)
      (ai-code-upgrade-backend)
      (should (equal compiled "default b")))))

(ert-deftest ai-code-test-upgrade-backend-nil-override-and-function ()
  "Explicit nil disables a property; function overrides retain prefix args."
  (let ((ai-code-backends
         '((test-backend :label "Test" :cli "test-cli"
                         :install "default install" :upgrade "default upgrade")))
        (ai-code-backend-install-upgrade-commands
         '((test-backend :install ai-code-test--custom-install :upgrade nil)))
        (ai-code-selected-backend 'test-backend)
        received-prefix)
    (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
              ((symbol-function 'ai-code-test--custom-install)
               (lambda ()
                 (interactive)
                 (setq received-prefix current-prefix-arg)))
              ((symbol-function 'compile)
               (lambda (&rest _) (ert-fail "Should call the custom function"))))
      (ai-code-upgrade-backend '(4))
      (should (equal received-prefix '(4))))))

(ert-deftest ai-code-test-upgrade-backend-nil-install-does-not-run-upgrade ()
  "An explicitly disabled install must not run an upgrade for a missing CLI."
  (let ((ai-code-backends
         '((test-backend :label "Test" :cli "test-cli"
                         :install "default install" :upgrade "default upgrade")))
        (ai-code-backend-install-upgrade-commands
         '((test-backend :install nil)))
        (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
              ((symbol-function 'compile)
               (lambda (&rest _) (ert-fail "No command should run"))))
      (should-error (ai-code-upgrade-backend) :type 'user-error))))

(ert-deftest ai-code-test-install-upgrade-commands-customize-and-docstring ()
  "Keep ASCII quote in docstring example and render nil as Disabled in Customize."
  (require 'wid-edit)
  (let* ((doc (let ((text-quoting-style 'curve))
                (documentation-property
                 'ai-code-backend-install-upgrade-commands
                 'variable-documentation)))
         (type (get 'ai-code-backend-install-upgrade-commands 'custom-type))
         (value '((pi :install nil :upgrade my-custom-upgrade)))
         rendered round-trip)
    (should (string-search "'((claude-code" doc))
    (should-not (string-search "’((claude-code" doc))
    (with-temp-buffer
      (let ((widget (widget-create type :value value)))
        (setq rendered (buffer-substring-no-properties (point-min) (point-max))
              round-trip (widget-value widget))))
    (should (string-search "Disabled" rendered))
    (should (string-search "Interactive function symbol: my-custom-upgrade" rendered))
    (should-not (string-search "Interactive function symbol: nil" rendered))
    (should (equal round-trip value))))

(ert-deftest ai-code-test-upgrade-backend-falls-back-to-install-function ()
  "An available CLI without an upgrade should call the install function."
  (let* ((received-prefix nil)
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install ai-code-test--install-backend
                              :upgrade nil
                              :cli "test-cli")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli) "/usr/bin/test-cli"))
              ((symbol-function 'ai-code-test--install-backend)
               (lambda ()
                 (interactive)
                 (setq received-prefix current-prefix-arg)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-upgrade-backend '(4))
      (should (equal received-prefix '(4))))))

(ert-deftest ai-code-test-upgrade-backend-installs-when-cli-is-nil ()
  "A backend without CLI metadata should run its install command."
  (let* ((compiled-command nil)
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install "install command"
                              :upgrade nil
                              :cli nil)))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli)
                 (ert-fail "Should not check a nil CLI")))
              ((symbol-function 'compile)
               (lambda (command)
                 (setq compiled-command command)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-upgrade-backend)
      (should (equal compiled-command "install command")))))

(ert-deftest ai-code-test-upgrade-backend-errors-without-missing-cli-install ()
  "A missing CLI without an install command should signal an error."
  (let* ((compiled-command nil)
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install nil
                              :upgrade "upgrade command"
                              :cli "test-cli")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli) nil))
              ((symbol-function 'compile)
               (lambda (command)
                 (setq compiled-command command)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (should-error (ai-code-upgrade-backend) :type 'user-error)
      (should-not compiled-command))))

(ert-deftest ai-code-test-upgrade-backend-errors-without-any-command ()
  "A backend without install or upgrade commands should explain both keys."
  (let* ((ai-code-backends '((test-backend
                              :label "Test Backend"
                              :install nil
                              :upgrade nil
                              :cli "test-cli")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cli) "/usr/bin/test-cli")))
      (let ((error-data (should-error (ai-code-upgrade-backend)
                                      :type 'user-error)))
        (should (string-match-p ":install"
                                (error-message-string error-data)))
        (should (string-match-p ":upgrade"
                                (error-message-string error-data)))))))

(ert-deftest ai-code-test-install-skills-with-string-command ()
  "Backend with :install-skills string runs it via compile."
  (let* ((compiled-cmd nil)
         (read-string-called nil)
         (ai-code-backends '((test-backend
                               :label "Test Backend"
                               :install-skills "npm install skills"
                               :cli "test")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "install"))
              ((symbol-function 'read-string)
               (lambda (&rest _args)
                 (setq read-string-called t)
                 "https://github.com/obra/superpowers"))
              ((symbol-function 'compile)
               (lambda (cmd) (setq compiled-cmd cmd)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-install-backend-skills)
      (should (string= compiled-cmd "npm install skills"))
      (should-not read-string-called))))

(ert-deftest ai-code-test-install-skills-with-function-symbol ()
  "Backend with :install-skills as function symbol calls that function."
  (let* ((fn-called nil)
         (ai-code-backends '((test-backend
                               :label "Test Backend"
                               :install-skills ai-code-test--install-skills-fn
                               :cli "test")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "install"))
              ((symbol-function 'ai-code-test--install-skills-fn)
               (lambda () (setq fn-called t)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-install-backend-skills)
      (should fn-called))))

(ert-deftest ai-code-test-install-skills-fallback-when-nil ()
  "Backend without :install-skills falls back to prompting AI via send-command."
  (let* ((sent-command nil)
         (prompted-url nil)
         (ai-code-backends '((test-backend
                               :label "Test Backend"
                               :cli "test")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "install"))
              ((symbol-function 'read-string)
               (lambda (_prompt &optional _initial _history _default &rest _rest)
                 (setq prompted-url t)
                 "https://github.com/obra/superpowers"))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (cmd) (setq sent-command cmd)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-install-backend-skills)
      (should prompted-url)
      (should (stringp sent-command))
      (should (string-match-p "superpowers" sent-command))
      (should (string-match-p "README" sent-command)))))

(ert-deftest ai-code-test-uninstall-skills-fallback-prompts-for-url-and-sends-command ()
  "Uninstall should prompt for a repo URL and send an uninstall prompt."
  (let* ((sent-command nil)
         (prompted-url nil)
         (ai-code-backends '((test-backend
                               :label "Test Backend"
                               :install-skills "npm install skills"
                               :cli "test")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "uninstall"))
              ((symbol-function 'read-string)
               (lambda (_prompt &optional _initial _history _default &rest _rest)
                 (setq prompted-url t)
                 "https://github.com/obra/superpowers"))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (cmd) (setq sent-command cmd)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-install-backend-skills)
      (should prompted-url)
      (should (stringp sent-command))
      (should (string-match-p "superpowers" sent-command))
      (should (string-match-p "uninstall" sent-command)))))

(ert-deftest ai-code-test-install-backend-skills-docstring-covers-uninstall ()
  "Docstring should describe install and uninstall behavior."
  (let ((doc (documentation #'ai-code-install-backend-skills)))
    (should (string-match-p "Install or uninstall skills" doc))
    (should (string-match-p "install-skills property" doc))
    (should (string-match-p "uninstall" doc))))

(ert-deftest ai-code-test-manage-backend-skills-fallback-errors-on-invalid-action ()
  "Fallback helper should reject invalid backend skills actions."
  (cl-letf (((symbol-function 'read-string)
             (lambda (&rest _args)
               "https://github.com/obra/superpowers"))
            ((symbol-function 'ai-code-cli-send-command)
             (lambda (_cmd)
               (ert-fail "invalid action should error before sending a command"))))
    (should-error (ai-code--manage-backend-skills-fallback "Test Backend" 'remove)
                  :type 'user-error)))

(ert-deftest ai-code-test-select-backend-shows-onboarding-hint ()
  "Explicit backend selection should show the onboarding next-step hint."
  (let* ((hint-called nil)
         (saved-start ai-code--cli-start-fn)
         (saved-switch ai-code--cli-switch-fn)
         (saved-send ai-code--cli-send-fn)
         (saved-resume ai-code--cli-resume-fn)
         (saved-backend ai-code-selected-backend)
         (saved-cli (and (boundp 'ai-code-cli) ai-code-cli))
         (ai-code-backends '((test-backend
                              :label "Test Backend"
                              :start ignore
                              :switch ignore
                              :send ignore
                              :resume nil
                              :cli "test"))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Test Backend"))
              ((symbol-function 'ai-code-onboarding-show-backend-switch-hint)
               (lambda ()
                 (setq hint-called t)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (unwind-protect
          (progn
            (ai-code-select-backend)
            (should hint-called))
        (setq ai-code--cli-start-fn saved-start
              ai-code--cli-switch-fn saved-switch
              ai-code--cli-send-fn saved-send
              ai-code--cli-resume-fn saved-resume
              ai-code-selected-backend saved-backend
              ai-code-cli saved-cli)))))

(ert-deftest ai-code-test-install-skills-no-backend-errors ()
  "Missing backend signals user-error."
  (let ((ai-code-selected-backend 'nonexistent-backend)
        (ai-code-backends nil))
    (should-error (ai-code-install-backend-skills)
                  :type 'user-error)))

(ert-deftest ai-code-test-claude-code-install-skills-sends-prompt ()
  "Claude Code install-skills function prompts for URL and sends a Claude-specific prompt."
  (let* ((sent-command nil)
         (prompted-url nil))
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt &optional _initial _history _default &rest _rest)
                 (setq prompted-url t)
                 "https://github.com/obra/superpowers"))
              ((symbol-function 'ai-code-cli-send-command)
               (lambda (cmd) (setq sent-command cmd)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-claude-code-install-skills)
      (should prompted-url)
      (should (stringp sent-command))
      (should (string-match-p "superpowers" sent-command))
      (should (string-match-p "skill" sent-command)))))

(ert-deftest ai-code-test-install-skills-errors-on-non-callable-symbol ()
  "Backend with :install-skills as undefined symbol signals user-error."
  (let* ((ai-code-backends '((test-backend
                               :label "Test Backend"
                               :install-skills ai-code-test-nonexistent-install-fn
                               :cli "test")))
         (ai-code-selected-backend 'test-backend))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "install")))
      (should-error (ai-code-install-backend-skills)
                    :type 'user-error))))

(ert-deftest ai-code-test-claude-code-backend-has-install-skills ()
  "Claude Code backend spec should use the generic skills fallback."
  (let ((spec (ai-code--backend-spec 'claude-code)))
    (should spec)
    (should-not (plist-get (cdr spec) :install-skills))))

(defmacro ai-code-test--with-backends-history (content &rest body)
  "Evaluate BODY with a temporary backend history file containing CONTENT."
  (declare (indent 1) (debug t))
  `(let* ((ai-code--repo-backend-alist nil)
          (history-content ,content)
          (temp-file (make-temp-file "ai-code-backends-history-"))
          (ai-code-backends-history-file temp-file))
     (unwind-protect
         (progn
           (when history-content
             (with-temp-file temp-file
               (insert history-content)))
           ,@body)
       (when (file-exists-p temp-file)
         (delete-file temp-file)))))

(ert-deftest test-ai-code-backends--select-backend-orders-by-mru ()
  "Backend selection should display and persist MRU order."
  (ai-code-test--with-backends-history
      (prin1-to-string '(backend-c backend-b))
    (let* ((ai-code-backends
            '((backend-a :label "Backend A" :start ignore :switch ignore :send ignore)
              (backend-b :label "Backend B" :start ignore :switch ignore :send ignore)
              (backend-c :label "Backend C" :start ignore :switch ignore :send ignore)))
           (ai-code-selected-backend 'backend-a)
           (captured-candidates nil)
           (captured-metadata nil)
           (captured-extra-properties nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _args)
                   (setq captured-candidates (all-completions "" collection)
                         captured-metadata (completion-metadata "" collection nil)
                         captured-extra-properties completion-extra-properties)
                   "Backend B"))
                ((symbol-function 'ai-code-onboarding-show-backend-switch-hint) #'ignore)
                ((symbol-function 'message) #'ignore))
        (ai-code-select-backend)
        (should (eq ai-code-selected-backend 'backend-b))
        (should (equal captured-candidates
                       '("Backend A" "Backend C" "Backend B")))
        (should (eq (completion-metadata-get
                     captured-metadata 'display-sort-function)
                    #'identity))
        (should (eq (completion-metadata-get
                     captured-metadata 'cycle-sort-function)
                    #'identity))
        (should (eq (plist-get captured-extra-properties
                               :display-sort-function)
                    #'identity))
        (should (eq (plist-get captured-extra-properties
                               :cycle-sort-function)
                    #'identity))
        (with-temp-buffer
          (insert-file-contents temp-file)
          (should (equal (read (current-buffer))
                         '(backend-b backend-c))))))))

(ert-deftest test-ai-code-backends--load-history-deletes-corrupt-file ()
  "Invalid Lisp should be discarded with its backend history file."
  (ai-code-test--with-backends-history "(invalid-lisp"
    (should (file-exists-p temp-file))
    (should-not (ai-code--load-backends-history))
    (should-not (file-exists-p temp-file))))

(ert-deftest test-ai-code-backends--load-history-deletes-malformed-value ()
  "A readable non-list should be discarded with its history file."
  (ai-code-test--with-backends-history "backend-b"
    (should (file-exists-p temp-file))
    (should-not (ai-code--load-backends-history))
    (should-not (file-exists-p temp-file))))

(ert-deftest test-ai-code-backends--load-history-deletes-trailing-data ()
  "Trailing non-whitespace data should invalidate the history file."
  (ai-code-test--with-backends-history "(backend-c backend-b) trailing-data"
    (should-not (ai-code--load-backends-history))
    (should-not (file-exists-p temp-file))))

(ert-deftest test-ai-code-backends--load-history-deletes-empty-file ()
  "An empty backend history file should be discarded."
  (ai-code-test--with-backends-history nil
    (should-not (ai-code--load-backends-history))
    (should-not (file-exists-p temp-file))))

(ert-deftest test-ai-code-backends--load-history-deduplicates-backends ()
  "Duplicate backend keys should keep only their first MRU position."
  (ai-code-test--with-backends-history
      (prin1-to-string '(backend-c backend-c backend-b backend-c))
    (should (equal (ai-code--load-backends-history)
                   '(backend-c backend-b)))))

(ert-deftest test-ai-code-backends--completion-table-preserves-order ()
  "Backend completion metadata should preserve collection order."
  (let* ((candidates '("Backend A" "Backend C" "Backend B"))
         (table (ai-code--backend-completion-table candidates))
         (metadata (completion-metadata "" table nil))
         (sort-function
          (completion-metadata-get metadata 'display-sort-function)))
    (should (eq sort-function #'identity))
    (should (eq (completion-metadata-get metadata 'cycle-sort-function)
                #'identity))
    (should (equal (funcall sort-function (all-completions "" table))
                   candidates))))

(ert-deftest test-ai-code-backends--select-backend-disables-frontend-sorting ()
  "Backend selection should disable optional frontend-specific sorting."
  (ai-code-test--with-backends-history
      (prin1-to-string '(backend-c backend-b))
    (let* ((ai-code-backends
            '((backend-a :label "Backend A" :start ignore :switch ignore :send ignore)
              (backend-b :label "Backend B" :start ignore :switch ignore :send ignore)
              (backend-c :label "Backend C" :start ignore :switch ignore :send ignore)))
           (ai-code-selected-backend 'backend-a)
           (ivy-sort-functions-alist '((t . string-lessp)))
           (helm-completion-styles-alist
            '((ai-code-select-backend . helm-fuzzy)))
           (vertico-sort-override-function #'reverse)
           captured-helm-style
           captured-ivy-sort
           captured-vertico-override)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt _collection &rest _args)
                   (setq captured-helm-style
                         (cdr (assq 'ai-code-select-backend
                                    helm-completion-styles-alist))
                         captured-ivy-sort
                         (cdr (assq 'ai-code-select-backend
                                    ivy-sort-functions-alist))
                         captured-vertico-override
                         vertico-sort-override-function)
                   "Backend B"))
                ((symbol-function 'ai-code-onboarding-show-backend-switch-hint) #'ignore)
                ((symbol-function 'message) #'ignore))
        (ai-code-select-backend)
        (should (eq captured-helm-style 'emacs))
        (should-not captured-ivy-sort)
        (should-not captured-vertico-override)))))

(ert-deftest test-ai-code-backends--select-backend-keeps-partial-history ()
  "Partial or stale history should leave every backend selectable."
  (ai-code-test--with-backends-history
      (prin1-to-string '(backend-b invalid-backend-key))
    (let* ((ai-code-backends
            '((backend-a :label "Backend A" :start ignore :switch ignore :send ignore)
              (backend-b :label "Backend B" :start ignore :switch ignore :send ignore)
              (backend-c :label "Backend C" :start ignore :switch ignore :send ignore)))
           (ai-code-selected-backend 'backend-a)
           captured-candidates)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _args)
                   (setq captured-candidates (all-completions "" collection))
                   "Backend C"))
                ((symbol-function 'ai-code-onboarding-show-backend-switch-hint) #'ignore)
                ((symbol-function 'message) #'ignore))
        (ai-code-select-backend)
        (should (eq ai-code-selected-backend 'backend-c))
        (should (equal captured-candidates
                       '("Backend A" "Backend B" "Backend C")))))))

(defmacro ai-code-test--with-session-backends (&rest body)
  "Evaluate BODY with isolated backends and recorded launch calls."
  (declare (indent 0) (debug t))
  `(ai-code-test--with-backends-history
       (prin1-to-string '(backend-c backend-b))
     (let ((ai-code-select-agent-on-start-or-resume t)
           (ai-code-backends
            '((backend-a :label "Backend A"
                         :start ai-code-test-session-start-a
                         :switch ignore :send ignore :resume nil :cli "a")
              (backend-b :label "Backend B"
                         :start ai-code-test-session-start-b
                         :switch ignore :send ignore
                         :resume ai-code-test-session-resume-b :cli "b")
              (backend-c :label "Backend C"
                         :start ignore :switch ignore :send ignore
                         :resume ignore :cli "c")))
           (ai-code-selected-backend 'backend-a)
           (ai-code--cli-start-fn ai-code--cli-start-fn)
           (ai-code--cli-resume-fn ai-code--cli-resume-fn)
           (ai-code--cli-switch-fn ai-code--cli-switch-fn)
           (ai-code--cli-send-fn ai-code--cli-send-fn)
           (ai-code-cli nil)
           launch-calls)
       (cl-letf (((symbol-function 'ai-code--current-git-root)
                  (lambda () "/workspace-a/"))
                 ((symbol-function 'ai-code-test-session-start-a)
                  (lambda (&optional arg)
                    (interactive "P")
                    (push (list 'start-a arg) launch-calls)))
                 ((symbol-function 'ai-code-test-session-start-b)
                  (lambda (&optional arg)
                    (interactive "P")
                    (push (list 'start-b arg) launch-calls)))
                 ((symbol-function 'ai-code-test-session-resume-b)
                  (lambda (&optional arg)
                    (interactive "P")
                    (push (list 'resume-b arg) launch-calls)))
                 ((symbol-function 'message) #'ignore))
         (ai-code--apply-backend 'backend-a)
         (ai-code--remember-repo-backend "/workspace-a/" 'backend-a)
         (ai-code--remember-repo-backend "/workspace-b/" 'backend-c)
         ,@body))))

(ert-deftest test-ai-code-backends--interactive-start-selects-agent ()
  "Start offers workspace and MRU choices, then dispatches to the selected agent."
  (ai-code-test--with-session-backends
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection _predicate require-match
                               _initial-input _history default)
                 (should (equal prompt "Start AI session with agent: "))
                 (should require-match)
                 (should (equal default "Backend A"))
                 (should (equal (all-completions "" collection)
                                '("Backend A" "Backend C" "Backend B")))
                 "Backend B")))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'ai-code-cli-start)))
    (should (equal launch-calls '((start-b (4)))))
    (should (eq ai-code-selected-backend 'backend-b))
    (should (eq (ai-code--repo-backend-for-root "/workspace-a/") 'backend-b))
    (should (eq (ai-code--repo-backend-for-root "/workspace-b/") 'backend-c))
    (should (equal (ai-code--load-backends-history) '(backend-b backend-c)))))

(ert-deftest test-ai-code-backends--interactive-resume-selects-supported-agent ()
  "Resume excludes unsupported backends and preserves the prefix argument."
  (ai-code-test--with-session-backends
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection _predicate require-match
                               _initial-input _history default)
                 (should (equal prompt "Resume AI session with agent: "))
                 (should require-match)
                 (should (equal default "Backend C"))
                 (should (equal (all-completions "" collection)
                                '("Backend C" "Backend B")))
                 "Backend B")))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'ai-code-cli-resume)))
    (should (equal launch-calls '((resume-b (4)))))
    (should (eq (ai-code--repo-backend-for-root "/workspace-a/") 'backend-b))))

(ert-deftest test-ai-code-backends--interactive-launch-with-picker-disabled ()
  "The default behavior uses the workspace backend with no extra prompt."
  (ai-code-test--with-session-backends
    (let ((ai-code-select-agent-on-start-or-resume nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) (ert-fail "Unexpected agent picker"))))
        ;; Even if another workspace's backend is active, use this workspace.
        (ai-code--apply-backend 'backend-b)
        (let ((current-prefix-arg nil))
          (call-interactively #'ai-code-cli-start))
        (ai-code-set-backend 'backend-b)
        (let ((current-prefix-arg '(4)))
          (call-interactively #'ai-code-cli-resume))))
    (should (equal launch-calls '((resume-b (4)) (start-a nil))))))

(ert-deftest test-ai-code-backends--noninteractive-launch-skips-picker ()
  "Programmatic callers keep using the effective backend even when opted in."
  (ai-code-test--with-session-backends
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) (ert-fail "Unexpected agent picker"))))
      (ai-code-cli-start '(4))
      (ai-code-set-backend 'backend-b)
      (ai-code-cli-resume '(4))
      (let ((current-prefix-arg nil))
        (ai-code-cli-start-or-resume)))
    (should (equal launch-calls
                   '((start-b nil) (resume-b (4)) (start-a (4)))))))

(ert-deftest test-ai-code-backends--cancel-launch-picker-keeps-backend ()
  "Quitting Start or Resume's agent picker leaves launch and backend state alone."
  (ai-code-test--with-session-backends
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) (signal 'quit nil))))
      (dolist (command '(ai-code-cli-start ai-code-cli-resume))
        (should (condition-case nil
                    (progn (call-interactively command) nil)
                  (quit t)))))
    (should-not launch-calls)
    (should (eq ai-code-selected-backend 'backend-a))
    (should (eq (ai-code--repo-backend-for-root "/workspace-a/") 'backend-a))
    (should (equal (ai-code--load-backends-history) '(backend-c backend-b)))))

(ert-deftest test-ai-code-backends--resume-with-no-supported-backends ()
  "Resume explains when no registered agent supports it."
  (ai-code-test--with-session-backends
    (let ((ai-code-backends (list (car ai-code-backends))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) (ert-fail "No candidates to choose"))))
        (should-error (call-interactively #'ai-code-cli-resume)
                      :type 'user-error)))
    (should-not launch-calls)
    (should (eq ai-code-selected-backend 'backend-a))))

(provide 'test_ai-code-backends)

;;; test_ai-code-backends.el ends here
