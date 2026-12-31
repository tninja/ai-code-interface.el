;;; test_ai-code.el --- Tests for ai-code.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code.el behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)

(defun ai-code-test--maybe-prefer-packaged-transient ()
  "Prefer the newest packaged Transient when one is installed."
  (let* ((pattern (expand-file-name "transient-*" package-user-dir))
         (candidates (sort (cl-remove-if-not #'file-directory-p
                                             (file-expand-wildcards pattern))
                           #'version<))
         (latest (car (last candidates))))
    (when latest
      (add-to-list 'load-path latest))))

(ai-code-test--maybe-prefer-packaged-transient)

(require 'transient)

(unless (fboundp 'transient-define-group)
  (error "AI Code tests require transient-define-group; please install transient >= 0.9.0"))

(require 'ai-code)

(ert-deftest ai-code-test-require-ai-code-loads-harness-module ()
  "Test that loading `ai-code` also loads the harness module."
  (should (featurep 'ai-code-harness)))

(ert-deftest ai-code-test-select-terminal-updates-terminal-backend-and-syncs-reflow-advice ()
  "Test that selecting a terminal backend updates infra state."
  (let ((ai-code-backends-infra-terminal-backend 'eat)
        sync-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &optional _predicate require-match
                               _initial-input _hist def &rest _args)
                 (should (equal prompt "Select terminal: "))
                 (should require-match)
                 (should (equal collection '("eat" "ghostel" "vterm" "mistty")))
                 (should (equal def "eat"))
                 "ghostel"))
              ((symbol-function 'ai-code-backends-infra--sync-reflow-filter-advice)
               (lambda ()
                 (setq sync-called t)))
              ((symbol-function 'message)
               (lambda (&rest _args) nil)))
      (ai-code-select-terminal)
      (should (eq ai-code-backends-infra-terminal-backend 'ghostel))
      (should sync-called))))

(ert-deftest ai-code-test-debug-emacs-runtime-uses-global-eval-flag-in-prompt ()
  "Debug Emacs runtime should describe the global eval flag state."
  (let (description-prompt
        confirm-read-args
        message-text
        sent-prompt)
    (let ((ai-code-mcp-debug-tools-enabled t)
          (ai-code-mcp-debug-tools-enable-eval-elisp t))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _args)
                   (ert-fail "Should not ask whether eval_elisp is allowed.")))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq message-text (apply #'format format-string args))))
                ((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional _initial-input _candidate-list)
                   (should (string-match-p "Describe the Emacs runtime issue" prompt))
                   (setq description-prompt prompt)
                   "C-c x runs the wrong interactive command"))
                ((symbol-function 'read-string)
                 (lambda (prompt &optional initial-input &rest _args)
                   (setq confirm-read-args (list prompt initial-input))
                   initial-input))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt)
                   (setq sent-prompt prompt))))
        (ai-code-debug-emacs-runtime)))
    (should (string-match-p "interactive function or a key binding"
                            description-prompt))
    (should (equal (car confirm-read-args)
                   "Confirm and edit Emacs runtime debug prompt: "))
    (should (string-match-p "Use the Emacs MCP tools available in this session"
                            (cadr confirm-read-args)))
    (should (string-match-p "eval_elisp is enabled" message-text))
    (should (string-match-p "Emacs can use it for debugging" message-text))
    (should (string-match-p "eval_elisp is enabled in your Emacs MCP config\\."
                            (cadr confirm-read-args)))
    (should-not (string-match-p "allowed for this debugging run"
                                (cadr confirm-read-args)))
    (should (string-match-p "C-c x runs the wrong interactive command"
                            sent-prompt))))

(ert-deftest ai-code-test-debug-emacs-runtime-warns-when-global-eval-flag-is-off ()
  "Debug Emacs runtime should recommend enabling the global eval flag."
  (let ((ai-code-mcp-debug-tools-enabled t)
        (ai-code-mcp-debug-tools-enable-eval-elisp nil)
        confirm-read-args
        description-prompt
        message-text
        sent-prompt)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _args)
                 (ert-fail "Should not ask whether eval_elisp is allowed.")))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq message-text (apply #'format format-string args))))
              ((symbol-function 'ai-code-read-string)
               (lambda (prompt &optional _initial-input _candidate-list)
                 (should (string-match-p "Describe the Emacs runtime issue" prompt))
                 (setq description-prompt prompt)
                 "M-x foo fails"))
              ((symbol-function 'read-string)
               (lambda (prompt &optional initial-input &rest _args)
                 (setq confirm-read-args (list prompt initial-input))
                 initial-input))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq sent-prompt prompt))))
      (ai-code-debug-emacs-runtime))
    (should (string-match-p "Describe the Emacs runtime issue"
                            description-prompt))
    (should (string-match-p "eval_elisp is disabled" message-text))
    (should (string-match-p "better to turn it on" message-text))
    (should (string-match-p "improve debugging capability" message-text))
    (should (string-match-p
             "eval_elisp is disabled in your Emacs MCP config"
             (cadr confirm-read-args)))
    (should (string-match-p "M-x foo fails" sent-prompt))))

(ert-deftest ai-code-test-debug-emacs-runtime-always-allows-enabled-eval ()
  "Debug Emacs runtime should not mention per-run eval consent."
  (let (confirm-read-args)
    (let ((ai-code-mcp-debug-tools-enabled t)
          (ai-code-mcp-debug-tools-enable-eval-elisp t))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _args)
                   (ert-fail "Should not ask whether eval_elisp is allowed.")))
                ((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional _initial-input _candidate-list)
                   (should (string-match-p "Describe the Emacs runtime issue" prompt))
                   "C-c x runs the wrong interactive command"))
                ((symbol-function 'read-string)
                 (lambda (prompt &optional initial-input &rest _args)
                   (setq confirm-read-args (list prompt initial-input))
                   initial-input))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _args) nil)))
        (ai-code-debug-emacs-runtime)))
    (should (string-match-p
             "eval_elisp is enabled in your Emacs MCP config\\."
             (cadr confirm-read-args)))
    (should-not (string-match-p
                 "debugging run"
                 (cadr confirm-read-args)))))

(ert-deftest ai-code-test-debug-emacs-runtime-includes-selected-region-context ()
  "Debug Emacs runtime should include the active region in the prompt."
  (let ((ai-code-mcp-debug-tools-enabled t)
        (ai-code-mcp-debug-tools-enable-eval-elisp t)
        confirm-read-args
        sent-prompt)
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) nil))
              ((symbol-function 'use-region-p)
               (lambda () t))
              ((symbol-function 'region-beginning)
               (lambda () 10))
              ((symbol-function 'region-end)
               (lambda () 42))
              ((symbol-function 'buffer-substring-no-properties)
               (lambda (beg end)
                 (should (= beg 10))
                 (should (= end 42))
                 "(global-set-key (kbd \"C-c x\") #'wrong-command)"))
              ((symbol-function 'ai-code--get-region-location-info)
               (lambda (beg end)
                 (should (= beg 10))
                 (should (= end 42))
                 "ai-code.el#L10-L11"))
              ((symbol-function 'ai-code--scope-context-for-region)
               (lambda (beg end)
                 (should (= beg 10))
                 (should (= end 42))
                 nil))
              ((symbol-function 'ai-code-read-string)
               (lambda (prompt &optional _initial-input _candidate-list)
                 (should (string-match-p "Describe the Emacs runtime issue" prompt))
                 "C-c x runs the wrong interactive command"))
              ((symbol-function 'read-string)
               (lambda (prompt &optional initial-input &rest _args)
                 (setq confirm-read-args (list prompt initial-input))
                 initial-input))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq sent-prompt prompt))))
      (ai-code-debug-emacs-runtime))
    (should (string-match-p "Selected region:" (cadr confirm-read-args)))
    (should (string-match-p "ai-code.el#L10-L11" (cadr confirm-read-args)))
    (should (string-match-p
             (regexp-quote "(global-set-key (kbd \"C-c x\") #'wrong-command)")
             (cadr confirm-read-args)))
    (should (equal sent-prompt (cadr confirm-read-args)))))

(ert-deftest ai-code-test-debug-emacs-runtime-includes-context-levels ()
  "Debug Emacs runtime should include file, function, region, clipboard, and stored context."
  (let ((ai-code-mcp-debug-tools-enabled t)
        (ai-code-mcp-debug-tools-enable-eval-elisp t)
        (current-prefix-arg '(4))
        confirm-read-args
        sent-prompt)
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) nil))
              ((symbol-function 'use-region-p)
               (lambda () t))
              ((symbol-function 'region-beginning)
               (lambda () 10))
              ((symbol-function 'region-end)
               (lambda () 42))
              ((symbol-function 'buffer-substring-no-properties)
               (lambda (_beg _end)
                 "(define-key test-map (kbd \"C-c x\") #'broken-command)"))
              ((symbol-function 'ai-code--get-region-location-info)
               (lambda (_beg _end)
                 "ai-code.el#L10-L11"))
              ((symbol-function 'ai-code--scope-context-for-region)
               (lambda (beg end)
                 (should (= beg 10))
                 (should (= end 42))
                 (list :function-name "ai-code-test-command"
                       :class-name "RuntimeDebugger"
                       :class-header "class RuntimeDebugger:"
                       :function-header "(defun ai-code-test-command ()"
                       :range (cons (point-min) (point-max)))))
              ((symbol-function 'ai-code--get-context-files-string)
               (lambda () "\nFiles:\n/tmp/project/ai-code.el\n/tmp/project/ai-code-discussion.el"))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () "\nStored repository context:\n  - ai-code.el#ai-code-test-command"))
              ((symbol-function 'ai-code--get-clipboard-text)
               (lambda () "Debugger entered--Lisp error: (void-function broken-command)"))
              ((symbol-function 'ai-code-read-string)
               (lambda (prompt &optional _initial-input _candidate-list)
                 (should (string-match-p "Describe the Emacs runtime issue" prompt))
                 "C-c x fails at runtime"))
              ((symbol-function 'read-string)
               (lambda (prompt &optional initial-input &rest _args)
                 (setq confirm-read-args (list prompt initial-input))
                 initial-input))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq sent-prompt prompt))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/project/ai-code.el")
        (ai-code-debug-emacs-runtime)))
    (should (string-match-p "Current file: /tmp/project/ai-code\\.el"
                            (cadr confirm-read-args)))
    (should (string-match-p "Function: ai-code-test-command"
                            (cadr confirm-read-args)))
    (should (string-match-p "Class definition: class RuntimeDebugger:"
                            (cadr confirm-read-args)))
    (should (string-match-p "Function definition: (defun ai-code-test-command ()"
                            (cadr confirm-read-args)))
    (should (string-match-p "Selected region:" (cadr confirm-read-args)))
    (should (string-match-p "ai-code.el#L10-L11" (cadr confirm-read-args)))
    (should (string-match-p "Clipboard context:" (cadr confirm-read-args)))
    (should (string-match-p "void-function broken-command"
                            (cadr confirm-read-args)))
    (should (string-match-p "Files:\n/tmp/project/ai-code\\.el\n/tmp/project/ai-code-discussion\\.el"
                            (cadr confirm-read-args)))
    (should (string-match-p "Stored repository context:"
                            (cadr confirm-read-args)))
    (should (equal sent-prompt (cadr confirm-read-args)))))

(ert-deftest ai-code-test-debug-emacs-runtime-removes-stale-done-comment ()
  "The source should not keep the stale DONE note for the runtime debug menu item."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "ai-code.el" default-directory))
    (should-not
     (search-forward ";; DONE: add a menu item: Debug your emacs runtime." nil t))))

(ert-deftest ai-code-test-menu-p-opens-prompt-history ()
  "Test that p remains the top-level prompt history binding."
  (should-error
   (transient-get-suffix 'ai-code--menu-ai-cli-session "p")
   :type 'error)
  (let ((suffix (transient-get-suffix 'ai-code--menu-other-tools "p")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-open-prompt-file))))

(ert-deftest ai-code-test-menu-ai-cli-session-includes-select-terminal-entry ()
  "Test that the AI CLI session menu exposes terminal backend selection."
  (let ((suffix (transient-get-suffix 'ai-code--menu-ai-cli-session "l")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-select-terminal))))

(ert-deftest ai-code-test-menu-actions-with-context-removes-derive-ddd-context-entry ()
  "Test that the actions menu no longer exposes a dedicated DDD derivation item."
  (should-error (transient-get-suffix 'ai-code--menu-actions-with-context "o")
                :type 'error))

(ert-deftest ai-code-test-menu-merges-copy-context-into-context-action ()
  "Test that context copying stays under @ when k is reused for task files."
  (let ((context-suffix
         (transient-get-suffix 'ai-code--menu-actions-with-context "@"))
        (task-suffix
         (transient-get-suffix 'ai-code--menu-actions-with-context "k")))
    (should context-suffix)
    (should (eq (plist-get (cdr context-suffix) :command)
                'ai-code-context-action))
    (should task-suffix)
    (should (eq (plist-get (cdr task-suffix) :command)
                'ai-code-task-file-action))))

(ert-deftest test-ai-code--menu-actions-with-context-opens-insert-menu ()
  "Test that the actions menu opens the independent Insert menu."
  (let ((suffix (transient-get-suffix 'ai-code--menu-actions-with-context "I")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-insert-menu))))

(defun ai-code-test--call-with-menu-state (prefix function)
  "Call FUNCTION with PREFIX's initialized suffixes and keymap."
  (let* ((transient--prefix (transient--init-prefix prefix nil))
         (layout (transient--init-suffixes prefix))
         (transient--suffixes (transient--flatten-suffixes layout)))
    (funcall function transient--suffixes
             (transient--make-transient-map))))

(ert-deftest test-ai-code--rename-label-menu-entry-requires-current-session ()
  "Enable the label rename key only in a registered session buffer."
  (let ((ai-code-session--sessions (make-hash-table :test 'equal)))
    (cl-flet ((rename-active-p
                (prefix)
                (ai-code-test--call-with-menu-state
                 prefix
                 (lambda (suffixes map)
                   (and (eq (lookup-key map (kbd "L")) 'ai-code-session-rename-label)
                        (seq-some
                         (lambda (item)
                           (and (eq (oref item command) 'ai-code-session-rename-label)
                                (not (and (slot-exists-p item 'inactive)
                                          (oref item inactive)))))
                         suffixes))))))
      (with-temp-buffer
        (dolist (prefix '(ai-code-menu-default ai-code-menu-2-columns))
          (should-not (rename-active-p prefix)))
        (ai-code-session-register :buffer (current-buffer) :backend "codex")
        (dolist (prefix '(ai-code-menu-default ai-code-menu-2-columns))
          (should (rename-active-p prefix)))))))

(ert-deftest test-ai-code--insert-menu-entry-remains-active-without-destination ()
  "The top-level Insert entry should remain visible and active."
  (dolist (prefix '(ai-code-menu-default ai-code-menu-2-columns))
    (pcase-let
        ((`(,inapt ,binding ,pre-command)
          (ai-code-test--call-with-menu-state
           prefix
           (lambda (suffixes map)
             (let ((suffix
                    (seq-find
                     (lambda (item)
                       (eq (oref item command) 'ai-code-insert-menu))
                     suffixes)))
               (list
                (and suffix (oref suffix inapt))
                (lookup-key map (kbd "I"))
                (lookup-key (transient--make-predicate-map)
                            [ai-code-insert-menu])))))))
      (should (eq binding 'ai-code-insert-menu))
      (should-not inapt)
      (should-not (eq pre-command 'transient--do-warn-inapt)))))

(ert-deftest test-ai-code--insert-menu-checks-session-before-setup ()
  "Pressing Insert should check session availability before menu setup."
  (let (calls)
    (cl-letf (((symbol-function 'ai-code-send-prepare-menu)
               (lambda () (push 'prepare calls)))
              ((symbol-function 'transient-setup)
               (lambda (&rest _arguments) (push 'setup calls))))
      (call-interactively #'ai-code-insert-menu)
      (should (equal (nreverse calls) '(prepare setup))))))

(ert-deftest test-ai-code--insert-menu-includes-all-send-variants ()
  "Test that the independent Insert menu exposes every send variant."
  (dolist (entry '("f" "F" "c" "o" "r" "R" "d" "D"
                   "s" "S" "i" "I"))
    (should (transient-get-suffix 'ai-code-insert-menu entry))))

(defun ai-code-test--active-insert-menu-keys ()
  "Return active Insert suffix keys, excluding common Transient commands."
  (ai-code-test--call-with-menu-state
   'ai-code-insert-menu
   (lambda (suffixes _map)
     (sort
      (seq-filter
       (lambda (key)
         (member key '("f" "F" "c" "o" "r" "R" "d" "D"
                       "s" "S" "i" "I")))
       (mapcar (lambda (suffix) (oref suffix key)) suffixes))
      #'string<))))

(ert-deftest test-ai-code--insert-menu-filters-destination-and-region-commands ()
  "The active Insert keymap should expose only usable commands."
  (dolist (case '((nil nil ("D" "F" "I" "S"))
                  (nil t ("D" "F" "I" "R" "S"))
                  (t nil ("D" "F" "I" "S" "c" "d" "f" "i" "o" "s"))
                  (t t ("D" "F" "I" "R" "S" "c" "d" "f" "i" "o" "r" "s"))))
    (pcase-let ((`(,destination ,region ,expected) case))
      (cl-letf (((symbol-function 'ai-code-send--default-destination-p)
                 (lambda () destination))
                ((symbol-function 'ai-code-send--region-available-p)
                 (lambda () region)))
        (should (equal (ai-code-test--active-insert-menu-keys)
                       expected))))))

(ert-deftest test-ai-code--insert-menu-allows-targeting-other-project-session ()
  "A global session should enable only explicit targets without a default."
  (cl-letf (((symbol-function 'ai-code-send--default-destination-p)
             (lambda () nil))
            ((symbol-function 'ai-code-backends-infra-session-buffers)
             (lambda () '(other-project-session)))
            ((symbol-function 'ai-code-send--region-available-p)
             (lambda () nil)))
    (should (equal (ai-code-test--active-insert-menu-keys)
                   '("D" "F" "I" "S")))))

(ert-deftest ai-code-test-menu-ai-cli-session-includes-session-dashboard-entry ()
  "Test that the AI CLI session menu exposes the session dashboard."
  (let ((suffix (transient-get-suffix 'ai-code--menu-ai-cli-session "Z")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-cycle-session-dashboard))
    (should (eq (plist-get (cdr suffix) :description)
                'ai-code-session-dashboard-description))
    (should (eq (plist-get (cdr suffix) :transient) t))))

(ert-deftest ai-code-test-menu-ai-cli-session-resume-uses-checkpoint-wrapper ()
  "Test that Resume AI CLI routes through the checkpoint-aware wrapper."
  (let ((suffix (transient-get-suffix 'ai-code--menu-ai-cli-session "R")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-cli-resume-with-session-checkpoint))
    (should (equal (plist-get (cdr suffix) :description)
                   "Resume AI CLI (C-u: args)"))))

(ert-deftest ai-code-test-menu-agile-development-includes-debug-emacs-runtime-entry ()
  "Test that the Agile Development menu exposes Emacs runtime debugging."
  (let ((suffix (transient-get-suffix 'ai-code--menu-agile-development "j")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-debug-emacs-runtime))
    (should (equal (plist-get (cdr suffix) :description)
                   "Debug Emacs runtime"))))

(ert-deftest ai-code-test-menu-agile-development-labels-exception-as-investigation ()
  "Test that the Agile Development exception entry is investigation-first."
  (let ((suffix (transient-get-suffix 'ai-code--menu-agile-development "e")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-investigate-exception))
    (should (equal (plist-get (cdr suffix) :description)
                   "Investigate exception (C-u: clipboard)"))))

(ert-deftest ai-code-test-menu-agile-development-removes-flycheck-fix-entry ()
  "Test that Flycheck fixes no longer have a dedicated menu entry."
  (should-error (transient-get-suffix 'ai-code--menu-agile-development "f")
                :type 'error))

(ert-deftest ai-code-test-menu-other-tools-removes-architecture-guardrails-entry ()
  "Test that the Other Tools menu no longer exposes a dedicated guardrails item."
  (should-error (transient-get-suffix 'ai-code--menu-other-tools "A")
                :type 'error))

(ert-deftest ai-code-test-session-checkpoint-sends-fixed-checkpoint-prompt ()
  "Test that session checkpoint sends the expected fixed prompt."
  (let (inserted-prompt)
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial)
                 initial))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq inserted-prompt prompt))))
      (ai-code-session-checkpoint))
    (should
     (equal inserted-prompt
            "Please stop and output a CHECKPOINT:\n- Goal\n- Files changed\n- Current hypothesis\n- Tests/build result\n- Blockers\n- Recommended next action\nDo not continue editing after this checkpoint"))))

(ert-deftest ai-code-test-cli-resume-with-session-checkpoint-delegates-to-resume ()
  "Resume's wrapper preserves the interactive entry point and prefix argument."
  (let (resume-arg interactive-called)
    (cl-letf (((symbol-function 'ai-code-cli-resume)
               (lambda (&optional arg)
                 (interactive
                  (progn (setq interactive-called t)
                         (list current-prefix-arg)))
                 (setq resume-arg arg))))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'ai-code-cli-resume-with-session-checkpoint))
      (should interactive-called)
      (should (equal resume-arg '(4)))
      (setq interactive-called nil)
      (ai-code-cli-resume-with-session-checkpoint '(16))
      (should-not interactive-called)
      (should (equal resume-arg '(16))))))

(ert-deftest ai-code-test-menu-other-tools-removes-session-checkpoint-entry ()
  "Test that session checkpoint no longer owns a dedicated Other Tools key."
  (should-error (transient-get-suffix 'ai-code--menu-other-tools
                                      'ai-code-session-checkpoint)
                :type 'error))

(ert-deftest ai-code-test-handoff-or-checkpoint-dispatches-to-handoff-in-org-buffer ()
  "Test that Org buffers route the merged command to agent handoff."
  (let (handoff-arg checkpoint-called)
    (cl-letf (((symbol-function 'ai-code-agent-handoff)
               (lambda (&optional arg) (setq handoff-arg (list arg))))
              ((symbol-function 'ai-code-session-checkpoint)
               (lambda () (setq checkpoint-called t))))
      (with-temp-buffer
        (org-mode)
        (ai-code-agent-handoff-or-checkpoint '(4))))
    (should (equal handoff-arg '((4))))
    (should-not checkpoint-called)))

(ert-deftest ai-code-test-handoff-or-checkpoint-dispatches-to-checkpoint-in-session-buffer ()
  "Test that AI session buffers route the merged command to the checkpoint."
  (let ((buffer (get-buffer-create "*ai-code-test-backend[project]*"))
        handoff-called checkpoint-called)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-agent-handoff)
                   (lambda (&optional _arg) (setq handoff-called t)))
                  ((symbol-function 'ai-code-session-checkpoint)
                   (lambda () (setq checkpoint-called t))))
          (with-current-buffer buffer
            (ai-code-agent-handoff-or-checkpoint nil)))
      (kill-buffer buffer))
    (should checkpoint-called)
    (should-not handoff-called)))

(ert-deftest ai-code-test-handoff-or-checkpoint-asks-in-other-buffers ()
  "Test that other buffers ask which of the two commands to run."
  (let (prompted-collection handoff-arg)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _args)
                 (setq prompted-collection collection)
                 "Agent handoff"))
              ((symbol-function 'ai-code-agent-handoff)
               (lambda (&optional arg) (setq handoff-arg (list arg))))
              ((symbol-function 'ai-code-session-checkpoint)
               (lambda () (error "Checkpoint must not run for this choice"))))
      (with-temp-buffer
        (fundamental-mode)
        (ai-code-agent-handoff-or-checkpoint '(4))))
    (should (equal prompted-collection '("Agent handoff" "Session checkpoint")))
    (should (equal handoff-arg '((4))))))

(ert-deftest ai-code-test-handoff-or-checkpoint-honors-checkpoint-choice ()
  "Test that picking the checkpoint in other buffers runs the checkpoint."
  (let (checkpoint-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Session checkpoint"))
              ((symbol-function 'ai-code-agent-handoff)
               (lambda (&optional _arg) (error "Handoff must not run")))
              ((symbol-function 'ai-code-session-checkpoint)
               (lambda () (setq checkpoint-called t))))
      (with-temp-buffer
        (fundamental-mode)
        (ai-code-agent-handoff-or-checkpoint nil)))
    (should checkpoint-called)))

(ert-deftest ai-code-test-menu-other-tools-removes-merged-task-entries ()
  "Test that task actions merged into \"Task file action\" lost their own keys."
  (should-error (transient-get-suffix 'ai-code--menu-other-tools "K")
                :type 'error)
  (should-error (transient-get-suffix 'ai-code--menu-other-tools "V")
                :type 'error)
  (should-error (transient-get-suffix 'ai-code--menu-other-tools "H")
                :type 'error))

(ert-deftest ai-code-test-task-file-action-dispatches-each-choice ()
  "Test that every task file action choice runs its command interactively."
  (dolist (case '(("Create/Open task file" . ai-code-create-or-open-task-file)
                  ("Resume task briefing" . ai-code-task-resume)
                  ("Grow next step" . ai-code-grow-next-step)
                  ("Design" . ai-code-design-solution)
                  ("Implement the design" . ai-code-implement-design)
                  ("Verify branch / PR vs requirements"
                   . ai-code-verify-current-work)
                  ("Handoff / checkpoint"
                   . ai-code-agent-handoff-or-checkpoint)))
    (let (called)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) (car case)))
                ((symbol-function 'ai-code-create-or-open-task-file)
                 (lambda () (interactive)
                   (setq called 'ai-code-create-or-open-task-file)))
                ((symbol-function 'ai-code-task-resume)
                 (lambda () (interactive) (setq called 'ai-code-task-resume)))
                ((symbol-function 'ai-code-grow-next-step)
                 (lambda () (interactive) (setq called 'ai-code-grow-next-step)))
                ((symbol-function 'ai-code-design-solution)
                 (lambda () (interactive) (setq called 'ai-code-design-solution)))
                ((symbol-function 'ai-code-implement-design)
                 (lambda () (interactive) (setq called 'ai-code-implement-design)))
                ((symbol-function 'ai-code-verify-current-work)
                 (lambda () (interactive)
                   (setq called 'ai-code-verify-current-work)))
                ((symbol-function 'ai-code-agent-handoff-or-checkpoint)
                 (lambda (&optional _arg) (interactive "P")
                   (setq called 'ai-code-agent-handoff-or-checkpoint))))
        (ai-code-task-file-action))
      (should (eq called (cdr case))))))

(ert-deftest ai-code-test-task-file-action-generate-verification-document ()
  "Test that the verification document choice runs its command."
  (let (called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Generate deployment verification document"))
              ((symbol-function 'ai-code-verify-generate-deployment-document)
               (lambda () (interactive) (setq called t))))
      (ai-code-task-file-action))
    (should called)))

(ert-deftest ai-code-test-task-file-action-verifies-section-with-another-agent ()
  "Expose independent section verification as the last task action."
  (should (equal (car (last ai-code--task-file-action-choices))
                 '("Verify with a different agent" . ai-code-verify-org-section)))
  (let (called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Verify with a different agent"))
              ((symbol-function 'ai-code-verify-org-section)
               (lambda () (interactive) (setq called t))))
      (ai-code-task-file-action))
    (should called)))

(ert-deftest ai-code-test-task-file-action-forwards-prefix-arg ()
  "Test that the prefix argument reaches the selected command."
  (let (received)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Handoff / checkpoint"))
              ((symbol-function 'ai-code-agent-handoff-or-checkpoint)
               (lambda (&optional arg) (interactive "P")
                 (setq received arg))))
      (let ((current-prefix-arg '(4)))
        (ai-code-task-file-action)))
    (should (equal received '(4)))))

(ert-deftest ai-code-test-task-file-action-defaults-to-create-or-open ()
  "Require a match, preserve choice order, and default to creating/opening."
  (let (require-match default items sort-fn)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &optional _predicate match
                                _initial _history def &rest _)
                 (let ((metadata (completion-metadata "" collection nil)))
                   (setq require-match match
                         default def
                         items (all-completions "" collection)
                         sort-fn (completion-metadata-get
                                  metadata 'display-sort-function)))
                 "Create/Open task file"))
              ((symbol-function 'ai-code-create-or-open-task-file)
               (lambda () (interactive))))
      (ai-code-task-file-action))
    (should (eq require-match t))
    (should (eq sort-fn #'identity))
    (should (equal (car items) "Create/Open task file"))
    (should (equal default "Create/Open task file"))))

(ert-deftest test-task--resume-menu-entry ()
  "Expose the merged task file action on k in both layouts."
  (let ((entry (transient-get-suffix 'ai-code--menu-actions-with-context "k")))
    (should entry)
    (should (eq (plist-get (cdr entry) :command) 'ai-code-task-file-action))
    (should (equal (plist-get (cdr entry) :description) "Task file action"))))

(ert-deftest ai-code-test-menu-prioritizes-task-file-action ()
  "Prioritize task actions and move speech input in both layouts."
  (should-error (transient-get-suffix 'ai-code--menu-other-tools "k")
                :type 'error)
  (should-error (transient-get-suffix 'ai-code--menu-actions-with-context ":")
                :type 'error)
  (dolist (key-and-command '(("." . ai-code-init-project)
                             ("!" . ai-code-run-current-file-or-shell-cmd)))
    (should-error (transient-get-suffix 'ai-code--menu-other-tools
                                        (car key-and-command))
                  :type 'error)
    (let ((suffix (transient-get-suffix 'ai-code--menu-agile-development
                                        (car key-and-command))))
      (should (eq (plist-get (cdr suffix) :command) (cdr key-and-command)))))
  ;; Transient's flattened suffix list is for dispatch and can be
  ;; reversed in newer versions.  Check display order in the group itself.
  (dolist (group-and-pair
           '((ai-code--menu-actions-with-context
              ai-code-task-file-action ai-code-code-change)
             (ai-code--menu-agile-development
              ai-code-run-current-file-or-shell-cmd ai-code-build-or-test-project)
             (ai-code--menu-agile-development
              ai-code-init-project ai-code-git-worktree-action)
             (ai-code--menu-other-tools
              ai-code-take-notes ai-code-speech-to-text-input)))
    (pcase-let ((`(,group ,first ,second) group-and-pair))
      (let ((commands (mapcar (lambda (suffix)
                               (plist-get (cdr suffix) :command))
                             (transient--get-children group))))
        (should (eq (cadr (memq first commands)) second)))))
  (dolist (prefix '(ai-code-menu-default ai-code-menu-2-columns))
    (ai-code-test--call-with-menu-state
     prefix
     (lambda (suffixes keymap)
       (let ((commands (mapcar (lambda (suffix) (oref suffix command))
                               suffixes)))
         (dolist (key-and-command '(("k" . ai-code-task-file-action)
                                    ("c" . ai-code-code-change)
                                    (":" . ai-code-speech-to-text-input)
                                    ("." . ai-code-init-project)
                                    ("!" . ai-code-run-current-file-or-shell-cmd)))
           (should (= 1 (cl-count (cdr key-and-command) commands)))
           (should (eq (lookup-key keymap (kbd (car key-and-command)))
                       (cdr key-and-command)))))))))

(ert-deftest test-ai-code--frame-tab-action-dispatches-menu-choices ()
  "Expose the frame and tab actions in order and dispatch the selection."
  (let ((entry (transient-get-suffix 'ai-code--menu-other-tools "f"))
        (actions '(("New tab" . tab-bar-new-tab)
                   ("Find tab in current frame" . ai-code--find-tab-in-current-frame)
                   ("New frame" . make-frame-command))))
    (should (eq (plist-get (cdr entry) :command) 'ai-code-frame-tab-action))
    (dolist (prefix '(ai-code-menu-default ai-code-menu-2-columns))
      (ai-code-test--call-with-menu-state
       prefix (lambda (_suffixes keymap)
                (should (eq (lookup-key keymap (kbd "f"))
                            'ai-code-frame-tab-action)))))
    (dolist (action actions)
      (let (called-command)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table _predicate require-match)
                     (should (equal (all-completions "" table)
                                    (mapcar #'car actions)))
                     (let ((metadata (completion-metadata "" table nil)))
                       (dolist (property '(display-sort-function cycle-sort-function))
                         (should (eq (completion-metadata-get metadata property)
                                     #'identity))))
                     (should require-match)
                     (car action)))
                  ((symbol-function 'call-interactively)
                   (lambda (command &rest _) (setq called-command command))))
          (ai-code-frame-tab-action))
        (should (eq called-command (cdr action)))))))

(ert-deftest test-ai-code--find-tab-in-current-frame-uses-tab-projects ()
  "Label live and saved tabs and switch by number when names are duplicated."
  (let ((original-tabs (frame-parameter nil 'tabs))
        (tab-bar-tabs-function #'tab-bar-tabs)
        (tab-bar-tab-group-function #'tab-bar-tab-group-default)
        (tab-bar-new-tab-to 'rightmost)
        (tab-bar-new-tab-choice nil)
        (tab-bar-show nil))
    (with-temp-buffer
      (let ((saved-buffer (current-buffer)))
        (with-temp-buffer
          (let ((active-buffer (current-buffer)))
            (unwind-protect
                (save-window-excursion
                  (tab-bar-tabs-set nil)
                  (switch-to-buffer saved-buffer)
                  (tab-bar-rename-tab "Work")
                  (tab-bar-new-tab)
                  (tab-bar-rename-tab "Work")
                  (tab-bar-new-tab)
                  (tab-bar-change-tab-group "Team" 2)
                  (switch-to-buffer active-buffer)
                  (tab-bar-rename-tab "Work")
                  (cl-letf (((symbol-function 'project-current)
                             (lambda (&rest _)
                               (cond
                                ((eq (current-buffer) saved-buffer)
                                 '(transient . "/tmp/saved-project/"))
                                ((eq (current-buffer) active-buffer)
                                 '(transient . "/tmp/current-project/")))))
                            ((symbol-function 'completing-read)
                             (lambda (_prompt table _predicate require-match)
                               (should require-match)
                               (let ((metadata (completion-metadata "" table nil))
                                     (items (all-completions "" table)))
                                 (dolist (property '(display-sort-function cycle-sort-function))
                                   (should (eq (completion-metadata-get metadata property)
                                               #'identity)))
                                 (should (equal (mapcar (lambda (item)
                                                          (substring item 0 2))
                                                        items)
                                                '(" 1" " 2" " 3")))
                                 (should
                                  (equal (sort (mapcar (lambda (item)
                                                         (substring item 4))
                                                       items)
                                               #'string<)
                                         '("[Team]  Work"
                                           "[current-project]  Work"
                                           "[saved-project]  Work")))
                                 (should (equal (car items)
                                                " 1  [saved-project]  Work"))
                                 (car items)))))
                    (ai-code--find-tab-in-current-frame))
                  (should (eq (caar (tab-bar-tabs)) 'current-tab))
                  (should (eq (window-buffer) saved-buffer)))
              (tab-bar-tabs-set original-tabs))))))))

(ert-deftest test-ai-code--tab-project-name-selected-window-and-remote-guard ()
  "Keep a split tab's selected project and skip offline remote buffers."
  (let ((original-tabs (frame-parameter nil 'tabs))
        (tab-bar-show nil)
        (tab-bar-new-tab-choice nil)
        (left-buf (generate-new-buffer " *ai-code-tab-left*"))
        (right-buf (generate-new-buffer " *ai-code-tab-right*"))
        (remote-buf (generate-new-buffer " *ai-code-tab-remote*")))
    (unwind-protect
        (save-window-excursion
          (tab-bar-tabs-set nil)
          (delete-other-windows)
          (switch-to-buffer left-buf)
          (let ((right-win (split-window-right)))
            (select-window right-win)
            (switch-to-buffer right-buf))
          (cl-letf (((symbol-function 'project-current)
                     (lambda (&rest _)
                       (cond
                        ((eq (current-buffer) left-buf)
                         '(transient . "/tmp/left-project/"))
                        ((eq (current-buffer) right-buf)
                         '(transient . "/tmp/right-project/"))))))
            (should (equal (ai-code--tab-project-name (car (tab-bar-tabs)))
                           "right-project"))
            (tab-bar-new-tab)
            (should (equal (ai-code--tab-project-name (car (tab-bar-tabs)))
                           "right-project")))
          (with-current-buffer remote-buf
            (setq default-directory "/ssh:offline-host:/srv/app/"))
          (let ((project-probed nil))
            (cl-letf (((symbol-function 'file-remote-p)
                       (lambda (_file &optional _id connected)
                         (not connected)))
                      ((symbol-function 'project-current)
                       (lambda (&rest _)
                         (setq project-probed t)
                         '(transient . "/tmp/unexpected/"))))
              (should-not
               (ai-code--tab-project-name
                `(tab (name . "remote")
                      (ws . ((leaf (buffer ,(buffer-name remote-buf)
                                           (selected . t))))))))
              (should-not project-probed))))
      (tab-bar-tabs-set original-tabs)
      (dolist (buf (list left-buf right-buf remote-buf))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest ai-code-test-menu-prefix-command-default-layout ()
  "Test that the default menu layout uses the original transient."
  (let ((ai-code-menu-layout 'default))
    (should (eq #'ai-code-menu-default
                (ai-code--menu-prefix-command)))))

(ert-deftest ai-code-test-menu-prefix-command-two-columns-layout ()
  "Test that the two-column menu layout uses the narrower transient."
  (let ((ai-code-menu-layout 'two-columns))
    (should (eq #'ai-code-menu-2-columns
                (ai-code--menu-prefix-command)))))

(ert-deftest ai-code-test-menu-includes-quickstart-entry ()
  "Test that the default menu exposes a quickstart entry."
  (should (transient-get-suffix 'ai-code--menu-other-tools
                                'ai-code-onboarding-open-quickstart)))

(ert-deftest ai-code-test-menu-calls-onboarding-gate-before-opening-transient ()
  "Test that `ai-code-menu' runs the onboarding gate before opening the menu."
  (let ((gate-called nil)
        (called-prefix nil)
        (ai-code-menu-layout 'default))
    (cl-letf (((symbol-function 'ai-code-onboarding-maybe-show-quickstart)
               (lambda ()
                 (setq gate-called t)))
              ((symbol-function 'call-interactively)
               (lambda (command &rest _args)
                 (setq called-prefix command))))
      (ai-code-menu)
      (should gate-called)
      (should (eq called-prefix #'ai-code-menu-default)))))

(ert-deftest ai-code-test-menu-keeps-source-buffer-selected-when-auto-showing-quickstart ()
  "Auto-showing quickstart should not change the source buffer for the menu."
  (let ((ai-code-menu-layout 'default)
        (ai-code-onboarding-auto-show t)
        (ai-code-onboarding-seen nil)
        selected-buffer
        source-buffer)
    (with-temp-buffer
      (setq source-buffer (current-buffer))
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (buffer &rest _args)
                   (set-buffer (get-buffer buffer))))
                ((symbol-function 'call-interactively)
                 (lambda (_command &rest _args)
                   (setq selected-buffer (current-buffer)))))
        (ai-code-menu)
        (should (eq selected-buffer source-buffer))))))

(ert-deftest ai-code-test-menu-prefix-command-fallback-to-default-layout ()
  "Test that unknown menu layout values still fall back to the default transient."
  (let ((ai-code-menu-layout 'unexpected-layout))
    (should (eq #'ai-code-menu-default
                (ai-code--menu-prefix-command)))))

(ert-deftest ai-code-test-menu-dispatches-to-selected-layout ()
  "Test that `ai-code-menu` dispatches to the configured transient command."
  (let ((ai-code-menu-layout 'two-columns)
        called-fn)
    (cl-letf (((symbol-function 'call-interactively)
               (lambda (fn &optional _record-flag _keys)
                 (setq called-fn fn))))
      (ai-code-menu)
      (should (eq called-fn #'ai-code-menu-2-columns)))))

(ert-deftest ai-code-test-package-requires-transient-0-9 ()
  "Test that ai-code requires Transient 0.9 or newer."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "ai-code.el" default-directory))
    (should (re-search-forward
             "Package-Requires: ((emacs \"29\\.1\") (transient \"0\\.9\\.0\") (magit \"2\\.1\\.0\"))"
             nil t))))

(ert-deftest ai-code-test-package-summary-fits-package-lint-limit ()
  "Test that the main package summary fits package-lint's limit."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "ai-code.el" default-directory))
    (goto-char (point-min))
    (should (looking-at ";;; ai-code\\.el --- \\(.+?\\) +-\\*- lexical-binding: t; -\\*-"))
    (should (<= (length (match-string 1)) 120))))

(ert-deftest ai-code-test-secondary-files-do-not-declare-package-requires ()
  "Test that secondary package files omit ineffective Package-Requires headers."
  (dolist (file '("ai-code-eca.el"))
    (with-temp-buffer
      (insert-file-contents (expand-file-name file default-directory))
      (should-not (re-search-forward "^;; Package-Requires:" nil t)))))

(ert-deftest ai-code-test-menu-groups-define-four-sections ()
  "Test that menu sections are defined as reusable transient groups."
  (dolist (group '(ai-code--menu-ai-cli-session
                   ai-code--menu-actions-with-context
                   ai-code--menu-agile-development
                   ai-code--menu-other-tools))
    (should (get group 'transient--layout))))

(ert-deftest ai-code-test-menu-prefix-commands-are-interactive ()
  "Test that the main menu and layout-specific menus are defined as commands."
  (dolist (cmd '(ai-code-menu
                 ai-code-menu-default
                 ai-code-menu-2-columns))
    (should (fboundp cmd))
    (should (commandp cmd))))

(ert-deftest ai-code-test-menu-other-tools-includes-speech-to-text-input ()
  "Test that Other Tools exposes speech-to-text input."
  (let ((suffix (transient-get-suffix 'ai-code--menu-other-tools ":")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-speech-to-text-input))
    (should (equal (plist-get (cdr suffix) :description)
                   "Speech to text input"))))

(ert-deftest ai-code-test-menu-actions-with-context-binds-q-to-quick-prompt ()
  "Test that Actions With Context exposes quick prompts on Q."
  (let ((suffix (transient-get-suffix
                 'ai-code--menu-actions-with-context "Q")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-send-quick-prompt))
    (should (equal (plist-get (cdr suffix) :description)
                   "Send quick prompt"))))

(ert-deftest ai-code-test-menu-actions-with-context-hides-send-last-prompt ()
  "Keep Send Last Prompt callable without exposing it in the menu."
  (should (commandp 'ai-code-send-last-prompt))
  (should-error (transient-get-suffix 'ai-code--menu-actions-with-context "y")
                :type 'error))

(ert-deftest ai-code-test-auto-commit-toggle ()
  "The menu toggle must show nil/t and switch agent commits on and off."
  (let* ((suffix (transient-get-suffix 'ai-code--menu-actions-with-context "C"))
         (command (plist-get (cdr suffix) :command))
         (object (get command 'transient--suffix))
         (ai-code-auto-commit-enabled nil))
    (should (eq command 'ai-code--infix-toggle-auto-commit))
    (should (transient-get-suffix 'ai-code--menu-ai-cli-session "^"))
    (should (eq (oref object variable) 'ai-code-auto-commit-enabled))
    (should (string-match-p "%v" (oref object format)))
    (transient-init-value object)
    (should (equal (substring-no-properties (transient-format-value object)) "nil"))
    (transient-infix-set object (funcall (oref object reader) nil nil nil))
    (should ai-code-auto-commit-enabled)
    (should (equal (substring-no-properties (transient-format-value object)) "t"))
    (transient-infix-set object (funcall (oref object reader) nil nil nil))
    (should-not ai-code-auto-commit-enabled)
    (should (equal (substring-no-properties (transient-format-value object)) "nil"))))

(ert-deftest ai-code-test-menu-other-tools-binds-plus-to-create-file ()
  "Test that Other Tools exposes file creation on +."
  (let ((suffix (transient-get-suffix
                 'ai-code--menu-other-tools "+")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-create-file-or-dir))
    (should (equal (plist-get (cdr suffix) :description)
                   "Create file or dir with AI"))))

(ert-deftest ai-code-test-menu-actions-with-context-binds-k-to-task-file ()
  "Test that Actions With Context exposes merged task file actions on k."
  (let ((suffix (transient-get-suffix 'ai-code--menu-actions-with-context "k")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-task-file-action))
    (should (equal (plist-get (cdr suffix) :description)
                   "Task file action"))))

(ert-deftest ai-code-test-menu-other-tools-binds-slash-to-note-search ()
  "Test that Other Tools exposes AI note search on /."
  (let ((suffix (transient-get-suffix 'ai-code--menu-other-tools "/")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-search-notes-with-ai))
    (should (equal (plist-get (cdr suffix) :description)
                   "Search notes with AI"))))

(ert-deftest ai-code-test-menu-other-tools-includes-take-notes-entry ()
  "Test that Other Tools exposes taking notes on n."
  (let ((suffix (transient-get-suffix 'ai-code--menu-other-tools "n")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-take-notes))
    (should (equal (plist-get (cdr suffix) :description)
                   "Take notes from AI session"))))


(ert-deftest ai-code-test-migration-source-excludes-target-cli-aliases ()
  "Source choices exclude the target and deduplicate wrappers sharing a CLI."
  (let ((ai-code-backends
         '((claude-code :label "Claude Code" :cli "claude")
           (claude-code-ide :label "claude-code-ide.el" :cli "claude")
           (claude-code-el :label "claude-code.el" :cli "claude")
           (eca :label "ECA" :cli nil)
           (gptel-agent :label "GPTel Agent" :cli nil)
           (codex :label "Codex" :cli "codex")
           (pi :label "Pi" :cli "pi"))))
    (cl-letf (((symbol-function 'ai-code--effective-backend)
               (lambda () 'claude-code-ide))
              ((symbol-function 'ai-code--load-backends-history)
               (lambda () nil)))
      (should (equal (mapcar #'cdr (ai-code--migration-source-choices))
                     '(eca gptel-agent codex pi))))
    (cl-letf (((symbol-function 'ai-code--effective-backend)
               (lambda () 'codex))
              ((symbol-function 'ai-code--load-backends-history)
               (lambda () '(claude-code-ide))))
      (should (equal (mapcar #'cdr (ai-code--migration-source-choices))
                     '(claude-code-ide eca gptel-agent pi))))))

(ert-deftest ai-code-test-migration-prompt-includes-hints-and-safeguards ()
  "The migration prompt identifies agents and protects existing settings."
  (let* ((ai-code-backends
          '((codex :label "OpenAI Codex CLI" :cli "codex"
                   :config "~/.codex/config.toml")
            (pi :label "Pi" :cli "pi"
                :config "~/.pi/agent/settings.json")))
         (prompt (ai-code--migration-prompt 'pi 'codex)))
    (should (string-match-p "from Pi (CLI: pi)" prompt))
    (should (string-match-p "to OpenAI Codex CLI (CLI: codex)" prompt))
    (should (string-match-p
             (regexp-quote "~/.pi/agent/settings.json") prompt))
    (should (string-match-p
             (regexp-quote "~/.codex/config.toml") prompt))
    (should (string-match-p "ask me to approve" prompt))
    (should (string-match-p "Leave the source untouched" prompt))
    (should (string-match-p "Do not copy, print, or expose secrets" prompt))))

(ert-deftest ai-code-test-migration-uses-effective-target-and-does-not-switch ()
  "Selecting a source sends a prompt without changing the selected backend."
  (let ((ai-code-backends
         '((codex :label "Codex" :cli "codex")
           (pi :label "Pi" :cli "pi")))
        (ai-code-selected-backend 'codex)
        (ai-code--repo-backend-alist nil)
        selection-prompt candidates sent-prompt)
    (cl-letf (((symbol-function 'ai-code--effective-backend)
               (lambda () 'codex))
              ((symbol-function 'ai-code--load-backends-history)
               (lambda () nil))
              ((symbol-function 'completing-read)
               (lambda (prompt table _predicate require-match &rest _args)
                 (setq selection-prompt prompt
                       candidates (all-completions "" table))
                 (should require-match)
                 "Pi"))
              ((symbol-function 'ai-code--confirm-and-send)
               (lambda (_label initial-prompt &rest _args)
                 (should-not ai-code-prompt-preprocess-filepaths)
                 (should ai-code--prompt-project-only)
                 (should-not ai-code-use-prompt-suffix)
                 (should ai-code--suppress-org-summary-prompt)
                 (setq sent-prompt initial-prompt))))
      (let ((ai-code-prompt-preprocess-filepaths t)
            (ai-code--prompt-project-only nil)
            (ai-code-use-prompt-suffix t)
            (ai-code--suppress-org-summary-prompt nil))
        (ai-code-migrate-agent-integrations))
      (should (equal candidates '("Pi")))
      (should (equal selection-prompt "Migrate MCP/plugins to Codex from: "))
      (should (string-match-p "from Pi" sent-prompt))
      (should (string-match-p "to Codex" sent-prompt))
      (should (eq ai-code-selected-backend 'codex)))))

(ert-deftest ai-code-test-migration-routes-to-effective-backend-despite-visible-session ()
  "Migration must dispatch to the effective backend without @-inlining configs.
An unrelated visible session from another project must not hijack the send."
  (let* ((temp-home (make-temp-file "ai-code-migrate-home-" t))
         (source-config (expand-file-name "pi-settings.json" temp-home))
         (visible (generate-new-buffer " *unrelated-pi-session*"))
         (ai-code-backends
          `((codex :label "Codex" :cli "codex")
            (pi :label "Pi" :cli "pi" :config ,source-config)))
         (ai-code-selected-backend 'codex)
         (ai-code--repo-backend-alist nil)
         (ai-code-prompt-preprocess-filepaths t)
         (ai-code--prompt-project-only nil)
         dispatched-prompt
         hijacked-buffer)
    (unwind-protect
        (progn
          (with-temp-file source-config
            (insert "{\"apiKey\":\"secret\"}\n"))
          (cl-letf (((symbol-function 'ai-code--effective-backend)
                     (lambda () 'codex))
                    ((symbol-function 'ai-code--load-backends-history)
                     (lambda () nil))
                    ((symbol-function 'ai-code--git-root)
                     (lambda (&optional _dir)
                       (file-name-as-directory (file-truename temp-home))))
                    ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                     (lambda () nil))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt _table _pred _req _init _hist def)
                       def))
                    ((symbol-function 'ai-code--read-prompt)
                     (lambda (_label initial-prompt &optional _force)
                       initial-prompt))
                    ((symbol-function 'ai-code--find-visible-session-buffers)
                     (lambda () (list visible)))
                    ((symbol-function 'ai-code--find-project-session-buffers)
                     (lambda () nil))
                    ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                     (lambda (_prompt buf)
                       (setq hijacked-buffer buf)
                       t))
                    ((symbol-function 'ai-code-cli-send-command)
                     (lambda (prompt)
                       (setq dispatched-prompt prompt)
                       t))
                    ((symbol-function 'ai-code-cli-switch-to-buffer)
                     #'ignore))
            (ai-code-migrate-agent-integrations)
            (should-not hijacked-buffer)
            (should (stringp dispatched-prompt))
            (should (string-match-p (regexp-quote source-config) dispatched-prompt))
            (should-not (string-match-p "@pi-settings\.json" dispatched-prompt))))
      (when (buffer-live-p visible)
        (kill-buffer visible))
      (delete-directory temp-home t))))

(ert-deftest ai-code-test-migration-requires-different-source ()
  "Do not offer migration when only the current agent is configured."
  (let ((ai-code-backends '((codex :label "Codex" :cli "codex"))))
    (cl-letf (((symbol-function 'ai-code--effective-backend)
               (lambda () 'codex))
              ((symbol-function 'ai-code--load-backends-history)
               (lambda () nil)))
      (should-error (ai-code-migrate-agent-integrations)
                    :type 'user-error))))

(ert-deftest ai-code-test-menu-includes-migrate-agent-integrations ()
  "Other Tools menu exposes migration from another agent."
  (let ((suffix (transient-get-suffix 'ai-code--menu-other-tools "P")))
    (should suffix)
    (should (eq (plist-get (cdr suffix) :command)
                'ai-code-migrate-agent-integrations))))

(provide 'test_ai-code)

;;; test_ai-code.el ends here
