;;; test_ai-code-prompt-flow.el --- Complete prompt editing and sending -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Verify complete-context editing, cancellation, and alternate transports.

;;; Code:

(require 'ert)
(require 'ai-code)

(ert-deftest ai-code-flow-test-resend-last-prompt-in-current-session ()
  "Replay the reviewed draft, including edits, through the current terminal."
  (let ((ai-code--last-sent-prompt nil)
        (ai-code-use-compose-buffer nil)
        (ai-code-prompt-preprocess-filepaths nil)
        (ai-code-prompt-suffix-functions (list (lambda (_) "Automatic suffix")))
        original
        replayed)
    (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () nil)))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/ai-code-resend-test.org")
        (org-mode)
        (insert "* Inspect retry behavior\n")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'ai-code-compose-read)
                   (lambda (&rest _) "Inspect the retry behavior"))
                  ((symbol-function 'y-or-n-p) (lambda (_) t))
                  ((symbol-function 'completing-read)
                   (lambda (&rest args) (nth 6 args)))
                  ((symbol-function 'read-string)
                   (lambda (_prompt _initial _history default) default))
                  ((symbol-function 'ai-code--send-prompt)
                   (lambda (text) (setq original text))))
          (should (ai-code--confirm-and-send
                   "Review: " "Draft" :force-compose t
                   :after-edit (lambda (text)
                                 (concat "Added prefix\n" text "\nAdded suffix"))))))
      (dolist (addition '("Added prefix" "Added suffix" "Automatic suffix"
                          "append a result summary"
                          "Write the summary prose and heading titles in English."))
        (should (string-search addition original)))
      (should (equal ai-code--last-sent-prompt "Inspect the retry behavior"))
      (with-temp-buffer
        (let* ((target (current-buffer))
               (process (make-pipe-process :name "ai-code-replay-test"
                                           :buffer target :noquery t)))
          (unwind-protect
              (progn
                (setq-local ai-code-backends-infra--session-terminal-backend 'eat)
                (cl-letf (((symbol-function 'ai-code-compose-read)
                           (lambda (label draft)
                             (should (string-search (buffer-name target) label))
                             (should (equal draft "Inspect the retry behavior"))
                             "Check the retry behavior independently"))
                          ((symbol-function 'ai-code-backends-infra--submit-prompt)
                           (lambda (buffer text _source)
                             (should (eq buffer target))
                             (setq replayed text)))
                          ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                           #'ignore)
                          ((symbol-function 'ai-code--send-prompt)
                           (lambda (_) (ert-fail "Replay must use the selected session"))))
                  (call-interactively #'ai-code-send-last-prompt)))
            (delete-process process))))
      (should (equal replayed "Check the retry behavior independently\n"))
      (should (equal ai-code--last-sent-prompt "Check the retry behavior independently")))))

(ert-deftest ai-code-flow-test-resend-last-prompt-asks-for-subagent-again ()
  "Replay offers a fresh delegation choice but not automatic suffixes."
  (with-temp-buffer
    (let* ((target (current-buffer))
           (draft "Review the PR")
           (constraints "\n\nDo not edit files.")
           (ai-code-ask-to-use-subagent t)
           (ai-code--last-sent-prompt nil)
           (ai-code--last-prompt-request nil)
           (ai-code-use-compose-buffer nil)
           (ai-code-prompt-preprocess-filepaths nil)
           (ai-code-prompt-suffix-functions (list (lambda (_) "Automatic suffix")))
           (choices '(t nil t))
           saved sent)
      (cl-letf (((symbol-function 'ai-code-compose-read)
                 (lambda (_label initial)
                   (should (equal initial draft))
                   initial))
                ((symbol-function 'y-or-n-p)
                 (lambda (question)
                   (should (equal question "Use a sub-agent for this prompt? "))
                   (should choices)
                   (pop choices)))
                ((symbol-function 'ai-code--record-prompt-history)
                 (lambda (text) (push text saved)))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (text) (push text sent)))
                ((symbol-function 'ai-code-backends-infra-current-buffer-session)
                 (lambda () target))
                ((symbol-function 'ai-code--live-session-buffer-p)
                 (lambda (buffer) (eq buffer target)))
                ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                 (lambda (text buffer &optional _remember)
                   (should (eq buffer target))
                   (push text sent))))
        (should (ai-code--confirm-and-send "Review: " draft
                                          :force-compose t
                                          :constraints constraints))
        (should (equal ai-code--last-sent-prompt draft))
        (org-mode)
        (dotimes (_ 2)
          (should (ai-code-send-last-prompt))
          (should (equal ai-code--last-sent-prompt draft))))
      (should-not choices)
      (should (equal saved
                     '("Use a sub-agent for this task.\n\nReview the PR\n\nDo not edit files."
                       "Review the PR\n\nDo not edit files."
                       "Use a sub-agent for this task.\n\nReview the PR\n\nDo not edit files.\nAutomatic suffix")))
      (should (equal sent (mapcar (lambda (text) (concat text "\n")) saved)))
      (should ai-code-ask-to-use-subagent))))

(ert-deftest ai-code-flow-test-resend-last-prompt-cancel-and-dead-target ()
  "Skip sending and history if Compose is cancelled or the target goes away."
  (let ((ai-code--last-sent-prompt "Previous prompt")
        (ai-code-prompt-suffix-functions nil))
    (with-temp-buffer
      (let ((target (current-buffer)))
        (cl-letf (((symbol-function 'ai-code-backends-infra-current-buffer-session)
                   (lambda () target))
                  ((symbol-function 'ai-code--live-session-buffer-p) #'ignore)
                  ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                   (lambda () (ert-fail "Aborted replay wrote history"))))
          (cl-letf (((symbol-function 'ai-code-compose-read) #'ignore))
            (should-not (ai-code-send-last-prompt)))
          (cl-letf (((symbol-function 'ai-code-compose-read)
                     (lambda (&rest _) "Edited prompt")))
            (should-error (ai-code-send-last-prompt) :type 'user-error)))))
    (should (equal ai-code--last-sent-prompt "Previous prompt"))))

(ert-deftest ai-code-flow-test-unsent-prompt-does-not-replace-last-prompt ()
  "Keep the last draft when the transport reports cancellation or errors."
  (let ((ai-code--last-sent-prompt "Previous prompt")
        (ai-code-prompt-suffix-functions nil))
    (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore))
      (should-not (ai-code--write-prompt-to-file-and-send "Cancelled" #'ignore))
      (should-error
       (ai-code--write-prompt-to-file-and-send
        "Failed" (lambda (_) (error "Transport failed"))))
      (should (equal ai-code--last-sent-prompt "Previous prompt")))))

(ert-deftest ai-code-flow-test-resend-last-prompt-rejects-dead-current-session ()
  "Refuse to redirect away from a dead current terminal session buffer."
  (let* ((ai-code--last-sent-prompt "Previous prompt")
         (dir (expand-file-name default-directory))
         (live-buf (generate-new-buffer "*claude[dead-session-test]*"))
         (dead-buf (generate-new-buffer "*codex[dead-session-test]*"))
         (live-proc (make-pipe-process :name "ai-code-dead-current-test"
                                       :buffer live-buf :noquery t)))
    (unwind-protect
        (progn
          (with-current-buffer live-buf
            (setq default-directory dir)
            (setq-local ai-code-backends-infra--session-terminal-backend 'eat))
          (with-current-buffer dead-buf
            (setq default-directory dir)
            (setq-local ai-code-backends-infra--session-terminal-backend 'eat)
            (cl-letf (((symbol-function 'ai-code-compose-read)
                       (lambda (&rest _)
                         (ert-fail "Dead current session must fail before Compose"))))
              (should-error (ai-code-send-last-prompt) :type 'user-error))))
      (when (process-live-p live-proc)
        (delete-process live-proc))
      (when (buffer-live-p live-buf)
        (kill-buffer live-buf))
      (when (buffer-live-p dead-buf)
        (kill-buffer dead-buf)))))

(ert-deftest ai-code-flow-test-replay-uses-gateway-without-reprocessing ()
  "Replay uses the shared gateway and preserves rules without fresh context."
  (let* ((draft "Review the saved request")
         (constraints "\n\nKeep this workflow boundary.")
         (ai-code--last-sent-prompt draft)
         (ai-code--last-prompt-request
          (make-ai-code-prompt-request :draft draft :constraints constraints))
         (ai-code-prompt-preprocess-filepaths t)
         (ai-code-prompt-suffix-functions
          (list (lambda (_) (ert-fail "Replay ran automatic suffixes"))))
         (ai-code-use-compose-buffer nil)
         (target (current-buffer))
         (original (symbol-function 'ai-code--confirm-and-send))
         gateway-arguments sent)
    (org-mode)
    (insert "* Replay\n")
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (_label _initial) "Edited saved request"))
              ((symbol-function 'ai-code-backends-infra-current-buffer-session)
               (lambda () target))
              ((symbol-function 'ai-code--live-session-buffer-p)
               (lambda (buffer) (eq buffer target)))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
              ((symbol-function 'ai-code--preprocess-prompt-text)
               (lambda (&rest _) (ert-fail "Replay preprocessed file paths")))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Replay asked for an Org summary")))
              ((symbol-function 'ai-code-backends-infra--submit-prompt)
               (lambda (buffer text _source)
                 (should (eq buffer target))
                 (setq sent text)))
              ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
               #'ignore)
              ((symbol-function 'ai-code--confirm-and-send)
               (lambda (&rest args)
                 (setq gateway-arguments args)
                 (apply original args))))
      (call-interactively #'ai-code-send-last-prompt))
    (should gateway-arguments)
    (should-not (plist-get (nthcdr 2 gateway-arguments) :preprocess))
    (should-not (plist-get (nthcdr 2 gateway-arguments) :org-summary))
    (should (plist-get (nthcdr 2 gateway-arguments) :policy))
    (should (equal sent (concat "Edited saved request" constraints "\n")))))

(ert-deftest ai-code-flow-test-resend-last-prompt-preserves-git-analysis-context ()
  "Keep blame and log prompt context while stripping automatic send suffixes."
  (dolist (spec '((ai-code-flow-test--git-blame-analyze . "Commit history information:")
                  (ai-code-flow-test--git-log-analyze . "The detailed Git log content")))
    (let ((flow (car spec))
          (expected-wrapper (cdr spec))
          (ai-code--last-sent-prompt nil)
          (ai-code-use-compose-buffer nil)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions (list (lambda (_) "Automatic suffix")))
          (ai-code--suppress-org-summary-prompt t)
          sent)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (label &optional initial _candidates)
                   (if (string-prefix-p "Optional:" label)
                       ""
                     (or initial "Focus on design"))))
                ((symbol-function 'read-string)
                 (lambda (_prompt _initial &rest _) "Focus on design"))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (text) (setq sent text) t)))
        (with-temp-buffer (funcall flow)))
      (should (string-search expected-wrapper sent))
      (should (string-search "Automatic suffix" sent))
      (should (string-search expected-wrapper ai-code--last-sent-prompt))
      (should (string-search "Focus on design" ai-code--last-sent-prompt))
      (should-not (string-search "Automatic suffix" ai-code--last-sent-prompt)))))

(defun ai-code-flow-test--context-action (action accept)
  "Run ACTION with ACCEPT controlling complete-prompt editing.
Return the editor preview, final prompt, edit count and suffix count."
  (with-temp-buffer
    (if (eq action 'ai-code-implement-todo)
        (progn (org-mode) (insert "* TODO Task\nOriginal human requirement.\n"))
      (emacs-lisp-mode)
      (insert "(defun example ()\n  (+ 1 2))\n"))
    (setq buffer-file-name "/tmp/ai-code-flow.el")
    (goto-char (point-min))
    (let* ((ai-code-use-compose-buffer t)
           (ai-code-prompt-preprocess-filepaths nil)
           (edits 0) (suffixes 0) preview sent
           (ai-code-prompt-suffix-functions
            (list (lambda (context)
                    (should (string-match-p "Edited goal"
                                            (ai-code-prompt-context-prompt-text context)))
                    (cl-incf suffixes)
                    "FLOW SUFFIX"))))
      (cl-letf (((symbol-function 'ai-code-read-string) (lambda (&rest _) "User goal"))
                ((symbol-function 'completing-read) (lambda (&rest _) "Code change"))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nVisible files: @support.el"))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () "Stored raw source"))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                 (lambda () (unless accept (ert-fail "Cancelled prompt wrote history")) nil))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (text) (setq sent text)))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _)
                   (unless accept (ert-fail "Cancelled prompt asked about notes")) nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label initial &rest _)
                   (cl-incf edits)
                   (setq preview initial)
                   (when accept "Edited goal\nEdited scope\nEdited instruction"))))
        (funcall action nil))
      (list preview sent edits suffixes))))

(ert-deftest ai-code-flow-test-context-actions-edit-the-complete-prompt ()
  "Change, question and TODO expose assembled context to the same editor."
  (dolist (action '(ai-code-code-change ai-code-ask-question ai-code-implement-todo))
    (pcase-let ((`(,preview ,sent ,edits ,suffixes)
                 (ai-code-flow-test--context-action action t)))
      (should preview)
      (should (string-match-p "User goal" preview))
      (should (string-match-p "Stored raw source" preview))
      (should (string-match-p "support.el" preview))
      (when (eq action 'ai-code-implement-todo)
        (should (string-match-p "Original human requirement" preview)))
      (should (equal sent "Edited goal\nEdited scope\nEdited instruction\nFLOW SUFFIX\n"))
      (should (= edits 1))
      (should (= suffixes 1)))))

(ert-deftest ai-code-flow-test-context-action-cancel-has-no-send-side-effects ()
  "Cancelling the full prompt skips history, suffixes, notes and sending."
  (dolist (action '(ai-code-code-change ai-code-ask-question ai-code-implement-todo))
    (pcase-let ((`(,preview ,sent ,edits ,suffixes)
                 (ai-code-flow-test--context-action action nil)))
      (should preview)
      (should-not sent)
      (should (= edits 1))
      (should (= suffixes 0)))))

(ert-deftest ai-code-flow-test-confirmed-prompt-is-not-edited-twice ()
  "An existing confirmation step remains the single full-prompt edit."
  (let ((ai-code-use-compose-buffer t)
        (ai-code-prompt-preprocess-filepaths nil)
        (ai-code-prompt-suffix-functions nil)
        (edits 0) sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (cl-incf edits) "Edited\ncomplete\nprompt"))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (with-temp-buffer
        (ai-code--confirm-and-send "Edit: " "Original\ncomplete\nprompt")))
    (should (= edits 1))
    (should (equal sent "Edited\ncomplete\nprompt\n"))))

(ert-deftest ai-code-flow-test-blank-confirmed-prompt-sends-nothing ()
  "Clearing a confirmed prompt cancels the send."
  (let ((ai-code-use-compose-buffer t))
    (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) "  \n "))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (&rest _) (ert-fail "Blank prompt was sent"))))
      (should-not (ai-code--confirm-and-send "Edit: " "Original\ncomplete\nprompt")))))

(ert-deftest ai-code-flow-test-verify-keeps-rules-after-one-edit ()
  "Verify's mandatory rules survive editing without another editable pass."
  (let ((ai-code-use-compose-buffer t)
        (ai-code-prompt-suffix-functions nil)
        (edits 0) sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (cl-incf edits) "Edited\nreview\nfocus"))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (with-temp-buffer
        (ai-code-verify--confirm-and-send "Original\nreview\nrequest")))
    (should (= edits 1))
    (should (string-match-p "VERIFY MODE SAFETY RULE" sent))
    (should (string-match-p "VERIFY SOURCE-OF-TRUTH RULE" sent))))

(ert-deftest ai-code-flow-test-checkpoint-uses-shared-editor ()
  "Checkpoint honors the existing compose setting through shared confirmation."
  (let ((ai-code-use-compose-buffer t)
        (ai-code-prompt-suffix-functions nil)
        (edits 0) sent)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) (ert-fail "Checkpoint should use compose")))
              ((symbol-function 'ai-code-compose-read)
               (lambda (_label initial &rest _)
                 (should (string-match-p "CHECKPOINT" initial))
                 (cl-incf edits)
                 "Edited checkpoint"))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (with-temp-buffer (ai-code-session-checkpoint)))
    (should (= edits 1))
    (should (equal sent "Edited checkpoint\n"))))

(ert-deftest ai-code-flow-test-slash-command-bypasses-editor-and-history ()
  "Direct slash commands retain their command path with compose enabled."
  (let ((ai-code-use-compose-buffer t) executed)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (ert-fail "Slash command must not open compose")))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
               (lambda () (ert-fail "Slash command must not enter history")))
              ((symbol-function 'ai-code--execute-command)
               (lambda (text) (setq executed text))))
      (with-temp-buffer (ai-code--insert-prompt "/clear")))
    (should (equal executed "/clear"))))

(ert-deftest ai-code-flow-test-disabled-compose-keeps-direct-send ()
  "Disabling compose preserves the existing direct generated-prompt path."
  (let ((ai-code-use-compose-buffer nil)
        (ai-code-prompt-suffix-functions nil) sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (ert-fail "Disabled compose must not open")))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (with-temp-buffer (ai-code--insert-prompt "Goal\nScope\nContext")))
    (should (equal sent "Goal\nScope\nContext\n"))))

(ert-deftest ai-code-flow-test-alternate-transport-records-the-final-text-once ()
  "History and an alternate transport receive the same suffixed prompt."
  (let* ((file (make-temp-file "ai-code-flow-history-" nil ".org"))
         (ai-code-use-compose-buffer nil)
         (ai-code-use-gptel-headline nil)
         (suffixes 0) (sends 0) sent
         (ai-code-prompt-suffix-functions
          (list (lambda (_context) (cl-incf suffixes) "Shared suffix"))))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                     (lambda () file))
                    ((symbol-function 'ai-code--send-prompt)
                     (lambda (_) (ert-fail "Alternate transport used the AI session"))))
            (with-temp-buffer
              (ai-code--insert-prompt
               "Transport request"
               (lambda (text) (cl-incf sends) (setq sent text)))))
          (should (= suffixes 1))
          (should (= sends 1))
          (should (equal sent "Transport request\nShared suffix\n"))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p (regexp-quote sent) (buffer-string)))))
      (when-let ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest ai-code-flow-test-pipeline-dependencies-are-one-way ()
  "The pipeline does not require prompt-mode or input, and is not self-advised."
  (let ((pipeline (locate-library "ai-code-prompt-pipeline"))
        (prompt-mode (locate-library "ai-code-prompt-mode"))
        (input (locate-library "ai-code-input")))
    (dolist (file (list pipeline prompt-mode input))
      (should file))
    (with-temp-buffer
      (insert-file-contents pipeline)
      (should-not (re-search-forward "(require 'ai-code-prompt-mode" nil t))
      (should-not (re-search-forward "(require 'ai-code-input" nil t)))
    (with-temp-buffer
      (insert-file-contents prompt-mode)
      (should (re-search-forward "(require 'ai-code-prompt-pipeline" nil t))
      (should-not (re-search-forward "(require 'ai-code-input" nil t)))
    (with-temp-buffer
      (insert-file-contents input)
      (should (re-search-forward "(require 'ai-code-prompt-pipeline" nil t)))
    (should-not
     (advice-member-p #'ai-code--filter-prompt-suffix-args
                      #'ai-code--write-prompt-to-file-and-send))))

(defun ai-code-flow-test--clean-emacs (form)
  "Evaluate FORM in a clean batch Emacs and return (EXIT-CODE OUTPUT)."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (root (file-name-directory
                (file-truename (locate-library "ai-code-prompt-pipeline"))))
         (stubs (expand-file-name "test/stubs" root)))
    (with-temp-buffer
      (list (call-process emacs nil (current-buffer) nil
                          "-Q" "--batch"
                          "-L" root
                          "-L" stubs
                          "--eval" (prin1-to-string form))
            (buffer-string)))))

(ert-deftest ai-code-flow-test-insert-prompt-nil-with-compose-enabled ()
  "Nil prompt input returns nil cleanly even when Compose is enabled."
  (let ((ai-code-use-compose-buffer t)
        (ai-code--prompt-already-edited nil))
    (should-not (ai-code--insert-prompt nil))))

(ert-deftest ai-code-flow-test-cold-grow-opens-compose-before-sending ()
  "Autoloaded `ai-code-grow' opens Compose when `ai-code-use-compose-buffer' is set."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-flow-test--clean-emacs
         '(progn
            (setq load-prefer-newer t
                  ai-code-use-compose-buffer t)
            (require 'ai-code-grow)
            (when (featurep 'ai-code-compose)
              (error "Expected ai-code-compose to stay lazy before send"))
            (let ((task-file (make-temp-file "ai-code-cold-grow-" nil ".org"))
                  (compose-called nil)
                  (sent nil))
              (unwind-protect
                  (progn
                    (with-temp-file task-file
                      (insert "* TODO Grow Feature\nLine 1.\nLine 2.\n"))
                    (with-eval-after-load 'ai-code-compose
                      (advice-add 'ai-code-compose-read :override
                                  (lambda (&rest _)
                                    (setq compose-called t)
                                    nil)))
                    (advice-add 'ai-code--get-ai-code-prompt-file-path
                                :override #'ignore)
                    (advice-add 'ai-code--send-prompt :override
                                (lambda (text) (setq sent text) t))
                    (with-current-buffer (find-file-noselect task-file)
                      (org-mode)
                      (goto-char (point-min))
                      (ai-code-grow-next-step))
                    (unless (and compose-called (null sent))
                      (error "Expected Compose cancellation, got compose=%S sent=%S"
                             compose-called sent)))
                (when-let* ((buf (get-file-buffer task-file)))
                  (kill-buffer buf))
                (delete-file task-file)))))))
    (should (equal exit-code 0))
    (let ((case-fold-search nil))
      (should-not (string-match-p "Error:" output)))))

(ert-deftest ai-code-flow-test-cold-pipeline-autoloads-default-stages ()
  "Requiring only `ai-code-prompt-pipeline' still applies suffixes and history."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-flow-test--clean-emacs
         '(progn
            (setq load-prefer-newer t)
            (require 'ai-code-prompt-pipeline)
            (unless (and (fboundp 'ai-code--confirm-and-send)
                         (fboundp 'ai-code--read-prompt))
              (error "Expected gateway entry points in ai-code-prompt-pipeline"))
            (when (or (featurep 'ai-code-prompt-mode)
                      (featurep 'ai-code-input))
              (error "Expected prompt-mode and input to stay lazy at load time"))
            (let ((history-file (make-temp-file "ai-code-cold-history-" nil ".org"))
                  (ai-code-use-prompt-suffix t)
                  (ai-code-prompt-suffix "COLD-PIPELINE-SUFFIX")
                  (sent nil))
              (unwind-protect
                  (progn
                    (with-eval-after-load 'ai-code-prompt-mode
                      (advice-add 'ai-code--get-ai-code-prompt-file-path
                                  :override (lambda () history-file)))
                    (advice-add 'ai-code--send-prompt :override
                                (lambda (text) (setq sent text) t))
                    (ai-code--write-prompt-to-file-and-send "Cold pipeline prompt")
                    (unless (equal sent "Cold pipeline prompt\nCOLD-PIPELINE-SUFFIX\n")
                      (error "Unexpected sent text: %S" sent))
                    (with-temp-buffer
                      (insert-file-contents history-file)
                      (unless (string-search "COLD-PIPELINE-SUFFIX" (buffer-string))
                        (error "History file missed suffix: %S" (buffer-string)))))
                (when-let* ((buf (get-file-buffer history-file)))
                  (kill-buffer buf))
                (delete-file history-file)))))))
    (should (equal exit-code 0))
    (let ((case-fold-search nil))
      (should-not (string-match-p "Error:" output)))))

(ert-deftest ai-code-flow-test-cold-prompt-mode-completes-hash-symbols ()
  "Loading only `ai-code-prompt-mode' still completes `@file#symbol' references."
  (pcase-let
      ((`(,exit-code ,output)
        (ai-code-flow-test--clean-emacs
         '(progn
            (setq load-prefer-newer t)
            (require 'ai-code-prompt-mode)
            (when (featurep 'ai-code-input)
              (error "Expected ai-code-input to stay lazy at load time"))
            (let ((completed nil)
                  (root (file-name-directory
                         (file-truename (locate-library "ai-code-prompt-mode")))))
              (advice-add 'ai-code--git-root :override (lambda (&rest _) root))
              (advice-add 'completing-read :override
                          (lambda (&rest _)
                            (setq completed t)
                            "ai-code-menu"))
              (with-temp-buffer
                (setq default-directory root)
                (ai-code-prompt-mode)
                (insert "@ai-code.el#")
                (ai-code--prompt-auto-trigger-filepath-completion)
                (unless (and completed
                             (equal (buffer-string) "@ai-code.el#ai-code-menu"))
                  (error "Expected symbol completion, got %S" (buffer-string)))))))))
    (should (equal exit-code 0))
    (let ((case-fold-search nil))
      (should-not (string-match-p "Error:" output)))))

(ert-deftest ai-code-flow-test-pipe-reuses-providers-and-streams-literal-text ()
  "The file transport uses all providers once and safely streams multiline text."
  (let* ((directory (make-temp-file "ai-code-pipe-" t))
         (file (expand-file-name "a ' quoted.txt" directory))
         (ai-code-use-compose-buffer nil)
         (ai-code-selected-backend 'gemini)
         (ai-code-cli "cat")
         (calls 0) command
         (ai-code-prompt-suffix-functions
          (list (lambda (_context) (cl-incf calls) "Extension\nsuffix"))))
    (unwind-protect
        (progn
          (with-temp-file file (insert "Original file\n"))
          (with-temp-buffer
            (setq buffer-file-name file)
            (cl-letf (((symbol-function 'ai-code-read-string)
                       (lambda (&rest _) "Keep literal $() and `backticks`"))
                      ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
                      ((symbol-function 'compilation-start)
                       (lambda (text &rest _) (setq command text))))
              (ai-code-apply-prompt-on-current-file)))
          (should (= calls 1))
          (with-temp-buffer
            (should (zerop (call-process-shell-command command nil t)))
            (should (string-match-p (regexp-quote "Keep literal $() and `backticks`")
                                    (buffer-string)))
            (should (string-match-p "Extension\nsuffix" (buffer-string)))
            (should (string-suffix-p "Original file\n" (buffer-string)))))
      (delete-directory directory t))))

(ert-deftest ai-code-flow-test-pipe-cancel-skips-process-history-and-suffixes ()
  "Cancelling a piped prompt stops before history, providers or process launch."
  (let ((ai-code-use-compose-buffer t)
        (ai-code-selected-backend 'gemini)
        (ai-code-prompt-suffix-functions
         (list (lambda (_) (ert-fail "Cancelled pipe ran suffix providers")))))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/ai-code-input.txt")
      (cl-letf (((symbol-function 'ai-code-read-string) (lambda (&rest _) "Summarize"))
                ((symbol-function 'ai-code-compose-read) (lambda (&rest _) nil))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                 (lambda () (ert-fail "Cancelled pipe wrote history")))
                ((symbol-function 'compilation-start)
                 (lambda (&rest _) (ert-fail "Cancelled pipe launched CLI"))))
        (should-not (ai-code-apply-prompt-on-current-file))))))

(defvar flycheck-current-errors)

(defun ai-code-flow-test--flycheck-fix ()
  "Run the Flycheck fix command against stubbed diagnostics."
  (setq buffer-file-name "/tmp/project/test.el")
  (setq-local flycheck-mode t)
  (let ((flycheck-current-errors '(fake-error))
        (original-featurep (symbol-function 'featurep)))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (or (eq feature 'flycheck)
                     (funcall original-featurep feature subfeature))))
              ((symbol-function 'ai-code--git-root) (lambda () "/tmp/project"))
              ((symbol-function 'ai-code--choose-flycheck-scope)
               (lambda () (list (point-min) (point-max) "whole file")))
              ((symbol-function 'ai-code-flycheck--get-errors-in-scope)
               (lambda (_start _end) '(fake-error)))
              ((symbol-function 'ai-code-flycheck--format-error-list)
               (lambda (_errors _file) "test.el:1:1 fake diagnostic"))
              ((symbol-function 'ai-code--get-context-files-string) (lambda () ""))
              ((symbol-function 'ai-code--format-repo-context-info) (lambda () "")))
      (ai-code-flycheck-fix-errors-in-scope))))

(defun ai-code-flow-test--send-region ()
  "Send a multi-line region from a buffer that is not the prompt file."
  (insert "First line\nSecond line\nThird line")
  (setq buffer-file-name "/tmp/notes.txt")
  (cl-letf (((symbol-function 'use-region-p) (lambda () t))
            ((symbol-function 'region-beginning) (lambda () (point-min)))
            ((symbol-function 'region-end) (lambda () (point-max))))
    (ai-code-prompt-send-block)))

(defun ai-code-flow-test--search-notes ()
  "Run note search with stubbed scopes and generated prompt."
  (cl-letf (((symbol-function 'ai-code--ensure-files-directory) (lambda () "/tmp"))
            ((symbol-function 'ai-code--read-note-search-scopes) (lambda (_dir) nil))
            ((symbol-function 'ai-code--build-note-search-prompt)
             (lambda (_scopes _description) "Search\nnotes\nprompt")))
    (ai-code-search-notes-with-ai)))

(defun ai-code-flow-test--search-tasks ()
  "Run task search with a stubbed directory and generated prompt."
  (cl-letf (((symbol-function 'ai-code--read-task-search-directory) (lambda (_dir) "/tmp"))
            ((symbol-function 'ai-code--build-task-search-prompt)
             (lambda (_dir _description) "Search\ntask\nprompt")))
    (ai-code--search-task-files-with-ai "/tmp")))

(defun ai-code-flow-test--speech ()
  "Send a multi-line speech transcription."
  (ai-code--speech-to-text-send-prompt (current-buffer) "Spoken\nmulti-line\nrequest"))

(defun ai-code-flow-test--run-test ()
  "Run AI-assisted test runner with stubbed scope and file context."
  (setq buffer-file-name "/tmp/project/service.py")
  (cl-letf (((symbol-function 'ai-code--current-line-scope-context)
             (lambda () (list :function-name "run")))
            ((symbol-function 'ai-code--format-scope-context) (lambda (_ctx) ""))
            ((symbol-function 'ai-code--get-context-files-string) (lambda () "")))
    (ai-code--run-test-ai-assisted)))

(ert-deftest ai-code-flow-test-self-confirmed-prompts-open-one-editor ()
  "Commands that confirm their complete prompt open compose exactly once."
  (dolist (flow '(ai-code-flow-test--flycheck-fix
                  ai-code-flow-test--send-region
                  ai-code-flow-test--search-notes
                  ai-code-flow-test--search-tasks
                  ai-code-flow-test--speech
                  ai-code-flow-test--run-test))
    (let ((ai-code-use-compose-buffer t)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions nil)
          (ai-code--suppress-org-summary-prompt t)
          (edits 0) sent)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (label &optional initial _candidates)
                   (when (ai-code--long-prompt-p initial)
                     (ert-fail (format "%s edited the full prompt in the minibuffer: %s"
                                       flow label)))
                   "short input"))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (&rest _) (cl-incf edits) "Edited\ncomplete\nprompt"))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
                ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
        (with-temp-buffer (funcall flow)))
      (should (equal (list flow edits) (list flow 1)))
      (should (equal (list flow sent) (list flow "Edited\ncomplete\nprompt\n"))))))

(defun ai-code-flow-test--git-blame-analyze ()
  "Run `ai-code-magit-blame-analyze' with stubbed buffer and git blame."
  (insert "line 1\nline 2\n")
  (setq buffer-file-name "/tmp/project/app.el")
  (cl-letf (((symbol-function 'ai-code--validate-buffer-file) (lambda () t))
            ((symbol-function 'use-region-p) (lambda () nil))
            ((symbol-function 'process-file)
             (lambda (_prog _infile _buf _display &rest _args)
               (insert "abc1234 (Alice 2026-01-01 1) line 1\n")
               0))
            ((symbol-function 'ai-code--get-context-files-string) (lambda () "")))
    (ai-code-magit-blame-analyze)))

(defun ai-code-flow-test--git-log-analyze ()
  "Run `ai-code-magit-log-analyze' with stubbed repository context."
  (cl-letf (((symbol-function 'ai-code--validate-git-repository)
             (lambda () "/tmp/project/")))
    (ai-code-magit-log-analyze)))

(ert-deftest ai-code-flow-test-git-analysis-prompts-edit-once-and-preserve-context ()
  "Blame and log analysis open compose once and keep their context."
  (dolist (spec '((ai-code-flow-test--git-blame-analyze . "Commit history information:")
                  (ai-code-flow-test--git-log-analyze . "The detailed Git log content")))
    (let ((flow (car spec))
          (expected-wrapper (cdr spec))
          (ai-code-use-compose-buffer t)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions nil)
          (ai-code--suppress-org-summary-prompt t)
          (edits 0) sent)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (label &optional initial _candidates)
                   (when (ai-code--long-prompt-p initial)
                     (ert-fail (format "%s edited long instructions in Helm/minibuffer: %s"
                                       flow label)))
                   ""))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label initial &rest _)
                   (cl-incf edits)
                   (concat initial "\nEdited\nanalysis\ninstructions")))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
                ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
        (with-temp-buffer (funcall flow)))
      (should (equal (list flow edits) (list flow 1)))
      (should (string-match-p (regexp-quote expected-wrapper) sent))
      (should (string-match-p "Edited\nanalysis\ninstructions" sent)))))

(ert-deftest ai-code-flow-test-git-blame-compose-shows-complete-prompt ()
  "With compose enabled, blame analysis edits the prompt including blame output."
  (let ((ai-code-use-compose-buffer t)
        (ai-code-prompt-preprocess-filepaths nil)
        (ai-code-prompt-suffix-functions nil)
        (ai-code--suppress-org-summary-prompt t)
        composed sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (_label initial &rest _) (setq composed initial) "Trimmed\nblame\nprompt"))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
      (with-temp-buffer (ai-code-flow-test--git-blame-analyze)))
    (should (string-match-p "abc1234 (Alice" composed))
    (should (string-match-p "Please provide the following analysis:" composed))
    (should (equal sent "Trimmed\nblame\nprompt\n"))))

(ert-deftest ai-code-flow-test-git-analysis-cancel-sends-nothing ()
  "Cancelling blame or log analysis compose skips sending and history."
  (dolist (flow '(ai-code-flow-test--git-blame-analyze
                  ai-code-flow-test--git-log-analyze))
    (let ((ai-code-use-compose-buffer t))
      (cl-letf (((symbol-function 'ai-code-read-string) (lambda (&rest _) ""))
                ((symbol-function 'ai-code-compose-read) (lambda (&rest _) nil))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _)
                   (ert-fail (format "%s sent cancelled prompt" flow)))))
        (with-temp-buffer (should-not (funcall flow)))))))

(ert-deftest ai-code-flow-test-multiline-prompts-bypass-helm-when-compose-off ()
  "With compose disabled, long multiline prompts use `read-string' not `ai-code-read-string'."
  (dolist (flow '(ai-code-flow-test--run-test
                  ai-code-flow-test--git-blame-analyze
                  ai-code-flow-test--git-log-analyze))
    (let ((ai-code-use-compose-buffer nil)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions nil)
          (ai-code--suppress-org-summary-prompt t)
          (plain-reads 0) sent)
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (label &optional initial _candidates)
                   (when (ai-code--long-prompt-p initial)
                     (ert-fail (format "%s sent long prompt to ai-code-read-string: %s"
                                       flow label)))
                   ""))
                ((symbol-function 'read-string)
                 (lambda (_label &optional initial &rest _)
                   (cl-incf plain-reads)
                   initial))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
                ((symbol-function 'ai-code--send-prompt) (lambda (text) (setq sent text))))
        (with-temp-buffer (funcall flow)))
      (should (equal (list flow plain-reads) (list flow 1)))
      (should sent))))

(ert-deftest ai-code-flow-test-replay-keeps-verify-rules-without-observations ()
  "Retain mandatory rules across edits and retries without historical Git data."
  (with-temp-buffer
    (let ((ai-code--last-sent-prompt nil)
          (ai-code--last-prompt-request nil)
          (ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions nil)
          (target (current-buffer))
          sent)
      (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_ draft) draft))
                ((symbol-function 'ai-code-verify--capture-code-state)
                 (lambda (_) '(:root "/tmp/" :head "new-head" :status "")))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (text) (setq sent text)))
                ((symbol-function 'ai-code-backends-infra-current-buffer-session)
                 (lambda () target))
                ((symbol-function 'ai-code--live-session-buffer-p)
                 (lambda (_) t))
                ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                 (lambda (text buffer)
                   (should (eq target buffer))
                   (setq sent text))))
        (ai-code-verify--confirm-and-send "Inspect" '(:root "/tmp/" :head "old-head" :status ""))
        (should (string-search "old-head" sent))
        (should (string-search "new-head" sent))
        (should (equal ai-code--last-sent-prompt "Inspect"))
        (should-not (ai-code--write-prompt-to-file-and-send "Cancelled" #'ignore))
        (cl-letf (((symbol-function 'ai-code-compose-read)
                   (lambda (_ draft) (concat draft "!"))))
          (dotimes (_ 2) (ai-code-send-last-prompt)))
        (should (equal sent (concat "Inspect!!" ai-code-verify--mandatory-read-only-suffix
                                    ai-code-verify--mandatory-source-rule "\n")))
        (ai-code--confirm-and-send "Plain" "Unrelated" :force-compose t)
        (ai-code-send-last-prompt)
        (should (equal sent "Unrelated\n"))))))

(ert-deftest ai-code-flow-test-replay-restores-test-only-boundary ()
  "An edited acceptance request must still limit the agent to tests."
  (with-temp-buffer
    (let ((ai-code--last-sent-prompt nil)
          (ai-code--last-prompt-request nil)
          (ai-code-prompt-suffix-functions nil)
          sent)
      (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
                ((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Test it"))
                ((symbol-function 'ai-code-read-string) (lambda (&rest _) ""))
                ((symbol-function 'ai-code--acceptance-test-prompt) (lambda (&rest _) "Draft"))
                ((symbol-function 'ai-code--send-prompt) (lambda (_) t))
                ((symbol-function 'ai-code-backends-infra-current-buffer-session) #'current-buffer)
                ((symbol-function 'ai-code--live-session-buffer-p) (lambda (_) t))
                ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                 (lambda (text _) (setq sent text))))
        (ai-code--acceptance-test-stage "feature")
        (ai-code-send-last-prompt)
        (should (equal sent (concat "Test it" ai-code--acceptance-test-only-boundary "\n")))))))

(ert-deftest ai-code-flow-test-replay-selected-reviewer-keeps-source-policy ()
  "Carry the context review rule through an alternate transport and replay."
  (with-temp-buffer
    (let ((ai-code--last-sent-prompt nil)
          (ai-code--last-prompt-request nil)
          (ai-code-prompt-suffix-functions nil)
          (ai-code-prompt-preprocess-filepaths nil)
          first second)
      (cl-letf (((symbol-function 'ai-code--get-ai-code-prompt-file-path) #'ignore)
                ((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Review"))
                ((symbol-function 'ai-code-send--maybe-select-session-sender)
                 (lambda (_) (lambda (text) (setq first text))))
                ((symbol-function 'ai-code-backends-infra-current-buffer-session) #'current-buffer)
                ((symbol-function 'ai-code--live-session-buffer-p) (lambda (_) t))
                ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                 (lambda (text _) (setq second text))))
        (ai-code-verify--confirm-and-send
         "Draft" nil nil ai-code-verify--mandatory-context-rule "Pick reviewer")
        (ai-code-send-last-prompt)
        (should (equal first second))
        (should (equal second (concat "Review" ai-code-verify--mandatory-read-only-suffix
                                      ai-code-verify--mandatory-context-rule "\n")))))))

(provide 'test_ai-code-prompt-flow)

;;; test_ai-code-prompt-flow.el ends here
