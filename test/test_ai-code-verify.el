;;; test_ai-code-verify.el --- On-demand verification tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Regression coverage for state-free evidence-first verification.

;;; Code:

(require 'ert)
(require 'org)
(require 'cl-lib)
(require 'ai-code-verify)

(ert-deftest ai-code-verify-test-code-state-failures-are-unknown ()
  "An unavailable observation never becomes unchanged or a clean identity."
  (let ((state (ai-code-verify--capture-code-state "/nonexistent/verify-checkout/")))
    (should (plist-get state :error))
    (should-not (ai-code-verify--same-code-state-p state state))
    (should (string-match-p "unavailable" (ai-code-verify--code-state-text state))))
  (with-temp-buffer
    (should-error (ai-code-verify-check-code-state) :type 'user-error)))

(ert-deftest ai-code-verify-test-git-failure-does-not-produce-fingerprints ()
  "A failed diff is unavailable, never the hash of an empty success result."
  (cl-letf (((symbol-function 'magit-git-insert)
             (lambda (&rest arguments)
               (if (member "diff" arguments) 128
                 (insert "/tmp/checkout") 0))))
    (let ((state (ai-code-verify--capture-code-state temporary-file-directory)))
      (should (plist-get state :error))
      (should-not (plist-get state :staged))
      (should-not (plist-get state :unstaged)))))

(ert-deftest ai-code-verify-test-observation-cancel-and-send-failure ()
  "Neither cancellation nor failed transport replaces the recorded observation."
  (with-temp-buffer
    (setq-local ai-code-verify--last-code-state '(:head "previous"))
    (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) nil))
              ((symbol-function 'ai-code-verify--capture-code-state)
               (lambda (&rest _) (ert-fail "Do not reobserve cancelled Compose"))))
      (ai-code-verify--confirm-and-send "Review" '(:root "/tmp/repo/" :error "Unavailable"))
      (should (equal ai-code-verify--last-code-state '(:head "previous"))))
    (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Review"))
              ((symbol-function 'ai-code-verify--capture-code-state)
               (lambda (&rest _) '(:root "/tmp/repo/" :error "Unavailable")))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (&rest _) (error "Transport failed"))))
      (should-error
       (ai-code-verify--confirm-and-send "Review" '(:root "/tmp/repo/" :error "Unavailable")))
      (should (equal ai-code-verify--last-code-state '(:head "previous"))))))

(ert-deftest ai-code-verify-test-observation-stays-in-invoking-buffer ()
  "A sender that selects the session buffer does not receive the observation."
  (let ((origin (generate-new-buffer " *verify-origin*"))
        (session (generate-new-buffer " *verify-session*"))
        (state '(:root "/tmp/repo/" :head "abc" :status "")))
    (unwind-protect
        (with-current-buffer origin
          (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Review"))
                    ((symbol-function 'ai-code-verify--capture-code-state)
                     (lambda (&rest _) state))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (&rest _) (set-buffer session) t)))
            (ai-code-verify--confirm-and-send "Review" state))
          (should (equal (buffer-local-value 'ai-code-verify--last-code-state origin) state))
          (should-not (buffer-local-value 'ai-code-verify--last-code-state session)))
      (kill-buffer origin)
      (kill-buffer session))))

(ert-deftest ai-code-verify-test-declined-send-keeps-observation ()
  "Declining missing-session recovery returns nil and keeps the old baseline."
  (with-temp-buffer
    (setq-local ai-code-verify--last-code-state '(:head "previous"))
    (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Review"))
              ((symbol-function 'ai-code-verify--capture-code-state)
               (lambda (&rest _) '(:root "/tmp/repo/" :head "new" :status "")))
              ((symbol-function 'ai-code--insert-prompt) (lambda (&rest _) nil)))
      (ai-code-verify--confirm-and-send "Review" '(:root "/tmp/repo/" :head "new" :status ""))
      (should (equal ai-code-verify--last-code-state '(:head "previous"))))))

(ert-deftest ai-code-verify-test-pr-identity-and-note-instructions-survive-compose ()
  "Remote identity, freshness and note requirements survive prompt editing."
  (let (sent)
    (cl-letf (((symbol-function 'ai-code-compose-read) (lambda (&rest _) "Review"))
              ((symbol-function 'ai-code--insert-prompt) (lambda (p) (setq sent p))))
      (ai-code-verify--confirm-and-send "Review PR")
      (dolist (text '("base/head" "merge-base" "re-fetch"
                      "optional Org result summary"
                      "historical" "unverified"))
        (should (string-match-p (regexp-quote text) sent)))
      (should-not (string-search "Verification Notes" sent)))))

(defmacro ai-code-verify-test--with-org (content &rest body)
  "Evaluate BODY in a saved Org buffer containing CONTENT."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (setq buffer-file-name "/tmp/verify-work.org")
     (insert ,content)
     (org-mode)
     (goto-char (point-min))
     (re-search-forward "^\\*+ " nil t)
     (beginning-of-line)
     (set-buffer-modified-p nil)
     ,@body))


(ert-deftest ai-code-verify-test-pr-scope-accepts-any-change-url ()
  "Any nonblank URL is accepted, such as an Enterprise compare view."
  (let* ((url "https://prodgit.example.com/team/repo/compare/feature-1.91?expand=1")
         (scope (ai-code-verify--target-scope 'pr (concat "  " url "  "))))
    (should (string-match-p (regexp-quote (concat "URL: " url "\n")) scope))
    (should (string-match-p "compare view" scope)))
  (should-error (ai-code-verify--target-scope 'pr "   ") :type 'user-error)
  (should-error (ai-code-verify--target-scope 'pr nil) :type 'user-error))

(ert-deftest ai-code-verify-test-branch-scope-requires-repo-and-branch ()
  "Branch verification must identify an actual local branch and base."
  (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _) "/tmp/repo/"))
            ((symbol-function 'magit-get-current-branch) (lambda () "feature-x")))
    (let ((scope (ai-code-verify--target-scope 'branch)))
      (should (string-match-p "feature-x" scope))
      (should (string-match-p "merge-base...HEAD" scope))
      (should (string-match-p "staged/unstaged changes separately" scope))))
  (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _) nil))
            ((symbol-function 'magit-get-current-branch) (lambda () "feature-x")))
    (should-error (ai-code-verify--target-scope 'branch) :type 'user-error))
  (cl-letf (((symbol-function 'ai-code--git-root) (lambda (&optional _) "/tmp/repo/"))
            ((symbol-function 'magit-get-current-branch) (lambda () nil)))
    (should-error (ai-code-verify--target-scope 'branch) :type 'user-error)))

(ert-deftest ai-code-verify-test-pr-scope-no-local-repo ()
  "PR verification targets remote changes even without local Git checkout."
  (let ((ai-code-default-review-source 'gh-cli))
    (cl-letf (((symbol-function 'ai-code--git-root)
               (lambda (&optional _) (ert-fail "Must not inspect local Git"))))
      (let ((scope (ai-code-verify--target-scope
                    'pr "https://github.com/owner/repo/pull/23")))
        (should (string-match-p "GitHub PR or compare URL" scope))
        (should (string-match-p "base and head SHAs" scope))
        (should (string-match-p "gh CLI" scope)))))
  (should-error (ai-code-verify--target-scope 'pr "") :type 'user-error))

(ert-deftest ai-code-verify-test-org-context-can-reference-done-headline ()
  "A completed Org task can supply requirements without status updates."
  (ai-code-verify-test--with-org
      "* TODO Parent\n** DONE Child\nAcceptance: support old configs.\n"
    (forward-line 1)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car choices))))
      (let ((context (ai-code-verify--requirement-context)))
        (should (string-match-p "DONE Child" context))
        (should (string-match-p "support old configs" context))))
    (should (equal (org-get-todo-state) "DONE"))
    (should-not (buffer-modified-p))))

(ert-deftest ai-code-verify-test-selected-requirements-win-over-org ()
  "An explicit selection is authoritative over enclosing Org headlines."
  (ai-code-verify-test--with-org
      "* TODO Parent\nOnly verify this requirement.\nUnrelated context.\n"
    (goto-char (point-min))
    (search-forward "Only verify this requirement.")
    (set-mark (- (point) (length "Only verify this requirement.")))
    (cl-letf (((symbol-function 'use-region-p) (lambda () t)))
      (let ((context (ai-code-verify--requirement-context)))
        (should (string-match-p "Only verify" context))
        (should-not (string-match-p "Unrelated context" context))))))

(ert-deftest ai-code-verify-test-prompt-prioritizes-discussion ()
  "Investigate requirement fit and ask one useful question, not binary PASS."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () "Repository context")))
    (let ((prompt (ai-code-verify--prompt
                   "Current branch: feature-x"
                   "Fix retry when connection drops"
                   "Expected: exactly one retry")))
      (dolist (needle '("Fix retry when connection drops"
                        "Expected: exactly one retry"
                        "source-to-requirement-"
                        "counterexamples"
                        "not a one-shot PASS/FAIL"
                        "ask ONE"
                        "wait for the user's answer"
                        "In subsequent turns"
                        "The user decides"
                        "Do not commit, push, merge"))
        (should (string-match-p (regexp-quote needle) prompt))))))

(ert-deftest ai-code-verify-test-pr-without-explicit-requirements ()
  "When the PR itself supplies the problem, treat intent as provisional."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () nil)))
    (let ((prompt (ai-code-verify--prompt
                   "GitHub pull request: https://github.com/a/b/pull/2"
                   "" nil)))
      (should (string-match-p "linked issue" prompt))
      (should (string-match-p "ask the user to correct" prompt))
      (should (string-match-p "inferred intent" prompt)))))

(ert-deftest ai-code-verify-test-command-branch-requires-problem ()
  "Avoid an aimless branch review without any requirements context."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _) "Current branch"))
            ((symbol-function 'ai-code--git-root)
             (lambda (&optional _) "/tmp/project/"))
            ((symbol-function 'magit-get-current-branch)
             (lambda () "feature-x"))
            ((symbol-function 'ai-code-read-string)
             (lambda (&rest _) ""))
            ((symbol-function 'ai-code-compose-read)
             (lambda (_label prompt) prompt))
            ((symbol-function 'ai-code--insert-prompt)
             (lambda (&rest _) (ert-fail "Must not send without criteria"))))
    (with-temp-buffer
      (emacs-lisp-mode)
      (should-error (ai-code-verify-current-work) :type 'user-error))))

(ert-deftest ai-code-verify-test-command-branch-with-problem ()
  "Current branch and user problem drive the discussion."
  (let (sent)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Current branch"))
              ((symbol-function 'ai-code--git-root)
               (lambda (&optional _) "/tmp/project/"))
              ((symbol-function 'magit-get-current-branch)
               (lambda () "feature-x"))
              ((symbol-function 'ai-code-read-string)
               (lambda (&rest _) "Fix previous regression"))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () nil))
              ((symbol-function 'ai-code-compose-read)
               (lambda (_label prompt) prompt))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (p) (setq sent p))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (ai-code-verify-current-work)
        (should (string-match-p "Fix previous regression" sent))
        (should (string-match-p "feature-x" sent))
        (should (string-match-p "ONE" sent))))))

(ert-deftest ai-code-verify-test-command-pr-without-local-repo ()
  "PR verification asks for URL and can derive intent from linked issue."
  (let (sent)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "GitHub PR"))
              ((symbol-function 'ai-code-read-string)
               (lambda (label &rest _)
                 (if (string-match-p "URL" label)
                     "https://github.com/owner/repo/pull/9" "")))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () nil))
              ((symbol-function 'ai-code--git-root)
               (lambda (&optional _) (ert-fail "No repo required")))
              ((symbol-function 'ai-code-compose-read)
               (lambda (_label prompt) prompt))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (p) (setq sent p))))
      (with-temp-buffer
        (fundamental-mode)
        (ai-code-verify-current-work)
        (should (string-match-p "owner/repo/pull/9" sent))
        (should (string-match-p "linked issue" sent))))))

(ert-deftest ai-code-verify-test-read-only-suffix-suppression ()
  "Verification suppresses auto-commit suffixes but allows Org notes."
  (ai-code-verify-test--with-org "* TODO Fix regression\n"
    (let ((ai-code-prompt-suffix-functions '(ignore))
          (ai-code--suppress-org-summary-prompt nil)
          applied-suffixes applied-summary)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Current branch"))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feature-x"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) ""))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (_p)
                   (setq applied-suffixes ai-code-prompt-suffix-functions
                         applied-summary ai-code--suppress-org-summary-prompt))))
        (ai-code-verify-current-work)
        (should-not applied-suffixes)
        (should-not applied-summary)
        (should (equal ai-code-prompt-suffix-functions '(ignore)))
        (should-not ai-code--suppress-org-summary-prompt)
        (should-not (buffer-modified-p))
        (should (equal (org-get-todo-state) "TODO"))))))

(ert-deftest ai-code-verify-test-original-todo-handler-still-omits-done ()
  "Existing implementation action continues to omit completed tasks."
  (ai-code-verify-test--with-org "* DONE Finished\n"
    (should-not (ai-code--org-section-candidates))
    (should (ai-code--org-section-candidates t))))


(ert-deftest ai-code-verify-test-org-section-is-primary-requirement-no-reprompt ()
  "The current task section alone is enough to verify a branch."
  (ai-code-verify-test--with-org
      "* TODO Fix cache invalidation\nAcceptance: clear stale entries.\n"
    (let (sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Current branch"))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "fix-cache"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _)
                   (ert-fail "Do not ask for requirements already in task section")))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should (string-match-p "Selected task/requirements context" sent))
        (should (string-match-p "Fix cache invalidation" sent))
        (should (string-match-p "clear stale entries" sent))
        (should (string-match-p "STARTING POINT" sent))
        (should-not (string-match-p "No explicit problem statement was supplied" sent))
        (should (equal (org-get-todo-state) "TODO"))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-pr-selected-text-only-asks-url ()
  "Selected requirements drive PR verification without another text prompt."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/issue-notes.org")
    (insert "Must preserve old behavior.\nUnrelated follow-up.\n")
    (goto-char (point-min))
    (set-mark (+ (point) (length "Must preserve old behavior.")))
    (let (sent)
      (cl-letf (((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "GitHub PR"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (label &rest _)
                   (if (string-match-p "GitHub PR or compare URL" label)
                       "https://github.com/tninja/ai-code-interface.el/pull/541"
                     (ert-fail "Selected requirements should skip re-entry"))))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should (string-match-p "Selected requirements in" sent))
        (should (string-match-p "Must preserve old behavior" sent))
        (should-not (string-match-p "Unrelated follow-up" sent))
        (should (string-match-p "pull/541" sent))))))

(ert-deftest ai-code-verify-test-blank-selection-falls-back-to-org-section ()
  "Whitespace-only selections do not hide the useful task section."
  (ai-code-verify-test--with-org
      "* TODO Verify retry change\n   \nAcceptance: old API still works.\n"
    (forward-line 1)
    (set-mark (line-end-position))
    (cl-letf (((symbol-function 'use-region-p) (lambda () t))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car choices))))
      (let ((context (ai-code-verify--requirement-context)))
        (should (string-match-p "Verify retry change" context))
        (should (string-match-p "old API still works" context))
        (should-not (string-match-p "Selected requirements in" context))))))


(ert-deftest ai-code-verify-test-strict-read-only-boundaries ()
  "Verification may discuss fixes but must prohibit implementation edits."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () nil)))
    (let ((prompt (ai-code-verify--prompt
                   "Current branch: fix-bug"
                   "Ensure backwards compatibility"
                   nil)))
      (dolist (needle '("STRICT READ-ONLY INVESTIGATION"
                        "Never modify, create, delete"
                        "source code, test code"
                        "snapshots, fixtures"
                        "original Org task content"
                        "Do not commit, push, merge"
                        "stage, checkout, install dependencies"
                        "Never automatically implement"
                        "non-destructive"
                        "does not modify the repository"
                        "ask the user to perform it separately"
                        "DO NOT APPLY"
                        "separate actions"))
        (should (string-match-p (regexp-quote needle) prompt)))
      (should (string-match-p "If the user wants code changes" prompt)))))

(ert-deftest ai-code-verify-test-pr-also-strict-read-only ()
  "Read-only boundaries apply equally to PR investigation."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () nil)))
    (let ((prompt (ai-code-verify--prompt
                   "GitHub pull request: https://github.com/owner/repo/pull/5"
                   "" "A task section with acceptance criteria")))
      (should (string-match-p "STRICT READ-ONLY INVESTIGATION" prompt))
      (should (string-match-p "DO NOT APPLY" prompt))
      (should (string-match-p "PR comments" prompt)))))


(ert-deftest ai-code-verify-test-compose-edits-full-prompt ()
  "Users can inspect and change the complete Verify prompt before sending."
  (let ((ai-code-use-compose-buffer nil)
        draft label sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (prompt-label initial)
                 (setq label prompt-label
                       draft initial)
                 "Review only backwards compatibility and failure cases."))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt) (setq sent prompt))))
      (ai-code-verify--confirm-and-send "Original full verification prompt")
      (should (string-match-p "Edit Verify prompt" label))
      (should (equal draft "Original full verification prompt"))
      (should (string-prefix-p
               "Review only backwards compatibility and failure cases." sent))
      (should-not (string-match-p "Original full verification prompt" sent))
      (should (string-suffix-p
               ai-code-verify--mandatory-source-rule sent))
      (should (string-match-p "VERIFY MODE SAFETY RULE" sent)))))

(ert-deftest ai-code-verify-test-compose-cancel-does-not-send ()
  "Cancelling the compose buffer does not send a prompt."
  (cl-letf (((symbol-function 'ai-code-compose-read)
             (lambda (_label _initial) nil))
            ((symbol-function 'ai-code--insert-prompt)
             (lambda (_prompt) (ert-fail "Cancelled Verify must not send"))))
    (should-not (ai-code-verify--confirm-and-send "Review branch changes"))))

(ert-deftest ai-code-verify-test-compose-read-only-rule-survives-edit ()
  "Removing the original boundaries cannot omit the final safety rule."
  (let (sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (_label _initial)
                 "Only discuss the changed behavior."))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt) (setq sent prompt))))
      (ai-code-verify--confirm-and-send
       (ai-code-verify--prompt "Current branch: feature" "Fix bug" nil))
      (should (equal
               sent
               (concat "Only discuss the changed behavior."
                       ai-code-verify--mandatory-read-only-suffix
                       ai-code-verify--mandatory-source-rule)))
      (should (string-match-p "Do not create, edit, delete" sent))
      (should (string-match-p "Discuss proposed code fixes without implementing" sent)))))

(ert-deftest ai-code-verify-test-command-org-context-shown-in-compose ()
  "The compose buffer receives task context before any prompt is sent."
  (ai-code-verify-test--with-org
      "* TODO Preserve cache behavior\nAcceptance: old cache keys still work.\n"
    (let (draft sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Current branch"))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "fix-cache"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _)
                   (ert-fail "Do not ask to retype the task section")))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt)
                   (setq draft prompt)
                   (concat prompt "\nCheck legacy cache keys explicitly.")))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should (string-match-p "Preserve cache behavior" draft))
        (should (string-match-p "old cache keys still work" draft))
        (should (string-match-p "Check legacy cache keys explicitly" sent))
        (should (string-suffix-p ai-code-verify--mandatory-source-rule sent))
        (should (string-match-p "VERIFY MODE SAFETY RULE" sent))
        (should (equal (org-get-todo-state) "TODO"))
        (should-not (buffer-modified-p))))))


(ert-deftest ai-code-verify-test-original-human-sources-over-ai-summary ()
  "Branch review must trace human references rather than AI-derived context."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () nil)))
    (let ((prompt (ai-code-verify--prompt
                   "Current branch: fix-cache" ""
                   (concat "Task notes: AI summary says cache must be rewritten.\n"
                           "Original references: Slack thread, Radar 1234, "
                           "Splunk log, and meeting notes."))))
      (dolist (needle '("STARTING POINT"
                        "SOURCE OF TRUTH"
                        "Slack threads"
                        "Radar tickets"
                        "GitHub issues and PR discussions"
                        "meeting notes"
                        "Splunk logs are raw"
                        "resume summaries"
                        "NOT acceptance"
                        "never silently"
                        "original-source"
                        "source-to-requirement-"
                        "URLs or precise source locations"
                        "Tests and CI show implementation"))
        (should (string-match-p (regexp-quote needle) prompt)))
      (should (string-match-p "AI summary says cache must be rewritten" prompt)))))

(ert-deftest ai-code-verify-test-conflicting-or-unavailable-originals ()
  "Verify should disclose unavailable sources and ask about conflicting intent."
  (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
             (lambda () nil)))
    (let ((prompt (ai-code-verify--prompt
                   "GitHub pull request: https://github.com/owner/repo/pull/2"
                   "" nil)))
      (dolist (needle '("PR description may"
                        "AI-generated"
                        "check its provenance"
                        "later human"
                        "conflicting sources"
                        "ask for clarification"
                        "original references cannot"
                        "what remains unverified"))
        (should (string-match-p (regexp-quote needle) prompt))))))

(ert-deftest ai-code-verify-test-compose-cannot-omit-original-source-rule ()
  "Edited prompts still require comparison with original human references."
  (let (sent)
    (cl-letf (((symbol-function 'ai-code-compose-read)
               (lambda (_label _initial) "Only check generated design notes."))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt) (setq sent prompt))))
      (ai-code-verify--confirm-and-send "Initial source-of-truth instructions")
      (should (string-suffix-p ai-code-verify--mandatory-source-rule sent))
      (should (string-match-p "original human-provided requirements" sent))
      (should (string-match-p "not intermediate AI-generated summaries" sent))
      (should (string-match-p "VERIFY MODE SAFETY RULE" sent)))))


(ert-deftest ai-code-verify-test-org-summary-opt-in-appends-verification-notes ()
  "Accepted Verify prompts reuse the Org summary question and only append notes."
  (ai-code-verify-test--with-org
      "* TODO Fix retry\nHuman requirement: retry once.\n"
    (let ((ai-code-prompt-preprocess-filepaths nil)
          (ai-code-prompt-suffix-functions '(ignore))
          sent question)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest args)
                   (if (equal prompt "Org summary format: ")
                       (progn (should question) (nth 5 args))
                     "Current branch")))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "fix-retry"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) (ert-fail "Existing Org context is sufficient")))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt) (setq question prompt) t))
                ((symbol-function 'read-string)
                 (lambda (prompt _initial _history default)
                   (should question)
                   (should (string-prefix-p "Org summary language" prompt))
                   (should (equal default "English"))
                   "  简体中文  "))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should (equal question "Append result summary to current section? "))
        (should (string-match-p "After completing, append a result summary" sent))
        (should (string-match-p "at the end of section" sent))
        (should (string-match-p "Fix retry" sent))
        (should (string-search "Write the summary prose and heading titles in 简体中文." sent))
        (should (string-match-p "OPTIONAL ORG WRITEBACK" sent))
        (should (string-match-p "Only after the user explicitly finishes" sent))
        (should (string-match-p "org-result-summary\\.v1\\.md" sent))
        (should (string-match-p "specific verification verdict" sent))
        (should-not (string-search "Verification Notes" sent))
        (should (string-match-p "original human reference" sent))
        (should (string-match-p "VERIFY MODE SAFETY RULE" sent))
        (should (equal ai-code-prompt-suffix-functions '(ignore)))
        (should (equal (org-get-todo-state) "TODO"))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-org-summary-declined-stays-read-only ()
  "Declining optional notes never appends a write instruction."
  (ai-code-verify-test--with-org
      "* DONE Existing task\nOriginal issue: preserve old behavior.\n"
    (let ((ai-code-prompt-preprocess-filepaths nil)
          sent asked)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Current branch"))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "preserve-behavior"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) (ert-fail "Org task is sufficient")))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'y-or-n-p)
                 (lambda (_prompt) (setq asked t) nil))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should asked)
        (should (string-match-p "If there is no appended summary instruction" sent))
        (should-not (string-match-p "After completing, append a result summary" sent))
        (should (equal (org-get-todo-state) "DONE"))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-org-summary-targets-selected-ancestor ()
  "An untemplated Verify summary targets the explicit ancestor task."
  (ai-code-verify-test--with-org
      "* TODO Parent requirement\n** TODO Child\nDetails.\n"
    (forward-line 1)
    (let ((ai-code-prompt-preprocess-filepaths nil)
          sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest _)
                   (if (equal prompt "Org summary format: ")
                       "No template"
                     "Current branch")))
                ((symbol-function 'ai-code--implement-todo--get-org-todo-section-info)
                 (lambda (&rest _)
                   (list :heading-line "* TODO Parent requirement"
                         :content "Original human requirement"
                         :inlined t :line-number 1 :end-line-number 3)))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _) "/tmp/project/"))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feature"))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) prompt))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'read-string) (lambda (&rest _) "English"))
                ((symbol-function 'ai-code--write-prompt-to-file-and-send)
                 (lambda (prompt) (setq sent prompt))))
        (ai-code-verify-current-work)
        (should (string-match-p "end of section \"TODO Parent requirement\"" sent))
        (should (string-match-p "after line 3" sent))
        (should (string-search "Only after the user explicitly finishes" sent))
        (should (string-search "VERIFY MODE SAFETY RULE" sent))
        (should-not (string-search "org-result-summary.v1.md" sent))
        (should-not (string-match-p "end of section \"TODO Child\"" sent))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-cancel-compose-skips-summary-question ()
  "A cancelled Compose edit must not ask about writing to the task file."
  (ai-code-verify-test--with-org
      "* TODO Verify behavior\nOriginal reference: issue #1.\n"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Current branch"))
              ((symbol-function 'ai-code--git-root)
               (lambda (&optional _) "/tmp/project/"))
              ((symbol-function 'magit-get-current-branch)
               (lambda () "feature"))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () nil))
              ((symbol-function 'ai-code-compose-read)
               (lambda (_label _prompt) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Cancelled Verify must not ask to append")))
              ((symbol-function 'ai-code--write-prompt-to-file-and-send)
               (lambda (_prompt) (ert-fail "Cancelled Verify must not send"))))
      (ai-code-verify-current-work)
      (should-not (buffer-modified-p)))))

(ert-deftest ai-code-verify-test-generate-document-uses-all-sources ()
  "Deployment verification prompt targets DIR/verify.org with every source."
  (let (sent dir-default)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car choices)))
              ((symbol-function 'read-directory-name)
               (lambda (_prompt &optional dir &rest _)
                 (setq dir-default dir)
                 "/tmp/out/"))
              ((symbol-function 'ai-code-read-string)
               (lambda (prompt &rest _)
                 (if (string-match-p "environment" prompt)
                     "test: https://test.example.com"
                   "https://example.org/spec.md")))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (p &rest _) (setq sent p))))
      (ai-code-verify-test--with-org
          "* TODO Support CORS preflight\nOPTIONS must return 204.\n"
        (ai-code-verify-generate-deployment-document)))
    (should (equal dir-default "/tmp/"))
    (should (string-match-p "/tmp/out/verify\\.org" sent))
    (should (string-match-p "OPTIONS must return 204" sent))
    (should (string-match-p "https://example\\.org/spec\\.md" sent))
    (should (string-match-p "Target environment(s): test: https://test\\.example\\.com" sent))
    (should (string-match-p "deployment verification" sent))
    (should (string-match-p "unit tests and CI cannot" sent))
    (should (string-match-p "production" sent))
    (should (string-search ai-code--org-document-figure-rule sent))
    (should (string-search ":exports results" sent))
    (should-not (string-search ":exports both" sent))
    (should (string-search "its rendered figure files" sent))
    (should (string-match-p "AI coding session" sent))
    (should (string-match-p "PASS" sent))
    (should (string-match-p "link" sent))))

(ert-deftest ai-code-verify-test-generate-document-optional-sources ()
  "Without task context or documents, rely on the session context only."
  (let (sent)
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (&rest _) "/tmp/out"))
              ((symbol-function 'ai-code-read-string)
               (lambda (&rest _) ""))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (p &rest _) (setq sent p))))
      (with-temp-buffer
        (fundamental-mode)
        (ai-code-verify-generate-deployment-document)))
    (should (string-match-p "/tmp/out/verify\\.org" sent))
    (should (string-match-p "AI coding session" sent))
    (should-not (string-match-p "Task context" sent))
    (should-not (string-match-p "Target environment" sent))
    (should-not (string-match-p "User-provided documents" sent))))

(ert-deftest ai-code-verify-test-deployment-context-and-evidence ()
  "Ask for the environment and preserve task context in the editable prompt."
  (ai-code-verify-test--with-org
      "* DONE Support CORS\nOPTIONS must return 204.\n"
    (let ((ai-code-default-review-source 'gh-cli)
          (ai-code-prompt-suffix-functions '(ignore))
          draft sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _) (car choices)))
                ((symbol-function 'ai-code-read-string)
                 (lambda (label &optional initial &rest _)
                   (cond
                    ((string-match-p "URL" label)
                     (should (equal initial "https://example.org/pull/1"))
                     initial)
                    ((string-match-p "environment" label) " QA ")
                    (t (ert-fail "Unexpected input prompt")))))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt)
                   (setq draft prompt)
                   "Edited deployment question"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt)
                   (should-not ai-code-prompt-suffix-functions)
                   (setq sent prompt))))
        (ai-code-verify-deployment "https://example.org/pull/1")
        (dolist (needle '("https://example.org/pull/1" "QA" "gh CLI"
                          "OPTIONS must return 204" "Merge status"
                          "deployed revision" "Runtime behavior"
                          "partial rollout" "production" "UNVERIFIED"))
          (should (string-search needle draft)))
        (should (string-prefix-p "Edited deployment question" sent))
        (should (string-search ai-code-verify--mandatory-deployment-rule sent))
        (should (string-search ai-code-verify--mandatory-read-only-suffix sent))
        (should (string-suffix-p ai-code-verify--mandatory-source-rule sent))
        (should (equal (org-get-todo-state) "DONE"))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-deployment-rejects-blank-target ()
  "Do not send a deployment verification without a change and environment."
  (dolist (answers '((" " "QA") ("https://example.org/pull/1" " ")))
    (with-temp-buffer
      (let ((remaining answers))
        (cl-letf (((symbol-function 'ai-code-read-string)
                   (lambda (&rest _) (pop remaining)))
                  ((symbol-function 'ai-code-compose-read)
                   (lambda (&rest _) (ert-fail "Invalid target reached Compose")))
                  ((symbol-function 'ai-code--insert-prompt)
                   (lambda (&rest _) (ert-fail "Invalid target was sent"))))
          (should-error (ai-code-verify-deployment) :type 'user-error))))))

(ert-deftest ai-code-verify-test-deployment-compose-cancellation ()
  "Cancelling deployment Compose has no send side effects."
  (with-temp-buffer
    (let ((ai-code-default-review-source 'github-mcp))
      (cl-letf (((symbol-function 'ai-code-read-string)
                 (lambda (label &rest _)
                   (if (string-match-p "URL" label)
                       "https://example.org/commit/abc" "QA")))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt)
                   (should (string-search "GitHub MCP" prompt))
                   (should (string-search "/commit/abc" prompt))
                   nil))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _) (ert-fail "Cancelled deployment was sent"))))
        (ai-code-verify-deployment)))))

(ert-deftest ai-code-verify-test-context-uses-existing-sources ()
  "Verify claims using task and repository context without code-state checks."
  (ai-code-verify-test--with-org
      "* TODO Investigate outage\nSlack: https://example.org/thread/1\n"
    (let ((ai-code-default-review-source 'gh-cli)
          (ai-code-prompt-suffix-functions '(ignore))
          draft sent)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _) (car choices)))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () "Stored context: Radar 123"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) (ert-fail "Existing context is sufficient")))
                ((symbol-function 'ai-code-verify--capture-code-state)
                 (lambda (&rest _) (ert-fail "Context is not a code-state review")))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt)
                   (setq draft prompt)
                   "Edited context question"))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt)
                   (should-not ai-code-prompt-suffix-functions)
                   (setq sent prompt))))
        (ai-code-verify-context)
        (dolist (needle '("https://example.org/thread/1" "Radar 123"
                          "gh CLI" "UNVERIFIED" "source links"))
          (should (string-search needle draft)))
        (should (string-prefix-p "Edited context question" sent))
        (should (string-search ai-code-verify--mandatory-read-only-suffix sent))
        (should (string-suffix-p ai-code-verify--mandatory-context-rule sent))
        (should-not (string-search "CODE STATE:" sent))
        (should (equal (org-get-todo-state) "TODO"))
        (should-not (buffer-modified-p))))))

(ert-deftest ai-code-verify-test-org-file-and-none-scopes ()
  "Verify can use a whole Org file or ask for requirements without context."
  (dolist (scope '("Whole Org file" "None (no context)"))
    (ai-code-verify-test--with-org
        "Preamble context\n* TODO Task\nTask detail\n* Other task\nOther detail\n"
      (forward-line 1)
      (let ((whole-file (equal scope "Whole Org file"))
            (ai-code-org-section-inline-max-lines 10)
            sent)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt choices &rest _)
                     (if (equal prompt "Select Org section scope: ")
                         (progn (should (member scope choices)) scope)
                       "Current branch")))
                  ((symbol-function 'ai-code--git-root)
                   (lambda (&optional _) "/tmp/project/"))
                  ((symbol-function 'magit-get-current-branch)
                   (lambda () "feature"))
                  ((symbol-function 'ai-code-read-string)
                   (lambda (label &rest _)
                     (should-not whole-file)
                     (should (string-prefix-p "Problem / requirements" label))
                     "Verify manually entered requirement."))
                  ((symbol-function 'ai-code--format-repo-context-info)
                   (lambda ()
                     (should whole-file)
                     "Stored repository context"))
                  ((symbol-function 'ai-code-compose-read)
                   (lambda (_label prompt) prompt))
                  ((symbol-function 'ai-code--insert-prompt)
                   (lambda (prompt)
                     (should-not ai-code--org-summary-anchor)
                     (setq sent prompt))))
          (ai-code-verify-current-work)
          (if whole-file
              (progn
                (should (string-search "Preamble context" sent))
                (should (string-search "Other detail" sent)))
            (should (string-search "Verify manually entered requirement." sent))
            (should-not (string-search "Task detail" sent))))
        (should (string-search "VERIFY MODE SAFETY RULE" sent))))))

(ert-deftest ai-code-verify-test-context-manual-input-and-cancel ()
  "Use manual context when none is captured and respect Compose cancellation."
  (with-temp-buffer
    (let (draft sent)
      (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) " Jira ABC-123 "))
                ((symbol-function 'ai-code-compose-read)
                 (lambda (_label prompt) (setq draft prompt) nil))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (&rest _) (setq sent t))))
        (ai-code-verify-context)
        (should (string-search "Jira ABC-123" draft))
        (should-not sent)))))

(ert-deftest ai-code-verify-test-context-rejects-blank-input ()
  "Do not start a context investigation without any supplied context."
  (with-temp-buffer
    (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
               (lambda () nil))
              ((symbol-function 'ai-code-read-string)
               (lambda (&rest _) " "))
              ((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (ert-fail "Blank context reached Compose"))))
      (should-error (ai-code-verify-context) :type 'user-error))))

(ert-deftest ai-code-verify-test-section-independent-agent-and-sibling-result ()
  "Verify only the innermost section and send to the chosen live session."
  (let* ((contents "* Parent\n** DONE Analysis\nClaim under review.\n*** Details\nEvidence.\n** Next\nUnrelated text.\n")
         (file (make-temp-file "ai-code-verify-section-" nil ".org" contents))
         (reviewer (generate-new-buffer " *verify-reviewer*"))
         draft sent)
    (unwind-protect
        (with-temp-buffer
          (insert-file-contents file)
          (setq buffer-file-name file)
          (org-mode)
          (goto-char (point-min))
          (search-forward "Claim under review.")
          (set-buffer-modified-p nil)
          (let ((ai-code-prompt-suffix-functions '(ignore)))
            (cl-letf (((symbol-function 'ai-code-compose-read)
                       (lambda (_label prompt)
                         (setq draft prompt)
                         "Check the accuracy independently."))
                      ((symbol-function 'ai-code-send--select-session)
                       (lambda (&optional _prompt) reviewer))
                      ((symbol-function 'ai-code-backends-infra-session-buffers)
                       (lambda () (list reviewer)))
                      ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                       (lambda (prompt buffer)
                         (should (eq buffer reviewer))
                         (setq sent prompt)))
                      ((symbol-function 'ai-code--insert-prompt)
                       (lambda (prompt &optional send-function)
                         (should ai-code--suppress-org-summary-prompt)
                         (should-not ai-code-prompt-suffix-functions)
                         (should ai-code--prompt-already-edited)
                         (funcall send-function prompt))))
              (ai-code-verify-org-section)))
          (dolist (needle (list file "Analysis" "Parent" "lines 2-5"
                               "independent" "same heading level"))
            (should (string-search needle draft)))
          (should (string-prefix-p "Check the accuracy independently." sent))
          (should (string-search file sent))
          (should (string-search "same heading level" sent))
          (should (string-search "CONFIRMED" sent))
          (should (string-search "UNVERIFIED" sent))
          (should (string-search "Do not modify" sent))
          (should-not (string-search "Unrelated text" sent))
          (should (equal contents (buffer-string)))
          (should-not (buffer-modified-p)))
      (kill-buffer reviewer)
      (delete-file file))))

(ert-deftest ai-code-verify-test-section-accepting-draft-appends-rule-once ()
  "Accepting the Compose draft unchanged appends the mandatory rule once."
  (let* ((contents "* Parent\n** Analysis\nClaim under review.\n")
         (file (make-temp-file "ai-code-verify-section-once-" nil ".org" contents))
         (reviewer (generate-new-buffer " *verify-reviewer-once*"))
         label draft sent)
    (unwind-protect
        (with-temp-buffer
          (insert-file-contents file)
          (setq buffer-file-name file)
          (org-mode)
          (goto-char (point-min))
          (search-forward "Claim under review.")
          (set-buffer-modified-p nil)
          (cl-letf (((symbol-function 'ai-code-compose-read)
                     (lambda (compose-label prompt)
                       (setq label compose-label
                             draft prompt)
                       prompt))
                    ((symbol-function 'ai-code-send--select-session)
                     (lambda (&optional _prompt) reviewer))
                    ((symbol-function 'ai-code-backends-infra-session-buffers)
                     (lambda () (list reviewer)))
                    ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                     (lambda (prompt buffer)
                       (should (eq buffer reviewer))
                       (setq sent prompt)))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (prompt &optional send-function)
                       (funcall send-function prompt))))
            (ai-code-verify-org-section))
          (should (string-search "mandatory rule appended" label))
          (should-not (string-search "ORG SECTION VERIFICATION RULE (mandatory):" draft))
          (let ((first (string-search "ORG SECTION VERIFICATION RULE (mandatory):" sent)))
            (should first)
            (should-not (string-search "ORG SECTION VERIFICATION RULE (mandatory):"
                                       sent (1+ first)))))
      (kill-buffer reviewer)
      (delete-file file))))

(ert-deftest ai-code-verify-test-section-requires-live-session-before-compose ()
  "Reject missing sessions before opening Compose so user edits are not lost."
  (ai-code-verify-test--with-org "* Analysis\nClaim.\n"
    (cl-letf (((symbol-function 'file-readable-p) (lambda (_) t))
              ((symbol-function 'ai-code-backends-infra-session-buffers)
               (lambda () nil))
              ((symbol-function 'ai-code-compose-read)
               (lambda (&rest _) (ert-fail "Missing session reached Compose")))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (&rest _) (ert-fail "Missing session sent prompt"))))
      (should-error (ai-code-verify-org-section) :type 'user-error))))

(ert-deftest ai-code-verify-test-section-cancel-does-not-pick-or-send ()
  "Cancellation must not select a session or send a verification."
  (let ((reviewer (generate-new-buffer " *verify-reviewer-cancel*")))
    (unwind-protect
        (ai-code-verify-test--with-org "* Analysis\nClaim.\n"
          (cl-letf (((symbol-function 'file-readable-p) (lambda (_) t))
                    ((symbol-function 'ai-code-backends-infra-session-buffers)
                     (lambda () (list reviewer)))
                    ((symbol-function 'ai-code-compose-read) (lambda (&rest _) nil))
                    ((symbol-function 'ai-code-send--select-session)
                     (lambda (&rest _) (ert-fail "Cancelled verification picked a session")))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (&rest _) (ert-fail "Cancelled verification was sent"))))
            (ai-code-verify-org-section)))
      (kill-buffer reviewer))))

(ert-deftest ai-code-verify-test-section-uses-shared-gateway ()
  "Blank Compose output reaches the gateway but never selects or sends."
  (let ((reviewer (generate-new-buffer " *verify-reviewer-gateway*"))
        (gateway-calls 0)
        gateway-arguments)
    (unwind-protect
        (ai-code-verify-test--with-org "* Analysis\nClaim.\n"
          (cl-letf (((symbol-function 'file-readable-p) (lambda (_) t))
                    ((symbol-function 'ai-code-backends-infra-session-buffers)
                     (lambda () (list reviewer)))
                    ((symbol-function 'ai-code-compose-read)
                     (lambda (&rest _) "  "))
                    ((symbol-function 'ai-code-send--select-session)
                     (lambda (&rest _) (ert-fail "Blank prompt selected a reviewer")))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (&rest _) (ert-fail "Blank prompt was sent")))
                    ((symbol-function 'ai-code--confirm-and-send)
                     (lambda (&rest args)
                       (cl-incf gateway-calls)
                       (setq gateway-arguments args)
                       nil)))
            (should-not (ai-code-verify-org-section))
            (should (= gateway-calls 1))
            (should (plist-get (nthcdr 2 gateway-arguments) :force-compose))
            (should (plist-get (nthcdr 2 gateway-arguments) :resolve-send-function))))
      (kill-buffer reviewer))))

(ert-deftest ai-code-verify-test-section-drift-aborts-before-reviewer-selection ()
  "Changes made while Compose is open abort before reviewer selection."
  (let ((reviewer (generate-new-buffer " *verify-reviewer-drift*"))
        (selected nil)
        (sent nil))
    (unwind-protect
        (ai-code-verify-test--with-org "* Analysis\nClaim.\n"
          (cl-letf (((symbol-function 'file-readable-p) (lambda (_) t))
                    ((symbol-function 'ai-code-backends-infra-session-buffers)
                     (lambda () (list reviewer)))
                    ((symbol-function 'ai-code-compose-read)
                     (lambda (&rest _)
                       (goto-char (point-max))
                       (insert "Changed during Compose.\n")
                       "Review the section"))
                    ((symbol-function 'ai-code-send--select-session)
                     (lambda (&rest _) (setq selected t) reviewer))
                    ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                     (lambda (&rest _) (setq sent t))))
            (should-error (ai-code-verify-org-section) :type 'user-error)
            (should-not selected)
            (should-not sent)))
      (kill-buffer reviewer))))

(ert-deftest ai-code-verify-test-section-requires-saved-org-heading ()
  "Reject non-Org buffers, unsaved changes and text before the first heading."
  (with-temp-buffer
    (should-error (ai-code-verify-org-section) :type 'user-error))
  (ai-code-verify-test--with-org "Preamble\n* Analysis\nClaim.\n"
    (cl-letf (((symbol-function 'file-readable-p) (lambda (_) t)))
      (goto-char (point-min))
      (should-error (ai-code-verify-org-section) :type 'user-error)
      (goto-char (point-max))
      (set-buffer-modified-p t)
      (should-error (ai-code-verify-org-section) :type 'user-error))))

(ert-deftest ai-code-verify-test-prompt-guards-against-test-and-gate-gaming ()
  "Verify prompts should inspect test weakening, gate changes, and new deps."
  (let ((prompt (ai-code-verify--prompt "Current branch: feature" "Fix bug" nil)))
    (dolist (required '("deleted, skipped, or weakened"
                        "linter/type suppressions or CI/gate changes"
                        "newly added dependencies are real and justified"))
      (should (string-match-p (regexp-quote required) prompt)))))

(ert-deftest ai-code-verify-test-current-work-routes-to-selected-independent-session ()
  "When 2+ live sessions exist, branch Verify can send to a chosen reviewer."
  (let ((author (generate-new-buffer " *verify-author*"))
        (reviewer (generate-new-buffer " *verify-reviewer*"))
        (state '(:root "/tmp/repo/" :head "abc" :staged "s" :unstaged "u"
                 :status "" :unsaved nil))
        routed)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (prompt collection &rest _)
                       (if (string-prefix-p "Verify changes in:" prompt)
                           "Current branch"
                         (should (equal prompt "Verify with session: "))
                         (should (equal collection
                                        (list (buffer-name reviewer)
                                              (buffer-name author))))
                         (car collection))))
                    ((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _) "/tmp/repo/"))
                    ((symbol-function 'ai-code--git-root)
                     (lambda (&optional _) "/tmp/repo/"))
                    ((symbol-function 'magit-get-current-branch)
                     (lambda () "feat/test"))
                    ((symbol-function 'ai-code-read-string)
                     (lambda (&rest _) "Ensure auth retry works"))
                    ((symbol-function 'ai-code-verify--capture-code-state)
                     (lambda (_root) state))
                    ((symbol-function 'ai-code-compose-read)
                     (lambda (_label initial) initial))
                    ((symbol-function 'ai-code-backends-infra-session-buffers)
                     (lambda () (list author reviewer)))
                    ((symbol-function 'ai-code-backends-infra--project-sessions)
                     (lambda (_source) (list author reviewer)))
                    ((symbol-function 'ai-code-backends-infra-current-buffer-session)
                     (lambda () author))
                    ((symbol-function 'ai-code--insert-prompt)
                     (lambda (text &optional send-fn)
                       (should (functionp send-fn))
                       (funcall send-fn text)))
                    ((symbol-function 'ai-code--send-prompt-to-session-buffer)
                     (lambda (text buffer)
                       (setq routed (list buffer text))
                       t)))
            (ai-code-verify-current-work)
            (should (eq (car routed) reviewer))
            (should (string-match-p "VERIFY MODE SAFETY RULE" (cadr routed)))
            (should (equal ai-code-verify--last-code-state state))))
      (kill-buffer author)
      (kill-buffer reviewer))))

(provide 'test_ai-code-verify)

;;; test_ai-code-verify.el ends here
