;;; test_ai-code-github.el --- Tests for ai-code-github.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for the ai-code-github module, especially review-source selection
;; and prompt generation flows.

;;; Code:

(require 'ert)
(require 'ai-code-github)
(require 'ai-code-git)
(require 'ai-code-harness)
(require 'ai-code-prompt-mode)

(declare-function difftastic-magit-diff "difftastic" ())

(defun ai-code-test--run-pull-or-review-diff-file (choice pr-url &optional review-mode-choice)
  "Run `ai-code-pull-or-review-diff-file' with CHOICE and optional PR-URL.
REVIEW-MODE-CHOICE is used for review mode selection when prompted.
Return (CAPTURED-PROMPT DIFF-CALLED)."
  (let* ((captured-prompt nil)
         (diff-called nil)
         (completing-read-results (delq nil (list choice review-mode-choice))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args)
                   (let ((selected (car completing-read-results)))
                     (setq completing-read-results (cdr completing-read-results))
                     selected)))
                ((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional initial-input &rest _args)
                   (if (string-match-p "URL:" prompt)
                       pr-url
                     initial-input)))
                ((symbol-function 'ai-code--insert-prompt)
                 (lambda (prompt) (setq captured-prompt prompt)))
                ((symbol-function 'ai-code--magit-generate-feature-branch-diff-file)
                 (lambda () (setq diff-called t))))
        (ai-code-pull-or-review-diff-file)))
    (list captured-prompt diff-called)))

(defun ai-code-test--sent-prompt-for-review-mode (review-mode-choice)
  "Return the sent prompt and Grill questions for REVIEW-MODE-CHOICE."
  (let ((ai-code-default-review-source 'github-mcp)
        (ai-code-grill-me-enabled t)
        (ai-code-prompt-preprocess-filepaths nil)
        (ai-code-prompt-suffix-functions
         '(ai-code--grill-me-suffix-provider))
        (this-command 'ai-code-pull-or-review-diff-file)
        captured-prompt
        grill-questions)
    (with-temp-buffer
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) review-mode-choice))
                ((symbol-function 'ai-code-read-string)
                 (lambda (prompt &optional initial-input &rest _args)
                   (if (string-match-p "URL:" prompt)
                       "https://github.com/acme/demo/pull/123"
                     initial-input)))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input &rest _args)
                   initial-input))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (push prompt grill-questions)
                   t))
                ((symbol-function 'ai-code--get-ai-code-prompt-file-path)
                 (lambda () nil))
                ((symbol-function 'ai-code--send-prompt)
                 (lambda (prompt) (setq captured-prompt prompt))))
        (ai-code-pull-or-review-diff-file)))
    (list captured-prompt (nreverse grill-questions))))

(ert-deftest ai-code-test-pr-review-prompt-demands-evidence-for-both-sources ()
  "Both review backends should ask for verifiable, actionable findings."
  (dolist (source '(github-mcp gh-cli))
    (let ((prompt (ai-code--build-pr-review-init-prompt
                   source "https://github.com/acme/demo/pull/123")))
      (dolist (required '("Evidence-backed PR review"
                          "original human"
                          "base/head"
                          "failure scenario"
                          "file:line"
                          "confidence"
                          "Pre-existing"
                          "needs confirmation"
                          "no actionable findings"))
        (should (string-match-p (regexp-quote required) prompt)))
      (should (string-match-p
               (regexp-quote "https://github.com/acme/demo/pull/123")
               prompt))
      (should (string-match-p
               (regexp-quote (if (eq source 'github-mcp)
                                 "Use GitHub MCP server"
                               "Use gh CLI tool"))
               prompt))
      (should (string-match-p "no need to make code change"
                              (downcase prompt))))))

(ert-deftest ai-code-test-pr-review-prompt-prioritizes-real-regressions ()
  "Review should screen noisy reports and separate introduced from old bugs."
  (let ((prompt (ai-code--build-pr-review-init-prompt
                 'github-mcp "https://github.com/acme/demo/pull/123")))
    (dolist (required '("root cause" "actual control flow" "style-only"
                        "speculative" "Introduced by PR" "duplicate"
                        "Unknown" "not inspected" "existing CI"))
      (should (string-match-p (regexp-quote required) prompt)))))

(ert-deftest ai-code-test-pr-review-evidence-rules-only-affect-pr-review ()
  "Other GitHub analysis actions should retain their own prompts."
  (let ((review (ai-code--build-pr-init-prompt
                 'gh-cli "https://github.com/acme/demo/pull/123" 'review-pr))
        (feedback (ai-code--build-pr-init-prompt
                   'gh-cli "https://github.com/acme/demo/pull/123"
                   'check-feedback))
        (ci (ai-code--build-pr-init-prompt
             'gh-cli "https://github.com/acme/demo/pull/123"
             'review-ci-checks)))
    (should (string-match-p "Evidence-backed PR review" review))
    (should-not (string-match-p "Evidence-backed PR review" feedback))
    (should-not (string-match-p "Evidence-backed PR review" ci))
    (should (string-match-p "unresolved feedback" feedback))
    (should (string-match-p "CI checks" ci))))

(ert-deftest ai-code-test-pr-review-prompt-has-single-numbered-step-list ()
  "The review prompt should number its steps once, ending with the analysis note.
Two overlapping lists would give the agent conflicting reporting rules."
  (let ((prompt (ai-code--build-pr-review-init-prompt
                 'gh-cli "https://github.com/acme/demo/pull/123"))
        (numbers nil)
        (start 0))
    (while (string-match "^\\([0-9]+\\)\\. " prompt start)
      (push (string-to-number (match-string 1 prompt)) numbers)
      (setq start (match-end 0)))
    (setq numbers (nreverse numbers))
    (should (equal numbers (number-sequence 1 (length numbers))))
    (should (string-match-p
             (concat "^" (number-to-string (length numbers)) "\\. "
                     (regexp-quote ai-code-github--analysis-only-note) "$")
             prompt))
    (should (string-match-p "overall assessment" prompt))))

(ert-deftest ai-code-test-pull-or-review-diff-file-grills-only-selected-review-modes ()
  "Only selected GitHub review modes should offer the Grill harness."
  (dolist (review-mode-choice '("Investigate issue"
                                "Review the PR"
                                "Resolve merge conflict"))
    (pcase-let ((`(,sent-prompt ,grill-questions)
                 (ai-code-test--sent-prompt-for-review-mode
                  review-mode-choice)))
      (should (equal grill-questions '("Grill me before acting? ")))
      (should (string-match-p "prompt/grilling\\.v1\\.md" sent-prompt))))
  (pcase-let ((`(,sent-prompt ,grill-questions)
               (ai-code-test--sent-prompt-for-review-mode
                "Review GitHub CI checks")))
    (should-not grill-questions)
    (should-not (string-match-p "prompt/grilling\\.v1\\.md" sent-prompt))))

(ert-deftest ai-code-test-action-choice-returns-github-mcp-when-default-set ()
  "When `ai-code-default-review-source' is `github-mcp', return it directly."
  (let ((ai-code-default-review-source 'github-mcp)
        (completing-read-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (setq completing-read-called t)
                 "Use GitHub MCP server")))
      (should (eq (ai-code--pull-or-review-action-choice) 'github-mcp))
      (should-not completing-read-called))))

(ert-deftest ai-code-test-action-choice-returns-gh-cli-when-default-set ()
  "When `ai-code-default-review-source' is `gh-cli', return it directly."
  (let ((ai-code-default-review-source 'gh-cli)
        (completing-read-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (setq completing-read-called t)
                 "Use gh CLI tool")))
      (should (eq (ai-code--pull-or-review-action-choice) 'gh-cli))
      (should-not completing-read-called))))

(ert-deftest ai-code-test-action-choice-prompts-when-default-nil ()
  "When `ai-code-default-review-source' is nil, use `completing-read'."
  (let ((ai-code-default-review-source nil)
        (completing-read-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args)
                 (setq completing-read-called t)
                 "Use GitHub MCP server")))
      (should (eq (ai-code--pull-or-review-action-choice) 'github-mcp))
      (should completing-read-called))))

(ert-deftest ai-code-test-pull-or-review-message-displays-config-hint ()
  "The review-source guidance should be messaged in the minibuffer."
  (let (captured-message)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq captured-message (apply #'format format-string args)))))
      (ai-code--message-review-source-config-hint)
      (should (string-match-p "ai-code-default-review-source" captured-message))
      (should (string-match-p "C-c a v" captured-message)))))

(ert-deftest ai-code-test-pull-or-review-diff-file-messages-config-hint-when-default-nil ()
  "When default review source is nil, `ai-code-pull-or-review-diff-file' should show guidance."
  (let ((ai-code-default-review-source nil)
        (captured-message nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq captured-message (apply #'format format-string args))))
              ((symbol-function 'ai-code--pull-or-review-action-choice)
               (lambda () 'github-mcp))
              ((symbol-function 'ai-code--pull-or-review-pr-with-source)
               (lambda (_review-source &rest _args)
                 nil)))
      (with-temp-buffer
        (ai-code-pull-or-review-diff-file))
      (should (string-match-p "ai-code-default-review-source" captured-message)))))

(ert-deftest ai-code-test-pull-or-review-diff-file-skips-config-hint-when-default-set ()
  "When default review source is set, `ai-code-pull-or-review-diff-file' should skip guidance."
  (let ((ai-code-default-review-source 'github-mcp)
        (message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args)
                 (setq message-called t)))
              ((symbol-function 'ai-code--pull-or-review-pr-with-source)
               (lambda (_review-source &rest _args)
                 nil)))
      (with-temp-buffer
        (ai-code-pull-or-review-diff-file))
      (should-not message-called))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-prepare-pr-description ()
  "Choosing PR description mode should return `prepare-pr-description'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Prepare PR description")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'prepare-pr-description))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-review-ci-checks ()
  "Choosing CI checks mode should return `review-ci-checks'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Review GitHub CI checks")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'review-ci-checks))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-explain-code-change ()
  "Choosing explain code change mode should return `explain-code-change'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Explain code change")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'explain-code-change))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-send-current-branch-pr ()
  "Choosing current branch PR mode should return `send-current-branch-pr'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Send out PR for current branch")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'send-current-branch-pr))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-resolve-merge-conflict ()
  "Choosing resolve merge conflict mode should return `resolve-merge-conflict'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Resolve merge conflict")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'resolve-merge-conflict))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-review-current-branch-with-difftastic ()
  "Choosing the difftastic mode should return `review-current-branch-with-difftastic'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Review current branch with difftastic")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'review-current-branch-with-difftastic))))

(ert-deftest ai-code-test-pull-or-review-pr-mode-choice-generate-diff-file ()
  "Choosing generate diff file mode should return `generate-diff-file'."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _args) "Generate diff file")))
    (should (eq (ai-code--pull-or-review-pr-mode-choice)
                'generate-diff-file))))

(ert-deftest ai-code-test-pull-or-review-source-instruction-explain-code-change ()
  "Explain-code-change mode should inspect the diff, not review comments."
  (let ((instruction
         (ai-code--pull-or-review-source-instruction 'github-mcp
                                                     'explain-code-change)))
    (should (string-match-p "GitHub MCP server" instruction))
    (should (string-match-p "diff" (downcase instruction)))
    (should-not (string-match-p "review comments" (downcase instruction)))))

(ert-deftest ai-code-test-build-send-current-branch-pr-init-prompt-draft ()
  "Build a draft PR creation prompt for the current branch."
  (cl-letf (((symbol-function 'y-or-n-p)
             (lambda (_prompt) t)))
    (let ((prompt (ai-code--build-send-current-branch-pr-init-prompt
                   'gh-cli
                   "feature/improve-pr-flow"
                   "main")))
      (let ((case-fold-search nil))
        (should (string-match-p "Use GitHub CLI to create the pull request" prompt)))
      (should (string-match-p "feature/improve-pr-flow" prompt))
      (should (string-match-p "main" prompt))
      (should (string-match-p "create a draft pull request" (downcase prompt)))
      (should (string-match-p "short" (downcase prompt)))
      (should (string-match-p "author" (downcase prompt)))
      (should-not (string-match-p "review comments" (downcase prompt))))))

(ert-deftest ai-code-test-build-send-current-branch-pr-init-prompt-ready-for-review ()
  "Build a normal PR creation prompt when draft mode is declined."
  (cl-letf (((symbol-function 'y-or-n-p)
             (lambda (_prompt) nil)))
    (let ((prompt (ai-code--build-send-current-branch-pr-init-prompt
                   'gh-cli
                   "feature/improve-pr-flow"
                   "main")))
      (should (string-match-p "create a normal pull request" (downcase prompt)))
      (should-not (string-match-p "draft pull request" (downcase prompt))))))

(ert-deftest ai-code-test-send-pr-local-review-independent-of-draft ()
  "Offer local review independently of draft status and PR source."
  (dolist (source '(gh-cli github-mcp))
    (dolist (draft '(nil t))
      (dolist (review '(nil t))
        (let (questions)
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (question)
                       (push question questions)
                       (if (string-match-p "draft" question) draft review))))
            (let ((prompt (ai-code--build-send-current-branch-pr-init-prompt
                           source "feature" "main")))
              (should (equal (nreverse questions)
                             '("Create this PR as a draft? "
                               "Review the PR description locally before posting? ")))
              (should (string-match-p (if draft "Create a draft" "Create a normal")
                                      prompt))
              (if review
                  (progn
                    (should (string-match-p "Show me the proposed title and description" prompt))
                    (should (string-match-p "wait for my explicit approval" prompt))
                    (should (string-match-p "show the revision" prompt)))
                (should-not (string-match-p "wait for my explicit approval" prompt))))))))))

(ert-deftest ai-code-test-send-pr-requires-original-intent-and-reviewable-scope ()
  "PR creation should trace original requirements and flag oversized changes."
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _args) nil)))
    (dolist (source '(gh-cli github-mcp))
      (let ((prompt (ai-code--build-send-current-branch-pr-init-prompt
                     source "feature" "main")))
        (dolist (phrase '("exact committed branch diff"
                          "staged, unstaged"
                          "original human-authored requirements"
                          "AI summaries"
                          "material unrelated changes"
                          "smaller/split PR"))
          (should (string-match-p (regexp-quote phrase) prompt)))
        (should (string-match-p
                 (regexp-quote ai-code-github--pr-creation-no-code-change-note)
                 prompt))))))

(ert-deftest ai-code-test-send-pr-evidence-cannot-be-invented ()
  "PR creation should distinguish observed checks from unverified claims."
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _args) t)))
    (let ((prompt (ai-code--build-send-current-branch-pr-init-prompt
                   'gh-cli "feature" "main" "My chosen title")))
      (dolist (phrase '("test commands/results"
                        "current AI coding session"
                        "CI for the relevant commit"
                        "deployment checks"
                        "not run, not accessible, and unverified"
                        "Never invent test results"
                        "material gaps, risks, and review hotspots"
                        "Do not modify code, tests, Git commits"))
        (should (string-match-p (regexp-quote phrase) prompt)))
      (should (string-match-p "Use this PR title exactly: My chosen title" prompt))
      (should (string-match-p "Create a draft pull request" prompt)))))

(ert-deftest ai-code-test-default-pr-target-branch-uses-origin-head-when-main-and-master-absent ()
  "Fallback target branch should use origin HEAD when available."
  (cl-letf (((symbol-function 'magit-git-string)
             (lambda (&rest args)
               (pcase args
                 (`("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}") nil)
                 (`("symbolic-ref" "--quiet" "--short" "refs/remotes/origin/HEAD")
                  "origin/develop")
                 (_ nil))))
            ((symbol-function 'magit-branch-p)
             (lambda (_branch) nil)))
    (should (equal (ai-code--default-pr-target-branch "feature/improve-pr-flow")
                   "develop"))))

(defun ai-code-test--with-reflog-entries (entries resolved-refs thunk &optional remotes)
  "Call THUNK with reflog ENTRIES and ref resolution stubbed.
ENTRIES is the list of `git reflog show --format=%gs' output lines, newest
first.  RESOLVED-REFS is an alist mapping a raw ref to the full ref name that
`git rev-parse --symbolic-full-name' would return, or nil when the ref does not
resolve.  REMOTES overrides the configured remote names, defaulting to origin."
  (cl-letf (((symbol-function 'magit-git-lines)
             (lambda (&rest args)
               (pcase args
                 (`("reflog" "show" "--format=%gs" ,_branch) entries)
                 (`("remote") (or remotes '("origin")))
                 (_ nil))))
            ((symbol-function 'magit-git-string)
             (lambda (&rest args)
               (pcase args
                 (`("rev-parse" "--symbolic-full-name" ,ref)
                  (alist-get ref resolved-refs nil nil #'string=))
                 (_ nil)))))
    (funcall thunk)))

(ert-deftest ai-code-test-branch-parent-branch-reads-reflog-creation-entry ()
  "Parent branch detection should read the reflog creation entry."
  (ai-code-test--with-reflog-entries
   '("commit: work in progress" "branch: Created from 1.88")
   '(("1.88" . "refs/heads/1.88"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "rdar_183143740_1.88")
                    "1.88")))))

(ert-deftest ai-code-test-branch-parent-branch-normalizes-remote-tracking-ref ()
  "A remote-tracking creation ref should be normalized to a bare branch name."
  (ai-code-test--with-reflog-entries
   '("branch: Created from refs/remotes/origin/develop")
   '(("refs/remotes/origin/develop" . "refs/remotes/origin/develop"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "develop")))))

(ert-deftest ai-code-test-branch-parent-branch-strips-non-origin-remote-prefix ()
  "A non-origin remote parent should return the bare branch name.
Regression test: `gh pr create --base' takes a branch name, so a
remote-qualified name such as upstream/develop is not a usable target."
  ;; Short form, as recorded by `git switch -c feature upstream/develop'.
  (ai-code-test--with-reflog-entries
   '("branch: Created from upstream/develop")
   '(("upstream/develop" . "refs/remotes/upstream/develop"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "develop")))
   '("origin" "upstream"))
  ;; Full ref form must resolve even when the branch exists only on a fork
  ;; remote, which a local-or-origin-only probe would have rejected.
  (ai-code-test--with-reflog-entries
   '("branch: Created from refs/remotes/upstream/develop")
   '(("refs/remotes/upstream/develop" . "refs/remotes/upstream/develop"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "develop")))
   '("origin" "upstream")))

(ert-deftest ai-code-test-branch-parent-branch-handles-remote-name-with-slash ()
  "A remote name containing a slash should be stripped as a whole.
Git allows remote names such as grp/sub, so splitting on the first path
segment would yield the wrong branch name."
  (ai-code-test--with-reflog-entries
   '("branch: Created from grp/sub/develop")
   '(("grp/sub/develop" . "refs/remotes/grp/sub/develop"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "develop")))
   '("origin" "grp/sub")))

(ert-deftest ai-code-test-branch-parent-branch-dereferences-remote-head ()
  "A remote symbolic HEAD parent should resolve to the branch it points at.
Regression test: returning the literal name HEAD would name a nonexistent
branch as the PR base."
  (ai-code-test--with-reflog-entries
   '("branch: Created from origin/HEAD")
   ;; git rev-parse dereferences origin/HEAD to the branch it points at.
   '(("origin/HEAD" . "refs/remotes/origin/develop"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "develop")))))

(ert-deftest ai-code-test-branch-parent-branch-uses-oldest-creation-entry ()
  "When several creation entries exist, use the oldest (last) one."
  (ai-code-test--with-reflog-entries
   '("branch: Created from stale-topic" "commit: work" "branch: Created from main")
   '(("main" . "refs/heads/main") ("stale-topic" . "refs/heads/stale-topic"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "main")))))

(ert-deftest ai-code-test-branch-parent-branch-rejects-head-and-unknown-refs ()
  "Non-branch creation sources should not be treated as a parent branch."
  ;; A bare HEAD carries no parent information: it resolves to whatever branch
  ;; is checked out at lookup time, which need not be the branch under query.
  (ai-code-test--with-reflog-entries
   '("branch: Created from HEAD")
   '(("HEAD" . "refs/heads/some-other-checked-out-branch"))
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow"))))
  ;; A raw commit does not resolve to a symbolic ref at all.
  (ai-code-test--with-reflog-entries
   '("branch: Created from 11465c9") nil
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow"))))
  ;; A tag resolves, but refs/tags is not a branch namespace.
  (ai-code-test--with-reflog-entries
   '("branch: Created from v1.0") '(("v1.0" . "refs/tags/v1.0"))
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow"))))
  ;; A deleted parent branch no longer resolves.
  (ai-code-test--with-reflog-entries
   '("branch: Created from merged-and-deleted") nil
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow"))))
  ;; An expired or missing reflog yields no creation entry at all.
  (ai-code-test--with-reflog-entries
   '("commit: work in progress") nil
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow")))))

(ert-deftest ai-code-test-branch-parent-branch-rejects-self-reference ()
  "A creation entry naming the branch itself should be ignored."
  (ai-code-test--with-reflog-entries
   '("branch: Created from refs/remotes/origin/feature/improve-pr-flow")
   '(("refs/remotes/origin/feature/improve-pr-flow"
      . "refs/remotes/origin/feature/improve-pr-flow"))
   (lambda ()
     (should-not (ai-code--branch-parent-branch "feature/improve-pr-flow")))))

(ert-deftest ai-code-test-branch-parent-branch-keeps-nested-branch-name ()
  "Slashes inside the branch name itself must be preserved."
  (ai-code-test--with-reflog-entries
   '("branch: Created from origin/release/2.0")
   '(("origin/release/2.0" . "refs/remotes/origin/release/2.0"))
   (lambda ()
     (should (equal (ai-code--branch-parent-branch "feature/improve-pr-flow")
                    "release/2.0")))))

(ert-deftest ai-code-test-default-pr-target-branch-prefers-reflog-parent-branch ()
  "The reflog parent branch should outrank same-name upstream and origin HEAD."
  (cl-letf (((symbol-function 'magit-git-lines)
             (lambda (&rest args)
               (pcase args
                 (`("reflog" "show" "--format=%gs" ,_branch)
                  '("commit: work in progress" "branch: Created from 1.88"))
                 (`("remote") '("origin"))
                 (_ nil))))
            ((symbol-function 'magit-git-string)
             (lambda (&rest args)
               (pcase args
                 (`("rev-parse" "--symbolic-full-name" "1.88") "refs/heads/1.88")
                 ;; Typical workflow: upstream is the same-name remote branch.
                 (`("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}")
                  "origin/rdar_183143740_1.88")
                 (`("symbolic-ref" "--quiet" "--short" "refs/remotes/origin/HEAD")
                  "origin/main")
                 (_ nil))))
            ((symbol-function 'magit-branch-p)
             (lambda (branch) (member branch '("1.88" "main" "origin/main")))))
    (should (equal (ai-code--default-pr-target-branch "rdar_183143740_1.88")
                   "1.88"))))

(ert-deftest ai-code-test-default-pr-target-branch-falls-back-without-reflog-parent ()
  "Without a usable reflog parent, existing upstream fallbacks still apply."
  (cl-letf (((symbol-function 'magit-git-lines)
             (lambda (&rest args)
               (pcase args
                 (`("reflog" "show" "--format=%gs" ,_branch)
                  '("branch: Created from HEAD"))
                 (`("remote") '("origin"))
                 (_ nil))))
            ((symbol-function 'magit-git-string)
             (lambda (&rest args)
               (pcase args
                 ;; A bare HEAD is rejected before any ref resolution.
                 (`("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}")
                  "origin/rdar_183143740_1.88")
                 (`("symbolic-ref" "--quiet" "--short" "refs/remotes/origin/HEAD")
                  "origin/main")
                 (_ nil))))
            ((symbol-function 'magit-branch-p)
             (lambda (branch) (member branch '("main" "origin/main")))))
    (should (equal (ai-code--default-pr-target-branch "rdar_183143740_1.88")
                   "main"))))

(ert-deftest ai-code-test-pull-or-review-pr-with-source-send-current-branch-pr-uses-neutral-prompt ()
  "Current branch PR flow should validate repo and use a PR creation prompt label."
  (let (captured-read-prompts captured-read-string-prompts captured-inserted-prompt)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Send out PR for current branch"))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/tmp/repo/"))
              ((symbol-function 'magit-get-current-branch)
               (lambda () "feature/improve-pr-flow"))
              ((symbol-function 'magit-git-string)
               (lambda (&rest _args) "origin/main"))
              ((symbol-function 'ai-code-read-string)
               (lambda (prompt &optional initial-input _candidate-list)
                 (push prompt captured-read-prompts)
                 (cond
                  ((string= prompt "Target branch to merge into: ")
                   (or initial-input "main"))
                  ((string= prompt "Enter PR creation prompt: ")
                   initial-input)
                  (t initial-input))))
              ((symbol-function 'read-string)
               (lambda (prompt &optional initial-input _history _default-value &rest _args)
                 (push prompt captured-read-string-prompts)
                 (if (string= prompt "PR title (optional, leave empty for AI to generate): ")
                     ""
                   (ai-code-read-string prompt initial-input))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) nil))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq captured-inserted-prompt prompt))))
      (ai-code--pull-or-review-pr-with-source 'gh-cli)
      (should (member "Target branch to merge into: " captured-read-prompts))
      (should (member "PR title (optional, leave empty for AI to generate): "
                      captured-read-string-prompts))
      (should (member "Enter PR creation prompt: " captured-read-prompts))
      (should-not (member "Enter review prompt: " captured-read-prompts))
      (should (string-match-p "feature/improve-pr-flow" captured-inserted-prompt))
      (should (string-match-p "generate a concise pr title" (downcase captured-inserted-prompt)))
      (should (string-match-p "create a normal pull request"
                              (downcase captured-inserted-prompt))))))

(ert-deftest ai-code-test-pull-or-review-pr-with-source-explain-code-change-shares-flow ()
  "Explain code change mode should dispatch to the shared explanation flow."
  (let (captured-review-source)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Explain code change"))
              ((symbol-function 'fboundp)
               (lambda (fn)
                 (eq fn 'ai-code--explain-code-change)))
              ((symbol-function 'ai-code--explain-code-change)
               (lambda (&optional review-source)
                 (setq captured-review-source review-source))))
      (ai-code--pull-or-review-pr-with-source 'github-mcp)
      (should (eq captured-review-source 'github-mcp)))))

(ert-deftest ai-code-test-pull-or-review-pr-with-source-generate-diff-file-calls-diff-generation ()
  "When mode is generate-diff-file, call diff generation instead of building a prompt."
  (let (diff-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Generate diff file"))
              ((symbol-function 'ai-code--magit-generate-feature-branch-diff-file)
               (lambda () (setq diff-called t))))
       (ai-code--pull-or-review-pr-with-source 'github-mcp)
       (should diff-called))))

(ert-deftest ai-code-test-pull-or-review-pr-with-source-review-current-branch-with-difftastic ()
  "Difftastic mode should dispatch to the dedicated review helper."
  (let (difftastic-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Review current branch with difftastic"))
              ((symbol-function 'ai-code--review-current-branch-with-difftastic)
               (lambda ()
                 (setq difftastic-called t))))
      (ai-code--pull-or-review-pr-with-source 'github-mcp)
      (should difftastic-called))))

(ert-deftest ai-code-test-review-current-branch-with-difftastic-calls-command ()
  "When difftastic is available, run its Magit diff command interactively."
  (let (captured-command)
    (cl-letf (((symbol-function 'fboundp)
               (lambda (fn)
                 (eq fn 'difftastic-magit-diff)))
              ((symbol-function 'call-interactively)
               (lambda (fn &optional _record-flag _keys)
                 (setq captured-command fn))))
      (ai-code--review-current-branch-with-difftastic)
      (should (eq captured-command #'difftastic-magit-diff)))))

(ert-deftest ai-code-test-review-current-branch-with-difftastic-signals-install-guidance ()
  "When difftastic is unavailable, show installation guidance."
  (cl-letf (((symbol-function 'fboundp)
              (lambda (_fn) nil)))
    (let ((error-message
           (cadr (should-error (ai-code--review-current-branch-with-difftastic)
                               :type 'user-error))))
      (should (string-match-p "MELPA" error-message))
      (should (string-match-p "pkryger/difftastic\\.el" error-message)))))

(ert-deftest ai-code-test-build-pr-review-init-prompt-assesses-value ()
  "PR reviews should consider whether the change is worth merging."
  (dolist (source '(github-mcp gh-cli))
    (let ((prompt (ai-code--build-pr-review-init-prompt
                   source "https://github.com/acme/demo/pull/123")))
      (should (string-match-p "Value:" prompt))
      (should (string-match-p "useful to the repository" prompt))
      (should (string-match-p "maintenance cost" prompt))
      (should (string-match-p "established workflow" prompt))
      (should (string-match-p "Design considerations" prompt))
      (should (string-match-p "only for a material trade-off" prompt))
      (should (string-match-p "exclude it from the finding count" prompt))
      (should (string-match-p "merge, simplify, or close" prompt))
      (should (string-match-p "No need to make code change" prompt)))))

(ert-deftest ai-code-test-pull-or-review-diff-file-use-github-mcp ()
  "When user chooses GitHub MCP in non-diff buffer, insert a PR review prompt."
  (pcase-let ((`(,captured-prompt ,diff-called)
                (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                            "https://github.com/acme/demo/pull/123")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/pull/123" captured-prompt))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-use-gh-cli ()
  "When user chooses gh CLI in non-diff buffer, insert a PR review prompt."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use gh CLI tool"
                                                           "https://github.com/acme/demo/pull/456")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use gh CLI tool" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/pull/456" captured-prompt))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-generate-diff-option ()
  "When user chooses diff generation in non-diff buffer, keep existing logic."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server" nil "Generate diff file")))
    (should diff-called)
    (should-not captured-prompt)))

(ert-deftest ai-code-test-pull-or-review-diff-file-check-feedback-github-mcp ()
  "When choosing feedback mode with GitHub MCP, prompt should target unresolved feedback."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                           "https://github.com/acme/demo/pull/789"
                                                           "Check unresolved feedback")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "unresolved feedback" (downcase captured-prompt)))
    (should (string-match-p "no need to make code change" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-check-feedback-gh-cli ()
  "When choosing feedback mode with gh CLI, prompt should target unresolved feedback."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use gh CLI tool"
                                                           "https://github.com/acme/demo/pull/790"
                                                           "Check unresolved feedback")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use gh CLI tool" captured-prompt)))
    (should (string-match-p "unresolved feedback" (downcase captured-prompt)))
    (should (string-match-p "no need to make code change" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-investigate-issue-github-mcp ()
  "When choosing issue investigation mode, prompt should analyze an issue without code changes."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                           "https://github.com/acme/demo/issues/42"
                                                           "Investigate issue")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/issues/42" captured-prompt))
    (should (string-match-p "investigate issue" (downcase captured-prompt)))
    (should (string-match-p "repository as context" (downcase captured-prompt)))
    (should (string-match-p "no need to make code change" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-prepare-pr-description-github-mcp ()
  "When choosing PR description mode, prompt should ask AI to draft a PR description."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                           "https://github.com/acme/demo/pull/791"
                                                           "Prepare PR description")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/pull/791" captured-prompt))
    (should (string-match-p "prepare a pull request description" (downcase captured-prompt)))
    (should (string-match-p "summary" (downcase captured-prompt)))
    (should (string-match-p "author" (downcase captured-prompt)))
    (should (string-match-p "maintainer" (downcase captured-prompt)))
    (should (string-match-p "testing" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-review-ci-checks-github-mcp ()
  "When choosing CI checks mode, prompt should ask for root-cause analysis only."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                           "https://github.com/acme/demo/pull/792"
                                                           "Review GitHub CI checks")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/pull/792" captured-prompt))
    (should (string-match-p "review github ci checks" (downcase captured-prompt)))
    (should (string-match-p "root cause" (downcase captured-prompt)))
    (should (string-match-p "no need to make code change" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-pull-or-review-diff-file-resolve-merge-conflict-github-mcp ()
  "When choosing resolve merge conflict mode with GitHub MCP, prompt should target merge conflicts."
  (pcase-let ((`(,captured-prompt ,diff-called)
               (ai-code-test--run-pull-or-review-diff-file "Use GitHub MCP server"
                                                           "https://github.com/acme/demo/pull/999"
                                                           "Resolve merge conflict")))
    (let ((case-fold-search nil))
      (should (string-match-p "Use GitHub MCP server" captured-prompt)))
    (should (string-match-p "https://github.com/acme/demo/pull/999" captured-prompt))
    (should (string-match-p "merge" (downcase captured-prompt)))
    (should (string-match-p "conflict" (downcase captured-prompt)))
    (should-not diff-called)))

(ert-deftest ai-code-test-build-issue-investigation-prompt-with-semantic-context ()
  "Include the current semantic scope in an issue investigation prompt."
  (let (captured-prompt)
    (with-temp-buffer
      (setq buffer-file-name "/path/to/my-source-file.el")
      (insert "defun hello-world ()")
      (cl-letf (((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'ai-code--pull-or-review-source-instruction)
                 (lambda (&rest _) "Use GitHub MCP server."))
                ((symbol-function 'ai-code--get-context-files-string) (lambda () ""))
                ((symbol-function 'ai-code--format-repo-context-info) (lambda () nil))
                ((symbol-function 'ai-code--current-line-scope-context)
                 (lambda ()
                   (list :function-name "hello-world"
                         :class-name "GreetingService"
                         :class-header "class GreetingService:"
                         :function-header "defun hello-world ()"
                         :range (cons (point-min) (point-max)))))
                ((symbol-function 'ai-code--format-scope-context)
                 (lambda (context)
                   (should (equal (plist-get context :class-name)
                                  "GreetingService"))
                   (concat "Enclosing class: GreetingService\n"
                           "Class definition: class GreetingService:\n"
                           "Function: hello-world\n"
                           "Function definition: defun hello-world ()"))))
        (setq captured-prompt
              (ai-code--build-issue-investigation-init-prompt
               'github-mcp "https://github.com/acme/demo/issues/42" t))))
    (should (string-match-p "Investigate issue: https://github.com/acme/demo/issues/42" captured-prompt))
    (should (string-match-p "Local Context:" captured-prompt))
    (should (string-match-p "Current file: /path/to/my-source-file.el" captured-prompt))
    (should (string-match-p "Class definition: class GreetingService:" captured-prompt))
    (should (string-match-p "Function definition: defun hello-world ()" captured-prompt))))

(ert-deftest test-ai-code-github--get-git-web-repo-url-supports-remote-formats ()
  "Normalize supported remotes without treating SSH ports as path segments."
  (dolist (entry '(("https://github.com/org/repo.git" . "https://github.com/org/repo")
                   ("https://gitlab.example:8443/org/repo" . "https://gitlab.example:8443/org/repo")
                   ("git@github.com:org/repo.git" . "https://github.com/org/repo")
                   ("ssh://git@github.com/org/repo.git" . "https://github.com/org/repo")
                   ("ssh://git@github.com:22/org/repo.git" . "https://github.com/org/repo")
                   ("ssh://github.com/org/repo" . "https://github.com/org/repo")
                   ("ssh://git@gitlab.example:2222/group/repo.git" . "https://gitlab.example/group/repo")
                   ("ssh://git@github.com:invalid/org/repo.git" . nil)
                   ("/tmp/git@github.com:org/repo.git" . nil)
                   ("/tmp/https://github.com/org/repo.git" . nil)
                   ("" . nil)
                   (nil . nil)))
    (cl-letf (((symbol-function 'magit-git-string)
               (lambda (&rest _) (car entry))))
      (should (equal (ai-code--get-git-web-repo-url) (cdr entry))))))

(ert-deftest ai-code-test-pr-review-optional-task-file-context ()
  "An opted-in PR review references the original Org task without copying it."
  (with-temp-buffer
    (org-mode)
    (setq buffer-file-name "/tmp/review-worktree/task.org")
    (insert "* TODO Original human requirement\nThe system must preserve user data.\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'ai-code--get-context-files-string)
               (lambda () ""))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () nil))
              ((symbol-function 'ai-code--current-line-scope-context)
               (lambda () nil))
              ((symbol-function 'ai-code--format-scope-context)
               (lambda (_scope) "")))
      (let ((with-context
             (ai-code--build-pr-init-prompt
              'github-mcp "https://github.com/acme/demo/pull/123" 'review-pr t))
            (without-context
             (ai-code--build-pr-init-prompt
              'github-mcp "https://github.com/acme/demo/pull/123" 'review-pr nil)))
        (should (string-match-p "Local Context:" with-context))
        (should (string-match-p
                 (regexp-quote "Current task file: @/tmp/review-worktree/task.org")
                 with-context))
        (should (string-match-p "original human-authored requirements" with-context))
        (should (string-match-p "Evidence-backed PR review" with-context))
        (should (string-match-p "No need to make code change" with-context))
        (should-not (string-match-p "The system must preserve user data" with-context))
        (should-not (string-match-p "Local Context:" without-context))
        (should-not (string-match-p "Current task file:" without-context))))))

(ert-deftest ai-code-test-pr-review-includes-selected-original-context ()
  "Opted-in review carries selected human evidence and stored references."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/review-requirements.txt")
    (insert "Human acceptance criterion: no data loss.")
    (let ((transient-mark-mode t))
      (goto-char (point-max))
      (set-mark (point-min))
      (setq mark-active t)
      (cl-letf (((symbol-function 'ai-code--get-region-location-info)
                 (lambda (&rest _args) "Lines: 1-1"))
                ((symbol-function 'ai-code--scope-context-for-region)
                 (lambda (&rest _args) nil))
                ((symbol-function 'ai-code--format-scope-context)
                 (lambda (_scope) ""))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "Files:\n/other/visible.el"))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () "Stored repository context:\nhttps://example.com/issue")))
        (let ((prompt (ai-code--build-pr-init-prompt
                       'gh-cli "https://github.com/acme/demo/pull/123"
                       'review-pr t)))
          (should (string-match-p "Selected region:" prompt))
          (should (string-match-p "Human acceptance criterion: no data loss" prompt))
          (should (string-match-p "Lines: 1-1" prompt))
          (should (string-match-p "/other/visible.el" prompt))
          (should (string-match-p "https://example.com/issue" prompt)))))))

(ert-deftest ai-code-test-pr-review-editor-context-respects-user-choice ()
  "Ask whether to attach editor context, preserving no as the default behavior."
  (dolist (include '(t nil))
    (with-temp-buffer
      (org-mode)
      (setq buffer-file-name "/tmp/review-task.org")
      (insert "* TODO Requirements\n")
      (let ((questions nil)
            captured-prompt)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) "Review the PR"))
                  ((symbol-function 'ai-code-read-string)
                   (lambda (_label &optional _initial &rest _)
                     "https://github.com/acme/demo/pull/123"))
                  ((symbol-function 'y-or-n-p)
                   (lambda (question) (push question questions) include))
                  ((symbol-function 'ai-code--get-context-files-string)
                   (lambda () ""))
                  ((symbol-function 'ai-code--format-repo-context-info)
                   (lambda () nil))
                  ((symbol-function 'ai-code--current-line-scope-context)
                   (lambda () nil))
                  ((symbol-function 'ai-code--format-scope-context)
                   (lambda (_scope) ""))
                  ((symbol-function 'ai-code--confirm-and-send)
                   (lambda (_label prompt &rest _)
                     (setq captured-prompt prompt))))
          (ai-code--pull-or-review-pr-with-source 'gh-cli)
          (should (equal questions
                         '("Include active buffer and editor context? ")))
          (should (equal (and (string-match-p "Current task file:" captured-prompt) t)
                         include)))))))

(ert-deftest ai-code-test-pr-review-prefix-includes-task-without-question ()
  "A prefix argument opts into task context without a confirmation prompt."
  (with-temp-buffer
    (org-mode)
    (setq buffer-file-name "/tmp/prefix-review-task.org")
    (insert "* TODO Human requirements\n")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Review the PR"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_label &optional _initial &rest _)
                   "https://github.com/acme/demo/pull/123"))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _)
                   (ert-fail "Prefix must skip the optional context question")))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () ""))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code--current-line-scope-context)
                 (lambda () nil))
                ((symbol-function 'ai-code--format-scope-context)
                 (lambda (_scope) ""))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label prompt &rest _) (setq captured-prompt prompt))))
        (ai-code--pull-or-review-pr-with-source 'github-mcp '(4))
        (should (string-match-p
                 (regexp-quote "Current task file: @/tmp/prefix-review-task.org")
                 captured-prompt))))))

(ert-deftest ai-code-test-pr-review-context-does-not-affect-other-modes ()
  "Other PR actions should not prompt for context even with an active task file."
  (with-temp-buffer
    (org-mode)
    (setq buffer-file-name "/tmp/ci-review-task.org")
    (insert "* TODO Requirements\n")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Review GitHub CI checks"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (_label &optional _initial &rest _)
                   "https://github.com/acme/demo/pull/123"))
                ((symbol-function 'y-or-n-p)
                 (lambda (&rest _)
                   (ert-fail "Non-review modes should not ask about context")))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label prompt &rest _) (setq captured-prompt prompt))))
        (ai-code--pull-or-review-pr-with-source 'github-mcp)
        (should (string-match-p "CI Checks Review Steps" captured-prompt))
        (should-not (string-match-p "Local Context:" captured-prompt))))))

(ert-deftest ai-code-test-diff-review-prefix-adds-editor-context ()
  "The direct .diff review path inserts context before the trailing requirement."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/feature-change.diff")
    (let (captured-prompt)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _)
                   (ert-fail "Diff-file review should not ask an extra question")))
                ((symbol-function 'ai-code--get-context-files-string)
                 (lambda () "\nFiles:\n/tmp/feature-change.diff\n/tmp/task.org"))
                ((symbol-function 'ai-code--format-repo-context-info)
                 (lambda () nil))
                ((symbol-function 'ai-code--current-line-scope-context)
                 (lambda () nil))
                ((symbol-function 'ai-code--format-scope-context)
                 (lambda (_scope) ""))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label prompt &rest _) (setq captured-prompt prompt))))
        (ai-code-pull-or-review-diff-file '(4))
        (should (string-match-p
                 (regexp-quote "Current file: /tmp/feature-change.diff")
                 captured-prompt))
        (should (string-match-p (regexp-quote "/tmp/task.org") captured-prompt))
        (should (< (string-match-p "Local Context:" captured-prompt)
                   (string-match-p (regexp-quote "**Requirement**: ")
                                   captured-prompt)))
        (should (string-suffix-p "\n\n**Requirement**: " captured-prompt))
        (setq captured-prompt nil)
        (ai-code-pull-or-review-diff-file)
        (should-not (string-match-p "Local Context:" captured-prompt))
        (should (string-suffix-p "\n\n**Requirement**: " captured-prompt))))))

(ert-deftest ai-code-test-verify-deployment-menu-dispatch ()
  "The existing PR menu dispatches deployment Verify with the chosen source."
  (require 'ai-code-verify)
  (dolist (source '(github-mcp gh-cli))
    (with-temp-buffer
      (let ((ai-code-default-review-source source)
            received)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_label choices &rest _)
                     (should (assoc "Verify deployment" choices))
                     "Verify deployment"))
                  ((symbol-function 'ai-code--extract-url-from-region)
                   (lambda () "https://example.org/pull/1"))
                  ((symbol-function 'ai-code-verify-deployment)
                   (lambda (&optional initial-url)
                     (setq received
                           (list ai-code-default-review-source initial-url)))))
          (ai-code-pull-or-review-diff-file)
          (should (equal received (list source "https://example.org/pull/1"))))))))

(ert-deftest ai-code-test-verify-context-menu-dispatch ()
  "Context verification is near the end and receives the chosen review source."
  (require 'ai-code-verify)
  (should (equal (last ai-code-github--pull-or-review-pr-mode-alist 4)
                 '(("Verify deployment" . verify-deployment)
                   ("Verify context" . verify-context)
                   ("Derive PR learning document" . derive-pr-learning)
                   ("Value-driven Simplification for PR" . value-simplify-pr))))
  (dolist (source '(github-mcp gh-cli))
    (with-temp-buffer
      (let ((ai-code-default-review-source source)
            received)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_label choices &rest _)
                     (should (assoc "Verify context" choices))
                     "Verify context"))
                  ((symbol-function 'ai-code-verify-context)
                   (lambda () (setq received ai-code-default-review-source))))
          (ai-code-pull-or-review-diff-file)
          (should (eq received source)))))))

(ert-deftest ai-code-test-pr-learning-menu-dispatch ()
  "Dispatch the PR learning choice with its selected source and region URL."
  (require 'ai-code-doc)
  (dolist (source '(github-mcp gh-cli))
    (with-temp-buffer
      (let ((ai-code-default-review-source source)
            received)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_label choices &rest _)
                     (should (assoc "Derive PR learning document" choices))
                     "Derive PR learning document"))
                  ((symbol-function 'ai-code--extract-url-from-region)
                   (lambda () "https://github.com/acme/demo/pull/42"))
                  ((symbol-function 'ai-code-derive-pr-learning)
                   (lambda (&optional url review-source)
                     (setq received (list url review-source)))))
          (ai-code-pull-or-review-diff-file)
          (should (equal received
                         (list "https://github.com/acme/demo/pull/42" source))))))))

(ert-deftest ai-code-test-pr-value-simplification-prompt ()
  "Reuse the value discussion with explicit remote PR evidence and scope."
  (require 'ai-code-agile)
  (dolist (source '(github-mcp gh-cli))
    (let* ((url "https://github.com/acme/demo/pull/42")
           (prompt (ai-code--build-pr-init-prompt source url 'value-simplify-pr)))
      (dolist (expected (list url ai-code--value-simplification-discussion
                              ai-code-github--analysis-only-note
                              "base and head SHAs" "linked issues"
                              "local HEAD" "Do not checkout"
                              "unrelated changes" "report missing evidence"
                              (if (eq source 'github-mcp) "GitHub MCP" "gh CLI")))
        (should (string-match-p (regexp-quote expected) prompt)))
      (should-not (string-match-p "Evidence-backed PR review steps" prompt))
      (should-not (string-match-p "Design considerations" prompt)))))

(ert-deftest ai-code-test-pr-value-simplification-menu-dispatch ()
  "The final PR action uses the selected source and suppresses prompt suffixes."
  (dolist (source '(github-mcp gh-cli))
    (with-temp-buffer
      (let ((ai-code-default-review-source source)
            (ai-code-use-prompt-suffix t)
            (url "https://github.com/acme/demo/pull/42")
            captured)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_label choices &rest _)
                     (should (equal (car (last choices))
                                    '("Value-driven Simplification for PR" . value-simplify-pr)))
                     "Value-driven Simplification for PR"))
                  ((symbol-function 'ai-code--extract-url-from-region)
                   (lambda () url))
                  ((symbol-function 'ai-code-read-string)
                   (lambda (label initial &rest _)
                     (should (equal label "Pull request URL: "))
                     (should (equal initial url))
                     initial))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (ert-fail "Unexpected context or grill question")))
                  ((symbol-function 'ai-code--confirm-and-send)
                   (lambda (_label prompt &rest _)
                     (should-not ai-code-use-prompt-suffix)
                     (setq captured prompt))))
          (ai-code-pull-or-review-diff-file)
          (should (equal captured
                         (ai-code--build-pr-init-prompt source url 'value-simplify-pr))))))))

(ert-deftest ai-code-test-pr-value-simplification-trims-pr-url ()
  "Surrounding whitespace around a valid PR URL is trimmed before use."
  (let ((prompt (ai-code--build-pr-init-prompt
                 'gh-cli "  https://github.com/acme/demo/pull/42 \n"
                 'value-simplify-pr)))
    (should (string-match-p
             (regexp-quote "Pull request: https://github.com/acme/demo/pull/42\n")
             prompt))))

(ert-deftest ai-code-test-pr-value-simplification-rejects-blank-reference ()
  "A blank PR reference cannot start a PR discussion."
  (dolist (url '(nil "" "   "))
    (should-error (ai-code--build-pr-init-prompt 'gh-cli url 'value-simplify-pr)
                  :type 'user-error)))

(ert-deftest ai-code-test-pr-value-simplification-accepts-non-github-reference ()
  "Non-GitHub PR references are passed to the prompt verbatim."
  (let ((url "https://gitlab.com/acme/demo/-/merge_requests/12"))
    (should (string-search (concat "Pull request: " url "\n")
                           (ai-code--build-pr-init-prompt
                            'gh-cli (concat " " url " ") 'value-simplify-pr)))))

(ert-deftest ai-code-test-pr-review-prompt-checks-verification-and-gate-integrity ()
  "PR review should guard against test/gate gaming, bad deps, and counterexamples."
  (let ((prompt (ai-code--build-pr-review-init-prompt
                 'github-mcp "https://github.com/acme/demo/pull/123")))
    (dolist (required '("Verification and gate integrity"
                        "deleted, skipped, or had assertions weakened"
                        "suppressions or loosened CI/build/coverage gates"
                        "newly added dependencies"
                        "strongest counterexample"))
      (should (string-match-p (regexp-quote required) prompt)))))

(ert-deftest ai-code-test-pr-and-diff-review-offer-independent-session-selection ()
  "PR review and .diff review pass session-selection prompts, unlike CI checks."
  (let (captured-pr-kwargs captured-ci-kwargs captured-diff-kwargs)
    (with-temp-buffer
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Review the PR"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) "https://github.com/acme/demo/pull/123"))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label _prompt &rest kwargs)
                   (setq captured-pr-kwargs kwargs))))
        (ai-code--pull-or-review-pr-with-source 'gh-cli)))
    (with-temp-buffer
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Review GitHub CI checks"))
                ((symbol-function 'ai-code-read-string)
                 (lambda (&rest _) "https://github.com/acme/demo/pull/123"))
                ((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label _prompt &rest kwargs)
                   (setq captured-ci-kwargs kwargs))))
        (ai-code--pull-or-review-pr-with-source 'gh-cli)))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/sample.diff")
      (cl-letf (((symbol-function 'ai-code--confirm-and-send)
                 (lambda (_label prompt &rest kwargs)
                   (should (string-match-p "Verification & Gate Integrity" prompt))
                   (setq captured-diff-kwargs kwargs))))
        (ai-code-pull-or-review-diff-file)))
    (should (equal (plist-get captured-pr-kwargs :select-session-prompt)
                   "Review PR with session: "))
    (should-not (plist-get captured-ci-kwargs :select-session-prompt))
    (should (equal (plist-get captured-diff-kwargs :select-session-prompt)
                   "Review diff with session: "))))

(provide 'test_ai-code-github)

;;; test_ai-code-github.el ends here
