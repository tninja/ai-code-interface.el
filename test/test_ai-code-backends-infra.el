;;; test_ai-code-backends-infra.el --- Tests for ai-code-backends-infra.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-backends-infra.el behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-file)
(require 'ai-code-backends-infra)
(require 'ai-code-notifications)

(defvar vterm-copy-mode-hook)
(defvar vterm-copy-mode-remove-fake-newlines)
(defvar vterm-mode-map)
(defvar vterm--redraw-timer)
(defvar vterm--term)
(defvar vterm-shell)
(defvar eat-term-name)
(defvar ghostel-set-title-function)
(defvar ghostel-kill-buffer-on-exit)
(defvar ghostel--copy-mode-active)
(defvar ghostel--input-mode)
(defvar ghostel--process)
(defvar ghostel--term)

(defconst test-ai-code-backends-infra-valid-uuid
  "123e4567-e89b-12d3-a456-426614174000"
  "UUID fixture used by resume command resolution tests.")

(ert-deftest test-ai-code-backends-infra-default-terminal-is-ghostel ()
  "The standard terminal selection should be Ghostel."
  (let ((standard (eval (car (get 'ai-code-backends-infra-terminal-backend
                                 'standard-value)) t)))
    (should (eq standard 'ghostel))
    (let ((ai-code-backends-infra-terminal-backend standard)
          (called nil))
      (cl-letf (((symbol-function 'ai-code-backends-infra-ghostel-ensure-backend)
                 (lambda () (setq called t)))
                ((symbol-function 'ai-code-backends-infra--sync-reflow-filter-advice)
                 #'ignore))
        (with-temp-buffer
          (should (eq (ai-code-backends-infra--current-terminal-backend)
                      'ghostel))
          (ai-code-backends-infra--terminal-ensure-backend)
          (should called))))))

(ert-deftest test-ai-code-backends-infra-ghostel-session-preserves-argv-boundaries ()
  "Ghostel sessions should pass launch arguments to `ghostel-exec' verbatim."
  (let* ((buffer-name " *ai-code-ghostel-argv*")
         (argv
          '("claude"
            "--model"
            "model with spaces"
            "--mcp-config"
            "c:/Users/Test User/AppData/Local/Temp/mcp.json"))
         captured
         buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'ghostel-exec)
                   (lambda (seen-buffer program args)
                     (setq captured (list program args)
                           buffer seen-buffer)
                     nil)))
          (setq buffer
                (car
                 (ai-code-backends-infra-ghostel-create-session
                  buffer-name default-directory argv nil)))
          (should
           (equal
            captured
            (list "claude"
                  '("--model"
                    "model with spaces"
                    "--mcp-config"
                    "c:/Users/Test User/AppData/Local/Temp/mcp.json")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-eat-session-preserves-argv-boundaries ()
  "Eat sessions should pass launch arguments to `eat-exec' verbatim."
  (let* ((buffer-name " *ai-code-eat-argv*")
         (argv
          '("copilot"
            "--banner"
            "value with spaces"
            "--additional-mcp-config"
            "{\"url\":\"http://127.0.0.1:8765/mcp/session\"}"))
         captured
         buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'eat-mode)
                   (lambda () (setq major-mode 'eat-mode)))
                  ((symbol-function 'eat-exec)
                   (lambda (seen-buffer seen-name program start-file args)
                     (setq captured
                           (list seen-buffer seen-name program start-file args))
                     nil)))
          (setq buffer
                (car
                 (ai-code-backends-infra-eat-create-session
                  buffer-name default-directory argv nil)))
          (should
           (equal
            captured
            (list buffer
                  buffer-name
                  "copilot"
                  nil
                  '("--banner"
                    "value with spaces"
                    "--additional-mcp-config"
                    "{\"url\":\"http://127.0.0.1:8765/mcp/session\"}")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-session-quotes-argv-for-shell ()
  "Vterm sessions should quote each launch argument for their POSIX shell."
  (let* ((buffer-name " *ai-code-vterm-argv*")
         (argv
          '("claude"
            "--model"
            "model with spaces"
            "--mcp-config"
            "c:/Users/Test User/AppData/Local/Temp/mcp.json"))
         (ai-code-backends-infra--vterm-advices-installed t)
         captured
         buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'vterm)
                   (lambda (seen-buffer-name)
                     (setq captured vterm-shell)
                     (get-buffer-create seen-buffer-name))))
          (setq buffer
                (car
                 (ai-code-backends-infra-vterm-create-session
                  buffer-name default-directory argv nil)))
          (should
           (equal
            captured
            "claude --model model\\ with\\ spaces --mcp-config c\\:/Users/Test\\ User/AppData/Local/Temp/mcp.json")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun test-ai-code-backends-infra--capture-default-binding (symbol)
  "Return SYMBOL's default binding state.
The result is a cons of whether SYMBOL is bound and its default value."
  (if (boundp symbol)
      (cons t (default-value symbol))
    (cons nil nil)))

(defun test-ai-code-backends-infra--restore-default-binding (symbol state)
  "Restore SYMBOL's default binding STATE from `...--capture-default-binding'."
  (if (car state)
      (set-default symbol (cdr state))
    (makunbound symbol)))

(defun test-ai-code-backends-infra--session-dir (directory)
  "Return DIRECTORY in the canonical form used by session bookkeeping.
Session keys are canonicalized with `file-truename', so a key built from a
literal path has to be resolved the same way to match.  This matters where
the platform makes the literal path a symlink, such as /tmp on macOS."
  (file-name-as-directory (file-truename directory)))

(ert-deftest test-ai-code-backends-infra-output-meaningful-p-noise ()
  "Ensure terminal noise is not considered meaningful output."
  (should-not (ai-code-backends-infra--output-meaningful-p nil))
  (should-not (ai-code-backends-infra--output-meaningful-p "\x1b[31m\x1b[0m"))
  (should-not (ai-code-backends-infra--output-meaningful-p "\x1b]0;title\x07"))
  (should-not (ai-code-backends-infra--output-meaningful-p "\x1b]0;title\x1b\\"))
  (should-not (ai-code-backends-infra--output-meaningful-p " \t\n\r")))

(ert-deftest test-ai-code-backends-infra-output-meaningful-p-content ()
  "Ensure printable content is still detected after stripping noise."
  (should (ai-code-backends-infra--output-meaningful-p "\x1b[31mhello\x1b[0m")))

(ert-deftest test-ai-code-backends-infra-main-file-keeps-backend-defcustoms-out ()
  "Backend-specific defcustoms should no longer be defined in the main infra file."
  (with-temp-buffer
    (insert-file-contents "ai-code-backends-infra.el")
    (goto-char (point-min))
    (should-not (re-search-forward
                 "^(defcustom ai-code-backends-infra-vterm-anti-flicker\\_>" nil t))
    (goto-char (point-min))
    (should-not (re-search-forward
                 "^(defcustom ai-code-backends-infra-vterm-render-delay\\_>" nil t))
    (goto-char (point-min))
    (should-not (re-search-forward
                 "^(defcustom ai-code-backends-infra-eat-preserve-position\\_>" nil t))))

(ert-deftest test-ai-code-backends-infra-backend-files-own-backend-defcustoms ()
  "Backend-specific defcustoms should live in their backend modules."
  (with-temp-buffer
    (insert-file-contents "ai-code-backends-infra-vterm.el")
    (goto-char (point-min))
    (should (re-search-forward
             "^(defcustom ai-code-backends-infra-vterm-anti-flicker\\_>" nil t))
    (goto-char (point-min))
    (should (re-search-forward
             "^(defcustom ai-code-backends-infra-vterm-render-delay\\_>" nil t)))
  (with-temp-buffer
    (insert-file-contents "ai-code-backends-infra-eat.el")
    (goto-char (point-min))
    (should (re-search-forward
             "^(defcustom ai-code-backends-infra-eat-preserve-position\\_>" nil t))))

(ert-deftest test-ai-code-backends-infra-ghostel-forward-declarations-do-not-set-defaults ()
  "Ghostel forward declarations should not override Ghostel defaults."
  (with-temp-buffer
    (insert-file-contents "ai-code-backends-infra-ghostel.el")
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (setq forms (nreverse forms))
      (cl-labels ((find-defvar
                   (sexp symbol)
                   (cond
                    ((and (listp sexp)
                          (eq (car sexp) 'defvar)
                          (eq (cadr sexp) symbol))
                     sexp)
                    ((listp sexp)
                     (seq-some (lambda (child)
                                 (find-defvar child symbol))
                               sexp)))))
      (dolist (symbol '(ghostel-kill-buffer-on-exit
                        ghostel-set-title-function))
        (let ((form (seq-some (lambda (sexp)
                                (find-defvar sexp symbol))
                              forms)))
          (should form)
          (should (= (length form) 2))))))))

(ert-deftest test-ai-code-backends-infra-resolve-start-command-preserves-argv-boundaries ()
  "Start command resolution should retain each configured switch verbatim."
  (let ((result
         (ai-code-backends-infra--resolve-start-command
          "claude"
          '("--model" "model with spaces")
          nil
          "Claude")))
    (should
     (equal
      (plist-get result :argv)
      '("claude" "--model" "model with spaces")))))

(ert-deftest test-ai-code-backends-infra--accept-prompted-switches ()
  "Accepting the argument prompt should keep the configured argument list."
  (let ((switches '("run" "--config-file" "/my tools/a&b.yml" "--restore")))
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial &rest _) initial)))
      (let ((result (ai-code-backends-infra--resolve-start-command
                     "rovo" switches '(4) "Rovo")))
        (should (equal (plist-get result :argv) (cons "rovo" switches)))))))

(ert-deftest test-ai-code-backends-infra--edit-prompted-switches ()
  "Appending a quoted option should keep the original path together."
  (dolist (path '("/my tools/config.yml" "/tools/a&b.yml"
                  "/dev's tools/config.yml" "C:\\my tools\\rovo.yml"))
    (let ((switches (list "run" "--config-file" path)))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt initial &rest _)
                   (concat initial " --model \"some model\""))))
        (let ((result (ai-code-backends-infra--resolve-start-command
                       "rovo" switches '(4) "Rovo")))
          (should (equal (plist-get result :args)
                         (append switches '("--model" "some model")))))))))

(ert-deftest test-ai-code-backends-infra--resume-double-dash-prefills-uuid ()
  "A selected UUID should make `--resume' prompt with that id appended."
  (let ((uuid test-ai-code-backends-infra-valid-uuid)
        seen-prompt
        seen-initial
        seen-history
        result)
    (with-temp-buffer
      (transient-mark-mode 1)
      (insert uuid)
      (goto-char (point-min))
      (set-mark (point))
      (goto-char (point-max))
      (activate-mark)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt &optional initial-input history &rest _args)
                   (setq seen-prompt prompt
                         seen-initial initial-input
                         seen-history history)
                   initial-input)))
        (setq result
              (ai-code-backends-infra--resolve-start-command
               "claude" '("--resume") nil "Claude"))))
    (should (equal seen-prompt "Claude args: "))
    (should (equal seen-initial (format "--resume %s" uuid)))
    (should (eq seen-history 'ai-code-cli-args-history))
    (should (equal (plist-get result :args) `("--resume" ,uuid)))
    (should (equal (plist-get result :command)
                   (format "claude --resume %s" uuid)))))

(ert-deftest test-ai-code-backends-infra--resume-subcommand-prefills-uuid ()
  "A selected UUID should make `resume' prompt with that id appended."
  (let ((uuid test-ai-code-backends-infra-valid-uuid)
        seen-initial
        result)
    (with-temp-buffer
      (transient-mark-mode 1)
      (insert uuid)
      (goto-char (point-min))
      (set-mark (point))
      (goto-char (point-max))
      (activate-mark)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input _history &rest _args)
                   (setq seen-initial initial-input)
                   initial-input)))
        (setq result
              (ai-code-backends-infra--resolve-start-command
               "codex" '("resume") nil "Codex"))))
    (should (equal seen-initial (format "resume %s" uuid)))
    (should (equal (plist-get result :args) `("resume" ,uuid)))
    (should (equal (plist-get result :command)
                   (format "codex resume %s" uuid)))))

(ert-deftest test-ai-code-backends-infra--resume-ignores-non-uuid ()
  "A non-UUID region should not trigger resume prompting."
  (with-temp-buffer
    (transient-mark-mode 1)
    (insert "not-a-session-id")
    (goto-char (point-min))
    (set-mark (point))
    (goto-char (point-max))
    (activate-mark)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _args)
                 (ert-fail "non-UUID selection should not prompt"))))
      (let ((result (ai-code-backends-infra--resolve-start-command
                     "claude" '("--resume") nil "Claude")))
        (should (equal (plist-get result :args) '("--resume")))
        (should (equal (plist-get result :command) "claude --resume"))))))

(ert-deftest test-ai-code-backends-infra-session-working-directory-prompts-with-prefix ()
  "A prefix argument should prompt for the working directory."
  (let (seen)
    (cl-letf (((symbol-function 'ai-code--session-project-root)
               (lambda () "/project/"))
              ((symbol-function 'read-directory-name)
               (lambda (&rest args)
                 (setq seen args)
                 "/custom/")))
      (should (equal (ai-code-backends-infra--session-working-directory 'prefix-arg)
                     "/custom/")))
    (should (equal (nth 0 seen) "Working directory: "))
    (should (equal (nth 1 seen) "/project/"))
    (should (equal (nth 2 seen) "/project/"))
    (should (eq (nth 3 seen) t))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-forwards-options ()
  "Generic CLI startup should forward backend options and defer prepare-launch."
  (let ((process-table (make-hash-table :test 'equal))
        (escape-fn (lambda () nil))
        (cleanup-fn (lambda () nil))
        (post-start-fn (lambda (_buffer _process _instance) nil))
        (prepare-calls 0)
        captured
        captured-preparer)
    (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda (&optional _prompt-p) "/project/"))
              ((symbol-function 'ai-code-backends-infra--resolve-start-command)
               (lambda (program switches arg prompt-label)
                 (should (equal program "codex"))
                 (should (equal switches '("--quiet")))
                 (should (eq arg 'prefix-arg))
                 (should (equal prompt-label "Codex"))
                 '(:command "codex --quiet"
                   :argv ("codex" "--quiet"))))
              ((symbol-function 'ai-code-backends-infra--toggle-or-create-session)
               (lambda (&rest args)
                 (setq captured args
                       captured-preparer ai-code-backends-infra--launch-preparer))))
      (ai-code-backends-infra--start-cli-session
       (list :program "codex"
             :switches '("--quiet")
             :label "Codex"
             :process-table process-table
             :session-prefix "codex"
             :env-vars '("TERM_PROGRAM=vscode")
             :multiline-input-sequence "\r\n"
             :escape-function escape-fn
             :prepare-launch
             (lambda (working-dir argv)
               (cl-incf prepare-calls)
               (should (equal working-dir "/project/"))
               (should (equal argv '("codex" "--quiet")))
               (list :argv '("codex" "--quiet" "--mcp")
                     :env-vars '("AI_CODE_MCP_BEARER_TOKEN=secret")
                     :cleanup-fn cleanup-fn
                     :post-start-fn post-start-fn)))
       'prefix-arg))
    (should (zerop prepare-calls))
    (should (functionp captured-preparer))
    (should (equal captured
                   (list "/project/"
                         nil
                         process-table
                         '("codex" "--quiet")
                         escape-fn
                         nil
                         nil
                         "codex"
                         'prefix-arg
                         '("TERM_PROGRAM=vscode")
                         "\r\n"
                         nil)))
    (let ((prepared
           (let ((ai-code-backends-infra--launch-preparer captured-preparer))
             (ai-code-backends-infra--prepare-new-session-launch
              "/project/"
              '("codex" "--quiet")
              '("TERM_PROGRAM=vscode")
              nil
              nil
              (current-buffer)))))
      (should (= 1 prepare-calls))
      (should (equal (plist-get prepared :command) '("codex" "--quiet" "--mcp")))
      (should (equal (plist-get prepared :env-vars)
                     '("AI_CODE_MCP_BEARER_TOKEN=secret" "TERM_PROGRAM=vscode")))
      (should (eq (plist-get prepared :cleanup-fn) cleanup-fn))
      (should (eq (plist-get prepared :post-start-fn) post-start-fn)))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-skips-prepare-launch-on-reuse ()
  "Reusing a live session should not invoke `:prepare-launch'."
  (let* ((working-dir "/tmp/ai-code-reuse-skip-prepare/")
         (buffer-name "*antigravity[ai-code-reuse-skip-prepare]*")
         (buffer (get-buffer-create buffer-name))
         (process-table (make-hash-table :test 'equal))
         (process 'existing-process)
         (prepare-calls 0)
         (reused nil))
    (unwind-protect
        (progn
          (puthash (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "default")
                   process process-table)
          (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt-p) working-dir))
                    ((symbol-function 'ai-code-backends-infra--resolve-start-command)
                     (lambda (&rest _args) '(:argv ("agy"))))
                    ((symbol-function 'ai-code-backends-infra--resolve-session-target)
                     (lambda (&rest _args)
                       (list :instance-name "default"
                             :buffer-name buffer-name
                             :session-key
                             (cons (test-ai-code-backends-infra--session-dir working-dir)
                                   "default"))))
                    ((symbol-function 'process-live-p)
                     (lambda (candidate) (eq candidate process)))
                    ((symbol-function 'ai-code-backends-infra--reuse-existing-session)
                     (lambda (&rest _args) (setq reused t))))
            (ai-code-backends-infra--start-cli-session
             (list :program "agy"
                   :label "Antigravity"
                   :process-table process-table
                   :session-prefix "antigravity"
                   :prepare-launch
                   (lambda (_dir _argv)
                     (cl-incf prepare-calls)
                     '(:argv ("agy" "--add-dir" "/tmp/unused"))))
             nil))
          (should reused)
          (should (zerop prepare-calls)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-runs-prepare-launch-on-create ()
  "Creating a new session should invoke `:prepare-launch' and pass its metadata."
  (let* ((working-dir "/tmp/ai-code-create-prepare/")
         (process-table (make-hash-table :test 'equal))
         (cleanup-fn (lambda () nil))
         (post-start-fn (lambda (_buffer _process _instance) nil))
         (prepare-calls 0)
         captured)
    (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda (&optional _prompt-p) working-dir))
              ((symbol-function 'ai-code-backends-infra--resolve-start-command)
               (lambda (&rest _args) '(:argv ("agy"))))
              ((symbol-function 'ai-code-backends-infra--resolve-session-target)
               (lambda (&rest _args)
                 (list :instance-name "default"
                       :buffer-name "*antigravity[ai-code-create-prepare]*"
                       :session-key
                       (cons (test-ai-code-backends-infra--session-dir working-dir)
                             "default"))))
              ((symbol-function 'ai-code-backends-infra--create-new-session)
               (lambda (&rest args)
                 (setq captured args))))
      (ai-code-backends-infra--start-cli-session
       (list :program "agy"
             :label "Antigravity"
             :process-table process-table
             :session-prefix "antigravity"
             :env-vars '("EXTRA=1")
             :prepare-launch
             (lambda (dir argv)
               (cl-incf prepare-calls)
               (should (equal dir working-dir))
               (should (equal argv '("agy")))
               (list :argv '("agy" "--add-dir" "/tmp/agy-cfg")
                     :env-vars '("AI_CODE_MCP_BEARER_TOKEN=secret")
                     :cleanup-fn cleanup-fn
                     :post-start-fn post-start-fn)))
       nil))
    (should (= 1 prepare-calls))
    (should (equal (nth 2 captured) '("agy" "--add-dir" "/tmp/agy-cfg")))
    (should (equal (nth 3 captured) '("AI_CODE_MCP_BEARER_TOKEN=secret" "EXTRA=1")))
    (should (eq (nth 9 captured) cleanup-fn))
    (should (eq (nth 11 captured) post-start-fn))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-composes-post-start-fns ()
  "Deferred launch preparation should run its post-start hook before options."
  (let* ((working-dir "/tmp/ai-code-compose-post-start/")
         (process-table (make-hash-table :test 'equal))
         (call-order nil)
         captured-post-start)
    (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda (&optional _prompt-p) working-dir))
              ((symbol-function 'ai-code-backends-infra--resolve-start-command)
               (lambda (&rest _args) '(:argv ("pi"))))
              ((symbol-function 'ai-code-backends-infra--resolve-session-target)
               (lambda (&rest _args)
                 (list :instance-name "default"
                       :buffer-name "*pi[ai-code-compose-post-start]*"
                       :session-key
                       (cons (test-ai-code-backends-infra--session-dir working-dir)
                             "default"))))
              ((symbol-function 'ai-code-backends-infra--create-new-session)
               (lambda (&rest args)
                 (setq captured-post-start (nth 11 args)))))
      (ai-code-backends-infra--start-cli-session
       (list :program "pi"
             :label "Pi"
             :process-table process-table
             :session-prefix "pi"
             :post-start-fn
             (lambda (buffer process instance)
               (push (list 'options buffer process instance) call-order))
             :prepare-launch
             (lambda (_dir argv)
               (list :argv argv
                     :post-start-fn
                     (lambda (buffer process instance)
                       (push (list 'launch buffer process instance) call-order)))))
       nil))
    (should (functionp captured-post-start))
    (funcall captured-post-start 'buf 'proc "default")
    (should (equal (nreverse call-order)
                   '((launch buf proc "default")
                     (options buf proc "default"))))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-prompts-dir-after-args ()
  "Working directory prompting should happen after CLI args prompting.
The prefix argument should also force instance-name prompting."
  (let ((process-table (make-hash-table :test 'equal))
        call-order
        captured)
    (cl-letf (((symbol-function 'ai-code--session-project-root)
               (lambda () "/project/"))
              ((symbol-function 'ai-code-backends-infra--resolve-start-command)
               (lambda (program switches arg prompt-label)
                 (setq call-order (append call-order '(args)))
                 (should (equal program "codex"))
                 (should (equal switches '("--quiet")))
                 (should (eq arg 'prefix-arg))
                 (should (equal prompt-label "Codex"))
                 '(:command "codex --quiet")))
              ((symbol-function 'read-directory-name)
               (lambda (&rest _args)
                 (setq call-order (append call-order '(dir)))
                 "/custom/"))
              ((symbol-function 'ai-code-backends-infra--toggle-or-create-session)
               (lambda (&rest args)
                 (setq captured args))))
      (ai-code-backends-infra--start-cli-session
       (list :program "codex"
             :switches '("--quiet")
             :label "Codex"
             :process-table process-table
             :session-prefix "codex")
       'prefix-arg))
    (should (equal call-order '(args dir)))
    (cl-destructuring-bind
        (working-dir buffer-name seen-process-table argv
                     &optional escape-fn cleanup-fn instance-name prefix
                     force-prompt env-vars multiline-input-sequence
                     post-start-fn)
        captured
      (should (equal working-dir "/custom/"))
      (should-not buffer-name)
      (should (eq seen-process-table process-table))
      (should (equal argv '("codex" "--quiet")))
      (should-not escape-fn)
      (should-not cleanup-fn)
      (should-not instance-name)
      (should (equal prefix "codex"))
      (should (eq force-prompt 'prefix-arg))
      (should-not env-vars)
      (should-not multiline-input-sequence)
      (should-not post-start-fn))))

(ert-deftest test-ai-code-backends-infra-cli-switch-and-send-use-project-session ()
  "CLI wrapper switch and send helpers should resolve project sessions."
  (let (switch-args
        send-args)
    (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
               (lambda (&optional _prompt-p) "/project/"))
              ((symbol-function 'ai-code-backends-infra--switch-to-session-buffer)
               (lambda (&rest args)
                 (setq switch-args args)))
              ((symbol-function 'ai-code-backends-infra--send-line-to-session)
               (lambda (&rest args)
                 (setq send-args args))))
      (ai-code-backends-infra--cli-switch-to-buffer "Codex" "codex" 'force)
      (ai-code-backends-infra--cli-send-command "Codex" "codex" "hello"))
    (should (equal switch-args
                   '(nil "No Codex session for this project"
                         "codex" "/project/" force)))
    (should (equal send-args
                   '(nil "No Codex session for this project"
                         "hello" "codex" "/project/")))))

(ert-deftest test-ai-code-backends-infra-cli-show-resume-picker-prefers-last-accessed-buffer ()
  "Resume picker helper should reuse the last accessed matching session buffer."
  (let ((buffer (generate-new-buffer "*codex[test-last]*"))
        (ai-code-backends-infra--last-accessed-buffer nil)
        sent
        select-called)
    (unwind-protect
        (progn
          (setq ai-code-backends-infra--last-accessed-buffer buffer)
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-prefix "codex")
            (insert "prompt")
            (goto-char (point-max)))
          (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                     (lambda (&optional _prompt-p) "/project/"))
                    ((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (&rest _args)
                       (setq select-called t)
                       nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (string)
                       (setq sent string))))
            (ai-code-backends-infra--cli-show-resume-picker "codex")
            (with-current-buffer buffer
              (should (equal sent ""))
              (should (= (point) (point-min))))
            (should-not select-called)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-cli-show-resume-picker-pokes-buffer ()
  "Resume picker helper should poke the selected session buffer."
  (let ((buffer (generate-new-buffer "*codex[test]*"))
        sent)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                   (lambda (&optional _prompt-p) "/project/"))
                  ((symbol-function 'ai-code-backends-infra--select-session-buffer)
                   (lambda (prefix working-dir)
                     (should (equal prefix "codex"))
                     (should (equal working-dir "/project/"))
                     buffer))
                  ((symbol-function 'sit-for)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                   (lambda (string)
                     (setq sent string))))
          (with-current-buffer buffer
            (insert "prompt")
            (goto-char (point-max)))
          (ai-code-backends-infra--cli-show-resume-picker "codex")
          (with-current-buffer buffer
            (should (equal sent ""))
            (should (= (point) (point-min)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-buffer-user-visible-p ()
  "Return non-nil only when buffer has a visible window."
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _args) nil)))
        (should-not (ai-code-backends-infra--buffer-user-visible-p buf)))
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _args) (list (selected-window)))))
         (should (ai-code-backends-infra--buffer-user-visible-p buf))))))

(ert-deftest test-ai-code-backends-infra-vterm-notification-tracker-relinks-after-redraw ()
  "Re-linkify vterm output when a later redraw strips custom properties."
  (let* ((root (make-temp-file "ai-code-vterm-redraw-links-" t))
         (src-dir (expand-file-name "src" root))
         (file (expand-file-name "FileABC.java" src-dir))
         (buffer (generate-new-buffer "*codex[session-links]*"))
         (process 'fake-process)
         (output "src/FileABC.java:42\nhttps://example.com/path\n"))
    (unwind-protect
        (progn
          (make-directory src-dir t)
          (with-temp-file file
            (insert "class FileABC {}\n"))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-directory root)
            (cl-letf (((symbol-function 'process-buffer)
                       (lambda (_process) buffer)))
              (ai-code-backends-infra--vterm-notification-tracker
               (lambda (_process _input)
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (insert output)
                   ;; Simulate a later vterm redraw that rewrites the rendered text.
                   (run-at-time
                    0 nil
                    (lambda (buf text)
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (let ((inhibit-read-only t))
                            (erase-buffer)
                            (insert text)))))
                    buffer output)))
               process
               output))
            (sleep-for 0.02)
            (goto-char (point-min))
            (search-forward-regexp "src/FileABC\\.java:42")
            (should (equal (get-text-property (match-beginning 0) 'ai-code-session-link)
                           "src/FileABC.java:42"))
            (should-not (get-text-property (match-beginning 0) 'ai-code-session-link-type))
            (should-not (get-text-property (match-beginning 0) 'ai-code-session-link-data))
            (should (eq (get-text-property (match-beginning 0) 'face) 'link))
            (goto-char (point-min))
            (search-forward-regexp "https://example\\.com/path")
            (should (equal (get-text-property (match-beginning 0) 'ai-code-session-link)
                           "https://example.com/path"))
            (should-not (get-text-property (match-beginning 0) 'ai-code-session-link-type))
            (should-not (get-text-property (match-beginning 0) 'ai-code-session-link-data))
            (should (eq (get-text-property (match-beginning 0) 'face) 'link))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest test-ai-code-backends-infra-dim-sgr-extended-colors ()
  "Treat palette indices and RGB components as data, even across state changes."
  (should (equal (ai-code-backends-infra--normalize-dim-sgr
                  "\e[48;2;22;39;0;2mtext" nil)
                 '("\e[48;2;22;39;0;2;90mtext" . injected)))
  (should (equal (ai-code-backends-infra--normalize-dim-sgr
                  "\e[38;5;2mtext\e[22m" 'injected)
                 '("\e[38;5;2mtext\e[22m" . explicit)))
  (should (equal (ai-code-backends-infra--normalize-dim-sgr
                  "\e[39;2mtext\e[22m" 'explicit)
                 '("\e[39;2;90mtext\e[22;39m"))))

(ert-deftest test-ai-code-backends-infra-dim-sgr-keeps-backend-state-separate ()
  "Keep injected gray and explicit foregrounds independent across backends."
  (with-temp-buffer
    (should (equal (ai-code-backends-infra-ghostel--normalize-dim-sgr "\e[2m")
                   "\e[2;90m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr "\e[31m")
                   "\e[31m"))
    (should (equal (ai-code-backends-infra-ghostel--normalize-dim-sgr nil) ""))
    (should (equal (ai-code-backends-infra-ghostel--normalize-dim-sgr "\e[22m")
                   "\e[22;39m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr "\e[2m")
                   "\e[2m"))))

(ert-deftest test-ai-code-backends-infra-dim-sgr-keeps-buffer-state-separate ()
  "A fresh terminal buffer should never inherit an injected foreground."
  (dolist (normalize '(ai-code-backends-infra-ghostel--normalize-dim-sgr
                       ai-code-backends-infra--vterm-normalize-dim-sgr))
    (with-temp-buffer
      (should (equal (funcall normalize "\e[2m") "\e[2;90m"))
      (with-temp-buffer
        (should (equal (funcall normalize "\e[22m") "\e[22m")))
      (should (equal (funcall normalize "\e[22m") "\e[22;39m")))))

(ert-deftest test-ai-code-backends-infra-vterm-normalize-dim-sgr-uses-ansi-gray ()
  "SGR dim text without a foreground should use standard ANSI gray."
  (with-temp-buffer
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[2mtext\e[22m")
                   "\e[2;90mtext\e[22;39m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[2;4mtext\e[22m")
                   "\e[2;4;90mtext\e[22;39m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[2;31mtext\e[22m")
                   "\e[2;31mtext\e[22m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[38;2;1;2;3mtext\e[39m")
                   "\e[38;2;1;2;3mtext\e[39m"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[48;2;1;2;3mtext\e[49m")
                   "\e[48;2;1;2;3mtext\e[49m"))))

(ert-deftest test-ai-code-backends-infra-vterm-normalize-dim-sgr-preserves-explicit-foreground ()
  "SGR dim should not override an explicit foreground from an earlier sequence."
  (with-temp-buffer
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[31mred\e[2mdim\e[22mred")
                   "\e[31mred\e[2mdim\e[22mred"))
    (should-not ai-code-backends-infra--vterm-dim-foreground-active)))

(ert-deftest test-ai-code-backends-infra-vterm-normalize-dim-sgr-empty-param-resets ()
  "Empty SGR parameters should be treated as reset parameters."
  (with-temp-buffer
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[2;mtext")
                   "\e[2;mtext"))
    (should-not ai-code-backends-infra--vterm-dim-foreground-active)))

(ert-deftest test-ai-code-backends-infra-vterm-normalize-dim-sgr-cross-chunk ()
  "Injected gray foreground should be reset when SGR dim ends later."
  (with-temp-buffer
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[2mtext")
                   "\e[2;90mtext"))
    (should ai-code-backends-infra--vterm-dim-foreground-active)
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    " more")
                   " more"))
    (should (equal (ai-code-backends-infra--vterm-normalize-dim-sgr
                    "\e[22m")
                   "\e[22;39m"))
    (should-not ai-code-backends-infra--vterm-dim-foreground-active)))

(ert-deftest test-ai-code-backends-infra-vterm-notification-tracker-normalizes-dim-sgr ()
  "Vterm session output should normalize dim SGR before rendering."
  (let ((buffer (generate-new-buffer "*codex[dim-sgr]*"))
        (process 'fake-process)
        rendered)
    (unwind-protect
        (cl-letf (((symbol-function 'process-buffer)
                   (lambda (_process) buffer))
                  ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-session-link--schedule-linkify-recent-output)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--vterm-notification-tracker
           (lambda (_process input)
             (setq rendered input))
           process
           "\e[2mplaceholder\e[22m")
          (should (equal rendered "\e[2;90mplaceholder\e[22;39m")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--vterm-notification-tracker-intercepts-editor-before-render ()
  "Vterm should remove terminal editor requests before rendering output."
  (with-temp-buffer
    (rename-buffer (generate-new-buffer-name "*codex[editor-request]*"))
    (let ((buffer (current-buffer))
          (process 'fake-process)
          intercepted
          rendered)
      (cl-letf (((symbol-function 'process-buffer)
                 (lambda (_process) buffer))
                ((symbol-function 'ai-code-editor-viewport-filter-output)
                 (lambda (seen-process output)
                   (setq intercepted (list seen-process output))
                   "visible"))
                ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                 (lambda (&rest _args) nil))
                ((symbol-function 'ai-code-session-link--schedule-linkify-recent-output)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--vterm-notification-tracker
         (lambda (_process input)
           (setq rendered input))
         process
         "frame")
        (should (equal intercepted (list process "frame")))
        (should (equal rendered "visible"))))))

(ert-deftest test-ai-code-backends-infra-vterm-notification-tracker-ignores-non-session ()
  "Non-AI vterm output should pass through unchanged."
  (let ((buffer (generate-new-buffer "*vterm*"))
        (process 'fake-process)
        rendered)
    (unwind-protect
        (cl-letf (((symbol-function 'process-buffer)
                   (lambda (_process) buffer)))
          (ai-code-backends-infra--vterm-notification-tracker
           (lambda (_process input)
             (setq rendered input))
           process
           "\e[2mplaceholder\e[22m")
          (should (equal rendered "\e[2mplaceholder\e[22m")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-response-seen-visible ()
  "Mark responses as seen without notifying when visible."
  (let ((notification-count 0))
    (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
               (lambda (_buffer) t))
              ((symbol-function 'ai-code-notifications-response-ready)
               (lambda (&rest _args)
                 (setq notification-count (1+ notification-count)))))
      (with-temp-buffer
        (rename-buffer "*testbackend[test-dir]*" t)
        (setq ai-code-backends-infra--response-seen nil)
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should ai-code-backends-infra--response-seen)
        (should (= notification-count 0))))))

(ert-deftest test-ai-code-backends-infra-response-seen-notify-once ()
  "Notify once when responses complete while not visible."
  (let ((notification-count 0))
    (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
               (lambda (_buffer) nil))
              ((symbol-function 'ai-code-notifications-response-ready)
               (lambda (&rest _args)
                 (setq notification-count (1+ notification-count)))))
      (with-temp-buffer
        (rename-buffer "*testbackend[test-dir]*" t)
        (setq ai-code-backends-infra--response-seen nil)
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should ai-code-backends-infra--response-seen)
        (should (= notification-count 1))
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should (= notification-count 1))))))

(defmacro test-ai-code-backends-infra--with-busy-signal-session (visible &rest body)
  "Run BODY in a temporary session buffer shown when VISIBLE is non-nil.
Bind `notifications' to the list of notified backend names and `marked'
to the attention states set, both most recent first."
  (declare (indent 1))
  `(let ((notifications nil)
         (marked nil))
     (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
                (lambda (_buffer) ,visible))
               ((symbol-function 'ai-code-notifications-response-ready)
                (lambda (&optional backend) (push backend notifications)))
               ((symbol-function 'ai-code-session-attention-mark)
                (lambda (_buffer state) (push state marked))))
       (with-temp-buffer
         (rename-buffer "*testbackend[test-dir]*" t)
         ,@body))))

(ert-deftest test-ai-code-backends-infra-busy-signal-ignores-repaint-output ()
  "Once a session reports its busy state, a repaint is not a response.
Regression test: a focus event made Claude Code repaint a hidden Ghostel
session, and the idle timer then reported a finished response."
  (test-ai-code-backends-infra--with-busy-signal-session nil
    (let ((ai-code-backends-infra-idle-delay 0.05))
      (ai-code-backends-infra-note-busy-state (current-buffer) t)
      (ai-code-backends-infra-note-busy-state (current-buffer) nil)
      (setq notifications nil marked nil)
      (ai-code-backends-infra--note-meaningful-output)
      (should-not ai-code-backends-infra--idle-timer)
      (sleep-for 0.1)
      (ai-code-backends-infra--check-response-complete (current-buffer))
      (should-not notifications)
      (should-not marked))))

(ert-deftest test-ai-code-backends-infra-busy-signal-idle-notifies-once ()
  "A hidden session going from busy to idle notifies once."
  (test-ai-code-backends-infra--with-busy-signal-session nil
    (ai-code-backends-infra-note-busy-state (current-buffer) t)
    (should-not notifications)
    (ai-code-backends-infra-note-busy-state (current-buffer) nil)
    (should (equal notifications '("testbackend")))
    (should (equal marked '(done)))
    (ai-code-backends-infra-note-busy-state (current-buffer) nil)
    (should (equal notifications '("testbackend")))
    (ai-code-backends-infra-note-busy-state (current-buffer) t)
    (ai-code-backends-infra-note-busy-state (current-buffer) nil)
    (should (equal notifications '("testbackend" "testbackend")))))

(ert-deftest test-ai-code-backends-infra-busy-signal-idle-visible-is-seen ()
  "A visible session going from busy to idle is seen, not notified."
  (test-ai-code-backends-infra--with-busy-signal-session t
    (ai-code-backends-infra-note-busy-state (current-buffer) t)
    (should-not ai-code-backends-infra--response-seen)
    (ai-code-backends-infra-note-busy-state (current-buffer) nil)
    (should ai-code-backends-infra--response-seen)
    (should-not notifications)
    (should-not marked)))

(ert-deftest test-ai-code-backends-infra-busy-signal-idle-without-busy ()
  "A first idle report completes nothing, but output no longer counts.
Claude Code reports idle at startup; its startup screen is no response."
  (test-ai-code-backends-infra--with-busy-signal-session nil
    (let ((ai-code-backends-infra-idle-delay 60))
      (ai-code-backends-infra--note-meaningful-output)
      (let ((timer ai-code-backends-infra--idle-timer))
        (should (timerp timer))
        (ai-code-backends-infra-note-busy-state (current-buffer) nil)
        (should-not ai-code-backends-infra--idle-timer)
        (should-not (memq timer timer-list)))
      (ai-code-backends-infra--note-meaningful-output)
      (should-not ai-code-backends-infra--idle-timer)
      (should-not notifications)
      (should-not marked)
      (should (eq ai-code-backends-infra--busy-signal 'idle)))))

(ert-deftest test-ai-code-backends-infra-busy-signal-cancels-idle-timer ()
  "A busy report replaces a pending idle check and marks the session working."
  (let (working)
    (cl-letf (((symbol-function 'ai-code-session-attention-set-working)
               (lambda (_buffer value) (push value working))))
      (with-temp-buffer
        (let ((ai-code-backends-infra-idle-delay 60))
          (ai-code-backends-infra--note-meaningful-output)
          (let ((timer ai-code-backends-infra--idle-timer))
            (should (timerp timer))
            (ai-code-backends-infra-note-busy-state (current-buffer) t)
            (should-not ai-code-backends-infra--idle-timer)
            (should-not (memq timer timer-list))
            (should (equal working '(t t)))))))))

(defmacro test-ai-code-backends-infra--with-program-status-session (&rest body)
  "Run BODY in a temporary buffer reading OSC 7501 output.
Bind `states' to the program states noted for the session, `replies' to
the strings sent to the process, and `feed' to a function sending its
argument as output, all lists most recent first."
  (declare (indent 0))
  `(let ((states nil)
         (replies nil))
     (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
               ((symbol-function 'process-send-string)
                (lambda (_process string) (push string replies)))
               ((symbol-function 'ai-code-session-attention-note-program-state)
                (lambda (buffer state)
                  (should (eq buffer (current-buffer)))
                  (push (list 'attention state) states)))
               ((symbol-function 'ai-code-backends-infra-note-busy-state)
                (lambda (buffer busy)
                  (should (eq buffer (current-buffer)))
                  (push (list 'busy busy) states))))
       (with-temp-buffer
         (let ((feed (lambda (output)
                       (ai-code-backends-infra--note-program-status-output
                        'fake-process output))))
           ,@body)))))

(ert-deftest test-ai-code-backends-infra-program-status-working-then-idle ()
  "OSC 7501 working, then idle, reaches attention and busy state.
BEL and ST both end a report; a repeated state is noted once."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "text\e]7501;state=working\aredraw")
    (funcall feed "\e]7501;state=working:progress=40\e\\")
    (funcall feed "\e]7501;state=done:app=codex\e\\\e]7501;state=idle\a")
    (should (equal (nreverse states)
                   '((attention working) (busy t)
                     (attention done) (busy nil)
                     (attention idle) (busy nil))))
    (should-not replies)))

(ert-deftest test-ai-code-backends-infra-program-status-one-chunk-turn ()
  "A turn reported as working then done in one chunk still completes."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "\e]7501;state=working\a...\e]7501;state=done\a")
    (should (equal (nreverse states)
                   '((attention working) (busy t)
                     (attention done) (busy nil))))))

(ert-deftest test-ai-code-backends-infra-program-status-split-sequence ()
  "A report split across output chunks is read once complete."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "output\e]75")
    (should-not states)
    (funcall feed "01;state=wor")
    (should-not states)
    (funcall feed "king\e")
    (should-not states)
    (funcall feed "\\more")
    (should (equal states '((busy t) (attention working))))
    (should (equal ai-code-backends-infra--program-status-pending ""))))

(ert-deftest test-ai-code-backends-infra-program-status-answers-query ()
  "The support query gets one reply, even when split across chunks."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "\e]7501;?\e\\\e[c")
    (should (equal replies '("\e]7501;?\e\\")))
    (funcall feed "\e]7501;")
    (funcall feed "?\a")
    (should (equal replies '("\e]7501;?\e\\" "\e]7501;?\e\\")))
    (funcall feed "\e]7501;?:states=idle,working,done,blocked,error\e\\")
    (should (equal replies '("\e]7501;?\e\\" "\e]7501;?\e\\")))
    (should-not states)))

(ert-deftest test-ai-code-backends-infra-program-status-blocked-child-wins ()
  "A blocked child record wins over a working root, and clear removes it."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "\e]7501;state=working\a")
    (funcall feed "\e]7501;state=blocked:id=tool/1:kind=permission\a")
    (funcall feed "\e]7501;state=clear:id=tool\a")
    (funcall feed "\e]7501;state=clear\a")
    (should (equal (nreverse states)
                   '((attention working) (busy t)
                     (attention blocked) (busy nil)
                     (attention working) (busy t)
                     (attention nil) (busy nil))))
    (should-not ai-code-backends-infra--program-status-records)))

(ert-deftest test-ai-code-backends-infra-program-status-ignores-invalid ()
  "Unknown states, invalid ids, oversized reports and cut-off sequences change nothing."
  (test-ai-code-backends-infra--with-program-status-session
    (funcall feed "\e]7501;state=thinking\a")
    (funcall feed "\e]7501;state=working:id=bad id\a")
    (funcall feed "\e]7501;state=working:id=bad\nid\a")
    (funcall feed (concat "\e]7501;state=working:id="
                          (mapconcat (lambda (_) (make-string 32 ?a))
                                     (number-sequence 1 5) "/")
                          "\a"))
    (funcall feed "\e]7501;state=working\e[0m\a")
    (funcall feed (concat "\e]7501;state=working:msg=" (make-string 5000 ?A) "\a"))
    (should-not states)
    (should-not ai-code-backends-infra--program-status-records)
    (funcall feed (concat "\e]7501;msg=" (make-string 5000 ?A)))
    (should (equal ai-code-backends-infra--program-status-pending ""))
    (should-not states)))

(ert-deftest test-ai-code-backends-infra-program-status-caps-records ()
  "Retain at most `ai-code-backends-infra--program-status-max-records' entries while preserving root."
  (test-ai-code-backends-infra--with-program-status-session
    (let ((ai-code-backends-infra--program-status-max-records 4))
      (dotimes (i 6)
        (funcall feed (format "\e]7501;state=working:id=task-%d\a" i)))
      (should (equal (mapcar #'car ai-code-backends-infra--program-status-records)
                     '("task-5" "task-4" "task-3" "task-2")))))
  ;; Evicting child records must not drop an active root record or flip tab-bar badge / notifications.
  (let ((ai-code-session--sessions (make-hash-table :test 'equal))
        (ai-code-backends-infra--program-status-max-records 4)
        (notifications nil)
        (buffer (get-buffer-create "*claude[test-root-cap]*")))
    (unwind-protect
        (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
                  ((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
                   (lambda (_buffer) nil))
                  ((symbol-function 'ai-code-notifications-response-ready)
                   (lambda (&optional backend) (push backend notifications))))
          (let ((session (ai-code-session-register
                          :buffer buffer :backend 'claude :repo-root "/tmp/proj"
                          :metadata '(:status "running"))))
            (with-current-buffer buffer
              (ai-code-backends-infra--note-program-status-output
               'fake-process "\e]7501;state=working\a")
              (should (eq (ai-code-session-attention--display-state session) 'working))
              (dotimes (i 6)
                (ai-code-backends-infra--note-program-status-output
                 'fake-process (format "\e]7501;state=working:id=task-%d\a" i)))
              (should (equal (mapcar #'car ai-code-backends-infra--program-status-records)
                             '("task-5" "task-4" "task-3" "")))
              (should (eq (ai-code-session-attention--display-state session) 'working))
              (should-not notifications)
              (ai-code-backends-infra--note-program-status-output
               'fake-process "\e]7501;state=done\a")
              (should (eq (ai-code-session-attention--display-state session) 'done))
              (should (equal notifications '("claude"))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-notification-tracker-reads-program-status ()
  "Vterm session output is read for OSC 7501 before vterm renders it."
  (with-temp-buffer
    (rename-buffer (generate-new-buffer-name "*codex[program-status]*"))
    (let ((buffer (current-buffer))
          events)
      (cl-letf (((symbol-function 'process-buffer) (lambda (_process) buffer))
                ((symbol-function 'ai-code-backends-infra--note-program-status-output)
                 (lambda (process output)
                   (should (eq (current-buffer) buffer))
                   (push (list 'status process output) events)))
                ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                 #'ignore)
                ((symbol-function 'ai-code-session-link--schedule-linkify-recent-output)
                 #'ignore))
        (ai-code-backends-infra--vterm-notification-tracker
         (lambda (_process input) (push (list 'render input) events))
         'fake-process
         "\e]7501;?\a\e[c")
        (should (equal (nreverse events)
                       '((status fake-process "\e]7501;?\a\e[c")
                         (render "\e]7501;?\a\e[c"))))))))

(ert-deftest test-ai-code-backends-infra-response-hidden-marks-attention-done ()
  "A response that completes while hidden marks the session as done."
  (let (marked)
    (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
               (lambda (_buffer) nil))
              ((symbol-function 'ai-code-notifications-response-ready) #'ignore)
              ((symbol-function 'ai-code-session-attention-mark)
               (lambda (buffer state) (setq marked (list buffer state)))))
      (with-temp-buffer
        (rename-buffer "*testbackend[test-dir]*" t)
        (setq ai-code-backends-infra--response-seen nil)
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should (equal marked (list (current-buffer) 'done)))))))

(ert-deftest test-ai-code-backends-infra-meaningful-output-clears-attention-done ()
  "New output means the agent is working again, so done is cleared."
  (let (cleared)
    (cl-letf (((symbol-function 'ai-code-backends-infra--schedule-idle-check)
               #'ignore)
              ((symbol-function 'ai-code-session-attention-clear)
               (lambda (buffer state) (setq cleared (list buffer state)))))
      (with-temp-buffer
        (ai-code-backends-infra--note-meaningful-output)
        (should (equal cleared (list (current-buffer) 'done)))))))

(ert-deftest test-ai-code-backends-infra-meaningful-output-marks-working ()
  "New output means the agent is working."
  (let (working)
    (cl-letf (((symbol-function 'ai-code-backends-infra--schedule-idle-check)
               #'ignore)
              ((symbol-function 'ai-code-session-attention-set-working)
               (lambda (buffer value) (setq working (list buffer value)))))
      (with-temp-buffer
        (ai-code-backends-infra--note-meaningful-output)
        (should (equal working (list (current-buffer) t)))))))

(ert-deftest test-ai-code-backends-infra-idle-clears-working-even-when-visible ()
  "An idle terminal is no longer working, whether or not it is shown."
  (let (working)
    (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
               (lambda (_buffer) t))
              ((symbol-function 'ai-code-session-attention-set-working)
               (lambda (buffer value) (setq working (list buffer value)))))
      (with-temp-buffer
        (rename-buffer "*testbackend[test-dir]*" t)
        (setq ai-code-backends-infra--response-seen nil)
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should (equal working (list (current-buffer) nil)))))))

(ert-deftest test-ai-code-backends-infra-response-not-idle-reschedules ()
  "Reschedule idle checks when meaningful output is too recent."
  (let ((scheduled nil)
        (ai-code-backends-infra-idle-delay 10.0))
    (cl-letf (((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
               (lambda (_buffer) nil))
              ((symbol-function 'ai-code-backends-infra--schedule-idle-check)
               (lambda () (setq scheduled t)))
              ((symbol-function 'ai-code-notifications-response-ready)
               (lambda (&rest _args)
                 (error "Should not notify"))))
      (with-temp-buffer
        (rename-buffer "*testbackend[test-dir]*" t)
        (setq ai-code-backends-infra--response-seen nil)
        (setq ai-code-backends-infra--last-meaningful-output-time (float-time))
        (ai-code-backends-infra--check-response-complete (current-buffer))
        (should-not ai-code-backends-infra--response-seen)
        (should scheduled)))))

(ert-deftest test-ai-code-backends-infra-sync-reflow-filter-advice-vterm ()
  "Do not install height-only reflow advice for vterm."
  (let ((handler 'ai-code-backends-infra--test-resize-vterm)
        (ai-code-backends-infra--reflow-advised-handlers nil))
    (fset handler (lambda (&rest args) args))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda () handler)))
          (let ((ai-code-backends-infra-terminal-backend 'vterm)
                (ai-code-backends-infra-prevent-reflow-glitch t))
            (ai-code-backends-infra--sync-reflow-filter-advice)
            (should-not (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                         handler)))
          (advice-add handler :around #'ai-code-backends-infra--terminal-reflow-filter)
          (setq ai-code-backends-infra--reflow-advised-handlers nil)
          (let ((ai-code-backends-infra-terminal-backend 'vterm)
                (ai-code-backends-infra-prevent-reflow-glitch t))
            (ai-code-backends-infra--sync-reflow-filter-advice)
            (should-not (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                         handler))))
      (when (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter handler)
        (advice-remove handler #'ai-code-backends-infra--terminal-reflow-filter))
      (fmakunbound handler))))

(ert-deftest test-ai-code-backends-infra-sync-reflow-filter-advice-eat ()
  "Install reflow advice for eat when glitch prevention is enabled."
  (let ((handler 'ai-code-backends-infra--test-resize-eat)
        (ai-code-backends-infra--reflow-advised-handlers nil))
    (fset handler (lambda (&rest args) args))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda () handler)))
          (let ((ai-code-backends-infra-terminal-backend 'eat)
                (ai-code-backends-infra-prevent-reflow-glitch t)
                (ai-code-backends-infra-eat-preserve-position nil))
            (ai-code-backends-infra--sync-reflow-filter-advice)
            (should (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                     handler)))
          (when (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                 handler)
            (advice-remove handler #'ai-code-backends-infra--terminal-reflow-filter))
          (setq ai-code-backends-infra--reflow-advised-handlers nil)
          (let ((ai-code-backends-infra-terminal-backend 'eat)
                (ai-code-backends-infra-prevent-reflow-glitch t)
                (ai-code-backends-infra-eat-preserve-position t))
            (ai-code-backends-infra--sync-reflow-filter-advice)
            (should (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                     handler))))
      (when (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter handler)
        (advice-remove handler #'ai-code-backends-infra--terminal-reflow-filter))
      (fmakunbound handler))))

(ert-deftest test-ai-code-backends-infra-sync-reflow-filter-advice-clears-stale-handler ()
  "Switching backend should remove stale reflow advice from old handler."
  (let ((vterm-handler 'ai-code-backends-infra--test-resize-vterm-stale)
        (eat-handler 'ai-code-backends-infra--test-resize-eat-stale)
        (ai-code-backends-infra--reflow-advised-handlers nil))
    (fset vterm-handler (lambda (&rest args) args))
    (fset eat-handler (lambda (&rest args) args))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda ()
                     (pcase ai-code-backends-infra-terminal-backend
                       ('vterm vterm-handler)
                       ('eat eat-handler)
                       (_ (error "Unexpected backend"))))))
          (advice-add vterm-handler :around #'ai-code-backends-infra--terminal-reflow-filter)
          (setq ai-code-backends-infra--reflow-advised-handlers (list vterm-handler))
          (let ((ai-code-backends-infra-terminal-backend 'eat)
                (ai-code-backends-infra-prevent-reflow-glitch t)
                (ai-code-backends-infra-eat-preserve-position nil))
            (ai-code-backends-infra--sync-reflow-filter-advice))
          (should-not (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                       vterm-handler))
          (should (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter
                                   eat-handler)))
      (dolist (handler (list vterm-handler eat-handler))
        (when (advice-member-p #'ai-code-backends-infra--terminal-reflow-filter handler)
          (advice-remove handler #'ai-code-backends-infra--terminal-reflow-filter))
        (fmakunbound handler)))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-dimensions-ghostel-uses-generic-pty-resize ()
  "Ghostel dimension sync should not call removed Ghostel private handlers."
  (let ((set-size-calls nil))
    (cl-letf (((symbol-function 'get-buffer-process)
               (lambda (_buffer) 'ghostel-proc))
              ((symbol-function 'window-live-p)
               (lambda (_window) t))
              ((symbol-function 'window-body-height)
               (lambda (_window) 24))
              ((symbol-function 'window-body-width)
               (lambda (_window) 90))
              ((symbol-function 'set-process-window-size)
               (lambda (process height width)
                 (push (list process height width) set-size-calls))))
      (with-temp-buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
        (ai-code-backends-infra--sync-terminal-dimensions
         (current-buffer)
         'mock-window)))
    (should (equal set-size-calls '((ghostel-proc 24 90))))))

(ert-deftest test-ai-code-backends-infra-display-buffer-in-side-window-uses-body-width ()
  "Horizontal side windows should size to the configured body width."
  (with-temp-buffer
    (let ((ai-code-backends-infra-use-side-window t)
          (ai-code-backends-infra-window-side 'right)
          (ai-code-backends-infra-window-width 100)
          (ai-code-backends-infra-focus-on-open nil)
          captured-entry
          resize-call)
      (rename-buffer " *ai-code-side-width*" t)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (_buffer &optional _action)
                   (setq captured-entry (car display-buffer-alist))
                   'fake-window))
                ((symbol-function 'window-body-width)
                 (lambda (&rest _args) 96))
                ((symbol-function 'window-resizable)
                 (lambda (_window delta &rest _args) delta))
                ((symbol-function 'window-preserve-size) #'ignore)
                ((symbol-function 'ai-code-backends-infra--record-side-window-size)
                 #'ignore)
                ((symbol-function 'window-resize)
                 (lambda (window delta horizontal &optional _ignore)
                   (setq resize-call (list window delta horizontal)))))
        (ai-code-backends-infra--display-buffer-in-side-window (current-buffer))
        (should (functionp (cdr (assq 'window-width captured-entry))))
        (funcall (cdr (assq 'window-width captured-entry)) 'fake-window)
        (should (equal resize-call '(fake-window 4 t)))))))

(ert-deftest test-ai-code-backends-infra-display-buffer-linkifies-visible-ghostel-images ()
  "Displaying a Ghostel session should scan only visible text for images."
  (let ((ai-code-backends-infra-use-side-window nil)
        (ai-code-backends-infra-focus-on-open nil)
        displayed-buffer
        display-linkified-window)
    (with-temp-buffer
      (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _args)
                   (setq displayed-buffer buffer)
                   (selected-window)))
                ((symbol-function 'ai-code-backends-infra--sync-terminal-dimensions)
                 (lambda (&rest _args) nil))
                ((symbol-function
                  'ai-code-ghostel-image-preview-schedule-visible-linkify)
                 (lambda (window)
                   (setq display-linkified-window window))))
        (ai-code-backends-infra--display-buffer-in-side-window
         (current-buffer))
        (should (eq displayed-buffer (current-buffer)))
        (should (eq display-linkified-window (selected-window)))))))

(ert-deftest test-ai-code-backends-infra-terminal-reflow-filter-ignores-non-ai-vterm-buffer ()
  "The reflow filter should pass through non-session vterm buffers."
  (with-temp-buffer
    (rename-buffer "*vterm*" t)
    (let ((ai-code-backends-infra-terminal-backend 'vterm)
          (ai-code-backends-infra-prevent-reflow-glitch t)
          (original-called nil))
      (cl-letf (((symbol-function 'window-list)
                 (lambda (&rest _args) (list 'fake-window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer))))
        (should (eq (ai-code-backends-infra--terminal-reflow-filter
                     (lambda (&rest _args)
                       (setq original-called t)
                       'native-result)
                     'fake-arg)
                    'native-result))
        (should original-called)))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-dimensions-vterm-height-change ()
  "Vterm height changes should go through the native resize handler."
  (let* ((buffer (get-buffer-create "*codex[vterm-height-resize]*"))
         (process (start-process "ai-code-vterm-resize-test"
                                 buffer
                                 "sleep"
                                 "5"))
         (window 'fake-window)
         (height 24)
         (width 80)
         resize-calls
         rendered
         cancelled-timer)
    (unwind-protect
        (cl-letf (((symbol-function 'window-live-p)
                   (lambda (candidate) (eq candidate window)))
                  ((symbol-function 'get-buffer-window-list)
                   (lambda (_buffer &rest _args) (list window)))
                  ((symbol-function 'window-body-height)
                   (lambda (_window) height))
                  ((symbol-function 'window-body-width)
                   (lambda (_window) width))
                  ((symbol-function 'set-process-window-size)
                   (lambda (&rest _args)
                     (ert-fail "vterm sync should use the native resize handler")))
                  ((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda (&optional backend)
                     (should (eq backend 'vterm))
                     (lambda (proc windows)
                       (push (list proc windows height width) resize-calls)
                       (cons width height))))
                  ((symbol-function 'cancel-timer)
                   (lambda (timer) (setq cancelled-timer timer)))
                  ((symbol-function 'vterm--filter)
                   (lambda (proc data)
                     (push (list proc data ai-code-backends-infra-vterm-anti-flicker)
                           rendered))))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (setq-local ai-code-backends-infra--vterm-render-timer 'mock-timer)
            (setq-local ai-code-backends-infra--vterm-render-queue "old-redraw-1")
            (ai-code-backends-infra--sync-terminal-dimensions buffer window)
            (setq height 18)
            (setq-local ai-code-backends-infra--vterm-render-queue "old-redraw-2")
            (ai-code-backends-infra--sync-terminal-dimensions buffer window)
            (should (null ai-code-backends-infra--vterm-render-timer))
            (should-not ai-code-backends-infra--vterm-render-queue))
          (should (eq cancelled-timer 'mock-timer))
          (should (equal (nreverse resize-calls)
                         `((,process (,window) 24 80)
                           (,process (,window) 18 80)))))
          (should (equal (nreverse rendered)
                         `((,process "old-redraw-1" nil)
                           (,process "old-redraw-2" nil)))))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-dimensions-vterm-width-change ()
  "Vterm width changes should go through the native resize handler."
  (let* ((buffer (get-buffer-create "*codex[vterm-width-resize]*"))
         (process (start-process "ai-code-vterm-width-resize-test"
                                 buffer
                                 "sleep"
                                 "5"))
         (window 'fake-window)
         (height 24)
         (width 80)
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'window-live-p)
                   (lambda (candidate) (eq candidate window)))
                  ((symbol-function 'get-buffer-window-list)
                   (lambda (_buffer &rest _args) (list window)))
                  ((symbol-function 'window-body-height)
                   (lambda (_window) height))
                  ((symbol-function 'window-body-width)
                   (lambda (_window) width))
                  ((symbol-function 'set-process-window-size)
                   (lambda (&rest _args)
                     (ert-fail "vterm sync should not call generic process sizing")))
                  ((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda (&optional backend)
                     (should (eq backend 'vterm))
                     (lambda (proc windows)
                       (push (list proc windows height width) calls)
                       (cons width height)))))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (ai-code-backends-infra--sync-terminal-dimensions buffer window)
            (setq width 100)
            (ai-code-backends-infra--sync-terminal-dimensions buffer window))
          (should (equal (nreverse calls)
                         `((,process (,window) 24 80)
                           (,process (,window) 24 100)))))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-cursor-vterm-copy-mode ()
  "Show an Emacs cursor in vterm copy mode and restore terminal cursor on exit."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (setq-local cursor-type nil)
    (setq-local vterm-copy-mode t)
    (ai-code-backends-infra--sync-terminal-cursor)
    (should (eq cursor-type t))
    (should ai-code-backends-infra--navigation-cursor-active)
    (should (null ai-code-backends-infra--terminal-active-cursor-type))
    (setq-local vterm-copy-mode nil)
    (ai-code-backends-infra--sync-terminal-cursor)
    (should-not ai-code-backends-infra--navigation-cursor-active)
    (should (null cursor-type))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-cursor-eat-emacs-mode ()
  "Show an Emacs cursor in Eat navigation mode and restore terminal cursor on exit."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'eat)
    (setq-local eat-terminal t)
    (setq-local eat--semi-char-mode t)
    (setq-local buffer-read-only nil)
    (setq-local cursor-type 'bar)
    (setq-local buffer-read-only t)
    (setq-local eat--semi-char-mode nil)
    (ai-code-backends-infra--sync-terminal-cursor)
    (should (eq cursor-type t))
    (should ai-code-backends-infra--navigation-cursor-active)
    (should (eq ai-code-backends-infra--terminal-active-cursor-type 'bar))
    (setq-local buffer-read-only nil)
    (setq-local eat--semi-char-mode t)
    (ai-code-backends-infra--sync-terminal-cursor)
    (should-not ai-code-backends-infra--navigation-cursor-active)
    (should (eq cursor-type 'bar))))

(ert-deftest test-ai-code-backends-infra-terminal-navigation-mode-p-ghostel-copy-mode ()
  "Ghostel copy mode should count as terminal navigation mode."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
    (setq-local ghostel--copy-mode-active t)
    (should (ai-code-backends-infra--terminal-navigation-mode-p))
    (setq-local ghostel--copy-mode-active nil)
    (setq-local ghostel--input-mode 'copy)
    (should (ai-code-backends-infra--terminal-navigation-mode-p))
    (setq-local ghostel--input-mode 'semi-char)
    (should-not (ai-code-backends-infra--terminal-navigation-mode-p))))

(ert-deftest test-ai-code-backends-infra-configure-vterm-buffer-installs-cursor-sync-hook ()
  "Configuring a vterm buffer should install copy-mode cursor synchronization."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (let ((ai-code-backends-infra--vterm-advices-installed t))
      (ai-code-backends-infra--configure-vterm-buffer))
    (should (memq #'ai-code-backends-infra--sync-terminal-cursor
                  vterm-copy-mode-hook))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-delegates-to-vterm-module ()
  "Session creation should delegate vterm specifics to the vterm module."
  (let* ((ai-code-backends-infra-terminal-backend 'vterm)
         (buffer-name "*test-ai-code-vterm-delegate*")
         (expected (cons 'delegated-buffer 'delegated-process))
         delegated-call)
    (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
               (lambda () nil))
              ((symbol-function 'ai-code-backends-infra-vterm-create-session)
               (lambda (target-buffer working-dir command env-vars)
                 (setq delegated-call
                       (list target-buffer working-dir command env-vars))
                 expected))
              ((symbol-function 'vterm)
               (lambda (target-buffer)
                 (get-buffer-create target-buffer)))
              ((symbol-function 'get-buffer-process)
               (lambda (_buffer) 'legacy-process))
              ((symbol-function 'ai-code-backends-infra--set-session-directory)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-backends-infra--configure-vterm-buffer)
               (lambda () nil)))
      (should (equal (ai-code-backends-infra--create-terminal-session
                      buffer-name
                      default-directory
                      "echo hi"
                      '("FOO=1"))
                     expected))
      (should (equal delegated-call
                     (list buffer-name
                           default-directory
                           '("echo" "hi")
                           '("FOO=1")))))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-adds-eat-cursor-sync-hook ()
  "Eat sessions should track navigation-mode cursor handoff locally."
  (let* ((buffer-name "*test-ai-code-eat-cursor-sync*")
         (buffer (get-buffer-create buffer-name))
         (ai-code-backends-infra-terminal-backend 'eat))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'eat-mode)
                   (lambda () nil))
                  ((symbol-function 'eat-exec)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'get-buffer-process)
                   (lambda (_buffer) nil)))
          (ai-code-backends-infra--create-terminal-session
           buffer-name
           default-directory
           "echo hi"
           nil)
          (with-current-buffer buffer
            (should (memq #'ai-code-backends-infra--sync-terminal-cursor
                          post-command-hook))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-eat-uses-portable-term-name ()
  "Eat startup should preserve the portable TERM value used before the refactor."
  (let* ((buffer-name "*test-ai-code-eat-term-name*")
         (buffer (get-buffer-create buffer-name))
         (ai-code-backends-infra-terminal-backend 'eat)
         captured-term-name)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'eat-mode)
                   (lambda () nil))
                  ((symbol-function 'eat-exec)
                   (lambda (&rest _args)
                     (setq captured-term-name eat-term-name)))
                  ((symbol-function 'get-buffer-process)
                   (lambda (_buffer) nil)))
          (ai-code-backends-infra--create-terminal-session
           buffer-name
           default-directory
           "echo hi"
           nil)
          (should (equal captured-term-name "xterm-256color")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-eat-uses-working-directory ()
  "Eat session buffers should keep WORKING-DIR as `default-directory'."
  (let* ((buffer-name "*test-ai-code-eat-working-dir*")
         (buffer (get-buffer-create buffer-name))
         (working-dir (make-temp-file "ai-code-eat-working-dir-" t))
         (ai-code-backends-infra-terminal-backend 'eat))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'eat-mode)
                   (lambda () nil))
                  ((symbol-function 'eat-exec)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'get-buffer-process)
                   (lambda (_buffer) nil)))
          (let ((default-directory "/tmp/"))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             working-dir
             "echo hi"
             nil))
          (with-current-buffer buffer
            (should (equal default-directory
                           (file-name-as-directory
                            (expand-file-name working-dir))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (file-directory-p working-dir)
        (delete-directory working-dir t)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-eat-filter-ignores-dead-buffer ()
  "Eat filter wrapper should skip bookkeeping when session buffer is dead."
  (let* ((buffer-name "*test-ai-code-eat-dead-buffer*")
         (buffer (get-buffer-create buffer-name))
         (ai-code-backends-infra-terminal-backend 'eat)
         (wrapped-filter nil)
         (orig-filter-called nil)
         (strip-called nil)
         (note-called nil)
         (linkify-called nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'eat-mode)
                     (lambda () nil))
                    ((symbol-function 'eat-exec)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'get-buffer-process)
                     (lambda (_buffer) 'eat-proc))
                    ((symbol-function 'process-filter)
                     (lambda (_process)
                       (lambda (_process _output)
                         (setq orig-filter-called t))))
                    ((symbol-function 'process-sentinel)
                     (lambda (_process) nil))
                    ((symbol-function 'set-process-filter)
                     (lambda (_process filter)
                       (setq wrapped-filter filter)))
                    ((symbol-function 'process-buffer)
                     (lambda (_process) buffer))
                    ((symbol-function 'ai-code-backends-infra--strip-alternate-screen-sequences)
                     (lambda (output)
                       (setq strip-called t)
                       output))
                    ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                     (lambda (&rest _args)
                       (setq note-called t)))
                    ((symbol-function 'ai-code-session-link--linkify-recent-output)
                     (lambda (&rest _args)
                       (setq linkify-called t))))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil))
          (should wrapped-filter)
          (kill-buffer buffer)
          (should-not
           (condition-case nil
               (progn (funcall wrapped-filter 'eat-proc "src/foo.el:12\n")
                      nil)
             (error t)))
          (should-not orig-filter-called)
          (should-not strip-called)
          (should-not note-called)
          (should-not linkify-called))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-eat-filter-reads-program-status ()
  "Eat filter wrapper reads OSC 7501 before eat renders the output."
  (let* ((buffer-name "*test-ai-code-eat-program-status*")
         (buffer (get-buffer-create buffer-name))
         (ai-code-backends-infra-terminal-backend 'eat)
         (wrapped-filter nil)
         (events nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   #'ignore)
                  ((symbol-function 'eat-mode) #'ignore)
                  ((symbol-function 'eat-exec) #'ignore)
                  ((symbol-function 'get-buffer-process)
                   (lambda (_buffer) 'eat-proc))
                  ((symbol-function 'process-filter)
                   (lambda (_process)
                     (lambda (_process output) (push (list 'render output) events))))
                  ((symbol-function 'set-process-filter)
                   (lambda (_process filter) (setq wrapped-filter filter)))
                  ((symbol-function 'ai-code-backends-infra--note-program-status-output)
                   (lambda (process output)
                     (should (eq (current-buffer) buffer))
                     (push (list 'status process output) events)))
                  ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                   #'ignore)
                  ((symbol-function 'ai-code-session-link--linkify-recent-output)
                   #'ignore))
          (ai-code-backends-infra--create-terminal-session
           buffer-name default-directory "echo hi" nil)
          (funcall wrapped-filter 'eat-proc "\e]7501;?\a\e[c")
          (should (equal (nreverse events)
                         '((status eat-proc "\e]7501;?\a\e[c")
                           (render "\e]7501;?\a\e[c")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-eat-create-session-resets-program-status-state ()
  "Reusing an Eat buffer clears stale OSC 7501 and busy state from earlier runs."
  (let* ((buffer-name "*claude[test-eat-reuse-reset]*")
         (buffer (get-buffer-create buffer-name))
         (wrapped-filter nil)
         (notifications nil)
         (attention-calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'eat-mode) #'ignore)
                  ((symbol-function 'eat-exec) #'ignore)
                  ((symbol-function 'get-buffer-process)
                   (lambda (_buffer) 'eat-proc))
                  ((symbol-function 'process-live-p) (lambda (_process) t))
                  ((symbol-function 'process-filter)
                   (lambda (_process) #'ignore))
                  ((symbol-function 'set-process-filter)
                   (lambda (_process filter) (setq wrapped-filter filter)))
                  ((symbol-function 'ai-code-backends-infra--buffer-user-visible-p)
                   (lambda (_buffer) nil))
                  ((symbol-function 'ai-code-notifications-response-ready)
                   (lambda (&optional backend) (push backend notifications)))
                  ((symbol-function 'ai-code-session-attention-note-program-state)
                   (lambda (_buffer state) (push state attention-calls)))
                  ((symbol-function 'ai-code-session-link--linkify-recent-output)
                   #'ignore))
          (with-current-buffer buffer
            (setq-local major-mode 'eat-mode))
          (ai-code-backends-infra-eat-create-session
           buffer-name default-directory '("claude") nil)
          (funcall wrapped-filter 'eat-proc "\e]7501;state=working\a")
          (funcall wrapped-filter 'eat-proc "\e]7501;state=blocked:id=tool/1\a")
          (funcall wrapped-filter 'eat-proc "\e]7501;state=wor")
          (with-current-buffer buffer
            ;; Simulate a crash while busy with stale blocked child + pending tail.
            (setq ai-code-backends-infra--busy-signal 'busy))
          (setq notifications nil
                attention-calls nil)
          ;; Reuse the same Eat buffer for a new process.
          (ai-code-backends-infra-eat-create-session
           buffer-name default-directory '("claude") nil)
          (with-current-buffer buffer
            (should-not ai-code-backends-infra--busy-signal)
            (should-not ai-code-backends-infra--program-status-records)
            (should (equal ai-code-backends-infra--program-status-pending "")))
          ;; Startup idle does not notify spuriously; working -> done works cleanly.
          (funcall wrapped-filter 'eat-proc "\e]7501;state=idle\a")
          (should-not notifications)
          (funcall wrapped-filter 'eat-proc "\e]7501;state=working\a")
          (funcall wrapped-filter 'eat-proc "\e]7501;state=done\a")
          (should (equal (nreverse attention-calls) '(idle working done)))
          (should (equal notifications '("claude"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--create-terminal-session-eat-intercepts-editor-output ()
  "Eat should remove terminal editor requests before rendering output."
  (with-temp-buffer
    (rename-buffer
     (generate-new-buffer-name "*test-ai-code-eat-editor-request*"))
    (let ((buffer-name (buffer-name))
          (buffer (current-buffer))
          (ai-code-backends-infra-terminal-backend 'eat)
          wrapped-filter
          intercepted
          rendered)
      (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                 (lambda () nil))
                ((symbol-function 'eat-mode) (lambda () nil))
                ((symbol-function 'eat-exec) (lambda (&rest _args) nil))
                ((symbol-function 'get-buffer-process)
                 (lambda (_buffer) 'eat-proc))
                ((symbol-function 'process-filter)
                 (lambda (_process)
                   (lambda (_process output)
                     (setq rendered output))))
                ((symbol-function 'set-process-filter)
                 (lambda (_process filter)
                   (setq wrapped-filter filter)))
                ((symbol-function 'process-buffer)
                 (lambda (_process) buffer))
                ((symbol-function 'ai-code-editor-viewport-filter-output)
                 (lambda (process output)
                   (setq intercepted (list process output))
                   "visible"))
                ((symbol-function 'ai-code-backends-infra--strip-alternate-screen-sequences)
                 #'identity)
                ((symbol-function 'ai-code-backends-infra--output-meaningful-p)
                 (lambda (_output) nil))
                ((symbol-function 'ai-code-session-link--linkify-recent-output)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--create-terminal-session
         buffer-name default-directory "echo hi" nil)
        (funcall wrapped-filter 'eat-proc "frame")
        (should (equal intercepted '(eat-proc "frame")))
        (should (equal rendered "visible"))))))

(ert-deftest test-ai-code-backends-infra-terminal-send-string-delegates-to-vterm-module ()
  "Terminal send should delegate vterm specifics to the vterm module."
  (let ((buffer (generate-new-buffer " *ai-code-terminal-send-delegate*"))
        delegated-string)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra-vterm-send-string)
                   (lambda (string)
                     (setq delegated-string string)))
                  ((symbol-function 'vterm-send-string)
                   (lambda (&rest _args) nil)))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (ai-code-backends-infra--terminal-send-string "hello"))
          (should (equal delegated-string "hello")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--vterm-send-string-requires-bracketed-paste ()
  "Vterm paste should fail closed when bracketed paste mode is inactive."
  (let (sent)
    (with-temp-buffer
      (setq-local vterm--term 'terminal)
      (cl-letf (((symbol-function 'vterm--update)
                 (lambda (_terminal _event)
                   (funcall (symbol-function 'vterm--flush-output) "")))
                ((symbol-function 'vterm--flush-output) #'ignore)
                ((symbol-function 'vterm-send-string)
                 (lambda (&rest arguments)
                   (setq sent arguments))))
        (should-error
         (ai-code-backends-infra-vterm-send-string "one\ntwo" t)
         :type 'user-error)
        (should-not sent)))))

(ert-deftest test-ai-code-backends-infra--vterm-send-string-detects-bracketed-paste ()
  "Vterm paste should probe for and use the bracketed paste sequence."
  (let (events sent)
    (with-temp-buffer
      (setq-local vterm--term 'terminal)
      (cl-letf (((symbol-function 'vterm--update)
                 (lambda (_terminal event)
                   (push event events)
                   (funcall (symbol-function 'vterm--flush-output)
                            "\e[200~")))
                ((symbol-function 'vterm--flush-output) #'ignore)
                ((symbol-function 'vterm-send-string)
                 (lambda (&rest arguments)
                   (setq sent arguments))))
        (ai-code-backends-infra-vterm-send-string "one\ntwo" t)
        (should (equal events '("<start_paste>")))
        (should (equal sent '("one\ntwo" t)))))))

(ert-deftest test-ai-code-backends-infra--vterm-send-string-probe-error-fails-closed ()
  "Vterm paste should fail closed when its mode probe signals an error."
  (with-temp-buffer
    (setq-local vterm--term 'terminal)
    (cl-letf (((symbol-function 'vterm--update)
               (lambda (&rest _arguments) (error "Probe failed")))
              ((symbol-function 'vterm--flush-output) #'ignore)
              ((symbol-function 'vterm-send-string)
               (lambda (&rest _arguments)
                 (ert-fail "Unsafe multiline input must not be sent"))))
      (should-error
       (ai-code-backends-infra-vterm-send-string "one\ntwo" t)
       :type 'user-error))))

(ert-deftest test-ai-code-backends-infra--vterm-send-string-missing-probe-fails-closed ()
  "Vterm paste should fail closed when its mode probe is unavailable."
  (let ((original
         (and (fboundp 'vterm--update)
              (symbol-function 'vterm--update))))
    (unwind-protect
        (progn
          (when original
            (fmakunbound 'vterm--update))
          (with-temp-buffer
            (setq-local vterm--term 'terminal)
            (cl-letf (((symbol-function 'vterm-send-string)
                       (lambda (&rest _arguments)
                         (ert-fail
                          "Unsafe multiline input must not be sent"))))
              (should-error
               (ai-code-backends-infra-vterm-send-string "one\ntwo" t)
               :type 'user-error))))
      (when original
        (fset 'vterm--update original)))))

(ert-deftest test-ai-code-backends-infra--vterm-send-string-skips-probe-for-plain-input ()
  "Vterm ordinary input should not require bracketed paste mode."
  (let (sent)
    (cl-letf (((symbol-function 'vterm--update)
               (lambda (&rest _arguments)
                 (ert-fail "Ordinary input must not probe paste mode")))
              ((symbol-function 'vterm-send-string)
               (lambda (&rest arguments)
                 (setq sent arguments))))
      (ai-code-backends-infra-vterm-send-string "one" nil)
      (should (equal sent '("one"))))))

(ert-deftest test-ai-code-backends-infra-terminal-send-string-prefers-session-backend ()
  "Send should use session-local backend even after global backend changes."
  (let ((ai-code-backends-infra-terminal-backend 'eat)
        (calls nil)
        (buffer (generate-new-buffer " *ai-code-terminal-dispatch*")))
    (unwind-protect
        (cl-letf (((symbol-function 'vterm-send-string)
                   (lambda (_str) (push 'vterm calls)))
                  ((symbol-function 'eat-term-send-string)
                   (lambda (&rest _args) (push 'eat calls))))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (ai-code-backends-infra--terminal-send-string "hello"))
          (should (equal calls '(vterm))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-send-line-use-paste-backends ()
  "Verify that multiline lines are pasted only for configured backends."
  (let ((calls nil)
        (buffer (generate-new-buffer " *ai-code-terminal-paste-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra-vterm-send-string)
                   (lambda (string &optional paste)
                     (push (list string paste) calls)))
                  ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                   (lambda () nil))
                  ((symbol-function 'sit-for)
                   (lambda (&rest _args) nil)))
          ;; Case 1: Prefix is "antigravity" (configured) -> should paste
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
            (setq-local ai-code-backends-infra--session-prefix "antigravity")
            (ai-code-backends-infra--send-line-to-session " *ai-code-terminal-paste-test*" "no-session" "line1\nline2"))
          (should (equal (car calls) '("line1\nline2" t)))
          (setq calls nil)
          ;; Case 2: Prefix is "claude" (configured by default) -> should paste
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-prefix "claude"))
          (ai-code-backends-infra--send-line-to-session " *ai-code-terminal-paste-test*" "no-session" "line1\nline2")
          (should (equal (car calls) '("line1\nline2" t)))
          (setq calls nil)
          ;; Case 3: Prefix is "codex" (not configured) -> should not paste
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-prefix "codex"))
          (ai-code-backends-infra--send-line-to-session " *ai-code-terminal-paste-test*" "no-session" "line1\nline2")
          (should (equal (car calls) '("line1\nline2" nil))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-send-line-records-prompt ()
  "Every prompt sent to a session is remembered for the session dashboard."
  (let ((buffer (generate-new-buffer " *ai-code-prompt-record-test*"))
        recorded)
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-send-string) #'ignore)
                  ((symbol-function 'ai-code-backends-infra--terminal-send-return) #'ignore)
                  ((symbol-function 'sit-for) #'ignore)
                  ((symbol-function 'ai-code-session-note-prompt)
                   (lambda (target prompt) (setq recorded (list target prompt)))))
          (ai-code-backends-infra--send-line-to-session
           " *ai-code-prompt-record-test*" "no-session" "Goal:\nfix it")
          (should (equal recorded (list buffer "Goal:\nfix it"))))
      (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-send-line-refreshes-mcp-source-context ()
  "Every resolved CLI send should snapshot its source before terminal I/O."
  (let ((source-buffer (generate-new-buffer " *ai-code-mcp-source*"))
        (agent-buffer (generate-new-buffer " *ai-code-mcp-agent*"))
        refreshed
        sent)
    (unwind-protect
        (cl-letf (((symbol-function
                    'ai-code-backends-infra--resolve-session-buffer)
                   (lambda (&rest _args) agent-buffer))
                  ((symbol-function
                    'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-mcp-agent-refresh-source-context)
                   (lambda (agent source)
                     (setq refreshed (list agent source))))
                  ((symbol-function
                    'ai-code-backends-infra--terminal-send-string)
                   (lambda (line &optional _paste)
                     (setq sent line)))
                  ((symbol-function
                    'ai-code-backends-infra--terminal-send-return)
                   (lambda () nil))
                  ((symbol-function 'sit-for)
                   (lambda (&rest _args) nil)))
          (with-current-buffer source-buffer
            (ai-code-backends-infra--send-line-to-session
             nil "missing" "inspect" "codex" "/tmp/"))
          (should (equal (list agent-buffer source-buffer) refreshed))
          (should (equal "inspect" sent)))
      (when (buffer-live-p source-buffer)
        (kill-buffer source-buffer))
      (when (buffer-live-p agent-buffer)
        (kill-buffer agent-buffer)))))

(ert-deftest test-ai-code-backends-infra-terminal-send-string-ghostel-uses-public-api ()
  "Ghostel sessions should send input through `ghostel-send-string'."
  (let ((calls nil))
    (cl-letf (((symbol-function 'ghostel-send-string)
               (lambda (string)
                 (push string calls))))
      (with-temp-buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
        (ai-code-backends-infra--terminal-send-string "hello"))
      (should (equal calls '("hello"))))))

(ert-deftest test-ai-code-backends-infra--eat-send-string-rejects-unsafe-paste-fallback ()
  "Eat paste should error instead of sending multiline input as raw keys."
  (let ((original
         (and (fboundp 'eat-term-send-string-as-yank)
              (symbol-function 'eat-term-send-string-as-yank))))
    (unwind-protect
        (progn
          (when (fboundp 'eat-term-send-string-as-yank)
            (fmakunbound 'eat-term-send-string-as-yank))
          (with-temp-buffer
            (setq-local eat-terminal 'terminal)
            (cl-letf (((symbol-function 'eat-term-send-string)
                       (lambda (&rest _args)
                         (ert-fail "Raw multiline input must not be sent"))))
              (should-error
               (ai-code-backends-infra-eat-send-string "one\ntwo" t)
               :type 'user-error))))
      (when original
        (fset 'eat-term-send-string-as-yank original)))))

(ert-deftest test-ai-code-backends-infra--eat-send-string-requires-bracketed-paste ()
  "Eat paste should fail closed when bracketed paste mode is inactive."
  (let (yanked)
    (with-temp-buffer
      (setq-local eat-terminal 'terminal)
      (cl-letf (((symbol-function 'eat-term-send-string)
                 (lambda (&rest _arguments)
                   (ert-fail "Raw multiline input must not be sent")))
                ((symbol-function 'eat--t-term-bracketed-yank)
                 (lambda (_terminal) nil))
                ((symbol-function 'eat-term-send-string-as-yank)
                 (lambda (_terminal arguments)
                   (setq yanked arguments))))
        (should-error
         (ai-code-backends-infra-eat-send-string "one\ntwo" t)
         :type 'user-error)
        (should-not yanked)))))

(ert-deftest test-ai-code-backends-infra--eat-send-string-pastes-one-argument ()
  "Eat paste should pass text as one argument when bracketed paste is active."
  (let (yanked)
    (with-temp-buffer
      (setq-local eat-terminal 'terminal)
      (cl-letf (((symbol-function 'eat--t-term-bracketed-yank)
                 (lambda (_terminal) t))
                ((symbol-function 'eat-term-send-string-as-yank)
                 (lambda (_terminal arguments)
                   (setq yanked arguments))))
        (ai-code-backends-infra-eat-send-string "one\ntwo" t)
        (should (equal yanked '("one\ntwo")))))))

(ert-deftest test-ai-code-backends-infra-terminal-send-string-ghostel-supports-paste ()
  "Ghostel sessions should send paste input through `ghostel-paste-string' when paste is non-nil."
  (let ((send-calls nil)
        (paste-calls nil))
    (cl-letf (((symbol-function 'ghostel-send-string)
               (lambda (string)
                 (push string send-calls)))
              ((symbol-function 'ghostel-paste-string)
               (lambda (string)
                 (push string paste-calls)))
              ((symbol-function 'ghostel--mode-enabled)
               (lambda (terminal mode)
                 (and (eq terminal 'terminal) (= mode 2004)))))
      (with-temp-buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
        (setq-local ghostel--term 'terminal)
        ;; Send without paste
        (ai-code-backends-infra--terminal-send-string "hello" nil)
        ;; Send with paste
        (ai-code-backends-infra--terminal-send-string "world" t))
      (should (equal send-calls '("hello")))
      (should (equal paste-calls '("world"))))))

(ert-deftest test-ai-code-backends-infra--ghostel-send-string-requires-bracketed-paste ()
  "Ghostel paste should fail closed when bracketed paste mode is inactive."
  (let (pasted)
    (with-temp-buffer
      (setq-local ghostel--term 'terminal)
      (cl-letf (((symbol-function 'ghostel-send-string)
                 (lambda (&rest _arguments)
                   (ert-fail "Raw multiline input must not be sent")))
                ((symbol-function 'ghostel-paste-string)
                 (lambda (string)
                   (setq pasted string)))
                ((symbol-function 'ghostel--mode-enabled)
                 (lambda (_terminal _mode) nil)))
        (should-error
         (ai-code-backends-infra-ghostel-send-string "one\ntwo" t)
         :type 'user-error)
        (should-not pasted)))))

(ert-deftest test-ai-code-backends-infra--ghostel-send-string-rejects-unsafe-paste-fallback ()
  "Ghostel paste should error instead of sending multiline input as raw keys."
  (let ((original
         (and (fboundp 'ghostel-paste-string)
              (symbol-function 'ghostel-paste-string))))
    (unwind-protect
        (progn
          (when (fboundp 'ghostel-paste-string)
            (fmakunbound 'ghostel-paste-string))
          (cl-letf (((symbol-function 'ghostel-send-string)
                     (lambda (&rest _args)
                       (ert-fail "Raw multiline input must not be sent"))))
            (should-error
             (ai-code-backends-infra-ghostel-send-string "one\ntwo" t)
             :type 'user-error)))
      (when original
        (fset 'ghostel-paste-string original)))))

(ert-deftest test-ai-code-backends-infra-terminal-send-special-keys-ghostel-uses-public-api ()
  "Ghostel sessions should send special keys through `ghostel-send-key'."
  (let ((calls nil))
    (cl-letf (((symbol-function 'ghostel-send-key)
               (lambda (key-name &optional mods)
                 (push (list key-name mods) calls))))
      (with-temp-buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
        (ai-code-backends-infra--terminal-send-escape)
        (ai-code-backends-infra--terminal-send-return)
        (ai-code-backends-infra--terminal-send-backspace))
      (should (equal calls
                     '(("backspace" nil)
                       ("return" nil)
                       ("escape" nil)))))))

(ert-deftest test-ai-code-backends-infra-terminal-navigation-mode-delegates-to-ghostel-module ()
  "Navigation-mode detection should delegate ghostel specifics to the ghostel module."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
    (setq-local ghostel--copy-mode-active nil)
    (cl-letf (((symbol-function 'ai-code-backends-infra-ghostel-navigation-mode-p)
               (lambda () t)))
      (should (ai-code-backends-infra--terminal-navigation-mode-p)))))

(ert-deftest test-ai-code-backends-infra-terminal-resize-handler-skips-ghostel ()
  "Ghostel backend should not expose removed private resize handlers."
  (let ((ai-code-backends-infra-terminal-backend 'ghostel))
    (should-not (ai-code-backends-infra--terminal-resize-handler))))

(ert-deftest test-ai-code-backends-infra-terminal-resize-handler-delegates-to-eat-module ()
  "Resize handler lookup should delegate eat specifics to the eat module."
  (let ((ai-code-backends-infra-terminal-backend 'eat)
        (expected 'ai-code-backends-infra--test-eat-resize-handler))
    (fset expected (lambda (&rest _args) nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra-eat-resize-handler)
                   (lambda () expected)))
          (should (eq (ai-code-backends-infra--terminal-resize-handler)
                      expected)))
      (fmakunbound expected))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel ()
  "Ghostel backend should start sessions via `ghostel-exec'."
  (let* ((buffer-name "*test-ai-code-ghostel*")
         (buffer (get-buffer-create buffer-name))
         (process 'ghostel-proc)
         (ghostel-exec-call nil)
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'ghostel-exec)
                   (lambda (target-buffer program &optional args)
                     (setq ghostel-exec-call (list target-buffer program args))
                     (with-current-buffer target-buffer
                       (setq-local ghostel--process process))
                     process))
                  ((symbol-function 'get-buffer-process)
                   (lambda (target-buffer)
                     (with-current-buffer target-buffer
                       ghostel--process))))
          (ai-code-backends-infra--create-terminal-session
           buffer-name
           default-directory
           "echo \"hello world\" --flag"
           '("FOO=1"))
          (with-current-buffer buffer
            (should (eq ai-code-backends-infra--session-terminal-backend 'ghostel))
            (should (equal ai-code-backends-infra--session-directory
                           (file-name-as-directory
                            (file-truename (expand-file-name default-directory)))))
            (should (eq ghostel--process process)))
          (should (equal ghostel-exec-call
                         (list buffer "echo" '("hello world" "--flag")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-errors-without-exec ()
  "Ghostel startup should raise a clear error when `ghostel-exec' is unavailable."
  (let* ((buffer-name "*test-ai-code-ghostel-missing-exec*")
         (buffer (get-buffer-create buffer-name))
         (ai-code-backends-infra-terminal-backend 'ghostel)
         (orig-fboundp (symbol-function 'fboundp)))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'fboundp)
                   (lambda (symbol)
                     (and (not (eq symbol 'ghostel-exec))
                          (funcall orig-fboundp symbol)))))
          (should-error
           (ai-code-backends-infra--create-terminal-session
            buffer-name
            default-directory
            "echo hi"
            nil)
           :type 'user-error))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-disables-title-tracking-before-start ()
  "Ghostel startup should disable title tracking before spawning the process."
  (let* ((buffer-name "*test-ai-code-ghostel-title-tracking*")
         (buffer (get-buffer-create buffer-name))
         (process 'ghostel-proc)
         (title-tracking-before-start :unset)
         (saved-default
          (test-ai-code-backends-infra--capture-default-binding
           'ghostel-set-title-function))
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (progn
          (setq-default ghostel-set-title-function #'ignore)
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (target-buffer _program &optional _args)
                       (with-current-buffer target-buffer
                         (setq title-tracking-before-start ghostel-set-title-function)
                         (setq-local ghostel--process process))
                       process))
                    ((symbol-function 'get-buffer-process)
                     (lambda (target-buffer)
                       (with-current-buffer target-buffer
                         ghostel--process))))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil)
            (should (eq title-tracking-before-start nil))))
      (test-ai-code-backends-infra--restore-default-binding
       'ghostel-set-title-function
       saved-default)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-disables-title-tracking-after-exec ()
  "Ghostel startup should keep title tracking disabled after `ghostel-exec'."
  (let* ((buffer-name "*test-ai-code-ghostel-title-tracking-after-exec*")
         (buffer (get-buffer-create buffer-name))
         (process 'ghostel-proc)
         (saved-default
          (test-ai-code-backends-infra--capture-default-binding
           'ghostel-set-title-function))
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (progn
          (setq-default ghostel-set-title-function #'ignore)
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (target-buffer _program &optional _args)
                       (with-current-buffer target-buffer
                         ;; `ghostel-exec' enters `ghostel-mode', which resets
                         ;; buffer-local title-tracking state.
                         (kill-local-variable 'ghostel-set-title-function)
                         (setq-local ghostel--process process))
                       process))
                    ((symbol-function 'get-buffer-process)
                     (lambda (target-buffer)
                       (with-current-buffer target-buffer
                         ghostel--process))))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil)
            (with-current-buffer buffer
              (should-not ghostel-set-title-function))))
      (test-ai-code-backends-infra--restore-default-binding
       'ghostel-set-title-function
       saved-default)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-uses-working-directory ()
  "Ghostel startup should spawn the process from WORKING-DIR."
  (let* ((buffer-name "*test-ai-code-ghostel-working-dir*")
         (buffer (get-buffer-create buffer-name))
         (process 'ghostel-proc)
         (working-dir (make-temp-file "ai-code-ghostel-working-dir-" t))
         observed-default-directory
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                   (lambda () nil))
                  ((symbol-function 'ghostel-exec)
                   (lambda (target-buffer _program &optional _args)
                     (setq observed-default-directory default-directory)
                     (with-current-buffer target-buffer
                       (setq-local ghostel--process process))
                     process))
                  ((symbol-function 'get-buffer-process)
                   (lambda (target-buffer)
                     (with-current-buffer target-buffer
                       (bound-and-true-p ghostel--process)))))
          (let ((default-directory "/tmp/"))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             working-dir
             "echo hi"
             nil))
          (should (equal observed-default-directory
                         (file-name-as-directory
                          (expand-file-name working-dir)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (file-directory-p working-dir)
        (delete-directory working-dir t)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-preserves-native-sentinel ()
  "Ghostel startup should preserve Ghostel's process sentinel for chaining."
  (let* ((buffer-name "*test-ai-code-ghostel-native-sentinel*")
         (buffer (get-buffer-create buffer-name))
         (proc (make-process :name "ai-code-ghostel-native-sentinel"
                             :buffer buffer
                             :command '("sleep" "10")
                             :noquery t))
         (native-sentinel (lambda (&rest _args) nil))
         (saved-kill-default
          (test-ai-code-backends-infra--capture-default-binding
           'ghostel-kill-buffer-on-exit))
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (progn
          (setq-default ghostel-kill-buffer-on-exit t)
          (set-process-sentinel proc native-sentinel)
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (target-buffer _program &optional _args)
                       (with-current-buffer target-buffer
                         (setq-local ghostel--process proc))
                       proc)))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil)
            (should (eq (process-get proc 'ai-code-backends-infra--ghostel-sentinel)
                        native-sentinel))
            (with-current-buffer buffer
              (should-not ghostel-kill-buffer-on-exit))))
      (test-ai-code-backends-infra--restore-default-binding
       'ghostel-kill-buffer-on-exit
       saved-kill-default)
      (when (process-live-p proc)
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-configure-ghostel-buffer-installs-cursor-sync-hook ()
  "Ghostel session configuration should only add AI Code local behavior."
  (let ((hook-calls nil))
    (cl-letf (((symbol-function 'add-hook)
               (lambda (hook function &optional append local)
                 (push (list hook function append local) hook-calls))))
      (with-temp-buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
        (ai-code-backends-infra--configure-ghostel-buffer)))
    (should (member '(post-command-hook
                      ai-code-backends-infra--sync-terminal-cursor
                      nil t)
                    hook-calls))
    (should-not (member '(window-configuration-change-hook
                          ai-code-backends-infra--initialize-ghostel-when-displayed
                          nil t)
                        hook-calls))))

(ert-deftest test-ai-code-backends-infra-configure-ghostel-buffer-disables-title-tracking ()
  "Ghostel AI session buffers should keep their original buffer names."
  (let ((saved-default
         (test-ai-code-backends-infra--capture-default-binding
          'ghostel-set-title-function)))
    (unwind-protect
        (progn
          (setq-default ghostel-set-title-function #'ignore)
          (cl-letf (((symbol-function 'ghostel-mode)
                     (lambda () nil))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'add-hook)
                     (lambda (&rest _args) nil)))
            (with-temp-buffer
              (ai-code-backends-infra--configure-ghostel-buffer)
              (should-not ghostel-set-title-function)
              (should (eq (default-value 'ghostel-set-title-function) #'ignore)))))
      (test-ai-code-backends-infra--restore-default-binding
       'ghostel-set-title-function
       saved-default))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-wraps-output-filter ()
  "Ghostel session creation should track output and schedule linkification."
  (let* ((buffer-name "*test-ai-code-ghostel-output*")
         (buffer (get-buffer-create buffer-name))
         (proc (make-process :name "ai-code-ghostel-output"
                             :buffer buffer
                             :command '("sleep" "10")
                             :noquery t))
         (orig-outputs nil)
         (meaningful-outputs nil)
         (scheduled-outputs nil)
         (ai-code-backends-infra-terminal-backend 'ghostel)
         (note-advice (lambda (&rest _args)
                        (push 'noted meaningful-outputs)))
         (schedule-advice (lambda (_orig-fun target-buffer output &optional delay)
                            (push (list target-buffer output delay)
                                  scheduled-outputs))))
    (unwind-protect
        (progn
          (set-process-filter
           proc
           (lambda (_process output)
             (push output orig-outputs)))
          (advice-add 'ai-code-backends-infra--note-meaningful-output
                      :before note-advice)
          (advice-add 'ai-code-session-link--schedule-linkify-recent-output
                      :around schedule-advice)
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (target-buffer _program &optional _args)
                       (with-current-buffer target-buffer
                         (setq-local ghostel--process proc))
                       proc)))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil))
          (funcall (process-filter proc) proc "src/foo.el:12\n")
          (should (equal orig-outputs '("src/foo.el:12\n")))
          (should (equal meaningful-outputs '(noted)))
          (should (equal scheduled-outputs
                         (list (list buffer "src/foo.el:12\n" 0.05)))))
      (advice-remove 'ai-code-backends-infra--note-meaningful-output note-advice)
      (advice-remove 'ai-code-session-link--schedule-linkify-recent-output
                     schedule-advice)
      (when (process-live-p proc)
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-ghostel-filter-ignores-dead-buffer ()
  "Ghostel filter wrapper should skip bookkeeping when session buffer is dead."
  (let* ((buffer-name "*test-ai-code-ghostel-dead-buffer*")
         (buffer (get-buffer-create buffer-name))
         (orig-filter-called nil)
         (note-called nil)
         (schedule-called nil)
         (wrapped-filter nil)
         (ai-code-backends-infra-terminal-backend 'ghostel))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     (lambda () nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (target-buffer _program &optional _args)
                       (with-current-buffer target-buffer
                         (setq-local ghostel--process 'ghostel-proc))
                       'ghostel-proc))
                    ((symbol-function 'get-buffer-process)
                     (lambda (target-buffer)
                       (with-current-buffer target-buffer
                         ghostel--process)))
                    ((symbol-function 'process-filter)
                     (lambda (_process)
                       (lambda (_process _output)
                         (setq orig-filter-called t))))
                    ((symbol-function 'set-process-filter)
                     (lambda (_process filter)
                       (setq wrapped-filter filter)))
                    ((symbol-function 'processp)
                     (lambda (proc)
                       (eq proc 'ghostel-proc)))
                    ((symbol-function 'process-get)
                     (lambda (_process _property) nil))
                    ((symbol-function 'process-put)
                     (lambda (_process _property _value) nil))
                    ((symbol-function 'process-buffer)
                     (lambda (_process) buffer))
                    ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                     (lambda (&rest _args)
                       (setq note-called t)))
                    ((symbol-function 'ai-code-session-link--schedule-linkify-recent-output)
                     (lambda (&rest _args)
                       (setq schedule-called t))))
            (ai-code-backends-infra--create-terminal-session
             buffer-name
             default-directory
             "echo hi"
             nil))
          (should wrapped-filter)
          (kill-buffer buffer)
          (should-not
           (condition-case nil
               (progn (funcall wrapped-filter 'ghostel-proc "src/foo.el:12\n")
                      nil)
             (error t)))
          (should-not orig-filter-called)
          (should-not note-called)
          (should-not schedule-called))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-source-comment-uses-repo-stable-rationale ()
  "Source comments should avoid local paths and chat transcripts."
  (let ((comment-found nil))
    (dolist (file '("ai-code-backends-infra.el"
                    "ai-code-backends-infra-ghostel.el"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (when (search-forward "Prefer `ghostel-exec' for Ghostel backend startup" nil t)
          (setq comment-found t))
        (goto-char (point-min))
        (should-not (search-forward "/home/tninja/" nil t))
        (goto-char (point-min))
        (should-not (search-forward "Background:" nil t))
        (goto-char (point-min))
        (should-not (search-forward "@tninja" nil t))))
    (should comment-found)))

(ert-deftest test-ai-code-backends-infra-normalize-file-path-stable-across-existence ()
  "Normalization should stay stable when file existence changes."
  (let* ((root (make-temp-file "ai-code-normalize-file-path-" t))
         (target-dir (expand-file-name "target" root))
         (target-file (expand-file-name "main.el" target-dir))
         (link-dir (expand-file-name "link" root))
         (link-file (expand-file-name "main.el" link-dir))
         before
         after)
    (unwind-protect
        (progn
          (make-directory target-dir t)
          (make-directory link-dir t)
          (condition-case err
              (make-symbolic-link target-file link-file t)
            (file-error
             (ert-skip (format "Symlink unavailable for this environment: %S" err))))
          (setq before (ai-code-backends-infra--normalize-file-path link-file))
          (with-temp-file target-file
            (insert "(message \"x\")\n"))
          (setq after (ai-code-backends-infra--normalize-file-path link-file))
          (should (equal before after)))
      (ignore-errors
        (delete-directory root t)))))

(ert-deftest test-ai-code-backends-infra-session-key-canonicalizes-directory-aliases ()
  "Use one process-table key for real and symlinked workspace paths."
  (let* ((root (make-temp-file "ai-code-session-key-root-" t))
         (alias-parent (make-temp-file "ai-code-session-key-alias-" t))
         (alias-root (expand-file-name "repo" alias-parent)))
    (unwind-protect
        (progn
          (make-symbolic-link root alias-root)
          (dolist (instance '(nil "" "default" "feature/test"))
            (let ((expected
                   (ai-code-backends-infra--session-key root instance)))
              (dolist (candidate
                       (list root
                             (file-name-as-directory root)
                             (expand-file-name "./" root)
                             alias-root
                             (file-name-as-directory alias-root)
                             (expand-file-name "./" alias-root)))
                (should
                 (equal expected
                        (ai-code-backends-infra--session-key
                         candidate
                         instance)))))))
      (ignore-errors (delete-directory alias-parent t))
      (ignore-errors (delete-directory root t)))))

(ert-deftest test-ai-code-backends-infra-toggle-or-create-session-default-process-table ()
  "Fallback to global process table when PROCESS-TABLE is nil."
  (let* ((ai-code-backends-infra--processes (make-hash-table :test 'equal))
         (working-dir "/tmp/ai-code-default-table/")
         (buffer-name "*ai-code-default-table*")
         (buffer (get-buffer-create buffer-name))
         (captured-table nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                   (lambda (table) (setq captured-table table)))
                  ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (&rest _args) (cons buffer 'mock-process)))
                  ((symbol-function 'sleep-for)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'process-live-p)
                   (lambda (&rest _args) t))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--toggle-or-create-session
           working-dir
           buffer-name
           nil
           "echo hi")
          (should (eq captured-table ai-code-backends-infra--processes))
          (should (eq (gethash (cons (test-ai-code-backends-infra--session-dir
                                     working-dir)
                                    "default")
                               ai-code-backends-infra--processes)
                      'mock-process)))
       (when (buffer-live-p buffer)
         (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--toggle-or-create-session-reuse-cleans-unused-launch ()
  "Reusing a session should clean resources prepared for the unused launch."
  (let* ((working-dir "/tmp/ai-code-reuse-cleanup/")
         (buffer-name "*ai-code-reuse-cleanup*")
         (buffer (get-buffer-create buffer-name))
         (process-table (make-hash-table :test 'equal))
         (process 'existing-process)
         (cleanup-count 0))
    (unwind-protect
        (progn
          (puthash (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "default")
                   process process-table)
          (cl-letf (((symbol-function 'process-live-p)
                     (lambda (candidate) (eq candidate process)))
                    ((symbol-function 'ai-code-backends-infra--reuse-existing-session)
                     (lambda (&rest _args) nil)))
            (ai-code-backends-infra--toggle-or-create-session
             working-dir
             buffer-name
             process-table
             "unused command"
             nil
             (lambda () (cl-incf cleanup-count))))
          (should (= cleanup-count 1)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-toggle-or-create-session-rebinds-source-file ()
  "Starting a new session from a file buffer should reattach that file."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-start-rebind/")
         (source (generate-new-buffer " *ai-code-source-start-rebind*"))
         (old-session (get-buffer-create "*codex[ai-code-start-rebind:a]*"))
         (new-session (get-buffer-create "*codex[ai-code-start-rebind:b]*"))
         (process-table (make-hash-table :test 'equal))
         (process 'mock-process))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-start-rebind/main.el")
            (setq default-directory working-dir))
          (with-current-buffer old-session
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (ai-code-backends-infra--remember-file-session-buffer prefix source old-session)

          (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                     (lambda (_table) nil))
                    ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                     (lambda (&rest _args)
                       (cons new-session process)))
                    ((symbol-function 'sleep-for)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'process-live-p)
                     (lambda (&rest _args) t))
                    ((symbol-function 'set-process-sentinel)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (&rest _args) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--toggle-or-create-session
               working-dir
               nil
               process-table
               "echo hi"
               nil
               nil
               "b"
               prefix)))

          (should (eq (gethash
                       (ai-code-backends-infra--file-session-map-key prefix source)
                       ai-code-backends-infra--file-session-map)
                      new-session)))
      (dolist (buf (list source old-session new-session))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra--current-buffer-session-finds-attachment ()
  "Current-buffer lookup should return its attached live session."
  (let* ((source (generate-new-buffer " *ai-code-current-source*"))
         (session (generate-new-buffer " *ai-code-current-target*")))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--file-session-map)
          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-current-source/main.el"))
          (with-current-buffer session
            (setq-local ai-code-backends-infra--session-terminal-backend 'vterm))
          (ai-code-backends-infra--remember-file-session-buffer
           "codex" source session)
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buffer)
                       (and (eq buffer session) 'session-process)))
                    ((symbol-function 'process-live-p)
                     (lambda (process) (eq process 'session-process))))
            (should (eq (ai-code-backends-infra-current-buffer-session source)
                        session))))
      (clrhash ai-code-backends-infra--file-session-map)
      (kill-buffer source)
      (kill-buffer session))))

(ert-deftest test-ai-code-backends-infra--current-buffer-session-finds-project-session ()
  "Current-buffer lookup should use one unambiguous session in its project."
  (let* ((root (make-temp-file "ai-code-current-project-" t))
         (source (generate-new-buffer " *ai-code-project-source*"))
         (session (generate-new-buffer " *ai-code-project-session*")))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory root
                  buffer-file-name (expand-file-name "other.el" root)))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda () root))
                    ((symbol-function
                      'ai-code-backends-infra-session-buffers)
                     (lambda () (list session)))
                    ((symbol-function
                      'ai-code-backends-infra-session-directory)
                     (lambda (buffer)
                       (and (eq buffer session)
                            (file-name-as-directory
                             (file-truename root))))))
            (should
             (eq (ai-code-backends-infra-current-buffer-session source)
                 session))))
      (kill-buffer source)
      (kill-buffer session)
      (delete-directory root t))))

(ert-deftest test-ai-code-backends-infra--current-buffer-session-avoids-ambiguity ()
  "Current-buffer lookup should not choose arbitrarily among attachments."
  (let* ((source (generate-new-buffer " *ai-code-ambiguous-source*"))
         (session-a (generate-new-buffer " *ai-code-ambiguous-a*"))
         (session-b (generate-new-buffer " *ai-code-ambiguous-b*"))
         (ai-code-backends-infra--last-accessed-buffer nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--file-session-map)
          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-ambiguous/main.el"))
          (dolist (session (list session-a session-b))
            (with-current-buffer session
              (setq-local ai-code-backends-infra--session-terminal-backend
                          'vterm)))
          (ai-code-backends-infra--remember-file-session-buffer
           "codex" source session-a)
          (ai-code-backends-infra--remember-file-session-buffer
           "gemini" source session-b)
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buffer)
                       (cond
                        ((eq buffer session-a) 'process-a)
                        ((eq buffer session-b) 'process-b))))
                    ((symbol-function 'process-live-p)
                     (lambda (process) (memq process '(process-a process-b)))))
            (should-not
             (ai-code-backends-infra-current-buffer-session source))
            (setq ai-code-backends-infra--last-accessed-buffer session-b)
            (should (eq (ai-code-backends-infra-current-buffer-session source)
                        session-b))))
      (clrhash ai-code-backends-infra--file-session-map)
      (dolist (buffer (list source session-a session-b))
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--session-buffers-finds-global-sessions ()
  "Global lookup should find live managed sessions after they are renamed."
  (with-temp-buffer
    (let ((ordinary (current-buffer)))
      (with-temp-buffer
        (rename-buffer (format "*renamed-ai-session-%s*" (gensym "global-")))
        (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
        (let ((session (current-buffer)))
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda (&optional _frame) (list ordinary session)))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buffer)
                       (and (eq buffer session) 'session-process)))
                    ((symbol-function 'process-live-p)
                     (lambda (process) (eq process 'session-process))))
            (should (equal (ai-code-backends-infra-session-buffers)
                           (list session)))))))))

(ert-deftest test-ai-code-backends-infra--session-buffers-excludes-stopped-sessions ()
  "Global lookup should exclude terminal buffers whose process has stopped."
  (with-temp-buffer
    (rename-buffer (format "*codex[%s]*" (gensym "stopped-")))
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (let ((session (current-buffer)))
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda (&optional _frame) (list session)))
                ((symbol-function 'get-buffer-process)
                 (lambda (_buffer) 'stopped-process))
                ((symbol-function 'process-live-p)
                 (lambda (_process) nil)))
        (should-not (ai-code-backends-infra-session-buffers))))))

(ert-deftest test-ai-code-backends-infra-reuse-session-window-refreshes-hidden-buffer ()
  "Reusing a hidden session should refresh its state and display it."
  (let* ((working-dir "/tmp/ai-code-reuse-hidden/")
         (prefix "codex")
         (buffer (get-buffer-create "*codex[reuse-hidden]*"))
         (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--set-session-directory)
                   (lambda (target-buffer directory)
                     (push (list :set-directory target-buffer directory) calls)))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (target-buffer escape-fn multiline-input-sequence)
                     (push (list :configure target-buffer escape-fn multiline-input-sequence) calls)))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (target-prefix directory target-buffer)
                     (push (list :remember target-prefix directory target-buffer) calls)))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (target-buffer)
                     (push (list :display target-buffer) calls)
                     nil)))
          (ai-code-backends-infra--reuse-session-window
           buffer
           working-dir
           prefix
           "\\\r\n")
          (should (equal (nreverse calls)
                         (list (list :set-directory buffer working-dir)
                               (list :configure buffer nil "\\\r\n")
                               (list :remember prefix working-dir buffer)
                               (list :display buffer)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-reuse-session-window-syncs-session-registry ()
  "Reusing a hidden session should refresh the shared session registry."
  (let* ((working-dir "/tmp/ai-code-reuse-hidden/")
         (prefix "codex")
         (task-file "/tmp/ai-code-reuse-hidden/.ai.code.files/task.org")
         (buffer (get-buffer-create "*codex[reuse-hidden-sync]*"))
         (sync-call nil))
    (unwind-protect
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--set-session-directory)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--sync-session-registry)
                   (lambda (target-buffer directory target-prefix &optional target-task-file)
                     (setq sync-call
                           (list target-buffer directory target-prefix target-task-file))))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--reuse-session-window
           buffer
           working-dir
           prefix
           "\\\r\n"
           task-file)
          (should (equal sync-call
                         (list buffer working-dir prefix task-file))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-reopening-session-preserves-task ()
  "Opening an existing session from a different task is not a reassignment."
  (let* ((root temporary-file-directory)
         (old (expand-file-name ".ai.code.files/old.org" root))
         (new (expand-file-name ".ai.code.files/new.org" root))
         (buffer (generate-new-buffer " *reopen-session-task*"))
         (ai-code-session--sessions (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (ai-code-backends-infra--sync-session-registry buffer root "codex" old)
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil))
                    ((symbol-function 'ai-code-backends-infra--set-session-directory) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--configure-session-buffer) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--remember-session-buffer) #'ignore)
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window) #'ignore))
            (ai-code-backends-infra--reuse-session-window buffer root "codex" nil new)
            (should (equal (ai-code-session-task-file (ai-code-session-get buffer)) old))
            (with-current-buffer buffer
              (should (equal ai-code-backends-infra--session-task-file old)))))
      (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-prefers-explicit-instance ()
  "Explicit INSTANCE-NAME should bypass prompting and produce stable target info."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         (context nil)
         (prompt-called nil))
    (cl-letf (((symbol-function 'ai-code-backends-infra--prompt-for-instance-name)
               (lambda (&rest _args)
                 (setq prompt-called t)
                 "prompted-instance")))
      (setq context
            (ai-code-backends-infra--resolve-session-target
             working-dir
             nil
             prefix
             "review"
             nil))
      (should (equal (plist-get context :instance-name) "review"))
      (should (equal (plist-get context :buffer-name)
                     "*codex[ai-code-session-target:review]*"))
      (should (equal (plist-get context :session-key)
                     (cons (test-ai-code-backends-infra--session-dir working-dir)
                           "review")))
      (should-not prompt-called))))

(defmacro test-ai-code-backends-infra--with-session-buffers (sessions &rest body)
  "Run BODY with a live buffer for each (NAME . DIRECTORY) in SESSIONS."
  (declare (indent 1))
  `(let ((session-buffers
          (mapcar (lambda (session)
                    (let ((buffer (get-buffer-create (car session))))
                      (ai-code-backends-infra--set-session-directory
                       buffer (cdr session))
                      buffer))
                  ,sessions)))
     (unwind-protect
         (progn ,@body)
       (mapc #'kill-buffer (seq-filter #'buffer-live-p session-buffers)))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-avoids-name-of-another-directory ()
  "A name held by another directory should gain the parent directory."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (let* ((working-dir "/tmp/ai-code-collision/silex/ai/")
           (context (ai-code-backends-infra--resolve-session-target
                     working-dir nil "codex" "next" nil))
           (buffer-name (plist-get context :buffer-name)))
      (should (equal buffer-name "*codex[silex/ai:next]*"))
      (should (equal (ai-code-backends-infra--parse-session-buffer-name
                      buffer-name "codex")
                     '("silex/ai" . "next")))
      (should (equal (plist-get context :session-key)
                     (cons (test-ai-code-backends-infra--session-dir working-dir)
                           "next"))))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-widens-until-name-is-free ()
  "Parent directories should be added until the name is free."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/two/x/ai/")
        ("*codex[x/ai:next]*" . "/tmp/ai-code-collision/three/x/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/tmp/ai-code-collision/one/x/ai/"
                               nil "codex" "next" nil)
                              :buffer-name)
                   "*codex[one/x/ai:next]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-numbers-identical-paths ()
  "A path whose every parent label is taken should fall back to a number."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/host2/srv/ai/")
        ("*codex[srv/ai:next]*" . "/tmp/ai-code-collision/host2/srv/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/srv/ai/" nil "codex" "next" nil)
                              :buffer-name)
                   "*codex[srv/ai-2:next]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-reuses-project-label ()
  "A new instance should reuse the label the project already has."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[silex/ai:next]*" . "/tmp/ai-code-collision/silex/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/tmp/ai-code-collision/silex/ai/" nil "codex" "foo" nil)
                              :buffer-name)
                   "*codex[silex/ai:foo]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-skips-label-held-elsewhere ()
  "A project label held by another directory should not be reused."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/silex/ai/")
        ("*codex[ai:foo]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/tmp/ai-code-collision/silex/ai/" nil "codex" "foo" nil)
                              :buffer-name)
                   "*codex[silex/ai:foo]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-sanitizes-added-parents ()
  "Parent directories should not add name delimiters."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (let ((buffer-name
           (plist-get (ai-code-backends-infra--resolve-session-target
                       "/tmp/ai-code-collision/si:lex]/ai/"
                       nil "codex" "next" nil)
                      :buffer-name)))
      (should (equal buffer-name "*codex[si-lex-/ai:next]*"))
      (should (equal (ai-code-backends-infra--parse-session-buffer-name
                      buffer-name "codex")
                     '("si-lex-/ai" . "next"))))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-keeps-plain-own-name ()
  "A directory should keep the plain name of its own session."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/silex/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/tmp/ai-code-collision/silex/ai/"
                               nil "codex" "next" nil)
                              :buffer-name)
                   "*codex[ai:next]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-keeps-widened-own-name ()
  "A session should keep its widened name after the collision ends."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[silex/ai:next]*" . "/tmp/ai-code-collision/silex/ai/"))
    (should (equal (plist-get (ai-code-backends-infra--resolve-session-target
                               "/tmp/ai-code-collision/silex/ai/"
                               nil "codex" "next" nil)
                              :buffer-name)
                   "*codex[silex/ai:next]*"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-branch-default-avoids-collision ()
  "The branch default should not prompt or reuse another directory's buffer."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "next"))
              ((symbol-function 'read-string)
               (lambda (&rest _args) (error "Unexpected prompt"))))
      (let ((context (ai-code-backends-infra--resolve-session-target
                      "/tmp/ai-code-collision/silex/ai/"
                      nil "codex" nil nil)))
        (should (equal (plist-get context :instance-name) "next"))
        (should (equal (plist-get context :buffer-name)
                       "*codex[silex/ai:next]*"))))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-refuses-running-foreign-buffer ()
  "Starting in another directory's running buffer should leave it untouched."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (let* ((buffer (car session-buffers))
           (process (make-pipe-process :name "ai-code-collision"
                                       :buffer buffer
                                       :noquery t))
           (backend-called nil)
           (ai-code-backends-infra-terminal-backend 'ghostel))
      (with-current-buffer buffer
        (setq default-directory "/tmp/ai-code-collision/stvs/ai/"))
      (unwind-protect
          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                     #'ignore)
                    ((symbol-function 'ai-code-backends-infra-ghostel-create-session)
                     (lambda (&rest _args) (setq backend-called t))))
            (should-error
             (ai-code-backends-infra--create-terminal-session
              "*codex[ai:next]*" "/tmp/ai-code-collision/silex/ai/" "codex" nil)
             :type 'user-error)
            (should-not backend-called)
            (should (equal (ai-code-backends-infra-session-directory buffer)
                           (test-ai-code-backends-infra--session-dir
                            "/tmp/ai-code-collision/stvs/ai/")))
            (should (equal (buffer-local-value 'default-directory buffer)
                           "/tmp/ai-code-collision/stvs/ai/")))
        (delete-process process)))))

(ert-deftest test-ai-code-backends-infra-create-terminal-session-reuses-stopped-foreign-buffer ()
  "An explicit name should still reuse a buffer without a running process."
  (test-ai-code-backends-infra--with-session-buffers
      '(("*codex[ai:next]*" . "/tmp/ai-code-collision/stvs/ai/"))
    (let ((backend-called nil)
          (ai-code-backends-infra-terminal-backend 'ghostel))
      (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-ensure-backend)
                 #'ignore)
                ((symbol-function 'ai-code-backends-infra-ghostel-create-session)
                 (lambda (&rest _args) (setq backend-called t))))
        (ai-code-backends-infra--create-terminal-session
         "*codex[ai:next]*" "/tmp/ai-code-collision/silex/ai/" "codex" nil)
        (should backend-called)))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-does-not-prefill-prompt-buffer-filename ()
  "Prompt-mode buffers should not seed new instance names from the file name."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         (existing-buffer (get-buffer-create "*codex[ai-code-session-target]*"))
         seen-prompt
         seen-initial-input
         seen-default
         context)
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'ai-code-prompt-mode)
          (setq-local buffer-file-name "/tmp/project/.ai.code.files/review-notes.org")
          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                    (lambda (&rest _args)
                       (list existing-buffer)))
                    ((symbol-function 'magit-get-current-branch)
                     (lambda () nil))
                    ((symbol-function 'read-string)
                     (lambda (prompt &optional initial-input _history default-value &rest _args)
                       (setq seen-prompt prompt
                             seen-initial-input initial-input
                             seen-default default-value)
                       "manual-session")))
            (setq context
                  (ai-code-backends-infra--resolve-session-target
                   working-dir
                   nil
                   prefix
                   nil
                   nil))))
      (when (buffer-live-p existing-buffer)
        (kill-buffer existing-buffer)))
    (should (string-match-p "existing: default" seen-prompt))
    (should-not seen-initial-input)
    (should-not seen-default)
    (should (equal (plist-get context :instance-name) "manual-session"))
    (should (equal (plist-get context :buffer-name)
                   "*codex[ai-code-session-target:manual-session]*"))
    (should (equal (plist-get context :session-key)
                   (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "manual-session")))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-prefills-source-buffer-branch ()
  "Source buffers should seed new instance names from the current branch."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         (existing-buffer (get-buffer-create "*codex[ai-code-session-target]*"))
         seen-initial-input
         seen-default
         context)
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'emacs-lisp-mode)
          (setq-local buffer-file-name "/tmp/project/source.el")
          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (&rest _args)
                       (list existing-buffer)))
                    ((symbol-function 'magit-get-current-branch)
                     (lambda () "feat/source-session"))
                    ((symbol-function 'read-string)
                     (lambda (_prompt &optional initial-input _history default-value &rest _args)
                       (setq seen-initial-input initial-input
                             seen-default default-value)
                       initial-input)))
            (setq context
                  (ai-code-backends-infra--resolve-session-target
                   working-dir
                   nil
                   prefix
                   nil
                   nil))))
      (when (buffer-live-p existing-buffer)
        (kill-buffer existing-buffer)))
    (should (equal seen-initial-input "feat/source-session"))
    (should (equal seen-default "feat/source-session"))
    (should (equal (plist-get context :instance-name) "feat/source-session"))
    (should (equal (plist-get context :buffer-name)
                   "*codex[ai-code-session-target:feat/source-session]*"))))

(ert-deftest test-ai-code-backends-infra-new-backend-confirms-workspace-label ()
  "The first instance of a different backend must explicitly confirm its name."
  (let* ((root (test-ai-code-backends-infra--session-dir "/tmp/ai-code-cross-label/"))
         (other (generate-new-buffer "*claude[ai-code-cross-label:review]*"))
         (ai-code-session--sessions (make-hash-table :test 'equal))
         (prompts nil)
         (confirmations nil))
    (unwind-protect
        (progn
          (ai-code-session-register :buffer other :backend "claude" :repo-root root)
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buffer) (and (eq buffer other) 'mock-process)))
                    ((symbol-function 'process-live-p) (lambda (proc) (eq proc 'mock-process)))
                    ((symbol-function 'magit-get-current-branch) (lambda () "review"))
                    ((symbol-function 'read-string)
                     (lambda (prompt &rest _)
                       (push prompt prompts) "review"))
                    ((symbol-function 'y-or-n-p)
                     (lambda (prompt) (push prompt confirmations) t)))
            (let ((target (ai-code-backends-infra--resolve-session-target
                           root nil "codex" nil nil)))
              (should (equal (plist-get target :instance-name) "review"))
              (should (= 1 (length prompts)))
              (should (string-match-p "claude:review" (car prompts)))
              (should (= 1 (length confirmations)))
              (should (string-match-p "claude" (car confirmations))))
            ;; Explicit labels are already supplied by the caller, including
            ;; calls that restore a particular existing session.
            (ai-code-backends-infra--resolve-session-target
             root nil "codex" "review" nil)
            (should (= 1 (length prompts)))
            (should (= 1 (length confirmations)))))
      (kill-buffer other))))

(ert-deftest test-ai-code-backends-infra-instance-name-dedicated-history ()
  "Session label prompts should use their own minibuffer history."
  (let ((ai-code-session-label-history '("previous-label"))
        (ai-code-cli-args-history '("--resume"))
        (minibuffer-history '("unrelated-input")))
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt &optional initial-input history default-value &rest _)
                 (should (eq history 'ai-code-session-label-history))
                 (should (equal (symbol-value history) '("previous-label")))
                 (should (equal initial-input "branch-label"))
                 (should (equal default-value "branch-label"))
                 "previous-label")))
      (should (equal (ai-code-backends-infra--prompt-for-instance-name
                      '("active-label") nil "branch-label")
                     "previous-label")))
    (should (equal ai-code-cli-args-history '("--resume")))
    (should (equal minibuffer-history '("unrelated-input")))))

(ert-deftest test-ai-code-backends-infra-cross-label-decline-and-same-backend-conflict ()
  "Declining cross-backend reuse and same-backend conflicts reprompt."
  (let ((inputs '("review" "taken" "implementation"))
        (confirmations 0))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) (pop inputs)))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (cl-incf confirmations) nil))
              ((symbol-function 'sit-for) #'ignore))
      (should (equal (ai-code-backends-infra--prompt-for-instance-name
                      '("taken") nil "review" '(("review" . "claude")))
                     "implementation"))
      (should (= 1 confirmations))
      (should-not inputs))))

(ert-deftest test-ai-code-backends-infra-other-labels-ignore-other-workspaces-and-stopped ()
  "Only active registered sessions in the same canonical workspace count."
  (let* ((root (test-ai-code-backends-infra--session-dir "/tmp/ai-code-label-scope/"))
         (buffers (mapcar #'generate-new-buffer
                          '("*claude[ai-code-label-scope:active]*"
                            "*claude[ai-code-label-other:foreign]*"
                            "*gemini[ai-code-label-scope:stopped]*"
                            "*codex[ai-code-label-scope:own]*")))
         (ai-code-session--sessions (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (cl-loop for buffer in buffers
                   for backend in '("claude" "claude" "gemini" "codex")
                   for directory in (list root "/tmp/ai-code-label-other/" root root)
                   do (ai-code-session-register :buffer buffer :backend backend
                                                :repo-root directory))
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buffer) (unless (eq buffer (nth 2 buffers)) 'live)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live))))
            (should (equal (ai-code-backends-infra--other-backend-labels "codex" root)
                           '(("active" . "claude"))))))
      (mapc #'kill-buffer buffers))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-first-session-uses-branch ()
  "First session should use the current branch as its instance name."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         context)
    (with-temp-buffer
      (setq-local major-mode 'emacs-lisp-mode)
      (setq-local buffer-file-name "/tmp/project/source.el")
      (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                 (lambda (&rest _args) nil))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feat/first-session"))
                ((symbol-function 'read-string)
                 (lambda (&rest _args)
                   (ert-fail "First session should not prompt for an instance name."))))
        (setq context
              (ai-code-backends-infra--resolve-session-target
               working-dir
               nil
               prefix
               nil
               nil))))
    (should (equal (plist-get context :instance-name) "feat/first-session"))
    (should (equal (plist-get context :buffer-name)
                   "*codex[ai-code-session-target:feat/first-session]*"))
    (should (equal (plist-get context :session-key)
                   (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "feat/first-session")))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-sanitizes-branch-name ()
  "Branch-derived instance names should keep session buffer names parseable."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         context)
    (with-temp-buffer
      (setq-local major-mode 'emacs-lisp-mode)
      (setq-local buffer-file-name "/tmp/project/source.el")
      (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                 (lambda (&rest _args) nil))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () "feat/foo]bar")))
        (setq context
              (ai-code-backends-infra--resolve-session-target
               working-dir
               nil
               prefix
               nil
               nil))))
    (should (equal (plist-get context :instance-name) "feat/foo-bar"))
    (should (equal (plist-get context :buffer-name)
                   "*codex[ai-code-session-target:feat/foo-bar]*"))
    (should (equal (ai-code-backends-infra--session-instance-name
                    (plist-get context :buffer-name)
                    prefix)
                   "feat/foo-bar"))))

(ert-deftest test-ai-code-backends-infra-resolve-session-target-first-session-defaults-outside-git ()
  "First session should keep the default instance name without a branch."
  (let* ((working-dir "/tmp/ai-code-session-target/")
         (prefix "codex")
         context)
    (with-temp-buffer
      (setq-local major-mode 'ai-code-prompt-mode)
      (setq-local buffer-file-name "/tmp/project/.ai.code.files/review-notes.org")
      (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                 (lambda (&rest _args) nil))
                ((symbol-function 'magit-get-current-branch)
                 (lambda () nil))
                ((symbol-function 'read-string)
                 (lambda (&rest _args)
                   (ert-fail "First session should not prompt for an instance name."))))
        (setq context
              (ai-code-backends-infra--resolve-session-target
               working-dir
               nil
               prefix
               nil
               nil))))
    (should (equal (plist-get context :instance-name) "default"))
    (should (equal (plist-get context :buffer-name)
                   "*codex[ai-code-session-target]*"))
    (should (equal (plist-get context :session-key)
                   (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "default")))))

(ert-deftest test-ai-code-backends-infra-resolve-session-context-includes-runtime-state ()
  "Resolved session context should include target data plus buffer and process."
  (let* ((working-dir "/tmp/ai-code-session-context/")
         (buffer-name "*ai-code-session-context*")
         (process-table (make-hash-table :test 'equal))
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (context nil))
    (unwind-protect
        (progn
          (puthash (cons (test-ai-code-backends-infra--session-dir working-dir)
                         "default")
                   process process-table)
          (setq context
                (ai-code-backends-infra--resolve-session-context
                 working-dir
                 buffer-name
                 process-table
                 nil
                 nil
                 nil))
          (should (equal (plist-get context :instance-name) "default"))
          (should (equal (plist-get context :buffer-name) buffer-name))
          (should (equal (plist-get context :session-key)
                         (cons (test-ai-code-backends-infra--session-dir
                                working-dir)
                               "default")))
          (should (eq (plist-get context :buffer) buffer))
          (should (eq (plist-get context :existing-process) process)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-cleanup-session-kills-buffer-on-normal-exit ()
  "Buffer is killed when the process exits normally (event starts with \"finished\")."
  (let* ((table (make-hash-table :test 'equal))
         (dir "/tmp/test-cleanup/")
         (buf-name "*test-cleanup-normal*")
         (buf (get-buffer-create buf-name)))
    (puthash (cons dir "default") t table)
    (ai-code-backends-infra--cleanup-session dir buf-name table nil nil "finished\n")
    (should-not (get-buffer buf-name))
    (ignore buf)))

(ert-deftest test-ai-code-backends-infra-cleanup-session-unregisters-buffer ()
  "Normal cleanup should unregister the session buffer from the shared registry."
  (let* ((table (make-hash-table :test 'equal))
         (dir "/tmp/test-cleanup/")
         (buf-name "*test-cleanup-unregister*")
         (buf (get-buffer-create buf-name))
         (unregistered nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-session-unregister)
                   (lambda (target)
                     (setq unregistered target))))
          (puthash (cons dir "default") t table)
          (ai-code-backends-infra--cleanup-session dir buf-name table nil nil "finished\n")
          (should (eq unregistered buf)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-ai-code-backends-infra-cleanup-session-preserves-buffer-on-abnormal-exit ()
  "Buffer is preserved when the process exits abnormally."
  (let* ((table (make-hash-table :test 'equal))
         (dir "/tmp/test-cleanup/")
         (buf-name "*test-cleanup-abnormal*")
         (buf (get-buffer-create buf-name)))
    (puthash (cons dir "default") t table)
    (ai-code-backends-infra--cleanup-session dir buf-name table nil nil "exited abnormally with code 1\n")
    (should (get-buffer buf-name))
    ;; Clean up
    (when (get-buffer buf-name) (kill-buffer buf-name))
    (ignore buf)))

(ert-deftest test-ai-code-backends-infra-cleanup-session-kills-buffer-on-nil-event ()
  "Buffer is killed when event is nil (legacy / direct call behavior)."
  (let* ((table (make-hash-table :test 'equal))
         (dir "/tmp/test-cleanup/")
         (buf-name "*test-cleanup-nil-event*")
         (buf (get-buffer-create buf-name)))
    (puthash (cons dir "default") t table)
    (ai-code-backends-infra--cleanup-session dir buf-name table nil nil nil)
    (should-not (get-buffer buf-name))
    (ignore buf)))

(ert-deftest test-ai-code-backends-infra-find-session-buffers-uses-full-directory ()
  "Find sessions by exact directory even when project base names collide."
  (let* ((prefix "codex")
         (base (format "ai-code-collision-%d" (random 1000000)))
         (dir-a (format "/tmp/a/%s/" base))
         (dir-b (format "/tmp/b/%s/" base))
         (buf-name (format "*%s[%s]*" prefix base))
         (buf (get-buffer-create buf-name)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local ai-code-backends-infra--session-directory dir-a))
          (should (memq buf (ai-code-backends-infra--find-session-buffers prefix dir-a)))
          (should-not (memq buf (ai-code-backends-infra--find-session-buffers prefix dir-b))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-ai-code-backends-infra-find-session-buffers-legacy-default-directory-fallback ()
  "Use buffer `default-directory' when explicit session metadata is absent."
  (let* ((prefix "codex")
         (base (format "ai-code-legacy-%d" (random 1000000)))
         (dir-a (format "/tmp/a/%s/" base))
         (dir-b (format "/tmp/b/%s/" base))
         (buf-name (format "*%s[%s]*" prefix base))
         (buf (get-buffer-create buf-name)))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local ai-code-backends-infra--session-directory nil)
            (setq default-directory dir-a))
          (should (memq buf (ai-code-backends-infra--find-session-buffers prefix dir-a)))
          (should-not (memq buf (ai-code-backends-infra--find-session-buffers prefix dir-b))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-ai-code-backends-infra-send-line-attaches-session-per-file ()
  "Sending from different files should keep independent attached sessions."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-session/")
         (source-a (generate-new-buffer " *ai-code-source-a*"))
         (source-b (generate-new-buffer " *ai-code-source-b*"))
         (session-a (get-buffer-create "*codex[file-session:a]*"))
         (session-b (get-buffer-create "*codex[file-session:b]*"))
         (selection-order (list session-a session-b))
         (send-targets nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source-a
            (setq buffer-file-name "/tmp/ai-code-file-session/file-a.el")
            (setq default-directory working-dir))
          (with-current-buffer source-b
            (setq buffer-file-name "/tmp/ai-code-file-session/file-b.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))

          (cl-letf (((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (&rest _args)
                       (if selection-order
                           (pop selection-order)
                         (ert-fail "Selection should not run again for an attached file."))))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args)
                       (push (buffer-name (current-buffer)) send-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda () nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil)))
            (with-current-buffer source-a
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-a1" prefix working-dir))
            (with-current-buffer source-b
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-b1" prefix working-dir))
            (with-current-buffer source-a
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-a2" prefix working-dir)))
          (should (equal (nreverse send-targets)
                         (list "*codex[file-session:a]*"
                               "*codex[file-session:b]*"
                               "*codex[file-session:a]*"))))
      (dolist (buf (list source-a source-b session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-send-line-unassociated-file-prompts-before-binding ()
  "Unassociated file should prompt before it is bound to a repo session."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-new-association/")
         (source (generate-new-buffer " *ai-code-source-new-association*"))
         (session-a (get-buffer-create "*codex[file-new-association:a]*"))
         (session-b (get-buffer-create "*codex[file-new-association:b]*"))
         (selection-count 0)
         (force-prompts nil)
         (send-targets nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-new-association/new-file.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))
          ;; Simulate the current repo-level active/remembered session.
          (ai-code-backends-infra--remember-session-buffer prefix working-dir session-b)

          (cl-letf (((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (_prefix _dir &optional force-prompt)
                       (setq selection-count (1+ selection-count))
                       (push force-prompt force-prompts)
                       session-b))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args)
                       (push (buffer-name (current-buffer)) send-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda () nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-1" prefix working-dir)
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-2" prefix working-dir)))

          (should (= selection-count 1))
          (should (equal (nreverse force-prompts) (list t)))
          (should (equal (nreverse send-targets)
                         (list "*codex[file-new-association:b]*"
                               "*codex[file-new-association:b]*")))
          (should (eq (gethash
                       (ai-code-backends-infra--file-session-map-key prefix source)
                       ai-code-backends-infra--file-session-map)
                      session-b)))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-send-line-uses-remembered-renamed-session ()
  "Sending should reuse a remembered session even if Ghostel renamed its buffer."
  (let* ((prefix "opencode")
         (working-dir "/tmp/ai-code-ghostel-renamed/")
         (source (generate-new-buffer " *ai-code-source-renamed-session*"))
         (session (get-buffer-create "*opencode[ghostel-renamed]*"))
         (send-targets nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-ghostel-renamed/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (ai-code-backends-infra--remember-session-buffer prefix working-dir session)
          (with-current-buffer session
            (rename-buffer "*ghostel: opencode*" t))

          (cl-letf (((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args)
                       (push (buffer-name (current-buffer)) send-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda () nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-1" prefix working-dir)))

          (should (equal (nreverse send-targets)
                         (list "*ghostel: opencode*"))))
      (dolist (buf (list source session))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-select-session-buffer-skips-renamed-remembered-on-force-prompt ()
  "Force prompt should not offer renamed remembered buffers as completion candidates."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-force-prompt-renamed/")
         (remembered (get-buffer-create "*ghostel: codex*"))
         (session-a (get-buffer-create "*codex[force-prompt-renamed:a]*"))
         (session-b (get-buffer-create "*codex[force-prompt-renamed:b]*"))
         (captured-collection nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (dolist (buf (list remembered session-a session-b))
            (with-current-buffer buf
              (setq-local ai-code-backends-infra--session-directory working-dir)))
          (ai-code-backends-infra--remember-session-buffer prefix working-dir remembered)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt collection _predicate _require-match
                              &optional _initial-input _hist _def &rest _)
                       (setq captured-collection collection)
                       "b")))
            (should (eq (ai-code-backends-infra--select-session-buffer
                         prefix working-dir t)
                        session-b)))
          (should (equal captured-collection '("a" "b"))))
      (dolist (buf (list remembered session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-readme-dependencies-mention-ghostel-as-default-backend ()
  "README should identify Ghostel as the default native terminal backend."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "README.org" default-directory))
    (should (re-search-forward
             "One of .*ghostel.* (default), vterm, eat.* needs to be installed"
             nil
             t))))

(ert-deftest test-ai-code-backends-infra-switch-force-prompt-rebinds-file-session ()
  "Force switching should rebind the current file to the newly selected session."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-rebind/")
         (source (generate-new-buffer " *ai-code-source-rebind*"))
         (session-a (get-buffer-create "*codex[file-rebind:a]*"))
         (session-b (get-buffer-create "*codex[file-rebind:b]*"))
         (selection-order (list session-a session-b))
         (force-prompts nil)
         (display-targets nil)
         (send-targets nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-rebind/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))

          (cl-letf (((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (_prefix _dir &optional force-prompt)
                       (push force-prompt force-prompts)
                       (if selection-order
                           (pop selection-order)
                         (ert-fail "Selection should not run after file session is rebound."))))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (buffer)
                       (push (buffer-name buffer) display-targets)
                       nil))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args)
                       (push (buffer-name (current-buffer)) send-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda () nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-1" prefix working-dir)
              (ai-code-backends-infra--switch-to-session-buffer
               nil "missing" prefix working-dir t)
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-2" prefix working-dir)))

          (should (equal (nreverse force-prompts) (list t t)))
          (should (equal (nreverse send-targets)
                         (list "*codex[file-rebind:a]*"
                               "*codex[file-rebind:b]*")))
          (should (equal (nreverse display-targets)
                         (list "*codex[file-rebind:b]*"))))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-switch-new-file-prompts-when-multiple-sessions-active ()
  "A newly opened file should prompt when multiple repo sessions are active."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-multi-active/")
         (source (generate-new-buffer " *ai-code-source-multi-active*"))
         (session-a (get-buffer-create "*codex[file-multi-active:a]*"))
         (session-b (get-buffer-create "*codex[file-multi-active:b]*"))
         (captured-collection nil)
         (captured-default nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-multi-active/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))

          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (_prefix _dir)
                       (list session-a session-b)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt collection _predicate _require-match
                              &optional _initial-input _hist def &rest _)
                       (setq captured-collection collection)
                       (setq captured-default def)
                       "b"))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (_buffer) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--switch-to-session-buffer
               nil
               "missing"
               prefix
               working-dir
               nil)))

          (should (equal captured-collection '("a" "b")))
          (should (equal captured-default "a"))
          (should (eq (gethash
                       (ai-code-backends-infra--file-session-map-key prefix source)
                       ai-code-backends-infra--file-session-map)
                      session-b)))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-switch-new-file-prompts-when-remembered-session-exists ()
  "A newly opened file should still prompt when multiple repo sessions are active."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-multi-remembered/")
         (source (generate-new-buffer " *ai-code-source-multi-remembered*"))
         (session-a (get-buffer-create "*codex[file-multi-remembered:a]*"))
         (session-b (get-buffer-create "*codex[file-multi-remembered:b]*"))
         (captured-collection nil)
         (captured-default nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-multi-remembered/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (ai-code-backends-infra--remember-session-buffer prefix working-dir session-b)

          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (_prefix _dir)
                       (list session-a session-b)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt collection _predicate _require-match
                              &optional _initial-input _hist def &rest _)
                       (setq captured-collection collection)
                       (setq captured-default def)
                       "a"))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (_buffer) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--switch-to-session-buffer
               nil
               "missing"
               prefix
               working-dir
               nil)))

          (should (equal captured-collection '("b" "a")))
          (should (equal captured-default "b"))
          (should (eq (gethash
                       (ai-code-backends-infra--file-session-map-key prefix source)
                       ai-code-backends-infra--file-session-map)
                      session-a)))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-switch-force-prompt-prioritizes-attached-session ()
  "Force prompt should place attached file session at the top and as default."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-preselect/")
         (source (generate-new-buffer " *ai-code-source-preselect*"))
         (session-a (get-buffer-create "*codex[file-preselect:a]*"))
         (session-b (get-buffer-create "*codex[file-preselect:b]*"))
         (captured-collection nil)
         (captured-default nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-preselect/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (ai-code-backends-infra--remember-file-session-buffer
           prefix
           source
           session-b)

          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (_prefix _dir)
                       (list session-a session-b)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt collection _predicate _require-match
                              &optional _initial-input _hist def &rest _)
                       (setq captured-collection collection)
                       (setq captured-default def)
                       "a"))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (_buffer) nil)))
            (with-current-buffer source
              (ai-code-backends-infra--switch-to-session-buffer
               nil
               "missing"
               prefix
               working-dir
               t)))

          (should (equal captured-collection '("b" "a")))
          (should (equal captured-default "b"))
          (should (eq (gethash
                       (ai-code-backends-infra--file-session-map-key prefix source)
                       ai-code-backends-infra--file-session-map)
                      session-a)))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-resolve-session-buffer-no-message-with-explicit-buffer-name ()
  "Do not show attached-missing warning when explicit BUFFER-NAME is provided."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-explicit/")
         (source (generate-new-buffer " *ai-code-source-explicit*"))
         (attached (get-buffer-create "*codex[file-explicit:attached]*"))
         (target (get-buffer-create "*codex[file-explicit:target]*"))
         (messages nil)
         result)
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-explicit/main.el")
            (setq default-directory working-dir))
          (with-current-buffer attached
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer target
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (ai-code-backends-infra--remember-file-session-buffer prefix source attached)
          (kill-buffer attached)

          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages)
                       nil))
                    ((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (&rest _args)
                       (ert-fail "Should not prompt when explicit buffer-name exists."))))
            (with-current-buffer source
              (setq result
                    (ai-code-backends-infra--resolve-session-buffer
                     (buffer-name target)
                     "missing"
                     prefix
                     working-dir
                     nil
                     source))))
          (should (eq result target))
          (should (null messages)))
      (dolist (buf (list source attached target))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-send-line-reselects-when-attached-session-missing ()
  "When an attached session buffer is killed, notify and force re-selection."
  (let* ((prefix "codex")
         (working-dir "/tmp/ai-code-file-missing/")
         (source (generate-new-buffer " *ai-code-source-missing*"))
         (session-a (get-buffer-create "*codex[file-missing:a]*"))
         (session-b (get-buffer-create "*codex[file-missing:b]*"))
         (selection-order (list session-a session-b))
         (force-prompts nil)
         (messages nil)
         (send-targets nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-missing/main.el")
            (setq default-directory working-dir))
          (with-current-buffer session-a
            (setq-local ai-code-backends-infra--session-directory working-dir))
          (with-current-buffer session-b
            (setq-local ai-code-backends-infra--session-directory working-dir))

          (cl-letf (((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (_prefix _dir &optional force-prompt)
                       (push force-prompt force-prompts)
                       (if selection-order
                           (pop selection-order)
                         (ert-fail "Selection should only happen twice in this scenario."))))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                     (lambda (&rest _args)
                       (push (buffer-name (current-buffer)) send-targets)))
                    ((symbol-function 'ai-code-backends-infra--terminal-send-return)
                     (lambda () nil))
                    ((symbol-function 'sit-for)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages)
                       nil)))
            (with-current-buffer source
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-1" prefix working-dir))
            (when (buffer-live-p session-a)
              (kill-buffer session-a))
            (with-current-buffer source
              (ai-code-backends-infra--send-line-to-session
               nil "missing" "line-2" prefix working-dir)))

          (should (equal (nreverse force-prompts) (list t t)))
          (should (equal (nreverse send-targets)
                         (list "*codex[file-missing:a]*"
                               "*codex[file-missing:b]*")))
          (should (= (length messages) 1))
          (should (string-match-p
                   "Attached AI session .* no longer exists"
                   (car messages))))
      (dolist (buf (list source session-a session-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-switch-rejects-attached-session-on-working-dir-mismatch ()
  "Reject a live attached session when WORKING-DIR does not match it."
  (let* ((prefix "codex")
         (session-dir "/tmp/ai-code-file-attached-root/")
         (working-dir "/tmp/ai-code-file-attached-root/subdir/")
         (source (generate-new-buffer " *ai-code-source-attached-live*"))
         (attached (get-buffer-create "*codex[file-attached-root:attached]*"))
         (select-called nil)
         (displayed nil))
    (unwind-protect
        (progn
          (clrhash ai-code-backends-infra--directory-buffer-map)
          (when (boundp 'ai-code-backends-infra--file-session-map)
            (clrhash ai-code-backends-infra--file-session-map))

          (with-current-buffer source
            (setq buffer-file-name "/tmp/ai-code-file-attached-root/main.el")
            (setq default-directory working-dir))
          (with-current-buffer attached
            (setq-local ai-code-backends-infra--session-directory session-dir))
          (ai-code-backends-infra--remember-file-session-buffer prefix source attached)

          (cl-letf (((symbol-function 'ai-code-backends-infra--find-session-buffers)
                     (lambda (_prefix _dir) nil))
                    ((symbol-function 'ai-code-backends-infra--select-session-buffer)
                     (lambda (_prefix _directory &optional force-prompt)
                       (setq select-called force-prompt)
                       nil))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                     (lambda (buffer)
                       (setq displayed buffer)
                       nil)))
            (with-current-buffer source
              (should-error
               (ai-code-backends-infra--switch-to-session-buffer
                nil
                "missing"
                prefix
                working-dir
                nil)
               :type 'user-error)))

          (should select-called)
          (should-not displayed)
          (should-not
           (gethash
            (ai-code-backends-infra--file-session-map-key prefix source)
            ai-code-backends-infra--file-session-map)))
      (dolist (buf (list source attached))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-toggle-or-create-session-passes-env-vars ()
  "ENV-VARS are forwarded to `ai-code-backends-infra--create-terminal-session'."
  (let* ((ai-code-editor-viewport-enabled nil)
         (ai-code-backends-infra--processes (make-hash-table :test 'equal))
         (working-dir "/tmp/ai-code-env-vars/")
         (buffer-name "*ai-code-env-vars*")
         (buffer (get-buffer-create buffer-name))
         (captured-env-vars :not-set))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                   (lambda (_table) nil))
                  ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (_buf _dir _cmd env-vars)
                     (setq captured-env-vars env-vars)
                     (cons buffer 'mock-process)))
                  ((symbol-function 'sleep-for)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'process-live-p)
                   (lambda (&rest _args) t))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--toggle-or-create-session
           working-dir
           buffer-name
           nil
           "echo hi"
           nil nil nil nil nil
           '("TERM_PROGRAM=vscode" "MY_VAR=1"))
          (should (equal captured-env-vars '("TERM_PROGRAM=vscode" "MY_VAR=1"))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-toggle-or-create-session-binds-multiline-input ()
  "MULTILINE-INPUT-SEQUENCE binds Shift+Enter and Ctrl+Enter in session buffers."
  (let* ((ai-code-backends-infra--processes (make-hash-table :test 'equal))
         (working-dir "/tmp/ai-code-multiline/")
         (buffer-name "*ai-code-multiline*")
         (buffer (get-buffer-create buffer-name))
         (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                   (lambda (_table) nil))
                  ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (_buf _dir _cmd _env-vars)
                     (cons buffer 'mock-process)))
                  ((symbol-function 'sleep-for)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'process-live-p)
                   (lambda (&rest _args) t))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--terminal-send-string)
                   (lambda (string)
                     (push string calls))))
          (ai-code-backends-infra--toggle-or-create-session
           working-dir
           buffer-name
           nil
           "echo hi"
           nil nil nil nil nil
           nil
           "\\\r\n")
          (with-current-buffer buffer
            (call-interactively (key-binding (kbd "S-<return>")))
            (call-interactively (key-binding (kbd "C-<return>"))))
          (should (equal (nreverse calls) '("\\\r\n" "\\\r\n"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra--toggle-or-create-session-injects-editor-environment ()
  "A new native CLI session should receive its viewport editor environment."
  (with-temp-buffer
    (rename-buffer (generate-new-buffer-name "*codex[project]*"))
    (let ((process-table (make-hash-table :test 'equal))
          (buffer-name (buffer-name))
          (buffer (current-buffer))
          environment-call
          captured-environment)
      (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                 (lambda (_table) nil))
                ((symbol-function 'ai-code-editor-viewport-environment)
                 (lambda (environment)
                   (setq environment-call environment)
                   '("EDITOR=/tmp/ai-code-editor-helper")))
                ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                 (lambda (_name _directory _command environment)
                   (setq captured-environment environment)
                   (cons buffer 'mock-process)))
                ((symbol-function 'sleep-for) (lambda (&rest _args) nil))
                ((symbol-function 'process-live-p) (lambda (&rest _args) t))
                ((symbol-function 'set-process-sentinel) (lambda (&rest _args) nil))
                ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--toggle-or-create-session
         "/tmp/project/" buffer-name process-table "codex"
         nil nil nil "codex" nil '("TERM_PROGRAM=emacs"))
        (should (equal environment-call '("TERM_PROGRAM=emacs")))
        (should (equal captured-environment
                       '("EDITOR=/tmp/ai-code-editor-helper")))))))

(ert-deftest test-ai-code-backends-infra--remote-session-preserves-editor-environment ()
  "A remote CLI session should retain its remote editor environment."
  (with-temp-buffer
    (rename-buffer (generate-new-buffer-name "*codex[remote]*"))
    (let ((process-table (make-hash-table :test 'equal))
          (buffer-name (buffer-name))
          (buffer (current-buffer))
          (environment '("EDITOR=vim" "TERM_PROGRAM=emacs"))
          captured-environment)
      (cl-letf (((symbol-function 'ai-code-editor-viewport-environment)
                 (lambda (_environment)
                   (ert-fail "Remote sessions should not inject a local editor")))
                ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                 (lambda (_name _directory _command seen-environment)
                   (setq captured-environment seen-environment)
                   (cons buffer 'mock-process)))
                ((symbol-function 'sleep-for) (lambda (&rest _args) nil))
                ((symbol-function 'process-live-p) (lambda (&rest _args) t))
                ((symbol-function 'ai-code-backends-infra--finalize-started-session)
                 (lambda (&rest _args) nil))
                ((symbol-function 'ai-code-backends-infra--remember-file-session-buffer)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--create-new-session
         buffer-name "/ssh:example:/tmp/project/" "codex" environment
         'session-key process-table nil "codex"
         nil nil nil nil nil nil)
        (should (equal captured-environment environment))))))

(ert-deftest test-ai-code-backends-infra-configure-session-buffer-keeps-multiline-local ()
  "Multiline keybindings should not leak through shared mode maps."
  (let ((shared-map (make-sparse-keymap))
        (configured (generate-new-buffer " *ai-code-configured*"))
        (unconfigured (generate-new-buffer " *ai-code-unconfigured*")))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-session-link--linkify-session-region)
                   (lambda (&rest _args) nil)))
          (with-current-buffer configured
            (use-local-map shared-map))
          (with-current-buffer unconfigured
            (use-local-map shared-map))
          (ai-code-backends-infra--configure-session-buffer
           configured nil "\\\r\n")
          (with-current-buffer configured
            (should (eq (key-binding (kbd "S-<return>"))
                        #'ai-code-backends-infra--terminal-send-multiline-input))
            (should (equal ai-code-backends-infra--multiline-input-sequence
                           "\\\r\n")))
          (should-not (lookup-key shared-map (kbd "S-<return>")))
          (with-current-buffer unconfigured
            (should-not (key-binding (kbd "S-<return>"))))
          (define-key shared-map (kbd "S-<return>")
                      #'ai-code-backends-infra--terminal-send-multiline-input)
          (with-current-buffer unconfigured
            (use-local-map shared-map))
          (ai-code-backends-infra--configure-session-buffer
           unconfigured nil nil)
          (with-current-buffer unconfigured
            (should-not ai-code-backends-infra--multiline-input-sequence)
            (should-not (lookup-key (ai-code-backends-infra--session-keymap)
                                    (kbd "S-<return>"))))
          (should (eq (lookup-key shared-map (kbd "S-<return>"))
                      #'ai-code-backends-infra--terminal-send-multiline-input)))
      (when (buffer-live-p configured)
        (kill-buffer configured))
      (when (buffer-live-p unconfigured)
        (kill-buffer unconfigured)))))

(ert-deftest test-ai-code-backends-infra-configure-session-buffer-keys-survive-local-map-swap ()
  "Session keys should survive a backend replacing the local map.
Ghostel calls `use-local-map' with its shared mode map on every input-mode
switch, which used to drop `C-<escape>' and the multiline bindings."
  (let ((shared-map (make-sparse-keymap)))
    (define-key shared-map (kbd "C-<escape>") #'ignore)
    (with-temp-buffer
      (cl-letf (((symbol-function 'ai-code-session-link--linkify-session-region)
                 (lambda (&rest _args) nil)))
        (use-local-map shared-map)
        (ai-code-backends-infra--configure-session-buffer
         (current-buffer) #'keyboard-quit "\\\r\n")
        (use-local-map shared-map)
        (should (eq (key-binding (kbd "C-<escape>")) #'keyboard-quit))
        (should (eq (key-binding (kbd "S-<return>"))
                    #'ai-code-backends-infra--terminal-send-multiline-input))
        (should (eq (key-binding (kbd "C-<return>"))
                    #'ai-code-backends-infra--terminal-send-multiline-input))
        (should (eq (lookup-key shared-map (kbd "C-<escape>")) #'ignore))))))

(ert-deftest test-ai-code-backends-infra-input-shortcuts-stay-buffer-local ()
  "`@' and `#' should not leak into the shared mode map.
They must survive a local map swap and yield to the terminal in
navigation mode."
  (require 'ai-code-input)
  (let ((shared-map (make-sparse-keymap))
        (navigation nil))
    (with-temp-buffer
      (cl-letf (((symbol-function
                  'ai-code-backends-infra--terminal-navigation-mode-p)
                 (lambda () navigation)))
        (use-local-map shared-map)
        (ai-code-backends-infra--configure-session-input-shortcuts)
        (should-not (lookup-key shared-map (kbd "@")))
        (should-not (lookup-key shared-map (kbd "#")))
        (use-local-map shared-map)
        (should (eq (key-binding (kbd "@"))
                    #'ai-code--session-handle-at-input))
        (should (eq (key-binding (kbd "#"))
                    #'ai-code--session-handle-hash-input))
        (setq navigation t)
        (should (eq (key-binding (kbd "@")) #'self-insert-command))))))

(ert-deftest test-ai-code-backends-infra--configure-session-buffer-installs-editor-submit ()
  "Configured terminal sessions should submit completed editor input."
  (with-temp-buffer
    (cl-letf (((symbol-function 'ai-code-session-link--linkify-session-region)
               (lambda (&rest _args) nil)))
      (ai-code-backends-infra--configure-session-buffer (current-buffer))
      (should
       (eq ai-code-editor-viewport--submit-function
           #'ai-code-backends-infra--terminal-send-return)))))

(ert-deftest test-ai-code-backends-infra-toggle-or-create-session-calls-post-start-hook ()
  "POST-START-FN should receive the created buffer, process, and instance."
  (let* ((working-dir "/tmp/ai-code-post-start/")
         (buffer-name "*ai-code-post-start*")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--cleanup-dead-processes)
                   (lambda (_table) nil))
                  ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (_buf _dir _cmd _env-vars)
                     (cons buffer process)))
                  ((symbol-function 'sleep-for)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'process-live-p)
                   (lambda (&rest _args) t))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--toggle-or-create-session
           working-dir
           buffer-name
           (make-hash-table :test 'equal)
           "echo ok"
           nil nil nil nil nil nil nil
           (lambda (created-buffer created-process created-instance)
             (setq called (list created-buffer created-process created-instance))))
          (should (equal (list buffer process "default")
                         called)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-renders-in-copy-mode ()
  "Incoming vterm data should still render while `vterm-copy-mode' is active."
  (with-temp-buffer
    (rename-buffer "*testclaude[test-dir]*" t)
    (setq-local ai-code-backends-infra--vterm-render-queue nil)
    (setq-local ai-code-backends-infra--vterm-render-timer nil)
    (setq-local vterm-copy-mode t)
    (insert "before")
    (goto-char (point-min))
    (let* ((original-point (point))
           (rendered nil)
           (orig-fun (lambda (_process input)
                       ;; Mimic vterm rendering moving point to the live terminal end.
                       (goto-char (point-max))
                       (insert input)
                       (push input rendered)))
           (mock-process 'mock-proc))
      (cl-letf (((symbol-function 'process-buffer)
                 (lambda (_proc) (current-buffer)))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _args) 'mock-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--vterm-smart-renderer
         orig-fun mock-process "hello")
        (should (equal rendered '("hello")))
        (should (equal (buffer-string) "beforehello"))
        (should (= (point) original-point))
        (should-not ai-code-backends-infra--vterm-render-queue)))))

(ert-deftest test-ai-code-backends-infra-vterm-render-preserving-copy-mode-view-restores-window-state ()
  "Copy-mode rendering should restore the visible window viewport."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-copy-mode-window*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode t)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (forward-line 25)
            (set-window-start (selected-window) (point))
            (forward-line 4)
            (set-window-point (selected-window) (point))
            (let ((original-start (window-start))
                  (original-window-point (window-point))
                  (orig-fun (lambda ()
                              (goto-char (point-max))
                              (insert "tail\n")
                              (goto-char (point-max)))))
              (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
               orig-fun)
              (should (= (window-start) original-start))
              (should (= (window-point) original-window-point)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-render-preserving-copy-mode-view-tracks-head-deletions ()
  "Copy-mode rendering should preserve viewport content after head deletions."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-copy-mode-trim*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode t)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (cl-labels ((line-at (position)
                          (save-excursion
                            (goto-char position)
                            (buffer-substring-no-properties
                             (line-beginning-position)
                             (line-end-position)))))
              (goto-char (point-min))
              (forward-line 25)
              (set-window-start (selected-window) (point))
              (forward-line 4)
              (set-window-point (selected-window) (point))
              (let ((original-start-line (line-at (window-start)))
                    (original-window-point-line (line-at (window-point))))
                (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
                 (lambda ()
                   (goto-char (point-min))
                   (forward-line 10)
                   (delete-region (point-min) (point))))
                (should (equal (line-at (window-start))
                               original-start-line))
                (should (equal (line-at (window-point))
                               original-window-point-line))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-window-scrolled-away-p-rejects-dead-window ()
  "Anything that is not a live window is never treated as scrolled away."
  (should-not (ai-code-backends-infra--vterm-window-scrolled-away-p nil))
  (should-not (ai-code-backends-infra--vterm-window-scrolled-away-p 'fake-window)))

(ert-deftest test-ai-code-backends-infra-vterm-window-scrolled-away-p-ignores-trailing-newline ()
  "A window showing every terminal row is not scrolled away.
vterm ends every row, the last one included, with a newline, so
`point-max' sits on an empty line below the last row.  When the
terminal fills the window exactly, as with fullscreen TUIs in a text
terminal frame, that empty line is off-screen even though the window
still follows live output (issue #636).  Batch Emacs cannot compute
real visibility, so the window is modelled as showing everything up to
VISIBLE-END."
  (with-temp-buffer
    (insert "row 0\nrow 1\nrow 2\n")
    (let* ((window (selected-window))
           (last-row-end (1- (point-max)))
           (visible-end last-row-end))
      (cl-letf (((symbol-function 'pos-visible-in-window-p)
                 (lambda (pos _window _partially) (<= pos visible-end))))
        (should-not (ai-code-backends-infra--vterm-window-scrolled-away-p
                     window))
        ;; Rows below the window still mean the user scrolled away.
        (setq visible-end (- last-row-end 6))
        (should (ai-code-backends-infra--vterm-window-scrolled-away-p
                 window))))))

(ert-deftest test-ai-code-backends-infra-vterm-window-scrolled-away-p-allows-point-max-viewport ()
  "A window starting at `point-max' must not be frozen as scrolled away.
When `window-start' reaches `point-max', `(1- (point-max))' is above the
top of the window so `pos-visible-in-window-p' returns nil for it while
returning non-nil for `point-max'.  Treating that state as scrolled away
traps the viewport at `point-max' forever (issue #662)."
  (with-temp-buffer
    (insert "row 0\nrow 1\nrow 2\n")
    (let ((window (selected-window))
          (end (point-max)))
      (cl-letf (((symbol-function 'pos-visible-in-window-p)
                 (lambda (pos _window _partially) (= pos end))))
        (should-not (ai-code-backends-infra--vterm-window-scrolled-away-p
                     window))))))

(ert-deftest test-ai-code-backends-infra-vterm-render-preserving-view-anchors-full-rewrite ()
  "Rewriting buffer content at `window-start' must not push it to `point-max'.
When vterm deletes and re-inserts all rows from `point-min', an advancing
marker would catapult `window-start' to `point-max' (issue #662)."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-rewrite-anchor*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode t)
            (insert "row 0\nrow 1\nrow 2\n")
            (set-window-start (selected-window) (point-min))
            (set-window-point (selected-window) (point-min))
            (goto-char (point-min))
            (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
             (lambda ()
               (delete-region (point-min) (point-max))
               (insert "new 0\nnew 1\nnew 2\n")))
            (should (= (window-start) (point-min)))
            (should (= (window-point) (point-min)))
            (should (= (point) (point-min)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-frozen-windows-freezes-all-in-copy-mode ()
  "`vterm-copy-mode' freezes every window, even one showing the buffer end."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-frozen-copy-mode*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode t)
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--vterm-window-scrolled-away-p)
                       (lambda (_window) nil)))
              (should (equal (ai-code-backends-infra--vterm-frozen-windows)
                             (list (selected-window)))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-frozen-windows-skips-following-window ()
  "A window still showing the buffer end keeps following new output."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-frozen-following*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--vterm-window-scrolled-away-p)
                       (lambda (_window) nil)))
              (should (null (ai-code-backends-infra--vterm-frozen-windows))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-frozen-windows-freezes-scrolled-away-window ()
  "A window scrolled away from the buffer end is frozen without copy mode."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-frozen-scrolled*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--vterm-window-scrolled-away-p)
                       (lambda (_window) t)))
              (should (equal (ai-code-backends-infra--vterm-frozen-windows)
                             (list (selected-window)))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-render-preserving-view-freezes-scrolled-away-window ()
  "Rendering keeps a scrolled-away viewport stable outside `vterm-copy-mode'."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-scrolled-away-render*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (forward-line 25)
            (set-window-start (selected-window) (point))
            (forward-line 4)
            (set-window-point (selected-window) (point))
            (let ((original-start (window-start))
                  (original-window-point (window-point))
                  (original-point (point)))
              (cl-letf (((symbol-function
                          'ai-code-backends-infra--vterm-window-scrolled-away-p)
                         (lambda (_window) t)))
                (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
                 (lambda ()
                   ;; Mimic vterm recentering the window on the terminal cursor.
                   (goto-char (point-max))
                   (insert "tail\n")
                   (set-window-start (selected-window) (point-max))
                   (set-window-point (selected-window) (point-max)))))
              (should (= (window-start) original-start))
              (should (= (window-point) original-window-point))
              (should (= (point) original-point)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-render-preserving-view-follows-output-at-bottom ()
  "Rendering leaves a window that still shows the buffer end alone."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-following-render*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (set-window-start (selected-window) (point-min))
            (set-window-point (selected-window) (point-min))
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--vterm-window-scrolled-away-p)
                       (lambda (_window) nil)))
              (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
               (lambda ()
                 (goto-char (point-max))
                 (insert "tail\n")
                 (set-window-start (selected-window) (point-max))
                 (set-window-point (selected-window) (point-max)))))
            ;; Nothing was frozen, so the viewport and point follow the output.
            (should (= (window-start) (point-max)))
            (should (= (window-point) (point-max)))
            (should (= (point) (point-max)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-preserve-viewport-on-redraw-freezes-session-buffer ()
  "The redraw advice keeps a scrolled-away session viewport stable."
  (let ((buffer (generate-new-buffer "*testclaude[redraw-freeze]*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (forward-line 25)
            (set-window-start (selected-window) (point))
            (set-window-point (selected-window) (point))
            (let ((original-start (window-start))
                  (redrawn nil))
              (cl-letf (((symbol-function
                          'ai-code-backends-infra--vterm-window-scrolled-away-p)
                         (lambda (_window) t)))
                (ai-code-backends-infra--vterm-preserve-viewport-on-redraw
                 (lambda (redraw-buffer)
                   (setq redrawn redraw-buffer)
                   (goto-char (point-max))
                   (set-window-start (selected-window) (point-max))
                   (set-window-point (selected-window) (point-max)))
                 buffer))
              (should (eq redrawn buffer))
              (should (= (window-start) original-start)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-preserve-viewport-on-redraw-passes-through-other-buffers ()
  "Non-session buffers redraw without viewport preservation."
  (let ((buffer (generate-new-buffer " *ai-code-vterm-plain-redraw*")))
    (unwind-protect
        (let ((redrawn nil)
              (preserved nil))
          (cl-letf (((symbol-function
                      'ai-code-backends-infra--vterm-render-preserving-copy-mode-view)
                     (lambda (render-fn)
                       (setq preserved t)
                       (funcall render-fn))))
            (ai-code-backends-infra--vterm-preserve-viewport-on-redraw
             (lambda (redraw-buffer) (setq redrawn redraw-buffer))
             buffer))
          (should (eq redrawn buffer))
          (should-not preserved))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-preserve-viewport-on-resize-freezes-session-buffer ()
  "The resize advice keeps a scrolled-away session viewport stable.
`vterm--set-size' redraws and recenters synchronously, bypassing
`vterm--delayed-redraw', so a resize must not yank the viewport."
  (let* ((buffer (generate-new-buffer "*testclaude[resize-freeze]*"))
         (process (make-pipe-process :name "ai-code-resize-test"
                                     :buffer buffer :noquery t)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (forward-line 25)
            (set-window-start (selected-window) (point))
            (set-window-point (selected-window) (point))
            (let ((original-start (window-start))
                  result)
              (cl-letf (((symbol-function
                          'ai-code-backends-infra--vterm-window-scrolled-away-p)
                         (lambda (_window) t)))
                (setq result
                      (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                       (lambda (_process _windows)
                         (goto-char (point-max))
                         (set-window-start (selected-window) (point-max))
                         (set-window-point (selected-window) (point-max))
                         '(80 . 24))
                       process (list (selected-window)))))
              (should (equal result '(80 . 24)))
              (should (= (window-start) original-start)))))
      (delete-process process)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-preserve-viewport-on-resize-skips-initial-sync ()
  "The initial post-creation resize should not freeze a new session viewport.
New vterm buffers start at the invoking window's height; shrinking into a
shorter bottom or top side window must let `vterm--set-size' position the
initial viewport cleanly, while subsequent resizes still freeze scrolled-away
windows (issue #662)."
  (let* ((buffer (generate-new-buffer "*testantigravity[initial-resize]*"))
         (process (make-pipe-process :name "ai-code-initial-resize-test"
                                     :buffer buffer :noquery t))
         (window-adjust-process-window-size-function
          (lambda (_process _windows) '(100 . 33))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (setq-local vterm-copy-mode nil)
            (setq-local ai-code-backends-infra--vterm-initial-sync-pending t)
            (dotimes (line 80)
              (insert (format "line %02d\n" line)))
            (goto-char (point-min))
            (set-window-start (selected-window) (point-min))
            (set-window-point (selected-window) (point-max))
            (cl-letf (((symbol-function
                        'ai-code-backends-infra--vterm-window-scrolled-away-p)
                       (lambda (_window) t)))
              ;; Initial sync should let the resize position the viewport.
              (should
               (equal
                (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                 (lambda (_process _windows)
                   (goto-char (point-min))
                   (forward-line 5)
                   (set-window-start (selected-window) (point))
                   (set-window-point (selected-window) (point))
                   '(100 . 33))
                 process (list (selected-window)))
                '(100 . 33)))
              (should-not ai-code-backends-infra--vterm-initial-sync-pending)
              (let ((settled-start (window-start)))
                ;; Subsequent resizes must still freeze a scrolled-away window.
                (setq window-adjust-process-window-size-function
                      (lambda (_process _windows) '(100 . 20)))
                (should
                 (equal
                  (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                   (lambda (_process _windows)
                     (goto-char (point-max))
                     (set-window-start (selected-window) (point-max))
                     (set-window-point (selected-window) (point-max))
                     '(100 . 20))
                   process (list (selected-window)))
                  '(100 . 20)))
                (should (= (window-start) settled-start))))))
      (delete-process process)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-start-cli-session-runs-buffer-init-before-sleep ()
  "`:buffer-init-fn' should run right after terminal creation, before startup delay."
  (let* ((working-dir "/tmp/ai-code-buffer-init/")
         (process-table (make-hash-table :test 'equal))
         (buffer (generate-new-buffer "*antigravity[ai-code-buffer-init]*"))
         (process (make-pipe-process :name "ai-code-buffer-init-test"
                                     :buffer buffer :noquery t))
         (events nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--session-working-directory)
                   (lambda (&optional _prompt-p) working-dir))
                  ((symbol-function 'ai-code-backends-infra--resolve-start-command)
                   (lambda (&rest _args) '(:argv ("agy"))))
                  ((symbol-function 'ai-code-backends-infra--resolve-session-target)
                   (lambda (&rest _args)
                     (list :instance-name "default"
                           :buffer-name (buffer-name buffer)
                           :session-key
                           (cons (test-ai-code-backends-infra--session-dir working-dir)
                                 "default"))))
                  ((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (&rest _args)
                     (push :create events)
                     (cons buffer process)))
                  ((symbol-function 'sleep-for)
                   (lambda (&rest _args) (push :sleep events)))
                  ((symbol-function 'ai-code-backends-infra--finalize-started-session)
                   (lambda (&rest _args) (push :finalize events))))
          (ai-code-backends-infra--start-cli-session
           (list :program "agy"
                 :label "Antigravity"
                 :process-table process-table
                 :session-prefix "antigravity"
                 :buffer-init-fn
                 (lambda (buf)
                   (should (eq buf buffer))
                   (push :buffer-init events)))
           nil)
          (should (equal (nreverse events)
                         '(:create :buffer-init :sleep :finalize))))
      (delete-process process)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-preserve-viewport-on-resize-passes-through-other-buffers ()
  "Non-session buffers resize without viewport preservation."
  (let* ((buffer (generate-new-buffer " *ai-code-vterm-plain-resize*"))
         (process (make-pipe-process :name "ai-code-plain-resize-test"
                                     :buffer buffer :noquery t))
         (preserved nil))
    (unwind-protect
        (cl-letf (((symbol-function
                    'ai-code-backends-infra--vterm-render-preserving-copy-mode-view)
                   (lambda (render-fn)
                     (setq preserved t)
                     (funcall render-fn))))
          (should (equal (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                          (lambda (_process _windows) '(80 . 24))
                          process nil)
                         '(80 . 24)))
          (should-not preserved))
      (delete-process process)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun test-ai-code-backends-infra--vterm-resize-with-size (size applied)
  "Run the vterm resize advice for a session window that wants SIZE.
APPLIED is the window size last applied to the terminal.  Return a list
of whether the terminal was resized, the advice result and the applied
size afterwards."
  (let* ((buffer (generate-new-buffer "*testclaude[resize-jitter]*"))
         (process (make-pipe-process :name "ai-code-resize-jitter-test"
                                     :buffer buffer :noquery t))
         (window-adjust-process-window-size-function
          (lambda (_process _windows) size))
         (resized nil))
    (unwind-protect
        (with-current-buffer buffer
          (setq-local ai-code-backends-infra--vterm-applied-window-size applied)
          (let ((result (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                         (lambda (_process _windows) (setq resized t) size)
                         process nil)))
            (list resized result
                  ai-code-backends-infra--vterm-applied-window-size)))
      (delete-process process)
      (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-vterm-resize-skips-one-row-height-jitter ()
  "A one-row height-only change must not resize the terminal.
Mode-line or echo-area height changes make the window gain or lose one
line; resizing for that sends SIGWINCH and the CLI repaints its screen."
  (let ((ai-code-backends-infra-prevent-reflow-glitch t))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(80 . 58) '(80 . 59))
                   '(nil nil (80 . 59))))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(80 . 60) '(80 . 59))
                   '(nil nil (80 . 59))))))

(ert-deftest test-ai-code-backends-infra-vterm-resize-applies-real-resizes ()
  "Width changes, multi-row height changes and first sizes still resize."
  (let ((ai-code-backends-infra-prevent-reflow-glitch t))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(80 . 50) '(80 . 59))
                   '(t (80 . 50) (80 . 50))))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(100 . 58) '(80 . 59))
                   '(t (100 . 58) (100 . 58))))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(80 . 58) nil)
                   '(t (80 . 58) (80 . 58))))))

(ert-deftest test-ai-code-backends-infra-vterm-resize-applies-tab-line-height-change ()
  "One-row height changes caused by tab-line visibility changes must resize vterm."
  (let* ((buffer (generate-new-buffer "*testclaude[resize-tab-line]*"))
         (process (make-pipe-process :name "ai-code-resize-tab-line-test"
                                     :buffer buffer :noquery t))
         (ai-code-backends-infra-prevent-reflow-glitch t)
         (wanted '(80 . 20))
         (window-adjust-process-window-size-function
          (lambda (_process _windows) wanted))
         (resizes nil))
    (unwind-protect
        (with-current-buffer buffer
          ;; Initial sync without tab-line (20 rows).
          (setq-local tab-line-mode nil)
          (should (equal (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                          (lambda (_process _windows) (push wanted resizes) wanted)
                          process nil)
                         '(80 . 20)))
          ;; Enabling tab-line reduces height by 1 row: must resize.
          (setq-local tab-line-mode t)
          (setq wanted '(80 . 19))
          (should (equal (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                          (lambda (_process _windows) (push wanted resizes) wanted)
                          process nil)
                         '(80 . 19)))
          ;; Transient 1-row jitter while tab-line stays on is still suppressed.
          (setq wanted '(80 . 18))
          (should-not (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                       (lambda (_process _windows) (push wanted resizes) wanted)
                       process nil))
          ;; Disabling tab-line restores height by 1 row: must resize.
          (setq-local tab-line-mode nil)
          (setq wanted '(80 . 20))
          (should (equal (ai-code-backends-infra--vterm-preserve-viewport-on-resize
                          (lambda (_process _windows) (push wanted resizes) wanted)
                          process nil)
                         '(80 . 20)))
          (should (equal (nreverse resizes)
                         '((80 . 20) (80 . 19) (80 . 20)))))
      (delete-process process)
      (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-vterm-resize-applies-jitter-without-glitch-prevention ()
  "Disabling reflow glitch prevention resizes for every height change."
  (let ((ai-code-backends-infra-prevent-reflow-glitch nil))
    (should (equal (test-ai-code-backends-infra--vterm-resize-with-size
                    '(80 . 58) '(80 . 59))
                   '(t (80 . 58) (80 . 58))))))

(ert-deftest test-ai-code-backends-infra-configure-vterm-buffer-installs-resize-viewport-advice ()
  "Configuring a vterm buffer should wrap vterm's terminal resize."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (let ((ai-code-backends-infra--vterm-advices-installed nil)
          (installed nil))
      (cl-letf (((symbol-function 'advice-add)
                 (lambda (symbol _how function &rest _args)
                   (push (cons symbol function) installed))))
        (ai-code-backends-infra--configure-vterm-buffer))
      (should (member (cons 'vterm--window-adjust-process-window-size
                            #'ai-code-backends-infra--vterm-preserve-viewport-on-resize)
                      installed)))))

(ert-deftest test-ai-code-backends-infra-configure-vterm-buffer-installs-redraw-viewport-advice ()
  "Configuring a vterm buffer should wrap vterm's delayed redraw."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (let ((ai-code-backends-infra--vterm-advices-installed nil)
          (installed nil))
      (cl-letf (((symbol-function 'advice-add)
                 (lambda (symbol _how function &rest _args)
                   (push (cons symbol function) installed))))
        (ai-code-backends-infra--configure-vterm-buffer))
      (should (member (cons 'vterm--delayed-redraw
                            #'ai-code-backends-infra--vterm-preserve-viewport-on-redraw)
                      installed)))))

(ert-deftest test-ai-code-backends-infra-configure-vterm-buffer-installs-safe-copy-mode-exit ()
  "Configuring a vterm buffer should guard copy-mode exit and cursor reset (#637)."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
    (let ((ai-code-backends-infra--vterm-advices-installed nil)
          (installed nil))
      (cl-letf (((symbol-function 'advice-add)
                 (lambda (symbol _how function &rest _args)
                   (push (cons symbol function) installed))))
        (ai-code-backends-infra--configure-vterm-buffer))
      (should (member (cons 'vterm--exit-copy-mode
                            #'ai-code-backends-infra--vterm-safe-exit-copy-mode)
                      installed))
      (should (member (cons 'vterm-reset-cursor-point
                            #'ai-code-backends-infra--vterm-safe-reset-cursor-point)
                      installed)))))

(ert-deftest test-ai-code-backends-infra-vterm-resize-flushes-pending-redraw ()
  "Resizing a session buffer flushes pending delayed redraws before set-size.
Flushing drains pending scrollback rows before `vterm--set-size' so
growing height cannot desynchronize vterm's line count (#637)."
  (let* ((buffer (generate-new-buffer "*testclaude[resize-flush]*"))
         (process (make-pipe-process :name "ai-code-resize-flush-test"
                                     :buffer buffer :noquery t))
         (window-adjust-process-window-size-function
          (lambda (_process _windows) '(80 . 40)))
         (events nil))
    (unwind-protect
        (with-current-buffer buffer
          (setq-local vterm-copy-mode nil)
          (setq-local vterm--redraw-timer 'mock-redraw-timer)
          (cl-letf (((symbol-function 'cancel-timer)
                     (lambda (timer) (push (list :cancel timer) events)))
                    ((symbol-function 'vterm--delayed-redraw)
                     (lambda (buf) (push (list :redraw buf) events))))
            (ai-code-backends-infra--vterm-preserve-viewport-on-resize
             (lambda (_process _windows)
               (push :resize events)
               '(80 . 40))
             process nil)
            (should (null vterm--redraw-timer))
            (should (equal (nreverse events)
                           (list (list :cancel 'mock-redraw-timer)
                                 (list :redraw buffer)
                                 :resize))))
          ;; Copy mode must not flush redraws during resize checks.
          (setq events nil
                vterm-copy-mode t
                vterm--redraw-timer 'copy-mode-timer)
          (cl-letf (((symbol-function 'cancel-timer)
                     (lambda (timer) (push (list :cancel timer) events)))
                    ((symbol-function 'vterm--delayed-redraw)
                     (lambda (buf) (push (list :redraw buf) events))))
            (ai-code-backends-infra--vterm-preserve-viewport-on-resize
             (lambda (_process _windows)
               (push :resize events)
               nil)
             process nil)
            (should (eq vterm--redraw-timer 'copy-mode-timer))
            (should (equal events '(:resize)))))
      (delete-process process)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-render-queued-output-skips-dead-process ()
  "Queued output should be dropped when the buffer has no live process."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--vterm-render-queue "queued-output")
    (setq-local ai-code-backends-infra--vterm-render-timer 'mock-timer)
    (let ((orig-called nil))
      (cl-letf (((symbol-function 'get-buffer-process)
                 (lambda (_buf) nil)))
        (ai-code-backends-infra--vterm-render-queued-output
         (lambda (process _input)
           (setq orig-called t)
           (unless (process-live-p process)
             (error "Missing live process")))
         (current-buffer))
        (should-not orig-called)
        (should (null ai-code-backends-infra--vterm-render-queue))
        (should (null ai-code-backends-infra--vterm-render-timer))))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-timer-renders-in-copy-mode ()
  "Render timer should flush queued redraws while `vterm-copy-mode' is active."
  (with-temp-buffer
    (rename-buffer "*testclaude[test-dir2]*" t)
    (insert "before")
    (goto-char (point-min))
    (setq-local ai-code-backends-infra--vterm-render-queue nil)
    (setq-local ai-code-backends-infra--vterm-render-timer nil)
    (setq-local vterm-copy-mode t)
    (let* ((original-point (point))
           (rendered nil)
           (orig-fun (lambda (_process input)
                       ;; Mimic vterm rendering moving point to the live terminal end.
                       (goto-char (point-max))
                       (insert input)
                       (push input rendered)))
           (mock-process 'mock-proc)
           (captured-timer-fn nil))
      (cl-letf (((symbol-function 'process-buffer)
                 (lambda (_proc) (current-buffer)))
                ((symbol-function 'get-buffer-process)
                 (lambda (_buf) mock-process))
                ((symbol-function 'process-live-p)
                 (lambda (process) (eq process mock-process)))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat fn &rest args)
                   (setq captured-timer-fn (cons fn args))
                   'mock-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--vterm-smart-renderer
         orig-fun mock-process "\r\rqueued-data")
        (when captured-timer-fn
          (apply (car captured-timer-fn) (cdr captured-timer-fn)))
        (should (equal rendered '("\r\rqueued-data")))
        (should (equal (buffer-string) "before\r\rqueued-data"))
        (should (= (point) original-point))
        (should (null ai-code-backends-infra--vterm-render-timer))
        (should-not ai-code-backends-infra--vterm-render-queue)))))

(ert-deftest test-ai-code-backends-infra-vterm-flush-on-copy-mode-exit ()
  "Pending render queue, timer, and sync state are flushed on copy-mode exit."
  (with-temp-buffer
    (rename-buffer "*testclaude[test-dir3]*" t)
    (setq-local ai-code-backends-infra--vterm-render-queue "queued-output")
    (setq-local ai-code-backends-infra--vterm-render-timer 'mock-timer)
    (setq-local ai-code-backends-infra--vterm-sync-output-open t)
    (setq-local vterm-copy-mode nil)   ; copy mode is now OFF (just exited)
    (let* ((ai-code-backends-infra-vterm-anti-flicker t)
           (flushed-data nil)
           (anti-flicker-during-flush :unset)
           (cancelled-timer nil)
           (mock-process 'mock-proc))
      (cl-letf (((symbol-function 'get-buffer-process)
                 (lambda (_buf) mock-process))
                ((symbol-function 'process-live-p)
                 (lambda (proc) (eq proc mock-process)))
                ((symbol-function 'cancel-timer)
                 (lambda (timer) (setq cancelled-timer timer)))
                ((symbol-function 'vterm--filter)
                 (lambda (_proc data)
                   (setq flushed-data data
                         anti-flicker-during-flush
                         ai-code-backends-infra-vterm-anti-flicker))))
        (ai-code-backends-infra--vterm-flush-on-copy-mode-exit)
        ;; Queue, timer, and DEC 2026 state should all be cleared.
        (should (equal flushed-data "queued-output"))
        (should-not anti-flicker-during-flush)
        (should (eq cancelled-timer 'mock-timer))
        (should (null ai-code-backends-infra--vterm-render-queue))
        (should (null ai-code-backends-infra--vterm-render-timer))
        (should-not ai-code-backends-infra--vterm-sync-output-open)))))

(ert-deftest test-ai-code-backends-infra-vterm-flush-on-copy-mode-exit-noop-when-active ()
  "Flush function does nothing when vterm-copy-mode is still active."
  (with-temp-buffer
    (setq-local ai-code-backends-infra--vterm-render-queue "queued-output")
    (setq-local vterm-copy-mode t)   ; copy mode is still ON
    (let* ((flush-called nil))
      (cl-letf (((symbol-function 'vterm--filter)
                 (lambda (&rest _args) (setq flush-called t))))
        (ai-code-backends-infra--vterm-flush-on-copy-mode-exit)
        ;; Still in copy mode: flush should be a no-op.
        (should-not flush-called)
        (should (equal ai-code-backends-infra--vterm-render-queue "queued-output"))))))

(ert-deftest test-ai-code-backends-infra-vterm-exit-copy-mode-recovers-from-reset-error ()
  "A failed cursor reset on copy-mode exit still restores keymap and output.
Regression test for issue #637."
  (with-temp-buffer
    (rename-buffer "*claude[test-637]*" t)
    (let ((vterm-mode-map (make-sparse-keymap))
          (send-start-called nil))
      (insert "terminal output")
      (goto-char (point-min))
      (use-local-map nil)
      (cl-letf (((symbol-function 'vterm-send-start)
                 (lambda () (setq send-start-called t)))
                ((symbol-function 'message) #'ignore))
        ;; Mimic `vterm--exit-copy-mode': reset point, then restore keymap.
        (ai-code-backends-infra--vterm-safe-exit-copy-mode
         (lambda ()
           (signal 'end-of-buffer nil)
           (use-local-map vterm-mode-map)
           (vterm-send-start))))
      (should (eq (current-local-map) vterm-mode-map))
      (should send-start-called)
      (should (= (point) (point-max))))))

(ert-deftest test-ai-code-backends-infra-vterm-exit-copy-mode-passthrough ()
  "Copy-mode exit runs untouched when the cursor reset succeeds."
  (with-temp-buffer
    (rename-buffer "*claude[test-637-ok]*" t)
    (let ((calls 0))
      (ai-code-backends-infra--vterm-safe-exit-copy-mode
       (lambda () (setq calls (1+ calls))))
      (should (= calls 1)))))

(ert-deftest test-ai-code-backends-infra-vterm-exit-copy-mode-handles-send-start-error ()
  "Recovery stays intact when `vterm-send-start' also errors, avoiding the trailing newline."
  (with-temp-buffer
    (rename-buffer "*claude[test-637-start-err]*" t)
    (let ((vterm-mode-map (make-sparse-keymap))
          (logged nil))
      (insert "row 0\nrow 1\n")
      (goto-char (point-min))
      (use-local-map nil)
      (cl-letf (((symbol-function 'vterm-send-start)
                 (lambda () (signal 'end-of-buffer nil)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq logged (apply #'format fmt args)))))
        (ai-code-backends-infra--vterm-safe-exit-copy-mode
         (lambda () (signal 'end-of-buffer nil))))
      (should (eq (current-local-map) vterm-mode-map))
      (should (= (point) (1- (point-max))))
      (should (string-match-p "vterm-send-start" logged)))))

(ert-deftest test-ai-code-backends-infra-vterm-exit-copy-mode-preserves-send-start-point-and-flushes ()
  "Copy-mode exit flushes redraws first and keeps any point set by `vterm-send-start'."
  (with-temp-buffer
    (rename-buffer "*claude[test-637-order]*" t)
    (let ((vterm-mode-map (make-sparse-keymap))
          (events nil))
      (insert "row 0\nrow 1\n")
      (goto-char (point-min))
      (use-local-map nil)
      (setq-local vterm--redraw-timer 'exit-redraw-timer)
      (setq-local vterm-copy-mode-remove-fake-newlines nil)
      (cl-letf (((symbol-function 'cancel-timer)
                 (lambda (timer) (push (list :cancel timer) events)))
                ((symbol-function 'vterm--delayed-redraw)
                 (lambda (buf) (push (list :redraw buf) events)))
                ((symbol-function 'vterm-send-start)
                 (lambda ()
                   (push (list :send-start (point)) events)
                   ;; Mimic synchronous redraw placing point at the prompt.
                   (goto-char 4)))
                ((symbol-function 'message) #'ignore))
        (ai-code-backends-infra--vterm-safe-exit-copy-mode
         (lambda ()
           (push :orig events)
           (signal 'end-of-buffer nil))))
      (should (eq (current-local-map) vterm-mode-map))
      (should (= (point) 4))
      (should (equal (nreverse events)
                     (list (list :cancel 'exit-redraw-timer)
                           (list :redraw (current-buffer))
                           :orig
                           (list :send-start (1- (point-max))))))
      ;; When fake newlines were removed, do not flush before `orig-fun'.
      (setq events nil
            vterm--redraw-timer 'fake-newline-timer
            vterm-copy-mode-remove-fake-newlines t)
      (cl-letf (((symbol-function 'cancel-timer)
                 (lambda (timer) (push (list :cancel timer) events)))
                ((symbol-function 'vterm--delayed-redraw)
                 (lambda (buf) (push (list :redraw buf) events))))
        (ai-code-backends-infra--vterm-safe-exit-copy-mode
         (lambda () (push :orig events))))
      (should (eq vterm--redraw-timer 'fake-newline-timer))
      (should (equal events '(:orig))))))

(ert-deftest test-ai-code-backends-infra-vterm-safe-reset-cursor-point-recovers ()
  "Session cursor resets recover from `end-of-buffer' and return an integer point."
  (with-temp-buffer
    (rename-buffer "*claude[test-637-reset]*" t)
    (insert "row 0\nrow 1\n")
    (goto-char (point-min))
    (let ((result (ai-code-backends-infra--vterm-safe-reset-cursor-point
                   (lambda () (signal 'end-of-buffer nil)))))
      (should (integerp result))
      (should (= result (1- (point-max))))
      (should (= (point) result))))
  ;; Plain vterm buffers are left untouched.
  (with-temp-buffer
    (rename-buffer " *plain-vterm-reset*" t)
    (should-error
     (ai-code-backends-infra--vterm-safe-reset-cursor-point
      (lambda () (signal 'end-of-buffer nil)))
     :type 'end-of-buffer)))

(ert-deftest test-ai-code-backends-infra-vterm-safe-reset-cursor-point-flushes-and-retries ()
  "Cursor reset flushes a pending redraw and retries once before falling back."
  (with-temp-buffer
    (rename-buffer "*claude[test-637-retry]*" t)
    (insert "row 0\n")
    (setq-local vterm--redraw-timer 'retry-redraw-timer)
    (setq-local vterm-copy-mode nil)
    (let ((attempts 0)
          (redrawn nil))
      (cl-letf (((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'vterm--delayed-redraw)
                 (lambda (_buf)
                   (setq redrawn t)
                   (save-excursion
                     (goto-char (point-max))
                     (insert "prompt> \n")))))
        (let ((result (ai-code-backends-infra--vterm-safe-reset-cursor-point
                       (lambda ()
                         (setq attempts (1+ attempts))
                         (if (= attempts 1)
                             (signal 'end-of-buffer nil)
                           (goto-char 14)
                           (point))))))
          (should redrawn)
          (should (= attempts 2))
          (should (= result 14))
          (should (= (point) 14))))
      ;; If the retry still overshoots, fall back safely instead of signalling.
      (setq attempts 0
            redrawn nil
            vterm--redraw-timer 'retry-still-fails-timer)
      (cl-letf (((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'vterm--delayed-redraw)
                 (lambda (_buf) (setq redrawn t))))
        (let ((result (ai-code-backends-infra--vterm-safe-reset-cursor-point
                       (lambda ()
                         (setq attempts (1+ attempts))
                         (signal 'end-of-buffer nil)))))
          (should redrawn)
          (should (= attempts 2))
          (should (= result (1- (point-max))))
          (should (= (point) (1- (point-max)))))))))

(ert-deftest test-ai-code-backends-infra-finalize-started-session-configures-and-displays ()
  "Successful startup finalization should wire buffer state and UI updates."
  (let* ((working-dir "/tmp/ai-code-finalize-start/")
         (prefix "codex")
         (buffer-name "*codex[finalize-start]*")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (sentinel nil)
         (post-start-args nil)
         (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'set-process-sentinel)
                   (lambda (_process fn)
                     (setq sentinel fn)
                     (push :sentinel calls)))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (target-buffer escape-fn multiline-input-sequence)
                     (push (list :configure target-buffer escape-fn multiline-input-sequence) calls)))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (target-prefix directory target-buffer)
                     (push (list :remember target-prefix directory target-buffer) calls)))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (target-buffer)
                     (push (list :display target-buffer) calls)
                     nil)))
          (ai-code-backends-infra--finalize-started-session
           buffer
           process
           working-dir
           buffer-name
           (make-hash-table :test 'equal)
           "default"
           prefix
           'mock-escape
           'mock-cleanup
           "\\\r\n"
           (lambda (created-buffer created-process created-instance)
             (setq post-start-args
                   (list created-buffer created-process created-instance))
             (push :post-start calls)))
          (should sentinel)
          (should (equal post-start-args (list buffer process "default")))
          (should (equal (nreverse calls)
                         (list :sentinel
                               (list :configure buffer 'mock-escape "\\\r\n")
                               :post-start
                               (list :remember prefix working-dir buffer)
                               (list :display buffer)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-finalize-started-session-syncs-session-registry ()
  "Successful startup finalization should register the session in shared state."
  (let* ((working-dir "/tmp/ai-code-finalize-start/")
         (prefix "codex")
         (buffer-name "*codex[finalize-start-sync]*")
         (task-file "/tmp/ai-code-finalize-start/.ai.code.files/task.org")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (sync-call nil))
    (unwind-protect
        (cl-letf (((symbol-function 'set-process-sentinel)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--sync-session-registry)
                   (lambda (target-buffer directory target-prefix &optional target-task-file)
                     (setq sync-call
                           (list target-buffer directory target-prefix target-task-file))))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--finalize-started-session
           buffer
           process
           working-dir
           buffer-name
           (make-hash-table :test 'equal)
           "default"
           prefix
           nil
           nil
           nil
           nil
           task-file)
          (should (equal sync-call
                         (list buffer working-dir prefix task-file))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-finalize-started-session-kill-buffer-hook-unregisters ()
  "Successful startup finalization should unregister sessions when buffers die."
  (let* ((working-dir "/tmp/ai-code-finalize-kill-hook/")
         (prefix "codex")
         (buffer-name "*codex[finalize-kill-hook]*")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (unregistered nil))
    (cl-letf (((symbol-function 'set-process-sentinel)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-backends-infra--sync-session-registry)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
               (lambda (&rest _args) nil))
              ((symbol-function 'ai-code-session-unregister)
               (lambda (target)
                 (setq unregistered target))))
      (ai-code-backends-infra--finalize-started-session
       buffer
       process
       working-dir
       buffer-name
       (make-hash-table :test 'equal)
       "default"
       prefix
       nil
       nil
       nil
       nil)
      (kill-buffer buffer)
      (should (eq unregistered buffer)))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(ert-deftest test-ai-code-backends-infra-finalize-started-session-chains-ghostel-sentinel ()
  "Successful startup finalization should run Ghostel's native sentinel first."
  (let* ((working-dir "/tmp/ai-code-finalize-ghostel-sentinel/")
         (prefix "claude")
         (buffer-name "*claude[finalize-ghostel-sentinel]*")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (process-table (make-hash-table :test 'equal))
         (installed-sentinel nil)
         (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'process-get)
                   (lambda (_process prop)
                     (and (eq prop 'ai-code-backends-infra--ghostel-sentinel)
                          (lambda (proc event)
                            (push (list :ghostel proc event) calls)))))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (_process fn)
                     (setq installed-sentinel fn)))
                  ((symbol-function 'ai-code-backends-infra--cleanup-session)
                   (lambda (&rest _args)
                     (push :cleanup calls)))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--finalize-started-session
           buffer
           process
           working-dir
           buffer-name
           process-table
           "default"
           prefix
           nil
           nil
           nil
           nil)
          (should installed-sentinel)
          (funcall installed-sentinel process "finished\n")
          (should (equal (nreverse calls)
                         (list (list :ghostel process "finished\n")
                               :cleanup))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-finalize-started-session-uses-ghostel-child-exit-status ()
  "Cleanup should see the Ghostel native child exit status, not the pipe event.
The native PTY event pipe always closes with \"finished\", so a CLI that
exits with an error must still be reported as abnormal to keep its buffer."
  (let* ((buffer-name "*pi[finalize-ghostel-exit-status]*")
         (buffer (get-buffer-create buffer-name))
         (process 'mock-process)
         (installed-sentinel nil)
         (cleanup-event nil))
    (unwind-protect
        (cl-letf (((symbol-function 'process-get)
                   (lambda (_process prop)
                     (and (eq prop 'ghostel--exit-status) 1)))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (_process fn)
                     (setq installed-sentinel fn)))
                  ((symbol-function 'ai-code-backends-infra--cleanup-session)
                   (lambda (&rest args)
                     (setq cleanup-event (nth 5 args))))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--finalize-started-session
           buffer
           process
           "/tmp/ai-code-finalize-ghostel-exit-status/"
           buffer-name
           (make-hash-table :test 'equal)
           "default"
           "pi"
           nil
           nil
           nil
           nil)
          (funcall installed-sentinel process "finished\n")
          (should (equal cleanup-event "exited abnormally with code 1\n")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-handle-session-start-failure-shows-live-buffer ()
  "Startup failure should preserve and show a live buffer with an error message."
  (let* ((session-key '("/tmp/ai-code-start-failure/" . "default"))
         (process-table (make-hash-table :test 'equal))
         (buffer (get-buffer-create "*ai-code-start-failure*"))
         (calls nil))
    (unwind-protect
        (progn
          (puthash session-key 'mock-process process-table)
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (target-buffer &rest _args)
                       (push (list :pop target-buffer) calls)
                       nil))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) calls)
                       nil)))
            (ai-code-backends-infra--handle-session-start-failure
             buffer
             session-key
             process-table)
            (should-not (gethash session-key process-table))
            (setq calls (nreverse calls))
            (should (equal (car calls) (list :pop buffer)))
            (should (string-prefix-p "CLI failed to start [backend=unknown"
                                     (cadr calls)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-new-session-cleans-failed-launch ()
  "An immediately failed CLI launch should release its prepared resources."
  (let* ((working-dir "/tmp/ai-code-failed-launch-cleanup/")
         (buffer-name "*ai-code-failed-launch-cleanup*")
         (buffer (get-buffer-create buffer-name))
         (process-table (make-hash-table :test 'equal))
         (cleanup-count 0)
         (failure-count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-backends-infra--create-terminal-session)
                   (lambda (&rest _args)
                     (cons buffer 'failed-process)))
                  ((symbol-function 'sleep-for) #'ignore)
                  ((symbol-function 'process-live-p) (lambda (_process) nil))
                  ((symbol-function 'ai-code-backends-infra--handle-session-start-failure)
                   (lambda (&rest _args)
                     (cl-incf failure-count))))
          (ai-code-backends-infra--create-new-session
           buffer-name working-dir '("agy") nil
           'session-key process-table "default" "antigravity"
           nil (lambda () (cl-incf cleanup-count)) nil nil nil buffer)
          (should (= 1 failure-count))
          (should (= 1 cleanup-count)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-create-new-session-cleans-create-error ()
  "A terminal creation error should release its prepared launch resources."
  (let ((cleanup-count 0))
    (cl-letf (((symbol-function 'ai-code-backends-infra--create-terminal-session)
               (lambda (&rest _args)
                 (error "Terminal creation failed"))))
      (should-error
       (ai-code-backends-infra--create-new-session
        "*ai-code-create-error*" "/tmp/ai-code-create-error/" '("agy") nil
        'session-key (make-hash-table :test 'equal) "default" "antigravity"
        nil (lambda () (cl-incf cleanup-count)) nil nil nil (current-buffer))
       :type 'error)
      (should (= 1 cleanup-count)))))

(ert-deftest test-ai-code-backends-infra-configure-session-buffer-does-not-bind-manual-navigation ()
  "Configuring a session buffer should not add a manual `C-c g' navigation feature."
  (let ((buffer (generate-new-buffer "*ai-code-session-config*")))
    (unwind-protect
        (cl-letf (((symbol-function 'ai-code-session-link--linkify-session-region)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--configure-session-buffer buffer)
          (with-current-buffer buffer
            (should-not (key-binding (kbd "C-c g")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-queues-on-carriage-return ()
  "Incoming vterm data is queued when it contains multiple carriage returns."
  (with-temp-buffer
    (rename-buffer "*testgemini[test-dir]*" t)
    (setq-local ai-code-backends-infra--vterm-render-queue nil)
    (setq-local ai-code-backends-infra--vterm-render-timer nil)
    (setq-local vterm-copy-mode nil)
    (let* ((rendered nil)
           (orig-fun (lambda (_process input) (push input rendered)))
           (mock-process 'mock-proc))
      (cl-letf (((symbol-function 'process-buffer)
                 (lambda (_proc) (current-buffer)))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _args) 'mock-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (&rest _args) nil)))
        ;; Send input with multiple \r (common in TUI progress bars/updates).
        (ai-code-backends-infra--vterm-smart-renderer
         orig-fun mock-process "Loading... 10%\rLoading... 20%\r")
        ;; It should NOT be rendered immediately.
        (should (null rendered))
        ;; It should be in the queue.
        (should (equal ai-code-backends-infra--vterm-render-queue "Loading... 10%\rLoading... 20%\r"))))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-allows-crlf-pass-through ()
  "Simple CRLF output should render immediately instead of being queued."
  (with-temp-buffer
    (rename-buffer "*testgemini[test-crlf]*" t)
    (setq-local ai-code-backends-infra--vterm-render-queue nil)
    (setq-local ai-code-backends-infra--vterm-render-timer nil)
    (setq-local vterm-copy-mode nil)
    (let* ((rendered nil)
           (timer-scheduled nil)
           (orig-fun (lambda (_process input) (push input rendered)))
           (mock-process 'mock-proc))
      (cl-letf (((symbol-function 'process-buffer)
                 (lambda (_proc) (current-buffer)))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _args)
                   (setq timer-scheduled t)
                   'mock-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (&rest _args) nil)))
        (ai-code-backends-infra--vterm-smart-renderer
         orig-fun mock-process "hello\r\n")
        (should (equal rendered '("hello\r\n")))
        (should-not timer-scheduled)
        (should-not ai-code-backends-infra--vterm-render-queue)
        (should-not ai-code-backends-infra--vterm-render-timer)))))

(defmacro test-ai-code-backends-infra--with-vterm-sync-renderer (&rest body)
  "Run BODY in a fake vterm session buffer with timers recorded.
BODY can use `rendered' (rendered chunks, newest first), `timers'
\(delays passed to `run-at-time', newest first), `cancelled' (count of
cancelled timers), `orig-fun' and `mock-process'."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (rename-buffer "*claude[test-sync-frame]*" t)
     (setq-local ai-code-backends-infra--vterm-render-queue nil)
     (setq-local ai-code-backends-infra--vterm-render-timer nil)
     (setq-local ai-code-backends-infra--vterm-sync-output-open nil)
     (setq-local vterm-copy-mode nil)
     (let* ((rendered nil)
            (timers nil)
            (cancelled 0)
            (orig-fun (lambda (_process input) (push input rendered)))
            (mock-process 'mock-proc))
       (cl-letf (((symbol-function 'process-buffer)
                  (lambda (_proc) (current-buffer)))
                 ((symbol-function 'get-buffer-process)
                  (lambda (_buffer) mock-process))
                 ((symbol-function 'process-live-p)
                  (lambda (_proc) t))
                 ((symbol-function 'run-at-time)
                  (lambda (delay &rest _args)
                    (push delay timers)
                    'mock-timer))
                 ((symbol-function 'cancel-timer)
                  (lambda (&rest _args) (cl-incf cancelled))))
         ,@body))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-renders-complete-sync-frame ()
  "A complete DEC 2026 frame renders at once instead of being batched.
The frame is already whole, so batching would only delay keystroke echo."
  (test-ai-code-backends-infra--with-vterm-sync-renderer
    (let ((frame "\e[?2026h\e[1;1Hprompt> ab\e[K\e[?2026l"))
      (ai-code-backends-infra--vterm-smart-renderer orig-fun mock-process frame)
      (should (equal rendered (list frame)))
      (should-not timers)
      (should-not ai-code-backends-infra--vterm-render-queue)
      (should-not ai-code-backends-infra--vterm-sync-output-open))))

(ert-deftest test-ai-code-backends-infra-vterm-smart-renderer-holds-split-sync-frame ()
  "A DEC 2026 frame split across chunks renders in one piece (issue #636).
libvterm does not hold synchronized frames, so rendering the first chunk
alone would show half a repaint."
  (test-ai-code-backends-infra--with-vterm-sync-renderer
    (let ((head "\e[?2026h\e[1;1Hprompt> a")
          (tail "b\e[K\e[?2026l"))
      (ai-code-backends-infra--vterm-smart-renderer orig-fun mock-process head)
      (should-not rendered)
      (should (equal ai-code-backends-infra--vterm-render-queue head))
      (should ai-code-backends-infra--vterm-sync-output-open)
      (should (equal timers
                     (list ai-code-backends-infra--vterm-sync-frame-timeout)))
      (ai-code-backends-infra--vterm-smart-renderer orig-fun mock-process tail)
      (should (equal rendered (list (concat head tail))))
      (should (= 1 cancelled))
      (should-not ai-code-backends-infra--vterm-render-queue)
      (should-not ai-code-backends-infra--vterm-render-timer)
      (should-not ai-code-backends-infra--vterm-sync-output-open))))

(ert-deftest test-ai-code-backends-infra-vterm-render-queued-output-closes-stale-sync-frame ()
  "The hold timeout renders an unterminated frame and forgets it.
Otherwise a lost end marker would keep batching every later chunk."
  (test-ai-code-backends-infra--with-vterm-sync-renderer
    (let ((head "\e[?2026h\e[1;1Hprompt> a"))
      (ai-code-backends-infra--vterm-smart-renderer orig-fun mock-process head)
      (ai-code-backends-infra--vterm-render-queued-output
       orig-fun (current-buffer))
      (should (equal rendered (list head)))
      (should-not ai-code-backends-infra--vterm-sync-output-open))))

(ert-deftest test-ai-code-backends-infra-default-instance-name-prefers-branch ()
  "Default instance name should prefer current git branch."
  (with-temp-buffer
    (setq-local major-mode 'ai-code-prompt-mode)
    (setq-local buffer-file-name "/tmp/test.ai.code.prompt.org")
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "feat/login-page")))
      (should (equal (ai-code-backends-infra--default-instance-name)
                     "feat/login-page")))))

(ert-deftest test-ai-code-backends-infra-default-instance-name-nil-when-branch-taken ()
  "Default instance name should be nil when the branch is already in use."
  (with-temp-buffer
    (setq-local major-mode 'ai-code-prompt-mode)
    (setq-local buffer-file-name "/tmp/test.ai.code.prompt.org")
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "feat/login-page")))
      (should-not (ai-code-backends-infra--default-instance-name
                   '("feat/login-page"))))))

(ert-deftest test-ai-code-backends-infra-default-instance-name-nil-without-branch ()
  "Default instance name should be nil when branch is unavailable."
  (with-temp-buffer
    (setq-local major-mode 'ai-code-prompt-mode)
    (setq-local buffer-file-name "/tmp/test.ai.code.prompt.org")
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () nil)))
      (should-not (ai-code-backends-infra--default-instance-name)))))

(ert-deftest test-ai-code-backends-infra-default-instance-name-uses-branch-outside-prompt-mode ()
  "Default instance name should use the branch outside prompt mode."
  (with-temp-buffer
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "main")))
      (should (equal (ai-code-backends-infra--default-instance-name)
                     "main")))))

(ert-deftest test-ai-code-backends-infra-default-instance-name-sanitizes-branch ()
  "Default instance name should sanitize branch delimiters."
  (with-temp-buffer
    (cl-letf (((symbol-function 'magit-get-current-branch)
               (lambda () "main]work")))
      (should (equal (ai-code-backends-infra--default-instance-name)
                     "main-work")))))

;;; --- session-working-directory delegation tests ---

(ert-deftest test-ai-code-backends-infra-session-working-directory-falls-back-to-git-root ()
  "Session working directory should fall back to git root when project.el fails."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) nil))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/git/repo/")))
      (should (equal (ai-code-backends-infra--session-working-directory)
                     "/git/repo/")))))

(ert-deftest test-ai-code-backends-infra-session-working-directory-prefers-git-root ()
  "Session working directory should prefer the Git worktree root."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir)
                 '(vc Git "/projects/myapp/")))
              ((symbol-function 'project-root)
               (lambda (_project) "/projects/myapp/"))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/git/other/")))
      (should (equal (ai-code-backends-infra--session-working-directory)
                     (file-name-as-directory
                      (file-truename "/git/other/")))))))

(ert-deftest test-ai-code-backends-infra-session-working-directory-uses-project-outside-git ()
  "Session working directory should use project.el outside Git."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir)
                 '(transient . "/projects/myapp/")))
              ((symbol-function 'project-root)
               (lambda (_project) "/projects/myapp/"))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) nil)))
      (should (equal (ai-code-backends-infra--session-working-directory)
                     "/projects/myapp/")))))

;;; --- terminal-dispatch tests ---

(ert-deftest test-ai-code-backends-infra-terminal-dispatch-routes-to-backend ()
  "Dispatch should construct and call the correct backend function."
  (let ((called-with nil))
    (cl-letf (((symbol-function 'ai-code-backends-infra--current-terminal-backend)
               (lambda () 'vterm))
              ((symbol-function 'ai-code-backends-infra-vterm-send-string)
               (lambda (s) (setq called-with s) t)))
      (ai-code-backends-infra--terminal-dispatch "send-string" "hello")
      (should (equal called-with "hello")))))

(ert-deftest test-ai-code-backends-infra-terminal-dispatch-routes-eat ()
  "Dispatch should route to eat backend."
  (let ((called nil))
    (cl-letf (((symbol-function 'ai-code-backends-infra--current-terminal-backend)
               (lambda () 'eat))
              ((symbol-function 'ai-code-backends-infra-eat-send-escape)
               (lambda () (setq called t))))
      (ai-code-backends-infra--terminal-dispatch "send-escape")
      (should called))))

(ert-deftest test-ai-code-backends-infra-terminal-dispatch-routes-ghostel ()
  "Dispatch should route to ghostel backend."
  (let ((called nil))
    (cl-letf (((symbol-function 'ai-code-backends-infra--current-terminal-backend)
               (lambda () 'ghostel))
              ((symbol-function 'ai-code-backends-infra-ghostel-send-return)
               (lambda () (setq called t))))
      (ai-code-backends-infra--terminal-dispatch "send-return")
      (should called))))

(ert-deftest test-ai-code-backends-infra-terminal-dispatch-errors-on-missing-op ()
  "Dispatch should error when backend does not support the operation."
  (cl-letf (((symbol-function 'ai-code-backends-infra--current-terminal-backend)
             (lambda () 'vterm)))
    (should-error
     (ai-code-backends-infra--terminal-dispatch "nonexistent-operation")
     :type 'error)))

(ert-deftest test-ai-code-backends-infra-terminal-dispatch-install-cursor-sync ()
  "Dispatch should route install-navigation-cursor-sync to the correct backend."
  (let ((called nil))
    (cl-letf (((symbol-function 'ai-code-backends-infra--current-terminal-backend)
               (lambda () 'eat))
              ((symbol-function 'ai-code-backends-infra-eat-install-navigation-cursor-sync)
               (lambda () (setq called t))))
      (ai-code-backends-infra--terminal-dispatch "install-navigation-cursor-sync")
      (should called))))

(ert-deftest test-ai-code-backends-infra-terminal-reflow-filter-skips-original-when-suppressed ()
  "Suppressed reflows must not invoke the wrapped resize function."
  (with-temp-buffer
    (rename-buffer "*codex[reflow-skip]*" t)
    (let ((ai-code-backends-infra-prevent-reflow-glitch t)
          (nav-mode t)
          (win-width 80)
          (original-calls 0))
      (cl-letf (((symbol-function 'window-list)
                 (lambda (&rest _args) (list 'fake-window)))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer)))
                ((symbol-function 'window-width)
                 (lambda (_window) win-width))
                ((symbol-function 'window-parameter)
                 (lambda (_window _param) 80))
                ((symbol-function 'set-window-parameter)
                 (lambda (&rest _args) nil))
                ((symbol-function 'ai-code-backends-infra--terminal-navigation-mode-p)
                 (lambda () nav-mode)))
        (let ((resize-fn (lambda (&rest _args)
                           (setq original-calls (1+ original-calls))
                           'resized)))
          ;; Navigation mode suppresses call to original-fn.
          (should-not (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg))
          (should (= original-calls 0))
          ;; Height-only resize with glitch prevention also suppresses original-fn.
          (setq nav-mode nil)
          (should-not (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg))
          (should (= original-calls 0))
          ;; Width change allows pass-through to original-fn.
          (setq win-width 100)
          (should (eq (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)
                      'resized))
          (should (= original-calls 1)))))))

(ert-deftest test-ai-code-backends-infra-terminal-reflow-filter-isolates-windows-and-nav-mode ()
  "Reflow filter must track width per session buffer and preserve pending width across nav mode."
  (let ((buf-eat (get-buffer-create "*eat-non-session-reflow*"))
        (buf-a (get-buffer-create "*claude[reflow-proj-a]*"))
        (buf-b (get-buffer-create "*claude[reflow-proj-b]*"))
        (win-params (make-hash-table :test #'equal))
        (widths '((win-eat . 80) (win-a . 80) (win-b . 80)))
        (nav-a nil)
        (ai-code-backends-infra-prevent-reflow-glitch t)
        (resized nil))
    (unwind-protect
        (cl-letf (((symbol-function 'window-list)
                   (lambda (&rest _args) '(win-eat win-a win-b)))
                  ((symbol-function 'window-buffer)
                   (lambda (win)
                     (pcase win
                       ('win-eat buf-eat)
                       ('win-a buf-a)
                       ('win-b buf-b))))
                  ((symbol-function 'window-width)
                   (lambda (win) (alist-get win widths)))
                  ((symbol-function 'window-parameter)
                   (lambda (win param) (gethash (cons win param) win-params)))
                  ((symbol-function 'set-window-parameter)
                   (lambda (win param val) (puthash (cons win param) val win-params)))
                  ((symbol-function 'ai-code-backends-infra--terminal-navigation-mode-p)
                   (lambda () (and (eq (current-buffer) buf-a) nav-a))))
          (let ((resize-fn (lambda (&rest _args)
                             (push (buffer-name (current-buffer)) resized)
                             'resized)))
            ;; Prime initial cached widths.
            (dolist (buf (list buf-eat buf-a buf-b))
              (with-current-buffer buf
                (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)))
            ;; Widen all windows: *eat* and buf-a must not steal buf-b's width update.
            (setq resized nil
                  widths '((win-eat . 100) (win-a . 100) (win-b . 100)))
            (dolist (buf (list buf-eat buf-a buf-b))
              (with-current-buffer buf
                (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)))
            (should (equal (nreverse resized)
                           '("*eat-non-session-reflow*"
                             "*claude[reflow-proj-a]*"
                             "*claude[reflow-proj-b]*")))
            ;; Width change during navigation mode is deferred until navigation mode ends.
            (setq resized nil
                  nav-a t
                  widths '((win-eat . 100) (win-a . 120) (win-b . 100)))
            (with-current-buffer buf-a
              (should-not (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)))
            (should-not resized)
            (setq nav-a nil)
            (with-current-buffer buf-a
              (should (eq (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)
                          'resized)))
            (should (equal resized '("*claude[reflow-proj-a]*")))))
      (dolist (buf (list buf-eat buf-a buf-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-terminal-reflow-filter-allows-buffer-and-tab-line-changes ()
  "Reflow filter allows resize on buffer switch or tab-line toggle in the same window."
  (let ((buf-a (get-buffer-create "*codex[reflow-tab-a]*"))
        (buf-b (get-buffer-create "*claude[reflow-tab-b]*"))
        (win-params (make-hash-table :test #'equal))
        (current-buf nil)
        (ai-code-backends-infra-prevent-reflow-glitch t)
        (resized nil))
    (unwind-protect
        (cl-letf (((symbol-function 'window-list)
                   (lambda (&rest _args) '(shared-win)))
                  ((symbol-function 'window-buffer)
                   (lambda (_win) current-buf))
                  ((symbol-function 'window-width)
                   (lambda (_win) 50))
                  ((symbol-function 'window-parameter)
                   (lambda (win param) (gethash (cons win param) win-params)))
                  ((symbol-function 'set-window-parameter)
                   (lambda (win param val) (puthash (cons win param) val win-params)))
                  ((symbol-function 'ai-code-backends-infra--terminal-navigation-mode-p)
                   (lambda () nil)))
          (let ((resize-fn (lambda (&rest _args)
                             (push (buffer-name (current-buffer)) resized)
                             'resized)))
            ;; Prime shared-win with buf-a (no tab-line).
            (setq current-buf buf-a)
            (with-current-buffer buf-a
              (setq-local tab-line-mode nil)
              (should (eq (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)
                          'resized))
              ;; Same buffer, same width, same tab-line: suppressed.
              (should-not (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg))
              ;; Tab-line enabled on buf-a: allowed.
              (setq-local tab-line-mode t)
              (should (eq (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)
                          'resized)))
            ;; Switching shared-win to buf-b with the same width: allowed.
            (setq current-buf buf-b)
            (with-current-buffer buf-b
              (setq-local tab-line-mode t)
              (should (eq (ai-code-backends-infra--terminal-reflow-filter resize-fn 'arg)
                          'resized)))
            (should (equal (nreverse resized)
                           '("*codex[reflow-tab-a]*"
                             "*codex[reflow-tab-a]*"
                             "*claude[reflow-tab-b]*")))))
      (dolist (buf (list buf-a buf-b))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-ai-code-backends-infra-sync-terminal-dimensions-eat-uses-native-resize-handler ()
  "Eat dimension sync should resize both the eat display model and PTY."
  (let* ((buffer (get-buffer-create "*codex[eat-sync-test]*"))
         (process (make-pipe-process :name "ai-code-eat-sync-test"
                                     :buffer buffer :noquery t))
         (window 'fake-window)
         (handler-result '(49 . 19))
         handler-calls
         pty-calls)
    (unwind-protect
        (cl-letf (((symbol-function 'window-live-p)
                   (lambda (candidate) (eq candidate window)))
                  ((symbol-function 'get-buffer-window-list)
                   (lambda (_buffer &rest _args) (list window)))
                  ((symbol-function 'set-process-window-size)
                   (lambda (proc height width)
                     (push (list proc height width) pty-calls)))
                  ((symbol-function 'ai-code-backends-infra--terminal-resize-handler)
                   (lambda (&optional backend)
                     (should (eq backend 'eat))
                     'mock-eat-resize-handler))
                  ((symbol-function 'mock-eat-resize-handler)
                   (lambda (proc windows)
                     (push (list proc windows) handler-calls)
                     handler-result)))
          (with-current-buffer buffer
            (setq-local ai-code-backends-infra--session-terminal-backend 'eat)
            (should (equal (ai-code-backends-infra--sync-terminal-dimensions buffer window)
                           '(49 . 19)))
            ;; When the resize handler suppresses resizing, do not desync the PTY.
            (setq handler-result nil)
            (should-not (ai-code-backends-infra--sync-terminal-dimensions buffer window)))
          (should (equal (length handler-calls) 2))
          (should (equal pty-calls `((,process 19 49)))))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-configure-ghostel-buffer-loads-core-when-ime-disabled ()
  "Ghostel buffer config must load `ghostel' before localizing title vars even with IME disabled."
  (let ((saved-title-fn
         (test-ai-code-backends-infra--capture-default-binding
          'ghostel-set-title-function))
        (orig-featurep (symbol-function 'featurep))
        (orig-require (symbol-function 'require))
        (ai-code-backends-infra-ghostel-enable-ime-integration nil)
        (ghostel-loaded-before-localizing nil))
    (unwind-protect
        (progn
          (setq-default ghostel-set-title-function #'ignore)
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &rest args)
                       (if (eq feature 'ghostel)
                           nil
                         (apply orig-featurep feature args))))
                    ((symbol-function 'require)
                     (lambda (feature &optional filename noerror)
                       (if (eq feature 'ghostel)
                           (progn
                             (setq ghostel-loaded-before-localizing
                                   (and (not (local-variable-p 'ghostel-set-title-function
                                                               (current-buffer)))
                                        (not (local-variable-p 'ghostel-buffer-name-function
                                                               (current-buffer)))))
                             'ghostel)
                         (funcall orig-require feature filename noerror))))
                    ((symbol-function 'get-buffer-window)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'add-hook)
                     (lambda (&rest _args) nil)))
            (with-temp-buffer
              (ai-code-backends-infra--configure-ghostel-buffer)
              (should ghostel-loaded-before-localizing)
              (should-not ghostel-set-title-function)
              (should (eq (default-value 'ghostel-set-title-function) #'ignore)))))
      (test-ai-code-backends-infra--restore-default-binding
       'ghostel-set-title-function
       saved-title-fn))))

(ert-deftest test-ai-code-backends-infra-kill-buffer-cleans-process-table ()
  "Killing a finalized session buffer should remove its entry from process-table."
  (let* ((dir "/tmp/ai-code-kill-proc-test/")
         (buf-name "*codex[kill-proc-test]*")
         (buffer (get-buffer-create buf-name))
         (process-table (make-hash-table :test #'equal))
         (proc 'mock-proc)
         (other-proc 'newer-proc)
         (key (ai-code-backends-infra--session-key dir "default")))
    (puthash key proc process-table)
    (unwind-protect
        (cl-letf (((symbol-function 'set-process-sentinel) (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--remember-session-buffer)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--sync-session-registry)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-session-unregister) (lambda (&rest _args) nil))
                  ((symbol-function 'ai-code-backends-infra--forget-session-buffer)
                   (lambda (&rest _args) nil)))
          (ai-code-backends-infra--finalize-started-session
           buffer proc dir buf-name process-table "default" "codex" nil nil nil nil)
          (kill-buffer buffer)
          (should-not (gethash key process-table))
          ;; A newer process already registered under the same key is preserved.
          (let ((buffer2 (get-buffer-create buf-name)))
            (puthash key proc process-table)
            (ai-code-backends-infra--finalize-started-session
             buffer2 proc dir buf-name process-table "default" "codex" nil nil nil nil)
            (puthash key other-proc process-table)
            (kill-buffer buffer2)
            (should (eq (gethash key process-table) other-proc))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when-let* ((b2 (get-buffer buf-name)))
        (kill-buffer b2)))))

(ert-deftest test-ai-code-backends-infra-evil-normal-dashboard-cycle ()
  "Z is scoped to configured sessions in Evil normal state only."
  (skip-unless (require 'evil nil t))
  (with-temp-buffer
    (evil-local-mode 1)
    (evil-normal-state)
    (should-not (eq (key-binding (kbd "Z")) #'ai-code-cycle-session-dashboard))
    (ai-code-backends-infra--session-keymap)
    (evil-normal-state)
    (should (eq (key-binding (kbd "Z")) #'ai-code-cycle-session-dashboard))
    (evil-insert-state)
    (should-not (eq (key-binding (kbd "Z")) #'ai-code-cycle-session-dashboard)))
  (with-temp-buffer
    (evil-local-mode 1)
    (evil-normal-state)
    (should-not (eq (key-binding (kbd "Z")) #'ai-code-cycle-session-dashboard))))

(ert-deftest test-ai-code-backends-infra-evil-spc-handles-prefix-keymap ()
  "Evil SPC command should activate prefix keymaps without signaling commandp error."
  (let ((keymap (make-sparse-keymap))
        (transient-map nil)
        (called-cmd nil))
    (cl-letf (((symbol-function 'set-transient-map)
               (lambda (map &rest _args) (setq transient-map map)))
              ((symbol-function 'call-interactively)
               (lambda (cmd &rest _args) (setq called-cmd cmd))))
      (with-temp-buffer
        (let ((ai-code-backends-infra--evil-original-spc-command keymap))
          (ai-code-backends-infra--evil-spc-command)
          (should (eq transient-map keymap))
          (should-not called-cmd))
        (setq transient-map nil)
        (let ((ai-code-backends-infra--evil-original-spc-command #'ignore))
          (ai-code-backends-infra--evil-spc-command)
          (should (eq called-cmd #'ignore))
          (should-not transient-map))))))

(ert-deftest test-ai-code-backends-infra-strip-alt-screen-throttles-across-passes ()
  "Screen-clear and home-erase injections share one throttle per chunk."
  (with-temp-buffer
    (rename-buffer "*codex[alt-throttle]*" t)
    (let ((ai-code-backends-infra-strip-alternate-screen t)
          (ai-code-backends-infra-scrollback-inject-interval 5.0)
          (ai-code-backends-infra--last-scrollback-inject-time 0.0))
      (cl-letf (((symbol-function 'ai-code-backends-infra--scroll-to-scrollback-sequence)
                 (lambda () "<SCROLL>")))
        (let ((out (ai-code-backends-infra--strip-alternate-screen-sequences
                    "\033[2Jmid\033[H\033[J")))
          (should (equal out "<SCROLL>mid\033[H\033[J")))))))

(ert-deftest test-ai-code-backends-infra-associated-session-rebinds-across-backends ()
  "Unified file association should rebind across backends and cross-project sessions."
  (let* ((repo-a "/tmp/ai-code-assoc-repo-a/")
         (repo-b "/tmp/ai-code-assoc-repo-b/")
         (source (generate-new-buffer " *ai-code-assoc-source*"))
         (claude (generate-new-buffer "*claude[assoc-a]*"))
         (codex (generate-new-buffer "*codex[assoc-a]*"))
         (foreign (generate-new-buffer "*gemini[assoc-b]*"))
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo-a
                  buffer-file-name (expand-file-name "main.el" repo-a)))
          (with-current-buffer claude
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "claude")
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (with-current-buffer codex
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "codex")
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (with-current-buffer foreign
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "gemini")
            (setq-local ai-code-backends-infra--session-directory repo-b))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _project-only) repo-a))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf)
                       (and (memq buf (list claude codex foreign)) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc))))
            (ai-code-backends-infra--remember-file-session-buffer "claude" source claude)
            (should (eq (ai-code-backends-infra--associated-session-for-buffer source) claude))
            (ai-code-backends-infra--remember-associated-session source codex)
            (should (eq (ai-code-backends-infra--associated-session-for-buffer source) codex))
            (should (eq (gethash (ai-code-backends-infra--session-map-key "codex" repo-a)
                                 ai-code-backends-infra--directory-buffer-map)
                        codex))
            (should (eq (gethash (ai-code-backends-infra--file-session-map-key "codex" source)
                                 ai-code-backends-infra--file-session-map)
                        codex))
            ;; Cross-project rebinding updates unified association and foreign dir memory
            ;; without writing a mismatched directory entry into per-prefix file-session-map.
            (ai-code-backends-infra--remember-associated-session source foreign)
            (should (eq (ai-code-backends-infra--associated-session-for-buffer source) foreign))
            (should (eq (gethash (ai-code-backends-infra--session-map-key "gemini" repo-b)
                                 ai-code-backends-infra--directory-buffer-map)
                        foreign))
            (should-not (gethash (ai-code-backends-infra--file-session-map-key "gemini" source)
                                 ai-code-backends-infra--file-session-map))))
      (mapc #'kill-buffer (list source claude codex foreign)))))

(ert-deftest test-ai-code-backends-infra-associated-session-ignores-non-file-buffers ()
  "Non-file buffers should not record file associations."
  (let* ((repo-a "/tmp/ai-code-assoc-nonfile/")
         (source (generate-new-buffer " *ai-code-nonfile*"))
         (codex (generate-new-buffer "*codex[nonfile]*"))
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer codex
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "codex")
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (eq buf codex) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (proc) (eq proc 'live-proc))))
            (ai-code-backends-infra--remember-associated-session source codex)
            (should (= 0 (hash-table-count ai-code-backends-infra--associated-file-session-map)))
            (should-not (ai-code-backends-infra--associated-session-for-buffer source))
            (should (eq (gethash (ai-code-backends-infra--session-map-key "codex" repo-a)
                                 ai-code-backends-infra--directory-buffer-map)
                        codex))))
      (mapc #'kill-buffer (list source codex)))))

(ert-deftest test-ai-code-backends-infra-associated-session-evicts-stopped-or-killed ()
  "Stopped or killed associated sessions should be evicted and return nil."
  (let* ((repo-a "/tmp/ai-code-assoc-evict/")
         (source (generate-new-buffer " *ai-code-evict-source*"))
         (claude (generate-new-buffer "*claude[evict]*"))
         (live-p t)
         (ai-code-backends-infra--file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--associated-file-session-map (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-current-buffer source
            (setq default-directory repo-a
                  buffer-file-name (expand-file-name "evict.el" repo-a)))
          (with-current-buffer claude
            (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
            (setq-local ai-code-backends-infra--session-prefix "claude")
            (setq-local ai-code-backends-infra--session-directory repo-a))
          (cl-letf (((symbol-function 'ai-code--session-project-root)
                     (lambda (&optional _project-only) repo-a))
                    ((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (eq buf claude) 'proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (_proc) live-p)))
            (ai-code-backends-infra--remember-associated-session source claude)
            (should (eq (ai-code-backends-infra--associated-session-for-buffer source) claude))
            (setq live-p nil)
            (should-not (ai-code-backends-infra--associated-session-for-buffer source))
            (should (= 0 (hash-table-count ai-code-backends-infra--associated-file-session-map)))
            ;; Also verify eviction when buffer is killed.
            (setq live-p t)
            (ai-code-backends-infra--remember-associated-session source claude)
            (should (= 1 (hash-table-count ai-code-backends-infra--associated-file-session-map)))
            (let ((kill-buffer-query-functions nil))
              (kill-buffer claude))
            (should-not (ai-code-backends-infra--associated-session-for-buffer source))
            (should (= 0 (hash-table-count ai-code-backends-infra--associated-file-session-map)))))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p claude) (kill-buffer claude)))))

(ert-deftest test-ai-code-backends-infra--normalize-session-directory-skips-remote-truename ()
  "Remote TRAMP session directories should normalize lexically without `file-truename'."
  (let ((truename-called nil))
    (cl-letf (((symbol-function 'file-remote-p)
               (lambda (path &rest _args)
                 (and (stringp path) (string-prefix-p "/scp:" path) "/scp:taphonomy:")))
              ((symbol-function 'file-truename)
               (lambda (path &rest _args)
                 (setq truename-called t)
                 path)))
      (should (equal "/scp:taphonomy:/var/repo/"
                     (ai-code-backends-infra--normalize-session-directory
                      "/scp:taphonomy:/var/repo")))
      (should-not truename-called))))

(ert-deftest test-ai-code-backends-infra--create-new-session-cleans-up-on-quit ()
  "Interrupting session creation with `quit' should still invoke CLEANUP-FN."
  (let ((cleaned nil)
        (saw-quit nil)
        (process-table (make-hash-table :test 'equal)))
    (cl-letf (((symbol-function 'ai-code-backends-infra--create-terminal-session)
               (lambda (&rest _args)
                 (signal 'quit nil))))
      (condition-case nil
          (ai-code-backends-infra--create-new-session
           "*claude[test]*" default-directory '("claude") nil
           "key" process-table "default" "claude"
           nil (lambda () (setq cleaned t))
           nil nil nil (current-buffer))
        (quit (setq saw-quit t)))
      (should saw-quit)
      (should cleaned))))

(ert-deftest test-ai-code-backends-infra-rename-rekeys-process-table-and-cleanups ()
  "Renaming a finalized session rekeys process-table for kill and exit cleanup."
  (let* ((ai-code-session--sessions (make-hash-table :test 'equal))
         (ai-code-backends-infra--directory-buffer-map (make-hash-table :test 'equal))
         (dir "/tmp/ai-code-rename-proc/")
         (prefix "codex")
         (buf-name "*codex[ai-code-rename-proc:feature]*")
         (buffer (get-buffer-create buf-name))
         (process-table (make-hash-table :test 'equal))
         (proc 'mock-proc)
         (installed-sentinel nil)
         (old-key (ai-code-backends-infra--session-key dir "feature"))
         (renamed-key (ai-code-backends-infra--session-key dir "Check results"))
         (default-key (ai-code-backends-infra--session-key dir "default")))
    (puthash old-key proc process-table)
    (ai-code-backends-infra--set-session-directory buffer dir)
    (unwind-protect
        (cl-letf (((symbol-function 'set-process-sentinel)
                   (lambda (_process fn) (setq installed-sentinel fn)))
                  ((symbol-function 'ai-code-backends-infra--configure-session-buffer)
                   #'ignore)
                  ((symbol-function 'ai-code-backends-infra--display-buffer-in-side-window)
                   #'ignore))
          (ai-code-backends-infra--finalize-started-session
           buffer proc dir buf-name process-table "feature" prefix nil nil nil nil)
          (with-current-buffer buffer
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "Check results")))
              (ai-code-session-rename-label)))
          (should (equal (buffer-name buffer)
                         "*codex[ai-code-rename-proc:Check results]*"))
          (should-not (gethash old-key process-table))
          (should (eq (gethash renamed-key process-table) proc))
          ;; Renaming to "default" omits suffix and rekeys to default-key.
          (with-current-buffer buffer
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "default")))
              (ai-code-session-rename-label)))
          (should (equal (buffer-name buffer) "*codex[ai-code-rename-proc]*"))
          (should-not (gethash renamed-key process-table))
          (should (eq (gethash default-key process-table) proc))
          ;; Sentinel after rename cleans up the renamed buffer and new process-table key.
          (funcall installed-sentinel proc "finished\n")
          (should-not (gethash default-key process-table))
          (should-not (buffer-live-p buffer))
          (should-not (ai-code-session-get buffer))
          ;; Also verify kill-buffer-hook after rename removes the rekeyed entry.
          (let ((buf2 (get-buffer-create buf-name)))
            (puthash old-key proc process-table)
            (ai-code-backends-infra--set-session-directory buf2 dir)
            (ai-code-backends-infra--finalize-started-session
             buf2 proc dir buf-name process-table "feature" prefix nil nil nil nil)
            (with-current-buffer buf2
              (cl-letf (((symbol-function 'read-string)
                         (lambda (&rest _) "Check results")))
                (ai-code-session-rename-label)))
            (should (eq (gethash renamed-key process-table) proc))
            (kill-buffer buf2)
            (should-not (gethash renamed-key process-table))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest test-ai-code-backends-infra-rename-buffer-collisions-and-other-backends ()
  "Handle stopped or running buffer-name collisions, cross-backend labels, and stale sessions."
  (let* ((ai-code-session--sessions (make-hash-table :test 'equal))
         (dir "/tmp/ai-code-rename-collide/")
         (active (get-buffer-create "*codex[ai-code-rename-collide:start]*"))
         (stopped (get-buffer-create "*codex[ai-code-rename-collide:crashed]*"))
         (busy (get-buffer-create "*codex[ai-code-rename-collide:busy]*")))
    (dolist (buf (list active stopped busy))
      (ai-code-backends-infra--set-session-directory buf dir))
    (unwind-protect
        (progn
          (ai-code-session-register :buffer active :backend "codex" :repo-root dir)
          (cl-letf (((symbol-function 'get-buffer-process)
                     (lambda (buf) (and (memq buf (list active busy)) 'live-proc)))
                    ((symbol-function 'process-live-p)
                     (lambda (_proc) t)))
            ;; Running unregistered buffer blocks takeover.
            (with-current-buffer active
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "busy")))
                (should-error (ai-code-session-rename-label) :type 'user-error)))
            ;; Stopped buffer is moved aside and cross-backend labels see new name.
            (with-current-buffer active
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "crashed")))
                (ai-code-session-rename-label)))
            (should (equal (buffer-name active)
                           "*codex[ai-code-rename-collide:crashed]*"))
            (should (buffer-live-p stopped))
            (should-not (equal (buffer-name stopped)
                               "*codex[ai-code-rename-collide:crashed]*"))
            (should (equal (ai-code-backends-infra--other-backend-labels "claude" dir)
                           '(("crashed" . "codex"))))
            ;; Unregistering while prompting aborts cleanly.
            (with-current-buffer active
              (cl-letf (((symbol-function 'read-string)
                         (lambda (&rest _)
                           (ai-code-session-unregister active)
                           "after-exit")))
                (should-error (ai-code-session-rename-label) :type 'user-error)))))
      (dolist (buf (list active stopped busy))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(provide 'test_ai-code-backends-infra)

;;; test_ai-code-backends-infra.el ends here
