;;; test_ai-code-mcp-server.el --- Tests for ai-code-mcp-server.el -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for the MCP tools server core and built-in Emacs tools.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'project)
(unless (featurep 'magit)
  (defun magit-toplevel (&optional _dir) nil)
  (defun magit-get-current-branch () nil)
  (defun magit-git-lines (&rest _args) nil)
  (provide 'magit))
(require 'ai-code-input)
(require 'ai-code-mcp-server nil t)

(defun ai-code-test-mcp--content-text (result)
  "Extract text content from RESULT."
  (alist-get 'text
             (car (alist-get 'content result))))

(cl-defstruct ai-code-test-mcp-mock-diagnostic
  beg end type text backend)

(defun ai-code-test-mcp--read-json (payload)
  "Parse PAYLOAD as JSON using alist objects and vector arrays."
  (let ((json-object-type 'alist)
        (json-array-type 'vector)
        (json-key-type 'symbol))
    (json-read-from-string payload)))

(defmacro ai-code-test-mcp--with-flymake-diagnostics (diagnostics &rest body)
  "Evaluate BODY with Flymake diagnostic accessors mocked.
DIAGNOSTICS is an expression returning a list of mock diagnostic structs."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'flymake-diagnostics)
              (lambda (&rest _) ,diagnostics))
             ((symbol-function 'flymake-diagnostic-beg)
              #'ai-code-test-mcp-mock-diagnostic-beg)
             ((symbol-function 'flymake-diagnostic-end)
              #'ai-code-test-mcp-mock-diagnostic-end)
             ((symbol-function 'flymake-diagnostic-type)
              #'ai-code-test-mcp-mock-diagnostic-type)
             ((symbol-function 'flymake-diagnostic-backend)
              #'ai-code-test-mcp-mock-diagnostic-backend)
             ((symbol-function 'flymake-diagnostic-text)
              #'ai-code-test-mcp-mock-diagnostic-text))
     ,@body))

(defconst ai-code-test-mcp--builtin-tool-names
  '("buffer_query"
    "diagnostics_baseline"
    "editor_state"
    "get_diagnostics"
    "get_key_binding_info"
    "get_org_heading_context"
    "get_project_buffers"
    "get_project_files"
    "imenu_list_symbols"
    "notify_user"
    "project_info"
    "treesit_info"
    "visible_buffers"
    "xref_find_definitions_at_point"
    "xref_find_references")
  "Expected built-in MCP tool names.")

(ert-deftest ai-code-test-mcp-dispatch-initialize-returns-server-info ()
  "Initialize should expose MCP protocol metadata and server instructions."
  (should (fboundp 'ai-code-mcp-dispatch))
  (let ((result (ai-code-mcp-dispatch "initialize"))
        (discover (ai-code-mcp-dispatch "server/discover")))
    (should (equal "2025-11-25"
                   (alist-get 'protocolVersion result)))
    (should (alist-get 'tools (alist-get 'capabilities result)))
    (should (equal "ai-code-mcp-tools"
                   (alist-get 'name (alist-get 'serverInfo result))))
    (should (stringp (alist-get 'instructions result)))
    (should (equal (alist-get 'instructions discover)
                   (alist-get 'instructions result)))
    (dolist (anchor '("diagnostics_baseline"
                      "get_diagnostics"
                      "get_org_heading_context"))
      (should (string-match-p (regexp-quote anchor)
                              (alist-get 'instructions result))))))

(ert-deftest ai-code-test-mcp-make-tool-registers-schema-and-dispatches-call ()
  "Custom tools should appear in tools/list and run through tools/call."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda (name punctuation)
                 (concat "Hello, " name punctuation))
     :name "greet_user"
     :description "Return a greeting."
     :args '((:name "name"
              :type string
              :description "Name to greet.")
             (:name "punctuation"
              :type string
              :description "Trailing punctuation."
              :optional t)))
    (let* ((tool-entry
            (seq-find
             (lambda (tool)
               (equal "greet_user" (alist-get 'name tool)))
             (alist-get 'tools (ai-code-mcp-dispatch "tools/list"))))
           (input-schema (alist-get 'inputSchema tool-entry))
           (properties (alist-get 'properties input-schema))
           (required (append (alist-get 'required input-schema) nil)))
      (should (equal "greet_user" (alist-get 'name tool-entry)))
      (should (equal "string"
                     (alist-get 'type (alist-get 'name properties))))
      (should (equal '("name") required)))
    (let ((result (ai-code-mcp-dispatch
                   "tools/call"
                   '((name . "greet_user")
                     (arguments . ((name . "Codex")
                                   (punctuation . "!")))))))
      (should (equal "Hello, Codex!"
                     (ai-code-test-mcp--content-text result))))))

(ert-deftest ai-code-test-mcp-tools-call-missing-required-argument-errors ()
  "Missing required arguments should fail with a clear error."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda (name) name)
     :name "echo_name"
     :description "Echo a name."
     :args '((:name "name"
              :type string
              :description "Name to echo.")))
    (should-error
     (ai-code-mcp-dispatch
      "tools/call"
      '((name . "echo_name")
        (arguments . ())))
     :type 'error)))

(ert-deftest ai-code-test-mcp-tools-call-rejects-extra-and-mistyped-arguments ()
  "Tool arguments should match the advertised closed JSON schema."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda (count enabled) (list count enabled))
     :name "typed_tool"
     :description "Exercise argument validation."
     :args '((:name "count" :type integer :description "A count.")
             (:name "enabled" :type boolean :description "A flag.")))
    (dolist (arguments '(((count . "one") (enabled . t))
                         ((count . 1) (enabled . t) (surprise . 2))))
      (let ((err (should-error
                  (ai-code-mcp-dispatch
                   "tools/call"
                   `((name . "typed_tool") (arguments . ,arguments)))
                  :type 'ai-code-mcp-protocol-error)))
        (should (= -32602 (nth 1 err)))))))

(ert-deftest ai-code-test-mcp-tools-call-returns-structured-success-and-error ()
  "Tool results should expose structured content and semantic error state."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda () (json-encode '((ok . t) (answer . 42))))
     :name "structured_success"
     :description "Return structured JSON."
     :args nil)
    (ai-code-mcp-make-tool
     :function (lambda () (error "Tool exploded"))
     :name "structured_failure"
     :description "Fail semantically."
     :args nil)
    (let ((success (ai-code-mcp-dispatch
                    "tools/call"
                    '((name . "structured_success") (arguments . ())))))
      (should (eq :json-false (alist-get 'isError success)))
      (should (= 42 (alist-get 'answer
                               (alist-get 'structuredContent success)))))
    (let ((failure (ai-code-mcp-dispatch
                    "tools/call"
                    '((name . "structured_failure") (arguments . ())))))
      (should (eq t (alist-get 'isError failure)))
      (should (string-match-p "Tool exploded"
                              (ai-code-test-mcp--content-text failure)))
      (should (equal "tool_execution_error"
                     (alist-get 'type
                                (alist-get 'error
                                           (alist-get 'structuredContent
                                                      failure))))))))

(ert-deftest ai-code-test-mcp-session-context-roundtrip ()
  "Session registration should provide project-local execution context."
  (should (fboundp 'ai-code-mcp-register-session))
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "session-1")
        (project-dir (make-temp-file "ai-code-mcp-project-" t))
        (buffer (generate-new-buffer " *ai-code-mcp-session*")))
    (unwind-protect
        (progn
          (ai-code-mcp-register-session session-id project-dir buffer)
          (should (equal project-dir
                         (plist-get (ai-code-mcp-get-session-context session-id)
                                    :project-dir)))
          (let ((captured-directory nil))
            (let ((ai-code-mcp--current-session-id session-id))
              (ai-code-mcp-with-session-context nil
                (setq captured-directory default-directory)))
            (should (equal (file-name-as-directory project-dir)
                           captured-directory))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-token-renews-active-session-across-days ()
  "Authenticated activity should keep a session usable across several days."
  (let* ((ai-code-mcp--sessions (make-hash-table :test 'equal))
         (now (seconds-to-time 1000000))
         (lifetime 86400)
         (initial-expiry (time-add now lifetime)))
    (cl-letf (((symbol-function 'current-time) (lambda () now)))
      (with-temp-buffer
        (dolist (id '("active" "idle"))
          (ai-code-mcp-register-session
           id default-directory (current-buffer)
           (list :token id :token-lifetime-seconds lifetime
                 :expires-at initial-expiry)))
        (dotimes (_ 3)
          (setq now (time-add now (* 23 3600)))
          (should (equal "active"
                         (car (ai-code-mcp-find-session-by-token "active"))))
          (should (time-equal-p (time-add now lifetime)
                         (plist-get (ai-code-mcp-get-session-context "active")
                                    :expires-at))))
        (should (time-equal-p initial-expiry
                       (plist-get (ai-code-mcp-get-session-context "idle")
                                  :expires-at)))
        (should-not (ai-code-mcp-find-session-by-token "idle"))))))

(ert-deftest ai-code-test-mcp-token-rejection-does-not-renew ()
  "Incorrect and expired tokens must not extend authentication expiry."
  (let* ((ai-code-mcp--sessions (make-hash-table :test 'equal))
         (now (seconds-to-time 1000000))
         (expiry (time-add now 86400)))
    (cl-letf (((symbol-function 'current-time) (lambda () now)))
      (with-temp-buffer
        (ai-code-mcp-register-session
         "idle" default-directory (current-buffer)
         (list :token "secret" :token-lifetime-seconds 86400
               :expires-at expiry))
        (setq now (time-add now 3600))
        (should-not (ai-code-mcp-find-session-by-token "wrong-token"))
        (should (time-equal-p expiry
                       (plist-get (ai-code-mcp-get-session-context "idle")
                                  :expires-at)))
        (setq now (time-add expiry 1))
        (should-not (ai-code-mcp-find-session-by-token "secret"))
        (should (time-equal-p expiry
                       (plist-get (ai-code-mcp-get-session-context "idle")
                                  :expires-at)))))))

(ert-deftest ai-code-test-mcp-token-preserves-fixed-expiry ()
  "Sessions without a renewal interval should retain their fixed expiry."
  (let* ((ai-code-mcp--sessions (make-hash-table :test 'equal))
         (now (seconds-to-time 1000000))
         (expiry (time-add now 3600)))
    (cl-letf (((symbol-function 'current-time) (lambda () now)))
      (with-temp-buffer
        (ai-code-mcp-register-session
         "fixed" default-directory (current-buffer)
         (list :token "fixed-token" :expires-at expiry))
        (setq now (time-add now 1800))
        (should (ai-code-mcp-find-session-by-token "fixed-token"))
        (ai-code-mcp-update-source-context "fixed" (current-buffer))
        (should (time-equal-p expiry
                       (plist-get (ai-code-mcp-get-session-context "fixed")
                                  :expires-at)))
        (setq now (time-add expiry 1))
        (should-not (ai-code-mcp-find-session-by-token "fixed-token"))))))

(ert-deftest ai-code-test-mcp-token-prompt-refresh-renews-only-source-session ()
  "A local prompt should renew its expired session without reviving others."
  (let* ((ai-code-mcp--sessions (make-hash-table :test 'equal))
         (now (seconds-to-time 1000000))
         (expiry (time-add now 86400)))
    (cl-letf (((symbol-function 'current-time) (lambda () now)))
      (with-temp-buffer
        (dolist (id '("prompt" "other"))
          (ai-code-mcp-register-session
           id default-directory (current-buffer)
           (list :token id :state 'ready :token-lifetime-seconds 86400
                 :expires-at expiry)))
        (setq now (time-add now (* 3 86400)))
        (should-not (ai-code-mcp-find-session-by-token "prompt"))
        (ai-code-mcp-update-source-context "prompt" (current-buffer))
        (should (ai-code-mcp-find-session-by-token "prompt"))
        (should (eq 'ready (plist-get (ai-code-mcp-get-session-context "prompt")
                                     :state)))
        (should (time-equal-p expiry
                       (plist-get (ai-code-mcp-get-session-context "other")
                                  :expires-at)))
        (should-not (ai-code-mcp-find-session-by-token "other"))))))

(ert-deftest ai-code-test-mcp-builtins-setup-registers-common-tools-once ()
  "Built-in setup should register the common Emacs tools without duplicates."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp-debug-tools-enabled nil))
    (ai-code-mcp-builtins-setup)
    (ai-code-mcp-builtins-setup)
    (let ((tool-names (sort (mapcar (lambda (tool)
                                      (plist-get tool :name))
                                    ai-code-mcp-server-tools)
                            #'string<)))
       (should (equal '("buffer_query"
                        "diagnostics_baseline"
                        "editor_state"
                        "get_diagnostics"
                        "get_key_binding_info"
                        "get_org_heading_context"
                        "get_project_buffers"
                        "get_project_files"
                        "imenu_list_symbols"
                        "notify_user"
                        "project_info"
                        "treesit_info"
                        "visible_buffers"
                        "xref_find_definitions_at_point"
                       "xref_find_references")
                     tool-names)))))

(ert-deftest ai-code-test-mcp-tools-list-registers-builtins-by-default ()
  "Tools list should expose built-in tools without manual setup."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp-debug-tools-enabled nil))
    (let* ((tools-result (ai-code-mcp-dispatch "tools/list"))
           (tool-names (sort (mapcar (lambda (tool)
                                       (alist-get 'name tool))
                                     (alist-get 'tools tools-result))
                             #'string<)))
      (should (equal ai-code-test-mcp--builtin-tool-names
                     tool-names)))))

(ert-deftest ai-code-test-mcp-editor-state-uses-prompt-origin-after-terminal-focus ()
  "Editor state should describe the session source after terminal focus."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "editor-state-source")
        (source-buffer (generate-new-buffer " *ai-code-mcp-editor-source*"))
        (terminal-buffer (generate-new-buffer " *ai-code-mcp-editor-terminal*")))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer source-buffer
            (emacs-lisp-mode)
            (setq-local default-directory "/tmp/")
            (insert "alpha\nbeta\n")
            (goto-char (point-min))
            (forward-line 1)
            (move-to-column 2))
          (ai-code-mcp-register-session session-id "/tmp/" source-buffer)
          (switch-to-buffer terminal-buffer)
          (let* ((ai-code-mcp--current-session-id session-id)
                 (result (ai-code-mcp-dispatch "tools/call"
                                               '((name . "editor_state")
                                                 (arguments . ()))))
                 (payload (let ((json-object-type 'alist)
                                (json-array-type 'vector)
                                (json-key-type 'symbol))
                            (json-read-from-string
                             (ai-code-test-mcp--content-text result)))))
            (should (equal t (alist-get 'ok payload)))
            (should (equal (buffer-name source-buffer)
                           (alist-get 'buffer_name payload)))
            (should (equal "emacs-lisp-mode"
                           (alist-get 'major_mode payload)))
            (should (equal t (alist-get 'modified payload)))
            (should (= 2 (alist-get 'line payload)))
            (should (= 2 (alist-get 'column payload)))))
      (when (buffer-live-p source-buffer)
        (kill-buffer source-buffer))
      (when (buffer-live-p terminal-buffer)
        (kill-buffer terminal-buffer)))))

(ert-deftest ai-code-test-mcp-editor-state-reports-killed-source-unavailable ()
  "Editor state should not fall back after its prompt origin is killed."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "editor-state-killed-source")
        (source-buffer (generate-new-buffer " *ai-code-mcp-killed-source*"))
        (terminal-buffer (generate-new-buffer " *ai-code-mcp-killed-terminal*")))
    (unwind-protect
        (save-window-excursion
          (ai-code-mcp-register-session session-id "/tmp/" source-buffer)
          (kill-buffer source-buffer)
          (switch-to-buffer terminal-buffer)
          (let* ((ai-code-mcp--current-session-id session-id)
                 (result (ai-code-mcp-dispatch
                          "tools/call"
                          '((name . "editor_state") (arguments . ()))))
                 (payload (ai-code-test-mcp--read-json
                           (ai-code-test-mcp--content-text result))))
            (should (eq :json-false (alist-get 'ok payload)))
            (should (equal "unavailable" (alist-get 'status payload)))
            (should-not (equal (buffer-name terminal-buffer)
                               (alist-get 'buffer_name payload)))))
      (dolist (buffer (list source-buffer terminal-buffer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest ai-code-test-mcp-editor-state-remains-at-last-prompt-snapshot ()
  "Editor state should not drift when point moves after a prompt snapshot."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "editor-state-snapshot")
        (source-buffer (generate-new-buffer " *ai-code-mcp-snapshot-source*"))
        (terminal-buffer (generate-new-buffer " *ai-code-mcp-snapshot-terminal*")))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer source-buffer
            (insert "first\nsecond\n")
            (goto-char (point-min)))
          (ai-code-mcp-register-session session-id "/tmp/" source-buffer)
          (with-current-buffer source-buffer
            (forward-line 1))
          (switch-to-buffer terminal-buffer)
          (let* ((ai-code-mcp--current-session-id session-id)
                 (result (ai-code-mcp-dispatch
                          "tools/call"
                          '((name . "editor_state") (arguments . ()))))
                 (payload (ai-code-test-mcp--read-json
                           (ai-code-test-mcp--content-text result))))
            (should (= 1 (alist-get 'line payload)))
            (should (= 1 (alist-get 'point payload)))))
      (dolist (buffer (list source-buffer terminal-buffer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest ai-code-test-mcp-visible-buffers-lists-current-windows ()
  "Visible buffers should mirror the selected frame windows."
  (let ((ai-code-mcp-server-tools nil)
        (left-buffer (generate-new-buffer " *ai-code-mcp-left*"))
        (right-buffer (generate-new-buffer " *ai-code-mcp-right*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer left-buffer)
          (set-window-buffer (split-window-right) right-buffer)
          (let* ((result (ai-code-mcp-dispatch "tools/call"
                                               '((name . "visible_buffers")
                                                 (arguments . ()))))
                 (payload (let ((json-object-type 'alist)
                                (json-array-type 'vector)
                                (json-key-type 'symbol))
                            (json-read-from-string
                             (ai-code-test-mcp--content-text result))))
                 (items (alist-get 'items payload))
                 (names (sort (mapcar (lambda (item)
                                        (alist-get 'buffer_name item))
                                      (append items nil))
                              #'string<)))
            (should (equal t (alist-get 'ok payload)))
            (should (equal '(" *ai-code-mcp-left*" " *ai-code-mcp-right*")
                           names))))
      (when (buffer-live-p left-buffer)
        (kill-buffer left-buffer))
      (when (buffer-live-p right-buffer)
        (kill-buffer right-buffer)))))

(ert-deftest ai-code-test-mcp-notify-user-calls-message-and-beep ()
  "Notification tool should relay the message text and beep."
  (let ((ai-code-mcp-server-tools nil)
        captured-message
        beep-called)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq captured-message
                       (apply #'format format-string args))
                 captured-message))
              ((symbol-function 'beep)
               (lambda (&rest _args)
                 (setq beep-called t))))
       (let ((result (ai-code-mcp-dispatch
                      "tools/call"
                      '((name . "notify_user")
                        (arguments . ((message_text . "Build finished")))))))
        (should (equal "Build finished" captured-message))
        (should beep-called)
        (should (equal "Notified user: Build finished"
                       (ai-code-test-mcp--content-text result)))))))

(ert-deftest ai-code-test-mcp-tools-list-encodes-empty-input-schema-properties ()
  "No-argument tools should encode empty schema properties as an object."
  (let ((ai-code-mcp-server-tools nil))
    (let* ((tools-result (ai-code-mcp-dispatch "tools/list"))
           (project-tool (seq-find
                          (lambda (tool)
                            (equal "project_info" (alist-get 'name tool)))
                          (alist-get 'tools tools-result)))
           (encoded (json-encode tools-result)))
      (should project-tool)
      (should (string-match-p
               "\"properties\":{}"
               encoded))
      (should (eq :json-false
                  (alist-get 'additionalProperties
                             (alist-get 'inputSchema project-tool)))))))

(ert-deftest ai-code-test-mcp-tools-list-advertises-effect-annotations ()
  "Built-in tools should distinguish read-only queries from side effects."
  (let* ((ai-code-mcp-server-tools nil)
         (tools (alist-get 'tools (ai-code-mcp-dispatch "tools/list")))
         (project-tool (seq-find
                        (lambda (tool)
                          (equal "project_info" (alist-get 'name tool)))
                        tools))
         (notify-tool (seq-find
                       (lambda (tool)
                         (equal "notify_user" (alist-get 'name tool)))
                       tools)))
    (should (eq t (alist-get 'readOnlyHint
                             (alist-get 'annotations project-tool))))
    (should (eq :json-false
                (alist-get 'readOnlyHint
                           (alist-get 'annotations notify-tool))))
    (should (eq :json-false
                (alist-get 'destructiveHint
                           (alist-get 'annotations notify-tool))))))

(ert-deftest ai-code-test-mcp-tools-call-runs-inside-session-context ()
  "Tool calls should run with the registered session buffer and directory."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--sessions (make-hash-table :test 'equal))
        (session-id "session-tools-call")
        (project-dir (make-temp-file "ai-code-mcp-tools-call-" t))
        (session-buffer (generate-new-buffer " *ai-code-mcp-tools-call*")))
    (unwind-protect
        (progn
          (with-current-buffer session-buffer
            (rename-buffer "session-context-buffer" t))
          (ai-code-mcp-register-session session-id project-dir session-buffer)
          (ai-code-mcp-make-tool
           :function (lambda ()
                       (format "buffer=%s dir=%s"
                               (buffer-name (current-buffer))
                               default-directory))
           :name "session_probe"
           :description "Report session buffer and directory."
           :args nil)
          (with-temp-buffer
            (let* ((ai-code-mcp--current-session-id session-id)
                   (result (ai-code-mcp-dispatch
                            "tools/call"
                            '((name . "session_probe")
                              (arguments . ()))))
                   (text (ai-code-test-mcp--content-text result)))
              (should (string-match-p "buffer=session-context-buffer" text))
              (should (string-match-p
                       (regexp-quote (file-name-as-directory project-dir))
                       text)))))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-tools-call-get-diagnostics-returns-json-for-target-uri ()
  "Diagnostics tool should return JSON diagnostics for the requested file URI."
  (let* ((project-dir (make-temp-file "ai-code-mcp-diagnostics-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-diagnostics-session*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-diagnostics")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (let ((diagnostic (make-ai-code-test-mcp-mock-diagnostic
                               :beg (point-min)
                               :end (line-end-position)
                               :type :warning
                               :text "Unused value"
                               :backend 'mock-backend)))
              (ai-code-mcp-register-session "session-diagnostics" project-dir session-buffer)
              (cl-letf (((symbol-function 'flymake-diagnostics)
                         (lambda (&rest _) (list diagnostic)))
                        ((symbol-function 'flymake-diagnostic-beg)
                         #'ai-code-test-mcp-mock-diagnostic-beg)
                        ((symbol-function 'flymake-diagnostic-end)
                         #'ai-code-test-mcp-mock-diagnostic-end)
                        ((symbol-function 'flymake-diagnostic-type)
                         #'ai-code-test-mcp-mock-diagnostic-type)
                        ((symbol-function 'flymake-diagnostic-backend)
                         #'ai-code-test-mcp-mock-diagnostic-backend)
                        ((symbol-function 'flymake-diagnostic-text)
                         #'ai-code-test-mcp-mock-diagnostic-text))
                (let ((json-object-type 'alist)
                      (json-array-type 'vector)
                      (json-key-type 'symbol))
                  (let* ((payload (ai-code-test-mcp--content-text
                                   (ai-code-mcp-dispatch
                                    "tools/call"
                                    `((name . "get_diagnostics")
                                      (arguments . ((uri . ,file-uri)))))))
                         (envelope (json-read-from-string payload))
                         (items (alist-get 'files envelope))
                         (entry (aref items 0))
                         (diagnostics (alist-get 'diagnostics entry))
                         (first-diagnostic (aref diagnostics 0))
                         (range (alist-get 'range first-diagnostic))
                         (start (alist-get 'start range)))
                    (should (equal "issues" (alist-get 'status envelope)))
                    (should (equal file-uri (alist-get 'uri entry)))
                    (should (equal "Warning"
                                   (alist-get 'severity first-diagnostic)))
                    (should (equal "mock-backend"
                                   (alist-get 'source first-diagnostic)))
                    (should (equal "Unused value"
                                   (alist-get 'message first-diagnostic)))
                    (should (= 1 (alist-get 'line start)))
                    (should (= 0 (alist-get 'character start)))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-tools-call-get-diagnostics-project-results-use-canonical-file-uri ()
  "Project diagnostics should emit canonical file URIs."
  (let* ((project-dir (make-temp-file "ai-code-mcp-diagnostics-project-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (expected-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-diagnostics-project*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-diagnostics-project")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (let ((diagnostic (make-ai-code-test-mcp-mock-diagnostic
                               :beg (point-min)
                               :end (line-end-position)
                               :type :warning
                               :text "Unused value"
                               :backend 'mock-backend)))
              (ai-code-mcp-register-session
               "session-diagnostics-project"
               project-dir
               session-buffer)
              (cl-letf (((symbol-function 'flymake-diagnostics)
                         (lambda (&rest _) (list diagnostic)))
                        ((symbol-function 'flymake-diagnostic-beg)
                         #'ai-code-test-mcp-mock-diagnostic-beg)
                        ((symbol-function 'flymake-diagnostic-end)
                         #'ai-code-test-mcp-mock-diagnostic-end)
                        ((symbol-function 'flymake-diagnostic-type)
                         #'ai-code-test-mcp-mock-diagnostic-type)
                        ((symbol-function 'flymake-diagnostic-backend)
                         #'ai-code-test-mcp-mock-diagnostic-backend)
                        ((symbol-function 'flymake-diagnostic-text)
                         #'ai-code-test-mcp-mock-diagnostic-text))
                (let ((json-object-type 'alist)
                      (json-array-type 'vector)
                      (json-key-type 'symbol))
                  (let* ((payload (ai-code-test-mcp--content-text
                                   (ai-code-mcp-dispatch
                                    "tools/call"
                                    '((name . "get_diagnostics")
                                      (arguments . ())))))
                         (envelope (json-read-from-string payload))
                         (items (alist-get 'files envelope))
                         (entry (aref items 0)))
                    (should (equal expected-uri
                                   (alist-get 'uri entry)))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-tools-call-get-diagnostics-accepts-localhost-file-uri ()
  "Diagnostics lookup should accept file URIs with localhost authority."
  (let* ((project-dir (make-temp-file "ai-code-mcp-diagnostics-localhost-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://localhost" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-diagnostics-localhost*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-diagnostics-localhost")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (let ((diagnostic (make-ai-code-test-mcp-mock-diagnostic
                               :beg (point-min)
                               :end (line-end-position)
                               :type :warning
                               :text "Unused value"
                               :backend 'mock-backend)))
              (ai-code-mcp-register-session
               "session-diagnostics-localhost"
               project-dir
               session-buffer)
              (cl-letf (((symbol-function 'flymake-diagnostics)
                         (lambda (&rest _) (list diagnostic)))
                        ((symbol-function 'flymake-diagnostic-beg)
                         #'ai-code-test-mcp-mock-diagnostic-beg)
                        ((symbol-function 'flymake-diagnostic-end)
                         #'ai-code-test-mcp-mock-diagnostic-end)
                        ((symbol-function 'flymake-diagnostic-type)
                         #'ai-code-test-mcp-mock-diagnostic-type)
                        ((symbol-function 'flymake-diagnostic-backend)
                         #'ai-code-test-mcp-mock-diagnostic-backend)
                        ((symbol-function 'flymake-diagnostic-text)
                         #'ai-code-test-mcp-mock-diagnostic-text))
                (let ((json-object-type 'alist)
                      (json-array-type 'vector)
                      (json-key-type 'symbol))
                  (let* ((payload (ai-code-test-mcp--content-text
                                   (ai-code-mcp-dispatch
                                    "tools/call"
                                    `((name . "get_diagnostics")
                                      (arguments . ((uri . ,file-uri)))))))
                         (envelope (json-read-from-string payload))
                         (items (alist-get 'files envelope)))
                    (should (= 1 (length items)))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-envelope-reports-issues ()
  "The get_diagnostics tool should wrap results in an observation envelope."
  (let* ((project-dir (make-temp-file "ai-code-mcp-envelope-issues-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-envelope-issues*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-envelope-issues")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-envelope-issues" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Unused value" :backend 'mock-backend))
              (let* ((payload (ai-code-test-mcp--content-text
                               (ai-code-mcp-dispatch
                                "tools/call"
                                `((name . "get_diagnostics")
                                  (arguments . ((uri . ,file-uri)))))))
                     (envelope (ai-code-test-mcp--read-json payload))
                     (files (alist-get 'files envelope))
                     (actions (alist-get 'next_actions envelope)))
                (should (equal "issues" (alist-get 'status envelope)))
                (should (stringp (alist-get 'summary envelope)))
                (should (= 1 (length files)))
                (should (equal file-uri (alist-get 'uri (aref files 0))))
                (should (vectorp actions))
                (should (> (length actions) 0))
                (should (string-match-p "Unused value" (aref actions 0)))
                (should (vectorp (alist-get 'artifacts envelope)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-envelope-reports-clean ()
  "The get_diagnostics tool should report clean when there are no diagnostics."
  (let* ((project-dir (make-temp-file "ai-code-mcp-envelope-clean-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-envelope-clean*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-envelope-clean")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-envelope-clean" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics nil
              (let* ((payload (ai-code-test-mcp--content-text
                               (ai-code-mcp-dispatch
                                "tools/call"
                                `((name . "get_diagnostics")
                                  (arguments . ((uri . ,file-uri)))))))
                     (envelope (ai-code-test-mcp--read-json payload)))
                (should (equal "clean" (alist-get 'status envelope)))
                (should (= 0 (length (alist-get 'files envelope))))
                (should (= 0 (length (alist-get 'next_actions envelope))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-reports-unavailable-without-backend ()
  "A requested buffer without an active checker must not look clean."
  (let* ((project-dir (make-temp-file "ai-code-mcp-unavailable-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-unavailable*"))
         (ai-code-mcp-diagnostics-backend 'auto)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-unavailable")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode nil)
            (when (boundp 'flycheck-mode)
              (setq-local flycheck-mode nil)))
          (ai-code-mcp-register-session
           "session-unavailable" project-dir session-buffer)
          (let* ((envelope (ai-code-test-mcp--read-json
                            (ai-code-mcp-get-diagnostics file-uri)))
                 (coverage (alist-get 'coverage envelope))
                 (freshness (alist-get 'freshness envelope))
                 (buffers (alist-get 'buffers freshness)))
            (should (equal "unavailable" (alist-get 'status envelope)))
            (should (= 1 (alist-get 'requested_files coverage)))
            (should (= 0 (alist-get 'checked_files coverage)))
            (should (= 1 (alist-get 'unavailable_files coverage)))
            (should (eq :json-false (alist-get 'complete coverage)))
            (should (stringp (alist-get 'observed_at freshness)))
            (should (= 1 (length buffers)))
            (should (equal "unavailable"
                           (alist-get 'state (aref buffers 0))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-reports-incomplete-project-coverage ()
  "A partially checked project must report incomplete coverage, not clean."
  (let* ((project-dir (make-temp-file "ai-code-mcp-incomplete-" t))
         (checked-path (expand-file-name "checked.el" project-dir))
         (unchecked-path (expand-file-name "unchecked.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-incomplete*"))
         (ai-code-mcp-diagnostics-backend 'auto)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-incomplete")
         checked-buffer
         unchecked-buffer)
    (unwind-protect
        (progn
          (with-temp-file checked-path (insert "(message \"checked\")\n"))
          (with-temp-file unchecked-path (insert "(message \"unchecked\")\n"))
          (setq checked-buffer (find-file-noselect checked-path t)
                unchecked-buffer (find-file-noselect unchecked-path t))
          (with-current-buffer checked-buffer
            (setq-local flymake-mode t))
          (with-current-buffer unchecked-buffer
            (setq-local flymake-mode nil)
            (when (boundp 'flycheck-mode)
              (setq-local flycheck-mode nil)))
          (ai-code-mcp-register-session
           "session-incomplete" project-dir session-buffer)
          (ai-code-test-mcp--with-flymake-diagnostics nil
            (let* ((envelope (ai-code-test-mcp--read-json
                              (ai-code-mcp-get-diagnostics)))
                   (coverage (alist-get 'coverage envelope)))
              (should (equal "incomplete" (alist-get 'status envelope)))
              (should (= 2 (alist-get 'requested_files coverage)))
              (should (= 1 (alist-get 'checked_files coverage)))
              (should (= 1 (alist-get 'unavailable_files coverage)))
              (should (eq :json-false (alist-get 'complete coverage))))))
      (when (buffer-live-p checked-buffer)
        (kill-buffer checked-buffer))
      (when (buffer-live-p unchecked-buffer)
        (kill-buffer unchecked-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-diagnostics-baseline-rejects-incomplete-coverage ()
  "An unavailable checker must not create a misleading empty baseline."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-unavailable-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer
          (generate-new-buffer " *ai-code-mcp-baseline-unavailable*"))
         (ai-code-mcp-diagnostics-backend 'auto)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-unavailable")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode nil)
            (when (boundp 'flycheck-mode)
              (setq-local flycheck-mode nil)))
          (ai-code-mcp-register-session
           "session-baseline-unavailable" project-dir session-buffer)
          (let ((envelope (ai-code-test-mcp--read-json
                           (ai-code-mcp-diagnostics-baseline))))
            (should (equal "baseline_unavailable"
                           (alist-get 'status envelope)))
            (should-not (ai-code-mcp--diagnostics-baseline-recorded-p))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-diagnostics-baseline-then-no-new-is-clean ()
  "After recording a baseline, identical diagnostics yield a clean delta."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-clean-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-clean*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-clean")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-clean" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Existing problem"
                       :backend 'mock-backend))
              (let ((baseline (ai-code-test-mcp--read-json
                               (ai-code-test-mcp--content-text
                                (ai-code-mcp-dispatch
                                 "tools/call"
                                 '((name . "diagnostics_baseline")
                                   (arguments . ())))))))
                (should (equal "baseline_recorded"
                               (alist-get 'status baseline))))
              (let ((delta (ai-code-test-mcp--read-json
                            (ai-code-test-mcp--content-text
                             (ai-code-mcp-dispatch
                              "tools/call"
                              '((name . "get_diagnostics")
                                (arguments . ((since . "baseline")))))))))
                (should (equal "clean" (alist-get 'status delta)))
                (should (= 0 (length (alist-get 'files delta))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-diagnostics-baseline-response-omits-files ()
  "Recording a baseline must not echo the full diagnostics list into context.
The baseline is stored server-side, so the tool response only needs a status
and summary; returning every diagnostic would bloat the model context."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-omit-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-omit*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-omit")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-omit" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Existing problem"
                       :backend 'mock-backend))
              (let ((baseline (ai-code-test-mcp--read-json
                               (ai-code-test-mcp--content-text
                                (ai-code-mcp-dispatch
                                 "tools/call"
                                 '((name . "diagnostics_baseline")
                                   (arguments . ())))))))
                ;; The baseline is recorded server-side, not in the response body.
                (should (equal "baseline_recorded"
                               (alist-get 'status baseline)))
                ;; So the response must not echo the project diagnostics list.
                (should (= 0 (length (alist-get 'files baseline))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-diagnostics-baseline-response-includes-next-actions ()
  "The baseline response should carry a structured next action for the harness loop.
Per the observation contract, the follow-up step (edit, then verify with
since=\"baseline\") belongs in `next_actions', not only in the summary prose."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-actions-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-actions*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-actions")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-actions" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Existing problem"
                       :backend 'mock-backend))
              (let* ((baseline (ai-code-test-mcp--read-json
                                (ai-code-test-mcp--content-text
                                 (ai-code-mcp-dispatch
                                  "tools/call"
                                  '((name . "diagnostics_baseline")
                                    (arguments . ()))))))
                     (actions (alist-get 'next_actions baseline)))
                (should (equal "baseline_recorded" (alist-get 'status baseline)))
                ;; The harness's follow-up step is exposed as a structured action.
                (should (> (length actions) 0))
                (should (string-match-p "since=\"baseline\"" (aref actions 0)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-diagnostics-truncation-note-is-context-aware ()
  "The truncation note must not circularly suggest since=\"baseline\" in a delta
report (the caller already uses it); it points to per-file (uri) narrowing
instead.  The current report may still offer since=\"baseline\" to focus on
newly introduced diagnostics."
  (let* ((ai-code-mcp-diagnostics-max-report-diagnostics 1)
         (entries (list `((uri . "file:///tmp/a.el")
                          (diagnostics . ,(vector
                                           (ai-code-mcp--make-diagnostic 1 0 1 1 'warning "checker" "one")
                                           (ai-code-mcp--make-diagnostic 2 0 2 1 'warning "checker" "two"))))))
         (delta-summary (alist-get 'summary
                                   (ai-code-mcp--diagnostics-envelope entries 'delta)))
         (current-summary (alist-get 'summary
                                     (ai-code-mcp--diagnostics-envelope entries 'current))))
    ;; Both reports are truncated and point to per-file (uri) narrowing.
    (should (string-match-p "uri" delta-summary))
    (should (string-match-p "uri" current-summary))
    ;; The delta note must NOT tell the caller to use since="baseline" again.
    (should-not (string-match-p "since=\"baseline\"" delta-summary))
    ;; The current note may still offer since="baseline" (to focus on regressions).
    (should (string-match-p "since=\"baseline\"" current-summary))))

(ert-deftest ai-code-test-mcp-diagnostics-max-report-type-is-non-negative ()
  "The diagnostics cap customization should restrict input to non-negative integers.
A negative maximum is meaningless and would silently hide every diagnostic."
  (let ((type (get 'ai-code-mcp-diagnostics-max-report-diagnostics 'custom-type)))
    (should (memq 'natnum (flatten-tree type)))
    (should-not (memq 'integer (flatten-tree type)))))

(ert-deftest ai-code-test-mcp-diagnostics-envelope-truncates-large-reports ()
  "The diagnostics envelope caps `files' so a large report cannot overflow context."
  (let* ((ai-code-mcp-diagnostics-max-report-diagnostics 2)
         (entries
          (list `((uri . "file:///tmp/a.el")
                  (diagnostics . ,(vector
                                   (ai-code-mcp--make-diagnostic 1 0 1 1 'warning "checker" "one")
                                   (ai-code-mcp--make-diagnostic 2 0 2 1 'warning "checker" "two")
                                   (ai-code-mcp--make-diagnostic 3 0 3 1 'warning "checker" "three"))))
                `((uri . "file:///tmp/b.el")
                  (diagnostics . ,(vector
                                   (ai-code-mcp--make-diagnostic 1 0 1 1 'error "checker" "four"))))))
         (envelope (ai-code-mcp--diagnostics-envelope entries 'current))
         (files (alist-get 'files envelope))
         (shown (apply #'+ (mapcar (lambda (entry)
                                     (length (alist-get 'diagnostics entry)))
                                   (append files nil))))
         (summary (alist-get 'summary envelope))
         (actions (alist-get 'next_actions envelope)))
    ;; Only the first `limit' diagnostics are listed (and actions follow them) ...
    (should (= 2 shown))
    (should (= 2 (length actions)))
    ;; ... while the true totals and the truncation are reported in the summary.
    (should (string-match-p "4 diagnostic" summary))
    (should (string-match-p "2 of 4" summary))))

(ert-deftest ai-code-test-mcp-diagnostics-baseline-summary-reports-top-sources ()
  "The baseline summary names the dominant diagnostic sources without listing them.
This keeps a useful signal about what produces the baseline noise even though
the full diagnostics list is intentionally omitted from the response."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-sources-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-sources*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-sources")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-sources" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (point-min)
                       :type :warning :text "style one" :backend 'checkdoc)
                      (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (point-min)
                       :type :warning :text "style two" :backend 'checkdoc)
                      (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (point-min)
                       :type :error :text "compile one" :backend 'byte-compile))
              (let ((summary (alist-get
                              'summary
                              (ai-code-test-mcp--read-json
                               (ai-code-test-mcp--content-text
                                (ai-code-mcp-dispatch
                                 "tools/call"
                                 '((name . "diagnostics_baseline")
                                   (arguments . ()))))))))
                (should (string-match-p "Top sources:" summary))
                (should (string-match-p "checkdoc (2)" summary))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-since-baseline-reports-regression ()
  "Diagnostics that appear after the baseline are reported as a regression."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-regression-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-regression*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-regression")
         (existing (make-ai-code-test-mcp-mock-diagnostic
                    :beg (point-min) :end (point-min)
                    :type :warning :text "Existing problem"
                    :backend 'mock-backend))
         (introduced (make-ai-code-test-mcp-mock-diagnostic
                      :beg (point-min) :end (point-min)
                      :type :error :text "New problem"
                      :backend 'mock-backend))
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-regression" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics (list existing)
              (ai-code-mcp-dispatch
               "tools/call"
               '((name . "diagnostics_baseline")
                 (arguments . ()))))
            (ai-code-test-mcp--with-flymake-diagnostics (list existing introduced)
              (let* ((delta (ai-code-test-mcp--read-json
                             (ai-code-test-mcp--content-text
                              (ai-code-mcp-dispatch
                               "tools/call"
                               '((name . "get_diagnostics")
                                 (arguments . ((since . "baseline"))))))))
                     (files (alist-get 'files delta))
                     (actions (alist-get 'next_actions delta)))
                (should (equal "regression" (alist-get 'status delta)))
                (should (= 1 (length files)))
                (should (= 1 (length (alist-get 'diagnostics (aref files 0)))))
                (should (equal "New problem"
                               (alist-get 'message
                                          (aref (alist-get 'diagnostics
                                                           (aref files 0))
                                                0))))
                (should (string-match-p "New problem" (aref actions 0)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-since-baseline-counts-duplicates ()
  "A duplicate diagnostic beyond the baseline count should be a regression."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-duplicates-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-duplicates*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-duplicates")
         (existing (make-ai-code-test-mcp-mock-diagnostic
                    :beg (point-min) :end (point-min)
                    :type :warning :text "Repeated problem"
                    :backend 'mock-backend))
         (duplicate (make-ai-code-test-mcp-mock-diagnostic
                     :beg (point-min) :end (point-min)
                     :type :warning :text "Repeated problem"
                     :backend 'mock-backend))
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-duplicates" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics (list existing)
              (ai-code-mcp-dispatch
               "tools/call"
               '((name . "diagnostics_baseline")
                 (arguments . ()))))
            (ai-code-test-mcp--with-flymake-diagnostics (list existing duplicate)
              (let* ((delta (ai-code-test-mcp--read-json
                             (ai-code-test-mcp--content-text
                              (ai-code-mcp-dispatch
                               "tools/call"
                               '((name . "get_diagnostics")
                                 (arguments . ((since . "baseline"))))))))
                     (files (alist-get 'files delta)))
                (should (equal "regression" (alist-get 'status delta)))
                (should (= 1 (length files)))
                (should (= 1 (length (alist-get 'diagnostics (aref files 0)))))
                (should (equal "Repeated problem"
                               (alist-get 'message
                                          (aref (alist-get 'diagnostics
                                                           (aref files 0))
                                                0))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-unregister-session-clears-diagnostics-baseline ()
  "Unregistering a session should free its recorded diagnostics baseline."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
        (session-id "session-cleanup")
        (buffer (generate-new-buffer " *ai-code-mcp-cleanup*"))
        (project-dir (make-temp-file "ai-code-mcp-cleanup-" t)))
    (unwind-protect
        (progn
          (ai-code-mcp-register-session session-id project-dir buffer)
          (puthash session-id (make-hash-table :test 'equal)
                   ai-code-mcp--diagnostics-baselines)
          (should (gethash session-id ai-code-mcp--diagnostics-baselines))
          (ai-code-mcp-unregister-session session-id)
          (should-not (gethash session-id ai-code-mcp--diagnostics-baselines)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-since-baseline-without-baseline-reports-no-baseline ()
  "Using since=\"baseline\" before recording a baseline must not report regressions."
  (let* ((project-dir (make-temp-file "ai-code-mcp-no-baseline-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-no-baseline*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-no-baseline")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-no-baseline" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Existing problem"
                       :backend 'mock-backend))
              (let* ((delta (ai-code-test-mcp--read-json
                             (ai-code-test-mcp--content-text
                              (ai-code-mcp-dispatch
                               "tools/call"
                               '((name . "get_diagnostics")
                                 (arguments . ((since . "baseline"))))))))
                     (actions (alist-get 'next_actions delta)))
                (should (equal "no_baseline" (alist-get 'status delta)))
                (should (= 0 (length (alist-get 'files delta))))
                (should (> (length actions) 0))
                (should (string-match-p "diagnostics_baseline" (aref actions 0)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-since-baseline-canonicalizes-uri ()
  "Per-file delta should match the baseline regardless of the request URI form."
  (let* ((project-dir (make-temp-file "ai-code-mcp-baseline-uri-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (localhost-uri (concat "file://localhost" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-baseline-uri*"))
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-baseline-uri")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(message \"alpha\")\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t)
            (ai-code-mcp-register-session
             "session-baseline-uri" project-dir session-buffer)
            (ai-code-test-mcp--with-flymake-diagnostics
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min) :end (line-end-position)
                       :type :warning :text "Existing problem"
                       :backend 'mock-backend))
              ;; Baseline is recorded via the project scan (canonical file:// URIs).
              (ai-code-mcp-dispatch
               "tools/call"
               '((name . "diagnostics_baseline")
                 (arguments . ())))
              ;; Query the delta for the same file using a non-canonical localhost URI.
              (let ((delta (ai-code-test-mcp--read-json
                            (ai-code-test-mcp--content-text
                             (ai-code-mcp-dispatch
                              "tools/call"
                              `((name . "get_diagnostics")
                                (arguments . ((uri . ,localhost-uri)
                                              (since . "baseline")))))))))
                (should (equal "clean" (alist-get 'status delta)))
                (should (= 0 (length (alist-get 'files delta))))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-project-info-uses-session-project-dir ()
  "Project info should report the session project directory."
  (let* ((project-dir (make-temp-file "ai-code-mcp-project-info-" t))
         (file-a (expand-file-name "a.el" project-dir))
         (file-b (expand-file-name "nested/b.el" project-dir))
         (buffer (generate-new-buffer " *ai-code-mcp-project-info*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-2"))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file-b) t)
          (with-temp-file file-a (insert "(message \"a\")\n"))
          (with-temp-file file-b (insert "(message \"b\")\n"))
          (ai-code-mcp-register-session "session-2" project-dir buffer)
          (let ((result (ai-code-mcp-project-info)))
            (should (string-match-p (regexp-quote project-dir) result))
            (should (string-match-p "Files: 2" result))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-imenu-list-symbols-returns-symbol-lines ()
  "Imenu tool should return named symbols with file-relative line numbers."
  (let* ((project-dir (make-temp-file "ai-code-mcp-imenu-" t))
         (file-path (expand-file-name "sample.el" project-dir)))
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert "(defun alpha ()\n  t)\n\n")
            (insert "(defun beta ()\n  nil)\n"))
          (let ((result (ai-code-mcp-imenu-list-symbols file-path)))
            (should (member "sample.el:1: alpha" result))
            (should (member "sample.el:4: beta" result))))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-server-source-requires-seq-explicitly ()
  "The MCP server source should declare its seq dependency explicitly."
  (with-temp-buffer
    (insert-file-contents "ai-code-mcp-server.el")
    (goto-char (point-min))
    (should (search-forward "(require 'seq)" nil t))))

(ert-deftest ai-code-test-mcp-buffer-query-returns-selected-buffer-lines ()
  "Buffer query should return the requested line range from a live buffer."
  (let ((buffer (generate-new-buffer " *ai-code-mcp-buffer-query*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "alpha\nbeta\ngamma\ndelta\n")
          (should (equal "beta\ngamma"
                         (ai-code-mcp-buffer-query
                          (buffer-name buffer)
                          2
                          2))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest ai-code-test-mcp-buffer-query-preserves-trailing-whitespace ()
  "Buffer query should preserve trailing whitespace in the selected text."
  (let ((buffer (generate-new-buffer " *ai-code-mcp-buffer-query-whitespace*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "alpha\nbeta  \n")
          (should (equal "beta  "
                         (ai-code-mcp-buffer-query
                          (buffer-name buffer)
                          2
                          1))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest ai-code-test-mcp-buffer-query-requires-positive-line-range ()
  "Buffer query should reject non-positive line range arguments."
  (let ((buffer (generate-new-buffer " *ai-code-mcp-buffer-query-range*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "alpha\nbeta\n")
          (should-error
           (ai-code-mcp-buffer-query (buffer-name buffer) 0 1))
          (should-error
           (ai-code-mcp-buffer-query (buffer-name buffer) 1 0)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))


(ert-deftest ai-code-test-mcp-buffer-query-exact-unsaved-region ()
  "Return a precise multi-line slice from the live, unsaved buffer."
  (with-temp-buffer
    (insert "alpha\nbeta\ngamma\n")
    (should (equal "eta\nga"
                   (ai-code-mcp-buffer-query
                    (buffer-name) 2 nil 1 3 2)))))

(ert-deftest ai-code-test-mcp-buffer-query-exact-range-rejects-invalid ()
  "Reject incomplete and out-of-range coordinates without modifying text."
  (with-temp-buffer
    (insert "abc\ndef\n")
    (should-error
     (ai-code-mcp-buffer-query (buffer-name) 1 nil 0 4 0)
     :type 'user-error)
    (should-error
     (ai-code-mcp-buffer-query (buffer-name) 1 nil 0 1 99)
     :type 'user-error)
    (should-error
     (ai-code-mcp-buffer-query (buffer-name) 1 2 0 2 1)
     :type 'user-error)))

(ert-deftest ai-code-test-mcp-buffer-query-explicit-truncation ()
  "Respect an optional character budget and label incomplete output."
  (with-temp-buffer
    (insert "abcdefgh")
    (should (equal "abc\n[truncated; request a smaller buffer range]"
                   (ai-code-mcp-buffer-query
                    (buffer-name) nil nil nil nil nil 3)))))

(ert-deftest ai-code-test-mcp-editor-state-identifies-stale-snapshot ()
  "Report a changed buffer without changing its original prompt position."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (ai-code-mcp--current-session-id "stale-snapshot"))
    (with-temp-buffer
      (insert "first\n")
      (ai-code-mcp-register-session "stale-snapshot" default-directory
                                    (current-buffer))
      (let* ((before (ai-code-test-mcp--read-json
                      (ai-code-mcp-editor-state))))
        (should (eq :json-false (alist-get 'snapshot_stale before)))
        (should (numberp (alist-get 'snapshot_captured_at before)))
        (insert "second\n")
        (let ((after (ai-code-test-mcp--read-json
                      (ai-code-mcp-editor-state))))
          (should (eq t (alist-get 'snapshot_stale after)))
          (should (= (alist-get 'snapshot_modification_tick before)
                     (alist-get 'snapshot_modification_tick after)))
          (should (> (alist-get 'current_modification_tick after)
                     (alist-get 'snapshot_modification_tick after)))))
      (ai-code-mcp-unregister-session "stale-snapshot"))))

(ert-deftest ai-code-test-mcp-editor-state-narrowed-region-round-trips ()
  "Selection coordinates from a narrowed buffer must read back the selection."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (ai-code-mcp--current-session-id "narrowed-region"))
    (with-temp-buffer
      (insert "one\ntwo\nthree\nfour\n")
      (goto-char (point-min))
      (forward-line 2)
      (narrow-to-region (point) (point-max))
      (forward-char 1)
      (set-mark (point))
      (forward-line 1)
      (forward-char 2)
      (ai-code-mcp-register-session "narrowed-region" default-directory
                                    (current-buffer))
      (let* ((payload (ai-code-test-mcp--read-json (ai-code-mcp-editor-state)))
             (region (alist-get 'region payload))
             (start (alist-get 'start region))
             (end (alist-get 'end region)))
        (should (= 4 (alist-get 'line payload)))
        (should (equal "hree\nfo"
                       (ai-code-mcp-buffer-query
                        (buffer-name)
                        (alist-get 'line start) nil (alist-get 'column start)
                        (alist-get 'line end) (alist-get 'column end)))))
      (ai-code-mcp-unregister-session "narrowed-region"))))

(ert-deftest ai-code-test-mcp-get-project-files-returns-relative-project-paths ()
  "Project files should list regular files relative to the session project root."
  (let* ((project-dir (make-temp-file "ai-code-mcp-project-files-" t))
         (file-a (expand-file-name "alpha.el" project-dir))
         (file-b (expand-file-name "nested/beta.el" project-dir))
         (buffer (generate-new-buffer " *ai-code-mcp-project-files*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-project-files"))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file-b) t)
          (with-temp-file file-a
            (insert "(message \"alpha\")\n"))
          (with-temp-file file-b
            (insert "(message \"beta\")\n"))
          (ai-code-mcp-register-session "session-project-files" project-dir buffer)
          (should (equal '("alpha.el" "nested/beta.el")
                         (sort (ai-code-mcp-get-project-files) #'string<))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-project-files-skips-hidden-directories ()
  "Project files should skip hidden directories such as .git."
  (let* ((project-dir (make-temp-file "ai-code-mcp-project-files-hidden-" t))
         (file-a (expand-file-name "alpha.el" project-dir))
         (file-b (expand-file-name "nested/beta.el" project-dir))
         (hidden-file (expand-file-name ".git/HEAD" project-dir))
         (buffer (generate-new-buffer " *ai-code-mcp-project-files-hidden*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-project-files-hidden"))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file-b) t)
          (make-directory (file-name-directory hidden-file) t)
          (with-temp-file file-a
            (insert "(message \"alpha\")\n"))
          (with-temp-file file-b
            (insert "(message \"beta\")\n"))
          (with-temp-file hidden-file
            (insert "ref: refs/heads/main\n"))
          (ai-code-mcp-register-session
           "session-project-files-hidden"
           project-dir
           buffer)
          (should (equal '("alpha.el" "nested/beta.el")
                         (sort (ai-code-mcp-get-project-files) #'string<))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-project-buffers-lists-open-buffers-in-project ()
  "Project buffers should include file-visiting buffers under the active project."
  (let* ((project-dir (make-temp-file "ai-code-mcp-project-buffers-" t))
         (project-file (expand-file-name "alpha.el" project-dir))
         (other-dir (make-temp-file "ai-code-mcp-other-project-" t))
         (other-file (expand-file-name "other.el" other-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-project-buffers*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-project-buffers")
         project-buffer
         other-buffer)
    (unwind-protect
        (progn
          (with-temp-file project-file
            (insert "(message \"project\")\n"))
          (with-temp-file other-file
            (insert "(message \"other\")\n"))
          (setq project-buffer (find-file-noselect project-file t)
                other-buffer (find-file-noselect other-file t))
          (ai-code-mcp-register-session
           "session-project-buffers"
           project-dir
           session-buffer)
          (let ((result (ai-code-mcp-get-project-buffers)))
            (should (seq-some
                     (lambda (entry)
                       (equal project-file (alist-get 'file entry)))
                     result))
            (should-not (seq-some
                         (lambda (entry)
                           (equal other-file (alist-get 'file entry)))
                         result))))
      (when (buffer-live-p project-buffer)
        (kill-buffer project-buffer))
      (when (buffer-live-p other-buffer)
        (kill-buffer other-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t)
      (delete-directory other-dir t))))

(defmacro ai-code-test-mcp--with-reference-buffer (text &rest body)
  "Evaluate BODY in a file buffer containing TEXT with a position-aware backend."
  (declare (indent 1))
  `(let* ((file-path (make-temp-file "ai-code-references-" nil ".el"))
          (buffer (find-file-noselect file-path))
          queried)
     (unwind-protect
         (with-current-buffer buffer
           (emacs-lisp-mode)
           (insert ,text)
           (goto-char (point-min))
           (cl-letf (((symbol-function 'xref-find-backend)
                      (lambda () 'position-aware))
                     ((symbol-function 'xref-backend-identifier-at-point)
                      (lambda (_backend)
                        (when-let ((name (thing-at-point 'symbol t)))
                          (propertize name 'reference-position (point)))))
                     ((symbol-function 'xref-backend-references)
                      (lambda (_backend identifier)
                        (setq queried
                              (list (substring-no-properties identifier)
                                    (point)
                                    (get-text-property
                                     0 'reference-position identifier)))
                        (list (xref-make "reference"
                                         (xref-make-file-location file-path 1 0))))))
             ,@body))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-file file-path))))

(ert-deftest ai-code-test-mcp-references-resolve-requested-symbol-not-point ()
  "A request for bar must not query foo or discard the backend identifier."
  (ai-code-test-mcp--with-reference-buffer "foo\n;; bar\n\"bar\"\nfoobar\nbar\n"
    (let ((original-point (point)))
      (should (ai-code-mcp-xref-find-references "bar" file-path))
      (should (equal (car queried) "bar"))
      (should (= (cadr queried) (- (point-max) 4)))
      (should (= (cadr queried) (caddr queried)))
      (should (= (point) original-point)))))

(ert-deftest ai-code-test-mcp-references-require-location-for-ambiguous-symbol ()
  "Repeated identifiers must not silently select the wrong binding."
  (ai-code-test-mcp--with-reference-buffer "foo\nbar\nbar\n"
    (should-error (ai-code-mcp-xref-find-references "bar" file-path)
                  :type 'user-error)
    (should-not queried)))

(ert-deftest ai-code-test-mcp-references-use-explicit-location ()
  "An explicit line and column must disambiguate a repeated identifier."
  (ai-code-test-mcp--with-reference-buffer "foo\nbar\nbar\n"
    (ai-code-mcp-xref-find-references "bar" file-path 3 1)
    (should (equal (car queried) "bar"))
    (should (= (cadr queried) 10))
    (should (= (caddr queried) 10))
    (should (= (point) (point-min)))))

(ert-deftest ai-code-test-mcp-references-reject-missing-or-wrong-symbol ()
  "Invalid locations must fail before asking a position-sensitive backend."
  (ai-code-test-mcp--with-reference-buffer "foo\n;; bar\n\"bar\"\n"
    (dolist (location '((1 0) (2 3) (3 1) (0 0) (99 0) (1 -1) (1 99) (1)))
      (should-error (apply #'ai-code-mcp-xref-find-references
                           "bar" file-path location)
                    :type 'user-error))
    (should-not queried)))

(ert-deftest ai-code-test-mcp-references-query-absent-identifier-by-name ()
  "An identifier absent from the context file is queried by name as before."
  (ai-code-test-mcp--with-reference-buffer "foo\n;; bar\n"
    (ai-code-mcp-xref-find-references "bar" file-path)
    (should (equal queried (list "bar" (point-min) nil)))))

(ert-deftest ai-code-test-mcp-references-eglot-rejects-absent-identifier ()
  "Eglot ignores the identifier string, so an absent one must not query point."
  (ai-code-test-mcp--with-reference-buffer "foo\n"
    (cl-letf (((symbol-function 'xref-find-backend) (lambda () 'eglot)))
      (should-error (ai-code-mcp-xref-find-references "bar" file-path)
                    :type 'user-error))
    (should-not queried)))

(ert-deftest ai-code-test-mcp-references-column-uses-display-column ()
  "Columns follow `editor_state', which reports tabs expanded."
  (ai-code-test-mcp--with-reference-buffer "foo\n\tbar\nbar\n"
    (setq-local tab-width 8)
    (ai-code-mcp-xref-find-references "bar" file-path 2 8)
    (should (equal queried (list "bar" 6 6)))))

(ert-deftest ai-code-test-mcp-references-line-without-column ()
  "A line alone selects the identifier's unique code occurrence on that line."
  (ai-code-test-mcp--with-reference-buffer "foo\n  bar \"bar\"\nbar bar\n"
    (ai-code-mcp-xref-find-references "bar" file-path 2)
    (should (equal queried (list "bar" 7 7)))
    (setq queried nil)
    (should-error (ai-code-mcp-xref-find-references "bar" file-path 3)
                  :type 'user-error)
    (should-not queried)))

(ert-deftest ai-code-test-mcp-references-select-backend-at-target ()
  "The xref backend must be chosen at the requested symbol, not at point."
  (ai-code-test-mcp--with-reference-buffer "foo\nbar\n"
    (cl-letf (((symbol-function 'xref-find-backend)
               (lambda () (and (looking-at "bar") 'position-aware))))
      (ai-code-mcp-xref-find-references "bar" file-path))
    (should (equal queried (list "bar" 5 5)))))

(ert-deftest ai-code-test-mcp-references-preserve-restriction-and-point ()
  "Querying another part of a narrowed file must restore the editor state."
  (ai-code-test-mcp--with-reference-buffer "foo\nbar\n"
    (narrow-to-region 1 4)
    (goto-char 2)
    (ai-code-mcp-xref-find-references "bar" file-path)
    (should (equal (car queried) "bar"))
    (should (= (caddr queried) 5))
    (should (= (point) 2))
    (should (= (point-min) 1))
    (should (= (point-max) 4))))

(ert-deftest ai-code-test-mcp-references-eglot-request-uses-target-position ()
  "The real Eglot backend must build its LSP request at the requested symbol."
  (skip-unless (require 'eglot nil t))
  (let* ((file-path (make-temp-file "ai-code-eglot-references-" nil ".c"))
         (buffer (find-file-noselect file-path))
         request)
    (unwind-protect
        (with-current-buffer buffer
          (c-mode)
          (insert "int foo;\nint bar;\n")
          (goto-char (point-min))
          (search-forward "foo")
          (let ((original-point (point)))
            (cl-letf (((symbol-function 'xref-find-backend) (lambda () 'eglot))
                      ((symbol-function 'eglot--server-capable-or-lose) #'ignore)
                      ((symbol-function 'eglot-server-capable)
                       (lambda (&rest _) t))
                      ((symbol-function 'eglot--current-server-or-lose) #'ignore)
                      ;; Newer Eglot flushes document changes before sending
                      ;; a request; this test has no live server to sync.
                      ((symbol-function 'eglot--signal-textDocument/didChange)
                       #'ignore)
                      ((symbol-function 'jsonrpc-request)
                       (lambda (_server method params &rest _)
                         (setq request (list method params))
                         [])))
              (ai-code-mcp-xref-find-references "bar" file-path))
            (should (eq (car request) :textDocument/references))
            (should (equal (plist-get (cadr request) :position)
                           '(:line 1 :character 4)))
            (should (= (point) original-point))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file file-path))))

(ert-deftest ai-code-test-mcp-xref-find-definitions-at-point-uses-location-context ()
  "Definitions-at-point should resolve via the xref backend at a file location."
  (let* ((project-dir (make-temp-file "ai-code-mcp-xref-defs-" t))
         (file-path (expand-file-name "defs.el" project-dir))
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert "(defun alpha ()\n")
            (insert "  (beta))\n\n")
            (insert "(defun beta ()\n")
            (insert "  t)\n"))
          (cl-letf (((symbol-function 'xref-find-backend)
                     (lambda () 'mock-backend))
                    ((symbol-function 'xref-backend-identifier-at-point)
                     (lambda (_backend) "beta"))
                    ((symbol-function 'xref-backend-definitions)
                     (lambda (_backend identifier)
                       (list (xref-make
                              (format "%s definition" identifier)
                              (xref-make-file-location file-path 4 0))))))
            (should (equal '("defs.el:4: beta definition")
                           (ai-code-mcp-xref-find-definitions-at-point
                            file-path
                            2
                            3))))
          (setq visited-buffer (find-buffer-visiting file-path)))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-display-path-keeps-external-sibling-absolute ()
  "Display path should keep sibling paths outside the project absolute."
  (let* ((project-dir (make-temp-file "ai-code-mcp-display-path-" t))
         (sibling-dir (concat project-dir "-sibling"))
         (external-file (expand-file-name "other.el" sibling-dir))
         (buffer (generate-new-buffer " *ai-code-mcp-display-path*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-display-path"))
    (unwind-protect
        (progn
          (make-directory sibling-dir t)
          (with-temp-file external-file
            (insert "(message \"other\")\n"))
          (ai-code-mcp-register-session "session-display-path" project-dir buffer)
          (should (equal (expand-file-name external-file)
                         (ai-code-mcp--display-path external-file))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (let ((visited-buffer (find-buffer-visiting external-file)))
        (when (buffer-live-p visited-buffer)
          (kill-buffer visited-buffer)))
      (delete-directory project-dir t)
      (delete-directory sibling-dir t))))

(ert-deftest ai-code-test-mcp-format-xref-item-preserves-external-absolute-path ()
  "Xref items outside the project should keep their absolute file path."
  (let* ((project-dir (make-temp-file "ai-code-mcp-xref-project-" t))
         (external-dir (make-temp-file "ai-code-mcp-xref-external-" t))
         (external-file (expand-file-name "index.el" external-dir))
         (buffer (generate-new-buffer " *ai-code-mcp-xref-format*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-xref-format"))
    (unwind-protect
        (progn
          (with-temp-file external-file
            (insert "(message \"external\")\n"))
          (ai-code-mcp-register-session "session-xref-format" project-dir buffer)
          (should (equal
                   (format "%s:1: external summary"
                           (expand-file-name external-file))
                   (ai-code-mcp--format-xref-item
                    (xref-make
                     "external summary"
                     (xref-make-file-location external-file 1 0))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (let ((visited-buffer (find-buffer-visiting external-file)))
        (when (buffer-live-p visited-buffer)
          (kill-buffer visited-buffer)))
      (delete-directory project-dir t)
      (delete-directory external-dir t))))

(ert-deftest ai-code-test-mcp-key-binding-uses-live-major-map ()
  "Key lookup reports the effective local binding without executing it."
  (with-temp-buffer
    (emacs-lisp-mode)
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "C-c C-z") #'ignore)
    (let* ((payload (ai-code-test-mcp--read-json
                     (ai-code-mcp-get-key-binding-info
                      "C-c C-z" (buffer-name))))
           (source (alist-get 'source payload)))
      (should (eq t (alist-get 'bound payload)))
      (should (equal "ignore" (alist-get 'effective_command payload)))
      (should (equal "major-mode" (alist-get 'kind source)))
      (should (equal "emacs-lisp-mode" (alist-get 'mode source))))))

(ert-deftest ai-code-test-mcp-key-binding-unknown-buffer-is-an-error ()
  "An explicitly named missing buffer must not silently fall back."
  (should-error
   (ai-code-mcp-get-key-binding-info
    "C-c C-z" " *ai-code-nonexistent-binding-buffer*")
   :type 'user-error))

(ert-deftest ai-code-test-mcp-key-binding-uses-session-source ()
  "An agent-focused window must not change the default lookup buffer."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (source (generate-new-buffer " *ai-code-key-source*"))
        (ai-code-mcp--current-session-id "key-inspection"))
    (unwind-protect
        (progn
          (with-current-buffer source
            (emacs-lisp-mode)
            (use-local-map (copy-keymap (current-local-map)))
            (local-set-key (kbd "C-c C-z") #'ignore))
          (ai-code-mcp-register-session "key-inspection" default-directory source)
          (with-temp-buffer
            (let* ((payload (ai-code-test-mcp--read-json
                             (ai-code-mcp-get-key-binding-info "C-c C-z"))))
              (should (equal (buffer-name source)
                             (alist-get 'buffer_name payload)))
              (should (equal "ignore"
                             (alist-get 'effective_command payload))))))
      (ai-code-mcp-unregister-session "key-inspection")
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest ai-code-test-mcp-key-binding-honors-default-binding-source ()
  "A default [t] binding is reported from the map that supplies it."
  (with-temp-buffer
    (let* ((map (make-sparse-keymap))
           (_ (define-key map [t] #'ignore))
           (overriding-local-map map)
           (payload (ai-code-test-mcp--read-json
                     (ai-code-mcp-get-key-binding-info "C-f" (buffer-name))))
           (source (alist-get 'source payload)))
      (should (equal "ignore" (alist-get 'effective_command payload)))
      (should (equal "ignore" (alist-get 'binding payload)))
      (should-not (equal "global" (alist-get 'kind source))))))

(ert-deftest ai-code-test-mcp-key-binding-dead-session-source-is-unavailable ()
  "A killed prompt source must not fall back to an unrelated buffer."
  (let ((ai-code-mcp--sessions (make-hash-table :test 'equal))
        (source (generate-new-buffer " *ai-code-key-dead-source*"))
        (ai-code-mcp--current-session-id "key-inspection-dead"))
    (unwind-protect
        (progn
          (ai-code-mcp-register-session
           "key-inspection-dead" default-directory source)
          (kill-buffer source)
          (let ((payload (ai-code-test-mcp--read-json
                          (ai-code-mcp-get-key-binding-info "C-f"))))
            (should (eq :json-false (alist-get 'ok payload)))
            (should (equal "unavailable" (alist-get 'status payload)))))
      (ai-code-mcp-unregister-session "key-inspection-dead")
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest ai-code-test-mcp-envelope-wraps-record-lists-as-items ()
  "A list of record alists is not a JSON object; wrap it as items."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda () '(((name . "a.el") (modified . :json-false))
                            ((name . "b.el") (modified . t))))
     :name "envelope_records"
     :description "Return a list of records."
     :args nil)
    (let* ((result (ai-code-mcp-dispatch
                    "tools/call"
                    '((name . "envelope_records") (arguments . ()))))
           (structured (alist-get 'structuredContent result)))
      (should (eq t (alist-get 'ok structured)))
      (should (= 2 (length (alist-get 'items structured))))
      (should (equal "a.el"
                     (alist-get 'name
                                (aref (alist-get 'items structured) 0)))))))

(ert-deftest ai-code-test-mcp-envelope-wraps-plain-text-and-advertises-schema ()
  "Plain text results become an object envelope with a declared schema."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-builtins-setup)
    (let* ((tools (alist-get 'tools (ai-code-mcp-dispatch "tools/list")))
           (project-tool (seq-find
                          (lambda (tool)
                            (equal "project_info" (alist-get 'name tool)))
                          tools))
           (schema (alist-get 'outputSchema project-tool)))
      (should (equal "object" (alist-get 'type schema)))
      (should (alist-get 'ok (alist-get 'properties schema))))
    (let* ((result (ai-code-mcp-dispatch
                    "tools/call"
                    '((name . "project_info") (arguments . ()))))
           (structured (alist-get 'structuredContent result)))
      (should (eq t (alist-get 'ok structured)))
      (should (stringp (alist-get 'text structured))))))

(ert-deftest ai-code-test-mcp-buffer-query-default-cap-truncates ()
  "Whole-buffer reads without max_chars use the default cap; ranges do not."
  (let ((ai-code-mcp-buffer-query-default-max-chars 10))
    (with-temp-buffer
      (insert "0123456789ABCDEF\nSECOND LINE\n")
      (should (equal "0123456789\n[truncated; request a smaller buffer range]"
                     (ai-code-mcp-buffer-query (buffer-name))))
      (should (equal "0123456789ABCDEF\nSECOND LINE"
                     (ai-code-mcp-buffer-query (buffer-name) 1 2)))
      (should (equal "0123456789ABCDEF"
                     (ai-code-mcp-buffer-query (buffer-name) 1 nil 0 1 16)))))
  (let ((ai-code-mcp-buffer-query-default-max-chars 0))
    (with-temp-buffer
      (insert "abc")
      (should-error (ai-code-mcp-buffer-query (buffer-name))
                    :type 'user-error))))

(ert-deftest ai-code-test-mcp-get-project-files-truncates-with-marker ()
  "Project file reports are capped with a marker naming the true total."
  (let* ((project-dir (make-temp-file "ai-code-mcp-project-files-cap-" t))
         (buffer (generate-new-buffer " *ai-code-mcp-project-files-cap*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-project-files-cap")
         (ai-code-mcp-project-files-max-report 2))
    (unwind-protect
        (progn
          (dolist (name '("a.el" "b.el" "c.el"))
            (with-temp-file (expand-file-name name project-dir)
              (insert "(message \"x\")\n")))
          (ai-code-mcp-register-session
           "session-project-files-cap" project-dir buffer)
          (let ((files (ai-code-mcp-get-project-files)))
            (should (= 3 (length files)))
            (should (string-match-p
                     "\\[truncated: showing 2 of 3 project files\\]"
                     (car (last files))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-project-files-fallback-skips-directory-symlinks ()
  "The fallback walker must not follow directory symlinks.
A link back to an ancestor would otherwise recurse until the OS
symlink limit (exponentially with several links, freezing Emacs),
and a link to an external tree would count files outside the project."
  (let* ((project-dir (make-temp-file "ai-code-mcp-symlink-project-" t))
         (outside-dir (make-temp-file "ai-code-mcp-symlink-outside-" t))
         (project-find-functions nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" project-dir))
          (dolist (file (list (expand-file-name "a.el" project-dir)
                              (expand-file-name "sub/b.el" project-dir)
                              (expand-file-name "x.el" outside-dir)))
            (with-temp-file file (insert "(message \"x\")\n")))
          (make-symbolic-link ".." (expand-file-name "sub/up" project-dir))
          (make-symbolic-link outside-dir
                              (expand-file-name "ext" project-dir))
          (should (= 2 (ai-code-mcp--count-project-files project-dir)))
          (should (equal '("a.el" "b.el")
                         (sort (mapcar #'file-name-nondirectory
                                       (ai-code-mcp--project-files
                                        project-dir))
                               #'string<))))
      (delete-directory project-dir t)
      (delete-directory outside-dir t))))

(ert-deftest ai-code-test-mcp-envelope-wraps-empty-list-as-empty-items ()
  "An empty list result keeps the items shape instead of a null value."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-make-tool
     :function (lambda () nil)
     :name "envelope_empty"
     :description "Return no records."
     :args nil)
    (let ((structured (alist-get 'structuredContent
                                 (ai-code-mcp-dispatch
                                  "tools/call"
                                  '((name . "envelope_empty")
                                    (arguments . ()))))))
      (should (eq t (alist-get 'ok structured)))
      (should (equal [] (alist-get 'items structured))))))

(ert-deftest ai-code-test-mcp-envelope-treats-unparsable-json-as-text ()
  "JSON-looking text that fails to parse in any way becomes plain text."
  (let ((ai-code-mcp-server-tools nil)
        (truncated "{\"a\": ")
        (too-deep (concat (make-string 20000 ?\[) (make-string 20000 ?\]))))
    (ai-code-mcp-make-tool
     :function (lambda (text) text)
     :name "envelope_echo"
     :description "Echo text."
     :args '((:name "text" :type string :description "Text to echo.")))
    (dolist (text (list truncated too-deep))
      (let ((result (ai-code-mcp-dispatch
                     "tools/call"
                     `((name . "envelope_echo")
                       (arguments . ((text . ,text)))))))
        (should (eq :json-false (alist-get 'isError result)))
        (should (equal text (alist-get 'text (alist-get 'structuredContent
                                                        result))))))))

(ert-deftest ai-code-test-mcp-buffer-query-json-buffers-stay-plain-text ()
  "Reading JSON buffers via buffer_query must not parse buffer text as envelope."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-builtins-setup)
    (dolist (payload '("{\"ok\": 1, \"n\": 5}"
                       "{\"ok\": false, \"error\": \"fixture\"}"))
      (with-temp-buffer
        (rename-buffer " *ai-code-mcp-json-fixture*" t)
        (insert payload)
        (let* ((result (ai-code-mcp-dispatch
                        "tools/call"
                        `((name . "buffer_query")
                          (arguments . ((buffer_name . ,(buffer-name)))))))
               (structured (alist-get 'structuredContent result)))
          (should (eq :json-false (alist-get 'isError result)))
          (should (eq t (alist-get 'ok structured)))
          (should (equal payload (alist-get 'text structured))))))))

(ert-deftest ai-code-test-mcp-envelope-normalizes-object-ok-field ()
  "Object results without a custom schema always carry a boolean ok field."
  (let ((ai-code-mcp-server-tools nil))
    (ai-code-mcp-builtins-setup)
    (ai-code-mcp-make-tool
     :function (lambda () "{\"ok\": 1, \"n\": 5}")
     :name "envelope_numeric_ok"
     :description "Return an object whose ok field is numeric."
     :args nil)
    (ai-code-mcp-make-tool
     :function (lambda () "{}")
     :name "envelope_empty_object"
     :description "Return an empty JSON object."
     :args nil)
    (let* ((diag-sc (alist-get 'structuredContent
                               (ai-code-mcp-dispatch
                                "tools/call"
                                '((name . "get_diagnostics")
                                  (arguments . ())))))
           (num-sc (alist-get 'structuredContent
                              (ai-code-mcp-dispatch
                               "tools/call"
                               '((name . "envelope_numeric_ok")
                                 (arguments . ())))))
           (empty-sc (alist-get 'structuredContent
                                (ai-code-mcp-dispatch
                                 "tools/call"
                                 '((name . "envelope_empty_object")
                                   (arguments . ()))))))
      (should (eq t (alist-get 'ok diag-sc)))
      (should (stringp (alist-get 'status diag-sc)))
      (should (eq t (alist-get 'ok num-sc)))
      (should (equal 1 (alist-get 'ok (alist-get 'value num-sc))))
      (should (eq t (alist-get 'ok empty-sc))))))

(ert-deftest ai-code-test-mcp-project-files-scopes-to-subdirectory-session ()
  "Subdirectory sessions count and list only files inside that subdirectory."
  (let* ((repo (make-temp-file "ai-code-mcp-mono-" t))
         (sub (expand-file-name "pkg-a" repo))
         (other (expand-file-name "pkg-b" repo))
         (buffer (generate-new-buffer " *ai-code-mcp-mono*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-mono-sub"))
    (unwind-protect
        (progn
          (make-directory sub t)
          (make-directory other t)
          (dolist (rel '("root.txt" "pkg-a/a1.el" "pkg-b/b1.el" "pkg-b/b2.el"))
            (with-temp-file (expand-file-name rel repo)
              (insert "x\n")))
          (cl-letf (((symbol-function 'project-current)
                     (lambda (&optional _maybe-prompt _dir) 'mock-vc-project))
                    ((symbol-function 'project-root)
                     (lambda (_project) repo))
                    ((symbol-function 'project-files)
                     (lambda (_project &optional dirs)
                       (let ((all (mapcar (lambda (f) (expand-file-name f repo))
                                          '("root.txt"
                                            "pkg-a/a1.el"
                                            "pkg-b/b1.el"
                                            "pkg-b/b2.el"))))
                         (if dirs
                             (seq-filter
                              (lambda (f)
                                (seq-some (lambda (d) (file-in-directory-p f d))
                                          dirs))
                              all)
                           all)))))
            (ai-code-mcp-register-session "session-mono-sub" sub buffer)
            (should (= 1 (ai-code-mcp--count-project-files sub)))
            (should (equal '("a1.el") (ai-code-mcp-get-project-files)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory repo t))))

(ert-deftest ai-code-test-mcp-tool-call-log-records-success-without-values ()
  "Tool calls should be audited with argument names, never values."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t)
        (ai-code-mcp--current-session-id "audit-session"))
    (ai-code-mcp-make-tool
     :function (lambda (name) (concat "Hello, " name))
     :name "audit_echo"
     :description "Echo a name."
     :args '((:name "name" :type string :description "Name to echo.")))
    (ai-code-mcp-dispatch
     "tools/call"
     '((name . "audit_echo")
       (arguments . ((name . "secret-value-123")))))
    (should (= 1 (length ai-code-mcp--tool-call-log)))
    (let ((entry (car ai-code-mcp--tool-call-log)))
      (should (equal "audit_echo" (plist-get entry :tool)))
      (should (equal "audit-session" (plist-get entry :session)))
      (should (eq 'ok (plist-get entry :status)))
      (should (equal '("name") (plist-get entry :args)))
      (should (= (length "Hello, secret-value-123")
                 (plist-get entry :result-chars)))
      (should (integerp (plist-get entry :duration-ms))))
    (should-not
     (string-match-p
      "secret-value-123"
      (ai-code-mcp--format-tool-call-log-entry
       (car ai-code-mcp--tool-call-log))))))

(ert-deftest ai-code-test-mcp-tool-call-log-records-errors ()
  "Failed tool calls should be audited by error type, never message.
Error messages often embed argument values."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t))
    (ai-code-mcp-make-tool
     :function (lambda (buffer-name)
                 (error "Buffer not found: %s" buffer-name))
     :name "audit_fail"
     :description "Fail on purpose."
     :args '((:name "buffer_name" :type string :description "Buffer.")))
    (ai-code-mcp-dispatch
     "tools/call"
     '((name . "audit_fail")
       (arguments . ((buffer_name . "secret-buffer-42")))))
    (should (= 1 (length ai-code-mcp--tool-call-log)))
    (let ((entry (car ai-code-mcp--tool-call-log)))
      (should (eq 'error (plist-get entry :status)))
      (should (equal "error" (plist-get entry :error)))
      (should-not
       (string-match-p "secret-buffer-42"
                       (ai-code-mcp--format-tool-call-log-entry entry))))))

(ert-deftest ai-code-test-mcp-tool-call-log-records-soft-failures ()
  "A tool result with ok: false should be audited as an error."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t))
    (ai-code-mcp-make-tool
     :function (lambda () "{\"ok\": false, \"reason\": \"gone\"}")
     :name "audit_soft_fail"
     :description "Report failure without signaling."
     :args nil)
    (let ((response (ai-code-mcp-dispatch
                     "tools/call"
                     '((name . "audit_soft_fail") (arguments . ())))))
      (should (eq t (alist-get 'isError response))))
    (should (eq 'error
                (plist-get (car ai-code-mcp--tool-call-log) :status)))))

(ert-deftest ai-code-test-mcp-tool-call-log-records-protocol-errors ()
  "Rejected calls should be audited and still signal protocol errors."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t))
    (ai-code-mcp-make-tool
     :function (lambda () "ok")
     :name "audit_strict"
     :description "Accept no arguments."
     :args nil)
    (should-error
     (ai-code-mcp-dispatch
      "tools/call"
      '((name . "audit_strict") (arguments . ((extra . "secret")))))
     :type 'ai-code-mcp-protocol-error)
    (let ((entry (car ai-code-mcp--tool-call-log)))
      (should (eq 'error (plist-get entry :status)))
      (should (equal "protocol-error -32602" (plist-get entry :error)))
      (should (equal '("extra") (plist-get entry :args))))
    (should-error
     (ai-code-mcp-dispatch
      "tools/call"
      '((name . "audit_strict") (arguments . (1))))
     :type 'ai-code-mcp-protocol-error)
    (should (= 2 (length ai-code-mcp--tool-call-log)))
    (should-not (plist-get (car ai-code-mcp--tool-call-log) :args))))

(ert-deftest ai-code-test-mcp-tool-call-log-records-unknown-tools ()
  "Calls to unknown or unexposed tools should be audited."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t))
    (should-error
     (ai-code-mcp-dispatch
      "tools/call"
      '((name . "audit_missing") (arguments . ())))
     :type 'ai-code-mcp-protocol-error)
    (should (= 1 (length ai-code-mcp--tool-call-log)))
    (let ((entry (car ai-code-mcp--tool-call-log)))
      (should (equal "audit_missing" (plist-get entry :tool)))
      (should (eq 'error (plist-get entry :status))))))

(ert-deftest ai-code-test-mcp-tool-call-log-respects-disable-and-clear ()
  "A disabled audit log records nothing, and clearing empties it."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled nil))
    (ai-code-mcp-make-tool
     :function (lambda () "ok")
     :name "audit_quiet"
     :description "Return a fixed string."
     :args nil)
    (ai-code-mcp-dispatch
     "tools/call"
     '((name . "audit_quiet") (arguments . ())))
    (should (null ai-code-mcp--tool-call-log))
    (setq ai-code-mcp-tool-call-log-enabled t)
    (ai-code-mcp-dispatch
     "tools/call"
     '((name . "audit_quiet") (arguments . ())))
    (should (= 1 (length ai-code-mcp--tool-call-log)))
    (ai-code-mcp-clear-tool-call-log)
    (should (null ai-code-mcp--tool-call-log))))

(ert-deftest ai-code-test-mcp-tool-call-log-trims-to-max-entries ()
  "The audit log should drop the oldest entries past its cap."
  (let ((ai-code-mcp-server-tools nil)
        (ai-code-mcp--tool-call-log nil)
        (ai-code-mcp-tool-call-log-enabled t)
        (ai-code-mcp-tool-call-log-max-entries 2))
    (ai-code-mcp-make-tool
     :function (lambda () "ok")
     :name "audit_trim"
     :description "Return a fixed string."
     :args nil)
    (dotimes (_ 3)
      (ai-code-mcp-dispatch
       "tools/call"
       '((name . "audit_trim") (arguments . ()))))
    (should (= 2 (length ai-code-mcp--tool-call-log)))))

(ert-deftest ai-code-test-mcp-get-diagnostics-reverts-clean-stale-buffer-and-rechecks ()
  "A clean buffer whose disk file changed must revert and recheck before reporting delta."
  (let* ((project-dir (make-temp-file "ai-code-mcp-disk-sync-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-disk-sync*"))
         (ai-code-mcp-diagnostics-backend 'flymake)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-disk-sync")
         (rechecked 0)
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(defun valid-fn () 1)\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t))
          (ai-code-mcp-register-session
           "session-disk-sync" project-dir session-buffer)
          (ai-code-test-mcp--with-flymake-diagnostics
              (when (string-search "BROKEN" (buffer-string))
                (list (make-ai-code-test-mcp-mock-diagnostic
                       :beg (point-min)
                       :end (line-end-position)
                       :type :error
                       :backend 'mock-elisp
                       :text "Syntax error after disk edit")))
            (cl-letf (((symbol-function 'flymake-running-backends)
                       (lambda () nil))
                      ((symbol-function 'flymake-start)
                       (lambda (&rest _) (setq rechecked (1+ rechecked)))))
              (let ((base (ai-code-test-mcp--read-json
                           (ai-code-mcp-diagnostics-baseline))))
                (should (equal "baseline_recorded" (alist-get 'status base))))
              (with-temp-file file-path (insert "(defun BROKEN (\n"))
              (set-file-times file-path (time-add (current-time) 5))
              (should-not (verify-visited-file-modtime visited-buffer))
              (let* ((envelope (ai-code-test-mcp--read-json
                                (ai-code-mcp-get-diagnostics
                                 file-uri "baseline")))
                     (freshness (alist-get 'freshness envelope))
                     (buf-meta (aref (alist-get 'buffers freshness) 0)))
                (should (= 1 rechecked))
                (should (verify-visited-file-modtime visited-buffer))
                (should (equal "regression" (alist-get 'status envelope)))
                (should (eq t (alist-get 'reverted buf-meta)))
                (should (eq :json-false (alist-get 'disk_stale buf-meta)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-reports-running-when-revert-starts-async-checker ()
  "When reverting a disk-updated buffer triggers an async checker, report incomplete instead of clean."
  (let* ((project-dir (make-temp-file "ai-code-mcp-disk-async-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-disk-async*"))
         (ai-code-mcp-diagnostics-backend 'flymake)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-disk-async")
         (checker-running nil)
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(defun valid-fn () 1)\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t))
          (ai-code-mcp-register-session
           "session-disk-async" project-dir session-buffer)
          (ai-code-test-mcp--with-flymake-diagnostics nil
            (cl-letf (((symbol-function 'flymake-running-backends)
                       (lambda () (and checker-running '(eglot-flymake-backend))))
                      ((symbol-function 'flymake-start)
                       (lambda (&rest _) (setq checker-running t))))
              (ai-code-mcp-diagnostics-baseline)
              (with-temp-file file-path (insert "(defun pending-check () 2)\n"))
              (set-file-times file-path (time-add (current-time) 5))
              (let* ((envelope (ai-code-test-mcp--read-json
                                (ai-code-mcp-get-diagnostics
                                 file-uri "baseline")))
                     (coverage (alist-get 'coverage envelope)))
                (should (equal "incomplete" (alist-get 'status envelope)))
                (should (= 1 (alist-get 'running_files coverage)))
                (should (eq :json-false (alist-get 'complete coverage)))))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-get-diagnostics-rejects-dirty-buffer-with-disk-conflict ()
  "A buffer with unsaved Emacs edits and newer disk content must not revert or report clean."
  (let* ((project-dir (make-temp-file "ai-code-mcp-disk-conflict-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-disk-conflict*"))
         (ai-code-mcp-diagnostics-backend 'flymake)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-disk-conflict")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(defun original () 1)\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (setq-local flymake-mode t))
          (ai-code-mcp-register-session
           "session-disk-conflict" project-dir session-buffer)
          (ai-code-test-mcp--with-flymake-diagnostics nil
            (cl-letf (((symbol-function 'flymake-running-backends)
                       (lambda () nil)))
              (ai-code-mcp-diagnostics-baseline)
              (with-current-buffer visited-buffer
                (goto-char (point-max))
                (insert ";; unsaved user edit\n"))
              (with-temp-file file-path (insert "(defun broken-on-disk (\n"))
              (set-file-times file-path (time-add (current-time) 5))
              (let* ((envelope (ai-code-test-mcp--read-json
                                (ai-code-mcp-get-diagnostics
                                 file-uri "baseline")))
                     (coverage (alist-get 'coverage envelope))
                     (unavailable (aref (alist-get 'unavailable coverage) 0))
                     (freshness (alist-get 'freshness envelope))
                     (buf-meta (aref (alist-get 'buffers freshness) 0))
                     (actions (alist-get 'next_actions envelope)))
                (should (equal "unavailable" (alist-get 'status envelope)))
                (should (eq :json-false (alist-get 'complete coverage)))
                (should (equal "disk_modified_buffer_dirty"
                               (alist-get 'reason unavailable)))
                (should (eq t (alist-get 'disk_stale buf-meta)))
                (should (eq :json-false (alist-get 'reverted buf-meta)))
                (should (string-match-p "unsaved" (aref actions 0)))
                (with-current-buffer visited-buffer
                  (should (string-search "unsaved user edit"
                                         (buffer-string))))))))
      (when (buffer-live-p visited-buffer)
        (with-current-buffer visited-buffer
          (set-buffer-modified-p nil))
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-code-intel-reverts-clean-stale-buffer-and-preserves-dirty ()
  "Code-intelligence tools should refresh clean stale buffers from disk without clobbering dirty ones."
  (let* ((project-dir (make-temp-file "ai-code-mcp-intel-sync-" t))
         (file-path (expand-file-name "symbols.el" project-dir))
         (session-buffer (generate-new-buffer " *ai-code-mcp-intel-sync*"))
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-intel-sync")
         visited-buffer)
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(defun old-symbol () 1)\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (ai-code-mcp-register-session
           "session-intel-sync" project-dir session-buffer)
          (should (equal '("symbols.el:1: old-symbol")
                         (ai-code-mcp-imenu-list-symbols file-path)))
          (with-temp-file file-path
            (insert ";; header\n(defun new-symbol () 2)\n"))
          (set-file-times file-path (time-add (current-time) 5))
          (should (equal '("symbols.el:2: new-symbol")
                         (ai-code-mcp-imenu-list-symbols file-path)))
          (with-current-buffer visited-buffer
            (goto-char (point-max))
            (insert "(defun unsaved-local-symbol () 3)\n"))
          (with-temp-file file-path
            (insert "(defun disk-symbol-ignored-while-dirty () 4)\n"))
          (set-file-times file-path (time-add (current-time) 10))
          (let ((symbols (ai-code-mcp-imenu-list-symbols file-path)))
            (should (member "symbols.el:3: unsaved-local-symbol" symbols))
            (should-not (member "symbols.el:1: disk-symbol-ignored-while-dirty"
                                symbols))))
      (when (buffer-live-p visited-buffer)
        (with-current-buffer visited-buffer
          (set-buffer-modified-p nil))
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(ert-deftest ai-code-test-mcp-real-flymake-cycle-across-code-intel-and-async-report ()
  "Real Flymake buffers recheck when reverted by code-intel tools and settle to clean after reporting."
  (let* ((project-dir (make-temp-file "ai-code-mcp-real-flymake-" t))
         (file-path (expand-file-name "sample.el" project-dir))
         (file-uri (concat "file://" file-path))
         (session-buffer (generate-new-buffer " *ai-code-mcp-real-flymake*"))
         (ai-code-mcp-diagnostics-backend 'flymake)
         (ai-code-mcp-server-tools nil)
         (ai-code-mcp--sessions (make-hash-table :test 'equal))
         (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
         (ai-code-mcp--current-session-id "session-real-flymake")
         (pending-report nil)
         (backend-fn nil)
         visited-buffer)
    (setq backend-fn
          (lambda (report-fn &rest _args)
            (let ((buf (current-buffer)))
              (setq pending-report
                    (lambda ()
                      (with-current-buffer buf
                        (funcall report-fn
                                 (if (string-search "BROKEN" (buffer-string))
                                     (list (flymake-make-diagnostic
                                            buf (point-min)
                                            (min (point-max) 10)
                                            :error "Syntax error after edit"))
                                   '()))))))))
    (unwind-protect
        (progn
          (with-temp-file file-path (insert "(defun valid-fn () 1)\n"))
          (setq visited-buffer (find-file-noselect file-path t))
          (with-current-buffer visited-buffer
            (emacs-lisp-mode)
            (setq-local flymake-diagnostic-functions (list backend-fn))
            (let ((flymake-start-on-flymake-mode nil))
              (flymake-mode 1))
            (flymake-start)
            (funcall pending-report)
            (setq pending-report nil)
            (should (flymake-running-backends))
            (should (flymake-reporting-backends)))
          (ai-code-mcp-register-session
           "session-real-flymake" project-dir session-buffer)
          (let ((base (ai-code-test-mcp--read-json
                       (ai-code-mcp-diagnostics-baseline))))
            (should (equal "baseline_recorded" (alist-get 'status base))))
          ;; Disk edit introduces an error, followed by imenu BEFORE get_diagnostics.
          (with-temp-file file-path (insert "(defun BROKEN (\n"))
          (set-file-times file-path (time-add (current-time) 5))
          (ignore-errors (ai-code-mcp-imenu-list-symbols file-path))
          (should pending-report)
          (let* ((in-flight (ai-code-test-mcp--read-json
                             (ai-code-mcp-get-diagnostics file-uri "baseline")))
                 (coverage (alist-get 'coverage in-flight)))
            (should (equal "incomplete" (alist-get 'status in-flight)))
            (should (= 1 (alist-get 'running_files coverage))))
          (funcall pending-report)
          (setq pending-report nil)
          (let ((after-report (ai-code-test-mcp--read-json
                               (ai-code-mcp-get-diagnostics file-uri "baseline"))))
            (should (equal "regression" (alist-get 'status after-report))))
          ;; Disk fix restores valid code; once reported, status must settle to clean.
          (with-temp-file file-path (insert "(defun fixed-fn () 2)\n"))
          (set-file-times file-path (time-add (current-time) 10))
          (should (equal '("sample.el:1: fixed-fn")
                         (ai-code-mcp-imenu-list-symbols file-path)))
          (should pending-report)
          (funcall pending-report)
          (setq pending-report nil)
          (with-current-buffer visited-buffer
            (should (flymake-running-backends)))
          (let* ((settled (ai-code-test-mcp--read-json
                           (ai-code-mcp-get-diagnostics file-uri "baseline")))
                 (coverage (alist-get 'coverage settled)))
            (should (equal "clean" (alist-get 'status settled)))
            (should (= 0 (alist-get 'running_files coverage)))
            (should (eq t (alist-get 'complete coverage)))))
      (when (buffer-live-p visited-buffer)
        (kill-buffer visited-buffer))
      (when (buffer-live-p session-buffer)
        (kill-buffer session-buffer))
      (delete-directory project-dir t))))

(defun ai-code-test-mcp--with-mock-tramp-hosts (fn)
  "Call FN with `(DEVBOX-PREFIX DEVBOX-ROOT)' and disconnected `/mockssh:other:'."
  (let* ((root (directory-file-name
                (file-truename (make-temp-file "ai-code-mcp-tramp-" t))))
         (devbox "/mockssh:devbox:")
         (other "/mockssh:other:")
         (pure-ops '(file-remote-p expand-file-name file-name-directory
                     file-name-nondirectory file-name-as-directory
                     directory-file-name file-local-name
                     unhandled-file-name-directory))
         (translate
          (lambda (arg)
            (if (and (stringp arg) (string-prefix-p devbox arg))
                (concat root (substring arg (length devbox)))
              arg)))
         (untranslate
          (lambda (res)
            (if (and (stringp res) (string-prefix-p root res))
                (concat devbox (let ((rest (substring res (length root))))
                                 (if (string-empty-p rest) "/" rest)))
              res)))
         devbox-handler
         other-handler)
    (make-directory (concat root "/tmp") t)
    (make-directory (concat root "/repo/src") t)
    (make-directory (concat root "/shared") t)
    (setq devbox-handler
          (lambda (op &rest args)
            (pcase op
              ('file-remote-p
               (let ((file (nth 0 args))
                     (id (nth 1 args)))
                 (when (and (stringp file) (string-prefix-p devbox file))
                   (pcase id
                     ('method "mockssh")
                     ('host "devbox")
                     ('user nil)
                     ('localname (substring file (length devbox)))
                     (_ devbox)))))
              ('make-nearby-temp-file
               (let* ((p (nth 0 args))
                      (dir-flag (nth 1 args))
                      (suffix (nth 2 args))
                      (local-tmp (make-temp-file
                                  (expand-file-name p (concat root "/tmp"))
                                  dir-flag suffix)))
                 (funcall untranslate local-tmp)))
              ('temporary-file-directory
               (concat devbox "/tmp/"))
              ('get-file-buffer
               (let ((fn (expand-file-name (nth 0 args))))
                 (seq-find (lambda (b) (equal (buffer-file-name b) fn))
                           (buffer-list))))
              ('verify-visited-file-modtime
               (let ((buf (or (nth 0 args) (current-buffer))))
                 (with-current-buffer buf
                   (let ((orig-name buffer-file-name)
                         (inhibit-file-name-handlers
                          (cons devbox-handler inhibit-file-name-handlers))
                         (inhibit-file-name-operation op))
                     (unwind-protect
                         (progn
                           (setq buffer-file-name (funcall translate orig-name))
                           (verify-visited-file-modtime buf))
                       (setq buffer-file-name orig-name))))))
              ('insert-file-contents
               (let* ((filename (nth 0 args))
                      (visit (nth 1 args))
                      (inhibit-file-name-handlers
                       (cons devbox-handler inhibit-file-name-handlers))
                      (inhibit-file-name-operation op)
                      (res (apply #'insert-file-contents
                                  (funcall translate filename)
                                  (cdr args))))
                 (when visit
                   (setq buffer-file-name filename
                         buffer-file-truename filename))
                 (cons filename (cdr res))))
              ('expand-file-name
               (let* ((name (nth 0 args))
                      (dir (or (nth 1 args) default-directory)))
                 (cond
                  ((string-prefix-p devbox name)
                   (funcall untranslate
                            (expand-file-name (funcall translate name))))
                  ((file-name-absolute-p name)
                   (expand-file-name name "/"))
                  ((and (stringp dir) (string-prefix-p devbox dir))
                   (funcall untranslate
                            (expand-file-name name (funcall translate dir))))
                  (t (let ((inhibit-file-name-handlers
                            (cons devbox-handler inhibit-file-name-handlers))
                           (inhibit-file-name-operation op))
                       (apply op args))))))
              (_
               (let ((inhibit-file-name-handlers
                      (cons devbox-handler inhibit-file-name-handlers))
                     (inhibit-file-name-operation op)
                     (mapped (mapcar translate args)))
                 (funcall untranslate (apply op mapped))))))
          other-handler
          (lambda (op &rest args)
            (unless (memq op pure-ops)
              (error "Unexpected I/O (%S) on disconnected host /mockssh:other:" op))
            (pcase op
              ('file-remote-p
               (let ((file (nth 0 args))
                     (id (nth 1 args))
                     (conn (nth 2 args)))
                 (when (and (stringp file)
                            (string-prefix-p other file)
                            (or (not conn) (eq conn 'never)))
                   (pcase id
                     ('method "mockssh")
                     ('host "other")
                     ('user nil)
                     ('localname (substring file (length other)))
                     (_ other)))))
              (_
               (let ((inhibit-file-name-handlers
                      (cons other-handler inhibit-file-name-handlers))
                     (inhibit-file-name-operation op))
                 (apply op args))))))
    (unwind-protect
        (let ((file-name-handler-alist
               (append (list (cons "\\`/mockssh:devbox:" devbox-handler)
                             (cons "\\`/mockssh:other:" other-handler))
                       file-name-handler-alist)))
          (funcall fn devbox root))
      (delete-directory root t))))

(ert-deftest ai-code-test-mcp-tramp-session-translates-paths-and-uris-bidirectionally ()
  "TRAMP MCP sessions should translate remote paths and file:// URIs both ways."
  (ai-code-test-mcp--with-mock-tramp-hosts
   (lambda (devbox root)
     (let* ((local-temp (make-temp-file "ai-code-mcp-local-note-" nil ".txt" "local\n"))
            (project-dir (concat devbox "/repo/"))
            (remote-main (concat devbox "/repo/src/main.el"))
            (remote-org (concat devbox "/repo/task.org"))
            (remote-sibling (concat devbox "/shared/helper.el"))
            (ai-code-mcp--sessions (make-hash-table :test 'equal))
            (ai-code-mcp--diagnostics-baselines (make-hash-table :test 'equal))
            (ai-code-mcp--current-session-id "tramp-session")
            (ai-code-mcp-diagnostics-backend 'flymake)
            (ai-code-mcp-debug-tools-enabled t)
            (ai-code-mcp-debug-tools-enable-eval-elisp t)
            (has-diag nil)
            main-buf org-buf local-buf)
       (with-temp-file (concat root "/repo/src/main.el")
         (insert "(defun remote-fn () 42)\n"))
       (with-temp-file (concat root "/repo/task.org")
         (insert "* TODO Fix remote issue\nhttps://example.com/spec\n"))
       (with-temp-file (concat root "/shared/helper.el")
         (insert "(defun sibling-fn () 1)\n"))
       (unwind-protect
           (progn
             (setq main-buf (find-file-noselect remote-main t)
                   org-buf (find-file-noselect remote-org t)
                   local-buf (find-file-noselect local-temp t))
             (with-current-buffer main-buf
               (emacs-lisp-mode)
               (setq-local flymake-mode t))
             (with-current-buffer org-buf
               (org-mode)
               (goto-char (point-min)))
             (ai-code-mcp-register-session "tramp-session" project-dir main-buf)
             (ai-code-mcp-with-session-context "tramp-session"
               ;; 1. Outbound paths strip `/mockssh:devbox:' while keeping local paths intact.
               (should (string-match-p "\\`Project: /repo/\n"
                                       (ai-code-mcp-project-info)))
               (let ((state (ai-code-test-mcp--read-json
                             (ai-code-mcp-editor-state))))
                 (should (equal "/repo/src/main.el" (alist-get 'file_path state)))
                 (should (equal "/repo/" (alist-get 'default_directory state))))
               (save-window-excursion
                 (delete-other-windows)
                 (set-window-buffer (selected-window) main-buf)
                 (let ((other-win (split-window-right)))
                   (set-window-buffer other-win local-buf))
                 (let* ((vis (ai-code-test-mcp--read-json
                              (ai-code-mcp-visible-buffers)))
                        (paths (mapcar (lambda (item) (alist-get 'file_path item))
                                       (append (alist-get 'items vis) nil))))
                   (should (member "/repo/src/main.el" paths))
                   (should (member (buffer-file-name local-buf) paths))))
               (let ((proj-bufs (ai-code-mcp-get-project-buffers)))
                 (should (cl-some (lambda (entry)
                                    (equal "/repo/src/main.el"
                                           (alist-get 'file entry)))
                                  proj-bufs))
                 (should-not (cl-some (lambda (entry)
                                        (equal (buffer-file-name local-buf)
                                               (alist-get 'file entry)))
                                      proj-bufs)))
               (let ((runtime (ai-code-test-mcp--read-json
                               (ai-code-mcp-get-buffer-runtime-state))))
                 (should (equal "/repo/src/main.el"
                                (alist-get 'file_path runtime))))
               (let ((org-ctx (ai-code-test-mcp--read-json
                               (ai-code-mcp-org-heading-context
                                (buffer-name org-buf) 1))))
                 (should (equal "/repo/task.org"
                                (alist-get 'file_path org-ctx))))
               (should (equal "src/main.el"
                              (ai-code-mcp--display-path remote-main)))
               (should (equal "/shared/helper.el"
                              (ai-code-mcp--display-path remote-sibling)))
               ;; 2. Inbound relative AND remote-local absolute paths hit TRAMP buffer.
               (should (equal '("src/main.el:1: remote-fn")
                              (ai-code-mcp-imenu-list-symbols "src/main.el")))
               (should (equal '("src/main.el:1: remote-fn")
                              (ai-code-mcp-imenu-list-symbols "/repo/src/main.el")))
               (let* ((eval-res
                       (ai-code-test-mcp--read-json
                        (ai-code-mcp-eval-elisp
                         "(buffer-name)" nil "/repo/src/main.el")))
                      (ctx-after (alist-get 'context_after eval-res)))
                 (should (eq t (alist-get 'ok eval-res)))
                 (should (equal (format "%S" (buffer-name main-buf))
                                (alist-get 'value_repr eval-res)))
                 (should (equal "/repo/src/main.el"
                                (alist-get 'file_path ctx-after))))
               ;; 3. Diagnostics baseline + file:///repo/... URI round-trip cleanly.
               (cl-letf (((symbol-function 'ai-code-mcp--diagnostics-backend-running-p)
                          (lambda (&rest _) nil)))
                 (ai-code-test-mcp--with-flymake-diagnostics
                     (if (and (eq (current-buffer) main-buf) has-diag)
                         (list (make-ai-code-test-mcp-mock-diagnostic
                                :beg 1 :end 5 :type :error
                                :text "Remote syntax error" :backend 'elisp))
                       '())
                   (with-current-buffer org-buf
                     (setq-local flymake-mode t))
                   (let ((base (ai-code-test-mcp--read-json
                                (ai-code-mcp-diagnostics-baseline))))
                     (should (equal "baseline_recorded" (alist-get 'status base))))
                   (let* ((clean-res
                           (ai-code-test-mcp--read-json
                            (ai-code-mcp-get-diagnostics
                             "file:///repo/src/main.el" "baseline")))
                          (buf-entry
                           (aref (alist-get 'buffers
                                            (alist-get 'freshness clean-res))
                                 0)))
                     (should (equal "clean" (alist-get 'status clean-res)))
                     (should (equal "file:///repo/src/main.el"
                                    (alist-get 'uri buf-entry))))
                   (setq has-diag t)
                   (let* ((reg-res
                           (ai-code-test-mcp--read-json
                            (ai-code-mcp-get-diagnostics
                             "file:///repo/src/main.el" "baseline")))
                          (file-entry (aref (alist-get 'files reg-res) 0))
                          (action (aref (alist-get 'next_actions reg-res) 0)))
                     (should (equal "regression" (alist-get 'status reg-res)))
                     (should (equal "file:///repo/src/main.el"
                                    (alist-get 'uri file-entry)))
                     (should (string-match-p
                              "Fix Error at src/main\\.el:" action)))))))
         (dolist (buf (list main-buf org-buf local-buf))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (set-buffer-modified-p nil)
               (setq-local buffer-file-name nil
                           buffer-file-truename nil
                           default-directory temporary-file-directory))
             (kill-buffer buf)))
         (when (file-exists-p local-temp)
           (delete-file local-temp)))))))

(ert-deftest ai-code-test-mcp-tramp-project-scan-avoids-cross-host-and-per-file-stat-probes ()
  "Remote project scans should skip other-host buffers and per-file stat storms."
  (ai-code-test-mcp--with-mock-tramp-hosts
   (lambda (devbox root)
     (let* ((project-dir (concat devbox "/repo/"))
            (remote-a (concat devbox "/repo/src/a.el"))
            (ai-code-mcp--sessions (make-hash-table :test 'equal))
            (ai-code-mcp--current-session-id "tramp-scan")
            (ai-code-mcp-diagnostics-backend 'flymake)
            (regular-check-count 0)
            (real-file-regular-p (symbol-function 'file-regular-p))
            (containment-probe-count 0)
            (real-file-in-directory-p (symbol-function 'file-in-directory-p))
            (real-file-truename (symbol-function 'file-truename))
            remote-buf other-host-buf local-buf)
       (with-temp-file (concat root "/repo/src/a.el")
         (insert "(defun a () 1)\n"))
       (unwind-protect
           (progn
             (setq remote-buf (find-file-noselect remote-a t)
                   other-host-buf (generate-new-buffer " *other-tramp-host*")
                   local-buf (generate-new-buffer " *local-scratch*"))
             (with-current-buffer remote-buf
               (emacs-lisp-mode)
               (setq-local flymake-mode t))
             (with-current-buffer other-host-buf
               (setq-local buffer-file-name "/mockssh:other:/srv/app.py"
                           default-directory "/mockssh:other:/srv/"))
             (with-current-buffer local-buf
               (setq-local buffer-file-name "/tmp/nonexistent-local-mcp.el"
                           default-directory "/tmp/"))
             (ai-code-mcp-register-session "tramp-scan" project-dir remote-buf)
             (ai-code-mcp-with-session-context "tramp-scan"
               ;; Disconnected `/mockssh:other:' throws if touched by remote I/O.
               (let ((bufs (ai-code-mcp-get-project-buffers)))
                 (should (= 1 (length bufs)))
                 (should (equal "/repo/src/a.el" (alist-get 'file (car bufs)))))
               (cl-letf (((symbol-function 'ai-code-mcp--diagnostics-backend-running-p)
                          (lambda (&rest _) nil)))
                 (ai-code-test-mcp--with-flymake-diagnostics '()
                   (let ((diag (ai-code-test-mcp--read-json
                                (ai-code-mcp-get-diagnostics))))
                     (should (equal "clean" (alist-get 'status diag))))))
               ;; `project-files' on remote project must not stat each file over TRAMP.
               (cl-letf (((symbol-function 'project-current)
                          (lambda (&rest _) (list 'vc 'Git project-dir)))
                         ((symbol-function 'project-root)
                          (lambda (_proj) project-dir))
                         ((symbol-function 'project-files)
                          (lambda (&rest _)
                            (list (concat devbox "/repo/src/a.el")
                                  (concat devbox "/repo/README.md")
                                  (concat devbox "/shared/outside.el"))))
                         ((symbol-function 'file-regular-p)
                          (lambda (path)
                            (when (and (stringp path) (string-prefix-p devbox path))
                              (cl-incf regular-check-count))
                            (funcall real-file-regular-p path)))
                         ;; Same-host TRAMP `file-in-directory-p' resolves
                         ;; `file-truename' remotely: one round trip per file.
                         ((symbol-function 'file-in-directory-p)
                          (lambda (file dir)
                            (when (and (stringp file) (string-prefix-p devbox file))
                              (cl-incf containment-probe-count))
                            (funcall real-file-in-directory-p file dir)))
                         ((symbol-function 'file-truename)
                          (lambda (path &rest rest)
                            (when (and (stringp path) (string-prefix-p devbox path))
                              (cl-incf containment-probe-count))
                            (apply real-file-truename path rest))))
                 (should (equal '("src/a.el" "README.md")
                                (ai-code-mcp-get-project-files)))
                 (should (zerop regular-check-count))
                 (should (zerop containment-probe-count)))))
         (dolist (buf (list remote-buf other-host-buf local-buf))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (set-buffer-modified-p nil)
               (setq-local buffer-file-name nil
                           buffer-file-truename nil
                           default-directory temporary-file-directory))
             (kill-buffer buf))))))))

(ert-deftest ai-code-test-mcp-tramp-path-and-uri-round-trip-invariants ()
  "Property check: remote paths and file:// URIs round-trip across TRAMP prefixes."
  (require 'tramp)
  (let ((prefixes '("/ssh:devbox:"
                    "/ssh:alice@prod.example.com#2222:"
                    "/docker:worker1:"
                    "/sudo:root@localhost:"))
        (rel-paths '("main.py"
                     "src/deep/module_1.el"
                     "dir with spaces/file name.ts"
                     "sub-dir/test.spec.js")))
    (dolist (prefix prefixes)
      (let* ((project-dir (concat prefix "/workspace/project/"))
             (ai-code-mcp--sessions (make-hash-table :test 'equal))
             (ai-code-mcp--current-session-id "prop-session"))
        (puthash "prop-session" (list :project-dir project-dir) ai-code-mcp--sessions)
        (dolist (rel rel-paths)
          (let* ((full-remote (concat project-dir rel))
                 (visible (ai-code-mcp--session-visible-path full-remote))
                 (uri (ai-code-mcp--file-path-to-uri full-remote)))
            (should (equal (concat "/workspace/project/" rel) visible))
            (should-not (string-search prefix visible))
            (should-not (string-search prefix uri))
            (should (equal full-remote
                           (ai-code-mcp--resolve-session-file-path visible)))
            (should (equal full-remote
                           (ai-code-mcp--resolve-session-file-path rel)))
            (should (equal full-remote
                           (ai-code-mcp--uri-to-file-path uri)))))
        ;; Local and other-host paths must never be stripped to this session's host.
        (should (equal "/Users/local/file.el"
                       (ai-code-mcp--session-visible-path "/Users/local/file.el")))
        (should (equal "/ssh:unrelated:/workspace/project/main.py"
                       (ai-code-mcp--session-visible-path
                        "/ssh:unrelated:/workspace/project/main.py")))))))

(ert-deftest ai-code-test-mcp-random-secret-succeeds-in-remote-default-directory ()
  "Generating an MCP secret must run locally even in a remote `default-directory'."
  (ai-code-test-mcp--with-mock-tramp-hosts
   (lambda (devbox _root)
     (let ((default-directory (concat devbox "/repo/src/")))
       (let ((secret (ai-code-mcp--random-secret)))
         (should (stringp secret))
         (should (string-match-p "\\`[[:xdigit:]]\\{64\\}\\'" secret)))))))

(provide 'test_ai-code-mcp-server)

;;; test_ai-code-mcp-server.el ends here
