# Opencode HTTP Mode Implementation Plan

> **For Claude:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task.

**Goal:** Add a native Emacs buffer mode for Opencode that uses `opencode serve` (HTTP API + SSE) instead of the TUI terminal, eliminating the scrollback limitation entirely.

**Architecture:** New file `ai-code-opencode-http.el` provides the full HTTP mode stack (connection, HTTP client, SSE subscriber, session buffer, response renderer). Existing `ai-code-opencode.el` gains a `defcustom ai-code-opencode-use-http-mode` flag that, when `t`, dispatches to the HTTP mode instead of the TUI. No external package dependencies — uses built-in `url.el` for HTTP and a `curl` subprocess for SSE streaming.

**Tech Stack:** Emacs Lisp, `url.el` (built-in), `json.el` (built-in), `curl` subprocess for SSE.

---

## Opencode HTTP API Reference

Server start command: `opencode serve --hostname HOST --port PORT`
Server ready signal (in stdout): `"opencode server listening on"`

Key endpoints (base: `http://HOST:PORT`):
| Method | Path | Purpose |
|--------|------|---------|
| `GET` | `/global/health` | Server health check |
| `POST` | `/session` | Create session (directory via `x-opencode-directory` header) |
| `GET` | `/session` | List sessions |
| `POST` | `/session/{id}/prompt_async` | Send message; body: `{parts: [{type:"text",text:"..."}]}` |
| `GET` | `/event` | SSE event stream (all session events) |

SSE wire format: `data: {"type":"EVENT_TYPE",...}\n\n`

Key SSE event types:
- `message.text.delta` — `{sessionID, delta}` — streaming text chunk
- `message.finish` — `{sessionID}` — response complete
- `message.error` — `{sessionID, error}` — error during generation

Directory routing: every request must carry header `x-opencode-directory: URL_ENCODED_DIR`

---

## Task 1: Connection struct + server start/stop + HTTP helper

**Files:**
- Create: `ai-code-opencode-http.el`
- Create: `test/test_ai-code-opencode-http.el`

### Step 1: Write the failing tests

Create `test/test_ai-code-opencode-http.el`:

```elisp
;;; test_ai-code-opencode-http.el --- Tests for ai-code-opencode-http.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-opencode-http)

(ert-deftest ai-code-opencode-http-test-connection-create ()
  "Connection struct must be created with the right fields."
  (let ((conn (ai-code-opencode-http--connection-create
               :hostname "127.0.0.1" :port 4096 :directory "/tmp/")))
    (should (equal (ai-code-opencode-http--connection-hostname conn) "127.0.0.1"))
    (should (equal (ai-code-opencode-http--connection-port conn) 4096))
    (should (equal (ai-code-opencode-http--connection-directory conn) "/tmp/"))))

(ert-deftest ai-code-opencode-http-test-url-building ()
  "URL builder must concatenate base URL and path correctly."
  (let* ((conn (ai-code-opencode-http--connection-create
                :hostname "127.0.0.1" :port 5000 :directory "/tmp/"))
         (url (ai-code-opencode-http--url conn "/session")))
    (should (equal url "http://127.0.0.1:5000/session"))))

(ert-deftest ai-code-opencode-http-test-directory-header ()
  "Directory header value must be URL-encoded without trailing slash."
  (let* ((conn (ai-code-opencode-http--connection-create
                :hostname "127.0.0.1" :port 4096 :directory "/Users/me/proj/"))
         (header (ai-code-opencode-http--directory-header conn)))
    (should (string= (cdr (assoc "x-opencode-directory" header))
                     (url-hexify-string "/Users/me/proj")))))

(provide 'test_ai-code-opencode-http)
;;; test_ai-code-opencode-http.el ends here
```

### Step 2: Run tests to verify they FAIL

```
cd /Users/kangtu/git/github/ai-code-interface.el
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  -f ert-run-tests-batch-and-exit
```

Expected: FAIL — `ai-code-opencode-http` does not exist yet.

### Step 3: Create `ai-code-opencode-http.el` with connection struct + URL helpers

```elisp
;;; ai-code-opencode-http.el --- Native Emacs buffer mode for Opencode HTTP  -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Provides `ai-code-opencode-http', an alternative to the TUI-based
;; `ai-code-opencode' that uses the Opencode HTTP server API and renders
;; conversations in a native Emacs buffer with full scrollback support.
;; Requires the `opencode' CLI and `curl' on PATH.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'url)
(require 'url-util)

(defgroup ai-code-opencode-http nil
  "Native Emacs buffer mode for Opencode via HTTP API."
  :group 'tools
  :prefix "ai-code-opencode-http-")

(defcustom ai-code-opencode-http-program "opencode"
  "Path to the Opencode executable."
  :type 'string
  :group 'ai-code-opencode-http)

(defcustom ai-code-opencode-http-host "127.0.0.1"
  "Default hostname for the Opencode HTTP server."
  :type 'string
  :group 'ai-code-opencode-http)

(defcustom ai-code-opencode-http-port 4096
  "Default port for the Opencode HTTP server."
  :type 'integer
  :group 'ai-code-opencode-http)

(defcustom ai-code-opencode-http-ready-timeout 10
  "Seconds to wait for the Opencode server to become ready."
  :type 'integer
  :group 'ai-code-opencode-http)

;;; Connection struct

(cl-defstruct (ai-code-opencode-http--connection
               (:constructor ai-code-opencode-http--connection-create))
  hostname port directory process)

(defun ai-code-opencode-http--base-url (conn)
  "Return the base URL for CONN."
  (format "http://%s:%d"
          (ai-code-opencode-http--connection-hostname conn)
          (ai-code-opencode-http--connection-port conn)))

(defun ai-code-opencode-http--url (conn path)
  "Build a full URL for CONN at PATH."
  (concat (ai-code-opencode-http--base-url conn) path))

(defun ai-code-opencode-http--directory-header (conn)
  "Return an alist with the x-opencode-directory header for CONN."
  (let ((dir (directory-file-name
              (ai-code-opencode-http--connection-directory conn))))
    `(("x-opencode-directory" . ,(url-hexify-string dir)))))
```

Then add server start/stop functions (not tested yet — those come in later tasks).

### Step 4: Run tests — they must PASS

```
cd /Users/kangtu/git/github/ai-code-interface.el
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  -f ert-run-tests-batch-and-exit
```

Expected: 3 tests PASS.

### Step 5: Run full suite — no regressions

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit 2>&1 | tail -5
```

### Step 6: Commit

```bash
git add ai-code-opencode-http.el test/test_ai-code-opencode-http.el
git commit -m "feat: add ai-code-opencode-http.el skeleton with connection struct and URL helpers"
```

---

## Task 2: HTTP client functions (health + session create + session prompt)

**Files:**
- Modify: `ai-code-opencode-http.el`
- Modify: `test/test_ai-code-opencode-http.el`

### Step 1: Write failing tests

Append to `test/test_ai-code-opencode-http.el` before `(provide ...)`:

```elisp
(ert-deftest ai-code-opencode-http-test-session-create-calls-correct-url ()
  "session-create must POST to /session with the directory header."
  (let (captured-url captured-headers)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url callback &rest _)
                 (setq captured-url url
                       captured-headers url-request-extra-headers)
                 ;; Simulate an immediate callback with a fake session ID.
                 (with-temp-buffer
                   (insert "HTTP/1.1 200 OK\r\n\r\n{\"id\":\"sess-1\"}")
                   (funcall callback nil)))))
      (let* ((conn (ai-code-opencode-http--connection-create
                    :hostname "127.0.0.1" :port 4096 :directory "/tmp/"))
             (url-request-method "POST")
             (url-request-extra-headers nil))
        (ai-code-opencode-http--session-create conn (lambda (_id) nil)))))
  (should (string= captured-url "http://127.0.0.1:4096/session"))
  (should (assoc "x-opencode-directory" captured-headers)))

(ert-deftest ai-code-opencode-http-test-session-prompt-body ()
  "session-prompt must POST parts payload to /session/{id}/prompt_async."
  (let (captured-url captured-body)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url _callback &rest _)
                 (setq captured-url url
                       captured-body url-request-data))))
      (let ((conn (ai-code-opencode-http--connection-create
                   :hostname "127.0.0.1" :port 4096 :directory "/tmp/")))
        (ai-code-opencode-http--session-prompt
         conn "sess-42" "hello world" #'ignore))))
  (should (string= captured-url "http://127.0.0.1:4096/session/sess-42/prompt_async"))
  (let ((body (json-read-from-string captured-body)))
    (should (equal (alist-get 'type (aref (alist-get 'parts body) 0))
                   "text"))
    (should (equal (alist-get 'text (aref (alist-get 'parts body) 0))
                   "hello world"))))
```

### Step 2: Run to confirm FAIL

```
cd /Users/kangtu/git/github/ai-code-interface.el
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-session-create-calls-correct-url \
         ai-code-opencode-http-test-session-prompt-body))"
```

### Step 3: Implement HTTP client functions

Add to `ai-code-opencode-http.el`:

```elisp
;;; HTTP helpers

(defun ai-code-opencode-http--parse-json-response ()
  "Parse a JSON HTTP response body from the current buffer.
Returns the parsed alist or nil on error."
  (goto-char (point-min))
  (when (re-search-forward "\r?\n\r?\n" nil t)
    (condition-case nil
        (if (fboundp 'json-parse-buffer)
            (json-parse-buffer :object-type 'alist :array-type 'vector
                               :null-object nil :false-object nil)
          (let ((json-false nil)) (json-read)))
      (error nil))))

(defun ai-code-opencode-http--do-request (conn method path &optional body callback)
  "Make an async HTTP request via CONN.
METHOD is \"GET\" or \"POST\".  PATH is appended to the server base URL.
BODY is a JSON-encodable alist (nil for bodyless requests).
CALLBACK is called with the parsed JSON response or nil on error."
  (let* ((url-request-method method)
         (url-request-extra-headers
          (append (ai-code-opencode-http--directory-header conn)
                  (when body '(("Content-Type" . "application/json")))))
         (url-request-data (when body (json-encode body)))
         (url (ai-code-opencode-http--url conn path)))
    (url-retrieve
     url
     (lambda (status)
       (when callback
         (if (plist-get status :error)
             (funcall callback nil)
           (funcall callback (ai-code-opencode-http--parse-json-response)))))
     nil t)))

;;; API functions

(defun ai-code-opencode-http--health (conn callback)
  "Check server health via CONN; call CALLBACK with response or nil."
  (ai-code-opencode-http--do-request conn "GET" "/global/health" nil callback))

(defun ai-code-opencode-http--session-create (conn callback)
  "Create a new Opencode session via CONN.
Call CALLBACK with the session ID string."
  (ai-code-opencode-http--do-request
   conn "POST" "/session" nil
   (lambda (data)
     (when callback
       (funcall callback (and data (alist-get 'id data)))))))

(defun ai-code-opencode-http--session-prompt (conn session-id text callback)
  "Send TEXT to SESSION-ID via CONN.
Call CALLBACK when the request is acknowledged."
  (ai-code-opencode-http--do-request
   conn "POST"
   (format "/session/%s/prompt_async" session-id)
   `((parts . [((type . "text") (text . ,text))]))
   callback))
```

### Step 4: Run new tests — PASS

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-session-create-calls-correct-url \
         ai-code-opencode-http-test-session-prompt-body))"
```

### Step 5: Full suite — no regressions

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit 2>&1 | tail -5
```

### Step 6: Commit

```bash
git add ai-code-opencode-http.el test/test_ai-code-opencode-http.el
git commit -m "feat: add HTTP client functions (health, session-create, session-prompt)"
```

---

## Task 3: SSE event parser

**Files:**
- Modify: `ai-code-opencode-http.el`
- Modify: `test/test_ai-code-opencode-http.el`

### Step 1: Write failing tests

```elisp
(ert-deftest ai-code-opencode-http-test-sse-parse-data-line ()
  "SSE parser returns parsed alist for a valid data: line."
  (let ((event (ai-code-opencode-http--sse-parse-line
                "data: {\"type\":\"message.text.delta\",\"sessionID\":\"s1\",\"delta\":\"Hi\"}")))
    (should event)
    (should (equal (alist-get 'type event) "message.text.delta"))
    (should (equal (alist-get 'delta event) "Hi"))))

(ert-deftest ai-code-opencode-http-test-sse-parse-blank-line ()
  "SSE parser returns nil for a blank line."
  (should-not (ai-code-opencode-http--sse-parse-line "")))

(ert-deftest ai-code-opencode-http-test-sse-parse-comment-line ()
  "SSE parser returns nil for a comment line (: prefix)."
  (should-not (ai-code-opencode-http--sse-parse-line ": keepalive")))

(ert-deftest ai-code-opencode-http-test-sse-parse-non-data-line ()
  "SSE parser returns nil for lines without data: prefix."
  (should-not (ai-code-opencode-http--sse-parse-line "event: message.finish")))
```

### Step 2: Run to confirm FAIL

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-sse-parse-data-line \
         ai-code-opencode-http-test-sse-parse-blank-line \
         ai-code-opencode-http-test-sse-parse-comment-line \
         ai-code-opencode-http-test-sse-parse-non-data-line))"
```

### Step 3: Implement SSE parser + curl subscriber

Add to `ai-code-opencode-http.el`:

```elisp
;;; SSE event parsing

(defun ai-code-opencode-http--sse-parse-line (line)
  "Parse a single SSE LINE. Returns a JSON alist or nil.
Only lines starting with \"data: \" carry a payload; all others return nil."
  (when (and (stringp line)
             (not (string-empty-p line))
             (string-prefix-p "data: " line))
    (let ((payload (substring line 6)))
      (condition-case nil
          (with-temp-buffer
            (insert payload)
            (goto-char (point-min))
            (if (fboundp 'json-parse-buffer)
                (json-parse-buffer :object-type 'alist :array-type 'vector
                                   :null-object nil :false-object nil)
              (let ((json-false nil)) (json-read))))
        (error nil)))))

(defun ai-code-opencode-http--sse-process-filter (conn session-buffer process output)
  "Process SSE OUTPUT from PROCESS for CONN, routing events to SESSION-BUFFER."
  (dolist (line (split-string output "\n"))
    (when-let ((event (ai-code-opencode-http--sse-parse-line line)))
      (when (buffer-live-p session-buffer)
        (with-current-buffer session-buffer
          (ai-code-opencode-http--handle-sse-event event))))))

(defun ai-code-opencode-http--sse-subscribe (conn session-buffer)
  "Start a curl SSE subscription for CONN, routing events to SESSION-BUFFER.
Returns the curl process."
  (let* ((url (ai-code-opencode-http--url conn "/event"))
         (dir-header (format "x-opencode-directory: %s"
                             (url-hexify-string
                              (directory-file-name
                               (ai-code-opencode-http--connection-directory conn)))))
         (buf (get-buffer-create
               (format " *opencode-sse<%s>*"
                       (ai-code-opencode-http--connection-directory conn))))
         (proc (start-process "opencode-sse" buf
                              "curl" "-N" "-s" "-S"
                              "-H" dir-header
                              url)))
    (set-process-filter
     proc
     (lambda (process output)
       (ai-code-opencode-http--sse-process-filter conn session-buffer process output)))
    (set-process-query-on-exit-flag proc nil)
    proc))
```

### Step 4: Run new tests — PASS

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-sse-parse-data-line \
         ai-code-opencode-http-test-sse-parse-blank-line \
         ai-code-opencode-http-test-sse-parse-comment-line \
         ai-code-opencode-http-test-sse-parse-non-data-line))"
```

### Step 5: Full suite — no regressions

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit 2>&1 | tail -5
```

### Step 6: Commit

```bash
git add ai-code-opencode-http.el test/test_ai-code-opencode-http.el
git commit -m "feat: add SSE event parser and curl subscriber"
```

---

## Task 4: Session buffer mode + response renderer

**Files:**
- Modify: `ai-code-opencode-http.el`
- Modify: `test/test_ai-code-opencode-http.el`

### Step 1: Write failing tests

```elisp
(ert-deftest ai-code-opencode-http-test-session-mode-is-derived-from-special-mode ()
  "ai-code-opencode-http-session-mode must derive from special-mode."
  (with-temp-buffer
    (ai-code-opencode-http-session-mode)
    (should (derived-mode-p 'special-mode))))

(ert-deftest ai-code-opencode-http-test-session-buffer-input-area-is-writable ()
  "Content inserted after the input marker in a session buffer must be writable."
  (with-temp-buffer
    (ai-code-opencode-http-session-mode)
    (ai-code-opencode-http--session-buffer-init (current-buffer))
    (let ((inhibit-read-only t))
      ;; Simulate being in the input area.
      (goto-char (point-max))
      (should-not (get-text-property (point) 'read-only)))))

(ert-deftest ai-code-opencode-http-test-render-text-delta-appends-to-response-region ()
  "render-text-delta must append text to the current assistant response region."
  (with-temp-buffer
    (ai-code-opencode-http-session-mode)
    (ai-code-opencode-http--session-buffer-init (current-buffer))
    ;; Start a response, then delta.
    (ai-code-opencode-http--response-begin (current-buffer))
    (ai-code-opencode-http--render-text-delta (current-buffer) "Hello")
    (ai-code-opencode-http--render-text-delta (current-buffer) " world")
    (should (string-match-p "Hello world" (buffer-string)))))
```

### Step 2: Run to confirm FAIL

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-session-mode-is-derived-from-special-mode \
         ai-code-opencode-http-test-session-buffer-input-area-is-writable \
         ai-code-opencode-http-test-render-text-delta-appends-to-response-region))"
```

### Step 3: Implement session buffer mode + renderer

Add to `ai-code-opencode-http.el`:

```elisp
;;; Session buffer mode

(defvar-local ai-code-opencode-http--session-id nil
  "The Opencode session ID for this buffer.")

(defvar-local ai-code-opencode-http--connection nil
  "The Opencode HTTP connection for this buffer.")

(defvar-local ai-code-opencode-http--response-end-marker nil
  "Marker tracking the end of the conversation (start of input area).")

(defvar-local ai-code-opencode-http--current-response-marker nil
  "Marker for the start of the current (in-progress) assistant response.")

(defvar ai-code-opencode-http-session-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'ai-code-opencode-http-send-input)
    (define-key map (kbd "C-c C-k") #'ai-code-opencode-http-interrupt)
    map)
  "Keymap for `ai-code-opencode-http-session-mode'.")

(define-derived-mode ai-code-opencode-http-session-mode special-mode "Opencode"
  "Major mode for Opencode native buffer sessions.
Conversation history above the input marker is read-only.
The input area below is freely editable."
  (use-local-map ai-code-opencode-http-session-mode-map)
  (setq-local truncate-lines nil))

(defun ai-code-opencode-http--session-buffer-init (buffer)
  "Initialize BUFFER as an Opencode session buffer."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (setq-local ai-code-opencode-http--response-end-marker
                  (point-max-marker))
      (set-marker-insertion-type ai-code-opencode-http--response-end-marker nil)
      (insert "\n")
      (add-text-properties (point-min) (1- (point-max))
                           '(read-only t front-sticky (read-only))))))

;;; Response rendering

(defun ai-code-opencode-http--response-begin (buffer)
  "Insert the assistant response header in BUFFER and set the response marker."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position ai-code-opencode-http--response-end-marker))
        (insert "\nAssistant: ")
        (setq-local ai-code-opencode-http--current-response-marker
                    (point-marker))
        (add-text-properties
         (point-min)
         (marker-position ai-code-opencode-http--response-end-marker)
         '(read-only t front-sticky (read-only)))))))

(defun ai-code-opencode-http--render-text-delta (buffer text)
  "Append TEXT to the in-progress assistant response in BUFFER."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position ai-code-opencode-http--response-end-marker))
        (insert text)
        (add-text-properties
         (- (point) (length text)) (point)
         '(read-only t front-sticky (read-only)))))))

(defun ai-code-opencode-http--response-finish (buffer)
  "Finalize the in-progress assistant response in BUFFER."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position ai-code-opencode-http--response-end-marker))
        (unless (bolp) (insert "\n"))))))

;;; SSE event handler (buffer-local dispatch)

(defun ai-code-opencode-http--handle-sse-event (event)
  "Handle a parsed SSE EVENT alist in the current session buffer."
  (let ((type (alist-get 'type event)))
    (cond
     ((string= type "message.text.delta")
      (unless ai-code-opencode-http--current-response-marker
        (ai-code-opencode-http--response-begin (current-buffer)))
      (ai-code-opencode-http--render-text-delta
       (current-buffer) (alist-get 'delta event)))
     ((string= type "message.finish")
      (ai-code-opencode-http--response-finish (current-buffer))
      (setq-local ai-code-opencode-http--current-response-marker nil))
     ((string= type "message.error")
      (ai-code-opencode-http--render-text-delta
       (current-buffer)
       (format "\n[Error: %s]\n" (alist-get 'error event)))
      (setq-local ai-code-opencode-http--current-response-marker nil)))))

;;; Input sending

(defun ai-code-opencode-http--insert-user-prompt (buffer text)
  "Insert a user prompt TEXT into BUFFER's conversation area."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (marker-position ai-code-opencode-http--response-end-marker))
        (insert (format "\nYou: %s\n" text))
        (add-text-properties
         (point-min)
         (marker-position ai-code-opencode-http--response-end-marker)
         '(read-only t front-sticky (read-only)))))))

(defun ai-code-opencode-http--read-input (buffer)
  "Return the current input text from BUFFER and clear the input area."
  (with-current-buffer buffer
    (let* ((input-start (marker-position ai-code-opencode-http--response-end-marker))
           (text (string-trim (buffer-substring-no-properties input-start (point-max)))))
      (let ((inhibit-read-only t))
        (delete-region input-start (point-max)))
      text)))

(defun ai-code-opencode-http-send-input ()
  "Send the current input to Opencode and clear the input area."
  (interactive)
  (let* ((buffer (current-buffer))
         (text (ai-code-opencode-http--read-input buffer)))
    (unless (string-empty-p text)
      (ai-code-opencode-http--insert-user-prompt buffer text)
      (ai-code-opencode-http--session-prompt
       ai-code-opencode-http--connection
       ai-code-opencode-http--session-id
       text
       #'ignore))))

(defun ai-code-opencode-http-interrupt ()
  "Abort the current Opencode response."
  (interactive)
  (message "Opencode: interrupt not yet implemented"))
```

### Step 4: Run new tests — PASS

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-session-mode-is-derived-from-special-mode \
         ai-code-opencode-http-test-session-buffer-input-area-is-writable \
         ai-code-opencode-http-test-render-text-delta-appends-to-response-region))"
```

### Step 5: Full suite — no regressions

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit 2>&1 | tail -5
```

### Step 6: Commit

```bash
git add ai-code-opencode-http.el test/test_ai-code-opencode-http.el
git commit -m "feat: add session buffer mode and response renderer"
```

---

## Task 5: Server start/stop + public entry point + refactor `ai-code-opencode.el`

**Files:**
- Modify: `ai-code-opencode-http.el` (complete server management + entry point)
- Modify: `ai-code-opencode.el` (add defcustom + dispatch)
- Modify: `test/test_ai-code-opencode-http.el`
- Modify: `test/test_ai-code-opencode.el`

### Step 1: Write failing tests

Append to `test/test_ai-code-opencode-http.el`:

```elisp
(ert-deftest ai-code-opencode-http-test-server-command ()
  "Server start command must use opencode serve with correct flags."
  (let* ((conn (ai-code-opencode-http--connection-create
                :hostname "127.0.0.1" :port 5100 :directory "/tmp/"))
         (cmd (ai-code-opencode-http--server-command conn)))
    (should (member "serve" cmd))
    (should (member "--hostname" cmd))
    (should (member "127.0.0.1" cmd))
    (should (member "--port" cmd))
    (should (member "5100" cmd))))
```

Append to `test/test_ai-code-opencode.el`:

```elisp
(ert-deftest ai-code-test-opencode-has-use-http-mode-defcustom ()
  "ai-code-opencode.el must define ai-code-opencode-use-http-mode."
  (with-temp-buffer
    (insert-file-contents "ai-code-opencode.el")
    (goto-char (point-min))
    (should (re-search-forward
             "^(defcustom ai-code-opencode-use-http-mode\\_>" nil t))))

(ert-deftest ai-code-test-opencode-dispatches-to-http-when-flag-set ()
  "When ai-code-opencode-use-http-mode is t, opencode dispatches to http entry."
  (let (http-called)
    (cl-letf (((symbol-function 'ai-code-opencode-http)
               (lambda (&rest _) (setq http-called t)))
              ((symbol-function 'ai-code-backends-infra--start-cli-session)
               (lambda (&rest _) nil)))
      (let ((ai-code-opencode-use-http-mode t))
        (ai-code-opencode nil)))
    (should http-called)))
```

### Step 2: Run to confirm FAIL

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  -l test/test_ai-code-opencode.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-server-command \
         ai-code-test-opencode-has-use-http-mode-defcustom \
         ai-code-test-opencode-dispatches-to-http-when-flag-set))"
```

### Step 3: Implement server start/stop + entry point in `ai-code-opencode-http.el`

Add server management + `ai-code-opencode-http` entry point:

```elisp
;;; Server process management

(defvar ai-code-opencode-http--connections (make-hash-table :test 'equal)
  "Registry mapping directories to active HTTP connections.")

(defun ai-code-opencode-http--server-command (conn)
  "Return the process command list to start the server for CONN."
  (let ((executable (executable-find ai-code-opencode-http-program)))
    (unless executable
      (error "Opencode executable not found: %s" ai-code-opencode-http-program))
    (list executable "serve"
          "--hostname" (ai-code-opencode-http--connection-hostname conn)
          "--port" (number-to-string (ai-code-opencode-http--connection-port conn)))))

(defun ai-code-opencode-http--start-server (conn on-ready)
  "Start the Opencode server for CONN; call ON-READY with CONN when ready."
  (let* ((dir (ai-code-opencode-http--connection-directory conn))
         (cmd (ai-code-opencode-http--server-command conn))
         (buf (get-buffer-create (format " *opencode-server<%s>*" dir)))
         (default-directory dir)
         (proc (apply #'start-process "opencode-server" buf cmd))
         (timeout-timer
          (run-at-time ai-code-opencode-http-ready-timeout nil
                       (lambda ()
                         (error "Opencode server did not start within %ds"
                                ai-code-opencode-http-ready-timeout)))))
    (setf (ai-code-opencode-http--connection-process conn) proc)
    (set-process-query-on-exit-flag proc nil)
    (set-process-filter
     proc
     (lambda (_process output)
       (when (buffer-live-p buf)
         (with-current-buffer buf (insert output)))
       (when (string-match-p "opencode server listening on" output)
         (cancel-timer timeout-timer)
         (funcall on-ready conn))))))

(defun ai-code-opencode-http--get-or-start-server (directory on-ready)
  "Return the connection for DIRECTORY, starting the server if needed.
Call ON-READY with the connection once ready."
  (let* ((normalized (file-name-as-directory (expand-file-name directory)))
         (existing (gethash normalized ai-code-opencode-http--connections)))
    (if (and existing
             (let ((proc (ai-code-opencode-http--connection-process existing)))
               (and proc (process-live-p proc))))
        (funcall on-ready existing)
      (let ((conn (ai-code-opencode-http--connection-create
                   :hostname ai-code-opencode-http-host
                   :port ai-code-opencode-http-port
                   :directory normalized)))
        (puthash normalized conn ai-code-opencode-http--connections)
        (ai-code-opencode-http--start-server
         conn
         (lambda (ready-conn)
           (puthash normalized ready-conn ai-code-opencode-http--connections)
           (funcall on-ready ready-conn)))))))

;;; Public entry point

;;;###autoload
(defun ai-code-opencode-http (&optional directory)
  "Open an Opencode native session buffer in DIRECTORY.
Start the Opencode HTTP server if not already running, create a new session,
and display it in a native Emacs buffer with full scrollback support."
  (interactive (list (or (when-let ((proj (project-current)))
                           (project-root proj))
                         default-directory)))
  (let ((dir (or directory default-directory)))
    (ai-code-opencode-http--get-or-start-server
     dir
     (lambda (conn)
       (ai-code-opencode-http--session-create
        conn
        (lambda (session-id)
          (if (not session-id)
              (message "Opencode: failed to create session")
            (let* ((buf-name (format "*opencode-http:%s*"
                                     (abbreviate-file-name dir)))
                   (buf (get-buffer-create buf-name)))
              (with-current-buffer buf
                (ai-code-opencode-http-session-mode)
                (setq-local ai-code-opencode-http--session-id session-id)
                (setq-local ai-code-opencode-http--connection conn)
                (ai-code-opencode-http--session-buffer-init buf)
                (ai-code-opencode-http--sse-subscribe conn buf))
              (pop-to-buffer buf)))))))))

(provide 'ai-code-opencode-http)
;;; ai-code-opencode-http.el ends here
```

### Step 4: Add `defcustom` + dispatch to `ai-code-opencode.el`

In `ai-code-opencode.el`, after the existing `defcustom ai-code-opencode-extra-env-vars` block, add:

```elisp
(defcustom ai-code-opencode-use-http-mode nil
  "When non-nil, use the native Emacs buffer HTTP mode instead of the TUI.
The HTTP mode starts `opencode serve' as a background process and renders
conversations in a native buffer, providing unlimited scrollback history.
Requires the `curl' command on PATH for SSE streaming."
  :type 'boolean
  :group 'ai-code-opencode)
```

Modify the `ai-code-opencode` function body to check the flag:

```elisp
;;;###autoload
(defun ai-code-opencode (&optional arg)
  "Start Opencode using `ai-code-backends-infra' logic.
When `ai-code-opencode-use-http-mode' is non-nil, start the native
HTTP mode instead.  With prefix ARG, prompt for CLI args (TUI mode only)."
  (interactive "P")
  (if ai-code-opencode-use-http-mode
      (progn (require 'ai-code-opencode-http) (ai-code-opencode-http))
    (ai-code-backends-infra--start-cli-session
     (list :program ai-code-opencode-program
           :switches ai-code-opencode-program-switches
           :label "Opencode"
           :process-table ai-code-opencode--processes
           :session-prefix ai-code-opencode--session-prefix
           :env-vars ai-code-opencode-extra-env-vars)
     arg)))
```

### Step 5: Run all new tests — PASS

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  -l test/test_ai-code-opencode-http.el \
  -l test/test_ai-code-opencode.el \
  --eval "(ert-run-tests-batch-and-exit \
    '(or ai-code-opencode-http-test-server-command \
         ai-code-test-opencode-has-use-http-mode-defcustom \
         ai-code-test-opencode-dispatches-to-http-when-flag-set))"
```

### Step 6: Full suite — no regressions

```
emacs -Q -batch -L . \
  --eval "(progn (require 'package) (package-initialize))" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit 2>&1 | tail -5
```

### Step 7: Commit

```bash
git add ai-code-opencode-http.el ai-code-opencode.el \
        test/test_ai-code-opencode-http.el test/test_ai-code-opencode.el
git commit -m "feat: add opencode HTTP mode entry point and use-http-mode dispatch"
```

---

## Summary of Changes

| File | What changes |
|------|-------------|
| `ai-code-opencode-http.el` | **New** — connection struct, URL helpers, HTTP client (`url.el`), SSE parser + curl subscriber, session buffer mode, response renderer, server management, `ai-code-opencode-http` entry point |
| `ai-code-opencode.el` | **Refactored** — adds `defcustom ai-code-opencode-use-http-mode`; `ai-code-opencode` dispatches to HTTP mode when enabled |
| `test/test_ai-code-opencode-http.el` | **New** — ERT tests for all components |
| `test/test_ai-code-opencode.el` | **Extended** — tests for new defcustom + dispatch |

**User activation:** Set `(setq ai-code-opencode-use-http-mode t)` in init and `M-x ai-code-opencode` opens a native buffer with unlimited scrollback.
