;;; ai-code-backends-infra-ghostel.el --- Ghostel support for AI Code terminals  -*- lexical-binding: t; -*-

;; Author: Kang Tu, realazy (cxa)
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Ghostel-specific support for `ai-code-backends-infra'.

;;; Code:

(require 'cl-lib)
(require 'ai-code-editor-viewport)
(require 'ai-code-ghostel-image-preview)
(require 'ai-code-session-link)

;; Prefer `ghostel-exec' for Ghostel backend startup when available, as
;; it simplifies process startup integration.

(defcustom ai-code-backends-infra-ghostel-kitty-graphics-mediums
  '(file temp-file)
  "Extra Kitty graphics image-loading mediums for AI Code Ghostel sessions.

Ghostel always supports direct inline image transmission.  Enabling `file'
and `temp-file' lets trusted local AI CLI tools display image files through
the Kitty graphics protocol as well.  `shared-mem' is intentionally not
enabled by default because it widens the terminal's local resource access."
  :type '(set (const :tag "Local file medium" file)
              (const :tag "Temp-file medium" temp-file)
              (const :tag "Shared-memory medium" shared-mem))
  :group 'ai-code-backends-infra)

(declare-function ai-code-backends-infra--configure-session-input-shortcuts
                  "ai-code-backends-infra" ())
(declare-function ai-code-session-attention-note-program-state
                  "ai-code-session-attention" (buffer state))
(declare-function ai-code-backends-infra--install-navigation-cursor-sync
                  "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-meaningful-output
                  "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra-note-busy-state
                  "ai-code-backends-infra" (buffer busy))
(declare-function ai-code-backends-infra--output-meaningful-p
                  "ai-code-backends-infra" (output))
(declare-function ai-code-backends-infra--set-session-directory
                  "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--send-string-with-paste
                  "ai-code-backends-infra"
                  (string paste send-function paste-function paste-active-p
                          backend-name))
(declare-function ai-code-backends-infra--sync-terminal-cursor
                  "ai-code-backends-infra" ())
(declare-function ai-code-editor-viewport-filter-output
                  "ai-code-editor-viewport-transport" (process output))
(declare-function ai-code-session-update-metadata
                  "ai-code-session" (id-or-buffer metadata))
(declare-function ghostel-exec "ghostel" (buffer program &optional args))
(declare-function ghostel-send-key "ghostel" (key-name &optional mods))
(declare-function ghostel-send-string "ghostel" (string))
(declare-function ghostel-paste-string "ghostel" (string))
(declare-function ghostel--mode-enabled "ghostel-module" (term mode))
(declare-function ghostel-cursor-point "ghostel" ())
(declare-function ghostel-ime-mode "ghostel-ime" (&optional arg))
(declare-function display-line-numbers-mode "display-line-numbers" (&optional arg))
(declare-function ai-code-session-link--recent-output-plain-text
                  "ai-code-session-link" (output))
(declare-function ai-code-session-link--image-preview-enabled-p
                  "ai-code-session-link" ())

(defvar ai-code-backends-infra--session-terminal-backend)
(defvar ai-code-backends-infra--session-directory)
(defvar ai-code-backends-infra--launch-program)
(defvar ai-code-session-link-inhibit-functions)
(defvar ghostel-eval-cmds)
(defvar ghostel-inhibit-redraw-functions)
(defvar ghostel-plain-link-detection-delay)
(defvar ghostel-kitty-graphics-mediums)
(defvar ghostel-glyph-scale-floor)
(defvar ghostel-readonly-default-mode)
(defvar ghostel-point-leave-input-mode)
(defvar ghostel--term)
(defvar ghostel-use-native-pty)
(eval-when-compile
  (defvar ghostel-buffer-name-function)
  (defvar ghostel-command-finish-functions)
  (defvar ghostel-command-start-functions)
  (defvar ghostel-kill-buffer-on-exit)
  (defvar ghostel-progress-function)
  (defvar ghostel-program-status-functions)
  (defvar ghostel-program-status)
  (defvar ghostel-set-title-function)
  (defvar ghostel--copy-mode-active)
  (defvar ghostel--fake-cursor-overlay)
  (defvar ghostel--cursor-char-pos)
  (defvar ghostel--input-mode)
  (defvar ghostel--repainted-region)
  (defvar display-line-numbers-mode))

(defconst ai-code-backends-infra-ghostel--editor-command
  "ai-code-editor-viewport"
  "Ghostel OSC 52;e command used for viewport editor requests.")

(defvar-local ai-code-backends-infra-ghostel--progress-function nil
  "Original Ghostel progress function captured before AI Code wrapping.")

(defconst ai-code-backends-infra-ghostel--linkify-redraw-delay 0.05
  "Seconds to wait before relinkifying recent Ghostel output.")

(defconst ai-code-backends-infra-ghostel--min-plain-link-detection-delay 0.05
  "Minimum `ghostel-plain-link-detection-delay' for AI Code sessions.
Cached links are restored from a zero-delay timer after each redraw.  A
non-positive detection delay makes Ghostel scan synchronously inside the
redraw, before that timer runs, so its stranded-link cleanup would see
session links whose text properties are still missing.  Any positive delay
lets restoration win the race.")

(defcustom ai-code-backends-infra-ghostel-anti-flicker t
  "Enable short output batching for Ghostel TUI redraws.

Interactive AI CLIs often repaint status rows by clearing and rewriting the
same terminal line in several process-output chunks.  Batching redraw-like
chunks prevents users from seeing those incomplete intermediate frames.

Output inside DEC 2026 synchronized-output frames is not batched: Ghostel
already holds those frames until they complete, so extra batching would
only delay rendering and keystroke echo.  Sessions on Ghostel's native PTY
never pass output through Emacs, so this option does not apply to them."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-render-delay 0.05
  "Maximum seconds to batch queued Ghostel redraw output.

The timer starts with the first redraw chunk, so continuous output cannot
postpone rendering indefinitely.  Chunks arriving within this interval are
rendered together, avoiding flashes of intermediate clear frames behind inline
image previews."
  :type 'number
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-enable-ime-integration t
  "Enable Ghostel IME integration in AI Code Ghostel sessions.

When available, `ghostel-ime-mode' defers Ghostel redraws while an
Emacs Lisp input-method composition is active, preventing active TUI
redraws from clobbering in-progress preedit text."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-inhibit-redraw-during-native-preedit t
  "Defer Ghostel redraws while a GUI-native preedit overlay is active.

This covers native input-method preedit paths that do not go through
`ghostel-ime-mode', such as GUI framework preedit overlays."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-inhibit-redraw-after-input nil
  "Defer Ghostel redraws briefly after user input in AI Code sessions.

Some GUI-native preedit underlines are not visible to Lisp as overlays or
text properties.  Deferring redraws during the short window after input keeps
animated status rows from repeatedly repainting the buffer over preedit text.
This is disabled by default because it can make interactive echo feel laggy."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-input-redraw-inhibit-delay 0.8
  "Seconds to keep Ghostel redraws deferred after recent user input."
  :type 'number
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-readonly-mode 'emacs
  "Buffer-local `ghostel-readonly-default-mode' for AI Code Ghostel sessions.

Ghostel's default `copy' mode pauses terminal redraws whenever a mouse click,
drag selection, or mark activation enters read-only mode, hiding final AI CLI
output until the next keystroke.  `emacs' enters `ghostel-emacs-mode' instead:
the buffer still becomes read-only so `M-w' and system copy work, while
terminal output continues rendering live.  Trade-off: output that repaints
the selected rows deactivates the selection, so a selection inside the live
viewport may vanish while the AI is still writing; selections in scrollback
are unaffected.  For a stable selection during output, use the explicit
`ghostel-copy-mode' command, which still freezes output on demand.
nil leaves Ghostel's own setting untouched.

Evil users who want visual state to own selection should enable
`evil-ghostel-mode'."
  :type '(choice (const :tag "Use Ghostel's setting" nil)
                 (const :tag "Live read-only (Emacs mode)" emacs)
                 (const :tag "Frozen read-only (Copy mode)" copy))
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-glyph-scale-floor 1.0
  "Buffer-local `ghostel-glyph-scale-floor' for AI Code Ghostel sessions.

Ghostel shrinks fallback glyphs until their font ascent and descent fit the
default font, which renders CJK text far smaller than Latin text.  1.0 keeps
fallback glyphs at natural size; rows containing them may grow slightly
taller.  nil leaves Ghostel's own setting untouched."
  :type '(choice (const :tag "Use Ghostel's setting" nil)
                 (float :tag "Minimum scale (0.0-1.0)"))
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-inhibit-point-leave-readonly t
  "Keep AI Code Ghostel sessions live when point leaves the terminal cursor.

Ghostel enters `ghostel-point-leave-input-mode' (copy mode by default) after
a minibuffer exits with point off the live cursor.  AI Code prompts read from
the minibuffer while terminal output moves the cursor, so a session can freeze
in copy mode and hide new output until the next key.  Non-nil sets
`ghostel-point-leave-input-mode' to nil in AI Code session buffers."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-inhibit-bidi t
  "Disable bidirectional text reordering in AI Code Ghostel sessions.

Terminal grids and TUI box-drawing frames render left-to-right; turning off
bidirectional scanning and the bidirectional parentheses algorithm speeds up
window pixel measurements and redisplay on large scrollbacks."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-disable-line-numbers t
  "Disable `display-line-numbers-mode' in AI Code Ghostel sessions.

Global line-number modes otherwise enable gutter line counting in terminal
buffers, adding redisplay work on every keystroke echo and shifting terminal
width when line digits grow."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-ghostel-native-preedit-overlay-symbols
  '(x-preedit-overlay pgtk-preedit-overlay ns-preedit-overlay
                      mac-preedit-overlay)
  "Overlay variables that may hold an active GUI-native preedit overlay."
  :type '(repeat symbol)
  :group 'ai-code-backends-infra)

(defconst ai-code-backends-infra-ghostel--preedit-properties
  '(preedit preedit-text input-method)
  "Text and overlay properties that identify in-progress preedit text.")

(defconst ai-code-backends-infra-ghostel--redraw-regexp
  "\033\\[[0-9;?]*[A-GJKMH]"
  "Regexp matching ANSI terminal redraw, clear, or cursor movement sequences.")

(defconst ai-code-backends-infra-ghostel--sync-output-regexp
  "\033\\[\\?2026\\([hl]\\)"
  "Regexp matching DEC 2026 synchronized-output begin and end sequences.")

(defconst ai-code-backends-infra-ghostel--native-output-sample-limit 16384
  "Maximum characters of a native PTY redraw region used for bookkeeping.
A full repaint after a resize can span the whole scrollback; only its tail
is needed to detect meaningful output and recent links.")

(defvar-local ai-code-backends-infra-ghostel--sync-output-open nil
  "Non-nil while the subprocess holds DEC 2026 synchronized output open.")

(defvar-local ai-code-backends-infra-ghostel--native-pty-session nil
  "Non-nil when Ghostel reads this session's PTY output natively.
Native PTY output goes straight into the terminal model without an Emacs
process filter, so AI Code tracks output from Ghostel's redraws instead.")

(defvar-local ai-code-backends-infra-ghostel--native-repainted-region nil
  "Buffer range repainted since the last native output bookkeeping pass.
The value is a (START . END) cons of positions, or nil.")

(defvar-local ai-code-backends-infra-ghostel--redraw-repainted-region nil
  "Buffer range repainted during the current Ghostel redraw.
The value is a (START . END) cons of positions, `none' when the redraw
painted nothing, or nil when repainted bounds were not tracked.")

(defvar-local ai-code-backends-infra-ghostel--render-queue nil
  "Queued Ghostel output waiting for anti-flicker rendering.")

(defvar-local ai-code-backends-infra-ghostel--render-timer nil
  "Timer used to flush `ai-code-backends-infra-ghostel--render-queue'.")

(defvar-local ai-code-backends-infra-ghostel--dim-foreground-active nil
  "Non-nil when AI Code injected an ANSI gray foreground for SGR dim text.")

(defvar-local ai-code-backends-infra-ghostel--foreground-state nil
  "Current foreground state tracked for AI Code Ghostel SGR normalization.
The value is nil for the default foreground, `explicit' for a foreground
set by the subprocess, and `injected' for AI Code's ANSI gray foreground.")

(defvar-local ai-code-backends-infra-ghostel--last-input-activity-time nil
  "Float timestamp of the most recent user input in this Ghostel session.")

(defconst ai-code-backends-infra-ghostel--process-filter-wrapped-property
  'ai-code-backends-infra-ghostel-process-filter-wrapped
  "Process property marking AI Code's Ghostel output filter wrapper.")

(defconst ai-code-backends-infra-ghostel--preserved-link-properties
  '(help-echo mouse-face keymap follow-link font-lock-face face
    ghostel-link-id ai-code-session-link ai-code-session-symbol-link
    ai-code-session-symbol-file ai-code-session-hover-link)
  "Text properties to preserve across Ghostel redraws.")

(defconst ai-code-backends-infra-ghostel--preserved-link-span-limit 512
  "Maximum number of clickable link spans retained per Ghostel session.
Every redraw walks the whole cache, so an unbounded scrollback of links
would make restoration cost grow with session length.")

(defvar-local ai-code-backends-infra-ghostel--preserved-link-spans nil
  "Cached clickable link spans restored after Ghostel redraws.
Ordered by ascending buffer position, oldest output first.")

(defvar-local ai-code-backends-infra-ghostel--link-restoration-timer nil
  "Timer restoring cached links after the current Ghostel redraw.")

(defun ai-code-backends-infra-ghostel-ensure-backend ()
  "Ensure the Ghostel backend is available."
  (unless (featurep 'ghostel) (require 'ghostel nil t))
  (unless (featurep 'ghostel)
    (user-error "The package ghostel is not installed")))

(defun ai-code-backends-infra-ghostel-navigation-mode-p ()
  "Return non-nil when the current Ghostel buffer is in a read-only mode."
  (or (bound-and-true-p ghostel--copy-mode-active)
      (memq ghostel--input-mode '(copy emacs))))

(defun ai-code-backends-infra-ghostel-install-navigation-cursor-sync ()
  "Install cursor synchronization for Ghostel navigation mode."
  (add-hook 'post-command-hook
            #'ai-code-backends-infra--sync-terminal-cursor nil t))

(defun ai-code-backends-infra-ghostel--ai-session-buffer-p (&optional buffer)
  "Return non-nil when BUFFER is an AI Code Ghostel session buffer."
  (when (buffer-live-p (or buffer (current-buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (and (boundp 'ai-code-backends-infra--session-terminal-backend)
           (eq ai-code-backends-infra--session-terminal-backend 'ghostel)))))

(defun ai-code-backends-infra-ghostel--native-editor-transport-p ()
  "Return non-nil when Ghostel supports native editor request callbacks."
  (and (boundp 'ghostel-eval-cmds)
       (fboundp 'ghostel--osc52-eval)))

(defun ai-code-backends-infra-ghostel--editor-frame-prefix ()
  "Return Ghostel's authenticated OSC 52;e editor frame prefix."
  (concat "\e]52;e;"
          ai-code-backends-infra-ghostel--editor-command
          " "
          (ai-code-editor-viewport-frame-token)
          " "))

(defun ai-code-backends-infra-ghostel--handle-editor-request (token payload)
  "Forward Ghostel editor TOKEN and PAYLOAD to the current viewport source."
  (ai-code-editor-viewport-handle-request
   (current-buffer) token payload))

(defun ai-code-backends-infra-ghostel--install-editor-transport ()
  "Whitelist the token-checked viewport command in the current buffer."
  (when (and ai-code-editor-viewport-enabled
             (ai-code-backends-infra-ghostel--native-editor-transport-p))
    (let* ((entry
            (list ai-code-backends-infra-ghostel--editor-command
                  #'ai-code-backends-infra-ghostel--handle-editor-request))
           (commands
            (cons
             entry
             (cl-remove
              ai-code-backends-infra-ghostel--editor-command
              ghostel-eval-cmds
              :key #'car
              :test #'string=))))
      (unless (equal ghostel-eval-cmds commands)
        (setq-local ghostel-eval-cmds commands)))))

(defun ai-code-backends-infra-ghostel--update-session-metadata (buffer metadata)
  "Merge METADATA into the AI Code session associated with BUFFER."
  (when (and (buffer-live-p buffer)
             (fboundp 'ai-code-session-update-metadata)
             (ai-code-backends-infra-ghostel--ai-session-buffer-p buffer))
    (with-current-buffer buffer
      (ai-code-session-update-metadata buffer metadata))))

(defun ai-code-backends-infra-ghostel--command-start (buffer)
  "Record a Ghostel OSC 133 command-start event for BUFFER."
  (ai-code-backends-infra-ghostel--update-session-metadata
   buffer
   (list :ghostel-command-state 'started
         :ghostel-command-started-at (float-time)
         :ghostel-command-finished-at nil
         :ghostel-command-exit-status nil
         :ghostel-status 'running)))

(defun ai-code-backends-infra-ghostel--command-finish (buffer exit-status)
  "Record a Ghostel OSC 133 command-finish event for BUFFER.
EXIT-STATUS is the status reported by Ghostel, or nil when unavailable."
  (ai-code-backends-infra-ghostel--update-session-metadata
   buffer
   (list :ghostel-command-state 'finished
         :ghostel-command-finished-at (float-time)
         :ghostel-command-exit-status exit-status
         :ghostel-status (if (and exit-status (/= exit-status 0))
                              'error
                            'idle))))

(defun ai-code-backends-infra-ghostel--progress-status (state)
  "Return an AI Code status symbol for Ghostel progress STATE."
  (pcase state
    ('remove 'idle)
    ('error 'error)
    ('pause 'paused)
    ((or 'set 'indeterminate) 'running)
    (_ 'running)))

(defun ai-code-backends-infra-ghostel--note-busy (busy)
  "Report the current session as BUSY or idle to AI Code infra."
  (when (fboundp 'ai-code-backends-infra-note-busy-state)
    (ai-code-backends-infra-note-busy-state (current-buffer) busy)))

(defun ai-code-backends-infra-ghostel--progress (state progress)
  "Record a Ghostel OSC 9;4 progress report and delegate to Ghostel.
STATE and PROGRESS use the signature of `ghostel-progress-function'."
  (when (ai-code-backends-infra-ghostel--ai-session-buffer-p)
    (ai-code-backends-infra-ghostel--update-session-metadata
     (current-buffer)
     (list :ghostel-progress-state state
           :ghostel-progress-value progress
           :ghostel-progress-updated-at (float-time)
           :ghostel-status
           (ai-code-backends-infra-ghostel--progress-status state))))
  (when (and ai-code-backends-infra-ghostel--progress-function
             (not (eq ai-code-backends-infra-ghostel--progress-function
                      #'ai-code-backends-infra-ghostel--progress)))
    (funcall ai-code-backends-infra-ghostel--progress-function state progress)))

(defun ai-code-backends-infra-ghostel--program-status (_id _old _new)
  "Snapshot Ghostel's current program status records.
The hook supplies ID, OLD and NEW; read the complete current records so
a child update or removal cannot overwrite the root with stale state.
Leave presentation and notifications to Ghostel's existing handlers."
  (when (ai-code-backends-infra-ghostel--ai-session-buffer-p)
    (let* ((records ghostel-program-status)
           ;; Match Ghostel's presentation: blocked/error children take
           ;; precedence; ordinary child progress does not replace the root.
           (record (cdr (or (cl-find-if
                            (lambda (entry)
                              (memq (plist-get (cdr entry) :state)
                                    '(blocked error)))
                            records)
                           (assoc "" records))))
           (state (plist-get record :state)))
      (ai-code-backends-infra-ghostel--update-session-metadata
       (current-buffer)
       (list :ghostel-program-status (copy-tree records)
             :ghostel-program-state state
             :ghostel-program-kind (plist-get record :kind)
             :ghostel-progress-state state
             :ghostel-progress-value (plist-get record :progress)
             :ghostel-progress-updated-at (float-time)
             :ghostel-status (pcase state
                               ('working 'running)
                               ('blocked 'paused)
                               ('error 'error)
                               (_ 'idle))))
      (when (fboundp 'ai-code-session-attention-note-program-state)
        (ai-code-session-attention-note-program-state (current-buffer) state))
      ;; The program reports when it works, so its repaints are not
      ;; responses.  Leaving `working' for any state needs the user, a
      ;; blocked one too; `waiting' above still wins over `done'.
      (ai-code-backends-infra-ghostel--note-busy (eq state 'working)))))

(defun ai-code-backends-infra-ghostel--install-lifecycle-hooks ()
  "Install Ghostel lifecycle hooks for the current AI Code session."
  (when (boundp 'ghostel-command-start-functions)
    (add-hook 'ghostel-command-start-functions
              #'ai-code-backends-infra-ghostel--command-start nil t))
  (when (boundp 'ghostel-command-finish-functions)
    (add-hook 'ghostel-command-finish-functions
              #'ai-code-backends-infra-ghostel--command-finish nil t))
  (if (boundp 'ghostel-program-status-functions)
      (add-hook 'ghostel-program-status-functions
                #'ai-code-backends-infra-ghostel--program-status nil t)
    (when (boundp 'ghostel-progress-function)
      (unless (eq ghostel-progress-function
                  #'ai-code-backends-infra-ghostel--progress)
        (setq-local ai-code-backends-infra-ghostel--progress-function
                    ghostel-progress-function))
      (setq-local ghostel-progress-function
                  #'ai-code-backends-infra-ghostel--progress))))

(defun ai-code-backends-infra-ghostel--trusted-local-session-p ()
  "Return non-nil when this Ghostel session can safely read local files."
  (not (file-remote-p
        (or ai-code-backends-infra--session-directory
            default-directory))))

(defun ai-code-backends-infra-ghostel--active-preedit-overlay-p
    (overlay buffer)
  "Return non-nil when OVERLAY is an active preedit overlay in BUFFER."
  (and (overlayp overlay)
       (eq (overlay-buffer overlay) buffer)
       (overlay-start overlay)
       (overlay-end overlay)
       (or (< (overlay-start overlay) (overlay-end overlay))
           (overlay-get overlay 'after-string)
           (overlay-get overlay 'before-string)
           (overlay-get overlay 'display))))

(defun ai-code-backends-infra-ghostel--preedit-value-active-p (value)
  "Return non-nil when VALUE represents active preedit state."
  (cond
   ((stringp value) (> (length value) 0))
   ((overlayp value) (overlay-buffer value))
   ((consp value) t)
   (t value)))

(defun ai-code-backends-infra-ghostel--preedit-property-active-p
    (getter object)
  "Return non-nil when GETTER finds a preedit property on OBJECT."
  (cl-some
   (lambda (property)
     (ai-code-backends-infra-ghostel--preedit-value-active-p
      (funcall getter object property)))
   ai-code-backends-infra-ghostel--preedit-properties))

(defun ai-code-backends-infra-ghostel--overlay-near-point-p
    (overlay point)
  "Return non-nil when OVERLAY is attached near POINT."
  (let ((start (overlay-start overlay))
        (end (overlay-end overlay)))
    (and start
         end
         (<= (1- start) point)
         (<= point (1+ end)))))

(defun ai-code-backends-infra-ghostel--margin-display-string-p (string)
  "Return non-nil when STRING is a margin display spec, not preedit text."
  (and (stringp string)
       (> (length string) 0)
       (let ((disp (get-text-property 0 'display string)))
         (and (consp disp)
              (or (eq (car disp) 'margin)
                  (and (consp (car disp))
                       (eq (caar disp) 'margin)))))))

(defun ai-code-backends-infra-ghostel--known-non-preedit-overlay-p
    (overlay)
  "Return non-nil when OVERLAY is known not to represent preedit text."
  (or (overlay-get overlay 'ai-code-session-image-preview)
      (and (boundp 'ghostel--fake-cursor-overlay)
           (eq overlay ghostel--fake-cursor-overlay))
      (ai-code-backends-infra-ghostel--margin-display-string-p
       (overlay-get overlay 'before-string))
      (ai-code-backends-infra-ghostel--margin-display-string-p
       (overlay-get overlay 'after-string))))

(defun ai-code-backends-infra-ghostel--point-preedit-overlay-p
    (overlay buffer point)
  "Return non-nil when OVERLAY looks like preedit text near POINT in BUFFER."
  (and (ai-code-backends-infra-ghostel--active-preedit-overlay-p
        overlay buffer)
       (ai-code-backends-infra-ghostel--overlay-near-point-p
        overlay point)
       (not
        (ai-code-backends-infra-ghostel--known-non-preedit-overlay-p
         overlay))
       (or (ai-code-backends-infra-ghostel--preedit-property-active-p
            #'overlay-get overlay)
           (overlay-get overlay 'after-string)
           (overlay-get overlay 'before-string)
           (overlay-get overlay 'display))))

(defun ai-code-backends-infra-ghostel--point-preedit-overlays-p
    (buffer)
  "Return non-nil when BUFFER has preedit overlays around point."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((point (point))
             (start (max (point-min) (1- point)))
             (end (min (point-max) (1+ point)))
             (overlays (delete-dups
                        (append (overlays-at point)
                                (overlays-in start end)))))
        (cl-some
         (lambda (overlay)
           (ai-code-backends-infra-ghostel--point-preedit-overlay-p
            overlay buffer point))
         overlays)))))

(defun ai-code-backends-infra-ghostel--point-preedit-properties-p
    (buffer)
  "Return non-nil when BUFFER has preedit text properties around point."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((positions (delete-dups
                        (list (point)
                              (max (point-min) (1- (point)))))))
        (cl-some
         (lambda (position)
           (and (<= (point-min) position)
                (< position (point-max))
                (ai-code-backends-infra-ghostel--preedit-property-active-p
                 #'get-text-property position)))
         positions)))))

(defun ai-code-backends-infra-ghostel--preedit-symbol-active-p ()
  "Return non-nil when a native preedit dynamic variable is active."
  (and (boundp 'preedit-text)
       (ai-code-backends-infra-ghostel--preedit-value-active-p
        (symbol-value 'preedit-text))))

(defun ai-code-backends-infra-ghostel--native-preedit-active-p
    (&optional buffer)
  "Return non-nil when BUFFER has an active GUI-native preedit overlay.

BUFFER defaults to the current buffer.  This function is installed in
`ghostel-inhibit-redraw-functions' for AI Code Ghostel sessions."
  (let ((buffer (or buffer (current-buffer))))
    (and ai-code-backends-infra-ghostel-inhibit-redraw-during-native-preedit
         (buffer-live-p buffer)
         (ai-code-backends-infra-ghostel--ai-session-buffer-p buffer)
         (with-current-buffer buffer
           (or
            (ai-code-backends-infra-ghostel--preedit-symbol-active-p)
            (cl-some
             (lambda (symbol)
               (and (boundp symbol)
                    (ai-code-backends-infra-ghostel--active-preedit-overlay-p
                     (symbol-value symbol)
                     buffer)))
             ai-code-backends-infra-ghostel-native-preedit-overlay-symbols)
            (ai-code-backends-infra-ghostel--point-preedit-overlays-p
             buffer)
            (ai-code-backends-infra-ghostel--point-preedit-properties-p
             buffer))))))

(defun ai-code-backends-infra-ghostel--note-input-activity ()
  "Record recent user input for Ghostel redraw protection."
  (when (ai-code-backends-infra-ghostel--ai-session-buffer-p)
    (setq ai-code-backends-infra-ghostel--last-input-activity-time
          (float-time))))

(defun ai-code-backends-infra-ghostel--recent-input-active-p
    (&optional buffer)
  "Return non-nil when BUFFER recently received user input."
  (let ((buffer (or buffer (current-buffer))))
    (and ai-code-backends-infra-ghostel-inhibit-redraw-after-input
         (buffer-live-p buffer)
         (ai-code-backends-infra-ghostel--ai-session-buffer-p buffer)
         (with-current-buffer buffer
           (and ai-code-backends-infra-ghostel--last-input-activity-time
                (< (- (float-time)
                      ai-code-backends-infra-ghostel--last-input-activity-time)
                   ai-code-backends-infra-ghostel-input-redraw-inhibit-delay))))))

(defun ai-code-backends-infra-ghostel--redraw-inhibited-p
    (&optional buffer)
  "Return non-nil when BUFFER should defer redraw or linkification."
  (let ((buffer (or buffer (current-buffer))))
    (or (ai-code-backends-infra-ghostel--native-preedit-active-p buffer)
        (ai-code-backends-infra-ghostel--recent-input-active-p buffer))))

(defun ai-code-backends-infra-ghostel--install-redraw-inhibition ()
  "Install redraw inhibition for the current Ghostel buffer."
  (when (or ai-code-backends-infra-ghostel-inhibit-redraw-during-native-preedit
            ai-code-backends-infra-ghostel-inhibit-redraw-after-input)
    (add-hook 'ghostel-inhibit-redraw-functions
              #'ai-code-backends-infra-ghostel--redraw-inhibited-p nil t)
    (add-hook 'ai-code-session-link-inhibit-functions
              #'ai-code-backends-infra-ghostel--redraw-inhibited-p nil t))
  (when ai-code-backends-infra-ghostel-inhibit-redraw-after-input
    (add-hook 'pre-command-hook
              #'ai-code-backends-infra-ghostel--note-input-activity nil t)
    (add-hook 'post-command-hook
              #'ai-code-backends-infra-ghostel--note-input-activity nil t)))

(defun ai-code-backends-infra-ghostel--link-properties-at (position)
  "Return preserved link properties at POSITION."
  (let (properties)
    (dolist (property ai-code-backends-infra-ghostel--preserved-link-properties)
      (when-let* ((value (get-text-property position property)))
        (setq properties (plist-put properties property value))))
    properties))

(defun ai-code-backends-infra-ghostel--link-properties-p (properties)
  "Return non-nil when PROPERTIES describe a clickable session link."
  (or (plist-get properties 'help-echo)
      (plist-get properties 'ai-code-session-link)
      (plist-get properties 'ai-code-session-hover-link)))

(defun ai-code-backends-infra-ghostel--link-spans-outside-region (start end)
  "Return cached link spans that do not overlap START to END.
Spans whose text no longer matches the buffer are dropped as stale."
  (let (kept)
    (dolist (span ai-code-backends-infra-ghostel--preserved-link-spans)
      (let ((span-start (plist-get span :start))
            (span-end (plist-get span :end)))
        (when (and (integer-or-marker-p span-start)
                   (integer-or-marker-p span-end)
                   (or (<= span-end start) (>= span-start end))
                   (<= (point-min) span-start)
                   (<= span-end (point-max))
                   (equal (buffer-substring-no-properties span-start span-end)
                          (plist-get span :text)))
          (push span kept))))
    (nreverse kept)))

(defun ai-code-backends-infra-ghostel--merge-preserved-link-spans
    (start end spans)
  "Merge SPANS covering START to END into the preserved-span cache.
Spans outside START to END are retained, so a tail-scoped linkify pass
does not evict links from earlier output.  The cache is ordered by buffer
position and trimmed to
`ai-code-backends-infra-ghostel--preserved-link-span-limit', evicting the
oldest output first."
  (let* ((merged
          (sort (append
                 (ai-code-backends-infra-ghostel--link-spans-outside-region
                  start end)
                 spans)
                (lambda (left right)
                  (< (plist-get left :start) (plist-get right :start)))))
         (excess (- (length merged)
                    ai-code-backends-infra-ghostel--preserved-link-span-limit)))
    (setq ai-code-backends-infra-ghostel--preserved-link-spans
          (if (> excess 0) (nthcdr excess merged) merged))))

(defun ai-code-backends-infra-ghostel--cache-preserved-link-spans
    (start end)
  "Cache clickable link spans between START and END for redraw restoration.
Only spans overlapping START to END are refreshed; see
`ai-code-backends-infra-ghostel--merge-preserved-link-spans'."
  (when (and (ai-code-backends-infra-ghostel--ai-session-buffer-p)
             (integer-or-marker-p start)
             (integer-or-marker-p end))
    (setq start (max (point-min) start)
          end (min (point-max) end))
    (when (< start end)
      (let ((position start)
            spans)
        (while (< position end)
          (let* ((next (or (next-property-change position nil end) end))
                 (properties
                  (ai-code-backends-infra-ghostel--link-properties-at
                   position)))
            (when (ai-code-backends-infra-ghostel--link-properties-p
                   properties)
              (push (list :start position
                          :end next
                          :text
                          (buffer-substring-no-properties position next)
                          :properties properties)
                    spans))
            (setq position next)))
        (when spans
          (ai-code-backends-infra-ghostel--merge-preserved-link-spans
           start end (nreverse spans)))))))

(defun ai-code-backends-infra-ghostel--link-span-properties-present-p
    (start end properties)
  "Return non-nil when PROPERTIES are already present from START to END."
  (let ((position start)
        (present t))
    (while (and present (< position end))
      (let ((remaining properties))
        (while (and present remaining)
          (let ((property (pop remaining))
                (value (pop remaining)))
            (unless (equal (get-text-property position property) value)
              (setq present nil)))))
      (setq position (or (next-property-change position nil end) end)))
    present))

(defun ai-code-backends-infra-ghostel--restore-preserved-link-spans
    (&optional start end)
  "Restore cached clickable links after a Ghostel redraw.
START and END optionally bound the redraw region."
  (when (and ai-code-backends-infra-ghostel--preserved-link-spans
             (ai-code-backends-infra-ghostel--ai-session-buffer-p))
    (let ((region-start (and (integer-or-marker-p start) start))
          (region-end (and (integer-or-marker-p end) end))
          (inhibit-read-only t)
          (inhibit-modification-hooks t))
      (cl-dolist (span ai-code-backends-infra-ghostel--preserved-link-spans)
        (let ((span-start (plist-get span :start))
              (span-end (plist-get span :end))
              (text (plist-get span :text))
              (properties (plist-get span :properties)))
          ;; Cached spans are sorted by ascending `:start', so stop once past
          ;; `region-end'.
          (when (and region-end
                     (integer-or-marker-p span-start)
                     (> span-start region-end))
            (cl-return))
          (when (and (integer-or-marker-p span-start)
                     (integer-or-marker-p span-end)
                     (<= (point-min) span-start)
                     (<= span-start span-end)
                     (<= span-end (point-max))
                     (or (not region-start) (>= span-end region-start))
                     (or (not region-end) (<= span-start region-end))
                     (equal (buffer-substring-no-properties
                             span-start span-end)
                            text)
                     (not
                      (ai-code-backends-infra-ghostel--link-span-properties-present-p
                       span-start span-end properties)))
            (add-text-properties span-start span-end properties)))))))

(defun ai-code-backends-infra-ghostel--restore-links-after-redraw (buffer)
  "Restore cached session links in BUFFER after a Ghostel redraw."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ai-code-backends-infra-ghostel--link-restoration-timer nil
            ai-code-backends-infra-ghostel--redraw-repainted-region nil)
      (ai-code-backends-infra-ghostel--restore-preserved-link-spans))))

(defun ai-code-backends-infra-ghostel--schedule-link-restoration (buffer)
  "Schedule cached link restoration after Ghostel redraws BUFFER.
Return nil so this public redraw hook never inhibits the redraw."
  (when (and (buffer-live-p buffer)
             (ai-code-backends-infra-ghostel--ai-session-buffer-p buffer))
    (with-current-buffer buffer
      (when (and (fboundp 'ghostel--schedule-link-detection)
                 (advice-member-p
                  #'ai-code-backends-infra-ghostel--capture-native-repainted-region
                  'ghostel--schedule-link-detection))
        (setq ai-code-backends-infra-ghostel--redraw-repainted-region 'none))
      (when (and ai-code-backends-infra-ghostel--preserved-link-spans
                 (not ai-code-backends-infra-ghostel--link-restoration-timer))
        (setq ai-code-backends-infra-ghostel--link-restoration-timer
              (run-at-time
               0 nil
               #'ai-code-backends-infra-ghostel--restore-links-after-redraw
               buffer)))))
  nil)

(defun ai-code-backends-infra-ghostel--cancel-link-restoration ()
  "Cancel pending cached link restoration in the current buffer."
  (when (timerp ai-code-backends-infra-ghostel--link-restoration-timer)
    (cancel-timer ai-code-backends-infra-ghostel--link-restoration-timer))
  (setq ai-code-backends-infra-ghostel--link-restoration-timer nil))

(defun ai-code-backends-infra-ghostel--restore-links-after-redraw-now
    (buffer &rest _)
  "Restore cached session links in BUFFER right after Ghostel redraws it.
Emacs may redisplay before the zero-delay restoration timer fires, showing
repainted rows without their links for one frame.  Restoring here, before
control returns to the command loop, prevents that flicker."
  (when (and (buffer-live-p buffer)
             (ai-code-backends-infra-ghostel--ai-session-buffer-p buffer))
    (with-current-buffer buffer
      (let ((repainted ai-code-backends-infra-ghostel--redraw-repainted-region))
        (setq ai-code-backends-infra-ghostel--redraw-repainted-region nil)
        (ai-code-backends-infra-ghostel--cancel-link-restoration)
        (pcase repainted
          ('none nil)
          (`(,start . ,stop)
           (ai-code-backends-infra-ghostel--restore-preserved-link-spans
            start stop))
          (_
           (ai-code-backends-infra-ghostel--restore-preserved-link-spans)))))))

(defun ai-code-backends-infra-ghostel--install-redraw-link-restoration ()
  "Restore links synchronously after each `ghostel--redraw-now'.
Ghostel has no public post-redraw hook, so this advises its private redraw
entry point.  When that function is unavailable, the timer scheduled from
`ghostel-inhibit-redraw-functions' remains the fallback."
  (when (and (fboundp 'ghostel--redraw-now)
             (not
              (advice-member-p
               #'ai-code-backends-infra-ghostel--restore-links-after-redraw-now
               'ghostel--redraw-now)))
    (advice-add 'ghostel--redraw-now :after
                #'ai-code-backends-infra-ghostel--restore-links-after-redraw-now)))

(defun ai-code-backends-infra-ghostel--floor-plain-link-detection-delay ()
  "Keep Ghostel's plain-link detection asynchronous in this buffer.
Raise a non-positive `ghostel-plain-link-detection-delay' to
`ai-code-backends-infra-ghostel--min-plain-link-detection-delay' buffer
locally, leaving the user's global preference untouched."
  (when (and (boundp 'ghostel-plain-link-detection-delay)
             (numberp ghostel-plain-link-detection-delay)
             (<= ghostel-plain-link-detection-delay 0))
    (setq-local ghostel-plain-link-detection-delay
                ai-code-backends-infra-ghostel--min-plain-link-detection-delay)))

(defun ai-code-backends-infra-ghostel--install-link-preservation ()
  "Preserve session links through Ghostel's public redraw hook.
Cache spans after each linkify pass, restore them after each redraw, drop
the pending restoration timer when the buffer dies, and keep Ghostel's
plain-link detection asynchronous so restoration runs first."
  (ai-code-backends-infra-ghostel--floor-plain-link-detection-delay)
  (ai-code-backends-infra-ghostel--install-redraw-link-restoration)
  (add-hook 'ghostel-inhibit-redraw-functions
            #'ai-code-backends-infra-ghostel--schedule-link-restoration t t)
  (add-hook 'ai-code-session-link-after-linkify-functions
            #'ai-code-backends-infra-ghostel--cache-preserved-link-spans nil t)
  (add-hook 'kill-buffer-hook
            #'ai-code-backends-infra-ghostel--cancel-link-restoration nil t))

(defun ai-code-backends-infra-ghostel--effective-kitty-graphics-mediums ()
  "Return Kitty graphics mediums for the current AI Code Ghostel session."
  (delete-dups
   (append (and (ai-code-backends-infra-ghostel--trusted-local-session-p)
                ai-code-backends-infra-ghostel-kitty-graphics-mediums)
           (and (boundp 'ghostel-kitty-graphics-mediums)
                ghostel-kitty-graphics-mediums))))

(defun ai-code-backends-infra-ghostel--configure-readonly-mode ()
  "Keep read-only selections from freezing live Ghostel output."
  (when ai-code-backends-infra-ghostel-readonly-mode
    (setq-local ghostel-readonly-default-mode
                ai-code-backends-infra-ghostel-readonly-mode)))

(defun ai-code-backends-infra-ghostel--configure-image-support ()
  "Configure Ghostel image support for the current AI Code session."
  (when (boundp 'ghostel-kitty-graphics-mediums)
    (setq-local ghostel-kitty-graphics-mediums
                (ai-code-backends-infra-ghostel--effective-kitty-graphics-mediums))))

(defun ai-code-backends-infra-ghostel--configure-glyph-scale ()
  "Apply `ai-code-backends-infra-ghostel-glyph-scale-floor' to this buffer."
  (when ai-code-backends-infra-ghostel-glyph-scale-floor
    (setq-local ghostel-glyph-scale-floor
                ai-code-backends-infra-ghostel-glyph-scale-floor)))

(defun ai-code-backends-infra-ghostel--configure-point-leave ()
  "Stop point leaving the cursor from freezing this session in copy mode."
  (when ai-code-backends-infra-ghostel-inhibit-point-leave-readonly
    (setq-local ghostel-point-leave-input-mode nil)))

(defun ai-code-backends-infra-ghostel--configure-display-performance ()
  "Configure display settings that keep Ghostel redraws fast."
  (when ai-code-backends-infra-ghostel-inhibit-bidi
    (setq-local bidi-display-reordering nil)
    (setq-local bidi-paragraph-direction 'left-to-right)
    (when (boundp 'bidi-inhibit-bpa)
      (setq-local bidi-inhibit-bpa t)))
  (when ai-code-backends-infra-ghostel-disable-line-numbers
    (when (boundp 'display-line-numbers)
      (setq-local display-line-numbers nil))
    (when (and (bound-and-true-p display-line-numbers-mode)
               (fboundp 'display-line-numbers-mode))
      (display-line-numbers-mode -1))))

(defun ai-code-backends-infra-ghostel--redraw-output-p (output)
  "Return non-nil when OUTPUT looks like a TUI redraw frame."
  (let* ((output (or output ""))
         (clear-count (1- (length (split-string output "\033\\[K"))))
         (cr-count (cl-count ?\15 output))
         (escape-count (cl-count ?\033 output))
         (output-length (length output))
         (escape-density (if (> output-length 0)
                             (/ (float escape-count) output-length)
                           0)))
    (or (string-match-p ai-code-backends-infra-ghostel--redraw-regexp output)
        (>= cr-count 2)
        (and (> escape-density 0.3) (>= clear-count 2)))))

(defun ai-code-backends-infra-ghostel--animated-status-key (output)
  "Return a plain-text animated status key for OUTPUT, or nil."
  (let ((plain (ai-code-session-link--recent-output-plain-text output)))
    (when (and (not (string= plain ""))
               (string-match-p "\\bWorking\\b" plain))
      plain)))

(defun ai-code-backends-infra-ghostel--animated-status-output-p
    (output)
  "Return non-nil when OUTPUT redraws an animated status row."
  (and (ai-code-backends-infra-ghostel--redraw-output-p output)
       (ai-code-backends-infra-ghostel--animated-status-key output)))

(defun ai-code-backends-infra-ghostel--skip-sgr-color-params (codes)
  "Skip extended SGR color parameters from CODES."
  (pcase (car codes)
    ("5" (nthcdr 2 codes))
    ("2" (nthcdr 4 codes))
    (_ (cdr codes))))

(defun ai-code-backends-infra-ghostel--sgr-code-number (code)
  "Return the SGR number for CODE, treating an empty parameter as reset."
  (string-to-number (if (string= code "") "0" code)))

(defun ai-code-backends-infra-ghostel--sgr-effect (codes)
  "Return the final foreground and intensity effect of SGR CODES."
  (let ((dim nil)
        (normal nil)
        (explicit-foreground nil)
        (foreground-reset nil)
        (foreground-state ai-code-backends-infra-ghostel--foreground-state)
        (remaining codes))
    (while remaining
      (let* ((code (pop remaining))
             (number (ai-code-backends-infra-ghostel--sgr-code-number code)))
        (cond
         ((= number 0)
          (setq dim nil
                normal t
                foreground-reset t
                foreground-state nil))
         ((= number 2)
          (setq dim t
                normal nil))
         ((= number 22)
          (setq dim nil
                normal t))
         ((= number 39)
          (setq foreground-reset t
                foreground-state nil))
         ((or (<= 30 number 37)
              (<= 90 number 97))
          (setq explicit-foreground t
                foreground-state 'explicit))
         ((= number 38)
          (setq explicit-foreground t
                foreground-state 'explicit)
          (setq remaining
                (ai-code-backends-infra-ghostel--skip-sgr-color-params
                 remaining)))
         ((= number 48)
          (setq remaining
                (ai-code-backends-infra-ghostel--skip-sgr-color-params
                 remaining))))))
    (list dim normal explicit-foreground foreground-reset foreground-state)))

(defun ai-code-backends-infra-ghostel--normalize-dim-sgr (output)
  "Render SGR dim text with the standard ANSI gray foreground in OUTPUT."
  (let ((start 0)
        (parts nil)
        (output (or output "")))
    (while (string-match "\e\\[\\([0-9;]*\\)m" output start)
      (let* ((match-beginning (match-beginning 0))
             (match-end (match-end 0))
             (sequence (match-string 0 output))
             (params (match-string 1 output))
             (codes (if (string= params "") '("0") (split-string params ";")))
             (was-injected
              (eq ai-code-backends-infra-ghostel--foreground-state
                  'injected)))
        (cl-destructuring-bind
            (dim normal explicit-foreground foreground-reset foreground-state)
            (ai-code-backends-infra-ghostel--sgr-effect codes)
          (push (substring output start match-beginning) parts)
          (push
           (cond
            ((and dim (null foreground-state))
             (setq ai-code-backends-infra-ghostel--foreground-state 'injected
                   ai-code-backends-infra-ghostel--dim-foreground-active t)
             (format "\e[%sm" (mapconcat #'identity (append codes '("90")) ";")))
            ((and normal
                  was-injected
                  (not foreground-reset)
                  (not explicit-foreground))
             (setq ai-code-backends-infra-ghostel--foreground-state nil
                   ai-code-backends-infra-ghostel--dim-foreground-active nil)
             (format "\e[%sm" (mapconcat #'identity (append codes '("39")) ";")))
            (t
             (setq ai-code-backends-infra-ghostel--foreground-state
                   foreground-state
                   ai-code-backends-infra-ghostel--dim-foreground-active
                   (eq foreground-state 'injected))
             sequence))
           parts)
          (setq start match-end))))
    (push (substring output start) parts)
    (apply #'concat (nreverse parts))))

(defun ai-code-backends-infra-ghostel--render-output
    (buffer orig-filter process output)
  "Render OUTPUT for PROCESS in BUFFER and run AI Code bookkeeping.
ORIG-FILTER is Ghostel's original process filter."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((output (ai-code-backends-infra-ghostel--normalize-dim-sgr
                      output))
             (animated-status-output
              (ai-code-backends-infra-ghostel--animated-status-output-p
               output)))
        ;; Preserve short-lived screenshot bytes before Ghostel redraws or the
        ;; producer has a chance to unlink its temporary file.
        (ai-code-ghostel-image-preview-capture-output output)
        (when orig-filter
          (funcall orig-filter process output))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (ai-code-backends-infra--output-meaningful-p output)
              (ai-code-backends-infra--note-meaningful-output))
            (unless animated-status-output
              (ai-code-session-link--schedule-linkify-recent-output
               buffer
               output
               ai-code-backends-infra-ghostel--linkify-redraw-delay))))))))

(defun ai-code-backends-infra-ghostel--flush-render-queue
    (buffer orig-filter process)
  "Render queued Ghostel output for BUFFER using ORIG-FILTER and PROCESS."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ai-code-backends-infra-ghostel--render-timer nil)
      (when ai-code-backends-infra-ghostel--render-queue
        (let ((output ai-code-backends-infra-ghostel--render-queue))
          (setq ai-code-backends-infra-ghostel--render-queue nil)
          (ai-code-backends-infra-ghostel--render-output
           buffer orig-filter process output))))))

(defun ai-code-backends-infra-ghostel--track-sync-output (output)
  "Update DEC 2026 synchronized-output state from OUTPUT.
Return non-nil when OUTPUT belongs to a synchronized-output frame, that
is, when a frame was already open or OUTPUT begins or ends one."
  (let ((was-open ai-code-backends-infra-ghostel--sync-output-open)
        (start 0)
        (seen nil))
    (while (string-match ai-code-backends-infra-ghostel--sync-output-regexp
                         output start)
      (setq seen t
            ai-code-backends-infra-ghostel--sync-output-open
            (string= (match-string 1 output) "h")
            start (match-end 0)))
    (or was-open seen)))

(defun ai-code-backends-infra-ghostel--handle-process-output
    (buffer orig-filter process output)
  "Handle Ghostel PROCESS OUTPUT for BUFFER through ORIG-FILTER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((synchronized
             (ai-code-backends-infra-ghostel--track-sync-output
              (or output ""))))
        (if (and ai-code-backends-infra-ghostel-anti-flicker
                 (or ai-code-backends-infra-ghostel--render-queue
                     ;; Ghostel holds synchronized frames until they end.
                     (and (not synchronized)
                          (ai-code-backends-infra-ghostel--redraw-output-p
                           output))))
            (progn
              (setq ai-code-backends-infra-ghostel--render-queue
                    (concat ai-code-backends-infra-ghostel--render-queue
                            output))
              (unless ai-code-backends-infra-ghostel--render-timer
                (setq ai-code-backends-infra-ghostel--render-timer
                      (run-at-time
                       ai-code-backends-infra-ghostel-render-delay nil
                       #'ai-code-backends-infra-ghostel--flush-render-queue
                       buffer
                       orig-filter
                       process))))
          (ai-code-backends-infra-ghostel--render-output
           buffer orig-filter process output))))))

(defun ai-code-backends-infra-ghostel--native-event-pipe-p (process)
  "Return non-nil when PROCESS is Ghostel's native PTY event pipe.
With Ghostel's native PTY a module thread reads the child output and feeds
it straight into the terminal.  The Emacs process is only an event pipe
whose filter receives Lisp event forms, not terminal output."
  (and (processp process)
       (or (process-get process 'ghostel--native-pid)
           (eq (process-filter process) 'ghostel--events-filter))
       t))

(defun ai-code-backends-infra-ghostel--wrap-process-filter
    (buffer process)
  "Wrap PROCESS output for the AI Code Ghostel session in BUFFER.
Ghostel's native PTY event pipe is left alone; see
`ai-code-backends-infra-ghostel--install-native-output-tracking'."
  (when (and (buffer-live-p buffer)
             (processp process)
             (not (ai-code-backends-infra-ghostel--native-event-pipe-p
                   process))
             (not
              (process-get
               process
               ai-code-backends-infra-ghostel--process-filter-wrapped-property)))
    (let ((orig-filter (process-filter process)))
      (process-put
       process
       ai-code-backends-infra-ghostel--process-filter-wrapped-property
       t)
      (set-process-filter
       process
       (lambda (proc output)
         (let ((target (or (ignore-errors (process-buffer proc))
                           buffer)))
           (when (buffer-live-p target)
             (ai-code-backends-infra-ghostel--handle-process-output
              target orig-filter proc
              (ai-code-editor-viewport-filter-output proc output)))))))))

(defun ai-code-backends-infra-ghostel--capture-native-repainted-region
    (&optional begin end)
  "Record rows Ghostel repainted in an AI Code session.
Installed as `:before' advice on `ghostel--schedule-link-detection', which
runs after each render.  Newer Ghostel publishes the range in
`ghostel--repainted-region' and clears it there; older versions pass it
as BEGIN and END."
  (let ((ai-session (ai-code-backends-infra-ghostel--ai-session-buffer-p)))
    (when (or ai-code-backends-infra-ghostel--native-pty-session ai-session)
      (let ((region
             (cond
              ((and (integer-or-marker-p begin) (integer-or-marker-p end))
               (cons begin end))
              ((consp (bound-and-true-p ghostel--repainted-region))
               ghostel--repainted-region))))
        (if (and region
                 (integer-or-marker-p (car region))
                 (integer-or-marker-p (cdr region)))
            (let ((start (min (car region) (cdr region)))
                  (stop (max (car region) (cdr region))))
              (when ai-code-backends-infra-ghostel--native-pty-session
                (let ((pending
                       ai-code-backends-infra-ghostel--native-repainted-region))
                  (setq ai-code-backends-infra-ghostel--native-repainted-region
                        (if pending
                            (cons (min (car pending) start)
                                  (max (cdr pending) stop))
                          (cons start stop)))))
              (when ai-session
                (let ((pending
                       (and (consp
                             ai-code-backends-infra-ghostel--redraw-repainted-region)
                            ai-code-backends-infra-ghostel--redraw-repainted-region)))
                  (setq ai-code-backends-infra-ghostel--redraw-repainted-region
                        (if pending
                            (cons (min (car pending) start)
                                  (max (cdr pending) stop))
                          (cons start stop))))))
          (when (and ai-session
                     (null ai-code-backends-infra-ghostel--redraw-repainted-region))
            (setq ai-code-backends-infra-ghostel--redraw-repainted-region
                  'none)))))))

(defun ai-code-backends-infra-ghostel--native-output-text (region)
  "Return the tail of REGION's text for native output bookkeeping.
The text is bounded by
`ai-code-backends-infra-ghostel--native-output-sample-limit'."
  (let* ((stop (min (point-max) (cdr region)))
         (start (max (point-min)
                     (car region)
                     (- stop
                        ai-code-backends-infra-ghostel--native-output-sample-limit))))
    (if (< start stop)
        (buffer-substring-no-properties start stop)
      "")))

(defun ai-code-backends-infra-ghostel--native-status-row-p (text)
  "Return non-nil when repainted TEXT is a single animated status row."
  (and (not (string-match-p "\n[^\n]*[^ \t\n]" text))
       (ai-code-backends-infra-ghostel--animated-status-key text)))

(defun ai-code-backends-infra-ghostel--note-native-redraw-output
    (buffer &rest _)
  "Run AI Code output bookkeeping after Ghostel redraws native PTY BUFFER.
Native PTY output never reaches an Emacs process filter, so the rows each
redraw repainted stand in for the output chunk."
  (when (and (buffer-live-p buffer)
             (buffer-local-value
              'ai-code-backends-infra-ghostel--native-pty-session buffer))
    (with-current-buffer buffer
      (when-let* ((region
                   ai-code-backends-infra-ghostel--native-repainted-region))
        (setq ai-code-backends-infra-ghostel--native-repainted-region nil)
        (let ((text (ai-code-backends-infra-ghostel--native-output-text
                     region)))
          (when (ai-code-backends-infra--output-meaningful-p text)
            (ai-code-backends-infra--note-meaningful-output))
          (unless (ai-code-backends-infra-ghostel--native-status-row-p text)
            (ai-code-session-link--schedule-linkify-recent-output
             buffer
             text
             ai-code-backends-infra-ghostel--linkify-redraw-delay)))))))

(defun ai-code-backends-infra-ghostel--install-native-output-tracking ()
  "Track native PTY output through Ghostel's redraw path.
Ghostel has no public post-redraw hook, so this advises its private
redraw functions: one records the repainted rows, the other runs output
bookkeeping once the redraw finishes.  Both advices return immediately
outside AI Code native PTY sessions."
  (when (and (fboundp 'ghostel--schedule-link-detection)
             (fboundp 'ghostel--redraw-now))
    (unless (advice-member-p
             #'ai-code-backends-infra-ghostel--capture-native-repainted-region
             'ghostel--schedule-link-detection)
      (advice-add
       'ghostel--schedule-link-detection :before
       #'ai-code-backends-infra-ghostel--capture-native-repainted-region))
    (unless (advice-member-p
             #'ai-code-backends-infra-ghostel--note-native-redraw-output
             'ghostel--redraw-now)
      (advice-add
       'ghostel--redraw-now :after
       #'ai-code-backends-infra-ghostel--note-native-redraw-output))))

(defun ai-code-backends-infra-ghostel--enable-ime-integration ()
  "Enable Ghostel IME integration for the current AI Code session."
  (when (and ai-code-backends-infra-ghostel-enable-ime-integration
             (require 'ghostel-ime nil t)
             (fboundp 'ghostel-ime-mode))
    (ghostel-ime-mode 1)))

(defun ai-code-backends-infra-ghostel-send-string (string &optional paste)
  "Send STRING to the current Ghostel process.
If PASTE is non-nil, send it as a pasted string."
  (ai-code-backends-infra--send-string-with-paste
   string paste #'ghostel-send-string
   (and (fboundp 'ghostel-paste-string) #'ghostel-paste-string)
   (lambda ()
     (and (fboundp 'ghostel--mode-enabled)
          (bound-and-true-p ghostel--term)
          (ghostel--mode-enabled ghostel--term 2004)))
   "Ghostel"))

(defun ai-code-backends-infra-ghostel-send-escape ()
  "Send escape to the current Ghostel process."
  (ghostel-send-key "escape"))

(defun ai-code-backends-infra-ghostel-send-return ()
  "Send return to the current Ghostel process."
  (ghostel-send-key "return"))

(defun ai-code-backends-infra-ghostel-send-backspace ()
  "Send backspace to the current Ghostel process."
  (ghostel-send-key "backspace"))

(defun ai-code-backends-infra-ghostel-resize-handler ()
  "Return the Ghostel resize handler.
Ghostel owns terminal-model resizing through its mode-local window hooks."
  nil)

(defun ai-code-backends-infra--configure-ghostel-buffer ()
  "Configure the current Ghostel buffer for AI Code sessions."
  (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
  (setq-local ai-code-editor-viewport-source-cursor-function
              #'ghostel-cursor-point)
  ;; Ensure Ghostel core is loaded before localizing title variables so
  ;; obsolete aliases like `ghostel-set-title-function' are registered first,
  ;; even when IME integration is disabled.
  (unless (featurep 'ghostel)
    (require 'ghostel nil t))
  (ai-code-backends-infra-ghostel--enable-ime-integration)
  (when (boundp 'ghostel-buffer-name-function)
    (setq-local ghostel-buffer-name-function nil))
  (when (boundp 'ghostel-set-title-function)
    (with-no-warnings
      (setq-local ghostel-set-title-function nil)))
  (setq-local ghostel-kill-buffer-on-exit nil)
  (ai-code-backends-infra-ghostel--configure-readonly-mode)
  (ai-code-backends-infra-ghostel--configure-image-support)
  (ai-code-backends-infra-ghostel--configure-glyph-scale)
  (ai-code-backends-infra-ghostel--configure-point-leave)
  (ai-code-backends-infra-ghostel--configure-display-performance)
  (ai-code-backends-infra-ghostel--install-redraw-inhibition)
  (ai-code-backends-infra-ghostel--install-link-preservation)
  (ai-code-backends-infra-ghostel--install-native-output-tracking)
  (ai-code-backends-infra-ghostel--install-lifecycle-hooks)
  (ai-code-backends-infra-ghostel--install-editor-transport)
  (when (ai-code-session-link--image-preview-enabled-p)
    (ai-code-ghostel-image-preview-enable))
  (ai-code-backends-infra--configure-session-input-shortcuts)
  (ai-code-backends-infra--install-navigation-cursor-sync))

(defun ai-code-backends-infra-ghostel--resolve-program (program)
  "Resolve the active bare AI CLI PROGRAM to an executable path when possible.
Explicit paths and programs outside the current AI CLI launch are preserved.
An unresolved AI CLI name falls back to PROGRAM so Ghostel can report its
normal startup error."
  (let ((launch-program
         (and (boundp 'ai-code-backends-infra--launch-program)
              ai-code-backends-infra--launch-program)))
    (if (and (stringp program)
             (stringp launch-program)
             (string= program launch-program)
             (not (file-name-directory program)))
        (or (executable-find program) program)
      program)))

(defun ai-code-backends-infra--start-ghostel-process (buffer command)
  "Start a Ghostel session in BUFFER for COMMAND."
  (with-current-buffer buffer
    (ai-code-backends-infra--configure-ghostel-buffer)
    (let* ((native-editor-transport-p
            (ai-code-backends-infra-ghostel--native-editor-transport-p))
           (configured-native-pty
            (and (boundp 'ghostel-use-native-pty)
                 (symbol-value 'ghostel-use-native-pty)))
           (effective-native-pty
            (if (and ai-code-editor-viewport-enabled
                     (not native-editor-transport-p))
                nil
              configured-native-pty))
           (argv (if (listp command)
                     command
                   (split-string-shell-command command)))
           (program (car argv))
           (args (cdr argv)))
      (cond
       ((not program) nil)
       ((fboundp 'ghostel-exec)
        (let ((proc
               (let ((ghostel-kitty-graphics-mediums
                      (ai-code-backends-infra-ghostel--effective-kitty-graphics-mediums)))
                 (cl-progv '(ghostel-use-native-pty)
                     (list effective-native-pty)
                   (ghostel-exec
                    buffer
                    (ai-code-backends-infra-ghostel--resolve-program program)
                    args)))))
          ;; `ghostel-exec' enters `ghostel-mode', which resets local state.
          (ai-code-backends-infra--configure-ghostel-buffer)
          proc))
       (t
        (user-error
         "Ghostel backend requires a Ghostel version that provides `ghostel-exec`"))))))

(defun ai-code-backends-infra-ghostel-child-exit-event (process event)
  "Return EVENT for PROCESS with the Ghostel native child exit status applied.
A native PTY event pipe closes with \"finished\" whatever the child returned,
so translate it the same way Ghostel's own pipe sentinel does.  Other
processes have no recorded status and keep EVENT unchanged."
  (pcase (ignore-errors (process-get process 'ghostel--exit-status))
    ('nil event)
    (0 "finished\n")
    (code (format "exited abnormally with code %d\n" code))))

(defun ai-code-backends-infra-ghostel-create-session (buffer-name working-dir command env-vars)
  "Create a Ghostel session named BUFFER-NAME in WORKING-DIR.
COMMAND is an argv list or a legacy shell command string.
ENV-VARS are extra environment variables for the terminal process."
  (let* ((working-dir (file-name-as-directory (expand-file-name working-dir)))
         (buffer (get-buffer-create buffer-name))
         (editor-environment
          (if (and (not (file-remote-p working-dir))
                   ai-code-editor-viewport-enabled
                   (ai-code-backends-infra-ghostel--native-editor-transport-p))
              (ai-code-editor-viewport-environment
               env-vars
               (ai-code-backends-infra-ghostel--editor-frame-prefix))
            env-vars))
         (process-environment
          (append editor-environment process-environment)))
    (ai-code-backends-infra--set-session-directory buffer working-dir)
    (with-current-buffer buffer
      (setq-local default-directory working-dir)
      (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
      (let ((default-directory working-dir)
            (proc (ai-code-backends-infra--start-ghostel-process buffer command)))
        (setq-local default-directory working-dir)
        (ai-code-backends-infra--set-session-directory buffer working-dir)
        (ai-code-backends-infra--configure-ghostel-buffer)
        (setq-local ai-code-backends-infra-ghostel--native-pty-session
                    (ai-code-backends-infra-ghostel--native-event-pipe-p proc))
        (when (processp proc)
          (ignore-errors
            (set-process-query-on-exit-flag proc nil))
          (when-let* ((sentinel (ignore-errors (process-sentinel proc))))
            (ignore-errors
              (process-put proc
                           'ai-code-backends-infra--ghostel-sentinel
                           sentinel)))
          (ai-code-backends-infra-ghostel--wrap-process-filter buffer proc))
        (cons buffer proc)))))

(defun ai-code-backends-infra-ghostel-unload-function ()
  "Remove the global redraw advice installed by this module.
Return nil so `unload-feature' proceeds with normal unloading."
  (when (fboundp 'ghostel--redraw-now)
    (advice-remove 'ghostel--redraw-now
                   #'ai-code-backends-infra-ghostel--restore-links-after-redraw-now)
    (advice-remove 'ghostel--redraw-now
                   #'ai-code-backends-infra-ghostel--note-native-redraw-output))
  (when (fboundp 'ghostel--schedule-link-detection)
    (advice-remove
     'ghostel--schedule-link-detection
     #'ai-code-backends-infra-ghostel--capture-native-repainted-region))
  nil)

(provide 'ai-code-backends-infra-ghostel)
;;; ai-code-backends-infra-ghostel.el ends here
