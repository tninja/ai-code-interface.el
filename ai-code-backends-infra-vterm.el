;;; ai-code-backends-infra-vterm.el --- Vterm support for AI Code terminals  -*- lexical-binding: t; -*-

;; Author: Yoav Orot, Kang Tu, Silex, Steve Molitor, AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Vterm-specific support for `ai-code-backends-infra'.

;;; Code:

(require 'cl-lib)
(require 'ai-code-session-link)

(defcustom ai-code-backends-infra-vterm-anti-flicker t
  "Enable intelligent flicker reduction for vterm display."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defcustom ai-code-backends-infra-vterm-render-delay 0.01
  "Rendering optimization delay for batched terminal updates."
  :type 'number
  :group 'ai-code-backends-infra)

(declare-function ai-code-backends-infra--configure-session-input-shortcuts
                  "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--install-navigation-cursor-sync
                  "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-meaningful-output
                  "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-program-status-output
                  "ai-code-backends-infra" (process output))
(declare-function ai-code-backends-infra--output-meaningful-p
                  "ai-code-backends-infra" (output))
(declare-function ai-code-backends-infra--session-buffer-p
                  "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra--set-session-directory
                  "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--send-string-with-paste
                  "ai-code-backends-infra"
                  (string paste send-function paste-function paste-active-p
                          backend-name))
(declare-function ai-code-backends-infra--strip-alternate-screen-sequences
                  "ai-code-backends-infra" (str))
(declare-function ai-code-backends-infra--sync-terminal-cursor
                  "ai-code-backends-infra" ())
(declare-function ai-code-editor-viewport-filter-output
                  "ai-code-editor-viewport-transport" (process output))
(declare-function ai-code-notifications-response-ready
                  "ai-code-notifications" (&optional backend-name))
(declare-function vterm "vterm" (&optional buffer-name))
(declare-function vterm--update "vterm-module")
(declare-function vterm-send-string "vterm" (&rest args))
(declare-function vterm-send-escape "vterm" ())
(declare-function vterm-send-return "vterm" ())
(declare-function vterm--window-adjust-process-window-size "vterm" (&rest args))
(declare-function vterm--filter "vterm" (&rest args))
(declare-function vterm--delayed-redraw "vterm" (buffer))
(declare-function vterm-send-start "vterm" ())

(defvar ai-code-backends-infra-strip-alternate-screen)
(defvar ai-code-backends-infra-prevent-reflow-glitch)
(defvar ai-code-backends-infra--session-terminal-backend)
(defvar vterm--term)
(defvar vterm-copy-mode)
(defvar vterm-copy-mode-hook)
(defvar vterm-copy-mode-remove-fake-newlines)
(defvar vterm-mode-map)
(defvar vterm-environment)
(defvar vterm-kill-buffer-on-exit)
(defvar vterm-scroll-to-bottom-on-output)
(defvar vterm-shell)
(defvar ai-code-backends-infra--last-meaningful-output-time)
(defvar ai-code-backends-infra--response-seen)
(defvar vterm--redraw-immididately)
(defvar vterm--redraw-timer)

(defconst ai-code-backends-infra--vterm-redraw-regexp
  "\033\\[[0-9;?]*[A-GJKMH]"
  "Regexp to detect ANSI terminal redraw or movement sequences.
Standalone carriage returns are intentionally excluded so simple CR-based
updates are handled separately via carriage return counting.")

(defvar-local ai-code-backends-infra--vterm-render-queue nil)
(defvar-local ai-code-backends-infra--vterm-render-timer nil)
(defconst ai-code-backends-infra--vterm-sync-output-regexp
  "\033\\[\\?2026\\([hl]\\)"
  "Regexp matching DEC 2026 synchronized-output begin and end sequences.")
(defconst ai-code-backends-infra--vterm-sync-frame-timeout 0.1
  "Seconds to hold an unterminated DEC 2026 frame before rendering it.
Guards against a lost end marker keeping output queued forever.")
(defvar-local ai-code-backends-infra--vterm-sync-output-open nil
  "Non-nil while the subprocess holds DEC 2026 synchronized output open.")
(defvar-local ai-code-backends-infra--vterm-applied-window-size nil
  "Window size (WIDTH . HEIGHT) last applied to the vterm terminal.")
(defvar-local ai-code-backends-infra--vterm-applied-tab-line-height nil
  "Tab-line height when the last vterm window size was applied.
The value comes from `ai-code-backends-infra--vterm-tab-line-height'.")
(defvar-local ai-code-backends-infra--vterm-initial-sync-pending nil
  "Non-nil until the session's initial terminal size sync completes.
New vterm sessions are created inside `save-window-excursion' using the
invoking window's height, so the first resize into a shorter side window
must not freeze the viewport as scrolled away.")
(defvar-local ai-code-backends-infra--vterm-dim-foreground-active nil
  "Non-nil when AI Code injected an ANSI gray foreground for SGR dim text.")

(defvar-local ai-code-backends-infra--vterm-foreground-state nil
  "Current foreground state tracked for AI Code vterm SGR normalization.
The value is nil for the default foreground, `explicit' for a foreground
set by the subprocess, and `injected' for AI Code's ANSI gray foreground.")

(defvar ai-code-backends-infra--vterm-advices-installed nil
  "Flag indicating whether vterm filter advices have been installed globally.")

(defun ai-code-backends-infra-vterm-ensure-backend ()
  "Ensure the vterm backend is available."
  (unless (featurep 'vterm) (require 'vterm nil t))
  (unless (featurep 'vterm)
    (user-error "The package vterm is not installed")))

(defun ai-code-backends-infra-vterm-navigation-mode-p ()
  "Return non-nil when the current vterm buffer is in copy mode."
  (bound-and-true-p vterm-copy-mode))

(defun ai-code-backends-infra-vterm-install-navigation-cursor-sync ()
  "Install cursor synchronization for vterm copy mode."
  (add-hook 'vterm-copy-mode-hook
            #'ai-code-backends-infra--sync-terminal-cursor nil t))

(defun ai-code-backends-infra-vterm--bracketed-paste-active-p ()
  "Return non-nil when bracketed paste mode is active in vterm."
  (when (and (bound-and-true-p vterm--term)
             (fboundp 'vterm--update)
             (fboundp 'vterm--flush-output))
    (condition-case nil
        (let (encoded)
          (cl-letf (((symbol-function 'vterm--flush-output)
                     (lambda (output)
                       (setq encoded (concat encoded output)))))
            (vterm--update vterm--term "<start_paste>"))
          (and encoded (string-match-p "\e\\[200~\\'" encoded)))
      (error nil))))

(defun ai-code-backends-infra-vterm-send-string (string &optional paste)
  "Send STRING to the current vterm buffer.
If PASTE is non-nil, send it as a pasted string."
  (ai-code-backends-infra--send-string-with-paste
   string paste #'vterm-send-string
   (lambda (text) (vterm-send-string text t))
   #'ai-code-backends-infra-vterm--bracketed-paste-active-p
   "vterm"))

(defun ai-code-backends-infra-vterm-send-escape ()
  "Send escape to the current vterm buffer."
  (vterm-send-escape))

(defun ai-code-backends-infra-vterm-send-return ()
  "Send return to the current vterm buffer."
  (vterm-send-return))

(defun ai-code-backends-infra-vterm-send-backspace ()
  "Send backspace to the current vterm buffer."
  (vterm-send-string "\177"))

(defun ai-code-backends-infra-vterm-resize-handler ()
  "Return the vterm resize handler."
  #'vterm--window-adjust-process-window-size)

(defun ai-code-backends-infra--vterm-skip-sgr-color-params (codes)
  "Skip extended SGR color parameters from CODES."
  (pcase (car codes)
    ("5" (nthcdr 2 codes))
    ("2" (nthcdr 4 codes))
    (_ (cdr codes))))

(defun ai-code-backends-infra--vterm-sgr-code-number (code)
  "Return the SGR number for CODE, treating an empty parameter as reset."
  (string-to-number (if (string= code "") "0" code)))

(defun ai-code-backends-infra--vterm-sgr-effect (codes)
  "Return the final foreground and intensity effect of SGR CODES."
  (let ((dim nil)
        (normal nil)
        (explicit-foreground nil)
        (foreground-reset nil)
        (foreground-state ai-code-backends-infra--vterm-foreground-state)
        (remaining codes))
    (while remaining
      (let* ((code (pop remaining))
             (number (ai-code-backends-infra--vterm-sgr-code-number code)))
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
                (ai-code-backends-infra--vterm-skip-sgr-color-params
                 remaining)))
         ((= number 48)
          (setq remaining
                (ai-code-backends-infra--vterm-skip-sgr-color-params
                 remaining))))))
    (list dim normal explicit-foreground foreground-reset foreground-state)))

(defun ai-code-backends-infra--vterm-normalize-dim-sgr (input)
  "Render SGR dim text with the standard ANSI gray foreground in INPUT."
  (let ((start 0)
        (parts nil))
    (while (string-match "\e\\[\\([0-9;]*\\)m" input start)
      (let* ((match-beginning (match-beginning 0))
             (match-end (match-end 0))
             (sequence (match-string 0 input))
             (params (match-string 1 input))
             (codes (if (string= params "") '("0") (split-string params ";")))
             (was-injected
              (eq ai-code-backends-infra--vterm-foreground-state 'injected)))
        (cl-destructuring-bind
            (dim normal explicit-foreground foreground-reset foreground-state)
            (ai-code-backends-infra--vterm-sgr-effect codes)
          (push (substring input start match-beginning) parts)
          (push
           (cond
            ((and dim (null foreground-state))
             (setq ai-code-backends-infra--vterm-foreground-state 'injected
                   ai-code-backends-infra--vterm-dim-foreground-active t)
             (format "\e[%sm" (mapconcat #'identity (append codes '("90")) ";")))
            ((and normal
                  was-injected
                  (not foreground-reset)
                  (not explicit-foreground))
             (setq ai-code-backends-infra--vterm-foreground-state nil
                   ai-code-backends-infra--vterm-dim-foreground-active nil)
             (format "\e[%sm" (mapconcat #'identity (append codes '("39")) ";")))
            (t
             (setq ai-code-backends-infra--vterm-foreground-state foreground-state
                   ai-code-backends-infra--vterm-dim-foreground-active
                   (eq foreground-state 'injected))
             sequence))
           parts)
          (setq start match-end))))
    (push (substring input start) parts)
    (apply #'concat (nreverse parts))))

(defun ai-code-backends-infra--vterm-notification-tracker (orig-fun process input)
  "Track vterm activity for notification purposes, then call ORIG-FUN.
When `ai-code-backends-infra-strip-alternate-screen' is non-nil,
strip alternate screen buffer sequences from INPUT for PROCESS so that TUI
applications write to the normal screen buffer (preserving scrollback)."
  (let* ((session-p
          (ai-code-backends-infra--session-buffer-p (process-buffer process)))
         (editor-filtered-input
          (if session-p
              (ai-code-editor-viewport-filter-output process input)
            input))
         (filtered-input
          (if session-p
             (with-current-buffer (process-buffer process)
               (ai-code-backends-infra--vterm-normalize-dim-sgr
                (ai-code-backends-infra--strip-alternate-screen-sequences
                 editor-filtered-input)))
           editor-filtered-input)))
    (when session-p
      (with-current-buffer (process-buffer process)
        (ai-code-backends-infra--note-program-status-output
         process filtered-input)
        (when (ai-code-backends-infra--output-meaningful-p filtered-input)
          (ai-code-backends-infra--note-meaningful-output))))
    (prog1
        (funcall orig-fun process filtered-input)
      (when session-p
        (ai-code-session-link--schedule-linkify-recent-output
         (process-buffer process)
         filtered-input)))))

(defun ai-code-backends-infra--vterm-window-scrolled-away-p (window)
  "Return non-nil when WINDOW no longer shows the end of the current buffer.
Such a window was scrolled away by the user, so its viewport should stay
put instead of following new terminal output.  The buffer end counts as
shown even when its line is only partially visible, otherwise a fractional
last screen line would freeze the viewport permanently.  vterm ends every
row, the last one included, with a newline, so both `point-max' and the
last character before it are checked: the empty trailing line at
`point-max' is off-screen when the terminal fills the window exactly,
while checking `point-max' as well avoids treating a viewport positioned
at `point-max' (where the preceding character is above `window-start') as
scrolled away.  Anything that is not a live window is never reported as
scrolled away."
  (and (windowp window)
       (window-live-p window)
       (not (or (pos-visible-in-window-p (point-max) window t)
                (pos-visible-in-window-p
                 (max (point-min) (1- (point-max))) window t)))))

(defun ai-code-backends-infra--vterm-frozen-windows ()
  "Return windows of the current buffer whose viewport must stay stable.
`vterm-copy-mode' freezes every window showing the buffer.  Otherwise only
windows the user has scrolled away from the buffer end are frozen, so a
window that still shows live output keeps following it."
  (let ((windows (get-buffer-window-list (current-buffer) nil t)))
    (if (bound-and-true-p vterm-copy-mode)
        windows
      (cl-remove-if-not
       #'ai-code-backends-infra--vterm-window-scrolled-away-p windows))))

(defun ai-code-backends-infra--vterm-render-preserving-copy-mode-view (render-fn)
  "Call RENDER-FN while keeping frozen vterm viewports stable.
A viewport is frozen in `vterm-copy-mode' and in any window the user has
scrolled away from the buffer end, so terminal output keeps rendering
without yanking the view back to the terminal cursor.  Windows that still
show live output are left untouched and keep following it.
Frozen windows are detected before RENDER-FN runs, because rendering is
what moves the viewport."
  (let* ((frozen-windows (ai-code-backends-infra--vterm-frozen-windows))
         (preserve-point (or (bound-and-true-p vterm-copy-mode)
                             (and (memq (selected-window) frozen-windows) t))))
    (if (and (null frozen-windows) (not preserve-point))
        (funcall render-fn)
      (let ((point-marker (and preserve-point (copy-marker (point))))
            (window-states
             (mapcar (lambda (window)
                       (list window
                             (copy-marker (window-start window))
                             (copy-marker (window-point window))))
                     frozen-windows)))
        (unwind-protect
            (let ((inhibit-redisplay t))
              (funcall render-fn))
          (dolist (state window-states)
            (pcase-let ((`(,window ,start-marker ,window-point-marker) state))
              (when (window-live-p window)
                (set-window-start window start-marker t)
                (set-window-point window window-point-marker))
              (set-marker start-marker nil)
              (set-marker window-point-marker nil)))
          (when point-marker
            (goto-char point-marker)
            (set-marker point-marker nil)))))))

(defun ai-code-backends-infra--vterm-preserve-viewport-on-redraw (orig-fun buffer)
  "Keep frozen viewports stable while ORIG-FUN redraws BUFFER.
`vterm--delayed-redraw' is where the vterm module recenters windows on the
terminal cursor, so session buffers wrap it to hold scrolled-away windows
in place.  Other buffers redraw untouched."
  (if (not (and (buffer-live-p buffer)
                (ai-code-backends-infra--session-buffer-p buffer)))
      (funcall orig-fun buffer)
    (with-current-buffer buffer
      (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
       (lambda () (funcall orig-fun buffer))))))

(defun ai-code-backends-infra--vterm-tab-line-height (windows)
  "Return the tab-line height of the first live window in WINDOWS.
The height is in `window-tab-line-height' units (pixels; one per line on
a text terminal).  Without a live window, return 1 or 0 from
`tab-line-mode'.  Callers only compare values to detect a change."
  (if-let* ((window (cl-find-if #'window-live-p windows)))
      (window-tab-line-height window)
    (if (bound-and-true-p tab-line-mode) 1 0)))

(defun ai-code-backends-infra--vterm-height-jitter-p (size &optional tab-line-height)
  "Return non-nil when SIZE moves the terminal height by one row only.
SIZE is the (WIDTH . HEIGHT) window size wanted for the terminal.
TAB-LINE-HEIGHT, when non-nil, is the window's current tab-line height
from `ai-code-backends-infra--vterm-tab-line-height'; a change in tab-line
visibility is a permanent height change rather
than transient mode-line or echo-area jitter.  Mode-line or echo-area height
changes make a window gain or lose a single line, and resizing the terminal
for that sends SIGWINCH, which makes the CLI repaint its whole screen."
  (let ((applied ai-code-backends-infra--vterm-applied-window-size)
        (applied-tab-line ai-code-backends-infra--vterm-applied-tab-line-height))
    (and ai-code-backends-infra-prevent-reflow-glitch
         (consp applied)
         (consp size)
         (numberp (cdr size))
         (equal (car size) (car applied))
         (or (null applied-tab-line)
             (null tab-line-height)
             (eql applied-tab-line tab-line-height))
         (= 1 (abs (- (cdr size) (cdr applied)))))))

(defun ai-code-backends-infra--vterm-flush-pending-redraw ()
  "Run any pending `vterm--redraw-timer' immediately in the current buffer.
Flushing before `vterm--set-size' drains pending scrollback rows so
growing the terminal height cannot desynchronize vterm's line count, and
flushing before exiting copy mode ensures `vterm-reset-cursor-point'
sees the latest buffer contents."
  (when-let* ((timer (bound-and-true-p vterm--redraw-timer)))
    (cancel-timer timer)
    (setq vterm--redraw-timer nil)
    (when (fboundp 'vterm--delayed-redraw)
      (condition-case nil
          (vterm--delayed-redraw (current-buffer))
        (error nil)))))

(defun ai-code-backends-infra--vterm-preserve-viewport-on-resize
    (orig-fun process windows)
  "Keep frozen viewports stable while ORIG-FUN resizes PROCESS's terminal.
`vterm--set-size' redraws synchronously and recenters on the terminal
cursor without going through `vterm--delayed-redraw', so session buffers
need the same protection on resize.  Any pending delayed redraw is
flushed first so `vterm--set-size' sees an up-to-date scrollback line
count.  One-row height jitter of WINDOWS is ignored, see
`ai-code-backends-infra--vterm-height-jitter-p'.  Skip viewport freezing
during the initial post-creation dimension sync (outside `vterm-copy-mode')
so shrinking from the invoking window height into a shorter side window
cannot lock `window-start' at `point-max'.  The return value of ORIG-FUN
is kept for `window--adjust-process-windows'."
  (let ((buffer (process-buffer process)))
    (if (not (and (buffer-live-p buffer)
                  (ai-code-backends-infra--session-buffer-p buffer)))
        (funcall orig-fun process windows)
      (with-current-buffer buffer
        (let ((size (funcall window-adjust-process-window-size-function
                             process windows))
              (tab-line-height (ai-code-backends-infra--vterm-tab-line-height
                                windows)))
          (unless (ai-code-backends-infra--vterm-height-jitter-p
                   size tab-line-height)
            (let* ((resize-fn
                    (lambda ()
                      (unless (bound-and-true-p vterm-copy-mode)
                        (ai-code-backends-infra--vterm-flush-pending-redraw))
                      (funcall orig-fun process windows)))
                   (skip-freeze
                    (and ai-code-backends-infra--vterm-initial-sync-pending
                         (not (bound-and-true-p vterm-copy-mode))))
                   (result
                    (if skip-freeze
                        (funcall resize-fn)
                      (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
                       resize-fn))))
              ;; vterm returns nil without resizing in `vterm-copy-mode'.
              (when result
                (setq ai-code-backends-infra--vterm-applied-window-size size
                      ai-code-backends-infra--vterm-applied-tab-line-height
                      tab-line-height
                      ai-code-backends-infra--vterm-initial-sync-pending nil))
              result)))))))

(defun ai-code-backends-infra--vterm-render-queued-output (orig-fun buffer)
  "Render queued vterm output for BUFFER using ORIG-FUN.
A DEC 2026 frame still open when this timer fires has lost its end
marker, so it is rendered and forgotten."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ai-code-backends-infra--vterm-render-timer nil
            ai-code-backends-infra--vterm-sync-output-open nil)
      (when ai-code-backends-infra--vterm-render-queue
        (let ((data ai-code-backends-infra--vterm-render-queue))
          (setq ai-code-backends-infra--vterm-render-queue nil)
          (when-let* ((process (get-buffer-process buffer))
                      ((process-live-p process)))
            (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
             (lambda ()
               (funcall orig-fun process data)))))))))

(defun ai-code-backends-infra-vterm-flush-render-queue (&optional buffer)
  "Immediately render delayed vterm output queued for BUFFER.
When BUFFER is nil, flush the queue for the current buffer."
  (when (or (null buffer) (buffer-live-p buffer))
    (with-current-buffer (or buffer (current-buffer))
      (when ai-code-backends-infra--vterm-render-timer
        (cancel-timer ai-code-backends-infra--vterm-render-timer))
      (setq ai-code-backends-infra--vterm-render-timer nil
            ai-code-backends-infra--vterm-sync-output-open nil)
      (when ai-code-backends-infra--vterm-render-queue
        (let ((data ai-code-backends-infra--vterm-render-queue))
          (setq ai-code-backends-infra--vterm-render-queue nil)
          (when-let* ((process (get-buffer-process (current-buffer)))
                      ((process-live-p process)))
            (let ((ai-code-backends-infra-vterm-anti-flicker nil))
              (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
               (lambda ()
                 (vterm--filter process data))))))))))

(defun ai-code-backends-infra--vterm-track-sync-output (input)
  "Update DEC 2026 synchronized-output state from INPUT.
Return non-nil when INPUT belongs to a synchronized-output frame, that
is, when a frame was already open or INPUT begins or ends one."
  (let ((was-open ai-code-backends-infra--vterm-sync-output-open)
        (start 0)
        (seen nil))
    (while (string-match ai-code-backends-infra--vterm-sync-output-regexp
                         input start)
      (setq seen t
            ai-code-backends-infra--vterm-sync-output-open
            (string= (match-string 1 input) "h")
            start (match-end 0)))
    (or was-open seen)))

(defun ai-code-backends-infra--vterm-redraw-input-p (input)
  "Return non-nil when INPUT looks like a partial TUI redraw worth batching."
  (let* ((clear-count (1- (length (split-string input "\033\\[K"))))
         (cr-count (cl-count ?\15 input))
         (escape-count (cl-count ?\033 input))
         (input-length (length input))
         (escape-density (if (> input-length 0)
                             (/ (float escape-count) input-length)
                           0)))
    (or (string-match-p ai-code-backends-infra--vterm-redraw-regexp input)
        (>= cr-count 2)
        (and (> escape-density 0.3) (>= clear-count 2)))))

(defun ai-code-backends-infra--vterm-queue-input (orig-fun input delay)
  "Queue INPUT and render it through ORIG-FUN after DELAY seconds idle."
  (setq ai-code-backends-infra--vterm-render-queue
        (concat ai-code-backends-infra--vterm-render-queue input))
  (when ai-code-backends-infra--vterm-render-timer
    (cancel-timer ai-code-backends-infra--vterm-render-timer))
  (setq ai-code-backends-infra--vterm-render-timer
        (run-at-time delay nil
                     #'ai-code-backends-infra--vterm-render-queued-output
                     orig-fun
                     (current-buffer))))

(defun ai-code-backends-infra--vterm-render-input-now (orig-fun process input)
  "Render queued output followed by INPUT for PROCESS through ORIG-FUN."
  (when ai-code-backends-infra--vterm-render-timer
    (cancel-timer ai-code-backends-infra--vterm-render-timer)
    (setq ai-code-backends-infra--vterm-render-timer nil))
  (let ((data (concat ai-code-backends-infra--vterm-render-queue input)))
    (setq ai-code-backends-infra--vterm-render-queue nil)
    (ai-code-backends-infra--vterm-render-preserving-copy-mode-view
     (lambda ()
       (funcall orig-fun process data)))))

(defun ai-code-backends-infra--vterm-smart-renderer (orig-fun process input)
  "Update vterm display via smart rendering around ORIG-FUN.
Activity tracking for notifications is handled separately by
`ai-code-backends-infra--vterm-notification-tracker'.
When PROCESS receives INPUT in `vterm-copy-mode', rendering preserves
the current viewport so scrollback continues updating without yanking
navigation.
libvterm does not hold DEC 2026 synchronized-output frames, so an open
frame is queued until its end marker arrives and then rendered in one
piece; rendering it in halves flickers with fullscreen TUIs."
  (if (or (not ai-code-backends-infra-vterm-anti-flicker)
          (not (ai-code-backends-infra--session-buffer-p (process-buffer process))))
      (funcall orig-fun process input)
    (with-current-buffer (process-buffer process)
      (cond
       ((ai-code-backends-infra--vterm-track-sync-output input)
        (if ai-code-backends-infra--vterm-sync-output-open
            (ai-code-backends-infra--vterm-queue-input
             orig-fun input ai-code-backends-infra--vterm-sync-frame-timeout)
          (ai-code-backends-infra--vterm-render-input-now
           orig-fun process input)))
       ((or ai-code-backends-infra--vterm-render-queue
            (ai-code-backends-infra--vterm-redraw-input-p input))
        (ai-code-backends-infra--vterm-queue-input
         orig-fun input ai-code-backends-infra-vterm-render-delay))
       (t
        (ai-code-backends-infra--vterm-render-input-now
         orig-fun process input))))))

(defun ai-code-backends-infra--vterm-flush-on-copy-mode-exit ()
  "Flush any pending render queue when exiting `vterm-copy-mode'.
Added buffer-locally to `vterm-copy-mode-hook' so that terminal output
queued while copy mode was active is rendered immediately when the user
returns to normal terminal interaction."
  (unless (bound-and-true-p vterm-copy-mode)
    (ai-code-backends-infra-vterm-flush-render-queue (current-buffer))))

(defun ai-code-backends-infra--vterm-fallback-cursor-point ()
  "Return a safe fallback point at the end of the last vterm row.
vterm terminates every row, including the last one, with a newline, so
`point-max' sits on an empty trailing line that can push a fullscreen
TUI up by one row in a text terminal frame."
  (if (and (> (point-max) (point-min))
           (eq (char-before (point-max)) ?\n))
      (1- (point-max))
    (point-max)))

;; ponytail: recovery only; root fix belongs in vterm's
;; `vterm--exit-copy-mode' / `vterm--reset-point' upstream.
(defun ai-code-backends-infra--vterm-safe-reset-cursor-point (orig-fun &rest args)
  "Run ORIG-FUN with ARGS, falling back when cursor reset overshoots.
In AI session buffers, `vterm--reset-point' can signal `end-of-buffer'
when libvterm's line count exceeds the Emacs buffer, breaking copy-mode
exit, yanking, terminal paste, and mouse clicks.  Flush any pending
redraw and retry once; if it still fails, move to a safe fallback point
and return it so callers expecting a buffer position keep working."
  (if (not (ai-code-backends-infra--session-buffer-p (current-buffer)))
      (apply orig-fun args)
    (condition-case nil
        (apply orig-fun args)
      (end-of-buffer
       (if (and (bound-and-true-p vterm--redraw-timer)
                (not (and (bound-and-true-p vterm-copy-mode)
                          (bound-and-true-p vterm-copy-mode-remove-fake-newlines))))
           (progn
             (ai-code-backends-infra--vterm-flush-pending-redraw)
             (condition-case nil
                 (apply orig-fun args)
               (end-of-buffer
                (goto-char (ai-code-backends-infra--vterm-fallback-cursor-point))
                (point))))
         (goto-char (ai-code-backends-infra--vterm-fallback-cursor-point))
         (point))))))

;; ponytail: recovery only; root fix belongs in vterm's
;; `vterm--exit-copy-mode' / `vterm--reset-point' upstream.
(defun ai-code-backends-infra--vterm-safe-exit-copy-mode (orig-fun)
  "Run ORIG-FUN so a failed cursor reset cannot strand a session buffer.
`vterm--exit-copy-mode' resets the cursor before restoring
`vterm-mode-map' and resuming terminal output.  When the reset signals,
for example `end-of-buffer' when the buffer has fewer lines than the
terminal expects, the buffer is left with no keymap and output stays
suspended.  Session buffers flush pending redraws first and recover by
finishing both steps."
  (if (not (ai-code-backends-infra--session-buffer-p (current-buffer)))
      (funcall orig-fun)
    (unless (bound-and-true-p vterm-copy-mode-remove-fake-newlines)
      (ai-code-backends-infra--vterm-flush-pending-redraw))
    (condition-case err
        (funcall orig-fun)
      (error
       (use-local-map vterm-mode-map)
       (goto-char (ai-code-backends-infra--vterm-fallback-cursor-point))
       (let ((start-err nil))
         (condition-case inner-err
             (vterm-send-start)
           (error (setq start-err inner-err)))
         (if start-err
             (message
              "ai-code: recovered from vterm copy-mode exit error: %s (vterm-send-start: %s)"
              (error-message-string err)
              (error-message-string start-err))
           (message "ai-code: recovered from vterm copy-mode exit error: %s"
                    (error-message-string err))))))))

(defun ai-code-backends-infra--configure-vterm-buffer ()
  "Configure vterm for enhanced performance."
  (setq-local vterm-scroll-to-bottom-on-output nil)
  (when (boundp 'vterm--redraw-immididately)
    (setq-local vterm--redraw-immididately nil))
  (ai-code-backends-infra--configure-session-input-shortcuts)
  (setq-local cursor-in-non-selected-windows nil)
  (setq-local blink-cursor-mode nil)
  (setq-local cursor-type nil)
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (set-process-query-on-exit-flag proc nil)
    (when (fboundp 'process-put)
      (process-put proc 'read-output-max 4096)))
  (add-hook 'vterm-copy-mode-hook
            #'ai-code-backends-infra--vterm-flush-on-copy-mode-exit nil t)
  (ai-code-backends-infra--install-navigation-cursor-sync)
  (unless ai-code-backends-infra--vterm-advices-installed
    (advice-add 'vterm--filter :around #'ai-code-backends-infra--vterm-notification-tracker)
    (when ai-code-backends-infra-vterm-anti-flicker
      (advice-add 'vterm--filter :around #'ai-code-backends-infra--vterm-smart-renderer))
    (advice-add 'vterm--exit-copy-mode :around
                #'ai-code-backends-infra--vterm-safe-exit-copy-mode)
    (advice-add 'vterm-reset-cursor-point :around
                #'ai-code-backends-infra--vterm-safe-reset-cursor-point)
    (advice-add 'vterm--delayed-redraw :around
                #'ai-code-backends-infra--vterm-preserve-viewport-on-redraw)
    (advice-add 'vterm--window-adjust-process-window-size :around
                #'ai-code-backends-infra--vterm-preserve-viewport-on-resize)
    (setq ai-code-backends-infra--vterm-advices-installed t)))

(defun ai-code-backends-infra-vterm-create-session (buffer-name working-dir command env-vars)
  "Create a vterm session named BUFFER-NAME in WORKING-DIR.
COMMAND is an argv list or a legacy shell command string.
ENV-VARS are extra environment variables for the terminal process."
  (let ((default-directory working-dir)
        (vterm-shell
         (if (listp command)
             (mapconcat
              (lambda (argument)
                (shell-quote-argument argument t))
              command
              " ")
           command))
        (vterm-kill-buffer-on-exit nil)
        (vterm-environment (append env-vars (bound-and-true-p vterm-environment))))
    (let ((buffer (save-window-excursion (vterm buffer-name))))
      (ai-code-backends-infra--set-session-directory buffer working-dir)
      (with-current-buffer buffer
        (setq-local ai-code-backends-infra--session-terminal-backend 'vterm)
        (setq-local ai-code-backends-infra--vterm-initial-sync-pending t)
        (ai-code-backends-infra--configure-vterm-buffer))
      (cons buffer (get-buffer-process buffer)))))

(provide 'ai-code-backends-infra-vterm)
;;; ai-code-backends-infra-vterm.el ends here
