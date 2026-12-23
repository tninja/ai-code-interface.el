;;; ai-code-ghostel-image-preview.el --- Stable Ghostel image previews -*- lexical-binding: t; -*-

;; Author: realazy (cxa)
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Own the complete lifecycle of local image previews in AI Code Ghostel
;; sessions.  Callers enable or disable the module for a buffer; preview row
;; ownership, scrolling, redraw reconciliation, and follow state remain inside
;; this module.

;;; Code:

(require 'cl-lib)
(require 'mwheel)
(require 'pixel-scroll)
(require 'subr-x)
(require 'ai-code-session-link)

(declare-function ai-code-session-link--linkify-inhibited-p
                  "ai-code-session-link" (&optional buffer))
(declare-function ai-code-session-link--recent-output-tail-width
                  "ai-code-session-link" (output))
(declare-function ai-code-session-link--text-may-contain-image-reference-p
                  "ai-code-session-link" (text))
(declare-function ai-code-session-link--strict-image-candidate-bounds
                  "ai-code-session-link" (match-start match-end))
(declare-function ai-code-session-link--strict-image-candidates
                  "ai-code-session-link" (start end link-text))
(declare-function ai-code-session-link--image-preview-existing-local-file
                  "ai-code-session-link" (link-text))
(declare-function ai-code-session-link--image-preview-data
                  "ai-code-session-link" (file))
(declare-function ai-code-session-link--image-preview-file-signature
                  "ai-code-session-link" (file))
(declare-function ai-code-session-link--normalize-file
                  "ai-code-session-link" (filename))
(declare-function ai-code-session-link--linkify-strict-image-preview-region
                  "ai-code-session-link" (start end))
(declare-function ai-code-session-link--apply-image-preview
                  "ai-code-session-link" (match-start match-end link-text))
(declare-function ai-code-session-link--apply-properties
                  "ai-code-session-link" (start end &optional text help-echo))
(declare-function ai-code-session-link--buffer-project-files-cache
                  "ai-code-session-link" ())
(declare-function ai-code-session-link--image-preview-link-file
                  "ai-code-session-link" (link-text))
(declare-function ai-code-session-link--delete-image-preview-overlay
                  "ai-code-session-link" (overlay))
(declare-function ghostel--redraw-now "ghostel" (buffer &optional force))
(declare-function ghostel--viewport-start "ghostel" ())
(declare-function ultra-scroll "ultra-scroll" (event &optional arg))
(declare-function ultra-scroll-mac "ultra-scroll" (event &optional arg))
(declare-function evil-add-command-properties "evil-common"
                  (command &rest properties))

(defvar ai-code-session-link-image-preview-position-function)
(defvar ai-code-session-link-image-preview-source-function)
(defvar ai-code-session-link-image-preview-transaction-function)
(defvar ai-code-session-link--image-extension-regexp)
(defvar ai-code-backends-infra--session-directory)
(defvar ai-code-backends-infra--session-terminal-backend)
(defvar ghostel-inhibit-anchor-functions)
(defvar ghostel--cursor-char-pos)
(defvar ghostel--term-cols)
(defvar ultra-scroll-preserve-column)

(defconst ai-code-ghostel-image-preview--captured-source-limit 8
  "Maximum number of temporary image sources retained per session.")

(defconst ai-code-ghostel-image-preview--output-tail-limit 8192
  "Maximum raw process-output characters retained for split image paths.")

(defconst ai-code-ghostel-image-preview--output-probe-limit 4096
  "Maximum recent output characters checked for a new image clue.")

(define-obsolete-variable-alias
  'ai-code-backends-infra-ghostel-visible-image-linkify-delays
  'ai-code-ghostel-image-preview-linkify-delays
  "1.90")

(defcustom ai-code-ghostel-image-preview-linkify-delays '(0.15 0.5)
  "Delays used to scan a newly displayed Ghostel viewport for previews."
  :type '(repeat number)
  :group 'ai-code-backends-infra)

(define-obsolete-variable-alias
  'ai-code-backends-infra-ghostel-visible-image-linkify-max-chars
  'ai-code-ghostel-image-preview-linkify-max-chars
  "1.90")

(defcustom ai-code-ghostel-image-preview-linkify-max-chars 20000
  "Fallback scan size when Ghostel or Emacs cannot report a viewport."
  :type 'integer
  :group 'ai-code-backends-infra)

(define-obsolete-variable-alias
  'ai-code-backends-infra-ghostel-scroll-image-linkify-delay
  'ai-code-ghostel-image-preview-scroll-linkify-delay
  "1.90")

(defcustom ai-code-ghostel-image-preview-scroll-linkify-delay 0.08
  "Debounce delay before scanning a Ghostel viewport after scrolling."
  :type 'number
  :group 'ai-code-backends-infra)

(defcustom ai-code-ghostel-image-preview-settle-delay 1.5
  "Seconds an image path on the live terminal screen waits before its preview.

An AI CLI keeps redrawing the rows of its live screen: it streams a
command's output in a short tail, then collapses it.  A preview shown
for such a row would appear and vanish again, and each time the window
scrolls to keep the cursor visible.  A path row there is previewed only
once it has stayed unchanged for this many seconds.  Rows in the
scrollback are final and are previewed at once.  Zero previews every
row at once."
  :type 'number
  :group 'ai-code-backends-infra)

(defcustom ai-code-ghostel-image-preview-prefer-ultra-scroll t
  "Use `ultra-scroll' for wheel events over local image previews.

This is buffer-local in effect: AI Code does not enable
`ultra-scroll-mode' globally.  Native Kitty graphics retain the user's
ordinary pixel-scroll command."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defvar-local ai-code-ghostel-image-preview--user-scrolled-windows nil
  "Windows whose user explicitly entered terminal scrollback.")

(defvar-local ai-code-ghostel-image-preview--linkify-timers nil
  "Alist of windows and their pending visible-preview scan timers.")

(defvar-local ai-code-ghostel-image-preview--transaction-active nil
  "Non-nil while this buffer is reconciling an image-preview transaction.")

(defconst ai-code-ghostel-image-preview--settle-row-limit 64
  "Maximum number of image path rows remembered while they settle.")

(defvar-local ai-code-ghostel-image-preview--settle-rows nil
  "Image path rows seen on the live screen, newest first.
Each entry is ((START . END) ROW-TEXT . FIRST-SEEN): the link text runs
from START to END, ROW-TEXT runs from START to the end of END's line,
and FIRST-SEEN is the `float-time' at which ROW-TEXT was first seen.")

(defvar-local ai-code-ghostel-image-preview--settle-timer nil
  "Timer that rescans the live screen once waiting rows have settled.")

(defvar ai-code-ghostel-image-preview--reconciling-row-texts nil
  "Normalized row texts of previews live at the start of an atomic redraw.")

(defconst ai-code-ghostel-image-preview--start-row-text-limit 200
  "Maximum characters compared to recognize a window's first row.")

(defconst ai-code-ghostel-image-preview--start-row-search-radius 4096
  "Maximum character distance searched around a saved start after a rebuild.")

(defvar-local ai-code-ghostel-image-preview--captured-sources nil
  "Recent temporary image source plists captured from process output.")

(defvar-local ai-code-ghostel-image-preview--output-tail ""
  "Bounded process-output tail used to reconstruct split image references.")

(defvar ai-code-ghostel-image-preview-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap pixel-scroll-precision]
                #'ai-code-ghostel-image-preview-scroll)
    (define-key map [remap scroll-up-line]
                #'ai-code-ghostel-image-preview-scroll-line-down)
    (define-key map [remap scroll-down-line]
                #'ai-code-ghostel-image-preview-scroll-line-up)
    (define-key map [remap evil-scroll-line-down]
                #'ai-code-ghostel-image-preview-scroll-line-down)
    (define-key map [remap evil-scroll-line-up]
                #'ai-code-ghostel-image-preview-scroll-line-up)
    map)
  "Keymap used while Ghostel image-preview lifecycle management is active.")

(define-minor-mode ai-code-ghostel-image-preview-mode
  "Manage local image previews as one Ghostel render lifecycle."
  :init-value nil
  :lighter nil
  :keymap ai-code-ghostel-image-preview-mode-map)

(defun ai-code-ghostel-image-preview--visible-region (window)
  "Return the bounded visible buffer region for WINDOW."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (when ai-code-ghostel-image-preview-mode
        (save-excursion
          (save-restriction
            (widen)
            (let* ((start
                    (save-excursion
                      (goto-char (max (point-min) (window-start window)))
                      (forward-line -1)
                      (line-beginning-position)))
                   (window-end-position
                    (ignore-errors (window-end window t)))
                   (end
                    (min (point-max)
                         (or window-end-position
                             (+ start
                                ai-code-ghostel-image-preview-linkify-max-chars)))))
              (goto-char start)
              (setq start (line-beginning-position))
              (goto-char end)
              (setq end (min (point-max) (line-end-position)))
              (when (and (not window-end-position)
                         (> (- end start)
                            ai-code-ghostel-image-preview-linkify-max-chars))
                (setq end
                      (min (point-max)
                           (+ start
                              ai-code-ghostel-image-preview-linkify-max-chars))))
              (and (< start end) (cons start end)))))))))

(defun ai-code-ghostel-image-preview--window-has-preview-p (window)
  "Return non-nil when WINDOW intersects a local image preview."
  (when-let* ((region
               (ai-code-ghostel-image-preview--visible-region window)))
    (with-current-buffer (window-buffer window)
      (cl-some
       (lambda (overlay)
         (overlay-get overlay 'ai-code-session-image-preview))
       (ai-code-ghostel-image-preview--overlays-in-region
        (car region) (cdr region))))))

(defun ai-code-ghostel-image-preview--window-has-kitty-image-p (window)
  "Return non-nil when WINDOW intersects a native Ghostel Kitty image."
  (when-let* ((region
               (ai-code-ghostel-image-preview--visible-region window)))
    (with-current-buffer (window-buffer window)
      (let ((start (car region))
            (end (cdr region)))
        (or (text-property-not-all start end 'ghostel-kitty nil)
            (cl-some
             (lambda (overlay)
               (overlay-get overlay 'ghostel-kitty))
             (delete-dups
              (append (overlays-in start end)
                      (overlays-at start)
                      (overlays-at end)))))))))

(defun ai-code-ghostel-image-preview--window-has-image-p (window)
  "Return non-nil when WINDOW intersects a local or Kitty image."
  (or (ai-code-ghostel-image-preview--window-has-preview-p window)
      (ai-code-ghostel-image-preview--window-has-kitty-image-p window)))

(defun ai-code-ghostel-image-preview--event-window (event)
  "Return the target window of mouse EVENT, or nil."
  (let ((target (ignore-errors (posn-window (event-start event)))))
    (cond
     ((windowp target) target)
     ((framep target) (frame-selected-window target)))))

(defun ai-code-ghostel-image-preview--wheel-event-p (event)
  "Return non-nil when EVENT represents mouse-wheel scrolling."
  (memq (ignore-errors (event-basic-type event))
        '(wheel-up wheel-down mouse-4 mouse-5)))

(defun ai-code-ghostel-image-preview--wheel-down-event-p (event)
  "Return non-nil when wheel EVENT scrolls toward later text."
  (let* ((delta-pair (and (consp event) (nth 4 event)))
         (plist (and (consp event) (nth 3 event)))
         (delta (cond ((consp delta-pair) (cdr delta-pair))
                      ((consp plist)
                       (or (plist-get plist :scrolling-delta-y)
                           (plist-get plist :delta-y))))))
    (if (numberp delta)
        (< delta 0)
      (memq (ignore-errors (event-basic-type event))
            '(wheel-down mouse-5)))))

(defun ai-code-ghostel-image-preview--preview-at-window-start-p (window)
  "Return non-nil when WINDOW starts inside a local preview overlay."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (cl-some
       (lambda (overlay)
         (overlay-get overlay 'ai-code-session-image-preview))
       (overlays-at (window-start window))))))

(defun ai-code-ghostel-image-preview--preview-above (window pixels)
  "Return the preview an upward scroll of PIXELS in WINDOW would enter.
The value is (OVERLAY . ROWS): OVERLAY is the nearest local preview
ending at or above WINDOW's start, and ROWS counts the rows between its
lower edge and that start.  Return nil when WINDOW already starts at a
preview, and when the scroll stops at or below the preview's lower edge."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window))
             (not (ai-code-ghostel-image-preview--preview-at-window-start-p
                   window)))
    (with-current-buffer (window-buffer window)
      (let* ((start (window-start window))
             (line-height (with-selected-window window
                            (default-line-height)))
             (reach (- pixels (window-vscroll window t)))
             nearest)
        (when (> reach 0)
          ;; A preview ROWS rows above is entered once the scroll exceeds
          ;; the height of those rows.
          (let ((limit (save-excursion
                         (goto-char start)
                         (forward-line (- (/ (1- reach) line-height)))
                         (point))))
            (dolist (overlay (overlays-in (max (point-min) (1- limit)) start))
              (let ((end (overlay-end overlay)))
                (when (and (overlay-get overlay
                                        'ai-code-session-image-preview)
                           (<= limit end start)
                           (or (null nearest)
                               (> end (overlay-end nearest))))
                  (setq nearest overlay))))))
        (when nearest
          (cons nearest (count-lines (overlay-end nearest) start)))))))

(defun ai-code-ghostel-image-preview--preview-on-window-start-row-p (window)
  "Return non-nil when WINDOW starts on the link row of a local preview."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (save-excursion
        (goto-char (window-start window))
        (cl-some
         (lambda (overlay)
           (overlay-get overlay 'ai-code-session-image-preview))
         (overlays-at (line-end-position)))))))

(defun ai-code-ghostel-image-preview--preview-pixel-height (overlay window)
  "Return the pixel height in WINDOW of OVERLAY's preview and its link row.
The link row and the row holding the image make one display line as far
as scrolling is concerned."
  (let ((line-height (with-selected-window window (default-line-height)))
        (image-height
         (or (ignore-errors
               (cdr (image-size (overlay-get overlay 'display) t
                                (window-frame window))))
             0)))
    (+ line-height (max line-height (ceiling image-height)))))

(defun ai-code-ghostel-image-preview--enter-preview-from-below
    (window overlay pixels)
  "Start WINDOW on OVERLAY's link row with the preview's last PIXELS in view.
Return the pixels left to scroll once the whole preview is in view.

The window starts at the beginning of the link row and hides the rest
with its vscroll, which is how `pixel-scroll-precision' and
`ultra-scroll' themselves leave a window inside a tall line.  Starting
at OVERLAY itself would start it in the middle of that line, and
`ultra-scroll' then takes the line for one it has not shown yet."
  (let* ((height (ai-code-ghostel-image-preview--preview-pixel-height
                  overlay window))
         (shown (min pixels height)))
    (set-window-start window
                      (with-current-buffer (window-buffer window)
                        (save-excursion
                          (goto-char (overlay-start overlay))
                          (line-beginning-position))))
    (ai-code-ghostel-image-preview--set-window-vscroll window (- height shown))
    (- pixels shown)))

(defun ai-code-ghostel-image-preview--clamp-up-event (event window)
  "Clamp upward EVENT to WINDOW's partially hidden preview top."
  (let* ((delta-pair (nth 4 event))
         (delta (and (consp delta-pair) (cdr delta-pair)))
         (vscroll (and (window-live-p window)
                       (window-vscroll window t))))
    (if (and (numberp delta)
             (> delta 0)
             (numberp vscroll)
             (> vscroll 0)
             (> delta vscroll)
             (ai-code-ghostel-image-preview--preview-at-window-start-p
              window))
        (let ((clamped (copy-tree event)))
          (setcdr (nth 4 clamped) vscroll)
          clamped)
      event)))

(defun ai-code-ghostel-image-preview--note-user-scroll (window)
  "Record that WINDOW is scrolling through image content."
  (when (and (window-live-p window)
             (ai-code-ghostel-image-preview--window-has-image-p window))
    (with-current-buffer (window-buffer window)
      (cl-pushnew window ai-code-ghostel-image-preview--user-scrolled-windows
                  :test #'eq))))

(defun ai-code-ghostel-image-preview--clear-user-scroll-at-live-end (window)
  "Clear WINDOW's scrollback record after it visibly reaches live output."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (when (and (memq window
                       ai-code-ghostel-image-preview--user-scrolled-windows)
                 (or (ai-code-ghostel-image-preview--at-live-end-p window)
                     (when-let* ((end (ignore-errors (window-end window t)))
                                 ((>= end (point-max))))
                       (not (ai-code-ghostel-image-preview--window-has-image-p
                             window)))))
        (setq ai-code-ghostel-image-preview--user-scrolled-windows
              (delq window
                    ai-code-ghostel-image-preview--user-scrolled-windows))))))

(defun ai-code-ghostel-image-preview--user-scrolled-window-p (window)
  "Return non-nil when WINDOW entered image scrollback by mouse wheel."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (setq ai-code-ghostel-image-preview--user-scrolled-windows
            (cl-remove-if-not
             (lambda (candidate)
               (and (window-live-p candidate)
                    (eq (window-buffer candidate) (current-buffer))))
             ai-code-ghostel-image-preview--user-scrolled-windows))
      (memq window ai-code-ghostel-image-preview--user-scrolled-windows))))

(defun ai-code-ghostel-image-preview--input-row-start ()
  "Return the start of Ghostel's live cursor row, or nil."
  (when (and (boundp 'ghostel--cursor-char-pos)
             (integer-or-marker-p ghostel--cursor-char-pos))
    (save-excursion
      (goto-char (max (point-min)
                      (min (point-max) ghostel--cursor-char-pos)))
      (line-beginning-position))))

(defun ai-code-ghostel-image-preview--live-screen-start ()
  "Return the start of Ghostel's live terminal screen, or nil."
  (when (fboundp 'ghostel--viewport-start)
    (let ((start (ignore-errors (ghostel--viewport-start))))
      (and (integer-or-marker-p start) start))))

(defun ai-code-ghostel-image-preview--row-text (start end)
  "Return row text from START to the end of END's line, minus trailing blanks."
  (string-trim-right
   (buffer-substring-no-properties
    start
    (save-excursion
      (goto-char end)
      (line-end-position)))
   "[ \t]+"))

(defun ai-code-ghostel-image-preview--normalized-row-text (text)
  "Return row TEXT normalized across terminal padding and line wraps."
  (replace-regexp-in-string
   "[\n\r][ \t]*" ""
   (string-trim-right (or text "") "[ \t]+")))

(defun ai-code-ghostel-image-preview--row-owned-by-preview-p (start end)
  "Return non-nil when a live preview already belongs to the link at START.
END is the end of the link text."
  (or (let ((row-end (save-excursion
                       (goto-char end)
                       (min (point-max) (1+ (line-end-position))))))
        (cl-some
         (lambda (overlay)
           (and (eql (overlay-get overlay 'ai-code-session-image-link-start)
                     start)
                (ai-code-session-link--live-image-preview-overlay-p overlay)))
         (ai-code-ghostel-image-preview--overlays-in-region start row-end)))
      (and ai-code-ghostel-image-preview--reconciling-row-texts
           (member (ai-code-ghostel-image-preview--normalized-row-text
                    (ai-code-ghostel-image-preview--row-text start end))
                   ai-code-ghostel-image-preview--reconciling-row-texts))))

(defun ai-code-ghostel-image-preview--forget-changed-rows ()
  "Forget waiting rows whose text is no longer in the buffer at their start."
  (setq ai-code-ghostel-image-preview--settle-rows
        (cl-remove-if-not
         (lambda (entry)
           (let* ((start (caar entry))
                  (end (cdar entry))
                  (text (cadr entry)))
             (and (<= (point-min) start)
                  (<= end (point-max))
                  (<= (+ start (length text)) (point-max))
                  (string= text
                           (ai-code-ghostel-image-preview--row-text
                            start end)))))
         ai-code-ghostel-image-preview--settle-rows)))

(defun ai-code-ghostel-image-preview--settled-p (start end)
  "Return non-nil when the image path row at START has stayed unchanged.
END is the end of the link text.  A row seen for the first time, or
whose text changed since, is remembered and waits
`ai-code-ghostel-image-preview-settle-delay' seconds."
  (ai-code-ghostel-image-preview--forget-changed-rows)
  (let* ((key (cons start end))
         (text (ai-code-ghostel-image-preview--row-text start end))
         (entry (assoc key ai-code-ghostel-image-preview--settle-rows)))
    (if (and entry (string= (cadr entry) text))
        (>= (- (float-time) (cddr entry))
            ai-code-ghostel-image-preview-settle-delay)
      (setq ai-code-ghostel-image-preview--settle-rows
            (cons (cons key (cons text (float-time)))
                  (cl-remove key ai-code-ghostel-image-preview--settle-rows
                             :key #'car :test #'equal)))
      (when (> (length ai-code-ghostel-image-preview--settle-rows)
               ai-code-ghostel-image-preview--settle-row-limit)
        (setcdr (nthcdr (1- ai-code-ghostel-image-preview--settle-row-limit)
                        ai-code-ghostel-image-preview--settle-rows)
                nil))
      (ai-code-ghostel-image-preview--arm-settle-timer)
      nil)))

(defun ai-code-ghostel-image-preview--arm-settle-timer ()
  "Arm the settle timer for the earliest row still waiting, if any."
  (unless (timerp ai-code-ghostel-image-preview--settle-timer)
    (let ((now (float-time))
          wait)
      (dolist (entry ai-code-ghostel-image-preview--settle-rows)
        (let ((remaining (- (+ (cddr entry)
                               ai-code-ghostel-image-preview-settle-delay)
                            now)))
          (when (> remaining 0)
            (setq wait (if wait (min wait remaining) remaining)))))
      (when wait
        (setq ai-code-ghostel-image-preview--settle-timer
              (run-at-time (+ wait 0.05) nil
                           #'ai-code-ghostel-image-preview--settle-timer-fire
                           (current-buffer)))))))

(defun ai-code-ghostel-image-preview--preview-settled-rows ()
  "Apply image previews for settled live-screen links missed by strict scan."
  (unless (ai-code-session-link--linkify-inhibited-p)
    (ai-code-ghostel-image-preview--forget-changed-rows)
    (when ai-code-ghostel-image-preview--settle-rows
      (let ((ai-code-session-link--project-files-cache
             (ai-code-session-link--buffer-project-files-cache))
            (ai-code-session-link--resolved-path-cache
             (make-hash-table :test 'equal)))
        (dolist (entry (reverse ai-code-ghostel-image-preview--settle-rows))
          (let ((start (caar entry))
                (end (cdar entry)))
            (when (and (<= (point-min) start)
                       (<= end (point-max))
                       (< start end)
                       (not (ai-code-ghostel-image-preview--row-owned-by-preview-p
                             start end))
                       (ai-code-ghostel-image-preview--position-allowed-p
                        start end))
              (let ((link-text (buffer-substring-no-properties start end)))
                (when (ai-code-session-link--image-preview-link-file link-text)
                  (ai-code-session-link--apply-properties
                   start end link-text "mouse-1: Visit image file")
                  (ai-code-session-link--apply-image-preview
                   start end link-text))))))))))

(defun ai-code-ghostel-image-preview--settle-timer-fire (buffer)
  "Rescan BUFFER's live screen and visible rows for rows that have settled.
The whole live screen is scanned, not only the visible rows: the first
settled preview can push the other settled rows out of view."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ai-code-ghostel-image-preview--settle-timer nil)
      (when ai-code-ghostel-image-preview-mode
        (if (ai-code-session-link--linkify-inhibited-p buffer)
            (setq ai-code-ghostel-image-preview--settle-timer
                  (run-at-time
                   ai-code-session-link--linkify-inhibited-retry-delay nil
                   #'ai-code-ghostel-image-preview--settle-timer-fire
                   buffer))
          (ai-code-ghostel-image-preview--call-atomic
           buffer
           (lambda ()
             (ai-code-ghostel-image-preview--refresh-render-region)
             (ai-code-ghostel-image-preview--preview-settled-rows)))
          (ai-code-ghostel-image-preview--arm-settle-timer))))))

(defun ai-code-ghostel-image-preview--reset-settle-state ()
  "Cancel the settle timer and forget every waiting row."
  (when (timerp ai-code-ghostel-image-preview--settle-timer)
    (cancel-timer ai-code-ghostel-image-preview--settle-timer))
  (setq ai-code-ghostel-image-preview--settle-timer nil
        ai-code-ghostel-image-preview--settle-rows nil))

(defun ai-code-ghostel-image-preview--position-allowed-p (start end)
  "Return non-nil when an image preview may begin at START.
END is the end of the link text.

Rows from the live cursor row down hold the TUI's input box, its file
completion menu, and its status lines, so file names there are not
previewed.  Above it, a row on the live terminal screen is previewed
once it has settled, see `ai-code-ghostel-image-preview-settle-delay'.
A row that already has its preview keeps it."
  (and (if-let* ((input-start
                  (ai-code-ghostel-image-preview--input-row-start)))
           (< start input-start)
         t)
       (or (<= ai-code-ghostel-image-preview-settle-delay 0)
           (when-let* ((live-start
                        (ai-code-ghostel-image-preview--live-screen-start)))
             (< start live-start))
           (ai-code-ghostel-image-preview--row-owned-by-preview-p start end)
           (ai-code-ghostel-image-preview--settled-p start end))))

(defun ai-code-ghostel-image-preview--overlays-in-region (start end)
  "Return image preview overlays touching START through END."
  (cl-remove-if-not
   (lambda (overlay)
     (overlay-get overlay 'ai-code-session-image-preview))
   (delete-dups
    (append (overlays-in start end)
            (overlays-at start)
            (overlays-at end)))))

(defun ai-code-ghostel-image-preview--render-region ()
  "Return the terminal render region affected by a Ghostel redraw."
  (let* ((end (point-max))
         (viewport-start
          (and (fboundp 'ghostel--viewport-start)
               (ignore-errors (ghostel--viewport-start))))
         (start
          (if (integer-or-marker-p viewport-start)
              (max (point-min) (min end viewport-start))
            (max (point-min)
                 (- end ai-code-ghostel-image-preview-linkify-max-chars)))))
    (save-excursion
      (goto-char start)
      (setq start (line-beginning-position))
      (cons start end))))

(defun ai-code-ghostel-image-preview--buffer-has-preview-p ()
  "Return non-nil when the current buffer has any local preview overlay."
  (cl-some
   (lambda (overlay)
     (overlay-get overlay 'ai-code-session-image-preview))
   (overlays-in (point-min) (point-max))))

(defun ai-code-ghostel-image-preview--layout-regions ()
  "Return merged terminal and Emacs-visible image-layout regions."
  (let* ((render-region (ai-code-ghostel-image-preview--render-region))
         (render-start (car render-region))
         (regions
          (cons
           render-region
           (delq nil
                 (mapcar
                  (lambda (window)
                    ;; `render-region' already spans from `render-start' to
                    ;; `point-max'.  Skip `visible-region' and its `window-end'
                    ;; layout walk when WINDOW starts inside that range.
                    (when (< (save-excursion
                               (goto-char (max (point-min)
                                               (window-start window)))
                               (forward-line -1)
                               (line-beginning-position))
                             render-start)
                      (ai-code-ghostel-image-preview--visible-region window)))
                  (get-buffer-window-list (current-buffer) nil t)))))
         merged)
    (dolist (region (sort regions (lambda (left right)
                                    (< (car left) (car right)))))
      (if (and merged (<= (car region) (cdr (car merged))))
          (setcdr (car merged) (max (cdr (car merged)) (cdr region)))
        (push (cons (car region) (cdr region)) merged)))
    (nreverse merged)))

(defun ai-code-ghostel-image-preview--capture-preview-state ()
  "Capture semantic preview anchors before Ghostel rewrites terminal rows."
  (if (not (ai-code-ghostel-image-preview--buffer-has-preview-p))
      '(:signatures nil :snapshots nil)
    (let ((previews
           (delete-dups
            (apply
             #'append
             (mapcar
              (lambda (region)
                (ai-code-ghostel-image-preview--overlays-in-region
                 (car region) (cdr region)))
              (ai-code-ghostel-image-preview--layout-regions))))))
      (list
       :signatures
       (sort
        (mapcar
         (lambda (overlay)
           (list (overlay-start overlay)
                 (overlay-end overlay)
                 (overlay-get overlay 'ai-code-session-image-display-end)
                 (overlay-get overlay 'ai-code-session-image-file)
                 (overlay-get overlay 'ai-code-session-image-file-signature)
                 (overlay-get overlay 'ai-code-session-image-display-text)
                 (overlay-get overlay 'before-string)
                 (overlay-get overlay 'ai-code-session-image-vertical-margin)
                 (overlay-get overlay 'ai-code-session-image-render-context)))
         previews)
        (lambda (left right)
          (< (car left) (car right))))
       :snapshots
       (mapcar
        (lambda (overlay)
          (list :overlay overlay
                :start (overlay-start overlay)
                :end (overlay-end overlay)))
        previews)))))

(defun ai-code-ghostel-image-preview--preview-layout-changed-p (state)
  "Return non-nil when final preview layout differs from captured STATE."
  (not
   (equal
    (plist-get state :signatures)
    (plist-get
     (ai-code-ghostel-image-preview--capture-preview-state)
     :signatures))))

(defun ai-code-ghostel-image-preview--preview-changed-p (snapshot)
  "Return non-nil when the overlay in SNAPSHOT changed its anchor."
  (let ((overlay (plist-get snapshot :overlay)))
    (or (not (overlay-buffer overlay))
        (/= (overlay-start overlay) (plist-get snapshot :start))
        (/= (overlay-end overlay) (plist-get snapshot :end)))))

(defun ai-code-ghostel-image-preview--any-preview-changed-p (state)
  "Return non-nil when any preview overlay in STATE changed its anchor."
  (cl-some #'ai-code-ghostel-image-preview--preview-changed-p
           (plist-get state :snapshots)))

(defun ai-code-ghostel-image-preview--reconcile-preview-state (state)
  "Reconcile previews from pre-render STATE against final terminal text."
  (dolist (snapshot (plist-get state :snapshots))
    (when (ai-code-ghostel-image-preview--preview-changed-p snapshot)
      (ai-code-session-link--delete-image-preview-overlay
       (plist-get snapshot :overlay))))
  ;; Clean up scrollback preview overlays collapsed to zero width by a full
  ;; Ghostel buffer erase and rebuild.
  (dolist (overlay (overlays-in (point-min) (point-max)))
    (when (and (overlay-get overlay 'ai-code-session-image-preview)
               (or (not (overlay-buffer overlay))
                   (>= (overlay-start overlay) (overlay-end overlay))))
      (ai-code-session-link--delete-image-preview-overlay overlay))))

(defun ai-code-ghostel-image-preview--linkify-region (start end)
  "Rebuild strict local image previews between START and END."
  (when (and (< start end)
             (not (ai-code-session-link--linkify-inhibited-p)))
    (ai-code-session-link--linkify-strict-image-preview-region start end)))

(defun ai-code-ghostel-image-preview--plain-output (output)
  "Return OUTPUT without terminal controls, preserving hard line breaks."
  (let* ((text (or output ""))
         (text (replace-regexp-in-string
                "\x1b\\][^\x07\x1b]*\\(?:\x07\\|\x1b\\\\\\)" "" text))
         (text (replace-regexp-in-string
                "\x1b\\[[0-9;?]*[ -/]*[@-~]" "" text)))
    (replace-regexp-in-string "[\x00-\x09\x0b-\x1f\x7f]" "" text)))

(defun ai-code-ghostel-image-preview--remember-source
    (file data signature)
  "Remember captured FILE with DATA and SIGNATURE in the current session."
  (let ((source (list :file (expand-file-name file)
                      :data data
                      :signature signature)))
    (setq ai-code-ghostel-image-preview--captured-sources
          (cons
           source
           (cl-remove-if
            (lambda (entry)
              (equal (plist-get entry :file) (plist-get source :file)))
            ai-code-ghostel-image-preview--captured-sources)))
    (when (> (length ai-code-ghostel-image-preview--captured-sources)
             ai-code-ghostel-image-preview--captured-source-limit)
      (setcdr
       (nthcdr
        (1- ai-code-ghostel-image-preview--captured-source-limit)
        ai-code-ghostel-image-preview--captured-sources)
       nil))))

(defun ai-code-ghostel-image-preview--capture-sources-in-tail ()
  "Capture readable local image sources from the current output tail."
  (let ((source-buffer (current-buffer))
        (session-directory ai-code-backends-infra--session-directory)
        (tail ai-code-ghostel-image-preview--output-tail))
    (with-temp-buffer
      (setq default-directory
            (file-name-as-directory
             (expand-file-name (or session-directory default-directory))))
      (setq-local ai-code-backends-infra--session-directory session-directory)
      (setq-local ai-code-backends-infra--session-terminal-backend 'ghostel)
      (insert tail)
      (let ((case-fold-search t)
            (extension-regexp
             (concat "\\.\\(?:"
                     ai-code-session-link--image-extension-regexp
                     "\\)")))
        (goto-char (point-min))
        (while (re-search-forward extension-regexp nil t)
          (when-let* ((bounds
                       (ai-code-session-link--strict-image-candidate-bounds
                        (match-beginning 0) (match-end 0)))
                      (link-text
                       (buffer-substring-no-properties
                        (car bounds) (cdr bounds))))
            (catch 'captured
              (dolist (candidate
                       (ai-code-session-link--strict-image-candidates
                        (car bounds) (cdr bounds) link-text))
                (when-let* ((candidate-text
                             (plist-get candidate :link-text))
                            (file
                             (ai-code-session-link--image-preview-existing-local-file
                              candidate-text))
                            (signature
                             (ai-code-session-link--image-preview-file-signature
                              file)))
                  (let ((existing
                         (with-current-buffer source-buffer
                           (cl-find-if
                            (lambda (source)
                              (equal (plist-get source :file)
                                     (expand-file-name file)))
                            ai-code-ghostel-image-preview--captured-sources))))
                    (if (equal (plist-get existing :signature) signature)
                        (throw 'captured t)
                      (when-let* ((data
                                   (ignore-errors
                                     (ai-code-session-link--image-preview-data
                                      file))))
                        (with-current-buffer source-buffer
                          (ai-code-ghostel-image-preview--remember-source
                           file data signature))
                        (throw 'captured t)))))))))))))

(defun ai-code-ghostel-image-preview--capture-output-sources (output)
  "Capture local image bytes referenced across recent process OUTPUT chunks."
  (let* ((output (or output ""))
         (output-start
          (max 0
               (- (length output)
                  ai-code-ghostel-image-preview--output-tail-limit)))
         (old-tail ai-code-ghostel-image-preview--output-tail)
         (plain-output
          (ai-code-ghostel-image-preview--plain-output
           (substring output output-start)))
         (probe
          (concat
           (substring old-tail (max 0 (- (length old-tail) 64)))
           (substring plain-output
                      (max 0
                           (- (length plain-output)
                              ai-code-ghostel-image-preview--output-probe-limit))))))
    (setq ai-code-ghostel-image-preview--output-tail
          (concat old-tail plain-output))
    (when (> (length ai-code-ghostel-image-preview--output-tail)
             ai-code-ghostel-image-preview--output-tail-limit)
      (setq ai-code-ghostel-image-preview--output-tail
            (substring ai-code-ghostel-image-preview--output-tail
                       (- ai-code-ghostel-image-preview--output-tail-limit))))
    (when (ai-code-session-link--text-may-contain-image-reference-p probe)
      (ai-code-ghostel-image-preview--capture-sources-in-tail)
      t)))

(defun ai-code-ghostel-image-preview--cached-source (link-text)
  "Return captured source bytes matching rendered LINK-TEXT, or nil."
  (when-let* ((normalized
               (ai-code-session-link--normalize-file link-text))
              ((not (file-remote-p normalized)))
              (root
               (file-name-as-directory
                (expand-file-name
                 (or ai-code-backends-infra--session-directory
                     default-directory))))
              (candidate
               (expand-file-name normalized root)))
    (cl-find-if
     (lambda (source)
       (equal (plist-get source :file) candidate))
     ai-code-ghostel-image-preview--captured-sources)))

(defun ai-code-ghostel-image-preview-capture-output (output)
  "Capture temporary images from OUTPUT and schedule post-redraw recovery."
  (when (and ai-code-ghostel-image-preview-mode
             (ai-code-session-link--image-preview-enabled-p))
    (let* ((output (or output ""))
           (tail-width
            (min ai-code-ghostel-image-preview--output-probe-limit
                 (ai-code-session-link--recent-output-tail-width output)))
           (output-tail
            (substring output (max 0 (- (length output) tail-width))))
           (image-output-p
            (or (ai-code-ghostel-image-preview--capture-output-sources output)
                (ai-code-session-link--text-may-contain-image-reference-p
                 output-tail))))
      (when image-output-p
        (save-restriction
          (widen)
          (let* ((end (point-max))
                 (start (max (point-min) (- end tail-width))))
            (save-excursion
              (goto-char start)
              (ai-code-ghostel-image-preview--linkify-region
               (line-beginning-position) end))))
        ;; Ghostel's process filter updates its terminal model immediately but
        ;; materializes that model in the Emacs buffer on a later redraw.  The
        ;; first scan can therefore see either stale text or the live cursor
        ;; row, where previews are deliberately suppressed.  Retry against
        ;; the visible post-redraw buffer so a completed output path is not
        ;; stranded as a text-only link after the cursor moves to the input.
        (ai-code-ghostel-image-preview-schedule-buffer
         (current-buffer))))))

(defun ai-code-ghostel-image-preview--region-needs-refresh-p (start end)
  "Return non-nil when START..END has previews or image-extension clues."
  (and (< start end)
       (or (ai-code-ghostel-image-preview--overlays-in-region start end)
           (save-excursion
             (let ((case-fold-search t)
                   (extension-regexp
                    (concat "\\.\\(?:"
                            ai-code-session-link--image-extension-regexp
                            "\\)")))
               (goto-char start)
               (re-search-forward extension-regexp end t))))))

(defun ai-code-ghostel-image-preview--refresh-render-region ()
  "Rebuild image layout in final terminal and Emacs-visible regions."
  (unless (ai-code-session-link--linkify-inhibited-p)
    (dolist (region (ai-code-ghostel-image-preview--layout-regions))
      (when (ai-code-ghostel-image-preview--region-needs-refresh-p
             (car region) (cdr region))
        (ai-code-ghostel-image-preview--linkify-region
         (car region) (cdr region))))))

(defun ai-code-ghostel-image-preview--region-has-image-p (start end)
  "Return non-nil when START..END contains a preview or Kitty image."
  (or (cl-some
       (lambda (overlay)
         (or (overlay-get overlay 'ai-code-session-image-preview)
             (overlay-get overlay 'ghostel-kitty)))
       (overlays-in start end))
      (and (< start end)
           (text-property-not-all start end 'ghostel-kitty nil))))

(defun ai-code-ghostel-image-preview--window-pixel-anchor-state (window)
  "Return WINDOW's pixel follow state as `following' or `preserve'."
  (let* ((body-height (window-body-height window t))
         (line-height (with-selected-window window (default-line-height)))
         (vscroll (max 0 (or (window-vscroll window t) 0)))
         (limit (and (> body-height 0) (> line-height 0)
                     (+ body-height line-height vscroll)))
         (start (max (point-min) (window-start window)))
         ;; Rows past SCAN-END cannot change the verdict: the first
         ;; `limit'/`line-height' + 1 image-free rows already exceed `limit'.
         ;; Bounding the scan keeps far-scrolled windows from walking the
         ;; whole scrollback tail on every redraw.
         (scan-end
          (and limit
               (save-excursion
                 (goto-char start)
                 (forward-line (1+ (/ limit line-height)))
                 (point))))
         (pure-text-tail
          (and limit
               (not (ai-code-ghostel-image-preview--region-has-image-p
                     start scan-end))))
         (lines
          (and pure-text-tail
               (count-lines start scan-end))))
    (cond
     ((not limit) 'preserve)
     ;; Every buffer row takes at least `line-height' pixels, so a tail with
     ;; more rows than `limit' can hold is unambiguously scrolled back.
     ((and pure-text-tail (> (* lines line-height) limit))
      'preserve)
     ;; When Ghostel's hard-wrapped columns fit WINDOW without soft-wrapping
     ;; and no images are in the tail, rows fitting inside `body-height'
     ;; follow live output without a full pixel-layout pass.
     ((and pure-text-tail
           (display-graphic-p (window-frame window))
           (integerp (bound-and-true-p ghostel--term-cols))
           (<= ghostel--term-cols (window-body-width window))
           (<= (* lines line-height) body-height))
      'following)
     (t
      (let ((size
             (ignore-errors
               (window-text-pixel-size
                window (window-start window) (point-max) nil (1+ limit)))))
        (if (and (consp size)
                 (numberp (cdr size))
                 (<= (cdr size) limit))
            'following
          'preserve))))))

(defun ai-code-ghostel-image-preview--window-at-live-cursor-p (window)
  "Return non-nil when WINDOW point tracks Ghostel's live cursor.
WINDOW must also show the live end of the buffer: a window scrolled a few
rows back keeps the input cursor, and so its point, on screen, and
treating it as following would snap it to the bottom on every redraw."
  (when (and (window-live-p window)
             (boundp 'ghostel--cursor-char-pos)
             (integer-or-marker-p ghostel--cursor-char-pos))
    (let ((cursor (if (markerp ghostel--cursor-char-pos)
                      (marker-position ghostel--cursor-char-pos)
                    ghostel--cursor-char-pos)))
      (and cursor
           (= (window-point window)
              (max (point-min) (min (point-max) cursor)))
           (pos-visible-in-window-p (point-max) window t)))))

(defun ai-code-ghostel-image-preview--start-row-text (position)
  "Return the row text from POSITION used to recognize a window start."
  (save-excursion
    (goto-char position)
    (buffer-substring-no-properties
     position
     (min (line-end-position)
          (+ position ai-code-ghostel-image-preview--start-row-text-limit)))))

(defun ai-code-ghostel-image-preview--start-row-at-p (position text)
  "Return non-nil when the row starting at POSITION still reads TEXT."
  (and (<= (point-min) position (point-max))
       (string= (ai-code-ghostel-image-preview--start-row-text position)
                text)))

(defun ai-code-ghostel-image-preview--blank-row-text-p (text)
  "Return non-nil when row TEXT is empty or whitespace-only."
  (and (stringp text)
       (string-match-p "\\`[ \t\r\n]*\\'" text)))

(defun ai-code-ghostel-image-preview--find-nearby-start-row (position text)
  "Find the row nearest POSITION within search radius whose start reads TEXT."
  (let ((low (max (point-min)
                  (- position
                     ai-code-ghostel-image-preview--start-row-search-radius)))
        (high (min (point-max)
                   (+ position
                      ai-code-ghostel-image-preview--start-row-search-radius)))
        best
        best-distance)
    (save-excursion
      (goto-char low)
      (beginning-of-line)
      (while (and (< (point) (point-max))
                  (<= (point) high))
        (let ((candidate (point)))
          (when (ai-code-ghostel-image-preview--start-row-at-p candidate text)
            (let ((distance (abs (- candidate position))))
              (when (or (null best-distance) (< distance best-distance))
                (setq best candidate
                      best-distance distance)))))
        (forward-line 1)))
    best))

(defun ai-code-ghostel-image-preview--state-rebuilt-p (state)
  "Return non-nil when markers in STATE collapsed to `point-min' on rebuild."
  (let ((start-marker (marker-position (plist-get state :start)))
        (start-pos (plist-get state :start-position))
        (point-marker (marker-position (plist-get state :point)))
        (point-pos (plist-get state :point-position)))
    (or (and (integerp start-pos)
             (> start-pos (point-min))
             (eql start-marker (point-min)))
        (and (integerp point-pos)
             (> point-pos (point-min))
             (eql point-marker (point-min))))))

(defun ai-code-ghostel-image-preview--saved-window-start (state)
  "Return the window start saved in STATE, in the current buffer.
The start marker follows edits before it, such as evicted scrollback.
Ghostel's renderer instead erases and rebuilds the whole buffer on a
scrollback clear, resize, or screen switch, which collapses the marker to
`point-min'.  When the marker collapsed, prefer `position' on an identical
rebuild, search a bounded neighborhood around `position' for a shifted
non-blank row, and never match blank separator rows against `point-min'."
  (let ((marker (marker-position (plist-get state :start)))
        (position (plist-get state :start-position))
        (text (plist-get state :start-text)))
    (cond
     ((or (null marker) (eql marker position)) marker)
     ((and (> marker (point-min))
           (ai-code-ghostel-image-preview--start-row-at-p marker text))
      marker)
     ((ai-code-ghostel-image-preview--start-row-at-p position text) position)
     ((and (not (ai-code-ghostel-image-preview--blank-row-text-p text))
           (ai-code-ghostel-image-preview--find-nearby-start-row
            position text)))
     (t
      (save-excursion
        (goto-char (min position (point-max)))
        (line-beginning-position))))))

(defun ai-code-ghostel-image-preview--saved-window-point (state window)
  "Return the window point to restore for STATE in WINDOW."
  (let ((marker-pos (marker-position (plist-get state :point))))
    (if (or (eq (plist-get state :intent) 'following)
            (not (ai-code-ghostel-image-preview--state-rebuilt-p state)))
        marker-pos
      (let ((offset (max 0 (or (plist-get state :point-offset) 0))))
        (min (point-max)
             (max (point-min)
                  (+ (window-start window) offset)))))))

(defun ai-code-ghostel-image-preview--capture-window-state (window)
  "Capture semantic and pixel state for WINDOW."
  (let ((intent
         (cond
          ((memq window ai-code-ghostel-image-preview--user-scrolled-windows)
           'user-scroll)
          ((eq (ai-code-ghostel-image-preview--window-pixel-anchor-state window)
               'following)
           'following)
          ((ai-code-ghostel-image-preview--window-at-live-cursor-p window)
           'following)
          (t
           'preserve)))
        (start (window-start window))
        (point (window-point window)))
    (list :window window
          :start (copy-marker start)
          :start-position start
          :start-text (ai-code-ghostel-image-preview--start-row-text start)
          :point (copy-marker point)
          :point-position point
          :point-offset (- point start)
          :vscroll (window-vscroll window t)
          ;; Only following windows use this extent check.  Avoid traversing
          ;; a large scrollback tail for a window the user asked us to freeze.
          :tail-lines (and (eq intent 'following)
                           (count-lines (window-start window) (point-max)))
          :intent intent)))

(defun ai-code-ghostel-image-preview--set-window-vscroll
    (window vscroll)
  "Set WINDOW pixel VSCROLL while preserving it when Emacs supports that."
  (let ((max-args (cdr (subr-arity (symbol-function 'set-window-vscroll)))))
    (if (or (eq max-args 'many)
            (and (integerp max-args) (>= max-args 4)))
        (set-window-vscroll window vscroll t t)
      (set-window-vscroll window vscroll t))))

(defun ai-code-ghostel-image-preview--preview-ending-at (position)
  "Return the local preview whose lower edge is at POSITION, or nil."
  (cl-find-if
   (lambda (overlay)
     (and (overlay-get overlay 'ai-code-session-image-preview)
          (= (overlay-end overlay) position)))
   (overlays-in (max (point-min) (1- position)) position)))

(defun ai-code-ghostel-image-preview--live-end-position (window)
  "Return the (START . VSCROLL) that WINDOW has while following live output.
Return nil when Emacs cannot measure it.

Emacs measures back from the end by whole lines when a preview is in the
way.  If only part of the preview fits, it stops below it and leaves the
rest of WINDOW blank.  Start on the preview's link row in that case, and
hide what does not fit with the vscroll."
  (let* ((target (point-max))
         (body-height (window-body-height window t))
         (max-args
          (cdr (subr-arity (symbol-function 'window-text-pixel-size))))
         (size
          (and (> body-height 0)
               (integerp max-args)
               (>= max-args 7)
               (ignore-errors
                 (window-text-pixel-size
                  window (cons target (- body-height)) target nil nil))))
         (start (and (consp size) (nth 2 size))))
    (when (integer-or-marker-p start)
      (let* ((height (nth 1 size))
             (preview (and (< height body-height)
                           (ai-code-ghostel-image-preview--preview-ending-at
                            start))))
        (when preview
          (setq start (save-excursion
                        (goto-char (overlay-start preview))
                        (line-beginning-position))
                height (+ height
                          (ai-code-ghostel-image-preview--preview-pixel-height
                           preview window))))
        (cons start (max 0 (- height body-height)))))))

(defun ai-code-ghostel-image-preview--anchor-window-at (window position)
  "Anchor WINDOW to live-end POSITION."
  (set-window-start window (car position))
  (ai-code-ghostel-image-preview--set-window-vscroll
   window (cdr position)))

(defun ai-code-ghostel-image-preview--anchor-window (window)
  "Anchor WINDOW to the final display geometry at live terminal output."
  (if-let* ((position
             (ai-code-ghostel-image-preview--live-end-position window)))
      (ai-code-ghostel-image-preview--anchor-window-at window position)
    (with-selected-window window
      (goto-char (point-max))
      (forward-line (- (floor (window-screen-lines))))
      (set-window-start window (point))
      (ai-code-ghostel-image-preview--set-window-vscroll window 0))))

(defun ai-code-ghostel-image-preview--window-above-live-end-p (window start)
  "Return non-nil when START in WINDOW is provably above the live end.
Every buffer row takes at least `default-line-height' pixels, so the
live end cannot start more than `body-height'/`line-height' + 2 line
starts before `point-max'."
  (when (display-graphic-p (window-frame window))
    (let ((body-height (window-body-height window t))
          (line-height (with-selected-window window (default-line-height))))
      (and (> body-height 0)
           (> line-height 0)
           (< start
              (save-excursion
                (goto-char (point-max))
                (forward-line (- (+ 2 (/ body-height line-height))))
                (point)))))))

(defun ai-code-ghostel-image-preview--at-live-end-p (window)
  "Return WINDOW's live-end (START . VSCROLL) when at or past it."
  (with-current-buffer (window-buffer window)
    ;; A window can also start on a preview itself, below its link row.
    ;; Both places take the same height, so compare them as one.
    (let ((start (if (ai-code-ghostel-image-preview--preview-at-window-start-p
                      window)
                     (save-excursion
                       (goto-char (window-start window))
                       (line-beginning-position))
                   (window-start window))))
      (unless (ai-code-ghostel-image-preview--window-above-live-end-p
               window start)
        (when-let* ((position
                     (ai-code-ghostel-image-preview--live-end-position
                      window)))
          (and (or (> start (car position))
                   (and (= start (car position))
                        (>= (window-vscroll window t) (cdr position))))
               position))))))

(defun ai-code-ghostel-image-preview--stop-at-live-end (window)
  "Keep a wheel scroll from taking WINDOW past the live end.
Emacs scrolls on until the end of the buffer reaches the top of the
window, which leaves a terminal window blank.  A window at the live end
follows output again, even with an image next to it."
  (when-let* ((position
               (ai-code-ghostel-image-preview--at-live-end-p window)))
    (with-current-buffer (window-buffer window)
      (ai-code-ghostel-image-preview--anchor-window-at window position)
      (setq ai-code-ghostel-image-preview--user-scrolled-windows
            (delq window
                  ai-code-ghostel-image-preview--user-scrolled-windows)))))

(defun ai-code-ghostel-image-preview--show-tall-preview-end (&optional window)
  "Show the end of a tall preview that Ghostel anchored WINDOW below.
WINDOW defaults to the selected window.

Ghostel anchors on its own too, on input and on resize for example, and
stops below a preview that does not fit, as Emacs measures it."
  (let ((window (or window (selected-window))))
    (when (and (window-live-p window)
               (eq (window-buffer window) (current-buffer))
               (ai-code-ghostel-image-preview--preview-ending-at
                (window-start window))
               (not (ai-code-ghostel-image-preview--user-scrolled-window-p
                     window))
               (ai-code-ghostel-image-preview--at-live-end-p window))
      (ai-code-ghostel-image-preview--anchor-window window))))

(defun ai-code-ghostel-image-preview--restore-exact-window-state (state)
  "Restore the exact viewport captured in window STATE.
Leave an unchanged start alone: `set-window-start' forces it on the next
redisplay, and a start captured before redisplay caught up with a jump
such as evil `G' would pull point back into the old view."
  (let ((window (plist-get state :window)))
    (when-let* ((start
                 (ai-code-ghostel-image-preview--saved-window-start state))
                ((/= start (window-start window))))
      (set-window-start window start))
    (ai-code-ghostel-image-preview--set-window-vscroll
     window (or (plist-get state :vscroll) 0))))

(defun ai-code-ghostel-image-preview--restore-window-state
    (state layout-changed)
  "Restore a window from transaction STATE.
LAYOUT-CHANGED is non-nil when preview geometry changed semantically."
  (let ((window (plist-get state :window)))
    (when (and (window-live-p window)
               (eq (window-buffer window) (current-buffer)))
      (pcase (plist-get state :intent)
        ('following
         (if (or layout-changed
                 (/= (plist-get state :tail-lines)
                     (count-lines
                      (or (ai-code-ghostel-image-preview--saved-window-start
                           state)
                          (point-min))
                      (point-max))))
             (ai-code-ghostel-image-preview--anchor-window window)
           ;; In-place terminal animation did not change vertical extent.
           ;; Re-anchoring a jumbo display line here can round to a slightly
           ;; different pixel offset and create the visible 2-3px shimmer.
           (ai-code-ghostel-image-preview--restore-exact-window-state state)))
        (_
         (if (and (ai-code-ghostel-image-preview--state-rebuilt-p state)
                  (> (plist-get state :start-position) (point-max)))
             (ai-code-ghostel-image-preview--anchor-window window)
           (ai-code-ghostel-image-preview--restore-exact-window-state state))))
      ;; Set the point after geometry restoration because the pixel-anchor
      ;; fallback temporarily moves point while calculating WINDOW's start.
      (when-let* ((point
                   (ai-code-ghostel-image-preview--saved-window-point
                    state window)))
        (set-window-point window point)))))

(defun ai-code-ghostel-image-preview--capture-final-window-points (states)
  "Retarget window point markers in following STATES to current positions."
  (dolist (state states)
    (let ((window (plist-get state :window)))
      (when (and (eq (plist-get state :intent) 'following)
                 (window-live-p window)
                 (eq (window-buffer window) (current-buffer)))
        (when-let* ((marker (plist-get state :point))
                    ((markerp marker)))
          (set-marker marker (window-point window)))))))

(defun ai-code-ghostel-image-preview--release-window-state (state)
  "Release marker resources held by window transaction STATE."
  (dolist (key '(:start :point))
    (when-let* ((marker (plist-get state key))
                ((markerp marker)))
      (set-marker marker nil))))

(defun ai-code-ghostel-image-preview--call-atomic
    (buffer function &optional refresh keep-final-window-points)
  "Call FUNCTION as BUFFER's single image-layout transaction.
When REFRESH is non-nil, rebuild the final Ghostel render region before
restoring window geometry and allowing redisplay.  When
KEEP-FINAL-WINDOW-POINTS is non-nil, retain window points established by
FUNCTION instead of restoring their pre-transaction positions."
  (if (not (buffer-live-p buffer))
      (funcall function)
    (with-current-buffer buffer
      (if ai-code-ghostel-image-preview--transaction-active
          (funcall function)
        (let* ((ai-code-ghostel-image-preview--transaction-active t)
               (tick-before (buffer-chars-modified-tick))
               (preview-state
                (ai-code-ghostel-image-preview--capture-preview-state))
               (window-states
                (mapcar #'ai-code-ghostel-image-preview--capture-window-state
                        (get-buffer-window-list buffer nil t)))
               (inhibit-redisplay t)
               completed layout-changed result)
          (unwind-protect
              (progn
                (setq result (funcall function))
                (when keep-final-window-points
                  (ai-code-ghostel-image-preview--capture-final-window-points
                   window-states))
                (setq completed t))
            (when completed
              (with-demoted-errors "AI Code image reconciliation error: %S"
                (when (or (not refresh)
                          (/= tick-before (buffer-chars-modified-tick))
                          (ai-code-ghostel-image-preview--any-preview-changed-p
                           preview-state))
                  (let ((ai-code-ghostel-image-preview--reconciling-row-texts
                         (delq nil
                               (mapcar
                                (lambda (signature)
                                  (when-let* ((display-text (nth 5 signature)))
                                    (ai-code-ghostel-image-preview--normalized-row-text
                                     display-text)))
                                (plist-get preview-state :signatures)))))
                    (when preview-state
                      (ai-code-ghostel-image-preview--reconcile-preview-state
                       preview-state))
                    (when refresh
                      (ai-code-ghostel-image-preview--refresh-render-region)))
                  (setq layout-changed
                        (ai-code-ghostel-image-preview--preview-layout-changed-p
                         preview-state)))))
            (dolist (state window-states)
              (unwind-protect
                  (with-demoted-errors "AI Code image window restore error: %S"
                    (ai-code-ghostel-image-preview--restore-window-state
                     state layout-changed))
                (ai-code-ghostel-image-preview--release-window-state state))))
          result)))))

(defun ai-code-ghostel-image-preview--call-transaction
    (_start _end function)
  "Call FUNCTION inside the current preview transaction."
  (ai-code-ghostel-image-preview--call-atomic
   (current-buffer) function))

(defun ai-code-ghostel-image-preview--redraw-now-around
    (original buffer &rest args)
  "Call ORIGINAL for BUFFER inside one atomic image transaction.
ARGS are forwarded unchanged."
  (if (and (buffer-live-p buffer)
           (buffer-local-value 'ai-code-ghostel-image-preview-mode buffer))
      (ai-code-ghostel-image-preview--call-atomic
       buffer (lambda () (apply original buffer args)) t t)
    (apply original buffer args)))

(defun ai-code-ghostel-image-preview--install-redraw-advice ()
  "Install the single Ghostel private redraw adapter."
  (when (and (fboundp 'ghostel--redraw-now)
             (not
              (advice-member-p
               #'ai-code-ghostel-image-preview--redraw-now-around
               'ghostel--redraw-now)))
    (advice-add 'ghostel--redraw-now :around
                #'ai-code-ghostel-image-preview--redraw-now-around)))

(defun ai-code-ghostel-image-preview--inhibit-anchor-p (window force)
  "Return non-nil when Ghostel should not anchor WINDOW.
Never veto a deliberate FORCE anchor."
  (if force
      (progn
        (setq ai-code-ghostel-image-preview--user-scrolled-windows
              (delq window
                    ai-code-ghostel-image-preview--user-scrolled-windows))
        nil)
    (ai-code-ghostel-image-preview--user-scrolled-window-p window)))

(defun ai-code-ghostel-image-preview--cancel-linkify-timers (window)
  "Cancel pending visible-preview scan timers for WINDOW."
  (when-let* ((entry
               (assq window ai-code-ghostel-image-preview--linkify-timers)))
    (dolist (timer (cdr entry))
      (when (timerp timer)
        (cancel-timer timer)))
    (setq ai-code-ghostel-image-preview--linkify-timers
          (assq-delete-all
           window ai-code-ghostel-image-preview--linkify-timers))))

(defun ai-code-ghostel-image-preview--cancel-all-linkify-timers ()
  "Cancel every visible-preview scan timer in the current buffer."
  (dolist (entry ai-code-ghostel-image-preview--linkify-timers)
    (dolist (timer (cdr entry))
      (when (timerp timer)
        (cancel-timer timer))))
  (setq ai-code-ghostel-image-preview--linkify-timers nil))

(defun ai-code-ghostel-image-preview--prune-linkify-timers ()
  "Discard pending scan entries belonging to dead windows."
  (setq ai-code-ghostel-image-preview--linkify-timers
        (cl-remove-if-not
         (lambda (entry)
           (and (consp entry) (window-live-p (car entry))))
         ai-code-ghostel-image-preview--linkify-timers)))

(defun ai-code-ghostel-image-preview--linkify-visible (buffer window)
  "Linkify the visible image-layout region of BUFFER in WINDOW."
  (when (and (buffer-live-p buffer)
             (window-live-p window)
             (eq (window-buffer window) buffer))
    (with-current-buffer buffer
      (ai-code-ghostel-image-preview--prune-linkify-timers)
      (when ai-code-ghostel-image-preview-mode
        (if (ai-code-session-link--linkify-inhibited-p buffer)
            (ai-code-ghostel-image-preview-schedule-visible-linkify
             window
             (list ai-code-session-link--linkify-inhibited-retry-delay))
          (when-let* ((region
                       (ai-code-ghostel-image-preview--visible-region window)))
            (ai-code-ghostel-image-preview--call-atomic
             buffer
             (lambda ()
               (ai-code-ghostel-image-preview--linkify-region
                (car region) (cdr region))))))))))

(defun ai-code-ghostel-image-preview-schedule-visible-linkify
    (window &optional delays)
  "Schedule image-layout linkification for WINDOW.
Optional DELAYS overrides `ai-code-ghostel-image-preview-linkify-delays'."
  (when (and (window-live-p window)
             (buffer-live-p (window-buffer window)))
    (let ((buffer (window-buffer window)))
      (with-current-buffer buffer
        (when ai-code-ghostel-image-preview-mode
          (ai-code-ghostel-image-preview--prune-linkify-timers)
          (ai-code-ghostel-image-preview--cancel-linkify-timers window)
          (let ((timers
                 (mapcar
                  (lambda (delay)
                    (run-at-time
                     delay nil
                     #'ai-code-ghostel-image-preview--linkify-visible
                     buffer window))
                  (or delays
                      ai-code-ghostel-image-preview-linkify-delays))))
            (push (cons window timers)
                  ai-code-ghostel-image-preview--linkify-timers)))))))

(defun ai-code-ghostel-image-preview-schedule-buffer
    (&optional buffer delays)
  "Schedule visible image-layout scans for BUFFER.
Optional DELAYS overrides the default scan delays."
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (dolist (window (get-buffer-window-list buffer nil t))
        (ai-code-ghostel-image-preview-schedule-visible-linkify
         window delays)))))

(defun ai-code-ghostel-image-preview--window-scroll (window _display-start)
  "Record wheel intent and schedule image-layout recovery for WINDOW.
Any other scroll that reaches live output, such as evil `G', resumes
following it."
  (cond
   ((and (ai-code-ghostel-image-preview--wheel-event-p last-command-event)
         (ai-code-ghostel-image-preview--window-has-image-p window)
         (not (and (ai-code-ghostel-image-preview--wheel-down-event-p
                    last-command-event)
                   (ai-code-ghostel-image-preview--at-live-end-p window))))
    (ai-code-ghostel-image-preview--note-user-scroll window))
   ((not (eq (or this-command last-command)
             'ai-code-ghostel-image-preview-scroll-line-up))
    (ai-code-ghostel-image-preview--clear-user-scroll-at-live-end window)))
  (ai-code-ghostel-image-preview-schedule-visible-linkify
   window (list ai-code-ghostel-image-preview-scroll-linkify-delay)))

(defun ai-code-ghostel-image-preview--scroll-up-onto-preview (event window)
  "Scroll WINDOW onto the preview above it for upward wheel EVENT.
Return non-nil when EVENT was handled here.  Both `ultra-scroll' and
`pixel-scroll-precision' can fail to cross a preview's lower edge
upwards, and then leave the window on the row below the preview."
  (let* ((delta-pair (and (consp event) (nth 4 event)))
         ;; emacs-mac has no pixel delta pair: it reports trackpad pixels
         ;; in a property list in place of the line count.
         (plist (and (consp event) (nth 3 event)))
         (delta (cond ((consp delta-pair) (cdr delta-pair))
                      ((consp plist) (plist-get plist :scrolling-delta-y)))))
    (when (and (numberp delta)
               (> delta 0)
               (ai-code-ghostel-image-preview--preview-above
                window (round delta)))
      (with-selected-window window
        (ai-code-ghostel-image-preview--scroll-pixels (- (round delta))))
      t)))

(defun ai-code-ghostel-image-preview-scroll (event)
  "Handle precision scroll EVENT in an enabled Ghostel session."
  (interactive "e")
  (let ((window (or (ai-code-ghostel-image-preview--event-window event)
                    (selected-window))))
    (when (window-live-p window)
      (ai-code-ghostel-image-preview--note-user-scroll window))
    (cond
     ((and (window-live-p window)
           (ai-code-ghostel-image-preview--scroll-up-onto-preview
            event window)))
     ((and window
           ai-code-ghostel-image-preview-prefer-ultra-scroll
           (ai-code-ghostel-image-preview--window-has-preview-p window)
           (or (fboundp 'ultra-scroll)
               (require 'ultra-scroll nil t)))
      (let ((event
             (ai-code-ghostel-image-preview--clamp-up-event event window))
            ;; `ultra-scroll' moves point back to its starting column a
            ;; moment after the wheel stops.  Point sits on the preview
            ;; then, and moving it lands below the image.  When that is out
            ;; of view, redisplay skips the rest of the image to show point.
            (ultra-scroll-preserve-column nil))
        (if (and (featurep 'mac-win)
                 (fboundp 'ultra-scroll-mac))
            (ultra-scroll-mac event)
          (ultra-scroll event))))
     ((fboundp 'pixel-scroll-precision)
      (pixel-scroll-precision event))
     (t
      (mwheel-scroll event)))
    (when (window-live-p window)
      (when (ai-code-ghostel-image-preview--wheel-down-event-p event)
        (ai-code-ghostel-image-preview--stop-at-live-end window))
      (ai-code-ghostel-image-preview-schedule-visible-linkify
       window (list ai-code-ghostel-image-preview-scroll-linkify-delay)))))

(defun ai-code-ghostel-image-preview--show-link-row (window)
  "Start WINDOW at the row holding the link of the preview at its start."
  (set-window-start
   window
   (with-current-buffer (window-buffer window)
     (save-excursion
       (goto-char (window-start window))
       (line-beginning-position))))
  (ai-code-ghostel-image-preview--set-window-vscroll window 0))

(defun ai-code-ghostel-image-preview--align-window-start
    (window old-start forward)
  "Keep WINDOW's first row whole after a pixel scroll from OLD-START.
FORWARD is non-nil when the scroll revealed later text.  A window that
starts at a preview first draws the preview's leading newline as an
empty row: skip that row forward, or show the preview's link row
backward.  A text row left partly hidden is shown whole so rows stay
aligned once an image preview scrolls out of view; a preview's link row
is left alone while it hides part of the image below it."
  (let ((vscroll (window-vscroll window t))
        (line-height (with-selected-window window (default-line-height))))
    (cond
     ((ai-code-ghostel-image-preview--preview-at-window-start-p window)
      (when (< vscroll line-height)
        (if forward
            (ai-code-ghostel-image-preview--set-window-vscroll
             window line-height)
          (ai-code-ghostel-image-preview--show-link-row window))))
     ((and (/= old-start (window-start window))
           (> vscroll 0)
           (or (< vscroll line-height)
               (not
                (ai-code-ghostel-image-preview--preview-on-window-start-row-p
                 window))))
      (ai-code-ghostel-image-preview--set-window-vscroll window 0)))))

(defun ai-code-ghostel-image-preview--keep-point-visible (window)
  "Move WINDOW's point up onto a row WINDOW shows whole.
Scrolling toward earlier text pushes the last rows out of WINDOW.  With
point left on one of them, redisplay scrolls back to show point, which
undoes the scroll."
  (with-current-buffer (window-buffer window)
    (unless (pos-visible-in-window-p (window-point window) window)
      (let ((start (window-start window)))
        (set-window-point
         window
         (save-excursion
           (goto-char (max start (or (window-end window t) start)))
           (while (and (> (point) start)
                       (not (pos-visible-in-window-p (point) window)))
             (forward-line -1))
           (point)))))))

(defun ai-code-ghostel-image-preview--scroll-down-inside-preview
    (window pixels)
  "Scroll WINDOW down by PIXELS while it starts on a partly hidden preview.
Return the pixels left to scroll once the preview is out of view, or
PIXELS when WINDOW does not start on a preview's link row.

`pixel-scroll-precision-scroll-down' takes such a window for one that
has not shown the image yet, and goes back to the image's top."
  (with-current-buffer (window-buffer window)
    (let* ((start (window-start window))
           (vscroll (window-vscroll window t))
           (row-end (save-excursion
                      (goto-char start)
                      (line-end-position)))
           (preview (and (> vscroll 0)
                         (< start row-end)
                         (cl-find-if
                          (lambda (overlay)
                            (overlay-get overlay
                                         'ai-code-session-image-preview))
                          (overlays-at row-end)))))
      (if (not preview)
          pixels
        (let ((left (- (ai-code-ghostel-image-preview--preview-pixel-height
                        preview window)
                       ;; Below the preview, its trailing newline is drawn
                       ;; as an empty row in place of its last pixels.
                       (with-selected-window window (default-line-height))
                       vscroll)))
          (if (< pixels left)
              (progn
                ;; Keep point off the hidden link row, or redisplay goes
                ;; back up to show it.
                (when (< (window-point window) (overlay-start preview))
                  (set-window-point window (overlay-start preview)))
                (ai-code-ghostel-image-preview--set-window-vscroll
                 window (+ vscroll pixels))
                0)
            (let ((below (overlay-end preview)))
              (when (< (window-point window) below)
                (set-window-point window below))
              (set-window-start window below)
              (ai-code-ghostel-image-preview--set-window-vscroll window 0)
              (- pixels (max 0 left)))))))))

(defun ai-code-ghostel-image-preview--scroll-pixels (pixels)
  "Scroll the selected window by PIXELS toward later text.
Negative PIXELS scroll toward earlier text."
  (let* ((window (selected-window))
         (start (window-start window))
         (forward (> pixels 0)))
    (if forward
        (let ((pixels
               (ai-code-ghostel-image-preview--scroll-down-inside-preview
                window pixels)))
          (when (> pixels 0)
            (pixel-scroll-precision-scroll-down pixels)))
      (let ((pixels (- pixels)))
        ;; Emacs cannot always measure backwards across a preview.  From
        ;; the rows below one, `pixel-scroll-precision-scroll-up' can
        ;; signal `beginning-of-buffer' and leave the window stuck there.
        ;; Walk to the preview's lower edge and step onto it by hand.
        (when-let* ((above (ai-code-ghostel-image-preview--preview-above
                            window pixels)))
          (let ((rows (cdr above))
                (line-height (default-line-height)))
            (setq pixels
                  (ai-code-ghostel-image-preview--enter-preview-from-below
                   window (car above)
                   (- pixels
                      (window-vscroll window t)
                      ;; A window starting right below a preview draws the
                      ;; preview's trailing newline as an empty row at its
                      ;; top.  The preview's last pixels take its place.
                      (if (zerop rows)
                          (- line-height)
                        (* rows line-height))))))
          ;; The preview was not in view when the caller recorded the
          ;; scroll.  Record it now, or Ghostel anchors the window back to
          ;; live output on its next redraw.
          (ai-code-ghostel-image-preview--note-user-scroll window))
        (let ((vscroll (window-vscroll window t)))
          ;; From the top of a preview, the same function can fail to
          ;; measure the row above it.  Step onto the preview's link row,
          ;; which lies VSCROLL pixels above.
          (when (and (> pixels vscroll)
                     (ai-code-ghostel-image-preview--preview-at-window-start-p
                      window))
            (ai-code-ghostel-image-preview--show-link-row window)
            (setq pixels (- pixels vscroll)))
          (when (> pixels 0)
            (pixel-scroll-precision-scroll-up pixels)))))
    (ai-code-ghostel-image-preview--align-window-start window start forward)
    (unless forward
      (ai-code-ghostel-image-preview--keep-point-visible window))))

(defun ai-code-ghostel-image-preview--scroll-lines (lines)
  "Scroll the selected window LINES rows by pixels over image previews.
Positive LINES scroll toward later text.  Return non-nil when a local
preview is visible, or is about to be scrolled into view from above, and
the scroll was handled here."
  (let ((window (selected-window)))
    (when (and (integerp lines)
               (/= lines 0)
               (or (ai-code-ghostel-image-preview--window-has-preview-p window)
                   (and (< lines 0)
                        (ai-code-ghostel-image-preview--preview-above
                         window (* (- lines) (default-line-height))))))
      (ai-code-ghostel-image-preview--note-user-scroll window)
      (ai-code-ghostel-image-preview--scroll-pixels
       (* lines (default-line-height)))
      (ai-code-ghostel-image-preview-schedule-visible-linkify
       window (list ai-code-ghostel-image-preview-scroll-linkify-delay))
      t)))

(defun ai-code-ghostel-image-preview--remapped-command (commands fallback)
  "Return the command remapped to the current one if in COMMANDS.
Otherwise return FALLBACK."
  (if (memq this-original-command commands)
      this-original-command
    fallback))

(defun ai-code-ghostel-image-preview-scroll-line-down (&optional count)
  "Scroll COUNT lines toward later output in an enabled Ghostel session.
While a local image preview is visible, scroll by pixels so an image
taller than one line does not pass in a single step.  Otherwise run
the line-scroll command this one remaps."
  (interactive "p")
  (let ((lines (or count 1)))
    (unwind-protect
        (unless (ai-code-ghostel-image-preview--scroll-lines lines)
          (funcall (ai-code-ghostel-image-preview--remapped-command
                    '(evil-scroll-line-down scroll-up-line)
                    #'scroll-up-line)
                   count))
      (when (> lines 0)
        (ai-code-ghostel-image-preview--clear-user-scroll-at-live-end
         (selected-window))))))

(defun ai-code-ghostel-image-preview-scroll-line-up (&optional count)
  "Scroll COUNT lines toward earlier output in an enabled Ghostel session.
While a local image preview is visible, scroll by pixels so an image
taller than one line does not pass in a single step.  Otherwise run
the line-scroll command this one remaps."
  (interactive "p")
  (let ((lines (or count 1)))
    (unwind-protect
        (unless (ai-code-ghostel-image-preview--scroll-lines (- lines))
          (funcall (ai-code-ghostel-image-preview--remapped-command
                    '(evil-scroll-line-up scroll-down-line)
                    #'scroll-down-line)
                   count))
      (when (< lines 0)
        (ai-code-ghostel-image-preview--clear-user-scroll-at-live-end
         (selected-window))))))

(defun ai-code-ghostel-image-preview--wheel-scroll-up (&optional arg)
  "Scroll ARG lines toward later output for `mwheel-scroll'.
Scroll by pixels while a local image preview is visible; otherwise call
the global `mwheel-scroll-up-function'."
  (unless (ai-code-ghostel-image-preview--scroll-lines arg)
    (funcall (default-value 'mwheel-scroll-up-function) arg))
  (ai-code-ghostel-image-preview--stop-at-live-end (selected-window)))

(defun ai-code-ghostel-image-preview--wheel-scroll-down (&optional arg)
  "Scroll ARG lines toward earlier output for `mwheel-scroll'.
Scroll by pixels while a local image preview is visible; otherwise call
the global `mwheel-scroll-down-function'."
  (unless (ai-code-ghostel-image-preview--scroll-lines
           (and (integerp arg) (- arg)))
    (funcall (default-value 'mwheel-scroll-down-function) arg)))

(defun ai-code-ghostel-image-preview--declare-evil-commands ()
  "Give the line-scroll commands the evil properties of those they remap."
  (when (fboundp 'evil-add-command-properties)
    (dolist (command '(ai-code-ghostel-image-preview-scroll-line-down
                       ai-code-ghostel-image-preview-scroll-line-up))
      (evil-add-command-properties command :repeat nil :keep-visual t))))

(with-eval-after-load 'evil
  (ai-code-ghostel-image-preview--declare-evil-commands))

(defun ai-code-ghostel-image-preview-enable ()
  "Enable stable Ghostel image previews in the current AI Code session."
  (ai-code-ghostel-image-preview--install-redraw-advice)
  (setq-local ai-code-session-link-image-preview-position-function
              #'ai-code-ghostel-image-preview--position-allowed-p)
  (setq-local ai-code-session-link-image-preview-source-function
              #'ai-code-ghostel-image-preview--cached-source)
  (setq-local ai-code-session-link-image-preview-transaction-function
              #'ai-code-ghostel-image-preview--call-transaction)
  (setq-local mwheel-scroll-up-function
              #'ai-code-ghostel-image-preview--wheel-scroll-up)
  (setq-local mwheel-scroll-down-function
              #'ai-code-ghostel-image-preview--wheel-scroll-down)
  (setq ai-code-ghostel-image-preview--captured-sources nil
        ai-code-ghostel-image-preview--output-tail "")
  (ai-code-ghostel-image-preview--reset-settle-state)
  (add-hook 'ghostel-inhibit-anchor-functions
            #'ai-code-ghostel-image-preview--inhibit-anchor-p nil t)
  (add-hook 'window-scroll-functions
            #'ai-code-ghostel-image-preview--window-scroll nil t)
  (add-hook 'pre-redisplay-functions
            #'ai-code-ghostel-image-preview--show-tall-preview-end nil t)
  ;; Ghostel anchors a window that starts showing the session from window
  ;; change functions.  They run after the hook above, and before this one.
  (add-hook 'window-configuration-change-hook
            #'ai-code-ghostel-image-preview--show-tall-preview-end nil t)
  (add-hook 'kill-buffer-hook
            #'ai-code-ghostel-image-preview-disable nil t)
  (ai-code-ghostel-image-preview-mode 1)
  (ai-code-ghostel-image-preview-schedule-buffer
   (current-buffer)))

(defun ai-code-ghostel-image-preview-disable ()
  "Disable stable Ghostel image previews in the current buffer."
  (ai-code-ghostel-image-preview--cancel-all-linkify-timers)
  (ai-code-ghostel-image-preview--reset-settle-state)
  (remove-hook 'ghostel-inhibit-anchor-functions
               #'ai-code-ghostel-image-preview--inhibit-anchor-p t)
  (remove-hook 'window-scroll-functions
               #'ai-code-ghostel-image-preview--window-scroll t)
  (remove-hook 'pre-redisplay-functions
               #'ai-code-ghostel-image-preview--show-tall-preview-end t)
  (remove-hook 'window-configuration-change-hook
               #'ai-code-ghostel-image-preview--show-tall-preview-end t)
  (remove-hook 'kill-buffer-hook
               #'ai-code-ghostel-image-preview-disable t)
  (setq-local ai-code-session-link-image-preview-position-function nil)
  (setq-local ai-code-session-link-image-preview-source-function nil)
  (setq-local ai-code-session-link-image-preview-transaction-function nil)
  (kill-local-variable 'mwheel-scroll-up-function)
  (kill-local-variable 'mwheel-scroll-down-function)
  (setq ai-code-ghostel-image-preview--user-scrolled-windows nil
        ai-code-ghostel-image-preview--captured-sources nil
        ai-code-ghostel-image-preview--output-tail "")
  (ai-code-ghostel-image-preview-mode -1))

;;;###autoload
(defun ai-code-toggle-image-preview ()
  "Toggle local image previews in all Ghostel AI session buffers."
  (interactive)
  (setq ai-code-session-link-ghostel-image-preview-enabled
        (not ai-code-session-link-ghostel-image-preview-enabled))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (ai-code-session-link--ghostel-session-p)
        (let ((sources ai-code-ghostel-image-preview--captured-sources))
          (unwind-protect
              (cond
               ((not ai-code-session-link-ghostel-image-preview-enabled)
                (when ai-code-ghostel-image-preview-mode
                  (ai-code-ghostel-image-preview-disable))
                (save-restriction
                  (widen)
                  (ai-code-session-link--delete-image-preview-overlays
                   (point-min) (point-max))))
               ((and (not ai-code-ghostel-image-preview-mode)
                     (ai-code-session-link--image-preview-enabled-p))
                (ai-code-ghostel-image-preview-enable)))
            (setq ai-code-ghostel-image-preview--captured-sources
                  sources))))))
  (message "AI Code image previews %s"
           (if ai-code-session-link-ghostel-image-preview-enabled
               "enabled" "disabled")))

(defun ai-code-ghostel-image-preview-unload-function ()
  "Remove global integration installed by this module."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when ai-code-ghostel-image-preview-mode
        (ai-code-ghostel-image-preview-disable))))
  (when (and (fboundp 'ghostel--redraw-now)
             (advice-member-p
              #'ai-code-ghostel-image-preview--redraw-now-around
              'ghostel--redraw-now))
    (advice-remove 'ghostel--redraw-now
                   #'ai-code-ghostel-image-preview--redraw-now-around))
  t)

(define-obsolete-function-alias
  'ai-code-backends-infra-ghostel-schedule-visible-image-linkify
  #'ai-code-ghostel-image-preview-schedule-visible-linkify
  "1.90")

(define-obsolete-function-alias
  'ai-code-backends-infra-ghostel-schedule-visible-image-linkify-for-buffer
  #'ai-code-ghostel-image-preview-schedule-buffer
  "1.90")

(provide 'ai-code-ghostel-image-preview)
;;; ai-code-ghostel-image-preview.el ends here
