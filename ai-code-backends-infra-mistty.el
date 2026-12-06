;;; ai-code-backends-infra-mistty.el --- Experimental MisTTY terminal -*- lexical-binding: t; -*-

;; Author: AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Optional Alacritty-based MisTTY support.  Leave interactive editing
;; and rendering to MisTTY; reuse AI Code's session infrastructure.

;;; Code:

(require 'ai-code-session-link)

(declare-function mistty-mode "mistty" ())
(declare-function mistty-exec "mistty" (program &rest args))
(declare-function mistty-alacritty-load "mistty-alacritty" (&optional noerror))
(declare-function mistty-cursor "mistty" ())
(declare-function mistty-long-running-command-p "mistty" ())
(declare-function mistty-send-key "mistty-kbd" (&optional n key positional))
(declare-function mistty-send-string "mistty" (str))
(declare-function mistty-translate-key "mistty-kbd" (key &optional n noerror))
(declare-function mistty-terminal-size-tracks-window "mistty" ())
(declare-function ai-code-backends-infra--configure-session-input-shortcuts "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--install-navigation-cursor-sync "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--session-keymap "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--sync-terminal-cursor "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--set-session-directory "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--reset-program-status-state "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-program-status-output "ai-code-backends-infra" (process output))
(declare-function ai-code-backends-infra--output-meaningful-p "ai-code-backends-infra" (output))
(declare-function ai-code-backends-infra--note-meaningful-output "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--send-string-with-paste "ai-code-backends-infra"
                  (string paste send-function paste-function paste-active-p backend-name))
(declare-function ai-code-editor-viewport-filter-output "ai-code-editor-viewport-transport" (process output))

(defvar mistty-proc)
(defvar mistty-terminal-type)
(defvar mistty-at-end)
(defvar mistty-sync-marker)
(defvar mistty-bracketed-paste)
(defvar mistty--changesets)
(defvar evil-local-mode)
(defvar evil-state)
(defvar evil-toggle-key)
(defvar ai-code-editor-viewport-source-cursor-function)

(defcustom ai-code-backends-infra-mistty-forward-arrow-keys t
  "Forward arrow keys to the terminal inside the active MisTTY region.
Many AI CLIs render inline interactive menus (such as model and thinking
effort selectors) on the normal screen without entering alternate-screen
fullscreen mode.  When non-nil, `<up>', `<down>', `<left>', and `<right>'
are forwarded to the CLI while point is in the live terminal area, leaving
Emacs movement (`C-p', `C-n', `C-b', `C-f') and scrollback navigation intact."
  :type 'boolean
  :group 'ai-code-backends-infra)

(defconst ai-code-backends-infra-mistty--overlay-lifted-keys
  (list (kbd "@")
        (kbd "#")
        (kbd "S-<return>")
        (kbd "C-<return>")
        (kbd "C-<escape>"))
  "Session shortcut keys lifted above MisTTY's sync-overlay keymap when shadowed.")

(defconst ai-code-backends-infra-mistty--overlay-arrow-keys
  (list (kbd "<up>")
        (kbd "<down>")
        (kbd "<left>")
        (kbd "<right>"))
  "Arrow keys forwarded to the terminal in the MisTTY live region.")

(defconst ai-code-backends-infra-mistty--terminal-keymap-variables
  '(mistty-prompt-map mistty-fullscreen-mode-map)
  "Public MisTTY terminal-zone keymaps that carry session shortcuts.
`mistty-special-prompt-map' (e.g. backward i-search) is left untouched:
it only forwards arrow keys on top of `mistty-prompt-map'.")

(defun ai-code-backends-infra-mistty-ensure-backend ()
  "Require MisTTY with the Alacritty module and its public input API."
  (unless (and (require 'mistty nil t)
               (fboundp 'mistty-exec)
               (fboundp 'mistty-send-string)
               (fboundp 'mistty-long-running-command-p)
               (fboundp 'mistty-alacritty-load)
               (mistty-alacritty-load 'noerror))
    (user-error "Install current MisTTY and its Alacritty module (M-x mistty-install-dwim)")))

(defun ai-code-backends-infra-mistty-navigation-mode-p ()
  "Return non-nil when point is in the MisTTY scrollback region."
  (or buffer-read-only
      (and (bound-and-true-p mistty-sync-marker)
           (< (point) mistty-sync-marker))))

(defun ai-code-backends-infra-mistty-install-navigation-cursor-sync ()
  "Install cursor synchronization for the MisTTY work buffer."
  (add-hook 'post-command-hook
            #'ai-code-backends-infra--sync-terminal-cursor nil t))

(defun ai-code-backends-infra-mistty--write (string)
  "Queue STRING for the live MisTTY PTY with `mistty-send-string'.
MisTTY sends queued strings in order, after any pending edit replay.
Reject the write when MisTTY would instead insert STRING into the work
buffer: during a long-running command or while an edit is unreplayed."
  (unless (and (bound-and-true-p mistty-proc)
               (process-live-p mistty-proc))
    (user-error "MisTTY session is no longer running"))
  ;; ponytail: `mistty--changesets' is private; switch to a public
  ;; "safe to send" predicate once MisTTY provides one.
  (when (or (mistty-long-running-command-p)
            (bound-and-true-p mistty--changesets))
    (user-error "MisTTY is synchronizing input; finish the edit and retry"))
  (mistty-send-string string))

(defun ai-code-backends-infra-mistty-send-string (string &optional paste)
  "Send STRING to MisTTY, using bracketed PASTE when requested."
  (ai-code-backends-infra--send-string-with-paste
   string paste #'ai-code-backends-infra-mistty--write
   (lambda (text)
     (when (string-match-p (regexp-quote "\e[201~") text)
       (user-error "MisTTY paste contains a bracketed-paste terminator"))
     (ai-code-backends-infra-mistty--write
      (concat "\e[200~" text "\e[201~")))
   (lambda () (bound-and-true-p mistty-bracketed-paste))
   "MisTTY"))

(defun ai-code-backends-infra-mistty--send-key (key)
  "Translate KEY using MisTTY's terminal keyboard protocol and send it."
  (ai-code-backends-infra-mistty--write (mistty-translate-key key)))

(defun ai-code-backends-infra-mistty-send-return ()
  "Send Return to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "<return>")))

(defun ai-code-backends-infra-mistty-send-escape ()
  "Send Escape to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "<escape>")))

(defun ai-code-backends-infra-mistty-send-backspace ()
  "Send Backspace to MisTTY."
  (ai-code-backends-infra-mistty--send-key (kbd "<backspace>")))

(defun ai-code-backends-infra-mistty-resize-handler ()
  "Return nil because MisTTY manages terminal model and PTY resizing."
  nil)

(defun ai-code-backends-infra-mistty-sync-dimensions ()
  "Let MisTTY size both its terminal model and PTY to its windows."
  (mistty-terminal-size-tracks-window))

(defun ai-code-backends-infra-mistty--filter (buffer original process output)
  "Observe OUTPUT for AI Code before passing it to ORIGINAL.
BUFFER is the MisTTY work buffer and PROCESS is its PTY.  Do not strip
alternate-screen transitions: MisTTY uses them to manage edit replay."
  (if (not (buffer-live-p buffer))
      (funcall original process output)
    (let ((filtered (with-current-buffer buffer
                      (ai-code-editor-viewport-filter-output process output))))
      (with-current-buffer buffer
        (ai-code-backends-infra--note-program-status-output process filtered))
      (funcall original process filtered)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (ai-code-backends-infra--output-meaningful-p filtered)
            (ai-code-backends-infra--note-meaningful-output))
          (ai-code-session-link--schedule-linkify-recent-output buffer filtered))))))

(defun ai-code-backends-infra-mistty--resolve-binding (def)
  "Resolve keymap binding DEF, evaluating any menu-item `:filter'."
  (cond
   ((or (null def) (integerp def)) nil)
   ((and (consp def) (eq (car def) 'menu-item))
    (let ((filter (plist-get (nthcdr 3 def) :filter)))
      (if filter
          (funcall filter (nth 2 def))
        (nth 2 def))))
   (t def)))

(defun ai-code-backends-infra-mistty--evil-navigation-state-p ()
  "Return non-nil when Evil is active in a non-insert, non-emacs state."
  (and (bound-and-true-p evil-local-mode)
       (bound-and-true-p evil-state)
       (not (memq evil-state '(insert emacs)))))

(defun ai-code-backends-infra-mistty--evil-toggle-event-p (event)
  "Return non-nil when EVENT matches Evil's emacs-state toggle key."
  (let ((toggle-key (or (bound-and-true-p evil-toggle-key) "C-z")))
    (cond
     ((equal toggle-key "C-z") (eq event ?\C-z))
     ((stringp toggle-key)
      (let ((seq (ignore-errors (kbd toggle-key))))
        (and (arrayp seq) (= (length seq) 1) (equal event (aref seq 0)))))
     ((and (arrayp toggle-key) (= (length toggle-key) 1))
      (equal event (aref toggle-key 0))))))

(defun ai-code-backends-infra-mistty--evil-yield-event-p (event)
  "Return non-nil when MisTTY's overlay binding for EVENT should yield to Evil.
In Evil navigation states (`normal', `visual', `motion', `operator', etc.),
all terminal-zone bindings yield so Evil's `emulation-mode-map-alists' takes
effect.  In Evil `insert' state, `<escape>' yields so it returns to normal
state (use `C-<escape>' or `C-q <escape>' to send Escape to the CLI), and
`evil-toggle-key' (default `C-z') yields in all Evil states."
  (and (bound-and-true-p evil-local-mode)
       (let ((state (bound-and-true-p evil-state)))
         (or (and state (not (memq state '(insert emacs))))
             (and (eq event 'escape)
                  (eq state 'insert))
             (ai-code-backends-infra-mistty--evil-toggle-event-p event)))))

(defun ai-code-backends-infra-mistty--wrap-evil-binding (event def)
  "Wrap MisTTY overlay binding DEF for EVENT so it yields to Evil when needed.
Keep `C-c' prefix bindings (such as `mistty-toggle' and
`mistty-capture-keyboard') active in all states, and wrap `<remap>' targets
individually."
  (cond
   ((eq event ?\C-c) def)
   ((and (eq event 'remap) (keymapp def))
    (let ((remap-map (make-sparse-keymap))
          entries)
      (map-keymap (lambda (cmd target)
                    (push (cons cmd target) entries))
                  def)
      (dolist (entry entries)
        (let ((target (cdr entry)))
          (define-key remap-map (vector (car entry))
                      `(menu-item "" ,target
                                  :filter
                                  ,(lambda (binding)
                                     (unless (ai-code-backends-infra-mistty--evil-navigation-state-p)
                                       (ai-code-backends-infra-mistty--resolve-binding
                                        binding)))))))
      remap-map))
   (t
    (let ((ev event))
      `(menu-item "" ,def
                  :filter
                  ,(lambda (binding)
                     (unless (ai-code-backends-infra-mistty--evil-yield-event-p ev)
                       (ai-code-backends-infra-mistty--resolve-binding
                        binding))))))))

(defun ai-code-backends-infra-mistty--wrap-overlay-map-for-evil (overlay-map)
  "Return a copy of OVERLAY-MAP whose bindings yield to Evil when appropriate.
Does not mutate OVERLAY-MAP."
  (let ((wrapped (make-sparse-keymap))
        entries)
    (map-keymap (lambda (event def)
                  (push (cons event def) entries))
                overlay-map)
    (dolist (entry entries)
      (define-key wrapped (vector (car entry))
                  (ai-code-backends-infra-mistty--wrap-evil-binding
                   (car entry) (cdr entry))))
    wrapped))

(defun ai-code-backends-infra-mistty--forward-arrow-binding (command)
  "Return COMMAND when live MisTTY arrow-key forwarding should be active."
  (when (and ai-code-backends-infra-mistty-forward-arrow-keys
             (not (ai-code-backends-infra-mistty-navigation-mode-p))
             (not (ai-code-backends-infra-mistty--evil-navigation-state-p))
             (not (mistty-long-running-command-p))
             (fboundp command))
    command))

(defun ai-code-backends-infra-mistty--overlay-override-map (overlay-map session-map)
  "Return a keymap giving SESSION-MAP precedence over shadowed OVERLAY-MAP keys.
Only keys actually bound in OVERLAY-MAP are lifted into the overlay layer so
unshadowed keys preserve `emulation-mode-map-alists' precedence.  Existing
OVERLAY-MAP bindings are wrapped so Evil navigation states (such as normal,
visual, motion, and operator) take precedence over MisTTY's overlay keymap in
both prompt and fullscreen modes.  Unbound arrow keys are forwarded to the
terminal while `ai-code-backends-infra-mistty-forward-arrow-keys' is non-nil."
  (let ((base-map (ai-code-backends-infra-mistty--wrap-overlay-map-for-evil
                   overlay-map))
        (lift (make-sparse-keymap))
        (lifted nil))
    (dolist (key ai-code-backends-infra-mistty--overlay-lifted-keys)
      (let ((existing (lookup-key overlay-map key)))
        (when (and existing (not (integerp existing)))
          (setq lifted t)
          (let ((bound-key key)
                (fallback existing))
            (define-key lift bound-key
                        `(menu-item "" nil
                                    :filter
                                    ,(lambda (_)
                                       (unless (ai-code-backends-infra-mistty--evil-navigation-state-p)
                                         (or (ai-code-backends-infra-mistty--resolve-binding
                                              (lookup-key session-map bound-key))
                                             (ai-code-backends-infra-mistty--resolve-binding
                                              fallback))))))))))
    (dolist (key ai-code-backends-infra-mistty--overlay-arrow-keys)
      (let ((existing (lookup-key overlay-map key)))
        (when (or (null existing) (integerp existing))
          (setq lifted t)
          (define-key lift key
                      '(menu-item "" mistty-send-key
                                  :filter
                                  ai-code-backends-infra-mistty--forward-arrow-binding)))))
    (if lifted
        (make-composed-keymap lift base-map)
      base-map)))

(defun ai-code-backends-infra-mistty--install-session-keymaps ()
  "Layer AI Code session shortcuts over MisTTY's public terminal keymaps.
MisTTY reads these keymap variables in the work buffer whenever it
installs the terminal-zone keymap, so buffer-local values apply only to
this session and leave the shared keymaps untouched."
  (let ((session-map (ai-code-backends-infra--session-keymap)))
    (dolist (variable ai-code-backends-infra-mistty--terminal-keymap-variables)
      (when (and (boundp variable) (keymapp (symbol-value variable)))
        (set (make-local-variable variable)
             (ai-code-backends-infra-mistty--overlay-override-map
              (symbol-value variable) session-map))))))

(defun ai-code-backends-infra-mistty-create-session
    (buffer-name working-dir command env-vars)
  "Create MisTTY BUFFER-NAME in WORKING-DIR with COMMAND and ENV-VARS.
COMMAND is an argv list.  Require Alacritty rather than silently falling
back to eterm, whose process belongs to a separate internal buffer."
  (let* ((working-dir (file-name-as-directory (expand-file-name working-dir)))
         (buffer (get-buffer-create buffer-name))
         (process-environment (append env-vars process-environment)))
    (with-current-buffer buffer
      (setq-local default-directory working-dir)
      (mistty-mode)
      (setq-local default-directory working-dir)
      (setq-local mistty-terminal-type 'alacritty)
      (setq-local mistty-at-end nil)
      (setq-local ai-code-backends-infra--session-terminal-backend 'mistty)
      (ai-code-backends-infra--set-session-directory buffer working-dir)
      (ai-code-backends-infra--reset-program-status-state)
      (ai-code-backends-infra-mistty--install-session-keymaps)
      (mistty-exec command)
      (let ((proc mistty-proc))
        (unless (and (processp proc) (eq proc (get-buffer-process buffer)))
          (when (processp proc) (delete-process proc))
          (user-error "MisTTY did not create an Alacritty work-buffer process"))
        (setq-local ai-code-editor-viewport-source-cursor-function #'mistty-cursor)
        (ai-code-backends-infra--configure-session-input-shortcuts)
        (ai-code-backends-infra--install-navigation-cursor-sync)
        (process-put proc 'ai-code-backends-infra--mistty-sentinel
                     (process-sentinel proc))
        (let ((original (process-filter proc)))
          (set-process-filter
           proc (lambda (process output)
                  (ai-code-backends-infra-mistty--filter
                   buffer original process output))))
        (cons buffer proc)))))

(provide 'ai-code-backends-infra-mistty)
;;; ai-code-backends-infra-mistty.el ends here
