;;; ai-code-backends-infra-mistty.el --- Experimental MisTTY terminal -*- lexical-binding: t; -*-

;; Author: AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Optional Alacritty-based MisTTY support.  Leave interactive editing
;; and rendering to MisTTY; reuse AI Code's session infrastructure.

;;; Code:

(require 'cl-lib)
(require 'ai-code-session-link)

(declare-function mistty-mode "mistty" ())
(declare-function mistty-exec "mistty" (program &rest args))
(declare-function mistty-alacritty-load "mistty-alacritty" (&optional noerror))
(declare-function mistty-cursor "mistty" ())
(declare-function mistty-long-running-command-p "mistty" ())
(declare-function mistty-add-user-map "mistty" (secondary-mode map))
(declare-function mistty-send-key "mistty-kbd" (&optional n key positional))
(declare-function mistty-send-string "mistty" (str &optional direct))
(declare-function mistty-translate-key "mistty-kbd" (key &optional n noerror))
(declare-function mistty-terminal-size-tracks-window "mistty" ())
(declare-function ai-code-backends-infra--configure-session-input-shortcuts "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--install-navigation-cursor-sync "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--session-keymap "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--show-buffer-in-side-window "ai-code-backends-infra" (buffer))
(declare-function ai-code-backends-infra--sync-terminal-cursor "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--set-session-directory "ai-code-backends-infra" (buffer directory))
(declare-function ai-code-backends-infra--reset-program-status-state "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--note-program-status-output "ai-code-backends-infra" (process output))
(declare-function ai-code-backends-infra--output-meaningful-p "ai-code-backends-infra" (output))
(declare-function ai-code-backends-infra--note-meaningful-output "ai-code-backends-infra" ())
(declare-function ai-code-backends-infra--send-string-with-paste "ai-code-backends-infra"
                  (string paste send-function paste-function paste-active-p backend-name))
(declare-function ai-code-editor-viewport-filter-output "ai-code-editor-viewport-transport" (process output))

(defvar mistty-terminal-type)
(defvar mistty-at-end)
(defvar mistty-sync-marker)
(defvar mistty-bracketed-paste)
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
        (kbd "M-<return>")
        (kbd "C-c '")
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

(defconst ai-code-backends-infra-mistty--user-map-modes
  '(((prompt running off) mistty-prompt-map)
    ((special-prompt) mistty-special-prompt-map mistty-prompt-map)
    ((full) mistty-fullscreen-mode-map mistty-prompt-map))
  "MisTTY secondary modes paired with the terminal keymaps they install.
Mirror the `:map' of each MisTTY secondary mode so its user map lifts only
the session shortcuts those keymaps shadow.  A `mistty-toggle-keymap'
override swaps keymaps without changing the secondary mode and is not
tracked.")

(defvar-local ai-code-backends-infra-mistty--evil-keymaps nil
  "List of (ALIAS ORIGINAL INPUT NAVIGATION) keymaps for this session.")

(defun ai-code-backends-infra-mistty--send-string-direct-p ()
  "Return non-nil when `mistty-send-string' supports the DIRECT argument."
  (and (fboundp 'mistty-send-string)
       (get 'mistty-error-busy 'error-conditions)
       (let ((max-args (cdr (func-arity #'mistty-send-string))))
         (or (eq max-args 'many)
             (and (integerp max-args) (>= max-args 2))))))

(defun ai-code-backends-infra-mistty-ensure-backend ()
  "Require MisTTY with the Alacritty module and its public input API."
  (unless (and (require 'mistty nil t)
               (fboundp 'mistty-exec)
               (fboundp 'mistty-add-user-map)
               (ai-code-backends-infra-mistty--send-string-direct-p)
               (fboundp 'mistty-long-running-command-p)
               (fboundp 'mistty-alacritty-load)
               (mistty-alacritty-load 'noerror))
    (user-error
     "Install current MisTTY (with mistty-add-user-map and direct mistty-send-string) and its Alacritty module (M-x mistty-install-dwim)")))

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
  "Send STRING to the live MisTTY PTY via direct `mistty-send-string'.
MisTTY still enqueues STRING in order when safe, and signals
`mistty-error-busy' instead of inserting into the work buffer when a
long-running command or active edit prevents sending."
  (unless (process-live-p (get-buffer-process (current-buffer)))
    (user-error "MisTTY session is no longer running"))
  (condition-case nil
      (mistty-send-string string t)
    (mistty-error-busy
     (user-error "MisTTY is synchronizing input; finish the edit and retry"))))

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
  "Return non-nil for the first EVENT of Evil's emacs-state toggle sequence."
  (let ((toggle-key (or (bound-and-true-p evil-toggle-key) "C-z")))
    (if (equal toggle-key "C-z")
        (eq event ?\C-z)
      (let ((keys (if (stringp toggle-key)
                      (ignore-errors (kbd toggle-key))
                    toggle-key)))
        (and (arrayp keys) (> (length keys) 0) (equal event (aref keys 0)))))))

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

(defun ai-code-backends-infra-mistty--sync-evil-keymaps (&rest _)
  "Select the terminal overlay keymaps for the current Evil state."
  (when ai-code-backends-infra-mistty--evil-keymaps
    (let ((navigating (ai-code-backends-infra-mistty--evil-navigation-state-p)))
      (pcase-dolist (`(,alias ,original ,input ,navigation)
                     ai-code-backends-infra-mistty--evil-keymaps)
        (fset alias (cond (navigating navigation)
                          ((bound-and-true-p evil-local-mode) input)
                          (t original)))))))

(with-eval-after-load 'evil-core
  (advice-add 'evil-normalize-keymaps :after
              #'ai-code-backends-infra-mistty--sync-evil-keymaps))

(defun ai-code-backends-infra-mistty--overlay-keymap-alias (overlay-map)
  "Return an alias for the version of OVERLAY-MAP active in this Evil state."
  (let ((alias (make-symbol "ai-code-mistty-overlay-map"))
        (input (make-sparse-keymap))
        (navigation (make-sparse-keymap))
        (events '(escape ?\C-z)))
    ;; Delegate lookups to the live keymap so Emacs combines prefix bindings.
    (map-keymap (lambda (event _)
                  (unless (or (memq event '(?\C-c remap t)) (consp event))
                    (cl-pushnew event events)))
                overlay-map)
    (dolist (event events)
      (let ((key (vector event))
            (event event))
        (define-key input key
                    `(menu-item "" nil :filter
                                ,(lambda (_)
                                   (unless (ai-code-backends-infra-mistty--evil-yield-event-p event)
                                     (lookup-key overlay-map key t)))))))
    ;; Leave the MisTTY controls available during Evil navigation.
    (define-key navigation (kbd "C-c")
                `(menu-item "" nil :filter
                            ,(lambda (_) (lookup-key overlay-map (kbd "C-c")))))
    (push (list alias overlay-map (make-composed-keymap input overlay-map) navigation)
          ai-code-backends-infra-mistty--evil-keymaps)
    ;; MisTTY retains the composed keymap as Evil changes states.  The alias
    ;; lets us switch its input layer without reinstalling the overlay.
    (fset alias overlay-map)
    alias))

(defun ai-code-backends-infra-mistty--forward-arrow-binding (command event)
  "Return COMMAND when MisTTY should forward the live arrow-key EVENT."
  (when (and ai-code-backends-infra-mistty-forward-arrow-keys
             (not (ai-code-backends-infra-mistty-navigation-mode-p))
             (not (ai-code-backends-infra-mistty--evil-yield-event-p event))
             (not (mistty-long-running-command-p))
             (fboundp command))
    command))

(defun ai-code-backends-infra-mistty--keymap-values (variables)
  "Return the keymap values of the bound keymap VARIABLES."
  (cl-remove-if-not #'keymapp
                    (mapcar (lambda (variable)
                              (and (boundp variable) (symbol-value variable)))
                            variables)))

(defun ai-code-backends-infra-mistty--bound-in-maps-p (maps key)
  "Return non-nil when KEY has a command binding in any keymap in MAPS."
  (cl-some (lambda (map)
             (let ((def (lookup-key map key)))
               (and def (not (integerp def)))))
           maps))

(defun ai-code-backends-infra-mistty--user-map (base-maps session-map)
  "Return a MisTTY user keymap layering SESSION-MAP over BASE-MAPS.
Lift only session shortcuts that BASE-MAPS shadow so unshadowed keys keep
`emulation-mode-map-alists' precedence.  A lifted key whose shortcut is
inactive or yields to Evil falls through to BASE-MAPS.  Forward arrows
that BASE-MAPS leave unbound when forwarding is enabled."
  (let ((user-map (make-sparse-keymap)))
    (dolist (key ai-code-backends-infra-mistty--overlay-lifted-keys)
      (when (ai-code-backends-infra-mistty--bound-in-maps-p base-maps key)
        (let ((event (aref key 0)))
          (define-key user-map key
                      `(menu-item "" nil :filter
                                  ,(lambda (_)
                                     (unless (ai-code-backends-infra-mistty--evil-yield-event-p event)
                                       (ai-code-backends-infra-mistty--resolve-binding
                                        (lookup-key session-map key)))))))))
    (dolist (key ai-code-backends-infra-mistty--overlay-arrow-keys)
      (unless (ai-code-backends-infra-mistty--bound-in-maps-p base-maps key)
        (let ((event (aref key 0)))
          (define-key user-map key
                      `(menu-item "" mistty-send-key :filter
                                  ,(lambda (command)
                                     (ai-code-backends-infra-mistty--forward-arrow-binding
                                      command event)))))))
    user-map))

(defun ai-code-backends-infra-mistty--install-session-keymaps ()
  "Install AI Code session keymaps for this MisTTY buffer.
Register shortcut lifts and arrow forwarding with `mistty-add-user-map'
for each secondary mode in `ai-code-backends-infra-mistty--user-map-modes'.
Also make MisTTY's prompt and fullscreen keymaps buffer-local
Evil-yielding aliases: user maps sit above MisTTY's keymaps and cannot
make their bindings fall through to `emulation-mode-map-alists'."
  (let ((session-map (ai-code-backends-infra--session-keymap)))
    (pcase-dolist (`(,modes . ,variables)
                   ai-code-backends-infra-mistty--user-map-modes)
      (let ((user-map (ai-code-backends-infra-mistty--user-map
                       (ai-code-backends-infra-mistty--keymap-values variables)
                       session-map)))
        (dolist (mode modes)
          (mistty-add-user-map mode user-map)))))
  (dolist (variable ai-code-backends-infra-mistty--terminal-keymap-variables)
    (when-let* ((map (car (ai-code-backends-infra-mistty--keymap-values
                           (list variable)))))
      (set (make-local-variable variable)
           (make-composed-keymap
            (ai-code-backends-infra-mistty--overlay-keymap-alias map)))))
  (ai-code-backends-infra-mistty--sync-evil-keymaps))

(defun ai-code-backends-infra-mistty--display-before-start (buffer)
  "Display BUFFER and return a function to undo its startup display.
Return nil when the window already showed BUFFER or has no restore data."
  (let ((visible-windows (get-buffer-window-list buffer nil t)))
    (when-let* ((window (ai-code-backends-infra--show-buffer-in-side-window buffer))
                ((not (memq window visible-windows)))
                (restore (window-parameter window 'quit-restore)))
      (lambda ()
        (when (and (window-live-p window)
                   (eq (window-buffer window) buffer)
                   (eq (window-parameter window 'quit-restore) restore))
          (save-selected-window
            (ignore-errors (quit-restore-window window 'bury))))))))

(defun ai-code-backends-infra-mistty-create-session
    (buffer-name working-dir command env-vars)
  "Create MisTTY BUFFER-NAME in WORKING-DIR with COMMAND and ENV-VARS.
COMMAND is an argv list.  Require Alacritty rather than silently falling
back to eterm, whose process belongs to a separate internal buffer."
  (let* ((working-dir (file-name-as-directory (expand-file-name working-dir)))
         (buffer (get-buffer-create buffer-name))
         (process-environment (append env-vars process-environment))
         restore-window
         success)
    (unwind-protect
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
          ;; Attach BUFFER to its target window before `mistty-exec' so
          ;; MisTTY starts the PTY with the final dimensions instead of
          ;; resizing after display.
          (setq restore-window
                (ai-code-backends-infra-mistty--display-before-start buffer))
          (mistty-exec command)
          (let ((proc (get-buffer-process buffer)))
            (unless (processp proc)
              (user-error "MisTTY did not create an Alacritty work-buffer process"))
            (setq-local ai-code-editor-viewport-source-cursor-function #'mistty-cursor)
            (ai-code-backends-infra--configure-session-input-shortcuts)
            (ai-code-backends-infra--install-navigation-cursor-sync)
            (process-put proc 'ai-code-backends-infra--mistty-sentinel
                         (process-sentinel proc))
            (when restore-window
              (process-put proc 'ai-code-backends-infra--restore-startup-window
                           restore-window))
            (let ((original (process-filter proc)))
              (set-process-filter
               proc (lambda (process output)
                      (ai-code-backends-infra-mistty--filter
                       buffer original process output))))
            (setq success t)
            (cons buffer proc)))
      (when (and restore-window (not success))
        (funcall restore-window)))))

(provide 'ai-code-backends-infra-mistty)
;;; ai-code-backends-infra-mistty.el ends here
