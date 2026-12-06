;;; test_ai-code-backends-infra-mistty.el --- MisTTY adapter tests -*- lexical-binding: t; -*-

;; Author: AI Agent
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Test the optional MisTTY adapter without requiring its native module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ai-code-backends-infra)

(defvar mistty-proc)
(defvar mistty-sync-marker)
(defvar mistty--changesets)
(defvar mistty-bracketed-paste)
(defvar mistty-prompt-map)
(defvar mistty-special-prompt-map)
(defvar mistty-fullscreen-mode-map)
(defvar evil-local-mode)
(defvar evil-state)
(defvar evil-toggle-key)
(defvar test-ai-code-mistty--evil-normal-active nil)
(defvar test-ai-code-mistty--evil-insert-active nil)
(defvar test-ai-code-mistty--evil-emacs-active nil)

(defmacro test-ai-code-mistty--with-live-session (&rest body)
  "Run BODY with an idle live MisTTY session and no real PTY writes."
  (declare (indent 0))
  `(with-temp-buffer
     (let ((mistty-proc 'proc)
           (mistty--changesets nil))
       (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                 ((symbol-function 'mistty-long-running-command-p) #'ignore)
                 ((symbol-function 'process-send-string)
                  (lambda (&rest _) (ert-fail "Bypassed mistty-send-string"))))
         ,@body))))

(ert-deftest test-ai-code-mistty--send-and-paste ()
  (test-ai-code-mistty--with-live-session
    (let ((mistty-bracketed-paste t)
          sent)
      (cl-letf (((symbol-function 'mistty-send-string)
                 (lambda (str) (push str sent))))
        (ai-code-backends-infra-mistty-send-string "hello")
        (ai-code-backends-infra-mistty-send-string "a\nb" t)
        (should (equal (nreverse sent)
                       '("hello" "\e[200~a\nb\e[201~")))))))

(ert-deftest test-ai-code-mistty--reject-pending-edit ()
  (test-ai-code-mistty--with-live-session
    (let ((mistty--changesets '(pending)))
      (cl-letf (((symbol-function 'mistty-send-string)
                 (lambda (&rest _) (ert-fail "Unexpected write"))))
        (should-error (ai-code-backends-infra-mistty-send-string "hello")
                      :type 'user-error)))))

(ert-deftest test-ai-code-mistty--reject-long-running-command ()
  (test-ai-code-mistty--with-live-session
    (cl-letf (((symbol-function 'mistty-long-running-command-p) (lambda () t))
              ((symbol-function 'mistty-send-string)
               (lambda (&rest _) (ert-fail "Unexpected write"))))
      (should-error (ai-code-backends-infra-mistty-send-string "hello")
                    :type 'user-error))))

(ert-deftest test-ai-code-mistty--reject-dead-process ()
  (test-ai-code-mistty--with-live-session
    (cl-letf (((symbol-function 'process-live-p) #'ignore)
              ((symbol-function 'mistty-send-string)
               (lambda (&rest _) (ert-fail "Unexpected write"))))
      (should-error (ai-code-backends-infra-mistty-send-string "hello")
                    :type 'user-error))))

(ert-deftest test-ai-code-mistty--reject-unsafe-paste ()
  (with-temp-buffer
    (let ((mistty-bracketed-paste nil))
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (&rest _) (ert-fail "Unexpected write"))))
        (should-error (ai-code-backends-infra-mistty-send-string "a\nb" t)
                      :type 'user-error)))))

(ert-deftest test-ai-code-mistty--translated-keys ()
  (let (keys writes)
    (cl-letf (((symbol-function 'mistty-translate-key)
               (lambda (key &rest _) (push key keys) "translated"))
              ((symbol-function 'ai-code-backends-infra-mistty--write)
               (lambda (str) (push str writes))))
      (ai-code-backends-infra-mistty-send-return)
      (ai-code-backends-infra-mistty-send-escape)
      (ai-code-backends-infra-mistty-send-backspace)
      (should (equal (nreverse keys)
                     (mapcar #'kbd '("<return>" "<escape>" "<backspace>"))))
      (should (equal writes '("translated" "translated" "translated"))))))

(ert-deftest test-ai-code-mistty--raw-output-keeps-alternate-screen ()
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (output "\e[?1049hhello")
          events)
      (cl-letf (((symbol-function 'ai-code-editor-viewport-filter-output)
                 (lambda (_proc text) text))
                ((symbol-function 'ai-code-backends-infra--note-program-status-output)
                 (lambda (_proc text) (push (list 'status text) events)))
                ((symbol-function 'ai-code-backends-infra--output-meaningful-p)
                 (lambda (_) t))
                ((symbol-function 'ai-code-backends-infra--note-meaningful-output)
                 (lambda () (push 'meaningful events)))
                ((symbol-function 'ai-code-session-link--schedule-linkify-recent-output)
                 (lambda (buf text &optional _delay)
                   (push (list 'linkify buf text) events))))
        (ai-code-backends-infra-mistty--filter
         buffer (lambda (_proc text) (push (list 'render text) events))
         'proc output)
        (should (equal (nreverse events)
                       (list (list 'status output)
                             (list 'render output)
                             'meaningful
                             (list 'linkify buffer output))))))))

(defun test-ai-code-mistty--prompt-start ()
  "Insert scrollback and prompt lines; return the prompt start."
  (insert "scroll\nprompt")
  (save-excursion
    (goto-char (point-min))
    (forward-line 1)
    (point)))

(defun test-ai-code-mistty--install-terminal-map (overlay &rest map-vars)
  "Install buffer-local MAP-VARS on OVERLAY as MisTTY does."
  (let ((maps (mapcar #'symbol-value map-vars)))
    (overlay-put overlay 'keymap
                 (if (cdr maps) (make-composed-keymap maps) (car maps)))))

(ert-deftest test-ai-code-mistty--terminal-keymaps-preserve-session-shortcuts ()
  (with-temp-buffer
    (let* ((prompt-start (test-ai-code-mistty--prompt-start))
           (mistty-sync-marker (copy-marker prompt-start))
           (overlay (make-overlay prompt-start (point-max)))
           (ai-code-backends-infra--session-terminal-backend 'mistty)
           (prompt-map (make-sparse-keymap))
           (fullscreen-map (make-sparse-keymap)))
      (define-key prompt-map (kbd "S-<return>") 'mistty-newline)
      (dolist (key '("@" "#" "S-<return>" "C-<return>" "C-<escape>"))
        (define-key fullscreen-map (kbd key) 'mistty-send-key))
      (setq-local mistty-prompt-map prompt-map)
      (setq-local mistty-special-prompt-map (make-sparse-keymap))
      (setq-local mistty-fullscreen-mode-map fullscreen-map)
      ;; Production order: layer keymaps before session shortcuts exist.
      (ai-code-backends-infra-mistty--install-session-keymaps)
      (ai-code-backends-infra--configure-session-buffer
       (current-buffer) 'test-escape-fn "\e\r")
      (define-key (ai-code-backends-infra--session-keymap) (kbd "@")
                  '(menu-item "" test-at-fn
                              :filter ai-code-backends-infra--live-input-binding))
      (goto-char prompt-start)
      ;; Shared MisTTY keymaps are never mutated.
      (should-not (lookup-key prompt-map (kbd "<up>")))
      (should (eq (lookup-key fullscreen-map (kbd "@")) 'mistty-send-key))
      ;; Prompt map shadows S-<return>, not @.
      (test-ai-code-mistty--install-terminal-map overlay 'mistty-prompt-map)
      (should (eq (key-binding (kbd "S-<return>"))
                  #'ai-code-backends-infra--terminal-send-multiline-input))
      (should (eq (key-binding (kbd "@")) 'test-at-fn))
      ;; Unshadowed @ stays out of the terminal map so emulation maps (e.g. Evil) win.
      (should-not (lookup-key mistty-prompt-map (kbd "@")))
      ;; Clearing multiline sequence lets S-<return> fall back to MisTTY.
      (ai-code-backends-infra--configure-multiline-input nil)
      (should (eq (key-binding (kbd "S-<return>")) 'mistty-newline))
      ;; Fullscreen map shadows all five shortcuts; lifting restores them in live area.
      (ai-code-backends-infra--configure-multiline-input "\e\r")
      (test-ai-code-mistty--install-terminal-map
       overlay 'mistty-fullscreen-mode-map 'mistty-prompt-map)
      (should (eq (key-binding (kbd "@")) 'test-at-fn))
      (should (eq (key-binding (kbd "S-<return>"))
                  #'ai-code-backends-infra--terminal-send-multiline-input))
      (should (eq (key-binding (kbd "C-<return>"))
                  #'ai-code-backends-infra--terminal-send-multiline-input))
      (should (eq (key-binding (kbd "C-<escape>")) 'test-escape-fn))
      ;; In read-only navigation mode, @ yields back to the MisTTY keymap.
      (let ((buffer-read-only t))
        (should (eq (key-binding (kbd "@")) 'mistty-send-key)))
      (let* ((evil-local-mode t)
             (evil-toggle-key "C-<return>")
             (evil-map (make-sparse-keymap))
             (test-ai-code-mistty--evil-insert-active t)
             (emulation-mode-map-alists
              (list (list (cons 'test-ai-code-mistty--evil-insert-active evil-map)))))
        (define-key evil-map (kbd evil-toggle-key) 'test-evil-toggle)
        (dolist (evil-state '(insert emacs))
          (ai-code-backends-infra-mistty--sync-evil-keymaps)
          (should (eq (key-binding (kbd "C-<return>")) 'test-evil-toggle))
          (should (eq (key-binding (kbd "S-<return>"))
                      #'ai-code-backends-infra--terminal-send-multiline-input)))
        (let ((evil-state 'insert)
              (evil-toggle-key "C-<escape> z"))
          (define-key evil-map (kbd evil-toggle-key) 'test-evil-toggle)
          (should (eq (key-binding (kbd "C-<escape> z")) 'test-evil-toggle)))))))

(ert-deftest test-ai-code-mistty--terminal-keymaps-forward-arrow-keys ()
  (with-temp-buffer
    (let* ((prompt-start (test-ai-code-mistty--prompt-start))
           (mistty-sync-marker (copy-marker prompt-start))
           (overlay (make-overlay prompt-start (point-max)))
           (ai-code-backends-infra--session-terminal-backend 'mistty)
           (ai-code-backends-infra-mistty-forward-arrow-keys t)
           (special-map (make-sparse-keymap)))
      (define-key special-map (kbd "<up>") 'mistty-send-last-key)
      (setq-local mistty-prompt-map (make-sparse-keymap))
      (setq-local mistty-special-prompt-map special-map)
      (setq-local mistty-fullscreen-mode-map (make-sparse-keymap))
      (ai-code-backends-infra-mistty--install-session-keymaps)
      ;; Special prompts (e.g. backward i-search) are left to MisTTY.
      (should (eq mistty-special-prompt-map special-map))
      (cl-letf (((symbol-function 'mistty-send-key) (lambda (&rest _) nil))
                ((symbol-function 'mistty-long-running-command-p) #'ignore))
        (test-ai-code-mistty--install-terminal-map overlay 'mistty-prompt-map)
        ;; Live terminal area forwards all four arrow keys to MisTTY.
        (goto-char prompt-start)
        (dolist (key '("<up>" "<down>" "<left>" "<right>"))
          (should (eq (key-binding (kbd key)) 'mistty-send-key)))
        ;; Scrollback area keeps normal Emacs movement.
        (goto-char (point-min))
        (should (eq (key-binding (kbd "<up>")) #'previous-line))
        (should (eq (key-binding (kbd "<down>")) #'next-line))
        ;; Opting out, read-only mode, or long-running inhibit restores Emacs movement.
        (goto-char prompt-start)
        (let ((ai-code-backends-infra-mistty-forward-arrow-keys nil))
          (should (eq (key-binding (kbd "<down>")) #'next-line)))
        (let ((buffer-read-only t))
          (should (eq (key-binding (kbd "<down>")) #'next-line)))
        (cl-letf (((symbol-function 'mistty-long-running-command-p)
                   (lambda () t)))
          (should (eq (key-binding (kbd "<down>")) #'next-line)))
        (let* ((evil-local-mode t)
               (evil-toggle-key "<up>")
               (evil-map (make-sparse-keymap))
               (test-ai-code-mistty--evil-insert-active t)
               (emulation-mode-map-alists
                (list (list (cons 'test-ai-code-mistty--evil-insert-active evil-map)))))
          (define-key evil-map (kbd evil-toggle-key) 'test-evil-toggle)
          (dolist (evil-state '(insert emacs))
            (ai-code-backends-infra-mistty--sync-evil-keymaps)
            (should (eq (key-binding (kbd "<up>")) 'test-evil-toggle))
            (should (eq (key-binding (kbd "<down>")) 'mistty-send-key))))
        ;; Existing MisTTY arrow bindings (e.g. special-prompt-map) are kept.
        (test-ai-code-mistty--install-terminal-map
         overlay 'mistty-special-prompt-map 'mistty-prompt-map)
        (should (eq (key-binding (kbd "<up>")) 'mistty-send-last-key))))))

(ert-deftest test-ai-code-mistty--terminal-keymaps-preserve-shared-prefixes ()
  (with-temp-buffer
    (let* ((prompt-start (test-ai-code-mistty--prompt-start))
           (overlay (make-overlay prompt-start (point-max)))
           (higher (make-sparse-keymap))
           (lower (make-sparse-keymap))
           (evil-local-mode nil)
           (evil-state nil))
      (define-key higher (kbd "C-] x") #'beginning-of-line)
      (define-key lower (kbd "C-] x") #'forward-char)
      (define-key lower (kbd "C-] y") #'end-of-line)
      (setq-local mistty-fullscreen-mode-map
                  (make-composed-keymap (list higher lower)))
      (ai-code-backends-infra-mistty--install-session-keymaps)
      (test-ai-code-mistty--install-terminal-map overlay 'mistty-fullscreen-mode-map)
      (goto-char prompt-start)
      (should (eq (key-binding (kbd "C-] x")) #'beginning-of-line))
      (should (eq (key-binding (kbd "C-] y")) #'end-of-line))
      (setq evil-local-mode t
            evil-state 'insert)
      (ai-code-backends-infra-mistty--sync-evil-keymaps)
      (should (eq (key-binding (kbd "C-] x")) #'beginning-of-line))
      (should (eq (key-binding (kbd "C-] y")) #'end-of-line)))))

(ert-deftest test-ai-code-mistty--terminal-keymaps-see-live-rebindings ()
  (with-temp-buffer
    (let* ((prompt-start (test-ai-code-mistty--prompt-start))
           (overlay (make-overlay prompt-start (point-max)))
           (fullscreen-map (make-sparse-keymap))
           (evil-local-mode nil)
           (evil-state nil))
      (define-key fullscreen-map "j" 'mistty-send-key)
      (setq-local mistty-fullscreen-mode-map fullscreen-map)
      (ai-code-backends-infra-mistty--install-session-keymaps)
      (test-ai-code-mistty--install-terminal-map overlay 'mistty-fullscreen-mode-map)
      (goto-char prompt-start)
      (should (eq (key-binding "j") 'mistty-send-key))
      (define-key fullscreen-map "j" #'beginning-of-line)
      (define-key fullscreen-map [f9] #'end-of-line)
      (should (eq (key-binding "j") #'beginning-of-line))
      (should (eq (key-binding [f9]) #'end-of-line))
      (setq evil-local-mode t
            evil-state 'normal)
      (ai-code-backends-infra-mistty--sync-evil-keymaps)
      (should-not (eq (key-binding [f9]) #'end-of-line))
      (setq evil-state 'insert)
      (ai-code-backends-infra-mistty--sync-evil-keymaps)
      (should (eq (key-binding "j") #'beginning-of-line))
      (should (eq (key-binding [f9]) #'end-of-line))
      (define-key fullscreen-map "j" nil)
      (should (eq (key-binding "j") #'self-insert-command)))))

(ert-deftest test-ai-code-mistty--evil-states-in-fullscreen-and-prompt-maps ()
  (with-temp-buffer
    (let* ((prompt-start (test-ai-code-mistty--prompt-start))
           (mistty-sync-marker (copy-marker prompt-start))
           (overlay (make-overlay prompt-start (point-max)))
           (ai-code-backends-infra--session-terminal-backend 'mistty)
           (ai-code-backends-infra-mistty-forward-arrow-keys t)
           (prompt-map (make-sparse-keymap))
           (fullscreen-map (make-sparse-keymap))
           (esc-map (make-sparse-keymap))
           (evil-normal-map (make-sparse-keymap))
           (evil-insert-map (make-sparse-keymap))
           (evil-emacs-map (make-sparse-keymap))
           (evil-local-mode nil)
           (evil-state nil)
           (evil-toggle-key "C-z")
           (test-ai-code-mistty--evil-normal-active nil)
           (test-ai-code-mistty--evil-insert-active nil)
           (test-ai-code-mistty--evil-emacs-active nil)
           (emulation-mode-map-alists
            (list (list (cons 'test-ai-code-mistty--evil-normal-active evil-normal-map)
                        (cons 'test-ai-code-mistty--evil-insert-active evil-insert-map)
                        (cons 'test-ai-code-mistty--evil-emacs-active evil-emacs-map)))))
      ;; Populate simulated MisTTY prompt and fullscreen maps.
      (define-key prompt-map (kbd "RET") 'mistty-send-command)
      (define-key prompt-map (kbd "C-d") 'mistty-delete-char)
      (define-key prompt-map (kbd "S-<return>") 'mistty-newline)
      (define-key prompt-map [remap self-insert-command] 'mistty-self-insert)
      (define-key esc-map "a" 'mistty-send-key)
      (define-key fullscreen-map (kbd "ESC") esc-map)
      (define-key fullscreen-map (kbd "C-q") '(keymap (t . mistty-send-last-key)))
      (define-key fullscreen-map (kbd "C-c C-j") 'mistty-toggle)
      (dolist (key '("j" "k" "i" "@" "#" "Z" "SPC" "RET" "C-d" "C-z"
                     "<escape>" "<up>" "<down>"
                     "S-<return>" "C-<return>" "C-<escape>"))
        (define-key fullscreen-map (kbd key) 'mistty-send-key))
      ;; Populate simulated Evil emulation keymaps.
      (define-key evil-normal-map "j" 'test-evil-next-line)
      (define-key evil-normal-map "i" 'test-evil-insert)
      (define-key evil-normal-map "@" 'test-evil-macro)
      (define-key evil-normal-map "Z" 'test-evil-dashboard)
      (define-key evil-normal-map (kbd "RET") 'test-evil-ret)
      (define-key evil-normal-map (kbd "C-d") 'test-evil-scroll-down)
      (define-key evil-normal-map (kbd "C-z") 'test-evil-emacs-state)
      (define-key evil-normal-map (kbd "<escape>") 'test-evil-force-normal)
      (define-key evil-normal-map (kbd "<up>") 'test-evil-previous-line)
      (define-key evil-insert-map (kbd "<escape>") 'test-evil-normal-state)
      (define-key evil-insert-map (kbd "C-z") 'test-evil-emacs-state)
      (define-key evil-emacs-map (kbd "C-z") 'test-evil-exit-emacs-state)
      (setq-local mistty-prompt-map prompt-map)
      (setq-local mistty-fullscreen-mode-map fullscreen-map)
      (ai-code-backends-infra-mistty--install-session-keymaps)
      (ai-code-backends-infra--configure-session-buffer
       (current-buffer) 'test-escape-fn "\e\r")
      (define-key (ai-code-backends-infra--session-keymap) (kbd "@")
                  '(menu-item "" test-at-fn
                              :filter ai-code-backends-infra--live-input-binding))
      (goto-char prompt-start)
      (cl-letf (((symbol-function 'mistty-send-key) (lambda (&rest _) nil))
                ((symbol-function 'mistty-long-running-command-p) #'ignore))
        ;; Fullscreen map without Evil: all terminal keys go to MisTTY.
        (test-ai-code-mistty--install-terminal-map
         overlay 'mistty-fullscreen-mode-map 'mistty-prompt-map)
        (should (eq (key-binding (kbd "j")) 'mistty-send-key))
        (should (eq (key-binding (kbd "<escape>")) 'mistty-send-key))
        (should (eq (key-binding (kbd "C-z")) 'mistty-send-key))
        (should (eq (key-binding (kbd "@")) 'test-at-fn))
        ;; Shared fullscreen map is never mutated.
        (should (eq (lookup-key fullscreen-map (kbd "j")) 'mistty-send-key))
        ;; Fullscreen map in Evil normal/visual/operator states: Evil wins.
        (setq evil-local-mode t
              test-ai-code-mistty--evil-normal-active t
              test-ai-code-mistty--evil-insert-active nil
              test-ai-code-mistty--evil-emacs-active nil)
        (dolist (state '(normal visual motion operator))
          (setq evil-state state)
          (ai-code-backends-infra-mistty--sync-evil-keymaps)
          (should (eq (key-binding (kbd "j")) 'test-evil-next-line))
          (should (eq (key-binding (kbd "i")) 'test-evil-insert))
          (should (eq (key-binding (kbd "@")) 'test-evil-macro))
          (should (eq (key-binding (kbd "Z")) 'test-evil-dashboard))
          (should (eq (key-binding (kbd "RET")) 'test-evil-ret))
          (should (eq (key-binding (kbd "C-d")) 'test-evil-scroll-down))
          (should (eq (key-binding (kbd "<escape>")) 'test-evil-force-normal))
          (should (eq (key-binding (kbd "<up>")) 'test-evil-previous-line))
          (should (eq (key-binding (kbd "C-c C-j")) 'mistty-toggle)))
        ;; Fullscreen map in Evil insert state: terminal keys and session
        ;; shortcuts work, while <escape> and C-z yield to Evil.
        (setq evil-state 'insert
              test-ai-code-mistty--evil-normal-active nil
              test-ai-code-mistty--evil-insert-active t)
        (ai-code-backends-infra-mistty--sync-evil-keymaps)
        (should (eq (key-binding (kbd "j")) 'mistty-send-key))
        (should (eq (key-binding (kbd "ESC a")) 'mistty-send-key))
        (should (eq (key-binding (kbd "C-q a") t) 'mistty-send-last-key))
        (should (eq (key-binding (kbd "@")) 'test-at-fn))
        (should (eq (key-binding (kbd "C-<escape>")) 'test-escape-fn))
        (should (eq (key-binding (kbd "<up>")) 'mistty-send-key))
        (should (eq (key-binding (kbd "<escape>")) 'test-evil-normal-state))
        (should (eq (key-binding (kbd "C-z")) 'test-evil-emacs-state))
        ;; Fullscreen map in Evil emacs state: <escape> goes to CLI, C-z exits.
        (setq evil-state 'emacs
              test-ai-code-mistty--evil-insert-active nil
              test-ai-code-mistty--evil-emacs-active t)
        (ai-code-backends-infra-mistty--sync-evil-keymaps)
        (should (eq (key-binding (kbd "j")) 'mistty-send-key))
        (should (eq (key-binding (kbd "<escape>")) 'mistty-send-key))
        (should (eq (key-binding (kbd "C-z")) 'test-evil-exit-emacs-state))
        ;; Prompt map in Evil normal state: prompt keys, arrows, and remap yield.
        (test-ai-code-mistty--install-terminal-map overlay 'mistty-prompt-map)
        (setq evil-state 'normal
              test-ai-code-mistty--evil-normal-active t
              test-ai-code-mistty--evil-emacs-active nil)
        (ai-code-backends-infra-mistty--sync-evil-keymaps)
        (should (eq (key-binding (kbd "RET")) 'test-evil-ret))
        (should (eq (key-binding (kbd "C-d")) 'test-evil-scroll-down))
        (should (eq (key-binding (kbd "<up>")) 'test-evil-previous-line))
        (should (eq (key-binding "a") 'self-insert-command))
        ;; Prompt map in Evil insert state: prompt keys, arrows, and remap work.
        (setq evil-state 'insert
              test-ai-code-mistty--evil-normal-active nil
              test-ai-code-mistty--evil-insert-active t)
        (ai-code-backends-infra-mistty--sync-evil-keymaps)
        (should (eq (key-binding (kbd "RET")) 'mistty-send-command))
        (should (eq (key-binding (kbd "C-d")) 'mistty-delete-char))
        (should (eq (key-binding (kbd "<up>")) 'mistty-send-key))
        (should (eq (key-binding "a") 'mistty-self-insert))
        ;; Custom evil-toggle-key is respected.
        (let ((evil-toggle-key "C-q"))
          (test-ai-code-mistty--install-terminal-map
           overlay 'mistty-fullscreen-mode-map 'mistty-prompt-map)
          (define-key evil-insert-map (kbd "C-q") 'test-evil-custom-toggle)
          (should (eq (key-binding (kbd "C-q")) 'test-evil-custom-toggle))
          (should (eq (key-binding (kbd "C-z")) 'mistty-send-key)))))))

(ert-deftest test-ai-code-mistty--dispatch-is-buffer-local ()
  (with-temp-buffer
    (let ((ai-code-backends-infra-terminal-backend 'vterm)
          (ai-code-backends-infra--session-terminal-backend 'mistty))
      (cl-letf (((symbol-function 'ai-code-backends-infra-mistty-send-string)
                 (lambda (str &optional paste) (list str paste))))
        (should (equal (ai-code-backends-infra--terminal-send-string "hi" t)
                       '("hi" t)))))))

(ert-deftest test-ai-code-mistty--sentinel-preserves-upstream-cleanup ()
  (let (installed events (status 'stop))
    (cl-letf (((symbol-function 'process-get)
               (lambda (_proc property)
                 (when (eq property 'ai-code-backends-infra--mistty-sentinel)
                   (lambda (&rest _) (push 'mistty events)))))
              ((symbol-function 'set-process-sentinel)
               (lambda (_proc fn) (setq installed fn)))
              ((symbol-function 'process-status) (lambda (_) status))
              ((symbol-function 'ai-code-backends-infra--cleanup-session)
               (lambda (&rest _) (push 'ai-code events)))
              ((symbol-function 'ai-code-backends-infra-ghostel-child-exit-event)
               (lambda (_proc event) event)))
      (ai-code-backends-infra--install-session-sentinel
       'proc "/tmp/" "*test*" (make-hash-table) "default" "codex"
       (lambda () (push 'cleanup events)))
      (funcall installed 'proc "stopped\n")
      (should-not events)
      (setq status 'exit)
      (funcall installed 'proc "finished\n")
      (should (equal (nreverse events) '(mistty ai-code cleanup))))))

(provide 'test-ai-code-backends-infra-mistty)
;;; test_ai-code-backends-infra-mistty.el ends here
