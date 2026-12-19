;;; ai-code-session-tab-line.el --- Show AI sessions in worktree tabs -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Show AI sessions in worktree tabs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tab-line)
(require 'ai-code-session-registry)
(require 'ai-code-session-dashboard)

(declare-function ai-code-session-attention--session-marker "ai-code-session-attention" (session))
(defvar ai-code-session-attention-mode)
(defvar ai-code-backends-infra--last-accessed-buffer)

(defcustom ai-code-session-tab-line-enabled t
  "Whether to show AI session tabs for the current branch/worktree.
Only groups of two or more registered live buffers get session tabs.
This does not affect the frame-level tab bar or ordinary editor tabs."
  :type 'boolean
  :group 'ai-code
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (fboundp 'ai-code-session-tab-line--sync)
           (ai-code-session-tab-line--sync))))

;;; Branch/worktree session tabs

(defvar-local ai-code-session-tab-line--saved-state nil
  "Tab-line settings saved before AI Code took ownership of this buffer.")

(defun ai-code-session-tab-line--buffers ()
  "Return live buffers in the current session's branch/worktree.
Return them in creation order, independent of prompt activity.
Do not query Git or refresh the dashboard during redisplay."
  (when-let* ((session (ai-code-session-get (current-buffer)))
              (workspace (ai-code-session-repo-root session)))
    (let ((branch (plist-get (ai-code-session-metadata session) :branch)))
      (mapcar
       #'ai-code-session-buffer
       (sort
        (cl-remove-if-not
         (lambda (candidate)
           (and (buffer-live-p (ai-code-session-buffer candidate))
                (ai-code-session--matches-workspace-p candidate workspace branch)))
         (hash-table-values ai-code-session--sessions))
        (lambda (left right)
          (let ((a (ai-code-session-created-at left))
                (b (ai-code-session-created-at right)))
            (if (time-equal-p a b)
                (string-version-lessp (ai-code-session-id left)
                                      (ai-code-session-id right))
              (time-less-p a b)))))))))

(defun ai-code-session-tab-line--name (buffer &optional _buffers)
  "Return the optional state badge and short session label for BUFFER."
  (if-let* ((session (ai-code-session-get buffer)))
      (let ((backend (ai-code-session-dashboard--backend-label
                      (ai-code-session-backend session)))
            (label (ai-code-session-label session)))
        (concat (when (and (bound-and-true-p ai-code-session-attention-mode)
                           (fboundp 'ai-code-session-attention--session-marker))
                  (concat (ai-code-session-attention--session-marker session) " "))
                backend
                (when label (concat ": " label))))
    (buffer-name buffer)))

(defun ai-code-session-tab-line--format (tab tabs)
  "Format TAB among TABS and restore its badge face over the native face."
  (let ((name (tab-line-tab-name-format-default tab tabs)))
    (when-let* ((face (get-text-property 0 'ai-code-badge-face name)))
      (add-face-text-property 0 1 face nil name))
    name))

(defun ai-code-session-tab-line--cache-key (tabs)
  "Return native cache key for TABS, including their current labels."
  (append (tab-line-cache-key-default tabs)
          (list (mapcar #'ai-code-session-tab-line--name tabs))))

(defun ai-code-session-tab-line--restore ()
  "Restore the current buffer's previous tab-line settings, if owned."
  (when ai-code-session-tab-line--saved-state
    (dolist (entry ai-code-session-tab-line--saved-state)
      (if (nth 1 entry)
          (set (make-local-variable (car entry)) (nth 2 entry))
        (kill-local-variable (car entry))))
    (setq ai-code-session-tab-line--saved-state nil)
    (force-mode-line-update)))

(defun ai-code-session-tab-line--enable ()
  "Set up native session tabs in the current buffer."
  (unless ai-code-session-tab-line--saved-state
    (setq ai-code-session-tab-line--saved-state
          (mapcar (lambda (symbol)
                    (list symbol (local-variable-p symbol) (symbol-value symbol)))
                  '(tab-line-mode tab-line-format tab-line-tabs-function
                    tab-line-tab-name-function tab-line-tab-name-format-function
                    tab-line-cache-key-function tab-line-new-button-show
                    tab-line-close-button-show tab-line-close-tab-function)))
    (setq-local tab-line-format nil)
    (tab-line-mode 1)
    (setq-local tab-line-tabs-function #'ai-code-session-tab-line--buffers
                tab-line-tab-name-function #'ai-code-session-tab-line--name
                tab-line-tab-name-format-function #'ai-code-session-tab-line--format
                tab-line-cache-key-function #'ai-code-session-tab-line--cache-key
                tab-line-new-button-show nil
                tab-line-close-button-show nil
                tab-line-close-tab-function #'ignore)))

(defun ai-code-session-tab-line--sync ()
  "Synchronize session tabs with the registry and branch metadata.
Preserve ordinary tab-line settings when the feature is not needed."
  (unless ai-code-session--in-refresh
    (dolist (session (hash-table-values ai-code-session--sessions))
      (when (buffer-live-p (ai-code-session-buffer session))
        (with-current-buffer (ai-code-session-buffer session)
          (if (and ai-code-session-tab-line-enabled
                   (cdr (ai-code-session-tab-line--buffers)))
              (ai-code-session-tab-line--enable)
            (ai-code-session-tab-line--restore)))))
    (force-mode-line-update t)))

(defun ai-code-session-tab-line--active-p (window)
  "Return non-nil if WINDOW displays AI Code session tabs."
  (and (window-live-p window)
       ai-code-session-tab-line-enabled
       (buffer-local-value 'tab-line-mode (window-buffer window))
       (buffer-local-value 'ai-code-session-tab-line--saved-state
                           (window-buffer window))))

(defun ai-code-session-tab-line--select (window buffer)
  "Switch WINDOW to BUFFER if it is still in the same session group.
Do not visit another frame tab, change the editor, or resize the layout."
  (with-selected-window window
    (when (and (memq buffer (ai-code-session-tab-line--buffers))
               (not (eq buffer (window-buffer window))))
      (ai-code-session-dashboard--replace-session-window window buffer)
      (when (boundp 'ai-code-backends-infra--last-accessed-buffer)
        (setq ai-code-backends-infra--last-accessed-buffer buffer))
      (force-mode-line-update t))))

(defun ai-code-session-tab-line--select-advice (original buffer &optional window)
  "Route native tab selection through the session window helper.
ORIGINAL handles BUFFER and WINDOW unchanged outside session tabs and
for buffers that are not AI sessions.  A stale tab for a session that
left this group is ignored by `ai-code-session-tab-line--select'."
  (let ((target (or window (selected-window))))
    (if (and (ai-code-session-tab-line--active-p target)
             (ai-code-session-get buffer))
        (ai-code-session-tab-line--select target buffer)
      (funcall original buffer window))))

(defun ai-code-session-tab-line--step (original direction args)
  "Handle native tab navigation in DIRECTION, or call ORIGINAL with ARGS.
Emacs 30 passes an optional numeric prefix after the event."
  (let* ((event (car args))
         (window (or (and (consp event) (posn-window (event-start event)))
                     (selected-window))))
    (if (not (ai-code-session-tab-line--active-p window))
        (apply original args)
      (with-selected-window window
        (let* ((buffers (ai-code-session-tab-line--buffers))
               (position (cl-position (current-buffer) buffers))
               (length (length buffers)))
          (when position
            (let* ((index (+ position (* direction (or (cadr args) 1))))
                   (target (if tab-line-switch-cycling
                               (mod index length)
                             (max 0 (min index (1- length))))))
              (ai-code-session-tab-line--select window (nth target buffers)))))))))

(defun ai-code-session-tab-line--previous-advice (original &rest args)
  "Use session-safe previous tab navigation, or call ORIGINAL with ARGS."
  (ai-code-session-tab-line--step original -1 args))

(defun ai-code-session-tab-line--next-advice (original &rest args)
  "Use session-safe next tab navigation, or call ORIGINAL with ARGS."
  (ai-code-session-tab-line--step original 1 args))

;; The native mouse and keyboard paths use switch-to-buffer, which can
;; reject a dedicated side window or obey user display actions.  Keep the
;; native UI and intercept only navigation from managed session tab lines.
(advice-add 'tab-line-select-tab-buffer :around
            #'ai-code-session-tab-line--select-advice)
(advice-add 'tab-line-switch-to-prev-tab :around
            #'ai-code-session-tab-line--previous-advice)
(advice-add 'tab-line-switch-to-next-tab :around
            #'ai-code-session-tab-line--next-advice)


(defun ai-code-session-tab-line--on-change (event data)
  "Update session tabs for registry EVENT with DATA."
  (when (and (memq event '(registered removed)) (buffer-live-p data))
    (with-current-buffer data (ai-code-session-tab-line--restore)))
  (when (or (not (eq event 'metadata)) (plist-member data :branch))
    (ai-code-session-tab-line--sync))
  (when (and (eq event 'metadata) (plist-member data :label))
    (force-mode-line-update t)))

(add-hook 'ai-code-session-changed-hook #'ai-code-session-tab-line--on-change)

(provide 'ai-code-session-tab-line)
;;; ai-code-session-tab-line.el ends here
