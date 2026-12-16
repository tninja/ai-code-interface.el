;;; ai-code-backends-infra-sgr.el --- Shared terminal SGR handling -*- lexical-binding: t; -*-

;; Author: Yoav Orot, Kang Tu, Silex, Steve Molitor, AI Agent, realazy (cxa)
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Normalize dim ANSI text for Ghostel and vterm.  Each backend keeps its
;; own foreground state between chunks of terminal output.

;;; Code:

(require 'cl-lib)

(defun ai-code-backends-infra--skip-sgr-color-params (codes)
  "Skip extended SGR color parameters from CODES."
  (pcase (car codes)
    ("5" (nthcdr 2 codes))
    ("2" (nthcdr 4 codes))
    (_ (cdr codes))))

(defun ai-code-backends-infra--sgr-code-number (code)
  "Return the SGR number for CODE, treating an empty parameter as reset."
  (string-to-number (if (string= code "") "0" code)))

(defun ai-code-backends-infra--sgr-effect (codes foreground-state)
  "Return the effect of SGR CODES starting from FOREGROUND-STATE.
The result lists dim, normal intensity, explicit foreground, foreground
reset, and the final foreground state."
  (let ((dim nil)
        (normal nil)
        (explicit-foreground nil)
        (foreground-reset nil)
        (remaining codes))
    (while remaining
      (let* ((code (pop remaining))
             (number (ai-code-backends-infra--sgr-code-number code)))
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
                (ai-code-backends-infra--skip-sgr-color-params
                 remaining)))
         ((= number 48)
          (setq remaining
                (ai-code-backends-infra--skip-sgr-color-params
                 remaining))))))
    (list dim normal explicit-foreground foreground-reset foreground-state)))

(defun ai-code-backends-infra--normalize-dim-sgr (output state)
  "Return (TEXT . NEW-STATE) for terminal OUTPUT starting in STATE.
STATE is nil for the default foreground, `explicit' for a color set
by the terminal application, or `injected' for gray added here.
Only restore the default color when ending an injected foreground."
  (let ((start 0) parts)
    (while (string-match "\e\\[\\([0-9;]*\\)m" output start)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (sequence (match-string 0 output))
             (params (match-string 1 output))
             (codes (if (string= params "") '("0") (split-string params ";"))))
        (push (substring output start beg) parts)
        (cl-destructuring-bind (dim normal explicit reset foreground)
            (ai-code-backends-infra--sgr-effect codes state)
          (cond
           ((and dim (null foreground))
            (setq state 'injected)
            (push (format "\e[%s;90m" params) parts))
           ((and normal (eq state 'injected) (not reset) (not explicit))
            (setq state nil)
            (push (format "\e[%s;39m" params) parts))
           (t
            (setq state foreground)
            (push sequence parts))))
        (setq start end)))
    (push (substring output start) parts)
    (cons (apply #'concat (nreverse parts)) state)))

(provide 'ai-code-backends-infra-sgr)
;;; ai-code-backends-infra-sgr.el ends here
