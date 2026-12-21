;;; ai-code-design.el --- Discuss and implement task designs -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Discuss a task design, then implement the agreed design as a separate
;; action.  Both commands use the existing Org context and Compose workflow.

;;; Code:

(require 'subr-x)
(require 'ai-code-verify)
(require 'ai-code-input)
(require 'ai-code-prompt-mode)
(require 'ai-code-utils)

(defconst ai-code-design--safety-rule
  (concat
   "\n\nDESIGN MODE BOUNDARIES (mandatory): This is a design discussion, "
   "not an implementation request. Do not change source code, tests, "
   "configuration, Git state, PR metadata, TODO states, or existing human "
   "notes. Do not run commands that mutate the repository. Inspect code "
   "and tests read-only as needed. Do not write any file during the "
   "initial discussion. You may save design documentation ONLY after "
   "the user explicitly approves the final design and its destination. "
   "An opt-in Org result-summary instruction permits an append-only design "
   "note at that point, not an automatic first-turn write. If no destination "
   "was approved, ask first. A separate design document and any link back "
   "to the task require explicit approval. Never implement the design "
   "in this workflow; use the separate Implement the design action.")
  "Non-implementation boundary appended after Compose edits.
This is an agent instruction, not an enforced filesystem permission.")

(defun ai-code-design--prompt (goal &optional omit-repo-context)
  "Build a discussion-first design prompt for GOAL and repository context.
When OMIT-REPO-CONTEXT is non-nil, do not attach automatic repository context."
  (let ((repo-context (unless omit-repo-context
                        (ai-code--format-repo-context-info))))
    (concat
     "Discuss a software design with me before any implementation.\n\n"
     "Task / selected context:\n" (string-trim goal) "\n\n"
     (when (and repo-context (not (string-blank-p repo-context)))
       (concat "Repository context:\n" repo-context "\n\n"))
     "Read the relevant existing code, tests, and original human-provided "
     "requirements, including referenced issues and discussions when "
     "accessible. Distinguish those sources from AI-generated summaries "
     "and assumptions; identify missing or conflicting evidence.\n\n"
     "Start with a concise understanding of the problem and a recommended "
     "minimal design. Explain trade-offs or alternatives only where they "
     "matter; favor reuse, compatibility, and small independently "
     "verifiable changes. Ask one important clarifying question at a "
     "time when a human decision is needed. Invite discussion; do not "
     "generate a lengthy design document or implementation roadmap "
     "without being asked.\n\n"
     "After we agree, propose a concise Org design note covering only "
     "useful fields: Problem, Constraints, Decision, Alternatives, "
     "Verification, Open Questions, and original Sources. Preserve "
     "raw reference links. Ask whether to save the agreed result in "
     "the current task section or, if warranted, a separate Org design "
     "document linked from the task. Reuse an optional Org summary "
     "writeback instruction if present, but do not write before "
     "explicit approval of the design. Implementation and verification "
     "remain separate actions.")))

(defun ai-code-design--read-context (prompt missing-message)
  "Read the selected region or Org section, falling back to PROMPT.
Return a cons cell (CONTEXT . OMIT-REPO-CONTEXT).  Signal a user error
with MISSING-MESSAGE if no context was supplied."
  (let* ((editor-context (save-restriction
                           (widen)
                           (ai-code-verify--requirement-context t)))
         (omit-repo-context (eq editor-context 'none))
         (context (if (stringp editor-context)
                      editor-context
                    (ai-code-read-string prompt ""))))
    (when (string-blank-p (or context ""))
      (user-error "%s" missing-message))
    (cons context omit-repo-context)))

;;;###autoload
(defun ai-code-design-solution ()
  "Discuss a design for the selected region or enclosing Org task.
Without either, ask for a design goal.  Always offer editable Compose;
do not change code.  The existing optional Org summary flow can save
an agreed design after explicit approval during the conversation."
  (interactive)
  (let* ((ai-code--org-summary-anchor nil)
         (ai-code--prompt-origin-command 'ai-code-design-solution)
         (result (ai-code-design--read-context
                  "Design goal: " "Select a task or region, or provide a design goal"))
         (goal (car result))
         (omit-repo-context (cdr result)))
    (ai-code-with-prompt-policy (:org-summary t
                                 :allow-providers '(ai-code--grill-me-suffix-provider))
      (ai-code--confirm-and-send
       "Edit design discussion prompt"
       (ai-code-design--prompt goal omit-repo-context)
       :constraints ai-code-design--safety-rule
       :force-compose t))))

;;;###autoload
(defun ai-code-implement-design ()
  "Implement an agreed design from the region or enclosing Org section.
Without either, ask for the design or a reference to it.  Edit the full
implementation prompt in Compose before sending it."
  (interactive)
  (let* ((ai-code--org-summary-anchor nil)
         (ai-code--prompt-origin-command 'ai-code-implement-design)
         (result (ai-code-design--read-context
                  "Approved design or link: "
                  "Select a design or task, or provide the approved design or a link"))
         (context (car result))
         (omit-repo-context (cdr result))
         (repo-context (unless omit-repo-context
                         (ai-code--format-repo-context-info))))
    (ai-code--confirm-and-send
     "Edit design implementation prompt"
     (concat
      "Implement the agreed design for the task below.\n\n"
      context "\n\n"
      (when (and repo-context (not (string-blank-p repo-context)))
        (concat repo-context "\n\n"))
      "Use the selected design text, the agreed decision in the Org section, "
      "or its linked design document. Resolve relative Org links from the "
      "task file's directory. If the design was agreed in this conversation, "
      "use that decision only when it clearly applies to this task. Read the "
      "original requirements and relevant code and tests before editing. "
      "If the agreed design is missing, ambiguous, or conflicts with the "
      "requirements, ask which decision to implement before editing.\n\n"
      "Make the smallest code and test changes that implement the agreed "
      "design. Preserve unrelated work, the design notes, and Org TODO states. "
      "Run relevant checks and report the changes and verification results.")
     :force-compose t)))

(provide 'ai-code-design)

;;; ai-code-design.el ends here
