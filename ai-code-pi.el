;;; ai-code-pi.el --- Thin wrapper for Pi coding agent -*- lexical-binding: t; -*-

;; Author: realazy
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;;
;; Provide Pi coding agent integration by reusing
;; `ai-code-backends-infra'.  See https://pi.dev/.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'ai-code-backends)
(require 'ai-code-backends-infra)
(require 'ai-code-mcp-agent)

(declare-function ai-code--git-root "ai-code-utils" (&optional dir))

(defgroup ai-code-pi nil
  "Pi coding agent integration via `ai-code-backends-infra'."
  :group 'tools
  :prefix "ai-code-pi-")

(defcustom ai-code-pi-program "pi"
  "Path to the Pi coding agent executable."
  :type 'string
  :group 'ai-code-pi)

(defcustom ai-code-pi-program-switches nil
  "Command-line switches to pass to Pi on startup."
  :type '(repeat string)
  :group 'ai-code-pi)

(defcustom ai-code-pi-tui-mode 'regular
  "Pi TUI mode passed with --tui-mode on startup.
`regular' renders on the terminal's normal screen, so the transcript
becomes buffer scrollback that Emacs can scroll, search, and number.
`fullscreen' uses Pi's alternate-screen viewport: the session buffer then
holds only the visible screen, and history is reachable only through
Pi's own scrolling.  nil passes no flag and keeps Pi's configured mode.
An explicit --tui-mode in `ai-code-pi-program-switches' takes precedence."
  :type '(choice (const :tag "Regular (normal screen scrollback)" regular)
                 (const :tag "Fullscreen (alternate screen)" fullscreen)
                 (const :tag "Use Pi's setting" nil))
  :group 'ai-code-pi)

(defcustom ai-code-pi-multiline-input-sequence "\e[13;2u"
  "Terminal sequence Pi recognizes as Shift+Enter for multiline input.
The default uses the Kitty keyboard protocol sequence documented by Pi."
  :type 'string
  :group 'ai-code-pi)

(defcustom ai-code-pi-project-trust nil
  "Project-local trust flag passed to Pi on startup.
When nil, pass no trust flag so Pi uses its own saved trust decisions and
prompt.  `approve' passes `--approve' and `no-approve' passes
`--no-approve'.  An explicit `-a', `--approve', `-na', or `--no-approve' in
`ai-code-pi-program-switches' takes precedence."
  :type '(choice (const :tag "Use Pi's trust prompt/settings" nil)
                 (const :tag "Approve project resources (--approve)" approve)
                 (const :tag "Ignore project resources (--no-approve)"
                        no-approve))
  :group 'ai-code-pi)

(defun ai-code-pi--default-follow-up-sequence (&optional platform)
  "Return Pi's default follow-up key sequence for PLATFORM.
PLATFORM defaults to `system-type'.  Pi binds follow-up to Ctrl+Q on
Windows and WSL, and to Alt+Enter elsewhere."
  (let ((platform (or platform system-type)))
    (if (or (eq platform 'windows-nt)
            (and (eq platform 'gnu/linux)
                 (or (getenv "WSL_DISTRO_NAME") (getenv "WSL_INTEROP"))))
        "\x11"
      "\e[13;3u")))

(defcustom ai-code-pi-follow-up-sequence (ai-code-pi--default-follow-up-sequence)
  "Terminal sequence Pi recognizes as its follow-up key.
Pi binds follow-up to Alt+Enter, or Ctrl+Q on Windows and WSL; it submits
immediately when idle and queues a follow-up when streaming or compacting.
Update this if you rebind `app.message.followUp' in Pi's keybindings."
  :type 'string
  :group 'ai-code-pi)

(defcustom ai-code-pi-compose-sequence "\x07"
  "Terminal sequence Pi recognizes as Ctrl+G to open its external editor."
  :type 'string
  :group 'ai-code-pi)

(defcustom ai-code-pi-send-while-busy 'steer
  "How `ai-code-pi-send-command' submits prompts to Pi.
`steer' sends standard Return, which steers Pi immediately when busy.
`followup' sends `ai-code-pi-follow-up-sequence' (Alt+Enter), which submits
immediately when idle and queues a follow-up until the current turn finishes."
  :type '(choice (const :tag "Steer immediately with Return" steer)
                 (const :tag "Queue follow-up with Alt+Enter" followup))
  :group 'ai-code-pi)

(defcustom ai-code-pi-resume-style 'picker
  "How `ai-code-pi-resume' resumes when launching a new Pi session.
`picker' passes `--resume' to open Pi's interactive session picker.
`continue' passes `--continue' to immediately resume the latest session in
the working directory."
  :type '(choice (const :tag "Open session picker (--resume)" picker)
                 (const :tag "Continue latest session (--continue)" continue))
  :group 'ai-code-pi)

(defcustom ai-code-pi-focus-on-slash-command t
  "Whether interactive TUI slash commands focus the Pi session window.
When non-nil, `ai-code-pi-slash-command' displays and selects the target
Pi session window after sending a command that opens a TUI selector or
dialog (such as `/model', `/tree', `/mcp', or `/resume')."
  :type 'boolean
  :group 'ai-code-pi)

(defconst ai-code-pi--session-prefix "pi"
  "Session prefix used in Pi buffer names.")

(defconst ai-code-pi--slash-commands
  '("/model" "/thinking" "/scoped-models" "/tree" "/compact"
    "/mcp" "/reload" "/settings" "/login" "/logout"
    "/fork" "/clone" "/new" "/resume" "/name" "/session"
    "/copy" "/export" "/share" "/import" "/trust"
    "/hotkeys" "/changelog" "/debug" "/quit")
  "Common built-in Pi interactive slash commands offered for completion.")

(defconst ai-code-pi--always-interactive-slash-commands
  '("/tree" "/scoped-models" "/settings" "/resume" "/fork"
    "/hotkeys" "/changelog" "/trust" "/session")
  "Pi slash commands that always open a TUI view or picker.")

(defconst ai-code-pi--no-arg-interactive-slash-commands
  '("/model" "/thinking" "/mcp" "/login")
  "Pi slash commands that open a TUI picker only when invoked without args.")

(defconst ai-code-pi--skill-scan-max-depth 4
  "Maximum directory recursion depth when scanning Pi skill roots.")

(defconst ai-code-pi--default-skills-source
  "https://github.com/badlogic/pi-skills"
  "Default package or skill repository suggested by `ai-code-pi-install-skills'.")

(defvar ai-code-pi--processes (make-hash-table :test 'equal)
  "Hash table mapping Pi session keys to processes.")

(defun ai-code-pi--tui-mode-switch-p (switch)
  "Return non-nil when SWITCH selects Pi's TUI mode."
  (string-match-p "\\`--tui-mode\\(?:=\\|\\'\\)" switch))

(defun ai-code-pi--project-trust-switch-p (switch)
  "Return non-nil when SWITCH selects Pi's project trust mode."
  (member switch '("-a" "--approve" "-na" "--no-approve")))

(defun ai-code-pi--project-trust-switches (switches)
  "Return project-trust flag list to append to SWITCHES."
  (pcase ai-code-pi-project-trust
    ('nil nil)
    ('approve
     (unless (cl-some #'ai-code-pi--project-trust-switch-p switches)
       '("--approve")))
    ('no-approve
     (unless (cl-some #'ai-code-pi--project-trust-switch-p switches)
       '("--no-approve")))
    (_ (user-error "Unsupported `ai-code-pi-project-trust': %S"
                   ai-code-pi-project-trust))))

(defun ai-code-pi--startup-switches (switches)
  "Return SWITCHES with `ai-code-pi-tui-mode' and trust options applied.
SWITCHES that already select a TUI mode or project trust mode take
precedence over the corresponding option."
  (let ((with-tui
         (if (or (null ai-code-pi-tui-mode)
                 (cl-some #'ai-code-pi--tui-mode-switch-p switches))
             switches
           (append switches
                   (list "--tui-mode" (symbol-name ai-code-pi-tui-mode))))))
    (append with-tui (ai-code-pi--project-trust-switches with-tui))))

(defun ai-code-pi--submit-return-fn (mode)
  "Return the terminal submit function for Pi send MODE."
  (pcase mode
    ('steer #'ai-code-backends-infra--terminal-send-return)
    ('followup #'ai-code-pi-terminal-send-follow-up)
    (_ (user-error "Unsupported `ai-code-pi-send-while-busy': %S" mode))))

(defun ai-code-pi--paste-prompt-p (prompt)
  "Return non-nil when single-line PROMPT should be pasted into Pi.
Bracketed paste prevents Pi's inline `@' and `#' autocomplete menus from
intercepting Return, and prevents a trailing backslash from deferring
submission instead of sending the literal backslash.  Slash commands
starting with `/' are left unpasted."
  (let ((trimmed (string-trim-left prompt)))
    (and (not (string-prefix-p "/" trimmed))
         (not (null
               (or (string-match-p "\\(?:\\`\\|[[:space:]]\\)[@#]" prompt)
                   (string-suffix-p "\\" prompt)))))))

(defun ai-code-pi--viewport-submit ()
  "Submit restored Pi editor-viewport input per `ai-code-pi-send-while-busy'."
  (funcall (ai-code-pi--submit-return-fn ai-code-pi-send-while-busy)))

(defun ai-code-pi--configure-session-buffer (buffer _process _instance-name)
  "Configure Pi-specific keybindings and viewport submission in BUFFER."
  (with-current-buffer buffer
    (let ((map (ai-code-backends-infra--session-keymap)))
      (define-key map (kbd "M-<return>") #'ai-code-pi-terminal-send-follow-up)
      (define-key map (kbd "C-c '") #'ai-code-pi-compose))
    (setq-local ai-code-backends-infra--paste-prompt-function
                #'ai-code-pi--paste-prompt-p
                ai-code-editor-viewport--submit-function
                #'ai-code-pi--viewport-submit
                ai-code-editor-viewport--follow-up-submit-function
                #'ai-code-pi-terminal-send-follow-up)))

(defun ai-code-pi--session-buffer-p (buffer)
  "Return non-nil when BUFFER is a live Pi session buffer."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (equal ai-code-backends-infra--session-prefix
                ai-code-pi--session-prefix))))

(defun ai-code-pi--agent-directory ()
  "Return Pi's user configuration directory."
  (let ((override (getenv "PI_CODING_AGENT_DIR")))
    (expand-file-name
     (if (and override (not (string-empty-p override)))
         override
       "~/.pi/agent"))))

(defun ai-code-pi--local-working-directory ()
  "Return the current session working directory when local, or nil."
  (when-let* ((dir (ignore-errors
                     (ai-code-backends-infra--session-working-directory)))
              ((not (file-remote-p dir)))
              ((file-directory-p dir)))
    (file-name-as-directory (expand-file-name dir))))

(defun ai-code-pi--project-ancestor-directories (&optional working-dir)
  "Return local project ancestor directories from WORKING-DIR up to git root."
  (when-let* ((start (or working-dir (ai-code-pi--local-working-directory)))
              ((not (file-remote-p start)))
              ((file-directory-p start)))
    (let* ((current (file-name-as-directory (file-truename start)))
           (git-root (when (fboundp 'ai-code--git-root)
                       (ignore-errors (ai-code--git-root current))))
           (stop-dir (and git-root
                          (file-name-as-directory (file-truename git-root))))
           dirs)
      (if (not stop-dir)
          (list current)
        (while (and current
                    (string-prefix-p stop-dir current)
                    (not (member current dirs)))
          (push current dirs)
          (if (string= current stop-dir)
              (setq current nil)
            (let ((parent (file-name-directory (directory-file-name current))))
              (setq current (and parent
                                 (not (string= parent current))
                                 parent)))))
        (nreverse dirs)))))

(defun ai-code-pi--valid-skill-name-p (name)
  "Return non-nil when NAME is a valid Agent Skills command identifier."
  (and (stringp name)
       (<= (length name) 64)
       (string-match-p "\\`[a-z0-9]+\\(?:-[a-z0-9]+\\)*\\'" name)))

(defun ai-code-pi--skill-name-from-file (skill-file)
  "Extract the skill command name for SKILL-FILE, or nil when invalid."
  (let ((declared
         (condition-case nil
             (with-temp-buffer
               (insert-file-contents skill-file nil 0 2048)
               (goto-char (point-min))
               (when (looking-at "\\`---[ \t]*\r?\n")
                 (let ((header-start (match-end 0)))
                   (goto-char header-start)
                   (when (re-search-forward "^---[ \t]*$" nil t)
                     (let ((end (match-beginning 0)))
                       (goto-char header-start)
                       (when (re-search-forward
                              "^name:[ \t]*[\"']?\\([a-z0-9-]+\\)[\"']?[ \t]*$"
                              end t)
                         (match-string-no-properties 1)))))))
           (file-error nil)))
        (fallback
         (file-name-nondirectory
          (directory-file-name (file-name-directory skill-file)))))
    (cond
     ((ai-code-pi--valid-skill-name-p declared) declared)
     ((and (null declared) (ai-code-pi--valid-skill-name-p fallback)) fallback)
     (t nil))))

(defun ai-code-pi--collect-skills-in-dir (dir &optional depth)
  "Collect `/skill:<name>' commands recursively under DIR up to DEPTH."
  (let ((depth (or depth 0))
        commands)
    (when (and (<= depth ai-code-pi--skill-scan-max-depth)
               (file-directory-p dir)
               (file-readable-p dir))
      (let ((skill-file (expand-file-name "SKILL.md" dir)))
        (when (and (file-regular-p skill-file)
                   (file-readable-p skill-file))
          (when-let* ((name (ai-code-pi--skill-name-from-file skill-file)))
            (push (concat "/skill:" name) commands))))
      (when (< depth ai-code-pi--skill-scan-max-depth)
        (dolist (entry (ignore-errors
                         (directory-files dir t "\\`[^.]" t)))
          (let ((base (file-name-nondirectory entry)))
            (when (and (not (member base '("node_modules" ".git")))
                       (file-directory-p entry)
                       (not (file-symlink-p entry)))
              (setq commands
                    (nconc (nreverse
                            (ai-code-pi--collect-skills-in-dir
                             entry (1+ depth)))
                           commands)))))))
    (sort (delete-dups commands) #'string<)))

(defun ai-code-pi--collect-prompt-templates-in-dir (dir)
  "Collect direct `/<template>' commands from Markdown files in DIR."
  (when (and (file-directory-p dir) (file-readable-p dir))
    (let (commands)
      (dolist (file (ignore-errors
                      (directory-files dir t "\\`[^.].*\\.md\\'" t)))
        (when (file-regular-p file)
          (let ((name (file-name-sans-extension
                       (file-name-nondirectory file))))
            (when (and (not (string-empty-p name))
                       (not (string-match-p "[[:space:]/]" name)))
              (push (concat "/" name) commands)))))
      (sort (delete-dups commands) #'string<))))

(defun ai-code-pi--slash-command-candidates (&optional working-dir)
  "Return completion candidates for `ai-code-pi-slash-command'.
Combines built-in commands with locally discovered prompt templates and
skills for WORKING-DIR."
  (let* ((agent-dir (ai-code-pi--agent-directory))
         (ancestors (ai-code-pi--project-ancestor-directories working-dir))
         (prompt-dirs
          (append (list (expand-file-name "prompts" agent-dir))
                  (mapcar (lambda (dir)
                            (expand-file-name ".pi/prompts" dir))
                          ancestors)))
         (skill-roots
          (append (list (expand-file-name "skills" agent-dir)
                        (expand-file-name "~/.agents/skills"))
                  (cl-mapcan (lambda (dir)
                               (list (expand-file-name ".pi/skills" dir)
                                     (expand-file-name ".agents/skills" dir)))
                             ancestors))))
    (delete-dups
     (append (copy-sequence ai-code-pi--slash-commands)
             (cl-mapcan #'ai-code-pi--collect-prompt-templates-in-dir
                        prompt-dirs)
             (cl-mapcan #'ai-code-pi--collect-skills-in-dir
                        skill-roots)))))

(defun ai-code-pi--interactive-slash-command-p (command)
  "Return non-nil when normalized slash COMMAND opens an interactive TUI view."
  (let* ((parts (split-string (string-trim command) "[ \t]+" t))
         (head (car parts))
         (has-args (cdr parts)))
    (or (not (null (member head ai-code-pi--always-interactive-slash-commands)))
        (and (null has-args)
             (not (null
                   (member head
                           ai-code-pi--no-arg-interactive-slash-commands)))))))

(defun ai-code-pi--focus-session-buffer (buffer)
  "Display and focus live Pi session BUFFER."
  (when-let* (((buffer-live-p buffer))
              (window (or (get-buffer-window buffer)
                          (ai-code-backends-infra--display-buffer-in-side-window
                           buffer))))
    (select-window window)))

(defun ai-code-pi--live-project-sessions (&optional working-dir)
  "Return live Pi session buffers registered in `ai-code-pi--processes'.
WORKING-DIR overrides project directory lookup when non-nil."
  (when (> (hash-table-count ai-code-pi--processes) 0)
    (ai-code-backends-infra--cleanup-dead-processes ai-code-pi--processes)
    (when-let* (((> (hash-table-count ai-code-pi--processes) 0))
                (dir (or working-dir
                         (ai-code-backends-infra--session-working-directory)))
                (registered (hash-table-values ai-code-pi--processes)))
      (cl-remove-if-not
       (lambda (buffer)
         (let ((proc (get-buffer-process buffer)))
           (and proc (process-live-p proc) (memq proc registered))))
       (ai-code-backends-infra--find-session-buffers
        ai-code-pi--session-prefix
        dir)))))

;;;###autoload
(defun ai-code-pi-start (&optional arg)
  "Start Pi using `ai-code-backends-infra' logic.
With prefix ARG, prompt for CLI args using
`ai-code-pi-program-switches', plus the `ai-code-pi-tui-mode' and
`ai-code-pi-project-trust' flags, as the default input."
  (interactive "P")
  (ai-code-backends-infra--start-cli-session
   (list :program ai-code-pi-program
         :switches (ai-code-pi--startup-switches ai-code-pi-program-switches)
         :label "Pi"
         :process-table ai-code-pi--processes
         :session-prefix ai-code-pi--session-prefix
         :escape-function #'ai-code-pi-send-escape
         :multiline-input-sequence ai-code-pi-multiline-input-sequence
         :post-start-fn #'ai-code-pi--configure-session-buffer
         :prepare-launch
         (lambda (working-dir argv)
           (ai-code-mcp-agent-prepare-launch 'pi working-dir argv)))
   arg))

;;;###autoload
(defun ai-code-pi-switch-to-buffer (&optional force-prompt)
  "Switch to a Pi session buffer.
When FORCE-PROMPT is non-nil, prompt to select a session."
  (interactive "P")
  (ai-code-backends-infra--cli-switch-to-buffer
   "Pi" ai-code-pi--session-prefix force-prompt))

;;;###autoload
(defun ai-code-pi-send-command (line)
  "Send LINE to Pi according to `ai-code-pi-send-while-busy'.
When called interactively, prompt for the command."
  (interactive "sPi> ")
  (let ((ai-code-backends-infra--submit-return-function
         (ai-code-pi--submit-return-fn ai-code-pi-send-while-busy)))
    (ai-code-backends-infra--cli-send-command
     "Pi" ai-code-pi--session-prefix line)))

;;;###autoload
(defun ai-code-pi-send-escape ()
  "Send Escape to Pi to cancel its current operation."
  (interactive)
  (ai-code-backends-infra--terminal-send-escape))

(defun ai-code-pi--start-new-session-with-switches (extra-switches)
  "Prompt for a new Pi instance name and launch Pi with EXTRA-SWITCHES."
  (let* ((working-dir (ai-code-backends-infra--session-working-directory))
         (switches (ai-code-pi--startup-switches
                    (append ai-code-pi-program-switches extra-switches)))
         (resolved (ai-code-backends-infra--resolve-start-command
                    ai-code-pi-program switches nil "Pi"))
         (argv (ai-code-backends-infra--command-argv
                (or (plist-get resolved :argv)
                    (plist-get resolved :command))))
         (ai-code-backends-infra--launch-program ai-code-pi-program)
         (ai-code-backends-infra--launch-preparer
          (lambda (dir cmd-argv)
            (ai-code-mcp-agent-prepare-launch 'pi dir cmd-argv))))
    (ai-code-backends-infra--toggle-or-create-session
     working-dir
     nil
     ai-code-pi--processes
     argv
     #'ai-code-pi-send-escape
     nil
     nil
     ai-code-pi--session-prefix
     t
     nil
     ai-code-pi-multiline-input-sequence
     #'ai-code-pi--configure-session-buffer)))

;;;###autoload
(defun ai-code-pi-resume (&optional arg)
  "Resume a previous Pi session.
When ARG is nil and a Pi session is already running for this project:
  - without a selected session UUID, send `/resume' to that live session
    and focus its window instead of hiding or reusing it without resuming;
  - with a selected session UUID in the active region, prompt for a new
    instance name and open `--session UUID' alongside the running session.
Otherwise launch Pi using `--session UUID', `--continue' (when
`ai-code-pi-resume-style' is `continue'), or `--resume'."
  (interactive "P")
  (let* ((session-id (and (null arg)
                          (ai-code-backends-infra--selected-session-id)))
         (live-sessions (and (null arg)
                             (ai-code-pi--live-project-sessions))))
    (cond
     ((and live-sessions (null session-id))
      (ai-code-pi-slash-command "/resume"))
     ((and live-sessions session-id)
      (ai-code-pi--start-new-session-with-switches
       (list "--session" session-id)))
     (t
      (let* ((use-continue (and (null session-id)
                                (eq ai-code-pi-resume-style 'continue)))
             (resume-switches
              (cond
               (session-id (list "--session" session-id))
               (use-continue '("--continue"))
               (t '("--resume"))))
             (ai-code-pi-program-switches
              (append ai-code-pi-program-switches resume-switches)))
        (ai-code-pi-start arg)
        (unless (or session-id use-continue)
          (ai-code-backends-infra--cli-show-resume-picker
           ai-code-pi--session-prefix)))))))

;;;###autoload
(defun ai-code-pi-continue (&optional arg)
  "Continue the most recent Pi session in the current directory.
When ARG is nil and a Pi session is already running for this project,
switch to that session; otherwise launch Pi with `--continue'."
  (interactive "P")
  (if (and (null arg) (ai-code-pi--live-project-sessions))
      (ai-code-pi-switch-to-buffer)
    (let ((ai-code-pi-resume-style 'continue))
      (ai-code-pi-resume arg))))

;;;###autoload
(defun ai-code-pi-terminal-send-follow-up ()
  "Send `ai-code-pi-follow-up-sequence' to Pi in the current session buffer."
  (interactive)
  (when (fboundp 'ai-code-mcp-agent-touch-session)
    (ai-code-mcp-agent-touch-session (current-buffer)))
  (ai-code-backends-infra--terminal-send-string
   ai-code-pi-follow-up-sequence))

;;;###autoload
(defun ai-code-pi-send-follow-up (line)
  "Send LINE to Pi using `ai-code-pi-follow-up-sequence' (Alt+Enter).
Submits immediately when Pi is idle and queues a follow-up when busy."
  (interactive "sPi follow-up> ")
  (let ((ai-code-backends-infra--submit-return-function
         #'ai-code-pi-terminal-send-follow-up))
    (ai-code-backends-infra--cli-send-command
     "Pi" ai-code-pi--session-prefix line)))

;;;###autoload
(defun ai-code-pi-compose (&optional force-prompt)
  "Open Pi's external editor viewport for the active project session.
When FORCE-PROMPT is non-nil, prompt to select among multiple Pi sessions."
  (interactive "P")
  (let* ((source-buffer (current-buffer))
         (in-pi-session (ai-code-pi--session-buffer-p source-buffer))
         (working-dir (and (or force-prompt (not in-pi-session))
                           (ai-code-backends-infra--session-working-directory)))
         (buffer (if (and in-pi-session (not force-prompt))
                     source-buffer
                   (ai-code-backends-infra--resolve-session-buffer
                    nil
                    "No Pi session for this project"
                    ai-code-pi--session-prefix
                    working-dir
                    force-prompt
                    source-buffer))))
    (when working-dir
      (with-current-buffer buffer
        (ai-code-backends-infra--remember-session-buffer
         ai-code-pi--session-prefix working-dir buffer)))
    (unless (eq buffer source-buffer)
      (ai-code-mcp-agent-refresh-source-context buffer source-buffer))
    (ai-code-mcp-agent-touch-session buffer)
    (with-current-buffer buffer
      (ai-code-backends-infra--terminal-send-string
       ai-code-pi-compose-sequence))
    (setq ai-code-backends-infra--last-accessed-buffer buffer)))

;;;###autoload
(defun ai-code-pi-slash-command (command)
  "Send slash COMMAND to Pi using standard Return.
Completion includes built-in Pi commands plus locally discovered prompt
templates and `/skill:<name>' skills.  Leading `/' is added when omitted.
When `ai-code-pi-focus-on-slash-command' is non-nil and COMMAND opens an
interactive TUI picker or view, display and focus the Pi session window."
  (interactive
   (list (completing-read "Pi slash command: "
                          (ai-code-pi--slash-command-candidates)
                          nil nil "/")))
  (let* ((trimmed (string-trim (or command "")))
         (body (string-trim-left (string-remove-prefix "/" trimmed))))
    (when (string-empty-p body)
      (user-error "Pi slash command cannot be empty"))
    (let ((normalized (if (string-prefix-p "/" trimmed)
                          trimmed
                        (concat "/" trimmed)))
          (previous-last ai-code-backends-infra--last-accessed-buffer))
      (setq ai-code-backends-infra--last-accessed-buffer nil)
      (unwind-protect
          (progn
            (let ((ai-code-backends-infra--submit-return-function
                   #'ai-code-backends-infra--terminal-send-return))
              (ai-code-backends-infra--cli-send-command
               "Pi" ai-code-pi--session-prefix normalized))
            (when-let* ((target ai-code-backends-infra--last-accessed-buffer)
                        ((buffer-live-p target))
                        (ai-code-pi-focus-on-slash-command)
                        ((ai-code-pi--interactive-slash-command-p normalized)))
              (ai-code-pi--focus-session-buffer target)))
        (unless ai-code-backends-infra--last-accessed-buffer
          (setq ai-code-backends-infra--last-accessed-buffer
                previous-last))))))

(defun ai-code-pi--config-choices (&optional working-dir)
  "Return ordered `(LABEL . PATH)' config choices for Pi.
WORKING-DIR overrides project config resolution when non-nil."
  (let* ((agent-dir (ai-code-pi--agent-directory))
         (project-dir (or working-dir (ai-code-pi--local-working-directory)))
         (user-files
          '(("settings.json" . "User settings")
            ("mcp.json" . "User MCP servers")
            ("models.json" . "User models")
            ("keybindings.json" . "User keybindings")))
         (project-files
          '((".pi/mcp.json" . "Project MCP servers")
            (".pi/settings.json" . "Project settings")))
         choices)
    (dolist (entry user-files)
      (let ((path (expand-file-name (car entry) agent-dir)))
        (push (cons (format "%s (%s)" (cdr entry) (abbreviate-file-name path))
                    path)
              choices)))
    (when project-dir
      (dolist (entry project-files)
        (let ((path (expand-file-name (car entry) project-dir)))
          (push (cons (format "%s (%s)"
                              (cdr entry)
                              (abbreviate-file-name path))
                      path)
                choices))))
    (nreverse choices)))

;;;###autoload
(defun ai-code-pi-open-config (&optional file)
  "Open a Pi configuration FILE (settings, MCP, models, or keybindings).
When called interactively, prompt among user and project Pi config files."
  (interactive)
  (let ((target
         (or file
             (let* ((choices (ai-code-pi--config-choices))
                    (selection
                     (completing-read "Open Pi config: "
                                      (mapcar #'car choices)
                                      nil t nil nil (caar choices))))
               (cdr (assoc selection choices))))))
    (unless (and (stringp target) (not (string-empty-p target)))
      (user-error "No Pi configuration file selected"))
    (let ((expanded (expand-file-name target)))
      (find-file-other-window expanded)
      (message "Opened Pi config: %s" expanded))))

(defun ai-code-pi--settings-package-sources (settings-file)
  "Extract configured package source strings from SETTINGS-FILE."
  (when (and (file-regular-p settings-file)
             (file-readable-p settings-file))
    (condition-case nil
        (let* ((json-object-type 'alist)
               (json-array-type 'list)
               (json-key-type 'symbol)
               (parsed (json-read-file settings-file))
               (packages (alist-get 'packages parsed))
               sources)
          (when (listp packages)
            (dolist (item packages)
              (let ((src (cond
                          ((stringp item) item)
                          ((listp item) (alist-get 'source item)))))
                (when (and (stringp src) (not (string-empty-p src)))
                  (push src sources)))))
          (delete-dups (nreverse sources)))
      (error nil))))

(defun ai-code-pi--configured-package-sources (&optional local working-dir)
  "Return configured Pi package sources for LOCAL or global settings.
WORKING-DIR overrides project directory detection when non-nil."
  (if local
      (when-let* ((dir (or working-dir (ai-code-pi--local-working-directory))))
        (ai-code-pi--settings-package-sources
         (expand-file-name ".pi/settings.json" dir)))
    (ai-code-pi--settings-package-sources
     (expand-file-name "settings.json" (ai-code-pi--agent-directory)))))

(defun ai-code-pi--package-command (subcommand source &optional local)
  "Build a shell command running Pi package SUBCOMMAND on SOURCE.
When LOCAL is non-nil, pass `--local'."
  (let ((trimmed (string-trim (or source ""))))
    (when (string-empty-p trimmed)
      (user-error "Pi package or skills source cannot be empty"))
    (format "%s %s %s%s"
            (shell-quote-argument ai-code-pi-program)
            subcommand
            (if local "--local " "")
            (shell-quote-argument trimmed))))

(defun ai-code-pi--run-package-command (subcommand source &optional local)
  "Run Pi package SUBCOMMAND on SOURCE from the project root.
When LOCAL is non-nil, pass `--local'.  Pi resolves `--local' settings
from its working directory, so run from the session project root rather
than the current buffer's directory."
  (let ((command (ai-code-pi--package-command subcommand source local))
        (default-directory (or (ai-code-pi--local-working-directory)
                               default-directory)))
    (compile command)))

;;;###autoload
(defun ai-code-pi-install-skills (&optional source local)
  "Install a Pi package or skills repository SOURCE via `pi install'.
With prefix argument LOCAL (or non-nil LOCAL), pass `--local' to record
the package in `.pi/settings.json' instead of `~/.pi/agent/settings.json'."
  (interactive
   (let ((local-p current-prefix-arg))
     (list (read-string
            (format "Install Pi package/skills%s (npm:/git:/URL/path): "
                    (if local-p " locally" ""))
            nil nil ai-code-pi--default-skills-source)
           local-p)))
  (ai-code-pi--run-package-command "install" source local))

;;;###autoload
(defun ai-code-pi-uninstall-skills (&optional source local)
  "Remove an installed Pi package or skills SOURCE via `pi remove'.
With prefix argument LOCAL (or non-nil LOCAL), pass `--local' to update
`.pi/settings.json' instead of `~/.pi/agent/settings.json'."
  (interactive
   (let* ((local-p current-prefix-arg)
          (candidates (ai-code-pi--configured-package-sources local-p)))
     (list (completing-read
            (format "Remove Pi package/skills%s: "
                    (if local-p " (project-local)" ""))
            candidates nil nil nil nil (car candidates))
           local-p)))
  (ai-code-pi--run-package-command "remove" source local))

(provide 'ai-code-pi)

;;; ai-code-pi.el ends here
