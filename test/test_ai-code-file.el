;;; test_ai-code-file.el --- Tests for ai-code-file -*- lexical-binding: t; -*-

;; Author: Kang Tu <tninja@gmail.com>
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Tests for ai-code-file.el, particularly for file/directory creation
;; with GPTel integration.

;;; Code:

(require 'ert)
(unless (featurep 'magit)
  (defun magit-toplevel (&optional _dir) nil)
  (defun magit-get-current-branch () nil)
  (defun magit-git-lines (&rest _args) nil)
  (provide 'magit))
(require 'ai-code-file)
(require 'ai-code-task)
(require 'cl-lib)

(defvar ai-code-use-prompt-suffix)
(defvar ai-code-prompt-suffix)
(defvar ai-code-auto-test-type)
(defvar ai-code-auto-test-suffix)
(defvar ai-code-cli)
(defvar ai-code-selected-backend)

;; Helper macro to set up and tear down the test environment
(defmacro ai-code-file-with-test-env (&rest body)
  "Set up a temporary environment for testing file operations.
This macro creates a temporary directory structure and ensures
everything is cleaned up afterward."
  `(let* ((test-dir (expand-file-name "test-file-ops/" temporary-file-directory))
          (default-directory test-dir))
     (unwind-protect
         (progn
           ;; Setup: Create test directory
           (make-directory test-dir t)
           ;; Execute test body
           ,@body)
       ;; Teardown: Clean up test directory
       (when (file-directory-p test-dir)
         (delete-directory test-dir t)))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-dired-defaults-to-latest-command ()
  "Test Dired command prompts with the latest dedicated history entry."
  (let ((major-mode 'dired-mode)
        (default-directory "/tmp/")
        (ai-code-shell-command-history '("echo newest"))
        captured-initial-input
        captured-history)
    (cl-letf (((symbol-function 'dired-current-directory)
               (lambda () default-directory))
              ((symbol-function 'read-string)
               (lambda (_prompt &optional initial-input history &rest _args)
                 (setq captured-initial-input initial-input
                       captured-history history)
                 "echo fallback"))
              ((symbol-function 'compilation-start)
               (lambda (&rest _args) nil)))
      (ai-code-run-current-file-or-shell-cmd)
      (should (eq captured-history 'ai-code-shell-command-history))
      (should (equal captured-initial-input "echo newest")))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-region-overrides-history ()
  "Test an active region takes precedence over shell command history."
  (let ((ai-code-shell-command-history '("echo history"))
        (transient-mark-mode t)
        captured-initial-input)
    (with-temp-buffer
      (insert "echo selected")
      (set-mark (point-min))
      (goto-char (point-max))
      (activate-mark)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input &rest _args)
                   (setq captured-initial-input initial-input)
                   initial-input))
                ((symbol-function 'compilation-start)
                 (lambda (&rest _args) nil)))
        (ai-code-run-current-file-or-shell-cmd)
        (should (equal captured-initial-input "echo selected"))))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-shell-defaults-to-latest-command ()
  "Test shell buffers prompt with the latest dedicated history entry."
  (let ((ai-code-shell-command-history '("echo newest"))
        captured-initial-input)
    (with-temp-buffer
      (setq major-mode 'shell-mode)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input &rest _args)
                   (setq captured-initial-input initial-input)
                   initial-input)))
        (ai-code-run-current-file-or-shell-cmd)
        (should (equal captured-initial-input "echo newest"))
        (should (equal (buffer-string) "echo newest"))))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-file-reuses-matching-command ()
  "Test a file reuses its latest matching run command."
  (let ((ai-code-run-file-history '("pytest current.py -q"))
        captured-initial-input)
    (with-temp-buffer
      (setq buffer-file-name "/tmp/current.py")
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input &rest _args)
                   (setq captured-initial-input initial-input)
                   initial-input))
                ((symbol-function 'ai-code--run-command-in-comint)
                 (lambda (&rest _args) nil)))
        (ai-code-run-current-file-or-shell-cmd)
        (should (equal captured-initial-input "pytest current.py -q"))))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-file-ignores-other-file-command ()
  "Test a file does not default to another file's run command."
  (let ((ai-code-run-file-history '("pytest other.py -q"))
        captured-initial-input)
    (with-temp-buffer
      (setq buffer-file-name "/tmp/current.py")
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional initial-input &rest _args)
                   (setq captured-initial-input initial-input)
                   initial-input))
                ((symbol-function 'ai-code--run-command-in-comint)
                 (lambda (&rest _args) nil)))
        (ai-code-run-current-file-or-shell-cmd)
        (should (equal captured-initial-input "python current.py"))))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-remembers-ai-confirmed-command ()
  "Test the confirmed AI command becomes the latest dedicated history entry."
  (let ((ai-code-shell-command-history nil)
        (read-count 0))
    (with-temp-buffer
      (setq major-mode 'shell-mode)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional _initial-input history &rest _args)
                   (setq read-count (1+ read-count))
                   (if (= read-count 1)
                       (progn
                         (add-to-history history ":list files")
                         ":list files")
                     "ls -la")))
                ((symbol-function 'ai-code-call-gptel-sync)
                 (lambda (_prompt) "ls -la")))
        (ai-code-run-current-file-or-shell-cmd)
        (should (equal (buffer-string) "ls -la"))
        (should (equal (car ai-code-shell-command-history) "ls -la"))))))

(ert-deftest ai-code-test-run-current-file-or-shell-cmd-skips-empty-ai-command-history ()
  "Test an empty AI confirmation is not added to dedicated history."
  (let ((ai-code-shell-command-history nil)
        (read-count 0))
    (with-temp-buffer
      (setq major-mode 'shell-mode)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional _initial-input history &rest _args)
                   (setq read-count (1+ read-count))
                   (if (= read-count 1)
                       (progn
                         (add-to-history history ":list files")
                         ":list files")
                     "")))
                ((symbol-function 'ai-code-call-gptel-sync)
                 (lambda (_prompt) "ls -la")))
        (ai-code-run-current-file-or-shell-cmd)
        (should (string-empty-p (buffer-string)))
        (should (equal ai-code-shell-command-history '(":list files")))))))

;;; Tests for ai-code--sanitize-generated-path-name

(ert-deftest ai-code-test-sanitize-basic-name ()
  "Test basic sanitization converts to lowercase and preserves valid characters."
  (should (string= (ai-code--sanitize-generated-path-name "MyFile.txt")
                   "myfile.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "test_file_123.js")
                   "test_file_123.js"))
  (should (string= (ai-code--sanitize-generated-path-name "data.json")
                   "data.json")))

(ert-deftest ai-code-test-sanitize-special-characters ()
  "Test that special characters are replaced with underscores."
  ;; Special chars become underscores, multiple underscores collapse,
  ;; but trailing _ before extension is preserved
  (should (string= (ai-code--sanitize-generated-path-name "my file!@#$%.txt")
                   "my_file_.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "test&file*.js")
                   "test_file_.js"))
  (should (string= (ai-code--sanitize-generated-path-name "file(with)parens.txt")
                   "file_with_parens.txt")))

(ert-deftest ai-code-test-sanitize-multiple-underscores ()
  "Test that multiple consecutive underscores are collapsed to one."
  (should (string= (ai-code--sanitize-generated-path-name "my___file.txt")
                   "my_file.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "test____data.js")
                   "test_data.js")))

(ert-deftest ai-code-test-sanitize-slashes-replaced ()
  "Test that slashes are replaced with underscores."
  (should (string= (ai-code--sanitize-generated-path-name "path//to///file.txt")
                   "path_to_file.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "dir////subdir/file.js")
                   "dir_subdir_file.js")))

(ert-deftest ai-code-test-sanitize-path-traversal-prevention ()
  "Test that path traversal attempts are sanitized."
  ;; Slashes replaced with underscores, leading dots/underscores stripped
  (should (string= (ai-code--sanitize-generated-path-name "../../../etc/passwd")
                   "etc_passwd"))
  (should (string= (ai-code--sanitize-generated-path-name "../../file.txt")
                   "file.txt"))
  ;; But dots in filenames are preserved
  (should (string= (ai-code--sanitize-generated-path-name "config.json")
                   "config.json")))

(ert-deftest ai-code-test-sanitize-newlines ()
  "Test that newlines are handled by taking only the first line."
  (should (string= (ai-code--sanitize-generated-path-name "file.txt\nsome extra text")
                   "file.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "first line\nsecond line\nthird")
                   "first_line")))

(ert-deftest ai-code-test-sanitize-whitespace ()
  "Test that leading and trailing whitespace is removed."
  (should (string= (ai-code--sanitize-generated-path-name "  file.txt  ")
                   "file.txt"))
  (should (string= (ai-code--sanitize-generated-path-name "\t\ntest.js\n\t")
                   "test.js")))

(ert-deftest ai-code-test-sanitize-empty-input ()
  "Test that empty or whitespace-only input returns empty string."
  (should (string= (ai-code--sanitize-generated-path-name "") ""))
  (should (string= (ai-code--sanitize-generated-path-name "   ") ""))
  (should (string= (ai-code--sanitize-generated-path-name "\n\t ") ""))
  (should (string= (ai-code--sanitize-generated-path-name "\n\n\n") ""))
  (should (string= (ai-code--sanitize-generated-path-name nil) "")))

(ert-deftest ai-code-test-sanitize-nested-paths-flattened ()
  "Test that nested paths have slashes replaced with underscores."
  (should (string= (ai-code--sanitize-generated-path-name "src/components/button.js")
                   "src_components_button.js"))
  (should (string= (ai-code--sanitize-generated-path-name "lib/utils/helper_functions.py")
                   "lib_utils_helper_functions.py")))

(ert-deftest ai-code-test-sanitize-trailing-delimiters ()
  "Test that trailing underscores and dots are removed."
  (should (string= (ai-code--sanitize-generated-path-name "file___")
                   "file"))
  (should (string= (ai-code--sanitize-generated-path-name "dir///")
                   "dir"))
  (should (string= (ai-code--sanitize-generated-path-name "test...")
                   "test")))

;;; Tests for ai-code--generate-file-or-dir-name-with-gptel

(ert-deftest ai-code-test-generate-name-with-gptel-success ()
  "Test successful name generation with GPTel."
  (cl-letf (((symbol-function 'ai-code-call-gptel-sync)
             (lambda (prompt)
               ;; Simulate GPTel returning a suggested name
               "user_service.py")))
    (let ((result (ai-code--generate-file-or-dir-name-with-gptel
                   "Create a user service module"
                   "file")))
      (should (string= result "user_service.py")))))

(ert-deftest ai-code-test-generate-name-with-gptel-sanitizes-output ()
  "Test that GPTel output is sanitized."
  (cl-letf (((symbol-function 'ai-code-call-gptel-sync)
             (lambda (prompt)
               ;; Simulate GPTel returning a name with special chars
               "User Service!@#.py")))
    (let ((result (ai-code--generate-file-or-dir-name-with-gptel
                   "Create a user service module"
                   "file")))
      (should (string= result "user_service_.py")))))

(ert-deftest ai-code-test-generate-name-with-gptel-error-fallback ()
  "Test that GPTel errors fall back to description."
  (cl-letf (((symbol-function 'ai-code-call-gptel-sync)
             (lambda (prompt)
               ;; Simulate GPTel error
               (error "GPTel connection failed"))))
    (let ((result (ai-code--generate-file-or-dir-name-with-gptel
                   "my test file"
                   "file")))
      ;; Should fallback to sanitized description
      (should (string= result "my_test_file")))))

(ert-deftest ai-code-test-generate-name-with-gptel-multiline-response ()
  "Test that multiline GPTel responses are handled correctly."
  (cl-letf (((symbol-function 'ai-code-call-gptel-sync)
             (lambda (prompt)
               ;; Simulate GPTel returning multiple lines
               "user_service.py\nThis is a user service module\nSome more text")))
    (let ((result (ai-code--generate-file-or-dir-name-with-gptel
                   "Create a user service module"
                   "file")))
      ;; Should only use first line
      (should (string= result "user_service.py")))))

(ert-deftest ai-code-test-generate-name-with-gptel-nested-path ()
  "Test that GPTel nested path suggestions have slashes flattened."
  (cl-letf (((symbol-function 'ai-code-call-gptel-sync)
             (lambda (prompt)
               "src/services/user_service.py")))
    (let ((result (ai-code--generate-file-or-dir-name-with-gptel
                   "Create a user service in the services directory"
                   "file")))
      (should (string= result "src_services_user_service.py")))))

;;; Tests for ai-code-create-file-or-dir

(ert-deftest ai-code-test-create-file-basic ()
  "Test basic file creation without GPTel."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (opened-in-other-window nil)
         (ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test file")
                   ((string-match-p "Confirm" prompt) "test.txt"))))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)
                  (setq opened-in-other-window t)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify file was created
       (should opened-in-other-window)
       (should created-file)
       (should (string-suffix-p "test.txt" created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-directory-basic ()
  "Test basic directory creation without GPTel."
  (ai-code-file-with-test-env
   (let ((created-dir nil)
         (opened-in-dired nil)
         (ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "directory"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test directory")
                   ((string-match-p "Confirm" prompt) "test_dir"))))
               ((symbol-function 'dired-other-window)
                (lambda (dirname)
                  (setq created-dir dirname)
                  (setq opened-in-dired t)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify directory was created
       (should opened-in-dired)
       (should created-dir)
       (should (string-suffix-p "test_dir" created-dir))
       (should (file-directory-p created-dir))))))

(ert-deftest ai-code-test-create-file-with-gptel ()
  "Test file creation with GPTel name generation."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename t))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "user authentication module")
                   ((string-match-p "Confirm" prompt) initial-input)))) ; Accept suggested name
               ((symbol-function 'ai-code-call-gptel-sync)
                (lambda (prompt)
                  "auth_module.py"))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify GPTel-generated name was used
       (should created-file)
       (should (string-suffix-p "auth_module.py" created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-file-with-gptel-error ()
  "Test file creation when GPTel fails."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename t))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test file")
                   ((string-match-p "Confirm" prompt) initial-input)))) ; Accept fallback
               ((symbol-function 'ai-code-call-gptel-sync)
                (lambda (prompt)
                  (error "GPTel connection failed")))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify fallback name was used
       (should created-file)
       (should (string-suffix-p "test_file" created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-file-uses-radar-style-prefix ()
  "Test radar style text uses the same prefix rule as task files."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt _collection &rest _args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt)
                    "rdar://12345 Fix crash on startup")
                   ((string-match-p "Confirm" prompt)
                    (should (string= initial-input
                                     "rdar_12345_rdar_12345_fix_crash_on_startup"))
                    initial-input))))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest _args) nil)))
       (ai-code-create-file-or-dir)
       (should created-file)
       (should (string-suffix-p
                "rdar_12345_rdar_12345_fix_crash_on_startup"
                created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-file-empty-description-error ()
  "Test that empty description raises user-error."
  (ai-code-file-with-test-env
   (let ((ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  ""))) ; Empty description
       ;; Should raise user-error
       (should-error (ai-code-create-file-or-dir) :type 'user-error)))))

(ert-deftest ai-code-test-create-file-empty-confirmed-name-error ()
  "Test that empty confirmed name raises user-error."
  (ai-code-file-with-test-env
   (let ((ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test file")
                   ((string-match-p "Confirm" prompt) "   "))))) ; Whitespace only
       ;; Should raise user-error
       (should-error (ai-code-create-file-or-dir) :type 'user-error)))))

(ert-deftest ai-code-test-create-nested-file ()
  "Test creating file with nested path input gets flattened."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "nested file")
                   ((string-match-p "Confirm" prompt) "src_lib_utils.js"))))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify file was created with flattened name
       (should created-file)
       (should (string-suffix-p "src_lib_utils.js" created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-file-user-confirmation-flow ()
  "Test that user can modify GPTel-suggested name."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename t)
         (confirmation-shown nil))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "database connection")
                   ((string-match-p "Confirm" prompt)
                    (progn
                      (setq confirmation-shown t)
                      ;; User modifies the suggested name
                      (should (string= initial-input "db_connection.py"))
                      "database.py")))))
               ((symbol-function 'ai-code-call-gptel-sync)
                (lambda (prompt)
                  "db_connection.py"))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify user was shown confirmation and their choice was used
       (should confirmation-shown)
       (should created-file)
       (should (string-suffix-p "database.py" created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-create-file-fallback-when-gptel-returns-empty ()
  "Test fallback to default name when GPTel returns empty string."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename t))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test")
                   ((string-match-p "Confirm" prompt)
                    ;; Should get default fallback
                    (should (string= initial-input "new_file.txt"))
                    initial-input))))
               ((symbol-function 'ai-code-call-gptel-sync)
                (lambda (prompt)
                  "")) ; GPTel returns empty
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify fallback was used
       (should created-file)
       (should (string-suffix-p "new_file.txt" created-file))))))

(ert-deftest ai-code-test-create-directory-fallback-when-gptel-returns-empty ()
  "Test fallback to default name when GPTel returns empty string for directory."
  (ai-code-file-with-test-env
   (let ((created-dir nil)
         (ai-code-task-use-gptel-filename t))
     (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "directory"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test")
                   ((string-match-p "Confirm" prompt)
                    ;; Should get default fallback
                    (should (string= initial-input "new_dir"))
                    initial-input))))
               ((symbol-function 'ai-code-call-gptel-sync)
                (lambda (prompt)
                  "")) ; GPTel returns empty
               ((symbol-function 'dired-other-window)
                (lambda (dirname)
                  (setq created-dir dirname)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify fallback was used
       (should created-dir)
       (should (string-suffix-p "new_dir" created-dir))))))

(ert-deftest ai-code-test-create-file-from-dired-mode ()
  "Test file creation from dired-mode uses dired directory."
  (ai-code-file-with-test-env
   (let ((created-file nil)
         (ai-code-task-use-gptel-filename nil)
         (dired-dir (expand-file-name "subdir" test-dir)))
     ;; Create a subdirectory
     (make-directory dired-dir t)
     (cl-letf (((symbol-function 'derived-mode-p)
                (lambda (mode)
                  (eq mode 'dired-mode)))
               ((symbol-function 'dired-current-directory)
                (lambda ()
                  dired-dir))
               ((symbol-function 'completing-read)
               (lambda (prompt collection &rest args)
                  "file"))
               ((symbol-function 'read-string)
                (lambda (prompt &optional initial-input &rest _args)
                  (cond
                   ((string-match-p "Describe" prompt) "test")
                   ((string-match-p "Confirm" prompt)
                    ;; Verify prompt shows dired directory
                    (should (string-match-p "subdir" prompt))
                    "test.txt"))))
               ((symbol-function 'find-file-other-window)
                (lambda (file)
                  (setq created-file file)))
               ((symbol-function 'message)
                (lambda (&rest args) nil)))
       ;; Call the function
       (ai-code-create-file-or-dir)
       ;; Verify file was created in dired directory
       (should created-file)
       (should (string-prefix-p dired-dir created-file))
       (should (file-exists-p created-file))))))

(ert-deftest ai-code-test-apply-prompt-on-current-file-uses-send-time-auto-test-suffix ()
  "Test that apply-prompt uses send-time resolved suffix when auto test is enabled."
  (require 'ai-code-harness)
  (let ((captured-command nil)
        (resolved-called nil)
        (ai-code-use-compose-buffer nil)
        (ai-code-prompt-suffix-functions '(ai-code--auto-test-suffix-provider))
        (ai-code-use-prompt-suffix t)
        (ai-code-prompt-suffix nil)
        (ai-code-auto-test-type 'ask-me)
        (ai-code-auto-test-suffix nil)
        (ai-code-cli "claude"))
    (cl-letf (((symbol-function 'ai-code-read-string)
               (lambda (&rest _args) "Refactor this"))
              ((symbol-function 'ai-code--resolve-auto-test-suffix-for-send)
               (lambda (&rest _args)
                 (setq resolved-called t)
                 "RUN TESTS"))
              ((symbol-function 'ai-code--get-ai-code-prompt-file-path) (lambda () nil))
              ((symbol-function 'compilation-start)
               (lambda (command &rest _args)
                 (setq captured-command command)
                 nil)))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/sample.py")
        (ai-code-apply-prompt-on-current-file))
      (should resolved-called)
      (should (string-match-p "RUN\\\\ TESTS" captured-command)))))

(ert-deftest ai-code-test-apply-prompt-on-current-file-errors-for-agent-shell-backend ()
  "Ensure `ai-code-apply-prompt-on-current-file' rejects the agent-shell backend."
  (let ((compilation-called nil)
        (ai-code-selected-backend 'agent-shell)
        (ai-code-cli "agent-shell")
        (ai-code-sed-command "sed"))
    (cl-letf (((symbol-function 'ai-code-read-string)
               (lambda (&rest _args) "Refactor this"))
              ((symbol-function 'compilation-start)
               (lambda (&rest _args)
                 (setq compilation-called t)
                 nil)))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/sample.py")
        (should-error (ai-code-apply-prompt-on-current-file)
                      :type 'user-error)))
    (should (null compilation-called))))

(ert-deftest ai-code-test-apply-prompt-on-current-file-errors-for-eca-backend ()
  "Ensure `ai-code-apply-prompt-on-current-file' rejects the eca backend."
  (let ((compilation-called nil)
        (ai-code-selected-backend 'eca)
        (ai-code-cli nil)
        (ai-code-sed-command "sed"))
    (cl-letf (((symbol-function 'ai-code-read-string)
               (lambda (&rest _args) "Refactor this"))
              ((symbol-function 'compilation-start)
               (lambda (&rest _args)
                 (setq compilation-called t)
                 nil)))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/sample.py")
        (should-error (ai-code-apply-prompt-on-current-file)
                      :type 'user-error)))
    (should (null compilation-called))))

;;; Tests for ai-code--git-root

(ert-deftest ai-code-test-git-root-returns-truename ()
  "Test that `ai-code--git-root' returns file-truename of magit-toplevel."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) "/some/symlinked/path/")))
    (cl-letf (((symbol-function 'file-truename)
               (lambda (path) "/some/real/path/")))
      (should (string= (ai-code--git-root) "/some/real/path/")))))

(ert-deftest ai-code-test-git-root-returns-nil-when-not-in-repo ()
  "Test that `ai-code--git-root' returns nil when not in a git repo."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) nil)))
    (should (null (ai-code--git-root)))))

(ert-deftest ai-code-test-git-root-passes-dir-argument ()
  "Test that `ai-code--git-root' passes DIR argument to magit-toplevel."
  (let ((received-dir nil))
    (cl-letf (((symbol-function 'magit-toplevel)
               (lambda (&optional dir) (setq received-dir dir) "/path/"))
             ((symbol-function 'file-truename)
              (lambda (path) path)))
      (ai-code--git-root "/custom/dir/")
      (should (string= received-dir "/custom/dir/")))))

(ert-deftest ai-code-test-git-root-handles-error-gracefully ()
  "Test that `ai-code--git-root' returns nil when magit-toplevel errors."
  (cl-letf (((symbol-function 'magit-toplevel)
             (lambda (&optional _dir) (error "Not a git repository"))))
    (should (null (ai-code--git-root)))))



;;; Tests for ai-code-context-action with completing-read

(ert-deftest ai-code-test-context-action-tab-bar-link-round-trip ()
  "Copy and follow an Org link after the original tab is renamed and moved."
  (let ((old-tabs (frame-parameter nil 'tabs))
        (tab-bar-show nil)
        (tab-bar-new-tab-choice nil)
        (tab-bar-new-tab-to 'rightmost)
        (tab-bar-history-mode nil)
        (kill-ring nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil))
    (unwind-protect
        (save-window-excursion
          (set-frame-parameter nil 'tabs nil)
          (tab-bar-rename-tab "Original task")
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _args)
                       (should (member "Copy current tab-bar link" choices))
                       "Copy current tab-bar link")))
            (ai-code-context-action nil))
          (let ((link (current-kill 0 t)))
            (should (string-prefix-p "[[ai-code-tab:" link))
            (should (string-suffix-p "[Tab: Original task]]" link))
            (ai-code-copy-tab-bar-link)
            (should (equal (current-kill 0 t) link))
            (tab-bar-rename-tab "Renamed task")
            (tab-bar-new-tab)
            (tab-bar-rename-tab "Other task")
            (tab-bar-move-tab-to 1)
            (org-link-open-from-string link)
            (should (equal (alist-get 'name
                                      (cdr (assq 'current-tab (tab-bar-tabs))))
                           "Renamed task"))
            (should (eq (car (nth 1 (tab-bar-tabs))) 'current-tab))))
      (set-frame-parameter nil 'tabs old-tabs))))

(ert-deftest ai-code-test-tab-bar-link-missing-does-not-switch ()
  "A stale tab link must not create or select another tab."
  (cl-letf (((symbol-function 'tab-bar-select-tab)
             (lambda (&rest _) (ert-fail "Unexpected tab switch"))))
    (should-error (ai-code--follow-tab-bar-link "missing-tab-id")
                  :type 'user-error)))

(ert-deftest ai-code-test-tab-bar-link-ambiguous-does-not-switch ()
  "Cloned tab IDs must not silently select the wrong tab."
  (let ((old-tabs (frame-parameter nil 'tabs)))
    (unwind-protect
        (progn
          (set-frame-parameter
           nil 'tabs '((current-tab (ai-code-tab-id . "duplicate"))
                       (tab (ai-code-tab-id . "duplicate"))))
          (cl-letf (((symbol-function 'tab-bar-select-tab)
                     (lambda (&rest _) (ert-fail "Unexpected tab switch"))))
            (should-error (ai-code--follow-tab-bar-link "duplicate")
                          :type 'user-error)))
      (set-frame-parameter nil 'tabs old-tabs))))

(ert-deftest ai-code-test-copy-file-context-whole-line-excludes-next-line ()
  "A whole-line region should not include the following line in its reference."
  (with-temp-buffer
    (insert "first\nsecond\n")
    (setq buffer-file-name "/tmp/sample.el"
          transient-mark-mode t)
    (goto-char (point-min))
    (set-mark (point))
    (forward-line 1)
    (activate-mark)
    (let ((kill-ring nil))
      (ai-code-copy-buffer-file-name-to-clipboard t)
      (should (equal (current-kill 0 t)
                     "first\n in /tmp/sample.el#L1-L1")))))

(ert-deftest ai-code-test-copy-file-context-narrowed-buffer-uses-absolute-lines ()
  "A narrowed buffer should still copy absolute file line numbers."
  (with-temp-buffer
    (insert "first\nsecond\nthird\n")
    (setq buffer-file-name "/tmp/sample.el"
          transient-mark-mode t)
    (goto-char (point-min))
    (forward-line 2)
    (narrow-to-region (point) (point-max))
    (set-mark (point))
    (end-of-line)
    (activate-mark)
    (let ((kill-ring nil))
      (ai-code-copy-buffer-file-name-to-clipboard t)
      (should (equal (current-kill 0 t)
                     "third in /tmp/sample.el#L3-L3")))))

(ert-deftest ai-code-test-copy-file-context-short-region-includes-text ()
  "A region of 5 lines or fewer should keep including the selected text."
  (with-temp-buffer
    (insert "l1\nl2\nl3\nl4\nl5\n")
    (setq buffer-file-name "/tmp/sample.el"
          transient-mark-mode t)
    (goto-char (point-min))
    (set-mark (point))
    (forward-line 4)
    (end-of-line)
    (activate-mark)
    (let ((kill-ring nil))
      (ai-code-copy-buffer-file-name-to-clipboard t)
      (should (equal (current-kill 0 t)
                     "l1\nl2\nl3\nl4\nl5 in /tmp/sample.el#L1-L5")))))

(ert-deftest ai-code-test-copy-file-context-long-region-uses-line-range-only ()
  "A region longer than 5 lines should copy only the file line range."
  (with-temp-buffer
    (insert "l1\nl2\nl3\nl4\nl5\nl6\n")
    (setq buffer-file-name "/tmp/sample.el"
          transient-mark-mode t)
    (goto-char (point-min))
    (set-mark (point))
    (forward-line 5)
    (end-of-line)
    (activate-mark)
    (let ((kill-ring nil))
      (ai-code-copy-buffer-file-name-to-clipboard t)
      (should (equal (current-kill 0 t)
                     "/tmp/sample.el#L1-L6")))))

(ert-deftest ai-code-test-context-action-long-region-copies-line-range-only ()
  "C-c a @ copy actions should omit text for regions longer than 5 lines."
  (with-temp-buffer
    (insert "l1\nl2\nl3\nl4\nl5\nl6\nl7\n")
    (setq buffer-file-name "/tmp/sample.el"
          transient-mark-mode t)
    (goto-char (point-min))
    (set-mark (point))
    (forward-line 6)
    (end-of-line)
    (activate-mark)
    (let ((kill-ring nil)
          (selected-actions '("Copy context"
                              "Copy context with full path")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _args) (pop selected-actions)))
                ((symbol-function 'ai-code--git-root)
                 (lambda (&optional _dir) nil)))
        (ai-code-context-action nil)
        (should (equal (current-kill 0 t) "/tmp/sample.el#L1-L7"))
        (ai-code-context-action nil)
        (should (equal (current-kill 0 t) "/tmp/sample.el#L1-L7"))))))

(ert-deftest ai-code-test-context-action-copies-scoped-context ()
  "Test that context actions copy function and region references."
  (let* ((repo-root (make-temp-file "ai-code-context-copy-" t))
         (source-dir (expand-file-name "src" repo-root))
         (source-file (expand-file-name "sample.el" source-dir))
         (expected-actions '("Copy context"
                             "Copy context with full path"
                             "Copy current tab-bar link"
                             "Add context"
                             "Show context"
                             "Clear context"))
         (selected-actions '("Copy context"
                             "Copy context with full path"))
         offered-actions
         source-buffer)
    (unwind-protect
        (progn
          (make-directory source-dir t)
          (with-temp-file source-file
            (insert "(defun sample ()\n  (message \"hi\"))\n"))
          (setq source-buffer (find-file-noselect source-file))
          (with-current-buffer source-buffer
            (emacs-lisp-mode)
            (goto-char (point-min))
            (search-forward "(message")
            (let ((region-start (match-beginning 0))
                  (kill-ring nil)
                  (transient-mark-mode t))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt collection &rest _args)
                           (push (copy-sequence collection) offered-actions)
                           (pop selected-actions)))
                        ((symbol-function 'which-function)
                         (lambda () "sample"))
                        ((symbol-function 'magit-toplevel)
                         (lambda (&optional _dir) repo-root)))
                (ai-code-context-action nil)
                (should (equal (current-kill 0 t)
                               "@src/sample.el#sample"))
                (goto-char region-start)
                (set-mark (line-end-position))
                (activate-mark)
                (ai-code-context-action nil)
                (should
                 (equal
                  (current-kill 0 t)
                  (format "(message \"hi\")) in %s#L2-L2" source-file))))))
          (should (equal (car (last offered-actions)) expected-actions)))
      (when (buffer-live-p source-buffer)
        (kill-buffer source-buffer))
      (delete-directory repo-root t))))

(defmacro ai-code-file-test--with-dired-repo (root buffer &rest body)
  "Run BODY inside a Dired buffer for a temporary repository.
ROOT is bound to the repository root truename and BUFFER to its Dired
buffer.  The repository contains a.el, b.el and sub/.  `magit-toplevel'
reports ROOT and `kill-ring' starts empty inside BODY."
  (declare (indent 2))
  `(let* ((,root (file-name-as-directory
                  (file-truename (make-temp-file "ai-code-dired-copy-" t))))
          (,buffer nil))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "a.el" ,root) (insert ";; a\n"))
           (with-temp-file (expand-file-name "b.el" ,root) (insert ";; b\n"))
           (make-directory (expand-file-name "sub" ,root) t)
           (setq ,buffer (dired-noselect ,root))
           (with-current-buffer ,buffer
             (cl-letf (((symbol-function 'magit-toplevel)
                        (lambda (&optional _dir) ,root)))
               (let ((kill-ring nil))
                 ,@body))))
       (when (buffer-live-p ,buffer)
         (kill-buffer ,buffer))
       (delete-directory ,root t))))

(defun ai-code-file-test--select-context-action (action)
  "Return a `completing-read' replacement that always answers ACTION."
  (lambda (&rest _args) action))

(ert-deftest ai-code-test-context-action-copies-dired-marked-files ()
  "Copy context copies every marked Dired item, one path per line."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (dired-goto-file (expand-file-name "a.el" repo-root))
    (dired-mark 1)
    (dired-goto-file (expand-file-name "sub" repo-root))
    (dired-mark 1)
    (cl-letf (((symbol-function 'completing-read)
               (ai-code-file-test--select-context-action "Copy context")))
      (ai-code-context-action nil))
    (should (equal (current-kill 0 t) "@a.el\n@sub"))))

(ert-deftest ai-code-test-context-action-copies-dired-marked-files-full-path ()
  "Copy context with full path copies marked Dired items as absolute paths."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (dired-goto-file (expand-file-name "a.el" repo-root))
    (dired-mark 1)
    (dired-goto-file (expand-file-name "sub" repo-root))
    (dired-mark 1)
    (cl-letf (((symbol-function 'completing-read)
               (ai-code-file-test--select-context-action
                "Copy context with full path")))
      (ai-code-context-action nil))
    (should (equal (current-kill 0 t)
                   (concat (expand-file-name "a.el" repo-root)
                           "\n"
                           (expand-file-name "sub" repo-root))))))

(ert-deftest ai-code-test-context-action-copies-single-dired-mark-without-newline ()
  "A single marked item wins over the file at point and carries no newline."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (dired-goto-file (expand-file-name "a.el" repo-root))
    (dired-mark 1)
    (dired-goto-file (expand-file-name "b.el" repo-root))
    (cl-letf (((symbol-function 'completing-read)
               (ai-code-file-test--select-context-action "Copy context")))
      (ai-code-context-action nil))
    (should (equal (current-kill 0 t) "@a.el"))))

(ert-deftest ai-code-test-context-action-copies-dired-file-at-point-without-marks ()
  "Without marks the copy action keeps copying the Dired file at point."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (dired-goto-file (expand-file-name "b.el" repo-root))
    (cl-letf (((symbol-function 'completing-read)
               (ai-code-file-test--select-context-action "Copy context")))
      (ai-code-context-action nil))
    (should (equal (current-kill 0 t) "@b.el"))))

(ert-deftest ai-code-test-context-action-copies-dired-directory-without-file-at-point ()
  "Without marks or a file at point the copy action keeps copying the directory."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read)
               (ai-code-file-test--select-context-action
                "Copy context with full path")))
      (ai-code-context-action nil))
    (should (equal (current-kill 0 t) (dired-current-directory)))))

(ert-deftest ai-code-test-add-context-stores-dired-marked-files ()
  "Adding context from Dired keeps storing the marked items only."
  (ai-code-file-test--with-dired-repo repo-root dired-buffer
    (let ((ai-code--repo-context-info (make-hash-table :test #'equal)))
      (dired-goto-file (expand-file-name "a.el" repo-root))
      (dired-mark 1)
      (dired-goto-file (expand-file-name "b.el" repo-root))
      (ai-code-add-context)
      (should (equal (gethash repo-root ai-code--repo-context-info)
                     (list (expand-file-name "a.el" repo-root)))))))

(ert-deftest ai-code-test-context-action-add-calls-add-context ()
  "Test that selecting 'Add context' calls `ai-code-add-context' and lists."
  (let ((add-called nil)
        (list-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest _args)
                 "Add context"))
              ((symbol-function 'ai-code-add-context)
               (lambda ()
                 (interactive)
                 (setq add-called t)))
              ((symbol-function 'ai-code-list-context)
               (lambda ()
                 (interactive)
                 (setq list-called t))))
      (ai-code-context-action nil)
      (should add-called)
      (should list-called))))

(ert-deftest ai-code-test-context-action-show-calls-list-context ()
  "Test that selecting 'Show context' calls `ai-code-list-context'."
  (let ((list-called nil)
        (add-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest _args)
                 "Show context"))
              ((symbol-function 'ai-code-list-context)
               (lambda ()
                 (interactive)
                 (setq list-called t)))
              ((symbol-function 'ai-code-add-context)
               (lambda ()
                 (interactive)
                 (setq add-called t))))
      (ai-code-context-action nil)
      (should list-called)
      (should-not add-called))))

(ert-deftest ai-code-test-context-action-clear-calls-clear-context ()
  "Test that selecting 'Clear context' calls `ai-code-clear-context'."
  (let ((clear-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest _args)
                 "Clear context"))
              ((symbol-function 'ai-code-clear-context)
               (lambda ()
                 (interactive)
                 (setq clear-called t))))
      (ai-code-context-action nil)
      (should clear-called))))

(ert-deftest ai-code-test-context-action-ignores-prefix-arg ()
  "Test that prefix arg no longer changes behavior; completing-read is used."
  (let ((completing-read-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection &rest _args)
                 (setq completing-read-called t)
                 "Show context"))
              ((symbol-function 'ai-code-list-context)
               (lambda ()
                 (interactive)
                 nil)))
      (ai-code-context-action '(4))
      (should completing-read-called))))

(ert-deftest ai-code-test-add-context-allows-non-git-file-for-existing-repo-context ()
  "Test `ai-code-add-context' can add a non-git file to an existing repo context."
  (let ((ai-code--repo-context-info (make-hash-table :test #'equal))
        (repo-root "/tmp/existing-repo/")
        (new-file (make-temp-file "ai-code-context-"))
        (completing-read-called nil))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name new-file)
          (puthash repo-root
                   '("/tmp/existing-repo/lib/existing-context.el")
                   ai-code--repo-context-info)
          (cl-letf (((symbol-function 'ai-code--git-root)
                     (lambda (&optional _dir) nil))
                    ((symbol-function 'walk-windows)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args)
                       (setq completing-read-called t)
                       repo-root))
                    ((symbol-function 'derived-mode-p)
                     (lambda (&rest _args) nil))
                    ((symbol-function 'message)
                     (lambda (&rest _args) nil)))
            (ai-code-add-context)
            (should-not completing-read-called)
            (should (equal (gethash repo-root ai-code--repo-context-info)
                           (list new-file
                                 "/tmp/existing-repo/lib/existing-context.el")))))
      (when (file-exists-p new-file)
        (delete-file new-file)))))

(ert-deftest ai-code-test-build-or-test-project-dispatches-test-project ()
  "Test selecting \"Test project\" dispatches to `ai-code-test-project'."
  (let ((test-project-called nil)
        (build-called nil)
        (run-test-called nil)
        (lint-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Test project"))
              ((symbol-function 'ai-code-test-project)
               (lambda ()
                 (setq test-project-called t)))
              ((symbol-function 'ai-code-build-project)
               (lambda ()
                 (setq build-called t)))
              ((symbol-function 'ai-code-run-test)
               (lambda ()
                 (setq run-test-called t)))
              ((symbol-function 'ai-code-lint-current-file)
               (lambda ()
                 (setq lint-called t))))
      (ai-code-build-or-test-project)
      (should test-project-called)
      (should-not build-called)
      (should-not run-test-called)
      (should-not lint-called))))

(ert-deftest ai-code-test-build-or-test-project-dispatches-lint-current-file ()
  "Test selecting \"Lint current file\" dispatches to `ai-code-lint-current-file'."
  (let ((test-project-called nil)
        (build-called nil)
        (run-test-called nil)
        (lint-called nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Lint current file"))
              ((symbol-function 'ai-code-test-project)
               (lambda ()
                 (setq test-project-called t)))
              ((symbol-function 'ai-code-build-project)
               (lambda ()
                 (setq build-called t)))
              ((symbol-function 'ai-code-run-test)
               (lambda ()
                 (setq run-test-called t)))
              ((symbol-function 'ai-code-lint-current-file)
               (lambda ()
                 (setq lint-called t))))
      (ai-code-build-or-test-project)
      (should lint-called)
      (should-not test-project-called)
      (should-not build-called)
      (should-not run-test-called))))

(ert-deftest ai-code-test-build-or-test-project-dispatches-flycheck-fix ()
  "Test selecting the Flycheck action dispatches to its public command."
  (let (action-candidates
        flycheck-fix-called)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _args)
                 (setq action-candidates collection)
                 "Fix Flycheck errors in scope"))
              ((symbol-function 'ai-code-flycheck-fix-errors-in-scope)
               (lambda ()
                 (setq flycheck-fix-called t))))
      (ai-code-build-or-test-project)
      (should (member "Fix Flycheck errors in scope" action-candidates))
      (should flycheck-fix-called))))

(ert-deftest ai-code-test-build-or-test-project-preserves-flycheck-command-context ()
  "Test the Flycheck action retains its command context when dispatched."
  (let ((this-command 'ai-code-build-or-test-project)
        dispatched-command)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args) "Fix Flycheck errors in scope"))
              ((symbol-function 'ai-code-flycheck-fix-errors-in-scope)
               (lambda ()
                 (setq dispatched-command this-command))))
      (ai-code-build-or-test-project)
      (should (eq dispatched-command
                  'ai-code-flycheck-fix-errors-in-scope)))))

(ert-deftest ai-code-test-test-project-builds-ai-prompt-with-at-test-and-failure-follow-up ()
  "Test `ai-code-test-project' sends a project-wide @test prompt with follow-up instructions."
  (let ((captured-initial-input nil)
        (captured-prompt nil))
    (cl-letf (((symbol-function 'projectile-project-root)
               (lambda () "/tmp/demo-project/"))
              ((symbol-function 'ai-code--git-root)
               (lambda (&optional _dir) "/tmp/demo-project/"))
              ((symbol-function 'ai-code--format-repo-context-info)
               (lambda () "Repo context goes here"))
              ((symbol-function 'read-string)
               (lambda (_prompt &optional initial-input &rest _args)
                 (setq captured-initial-input initial-input)
                 initial-input))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq captured-prompt prompt))))
      (ai-code-test-project)
      (should (string-match-p "Run test on the whole project" captured-initial-input))
      (should (string-match-p "Project root: /tmp/demo-project/" captured-initial-input))
      (should (string-match-p "Repo context goes here" captured-initial-input))
      (should (string-match-p "If test fails" captured-initial-input))
      (should (string-match-p "Analyze the test results" captured-initial-input))
      (should (string-match-p "code fix suggestions" captured-initial-input))
      (should (string= captured-prompt captured-initial-input)))))

(ert-deftest ai-code-test-lint-current-file-builds-ai-prompt-with-diagnostics-follow-up ()
  "Test `ai-code-lint-current-file' prompts AI to use diagnostics on current file."
  (let ((captured-initial-input nil)
        (captured-prompt nil))
    (cl-letf (((symbol-function 'ai-code--format-repo-context-info)
               (lambda () "Repo context goes here"))
              ((symbol-function 'read-string)
               (lambda (_prompt &optional initial-input &rest _args)
                 (setq captured-initial-input initial-input)
                 initial-input))
              ((symbol-function 'ai-code--insert-prompt)
               (lambda (prompt)
                 (setq captured-prompt prompt))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/demo-project/sample.el")
        (ai-code-lint-current-file))
      (should (string-match-p "get_diagnostics" captured-initial-input))
      (should (string-match-p "Current file: /tmp/demo-project/sample.el" captured-initial-input))
      (should (string-match-p "If lint errors are found" captured-initial-input))
       (should (string-match-p "error analysis" captured-initial-input))
       (should (string-match-p "code fix suggestions" captured-initial-input))
       (should (string= captured-prompt captured-initial-input)))))



;;; --- ai-code--session-project-root tests ---

(ert-deftest test-ai-code-session-project-root-prefers-git-root ()
  "Should return Git root when project.el reports a nested root."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir)
                 '(vc Git "/projects/foo/")))
              ((symbol-function 'project-root)
               (lambda (_project) "/projects/foo/"))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/git/bar/")))
      (should (equal (ai-code--session-project-root)
                     "/git/bar/")))))

(ert-deftest test-ai-code-session-project-root-falls-back-to-git-root ()
  "Should fall back to git root when project.el returns nil."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) nil))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) "/git/repo/")))
      (should (equal (ai-code--session-project-root)
                     "/git/repo/")))))

(ert-deftest test-ai-code-session-project-root-falls-back-to-default-directory ()
  "Should fall back to default-directory when both project.el and git fail."
  (let ((default-directory "/tmp/fallback/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) nil))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) nil)))
      (should (equal (ai-code--session-project-root)
                     "/tmp/fallback/")))))

(ert-deftest test-ai-code-session-project-root-never-returns-nil ()
  "Should always return a non-nil string."
  (let ((default-directory "/some/dir/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) nil))
              ((symbol-function 'magit-toplevel)
               (lambda (&optional _dir) nil)))
      (should (stringp (ai-code--session-project-root)))
      (should (not (string-empty-p (ai-code--session-project-root)))))))

(ert-deftest ai-code-test-current-file-context-reference-normalizes-ts-indentation ()
             "Include a qualified method anchor from indentation on its definition line."
  (skip-unless (and (fboundp 'treesit-language-available-p)
                    (treesit-language-available-p 'python)
                    (fboundp 'python-ts-mode)))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/project/service.py")
    (insert "class Service:\n"
            "    def first(self):\n"
            "        return 1\n")
    (python-ts-mode)
    (goto-char (point-min))
    (forward-line 1)
    (should (equal (ai-code--current-file-context-reference t)
                              "/tmp/project/service.py#Service.first"))))

(ert-deftest ai-code-test-current-file-context-reference-keeps-class-anchor ()
  "Anchor on the enclosing class when point is not inside a function."
  (skip-unless (and (fboundp 'treesit-language-available-p)
                    (treesit-language-available-p 'python)
                    (fboundp 'python-ts-mode)))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/project/service.py")
    (insert "class Service:\n"
            "    enabled = True\n"
            "    def first(self):\n"
            "        return 1\n")
    (python-ts-mode)
    (goto-char (point-min))
    (forward-line 1)
    (should (equal (ai-code--current-file-context-reference t)
                   "/tmp/project/service.py#Service"))))

(ert-deftest ai-code-test-current-file-context-reference-module-function-unqualified ()
  "Keep a module-level function anchor unqualified."
  (skip-unless (and (fboundp 'treesit-language-available-p)
                    (treesit-language-available-p 'python)
                    (fboundp 'python-ts-mode)))
  (with-temp-buffer
    (setq buffer-file-name "/tmp/project/util.py")
    (insert "def alpha():\n"
            "    return 1\n")
    (python-ts-mode)
    (goto-char (point-min))
    (forward-line 1)
    (should (equal (ai-code--current-file-context-reference t)
                   "/tmp/project/util.py#alpha"))))

(ert-deftest ai-code-test-current-file-context-reference-no-scope-plain-path ()
  "Return a bare path when no semantic scope can be resolved."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/project/plain.txt")
    (insert "just text\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'ai-code--current-qualified-scope-name)
               (lambda () nil)))
      (should (equal (ai-code--current-file-context-reference t)
                     "/tmp/project/plain.txt")))))

(provide 'test_ai-code-file)

;;; test_ai-code-file.el ends here
