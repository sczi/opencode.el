;;; opencode-edit-hooks.el --- Hooks run on files opencode edits  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Scott Zimmermann

;; Author: Scott Zimmermann <sczi@disroot.org>
;; Keywords: internal

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run `opencode-file-edited-functions' after each edit, and
;; `opencode-files-finished-editing-functions' once a session goes idle,
;; sending the diagnostics they report back to the session.

;;; Code:

(require 'cl-lib)
(require 'opencode-common)
(require 'opencode-diff-parser)
(require 'opencode-session-input)

(defcustom opencode-file-edited-functions
  '(opencode--reload-elisp-file)
  "Hook run after opencode edits a file.
This is an abnormal hook.  Each function receives three arguments, FILE,
RANGES and SESSION-ID, after a completed write, edit, or patch tool call.
FILE is the edited file path.  RANGES is a list of (START-LINE . END-LINE)
cons cells in the post-edit file, or nil when the whole file was written.
For deletion-only edits, END-LINE is nil.  SESSION-ID is the session that
made the edit, for reporting errors with `opencode-report-edit-error'."
  :type 'hook
  :group 'opencode)

(defun opencode-report-edit-error (session-id text)
  "Steer SESSION-ID with TEXT, an error from running code after its edits."
  (opencode--with-session-buffer session-id
    (opencode-session--send-synthetic-input
     (concat "Error running code after your edit. Please fix it.\n\n" text))))

(defcustom opencode-files-finished-editing-functions nil
  "Run hooks after opencode finishes editing files.
This is an abnormal hook.  Each entry receives two arguments, FILES and
DONE.  FILES is the list of existing text files changed during the
turn, according to the server's snapshot diff of the worktree.  So it
includes changes made by shell commands, omits gitignored files, and is
empty if the turn only deleted files.  Hooks don't run if the diff is empty,
which is always the case outside a git repository or with snapshots
disabled, nor after an interrupted turn.  DONE is a function the hook
must call exactly once when it finishes, either synchronously or
asynchronously, optionally with a diagnostic message string.

Hooks run in order when the session becomes idle; each starts after the
previous one calls DONE.  All diagnostics are sent to the session
together after the last hook finishes.  A new run in the same session
supersedes a running one, whose remaining hooks and diagnostics are
dropped."
  :type 'hook
  :group 'opencode)

(defcustom opencode-project-files-finished-editing-functions
  nil
  "Like `opencode-files-finished-editing-functions', but per-project.
Designed to be set in `.dir-locals.el'"
  :local t
  :type 'hook
  :group 'opencode)

(defun opencode--maybe-run-file-edited-hook (session-id tool input metadata)
  "Run per-file hooks for the files edited by SESSION-ID's completed TOOL call.
INPUT is the input of the call, and METADATA its result metadata."
  (dolist (file-ranges
           (pcase tool
             ("write"
              (when-let* ((path (alist-get 'path input)))
                (list (cons path nil))))
             ((or "edit" "patch")
              ;; The patch tool's diff headers have absolute paths, so trust .file
              (mapcar (lambda (file)
                        (cons (alist-get 'file file)
                              (mapcan (lambda (entry) (copy-sequence (cdr entry)))
                                      (opencode-diff->source-line-ranges
                                       (alist-get 'patch file)))))
                      (alist-get 'files metadata)))))
    (when-let* ((file (opencode--resolve-file-reference (car file-ranges))))
      (opencode--outside-process-filter-if-remote
       file #'run-hook-with-args 'opencode-file-edited-functions
       file (cdr file-ranges) session-id))))

(defun opencode--outside-process-filter-if-remote (file function &rest args)
  "Call FUNCTION with ARGS, from a timer if FILE is remote.
Hooks are run from the event stream's process filter, where Tramp can't
be used if another Tramp operation is waiting for its output."
  (if (file-remote-p file)
      (let ((buffer (current-buffer)))
        (run-at-time 0 nil (lambda ()
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (apply function args))))))
    (apply function args)))

(defvar-local opencode--files-finished-editing-run nil
  "Token identifying the session's live finished-editing hook run.")

(defun opencode--files-finished-editing-diagnostic-message (diagnostics)
  "Return a synthetic input message for DIAGNOSTICS."
  (concat
   "Diagnostics were reported after editing files. "
   "Please fix any problems caused by your changes.\n\n"
   (mapconcat #'identity diagnostics "\n\n")))

(defun opencode--run-files-finished-editing-hooks (files hooks)
  "Run HOOKS on FILES in sequence, then send their diagnostics.
Must be called in a session buffer.  Starting a new run in the same
session supersedes this one."
  (let ((buffer (current-buffer))
        (run (gensym "run"))
        diagnostics)
    (setq opencode--files-finished-editing-run run)
    (cl-labels
        ((next ()
           (when (and (buffer-live-p buffer)
                      (eq run (buffer-local-value
                               'opencode--files-finished-editing-run buffer)))
             (with-current-buffer buffer
               (if-let* ((hook (pop hooks)))
                   (let* ((called nil)
                          (done (lambda (&optional diagnostic)
                                  (unless called
                                    (setq called t)
                                    (when (and diagnostic
                                               (not (string-empty-p diagnostic)))
                                      (push diagnostic diagnostics))
                                    (next)))))
                     (condition-case err
                         (funcall hook files done)
                       (error
                        (opencode--log-event
                         "WARNING FINISHED EDITING HOOK"
                         (format "%S failed: %s" hook (error-message-string err)))
                        (funcall done))))
                 (setq opencode--files-finished-editing-run nil)
                 (when diagnostics
                   (opencode-session--send-synthetic-input
                    (opencode--files-finished-editing-diagnostic-message
                     (nreverse diagnostics)))))))))
      (opencode--outside-process-filter-if-remote default-directory #'next))))

(defvar-local opencode--files-finished-editing-request nil
  "Token identifying the session's live request for its turn's diff.
Separate from `opencode--files-finished-editing-run', so that a turn
which changed nothing doesn't supersede hooks that are still running.")

(defun opencode--session-diff-files (diff)
  "Return the absolute paths of the existing text files in session DIFF.
Binary files have an empty patch."
  (cl-loop for entry in diff
           unless (or (equal (alist-get 'status entry) "deleted")
                      (equal (alist-get 'patch entry) ""))
           when (opencode--resolve-file-reference (alist-get 'file entry))
           collect it))

(defun opencode--maybe-run-files-finished-editing-hook (session-id interrupted)
  "Run `opencode-files-finished-editing-functions' on SESSION-ID's turn's diff.
If the session was INTERRUPTED, cancel any running hooks instead."
  (opencode--with-session-buffer session-id
    (if interrupted
        (setq opencode--files-finished-editing-run nil
              opencode--files-finished-editing-request nil)
      (when-let* ((hooks (append opencode-files-finished-editing-functions
                                 opencode-project-files-finished-editing-functions)))
        (let ((request (gensym "request")))
          (setq opencode--files-finished-editing-request request)
          (opencode-api-session-diff (session-id)
              diff
            :else (lambda (message)
                    (opencode--log-event "WARNING FINISHED EDITING HOOK"
                                         (format "Session diff failed: %s" message)))
            ;; A prompt sent since would make this the diff of an unfinished turn
            (when (and diff
                       (eq request opencode--files-finished-editing-request)
                       (equal opencode-session-status "idle"))
              (opencode--run-files-finished-editing-hooks
               (opencode--session-diff-files diff) hooks))))))))

(defcustom opencode-indent-files-excluded-modes
  '(python-base-mode
    haskell-mode
    haskell-ts-mode
    fsharp-mode
    fsharp-ts-mode
    yaml-mode
    yaml-ts-mode
    nim-mode
    nim-ts-mode
    org-mode
    json-mode
    js-json-mode
    toml-mode
    conf-toml-mode)
  "Major modes whose files `opencode-indent-files' doesn't indent.
Modes derived from these are excluded too.  By default these are modes
for languages where indentation is significant, and for data formats
where reindenting tends to cause unwanted changes."
  :type '(repeat (symbol :tag "Major mode"))
  :group 'opencode)

(defun opencode-indent-files (files done)
  "Indent FILES with Emacs, then call DONE.
Files in `opencode-indent-files-excluded-modes' are skipped."
  (dolist (file files)
    (with-current-buffer (find-file-noselect file)
      (unless (derived-mode-p opencode-indent-files-excluded-modes)
        (let ((inhibit-message t))
          (revert-buffer t t t)
          (indent-region (point-min) (point-max)))
        (when (buffer-modified-p)
          (message "opencode indented %s" file)
          (save-buffer)))))
  (funcall done))

(defcustom opencode-command-diagnostic-timeout 60
  "Seconds before `opencode-run-command-diagnostic' kills its command.
Nil means no timeout."
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'opencode)

(defun opencode-run-command-diagnostic (command done)
  "Run COMMAND asynchronously, then call DONE with a diagnostic on failure.
For use within `opencode-files-finished-editing-functions' or
`opencode-project-files-finished-editing-functions'.  COMMAND is killed
after `opencode-command-diagnostic-timeout' seconds."
  (let* ((command-name (car command))
         (buffer (generate-new-buffer (format "*%s*" command-name)))
         (command-string (string-join command " "))
         (timed-out nil)
         timer)
    (condition-case err
        (let ((process
               (make-process
                :name command-name
                :buffer buffer
                :command command
                ;; In a remote session it's run on the remote host
                :file-handler t
                :connection-type 'pipe
                :noquery t
                :sentinel
                (lambda (process _event)
                  (when (memq (process-status process) '(exit signal))
                    (when timer (cancel-timer timer))
                    (let ((output (with-current-buffer buffer
                                    (string-trim (buffer-string)))))
                      (kill-buffer buffer)
                      (funcall
                       done
                       (cond
                        (timed-out
                         (format "`%s` timed out after %s seconds:\n\n%s"
                                 command-string
                                 opencode-command-diagnostic-timeout
                                 output))
                        ((zerop (process-exit-status process)) nil)
                        ((equal output "")
                         (format "`%s` failed" command-string))
                        (t
                         (format "`%s` failed:\n\n%s" command-string output))))))))))
          ;; Commands that prompt for input fail instead of hanging
          (process-send-eof process)
          (when opencode-command-diagnostic-timeout
            (setq timer (run-at-time opencode-command-diagnostic-timeout nil
                                     (lambda ()
                                       (when (process-live-p process)
                                         (setq timed-out t)
                                         (delete-process process)))))))
      (error
       (kill-buffer buffer)
       (funcall done (format "Failed to start `%s`: %s"
                             command-string
                             (error-message-string err)))))))

(defun opencode--emacs-ert-command ()
  "Return the batch Emacs command used to test with ERT."
  (let ((test-files
         (cl-loop for file in (directory-files-recursively
                               default-directory "\\(?:-test\\|-tests\\)\\.el\\'")
                  ;; Skip Flycheck's temporary copies, which may vanish before loading
                  unless (string-prefix-p "flycheck_" (file-name-nondirectory file))
                  collect file)))
    (append
     (list (concat invocation-directory invocation-name) "--batch"
           ;; Use this Emacs's tree-sitter grammars instead of prompting to install
           "--eval"
           (prin1-to-string
            `(setq treesit-auto-install-grammar 'never
                   treesit-extra-load-path
                   ',(cons (expand-file-name "tree-sitter" user-emacs-directory)
                           (bound-and-true-p treesit-extra-load-path)))))
     ;; Test directories too, so tests can require their helper libraries
     (cl-loop for path in (delete-dups
                           (mapcar (lambda (path)
                                     (and (stringp path)
                                          (file-name-as-directory (expand-file-name path))))
                                   (append (list default-directory)
                                           (mapcar #'file-name-directory test-files)
                                           load-path)))
              when (and path (file-directory-p path))
              append (list "-L" path))
     (cl-loop for file in test-files
              append (list "-l" file))
     ;; Set after loading, since libraries like dbus call `read-event' on load
     (list "--eval" "(setq inhibit-interaction t)"
           "-f" "ert-run-tests-batch-and-exit"))))

(defun opencode--emacs-ert-script ()
  "Write a script running the tests of `default-directory' with ERT.
Return its file name.  It's overwritten on each call, and left in place
so it can be inspected when tests fail."
  (let ((script (expand-file-name (locate-user-emacs-file "opencode-ert-runner.sh"))))
    (with-temp-file script
      (insert "#!/bin/sh\nexec "
              (mapconcat #'shell-quote-argument (opencode--emacs-ert-command) " ")
              "\n"))
    (set-file-modes script #o700)
    script))

(defun opencode-uv-pytest (_files done)
  "Run pytest with uv from the project root, then call DONE with any diagnostics."
  (let ((default-directory (opencode--project-root)))
    (opencode-run-command-diagnostic
     '("uv" "run" "python3" "-m" "pytest")
     done)))

(defun opencode-emacs-ert (_files done)
  "Run ERT from the project root, then call DONE with any diagnostics.
It isn't run in remote sessions, as it runs this Emacs."
  (let ((default-directory (opencode--project-root)))
    (if (file-remote-p default-directory)
        (funcall done)
      (opencode-run-command-diagnostic
       (list (opencode--emacs-ert-script))
       done))))

(defun opencode--reload-elisp-file (file &optional _ranges session-id)
  "Reload elisp FILE after LLM edits.
Remote files aren't, as they're for Emacs on their host.  FILE's
directory is on `load-path' while loading, so it can require libraries
beside it, like test helpers in a test directory that isn't on it.
Errors are reported to SESSION-ID."
  (when (and (string-suffix-p ".el" file)
             (not (file-remote-p file)))
    (condition-case err
        (let ((load-path (cons (file-name-directory (expand-file-name file))
                               load-path)))
          (load-file file))
      (error
       (opencode--log-event "WARNING RELOAD ELISP"
                            (format "Error reloading %s: %S" file err))
       (message "Error reloading %s after LLM edit: %s" file err)
       (opencode-report-edit-error session-id
                                   (format "Error loading %s: %S" file err))))))

(defvar flycheck-checkers)

(defun opencode-fix-parens (file &optional _ranges _session-id)
  "Use parinfer to fix parens in FILE after LLM edits."
  (when (and (or (string-suffix-p ".el" file)
                 (string-suffix-p ".lisp" file))
             (require 'parinfer-rust-mode nil t))
    (declare-function parinfer-rust--set-default-state "ext:parinfer-rust-mode")
    (declare-function parinfer-rust--execute "ext:parinfer-rust-mode")
    (defvar parinfer-rust--mode)
    (with-current-buffer (find-file-noselect file)
      (revert-buffer t t t)
      (condition-case nil
          (check-parens)
        (error
         (let ((flycheck-checkers (delq 'parinfer-rust
                                        (and (boundp 'flycheck-checkers)
                                             flycheck-checkers))))
           (parinfer-rust--set-default-state)
           (let ((parinfer-rust--mode "indent"))
             (save-window-excursion
               (parinfer-rust--execute))))
         (save-buffer))))))

(provide 'opencode-edit-hooks)
;;; opencode-edit-hooks.el ends here
