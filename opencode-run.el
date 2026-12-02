;;; opencode-run.el --- Run prompts in temporary sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Scott Zimmermann

;; Author: Scott Zimmermann <sczi@disroot.org>
;; Keywords: internal

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The runs of `opencode-run-prompt': a prompt sent to a temporary session that
;; isn't displayed, whose answer is passed to a function once it's done.

;;; Code:

(require 'cl-lib)
(require 'opencode-api)
(require 'opencode-common)
(require 'opencode-connection)

(cl-defstruct (opencode-run (:constructor opencode-run--make)
                            (:copier nil))
  "A prompt running in a temporary session."
  (connection nil :documentation "Connection to the server it runs on, nil until connected.")
  (session-id nil :documentation "Id of its session, nil until that's created.")
  (directory nil :documentation "Directory it runs in.")
  (text "" :documentation "Text of the latest block.")
  (busy nil :documentation "Non-nil while its session is executing.")
  (finished nil :documentation "Non-nil once it's over, and its session is being deleted.")
  (on-done nil :documentation "Function called with the final text.")
  (on-error nil :documentation "Function called with the error message on failure."))

(defvar opencode-run--sessions (make-hash-table :test 'equal)
  "Hash table of session ids to the run they're part of.
That's a run's own session, and those of its subagents, whose permission
requests and questions are rejected too.  Each is added when it's created, and
removed when the server reports it deleted, as it can make requests until then.")

(defconst opencode-run--permission-feedback
  "This non-interactive run cannot ask the user for permission, so the request was rejected. Continue without this action."
  "What the model is told when a run rejects a permission request.
Without any feedback a rejection would end its turn.")

(defconst opencode-run--form-feedback
  "This non-interactive run cannot ask the user questions, so the question was cancelled. Continue without an answer; make reasonable assumptions and state them."
  "What the model is told when a run cancels a question.
Without any feedback cancelling it would end its turn.")

(defun opencode-run--start (run session-id body callback)
  "Start RUN in SESSION-ID, just created for it, after calling CALLBACK with it.
BODY is that of the prompt request."
  (setf (opencode-run-session-id run) session-id)
  (puthash session-id run opencode-run--sessions)
  (if (opencode-run-finished run)
      ;; It was cancelled while the session was being created
      (opencode-run--delete-session run)
    (when callback
      (condition-case err
          (funcall callback session-id)
        (error (opencode-run--fail run (error-message-string err)))))
    ;; CALLBACK may have cancelled it
    (unless (opencode-run-finished run)
      (opencode-api-session-prompt (session-id)
          body
          _inbox-item
        :else (lambda (error-msg) (opencode-run--fail run error-msg))))))

;;; Finishing

(defun opencode-run--finish (run &optional function &rest args)
  "End RUN, delete its session, and call FUNCTION with ARGS if given.
Deleting the session interrupts it.  Do nothing if RUN already ended."
  (unless (opencode-run-finished run)
    (setf (opencode-run-finished run) t)
    (when (opencode-run-session-id run)
      (opencode-run--delete-session run))
    (when function
      (apply function args))))

;;;###autoload
(defun opencode-cancel-run (run)
  "Cancel RUN, which `opencode-run-prompt' returned.
Its session is interrupted and deleted, and none of its functions are called
anymore.  Do nothing if RUN already ended."
  (opencode-run--finish run))

(defun opencode-run--fail (run error-msg)
  "End RUN because of ERROR-MSG."
  (opencode-run--finish
   run
   (or (opencode-run-on-error run)
       (lambda (error-msg) (message "opencode: %s" error-msg)))
   error-msg))

(defun opencode-run--delete-session (run)
  "Delete the session of RUN, which also deletes those of its subagents."
  ;; The current buffer may be being killed
  (with-current-buffer (opencode--events-buffer)
    (let ((opencode--dispatching-connection (opencode-run-connection run))
          (default-directory (opencode-run-directory run)))
      (opencode-api-delete-session ((opencode-run-session-id run))
          _response
        :else (lambda (error-msg) (opencode--log-event "WARNING RUN" error-msg))))))

(defun opencode-run--maybe-done (run)
  "End RUN, whose session went idle, unless background jobs will wake it."
  (let ((id (opencode-run-session-id run))
        (done (lambda (&optional _error)
                (unless (opencode-run-busy run)
                  (opencode-run--finish run (or (opencode-run-on-done run) #'ignore)
                                        (opencode-run-text run))))))
    ;; A job that ends goes to the inbox, then wakes the session, so
    ;; checking in that order can't miss it.
    (opencode-api-session-running-jobs (id)
        jobs
      :else done
      (unless (or jobs (opencode-run-finished run))
        (opencode-api-session-inbox (id)
            inbox
          :else done
          (unless inbox
            (funcall done)))))))

(defun opencode-run--disconnected (connection)
  "Fail the runs on CONNECTION, as no more of their events will come.
Their sessions are forgotten now, as their deletion won't be reported."
  (let (runs)
    (maphash (lambda (id run)
               (when (eq connection (opencode-run-connection run))
                 (remhash id opencode-run--sessions)
                 (cl-pushnew run runs)))
             opencode-run--sessions)
    (dolist (run runs)
      ;; An error in one's ON-ERROR shouldn't keep the others from failing
      (condition-case err
          (opencode-run--fail run "Disconnected from opencode")
        (error (opencode--log-event "WARNING RUN" (error-message-string err)))))))

;;; Events

(defun opencode-run--handle-event (type data)
  "Handle the event TYPE with DATA if it's of a run's session."
  (let-alist data
    (when-let* (((eq type 'session.created))
                (run (gethash .parentID opencode-run--sessions)))
      (puthash .sessionID run opencode-run--sessions))
    (when-let* ((run (if (eq type 'session.deleted)
                         (prog1 (gethash .sessionID opencode-run--sessions)
                           (remhash .sessionID opencode-run--sessions))
                       (gethash .sessionID opencode-run--sessions)))
                ;; The rest is only for its own session, not its subagents'
                ((equal .sessionID (opencode-run-session-id run)))
                ((not (opencode-run-finished run))))
      (cl-case type
        (session.execution.started (setf (opencode-run-busy run) t))
        (session.text.ended
         (unless (string-blank-p .text)
           (setf (opencode-run-text run) (string-trim .text))))
        (session.execution.succeeded
         (setf (opencode-run-busy run) nil)
         (opencode-run--maybe-done run))
        (session.execution.failed (opencode-run--fail run .error.message))
        (session.execution.interrupted (opencode-run--fail run "Interrupted"))
        (session.deleted (opencode-run--fail run "Session deleted"))))))

(defun opencode-run--reject-permission (session-id permission-id)
  "Reject the request PERMISSION-ID if SESSION-ID is of a run.
Return non-nil if it is.  The model is told, and continues."
  (when (gethash session-id opencode-run--sessions)
    (opencode-api-respond-permission-request (session-id permission-id)
        `((decision . "reject")
          (message . ,opencode-run--permission-feedback))
        _response
      ;; Rejecting one also rejects the others of its step
      :else (lambda (error-msg) (opencode--log-event "WARNING RUN" error-msg)))
    t))

(defun opencode-run--cancel-form (form)
  "Cancel FORM if it's of a run's session.
Return non-nil if it is.  The model is told, and continues."
  (let-alist form
    (when (gethash .sessionID opencode-run--sessions)
      (opencode-api-cancel-form-with-message
          (.sessionID .id opencode-run--form-feedback)
          _response
        :else (lambda (error-msg) (opencode--log-event "WARNING RUN" error-msg)))
      t)))

(provide 'opencode-run)
;;; opencode-run.el ends here
