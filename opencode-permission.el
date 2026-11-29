;;; opencode-permission.el --- Permission response UI for opencode  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  nineluj

;; Author: nineluj <code@nineluj.com>
;; Keywords: tools, llm, opencode

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Provides a transient-based UI for responding to permission requests
;; from the opencode server.  Press o to accept once, a to accept
;; always (showing the patterns that will be permanently approved),
;; or n to deny.
;;
;; Dismissing the transient without responding (e.g. q or C-g) leaves
;; the request pending.  Re-open it later with `opencode-respond' (C-c C-p).

;;; Code:

(require 'opencode-api)
(require 'opencode-common)
(require 'opencode-menu)
(require 'opencode-session-control)
(require 'opencode-sessions)
(require 'transient)

;;; Path utilities

(defun opencode--permission-normalize-path (path)
  "Return PATH normalized for display.
Relative to `default-directory' when inside it; otherwise use ~/
abbreviation for home directory paths, or the absolute path.
PATH is from the server, so it's compared on the server's host."
  (when (and path (not (string-empty-p path)))
    (let* ((remote (opencode--tramp-prefix))
           ;; On the server's host, so `file-relative-name' needs no connection
           (directory (opencode--to-server-path default-directory))
           (expanded (expand-file-name path directory))
           (rel (if directory
                    (file-relative-name expanded directory)
                  "..")))
      (if (string-prefix-p ".." rel)
          (let ((home (expand-file-name "~")))
            (if (and (not remote) (string-prefix-p home expanded))
                (concat "~" (substring expanded (length home)))
              expanded))
        (if (string= rel "") "." rel)))))

;;; Permission title formatting

(defun opencode--permission-format-title (action metadata resources &optional message)
  "Return a human-readable title for a permission request.
ACTION is the permission kind string (e.g. \"shell\").
METADATA is an alist of extra fields supplied by the server.
RESOURCES is a list of the resources requested.
MESSAGE is the server's description of the request, preferred if given."
  (let-alist metadata
    (if (and message (not (string-empty-p message)))
        message
      (pcase action
        ("edit"
         (format "Edit %s"
                 (mapconcat #'opencode--permission-normalize-path
                            (or (mapcar (lambda (file) (alist-get 'file file)) .files)
                                (and .filepath (list .filepath))
                                resources)
                            ", ")))
        ("read"
         (format "Read %s"
                 (opencode--permission-normalize-path (or (car resources) ""))))
        ("glob"
         (format "Glob \"%s\"" (or (car resources) "")))
        ("grep"
         (format "Grep \"%s\"" (or (car resources) "")))
        ("shell"
         (format "Shell command: %s" (string-join resources " ")))
        ("webfetch"
         (format "WebFetch %s" (or .url (car resources) "")))
        ("websearch"
         (format "Web Search \"%s\"" (or .query (car resources) "")))
        ("subagent"
         (format "%s Task" (capitalize (or (car resources) "Unknown"))))
        ("skill"
         (format "Skill %s" (or (car resources) "")))
        ("question"
         "Ask a question")
        ("external_directory"
         (let* ((raw (when-let* ((p (car resources)))
                       (if (string-match-p "\\*" p)
                           (file-name-directory p)
                         p)))
                (dir (opencode--permission-normalize-path raw)))
           (format "Access external directory %s" (or dir ""))))
        (_
         (format "Call tool %s" action))))))

;;; Menu

(defun opencode-permission--prompt (type title always-patterns &optional id)
  "Show a menu to respond to the pending permission request ID.
TYPE is the permission kind, TITLE is the description, and ALWAYS-PATTERNS
are the glob patterns for permanent approval.  Dismissing the menu leaves
the request pending, to answer later with \\<opencode-session-mode-map>\\[opencode-respond]."
  (opencode-menu-show
   (or title type "Permission")
   (mapcar (pcase-lambda (`(,key ,label ,choice))
             (list key label (opencode-menu-action
                              #'opencode--send-permission-response choice id)))
           `(("o" "Ok" "once")
             ("a" ,(format "Accept always (%s)" (or always-patterns title "")) "always")
             ("n" "No" "reject")))
   nil id))

;;; Permission request handling

(defun opencode--permission-queue-request (buffer permission-id session-id
                                                  action metadata resources save message)
  "Queue a permission request in BUFFER for SESSION-ID.
PERMISSION-ID identifies the request.  ACTION is the permission kind.
METADATA, RESOURCES, SAVE and MESSAGE come from the server request payload.
A request that's already queued is ignored."
  (with-current-buffer buffer
    (unless (seq-find (lambda (perm) (equal permission-id (plist-get perm :id)))
                      opencode-session-pending-permission)
      (let* ((title (opencode--permission-format-title action metadata resources message))
             (marker (make-marker)))
        (when (get-buffer-process buffer)
          (opencode-session--start-block 'permission permission-id)
          (opencode--output (concat (propertize title 'face 'warning) "\n"))
          ;; The response label is appended at the end of the title, before
          ;; the process mark, so it's never in the input or later output.
          (set-marker marker (1- (opencode--session-process-position))))
        (setq opencode-session-pending-permission
              (append opencode-session-pending-permission
                      (list (list :id permission-id
                                  :session-id session-id
                                  :type action
                                  :title title
                                  :always save
                                  :marker marker))))
        (if (opencode--buffer-active-p buffer)
            (run-at-time 0 nil #'opencode--respond-permission)
          (opencode--toast-show `((title . "OpenCode Permission Request")
                                  (message . ,title)
                                  (variant . "info")))
          (opencode-api-session (session-id)
              session
            (opencode--alert-session session)))))))

(defun opencode--permission-request (permission-id session-id action metadata
                                                   resources save &optional message)
  "Queue a permission request for SESSION-ID and output it to the session buffer.
PERMISSION-ID identifies the request.  ACTION is the permission kind
\(e.g. \"shell\").  METADATA is an alist of extra fields from the server.
RESOURCES is a list of what's requested.  SAVE is a list of patterns that
would be permanently approved.  MESSAGE is the server's description, if any.
A marker is saved so the response label can be appended to the same line.
If the session buffer is active, the response prompt is shown immediately.
Otherwise the session is opened so the request has somewhere to remain pending,
which fetches and queues its pending requests once it's displayed."
  (if-let* ((buffer (opencode--session-buffer session-id)))
      (opencode--permission-queue-request buffer permission-id session-id
                                          action metadata resources save message)
    (opencode-api-session (session-id)
        session
      (opencode-open-session session))))

(defun opencode--fetch-pending-permissions (session-id)
  "Queue SESSION-ID's pending permission requests.
Events are lost when not connected, so this is the only way to see them."
  (opencode-api-session-permissions (session-id)
      requests
    (dolist (request requests)
      (let-alist request
        (opencode--permission-request
         .id .sessionID .action .metadata .resources .save .message)))))

(add-hook 'opencode-session-loaded-functions #'opencode--fetch-pending-permissions)

(defun opencode--permission-label (perm choice)
  "Append a label for CHOICE to the output line of the permission request PERM."
  (when-let* ((marker (plist-get perm :marker))
              ((marker-buffer marker)))
    (let ((label (pcase choice
                   ("once"   (propertize " [accepted]"        'face 'success))
                   ("always" (propertize " [accepted always]" 'face 'success))
                   ("reject" (propertize " [denied]"          'face 'error))))
          (inhibit-read-only t))
      (save-excursion
        (goto-char marker)
        (insert label))
      (set-marker marker nil))))

(defun opencode--permission-replied (session-id request-id reply)
  "Drop the pending request REQUEST-ID of SESSION-ID, answered elsewhere.
REPLY was the answer."
  (opencode--with-session-buffer session-id
    (when-let* ((perm (seq-find (lambda (perm) (equal request-id (plist-get perm :id)))
                                opencode-session-pending-permission)))
      (setq opencode-session-pending-permission
            (delq perm opencode-session-pending-permission))
      (opencode--permission-label perm reply))))

(defun opencode--send-permission-response (choice &optional id)
  "Send CHOICE as the response to the pending permission request ID.
CHOICE is one of \"once\", \"always\", or \"reject\".  ID defaults to the
next request.  If it's no longer pending, as it was answered elsewhere while
its menu was suspended, nothing is sent.
Removes the request from the queue and appends an accepted/denied
label to the original output line via its saved marker."
  (unless (or id opencode-session-pending-permission)
    (user-error "No pending permission request"))
  (if-let* ((perm (if id
                      (seq-find (lambda (perm) (equal id (plist-get perm :id)))
                                opencode-session-pending-permission)
                    (car opencode-session-pending-permission))))
      (let ((permission-id (plist-get perm :id))
            (session-id (plist-get perm :session-id)))
        (setq opencode-session-pending-permission
              (delq perm opencode-session-pending-permission))
        (opencode--permission-label perm choice)
        (when opencode-session-pending-permission
          (run-at-time 0 nil #'opencode--respond-permission))
        (opencode-api-respond-permission-request (session-id permission-id)
            `((decision . ,choice))
            _response))
    (message "This was already answered")))

(defun opencode--respond-permission ()
  "Respond to the next pending permission request using a transient popup.
Do nothing if there's none, or if a transient is already active, so it's not
replaced, and so the popup isn't shown twice when this is scheduled more than
once."
  (when (and opencode-session-pending-permission
             (not (transient-active-prefix)))
    (let* ((perm (car opencode-session-pending-permission))
           (type (plist-get perm :type))
           (title (plist-get perm :title))
           (always (plist-get perm :always))
           (always-display (when always (string-join always ", "))))
      (opencode-permission--prompt type title always-display (plist-get perm :id)))))

(provide 'opencode-permission)
;;; opencode-permission.el ends here
