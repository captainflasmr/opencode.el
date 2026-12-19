;;; opencode.el --- Emacs interface to opencode -*- lexical-binding: t; byte-compile-warnings: (not docstrings-wide); -*-

;; Copyright (C) 2025  Scott Zimmermann

;; Author: Scott Zimmermann <sczi@disroot.org>
;; Assisted-by: Opus:5.5
;; Keywords: tools, llm, opencode
;; Package-Version: 0.5.0
;; Package-Requires: ((emacs "31.1") (magit "4.0") (plz "0.9") (plz-media-type "0.2.4") (plz-event-source "0.1.4"))
;; URL: https://github.com/sczi/opencode.el

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Emacs interface to opencode.
;; Provides a comint-based mode for interacting with an opencode server.

;;; Code:

(require 'json)
(require 'magit-git)
(require 'magit-process)
(require 'magit-stash)
(require 'opencode-api)
(require 'opencode-common)
(require 'opencode-edit-hooks)
(require 'opencode-events)
(require 'opencode-permission)
(require 'opencode-run)
(require 'opencode-forms)
(require 'opencode-servers)
(require 'opencode-session-control)
(require 'opencode-sessions)
(require 'plz-event-source)
(require 'project)

;; fixed upstream at https://github.com/r0man/plz-event-source/pull/15
;; but we wait for 0.1.5 to be published in elpa with the fix before removing this
;; as to get packaged for MELPA we can just depend on version from gnu, not gnu-devel
(setq plz-event-source-parser--line-regexp
      (rx (*? not-newline) (or "\r\n" "\n" "\r")))

(defgroup opencode nil
  "Emacs interface to opencode."
  :group 'applications)

(defgroup opencode-faces nil
  "Faces for opencode interface."
  :group 'opencode)

;;;###autoload
(defun opencode (&optional server)
  "Open opencode sessions control buffer for the current project directory.
It's on the current connection's server, or with a prefix argument the
SERVER in `opencode-servers' read from the minibuffer.  Connects to the
server if needed, starting it if it isn't running and its :auto-start
allows it.  If the directory isn't on the server's host, a project of the
server is read from the minibuffer instead."
  (interactive (list (when current-prefix-arg (opencode--read-server))))
  (let ((directory (expand-file-name default-directory)))
    (opencode-autoconnect (lambda ()
                            (if (opencode--to-server-path directory)
                                (opencode-open-project directory)
                              (opencode--read-project)))
                          (when server (opencode--server-connection server)))))

(defun opencode-reload-locations ()
  "Make the server resolve the project of each directory again.
Run this after a directory's project changes, such as on `git init', its
first commit or adding a remote."
  (interactive)
  (opencode-api-reload-locations _
    :else (lambda (error-msg)
            ;; It still reloads the others when a directory's been deleted
            (setf (opencode-connection-locations (opencode--conn)) nil)
            (message "%s" error-msg))
    (setf (opencode-connection-locations (opencode--conn)) nil)
    (message "Reloaded opencode locations")))

(defun opencode--move-changes-to-worktree (worktree)
  "Move the uncommitted changes of `default-directory's tree to WORKTREE.
They're stashed, including untracked files, then applied in WORKTREE.  The
stash is kept in a ref of its own rather than on the stash list, which all
worktrees of the repository share, so others pushing and popping it at
the same time can't interfere.  If applying fails the ref is kept, with a
message saying so."
  (let* ((name (format "opencode-new-worktree-%x" (random most-positive-fixnum)))
         (ref (concat "refs/opencode/" name)))
    ;; It makes no stash without changes
    (magit-stash-save name t t t nil nil t ref)
    (when-let* ((sha (magit-rev-parse ref)))
      (if (zerop (let ((default-directory worktree))
                   (magit-call-git "stash" "apply" sha)))
          (magit-call-git "update-ref" "-d" ref)
        (message "Applying the changes in %s failed, they're kept in %s" worktree ref)))))

;;;###autoload
(defun opencode-new-worktree (&optional name)
  "Create a worktree of the current project and open a new session in it.
The server creates it with a detached HEAD in its worktree directory,
configured by opencode's worktree.directory setting.  The server picks
its NAME, or with a prefix argument it's read from the minibuffer.

In a session buffer the session is moved to the worktree instead, to the
same subdirectory of it.  If its current tree has uncommitted changes,
it asks whether to move them along with it."
  (interactive
   (list (when current-prefix-arg
           (let ((name (string-trim (read-string "Worktree name: "))))
             (unless (string-empty-p name) name)))))
  (let* ((session-id opencode-session-id)
         (root (when session-id (or opencode--project-root default-directory)))
         (subdirectory (when session-id (file-relative-name default-directory root)))
         move-changes)
    (when (and session-id (not (equal opencode-session-status "idle")))
      (user-error "Wait for the session to be idle before moving it to a worktree"))
    (setq move-changes
          (and session-id
               (let ((default-directory root))
                 (or (magit-anything-modified-p) (magit-untracked-files)))
               (y-or-n-p "Move uncommitted changes to the worktree? ")))
    (opencode-autoconnect
     (lambda ()
       (opencode-api--cached-location
        (lambda (location)
          (opencode-api-create-worktree
              `((projectID . ,(map-nested-elt location '(project id)))
                ,@(when name `((name . ,name))))
              worktree
            (let ((worktree (file-name-as-directory
                             (opencode--from-server-path
                              (alist-get 'directory worktree)))))
              (opencode--trust-worktree worktree)
              (if (not session-id)
                  (let ((default-directory worktree))
                    (opencode-new-session))
                (when move-changes
                  (let ((default-directory root))
                    (opencode--move-changes-to-worktree worktree)))
                (opencode-api-move-session (session-id)
                    `((directory . ,(directory-file-name
                                     (opencode--to-server-path
                                      (expand-file-name subdirectory worktree)))))
                    _result))))))))))

;;;###autoload
(defun opencode-select-project (&optional connection)
  "Completing read to prompt which project to select.
It's on CONNECTION's server, defaulting to the current connection."
  (interactive)
  (opencode-autoconnect #'opencode--read-project connection))

;;;###autoload
(defun opencode-select-session ()
  "Select and open a session from the current project, sorted by last updated time.
With consult, \\`C-SPC' previews the session under point."
  (interactive)
  (opencode-autoconnect
   (lambda ()
     (opencode-api--cached-location
      (lambda (location)
        (opencode-api-root-sessions-for-project ((map-nested-elt location '(project id)))
            sessions
          (opencode--select-sessions "Session: "
                                     sessions
                                     (format "No sessions in %s" default-directory))))))))

;;;###autoload
(defun opencode-select-session-all-projects ()
  "Select and open a session from any project, sorted by last updated time.
With consult, \\`C-SPC' previews the session under point."
  (interactive)
  (opencode-autoconnect
   (lambda ()
     (opencode-api--fetch-all-sessions
      nil nil
      (lambda (sessions)
        (opencode--select-sessions "Session (all projects): "
                                   sessions
                                   "No sessions"
                                   t))))))

;;;###autoload
(defun opencode-session-control-all-projects ()
  "Show a session control table of sessions from every project.
The table has a Project column with each session's project root.  It's on
the current connection's server, starting it if needed."
  (interactive)
  (opencode-autoconnect #'opencode-open-all-projects-sessions))

(defun opencode--session-visited ()
  "Note that the current session buffer was visited.
Remove it from the alerted sessions, and prompt for its pending forms or
permissions, if any."
  ;; Show a form put aside on returning to its session
  (opencode-forms--window-selected (current-buffer))
  (setq opencode-last-session-buffer (current-buffer))
  (let ((key (lambda (session) (alist-get 'id session))))
    (when (cl-member opencode-session-id opencode-alerted-sessions
                     :key key :test #'string=)
      (setq opencode-alerted-sessions
            (cl-delete opencode-session-id opencode-alerted-sessions
                       :key key :test #'string=))
      ;; Redraw from the cached sessions to clear its ✦ marker
      (opencode--redraw-session-control-buffers)))
  (opencode-forms--prompt-next)
  (when opencode-session-pending-permission
    (run-at-time 0 nil #'opencode--respond-permission)))

(defun opencode--session-window-change (window)
  "Note that the current session buffer was selected or left in WINDOW.
This is run buffer-locally from `window-selection-change-functions' and
`window-buffer-change-functions', so only for windows showing a session,
or that showed one until it was replaced."
  (let ((selected (window-buffer (selected-window))))
    (cond ((and (eq window (selected-window))
                (eq selected (current-buffer)))
           (when opencode-session-id
             (opencode--session-visited)))
          ;; Left for another buffer, not just another window showing this one
          ((not (or (eq selected (current-buffer))
                    (minibufferp selected)))
           (opencode-forms--window-selected selected)))))

(defun opencode--session-focus-change ()
  "Note a session visited when focus returns to a frame showing it.
This handles a session that was already selected when a request arrived,
but while Emacs didn't have OS focus."
  (with-current-buffer (window-buffer (selected-window))
    (when (and (derived-mode-p 'opencode-session-mode)
               opencode-session-id
               (frame-focus-state))
      (opencode--session-visited))))

;;;###autoload
(cl-defun opencode-new-session (&key title callback initial-prompt files)
  "Create a new session. With a prefix argument it will ask for TITLE.
Without it will use a default title and then automatically generate one.
If CALLBACK is given, it will be called with the session after it is created.
If INITIAL-PROMPT is given, it is sent after CALLBACK is called, with FILES
attached, which are as for `opencode-run-prompt'."
  (interactive
   (when current-prefix-arg
     (list :title (read-string "Title: "))))
  (let ((same-window opencode-open-same-window))
    (opencode-autoconnect
     (lambda ()
       ;; Create it with the agent and model `opencode-open-session' will select,
       ;; as a session without an agent gets the reminders some agents add only
       ;; during its first turn, which then causes an extra turn.
       (let* ((agent (opencode--default-agent (opencode--inherited-agents)))
              (model (alist-get 'model agent))
              (directory (or (opencode--to-server-path default-directory)
                             (user-error "%s isn't on the host of opencode server %s"
                                         default-directory
                                         (opencode-connection-name (opencode--conn))))))
         (opencode-api-create-session
             `((location . ((directory . ,(directory-file-name directory))))
               ,@(when title
                   `((title . ,title)))
               ,@(when-let* ((id (alist-get 'id agent)))
                   `((agent . ,id)))
               ,@(when model
                   `((model . ,model))))
             session
           ;; The caller's binding is gone once the session is created
           (let ((opencode-open-same-window same-window))
             (opencode-open-session
              session
              :callback (lambda (session)
                          (when callback
                            (funcall callback session))
                          (when initial-prompt
                            (goto-char (point-max))
                            (insert initial-prompt)
                            (dolist (part (opencode--prompt-file-parts files))
                              (insert "\n")
                              (opencode--insert-label (alist-get 'name (cdr part)) part))
                            (comint-send-input)))))))))))

;;;###autoload
(cl-defun opencode-run-prompt (prompt &key files directory agent model title
                                      callback on-done on-error)
  "Run PROMPT in a temporary session, and call ON-DONE with the answer.
This is for use by other packages.  It returns immediately, connecting to
opencode first if needed.  The session isn't displayed, and is deleted once
it's done.

The answer is the last text the model writes, without reasoning, tool calls,
or text from before them, and is empty if there's none.  Requests for
permission and questions are rejected, and the model continues without them.

FILES is a list of images, PDFs, text files or directories to attach.  Each is a
file name, relative to DIRECTORY, or (data . BYTES) with the contents of a file
as a unibyte string.  Files are only read once connected, so they have to exist
until ON-DONE or ON-ERROR is called.  If the model doesn't support images, it's
told so in place of them, and that isn't an error.

DIRECTORY is where to run, by default `default-directory'.  AGENT is the id of
an agent, by default the one new sessions use.  MODEL is an alist of
`providerID' and `id', and optionally `variant', by default the agent's.
TITLE is the session's title while it exists.

CALLBACK is called with the session's id once it's created, before PROMPT is
sent, and ON-ERROR with an error message if it fails, which by default is shown
with `message'.  These and ON-DONE can be called in any buffer.

Return a run, which can be passed to `opencode-cancel-run' to cancel it, also
while it's still connecting.  Signal an error if it can't start connecting.
If the current buffer is killed while it's connecting, PROMPT isn't sent and
none of the functions are called."
  (let* ((directory (file-name-as-directory
                     (expand-file-name (or directory default-directory))))
         (default-directory directory)
         (run (opencode-run--make :directory directory
                                  :on-done on-done :on-error on-error)))
    (opencode-autoconnect
     (lambda ()
       ;; It may have been cancelled while connecting
       (unless (opencode-run-finished run)
         (setf (opencode-run-connection run) (opencode--conn))
         (opencode--create-run-session run prompt files agent model title callback)))
     nil nil
     (lambda (error-msg) (opencode-run--fail run error-msg)))
    run))

(defun opencode--create-run-session (run prompt files agent model title callback)
  "Create the session of RUN on its connection, the current one, and start it.
PROMPT, FILES, AGENT, MODEL, TITLE and CALLBACK are as for
`opencode-run-prompt'."
  (let* ((directory (opencode-run-directory run))
         (agents (opencode--inherited-agents))
         (agent-info (if agent
                         (seq-find (lambda (info) (equal agent (alist-get 'id info)))
                                   agents)
                       (opencode--default-agent agents)))
         (agent (or agent (alist-get 'id agent-info)))
         (model (or model (alist-get 'model agent-info)))
         (server-directory (opencode--to-server-path directory))
         (body (condition-case err
                   (if server-directory
                       (let ((default-directory directory))
                         (opencode--prompt-body
                          prompt (opencode--prompt-file-parts files)))
                     (user-error "%s isn't on the host of opencode server %s"
                                 directory
                                 (opencode-connection-name (opencode--conn))))
                 (error (opencode-run--fail run (error-message-string err))
                        nil))))
    (when body
      ;; The response has to be handled even if the current buffer is killed
      (with-current-buffer (opencode--events-buffer)
        (let ((default-directory directory))
          (opencode-api-create-session
              `((location . ((directory . ,(directory-file-name server-directory))))
                ;; Without one the server would have the LLM generate it
                (title . ,(or title "Emacs prompt"))
                ,@(when agent `((agent . ,agent)))
                ,@(when model `((model . ,model))))
              session
            :else (lambda (error-msg) (opencode-run--fail run error-msg))
            (opencode-run--start run (alist-get 'id session)
                                 body callback)))))))

(defun opencode-toggle-mcp ()
  "Completing read to select an MCP to toggle."
  (interactive)
  (opencode-api-mcps mcps
    (let* ((name (opencode--annotated-completion
                  "MCP: "
                  (cl-loop for mcp in mcps
                           for name = (alist-get 'name mcp)
                           collect (list name
                                         name
                                         (pcase (map-nested-elt mcp '(status status))
                                           ("connected"  "🟢 connected")
                                           ("disabled"   "⚪ disabled")
                                           ("failed"     "🔴 failed")
                                           ("needs_auth" "🟡 needs auth")
                                           ("pending"    "⏳ pending"))))))
           (mcp (seq-find (lambda (mcp) (equal name (alist-get 'name mcp))) mcps)))
      (when mcp
        (if (equal "connected" (map-nested-elt mcp '(status status)))
            (opencode-api-disable-mcp (name)
                _res
              (message "Disabled %s" name))
          (opencode-api-enable-mcp (name)
              _res
            (message "Enabled %s" name)))))))

(defun opencode-fork-session ()
  "Fork the current session from the message at point.
Creates a new session starting from the current user message."
  (interactive)
  (unless opencode-session-id
    (user-error "Not in an opencode session buffer"))
  (opencode-api-fork-session (opencode-session-id)
      `((before . ,(opencode--user-message-id-at-point)))
      session
    (opencode-open-session session)))

(defun opencode-revert-message ()
  "Revert the user message at point and everything after it.
Its text and labels are put back in the prompt to edit and resend."
  (interactive)
  (unless opencode-session-id
    (user-error "Not in an opencode session buffer"))
  (let ((id (opencode--user-message-id-at-point))
        (start (copy-marker (opencode--prompt-start)))
        (input (opencode--prompt-input)))
    (opencode-api-revert-message (opencode-session-id)
        `((messageID . ,id))
        _result
      (opencode--truncate-to-prompt start input)
      (message "Reverted edits after message"))))

(defun opencode--turn-file-diffs (message-id then)
  "Call THEN with the diffs of the text files changed in MESSAGE-ID's turn.
They're the server's file diffs, with patches covering the whole files."
  (opencode-api-turn-diff (opencode-session-id message-id)
      diffs
    (funcall then (seq-remove (lambda (diff) (equal "" (alist-get 'patch diff)))
                              diffs))))

(defun opencode--turn-file-candidates (diffs)
  "Return `opencode--annotated-completion' candidates for file DIFFS.
They're annotated with their added and removed line counts, and status
unless it's modified."
  (let ((width (lambda (key)
                 (seq-max (mapcar (lambda (diff)
                                    (length (number-to-string (alist-get key diff))))
                                  diffs)))))
    (let ((added-width (funcall width 'additions))
          (removed-width (funcall width 'deletions)))
      (mapcar
       (lambda (diff)
         (let-alist diff
           (list .file
                 diff
                 (string-trim-right
                  (concat
                   (propertize (string-pad (format "+%d" .additions) (1+ added-width))
                               'face 'diff-indicator-added)
                   "  "
                   (propertize (string-pad (format "-%d" .deletions) (1+ removed-width))
                               'face 'diff-indicator-removed)
                   (unless (equal .status "modified")
                     (concat "  " (propertize .status 'face 'shadow))))))))
       diffs))))

(defun opencode--ediff-file-diff (diff)
  "Ediff the before and after texts of file DIFF.
Its buffers are killed when ediff quits."
  (let* ((file (alist-get 'file diff))
         (sides (opencode--patch-sides (alist-get 'patch diff)))
         (make-buffer
          (lambda (label text)
            (let ((buffer (generate-new-buffer
                           (format "*opencode-turn %s (%s)*" file label))))
              (with-current-buffer buffer
                (insert text)
                (goto-char (point-min))
                (let ((buffer-file-name (expand-file-name file (opencode--project-root))))
                  (set-auto-mode))
                (set-buffer-modified-p nil)
                (setq buffer-read-only t))
              buffer)))
         (before (funcall make-buffer "before" (car sides)))
         (after (funcall make-buffer "after" (cdr sides))))
    (ediff-buffers
     before after
     (list (lambda ()
             (add-hook 'ediff-quit-hook
                       (lambda ()
                         (kill-buffer before)
                         (kill-buffer after))
                       nil t))))))

(defun opencode-ediff-turn ()
  "Ediff a file changed during the turn of the user message at point.
The files are compared from before the turn to its end, so later changes
aren't shown.  It reads the file when the turn changed several."
  (interactive)
  (unless opencode-session-id
    (user-error "Not in an opencode session buffer"))
  (opencode--turn-file-diffs
   (opencode--user-message-id-at-point)
   (lambda (diffs)
     (pcase diffs
       ('nil (user-error "The turn changed no text files"))
       (`(,diff) (opencode--ediff-file-diff diff))
       (_ (when-let* ((diff (opencode--annotated-completion
                             "Ediff file: "
                             (opencode--turn-file-candidates diffs))))
            (opencode--ediff-file-diff diff)))))))

(defun opencode-unrevert-all ()
  "Unrevert all reverted messages in the current session."
  (interactive)
  (opencode-api-unrevert-all (opencode-session-id)
      _result
    (opencode--reload-session)
    (message "Restored all edits in session")))

(provide 'opencode)
;;; opencode.el ends here
