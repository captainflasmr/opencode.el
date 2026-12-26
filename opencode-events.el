;;; opencode-events.el --- Handling of opencode server events  -*- lexical-binding: t; -*-

;; Keywords: internal

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Dispatch of the events from an opencode server's event stream.

;;; Code:

(require 'map)
(require 'opencode-api)
(require 'opencode-common)
(require 'opencode-edit-hooks)
(require 'opencode-forms)
(require 'opencode-permission)
(require 'opencode-run)
(require 'opencode-session-control)
(require 'opencode-sessions)
(require 'opencode-sidebar)
(require 'plz-event-source)

(defcustom opencode-session-deleted-functions nil
  "Hook run when an opencode session is deleted.
This is an abnormal hook. Each function receives one argument, SESSION-ID."
  :type 'hook
  :group 'opencode)

(defconst opencode--event-types
  '("session.created" "session.deleted" "session.renamed" "session.archived"
    "session.unarchived" "session.moved" "session.forked"
    "session.agent.selected" "session.model.selected"
    "session.execution.started" "session.execution.succeeded"
    "session.execution.failed" "session.execution.interrupted"
    "session.step.started" "session.step.first-token" "session.step.streamed"
    "session.step.ended" "session.step.failed"
    "session.text.delta" "session.text.ended"
    "session.reasoning.started" "session.reasoning.delta" "session.reasoning.ended"
    "session.tool.input.started" "session.tool.called"
    "session.tool.progress"
    "session.tool.success" "session.tool.failed"
    "session.retry.scheduled" "session.shell.ended"
    "session.compaction.started" "session.compaction.ended"
    "session.compaction.failed" "session.synthetic" "session.inbox.enqueued"
    "session.inbox.delivered" "session.inbox.cancelled"
    "permission.asked" "permission.replied"
    "form.created" "form.replied" "form.cancelled" "tui.toast.show"
    "mcp.status.changed"
    "command.updated" "skill.updated" "model.updated" "agent.updated")
  "Types of the events to subscribe to.")

(defun opencode--session-finished (session-id ended &optional interrupted quiet)
  "Handle the end of SESSION-ID's execution, at ENDED in ms on the server's clock.
INTERRUPTED means it was interrupted rather than finishing on its own.  QUIET
means no finished notification, for when the user is told otherwise, like of
a lost connection."
  (opencode-session--set-status session-id "idle")
  ;; show it with the status change, so pending input is never left
  ;; without its separator or a prompt
  (opencode--with-session-buffer session-id
    (opencode--end-turn ended)
    (opencode--show-prompt)
    (opencode-sidebar-session-changed :diff :branch))
  (opencode--redisplay-session-control-buffers)
  (opencode--maybe-run-files-finished-editing-hook session-id interrupted)
  (unless quiet
    (when-let* ((buffer (opencode--session-buffer session-id)))
      (unless (opencode--buffer-active-p buffer)
        (opencode-api-session (session-id)
            session
          ;; don't show alert for subagent sessions, or once the buffer's killed
          (unless (or (alist-get 'parentID session) (not (buffer-live-p buffer)))
            ;; A background subagent or shell still running will wake the
            ;; session when it finishes, so alert once that run finishes.
            (opencode-api-session-running-jobs (session-id)
                jobs
              (unless (or jobs (not (buffer-live-p buffer)))
                (opencode--toast-show `((title . "OpenCode Finished")
                                        (message . ,(opencode--session-title session))
                                        (variant . "success")))
                (opencode--alert-session session)))))))))

(defun opencode--handle-message (event)
  "Handle decoded EVENT from opencode server."
  (let ((type (intern (alist-get 'type event)))
        (data (alist-get 'data event))
        ;; in ms, as the server records the times of messages
        (created (alist-get 'created event)))
    (opencode--log-event "MESSAGE" event)
    (if-let* (((numberp created))
              (connection (opencode-current-connection)))
        (setf (opencode-connection-clock-offset connection) (- (opencode--now-ms) created))
      (setq created (opencode--server-now-ms)))
    (let-alist data
      (let ((block-key (list (if (memq type '(session.text.delta session.text.ended))
                                 'text
                               'reasoning)
                             .assistantMessageID .ordinal))
            (tool-key (opencode--tool-key .assistantMessageID .id)))
        (cl-case type
          (server.connected nil)
          (tui.toast.show (opencode--toast-show data))
          (session.execution.started
           (opencode-session--set-status .sessionID "busy")
           ;; a session can be woken after showing its prompt, like by
           ;; a background subagent finishing, so output goes before it
           (opencode--with-session-buffer .sessionID
             (opencode--retract-prompt)
             (opencode--start-turn created)
             (opencode-sidebar-session-changed))
           (opencode--redisplay-session-control-buffers))
          (session.inbox.enqueued
           (opencode--with-session-buffer .sessionID
             (if (equal .item.delivery "queue")
                 (opencode--add-queued-input .inboxID .item)
               ;; the user message of a slash command, created by the server
               (if (equal .item.type "user")
                   (opencode--user-message-enqueued .inboxID)
                 ;; A background job's report, like a subagent's, is delivered
                 ;; as an inbox item rather than as a session.synthetic event.
                 (when (equal .item.type "synthetic")
                   (opencode--insert-synthetic-report .item.payload))))))
          (session.inbox.delivered
           (opencode--with-session-buffer .sessionID
             (opencode--inbox-delivered .inboxID)))
          (session.inbox.cancelled
           (opencode--with-session-buffer .sessionID
             (opencode--inbox-cancelled .inboxID)))
          (session.execution.succeeded (opencode--session-finished .sessionID created))
          (session.execution.interrupted
           ;; On a real shutdown the drain resumes after the restart, but the
           ;; server also reports any interrupt without a reason this way, like
           ;; rejecting a permission, and then nothing follows.  Otherwise the
           ;; user interrupted it.
           (if (equal .reason "shutdown")
               (opencode--unless-session-active
                .sessionID (lambda () (opencode--session-finished .sessionID created t)))
             (opencode-session--display-error .sessionID "Interrupted")
             (opencode--session-finished .sessionID created t)))
          (session.execution.failed
           (opencode-session--display-error .sessionID .error.message)
           (opencode--session-finished .sessionID created))
          (session.step.started
           (opencode--with-session-buffer .sessionID
             ;; Keys are only unique within a step, so forget the last block.
             (setq opencode--current-block nil
                   opencode--blocks-with-output nil
                   opencode--output-message .assistantMessageID)
             (opencode--add-message .assistantMessageID .agent .model .started)
             (opencode-sidebar-session-changed)))
          ((session.step.first-token session.step.streamed)
           (opencode--with-session-buffer .sessionID
             (opencode--update-message .assistantMessageID
                                       (if (eq type 'session.step.first-token)
                                           :first-token
                                         :streamed)
                                       created)
             (opencode-sidebar-session-changed)))
          (session.step.ended
           (opencode--update-claude-rate-limit .native.rateLimit)
           (opencode--with-session-buffer .sessionID
             (opencode-session--clear-subagent-preparing-lines)
             (opencode--finish-text-lines t)
             (setq opencode--output-message nil)
             (opencode--update-message .assistantMessageID :completed created :tokens .tokens)
             (setq opencode-session-tokens (opencode--tokens-total .tokens))
             (setq opencode-session-cost (+ opencode-session-cost (or .cost 0)))
             (force-mode-line-update)
             (opencode-sidebar-session-changed :session)))
          (session.step.failed
           (opencode--update-claude-rate-limit .native.rateLimit)
           (opencode--with-session-buffer .sessionID
             (opencode-session--clear-subagent-preparing-lines)
             (opencode--finish-text-lines t)
             (setq opencode--output-message nil)
             (apply #'opencode--update-message .assistantMessageID :completed created
                    (when .tokens (list :tokens .tokens)))
             (opencode-sidebar-session-changed)))
          (session.retry.scheduled
           (opencode-api-session (.sessionID)
               session
             (opencode--toast-show
              `((title . ,(concat "OpenCode: " (opencode--session-title session)))
                (message . ,(format "%s\n\nRetry #%d" .error.message .attempt))
                (variant . "warning")))))
          (session.renamed
           (opencode--with-session-buffer .sessionID
             (setq opencode-session-title .title)
             (rename-buffer (format "*OpenCode: %s*" .title) t)
             (opencode-sidebar-session-changed))
           (opencode--redisplay-session-control-buffers))
          (session.deleted
           (remhash .sessionID opencode--subagent-parents)
           (run-hook-with-args 'opencode-session-deleted-functions .sessionID)
           (opencode--redisplay-session-control-buffers)
           (opencode--with-session-buffer .sessionID
             (delete-process)))
          (session.moved
           (opencode--with-session-buffer .sessionID
             (when (opencode--session-moved data)
               (opencode-sidebar-session-moved)))
           (opencode--redisplay-session-control-buffers))
          ((session.created session.archived session.unarchived session.forked)
           (opencode--redisplay-session-control-buffers))
          (session.agent.selected
           (opencode--with-session-buffer .sessionID
             (unless (equal .agent opencode--server-agent)
               (setq opencode--server-agent .agent)
               (opencode--adopt-selection
                .agent (alist-get 'model opencode-session-agent)))))
          (session.model.selected
           (opencode--with-session-buffer .sessionID
             (setq opencode--server-model .model)
             (opencode--adopt-selection nil .model)))
          (session.reasoning.started
           (opencode-session--reasoning-started .sessionID))
          ((session.text.delta session.reasoning.delta)
           (opencode-session--inline-subagent-block-delta .sessionID block-key .delta)
           (opencode-session--block-delta .sessionID block-key .delta))
          ((session.text.ended session.reasoning.ended)
           (opencode-session--inline-subagent-block-ended .sessionID block-key .text)
           (opencode-session--block-ended .sessionID block-key .text))
          (session.tool.input.started
           (let ((name (opencode--canonical-tool-name .name)))
             (puthash tool-key (list :name name) opencode--tool-calls)
             (when (equal name "subagent")
               (opencode--with-session-buffer .sessionID
                 (opencode-session--insert-subagent-preparing-line tool-key)))))
          (session.tool.called
           (puthash tool-key
                    (plist-put (gethash tool-key opencode--tool-calls) :input .input)
                    opencode--tool-calls)
           (opencode--with-session-buffer .sessionID
             (opencode-session--delete-subagent-preparing-line tool-key)
             (opencode-session--display-tool-call tool-key))
           (opencode-session--inline-subagent-tool-called .sessionID tool-key))
          (session.tool.progress
           (opencode--with-session-buffer .sessionID
             (let ((call (gethash tool-key opencode--tool-calls))
                   (child (opencode--subagent-child-id data)))
               (when (and (equal (plist-get call :name) "subagent")
                          (stringp child)
                          (not (string-empty-p child)))
                 (puthash child .sessionID opencode--subagent-parents)
                 (let ((info (opencode--subagent-input-info
                              (plist-get call :input))))
                   (opencode-session--subagent-status-changed
                    .sessionID child 'running (car info) (cdr info)))))))
          ((session.tool.success session.tool.failed)
           (let ((call (opencode-session--tool-finished
                        .sessionID tool-key
                        `((status . ,(if (eq type 'session.tool.success) "completed" "error"))
                          (error . ,.error) (content . ,.content) (metadata . ,.metadata)))))
             ;; a shell command's job starts when it's run in, or moved to,
             ;; the background, which ends its call
             (when (equal (plist-get call :name) "shell")
               (opencode-sidebar-jobs-changed))
             (when (eq type 'session.tool.success)
               (opencode--with-session-buffer .sessionID
                 (when (opencode--record-todos (plist-get call :name) (plist-get call :input))
                   (opencode-sidebar-session-changed)))
               (opencode--maybe-run-file-edited-hook
                .sessionID (plist-get call :name) (plist-get call :input) .metadata))))
          (session.shell.ended
           (opencode--with-session-buffer .sessionID
             (opencode--insert-shell-output (or .output.output "")
                                            (opencode--shell-failed-p "shell" .shell))
             ;; A shell command isn't an execution, so no events follow to do so.
             (when (equal opencode-session-status "idle")
               (opencode--show-prompt))))
          (session.compaction.started
           (opencode--with-session-buffer .sessionID
             (opencode--insert-compaction-started)))
          (session.compaction.ended
           (opencode--with-session-buffer .sessionID
             (opencode--insert-compaction-summary .text)
             (opencode-sidebar-session-changed)))
          (session.synthetic
           (opencode--with-session-buffer .sessionID
             (opencode--insert-synthetic-report data)))
          (mcp.status.changed (opencode-sidebar-mcps-changed))
          (session.compaction.failed
           (opencode-session--display-error .sessionID .error.message))
          (permission.asked
           (unless (opencode-run--reject-permission .sessionID .id)
             (opencode--permission-request
              .id .sessionID .action .metadata .resources .save .message)))
          (permission.replied
           (opencode--permission-replied .sessionID .requestID .reply))
          ((command.updated skill.updated)
           (opencode--directory-cache-updated
            (if (eq type 'command.updated) 'slash-commands 'skills)
            (opencode--from-server-path (map-nested-elt event '(location directory)))))
          ;; Connecting fetches them once its plugins have loaded
          ((model.updated agent.updated)
           (unless (opencode-connection-loading (opencode--conn))
             ;; Fetched for the location that changed
             (let ((default-directory
                    (if-let* ((directory (map-nested-elt event '(location directory))))
                        (file-name-as-directory (opencode--from-server-path directory))
                      default-directory)))
               (if (eq type 'model.updated)
                   (progn
                     (opencode--fetch-models #'ignore)
                     (opencode--fetch-providers #'ignore))
                 (opencode--fetch-agents #'ignore)))))
          (form.created
           (unless (opencode-run--cancel-form .form)
             (opencode--form-request .form)))
          ((form.replied form.cancelled)
           (opencode--form-settled .id))
          (otherwise (opencode--log-event "WARNING" "unhandled message type")))
        ;; subagents' jobs start and end with their executions, and
        ;; shell commands' end by waking the sessions that started them
        (when (memq type '(session.execution.started session.execution.succeeded
                           session.execution.failed session.execution.interrupted))
          (opencode-sidebar-jobs-changed)
          (when-let* ((parent (gethash .sessionID opencode--subagent-parents)))
            (opencode-session--subagent-status-changed
             parent .sessionID
             (cl-case type
               (session.execution.started 'running)
               (session.execution.succeeded 'finished)
               (session.execution.failed 'failed)
               (session.execution.interrupted 'cancelled)))))
        (opencode-run--handle-event type data)))))

(defun opencode--handle-event (connection event)
  "Handle EVENT from the event stream of CONNECTION's server."
  (let* ((opencode--dispatching-connection connection)
         (data (json-parse-string (plz-event-source-event-data event)
                                  :array-type 'list
                                  :object-type 'alist))
         (directory (map-nested-elt data '(location directory)))
         (directory-for-event (if (stringp directory)
                                  (opencode--normalize-directory
                                   (opencode--from-server-path directory))
                                default-directory)))
    ;; Responses to requests made here run in the buffer that made them, so
    ;; use one that outlives the stream.  An error here shouldn't take the
    ;; stream's process filter down with it.
    (with-current-buffer (opencode--events-buffer)
      (let ((default-directory directory-for-event))
        (condition-case err
            (opencode--handle-message data)
          (error
           (message "opencode: error handling %s event: %s"
                    (alist-get 'type data) (error-message-string err))
           (opencode--log-event "WARNING EVENT HANDLER"
                                (format "%S failed: %s" data (error-message-string err)))))))))

(defun opencode--directory-cache-updated (slot directory)
  "Refetch SLOT of `opencode--directory-fetchers' for DIRECTORY if downloaded."
  (when (opencode--directory-cache-entry slot directory)
    (opencode--download-for-directory slot directory t)))

(provide 'opencode-events)
;;; opencode-events.el ends here
