;;; opencode-format-tool-calls.el --- Code for managing opencode sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Scott Zimmermann

;; Author: Scott Zimmermann <sczi@disroot.org>
;; Keywords: internal

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Code for managing formatting opencode tool calls for display

;;; Code:

(require 'diff)
(require 'diff-mode)
(require 'opencode-common)

(defcustom opencode-tool-formatters nil
  "Alist mapping opencode tool names to formatter functions.

Each element has the form (TOOL-NAME . FUNCTION), where TOOL-NAME
is a string naming the tool and FUNCTION is called with the tool
arguments and should return a string.

`opencode-define-tool-formatter' can be used to register one"
  :type '(alist :key-type string :value-type function)
  :group 'opencode)

(defmacro opencode-define-tool-formatter (tool-name &rest body)
  "Register a formatter for TOOL-NAME.

BODY is evaluated inside `(let-alist tool-args ...)'."
  (declare (indent 1)
           (debug (form body)))
  (cl-with-gensyms (input-var)
    `(setf (alist-get ,tool-name opencode-tool-formatters nil nil #'equal)
           (lambda (,input-var)
             (let-alist ,input-var
               ,@body)))))

(opencode-define-tool-formatter "edit"
  (concat "✏ edit " .path ":\n"
          (opencode--fenced-block
           (opencode--format-edit-diff .oldString .newString) "diff")))

(opencode-define-tool-formatter "patch"
  (concat "✏ patch:\n"
          (opencode--fenced-block
           (opencode--format-apply-patch .patchText) "diff")))

(opencode-define-tool-formatter "write"
  (format "📝 write %s" .path))

(opencode-define-tool-formatter "read"
  (if (and .offset .limit)
      (format "📖 read `%s:%d` limit=%d"
              .path .offset .limit)
    (format "read %s" .path)))

(opencode-define-tool-formatter "grep"
  (concat
   "🔍 grep " (opencode--code-span .pattern)
   (when (or .include .path)
     (concat " in "
             (opencode--code-span
              (or .include (opencode--relative-path-for-display .path)))))))

(opencode-define-tool-formatter "shell"
  ;; `opencode--insert-tool-block' displays the `$ ' prompt, so it's not
  ;; parsed as bash or as Markdown math
  (opencode--fenced-block .command "bash"))

(opencode-define-tool-formatter "execute"
  (concat "⚡ Code Mode:\n"
          (opencode--fenced-block .code "js")))

(opencode-define-tool-formatter "websearch"
  (format "🌐 websearch \"%s\"" .query))

(opencode-define-tool-formatter "glob"
  (concat
   "🔍 glob " (opencode--code-span .pattern)
   (when .path
     (concat " in "
             (opencode--code-span
              (opencode--relative-path-for-display .path))))))

(opencode-define-tool-formatter "todowrite"
  (opencode--format-todos .todos))

(opencode-define-tool-formatter "question"
  (opencode--format-questions .questions))

(opencode-define-tool-formatter "subagent"
  (cond
   ((and (stringp .sessionID) (not (string-empty-p .sessionID)))
    (format "↳ Continue subagent: %s" .description))
   ((string= "explore" .agent)
    (concat (format "🔍 Explore: %s" .description)
            (when (and (stringp .model) (not (string-empty-p .model)))
              (format " · %s" .model))))
   (t
    (concat
     (format "🤖 %s: %s"
             (if (and (stringp .agent) (not (string-empty-p .agent)))
                 .agent
               "Subagent")
             .description)
     (when (and (stringp .model) (not (string-empty-p .model)))
       (format " · %s" .model))))))

(defun opencode--format-tool-call (tool input)
  "Format TOOL call with INPUT arguments for display.
A call with no INPUT, as when it was malformed, shows just the tool name.
Input a tool's formatter can't handle, as when a model sent malformed
arguments, is shown generically."
  (when (alist-get 'path input)
    (setq input (copy-alist input))
    (setf (alist-get 'path input) (opencode--relative-path-for-display (alist-get 'path input))))

  (or (when-let* ((tool-formatter (and input
                                       (cdr (assoc-string tool opencode-tool-formatters)))))
        (condition-case err
            (funcall tool-formatter input)
          (error
           (opencode--log-event "TOOL-FORMAT-ERROR"
                                (format "%s formatter failed on %S: %S" tool input err))
           nil)))
      (opencode--format-tool-call-generic tool input)))

(defun opencode--format-tool-call-generic (tool input)
  "Format TOOL call with INPUT arguments, without a tool specific formatter."
  (cond
   ((null input) tool)
   ((= 1 (length input))
    (let ((arg (format "%s" (cdar input))))
      (format "%s%s%s"
              tool
              (if (string-match-p "\n" arg)
                  "\n"
                " ")
              arg)))
   ;; Multiple arguments: tool-name, then arg-name: value per line
   (t
    (concat tool " ("
            (mapconcat (lambda (pair)
                         (format "%s=%s" (car pair) (cdr pair)))
                       input
                       ", ")
            ")"))))

(defun opencode--format-todos (todos)
  "Return TODOS as a markdown todo list."
  (mapconcat
   (lambda (todo)
     (let-alist todo
       (format "%s %s"
               (pcase .status
                 ("pending" "📌")
                 ("in_progress" "▶")
                 ("completed" "✅")
                 ("cancelled" "❌")
                 (_ " "))
               .content)))
   todos
   "\n"))

(defun opencode--format-edit-diff (old-string new-string)
  "Generate diff output comparing OLD-STRING to NEW-STRING."
  (with-temp-buffer
    (let ((old-buf (current-buffer)))
      (insert old-string)
      (insert "\n")
      (with-temp-buffer
        (let ((new-buf (current-buffer)))
          (insert new-string)
          (insert "\n")
          (with-temp-buffer
            (let ((inhibit-read-only t)
                  ;; `diff-mode' would look up the directory's local
                  ;; variables for every diff.
                  (enable-dir-local-variables nil))
              ;; Run diff synchronously into this temp buffer
              (diff-no-select old-buf new-buf nil t (current-buffer))
              ;; Delete first 3 lines (diff command, ---, +++)
              (goto-char (point-min))
              (forward-line 3)
              (delete-region (point-min) (point))
              ;; Delete last 2 lines (diff finished timestamp)
              (goto-char (point-max))
              (forward-line -2)
              (delete-region (point) (point-max))
              ;; Return the diff content
              (buffer-string))))))))

(defun opencode--format-apply-patch (patch-text)
  "Return PATCH-TEXT formatted for `patch' tool display."
  (with-temp-buffer
    (insert patch-text)
    (goto-char (point-min))
    (while (re-search-forward "^\\*\\*\\* \\(?:Begin\\|End\\) Patch\\n?" nil t)
      (replace-match "" t t))
    (goto-char (point-min))
    (while (not (eobp))
      (cond
       ((looking-at opencode--apply-patch-file-header-regexp)
        (let ((beg (match-beginning 0))
              (end (match-end 0))
              (operation (match-string 1))
              (file (match-string 2)))
          (delete-region beg end)
          (goto-char beg)
          (insert (format "*** %s: %s"
                          operation
                          (opencode--relative-path-for-display file)))))
       ((looking-at "\\*\\*\\* Move to: \\(.*\\)$")
        (let ((beg (match-beginning 0))
              (end (match-end 0))
              (file (match-string 1)))
          (delete-region beg end)
          (goto-char beg)
          (insert (format "*** Move to: %s"
                          (opencode--relative-path-for-display file)))))
       ((looking-at "@@\\(.*\\)$")
        (let ((beg (match-beginning 0))
              (end (match-end 0))
              (suffix (match-string 1)))
          (unless (save-match-data
                    (string-match-p "\\` -[0-9,]+ \\+[0-9,]+ @@" suffix))
            (delete-region beg end)
            (goto-char beg)
            (insert (format "@@ -0 +0 @@%s" suffix))))))
      (forward-line 1))
    (goto-char (point-min))
    (skip-chars-forward "\n")
    (delete-region (point-min) (point))
    (goto-char (point-max))
    (skip-chars-backward "\n")
    (delete-region (point) (point-max))
    (buffer-string)))

(provide 'opencode-format-tool-calls)
;;; opencode-format-tool-calls.el ends here
