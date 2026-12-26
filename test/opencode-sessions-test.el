;;; opencode-sessions-test.el --- Session rendering tests  -*- lexical-binding: t; -*-
;;; Code:

(require 'ert)
(require 'etags)
(require 'opencode)
(require 'opencode-sessions)
(require 'opencode-test-helpers)

(defmacro opencode-session-test--with-stubbed-api (active &rest body)
  "Run BODY with api requests answered, and toasts and alerts discarded.
Requests for active sessions return ACTIVE, and others a session."
  (declare (indent 1))
  `(let ((opencode-toast-function #'ignore)
         (opencode-alerted-sessions nil)
         (opencode-file-edited-functions nil)
         (opencode-files-finished-editing-functions nil)
         (opencode-project-files-finished-editing-functions nil))
     (cl-letf (((symbol-function 'opencode-api--request)
                (lambda (_method path &rest args)
                  (funcall (plist-get args :then)
                           (if (equal path "/api/session/active")
                               ,active
                             '((id . "session") (title . "Title")))))))
       ,@body)))

(defconst opencode-session-test--edit
  '((path . "opencode-sessions.el") (oldString . "old") (newString . "new"))
  "Input of an edit tool call.")

(defconst opencode-session-test--questions
  '((questions . [((question . "One?")) ((question . "Two?")) ((question . "Three?"))]))
  "Input of a question tool call.")

(defun opencode-session-test--assistant (content &optional id)
  "Return a completed assistant message with CONTENT, and ID or \"msg_1\"."
  `((id . ,(or id "msg_1")) (type . "assistant") (agent . "build")
    (time . ((created . 1) (completed . 2)))
    (tokens . ((input . 0) (output . 0) (reasoning . 0)
               (cache . ((read . 0) (write . 0)))))
    (content . ,content)))

(defun opencode-session-test--output ()
  "Return the session's output, without pending input."
  (buffer-substring-no-properties
   (point-min) (process-mark (get-buffer-process (current-buffer)))))

(defun opencode-session-test--at-prompt-p ()
  "Return non-nil if the session's output ends with a prompt."
  (string-suffix-p "❯ " (opencode-session-test--output)))

(defun opencode-session-test--margin-p (pos)
  "Return non-nil if POS has a margin."
  (seq-some (lambda (ov) (overlay-get ov 'line-prefix)) (overlays-at pos)))

(defun opencode-session-test--refontify ()
  "Refontify the buffer, checking it keeps its text, process mark and point."
  (let ((text (buffer-substring-no-properties (point-min) (point-max)))
        (mark (marker-position (process-mark (get-buffer-process (current-buffer)))))
        (position (point)))
    (font-lock-ensure)
    ;; Refontifying code blocks must not clear earlier inline
    ;; Markdown, even with normal JIT font-lock enabled.
    (font-lock-flush)
    (font-lock-ensure)
    (should (equal text (buffer-substring-no-properties (point-min) (point-max))))
    (should (= mark (process-mark (get-buffer-process (current-buffer)))))
    (should (= position (point)))))

(defun opencode-session-test--folded-p (text)
  "Return non-nil if the block whose first line contains TEXT is folded."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (eq 'hs (get-char-property (pos-eol) 'invisible))))

(defun opencode-session-test--error-face-p (text)
  "Return non-nil if TEXT has the `error' face."
  (save-excursion
    (goto-char (point-min))
    (and (search-forward text nil t)
         (eq 'error (get-char-property (match-beginning 0) 'face)))))

(defun opencode-session-test--error-styled-p (text)
  "Return non-nil if TEXT has the `error' face and margin, and is visible."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (let ((pos (match-beginning 0)))
      (and (eq 'error (get-char-property pos 'face))
           (not (invisible-p pos))
           (seq-some (lambda (ov)
                       (when-let* ((prefix (overlay-get ov 'line-prefix))
                                   (display (get-text-property 0 'display prefix)))
                         (eq 'error (get-text-property 0 'face (cadr display)))))
                     (overlays-at pos))))))

(defun opencode-session-test--delta (type delta &optional ordinal)
  "Output DELTA of the block of TYPE and ORDINAL, through the event dispatcher."
  (opencode--handle-message
   `((type . ,(format "session.%s.delta" type))
     (data . ((sessionID . "session")
              (assistantMessageID . "message")
              (ordinal . ,(or ordinal 0))
              (delta . ,delta))))))

(defun opencode-session-test--ended (type text &optional ordinal)
  "End the block of TYPE and ORDINAL with TEXT, through the event dispatcher."
  (opencode--handle-message
   `((type . ,(format "session.%s.ended" type))
     (data . ((sessionID . "session")
              (assistantMessageID . "message")
              (ordinal . ,(or ordinal 0))
              (text . ,text))))))

(defun opencode-session-test--tool (tool status input &optional output call-id exit metadata)
  "Send the events of the TOOL call with STATUS, INPUT, OUTPUT and EXIT status.
OUTPUT is the error message when STATUS is \"error\".  CALL-ID defaults to TOOL.
METADATA defaults to the completed call's EXIT status."
  (let* ((id (or call-id tool))
         (data `((sessionID . "session") (assistantMessageID . "message") (id . ,id))))
    (pcase status
      ("running"
       (opencode--handle-message
        `((type . "session.tool.input.started")
          (data . ((name . ,tool) ,@data))))
       (opencode--handle-message
        `((type . "session.tool.called")
          (data . ((input . ,input) (executed . :false) ,@data)))))
      ("completed"
       (opencode--handle-message
        `((type . "session.tool.success")
          (data . ((content . ,(when output
                                 `(((type . "text") (text . ,output)))))
                   (metadata . ,(or metadata `((exit . ,exit))))
                   (executed . :false)
                   ,@data)))))
      ("error"
       (opencode--handle-message
        `((type . "session.tool.failed")
          (data . ((error . ((type . "unknown") (message . ,output)))
                   (executed . :false)
                   ,@data))))))))

(defun opencode-session-test--synthetic (metadata text &optional description)
  "Send a session.synthetic event with METADATA, TEXT and DESCRIPTION."
  (opencode--handle-message
   `((type . "session.synthetic")
     (data . ((sessionID . "session")
              (text . ,text)
              (description . ,description)
              (metadata . ,metadata))))))

(ert-deftest opencode-read-tool-file-location-button-test ()
  "Format read offsets as working file-and-line buttons."
  (let* ((file-directory (file-name-directory
                          (locate-library "opencode-sessions")))
         (default-directory file-directory)
         (formatted (opencode--format-tool-call
                     "read" '((path . "opencode-sessions.el")
                              (offset . 440)
                              (limit . 35)))))
    (with-temp-buffer
      (setq default-directory file-directory)
      (insert formatted)
      (opencode--buttonize-file-references (point-min) (point-max))
      (goto-char (point-min))
      (search-forward "opencode-sessions.el:440")
      (let ((button (button-at (1- (point)))))
        (should button)
        (should (equal (button-get button 'button-data)
                       (cons (expand-file-name "opencode-sessions.el"
                                               file-directory)
                             440)))))))

(ert-deftest opencode-tool-formatter-malformed-input-test ()
  "Show input a tool's formatter can't handle generically, not signal."
  (should (equal (opencode--format-tool-call
                  "question" '((questions . "[{\"question\":\"x\"}]")))
                 "question [{\"question\":\"x\"}]"))
  (should (equal (opencode--format-tool-call
                  "todowrite" '((todos . "[{\"content\":\"x\"}]") (merge . t)))
                 "todowrite (todos=[{\"content\":\"x\"}], merge=t)")))

(ert-deftest opencode-search-tool-code-span-test ()
  "Show search patterns and targets as code, not Markdown emphasis."
  (should (equal (opencode--format-tool-call
                  "grep" '((pattern . "a*b|c*d") (include . "*test*.el")))
                 "🔍 grep `a*b|c*d` in `*test*.el`"))
  (should (equal (opencode--format-tool-call "grep" '((pattern . "x`y")))
                 "🔍 grep ``x`y``"))
  (should (equal (opencode--format-tool-call "glob" '((pattern . "**/*.el")))
                 "🔍 glob `**/*.el`"))
  (with-opencode-session-test-buffer
    (font-lock-mode 1)
    (opencode--insert-tool-block
     "grep" '((pattern . "a*b|c*d") (include . "*test*.el")))
    (opencode--show-prompt)
    (opencode-session-test--refontify)
    (goto-char (point-min))
    (dolist (text '("a*b|c*d" "*test*.el"))
      (search-forward text)
      (let ((face (get-text-property (+ (match-beginning 0) 2) 'face)))
        (should-not (memq 'markdown-ts-emphasis (ensure-list face)))))))

(ert-deftest opencode-session-markdown-fontification-test ()
  "Stream Markdown without replacing text or losing session decorations."
  (with-opencode-session-test-buffer
    (font-lock-mode 1)
    (opencode-session-test--delta 'text "# Heading\n\nSee `opencode-sessions")
    (opencode-session-test--delta 'text ".el` and *emphasis*.\n\n")
    (opencode-session-test--ended 'text nil)
    (opencode--insert-tool-block "edit" opencode-session-test--edit)
    (opencode--output "**Testing button behavior**\n\n")
    (opencode--insert-block-with-margin
     (concat "emacs_eval_elisp:\n"
             (opencode--fenced-block "(+ 1 2)" "elisp"))
     'opencode-tool-margin-highlight)
    (opencode--show-prompt)
    (insert "pending input")
    (opencode-session-test--refontify)
    (save-excursion
      (goto-char (point-min))
      (search-forward "Heading")
      (should (memq 'markdown-ts-heading-1
                    (get-text-property (1- (point)) 'face)))
      (goto-char (point-min))
      (search-forward "opencode-sessions.el")
      (let ((button (button-at (1- (point)))))
        (should button)
        (should (equal (car (button-get button 'button-data))
                       (expand-file-name "opencode-sessions.el"))))
      (goto-char (point-min))
      (search-forward "-old")
      (should (memq 'diff-removed
                    (get-text-property (1- (point)) 'face)))
      (should (opencode-session-test--margin-p (1- (point))))
      (search-forward "```")
      (should-not (opencode-session-test--margin-p (match-beginning 0)))
      (search-forward "**Testing button behavior**")
      (should (memq 'markdown-ts-bold
                    (get-text-property (match-beginning 0) 'face)))
      (should (get-char-property (match-beginning 0) 'invisible))
      (search-forward "(+ 1 2)")
      (should (opencode-session-test--margin-p (1- (point))))
      (search-forward "```")
      (should-not (opencode-session-test--margin-p (match-beginning 0)))
      (should (opencode-session-test--at-prompt-p))
      (search-forward "❯ ")
      (should (get-char-property (match-beginning 0) 'invisible))
      (should (opencode-session-test--margin-p (match-beginning 0))))))

(ert-deftest opencode-session-inline-image-test ()
  "Display references to images in assistant text as the image.
References in reasoning aren't buttons."
  (skip-unless (image-type-available-p 'svg))
  (let ((image (make-temp-file "opencode-test-" nil ".svg"
                               "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\"/>")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) #'always))
          (with-opencode-session-test-buffer
            (font-lock-mode 1)
            (opencode-session-test--delta
             'text (format "See `%s` and `opencode-sessions.el`.\n\nAgain `%s"
                           image (substring image 0 5)))
            (goto-char (point-min))
            (search-forward image)
            (let ((button (button-at (1- (point)))))
              (should button)
              (should (equal (car (button-get button 'button-data)) image))
              (should (eq (car-safe (get-text-property (1- (point)) 'display))
                          'image)))
            (search-forward "opencode-sessions.el")
            (should (button-at (1- (point))))
            (should-not (eq (car-safe (get-text-property (1- (point)) 'display))
                            'image))
            ;; The last line is only buttonized once the text part ends.
            (opencode-session-test--delta 'text (concat (substring image 5) "`"))
            (search-forward image)
            (should-not (button-at (1- (point))))
            (opencode-session-test--ended 'text nil)
            (should (button-at (1- (point))))
            (should (eq (car-safe (get-text-property (1- (point)) 'display))
                        'image))
            (opencode-session-test--delta 'reasoning (format "Seen `%s`\n\n" image) 1)
            (opencode-session-test--delta 'text "Done.\n\n" 2)
            (opencode-session-test--refontify)
            (search-forward image)
            (should-not (button-at (1- (point))))
            (should-not (get-text-property (1- (point)) 'display))))
      (delete-file image))))

(ert-deftest opencode-session-latex-test ()
  "Display math as images once rendered, but not the text between prices."
  (skip-unless (and (image-type-available-p 'svg)
                    (executable-find "latex")
                    (executable-find "dvisvgm")))
  (let ((opencode-render-latex t)
        (opencode--latex-cache (make-hash-table :test 'equal))
        (opencode--latex-waiting (make-hash-table :test 'equal))
        (opencode--latex-queue nil)
        (opencode--latex-busy nil))
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (with-opencode-session-test-buffer
        (font-lock-mode 1)
        (opencode-session-test--delta
         'text "So $$E = mc^2$$ and $x^2$, for $5 and $10.\n\nBad $\\frac{$.\n\n")
        (font-lock-ensure)
        (let ((image-at (lambda (text)
                          (goto-char (point-min))
                          (search-forward text)
                          (let ((display (get-text-property (match-beginning 0) 'display)))
                            (and (eq (car-safe display) 'image) display)))))
          (opencode-test-wait-until
           (progn (font-lock-ensure)
                  (and (funcall image-at "E = mc^2") (funcall image-at "x^2")
                       (not opencode--latex-busy)))
           10)
          (should (consp (gethash '("E = mc^2" . t) opencode--latex-cache)))
          (should (consp (gethash '("x^2" . nil) opencode--latex-cache)))
          (should (eq 'error (gethash '("\\frac{" . nil) opencode--latex-cache)))
          (should-not (funcall image-at "\\frac{"))
          (should-not (funcall image-at "5 and "))
          (opencode-session-test--refontify)
          (should (funcall image-at "E = mc^2")))))))

(ert-deftest opencode-latex-display-test ()
  "Display math in any buffer once rendered, unless its text changed."
  (skip-unless (and (image-type-available-p 'svg)
                    (executable-find "latex")
                    (executable-find "dvisvgm")))
  (let ((opencode-render-latex t)
        (opencode--latex-cache (make-hash-table :test 'equal))
        (opencode--latex-waiting (make-hash-table :test 'equal))
        (opencode--latex-queue nil)
        (opencode--latex-busy nil))
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (with-temp-buffer
        (insert "a x^2 b y^2 c")
        (setq buffer-read-only t)
        (should (opencode-latex-display "x^2" nil 3 6))
        (should (opencode-latex-display "y^2" nil 9 12))
        (let ((inhibit-read-only t))
          (goto-char 10)
          (insert "z"))
        (opencode-test-wait-until (not (or opencode--latex-busy opencode--latex-queue)) 10)
        (should (eq 'image (car-safe (get-text-property 3 'display))))
        (should-not (get-text-property 9 'display))))))

(ert-deftest opencode-session-input-markup-test ()
  "Show the markup of pending input, and of sent input if wanted."
  (dolist (show '(t nil))
    (with-opencode-session-test-buffer
      (setq-local opencode-show-input-markup show)
      (font-lock-mode 1)
      (opencode--show-prompt)
      (let ((start (point)))
        (insert "> **bold**")
        (font-lock-ensure)
        (should (memq 'markdown-ts-bold
                      (get-text-property (+ start 4) 'face)))
        (should-not (text-property-not-all start (point-max) 'invisible nil))
        (opencode--replay-input "")
        (opencode-session-test--refontify)
        ;; replaying it showed another prompt before it
        (setq start (save-excursion
                      (goto-char (point-min))
                      (search-forward "> **bold**")
                      (match-beginning 0)))
        (should (memq 'markdown-ts-bold
                      (get-text-property (+ start 4) 'face)))
        (should (eq show (not (get-char-property (+ start 2) 'invisible))))
        ;; the prompt before it stays hidden
        (should (get-char-property (1- start) 'invisible))
        (should (opencode-session-test--margin-p start))))))

(ert-deftest opencode-session-before-first-prompt-test ()
  "Fork and revert refuse, without a request, before the first prompt."
  (with-opencode-session-test-buffer
    (opencode--output "logo ❯\n\n")
    (opencode--replay-input "hi" "msg_1")
    (opencode--output "reply\n\n")
    (opencode--show-prompt)
    (cl-letf (((symbol-function 'opencode-api--request)
               (lambda (&rest _) (ert-fail "Unexpected api request"))))
      (let ((text (buffer-string)))
        (dolist (pos (list (point-min) 3))
          (goto-char pos)
          (should-error (opencode--user-message-id-at-point) :type 'user-error)
          (should-error (opencode-fork-session) :type 'user-error)
          (should-error (opencode-revert-message) :type 'user-error)
          (should-error (opencode-ediff-turn) :type 'user-error)
          (should (equal-including-properties (buffer-string) text)))))))

(ert-deftest opencode-session-user-message-id-at-point-test ()
  "The user message at point is the one its prompt's sent input is marked with.
Shell commands, sent input not yet given its id, and the unsent input
have none, even if copied from sent input, as after a revert."
  (with-opencode-session-test-buffer
    (opencode--replay-input "hi" "msg_1")
    (opencode--output "reply\n\n")
    (opencode--replay-input "!ls" 'shell)
    (opencode--output "file\n\n")
    (opencode--replay-input "pending")
    (opencode--show-prompt)
    (insert (propertize "unsent" 'opencode-user-message "msg_1"))
    (cl-flet ((id-at (text)
                (goto-char (point-min))
                (search-forward text)
                (condition-case err
                    (opencode--user-message-id-at-point)
                  (user-error (cadr err)))))
      (should (equal "msg_1" (id-at "hi")))
      (should (equal "msg_1" (id-at "reply")))
      (should (equal (format-message "Can't do that to a shell command") (id-at "!ls")))
      (should (equal (format-message "Can't do that to a shell command") (id-at "file")))
      (should (equal "No user message at point (not yet sent)" (id-at "pending")))
      (should (equal "No user message at point" (id-at "unsent"))))))

(ert-deftest opencode-session-send-empty-input-test ()
  "Don't send empty input, from the prompt or from an empty line above it."
  (with-opencode-session-test-buffer
    (let* ((sent nil)
           (comint-input-sender (lambda (_proc string) (push string sent))))
      (opencode--output "reply\n\n")
      (opencode--show-prompt)
      (let ((text (buffer-string)))
        (opencode-send-input)
        (goto-char (point-min))
        (forward-line 1)
        (opencode-send-input)
        (should (equal (buffer-string) text))
        (should-not sent))
      (goto-char (point-max))
      (insert "hi")
      (opencode-send-input)
      (should (equal sent '("hi"))))))

(ert-deftest opencode-session-keys-test ()
  "Queueing input and backgrounding jobs have their keys."
  (should (eq (keymap-lookup opencode-session-mode-map "C-<return>")
              'opencode-queue-input))
  (should (eq (keymap-lookup opencode-session-mode-map "C-c C-b")
              'opencode-background-all-jobs)))

(ert-deftest opencode-session-label-test ()
  "Show the label name, and send it as code along with the label's part."
  (dolist (case '(("AGENTS.md" . "`AGENTS.md`")
                  ("a`b" . "``a`b``")
                  ("`x`" . "`` `x` ``")))
    (with-opencode-session-test-buffer
      (opencode--output "Hi!\n\n")
      (opencode--show-prompt)
      (let ((start (point))
            (part (list (cons 'name (car case)))))
        (insert "see ")
        (opencode--insert-label (car case) part)
        (insert " now")
        (font-lock-ensure)
        (should (equal (car case)
                       (get-char-property (+ start 4) 'display)))
        (should (equal (cons (concat "see " (cdr case) " now") (list part))
                       (opencode--input-text-and-parts start (point))))
        (delete-region (+ start 4) (+ start 5))
        (should (equal (cons "see  now" nil)
                       (opencode--input-text-and-parts start (point))))))))

(ert-deftest opencode-session-label-typing-test ()
  "Text typed right after a label is sent as text, not as copies of the label."
  (with-opencode-session-test-buffer
    (opencode--output "Hi!\n\n")
    (opencode--show-prompt)
    (let ((start (point))
          (part '((name . "AGENTS.md"))))
      (opencode--insert-label "AGENTS.md" part)
      (dolist (char (string-to-list "hi"))
        (let ((last-command-event char))
          (self-insert-command 1)))
      (should (equal (cons "`AGENTS.md`hi" (list part))
                     (opencode--input-text-and-parts start (point)))))))

(ert-deftest opencode-session-prompt-input-test ()
  "A sent prompt's input is copied editable and with working labels."
  (with-opencode-session-test-buffer
    (opencode--output "Hi!\n\n")
    (opencode--show-prompt)
    (let ((part '((name . "AGENTS.md"))))
      (insert "see ")
      (opencode--insert-label "AGENTS.md" part)
      (insert " now")
      (let ((comint-input-sender #'opencode--highlight-input))
        (comint-send-input))
      (opencode--output "Reply\n\n")
      (let ((input (save-excursion
                     (search-backward "Reply")
                     (opencode--prompt-input))))
        (should (equal "see ￼ now" (substring-no-properties input)))
        (should-not (text-property-not-all 0 4 'read-only nil input))
        (should-not (get-text-property 4 'read-only input))
        (opencode--show-prompt)
        (goto-char (point-max))
        (let ((start (point)))
          (insert input)
          (should (equal (cons "see `AGENTS.md` now" (list part))
                         (opencode--input-text-and-parts start (point)))))))))

(ert-deftest opencode-session-prompt-input-replayed-test ()
  "A replayed prompt's input is copied without the newline replay adds."
  (with-opencode-session-test-buffer
    (opencode--output "Hi!\n\n")
    (opencode--replay-input "line one\nline two")
    (opencode--output "Reply\n\n")
    (dolist (text '("Reply" "line two"))
      (save-excursion
        (search-backward text)
        (should (equal "line one\nline two" (opencode--prompt-input)))))))

(ert-deftest opencode-session-request-background-test ()
  "A sent request gets a subtle background, empty input none."
  (with-opencode-session-test-buffer
    (opencode--output "Hi!\n\n")
    (opencode--replay-input "line one\nline two")
    (let ((background-p
           (lambda (pos)
             (cl-some (lambda (ov)
                        (and (eq (overlay-get ov 'face)
                                 'opencode-request-background)
                             (= (overlay-start ov) comint-last-input-start)
                             (= (overlay-end ov) comint-last-input-end)))
                      (overlays-at pos)))))
      (should (funcall background-p comint-last-input-start))
      (should (funcall background-p (1- comint-last-input-end))))
    (opencode--replay-input "")
    (should-not (cl-some (lambda (ov)
                           (eq (overlay-get ov 'face)
                               'opencode-request-background))
                         (overlays-in comint-last-input-start
                                      comint-last-input-end)))))

(ert-deftest opencode-session-imenu-test ()
  "Imenu indexes sent user messages by their first line, not unsent input."
  (with-opencode-session-test-buffer
    (opencode--output "# Heading\n\n")
    (opencode--replay-input "first")
    (opencode--output "## Reply heading\n\n")
    (opencode--replay-input "\nsecond line one\nline two")
    (opencode--output "Reply\n\n")
    (opencode--show-prompt)
    (insert "unsent")
    (let ((imenu-use-markers nil)
          (index (funcall imenu-create-index-function)))
      (should (equal '("1: first" "2: second line one") (mapcar #'car index)))
      (goto-char (cdr (nth 1 index)))
      (should (looking-at-p "\nsecond line one")))))

(ert-deftest opencode-session-project-tags-test ()
  "Tags complete from the project's TAGS file, leaving global tables alone."
  (let* ((root (make-temp-file "opencode-tags" t))
         (tags (expand-file-name "TAGS" root))
         (global (expand-file-name "OTHER-TAGS" root))
         (etags-regen-mode nil)
         (tags-file-name global)
         (tags-table-list (list global))
         tags-table-computed-list tags-table-computed-list-for
         tags-table-list-pointer tags-table-list-started-at
         tags-table-set-list)
    (unwind-protect
        (progn
          (with-opencode-session-test-buffer
            (setq opencode--project-root root)
            (opencode--use-project-tags)
            (should-not (local-variable-p 'tags-file-name)))
          (with-temp-file tags
            (insert "\f\nfoo.el,60\n"
                    "(defun opencode-tags-test-symbol \x7f"
                    "opencode-tags-test-symbol\x011,0\n"))
          (with-opencode-session-test-buffer
            (setq opencode--project-root root)
            (opencode--use-project-tags)
            (should (equal tags tags-file-name))
            (should (equal (list tags) tags-table-list))
            (insert "opencode-tags-test-sy")
            (pcase-let ((`(,beg ,end ,table . ,_)
                         (tags-completion-at-point-function)))
              (should (equal '("opencode-tags-test-symbol")
                             (all-completions (buffer-substring beg end)
                                              table)))))
          (should (equal global tags-file-name))
          (should (equal (list global) tags-table-list)))
      (when-let* ((buffer (find-buffer-visiting tags)))
        (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest opencode-session-diff-refinement-test ()
  "Refine entire synthetic hunks without touching input or earlier output."
  (with-opencode-session-test-buffer
    (let ((diff-refine 'font-lock))
      (opencode--output "Earlier output\n")
      (insert "pending input")
      (opencode--insert-tool-block
       "patch"
       '((patchText . "*** Begin Patch\n*** Update File: example.el\n@@\n-old first value\n-old second value\n+new first value\n+new second value\n@@\n-before last value\n+after last value\n*** End Patch")))
      (opencode-session-test--refontify)
      (should (equal "pending input"
                     (buffer-substring-no-properties (process-mark process)
                                                     (point-max))))
      (save-excursion
        (goto-char (point-min))
        (should-not (get-char-property (point) 'invisible))
        (dolist (change '(("old second" . diff-refine-removed)
                          ("new second" . diff-refine-added)
                          ("before last" . diff-refine-removed)
                          ("after last" . diff-refine-added)))
          (search-forward (car change))
          (should (cl-some
                   (lambda (overlay)
                     (eq (overlay-get overlay 'face) (cdr change)))
                   (overlays-at (match-beginning 0)))))
        (goto-char (point-min))
        (while (search-forward "@@ -0 +0 @@" nil t)
          (should (get-char-property (match-beginning 0) 'invisible)))))))

(ert-deftest opencode-session-diff-line-background-test ()
  "Show diff faces' backgrounds, keeping the code block background elsewhere."
  (with-opencode-session-test-buffer
    (opencode--output "```diff\n-old\n+new\n```\n\n```python\nx = 1\n```\n\n")
    (opencode-session-test--refontify)
    (cl-flet ((check-diff-faces ()
                (dolist (change '(("old" . diff-removed)
                                  ("new" . diff-added)))
                  (goto-char (point-min))
                  (search-forward (car change))
                  (let ((face (get-char-property (1- (point)) 'face)))
                    (should (memq (cdr change) (ensure-list face)))))))
      (check-diff-faces)
      ;; A chunk with only a fence line resets the overlay it doesn't touch.
      (dolist (fence '("```diff" "+new\n```"))
        (goto-char (point-min))
        (search-forward fence)
        (opencode--fontify-markdown (pos-bol) (pos-eol))
        (check-diff-faces)))
    (goto-char (point-min))
    (search-forward "x = 1")
    (should (eq 'markdown-ts-code-block-markup-hidden
                (get-char-property (1- (point)) 'face)))))

(ert-deftest opencode-session-hidden-fence-lines-test ()
  "Hide whole fence lines, including their newlines."
  (with-opencode-session-test-buffer
    (opencode--output "Text:\n\n```python\nx = 1\n```\n\nAfter\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "```python")
    (should (get-char-property (pos-bol) 'invisible))
    (should (get-char-property (pos-eol) 'invisible))
    (search-forward "```")
    (should (get-char-property (pos-eol) 'invisible))
    (search-forward "After")
    (should-not (get-char-property (1- (pos-bol)) 'invisible))))

(ert-deftest opencode-session-input-after-hidden-fence-test ()
  "Input typed after a hidden closing fence isn't hidden with it."
  (with-opencode-session-test-buffer
    (opencode--output "```bash\nsleep 10\n```\n")
    (font-lock-ensure)
    (should (get-char-property (1- (point-max)) 'invisible))
    (goto-char (point-max))
    (let ((last-command-event ?x))
      (self-insert-command 1))
    (should-not (get-char-property (1- (point-max)) 'invisible))))

(ert-deftest opencode-session-copy-hidden-fence-test ()
  "Copying from a hidden opening fence drops it, unless the whole block is copied."
  (with-opencode-session-test-buffer
    (opencode--output "```python\nx = 1\ny = 2\n```\n\nAfter\n")
    (font-lock-ensure)
    (let ((start (point-min)))
      (goto-char start)
      (search-forward "y = 2\n")
      (should (equal (substring-no-properties
                      (filter-buffer-substring start (point)))
                     "x = 1\ny = 2\n"))
      (search-forward "```\n")
      (should (equal (substring-no-properties
                      (filter-buffer-substring start (point)))
                     "```python\nx = 1\ny = 2\n```\n")))))

(ert-deftest opencode-session-yank-code-block-test ()
  "Copy only code from a fenced block, including embedded fences."
  (with-opencode-session-test-buffer
    (insert (opencode--fenced-block "```\ntext\n" "text") "\n")
    (goto-char (point-min))
    (search-forward "text" nil nil 2)
    (opencode-yank-code-block)
    (should (equal (current-kill 0 t) "```\ntext\n"))))

(defun opencode-session-test--table-displays (&optional properties)
  "Return the display strings of the rendered table rows, in buffer order.
Keep their text properties if PROPERTIES is non-nil."
  (mapcar (lambda (overlay)
            (let ((display (overlay-get overlay 'display)))
              (if properties display (substring-no-properties display))))
          (sort (seq-filter (lambda (overlay) (overlay-get overlay 'opencode-table))
                            (overlays-in (point-min) (point-max)))
                :key #'overlay-start)))

(ert-deftest opencode-session-completed-tables-test ()
  "Render completed streamed tables once without disturbing pending input."
  (with-opencode-session-test-buffer
    (let ((render (symbol-function 'opencode--render-table))
          (calls 0))
      (cl-letf (((symbol-function 'opencode--render-table)
                 (lambda (table)
                   (cl-incf calls)
                   (funcall render table))))
        (insert "pending input")
        (let ((table "| File | Value |\n| :--- | ---: |\n| `opencode-sessions.el` | 7 |\n"))
          (opencode-session-test--delta 'text table)
          (should (= calls 0))
          ;; An incomplete following line cannot yet establish the boundary.
          (opencode-session-test--delta 'text "# Following")
          (should (= calls 0))
          (opencode-session-test--delta 'text " prose.\n")
          (should (= calls 1))
          ;; The text stays the received Markdown, displayed as a box.
          (should (string-suffix-p (concat "\n" table "# Following prose.\n")
                                   (opencode-session-test--output)))
          (should (equal (opencode-session-test--table-displays)
                         '("┌──────────────────────┬───────┐\n│ File                 │ Value │"
                           "├──────────────────────┼───────┤"
                           "│ opencode-sessions.el │     7 │\n└──────────────────────┴───────┘"))))
        (should (equal (buffer-substring-no-properties
                        (process-mark process) (point-max))
                       "pending input"))
        (should (= (point) (point-max)))
        (save-excursion
          (goto-char (point-min))
          (search-forward "opencode-sessions.el")
          (should (button-at (1- (point)))))
        ;; A fenced table is code and must never be rendered.
        (opencode-session-test--delta
         'text "\n```markdown\n| Code | Value |\n| --- | --- |\n| x | y |\n```\n\n")
        (should (= calls 1))
        ;; A blank line completes a table before the text part ends.
        (opencode-session-test--delta
         'text "| Name | Value |\n| --- | --- |\n| x | y |\n\n")
        (should (= calls 2))
        (opencode-session-test--delta 'text "More prose.\n\n")
        (should (= calls 2))
        ;; Flush a final table without a trailing newline on part completion.
        (opencode-session-test--delta
         'text "| Last | Value |\n| --- | --- |\n| x | y |")
        (should (= calls 2))
        (opencode-session-test--ended 'text "ignored, as the block had deltas")
        (should (= calls 3))
        (should-not opencode--table-scan-marker)
        (should (eq (char-before (process-mark process)) ?|))
        (should (equal (buffer-substring-no-properties
                        (process-mark process) (point-max))
                       "pending input"))))))

(ert-deftest opencode-session-table-wrap-test ()
  "Tables wider than the window wrap their widest cells, and rewrap on resize."
  (with-opencode-session-test-buffer
    (let ((fill-column 80))
      (opencode-session-test--delta
       'text (concat "| Option | Description |\n| --- | :-: |\n"
                     "| a | The base URL of the server the client connects to |\n\n"))
      ;; It fits, so isn't wrapped.
      (should (equal (nth 2 (opencode-session-test--table-displays))
                     (concat "│ a      │ The base URL of the server the client connects to │\n"
                             "└────────┴───────────────────────────────────────────────────┘")))
      (setq fill-column 30)
      (opencode--rerender-tables)
      (let ((displays (opencode-session-test--table-displays)))
        (should (equal (nth 2 displays)
                       (concat "│ a      │  The base URL of  │\n"
                               "│        │  the server the   │\n"
                               "│        │  client connects  │\n"
                               "│        │        to         │\n"
                               "└────────┴───────────────────┘")))
        ;; Every line of the box is exactly as wide as is available.
        (should (equal (delete-dups
                        (mapcar #'string-width
                                (split-string (string-join displays "\n") "\n")))
                       '(30)))))))

(ert-deftest opencode-session-table-markdown-test ()
  "Table cells display their Markdown with its markup hidden."
  (with-opencode-session-test-buffer
    (opencode-session-test--delta
     'text "| A | B |\n| --- | --- |\n| `code` | **bold** [link](http://x.y) `a \\| b` |\n\n")
    (let ((row (car (split-string (nth 2 (opencode-session-test--table-displays t))
                                  "\n"))))
      (should (equal (substring-no-properties row) "│ code │ bold link a | b │"))
      (should (memq 'markdown-ts-code-span
                    (ensure-list (get-text-property (string-search "code" row) 'face row))))
      (should (memq 'markdown-ts-bold
                    (ensure-list (get-text-property (string-search "bold" row) 'face row)))))))

(ert-deftest opencode-session-table-button-test ()
  "File references in rendered tables can be clicked."
  (with-opencode-session-test-buffer
    (opencode-session-test--delta
     'text "| File | Line |\n| --- | --- |\n| `opencode-sessions.el:3` | 3 |\n\n")
    (let* ((display (nth 2 (opencode-session-test--table-displays t)))
           (index (string-search "opencode-sessions.el" display))
           visited)
      (should (eq (get-text-property index 'keymap display) button-map))
      (should (eq (get-text-property index 'mouse-face display) 'highlight))
      (cl-letf (((symbol-function 'opencode--visit-file-location)
                 (lambda (location) (setq visited location))))
        (save-window-excursion
          (switch-to-buffer (current-buffer))
          (push-button `(mouse-2 (,(selected-window) 1 (0 . 0) 0
                                  (,display . ,(1+ index)))))))
      (should (equal (cdr visited) 3))
      (should (string-suffix-p "/opencode-sessions.el" (car visited))))))

(ert-deftest opencode-session-table-cell-text-test ()
  "Cell widths ignore hidden markup, and long words are broken."
  (with-opencode-session-test-buffer
    (insert "**ab**")
    (put-text-property (point-min) (+ (point-min) 2) 'invisible t)
    (put-text-property (- (point-max) 2) (point-max) 'invisible t)
    (should (equal (opencode--table-cell-text (point-min) (point-max)) "ab")))
  (should (equal (opencode--table-wrap "abcdefghij kl" 4) '("abcd" "efgh" "ij" "kl")))
  (should (equal (opencode--table-wrap "" 4) '("")))
  (should (equal (opencode--table-column-widths '(3 50 20) 40) '(3 18 18))))

(ert-deftest opencode-session-reasoning-leading-newline-test ()
  "A streamed reasoning part starting with a newline adds no blank line or margin."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (opencode-session-test--delta 'reasoning "\n")
    (opencode-session-test--delta 'reasoning "Thinking")
    (should (equal (opencode-session-test--output)
                   "request\n\n💭 Thinking…\nThinking"))
    (goto-char (point-min))
    (search-forward "💭 Thinking…")
    (let ((eol (pos-eol)))
      (dolist (pos (number-sequence (point-min) eol))
        (should-not (opencode-session-test--margin-p pos))))
    (search-forward "Thinking")
    (should (opencode-session-test--margin-p (match-beginning 0)))))

(ert-deftest opencode-session-output-test ()
  "Output goes before pending input, is read-only, and isn't a prompt."
  (with-opencode-session-test-buffer
    (let ((comint-prompt-read-only t))
      (opencode--output "hello world\nsec")
      (goto-char (point-max))
      (insert "typed")
      (goto-char (process-mark process))
      (opencode--output "ond")
      (should (equal (buffer-string) "hello world\nsecondtyped"))
      ;; Point at the process mark follows the output.
      (should (= (point) (process-mark process) 19))
      (should (eq (get-text-property 1 'field) 'output))
      (should-not (get-text-property 19 'field))
      ;; Unlike comint's, the last output line isn't highlighted as a prompt.
      (should-not (get-text-property 14 'font-lock-face))
      ;; Output can't be edited, even within it, but input can be typed.
      (dolist (pos '(1 4 13 14))
        (goto-char pos)
        (should-error (insert "X") :type 'text-read-only))
      (goto-char (process-mark process))
      (should-error (delete-char -1) :type 'text-read-only)
      (insert "X")
      (should (equal (buffer-string) "hello world\nsecondXtyped")))))

(ert-deftest opencode-session-follow-output-test ()
  "Windows following output keep its end on their last line, others are left."
  (with-opencode-session-test-buffer
    (save-window-excursion
      (let ((window (selected-window))
            (comint-scroll-show-maximum-output t))
        (cl-flet ((output (string)
                    (opencode--output string)
                    ;; as redisplay would
                    (run-hook-with-args 'pre-redisplay-functions window))
                  (shown-lines ()
                    (count-screen-lines (window-start window) (point-max) nil window)))
          (set-window-buffer window (current-buffer))
          ;; Just shown, so it isn't scrolled yet.
          (output "first\n")
          (should (= (window-start window) (point-min)))
          (output (mapconcat (lambda (i) (format "line %d\n" i))
                             (number-sequence 1 100)))
          (should (= (shown-lines) (1- (window-body-height window))))
          ;; Folding output above the prompt doesn't leave it halfway up.
          (let ((start (save-excursion (forward-line -50) (pos-eol))))
            (opencode--fold start))
          (opencode--show-prompt)
          (run-hook-with-args 'pre-redisplay-functions window)
          (should (= (shown-lines) (window-body-height window)))
          ;; A window whose point was moved off the end isn't scrolled.
          (forward-line -30)
          (let ((start (window-start window)))
            (output "more\n")
            (should (= (window-start window) start))))))))

(ert-deftest opencode-session-keep-point-out-of-prompt-test ()
  "A command leaving point in the invisible prompt, like evil's `G', can type.
Point there looks like it's at the input, but is before the read-only prompt."
  (with-opencode-session-test-buffer
    (opencode--output "answer\n\n")
    (opencode--show-prompt)
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (let ((overriding-local-map
             (define-keymap "<f12>" (lambda ()
                                      (interactive)
                                      (goto-char (car opencode--prompt))))))
        (execute-kbd-macro [f12])
        (should (= (point) (cdr opencode--prompt)))
        (execute-kbd-macro "x")
        (should (equal (buffer-substring-no-properties (cdr opencode--prompt) (point-max))
                       "x"))))))

(ert-deftest opencode-session-folding-test ()
  "Fold reasoning, edit diffs and tool output, but not user shell output."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(shell-non-zero error))
          (comint-prompt-read-only t)
          (edit opencode-session-test--edit)
          (grep '((pattern . "foo")))
          (shell '((command . "ls")))
          (agent-shell '((command . "uname")))
          (eval '((code . "(progn\n  nil)"))))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "Thinking\nmore thoughts")
      (should-not (opencode-session-test--folded-p "Thinking"))
      (opencode-session-test--tool "edit" "running" edit)
      (should (opencode-session-test--folded-p "Thinking"))
      (should (opencode-session-test--folded-p "edit opencode-sessions.el:"))
      (opencode-session-test--tool "edit" "completed" edit "Edit applied")
      (should-not (string-search "Edit applied" (buffer-string)))
      ;; Parallel calls: each output goes after its own call.
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "shell" "running" shell)
      (opencode-session-test--tool "shell" "running" agent-shell nil "agent-shell")
      (opencode-session-test--tool "eval" "running" eval)
      (opencode-session-test--tool "grep" "completed" grep "a.el:1\nb.el:2")
      (opencode-session-test--tool "shell" "completed" shell "ls-file")
      (opencode-session-test--tool "shell" "completed" agent-shell "agent-file"
                                   "agent-shell")
      (opencode-session-test--tool "eval" "completed" eval "result")
      (should (opencode-session-test--folded-p "grep `foo`"))
      (should (opencode-session-test--folded-p "\nls"))
      (should (opencode-session-test--folded-p "\nuname"))
      (should (opencode-session-test--folded-p "  nil)"))
      (should-not (opencode-session-test--folded-p "eval\n"))
      (should (string-suffix-p
               (concat "grep `foo`\n```text\na.el:1\nb.el:2\n```\n\n"
                       "```bash\nls\n```\n```text\nls-file\n```\n\n"
                       "```bash\nuname\n```\n```text\nagent-file\n```\n\n"
                       "eval\n(progn\n  nil)\n```text\nresult\n```\n")
               (opencode-session-test--output)))
      (should (eq (get-text-property (point-min) 'field) 'output))
      (goto-char (point-min))
      (search-forward "b.el")
      (should (eq (get-text-property (point) 'field) 'output))
      (should (get-text-property (point) 'read-only))
      (opencode-session-test--delta 'text "Done.")
      (should (opencode-session-test--folded-p "Thinking"))
      (should (opencode-session-test--folded-p "edit opencode-sessions.el:"))
      ;; A user's shell command output isn't folded.
      (opencode--output "\n\n")
      (opencode--insert-shell-output "user-file" nil)
      (goto-char (point-min))
      (search-forward "user-file")
      (should-not (invisible-p (1- (point))))
      ;; Toggle a fold from its header line.
      (goto-char (point-min))
      (search-forward "Thinking")
      (hs-toggle-hiding)
      (should-not (opencode-session-test--folded-p "Thinking"))
      (hs-toggle-hiding)
      (should (opencode-session-test--folded-p "Thinking"))
      ;; Refold from inside an expanded body.
      (hs-toggle-hiding)
      (search-forward "more")
      (hs-toggle-hiding)
      (should (opencode-session-test--folded-p "Thinking"))
      ;; Outside any fold, toggling does nothing.
      (goto-char (point-min))
      (hs-toggle-hiding)
      (should (opencode-session-test--folded-p "Thinking")))))

(defun opencode-session-test--fold-label (text)
  "Return the label of the fold whose first line contains TEXT."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (overlay-get (seq-find (lambda (ov) (overlay-get ov 'hs))
                           (overlays-in (pos-eol) (1+ (pos-eol))))
                 'before-string)))

(ert-deftest opencode-session-fold-label-test ()
  "Fold labels count visible lines, not the fence lines Markdown hides."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (grep '((pattern . "foo")))
          (shell '((command . "ls")))
          (eval '((code . "(progn\n  nil)"))))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "Thinking\nmore thoughts")
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "shell" "running" shell)
      (opencode-session-test--tool "eval" "running" eval)
      (opencode-session-test--tool "grep" "completed" grep "a.el:1\nb.el:2")
      (opencode-session-test--tool "shell" "completed" shell "ls-file")
      (opencode-session-test--tool "eval" "completed" eval "result")
      (dolist (fold '(("Thinking" . "2 lines")
                      ("grep `foo`" . "2 lines")
                      ("\nls" . "1 line")
                      ("  nil)" . "1 line")))
        (let ((label (opencode-session-test--fold-label (car fold))))
          (should (string-match-p (format "\\` %s\\b" (cdr fold)) label))
          ;; The count stays clickable, like the ellipsis after it.
          (should (get-text-property 1 'keymap label)))))))

(ert-deftest opencode-session-shown-outputs-test ()
  "`opencode-shown-outputs' picks what starts unfolded; all of it can be folded."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(reasoning grep edit))
          (patch '((patchText . "*** Update File: a.el\n@@\n-old\n+new"))))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "Thinking\nmore thoughts")
      (opencode-session-test--tool "edit" "running" opencode-session-test--edit)
      (opencode-session-test--tool "patch" "running" patch)
      (opencode-session-test--tool "grep" "running" '((pattern . "foo")))
      (opencode-session-test--tool "glob" "running" '((pattern . "*.el")))
      (opencode-session-test--tool "grep" "completed" '((pattern . "foo"))
                                   "a.el:1\nb.el:2")
      (opencode-session-test--tool "glob" "completed" '((pattern . "*.el"))
                                   "a.el\nb.el")
      (should-not (opencode-session-test--folded-p "Thinking"))
      (should-not (opencode-session-test--folded-p "edit opencode-sessions.el:"))
      (should (opencode-session-test--folded-p "patch:"))
      (should-not (opencode-session-test--folded-p "grep `foo`"))
      (should (opencode-session-test--folded-p "glob `*.el`"))
      ;; Shown blocks can still be folded, and unfolded again.
      (dolist (header '("Thinking" "edit opencode-sessions.el:" "grep `foo`"))
        (goto-char (point-min))
        (search-forward header)
        (hs-toggle-hiding)
        (should (opencode-session-test--folded-p header))
        (hs-toggle-hiding)
        (should-not (opencode-session-test--folded-p header))))))

(ert-deftest opencode-session-shown-outputs-shell-test ()
  "`shell-non-zero' shows only failed commands, `shell' shows all of them."
  (with-opencode-session-test-buffer
    (let ((run (lambda (command output exit)
                 (let ((input `((command . ,command))))
                   (opencode-session-test--tool "shell" "running" input nil command)
                   (opencode-session-test--tool "shell" "completed" input output
                                                command exit)))))
      (opencode--output "request\n\n")
      (let ((opencode-shown-outputs '(shell-non-zero)))
        (funcall run "good" "out1" 0)
        (funcall run "bad" "out2" 1)
        (funcall run "killed" "out3" nil))
      (let ((opencode-shown-outputs '(shell)))
        (funcall run "good2" "out5" 0))
      (let ((opencode-shown-outputs nil))
        (funcall run "bad2" "out6" 1))
      ;; Each search stops at the first match, before any later "2" command.
      (should (opencode-session-test--folded-p "\ngood"))
      (should-not (opencode-session-test--folded-p "\nbad"))
      (should (opencode-session-test--folded-p "\nkilled"))
      (should-not (opencode-session-test--folded-p "\ngood2"))
      (should (opencode-session-test--folded-p "\nbad2"))
      ;; Only non-zero exits are styled as errors.
      (should (opencode-session-test--error-styled-p "out2"))
      (should-not (opencode-session-test--error-styled-p "out5")))))

(ert-deftest opencode-session-shown-outputs-replay-test ()
  "Replayed reasoning follows `opencode-shown-outputs'."
  (with-opencode-session-test-buffer
    (let ((replay
           (lambda (text)
             (opencode--replay-session-messages
              (list (opencode-session-test--assistant
                     `(((type . "reasoning")
                        (text . ,(concat text "\nmore thoughts"))))))))))
      (let ((opencode-shown-outputs '(reasoning)))
        (funcall replay "Shown"))
      (let ((opencode-shown-outputs nil))
        (funcall replay "Hidden"))
      (should-not (opencode-session-test--folded-p "Shown"))
      (should (opencode-session-test--folded-p "Hidden")))))

(ert-deftest opencode-session-hidden-reasoning-test ()
  "Hidden reasoning is omitted while streaming and replaying."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(reasoning))
          (opencode-hidden-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "Thinking\nmore thoughts")
      (opencode-session-test--ended 'reasoning "Thinking\nmore thoughts")
      (opencode-session-test--delta 'text "Answer")
      (should-not (string-search "Thinking" (buffer-string)))
      (should (equal "request\n\nAnswer" (opencode-session-test--output)))
      (should-not (seq-some (lambda (key) (eq (car key) 'reasoning))
                            opencode--blocks-with-output))))
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(reasoning))
          (opencode-hidden-outputs '(reasoning)))
      (opencode--replay-session-messages
       (list (opencode-session-test--assistant
              '(((type . "reasoning") (text . "Hidden thoughts"))
                ((type . "text") (text . "Visible answer"))))))
      (should-not (string-search "Hidden thoughts" (buffer-string)))
      (should (string-search "Visible answer" (buffer-string))))))

(ert-deftest opencode-session-hidden-reasoning-thinking-line-test ()
  "Hidden reasoning shows a transient thinking status line while the model works, persisting through hidden tool calls and further reasoning until unhidden output arrives or the turn ends."
  ;; The started event shows it, and deltas neither duplicate it nor show thoughts.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode--handle-message
       '((type . "session.reasoning.started")
         (data . ((sessionID . "session")
                  (assistantMessageID . "message")
                  (ordinal . 0)))))
      (should (equal "request\n\n💭 Thinking…\n"
                     (opencode-session-test--output)))
      (goto-char (point-min))
      (search-forward "💭 Thinking…")
      (should (eq 'shadow (get-text-property (match-beginning 0)
                                             'font-lock-face)))
      (opencode-session-test--delta 'reasoning "secret")
      (should (equal "request\n\n💭 Thinking…\n"
                     (opencode-session-test--output)))
      (should-not (string-search "secret" (buffer-string)))
      (should (= 1 (how-many "💭 Thinking…" (point-min) (point-max))))
      (opencode-session-test--ended 'reasoning "secret")
      (should (equal "request\n\n💭 Thinking…\n"
                     (opencode-session-test--output)))
      (opencode-session-test--delta 'text "Answer")
      (should (equal "request\n\nAnswer" (opencode-session-test--output)))))
  ;; A hidden delta alone shows it, and starting the text block removes it.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "secret")
      (should (equal "request\n\n💭 Thinking…\n"
                     (opencode-session-test--output)))
      (opencode-session-test--delta 'text "Answer")
      (should (equal "request\n\nAnswer" (opencode-session-test--output)))))
  ;; Hidden tool calls and further hidden reasoning neither remove nor duplicate it.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(reasoning tool-calls)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "secret")
      (opencode-session-test--ended 'reasoning "secret")
      (opencode-session-test--tool "grep" "running" '((pattern . "foo")))
      (opencode-session-test--tool "grep" "completed" '((pattern . "foo")) "a.el:1")
      (should (equal "request\n\n💭 Thinking…\n" (opencode-session-test--output)))
      (opencode-session-test--delta 'reasoning "more")
      (should (= 1 (how-many "💭 Thinking…" (point-min) (point-max))))
      (opencode-session-test--delta 'text "Answer")
      (should (equal "request\n\nAnswer" (opencode-session-test--output)))))
  ;; A visible tool call removes it, as unhidden output arriving.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "secret")
      (opencode-session-test--ended 'reasoning "secret")
      (opencode-session-test--tool "grep" "running" '((pattern . "foo")))
      (should-not (string-search "💭 Thinking…" (opencode-session-test--output)))
      (should (string-search "grep" (opencode-session-test--output)))))
  ;; Ending the turn removes it.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "secret")
      (should (equal "request\n\n💭 Thinking…\n"
                     (opencode-session-test--output)))
      (opencode--end-turn)
      (should (equal "request\n\n" (opencode-session-test--output)))))
  ;; Shown reasoning ignores the started event; its heading waits for a delta.
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(reasoning))
          (opencode-hidden-outputs nil))
      (opencode--output "request\n\n")
      (opencode--handle-message
       '((type . "session.reasoning.started")
         (data . ((sessionID . "session")
                  (assistantMessageID . "message")
                  (ordinal . 0)))))
      (should (equal "request\n\n" (opencode-session-test--output)))
      (opencode-session-test--delta 'reasoning "Thought")
      (should (equal "request\n\n💭 Thinking…\nThought"
                     (opencode-session-test--output))))))

(ert-deftest opencode-session-hidden-tool-output-test ()
  "`tool-output' hides successful output but keeps calls and errors."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error))
          (opencode-hidden-outputs '(tool-output))
          (grep '((pattern . "foo")))
          (eval '((expression . "(car 1)"))))
      (opencode--output "request\n\n")
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "grep" "completed" grep "a.el:1")
      (opencode-session-test--tool "emacs_eval_elisp" "running" eval)
      (opencode-session-test--tool "emacs_eval_elisp" "error" eval "Wrong type")
      (should (string-search "grep `foo`" (buffer-string)))
      (should-not (string-search "a.el:1" (buffer-string)))
      (should (string-search "(car 1)" (buffer-string)))
      (should (opencode-session-test--error-styled-p "Wrong type")))
    (let ((opencode-shown-outputs '(error))
          (opencode-hidden-outputs '(tool-output error))
          (eval '((expression . "(car 2)"))))
      (opencode-session-test--tool "emacs_eval_elisp" "running" eval)
      (opencode-session-test--tool "emacs_eval_elisp" "error" eval
                                   "Wrong type 2")
      (should (string-search "(car 2)" (buffer-string)))
      (should-not (string-search "Wrong type 2" (buffer-string))))
    (let ((opencode-hidden-outputs '(error))
          (grep '((pattern . "ok"))))
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "grep" "completed" grep "ok-output")
      (should (string-search "ok-output" (buffer-string))))))

(ert-deftest opencode-session-hidden-tool-calls-test ()
  "Hidden tools, agents, and tool-calls omit calls and outputs."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs '(subagent grep))
          (subagent '((description . "do work") (agent . "explore")))
          (grep '((pattern . "foo")))
          (glob '((pattern . "*.el"))))
      (opencode--output "request\n\n")
      (opencode-session-test--tool "subagent" "running" subagent)
      (opencode-session-test--tool "subagent" "completed" subagent
                                   "agent-report")
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "grep" "completed" grep "grep-output")
      (opencode-session-test--tool "glob" "running" glob)
      (opencode-session-test--tool "glob" "completed" glob "glob-output")
      (should-not (string-search "Explore" (buffer-string)))
      (should-not (string-search "agent-report" (buffer-string)))
      (should-not (string-search "grep `foo`" (buffer-string)))
      (should-not (string-search "grep-output" (buffer-string)))
      (should (string-search "glob `*.el`" (buffer-string)))
      (should (string-search "glob-output" (buffer-string))))
    (let ((opencode-hidden-outputs '(agents))
          (subagent '((description . "other work") (agent . "explore"))))
      (opencode-session-test--tool "subagent" "running" subagent nil "other")
      (opencode-session-test--tool "subagent" "completed" subagent
                                   "other-report" "other")
      (should-not (string-search "other work" (buffer-string)))
      (should-not (string-search "other-report" (buffer-string))))
    (let ((opencode-hidden-outputs '(tool-calls))
          (shell '((command . "ls")))
          (grep '((pattern . "bar"))))
      (opencode--insert-shell-output "user-shell-output" nil)
      (opencode-session-test--tool "shell" "running" shell)
      (opencode-session-test--tool "shell" "completed" shell "ls-output")
      (opencode-session-test--tool "grep" "running" grep)
      (opencode-session-test--tool "grep" "completed" grep "grep-bar-output")
      (should (string-search "user-shell-output" (buffer-string)))
      (should-not (string-search "ls-output" (buffer-string)))
      (should-not (string-search "grep `bar`" (buffer-string)))
      (should-not (string-search "grep-bar-output" (buffer-string)))))
  (with-opencode-session-test-buffer
    (let ((opencode-hidden-outputs '(tool-calls)))
      (opencode--replay-session-messages
       (list (opencode-session-test--assistant
              '(((type . "tool") (id . "a") (name . "subagent")
                 (state . ((status . "completed")
                           (input . ((description . "hidden task")
                                     (agent . "explore")))
                           (content . (((type . "text")
                                        (text . "agent-report")))))))
                ((type . "tool") (id . "b") (name . "grep")
                 (state . ((status . "completed")
                           (input . ((pattern . "foo")))
                           (content . (((type . "text")
                                        (text . "grep-match")))))))
                ((type . "tool") (id . "c") (name . "todowrite")
                 (state . ((status . "completed")
                           (input . ((todos . (((content . "Do it")
                                                (status . "in_progress")))))))))))))
      (should-not (string-search "Explore" (buffer-string)))
      (should-not (string-search "agent-report" (buffer-string)))
      (should-not (string-search "grep `foo`" (buffer-string)))
      (should-not (string-search "grep-match" (buffer-string)))
      (should (equal '(((content . "Do it") (status . "in_progress")))
                     opencode-session-todos))))
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error))
          (opencode-hidden-outputs '(subagent tool-output)))
      (opencode--replay-session-messages
       (list (opencode-session-test--assistant
              '(((type . "tool") (id . "a") (name . "subagent")
                 (state . ((status . "completed")
                           (input . ((description . "hidden task")
                                     (agent . "explore")))
                           (content . (((type . "text")
                                        (text . "agent-report")))))))
                ((type . "tool") (id . "b") (name . "grep")
                 (state . ((status . "completed")
                           (input . ((pattern . "foo")))
                           (content . (((type . "text")
                                        (text . "grep-match")))))))
                ((type . "tool") (id . "c") (name . "emacs_eval_elisp")
                 (state . ((status . "error")
                           (input . ((expression . "(car 1)")))
                           (error . ((type . "unknown")
                                     (message . "Wrong type"))))))))))
      (should-not (string-search "Explore" (buffer-string)))
      (should-not (string-search "agent-report" (buffer-string)))
      (should (string-search "grep `foo`" (buffer-string)))
      (should-not (string-search "grep-match" (buffer-string)))
      (should (opencode-session-test--error-styled-p "Wrong type")))))

(ert-deftest opencode-session-replay-idle-test ()
  "Replayed failed and interrupted executions show an error."
  (with-opencode-session-test-buffer
    (opencode--replay-session-messages
     '(((id . "msg_1") (type . "idle") (outcome . "succeeded"))
       ((id . "msg_2") (type . "idle") (outcome . "failed")
        (error . ((type . "unknown") (message . "It broke"))))
       ((id . "msg_3") (type . "idle") (outcome . "interrupted"))))
    (should (opencode-session-test--error-face-p "It broke"))
    (should (opencode-session-test--error-face-p "Interrupted"))))

(ert-deftest opencode-session-replay-point-elsewhere-test ()
  "Replayed input goes after the prompt even if point is in earlier output.
Point can be left behind when reloading after clicking the older
messages button."
  (with-opencode-session-test-buffer
    (opencode--output "logo\n\n")
    (goto-char (point-min))
    (opencode--replay-session-messages
     '(((id . "msg_1") (type . "user") (text . "hello"))))
    (should (string-prefix-p "logo\n\n" (buffer-string)))
    (goto-char (point-min))
    (should (search-forward "❯ hello" nil t))
    (should (equal "msg_1" (get-text-property (1- (point))
                                              'opencode-user-message)))))

(ert-deftest opencode-session-replay-undo-test ()
  "Replay isn't recorded for undo, even if output resets the undo list.
Resetting it made `combine-change-calls' warn that it was truncated."
  (with-opencode-session-test-buffer
    (buffer-enable-undo)
    (opencode--output "logo\n\n")
    (let ((undo-list buffer-undo-list)
          (reset (lambda (&rest _) (setq buffer-undo-list nil)))
          messages)
      (should (consp undo-list))
      (advice-add 'opencode--output :after reset)
      (unwind-protect
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (push (apply #'format-message args) messages))))
            (opencode--replay-session-messages
             '(((id . "msg_1") (type . "user") (text . "hello"))
               ((id . "msg_2") (type . "idle") (outcome . "failed")
                (error . ((type . "unknown") (message . "It broke")))))))
        (advice-remove 'opencode--output reset))
      (should (opencode-session-test--error-face-p "It broke"))
      (should-not messages)
      (should (eq buffer-undo-list undo-list)))))

(ert-deftest opencode-session-tool-error-test ()
  "Failed calls show their error, including tools that normally hide output.
Unless `error' is not in `opencode-shown-outputs', when they start folded."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error))
          (eval '((expression . "(car 1)")))
          (folded-eval '((expression . "(car 2)"))))
      (opencode--output "request\n\n")
      (opencode-session-test--tool "emacs_eval_elisp" "running" eval)
      (opencode-session-test--tool "edit" "running" opencode-session-test--edit)
      (opencode-session-test--tool "emacs_eval_elisp" "error" eval "Wrong type")
      (opencode-session-test--tool "edit" "error" opencode-session-test--edit
                                   "oldString not found")
      (should-not (opencode-session-test--folded-p "(car 1)"))
      (should (opencode-session-test--error-styled-p "Wrong type"))
      ;; The edit's diff is folded, but its error stays visible below it.
      (should (opencode-session-test--folded-p "edit opencode-sessions.el:"))
      (should (opencode-session-test--error-styled-p "oldString not found"))
      (let ((opencode-shown-outputs nil))
        (opencode-session-test--tool "emacs_eval_elisp" "running" folded-eval nil "folded")
        (opencode-session-test--tool "emacs_eval_elisp" "error" folded-eval "Wrong type"
                                     "folded"))
      (should (opencode-session-test--folded-p "(car 2)")))))

(ert-deftest opencode-session-tool-error-replay-test ()
  "Replayed failed calls show their error."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error)))
      (opencode--replay-session-messages
       (list (opencode-session-test--assistant
              '(((type . "tool")
                 (id . "call")
                 (name . "emacs_eval_elisp")
                 (state . ((status . "error")
                           (input . ((expression . "(car 1)")))
                           (error . ((type . "unknown")
                                     (message . "Wrong type"))))))))))
      (should-not (opencode-session-test--folded-p "(car 1)"))
      (should (opencode-session-test--error-styled-p "Wrong type")))))

(ert-deftest opencode-conversation-tool-error-test ()
  "Exported conversations include the error of failed tool calls."
  (should (string-search
           "Error:\n\n```text\nWrong type\n```"
           (opencode--conversation-format-tool-item
            '((name . "emacs_eval_elisp")
              (state . ((status . "error")
                        (error . ((type . "unknown") (message . "Wrong type"))))))))))

(ert-deftest opencode-session-tool-json-output-test ()
  "Tool output that is a JSON object or array is fenced as JSON."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(execute)))
      (opencode-session-test--tool "execute" "completed" '((code . "a"))
                                   "{\"a\": [1, true]}" "c1")
      (opencode-session-test--tool "execute" "completed" '((code . "b"))
                                   "{not json" "c2")
      (should (string-search "```json\n{\n  \"a\": [\n    1,\n    true\n  ]\n}\n```"
                             (buffer-string)))
      (should (string-search "```text\n{not json\n```" (buffer-string))))))

(ert-deftest opencode-session-tool-output-margin-after-fenced-call-test ()
  "Output's margin covers a fenced call's closing fence, but only once it's there.
The first visible output line starts at that hidden fence."
  (with-opencode-session-test-buffer
    (let ((input '((code . "1 + 2")))
          (fence-margin-p
           (lambda ()
             (save-excursion
               (goto-char (point-min))
               (search-forward "1 + 2")
               (search-forward "```")
               (opencode-session-test--margin-p (match-beginning 0))))))
      (opencode--output "request\n\n")
      (opencode-session-test--tool "execute" "running" input)
      (should-not (funcall fence-margin-p))
      (opencode-session-test--tool "execute" "completed" input "3")
      (should (funcall fence-margin-p)))))

(ert-deftest opencode-session-history-table-rendering-test ()
  "Render replayed assistant tables, but not user requests and code fences."
  (with-opencode-session-test-buffer
    (let* ((table "| Name | Value |\n| --- | ---: |\n| x | y |")
           (fenced (concat "```markdown\n" table "\n```"))
           (messages
            `(((id . "msg_1") (type . "user") (text . ,table))
              ,(opencode-session-test--assistant
                `(((type . "text") (text . ,table))
                  ((type . "text") (text . ,fenced)))
                "msg_2"))))
      ;; Capture the request separately to verify it reaches the user
      ;; renderer without going through the table rendering path.
      (cl-letf (((symbol-function 'opencode--replay-user-request)
                 (lambda (message)
                   (opencode--output (alist-get 'text message))
                   (opencode--output "\n\n"))))
        (opencode--replay-session-messages messages))
      (let ((output (buffer-substring-no-properties (point-min) (point-max))))
        (should (equal output (concat table "\n\n" table "\n\n" fenced "\n"))))
      ;; Only the assistant's table, starting after the request's.
      (let ((overlays (seq-filter (lambda (overlay) (overlay-get overlay 'opencode-table))
                                  (overlays-in (point-min) (point-max)))))
        (should (= (length overlays) 3))
        (should (> (apply #'min (mapcar #'overlay-start overlays))
                   (length table))))
      (should (equal (car (last (opencode-session-test--table-displays)))
                     "│ x    │     y │\n└──────┴───────┘"))
      (should-not opencode--table-scan-marker)
      (should (= (process-mark process) (point-max))))))

(ert-deftest opencode-session-event-text-deltas-test ()
  "Text is output from its deltas, trimming only the start of the block."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (opencode-session-test--delta 'text "\n\n  Hello")
    (opencode-session-test--delta 'text " world\n")
    (opencode-session-test--ended 'text "\n\n  Hello world\n")
    (should (equal "request\n\nHello world\n" (opencode-session-test--output)))))

(ert-deftest opencode-session-event-only-ended-text-test ()
  "A block that only has final text, and no deltas, is output once."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (opencode-session-test--ended 'text "First.")
    (opencode-session-test--ended 'text "Second." 1)
    (opencode-session-test--ended 'text "  \n" 2)
    (should (equal "request\n\nFirst.\n\nSecond." (opencode-session-test--output)))))

(ert-deftest opencode-session-event-reasoning-then-text-test ()
  "Text and reasoning number their ordinals separately, so are different blocks."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(reasoning)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "thinking")
      (opencode-session-test--ended 'reasoning "thinking")
      (opencode-session-test--ended 'text "answer")
      (should (equal "request\n\n💭 Thinking…\nthinking\n\nanswer"
                     (opencode-session-test--output)))
      (should opencode-last-response-start))))

(ert-deftest opencode-session-reasoning-heading-test ()
  "Reasoning blocks start with a heading that stays visible when folded."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs nil))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "Thinking")
      (opencode-session-test--delta 'reasoning " more")
      (should (equal "request\n\n💭 Thinking…\nThinking more"
                     (opencode-session-test--output)))
      (goto-char (point-min))
      (search-forward "💭 Thinking…")
      (let ((heading (match-beginning 0)))
        (should (eq 'shadow (get-text-property heading 'font-lock-face)))
        (should-not (opencode-session-test--margin-p heading))
        (should-not (opencode-session-test--margin-p (pos-eol))))
      (search-forward "Thinking more")
      (should (opencode-session-test--margin-p (match-beginning 0)))
      ;; The heading is the fold's first line, so it stays visible.
      (opencode-session-test--delta 'text "Done.")
      (should (opencode-session-test--folded-p "💭 Thinking…"))))
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil)
          (opencode-hidden-outputs nil))
      (opencode--replay-session-messages
       (list (opencode-session-test--assistant
              '(((type . "reasoning") (text . "Thought\nmore"))))))
      (should (string-search "💭 Thinking…\nThought\nmore" (buffer-string)))
      (should (opencode-session-test--folded-p "💭 Thinking…")))))

(ert-deftest opencode-session-event-tool-failed-without-called-test ()
  "A tool call that fails with malformed input is never called, but still shown."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error)))
      (opencode--output "request\n\n")
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (name . "edit")))))
      (opencode-session-test--tool "edit" "error" nil "Malformed input" "call")
      (should (string-match-p "\\`request\n\nedit\n```text\nMalformed input\n```"
                              (opencode-session-test--output)))
      (should (opencode-session-test--error-styled-p "Malformed input")))))

(ert-deftest opencode-session-event-question-tool-dismissed-test ()
  "A dismissed question tool call shows its error."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(error)))
      (opencode--output "request\n\n")
      (opencode-session-test--tool
       "question" "running" opencode-session-test--questions nil "call")
      (opencode-session-test--tool "question" "error" nil "dismissed" "call")
      (should (string-search "❓ Three?\n```text\ndismissed\n```"
                             (opencode-session-test--output)))
      (should (opencode-session-test--error-styled-p "dismissed")))))

(ert-deftest opencode-session-event-question-after-reasoning-test ()
  "Reasoning before a question tool call is folded without the question."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(question)))
      (opencode--output "request\n\n")
      (opencode-session-test--delta 'reasoning "thinking")
      (opencode-session-test--tool
       "question" "running" opencode-session-test--questions nil "call")
      (opencode-session-test--delta 'reasoning "more thinking" 1)
      (should-not (invisible-p (save-excursion
                                 (goto-char (point-min))
                                 (search-forward "❓ One?")))))))

(ert-deftest opencode-session-event-shutdown-test ()
  "A shutdown goes back to a prompt without an error, unless it'll resume.
It resumes after the restart if the session's still active."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (opencode--output "request\n\n")
      (setq opencode-session-status "busy")
      (opencode--handle-message
       '((type . "session.execution.interrupted")
         (data . ((sessionID . "session") (reason . "shutdown")))))
      (should (equal opencode-session-status "idle"))
      (should (opencode-session-test--at-prompt-p))
      (should-not (string-search "Interrupted" (buffer-string)))))
  ;; A real shutdown leaves the drain running, to resume after the restart.
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api '((session . ((type . "running"))))
      (opencode--output "request\n\n")
      (setq opencode-session-status "busy")
      (opencode--handle-message
       '((type . "session.execution.interrupted")
         (data . ((sessionID . "session") (reason . "shutdown")))))
      (should (equal opencode-session-status "busy"))
      (should-not (opencode-session-test--at-prompt-p)))))

(ert-deftest opencode-session-event-server-clock-test ()
  "Turn times are on the server's clock, even when ours is off from it."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (setq opencode-buffer-connection opencode-default-connection)
      (let ((start (- (opencode--now-ms) 3600000)))
        (opencode--output "request\n\n")
        (opencode--handle-message
         `((type . "session.execution.started") (created . ,start)
           (data . ((sessionID . "session")))))
        (should (< (abs (- (opencode--server-now-ms) start)) 1000))
        (opencode--handle-message
         `((type . "session.execution.succeeded") (created . ,(+ start 5000))
           (data . ((sessionID . "session")))))
        (let ((turn (car opencode--turns)))
          (should (= start (opencode--turn-created turn)))
          (should (= (+ start 5000) (opencode--turn-ended turn))))))))

(ert-deftest opencode-session-event-selection-test ()
  "Selections made elsewhere are followed, and ours don't disturb local state."
  (with-opencode-session-test-buffer
    (setq opencode-session-agents (list '((id . "build") (name . "Build"))
                                        '((id . "plan") (name . "Plan")))
          opencode-session-agent (car opencode-session-agents)
          opencode--server-agent "build")
    (opencode--handle-message
     '((type . "session.agent.selected")
       (data . ((sessionID . "session") (agent . "plan")))))
    (should (equal "plan" (alist-get 'id opencode-session-agent)))
    (opencode--handle-message
     '((type . "session.model.selected")
       (data . ((sessionID . "session")
                (model . ((id . "m") (providerID . "p")))))))
    (should (equal "m" (map-nested-elt opencode-session-agent '(model id))))
    ;; An unsent local change isn't undone by an event for what's selected.
    (setq opencode-session-agent (car opencode-session-agents))
    (opencode--handle-message
     '((type . "session.agent.selected")
       (data . ((sessionID . "session") (agent . "plan")))))
    (should (equal "build" (alist-get 'id opencode-session-agent)))))

(ert-deftest opencode-session-inherited-agents-test ()
  "A new session gets the server's agents with the models chosen in this one."
  (with-opencode-session-test-buffer
    (setf (opencode-connection-agents opencode-default-connection)
          '(((id . "plan") (name . "Plan"))
            ((id . "build") (name . "Build") (model (id . "server")))
            ((id . "general") (mode . "subagent"))
            ((id . "new") (name . "New"))))
    (setq opencode-buffer-connection opencode-default-connection
          opencode-session-agents '(((id . "build") (name . "Build") (model (id . "stale")))
                                    ((id . "plan") (name . "Plan") (model (id . "p")))
                                    ((id . "gone") (name . "Gone")))
          opencode-session-agent '((id . "build") (name . "Build") (model (id . "b"))))
    (let* ((opencode-last-model '((id . "last")))
           (agents (opencode--inherited-agents)))
      (should (equal '("plan" "build" "general" "new")
                     (mapcar (lambda (a) (alist-get 'id a)) agents)))
      (should (equal '("p" "b" "last" "last")
                     (mapcar (lambda (a) (map-nested-elt a '(model id))) agents)))
      (should (equal "plan" (alist-get 'id (opencode--default-agent agents))))
      ;; models are copies, so changing a variant doesn't change the source's
      (setf (alist-get 'variant (alist-get 'model (car agents))) "high")
      (should-not (map-nested-elt (cadr opencode-session-agents) '(model variant))))
    ;; From a buffer that isn't a session on the server, an agent's own model
    ;; is used
    (setq opencode-buffer-connection nil)
    (let ((opencode-last-model '((id . "last"))))
      (should (equal "server" (map-nested-elt (nth 1 (opencode--inherited-agents))
                                              '(model id)))))))

(ert-deftest opencode-session-status-indicator-test ()
  "The mode line never shows nil for an agent.
The server reports no variant as \"default\", which is no selection."
  (with-opencode-session-test-buffer
    (cl-flet ((indicator (agent)
                (let ((opencode-session-agent agent))
                  (opencode--mode-line-process))))
      (should (string-search "🤖 Plan" (indicator '((id . "plan") (name . "Plan")))))
      (should (string-search "🤖 plan" (indicator '((id . "plan")))))
      (should (string-search "🤖 -" (indicator '((model . ((id . "m")))))))
      (should-not (string-search "nil" (indicator nil)))
      (cl-letf (((symbol-function 'opencode--current-model)
                 (lambda () '((name . "Model")
                              (variants . (((id . "low")) ((id . "medium"))
                                           ((id . "high")) ((id . "max"))))))))
        (let ((opencode-mode-line-process "[%m%V]"))
          (should (string-search
                   "Model]"
                   (indicator '((id . "a") (model . ((id . "m") (variant . "default")))))))
          (should (string-search
                   "Model ●●○]"
                   (indicator '((id . "a") (model . ((id . "m") (variant . "high"))))))))
        (let ((opencode-mode-line-process "%m%v"))
          (should-not (string-search
                       "default"
                       (indicator '((id . "a") (model . ((id . "m") (variant . "default")))))))
          (should (string-search
                   "Model high"
                   (indicator '((id . "a") (model . ((id . "m") (variant . "high"))))))))))))

(ert-deftest opencode-variant-dots-test ()
  "%V shows one dot fewer than the number of variants.
They're filled up to the selected one, and there are none when there's no
selection or only one variant."
  (with-opencode-session-test-buffer
    (cl-flet ((dots (variants variant)
                (cl-letf (((symbol-function 'opencode--current-model)
                           (lambda ()
                             `((name . "Model")
                               (variants . ,(mapcar (lambda (id) `((id . ,id)))
                                                    variants))))))
                  (let ((opencode-session-agent
                         `((id . "a") (model . ((id . "m") (variant . ,variant))))))
                    (substring-no-properties
                     (alist-get ?V (opencode--format-specs)))))))
      (let ((levels '("low" "medium" "high" "max")))
        (should (equal " ○○○" (dots levels "low")))
        (should (equal " ●○○" (dots levels "medium")))
        (should (equal " ●●●" (dots levels "max")))
        (should (equal "" (dots levels nil)))
        (should (equal "" (dots levels "default"))))
      (should (equal "" (dots '("high") "high"))))))

(ert-deftest opencode-select-variant-test ()
  "Selecting a variant sets it on the agent's model, defaulting to the current one.
Cycling wraps around, and a model without variants is a user error."
  (with-opencode-session-test-buffer
    (cl-letf (((symbol-function 'opencode--current-model)
               (lambda () '((variants . (((id . "low")) ((id . "high"))))))))
      (setq opencode-session-agent
            (list '(id . "a") (list 'model '(id . "m") '(variant . "low"))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest args)
                   (should (equal '("low" "high") collection))
                   (should (equal "low" (nth 4 args)))
                   "high")))
        (opencode-select-variant))
      (should (equal "high" (map-nested-elt opencode-session-agent '(model variant))))
      (opencode-cycle-variant)
      (should (equal "low" (map-nested-elt opencode-session-agent '(model variant)))))
    (cl-letf (((symbol-function 'opencode--current-model) #'ignore))
      (should-error (opencode-select-variant) :type 'user-error))))

(ert-deftest opencode-session-provider-spec-test ()
  "The mode line shows the model's provider name, or its id when unknown."
  (with-opencode-session-test-buffer
    (setq opencode-session-agent
          '((id . "orchestrator")
            (model . ((id . "glm-5.3")
                      (providerID . "opencode-go")
                      (variant . "max")))))
    (cl-letf (((symbol-function 'opencode--current-model)
               (lambda () '((name . "GLM-5.3") (providerID . "opencode-go")))))
      (opencode--set-providers opencode-default-connection
                               '(((id . "opencode-go") (name . "OpenCode Go"))))
      (should (equal "GLM-5.3 OpenCode Go max"
                     (opencode--mode-line-expand "%m%p%v")))
      (opencode--set-providers opencode-default-connection '())
      (should (equal "GLM-5.3 opencode-go max"
                     (opencode--mode-line-expand "%m%p%v"))))))

(ert-deftest opencode-mode-line-format-specs-test ()
  "Specs expand with their percent signs escaped for the mode line.
Specs that aren't ours, and a literal %%, are left for the mode line."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "100% done"
          opencode-session-tokens 50000
          opencode-session-status "busy"
          opencode-session-agent '((id . "build") (name . "Build")))
    (cl-letf (((symbol-function 'opencode--current-model)
               (lambda () '((name . "Model") (limit . ((context . 200000)))))))
      ;; the results are mode line constructs, where %% is a percent sign
      (should (equal "100%% done 25%% ⏳ busy 50k Build %%"
                     (opencode--mode-line-expand "%t %c %I %i %T %a %%")))
      (should (equal "[100%%]" (opencode--mode-line-expand "[%>4t]")))
      (should (equal "%b" (opencode--mode-line-expand "%b"))))))

(ert-deftest opencode-progress-bar-rendering-test ()
  "The busy progress bar pulses across cells and is shown by %P."
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar t)
          (opencode-progress-bar-width 4)
          (opencode--progress-bar-frame 0))
      (setq opencode-session-status "busy")
      (let ((bar (opencode--progress-bar-string)))
        (should (= 5 (length bar)))
        (should (equal 0 (string-search "█" bar)))
        (should (string-search "░" bar))
        (should (eq 'opencode-progress-bar-face
                    (get-text-property 0 'face bar))))
      (let (positions)
        (dolist (frame '(0 1 2 3 4 5 6))
          (setq opencode--progress-bar-frame frame)
          (push (string-search "█" (opencode--progress-bar-string))
                positions))
        (should (equal '(0 1 2 3 2 1 0) (nreverse positions))))
      (let ((expanded (opencode--mode-line-expand "[%P]")))
        (should (string-prefix-p "[█" expanded))
        (should (string-suffix-p "]" expanded))
        (should (seq-some
                 (lambda (pos)
                   (eq 'opencode-progress-bar-face
                       (get-text-property pos 'face expanded)))
                 (number-sequence 0 (1- (length expanded))))))
      (setq opencode-session-status "idle")
      (should-not (opencode--progress-bar-string))
      (should (equal "[]" (opencode--mode-line-expand "[%P]")))
      (setq opencode-session-status "busy"
            opencode-show-progress-bar nil)
      (should-not (opencode--progress-bar-string))
      (should (equal "[]" (opencode--mode-line-expand "[%P]"))))
    ;; A running subagent shows the bar in the subagent face, even when idle.
    (setq opencode-show-progress-bar t
          opencode-session-status "idle"
          opencode--subagent-status-lines '(("ses_child" 1 2 "Build" nil)))
    (let ((bar (opencode--progress-bar-string)))
      (should bar)
      (should (eq 'opencode-progress-bar-subagent-face
                  (get-text-property 0 'face bar))))
    (let ((expanded (opencode--mode-line-expand "[%P]")))
      (should (string-prefix-p "[█" expanded))
      (should (seq-some (lambda (pos)
                          (eq 'opencode-progress-bar-subagent-face
                              (get-text-property pos 'face expanded)))
                        (number-sequence 0 (1- (length expanded))))))
    ;; A busy session with a running subagent keeps the subagent face.
    (setq opencode-session-status "busy")
    (should (eq 'opencode-progress-bar-subagent-face
                (get-text-property 0 'face (opencode--progress-bar-string))))
    ;; A busy session that is itself a subagent's shows the subagent face too.
    (setq opencode--subagent-status-lines nil
          opencode-session-agent '((id . "build") (mode . "subagent")))
    (should (eq 'opencode-progress-bar-subagent-face
                (get-text-property 0 'face (opencode--progress-bar-string))))
    ;; Without either, a busy plain session is back in the normal face.
    (setq opencode-session-agent '((id . "build") (mode . "primary")))
    (should (eq 'opencode-progress-bar-face
                (get-text-property 0 'face (opencode--progress-bar-string))))
    ;; Idle with no subagent: no bar again.
    (setq opencode-session-status "idle")
    (should-not (opencode--progress-bar-string))
    (should (string-prefix-p "%W%P" opencode-mode-line-process))
    (should (string-prefix-p
             "%W%P" (seq-find #'stringp opencode-overflow-format)))))

(ert-deftest opencode-progress-bar-timer-test ()
  "The progress bar animates while busy and stops when no session is busy."
  (let ((opencode--progress-bar-timer nil)
        (opencode--progress-bar-frame 0)
        (opencode-show-progress-bar t)
        (opencode-progress-bar-interval 0.15)
        started canceled)
    (cl-letf (((symbol-function 'timerp)
               (lambda (object) (eq object 'fake-timer)))
              ((symbol-function 'run-with-timer)
               (lambda (repeat interval function &rest args)
                 (push (list repeat interval function args) started)
                 'fake-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer canceled))))
      ;; No busy session: no timer starts.
      (opencode--progress-bar-sync)
      (should-not opencode--progress-bar-timer)
      (should-not started)
      ;; With the option off, no timer starts either.
      (let ((opencode-show-progress-bar nil))
        (with-temp-buffer
          (setq-local opencode-session-status "busy")
          (opencode--progress-bar-sync)
          (should-not opencode--progress-bar-timer)
          (should-not started)))
      ;; A busy session starts one timer at the configured interval.
      (with-temp-buffer
        (setq-local opencode-session-status "busy")
        (opencode--progress-bar-sync)
        (should (eq 'fake-timer opencode--progress-bar-timer))
        (should (equal (list (list 0 opencode-progress-bar-interval
                                   #'opencode--progress-bar-tick nil))
                       started))
        ;; Starting again while running doesn't duplicate the timer.
        (opencode--progress-bar-start)
        (should (= 1 (length started)))
        ;; A tick advances the frame.
        (opencode--progress-bar-tick)
        (should (= 1 opencode--progress-bar-frame))
        ;; Disabling the option stops and cancels the timer.
        (let ((opencode-show-progress-bar nil))
          (opencode--progress-bar-tick)
          (should-not opencode--progress-bar-timer)
          (should (= 0 opencode--progress-bar-frame))
          (should (equal '(fake-timer) canceled)))
        ;; Going idle stops and cancels the timer too.
        (setq opencode--progress-bar-timer 'fake-timer
              opencode--progress-bar-frame 4)
        (opencode--progress-bar-tick)
        (should (= 5 opencode--progress-bar-frame))
        (setq opencode-session-status "idle")
        (opencode--progress-bar-tick)
        (should-not opencode--progress-bar-timer)
        (should (= 0 opencode--progress-bar-frame))
        (should (equal '(fake-timer fake-timer) canceled))))))

(ert-deftest opencode-progress-bar-subagent-timer-test ()
  "The progress bar animates while a subagent runs, even when the session is idle."
  (let ((opencode--progress-bar-timer nil)
        (opencode--progress-bar-frame 0)
        (opencode-show-progress-bar t)
        (opencode-progress-bar-interval 0.15)
        started canceled)
    (cl-letf (((symbol-function 'timerp)
               (lambda (object) (eq object 'fake-timer)))
              ((symbol-function 'run-with-timer)
               (lambda (repeat interval function &rest args)
                 (push (list repeat interval function args) started)
                 'fake-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer canceled))))
      (with-temp-buffer
        (setq-local opencode-session-status "idle")
        (setq-local opencode--subagent-status-lines
                    '(("ses_child" 1 2 "Build" nil)))
        ;; A running subagent starts the animation even while the session is idle.
        (opencode--progress-bar-sync)
        (should (eq 'fake-timer opencode--progress-bar-timer))
        (should (equal (list (list 0 opencode-progress-bar-interval
                                   #'opencode--progress-bar-tick nil))
                       started))
        ;; A tick advances the frame.
        (opencode--progress-bar-tick)
        (should (= 1 opencode--progress-bar-frame))
        ;; Finishing the subagent stops and cancels the timer, resetting the frame.
        (setq-local opencode--subagent-status-lines nil)
        (opencode--progress-bar-tick)
        (should-not opencode--progress-bar-timer)
        (should (= 0 opencode--progress-bar-frame))
        (should (equal '(fake-timer) canceled))))))

(ert-deftest opencode-session-set-status-syncs-progress-bar-test ()
  "Changing a session's status refreshes the progress bar animation."
  (with-opencode-session-test-buffer
    (let (statuses)
      (cl-letf (((symbol-function 'opencode--progress-bar-sync)
                 (lambda () (push opencode-session-status statuses))))
        (opencode-session--set-status "session" "busy")
        (opencode-session--set-status "session" "idle")
        (should (equal '("idle" "busy") statuses))))))

(ert-deftest opencode-subagent-status-syncs-progress-bar-test ()
  "Inserting or deleting a running subagent status line syncs the progress bar."
  (with-opencode-session-test-buffer
    (let (started canceled)
      (cl-letf (((symbol-function 'timerp)
                 (lambda (object) (eq object 'fake-timer)))
                ((symbol-function 'run-with-timer)
                 (lambda (&rest args) (push args started) 'fake-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (timer) (push timer canceled))))
        (setq opencode-session-status "idle")
        (opencode-session--insert-subagent-status-line "ses_child" "Build")
        (should (opencode--progress-bar-busy-p))
        (should (eq 'fake-timer opencode--progress-bar-timer))
        (should (equal 1 (length started)))
        (opencode-session--delete-subagent-status-line "ses_child")
        (should-not (opencode--progress-bar-busy-p))
        (should-not opencode--progress-bar-timer)
        (should (equal '(fake-timer) canceled))))))

(ert-deftest opencode-mode-line-cost-test ()
  "%o is the session's cost in dollars."
  (with-opencode-session-test-buffer
    (cl-letf (((symbol-function 'opencode--current-model) #'ignore))
      ;; No cost shows nothing
      (should (equal "[]" (opencode--mode-line-expand "[%o]")))
      (setq opencode-session-cost 1.234)
      (should (equal "cost $1.23" (opencode--mode-line-expand "cost %o"))))))

(ert-deftest opencode-mode-line-context-bar-test ()
  "%C is a bar of the context window used.
It's blended with the line's face, and only made when used."
  (with-opencode-session-test-buffer
    (setq opencode-session-tokens 140000)
    (let (bar-args)
      (cl-letf (((symbol-function 'opencode--current-model)
                 (lambda () '((name . "Model") (limit . ((context . 200000))))))
                ((symbol-function 'opencode--usage-bar)
                 (lambda (&rest args) (setq bar-args args) "bar")))
        (opencode--mode-line-expand "%c" (opencode--format-specs 'header-line))
        (should-not bar-args)
        (should (equal "bar" (opencode--mode-line-expand
                              "%C" (opencode--format-specs 'header-line))))
        (should (equal '(0.7 header-line) bar-args))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (let ((bar (opencode--usage-bar 0.7)))
        (should (equal (concat (make-string 14 ?━) (make-string 6 ?─))
                       (substring-no-properties bar)))
        (should (eq 'warning (get-text-property 0 'face bar)))
        (should (eq 'shadow (get-text-property 19 'face bar)))))))

(ert-deftest opencode-mode-line-subagent-count-test ()
  "%A is the number of the session's running subagents, or empty."
  (with-opencode-session-test-buffer
    ;; No subagent running: nothing.
    (should (equal "[]" (opencode--mode-line-expand "[%A]")))
    ;; One and several running subagents are counted.
    (setq opencode--subagent-status-lines
          '(("ses_a" 1 2 "Build" nil) ("ses_b" 3 4 "Explore" nil)))
    (should (equal "[↓2 ]" (opencode--mode-line-expand "[%A]")))
    (setq opencode--subagent-status-lines '(("ses_a" 1 2 "Build" nil)))
    (should (equal "[↓1 ]" (opencode--mode-line-expand "[%A]")))
    (let ((count (opencode--subagent-count-string)))
      (should (equal "↓1 " count))
      (let ((keymap (get-text-property 0 'keymap count)))
        (should (keymapp keymap))
        (should (eq (lookup-key keymap [mode-line mouse-1])
                    #'opencode-open-subagent)))
      (should (stringp (get-text-property 0 'help-echo count))))
    (setq opencode--subagent-status-lines nil)
    (should-not (opencode--subagent-count-string))))

(ert-deftest opencode-mode-line-connection-warning-test ()
  "%W shows the connection's problem as a warning, and nothing without one."
  (with-opencode-session-test-buffer
    (setq opencode-buffer-connection opencode-default-connection)
    (should (equal "" (alist-get ?W (opencode--format-specs))))
    (opencode--set-connection-problem
     opencode-default-connection
     "Lost connection to opencode test, reconnect with M-x opencode")
    (let ((warning (alist-get ?W (opencode--format-specs))))
      (should (string-search "⚠ Lost connection to opencode test" warning))
      (should (eq 'warning (get-text-property 0 'face warning)))
      (should (eq 'opencode (lookup-key opencode--connection-warning-map
                                         [mode-line mouse-1]))))
    (should (string-search "⚠ Lost connection" (opencode--mode-line-process)))
    (opencode--set-connection-problem opencode-default-connection nil)
    (should-not (string-search "⚠" (opencode--mode-line-process)))))

(ert-deftest opencode-connection-lost-idle-test ()
  "A lost connection shows its warning in the chat, in place of the prompt.
Only the mode line showed it before."
  (with-opencode-session-test-buffer
    (setq opencode-buffer-connection opencode-default-connection)
    (opencode--show-prompt)
    (opencode--connection-lost opencode-default-connection)
    (should (string-search "Lost connection to opencode test, reconnect with M-x opencode"
                           (buffer-string)))
    (should (opencode--prompt-showing-p))
    (should (equal "Lost connection to opencode test, reconnect with M-x opencode"
                   (opencode-connection-problem opencode-default-connection)))))

(ert-deftest opencode-connection-lost-busy-test ()
  "A lost connection ends a busy session's turn, with its warning in the
chat before the prompt it shows again."
  (with-opencode-session-test-buffer
    (setq opencode-buffer-connection opencode-default-connection)
    (setq opencode-session-status "busy")
    (opencode--connection-lost opencode-default-connection)
    (should (equal "idle" opencode-session-status))
    (should (string-search "Lost connection to opencode test, reconnect with M-x opencode"
                           (buffer-string)))
    (should (opencode--prompt-showing-p))))

(ert-deftest opencode-mode-line-render-format-test ()
  "Everything after `right-align' is right-aligned.
`overflow' shows `opencode-mode-line-process' only when it overflowed the
mode line."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "Title")
    (let ((opencode-mode-line-process "[%t]")
          (opencode-overflow-format nil))
      (pcase-let ((`("" ,left ,space ,right)
                   (opencode--render-format '("%t" right-align "x") 'header-line)))
        (should (equal "Title" left))
        (should (equal "x" right))
        (should (eq 'space (car (get-text-property 0 'display space)))))
      (should (equal '("") (opencode--render-format '(overflow) 'header-line)))
      (should (equal "[Title]" (opencode--mode-line-process)))
      (cl-letf (((symbol-function 'window-parameter)
                 (lambda (_window parameter) (eq parameter 'opencode-overflow))))
        (should (equal '("" "[Title]")
                       (opencode--render-format '(overflow) 'header-line)))
        (should (equal "" (opencode--mode-line-process)))))))

(ert-deftest opencode-overflow-format-test ()
  "`opencode-overflow-format' replaces `overflow', and can right-align."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "Title")
    (let ((opencode-mode-line-process "[%t]")
          (opencode-overflow-format '("%t" right-align "x")))
      (should (equal '("" "a") (opencode--render-format '("a" overflow) 'header-line)))
      (cl-letf (((symbol-function 'window-parameter)
                 (lambda (_window parameter) (eq parameter 'opencode-overflow))))
        (pcase-let ((`("" ,a ,left ,space ,right)
                     (opencode--render-format '("a" overflow) 'header-line)))
          (should (equal "a" a))
          (should (equal "Title" left))
          (should (equal "x" right))
          (should (eq 'space (car (get-text-property 0 'display space)))))
        ;; the user's list isn't modified by splicing
        (should (equal '("%t" right-align "x") opencode-overflow-format))))))

(ert-deftest opencode-header-line-always-test ()
  "`opencode-header-line-always' shows the header line without an overflow."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "Title")
    (let ((opencode-mode-line-process "[%t]")
          (opencode-overflow-format nil))
      ;; Without it, `overflow' needs a window that overflowed.
      (should (equal '("") (opencode--render-format '(overflow) 'header-line)))
      (should (equal "[Title]" (opencode--mode-line-process)))
      (dolist (value (list t (lambda () t)))
        (let ((opencode-header-line-always value))
          (should (equal '("" "[Title]")
                         (opencode--render-format '(overflow) 'header-line)))
          (should (equal "" (opencode--mode-line-process))))))))

(ert-deftest opencode-header-line-always-window-test ()
  "`opencode-header-line-always' shows a full-width window's header line."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "Title")
    (let ((opencode-mode-line-process "[%t]")
          (opencode-overflow-format nil))
      ;; A mode line that fits, so no overflow.
      (setq-local mode-line-format "x")
      (save-window-excursion
        (let ((window (selected-window)))
          (set-window-buffer window (current-buffer))
          (opencode--update-header-line window)
          (should-not (window-parameter window 'header-line-format))
          (let ((opencode-header-line-always t))
            (opencode--update-header-line window)
            (should (equal '(:eval (opencode--header-line))
                           (window-parameter window 'header-line-format)))
            (should (window-parameter window 'opencode-header))
            (should-not (window-parameter window 'opencode-overflow))))))))

(ert-deftest opencode-mode-line-format-option-test ()
  "`opencode-mode-line-format' replaces the mode line and its process."
  (with-opencode-session-test-buffer
    (setq-local opencode-mode-line-format '("%i"))
    (opencode--setup-mode-line)
    (should (equal '(:eval (opencode--mode-line)) mode-line-format))
    (should (equal '("" "idle") (opencode--mode-line)))
    (should (equal "" (opencode--mode-line-process)))))

(ert-deftest opencode-mode-line-options-as-functions-test ()
  "The mode line and header line options can be functions returning them."
  (with-opencode-session-test-buffer
    (setq opencode-session-title "Title")
    (let* ((opencode-mode-line-process (lambda () "[%t]"))
           (opencode-overflow-format
            (lambda ()
              (if (opencode-claude-subscription-p) '("claude") '("other"))))
           (opencode-header-line-format (lambda () '("h" overflow))))
      (should (equal "[Title]" (opencode--mode-line-process)))
      (should (equal '("" "h") (opencode--header-line)))
      (cl-letf (((symbol-function 'window-parameter)
                 (lambda (_window parameter) (eq parameter 'opencode-overflow))))
        (setq opencode-session-agent
              '((model (providerID . "openai") (modelID . "gpt-5"))))
        (should (equal '("" "h" "other") (opencode--header-line)))
        (setq opencode-session-agent
              '((model (providerID . "claude-agent") (modelID . "opus"))))
        (should (equal '("" "h" "claude") (opencode--header-line)))
        ;; falls back to `opencode-mode-line-process' when it returns nil
        (let ((opencode-overflow-format #'ignore))
          (should (equal '("" "h" "[Title]") (opencode--header-line))))))
    ;; a mode line function returning nil uses the global mode line
    (let ((format '("%i")))
      (setq-local opencode-mode-line-format (lambda () format))
      (opencode--setup-mode-line)
      (should (equal '(:eval (opencode--mode-line)) mode-line-format))
      (should (equal '("" "idle") (opencode--mode-line)))
      (should (equal "" (opencode--mode-line-process)))
      (setq format nil)
      (should (equal (default-value 'mode-line-format) (opencode--mode-line)))
      (should (equal "[Title]"
                     (let ((opencode-mode-line-process "[%t]"))
                       (opencode--mode-line-process)))))))

(ert-deftest opencode-claude-subscription-p-test ()
  "Sessions and session buffers using claude-agent are subscriptions."
  (should (opencode-claude-subscription-p
           (opencode-session-test--claude-session "opus" 3.21)))
  (should-not (opencode-claude-subscription-p
               (opencode-session-test--claude-session "gpt-5" 0 "openai")))
  (with-temp-buffer
    (setq-local opencode-session-agent '((model (providerID . "claude-agent"))))
    (should (opencode-claude-subscription-p))
    (setq-local opencode-session-agent nil)
    (should-not (opencode-claude-subscription-p))))

(ert-deftest opencode-open-project-buffers-test ()
  "A control buffer is named after the main checkout of its project."
  (let* ((opencode-default-connection (opencode--make-connection :name 'local))
         (opencode-default-server 'local)
         buffers)
    (cl-letf* (((symbol-function 'opencode-sessions-redisplay) #'ignore)
               ((symbol-function 'switch-to-buffer)
                (lambda (buffer &rest _) (push buffer buffers)))
               ((symbol-function 'opencode-api--request)
                (lambda (_method _path &rest args)
                  (funcall
                   (plist-get args :then)
                   (pcase default-directory
                     ((or "/src/repo/" "/src/repo/sub/")
                      '((project . ((id . "repo") (directory . "/src/repo")
                                    (canonical . "/src/repo")))))
                     ("/src/worktree/"
                      '((project . ((id . "repo") (directory . "/src/worktree")
                                    (canonical . "/src/repo")))))
                     ("/other/repo/"
                      '((project . ((id . "other") (directory . "/other/repo")
                                    (canonical . "/other/repo")))))
                     ("/scratch/"
                      '((project . ((id . "global") (directory . "/scratch")
                                    (canonical . "/"))))))))))
      (unwind-protect
          (progn
            (opencode-open-project "/src/repo")
            (should (equal "*OpenCode Sessions: repo*" (buffer-name (car buffers))))
            ;; A worktree shares the buffer, and new sessions go in the worktree.
            (opencode-open-project "/src/worktree/")
            (should (eq (car buffers) (cadr buffers)))
            (should (equal "/src/worktree/"
                           (buffer-local-value 'default-directory (car buffers))))
            ;; From a subdirectory, new sessions go in the project root.
            (opencode-open-project "/src/repo/sub/")
            (should (eq (car buffers) (cadr buffers)))
            (should (equal "/src/repo/"
                           (buffer-local-value 'default-directory (car buffers))))
            ;; From its own buffer, with the location cached, it's still moved.
            (with-current-buffer (car buffers)
              (opencode-open-project "/src/worktree/"))
            (should (equal "/src/worktree/"
                           (buffer-local-value 'default-directory (car buffers))))
            ;; Same name, different project: it shows the one last opened.
            (opencode-open-project "/other/repo/")
            (should (eq (car buffers) (cadr buffers)))
            (should (equal "other"
                           (buffer-local-value 'opencode-session-control-project-id
                                               (car buffers))))
            (opencode-open-project "/scratch/")
            (should (equal "*OpenCode Sessions: global*" (buffer-name (car buffers)))))
        (mapc #'kill-buffer (delete-dups buffers))))))

(ert-deftest opencode-preserved-lines-in-previous-window-buffers-test ()
  "Redrawing a buffer no window shows keeps the line windows remember for it.
`switch-to-buffer' returns there, eg after creating a session from the
session control buffer and switching back to it."
  (let ((buffer (generate-new-buffer "*opencode-redraw-test*"))
        (other (generate-new-buffer "*opencode-redraw-other*"))
        (switch-to-buffer-preserve-window-point t)
        (draw (lambda ()
                (erase-buffer)
                (dotimes (i 20) (insert (format "line %d\n" i))))))
    (save-window-excursion
      (unwind-protect
          (with-selected-window (split-window (frame-first-window))
            (switch-to-buffer buffer)
            (funcall draw)
            (goto-char (point-min))
            (forward-line 10)
            (switch-to-buffer other)
            (with-current-buffer buffer
              (goto-char (point-min))
              (opencode--with-preserved-lines
                (funcall draw)))
            (switch-to-buffer buffer)
            (should (= 11 (line-number-at-pos))))
        (kill-buffer buffer)
        (kill-buffer other)))))

(ert-deftest opencode-session-sync-only-what-differs-test ()
  "The agent and model are only switched if they differ from the server's.
Switching agent always records a message, and each switch is a round trip."
  (with-opencode-session-test-buffer
    (let (requests sent)
      (cl-letf (((symbol-function 'opencode-api--request)
                 (lambda (_method path &rest args)
                   (push path requests)
                   (funcall (plist-get args :then) nil))))
        (setq opencode-session-agent '((id . "build")
                                       (model . ((id . "m") (providerID . "p"))))
              opencode--server-agent "build"
              opencode--server-model nil)
        (opencode--sync-agent-and-model (lambda () (setq sent t)))
        (should sent)
        (should (equal requests '("/api/session/session/model")))
        ;; The server's model is now known, and no variant is its default
        (should (opencode--same-model-p
                 opencode--server-model '((id . "m") (providerID . "p") (variant . "default"))))
        (setq requests nil sent nil)
        (opencode--sync-agent-and-model (lambda () (setq sent t)))
        (should sent)
        (should-not requests)
        (setq opencode--server-agent "plan")
        (opencode--sync-agent-and-model #'ignore)
        (should (equal requests '("/api/session/session/agent")))
        (should (equal opencode--server-agent "build"))
        (setq requests nil)
        (setq opencode-session-agent
              '((id . "build") (model . ((id . "m") (providerID . "p") (variant . "high")))))
        (opencode--sync-agent-and-model #'ignore)
        (should (equal requests '("/api/session/session/model")))))))

(ert-deftest opencode-session-load-selection-test ()
  "Opening a session selects what it has, or what its messages used if migrated."
  (with-opencode-session-test-buffer
    (let ((opencode-session-agents '(((id . "build") (name . "Build"))
                                     ((id . "plan") (name . "Plan"))))
          (opencode-session-initial-turns nil)
          (opencode-default-connection
           (opencode--make-connection
            :name 'test
            :agents '(((id . "build") (name . "Build") (mode . "primary"))))))
      (cl-flet ((load-session (session messages)
                  (cl-letf (((symbol-function 'opencode-api--fetch-all-messages)
                             (lambda (_id callback) (funcall callback messages)))
                            ((symbol-function 'opencode--replay-session-messages) #'ignore)
                            ((symbol-function 'opencode-api--request) #'ignore))
                    (setq opencode-session-agent (car opencode-session-agents))
                    (opencode--load-session `((id . "session") ,@session))))
                (assistant (agent)
                  `((id . "m") (type . "assistant") (agent . ,agent))))
        (load-session '((agent . "plan") (model . ((id . "m") (providerID . "p"))))
                      (list (assistant "build")))
        (should (equal "plan" (alist-get 'id opencode-session-agent)))
        (should (equal "m" (map-nested-elt opencode-session-agent '(model id))))
        (load-session nil (list (assistant "build") (assistant "plan")))
        (should (equal "plan" opencode--server-agent))
        (should (equal "plan" (alist-get 'id opencode-session-agent)))
        ;; A new session keeps the local selection, and has the default on the server.
        (load-session nil nil)
        (should (equal "build" opencode--server-agent))
        (should (equal "build" (alist-get 'id opencode-session-agent)))))))

(ert-deftest opencode-session-replay-test ()
  "Replay prompts, a staged revert, and calls that later events finish."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs '(grep)))
      (opencode--replay-session-messages
       '(((id . "msg_1") (type . "user") (text . "first"))
         ((id . "msg_2") (type . "shell") (shellID . "sh") (command . "ls")
          (status . "exited") (exit . 0) (output . ((output . "listing"))))
         ((id . "msg_3") (type . "agent-switched") (agent . "plan"))
         ((id . "msg_4") (type . "synthetic") (text . "not shown"))
         ((id . "msg_5") (type . "assistant") (agent . "plan")
          (model . ((id . "m") (providerID . "p")))
          (time . ((created . 1)))
          (content . (((type . "text") (text . "partial"))
                      ((type . "tool") (id . "call") (name . "grep")
                       (state . ((status . "running")
                                 (input . ((pattern . "foo")))
                                 (metadata))))
                      ((type . "tool") (id . "later") (name . "grep")
                       (state . ((status . "streaming") (input . "{")))))))
         ((id . "msg_6") (type . "user") (text . "reverted")))
       "msg_6")
      (let ((output (buffer-string)))
        (should (string-search "first" output))
        (should (string-search "!ls" output))
        (should (string-search "listing" output))
        (should-not (string-search "not shown" output))
        (should-not (string-search "reverted" output)))
      ;; The running call is finished by a later event.
      (opencode--handle-message
       '((type . "session.tool.success")
         (data . ((sessionID . "session") (assistantMessageID . "msg_5") (id . "call")
                  (content . (((type . "text") (text . "matched")))) (executed . t)))))
      (should (string-search "grep `foo`\n```text\nmatched" (buffer-string)))
      ;; The call replayed while streaming keeps its name once called.
      (opencode--handle-message
       '((type . "session.tool.called")
         (data . ((sessionID . "session") (assistantMessageID . "msg_5") (id . "later")
                  (input . ((pattern . "bar")))))))
      (should (string-search "grep `bar`" (buffer-string)))
      ;; The partly replayed block isn't repeated when it ends.
      (opencode--handle-message
       '((type . "session.text.ended")
         (data . ((sessionID . "session") (assistantMessageID . "msg_5") (ordinal . 0)
                  (text . "partial and the rest")))))
      (should-not (string-search "the rest" (buffer-string))))))

(ert-deftest opencode-session-replay-migrated-tools-test ()
  "Sessions migrated from v1 have old tool and input names."
  (with-opencode-session-test-buffer
    (let ((opencode-shown-outputs nil))
      (opencode--replay-session-messages
       '(((id . "msg_1") (type . "assistant") (agent . "build")
          (time . ((created . 1) (completed . 2)))
          (content . (((type . "tool") (id . "a") (name . "bash")
                       (state . ((status . "completed")
                                 (input . ((command . "ls")))
                                 (content . (((type . "text") (text . "out"))))
                                 (metadata . ((exit . 0))))))
                      ((type . "tool") (id . "b") (name . "read")
                       (state . ((status . "completed")
                                 (input . ((filePath . "x.el")))
                                 (content . (((type . "text") (text . "out"))))))))))))
      (should (string-search "```bash\nls\n```" (buffer-string)))
      (should (string-search "read x.el" (buffer-string))))))

(ert-deftest opencode-session-prompt-body-test ()
  "Split label parts into the fields of a prompt, omitting empty ones."
  (should (equal '((text . "hi")) (opencode--prompt-body "hi" nil)))
  (let ((file (opencode--file-attachment "/tmp/a b.txt" "a b.txt"))
        (text (opencode--text-attachment "é" "region"))
        (agent '(agents . ((name . "explore")))))
    (should (equal "file:///tmp/a%20b.txt" (alist-get 'uri (cdr file))))
    (should (equal "data:text/plain;base64,w6k=" (alist-get 'uri (cdr text))))
    (should (equal `((text . "hi")
                     (files . ,(vector (cdr file) (cdr text)))
                     (agents . ,(vector (cdr agent))))
                   (opencode--prompt-body "hi" (list file agent text))))))

(ert-deftest opencode-session-prompt-file-parts-test ()
  "File names and data are attached, unless the server would drop them."
  (let* ((directory (file-name-as-directory (make-temp-file "opencode-test" t)))
         (default-directory directory)
         (png "\x89PNG\r\n\x1a\n\0\0"))
    (unwind-protect
        (progn
          (write-region "text" nil "a b.txt" nil 'silent)
          (write-region "binary\0data" nil "binary" nil 'silent)
          (should-not (opencode--prompt-file-parts nil))
          (should (equal `((files . ((uri . ,(concat "file://" directory "a%20b.txt"))
                                     (name . "a b.txt")))
                           (files . ((uri . ,(concat "data:application/octet-stream;base64,"
                                                     (base64-encode-string png t)))
                                     (name . "attachment-2"))))
                         (opencode--prompt-file-parts `("a b.txt" (data . ,png)))))
          (dolist (file '("binary" (data . "binary\0data") (data . "é") (data) nil))
            (should-error (opencode--prompt-file-parts (list file)) :type 'user-error))
          (should-error (opencode--prompt-file-parts '("missing.png")) :type 'file-error))
      (delete-directory directory t))))

(ert-deftest opencode-session-attachable-file-test ()
  "Files that look like binaries the server would silently drop can't be attached."
  (let ((file (make-temp-file "opencode-test")))
    (unwind-protect
        (cl-flet ((with-bytes (bytes)
                    (let ((coding-system-for-write 'no-conversion))
                      (write-region bytes nil file nil 'silent))
                    (opencode--attachable-file-p file)))
          (should (with-bytes "plain text é\n"))
          (should (with-bytes ""))
          (should (with-bytes "\x89PNG\r\n\x1a\n\0\0"))
          (should (with-bytes "%PDF-1.7\0"))
          (should (with-bytes "RIFF\0\0\0\0WEBPVP8 "))
          (should (with-bytes "\xff\xd8\xff\0"))
          (should-not (with-bytes "binary\0data"))
          (should-not (with-bytes "RIFF\0\0\0\0WAVE"))
          (should-not (with-bytes "\xff\xfe\xfd invalid utf-8"))
          ;; A multibyte character cut in half by the size limit, in any position.
          (dolist (padding '(0 1 2 3))
            (should (with-bytes (concat (make-string (+ padding (* 1024 1024)) ?a)
                                        "\xf0\x9f\x98\x80")))
            (should (with-bytes (concat (make-string (- (* 1024 1024) padding) ?a)
                                        "\xf0\x9f\x98\x80")))))
      (delete-file file)))
  (should (opencode--attachable-file-p temporary-file-directory)))

(defmacro opencode-forms-test--with-server (&rest body)
  "Run BODY with an empty form queue, binding REQUESTS and TOASTS.
REQUESTS collects (METHOD PATH DIRECTORY BODY-JSON) of API requests, latest
first, and ELSE-HANDLERS their error handlers.  Menus aren't really shown and
MENUS collects their selections.  Timers run immediately."
  (declare (indent 0))
  `(let (opencode-forms--queue opencode-forms--current
                               opencode-forms--fields opencode-forms--answers
                               opencode-forms--left opencode-forms--reading
                               opencode-forms--kept-selection opencode-forms--acting
                               requests else-handlers toasts menus)
     (cl-letf (((symbol-function 'opencode-api--request)
                (lambda (method path &rest args)
                  (push (plist-get args :else) else-handlers)
                  (push (list method path default-directory
                              (and (plist-member args :body)
                                   (json-encode (plist-get args :body))))
                        requests)))
               ((symbol-function 'opencode-forms--show-menu)
                (lambda (selection) (push selection menus) t))
               ((symbol-function 'run-at-time)
                (lambda (_time _repeat function &rest args) (apply function args)))
               ((symbol-function 'opencode-open-session) #'ignore))
       (let ((opencode-toast-function (lambda (toast) (push toast toasts)))
             (default-directory "/project/"))
         ,@body))))

(defconst opencode-forms-test--websearch
  '((id . "frm_1") (sessionID . "global") (title . "Web Search")
    (metadata . ((kind . "websearch.provider")))
    (fields . (((key . "choice") (description . "Allow?") (type . "string")
                (required . t) (custom . :false)
                (options . (((value . "allow") (label . "Allow"))
                            ((value . "disable") (label . "Disable")))))))))

(ert-deftest opencode-forms-global-reply-test ()
  "A global form is shown right away and replied to from its own directory."
  (opencode-forms-test--with-server
    (opencode--form-request opencode-forms-test--websearch)
    (should (equal '(nil) menus))
    (should-not opencode-forms--queue)
    (let ((default-directory "/elsewhere/"))
      (opencode-forms--answer "allow"))
    (should (equal '((post "/api/session/global/form/frm_1/reply" "/project/"
                      "{\"answer\":{\"choice\":\"allow\"}}"))
                   requests))
    (should-not opencode-forms--current)))

(ert-deftest opencode-forms-duplicate-and-settled-test ()
  "A form is only queued once, and forgotten once settled."
  (opencode-forms-test--with-server
    (let ((form (append '((id . "frm_2") (sessionID . "ses_1")) (cddr opencode-forms-test--websearch)))
          (opencode-default-connection (opencode--make-connection :name 'test))
          (buffer (generate-new-buffer " *form-test*")))
      (unwind-protect
          (progn
            (puthash "ses_1" buffer
                     (opencode-connection-session-buffers opencode-default-connection))
            (opencode--form-request form)
            (opencode--form-request form)
            (should (length= opencode-forms--queue 1))
            (should (length= toasts 1))
            (should (equal "Allow?" (alist-get 'message (car toasts))))
            (should-not menus)
            (opencode--form-settled "frm_2")
            (should-not opencode-forms--queue))
        (kill-buffer buffer)))))

(ert-deftest opencode-forms-unsupported-test ()
  "A form with an unknown field type is cancelled so nothing hangs."
  (opencode-forms-test--with-server
    (opencode--form-request '((id . "frm_1") (sessionID . "global") (title . "Login")
                              (fields . (((key . "x") (type . "hologram"))))))
    (should (eq 'delete (caar requests)))
    (should (string-match-p "\\`/api/session/global/form/frm_1\\?message=opencode\\.el%20"
                            (cadar requests)))
    (should (string-search "Login" (alist-get 'message (car toasts))))))

(ert-deftest opencode-forms-when-test ()
  "Conditions hold by value, by multiselect membership, and never if unanswered."
  (cl-flet ((active (op value answers)
              (opencode-forms--active-p
               `((when . (((key . "a") (op . ,op) (value . ,value)))))
               answers)))
    (should (opencode-forms--active-p '((key . "x")) nil))
    (should (active "eq" "y" '(("a" . "y"))))
    (should-not (active "eq" "y" '(("a" . "n"))))
    (should (active "neq" "y" '(("a" . "n"))))
    (should (active "eq" "y" '(("a" . ["n" "y"]))))
    (should-not (active "neq" "y" '(("a" . ["n" "y"]))))
    (should-not (active "eq" "y" nil))
    (should-not (active "neq" "y" nil))
    (should (active "eq" 3 '(("a" . 3.0))))
    (should (active "eq" :false '(("a" . :json-false))))))

(ert-deftest opencode-forms-hidden-and-inactive-test ()
  "Hidden fields use their default, and inactive fields aren't answered."
  (opencode-forms-test--with-server
    (opencode--form-request
     '((id . "frm_1") (sessionID . "global") (title . "T")
       (fields . (((key . "flag") (type . "boolean") (hidden . t) (default . :false))
                  ((key . "tags") (type . "multiselect") (hidden . t)
                   (default . ("a")) (options . (((value . "a") (label . "A")))))
                  ((key . "none") (type . "string") (hidden . t))
                  ((key . "off") (type . "string")
                   (when . (((key . "flag") (op . "eq") (value . t))))
                   (required . t))))))
    (should-not menus)
    (should (equal '((post "/api/session/global/form/frm_1/reply" "/project/"
                      "{\"answer\":{\"flag\":false,\"tags\":[\"a\"]}}"))
                   requests))))

(ert-deftest opencode-forms-empty-answer-test ()
  "Skipping every field replies with an empty object, not null."
  (opencode-forms-test--with-server
    (opencode--form-request
     '((id . "frm_1") (sessionID . "global") (title . "T")
       (fields . (((key . "a") (type . "boolean"))))))
    (opencode-forms--answer nil)
    (should (equal "{\"answer\":{}}" (nth 3 (car requests))))))

(ert-deftest opencode-forms-minibuffer-test ()
  "Text and numbers are read and checked in the minibuffer."
  (opencode-forms-test--with-server
    (let ((inputs '("" "abc" "1.5" "200" "7" "")) prompts)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt &rest _rest)
                   (push prompt prompts)
                   (pop inputs))))
        (opencode--form-request
         '((id . "frm_1") (sessionID . "global") (title . "T")
           (fields . (((key . "n") (type . "integer") (title . "Count")
                       (required . t) (maximum . 100))
                      ((key . "note") (type . "string"))))))
        (should (equal "{\"answer\":{\"n\":7}}" (nth 3 (car requests))))
        (should (string-search "(at most 100)" (nth 1 prompts)))
        (should (string-search "(enter a whole number)" (nth 2 prompts)))
        (should (string-search "(enter a number)" (nth 3 prompts)))
        (should (string-search "(required)" (nth 4 prompts)))))))

(ert-deftest opencode-forms-minibuffer-quit-test ()
  "Quitting the minibuffer leaves the form for later, and its cancel key cancels it."
  (opencode-forms-test--with-server
    (let ((quit t))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _)
                   (should opencode-forms--reading)
                   (if quit
                       (signal 'quit nil)
                     (opencode-forms-cancel-from-minibuffer)))))
        (opencode--form-request
         '((id . "frm_1") (sessionID . "global") (title . "T")
           (fields . (((key . "note") (type . "string"))))))
        (should-not requests)
        (should opencode-forms--current)
        (should-not opencode-forms--reading)
        (setq quit nil)
        (opencode-respond)
        (should (equal '(delete "/api/session/global/form/frm_1")
                       (seq-take (car requests) 2)))
        (should-not opencode-forms--current)))))

(ert-deftest opencode-forms-minibuffer-cancel-key-test ()
  "The cancel key is bound in the minibuffer while answering a form."
  (opencode-forms-test--with-server
    (let (binding)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _)
                   (run-hooks 'minibuffer-setup-hook)
                   (setq binding (keymap-lookup (current-local-map) "C-c C-k"))
                   "")))
        (with-temp-buffer
          (opencode--form-request
           '((id . "frm_1") (sessionID . "global") (title . "T")
             (fields . (((key . "note") (type . "string"))))))))
      (should (eq 'opencode-forms-cancel-from-minibuffer binding)))))

(ert-deftest opencode-forms-later-test ()
  "A form left for later isn't cancelled, holds back later forms, and is shown again."
  (opencode-forms-test--with-server
    (opencode--form-request opencode-forms-test--websearch)
    (should (length= menus 1))
    (opencode--form-request (cons '(id . "frm_2") (cdr opencode-forms-test--websearch)))
    (should (length= menus 1))
    (should (length= opencode-forms--queue 1))
    (should-not requests)
    (opencode-respond)
    (should (length= menus 2))
    (opencode-forms--answer "allow")
    (should (equal "/api/session/global/form/frm_1/reply" (nth 1 (car requests))))
    (should (equal "frm_2" (alist-get 'id opencode-forms--current)))
    (should (length= menus 3))))

(ert-deftest opencode-forms-later-return-test ()
  "A form left for later is shown again on returning to its session from elsewhere."
  (opencode-forms-test--with-server
    (let ((opencode-default-connection (opencode--make-connection :name 'test))
          (buffer (generate-new-buffer " *form-test*"))
          (other (generate-new-buffer " *other*")))
      (unwind-protect
          (progn
            (puthash "ses_1" buffer
                     (opencode-connection-session-buffers opencode-default-connection))
            (opencode-forms--set-current
             `((id . "frm_1") (sessionID . "ses_1")
               (opencode-connection . ,opencode-default-connection)
               ,@(cddr opencode-forms-test--websearch)))
            (opencode-forms--next)
            (should (length= menus 1))
            (opencode-forms--window-selected buffer)
            (with-current-buffer (get-buffer-create " *Minibuf-1*")
              (opencode-forms--window-selected (current-buffer)))
            (should (length= menus 1))
            (opencode-forms--window-selected other)
            (should opencode-forms--left)
            (opencode-forms--window-selected buffer)
            (should (length= menus 2))
            (should-not opencode-forms--left))
        (kill-buffer buffer)
        (kill-buffer other)))))

(ert-deftest opencode-forms-later-settled-test ()
  "A form left for later is forgotten once it's answered elsewhere."
  (opencode-forms-test--with-server
    (opencode--form-request opencode-forms-test--websearch)
    (opencode--form-settled "frm_1")
    (should-not opencode-forms--current)))

(defmacro opencode-forms-test--with-menu (&rest body)
  "Run BODY like `opencode-forms-test--with-server', but really showing menus."
  (declare (indent 0))
  `(let ((show (symbol-function 'opencode-forms--show-menu)))
     (opencode-forms-test--with-server
       (cl-letf (((symbol-function 'opencode-forms--show-menu) show))
         (unwind-protect
             (progn ,@body)
           (opencode-menu-close))))))

(ert-deftest opencode-forms-suspend-test ()
  "A suspended menu can be resumed to answer, or shown again by `opencode-respond'."
  (opencode-forms-test--with-menu
    (opencode--form-request opencode-forms-test--websearch)
    (should (opencode-menu-active-p "frm_1"))
    (execute-kbd-macro (kbd "C-z"))
    (should-not (opencode-menu-active-p))
    (should-not requests)
    (opencode-respond)
    (execute-kbd-macro (kbd "C-z"))
    (transient-resume)
    (should (opencode-menu-active-p "frm_1"))
    (execute-kbd-macro (kbd "1"))
    (should (equal '((post "/api/session/global/form/frm_1/reply" "/project/"
                      "{\"answer\":{\"choice\":\"allow\"}}"))
                   requests))
    (should-not opencode-forms--current)))

(ert-deftest opencode-forms-suspended-settled-test ()
  "Resuming the menu of a form answered elsewhere does nothing."
  (opencode-forms-test--with-menu
    (opencode--form-request opencode-forms-test--websearch)
    (execute-kbd-macro (kbd "C-z"))
    (opencode--form-settled "frm_1")
    (transient-resume)
    (execute-kbd-macro (kbd "1"))
    (should-not requests)))

(ert-deftest opencode-forms-later-keeps-selection-test ()
  "Leaving a multiselect for later with q keeps what's selected."
  (opencode-forms-test--with-menu
    (opencode--form-request
     '((id . "frm_1") (sessionID . "global") (title . "T")
       (fields . (((key . "tags") (type . "multiselect")
                   (options . (((value . "a") (label . "A"))
                               ((value . "b") (label . "B")))))))))
    (execute-kbd-macro (kbd "2 q"))
    (should-not (opencode-menu-active-p))
    (opencode-respond)
    (execute-kbd-macro (kbd "C-c C-c"))
    (should (equal "{\"answer\":{\"tags\":[\"b\"]}}" (nth 3 (car requests))))))

(defmacro opencode-forms-test--with-sessions (&rest body)
  "Run BODY with buffers A and B of sessions \"ses_a\" and \"ses_b\".
The current buffer is the active one.  (ask ID SESSION-ID) requests a form with
two fields, of which the second is a multiselect."
  (declare (indent 0))
  `(let ((opencode-default-connection (opencode--make-connection :name 'test))
         (a (generate-new-buffer " *form-a*"))
         (b (generate-new-buffer " *form-b*")))
     (unwind-protect
         (cl-letf (((symbol-function 'opencode--buffer-active-p)
                    (lambda (buffer) (eq buffer (current-buffer)))))
           (puthash "ses_a" a (opencode-connection-session-buffers
                               opencode-default-connection))
           (puthash "ses_b" b (opencode-connection-session-buffers
                               opencode-default-connection))
           (cl-flet ((ask (id session-id)
                       (opencode--form-request
                        `((id . ,id) (sessionID . ,session-id) (title . "T")
                          (fields . (((key . "x") (type . "string")
                                      (options . (((value . "1") (label . "One")))))
                                     ((key . "y") (type . "multiselect")
                                      (options . (((value . "2") (label . "Two"))))))))))
                     (current () (alist-get 'id opencode-forms--current)))
             ,@body))
       (kill-buffer a)
       (kill-buffer b))))

(ert-deftest opencode-forms-per-session-test ()
  "A form left for later doesn't hold back another session's, and keeps its answers."
  (opencode-forms-test--with-server
    (opencode-forms-test--with-sessions
      (with-current-buffer a
        (ask "frm_a" "ses_a")
        (ask "frm_a2" "ses_a")
        (opencode-forms--answer "1")
        (setq opencode-forms--kept-selection '(("Two")))
        (should (equal "frm_a" (current)))
        (ask "frm_b" "ses_b")
        (should (equal "frm_a" (current))))
      (with-current-buffer b
        (opencode-respond)
        (should (equal "frm_b" (current)))
        (opencode-forms--answer nil)
        (opencode-forms--answer nil)
        (should (equal "/api/session/ses_b/form/frm_b/reply" (nth 1 (car requests))))
        (should-not (current))
        (should-error (opencode-respond) :type 'user-error))
      (with-current-buffer a
        ;; as when returning to it
        (opencode-forms--prompt-next)
        (should (equal "frm_a" (current)))
        (should (equal '("Two") (car menus)))
        (opencode-forms--answer ["2"])
        (should (equal '(post "/api/session/ses_a/form/frm_a/reply" "/project/"
                         "{\"answer\":{\"x\":\"1\",\"y\":[\"2\"]}}")
                       (car requests)))
        (should (equal "frm_a2" (current)))))))

(ert-deftest opencode-forms-global-later-test ()
  "A global form left for later lets sessions' be shown, and is shown on request."
  (opencode-forms-test--with-server
    (opencode-forms-test--with-sessions
      (with-current-buffer a
        (opencode--form-request opencode-forms-test--websearch)
        (should (equal "frm_1" (current)))
        (ask "frm_a" "ses_a")
        (should (equal "frm_a" (current)))
        (opencode-forms--cancel)
        (should-not (current))
        (opencode-forms--prompt-next)
        (should-not (current))
        (opencode-respond)
        (should (equal "frm_1" (current)))))))

(ert-deftest opencode-forms-suspended-parked-test ()
  "Resuming the menu of a form that was parked answers that form."
  (opencode-forms-test--with-menu
    (opencode-forms-test--with-sessions
      (with-current-buffer a
        (ask "frm_a" "ses_a")
        (execute-kbd-macro (kbd "C-z")))
      (with-current-buffer b
        (opencode-forms--switch-to
         (progn (ask "frm_b" "ses_a")
                (car opencode-forms--queue))))
      (should (equal "frm_b" (current)))
      (transient-resume)
      (execute-kbd-macro (kbd "1"))
      (should (equal "frm_a" (current)))
      (should (equal '(("x" . "1")) opencode-forms--answers))
      (should (equal '("frm_b") (mapcar (lambda (form) (alist-get 'id form))
                                        opencode-forms--queue))))))

(ert-deftest opencode-forms-acting-test ()
  "No other form is shown between choosing a menu action and doing it."
  (opencode-forms-test--with-server
    (opencode-forms-test--with-sessions
      (with-current-buffer a
        (ask "frm_a" "ses_a")
        (let (timers)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_time _repeat function &rest args)
                       (push (lambda () (apply function args)) timers))))
            (opencode-forms--menu-after (lambda () (opencode-forms--answer "1")))
            (opencode--form-request opencode-forms-test--websearch)
            (opencode-forms--show-next)
            (should (equal "frm_a" (current)))
            (funcall (car (last timers)))
            (should (equal '(("x" . "1")) opencode-forms--answers))
            (opencode-forms--show-next)
            (should (equal "frm_1" (current)))))))))

(ert-deftest opencode-permission-response-by-id-test ()
  "A permission menu answers the request it was shown for, if it's still pending."
  (with-temp-buffer
    (let (paths)
      (cl-letf (((symbol-function 'opencode-api--request)
                 (lambda (_method path &rest _) (push path paths)))
                ((symbol-function 'run-at-time) #'ignore))
        (setq-local opencode-session-pending-permission
                    (list (list :id "per_1" :session-id "ses_1")
                          (list :id "per_2" :session-id "ses_1")))
        (opencode--send-permission-response "once" "per_2")
        (should (equal '("/api/session/ses_1/permission/per_2/reply") paths))
        (should (equal '("per_1") (mapcar (lambda (perm) (plist-get perm :id))
                                          opencode-session-pending-permission)))
        (opencode--send-permission-response "once" "per_2")
        (should (length= paths 1))))))

(ert-deftest opencode-forms-invalid-reply-test ()
  "An invalid answer asks again showing why, and a settled form is left alone."
  (opencode-forms-test--with-server
    (opencode--form-request opencode-forms-test--websearch)
    (opencode-forms--answer "allow")
    (funcall (car else-handlers) "error: FormAlreadySettledError: done")
    (should (length= menus 1))
    (funcall (car else-handlers) "error: FormInvalidAnswerError: bad")
    (should (length= menus 2))
    (should (string-search "bad" (opencode-forms--heading opencode-forms--current
                                                          (opencode-forms--field))))))

(ert-deftest opencode-forms-question-heading-test ()
  "Question forms don't show their generic title, and others show the title."
  (let ((field '((key . "k") (description . "Why?"))))
    (should (equal "Why?" (opencode-forms--heading
                           '((title . "Questions") (metadata . ((kind . "question"))))
                           field)))
    (should (equal "srv is requesting input\nSign in\nWhy?"
                   (opencode-forms--heading
                    '((title . "srv is requesting input")
                      (metadata . ((kind . "mcp-elicitation") (message . "Sign in"))))
                    field)))))

(ert-deftest opencode-forms-menu-wraps-test ()
  "The menu wraps long questions even when lines are truncated by default."
  (let ((opencode-forms--current '((id . "frm_1") (sessionID . "global")
                                   (metadata . ((kind . "question")))))
        (opencode-forms--fields '(((key . "k") (type . "string") (description . "Why?")
                                   (options . (((value . "a") (label . "A")
                                                (description . "Because"))))))))
    (cl-letf (((default-value 'truncate-lines) t))
      (unwind-protect
          (progn
            (opencode-forms--show-menu nil)
            (with-current-buffer " *transient*"
              (should-not truncate-lines)
              (should word-wrap)
              (goto-char (point-min))
              (search-forward "Because")
              (should (equal "   " (get-text-property (match-beginning 0)
                                                      'wrap-prefix)))))
        (opencode-menu-close)))))

(ert-deftest opencode-json-falsy-test ()
  "All of JSON's false values are recognized, as `:false' is truthy in Lisp."
  (dolist (value '(nil :null :false 0))
    (should (opencode--json-falsy value)))
  (dolist (value '(t 1 "text"))
    (should-not (opencode--json-falsy value))))

(ert-deftest opencode-api-all-messages-test ()
  "Follow cursors through all pages, and return messages oldest first."
  (let (paths result)
    (cl-letf (((symbol-function 'opencode-api--request)
               (lambda (_method path &rest args)
                 (push path paths)
                 (funcall (plist-get args :then)
                          (if (string-search "cursor=" path)
                              '((data . (((id . "1"))))
                                (cursor . ((previous . "p") (next . :null))))
                            '((data . (((id . "3")) ((id . "2"))))
                              (cursor . ((next . "a=b")))))))))
      (opencode-api-all-messages ("session")
          messages
        (setq result messages)))
    (should (equal '("1" "2" "3") (mapcar (lambda (m) (alist-get 'id m)) result)))
    (should (equal "/api/session/session/message?limit=200&cursor=a%3Db" (car paths)))))

(ert-deftest opencode-recent-turns-test ()
  "Keep messages from the last turns' user messages, not counting reverted ones."
  (let* ((messages '(((id . "msg_1") (type . "user"))
                     ((id . "msg_2") (type . "assistant"))
                     ((id . "msg_3") (type . "idle"))
                     ((id . "msg_4") (type . "shell"))
                     ((id . "msg_5") (type . "user"))
                     ((id . "msg_6") (type . "assistant"))
                     ;; steering the last turn starts a new one here
                     ((id . "msg_7") (type . "user"))
                     ((id . "msg_8") (type . "assistant"))))
         (ids (lambda (result)
                (cons (mapcar (lambda (m) (alist-get 'id m)) (car result))
                      (mapcar (lambda (m) (alist-get 'id m)) (cdr result))))))
    (should (equal '(("msg_7" "msg_8") "msg_1" "msg_2" "msg_3" "msg_4" "msg_5" "msg_6")
                   (funcall ids (opencode--recent-turns messages 1))))
    (should (equal '(("msg_5" "msg_6" "msg_7" "msg_8") "msg_1" "msg_2" "msg_3" "msg_4")
                   (funcall ids (opencode--recent-turns messages 2))))
    ;; no more turns than asked for, so nothing is left out
    (should (equal (cons (mapcar (lambda (m) (alist-get 'id m)) messages) nil)
                   (funcall ids (opencode--recent-turns messages 3))))
    (should (equal '(nil) (opencode--recent-turns nil 1)))
    ;; the revert staged from msg_7 hides it, so the last turn is msg_5's
    (should (equal '(("msg_5" "msg_6" "msg_7" "msg_8") "msg_1" "msg_2" "msg_3" "msg_4")
                   (funcall ids (opencode--recent-turns messages 1 "msg_7"))))))

(ert-deftest opencode-replay-recent-turn-test ()
  "A last turn replayed without earlier messages isn't taken for a legacy one.
Its steering input is of the running turn, as the earlier messages have
idle markers.  The button loads the older messages."
  (with-opencode-session-test-buffer
    (let ((earlier '(((id . "msg_1") (type . "user") (text . "first"))
                     ((id . "msg_2") (type . "idle") (time . ((created . 1)))))))
      (opencode--insert-older-messages-button)
      (opencode--replay-session-messages
       '(((id . "msg_3") (type . "user") (text . "second") (time . ((created . 2))))
         ((id . "msg_4") (type . "user") (text . "steer") (time . ((created . 3)))))
       nil earlier)
      (should (length= opencode--turns 1))
      (should-not (string-search "first" (buffer-string)))
      (goto-char (point-min))
      (let (loaded)
        (cl-letf (((symbol-function 'opencode-load-older-messages)
                   (lambda () (setq loaded t))))
          (push-button (point)))
        (should loaded)))))

(defvar doom-switch-buffer-hook)

(ert-deftest opencode-switch-to-buffer-doom-hook-test ()
  "Doom's switch buffer hook runs with the new buffer current.
Also after a minibuffer read in an async callback leaves `this-command' set."
  (let ((buffer (generate-new-buffer " *opencode-switch-test*"))
        (opencode-open-same-window t)
        seen
        (doom-switch-buffer-hook nil))
    (add-hook 'doom-switch-buffer-hook (lambda () (push (current-buffer) seen)))
    (cl-letf (((symbol-function 'switch-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (let ((this-command nil))
              (opencode--switch-to-buffer buffer))
            (should (equal (list buffer) seen))
            (setq seen nil)
            (let ((this-command 'vertico-exit))
              (opencode--switch-to-buffer buffer))
            (should (equal (list buffer) seen)))
        (kill-buffer buffer)))))

(ert-deftest opencode-in-command-context-test ()
  "Async callbacks of a command see its `this-command' and setup hooks.
That's what `vertico-repeat' needs to repeat and restore their reads."
  (let* (ran
         (callback (let ((this-command 'some-command))
                     (minibuffer-with-setup-hook (lambda () (setq ran this-command))
                       (opencode--in-command-context
                        (lambda (x)
                          (run-hooks 'minibuffer-setup-hook)
                          (list x this-command)))))))
    (let ((this-command nil))
      (should (equal '(1 some-command) (funcall callback 1)))
      (should (eq 'some-command ran))
      (should-not this-command)))
  ;; Outside a command the function is used as is
  (let ((this-command nil))
    (should (eq #'car (opencode--in-command-context #'car)))))

(defmacro opencode-session-test--with-claude-plan (tier &rest body)
  "Run BODY on Claude plan TIER, with a fixed catalog of API prices."
  (declare (indent 1))
  `(let ((opencode--claude-plan-tier ,tier)
         (opencode-claude-five-hour-budgets
          '(("pro" . 20) ("max_5x" . 125) ("max_20x" . 294)))
         (opencode--claude-catalog
          '((claude-opus-4-8 (release_date . "2026-05-28")
             (cost (input . 5) (output . 25) (cache_read . 0.5)
                   (cache_write . 6.25)))
            (claude-opus-5-5 (release_date . "2026-09-22")
                             (cost (input . 4) (output . 20) (cache_read . 0.2)
                                   (cache_write . 5))))))
     ,@body))

(defun opencode-session-test--claude-session (model &optional cost provider)
  "Return a session using MODEL of PROVIDER that charged COST.
Its tokens cost $2.00 at claude-opus-5-5's prices.  PROVIDER defaults to
claude-agent."
  `((cost . ,(or cost 0))
    (model (id . ,model) (providerID . ,(or provider "claude-agent")))
    (tokens (input . 100000) (output . 40000) (reasoning . 10000)
            (cache (read . 1000000) (write . 80000)))))

(ert-deftest opencode-session-control-cost-shows-budget-share ()
  "Claude subscription sessions show API dollars and the share of the budget."
  (dolist (case '(("pro" . "~$2.00 10.0%")
                  ("max_5x" . "~$2.00 1.6%")
                  ("max_20x" . "~$2.00 0.7%")))
    (opencode-session-test--with-claude-plan (car case)
      (should (equal (cdr case)
                     (opencode--format-session-cost
                      (opencode-session-test--claude-session
                       "claude-opus-5-5")))))))

(ert-deftest opencode-session-control-cost-other-plans-omit-share ()
  "Plans without a budget, or an unknown plan, show dollars only."
  (dolist (tier '("other" "max_other" nil unfetched))
    (opencode-session-test--with-claude-plan tier
      (should (equal "~$2.00"
                     (opencode--format-session-cost
                      (opencode-session-test--claude-session
                       "claude-opus-5-5")))))))

(ert-deftest opencode-session-control-cost-resolves-aliases ()
  "An alias uses the newest model of its family, and [1m] is ignored."
  (opencode-session-test--with-claude-plan "pro"
    (dolist (model '("opus" "opus[1m]" "claude-opus-5-5[1m]"))
      (should (equal "~$2.00 10.0%"
                     (opencode--format-session-cost
                      (opencode-session-test--claude-session model)))))))

(ert-deftest opencode-session-control-cost-without-price ()
  "A model with no known price shows no cost."
  (opencode-session-test--with-claude-plan "pro"
    (should (equal "-"
                   (opencode--format-session-cost
                    (opencode-session-test--claude-session "claude-fable-5-2"))))
    (let ((opencode--claude-catalog nil))
      (should (equal "-"
                     (opencode--format-session-cost
                      (opencode-session-test--claude-session "opus")))))))

(ert-deftest opencode-session-control-cost-real-dollars ()
  "Sessions the server charged for show its cost before any estimate.
Other providers show only the server's cost."
  (opencode-session-test--with-claude-plan "pro"
    (should (equal "$3.21 + ~$2.00 10.0%"
                   (opencode--format-session-cost
                    (opencode-session-test--claude-session "opus" 3.21))))
    (should (equal "$3.21"
                   (opencode--format-session-cost
                    (opencode-session-test--claude-session
                     "claude-fable-5-2" 3.21))))
    (should (equal "$3.21"
                   (opencode--format-session-cost
                    (opencode-session-test--claude-session "gpt-5" 3.21 "openai"))))
    (should (equal "$0.00"
                   (opencode--format-session-cost
                    (opencode-session-test--claude-session
                     "gpt-5" 0 "openai"))))))

(defun opencode-session-test--rate-limit (now)
  "Return claude-agent rate limit info with windows resetting relative to NOW."
  `((status . "allowed")
    (unifiedWindows
     (five_hour (utilization . 0.09) (resetsAt . ,(+ now 3600)))
     (seven_day (utilization . 0.31) (resetsAt . ,(- now 60)))
     (seven_day_sonnet (utilization . 0.85) (resetsAt . ,(+ now 3600))))))

(ert-deftest opencode-claude-usage-fresh ()
  "Fresh usage shows exact percentages.
Windows past their reset show as 0% without a reset time."
  (let* ((now (float-time))
         (usage (opencode--format-claude-usage
                 (opencode-session-test--rate-limit now))))
    (should (string-match-p
             (rx bos "5h " (= 2 "━") (= 18 "─")
                 " 9% resets " (+ (not "·")) " · "
                 "week " (= 20 "─") " 0% · "
                 "seven day sonnet " (= 17 "━") (= 3 "─")
                 " 85% resets " (+ nonl) eos)
             usage))
    (should (eq 'success (get-text-property (string-search "━" usage)
                                            'face usage)))
    (should (eq 'error (get-text-property
                        (string-search "━" usage (string-search "sonnet" usage))
                        'face usage)))
    (should-not (get-text-property (string-search "85%" usage) 'face usage))))

(ert-deftest opencode-claude-usage-levels ()
  "Usage can show only the 5h window, with or without its reset time."
  (let* ((now (float-time))
         (rate-limit (opencode-session-test--rate-limit now)))
    (should (equal (opencode--format-claude-usage rate-limit)
                   (opencode--format-claude-usage rate-limit 'all)))
    (should (string-match-p
             (rx bos "5h " (+ (any "━─")) " 9% resets " (+ nonl) eos)
             (opencode--format-claude-usage rate-limit 'five-hour)))
    (should (string-match-p
             (rx bos "5h " (+ (any "━─")) " 9%" eos)
             (opencode--format-claude-usage rate-limit 'five-hour-no-reset)))
    (should-not (opencode--format-claude-usage
                 '((unifiedWindows (seven_day (utilization . 0.1))))
                 'five-hour))))

(ert-deftest opencode-claude-window-reset-day ()
  "A reset time has its day unless it's today, and none once it's passed."
  (let* ((now (float-time))
         (tomorrow (+ now 86400))
         (midnight (float-time (encode-time
                                (append '(0 0 0) (seq-subseq (decode-time now) 3)))))
         (end-of-today (+ midnight 86400 -1)))
    (should (equal (format-time-string "%a %H:%M" tomorrow)
                   (opencode--claude-window-reset `((resetsAt . ,tomorrow)))))
    (when (> end-of-today now)
      (should (equal (format-time-string "%H:%M" end-of-today)
                     (opencode--claude-window-reset `((resetsAt . ,end-of-today))))))
    (should-not (opencode--claude-window-reset `((resetsAt . ,(- now 60)))))
    (should-not (opencode--claude-window-reset nil))))

(ert-deftest opencode-claude-usage-bar-face ()
  "Usage bars are green below 60%, warning below 85% and error above."
  (should (eq 'success (opencode--usage-bar-face 0.59)))
  (should (eq 'warning (opencode--usage-bar-face 0.6)))
  (should (eq 'warning (opencode--usage-bar-face 0.84)))
  (should (eq 'error (opencode--usage-bar-face 0.85))))

(ert-deftest opencode-claude-usage-mode-line-level ()
  "The most detailed level of usage that fits is chosen.
The latest report is used, not an older one reported after it."
  (let ((opencode-default-connection
         (opencode--make-connection :name 'test :claude-rate-limit nil)))
    (with-temp-buffer
      (should-not (opencode--session-control-usage-level 100000))
      (opencode--update-claude-rate-limit
       (opencode-session-test--rate-limit (float-time)))
      (opencode--update-claude-rate-limit '((unifiedWindows)) 0)
      (let ((widths (opencode--session-control-usage-widths)))
        (should (equal opencode--claude-usage-levels (mapcar #'car widths)))
        (should (apply #'> (mapcar #'cdr widths)))
        (pcase-dolist (`(,level . ,width) widths)
          (should (eq level (opencode--session-control-usage-level width)))
          (should (eq (cadr (memq level opencode--claude-usage-levels))
                      (opencode--session-control-usage-level (1- width)))))))))

(ert-deftest opencode-mode-line-content-width-test ()
  "Mode line width leaves out aligning spaces, and tells if there were any."
  (should (equal (cons (string-pixel-width "abcd") nil)
                 (opencode--mode-line-content-width "abcd")))
  (should (equal (cons (string-pixel-width "abcd") t)
                 (opencode--mode-line-content-width
                  (concat "ab" (propertize " " 'display '(space :align-to 50))
                          "cd")))))

(ert-deftest opencode-claude-usage-mode-line-item ()
  "Usage is first in a right-aligned part, or else right-aligned last."
  (let ((opencode-default-connection
         (opencode--make-connection :name 'test :claude-rate-limit nil))
        (window (selected-window)))
    (unwind-protect
        (with-temp-buffer
          (opencode--update-claude-rate-limit
           (opencode-session-test--rate-limit (float-time)))
          (set-window-parameter window 'opencode-usage-level nil)
          (should-not (opencode--session-control-usage-item nil))
          (should-not (opencode--session-control-usage-item t))
          (set-window-parameter window 'opencode-usage-level 'five-hour-no-reset)
          (set-window-parameter window 'opencode-usage-aligned t)
          (should (string-match-p (rx bos "5h " (+ (any "━─")) " 9%% " eos)
                                  (opencode--session-control-usage-item nil)))
          (should-not (opencode--session-control-usage-item t))
          (let ((opencode--session-control-usage-measuring t))
            (should-not (opencode--session-control-usage-item nil)))
          (set-window-parameter window 'opencode-usage-aligned nil)
          (should-not (opencode--session-control-usage-item nil))
          (pcase-let ((`(,space ,usage) (opencode--session-control-usage-item t)))
            (should (eq 'space (car (get-text-property 0 'display space))))
            (should (string-match-p (rx bos "5h " (+ (any "━─")) " 9%%" eos)
                                    usage))))
      (set-window-parameter window 'opencode-usage-level nil)
      (set-window-parameter window 'opencode-usage-aligned nil))))

(ert-deftest opencode-mode-line-claude-usage-test ()
  "%u, %U and %r show the Claude 5h usage, only in claude-agent sessions."
  (with-opencode-session-test-buffer
    (setq opencode-session-agent
          '((name . "build") (model (id . "opus") (providerID . "claude-agent"))))
    (let ((now (float-time))
          bar-args)
      (cl-letf (((symbol-function 'opencode--current-model) #'ignore)
                ((symbol-function 'opencode--usage-bar)
                 (lambda (&rest args) (setq bar-args args) "bar")))
        (should (eq 'unfetched (opencode-connection-claude-rate-limit (opencode--conn))))
        (should (equal "[]" (opencode--mode-line-expand "[%u]")))
        (should (equal "[]" (opencode--mode-line-expand "[%U]")))
        (should (equal "[]" (opencode--mode-line-expand "[%r]")))
        (should-not bar-args)
        (setf (opencode-connection-claude-rate-limit (opencode--conn))
              (cons now (opencode-session-test--rate-limit now)))
        ;; Escaped for the mode line
        (should (equal "5h 9%%" (opencode--mode-line-expand "5h %u")))
        (should (equal "bar" (opencode--mode-line-expand
                              "%U" (opencode--format-specs 'header-line))))
        (should (equal '(0.09 header-line) bar-args))
        (should (equal (format " resets %s"
                               (opencode--claude-window-reset `((resetsAt . ,(+ now 3600)))))
                       (opencode--mode-line-expand "%r")))
        ;; Past its reset nothing has been used, and there's no reset time
        (setf (opencode-connection-claude-rate-limit (opencode--conn))
              (cons now (opencode-session-test--rate-limit (- now 7200))))
        (should (equal "0%%" (opencode--mode-line-expand "%u")))
        (should (equal "[]" (opencode--mode-line-expand "[%r]")))
        (setf (opencode-connection-claude-rate-limit (opencode--conn))
              (cons now (opencode-session-test--rate-limit now)))
        ;; Another server's usage isn't shown
        (let ((opencode-buffer-connection (opencode--make-connection :name 'other)))
          (should (equal "[]" (opencode--mode-line-expand "[%u]"))))
        (setq opencode-session-agent
              '((name . "build") (model (id . "gpt") (providerID . "openai"))))
        (should (equal "[]" (opencode--mode-line-expand "[%u%U%r]")))))))

(defun opencode-session-test--tree-session (id parent created updated)
  "Return a session ID spawned by PARENT with CREATED and UPDATED times."
  `((id . ,id)
    ,@(when parent `((parentID . ,parent)))
    (title . ,id)
    (time (created . ,created) (updated . ,updated))))

(defconst opencode-session-test--tree-sessions
  (mapcar (lambda (args)
            (apply #'opencode-session-test--tree-session args))
          '(("second" "old-root" 20000 90000)
            ("new-root" nil 5000 100000)
            ("first" "old-root" 10000 95000)
            ("nested" "first" 12000 70000)
            ("old-root" nil 1000 50000)
            ("orphan" "missing" 3000 60000)))
  "Sessions in no particular order, forming a tree when arranged.")

(defconst opencode-session-test--tree-expected
  '("new-root" "orphan" "old-root" "├─ first" "│  └─ nested" "└─ second")
  "Titles and connectors of `opencode-session-test--tree-sessions' as a tree.")

(ert-deftest opencode-session-control-tree-order-and-prefixes ()
  "Subagents follow their parent oldest first, connected by tree characters."
  (should (equal opencode-session-test--tree-expected
                 (mapcar (lambda (session)
                           (concat (alist-get 'tree-prefix session)
                                   (alist-get 'id session)))
                         (opencode--session-control-tree
                          opencode-session-test--tree-sessions)))))

(defun opencode-session-test--table-titles (verbose &optional sort-by)
  "Return the title column of a session control table, with VERBOSE set.
If SORT-BY is non-nil, sort the table by it, a list of vtable sort keys
for the columns title and last-update."
  (with-temp-buffer
    (opencode-session-control-mode)
    (let ((opencode-session-control-verbose verbose))
      (opencode--session-control-insert-table
       opencode-session-test--tree-sessions '(title last-update))
      (goto-char (point-min))
      (when sort-by
        (setf (vtable-sort-by (vtable-current-table)) sort-by)
        (vtable-revert-command)
        (goto-char (point-min)))
      (let (titles)
        (while (not (eobp))
          (push (replace-regexp-in-string
                 " +[^ ]+\\'" ""
                 (buffer-substring-no-properties
                  (point) (line-end-position)))
                titles)
          (forward-line 1))
        (nreverse titles)))))

(ert-deftest opencode-session-control-verbose-table-keeps-tree-order ()
  "The verbose table isn't reordered by the last updated column."
  (should (equal opencode-session-test--tree-expected
                 (opencode-session-test--table-titles t))))

(ert-deftest opencode-session-control-verbose-table-sorts-only-parents ()
  "Sorting the verbose table reorders top level sessions, not subagents."
  (should (equal '("old-root" "├─ first" "│  └─ nested" "└─ second"
                   "orphan" "new-root")
                 (opencode-session-test--table-titles t '((1 . descend)))))
  (should (equal '("orphan" "old-root" "├─ first" "│  └─ nested"
                   "└─ second" "new-root")
                 (opencode-session-test--table-titles t '((0 . descend))))))

(ert-deftest opencode-session-control-normal-table-sorted-by-update ()
  "Without verbose the table has no connectors and sorts by last update."
  (should (equal '("new-root" "first" "second" "nested" "orphan" "old-root")
                 (opencode-session-test--table-titles nil))))

(ert-deftest opencode-api-fetch-all-sessions-test ()
  "Sessions of every page are combined in the server's order."
  (let (paths result)
    (cl-letf (((symbol-function 'opencode-api--request)
               (cl-function
                (lambda (_method path &key then &allow-other-keys)
                  (push path paths)
                  (funcall then
                           (if (string-search "cursor=" path)
                               '((data ((id . "c")))
                                 (cursor (next . :null)))
                             '((data ((id . "a")) ((id . "b")))
                               (cursor (next . "a=b")))))))))
      (opencode-api--fetch-all-sessions
       "project" t (lambda (sessions) (setq result sessions)))
      (should (equal '("a" "b" "c")
                     (mapcar (lambda (s) (alist-get 'id s)) result)))
      (should (equal '("/api/session?project=project&archived=false&limit=200&cursor=a%3Db"
                       "/api/session?project=project&archived=false&limit=200")
                     paths))
      (setq paths nil)
      (opencode-api--fetch-all-sessions "project" nil #'ignore)
      (should (equal "/api/session?project=project&archived=false&limit=200&parentID=null"
                     (car (last paths))))
      (setq paths nil)
      (opencode-api--fetch-all-sessions "project" nil #'ignore t)
      (should (equal "/api/session?project=project&limit=200&parentID=null"
                     (car (last paths))))
      ;; A nil project id includes sessions of every project.
      (setq paths nil)
      (opencode-api--fetch-all-sessions nil nil #'ignore)
      (should (equal "/api/session?archived=false&limit=200&parentID=null"
                     (car (last paths))))
      (setq paths nil)
      (opencode-api--fetch-all-sessions nil t #'ignore)
      (should (equal "/api/session?archived=false&limit=200"
                     (car (last paths))))
      (setq paths nil)
      (opencode-api--fetch-all-sessions nil nil #'ignore t)
      (should (equal "/api/session?limit=200&parentID=null"
                     (car (last paths)))))))

(ert-deftest opencode-session-status-icon-test ()
  "A session is busy if it's active and its last execution hasn't ended."
  (let ((opencode-alerted-sessions nil))
    (should (equal "⏳" (opencode--session-status-icon
                         '((active . t) (id . "a") (time (busy . 2) (idle . 1))))))
    (should (equal "⏳" (opencode--session-status-icon
                         '((active . t) (id . "a") (time (busy . 2))))))
    ;; the end of its execution wasn't recorded
    (should-not (opencode--session-status-icon
                 '((id . "a") (time (busy . 2) (idle . 1)))))
    ;; just ended
    (should-not (opencode--session-status-icon
                 '((active . t) (id . "a") (time (busy . 2) (idle . 3)))))))

(ert-deftest opencode-session-project-label-test ()
  "Project labels abbreviate the project root and trim its trailing slash."
  (cl-letf (((symbol-function 'opencode--session-project-root)
             (lambda (_session) (expand-file-name "~/src/project/"))))
    (should (equal "~/src/project"
                   (opencode--session-project-label '((id . "s"))))))
  (cl-letf (((symbol-function 'opencode--session-project-root)
             (lambda (_session) (error "Unavailable"))))
    (should (equal "?" (opencode--session-project-label '((id . "s")))))))

(ert-deftest opencode-session-control-all-projects-redisplay-test ()
  "The all-projects session control buffer redisplays every project's sessions."
  (let (paths displayed)
    (cl-letf (((symbol-function 'opencode-api--request)
               (lambda (_method path &rest args)
                 (push path paths)
                 (funcall
                  (plist-get args :then)
                  (if (equal path "/api/session/active")
                      '((a . t))
                    '((data . (((id . "a") (title . "A")
                                (location . ((directory . "/src/a"))))
                               ((id . "b") (title . "B")
                                (location . ((directory . "/src/b"))))))
                      (cursor . ((next . :null))))))))
              ((symbol-function 'opencode--session-control-display)
               (lambda (sessions) (setq displayed sessions))))
      (with-temp-buffer
        (opencode-session-control-mode)
        (setq opencode-session-control-all-projects t)
        (opencode-sessions-redisplay)
        (should (member "/api/session?archived=false&limit=200&parentID=null"
                        paths))
        (should (member "/api/session/active" paths))
        (should (eq t (alist-get 'active (car displayed))))
        (should-not (alist-get 'active (cadr displayed)))
        (setq paths nil)
        (setq opencode-session-control-verbose t
              opencode-session-control-show-archived t)
        (opencode-sessions-redisplay)
        (should (member "/api/session?limit=200" paths))))))

(ert-deftest opencode-session-control-all-projects-no-sessions-test ()
  "The all-projects table says no sessions without mentioning a directory."
  (with-temp-buffer
    (opencode-session-control-mode)
    ;; With no sessions, the all-projects buffer doesn't mention a directory.
    (let ((opencode-session-control-all-projects t)
          (default-directory "/src/project/"))
      (opencode--session-control-display nil)
      (should (equal "No sessions" (buffer-string))))
    (let ((opencode-session-control-all-projects nil)
          (default-directory "/src/project/"))
      (opencode--session-control-display nil)
      (should (equal "No sessions in /src/project/" (buffer-string))))))

(ert-deftest opencode-open-all-projects-sessions-test ()
  "The all-projects session control buffer has the Project column and vars."
  (let* ((opencode-default-server 'local)
         (opencode-default-connection (opencode--make-connection :name 'local))
         (opencode-connections (list opencode-default-connection))
         (connection opencode-default-connection)
         (redisplayed nil)
         (switched nil))
    (cl-letf (((symbol-function 'opencode-sessions-redisplay)
               (lambda () (setq redisplayed t)))
              ((symbol-function 'opencode--switch-to-buffer)
               (lambda (buffer) (setq switched buffer))))
      (unwind-protect
          (progn
            (opencode-open-all-projects-sessions)
            (let ((buffer (get-buffer "*OpenCode Sessions: all projects*")))
              (should buffer)
              (should (eq switched buffer))
              (should redisplayed)
              (with-current-buffer buffer
                (should (derived-mode-p 'opencode-session-control-mode))
                (should (eq opencode-buffer-connection connection))
                (should-not opencode-session-control-project-id)
                (should opencode-session-control-all-projects)
                (should (equal '(:required (title project branch last-update)
                                 :optional (created-at cost tokens cache))
                               opencode-session-control-table-columns))
                (should (memq buffer
                              (opencode-connection-session-control-buffers
                               connection))))))
        (when (get-buffer "*OpenCode Sessions: all projects*")
          (kill-buffer "*OpenCode Sessions: all projects*"))))))

(ert-deftest opencode-session-control-project-column-test ()
  "The session control table has a Project column getter."
  (let ((entry (alist-get 'project opencode--session-control-columns)))
    (should entry)
    (cl-letf (((symbol-function 'opencode--session-project-root)
               (lambda (_session) (expand-file-name "~/src/project/"))))
      (should (equal "~/src/project"
                     (funcall (cadr entry) '((id . "s"))))))))

(ert-deftest opencode-select-sessions-project-annotation-test ()
  "Selecting sessions across projects includes each session's project label."
  (let (prompt candidates opened keys)
    (cl-letf (((symbol-function 'opencode--annotated-completion)
               (lambda (arg-prompt cands &rest args)
                 (setq prompt arg-prompt
                       candidates cands
                       keys args)
                 (nth 1 (car cands))))
              ((symbol-function 'opencode-open-session)
               (lambda (session) (setq opened session)))
              ((symbol-function 'opencode--session-project-label)
               (lambda (session)
                 (if (equal (alist-get 'id session) "a")
                     "~/project-a"
                   "~/project-b")))
              ((symbol-function 'opencode--session-preview-state) #'ignore)
              ((symbol-function 'opencode--time-ago)
               (lambda (_session _type) 60)))
      (let ((sessions '(((id . "a") (title . "Alpha"))
                        ((id . "b") (title . "Beta")))))
        (opencode--select-sessions "Session: " sessions "None" t)
        (should (equal "Session: " prompt))
        (should (eq opened (car sessions)))
        (should (equal (list "Alpha"
                             (car sessions)
                             (concat "~/project-a · "
                                     (opencode--format-time-ago 60))
                             60)
                       (nth 0 candidates)))
        (should (equal (concat "~/project-b · "
                               (opencode--format-time-ago 60))
                       (nth 2 (nth 1 candidates))))
        (should (equal "C-SPC" (plist-get keys :preview-key)))
        ;; Without SHOW-PROJECT, candidates are unchanged.
        (setq candidates nil)
        (opencode--select-sessions "Session: " sessions "None")
        (should (equal (list "Alpha"
                             (car sessions)
                             (opencode--format-time-ago 60)
                             60)
                       (nth 0 candidates)))))))

(ert-deftest opencode-fold-beginning-point-max-test ()
  "Looking for a fold at `point-max' doesn't signal an error."
  (with-temp-buffer
    (insert "abc\ndef")
    (goto-char (point-max))
    (should-not (opencode--fold-beginning))
    (let ((start (1- (point-max))))
      (put-text-property start (point-max) 'opencode-fold (point-max))
      (goto-char (point-max))
      (opencode--fold-beginning)
      (should (= (point) start)))))

(ert-deftest opencode-session-control-archived-title-test ()
  "Archived sessions have an archive icon before their title."
  (let ((getter (cadr (alist-get 'title opencode--session-control-columns))))
    (cl-letf (((symbol-function 'opencode--session-status-icon) #'ignore))
      (should (equal "🗄 Old"
                     (funcall getter '((title . "Old")
                                       (time (archived . 1000))))))
      (should (equal "├─ 🗄 Old"
                     (funcall getter '((tree-prefix . "├─ ")
                                       (title . "Old")
                                       (time (archived . 1000))))))
      (should (equal "New" (funcall getter '((title . "New") (time)))))
      (should (equal "New" (funcall getter '((title . "New")
                                             (time (archived . :null)))))))))

(ert-deftest opencode-archive-session-test ()
  "Archiving and unarchiving patch the session's archived field.
They also fetch the session's children, to do the same to them."
  (let (requests)
    (cl-letf (((symbol-function 'opencode-api--request)
               (cl-function
                (lambda (method path &key body &allow-other-keys)
                  (push (list method path body) requests)))))
      (opencode-archive-session '((id . "s1")))
      (opencode-unarchive-session '((id . "s1")))
      (should (equal '((get "/api/session?parentID=s1" nil)
                       (patch "/api/session/s1" ((archived . :json-false)))
                       (get "/api/session?parentID=s1" nil)
                       (patch "/api/session/s1" ((archived . t))))
                     requests)))))

(defmacro opencode-session-test--with-finished-editing (&rest body)
  "Run BODY in a session whose finished editing hook records its FILES.
BODY can refer to `hook-calls', the base names of the FILES of each call
with the newest first, and `respond', which is nil until the session's
diff is requested, then a function to answer that request."
  (declare (indent 0) (debug t))
  `(with-opencode-session-test-buffer
     (let* ((hook-calls nil)
            (respond nil)
            (opencode-files-finished-editing-functions
             (list (lambda (files done)
                     (push (mapcar #'file-name-nondirectory files) hook-calls)
                     (funcall done)))))
       (cl-letf (((symbol-function 'opencode-api--request)
                  (lambda (_method path &rest args)
                    (should (equal path "/api/session/session/diff?context=0"))
                    (setq respond (plist-get args :then)))))
         ,@body))))

(defun opencode-session-test--diff-entry (file status &optional patch)
  "Return a session diff entry for FILE with STATUS and PATCH."
  `((file . ,file) (status . ,status) (patch . ,(or patch "@@ -1 +1 @@\n"))))

(ert-deftest opencode-files-finished-editing-uses-session-diff-test ()
  "Hooks get the existing text files in the turn's diff."
  (opencode-session-test--with-finished-editing
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (should-not hook-calls)
    (funcall respond
             (list (opencode-session-test--diff-entry "opencode-api.el" "modified")
                   (opencode-session-test--diff-entry "opencode.el" "deleted")
                   (opencode-session-test--diff-entry "README.org" "modified" "")
                   (opencode-session-test--diff-entry "missing.el" "modified")))
    (should (equal hook-calls '(("opencode-api.el"))))))

(ert-deftest opencode-files-finished-editing-deletion-only-test ()
  "Hooks run with no files when the turn only deleted files."
  (opencode-session-test--with-finished-editing
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (funcall respond (list (opencode-session-test--diff-entry "gone.el" "deleted")))
    (should (equal hook-calls '(nil)))))

(ert-deftest opencode-files-finished-editing-empty-diff-test ()
  "Hooks don't run for a turn that changed nothing, nor is it superseding."
  (opencode-session-test--with-finished-editing
    (setq opencode--files-finished-editing-run 'running)
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (funcall respond nil)
    (should-not hook-calls)
    (should (eq opencode--files-finished-editing-run 'running))))

(ert-deftest opencode-files-finished-editing-no-hooks-test ()
  "The diff isn't requested when no hooks would use it."
  (opencode-session-test--with-finished-editing
    (let ((opencode-files-finished-editing-functions nil))
      (opencode--maybe-run-files-finished-editing-hook "session" nil))
    (should-not respond)))

(ert-deftest opencode-files-finished-editing-interrupted-test ()
  "Interrupting cancels running hooks and a pending diff, and requests none."
  (opencode-session-test--with-finished-editing
    (setq opencode--files-finished-editing-run 'running)
    (opencode--maybe-run-files-finished-editing-hook "session" t)
    (should-not respond)
    (should-not opencode--files-finished-editing-run)
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (opencode--maybe-run-files-finished-editing-hook "session" t)
    (funcall respond (list (opencode-session-test--diff-entry "opencode.el" "modified")))
    (should-not hook-calls)))

(ert-deftest opencode-files-finished-editing-prompt-during-request-test ()
  "A diff answered after a new prompt was sent is of the wrong turn."
  (opencode-session-test--with-finished-editing
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (setq opencode-session-status "busy")
    (funcall respond (list (opencode-session-test--diff-entry "opencode.el" "modified")))
    (should-not hook-calls)))

(ert-deftest opencode-files-finished-editing-superseded-request-test ()
  "Only the newest of overlapping diff requests runs the hooks."
  (opencode-session-test--with-finished-editing
    (opencode--maybe-run-files-finished-editing-hook "session" nil)
    (let ((stale respond))
      (opencode--maybe-run-files-finished-editing-hook "session" nil)
      (funcall stale (list (opencode-session-test--diff-entry "opencode.el" "modified")))
      (should-not hook-calls)
      (funcall respond (list (opencode-session-test--diff-entry "opencode-api.el" "modified")))
      (should (equal hook-calls '(("opencode-api.el")))))))

(defmacro opencode-session-test--with-btw (response &rest body)
  "Run BODY with generate requests answered with RESPONSE.
BODY can refer to the requests made as `requests', newest first, and to the
buffers displayed as `shown', newest first.  The displayed buffers are killed
afterwards."
  (declare (indent 1))
  `(let (requests shown)
     (cl-letf (((symbol-function 'opencode-api--request)
                (lambda (method path &rest args)
                  (push (list method path (plist-get args :body)) requests)
                  (funcall (plist-get args :then) ,response)))
               ((symbol-function 'opencode--switch-to-buffer)
                (lambda (buffer) (push buffer shown))))
       (unwind-protect
           (with-temp-buffer
             (setq opencode-session-id "session")
             ,@body)
         (mapc #'kill-buffer shown)))))

(ert-deftest opencode-btw-sends-transient-request-test ()
  (opencode-session-test--with-btw '((text . "answer"))
    (opencode-btw "why?")
    (pcase-let ((`((,method ,path ,body)) requests))
      (should (eq method 'post))
      (should (equal path "/api/session/session/generate"))
      (should (equal (alist-get 'prompt body)
                     (concat opencode--btw-instructions "\n\nwhy?"))))))

(ert-deftest opencode-btw-each-answer-gets-a-new-buffer-test ()
  (opencode-session-test--with-btw '((text . "  **answer**\n"))
    (opencode-btw "why?")
    (opencode-btw "why?")
    (should (= (length shown) 2))
    (should-not (eq (car shown) (cadr shown)))
    (with-current-buffer (car shown)
      (should (derived-mode-p 'markdown-ts-view-mode))
      (should buffer-read-only)
      (should (equal (buffer-string) "> why?\n\n**answer**\n")))))

(ert-deftest opencode-btw-blank-answer-test ()
  (opencode-session-test--with-btw '((text . " \n"))
    (opencode-btw "why?")
    (should-not shown)))

(ert-deftest opencode-btw-blank-question-test ()
  (opencode-session-test--with-btw '((text . "answer"))
    (should-error (opencode-btw "  ") :type 'user-error)
    (should-not requests)))

(ert-deftest opencode-turn-file-candidates-test ()
  "Turn files are annotated with aligned line counts, and unusual statuses."
  (let ((candidates
         (opencode--turn-file-candidates
          '(((file . "a.el") (additions . 12) (deletions . 3) (status . "modified"))
            ((file . "new.el") (additions . 4) (deletions . 0) (status . "added"))
            ((file . "old.el") (additions . 0) (deletions . 100) (status . "deleted"))))))
    (should (equal '("a.el" "new.el" "old.el") (mapcar #'car candidates)))
    (should (equal "new.el" (alist-get 'file (nth 1 (nth 1 candidates)))))
    (should (equal '("+12  -3" "+4   -0    added" "+0   -100  deleted")
                   (mapcar #'caddr candidates)))
    (let ((annotation (caddr (car candidates))))
      (should (eq 'diff-indicator-added (get-text-property 0 'face annotation)))
      (should (eq 'diff-indicator-removed (get-text-property 5 'face annotation))))
    (should (eq 'shadow (get-text-property 11 'face (caddr (nth 1 candidates)))))))

(ert-deftest opencode-session-preview-open-buffer-test ()
  "Previewing an open session shows its buffer, and ending restores the window."
  (skip-unless (require 'consult nil t))
  (with-opencode-session-test-buffer
    (let* ((session-buffer (current-buffer))
           (window (selected-window))
           (original (window-buffer window))
           (state (opencode--session-preview-state)))
      (funcall state 'setup nil)
      (funcall state 'preview '((id . "session") (title . "Test")))
      (should (eq session-buffer (window-buffer window)))
      (funcall state 'preview nil)
      (funcall state 'exit nil)
      (funcall state 'return nil)
      (should (eq original (window-buffer window))))))

(ert-deftest opencode-message-text-test ()
  "Only the non-blank text parts of a message are kept."
  (should (equal "one\n\ntwo"
                 (opencode--message-text
                  '((content ((type . "reasoning") (text . "hmm"))
                     ((type . "text") (text . "one\n"))
                     ((type . "tool") (name . "read"))
                     ((type . "text") (text . "  "))
                     ((type . "text") (text . "two")))))))
  (should-not (opencode--message-text '((content ((type . "tool")))))))

(ert-deftest opencode-visit-last-session-test ()
  "It switches to the last session buffer, or errors without a live one."
  (let ((opencode-open-same-window t))
    (with-opencode-session-test-buffer
      (let ((session (current-buffer))
            (opencode-last-session-buffer (current-buffer)))
        (save-window-excursion
          (switch-to-buffer "*scratch*")
          (opencode-visit-last-session)
          (should (eq (window-buffer) session))))))
  (let ((opencode-last-session-buffer nil))
    (should-error (opencode-visit-last-session) :type 'user-error))
  (let ((opencode-last-session-buffer (generate-new-buffer "dead")))
    (kill-buffer opencode-last-session-buffer)
    (should-error (opencode-visit-last-session) :type 'user-error)))

(ert-deftest opencode-subagent-running-status-test ()
  "A running subagent shows a status line and a clickable call line."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((input '((agent . "build") (description . "do work"))))
      (opencode-session-test--tool "subagent" "running" input nil "call")
      (opencode-session-test--tool "subagent" "completed" input nil "call" nil
                                   '((sessionID . "ses_child")
                                     (status . "running")))
      (should (string-search "🤖 build: do work" (buffer-string)))
      (should (string-search "⏳ Build running…" (buffer-string)))
      (goto-char (point-min))
      (search-forward "⏳ Build running…")
      (should (eq 'shadow (get-text-property (match-beginning 0)
                                             'font-lock-face)))
      (goto-char (point-min))
      (search-forward "🤖 build: do work")
      (let ((button (button-at (match-beginning 0))))
        (should button)
        (should (eq (button-get button 'action)
                    #'opencode--visit-subagent-session))
        (should (equal (button-get button 'button-data) "ses_child"))))))

(ert-deftest opencode-canonical-tool-name-test ()
  "Migrated tool names map to their current names."
  (should (equal "subagent" (opencode--canonical-tool-name "task")))
  (should (equal "shell" (opencode--canonical-tool-name "bash")))
  (should (equal "patch" (opencode--canonical-tool-name "apply_patch")))
  (should (equal "read" (opencode--canonical-tool-name "read"))))

(ert-deftest opencode-live-task-subagent-status-test ()
  "A live task tool call is displayed and tracked like a subagent."
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar nil))
      (opencode--output "request\n\n")
      (let ((input '((agent . "build") (description . "do work"))))
        (opencode-session-test--tool "task" "running" input nil "call")
        (opencode-session-test--tool "task" "completed" input nil "call" nil
                                     '((sessionID . "ses_child")
                                       (status . "running")))))
    (should (string-search "🤖 build: do work" (buffer-string)))
    (should (string-search "⏳ Build running…" (buffer-string)))
    (should (opencode--subagents-running-p))
    (should (equal "session"
                   (gethash "ses_child" opencode--subagent-parents)))
    (goto-char (point-min))
    (search-forward "⏳ Build running…")
    (should (eq 'shadow (get-text-property (match-beginning 0)
                                           'font-lock-face)))
    (goto-char (point-min))
    (search-forward "🤖 build: do work")
    (let ((button (button-at (match-beginning 0))))
      (should button)
      (should (eq (button-get button 'action)
                  #'opencode--visit-subagent-session))
      (should (equal (button-get button 'button-data) "ses_child")))
    (let ((opencode-show-progress-bar t)
          (opencode-session-status "idle"))
      (should (eq 'opencode-progress-bar-subagent-face
                  (get-text-property 0 'face (opencode--progress-bar-string)))))))

(defun opencode-session-test--child-subagent (&optional child call-id)
  "Register a running subagent CHILD, with call id CALL-ID, of the test session."
  (let ((input '((agent . "build") (description . "do work"))))
    (opencode-session-test--tool "subagent" "running" input nil
                                  (or call-id "call"))
    (opencode-session-test--tool "subagent" "completed" input nil
                                  (or call-id "call") nil
                                  `((sessionID . ,(or child "ses_child"))
                                    (status . "running")))))

(defun opencode-session-test--child-delta (child type delta &optional ordinal)
  "Send a TYPE block DELTA event of subagent session CHILD."
  (opencode--handle-message
   `((type . ,(format "session.%s.delta" type))
     (data . ((sessionID . ,child)
              (assistantMessageID . "child_msg")
              (ordinal . ,(or ordinal 0))
              (delta . ,delta))))))

(defun opencode-session-test--child-ended (child type text &optional ordinal)
  "Send a TYPE block ended event of subagent session CHILD with TEXT."
  (opencode--handle-message
   `((type . ,(format "session.%s.ended" type))
     (data . ((sessionID . ,child)
              (assistantMessageID . "child_msg")
              (ordinal . ,(or ordinal 0))
              (text . ,text))))))

(defun opencode-session-test--child-tool (child tool input)
  "Send the events of the TOOL call with INPUT of subagent session CHILD."
  (opencode--handle-message
   `((type . "session.tool.input.started")
     (data . ((sessionID . ,child) (assistantMessageID . "child_msg")
              (id . ,tool) (name . ,tool)))))
  (opencode--handle-message
   `((type . "session.tool.called")
     (data . ((sessionID . ,child) (assistantMessageID . "child_msg")
              (id . ,tool) (input . ,input))))))

(defun opencode-session-test--child-progress (child &optional call-id)
  "Send the subagent call's progress event naming session CHILD.
Like the server does, it names the child whatever else is hidden,
so the running status line shows even under `tool-calls'."
  (opencode--handle-message
   `((type . "session.tool.progress")
     (data . ((sessionID . "session") (assistantMessageID . "message")
              (id . ,(or call-id "call"))
              (metadata . ((sessionID . ,child) (status . "running"))))))))

(ert-deftest opencode-inline-subagents-off-test ()
  "Subagent output doesn't stream inline unless the option is on."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents nil))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "text" "Hello world\n"))
    (should (string-search "⏳ Build running…" (buffer-string)))
    (should-not (string-search "Hello world" (buffer-string)))))

(ert-deftest opencode-inline-subagent-stream-test ()
  "A subagent's text streams dimmed into the parent, under its status line."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "text" "Hello ")
      (opencode-session-test--child-delta "ses_child" "text" "world\n")
      (goto-char (point-min))
      (search-forward "Hello world")
      (should (eq 'shadow (get-text-property (match-beginning 0)
                                             'font-lock-face)))
      (should (< (match-beginning 0)
                 (marker-position
                  (process-mark (get-buffer-process (current-buffer)))))))
    (should (string-search "⏳ Build running…" (buffer-string)))))

(ert-deftest opencode-inline-subagent-reasoning-test ()
  "A subagent's reasoning streams inline with a `💭' prefix, unless hidden."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "reasoning"
                                          "thinking hard\n")
      (should (string-search "💭 thinking hard" (buffer-string))))))

(ert-deftest opencode-inline-subagent-hidden-reasoning-test ()
  "Hidden reasoning isn't streamed inline, while text still is."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t)
          (opencode-hidden-outputs '(reasoning)))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "reasoning"
                                          "secret thoughts\n")
      (should-not (string-search "secret thoughts" (buffer-string)))
      (opencode-session-test--child-delta "ses_child" "text" "visible\n" 1)
      (should (string-search "visible" (buffer-string))))))

(ert-deftest opencode-inline-subagent-tool-line-test ()
  "A subagent's tool calls show one dimmed line each, hidden ones don't."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "text" "working\n")
      (opencode-session-test--child-tool "ses_child" "read" '((path . "a.txt")))
      (should (string-search "→ read a.txt" (buffer-string)))
      (let ((opencode-hidden-outputs '(grep)))
        (opencode-session-test--child-tool "ses_child" "grep"
                                           '((pattern . "foo")))
        (should-not (string-search "→ 🔍 grep" (buffer-string)))
        ;; the read line from before is still there
        (should (string-search "→ read a.txt" (buffer-string)))))))

(ert-deftest opencode-inline-subagent-block-ended-test ()
  "A block arriving whole on ended streams once; streamed blocks don't repeat."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-ended "ses_child" "text"
                                          "All at once\n" 3)
      (should (string-search "All at once" (buffer-string)))
      (opencode-session-test--child-delta "ses_child" "text" "streamed" 4)
      (opencode-session-test--child-ended "ses_child" "text"
                                          "streamed" 4)
      ;; the streamed block is not inserted a second time
      (let ((count 0)
            (pos 0))
        (while (setq pos (string-search "streamed" (buffer-string) pos))
          (cl-incf count)
          (cl-incf pos))
        (should (equal 1 count))))))

(ert-deftest opencode-inline-subagent-finished-test ()
  "Finishing the subagent removes its inline stream, keeping its report line."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "text" "Hello world\n")
      (should (string-search "Hello world" (buffer-string)))
      (opencode-session--subagent-status-changed "session" "ses_child"
                                                 'finished)
      (should (string-search "↳ Build finished · do work" (buffer-string)))
      (should-not (string-search "Hello world" (buffer-string)))
      (should-not (assoc "ses_child"
                         opencode--subagent-inline-regions)))))

(ert-deftest opencode-inline-subagents-interleave-test ()
  "Concurrent subagents keep their own inline streams apart."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent "ses_a" "call1")
      (opencode-session-test--child-subagent "ses_b" "call2")
      (opencode-session-test--child-delta "ses_a" "text" "alpha ")
      (opencode-session-test--child-delta "ses_b" "text" "beta\n")
      (opencode-session-test--child-delta "ses_a" "text" "gamma\n")
      ;; each child's stream stays contiguous, under its own status line:
      ;; two status lines show, and A's text is entirely above the second
      (goto-char (point-min))
      (let ((second (progn (search-forward "⏳ Build running…")
                           (search-forward "⏳ Build running…"))))
        (goto-char (point-min))
        (search-forward "alpha gamma")
        (should (< (match-beginning 0) second))
        (goto-char (point-min))
        (search-forward "beta")
        (should (> (match-beginning 0) second))))))

(ert-deftest opencode-inline-subagent-reset-turns-test ()
  "`opencode--reset-turns' forgets the inline regions."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t))
      (opencode-session-test--child-subagent)
      (opencode-session-test--child-delta "ses_child" "text" "stream\n")
      (should (assoc "ses_child" opencode--subagent-inline-regions))
      (opencode--reset-turns)
      (should-not opencode--subagent-inline-regions))))

(ert-deftest opencode-inline-subagents-hidden-test ()
  "`agents' or `subagent' in `opencode-hidden-outputs' hides the stream."
  (dolist (hidden '((agents) (subagent)))
    (with-opencode-session-test-buffer
      (opencode--output "request\n\n")
      (let ((opencode-inline-subagents t)
            (opencode-hidden-outputs hidden))
        (opencode-session-test--child-subagent)
        (opencode-session-test--child-delta "ses_child" "text"
                                            "Hello world\n")
        (should-not (string-search "Hello world" (buffer-string)))
        (should-not (string-search "⏳ Build running…" (buffer-string)))))))

(ert-deftest opencode-inline-subagent-hidden-tool-calls-test ()
  "`tool-calls' hides the inline tool call lines, not the stream's text.
The progress event naming the child still shows its running line, like
the server sends it whatever else is hidden."
  (with-opencode-session-test-buffer
    (opencode--output "request\n\n")
    (let ((opencode-inline-subagents t)
          (opencode-hidden-outputs '(tool-calls)))
      (let ((input '((agent . "build") (description . "do work"))))
        (opencode-session-test--tool "subagent" "running" input nil "call"))
      (opencode-session-test--child-progress "ses_child")
      (opencode-session-test--child-delta "ses_child" "text" "something\n")
      (opencode-session-test--child-tool "ses_child" "read" '((path . "a.txt")))
      (should (string-search "something" (buffer-string)))
      (should-not (string-search "→ read" (buffer-string))))))

(ert-deftest opencode-inline-subagents-indicator-test ()
  "The %L spec shows an indicator only while inline subagents are on."
  (with-opencode-session-test-buffer
    (should (equal "" (opencode--mode-line-expand "%L")))
    (let ((opencode-inline-subagents t))
      (should (equal "↳in " (opencode--mode-line-expand "%L")))
      (let ((opencode-hidden-outputs '(agents)))
        (should (equal "" (opencode--mode-line-expand "%L"))))
      (let ((opencode-hidden-outputs '(tool-calls)))
        (should (equal "↳in " (opencode--mode-line-expand "%L")))))))

(ert-deftest opencode-subagent-preparing-line-test ()
  "Subagent calls show a preparing line until called, success or failure.
Hidden agents show neither the preparing line nor the running status line."
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar nil)
          (input '((agent . "build") (description . "do work"))))
      (opencode--output "request\n\n")
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (name . "task")))))
      (should (string-search "Preparing subagent…" (buffer-string)))
      (goto-char (point-min))
      (search-forward "Preparing subagent…")
      (should (eq 'shadow (get-text-property (match-beginning 0)
                                             'font-lock-face)))
      (should-not (string-search "⏳" (buffer-string)))
      ;; Calling removes it, before any success status line shows.
      (opencode--handle-message
       `((type . "session.tool.called")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (input . ,input) (executed . :false)))))
      (should-not (string-search "Preparing subagent…" (buffer-string)))
      (should-not (string-search "⏳" (buffer-string)))
      (should (string-search "🤖 build: do work" (buffer-string)))
      ;; Success with running metadata adds the running status line.
      (opencode--handle-message
       '((type . "session.tool.success")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (executed . :false)
                  (content . nil)
                  (metadata . ((sessionID . "ses_child")
                               (status . "running")))))))
      (should (string-search "⏳ Build running…" (buffer-string)))
      ;; A raw "subagent" name also prepares, without duplicating lines.
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call2") (name . "subagent")))))
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call2") (name . "subagent")))))
      (let ((count 0))
        (goto-char (point-min))
        (while (search-forward "Preparing subagent…" nil t)
          (setq count (1+ count)))
        (should (= count 1)))
      ;; Failing removes it too.
      (opencode--handle-message
       '((type . "session.tool.failed")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call2") (executed . :false)
                  (error . ((type . "unknown") (message . "boom")))
                  (metadata . nil)))))
      (should-not (string-search "Preparing subagent…" (buffer-string)))))
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar nil)
          (opencode-hidden-outputs '(agents))
          (input '((agent . "build") (description . "hidden task"))))
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (name . "task")))))
      (should-not (string-search "Preparing subagent…" (buffer-string)))
      (opencode-session-test--tool "task" "running" input nil "call")
      (opencode-session-test--tool "task" "completed" input nil "call" nil
                                   '((sessionID . "ses_hidden")
                                     (status . "running")))
      (should-not (string-search "Preparing subagent…" (buffer-string)))
      (should-not (string-search "⏳" (buffer-string)))
      (should-not (string-search "hidden task" (buffer-string))))))

(ert-deftest opencode-subagent-tool-progress-test ()
  "session.tool.progress shows a running status line and the progress bar."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode--progress-bar-timer nil)
            (input '((agent . "build") (description . "do work")))
            started canceled)
        (cl-letf (((symbol-function 'timerp)
                   (lambda (object) (eq object 'fake-timer)))
                  ((symbol-function 'run-with-timer)
                   (lambda (&rest args) (push args started) 'fake-timer))
                  ((symbol-function 'cancel-timer)
                   (lambda (timer) (push timer canceled))))
          (setq opencode-session-status "idle"
                opencode-show-progress-bar t)
          (opencode-session-test--tool "task" "running" input nil "call")
          (should-not (string-search "Preparing subagent…" (buffer-string)))
          (should-not (string-search "⏳" (buffer-string)))
          (opencode--handle-message
           '((type . "session.tool.progress")
             (data . ((sessionID . "session")
                      (assistantMessageID . "message")
                      (id . "call")
                      (metadata . ((sessionID . "ses_child")
                                   (status . "running")))))))
          (should (string-search "⏳ Build running…" (buffer-string)))
          (should (assoc "ses_child" opencode--subagent-status-lines))
          (should (equal "session"
                         (gethash "ses_child" opencode--subagent-parents)))
          (should (opencode--progress-bar-busy-p))
          (should (eq 'fake-timer opencode--progress-bar-timer))
          (should (equal 1 (length started)))
          (should (eq 'opencode-progress-bar-subagent-face
                      (get-text-property
                       0 'face (opencode--progress-bar-string))))
          ;; Finishing the child session replaces the status line and stops
          ;; the bar.
          (opencode--handle-message
           '((type . "session.execution.succeeded")
             (data . ((sessionID . "ses_child")))))
          (should (string-search "↳ Build finished · do work" (buffer-string)))
          (should-not (string-search "⏳" (buffer-string)))
          (should-not (opencode--subagents-running-p))
          (should (opencode-session--finished-line-marker "ses_child"))
          (should-not (opencode--progress-bar-busy-p))
          (should-not opencode--progress-bar-timer)
          (should (equal '(fake-timer) canceled)))))))

(ert-deftest opencode-subagent-streaming-replay-test ()
  "Replaying an in-flight task call shows a preparing line.
Resetting the turns releases its markers."
  (with-opencode-session-test-buffer
    (opencode--replay-session-messages
     (list
      (opencode-session-test--assistant
       '(((type . "tool") (id . "call") (name . "task")
          (state . ((status . "streaming")
                    (input . nil)
                    (metadata . nil)
                    (content . nil))))))))
    (should (string-search "Preparing subagent…" (buffer-string)))
    (should (= 1 (length opencode--subagent-preparing-lines)))
    (let ((markers (cdr (car opencode--subagent-preparing-lines))))
      (should (seq-every-p #'markerp markers))
      (opencode--reset-turns)
      (should-not opencode--subagent-preparing-lines)
      (should (seq-every-p (lambda (marker) (not (marker-buffer marker)))
                           markers)))))

(ert-deftest opencode-subagent-preparing-line-step-cleanup-test ()
  "Ending or failing a step clears any preparing subagent line."
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar nil))
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (name . "task")))))
      (should (string-search "Preparing subagent…" (buffer-string)))
      (opencode--handle-message
       '((type . "session.step.ended")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (tokens . ((input . 1) (output . 1) (reasoning . 0)
                             (cache . ((read . 0) (write . 0)))))))))
      (should-not (string-search "Preparing subagent…" (buffer-string)))
      (should-not opencode--subagent-preparing-lines)))
  (with-opencode-session-test-buffer
    (let ((opencode-show-progress-bar nil))
      (opencode--handle-message
       '((type . "session.tool.input.started")
         (data . ((sessionID . "session") (assistantMessageID . "message")
                  (id . "call") (name . "subagent")))))
      (should (string-search "Preparing subagent…" (buffer-string)))
      (opencode--handle-message
       '((type . "session.step.failed")
         (data . ((sessionID . "session") (assistantMessageID . "message")))))
      (should-not (string-search "Preparing subagent…" (buffer-string)))
      (should-not opencode--subagent-preparing-lines))))

(ert-deftest opencode-subagent-finished-status-test ()
  "A finished subagent's running line becomes its clickable finished line."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (opencode--output "request\n\n")
      (let ((input '((agent . "build") (description . "do work"))))
        (opencode-session-test--tool "subagent" "running" input nil "call")
        (opencode-session-test--tool "subagent" "completed" input nil "call" nil
                                     '((sessionID . "ses_child")
                                       (status . "running")))
        (should (string-search "⏳ Build running…" (buffer-string)))
        (goto-char (point-min))
        (search-forward "⏳ Build running…")
        (let ((button (button-at (match-beginning 0))))
          (should button)
          (should (eq (button-get button 'action)
                      #'opencode--visit-subagent-session))
          (should (equal (button-get button 'button-data) "ses_child")))
        (should-not (button-at (match-end 0)))
        (should-not (button-at (point-max)))
        (opencode--handle-message
         '((type . "session.execution.succeeded")
           (data . ((sessionID . "ses_child")))))
        (should (string-search "↳ Build finished · do work" (buffer-string)))
        (should-not (string-search "⏳ Build running…" (buffer-string)))
        (goto-char (point-min))
        (search-forward "↳ Build finished · do work")
        (let ((button (button-at (match-beginning 0))))
          (should button)
          (should (eq (button-get button 'action)
                      #'opencode--visit-subagent-session))
          (should (equal (button-get button 'button-data) "ses_child")))
        (should (string-search "🤖 build: do work" (buffer-string)))
        (goto-char (point-min))
        (search-forward "🤖 build: do work")
        (should (button-at (match-beginning 0)))))))

(ert-deftest opencode-subagent-status-line-after-thinking-test ()
  "A status line inserted over a shown thinking line is removed whole.
Hiding the thinking line shifts the process mark back as the status
line is inserted; its markers must not end up inside it."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode-show-progress-bar nil)
            (input '((agent . "build") (description . "do work"))))
        (opencode--output "request\n\n")
        (opencode-session-test--tool "subagent" "running" input nil "call")
        ;; a thinking line is showing when the status line is inserted
        (opencode-session--show-thinking)
        (opencode-session-test--tool "subagent" "completed" input nil "call"
                                     nil
                                     '((sessionID . "ses_child")
                                       (status . "running")))
        (opencode--handle-message
         '((type . "session.execution.succeeded")
           (data . ((sessionID . "ses_child")))))
        (should (string-search "↳ Build finished · do work" (buffer-string)))
        (should-not (string-search "⏳" (buffer-string)))
        (should-not (string-search "runn" (buffer-string)))))))

(ert-deftest opencode-subagent-finished-failed-cancelled-test ()
  "Failed and cancelled subagent executions show error and warning lines."
  (dolist (case '((session.execution.failed
                   "! Build failed · do work" error)
                  (session.execution.interrupted
                   "! Build cancelled · do work" warning)))
    (pcase-let ((`(,type ,line ,face) case))
      (with-opencode-session-test-buffer
        (opencode-session-test--with-stubbed-api nil
          (let ((opencode-show-progress-bar nil)
                (input '((agent . "build") (description . "do work"))))
            (opencode-session-test--tool "subagent" "running" input nil "call")
            (opencode-session-test--tool "subagent" "completed" input nil "call"
                                         nil
                                         '((sessionID . "ses_child")
                                           (status . "running")))
            (opencode--handle-message
             `((type . ,(symbol-name type))
               (data . ((sessionID . "ses_child")))))
            (should (string-search line (buffer-string)))
            (goto-char (point-min))
            (search-forward line)
            (should (eq face (get-text-property (match-beginning 0)
                                                'font-lock-face)))))))))

(ert-deftest opencode-subagent-report-attaches-under-finished-line-test ()
  "A finished subagent's report body attaches under its finished line."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode-show-progress-bar nil)
            (input '((agent . "build") (description . "do work"))))
        (opencode--output "request\n\n")
        (opencode-session-test--tool "subagent" "running" input nil "call")
        (opencode-session-test--tool "subagent" "completed" input nil "call"
                                     nil
                                     '((sessionID . "ses_child")
                                       (status . "running")))
        (opencode--handle-message
         '((type . "session.execution.succeeded")
           (data . ((sessionID . "ses_child")))))
        (should (string-search "↳ Build finished · do work"
                               (buffer-string)))
        (opencode-session-test--synthetic
         '((source . "subagent") (childID . "ses_child") (agent . "build")
           (state . "completed"))
         (concat "<background-result kind=\"subagent\" sessionID=\"ses_child\""
                 " state=\"completed\" description=\"do work\">"
                 "Report body text</background-result>")
         "do work")
        (should (string-search "Report body text" (buffer-string)))
        (should (opencode-session-test--folded-p "↳ Build finished"))
        (let ((count 0))
          (goto-char (point-min))
          (while (search-forward "Build finished" nil t)
            (setq count (1+ count)))
          (should (= count 1)))
        (let ((finished (string-search "↳ Build finished · do work"
                                       (buffer-string)))
              (body (string-search "Report body text" (buffer-string))))
          (should (and finished body (< finished body)))))))
  ;; Without a finished line, a report still renders its own header.
  (with-opencode-session-test-buffer
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_child") (agent . "build")
       (state . "completed"))
     (concat "<background-result kind=\"subagent\" sessionID=\"ses_child\""
             " state=\"completed\" description=\"do work\">"
             "Report body text</background-result>")
     "do work")
    (should (string-search "↳ Build finished · do work" (buffer-string)))
    (should (string-search "Report body text" (buffer-string)))))

(ert-deftest opencode-subagent-finished-line-above-prompt-test ()
  "A finished subagent's line goes above a showing prompt.
The prompt returns after it."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode-show-progress-bar nil)
            (input '((agent . "build") (description . "do work"))))
        (opencode--output "request\n\n")
        (opencode-session-test--tool "subagent" "running" input nil "call")
        (opencode-session-test--tool "subagent" "completed" input nil "call"
                                     nil
                                     '((sessionID . "ses_child")
                                       (status . "running")))
        (opencode--show-prompt)
        (goto-char (point-max))
        (insert "draft")
        (opencode--handle-message
         '((type . "session.execution.succeeded")
           (data . ((sessionID . "ses_child")))))
        (should (string-search "↳ Build finished · do work" (buffer-string)))
        (should-not (string-search "⏳" (buffer-string)))
        (should (opencode--prompt-showing-p))
        (let ((finished (save-excursion
                          (goto-char (point-min))
                          (search-forward "↳ Build finished · do work")
                          (match-beginning 0)))
              (prompt (marker-position (car opencode--prompt))))
          (should (< finished prompt))
          (save-excursion
            (goto-char (cdr opencode--prompt))
            (should (search-forward "draft" nil t))))
        (opencode-session-test--synthetic
         '((source . "subagent") (childID . "ses_child") (agent . "build")
           (state . "completed"))
         (concat "<background-result kind=\"subagent\" sessionID=\"ses_child\""
                 " state=\"completed\" description=\"do work\">"
                 "Report body text</background-result>")
         "do work")
        (should (string-search "Report body text" (buffer-string)))
        (should (opencode--prompt-showing-p))
        (let ((body (save-excursion
                      (goto-char (point-min))
                      (search-forward "Report body text")
                      (match-beginning 0)))
              (prompt (marker-position (car opencode--prompt))))
          (should (< body prompt)))))))

(ert-deftest opencode-subagent-running-line-above-prompt-test ()
  "A running subagent status line goes above a showing prompt."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode-show-progress-bar nil))
        (opencode--output "request\n\n")
        (opencode--show-prompt)
        (opencode-session--insert-subagent-status-line
         "ses_child" "Build" "do work")
        (should (string-search "⏳ Build running…" (buffer-string)))
        (should (opencode--prompt-showing-p))
        (let ((line (save-excursion
                      (goto-char (point-min))
                      (search-forward "⏳ Build running…")
                      (match-beginning 0)))
              (prompt (marker-position (car opencode--prompt))))
          (should (< line prompt)))))))

(ert-deftest opencode-synthetic-report-above-prompt-test ()
  "A synthetic report's fallback header goes above a showing prompt."
  (with-opencode-session-test-buffer
    (opencode-session-test--with-stubbed-api nil
      (let ((opencode-show-progress-bar nil))
        (opencode--output "request\n\n")
        (opencode--show-prompt)
        (opencode-session-test--synthetic
         '((source . "shell") (state . "completed")) "" "make test")
        (should (string-search "↳ Shell finished · make test"
                               (buffer-string)))
        (should (opencode--prompt-showing-p))
        (let ((line (save-excursion
                      (goto-char (point-min))
                      (search-forward "↳ Shell finished · make test")
                      (match-beginning 0)))
              (prompt (marker-position (car opencode--prompt))))
          (should (< line prompt)))))))

(ert-deftest opencode-open-subagent-test ()
  "Open one running subagent, or pick among several with unique labels."
  (with-opencode-session-test-buffer
    (let (jobs opened choices message)
      (cl-letf (((symbol-function 'opencode-api--request)
                 (lambda (_method _path &rest args)
                   (funcall (plist-get args :then) jobs)))
                ((symbol-function 'opencode--visit-subagent-session)
                 (lambda (child) (push child opened)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _args)
                   (setq choices (mapcar #'car collection))
                   (car choices)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq message (apply #'format format-string args)))))
        ;; No subagent running
        (setq jobs '(((kind . "shell") (description . "ls"))))
        (opencode-open-subagent)
        (should (equal "No subagent is running" message))
        (should-not opened)
        ;; One running subagent opens directly
        (setq jobs '(((kind . "subagent") (childSessionID . "ses_one")
                      (agent . "general") (description . "Long task")
                      (time . ((started . 10))))
                     ((kind . "shell") (description . "ls")))
              message nil)
        (opencode-open-subagent)
        (should (equal '("ses_one") opened))
        (should-not choices)
        ;; Several open the oldest first, with colliding labels made unique
        (setq opened nil message nil
              jobs '(((kind . "subagent") (childSessionID . "ses_new")
                      (agent . "general") (description . "Long task")
                      (time . ((started . 20))))
                     ((kind . "subagent") (childSessionID . "ses_old")
                      (agent . "general") (description . "Long task")
                      (time . ((started . 10))))))
        (opencode-open-subagent)
        (should (equal '("@general Long task (ses_old)"
                         "@general Long task (ses_new)")
                       choices))
        (should (equal '("ses_old") opened))
        ;; A prefix argument picks even with one running
        (setq opened nil choices nil
              jobs '(((kind . "subagent") (childSessionID . "ses_one")
                      (agent . "general") (description . "Long task")
                      (time . ((started . 10))))))
        (opencode-open-subagent t)
        (should (equal '("@general Long task") choices))
        (should (equal '("ses_one") opened))))))

(ert-deftest opencode-subagent-inbox-synthetic-report-test ()
  "A synthetic inbox item from a subagent renders as a live report."
  (with-opencode-session-test-buffer
    (opencode--handle-message
     '((type . "session.inbox.enqueued")
       (data . ((inboxID . "msg_1")
                (sessionID . "session")
                (item . ((type . "synthetic")
                         (payload
                          . ((text
                              . "<background-result kind=\"subagent\" sessionID=\"ses_child\" state=\"completed\" description=\"Long task\">\nChild working\n</background-result>")
                             (description . "Long task")
                             (metadata (source . "subagent")
                                       (childID . "ses_child")
                                       (agent . "General")
                                       (state . "completed"))))
                         (delivery . "steer")))))))
    (should (string-search "↳ General finished · Long task" (buffer-string)))
    (should (string-search "Child working" (buffer-string)))
    (should (opencode-session-test--folded-p "↳ General finished"))
    (goto-char (point-min))
    (search-forward "↳ General finished")
    (let ((button (button-at (match-beginning 0))))
      (should button)
      (should (eq (button-get button 'action)
                  #'opencode--visit-subagent-session))
      (should (equal (button-get button 'button-data) "ses_child")))
    ;; A queued synthetic inbox item is ignored by queued-input handling.
    (let ((before (buffer-substring-no-properties (point-min) (point-max))))
      (opencode--handle-message
       '((type . "session.inbox.enqueued")
         (data . ((inboxID . "msg_2")
                  (sessionID . "session")
                  (item . ((type . "synthetic")
                           (payload
                            . ((text
                                . "<background-result kind=\"subagent\" sessionID=\"ses_queue\" state=\"completed\" description=\"Queued task\">\nQueued body\n</background-result>")
                               (description . "Queued task")
                               (metadata (source . "subagent")
                                         (childID . "ses_queue")
                                         (agent . "General")
                                         (state . "completed"))))
                           (delivery . "queue")))))))
      (should (equal before
                     (buffer-substring-no-properties (point-min) (point-max))))
      (should-not (string-search "Queued task" (buffer-string))))))

(ert-deftest opencode-subagent-synthetic-report-test ()
  "A completed subagent report shows a buttonized line and folded body."
  (with-opencode-session-test-buffer
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_done") (agent . "Explore")
       (state . "completed"))
     (concat "<background-result kind=\"subagent\" sessionID=\"ses_done\""
             " state=\"completed\" description=\"Find things\">\n"
             "Done the work.\n</background-result>")
     "Find things")
    (should (string-search "↳ Explore finished · Find things" (buffer-string)))
    (should (string-search "Done the work." (buffer-string)))
    (should (opencode-session-test--folded-p "↳ Explore finished"))
    (goto-char (point-min))
    (search-forward "Done the work.")
    (should (invisible-p (match-beginning 0)))
    (goto-char (point-min))
    (search-forward "↳ Explore finished")
    (let ((button (button-at (match-beginning 0))))
      (should button)
      (should (eq (button-get button 'action)
                  #'opencode--visit-subagent-session))
      (should (equal (button-get button 'button-data) "ses_done")))))

(ert-deftest opencode-subagent-synthetic-error-cancelled-test ()
  "Failed and cancelled subagent reports use error and warning faces."
  (with-opencode-session-test-buffer
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_error") (agent . "build")
       (state . "error"))
     "boom" "Failed task")
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_cancelled") (agent . "build")
       (state . "cancelled"))
     "stopped" "Stopped task")
    (should (string-search "! Build failed · Failed task" (buffer-string)))
    (should (string-search "! Build cancelled · Stopped task" (buffer-string)))
    (goto-char (point-min))
    (search-forward "! Build failed")
    (should (eq 'error (get-text-property (match-beginning 0) 'font-lock-face)))
    (goto-char (point-min))
    (search-forward "! Build cancelled")
    (should (eq 'warning (get-text-property (match-beginning 0)
                                            'font-lock-face)))))

(ert-deftest opencode-subagent-synthetic-queued-test ()
  "A synthetic report waits for the streaming text block to end."
  (with-opencode-session-test-buffer
    (setq opencode-session-status "busy")
    (opencode-session-test--delta 'text "Hello ")
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_queue") (agent . "Explore")
       (state . "completed"))
     "<background-result kind=\"subagent\">\nFinished body\n</background-result>"
     "Work")
    (should (= 1 (length opencode--pending-synthetic-reports)))
    (should-not (string-search "↳ Explore finished" (buffer-string)))
    (opencode-session-test--delta 'text "world")
    (opencode-session-test--ended 'text nil)
    (should-not (string-search "↳ Explore finished" (buffer-string)))
    (opencode-session-test--delta 'text "More" 1)
    (should-not opencode--pending-synthetic-reports)
    (let ((text (buffer-string)))
      (should (< (string-search "Hello world" text)
                 (string-search "↳ Explore finished · Work" text)
                 (string-search "More" text))))
    (let ((count 0))
      (goto-char (point-min))
      (while (search-forward "↳ Explore finished" nil t)
        (setq count (1+ count)))
      (should (= count 1))))
  (with-opencode-session-test-buffer
    (setq opencode-session-status "busy")
    (opencode-session-test--delta 'text "Streaming")
    (opencode-session-test--synthetic
     '((source . "subagent") (childID . "ses_end_turn") (agent . "Explore")
       (state . "completed"))
     "Done" "End turn")
    (should-not (string-search "↳ Explore finished" (buffer-string)))
    (opencode--end-turn)
    (should (string-search "↳ Explore finished · End turn" (buffer-string)))))

(ert-deftest opencode-synthetic-shell-codemode-report-test ()
  "Shell and code mode synthetic reports render their job labels."
  (with-opencode-session-test-buffer
    (opencode-session-test--synthetic
     '((source . "shell") (state . "completed")) "" "make test")
    (opencode-session-test--synthetic
     '((source . "codemode") (state . "completed")) "" "1 + 1")
    (should (string-search "↳ Shell finished · make test" (buffer-string)))
    (should (string-search "↳ Script finished · 1 + 1" (buffer-string)))))

(ert-deftest opencode-subagent-hidden-outputs-test ()
  "Hiding agents omits subagent calls, status lines and synthetic reports."
  (with-opencode-session-test-buffer
    (let ((opencode-hidden-outputs '(agents))
          (input '((agent . "build") (description . "hidden task"))))
      (opencode--output "request\n\n")
      (opencode-session-test--tool "subagent" "running" input nil "call")
      (opencode-session-test--tool "subagent" "completed" input nil "call" nil
                                   '((sessionID . "ses_hidden")
                                     (status . "running")))
      (opencode-session-test--synthetic
       '((source . "subagent") (childID . "ses_hidden") (agent . "Build")
         (state . "completed"))
       "<background-result kind=\"subagent\">\nhidden body\n</background-result>"
       "hidden task")
      (should-not (string-search "hidden task" (buffer-string)))
      (should-not (string-search "⏳" (buffer-string)))
      (should-not (string-search "finished" (buffer-string)))
      (opencode-session-test--synthetic
       '((source . "shell") (state . "completed")) "" "shell done")
      (should (string-search "↳ Shell finished · shell done" (buffer-string))))))

(ert-deftest opencode-subagent-replay-test ()
  "Replaying a finished subagent call and its synthetic report shows both."
  (with-opencode-session-test-buffer
    (opencode--replay-session-messages
     (list
      (opencode-session-test--assistant
       '(((type . "tool") (id . "call") (name . "subagent")
          (state . ((status . "completed")
                    (input . ((agent . "build") (description . "replay work")))
                    (metadata . ((sessionID . "ses_replayed")))
                    (content . nil))))
         ((type . "text") (text . "After"))))
      '((id . "msg_2") (type . "synthetic")
        (text . "<background-result kind=\"subagent\" sessionID=\"ses_replayed\" state=\"completed\" description=\"replay work\">\nReplayed body\n</background-result>")
        (description . "replay work")
        (metadata . ((source . "subagent") (childID . "ses_replayed")
                     (agent . "Explore") (state . "completed"))))))
    (should (string-search "🤖 build: replay work" (buffer-string)))
    (should (string-search "↳ Explore finished · replay work" (buffer-string)))
    (should (string-search "Replayed body" (buffer-string)))
    (should (equal "session" (gethash "ses_replayed" opencode--subagent-parents)))
    (goto-char (point-min))
    (search-forward "🤖 build: replay work")
    (let ((button (button-at (match-beginning 0))))
      (should button)
      (should (eq (button-get button 'action)
                  #'opencode--visit-subagent-session))
      (should (equal (button-get button 'button-data) "ses_replayed")))))

(ert-deftest opencode-subagent-formatter-test ()
  "Subagent calls show continuations, models, and explore calls."
  (should (equal (opencode--format-tool-call
                  "subagent" '((agent . "build") (description . "again")
                               (sessionID . "ses_child")))
                 "↳ Continue subagent: again"))
  (should (equal (opencode--format-tool-call
                  "subagent" '((agent . "build") (description . "work")
                               (model . "provider/model#variant")))
                 "🤖 build: work · provider/model#variant"))
  (should (equal (opencode--format-tool-call
                  "subagent" '((agent . "explore") (description . "find")
                               (model . "p/m")))
                 "🔍 Explore: find · p/m"))
  (should (equal (opencode--format-tool-call
                  "subagent" '((description . "anon")))
                 "🤖 Subagent: anon")))

(ert-deftest opencode-keybindings-menu-test ()
  "The chat menu shows the session's state, its submenus, and essentials, in a column each side by side.
Entries other than the submenus run commands bound in the chat, and the
state labels render."
  (with-opencode-session-test-buffer
    (unwind-protect
        (progn
          (goto-char (opencode--session-process-position))
          (opencode-show-keybindings)
          (should (transient-active-prefix 'opencode-keybindings))
          ;; Transient adds its own common-command suffixes; skip those.
          (let ((suffixes
                 (seq-remove (lambda (suffix)
                               (string-prefix-p
                                "transient-"
                                (symbol-name (oref suffix command))))
                             transient--suffixes))
                (maps (list opencode-session-mode-map hs-minor-mode-map)))
            (dolist (suffix suffixes)
              (should (or (memq (oref suffix command)
                                opencode-keybindings-menus)
                          (where-is-internal (oref suffix command) maps))))
            (should (seq-some (lambda (suffix)
                                (and (equal (key-description
                                             (kbd (oref suffix key)))
                                            "n")
                                     (eq (oref suffix command)
                                         'opencode-new-session)))
                              suffixes))
            (should (seq-some (lambda (suffix)
                                (and (equal (key-description
                                             (kbd (oref suffix key)))
                                            "RET")
                                     (eq (oref suffix command)
                                         'opencode-send-input)))
                              suffixes)))
          (with-current-buffer " *transient*"
            (goto-char (point-min))
            (search-forward "Model: " nil t)
            ;; The sections sit side by side: the row of the state's
            ;; first entry also holds the first entry of each other.
            (let ((row (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))))
              (dolist (label '("Model: " "Model and agent" "send the input"))
                (should (string-search label row))))
            (dolist (label '("Reasoning: " "Agent: "))
              (should (search-forward label nil t)))))
      (when (transient-active-prefix 'opencode-keybindings)
        (transient--emergency-exit)))))

(ert-deftest opencode-keybindings-submenus-test ()
  "Each chat submenu offers only commands bound in the chat."
  (with-opencode-session-test-buffer
    (unwind-protect
        (dolist (menu opencode-keybindings-menus)
          (transient-setup menu)
          (should (transient-active-prefix menu))
          ;; Transient adds its own common-command suffixes; skip those.
          (let ((suffixes
                 (seq-remove (lambda (suffix)
                               (string-prefix-p
                                "transient-"
                                (symbol-name (oref suffix command))))
                             transient--suffixes))
                (maps (list opencode-session-mode-map hs-minor-mode-map)))
            (dolist (suffix suffixes)
              (should (where-is-internal (oref suffix command) maps))))
          (transient--emergency-exit))
      (when (transient-active-prefix)
        (transient--emergency-exit)))))

(ert-deftest opencode-keybindings-submenu-open-test ()
  "The Menus group of the chat menu opens its submenus, and q quits them."
  (with-opencode-session-test-buffer
    (unwind-protect
        (save-window-excursion
          ;; Keys run in the selected window's buffer, so show this one.
          (switch-to-buffer (current-buffer))
          (goto-char (opencode--session-process-position))
          (opencode-show-keybindings)
          (execute-kbd-macro (kbd "M"))
          (should (transient-active-prefix 'opencode-keybindings-model))
          (with-current-buffer " *transient*"
            (goto-char (point-min))
            (should (search-forward "Model: " nil t)))
          (execute-kbd-macro (kbd "q"))
          (should-not (transient-active-prefix
                       'opencode-keybindings-model)))
      (when (transient-active-prefix)
        (transient--emergency-exit)))))

(ert-deftest opencode-keybindings-menu-state-test ()
  "Cycling the reasoning level from the chat menu keeps it open, and its
state label updates to the level just selected."
  (with-opencode-session-test-buffer
    (cl-letf (((symbol-function 'opencode--current-model)
               (lambda ()
                 '((name . "Model")
                   (variants . (((id . "low"))
                                ((id . "medium"))
                                ((id . "high"))))))))
      (setq opencode-session-agent
            (list '(id . "a") (list 'model '(id . "m") '(variant . "low"))))
      (unwind-protect
          (save-window-excursion
            ;; Keys run in the selected window's buffer, so show this one.
            (switch-to-buffer (current-buffer))
            (goto-char (opencode--session-process-position))
            (opencode-show-keybindings)
            (execute-kbd-macro (kbd "C-M-i"))
            (should (transient-active-prefix 'opencode-keybindings))
            (should (equal "medium"
                           (map-nested-elt opencode-session-agent
                                           '(model variant))))
            (with-current-buffer " *transient*"
              (goto-char (point-min))
              (should (search-forward "Reasoning: medium ●○" nil t))))
        (when (transient-active-prefix)
          (transient--emergency-exit))))))

(ert-deftest opencode-keybindings-prompt-test ()
  "A ? that isn't at the start of the input is inserted as usual."
  (with-opencode-session-test-buffer
    (goto-char (opencode--session-process-position))
    (insert "what")
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (execute-kbd-macro (kbd "?"))
      (should (equal "what?"
                     (buffer-substring-no-properties
                      (opencode--session-process-position) (point))))
      (should-not (transient-active-prefix 'opencode-keybindings)))))

(provide 'opencode-sessions-test)
;;; opencode-sessions-test.el ends here
