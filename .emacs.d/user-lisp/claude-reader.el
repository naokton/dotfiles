;;; claude-reader.el --- Read Claude Code messages in a variable-pitch buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; Claude Code draws its TUI on a monospace grid, so its terminal buffer
;; cannot use `variable-pitch-mode'.  This package shows the conversation
;; of the Claude Code session running in a ghostel terminal in a separate
;; `markdown-ts-view-mode' buffer, the reader, where prose can be
;; variable-pitch.  The reader is shown in the terminal's window, and quitting
;; the reader shows the terminal there again.
;;
;; Claude Code writes the id of its session in ~/.claude/sessions/PID.json,
;; where PID is the pid of the terminal's foreground process.  The transcript of
;; the session is a JSONL file under ~/.claude/projects/, named after the id.
;; A timer appends new transcript lines while the reader is shown.  After
;; /clear or /resume, the reader shows the terminal's new session.  The
;; reader's mode line shows the program status that Claude Code reports to the
;; terminal, as the mode line of ghostel does.
;;
;; A past session, opened from claude-reader-history.el, has no terminal until
;; `claude-reader-show-terminal' resumes the session in a new terminal.
;;
;; The buffer name of a reader has the title of the session, and changes when
;; the title or the terminal's session changes.
;;
;; `claude-reader-btw' asks a side question in a fork of the session.  Claude
;; Code saves the fork as a separate session, named "btw: QUESTION".
;;
;; The messages of a subagent are in a separate transcript,
;; SESSION/subagents/agent-ID.jsonl, next to the transcript of the session.
;; Some subagents send their report to the session as a message.  The tool
;; result or the task notification of such a subagent only says that the report
;; came as a message.
;;
;; The emacs-claude-reader mod of Claude Code, in .claude/skills of the dotfiles
;; repository, saves data for the reader in
;; ~/.cache/claude-reader/SESSION-ID.json.  The mode line shows the model, the
;; effort and the context usage, and the header line the rate limit usage.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'kinsoku)
(require 'markdown-ts-mode)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'text-property-search)

(declare-function ghostel "ghostel")
(declare-function ghostel-command-running-p "ghostel")
(declare-function ghostel-foreground-pid "ghostel")
(declare-function ghostel-send-string "ghostel")
(declare-function ghostel-status-mode-line "ghostel-status")
;; The reader of a past session can use these functions before ghostel is
;; loaded.
(autoload 'ghostel--file-uri-decode "ghostel")
(autoload 'ghostel--goto-file-location "ghostel-links")
(autoload 'ghostel-exec "ghostel")
(defvar ghostel-program-status)

(defgroup claude-reader nil
  "Read Claude Code messages in a variable-pitch buffer."
  :group 'tools)

(defcustom claude-reader-directory (expand-file-name "~/.claude/")
  "Claude Code's configuration directory."
  :type 'directory)

(defcustom claude-reader-show-tools t
  "When non-nil, show a one-line summary of each tool call.
The input and output of a tool call can be opened below the summary."
  :type 'boolean)

(defcustom claude-reader-image-max-width 600
  "Maximum width in pixels of the images the user pasted."
  :type 'natnum)

(defcustom claude-reader-image-max-height 400
  "Maximum height in pixels of the images the user pasted."
  :type 'natnum)

(defcustom claude-reader-toc-width 120
  "Maximum width in columns of a prompt's table of contents entry.
A full-width character counts as two columns."
  :type 'natnum)

(defcustom claude-reader-prompt-max-lines 10
  "Number of lines that a folded prompt shows, or nil to fold no prompts."
  :type '(choice (natnum :tag "Lines") (const :tag "Do not fold" nil)))

(defcustom claude-reader-interval 1.0
  "Seconds between checks for new transcript lines."
  :type 'number)

(defcustom claude-reader-terminal-height 11
  "Rows of the terminal that `claude-reader-show-terminal' shows below the reader.
11 rows fit Claude Code's prompt and status line."
  :type 'natnum)

(defface claude-reader-prompt '((t :inherit (bold font-lock-keyword-face)))
  "Face for the user's prompts.")

(defface claude-reader-usage-high '((t :inherit (bold warning)))
  "Face for a context or rate limit usage of 50% or more.")

(defface claude-reader-usage-very-high '((t :inherit bold :foreground "#c76000"))
  "Face for a context or rate limit usage of 80% or more.")

(defface claude-reader-tool '((t :inherit shadow :height 0.9))
  "Face for tool call summaries.")

(defface claude-reader-done '((t :inherit shadow :height 0.9))
  "Face for times and durations.
Used for the time above a prompt, and for the line that ends a turn.")

(defface claude-reader-rule
  '((t :inherit markdown-ts-thematic-break :overline t :extend t))
  "Face for the empty line whose top edge is the rule above a prompt.")

(defface claude-reader-table-rule '((t :inherit shadow))
  "Face for the lines below a table's header and between its rows.")

(defface claude-reader-image '((t :box (:line-width 1 :color "gray60")))
  "Face for the images the user pasted.")

(defface claude-reader-fold '((t :inherit shadow :height 0.9 :weight normal))
  "Face for the buttons on a long prompt, a report or a tool call.")

(defface claude-reader-opened '((t :background "#eaf1fb" :extend t))
  "Face that sets opened text apart from Claude's own text.
Used for a subagent's report, and for the input and output of a tool call.")

(defconst claude-reader--prompt-columns 80
  "Columns that count as one line of a prompt, in windows of any width.")

(defvar claude-reader--status-directory "~/.cache/claude-reader/"
  "Where the emacs-claude-reader mod saves the model and usage of each session.")

(defvar claude-reader--timer nil)

(defvar-local claude-reader--terminal nil
  "The ghostel buffer whose Claude Code session this buffer shows.
The value is nil for a past session that was not resumed.")
(defvar-local claude-reader--session-id nil
  "The id of the session in the terminal, from Claude Code's session file.")
(defvar-local claude-reader--transcript nil
  "The transcript file shown, or nil before one is found.")
(defvar-local claude-reader--title nil
  "The session's title, as `claude-reader--newer-title' returns it.")
(defvar-local claude-reader--offset 0
  "Bytes of `claude-reader--transcript' already shown.")
(defvar-local claude-reader--last-kind nil
  "Kind of the last part inserted, or nil before one.
The kinds are listed in `claude-reader--entry-parts'.")
(defvar-local claude-reader--work-start nil
  "When the last work started, as a Lisp time.
Work continues in a later turn if an event, not a prompt, starts that turn.")
(defvar-local claude-reader--working nil
  "Non-nil during a turn, from the prompt or event that starts the turn.")
(defvar-local claude-reader--prompts nil
  "The prompts in the buffer, the last first, as (START TITLE TIME TURN) lists.
START is a marker at the prompt, and TITLE is the start of the text.  TIME is
when the prompt was sent, as a Lisp time, or nil.  TURN is the fold that
hides the text between the prompt and the next prompt.")
(defvar-local claude-reader--toggled nil
  "The folds that the user opened or closed, to restore after a redraw.
Each element is the id of an open tool call, the uuid of an open prompt or
report, or (turn . UUID) for a closed turn.")
(defvar-local claude-reader--width nil
  "The width in columns that tables are fitted in, or nil before one is known.")
(defvar-local claude-reader--mode-line-info nil
  "The session's model, effort and context usage, for the mode line, or nil.")
;; Without this, the mode line would ignore the text properties of the value.
(put 'claude-reader--mode-line-info 'risky-local-variable t)
(add-to-list 'mode-line-misc-info 'claude-reader--mode-line-info t)
(defvar-local claude-reader--limits nil
  "The session's rate limit usage, for the header line, or nil.")
(defvar-local claude-reader--turn-model nil
  "The model and effort of the last reply in this turn, or nil before one.")
(defvar-local claude-reader--context 0
  "The tokens of the conversation up to the last reply, or 0 before one.")
(defvar-local claude-reader--work-context 0
  "What `claude-reader--context' was when the last work started.
For the first work, the value is the tokens that Claude read to write the
first reply.")
(defvar-local claude-reader--last-uuid nil
  "The uuid of the last transcript entry read.")
(defvar-local claude-reader--agent-id nil
  "The id of the subagent whose transcript this buffer shows, or nil.")
(defvar-local claude-reader--session-directory nil
  "In a subagent's reader, the working directory of the session's reader.")

;;; Major mode

(defvar-keymap claude-reader-mode-map
  "b" #'claude-reader-btw
  "g" #'claude-reader-refresh
  "i" #'claude-reader-show-terminal
  "n" #'claude-reader-next-prompt
  "o" #'claude-reader-open-agent
  "p" #'claude-reader-previous-prompt
  "q" #'quit-window
  "TAB" #'claude-reader-toggle-fold
  "<backtab>" #'claude-reader-toggle-turns
  "<remap> <forward-button>" #'claude-reader-next-button
  "<remap> <backward-button>" #'claude-reader-previous-button)

(defun claude-reader--markdown-p (node)
  "Return non-nil if the inline markup in NODE should be parsed.
Return nil in tool and event lines, which are plain text, and in table
headers, which have their own faces."
  (let ((start (treesit-node-start node)))
    (not (or (get-text-property start 'claude-reader-plain)
             (get-text-property start 'claude-reader-table-header)))))

(defun claude-reader--inline-range (node _offset)
  "Return the range of the inline NODE, ending before any table header in NODE."
  (let ((beg (treesit-node-start node))
        (end (treesit-node-end node)))
    (cons beg (or (text-property-any beg end 'claude-reader-table-header t) end))))

(defun claude-reader--fill-prefix (prefix)
  "Return PREFIX, the indent of wrapped lines, with the background of the line.
PREFIX is nil in a code block.  The indent of the line is then used."
  (let ((prefix (or prefix (and (looking-at adaptive-fill-regexp)
                                (match-string 0))))
        (face (cond ((get-char-property (point) 'claude-reader-opened)
                     'claude-reader-opened)
                    ((get-char-property (point) 'markdown-ts-code-block)
                     'markdown-ts-code-block-markup-hidden))))
    (when (and prefix face)
      (add-face-text-property 0 (length prefix) face t prefix))
    prefix))

(define-advice markdown-ts--fontify-code-block (:after (node &rest _) claude-reader)
  "Put the background of code blocks below that of opened text.
Opened text has an overlay with the priority -1, so use a lower priority."
  (when-let* (((derived-mode-p 'claude-reader-mode))
              (ov (cdr (get-char-property-and-overlay
                        (treesit-node-start node) 'markdown-ts-code-block))))
    (overlay-put ov 'priority -2)))

(define-derived-mode claude-reader-mode markdown-ts-view-mode "Claude Reader"
  "Major mode for reading a Claude Code session's messages."
  ;; Disable undo, which would only keep copies of the generated text.
  (buffer-disable-undo)
  (visual-line-mode 1)
  ;; Disable folding by heading.  Such a fold would not stop at the next
  ;; prompt, because prompts are not headings.
  (outline-minor-mode -1)
  ;; Skip folded lines in `next-logical-line'.
  ;; Turning off `outline-minor-mode' has set `line-move-ignore-invisible' to
  ;; nil.
  (setq-local line-move-ignore-invisible t)
  ;; Wrap Japanese text between characters, not only at spaces.
  (setq-local word-wrap-by-category t)
  ;; Use our own names for the `display' and `invisible' properties.  font-lock
  ;; removes the properties with the standard names when it fontifies the text.
  (setq-local char-property-alias-alist
              (append '((display claude-reader-display)
                        (invisible claude-reader-invisible))
                      char-property-alias-alist))
  ;; Parse inline markup only where `claude-reader--markdown-p' allows.  The
  ;; first setting of the parent mode parses inline markup everywhere, so
  ;; replace that setting.
  (setq-local treesit-range-settings
              (append (treesit-range-rules
                       :embed 'markdown-inline :host 'markdown :local t
                       :range-fn #'claude-reader--inline-range
                       '(((inline) @markdown-inline
                          (:pred? claude-reader--markdown-p @markdown-inline))))
                      (cdr treesit-range-settings)))
  (font-lock-add-keywords nil '((claude-reader--fontify-table-headers)) 'append)
  ;; Each window that shows the reader has its own header line.  Redisplay
  ;; selects the window before the evaluation, so point is the window's point.
  (setq-local header-line-format '(:eval (claude-reader--header-line)))
  (setq-local imenu-create-index-function #'claude-reader--imenu-index)
  ;; A function that a mode hook adds can also set the face of the prefix.  With
  ;; depth -100, `claude-reader--fill-prefix' runs after such a function, and
  ;; adds the background to the final prefix.
  (add-function :filter-return (local 'adaptive-fill-function)
                #'claude-reader--fill-prefix '((depth . -100)))
  (add-function :around (local 'region-extract-function)
                #'claude-reader--extract-region)
  (add-function :around (local 'redisplay-highlight-region-function)
                #'claude-reader--highlight-region)
  ;; With depth 90, fit the tables after `center-margin-mode' sets the margins
  ;; in the same hook.  The width of the tables depends on the margins.
  (add-hook 'window-size-change-functions #'claude-reader--wrap-tables 90 t)
  (add-hook 'text-scale-mode-hook #'claude-reader--rewrap-tables nil t))

;;; Sessions

(defun claude-reader--read-json (file)
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'alist :null-object nil))))

(defun claude-reader--session-file (terminal)
  "Return Claude Code's session file for the foreground process of TERMINAL.
Return nil when TERMINAL is dead or Claude Code is not running there."
  (when-let* (((buffer-live-p terminal))
              (pid (with-current-buffer terminal (ghostel-foreground-pid)))
              (file (expand-file-name (format "sessions/%d.json" pid)
                                      claude-reader-directory))
              ((file-exists-p file)))
    file))

(defun claude-reader-terminal-session-id (terminal)
  "Return the id of the session in TERMINAL, a ghostel buffer, or nil if unknown."
  (when-let* ((file (claude-reader--session-file terminal)))
    (alist-get 'sessionId (claude-reader--read-json file))))

(defun claude-reader--session-terminal (id)
  "Return the ghostel buffer where the session ID runs, or nil."
  (seq-find (lambda (terminal)
              (equal id (claude-reader-terminal-session-id terminal)))
            (match-buffers '(major-mode . ghostel-mode))))

(defun claude-reader--session-pid (id)
  "Return the pid of a running Claude Code process with the session ID, or nil."
  (seq-some (lambda (file)
              (let* ((session (claude-reader--read-json file))
                     (pid (alist-get 'pid session)))
                (and (equal id (alist-get 'sessionId session))
                     ;; Check that the process is Claude Code.  The session
                     ;; file of a killed Claude Code remains, and another
                     ;; process can get the same pid.
                     (string-match-p "claude" (or (alist-get 'args (process-attributes pid))
                                                  ""))
                     pid)))
            (file-expand-wildcards
             (expand-file-name "sessions/*.json" claude-reader-directory))))

(defun claude-reader--find-transcript (id)
  "Return the transcript file of the session ID, or nil."
  (car (file-expand-wildcards
        (expand-file-name (format "projects/*/%s.jsonl" id)
                          claude-reader-directory))))

(defun claude-reader--agent-file (id extension)
  "Return the name of the file with EXTENSION for the subagent ID.
All subagents of a session, including those that a subagent started, have
their files in the same directory."
  (expand-file-name (format "agent-%s%s" id extension)
                    (if claude-reader--agent-id
                        (file-name-directory claude-reader--transcript)
                      (expand-file-name
                       "subagents"
                       (file-name-sans-extension claude-reader--transcript)))))

(defun claude-reader--agent-info (id key)
  (alist-get key
             (claude-reader--read-json (claude-reader--agent-file id ".meta.json"))))

(defun claude-reader--agent-directory (id)
  "Return the worktree of the subagent ID.
If the subagent has none, return the directory of the agent that started it."
  (let ((worktree (claude-reader--agent-info id 'worktreePath))
        (parent (claude-reader--agent-info id 'parentAgentId)))
    (cond ((and worktree (file-directory-p worktree))
           (file-name-as-directory worktree))
          (parent (claude-reader--agent-directory parent))
          (t (or claude-reader--session-directory default-directory)))))

;;; Transcript entries

(defun claude-reader--parse-entry ()
  (json-parse-buffer :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun claude-reader--read-entries (file offset size)
  "Return (ENTRIES . NEW-OFFSET) for the lines of FILE from byte OFFSET to SIZE.
SIZE is the byte position to stop at, or nil for the end of FILE.  ENTRIES
are the lines parsed as JSON, without malformed lines.  NEW-OFFSET is before
a last line that is only partly written, so that the next read starts with
that line."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil offset size)
    (goto-char (point-max))
    (if (not (search-backward "\n" nil t))
        (cons nil offset)
      ;; The buffer is unibyte, so END - 1 bytes are before the position END.
      (let ((end (1+ (point)))
            (entries nil))
        (goto-char (point-min))
        ;; Parse the lines in the buffer.  Some lines have megabytes of tool
        ;; output, and would be slow to copy into strings.  The buffer needs no
        ;; decoding, because `json-parse-buffer' decodes UTF-8.
        (while (progn (skip-chars-forward "\n") (< (point) end))
          (let ((start (point)))
            (condition-case nil
                (push (claude-reader--parse-entry) entries)
              (error (goto-char start)
                     (forward-line 1)))))
        (cons (nreverse entries) (+ offset (1- end)))))))

(defun claude-reader--has-block-p (content type)
  "Return non-nil if the message CONTENT has a block of TYPE."
  (and (listp content)
       (seq-some (lambda (block) (equal (alist-get 'type block) type))
                 content)))

(defconst claude-reader--title-fields
  '(("custom-title" . customTitle) ("ai-title" . aiTitle) ("last-prompt" . lastPrompt))
  "Alist of (TYPE . FIELD), the best type of title first.
An entry of TYPE has a title in FIELD.")

(defun claude-reader--title-rank (type)
  "Return the rank of titles in entries of TYPE, or 0 if they have none.
A better title has a higher rank."
  (length (member type (mapcar #'car claude-reader--title-fields))))

(defun claude-reader--newer-title (title entry)
  "Return the session's title in ENTRY, or TITLE if ENTRY has none.
A title is (RANK . TEXT).  Also return TITLE if the title in ENTRY has a
lower rank."
  (let* ((type (alist-get 'type entry))
         (rank (claude-reader--title-rank type))
         (field (cdr (assoc type claude-reader--title-fields)))
         (text (and field (alist-get field entry))))
    ;; Ignore empty titles.  Claude Code can write an empty custom title.
    (if (and text (not (string-blank-p text)) (>= rank (or (car title) 0)))
        (cons rank (truncate-string-to-width
                    (string-clean-whitespace text) 100 nil nil "…"))
      title)))

(defun claude-reader--entry-model (entry)
  (when-let* (((equal (alist-get 'type entry) "assistant"))
              (id (alist-get 'model (alist-get 'message entry)))
              ;; Claude Code records an API error as a message of this model.
              ((not (equal id "<synthetic>"))))
    ;; The effort is nil if Claude Code was older than 2.1.212.
    (claude-reader--format-model id (alist-get 'effort entry))))

(defun claude-reader--entry-context (entry)
  "Return (READ . TOTAL) if ENTRY is Claude's message, or nil.
READ is the number of tokens that Claude read to write the message,
including the system prompt.  TOTAL also includes the tokens of the message."
  (let-alist (alist-get 'usage (alist-get 'message entry))
    (let ((read (+ (or .input_tokens 0) (or .cache_read_input_tokens 0)
                   (or .cache_creation_input_tokens 0))))
      ;; An API error is recorded with 0 tokens.
      (when (> read 0)
        (cons read (+ read (or .output_tokens 0)))))))

(defun claude-reader--format-model (id effort)
  "Return the name of the model ID followed by EFFORT, which can be nil."
  (string-join (delq nil (list (claude-reader--model-name id) effort)) " "))

(defun claude-reader--model-name (id)
  (if (string-match (rx bos "claude-" (group (+ (any "a-z")))
                        "-" (group (+ digit))
                        (? "-" (group (** 1 2 digit)))
                        (? "-" (= 8 digit)) eos)
                    id)
      (concat (capitalize (match-string 1 id)) " " (match-string 2 id)
              (and (match-string 3 id) (concat "." (match-string 3 id))))
    id))

;;; Branches

;; The transcript is a tree, in which each entry has the uuid of its parent.
;; When the user edits a prompt or rewinds, the parent of the new prompt is an
;; earlier entry.  The entries between the parent and the new prompt stay in the
;; file, but are no longer part of the conversation.

(defun claude-reader--branch-parents (entries last)
  "Return (PARENTS . LAST) for ENTRIES, which follow the entry whose uuid is LAST.
PARENTS has an element for each entry.  If the entry starts a branch, the
element is the uuid of the entry's parent, or `root' for a new first
prompt, which has no parent.  Otherwise the element is nil.  The returned
LAST is the uuid of the last entry.

A prompt starts a branch if its parent is not the entry before the prompt.
The result of a tool call never starts a branch.  The parent of the result
is the call, and with parallel calls, other entries can be between the two."
  (cons (mapcar (lambda (entry)
                  (when-let* ((uuid (alist-get 'uuid entry)))
                    (let ((parent (alist-get 'parentUuid entry)))
                      (prog1 (and last (not (equal parent last))
                                  (equal (alist-get 'type entry) "user")
                                  (not (claude-reader--has-block-p
                                        (alist-get 'content (alist-get 'message entry))
                                        "tool_result"))
                                  (or parent 'root))
                        (setq last uuid)))))
                entries)
        last))

(defun claude-reader--current-entries (entries parents)
  "Return ENTRIES without the branches that the user discarded.
ENTRIES must begin at the start of a transcript.  PARENTS are the parents
that `claude-reader--branch-parents' returned for ENTRIES."
  (let ((positions (make-hash-table :test #'equal))
        (kept nil)
        (i 0))
    ;; A new first prompt, whose parent is `root', discards all entries before
    ;; it.
    (puthash 'root -1 positions)
    (seq-mapn (lambda (entry parent)
                (when-let* ((pos (and parent (gethash parent positions))))
                  (while (and kept (> (caar kept) pos))
                    (pop kept)))
                (push (cons i entry) kept)
                (when-let* ((uuid (alist-get 'uuid entry)))
                  (puthash uuid i positions))
                (setq i (1+ i)))
              entries parents)
    (mapcar #'cdr (nreverse kept))))

;;; Parts of entries

(defun claude-reader--prompt (content time human &optional role)
  "Return the prompt part for what the user sent in CONTENT at TIME.
HUMAN is non-nil if the message is known to be a prompt.  Return nil if
CONTENT has only tool results or <system-reminder> blocks, or, unless HUMAN
is non-nil, output such as <local-command-stdout>.

The text of a slash command is its command line, and the text of a shell
command typed after `!' is `! COMMAND'.  If ROLE is nil, a slash command
that is not HUMAN gets the role command.  Claude Code runs such a command,
for example /theme, without starting a turn.  A slash command that runs a
skill starts a turn, and is HUMAN."
  (unless (claude-reader--has-block-p content "tool_result")
    (let* ((blocks (if (stringp content)
                       (list `((type . "text") (text . ,content)))
                     content))
           (text (string-trim
                  (mapconcat (lambda (b)
                               (let ((text (alist-get 'text b)))
                                 (if (and (equal (alist-get 'type b) "text")
                                          (stringp text)
                                          (not (string-prefix-p
                                                "<system-reminder>" text)))
                                     text
                                   "")))
                             blocks "\n")))
           (images (seq-keep (lambda (b)
                               (and (equal (alist-get 'type b) "image")
                                    (alist-get 'data (alist-get 'source b))))
                             blocks)))
      (when (string-match "<command-name>\\([^<]*\\)</command-name>" text)
        (let ((command (match-string 1 text)))
          (unless (or human role) (setq role 'command))
          (setq text (string-trim
                      (concat command " "
                              (and (string-match
                                    "<command-args>\\(\\(?:.\\|\n\\)*?\\)</command-args>"
                                    text)
                                   (match-string 1 text)))))))
      ;; Show a shell command as code, so that * and _ are not read as
      ;; Markdown.
      (when (string-match "\\`<bash-input>\\(\\(?:.\\|\n\\)*\\)</bash-input>\\'" text)
        (setq text (format "`! %s`" (string-trim (match-string 1 text)))))
      (unless (or (and (not human) (string-prefix-p "<" text))
                  (and (string-empty-p text) (null images)))
        (list 'prompt :text text :images images :time time :role role)))))

(defun claude-reader--unescape (text)
  "Undo the escapes that Claude Code writes in the tags of TEXT."
  (string-replace "&amp;" "&"
                  (string-replace "&gt;" ">" (string-replace "&lt;" "<" text))))

(defun claude-reader--handed-back-p (reply)
  "Return non-nil if REPLY only says that the report came as another message."
  (string-prefix-p "This agent's report was delivered to you as a message from"
                   reply))

(defun claude-reader--handback-report (origin)
  "Return the subagent's report in ORIGIN, the origin of a message, or nil."
  (or (alist-get 'handbackReportText origin)
      ;; Claude Code 2.1.296 records the report only in the text of the message,
      ;; indented by two spaces.
      (when-let* ((body (alist-get 'body origin))
                  (head "The report follows:\n")
                  (beg (string-search head body)))
        (replace-regexp-in-string "^  " ""
                                  (substring body (+ beg (length head)))))))

(defun claude-reader--handback (origin time role)
  "Return the event part for a message from ORIGIN, or nil.
Return nil if the message is not a subagent's report.  The message came at
TIME, and ROLE is a role of an event in `claude-reader--entry-parts'."
  (when-let* (((alist-get 'handback origin))
              (id (alist-get 'from origin)))
    (list 'event
          :name (alist-get 'name origin)
          :time time
          :role role
          ;; If the report is not found, keep ID, to let the user open the
          ;; subagent's conversation.
          :report (cons id (string-trim
                            (or (claude-reader--handback-report origin) ""))))))

(defun claude-reader--notification (text time)
  "Return the event part for a task notification TEXT that came at TIME.
Return nil if the report of the task came as another message."
  (let* ((field (lambda (tag)
                  (when-let* ((open (format "<%s>" tag))
                              (beg (string-search open text))
                              (end (string-search (format "</%s>" tag) text beg)))
                    (claude-reader--unescape
                     (substring text (+ beg (length open)) end)))))
         (id (funcall field "task-id"))
         (summary (or (funcall field "summary") "Background task update"))
         (reply (string-trim (or (funcall field "result") ""))))
    (unless (claude-reader--handed-back-p reply)
      (list 'event
            :text summary
            :time time
            ;; Keep the id of a subagent even without a reply, which a failed
            ;; subagent may not have.  A background command also has an id, but
            ;; no conversation to open.
            :report (when (and id (or (not (string-empty-p reply))
                                      (string-prefix-p "Agent \"" summary)))
                      (cons id reply))))))

(defun claude-reader--agent-result (result time)
  "Return the event part for RESULT, a toolUseResult, or nil.
Return nil if RESULT is not a subagent's report."
  (when-let* (((consp result))
              ((equal (alist-get 'status result) "completed"))
              (id (alist-get 'agentId result))
              (reply (string-trim
                      (mapconcat (lambda (b) (or (alist-get 'text b) ""))
                                 (alist-get 'content result) "\n")))
              ((not (claude-reader--handed-back-p reply))))
    (list 'event
          :name (alist-get 'agentType result)
          :time time
          :role 'result
          :report (cons id reply))))

(defun claude-reader--queued-part (attachment time)
  "Return the part for a message that came at TIME while Claude was working.
Return nil if ATTACHMENT is not such a message, or should not be shown."
  (let* ((mode (alist-get 'commandMode attachment))
         (prompt (alist-get 'prompt attachment))
         (origin (alist-get 'origin attachment))
         (human (and (equal mode "prompt")
                     (member (alist-get 'kind origin) '(nil "human")))))
    (when (equal (alist-get 'type attachment) "queued_command")
      (cond ((claude-reader--handback origin time 'result))
            ((and (equal mode "task-notification") (stringp prompt))
             ;; Show a task notification only if it has a report.
             (let ((event (claude-reader--notification prompt time)))
               (and (plist-get (cdr event) :report) event)))
            (t (claude-reader--prompt prompt time human 'queued))))))

(defun claude-reader--block-part (block entry)
  "Return the part to show for BLOCK of Claude's message ENTRY, or nil."
  (pcase (alist-get 'type block)
    ((or "text"
         ;; Show the progress updates that Claude writes while working.  Claude
         ;; Code records a progress update as thinking, in an entry that has
         ;; staysIfReplyIsCut.
         (and "thinking" (guard (alist-get 'staysIfReplyIsCut entry))))
     (let ((text (string-trim (or (alist-get 'text block)
                                  (alist-get 'thinking block)
                                  ""))))
       (unless (string-empty-p text) (list 'text :text text))))
    ("tool_use"
     (if (equal (alist-get 'name block) "SubagentHandback")
         ;; A subagent hands back its report with this tool call.  Show the
         ;; report as the last text of the subagent's conversation.
         (when-let* ((report (alist-get 'message (alist-get 'input block))))
           (list 'text :text (string-trim report)))
       (list 'tool :block block)))))

(defun claude-reader--turn-end-p (entry)
  "Return non-nil if ENTRY, Claude's message, ends a turn.
Claude Code also records a turn_duration entry at the end of a turn, but
only when it runs in its TUI."
  (let ((message (alist-get 'message entry)))
    (and (or (equal (alist-get 'stop_reason message) "end_turn")
             (alist-get 'isApiErrorMessage entry))
         ;; The thinking of a message is in a separate entry, before the entry
         ;; with the text.  Require text, to find the end only once.
         (claude-reader--has-block-p (alist-get 'content message) "text"))))

(defun claude-reader--entry-parts (entry)
  "Return the parts of transcript ENTRY to show, as (KIND . PLIST) lists.
The kinds, and the keys of PLIST for each, are as follows.  The :time is an
ISO 8601 time.

`prompt' is what the user sent.
  :text, :time
  :images  the base64 data of the pasted images
  :role    `command' for a command that starts no turn, `queued' for a
           prompt sent while Claude was working, or nil
`text' is Claude's reply.
  :text
`tool' is a tool call.
  :block   the tool_use block
`event' is a subagent's report, or the notification of a background task.
  :time
  :text    the text to show, or nil if :name is given instead
  :name    the name or the type of the subagent that sent the report
  :report  (AGENT-ID . REPLY), or nil
  :role    `result' for a report that starts no turn, because Claude waited
           for the report or was working.  Otherwise nil.
`done' is the end of a turn, and `interrupted' an interruption by the user.
  :time"
  (let* ((content (alist-get 'content (alist-get 'message entry)))
         (time (alist-get 'timestamp entry))
         (origin (alist-get 'origin entry))
         (origin-kind (alist-get 'kind origin)))
    (pcase origin-kind
      ("peer"
       (list (or (claude-reader--handback origin time nil)
                 (list 'event
                       :text (format "Report from the %s agent"
                                     (or (alist-get 'name origin) ""))
                       :time time))))
      ("task-notification"
       (when-let* ((event (claude-reader--notification
                           (if (stringp content) content "") time)))
         (list event)))
      ((guard (or (alist-get 'isMeta entry)
                  (alist-get 'isCompactSummary entry))))
      (_
       (pcase (alist-get 'type entry)
         ("user"
          (when-let* ((part (or (claude-reader--agent-result
                                 (alist-get 'toolUseResult entry) time)
                                (claude-reader--prompt
                                 content time
                                 (or (equal origin-kind "human")
                                     ;; The first message of a subagent's
                                     ;; transcript is Claude's prompt.
                                     (and (alist-get 'isSidechain entry)
                                          (null (alist-get 'parentUuid entry))))))))
            (list (if (string-prefix-p "[Request interrupted by user"
                                       (or (plist-get (cdr part) :text) ""))
                      (list 'interrupted :time time)
                    part))))
         ("attachment"
          (when-let* ((part (claude-reader--queued-part
                             (alist-get 'attachment entry) time)))
            (list part)))
         ("assistant"
          (append
           (seq-keep (lambda (block) (claude-reader--block-part block entry))
                     (and (listp content) content))
           (when (claude-reader--turn-end-p entry)
             (list (list 'done :time time))))))))))

;;; Tables

;; `markdown-ts-view-mode' shows the source of a table, without aligning the
;; columns.  `markdown-ts-table-align-table' cannot align CJK text, because it
;; counts characters, not columns.  Padding each cell to its `string-width' is
;; not enough either, because a CJK character is often not exactly as wide as
;; two columns.  So the reader pads the cells with spaces, and displays the
;; spaces before each pipe as one space that stretches to the pipe's column.
;;
;; The pipes are displayed as spaces, and the rows of dashes as lines.  The
;; text of the buffer keeps both, so a copied table is still Markdown.
;;
;; The lines of a CJK font are often taller than those of other fonts, which
;; would make the height of the rows uneven.  So CJK characters are displayed
;; smaller, and cells are wrapped and padded by the width of the smaller
;; characters.
;;
;; The cells of a table wider than the window are wrapped.  A row then takes
;; several lines, and a row of dashes separates the rows.  The table keeps its
;; Markdown lines in a text property, to be wrapped again when the window's
;; width changes, and to be quoted.
;;
;; In Markdown, the header of a table is a single line.  If a header is wrapped,
;; the parser takes all its lines but the last for a paragraph, together with
;; any text right above.  The header would then look like a paragraph, so the
;; inline parser skips headers, and font-lock puts the header faces on them.
;;
;; The markdown grammar parses no inline markup in cells, so the mode would show
;; the source of a link there.  The reader replaces the source with the text of
;; the link, and makes the text a button.

(defconst claude-reader--link-query
  (treesit-query-compile
   'markdown-inline
   '((inline_link (link_text) @text (link_destination) @dest) @link)))

(defun claude-reader--mark-urls (beg end)
  (goto-char beg)
  (while (re-search-forward markdown-ts--bare-url-regexp end t)
    (let ((start (match-beginning 0)))
      (put-text-property start (point) 'claude-reader-link
                         (string-replace "\\|" "|" (buffer-substring-no-properties
                                                    start (point)))))))

(defun claude-reader--cell-links (cell)
  "Return CELL with each link replaced by its text.
The text has the destination of the link as `claude-reader-link'."
  (if (not (string-match-p ":\\|](" cell))
      cell
    (with-current-buffer (get-buffer-create " *claude-reader-cell*" t)
      (erase-buffer)
      ;; Replace each $ with another character of the same length, only to
      ;; find the links.  The grammar takes the text between two $ for math, and
      ;; finds no links there.
      (insert (string-replace "$" "_" cell))
      (let ((links
             (and (string-search "](" cell)
                  (seq-partition
                   (treesit-query-range (treesit-parser-create 'markdown-inline)
                                        claude-reader--link-query)
                   3)))
            (rest (point-max)))
        (erase-buffer)
        (insert cell)
        ;; Start from the last link, so that the positions of the other links
        ;; stay valid.
        (pcase-dolist (`((,beg . ,end) (,text-beg . ,text-end) (,dest-beg . ,dest-end))
                       (nreverse links))
          (claude-reader--mark-urls end rest)
          (put-text-property
           text-beg text-end 'claude-reader-link
           (replace-regexp-in-string
            "\\\\\\([[:punct:]]\\)" "\\1"
            (markdown-ts--unbracket-destination
             (buffer-substring-no-properties dest-beg dest-end))))
          (delete-region text-end end)
          (delete-region beg text-beg)
          (setq rest beg))
        (claude-reader--mark-urls (point-min) rest))
      (buffer-string))))

(defun claude-reader--split-row (line)
  "Return the trimmed cells of the table row LINE.
Each cell is converted by `claude-reader--cell-links'."
  (let ((row (replace-regexp-in-string "\\\\|" "\0" (string-trim line) t t)))
    (setq row (string-remove-suffix "|" (string-remove-prefix "|" row)))
    (mapcar (lambda (cell)
              (string-trim
               (claude-reader--cell-links (string-replace "\0" "\\|" cell))))
            (split-string row "|"))))

(defvar claude-reader--cjk-ratio 1
  "The displayed width of CJK characters, relative to their `string-width'.
The value is bound for each table by `claude-reader--format-table'.")

(defun claude-reader--columns (text)
  "Return the width in columns, maybe a fraction, that TEXT is displayed in."
  (- (string-width text)
     (* (- 1 claude-reader--cjk-ratio)
        (string-width (replace-regexp-in-string "\\C|+" "" text)))))

(defun claude-reader--space-to (n column)
  "Return N spaces, displayed as one that stretches to COLUMN."
  ;; Give COLUMN in widths of the font.  A bare number would ignore the size set
  ;; by `text-scale-mode'.
  (propertize (make-string n ?\s)
              'claude-reader-display `(space :align-to (,column . width))))

(defun claude-reader--pad (text width chars align column)
  "Return TEXT padded with spaces, and one more space on each side.
CHARS is the `string-width' to pad TEXT to, for when the text is copied.
WIDTH is the width to display TEXT in, starting at COLUMN.
ALIGN is left, right, center or unspecified."
  (let* ((part (pcase align ('right 1) ('center 0.5) (_ 0)))
         (gap (max 0 (- chars (string-width text))))
         (left (floor (* part gap)))
         (shown (* part (max 0 (- width (claude-reader--columns text))))))
    (concat (claude-reader--space-to (1+ left) (+ column shown))
            text
            (claude-reader--space-to (- (1+ gap) left) (+ column width 1)))))

(defun claude-reader--fit-widths (widths width)
  "Return the column WIDTHS, with the widest reduced to fit the table in WIDTH.
No column is reduced below 8, even if the table does not fit then."
  (let ((room (- width 1 (* 3 (length widths))))
        (cap (apply #'max widths))
        (fitted widths))
    (while (and (> cap 8) (> (apply #'+ fitted) room))
      (setq cap (1- cap)
            fitted (mapcar (lambda (w) (min w cap)) widths)))
    fitted))

(defun claude-reader--wrap-cell (text width)
  "Return the cell TEXT as a list of lines displayed in at most WIDTH columns.
Break TEXT at spaces and between Japanese characters, or else in a word."
  (if (<= (claude-reader--columns text) width)
      (list text)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      ;; Do not use `fill-region', which counts a CJK character as two
      ;; columns.
      (let ((kinsoku-limit 1)
            ;; Allow a line to end after a period with only one space.
            (sentence-end-double-space nil)
            (lines nil))
        (while (not (eobp))
          (let ((beg (point))
                (room width))
            (while-let ((char (char-after))
                        ;; `claude-reader--columns' would be too slow here.
                        (left (- room (* (char-width char)
                                         (if (aref (char-category-set char) ?|)
                                             claude-reader--cjk-ratio
                                           1))))
                        ((>= left 0)))
              (setq room left)
              (forward-char 1))
            (unless (eobp)
              (let ((end (point)))
                ;; Do not go past END.  To keep a 、 off the start of the next
                ;; line, `fill-move-to-break-point' can move beyond WIDTH.
                (setq fill-column (current-column))
                (forward-char 1)
                (fill-move-to-break-point beg)
                (when (> (point) end)
                  (goto-char end))))
            (push (string-trim-right (buffer-substring beg (point))) lines)
            (skip-chars-forward " \t")))
        (nreverse lines)))))

(defun claude-reader--format-row (cells widths chars &optional aligns)
  "Return the table row of CELLS, aligned, with its cells wrapped to WIDTHS.
The row has several lines if a cell is wrapped.  CHARS are the widths of the
columns by `string-width', and ALIGNS are their alignments."
  ;; Put a no-break space in an empty row, because the parser would end the
  ;; table at a row of spaces.  The no-break space is displayed as padding.
  (when (seq-every-p #'string-empty-p cells)
    (setq cells (list (propertize "\u00a0"
                                  'claude-reader-display '(space :align-to (3 . width))))
          aligns nil))
  (let ((wrapped (seq-mapn #'claude-reader--wrap-cell cells widths))
        (pipe (propertize "|" 'claude-reader-display " ")))
    (mapconcat
     (lambda (n)
       (let ((column 2))
         (concat
          (string-join
           (seq-map-indexed
            (lambda (width i)
              (prog1 (concat pipe
                             (propertize
                              (claude-reader--pad (or (nth n (nth i wrapped)) "")
                                                  width (nth i chars)
                                                  (nth i aligns) column)
                              'claude-reader-cell i))
                (setq column (+ column width 3))))
            widths))
          pipe)))
     (number-sequence 0 (1- (apply #'max (mapcar #'length wrapped))))
     "\n")))

(defun claude-reader--draw-rule (row widths char)
  "Return the table row ROW displayed as a line of CHAR across the column WIDTHS."
  (concat
   ;; Stretch the first character, and do not display it as " ".  A line wider
   ;; than the window would wrap after the space, and leave an empty line above.
   (propertize (substring row 0 1) 'claude-reader-display '(space :width (1 . width)))
   (propertize (substring row 1) 'claude-reader-display
               (propertize
                ;; Each column also has two spaces and a pipe.  Leave out the
                ;; last pipe.
                (make-string (+ (apply #'+ widths) (* 3 (length widths)) -1) char)
                'face 'claude-reader-table-rule))))

(defun claude-reader--row-rule (widths chars)
  "Return the dashes between the rows of a wrapped table, displayed as a line."
  (claude-reader--draw-rule
   ;; Put spaces between the dashes.  Otherwise the parser would take the row
   ;; above for a header.
   (claude-reader--format-row
    (mapcar (lambda (width)
              (string-join (make-list (/ (1+ width) 2) "-") " "))
            widths)
    widths chars)
   widths ?─))

(defun claude-reader--height (scale)
  ;; Multiply the height of the current face.  A bare number would multiply the
  ;; height of the default face, which `text-scale-mode' changes.  A
  ;; `fixed-pitch' face with its own size does not follow that change.
  `(height (* ,scale height)))

(defun claude-reader--text-size (text &optional scale)
  "Return the width and height in pixels of TEXT in a table.
If SCALE is non-nil, the font size of TEXT is multiplied by SCALE."
  (let ((remapping face-remapping-alist))
    (with-temp-buffer
      ;; Use the reader's remapping, because `variable-pitch-mode' also changes
      ;; the font of CJK text in tables.
      (setq-local face-remapping-alist remapping)
      (insert (propertize text 'face 'fixed-pitch
                          'display (and scale (claude-reader--height scale))))
      (let ((size (buffer-text-pixel-size)))
        ;; `buffer-text-pixel-size' does not count the part of the top line that
        ;; the window has scrolled out of view, so add that part.
        (cons (car size) (+ (cdr size) (window-vscroll nil t)))))))

(defun claude-reader--scale-cjk (table scale)
  "Return TABLE with the font of its CJK characters multiplied by SCALE."
  (replace-regexp-in-string
   "\\c|+" (lambda (text)
             (propertize text 'claude-reader-display (claude-reader--height scale)))
   table t t))

(defun claude-reader--header-rule (widths chars aligns)
  "Return the dashes below a table's header, displayed as a line."
  (claude-reader--draw-rule
   (concat "| "
           (string-join (seq-mapn #'markdown-ts--table-make-aligner chars aligns) " | ")
           " |")
   widths ?═))

(defun claude-reader--fontify-table-headers (limit)
  "Put the header faces on the table headers from point to LIMIT, for font-lock."
  (while-let ((beg (text-property-any (point) limit 'claude-reader-table-header t)))
    (goto-char (next-single-property-change
                beg 'claude-reader-table-header nil limit))
    (put-text-property beg (point) 'face
                       '(markdown-ts-table-header markdown-ts-table))))

(defun claude-reader--format-table (lines &optional width)
  "Return the table of the Markdown LINES aligned, and wrapped to WIDTH if non-nil.
The second of LINES is the row of dashes.
WIDTH is in columns of the font before `text-scale-mode' changes its size."
  (let* ((rows (mapcar #'claude-reader--split-row lines))
         (latin (claude-reader--text-size "a"))
         (scale (/ (float (cdr latin)) (cdr (claude-reader--text-size "あ"))))
         ;; Do not scale CJK characters that are not taller.
         (scale (and (< scale 1) scale))
         (claude-reader--cjk-ratio
          (/ (car (claude-reader--text-size "あ" scale)) 2.0 (car latin)))
         (aligns (mapcar (lambda (cell)
                           (cond ((and (string-prefix-p ":" cell)
                                       (string-suffix-p ":" cell))
                                  'center)
                                 ((string-suffix-p ":" cell) 'right)
                                 ((string-prefix-p ":" cell) 'left)
                                 (t 'unspecified)))
                         (nth 1 rows)))
         (widest (lambda (measure)
                   (seq-map-indexed
                    (lambda (_ i)
                      (apply #'max 3
                             (mapcar (lambda (row)
                                       (ceiling (funcall measure (or (nth i row) ""))))
                                     (cons (car rows) (cddr rows)))))
                    aligns)))
         (widths (funcall widest #'claude-reader--columns))
         (widths (if width
                     (claude-reader--fit-widths
                      widths (floor (* width (frame-char-width)) (car latin)))
                   widths))
         ;; Also align the text by `string-width', for when the table is copied.
         (chars (seq-mapn (lambda (width chars)
                            (min chars
                                 (ceiling width (min 1 claude-reader--cjk-ratio))))
                          widths (funcall widest #'string-width)))
         (format-row (lambda (row)
                       (claude-reader--format-row row widths chars aligns)))
         (body (mapcar format-row (cddr rows)))
         (rule (and (seq-some (lambda (row) (string-search "\n" row)) body)
                    (concat (claude-reader--row-rule widths chars) "\n")))
         (header (concat (propertize (funcall format-row (car rows))
                                     'claude-reader-table-header t)
                         "\n" (claude-reader--header-rule widths chars aligns)))
         (table (substring
                 (string-join
                  (seq-map-indexed
                   (lambda (row i)
                     (propertize (concat row "\n"
                                         (and (< 0 i (length body)) rule))
                                 'claude-reader-table-row i))
                   (cons header body)))
                 0 -1)))
    (propertize (if scale (claude-reader--scale-cjk table scale) table)
                'claude-reader-table lines
                'claude-reader-layout (list widths scale claude-reader--cjk-ratio))))

;;; Buttons

(defun claude-reader--select-clicked-window ()
  ;; `push-button' does not select the window that was clicked.
  (when (mouse-event-p last-command-event)
    (select-window (posn-window (event-start last-command-event)))))

(defun claude-reader--insert-button (label action help &rest properties)
  (apply #'insert-button label
         'action (lambda (button)
                   (claude-reader--select-clicked-window)
                   (funcall action button))
         'help-echo help
         'face 'claude-reader-fold
         'follow-link t
         ;; Show the button's face above the face of the overlay around it.
         'priority 1
         properties))

(defun claude-reader-next-button (n)
  "Move to the Nth next button that no fold hides."
  (interactive "p")
  ;; Keep point on the button.  If the button starts with hidden markup, Emacs
  ;; would move point out of the button after the command.
  (setq disable-point-adjustment t)
  (dotimes (_ (abs n))
    (let ((start (point))
          (step (if (< n 0) -1 1))
          (first nil))
      (forward-button step t t)
      (while (claude-reader--closed-fold (point))
        (when (eql (point) first)
          (goto-char start)
          (user-error "No other button"))
        (setq first (or first (point)))
        (forward-button step t t)))))

(defun claude-reader-previous-button (n)
  "Move to the Nth previous button that no fold hides."
  (interactive "p")
  (claude-reader-next-button (- n)))

;;; Links

;; `markdown-ts-mode' passes the destination of a link to `find-file'
;; unchanged, so a file:LINE, file#heading or file:// link opens a new empty
;; file.  The mode also makes no links from file names in plain text or code.
;; So the reader makes links from file names, and opens the files of all links
;; itself, in another window.

(defconst claude-reader--file-regexp
  (concat "\\(?:^\\|[^[:alnum:]_./~-]\\)"
          "\\([~[:alnum:]_.-]*/[^] \t\n:\"<>(){}[`'、。，．）」』]*"
          "[^] \t\n:\"<>(){}[`'.,;!?、。，．）」』]\\)"
          "\\(?::\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\)?")
  "Regexp matching a file name, with an optional :LINE[:COL].
The name, LINE and COL are groups 1, 2 and 3.
A file name is as in `ghostel-file-detection-path-regex', but also ends
before Japanese punctuation.")

(defun claude-reader--open-from (button function &rest args)
  "Call FUNCTION with ARGS to open the file that BUTTON names."
  ;; Find the directory now, not when the message is inserted, because the
  ;; worktree of a subagent can be removed in between.
  ;; `claude-reader--agent-directory' then finds another directory.
  (let* ((id (or (get-char-property (button-start button) 'claude-reader-agent)
                 claude-reader--agent-id))
         (default-directory (if id
                                (claude-reader--agent-directory id)
                              default-directory)))
    (apply function args)))

(defun claude-reader--open-file (name line col heading)
  "Open the file NAME in another window, at LINE and COL or at HEADING.
LINE and COL are 1-based numbers as strings.  HEADING is a Markdown
heading's fragment.  A relative NAME is relative to `default-directory'."
  (find-file-other-window (expand-file-name name))
  (cond
   (line (ghostel--goto-file-location line col))
   ((not heading))
   ((derived-mode-p 'markdown-ts-mode)
    (markdown-ts--follow-fragment heading))
   (t (goto-char (point-min))
      (when (re-search-forward
             (concat "^#+[ \t]+" (regexp-quote heading) "[ \t#]*$") nil t)
        (beginning-of-line)))))

(defun claude-reader--file-destination-p (url)
  "Return non-nil if the Markdown link destination URL names a file."
  (not (or (string-prefix-p "#" url)
           (and (string-match-p "\\`[a-z][a-z0-9+.-]*:" url)
                (not (string-match-p "\\`file:" url))
                ;; In NAME:LINE, NAME is not the scheme of a URL.
                (not (string-match-p "\\`[^:/]+:[0-9]+\\(?::[0-9]+\\)?\\'"
                                     url))))))

(defun claude-reader--open-link (url)
  "Open the file that URL, the destination of a Markdown link, names.
URL may be a file: URL, and may end in :LINE[:COL] or in #HEADING."
  (let ((name (or (ghostel--file-uri-decode
                   (replace-regexp-in-string "\\`file://\\(localhost\\)?" "" url))
                  (user-error "Not a file name: %s" url)))
        (line nil)
        (col nil)
        (heading nil))
    (cond
     ((string-match "#\\(.*\\)\\'" name)
      (setq heading (match-string 1 name)
            name (substring name 0 (match-beginning 0))))
     ((string-match ":\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'" name)
      (setq line (match-string 1 name)
            col (match-string 2 name)
            name (substring name 0 (match-beginning 0)))))
    (claude-reader--open-file name line col heading)))

(defun claude-reader--mark-links (text)
  "Return TEXT with `claude-reader-link' on the names of existing files."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward claude-reader--file-regexp nil t)
      (let ((start (match-beginning 1))
            (stop (match-end 0))
            (link (mapcar #'match-string-no-properties '(1 2 3))))
        (unless (or (equal (buffer-substring (max (point-min) (- start 2)) start)
                           "](")
                    ;; Skip the rest of a URL, such as //host/path.
                    (eq (char-before start) ?:)
                    (not (string-match-p "[[:alnum:]]" (car link)))
                    (not (file-exists-p (expand-file-name (car link)))))
          (put-text-property start stop 'claude-reader-link link))
        ;; Go back to the end of the name.  The character after the name can be
        ;; the one that must come before the next name.
        (goto-char stop)))
    (buffer-string)))

(defun claude-reader--make-links (beg end)
  "Make the text marked with `claude-reader-link' from BEG to END into buttons.
The value of `claude-reader-link' is (NAME LINE COL) for a file name in the
text, or the destination of a Markdown link."
  ;; Use overlays, because font-lock would remove the `button' text property.
  (let ((pos beg))
    (while (setq pos (text-property-not-all pos end 'claude-reader-link nil))
      (let ((next (next-single-property-change pos 'claude-reader-link nil end))
            (link (get-text-property pos 'claude-reader-link)))
        (make-button pos next
                     'action (lambda (button)
                               (pcase link
                                 (`(,name ,line ,col)
                                  (claude-reader--open-from
                                   button #'claude-reader--open-file
                                   name line col nil))
                                 ((pred (string-prefix-p "#"))
                                  (claude-reader--select-clicked-window)
                                  (markdown-ts--follow-fragment
                                   (substring link 1)))
                                 ((pred claude-reader--file-destination-p)
                                  (claude-reader--open-from
                                   button #'claude-reader--open-link link))
                                 (_ (browse-url link))))
                     'face 'link
                     'evaporate t
                     'follow-link t
                     'help-echo (if (consp link) (car link) link))
        (setq pos next)))))

;; `markdown-ts--fontify-bare-uri' calls `markdown-ts--make-link-button' with
;; mailto: before every bare URL, so remove mailto: before a scheme.
(define-advice markdown-ts--make-link-button
    (:around (make beg end url) claude-reader)
  "Open files with `claude-reader--open-link', and ignore links in tables.
`claude-reader--make-links' already makes the buttons in tables."
  (let ((dest (replace-regexp-in-string
               "\\`mailto:\\([a-z]+:\\)" "\\1"
               (markdown-ts--unbracket-destination url))))
    (cond
     ((and (get-text-property beg 'claude-reader-table)
           (get-text-property beg 'claude-reader-link)))
     ((and (derived-mode-p 'claude-reader-mode)
           (claude-reader--file-destination-p dest))
      (make-text-button beg end
                        'action (lambda (button)
                                  (claude-reader--open-from
                                   button #'claude-reader--open-link dest))
                        'help-echo dest))
     (t (funcall make beg end dest)))))

;;; Markdown

(defun claude-reader--block-end (block)
  "Return the text that closes the Markdown node BLOCK, or nil if it needs none."
  (let ((text (downcase (string-trim (treesit-node-text block t)))))
    (pcase (treesit-node-type block)
      ("fenced_code_block"
       (let ((fences (treesit-filter-child
                      block (lambda (node)
                              (equal (treesit-node-type node)
                                     "fenced_code_block_delimiter")))))
         (unless (cdr fences)
           (string-trim (treesit-node-text (car fences) t)))))
      ;; Only these HTML blocks need a closing text.  A blank line ends the
      ;; others.
      ("html_block"
       (let ((end (cond ((string-match "\\`<\\(pre\\|script\\|style\\|textarea\\)\\(?:[ \t\n>]\\|\\'\\)"
                                       text)
                         (concat "</" (match-string 1 text) ">"))
                        ((string-prefix-p "<!--" text) "-->")
                        ((string-prefix-p "<?" text) "?>")
                        ((string-prefix-p "<![cdata[" text) "]]>")
                        ((string-match-p "\\`<![a-z]" text) ">"))))
         (unless (and end (string-search end text))
           end))))))

(defconst claude-reader--table-query
  (treesit-query-compile 'markdown '((pipe_table) @table))
  "Query for the tables of a message, compiled once because compiling is slow.")

(defun claude-reader--markdown-block (text &optional width)
  "Return TEXT, the Markdown of a whole part, ready to insert.
Align the columns of its tables, and fit the tables in WIDTH if non-nil.
Also close a code or HTML block that TEXT leaves open, as a pasted output
or a reply cut short can.  All parts are in one document, so an open block
would include every later part."
  ;; Return TEXT at once if it has no table and no such block.  Creating a
  ;; parser is slow, and few messages need one.
  (if (not (string-match-p "^[ \t]*[|<]\\|```\\|~~~" text))
      text
    (let ((reader (current-buffer)))
      ;; Keep this buffer and its parser for the next call.  To create
      ;; a parser, Emacs looks for the grammar on the disk.
      (with-current-buffer (get-buffer-create " *claude-reader-markdown*" t)
        (erase-buffer)
        (insert text "\n")
        ;; Read the nodes before editing the buffer, which makes them outdated.
        (let* ((last (treesit-parser-root-node (treesit-parser-create 'markdown)))
               (tables (mapcar #'treesit-node-start
                               (treesit-query-capture last claude-reader--table-query
                                                      nil nil t))))
          ;; Look only at the last block, because an open block continues to the
          ;; end of the text.  In a list or a quote, an open block ends with the
          ;; list or quote, and needs no closing.
          (while (member (treesit-node-type last) '("document" "section"))
            (setq last (treesit-node-child last -1 t)))
          (when-let* ((end (and last (claude-reader--block-end last))))
            (goto-char (point-max))
            (insert end "\n"))
          ;; Start from the last table, so that the positions of the other
          ;; tables stay valid.
          (dolist (start (nreverse tables))
            (goto-char start)
            (beginning-of-line)
            (let ((beg (point)))
              (while (looking-at-p "[ \t]*|")
                (forward-line 1))
              (let ((lines (split-string (buffer-substring beg (point)) "\n" t)))
                (when (cdr lines)
                  (delete-region beg (point))
                  (insert (with-current-buffer reader
                            ;; Measure the text with the fonts of the reader.
                            (claude-reader--format-table lines width))
                          "\n"))))))
        (buffer-substring (point-min) (1- (point-max)))))))

(defun claude-reader--insert-markdown (text)
  "Insert TEXT, the Markdown of a whole part, and a newline.
Align the tables.  Make buttons from links in tables and from names of existing files."
  (let ((beg (point)))
    ;; Mark the file names before the tables are wrapped, because wrapping can
    ;; break a file name into two lines.
    (insert (claude-reader--markdown-block (claude-reader--mark-links text)
                                           claude-reader--width)
            "\n")
    (claude-reader--make-links beg (point))))

(defun claude-reader--wrap-tables (window)
  "Fit the tables of the reader in WINDOW to the width of the window's text.
If several windows show the reader, use the width of the narrowest.  Do
nothing if the width has not changed."
  (with-current-buffer (window-buffer window)
    ;; Leave one column free, because a line as wide as the window wraps on a
    ;; text terminal.
    (let* ((windows (get-buffer-window-list nil nil t))
           (width (1- (apply #'min (mapcar #'window-body-width windows))))
           (folds nil)
           (inhibit-read-only t))
      (unless (eql width claude-reader--width)
        (setq claude-reader--width width)
        (let* ((origin (point-marker))
               (starts (mapcar (lambda (w) (copy-marker (window-start w))) windows))
               (points (mapcar (lambda (w) (copy-marker (window-point w))) windows))
               (marks (cons origin (append starts points))))
          (goto-char (point-min))
          (while-let ((match (text-property-search-forward 'claude-reader-table)))
            (let* ((beg (prop-match-beginning match))
                   (end (prop-match-end match))
                   (inside (seq-filter (lambda (mark) (< beg mark end)) marks))
                   (rows (mapcar (lambda (mark)
                                   (get-text-property mark 'claude-reader-table-row))
                                 inside))
                   (table (claude-reader--format-table (prop-match-value match) width)))
              ;; Read the layout at the second character.  The first character
              ;; is not replaced below, so its layout can be an old one.
              (unless (equal (get-text-property 1 'claude-reader-layout table)
                             (get-text-property (1+ beg) 'claude-reader-layout))
                (when-let* ((fold (get-char-property beg 'claude-reader-fold))
                            ((<= beg (overlay-start fold))))
                  (push fold folds))
                ;; Keep the first character, a pipe, which has the uuid of the
                ;; part.  Insert the new table before deleting the old one, so
                ;; that markers at END stay after the table.
                (goto-char (1+ beg))
                (insert (substring table 1))
                (put-text-property beg (point) 'claude-reader-uuid
                                   (get-text-property beg 'claude-reader-uuid))
                (delete-char (- end beg 1))
                ;; The marks inside the old table are now at the end of the new
                ;; table.  Move each mark to the start of the same row.
                (seq-mapn (lambda (mark row)
                            (set-marker mark (text-property-any
                                              beg (point) 'claude-reader-table-row row)))
                          inside rows)
                (claude-reader--make-links beg (point)))))
          (goto-char origin)
          (seq-mapn (lambda (w start point)
                      (unless (= start (window-start w))
                        (set-window-start w start t))
                      (set-window-point w point))
                    windows starts points))
        ;; Set the start of each fold that started in a replaced table.
        (mapc #'claude-reader--fit-fold (delete-dups folds))))))

(defun claude-reader--rewrap-tables ()
  "Fit the reader's tables again, after the size of its text changed."
  (setq claude-reader--width nil)
  (when-let* ((window (get-buffer-window nil t)))
    (claude-reader--wrap-tables window)))

;;; Selecting and quoting

;; A selection inside one cell of a table takes only the selected text.  Any
;; other selection takes whole rows of the tables that it touches.  The region
;; is highlighted accordingly, and the same text is copied and quoted.

(defun claude-reader--selected-cell (beg end)
  "Return the column of the table cell that BEG to END starts and ends in.
Return nil if they are not in one cell."
  (let ((cell (get-text-property beg 'claude-reader-cell)))
    (and cell
         (eql cell (get-text-property (1- end) 'claude-reader-cell))
         (= end (next-single-property-change beg 'claude-reader-table-row nil end))
         cell)))

(defun claude-reader--cell-parts (beg end cell)
  "Return a (START . END) for each line of the column CELL from BEG to END.
Spaces at both ends of a line are left out."
  (let ((parts nil))
    (save-excursion
      (while (< beg end)
        (let ((next (next-single-property-change beg 'claude-reader-cell nil end)))
          (when (eql cell (get-text-property beg 'claude-reader-cell))
            (goto-char next)
            (skip-chars-backward " " beg)
            (let ((stop (point)))
              (goto-char beg)
              (skip-chars-forward " " stop)
              (when (< (point) stop)
                (push (cons (point) stop) parts))))
          (setq beg next))))
    (nreverse parts)))

(defun claude-reader--whole-rows (beg end)
  "Return (BEG . END), each extended to a whole row if it is in a table."
  ;; A row's text property also covers the newline after it.  If the selection
  ;; starts at that newline, leave that row out.
  (when (get-text-property beg 'claude-reader-table-row)
    (save-excursion
      (goto-char beg)
      (skip-chars-forward "\n" (1- end))
      (setq beg (point))))
  (cons (if (get-text-property beg 'claude-reader-table-row)
            (previous-single-property-change
             (1+ beg) 'claude-reader-table-row nil (point-min))
          beg)
        (if (get-text-property (1- end) 'claude-reader-table-row)
            (save-excursion
              (goto-char (next-single-property-change
                          (1- end) 'claude-reader-table-row nil (point-max)))
              ;; Leave out the newline, where a closed fold can start.
              (skip-chars-backward "\n")
              (point))
          end)))

(defun claude-reader--cell-text (beg end cell)
  "Return the text from BEG to END in the column CELL of a table row, unwrapped."
  (let* ((letters (lambda (beg end)
                    (apply #'+ (mapcar (lambda (part)
                                         (- (cdr part) (car part)
                                            (how-many "[ \t]" (car part) (cdr part))))
                                       (claude-reader--cell-parts beg end cell)))))
         (before (funcall letters (car (claude-reader--whole-rows beg end)) beg))
         (count (funcall letters beg end))
         (row (get-text-property beg 'claude-reader-table-row))
         (line (nth (if (= row 0) 0 (1+ row))
                    (get-text-property beg 'claude-reader-table))))
    ;; Wrapping drops the spaces at the ends of lines.  To get these spaces back,
    ;; count the other characters and find them in the original cell.
    (with-temp-buffer
      (insert (substring-no-properties
               (or (nth cell (claude-reader--split-row line)) "")))
      (goto-char (point-min))
      (if (not (re-search-forward "[^ \t]" nil t (1+ before)))
          ""
        (let ((start (1- (point))))
          (goto-char start)
          (re-search-forward "[^ \t]" nil t count)
          (buffer-substring start (point)))))))

(defun claude-reader--table-markdown (beg end)
  "Return the Markdown of the table rows from BEG to END, all in one table."
  (let ((lines (get-text-property beg 'claude-reader-table))
        (first (get-text-property beg 'claude-reader-table-row))
        (last (get-text-property (1- end) 'claude-reader-table-row)))
    ;; The header, row 0, has two lines: its cells and the dashes below them.
    (substring-no-properties
     (string-join (seq-subseq lines (if (= first 0) 0 (1+ first)) (+ last 2))
                  "\n"))))

(defun claude-reader--hidden-part (pos)
  "Return the overlay that keeps the text at POS out of a selection, or nil.
The overlay is a closed fold, or a button of the reader such as \"Show less\"."
  (or (claude-reader--closed-fold pos)
      (seq-find (lambda (ov) (eq (overlay-get ov 'face) 'claude-reader-fold))
                (overlays-at pos))))

(defun claude-reader--rows-text (beg end)
  "Return the Markdown from BEG to END, with whole rows of tables.
An ellipsis stands for the text of a closed fold, and the reader's buttons
are left out."
  (pcase-let ((`(,beg . ,end) (claude-reader--whole-rows beg end))
              (parts nil))
    (while (< beg end)
      (let ((hidden (claude-reader--hidden-part beg))
            (next beg)
            (limit (next-single-property-change beg 'claude-reader-table nil end)))
        (if hidden
            (progn
              (setq next (min end (overlay-end hidden)))
              ;; Add one ellipsis, not two, for nested folds.
              (when (and (claude-reader--closed-fold beg)
                         (not (equal (car parts) "…")))
                (push "…" parts)))
          (while (and (< (setq next (next-overlay-change next)) limit)
                      (not (claude-reader--hidden-part next))))
          (setq next (min next limit))
          (push (if (get-text-property beg 'claude-reader-table)
                    (claude-reader--table-markdown beg next)
                  (buffer-substring-no-properties beg next))
                parts))
        (setq beg next)))
    (string-join (nreverse parts))))

(defun claude-reader--selected-text (beg end)
  "Return the Markdown that a selection from BEG to END takes."
  (if-let* (((< beg end))
            (cell (claude-reader--selected-cell beg end)))
      (claude-reader--cell-text beg end cell)
    (if (< beg end) (claude-reader--rows-text beg end) "")))

(defun claude-reader--extract-region (extract method)
  "Return the Markdown that the region takes, for `region-extract-function'.
Call EXTRACT, the original function, if METHOD is non-nil or the region is a
rectangle."
  (if (or method (bound-and-true-p rectangle-mark-mode))
      (funcall extract method)
    (claude-reader--selected-text (region-beginning) (region-end))))

(defun claude-reader--highlight-region (highlight beg end window old)
  "Highlight what the region from BEG to END takes, and return the highlight.
HIGHLIGHT is the original `redisplay-highlight-region-function', and OLD is
the highlight that WINDOW has now."
  (if (or (= beg end) (bound-and-true-p rectangle-mark-mode))
      (funcall highlight beg end window old)
    (if-let* ((cell (claude-reader--selected-cell beg end)))
        (let ((parts (mapcar (lambda (part) (cons (current-buffer) part))
                             (claude-reader--cell-parts beg end cell))))
          ;; A new highlight at every redisplay would cause another redisplay.
          (if (and (eq (car-safe old) 'claude-reader)
                   (equal parts (mapcar (lambda (ov)
                                          `(,(overlay-buffer ov) ,(overlay-start ov)
                                            . ,(overlay-end ov)))
                                        (cdr old))))
              old
            (funcall redisplay-unhighlight-region-function old)
            (cons 'claude-reader
                  (mapcar (pcase-lambda (`(,_ ,start . ,stop))
                            (let ((ov (make-overlay start stop)))
                              (overlay-put ov 'window window)
                              (overlay-put ov 'face 'region)
                              ;; The priority that Emacs gives to the region.
                              (overlay-put ov 'priority '(nil . 100))
                              ov))
                          parts))))
      (pcase-let ((`(,beg . ,end) (claude-reader--whole-rows beg end)))
        (funcall highlight beg end window old)))))

(defun claude-reader--unhighlight-region (highlight)
  "Delete HIGHLIGHT if `claude-reader--highlight-region' made it for a cell."
  (when (eq (car-safe highlight) 'claude-reader)
    (mapc #'delete-overlay (cdr highlight))))

;; Add this globally, not only in readers: the window may show another buffer
;; when Emacs removes the highlight.
(add-function :before redisplay-unhighlight-region-function
              #'claude-reader--unhighlight-region)

(defun claude-reader-quote (beg end)
  "Return the selection from BEG to END as a Markdown quote.
Blank lines around it are left out."
  (let ((text (string-trim (claude-reader--selected-text beg end)
                           "\\(?:[ \t]*\n\\)+")))
    (when (string-blank-p text)
      (user-error "Nothing to quote"))
    (mapconcat (lambda (line) (if (string-empty-p line) ">" (concat "> " line)))
               (split-string text "\n") "\n")))

;;; Folding

;; Folding only sets the `invisible' property of an overlay.  The text does not
;; change, so all positions stay valid.  Tool calls are not folded.  The input
;; and output of a tool call, which are often long and seldom read, are
;; inserted when the user opens the call, and deleted when the user closes it.

(defvar-keymap claude-reader-fold-button-map
  :parent button-map
  "TAB" #'claude-reader-toggle-fold
  "<backtab>" #'claude-reader-toggle-turns)

(defun claude-reader--fold-start (beg end)
  "Return (START . HIDDEN) to fold the text from BEG to END.
START is where the hidden text starts, and HIDDEN is its number of lines.
A long line counts as one line for every `claude-reader--prompt-columns'.
A table row counts as one line even if the row is wrapped, because the
width of the window is not known when the first prompts are inserted."
  (save-excursion
    (goto-char beg)
    (let ((max (max 1 (or claude-reader-prompt-max-lines most-positive-fixnum)))
          (lines 0)
          (start nil))
      (while (< (point) end)
        (let* ((table (get-text-property (point) 'claude-reader-table))
               (line (buffer-substring-no-properties (point) (pos-eol)))
               (count (if table
                          (length table)
                        (max 1 (ceiling (string-width line)
                                        claude-reader--prompt-columns)))))
          (when (and (not start) (> (+ lines count) max))
            (save-excursion
              (if table
                  (forward-line (- max lines))
                ;; Do not use `move-to-column', which does not count hidden
                ;; text.
                (forward-char (length (truncate-string-to-width
                                       line (* (- max lines)
                                               claude-reader--prompt-columns)))))
              (skip-chars-backward " \t\n" beg)
              (setq start (point))))
          (setq lines (+ lines count))
          (when table
            (goto-char (next-single-property-change
                        (point) 'claude-reader-table nil end))))
        (forward-line 1))
      (cons (or start end) (max 0 (- lines max))))))

(defun claude-reader--fit-fold (fold)
  (let ((end (overlay-end fold)))
    (move-overlay fold
                  (car (claude-reader--fold-start
                        (overlay-get fold 'claude-reader-text) end))
                  end)))

(defun claude-reader--set-fold (fold folded)
  (let ((id (overlay-get fold 'claude-reader-fold-id)))
    (overlay-put fold 'invisible folded)
    (overlay-put (overlay-get fold 'claude-reader-button) 'display
                 (and folded (overlay-get fold 'claude-reader-label)))
    (setq claude-reader--toggled (delete id claude-reader--toggled))
    ;; Record only what differs from the fold's initial state.
    (when (eq folded (overlay-get fold 'claude-reader-open))
      (push id claude-reader--toggled))
    (unless folded
      ;; Fontify the text again, now that the text is visible.  In hidden text,
      ;; `visual-wrap-prefix-mode' cannot find the indent of a list.
      (jit-lock-refontify (overlay-start fold) (overlay-end fold)))))

(defun claude-reader--make-fold (start end button label id &optional open)
  "Return a new fold from START to END, folded at first unless OPEN.
If LABEL is non-nil, BUTTON shows LABEL while the text is folded.  ID, such
as the uuid of the transcript entry, identifies the fold.  If ID is in
`claude-reader--toggled', the fold starts in the opposite state.  Text
inserted at the end of an OPEN fold becomes part of the fold."
  (let ((fold (make-overlay start end nil nil open)))
    (overlay-put fold 'claude-reader-button button)
    (overlay-put fold 'claude-reader-label label)
    (overlay-put fold 'claude-reader-fold-id id)
    (overlay-put fold 'claude-reader-open open)
    (overlay-put fold 'isearch-open-invisible
                 (lambda (fold) (claude-reader--set-fold fold nil)))
    (claude-reader--set-fold fold (if (member id claude-reader--toggled)
                                       open
                                     (not open)))
    fold))

(defun claude-reader--set-fold-part (fold beg &optional end)
  "Make TAB between BEG and END toggle the overlay FOLD.
If END is nil, use point.
When FOLD is closed, windows that started in its text start at BEG."
  (let ((part (make-overlay beg (or end (point)))))
    (overlay-put part 'claude-reader-fold fold)
    (overlay-put fold 'claude-reader-part part)))

(defun claude-reader--prompt-turn (prompt)
  "Return the fold of the turn of PROMPT, an element of `claude-reader--prompts'."
  (nth 3 prompt))

(defun claude-reader--insert-fold-button (&optional text)
  "Insert a button that opens or closes the message or tool call around it.
The button shows TEXT in the face of the surrounding text, or \"Show less\"
if TEXT is nil."
  (claude-reader--insert-button
   (or text "↑ Show less")
   (lambda (button)
     (claude-reader--toggle-at (overlay-start button)))
   "Open or close this"
   ;; Skip this button when TAB moves from a link to the next.  On this button,
   ;; TAB opens or closes the fold, so the next TAB would not move on.
   'skip t
   'keymap claude-reader-fold-button-map
   'face (unless text 'claude-reader-fold)))

(defun claude-reader--insert-fold-button-below ()
  ;; Hide the empty line before the button.  The empty line is needed to keep
  ;; the button out of the last Markdown block.
  (put-text-property (1- (point)) (point) 'claude-reader-invisible t)
  (insert "\n")
  (claude-reader--insert-fold-button))

(defun claude-reader--insert-fold (text uuid)
  "Fold the prompt UUID, whose text is from TEXT to point, and return the fold.
Return nil if the prompt is too short to fold."
  (pcase-let ((`(,start . ,hidden) (claude-reader--fold-start text (point))))
    ;; Do not hide a single line, because the button also takes a line.
    (when (> hidden 1)
      (let ((end (point))
            (button (claude-reader--insert-fold-button-below)))
        (insert "\n")
        (let ((fold (claude-reader--make-fold
                     start end button (format "↓ %d more lines" hidden) uuid)))
          (overlay-put fold 'claude-reader-text (copy-marker text))
          fold)))))

(defun claude-reader--closed-fold (pos)
  "Return the fold that hides POS, or nil."
  ;; Do not use `invisible-p', which is also non-nil at the hidden markup that
  ;; many links start with.
  (seq-find (lambda (ov)
              (and (overlay-get ov 'claude-reader-button)
                   (overlay-get ov 'invisible)))
            (overlays-at pos)))

(defun claude-reader--start-windows-at (pos start end)
  "Show POS at the top of the windows that start between START and END.
The text between START and END is being closed.  If the window's point is at the end
of the buffer, show the end at the bottom instead."
  (dolist (win (get-buffer-window-list nil nil t))
    (when (<= start (window-start win) end)
      (if (/= (window-point win) (point-max))
          (set-window-start win pos)
        ;; A window with point at the end follows new messages, so show the
        ;; end.
        (with-selected-window win
          (recenter -1))))))

(defun claude-reader--close-folds (folds)
  "Close FOLDS, and move point and the windows out of their text."
  (dolist (fold folds)
    (claude-reader--set-fold fold t))
  ;; Move the windows after all folds are closed, so that none moves to text
  ;; that the next fold hides.
  (dolist (fold folds)
    (let ((start (overlay-start fold))
          (end (overlay-end fold)))
      ;; Do not move point from the end of the buffer, where the reader follows
      ;; new messages.
      (when (and (<= start (point) end) (not (eobp)))
        (goto-char (overlay-start (overlay-get fold 'claude-reader-button))))
      (claude-reader--start-windows-at
       (overlay-start (overlay-get fold 'claude-reader-part)) start end))))

(defun claude-reader--toggle-fold (fold)
  (if (not (overlay-get fold 'invisible))
      (claude-reader--close-folds (list fold))
    (claude-reader--set-fold fold nil)
    ;; Move point to the start of the opened text.  If point stayed below the
    ;; text, redisplay would scroll down to point.
    (when (<= (overlay-start fold) (point))
      (goto-char (overlay-start fold)))))

(defun claude-reader--toggle-at (pos)
  "Open or close the innermost fold or tool call at POS, if there is one."
  (if-let* ((call (cdr (get-char-property-and-overlay pos 'claude-reader-call))))
      (claude-reader--toggle-call call)
    (when-let* ((fold (or (get-char-property pos 'claude-reader-fold)
                          (claude-reader--prompt-turn
                           (seq-find (lambda (prompt) (<= (car prompt) pos))
                                     claude-reader--prompts)))))
      (claude-reader--toggle-fold fold))))

(defun claude-reader-toggle-fold ()
  "Open or close the innermost thing that point is in.
It can be a tool call, a subagent's report or the text of a long prompt.
Everywhere else, and on the line with the time of a prompt, open or close
the turn."
  (interactive)
  (let ((at-end (eobp)))
    (claude-reader--toggle-at (point))
    ;; Keep point at the end, to follow new messages.
    (when at-end
      (goto-char (point-max))
      (recenter -1))))

(defun claude-reader-toggle-turns ()
  "Close all turns, to show only the prompts, or open all if none is open."
  (interactive)
  (let* ((turns (mapcar #'claude-reader--prompt-turn claude-reader--prompts))
         (open (seq-remove (lambda (turn) (overlay-get turn 'invisible)) turns)))
    (if open
        (claude-reader--close-folds open)
      (dolist (turn turns)
        (claude-reader--set-fold turn nil))
      ;; Show the prompt at point at the top, to read the turn from there.
      (recenter (if (eobp) -1 0)))))

;;; Images

(defun claude-reader--insert-images (images labels)
  "Insert IMAGES, a list of base64 data, each on its own line.
The text of each image is its label in LABELS, or \"Image\"."
  (seq-do-indexed
   (lambda (data i)
     (let ((label (or (nth i labels) "Image"))
           (image (ignore-errors
                    (create-image (base64-decode-string data) nil t
                                  :max-width claude-reader-image-max-width
                                  :max-height claude-reader-image-max-height))))
       (if image
           (claude-reader--insert-button
            label #'claude-reader--toggle-image
            "Fit this image to the window, or restore its size"
            ;; Skip this button, as in `claude-reader--insert-fold-button'.
            'skip t
            'display image
            'face 'claude-reader-image
            'keymap (make-composed-keymap claude-reader-fold-button-map
                                          image-map))
         (insert label))
       (insert "\n")))
   images))

(defun claude-reader--toggle-image (button)
  "Fit BUTTON's image to the window, or restore its size.
If the top edge of the image is in the window, keep the edge in place.
Otherwise, show the edge at the top of the window."
  (let* ((start (overlay-start button))
         (at-top (eql (cdr (posn-x-y (posn-at-point start))) 0))
         (image (overlay-get button 'display))
         (fitted (image-property image :width)))
    ;; Set :width, not :max-width, so that a small image also grows.  Emacs
    ;; ignores :max-width if :width is set.  Subtract 2 pixels for the box.
    (setf (image-property image :width)
          (unless fitted (- (window-body-width nil t) 2))
          (image-property image :max-height)
          (if fitted
              claude-reader-image-max-height
            (- (window-body-height nil t) 2)))
    ;; Move point to the image.  The resized image can push point out of the
    ;; window, and redisplay would then scroll to point.
    (goto-char start)
    (if at-top
        (progn (set-window-start nil start)
               (set-window-vscroll nil 0 t))
      ;; Scroll the window by at least a pixel.  Otherwise, redisplay would
      ;; scroll to show the bottom of an image that does not fit.
      (set-window-vscroll nil (max 1 (window-vscroll nil t)) t))))

;;; Inserting parts

(defun claude-reader--delete-text (start end)
  "Delete the text from START to END, and the overlays that start in the text."
  ;; Do not use `remove-overlays', which would split the fold of a turn.
  (dolist (ov (overlays-in start end))
    (when (<= start (overlay-start ov))
      (delete-overlay ov)))
  (delete-region start end))

(defun claude-reader--truncate (start)
  "Delete the text from START to the end of the buffer, and the overlays there."
  (claude-reader--delete-text start (point-max)))

(defun claude-reader--insert-prompt (text images time uuid)
  "Insert the user's prompt TEXT, and IMAGES below it.
The [Image #N] labels are left out of TEXT.
TIME is when the prompt was sent, in ISO 8601, and is shown dimmed above
the prompt.  UUID is that of the transcript entry.  Record the prompt in
`claude-reader--prompts'."
  (let* ((labels nil)
         (beg (point))
         (time (and time (date-to-time time)))
         ;; Claude Code's TUI also puts this mark before the user's messages.
         (heading (concat "❯" (and time (format-time-string " %F %H:%M" time))))
         (button (claude-reader--insert-fold-button heading)))
    ;; Put an empty line after the time.  Otherwise, a prompt that starts with
    ;; `---' would make the time a heading.  Hide the first newline, not the
    ;; second.  In Emacs 31, C-p and scrolling up stop at a Markdown rule that
    ;; follows a hidden newline.
    (insert (propertize "\n" 'claude-reader-invisible t) "\n")
    (overlay-put (make-overlay beg (point)) 'face 'claude-reader-done)
    ;; Remove the labels from the text, where they would be Markdown links
    ;; without a target.
    (setq text (string-trim
                (replace-regexp-in-string
                 "\\[\\(Image #[0-9]+\\)\\]"
                 (lambda (label)
                   (push (substring label 1 -1) labels)
                   "")
                 text t t)))
    (setq labels (nreverse labels))
    (let ((text-start (point))
          (fold nil))
      (unless (string-empty-p text)
        (claude-reader--insert-markdown text)
        (setq fold (claude-reader--insert-fold text-start uuid))
        (when images (insert "\n")))
      (claude-reader--insert-images images labels)
      (overlay-put (make-overlay text-start (point)) 'face 'claude-reader-prompt)
      (put-text-property text-start (point) 'claude-reader-uuid uuid)
      ;; Make TAB on the images toggle the fold of a long prompt too.
      (when fold
        (claude-reader--set-fold-part fold beg))
      ;; Start the fold of the turn at the last newline of the prompt, so that
      ;; the fold is never empty.  `claude-reader--truncate' would delete an
      ;; empty fold together with the text after the prompt.
      (let ((turn (claude-reader--make-fold (1- (point)) (point) button
                                            (concat heading " …")
                                            (cons 'turn uuid) t)))
        ;; Make TAB on the line with the time toggle the turn, not the long
        ;; prompt.  The overlay for the turn is inside the one for the long
        ;; prompt, and the inner overlay has precedence.
        (claude-reader--set-fold-part turn beg text-start)
        (push (list (copy-marker beg)
                    (truncate-string-to-width
                     (if (string-empty-p text)
                         (string-join labels " ")
                       (string-clean-whitespace text))
                     claude-reader-toc-width nil nil "…")
                    time
                    turn)
              claude-reader--prompts)))))

(defun claude-reader--end-plain-line (beg)
  (put-text-property beg (point) 'claude-reader-plain t)
  (insert "\n")
  ;; With front-advance, the overlay does not cover text inserted at BEG.  A
  ;; tool call on the line above inserts its input and output there.
  (overlay-put (make-overlay beg (point) nil t) 'face 'claude-reader-tool))

(defun claude-reader--mark-opened (beg end)
  "Set the opened text from BEG to END apart from Claude's own text."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'claude-reader-opened t)
    (overlay-put ov 'face 'claude-reader-opened)
    ;; Show the background above that of code blocks, and below the region.
    (overlay-put ov 'priority -1)))

(defun claude-reader--tool-summary (block)
  "Return a one-line summary of the tool_use BLOCK."
  (let* ((input (alist-get 'input block))
         (detail (seq-some (lambda (key)
                             (let ((value (alist-get key input)))
                               (and (stringp value) value)))
                           '(description file_path command pattern query url
                                         prompt skill))))
    (concat (alist-get 'name block)
            (when detail
              (concat ": " (truncate-string-to-width
                            (string-clean-whitespace detail) 100 nil nil "…"))))))

(defun claude-reader--insert-tool (block)
  "Insert the line of the tool_use BLOCK, a button that opens the call."
  (let* ((beg (point))
         (summary (claude-reader--tool-summary block))
         ;; End the button before a URL, which becomes a link.
         (url (string-match-p "https?://" summary)))
    (insert "- ")
    (claude-reader--insert-fold-button (substring summary 0 url))
    (when url
      (insert (substring summary url)))
    (claude-reader--end-plain-line beg)
    (let ((call (make-overlay beg (point) nil t)))
      (overlay-put call 'claude-reader-call block)
      (when (member (alist-get 'id block) claude-reader--toggled)
        (claude-reader--toggle-call call)))))

(defun claude-reader--insert-verbatim (label text)
  "Insert the line LABEL, and TEXT below it as a code block."
  (let ((beg (point))
        (fence "```"))
    (insert label)
    (claude-reader--end-plain-line beg)
    (while (string-search fence text)
      (setq fence (concat fence "`")))
    (claude-reader--insert-markdown (concat fence "\n" text "\n" fence))))

(defun claude-reader--tool-result (id)
  "Return the tool_result block for the tool call ID, or nil if there is none yet."
  (seq-some (lambda (entry)
              (let ((content (alist-get 'content (alist-get 'message entry))))
                (and (listp content)
                     (seq-find (lambda (block)
                                 (equal (alist-get 'tool_use_id block) id))
                               content))))
            (car (claude-reader--read-entries claude-reader--transcript 0 nil))))

(defun claude-reader--insert-call (block)
  "Insert the input of the tool_use BLOCK, and the output if it exists already."
  ;; Read the result before inserting the input.  If reading signals an error,
  ;; nothing is then inserted.
  (let* ((result (claude-reader--tool-result (alist-get 'id block)))
         (content (alist-get 'content result))
         ;; Leave out false, null and empty values, which are all parsed as nil.
         (input (seq-filter #'cdr (alist-get 'input block))))
    (when input
      (claude-reader--insert-verbatim
       "Input"
       (mapconcat (pcase-lambda (`(,key . ,value))
                    (let ((value (if (stringp value) value (json-encode value))))
                      (format (if (string-search "\n" value) "%s:\n%s" "%s: %s")
                              key value)))
                  input "\n")))
    (when content
      (claude-reader--insert-verbatim
       (if (alist-get 'is_error result) "Error" "Output")
       (if (stringp content)
           content
         (mapconcat (lambda (part)
                      (or (alist-get 'text part)
                          (format "[%s]" (alist-get 'type part))))
                    content "\n"))))))

(defun claude-reader--toggle-call (call)
  "Insert the input and output below the line of the overlay CALL, or delete them.
While the input and output are shown, CALL also covers them."
  (let* ((inhibit-read-only t)
         (beg (overlay-start call))
         (end (overlay-end call))
         (start (save-excursion (goto-char beg) (pos-bol 2)))
         (block (overlay-get call 'claude-reader-call))
         (id (alist-get 'id block)))
    (setq claude-reader--toggled (delete id claude-reader--toggled))
    (if (< start end)
        (progn
          (when (and (<= start (point)) (< (point) end))
            (goto-char beg))
          (claude-reader--start-windows-at beg start (1- end))
          (claude-reader--delete-text start end))
      (save-excursion
        (goto-char start)
        (claude-reader--insert-call block)
        (claude-reader--mark-opened start (point))
        (claude-reader--insert-fold-button)
        (insert "\n")
        (move-overlay call beg (point))
        (push id claude-reader--toggled)))))

(defun claude-reader--finished (id type)
  "Return the line that says that the subagent ID, of TYPE, finished."
  (format "Agent \"%s\" finished"
          (or (claude-reader--agent-info id 'description) type)))

(defun claude-reader--insert-report (part line report uuid)
  "Insert the rest of the event line that starts at PART, and REPORT below it.
LINE is the text of the event.  REPORT is (AGENT-ID . REPLY).  If REPLY
is not empty, the text is a button that opens REPLY.  UUID is that of the
transcript entry."
  (pcase-let* ((`(,id . ,reply) report)
               (button (unless (string-empty-p reply)
                         (claude-reader--insert-fold-button line))))
    (unless button (insert line))
    (insert " · ")
    (claude-reader--insert-button "Open conversation"
                                  (lambda (_button)
                                    (claude-reader--show-agent id))
                                  "Show all messages of this subagent")
    (claude-reader--end-plain-line part)
    (when button
      ;; Start the fold at the newline of the event line, to hide the newline
      ;; too.
      (let ((start (1- (point))))
        ;; End the paragraph of the event line with an empty line, and hide
        ;; the empty line.
        (insert (propertize "\n" 'claude-reader-invisible t))
        (let ((text (point))
              (default-directory (claude-reader--agent-directory id)))
          (claude-reader--insert-markdown reply)
          (claude-reader--mark-opened
           text (overlay-start (claude-reader--insert-fold-button-below))))
        (let ((end (point)))
          (insert "\n")
          (claude-reader--set-fold-part
           (claude-reader--make-fold start end button nil uuid)
           part))))
    (overlay-put (make-overlay part (point)) 'claude-reader-agent id)))

(defun claude-reader--format-duration (s)
  "Return the duration S seconds as in \"1h 2m\", \"1m 37s\" or \"45s\"."
  (let ((s (round s)))
    (format-seconds (if (< s 3600) "%mm %z%ss" "%hh %mm") s)))

(defun claude-reader--insert-end (kind time)
  "Insert the line for a turn that ended at TIME.
KIND is `done' or `interrupted'."
  (let* ((beg (point))
         (end (if time (date-to-time time) (current-time)))
         (duration (and claude-reader--working claude-reader--work-start
                        (claude-reader--format-duration
                         (float-time (time-subtract end claude-reader--work-start)))))
         (label (cond ((eq kind 'done) (or duration "done"))
                      (duration (concat "interrupted after " duration))
                      (t "interrupted")))
         (growth (- claude-reader--context claude-reader--work-context)))
    (insert (format "%s %s · %s\n" (if (eq kind 'done) "✓" "✗")
                    (format-time-string "%F %H:%M" end)
                    (string-join
                     (delq nil (list label claude-reader--turn-model
                                     (when (and claude-reader--working (/= growth 0))
                                       (format "%s%s (%s)"
                                               (if (> growth 0) "+" "-")
                                               (file-size-human-readable
                                                (abs growth) 'si)
                                               (file-size-human-readable
                                                claude-reader--context 'si)))))
                     " · ")))
    (overlay-put (make-overlay beg (point)) 'face 'claude-reader-done)
    (put-text-property beg (1+ beg) 'claude-reader-done label)
    (setq claude-reader--working nil)))

(defun claude-reader--start-work (kind role time)
  "If a part of KIND and ROLE starts a turn, start work at TIME.
If the turn continues the last work, remove the line at the end of the last
turn instead."
  (cond
   ((not (memq kind '(prompt event))))
   ((memq role '(command result)))
   ;; An event or a queued prompt that comes while Claude works belongs to the
   ;; same work.
   ((and claude-reader--working (or (eq kind 'event) (eq role 'queued))))
   ;; A turn that starts with an event, such as a subagent's report, continues
   ;; the last work.  Keep the start time of the work, so that the duration is
   ;; counted from the prompt.
   ((and (eq kind 'event) (eq claude-reader--last-kind 'done))
    (goto-char (point-max))
    (claude-reader--truncate
     (max (point-min)
          (1- (prop-match-beginning
               (text-property-search-backward 'claude-reader-done)))))
    (setq claude-reader--working t))
   (t
    (setq claude-reader--work-start (and time (date-to-time time))
          claude-reader--turn-model nil
          claude-reader--work-context claude-reader--context
          claude-reader--working t))))

(cl-defun claude-reader--insert-part (uuid kind &key text images time role report
                                         block name)
  "Insert a part of KIND, of the transcript entry UUID, at the end of the buffer.
The other arguments are described in `claude-reader--entry-parts'."
  (claude-reader--start-work kind role time)
  (goto-char (point-max))
  ;; Insert an empty line before the part, to end any Markdown block of the last
  ;; part, even an HTML block such as <div>.  Consecutive tool calls have no
  ;; empty line between them, to form one list.
  (cond ((bobp))
        ((eq kind 'prompt)
         ;; Insert two empty lines.  The top edge of the second one is displayed
         ;; as the rule above the prompt.
         (let ((end (point)))
           (insert "\n\n")
           (when-let* ((turn (claude-reader--prompt-turn (car claude-reader--prompts))))
             (move-overlay turn (overlay-start turn) end)))
         (overlay-put (make-overlay (1- (point)) (point))
                      'face 'claude-reader-rule))
        ((not (and (eq kind 'tool) (eq claude-reader--last-kind 'tool)))
         (insert "\n")))
  (let ((beg (point)))
    (pcase kind
      ('tool (claude-reader--insert-tool block))
      ('event
       (insert "↳ ")
       (let ((line (or text (claude-reader--finished (car report) name))))
         (if report
             (claude-reader--insert-report beg line report uuid)
           (insert line)
           (claude-reader--end-plain-line beg))))
      ((or 'done 'interrupted) (claude-reader--insert-end kind time))
      ('prompt (claude-reader--insert-prompt text images time uuid))
      (_ (claude-reader--insert-markdown text)
         (put-text-property beg (point) 'claude-reader-uuid uuid))))
  (setq claude-reader--last-kind kind))

(defun claude-reader--insert-entries (entries)
  "Insert the parts of transcript ENTRIES.
If an entry signals an error, remove what was inserted for the entry, and
skip it.  The next read starts after the entry."
  (dolist (entry entries)
    (let ((end (point-max)))
      (condition-case err
          (progn
            (setq claude-reader--turn-model
                  (or (claude-reader--entry-model entry)
                      claude-reader--turn-model))
            (pcase-let ((`(,read . ,total) (claude-reader--entry-context entry)))
              (when read
                (setq claude-reader--context total)
                ;; For the first work, count from what the first reply read,
                ;; which is little more than the system prompt.
                (when (zerop claude-reader--work-context)
                  (setq claude-reader--work-context read))))
            (dolist (part (claude-reader--entry-parts entry))
              (when (or claude-reader-show-tools (not (eq (car part) 'tool)))
                (apply #'claude-reader--insert-part (alist-get 'uuid entry) part))))
        (error
         (claude-reader--truncate (min end (point-max)))
         (message "claude-reader: skipped a transcript entry: %S" err))))))

;;; Table of contents

(defun claude-reader--header-line ()
  "Return the header line.
It shows the number of the prompt at the top of the window, the number of
prompts, and the rate limits.  If the start of the prompt is above the
window, it also shows the prompt's text, with an arrow and dimmed, to look
different from a prompt in the buffer."
  (let* ((top (window-start))
         (above (seq-drop-while (lambda (prompt) (> (car prompt) top))
                                claude-reader--prompts))
         (count (format " %s/%d" (if above (length above) "-")
                        (length claude-reader--prompts)))
         (limits (or claude-reader--limits ""))
         ;; Add the margins, which the header line also covers.
         (room (- (+ (window-width) (or (car (window-margins)) 0)
                     (or (cdr (window-margins)) 0))
                  (string-width count) (string-width limits) 2))
         (dim (lambda (text)
                ;; Double each %, because a single % starts a mode line
                ;; construct in the header line.
                (let ((text (replace-regexp-in-string
                             ;; Copy the face of % to the added one.
                             "%" (lambda (sign) (concat sign sign)) text t t)))
                  (add-face-text-property 0 (length text) 'shadow t text)
                  text))))
    (concat
     count
     (when (and above (< (caar above) top))
       (funcall dim (truncate-string-to-width
                     (concat "  ↑ " (nth 1 (car above))) (max 0 room)
                     nil nil "…")))
     (unless (string-empty-p limits)
       (concat (propertize " " 'display
                           ;; Leave a column free after the limits, like the one
                           ;; before the count.
                           `(space :align-to
                                   (- (+ right right-fringe right-margin)
                                      ,(1+ (string-width limits)))))
               (funcall dim limits))))))

(defun claude-reader--imenu-index ()
  "Return an imenu index with the user's prompts."
  (mapcar (pcase-lambda (`(,pos ,title ,time))
            (cons (propertize (concat (when time
                                        (format-time-string "%m-%d %H:%M " time))
                                      title)
                              'face 'claude-reader-prompt)
                  pos))
          (reverse claude-reader--prompts)))

(defun claude-reader-next-prompt (&optional n)
  "Move to the start of the Nth next prompt; with negative N, a previous one.
If there is no Nth next prompt, move to the end of the buffer, where the window
follows new messages."
  (interactive "p")
  (setq n (or n 1))
  (let* ((starts (mapcar #'car claude-reader--prompts))
         (pos (nth (1- (abs n))
                   (if (> n 0)
                       (seq-filter (lambda (pos) (> pos (point))) (reverse starts))
                     (seq-filter (lambda (pos) (< pos (point))) starts)))))
    (cond
     (pos (goto-char pos)
          (recenter 0))
     ((> n 0) (goto-char (point-max))
              (recenter -1)
              (message "Latest message"))
     (t (user-error "No previous prompt")))))

(defun claude-reader-previous-prompt (&optional n)
  "Move to the start of the Nth previous prompt."
  (interactive "p")
  (claude-reader-next-prompt (- (or n 1))))

;;; Model and usage

(defun claude-reader--bar (percent face)
  "Return a space displayed as a bar that is filled to PERCENT.
The bar has the color of FACE, or of `shadow' if FACE is nil."
  (let* ((width (* 5 (frame-char-width)))
         (height (round (frame-char-height) 1.6))
         (color (or (face-foreground (or face 'shadow) nil t) "gray"))
         (svg (svg-create width height)))
    (svg-rectangle svg 0 0 (/ (* width (min percent 100)) 100) height
                   :fill color)
    (svg-rectangle svg 0.5 0.5 (1- width) (1- height)
                   :fill "none" :stroke color)
    (propertize " " 'display (svg-image svg :ascent 'center :scale 1))))

(defun claude-reader--usage-face (percent)
  "Return the face for a usage of PERCENT, or nil for a low one.
The levels are the same as in `ramp' of statusline-command.sh."
  (cond ((>= percent 80) 'claude-reader-usage-very-high)
        ((>= percent 50) 'claude-reader-usage-high)))

(defun claude-reader--format-mode-line (model context)
  "Return the text of the mode line for MODEL and CONTEXT.
CONTEXT is the context usage in percent.  Either can be nil.
The usage has a bar where Emacs can show SVG images."
  (concat
   (when model (concat "  " model))
   (when context
     (let ((face (claude-reader--usage-face context)))
       (concat "  "
               (when (and (display-graphic-p) (image-type-available-p 'svg))
                 (concat (claude-reader--bar context face) " "))
               (propertize (format "%d%%" context) 'face face))))))

(defun claude-reader--weekly-budget (resets-at now)
  "Return the percentage of the 7d limit to use up to the end of today.
RESETS-AT and NOW are in seconds.  Each weekday adds 20%, and a weekend day
has the budget of Monday.  A day starts at the time of the reset.
`weekly_budget' in statusline-command.sh does the same calculation."
  (let ((weekday (decoded-time-weekday (decode-time resets-at)))
        (today (+ 7 (floor (- now resets-at) 86400))))
    (cl-loop for day below 7
             for workday = (<= 1 (mod (+ weekday day) 7) 5)
             when workday sum 20
             until (and workday (>= day today)))))

(defun claude-reader--format-limit (limit format-left &optional budget)
  "Return the header line's text of a rate LIMIT, or nil.
LIMIT is an alist with used, a percentage, and resets_at, which can be nil.
FORMAT-LEFT formats the seconds until the reset.  BUDGET is the percentage
to use up to the end of today, or nil.  Return nil if the percentage is
unknown, or out of date because LIMIT was reset after it was saved."
  (let-alist limit
    (let ((left (and .resets_at (- .resets_at (floor (float-time))))))
      (when (and .used (> (or left 1) 0))
        (propertize
         (concat (format "%d%%" .used)
                 (when budget (format "/%d%%" budget))
                 (when left (format " (%s)" (funcall format-left left))))
         ;; With BUDGET, choose the face by how much of today's 20% is used.
         'face (claude-reader--usage-face
                (if budget (* 5 (+ .used (- budget) 20)) .used)))))))

(defun claude-reader--format-limits (five-hour seven-day)
  "Return the header line's text of the FIVE-HOUR and SEVEN-DAY rate limits."
  (string-join
   (delq nil
         (list (claude-reader--format-limit
                five-hour (lambda (left) (format "%.1fh" (/ (/ left 360) 10.0))))
               (claude-reader--format-limit
                seven-day (lambda (left) (format-seconds "%dd%hh" left))
                (when-let* ((resets-at (alist-get 'resets_at seven-day)))
                  (claude-reader--weekly-budget resets-at (float-time))))))
   "  "))

(defun claude-reader--update-status ()
  "Show the model and the usage that the emacs-claude-reader mod saved."
  (when-let* ((id claude-reader--session-id))
    (let-alist (claude-reader--read-json
                (expand-file-name (concat id ".json")
                                  claude-reader--status-directory))
      (let ((info (claude-reader--format-mode-line
                   (when .model (claude-reader--format-model .model .effort))
                   .context))
            (limits (claude-reader--format-limits .five_hour .seven_day)))
        (unless (and (equal-including-properties info claude-reader--mode-line-info)
                     (equal-including-properties limits claude-reader--limits))
          (setq claude-reader--mode-line-info info
                claude-reader--limits limits)
          (force-mode-line-update))))))

;;; Program status

;; Claude Code reports its status to the terminal, such as working or waiting
;; for a permission.  Ghostel keeps the status in `ghostel-program-status', and
;; shows the status in the terminal's mode line.  A reader calls
;; `ghostel-status-mode-line' too, to show the same status and spinner in the
;; reader's mode line.

(defun claude-reader--show-status ()
  "Show the program status of this reader's terminal in the mode line."
  (when (buffer-live-p claude-reader--terminal)
    (setq-local ghostel-program-status
                (buffer-local-value 'ghostel-program-status
                                    claude-reader--terminal))
    (ghostel-status-mode-line nil nil nil)))

(defun claude-reader--status-changed (_id _old _new)
  "Show the program status of this terminal in its reader's mode line."
  (when-let* ((reader (claude-reader-terminal-reader (current-buffer))))
    (with-current-buffer reader
      (claude-reader--show-status))))

;; Add the function only after ghostel-status has set the default value of the
;; hook.  Otherwise the default value would be lost.
(with-eval-after-load 'ghostel-status
  (add-hook 'ghostel-program-status-functions #'claude-reader--status-changed))

;;; Following the transcript

(defun claude-reader--buffer-name (title)
  (format "*Claude reader: %s*" title))

(defun claude-reader--terminal-title (terminal)
  "Return TITLE from the buffer name of TERMINAL, \"*ghostel: TITLE*\"."
  (string-trim (buffer-name terminal)
               "\\*\\(?:ghostel: \\)?" "\\*\\(?:<[0-9]+>\\)?"))

(defun claude-reader--update-title (entries)
  "Rename the reader if the transcript ENTRIES have a new title."
  (let ((title (seq-reduce #'claude-reader--newer-title entries
                           claude-reader--title)))
    (unless (equal title claude-reader--title)
      (setq claude-reader--title title)
      (rename-buffer (claude-reader--buffer-name (cdr title)) t))))

(defun claude-reader--reset (transcript)
  "Empty the reader, and set it up to read TRANSCRIPT from the start."
  (let ((inhibit-read-only t))
    (claude-reader--truncate (point-min)))
  ;; Parse the empty buffer, to replace the tree of the deleted text.  Otherwise
  ;; each insertion would visit every node of that tree.
  (treesit-parser-root-node treesit-primary-parser)
  ;; Delete the inline parsers of the deleted text.  Emacs keeps such parsers,
  ;; and they make every later edit slower.
  (dolist (parser (treesit-parser-list nil nil t))
    (unless (eq parser treesit-primary-parser)
      (treesit-parser-delete parser)))
  (setq claude-reader--transcript transcript
        claude-reader--title nil
        claude-reader--offset 0
        claude-reader--last-kind nil
        claude-reader--work-start nil
        claude-reader--working nil
        claude-reader--prompts nil
        claude-reader--turn-model nil
        claude-reader--context 0
        claude-reader--work-context 0
        claude-reader--last-uuid nil)
  (when claude-reader--agent-id
    (setq default-directory
          (claude-reader--agent-directory claude-reader--agent-id))))

(defun claude-reader--scroll-to-end (window)
  "If point is at the end of the buffer, show the end at the bottom of WINDOW.
Do nothing if point is already visible.  If tall images come before the
end, redisplay alone can show the end at the top of an empty window."
  (with-selected-window window
    (when (and (eobp) (not (pos-visible-in-window-p)))
      (recenter -1))))

(defun claude-reader--call-keeping-windows (function)
  "Call FUNCTION, which changes the text, and keep the positions of the windows.
A window whose point is at the end of the buffer shows the new end."
  (let ((windows (mapcar (lambda (win)
                           (list win (window-start win) (window-point win)
                                 (= (window-point win) (point-max))))
                         (get-buffer-window-list nil nil t))))
    (funcall function)
    (pcase-dolist (`(,win ,start ,point ,following) windows)
      ;; After a rewind, the text can end before the old point.  Then do not
      ;; restore the start of the window, and show the end.
      (when (<= point (point-max))
        (set-window-start win start t))
      (set-window-point win (if following (point-max) (min point (point-max))))
      (claude-reader--scroll-to-end win))))

(defun claude-reader--append-new (size)
  "Append the transcript lines written since the last read, up to byte SIZE.
If a new line starts a branch, show the whole transcript again, without the
branches that the user discarded."
  (pcase-let ((`(,entries . ,offset)
               (claude-reader--read-entries claude-reader--transcript
                                            claude-reader--offset size)))
    (when entries
      (let ((inhibit-read-only t))
        (pcase-let ((`(,parents . ,last) (claude-reader--branch-parents
                                           entries claude-reader--last-uuid)))
          (when (and (> claude-reader--offset 0) (seq-some #'identity parents))
            (claude-reader--reset claude-reader--transcript)
            (setq entries (car (claude-reader--read-entries
                                claude-reader--transcript 0 size)))
            (pcase-setq `(,parents . ,last)
                        (claude-reader--branch-parents entries nil)))
          (setq claude-reader--last-uuid last)
          (claude-reader--update-title entries)
          (when (zerop claude-reader--offset)
            (setq entries (claude-reader--current-entries entries parents))))
        (save-excursion
          (claude-reader--insert-entries entries))
        ;; Parse the whole conversation before Emacs draws the window, to show it
        ;; faster.  When Emacs draws a conversation that is not parsed yet, it
        ;; creates a tree-sitter parser for every paragraph, even those not
        ;; visible, which can take over a second.  New messages have few
        ;; paragraphs, so they do not need this.
        (when (zerop claude-reader--offset)
          (treesit-parser-root-node treesit-primary-parser))))
    (setq claude-reader--offset offset)))

(defun claude-reader--current-transcript ()
  "Return the transcript to show, or nil for a session that has none yet.
The transcript is that of the terminal's current session.  If that session
is unknown, return the transcript already shown.  Look for the file only
when the session has changed.  Also record the id of the session, and set
`default-directory' to the session's working directory, to which the file
names in the messages are relative."
  (if-let* ((file (claude-reader--session-file claude-reader--terminal))
            (json (claude-reader--read-json file))
            (id (alist-get 'sessionId json)))
      (progn
        (setq claude-reader--session-id id)
        (when-let* ((cwd (alist-get 'cwd json))
                    ((file-directory-p cwd)))
          (setq default-directory (file-name-as-directory cwd)))
        (if (and claude-reader--transcript
                 (equal id (file-name-base claude-reader--transcript)))
            claude-reader--transcript
          ;; The transcript may not exist yet.  Claude Code creates the
          ;; session file first, and the transcript with the first message.
          (claude-reader--find-transcript id)))
    claude-reader--transcript))

(defun claude-reader--update (&optional again)
  "Show the terminal's current session, and append new transcript lines.
If AGAIN is non-nil, read the whole transcript again."
  (let ((transcript (claude-reader--current-transcript)))
    (unless (equal transcript claude-reader--transcript)
      ;; Do not rename a reader that had no transcript yet, to keep the name
      ;; that `claude-reader-btw' gave to the reader.
      (when claude-reader--transcript
        (rename-buffer (claude-reader--buffer-name
                        (claude-reader--terminal-title claude-reader--terminal))
                       t))
      (claude-reader--reset transcript)))
  (claude-reader--update-status)
  (when-let* ((transcript claude-reader--transcript)
              (size (file-attribute-size (file-attributes transcript))))
    (let ((again (or again
                     ;; If the file is shorter than the part already read, the
                     ;; file was rewritten.
                     (< size claude-reader--offset))))
      (when (or again (> size claude-reader--offset))
        (claude-reader--call-keeping-windows
         (lambda ()
           (when again
             (claude-reader--reset transcript))
           (claude-reader--append-new size)))))))

(defun claude-reader--tick ()
  "Update the readers shown in a window.
Stop the timer if no reader exists."
  (let ((readers (claude-reader--buffers)))
    (if (null readers)
        (progn (cancel-timer claude-reader--timer)
               (setq claude-reader--timer nil))
      (dolist (buf readers)
        (when (get-buffer-window buf t)
          (with-current-buffer buf
            (with-demoted-errors "claude-reader: %S"
              (claude-reader--update))))))))

;;; Readers

(defun claude-reader--buffers ()
  "Return the reader buffers."
  (match-buffers '(major-mode . claude-reader-mode)))

(defun claude-reader-terminal-reader (terminal)
  "Return the reader buffer of the ghostel buffer TERMINAL, or nil."
  (seq-find (lambda (buf)
              (eq (buffer-local-value 'claude-reader--terminal buf) terminal))
            (claude-reader--buffers)))

(defun claude-reader--past-reader (transcript)
  "Return a reader without a live terminal for the file TRANSCRIPT, or nil."
  (seq-find (lambda (buf)
              (with-current-buffer buf
                (and (equal transcript claude-reader--transcript)
                     (not (buffer-live-p claude-reader--terminal)))))
            (claude-reader--buffers)))

(defun claude-reader--attach (terminal)
  (setq claude-reader--terminal terminal)
  (claude-reader--show-status)
  terminal)

(defun claude-reader--new-reader (title terminal)
  "Return a new reader for the ghostel buffer TERMINAL, named after TITLE."
  (with-current-buffer (generate-new-buffer (claude-reader--buffer-name title))
    (claude-reader-mode)
    ;; Attach the terminal after turning on the mode, which clears local
    ;; variables.
    (claude-reader--attach terminal)
    (current-buffer)))

(defun claude-reader--buffer-for (terminal)
  "Return the reader buffer of the ghostel buffer TERMINAL, creating it if needed."
  (or (claude-reader-terminal-reader terminal)
      (let* ((id (or (claude-reader-terminal-session-id terminal)
                     (user-error "Claude Code is not running in this terminal")))
             (transcript (claude-reader--find-transcript id))
             (past (and transcript (claude-reader--past-reader transcript))))
        (if past
            (with-current-buffer past
              (claude-reader--attach terminal)
              (current-buffer))
          (claude-reader--new-reader
           (claude-reader--terminal-title terminal) terminal)))))

(defun claude-reader--transcript-buffer (transcript directory)
  "Return a new reader buffer, without a terminal, for the file TRANSCRIPT.
The `default-directory' is DIRECTORY, or the home directory if DIRECTORY
does not exist."
  ;; The reader is renamed when its entries are read, if they have a title.
  (with-current-buffer (generate-new-buffer (claude-reader--buffer-name "(untitled)"))
    (claude-reader-mode)
    (setq default-directory (if (file-directory-p directory)
                                (file-name-as-directory directory)
                              (expand-file-name "~/")))
    (claude-reader--reset transcript)
    (current-buffer)))

(defun claude-reader--show (reader)
  (with-current-buffer reader (claude-reader--update))
  (pop-to-buffer-same-window reader)
  ;; Move to the last message first, so that `redisplay' does not draw the
  ;; start of the conversation, which would take extra time.
  (goto-char (point-max))
  (recenter -1)
  ;; Call `redisplay' to fit the tables to the window now.  If the tables were
  ;; fitted after this command, point could move.
  (redisplay)
  ;; Put the last line at the bottom of the window again.  `redisplay' has
  ;; fitted the tables to the window, which can change their heights and leave
  ;; a gap below that line.
  (recenter -1)
  (unless claude-reader--timer
    (setq claude-reader--timer
          (run-with-timer claude-reader-interval claude-reader-interval
                          #'claude-reader--tick))))

(defun claude-reader-open-transcript (transcript directory)
  "Show the session of the file TRANSCRIPT, which ran in DIRECTORY."
  (let ((terminal (claude-reader--session-terminal (file-name-base transcript))))
    (claude-reader--show
     (cond (terminal (claude-reader--buffer-for terminal))
           ;; Do not use a reader with a live terminal, because such a reader
           ;; changes to the terminal's next session.
           ((claude-reader--past-reader transcript))
           (t (claude-reader--transcript-buffer transcript directory))))))

(defun claude-reader--ignore-case-p (words)
  (seq-every-p (lambda (word) (isearch-no-upper-case-p word nil)) words))

(defun claude-reader-goto-message (uuid words)
  "Move to where any of WORDS first appears in the message UUID.
If none does, move to the start of the message.  Open the fold that hides
the place.
Return nil if the reader does not show the message."
  (when-let* ((match (save-excursion
                       (goto-char (point-min))
                       (text-property-search-forward 'claude-reader-uuid uuid #'equal)))
              (end (prop-match-end match)))
    (let ((case-fold-search (claude-reader--ignore-case-p words)))
      (goto-char (prop-match-beginning match))
      (let* ((found (re-search-forward (regexp-opt words) end t))
             (fold (claude-reader--closed-fold (if found (1- found) (point)))))
        (when found
          (goto-char (match-beginning 0)))
        (when fold
          (claude-reader--set-fold fold nil)))
      (recenter)
      t)))

;;; Commands

;;;###autoload
(defun claude-reader-toggle ()
  "Show the Claude Code messages of this ghostel terminal in its window.
\\<claude-reader-mode-map>\\[quit-window] in the reader shows the terminal again.
In a reader, quit the reader."
  (interactive)
  (if (derived-mode-p 'claude-reader-mode)
      (quit-window)
    (unless (derived-mode-p 'ghostel-mode)
      (user-error "Not in a ghostel buffer"))
    (claude-reader--show (claude-reader--buffer-for (current-buffer)))))

(defun claude-reader-refresh ()
  "Read and show the transcript again, and keep the windows where they are."
  (interactive)
  (claude-reader--update t))

(defun claude-reader-find-terminal ()
  "Return this reader's terminal, or nil.
If the reader has no live terminal, look for a terminal that runs the same
session, and attach that terminal to this reader if the terminal has none."
  (when claude-reader--agent-id
    (user-error "This is a subagent's conversation"))
  (if (buffer-live-p claude-reader--terminal)
      claude-reader--terminal
    (when-let* ((transcript claude-reader--transcript)
                (terminal (claude-reader--session-terminal
                           (file-name-base transcript))))
      (unless (claude-reader-terminal-reader terminal)
        (claude-reader--attach terminal))
      terminal)))

(defun claude-reader-terminal ()
  "Return this reader's terminal, a ghostel buffer."
  (or (claude-reader-find-terminal)
      (user-error (substitute-command-keys
                   "This session has no terminal: \\<claude-reader-mode-map>\\[claude-reader-show-terminal] resumes it in a new one"))))

(defun claude-reader--shown-session-id ()
  (when claude-reader--agent-id
    (user-error "This is a subagent's conversation"))
  (file-name-base (or claude-reader--transcript
                      (user-error "This reader has no session yet"))))

(defun claude-reader-past-session-id ()
  "Return the id of this reader's session.
Signal an error if a process is running the session."
  (let ((id (claude-reader--shown-session-id)))
    ;; Do not run the session twice, because both processes would write to the
    ;; transcript.
    (when-let* ((pid (claude-reader--session-pid id)))
      (user-error "This session already runs in process %d" pid))
    id))

(defun claude-reader--resume (id action &optional arguments)
  "Resume this reader's session ID in a terminal, and return the terminal.
If the shell of the reader's terminal is idle in the session's directory, use
that terminal.  Otherwise create a terminal, and display the new terminal with
ACTION, a `display-buffer' action.
ARGUMENTS is nil or a string to add to the shell command, already quoted and
starting with a space."
  (let* ((directory default-directory)
         (old (and (buffer-live-p claude-reader--terminal)
                   (with-current-buffer claude-reader--terminal
                     (and (not (ghostel-command-running-p))
                          (file-equal-p default-directory directory)))
                   claude-reader--terminal))
         (terminal (or old
                       (let ((display-buffer-overriding-action action))
                         (save-current-buffer (ghostel t))))))
    (with-current-buffer terminal
      (ghostel-send-string (concat
                            ;; Delete what the user may have typed at the
                            ;; prompt, with C-u.
                            (and old "\C-u")
                            "claude --resume " id arguments "\r")))
    (claude-reader--attach terminal)))

(defun claude-reader--terminal-action ()
  "Return the `display-buffer' action that shows a terminal below its reader."
  `((display-buffer-reuse-window display-buffer-below-selected)
    ;; Add a row for the mode line.
    (window-height . ,(1+ claude-reader-terminal-height))))

(defun claude-reader-show-terminal ()
  "Show this reader's terminal in a window below the selected one, and select it.
If the session runs in no terminal, resume the session in a new one.  The
window has `claude-reader-terminal-height' rows, and \\[delete-window] in the
window closes it again."
  (interactive)
  (let ((action (claude-reader--terminal-action)))
    (pop-to-buffer (or (claude-reader-find-terminal)
                       (claude-reader--resume (claude-reader-past-session-id) action))
                   action)))

(defun claude-reader--draft-arguments (file send)
  "Return the arguments that give Claude Code the draft in FILE.
If SEND is non-nil, Claude Code sends the draft.  Otherwise Claude Code puts
the draft in the prompt box.  The shell deletes FILE."
  (format (if send
              ;; With the space at the end, the draft "doctor" does not run
              ;; `claude doctor'.
              " -- \"$(cat %1$s; rm %1$s) \""
            ;; `claude --help' does not list `--prefill', so an update of Claude
            ;; Code may remove the option.
            " --prefill \"$(cat %1$s; rm %1$s)\"")
          (shell-quote-argument file)))

(defun claude-reader--check-started (terminal id tries function)
  "Call FUNCTION if the session ID does not start to run in TERMINAL.
Check TRIES times, every half second."
  (run-with-timer
   0.5 nil
   (lambda ()
     (unless (equal id (claude-reader-terminal-session-id terminal))
       (if (> tries 1)
           (claude-reader--check-started terminal id (1- tries) function)
         (funcall function))))))

(defun claude-reader-resume-with-draft (draft send)
  "Resume this reader's session in a terminal, with the string DRAFT.
If SEND is non-nil, send DRAFT, and do not show the terminal.  Otherwise
put DRAFT in the prompt box, and show the terminal as
`claude-reader-show-terminal' does.
If Claude Code does not start within 5 seconds, show the terminal, and add
DRAFT to the kill ring."
  (let* ((reader (current-buffer))
         (id (claude-reader-past-session-id))
         (file (make-temp-file "claude-draft-" nil nil draft))
         (terminal (claude-reader--resume
                    id
                    (if send
                        '(display-buffer-no-window (allow-no-window . t))
                      (claude-reader--terminal-action))
                    (claude-reader--draft-arguments file send))))
    (unless send
      (claude-reader-show-terminal))
    (claude-reader--check-started
     terminal id 10
     (lambda ()
       (kill-new draft)
       (when (and (buffer-live-p terminal) (not (get-buffer-window terminal t)))
         (if-let* ((window (get-buffer-window reader t)))
             (with-selected-window window
               (display-buffer terminal (claude-reader--terminal-action)))
           (display-buffer terminal)))
       (message "Claude Code has not started yet: the draft is also in the kill ring")))))

(defconst claude-reader--btw-prefix "btw: "
  "Start of the name of a side question's session.")

(defun claude-reader--btw-command (id name question)
  (mapconcat #'shell-quote-argument
             ;; Add no option that changes the permissions or the tools.  Such
             ;; an option would change the tool descriptions of the fork, and
             ;; the fork could not use the prompt cache of the session.
             (list "claude" "--resume" id "--fork-session"
                   "--name" name
                   ;; Add a space, so that the question "doctor" does not run
                   ;; `claude doctor'.
                   "--" (concat question " "))
             " "))

(defun claude-reader-btw (question)
  "Ask QUESTION in a fork of this session, shown in a reader on the right.
The fork has the same permissions as any new session.  It can change files,
even while this session is working.
\\<claude-reader-mode-map>\\[quit-window] in the new reader shows the terminal of the fork."
  (interactive (list (read-string "btw: " nil nil nil t)) claude-reader-mode)
  (when (string-blank-p question)
    (user-error "No question"))
  (let* ((name (concat claude-reader--btw-prefix (truncate-string-to-width
                                (string-clean-whitespace question)
                                60 nil nil "…")))
         (command (claude-reader--btw-command (claude-reader--shown-session-id)
                                              name question))
         ;; The new buffer gets the `default-directory' of this reader, which is
         ;; the directory of the session.  The new reader gets the
         ;; same directory from the buffer.
         (terminal (generate-new-buffer "*ghostel btw*")))
    ;; Show the terminal before running the command, so that the terminal has
    ;; the size of the window, and `quit-window' in the reader shows the
    ;; terminal again.
    (pop-to-buffer terminal '(display-buffer-in-direction (direction . right)))
    ;; Run the command in an interactive shell, because Emacs may not have the
    ;; PATH of the shell.  Do not type the command into a terminal, because a long
    ;; question could be cut.  After an error, wait for RET, because the
    ;; terminal closes when the shell exits.
    (ghostel-exec terminal shell-file-name
                  (list "-ic" (concat command " || read -r _")))
    (claude-reader--show (claude-reader--new-reader name terminal))))

(defun claude-reader--show-agent (id)
  "Show the transcript of the subagent ID in a separate reader."
  (let ((file (claude-reader--agent-file id ".jsonl"))
        (title (or (claude-reader--agent-info id 'description) id))
        (session-directory (or claude-reader--session-directory default-directory)))
    (unless (file-exists-p file)
      (user-error "This subagent's messages are not in %s"
                  (abbreviate-file-name file)))
    (if-let* ((buf (find-buffer 'claude-reader--transcript file)))
        (pop-to-buffer-same-window buf)
      (pop-to-buffer-same-window
       (generate-new-buffer (format "*Claude agent: %s*" title)))
      (claude-reader-mode)
      (setq claude-reader--agent-id id
            claude-reader--session-directory session-directory)
      (claude-reader--reset file)
      (claude-reader--update)
      ;; Move to the start, where the user begins to read a subagent's
      ;; conversation.
      (goto-char (point-min)))))

(defun claude-reader-open-agent ()
  "Show all messages of the subagent whose report is at point."
  (interactive)
  (claude-reader--show-agent
   (or (get-char-property (point) 'claude-reader-agent)
       (user-error "No subagent's report here"))))

(provide 'claude-reader)
;;; claude-reader.el ends here
