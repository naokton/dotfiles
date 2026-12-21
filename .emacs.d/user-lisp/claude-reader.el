;;; claude-reader.el --- Read Claude Code messages in a variable-pitch buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; Claude Code draws its TUI on a monospace grid, so its terminal buffer
;; cannot use `variable-pitch-mode'.  This package shows the conversation
;; of the Claude Code session running in a ghostel terminal in a separate
;; `markdown-ts-view-mode' buffer, where prose can be variable-pitch.
;;
;; The session comes from ~/.claude/sessions/PID.json, which Claude Code
;; keeps for its process: the terminal's foreground process gives PID, and
;; the file's sessionId names the transcript, a JSONL file under
;; ~/.claude/projects/.  A timer appends new transcript lines while the
;; reader is shown, and follows the terminal to a new session after
;; /clear or /resume.

;;; Code:

(require 'image)
(require 'markdown-ts-mode)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(declare-function ghostel-foreground-pid "ghostel")
(declare-function markdown-ts--follow-fragment "markdown-ts-mode")

(defgroup claude-reader nil
  "Read Claude Code messages in a variable-pitch buffer."
  :group 'tools)

(defcustom claude-reader-directory (expand-file-name "~/.claude/")
  "Claude Code's configuration directory."
  :type 'directory)

(defcustom claude-reader-show-tools t
  "When non-nil, show a one-line summary of each tool call."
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

(defcustom claude-reader-interval 1.0
  "Seconds between checks for new transcript lines."
  :type 'number)

(defcustom claude-reader-terminal-height 11
  "Rows of the terminal kept under the reader, or nil to show the reader aside.
With a number, `claude-reader-toggle' splits the terminal's window: the
reader takes its upper part, and the terminal keeps this many rows for
typing prompts.  11 rows fit Claude Code's prompt and status line.
With nil, the reader is displayed by `claude-reader-display-action'."
  :type '(choice (natnum :tag "Rows") (const :tag "Beside the terminal" nil)))

(defcustom claude-reader-display-action
  '((display-buffer-in-side-window) (side . right) (window-width . 0.4))
  "Display action for the reader buffer.
Used when `claude-reader-terminal-height' is nil."
  :type 'sexp)

(defface claude-reader-prompt '((t :inherit (bold font-lock-keyword-face)))
  "Face for the user's prompts.")

(defface claude-reader-toc-reply '((t))
  "Face for Claude's replies in the table of contents.
It shows in `consult-imenu'; `imenu-list' uses its own faces.  A
background, also one inherited from `default', would hide the
highlight of the selected candidate.")

(defcustom claude-reader-toc-replies t
  "When non-nil, list Claude's reply under each prompt in the table of contents.
The entry is the first sentence of the turn's last reply, which states
its outcome."
  :type 'boolean)

(defface claude-reader-tool '((t :inherit shadow :height 0.9))
  "Face for tool call summaries.")

(defface claude-reader-done '((t :inherit shadow :height 0.9))
  "Face for the line that ends a turn, with its end time and duration.")

(defface claude-reader-image '((t :box (:line-width 1 :color "gray60")))
  "Face for the images the user pasted; its box draws their border.")

(defvar claude-reader--timer nil)

(defvar-local claude-reader--terminal nil
  "The ghostel buffer whose Claude Code session this buffer shows.")
(defvar-local claude-reader--session-file nil)
(defvar-local claude-reader--session-mtime nil)
(defvar-local claude-reader--transcript nil
  "The transcript file shown, or nil before one is found.")
(defvar-local claude-reader--offset 0
  "Bytes of `claude-reader--transcript' already shown.")
(defvar-local claude-reader--last-kind nil
  "Kind of the last part inserted: prompt, text, tool, done or nil.")
(defvar-local claude-reader--prompts nil
  "Start positions of the prompts in the buffer, the last first.")

(defvar-keymap claude-reader-mode-map
  "g" #'claude-reader-refresh
  "i" #'claude-reader-select-terminal
  "n" #'claude-reader-next-prompt
  "p" #'claude-reader-previous-prompt
  "q" #'quit-window)

(define-derived-mode claude-reader-mode markdown-ts-view-mode "Claude Reader"
  "Major mode for reading a Claude Code session's messages."
  (visual-line-mode 1)
  ;; Wrap Japanese text between characters, not only at spaces.
  (setq-local word-wrap-by-category t)
  ;; Redisplay evaluates it with the window selected, so point is the window's.
  (setq-local header-line-format '(:eval (claude-reader--header-line)))
  (setq-local imenu-create-index-function #'claude-reader--imenu-index))

;;; Session lookup

(defun claude-reader--session-file (terminal)
  "Return Claude Code's session file for the foreground process of TERMINAL.
Return nil when TERMINAL is dead or Claude Code is not running there."
  (when-let* (((buffer-live-p terminal))
              (pid (with-current-buffer terminal (ghostel-foreground-pid)))
              (file (expand-file-name (format "sessions/%d.json" pid)
                                      claude-reader-directory))
              ((file-exists-p file)))
    file))

(defun claude-reader--find-transcript (session-file)
  "Return the transcript file of the session described by SESSION-FILE.
Also make the session's working directory `default-directory', which
relative file names in its messages are relative to."
  (when-let* ((json (with-temp-buffer
                      (insert-file-contents session-file)
                      (json-parse-buffer :object-type 'alist :null-object nil)))
              (id (alist-get 'sessionId json)))
    (when-let* ((cwd (alist-get 'cwd json))
                ((file-directory-p cwd)))
      (setq default-directory (file-name-as-directory cwd)))
    (car (file-expand-wildcards
          (expand-file-name (format "projects/*/%s.jsonl" id)
                            claude-reader-directory)))))

(defun claude-reader--current-transcript ()
  "Return the transcript of the terminal's current session, or nil if unknown.
Read the session file only when it is new or has changed."
  (when-let* ((file (claude-reader--session-file claude-reader--terminal)))
    (let ((mtime (file-attribute-modification-time (file-attributes file))))
      (if (and (equal file claude-reader--session-file)
               (equal mtime claude-reader--session-mtime))
          claude-reader--transcript
        (when-let* ((transcript (claude-reader--find-transcript file)))
          ;; Cache only once the transcript exists: Claude Code creates it
          ;; with the first message, after the session file.
          (setq claude-reader--session-file file
                claude-reader--session-mtime mtime)
          transcript)))))

;;; Transcript parsing

(defun claude-reader--read-lines (file offset)
  "Return (LINES . NEW-OFFSET) for the complete lines of FILE after byte OFFSET.
A partly written last line is left for the next read."
  (let ((size (file-attribute-size (file-attributes file))))
    (if (or (null size) (<= size offset))
        (cons nil offset)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil offset size)
        (goto-char (point-max))
        (if (not (search-backward "\n" nil t))
            (cons nil offset)
          ;; In a unibyte buffer, position N follows byte N - 1.
          (let ((end (1+ (point))))
            (cons (split-string
                   (decode-coding-string (buffer-substring-no-properties 1 end)
                                         'utf-8)
                   "\n" t)
                  (+ offset (1- end)))))))))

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
                            (string-trim (replace-regexp-in-string
                                          "[ \t\n]+" " " detail))
                            100 nil nil "…"))))))

(defun claude-reader--prompt (content)
  "Return (prompt TEXT IMAGES) for what the user sent in message CONTENT.
IMAGES are the base64 data of the pasted images.  Return nil if the user
sent nothing: tool results and harness messages such as <command-name>
are not the user's."
  (unless (and (listp content)
               (seq-some (lambda (b) (equal (alist-get 'type b) "tool_result"))
                         content))
    (let* ((blocks (if (stringp content)
                       (list `((type . "text") (text . ,content)))
                     content))
           (text (string-trim
                  (mapconcat (lambda (b)
                               (if (equal (alist-get 'type b) "text")
                                   (alist-get 'text b)
                                 ""))
                             blocks "\n")))
           (images (delq nil
                         (mapcar (lambda (b)
                                   (and (equal (alist-get 'type b) "image")
                                        (alist-get 'data (alist-get 'source b))))
                                 blocks))))
      (unless (or (string-prefix-p "<" text)
                  (and (string-empty-p text) (null images)))
        (list 'prompt text images)))))

(defun claude-reader--entry-parts (entry)
  "Return the parts of transcript ENTRY to show, as (KIND TEXT) lists.
A prompt's list also has its IMAGES and TIME, the ISO 8601 time the user
sent it: (prompt TEXT IMAGES TIME)."
  (unless (or (alist-get 'isSidechain entry)
              (alist-get 'isMeta entry)
              (alist-get 'isCompactSummary entry))
    (let ((content (alist-get 'content (alist-get 'message entry))))
      (pcase (alist-get 'type entry)
        ("user"
         (when-let* ((part (claude-reader--prompt content)))
           (list (append part (list (alist-get 'timestamp entry))))))
        ;; A message the user sent while Claude was working.
        ("attachment"
         (let ((attachment (alist-get 'attachment entry)))
           (when-let* (((equal (alist-get 'type attachment) "queued_command"))
                       (part (claude-reader--prompt (alist-get 'prompt attachment))))
             (list (append part (list (alist-get 'timestamp entry)))))))
        ("assistant"
         (delq nil
               (mapcar
                (lambda (block)
                  (pcase (alist-get 'type block)
                    ("text"
                     (let ((text (string-trim (alist-get 'text block))))
                       (unless (string-empty-p text) (list 'text text))))
                    ;; A progress update Claude writes while it works, which
                    ;; the TUI shows as a "summary".  Other thinking is empty.
                    ("thinking"
                     (let ((text (string-trim (or (alist-get 'thinking block) ""))))
                       (when (and (alist-get 'staysIfReplyIsCut entry)
                                  (not (string-empty-p text)))
                         (list 'text text))))
                    ("tool_use"
                     (when claude-reader-show-tools
                       (list 'tool (claude-reader--tool-summary block))))))
                (and (listp content) content))))
        ;; The end of a turn.
        ("system"
         (when (equal (alist-get 'subtype entry) "turn_duration")
           (list (list 'done (claude-reader--format-duration
                              (alist-get 'durationMs entry))
                       nil (alist-get 'timestamp entry)))))))))

(defun claude-reader--format-duration (ms)
  "Return the duration MS milliseconds as in \"1h 2m\", \"1m 37s\" or \"45s\"."
  (let* ((s (round (or ms 0) 1000))
         (h (/ s 3600))
         (m (% (/ s 60) 60)))
    (cond ((> h 0) (format "%dh %dm" h m))
          ((> m 0) (format "%dm %ds" m (% s 60)))
          (t (format "%ds" s)))))

(defun claude-reader--parse (line)
  "Parse the JSON transcript LINE, or return nil if it is malformed."
  (ignore-errors
    (json-parse-string line :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

;;; Tables

;; `markdown-ts-view-mode' shows a table as its source in `fixed-pitch',
;; without aligning the columns, and `markdown-ts-table-align-table' counts
;; characters, not columns, so it misaligns CJK text.  Even padded to
;; `string-width', a row drifts when a glyph is not exactly as wide as the
;; columns it counts for, as CJK fallback fonts often are.  So the padding
;; before each pipe is also displayed as a space stretching to the pipe's
;; column, which puts every pipe on the grid whatever the fonts.

(defconst claude-reader--delimiter-row-re
  "\\`[ \t]*|?[ \t]*:?-+:?[ \t]*\\(?:|[ \t]*:?-+:?[ \t]*\\)*|?[ \t]*\\'"
  "Regexp matching the delimiter row of a GFM table.")

(defun claude-reader--table-row-p (line)
  "Return non-nil if LINE looks like a table row: it starts with a pipe."
  (string-match-p "\\`[ \t]*|" line))

(defun claude-reader--split-row (line)
  "Return the trimmed cells of the table row LINE."
  (let ((row (replace-regexp-in-string "\\\\|" "\0" (string-trim line) t t)))
    (setq row (string-remove-suffix "|" (string-remove-prefix "|" row)))
    (mapcar (lambda (cell) (string-trim (string-replace "\0" "\\|" cell)))
            (split-string row "|"))))

(defun claude-reader--space-to (n column)
  "Return N spaces that `claude-reader--apply-alignment' stretches to COLUMN."
  (if (<= n 0)
      ""
    (propertize (make-string n ?\s) 'claude-reader-align-to column)))

(defun claude-reader--pad (text width align column)
  "Return TEXT, starting at COLUMN, padded to WIDTH columns plus a space.
ALIGN is left, right or center."
  (let* ((gap (max 0 (- width (string-width text))))
         (left (pcase align
                 ('right gap)
                 ('center (/ gap 2))
                 (_ 0))))
    (concat (claude-reader--space-to left (+ column left))
            text
            (claude-reader--space-to (- (1+ gap) left) (+ column width 1)))))

(defun claude-reader--format-table (lines)
  "Return the table LINES, whose second line is the delimiter row, aligned."
  (let* ((rows (mapcar #'claude-reader--split-row lines))
         (aligns (mapcar (lambda (cell)
                           (cond ((and (string-prefix-p ":" cell)
                                       (string-suffix-p ":" cell))
                                  'center)
                                 ((string-suffix-p ":" cell) 'right)
                                 (t 'left)))
                         (nth 1 rows)))
         (widths (make-vector (length aligns) 3)))
    (dolist (row (cons (car rows) (cddr rows)))
      (seq-do-indexed (lambda (cell i)
                        (when (< i (length widths))
                          (aset widths i (max (aref widths i) (string-width cell)))))
                      row))
    (mapconcat
     (lambda (row)
       (let ((delimiter (eq row (nth 1 rows)))
             (column 2))
         (concat
          "| "
          (string-join
           (seq-map-indexed
            (lambda (align i)
              (let ((width (aref widths i)))
                (prog1 (if delimiter
                           (concat (if (eq align 'center) ":" "-")
                                   (make-string (- width 2) ?-)
                                   (if (memq align '(center right)) ":" "-")
                                   " ")
                         (claude-reader--pad (or (nth i row) "") width align column))
                  (setq column (+ column width 3)))))
            aligns)
           "| ")
          "|")))
     rows "\n")))

(defun claude-reader--apply-alignment (beg end)
  "Stretch the table padding between BEG and END to its pipe's column.
Use overlays: font-lock manages the `display' text property."
  (let ((pos beg))
    (while (setq pos (text-property-not-all pos end 'claude-reader-align-to nil))
      (let ((next (next-single-property-change pos 'claude-reader-align-to nil end)))
        (overlay-put (make-overlay pos next) 'display
                     `(space :align-to ,(get-text-property pos 'claude-reader-align-to)))
        (setq pos next)))))

(defun claude-reader--align-tables (text)
  "Return the Markdown TEXT with the columns of its tables aligned.
Lines in fenced code blocks are left alone."
  (let ((lines (split-string text "\n"))
        (fence nil)
        (out nil))
    (while lines
      (let ((line (pop lines)))
        (cond
         ((string-match "\\`[ \t]*\\(```\\|~~~\\)" line)
          (let ((marker (match-string 1 line)))
            (cond ((null fence) (setq fence marker))
                  ((equal fence marker) (setq fence nil))))
          (push line out))
         ((and (null fence)
               (claude-reader--table-row-p line)
               lines
               (string-match-p claude-reader--delimiter-row-re (car lines)))
          (let ((table (list (pop lines) line)))
            (while (and lines (claude-reader--table-row-p (car lines)))
              (push (pop lines) table))
            (push (claude-reader--format-table (nreverse table)) out)))
         (t (push line out)))))
    (string-join (nreverse out) "\n")))

;;; Links

;; `markdown-ts-mode' passes a link's destination to `find-file' as is, so
;; a file:LINE, file#heading or file:// link opens a new empty file, and
;; it links no file name in plain text or code.  The reader opens all of
;; them with `claude-reader-open-link', in a window other than its own.

(defconst claude-reader--file-regexp
  (concat "\\(?:^\\|[^[:alnum:]_./~-]\\)"
          "\\([~[:alnum:]_.-]*/[^] \t\n:\"<>(){}[`'、。，．）」』]*"
          "[^] \t\n:\"<>(){}[`'.,;!?、。，．）」』]\\)"
          "\\(?::\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\)?")
  "Regexp matching a file name, group 1, with an optional :LINE[:COL].
It is the one of `ghostel-file-detection-path-regex', which also ends a
name at Japanese punctuation.")

(defun claude-reader--goto-location (line col heading)
  "Go to the 1-based LINE and COL, strings, or else to the Markdown HEADING."
  (cond
   (line (goto-char (point-min))
         (forward-line (1- (max 1 (string-to-number line))))
         (when col (move-to-column (max 0 (1- (string-to-number col))))))
   (heading (goto-char (point-min))
            (when (re-search-forward
                   (concat "^#+[ \t]+" (regexp-quote heading) "[ \t#]*$") nil t)
              (beginning-of-line)))))

(defun claude-reader-open-link (target)
  "Open TARGET, a link destination or a file name in a message.
A file name may end in :LINE[:COL] or, for Markdown, in #HEADING.  A
relative one is relative to the session's working directory.  Files open
in another window; other URLs go to `browse-url'."
  (setq target (string-remove-suffix ">" (string-remove-prefix "<" target)))
  (cond
   ((string-prefix-p "#" target)
    (markdown-ts--follow-fragment (url-unhex-string (substring target 1))))
   ((and (string-match-p "\\`[a-z][a-z0-9+.-]*:" target)
         (not (string-prefix-p "file:" target)))
    (browse-url target))
   (t
    (let* ((name (decode-coding-string
                  (url-unhex-string
                   (replace-regexp-in-string "\\`file://\\(localhost\\)?" "" target))
                  'utf-8))
           (heading (when (string-match "#\\(.*\\)\\'" name)
                      (prog1 (match-string 1 name)
                        (setq name (substring name 0 (match-beginning 0))))))
           (line nil)
           (col nil))
      (when (string-match ":\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'" name)
        (setq line (match-string 1 name)
              col (match-string 2 name)
              name (substring name 0 (match-beginning 0))))
      (find-file-other-window (expand-file-name name))
      (claude-reader--goto-location line col heading)))))

(defun claude-reader--link-files (beg end)
  "Make the names of existing files between BEG and END into buttons.
Leave alone a Markdown link's destination, whose link text is the link.
Use overlays: font-lock manages the `button' text property."
  (save-excursion
    (goto-char beg)
    (while (re-search-forward claude-reader--file-regexp end t)
      (let ((start (match-beginning 1))
            (stop (match-end 0))
            (name (match-string-no-properties 1)))
        (unless (or (equal (buffer-substring-no-properties
                            (max (point-min) (- start 2)) start)
                           "](")
                    ;; The rest of a URL, as in https://host/path.
                    (eq (char-before start) ?:)
                    (not (string-match-p "[[:alnum:]]" name))
                    (not (file-exists-p (expand-file-name name))))
          (make-button start stop
                       'action (lambda (button)
                                 (claude-reader-open-link
                                  (button-get button 'claude-reader-target)))
                       'claude-reader-target (buffer-substring-no-properties start stop)
                       'face 'link
                       'follow-link t
                       'help-echo name))
        ;; The anchor before a name may be the end of the last match.
        (goto-char stop)))))

;; A Markdown link's own button calls `find-file' on its destination.
(define-advice markdown-ts--make-link-button
    (:around (make beg end url) claude-reader)
  "In a reader, open the link with `claude-reader-open-link'."
  (if (derived-mode-p 'claude-reader-mode)
      (make-text-button beg end
                        'action (lambda (_button) (claude-reader-open-link url))
                        'help-echo url)
    (funcall make beg end url)))

;;; Rendering

(defun claude-reader--insert-images (images labels)
  "Insert IMAGES, base64 data, each on its own line shown in place of LABELS."
  (seq-do-indexed
   (lambda (data i)
     (let ((beg (point))
           (image (ignore-errors
                    (create-image (base64-decode-string data) nil t
                                  :max-width claude-reader-image-max-width
                                  :max-height claude-reader-image-max-height))))
       (insert (or (nth i labels) "Image") "\n")
       (when image
         (let ((ov (make-overlay beg (1- (point)))))
           (overlay-put ov 'display image)
           (overlay-put ov 'face 'claude-reader-image)
           ;; Above the prompt's overlay, whose face would hide the box.
           (overlay-put ov 'priority 1)
           (overlay-put ov 'keymap image-map)))))
   images))

(defun claude-reader--prompt-label (text labels time)
  "Return the table of contents entry of a prompt.
TEXT is the prompt without image labels, LABELS its image labels and TIME
the ISO 8601 time it was sent."
  (concat (if time (format-time-string "%H:%M " (date-to-time time)) "")
          (truncate-string-to-width
           (if (string-empty-p text)
               (string-join labels " ")
             (replace-regexp-in-string "[ \t\n]+" " " text))
           claude-reader-toc-width nil nil "…")))

(defun claude-reader--insert-prompt (text images time)
  "Insert the user's prompt TEXT, and IMAGES in place of its [Image #N] labels.
Labels left in TEXT would be Markdown links without a target.  Mark the
prompt with its table of contents entry, as `claude-reader-prompt'.
TIME is the ISO 8601 time it was sent, shown dimmed above the prompt.
Return where the prompt's text starts, after the time."
  (let ((labels nil)
        (beg (point))
        (text-start nil))
    (when time
      (insert (format-time-string "%H:%M" (date-to-time time)) "\n")
      (overlay-put (make-overlay beg (point)) 'face 'claude-reader-done))
    (setq text (replace-regexp-in-string
                "\\[\\(Image #[0-9]+\\)\\]"
                (lambda (label)
                  (push (substring label 1 -1) labels)
                  "")
                text t t))
    (setq text (string-trim text))
    (unless (string-empty-p text)
      (insert (claude-reader--align-tables text) "\n"))
    (when (and images (not (string-empty-p text)))
      (insert "\n"))
    (setq labels (nreverse labels))
    (setq text-start (if time (save-excursion (goto-char beg) (line-beginning-position 2)) beg))
    (claude-reader--insert-images images labels)
    (put-text-property beg (point) 'claude-reader-prompt
                       (propertize (claude-reader--prompt-label text labels time)
                                   'face 'claude-reader-prompt))
    (push beg claude-reader--prompts)
    text-start))

(defun claude-reader--reply-label (text)
  "Return the table of contents entry of Claude's reply TEXT.
It is the first sentence, without bold and code markup, indented under
the prompt."
  (let* ((line (replace-regexp-in-string
                "\\*\\*\\|`" "" (car (split-string text "\n"))))
         (sentence (if (string-match "\\`.*?\\(?:。\\|[.!?]\\(?: \\|\\'\\)\\)" line)
                       (match-string 0 line)
                     line)))
    (propertize (concat "    " (truncate-string-to-width
                                (string-trim sentence)
                                claude-reader-toc-width nil nil "…"))
                'face 'claude-reader-toc-reply)))

;;; Table of contents

(defun claude-reader--prompt-starts ()
  "Return the start positions of the prompts in the buffer."
  (reverse claude-reader--prompts))

(defun claude-reader--header-line ()
  "Return the header line: the prompt at the top of the window, of how many.
While the prompt's start is above the window, also show the prompt, dimmed
and marked with an arrow, so it does not pass for the prompt itself."
  (let* ((top (window-start))
         (above (seq-drop-while (lambda (pos) (> pos top))
                                claude-reader--prompts))
         (count (format " %s/%d" (if above (length above) "-")
                        (length claude-reader--prompts))))
    (if (and above (< (car above) top))
        (concat count
                (propertize (concat "  ↑ " (replace-regexp-in-string
                                            "\\`[0-9]+:[0-9]+ " ""
                                            (substring-no-properties
                                             (get-text-property (car above)
                                                                'claude-reader-prompt))))
                            'face 'shadow))
      count)))

(defun claude-reader--imenu-index ()
  "Return an imenu index with the user's prompts and the last reply to each."
  (let ((starts (claude-reader--prompt-starts)) index)
    (while starts
      (let* ((pos (pop starts))
             (end (or (car starts) (point-max)))
             (next pos)
             (reply nil))
        (push (cons (get-text-property pos 'claude-reader-prompt) pos) index)
        (when claude-reader-toc-replies
          (while (setq next (text-property-not-all next end 'claude-reader-reply nil))
            (setq reply next
                  next (1+ next)))
          (when reply
            (let ((label (get-text-property reply 'claude-reader-reply))
                  (done (when-let* ((done (text-property-not-all
                                           pos end 'claude-reader-done nil)))
                          (get-text-property done 'claude-reader-done))))
              (when done
                (setq label (concat label (propertize (concat " · " done)
                                                      'face 'claude-reader-done))))
              (push (cons label reply) index))))))
    (nreverse index)))

(defun claude-reader--goto-prompt (n)
  "Move to the start of the Nth next prompt; with negative N, a previous one.
Past the last prompt, move to the end, where the window follows new
messages again."
  (let* ((starts (if (> n 0)
                     (seq-filter (lambda (pos) (> pos (point)))
                                 (claude-reader--prompt-starts))
                   (reverse (seq-filter (lambda (pos) (< pos (point)))
                                        (claude-reader--prompt-starts)))))
         (pos (nth (1- (abs n)) starts)))
    (cond
     (pos (goto-char pos)
          (recenter 0))
     ((> n 0) (goto-char (point-max))
              (recenter -1)
              (message "Latest message"))
     (t (user-error "No previous prompt")))))

(defun claude-reader-next-prompt (&optional n)
  "Move to the start of the Nth next prompt; with negative N, a previous one."
  (interactive "p")
  (claude-reader--goto-prompt (or n 1)))

(defun claude-reader-previous-prompt (&optional n)
  "Move to the start of the Nth previous prompt."
  (interactive "p")
  (claude-reader-next-prompt (- (or n 1))))

(defun claude-reader--insert-part (kind text &optional images time)
  "Insert the part TEXT of KIND at the end of the buffer.
IMAGES are a prompt's pasted images.  TIME is when a prompt was sent or
a turn was done, whose TEXT is its duration."
  (goto-char (point-max))
  ;; Consecutive tool lines form one list; any other part is its own block.
  (unless (or (bobp) (and (eq kind 'tool) (eq claude-reader--last-kind 'tool)))
    (insert "\n"))
  (when (and (eq kind 'prompt) (not (bobp)))
    (insert "* * *\n\n"))
  (let ((beg (point))
        (text-start nil))
    (pcase kind
      ('tool (insert "- " text "\n"))
      ('prompt (setq text-start (claude-reader--insert-prompt text images time)))
      ('done (insert (format "✓ %s · %s\n"
                             (format-time-string "%H:%M" (date-to-time time))
                             text))
             (put-text-property beg (1+ beg) 'claude-reader-done text))
      (_ (insert (claude-reader--align-tables text) "\n")
         ;; On the first character only, so each reply has its own mark.
         (put-text-property beg (1+ beg) 'claude-reader-reply
                            (claude-reader--reply-label text))))
    (claude-reader--apply-alignment beg (point))
    (unless (memq kind '(tool done))
      (claude-reader--link-files beg (point)))
    (pcase kind
      ('prompt (overlay-put (make-overlay text-start (point)) 'face 'claude-reader-prompt))
      ('tool (overlay-put (make-overlay beg (point)) 'face 'claude-reader-tool))
      ('done (overlay-put (make-overlay beg (point)) 'face 'claude-reader-done))))
  (setq claude-reader--last-kind kind))

(defun claude-reader--append-new ()
  "Append the transcript lines written since the last read."
  (pcase-let ((`(,lines . ,offset)
               (claude-reader--read-lines claude-reader--transcript
                                          claude-reader--offset)))
    (when lines
      (let ((following (seq-filter
                        (lambda (win) (= (window-point win) (point-max)))
                        (get-buffer-window-list nil nil t)))
            (inhibit-read-only t))
        (save-excursion
          (dolist (line lines)
            (pcase-dolist (`(,kind ,text ,images ,time)
                           (claude-reader--entry-parts (claude-reader--parse line)))
              (claude-reader--insert-part kind text images time))))
        (dolist (win following)
          (set-window-point win (point-max)))))
    (setq claude-reader--offset offset)))

(defun claude-reader--reset (transcript)
  "Show TRANSCRIPT from its start."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (delete-all-overlays))
  (setq claude-reader--transcript transcript
        claude-reader--offset 0
        claude-reader--last-kind nil
        claude-reader--prompts nil))

(defun claude-reader--update ()
  "Follow the terminal's session and append new transcript lines."
  (when-let* ((transcript (claude-reader--current-transcript))
              ((not (equal transcript claude-reader--transcript))))
    (claude-reader--reset transcript)
    (dolist (win (get-buffer-window-list nil nil t))
      (set-window-point win (point-max))))
  (when claude-reader--transcript
    ;; A file shorter than what was read was rewritten: read it again.
    (when (< (or (file-attribute-size (file-attributes claude-reader--transcript)) 0)
             claude-reader--offset)
      (claude-reader--reset claude-reader--transcript))
    (claude-reader--append-new)))

(defun claude-reader--tick ()
  "Update the reader buffers that are shown, and stop when none is left."
  (let ((readers (seq-filter (lambda (buf)
                               (eq (buffer-local-value 'major-mode buf)
                                   'claude-reader-mode))
                             (buffer-list))))
    (if (null readers)
        (progn (cancel-timer claude-reader--timer)
               (setq claude-reader--timer nil))
      (dolist (buf readers)
        (when (get-buffer-window buf t)
          (with-current-buffer buf
            (with-demoted-errors "claude-reader: %S"
              (claude-reader--update))))))))

;;; Commands

(defun claude-reader--buffer-for (terminal)
  "Return the reader buffer of the ghostel buffer TERMINAL, creating it if needed."
  (or (seq-find (lambda (buf)
                  (and (eq (buffer-local-value 'major-mode buf) 'claude-reader-mode)
                       (eq (buffer-local-value 'claude-reader--terminal buf)
                           terminal)))
                (buffer-list))
      (progn
        (unless (claude-reader--session-file terminal)
          (user-error "Claude Code is not running in this terminal"))
        (with-current-buffer (generate-new-buffer
                              (format "*Claude reader: %s*" (buffer-name terminal)))
          (claude-reader-mode)
          ;; After the mode: `kill-all-local-variables' would clear it.
          (setq claude-reader--terminal terminal)
          (current-buffer)))))

(defun claude-reader--display-above-terminal (reader)
  "Show READER above the selected terminal window, and return its window.
Split the window so that the terminal keeps `claude-reader-terminal-height'
rows.  Ghostel sizes the terminal by the body's pixel height over the
line height, so split pixelwise, without rounding to the frame's lines."
  (let* ((terminal (selected-window))
         (chrome (- (window-pixel-height terminal)
                    (window-body-height terminal t)))
         (body (* claude-reader-terminal-height (default-line-height)))
         (win (let ((window-resize-pixelwise t)
                    ;; The reader and the terminal alone in a new combination,
                    ;; so that deleting the reader gives its space to the
                    ;; terminal, not to a window above.
                    (window-combination-limit t))
                (split-window terminal (+ chrome body) 'above t))))
    (set-window-buffer win reader)
    ;; So that `quit-window' deletes the window, giving the terminal its
    ;; space.  The new window first showed the terminal: forget it, or
    ;; `quit-window' would switch back to it, as to a previous buffer.
    (set-window-prev-buffers win nil)
    (display-buffer-record-window 'window win reader)
    win))

;;;###autoload
(defun claude-reader-toggle ()
  "Show or hide the Claude Code messages of this ghostel terminal.
In a reader buffer, hide it."
  (interactive)
  (if (derived-mode-p 'claude-reader-mode)
      (quit-window)
    (unless (derived-mode-p 'ghostel-mode)
      (user-error "Not in a ghostel buffer"))
    (let ((buf (claude-reader--buffer-for (current-buffer))))
      (if-let* ((win (get-buffer-window buf)))
          (delete-window win)
        (with-current-buffer buf (claude-reader--update))
        (when-let* ((win (if claude-reader-terminal-height
                             (claude-reader--display-above-terminal buf)
                           (display-buffer buf claude-reader-display-action))))
          ;; Start at the latest message, following new ones.
          (set-window-point win (with-current-buffer buf (point-max))))
        (unless claude-reader--timer
          (setq claude-reader--timer
                (run-with-timer claude-reader-interval claude-reader-interval
                                #'claude-reader--tick)))))))

(defun claude-reader-select-terminal ()
  "Select the window of this reader's terminal, showing the terminal if needed."
  (interactive)
  (let ((terminal claude-reader--terminal))
    (unless (buffer-live-p terminal)
      (user-error "The terminal of this reader is gone"))
    (if-let* ((win (get-buffer-window terminal)))
        (select-window win)
      (pop-to-buffer terminal))))

(defun claude-reader-refresh ()
  "Show the transcript again from its start."
  (interactive)
  (claude-reader--reset claude-reader--transcript)
  (setq claude-reader--session-mtime nil)
  (claude-reader--update))

(provide 'claude-reader)
;;; claude-reader.el ends here
