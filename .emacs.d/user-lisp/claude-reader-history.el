;;; claude-reader-history.el --- Find past Claude Code sessions -*- lexical-binding: t; -*-

;;; Commentary:

;; Lists and searches the Claude Code sessions of all projects, and shows the
;; chosen session in a reader, a buffer of claude-reader.el.
;;
;; The search has no index.  Ripgrep finds the transcript lines that contain
;; the longest of the words typed.  The word can be in a part of the line that
;; the reader does not show, so Emacs then parses the lines found, and looks for
;; all the words in the text of the messages.
;;
;; The list previews the whole conversation of the selected session.  A long
;; conversation takes time to load, so typing a key interrupts the preview.

;;; Code:

(require 'claude-reader)
(require 'seq)
(require 'subr-x)

(declare-function consult--buffer-preview "consult")
(declare-function consult--dynamic-collection "consult")
(declare-function consult--lookup-candidate "consult")
(declare-function consult--read "consult")
(declare-function consult--tofu-append "consult")

(defcustom claude-reader-history-max-matches 500
  "The number of matching messages after which a search stops.
The newest sessions are searched first, and side questions after all others."
  :type 'natnum
  :group 'claude-reader)

(defvar claude-reader-history--list-history nil)
(defvar claude-reader-history--search-history nil)
(defvar claude-reader-history--id-history nil)

(defvar claude-reader-history--shown nil
  "During a search, a hash table from transcripts to the messages to show.
Each value is a hash table whose keys are the uuids of the messages.")

;;; Ripgrep

(defun claude-reader-history--root ()
  (expand-file-name "projects/" claude-reader-directory))

(defun claude-reader-history--rg (files &rest args)
  "Insert what ripgrep prints with ARGS for FILES, or all transcripts if nil.
Each line starts with the name of the file and a NUL character."
  (let ((default-directory (claude-reader-history--root))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (apply #'call-process "rg" nil '(t nil) nil
           "--no-config" "--no-ignore" "--no-heading" "--with-filename" "--null"
           "--no-line-number" "--color=never"
           ;; A crash can leave NUL bytes in a transcript.  Without this option,
           ;; ripgrep would take the transcript for a binary file, and not print
           ;; the lines found.
           "--text"
           ;; Search ".", not the name of the projects directory.  If the
           ;; projects directory is a symlink, ripgrep finds no file for the glob
           ;; under that name.
           (append args (if files (cons "--" files) '("--glob=/*/*.jsonl" "--" "."))))))

(defun claude-reader-history--each-line (function)
  "Call FUNCTION with the file name of each line of ripgrep's output.
The current buffer holds the output of `claude-reader-history--rg'.  Point is
after the file name during the call."
  (goto-char (point-min))
  (let ((root (claude-reader-history--root))
        (name nil)
        (file nil))
    (while (not (eobp))
      (let ((next (pos-bol 2)))
        (when (search-forward "\0" next t)
          (let ((found (buffer-substring-no-properties (pos-bol) (1- (point)))))
            ;; `expand-file-name' is slow.  The lines of a file are together, so
            ;; one call for each file is enough.
            (unless (equal found name)
              (setq name found
                    file (expand-file-name name root))))
          (funcall function file))
        (goto-char next)))))

;;; Sessions

(defun claude-reader-history--titles (files)
  "Return a hash table from transcripts to titles.
Read only the transcripts FILES, or all if nil.  A title is (RANK . TEXT),
as in `claude-reader--newer-title'."
  (let ((titles (make-hash-table :test #'equal)))
    (with-temp-buffer
      (claude-reader-history--rg
       files "--regexp=^\\{\"type\":\"(custom-title|ai-title|last-prompt)\"")
      ;; A long session has hundreds of titles, and parsing all of them is slow.
      ;; Reverse the lines, to read the newest title first.  An older title is
      ;; then parsed only if its type ranks higher than the title already found.
      (unless (bobp)
        (reverse-region (point-min) (point-max)))
      (claude-reader-history--each-line
       (lambda (file)
         (when-let* (((looking-at "{\"type\":\"\\([^\"]+\\)\""))
                     (title (gethash file titles '(0)))
                     ((> (claude-reader--title-rank (match-string 1)) (car title)))
                     (entry (ignore-errors (claude-reader--parse-entry))))
           (puthash file (claude-reader--newer-title title entry) titles)))))
    titles))

(defun claude-reader-history--directories (files)
  "Return a hash table from transcripts to the directory each started in.
Read only the transcripts FILES, or all if nil."
  (let ((directories (make-hash-table :test #'equal)))
    (with-temp-buffer
      (claude-reader-history--rg
       files "--max-count=1" "--only-matching" "--regexp=\"cwd\":\"([^\"\\\\\\x00]|\\\\.)*\"")
      (claude-reader-history--each-line
       (lambda (file)
         (unless (gethash file directories)
           (search-forward ":")
           (puthash file (json-parse-buffer) directories)))))
    directories))

(defun claude-reader-history--last-reply (file)
  "Return (TIME . TOTAL) for Claude's last message in FILE.
TIME is the timestamp of the message, a string.  TOTAL is the number of tokens
in the context, from an earlier message if the last message does not have the
number.  TIME or TOTAL is nil if not found."
  (let* ((size (file-attribute-size (file-attributes file)))
         (start size)
         (length 65536)
         (time nil)
         (total nil))
    ;; Read only the end of FILE first, because reading a long transcript is
    ;; slow.  If the end does not have the number of tokens, read more.  Claude
    ;; Code can write a prompt_snapshot entry of hundreds of kilobytes after the
    ;; last message.
    (while (and (null total) (> start 0))
      (setq start (max 0 (- size length))
            length (* 4 length))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil start size)
        (goto-char (point-max))
        (while (and (null total) (search-backward "\"type\":\"assistant\"" nil t))
          (forward-line 0)
          (when-let* ((entry (ignore-errors
                               (save-excursion (claude-reader--parse-entry))))
                      ;; The text read can start in the middle of a line.  The
                      ;; rest of the line can be valid JSON, such as a number,
                      ;; without being an entry.
                      ((consp entry))
                      ((equal (alist-get 'type entry) "assistant")))
            (setq time (or time (alist-get 'timestamp entry))
                  total (cdr (claude-reader--entry-context entry)))))))
    (cons time total)))

(defun claude-reader-history--sessions (&optional files)
  "Return the sessions of the transcripts FILES, or all if nil, newest first.
Each session is a plist with :file, :time, :title, :directory and :context.
The :time is when Claude last replied, or the modification time of the file if
Claude never did.  The :context is the number of tokens in the context, or nil
if unknown.  If there are no sessions, return nil, or signal an error if FILES
is nil."
  (let ((titles (claude-reader-history--titles files))
        (sessions nil))
    (maphash
     (lambda (file directory)
       (when-let* ((attributes (file-attributes file))
                   ;; Skip the transcripts of subagents.  Older versions of
                   ;; Claude Code kept them next to the other transcripts.
                   ((not (string-prefix-p "agent-" (file-name-nondirectory file)))))
         (pcase-let ((`(,time . ,total) (claude-reader-history--last-reply file)))
           (push (list :file file
                       ;; Use the time of Claude's last message, to show when
                       ;; the conversation last continued.  The modification
                       ;; time of the file can be later, because Claude Code
                       ;; also writes to a transcript when the user resumes a
                       ;; session and exits without sending a prompt.  The
                       ;; user's last entry can also be later, for example
                       ;; /exit.
                       :time (if time
                                 (date-to-time time)
                               (file-attribute-modification-time attributes))
                       :title (or (cdr (gethash file titles))
                                  "(untitled)")
                       :directory directory
                       :context total)
                 sessions))))
     (claude-reader-history--directories files))
    (or (sort sessions :key (lambda (session) (plist-get session :time))
              :lessp #'time-less-p :reverse t)
        (unless files (user-error "No sessions found")))))

(defun claude-reader-history--time (session)
  (format-time-string "%Y-%m-%d %H:%M" (plist-get session :time)))

(defun claude-reader-history--project (session)
  (file-name-nondirectory (directory-file-name (plist-get session :directory))))

(defun claude-reader-history--open (session)
  (claude-reader-open-transcript
   (plist-get session :file)
   (plist-get session :directory)))

(defun claude-reader-history--session-line (session width)
  (concat (propertize (claude-reader-history--time session) 'face 'shadow)
          "  "
          (propertize (truncate-string-to-width
                       (claude-reader-history--project session) width nil ?\s "…")
                      'face 'font-lock-keyword-face)
          (propertize
           (format "  %5s  "
                   (if-let* ((total (plist-get session :context)))
                       (file-size-human-readable total 'si)
                     ""))
           'face 'shadow)
          (plist-get session :title)))

;;; Preview

(defvar claude-reader-history--interruptions 0
  "How many previews were interrupted.")

(defun claude-reader-history--lookup (&rest args)
  "Return the session that `consult--lookup-candidate' finds with ARGS.
The number of interrupted previews is added as :interruptions."
  ;; Consult does not preview the same candidate twice in a row, even if the
  ;; first preview was interrupted.  Add the number of interruptions, so that
  ;; the candidate is different after an interrupted preview.
  (when-let* ((session (apply #'consult--lookup-candidate args)))
    `(,@session :interruptions ,claude-reader-history--interruptions)))

(defun claude-reader-history--preview-buffer (session)
  "Return a new reader of SESSION, or nil if typing interrupted the loading."
  (let ((buffer (claude-reader--transcript-buffer (plist-get session :file)
                                                  (plist-get session :directory)))
        (done nil))
    (unwind-protect
        (with-current-buffer buffer
          (while-no-input
            (claude-reader--update)
            (goto-char (point-max))
            (setq done t)))
      (unless done
        (setq claude-reader-history--interruptions
              (1+ claude-reader-history--interruptions))
        (kill-buffer buffer)))
    (and done buffer)))

(defun claude-reader-history--reader (session)
  "Return the reader that opening SESSION would reuse, or nil."
  (let* ((file (plist-get session :file))
         (terminal (claude-reader--session-terminal (file-name-base file))))
    (or (and terminal (claude-reader-terminal-reader terminal))
        (claude-reader--past-reader file))))

(defun claude-reader-history--state ()
  "Return a Consult state function that previews sessions in readers."
  (let ((preview (consult--buffer-preview))
        (made nil))
    (lambda (action session)
      (pcase action
        ('preview
         (let ((buffer (and session
                            (or (claude-reader-history--reader session)
                                (car (push (claude-reader-history--preview-buffer session)
                                           made))))))
           ;; If typing interrupted the new preview, keep showing the previous
           ;; preview.
           (when (or buffer (null session))
             (funcall preview 'preview buffer))
           (when-let* ((window (and buffer (get-buffer-window buffer))))
             (claude-reader--scroll-to-end window))))
        ('return
         (funcall preview 'return nil)
         ;; Keep the preview of the chosen session, because opening the session
         ;; shows the same buffer.
         (let ((chosen (and session (claude-reader-history--reader session))))
           (dolist (buffer made)
             (when (and (buffer-live-p buffer) (not (eq buffer chosen)))
               (kill-buffer buffer)))))
        (_ (funcall preview action nil))))))

;;; Search

(defun claude-reader-history--shown-p (uuid file)
  "Return non-nil if the reader of FILE shows the message UUID.
The reader does not show the messages that the user discarded by rewinding."
  (gethash uuid
           (with-memoization (gethash file claude-reader-history--shown)
             (let* ((size (file-attribute-size (file-attributes file)))
                    (entries (car (claude-reader--read-entries file 0 size)))
                    (parents (car (claude-reader--branch-parents entries nil)))
                    (uuids (make-hash-table :test #'equal)))
               (dolist (entry (claude-reader--current-entries entries parents) uuids)
                 (puthash (alist-get 'uuid entry) t uuids))))))

(defun claude-reader-history--message (entry)
  "Return the part of ENTRY that is a message of the user or Claude, or nil."
  (seq-find (lambda (part) (memq (car part) '(prompt text)))
            (claude-reader--entry-parts entry)))

(defun claude-reader-history--search-files (files words)
  "Return the messages in FILES that have all of WORDS, in the order of FILES.
Each message is (FILE UUID KIND TEXT), where KIND is `prompt' for a message of
the user, and `text' for one of Claude."
  (let ((case-fold-search (claude-reader--ignore-case-p words))
        (longest (car (sort words :key #'length :reverse t)))
        (found nil))
    (with-temp-buffer
      (claude-reader-history--rg
       files "--fixed-strings" (if case-fold-search "--ignore-case" "--case-sensitive")
       ;; Transcripts are JSON, so search for the word as JSON escapes it, but
       ;; without the quotes that `json-serialize' puts around the word.
       (concat "--regexp=" (substring (decode-coding-string (json-serialize longest)
                                                            'utf-8)
                                      1 -1)))
      (claude-reader-history--each-line
       (lambda (file)
         (unless (or (looking-at-p "{\"type\":\"api-request")
                     (save-excursion (search-forward "\"tool_use_id\":" (pos-eol) t)))
           (when-let* ((entry (ignore-errors (claude-reader--parse-entry)))
                       (message (claude-reader-history--message entry))
                       (text (plist-get (cdr message) :text))
                       ((seq-every-p (lambda (word)
                                       (string-match-p (regexp-quote word) text))
                                     words))
                       (uuid (alist-get 'uuid entry))
                       ((claude-reader-history--shown-p uuid file)))
             (push (list file uuid (car message) text) found))))))
    ;; Ripgrep reads the files in parallel, so the output may not be in the
    ;; order of FILES.
    (sort (nreverse found)
          :key (lambda (match) (seq-position files (car match))))))

(defun claude-reader-history--match-line (kind text words)
  (let* ((case-fold-search (claude-reader--ignore-case-p words))
         (regexp (regexp-opt words))
         (start (max 0 (- (string-match regexp text) 30)))
         (line (concat (if (> start 0) "…" "")
                       (string-clean-whitespace
                        (substring text start (min (length text) (+ start 200)))))))
    (concat (if (eq kind 'prompt)
                (propertize "❯ " 'face 'claude-reader-prompt)
              "● ")
            (replace-regexp-in-string
             regexp (lambda (word) (propertize word 'face 'match)) line t t))))

(defun claude-reader-history--group (candidate transform)
  (if transform
      candidate
    (let ((session (car (get-text-property 0 'consult--candidate candidate))))
      (format "%s  %s  %s"
              (claude-reader-history--time session)
              (claude-reader-history--project session)
              (plist-get session :title)))))

(defun claude-reader-history--btw-p (session)
  (string-prefix-p claude-reader--btw-prefix (plist-get session :title)))

(defun claude-reader-history--search (sessions input callback)
  "Search SESSIONS for the words in INPUT, and pass the candidates to CALLBACK.
CALLBACK is called for every 20 sessions, with the candidates found in them."
  (when-let* ((words (split-string input nil t)))
    (let ((count 0)
          (seen (make-hash-table :test #'equal))
          ;; The transcript of a side question (/btw) starts with copies of
          ;; another session's messages, with the same uuids.  Search the side
          ;; questions last, so that the original messages are found first,
          ;; and the copies can be left out.
          (sessions (sort sessions
                          :key (lambda (session)
                                 (if (claude-reader-history--btw-p session) 1 0)))))
      (while (and sessions (< count claude-reader-history-max-matches))
        (let* ((batch (mapcar (lambda (session) (cons (plist-get session :file) session))
                              (seq-take sessions 20)))
               (matches (seq-remove
                         (pcase-lambda (`(,file ,uuid . ,_))
                           (if (gethash uuid seen)
                               (claude-reader-history--btw-p (cdr (assoc file batch)))
                             (puthash uuid t seen)
                             nil))
                         (claude-reader-history--search-files (mapcar #'car batch) words))))
          (setq sessions (seq-drop sessions 20))
          (funcall callback
                   (mapcar
                    (pcase-lambda (`(,file ,uuid ,kind ,text))
                      (setq count (1+ count))
                      ;; Consult finds the chosen candidate by its text.  Add an
                      ;; invisible suffix, to tell apart messages that have the
                      ;; same text.
                      (consult--tofu-append
                       (propertize (claude-reader-history--match-line kind text words)
                                   'consult--candidate
                                   (list (cdr (assoc file batch)) uuid words))
                       count))
                    (seq-take matches (- claude-reader-history-max-matches count)))))))))

;;; Commands

(defun claude-reader-history--candidates (sessions &optional id)
  "Return a Consult candidate for each of SESSIONS.
If ID, a part of the session ids, is non-nil, also show the session ids, with ID
highlighted."
  (let ((width (min 24 (apply #'max 0 (mapcar (lambda (session)
                                                (string-width
                                                 (claude-reader-history--project session)))
                                              sessions)))))
    (seq-map-indexed
     (lambda (session i)
       (consult--tofu-append
        (propertize
         (concat (and id
                      (concat (string-replace
                               id (propertize id 'face 'match)
                               (file-name-base (plist-get session :file)))
                              "  "))
                 (claude-reader-history--session-line session width))
         'consult--candidate session)
        i))
     sessions)))

(defun claude-reader-history--find (files input)
  "Return candidates for those of the transcripts FILES whose ids contain INPUT.
Ignore whitespace around INPUT."
  (when-let* ((id (string-trim input))
              ((not (string-empty-p id)))
              (found (seq-filter (lambda (file)
                                   (string-search id (file-name-base file)))
                                 files)))
    (claude-reader-history--candidates (claude-reader-history--sessions found) id)))

(defun claude-reader-history--choose (collection &rest options)
  "Choose a session from COLLECTION with previews, and show it in a reader.
OPTIONS are more options for `consult--read'."
  (claude-reader-history--open
   (apply #'consult--read collection
          :lookup #'claude-reader-history--lookup
          :state (claude-reader-history--state)
          :preview-key '(:debounce 0.3 any)
          :require-match t
          :sort nil
          options)))

;;;###autoload
(defun claude-reader-history ()
  "Choose a Claude Code session of any project, and show it in a reader."
  (interactive)
  (require 'consult)
  (claude-reader-history--choose
   (claude-reader-history--candidates (claude-reader-history--sessions))
   :prompt "Session: "
   :history 'claude-reader-history--list-history))

;;;###autoload
(defun claude-reader-find-session ()
  "Choose a Claude Code session of any project by id, and show it in a reader.
Type at least two characters from any part of the id.
\\<minibuffer-local-map>\\[next-history-element] inserts the id that was at point, if any."
  (interactive)
  (require 'consult)
  (let ((files (file-expand-wildcards
                (expand-file-name "*/*.jsonl" (claude-reader-history--root)))))
    (claude-reader-history--choose
     (consult--dynamic-collection
         ;; Use a function of one argument, to return the candidates.  Consult
         ;; would also pass a callback to the result of `apply-partially',
         ;; because the result accepts any number of arguments.
         (lambda (input) (claude-reader-history--find files input))
       :min-input 2)
     :prompt "Session id: "
     :history '(:input claude-reader-history--id-history)
     :add-history (thing-at-point 'uuid))))

;;;###autoload
(defun claude-reader-history-search ()
  "Search the messages of all Claude Code sessions, and show the chosen message.
A message matches if it has all the words typed.  Tool output is not searched."
  (interactive)
  (require 'consult)
  (let ((sessions (claude-reader-history--sessions))
        (claude-reader-history--shown (make-hash-table :test #'equal)))
    (pcase-let ((`(,session ,uuid ,words)
                 (consult--read
                  (consult--dynamic-collection
                      (apply-partially #'claude-reader-history--search sessions))
                  :prompt (format "Search sessions (newest %d matches): "
                                  claude-reader-history-max-matches)
                  :lookup #'consult--lookup-candidate
                  :history '(:input claude-reader-history--search-history)
                  :require-match t
                  :group #'claude-reader-history--group
                  :sort nil)))
      (claude-reader-history--open session)
      (unless (claude-reader-goto-message uuid words)
        (message "This message is no longer in the session")))))

(provide 'claude-reader-history)
;;; claude-reader-history.el ends here
