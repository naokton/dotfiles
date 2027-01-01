;;; claude-reader-history-test.el --- Tests for claude-reader-history -*- lexical-binding: t; -*-

;;; Commentary:

;; They need ripgrep, and the helpers of claude-reader-test.el, which says how
;; to run them.

;;; Code:

(require 'claude-reader-test)
(require 'claude-reader-history)

(defmacro claude-reader-history-test--with-files (files &rest body)
  "Evaluate BODY with the transcripts FILES, lists (NAME LINE...).
NAME is relative to the projects directory."
  (declare (indent 1) (debug t))
  `(let* ((claude-reader-directory
           (file-name-as-directory (make-temp-file "claude-reader-history" t)))
          (claude-reader-history--shown (make-hash-table :test #'equal)))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,lines) ,files)
             (let ((file (expand-file-name (concat "projects/" name)
                                           claude-reader-directory))
                   (coding-system-for-write 'utf-8-unix))
               (make-directory (file-name-directory file) t)
               (with-temp-file file
                 (dolist (line lines)
                   (insert (if (multibyte-string-p line)
                               line
                             (decode-coding-string line 'utf-8)))))))
           ,@body)
       (dolist (buf (claude-reader--buffers))
         (when (string-prefix-p claude-reader-directory
                                (or (buffer-local-value 'claude-reader--transcript buf) ""))
           (kill-buffer buf)))
       (delete-directory claude-reader-directory t))))

(defun claude-reader-history-test--line (&rest fields)
  (concat (json-serialize fields) "\n"))

(defun claude-reader-history-test--directory (directory)
  "Return the first entry of a session started in DIRECTORY."
  (claude-reader-test--entry "attachment" "a" nil nil `(cwd . ,directory)))

(defun claude-reader-history-test--texts (&rest words)
  (mapcar (lambda (match) (nth 3 match))
          (claude-reader-history--search-files
           (mapcar (lambda (session) (plist-get session :file))
                   (claude-reader-history--sessions))
           words)))

(ert-deftest claude-reader-history-test-sessions ()
  "Sessions are listed by Claude's last message, with a name before other titles."
  (claude-reader-history-test--with-files
      (list (list "-w-old/1.jsonl"
                  (claude-reader-history-test--directory "/w/old")
                  (claude-reader-test--done "1" "a" "2026-01-01T10:00:00")
                  (claude-reader-test--done "2" "1" "2026-01-02T10:00:00")
                  ;; As when the session is only resumed and left.
                  (claude-reader-test--command "3" "2" "/exit" "2026-01-04T10:00:00")
                  (claude-reader-history-test--line
                   '(type . "custom-title") '(customTitle . "名前"))
                  (claude-reader-history-test--line
                   '(type . "ai-title") '(aiTitle . "generated")))
            (list "-w-new/2.jsonl"
                  (claude-reader-history-test--directory "/w/new")
                  (claude-reader-test--done "1" "a" "2026-01-03T10:00:00")
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(lastPrompt . "one"))
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(lastPrompt . "two\nlines"))
                  ;; As after a rewind.
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(leafUuid . "0")))
            (list "-w-new/agent-3.jsonl"
                  (claude-reader-history-test--directory "/w/new"))
            (list "-w-new/2/subagents/agent-4.jsonl"
                  (claude-reader-history-test--directory "/w/new"))
            (list "-w-new/5.jsonl"
                  (claude-reader-history-test--line '(type . "mode"))))
    (should (equal (mapcar (lambda (session)
                             (list (claude-reader-history--project session)
                                   (plist-get session :title)
                                   (format-time-string
                                    "%F %T" (plist-get session :time) t)))
                           (claude-reader-history--sessions))
                   '(("new" "two lines" "2026-01-03 10:00:00")
                     ("old" "名前" "2026-01-02 10:00:00"))))))

(ert-deftest claude-reader-history-test-empty-title ()
  "An empty title, which Claude Code also writes, does not hide an earlier one."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-history-test--line
                   '(type . "custom-title") '(customTitle . "older"))
                  (claude-reader-history-test--line
                   '(type . "custom-title") '(customTitle . "newer"))
                  (claude-reader-history-test--line
                   '(type . "custom-title") '(customTitle . ""))
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(lastPrompt . "prompt"))))
    (should (equal (plist-get (car (claude-reader-history--sessions)) :title)
                   "newer"))))

(ert-deftest claude-reader-history-test-last-reply ()
  "The time is from Claude's last message, the context from the last with one."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-test--done "1" nil "10:00:00" nil '((input_tokens . 1)))
                  (claude-reader-test--prompt "2" "1" "one")
                  (claude-reader-test--done "3" "2" "10:01:00" nil
                                            '((input_tokens . 10)
                                              (cache_read_input_tokens . 27000)
                                              (output_tokens . 990)))
                  ;; An API error is recorded with no tokens.
                  (claude-reader-test--done "4" "3" "10:02:00" nil '((input_tokens . 0)))
                  ;; Claude Code can write a long entry after the last message.
                  (claude-reader-test--prompt
                   "5" "4" (concat "\"usage\":{" (make-string 100000 ?あ))))
            (list "-w/2.jsonl"
                  (claude-reader-test--prompt "1" nil "no reply"))
            ;; The read of only the file's end starts among the 5s, so its first
            ;; line parses as a number.
            (list "-w/3.jsonl"
                  (claude-reader-history-test--line
                   `(message . ((content . ,(string-join (make-list 50000 "5") " "))
                                (usage . ((input_tokens . 7)))))
                   '(type . "assistant") '(timestamp . "time"))))
    (let ((default-directory (claude-reader-history--root)))
      (should (equal (claude-reader-history--last-reply "-w/1.jsonl")
                     '("2026-01-01T10:02:00.000Z" . 28000)))
      (should (equal (claude-reader-history--last-reply "-w/2.jsonl") '(nil)))
      (should (equal (claude-reader-history--last-reply "-w/3.jsonl") '("time" . 7))))))

(defmacro claude-reader-history-test--with-previews (&rest body)
  "Evaluate BODY with `sessions', two, and `state', their preview function.
`shown' is a list of the buffers previewed, the most recent first."
  (declare (indent 0) (debug t))
  `(claude-reader-history-test--with-files
       (mapcar (lambda (i)
                 (list (format "-w/%d.jsonl" i)
                       (claude-reader-history-test--directory "/w")
                       (claude-reader-test--prompt "1" "a" "prompt")))
               '(1 2))
     (let ((sessions (claude-reader-history--sessions))
           (shown nil))
       (cl-letf (((symbol-function 'consult--buffer-preview)
                  (lambda () (lambda (action buffer)
                               (when (eq action 'preview) (push buffer shown))))))
         (let ((state (claude-reader-history--state)))
           ,@body)))))

(ert-deftest claude-reader-history-test-preview ()
  "A preview is made once, and only the chosen session's stays at the end."
  (claude-reader-history-test--with-previews
    (dolist (i '(0 1 0))
      (funcall state 'preview (nth i sessions)))
    (pcase-let ((`(,again ,second ,first) shown))
      (should (eq again first))
      (funcall state 'preview nil)
      (should-not (car shown))
      (funcall state 'return (car sessions))
      (should (buffer-live-p first))
      (should-not (buffer-live-p second)))))

(ert-deftest claude-reader-history-test-preview-of-left-session ()
  "A terminal's reader previews the session that the terminal runs now."
  (claude-reader-history-test--with-previews
    (claude-reader-history--open (car sessions))
    (let ((reader (current-buffer))
          (terminal (generate-new-buffer "terminal")))
      (unwind-protect
          (progn
            (setq claude-reader--terminal terminal)
            (funcall state 'preview (car sessions))
            (should-not (eq (car shown) reader))
            ;; The terminal now runs the second one; its reader still shows
            ;; the first.
            (cl-letf (((symbol-function 'claude-reader--session-terminal)
                       (lambda (_) terminal)))
              (funcall state 'preview (cadr sessions)))
            (should (eq (car shown) reader)))
        (setq claude-reader--terminal nil)
        (kill-buffer terminal)))))

(ert-deftest claude-reader-history-test-preview-interrupted ()
  "An interrupted preview is not shown, and is made when asked for again."
  (claude-reader-history-test--with-previews
    (let ((buffers (claude-reader--buffers))
          (lookup (lambda ()
                    (cl-letf (((symbol-function 'consult--lookup-candidate) #'identity))
                      (claude-reader-history--lookup (car sessions)))))
          (session nil))
      (setq session (funcall lookup))
      (should (equal session (funcall lookup)))
      (cl-letf (((symbol-function 'claude-reader--update)
                 ;; As `while-no-input' does when the user types.
                 (lambda () (throw throw-on-input t))))
        (funcall state 'preview session))
      (should-not shown)
      (should (equal (claude-reader--buffers) buffers))
      (should-not (equal session (funcall lookup)))
      (funcall state 'preview (funcall lookup))
      (should (buffer-live-p (car shown)))
      (funcall state 'return nil)
      (should-not (buffer-live-p (car shown))))))

(ert-deftest claude-reader-history-test-find ()
  "A part of an id finds its sessions, not one that has it only in the title."
  (claude-reader-history-test--with-files
      (append (mapcar (lambda (id)
                        (list (format "-w/%s.jsonl" id)
                              (claude-reader-history-test--directory "/w")
                              (claude-reader-history-test--line
                               '(type . "custom-title") '(customTitle . "12ab"))))
                      '("12ab" "34ab" "56cd"))
              ;; Neither is in the list of sessions.
              (list (list "-w/78ef.jsonl"
                          (claude-reader-history-test--line '(type . "mode")))
                    (list "-w/agent-90ef.jsonl"
                          (claude-reader-history-test--directory "/w"))))
    (cl-letf* (((symbol-function 'consult--tofu-append) (lambda (line _) line))
               (files (directory-files
                       (expand-file-name "-w" (claude-reader-history--root)) t "jsonl"))
               (find (lambda (input)
                       (sort (mapcar (lambda (line) (substring line 0 4))
                                     (claude-reader-history--find files input))))))
      (should (equal (funcall find "ab ") '("12ab" "34ab")))
      (should (equal (funcall find "56cd") '("56cd")))
      (dolist (input '("ef" "[a" " "))
        (should-not (funcall find input)))
      (let ((line (car (claude-reader-history--find files "2a"))))
        (should (equal (text-property-any 0 4 'face 'match line) 1))
        (should-not (text-property-any 3 (length line) 'face 'match line))))))

(ert-deftest claude-reader-history-test-search-messages-only ()
  "Only what the user and Claude wrote matches, with all the words."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w/needle")
                  (claude-reader-history-test--line
                   '(type . "api-request-blob")
                   '(message . ((role . "user") (content . "needle in a request"))))
                  (claude-reader-test--prompt "1" "a" "A needle と \"引用\"")
                  (claude-reader-test--tool "2" "1" "needle in a tool")
                  (claude-reader-test--entry
                   "user" "3" "2" nil
                   '(message . ((content . [((type . "tool_result") (tool_use_id . "t")
                                             (content . "needle in a result"))]))))
                  (claude-reader-test--reply "4" "3" "Found the Needle")))
    (should (equal (claude-reader-history-test--texts "needle")
                   '("A needle と \"引用\"" "Found the Needle")))
    (should (equal (claude-reader-history-test--texts "Needle") '("Found the Needle")))
    (should (equal (claude-reader-history-test--texts "\"引用\"" "needle")
                   '("A needle と \"引用\"")))
    (should-not (claude-reader-history-test--texts "needle" "content"))))

(ert-deftest claude-reader-history-test-search-skips-branches-left ()
  "A message left by editing a prompt is not found."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "first needle")
                  (claude-reader-test--reply "2" "1" "ok")
                  (claude-reader-test--prompt "3" "2" "left needle")
                  (claude-reader-test--reply "4" "3" "ok")
                  (claude-reader-test--prompt "5" "2" "new needle")))
    (should (equal (claude-reader-history-test--texts "needle")
                   '("first needle" "new needle")))))

(ert-deftest claude-reader-history-test-nul-bytes ()
  "A transcript with NUL bytes, as after a crash, is listed and searched."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (concat "{\"cwd\":\"/w" (make-string 200 0) "{\"type\":\"mode\"}\n")
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "one needle")
                  (concat (make-string 200 0) "\n")
                  (claude-reader-test--prompt "2" "1" "two needle")))
    (should (equal (claude-reader-history-test--texts "needle")
                   '("one needle" "two needle")))))

(ert-deftest claude-reader-history-test-search-order ()
  "Matches follow the order of the files searched."
  (claude-reader-history-test--with-files
      (mapcar (lambda (i)
                (list (format "-w/%02d.jsonl" i)
                      (claude-reader-history-test--directory "/w")
                      (claude-reader-test--prompt "1" "a" (format "needle %d a" i))
                      (claude-reader-test--done
                       "2" "1" (format "10:%02d:00" (- 59 i))
                       `((type . "text") (text . ,(format "needle %d b" i))))))
              (number-sequence 1 12))
    (should (equal (claude-reader-history-test--texts "needle")
                   (mapcan (lambda (i) (list (format "needle %d a" i)
                                             (format "needle %d b" i)))
                           (number-sequence 1 12))))))

(ert-deftest claude-reader-history-test-search-forks ()
  "Side questions' copies of a message are not listed, but other forks' are."
  (claude-reader-history-test--with-files
      (append
       (mapcar (lambda (i)
                 (list (format "-w/%d.jsonl" i)
                       (claude-reader-history-test--directory "/w")
                       (claude-reader-test--prompt "1" "a" "needle")
                       (claude-reader-test--done "2" "1" (format "10:%02d:00" (- 59 i)))))
               '(40 50))
       (mapcar (lambda (i)
                 (list (format "-w/fork%d.jsonl" i)
                       (claude-reader-history-test--directory "/w")
                       (claude-reader-history-test--line
                        '(type . "custom-title") '(customTitle . "btw: why?"))
                       (claude-reader-test--prompt "1" "a" "needle")
                       (claude-reader-test--prompt (format "q%d" i) "1" "why needle?")
                       (claude-reader-test--done "2" "1" (format "10:%02d:00" (- 59 i)))))
               ;; More than are searched at a time.
               (number-sequence 1 21)))
    (let ((matches nil))
      (cl-letf (((symbol-function 'consult--tofu-append) (lambda (line _) line)))
        (claude-reader-history--search
         (claude-reader-history--sessions) "needle"
         (lambda (batch)
           (dolist (match batch)
             (pcase-let ((`(,session ,uuid . ,_)
                          (get-text-property 0 'consult--candidate match)))
               (push (list (file-name-base (plist-get session :file)) uuid) matches))))))
      (should (equal (nreverse matches)
                     (append '(("40" "1") ("50" "1"))
                             (mapcar (lambda (i) (list (format "fork%d" i) (format "q%d" i)))
                                     (number-sequence 1 21))))))))

(ert-deftest claude-reader-history-test-match-line ()
  "The line shows the part of the message around the first word."
  (should (equal (substring-no-properties
                  (claude-reader-history--match-line
                   'text (concat (make-string 50 ?a) "\n" (make-string 29 ?b) "needle") '("needle")))
                 (concat "● …" (make-string 29 ?b) "needle"))))

(ert-deftest claude-reader-history-test-open-and-go-to-message ()
  "A session opens without a terminal, at the message, and only once."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory temporary-file-directory)
                  (claude-reader-test--prompt "1" "a" "one needle")
                  (claude-reader-test--reply "2" "1" "text\n\nanother **needle**")
                  (claude-reader-test--reply "3" "2" "| h |\n|---|\n| cell |")
                  (claude-reader-test--prompt "4" "3" "last")))
    (save-window-excursion
      (let ((session (car (claude-reader-history--sessions))))
        (claude-reader-history--open session)
        (should (derived-mode-p 'claude-reader-mode))
        (should (equal default-directory (file-name-as-directory temporary-file-directory)))
        (should (eobp))
        (should (claude-reader-goto-message "2" '("needle")))
        (should (looking-at "needle\\*\\*"))
        (should (claude-reader-goto-message "2" '("absent")))
        (should (looking-at "text"))
        (should (claude-reader-goto-message "3" '("cell")))
        (should (looking-at "cell"))
        (should-not (claude-reader-goto-message "9" '("needle")))
        (let ((reader (current-buffer)))
          (claude-reader-history--open session)
          (should (eq reader (current-buffer))))
        (should-error (claude-reader-terminal) :type 'user-error)))))

(ert-deftest claude-reader-history-test-go-to-message-in-wide-table ()
  "Point stays on a match in a table that is wrapped to fit the window."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "one")
                  (claude-reader-test--reply
                   "2" "1" (format "| h | i |\n|---|---|\n| %s | needle |\n\nafter"
                                   (string-join (make-list 60 "word") " ")))))
    (save-window-excursion
      ;; Redisplay first sets the margins, and then wraps the tables.
      (cl-letf (((symbol-function 'redisplay)
                 (lambda (&optional _)
                   (set-window-margins nil 5 5)
                   (claude-reader--wrap-tables (selected-window)))))
        (claude-reader-history--open (car (claude-reader-history--sessions)))
        (should (claude-reader-goto-message "2" '("needle")))
        (redisplay)
        (should (looking-at "needle"))))))

(ert-deftest claude-reader-history-test-go-to-folded-message ()
  "Going to a match unfolds its prompt only if the fold hides the match."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt
                   "1" "a" (mapconcat (lambda (i) (format "line%d." i))
                                      (number-sequence 1 30) "\n"))
                  (claude-reader-test--reply "2" "1" "ok")))
    (save-window-excursion
      (claude-reader-history--open (car (claude-reader-history--sessions)))
      (should (claude-reader-goto-message "1" '("line2.")))
      (should (looking-at "line2\\."))
      (should (claude-reader--closed-fold (save-excursion (search-forward "line20."))))
      (should (claude-reader-goto-message "1" '("line20.")))
      (should (looking-at "line20\\."))
      (should-not (claude-reader--closed-fold (point)))
      (claude-reader-refresh)
      (should (claude-reader-goto-message "1" '("line20.")))
      (should-not (claude-reader--closed-fold (point))))))

(ert-deftest claude-reader-history-test-go-past-prompt-time ()
  "Going to a match does not stop at the time above the prompt."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "first 0 one")
                  (claude-reader-test--prompt "2" "1" "second 0 two")))
    (save-window-excursion
      (claude-reader-history--open (car (claude-reader-history--sessions)))
      (should (claude-reader-goto-message "1" '("0")))
      (should (looking-at "0 one"))
      (should (claude-reader-goto-message "2" '("0")))
      (should (looking-at "0 two")))))

(ert-deftest claude-reader-history-test-subagents ()
  "Subagents' reports do not match, and do not stop the search."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "one needle")
                  (claude-reader-test--notified
                   "2" "1" "<task-notification><task-id>x</task-id><summary>needle</summary></task-notification>")
                  (claude-reader-test--entry
                   "user" "3" "2" nil `(origin . ,(claude-reader-test--handback "needle"))
                   '(message . ((content . "needle"))))
                  (claude-reader-test--reply "4" "3" "two needle")))
    (should (equal (claude-reader-history-test--texts "needle")
                   '("one needle" "two needle")))))

(ert-deftest claude-reader-history-test-subagent-has-no-terminal ()
  "A subagent's conversation cannot be resumed."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "one"))
            (list "-w/1/subagents/agent-x.jsonl"
                  (claude-reader-test--prompt "1" "a" "do")))
    (save-window-excursion
      (claude-reader-history--open (car (claude-reader-history--sessions)))
      (claude-reader--show-agent "x")
      (should (equal claude-reader--agent-id "x"))
      (should-error (claude-reader-show-terminal) :type 'user-error))))

(ert-deftest claude-reader-history-test-symlink ()
  "Sessions are found when Claude Code's directory is a symlink."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl"
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "needle")))
    (let ((link (make-temp-name (expand-file-name "claude-link" temporary-file-directory))))
      (make-symbolic-link (directory-file-name claude-reader-directory) link)
      (unwind-protect
          (let ((claude-reader-directory (file-name-as-directory link)))
            (should (equal (claude-reader-history-test--texts "needle") '("needle")))
            (should (equal (plist-get (car (claude-reader-history--sessions)) :file)
                           (claude-reader--find-transcript "1"))))
        (delete-file link)))))

(ert-deftest claude-reader-history-test-links-without-ghostel ()
  "The functions that open links are there before a terminal loads ghostel."
  (should (fboundp 'ghostel--file-uri-decode))
  (should (fboundp 'ghostel--goto-file-location)))

(ert-deftest claude-reader-history-test-no-transcript ()
  "A reader whose terminal died before the first message has no session."
  (with-temp-buffer
    (claude-reader-mode)
    (should-error (claude-reader-terminal) :type 'user-error)
    (should-error (claude-reader-show-terminal) :type 'user-error)))

(defmacro claude-reader-history-test--with-terminal (&rest body)
  "Evaluate BODY in the reader of a past session, 1, with a buffer TERMINAL."
  (declare (indent 0) (debug t))
  `(claude-reader-history-test--with-files
       (list (list "-w/1.jsonl"
                   (claude-reader-history-test--directory "/w")
                   (claude-reader-test--prompt "1" "a" "one")))
     (let ((terminal (generate-new-buffer "terminal")))
       (unwind-protect
           (cl-letf (((symbol-function 'claude-reader--show-status) #'ignore))
             (save-window-excursion
               (claude-reader-history--open (car (claude-reader-history--sessions)))
               ,@body))
         (kill-buffer terminal)))))

(ert-deftest claude-reader-history-test-open-after-clear ()
  "A past session does not open in the reader of a terminal that left it."
  (claude-reader-history-test--with-terminal
    (let ((reader (current-buffer)))
      (setq claude-reader--terminal terminal)
      (claude-reader-history--open (car (claude-reader-history--sessions)))
      (should-not (eq reader (current-buffer))))))

(ert-deftest claude-reader-history-test-terminal-of-running-session ()
  "A reader without a terminal finds the one where its session runs."
  (claude-reader-history-test--with-terminal
    (cl-letf (((symbol-function 'claude-reader--session-terminal)
               (lambda (id) (and (equal id "1") terminal))))
      (should (eq (claude-reader-terminal) terminal))
      (should (eq claude-reader--terminal terminal)))))

(ert-deftest claude-reader-history-test-terminal-of-other-reader ()
  "A terminal keeps its reader when a past session's reader uses it."
  (claude-reader-history-test--with-terminal
    (let ((other (generate-new-buffer "other")))
      (with-current-buffer other
        (claude-reader-mode)
        (setq claude-reader--terminal terminal))
      (unwind-protect
          (cl-letf (((symbol-function 'claude-reader--session-terminal)
                     (lambda (_) terminal)))
            (should (eq (claude-reader-terminal) terminal))
            (should-not claude-reader--terminal)
            (claude-reader-show-terminal)
            (should (eq (current-buffer) terminal)))
        (kill-buffer other)))))

(ert-deftest claude-reader-history-test-past-reader-becomes-terminals ()
  "A terminal that resumed a past session gets the reader that shows it."
  (claude-reader-history-test--with-terminal
    (let ((file (make-temp-file "session" nil nil "{\"sessionId\":\"1\"}")))
      (unwind-protect
          (cl-letf (((symbol-function 'claude-reader--session-file) (lambda (_) file)))
            (should (eq (claude-reader--buffer-for terminal) (current-buffer)))
            (should (eq claude-reader--terminal terminal)))
        (delete-file file)))))

(ert-deftest claude-reader-history-test-resume ()
  "Resuming gives the reader a terminal, unless the session already runs."
  (claude-reader-history-test--with-terminal
    (let ((reader (current-buffer))
          (running 123)
          (sent nil))
      (cl-letf (((symbol-function 'ghostel)
                 (lambda (_) (pop-to-buffer terminal) terminal))
                ((symbol-function 'ghostel-send-string)
                 (lambda (string) (push (cons (current-buffer) string) sent)))
                ((symbol-function 'claude-reader--session-pid) (lambda (_) running)))
        (should-error (claude-reader-show-terminal) :type 'user-error)
        (setq running nil)
        (claude-reader-show-terminal)
        (should (eq (current-buffer) terminal))
        (should (equal sent `((,terminal . "claude --resume 1\r"))))
        (should (get-buffer-window reader))
        (with-current-buffer reader
          (should (eq (claude-reader-terminal) terminal))
          (claude-reader-show-terminal))
        (should (length= sent 1))))))

(ert-deftest claude-reader-history-test-resume-with-draft ()
  "The resumed session gets the draft, in a terminal shown only if not sent."
  (dolist (send '(nil t))
    (claude-reader-history-test--with-terminal
      (let ((reader (current-buffer))
            (draft "> 引用\n\n\"a\" $HOME `b` 'c'")
            (command nil)
            (failed nil))
        (cl-letf (((symbol-function 'ghostel)
                   (lambda (_) (pop-to-buffer terminal) terminal))
                  ((symbol-function 'ghostel-send-string)
                   (lambda (string) (setq command (string-trim-right string "\r"))))
                  ((symbol-function 'claude-reader--session-pid) #'ignore)
                  ((symbol-function 'claude-reader--check-started)
                   (lambda (_terminal _id _tries function) (setq failed function))))
          (claude-reader-resume-with-draft draft send)
          (should (eq (buffer-local-value 'claude-reader--terminal reader) terminal))
          (should (eq (and (get-buffer-window terminal) t) (not send)))
          ;; Run the command with a `claude' that prints its arguments.
          (should (equal (shell-command-to-string
                          (concat "claude() { printf '%s|' \"$@\"; }; " command))
                         (if send
                             (concat "--resume|1|--|" draft " |")
                           (concat "--resume|1|--prefill|" draft "|"))))
          (let ((kill-ring nil)
                (interprogram-cut-function nil))
            (funcall failed)
            (should (equal (car kill-ring) draft))
            (should (get-buffer-window terminal))))))))

(ert-deftest claude-reader-history-test-resume-in-same-terminal ()
  "The reader's terminal runs the session again if idle in its directory."
  (claude-reader-history-test--with-terminal
    (pcase-dolist (`(,running ,directory) `((nil ,default-directory)
                                            (t ,default-directory)
                                            (nil "/")))
      (let ((new (generate-new-buffer "new"))
            (sent nil))
        (setq claude-reader--terminal terminal)
        (with-current-buffer terminal
          (setq default-directory directory))
        (unwind-protect
            (cl-letf (((symbol-function 'ghostel) (lambda (_) new))
                      ((symbol-function 'ghostel-command-running-p)
                       (lambda () running))
                      ((symbol-function 'ghostel-send-string)
                       (lambda (_) (setq sent (current-buffer)))))
              (claude-reader--resume "1" nil)
              (should (eq (eq sent terminal)
                          (and (not running) (not (equal directory "/")))))
              (should (eq claude-reader--terminal sent)))
          (kill-buffer new))))))

(provide 'claude-reader-history-test)
;;; claude-reader-history-test.el ends here
