;;; claude-reader-test.el --- Tests for claude-reader -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test writes a synthetic transcript and checks what the reader shows.
;; They need the markdown and markdown-inline grammars.  From the
;; repository's root, with the Emacs binary, not emacsclient:
;;
;;   emacs -Q --batch -L .emacs.d/user-lisp \
;;     -l .emacs.d/test/claude-reader-test.el \
;;     -l .emacs.d/test/claude-reader-history-test.el -f ert-run-tests-batch-and-exit
;;
;; This file is not in user-lisp, whose files Emacs loads at startup.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'claude-reader)

;;; Transcript entries

(defun claude-reader-test--entry (type uuid parent time &rest fields)
  "Return a transcript line of TYPE with UUID, PARENT, TIME and FIELDS.
TIME is HH:MM:SS on 2026-01-01, or YYYY-MM-DDTHH:MM:SS for another day."
  (setq time (or time "10:00:00"))
  (concat (json-serialize
           `((type . ,type) (uuid . ,uuid) (parentUuid . ,(or parent :null))
             (timestamp . ,(concat (unless (string-search "T" time) "2026-01-01T")
                                   time ".000Z"))
             ,@fields))
          "\n"))

(defun claude-reader-test--prompt (uuid parent text &optional time)
  "Return a prompt TEXT that the user typed."
  (claude-reader-test--entry "user" uuid parent time
                             '(origin . ((kind . "human")))
                             `(message . ((content . ,text)))))

(defun claude-reader-test--command (uuid parent name &optional time)
  "Return the slash command NAME, which Claude Code runs itself."
  (claude-reader-test--entry
   "user" uuid parent time
   `(message . ((content . ,(format "<command-name>%s</command-name>" name))))))

(defun claude-reader-test--queued (uuid parent text &optional time mode origin)
  "Return TEXT queued while Claude worked, with the commandMode MODE and ORIGIN."
  (claude-reader-test--entry
   "attachment" uuid parent time
   `(attachment . ((type . "queued_command") (commandMode . ,(or mode "prompt"))
                   (prompt . ,text)
                   ,@(and origin `((origin . ,origin)))))))

(defun claude-reader-test--notified (uuid parent text &optional time)
  (claude-reader-test--entry "user" uuid parent time
                             '(origin . ((kind . "task-notification")))
                             `(message . ((content . ,text)))))

(defun claude-reader-test--event (uuid parent summary &optional time)
  "Return a background task's notification with SUMMARY."
  (claude-reader-test--notified
   uuid parent (format "<summary>%s</summary>" summary) time))

(defun claude-reader-test--reply (uuid parent text &optional model effort)
  "Return Claude's reply TEXT, from MODEL at EFFORT."
  (claude-reader-test--entry
   "assistant" uuid parent nil
   `(effort . ,(or effort :null))
   `(message . ((model . ,(or model :null))
                (content . [((type . "text") (text . ,text))])))))

(defun claude-reader-test--call (uuid parent id input)
  "Return the Bash tool call ID with INPUT, an alist."
  (claude-reader-test--entry
   "assistant" uuid parent nil
   `(message . ((content . [((type . "tool_use") (id . ,id) (name . "Bash")
                             (input . ,input))])))))

(defun claude-reader-test--result (uuid parent id content &optional error)
  "Return the result CONTENT of the tool call ID, an ERROR or not."
  (claude-reader-test--entry
   "user" uuid parent nil
   `(message . ((content . [((type . "tool_result") (tool_use_id . ,id)
                             (is_error . ,(if error t :false))
                             (content . ,content))])))))

(defun claude-reader-test--tool (uuid parent description)
  "Return a Bash tool call with DESCRIPTION."
  (claude-reader-test--call uuid parent uuid `((description . ,description))))

(defun claude-reader-test--done (uuid parent time &optional block usage)
  "Return Claude's message that ends a turn at TIME, with BLOCK or an empty text.
USAGE is an alist of the tokens."
  (claude-reader-test--entry
   "assistant" uuid parent time
   `(message . ((stop_reason . "end_turn") (usage . ,(or usage :null))
                (content . [,(or block '((type . "text") (text . "")))])))))

;;; Helpers

(defmacro claude-reader-test--with-reader (entries &rest body)
  "Evaluate BODY in a reader, shown in a window, of a transcript of ENTRIES."
  (declare (indent 1) (debug t))
  `(let ((file (make-temp-file "claude-reader-test" nil ".jsonl"))
         (reader (generate-new-buffer "*claude-reader-test*")))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer reader)
           (claude-reader-mode)
           (claude-reader--reset file)
           (claude-reader-test--add ,@entries)
           ,@body)
       (kill-buffer reader)
       (delete-file file))))

(defun claude-reader-test--add (&rest entries)
  "Append ENTRIES to this reader's transcript, and show them."
  (write-region (string-join entries) nil claude-reader--transcript t 'silent)
  (claude-reader--update)
  (font-lock-ensure)
  ;; jit-lock, which runs it, is off in batch mode.
  (let ((inhibit-read-only t))
    (save-excursion
      (markdown-ts--fontify-bare-uri (point-min) (point-max)))))

(defun claude-reader-test--text ()
  "Return the buffer's text."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun claude-reader-test--find (string)
  "Return the position where STRING starts in the buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (match-beginning 0)))

(defun claude-reader-test--link-at (string)
  (when-let* ((button (button-at (claude-reader-test--find string))))
    (button-get button 'help-echo)))

(defun claude-reader-test--shown-p (string)
  "Return non-nil if the buffer has STRING."
  (string-search string (claude-reader-test--text)))

(defun claude-reader-test--bold-p (string)
  "Return non-nil if STRING is shown as Markdown bold text."
  (memq 'markdown-ts-bold
        (ensure-list (get-text-property (claude-reader-test--find string) 'face))))

(defun claude-reader-test--ends ()
  "Return the labels of the lines that end turns."
  (let ((labels nil))
    (save-excursion
      (goto-char (point-min))
      (while-let ((match (text-property-search-forward 'claude-reader-done)))
        (push (substring-no-properties (prop-match-value match)) labels)))
    (nreverse labels)))

;;; Sessions

(ert-deftest claude-reader-test-terminal-session-id ()
  "The session id comes from the file of the terminal's foreground process."
  (let ((claude-reader-directory
         (file-name-as-directory (make-temp-file "claude-reader-test" t))))
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'ghostel-foreground-pid) (lambda () 42)))
            (should-not (claude-reader-terminal-session-id (current-buffer)))
            (make-directory (expand-file-name "sessions" claude-reader-directory))
            (write-region "{\"sessionId\":\"s1\"}" nil
                          (expand-file-name "sessions/42.json" claude-reader-directory)
                          nil 'silent)
            (should (equal (claude-reader-terminal-session-id (current-buffer)) "s1"))))
      (delete-directory claude-reader-directory t))))

;;; Markdown blocks

(ert-deftest claude-reader-test-table-aligned ()
  "Columns are padded by width, in which a Japanese character counts as two."
  (should (equal (substring-no-properties
                  (claude-reader--markdown-block
                   "x\n\n| a | b |\n|---|--:|\n| 日本 | 1 |\n\ny"))
                 "x\n\n| a    |   b |\n| ---- | --: |\n| 日本 |   1 |\n\ny")))

(ert-deftest claude-reader-test-table-wrapped ()
  "Cells wrap at spaces, between Japanese characters, or else in a word."
  (should (equal (substring-no-properties
                  (claude-reader--markdown-block
                   (concat "| a | b |\n|---|---|\n"
                           "| one two three | 日本語の、文章です |\n| x | abcdefghijkl |")
                   25))
                 (concat "| a         | b         |\n"
                         "| --------- | --------- |\n"
                         "| one two   | 日本語    |\n"
                         "| three     | の、文章  |\n"
                         "|           | です      |\n"
                         "| - - - - - | - - - - - |\n"
                         "| x         | abcdefghi |\n"
                         "|           | jkl       |"))))

(ert-deftest claude-reader-test-table-lines ()
  "The rows of dashes are displayed as lines from the first column to the last."
  (let ((lines (split-string (claude-reader--markdown-block
                              "| a | b |\n|---|--:|\n| one two three | x |\n| y | z |" 18)
                             "\n")))
    (pcase-dolist (`(,dashes ,char) '(("| ---" ?═) ("| - -" ?─)))
      (let* ((line (seq-find (lambda (line) (string-prefix-p dashes line)) lines))
             (shown (get-text-property 1 'claude-reader-display line)))
        ;; Not shown as a space, at which a wide line would wrap.
        (should (equal (get-text-property 0 'claude-reader-display line)
                       '(space :width (1 . width))))
        (should (equal (substring-no-properties shown)
                       (make-string (- (length line) 2) char)))
        (should (eq (get-text-property 0 'face shown) 'claude-reader-table-rule))
        ;; One string for the rest of the row.
        (should-not (next-single-property-change 1 'claude-reader-display line))))))

(ert-deftest claude-reader-test-table-wrapped-by-displayed-width ()
  "Cells are wrapped by the width that CJK characters are displayed in."
  (cl-letf (((symbol-function 'claude-reader--text-size)
             (lambda (text &optional scale)
               (cond ((equal text "a") '(10 . 20))
                     (scale '(15 . 20))
                     (t '(20 . 25)))))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    (let ((table (claude-reader--markdown-block
                  "| a | b |\n|---|--:|\n| 日本語の文章です | x |" 19)))
      (should (equal (substring-no-properties table)
                     (concat "| a            |   b |\n"
                             "| ------------ | --: |\n"
                             "| 日本語の文章 |   x |\n"
                             "| です         |     |")))
      ;; The pipe after the first column, after 9 columns of text.
      (dolist (line (split-string table "\n"))
        (unless (string-match-p "--" line)
          (should (equal (get-text-property (1- (string-search "|" line 1))
                                            'claude-reader-display line)
                         '(space :align-to (12 . width)))))))))

(ert-deftest claude-reader-test-table-follows-text-scale ()
  "Tables are laid out again when `text-scale-mode' changes the size of the font."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply "a1" nil "| a | b |\n|-|-|\n| one two three | x |"))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 25)))
      (claude-reader--wrap-tables (selected-window))
      (should (string-search "| one two three | x" (claude-reader-test--text)))
      (goto-char (claude-reader-test--find "three"))
      (cl-letf (((symbol-function 'claude-reader--text-size)
                 (lambda (text &optional _) (if (equal text "a") '(2 . 2) '(4 . 2)))))
        (text-scale-set 1))
      ;; Half as many columns, each twice as wide.
      (should (string-search "| one two  | x" (claude-reader-test--text)))
      (should (get-text-property (point) 'claude-reader-table))
      (goto-char (claude-reader-test--find " | x"))
      (should (equal (get-text-property (point) 'claude-reader-display)
                     '(space :align-to (11 . width)))))))

(ert-deftest claude-reader-test-table-keeps-row ()
  "Point and the start of the window stay on their rows when a table is wrapped."
  (claude-reader-test--with-reader ()
    (claude-reader-test--add
     (claude-reader-test--reply
      "a1" nil (concat "| a | b |\n|-|-|\n"
                       (mapconcat (lambda (n) (format "| row%d | %s |\n" n
                                                      (make-string 60 ?x)))
                                  (number-sequence 10 40)))))
    (cl-letf* ((width 100)
               ((symbol-function 'window-body-width) (lambda (&rest _) width)))
      (claude-reader--wrap-tables (selected-window))
      (set-window-start nil (claude-reader-test--find "| row20"))
      (goto-char (claude-reader-test--find "row30"))
      (dolist (new '(30 100))
        (setq width new)
        (claude-reader--wrap-tables (selected-window))
        (should (looking-at-p "| row30"))
        (should (= (window-start) (claude-reader-test--find "| row20")))))))

(ert-deftest claude-reader-test-table-wrapped-after-period ()
  "A line can end after a period with one space."
  (should (equal (claude-reader--wrap-cell "One two. Three four" 10)
                 '("One two." "Three four"))))

(ert-deftest claude-reader-test-table-follows-width ()
  "Tables are wrapped again for a new width, and all else stays in place."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply
        "a1" nil "| a | b |\n|-|-|\n| x | one two three four five six seven eight |")
       (claude-reader-test--prompt "u1" "a1" "question")
       (claude-reader-test--reply "a2" "u1" "answer"))
    (cl-letf* ((width 100)
               ((symbol-function 'window-body-width) (lambda (&rest _) width))
               (wide (claude-reader-test--text)))
      (goto-char (claude-reader-test--find "answer"))
      (claude-reader--wrap-tables (selected-window))
      (should (equal (claude-reader-test--text) wide))
      (setq width 30)
      (claude-reader--wrap-tables (selected-window))
      (should-not (equal (claude-reader-test--text) wide))
      (should (looking-at-p "answer"))
      (should (get-text-property (point-min) 'claude-reader-uuid))
      (should (eq (char-after (caar claude-reader--prompts)) ?❯))
      ;; Only padding and the first pipe of a row of dashes are stretched,
      ;; and font-lock does not change that.
      (font-lock-ensure)
      (let ((stretched 0))
        (dolist (pos (number-sequence (point-min) (1- (point-max))))
          (when (eq (car-safe (get-char-property pos 'display)) 'space)
            (setq stretched (1+ stretched))
            (should (or (memq (char-after pos) '(?\s ?\u00a0))
                        (save-excursion (goto-char pos) (looking-at-p "^| -"))))))
        (should (> stretched 0)))
      (setq width 100)
      (claude-reader--wrap-tables (selected-window))
      (should (equal (claude-reader-test--text) wide)))))

(ert-deftest claude-reader-test-table-wrapped-is-one-table ()
  "The dashes between the rows of a wrapped table do not end it."
  (claude-reader-test--with-reader ()
    (setq claude-reader--width 30)
    (claude-reader-test--add
     (claude-reader-test--reply
      "a1" nil "| a | b |\n|-|-|\n| x | one two three four five six |\n| y | z |"))
    (goto-char (point-min))
    (let ((headers 0)
          (rows 0))
      (while (looking-at-p "|")
        (setq rows (1+ rows))
        (when (memq 'markdown-ts-table-header
                    (ensure-list (get-text-property (+ (point) 2) 'face)))
          (setq headers (1+ headers)))
        (forward-line 1))
      (should (> rows 4))
      (should (= headers 1)))))

(ert-deftest claude-reader-test-table-header-wrapped ()
  "Every line of a wrapped header looks like a header, even right below text."
  (claude-reader-test--with-reader ()
    (setq claude-reader--width 24)
    (claude-reader-test--add
     (claude-reader-test--reply
      "a1" nil "above *\n| a | one* **two** `three` [four] five six |\n|-|-|\n| x | y |"))
    (let ((beg (claude-reader-test--find "| a"))
          (end (claude-reader-test--find "\n| --")))
      (should (> (count-lines beg end) 2))
      (dolist (pos (number-sequence beg (1- end)))
        (should (equal (get-text-property pos 'face)
                       '(markdown-ts-table-header markdown-ts-table)))
        (should-not (get-text-property pos 'invisible))
        (should-not (button-at pos))
        (when (eq (char-after pos) ?|)
          (should (equal (get-char-property pos 'display) " ")))))
    (should-not (get-text-property (claude-reader-test--find "*") 'invisible))
    (should-not (memq 'markdown-ts-table-header
                      (ensure-list (get-text-property
                                    (claude-reader-test--find "| x") 'face))))))

(ert-deftest claude-reader-test-table-with-empty-row ()
  "An empty row does not end the table."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply "a1" nil "| a | b |\n|-|-|\n| x | y |\n| | |\n| z | w |"))
    (should (length= (treesit-query-capture 'markdown '((pipe_table) @table)) 1))
    (should (length= (treesit-query-capture 'markdown '((pipe_table_row) @row)) 3))))

(ert-deftest claude-reader-test-table-links-wrapped ()
  "A URL or file name broken by wrapping still opens whole, on each line."
  (let* ((url "https://a.example/a/long/path?with=query")
         (dir (make-temp-file "claude-reader-test-directory" t))
         (name (expand-file-name "file.el" dir)))
    (unwind-protect
        (claude-reader-test--with-reader ()
          (write-region "" nil name nil 'silent)
          (setq claude-reader--width 30)
          (claude-reader-test--add
           (claude-reader-test--reply
            "a1" nil (format "| a | b |\n|-|-|\n| u | %s |\n| f | %s:12 |" url name)))
          (let ((targets nil))
            (goto-char (point-min))
            (while (re-search-forward "[a-z/.:?=0-9-]\\{4,\\}" nil t)
              (when-let* ((button (button-at (match-beginning 0))))
                (push (button-get button 'help-echo) targets)))
            (should (> (seq-count (lambda (target) (equal target url)) targets) 1))
            (should (> (seq-count (lambda (target) (equal target name)) targets) 1))
            (should (length= (delete-dups targets) 2))))
      (delete-directory dir t))))

(ert-deftest claude-reader-test-table-markdown-links ()
  "A Markdown link in a cell shows only its text, which opens the link."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply
        "a1" nil
        (concat "| [head](https://a.example/h) | b |\n|-|-|\n"
                "| see [PR 12](https://a.example/12), [wiki](https://a.example/x_(y)) |"
                " [titled](<https://a.example/t> \"title\") |\n"
                "| [file](src/a.el:12) | [part](#part) |\n"
                "| `[code](x)` | [日本語](https://a.example/ja) |")))
    (should (equal (claude-reader-test--text)
                   (concat "| head            | b      |\n"
                           "| --------------- | ------ |\n"
                           "| see PR 12, wiki | titled |\n"
                           "| file            | part   |\n"
                           "| `[code](x)`     | 日本語 |\n")))
    (let ((opened nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url opened)))
                ((symbol-function 'claude-reader--open-link)
                 (lambda (url) (push (list 'file url) opened)))
                ((symbol-function 'markdown-ts--follow-fragment)
                 (lambda (id) (push (list 'heading id) opened))))
        (dolist (text '("head" "PR 12" "wiki" "titled" "file" "part" "日本語"))
          (let ((button (button-at (claude-reader-test--find text))))
            (should (equal (buffer-substring-no-properties
                            (button-start button) (button-end button))
                           text))
            (button-activate button))))
      (should (equal (nreverse opened)
                     '("https://a.example/h" "https://a.example/12"
                       "https://a.example/x_(y)" "https://a.example/t"
                       (file "src/a.el:12") (heading "part")
                       "https://a.example/ja"))))
    (should-not (button-at (claude-reader-test--find "[code]")))))

(ert-deftest claude-reader-test-table-heading-link-in-its-window ()
  "A click on a heading's link moves the window clicked, not the selected one."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply "a1" nil "| a |\n|-|\n| [link](#part) |\n\n# Part"))
    (let ((window (selected-window))
          (link (claude-reader-test--find "link"))
          (heading (claude-reader-test--find "# Part")))
      (select-window (split-window))
      (switch-to-buffer (get-buffer-create "*scratch*"))
      (execute-kbd-macro (vector `(mouse-2 (,window ,link (0 . 0) 0 nil ,link))))
      (should (= (window-point window) heading)))))

(ert-deftest claude-reader-test-table-links-next-to-text ()
  "Each link in a cell covers its own text, and nothing beside it."
  (pcase-dolist
      (`(,cell . ,links)
       '(("https://a.example/1と[PR](https://b.example/2)"
          ("https://a.example/1と" . "https://a.example/1と")
          ("PR" . "https://b.example/2"))
         ("[https://c.example](https://d.example)を見る"
          ("https://c.example" . "https://d.example"))
         ("$5 [PR](https://a.example/$x) $10" ("PR" . "https://a.example/$x"))
         ("[PR](https://a.example/x_\\(y\\))" ("PR" . "https://a.example/x_(y)"))
         ("[PR](https://a.example/1)を参照,https://b.example/2"
          ("PR" . "https://a.example/1")
          ("https://b.example/2" . "https://b.example/2"))
         ("[PR](https://a.example/x\\|y)" ("PR" . "https://a.example/x|y"))
         ("https://a.example/x\\|y"
          ("https://a.example/x\\|y" . "https://a.example/x|y"))
         ("[![alt](https://a.example/i.png)](https://a.example/ci)"
          ("![alt](https://a.example/i.png)" . "https://a.example/ci"))
         ("https://a.example/x_(y)"
          ("https://a.example/x_(y)" . "https://a.example/x_(y)"))
         ("https://a.example|https://b.example"
          ("https://a.example" . "https://a.example")
          ("https://b.example" . "https://b.example"))
         ("me@b.example" ("me@b.example" . "mailto:me@b.example"))))
    (ert-info (cell :prefix "Cell: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--reply "a1" nil (concat "|x|y|\n|-|-|\n|" cell "|")))
        (let ((found nil))
          (dolist (pos (number-sequence (point-min) (1- (point-max))))
            (when-let* ((button (button-at pos)))
              (cl-pushnew (cons (buffer-substring-no-properties
                                 (button-start button) (button-end button))
                                (substring-no-properties
                                 (button-get button 'help-echo)))
                          found :test #'equal)))
          (should (equal (nreverse found) links)))))))

(ert-deftest claude-reader-test-table-markdown-link-wrapped ()
  "A Markdown link broken by wrapping opens whole, and joins when widened."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply
        "a1" nil "| a | b |\n|-|-|\n| x | [one two three four](https://a.example/x) |"))
    (cl-letf* ((width 20)
               ((symbol-function 'window-body-width) (lambda (&rest _) width))
               (targets (lambda ()
                          (mapcar (lambda (text)
                                    (claude-reader-test--link-at text))
                                  '("one" "four"))))
               (url "https://a.example/x"))
      (claude-reader--wrap-tables (selected-window))
      (should-not (claude-reader-test--shown-p "one two three four"))
      (should (equal (funcall targets) (list url url)))
      (setq width 100)
      (claude-reader--wrap-tables (selected-window))
      (should (claude-reader-test--shown-p "one two three four"))
      (should (equal (funcall targets) (list url url))))))

(ert-deftest claude-reader-test-table-in-code-untouched ()
  (dolist (text '("```\n| a | b |\n|-|-|\n| long | c |\n```"
                  "1. x\n\n    ```\n    | a |\n    |-|\n    ```\n\nend"))
    (should (equal (claude-reader--markdown-block text) text))))

(ert-deftest claude-reader-test-table-after-no-fence ()
  "What only looks like a fence does not keep a table from being aligned."
  (dolist (start '("```foo``` is code" "text\n\n    ```\n    x"))
    (should (equal (substring-no-properties
                    (claude-reader--markdown-block
                     (concat start "\n\n| a | b |\n|-|-|\n| long | c |")))
                   (concat start "\n\n| a    | b   |\n| ---- | --- |\n| long | c   |")))))

(ert-deftest claude-reader-test-open-block-ends-with-its-part ()
  "A block left open in a message does not run into the next one."
  (dolist (text '("```\nopen" "~~~~ sh\nopen" "- item\n\n  ```\n  open"
                  "> ```\n> open" "a\n<!-- open" "a\n\n<pre>\nopen"
                  "a\n\n<PRE class=x>\nopen" "a\n\n<script>\nopen"
                  "a\n\n<?php open" "a\n\n<div>\nopen"))
    (ert-info (text :prefix "Message: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--reply "a1" nil text)
           (claude-reader-test--reply "a2" "a1" "next **bold**"))
        (should (claude-reader-test--bold-p "bold"))))))

(ert-deftest claude-reader-test-closed-block-untouched ()
  (dolist (text '("```\nx\n```" "<!-- x -->\n\ny" "<pre>\nx\n</pre>" "<div>\nx"))
    (should (equal (claude-reader--markdown-block text) text))))

(ert-deftest claude-reader-test-rule-below-response ()
  "One empty line shows above a prompt's rule, which ends the block above."
  (dolist (last (cl-list*
                 (claude-reader-test--tool "a1" "u1" "tool")
                 (claude-reader-test--done "a1" "u1" "10:00:10")
                 (mapcar (lambda (text) (claude-reader-test--reply "a1" "u1" text))
                         '("text" "- item" "> quote" "```\ncode\n```"
                           "| a |\n|-|\n| b |" "<div>a</div>"
                           "<details>\n<summary>a</summary>\nb\n</details>"))))
    (ert-info (last :prefix "Last entry: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt "u1" nil "first")
           last
           (claude-reader-test--prompt "u2" "a1" "second"))
        (let ((rule (1- (caar claude-reader--prompts))))
          (should (eq (get-char-property rule 'face) 'claude-reader-rule))
          ;; The closing fence of a code block is hidden too.
          (should (string-match-p
                   "[^\n]\n\n\\'"
                   (mapconcat (lambda (pos)
                                (if (invisible-p pos) "" (string (char-after pos))))
                              (number-sequence (point-min) (1- rule)))))
          (should (treesit-parent-until
                   (treesit-node-at (claude-reader-test--find "second") 'markdown)
                   "\\`paragraph\\'")))))))

(ert-deftest claude-reader-test-no-line-stops-previous-line ()
  "No `display' string with a newline follows an invisible newline."
  ;; `vertical-motion' stops there, but not in batch mode.
  (dolist (prompt '("text" "---\ntext" "***"))
    (ert-info (prompt :prefix "Prompt: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt "u1" nil "first")
           (claude-reader-test--reply "a1" "u1" "text\n\n---")
           (claude-reader-test--prompt "u2" "a1" prompt))
        (goto-char (point-min))
        (while (zerop (forward-line 1))
          (let ((display (get-char-property (point) 'display)))
            (when (and (stringp display) (string-search "\n" display))
              (should-not (invisible-p (1- (point)))))))))))

(ert-deftest claude-reader-test-prompt-right-below-time ()
  "No empty line shows below a prompt's time, which is still its own paragraph."
  (dolist (text '("text" "---\ntext" "===" "| a |\n|-|\n| b |" "2. item"))
    (ert-info (text :prefix "Prompt: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt "u1" nil text))
        (goto-char (point-min))
        (let ((eol (line-end-position))
              (paragraph (treesit-parent-until
                          (treesit-node-at (point) 'markdown) "\\`paragraph\\'")))
          (should (invisible-p eol))
          (should-not (invisible-p (1+ eol)))
          (should-not (invisible-p (+ 2 eol)))
          (should paragraph)
          (should (<= (treesit-node-end paragraph) (1+ eol))))))))

;;; Tool lines and links

(ert-deftest claude-reader-test-tool-and-event-lines-plain ()
  "Markup in tool and event lines shows as it is; a reply's still works."
  (claude-reader-test--with-reader
      ((claude-reader-test--tool "a1" nil "glob *aa* `bb` [cc](dd) &amp; a_b")
       (claude-reader-test--event "u1" "a1" "ran *ee* `ff`")
       (claude-reader-test--reply "a2" "u1" "reply **gg**"))
    (dolist (string '("glob *aa* `bb` [cc](dd) &amp; a_b" "ran *ee* `ff`"))
      (let ((pos (claude-reader-test--find string)))
        (dotimes (i (length string))
          (dolist (prop '(face invisible display))
            (should-not (get-text-property (+ pos i) prop))))))
    (should (claude-reader-test--bold-p "gg"))))

(ert-deftest claude-reader-test-call-opens ()
  "A tool call's input and output open below its line, and close again."
  (claude-reader-test--with-reader
      ((claude-reader-test--call "a1" nil "t1" '((description . "One") (command . "ls\npwd")))
       (claude-reader-test--call "a2" "a1" "t2" '((command . "two") (timeout . 5) (all . :false)))
       ;; An open code block, which must not run on through the later text.
       (claude-reader-test--result "u1" "a2" "t1" "**x**\n```\n- y")
       (claude-reader-test--result "u2" "u1" "t2" [((type . "text") (text . "no"))] t)
       (claude-reader-test--reply "a3" "u2" "reply **gg**"))
    (let ((closed (claude-reader-test--text)))
      (should (string-search "- Bash: One\n- Bash: two\n\nreply" closed))
      (goto-char (claude-reader-test--find "One"))
      (execute-kbd-macro (kbd "TAB"))
      (font-lock-ensure)
      (should (claude-reader-test--shown-p
               (concat "- Bash: One\nInput\n```\ndescription: One\ncommand:\nls\npwd\n```\n"
                       "Output\n````\n**x**\n```\n- y\n````\n↑ Show less\n- Bash: two\n\nreply")))
      (should-not (claude-reader-test--bold-p "x**"))
      (should (claude-reader-test--bold-p "gg"))
      ;; The line below keeps its look, and its call.
      (should (eq (get-char-property (claude-reader-test--find "pwd") 'face)
                  'claude-reader-opened))
      (should (eq (get-char-property (- (claude-reader-test--find "Bash: two") 2) 'face)
                  'claude-reader-tool))
      (push-button (claude-reader-test--find "Bash: two"))
      (should (claude-reader-test--shown-p
               "- Bash: two\nInput\n```\ncommand: two\ntimeout: 5\n```\nError\n```\nno\n```\n↑ Show less\n\nreply"))
      ;; A redraw keeps the calls open.
      (let ((opened (claude-reader-test--text)))
        (claude-reader-refresh)
        (should (equal (claude-reader-test--text) opened)))
      ;; "Show less" closes it.
      (push-button (- (claude-reader-test--find "\n\nreply") 1))
      (goto-char (claude-reader-test--find "pwd"))
      (execute-kbd-macro (kbd "TAB"))
      (should (looking-at-p "- Bash: One"))
      (should (equal (claude-reader-test--text) closed)))))

(ert-deftest claude-reader-test-call-opens-while-running ()
  "What comes after an opened call is not part of it."
  (claude-reader-test--with-reader
      ((claude-reader-test--call "a1" nil "t1" '((command . "one"))))
    (push-button (claude-reader-test--find "Bash: one"))
    (claude-reader-test--add
     (claude-reader-test--result "u1" "a1" "t1" "done")
     (claude-reader-test--call "a2" "u1" "t2" '((command . "two"))))
    (should-not (get-char-property (claude-reader-test--find "Bash: two")
                                   'claude-reader-opened))
    (push-button (claude-reader-test--find "Bash: one"))
    (should (equal (claude-reader-test--text) "- Bash: one\n- Bash: two\n"))
    (push-button (claude-reader-test--find "Bash: one"))
    (should (claude-reader-test--shown-p "Output\n```\ndone\n```\n↑ Show less\n- Bash: two"))))

(ert-deftest claude-reader-test-bare-links ()
  "Bare URLs open in the browser, with their exact address; mail stays mail."
  (claude-reader-test--with-reader
      ((claude-reader-test--reply "a1" nil "see https://a.example/x and me@b.example ok")
       (claude-reader-test--tool "a2" "a1" "get https://c.example/_d?e=1&f=2~g"))
    (pcase-dolist (`(,string . ,url)
                   '(("https://a" . "https://a.example/x")
                     ("me@b" . "mailto:me@b.example")
                     ("https://c" . "https://c.example/_d?e=1&f=2~g")))
      (should (equal (get-text-property (claude-reader-test--find string) 'help-echo)
                     url)))))

(ert-deftest claude-reader-test-file-destinations ()
  (dolist (url '("a/b.el" "b.el:12" "b.el:12:3" "file:///a/b" "b.md#head"))
    (should (claude-reader--file-destination-p url)))
  (dolist (url '("https://a.example" "mailto:me@b.example" "#head"))
    (should-not (claude-reader--file-destination-p url))))

;;; Prompts

(ert-deftest claude-reader-test-queued-messages ()
  "Queued messages show even if they start with <, but not the harness's."
  (claude-reader-test--with-reader
      ((claude-reader-test--queued "q1" nil "<div> is open")
       (claude-reader-test--queued "q2" "q1" "<task> hidden" nil "task-notification"))
    (should (claude-reader-test--shown-p "<div> is open"))
    (should-not (claude-reader-test--shown-p "hidden"))
    (should (length= claude-reader--prompts 1))))

(ert-deftest claude-reader-test-imenu ()
  "The table of contents has the prompts in order, without the replies."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "First")
       (claude-reader-test--reply "a1" "u1" "It is done.")
       (claude-reader-test--done "d1" "a1" "10:00:30")
       (claude-reader-test--prompt "u2" "d1" "Second"))
    (let ((labels (mapcar #'car (claude-reader--imenu-index))))
      (should (length= labels 2))
      (should (string-suffix-p " First" (nth 0 labels)))
      (should (string-suffix-p " Second" (nth 1 labels))))))

;;; Selecting

(defun claude-reader-test--copy (from to)
  "Copy the reader's text from the start of FROM to the end of the next TO."
  (save-excursion
    (goto-char (claude-reader-test--find from))
    (push-mark nil t)
    (search-forward to)
    (funcall region-extract-function nil)))

(ert-deftest claude-reader-test-copy-folded ()
  "Copied text has neither the text of closed folds nor the reader's buttons."
  (claude-reader-test--with-turns
    (should (equal (claude-reader-test--copy "line 9" "reply 2")
                   "line 9\nline 10…\n\n\nreply 2"))
    (goto-char (claude-reader-test--find "line 10"))
    (claude-reader-toggle-fold)
    (let ((copied (claude-reader-test--copy "line 29" "reply 2")))
      (should (string-prefix-p "line 29\nline 30\n" copied))
      (should-not (string-search "Show less" copied)))))

(ert-deftest claude-reader-test-copy-table ()
  "A table is copied by rows, as Claude wrote it, also after it is wrapped again."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hi")
       (claude-reader-test--reply
        "a1" "u1" (concat "before\n\n| a | b |\n|---|---|\n"
                          "| [x](https://x.example) | one two three four five |\n"
                          "| y | `z` |\n\nafter")))
    (dolist (width '(80 20))
      (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
        (claude-reader--wrap-tables (selected-window)))
      (should (eq (< width 30) (not (claude-reader-test--shown-p "one two three four five"))))
      (should (equal (claude-reader-test--copy "before" "after")
                     (concat "before\n\n| a | b |\n|---|---|\n"
                             "| [x](https://x.example) | one two three four five |\n"
                             "| y | `z` |\n\nafter")))
      (should (equal (claude-reader-test--copy "| a" "b") "| a | b |\n|---|---|"))
      (should (equal (claude-reader-test--copy "one" "`z`")
                     (concat "| [x](https://x.example) | one two three four five |\n"
                             "| y | `z` |")))
      ;; A selection that starts at the end of a row does not include that row.
      (should (equal (string-trim-left (claude-reader-test--copy "\n| y" "`z`"))
                     "| y | `z` |"))
      ;; Inside a cell, only the selected text, without the line breaks that
      ;; the reader adds.
      (should (equal (claude-reader-test--copy "ne" "fiv") "ne two three four fiv"))
      (should (equal (claude-reader-test--copy "three" "four") "three four"))
      (should (equal (claude-reader-test--copy "x" "x") "x")))))

(ert-deftest claude-reader-test-copy-table-before-fold ()
  "A copied row does not include the closed fold that starts after the row."
  (let ((claude-reader-prompt-max-lines 3))
    (claude-reader-test--with-reader
        ((claude-reader-test--prompt
          "u1" nil (concat "| a | b |\n|---|---|\n"
                           (mapconcat (lambda (n) (format "| r%d | x%d |\n" n n))
                                      (number-sequence 1 9)))))
      (should (equal (claude-reader-test--copy "r1" "x1") "| r1 | x1 |"))
      (should (equal (claude-reader-test--copy "r1" "r2") "| r1 | x1 |…")))))

(ert-deftest claude-reader-test-highlight-table ()
  "The highlight covers the text that is copied."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hi")
       (claude-reader-test--reply
        "a1" "u1" (concat "before\n\n| a | b |\n|---|---|\n"
                          "| x | one two three four five |\n| y | z |\n\nafter")))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 20)))
      (claude-reader--wrap-tables (selected-window)))
    (let* ((highlight nil)
           (shown (lambda (from to)
                    "Select FROM to TO, and return the highlighted and copied texts."
                    (let ((beg (claude-reader-test--find from)))
                      (goto-char beg)
                      (push-mark (save-excursion (search-forward to)) t t)
                      (setq highlight (funcall redisplay-highlight-region-function
                                               beg (mark) (selected-window) highlight))
                      (list (mapcar (lambda (ov)
                                      (buffer-substring-no-properties
                                       (overlay-start ov) (overlay-end ov)))
                                    (if (overlayp highlight) (list highlight)
                                      (cdr highlight)))
                            (funcall region-extract-function nil))))))
      (should (equal (funcall shown "two" "fiv")
                     '(("two" "three" "four fiv") "two three four fiv")))
      ;; A space alone does not take the whole row.
      (should (equal (funcall shown " two" " ") '(nil "")))
      (should (equal (funcall shown "two" "fiv")
                     '(("two" "three" "four fiv") "two three four fiv")))
      ;; Another redisplay does not replace the highlight.
      (should (eq highlight (funcall redisplay-highlight-region-function
                                     (point) (mark) (selected-window) highlight)))
      (pcase-let ((`((,text) ,copied) (funcall shown "x" "two")))
        (should (string-prefix-p "| x " text))
        (should (string-search "five" text))
        (should (equal copied "| x | one two three four five |")))
      (pcase-let ((`((,text) ,copied) (funcall shown "before" "| a")))
        (should (string-prefix-p "before\n\n| a " text))
        (should (equal copied "before\n\n| a | b |\n|---|---|")))
      (funcall redisplay-unhighlight-region-function highlight)
      (should-not (seq-some (lambda (ov) (eq (overlay-get ov 'face) 'region))
                            (overlays-in (point-min) (point-max)))))))

;;; Quotes

(defun claude-reader-test--quote (from to)
  "Quote the reader's text from the start of FROM to the end of the next TO."
  (let ((beg (claude-reader-test--find from)))
    (save-excursion
      (goto-char beg)
      (claude-reader-quote beg (search-forward to)))))

(ert-deftest claude-reader-test-quote-text ()
  "A quote has the Markdown of the text, without the newlines around it."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hi")
       (claude-reader-test--reply
        "a1" "u1" "Use **A** or [B](https://b.example).\n\n  - one\n  - two\n\n> old"))
    (should (equal (claude-reader-test--quote "A" "B") "> A** or [B"))
    (should (equal (claude-reader-test--quote "Use" "> old\n")
                   (concat "> Use **A** or [B](https://b.example).\n>\n"
                           ">   - one\n>   - two\n>\n> > old")))
    (should (equal (claude-reader-test--quote "\n  - one" "one\n") ">   - one"))
    (goto-char (claude-reader-test--find "\n\n  - one"))
    (should-error (claude-reader-quote (point) (+ (point) 2)) :type 'user-error)))

;;; Folding

(defun claude-reader-test--lines (n)
  (mapconcat (lambda (i) (format "line %d" i)) (number-sequence 1 n) "\n"))

(defun claude-reader-test--visible ()
  (let ((pos (point-min))
        (text ""))
    (while (< pos (point-max))
      (let ((next (next-char-property-change pos))
            (display (get-char-property pos 'display)))
        (unless (invisible-p pos)
          (setq text (concat text (if (stringp display)
                                      display
                                    (buffer-substring-no-properties pos next)))))
        (setq pos next)))
    text))

(ert-deftest claude-reader-test-long-prompt-folds ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 30))
       (claude-reader-test--reply "a1" "u1" "reply"))
    (let ((text (claude-reader-test--text))
          (folded (claude-reader-test--visible)))
      (should (string-search "\nline 10\n↓ 20 more lines\n\nreply" folded))
      (goto-char (claude-reader-test--find "line 3"))
      (claude-reader-toggle-fold)
      (should (string-search "\nline 30\n↑ Show less\n\nreply"
                             (claude-reader-test--visible)))
      (goto-char (claude-reader-test--find "line 20"))
      (claude-reader-toggle-fold)
      (should (equal (claude-reader-test--visible) folded))
      (should-not (invisible-p (point)))
      (let ((button (point)))
        (goto-char (point-max))
        (push-button button))
      (should (string-suffix-p "line 10" (buffer-substring (pos-bol) (point))))
      (should (string-search "Show less" (claude-reader-test--visible)))
      (should (equal (claude-reader-test--text) text)))))

(ert-deftest claude-reader-test-long-line-folds ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (make-string 1000 ?あ)))
    (should (string-search (concat "\n" (make-string 400 ?あ) "\n↓ 15 more lines\n")
                           (claude-reader-test--visible)))))

(ert-deftest claude-reader-test-short-prompt-does-not-fold ()
  (dolist (n '(1 10 11))
    (claude-reader-test--with-reader
        ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines n)))
      (should-not (string-search "more lines" (claude-reader-test--visible)))))
  (let ((claude-reader-prompt-max-lines nil))
    (claude-reader-test--with-reader
        ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 50)))
      (should-not (string-search "more lines" (claude-reader-test--visible))))))

(ert-deftest claude-reader-test-unfolded-prompt-stays ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 30) "10:00:00")
       (claude-reader-test--reply "a1" "u1" "reply")
       (claude-reader-test--prompt "u2" "a1" (claude-reader-test--lines 40) "10:01:00"))
    (goto-char (claude-reader-test--find "line 3"))
    (claude-reader-toggle-fold)
    (claude-reader-test--add
     (claude-reader-test--prompt "u3" "a1" (claude-reader-test--lines 50) "10:02:00"))
    (dotimes (_ 2)
      (should (string-search "\nline 30\n↑ Show less" (claude-reader-test--visible)))
      (should (string-search "\n↓ 40 more lines" (claude-reader-test--visible)))
      (claude-reader-refresh))))

(ert-deftest claude-reader-test-fold-shows-prompt-start ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "first")
       (claude-reader-test--prompt "u2" "u1" (claude-reader-test--lines 200))
       (claude-reader-test--reply "a1" "u2" (claude-reader-test--lines 50)))
    (goto-char (claude-reader-test--find "line 100"))
    (claude-reader-toggle-fold)
    (set-window-start nil (claude-reader-test--find "line 95"))
    (goto-char (claude-reader-test--find "line 100"))
    (claude-reader-toggle-fold)
    (should (= (window-start) (caar claude-reader--prompts)))))

(ert-deftest claude-reader-test-fold-leaves-following-window ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 60)))
    (goto-char (point-min))
    (claude-reader-toggle-fold)
    (let ((other (split-window))
          (start (claude-reader-test--find "line 55")))
      (set-window-start other start)
      (set-window-point other (point-max))
      (claude-reader-toggle-fold)
      (should (= (window-start other) start))
      (should (= (window-point other) (point-max))))))

(defmacro claude-reader-test--with-turns (&rest body)
  "Evaluate BODY in a reader of three turns, the second with a long prompt."
  (declare (indent 0) (debug t))
  `(claude-reader-test--with-reader
       ((claude-reader-test--prompt "u1" nil "first")
        (claude-reader-test--reply "a1" "u1" "# One\n\nbody 1\n\n# Two\n\nbody 2")
        (claude-reader-test--call "a2" "a1" "t1" '((command . "ls")))
        (claude-reader-test--result "r1" "a2" "t1" "output 1")
        (claude-reader-test--prompt "u2" "r1" (claude-reader-test--lines 30))
        (claude-reader-test--reply "a3" "u2" "reply 2")
        (claude-reader-test--prompt "u3" "a3" "third")
        (claude-reader-test--reply "a4" "u3" "reply 3"))
     ,@body))

(defconst claude-reader-test--closed-turns
  (concat "❯ 2026-01-01 10:00 …\nfirst\n\n"
          "❯ 2026-01-01 10:00 …\n" (claude-reader-test--lines 10)
          "\n↓ 20 more lines\n\n"
          "❯ 2026-01-01 10:00 …\nthird"))

(ert-deftest claude-reader-test-turn-folds ()
  (claude-reader-test--with-turns
    (let ((text (claude-reader-test--text))
          (open (claude-reader-test--visible)))
      (dolist (key '("TAB" "RET" "C-e TAB"))
        (goto-char (point-min))
        (execute-kbd-macro (kbd key))
        (should (string-prefix-p "❯ 2026-01-01 10:00 …\nfirst\n\n❯ 2026-01-01 10:00\nline 1\n"
                                 (claude-reader-test--visible)))
        (execute-kbd-macro (kbd "TAB"))
        (should (equal (claude-reader-test--visible) open)))
      (should (equal (claude-reader-test--text) text)))))

(ert-deftest claude-reader-test-headings-do-not-fold ()
  (claude-reader-test--with-turns
    (should-not outline-minor-mode)
    ;; Moving between them still works.
    (goto-char (point-min))
    (execute-kbd-macro (kbd "C-c C-n C-c C-n"))
    (should (looking-at-p "# Two"))))

(ert-deftest claude-reader-test-tab-in-turn-closes-it ()
  (claude-reader-test--with-turns
    (let ((open (claude-reader-test--visible)))
      (dolist (string '("first" "# Two" "body 2"))
        (goto-char (claude-reader-test--find string))
        (execute-kbd-macro (kbd "TAB"))
        (should (string-prefix-p "❯ 2026-01-01 10:00 …\nfirst\n\n❯ 2026-01-01 10:00\nline 1\n"
                                 (claude-reader-test--visible)))
        (should (member (pos-bol) (list (point-min) (claude-reader-test--find "first"))))
        (execute-kbd-macro (kbd "TAB"))
        (should (equal (claude-reader-test--visible) open)))
      ;; What is inside a turn closes alone.
      (goto-char (claude-reader-test--find "Bash: ls"))
      (execute-kbd-macro (kbd "TAB"))
      (goto-char (claude-reader-test--find "output 1"))
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (claude-reader-test--visible) open)))))

(ert-deftest claude-reader-test-tab-at-end-keeps-following ()
  (claude-reader-test--with-turns
    (goto-char (point-max))
    (dotimes (_ 2)
      (execute-kbd-macro (kbd "TAB"))
      (should (eobp)))
    (claude-reader-test--add (claude-reader-test--reply "a5" "a4" "more"))
    (should (eobp))))

(ert-deftest claude-reader-test-all-turns-fold ()
  (claude-reader-test--with-turns
    (let ((open (claude-reader-test--visible)))
      (goto-char (point-min))
      (execute-kbd-macro (kbd "TAB"))
      (goto-char (claude-reader-test--find "reply 2"))
      ;; Some turns are open: close them too.
      (execute-kbd-macro (kbd "<backtab>"))
      (should (equal (claude-reader-test--visible) claude-reader-test--closed-turns))
      (should (= (point) (car (nth 1 claude-reader--prompts))))
      (execute-kbd-macro (kbd "<backtab>"))
      (should (equal (claude-reader-test--visible) open)))))

(ert-deftest claude-reader-test-closed-turns-stay ()
  "New messages, a branch and `g' leave closed turns closed."
  (claude-reader-test--with-turns
    (claude-reader-toggle-turns)
    (claude-reader-test--add (claude-reader-test--reply "a5" "a4" "more"))
    (should (equal (claude-reader-test--visible) claude-reader-test--closed-turns))
    (claude-reader-refresh)
    (should (equal (claude-reader-test--visible) claude-reader-test--closed-turns))
    (claude-reader-test--add (claude-reader-test--prompt "u4" "a4" "branch")
                             (claude-reader-test--reply "a6" "u4" "reply 4"))
    (should (equal (claude-reader-test--visible)
                   (concat claude-reader-test--closed-turns
                           "\n\n❯ 2026-01-01 10:00\nbranch\n\nreply 4\n")))))

(ert-deftest claude-reader-test-closed-turn-hides-tool-calls ()
  "A tool call opened, or opened and closed, stays in its turn."
  (claude-reader-test--with-turns
    (claude-reader-test--add
     (claude-reader-test--call "a5" "a4" "t2" '((command . "pwd")))
     (claude-reader-test--reply "a6" "a5" "last"))
    (dolist (times '(1 2))
      (dolist (call '("Bash: ls" "Bash: pwd"))
        (goto-char (claude-reader-test--find call))
        (dotimes (_ times)
          (claude-reader-toggle-fold)))
      (claude-reader-toggle-turns)
      (should (equal (claude-reader-test--visible) claude-reader-test--closed-turns))
      (claude-reader-toggle-turns))))

(ert-deftest claude-reader-test-closed-turn-without-reply ()
  "Its fold survives when an event removes the ✓ line right after the prompt."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "ask" "10:00:00"))
    (let ((inhibit-read-only t))
      (claude-reader--insert-part "d1" 'done :time "2026-01-01T10:01:00.000Z"))
    (claude-reader-toggle-turns)
    (claude-reader-test--add (claude-reader-test--event "e1" "u1" "it ended" "10:02:00"))
    (should-not (claude-reader-test--shown-p "✓"))
    (should (claude-reader-test--shown-p "it ended"))
    (should (equal (claude-reader-test--visible) "❯ 2026-01-01 10:00 …\nask"))))

(ert-deftest claude-reader-test-search-opens-turn ()
  (claude-reader-test--with-turns
    (claude-reader-toggle-turns)
    (goto-char (point-min))
    (execute-kbd-macro (kbd "C-s r e p l y SPC 2 RET"))
    (should (string-search "\nreply 2\n" (claude-reader-test--visible)))
    (should-not (string-search "reply 3" (claude-reader-test--visible)))
    (dolist (words '(("reply") ("absent")))
      (claude-reader-toggle-turns)
      (claude-reader-goto-message "a4" words)
      (should (string-search "\nreply 3\n" (claude-reader-test--visible)))
      (should-not (string-search "reply 2" (claude-reader-test--visible))))))

(ert-deftest claude-reader-test-closed-turns-in-following-window ()
  "A window at the end shows the prompts, not the closed text."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "ask")
       (claude-reader-test--reply "a1" "u1" (claude-reader-test--lines 100)))
    (goto-char (point-max))
    (recenter -1)
    (let ((other (split-window)))
      (set-window-point other (point-max))
      (with-selected-window other (recenter -1))
      (claude-reader-toggle-turns)
      (dolist (win (list (selected-window) other))
        (should (= (window-point win) (point-max)))
        (should-not (invisible-p (window-start win)))))))

(ert-deftest claude-reader-test-click-in-other-window ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 60)))
    (let ((window (selected-window))
          (button (claude-reader-test--find "↑ Show less")))
      (goto-char (point-max))
      (select-window (split-window))
      (switch-to-buffer (get-buffer-create "*scratch*"))
      (execute-kbd-macro (vector `(mouse-2 (,window ,button (0 . 0) 0 nil ,button))))
      (should (string-search "Show less" (with-current-buffer reader
                                           (claude-reader-test--visible))))
      (should (< (window-point window) button)))))

(ert-deftest claude-reader-test-search-unfolds ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 30)))
    (goto-char (point-min))
    (execute-kbd-macro (kbd "C-s l i n e SPC 2 5 RET"))
    (should (looking-back "line 25" (pos-bol)))
    (should (string-search "↑ Show less" (claude-reader-test--visible)))))

(ert-deftest claude-reader-test-tab-folds ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (claude-reader-test--lines 30))
       (claude-reader-test--reply "a1" "u1" "https://a.example/"))
    (dolist (keys '("TAB" "C-e TAB"))
      (dolist (string '("line 1" "line 10" "↑ Show less"))
        (ert-info ((format "%s on %s" keys string))
          (goto-char (claude-reader-test--find string))
          (execute-kbd-macro (kbd keys))
          (should (string-search "Show less" (claude-reader-test--visible)))
          (should (<= (point) (claude-reader-test--find "\nline 11")))
          (goto-char (claude-reader-test--find "line 20"))
          (execute-kbd-macro (kbd "TAB"))
          (should (string-search "more lines" (claude-reader-test--visible)))
          (execute-kbd-macro (kbd "TAB TAB"))
          (should (string-search "more lines" (claude-reader-test--visible))))))))

;; A PNG of 1x1 pixel.
(defconst claude-reader-test--image
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")

(ert-deftest claude-reader-test-image-fits-window ()
  "RET on an image fits it to the window, and RET again restores its size."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt
        "u1" nil `[((type . "text")
                    (text . ,(concat "[Image #1]" (claude-reader-test--lines 30))))
                   ((type . "image")
                    (source . ((data . ,claude-reader-test--image))))]))
    (let* ((pos (claude-reader-test--find "Image #1"))
           (image (get-char-property pos 'display))
           (original (copy-sequence image)))
      (goto-char pos)
      (set-window-start nil (point-min))
      (execute-kbd-macro (kbd "RET"))
      (should (> (image-property image :width) (/ (window-body-width nil t) 2)))
      (should (= (window-start) (point-min)))
      (set-window-start nil pos)
      (execute-kbd-macro (kbd "RET"))
      (should (equal image original))
      (should (= (window-start) pos))
      ;; TAB still toggles the prompt's fold.
      (execute-kbd-macro (kbd "TAB"))
      (should (string-search "Show less" (claude-reader-test--visible))))))

(ert-deftest claude-reader-test-tab-on-links-and-headings ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt
        "u1" nil (concat "# Head\nhttps://a.example/\n" (claude-reader-test--lines 30)))
       (claude-reader-test--reply "a1" "u1" "# Title\n\nhttps://b.example/"))
    (goto-char (claude-reader-test--find "https://a"))
    (execute-kbd-macro (kbd "TAB"))
    (should (looking-at-p "https://b"))
    (dolist (key '("TAB" "<backtab>"))
      (let ((bindings (mapcar (lambda (string)
                                (goto-char (claude-reader-test--find string))
                                (key-binding (kbd key)))
                              '("Head" "Title"))))
        (should (car bindings))
        (should (eq (car bindings) (cadr bindings)))))))

(ert-deftest claude-reader-test-tab-skips-hidden-links ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt
        "u1" nil (concat "https://a.example/\n" (claude-reader-test--lines 20)
                         "\nhttps://c.example/\nhttps://d.example/"))
       (claude-reader-test--reply
        "a1" "u1" "[`code`](https://e.example/) https://b.example/"))
    (goto-char (claude-reader-test--find "https://a"))
    ;; This link starts with hidden markup.
    (execute-kbd-macro (kbd "TAB"))
    (should (<= (claude-reader-test--find "[`code") (point)
                (claude-reader-test--find "code`")))
    (execute-kbd-macro (kbd "TAB"))
    (should (looking-at-p "https://b"))
    (execute-kbd-macro (kbd "<backtab> <backtab>"))
    (should (looking-at-p "https://a"))
    (claude-reader-toggle-fold)
    (goto-char (claude-reader-test--find "https://a"))
    (execute-kbd-macro (kbd "TAB"))
    (should (looking-at-p "https://c"))))

(ert-deftest claude-reader-test-tab-with-only-hidden-links ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt
        "u1" nil (concat (claude-reader-test--lines 20)
                         "\nhttps://c.example/\nhttps://d.example/")))
    (goto-char (point-min))
    (should-error (claude-reader-next-button 1) :type 'user-error)
    (should (bobp))))

(ert-deftest claude-reader-test-links-in-long-prompt ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt
        "u1" nil (concat "https://a.example/x and [label](https://b.example/y)\n"
                         (claude-reader-test--lines 30))))
    (let* ((opened nil)
           (browse-url-browser-function (lambda (url &rest _) (push url opened))))
      (dolist (string '("https://a" "label"))
        (let* ((pos (claude-reader-test--find string))
               (posn (list (selected-window) pos '(0 . 0) 0 nil pos)))
          (goto-char pos)
          ;; Emacs then turns a click of mouse-1 into mouse-2.
          (should (mouse-on-link-p pos))
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro (vector `(mouse-2 ,posn)))))
      (should (equal (nreverse opened)
                     '("https://a.example/x" "https://a.example/x"
                       "https://b.example/y" "https://b.example/y"))))))

(ert-deftest claude-reader-test-fold-with-table-any-width ()
  (cl-letf* ((width 100)
             ((symbol-function 'window-body-width) (lambda (&rest _) width))
             (row (concat "| x | " (string-join (make-list 40 "word") " ") " |\n")))
    (pcase-dolist (`(,rows . ,hidden) '((2 . nil) (30 . 22)))
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt
            "u1" nil (concat "| a | b |\n|-|-|\n"
                             (string-join (make-list rows row)))))
        (dolist (w '(100 30 100))
          (setq width w)
          (claude-reader--wrap-tables (selected-window))
          (font-lock-ensure)
          (let ((lines (split-string (claude-reader-test--visible) "\n")))
            (if hidden
                (should (equal (nth 11 lines) (format "↓ %d more lines" hidden)))
              (should-not (seq-some (lambda (line) (string-search "more lines" line))
                                    lines)))))))))

(ert-deftest claude-reader-test-fold-keeps-blocks-apart ()
  (dolist (end '("text" "- item" "> quote" "```\ncode\n```" "```\nopen"
                 "| a |\n|-|\n| b |" "<div>a</div>" "---"))
    (ert-info (end :prefix "Last block: ")
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt
            "u1" nil (concat (claude-reader-test--lines 20) "\n\n" end)))
        (let ((paragraph (treesit-parent-until
                          (treesit-node-at (claude-reader-test--find "↑ Show less") 'markdown)
                          "\\`paragraph\\'")))
          (should (equal (string-trim (treesit-node-text paragraph t)) "↑ Show less")))))))

;;; Subagents

(defconst claude-reader-test--report "# Result\n\nFound **three** files\n\n| a | b |\n|-|-|\n| 1 | 2 |"
  "A subagent's last reply.")

(defun claude-reader-test--notification (reply)
  "Return the text that tells Claude the background agent x1 ended with REPLY."
  (format "<task-notification>\n<task-id>x1</task-id>\n<status>completed</status>
<summary>Agent \"Look\" finished</summary>\n<result>%s</result>
<usage><tool_uses>1</tool_uses></usage>\n</task-notification>" reply))

(defun claude-reader-test--agent-result (uuid parent id reply)
  "Return the result of an Agent tool call: the subagent ID's REPLY, or nil."
  (claude-reader-test--entry
   "user" uuid parent nil
   `(message . ((content . [((type . "tool_result") (content . "hand-back"))])))
   `(toolUseResult . ((status . "completed") (agentId . ,id) (agentType . "Explore")
                      (content . ,(if reply `[((type . "text") (text . ,reply))] []))))))

(defun claude-reader-test--sidechain (line)
  (concat (string-remove-suffix "}\n" line) ",\"isSidechain\":true}\n"))

(defmacro claude-reader-test--with-agent (id meta entries &rest body)
  "Evaluate BODY with the files of the subagent ID beside this transcript.
META is what its .meta.json has, and ENTRIES its messages."
  (declare (indent 3) (debug t))
  `(let ((dir (file-name-sans-extension claude-reader--transcript)))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "subagents" dir) t)
           (write-region (json-serialize ,meta) nil
                         (format "%s/subagents/agent-%s.meta.json" dir ,id) nil 'silent)
           (write-region (mapconcat #'claude-reader-test--sidechain (list ,@entries))
                         nil (format "%s/subagents/agent-%s.jsonl" dir ,id) nil 'silent)
           ,@body)
       (dolist (buf (claude-reader--buffers))
         (when (buffer-local-value 'claude-reader--agent-id buf)
           (kill-buffer buf)))
       (delete-directory dir t))))

(ert-deftest claude-reader-test-report-folds ()
  "A background agent's reply unfolds below its line, however it arrives."
  (let ((text (claude-reader-test--notification claude-reader-test--report)))
    (dolist (entry (list (claude-reader-test--notified "u2" "u1" text "10:01:00")
                         (claude-reader-test--entry
                          "attachment" "u2" "u1" "10:01:00"
                          `(attachment . ((type . "queued_command")
                                          (commandMode . "task-notification")
                                          (origin . ((kind . "task-notification")))
                                          (prompt . ,text))))))
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt "u1" nil "Go") entry
           (claude-reader-test--reply "a1" "u2" "Thanks"))
        (let ((folded (claude-reader-test--visible)))
          (should (string-search "\n↳ Agent \"Look\" finished · Open conversation\n\nThanks"
                                 folded))
          (goto-char (claude-reader-test--find "Agent"))
          (execute-kbd-macro (kbd "TAB"))
          (should (string-search "Open conversation\nResult\n\nFound "
                                 (claude-reader-test--visible)))
          (should (string-search "\n↑ Show less\n\nThanks" (claude-reader-test--visible)))
          (should (claude-reader-test--bold-p "three"))
          (claude-reader-refresh)
          (should (string-search "\n↑ Show less\n\nThanks" (claude-reader-test--visible)))
          (push-button (claude-reader-test--find "Agent"))
          (should (equal (claude-reader-test--visible) folded))
          (goto-char (- (claude-reader-test--find "\nThanks") 1))
          (execute-kbd-macro (kbd "TAB"))
          (should (< (point) (claude-reader-test--find "Result")))
          (goto-char (1- (claude-reader-test--find "\nThanks")))
          (push-button (1- (point)))
          (should (equal (claude-reader-test--visible) folded))
          (goto-char (claude-reader-test--find "three"))
          (claude-reader-toggle-fold)
          (claude-reader-toggle-fold)
          (should-not (invisible-p (point)))
          (should (equal (length (claude-reader--imenu-index)) 1)))))))

(ert-deftest claude-reader-test-wrapped-line-indent ()
  "Wrapped lines have the indent and the background of their report or code block."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--agent-result
        "r1" "u1" "x1" "Found:\n\n- one two\n\n```\n  three\n```")
       (claude-reader-test--reply "a1" "r1" "```\n  four\n```"))
    (visual-wrap-prefix-mode 1)
    ;; As redisplay does, also for text that is still folded.
    (jit-lock-fontify-now (point-min) (point-max))
    (goto-char (claude-reader-test--find "Agent"))
    (claude-reader-toggle-fold)
    (jit-lock-fontify-now (point-min) (point-max))
    (should (eq (get-char-property (claude-reader-test--find "three") 'face)
                'claude-reader-opened))
    (pcase-dolist (`(,text . ,face) '(("one two" . claude-reader-opened)
                                      ("three" . claude-reader-opened)
                                      ("four" . markdown-ts-code-block-markup-hidden)))
      (let ((prefix (get-text-property (claude-reader-test--find text) 'wrap-prefix)))
        (should (equal prefix "  "))
        (should (memq face (ensure-list (get-text-property 0 'face prefix))))))))

(ert-deftest claude-reader-test-report-is-unescaped ()
  "A report shows the characters that its notification escapes."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--notified
        "u2" "u1" (claude-reader-test--notification
                   "`a &lt; b &amp;&amp; &lt;/result&gt; &amp;lt;`")))
    (should (claude-reader-test--shown-p "`a < b && </result> &lt;`\n"))))

(ert-deftest claude-reader-test-links-in-report ()
  "The links and headings of a report keep their own keys and clicks."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--agent-result
        "r1" "u1" "x1" "# Head\n\nhttps://a.example/x and [label](https://b.example/y)")
       (claude-reader-test--reply "a1" "r1" "# Title\n\nhttps://c.example/"))
    (goto-char (claude-reader-test--find "Open conversation"))
    (execute-kbd-macro (kbd "TAB"))
    (should (looking-at-p "https://c"))
    (goto-char (claude-reader-test--find "Agent"))
    (claude-reader-toggle-fold)
    (let* ((opened nil)
           (browse-url-browser-function (lambda (url &rest _) (push url opened))))
      (dolist (string '("https://a" "label"))
        (let ((pos (claude-reader-test--find string)))
          (goto-char pos)
          (should (mouse-on-link-p pos))
          (execute-kbd-macro (kbd "RET"))
          (execute-kbd-macro
           (vector `(mouse-2 (,(selected-window) ,pos (0 . 0) 0 nil ,pos))))))
      (should (equal (nreverse opened)
                     '("https://a.example/x" "https://a.example/x"
                       "https://b.example/y" "https://b.example/y"))))
    (goto-char (claude-reader-test--find "https://a"))
    (execute-kbd-macro (kbd "TAB"))
    (should (<= (claude-reader-test--find "[label") (point)
                (claude-reader-test--find "label]")))
    (should (eq (progn (goto-char (claude-reader-test--find "Head"))
                       (key-binding (kbd "TAB")))
                (progn (goto-char (claude-reader-test--find "Title"))
                       (key-binding (kbd "TAB")))))))

(ert-deftest claude-reader-test-agent-without-reply-opens ()
  "The conversation of a subagent that left no reply opens too."
  (claude-reader-test--with-reader ((claude-reader-test--prompt "u1" nil "Go"))
    (claude-reader-test--with-agent "x1" '((description . "Look"))
        ((claude-reader-test--prompt "s1" nil "Do it"))
      (claude-reader-test--add
       (claude-reader-test--notified
        "u2" "u1" "<task-id>x1</task-id><summary>Agent \"Look\" failed</summary>")
       (claude-reader-test--notified
        "u3" "u2" "<task-id>b1</task-id><summary>Command done</summary>")
       (claude-reader-test--agent-result "u4" "u3" "x1" nil))
      (let ((shown (claude-reader-test--visible)))
        (should (string-search "↳ Agent \"Look\" failed · Open conversation\n" shown))
        (should (string-search "↳ Command done\n" shown))
        (should (string-search "↳ Agent \"Look\" finished · Open conversation\n" shown)))
      (goto-char (claude-reader-test--find "Agent"))
      (execute-kbd-macro "o")
      (should (claude-reader-test--shown-p "Do it")))))

(ert-deftest claude-reader-test-click-opens-agent-in-its-window ()
  "A click in another window opens the conversation in the window clicked."
  (claude-reader-test--with-reader ((claude-reader-test--prompt "u1" nil "Go"))
    (claude-reader-test--with-agent "x1" '((description . "Look"))
        ((claude-reader-test--prompt "s1" nil "Do it"))
      (claude-reader-test--add
       (claude-reader-test--agent-result "r1" "u1" "x1" "reply"))
      (let ((window (selected-window))
            (button (claude-reader-test--find "Open conversation"))
            (other (split-window)))
        (select-window other)
        (switch-to-buffer (get-buffer-create "*scratch*"))
        (execute-kbd-macro (vector `(mouse-2 (,window ,button (0 . 0) 0 nil ,button))))
        (should (equal (buffer-name (window-buffer window)) "*Claude agent: Look*"))
        (should (equal (buffer-name (window-buffer other)) "*scratch*"))))))

(ert-deftest claude-reader-test-agent-links-in-worktree ()
  "File names in the messages of a subagent are relative to its worktree."
  (let* ((worktree (file-name-as-directory (make-temp-file "worktree" t)))
         (there (expand-file-name "only-there.el" worktree))
         (text "`./only-there.el` and [this](./only-there.el)")
         (opened nil))
    (unwind-protect
        (cl-letf (((symbol-function 'find-file-other-window)
                   (lambda (name) (push name opened)))
                  ((symbol-function 'ghostel--file-uri-decode) #'identity))
          (write-region "" nil there nil 'silent)
          (claude-reader-test--with-reader ((claude-reader-test--prompt "u1" nil "Go"))
            (claude-reader-test--with-agent "x1" `((worktreePath . ,worktree))
                ((claude-reader-test--reply "s1" nil text))
              (claude-reader-test--add
               (claude-reader-test--agent-result "r1" "u1" "x1" text))
              (dotimes (_ 2)
                (should (push-button (claude-reader-test--find "./only-there.el")))
                (should (push-button (claude-reader-test--find "this")))
                (goto-char (point-min))
                (unless claude-reader--agent-id
                  (goto-char (claude-reader-test--find "Agent"))
                  (claude-reader-open-agent)
                  (font-lock-ensure)))
              (should (equal opened (make-list 4 there)))
              (write-region (json-serialize '((parentAgentId . "x1"))) nil
                            (claude-reader--agent-file "y1" ".meta.json") nil 'silent)
              (should (equal (claude-reader--agent-directory "y1") worktree))
              (setq opened nil)
              (delete-directory worktree t)
              (push-button (claude-reader-test--find "this"))
              (claude-reader-refresh)
              (should (equal default-directory claude-reader--session-directory))
              (quit-window)
              (push-button (claude-reader-test--find "this"))
              (should (equal opened (make-list 2 (expand-file-name "only-there.el")))))))
      (when (file-directory-p worktree)
        (delete-directory worktree t)))))

(ert-deftest claude-reader-test-waited-agent-starts-no-work ()
  "A turn whose start is hidden is not timed from a report in it."
  (claude-reader-test--with-reader
      ((claude-reader-test--command "u1" nil "/theme" "10:00:00")
       (claude-reader-test--agent-result "r1" "u1" "x1" "reply")
       (claude-reader-test--done "d1" "r1" "10:10:00"))
    (should (equal (claude-reader-test--ends) '("done")))))

(ert-deftest claude-reader-test-queued-report-without-origin ()
  "A queued report shows by its commandMode alone."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--queued
        "u2" "u1" (claude-reader-test--notification "reply") nil "task-notification"))
    (should (claude-reader-test--shown-p "Agent \"Look\" finished"))))

(ert-deftest claude-reader-test-queued-task-without-report ()
  "A background command's notification during work stays hidden."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--queued
        "u2" "u1" "<task-notification><summary>Command</summary></task-notification>"
        nil "task-notification"))
    (should-not (claude-reader-test--shown-p "Command"))))

(ert-deftest claude-reader-test-report-table-fits ()
  "Fitting a report's table in another width leaves all of it folded."
  (cl-letf* ((width 100)
             ((symbol-function 'window-body-width) (lambda (&rest _) width)))
    (claude-reader-test--with-reader
        ((claude-reader-test--prompt "u1" nil "Go")
         (claude-reader-test--agent-result
          "r1" "u1" "x1" (concat "| a | b |\n|-|-|\n| x | "
                                 (string-join (make-list 40 "word") " ") " |")))
      (let ((folded (claude-reader-test--visible)))
        (dolist (w '(100 30 100))
          (setq width w)
          (claude-reader--wrap-tables (selected-window))
          (should (equal (claude-reader-test--visible) folded)))))))

(defconst claude-reader-test--pointer
  "This agent's report was delivered to you as a message from \"x1\"."
  "What stands for the report of a subagent that handed it back.")

(defun claude-reader-test--handback (report)
  "Return the origin of the message in which the subagent x1 hands back REPORT."
  `((kind . "peer") (from . "x1") (name . "Explore") (handback . t)
    (handbackReportText . ,report)))

(ert-deftest claude-reader-test-handed-back-report ()
  "A report that came as a message shows once, however Claude got it."
  (let* ((origin (claude-reader-test--handback "the report"))
         (queued (claude-reader-test--queued "u2" "u1" "wrapped" nil nil origin))
         (idle (claude-reader-test--entry
                "user" "u2" "u1" nil `(origin . ,origin) '(isMeta . t)
                '(message . ((content . "wrapped")))))
         (notified (claude-reader-test--notified
                    "u3" "u2" (claude-reader-test--notification
                               claude-reader-test--pointer)))
         (waited (claude-reader-test--agent-result
                  "u3" "u2" "x1" claude-reader-test--pointer)))
    (dolist (entries (list (list queued notified) (list idle notified)
                           (list waited queued)))
      (claude-reader-test--with-reader
          ((claude-reader-test--prompt "u1" nil "Go") (car entries) (cadr entries))
        (let ((shown (claude-reader-test--visible)))
          (should (string-search "\n↳ Agent \"Explore\" finished · Open conversation\n"
                                 shown))
          (should (= (cl-count ?↳ shown) 1)))
        (goto-char (claude-reader-test--find "Agent"))
        (execute-kbd-macro (kbd "TAB"))
        (should (claude-reader-test--shown-p "the report"))))))

(ert-deftest claude-reader-test-handed-back-report-in-body ()
  "A report that is only in its message shows without the message's indent."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--queued
        "u2" "u1" "wrapped" nil nil
        '((kind . "peer") (from . "x1") (name . "Explore") (handback . t)
          (body . "A preamble. The report follows:\n  ```\n  a\n    b\n  ```"))))
    (should (claude-reader-test--shown-p "\na\n  b\n"))
    (should-not (claude-reader-test--shown-p "preamble"))))

(ert-deftest claude-reader-test-handed-back-report-not-found ()
  "A subagent whose report is not found still has its conversation to open."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--queued
        "u2" "u1" "wrapped" nil nil
        '((kind . "peer") (from . "x1") (name . "Explore") (handback . t)
          (body . "In a form not known."))))
    (should (string-search "\n↳ Agent \"Explore\" finished · Open conversation\n"
                           (claude-reader-test--visible)))))

(ert-deftest claude-reader-test-handed-back-report-starts-no-work ()
  "A turn whose start is hidden is not timed from a report handed back in it."
  (claude-reader-test--with-reader
      ((claude-reader-test--command "u1" nil "/theme" "10:00:00")
       (claude-reader-test--queued
        "u2" "u1" "wrapped" "10:09:00" nil (claude-reader-test--handback "r"))
       (claude-reader-test--done "d1" "u2" "10:10:00"))
    (should (equal (claude-reader-test--ends) '("done")))))

(ert-deftest claude-reader-test-agent-conversation-ends-with-report ()
  "A subagent's conversation shows the report that it handed back."
  (claude-reader-test--with-reader ((claude-reader-test--prompt "u1" nil "Go"))
    (claude-reader-test--with-agent "x1" '((description . "Look"))
        ((claude-reader-test--prompt "s1" nil "Do it")
         (claude-reader-test--entry
          "assistant" "s2" "s1" nil
          '(message . ((content . [((type . "tool_use") (name . "SubagentHandback")
                                    (input . ((message . "the report"))))])))))
      (claude-reader-test--add
       (claude-reader-test--agent-result "r1" "u1" "x1" "reply"))
      (goto-char (claude-reader-test--find "Agent"))
      (claude-reader-open-agent)
      (should (claude-reader-test--shown-p "the report"))
      (should-not (claude-reader-test--shown-p "SubagentHandback")))))

(ert-deftest claude-reader-test-open-agent ()
  "A subagent's conversation opens in a reader of its own, and follows it."
  (claude-reader-test--with-reader ((claude-reader-test--prompt "u1" nil "Go"))
    (claude-reader-test--with-agent "x1" '((description . "Look at files"))
        ((claude-reader-test--prompt "s1" nil "Do it")
         (claude-reader-test--tool "s2" "s1" "Say hi")
         (claude-reader-test--reply "s4" "s2" "final"))
      (claude-reader-test--add
       (claude-reader-test--agent-result "r1" "u1" "x1" "final"))
      (should (claude-reader-test--shown-p "Agent \"Look at files\" finished"))
      (goto-char (point-min))
      (should-error (claude-reader-open-agent) :type 'user-error)
      (claude-reader-test--add
       (claude-reader-test--agent-result "r2" "r1" "x2" "without files"))
      (goto-char (claude-reader-test--find "Agent \"Explore\" finished"))
      (should-error (claude-reader-open-agent) :type 'user-error)
      (goto-char (claude-reader-test--find "Agent"))
      (let ((reader (current-buffer)))
        (execute-kbd-macro "o")
        (should claude-reader--agent-id)
        (should (bobp))
        (dolist (string '("Do it" "- Bash: Say hi" "final"))
          (should (claude-reader-test--shown-p string)))
        (claude-reader-test--add
         (claude-reader-test--sidechain
          (claude-reader-test--reply "s5" "s4" "more")))
        (should (claude-reader-test--shown-p "more"))
        (should-error (claude-reader-terminal) :type 'user-error)
        (let ((agent (current-buffer)))
          (quit-window)
          (should (eq (current-buffer) reader))
          (goto-char (claude-reader-test--find "Agent"))
          (claude-reader-open-agent)
          (should (eq (current-buffer) agent)))))))

;;; Branches

(ert-deftest claude-reader-test-branch-replaces-rest ()
  "An edited prompt takes the place of what followed, and windows stay."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "first")
       (claude-reader-test--reply
        "a1" "u1" (mapconcat (lambda (i) (format "line %d\n" i))
                             (number-sequence 1 80) "\n"))
       (claude-reader-test--prompt "u2" "a1" "second")
       (claude-reader-test--reply "a2" "u2" "left"))
    (let ((start (claude-reader-test--find "line 35"))
          (point (claude-reader-test--find "line 40")))
      (set-window-start nil start)
      (set-window-point nil point)
      (claude-reader-test--add (claude-reader-test--prompt "u3" "a1" "edited"))
      (should (claude-reader-test--shown-p "edited"))
      (should-not (claude-reader-test--shown-p "second"))
      (should-not (claude-reader-test--shown-p "left"))
      (should (equal (list (window-start) (window-point)) (list start point))))))

(ert-deftest claude-reader-test-branch-from-start ()
  "A new first prompt, which has no parent, replaces the whole conversation."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "first")
       (claude-reader-test--reply "a1" "u1" "left"))
    (claude-reader-test--add (claude-reader-test--prompt "u2" nil "edited"))
    (should-not (claude-reader-test--shown-p "left"))
    (should (length= claude-reader--prompts 1))))

(ert-deftest claude-reader-test-window-at-end-follows ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "first"))
    (set-window-point nil (point-max))
    (claude-reader-test--add (claude-reader-test--reply "a1" "u1" "reply"))
    (should (= (window-point) (point-max)))
    (claude-reader-test--add (claude-reader-test--prompt "u2" "u1" "edited"))
    (should (= (window-point) (point-max)))))

(ert-deftest claude-reader-test-appended-as-read-at-once ()
  "Lines that come one by one show as when they are read together."
  (let ((entries (list (claude-reader-test--prompt "u1" nil "first" "10:00:00")
                       (claude-reader-test--tool "a1" "u1" "one")
                       (claude-reader-test--tool "a2" "a1" "two")
                       (claude-reader-test--done "d1" "a2" "10:00:10")
                       (claude-reader-test--event "u2" "d1" "event" "10:01:00")
                       (claude-reader-test--reply "a3" "u2" "| a |\n|-|\n| long |")
                       (claude-reader-test--done "d2" "a3" "10:02:00")
                       (claude-reader-test--prompt "u3" "d1" "branch" "10:03:00")))
        (whole nil))
    (claude-reader-test--with-reader ((string-join entries))
      (setq whole (claude-reader-test--text)))
    (claude-reader-test--with-reader ()
      (mapc #'claude-reader-test--add entries)
      (should (equal (claude-reader-test--text) whole)))))

;;; Windows

(ert-deftest claude-reader-test-refresh-keeps-windows ()
  "Reading the transcript again leaves point and the windows where they are."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--reply "a1" "u1" (claude-reader-test--lines 100)))
    (let ((other (split-window))
          (start (claude-reader-test--find "line 40"))
          (point (claude-reader-test--find "line 45")))
      (set-window-start nil start)
      (goto-char point)
      (set-window-point other (point-max))
      (execute-kbd-macro "g")
      (should (= (window-start) start))
      (should (= (point) point))
      (should (= (window-point other) (point-max)))
      ;; Claude Code rewrote the transcript, now shorter.
      (write-region (concat (claude-reader-test--prompt "u1" nil "Go")
                            (claude-reader-test--reply
                             "a1" "u1" (claude-reader-test--lines 90)))
                    nil claude-reader--transcript nil 'silent)
      (claude-reader--update)
      (should-not (claude-reader-test--shown-p "line 95"))
      (should (= (window-start) start))
      (should (= (point) point))
      ;; What the window showed is gone.
      (write-region (claude-reader-test--prompt "u1" nil "Go")
                    nil claude-reader--transcript nil 'silent)
      (claude-reader--update)
      (should (eobp))
      (should (< (window-start) (point-max))))))

(ert-deftest claude-reader-test-no-parsers-before-display ()
  "Redisplay does not create the inline parsers of a whole conversation."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "Go")
       (claude-reader-test--reply "a1" "u1" "some **bold** text"))
    (claude-reader-refresh)
    (run-hook-with-args 'pre-redisplay-functions (selected-window))
    (should (equal (treesit-parser-list nil nil t)
                   (list treesit-primary-parser)))))

;;; Times

(ert-deftest claude-reader-test-dates ()
  "Prompts and the ends of turns show their dates."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "first" "2026-01-01T12:00:00")
       (claude-reader-test--done "d1" "u1" "2026-01-03T12:00:00"))
    ;; The days depend on the time zone.
    (let ((time "[0-9]\\{2\\}:[0-9]\\{2\\}"))
      (should (string-match-p
               (format (concat "\\`❯ 2026-01-0[12] %1$s\n\nfirst\n\n"
                               "✓ 2026-01-0[34] %1$s · 48h 0m\n\\'")
                       time)
               (claude-reader-test--text)))
      (should (string-match-p (format "\\`01-0[12] %s first\\'" time)
                              (caar (claude-reader--imenu-index)))))))

(ert-deftest claude-reader-test-time-ignores-local-command ()
  "A command such as /theme starts no work, so the next prompt's time is its own."
  (claude-reader-test--with-reader
      ((claude-reader-test--command "u1" nil "/theme" "10:00:00")
       (claude-reader-test--prompt "u2" "u1" "hello" "11:00:00")
       (claude-reader-test--done "d1" "u2" "11:00:30"))
    (should (equal (claude-reader-test--ends) '("30s")))))

(ert-deftest claude-reader-test-time-of-queued-message ()
  "A message sent while Claude works joins that work."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "work" "10:00:00")
       (claude-reader-test--queued "q1" "u1" "more" "10:04:00")
       (claude-reader-test--done "d1" "q1" "10:05:00"))
    (should (equal (claude-reader-test--ends) '("5m 0s")))))

(ert-deftest claude-reader-test-time-goes-on-with-event ()
  "A turn that an event starts goes on with the work, whose first end is removed."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "work" "10:00:00")
       (claude-reader-test--done "d1" "u1" "10:01:00")
       (claude-reader-test--event "u2" "d1" "report" "10:09:00")
       (claude-reader-test--done "d2" "u2" "10:10:00"))
    (should (equal (claude-reader-test--ends) '("10m 0s")))
    ;; No empty line is left of the first end.
    (should (string-search "work\n\n↳ report\n\n✓" (claude-reader-test--text)))))

(ert-deftest claude-reader-test-one-end-after-thinking ()
  "The thinking of a turn's last message, an entry of its own, adds no end."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "work" "10:00:00")
       (claude-reader-test--done "a1" "u1" "10:00:04"
                                 '((type . "thinking") (thinking . "")))
       (claude-reader-test--done "a2" "a1" "10:00:05"
                                 '((type . "text") (text . "reply"))))
    (should (equal (claude-reader-test--ends) '("5s")))
    (should (string-match-p "reply\n\n✓ .* · 5s" (claude-reader-test--text)))))

(ert-deftest claude-reader-test-shell-command ()
  "A command typed after ! shows as a prompt, and starts the work."
  (claude-reader-test--with-reader
      ((claude-reader-test--entry
        "user" "u1" nil "10:00:00"
        '(message . ((content . "<bash-input> ls *_a* *_b*</bash-input>"))))
       (claude-reader-test--entry
        "user" "u2" "u1" "10:00:01"
        '(message . ((content . "<bash-stdout>x_a</bash-stdout><bash-stderr></bash-stderr>"))))
       (claude-reader-test--done "a1" "u2" "10:00:05"))
    (should (claude-reader-test--shown-p "`! ls *_a* *_b*`\n"))
    (should-not (claude-reader-test--shown-p "bash-"))
    (should (equal (claude-reader-test--ends) '("5s")))))

(ert-deftest claude-reader-test-interrupt-ends-work ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "work" "10:00:00")
       (claude-reader-test--prompt "u2" "u1" "[Request interrupted by user]" "10:00:20")
       (claude-reader-test--prompt "u3" "u2" "again" "10:30:00")
       (claude-reader-test--done "d1" "u3" "10:30:05"))
    (should (equal (claude-reader-test--ends) '("interrupted after 20s" "5s")))))

;;; Models

(ert-deftest claude-reader-test-model-name ()
  (pcase-dolist (`(,id . ,name) '(("claude-opus-5-6" . "Opus 5.6")
                                  ("claude-haiku-4-5-20251001" . "Haiku 4.5")
                                  ("claude-sonnet-4-20250514" . "Sonnet 4")
                                  ("claude-3-5-sonnet-20241022"
                                   . "claude-3-5-sonnet-20241022")))
    (should (equal (claude-reader--model-name id) name))))

(ert-deftest claude-reader-test-turn-model ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "one")
       (claude-reader-test--reply "a1" "u1" "first" "claude-opus-5-6" "high")
       (claude-reader-test--reply "a2" "a1" "last" "claude-opus-5-6" "low")
       (claude-reader-test--reply "a3" "a2" "API Error" "<synthetic>")
       (claude-reader-test--done "d1" "a3" "10:00:05")
       (claude-reader-test--prompt "u2" "d1" "two" "10:01:00")
       (claude-reader-test--reply "a4" "u2" "no effort" "claude-haiku-4-5")
       (claude-reader-test--done "d2" "a4" "10:01:06")
       (claude-reader-test--prompt "u3" "d2" "three" "10:02:00")
       (claude-reader-test--prompt "u4" "u3" "[Request interrupted by user]"
                                   "10:02:07"))
    (should (claude-reader-test--shown-p " · 5s · Opus 5.6 low\n"))
    (should (claude-reader-test--shown-p " · 6s · Haiku 4.5\n"))
    (should (claude-reader-test--shown-p " · interrupted after 7s\n"))
    (should (equal (claude-reader-test--ends) '("5s" "6s" "interrupted after 7s")))))

(ert-deftest claude-reader-test-context-growth ()
  "A turn's end shows what the turn added to the conversation, and the total."
  (let ((done (lambda (uuid parent read written)
                (claude-reader-test--done
                 uuid parent nil nil
                 `((input_tokens . 2) (cache_read_input_tokens . ,(- read 2))
                   (output_tokens . ,written))))))
    (claude-reader-test--with-reader
        ((claude-reader-test--prompt "u1" nil "one")
         ;; The system prompt, read before the first reply, does not count.
         (funcall done "a1" "u1" 58000 340)
         (claude-reader-test--prompt "u2" "a1" "two")
         (funcall done "a2" "u2" 65000 2000)
         (claude-reader-test--prompt "u3" "a2" "compacted")
         (funcall done "a3" "u3" 30000 1000)
         (claude-reader-test--prompt "u4" "a3" "no reply")
         (claude-reader-test--prompt "u5" "u4" "[Request interrupted by user]"))
      (dolist (end '("0s · +340 (58k)" "0s · +8.7k (67k)" "0s · -36k (31k)"
                     "interrupted after 0s"))
        (should (claude-reader-test--shown-p (concat " · " end "\n")))))))

(ert-deftest claude-reader-test-malformed-model ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hello")
       (claude-reader-test--reply "a1" "u1" "bad" "claude-opus-5-6" 3)
       (claude-reader-test--reply "a2" "a1" "good" "claude-opus-5-6" "high"))
    (should-not (claude-reader-test--shown-p "bad"))
    (should (claude-reader-test--shown-p "good"))))

(ert-deftest claude-reader-test-status ()
  (let* ((claude-reader--status-directory (make-temp-file "claude-reader-test" t))
         (status (expand-file-name "id.json" claude-reader--status-directory))
         (now (floor (float-time))))
    (unwind-protect
        (claude-reader-test--with-reader
            ((claude-reader-test--prompt "u1" nil "hello"))
          (setq claude-reader--session-id "id")
          (claude-reader--update)
          (should (equal (claude-reader--header-line) " 1/1"))
          (write-region (json-serialize
                         `((model . "claude-opus-5-6")
                           (effort . "high")
                           (context . 85)
                           (five_hour . ((used . 30) (resets_at . ,(+ now 16230))))
                           (seven_day . ((used . 55) (resets_at . ,(+ now 277230))))))
                        nil status nil 'silent)
          (claude-reader--update)
          (should (equal claude-reader--mode-line-info
                         "  Opus 5.6 high  85%"))
          (should (string-match-p "30%% (4.5h)  55%%/[0-9]+%% (3d5h)\\'"
                                  (claude-reader--header-line)))
          ;; With images, the context usage also has a bar.
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                    ((symbol-function 'image-type-available-p)
                     (lambda (&rest _) t)))
            (claude-reader--update))
          (should (text-property-not-all
                   0 (length claude-reader--mode-line-info) 'display nil
                   claude-reader--mode-line-info))
          ;; A limit that was reset since it was saved is out of date.
          (write-region (json-serialize
                         `((model . "claude-opus-5-6")
                           (five_hour . ((used . 30) (resets_at . ,(- now 1))))))
                        nil status nil 'silent)
          (claude-reader--update)
          (should (equal claude-reader--mode-line-info "  Opus 5.6"))
          (should (equal (claude-reader--header-line) " 1/1")))
      (delete-directory claude-reader--status-directory t))))

(ert-deftest claude-reader-test-context-levels ()
  (pcase-dolist (`(,context ,face) '((49 nil)
                                     (50 claude-reader-usage-high)
                                     (80 claude-reader-usage-very-high)))
    (let ((info (claude-reader--format-mode-line nil context)))
      (should (eq (get-text-property (string-search "%" info) 'face info)
                  face)))))

(ert-deftest claude-reader-test-limit-levels ()
  "The 7d limit's level is that of the used share of today's 20%."
  (pcase-dolist (`(,used ,budget ,face)
                 '((49 nil nil)
                   (50 nil claude-reader-usage-high)
                   (80 nil claude-reader-usage-very-high)
                   (69 80 nil)
                   (70 80 claude-reader-usage-high)
                   (76 80 claude-reader-usage-very-high)))
    (should (eq (get-text-property 0 'face (claude-reader--format-limit
                                            `((used . ,used)) #'ignore budget))
                face))))

(ert-deftest claude-reader-test-weekly-budget ()
  "Each weekday adds 20%, and a weekend day has Monday's budget."
  (let ((reset (lambda (day hour)
                 (time-convert (encode-time (list 0 0 hour day 1 2027 nil -1 nil))
                               'integer))))
    ;; The window is from Wednesday, January 6 at 9:00 to the 13th.
    (pcase-dolist (`(,day ,hour ,budget)
                   '((6 9 20) (7 8 20) (7 9 40) (8 9 60) (9 9 80) (10 9 80)
                     (11 9 80) (12 9 100) (13 8 100)))
      (should (eql (claude-reader--weekly-budget (funcall reset 13 9)
                                                 (funcall reset day hour))
                   budget)))))

(ert-deftest claude-reader-test-reader-name ()
  "Before the first message, a reader is named by its terminal's title."
  (let ((terminal (generate-new-buffer "*ghostel: Fix the bug*"))
        (reader nil))
    (unwind-protect
        (cl-letf (((symbol-function 'claude-reader-terminal-session-id)
                   (lambda (_) "no-transcript-yet"))
                  ((symbol-function 'claude-reader--show-status) #'ignore))
          (setq reader (claude-reader--buffer-for terminal))
          (should (equal (buffer-name reader) "*Claude reader: Fix the bug*")))
      (when reader (kill-buffer reader))
      (kill-buffer terminal))))

(ert-deftest claude-reader-test-name-follows-title ()
  "The reader is named by the title that the user gave, or else the last one."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hello"))
    (pcase-dolist (`(,type ,key ,title ,name)
                   '(("last-prompt" lastPrompt "hello" "hello")
                     ("ai-title" aiTitle "Greeting" "Greeting")
                     ("last-prompt" lastPrompt "bye" "Greeting")
                     ("custom-title" customTitle "名前" "名前")
                     ("custom-title" customTitle "" "名前")
                     ("ai-title" aiTitle "Farewell" "名前")))
      (claude-reader-test--add
       (concat (json-serialize `((type . ,type) (,key . ,title))) "\n"))
      (should (equal (buffer-name) (format "*Claude reader: %s*" name))))))

(ert-deftest claude-reader-test-new-session-in-terminal ()
  "A new session empties and renames the reader before it has a transcript."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hello"))
    (let ((session (make-temp-file "session" nil nil
                                   "{\"sessionId\":\"no-transcript-yet\"}"))
          (terminal (generate-new-buffer "*ghostel: Claude Code*")))
      (unwind-protect
          (cl-letf (((symbol-function 'claude-reader--session-file)
                     (lambda (_) session)))
            (setq claude-reader--terminal terminal)
            (claude-reader--update)
            (should-not (claude-reader-test--shown-p "hello"))
            (should (equal (buffer-name) "*Claude reader: Claude Code*")))
        (kill-buffer terminal)
        (delete-file session)))))

(ert-deftest claude-reader-test-header-line-percent ()
  "A highlighted limit's % is highlighted with the rest of it."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hello"))
    (setq claude-reader--limits
          (propertize "85%" 'face 'claude-reader-usage-high))
    (let* ((line (claude-reader--header-line))
           (sign (string-search "%" line)))
      (dolist (i (list sign (1+ sign)))
        (should (memq 'claude-reader-usage-high
                      (ensure-list (get-text-property i 'face line))))))))

(ert-deftest claude-reader-test-header-line-fits ()
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil (make-string 300 ?あ)))
    (setq claude-reader--limits "30% (4.5h)  55%/60% (3d5h)")
    (set-window-margins nil 10 10)
    (set-window-start nil (1- (point-max)))
    (let* ((line (claude-reader--header-line))
           ;; %% shows as one %.
           (width (string-width (string-replace "%%" "%" line))))
      (should (string-search "↑ あ" line))
      ;; The header line spans the margins too.
      (should (> width (+ (window-width) 10)))
      (should (<= width (+ (window-width) 20))))))

(ert-deftest claude-reader-test-btw ()
  "A side question starts a named fork of the shown session, in a reader.
Quitting that reader shows the fork's terminal in its window."
  (claude-reader-test--with-reader
      ((claude-reader-test--prompt "u1" nil "hello"))
    (delete-other-windows)
    (let ((id (file-name-base claude-reader--transcript))
          (directory default-directory)
          (original (selected-window))
          (question "What's `this`?\n$HOME \"質問\"")
          (command nil)
          (terminal nil))
      (cl-letf (((symbol-function 'ghostel-exec)
                 (lambda (buffer _shell args)
                   (setq terminal buffer
                         command (split-string-shell-command
                                  (string-remove-suffix " || read -r _"
                                                        (cadr args))))))
                ((symbol-function 'ghostel-foreground-pid) #'ignore)
                ((symbol-function 'claude-reader--show-status) #'ignore))
        (claude-reader-btw question)
        (let ((reader (current-buffer)))
          (unwind-protect
              (progn
                (should (derived-mode-p 'claude-reader-mode))
                (should (eq (window-in-direction 'right original)
                            (selected-window)))
                (should (equal default-directory directory))
                (should (eq (claude-reader-terminal) terminal))
                (quit-window)
                (should (eq (window-buffer) terminal))
                (should (= (length (window-list)) 2)))
            (kill-buffer reader)
            (kill-buffer terminal))))
      (should (equal command
                     `("claude" "--resume" ,id "--fork-session"
                       "--name" "btw: What's `this`? $HOME \"質問\""
                       "--" ,(concat question " ")))))
    (set-buffer (window-buffer))
    (setq claude-reader--agent-id "x")
    (should-error (claude-reader-btw "question") :type 'user-error)))

(provide 'claude-reader-test)
;;; claude-reader-test.el ends here
