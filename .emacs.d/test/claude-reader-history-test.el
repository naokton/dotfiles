;;; claude-reader-history-test.el --- Tests for claude-reader-history -*- lexical-binding: t; -*-

;;; Commentary:

;; They need ripgrep, and the helpers of claude-reader-test.el, which says how
;; to run them.

;;; Code:

(require 'claude-reader-test)
(require 'claude-reader-history)

(defmacro claude-reader-history-test--with-files (files &rest body)
  "Evaluate BODY with the transcripts FILES, lists (NAME AGE LINE...).
NAME is relative to the projects directory, and AGE in seconds."
  (declare (indent 1) (debug t))
  `(let* ((claude-reader-directory
           (file-name-as-directory (make-temp-file "claude-reader-history" t))))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name ,age . ,lines) ,files)
             (let ((file (expand-file-name (concat "projects/" name)
                                           claude-reader-directory))
                   (coding-system-for-write 'utf-8-unix))
               (make-directory (file-name-directory file) t)
               (with-temp-file file
                 (dolist (line lines)
                   (insert (if (multibyte-string-p line)
                               line
                             (decode-coding-string line 'utf-8)))))
               (set-file-times file (time-subtract nil age))))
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

(ert-deftest claude-reader-history-test-sessions ()
  "Sessions are listed newest first, with a name before other titles."
  (claude-reader-history-test--with-files
      (list (list "-w-old/1.jsonl" 100
                  (claude-reader-history-test--directory "/w/old")
                  (claude-reader-history-test--line
                   '(type . "custom-title") '(customTitle . "名前"))
                  (claude-reader-history-test--line
                   '(type . "ai-title") '(aiTitle . "generated")))
            (list "-w-new/2.jsonl" 10
                  (claude-reader-history-test--directory "/w/new")
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(lastPrompt . "one"))
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(lastPrompt . "two\nlines"))
                  ;; As after a rewind.
                  (claude-reader-history-test--line
                   '(type . "last-prompt") '(leafUuid . "0")))
            (list "-w-new/agent-3.jsonl" 1
                  (claude-reader-history-test--directory "/w/new"))
            (list "-w-new/2/subagents/agent-4.jsonl" 1
                  (claude-reader-history-test--directory "/w/new"))
            (list "-w-new/5.jsonl" 1
                  (claude-reader-history-test--line '(type . "mode"))))
    (should (equal (mapcar (lambda (session)
                             (list (claude-reader-history--project session)
                                   (plist-get session :title)))
                           (claude-reader-history--sessions))
                   '(("new" "two lines") ("old" "名前"))))))

(ert-deftest claude-reader-history-test-subagent-has-no-terminal ()
  "A subagent's conversation cannot be resumed."
  (claude-reader-history-test--with-files
      (list (list "-w/1.jsonl" 1
                  (claude-reader-history-test--directory "/w")
                  (claude-reader-test--prompt "1" "a" "one"))
            (list "-w/1/subagents/agent-x.jsonl" 1
                  (claude-reader-test--prompt "1" "a" "do")))
    (save-window-excursion
      (claude-reader-history--open (car (claude-reader-history--sessions)))
      (claude-reader--show-agent "x")
      (should (equal claude-reader--agent-id "x"))
      (should-error (claude-reader-show-terminal) :type 'user-error))))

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
       (list (list "-w/1.jsonl" 1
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

(provide 'claude-reader-history-test)
;;; claude-reader-history-test.el ends here
