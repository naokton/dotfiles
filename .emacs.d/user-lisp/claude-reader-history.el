;;; claude-reader-history.el --- Find past Claude Code sessions -*- lexical-binding: t; -*-

;;; Commentary:

;; Lists the Claude Code sessions of all projects, and opens them in
;; claude-reader.

;;; Code:

(require 'claude-reader)
(require 'seq)
(require 'subr-x)

(declare-function consult--lookup-candidate "consult")
(declare-function consult--read "consult")
(declare-function consult--tofu-append "consult")

(defvar claude-reader-history--list-history nil)

;;; Sessions

(defun claude-reader-history--root ()
  (expand-file-name "projects/" claude-reader-directory))

(defun claude-reader-history--rg (files &rest args)
  "Insert what ripgrep finds with ARGS in the transcripts FILES, or all if nil."
  (let ((default-directory (claude-reader-history--root))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (apply #'call-process "rg" nil '(t nil) nil
           "--no-config" "--no-ignore" "--no-heading" "--with-filename" "--null"
           "--no-line-number" "--color=never"
           ;; A crash can leave NUL bytes in a transcript.
           "--text"
           ;; "." as the glob would not match below a symlink's name.
           (append args (if files (cons "--" files) '("--glob=/*/*.jsonl" "--" "."))))))

(defun claude-reader-history--each-line (function)
  "Call FUNCTION with the file name of each line found, point being after it."
  (goto-char (point-min))
  (while (not (eobp))
    (let ((next (pos-bol 2)))
      (when (search-forward "\0" next t)
        (funcall function (expand-file-name
                           (buffer-substring-no-properties (pos-bol) (1- (point)))
                           (claude-reader-history--root))))
      (goto-char next))))

(defun claude-reader-history--titles ()
  "Return a hash table from transcripts to (RANK . TITLE), of the highest rank."
  (let ((titles (make-hash-table :test #'equal)))
    (with-temp-buffer
      (claude-reader-history--rg
       nil "--regexp=^\\{\"type\":\"(custom-title|ai-title|last-prompt)\",\"(customTitle|aiTitle|lastPrompt)\":")
      (claude-reader-history--each-line
       (lambda (file)
         (when-let* ((entry (ignore-errors (claude-reader--parse-entry)))
                     (title (seq-some (pcase-lambda (`(,key . ,rank))
                                        (when-let* ((text (alist-get key entry)))
                                          (cons rank text)))
                                      '((customTitle . 2) (aiTitle . 1) (lastPrompt . 0))))
                     ((>= (car title) (car (gethash file titles '(0))))))
           (puthash file title titles)))))
    titles))

(defun claude-reader-history--directories ()
  "Return a hash table from transcripts to the directory each started in."
  (let ((directories (make-hash-table :test #'equal)))
    (with-temp-buffer
      (claude-reader-history--rg
       nil "--max-count=1" "--only-matching" "--regexp=\"cwd\":\"([^\"\\\\]|\\\\.)*\"")
      (claude-reader-history--each-line
       (lambda (file)
         (unless (gethash file directories)
           (search-forward ":")
           (puthash file (json-parse-buffer) directories)))))
    directories))

(defun claude-reader-history--sessions ()
  "Return the sessions, newest first, as plists of :file :time :title :directory."
  (let ((titles (claude-reader-history--titles))
        (sessions nil))
    (maphash
     (lambda (file directory)
       (when-let* ((attributes (file-attributes file))
                   ;; Older versions kept the subagents' transcripts here too.
                   ((not (string-prefix-p "agent-" (file-name-nondirectory file)))))
         (push (list :file file
                     :time (file-attribute-modification-time attributes)
                     :title (truncate-string-to-width
                             (string-clean-whitespace
                              (cdr (gethash file titles '(0 . "(untitled)"))))
                             100 nil nil "…")
                     :directory directory)
               sessions)))
     (claude-reader-history--directories))
    (or (sort sessions :key (lambda (session) (plist-get session :time))
              :lessp #'time-less-p :reverse t)
        (user-error "No sessions found"))))

(defun claude-reader-history--time (session)
  (format-time-string "%Y-%m-%d %H:%M" (plist-get session :time)))

(defun claude-reader-history--project (session)
  (file-name-nondirectory (directory-file-name (plist-get session :directory))))

(defun claude-reader-history--open (session)
  (claude-reader-open-transcript
   (plist-get session :file)
   (plist-get session :title)
   (plist-get session :directory)))

(defun claude-reader-history--session-line (session width)
  (concat (propertize (claude-reader-history--time session) 'face 'shadow)
          "  "
          (propertize (truncate-string-to-width
                       (claude-reader-history--project session) width nil ?\s "…")
                      'face 'font-lock-keyword-face)
          "  "
          (plist-get session :title)))

;;; Commands

;;;###autoload
(defun claude-reader-history ()
  "Choose a Claude Code session of any project, and show it in a reader."
  (interactive)
  (require 'consult)
  (let* ((sessions (claude-reader-history--sessions))
         (width (min 24 (apply #'max (mapcar (lambda (session)
                                               (string-width
                                                (claude-reader-history--project session)))
                                             sessions)))))
    (claude-reader-history--open
     (consult--read
      (seq-map-indexed
       (lambda (session i)
         (consult--tofu-append
          (propertize (claude-reader-history--session-line session width)
                      'consult--candidate session)
          i))
       sessions)
      :prompt "Session: "
      :lookup #'consult--lookup-candidate
      :history 'claude-reader-history--list-history
      :require-match t
      :sort nil))))

(provide 'claude-reader-history)
;;; claude-reader-history.el ends here
