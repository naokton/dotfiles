;;; markdown-table-layout-test.el --- Tests for markdown-table-layout-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; CLAUDE.md has the command to run them.  The layout itself is tested in
;; claude-reader-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'markdown-table-layout)

(defmacro markdown-table-layout-test--with-buffer (text width &rest body)
  "Run BODY in a buffer with TEXT laid out in a window of WIDTH columns."
  (declare (indent 2))
  `(save-window-excursion
     (with-temp-buffer
       (insert ,text)
       (set-window-buffer nil (current-buffer))
       (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) ,width)))
         (markdown-ts-view-mode)
         (markdown-table-layout-mode 1)
         (jit-lock-fontify-now)
         ,@body))))

(defun markdown-table-layout-test--shown ()
  "Return the text of the buffer as displayed, with | for each pipe of a table."
  (let ((shown ""))
    (dolist (pos (number-sequence (point-min) (1- (point-max))))
      (dolist (overlay (overlays-at pos))
        (when (= (overlay-start overlay) pos)
          (setq shown (concat shown (overlay-get overlay 'before-string)))))
      (setq shown
            (concat shown
                    (pcase (get-char-property pos 'display)
                      ((and (pred stringp) text) text)
                      ;; The space displayed for the indentation and the first pipe.
                      (`(space :width (,width . width))
                       (concat (make-string (1- width) ?\s) "|"))
                      ((guard (not (eq (get-char-property pos 'invisible) t)))
                       (string (char-after pos)))))))
    (substring-no-properties shown)))

(defun markdown-table-layout-test--line (text)
  "Return the overlay that displays TEXT."
  (seq-find (lambda (overlay)
              (string-search text (or (overlay-get overlay 'before-string) "")))
            (overlays-in (point-min) (point-max))))

(ert-deftest markdown-table-layout-test-text-unchanged ()
  "The table is laid out on the screen, and not in the buffer."
  (let ((text "x\n\n|a|b|\n|-|-:|\n|one two three|1|\n\ny\n"))
    (markdown-table-layout-test--with-buffer text 18
      (should (equal (markdown-table-layout-test--shown)
                     (concat "x\n\n"
                             "| a        |   b |\n"
                             "| -------- | --: |\n"
                             "| one two  |   1 |\n"
                             "| three    |     |\n\ny\n")))
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) text)))))

(ert-deftest markdown-table-layout-test-follows-width ()
  "The table is laid out again when the width of the window changes."
  (let ((width 18))
    (markdown-table-layout-test--with-buffer "| a |\n|---|\n| one two three four |\n" width
      (should (string-search "| one two three |\n| four          |" (markdown-table-layout-test--shown)))
      (setq width 40)
      (run-hook-with-args 'window-size-change-functions (selected-window))
      (jit-lock-fontify-now)
      (should (string-search "| one two three four |" (markdown-table-layout-test--shown))))))

(ert-deftest markdown-table-layout-test-indented ()
  "A table in a list or quote keeps its indentation, in wrapped rows too."
  (pcase-dolist (`(,before ,prefix ,indent) '(("- x\n\n" "  " 2)
                                              ("> x\n>\n" "> " 2)
                                              ("1. x\n\n" "\t" 8)))
    (markdown-table-layout-test--with-buffer
        (concat before
                prefix "| a | b |\n" prefix "|---|---|\n"
                prefix "| one two three | 1 |\n" prefix "| y | 2 |\n")
        20
      (should (string-search (concat "\n" prefix "| one two  | 1   |\n"
                                     (make-string indent ?\s) "| three    |     |\n")
                             (markdown-table-layout-test--shown)))
      (let ((line (overlay-get (markdown-table-layout-test--line "three") 'before-string)))
        (should (equal (get-text-property (1- (string-search "|" line)) 'display line)
                       `(space :align-to (,(+ indent 11) . width))))))))

(ert-deftest markdown-table-layout-test-source ()
  "The source of tables is shown when the markup is, and in other major modes."
  (let ((text "|a|\n|-|\n|b|\n")
        (laid-out "| a   |\n| --- |\n| b   |\n"))
    (markdown-table-layout-test--with-buffer text 40
      (dolist (expected (list text laid-out))
        (markdown-ts-toggle-hide-markup)
        ;; Font-lock is off in batch mode, so the command does not do it.
        (jit-lock-refontify)
        (jit-lock-fontify-now)
        (should (equal (markdown-table-layout-test--shown) expected)))
      (text-mode)
      (should (equal (markdown-table-layout-test--shown) text)))))

(ert-deftest markdown-table-layout-test-changed ()
  "A table is laid out again with a new row, and not without its row of dashes."
  (markdown-table-layout-test--with-buffer "|a|\n|-|\n|b|\n" 40
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert "|long|\n")
      (jit-lock-fontify-now)
      (should (string-search "| b    |\n| long |" (markdown-table-layout-test--shown)))
      (goto-char (point-min))
      (forward-line 1)
      (delete-line)
      (jit-lock-fontify-now)
      (should (equal (markdown-table-layout-test--shown) "|a|\n|b|\n|long|\n")))))

(ert-deftest markdown-table-layout-test-fenced ()
  "A table shows its source after a fence above it makes it a code block."
  (markdown-table-layout-test--with-buffer "x\n\n|a|\n|-|\n|b|\n" 40
    (let ((inhibit-read-only t))
      (goto-char (point-min))
      (insert "```\n"))
    (jit-lock-refontify)
    (jit-lock-fontify-now)
    (should (equal (markdown-table-layout-test--shown)
                   "```\nx\n\n|a|\n|-|\n|b|\n"))))

(ert-deftest markdown-table-layout-test-narrowed ()
  "A buffer narrowed to a part of a table can be fontified."
  (markdown-table-layout-test--with-buffer "|a|\n|-|\n|b|\n|c|\n" 40
    (let ((laid-out (markdown-table-layout-test--shown)))
      (narrow-to-region 9 (point-max))
      (markdown-table-layout--fontify (point-min) (point-max))
      (widen)
      (should (equal (markdown-table-layout-test--shown) laid-out)))))

(ert-deftest markdown-table-layout-test-search ()
  "A row found by isearch shows its source until the search ends."
  (markdown-table-layout-test--with-buffer
      "|a|\n|-|\n|one two three four five six|\n" 14
    (let ((laid-out (markdown-table-layout-test--shown)))
      (should (string-search "| one two   |\n| three     |" laid-out))
      (goto-char (point-min))
      (isearch-mode t)
      ;; Search for several words, because some are split between two overlays.
      (dolist (word '("one" "two" "three" "four" "five" "six" "x"))
        (setq isearch-string "" isearch-message "")
        (isearch-process-search-string word word)
        (should isearch-success)
        (should (string-suffix-p "\n|one two three four five six|\n"
                                 (markdown-table-layout-test--shown))))
      (isearch-exit)
      (should (equal (markdown-table-layout-test--shown) laid-out)))))

(ert-deftest markdown-table-layout-test-links ()
  "A link in a table shows only its text, and a click opens it."
  (pcase-dolist (`(,link ,function) '(("https://example.com/a" browse-url)
                                      ("other.md" find-file)))
    (markdown-table-layout-test--with-buffer
        (format "| a |\n|---|\n| [text](%s) |\n" link) 40
      (let* ((overlay (markdown-table-layout-test--line "text"))
             (shown (overlay-get overlay 'before-string))
             (pos (string-search "text" shown))
             (opened nil))
        (should-not (string-search link shown))
        (cl-letf (((symbol-function function) (lambda (target &rest _) (setq opened target))))
          (push-button
           (list 'mouse-2 (list (selected-window) 1 '(0 . 0) 0 (cons shown pos)))))
        (should (equal opened link))))))

(provide 'markdown-table-layout-test)

;;; markdown-table-layout-test.el ends here
