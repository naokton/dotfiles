;;; markdown-table-layout.el --- Lay out Markdown tables in the window's width -*- lexical-binding: t; -*-

;;; Commentary:

;; `markdown-table-layout-format' aligns the columns of a Markdown table, and
;; wraps its cells so that the table fits in a given width.  claude-reader.el
;; inserts the result in its buffer.

;;; Code:

(require 'kinsoku)
(require 'markdown-ts-mode)
(require 'seq)
(require 'subr-x)

(defgroup markdown-table-layout nil
  "Lay out Markdown tables in the window's width."
  :group 'text)

(defface markdown-table-layout-rule '((t :inherit shadow))
  "Face for the lines below a table's header and between its rows.")

;;; Layout

;; `markdown-ts-view-mode' shows the source of a table, without aligning the
;; columns.  `markdown-ts-table-align-table' cannot align CJK text, because it
;; counts characters, not columns.  Padding each cell to its `string-width' is
;; not enough either, because a CJK character is often not exactly as wide as
;; two columns.  So the cells are padded with spaces, and the spaces before each
;; pipe are displayed as one space that stretches to the pipe's column.
;;
;; The pipes are displayed as spaces, and the rows of dashes as lines.
;;
;; The lines of a CJK font are often taller than those of other fonts, which
;; would make the height of the rows uneven.  So CJK characters are displayed
;; smaller, and cells are wrapped and padded by the width of the smaller
;; characters.
;;
;; The cells of a table wider than the window are wrapped.  A row then takes
;; several lines, and a row of dashes separates the rows.
;;
;; The markdown grammar parses no inline markup in cells, so the mode would show
;; the source of a link there.  The source is replaced with the text of the
;; link, which has the destination in a text property.

(defconst markdown-table-layout--link-query
  (treesit-query-compile
   'markdown-inline
   '((inline_link (link_text) @text (link_destination) @dest) @link)))

(defun markdown-table-layout--mark-urls (beg end)
  (goto-char beg)
  (while (re-search-forward markdown-ts--bare-url-regexp end t)
    (let ((start (match-beginning 0)))
      (put-text-property start (point) 'markdown-table-layout-link
                         (string-replace "\\|" "|" (buffer-substring-no-properties
                                                    start (point)))))))

(defun markdown-table-layout--cell-links (cell)
  "Return CELL with each link replaced by its text.
The text has the destination of the link as `markdown-table-layout-link'."
  (if (not (string-match-p ":\\|](" cell))
      cell
    (with-current-buffer (get-buffer-create " *markdown-table-layout-cell*" t)
      (erase-buffer)
      ;; Replace each $ with another character of the same length, only to
      ;; find the links.  The grammar takes the text between two $ for math, and
      ;; finds no links there.
      (insert (string-replace "$" "_" cell))
      (let ((links
             (and (string-search "](" cell)
                  (seq-partition
                   (treesit-query-range (treesit-parser-create 'markdown-inline)
                                        markdown-table-layout--link-query)
                   3)))
            (rest (point-max)))
        (erase-buffer)
        (insert cell)
        ;; Start from the last link, so that the positions of the other links
        ;; stay valid.
        (pcase-dolist (`((,beg . ,end) (,text-beg . ,text-end) (,dest-beg . ,dest-end))
                       (nreverse links))
          (markdown-table-layout--mark-urls end rest)
          (put-text-property
           text-beg text-end 'markdown-table-layout-link
           (replace-regexp-in-string
            "\\\\\\([[:punct:]]\\)" "\\1"
            (markdown-ts--unbracket-destination
             (buffer-substring-no-properties dest-beg dest-end))))
          (delete-region text-end end)
          (delete-region beg text-beg)
          (setq rest beg))
        (markdown-table-layout--mark-urls (point-min) rest))
      (buffer-string))))

(defun markdown-table-layout-split-row (line)
  "Return the trimmed cells of the table row LINE.
Each cell is converted by `markdown-table-layout--cell-links'."
  (let ((row (replace-regexp-in-string "\\\\|" "\0" (string-trim line) t t)))
    (setq row (string-remove-suffix "|" (string-remove-prefix "|" row)))
    (mapcar (lambda (cell)
              (string-trim
               (markdown-table-layout--cell-links (string-replace "\0" "\\|" cell))))
            (split-string row "|"))))

(defvar markdown-table-layout--cjk-ratio 1
  "The displayed width of CJK characters, relative to their `string-width'.
The value is bound for each table by `markdown-table-layout-format'.")

(defvar markdown-table-layout--indent 0
  "The column where the table starts.
The value is bound for each table by `markdown-table-layout-format'.")

(defun markdown-table-layout--columns (text)
  "Return the width in columns, maybe a fraction, that TEXT is displayed in."
  (- (string-width text)
     (* (- 1 markdown-table-layout--cjk-ratio)
        (string-width (replace-regexp-in-string "\\C|+" "" text)))))

(defun markdown-table-layout--space-to (n column)
  "Return N spaces, displayed as one that stretches to COLUMN."
  ;; Give COLUMN in widths of the font.  A bare number would ignore the size set
  ;; by `text-scale-mode'.
  (propertize (make-string n ?\s)
              'display `(space :align-to (,(+ markdown-table-layout--indent column)
                                          . width))))

(defun markdown-table-layout--pad (text width chars align column)
  "Return TEXT padded with spaces, and one more space on each side.
CHARS is the `string-width' to pad TEXT to, for when the text is copied.
WIDTH is the width to display TEXT in, starting at COLUMN.
ALIGN is left, right, center or unspecified."
  (let* ((part (pcase align ('right 1) ('center 0.5) (_ 0)))
         (gap (max 0 (- chars (string-width text))))
         (left (floor (* part gap)))
         (shown (* part (max 0 (- width (markdown-table-layout--columns text))))))
    (concat (markdown-table-layout--space-to (1+ left) (+ column shown))
            text
            (markdown-table-layout--space-to (- (1+ gap) left) (+ column width 1)))))

(defun markdown-table-layout--fit-widths (widths width)
  "Return the column WIDTHS, with the widest reduced to fit the table in WIDTH.
No column is reduced below 8, even if the table does not fit then."
  (let ((room (- width 1 (* 3 (length widths))))
        (cap (apply #'max widths))
        (fitted widths))
    (while (and (> cap 8) (> (apply #'+ fitted) room))
      (setq cap (1- cap)
            fitted (mapcar (lambda (w) (min w cap)) widths)))
    fitted))

(defun markdown-table-layout--wrap-cell (text width)
  "Return the cell TEXT as a list of lines displayed in at most WIDTH columns.
Break TEXT at spaces and between Japanese characters, or else in a word."
  (if (<= (markdown-table-layout--columns text) width)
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
                        ;; `markdown-table-layout--columns' would be too slow here.
                        (left (- room (* (char-width char)
                                         (if (aref (char-category-set char) ?|)
                                             markdown-table-layout--cjk-ratio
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

(defun markdown-table-layout--format-row (cells widths chars &optional aligns)
  "Return the table row of CELLS, aligned, with its cells wrapped to WIDTHS.
The row has several lines if a cell is wrapped.  CHARS are the widths of the
columns by `string-width', and ALIGNS are their alignments."
  ;; Put a no-break space in an empty row, because the parser would end the
  ;; table at a row of spaces.  The no-break space is displayed as padding.
  (when (seq-every-p #'string-empty-p cells)
    (setq cells (list (propertize "\u00a0" 'display
                                  (get-text-property
                                   0 'display (markdown-table-layout--space-to 1 3))))
          aligns nil))
  (let ((wrapped (seq-mapn #'markdown-table-layout--wrap-cell cells widths))
        (pipe (propertize "|" 'display " ")))
    (mapconcat
     (lambda (n)
       (let ((column 2))
         (concat
          (string-join
           (seq-map-indexed
            (lambda (width i)
              (prog1 (concat pipe
                             (markdown-table-layout--pad (or (nth n (nth i wrapped)) "")
                                                 width (nth i chars)
                                                 (nth i aligns) column))
                (setq column (+ column width 3))))
            widths))
          pipe)))
     (number-sequence 0 (1- (apply #'max (mapcar #'length wrapped))))
     "\n")))

(defun markdown-table-layout--draw-rule (row widths char)
  "Return the table row ROW displayed as a line of CHAR across the column WIDTHS."
  (concat
   ;; Stretch the first character, and do not display it as " ".  A line wider
   ;; than the window would wrap after the space, and leave an empty line above.
   (propertize (substring row 0 1) 'display '(space :width (1 . width)))
   (propertize (substring row 1) 'display
               (propertize
                ;; Each column also has two spaces and a pipe.  Leave out the
                ;; last pipe.
                (make-string (+ (apply #'+ widths) (* 3 (length widths)) -1) char)
                'face 'markdown-table-layout-rule))))

(defun markdown-table-layout--row-rule (widths chars)
  "Return the dashes between the rows of a wrapped table, displayed as a line."
  (markdown-table-layout--draw-rule
   ;; Put spaces between the dashes.  Otherwise the parser would take the row
   ;; above for a header.
   (markdown-table-layout--format-row
    (mapcar (lambda (width)
              (string-join (make-list (/ (1+ width) 2) "-") " "))
            widths)
    widths chars)
   widths ?─))

(defun markdown-table-layout--height (scale)
  ;; Multiply the height of the current face.  A bare number would multiply the
  ;; height of the default face, which `text-scale-mode' changes.  A
  ;; `fixed-pitch' face with its own size does not follow that change.
  `(height (* ,scale height)))

(defun markdown-table-layout--text-size (text &optional scale)
  "Return the width and height in pixels of TEXT in a table.
If SCALE is non-nil, the font size of TEXT is multiplied by SCALE."
  (let ((remapping face-remapping-alist))
    (with-temp-buffer
      ;; Use the remapping of the table's buffer, because `variable-pitch-mode' also changes
      ;; the font of CJK text in tables.
      (setq-local face-remapping-alist remapping)
      (insert (propertize text 'face 'fixed-pitch
                          'display (and scale (markdown-table-layout--height scale))))
      (let ((size (buffer-text-pixel-size)))
        ;; `buffer-text-pixel-size' does not count the part of the top line that
        ;; the window has scrolled out of view, so add that part.
        (cons (car size) (+ (cdr size) (window-vscroll nil t)))))))

(defun markdown-table-layout--scale-cjk (table scale)
  "Return TABLE with the font of its CJK characters multiplied by SCALE."
  (replace-regexp-in-string
   "\\c|+" (lambda (text)
             (propertize text 'display (markdown-table-layout--height scale)))
   table t t))

(defun markdown-table-layout--header-rule (widths chars aligns)
  "Return the dashes below a table's header, displayed as a line."
  (markdown-table-layout--draw-rule
   (concat "| "
           (string-join (seq-mapn #'markdown-ts--table-make-aligner chars aligns) " | ")
           " |")
   widths ?═))

(defun markdown-table-layout-measure ()
  "Measure the fonts of tables in the current buffer.
Return a list (LATIN SCALE RATIO).  LATIN is the width in pixels of a column.
SCALE is what to multiply the font size of CJK characters by, or nil to keep it.
RATIO is the width of a CJK character, relative to two columns."
  (let* ((latin (markdown-table-layout--text-size "a"))
         (scale (/ (float (cdr latin)) (cdr (markdown-table-layout--text-size "あ"))))
         ;; Do not scale CJK characters that are not taller.
         (scale (and (< scale 1) scale)))
    (list (car latin) scale
          (/ (car (markdown-table-layout--text-size "あ" scale)) 2.0 (car latin)))))

(defun markdown-table-layout-window-width (windows)
  "Return the width in columns to fit tables in, in a buffer shown in WINDOWS.
The narrowest window counts."
  ;; Leave one column free, because a line as wide as the window wraps on a text
  ;; terminal.
  (1- (apply #'min (mapcar #'window-body-width windows))))

(defun markdown-table-layout-format (rows measures &optional width indent)
  "Lay out the table ROWS, and wrap its cells to fit in WIDTH if non-nil.
Each of ROWS is a list of cells, and the second row is the row of dashes.
MEASURES is the value of `markdown-table-layout-measure'.
WIDTH is in columns of the font before `text-scale-mode' changes its size.
INDENT is the column where the table starts, 0 if nil.  WIDTH includes it.

Return a list (LAYOUT . TEXTS).  TEXTS has the text of each of ROWS, which has
several lines if the row is wrapped.  If LAYOUT is equal
for the same ROWS and INDENT, so is TEXTS."
  (pcase-let*
      ((`(,latin ,scale ,markdown-table-layout--cjk-ratio) measures)
       (markdown-table-layout--indent (or indent 0))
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
       (widths (funcall widest #'markdown-table-layout--columns))
       (widths (if width
                   (markdown-table-layout--fit-widths
                    widths (- (floor (* width (frame-char-width)) latin)
                              markdown-table-layout--indent))
                 widths))
       ;; Also align the text by `string-width', for when the table is copied.
       (chars (seq-mapn (lambda (width chars)
                          (min chars
                               (ceiling width (min 1 markdown-table-layout--cjk-ratio))))
                        widths (funcall widest #'string-width)))
       (format-row (lambda (row)
                     (markdown-table-layout--format-row row widths chars aligns)))
       (body (mapcar format-row (cddr rows)))
       (rule (and (seq-some (lambda (row) (string-search "\n" row)) body)
                  (concat "\n" (markdown-table-layout--row-rule widths chars))))
       (texts `(,(funcall format-row (car rows))
                ,(markdown-table-layout--header-rule widths chars aligns)
                ,@(mapcar (lambda (row) (concat row rule)) (butlast body))
                ,@(last body))))
    (cons (list widths scale markdown-table-layout--cjk-ratio)
          (if scale
              (mapcar (lambda (text) (markdown-table-layout--scale-cjk text scale))
                      texts)
            texts))))

(provide 'markdown-table-layout)

;;; markdown-table-layout.el ends here
