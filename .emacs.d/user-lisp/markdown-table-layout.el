;;; markdown-table-layout.el --- Lay out Markdown tables in the window's width -*- lexical-binding: t; -*-

;;; Commentary:

;; `markdown-table-layout-format' aligns the columns of a Markdown table, and
;; wraps its cells so that the table fits in a given width.  claude-reader.el
;; inserts the result in its buffer.
;;
;; `markdown-table-layout-mode' displays the tables of a file like that in
;; `markdown-ts-view-mode', without changing the text of the buffer.

;;; Code:

(require 'kinsoku)
(require 'map)
(require 'markdown-ts-mode)
(require 'seq)
(require 'subr-x)
(require 'text-property-search)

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

;;; Minor mode

;; The buffer's text is the file's, so the mode cannot change it.  Overlays hide
;; the source of each row, and display the lines of the laid out row instead.
;; They are added by jit-lock, only to the tables that the window shows, as
;; laying out a table takes time.

(defvar-local markdown-table-layout--width nil
  "The width in columns that tables are fitted in, or nil before one is known.")

(defvar-local markdown-table-layout--measures nil
  "The value of `markdown-table-layout-measure' that tables are laid out with.")

(defconst markdown-table-layout--table-query
  (treesit-query-compile 'markdown '((pipe_table) @table)))

(defun markdown-table-layout--decorate (text header)
  "Return TEXT, a laid out row, with buttons and faces, to be displayed.
HEADER is non-nil for the header of a table."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while-let ((match (text-property-search-forward 'markdown-table-layout-link)))
      (let ((beg (prop-match-beginning match))
            (end (prop-match-end match)))
        (markdown-ts--make-link-button beg end (prop-match-value match))
        (put-text-property beg end 'face 'markdown-ts-link)))
    (when header
      (add-face-text-property (point-min) (point-max) 'markdown-ts-table-header t))
    (buffer-string)))

(defun markdown-table-layout--add-overlay (beg end &rest properties)
  (let ((overlay (make-overlay beg end)))
    (overlay-put overlay 'markdown-table-layout t)
    (overlay-put overlay 'evaporate t)
    (while properties
      (overlay-put overlay (pop properties) (pop properties)))
    overlay))

(defun markdown-table-layout--toggle-row (overlays hide)
  "Show the source of the row of OVERLAYS, or hide it if HIDE is non-nil."
  (dolist (overlay overlays)
    (map-do (lambda (property value)
              (overlay-put overlay property (and hide value)))
            (overlay-get overlay 'markdown-table-layout-shown))))

(defun markdown-table-layout--show-line (beg end line indent last)
  "Display LINE, a line of a laid out row, in place of the source from BEG to END.
Indent it by INDENT columns.  LAST is non-nil for the last line of the row.
Return the overlays."
  (let ((add (lambda (beg end &rest shown)
               (markdown-table-layout--add-overlay
                beg end 'markdown-table-layout-shown shown))))
    (list
     ;; Display a character at the start of the line.  If all were hidden, C-p
     ;; would stop below the line.
     (funcall add beg (1+ beg) 'display `(space :width (,(1+ indent) . width)))
     (funcall add (1+ beg) (1- end) 'invisible t)
     (funcall add (1- end) end
              'before-string (substring line 1)
              'display (if last "" "\n")))))

(defun markdown-table-layout--show-row (beg end text indent)
  "Display TEXT, a laid out row, in place of the source from BEG to END.
Indent the lines after the first by INDENT columns."
  (let* ((lines (split-string text "\n"))
         (count (length lines))
         (size (/ (- end beg) count)))
    ;; Each displayed line replaces at least two characters of the source.  Keep
    ;; showing the source of a row that is too short for that.
    (when (>= size 2)
      ;; Display each line in place of a part of the source, so that a window can
      ;; start at any line.  One string with all the lines also crashed Emacs
      ;; 31.2 when point moved below the window.
      (let ((overlays
             (seq-mapcat
              (pcase-lambda (`(,line . ,i))
                (let ((start (+ beg (* i size)))
                      (last (= i (1- count))))
                  (markdown-table-layout--show-line
                   start (if last end (+ start size))
                   line (if (= i 0) 0 indent) last)))
              (seq-map-indexed #'cons lines))))
        (markdown-table-layout--toggle-row overlays t)
        ;; When isearch finds text in the row, show the source until the search
        ;; moves on or ends.
        (dolist (overlay overlays)
          (overlay-put overlay 'isearch-open-invisible-temporary
                       (lambda (_ hide)
                         (markdown-table-layout--toggle-row overlays hide)))
          (overlay-put overlay 'isearch-open-invisible
                       (lambda (_)
                         (markdown-table-layout--toggle-row overlays t))))))))

;; The overlays at the ends of each line are not invisible, so isearch takes a
;; match that touches them for visible text, and does not open the row.
(defun markdown-table-layout--open-match (beg end)
  "Show the source of the rows that isearch matches from BEG to END.
Return t, as the match is accepted."
  (when (eq search-invisible 'open)
    (dolist (overlay (overlays-in beg end))
      (when (and (overlay-get overlay 'markdown-table-layout-shown)
                 ;; The source is not shown yet.
                 (or (overlay-get overlay 'display)
                     (overlay-get overlay 'invisible)))
        (isearch-open-overlay-temporary overlay)
        (push overlay isearch-opened-overlays))))
  t)

(defun markdown-table-layout--rows (table)
  "Return the start and end of each row of the tree-sitter node TABLE, as conses."
  (save-excursion
    (mapcar (lambda (row)
              (goto-char (treesit-node-start row))
              (cons (point) (pos-eol)))
            ;; Leave out the nodes of the indentation in a list, and of the > in a
            ;; quote.
            (treesit-filter-child
             table
             (lambda (node)
               (member (treesit-node-type node) markdown-ts--table-row-types))))))

(defun markdown-table-layout--show-table (rows)
  "Display the table with ROWS, a list of conses of positions, laid out."
  (let* ((beg (caar rows))
         (end (cdar (last rows)))
         (indent (save-excursion (goto-char beg) (current-column)))
         (texts (cdr (markdown-table-layout-format
                      (mapcar (pcase-lambda (`(,beg . ,end))
                                (markdown-table-layout-split-row
                                 (buffer-substring-no-properties beg end)))
                              rows)
                      markdown-table-layout--measures
                      markdown-table-layout--width
                      indent))))
    ;; Remove the overlays of an earlier layout, made before the last rows of the
    ;; table were added.
    (remove-overlays beg end 'markdown-table-layout t)
    (seq-mapn (pcase-lambda (`(,start . ,end) text)
                (markdown-table-layout--show-row
                 start end
                 (markdown-table-layout--decorate text (= start beg))
                 indent))
              rows texts)
    (markdown-table-layout--add-overlay
     beg end
     'markdown-table-layout-source (buffer-substring-no-properties beg end))))

(defun markdown-table-layout--tables (&optional beg end)
  "Return the tree-sitter nodes of the tables between BEG and END."
  (treesit-query-capture 'markdown markdown-table-layout--table-query beg end t))

(defun markdown-table-layout--fontify (beg end)
  "Display the tables between BEG and END laid out, for jit-lock.
Show their source if the mode shows the markup."
  (save-restriction
    (widen)
    (let ((tables (and markdown-table-layout--width
                       markdown-ts-hide-markup
                       (mapcar #'markdown-table-layout--rows
                               (markdown-table-layout--tables beg end)))))
      ;; Remove the overlays of a table that has changed, or is not a table any
      ;; more.
      (dolist (overlay (overlays-in beg end))
        (when-let* ((source (overlay-get overlay 'markdown-table-layout-source))
                    (start (overlay-start overlay))
                    (stop (overlay-end overlay)))
          (if-let* (((equal source (buffer-substring-no-properties start stop)))
                    (table (seq-find (lambda (rows)
                                       (and (= (caar rows) start)
                                            (= (cdar (last rows)) stop)))
                                     tables)))
              ;; Skip a table that is laid out already.  jit-lock calls this
              ;; function for each part of a long table.
              (setq tables (delq table tables))
            (remove-overlays start stop 'markdown-table-layout t))))
      (mapc #'markdown-table-layout--show-table tables))))

(defun markdown-table-layout--refresh ()
  "Lay out the tables of the buffer again when they are displayed next."
  (setq markdown-table-layout--measures (markdown-table-layout-measure))
  (save-restriction
    (widen)
    (remove-overlays nil nil 'markdown-table-layout t)
    (dolist (table (markdown-table-layout--tables))
      (jit-lock-refontify (treesit-node-start table) (treesit-node-end table)))))

(defun markdown-table-layout--follow-width (window)
  "Fit the tables of the buffer in WINDOW in the width of its text."
  (with-current-buffer (window-buffer window)
    (let ((width (markdown-table-layout-window-width
                  (get-buffer-window-list nil nil t))))
      (unless (eql width markdown-table-layout--width)
        (setq markdown-table-layout--width width)
        (markdown-table-layout--refresh)))))

(defun markdown-table-layout--turn-off ()
  ;; A change of the major mode keeps the overlays, which hide the source.
  (markdown-table-layout-mode -1))

;;;###autoload
(define-minor-mode markdown-table-layout-mode
  "Display Markdown tables with aligned columns, fitted in the window's width.
This is for `markdown-ts-view-mode'.  The text of the buffer does not change."
  :lighter nil
  (if markdown-table-layout-mode
      (progn
        (jit-lock-register #'markdown-table-layout--fontify)
        ;; Run after the function of `center-margin-mode' on this hook, which
        ;; changes the width by setting the margins.
        (add-hook 'window-size-change-functions
                  #'markdown-table-layout--follow-width 90 t)
        (add-hook 'text-scale-mode-hook #'markdown-table-layout--refresh nil t)
        (add-hook 'change-major-mode-hook #'markdown-table-layout--turn-off nil t)
        (add-function :after-while (local 'isearch-filter-predicate)
                      #'markdown-table-layout--open-match)
        (when-let* ((window (get-buffer-window nil t)))
          (markdown-table-layout--follow-width window)))
    (jit-lock-unregister #'markdown-table-layout--fontify)
    (remove-hook 'window-size-change-functions
                 #'markdown-table-layout--follow-width t)
    (remove-hook 'text-scale-mode-hook #'markdown-table-layout--refresh t)
    (remove-hook 'change-major-mode-hook #'markdown-table-layout--turn-off t)
    (remove-function (local 'isearch-filter-predicate)
                     #'markdown-table-layout--open-match)
    (setq markdown-table-layout--width nil)
    (save-restriction
      (widen)
      (remove-overlays nil nil 'markdown-table-layout t))))

(provide 'markdown-table-layout)

;;; markdown-table-layout.el ends here
