;;;; 26-format-tables.lisp -- Genera's formatted-output macros: tables, item lists, multiple columns, textual lists,
;;;; borders, indenting, filling and abbreviating, character styles.
;;;;
;;;;   (formatting-table (stream :equalize-column-widths t)
;;;;     (formatting-column-headings () (formatting-cell () (princ "N")) (formatting-cell () (princ "Square")))
;;;;     (dotimes (i 5) (formatting-row () (formatting-cell (nil :align :right) (princ i))
;;;;                                       (formatting-cell (nil :align :right) (princ (* i i))))))
;;;;
;;;; A CELL's body writes to a capture stream, so whatever it prints -- styles, presentations (mouse-sensitive
;;;; objects), even whole nested tables -- is measured and laid out when the enclosing table ends.  On a pane the
;;;; capture keeps segments with their styles and presentations; on any other stream it is plain text.  The layout
;;;; is in character cells: integer spacings under 10 are characters and larger ones are pixels (ten to a
;;;; character), as Genera defines them for a stream whose device unit is a pixel; the width a table may use is
;;;; *PRINT-RIGHT-MARGIN* (80 by default) or :MAX-WIDTH.

(in-package :cl)

(defvar *table* nil "The table or item list being built by FORMATTING-TABLE or FORMATTING-ITEM-LIST, or NIL.")
(defvar *textual-list* nil "The elements of the textual list being built by FORMATTING-TEXTUAL-LIST, or :NONE.")

(defstruct (%cell (:constructor %make-cell (lines width height align-x align-y)) (:copier nil))
  lines width height align-x align-y)              ; LINES: a list of lines, each a list of (text style pres)

(defstruct (%tbl (:constructor %make-tbl (kind)) (:copier nil))
  kind                                             ; :table or :items
  (rows nil) (heading nil) (cur nil) (open nil) (mode nil) (items nil))

;;; ---- capturing output ------------------------------------------------------------------------------------

(defun %make-capture (real)
  "A stream to collect one cell's output: a pane stream (keeping styles and presentations) if REAL is one."
  (if (typep real 'pane-stream)
      (let ((c (make-instance 'pane-stream :obuf (make-obuf))))
        (setf (pane-stream-style c) (pane-stream-style real) (pane-stream-pres c) (pane-stream-pres real))
        c)
      (make-string-output-stream)))

(defun %capture-lines (cap)
  "What the capture stream CAP collected, as a list of lines, each a list of (text style pres); trailing empty lines dropped."
  (let ((lines
          (if (typep cap 'pane-stream)
              (mapcar (lambda (ol) (mapcar (lambda (s) (list (seg-text s) (seg-style s) (seg-pres s))) (reverse (oline-rsegs ol))))
                      (reverse (ob-rlines (pane-stream-obuf cap))))
              (let ((text (get-output-stream-string cap)) (acc nil) (start 0))
                (loop
                  (let* ((nl (%string-position-char text #\Newline start)) (end (or nl (length text))))
                    (push (if (< start end) (list (list (subseq text start end) nil nil)) nil) acc)
                    (if nl (setq start (+ nl 1)) (return))))
                (nreverse acc)))))
    (let ((r (reverse lines)))
      (loop (if (and r (null (car r))) (pop r) (return)))
      (nreverse r))))

(defun %line-width (line)
  (let ((n 0)) (dolist (s line) (setq n (+ n (utf8-length (first s))))) n))

(defun %lines-width (lines)
  (let ((m 0)) (dolist (l lines) (setq m (max m (%line-width l)))) m))

(defun %real-stream (stream) (if (or (null stream) (eq stream t)) *standard-output* stream))

(defun %emit-segs (stream segs)
  (dolist (s segs)
    (if (typep stream 'pane-stream)
        (ob-write (pane-stream-obuf stream) (first s) (second s) (third s))
        (write-string (first s) stream))))

(defun %emit-spaces (stream n) (when (> n 0) (write-string (make-string n :initial-element #\Space) stream)))

(defun %spacing (spec default)
  "A spacing specification in characters: an integer (under 10 characters, else pixels at ten to a character), a string
(its width), a function of a stream (what it prints), or (n :character) / (n :pixel)."
  (cond ((null spec) default)
        ((integerp spec) (if (< spec 10) spec (round spec 10)))
        ((stringp spec) (utf8-length spec))
        ((functionp spec) (let ((s (make-string-output-stream))) (funcall spec s) (utf8-length (get-output-stream-string s))))
        ((and (consp spec) (eq (cadr spec) :pixel)) (ceiling (car spec) 10))
        ((consp spec) (car spec))
        (t default)))

(defun %output-width (options) (%spacing (getf options :max-width) (or *print-right-margin* 80)))

(defun %plist-remove (plist key)
  (let ((r nil))
    (loop (when (null plist) (return))
          (unless (eq (car plist) key) (push (car plist) r) (push (cadr plist) r))
          (setq plist (cddr plist)))
    (nreverse r)))

;;; ---- macro helpers ---------------------------------------------------------------------------------------

(defun %fmt-stream-parts (stream-arg)
  "For the stream argument of a formatting macro: (values variable stream-form).  NIL and T mean *STANDARD-OUTPUT*."
  (cond ((or (null stream-arg) (eq stream-arg t)) (values '*standard-output* '*standard-output*))
        ((symbolp stream-arg) (values stream-arg stream-arg))
        (t (values (gensym "STREAM") stream-arg))))

(defun %rebind (var cap)
  (if (eq var '*standard-output*) `((*standard-output* ,cap)) `((,var ,cap) (*standard-output* ,cap))))

;;; ---- cells, rows, columns -----------------------------------------------------------------------------------

(defun %make-cell-from (cap options)
  (let* ((lines (%capture-lines cap))
         (min (let ((m (getf options :min-width))) (and m (%spacing m 0)))))
    (%make-cell lines (max (or min 0) (%lines-width lines)) (max 1 (length lines))
                (or (getf options :align-x) (getf options :align)) (getf options :align-y))))

(defun %table-add-cell (cell)
  (let ((tbl *table*))
    (if (eq (%tbl-kind tbl) :items)
        (push cell (%tbl-items tbl))
        (progn
          (unless (%tbl-open tbl) (error "FORMATTING-CELL must be inside FORMATTING-ROW, FORMATTING-COLUMN or FORMATTING-COLUMN-HEADINGS"))
          (push cell (%tbl-cur tbl))))))

(defun %formatting-cell-call (real fn options)
  (if (null *table*)
      (funcall fn real)
      (let ((cap (%make-capture real)))
        (let ((*table* nil)) (funcall fn cap))
        (%table-add-cell (%make-cell-from cap options))))
  nil)

(defmacro formatting-cell ((&optional stream &rest options) &body body)
  "Inside FORMATTING-TABLE or FORMATTING-ITEM-LIST, make one cell of what BODY prints.  STREAM (NIL or T for
*STANDARD-OUTPUT*) is rebound, with *STANDARD-OUTPUT*, to a stream that collects the cell.  Options: :ALIGN or :ALIGN-X
(:LEFT, :CENTER, :RIGHT), :ALIGN-Y (:TOP, :CENTER, :BOTTOM) and :MIN-WIDTH.  Outside a table BODY just runs."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%formatting-cell-call ,form (lambda (,cap) (let ,(%rebind var cap) ,@body)) (list ,@options)))))

(defun format-cell (object function &key stream align align-x align-y min-width)
  "Make one cell of whatever FUNCTION prints when called with OBJECT and the stream, as FORMATTING-CELL does."
  (%formatting-cell-call (%real-stream stream) (lambda (cap) (funcall function object cap))
                         (list :align align :align-x align-x :align-y align-y :min-width min-width)))

(defun %need-table (what)
  (let ((tbl *table*))
    (unless (and tbl (eq (%tbl-kind tbl) :table)) (error "~A must be used inside FORMATTING-TABLE" what))
    tbl))

(defun %formatting-row-call (thunk)
  (let ((tbl (%need-table "FORMATTING-ROW")))
    (when (eq (%tbl-mode tbl) :column) (error "FORMATTING-ROW cannot be mixed with FORMATTING-COLUMN in one table"))
    (setf (%tbl-mode tbl) :row (%tbl-cur tbl) nil (%tbl-open tbl) t)
    (funcall thunk)
    (push (nreverse (%tbl-cur tbl)) (%tbl-rows tbl))
    (setf (%tbl-cur tbl) nil (%tbl-open tbl) nil)
    nil))

(defun %formatting-column-call (thunk)
  (let ((tbl (%need-table "FORMATTING-COLUMN")))
    (when (eq (%tbl-mode tbl) :row) (error "FORMATTING-COLUMN cannot be mixed with FORMATTING-ROW in one table"))
    (setf (%tbl-mode tbl) :column (%tbl-cur tbl) nil (%tbl-open tbl) t)
    (funcall thunk)
    (push (nreverse (%tbl-cur tbl)) (%tbl-rows tbl))
    (setf (%tbl-cur tbl) nil (%tbl-open tbl) nil)
    nil))

(defun %formatting-headings-call (thunk)
  (let ((tbl (%need-table "FORMATTING-COLUMN-HEADINGS")))
    (setf (%tbl-cur tbl) nil (%tbl-open tbl) t)
    (funcall thunk)
    (setf (%tbl-heading tbl) (nreverse (%tbl-cur tbl)) (%tbl-cur tbl) nil (%tbl-open tbl) nil)
    nil))

(defmacro formatting-row ((&optional stream &rest options) &body body)
  "Inside FORMATTING-TABLE: the FORMATTING-CELLs in BODY make one row."
  (declare (ignorable stream options))
  `(%formatting-row-call (lambda () ,@body)))

(defmacro formatting-column ((&optional stream &rest options) &body body)
  "Inside FORMATTING-TABLE: the FORMATTING-CELLs in BODY make one column (top to bottom)."
  (declare (ignorable stream options))
  `(%formatting-column-call (lambda () ,@body)))

(defmacro formatting-column-headings ((&optional stream &rest options) &body body)
  "Inside FORMATTING-TABLE: the FORMATTING-CELLs in BODY are the column headings, one per column, above the rows."
  (declare (ignorable stream options))
  `(%formatting-headings-call (lambda () ,@body)))

;;; ---- laying out a grid ---------------------------------------------------------------------------------------

(defun %render-grid (stream rows &key (spacing 1) (row-spacing 0) equalize extend-width (indent 0) gaps (return-at-end t))
  "Write ROWS (lists of %CELLs) to STREAM as an aligned grid."
  (let* ((ncols (let ((m 0)) (dolist (r rows) (setq m (max m (length r)))) m))
         (widths (make-array ncols :initial-element 0))
         (gap (make-array (max 0 (- ncols 1)) :initial-element spacing)))
    (when (= ncols 0) (return-from %render-grid nil))
    (when gaps (let ((i 0)) (dolist (g gaps) (when (< i (length gap)) (setf (aref gap i) g)) (setq i (+ i 1)))))
    (dolist (r rows)
      (let ((j 0)) (dolist (c r) (setf (aref widths j) (max (aref widths j) (%cell-width c))) (setq j (+ j 1)))))
    (when equalize
      (let ((m 0)) (dotimes (j ncols) (setq m (max m (aref widths j)))) (dotimes (j ncols) (setf (aref widths j) m))))
    (when (and extend-width (> ncols 1))
      (let* ((target (if (eq extend-width t) (or *print-right-margin* 80) (%spacing extend-width 0)))
             (total indent))
        (dotimes (j ncols) (setq total (+ total (aref widths j))))
        (dotimes (j (- ncols 1)) (setq total (+ total (aref gap j))))
        (when (> target total)
          (let* ((extra (- target total)) (per (floor extra (- ncols 1))) (rem (mod extra (- ncols 1))))
            (dotimes (j (- ncols 1)) (setf (aref gap j) (+ (aref gap j) per (if (< j rem) 1 0))))))))
    (let ((first-line t) (nrows (length rows)) (ri 0))
      (dolist (row rows)
        (let* ((cells (coerce row 'vector)) (h 1))
          (dolist (c row) (setq h (max h (%cell-height c))))
          (dotimes (l h)
            (let ((pieces nil))
              (push (list :space indent) pieces)
              (dotimes (j ncols)
                (let* ((cell (and (< j (length cells)) (aref cells j))) (w (aref widths j)) (line nil) (lw 0))
                  (when cell
                    (let* ((ch (%cell-height cell))
                           (off (case (%cell-align-y cell) (:center (floor (- h ch) 2)) (:bottom (- h ch)) (t 0)))
                           (idx (- l off)))
                      (when (and (>= idx 0) (< idx ch)) (setq line (nth idx (%cell-lines cell)) lw (%line-width line)))))
                  (let* ((pad (max 0 (- w lw)))
                         (left (case (and cell (%cell-align-x cell)) (:right pad) (:center (floor pad 2)) (t 0))))
                    (push (list :space left) pieces) (push (list :segs line) pieces) (push (list :space (- pad left)) pieces))
                  (when (< j (- ncols 1)) (push (list :space (aref gap j)) pieces))))
              (loop (if (and pieces (or (eq (car (car pieces)) :space) (null (cadr (car pieces))))) (pop pieces) (return)))
              (if first-line (setq first-line nil) (terpri stream))
              (dolist (p (reverse pieces))
                (if (eq (car p) :space) (%emit-spaces stream (cadr p)) (%emit-segs stream (cadr p)))))))
        (setq ri (+ ri 1))
        (when (< ri nrows) (dotimes (i row-spacing) (terpri stream)))))
    (when return-at-end (terpri stream))
    nil))

(defun %transpose (lists)
  "The rows of a table given by its columns; a short column leaves an empty cell."
  (let ((n 0) (rows nil))
    (dolist (l lists) (setq n (max n (length l))))
    (dotimes (i n)
      (push (let ((r nil))
              (dolist (l lists) (push (if (< i (length l)) (nth i l) (%make-cell nil 0 1 nil nil)) r))
              (nreverse r))
            rows))
    (nreverse rows)))

(defun %multi-columns (rows spacing options width)
  "For :MULTIPLE-COLUMNS: (values rows gaps), ROWS spread over side by side groups of columns."
  (let* ((n (length rows)) (ncols (let ((m 0)) (dolist (r rows) (setq m (max m (length r)))) m))
         (mgap (%spacing (getf options :multiple-column-inter-column-spacing) spacing))
         (rw (let ((m 0))
               (dolist (r rows) (let ((w 0)) (dolist (c r) (setq w (+ w (%cell-width c) spacing))) (setq m (max m (- w spacing)))))
               m))
         (k (max 1 (min n (floor (+ width mgap) (max 1 (+ rw mgap))))))
         (per (ceiling n k)) (k (ceiling n per)) (v (coerce rows 'vector)) (out nil))
    (dotimes (r per)
      (let ((row nil))
        (dotimes (g k)
          (let ((idx (+ r (* g per))))      ; always filled column by column; :OUTPUT-MULTIPLE-COLUMNS-ROW-WISE changes only call order in Genera
            (when (< idx n) (dolist (c (aref v idx)) (push c row)))
            (when (and (>= idx n) (< g (- k 1)))
              (dotimes (j ncols) (push (%make-cell nil 0 1 nil nil) row)))))
        (push (nreverse row) out)))
    (let ((gaps nil))
      (dotimes (g k)
        (dotimes (j (- ncols 1)) (push spacing gaps))
        (when (< g (- k 1)) (push mgap gaps)))
      (values (nreverse out) (nreverse gaps)))))

(defun %finish-table (tbl stream options)
  (let* ((rows (reverse (%tbl-rows tbl)))
         (rows (if (eq (%tbl-mode tbl) :column) (%transpose rows) rows))
         (rows (if (%tbl-heading tbl) (cons (%tbl-heading tbl) rows) rows))
         (spacing (%spacing (getf options :inter-column-spacing) 1))
         (gaps nil))
    (when (and (getf options :multiple-columns) rows)
      (let ((head (and (%tbl-heading tbl) (car rows))))
        (multiple-value-setq (rows gaps) (%multi-columns (if head (cdr rows) rows) spacing options (%output-width options)))
        (when head (setq rows (cons head rows)))))
    (fresh-line stream)
    (%render-grid stream rows :spacing spacing :row-spacing (%spacing (getf options :inter-row-spacing) 0)
                              :equalize (or (getf options :equalize-column-widths) (getf options :equalize-multiple-column-widths))
                              :extend-width (getf options :extend-width) :gaps gaps)))

(defun %formatting-table-call (stream options thunk)
  (let ((tbl (%make-tbl :table)))
    (let ((*table* tbl)) (funcall thunk))
    (%finish-table tbl (%real-stream stream) options)
    nil))

(defmacro formatting-table ((&optional stream &rest options) &body body)
  "Lay out as a table the cells that BODY makes with FORMATTING-ROW (or FORMATTING-COLUMN) and FORMATTING-CELL, with an
optional FORMATTING-COLUMN-HEADINGS row.  Options: :EQUALIZE-COLUMN-WIDTHS, :INTER-COLUMN-SPACING (default 1 character),
:INTER-ROW-SPACING (default 0), :EXTEND-WIDTH (T or a width), :MAX-WIDTH, and :MULTIPLE-COLUMNS (spread the rows over
side-by-side groups of columns, with :MULTIPLE-COLUMN-INTER-COLUMN-SPACING, :EQUALIZE-MULTIPLE-COLUMN-WIDTHS and
:OUTPUT-MULTIPLE-COLUMNS-ROW-WISE)."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (declare (ignore var))
    `(%formatting-table-call ,form (list ,@options) (lambda () ,@body))))

(defun format-sequence-as-table-rows (sequence function &rest options &key (stream *standard-output*) &allow-other-keys)
  "Display each element of SEQUENCE as one row of a table: FUNCTION is called with the element and the stream and
makes the row's cells with FORMATTING-CELL.  The other options are those of FORMATTING-TABLE."
  (let ((stream (%real-stream stream)))
    (%formatting-table-call stream (%plist-remove options :stream)
                            (lambda () (map nil (lambda (e) (%formatting-row-call (lambda () (funcall function e stream)))) sequence)))))

;;; ---- item lists and multiple columns -----------------------------------------------------------------------------

(defun %grid-rows (cells k row-wise)
  (let* ((n (length cells)) (v (coerce cells 'vector)) (rows nil))
    (if row-wise
        (dotimes (r (ceiling n k))
          (let ((row nil)) (do ((j (* r k) (+ j 1))) ((or (>= j n) (>= j (* (+ r 1) k)))) (push (aref v j) row)) (push (nreverse row) rows)))
        (let ((nrows (ceiling n k)))
          (dotimes (r nrows)
            (let ((row nil)) (do ((j r (+ j nrows))) ((>= j n)) (push (aref v j) row)) (push (nreverse row) rows)))))
    (nreverse rows)))

(defun %rows-fit-p (rows spacing indent width equalize)
  (let* ((ncols (let ((m 0)) (dolist (r rows) (setq m (max m (length r)))) m)) (w (make-array ncols :initial-element 0)) (total indent))
    (dolist (r rows) (let ((j 0)) (dolist (c r) (setf (aref w j) (max (aref w j) (%cell-width c))) (setq j (+ j 1)))))
    (when equalize (let ((m 0)) (dotimes (j ncols) (setq m (max m (aref w j)))) (dotimes (j ncols) (setf (aref w j) m))))
    (dotimes (j ncols) (setq total (+ total (aref w j) (if (> j 0) spacing 0))))
    (<= total width)))

(defun %arrange-items (cells options spacing indent)
  "The ROWS (lists of cells) an item list's cells are arranged in: the options :N-ROWS, :N-COLUMNS, :ROW-WISE, or as many
columns as fit the width."
  (let* ((n (length cells)) (row-wise (getf options :row-wise t))
         (n-rows (or (getf options :n-rows) (getf options :optimal-number-of-rows))) (n-cols (getf options :n-columns))
         (equalize (getf options :equalize-column-widths)))
    (cond ((= n 0) nil)
          (n-cols (%grid-rows cells (max 1 (min n n-cols)) row-wise))
          (n-rows (%grid-rows cells (max 1 (ceiling n (max 1 n-rows))) row-wise))
          (t (let ((width (- (%output-width options) 0)))
               (do ((k (min n 100) (- k 1))) ((<= k 1) (%grid-rows cells 1 row-wise))
                 (let ((rows (%grid-rows cells k row-wise)))
                   (when (%rows-fit-p rows spacing indent width equalize) (return rows)))))))))

(defun %finish-items (tbl stream options)
  (let* ((cells (reverse (%tbl-items tbl))) (spacing (%spacing (getf options :inter-column-spacing) 2))
         (indent (or (getf options :indent) 0)) (rows (%arrange-items cells options spacing indent)))
    (when (getf options :fresh-line t) (fresh-line stream))
    (%render-grid stream rows :spacing spacing :row-spacing (%spacing (getf options :inter-row-spacing) 0)
                              :equalize (getf options :equalize-column-widths) :indent indent
                              :return-at-end (getf options :return-at-end t))))

(defun %formatting-item-list-call (stream options thunk)
  (let ((tbl (%make-tbl :items)))
    (let ((*table* tbl)) (funcall thunk))
    (%finish-items tbl (%real-stream stream) options)
    nil))

(defmacro formatting-item-list ((&optional stream &rest options) &body body)
  "Lay out as a table the FORMATTING-CELLs that BODY makes, one item per cell.  Options: :N-ROWS, :N-COLUMNS (else as many
columns as fit), :ROW-WISE (T, the default: each item goes next to the previous one; NIL: below it), :INTER-COLUMN-SPACING
(default 2 characters), :INTER-ROW-SPACING, :EQUALIZE-COLUMN-WIDTHS, :MAX-WIDTH, :FRESH-LINE and :RETURN-AT-END."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (declare (ignore var))
    `(%formatting-item-list-call ,form (list ,@options) (lambda () ,@body))))

(defun format-item-list (items &key stream printer presentation-type key (fresh-line t) (return-at-end t) (order-columnwise t)
                                    optimal-number-of-rows n-rows n-columns (additional-indentation 2) equalize-column-widths
                                    inter-row-spacing inter-column-spacing max-width)
  "Print ITEMS as a table of simple items, one per cell, by columns (ORDER-COLUMNWISE, the default) or by rows.  PRINTER is
a function of the item and the stream (default PRINC); PRESENTATION-TYPE presents each item instead; KEY picks the part to print."
  (let ((stream (%real-stream stream)))
    (%formatting-item-list-call
     stream (list :row-wise (not order-columnwise) :optimal-number-of-rows optimal-number-of-rows :n-rows n-rows
                  :n-columns n-columns :indent additional-indentation :equalize-column-widths equalize-column-widths
                  :inter-row-spacing inter-row-spacing :inter-column-spacing inter-column-spacing :max-width max-width
                  :fresh-line fresh-line :return-at-end return-at-end)
     (lambda ()
       (map nil (lambda (item)
                  (format-cell (if key (funcall key item) item)
                               (cond (printer printer)
                                     (presentation-type (lambda (x s) (present x :type presentation-type :stream s :escape nil)))
                                     (t (lambda (x s) (princ x s))))
                               :stream stream))
            items)))))

(defun %formatting-multiple-columns-call (real options fn)
  (let ((cap (%make-capture real)))
    (let ((*table* nil)) (funcall fn cap))
    (let* ((lines (%capture-lines cap))
           (cells (mapcar (lambda (ln) (%make-cell (list ln) (%line-width ln) 1 nil nil)) lines))
           (spacing (%spacing (getf options :inter-column-spacing) 2))
           (k (getf options :number-of-columns))
           (rows (%arrange-items cells (list :row-wise nil :n-columns k :max-width (getf options :max-width)) spacing 0)))
      (fresh-line real)
      (%render-grid real rows :spacing spacing))
    nil))

(defmacro formatting-multiple-columns ((&optional stream &rest options) &body body)
  "Print the lines BODY writes in several columns, filled column by column (:NUMBER-OF-COLUMNS, else as many as fit)."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%formatting-multiple-columns-call ,form (list ,@options) (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

;;; ---- textual lists --------------------------------------------------------------------------------------------

(defun %textual-element-call (real fn)
  (if (eq *textual-list* :none)
      (funcall fn real)
      (let ((cap (%make-capture real)))
        (let ((*textual-list* :none) (*table* nil)) (funcall fn cap))
        (push (%capture-lines cap) *textual-list*)))
  nil)

(defun %formatting-textual-list-call (real options thunk)
  (let ((elements nil))
    (let ((*textual-list* nil))
      (funcall thunk)
      (setq elements (reverse *textual-list*)))
    (let* ((sep (getf options :separator ", ")) (finally (getf options :finally)) (conj (getf options :conjunction))
           (if-two (getf options :if-two)) (n (length elements)) (i 0))
      (when (getf options :before) (write-string (getf options :before) real))
      (dolist (lines elements)
        (when (> i 0)
          (write-string (cond ((and (= n 2) if-two) if-two)
                              ((and (= n 2) conj) (format nil " ~A " conj))
                              ((and (= i (- n 1)) finally) finally)
                              ((and (= i (- n 1)) conj) (format nil "~A~A " sep conj))
                              (t sep))
                        real))
        (let ((first t))
          (dolist (line lines) (if first (setq first nil) (terpri real)) (%emit-segs real line)))
        (setq i (+ i 1)))
      (when (getf options :after) (write-string (getf options :after) real)))
    nil))

(defmacro formatting-textual-list ((&optional stream &rest options) &body body)
  "Print as a list in prose (\"1, 2, and 3\") the elements BODY makes with FORMATTING-TEXTUAL-LIST-ELEMENT.  Options: :SEPARATOR
(default \", \"), :CONJUNCTION (\"and\": goes before the last element), :FINALLY (the separator before the last one), :IF-TWO
(the separator when there are two), :BEFORE and :AFTER; :FILLED is accepted and ignored."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (declare (ignore var))
    `(%formatting-textual-list-call ,form (list ,@options) (lambda () ,@body))))

(defmacro formatting-textual-list-element ((&optional stream &rest options) &body body)
  "Inside FORMATTING-TEXTUAL-LIST: what BODY prints is one element of the list."
  (declare (ignorable options))
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%textual-element-call ,form (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

;;; ---- borders, indenting, filling, abbreviating --------------------------------------------------------------

(defun %capture-block (real fn)
  (let ((cap (%make-capture real)))
    (let ((*table* nil)) (funcall fn cap))
    (%capture-lines cap)))

(defun %box-chars (shape thickness)
  (let ((codes (cond ((eq shape :oval) '(#x256D #x2500 #x256E #x2502 #x2570 #x256F))
                     ((and (integerp thickness) (> thickness 1)) '(#x2554 #x2550 #x2557 #x2551 #x255A #x255D))
                     (t '(#x250C #x2500 #x2510 #x2502 #x2514 #x2518)))))
    (mapcar (lambda (c) (utf8-from-codes (list c))) codes)))

(defun %repeat-string (s n) (let ((r "")) (dotimes (i n) (setq r (%string-concat r s))) r))

(defun %surrounding-border-call (real options fn)
  (let* ((lines (%capture-block real fn)) (w (%lines-width lines)) (shape (getf options :shape :rectangle))
         (col (%stream-column real)) (margin 1) (inner (+ w (* 2 margin))))
    (when (null lines) (setq lines (list nil)))
    (destructuring-bind (tl h tr v bl br) (%box-chars shape (getf options :thickness))
      (flet ((newline () (terpri real) (%emit-spaces real col)))
        (cond ((eq shape :underline)
               (let ((first t))
                 (dolist (l lines) (if first (setq first nil) (newline)) (%emit-segs real l)))
               (newline) (write-string (%repeat-string h w) real))
              (t
               (write-string (%string-concat tl (%repeat-string h inner) tr) real)
               (dolist (l lines)
                 (newline)
                 (write-string v real) (%emit-spaces real margin) (%emit-segs real l)
                 (%emit-spaces real (+ margin (- w (%line-width l)))) (write-string v real))
               (newline)
               (write-string (%string-concat bl (%repeat-string h inner) br) real)
               (when (eq shape :drop-shadow)
                 (newline) (%emit-spaces real 1) (write-string (%repeat-string (utf8-from-codes '(#x2592)) (+ inner 1)) real))))))
    nil))

(defmacro surrounding-output-with-border ((&optional stream &rest options) &body body)
  "Draw a box around what BODY prints.  Options: :SHAPE (:RECTANGLE, :OVAL, :DROP-SHADOW or :UNDERLINE) and :THICKNESS (2 or
more draws double lines).  The box starts at the cursor and the cursor ends at its lower right."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%surrounding-border-call ,form (list ,@options) (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

(defun %emit-lines (real lines &optional (indent 0) (first-indent 0))
  (let ((first t))
    (dolist (l lines)
      (if first (progn (setq first nil) (%emit-spaces real first-indent)) (progn (terpri real) (%emit-spaces real indent)))
      (%emit-segs real l))))

(defun %indenting-output-call (real indentation fn)
  (let* ((lines (%capture-block real fn)) (col (%stream-column real)) (first t)
         (pad (if (stringp indentation) indentation (make-string (max 0 (or indentation 0)) :initial-element #\Space))))
    (dolist (l lines)
      (if first (setq first nil) (terpri real))
      (unless (and (eq l (car lines)) (> col 0)) (write-string pad real))     ; the first line starts at the cursor
      (%emit-segs real l))
    nil))

(defmacro indenting-output ((&optional stream indentation) &body body)
  "Print BODY's output with INDENTATION (a number of spaces, or a string) at the start of each line."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%indenting-output-call ,form ,indentation (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

(defun %words-of-line (line)
  "The words of a line as a list of (text style pres) with a leading flag: each word is (word style pres)."
  (let ((words nil))
    (dolist (s line)
      (let* ((text (first s)) (n (length text)) (start 0))
        (loop
          (loop (if (and (< start n) (char= (char text start) #\Space)) (setq start (+ start 1)) (return)))
          (when (>= start n) (return))
          (let ((end start))
            (loop (if (and (< end n) (char/= (char text end) #\Space)) (setq end (+ end 1)) (return)))
            (push (list (subseq text start end) (second s) (third s)) words)
            (setq start end)))))
    (nreverse words)))

(defun %filling-output-call (real options fn)
  (let* ((lines (%capture-block real fn)) (width (or (getf options :fill-column) (%output-width options)))
         (prefix (getf options :prefix)) (plen (if prefix (utf8-length prefix) 0)) (first-line t))
    (dolist (line lines)
      (let ((col (if first-line (%stream-column real) 0)) (any nil))
        (dolist (w (%words-of-line line))
          (let ((wl (utf8-length (first w))))
            (when (and any (> (+ col 1 wl) width))
              (terpri real) (when prefix (write-string prefix real)) (setq col plen any nil))
            (when any (write-char #\Space real) (setq col (+ col 1)))
            (%emit-segs real (list w)) (setq col (+ col wl) any t)))
        (setq first-line nil)
        (unless (eq line (car (last lines))) (terpri real) (when prefix (write-string prefix real)))))
    nil))

(defmacro filling-output ((&optional stream &rest options) &body body)
  "Print BODY's output with lines broken between words so none is wider than :FILL-COLUMN (default the right margin).  An
explicit newline in the output still ends a line; :PREFIX is written at the start of each continuation line."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%filling-output-call ,form (list ,@options) (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

(defun %truncate-line (line width)
  "LINE cut to WIDTH columns; returns (values line truncated-p)."
  (if (<= (%line-width line) width)
      (values line nil)
      (let ((out nil) (used 0))
        (dolist (s line)
          (let* ((text (first s)) (room (- width used)))
            (when (<= room 0) (return))
            (if (<= (utf8-length text) room)
                (progn (push s out) (setq used (+ used (utf8-length text))))
                (let ((end (utf8-prefix-end text 0 room)))
                  (when (> (utf8-length (subseq text 0 end)) room) (setq end 0))
                  (push (list (subseq text 0 end) (second s) (third s)) out)
                  (setq used (+ used (utf8-length (subseq text 0 end))))
                  (return)))))
        (values (nreverse out) t))))

(defun %abbreviating-output-call (real options fn)
  (let* ((lines (%capture-block real fn)) (width (getf options :width)) (height (getf options :height))
         (show (getf options :show-abbreviation)) (ellipsis "..."))
    (let ((cut-height (and height (> (length lines) height))))
      (when cut-height (setq lines (subseq lines 0 height)))
      (let ((first t))
        (dolist (l lines)
          (if first (setq first nil) (terpri real))
          (multiple-value-bind (line cut) (if width (%truncate-line l (if show (max 0 (- width 3)) width)) (values l nil))
            (%emit-segs real line)
            (when (and cut show) (write-string ellipsis real))))
        (when (and cut-height show) (terpri real) (write-string ellipsis real))))
    nil))

(defmacro abbreviating-output ((&optional stream &rest options) &body body)
  "Print BODY's output cut to :WIDTH columns and :HEIGHT lines; with :SHOW-ABBREVIATION true, a cut line ends in \"...\"
and so does the output when lines were dropped."
  (multiple-value-bind (var form) (%fmt-stream-parts stream)
    (let ((cap (gensym "CAP")))
      `(%abbreviating-output-call ,form (list ,@options) (lambda (,cap) (let ,(%rebind var cap) ,@body))))))

;;; ---- character styles ---------------------------------------------------------------------------------------

(defun %face-style (face)
  (let ((f (if (consp face) (car face) face)))
    (case f ((:bold :bold-italic :bold-extended) :bold) ((:italic :oblique :underline) :em) (t nil))))

(defun %call-with-pane-style (stream style thunk)
  (if (and style (typep stream 'pane-stream))
      (let ((old (pane-stream-style stream)))
        (setf (pane-stream-style stream) style)
        (unwind-protect (funcall thunk) (setf (pane-stream-style stream) old)))
      (funcall thunk)))

(defmacro with-underlining ((&optional stream) &body body)
  "Underline what BODY prints (on a window; other streams are unchanged)."
  `(%call-with-pane-style ,(if (member stream '(nil t)) '*standard-output* stream) :em (lambda () ,@body)))

(defmacro with-character-face ((face &optional stream) &body body)
  "Print BODY's output in FACE (:BOLD and :ITALIC are shown on a window as bold and underlined; other faces are normal)."
  `(%call-with-pane-style ,(if (member stream '(nil t)) '*standard-output* stream) (%face-style ,face) (lambda () ,@body)))

(defmacro with-character-style ((style &optional stream &rest options) &body body)
  "Print BODY's output in STYLE, a list (family face size) or a face: only the face is used here.  :BIND-LINE-HEIGHT is accepted."
  (declare (ignorable options))
  `(%call-with-pane-style ,(if (member stream '(nil t)) '*standard-output* stream)
                          (let ((%st ,style)) (%face-style (if (and (consp %st) (cdr %st)) (cadr %st) %st))) (lambda () ,@body)))

(defmacro with-character-family ((family &optional stream) &body body)
  "Accepted for compatibility: a character-cell window has one family, so BODY just runs."
  (declare (ignore family stream))
  `(progn ,@body))

(defmacro with-character-size ((size &optional stream) &body body)
  "Accepted for compatibility: a character-cell window has one size, so BODY just runs."
  (declare (ignore size stream))
  `(progn ,@body))
