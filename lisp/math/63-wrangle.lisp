;;;; 63-wrangle.lisp -- data frame verbs beyond select/filter/join: binding, reshaping (pivot), per-group functions, renaming.
;;;;
;;;; These are the pieces a tidyverse-style analysis needs (bind_rows, pivot_longer/wider, group_modify, rename, distinct,
;;;; coalesce).  Missing values are NIL, as everywhere in the data frame layer.

(in-package :cl)

(defun coalesce (&rest values)
  "The first of VALUES that is not NIL (missing), or NIL if all are: (coalesce nil nil 3) is 3."
  (dolist (v values nil) (when v (return v))))

(defun df-from-rows (names rows)
  "A data frame with the column NAMES from ROWS, a list of lists with one value per column."
  (make-dframe names (loop for j from 0 below (length names) collect (mapcar (lambda (r) (nth j r)) rows))))

(defun df-bind-rows (&rest frames)
  "The rows of all FRAMES one under the other.  The columns are the union of their column names in order of first appearance;
a frame without a column gets missing values (NIL) there.  Frames that are NIL or have no columns are skipped."
  (let* ((frames (remove-if (lambda (f) (or (null f) (null (dframe-names f)))) frames)) (names nil))
    (dolist (f frames) (dolist (n (dframe-names f)) (unless (member n names :test #'string=) (setq names (cons n names)))))
    (setq names (reverse names))
    (make-dframe names
                 (mapcar (lambda (n)
                           (let ((parts (mapcar (lambda (f) (if (member n (dframe-names f) :test #'string=)
                                                                (coerce (df-col f n) 'list)
                                                                (make-list (df-nrow f) :initial-element nil)))
                                                frames)))
                             (apply #'append parts)))
                         names))))

(defun df-rename (d old new)
  "D with the column OLD renamed NEW."
  (let ((old (%df-column-name d old)))
    (make-dframe (mapcar (lambda (n) (if (string= n old) new n)) (dframe-names d)) (dframe-columns d))))

(defun df-drop (d names)
  "D without the columns NAMES."
  (let ((drop (mapcar (lambda (n) (%df-column-name d n)) names)))
    (df-select d (remove-if (lambda (n) (member n drop :test #'string=)) (dframe-names d)))))

(defun df-set-column (d name values)
  "D with the column NAME set to VALUES (a sequence, or a function of a row accessor as in DF-ADD-COLUMN): replacing the column
of that name where it is, at the end otherwise."
  (if (member name (dframe-names d) :test #'string=)
      (let ((new (df-col (df-add-column d "%new" values) "%new")))
        (make-dframe (dframe-names d) (mapcar (lambda (n c) (if (string= n name) new c)) (dframe-names d) (dframe-columns d))))
      (df-add-column d name values)))

(defun df-distinct (d &optional names)
  "The first row of each different combination of the values of the columns NAMES (default all columns), keeping all columns
when NAMES are given and in order of first appearance."
  (let* ((cols (if names (mapcar (lambda (n) (%df-column-name d n)) names) (dframe-names d)))
         (seen (make-hash-table :test 'equal)) (keep nil))
    (dotimes (i (df-nrow d))
      (let ((key (mapcar (lambda (n) (df-ref d i n)) cols)))
        (unless (gethash key seen) (setf (gethash key seen) t) (setq keep (cons i keep)))))
    (df-take-rows d (reverse keep))))

;;; ---- reshaping -----------------------------------------------------------------------------------------------------------

(defun df-pivot-longer (d columns &key (names-to "name") (values-to "value"))
  "Wide to long.  The COLUMNS (names) are stacked: every row of D gives one row per column, with the other columns repeated, the
column's name in NAMES-TO and its value in VALUES-TO.  Rows are ordered by row of D, then by COLUMNS."
  (let* ((cols (mapcar (lambda (n) (%df-column-name d n)) columns))
         (ids (remove-if (lambda (n) (member n cols :test #'string=)) (dframe-names d)))
         (n (df-nrow d)) (k (length cols)))
    (make-dframe (append ids (list names-to values-to))
                 (append (mapcar (lambda (id) (let ((c (df-col d id))) (loop for i from 0 below n append (make-list k :initial-element (aref c i))))) ids)
                         (list (loop for i from 0 below n append (copy-list cols))
                               (loop for i from 0 below n append (mapcar (lambda (c) (aref (df-col d c) i)) cols)))))))

(defun df-pivot-wider (d &key names-from values-from id-cols)
  "Long to wide.  The values of the column NAMES-FROM become new column names (as text, in order of first appearance) holding
the values of VALUES-FROM; rows that agree in the ID-COLS (default: every other column) are merged into one.  A missing
combination is NIL.  Two rows with the same id and name are an error."
  (let* ((from (%df-column-name d names-from)) (val (%df-column-name d values-from))
         (ids (if id-cols (mapcar (lambda (n) (%df-column-name d n)) id-cols)
                  (remove-if (lambda (n) (or (string= n from) (string= n val))) (dframe-names d))))
         (id-index (make-hash-table :test 'equal)) (id-keys nil) (names nil) (cells (make-hash-table :test 'equal)))
    (dotimes (i (df-nrow d))
      (let* ((key (mapcar (lambda (n) (df-ref d i n)) ids)) (nm (let ((v (df-ref d i from))) (if (stringp v) v (princ-to-string v)))))
        (unless (gethash key id-index) (setf (gethash key id-index) t) (setq id-keys (cons key id-keys)))
        (unless (member nm names :test #'string=) (setq names (cons nm names)))
        (when (nth-value 1 (gethash (cons key nm) cells))
          (error "Rows are not unique: id ~S has more than one value for ~A" key nm))
        (setf (gethash (cons key nm) cells) (df-ref d i val))))
    (setq id-keys (reverse id-keys) names (reverse names))
    (make-dframe (append ids names)
                 (append (loop for j from 0 below (length ids) collect (mapcar (lambda (k) (nth j k)) id-keys))
                         (mapcar (lambda (nm) (mapcar (lambda (k) (gethash (cons k nm) cells)) id-keys)) names)))))

;;; ---- per-group functions -------------------------------------------------------------------------------------------------

(defun df-group-modify (d group-names function)
  "Apply FUNCTION to every group of D (the rows that agree on the columns GROUP-NAMES, in order of first appearance) and bind the
results.  FUNCTION is called with the group's rows as a data frame and the list of the group's key values; it returns a data
frame (any number of rows), an association list ((name . value) ...) for a single row, or NIL to leave the group out.  The result
has the group columns first, then the columns of the results.  For instance one statistical test per marker:
(df-group-modify d '(\"marker\") (lambda (g key) (list (cons \"p\" (htest-p-value (mann-whitney ...))))))."
  (let* ((names (mapcar (lambda (n) (%df-column-name d n)) group-names)) (frames nil))
    (dolist (g (df-group-by d names))
      (let* ((key (car g)) (res (funcall function (df-take-rows d (cdr g)) key))
             (res (if (and res (not (dframe-p res)))
                      (make-dframe (mapcar #'car res) (mapcar (lambda (c) (list (cdr c))) res))
                      res)))
        (when res
          (let ((m (df-nrow res)))
            (setq frames (cons (make-dframe (append names (dframe-names res))
                                            (append (mapcar (lambda (v) (make-list m :initial-element v)) key) (mapcar (lambda (c) (coerce c 'list)) (dframe-columns res))))
                               frames))))))
    (apply #'df-bind-rows (reverse frames))))

(defun df-group-transform (d group-names column function &key (name column))
  "D with the column NAME set from FUNCTION applied to COLUMN within each group of GROUP-NAMES.  FUNCTION receives the group's
values of COLUMN as a list and returns a list of the same length (centring on the median: (lambda (v) (let ((m (median v
:ignore-nil t))) (mapcar (lambda (x) (and x (- x m))) v))))."
  (let* ((names (mapcar (lambda (n) (%df-column-name d n)) group-names)) (col (df-col d (%df-column-name d column)))
         (out (make-array (df-nrow d) :initial-element nil)))
    (dolist (g (df-group-by d names))
      (let ((res (funcall function (mapcar (lambda (i) (aref col i)) (cdr g)))))
        (unless (= (length res) (length (cdr g))) (error "The function must return as many values as the group has rows"))
        (loop for i in (cdr g) for v in res do (setf (aref out i) v))))
    (df-set-column d name out)))

;;; ---- tables as text ------------------------------------------------------------------------------------------------------

(defun %fixed-number (x d)
  "X written with D decimals (D >= 0) by integer arithmetic: exact, with no exponent."
  (let* ((scale (expt 10 d)) (n (round (* (abs x) scale))) (neg (and (< x 0) (> n 0)))
         (int (floor n scale)) (frac (mod n scale)))
    (format nil "~A~D~A" (if neg "-" "") int
            (if (> d 0) (format nil ".~A" (let ((s (format nil "~D" frac))) (concatenate 'string (make-string (- d (length s)) :initial-element #\0) s))) ""))))

(defun %scientific-number (x md)
  "X in scientific notation with MD decimals in the mantissa: 4.3e-05."
  (let* ((ax (abs x)) (e (floor (/ (log ax) (log 10.0)))) (m (/ ax (expt 10.0 e))))
    (when (>= m 10.0) (setq e (+ e 1) m (/ m 10.0)))
    (when (< m 1.0) (setq e (- e 1) m (* m 10.0)))
    (let ((r (round (* m (expt 10 md)))))
      (when (>= r (expt 10 (+ md 1))) (setq r (round r 10) e (+ e 1)))
      (format nil "~A~D~Ae~A~2,'0D" (if (< x 0) "-" "") (floor r (expt 10 md))
              (if (> md 0) (format nil ".~A" (let ((s (format nil "~D" (mod r (expt 10 md))))) (concatenate 'string (make-string (- md (length s)) :initial-element #\0) s))) "")
              (if (< e 0) "-" "+") (abs e)))))

(defun format-number (x &key (digits 3) (scientific-below 0.001) (na "NA"))
  "X as text for a report: NIL is NA, an integer is itself, a float has DIGITS decimals (0.049 is 0.049, 12.3456 is 12.346) except
that a nonzero float smaller in size than SCIENTIFIC-BELOW (NIL: never) is written in scientific notation with one decimal,
4.3e-05, as p-values usually are."
  (cond ((null x) na)
        ((integerp x) (format nil "~D" x))
        ((not (realp x)) (princ-to-string x))
        ((>= (abs x) 1e300) (if (> x 0) "Inf" "-Inf"))
        ((and scientific-below (/= x 0) (< (abs x) scientific-below)) (%scientific-number (float x) 1))
        (t (%fixed-number x digits))))

(defun df->markdown (d &key columns names (digits 3) formats max-rows caption (na "NA"))
  "The data frame D as a Markdown table (a string), for a commentary cell or a report: numbers right-aligned, text left-aligned.
COLUMNS picks and orders the columns; NAMES gives other headers (an alist ((column . header) ...) or a list of headers in order);
DIGITS is the number of decimals of floats, or an alist (column . digits); FORMATS an alist (column . function of the value that
returns text) for columns that need something else; floats below 0.001 in size come out in scientific notation (see
FORMAT-NUMBER).  MAX-ROWS shows only the first rows, CAPTION is put above the table in italics, and NA is the text of a missing value.
Put the table in its own paragraph, as in (princ (df->markdown top :columns '(\"marker\" \"p\"))), and a notebook shows and exports it as a table."
  (let* ((cols (mapcar (lambda (c) (%df-column-name d c)) (or columns (dframe-names d))))
         (headers (cond ((null names) cols)
                        ((and (consp names) (consp (car names))) (mapcar (lambda (c) (or (cdr (assoc c names :test #'string-equal)) c)) cols))
                        (t (mapcar (lambda (c h) (or h c)) cols (append names (make-list (max 0 (- (length cols) (length names)))))))))
         (n (if max-rows (min max-rows (df-nrow d)) (df-nrow d))))
    (flet ((escape (s) (with-output-to-string (o)
                         (loop for ch across s do (cond ((char= ch #\|) (write-string "\\|" o)) ((char= ch #\Newline) (write-char #\Space o)) (t (write-char ch o))))))
           (numeric-p (c) (let ((v (remove nil (coerce (df-col d c) 'list)))) (and v (every #'realp v)))))
      (let* ((dg (lambda (c) (if (consp digits) (or (cdr (assoc c digits :test #'string-equal)) 3) digits)))
             (rows (loop for i from 0 below n
                         collect (mapcar (lambda (c)
                                           (let* ((v (aref (df-col d c) i)) (f (cdr (assoc c formats :test #'string-equal))))
                                             (escape (cond (f (funcall f v)) ((null v) na) ((stringp v) v) ((realp v) (format-number v :digits (funcall dg c) :na na)) (t (princ-to-string v))))))
                                         cols)))
             (lines (append (list (format nil "| ~{~A~^ | ~} |" (mapcar #'escape headers))
                                  (format nil "|~{~A~}" (mapcar (lambda (c) (if (numeric-p c) " ---: |" " --- |")) cols)))
                            (mapcar (lambda (r) (format nil "| ~{~A~^ | ~} |" r)) rows)))
             (table (%join-strings lines (string #\Newline))))
        (if caption (format nil "*~A*~%~%~A" caption table) table)))))
