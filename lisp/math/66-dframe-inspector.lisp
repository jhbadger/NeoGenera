;;;; 66-dframe-inspector.lisp -- the Data Frame Inspector: a data frame as a scrollable spreadsheet.
;;;;
;;;; (inspect df), :Inspect df, (inspect-dframe df), or clicking a data frame the Listener printed opens it.
;;;; (It lives with the data frames because the math library loads after the window system.)  The header row and the
;;;; row numbers stay in place while the cells scroll under them in both directions; the status line shows the
;;;; current cell in full and a summary of its column.  Keys: arrows (and C-f C-b C-n C-p), PgUp/PgDn (M-v C-v),
;;;; Home/End (first/last column), < and > (first/last row), Tab; s sorts by the current column (ascending,
;;;; descending, original order); / (or C-s, C-r backward) searches every cell and n / N repeat it; j jumps to a row
;;;; number (or a column name); Return inspects the cell's value and c the whole column; g recomputes; q closes.
;;;; The mouse: click a cell to select it, click a column name to sort, the wheel and scroll bar scroll the rows.

(in-package :cl)

(defparameter *dframe-inspector-max-width* 24 "The widest a column of the Data Frame Inspector is drawn; longer values are cut.")
(defparameter *dframe-inspector-sample* 2000 "Column widths are measured on at most this many rows (spread evenly).")

(defclass dframe-inspector (window)
  ((frame :initarg :frame :accessor dfi-frame)
   (order :initform nil :accessor dfi-order)          ; display position -> row of the frame
   (row :initform 0 :accessor dfi-row)                ; the cursor, in display positions
   (col :initform 0 :accessor dfi-col)
   (top :initform 0 :accessor dfi-top)                ; first display row shown
   (left :initform 0 :accessor dfi-left)              ; first column shown
   (follow :initform t :accessor dfi-follow)          ; keep the cursor in view (off after the wheel scrolls)
   (widths :initform nil :accessor dfi-widths)
   (numeric :initform nil :accessor dfi-numeric)      ; per column: every value a number (names are then right-aligned)
   (sort-col :initform nil :accessor dfi-sort-col)
   (sort-desc :initform nil :accessor dfi-sort-desc)
   (summaries :initform (make-hash-table) :accessor dfi-summaries)
   (prompt :initform nil :accessor dfi-prompt)          ; while typing: (kind . text), kind :search, :search-back or :jump
   (search :initform nil :accessor dfi-search-text)     ; the text last searched for (lower case); its matches are marked
   (message :initform nil :accessor dfi-message)        ; shown in the status line until the next key
   (layout :initform nil :accessor dfi-layout)))       ; from the last draw: (index-width data-y visible-rows ((col x w) ...))

(defmethod initialize-instance :after ((w dframe-inspector) &rest args)
  (declare (ignore args))
  (dfi-reset w))

(defun dfi-reset (w)
  "Recompute the display order, column widths and summaries (after the frame has changed)."
  (let ((d (dfi-frame w)))
    (setf (dfi-order w) (let ((v (make-array (df-nrow d)))) (dotimes (i (df-nrow d) v) (setf (aref v i) i)))
          (dfi-widths w) (coerce (loop for j from 0 below (df-ncol d) collect (%dfi-measure d j)) 'vector)
          (dfi-numeric w) (coerce (loop for c in (dframe-columns d) collect (and (find-if-not #'null c) (every (lambda (v) (or (null v) (realp v))) c) t)) 'vector))
    (clrhash (dfi-summaries w))
    (when (dfi-sort-col w) (%dfi-sort w))
    (%dfi-clamp w)))

;;; ---- cell text ------------------------------------------------------------------------------------------------

(defun %dfi-trim-zeros (s)
  (let ((e (position-if (lambda (c) (char-equal c #\e)) s)))
    (if e
        (%string-concat (%dfi-trim-zeros (subseq s 0 e)) (subseq s e))
        (if (find #\. s) (let ((end (length s))) (loop while (char= (char s (- end 1)) #\0) do (decf end))
                           (when (char= (char s (- end 1)) #\.) (incf end)) (subseq s 0 (min end (length s))))
            s))))

(defun %dfi-number (x)
  "A float in at most about ten characters, without trailing zeros."
  (let ((s (prin1-to-string x)))
    (cond ((<= (length s) 10) s)
          ((or (zerop x) (and (>= (abs x) 1e-3) (< (abs x) 1e7))) (%dfi-trim-zeros (format nil "~,4F" x)))
          (t (%dfi-trim-zeros (format nil "~,3E" x))))))

(defun %dfi-cell-text (v)
  "The text of a cell: (values text right-aligned-p missing-p)."
  (cond ((null v) (values "NA" t t))
        ((floatp v) (values (%dfi-number v) t nil))
        ((realp v) (values (princ-to-string v) t nil))
        ((stringp v) (values (substitute #\Space #\Tab (substitute #\Space #\Newline v)) nil nil))
        (t (values (prin1-to-string v) nil nil))))

(defun %dfi-fit (text width)
  "TEXT cut to WIDTH display columns, ending in an ellipsis when cut."
  (if (<= (utf8-length text) width)
      text
      (%string-concat (subseq text 0 (utf8-prefix-end text 0 (max 0 (- width 1)))) (utf8-from-codes (list #x2026)))))

(defun %dfi-measure (d j)
  (let* ((col (nth j (dframe-columns d))) (n (length col)) (step (max 1 (ceiling n *dframe-inspector-sample*)))
         (w (+ 2 (utf8-length (nth j (dframe-names d))))))            ; room for the sort arrow
    (loop for i from 0 below n by step do (setq w (max w (utf8-length (%dfi-cell-text (aref col i))))))
    (max 3 (min w *dframe-inspector-max-width*))))

;;; ---- sorting ---------------------------------------------------------------------------------------------------

(defun %dfi-less (a b)
  (cond ((and (realp a) (realp b)) (< a b))
        ((realp a) t) ((realp b) nil)
        ((and (stringp a) (stringp b)) (string< a b))
        (t (string< (prin1-to-string a) (prin1-to-string b)))))

(defun %dfi-sort (w)
  (let* ((d (dfi-frame w)) (n (df-nrow d)) (idx (loop for i from 0 below n collect i)))
    (if (null (dfi-sort-col w))
        (setf (dfi-order w) (coerce idx 'vector))
        (let ((col (nth (dfi-sort-col w) (dframe-columns d))) (desc (dfi-sort-desc w)))
          (setf (dfi-order w)
                (coerce (stable-sort idx (lambda (i j)
                                           (let ((a (aref col i)) (b (aref col j)))
                                             (cond ((null a) nil) ((null b) t)          ; missing values last either way
                                                   (desc (%dfi-less b a)) (t (%dfi-less a b))))))
                        'vector))))))

(defun dfi-cycle-sort (w j)
  "Sort by column J: ascending, then descending, then back to the frame's own order.  The cursor goes to the top."
  (cond ((not (eql (dfi-sort-col w) j)) (setf (dfi-sort-col w) j (dfi-sort-desc w) nil))
        ((not (dfi-sort-desc w)) (setf (dfi-sort-desc w) t))
        (t (setf (dfi-sort-col w) nil (dfi-sort-desc w) nil)))
  (%dfi-sort w)
  (setf (dfi-row w) 0 (dfi-top w) 0 (dfi-col w) j (dfi-follow w) t))

;;; ---- the cursor --------------------------------------------------------------------------------------------------

(defun dfi-current-row-index (w)
  "The frame's row number under the cursor, or NIL when the frame has no rows."
  (let ((o (dfi-order w))) (and (< (dfi-row w) (length o)) (aref o (dfi-row w)))))

(defun dfi-current-value (w)
  "The value in the cell under the cursor (NIL when the frame is empty)."
  (let ((r (dfi-current-row-index w)) (d (dfi-frame w)))
    (and r (> (df-ncol d) 0) (aref (nth (dfi-col w) (dframe-columns d)) r))))

(defun %dfi-clamp (w)
  (let ((d (dfi-frame w)))
    (setf (dfi-row w) (max 0 (min (dfi-row w) (- (df-nrow d) 1)))
          (dfi-col w) (max 0 (min (dfi-col w) (- (df-ncol d) 1)))
          (dfi-top w) (max 0 (min (dfi-top w) (max 0 (- (df-nrow d) 1))))
          (dfi-left w) (max 0 (min (dfi-left w) (max 0 (- (df-ncol d) 1)))))))

(defun dfi-move (w drow dcol)
  "Move the cursor DROW rows and DCOL columns (staying inside the frame) and bring it into view."
  (setf (dfi-row w) (+ (dfi-row w) drow) (dfi-col w) (+ (dfi-col w) dcol) (dfi-follow w) t)
  (%dfi-clamp w))

(defun dfi-goto (w &key row col)
  "Put the cursor on display ROW and/or column COL and bring it into view."
  (when row (setf (dfi-row w) row))
  (when col (setf (dfi-col w) col))
  (setf (dfi-follow w) t)
  (%dfi-clamp w))

(defun %dfi-page (w) (max 1 (- (or (third (dfi-layout w)) (- (window-h w) 5)) 1)))

;;; ---- column summaries ------------------------------------------------------------------------------------------

(defun dfi-column-summary (w j)
  "A one-line summary of column J: counts, and mean, sd and range for numbers or the commonest values for text."
  (or (gethash j (dfi-summaries w))
      (setf (gethash j (dfi-summaries w))
            (let* ((all (coerce (nth j (dframe-columns (dfi-frame w))) 'list)) (vals (remove nil all))
                   (missing (- (length all) (length vals))))
              (cond ((null vals) (format nil "n 0  NA ~D" missing))
                    ((every #'realp vals)
                     (format nil "n ~D  NA ~D  mean ~A  sd ~A  min ~A  max ~A" (length vals) missing
                             (%dfi-cell-text (float (mean vals))) (if (cdr vals) (%dfi-cell-text (float (std-dev vals))) "NA")
                             (%dfi-cell-text (minimum vals)) (%dfi-cell-text (maximum vals))))
                    (t (let ((h (make-hash-table :test 'equal)) (pairs nil))
                         (dolist (v vals) (setf (gethash v h) (+ 1 (gethash v h 0))))
                         (maphash (lambda (k c) (push (cons k c) pairs)) h)
                         (setq pairs (sort pairs (lambda (a b) (> (cdr a) (cdr b)))))
                         (format nil "n ~D  NA ~D  distinct ~D  commonest ~{~A~^, ~}" (length vals) missing (length pairs)
                                 (loop for (k . c) in pairs repeat 3 collect (format nil "~A (~D)" (%dfi-fit (%dfi-cell-text k) 16) c))))))))))

;;; ---- searching and jumping ---------------------------------------------------------------------------------------

(defun %dfi-matches-p (v needle)
  "Does the cell value V contain NEEDLE (lower case)?  The text shown is searched, and a float's full digits too;
a missing value is the text NA."
  (or (search needle (utf8-downcase (%dfi-cell-text v)))
      (and (floatp v) (search needle (prin1-to-string v)))))

(defun dfi-search (w needle &key backward (skip-current t))
  "Move the cursor to the next cell (row by row, in display order) containing NEEDLE, ignoring case, wrapping round at
the end; BACKWARD searches towards the top.  Returns true when a cell was found; the status line says how it went."
  (let* ((d (dfi-frame w)) (n (df-nrow d)) (nc (df-ncol d)) (total (* n nc)) (needle (utf8-downcase needle)))
    (setf (dfi-search-text w) (if (string= needle "") nil needle))
    (cond ((or (string= needle "") (= total 0)) (setf (dfi-message w) nil) nil)
          (t (let ((start (+ (* (dfi-row w) nc) (dfi-col w))) (step (if backward -1 1)) (cols (dframe-columns d)) (order (dfi-order w)))
               (loop for k from (if skip-current 1 0) to total
                     do (let* ((cell (mod (+ start (* step k)) total)) (pos (floor cell nc)) (j (mod cell nc)))
                          (when (%dfi-matches-p (aref (nth j cols) (aref order pos)) needle)
                            (dfi-goto w :row pos :col j)
                            (setf (dfi-message w)
                                  (cond ((and (= cell start) (> k 0)) (format nil "Only match: ~A" needle))
                                        ((if backward (> cell start) (< cell start)) (format nil "Wrapped: ~A" needle))
                                        (t nil)))
                            (return-from dfi-search t))))
               (setf (dfi-message w) (format nil "Not found: ~A" needle))
               nil)))))

(defun dfi-jump (w text)
  "Go to the row whose number (as shown in the left column) is TEXT; if TEXT is not a number, to the column whose
name is TEXT, or else begins with it, or else contains it (ignoring case).  Returns true when it went somewhere."
  (let* ((d (dfi-frame w)) (text (string-trim " " text)) (number (ignore-errors (parse-integer text))))
    (setf (dfi-message w) nil)
    (cond ((string= text "") nil)
          (number
           (let ((pos (and (< -1 number (df-nrow d)) (position number (dfi-order w)))))
             (if pos (progn (dfi-goto w :row pos) t)
                 (progn (setf (dfi-message w) (format nil "No row ~D (rows are 0 to ~D)" number (- (df-nrow d) 1))) nil))))
          (t (let* ((key (utf8-downcase text)) (names (mapcar #'utf8-downcase (dframe-names d)))
                    (j (or (position key names :test #'string=)
                           (position-if (lambda (nm) (eql 0 (search key nm))) names)
                           (position-if (lambda (nm) (search key nm)) names))))
               (if j (progn (dfi-goto w :col j) t)
                   (progn (setf (dfi-message w) (format nil "No row or column ~A" text)) nil)))))))

(defun dfi-start-prompt (w kind)
  "Begin typing a search (KIND :search or :search-back) or a row or column to jump to (:jump) in the status line."
  (setf (dfi-prompt w) (cons kind "") (dfi-message w) nil))

(defun %dfi-prompt-label (kind)
  (case kind (:search "Search: ") (:search-back "Search backward: ") (t "Jump to row (or column name): ")))

(defun %dfi-drop-last-char (s)
  "S (UTF-8 bytes) without its last character."
  (let ((end (length s)))
    (when (> end 0)
      (decf end)
      (loop while (and (> end 0) (= #x80 (logand #xC0 (char-code (char s end))))) do (decf end)))
    (subseq s 0 end)))

(defun %dfi-prompt-key (w key)
  "A key typed while the status line prompts: edit the text, Return to act on it, Escape or C-g to give up."
  (let* ((c (key-code key)) (m (key-mods key)) (p (dfi-prompt w)) (kind (car p)) (text (cdr p)))
    (cond ((eq c :return)
           (setf (dfi-prompt w) nil)
           (if (eq kind :jump) (dfi-jump w text) (dfi-search w text :backward (eq kind :search-back))))
          ((or (eq c :escape) (and (eql c 103) (/= 0 (logand m +ctrl+)))) (setf (dfi-prompt w) nil))
          ((eq c :backspace) (setf (cdr p) (%dfi-drop-last-char text)))
          ((and (integerp c) (>= c 32) (zerop (logand m (logior +ctrl+ +meta+))))
           (setf (cdr p) (%string-concat text (utf8-from-codes (list c))))))
    t))

;;; ---- drawing ------------------------------------------------------------------------------------------------------

(defun %dfi-visible-columns (w from avail)
  "The columns that fit in AVAIL cells starting with column FROM: a list of (column x width); at least one."
  (let ((x 0) (out nil) (widths (dfi-widths w)))
    (loop for j from from below (length widths)
          do (let ((cw (aref widths j)))
               (when (and out (> (+ x cw) avail)) (return))
               (push (list j x (min cw (max 1 avail))) out)
               (setq x (+ x cw 1))))
    (nreverse out)))

(defun %dfi-scroll-into-view (w avail rows)
  (let ((n (length (dfi-order w))))
    (when (dfi-follow w)
      (when (< (dfi-row w) (dfi-top w)) (setf (dfi-top w) (dfi-row w)))
      (when (>= (dfi-row w) (+ (dfi-top w) rows)) (setf (dfi-top w) (+ 1 (- (dfi-row w) rows))))
      (when (< (dfi-col w) (dfi-left w)) (setf (dfi-left w) (dfi-col w)))
      (loop until (or (>= (dfi-left w) (dfi-col w))
                      (member (dfi-col w) (%dfi-visible-columns w (dfi-left w) avail) :key #'first))
            do (incf (dfi-left w))))
    (setf (dfi-top w) (max 0 (min (dfi-top w) (max 0 (- n rows)))))))

(defmethod window-draw-content ((w dframe-inspector) screen ix iy iw ih focused)
  (declare (ignore focused))
  (let* ((d (dfi-frame w)) (n (df-nrow d)) (fg (tc :fg)) (bg (tc :bg)) (dim (tc :dim))
         (hi-fg (tc :hi-fg)) (hi-bg (tc :hi-bg)) (hi-attr (if (= -1 hi-bg) +reverse+ 0))
         (head-bg (tc :inactive-bg)) (head-fg (tc :inactive-fg))
         (idxw (+ 1 (max 3 (length (princ-to-string n))))) (avail (max 1 (- iw idxw 1))) (rows (max 1 (- ih 3)))
         (right (+ ix iw)))
    (screen-fill screen iy ix ih iw 32 fg bg 0)
    (when (= (df-ncol d) 0)
      (screen-draw-string screen iy ix "(a data frame with no columns)" dim bg 0)
      (return-from window-draw-content nil))
    (%dfi-scroll-into-view w avail rows)
    (let ((cols (%dfi-visible-columns w (dfi-left w) avail)) (x0 (+ ix idxw 1)))
      (setf (dfi-layout w) (list idxw 2 rows cols)
            (window-content-height w) (+ n 3) (window-scroll w) (dfi-top w))
      (flet ((put (r c text cfg cbg attr width right-align)
               (let* ((s (%dfi-fit text width)) (pad (if right-align (- width (utf8-length s)) 0)))
                 (when (< (+ c pad) right)
                   (screen-draw-string screen r (+ c pad) s cfg cbg attr 0 (utf8-prefix-end s 0 (- right c pad)))))))
        ;; header: column names over a rule, the current column highlighted, the sort column marked
        (screen-fill screen iy ix 1 iw 32 head-fg head-bg 0)
        (put iy ix (if (> (dfi-left w) 0) "<" "") head-fg head-bg 0 idxw nil)
        (dolist (c cols)
          (destructuring-bind (j x cw) c
            (let* ((name (nth j (dframe-names d)))
                   (label (if (eql j (dfi-sort-col w)) (%string-concat name " " (utf8-from-codes (list (if (dfi-sort-desc w) +arrow-down+ +arrow-up+)))) name))
                   (cur (= j (dfi-col w))))
              (when cur (screen-fill screen iy (+ x0 x) 1 (min cw (max 0 (- right x0 x))) 32 hi-fg hi-bg hi-attr))
              (put iy (+ x0 x) label (if cur hi-fg head-fg) (if cur hi-bg head-bg) (logior +bold+ (if cur hi-attr 0)) cw (aref (dfi-numeric w) j)))))
        (let ((last (car (last cols))))
          (when (< (+ (first last) 1) (df-ncol d))
            (put iy (- right 1) ">" head-fg head-bg +bold+ 1 nil)))
        (dotimes (k iw) (screen-put screen (+ iy 1) (+ ix k) +h+ dim bg 0))
        (dolist (c cols) (let ((sx (+ x0 (second c) (third c)))) (when (< sx right) (screen-put screen (+ iy 1) sx #x253C dim bg 0))))
        (when (< (+ ix idxw) right) (screen-put screen (+ iy 1) (+ ix idxw) #x253C dim bg 0))
        ;; the cells
        (if (= n 0)
            (screen-draw-string screen (+ iy 2) ix "(no rows)" dim bg 0)
            (dotimes (k rows)
              (let ((pos (+ (dfi-top w) k)) (r (+ iy 2 k)))
                (when (< pos n)
                  (let ((row (aref (dfi-order w) pos)) (cur-row (= pos (dfi-row w))))
                    (put r ix (princ-to-string row) (if cur-row fg dim) bg (if cur-row +bold+ 0) (- idxw 1) t)
                    (screen-put screen r (+ ix idxw) +v+ dim bg 0)
                    (dolist (c cols)
                      (destructuring-bind (j x cw) c
                        (multiple-value-bind (text right-align missing) (%dfi-cell-text (aref (nth j (dframe-columns d)) row))
                          (let ((cur (and cur-row (= j (dfi-col w))))
                                (match (and (dfi-search-text w) (%dfi-matches-p (aref (nth j (dframe-columns d)) row) (dfi-search-text w)))))
                            (when cur (screen-fill screen r (+ x0 x) 1 (min cw (max 0 (- right x0 x))) 32 hi-fg hi-bg hi-attr))
                            (put r (+ x0 x) text (cond (cur hi-fg) (match (tc :link)) (missing dim) (t fg)) (if cur hi-bg bg)
                                 (logior (if cur hi-attr 0) (if match (logior +bold+ +underline+) 0)) cw right-align)
                            (let ((sx (+ x0 x cw))) (when (< sx right) (screen-put screen r sx +v+ dim bg 0))))))))))))
        ;; the status line: a prompt being typed; or a message, where the cursor is, the cell in full, the column's summary
        (screen-fill screen (+ iy ih -1) ix 1 iw 32 head-fg head-bg 0)
        (if (dfi-prompt w)
            (let* ((label (%dfi-prompt-label (car (dfi-prompt w)))) (text (cdr (dfi-prompt w)))
                   (shown (let ((room (max 1 (- iw (utf8-length label) 1))))     ; the end of a long text stays visible
                            (if (<= (utf8-length text) room) text
                                (subseq text (utf8-prefix-end text 0 (- (utf8-length text) room)))))))
              (put (+ iy ih -1) ix (%string-concat label shown) head-fg head-bg +bold+ iw nil)
              (setf (window-cursor w) (cons (+ iy ih -1) (+ ix (min (- iw 1) (utf8-length (%string-concat label shown)))))))
            (let* ((j (dfi-col w)) (name (nth j (dframe-names d)))
                   (where (if (= n 0) (format nil "~A: no rows" name)
                              (format nil "row ~D (~D of ~D)  ~A = ~A" (dfi-current-row-index w) (+ 1 (dfi-row w)) n name
                                      (%dfi-cell-text (dfi-current-value w)))))
                   (line (format nil "~@[~A    ~]~A    ~A" (dfi-message w) where (dfi-column-summary w j))))
              (put (+ iy ih -1) ix line head-fg head-bg 0 iw nil)))))))

;;; ---- keys and mouse ---------------------------------------------------------------------------------------------

(defmethod window-key ((w dframe-inspector) key)
  (when (dfi-prompt w) (return-from window-key (%dfi-prompt-key w key)))
  (setf (dfi-message w) nil)
  (let* ((c (key-code key)) (m (key-mods key)) (ctrl (/= 0 (logand m +ctrl+))) (meta (/= 0 (logand m +meta+)))
         (plain (zerop (logand m (logior +ctrl+ +meta+)))) (d (dfi-frame w)) (cells (and (> (df-ncol d) 0) (> (df-nrow d) 0))))
    (cond ((and cells (or (and plain (eql c 47)) (and ctrl (eql c 115)))) (dfi-start-prompt w :search) t)   ; /  C-s
          ((and cells ctrl (eql c 114)) (dfi-start-prompt w :search-back) t)                             ; C-r
          ((and plain (eql c 110) (dfi-search-text w)) (dfi-search w (dfi-search-text w)) t)             ; n
          ((and plain (eql c 78) (dfi-search-text w)) (dfi-search w (dfi-search-text w) :backward t) t)  ; N
          ((and cells plain (eql c 106)) (dfi-start-prompt w :jump) t)                                    ; j
          ((and (eq c :escape) (dfi-search-text w)) (setf (dfi-search-text w) nil) t)                    ; Escape: unmark
          ((or (eq c :up) (and ctrl (eql c 112))) (dfi-move w -1 0) t)
          ((or (eq c :down) (and ctrl (eql c 110))) (dfi-move w 1 0) t)
          ((or (eq c :left) (and ctrl (eql c 98))) (dfi-move w 0 -1) t)
          ((or (eq c :right) (and ctrl (eql c 102))) (dfi-move w 0 1) t)
          ((eq c :tab) (if (/= 0 (logand m +shift+)) (dfi-move w 0 -1) (dfi-move w 0 1)) t)
          ((or (eq c :pgup) (and meta (eql c 118))) (dfi-move w (- (%dfi-page w)) 0) t)
          ((or (eq c :pgdn) (and ctrl (eql c 118))) (dfi-move w (%dfi-page w) 0) t)
          ((and (eq c :home) ctrl) (dfi-goto w :row 0) t)
          ((and (eq c :end) ctrl) (dfi-goto w :row (- (df-nrow d) 1)) t)
          ((or (eq c :home) (and ctrl (eql c 97))) (dfi-goto w :col 0) t)
          ((or (eq c :end) (and ctrl (eql c 101))) (dfi-goto w :col (- (df-ncol d) 1)) t)
          ((or (eql c 60) (and meta (eql c 60))) (dfi-goto w :row 0) t)                         ; <  M-<
          ((or (eql c 62) (and meta (eql c 62))) (dfi-goto w :row (- (df-nrow d) 1)) t)         ; >  M->
          ((and plain (eql c 115) (> (df-ncol d) 0)) (dfi-cycle-sort w (dfi-col w)) t)          ; s
          ((and (eq c :return) (dfi-current-row-index w)) (open-inspector (window-wm w) (dfi-current-value w)) t)
          ((and plain (eql c 99) (> (df-ncol d) 0)) (open-inspector (window-wm w) (nth (dfi-col w) (dframe-columns d))) t) ; c
          ((and plain (eql c 103)) (dfi-reset w) t)                                              ; g
          ((and plain (eql c 113)) (wm-close-window (window-wm w) w) t)                          ; q
          (t nil))))

(defmethod window-pre-key ((w dframe-inspector) key)
  ;; while the status line prompts, typed keys are text even where the window manager has a meaning for them (M-t ...)
  (and (dfi-prompt w) (not (member (key-code key) '(:f6 :f7 :f8 :f9 :f10 :f11))) (%dfi-prompt-key w key)))

(defmethod window-scroll-by ((w dframe-inspector) n)
  (setf (dfi-top w) (max 0 (min (- (dfi-top w) n) (max 0 (- (df-nrow (dfi-frame w)) 1)))) (dfi-follow w) nil))

(defun %dfi-hit (w lx ly)
  "What is at content position (LX, LY): (:header column), (:cell position column), (:row position) or NIL."
  (let ((layout (dfi-layout w)))
    (when layout
      (destructuring-bind (idxw data-y rows cols) layout
        (let ((col (loop for (j x cw) in cols when (and (>= lx (+ idxw 1 x)) (< lx (+ idxw 1 x cw))) return j))
              (pos (+ (dfi-top w) (- ly data-y))))
          (cond ((and (= ly 0) col) (list :header col))
                ((and (>= ly data-y) (< (- ly data-y) rows) (< pos (df-nrow (dfi-frame w))))
                 (if col (list :cell pos col) (list :row pos)))
                (t nil)))))))

(defmethod window-mouse ((w dframe-inspector) kind lx ly button mods)
  (declare (ignore mods))
  (when (and (eq kind :press) (= button 0))
    (let ((hit (%dfi-hit w lx ly)))
      (case (car hit)
        (:header (dfi-cycle-sort w (second hit)))
        (:cell (dfi-goto w :row (second hit) :col (third hit)))
        (:row (dfi-goto w :row (second hit))))))
  t)

(defmethod window-hover-doc ((w dframe-inspector) lx ly)
  (case (car (%dfi-hit w lx ly))
    (:header "L: sort by this column (again: descending, a third time: original order)")
    ((:cell :row) "L: select   Return: inspect the value   c: inspect the column   s: sort   /: search   j: jump to a row")
    (t "Arrows/PgUp/PgDn/Home/End/< >: move   /: search (n N: again)   j: jump   s: sort   Return: inspect   q: close")))

;;; ---- opening ------------------------------------------------------------------------------------------------------

(defun open-dframe-inspector (wm d)
  "Open a Data Frame Inspector on the data frame D in the window manager WM, as wide and tall as the screen allows."
  (let* ((widths (loop for j from 0 below (df-ncol d) collect (%dfi-measure d j)))
         (want (+ 2 1 (max 4 (length (princ-to-string (df-nrow d)))) (reduce #'+ (mapcar #'1+ widths)) 2))
         (win (make-instance 'dframe-inspector :frame d
                             :title (format nil "Data frame: ~D rows x ~D columns" (df-nrow d) (df-ncol d))
                             :x 2 :y 1 :w (max 40 (min want (- (wm-cols wm) 4))) :h (max 8 (min (+ (df-nrow d) 6) (- (wm-area-height wm) 2))))))
    (wm-add-window wm win)
    win))

(defun inspect-dframe (d)
  "Show the data frame D in the Data Frame Inspector (a scrollable spreadsheet view), or print it outside the window system."
  (unless (dframe-p d) (error "~S is not a data frame" d))
  (if *wm* (open-dframe-inspector *wm* d) (print d))
  (values))

(define-select-activity #\T "Data Frame Inspector" (lambda (w) (typep w 'dframe-inspector)) nil)

;; a data frame printed in the Listener (or shown anywhere as a presentation): a click opens it as a table
(define-presentation-command (view-dframe dframe :documentation "View as table" :default t) (d)
  (when *wm* (open-dframe-inspector *wm* d)))
