;;;; 04-nb-meta.lisp -- notebooks as reports: front matter, figure options, numbered headings and a table of contents.
;;;;
;;;; FRONT MATTER is a block at the very top of a notebook, as in R Markdown:
;;;;
;;;;     ---
;;;;     title: Serum markers and NLR
;;;;     author: A. Researcher
;;;;     date: "`r (today-string)`"          <- an inline expression, filled in when the notebook has been run
;;;;     toc: true                            <- a table of contents (toc-depth: 2 keeps the first two heading levels)
;;;;     number-sections: true                <- 1, 1.1, 1.2 ... before the headings
;;;;     ---
;;;;
;;;; It stays the first lines of the first commentary cell, so a notebook reads and writes as before; exports (HTML, PDF,
;;;; tangled code) take it out of the text and show the title, author and date instead.  Only `key: value` lines are
;;;; understood (a value may be quoted); a block with anything else in it is ordinary Markdown.
;;;;
;;;; FIGURE OPTIONS on a code cell's fence steer how its pictures are exported:  fig.width=500 and fig.height=300 (pixels,
;;;; the other follows the picture's proportions), fig.align=center (or left, right) and fig.cap=Words_of_a_caption (an
;;;; underscore is a space).  The width and height (HTML and PDF) and the alignment (HTML) change how pictures are exported; the caption
;;;; appears in HTML and PDF.  fig.views=4 (or fig.views=0:0:90,20:0:45) adds more views of a 3-D graph the cell makes to its result: see
;;;; NB-VIEW-ROTATIONS.

(in-package :cl)

;;; ---- front matter -----------------------------------------------------------------------------------------------

(defun %nb-key-line-p (line)
  "True for `key: value` (the key letters, digits, - _ . and starting with a letter)."
  (let ((colon (position #\: line)))
    (and colon (> colon 0) (alpha-char-p (char line 0))
         (every (lambda (c) (or (alphanumericp c) (member c '(#\- #\_ #\.)))) (subseq line 0 colon)))))

(defun %nb-unquote (s)
  (let ((s (string-trim '(#\Space #\Tab) s)))
    (if (and (>= (length s) 2) (member (char s 0) '(#\" #\')) (char= (char s 0) (char s (- (length s) 1))))
        (subseq s 1 (- (length s) 1))
        s)))

(defun nb-split-front-matter (text)
  "If TEXT starts with a front matter block, two values: its (key . value) pairs (keys in lower case, values unquoted) and the
text after it with the blank lines that follow removed.  Otherwise NIL and TEXT."
  (let* ((lines (split-lines text)) (first (car lines)))
    (if (not (and first (string= (string-right-trim '(#\Space #\Tab #\Return) first) "---")))
        (values nil text)
        (let ((end nil) (i 1) (pairs nil) (ok t))
          (dolist (l (cdr lines))
            (let ((tl (string-trim '(#\Space #\Tab #\Return) l)))
              (cond (end nil)
                    ((or (string= tl "---") (string= tl "...")) (setq end i))
                    ((or (string= tl "") (char= (char tl 0) #\#)) nil)
                    ((%nb-key-line-p tl)
                     (let ((c (position #\: tl)))
                       (setq pairs (cons (cons (string-downcase (subseq tl 0 c)) (%nb-unquote (subseq tl (+ c 1)))) pairs))))
                    (t (setq ok nil))))
            (setq i (+ i 1)))
          (if (and end ok pairs)
              (let ((rest (nthcdr (+ end 1) lines)))
                (loop while (and rest (= (length (string-trim '(#\Space #\Tab #\Return) (car rest))) 0)) do (setq rest (cdr rest)))
                (values (reverse pairs) (join-lines rest)))
              (values nil text))))))

(defun nb-front-matter (cells)
  "The front matter of the notebook CELLS and the cells without it: two values, an alist of (key . value) (NIL when there is no
front matter) and the cells, the first commentary cell cut down to the text after the block (or gone, if nothing else was in it)."
  (let ((c (car cells)))
    (if (not (and c (eq (nbc-kind c) :markdown)))
        (values nil cells)
        (multiple-value-bind (meta rest) (nb-split-front-matter (nb-cell-display-text c))
          (if (null meta)
              (values nil cells)
              (multiple-value-bind (m2 rest-source) (nb-split-front-matter (nbc-source c))
                (declare (ignore m2))
                (let ((new (make-markdown-cell rest-source)))
                  (when (nbc-rendered c) (setf (nbc-rendered new) (list rest-source rest (third (nbc-rendered c)))))
                  (values meta (if (string= (string-trim '(#\Space #\Newline #\Tab) rest-source) "") (cdr cells) (cons new (cdr cells)))))))))))

(defun nb-meta (meta key &optional default)
  "The value of KEY in the front matter alist META, or DEFAULT."
  (let ((e (assoc key meta :test #'string=))) (if e (cdr e) default)))

(defun nb-meta-true-p (meta key)
  (let ((v (nb-meta meta key))) (and v (member (string-downcase v) '("true" "yes" "on" "1" "t") :test #'string=) t)))

(defun nb-byline (meta)
  "The author and date of the front matter META as one line (\"A. Researcher, 2026-12-08\"), or NIL."
  (let ((a (nb-meta meta "author")) (d (nb-meta meta "date")))
    (cond ((and a d) (format nil "~A, ~A" a d)) (a a) (d d) (t nil))))

;;; ---- figure options ---------------------------------------------------------------------------------------------

(defun %nb-int-option (cell name)
  (let ((v (nb-cell-option cell name))) (and v (let ((n (parse-integer v :junk-allowed t))) (and n (> n 0) n)))))

(defun nb-figure-options (cell)
  "The figure options of code CELL as a property list: :width and :height (pixels), :align (:left :center :right) and :cap, each
present only if the cell's fence has fig.width, fig.height, fig.align or fig.cap."
  (let ((w (%nb-int-option cell "fig.width")) (h (%nb-int-option cell "fig.height"))
        (a (nb-cell-option cell "fig.align")) (cap (nb-cell-option cell "fig.cap")) (opts nil))
    (when cap (setq opts (list* :cap (substitute #\Space #\_ cap) opts)))
    (when (and a (member (string-downcase a) '("left" "center" "right") :test #'string=))
      (setq opts (list* :align (intern (string-upcase a) :keyword) opts)))
    (when h (setq opts (list* :height h opts)))
    (when w (setq opts (list* :width w opts)))
    opts))

(defun nb-figure-size (opts natural-w natural-h)
  "The size (values width height) a picture of NATURAL-W by NATURAL-H is shown at, given figure options OPTS."
  (let ((w (getf opts :width)) (h (getf opts :height)))
    (cond ((and w h) (values w h))
          (w (values w (max 1 (round (* w natural-h) (max 1 natural-w)))))
          (h (values (max 1 (round (* h natural-w) (max 1 natural-h))) h))
          (t (values natural-w natural-h)))))

;;; ---- numbered headings and the table of contents -------------------------------------------------------------------

(defstruct (nb-heads (:conc-name nbh-) (:constructor %make-nb-heads (min-level number)) (:copier nil))
  min-level number (counters (make-list 8 :initial-element 0)) (seq 0))

(defvar *nb-heads* nil "While exporting: the state that numbers headings and gives them anchors, or NIL.")

(defun nb-heading-nodes (nodes) (remove-if-not (lambda (n) (eq (car n) :h)) nodes))

(defun nb-make-heads (nodes number)
  "A numbering state for the headings among NODES; with NUMBER the headings are numbered 1, 1.1, ..."
  (let ((levels (mapcar #'cadr (nb-heading-nodes nodes))))
    (%make-nb-heads (if levels (reduce #'min levels) 1) number)))

(defun nb-next-heading (heads level)
  "Count a heading of LEVEL: two values, its anchor (\"sec-3\") and its number (\"2.1\", or NIL when headings are not numbered)."
  (let* ((depth (max 1 (+ 1 (- level (nbh-min-level heads))))) (c (nbh-counters heads)))
    (setf (nth depth c) (+ 1 (nth depth c)))
    (loop for d from (+ depth 1) below (length c) do (setf (nth d c) 0))
    (setf (nbh-seq heads) (+ 1 (nbh-seq heads)))
    (values (format nil "sec-~D" (nbh-seq heads))
            (and (nbh-number heads)
                 (%join-strings (loop for d from 1 to depth collect (princ-to-string (nth d c))) ".")))))

(defun nb-toc-entries (nodes depth number)
  "The table of contents of NODES: a list of (level anchor number text) for the headings no deeper than DEPTH (levels counted from
the shallowest heading), in order.  Anchors and numbers are those NB-NEXT-HEADING gives, so they match the exported headings."
  (let ((heads (nb-make-heads nodes number)) (acc nil))
    (dolist (n (nb-heading-nodes nodes))
      (multiple-value-bind (id num) (nb-next-heading heads (cadr n))
        (when (<= (+ 1 (- (cadr n) (nbh-min-level heads))) depth)
          (setq acc (cons (list (cadr n) id num (inline-text (cddr n))) acc)))))
    (nreverse acc)))

(defun nb-number-heading-node (node)
  "NODE (a (:h level . inlines)) with its section number in front of the text when *NB-HEADS* numbers headings; the PDF uses this."
  (if (and *nb-heads* (eq (car node) :h))
      (multiple-value-bind (id num) (nb-next-heading *nb-heads* (cadr node))
        (declare (ignore id))
        (if num (list* :h (cadr node) (%string-concat num " ") (cddr node)) node))
      node))

(defun nb-toc-depth (meta)
  (or (let ((v (nb-meta meta "toc-depth"))) (and v (let ((n (parse-integer v :junk-allowed t))) (and n (> n 0) n)))) 3))

;;; ---- more views of a 3-D result -------------------------------------------------------------------------------------------

(defun nb-view-rotations (spec graph)
  "The rotations (rx ry rz, in degrees) of the extra views that the fig.views option SPEC asks for of the 3-D GRAPH.  SPEC is a count,
\"4\": that many views in all, the graph as it is first and then ones turned about the z axis by equal steps (so 3 more for 4); or a
list of rotations, \"0:0:90,20:0:45\", each rx:ry:rz, absolute, in addition to the graph as it is.  NIL if SPEC means nothing."
  (let ((base (or (graph-rotation graph) (list 0.0 0.0 0.0))))
    (cond ((and (> (length spec) 0) (every #'digit-char-p spec))
           (let ((n (parse-integer spec)))
             (when (and (> n 1) (<= n 36))
               (loop for i from 1 below n collect (list (first base) (second base) (+ (third base) (* i (/ 360.0 n))))))))
          (t (let ((out nil))
               (dolist (item (%split-string spec #\,))
                 (let ((nums (mapcar (lambda (p) (let ((v (ignore-errors (let ((*read-default-float-format* 'double-float)) (read-from-string p))))) (and (realp v) (float v))))
                                     (%split-string item #\:))))
                   (when (and (= (length nums) 3) (every #'identity nums)) (setq out (cons nums out)))))
               (nreverse out))))))

(defun nb-add-views (nb x)
  "If code cell wrapper X has a fig.views option and its values include 3-D graphs, add the extra views of each to the end of its result
(as pictures, like the first), so that the window, the saved file and every export show them."
  (let* ((c (nbx-cell x)) (spec (nb-cell-option c "fig.views")))
    (when spec
      (let ((graphs (remove-if-not #'graph-rotatable-p (nbx-values x))) (ob (nbx-obuf x)))
        (when graphs
          (let ((out (make-instance 'pane-stream :obuf ob)))
            (dolist (g graphs)
              (dolist (r (nb-view-rotations spec g))
                (handler-case
                    (progn (unless (= 0 (ob-current-column ob)) (terpri out))
                           (present (rotate-graph g (first r) (second r) (third r)) :stream out)
                           (terpri out))
                  (error (e) (%nb-note out "; view ~A:~A:~A: ~A" (first r) (second r) (third r) e)))))))))
    x))
