;;;; 16-nb-workflow.lisp -- working with the cells of a notebook: running some of them, and splitting, merging and copying them.
;;;;
;;;;   C-c C-v   run this cell and every cell below it          C-c C-u   run every cell above this one
;;;;   C-c C-x   run the cells whose results are out of date: never run (or only read from the file), failed, stale because an
;;;;             earlier cell changed, or edited since they ran -- in order, stopping at the first error
;;;;   C-c -     split the cell at the cursor into two          C-c =     join this cell and the next (same kind and language)
;;;;   C-c +     put a copy of this cell below it               C-g       while a cell runs: stop it ("Interrupted")
;;;;
;;;; A run in this way goes on in the notebook's package as it is (C-c C-r starts again in a fresh one).  Each code cell's header shows
;;;; how long it took.  The commands are the defnbcmd forms below; NB-RUN-CELLS is the function behind the first three.

(in-package :cl)

(defun %nb-runnable-cell-p (x)
  "True if cell wrapper X is a code cell that can be run (it has an evaluator and no eval=false)."
  (let ((c (nbx-cell x))) (and (eq (nbc-kind c) :code) (%nb-runnable-p (nbc-lang c)) (nb-cell-eval-p c))))

(defun %nb-out-of-date-p (x)
  "True if the result of cell wrapper X cannot be trusted: it was never run in this session, it failed, an earlier cell it may depend on
changed, or its text is not what was run."
  (and (%nb-runnable-cell-p x)
       (progn (nb-sync x) t)
       (or (member (nbx-state x) '(nil :stale :saved :error))
           (not (equal (nbx-ran-source x) (nbc-source (nbx-cell x)))))))

(defun nb-run-cells (nb from to &key (when #'%nb-runnable-cell-p) (what "Ran"))
  "Run the code cells of notebook window NB from index FROM up to (not including) TO, in order, for which the function WHEN is true when
the run reaches them; stop at the first error.  Returns the number of cells run.  The inline expressions of the commentary are worked
out afterwards."
  (let ((ran 0) (failed nil))
    (let ((*nb-defer-inline* t) (gg::*gg-default-size* nil))
      (loop for i from from below (min to (length (nb-cells nb)))
            do (let ((x (nth i (nb-cells nb))))
                 (when (and x (funcall when x))
                   (let ((state (nb-run-cell nb i)))
                     (setq ran (+ ran 1))
                     (when (eq state :error) (nb-select nb i) (setq failed i) (return)))))))
    (nb-update-inline nb)
    (if failed
        (%nb-message nb "Stopped at an error in cell ~D after running ~D cell~:P" (+ failed 1) ran)
        (%nb-message nb "~A ~D cell~:P" what ran))
    ran))

(defnbcmd nb-run-below (nb) (nb-run-cells nb (nb-active nb) (length (nb-cells nb)) :what "Ran from here to the end:"))
(defnbcmd nb-run-above (nb) (nb-run-cells nb 0 (nb-active nb) :what "Ran the cells above:"))
(defnbcmd nb-run-out-of-date (nb)
  (let ((n (nb-run-cells nb 0 (length (nb-cells nb)) :when #'%nb-out-of-date-p :what "Brought up to date:")))
    (when (= n 0) (%nb-message nb "Every result is up to date"))))

;;; ---- split, join, copy ----------------------------------------------------------------------------------------------------

(defun %nb-like (cell source &key (keep-name t))
  "A new cell of the same kind, language and attributes as CELL holding SOURCE (without CELL's name unless KEEP-NAME)."
  (let ((new (if (eq (nbc-kind cell) :markdown) (make-markdown-cell source) (make-code-cell source (nbc-lang cell)))))
    (setf (nbc-attrs new) (nbc-attrs cell))
    (unless keep-name (nb-set-cell-name new nil))
    new))

(defun %nb-replace-cells (nb n count new-cells)
  "Replace COUNT cells of notebook window NB from index N by NEW-CELLS (cells, not yet wrapped)."
  (let ((dir (and (nb-path nb) (path-directory (nb-path nb)))))
    (setf (nb-cells nb) (append (subseq (nb-cells nb) 0 n) (mapcar (lambda (c) (%nb-wrap-cell c dir)) new-cells) (nthcdr (+ n count) (nb-cells nb)))
          (nb-dirty nb) t)))

(defun nb-split-cell-at (nb n offset)
  "Split cell N of notebook window NB at character OFFSET of its text.  The cell's name stays with the first part.  Returns true if
the cell was split (it is not when one part would be empty)."
  (let* ((x (nth n (nb-cells nb))) (c (nbx-cell x)))
    (nb-sync x)
    (let* ((text (nbc-source c)) (off (max 0 (min offset (length text))))
           (first (string-right-trim '(#\Space #\Tab #\Newline) (subseq text 0 off)))
           (second (string-left-trim '(#\Newline) (subseq text off))))
      (if (or (string= (string-trim '(#\Space #\Tab #\Newline) first) "") (string= (string-trim '(#\Space #\Tab #\Newline) second) ""))
          nil
          (progn (%nb-replace-cells nb n 1 (list (%nb-like c first) (%nb-like c second :keep-name nil)))
                 (nb-select nb (+ n 1))
                 t)))))

(defnbcmd nb-split-cell (nb)
  (let* ((x (nb-active-cell nb)) (off (point-offset (nbx-buffer x))))
    (if (nb-split-cell-at nb (nb-active nb) off)
        (%nb-message nb "Cell split (C-c = joins them again)")
        (%nb-message nb "Put the cursor inside the cell, with text on both sides, to split it"))))

(defun nb-join-cells (nb n)
  "Join cell N of notebook window NB and the cell after it into one, separated by a blank line, when they are of the same kind and
language.  The name and attributes of the first stay; results are dropped.  Returns true if they were joined."
  (let ((a (nth n (nb-cells nb))) (b (nth (+ n 1) (nb-cells nb))))
    (when (and a b)
      (nb-sync a) (nb-sync b)
      (let ((ca (nbx-cell a)) (cb (nbx-cell b)))
        (when (and (eq (nbc-kind ca) (nbc-kind cb)) (or (eq (nbc-kind ca) :markdown) (string= (nbc-lang ca) (nbc-lang cb))))
          (%nb-replace-cells nb n 2 (list (%nb-like ca (format nil "~A~%~%~A" (string-right-trim '(#\Newline) (nbc-source ca)) (nbc-source cb)))))
          (nb-select nb n)
          t)))))

(defnbcmd nb-join-with-next (nb)
  (cond ((>= (+ 1 (nb-active nb)) (length (nb-cells nb))) (%nb-message nb "This is the last cell"))
        ((nb-join-cells nb (nb-active nb)) (%nb-message nb "Cells joined (C-c - splits them again)"))
        (t (%nb-message nb "Only two cells of the same kind and language can be joined"))))

(defnbcmd nb-duplicate-cell (nb)
  (let* ((n (nb-active nb)) (x (nb-active-cell nb)))
    (nb-sync x)
    (%nb-replace-cells nb (+ n 1) 0 (list (%nb-like (nbx-cell x) (nbc-source (nbx-cell x)) :keep-name nil)))
    (nb-select nb (+ n 1))
    (%nb-message nb "Copied (the copy has no name and no result)")))

(define-key *notebook-map* "C-c C-v" 'nb-run-below)
(define-key *notebook-map* "C-c C-u" 'nb-run-above)
(define-key *notebook-map* "C-c C-x" 'nb-run-out-of-date)
(define-key *notebook-map* "C-c -" 'nb-split-cell)
(define-key *notebook-map* "C-c =" 'nb-join-with-next)
(define-key *notebook-map* "C-c +" 'nb-duplicate-cell)
