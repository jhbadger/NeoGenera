;;;; dframe-inspector-tests.lisp -- the Data Frame Inspector, driven headless through the window manager.

(in-package :cl)

(defun %dfit-open (d &key (rows 20) (cols 100))
  "A window manager with a Data Frame Inspector on D, drawn: (values wm inspector)."
  (let ((wm (make-wm rows cols)))
    (let ((*wm* wm)) (inspect d))
    (wm-draw wm)
    (values wm (wm-focus wm))))

(defun %dfit-screen (wm) (screen-text (wm-screen wm)))
(defun %dfit-has (wm text) (and (search text (%dfit-screen wm)) t))
(defun %dfit-key (wm w code &optional (mods 0)) (window-key w (make-key code mods)) (wm-draw wm))
(defun %dfit-click (wm x y &optional (button 0)) (wm-mouse wm :press x y button 0) (wm-mouse wm :release x y button 0) (wm-draw wm))
(defun %dfit-header-pos (wm w name)
  "Screen (x . y) of the column name NAME in W's header row."
  (multiple-value-bind (ix iy) (window-inner w)
    (declare (ignore ix))
    (let ((c (search name (screen-row-string (wm-screen wm) iy)))) (and c (cons c iy)))))

(deftest dframe-inspector-cell-text
  (is-equal "5.1" (%dfi-cell-text 5.1))
  (is-equal "0.0534" (%dfi-cell-text 0.0534496969061786))
  (is-equal "1429.7836" (%dfi-cell-text 1429.783612345))
  (is-equal "1.235e+8" (subseq (%dfi-cell-text 123456789.123d0) 0 8))
  (is-equal "42" (%dfi-cell-text 42))
  (is-equal '("NA" t t) (multiple-value-list (%dfi-cell-text nil)))
  (is-equal '("a b" nil nil) (multiple-value-list (%dfi-cell-text (format nil "a~%b"))))
  (is-equal "abc" (%dfi-fit "abc" 5))
  (is-equal 5 (utf8-length (%dfi-fit "abcdefgh" 5)))
  (is (search (utf8-from-codes (list #x2026)) (%dfi-fit "abcdefgh" 5))))

(deftest dframe-inspector-draws-and-moves
  (multiple-value-bind (wm w) (%dfit-open (load-dataset "iris"))
    (is (typep w 'dframe-inspector))
    (is (%dfit-has wm "Data frame: 150 rows x 5 columns"))
    (is (%dfit-has wm "Sepal.Length")) (is (%dfit-has wm "Species")) (is (%dfit-has wm "setosa"))
    (is (%dfit-has wm "row 0 (1 of 150)  Sepal.Length = 5.1"))
    (is (%dfit-has wm "mean 5.8433"))                                  ; the column summary
    (%dfit-key wm w :down) (%dfit-key wm w :right)
    (is (%dfit-has wm "row 1 (2 of 150)  Sepal.Width = 3.0"))
    (%dfit-key wm w :pgdn)
    (is (> (dfi-row w) 5)) (is (> (dfi-top w) 0))                         ; the view followed the cursor
    (%dfit-key wm w 62)                                                 ; > : the last row
    (is (%dfit-has wm "row 149 (150 of 150)")) (is (%dfit-has wm "virginica"))
    (%dfit-key wm w 60)                                                 ; < : the first row
    (is-equal 0 (dfi-row w)) (is-equal 0 (dfi-top w))
    (%dfit-key wm w :end) (is (%dfit-has wm "Species = setosa")) (is (%dfit-has wm "distinct 3"))
    (%dfit-key wm w :home) (is-equal 0 (dfi-col w))
    (%dfit-key wm w 110 +ctrl+) (is-equal 1 (dfi-row w))                ; C-n
    (%dfit-key wm w 113)                                                ; q closes
    (is (not (member w (wm-windows wm))))))

(deftest dframe-inspector-sorting
  (multiple-value-bind (wm w) (%dfit-open (load-dataset "iris"))
    (%dfit-key wm w :right) (%dfit-key wm w :right)                     ; Petal.Length
    (%dfit-key wm w 115)                                                ; s: ascending
    (is (%dfit-has wm (utf8-from-codes (list +arrow-up+))))
    (is (%dfit-has wm "row 22 (1 of 150)  Petal.Length = 1.0"))
    (%dfit-key wm w 115)                                                ; descending
    (is (%dfit-has wm "row 118 (1 of 150)  Petal.Length = 6.9"))
    (%dfit-key wm w 115)                                                ; the frame's own order
    (is (null (dfi-sort-col w))) (is (%dfit-has wm "row 0 (1 of 150)")))
  ;; missing values sort last, either way
  (multiple-value-bind (wm w) (%dfit-open (load-dataset "airquality"))
    (is (%dfit-has wm "NA"))
    (%dfit-key wm w 115) (%dfit-key wm w 62)
    (is (%dfit-has wm "(153 of 153)  Ozone = NA"))
    (%dfit-key wm w 115) (%dfit-key wm w 62)
    (is (%dfit-has wm "(153 of 153)  Ozone = NA"))
    (%dfit-key wm w 60) (is (%dfit-has wm "Ozone = 168"))
    (is (%dfit-has wm "NA 37"))))

(deftest dframe-inspector-wide-frames
  (let ((d (make-dframe (loop for j from 0 below 40 collect (format nil "column~D" j))
                        (loop for j from 0 below 40 collect (loop for i from 0 below 30 collect (* i j))))))
    (multiple-value-bind (wm w) (%dfit-open d :cols 80)
      (is (%dfit-has wm "column0")) (is (not (%dfit-has wm "column39")))
      (%dfit-key wm w :end)
      (is (%dfit-has wm "column39")) (is (not (%dfit-has wm "column0 ")))
      (is (%dfit-has wm "column39 = 0"))
      (%dfit-key wm w :down) (is (%dfit-has wm "column39 = 39"))
      (%dfit-key wm w :home) (is (%dfit-has wm "column0")) (is-equal 0 (dfi-left w)))))

(deftest dframe-inspector-mouse
  (multiple-value-bind (wm w) (%dfit-open (load-dataset "mtcars"))
    (let ((h (%dfit-header-pos wm w "mpg")))
      (%dfit-click wm (car h) (cdr h))                                  ; click a column name: sort by it
      (is-equal 1 (dfi-sort-col w))
      (is (%dfit-has wm "mpg = 10.4"))
      (%dfit-click wm (+ 2 (car h)) (+ 4 (cdr h)))                      ; click a cell: select it
      (is-equal 2 (dfi-row w)) (is-equal 1 (dfi-col w))
      (let ((row (dfi-row w)))
        (wm-mouse wm :wheel-down (+ 2 (car h)) (+ 4 (cdr h)) 0 0) (wm-draw wm)
        (is-equal 3 (dfi-top w))                                        ; the wheel scrolls the view...
        (is-equal row (dfi-row w))))                                    ; ...and leaves the cursor alone
    (is (window-hover-doc w 10 0))))

(deftest dframe-inspector-descends
  (multiple-value-bind (wm w) (%dfit-open (load-dataset "mtcars"))
    (%dfit-key wm w :right)
    (%dfit-key wm w :return)                                            ; the cell's value in the ordinary Inspector
    (is (typep (wm-focus wm) 'inspector-window))
    (is-equal 21.0 (rw-subject (wm-focus wm)))
    (wm-raise wm w) (%dfit-key wm w 99)                                 ; c: the whole column
    (is (vectorp (rw-subject (wm-focus wm))))
    (is-equal 32 (length (rw-subject (wm-focus wm))))))

(deftest dframe-inspector-opening
  ;; a data frame printed in the Listener opens as a table when clicked
  (let* ((wm (make-wm 30 100)) (lw (make-instance 'listener-window :title "Listener")))
    (let ((*wm* wm))
      (wm-add-window wm lw) (wm-tile wm :horizontal) (wm-draw wm)
      (wm-feed wm "(load-dataset \"toothgrowth\")") (wm-feed wm (string (code-char 13))) (wm-draw wm)
      (let ((pos (screen-find-text (wm-screen wm) "#<DFRAME")))
        (is pos)
        (when pos (%dfit-click wm (+ 2 (cdr pos)) (car pos))))
      (is (typep (wm-focus wm) 'dframe-inspector))
      (is (%dfit-has wm "Data frame: 60 rows x 3 columns"))))
  ;; open-inspector on a data frame, and empty frames
  (let ((wm (make-wm 20 80)))
    (is (typep (open-inspector wm (load-dataset "iris")) 'dframe-inspector)))
  (multiple-value-bind (wm w) (%dfit-open (make-dframe '("a" "b") (list #() #())))
    (is (%dfit-has wm "(no rows)")) (%dfit-key wm w :down) (%dfit-key wm w 115) (is (%dfit-has wm "(no rows)")) (is w))
  (multiple-value-bind (wm w) (%dfit-open (make-dframe nil nil))
    (is (%dfit-has wm "no columns")) (%dfit-key wm w :right) (is w))
  (is (handler-case (progn (inspect-dframe 42) nil) (error () t))))
