;;;; format-tables-tests.lisp -- FORMATTING-TABLE, FORMATTING-ITEM-LIST and the other formatted-output macros.

(in-package :cl)

(defun ft-text (thunk) (with-output-to-string (s) (funcall thunk s)))

(defun ft-ob-lines (ob)
  (mapcar (lambda (ol) (apply #'concatenate 'string (mapcar #'seg-text (reverse (oline-rsegs ol))))) (reverse (ob-rlines ob))))

(defun ft-pane (thunk)
  "Run THUNK with a pane stream; returns the text (lines joined by newlines) and the output buffer."
  (let* ((ob (make-obuf)) (ps (make-instance 'pane-stream :obuf ob)))
    (funcall thunk ps)
    (values (format nil "~{~A~^~%~}" (ft-ob-lines ob)) ob)))

(defun ft-segs (ob)
  (let ((r nil))
    (dolist (ol (reverse (ob-rlines ob)))
      (dolist (sg (reverse (oline-rsegs ol))) (push (list (seg-text sg) (seg-style sg) (and (seg-pres sg) (pres-object (seg-pres sg)))) r)))
    (nreverse r)))

(defun ft-squares (s)
  (formatting-table (s)
    (formatting-column-headings (s)
      (formatting-cell (s) (princ "N" s)) (formatting-cell (s) (princ "Square" s)))
    (dotimes (i 3)
      (formatting-row (s)
        (formatting-cell (s :align :center) (princ (+ i 1) s))
        (formatting-cell (s :align :right) (princ (* (+ i 1) (+ i 1)) s))))))

(defun ft-lines (text) (let ((r nil) (start 0)) (loop (let ((nl (position #\Newline text :start start))) (push (subseq text start (or nl (length text))) r) (if nl (setq start (+ nl 1)) (return)))) (nreverse r)))

(deftest tables-rows-headings-alignment
  (is-equal (format nil "N Square~%1      1~%2      4~%3      9~%") (ft-text #'ft-squares))
  ;; the same on a window pane
  (is-equal (format nil "N Square~%1      1~%2      4~%3      9~%") (ft-pane #'ft-squares))
  ;; alignment inside a column
  (is-equal (format nil "aaaa~% b~%   c~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-row (s) (formatting-cell (s) (princ "aaaa" s)))
                                   (formatting-row (s) (formatting-cell (s :align :center) (princ "b" s)))
                                   (formatting-row (s) (formatting-cell (s :align-x :right) (princ "c" s)))))))
  ;; :min-width
  (is-equal (format nil "ab    c~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-row (s) (formatting-cell (s :min-width 5) (princ "ab" s)) (formatting-cell (s) (princ "c" s))))))))

(deftest tables-columns-and-sequences
  ;; column-oriented: each FORMATTING-COLUMN is a column
  (is-equal (format nil "1 1~%2 4~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-column (s) (format-cell 1 #'princ :stream s) (format-cell 2 #'princ :stream s))
                                   (formatting-column (s) (format-cell 1 #'princ :stream s) (format-cell 4 #'princ :stream s))))))
  ;; a short column leaves an empty cell
  (is-equal (format nil "a b~%c~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-column (s) (format-cell "a" #'princ :stream s) (format-cell "c" #'princ :stream s))
                                   (formatting-column (s) (format-cell "b" #'princ :stream s))))))
  (is-equal (format nil "1 1~%2 4~%3 9~%")
            (ft-text (lambda (s) (format-sequence-as-table-rows
                                  '(1 2 3)
                                  (lambda (e st) (formatting-cell (st) (princ e st)) (formatting-cell (st :align :right) (princ (* e e) st)))
                                  :stream s))))
  (signals-error (ft-text (lambda (s) (formatting-table (s) (formatting-row (s) nil) (formatting-column (s) nil)))))
  (signals-error (formatting-row () nil))
  (signals-error (ft-text (lambda (s) (formatting-table (s) (formatting-cell (s) (princ "x" s))))))
  ;; a cell outside any table just runs its body
  (is-equal "hi" (with-output-to-string (s) (formatting-cell (s) (princ "hi" s)))))

(defun ft-tbl (o)
  (ft-text (lambda (s)
             (formatting-table (s :equalize-column-widths (getf o :equalize-column-widths)
                                  :inter-column-spacing (getf o :inter-column-spacing)
                                  :inter-row-spacing (getf o :inter-row-spacing)
                                  :extend-width (getf o :extend-width))
               (formatting-row (s) (formatting-cell (s) (princ "a" s)) (formatting-cell (s) (princ "bbb" s)))
               (formatting-row (s) (formatting-cell (s) (princ "cc" s)) (formatting-cell (s) (princ "d" s)))))))

(deftest tables-options
  (is-equal (format nil "a  bbb~%cc d~%") (ft-tbl '()))
  (is-equal (format nil "a   bbb~%cc  d~%") (ft-tbl '(:equalize-column-widths t)))
  (is-equal (format nil "a     bbb~%cc    d~%") (ft-tbl '(:inter-column-spacing 4)))
  (is-equal (format nil "a  bbb~%~%cc d~%") (ft-tbl '(:inter-row-spacing 1)))
  (is-equal (format nil "a   bbb~%cc  d~%") (ft-tbl '(:inter-column-spacing "  ")))
  (is-equal (format nil "a  bbb~%cc d~%") (ft-tbl '(:inter-column-spacing (1 :character))))
  (is-equal (format nil "a     bbb~%cc    d~%") (ft-tbl '(:inter-column-spacing (40 :pixel))))
  ;; extend-width: a number is pixels, ten to a character
  (is-equal 20 (length (first (ft-lines (ft-tbl '(:extend-width 200))))))
  ;; vertical alignment of a taller cell's neighbours
  (is-equal (format nil "p x~%q~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-row (s)
                                     (formatting-cell (s) (format s "p~%q"))
                                     (formatting-cell (s :align-y :top) (princ "x" s)))))))
  (is-equal (format nil "p~%q x~%")
            (ft-text (lambda (s) (formatting-table (s)
                                   (formatting-row (s)
                                     (formatting-cell (s) (format s "p~%q"))
                                     (formatting-cell (s :align-y :bottom) (princ "x" s))))))))

(defun ft-multi (width)
  (ft-text (lambda (s)
             (formatting-table (s :multiple-columns t :max-width width)
               (dolist (name '("x1" "x2" "x3" "x4"))
                 (formatting-row (s) (formatting-cell (s) (princ name s))))))))

(deftest tables-multiple-columns-option
  (is-equal (format nil "x1 x2 x3 x4~%") (ft-multi 800))      ; 800 pixels = 80 characters: everything fits on one row of groups
  (is-equal (format nil "x1 x3~%x2 x4~%") (ft-multi 8))       ; under 10 is characters; filled column by column
  (is-equal (format nil "x1~%x2~%x3~%x4~%") (ft-multi 3)))

(deftest tables-nested
  (is-equal (format nil "a b X~%c d~%")
            (ft-text (lambda (s)
                       (formatting-table (s)
                         (formatting-row (s)
                           (formatting-cell (s)
                             (formatting-table ()
                               (formatting-row () (formatting-cell () (princ "a")) (formatting-cell () (princ "b")))
                               (formatting-row () (formatting-cell () (princ "c")) (formatting-cell () (princ "d")))))
                           (formatting-cell (s) (princ "X")))))))
  ;; an item list inside a table cell
  (is-equal (format nil "1  2 Z~%")
            (ft-text (lambda (s)
                       (formatting-table (s)
                         (formatting-row (s)
                           (formatting-cell (s) (formatting-item-list (t :n-rows 1) (dotimes (i 2) (formatting-cell () (princ (+ i 1))))))
                           (formatting-cell (s) (princ "Z"))))))))

(deftest tables-keep-presentations-and-styles
  (multiple-value-bind (text ob)
      (ft-pane (lambda (s)
                 (formatting-table (s)
                   (formatting-row (s)
                     (formatting-cell (s) (present 'foo :stream s))
                     (formatting-cell (s) (with-style (s :bold) (princ "bar" s)))))))
    (is-equal (format nil "FOO bar~%") text)
    (let ((segs (ft-segs ob)))
      (is (find-if (lambda (g) (and (equal (first g) "FOO") (eq (third g) 'foo))) segs))      ; still mouse-sensitive
      (is (find-if (lambda (g) (and (equal (first g) "bar") (eq (second g) :bold))) segs))))
  ;; a style set around a cell applies to it
  (multiple-value-bind (text ob)
      (ft-pane (lambda (s)
                 (formatting-table (s)
                   (formatting-column-headings (s)
                     (with-character-face (:bold s) (formatting-cell (s) (princ "H" s)))
                     (with-underlining (s) (formatting-cell (s) (princ "U" s)))))))
    (is-equal (format nil "H U~%") text)
    (let ((segs (ft-segs ob)))
      (is (find-if (lambda (g) (and (equal (first g) "H") (eq (second g) :bold))) segs))
      (is (find-if (lambda (g) (and (equal (first g) "U") (eq (second g) :em))) segs))))
  ;; on a plain stream the style macros just run their bodies
  (is-equal "plain" (with-output-to-string (s) (with-character-face (:italic s) (with-underlining (s) (princ "plain" s)))))
  (is-equal "x" (with-output-to-string (s) (with-character-style ('(nil :bold :large) s :bind-line-height t) (princ "x" s))))
  (is-equal "y" (with-output-to-string (s) (with-character-family (:fix s) (with-character-size (:large s) (princ "y" s))))))

(defun ft-items (o list)
  (ft-text (lambda (s)
             (formatting-item-list (s :n-columns (getf o :n-columns) :n-rows (getf o :n-rows) :row-wise (getf o :row-wise t)
                                      :inter-column-spacing (getf o :inter-column-spacing))
               (dolist (x list) (formatting-cell (s) (princ x s)))))))

(deftest item-lists
  (let ((l '("a" "b" "c" "d" "e" "f" "g")))
    (is-equal (format nil "a  b  c~%d  e  f~%g~%") (ft-items '(:n-columns 3) l))
    (is-equal (format nil "a  d  g~%b  e~%c  f~%") (ft-items '(:n-columns 3 :row-wise nil) l))
    (is-equal (format nil "a  b  c  d~%e  f  g~%") (ft-items '(:n-rows 2) l))
    (is-equal (format nil "a  b~%") (ft-items '(:n-columns 2 :inter-column-spacing ", ") '("a" "b")))   ; a string is the width of the gap
    (is-equal "" (ft-items '(:n-columns 3) '())))
  ;; as many columns as fit
  (let ((text (ft-text (lambda (s) (formatting-item-list (s :max-width 200)
                                     (dotimes (i 10) (formatting-cell (s) (princ "aaaa" s))))))))
    (is-equal 4 (length (remove "" (ft-lines text) :test #'string=)))
    (is-equal "aaaa  aaaa  aaaa" (first (ft-lines text))))
  ;; the function interface: columnwise by default, with an indentation of 2
  (is-equal (format nil "  1  4~%  2  5~%  3  6~%") (ft-text (lambda (s) (format-item-list '(1 2 3 4 5 6) :stream s :n-columns 2))))
  (is-equal (format nil "1  2~%3  4~%") (ft-text (lambda (s) (format-item-list '(1 2 3 4) :stream s :n-columns 2 :order-columnwise nil :additional-indentation 0))))
  (is-equal (format nil "A~%B~%") (ft-text (lambda (s) (format-item-list '(a b) :stream s :n-columns 1 :additional-indentation 0 :presentation-type 'symbol))))
  (is-equal (format nil "2~%3~%") (ft-text (lambda (s) (format-item-list '((1 . 2) (1 . 3)) :stream s :n-columns 1 :additional-indentation 0 :key #'cdr))))
  (is-equal (format nil "<1>~%") (ft-text (lambda (s) (format-item-list '(1) :stream s :additional-indentation 0 :printer (lambda (x st) (format st "<~D>" x))))))
  ;; the last newline can be left out
  (is-equal "1  2" (ft-text (lambda (s) (format-item-list '(1 2) :stream s :n-rows 1 :additional-indentation 0 :return-at-end nil)))))

(deftest multiple-columns-macro
  (is-equal (format nil "0  3~%1  4~%2~%")
            (ft-text (lambda (s) (formatting-multiple-columns (s :number-of-columns 2) (dotimes (i 5) (format s "~D~%" i))))))
  (let* ((text (ft-text (lambda (s) (formatting-multiple-columns (s) (dotimes (i 80) (format s "~D~%" i))))))
         (lines (remove "" (ft-lines text) :test #'string=)))
    (is (< (length lines) 80))                      ; it used several columns
    (is-equal 80 (length (let ((words nil) (start 0))
                           (dolist (l lines) (setq start 0)
                             (loop (let ((p (position #\Space l :start start)))
                                     (let ((w (subseq l start (or p (length l)))))
                                       (when (plusp (length w)) (push w words)))
                                     (if p (setq start (+ p 1)) (return)))))
                           words)))
    (is-equal "0" (subseq (first lines) 0 1))
    (is-equal 1 (parse-integer (subseq (second lines) 0 1)))))

(defun ft-list (o n)
  (ft-text (lambda (s)
             (formatting-textual-list (s :separator (getf o :separator ", ") :conjunction (getf o :conjunction)
                                         :finally (getf o :finally) :if-two (getf o :if-two)
                                         :before (getf o :before) :after (getf o :after))
               (dotimes (i n) (formatting-textual-list-element (s) (format s "Number ~D" (+ i 1))))))))

(deftest textual-lists
  (is-equal "Number 1, Number 2, Number 3, and Number 4" (ft-list '(:conjunction "and") 4))
  (is-equal "Number 1 and Number 2" (ft-list '(:conjunction "and") 2))
  (is-equal "Number 1, Number 2, Number 3" (ft-list '() 3))
  (is-equal "Number 1, Number 2 & Number 3" (ft-list '(:finally " & ") 3))
  (is-equal "Number 1 or Number 2" (ft-list '(:if-two " or ") 2))
  (is-equal "Number 1; Number 2; Number 3" (ft-list '(:separator "; ") 3))
  (is-equal "[Number 1]" (ft-list '(:before "[" :after "]") 1))
  (is-equal "" (ft-list '() 0))
  ;; elements keep their presentations on a pane
  (multiple-value-bind (text ob)
      (ft-pane (lambda (s) (formatting-textual-list (s) (dolist (x '(a b)) (formatting-textual-list-element (s) (present x :stream s))))))
    (is-equal "A, B" text)
    (is (find-if (lambda (g) (and (equal (first g) "B") (eq (third g) 'b))) (ft-segs ob)))))

(deftest borders-indenting-filling-abbreviating
  (let* ((text (ft-text (lambda (s) (surrounding-output-with-border (s) (princ "ab" s)))))
         (lines (ft-lines text)))
    (is-equal 3 (length lines))
    (dolist (l lines) (is-equal 6 (utf8-length l)))
    (is (search "ab" (second lines))))
  (let ((lines (ft-lines (ft-text (lambda (s) (surrounding-output-with-border (s :shape :oval :thickness 2) (format s "one~%three")))))))
    (is-equal 4 (length lines))
    (dolist (l lines) (is-equal 9 (utf8-length l))))
  (let ((lines (ft-lines (ft-text (lambda (s) (surrounding-output-with-border (s :shape :underline) (princ "ab" s)))))))
    (is-equal 2 (length lines)) (is-equal "ab" (first lines)) (is-equal 2 (utf8-length (second lines))))
  (let ((lines (ft-lines (ft-text (lambda (s) (surrounding-output-with-border (s :shape :drop-shadow) (princ "ab" s)))))))
    (is-equal 4 (length lines)))
  ;; the box is placed where the cursor is
  (let ((lines (ft-lines (ft-text (lambda (s) (princ "xx" s) (surrounding-output-with-border (s) (princ "q" s)))))))
    (is-equal 3 (length lines))
    (is (not (search " " (subseq (first lines) 0 2))))
    (is-equal "  " (subseq (second lines) 0 2)))
  ;; and the box is a presentation-preserving container
  (multiple-value-bind (text ob) (ft-pane (lambda (s) (surrounding-output-with-border (s) (present 'zed :stream s))))
    (declare (ignore text))
    (is (find-if (lambda (g) (and (equal (first g) "ZED") (eq (third g) 'zed))) (ft-segs ob))))
  (is-equal (format nil "    one~%    two") (ft-text (lambda (s) (indenting-output (s 4) (format s "one~%two")))))
  (is-equal (format nil "..one~%..two") (ft-text (lambda (s) (indenting-output (s "..") (format s "one~%two")))))
  (is-equal (format nil "xone~%    two") (ft-text (lambda (s) (princ "x" s) (indenting-output (s 4) (format s "one~%two")))))
  (is-equal (format nil "aaa bbb~%ccc ddd~%eee") (ft-text (lambda (s) (filling-output (s :fill-column 10) (princ "aaa bbb ccc ddd eee" s)))))
  (is-equal (format nil "aaa~%> bbb~%> ccc") (ft-text (lambda (s) (filling-output (s :fill-column 5 :prefix "> ") (princ "aaa bbb ccc" s)))))
  (is-equal (format nil "one two~%three") (ft-text (lambda (s) (filling-output (s :fill-column 40) (format s "one two~%three")))))
  (is-equal (format nil "abcdefghij~%short") (ft-text (lambda (s) (abbreviating-output (s :width 10) (format s "abcdefghijklmnop~%short")))))
  (is-equal (format nil "abcdefg...~%short~%...")
            (ft-text (lambda (s) (abbreviating-output (s :width 10 :height 2 :show-abbreviation t) (format s "abcdefghijklmnop~%short~%third")))))
  (is-equal (format nil "a~%b") (ft-text (lambda (s) (abbreviating-output (s :height 2) (format s "a~%b~%c~%d"))))))

(deftest tables-in-the-window-listener
  ;; typed at a window Listener, a table is laid out in the pane and its objects stay clickable
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 40 100)
      (run-script wm (script-lines "(formatting-table () (formatting-row () (formatting-cell () (present 'zzz)) (formatting-cell (nil :align :right) (princ \"right\"))))"
                                   "(formatting-item-list (t :n-columns 2) (dolist (x '(1 2 3)) (formatting-cell () (present x))))"))
      (is (pane-has lw "ZZZ right"))
      (is (pane-has lw "1  2"))
      (is (find-if (lambda (g) (and (equal (first g) "ZZZ") (eq (third g) 'zzz))) (ft-segs (lw-obuf lw)))))))

;;; ---- a block that mixes Lisp and Listener commands (a manual example clicked into the Listener) ----

(deftest listener-input-segments
  (is-equal '((:lisp . "(defun a ()
  1)") (:command . ":cmd x y") (:lisp . "(a)"))
            (%input-segments (format nil "(defun a ()~%  1)~%:cmd x y~%(a)")))
  (is-equal '((:lisp . "(a)") (:command . ",c-stuff")) (%input-segments (format nil "(a)~%,c-stuff")))
  (is-equal '((:lisp . "(a)")) (%input-segments (format nil "(a)~%~%")))
  ;; a colon inside an open form is not a command
  (is-equal '((:lisp . "(list 1
:two)")) (%input-segments (format nil "(list 1~%:two)")))
  (is-equal '((:lisp . "(f \"a
:b\")")) (%input-segments (format nil "(f \"a~%:b\")"))))

(deftest listener-mixed-lisp-and-commands
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 50 110)
      (setf (lw-input lw) (format nil "(defun mixedtest () 42)~%:describe output field calls~%(mixedtest)"))
      (run-script wm (at (lambda () (%submit lw))))
      (is (pane-has lw "Calls: How many times"))        ; the command line ran as a command
      (is (pane-has lw "=> 42"))                         ; and the Lisp after it ran too
      ;; an error stops the rest
      (setf (lw-input lw) (format nil "(car 5)~%:describe output field exclusive-time"))
      (run-script wm (at (lambda () (%submit lw))))
      (is (not (pane-has lw "Exclusive Time:"))))))
