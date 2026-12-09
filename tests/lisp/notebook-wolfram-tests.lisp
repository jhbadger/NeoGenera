;;;; notebook-wolfram-tests.lisp -- Wolfram cells in notebooks: statements, a session for each notebook, values passed between languages.
;;;; Uses %nbw-open (notebook-window-tests.lisp).

(in-package :cl)

(defun %nbwl-fence (code &optional (attrs "")) (format nil "```wolfram~A~%~A~%```" (if (string= attrs "") "" (format nil " ~A" attrs)) code))
(defun %nbwl-out (nb n) (%nb-obuf-text (nbx-obuf (nth n (nb-cells nb)))))
(defun %nbwl-doc (&rest fences) (join-lines (let ((acc nil)) (dolist (f fences) (setq acc (append acc (list f ""))))  acc)))

(deftest wolfram-statements
  (is-equal '("a = 1" "a + 1") (wl-statements (format nil "a = 1~%a + 1")))
  (is-equal 1 (length (wl-statements (format nil "Integrate[x^2,~%  x]"))))                           ; the first line alone is not a statement
  (is-equal (format nil "Integrate[x^2,~%  x]") (car (wl-statements (format nil "Integrate[x^2,~%  x]"))))
  (is-equal 1 (length (wl-statements (format nil "1 +~%2"))))                                          ; a trailing operator goes on
  (is-equal 2 (length (wl-statements (format nil "x~%+ y"))))                                          ; as in Wolfram: x, then +y
  (is-equal 1 (length (wl-statements (format nil "{1,~%2,~%3}"))))
  (is-equal 3 (length (wl-statements (format nil "a~%~%(* a comment *)~%b~%c"))))                      ; blank lines and comment lines are dropped
  (is-equal '("a; b") (wl-statements "a; b"))
  (is-equal nil (wl-statements ""))
  (is-equal nil (wl-statements (format nil "~%  ~%")))
  ;; a statement with an error is kept, so that running it reports the error; an unfinished one at the end too
  (is (member "x )" (wl-statements (format nil "x )~%y")) :test #'string=))
  (is-equal '("Sin[") (wl-statements "Sin["))
  (is-equal :incomplete (%wl-parse-state "Sin["))
  (is-equal :ok (%wl-parse-state "Sin[x]"))
  (is-equal :error (%wl-parse-state "x )"))
  (is-equal :blank (%wl-parse-state "  (* nothing *)  "))
  (is (typep (handler-case (wl-form "Sin[") (error (e) e)) 'wl-incomplete))
  (is (not (typep (handler-case (wl-form "x )") (error (e) e)) 'wl-incomplete)))
  (is (typep (handler-case (wl-form "x )") (error (e) e)) 'wl-syntax-error)))

(deftest notebook-wolfram-cells
  (multiple-value-bind (wm nb) (%nbw-open (%nbwl-doc (%nbwl-fence "Integrate[x^2, x]")))
    (declare (ignore wm))
    (let ((x (car (nb-cells nb))))
      (is-equal "wolfram" (nbc-lang (nbx-cell x)))
      (is-equal :ok (nb-run-cell nb 0))
      (is (search "=> x^3/3" (%nbwl-out nb 0)))
      (is-equal "x^3/3" (wl-format (car (nbx-values x))))))
  ;; several statements: the last value is shown; a line that does not complete an expression goes on
  (multiple-value-bind (wm nb) (%nbw-open (%nbwl-doc (%nbwl-fence (format nil "f[x_] := x^2~%a = f[3]~%a * 10"))
                                                       (%nbwl-fence (format nil "Integrate[x^2,~%  x]"))
                                                       (%nbwl-fence (format nil "1 +~%  2"))))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0)) (is (search "=> 90" (%nbwl-out nb 0)))
    (is (not (search "=> 9" (let ((o (%nbwl-out nb 0))) (subseq o 0 (search "=> 90" o))))))                       ; only the last statement's value
    (is-equal :ok (nb-run-cell nb 1)) (is (search "=> x^3/3" (%nbwl-out nb 1)))
    (is-equal :ok (nb-run-cell nb 2)) (is (search "=> 3" (%nbwl-out nb 2)))))

(deftest notebook-wolfram-session
  (multiple-value-bind (wm nb) (%nbw-open (%nbwl-doc (%nbwl-fence "sq[x_] := x^2; base = 7")
                                                       (%nbwl-fence "sq[5] + base")
                                                       (%nbwl-fence "Table[sq[i], {i, 4}]")))
    (declare (ignore wm))
    (nb-run-cell nb 0)
    (is-equal :ok (nb-run-cell nb 1)) (is (search "=> 32" (%nbwl-out nb 1)))                                       ; definitions of one cell are there for the next
    (is-equal :ok (nb-run-cell nb 2)) (is (search "=> {1, 4, 9, 16}" (%nbwl-out nb 2)))
    ;; a ; at the end: no value is shown
    (nb-set-cells nb (parse-notebook (%nbwl-fence "q = 5;")))
    (is-equal :ok (nb-run-cell nb 0))
    (is (not (search "=>" (%nbwl-out nb 0))))
    ;; two notebooks do not share a session
    (let ((wm2 (make-wm 24 90)))
      (let ((nb2 (open-notebook wm2 nil)))
        (nb-set-cells nb2 (parse-notebook (%nbwl-fence "q")))
        (nb-run-cell nb2 0)
        (is (search "=> q" (%nbwl-out nb2 0)))))                                                                  ; q is not defined there
    ;; running every cell starts from nothing
    (nb-set-cells nb (parse-notebook (%nbwl-doc (%nbwl-fence "w = 3") (%nbwl-fence "w + 1"))))
    (nb-run-cell nb 0)
    (nb-run-all nb)
    (is (search "=> 4" (%nbwl-out nb 1)))
    (nb-set-cells nb (parse-notebook (%nbwl-doc (%nbwl-fence "w + 1"))))
    (nb-run-all nb)
    (is (search "=> 1 + w" (%nbwl-out nb 0)))))                                                                   ; w was forgotten by the run

(deftest notebook-wolfram-errors
  (multiple-value-bind (wm nb) (%nbw-open (%nbwl-doc (%nbwl-fence "Integrate[x]") (%nbwl-fence "Sin[") (%nbwl-fence "x_ + 1")
                                                       (%nbwl-fence "1 + 1")))
    (declare (ignore wm))
    (is-equal :error (nb-run-cell nb 0)) (is (search "Integrate takes" (%nbwl-out nb 0)))
    (is-equal :error (nb-run-cell nb 1)) (is (search "Wolfram syntax" (%nbwl-out nb 1)))
    (is-equal :error (nb-run-cell nb 2)) (is (search "can only stand" (%nbwl-out nb 2)))
    ;; and the notebook goes on
    (is-equal :ok (nb-run-cell nb 3)) (is (search "=> 2" (%nbwl-out nb 3)))
    ;; run all stops at the first error
    (nb-run-all nb)
    (is (search "Stopped at an error in cell 1" (ed-message (nb-ned nb))))))

(deftest notebook-wolfram-and-lisp-share-values
  (multiple-value-bind (wm nb) (%nbw-open (%nbwl-doc "```lisp name=answer" "(+ 20 22)" "```"
                                                       (%nbwl-fence "CellValue[\"answer\"] + 1")
                                                       (%nbwl-fence "Integrate[x, x]" "name=wint")
                                                       "```lisp" "(cell-value :wint)" "```"))
    (declare (ignore wm))
    (nb-run-all nb)
    (is (search "=> 43" (%nbwl-out nb 1)))                                                                        ; a Lisp cell's value in Wolfram
    (is (search "1/2" (%nbwl-out nb 3)))                                                                          ; a Wolfram cell's value, a Lisp expression, in Lisp
    (is (search "(* 1/2" (%nbwl-out nb 3)))
    (is (search "built-in" (progn (nb-set-cells nb (parse-notebook (%nbwl-fence "CellValue = 1"))) (nb-run-cell nb 0) (%nbwl-out nb 0))))
    (is (search "CellValue is for cells" (handler-case (wl "CellValue[1]") (error (e) (princ-to-string e)))))))

(deftest notebook-wolfram-in-files-and-exports
  (is (member "wolfram" *notebook-languages* :test #'string=))
  (is-equal ".wl" (notebook-file-type "wolfram"))
  (let* ((text (%nbwl-doc "# Calculus" (%nbwl-fence "Integrate[x^2, x]") "Some words." (%nbwl-fence "f[x_] := x^2")))
         (cells (parse-notebook text)))
    (is-equal '(:markdown :code :markdown :code) (mapcar #'nbc-kind cells))
    (is-equal "wolfram" (nbc-lang (second cells)))
    (is-equal (notebook-string cells) (notebook-string (parse-notebook (notebook-string cells))))
    (let ((tangled (tangle-notebook cells :language "wolfram" :title "Calculus")))
      (is (search "Integrate[x^2, x]" tangled)) (is (search "f[x_] := x^2" tangled))
      (is (search "(* Some words. *)" tangled)))
    (is (search "<pre class=\"cell\"><code>Integrate[x^2, x]" (notebook->html cells)))
    (is (search "wolfram" (notebook->html cells)))))
