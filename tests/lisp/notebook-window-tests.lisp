;;;; notebook-window-tests.lisp -- the notebook window, driven headless through the window manager.

(in-package :cl)

(defun %nbw-open (text &key (rows 24) (cols 90))
  "A window manager with a notebook window on the notebook TEXT, drawn: (values wm notebook)."
  (let ((wm (make-wm rows cols)))
    (let ((nb (open-notebook wm nil)))
      (nb-set-cells nb (parse-notebook text))
      (wm-draw wm)
      (values wm nb))))

(defun %nbw-screen (wm) (screen-text (wm-screen wm)))
(defun %nbw-has (wm text) (and (search text (%nbw-screen wm)) t))
(defun %nbw-key (wm nb code &optional (mods 0)) (window-key nb (normalize-key code mods)) (wm-draw wm))
(defun %nbw-type (wm nb string) (dotimes (i (length string)) (%nbw-key wm nb (char-code (char string i)))))

(defparameter *nbw-sample*
  (join-lines (list "# Demo" "" "Some commentary." "" "```lisp" "(defvar *nbw-x* 20)" "```" "" "```lisp" "(+ *nbw-x* 22)" "```")))

(deftest notebook-window-draws
  (multiple-value-bind (wm nb) (%nbw-open *nbw-sample*)
    (is (typep nb 'notebook-window))
    (is-equal 3 (length (nb-cells nb)))
    (is (%nbw-has wm "# Demo")) (is (%nbw-has wm "Some commentary.")) (is (%nbw-has wm "(+ *nbw-x* 22)"))
    (is (%nbw-has wm "[ ] lisp"))
    (is (%nbw-has wm "Notebook: untitled"))
    ;; the active cell is drawn by the editor, even when it is one line long, and typing shows at once
    (is (%nbw-has wm "# Demo"))
    (nb-select nb 2) (wm-draw wm)
    (is (%nbw-has wm "(+ *nbw-x* 22)"))
    (%nbw-key wm nb 101 4) (%nbw-type wm nb " ;; hi")
    (is (%nbw-has wm "(+ *nbw-x* 22) ;; hi"))
    (is (window-cursor nb))))

(deftest notebook-window-runs-cells
  (multiple-value-bind (wm nb) (%nbw-open *nbw-sample*)
    (nb-select nb 1)
    (%nbw-key wm nb :return 4)                                         ; C-RET: run, stay
    (is-equal 1 (nb-active nb))
    (is (%nbw-has wm "=> *NBW-X*"))
    (nb-select nb 2)
    (%nbw-key wm nb :return 1)                                         ; S-RET: run, advance (adds a cell at the end)
    (is (%nbw-has wm "=> 42"))
    (is-equal 4 (length (nb-cells nb)))
    (is-equal 3 (nb-active nb))
    (is (%nbw-has wm "[2] lisp"))
    ;; the result is kept with the cell and written to the file text
    (let ((text (notebook-string (nb-cell-list nb))))
      (is (search "```output" text)) (is (search "=> 42" text)))))

(deftest notebook-window-output-and-errors
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(progn (princ \"hello\") (terpri) (values 1 2))" "```" "" "```lisp" "(car 5)" "```")))
    (nb-run-cell nb 0) (wm-draw wm)
    (is (%nbw-has wm "hello")) (is (%nbw-has wm "=> 1")) (is (%nbw-has wm "=> 2"))
    (is-equal :error (nb-run-cell nb 1)) (wm-draw wm)
    (is (%nbw-has wm "Error:"))
    (is (%nbw-has wm "(error)"))
    (is-equal :error (nbx-state (nth 1 (nb-cells nb))))))

(deftest notebook-window-editing-and-keys
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(+ 1 1)" "```")))
    (%nbw-key wm nb 101 4)                                              ; C-e: the editor's keys work in the cell
    (%nbw-type wm nb " ")
    (%nbw-key wm nb 112 2)                                              ; M-p etc. must not break anything
    (is-equal "(+ 1 1) " (buffer-string (nbx-buffer (nb-active-cell nb))))
    ;; C-c C-b adds a cell below, C-c C-t makes it commentary
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 98 4)
    (is-equal 2 (length (nb-cells nb))) (is-equal 1 (nb-active nb))
    (%nbw-type wm nb "(* 6 7)")
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 116 4)
    (is-equal :markdown (nbc-kind (nbx-cell (nb-active-cell nb))))
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 116 4)
    (is-equal :code (nbc-kind (nbx-cell (nb-active-cell nb))))
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 99 4)                         ; C-c C-c runs the cell
    (is (%nbw-has wm "=> 42"))
    ;; C-p at the first line leaves the cell, C-n at the last line comes back
    (%nbw-key wm nb 112 4) (is-equal 0 (nb-active nb))
    (%nbw-key wm nb 110 4) (is-equal 1 (nb-active nb))
    ;; moving and deleting
    (%nbw-key wm nb 99 4) (%nbw-key wm nb :up 0)
    (is-equal 0 (nb-active nb))
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 100 4)                        ; C-c C-d
    (is-equal 1 (length (nb-cells nb)))
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 121 4)                        ; C-c C-y
    (is-equal 2 (length (nb-cells nb)))
    ;; an unrecognised C-c sequence is handed to the editor, not swallowed
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 122 4)
    (is-equal nil (nb-pending nb))))

(deftest notebook-window-stale-and-run-all
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(defvar *nbw-y* 1)" "```" "" "```lisp" "*nbw-y*" "```")))
    (nb-run-cell nb 0) (nb-run-cell nb 1)
    (is-equal :ok (nbx-state (nth 1 (nb-cells nb))))
    (let ((b (nbx-buffer (nth 0 (nb-cells nb)))))                       ; edit the first cell and run it again
      (buf-goto b 0 (length (buf-line b 0))) (buf-insert b " "))
    (nb-run-cell nb 0)
    (is-equal :stale (nbx-state (nth 1 (nb-cells nb))))
    (wm-draw wm) (is (%nbw-has wm "(stale)"))
    (is-equal 2 (nb-run-all nb))                                        ; fresh package
    (is-equal :ok (nbx-state (nth 1 (nb-cells nb))))
    (is (search "NOTEBOOK-" (package-name (nb-package nb))))
    (nb-run-all-cells-clear-test nb)))

(defun nb-run-all-cells-clear-test (nb)
  (funcall (get 'nb-clear-all-output 'nb-command) nb)
  (is-equal nil (nbc-output (nbx-cell (nth 1 (nb-cells nb)))))
  (is-equal nil (nbx-state (nth 1 (nb-cells nb)))))

(deftest notebook-window-save-and-reopen
  (let ((path (test-tmp "notebook-window-test.md")) (wm (make-wm 24 90)))
    (let ((nb (open-notebook wm nil)))
      (nb-set-cells nb (parse-notebook *nbw-sample*))
      (nb-run-cell nb 1) (nb-run-cell nb 2)
      (is (%nb-modified-p nb))
      (is (window-quit-warning nb))
      (nb-save nb path)
      (is-equal nil (%nb-modified-p nb)))
    (let* ((wm2 (make-wm 24 90)) (nb2 (open-notebook wm2 path)))
      (wm-draw wm2)
      (is-equal 3 (length (nb-cells nb2)))
      (is (%nbw-has wm2 "=> 42"))                                       ; saved results come back
      (is (%nbw-has wm2 "(saved)"))
      (is (%nbw-has wm2 (%string-concat "Notebook: " (path-filename path)))))
    (ignore-errors (delete-file path))))

(deftest notebook-window-other-languages-and-keymap
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```forth" "1 2 + ." "```")))
    (declare (ignore wm))
    (forth-reset)
    (is-equal :ok (nb-run-cell nb 0))                                   ; every notebook language runs
    (forth-reset))
  (is-equal '("lisp" "c" "pascal" "prolog" "forth" "fortran" "oberon" "asm" "wolfram") *notebook-runnable*)
  (is-equal *notebook-languages* *notebook-runnable*)
  (is-equal 'nb-eval-advance (lookup-key (list *notebook-map*) (list (make-key :return 1))))
  (is-equal 'nb-eval-stay (lookup-key (list *notebook-map*) (list (make-key :return 4))))
  (is-equal 'nb-eval-stay (lookup-key (list *notebook-map*) (parse-key-sequence "C-c C-c")))
  (is-equal :partial (lookup-key (list *notebook-map*) (parse-key-sequence "C-c"))))

(deftest notebook-window-commentary-and-hints
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "# Title" "" "Some **bold** and `code` text." "" "* first" "* second" "" "```lisp" "(+ 1 2)" "```")))
    (nb-select nb 1) (wm-draw wm)
    ;; inactive commentary is rendered, not shown raw
    (is (%nbw-has wm "Title")) (is (not (%nbw-has wm "# Title")))
    (is (%nbw-has wm "Some bold and code text."))
    (is (%nbw-has wm "* first"))
    ;; the hint line names the keys
    (is (%nbw-has wm "C-c C-b/e new cell")) (is (%nbw-has wm "C-c ? help")) (is (%nbw-has wm "C-c C-w export"))
    (nb-select nb 0) (wm-draw wm)
    (is (%nbw-has wm "C-c C-t make it code"))
    ;; C-c C-e adds a commentary cell below and edits it
    (%nbw-key wm nb 99 4) (%nbw-key wm nb 101 4)
    (is-equal 3 (length (nb-cells nb))) (is-equal :markdown (nbc-kind (nbx-cell (nb-active-cell nb))))
    (%nbw-type wm nb "Hello *world*")
    (nb-select nb 2) (wm-draw wm)
    (is (%nbw-has wm "Hello world"))
    ;; an empty commentary cell is still visible and selectable
    (nb-select nb 0) (%nbw-key wm nb 99 4) (%nbw-key wm nb 101 4)
    (nb-select nb 0) (wm-draw wm)
    (is (%nbw-has wm "(empty commentary)"))
    ;; C-c ? opens the key list
    (let ((n (length (wm-windows wm))))
      (%nbw-key wm nb 99 4) (%nbw-key wm nb 63 0)
      (is-equal (+ n 1) (length (wm-windows wm)))
      (wm-draw wm)
      (is (%nbw-has wm "Notebook keys")) (is (some (lambda (l) (search "cell-value" l)) *notebook-help*)))
    ;; the commentary is saved as Markdown between code cells
    (let ((text (notebook-string (nb-cell-list nb))))
      (is (search "Hello *world*" text)) (is (search "```lisp" text)))))

(deftest notebook-window-cell-references
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(list 10 20)" "```" "" "```lisp" "(+ (car (cell-value 1)) (cadr (cell-value 1)))" "```"
                                                           "" "```lisp" "(cell-values 9)" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal '(30) (nbx-values (nth 1 (nb-cells nb))))
    (is-equal '((10 20)) (nbx-values (nth 0 (nb-cells nb))))
    (is-equal :error (nb-run-cell nb 2))                                ; no such cell: an error in the cell, not a crash
    (is (search "No cell [9]" (%nb-obuf-text (nbx-obuf (nth 2 (nb-cells nb))))))
    ;; it needs a notebook cell to run in
    (is-equal :err (handler-case (cell-value 1) (error () :err)))))

(defun %nbw-cell-text (nb n) (%nb-obuf-text (nbx-obuf (nth n (nb-cells nb)))))

(deftest notebook-window-c-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```c" "#include <stdio.h>" "int sq(int x) { return x * x; }" "```" ""
                                   "```c" "#include <stdio.h>" "int sq(int x);" "int main(void) { printf(\"sq=%d\\n\", sq(7)); return 0; }" "```" ""
                                   "```c" "int main( { " "```")))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "defined" (%nbw-cell-text nb 0)))                       ; no main: the cell only defines
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "sq=49" (%nbw-cell-text nb 1))                            ; main uses the earlier cell's function
    (is-equal :error (nb-run-cell nb 2))                                ; a syntax error is shown in the cell
    (wm-draw wm)
    (is (%nbw-has wm "(error)"))
    (is (search "Error:" (%nbw-cell-text nb 2)))))

(deftest notebook-window-pascal-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```pascal" "program nbhello;" "begin" "  writeln('hello ', 6 * 7)" "end." "```" ""
                                   "```pascal" "program nbbad;" "begin" "  writeln(" "end." "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "hello" (%nbw-cell-text nb 0))) (is (search "42" (%nbw-cell-text nb 0)))      ; (writeln pads integers)
    (is-equal :error (nb-run-cell nb 1))
    (is (search "Error:" (%nbw-cell-text nb 1)))))

(deftest notebook-window-prolog-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```prolog" "parent(tom, bob)." "parent(tom, liz)." "parent(bob, ann)." "```" ""
                                   "```prolog" "grandparent(X, Z) :- parent(X, Y), parent(Y, Z)." "?- grandparent(tom, Who)." "?- parent(tom, C)." "?- parent(ann, _)." "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "3 clause" (%nbw-cell-text nb 0)))
    (is-equal :ok (nb-run-cell nb 1))
    (let ((out (%nbw-cell-text nb 1)))
      (is (search "Who = ann" out))                                     ; uses the facts of the earlier cell
      (is (search "C = bob" out)) (is (search "C = liz" out))           ; every answer is listed
      (is (search "false" out)))
    (multiple-value-bind (clauses queries) (%nb-prolog-split (join-lines (list "p(1)." "?- p(" "  X)." "q(2).")))
      (is-equal 1 (length queries))                                     ; a query may run over several lines
      (is (search "p(1)." clauses)) (is (search "q(2)." clauses)) (is (not (search "?-" clauses))))))

(deftest notebook-window-clickable-results
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(load-dataset \"iris\")" "```")) :rows 24 :cols 100)
    (nb-run-cell nb 0) (wm-draw wm)
    (let* ((pos (screen-find-text (wm-screen wm) "=> ")) (row (car pos)) (col (+ 4 (cdr pos))))
      (is pos)
      (is (nb-hits nb))
      (is (%nb-pres-at nb (- col (window-x nb) 1) (- row (window-y nb) 1)))     ; content coordinates
      (is (window-hover-doc nb (- col (window-x nb) 1) (- row (window-y nb) 1)))
      ;; right button: a menu of what can be done with it
      (wm-mouse wm :press col row 2 0) (wm-mouse wm :release col row 2 0) (wm-draw wm)
      (is (wm-popups wm))
      (wm-close-popups wm)
      ;; left button: the default command, which opens a table of the data frame
      (is-equal nil (some (lambda (w) (typep w 'dframe-inspector)) (wm-windows wm)))
      (wm-mouse wm :press col row 0 0) (wm-mouse wm :release col row 0 0) (wm-draw wm)
      (is (some (lambda (w) (typep w 'dframe-inspector)) (wm-windows wm))))))

(defun %nbw-run-cells (nb) (let ((i 0)) (dolist (x (nb-cells nb)) (nb-run-cell nb i) (setq i (+ i 1)))))

(deftest notebook-window-c-repl-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```c" "int addtwo(int x) {" "    return x+2;" "}" "addtwo(5);" "```" ""         ; the cell from the bug report
                                   "```c" "int counter = 5;" "counter = counter + 1;" "counter * 2" "```" ""
                                   "```c" "#include <stdio.h>" "void hi(void) { printf(\"hi\\n\"); }" "hi();" "```" ""
                                   "```c" "addtwo(addtwo(1))" "```" ""                                         ; uses a function from an earlier cell
                                   "```lisp" "(+ 1 (cell-value 1))" "```" ""                                    ; and Lisp uses its value
                                   "```c" "for (int i = 0; i < 3; i++) printf(\"%d \", i);" "```" ""
                                   "```c" "nosuchfunction(1);" "```" ""
                                   "```c" "double half(double x) { return x / 2; }" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is-equal "=> 7" (%nbw-cell-text nb 0))
    (is-equal '(7) (nbx-values (nth 0 (nb-cells nb))))
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "=> 12" (%nbw-cell-text nb 1))                            ; variables persist, statements run in order
    (is-equal :ok (nb-run-cell nb 2))
    (is-equal "hi" (%nbw-cell-text nb 2))                               ; a void call prints, shows no value
    (is-equal :ok (nb-run-cell nb 3))
    (is-equal "=> 5" (%nbw-cell-text nb 3))
    (is-equal :ok (nb-run-cell nb 4))
    (is-equal "=> 8" (%nbw-cell-text nb 4))                             ; (cell-value 1) is the C cell's value
    (is-equal :ok (nb-run-cell nb 5))
    (is (search "0 1 2" (%nbw-cell-text nb 5))) (is (not (search "=>" (%nbw-cell-text nb 5))))
    (is-equal :error (nb-run-cell nb 6))
    (is (search "Error:" (%nbw-cell-text nb 6)))
    (is-equal :ok (nb-run-cell nb 7))
    (is (search "defined" (%nbw-cell-text nb 7)))))

(deftest notebook-window-pascal-repl-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```pascal" "function sq(x: integer): integer;" "begin" "  sq := x * x" "end;" "```" ""
                                   "```pascal" "sq(7)" "```" ""
                                   "```pascal" "sq(3) + sq(4)" "```" ""
                                   "```pascal" "var total: integer;" "procedure add(n: integer);" "begin total := total + n end;"
                                   "total := 0;" "add(5);" "add(6);" "writeln(total:1)" "```" ""
                                   "```pascal" "var i: integer;" "begin" "  for i := 1 to 3 do write(i:1, ' ')" "end." "```" ""
                                   "```pascal" "sqrt(16.0)" "```" ""
                                   "```pascal" "sq(" "```" ""
                                   "```pascal" "'abc'" "```" ""
                                   "```pascal" "3 > 2" "```" ""
                                   "```pascal" "program nbfull;" "begin writeln('whole program') end." "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "defined sq" (%nbw-cell-text nb 0)))
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "=> 49" (%nbw-cell-text nb 1))                            ; sq comes from the cell above
    (is-equal :ok (nb-run-cell nb 2))
    (is-equal "=> 25" (%nbw-cell-text nb 2))
    (is-equal :ok (nb-run-cell nb 3))
    (is (search "11" (%nbw-cell-text nb 3))) (is (not (search "=>" (%nbw-cell-text nb 3))))    ; writeln is a call, not a value
    (is-equal :ok (nb-run-cell nb 4))
    (is (search "1 2 3" (%nbw-cell-text nb 4)))
    (is-equal :ok (nb-run-cell nb 5))
    (is (search "4.0E+0" (%nbw-cell-text nb 5)))                        ; a real, as Pascal writes it
    (is-equal :error (nb-run-cell nb 6))
    (is-equal :ok (nb-run-cell nb 7))
    (is-equal "=> abc" (%nbw-cell-text nb 7))                           ; a string is not cut to one character
    (is-equal :ok (nb-run-cell nb 8))
    (is-equal "=> TRUE" (%nbw-cell-text nb 8))
    (is-equal :ok (nb-run-cell nb 9))
    (is (search "whole program" (%nbw-cell-text nb 9)))))

(deftest notebook-window-forth-cells
  (forth-reset)
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```forth" ": sq dup * ;" "```" "" "```forth" "7 sq ." "```" "" "```forth" "3 4 +" "```" ""
                                   "```forth" "nosuchword" "```" "" "```forth" "2 3 * 1 2" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is-equal :ok (nb-run-cell nb 1))
    (is (search "49" (%nbw-cell-text nb 1)))                            ; a word defined in an earlier cell
    (is-equal :ok (nb-run-cell nb 2))
    (is-equal "; stack: 7" (%nbw-cell-text nb 2))
    (is-equal '(7) (nbx-values (nth 2 (nb-cells nb))))
    (is-equal :error (nb-run-cell nb 3))
    (is (search "Error:" (%nbw-cell-text nb 3)))
    (is-equal :ok (nb-run-cell nb 4))                                   ; the error cleared the stack: 6 1 2 remain
    (is-equal "; stack: 6 1 2" (%nbw-cell-text nb 4)))
  (forth-reset))

(deftest notebook-window-asm-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```asm" "(defasm nbfact (n)" "    (const 1) (:var acc)" "  top" "    (lref n) (const 1) (le)" "    (jnnil done)"
                                   "    (lref acc) (lref n) (mul) (lset acc)" "    (lref n) (const 1) (sub) (lset n)" "    (jmp top)"
                                   "  done" "    (lref acc)" "    (ret))" "```" ""
                                   "```asm" "(nbfact 10)" "```" ""
                                   "```asm" "(defasm broken (x) (nosuchinstruction))" "```")))
    (declare (ignore wm))
    (is-equal 'asm-mode (buffer-mode (nbx-buffer (nth 0 (nb-cells nb)))))
    (is-equal :ok (nb-run-cell nb 0))
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "=> 3628800" (%nbw-cell-text nb 1))                       ; defined in one cell, called in the next
    (is-equal :error (nb-run-cell nb 2))
    (is (search "Error:" (%nbw-cell-text nb 2)))))

(deftest notebook-window-fortran-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```fortran" "REAL FUNCTION NBSQ(X)" "REAL X" "NBSQ = X * X" "END" "SUBROUTINE NBHI" "PRINT *, 'hello'" "END" "```" ""
                                   "```fortran" "NBSQ(5.0)" "```" ""
                                   "```fortran" "CALL NBHI" "```" ""
                                   "```fortran" "INTEGER K" "K = 6" "K * 7" "```" ""
                                   "```fortran" "PROGRAM NBWHOLE" "PRINT *, 'whole program'" "END" "```" ""
                                   "```fortran" "      PRINT *, (" "```" ""
                                   "```fortran" "DO 10 I = 1, 3" "PRINT *, I" "10 CONTINUE" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "defined nbsq" (%nbw-cell-text nb 0)))                  ; units are compiled, nothing is run
    (is-equal :ok (nb-run-cell nb 1))
    (is (search "25.0" (%nbw-cell-text nb 1)))                          ; a bare expression is printed
    (is-equal :ok (nb-run-cell nb 2))
    (is (search "hello" (%nbw-cell-text nb 2)))
    (is-equal :ok (nb-run-cell nb 3))
    (is (search "42" (%nbw-cell-text nb 3)))                            ; declarations and assignments, then a value
    (is-equal :ok (nb-run-cell nb 4))
    (is (search "whole program" (%nbw-cell-text nb 4)))
    (is-equal :error (nb-run-cell nb 5))
    (is (search "Error:" (%nbw-cell-text nb 5)))
    (is-equal :ok (nb-run-cell nb 6))                                   ; written from the left margin, with a label
    (is (search "3" (%nbw-cell-text nb 6)))))

(deftest notebook-window-oberon-cells
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```oberon" "PROCEDURE Sq(x: INTEGER): INTEGER;" "BEGIN RETURN x * x" "END Sq;" "```" ""
                                   "```oberon" "Sq(7)" "```" ""
                                   "```oberon" "2.5 * 2.0" "```" ""
                                   "```oberon" "3 > 2" "```" ""
                                   "```oberon" "\"abc\"" "```" ""
                                   "```oberon" "VAR i, s: INTEGER;" "s := 0;" "FOR i := 1 TO 4 DO s := s + i END;" "Texts.WriteInt(W, s, 0); Texts.WriteLn(W)" "```" ""
                                   "```oberon" "MODULE NbWhole;" "IMPORT Texts, Oberon;" "VAR W: Texts.Writer;" "BEGIN" "  Texts.OpenWriter(W);"
                                   "  Texts.WriteString(W, \"whole module\"); Texts.WriteLn(W);" "  Texts.Append(Oberon.Log, W.buf)" "END NbWhole." "```" ""
                                   "```oberon" "Sq(" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (is (search "defined Sq" (%nbw-cell-text nb 0)))
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "=> 49" (%nbw-cell-text nb 1))                            ; Sq comes from the cell above
    (is-equal :ok (nb-run-cell nb 2))
    (is (search "5.0E+0" (%nbw-cell-text nb 2)))
    (is-equal :ok (nb-run-cell nb 3))
    (is-equal "=> TRUE" (%nbw-cell-text nb 3))
    (is-equal :ok (nb-run-cell nb 4))
    (is-equal "=> abc" (%nbw-cell-text nb 4))
    (is-equal :ok (nb-run-cell nb 5))
    (is (search "10" (%nbw-cell-text nb 5)))
    (is-equal :ok (nb-run-cell nb 6))
    (is (search "whole module" (%nbw-cell-text nb 6)))
    (is-equal :error (nb-run-cell nb 7))
    (is (search "Error:" (%nbw-cell-text nb 7)))))

(deftest notebook-window-named-cells
  ;; the name is an attribute of the fence: saved in the file, read back, changed and removed
  (let* ((cells (parse-notebook (join-lines (list "```lisp name=Totals hidden" "(+ 1 2)" "```" "" "```lisp" "1" "```")))) (c (first cells)))
    (is-equal "Totals" (nb-cell-name c)) (is-equal nil (nb-cell-name (second cells)))
    (nb-set-cell-name c "sum") (is-equal "name=sum hidden" (nbc-attrs c))
    (nb-set-cell-name c nil) (is-equal "hidden" (nbc-attrs c))
    (nb-set-cell-name c "again") (is (search "```lisp name=again hidden" (notebook-string cells)))
    (nb-set-cell-name (second cells) "x") (is-equal "name=x" (nbc-attrs (second cells)))
    (nb-set-cell-name (second cells) "") (is-equal nil (nbc-attrs (second cells))))
  (is (%nb-name-valid-p "totals-2.x")) (is (not (%nb-name-valid-p ""))) (is (not (%nb-name-valid-p "a b"))) (is (not (%nb-name-valid-p "a=b")))
  ;; a name finds the cell, however it is written, and survives re-running and re-ordering (numbers do not)
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```lisp name=nums" "(list 10 20)" "```" ""
                                   "```lisp" "(+ (car (cell-value :nums)) (cadr (cell-value \"NUMS\")))" "```" ""
                                   "```c name=cval" "int twice(int x) { return 2 * x; }" "twice(21);" "```" ""
                                   "```lisp" "(* 2 (cell-value 'cval))" "```")))
    (nb-run-cell nb 0) (nb-run-cell nb 1)
    (is-equal "=> 30" (%nbw-cell-text nb 1))
    (nb-run-cell nb 0) (nb-run-cell nb 0)                               ; the number of cell 0 is now 4, the name is still nums
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "=> 30" (%nbw-cell-text nb 1))
    (nb-select nb 0) (nb-insert-cell nb 0 :code)                        ; a new first cell: everything moves down
    (is-equal :ok (nb-run-cell nb 2))
    (is-equal "=> 30" (%nbw-cell-text nb 2))
    (is-equal :ok (nb-run-cell nb 3))
    (is-equal :ok (nb-run-cell nb 4))                                   ; a C cell's value, by name, from Lisp: 2 * 42
    (is-equal "=> 84" (%nbw-cell-text nb 4))
    (wm-draw wm) (is (%nbw-has wm "name: nums")) (is (%nbw-has wm "name: cval")))
  ;; a named cell that has not run is run when it is asked for: a reloaded notebook works from any cell
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```lisp name=base" "(+ 40 2)" "```" "" "```lisp name=derived" "(* 2 (cell-value :base))" "```" ""
                                   "```lisp" "(list (cell-value :derived) (cell-value :base))" "```")))
    (declare (ignore wm))
    (is-equal nil (nbx-state (nth 0 (nb-cells nb)))) (is-equal nil (nbx-state (nth 1 (nb-cells nb))))
    (is-equal :ok (nb-run-cell nb 2))                                   ; runs derived, which runs base
    (is-equal "=> (84 42)" (%nbw-cell-text nb 2))
    (is-equal :ok (nbx-state (nth 0 (nb-cells nb)))) (is-equal :ok (nbx-state (nth 1 (nb-cells nb))))
    (is-equal "=> 42" (%nbw-cell-text nb 0)))
  ;; the errors
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```lisp name=a" "(cell-value :b)" "```" "" "```lisp name=b" "(cell-value :a)" "```" ""
                                   "```lisp" "(cell-value :nosuch)" "```" "" "```lisp name=dup" "1" "```" "" "```lisp name=dup" "2" "```" ""
                                   "```lisp" "(cell-value :dup)" "```" "" "```lisp name=bad" "(car 5)" "```" "" "```lisp" "(cell-value :bad)" "```"
                                   "" "```lisp name=self" "(cell-value :self)" "```")))
    (declare (ignore wm))
    (is-equal :error (nb-run-cell nb 0))                                ; a refers to b, which refers to a
    (is (search "did not run successfully" (%nbw-cell-text nb 0)))        ; a is told b failed ...
    (is (search "refers to itself" (%nbw-cell-text nb 1)))                ; ... and b's own result says why
    (is-equal :error (nb-run-cell nb 2))
    (is (search "No cell is named nosuch" (%nbw-cell-text nb 2)))
    (is-equal :error (nb-run-cell nb 5))
    (is (search "More than one cell is named dup" (%nbw-cell-text nb 5)))
    (is-equal :error (nb-run-cell nb 7))
    (is (search "did not run successfully" (%nbw-cell-text nb 7)))
    (is-equal :error (nb-run-cell nb 8))
    (is (search "refers to itself" (%nbw-cell-text nb 8))))
  ;; C-c C-s names the active cell
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "1" "```" "" "```lisp name=taken" "2" "```" "" "# text")))
    (declare (ignore wm))
    (nb-select nb 0)
    (window-key nb (make-key 99 4)) (window-key nb (make-key 115 4))    ; C-c C-s
    (is (search "Name this cell" (mb-prompt (ed-minibuf (nb-ned nb)))))
    (dolist (ch (coerce "totals" 'list)) (window-key nb (make-key (char-code ch) 0)))
    (window-key nb (make-key :return 0))
    (is-equal "totals" (nb-cell-name (nbx-cell (nth 0 (nb-cells nb)))))
    (is (search "name=totals" (notebook-string (nb-cell-list nb))))
    ;; a name already used, and one with bad characters, are refused
    (nb-select nb 0)
    (window-key nb (make-key 99 4)) (window-key nb (make-key 115 4))
    (dotimes (i 6) (window-key nb (make-key :backspace 0)))
    (dolist (ch (coerce "taken" 'list)) (window-key nb (make-key (char-code ch) 0)))
    (window-key nb (make-key :return 0))
    (is-equal "totals" (nb-cell-name (nbx-cell (nth 0 (nb-cells nb)))))
    (is (search "already named" (ed-message (nb-ned nb))))
    ;; empty removes it
    (window-key nb (make-key 99 4)) (window-key nb (make-key 115 4))
    (dotimes (i 6) (window-key nb (make-key :backspace 0)))
    (window-key nb (make-key :return 0))
    (is-equal nil (nb-cell-name (nbx-cell (nth 0 (nb-cells nb)))))
    ;; commentary cells cannot be named
    (nb-select nb 2)
    (window-key nb (make-key 99 4)) (window-key nb (make-key 115 4))
    (is-equal nil (ed-minibuf (nb-ned nb)))
    (is (search "Only code cells" (ed-message (nb-ned nb))))))
