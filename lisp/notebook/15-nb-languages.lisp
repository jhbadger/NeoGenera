;;;; 15-nb-languages.lisp -- notebooks: running Forth, FORTRAN, Oberon, assembler and Wolfram cells.
;;;;
;;;; Like Lisp, C and Pascal cells these need no whole program.  A Forth cell is interpreted in the Forth world, which keeps
;;;; its dictionary and stack from cell to cell.  An assembler cell is Lisp source made of DEFASM forms, so it is run as Lisp.
;;;; A FORTRAN cell has its complete program units (SUBROUTINE, FUNCTION, PROGRAM ... END) compiled into the world, and any
;;;; statements after them run as a generated program; an expression as the last statement is printed.  An Oberon cell that is
;;;; not a whole MODULE is the declarations and statements of a generated module, with the declarations of the Oberon cells
;;;; above it in front, and a final expression is written out.  The splitting is in 05-nb-source.lisp.

(in-package :cl)

(defun %nb-blank-text-p (s) (= (length (string-trim '(#\Space #\Tab #\Newline #\Return) s)) 0))

;;; ---- Forth ---------------------------------------------------------------------------------------------------------

(defun %nb-eval-forth (nb x)
  "Interpret cell X's text in the Forth world; the data stack is shown after the output (it persists between cells)."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (let ((stack (forth-eval text)))
          (setf (nbx-values x) stack)
          (when stack (%nb-note out "; stack: ~{~A~^ ~}" stack)))
        nil))))

;;; ---- assembler -----------------------------------------------------------------------------------------------------

(defun %nb-eval-asm (nb x)
  "Run cell X, DEFASM forms and any other Lisp, like a Lisp cell."
  (%nb-eval-lisp nb x))

;;; ---- FORTRAN -----------------------------------------------------------------------------------------------------------

(defun %nb-f77-compile (source)
  "Compile the fixed-format FORTRAN SOURCE: (values names errors-string)."
  (multiple-value-bind (names errors) (f77-compile-string source :package *f77-default-package* :warnings-key "notebook cell")
    (if errors (values nil (%f77-errors-string errors)) (values names nil))))

(defun %nb-f77-main-p (name)
  (gethash (%string-concat (package-name (symbol-package name)) ":" (symbol-name name)) *f77-programs*))

(defun %nb-f77-run (names)
  "Run the main programs among NAMES; true if there was one."
  (let ((ran nil))
    (dolist (n names)
      (when (%nb-f77-main-p n) (f77-execute n :input (make-string-input-stream "")) (setq ran t)))
    ran))

(defun %nb-f77-wrap (body-lines)
  (format nil "      PROGRAM NBCELL~%~A~%      END~%" body-lines))

(defun %nb-eval-fortran (nb x)
  "Compile cell X's FORTRAN program units, then run its statements, if any, as a program (a last expression is printed)."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (multiple-value-bind (units bare) (%nb-f77-split text)
          (let ((names nil) (ran nil))
            (unless (%nb-blank-text-p units)
              (multiple-value-bind (ns errors) (%nb-f77-compile units)
                (when errors (error "~A" errors))
                (setq names ns ran (%nb-f77-run ns))))
            (unless (%nb-blank-text-p bare)
              (multiple-value-bind (before last) (%nb-f77-split-last bare)
                (let* ((expr (%nb-f77-expression last)) (done nil))
                  (when expr
                    (multiple-value-bind (ns errors)
                        (%nb-f77-compile (%nb-f77-wrap (format nil "~A~%      PRINT *, ~A" before expr)))
                      (when (and ns (not errors)) (%nb-f77-run ns) (setq done t))))
                  (unless done
                    (multiple-value-bind (ns errors) (%nb-f77-compile (%nb-f77-wrap bare))
                      (when errors (error "~A" errors))
                      (%nb-f77-run ns))))
                (setq ran t)))
            (unless ran
              (%nb-note out "; defined ~A" (if names (%nb-names-string names) "nothing")))))
        nil))))

;;; ---- Oberon ---------------------------------------------------------------------------------------------------------------

(defparameter *nb-oberon-module* "NbCell" "The name of the module an Oberon cell that is not a whole module is compiled as.")

(defun %nb-obn-compile (source)
  "Compile the Oberon SOURCE: (values module-names errors-string)."
  (multiple-value-bind (names errors) (oberon-compile-string source :warnings-key "notebook cell")
    (if errors (values nil (%oberon-errors-string errors)) (values names nil))))

(defun %nb-obn-load (name)
  "Run module NAME (again, if it was loaded before)."
  (oberon-free name)
  (oberon-load name))

(defun %nb-obn-prelude (nb x)
  "(values import-names declarations) of the Oberon cells above cell wrapper X: what a cell can use of them."
  (let ((imports nil) (decls nil))
    (dolist (y (nb-cells nb))
      (when (eq y x) (return))
      (when (and (eq (nbc-kind (nbx-cell y)) :code) (string= (nbc-lang (nbx-cell y)) "oberon"))
        (multiple-value-bind (kind imp d) (%nb-obn-split (buffer-string (nbx-buffer y)))
          (unless (eq kind :module)
            (dolist (m (%nb-obn-import-names imp)) (unless (member m imports :test #'string=) (setq imports (append imports (list m)))))
            (setq decls (cons d decls))))))
    (values imports (join-lines (reverse decls)))))

(defun %nb-obn-module-text (imports prelude decls body)
  (format nil "MODULE ~A;~%IMPORT ~{~A~^, ~};~%VAR W: Texts.Writer;~%~A~%~A~%BEGIN~%Texts.OpenWriter(W);~%~A~%Texts.Append(Oberon.Log, W.buf)~%END ~A.~%"
          *nb-oberon-module* imports prelude decls body *nb-oberon-module*))

(defun %nb-obn-print-statements (expr)
  "The Oberon statements that write the value of EXPR, whatever its type, one variant per type to try in turn."
  (list (format nil "Texts.WriteInt(W, ~A, 0)" expr)
        (format nil "Texts.WriteReal(W, ~A, 1)" expr)
        (format nil "IF ~A THEN Texts.WriteString(W, \"TRUE\") ELSE Texts.WriteString(W, \"FALSE\") END" expr)
        (format nil "Texts.WriteString(W, ~A)" expr)
        (format nil "Texts.Write(W, ~A)" expr)))

(defun %nb-eval-oberon (nb x)
  "Run cell X: a MODULE is compiled and loaded; otherwise its declarations and statements make a module, with the declarations
of the Oberon cells above it, and a final expression is written out."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (multiple-value-bind (kind imports decls rest) (%nb-obn-split text)
          (if (eq kind :module)
              (multiple-value-bind (names errors) (%nb-obn-compile text)
                (when errors (error "~A" errors))
                (dolist (n names) (%nb-obn-load n))
                (%nb-note out "; module ~{~A~^, ~}" names))
              (multiple-value-bind (pre-imports prelude) (%nb-obn-prelude nb x)
                (let* ((all (let ((acc (list "Texts" "Oberon")))
                              (dolist (m (append pre-imports (%nb-obn-import-names imports)))
                                (unless (member m acc :test #'string=) (setq acc (append acc (list m)))))
                              acc))
                       (done nil))
                  (when (eq kind :none)
                    (multiple-value-bind (names errors) (%nb-obn-compile (%nb-obn-module-text all prelude decls ""))
                      (declare (ignore names))
                      (when errors (error "~A" errors)))
                    (let ((names (%nb-obn-routine-names decls)))
                      (%nb-note out "; ~A" (if names (format nil "defined ~{~A~^, ~}" names) "declared")))
                    (setq done t))
                  (unless done
                    (multiple-value-bind (before last) (%nb-obn-split-last rest)
                      (when (%nb-obn-expression-p last)
                        (dolist (stmt (%nb-obn-print-statements last))
                          (multiple-value-bind (names errors)
                              (%nb-obn-compile (%nb-obn-module-text all prelude decls
                                                                    (format nil "~A~%Texts.WriteString(W, \"=> \"); ~A; Texts.WriteLn(W);" before stmt)))
                            (when (and names (not errors)) (%nb-obn-load *nb-oberon-module*) (setq done t) (return)))))
                      (unless done
                        (multiple-value-bind (names errors)
                            (%nb-obn-compile (%nb-obn-module-text all prelude decls
                                                                  (let ((r (string-right-trim '(#\Space #\Newline #\Tab) rest)))
                                                                    (if (and (> (length r) 0) (char= (char r (- (length r) 1)) #\;)) r (%string-concat r ";")))))
                          (declare (ignore names))
                          (when errors (error "~A" errors))
                          (%nb-obn-load *nb-oberon-module*)))))))))
        nil))))

;;; ---- Wolfram ------------------------------------------------------------------------------------------------------------

;;; A Wolfram cell is Wolfram Language text (see 94-wolfram.lisp) evaluated with the symbolic layer.  Each notebook has a Wolfram
;;; session of its own: the assignments and definitions of one cell (x = 3, f[x_] := x^2) are there for the cells after it, and a run of
;;; every cell starts again from nothing.  A cell is cut into statements the way a Wolfram notebook cuts it: a line that completes an
;;; expression ends a statement.  The last statement's value is shown, written in Wolfram syntax, unless it ends with a semicolon.
;;; (cell-value n) gives that value to a Lisp cell as a Lisp expression, and CellValue[n] gives a Lisp cell's value to a Wolfram one.

(defvar *nb-wl-sessions* (make-hash-table :test 'eq) "Notebook window -> its Wolfram session.")

(defun nb-wl-session (nb)
  "The Wolfram session of notebook window NB, made when first wanted."
  (or (gethash nb *nb-wl-sessions*) (setf (gethash nb *nb-wl-sessions*) (make-wl-session))))

(defun nb-wl-reset (nb)
  "Forget what the Wolfram cells of notebook window NB have defined."
  (remhash nb *nb-wl-sessions*))

(defun %nb-eval-wolfram (nb x)
  "Evaluate cell X's Wolfram statements in order, in the notebook's Wolfram session; show the last value."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (let ((*wl-session* (nb-wl-session nb)) (value nil) (printer nil) (ran nil))
          (dolist (stmt (wl-statements text))
            (multiple-value-setq (value printer) (%wl-run stmt))
            (setq ran t))
          (when ran
            (setf (nbx-values x) (list (%wl-delist value)))
            (cond ((graph-p value) (present value :stream out) (terpri out))     ; a plot is a picture, clickable like the graphs of Lisp cells
                  ((eq value 'wl-null) nil)
                  (t (%nb-value-line out (if printer (funcall printer value) (wl-format value)))))))
        nil))))

(defwl-raw "CellValue" (args)
  (%wl-need "CellValue" args 1)
  (unless *current-notebook* (error "Wolfram syntax: CellValue is for cells of a notebook"))
  (let ((a (first args)))
    (cell-value (if (stringp a) (intern (string-upcase a) :keyword) a))))
