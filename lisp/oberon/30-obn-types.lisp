;;;; 30-obn-types.lisp -- the Oberon Tool Kit: types, scopes, the module registry, and checking.
;;;;
;;;; Each module becomes Lisp forms, which are then compiled by the system compiler like any Lisp:
;;;;   * a module M becomes a module object (loaded on first use, which runs the module body); its variables are special
;;;;     variables named M.x, its procedures global functions named M.P, its record types descriptors M.T%td;
;;;;   * a procedure nested in another is a local function (LABELS) of the procedure that contains it, so it sees that
;;;;     procedure's variables as closures;
;;;;   * a DEFINITION M declares a module implemented in Lisp: its procedures are the Lisp functions named M.P.
;;;; The compiler checks the types of Oberon-07 completely: assignment and expression compatibility, type extension,
;;;; open arrays, read-only structured value parameters, export marks and so on.  One liberty is taken with Wirth's
;;;; rules, because his own tutorial takes it: an INTEGER constant may be used where a REAL is wanted.

(in-package :cl)

(defvar *oberon-package-name* "OBERON-USER" "The package the compiled Oberon is interned in.")

;;; ---- types ------------------------------------------------------------------------------------------------

(defstruct (otype (:conc-name ot-) (:constructor %make-otype) (:copier nil))
  kind name size elem fields base td module target target-name target-env params result)

(defmethod print-object ((p otype) s) (format s "#<Oberon type ~A>" (%ot-describe p)))

(defun %mk-otype (kind &rest args) (apply #'%make-otype :kind kind args))

(defparameter +ot-integer+ (%mk-otype :integer :name "INTEGER"))
(defparameter +ot-byte+ (%mk-otype :byte :name "BYTE"))
(defparameter +ot-real+ (%mk-otype :real :name "REAL"))
(defparameter +ot-boolean+ (%mk-otype :boolean :name "BOOLEAN"))
(defparameter +ot-char+ (%mk-otype :char :name "CHAR"))
(defparameter +ot-set+ (%mk-otype :set :name "SET"))
(defparameter +ot-nil+ (%mk-otype :nil :name "NIL"))

(defun %ot-string (n) (%mk-otype :string :size n))

(defun %ot-describe (p)
  (cond ((ot-name p) (if (and (ot-module p) (member (ot-kind p) '(:record :pointer :opaque :proc :array)))
                         (format nil "~A.~A" (ot-module p) (ot-name p)) (ot-name p)))
        (t (case (ot-kind p)
             (:array (if (ot-size p) (format nil "ARRAY ~D OF ~A" (ot-size p) (%ot-describe (ot-elem p)))
                         (format nil "ARRAY OF ~A" (%ot-describe (ot-elem p)))))
             (:record "RECORD")
             (:pointer (format nil "POINTER TO ~A" (let ((tg (ignore-errors (%ot-pointee p)))) (if tg (%ot-describe tg) (or (ot-target-name p) "?")))))
             (:proc (format nil "PROCEDURE~@[(~{~A~^; ~})~]~@[: ~A~]"
                            (mapcar (lambda (pm) (format nil "~:[~;VAR ~]~A" (eq (cadr pm) :var) (%ot-describe (caddr pm)))) (ot-params p))
                            (and (ot-result p) (%ot-describe (ot-result p)))))
             (:string (format nil "string of ~D characters" (ot-size p)))
             (t (string-downcase (symbol-name (ot-kind p))))))))

(defun %ot-intlike-p (p) (member (ot-kind p) '(:integer :byte)))
(defun %ot-numeric-p (p) (member (ot-kind p) '(:integer :byte :real)))
(defun %ot-structured-p (p) (member (ot-kind p) '(:array :record)))
(defun %ot-char-array-p (p) (and (eq (ot-kind p) :array) (eq (ot-kind (ot-elem p)) :char)))
(defun %ot-stringish-p (p) (or (eq (ot-kind p) :string) (%ot-char-array-p p)))
(defun %ot-open-array-p (p) (and (eq (ot-kind p) :array) (null (ot-size p))))
(defun %ot-pointer-like-p (p) (member (ot-kind p) '(:pointer :nil :opaque)))
(defun %ot-scalar-p (p) (not (%ot-structured-p p)))

(defun %ot-pointee (p)
  "The type a pointer type points to (resolving a forward reference)."
  (or (ot-target p)
      (let ((e (and (ot-target-env p) (%oc-lookup (ot-target-env p) (ot-target-name p)))))
        (if (and e (eq (car e) :type)) (setf (ot-target p) (cadr e))
            (error "The pointer target ~A is not a type" (ot-target-name p))))))

(defun %ot-base-record (p)
  "The record type a pointer or record type refers to (or NIL)."
  (case (ot-kind p)
    (:record p)
    (:pointer (let ((tg (ignore-errors (%ot-pointee p)))) (and tg (member (ot-kind tg) '(:record)) tg)))
    (t nil)))

(defun %ot-record-extends (a b)
  "True when the record type A is B or an extension of B."
  (loop (when (null a) (return nil))
        (when (eq a b) (return t))
        (setq a (ot-base a))))

(defun %ot-extends (a b)
  "True when the pointer or record type A is, or extends, the pointer or record type B."
  (cond ((eq a b) t)
        ((and (eq (ot-kind a) :record) (eq (ot-kind b) :record)) (%ot-record-extends a b))
        ((and (eq (ot-kind a) :pointer) (eq (ot-kind b) :pointer))
         (let ((ra (%ot-base-record a)) (rb (%ot-base-record b)))
           (if (and ra rb) (%ot-record-extends ra rb) (let ((ta (ignore-errors (%ot-pointee a))) (tb (ignore-errors (%ot-pointee b)))) (and ta (eq ta tb))))))
        (t nil)))

(defun %ot-same-signature (a b)
  "Procedure types A and B (or a procedure's parameter lists) have the same parameters and result."
  (and (= (length (ot-params a)) (length (ot-params b)))
       (every (lambda (p q) (and (eq (cadr p) (cadr q)) (%ot-same (caddr p) (caddr q)))) (ot-params a) (ot-params b))
       (or (and (null (ot-result a)) (null (ot-result b)))
           (and (ot-result a) (ot-result b) (%ot-same (ot-result a) (ot-result b))))))

(defun %ot-same (a b)
  "The types A and B are the same type."
  (or (eq a b)
      (and (eq (ot-kind a) (ot-kind b))
           (case (ot-kind a)
             ((:integer :byte :real :boolean :char :set :nil) t)
             (:array (and (eql (ot-size a) (ot-size b)) (%ot-same (ot-elem a) (ot-elem b))))
             (:proc (%ot-same-signature a b))
             (:pointer (let ((ta (ignore-errors (%ot-pointee a))) (tb (ignore-errors (%ot-pointee b)))) (and ta tb (eq ta tb))))
             (t nil)))))

(defun %ot-desc (p)
  "The run-time description of type P that %OMAKE uses to build zeroed values."
  (case (ot-kind p)
    (:array (list :array (ot-size p) (%ot-desc (ot-elem p))))
    (:record (list :record (ot-td p) (mapcar (lambda (f) (%ot-desc (caddr f))) (sort (copy-list (ot-fields p)) #'< :key #'cadr))))
    (:integer :integer) (:byte :byte) (:real :real) (:char :char) (:set :set)
    (t :pointer)))

;;; ---- compilation state ------------------------------------------------------------------------------------------

(defvar *oc-package* nil)
(defvar *oc-errors* nil)
(defvar *oc-source* "")
(defvar *oc-line-starts* nil)
(defvar *oc-file* nil)
(defvar *oc-temp* 0)
(defvar *oc-module* nil "The name of the module being compiled.")
(defvar *oc-module-number* 0 "The module number encoded in *OBERON-LINE* for the module being compiled.")
(defvar *oc-prelude* nil "Forms the module needs before its procedures (type descriptors), in reverse.")
(defvar *oc-pending-pointers* nil)
(defvar *oc-constant-context* nil "True while a constant expression is compiled.")
(defvar *oc-proc* nil "The OPROC of the procedure whose body is being compiled, or NIL in a module body.")
(defvar *oc-definition* nil "True while a DEFINITION is processed.")
(defvar *oberon-debug-info* t "When true, compiled code records the module and source line being executed.")

(defstruct (oenv (:constructor %make-oenv (parent &optional kind)) (:copier nil))
  parent kind (table (make-hash-table :test 'equal)))

(defstruct (oproc (:copier nil))
  name params result sym kind module exported node std)

(defstruct (omodule (:copier nil))
  name (exports (make-hash-table :test 'equal)) imports package file source kind
  loaded body-sym var-syms commands (order nil))

(defvar *oberon-modules* (make-hash-table :test 'equal) "The compiled Oberon modules, by name.")

(defun oberon-find-module (name) (gethash name *oberon-modules*))

(defun %oc-line-of (offset)
  "(values line column) of the byte OFFSET in the source being compiled."
  (let* ((v *oc-line-starts*) (lo 0) (hi (- (length v) 1)))
    (if (null v) (values 1 1)
        (progn
          (loop (when (>= lo hi) (return))
                (let ((mid (ceiling (+ lo hi) 2))) (if (<= (svref v mid) offset) (setq lo mid) (setq hi (- mid 1)))))
          (values (+ lo 1) (+ 1 (- offset (svref v lo))))))))

(defun %oc-compute-line-starts (s)
  (let ((acc (list 0)))
    (dotimes (i (length s)) (when (char= (char s i) #\Newline) (push (+ i 1) acc)))
    (coerce (nreverse acc) 'vector)))

(defun %oc-error (node fmt &rest args)
  (let ((start (if node (onode-start node) 0)) (end (if node (onode-end node) 0)))
    (multiple-value-bind (line col) (%oc-line-of start)
      (error 'oberon-syntax-error :message (apply #'format nil fmt args) :start start :end (max end (+ start 1))
                                  :line line :col col :file *oc-file*))))

(defmacro %oc-collecting (&body body)
  "Run BODY; a compile error is recorded and BODY's value is NIL."
  `(handler-case (progn ,@body)
     (oberon-syntax-error (c) (push c *oc-errors*) nil)))

(defun %osym (name &optional (suffix nil))
  "The Lisp symbol for the Oberon NAME in the target package (case preserved), never an inherited Lisp symbol."
  (let* ((full (if suffix (%string-concat name suffix) name))
         (s (intern full *oc-package*)))
    (if (eq (symbol-package s) *oc-package*) s (intern (%string-concat full "%") *oc-package*))))

(defun %otemp (base)
  (setq *oc-temp* (+ *oc-temp* 1))
  (intern (format nil "%~A~D" base *oc-temp*) *oc-package*))

(defun %oc-lookup (env name)
  (loop
    (when (null env) (return nil))
    (multiple-value-bind (e found) (gethash name (oenv-table env))
      (when found (return e)))
    (setq env (oenv-parent env))))

(defun %oc-define (env name entry node)
  (multiple-value-bind (old found) (gethash name (oenv-table env))
    (declare (ignore old))
    (when found (%oc-error node "~A is already declared in this scope" name)))
  (setf (gethash name (oenv-table env)) entry))

;;; ---- the standard identifiers ------------------------------------------------------------------------------------

(defparameter *oberon-standard-procedures* '("INC" "DEC" "INCL" "EXCL" "NEW" "ASSERT" "COPY" "PACK" "UNPK"))
(defparameter *oberon-standard-functions*
  '("ABS" "ODD" "LEN" "LSL" "ASR" "ROR" "FLOOR" "FLT" "ORD" "CHR" "CAP"))
(defparameter *oberon-standard-types* '("INTEGER" "REAL" "BOOLEAN" "CHAR" "SET" "BYTE" "LONGINT"))

(defun oberon-predeclared-identifiers ()
  "The names of the predeclared Oberon types and standard procedures and functions."
  (append *oberon-standard-types* *oberon-standard-procedures* *oberon-standard-functions*))

(defun %oc-standard-env ()
  (let* ((env (%make-oenv nil :standard)) (tab (oenv-table env)))
    (dolist (ty (list +ot-integer+ +ot-byte+ +ot-real+ +ot-boolean+ +ot-char+ +ot-set+))
      (setf (gethash (ot-name ty) tab) (list :type ty)))
    (setf (gethash "LONGINT" tab) (list :type +ot-integer+))      ; PIO still uses LONGINT in places
    (dolist (n (append *oberon-standard-procedures* *oberon-standard-functions*))
      (setf (gethash n tab) (list :std n)))
    env))

;;; ---- the module scope of imports ------------------------------------------------------------------------------------

(defun %oc-module-entity (m name node)
  "The exported entity NAME of module M, or an error."
  (let ((e (gethash name (omodule-exports m))))
    (unless e (%oc-error node "Module ~A does not export ~A" (omodule-name m) name))
    e))

(defun %oc-qualident-entity (q env node)
  "The entity (:TYPE ...) etc. for the qualident Q = (module name)."
  (if (car q)
      (let ((me (%oc-lookup env (car q))))
        (unless (and me (eq (car me) :module)) (%oc-error node "~A is not a module" (car q)))
        (%oc-module-entity (cadr me) (cadr q) node))
      (let ((e (%oc-lookup env (cadr q))))
        (unless e (%oc-error node "~A is not declared" (cadr q)))
        e)))

;;; ---- types from declarations ---------------------------------------------------------------------------------------

(defun %oc-anon-name (what)
  (setq *oc-temp* (+ *oc-temp* 1))
  (format nil "%~A~D" what *oc-temp*))

(defun %oc-td-symbol (name) (intern (%string-concat *oc-module* "." name "%td") *oc-package*))

(defun %oc-const (node env)
  "Evaluate the constant expression NODE: (values value type)."
  (multiple-value-bind (form type) (let ((*oc-constant-context* t)) (%oc-expr node env))
    (handler-case (values (if (%oc-lit-p form) form (eval form)) type)
      (oberon-runtime-error (e) (%oc-error node "Not a constant expression: ~A" (oberon-error-message e)))
      (error (e) (%oc-error node "Not a constant expression: ~A" e)))))

(defun %oc-const-int (node env what)
  (multiple-value-bind (v ty) (%oc-const node env)
    (unless (%ot-intlike-p ty) (%oc-error node "~A must be an integer constant" what))
    v))

(defun %oc-type (node env &optional type-name)
  "The type denoted by the type node NODE.  TYPE-NAME names a type being declared (it names a record's descriptor)."
  (let ((kind (onode-kind node)) (args (onode-args node)))
    (case kind
      (:named (let ((e (%oc-qualident-entity (car args) env node)))
                (unless (eq (car e) :type) (%oc-error node "~A is not a type" (cadr (car args))))
                (cadr e)))
      (:array
       (let ((elem (%oc-type (cadr args) env)))
         (dolist (ln (reverse (car args)) elem)
           (let ((n (%oc-const-int ln env "An array length")))
             (when (< n 0) (%oc-error ln "An array length cannot be negative"))
             (when (> n 100000000) (%oc-error ln "The array length ~D is too large" n))
             (setq elem (%mk-otype :array :size n :elem elem))))))
      (:record (%oc-record-type node env type-name))
      (:pointer
       (let ((tn (car args)))
         (cond ((eq (onode-kind tn) :named)
                (let* ((q (car (onode-args tn))) (e (if (car q) (%oc-qualident-entity q env tn) (%oc-lookup env (cadr q)))))
                  (if (and e (eq (car e) :type))
                      (progn (unless (member (ot-kind (cadr e)) '(:record :array :opaque)) (%oc-error node "A pointer must point to a record or array type, not ~A" (%ot-describe (cadr e))))
                             (%mk-otype :pointer :target (cadr e)))
                      (let ((ty (%mk-otype :pointer :target-name (cadr q) :target-env env)))
                        (push (cons ty node) *oc-pending-pointers*)
                        ty))))
               (t (let ((tg (%oc-type tn env (and type-name (%string-concat type-name "^")))))
                    (unless (member (ot-kind tg) '(:record :array)) (%oc-error node "A pointer must point to a record or array type"))
                    (%mk-otype :pointer :target tg))))))
      (:proctype (multiple-value-bind (params result) (%oc-formal-params (car args) (cadr args) env node)
                   (%mk-otype :proc :params params :result result)))
      (:template (%oc-error node "The template item ~A has not been filled in" (car args)))
      (t (%oc-error node "Unknown type")))))

(defun %oc-resolve-pointers ()
  (dolist (p *oc-pending-pointers*)
    (let* ((ty (car p)) (e (%oc-lookup (ot-target-env ty) (ot-target-name ty))))
      (unless (and e (eq (car e) :type)) (%oc-error (cdr p) "The pointer target ~A is not a type" (ot-target-name ty)))
      (unless (member (ot-kind (cadr e)) '(:record :array :opaque)) (%oc-error (cdr p) "A pointer must point to a record or array type, not ~A" (%ot-describe (cadr e))))
      (setf (ot-target ty) (cadr e))))
  (setq *oc-pending-pointers* nil))

(defun %oc-record-type (node env type-name)
  (destructuring-bind (base-q fields) (onode-args node)
    (let* ((name (or type-name (%oc-anon-name "rec"))) (td (%oc-td-symbol name))
           (base nil) (flist nil) (index 0))
      (when base-q
        (let* ((e (%oc-qualident-entity base-q env node)))
          (unless (eq (car e) :type) (%oc-error node "~A is not a type" (cadr base-q)))
          (setq base (or (%ot-base-record (cadr e)) (%oc-error node "The base type ~A of a record must be a record type" (cadr base-q))))
          (setq flist (reverse (ot-fields base)) index (length (ot-fields base)))))
      (dolist (f fields)
        (let ((ty (%oc-type (cadr (onode-args f)) env)))
          (dolist (n (car (onode-args f)))
            (when (assoc (car n) flist :test #'string=) (%oc-error f "The field ~A is declared twice" (car n)))
            (setq index (+ index 1))
            (push (list (car n) index ty (if *oc-definition* (not (eq (cdr n) :read-only)) (cdr n))) flist))))
      (let ((ty (%mk-otype :record :name type-name :fields (nreverse flist) :base base :td td :module *oc-module*)))
        (push `(progn (defvar ,td nil)
                      (setq ,td (%make-otd ,name ,*oc-module* ,(and base (ot-td base)))))
              *oc-prelude*)
        ty))))

(defun %oc-formal-params (sections result env node)
  "(values params result-type) for FPSection nodes SECTIONS and the result qualident RESULT.  A param is (name kind type)
with KIND :VALUE or :VAR."
  (let ((params nil) (rty nil))
    (dolist (s sections)
      (destructuring-bind (varp names ft) (onode-args s)
        (let ((ty (let ((e (%oc-qualident-entity (cadr (onode-args ft)) env ft)))
                    (unless (eq (car e) :type) (%oc-error ft "~A is not a type" (cadr (cadr (onode-args ft)))))
                    (cadr e))))
          (dotimes (i (car (onode-args ft))) (setq ty (%mk-otype :array :size nil :elem ty)))
          (dolist (n names) (push (list n (if varp :var :value) ty) params)))))
    (when result
      (let ((e (%oc-qualident-entity result env node)))
        (unless (eq (car e) :type) (%oc-error node "~A is not a type" (cadr result)))
        (setq rty (cadr e))
        (when (%ot-structured-p rty) (%oc-error node "A function procedure cannot return a structured value (~A)" (%ot-describe rty)))))
    (values (nreverse params) rty)))

;;; ---- compatibility and coercion ---------------------------------------------------------------------------------

(defun %oc-literal (v)
  "A form whose value is the constant V."
  (if (or (numberp v) (stringp v) (eq v t) (null v)) v (list 'quote v)))

(defun %oc-array-compatible (actual formal)
  "An array ACTUAL can be passed for the open array FORMAL (same element types at every level)."
  (and (eq (ot-kind actual) :array)
       (let ((ae (ot-elem actual)) (fe (ot-elem formal)))
         (if (%ot-open-array-p fe) (%oc-array-compatible ae fe) (%ot-same ae fe)))))

(defun %oc-coerce (form from to node &optional (mode :assign))
  "FORM (of type FROM) converted for a variable (or value parameter) of type TO; a compile error when the types are
not compatible.  MODE is :ASSIGN or :PARAM."
  (flet ((bad (&optional hint)
           (%oc-error node "Type mismatch: ~A cannot be ~:[assigned to~;passed as~] ~A~@[ (~A)~]" (%ot-describe from) (eq mode :param) (%ot-describe to) hint)))
    (case (ot-kind to)
      (:integer (if (%ot-intlike-p from) form (bad)))
      (:byte (case (ot-kind from)
               (:byte form)
               (:integer (if (integerp form)
                             (if (<= 0 form 255) form (%oc-error node "The value ~D is out of the range of BYTE (0..255)" form))
                             `(%obyte ,form)))
               (t (bad))))
      (:real (case (ot-kind from)
               (:real form)
               ((:integer :byte) (if (integerp form) (float form 1d0) (bad "use FLT to convert an INTEGER to a REAL")))
               (t (bad))))
      (:boolean (if (eq (ot-kind from) :boolean) form (bad)))
      (:char (case (ot-kind from)
               (:char form)
               (:string (if (and (= (ot-size from) 1) (stringp form)) (char-code (char form 0)) (bad)))
               (t (bad))))
      (:set (if (eq (ot-kind from) :set) form (bad)))
      (:array
       (cond ((and (%ot-open-array-p to) (eq mode :param))
              (cond ((and (%ot-char-array-p to) (eq (ot-kind from) :string))
                     (if (stringp form) `(%ostr->vec ,form) form))
                    ((and (%ot-char-array-p to) (eq (ot-kind from) :char) (integerp form)) `(vector ,form 0))
                    ((%oc-array-compatible from to) form)
                    (t (bad))))
             ((and (%ot-char-array-p to) (eq (ot-kind from) :string))
              (when (>= (ot-size from) (ot-size to)) (%oc-error node "The string of ~D characters is too long for ~A" (ot-size from) (%ot-describe to)))
              (if (and (eq mode :param) (stringp form)) `(%ostr->vec ,form ,(ot-size to)) form))
             ((and (%ot-char-array-p to) (eq (ot-kind from) :char) (> (ot-size to) 1))
              (if (eq mode :param) `(%ostr->vec ,(if (integerp form) (string (code-char form)) form) ,(ot-size to)) form))
             ((%ot-same from to) form)
             (t (bad))))
      (:record (if (and (eq (ot-kind from) :record) (%ot-record-extends from to)) form (bad)))
      (:pointer (cond ((eq (ot-kind from) :nil) form)
                      ((and (eq (ot-kind from) :pointer) (%ot-extends from to)) form)
                      ((%ot-same from to) form)
                      (t (bad))))
      (:opaque (if (or (eq (ot-kind from) :nil) (and (eq (ot-kind from) :opaque) (eq from to))) form (bad)))
      (:proc (cond ((eq (ot-kind from) :nil) form)
                   ((and (eq (ot-kind from) :proc) (%ot-same-signature from to)) form)
                   (t (bad))))
      (t (bad)))))

(defun %oc-fresh-p (node) (member (onode-kind node) '(:call)))
