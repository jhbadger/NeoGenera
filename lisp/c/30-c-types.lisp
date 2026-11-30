;;;; 30-c-types.lisp -- the C Tool Kit: types, scopes and declarations.
;;;;
;;;; A translation unit becomes Lisp forms, which the system compiler compiles like any Lisp:
;;;;   * a function F with external linkage becomes the global function |F| in the target package (C-USER unless
;;;;     the file's attribute list names another), so a call goes through the symbol: recompiling one function
;;;;     replaces it everywhere, and Lisp can call it; a static function is |F<-unit|;
;;;;   * a variable with static storage becomes a special variable, initialised when the unit is loaded and again
;;;;     at the start of each run of the program (C-EXECUTE), so every run starts from the program's initial state;
;;;;   * local variables are Lisp lexical variables, named x.1, x.2 ... so they never meet a C global; a local whose
;;;;     address is taken lives in a one-element container, a "cell".
;;;; Types, scopes, tags, typedef names and constant expressions are handled here; expressions and statements in the
;;;; files that follow.

(in-package :cl)

(defvar *c-integers* :generic
  "How compiled C does integer arithmetic.  :GENERIC (the default) uses the generic Lisp operations, which fall back to
bignums.  :FIXNUM declares operands of the types int, short and char (32 bits or fewer) to be fixnums, so the compiler can use
its fixnum instructions: a value that is not a fixnum then signals a type error.  Because every result is wrapped to its C type,
int arithmetic in C always fits, so the results are the same; long and long long are always generic.")

(defvar *c-check-uninitialized* t "When true, compiled C checks every variable read for a value that was never assigned.")
(defvar *c-debug-info* t "When true, compiled C records the function and source line being executed, for error messages.")
(defvar *c-default-package* "C-USER" "The package C code is compiled into when its file names none.")

;;; ---- types --------------------------------------------------------------------------------------------------

(defstruct (ctype (:conc-name ct-) (:constructor %make-ctype) (:copier %copy-ctype))
  kind size signed rank name target elem count tag fields complete params variadic prototype result const align)

(defmethod print-object ((ty ctype) s) (format s "#<C type ~A>" (%ct-describe ty)))

(defstruct (cfield (:copier nil)) name type index offset bits)

(defun %mk-ct (kind &rest args) (apply #'%make-ctype :kind kind args))

(defparameter +ct-void+ (%mk-ct :void :name "void" :size 1 :align 1))
(defparameter +ct-bool+ (%mk-ct :int :name "_Bool" :size 1 :signed nil :rank 0 :align 1))
(defparameter +ct-char+ (%mk-ct :int :name "char" :size 1 :signed t :rank 1 :align 1))
(defparameter +ct-schar+ (%mk-ct :int :name "signed char" :size 1 :signed t :rank 1 :align 1))
(defparameter +ct-uchar+ (%mk-ct :int :name "unsigned char" :size 1 :signed nil :rank 1 :align 1))
(defparameter +ct-short+ (%mk-ct :int :name "short" :size 2 :signed t :rank 2 :align 2))
(defparameter +ct-ushort+ (%mk-ct :int :name "unsigned short" :size 2 :signed nil :rank 2 :align 2))
(defparameter +ct-int+ (%mk-ct :int :name "int" :size 4 :signed t :rank 3 :align 4))
(defparameter +ct-uint+ (%mk-ct :int :name "unsigned int" :size 4 :signed nil :rank 3 :align 4))
(defparameter +ct-long+ (%mk-ct :int :name "long" :size 8 :signed t :rank 4 :align 8))
(defparameter +ct-ulong+ (%mk-ct :int :name "unsigned long" :size 8 :signed nil :rank 4 :align 8))
(defparameter +ct-llong+ (%mk-ct :int :name "long long" :size 8 :signed t :rank 5 :align 8))
(defparameter +ct-ullong+ (%mk-ct :int :name "unsigned long long" :size 8 :signed nil :rank 5 :align 8))
(defparameter +ct-float+ (%mk-ct :float :name "float" :size 4 :rank 1 :align 4))
(defparameter +ct-double+ (%mk-ct :float :name "double" :size 8 :rank 2 :align 8))
(defparameter +ct-ldouble+ (%mk-ct :float :name "long double" :size 8 :rank 3 :align 8))

(defun %ct-pointer (target &optional const) (%mk-ct :pointer :target target :size 8 :align 8 :const const))
(defun %ct-array (elem count)
  (%mk-ct :array :elem elem :count count :size (and count (ct-size elem) (* count (ct-size elem))) :align (ct-align elem)))
(defparameter +ct-char-ptr+ (%ct-pointer +ct-char+))
(defparameter +ct-void-ptr+ (%ct-pointer +ct-void+))

(defun %ct-describe (ty)
  (if (null ty) "?"
      (case (ct-kind ty)
        ((:void :int :float) (format nil "~:[~;const ~]~A" (ct-const ty) (ct-name ty)))
        (:pointer (let ((tg (ct-target ty)))
                    (if (eq (ct-kind tg) :function)
                        (format nil "pointer to ~A" (%ct-describe tg))
                        (format nil "~A *~:[~; const~]" (%ct-describe tg) (ct-const ty)))))
        (:array (format nil "~A[~@[~D~]]" (%ct-describe (ct-elem ty)) (ct-count ty)))
        ((:struct :union) (format nil "~:[~;const ~]~(~A~) ~A" (ct-const ty) (ct-kind ty) (or (ct-tag ty) "<anonymous>")))
        (:class (format nil "~:[~;const ~]class ~A" (ct-const ty) (ct-tag ty)))
        (:function (format nil "function (~{~A~^, ~}~:[~;, ...~]) returning ~A" (mapcar #'%ct-describe (ct-params ty))
                           (ct-variadic ty) (%ct-describe (ct-result ty))))
        (t (string-downcase (symbol-name (ct-kind ty)))))))

(defun %ct-integer-p (ty) (eq (ct-kind ty) :int))
(defun %ct-float-p (ty) (eq (ct-kind ty) :float))
(defun %ct-arith-p (ty) (member (ct-kind ty) '(:int :float)))
(defun %ct-pointer-p (ty) (eq (ct-kind ty) :pointer))
(defun %ct-scalar-p (ty) (member (ct-kind ty) '(:int :float :pointer)))
(defun %ct-aggregate-p (ty) (member (ct-kind ty) '(:struct :union :array)))
(defun %ct-record-p (ty) (member (ct-kind ty) '(:struct :union)))
(defun %ct-void-p (ty) (eq (ct-kind ty) :void))
(defun %ct-function-p (ty) (eq (ct-kind ty) :function))
(defun %ct-bool-p (ty) (and (eq (ct-kind ty) :int) (eql (ct-rank ty) 0)))
(defun %ct-char-like-p (ty) (and (eq (ct-kind ty) :int) (eql (ct-size ty) 1)))
(defun %ct-void-pointer-p (ty) (and (%ct-pointer-p ty) (%ct-void-p (ct-target ty))))

(defun %ct-unqualified (ty) (if (ct-const ty) (let ((c (%copy-ctype ty))) (setf (ct-const c) nil) c) ty))
(defun %ct-const-version (ty) (if (ct-const ty) ty (let ((c (%copy-ctype ty))) (setf (ct-const c) t) c)))

(defun %ct-same (a b)
  "True when the types A and B are compatible (qualifiers ignored)."
  (or (eq a b)
      (and (eq (ct-kind a) (ct-kind b))
           (case (ct-kind a)
             (:void t)
             (:int (and (eql (ct-size a) (ct-size b)) (eq (ct-signed a) (ct-signed b)) (eql (ct-rank a) (ct-rank b))
                        (or (string= (ct-name a) (ct-name b)) (not (equal (ct-name a) "char")) (not (equal (ct-name b) "char")))))
             (:float (eql (ct-rank a) (ct-rank b)))
             (:pointer (%ct-same (ct-target a) (ct-target b)))
             (:array (and (or (null (ct-count a)) (null (ct-count b)) (eql (ct-count a) (ct-count b))) (%ct-same (ct-elem a) (ct-elem b))))
             ((:struct :union) (eq (ct-fields a) (ct-fields b)))
             (:class (eq (ct-elem a) (ct-elem b)))
             (:function (and (%ct-same (ct-result a) (ct-result b))
                             (or (not (ct-prototype a)) (not (ct-prototype b))
                                 (and (= (length (ct-params a)) (length (ct-params b))) (eq (ct-variadic a) (ct-variadic b))
                                      (every #'%ct-same (ct-params a) (ct-params b))))))
             (t nil)))))

(defun %ct-int-range (ty)
  "(values lo hi) of the integer type TY."
  (let ((bits (* 8 (ct-size ty))))
    (cond ((%ct-bool-p ty) (values 0 1))
          ((ct-signed ty) (values (- (ash 1 (- bits 1))) (- (ash 1 (- bits 1)) 1)))
          (t (values 0 (- (ash 1 bits) 1))))))

(defun %ct-wrap-fn (ty)
  "The run-time function that brings an integer into the range of the integer type TY."
  (ecase (ct-size ty)
    (1 (if (ct-signed ty) '%cr-s8 '%cr-u8)) (2 (if (ct-signed ty) '%cr-s16 '%cr-u16))
    (4 (if (ct-signed ty) '%cr-s32 '%cr-u32)) (8 (if (ct-signed ty) '%cr-s64 '%cr-u64))))

(defun %ct-desc (ty)
  "The run-time description of objects of type TY (see 20-c-runtime.lisp)."
  (case (ct-kind ty)
    (:int (if (%ct-bool-p ty) :bool
              (ecase (ct-size ty)
                (1 (if (ct-signed ty) :i8 :u8)) (2 (if (ct-signed ty) :i16 :u16))
                (4 (if (ct-signed ty) :i32 :u32)) (8 (if (ct-signed ty) :i64 :u64)))))
    (:float (if (= (ct-size ty) 4) :f32 :f64))
    (:pointer :ptr)
    (:array (list :array (or (ct-count ty) 0) (%ct-desc (ct-elem ty))))
    ((:struct :union) (list* (ct-kind ty) (and (ct-tag ty) (intern (ct-tag ty) "KEYWORD")) (or (ct-size ty) 0)
                             (mapcar (lambda (f) (%ct-desc (cfield-type f))) (ct-fields ty))))
    (t :i64)))

(defun %ct-integer-promote (ty)
  (if (and (eq (ct-kind ty) :int) (< (ct-rank ty) 3)) +ct-int+ ty))

(defun %ct-usual-arithmetic (a b)
  "The common type of the usual arithmetic conversions of A and B."
  (cond ((or (%ct-float-p a) (%ct-float-p b))
         (let ((ra (if (%ct-float-p a) (ct-rank a) 0)) (rb (if (%ct-float-p b) (ct-rank b) 0)))
           (if (>= ra rb) (if (%ct-float-p a) (%ct-unqualified a) b) (%ct-unqualified b))))
        (t (let ((a (%ct-integer-promote a)) (b (%ct-integer-promote b)))
             (cond ((and (= (ct-rank a) (ct-rank b)) (eq (ct-signed a) (ct-signed b))) (%ct-unqualified a))
                   ((eq (ct-signed a) (ct-signed b)) (%ct-unqualified (if (> (ct-rank a) (ct-rank b)) a b)))
                   (t (let ((u (if (ct-signed a) b a)) (s (if (ct-signed a) a b)))
                        (cond ((>= (ct-rank u) (ct-rank s)) (%ct-unqualified u))
                              ((> (ct-size s) (ct-size u)) (%ct-unqualified s))
                              (t (%ct-unsigned-of s))))))))))

(defun %ct-unsigned-of (s)
  (case (ct-rank s) (3 +ct-uint+) (4 +ct-ulong+) (5 +ct-ullong+) (2 +ct-ushort+) (t +ct-uchar+)))

(defun %ct-size-of (ty node)
  (case (ct-kind ty)
    (:function (%cc-error node "sizeof cannot be applied to a function"))
    (:class (%cc-error node "sizeof cannot be applied to ~A: objects are not C memory" (%ct-describe ty)))
    (:void 1)
    (t (or (and (or (not (%ct-record-p ty)) (ct-complete ty)) (ct-size ty))
           (%cc-error node "sizeof cannot be applied to the incomplete type ~A" (%ct-describe ty))))))

;;; ---- compilation state ------------------------------------------------------------------------------------------

(defvar *cc-package* nil)
(defvar *cc-errors* nil)
(defvar *cc-warnings* nil)
(defvar *cc-source* "")
(defvar *cc-line-starts* nil)
(defvar *cc-file* nil)
(defvar *cc-unit* "unit" "The name of the translation unit (for static names).")
(defvar *cc-temp* 0)
(defvar *cc-constant* nil "True while a constant expression is compiled.")
(defvar *cc-fn* nil "The CFNINFO of the function being compiled, or NIL at file scope.")
(defvar *cc-top-forms* nil "Forms collected for the top level of the unit while it is compiled (in reverse).")
(defvar *cc-lisp-functions* nil "An alist (C name . Lisp symbol) from #pragma lisp.")

(defstruct (cenv (:constructor %make-cenv (parent &optional kind)) (:copier nil))
  parent kind (table (make-hash-table :test 'equal)))

(defstruct (cfninfo (:copier nil))
  name sym type labels (locals nil) (typed nil) cells visible-labels in-loop in-switch node
  method)                               ; for a method: (generic-entry qualifier), for call_next_method

(defun %cc-line-of (offset)
  "(values line column) of the byte OFFSET in the source being compiled."
  (let* ((v *cc-line-starts*) (lo 0) (hi (- (length v) 1)))
    (if (or (null v) (null offset)) (values 1 1)
        (progn
          (loop (when (>= lo hi) (return))
                (let ((mid (ceiling (+ lo hi) 2))) (if (<= (svref v mid) offset) (setq lo mid) (setq hi (- mid 1)))))
          (values (+ lo 1) (+ 1 (- offset (svref v lo))))))))

(defun %cc-condition (node warning fmt args)
  (let ((start (if (consp node) (cnode-start node) 0)) (end (if (consp node) (cnode-end node) 0)))
    (multiple-value-bind (line col) (%cc-line-of start)
      (make-condition 'c-syntax-error :message (apply #'format nil fmt args) :start start :end (max end (+ start 1))
                                      :line line :col col :file *cc-file* :warning warning))))

(defun %cc-error (node fmt &rest args) (error (%cc-condition node nil fmt args)))
(defun %cc-warn (node fmt &rest args) (push (%cc-condition node t fmt args) *cc-warnings*) nil)

(defmacro %cc-collecting (&body body)
  "Run BODY; a compile error is recorded and BODY's value is NIL."
  `(handler-case (progn ,@body)
     (c-syntax-error (c) (push c *cc-errors*) nil)))

(defun %cc-sym (name &optional suffix)
  "The Lisp symbol for the C NAME (with <-SUFFIX) in the target package."
  (intern (if suffix (%string-concat name "<-" suffix) name) *cc-package*))

(defun %cc-local-sym (name)
  (setq *cc-temp* (+ *cc-temp* 1))
  (intern (format nil "~A.~D" name *cc-temp*) *cc-package*))

(defun %cc-temp (base)
  (setq *cc-temp* (+ *cc-temp* 1))
  (intern (format nil "%~A~D" base *cc-temp*) *cc-package*))

(defun %cc-lookup (env name)
  (loop
    (when (null env) (return nil))
    (multiple-value-bind (e found) (gethash name (cenv-table env))
      (when found (return e)))
    (setq env (cenv-parent env))))

(defun %cc-file-scope (env) (loop (if (or (null (cenv-parent env)) (eq (cenv-kind env) :file)) (return env) (setq env (cenv-parent env)))))

(defun %cc-define (env name entry node)
  (multiple-value-bind (old found) (gethash name (cenv-table env))
    (when found
      (unless (%cc-redeclaration-ok old entry)
        (%cc-error node "~A is already declared in this scope~@[ (as ~A)~]" name
                   (case (car old) (:typedef "a type") (:const "an enumeration constant") (t nil))))))
  (setf (gethash name (cenv-table env)) entry))

(defun %cc-redeclaration-ok (old new)
  (or (and (eq (car old) :func) (eq (car new) :func))
      (and (eq (car old) :var) (eq (car new) :var) (member (fourth old) '(:global :builtin)) (member (fourth new) '(:global :builtin)))
      (and (eq (car old) :typedef) (eq (car new) :typedef) (%ct-same (cadr old) (cadr new)))))

(defun %cc-tag-key (name) (%string-concat "tag " name))

;;; ---- constant expressions -------------------------------------------------------------------------------------

(defun %cc-constant (node env)
  "Evaluate the integer constant expression NODE: (values value type)."
  (multiple-value-bind (form type) (let ((*cc-constant* t)) (%cc-expr node env))
    (unless (%ct-arith-p type) (%cc-error node "An integer constant expression is expected, not ~A" (%ct-describe type)))
    (let ((v (handler-case (eval form)
               (error (e) (%cc-error node "Not a constant expression: ~A" e)))))
      (unless (integerp v) (%cc-error node "An integer constant is expected, not ~A" v))
      (values v type))))

;;; ---- types from declarations --------------------------------------------------------------------------------

(defun %cc-specs-type (specs env node)
  "The type named by the type specifiers of SPECS (a CSPECS)."
  (let* ((types (cspecs-types specs)) (kws (remove-if-not #'keywordp types)) (others (remove-if #'keywordp types))
         (ty
           (cond
             (others
              (when (or kws (cdr others)) (%cc-error node "Two types in one declaration"))
              (let ((o (car others)))
                (case (car o)
                  (:typedef (let ((e (%cc-lookup env (cadr o))))
                              (unless (and e (eq (car e) :typedef)) (%cc-error node "~A is not a type" (cadr o)))
                              (cadr e)))
                  (:struct-spec (%cc-struct-type o env))
                  (:enum-spec (%cc-enum-type o env))
                  (:class-spec (%cc-class-type o env)))))
             (t (flet ((n (k) (count k kws)))
                  (let ((longs (n :long)) (sign (cond ((> (n :unsigned) 0) :unsigned) ((> (n :signed) 0) :signed))))
                    (when (and (> (n :unsigned) 0) (> (n :signed) 0)) (%cc-error node "Both signed and unsigned"))
                    (when (or (> (n :unsigned) 1) (> (n :signed) 1) (> (n :short) 1) (> longs 2) (> (n :int) 1) (> (n :char) 1))
                      (%cc-error node "Repeated type specifier"))
                    (cond
                      ((> (n :void) 0) (if (= (length kws) 1) +ct-void+ (%cc-error node "Invalid combination with void")))
                      ((> (n :bool) 0) (if (= (length kws) 1) +ct-bool+ (%cc-error node "Invalid combination with _Bool")))
                      ((> (n :float) 0) (if (= (length kws) 1) +ct-float+ (%cc-error node "Invalid combination with float")))
                      ((> (n :double) 0)
                       (cond ((= (length kws) 1) +ct-double+) ((and (= longs 1) (= (length kws) 2)) +ct-ldouble+)
                             (t (%cc-error node "Invalid combination with double"))))
                      ((> (n :char) 0)
                       (when (or (> longs 0) (> (n :short) 0) (> (n :int) 0)) (%cc-error node "Invalid combination with char"))
                       (case sign (:unsigned +ct-uchar+) (:signed +ct-schar+) (t +ct-char+)))
                      ((> (n :short) 0)
                       (when (> longs 0) (%cc-error node "Both short and long"))
                       (if (eq sign :unsigned) +ct-ushort+ +ct-short+))
                      ((= longs 2) (if (eq sign :unsigned) +ct-ullong+ +ct-llong+))
                      ((= longs 1) (if (eq sign :unsigned) +ct-ulong+ +ct-long+))
                      (t (if (eq sign :unsigned) +ct-uint+ +ct-int+)))))))))
    (if (member :const (cspecs-quals specs)) (%ct-const-version ty) ty)))

(defun %cc-struct-type (node env)
  (destructuring-bind (kind tag members defined) (cnode-args node)
    (let* ((key (and tag (%cc-tag-key tag)))
           (here (and key (gethash key (cenv-table env))))
           (found (and key (or here (%cc-lookup env key)))))
      (when (and found (not (eq (ct-kind (cadr found)) kind)))
        (if (or here (not defined))
            (%cc-error node "~A was declared as ~(~A~), not ~(~A~)" tag (ct-kind (cadr found)) kind)
            (setq found nil)))
      (cond
        ((not defined)
         (if found (cadr found)
             (let ((ty (%mk-ct kind :tag tag :complete nil :align 1)))
               (setf (gethash key (cenv-table (if (eq (cenv-kind env) :params) (%cc-file-scope env) env))) (list :tag ty))
               ty)))
        (t
         (let ((ty (if (and here (not (ct-complete (cadr here)))) (cadr here) (%mk-ct kind :tag tag :complete nil :align 1))))
           (when (and here (ct-complete (cadr here))) (%cc-error node "~(~A~) ~A is defined twice" kind tag))
           (when key (setf (gethash key (cenv-table env)) (list :tag ty)))
           (%cc-layout-record ty members env)
           ty))))))

(defun %cc-layout-record (ty members env)
  "Compute the fields, size and alignment of the struct or union type TY from its MEMBERS."
  (let ((fields nil) (offset 0) (align 1) (size 0) (index 1) (bit-pos nil) (unit 0) (unionp (eq (ct-kind ty) :union)))
    (dolist (m members)
      (destructuring-bind (specs d width) (cnode-args m)
        (let ((base (%cc-specs-type specs env m)))
          (when (null d) (%cc-error m "Anonymous struct and union members are not supported; give the member a name"))
          (multiple-value-bind (name mty) (%cc-apply-declarator d base env)
            (when (and name (find name fields :key #'cfield-name :test #'string=)) (%cc-error m "The member ~A is declared twice" name))
            (when (eq (ct-kind mty) :function) (%cc-error m "A member cannot be a function"))
            (%cc-no-object-value mty m "a member")
            (when (and (%ct-record-p mty) (not (ct-complete mty))) (%cc-error m "The member ~A has the incomplete type ~A" name (%ct-describe mty)))
            (let ((bits (and width (%cc-constant width env))) (msize (or (ct-size mty) 0)) (malign (or (ct-align mty) 1)))
              (when bits
                (unless (%ct-integer-p mty) (%cc-error m "A bit-field must have an integer type"))
                (when (or (< bits 0) (> bits (* 8 msize))) (%cc-error m "The bit-field width ~D is invalid" bits))
                (when (and name (= bits 0)) (%cc-error m "A named bit-field cannot have width 0")))
              (setq align (max align malign))
              (flet ((add (off) (when name (push (make-cfield :name name :type mty :index index :offset off :bits bits) fields)
                                  (setq index (+ index 1)))))
                (cond
                  (unionp (add 0) (setq size (max size msize)))
                  ((and bits (= bits 0)) (setq bit-pos nil))
                  ((and bits bit-pos (<= (+ bit-pos bits) unit)) (add (- offset (floor unit 8))) (setq bit-pos (+ bit-pos bits)))
                  (bits (setq offset (* malign (ceiling offset malign))) (add offset)
                        (setq bit-pos bits unit (* 8 msize) offset (+ offset msize)))
                  (t (setq bit-pos nil offset (* malign (ceiling offset malign))) (add offset) (setq offset (+ offset msize))))))))))
    (setf (ct-fields ty) (nreverse fields) (ct-align ty) align
          (ct-size ty) (* align (ceiling (if unionp size offset) align)) (ct-complete ty) t)
    ty))

(defun %cc-enum-type (node env)
  (destructuring-bind (tag items defined) (cnode-args node)
    (let* ((key (and tag (%cc-tag-key tag))) (found (and key (%cc-lookup env key))))
      (if (not defined)
          (if found (cadr found) (let ((ty (%cc-enum-ct tag))) (when key (setf (gethash key (cenv-table env)) (list :tag ty))) ty))
          (let ((ty (%cc-enum-ct tag)) (next 0))
            (when key (setf (gethash key (cenv-table env)) (list :tag ty)))
            (dolist (it items ty)
              (destructuring-bind (name vnode) (cnode-args it)
                (when vnode (setq next (%cc-constant vnode env)))
                (unless (<= -2147483648 next 4294967295) (%cc-error it "The value ~D of ~A does not fit in an int" next name))
                (%cc-define env name (list :const next +ct-int+) it)
                (setq next (+ next 1)))))))))

(defun %cc-enum-ct (tag)
  (let ((ty (%copy-ctype +ct-int+))) (setf (ct-name ty) (if tag (format nil "enum ~A" tag) "enum")) ty))

(defun %cc-apply-declarator (d base env)
  "(values name type) for the declarator D applied to the type BASE."
  (case (car d)
    (:dname (values (cnode-arg d 0) base))
    (:dabstract (values nil base))
    (:dpointer (destructuring-bind (quals inner) (cnode-args d)
                 (when (eq (ct-kind base) :void) nil)
                 (%cc-apply-declarator inner (%ct-pointer base (member :const quals)) env)))
    (:darray (destructuring-bind (size inner) (cnode-args d)
               (when (eq (ct-kind base) :function) (%cc-error d "An array of functions is not allowed"))
               (when (eq (ct-kind base) :void) (%cc-error d "An array of void is not allowed"))
               (%cc-no-object-value base d "an array element")
               (when (and (%ct-record-p base) (not (ct-complete base))) (%cc-error d "An array of the incomplete type ~A" (%ct-describe base)))
               (let ((n (and size (multiple-value-bind (v) (%cc-constant size env) v))))
                 (when (and n (< n 0)) (%cc-error d "The array size ~D is negative" n))
                 (let ((ty (%ct-array base n)))
                   (when (and n (or (> n 64000000) (> (or (ct-size ty) 0) 512000000)))
                     (%cc-error d "The array ~:[~;of ~:*~D elements ~]is too large (more than 64 million elements or 512 MB)" n))
                   (%cc-apply-declarator inner ty env)))))
    (:dfunc (destructuring-bind (params variadic inner) (cnode-args d)
              (when (member (ct-kind base) '(:function :array)) (%cc-error d "A function cannot return ~A" (%ct-describe base)))
              (%cc-no-object-value base d "a result")
              (%cc-apply-declarator inner (%cc-function-type base params variadic env d) env)))
    (t (%cc-error d "Bad declarator"))))

(defun %cc-no-object-value (ty node what)
  "Objects are handled through pointers only: signal an error when TY is a class used as the type of WHAT."
  (when (eq (ct-kind ty) :class)
    (%cc-error node "~A cannot have the type ~A: objects are used through pointers (~A *)" (%string-capitalize-first what) (%ct-describe ty) (ct-tag ty))))

(defun %string-capitalize-first (s) (if (> (length s) 0) (%string-concat (string-upcase (subseq s 0 1)) (subseq s 1)) s))

(defun %cc-param-adjust (ty)
  "Array and function parameter types become pointers."
  (case (ct-kind ty)
    (:array (%ct-pointer (ct-elem ty)))
    (:function (%ct-pointer ty))
    (t ty)))

(defun %cc-function-type (result params variadic env node)
  (cond
    ((eq params :none) (%mk-ct :function :result result :params nil :prototype nil :size 1 :align 1))
    ((and (consp params) (eq (car params) :ids)) (%mk-ct :function :result result :params nil :prototype nil :size 1 :align 1))
    (t (let ((penv (%make-cenv env :params)))
         (%mk-ct :function :result result :variadic variadic :prototype t :size 1 :align 1
                           :params (mapcar (lambda (p)
                                             (destructuring-bind (specs d) (cnode-args p)
                                               (let ((ty (%cc-param-adjust (nth-value 1 (%cc-apply-declarator d (%cc-specs-type specs penv p) penv)))))
                                                 (when (%ct-void-p ty) (%cc-error p "A parameter cannot have type void"))
                                                 (%cc-no-object-value ty p "a parameter")
                                                 ty)))
                                           params))))))

(defun %cc-typename-type (tn env)
  "The type of a type name (:TYPENAME s e specs declarator)."
  (destructuring-bind (specs d) (cnode-args tn)
    (nth-value 1 (%cc-apply-declarator d (%cc-specs-type specs env tn) env))))
