;;;; 35-pascal-clos.lisp -- the Pascal Tool Kit: objects (classes, generic functions and methods), after %include clos.
;;;;
;;;; %include clos (built in: no file is read) makes class, generic, method, inherited, is and as reserved words for
;;;; the rest of the text and predeclares the type OBJECT and the function CLASSNAME.  Everything compiles into CLOS,
;;;; through the forms of lisp/tools/30-language-clos.lisp:
;;;;
;;;;   TYPE shape = CLASS name : lispobject END;          (defclass shape () ((name :initarg :name)))
;;;;        circle = CLASS (shape) r : real := 1.0 END;    (defclass circle (shape) ((r :initarg :r :initform 1d0)))
;;;;   GENERIC FUNCTION area (s : shape) : real;           (defgeneric area<-p (s))
;;;;   METHOD FUNCTION area (c : circle) : real;           (defmethod area<-p ((c circle)) ...)
;;;;   METHOD PROCEDURE show (s : shape); BEFORE; ...      (defmethod show<-p :before ((s shape)) ...)
;;;;   new(c), c := new(circle)                            (make-instance 'circle)
;;;;   inherited, inherited(s, n + 1)                      (call-next-method), (call-next-method s (+ n 1))
;;;;   s is circle, s as circle                            (typep s 'circle), a checked conversion
;;;;
;;;; A class is a type of kind :CLASS: NAME its Pascal name, TAG its Lisp class name, PARAMS its superclasses, FIELDS
;;;; its own slots as (NAME slot-symbol type), TARGET :DEFINED once its fields are known (a class may be declared
;;;; first with CLASS; alone).  Objects are Lisp instances and class types are reference types, as in Object Pascal: a
;;;; variable holds an object (or nil), assignment shares it, and c.r reaches a slot.  A slot read before it has a value
;;;; is an error, as an undefined variable is; a conversion to a subclass needs AS, which is checked at run time.

(in-package :cl)

(defparameter +pt-object-class+ (%mk-type :class :name "object" :tag t :target :defined)
  "The root class OBJECT: any object (or Lisp value) is one.")

(defun %pclass-complete-p (c) (eq (pt-target c) :defined))
(defun %pclass-root-p (c) (eq (pt-tag c) t))

(defun %pclass-subclass-p (a b)
  "True when the class A is B or inherits from it."
  (or (eq a b) (%pclass-root-p b) (eq (pt-tag a) (pt-tag b))
      (some (lambda (s) (%pclass-subclass-p s b)) (pt-params a))))

(defun %pclos-error (fmt &rest args)
  "The error function the run-time operations get: a Pascal run-time error, Lisp names shown in lower case as
Pascal's names are."
  ;; Pascal says nil where C says null
  (when (search "the object pointer is null" fmt) (setq fmt "~A: the object is nil"))
  (apply #'%perror fmt (mapcar (lambda (a) (cond ((and (symbolp a) a (not (eq a t))) (string-downcase (symbol-name a)))
                                                 ((stringp a) (string-downcase a))
                                                 (t a)))
                               args)))

;;; ---- class declarations ----------------------------------------------------------------------------------------

(defun %pc-class-type (name node env decl)
  "The class NAME = CLASS ... END (or a forward CLASS;) of a TYPE section: declares it in ENV and returns its type."
  (destructuring-bind (supers fields defined) (pnode-args node)
    (unless (member (penv-kind env) '(:program :unit :unit-impl))
      (%pc-error decl "A class must be declared in the TYPE section of a program or a unit, not inside a routine"))
    (let* ((old (gethash name (penv-table env)))
           (ty (cond ((and old (eq (car old) :type) (eq (pt-kind (cadr old)) :class) (not (%pclass-complete-p (cadr old))))
                      (cadr old))         ; the definition of a class declared before with CLASS;
                     (old (%pc-error decl "~A is already declared in this scope" (string-downcase name)))
                     (t (let ((ty (%mk-type :class :name (string-downcase name) :tag (%psym name))))
                          (%pc-define env name (list :type ty) decl)
                          ty)))))
      (when defined (%pc-define-class ty supers fields env decl))
      ty)))

(defun %pc-define-class (ty supers fields env decl)
  "Lay out the class TY: its superclasses and slots.  An error in one of them is recorded and the class is defined
without it, so its uses do not report the class as undefined."
  (let ((super-types nil) (inherited nil) (slots nil) (forms nil))
    (dolist (sname supers)
      (%pc-collecting
        (let ((e (%pc-lookup env sname)))
          (unless (and e (eq (car e) :type) (eq (pt-kind (cadr e)) :class))
            (%pc-error decl "The superclass ~A is not a class" (string-downcase sname)))
          (let ((c (cadr e)))
            (unless (%pclass-complete-p c) (%pc-error decl "The superclass ~A is declared but not defined" (pt-name c)))
            (when (%pclass-subclass-p c ty) (%pc-error decl "~A cannot inherit from itself" (pt-name ty)))
            (when (member c super-types) (%pc-error decl "The superclass ~A is given twice" (pt-name c)))
            (unless (%pclass-root-p c) (push c super-types))))))
    (setq super-types (nreverse super-types))
    ;; slots of one name from different superclasses are one slot in CLOS: their types must agree
    (dolist (c super-types)
      (dolist (f (%pclass-all-slots c decl))
        (let ((other (assoc (car f) inherited :test #'string=)))
          (cond ((null other) (push f inherited))
                ((not (%pt-same (caddr other) (caddr f)))
                 (%pc-collecting (%pc-error decl "~A inherits the field ~A as both ~A and ~A" (pt-name ty) (string-downcase (car f))
                                            (%pt-describe (caddr other)) (%pt-describe (caddr f)))))))))
    (dolist (f fields)
      (%pc-collecting
        (destructuring-bind (names tnode init) (pnode-args f)
          (let ((sty (%pc-type tnode env)))
            (when (eq (pt-kind sty) :file) (%pc-error f "A field of a class cannot be a file"))
            (let ((iform (cond (init (multiple-value-bind (x xt) (%pc-expr init env) (%pc-coerce x xt sty init (%pc-fresh-p init))))
                               ((or *pc-zero* (%pt-structured-p sty)) (%pc-local-init sty *pc-zero*))
                               (t :none))))
              (dolist (n names)
                (when (assoc n slots :test #'string=) (%pc-error f "The field ~A is declared twice" (string-downcase n)))
                ;; redeclaring an inherited field gives it a new initial value, not a new type
                (let ((up (assoc n inherited :test #'string=)))
                  (when (and up (not (%pt-same (caddr up) sty)))
                    (%pc-error f "The field ~A is ~A in a superclass of ~A; a subclass may give it a new initial value but not a new type"
                               (string-downcase n) (%pt-describe (caddr up)) (pt-name ty))))
                (push (list n (%psym n) sty) slots)
                (push (list (%psym n) (intern n "KEYWORD") iform) forms)))))))
    (setf (pt-params ty) super-types (pt-fields ty) (nreverse slots) (pt-target ty) :defined)
    (push (lclos-defclass-form (pt-tag ty) (mapcar #'pt-tag super-types) (nreverse forms)) *pc-class-forms*)
    ty))

(defun %pclass-all-slots (ty node)
  "The slots (name symbol type) of the class TY, inherited ones first, one per name."
  (unless (%pclass-complete-p ty) (%pc-error node "The class ~A is declared but not defined" (pt-name ty)))
  (let ((acc nil))
    (labels ((walk (c) (dolist (s (pt-params c)) (walk s))
               (dolist (f (pt-fields c)) (unless (assoc (car f) acc :test #'string=) (push f acc)))))
      (walk ty))
    (nreverse acc)))

(defun %pclass-find-slot (ty name node)
  (or (assoc name (%pclass-all-slots ty node) :test #'string=)
      (%pc-error node "The class ~A has no field ~A" (pt-name ty) (string-downcase name))))

;;; ---- slots ----------------------------------------------------------------------------------------------------

(defun %pc-slot-access (obj sym type what)
  "The place for the slot SYM of the object OBJ (a form): (values reader writer type)."
  (values `(lclos-slot ,obj ',sym ,what '%pclos-error)
          (lambda (v) `(lclos-set-slot ,obj ',sym ,v ,what '%pclos-error))
          type))

(defun %pc-object-field (node reader type)
  "obj.field, READER being the form for the object, of the class TYPE."
  (let ((f (%pclass-find-slot type (cadr (pnode-args node)) node))
        (obj (%pc-check-read reader type (%pc-designator-name (car (pnode-args node))))))
    (%pc-slot-access obj (cadr f) (caddr f) (string-downcase (%pc-designator-name node)))))

;;; ---- conversions and tests ---------------------------------------------------------------------------------------

(defun %pc-coerce-object (form from to node)
  "FORM (of type FROM) assigned to a variable of the class TO: a subclass converts to its superclasses; the other
way needs AS."
  (case (pt-kind from)
    (:nil form)
    (:class (cond ((%pclass-subclass-p from to) form)
                  ((%pclass-subclass-p to from)
                   (%pc-error node "Type mismatch: ~A is not always ~A; convert it with AS (x as ~A), which is checked when the program runs"
                              (%pt-describe from) (%pt-describe to) (%pt-describe to)))
                  (t (%pc-error node "Type mismatch: ~A cannot be assigned to ~A (the classes are not related)" (%pt-describe from) (%pt-describe to)))))
    (:lispobject (if (%pclass-root-p to) form `(lclos-cast ,form ',(pt-tag to) ,(format nil "The conversion to ~A" (pt-name to)) '%pclos-error)))
    (t (%pc-error node "Type mismatch: ~A cannot be assigned to ~A" (%pt-describe from) (%pt-describe to)))))

(defun %pc-objects-comparable-p (a b)
  (or (not (eq (pt-kind a) :class)) (not (eq (pt-kind b) :class)) (%pclass-subclass-p a b) (%pclass-subclass-p b a)))

(defun %pc-class-named (name env node)
  (let ((e (%pc-lookup env name)))
    (unless (and e (eq (car e) :type) (eq (pt-kind (cadr e)) :class)) (%pc-error node "~A is not a class" (string-downcase name)))
    (cadr e)))

(defun %pc-object-operand (x env node what)
  "(values form type) of the object expression X."
  (multiple-value-bind (f ty) (%pc-expr x env)
    (unless (member (pt-kind ty) '(:class :lispobject :nil)) (%pc-error node "~A needs an object, not ~A" what (%pt-describe ty)))
    (values f ty)))

(defun %pc-is (node env)
  "x IS c: true when the object x is of the class c or a subclass of it."
  (destructuring-bind (x cname) (pnode-args node)
    (let ((c (%pc-class-named cname env node)))
      (multiple-value-bind (f ty) (%pc-object-operand x env node "IS")
        (declare (ignore ty))
        (values (if (%pclass-root-p c) `(lclos-instance-p ,f) `(typep ,f ',(pt-tag c))) +pt-boolean+)))))

(defun %pc-as (node env)
  "x AS c: x converted to the class c, checked when the program runs (nil stays nil)."
  (destructuring-bind (x cname) (pnode-args node)
    (let ((c (%pc-class-named cname env node)))
      (multiple-value-bind (f ty) (%pc-object-operand x env node "AS")
        (cond ((or (%pclass-root-p c) (and (eq (pt-kind ty) :class) (%pclass-subclass-p ty c))) (values f c))
              ((and (eq (pt-kind ty) :class) (not (%pclass-subclass-p c ty)))
               (%pc-error node "~A AS ~A always fails: the classes are not related" (%pt-describe ty) (pt-name c)))
              (t (values `(lclos-cast ,f ',(pt-tag c) ,(format nil "~A as ~A" (string-downcase (%pc-designator-name x)) (pt-name c)) '%pclos-error)
                         c)))))))

;;; ---- objects, NEW and CLASSNAME ------------------------------------------------------------------------------------

(defun %pc-make-object-form (c node)
  (when (%pclass-root-p c) (%pc-error node "OBJECT is the root class; make an object of a class you declare"))
  (unless (%pclass-complete-p c) (%pc-error node "The class ~A is declared but not defined" (pt-name c)))
  `(make-instance ',(pt-tag c)))

(defun %pc-new-object (node args env)
  "new(c), c a class, as a function: a new object, its fields at their initial values."
  (unless (and (= (length args) 1) (eq (pnode-kind (car args)) :id))
    (%pc-error node "new as a function needs a class: new(circle)"))
  (let ((c (%pc-class-named (car (pnode-args (car args))) env node)))
    (values (%pc-make-object-form c node) c)))

(defun %pc-classname-form (x env)
  (let ((f (%pc-object-operand x env x "classname")))
    `(string-downcase (lclos-class-name (lclos-object ,f "classname" '%pclos-error)))))

;;; ---- generic functions and methods ---------------------------------------------------------------------------------

(defun %pc-flat-params (params node)
  "The parameters of a routine, one entry per name: (mode type), MODE :VALUE, :VAR, :PROC or :FUNC."
  (let ((out nil))
    (dolist (p params (nreverse out))
      (case (car p)
        ((:value :var) (dolist (n (cadr p)) (push (list (car p) (caddr p) n) out)))
        ((:proc :func) (push (list (car p) nil (cadr p)) out))
        (t (%pc-error node "A generic function cannot have conformant array parameters"))))))

(defun %pc-defgeneric-form (ri node)
  (let ((flat (%pc-flat-params (prinfo-params ri) node)))
    (when (null flat) (%pc-error node "The generic ~(~A~) ~A needs a parameter to choose its method by" (prinfo-kind ri) (string-downcase (prinfo-name ri))))
    (lclos-defgeneric-form (prinfo-lisp-sym ri) (mapcar (lambda (p) (%psym (caddr p))) flat))))

(defun %pc-method (r env)
  "The DEFMETHOD of the method R, for the generic function of its name declared in ENV."
  (destructuring-bind (kind name params result directive qualifier body) (pnode-args r)
    (declare (ignore directive body))
    (let* ((lname (string-downcase name)) (e (%pc-lookup env name)) (g (and e (eq (car e) :routine) (cadr e))))
      (unless (and g (eq (prinfo-directive g) :generic))
        (%pc-error r "~A is not a generic function: declare it first, as in GENERIC ~:@(~A~) ~A (...)" lname kind lname))
      (unless (eq kind (prinfo-kind g))
        (%pc-error r "~A is a generic ~(~A~), so its methods are ~(~A~)s too" lname (prinfo-kind g) (prinfo-kind g)))
      (let* ((ps (%pc-params params env r)) (rt (and result (%pc-type result env)))
             (mflat (%pc-flat-params ps r)) (gflat (%pc-flat-params (prinfo-params g) r)) (i 0))
        (unless (= (length mflat) (length gflat))
          (%pc-error r "The method takes ~D parameter~:P; the generic ~(~A~) ~A takes ~D" (length mflat) kind lname (length gflat)))
        (when (eq kind :function)
          (unless (and rt (%pt-same rt (prinfo-result g)))
            (%pc-error r "The method must return ~A, as the generic function ~A does" (%pt-describe (prinfo-result g)) lname)))
        (let* ((specializers
                 (mapcar (lambda (m gp)
                           (setq i (+ i 1))
                           (unless (eq (car m) (car gp))
                             (%pc-error r "Parameter ~D of the method is a ~(~A~) parameter; the generic function's is a ~(~A~) parameter" i (car m) (car gp)))
                           (let ((mt (cadr m)) (gt (cadr gp)))
                             (cond ((member (car m) '(:proc :func)) t)
                                   ((and (eq (car m) :value) (eq (pt-kind mt) :class) (eq (pt-kind gt) :class))
                                    (unless (%pclass-complete-p mt) (%pc-error r "The class ~A is declared but not defined" (pt-name mt)))
                                    (unless (%pclass-subclass-p mt gt)
                                      (%pc-error r "Parameter ~D of the method is ~A, which is not ~A or a subclass of it" i (%pt-describe mt) (%pt-describe gt)))
                                    (if (%pclass-root-p mt) t (pt-tag mt)))
                                   ((%pt-same mt gt) t)
                                   (t (%pc-error r "Parameter ~D of the method has the type ~A; the generic function's has ~A" i (%pt-describe mt) (%pt-describe gt))))))
                         mflat gflat))
               ;; before and after methods are procedures: CLOS ignores their values
               (proc-like (member qualifier '(:before :after)))
               (mri (make-prinfo :name name :kind (if proc-like :procedure kind) :params ps :result (if proc-like nil rt)
                                 :lisp-sym (prinfo-lisp-sym g) :node r :defined t :generic g))
               (def (let ((*pc-method* (list g qualifier))) (%pc-routine-body mri env))))
          (lclos-defmethod-form (prinfo-lisp-sym g) qualifier (car def) specializers (cons 'progn (cdr def))))))))

(defun %pc-inherited (node env)
  "INHERITED [(args)] in a method: the next method: (values form result-type)."
  (let ((m *pc-method*) (args (car (pnode-args node))))
    (unless m (%pc-error node "INHERITED is used outside a method"))
    (when (member (cadr m) '(:before :after))
      (%pc-error node "INHERITED cannot be used in a ~(~A~) method" (cadr m)))
    (let ((g (car m)))
      (if (eq args :same)
          (values '(call-next-method) (prinfo-result g))
          (multiple-value-bind (call ty) (%pc-call g args node env)
            (values (cons 'call-next-method (cdr call)) ty))))))
