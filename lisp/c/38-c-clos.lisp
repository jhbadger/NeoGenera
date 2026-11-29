;;;; 38-c-clos.lisp -- the C Tool Kit: objects (classes, generic functions and methods), after #include <clos.h>.
;;;;
;;;; <clos.h> holds #pragma clos, which makes class, generic and method reserved words for the rest of the
;;;; translation unit (a program that does not include it may use them as names), and defines make,
;;;; call_next_method, next_method_p, is_a and class_name.  Everything compiles into CLOS, through the forms of
;;;; lisp/tools/30-language-clos.lisp:
;;;;
;;;;   class shape { char *name; };                 (defclass |shape| () ((|name| :initarg :|name|)))
;;;;   class circle : shape { double r = 1.0; };    (defclass |circle| (|shape|) ((|r| :initarg :|r| :initform 1d0)))
;;;;   generic double area(shape *s);               (defgeneric |area| (|s|))
;;;;   method double area(circle *c) { ... }        (defmethod |area| ((c.1 |circle|)) ...)
;;;;   method before void draw(shape *s) { ... }    (defmethod |draw| :before ((s.2 |shape|)) ...)
;;;;   make(circle, .r = 2.0)                       (make-instance '|circle| :|r| 2d0)
;;;;
;;;; A class is a type of kind :CLASS: TAG its C name, ELEM its Lisp class name, PARAMS its superclasses and FIELDS
;;;; its own slots (CFIELDs whose INDEX is the slot's symbol and OFFSET its initarg).  Objects live in Lisp, not in C
;;;; memory, so they are always handled through pointers (circle *): such a pointer is the instance itself.  There is
;;;; no pointer arithmetic on them and no & of a slot; a slot read before it has a value is an error, as an unset
;;;; variable is; a conversion to a subclass needs a cast, which is checked when the program runs.  object is a
;;;; pointer to the root class, whose Lisp name is T: any object (or Lisp value) converts to it.

(in-package :cl)

(defparameter +ct-object-class+ (%mk-ct :class :tag "object" :elem t :complete t :fields nil :params nil :align 1)
  "The root class: object is a pointer to it.")

(defun %cc-class-pointer-p (ty) (and ty (eq (ct-kind ty) :pointer) (eq (ct-kind (ct-target ty)) :class)))
(defun %cc-root-class-p (c) (eq (ct-elem c) t))
(defun %cc-class-key (name) (%string-concat "class " name))

(defun %cc-lisp-object-pointer-p (ty)
  "True for void * and lispobject (<lisp.h>), the pointer types an object converts to and from."
  (and (%ct-pointer-p ty)
       (let ((tg (ct-target ty)))
         (or (%ct-void-p tg) (and (eq (ct-kind tg) :struct) (equal (ct-tag tg) "__lisp_object"))))))

(defun %cc-no-object-memory (pt node what)
  (when (%cc-class-pointer-p pt)
    (%cc-error node "~A cannot be applied to ~A: an object is not C memory (its slots are reached with ->)" what (%ct-describe pt))))

(defun %cc-subclass-p (a b)
  "True when the class A is B or inherits from it."
  (or (eq a b) (%cc-root-class-p b) (eq (ct-elem a) (ct-elem b))
      (some (lambda (s) (%cc-subclass-p s b)) (ct-params a))))

;;; ---- classes ---------------------------------------------------------------------------------------------------

(defun %cc-find-class (name env node)
  (if (string= name "object") +ct-object-class+
      (let ((e (%cc-lookup env (%cc-class-key name))))
        (unless e (%cc-error node "~A is not a class" name))
        (cadr e))))

(defun %cc-class-type (node env)
  "The class type of the class specifier NODE, defining the class when it has a member list."
  (destructuring-bind (tag supers members defined) (cnode-args node)
    (let* ((fenv (%cc-file-scope env)) (key (%cc-class-key tag)) (found (gethash key (cenv-table fenv))))
      (when (string= tag "object") (%cc-error node "object is the root class and cannot be declared again"))
      (when (and defined (not (eq env fenv))) (%cc-error node "The class ~A must be defined outside functions" tag))
      (let ((ty (if found (cadr found) (%mk-ct :class :tag tag :elem (%cc-sym tag) :complete nil :align 1))))
        (unless found
          (setf (gethash key (cenv-table fenv)) (list :tag ty))
          (%cc-define fenv tag (list :typedef ty) node))
        (when defined
          (when (ct-complete ty) (%cc-error node "The class ~A is defined twice" tag))
          (%cc-define-class ty supers members fenv node))
        ty))))

(defun %cc-all-slots (cls)
  "The slots of the class CLS, inherited ones first, one per name (a slot redeclared in a subclass to give it a new
initial value is the same slot, as in CLOS)."
  (let ((acc nil))
    (labels ((walk (c) (dolist (s (ct-params c)) (walk s))
               (dolist (f (ct-fields c))
                 (unless (find (cfield-name f) acc :key #'cfield-name :test #'string=) (push f acc)))))
      (walk cls))
    (nreverse acc)))

(defun %cc-define-class (ty supers members env node)
  "Define the class TY.  An error in a superclass or a slot is recorded and the class is defined without it, so the
rest of the unit does not report the class as undefined."
  (let ((super-types nil) (slots nil) (forms nil))
    (dolist (s supers)
      (%cc-collecting
        (let ((c (%cc-find-class s env node)))
          (unless (ct-complete c) (%cc-error node "The superclass ~A of ~A is declared but not defined" s (ct-tag ty)))
          (when (%cc-subclass-p c ty) (%cc-error node "~A cannot inherit from itself" (ct-tag ty)))
          (when (member c super-types) (%cc-error node "The superclass ~A is given twice" s))
          (unless (%cc-root-class-p c) (push c super-types)))))
    (setq super-types (nreverse super-types))
    (let ((inherited nil))
      ;; slots of the same name from different superclasses are one slot in CLOS: their types must agree
      (dolist (c super-types)
        (dolist (f (%cc-all-slots c))
          (let ((other (find (cfield-name f) inherited :key #'cfield-name :test #'string=)))
            (cond ((null other) (push f inherited))
                  ((not (%ct-same (cfield-type other) (cfield-type f)))
                   (%cc-collecting
                     (%cc-error node "~A inherits the slot ~A as both ~A and ~A" (ct-tag ty) (cfield-name f)
                                (%ct-describe (cfield-type other)) (%ct-describe (cfield-type f)))))))))
      (dolist (m members)
        (%cc-collecting
          (destructuring-bind (specs d init) (cnode-args m)
            (multiple-value-bind (name sty) (%cc-apply-declarator d (%cc-specs-type specs env m) env)
              (when (%ct-function-p sty) (%cc-error m "A slot cannot be a function (define a generic function and methods)"))
              (when (%ct-void-p sty) (%cc-error m "The slot ~A cannot have type void" name))
              (%cc-no-object-value sty m (format nil "the slot ~A" name))
              (when (and (%ct-record-p sty) (not (ct-complete sty))) (%cc-error m "The slot ~A has the incomplete type ~A" name (%ct-describe sty)))
              (when (find name slots :key #'cfield-name :test #'string=) (%cc-error m "The slot ~A is declared twice" name))
              ;; redeclaring an inherited slot gives it a new initial value; its type cannot change, since the
              ;; superclass's methods use it
              (let ((up (find name inherited :key #'cfield-name :test #'string=)))
                (when (and up (not (%ct-same (cfield-type up) sty)))
                  (%cc-error m "The slot ~A is ~A in a superclass of ~A; a subclass may give it a new initial value but not a new type"
                             name (%ct-describe (cfield-type up)) (ct-tag ty))))
              (multiple-value-bind (iform ity)
                  (cond (init (%cc-init-form sty init env m))
                        ((%ct-aggregate-p sty)
                         (when (and (eq (ct-kind sty) :array) (null (ct-count sty))) (%cc-error m "The size of the array slot ~A is not known" name))
                         (values `(%cr-make ',(%ct-desc sty) ,*c-init-locals-to-zero*) sty))
                        (t (values :none sty)))
                (push (make-cfield :name name :type ity :index (%cc-sym name) :offset (intern name "KEYWORD")) slots)
                (push (list (%cc-sym name) (intern name "KEYWORD") iform) forms)))))))
    (setf (ct-params ty) super-types (ct-fields ty) (nreverse slots) (ct-complete ty) t)
    (push (lclos-defclass-form (ct-elem ty) (mapcar #'ct-elem super-types) (nreverse forms)) *cc-top-forms*)
    ty))

(defun %cc-find-slot (cls name node)
  (unless (ct-complete cls) (%cc-error node "The class ~A is declared but not defined" (ct-tag cls)))
  (or (find name (%cc-all-slots cls) :key #'cfield-name :test #'string=)
      (%cc-error node "~A has no slot ~A" (%ct-describe cls) name)))

(defun %cc-slot-place (node obj cls)
  "The place OBJ->slot, OBJ a form for an object of the class CLS: (values bindings reader writer type)."
  (let* ((f (%cc-find-slot cls (cnode-arg node 1) node)) (tmp (%cc-temp "O")) (sym (cfield-index f)) (what (%cc-name-of node)))
    (values (list (list tmp obj))
            `(lclos-slot ,tmp ',sym ,what '%crerror)
            (lambda (v) `(lclos-set-slot ,tmp ',sym ,v ,what '%crerror))
            (cfield-type f))))

;;; ---- conversions -------------------------------------------------------------------------------------------------

(defun %cc-object-convert (form from to node explicit)
  "FORM of the pointer type FROM converted to the pointer type TO, one of them a pointer to a class (a cast, or the
conversion of an assignment already checked by %CC-OBJECT-ASSIGN)."
  (declare (ignore explicit))
  (let ((fc (and (%cc-class-pointer-p from) (ct-target from))) (tc (and (%cc-class-pointer-p to) (ct-target to))))
    (cond ((null form) nil)
          ((and tc (or (%cc-root-class-p tc) (and fc (%cc-subclass-p fc tc)))) form)
          ((and tc (or fc (%cc-lisp-object-pointer-p from)))
           (when (and fc (not (%cc-subclass-p tc fc)))
             (%cc-warn node "~A is converted to ~A, an unrelated class (the conversion always fails)" (%ct-describe from) (%ct-describe to)))
           `(lclos-cast ,form ',(ct-elem tc) ,(format nil "The conversion to ~A" (%ct-describe to)) '%crerror))
          ((and fc (%cc-lisp-object-pointer-p to)) form)
          (t (%cc-error node "~A cannot be converted to ~A: objects convert only to other classes, void * and lispobject"
                        (%ct-describe from) (%ct-describe to))))))

(defun %cc-object-assign (form from to node what)
  "The implicit conversion (assignment, argument, return) of FORM from the pointer type FROM to TO, one of them a
pointer to a class.  A subclass converts to its superclasses; the other way needs a cast."
  (let ((fc (and (%cc-class-pointer-p from) (ct-target from))) (tc (and (%cc-class-pointer-p to) (ct-target to))))
    (cond ((and fc tc)
           (cond ((%cc-subclass-p fc tc) form)
                 ((%cc-subclass-p tc fc)
                  (%cc-error node "~A: ~A becomes ~A only with a cast, (~A *), which is checked when the program runs"
                             what (%ct-describe from) (%ct-describe to) (ct-tag tc)))
                 (t (%cc-error node "~A: ~A cannot become ~A (the classes are not related)" what (%ct-describe from) (%ct-describe to)))))
          ((and tc (%cc-lisp-object-pointer-p from)) (%cc-object-convert form from to node nil))
          ((and fc (%cc-lisp-object-pointer-p to)) form)
          (t (%cc-error node "~A: ~A cannot become ~A" what (%ct-describe from) (%ct-describe to))))))

;;; ---- make and the built-ins ---------------------------------------------------------------------------------------

(defun %cc-make (node env)
  "make(class, .slot = value, ...): a new object."
  (when *cc-constant* (%cc-error node "make is not a constant"))
  (destructuring-bind (tn inits) (cnode-args node)
    (let ((cls (%cc-typename-type tn env)) (args nil) (seen nil))
      (when (%cc-class-pointer-p cls) (setq cls (ct-target cls)))   ; make(object), or make(circle *)
      (unless (eq (ct-kind cls) :class) (%cc-error node "make needs a class, not ~A" (%ct-describe cls)))
      (when (%cc-root-class-p cls) (%cc-error node "make: object is the root class; make an object of a class you define"))
      (unless (ct-complete cls) (%cc-error node "make: the class ~A is declared but not defined" (ct-tag cls)))
      (dolist (i inits)
        (destructuring-bind (name e s) i
          (declare (ignore s))
          (let ((f (%cc-find-slot cls name e)))
            (when (member name seen :test #'string=) (%cc-error e "make: the slot ~A is given twice" name))
            (push name seen)
            (multiple-value-bind (vf vt) (%cc-expr-raw e env)
              (let ((v (if (%ct-aggregate-p (cfield-type f))
                           (progn (unless (%ct-same vt (cfield-type f))
                                    (%cc-error e "make: ~A cannot initialize the slot ~A, of type ~A" (%ct-describe vt) name (%ct-describe (cfield-type f))))
                                  (if (%cc-fresh-p e) vf `(%cr-copy ,vf)))
                           (%cc-assign-convert vf vt (cfield-type f) e (format nil "The slot ~A" name) (%cc-fresh-p e)))))
                (setq args (append args (list (cfield-offset f) v))))))))
      (values `(make-instance ',(ct-elem cls) ,@args) (%ct-pointer cls)))))

(defun %cc-clos-special-call (name node args env)
  (flet ((nargs (n) (unless (= (length args) n) (%cc-error node "~A takes ~D argument~:P" (%cc-clos-builtin-name name) n)))
         (method () (or (and *cc-fn* (cfninfo-method *cc-fn*))
                        (%cc-error node "~A is used outside a method" (%cc-clos-builtin-name name))))
         (object-arg (a)
           (multiple-value-bind (f ty) (%cc-expr a env)
             (unless (or (%cc-class-pointer-p ty) (%cc-lisp-object-pointer-p ty))
               (%cc-error a "~A needs an object, not ~A" (%cc-clos-builtin-name name) (%ct-describe ty)))
             f)))
    (cond
      ((string= name "__builtin_clos_next")
       (let* ((m (method)) (g (car m)) (gty (caddr g)))
         (when (member (cadr m) '(:before :after))
           (%cc-error node "call_next_method cannot be used in a ~(~A~) method" (cadr m)))
         (values (if (null args) '(call-next-method) `(call-next-method ,@(%cc-call-args gty args node env "call_next_method")))
                 (ct-result gty))))
      ((string= name "__builtin_clos_next_p") (nargs 0) (method) (values '(if (next-method-p) 1 0) +ct-int+))
      ((string= name "__builtin_clos_is_a")
       (nargs 2)
       (let ((tn (cadr args)))
         (unless (eq (car tn) :typename) (%cc-error node "is_a needs a class as its second argument"))
         (let ((cls (%cc-typename-type tn env)) (f (object-arg (car args))))
           (unless (eq (ct-kind cls) :class) (%cc-error tn "is_a needs a class, not ~A" (%ct-describe cls)))
           (values (if (%cc-root-class-p cls) `(if (lclos-instance-p ,f) 1 0) `(if (typep ,f ',(ct-elem cls)) 1 0)) +ct-int+))))
      ((string= name "__builtin_clos_class_name")
       (nargs 1)
       (values `(%cr-make-string (lclos-class-name (lclos-object ,(object-arg (car args)) "class_name" '%crerror))) +ct-char-ptr+))
      (t (%cc-error node "~A is not available" name)))))

(defun %cc-clos-builtin-name (name)
  (cdr (assoc name '(("__builtin_clos_next" . "call_next_method") ("__builtin_clos_next_p" . "next_method_p")
                     ("__builtin_clos_is_a" . "is_a") ("__builtin_clos_class_name" . "class_name"))
              :test #'string=)))

;;; ---- generic functions and methods ---------------------------------------------------------------------------------

(defun %cc-generic-entry-p (e) (and e (eq (car e) :func) (eq (nth 4 e) :generic)))

(defun %cc-param-names (d)
  (let ((ps (%cc-function-params d)) (i 0))
    (if (listp ps)
        (mapcar (lambda (p) (setq i (+ i 1)) (or (%cy-declarator-name (cnode-arg p 1)) (format nil "arg~D" i))) ps)
        nil)))

(defun %cc-generic (node env)
  "generic T f(params);: declare the generic function f; its methods are defined with method."
  (destructuring-bind (specs d) (cnode-args node)
    (multiple-value-bind (name fty) (%cc-apply-declarator d (%cc-specs-type specs env node) env)
      (unless (%ct-function-p fty) (%cc-error node "generic declares a function: ~A needs a parameter list" name))
      (unless (and (ct-prototype fty) (listp (%cc-function-params d)))
        (%cc-error node "The generic function ~A needs a prototype (the types of its parameters)" name))
      (when (ct-variadic fty) (%cc-error node "A generic function cannot take a variable number of arguments (...)"))
      (when (null (ct-params fty)) (%cc-error node "The generic function ~A needs a parameter to choose its method by" name))
      (let ((old (gethash name (cenv-table env))))
        (when old
          (unless (%cc-generic-entry-p old)
            (%cc-error node "~A is already declared as ~:[something other than a function~;an ordinary function~]" name (eq (car old) :func)))
          (unless (%ct-same (caddr old) fty)
            (%cc-error node "The generic function ~A was declared as ~A, now ~A" name (%ct-describe (caddr old)) (%ct-describe fty)))))
      (when (member name (cenv-kind-defined env) :test #'string=)
        (%cc-error node "~A is defined as an ordinary function in this file" name))
      (let ((sym (%cc-sym name)))
        (setf (gethash name (cenv-table env)) (list :func name fty sym :generic))
        (list (lclos-defgeneric-form sym (mapcar #'%cc-sym (%cc-param-names d))))))))

(defun %cc-method (node env &optional (compile-body t))
  "method [before|after|around] T f(params) { body }: a method of the generic function f, specialized on the classes
of the parameters that are object pointers."
  (destructuring-bind (qualifier specs d kr body) (cnode-args node)
    (declare (ignore kr))
    (multiple-value-bind (name fty) (%cc-apply-declarator d (%cc-specs-type specs env node) env)
      (let ((g (gethash name (cenv-table env))))
        (unless (%cc-generic-entry-p g)
          (%cc-error node "~A is not a generic function: declare it first, as in generic ~A ~A(...);" name
                     (%ct-describe (ct-result fty)) name))
        (let* ((gty (caddr g)) (params (%cc-function-params d)))
          (unless (and (ct-prototype fty) (listp params))
            (%cc-error node "A method needs the types of its parameters"))
          (unless (= (length (ct-params fty)) (length (ct-params gty)))
            (%cc-error node "The method takes ~D parameter~:P; the generic function ~A takes ~D"
                       (length (ct-params fty)) name (length (ct-params gty))))
          (unless (%ct-same (ct-result fty) (ct-result gty))
            (%cc-error node "The method returns ~A; the generic function ~A returns ~A"
                       (%ct-describe (ct-result fty)) name (%ct-describe (ct-result gty))))
          (let* ((i 0)
                 (specializers
                   (mapcar (lambda (mp gp)
                             (setq i (+ i 1))
                             (cond ((and (%cc-class-pointer-p mp) (%cc-class-pointer-p gp))
                                    (let ((mc (ct-target mp)) (gc (ct-target gp)))
                                      (unless (ct-complete mc) (%cc-error node "The class ~A is declared but not defined" (ct-tag mc)))
                                      (unless (%cc-subclass-p mc gc)
                                        (%cc-error node "Parameter ~D of the method is ~A, which is not ~A or a subclass of it"
                                                   i (%ct-describe mp) (%ct-describe gp)))
                                      (if (%cc-root-class-p mc) t (ct-elem mc))))
                                   ((%ct-same mp gp) t)
                                   (t (%cc-error node "Parameter ~D of the method has the type ~A; the generic function's has ~A"
                                                 i (%ct-describe mp) (%ct-describe gp)))))
                           (ct-params fty) (ct-params gty))))
            (when compile-body
              (let ((penv (%make-cenv env :function)) (pnames nil) (ptypes nil))
                (dolist (p params)
                  (destructuring-bind (ps pd) (cnode-args p)
                    (multiple-value-bind (n ty) (%cc-apply-declarator pd (%cc-specs-type ps penv p) penv)
                      (unless n (%cc-error p "A parameter of the method ~A has no name" name))
                      (push n pnames) (push (%cc-param-adjust ty) ptypes))))
                (setq pnames (nreverse pnames) ptypes (nreverse ptypes))
                (let* ((label (format nil "~A~@[ ~(~A~)~] method (~{~A~^, ~})" name qualifier
                                      (mapcar (lambda (s ty) (if (eq s t) (%ct-describe ty) (ct-tag (ct-target ty)))) specializers ptypes)))
                       (forms (%cc-function-body node label fty (cadddr g) pnames ptypes nil body penv (list g qualifier))))
                  (destructuring-bind (def sym lambda-list body-form) (car forms)
                    (declare (ignore def))
                    (list (lclos-defmethod-form sym qualifier lambda-list specializers body-form))))))))))))

;;; ---- the header -------------------------------------------------------------------------------------------------------

(%c-header "clos.h" "#ifndef _CLOS_H
#define _CLOS_H
/* Objects in the C Tool Kit: classes, generic functions and methods, compiled into CLOS.
   class C [: S, ...] { T slot [= initial value]; ... };   generic T f(params);
   method [before|after|around] T f(params) { ... }        make(C, .slot = value, ...)  */
#pragma clos
#define make(...) __builtin_clos_make(__VA_ARGS__)
#define call_next_method(...) __builtin_clos_next(__VA_ARGS__)
#define next_method_p() __builtin_clos_next_p()
#define is_a(x, C) __builtin_clos_is_a(x, C)
#define class_name(x) __builtin_clos_class_name(x)
#endif
")
