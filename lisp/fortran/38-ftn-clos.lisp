;;;; 38-ftn-clos.lisp -- the FORTRAN Tool Kit: objects (types, generic functions and methods), after INCLUDE 'CLOS'.
;;;;
;;;; INCLUDE 'CLOS' reads no file: the statements after it may use the object statements, which compile into CLOS
;;;; through the forms of lisp/tools/30-language-clos.lisp.  The syntax follows Fortran 2003 where FORTRAN 77's fixed
;;;; form allows:
;;;;
;;;;       TYPE SHAPE                          (defclass shape () ((name :initarg :name)))
;;;;         CHARACTER*8 NAME
;;;;       END TYPE
;;;;       TYPE, EXTENDS(SHAPE) :: CIRCLE      (defclass circle (shape) ((r :initarg :r :initform 1.0)))
;;;;         REAL R /1.0/
;;;;       END TYPE
;;;;       GENERIC REAL FUNCTION AREA(S)       (defgeneric area%generic (s)), and AREA, the FORTRAN entry
;;;;       CLASS(SHAPE) S
;;;;       END
;;;;       METHOD REAL FUNCTION AREA(C)        (defmethod area%generic ((c circle)) ...)
;;;;       CLASS(CIRCLE) C
;;;;       AREA = 3.0 * C%R**2
;;;;       END
;;;;
;;;; A TYPE unit stands on its own, like BLOCK DATA, and its type is known to every unit compiled after it in the
;;;; package.  A variable declared CLASS(T) holds an object (a Lisp instance) in one entry of the number space, so
;;;; objects can be in arrays, COMMON and argument lists like any variable; C%R is a component.  A generic function
;;;; is two things: the CLOS generic function NAME%GENERIC, whose object parameters are the objects themselves (so
;;;; methods are chosen by their classes), and NAME, an ordinary FORTRAN routine taking references, which takes the
;;;; objects out of their arguments and calls it.  Calls from FORTRAN therefore need to know nothing about generic
;;;; functions.  An object argument of a method is the caller's object, shared, but assigning the dummy argument a
;;;; different object does not change the caller's variable.

(in-package :cl)


(defun %fc-key (name) (%string-concat (package-name *fc-package*) ":" name))

(defun %f77-note-class (desc package)
  "Record the type DESC (when a compiled file is loaded, too)."
  (setf (gethash (%string-concat package ":" (getf desc :name)) *f77-classes*) desc)
  (getf desc :sym))

(defun %f77-note-generic (desc package)
  (setf (gethash (%string-concat package ":" (getf desc :name)) *f77-generics*) desc)
  (setf (gethash (%string-concat package ":" (getf desc :name)) *f77-signatures*)
        (list (getf desc :routine) (getf desc :result) (mapcar (lambda (p) (cons (cadr p) (cadddr p))) (getf desc :params))))
  (getf desc :generic))

(defun %fc-class (name &optional (what "the unit that uses it"))
  "The descriptor of the type NAME (\"*\" is any object)."
  (cond ((string= name "*") (list :name "*" :sym t :supers nil :slots nil))
        ((gethash (%fc-key name) *f77-classes*))
        (t (%fc-error "~A is not a type (declare it with TYPE ~A ... END TYPE, compiled before ~A)" name name what))))

(defun %fc-subclass-p (a b)
  "True when the type named A is the type named B or inherits from it."
  (or (string= a b) (string= b "*")
      (let ((d (gethash (%fc-key a) *f77-classes*)))
        (and d (some (lambda (s) (%fc-subclass-p s b)) (getf d :supers))))))

(defun %fc-all-slots (desc)
  "The components (name sym kind len) of the type DESC, inherited ones first, one per name."
  (let ((acc nil))
    (labels ((walk (d) (dolist (s (getf d :supers)) (walk (%fc-class s)))
               (dolist (f (getf d :slots)) (unless (assoc (car f) acc :test #'string=) (push f acc)))))
      (walk desc))
    (nreverse acc)))

(defun %fc-object-kind-name (class) (format nil "CLASS(~A)" class))

;;; ---- TYPE units -------------------------------------------------------------------------------------------------

(defun %fc-compile-type (ast)
  "The forms of the TYPE unit AST: a DEFCLASS and the record of its components."
  (let* ((name (fu-name ast)) (supers (fu-type ast)) (sym (%fc-routine-sym name))
         (u (make-cunit :kind :type :name name)) (*fc-unit* u) (*fc-node* (car (fu-stmts ast)))
         (desc (list :name name :sym sym :supers nil :slots nil)) (slots nil) (forms nil))
    (dolist (s supers)
      (let ((d (%fc-class s "this type")))
        (when (%fc-subclass-p s name) (%fc-error "~A cannot extend itself" name))
        (push (getf d :name) (getf desc :supers))))
    (setf (getf desc :supers) (nreverse (getf desc :supers)))
    ;; known while the components are declared, so a component can be an object of this type
    (setf (gethash (%fc-key name) *f77-classes*) desc)
    (let ((inherited (%fc-all-slots (list :supers (getf desc :supers)))))
      (dolist (node (fu-stmts ast))
        (let ((*fc-node* node))
          (%fc-collecting
            (case (fn-kind node)
              ((:typedef :endtype :end :implicit-none) nil)
              ((:type :classdecl)
               (let ((items (cadr (fn-args node))))
                 (dolist (item items)
                   (destructuring-bind (cname dims ilen vals) item
                     (when dims (%fc-error "The component ~A cannot be an array (array components are not supported)" cname))
                     (when (assoc cname slots :test #'string=) (%fc-error "The component ~A is declared twice" cname))
                     (multiple-value-bind (kind len)
                         (if (eq (fn-kind node) :classdecl)
                             (let ((c (car (fn-args node)))) (%fc-class c "the type that uses it") (values :object c))
                             (let ((ty (car (fn-args node))))
                               (values (cadr ty) (if (eq (cadr ty) :character) (%fc-length-value (or ilen (caddr ty))) nil))))
                       (when (eq len :star) (%fc-error "The component ~A needs a constant length" cname))
                       (let ((up (assoc cname inherited :test #'string=)))
                         (when (and up (not (and (eq (caddr up) kind) (equal (cadddr up) len))))
                           (%fc-error "The component ~A is ~A in a supertype of ~A; a type may give it a new initial value but not a new type"
                                      cname (if (eq (caddr up) :object) (%fc-object-kind-name (cadddr up)) (%fc-kind-name (caddr up))) name)))
                       (let ((init (cond ((null vals) :none)
                                         ((eq kind :object) (%fc-error "An object component cannot have an initial value"))
                                         ((or (cdr vals) (/= (car (car vals)) 1)) (%fc-error "The component ~A takes one initial value" cname))
                                         (t (%fc-literal (%fc-convert-constant (%fc-const (cdr (car vals))) kind len))))))
                         (push (list cname (%fc-routine-sym cname) kind len) slots)
                         (push (list (%fc-routine-sym cname) (intern cname "KEYWORD") init) forms)))))))
              (t (%fc-error "A TYPE unit holds only the declarations of its components"))))))
      (setf (getf desc :slots) (nreverse slots))
      (setf (gethash (%fc-key name) *f77-classes*) desc)
      (list (lclos-defclass-form sym (mapcar (lambda (s) (getf (%fc-class s) :sym)) (getf desc :supers)) (nreverse forms))
            `(%f77-note-class ',desc ,(package-name *fc-package*))))))

;;; ---- objects in expressions and assignments -------------------------------------------------------------------------

(defun %fc-object-value (form kind len what)
  (declare (ignore form))
  (unless (eq kind :object) (%fc-error "~A needs an object, not ~A" what (%fc-a-kind kind)))
  len)

(defun %fc-component (node)
  "(values form kind len slot) for the component reference (:comp base name)."
  (destructuring-bind (base cname) (cdr node)
    (multiple-value-bind (f k class) (%fc-expr base)
      (%fc-object-value f k class (format nil "The component selector %~A" cname))
      (let ((slot (or (assoc cname (%fc-all-slots (%fc-class class)) :test #'string=)
                      (%fc-error "The type ~A has no component ~A" class cname))))
        (values f (caddr slot) (cadddr slot) slot)))))

(defun %fc-component-name (node)
  (case (car node)
    (:name (string-downcase (cadr node)))
    (:ref (format nil "~(~A~)(...)" (cadr node)))
    (:comp (format nil "~A%~(~A~)" (%fc-component-name (cadr node)) (caddr node)))
    (t "value")))

(defun %fc-component-expr (node)
  (multiple-value-bind (obj kind len slot) (%fc-component node)
    (values `(lclos-slot ,obj ',(cadr slot) ,(%fc-component-name node) '%f7-rerror) kind len)))

(defun %fc-object-conversion (value vkind vclass class what)
  "VALUE (of kind VKIND, class VCLASS) stored where an object of the type CLASS goes: a subtype is stored as it is,
a supertype checked when the program runs."
  (unless (eq vkind :object) (%fc-error "~A: ~A cannot be stored in a variable of ~A" what (%fc-a-kind vkind) (%fc-object-kind-name class)))
  (cond ((%fc-subclass-p vclass class) value)
        ((%fc-subclass-p class vclass)
         `(lclos-cast ,value ',(getf (%fc-class class) :sym) ,(format nil "~A: the conversion to ~A" what (%fc-object-kind-name class)) '%f7-rerror))
        (t (%fc-error "~A: ~A cannot be stored in a variable of ~A (the types are not related)" what (%fc-object-kind-name vclass) (%fc-object-kind-name class)))))

(defun %fc-converted-for (kind len value vkind vlen what)
  "VALUE converted for a place of KIND and LEN (a component, or an object variable)."
  (cond ((eq kind :object) (%fc-object-conversion value vkind vlen len what))
        ((eq vkind :object) (%fc-error "~A: an object cannot be stored in ~A variable" what (%fc-a-kind kind)))
        ((eq kind :character)
         (unless (eq vkind :character) (%fc-error "~A value cannot be assigned to a CHARACTER variable" (%capitalize-first (%fc-a-kind vkind))))
         `(%f7-cfit ,value ,len))
        (t (when (eq vkind :character) (%fc-error "A CHARACTER value cannot be assigned to ~A variable" (%fc-a-kind kind)))
           (%fc-coerce value vkind kind))))

(defun %fc-component-assign (lhs rhs)
  (multiple-value-bind (obj kind len slot) (%fc-component lhs)
    (multiple-value-bind (value vkind vlen) (%fc-expr rhs)
      (let ((what (%fc-component-name lhs)))
        `(lclos-set-slot ,obj ',(cadr slot) ,(%fc-converted-for kind len value vkind vlen what) ,what '%f7-rerror)))))

(defun %fc-object-store (vec off class value vkind vlen name)
  `(setf (svref ,vec ,off) ,(%fc-object-conversion value vkind vlen class (string-downcase name))))

;;; ---- the built-in functions: NEW, ISA, CLASSNAME, NEXTMETHOD, NEXTMETHODP ------------------------------------------------

(defparameter *fc-clos-functions* '("NEW" "ISA" "CLASSNAME" "NEXTMETHOD" "NEXTMETHODP"))

(defun %fc-clos-function-p (name v)
  (and *fc-clos* (member name *fc-clos-functions* :test #'string=) (or (null v) (eq (fv-class v) :external)) t))

(defun %fc-type-name-arg (node what)
  (unless (eq (car node) :name) (%fc-error "~A needs the name of a type" what))
  (cadr node))

(defun %fc-clos-function (name items)
  "(values form kind len) of a call of one of the object built-ins."
  (flet ((nargs (n) (unless (= (length items) n) (%fc-error "~A takes ~D argument~:P" name n)))
         (object (node what) (multiple-value-bind (f k len) (%fc-expr node) (%fc-object-value f k len what) f)))
    (cond
      ((string= name "NEW")
       (nargs 1)
       (let* ((c (%fc-type-name-arg (car items) "NEW")) (d (%fc-class c "NEW")))
         (when (string= c "*") (%fc-error "NEW needs a type, not *"))
         (values `(make-instance ',(getf d :sym)) :object c)))
      ((string= name "ISA")
       (nargs 2)
       (let* ((f (object (car items) "ISA")) (c (%fc-type-name-arg (cadr items) "ISA")) (d (%fc-class c "ISA")))
         (values (if (string= c "*") `(lclos-instance-p ,f) `(typep ,f ',(getf d :sym))) :logical nil)))
      ((string= name "CLASSNAME")
       (nargs 1)
       (values `(lclos-class-name (lclos-object ,(object (car items) "CLASSNAME") "CLASSNAME" '%f7-rerror)) :character nil))
      ((string= name "NEXTMETHODP") (nargs 0) (%fc-method-info "NEXTMETHODP") (values '(next-method-p) :logical nil))
      ((string= name "NEXTMETHOD")
       (let ((g (%fc-next-method-generic "NEXTMETHOD")))
         (unless (eq (getf g :routine) :function) (%fc-error "The generic subroutine has no value: use CALL NEXTMETHOD"))
         (values (%fc-next-method-call g items) (getf g :result) nil)))
      (t (%fc-error "~A is not available" name)))))

(defun %fc-method-info (what)
  (or (cu-method *fc-unit*) (%fc-error "~A is used outside a method" what)))

(defun %fc-next-method-generic (what)
  (let ((m (%fc-method-info what)))
    (when (member (cadr m) '(:before :after)) (%fc-error "~A cannot be used in a ~(~A~) method" what (cadr m)))
    (car m)))

(defun %fc-generic-args (g items what)
  "The argument forms for the generic function G: the objects themselves for object parameters, references otherwise."
  (let ((params (getf g :params)))
    (unless (= (length items) (length params))
      (%fc-error "~A takes ~D argument~:P, not ~D" what (length params) (length items)))
    (mapcar (lambda (p n)
              (if (eq (cadr p) :object)
                  (multiple-value-bind (f k len) (%fc-expr n)
                    (%fc-object-conversion f k len (caddr p) (format nil "The argument ~A of ~A" (string-downcase (car p)) what)))
                  (nth-value 0 (%fc-arg-form n))))
            params items)))

(defun %fc-next-method-call (g items)
  (if (null items) '(call-next-method) `(call-next-method ,@(%fc-generic-args g items "NEXTMETHOD"))))

(defun %fc-call-next-method-statement (items)
  (let ((g (%fc-next-method-generic "CALL NEXTMETHOD")))
    (unless (eq (getf g :routine) :subroutine) (%fc-error "The generic function returns a value: use NEXTMETHOD(...) in an expression"))
    (%fc-next-method-call g items)))

;;; ---- generic functions ---------------------------------------------------------------------------------------------

(defun %fc-routine-unit (ast)
  "A CUNIT for the GENERIC or METHOD unit AST with its dummy arguments, result and declarations: (values unit exec)."
  (destructuring-bind (routine ty qualifier) (fu-type ast)
    (declare (ignore qualifier))
    (let* ((name (fu-name ast)) (u (make-cunit :kind routine :name name :params (fu-params ast) :type ty)))
      (let ((*fc-unit* u))
        (dolist (p (cu-params u))
          (when (eq p :star) (%fc-error "A generic function or method cannot have alternate returns"))
          (when (gethash p (cu-vars u)) (%fc-collecting (%fc-error "The argument ~A is repeated" p)))
          (%fc-create p :class :dummy :kind (car (%fc-implicit p))))
        (when (eq routine :function)
          (let* ((imp (%fc-implicit name)) (rv (%fc-create name :class :result :kind (if ty (cadr ty) (car imp)))))
            (when ty (setf (fv-declared rv) t (fv-len rv) (if (eq (cadr ty) :character) (%fc-length-value (caddr ty)) nil)))
            (unless ty (setf (fv-len rv) (cdr imp)))
            (setf (cu-result u) rv)))
        (let* ((stmts (cdr (fu-stmts ast)))
               (body (if (and stmts (eq (fn-kind (car (last stmts))) :end)) (butlast stmts) stmts)))
          (values u (%fc-declare-all body)))))))

(defun %fc-param-info (u)
  (mapcar (lambda (p) (let ((v (gethash p (cu-vars u))))
                        (list p (fv-kind v) (and (eq (fv-kind v) :object) (fv-len v)) (and (fv-dims v) t))))
          (cu-params u)))

(defun %fc-compile-generic (ast)
  "The forms of the GENERIC unit AST: the DEFGENERIC, the FORTRAN entry calling it, and its record."
  (multiple-value-bind (u exec) (%fc-routine-unit ast)
    (let* ((*fc-unit* u) (name (fu-name ast)) (*fc-node* (car (fu-stmts ast))))
      (when exec (let ((*fc-node* (car exec))) (%fc-error "A GENERIC unit holds only declarations: its methods do the work")))
      (when (null (cu-params u)) (%fc-error "The generic ~(~A~) ~A needs an argument to choose its method by" (cu-kind u) name))
      (let* ((params (%fc-param-info u)) (gsym (%fc-sym "~A%GENERIC" name)) (entry (%fc-routine-sym name))
             (result (and (eq (cu-kind u) :function) (fv-kind (cu-result u))))
             (desc (list :name name :routine (cu-kind u) :result result :params params :generic gsym))
             (args (mapcar (lambda (p) (%fc-sym "~A%A" (car p))) params)))
        (dolist (p params)
          (when (and (eq (cadr p) :object) (cadddr p)) (%fc-error "The object argument ~A of a generic function cannot be an array" (car p)))
          (when (eq (cadr p) :object) (%fc-class (caddr p))))
        (%f77-note-generic desc (package-name *fc-package*))
        (list (lclos-defgeneric-form gsym args)
              `(defun ,entry ,args
                 (,gsym ,@(let ((i 0))
                            (mapcar (lambda (p a) (setq i (+ i 1))
                                      (if (eq (cadr p) :object) `(%f7-object-arg ,a ,i ,(string-downcase name)) `(%f7-arg ,a)))
                                    params args))))
              `(%f77-note-generic ',desc ,(package-name *fc-package*))
              `(%f77-note-routine ,name ,(package-name *fc-package*) ,(cu-kind u) ,*fc-file*))))))

(defun %f7-object-arg (a i name)
  "The object argument number I of the generic function NAME, taken from its reference (or given as itself)."
  (let* ((r (%f7-arg a)) (v (svref (car r) (cdr r))))
    (if (eq v 'f77-undefined) (%f7-rerror "Argument ~D of ~A has no value" i name) v)))

;;; ---- methods -------------------------------------------------------------------------------------------------------

(defun %fc-method-setup (ast u)
  "Check the METHOD unit AST against its generic function and record the method information in U."
  (let* ((name (fu-name ast)) (qualifier (caddr (fu-type ast)))
         (g (or (gethash (%fc-key name) *f77-generics*)
                (%fc-error "~A is not a generic function: declare it first, with GENERIC ... ~A(...) ... END" name name))))
    (unless (eq (getf g :routine) (cu-kind u))
      (%fc-error "~A is a generic ~(~A~), so its methods are ~(~A~)s too" name (getf g :routine) (getf g :routine)))
    (setf (cu-method u) (list g qualifier nil))))

(defun %fc-method-specializers (u)
  "The specializers of the method U, checking its parameters against those of its generic function."
  (let* ((g (car (cu-method u))) (gparams (getf g :params)) (mparams (%fc-param-info u)) (i 0))
    (unless (= (length gparams) (length mparams))
      (%fc-error "The method takes ~D argument~:P; the generic function ~A takes ~D" (length mparams) (cu-name u) (length gparams)))
    (when (and (eq (cu-kind u) :function) (not (member (cadr (cu-method u)) '(:before :after)))
               (not (eq (fv-kind (cu-result u)) (getf g :result))))
      (%fc-error "The method returns ~A; the generic function ~A returns ~A" (%fc-kind-name (fv-kind (cu-result u))) (cu-name u) (%fc-kind-name (getf g :result))))
    (mapcar (lambda (m gp)
              (setq i (+ i 1))
              (cond ((eq (cadr gp) :object)
                     (unless (eq (cadr m) :object)
                       (%fc-error "Argument ~D of the method must be an object, CLASS(~A) or a subtype, as the generic function's is" i (caddr gp)))
                     (unless (%fc-subclass-p (caddr m) (caddr gp))
                       (%fc-error "Argument ~D of the method is CLASS(~A), which is not ~A or a subtype of it" i (caddr m) (caddr gp)))
                     (if (string= (caddr m) "*") t (getf (%fc-class (caddr m)) :sym)))
                    ((not (and (eq (cadr m) (cadr gp)) (eq (cadddr m) (cadddr gp))))
                     (%fc-error "Argument ~D of the method is ~A~:[~; array~]; the generic function's is ~A~:[~; array~]" i
                                (%fc-kind-name (cadr m)) (cadddr m) (%fc-kind-name (cadr gp)) (cadddr gp)))
                    (t t)))
            mparams gparams)))

(defun %fc-method-forms (u ll wrapped)
  "The DEFMETHOD of the method unit U, whose lambda list is LL and compiled body WRAPPED."
  (let ((m (cu-method u)))
    (list (lclos-defmethod-form (getf (car m) :generic) (cadr m) ll (caddr m) wrapped))))

(defun %fc-method-routine-sym (u specializers)
  "The name of the method's static storage and of the routine in error messages: AREA[CIRCLE], AREA:BEFORE[SHAPE]."
  (%fc-sym "~A~@[:~A~][~{~A~^,~}]" (cu-name u) (cadr (cu-method u))
           (mapcar (lambda (s) (if (eq s t) "*" (symbol-name s))) specializers)))
