;;;; 20-zil-eval.lisp -- the ZIL Tool Kit: the MDL evaluator.
;;;;
;;;; MDL is dynamically scoped.  The local bindings are a list of (ATOM . VALUE) conses in *ZENV*, newest first: binding
;;;; pushes, LVAL and SET search it, and an ENVIRONMENT object (taken with "BIND") is that list, so <EVAL form env>
;;;; evaluates in the bindings of another time, which zillib's quasiquote relies on.  An atom with no binding falls back
;;;; on its top-level local value.
;;;;
;;;; Evaluating a FORM looks at its first element: an atom's GVAL (or LVAL) is applied; a FIX is NTH or PUT.  A SUBR gets
;;;; its arguments evaluated, an FSUBR gets them as written, a FUNCTION evaluates each one or not as its parameter list
;;;; says, and a MACRO is applied like a FUNCTION and its result evaluated again.  A SEGMENT (!.X, !<...>) among the
;;;; arguments or the elements of a LIST or VECTOR is replaced by the elements of its value.

(in-package :cl)

(defvar *zenv* nil "The local bindings: a list of (ATOM . VALUE), newest first.")
(defvar *zil-activation* nil "The innermost activation that RETURN and AGAIN without one apply to.")

;;; ---- values of atoms -----------------------------------------------------------------------------------------------------

(defun zil-lval-cell (atom) "The binding of ATOM in *ZENV*, or NIL." (assoc atom *zenv* :test #'eq))

(defun zil-lval (atom)
  "The local value of ATOM; an error when it has none."
  (let* ((cell (zil-lval-cell atom)) (v (if cell (cdr cell) (zatom-lval atom))))
    (when (eq v +zunbound+) (%zil-error "~A has no local value" (zatom-name atom)))
    v))

(defun zil-set (atom value)
  "Give ATOM the local value VALUE (in its nearest binding, or at top level)."
  (let ((cell (zil-lval-cell atom)))
    (if cell (setf (cdr cell) value) (setf (zatom-lval atom) value))
    value))

(defun zil-assigned-p (atom)
  (let ((cell (zil-lval-cell atom))) (not (eq (if cell (cdr cell) (zatom-lval atom)) +zunbound+))))

(defun zil-gval (atom)
  "The global value of ATOM; an error when it has none."
  (let ((v (zatom-gval atom)))
    (when (eq v +zunbound+) (%zil-error "~A has no global value" (zatom-name atom)))
    v))

(defun zil-setg (atom value) (setf (zatom-gval atom) value))
(defun zil-gassigned-p (atom) (not (eq (zatom-gval atom) +zunbound+)))

;;; ---- defining SUBRs -------------------------------------------------------------------------------------------------

(defvar *zil-builtins* nil "The names of the SUBRs and FSUBRs, for resetting the world.")

(defun %zil-register-subr (name fn fsubr-p)
  (let ((a (zil-atom name)))
    (pushnew name *zil-builtins* :test #'string=)
    (setf (zatom-gval a) (%make-zsubr name fn fsubr-p))))

(defmacro def-zsubr (names lambda-list &body body)
  "Define the SUBR (evaluated arguments) called NAMES (a string or a list of strings) with a Lisp LAMBDA-LIST."
  (let ((names (if (listp names) names (list names))))
    `(let ((fn (lambda ,lambda-list ,@body)))
       ,@(mapcar (lambda (n) `(%zil-register-subr ,n fn nil)) names))))

(defmacro def-zfsubr (names (args) &body body)
  "Define the FSUBR (unevaluated arguments) called NAMES; ARGS is bound to the list of argument forms."
  (let ((names (if (listp names) names (list names))))
    `(let ((fn (lambda (,args) ,@body)))
       ,@(mapcar (lambda (n) `(%zil-register-subr ,n fn t)) names))))

;;; ---- evaluation --------------------------------------------------------------------------------------------------------

(defun zil-eval (x)
  "The value of the MDL object X."
  (cond ((zobj-p x)
         (let ((ty (zobj-type x)))
           (cond ((eq ty +za-form+) (%zil-eval-form (zobj-value x)))
                 ((eq ty +za-segment+) (%zil-error "a segment outside a structure: ~A" (zil-unparse x)))
                 ((eq ty +za-adecl+) (zil-eval (aref (zobj-value x) 0)))
                 ((eq ty +za-uvector+) (%zobj ty (coerce (%zil-eval-elements (coerce (zobj-value x) 'list)) 'simple-vector)))
                 ((and (zatom-type ty) (ztype-evaluator (zatom-type ty))) (zil-apply (ztype-evaluator (zatom-type ty)) (list x)))
                 (t x))))
        ((consp x) (%zil-eval-elements x))
        ((%zil-vector-p x) (coerce (%zil-eval-elements (coerce x 'list)) 'simple-vector))
        (t x)))

(defun zil-structure-list (x)
  "The elements of the structured MDL object X, as a list."
  (cond ((listp x) x)
        ((stringp x) (coerce x 'list))
        ((vectorp x) (coerce x 'list))
        ((zobj-p x) (zil-structure-list (zobj-value x)))
        ((ztable-p x) (coerce (ztable-elements x) 'list))
        (t (%zil-error "not a structure: ~A" (zil-unparse x)))))

(defun %zil-eval-segment (seg)
  "The elements of the value of the segment SEG."
  (zil-structure-list (%zil-eval-form (zobj-value seg))))

(defun %zil-eval-elements (items)
  "Evaluate ITEMS, splicing segments and SPLICE values; a new list."
  (let ((out nil))
    (dolist (e items (nreverse out))
      (if (zil-segment-p e)
          (dolist (v (%zil-eval-segment e)) (push v out))
          (let ((v (zil-eval e)))
            (if (zil-splice-p v) (dolist (s (zobj-value v)) (push s out)) (push v out)))))))

(defun %zil-head-value (head)
  (cond ((zatom-p head)
         (let ((g (zatom-gval head)))
           (if (not (eq g +zunbound+))
               g
               (let* ((cell (zil-lval-cell head)) (l (if cell (cdr cell) (zatom-lval head))))
                 (if (eq l +zunbound+) (%zil-error "~A is not a function (it has no value)" (zatom-name head)) l)))))
        (t (zil-eval head))))

(defun %zil-eval-form (items)
  (if (null items)
      +zfalse+
      (let ((head (first items)))
        (if (integerp head)
            (let ((args (%zil-eval-elements (rest items))))
              (if (cdr args) (zil-put (first args) head (second args)) (zil-nth (first args) head)))
            (%zil-apply-unevaluated (%zil-head-value head) (rest items) head)))))

(defun %zil-apply-unevaluated (f args head)
  "Apply F to the argument forms ARGS as a FORM would."
  (cond ((zsubr-p f)
         (if (zsubr-fsubr-p f)
             (funcall (zsubr-fn f) args)
             (apply (zsubr-fn f) (%zil-eval-elements args))))
        ((zil-type-is f +za-function+) (%zil-call-function f args nil))
        ((zil-type-is f +za-macro+) (zil-eval (zil-expand-macro f args)))
        ((integerp f) (let ((a (%zil-eval-elements args)))
                        (if (cdr a) (zil-put (first a) f (second a)) (zil-nth (first a) f))))
        ((and (zobj-p f) (zatom-type (zobj-type f)) (ztype-applier (zatom-type (zobj-type f))))
         (zil-apply (ztype-applier (zatom-type (zobj-type f))) (cons f (%zil-eval-elements args))))
        (t (%zil-error "~A is not applicable (it is a ~A)" (if (zatom-p head) (zatom-name head) (zil-unparse head))
                       (zatom-name (zil-type-of f))))))

(defun zil-apply (f args)
  "Apply the MDL applicable F to the evaluated arguments ARGS."
  (cond ((zsubr-p f)
         (if (zsubr-fsubr-p f)
             (funcall (zsubr-fn f) (mapcar #'%zil-quote-if-needed args))
             (apply (zsubr-fn f) args)))
        ((zil-type-is f +za-function+) (%zil-call-function f args t))
        ((zil-type-is f +za-macro+) (zil-eval (zil-expand-macro f (mapcar #'%zil-quote-if-needed args))))
        ((integerp f) (if (cdr args) (zil-put (first args) f (second args)) (zil-nth (first args) f)))
        ((zatom-p f) (zil-apply (zil-gval f) args))
        ((functionp f) (apply f args))
        ((and (zobj-p f) (zatom-type (zobj-type f)) (ztype-applier (zatom-type (zobj-type f))))
         (zil-apply (ztype-applier (zatom-type (zobj-type f))) (cons f args)))
        (t (%zil-error "~A is not applicable" (zil-unparse f)))))

(setq *zil-apply-hook* #'zil-apply)

(defun %zil-quote-if-needed (v)
  (if (or (zobj-p v) (consp v) (zatom-p v) (%zil-vector-p v)) (%zform +za-quote+ v) v))

(defun zil-expand-macro (m args)
  "Expand the MACRO M applied to the argument forms ARGS: its function applied to them."
  (let ((f (first (zobj-value m))))
    (cond ((functionp f) (funcall f args))
          (t (unless (zil-type-is f +za-function+) (setq f (zil-eval f)))
             (%zil-call-function f args nil)))))

;;; ---- activations, RETURN and AGAIN ----------------------------------------------------------------------------------

(defstruct (zact (:constructor %make-zact ())) (live t) (again (list :again)))

(defmacro %with-zil-activation ((act) &body body)
  "Run BODY with a new activation ACT: RETURN to it returns its value from BODY, AGAIN runs BODY again."
  `(let* ((,act (%make-zact)) (*zil-activation* ,act))
     (unwind-protect
          (catch ,act (loop (catch (zact-again ,act) (return (progn ,@body)))))
       (setf (zact-live ,act) nil))))

(defun %zil-activation-arg (act who)
  (let ((a (or act *zil-activation*)))
    (unless (and (zact-p a) (zact-live a)) (%zil-error "~A: there is no activation to return from" who))
    a))

(defun zil-again (&optional act) (throw (zact-again (%zil-activation-arg act "AGAIN")) nil))

(defun zil-return (value &optional act)
  (throw (%zil-activation-arg act "RETURN") value))

;;; ---- FUNCTION application --------------------------------------------------------------------------------------------

(defstruct (%zpre (:constructor %zpre (value))) value)   ; an argument that is already evaluated (from a segment)

(defun %zparam-name (p)
  "The atom a parameter spec P binds, and whether it is quoted: (values ATOM QUOTED-P DEFAULT-FORM HAS-DEFAULT)."
  (cond ((zatom-p p) (values p nil nil nil))
        ((zil-adecl-p p) (%zparam-name (aref (zobj-value p) 0)))
        ((and (zil-form-p p) (eq (first (zobj-value p)) +za-quote+))
         (values (nth-value 0 (%zparam-name (second (zobj-value p)))) t nil nil))
        ((consp p) (multiple-value-bind (a q) (%zparam-name (first p)) (values a q (second p) (cdr p))))
        (t (%zil-error "bad parameter ~A" (zil-unparse p)))))

(defun %zil-function-parts (f)
  "The activation name (or NIL), the parameter list and the body of the FUNCTION F."
  (let ((v (zobj-value f)))
    (if (zatom-p (first v)) (values (first v) (second v) (cddr v)) (values nil (first v) (rest v)))))

(defun %zil-next-arg (queue evaluate)
  "Take the next argument from QUEUE (a list in a box): its value, evaluated if EVALUATE.  (values value present-p)."
  (loop
    (let ((items (car queue)))
      (when (null items) (return (values nil nil)))
      (let ((a (first items)))
        (cond ((%zpre-p a) (setf (car queue) (rest items)) (return (values (%zpre-value a) t)))
              ((and evaluate (zil-segment-p a))
               (setf (car queue) (append (mapcar #'%zpre (%zil-eval-segment a)) (rest items))))
              (t (setf (car queue) (rest items))
                 (return (values (if evaluate (zil-eval a) a) t))))))))

(defun %zil-call-function (f args evaluated-p)
  "Apply the FUNCTION F to ARGS (forms, or values when EVALUATED-P), binding its parameters dynamically."
  (multiple-value-bind (act-name params body) (%zil-function-parts f)
    (let* ((caller-env *zenv*)
           (queue (list (if evaluated-p (mapcar #'%zpre args) args)))
           (mode :required) (activation-atom act-name) (frame *zenv*))
      (flet ((bind (atom value) (setq frame (acons atom value frame))))
        (dolist (p (if (listp params) params (zobj-value params)))
          (if (stringp p)
              (let ((m (string-upcase p)))
                (setq mode (cond ((member m '("OPT" "OPTIONAL") :test #'string=) :optional)
                                 ((member m '("AUX" "EXTRA") :test #'string=) :aux)
                                 ((string= m "ARGS") :args) ((string= m "TUPLE") :tuple)
                                 ((member m '("NAME" "ACT") :test #'string=) :name)
                                 ((string= m "BIND") :bind) ((string= m "CALL") :call)
                                 (t (%zil-error "unknown parameter keyword ~S" p)))))
              (multiple-value-bind (atom quoted default has-default) (%zparam-name p)
                (let ((*zenv* frame))
                  (ecase mode
                    (:required (multiple-value-bind (v present) (let ((*zenv* caller-env)) (%zil-next-arg queue (not quoted)))
                                 (unless present (%zil-error "too few arguments to a function (~A missing)" (zatom-name atom)))
                                 (bind atom v)))
                    (:optional (multiple-value-bind (v present) (let ((*zenv* caller-env)) (%zil-next-arg queue (not quoted)))
                                 (bind atom (cond (present v) (has-default (zil-eval default)) (t +zunbound+)))))
                    (:aux (bind atom (if has-default (zil-eval default) +zunbound+)))
                    (:args (bind atom (prog1 (mapcar (lambda (a) (if (%zpre-p a) (%zpre-value a) a)) (car queue))
                                        (setf (car queue) nil))))
                    (:tuple (let ((vals nil))
                              (loop (multiple-value-bind (v present) (let ((*zenv* caller-env)) (%zil-next-arg queue t))
                                      (unless present (return)) (push v vals)))
                              (bind atom (nreverse vals))))
                    (:name (setq activation-atom atom))
                    (:bind (bind atom (%make-zenv caller-env)) (setq mode :required))
                    (:call (bind atom (%zobj +za-form+ (car queue))) (setf (car queue) nil))))))))
      (when (car queue) (%zil-error "too many arguments to a function: ~A" (zil-unparse (car queue))))
      (let ((*zenv* frame))
        (%with-zil-activation (act)
          (when activation-atom (setq *zenv* (acons activation-atom act *zenv*)))
          (%zil-progn body))))))

(defun %zil-progn (body)
  (let ((v +zfalse+))
    (dolist (form body v)
      (setq v (zil-eval form)))))

(defun %zil-make-function (spec)
  "A FUNCTION object from SPEC, a list ([activation-name] (params) body...)."
  (%zobj +za-function+ spec))
