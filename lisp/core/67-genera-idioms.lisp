;;;; 67-genera-idioms.lisp -- Genera / Symbolics Common Lisp idioms that old Lisp-machine code uses constantly.
;;;;
;;;;   resources        DEFRESOURCE USING-RESOURCE ALLOCATE-RESOURCE DEALLOCATE-RESOURCE CLEAR-RESOURCE MAP-RESOURCE ...
;;;;   binding places   LETF LETF*
;;;;   locatives        LOCF LOCATIVEP LOCATION-CONTENTS CAR-LOCATION VALUE-CELL-LOCATION FUNCTION-CELL-LOCATION ALOC ...
;;;;   functions        DEFSUBST DEFUN-IN-FLAVOR DEFSUBST-IN-FLAVOR NAMED-LAMBDA DEFSELECT SELECTQ SELECT
;;;;   stack consing    WITH-STACK-LIST WITH-STACK-LIST* STACK-LET STACK-LET*   (heap-allocated here)
;;;;   conditions       CATCH-ERROR ERROR-RESTART ERROR-RESTART-LOOP CATCH-ERROR-RESTART CONDITION-BIND CONDITION-BIND-DEFAULT
;;;;                    CONDITION-CASE CONDITION-CALL and their -IF variants
;;;;   named structures NAMED-STRUCTURE-P NAMED-STRUCTURE-SYMBOL NAMED-STRUCTURE-INVOKE
;;;;
;;;; The semantics follow the Symbolics documentation (Internals, Symbolics Common Lisp Dictionary and Conditions).

(in-package :cl)

;;; ---- resources ------------------------------------------------------------------------------------------

(defstruct (resource (:conc-name %resource-) (:predicate %resource-p) (:constructor %make-resource) (:copier nil))
  name params constructor finder matcher checker initializer deinitializer
  (entries nil)                        ; list of RENTRY
  (created 0))

(defstruct (%rentry (:conc-name %rentry-) (:predicate %rentry-p) (:constructor %make-rentry (object params)) (:copier nil))
  object params (in-use t))

(defmethod print-object ((r resource) stream)
  (format stream "#<RESOURCE ~S>" (%resource-name r)))

(defun %lambda-list-variables (ll)
  "The variables a lambda list binds, in order (&REST variables included, &AUX left out)."
  (let ((vars nil) (mode nil))
    (dolist (x ll)
      (cond ((eq x '&aux) (return))
            ((member x '(&optional &rest &key &allow-other-keys &body)) (setq mode x))
            ((symbolp x) (push x vars))
            ((consp x) (push (if (consp (car x)) (cadr (car x)) (car x)) vars))))
    (nreverse vars)))

(defun %resource-lookup (name)
  (or (and (symbolp name) (get name 'defresource)) (error "~S is not the name of a resource" name)))

(defun %resource-canonical (r params)
  "The parameter values of an allocation request as a list, optional ones defaulted."
  (apply (%resource-params r) params))

(defun %defresource (name param-fn constructor finder matcher checker initializer deinitializer)
  (let ((old (get name 'defresource)))
    (setf (get name 'defresource)
          (%make-resource :name name :params param-fn :constructor constructor :finder finder :matcher matcher
                          :checker checker :initializer initializer :deinitializer deinitializer
                          :entries (and old (%resource-entries old))))))

(defmacro defresource (name parameters &rest options)
  "Define a resource NAME: a pool of reusable objects.  PARAMETERS is a lambda list describing the objects.
Options (a form that sees the parameters, or the name of a function): :CONSTRUCTOR (makes an object), :INITIAL-COPIES
(a number made at definition time), :FINDER, :MATCHER (sees OBJECT too), :CHECKER (sees OBJECT and IN-USE-P),
:INITIALIZER and :DEINITIALIZER (see OBJECT), :FREE-LIST-SIZE (ignored)."
  (let* ((vars (%lambda-list-variables parameters))
         (obj (intern "OBJECT" *package*)) (inuse (intern "IN-USE-P" *package*))
         (data (gensym "DATA")) (args (gensym "ARGS")))
    (flet ((opt (key) (getf options key))
           (wrap (value extra &optional (with-params t))
             ;; a function of (data extra... . params): a symbol names a function, anything else is a form
             (cond ((null value) nil)
                   ((symbolp value) `(function ,value))
                   ((not with-params)
                    `(lambda (,data ,@extra) (declare (ignore ,data)) ((lambda ,extra ,value) ,@extra)))
                   (t `(lambda (,data ,@extra &rest ,args)
                         (declare (ignore ,data))
                         (apply (lambda (,@extra ,@parameters) ,value) ,@extra ,args))))))
      (let ((constructor (wrap (opt :constructor) nil))
            (finder (wrap (opt :finder) nil))
            (matcher (wrap (opt :matcher) (list obj)))
            (checker (wrap (opt :checker) (list obj inuse)))
            (initializer (wrap (opt :initializer) (list obj)))
            (deinitializer (wrap (opt :deinitializer) (list obj) nil)))
        (when (and (null constructor) (null finder))
          (error "DEFRESOURCE ~S needs a :CONSTRUCTOR (or a :FINDER)" name))
        `(progn
           (%defresource ',name (lambda ,parameters (list ,@vars)) ,constructor ,finder ,matcher ,checker ,initializer ,deinitializer)
           ,@(let ((n (opt :initial-copies)))
               (when (and n (integerp n) (> n 0)) `((%resource-initial-copies ',name ,n))))
           ',name)))))

(defun %resource-call (r fn &rest args)
  "Call the resource option function FN (a function of the resource data then ARGS), or NIL if there is none."
  (and fn (apply fn r args)))

(defun %resource-initial-copies (name n)
  (let ((objs nil))
    (dotimes (i n) (push (multiple-value-list (allocate-resource name)) objs))
    (dolist (o objs) (deallocate-resource name (car o) (cadr o)))))

(defun allocate-resource (name &rest parameters)
  "Allocate an object from the resource NAME, reusing a free one that matches PARAMETERS or making a new one.
Returns the object and a handle for DEALLOCATE-RESOURCE."
  (let* ((r (%resource-lookup name)) (found nil) (canon nil))
    (if (%resource-finder r)
        (let ((o (apply (%resource-finder r) r parameters)))
          (setq found (%make-rentry o nil))
          (when (%resource-initializer r) (apply (%resource-initializer r) r o parameters))
          (values o found))
        (progn
          (setq canon (%resource-canonical r parameters))
          (without-interrupts
            (dolist (e (%resource-entries r))
              (when (if (%resource-checker r)
                        (apply (%resource-checker r) r (%rentry-object e) (%rentry-in-use e) parameters)
                        (not (%rentry-in-use e)))
                (when (if (%resource-matcher r)
                          (apply (%resource-matcher r) r (%rentry-object e) parameters)
                          (equal (%rentry-params e) canon))
                  (setf (%rentry-in-use e) t found e)
                  (return)))))
          (unless found
            (let ((o (apply (%resource-constructor r) r parameters)))
              (setq found (%make-rentry o canon))
              (without-interrupts
                (setf (%resource-entries r) (append (%resource-entries r) (list found))
                      (%resource-created r) (+ 1 (%resource-created r))))))
          (%resource-call-initializer r found parameters)
          (values (%rentry-object found) found)))))

(defun %resource-call-initializer (r entry parameters)
  (when (%resource-initializer r) (apply (%resource-initializer r) r (%rentry-object entry) parameters)))

(defun deallocate-resource (name object &optional handle)
  "Return OBJECT to the free list of the resource NAME.  HANDLE (the second value of ALLOCATE-RESOURCE) speeds this up."
  (let* ((r (%resource-lookup name))
         (e (if (and handle (%rentry-p handle) (eq (%rentry-object handle) object))
                handle
                (find object (%resource-entries r) :key #'%rentry-object))))
    (cond ((%resource-finder r)
           (when (%resource-deinitializer r) (funcall (%resource-deinitializer r) r object)))
          ((or (null e) (not (%rentry-in-use e)))
           (error "~S is not allocated from the resource ~S" object name))
          (t (when (%resource-deinitializer r) (funcall (%resource-deinitializer r) r object))
             (setf (%rentry-in-use e) nil)))
    nil))

(defun deallocate-whole-resource (name)
  "Mark every object of the resource NAME free, running the deinitializer for those in use.  Use with caution."
  (let ((r (%resource-lookup name)))
    (dolist (e (%resource-entries r))
      (when (%rentry-in-use e)
        (when (%resource-deinitializer r) (funcall (%resource-deinitializer r) r (%rentry-object e)))
        (setf (%rentry-in-use e) nil)))
    nil))

(defun clear-resource (name)
  "Forget every object of the resource NAME (the deinitializer is not run); later allocations make new ones."
  (setf (%resource-entries (%resource-lookup name)) nil)
  nil)

(defun map-resource (name function &rest args)
  "Call FUNCTION with each object of the resource NAME, T if it is in use (else NIL), the resource, and ARGS."
  (let ((r (%resource-lookup name)))
    (dolist (e (copy-list (%resource-entries r)))
      (apply function (%rentry-object e) (%rentry-in-use e) r args))
    nil))

(defun describe-resource (name &optional (stream *standard-output*))
  "Print the objects of the resource NAME: each one, its parameters and whether it is in use."
  (let ((r (%resource-lookup name)))
    (format stream "~&Resource ~S: ~D object~:P made~%" name (%resource-created r))
    (dolist (e (%resource-entries r))
      (format stream "  ~S  ~S  ~A~%" (%rentry-object e) (%rentry-params e) (if (%rentry-in-use e) "in use" "free")))
    (values)))

(defun repair-resource (name)
  "Free the objects of the resource NAME that are marked in use after an aborted allocation; returns how many."
  (let ((n 0) (r (%resource-lookup name)))
    (unless (or (%resource-checker r) (%resource-finder r))
      (dolist (e (%resource-entries r)) (when (%rentry-in-use e) (setf (%rentry-in-use e) nil) (incf n))))
    n))

(defmacro using-resource (bindings &body body)
  "Evaluate BODY with VAR bound to an object allocated from a resource, then free it, however BODY exits.
BINDINGS is (var resource-name parameter...) or a list of such lists."
  (let ((specs (cond ((null bindings) nil) ((consp (car bindings)) bindings) (t (list bindings)))))
    (if (null specs)
        `(progn ,@body)
        (let* ((s (car specs)) (var (car s)) (rname (cadr s)) (params (cddr s)) (h (gensym "H")) (o (gensym "O")))
          `(multiple-value-bind (,o ,h) (allocate-resource ',rname ,@params)
             (let ((,var ,o))
               (unwind-protect (using-resource ,(cdr specs) ,@body)
                 (deallocate-resource ',rname ,o ,h))))))))

;;; ---- letf, locatives ---------------------------------------------------------------------------------------

(defstruct (locative (:conc-name %locative-) (:predicate nil) (:constructor %make-locative (getter setter &optional boundp-fn unbind-fn)) (:copier nil))
  getter setter boundp-fn unbind-fn)

(defmethod print-object ((l locative) stream) (write-string "#<LOCATIVE>" stream))

(defun locativep (object) "True if OBJECT is a locative (a pointer to a storage cell, made by LOCF)." (typep object 'locative))

(defun location-contents (locative) "The contents of the cell LOCATIVE points to.  SETF-able." (funcall (%locative-getter locative)))
(defun %set-location-contents (locative value) (funcall (%locative-setter locative) value))
(defsetf location-contents %set-location-contents)

(defun location-boundp (locative)
  "True if the cell LOCATIVE points to is bound to a value."
  (if (%locative-boundp-fn locative)
      (funcall (%locative-boundp-fn locative))
      (handler-case (progn (funcall (%locative-getter locative)) t) (error () nil))))

(defun location-makunbound (locative &optional variable-name)
  "Make the cell LOCATIVE points to unbound (only cells that can be unbound: value and function cells)."
  (declare (ignore variable-name))
  (if (%locative-unbind-fn locative)
      (funcall (%locative-unbind-fn locative))
      (error "The cell ~S points to cannot be made unbound" locative))
  locative)

(defun car-location (cons) "A locative to the car of CONS."
  (%make-locative (lambda () (car cons)) (lambda (v) (rplaca cons v) v)))
(defun cdr-location (cons) "A locative to the cdr of CONS."
  (%make-locative (lambda () (cdr cons)) (lambda (v) (rplacd cons v) v)))
(defun value-cell-location (symbol) "A locative to the value cell of SYMBOL."
  (%make-locative (lambda () (symbol-value symbol)) (lambda (v) (set symbol v))
                  (lambda () (boundp symbol)) (lambda () (makunbound symbol))))
(defun function-cell-location (symbol) "A locative to the function cell of SYMBOL."
  (%make-locative (lambda () (symbol-function symbol)) (lambda (v) (setf (symbol-function symbol) v))
                  (lambda () (fboundp symbol)) (lambda () (fmakunbound symbol))))
(defun aloc (array &rest subscripts) "A locative to the element of ARRAY selected by SUBSCRIPTS."
  (%make-locative (lambda () (apply #'aref array subscripts))
                  (lambda (v) (apply #'%aset array (append subscripts (list v))) v)))

(defmacro locf (place)
  "Return a locative pointing to the cell PLACE names (a SETF place): (locf (car x)), (locf (aref a 3)), (locf (symbol-value s))."
  (cond ((and (consp place) (member (car place) '(symbol-value))) `(value-cell-location ,(cadr place)))
        ((and (consp place) (member (car place) '(symbol-function fdefinition fsymeval))) `(function-cell-location ,(cadr place)))
        ((and (consp place) (eq (car place) 'car)) `(car-location ,(cadr place)))
        ((and (consp place) (eq (car place) 'cdr)) `(cdr-location ,(cadr place)))
        (t (multiple-value-bind (temps vals stores store-form access-form) (get-setf-expansion place)
             (let ((v (gensym "V")))
               `(let* ,(mapcar #'list temps vals)
                  (%make-locative (lambda () ,access-form)
                                  (lambda (,v) (let ((,(car stores) ,v)) ,store-form)))))))))

(defun %letf-binding-parts (binding)
  "Returns (values symbol-p place value-form) for a LETF binding (place value) or bare symbol."
  (if (consp binding) (values (symbolp (car binding)) (car binding) (cadr binding)) (values t binding nil)))

(defmacro letf (bindings &body body)
  "Like LET, but each binding is a SETF place, not just a variable: the places get the new values for the
extent of BODY and their old values come back however BODY exits.  Binding is parallel."
  (let ((pre nil) (olds nil) (news nil) (restores nil) (symbols nil))
    (dolist (b bindings)
      (multiple-value-bind (symp place valform) (%letf-binding-parts b)
        (let ((new (gensym "NEW")))
          (if symp
              (progn (push (list new valform) pre) (push (list place new) symbols))
              (multiple-value-bind (temps vals stores store-form access-form) (get-setf-expansion place)
                (let ((old (gensym "OLD")))
                  (dolist (tv (mapcar #'list temps vals)) (push tv pre))
                  (push (list new valform) pre)
                  (push (list old access-form) olds)
                  (push `(let ((,(car stores) ,new)) ,store-form) news)
                  (push `(let ((,(car stores) ,old)) ,store-form) restores)))))))
    (let ((inner (if news
                     `(let* ,(reverse olds)
                        (unwind-protect (progn ,@(reverse news) ,@body)
                          ,@restores))     ; RESTORES is already in reverse order of binding
                     `(progn ,@body))))
      `(let* ,(reverse pre)
         (let ,(reverse symbols) ,inner)))))

(defmacro letf* (bindings &body body)
  "Like LETF, but the places are bound one after another, so later ones see the earlier ones' new values."
  (if (null bindings) `(progn ,@body) `(letf (,(car bindings)) (letf* ,(cdr bindings) ,@body))))

;;; ---- function-defining forms -------------------------------------------------------------------------------

(defmacro defsubst (name lambda-list &body body)
  "Define NAME like DEFUN and proclaim it INLINE (an open-coded function)."
  `(progn (declaim (inline ,name)) (defun ,name ,lambda-list ,@body)))

(defmacro named-lambda (name lambda-list &body body)
  "Like LAMBDA; NAME (or the first element of a list NAME) is for humans and is otherwise ignored."
  (declare (ignore name))
  `(lambda ,lambda-list ,@body))

(defmacro defun-in-flavor ((name flavor) lambda-list &body body)
  "Define an ordinary function NAME whose body can use the instance variables of FLAVOR as variables: it works on SELF,
so call it inside a method (or under WITH-SELF-VARIABLES-BOUND)."
  (let ((s (gensym "SELF")))
    `(defun ,name ,lambda-list
       (let ((,s self))
         ,(%wrap-special-ivars flavor s lambda-list
                               (list* 'symbol-macrolet (%ivar-bindings flavor s lambda-list) body))))))

(defmacro defsubst-in-flavor ((name flavor) lambda-list &body body)
  "Like DEFUN-IN-FLAVOR, and proclaimed INLINE."
  `(progn (declaim (inline ,name)) (defun-in-flavor (,name ,flavor) ,lambda-list ,@body)))

(defmacro defselect (head &rest methods)
  "Define a select-method: a function whose first argument is a message (a keyword) that picks one of the subfunctions
in METHODS, (message-name (lambda-list) body...), (message-names ...) or (message-name . function-name).  HEAD is the name or
(name default-handler no-which-operations).  Automatically handles :WHICH-OPERATIONS, :OPERATION-HANDLED-P and :SEND-IF-HANDLES."
  (let* ((name (if (consp head) (car head) head))
         (default (and (consp head) (cadr head)))
         (no-which (and (consp head) (caddr head)))
         (msg (gensym "MSG")) (args (gensym "ARGS"))
         (names nil)
         (clauses
           (mapcar (lambda (m)
                     (let* ((keys (if (listp (car m)) (car m) (list (car m)))))
                       (setq names (append names keys))
                       (if (and (cdr m) (symbolp (cdr m)))
                           `(,keys (apply (function ,(cdr m)) ,msg ,args))
                           `(,keys (apply (lambda ,(cadr m) ,@(cddr m)) ,args)))))
                   methods)))
    `(defun ,name (,msg &rest ,args)
       (case ,msg
         ,@clauses
         ,@(unless no-which `((:which-operations ',(remove-duplicates (append names '(:operation-handled-p :send-if-handles))))))
         (:operation-handled-p (and (member (car ,args) ',(append names (unless no-which '(:which-operations)) '(:operation-handled-p :send-if-handles))) t))
         (:send-if-handles (if (member (car ,args) ',(append names (unless no-which '(:which-operations))))
                               (apply (function ,name) (car ,args) (cdr ,args))
                               nil))
         (t ,(if default
                 `(apply (function ,default) ,msg ,args)
                 `(error "~S is not a message that the select-method ~S handles" ,msg ',name)))))))

(defmacro selectq (key &rest clauses)
  "The Zetalisp name of CASE: the key is compared with EQL against each clause's constant or list of constants."
  `(case ,key ,@clauses))

(defmacro select (key &rest clauses)
  "Like SELECTQ, but the tests are forms, evaluated: (select x ((a b) ...) (c ...) (otherwise ...))."
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (cond ,@(mapcar (lambda (c)
                         (let ((test (car c)))
                           (cond ((member test '(t otherwise)) `(t ,@(cdr c)))
                                 ((consp test) `((member ,k (list ,@test)) ,@(cdr c)))
                                 (t `((eql ,k ,test) ,@(cdr c))))))
                       clauses)))))

;;; ---- stack consing (heap-allocated here) ---------------------------------------------------------------------

(defmacro with-stack-list ((var &rest elements) &body body)
  "Bind VAR to a list of ELEMENTS for the extent of BODY (Genera conses it on the stack; here it is an ordinary list)."
  `(let ((,var (list ,@elements))) ,@body))

(defmacro with-stack-list* ((var &rest elements) &body body)
  "Like WITH-STACK-LIST, but the last element is the tail, as in LIST*."
  `(let ((,var (list* ,@elements))) ,@body))

(defmacro stack-let (bindings &body body) "Zetalisp's LET with stack allocation; here simply LET." `(let ,bindings ,@body))
(defmacro stack-let* (bindings &body body) "Zetalisp's LET* with stack allocation; here simply LET*." `(let* ,bindings ,@body))

;;; ---- conditions ----------------------------------------------------------------------------------------------

(defmacro catch-error (form &optional (printflag t))
  "Evaluate FORM, trapping all errors.  Returns the first value of FORM and NIL; if an error happened, prints its
message (unless PRINTFLAG is NIL) and returns NIL and T."
  (let ((c (gensym "C")) (flag (gensym "P")))
    `(let ((,flag ,printflag))
       (handler-case (values (values ,form) nil)
         (error (,c) (when ,flag (format *error-output* "~&~A~%" ,c)) (values nil t))))))

(defun %error-restart-types-test (flavors)
  (let ((types (if (listp flavors) flavors (list flavors))))
    (lambda (c) (or (null c) (some (lambda (ty) (ignore-errors (typep c ty))) types)))))

(defun %error-restart-name (flavors)
  (let ((types (if (listp flavors) flavors (list flavors))))
    (if (some (lambda (ty) (and (symbolp ty) (string= (symbol-name ty) "ABORT"))) types) 'abort 'error-restart)))

(defmacro catch-error-restart ((flavors description &rest args) &body body)
  "Establish a restart for the conditions FLAVORS (a condition type or a list) around BODY, described to the user by
(FORMAT NIL DESCRIPTION ARGS...).  If it is invoked, control comes back here and the form returns NIL and T."
  `(restart-case (progn ,@body)
     (,(%error-restart-name flavors) ()
       :test (lambda (c) (funcall (%error-restart-types-test ',flavors) c))
       :report (lambda (s) (format s ,description ,@args))
       (values nil t))))

(defmacro catch-error-restart-if (cond (flavors description &rest args) &body body)
  "Like CATCH-ERROR-RESTART, but the restart is established only if COND is true."
  `(flet ((%body () ,@body))
     (if ,cond (catch-error-restart (,flavors ,description ,@args) (%body)) (%body))))

(defmacro error-restart ((flavors description &rest args) &body body)
  "Establish a restart for FLAVORS around BODY; if it is invoked, BODY starts over from the beginning."
  (let ((blk (gensym "BLOCK")) (again (gensym "AGAIN")))
    `(block ,blk
       (tagbody ,again
          (return-from ,blk
            (restart-case (progn ,@body)
              (,(%error-restart-name flavors) ()
               :test (lambda (c) (funcall (%error-restart-types-test ',flavors) c))
               :report (lambda (s) (format s ,description ,@args))
               (go ,again))))))))

(defmacro error-restart-loop ((flavors description &rest args) &body body)
  "Like ERROR-RESTART, but BODY is evaluated again and again forever (leave with RETURN); the restart starts it over."
  `(block nil
     (loop (catch-error-restart (,flavors ,description ,@args) ,@body))))

(defmacro condition-bind (bindings &body body)
  "Bind handlers: BINDINGS is ((condition-types handler-form)...).  A handler is a function of the condition, run where
the condition was signalled with no unwinding; returning NIL declines it.  Several types can be given as a list."
  (let ((vars (mapcar (lambda (b) (declare (ignore b)) (gensym "H")) bindings)))
    `(let ,(mapcar (lambda (v b) (list v (cadr b))) vars bindings)
       (handler-bind ,(mapcar (lambda (v b) (list (if (and (consp (car b)) (not (eq (caar b) 'or)) (not (eq (caar b) 'quote)))
                                                      (cons 'or (car b))
                                                      (car b))
                                                  v))
                              vars bindings)
         ,@body))))

(defmacro condition-bind-if (cond bindings &body body)
  "Like CONDITION-BIND, but the handlers are bound only if COND is true."
  `(flet ((%body () ,@body))
     (if ,cond (condition-bind ,bindings (%body)) (progn ,@(mapcar #'cadr bindings) (%body)))))

(defmacro condition-bind-default (bindings &body body)
  "Like CONDITION-BIND, but the handlers go on the default list, examined only after all bound handlers declined."
  (let ((vars (mapcar (lambda (b) (declare (ignore b)) (gensym "H")) bindings)))
    `(let ,(mapcar (lambda (v b) (list v (cadr b))) vars bindings)
       (let ((*default-handler-clusters*
              (cons (list ,@(mapcar (lambda (v b) `(cons ',(if (and (consp (car b)) (not (eq (caar b) 'or)) (not (eq (caar b) 'quote)))
                                                                 (cons 'or (car b))
                                                                 (car b))
                                                         ,v))
                                    vars bindings))
                    *default-handler-clusters*)))
         ,@body))))

(defmacro condition-bind-default-if (cond bindings &body body)
  "Like CONDITION-BIND-DEFAULT, but the handlers are bound only if COND is true."
  `(flet ((%body () ,@body))
     (if ,cond (condition-bind-default ,bindings (%body)) (progn ,@(mapcar #'cadr bindings) (%body)))))

(defmacro condition-case (varlist form &rest clauses)
  "Evaluate FORM; if a condition of one of a clause's types is signalled, unwind to here and run that clause's body
with the first variable of VARLIST bound to the condition.  A last clause :NO-ERROR gets the values of FORM instead
of its being returned."
  (let* ((var (or (car varlist) (gensym "C")))
         (no-error (find :no-error clauses :key #'car))
         (cls (remove no-error clauses)))
    `(handler-case ,form
       ,@(mapcar (lambda (c)
                   `(,(if (and (consp (car c)) (not (eq (caar c) 'or))) (cons 'or (car c)) (car c))
                     (,var) (declare (ignorable ,var)) ,@(cdr c)))
                 cls)
       ,@(when no-error
           (let ((ig (gensym "IGNORE")))
             `((:no-error (&optional ,@varlist &rest ,ig) (declare (ignore ,ig)) ,@(cdr no-error))))))))

(defmacro condition-case-if (cond varlist form &rest clauses)
  "Like CONDITION-CASE, but the handlers are bound only if COND is true (the :NO-ERROR clause applies either way)."
  `(flet ((%body () ,form))
     (if ,cond (condition-case ,varlist (%body) ,@clauses)
         ,(let ((ne (find :no-error clauses :key #'car)))
            (if ne
                (let ((ig (gensym "IGNORE")))
                  `(multiple-value-call (lambda (&optional ,@varlist &rest ,ig) (declare (ignore ,ig)) ,@(cdr ne)) (%body)))
                `(%body))))))

(defun %condition-call (thunk preds bodies no-error)
  (let* ((tag (list nil)) (ok (list nil))
         (cluster (list (cons 'condition
                              (lambda (c) (let ((i 0))
                                            (dolist (p preds) (when (funcall p c) (throw tag (cons i c))) (setq i (+ i 1))))))))
         (r (catch tag
              (let ((*handler-clusters* (cons cluster *handler-clusters*)))
                (cons ok (multiple-value-list (funcall thunk)))))))
    (if (eq (car r) ok)
        (if no-error (apply no-error (cdr r)) (values-list (cdr r)))
        (funcall (nth (car r) bodies) (cdr r)))))

(defmacro condition-call (varlist form &rest clauses)
  "Like CONDITION-CASE, but each clause starts with a predicate (a function of the condition, a name or a lambda
expression) instead of a type: the first clause whose predicate is true handles the condition."
  (let* ((var (or (car varlist) (gensym "C")))
         (no-error (find :no-error clauses :key #'car))
         (cls (remove no-error clauses))
         (ig (gensym "IGNORE")))
    `(%condition-call (lambda () ,form)
                      (list ,@(mapcar (lambda (c) `(function ,(car c))) cls))
                      (list ,@(mapcar (lambda (c) `(lambda (,var) (declare (ignorable ,var)) ,@(cdr c))) cls))
                      ,(and no-error `(lambda (&optional ,@varlist &rest ,ig) (declare (ignore ,ig)) ,@(cdr no-error))))))

(defmacro condition-call-if (cond varlist form &rest clauses)
  "Like CONDITION-CALL, but the handlers are bound only if COND is true."
  `(flet ((%body () ,form))
     (if ,cond (condition-call ,varlist (%body) ,@clauses)
         ,(let ((ne (find :no-error clauses :key #'car)))
            (if ne
                (let ((ig (gensym "IGNORE")))
                  `(multiple-value-call (lambda (&optional ,@varlist &rest ,ig) (declare (ignore ,ig)) ,@(cdr ne)) (%body)))
                `(%body))))))

;;; ---- named structures ----------------------------------------------------------------------------------------

(defun named-structure-p (object)
  "True if OBJECT is a structure instance (every structure here is named); returns its type symbol."
  (and (typep object 'structure-object) (type-of object)))

(defun named-structure-symbol (object)
  "The symbol naming the type of the structure OBJECT."
  (or (named-structure-p object) (error "~S is not a named structure" object)))

(defun named-structure-invoke (operation structure &rest arguments)
  "Send OPERATION to STRUCTURE's handler: the function definition of its type symbol, called with OPERATION, the
structure and ARGUMENTS (define it with DEFSELECT or DEFUN)."
  (let ((sym (named-structure-symbol structure)))
    (if (fboundp sym)
        (apply sym operation structure arguments)
        (error "The structure type ~S has no named-structure handler (define a function named ~S)" sym sym))))
