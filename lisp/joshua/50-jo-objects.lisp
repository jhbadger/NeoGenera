;;;; 50-jo-objects.lisp -- Joshua: the Object Facility.
;;;;
;;;; Objects are named things with slots (DEFINE-OBJECT-TYPE, MAKE-OBJECT).  The value of a slot is kept in the database as a
;;;; [value-of (path-to-slot) value] predication, so rules, ASK and TELL work on slots like on any other predication.  A path is a
;;;; list of names: an object, then parts of it, then a slot.  The predicates are
;;;;   value-of / ltms:value-of        the value of a slot (the LTMS version for slots declared :truth-maintenance)
;;;;   object-type-of                  ask-only: [object-type-of object type], also for the included types
;;;;   part-of                         ask-only: [part-of part whole]
;;;;   equated / ltms:equated          two slots that always have the same value
;;;; A [value-of ...] predication is canonicalized when it is built: its path becomes the slot object (a JSLOT).  A path that still
;;;; contains logic variables, such as (?resistor current), stays a list and unifies with a slot whose object it binds.

(in-package :cl)

(defstruct (jotype (:copier nil)) name slots included parts equalities inits ivars)

(defvar *jo-object-types* (make-hash-table :test 'eq) "Object type name -> JOTYPE.")
(defvar *jo-roots* (make-hash-table :test 'eq) "Name -> top-level object.")
(defvar *jo-all-objects* nil "Every object, parts included, newest first.")
(defvar *jo-object-counter* 0)
(defvar *jo-links* nil "Equalities between slots: a list of (slot1 . slot2).")
(defvar *jo-object-methods* (make-hash-table :test 'equal) "(type . slot) -> function called when that slot of an object changes.")

;;; ---- types ------------------------------------------------------------------------------------------------------------------------------

(defun jo-define-object-type-fn (name slots included parts equalities ivars inits)
  "Define the object type NAME.  SLOTS are lists (slot-name . options) with the options :initform (a function), :set-valued,
:tms, :attached-actions and :object-notifying; PARTS are (role type); EQUALITIES are pairs of paths relative to the object."
  (setf (gethash name *jo-object-types*)
        (make-jotype :name name :slots slots :included included :parts parts :equalities equalities :ivars ivars :inits inits))
  (dolist (s slots)
    (let ((sym (car s)))
      ;; an accessor is made only for a symbol of the user's package: names that exist in CL (everything is in CL here) are left alone
      (unless (or (fboundp sym) (eq (symbol-package sym) (find-package "COMMON-LISP")))
        (setf (symbol-function sym) (lambda (obj) (jo-slot-value-of obj sym))))))
  name)

(defmacro jo-define-object-type (name &key slots included-object-types parts equalities other-instance-variables other-flavors initializations)
  "(define-object-type NAME :slots (...) :included-object-types (...) :parts ((role type) ...) :equalities (...) ...)"
  (declare (ignore other-flavors))
  (flet ((slot-form (s)
           (if (symbolp s)
               `(list ',s)
               `(list ',(car s)
                      ,@(let ((out nil) (l (cdr s)))
                          (loop (when (null l) (return))
                                (let ((k (pop l)) (v (pop l)))
                                  (cond ((eq k :initform) (push :initform out) (push `(lambda () ,v) out))
                                        ((eq k :truth-maintenance) (push :tms out) (push `',v out))
                                        (t (push k out) (push `',v out)))))
                          (nreverse out)))))
         (ivar-form (v)
           (if (symbolp v) `(list ',v (lambda () nil)) `(list ',(car v) (lambda () ,(cadr v))))))
    `(jo-define-object-type-fn ',name (list ,@(mapcar #'slot-form slots)) ',included-object-types ',parts ',equalities
                               (list ,@(mapcar #'ivar-form other-instance-variables))
                               (lambda (self) ,@initializations nil))))

(defun jo-type-closure (name)
  "NAME and the object types it includes, depth first, each once."
  (let ((acc nil))
    (labels ((walk (n)
               (unless (member n acc)
                 (push n acc)
                 (let ((ty (gethash n *jo-object-types*)))
                   (when ty (dolist (i (jotype-included ty)) (walk i)))))))
      (walk name))
    (nreverse acc)))

(defun %jo-type-collect (name accessor)
  (let ((out nil))
    (dolist (n (jo-type-closure name))
      (let ((ty (gethash n *jo-object-types*)))
        (when ty (setq out (append out (funcall accessor ty))))))
    out))

;;; ---- paths ------------------------------------------------------------------------------------------------------------------------------

(defun %jo-part-named (obj e)
  (or (cdr (assoc e (jobject-parts obj)))
      (cdr (find-if (lambda (p) (member e (jo-type-closure (jobject-type (cdr p))))) (jobject-parts obj)))))

(defun jo-resolve-path (path &optional start)
  "The object or slot a path names.  The first element is the name of a top-level object (or an object, or a part of START)."
  (cond ((or (jslot-p path) (jobject-p path)) path)
        ((and path (symbolp path)) (jo-resolve-path (list path) start))
        ((consp path)
         (let ((cur start) (rest (mapcar #'jo-deref path)))
           (loop
             (when (null rest) (return cur))
             (let ((e (pop rest)))
               (cond ((jobject-p e) (setq cur e))
                     ((jv-p e) (jo-error "The path ~S contains the unbound logic variable ~A" path e))
                     ((null cur)
                      (setq cur (or (gethash e *jo-roots*) (jo-error "There is no object named ~S" e))))
                     (t (let ((slot (and (null rest) (cdr (assoc e (jobject-slots cur))))))
                          (cond (slot (setq cur slot))
                                ((jslot-p cur) (jo-error "~S is a slot: nothing can follow it in a path" cur))
                                (t (setq cur (or (%jo-part-named cur e)
                                                 (jo-error "The object ~A has no slot or part ~S" cur e))))))))))))
        (t (jo-error "~S is not a path" path))))

(defun jo-path-to-slot (path)
  "The slot PATH names, or NIL when it does not name one (or is not complete yet)."
  (handler-case (let ((r (jo-resolve-path path))) (and (jslot-p r) r))
    (error () nil)))

;;; ---- objects ------------------------------------------------------------------------------------------------------------------------------

(defun jo-slot-spec-value (slot key) (getf (cdr (jslot-spec slot)) key))
(defun jo-slot-tms-p (slot) (and (jo-slot-spec-value slot :tms) t))

(defun jo-make-object (type &key name parent)
  "Create an object of object type TYPE named NAME (a top-level object unless PARENT is given)."
  (unless (gethash type *jo-object-types*) (jo-error "~S is not a defined object type" type))
  (let ((name (or name (intern (format nil "~A-~D" (symbol-name type) (incf *jo-object-counter*)) *package*))))
    (when (and (null parent) (gethash name *jo-roots*)) (jo-error "There is already an object named ~S" name))
    (let ((o (%make-jobject type name parent)))
      (setf (jobject-id o) (incf *jo-object-counter*))
      (dolist (spec (%jo-type-collect type #'jotype-slots))
        (unless (assoc (car spec) (jobject-slots o))
          (setf (jobject-slots o) (append (jobject-slots o) (list (cons (car spec) (%make-jslot o (car spec) spec)))))))
      (dolist (v (%jo-type-collect type #'jotype-ivars))
        (unless (assoc (car v) (jobject-ivars o)) (push (cons (car v) (funcall (cadr v))) (jobject-ivars o))))
      (if parent
          (setf (jobject-parts parent) (append (jobject-parts parent) (list (cons name o))))
          (setf (gethash name *jo-roots*) o))
      (push o *jo-all-objects*)
      (dolist (p (%jo-type-collect type #'jotype-parts))
        (jo-make-object (cadr p) :name (car p) :parent o))
      (dolist (eq (%jo-type-collect type #'jotype-equalities))
        (jo-add-link (jo-resolve-path (car eq) o) (jo-resolve-path (cadr eq) o)))
      (dolist (cell (jobject-slots o))
        (let ((init (jo-slot-spec-value (cdr cell) :initform)))
          (when init (%jo-tell-slot-value (cdr cell) (funcall init)))))
      (dolist (n (reverse (jo-type-closure type)))
        (let ((ty (gethash n *jo-object-types*)))
          (when (and ty (jotype-inits ty)) (funcall (jotype-inits ty) o))))
      o)))

(defmacro jo-make-object-form (type &rest keys)
  "(make-object TYPE :name NAME): a symbol for TYPE or NAME is taken as written, anything else is evaluated."
  (flet ((q (x) (if (and x (symbolp x) (not (keywordp x))) (list 'quote x) x)))
    (let ((out nil))
      (loop (when (null keys) (return))
            (push (pop keys) out) (push (q (pop keys)) out))
      `(jo-make-object ,(q type) ,@(nreverse out)))))

(defun jo-find-object (name) (gethash name *jo-roots*))
(defun jo-object-name (o) (jobject-name o))
(defun jo-object-type-name (o) (jobject-type o))
(defun jo-slot-my-object (slot) (jslot-object slot))
(defun jo-fetch-slot (path) (let ((r (jo-resolve-path path))) (if (jslot-p r) r (jo-error "~S does not name a slot" path))))

(defun jo-map-over-objects (fn) (dolist (o (reverse *jo-all-objects*)) (funcall fn o)))
(defun jo-map-over-slots-of-object (object fn) (dolist (c (jobject-slots object)) (funcall fn (cdr c))))

(defun jo-object-ivar (object name)
  "The value of the other instance variable NAME of OBJECT."
  (cdr (assoc name (jobject-ivars object))))

(defun (setf jo-object-ivar) (value object name)
  (let ((c (assoc name (jobject-ivars object))))
    (if c (setf (cdr c) value) (jo-error "The object ~A has no instance variable ~S" object name))
    value))

;;; ---- slot values ------------------------------------------------------------------------------------------------------------------

(defvar *jo-value-of* nil) (defvar *jo-ltms-value-of* nil)
(defvar *jo-equated* nil) (defvar *jo-ltms-equated* nil)

(defun %jo-slot-value-objects (slot)
  "The true value-of predications of SLOT, in the database."
  (let ((acc nil))
    (dolist (name (list *jo-value-of* *jo-ltms-value-of*))
      (let ((info (jo-info name)))
        (when info
          (dolist (o (gethash slot (jpinfo-index info)))
            (when (and (not (jpred-deleted o)) (eq (jpred-truth o) :true)) (push o acc))))))
    (nreverse acc)))

(defun jo-slot-current-predication (slot)
  "The (first) predication giving the current value of SLOT, or NIL."
  (car (%jo-slot-value-objects slot)))

(defun jo-slot-current-value (slot)
  "The value of SLOT: for a single-valued slot its value (and T), NIL when it has none; for a set-valued slot a list."
  (let ((l (%jo-slot-value-objects slot)))
    (if (jo-slot-spec-value slot :set-valued)
        (mapcar (lambda (o) (cadr (jpred-args o))) l)
        (if l (values (cadr (jpred-args (car l))) t) (values nil nil)))))

(defun jo-slot-value-of (object slot-name)
  "The value of the slot SLOT-NAME of OBJECT (an object or a path)."
  (let* ((o (jo-resolve-path object)) (cell (and (jobject-p o) (assoc slot-name (jobject-slots o)))))
    (unless cell (jo-error "~A has no slot ~S" o slot-name))
    (jo-slot-current-value (cdr cell))))

(defun %jo-tell-slot-value (slot value &optional source)
  (let ((p (jo-make-pred (if (jo-slot-tms-p slot) *jo-ltms-value-of* *jo-value-of*) (list slot value) :true)))
    (if (and source (jo-slot-tms-p slot))
        (let ((*jo-current-just* (list :rule *jo-equated* (cons source :true)))) (jo-tell p))
        (jo-tell p))))

(defun jo-add-link (s1 s2)
  "Make the slots S1 and S2 equal: a value of one is deduced for the other."
  (unless (and (jslot-p s1) (jslot-p s2)) (jo-error "Only slots can be equated, not ~S and ~S" s1 s2))
  (unless (find-if (lambda (l) (or (and (eq (car l) s1) (eq (cdr l) s2)) (and (eq (car l) s2) (eq (cdr l) s1)))) *jo-links*)
    (push (cons s1 s2) *jo-links*)
    (dolist (o (%jo-slot-value-objects s1)) (%jo-tell-slot-value s2 (cadr (jpred-args o)) o))
    (dolist (o (%jo-slot-value-objects s2)) (%jo-tell-slot-value s1 (cadr (jpred-args o)) o)))
  t)

(defun %jo-propagate-equal (slot value source)
  (dolist (l *jo-links*)
    (let ((other (cond ((eq (car l) slot) (cdr l)) ((eq (cdr l) slot) (car l)))))
      (when (and other (not (eq other slot))) (%jo-tell-slot-value other value source)))))

(defvar *jo-enforcing* nil
  "True while a single-valued slot is being enforced: beliefs coming back while a contradiction is rolled back must not
enforce it again (the old and the new value would take turns forever).")

(defun %jo-enforce-single (slot obj)
  "A single-valued slot has one value: the others are made false (by the new value, when the TMS is on)."
  (unless (or *jo-enforcing* (jo-slot-spec-value slot :set-valued))
    (let ((*jo-enforcing* t))
      (dolist (o (%jo-slot-value-objects slot))
        (unless (or (eq o obj) (jo-variant-p (cadr (jpred-args o)) (cadr (jpred-args obj))))
          (if (jpred-tms o)
              (%tms-tell o :false (list :rule 'single-valued (cons obj :true)))
              (%jo-set-truth o :false)))))))

(defun %jo-find-object-method (type slot-name)
  (dolist (n (jo-type-closure type))
    (let ((m (gethash (cons n slot-name) *jo-object-methods*))) (when m (return m)))))

(defmacro jo-define-object-method ((fspec type) lambda-list &body body)
  "(define-object-method ((setf status) adder) (value predication) ...): called when the slot STATUS of an ADDER changes,
for slots declared :object-notifying.  SELF is the object."
  `(setf (gethash (cons ',type ',(if (consp fspec) (cadr fspec) fspec)) *jo-object-methods*)
         (lambda (self ,@lambda-list) ,@body)))

(defun %jo-slot-hook (obj def old new)
  "Called when the truth value of the stored predication OBJ changes from OLD to NEW (see %JO-SET-TRUTH)."
  (case (jpdef-slotmodel def)
    (:value-of
     (let ((slot (car (jpred-args obj))) (value (cadr (jpred-args obj))))
       (when (jslot-p slot)
         (when (eq new :true)
           (%jo-enforce-single slot obj)
           (%jo-propagate-equal slot value obj))
         (dolist (a (reverse (jslot-actions slot))) (funcall (cdr a) slot value obj old))
         (when (jo-slot-spec-value slot :object-notifying)
           (let ((m (%jo-find-object-method (jobject-type (jslot-object slot)) (jslot-name slot))))
             (when m (funcall m (jslot-object slot) value obj)))))))
    (:equated
     (when (eq new :true)
       (let ((a (car (jpred-args obj))) (b (cadr (jpred-args obj))))
         (when (and (jslot-p a) (jslot-p b)) (jo-add-link a b)))))))

(defun jo-add-action (path function &optional (name :action))
  "Attach FUNCTION to a slot (it must be declared :attached-actions): it is called with the slot, its value, the predication and the
previous truth value whenever the value changes or is removed."
  (let ((slot (jo-fetch-slot path)))
    (unless (jo-slot-spec-value slot :attached-actions) (jo-error "The slot ~S was not declared :attached-actions" slot))
    (setf (jslot-actions slot) (acons name function (remove name (jslot-actions slot) :key #'car)))
    name))

(defun jo-remove-action (path &optional (name :action))
  (let ((slot (jo-fetch-slot path)))
    (setf (jslot-actions slot) (remove name (jslot-actions slot) :key #'car))
    name))

;;; ---- the predicates ----------------------------------------------------------------------------------------------------------------

(defun %jo-canon-path (a)
  (let ((a (jo-deref a)))
    (cond ((jslot-p a) a)
          ((and (consp a) (jo-ground-p a))
           (let ((r (jo-resolve-path a)))
             (unless (jslot-p r) (jo-error "The path ~S names an object, not a slot" a))
             r))
          ((consp a) (or (jo-path-to-slot a) a))
          (t a))))

(defun %jo-canon-value-of (tms)
  "The canonicalizer of value-of (TMS false) or ltms:value-of (TMS true): the slot must be truth maintained exactly when TMS."
  (lambda (args)
    (let ((slot (%jo-canon-path (car args))))
      (when (and (jslot-p slot) (not (eq (and tms t) (jo-slot-tms-p slot))))
        (jo-error (if tms "The slot ~S is not truth maintained: use value-of, not ltms:value-of"
                      "The slot ~S is truth maintained: use ltms:value-of, not value-of")
                  slot))
      (cons slot (cdr args)))))
(defun %jo-canon-both (args) (list (%jo-canon-path (car args)) (%jo-canon-path (cadr args))))

(defun %jo-candidate-objects (x)
  (let ((x (jo-deref x)))
    (cond ((jobject-p x) (list x))
          ((jv-p x) (reverse *jo-all-objects*))
          ((and x (symbolp x)) (let ((o (ignore-errors (jo-resolve-path x)))) (and (jobject-p o) (list o))))
          (t nil))))

(defun %jo-solve-object-type-of (g sk)
  (let ((a (jpred-args g)))
    (dolist (obj (%jo-candidate-objects (car a)))
      (dolist (tn (jo-type-closure (jobject-type obj)))
        (let ((m *jo-trail*))
          (when (and (jo-unify (car a) obj) (jo-unify (cadr a) tn))
            (funcall sk (list (%make-jpred (jpred-name g) (list obj tn) :true))))
          (jo-undo m))))))

(defun %jo-solve-part-of (g sk)
  (let ((a (jpred-args g)))
    (dolist (part (%jo-candidate-objects (car a)))
      (when (jobject-parent part)
        (let ((m *jo-trail*))
          (when (and (jo-unify (car a) part) (jo-unify (cadr a) (jobject-parent part)))
            (funcall sk (list (%make-jpred (jpred-name g) (list part (jobject-parent part)) :true))))
          (jo-undo m))))))

(defun %jo-objects-reset ()
  "Forget objects, object types and equalities, and (re)define the four object predicates."
  (clrhash *jo-roots*) (clrhash *jo-object-types*) (clrhash *jo-object-methods*)
  (setq *jo-all-objects* nil *jo-links* nil *jo-object-counter* 0)
  (flet ((def (sym tms &key canon solver ask-only slotmodel)
           (setf (gethash sym *jo-predicates*)
                 (make-jpdef :name sym :lambda-list '(a b) :min 2 :max 2 :tms tms :canon canon :solver solver
                             :ask-only ask-only :slotmodel slotmodel))))
    (def *jo-value-of* nil :canon (%jo-canon-value-of nil) :slotmodel :value-of)
    (def *jo-ltms-value-of* t :canon (%jo-canon-value-of t) :slotmodel :value-of)
    (def *jo-equated* nil :canon #'%jo-canon-both :slotmodel :equated)
    (def *jo-ltms-equated* t :canon #'%jo-canon-both :slotmodel :equated)
    (dolist (p (list (cons "OBJECT-TYPE-OF" #'%jo-solve-object-type-of) (cons "PART-OF" #'%jo-solve-part-of)))
      (def (find-symbol (car p) "JOSHUA") nil :solver (cdr p) :ask-only t)
      (def (find-symbol (car p) "LTMS") t :solver (cdr p) :ask-only t))))

(defun jo-show-objects (&optional (stream *standard-output*))
  "Print the objects with their slots and values."
  (if (null *jo-all-objects*)
      (format stream "There are no Joshua objects.~%")
      (labels ((show (o depth)
                 (let ((pad (make-string (* 2 depth) :initial-element #\Space)))
                   (format stream "~A~A (~(~A~))~%" pad (jobject-name o) (jobject-type o))
                   (dolist (c (jobject-slots o))
                     (let ((v (jo-slot-current-value (cdr c))))
                       (format stream "~A  ~(~A~): ~S~%" pad (car c) v)))
                   (dolist (p (jobject-parts o)) (show (cdr p) (+ depth 1))))))
        (dolist (o (reverse *jo-all-objects*)) (unless (jobject-parent o) (show o 0)))))
  (values))

(define-command (show-joshua-objects :documentation "List the Joshua objects with their slots and values") ()
  (jo-show-objects))

;;; ---- the JOSHUA and LTMS names ------------------------------------------------------------------------------------------------------

(let ((j (find-package "JOSHUA")) (l (find-package "LTMS")))
  (flet ((fn (name f) (let ((s (intern name j))) (setf (symbol-function s) f) (export s j)))
         (mac (name target)
           (let ((s (intern name j)))
             (eval `(defmacro ,s (&rest args) (cons ',target args)))
             (export s j))))
    (setq *jo-value-of* (intern "VALUE-OF" j) *jo-ltms-value-of* (intern "VALUE-OF" l)
          *jo-equated* (intern "EQUATED" j) *jo-ltms-equated* (intern "EQUATED" l))
    (dolist (n '("VALUE-OF" "EQUATED" "OBJECT-TYPE-OF" "PART-OF"))
      (export (intern n j) j) (export (intern n l) l))
    (mac "DEFINE-OBJECT-TYPE" 'jo-define-object-type)
    (mac "DEFINE-OBJECT-METHOD" 'jo-define-object-method)
    (mac "MAKE-OBJECT" 'jo-make-object-form)
    (fn "FIND-OBJECT" #'jo-find-object) (fn "OBJECT-NAME" #'jo-object-name) (fn "OBJECT-TYPE-NAME" #'jo-object-type-name)
    (fn "OBJECTP" #'jobject-p) (fn "SLOTP" #'jslot-p)
    (fn "FETCH-SLOT" #'jo-fetch-slot) (fn "RESOLVE-PATH" #'jo-resolve-path)
    (fn "SLOT-CURRENT-VALUE" #'jo-slot-current-value) (fn "SLOT-CURRENT-PREDICATION" #'jo-slot-current-predication)
    (fn "SLOT-MY-OBJECT" #'jo-slot-my-object) (fn "SLOT-VALUE-OF" #'jo-slot-value-of)
    (fn "MAP-OVER-OBJECTS" #'jo-map-over-objects) (fn "MAP-OVER-SLOTS-OF-OBJECT" #'jo-map-over-slots-of-object)
    (fn "OBJECT-INSTANCE-VARIABLE" #'jo-object-ivar)
    (let ((s (intern "OBJECT-INSTANCE-VARIABLE" j)))
      (eval `(defun (setf ,s) (value object name) (setf (jo-object-ivar object name) value))))
    (fn "ADD-ACTION" #'jo-add-action) (fn "REMOVE-ACTION" #'jo-remove-action)
    (fn "SHOW-OBJECTS" #'jo-show-objects)))

(%jo-objects-reset)
