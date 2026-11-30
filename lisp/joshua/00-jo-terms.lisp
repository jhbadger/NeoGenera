;;;; 00-jo-terms.lisp -- Joshua: logic variables, unification, predications, predicate definitions, the [ ] and ?x reader syntax and
;;;; the macro-time machinery that gives logic variables lexical scope.
;;;;
;;;; Joshua (Symbolics) is an expert-system shell: a database of predications, forward and backward rules, questions and a truth
;;;; maintenance system.  This is a re-implementation of its basic language for NeoGenera (see docs/manual/joshua-manual.md).
;;;;
;;;; Everything lives in package CL like the other tool kits, so internal names carry a JO- / %JO- prefix; the public names are
;;;; aliases exported from the JOSHUA package (40-jo-toolkit.lisp).
;;;;
;;;; Logic variables get lexical scope as follows.  The reader turns ?x into the marker (%JV "?X").  A binder macro (ask, defrule,
;;;; with-unification, ...) collects the markers in its whole text, binds each to a fresh logic variable in a LET and replaces the
;;;; markers by (%JO-VAL var).  Outer binders rewrite nested text first, so an inner binder only sees the variables that are
;;;; still free: nested asks share the variables of the outer one, and recursive functions get fresh variables per call.

(in-package :cl)

;;; The JOSHUA package exists from the start because the variables users bind to steer the system live there: the policy for
;;; resolving contradictions and the streams that questions use.  The engine reads them through their symbols.
(defun %jo-public-variable (name)
  (let* ((p (or (find-package "JOSHUA") (%make-package "JOSHUA" nil nil)))
         (s (intern name p)))
    (eval (list 'defvar s nil))
    (export s p)
    s))

(defvar *jo-policy-symbol* (%jo-public-variable "*CONTRADICTION-POLICY*"))
(defvar *jo-question-input-symbol* (%jo-public-variable "*QUESTION-INPUT*"))
(defvar *jo-question-output-symbol* (%jo-public-variable "*QUESTION-OUTPUT*"))

;;; ---- errors and truth values -------------------------------------------------------------------------------------------------------

(define-condition joshua-error (error)
  ((message :initarg :message :reader joshua-error-message))
  (:report (lambda (c stream) (write-string (joshua-error-message c) stream))))

(defun jo-error (fmt &rest args)
  (error 'joshua-error :message (apply #'format nil fmt args)))

(defvar *jo-true* :true "The truth value of a predication known to be true.")
(defvar *jo-false* :false "The truth value of a predication known to be false.")
(defvar *jo-unknown* :unknown "The truth value of a predication with no valid reason supporting it.")
(defvar *jo-contradictory* :contradictory "The transient truth value of a predication believed both true and false.")

;;; ---- logic variables and the trail ---------------------------------------------------------------------------------------------------

(defstruct (unbound-logic-variable (:conc-name jv-) (:constructor %make-jv (name)) (:copier nil) (:predicate jv-p))
  name (val '%jo-unbound))

(defvar *jo-trail* nil "Variables bound since the oldest mark still in use, newest first.")

(defun jo-deref (x)
  "X with bound logic variables followed to their value (an unbound variable stays itself)."
  (loop (if (and (jv-p x) (not (eq (jv-val x) '%jo-unbound))) (setq x (jv-val x)) (return x))))

(defun jo-bind (v value)
  (setf (jv-val v) value)
  (push v *jo-trail*)
  t)

(defun jo-undo (mark)
  "Unbind every variable bound since MARK (a previous value of *JO-TRAIL*)."
  (loop (when (eq *jo-trail* mark) (return))
        (when (null *jo-trail*) (return))
        (setf (jv-val (car *jo-trail*)) '%jo-unbound)
        (setq *jo-trail* (cdr *jo-trail*))))

(defmethod print-object ((v unbound-logic-variable) stream)
  (let ((x (jo-deref v)))
    (if (jv-p x)
        (format stream "~A" (or (jv-name x) "?"))
        (prin1 x stream))))

(defun jo-occurs (v x)
  "True when the unbound variable V occurs in X."
  (let ((x (jo-deref x)))
    (cond ((eq v x) t)
          ((consp x) (or (jo-occurs v (car x)) (jo-occurs v (cdr x))))
          ((jpred-p x) (jo-occurs v (jpred-args x)))
          (t nil))))

(defun jo-unify (a b)
  "Unify A and B (predications, lists, variables, atoms), binding variables on the trail.  True on success; the caller undoes."
  (let ((a (jo-deref a)) (b (jo-deref b)))
    (cond ((eq a b) t)
          ((jv-p a) (if (or (atom b) (not (jo-occurs a b))) (jo-bind a b) nil))
          ((jv-p b) (if (or (atom a) (not (jo-occurs b a))) (jo-bind b a) nil))
          ((and (consp a) (jslot-p b)) (%jo-unify-path-slot a b))
          ((and (consp b) (jslot-p a)) (%jo-unify-path-slot b a))
          ((and (consp a) (consp b)) (and (jo-unify (car a) (car b)) (jo-unify (cdr a) (cdr b))))
          ((and (jpred-p a) (jpred-p b))
           (and (eq (jpred-name a) (jpred-name b)) (jo-unify (jpred-args a) (jpred-args b))))
          ((or (consp a) (consp b) (jpred-p a) (jpred-p b)) nil)
          (t (equal a b)))))

(defun %jo-unify-path-slot (path slot)
  "A path written with logic variables against a slot: it names the slot if it resolves to it, else it must be (object slot-name)."
  (let ((r (jo-path-to-slot path)))
    (if r
        (eq r slot)
        (jo-unify path (list (jslot-object slot) (jslot-name slot))))))

(defun jo-variant-p (a b)
  "True when A and B are the same up to the names of their unbound logic variables."
  (let ((map1 nil) (map2 nil))
    (labels ((v (a b)
               (let ((a (jo-deref a)) (b (jo-deref b)))
                 (cond ((and (jv-p a) (jv-p b))
                        (let ((e1 (assoc a map1)) (e2 (assoc b map2)))
                          (cond ((and (null e1) (null e2)) (push (cons a b) map1) (push (cons b a) map2) t)
                                (t (and e1 e2 (eq (cdr e1) b) (eq (cdr e2) a))))))
                       ((or (jv-p a) (jv-p b)) nil)
                       ((and (consp a) (consp b)) (and (v (car a) (car b)) (v (cdr a) (cdr b))))
                       ((and (jpred-p a) (jpred-p b))
                        (and (eq (jpred-name a) (jpred-name b)) (eq (jpred-truth a) (jpred-truth b)) (v (jpred-args a) (jpred-args b))))
                       ((or (consp a) (consp b) (jpred-p a) (jpred-p b)) nil)
                       (t (equal a b))))))
      (v a b))))

(defun jo-ground-p (x)
  "True when X contains no unbound logic variable."
  (let ((x (jo-deref x)))
    (cond ((jv-p x) nil)
          ((consp x) (and (jo-ground-p (car x)) (jo-ground-p (cdr x))))
          ((jpred-p x) (jo-ground-p (jpred-args x)))
          (t t))))

(defun jo-resolve (x)
  "A copy of X with every bound variable replaced by its value (unbound variables are shared)."
  (let ((x (jo-deref x)))
    (cond ((consp x) (cons (jo-resolve (car x)) (jo-resolve (cdr x))))
          ((and (jpred-p x) (not (jpred-db x)))
           (let ((p (%make-jpred (jpred-name x) (jo-resolve (jpred-args x)) (jpred-truth x)))) p))
          (t x))))

;;; ---- predications -----------------------------------------------------------------------------------------------------------------------

(defstruct (jpred (:copier nil) (:constructor %make-jpred (name args truth)))
  name args truth
  (db nil)            ; true for the object stored in the database
  (justs nil)         ; TMS justifications, current support first
  (consequents nil)   ; database predications whose justifications mention this one
  (deleted nil)
  (tms nil))

;;; objects and slots of the object facility (50-jo-objects.lisp); defined here because unification must know them
(defstruct (jobject (:copier nil) (:constructor %make-jobject (type name parent)))
  type name parent (parts nil) (slots nil) (ivars nil) (id 0))

(defstruct (jslot (:copier nil) (:constructor %make-jslot (object name spec)))
  object name spec (actions nil))

(defun jo-slot-path (s)
  "The path of the slot S: the names from the root object through the parts to the slot."
  (let ((names (list (jslot-name s))) (o (jslot-object s)))
    (loop (when (null o) (return))
          (push (jobject-name o) names)
          (setq o (jobject-parent o)))
    names))

(defmethod print-object ((o jobject) stream) (format stream "#<~A ~A>" (jobject-type o) (jo-slot-path-of-object o)))
(defmethod print-object ((s jslot) stream) (prin1 (jo-slot-path s) stream))

(defun jo-slot-path-of-object (o)
  (let ((names nil))
    (loop (when (null o) (return)) (push (jobject-name o) names) (setq o (jobject-parent o)))
    names))

(defun %jo-conn-name (s)
  "One of :AND :OR :NOT when the symbol S names a logical connective, else NIL."
  (and (symbolp s)
       (let ((n (symbol-name s)))
         (cond ((string= n "AND") :and) ((string= n "OR") :or) ((string= n "NOT") :not) (t nil)))))

(defun %jo-modal-name (s)
  (and (symbolp s)
       (let ((n (symbol-name s)))
         (cond ((string= n "KNOWN") :known) ((string= n "PROVABLE") :provable) (t nil)))))

(defun jo-pred-p (x) (jpred-p x))

(defmethod print-object ((p jpred) stream)
  (let ((neg (eq (jpred-truth p) :false)))
    (when neg (write-string "[NOT " stream))
    (write-string "[" stream)
    (write-string (if (symbolp (jpred-name p)) (symbol-name (jpred-name p)) (princ-to-string (jpred-name p))) stream)
    (let ((a (jpred-args p)))
      (loop (cond ((null a) (return))
                  ((consp a) (write-string " " stream) (prin1 (car a) stream) (setq a (cdr a)))
                  (t (let ((x (jo-deref a)))
                       (cond ((consp x) (setq a x))
                             ((null x) (return))
                             (t (write-string " . " stream) (prin1 x stream) (return))))))))
    (write-string "]" stream)
    (when neg (write-string "]" stream))))

;;; ---- predicate definitions ----------------------------------------------------------------------------------------------------------------

(defstruct (jpdef (:copier nil)) name lambda-list (min 0) (max nil) tms (methods nil) options (data t) (rules t) (questions t)
  canon solver ask-only slotmodel)   ; object facility: argument canonicalizer, ask-only solver, "cannot be told", slot behaviour

(defvar *jo-predicates* (make-hash-table :test 'eq) "Defined predicates: symbol -> JPDEF.")
(defvar *jo-predicate-order* nil "Predicate names in order of definition, newest first.")

(defun %jo-arglist-bounds (ll)
  "(values min max) number of arguments the lambda list LL accepts (MAX nil with &rest)."
  (let ((min 0) (max 0) (mode :req))
    (dolist (x ll)
      (cond ((eq x '&optional) (setq mode :opt))
            ((eq x '&rest) (setq mode :rest))
            ((eq mode :req) (setq min (+ min 1) max (+ max 1)))
            ((eq mode :opt) (setq max (+ max 1)))
            (t (setq max nil))))
    (when (eq mode :rest) (setq max nil))
    (values min max)))

(defun %jo-option-names (options)
  "The names (upcase strings) of the models and mixins in OPTIONS: each option is a model name or a list of them."
  (let ((names nil))
    (dolist (o options)
      (cond ((symbolp o) (when o (push (symbol-name o) names)))
            ((consp o) (dolist (x o) (when (and x (symbolp x)) (push (symbol-name x) names))))))
    names))

(defun jo-define-predicate (name lambda-list &optional options)
  "Define the predicate NAME; LAMBDA-LIST names its arguments.  OPTIONS may contain (ltms:ltms-predicate-model)."
  (when (%jo-conn-name name) (jo-error "~S is a Joshua connective and cannot be defined as a predicate" name))
  (multiple-value-bind (min max) (%jo-arglist-bounds lambda-list)
    (let* ((names (%jo-option-names options))
           (d (make-jpdef :name name :lambda-list lambda-list :min min :max max
                          :tms (and (member "LTMS-PREDICATE-MODEL" names :test #'string=) t) :options options)))
      ;; the ask-...-only mixins say which of the database, the rules and the questions ASK uses for goals on this predicate
      (flet ((only (data rules questions) (setf (jpdef-data d) data (jpdef-rules d) rules (jpdef-questions d) questions)))
        (dolist (n names)
          (cond ((string= n "ASK-DATA-ONLY-MIXIN") (only t nil nil))
                ((string= n "ASK-RULES-ONLY-MIXIN") (only nil t nil))
                ((string= n "ASK-QUESTIONS-ONLY-MIXIN") (only nil nil t))
                ((string= n "ASK-DATA-AND-RULES-ONLY-MIXIN") (only t t nil))
                ((string= n "ASK-DATA-AND-QUESTIONS-ONLY-MIXIN") (only t nil t))
                ((string= n "ASK-RULES-AND-QUESTIONS-ONLY-MIXIN") (only nil t t)))))
      (unless (gethash name *jo-predicates*) (push name *jo-predicate-order*))
      (setf (gethash name *jo-predicates*) d)
      name)))

(defun jo-undefine-predicate (name)
  "Remove the definition of the predicate NAME (predications already built with it stay where they are)."
  (when (gethash name *jo-predicates*)
    (remhash name *jo-predicates*)
    (setq *jo-predicate-order* (remove name *jo-predicate-order*)))
  name)

(defun jo-predicate-definition (name) (gethash name *jo-predicates*))

(defun %jo-arg-count (args)
  (let ((n 0) (a (jo-deref args)))
    (loop (cond ((consp a) (setq n (+ n 1) a (jo-deref (cdr a)))) (t (return))))
    (values n (null a))))

(defun jo-check-predicate (name args)
  (let ((d (gethash name *jo-predicates*)))
    (unless d (jo-error "~S is not a defined Joshua predicate: use define-predicate first" name))
    (multiple-value-bind (n proper) (%jo-arg-count args)
      (when (and proper (or (< n (jpdef-min d)) (and (jpdef-max d) (> n (jpdef-max d)))))
        (jo-error "The predicate ~A takes ~A, but ~D argument~:P ~:*~[were~;was~:;were~] given in ~S"
                  (symbol-name name)
                  (let ((lo (jpdef-min d)) (hi (jpdef-max d)))
                    (cond ((null hi) (format nil "at least ~D argument~:P" lo))
                          ((= lo hi) (format nil "~D argument~:P" lo))
                          (t (format nil "~D to ~D arguments" lo hi))))
                  n (cons name args))))
    d))

(defun jo-make-pred (name args &optional (truth :true))
  "Build a (free-floating) predication; checks the predicate is defined and the argument count fits."
  (unless (%jo-conn-name name)
    (unless (%jo-modal-name name)
      (let ((d (jo-check-predicate name args)))
        (when (jpdef-canon d) (setq args (funcall (jpdef-canon d) args))))))
  (%make-jpred name args truth))

(defun jo-make-predication (name &rest args)
  "Construct a predication from the predicate NAME and ARGS (the [ ] syntax expands into this)."
  (jo-make-pred name args :true))

;;; ---- templates --------------------------------------------------------------------------------------------------------------------------
;;; A template is data with the markers (%JV name) (a named variable), (%JA) (anonymous), (%JC i) (the value of closure i) and
;;; (%JP name truth . args) (a predication).  JO-INST builds the predications from it; ENV is a cell whose car is an alist
;;; (name . variable) that is extended as new names are met.

(defun jo-env-var (env name)
  (let ((e (assoc name (car env) :test #'string=)))
    (if e
        (cdr e)
        (let ((v (%make-jv name)))
          (push (cons name v) (car env))
          v))))

(defun jo-inst (tm env cl)
  (cond ((atom tm) tm)
        ((eq (car tm) '%jv) (jo-env-var env (cadr tm)))
        ((eq (car tm) '%ja) (%make-jv nil))
        ((eq (car tm) '%jc) (funcall (svref cl (cadr tm))))
        ((eq (car tm) '%jp) (jo-make-pred (cadr tm) (jo-inst (cdddr tm) env cl) (caddr tm)))
        (t (cons (jo-inst (car tm) env cl) (jo-inst (cdr tm) env cl)))))

(defun jo-inst-top (tm alist closures)
  (jo-inst tm (list alist) closures))

;;; ---- the reader syntax --------------------------------------------------------------------------------------------------------------

(defun %jo-delimiter-p (c)
  (or (member c '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\[ #\] #\" #\' #\; #\, #\`))
      nil))

(defun %jo-skip-space (stream)
  (loop (let ((c (peek-char nil stream nil nil t)))
          (cond ((null c) (return))
                ((member c '(#\Space #\Tab #\Newline #\Return #\Page)) (read-char stream))
                ((char= c #\;) (read-line stream nil))
                (t (return))))))

(defun %jo-read-qmark (stream char)
  (declare (ignore char))
  (let ((chars nil))
    (loop (let ((c (peek-char nil stream nil nil t)))
            (if (or (null c) (%jo-delimiter-p c)) (return) (progn (read-char stream) (push c chars)))))
    (if (null chars)
        (list '%ja)
        (list '%jv (string-upcase (concatenate 'string "?" (coerce (nreverse chars) 'string)))))))

(defvar *jo-bracket-depth* 0 "Greater than zero while a [ ] predication is being read: there a comma means \"evaluate\".")

(defun %jo-read-comma (stream char)
  (if (> *jo-bracket-depth* 0)
      (progn (when (eql (peek-char nil stream nil nil t) #\@) (read-char stream))
             (list '%comma (read stream t nil t)))
      (funcall (get-macro-character char nil) stream char)))

(defun %jo-read-bracket (stream char)
  (declare (ignore char))
  (let ((items nil) (tail nil) (*jo-bracket-depth* (+ *jo-bracket-depth* 1)))
    (loop
      (%jo-skip-space stream)
      (let ((c (peek-char nil stream nil nil t)))
        (cond ((null c) (error "READ error: end of file inside a [ ] predication"))
              ((char= c #\]) (read-char stream) (return))
              ((char= c #\,)
               (read-char stream)
               (when (eql (peek-char nil stream nil nil t) #\@) (read-char stream))
               (push (list '%comma (read stream t nil t)) items))
              ((and (char= c #\.) items
                    (progn (read-char stream)
                           (let ((d (peek-char nil stream nil nil t)))
                             (or (null d) (%jo-delimiter-p d)
                                 (progn (unread-char c stream) nil)))))
               (%jo-skip-space stream)
               (setq tail (read stream t nil t))
               (%jo-skip-space stream)
               (unless (eql (peek-char nil stream nil nil t) #\]) (error "READ error: expected ] after the tail of a predication"))
               (read-char stream)
               (return))
              (t (push (read stream t nil t) items)))))
    (when (null items) (error "READ error: empty predication []"))
    (list '%pred (let ((l (nreverse items))) (if tail (append l tail) l)))))

(defvar *joshua-readtable* nil "The readtable with Joshua syntax: [predicate args], ?variables and ,expressions inside brackets.")

(defun jo-make-readtable ()
  (let ((rt (copy-readtable nil)))
    (set-macro-character #\[ #'%jo-read-bracket nil rt)
    (set-macro-character #\] (lambda (s c) (declare (ignore s c)) (error "READ error: unmatched ]")) nil rt)
    (set-macro-character #\? #'%jo-read-qmark t rt)
    (set-macro-character #\, #'%jo-read-comma nil rt)
    rt))

(defun jo-enable-syntax ()
  "Switch the current readtable to Joshua syntax (inside LOAD this lasts until the end of the file)."
  (unless *joshua-readtable* (setq *joshua-readtable* (jo-make-readtable)))
  (setq *readtable* *joshua-readtable*)
  t)

(defun jo-disable-syntax ()
  "Return the current readtable to the standard syntax."
  (setq *readtable* (copy-readtable nil))
  t)

(defun jo-read-from-string (string)
  "Read one form from STRING with Joshua syntax."
  (unless *joshua-readtable* (setq *joshua-readtable* (jo-make-readtable)))
  (let ((*readtable* *joshua-readtable*))
    (values (read-from-string string))))

;;; ---- the macro-time walker ----------------------------------------------------------------------------------------------------------

(defun %jv (name)
  (jo-error "The logic variable ~A is used outside any Joshua construct that binds it (ask, defrule, with-unification ...)" name))

(defun %ja () (%make-jv nil))

(defun %jo-val (v)
  "The value of the logic variable V, or V itself when it is unbound."
  (jo-deref v))

(defun %jo-collect-vars (form)
  "The names of the variables (%JV name) in FORM, in order of first appearance."
  (let ((acc nil))
    (labels ((walk (f)
               (cond ((atom f) nil)
                     ((and (eq (car f) '%jv) (stringp (cadr f))) (unless (member (cadr f) acc :test #'string=) (push (cadr f) acc)))
                     (t (walk (car f)) (walk (cdr f))))))
      (walk form))
    (nreverse acc)))

(defun %jo-make-varmap (names)
  (mapcar (lambda (n) (cons n (make-symbol n))) names))

(defun %jo-varmap-bindings (varmap)
  (mapcar (lambda (e) (list (cdr e) (list '%make-jv (car e)))) varmap))

(defun %jo-subst-tmpl (tm varmap)
  "Substitute inside the code of the (%comma e) parts of a predication template; the markers of the template stay."
  (cond ((atom tm) tm)
        ((eq (car tm) '%comma) (list '%comma (%jo-subst (cadr tm) varmap)))
        ((eq (car tm) '%pred) (list '%pred (%jo-subst-tmpl (cadr tm) varmap)))
        (t (cons (%jo-subst-tmpl (car tm) varmap) (%jo-subst-tmpl (cdr tm) varmap)))))

(defun %jo-subst (form varmap)
  "FORM (Lisp code) with each variable marker replaced by a reference to its lexical variable in VARMAP, and every
predication annotated with the variables in scope."
  (cond ((atom form) form)
        ((eq (car form) '%jv)
         (let ((e (assoc (cadr form) varmap :test #'string=)))
           (if e (list '%jo-val (cdr e)) form)))
        ((eq (car form) '%pred) (list '%pred* varmap (%jo-subst-tmpl (cadr form) varmap)))
        ((eq (car form) '%pred*) (list '%pred* (append varmap (cadr form)) (%jo-subst-tmpl (caddr form) varmap)))
        ((eq (car form) 'quote) form)
        (t (cons (%jo-subst (car form) varmap) (%jo-subst (cdr form) varmap)))))

;;; ---- parsing predication forms ------------------------------------------------------------------------------------------------------

(defvar *jo-closures* nil "While parsing: (count . reversed forms) of the comma expressions met.")

(defun %jo-add-closure (form)
  (let ((i (car *jo-closures*)))
    (setf (car *jo-closures*) (+ i 1))
    (push form (cdr *jo-closures*))
    i))

(defun %jo-parse-item (x)
  (cond ((atom x) x)
        ((eq (car x) '%jv) x)
        ((eq (car x) '%ja) x)
        ((eq (car x) '%comma) (list '%jc (%jo-add-closure (cadr x))))
        ((eq (car x) '%pred) (%jo-parse-pred (cadr x)))
        ((eq (car x) '%pred*) (%jo-parse-pred (caddr x)))
        (t (cons (%jo-parse-item (car x)) (%jo-parse-item (cdr x))))))

(defun %jo-flip (tm)
  (list* '%jp (cadr tm) (if (eq (caddr tm) :true) :false :true) (cdddr tm)))

(defun %jo-parse-pred (items)
  "The template of the predication [ITEMS...]."
  (let ((name (car items)))
    (cond ((eq (%jo-conn-name name) :not)
           (let ((tm (%jo-parse-item (cadr items))))
             (unless (and (consp tm) (eq (car tm) '%jp) (not (%jo-conn-name (cadr tm))))
               (jo-error "[NOT ...] must contain a single predication, not ~S" (cadr items)))
             (%jo-flip tm)))
          ((not (symbolp name)) (jo-error "The first element of a predication must be a predicate name, not ~S" name))
          (t (list* '%jp name :true (%jo-parse-item (cdr items)))))))

(defmacro %pred* (bound items)
  "A predication built at run time; BOUND is an alist (name . lexical variable) of the logic variables already in scope."
  (let* ((*jo-closures* (list 0)) (tm (%jo-parse-pred items)) (forms (reverse (cdr *jo-closures*))))
    `(jo-inst-top ',tm (list ,@(mapcar (lambda (b) `(cons ,(car b) ,(cdr b))) bound))
                  (vector ,@(mapcar (lambda (f) `(lambda () ,f)) forms)))))

(defmacro %pred (items)
  (let ((names (%jo-collect-vars (list 'quote (%jo-comma-payloads items)))))
    (if names
        (let ((vm (%jo-make-varmap names)))
          `(let ,(%jo-varmap-bindings vm) ,(%jo-subst (list '%pred items) vm)))
        `(%pred* nil ,items))))

(defun %jo-comma-payloads (tm)
  "The code of the (%comma e) parts of TM, as a list."
  (cond ((atom tm) nil)
        ((eq (car tm) '%comma) (list (cadr tm)))
        (t (append (%jo-comma-payloads (car tm)) (%jo-comma-payloads (cdr tm))))))
