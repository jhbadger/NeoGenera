;;;; 10-jo-database.lisp -- Joshua: the predication database, TELL, UNTELL, CLEAR and the tracing hooks.
;;;;
;;;; The database keeps one object per predication (the same object holds [p ...] and [not [p ...]], they differ in the truth
;;;; value).  Per predicate there is a list of the objects (newest first), a hash table for ground predications, a list of the
;;;; non-ground ones and a first-argument index.  Deleting an object marks it DELETED so that searches in progress skip it.

(in-package :cl)

(defstruct (jpinfo (:copier nil))
  name
  (facts nil)                                      ; all objects, newest first
  (ground (make-hash-table :test 'equal))          ; ground argument list -> object
  (nonground nil)
  (index (make-hash-table :test 'equal))           ; first argument -> objects
  (other nil))                                     ; objects whose first argument is not an atom

(defvar *jo-db* (make-hash-table :test 'eq) "Predicate name -> JPINFO.")
(defvar *jo-db-order* nil "The predicate names with a JPINFO, newest first.")

(defun jo-info (name &optional create)
  (or (gethash name *jo-db*)
      (and create
           (progn (push name *jo-db-order*)
                  (setf (gethash name *jo-db*) (make-jpinfo :name name))))))

(defun %jo-key-atom-p (x)
  (or (symbolp x) (numberp x) (stringp x) (characterp x) (jslot-p x) (jobject-p x)))

(defun %jo-first-key (args)
  "(values key t) when the first of ARGS is an atom usable as an index key."
  (let ((a (jo-deref args)))
    (if (consp a)
        (let ((x (jo-deref (car a))))
          (if (%jo-key-atom-p x) (values x t) (values nil nil)))
        (values nil nil))))

(defun %jo-db-insert (obj)
  (let ((info (jo-info (jpred-name obj) t)) (args (jpred-args obj)))
    (push obj (jpinfo-facts info))
    (if (jo-ground-p args)
        (setf (gethash args (jpinfo-ground info)) obj)
        (push obj (jpinfo-nonground info)))
    (multiple-value-bind (k ok) (%jo-first-key args)
      (if ok (push obj (gethash k (jpinfo-index info))) (push obj (jpinfo-other info))))
    obj))

(defun %jo-db-remove (obj)
  (let ((info (jo-info (jpred-name obj))) (args (jpred-args obj)))
    (setf (jpred-deleted obj) t)
    (when info
      (setf (jpinfo-facts info) (remove obj (jpinfo-facts info)))
      (when (eq (gethash args (jpinfo-ground info)) obj) (remhash args (jpinfo-ground info)))
      (setf (jpinfo-nonground info) (remove obj (jpinfo-nonground info)))
      (multiple-value-bind (k ok) (%jo-first-key args)
        (if ok
            (let ((rest (remove obj (gethash k (jpinfo-index info)))))
              (if rest (setf (gethash k (jpinfo-index info)) rest) (remhash k (jpinfo-index info))))
            (setf (jpinfo-other info) (remove obj (jpinfo-other info))))))
    obj))

(defun %jo-db-find (name args)
  "The database object for the predication NAME ARGS (or a variant of it), or NIL."
  (let ((info (jo-info name)))
    (and info
         (if (jo-ground-p args)
             (gethash args (jpinfo-ground info))
             (find-if (lambda (o) (jo-variant-p (jpred-args o) args)) (jpinfo-nonground info))))))

(defun %jo-db-candidates (info args)
  "The objects of INFO that could match a pattern with arguments ARGS (using the first-argument index)."
  (multiple-value-bind (k ok) (%jo-first-key args)
    (if ok
        (append (gethash k (jpinfo-index info)) (jpinfo-other info))
        (jpinfo-facts info))))

(defun jo-database-objects ()
  "Every object in the database, in the order of the predicates' first use."
  (let ((all nil))
    (dolist (name (reverse *jo-db-order*))
      (let ((info (gethash name *jo-db*)))
        (when info (dolist (o (reverse (jpinfo-facts info))) (push o all)))))
    (nreverse all)))

;;; ---- tracing --------------------------------------------------------------------------------------------------------------------------

(defvar *jo-trace* nil "The kinds of events being traced: any of :predications :forward :backward :tms :questions.")
(defvar *jo-trace-depth* 0 "Indentation level of the trace output (the depth of rule firings).")
(defvar *jo-trace-rules* nil "When non-NIL, only the rules with these names are traced.")

(defun jo-tracing-p (kind) (and (member kind *jo-trace*) t))

(defun jo-trace-message (kind fmt &rest args)
  (when (member kind *jo-trace*)
    (fresh-line)
    (dotimes (i (min 40 *jo-trace-depth*)) (write-string "| "))
    (apply #'format t fmt args)
    (terpri)))

;;; ---- truth values -----------------------------------------------------------------------------------------------------------------------

(defun %jo-set-truth (obj new)
  "Make NEW the truth value of OBJ; forward rules run when it becomes visible (true or false) with a different value."
  (let ((old (jpred-truth obj)))
    (unless (eq old new)
      (setf (jpred-truth obj) new)
      (when (jpred-db obj)
        (let ((d (gethash (jpred-name obj) *jo-predicates*)))
          (when (and d (jpdef-slotmodel d)) (%jo-slot-hook obj d old new)))
        (when (member new '(:true :false))
          (%jo-forward-new obj))))
    old))

;;; ---- TELL, UNTELL, CLEAR -------------------------------------------------------------------------------------------------------------

(defvar *jo-current-just* nil
  "While a forward rule fires: its justification (:rule name . supports), the default for the predications it tells.")

(defun %jo-tell-atom (p just)
  (let* ((name (jpred-name p))
         (def (jo-check-predicate name (jpred-args p)))
         (truth (progn (when (jpdef-ask-only def) (jo-error "~A is an ask-only predicate: it cannot be told" (symbol-name name)))
                       (jpred-truth p)))
         (args (jo-resolve (jpred-args p)))
         (obj (%jo-db-find name args))
         (newp (null obj)))
    (jo-trace-message :predications "Telling ~S" p)
    (when newp
      (setq obj (%make-jpred name args :unknown))
      (setf (jpred-db obj) t (jpred-tms obj) (jpdef-tms def))
      (%jo-db-insert obj))
    (if (jpdef-tms def)
        (%tms-tell obj truth (or just *jo-current-just* :premise))
        (%jo-set-truth obj truth))
    (values obj newp)))

(defun jo-tell (p &key justification)
  "Enter the predication P into the database; returns the database object and T when it is new.  A compound [and ...] enters
each of its parts.  JUSTIFICATION is NIL (a premise, or the rule being fired), a symbol (a primitive justification) or a list
(mnemonic antecedents) for the truth maintenance system."
  (let ((p (jo-deref p)))
    (unless (jpred-p p) (jo-error "tell needs a predication, not ~S" p))
    (case (%jo-conn-name (jpred-name p))
      (:and (dolist (c (jpred-args p)) (jo-tell c :justification justification)) p)
      (:or (jo-error "A disjunction cannot be told: ~S" p))
      (t (%jo-tell-atom p justification)))))

(defun jo-untell (obj)
  "Remove the database predication OBJ (the object stored in the database, not a copy)."
  (unless (and (jpred-p obj) (jpred-db obj))
    (jo-error "untell needs the predication object stored in the database, not ~S" obj))
  (unless (jpred-deleted obj)
    (jo-trace-message :predications "Untelling ~S" obj)
    (if (jpred-tms obj)
        (%tms-retract-object obj)
        (%jo-set-truth obj :unknown))
    (%jo-db-remove obj))
  nil)

(defun jo-clear (&optional (clear-database t) undefrule-rules)
  "Remove every predication from the database; with UNDEFRULE-RULES also every rule and question."
  (when clear-database
    (dolist (name *jo-db-order*)
      (let ((info (gethash name *jo-db*)))
        (when info (dolist (o (jpinfo-facts info)) (setf (jpred-deleted o) t (jpred-justs o) nil (jpred-consequents o) nil)))))
    (clrhash *jo-db*)
    (setq *jo-db-order* nil)
    (%jo-clear-agenda))
  (when undefrule-rules (%jo-clear-rules))
  t)

(defun jo-copy-object-if-necessary (x)
  "A stable copy of X, with the current values of its logic variables; database predications are returned as they are."
  (if (and (jpred-p x) (jpred-db x)) x (jo-resolve x)))

;;; ---- displaying -------------------------------------------------------------------------------------------------------------------------

(defun %jo-bare-string (obj)
  "OBJ as [P ARGS] without the NOT wrapper of a false predication."
  (let ((s (with-output-to-string (o) (prin1 obj o))))
    (if (eq (jpred-truth obj) :false) (subseq s 5 (- (length s) 1)) s)))

(defun jo-matching-objects (pattern opposite)
  "The database objects that unify with PATTERN (every object when PATTERN is NIL); without OPPOSITE only those whose truth
value is the pattern's."
  (let ((out nil))
    (dolist (o (jo-database-objects))
      (when (member (jpred-truth o) '(:true :false))
        (if (null pattern)
            (push o out)
            (when (and (eq (jpred-name o) (jpred-name pattern))
                       (or opposite (eq (jpred-truth o) (jpred-truth pattern))))
              (let ((m *jo-trail*))
                (when (jo-unify (jpred-args pattern) (jpred-args o)) (push o out))
                (jo-undo m))))))
    (nreverse out)))

(defun jo-show-database (&optional pattern (opposite t) (stream *standard-output*))
  "Print the database: the true things, then the false things (only those matching PATTERN, a predication, if given)."
  (let ((objs (jo-matching-objects pattern opposite)) (*standard-output* stream))
    (flet ((section (title truth)
             (format t "~A~%" title)
             (let ((l (remove-if-not (lambda (o) (eq (jpred-truth o) truth)) objs)))
               (if l (dolist (o l) (format t "   ~A~%" (%jo-bare-string o))) (format t "   None~%")))))
      (section "True things" :true)
      (section "False things" :false))
    (values)))
