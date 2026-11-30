;;;; 30-jo-tms.lisp -- Joshua: the truth maintenance system (LTMS model), JUSTIFY, UNJUSTIFY, SUPPORT, EXPLAIN.
;;;;
;;;; A predicate defined with (ltms:ltms-predicate-model) keeps, per database object, a list of justifications.  A justification
;;;; has a polarity (it supports the predication true or false) and is either primitive (a premise, an assumption, ...) or
;;;; compound: a rule name and the (object . truth) antecedents that fired it.  A justification is valid when it is primitive
;;;; (except :none) or when all its antecedents currently have the truth value it needs.  An object is true or false when it has a
;;;; valid justification of that polarity, unknown when it has none, contradictory when it has valid ones of both polarities.
;;;;
;;;; Adding a justification only ever makes more things believed, so it is propagated forward.  Removing one may remove belief
;;;; from the whole cone of its consequents: those are reset to unknown and re-derived from the primitive justifications, which
;;;; keeps circular support from holding itself up.  A contradiction is resolved by retracting its single assumption, or else by
;;;; signalling JOSHUA-CONTRADICTION with a restart that retracts one of the culprits.

(in-package :cl)

(defstruct (jjust (:copier nil))
  polarity kind mnemonic antecedents (seq 0))

(defvar *jo-just-seq* 0)

(define-condition joshua-contradiction (joshua-error)
  ((%object :initarg :object :reader joshua-contradiction-object)
   (%culprits :initarg :culprits :reader joshua-contradiction-culprits)
   (%support :initarg :support :initform nil :reader tms-contradiction-support)
   (%premises :initarg :premises :initform nil :reader tms-contradiction-premises)
   (%non-premises :initarg :non-premises :initform nil :reader tms-contradiction-non-premises))
  (:report (lambda (c stream)
             (format stream "~A" (joshua-error-message c))))
  (:documentation "A contradiction the truth maintenance system could not resolve by itself.  CULPRITS are the primitive
justifications, as (object . justification), one of which can be retracted with the restart UNJUSTIFY-CULPRIT."))

(define-condition tms-contradiction (joshua-contradiction) ()
  (:documentation "A contradiction whose primitive support includes assumptions (several of them): one of those can be retracted."))

(define-condition tms-hard-contradiction (joshua-contradiction) ()
  (:documentation "A contradiction whose primitive support consists of premises only."))

(defun tms-contradiction-contradictory-predication (c) "The predication that started the backtracking." (joshua-contradiction-object c))
(defun tms-contradiction-justification (c) "The justification that started the backtracking (always NIL: the LTMS localizes to a predication)." (declare (ignore c)) nil)

;;; ---- making justifications ----------------------------------------------------------------------------------------------------

(defun %tms-make-just (truth spec)
  (let ((seq (incf *jo-just-seq*)))
    (cond ((and (consp spec) (eq (car spec) :rule))
           (make-jjust :polarity truth :kind :rule :mnemonic (cadr spec) :antecedents (cddr spec) :seq seq))
          ((symbolp spec)
           (make-jjust :polarity truth :kind :primitive :mnemonic spec :seq seq))
          ((consp spec)
           (make-jjust :polarity truth :kind :rule :mnemonic (car spec)
                       :antecedents (mapcar (lambda (a) (if (consp a) a (cons a (jpred-truth a))))
                                            (let ((l (cadr spec))) (if (listp l) l (list l))))
                       :seq seq))
          (t (jo-error "~S is not a justification" spec)))))

(defun %tms-valid-p (j)
  (case (jjust-kind j)
    (:primitive (not (eq (jjust-mnemonic j) :none)))
    (t (every (lambda (a) (and (not (jpred-deleted (car a))) (eq (jpred-truth (car a)) (cdr a)))) (jjust-antecedents j)))))

(defun %tms-label (obj)
  (let ((pols nil))
    (dolist (j (jpred-justs obj))
      (when (%tms-valid-p j) (pushnew (jjust-polarity j) pols)))
    (cond ((null pols) :unknown) ((cdr pols) :contradictory) (t (car pols)))))

(defun %tms-same-just (a b)
  (and (eq (jjust-polarity a) (jjust-polarity b)) (eq (jjust-kind a) (jjust-kind b)) (eq (jjust-mnemonic a) (jjust-mnemonic b))
       (= (length (jjust-antecedents a)) (length (jjust-antecedents b)))
       (every (lambda (x y) (and (eq (car x) (car y)) (eq (cdr x) (cdr y)))) (jjust-antecedents a) (jjust-antecedents b))))

(defun %jo-truth-name (tv)
  (case tv (:true "true") (:false "false") (:unknown "unknown") (t "contradictory")))

;;; ---- changing labels -------------------------------------------------------------------------------------------------------------

(defun %tms-set-label (obj new)
  (let ((old (jpred-truth obj)))
    (unless (eq old new)
      (jo-trace-message :tms "Truth value of ~A changed from ~A to ~A" (%jo-bare-string obj) (%jo-truth-name old) (%jo-truth-name new))
      (%jo-set-truth obj new))))

(defun %tms-propagate (queue)
  "Re-evaluate the objects of QUEUE and, when one changes, its consequents (additions of belief only)."
  (let ((seen-contradictory nil) (steps 0))
    (loop (when (null queue) (return))
          (when (> (setq steps (+ steps 1)) 100000) (jo-error "The truth maintenance system did not settle"))
          (let* ((o (pop queue)) (new (%tms-label o)))
            (unless (eq new (jpred-truth o))
              (%tms-set-label o new)
              (when (eq new :contradictory) (pushnew o seen-contradictory))
              (dolist (c (jpred-consequents o)) (push c queue)))))
    (dolist (o (reverse seen-contradictory))
      (when (and (not (jpred-deleted o)) (eq (jpred-truth o) :contradictory)) (%tms-resolve o)))))

(defun %tms-cone (objs)
  "OBJS and everything that depends on them, through the consequent links."
  (let ((acc nil) (stack (copy-list objs)))
    (loop (when (null stack) (return))
          (let ((o (pop stack)))
            (unless (member o acc)
              (push o acc)
              (dolist (c (jpred-consequents o)) (push c stack)))))
    (nreverse acc)))

(defun %tms-cascade (objs)
  "Belief may have been removed from OBJS: reset the cone of their consequents to unknown and re-derive it from the primitive
justifications."
  (let* ((cone (%tms-cone objs)) (old (mapcar #'jpred-truth cone)))
    (dolist (o cone) (setf (jpred-truth o) :unknown))
    (let ((changed t))
      (loop (unless changed (return))
            (setq changed nil)
            (dolist (o cone)
              (when (eq (jpred-truth o) :unknown)
                (let ((l (%tms-label o)))
                  (unless (eq l :unknown) (setf (jpred-truth o) l changed t)))))))
    (let ((new (mapcar #'jpred-truth cone)) (contradictory nil))
      ;; restore the old labels so that each change is reported (and forward rules are queued) through the normal path;
      ;; the agenda runs only when all the labels are settled
      (let ((*jo-agenda-running* t))
        (let ((o2 cone) (old2 old) (new2 new))
          (loop (when (null o2) (return))
                (let ((o (car o2)) (ov (car old2)) (nv (car new2)))
                  (setf (jpred-truth o) ov)
                  (unless (eq ov nv)
                    (%tms-set-label o nv)
                    (when (eq nv :contradictory) (push o contradictory))))
                (setq o2 (cdr o2) old2 (cdr old2) new2 (cdr new2)))))
      (dolist (o (nreverse contradictory))
        (when (and (not (jpred-deleted o)) (eq (jpred-truth o) :contradictory)) (%tms-resolve o)))
      (%jo-run-agenda))))

(defun %tms-tell (obj truth spec)
  "TELL support for a TMS predication: add the justification SPEC for OBJ being TRUTH and propagate.  When the resulting
contradiction is not resolved (the caller unwinds), the new justification is taken out again so that the database stays
consistent."
  (let ((j (%tms-make-just truth spec)) (added nil) (ok nil))
    (jo-trace-message :tms "Justifying ~A as ~A by ~A" (%jo-bare-string obj) (%jo-truth-name truth) (%tms-describe-just j))
    (unless (find-if (lambda (x) (%tms-same-just x j)) (jpred-justs obj))
      (setf (jpred-justs obj) (append (jpred-justs obj) (list j)))
      (setq added j)
      (dolist (a (jjust-antecedents j)) (pushnew obj (jpred-consequents (car a)))))
    (unwind-protect
         (progn (%tms-propagate (list obj))
                (when (eq (jpred-truth obj) :contradictory) (%tms-resolve obj))
                (setq ok t))
      (when (and (not ok) added (member added (jpred-justs obj)))
        (%tms-remove-just obj added)))
    obj))

(defun %tms-remove-just (obj j)
  (setf (jpred-justs obj) (remove j (jpred-justs obj)))
  (dolist (a (jjust-antecedents j))
    (unless (some (lambda (x) (find (car a) (jjust-antecedents x) :key #'car)) (jpred-justs obj))
      (setf (jpred-consequents (car a)) (remove obj (jpred-consequents (car a))))))
  (jo-trace-message :tms "Unjustifying ~A: removing ~A" (%jo-bare-string obj) (%tms-describe-just j))
  (%tms-cascade (list obj)))

(defun %tms-retract-object (obj)
  "UNTELL support: drop every justification of OBJ."
  (let ((js (jpred-justs obj)))
    (setf (jpred-justs obj) nil)
    (dolist (j js)
      (dolist (a (jjust-antecedents j))
        (setf (jpred-consequents (car a)) (remove obj (jpred-consequents (car a))))))
    (%tms-cascade (list obj))))

(defun %tms-describe-just (j)
  (if (eq (jjust-kind j) :primitive)
      (format nil "~S" (jjust-mnemonic j))
      (format nil "rule ~A" (jjust-mnemonic j))))

;;; ---- contradictions -----------------------------------------------------------------------------------------------------------

(defun %tms-leaves (obj)
  "The primitive justifications, as (owner . justification), that the valid justifications of OBJ rest on."
  (let ((acc nil) (visited nil))
    (labels ((walk (o)
               (unless (member o visited)
                 (push o visited)
                 (dolist (j (jpred-justs o))
                   (when (%tms-valid-p j)
                     (if (eq (jjust-kind j) :primitive)
                         (pushnew (cons o j) acc :test (lambda (a b) (eq (cdr a) (cdr b))))
                         (dolist (a (jjust-antecedents j)) (walk (car a)))))))))
      (walk obj))
    (nreverse acc)))

(defun %tms-choose (culprits)
  (let ((p (symbol-value *jo-policy-symbol*)))
    (cond ((null p) nil)
          ((functionp p) (funcall p culprits))
          ((eq p :retract-new) (let ((best (car culprits))) (dolist (c culprits) (when (> (jjust-seq (cdr c)) (jjust-seq (cdr best))) (setq best c))) best))
          ((eq p :retract-old) (let ((best (car culprits))) (dolist (c culprits) (when (< (jjust-seq (cdr c)) (jjust-seq (cdr best))) (setq best c))) best))
          (t nil))))

(defun %tms-resolve (obj)
  (let ((rounds 0))
    (loop (unless (and (not (jpred-deleted obj)) (eq (jpred-truth obj) :contradictory)) (return))
          (when (> (setq rounds (+ rounds 1)) 1000) (jo-error "The contradiction in ~A could not be resolved" obj))
          (let* ((leaves (%tms-leaves obj))
                 (premises (remove-if-not (lambda (l) (eq (jjust-mnemonic (cdr l)) :premise)) leaves))
                 (assumptions (remove-if (lambda (l) (eq (jjust-mnemonic (cdr l)) :premise)) leaves)))
            (jo-trace-message :tms "Contradiction: ~A is both true and false" (%jo-bare-string obj))
            (cond ((= (length assumptions) 1)
                   (%tms-remove-just (car (car assumptions)) (cdr (car assumptions))))
                  (t
                   ;; several assumptions: one of them may be retracted; only premises: the contradiction is hard and a premise must go
                   (let* ((hard (null assumptions)) (culprits (if hard premises assumptions)) (choice (%tms-choose culprits)))
                     (if choice
                         (%tms-remove-just (car choice) (cdr choice))
                         (restart-case
                             (error (if hard 'tms-hard-contradiction 'tms-contradiction)
                                    :object obj :culprits culprits :support leaves :premises premises :non-premises assumptions
                                    :message (format nil "The database is contradictory: ~A is believed both true and false.~%It rests on:~{~%   ~A~}~%Use the restart UNJUSTIFY-CULPRIT with one of the ~:[assumptions~;premises~] to retract it."
                                                     (%jo-bare-string obj)
                                                     (mapcar (lambda (l) (format nil "~A is ~A (~A)" (%jo-bare-string (car l)) (%tms-describe-just (cdr l)) (%jo-truth-name (jjust-polarity (cdr l))))) leaves)
                                                     hard))
                           (unjustify-culprit (culprit)
                             :report "Retract one of the primitive justifications the contradiction rests on"
                             (%tms-remove-just (car culprit) (cdr culprit))))))))))))

;;; ---- the public operations ---------------------------------------------------------------------------------------------------

(defun jo-unjustify (obj &optional justification)
  "Remove from the database predication OBJ its current support (it must be primitive), or JUSTIFICATION.  Without a TMS
the truth value just becomes unknown."
  (unless (and (jpred-p obj) (jpred-db obj))
    (jo-error "unjustify needs the predication object stored in the database, not ~S" obj))
  (cond ((not (jpred-tms obj)) (%jo-set-truth obj :unknown))
        (t (let ((cur (or justification (find-if #'%tms-valid-p (jpred-justs obj)))))
             (cond ((null cur) nil)
                   ((not (eq (jjust-kind cur) :primitive))
                    (jo-error "Predication ~A can't be unjustified, its support is ~A" obj (%tms-describe-just cur)))
                   (t (%tms-remove-just obj cur))))))
  obj)

(defun jo-justify (obj truth mnemonic &optional antecedents)
  "Give the database predication OBJ a justification: it is TRUTH because of MNEMONIC and the ANTECEDENTS (database predications)."
  (unless (and (jpred-p obj) (jpred-db obj)) (jo-error "justify needs the predication object stored in the database, not ~S" obj))
  (unless (jpred-tms obj) (jo-error "The predicate of ~A does not use a truth maintenance model" obj))
  (%tms-tell obj truth (if antecedents (list mnemonic antecedents) mnemonic))
  obj)

(defun jo-destructure-justification (j)
  "(values truth mnemonic antecedents) of the justification J."
  (values (jjust-polarity j) (jjust-mnemonic j) (jjust-antecedents j)))

(defun jo-support (obj &optional predicate)
  "The primitive justifications (premises and assumptions) that the belief in OBJ rests on, as a list of justifications
(only those PREDICATE accepts, when it is given)."
  (unless (and (jpred-p obj) (jpred-db obj)) (jo-error "support needs the predication object stored in the database, not ~S" obj))
  (let ((l (mapcar #'cdr (%tms-leaves obj))))
    (if predicate (remove-if-not predicate l) l)))

(defun jo-support-objects (obj)
  "The database predications whose primitive justifications OBJ rests on."
  (mapcar #'car (%tms-leaves obj)))

(defun %tms-article (mnemonic)
  (let ((n (symbol-name mnemonic)))
    (if (and (> (length n) 0) (member (char-upcase (char n 0)) '(#\A #\E #\I #\O #\U))) "an" "a")))

(defun %tms-explain (obj stream indent depth seen)
  (let ((pad (make-string indent :initial-element #\Space)))
    (format stream "~A~A is ~A~%" pad (%jo-bare-string obj) (%jo-truth-name (jpred-truth obj)))
    (let ((cur (find-if #'%tms-valid-p (jpred-justs obj))))
      (cond ((not (jpred-tms obj))
             (format stream "~A ~A~%" pad "No justifications are kept for this predicate"))
            ((null cur) (format stream "~A It has no valid justification~%" pad))
            ((eq (jjust-kind cur) :primitive)
             (format stream "~A It is ~A :~A~%" pad (%tms-article (jjust-mnemonic cur)) (symbol-name (jjust-mnemonic cur))))
            (t (format stream "~A It was derived from rule ~A~%" pad (jjust-mnemonic cur))
               (cond ((member obj seen) (format stream "~A  (explained above)~%" pad))
                     ((and depth (<= depth 0)) (format stream "~A  ...~%" pad))
                     (t (dolist (a (jjust-antecedents cur))
                          (%tms-explain (car a) stream (+ indent 2) (and depth (- depth 1)) (cons obj seen))))))))))

(defun jo-explain (obj &optional a b)
  "Print the chain of TMS justifications of the database predication OBJ down to premises and assumptions.  The optional
arguments are a stream and a cutoff depth (in either order)."
  (unless (and (jpred-p obj) (jpred-db obj)) (jo-error "explain needs the predication object stored in the database, not ~S" obj))
  (let ((stream (cond ((streamp a) a) ((streamp b) b) (t *standard-output*)))
        (depth (cond ((integerp a) a) ((integerp b) b) (t nil))))
    (%tms-explain obj stream 0 depth nil)
    (values)))

(defun %tms-graph (obj stream prefix last root depth seen)
  (format stream "~A~A~A [~A]~%" prefix (if root "" (if last "`-- " "|-- ")) (%jo-bare-string obj) (%jo-truth-name (jpred-truth obj)))
  (let ((cur (find-if #'%tms-valid-p (jpred-justs obj)))
        (child-prefix (concatenate 'string prefix (if root "" (if last "    " "|   ")))))
    (when cur
      (if (eq (jjust-kind cur) :primitive)
          (format stream "~A`-- (~S)~%" child-prefix (jjust-mnemonic cur))
          (let ((ants (jjust-antecedents cur)))
            (format stream "~A|-- <rule ~A>~%" child-prefix (jjust-mnemonic cur))
            (unless (or (member obj seen) (and depth (<= depth 0)))
              (let ((i 0) (n (length ants)))
                (dolist (a ants)
                  (setq i (+ i 1))
                  (%tms-graph (car a) stream child-prefix (= i n) nil (and depth (- depth 1)) (cons obj seen))))))))))

(defun jo-graph-tms-support (obj &optional (stream *standard-output*) depth)
  "Draw (as an indented text tree) the TMS justification of the database predication OBJ."
  (unless (and (jpred-p obj) (jpred-db obj)) (jo-error "graph-tms-support needs a database predication, not ~S" obj))
  (%tms-graph obj stream "" t t depth nil)
  (values))
