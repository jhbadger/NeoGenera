;;;; 20-jo-rules.lisp -- Joshua: rules and questions, forward chaining (TELL), backward chaining (ASK), SUCCEED and friends.
;;;;
;;;; A rule is stored as data: its IF part as a tree of nodes -- (:pat template support-var . options) for a predication pattern,
;;;; (:lisp i) for a Lisp form (a "procedural node"), (:and ...) and (:or ...) -- and a MAKER closure that creates a fresh
;;;; instance of the rule's logic variables and Lisp closures every time the rule is tried.  The tree is put in disjunctive normal
;;;; form when the rule is defined, so a rule is a list of alternatives, each a list of nodes.
;;;;
;;;; Backward chaining (ASK) is written in success-continuation style: a goal is solved by calling SK (with the bindings in place)
;;;; once per solution, then returning so that the caller undoes the bindings and tries the next alternative.  Forward chaining
;;;; joins a newly visible database object with the other patterns of each rule that mentions its predicate; every complete
;;;; match is an activation on an agenda ordered by :importance.

(in-package :cl)

;;; ---- data -----------------------------------------------------------------------------------------------------------------------------

(defstruct (jrule (:copier nil) (:constructor %make-jrule))
  name kind importance doc maker alts then if-tree source)

(defstruct (jquestion (:copier nil) (:constructor %make-jquestion))
  name importance doc maker tmpl code-p)

(defmethod print-object ((r jrule) stream) (format stream "#<~A rule ~A>" (jrule-kind r) (jrule-name r)))
(defmethod print-object ((q jquestion) stream) (format stream "#<question ~A>" (jquestion-name q)))

(defvar *jo-rules* nil "All rules, newest first.")
(defvar *jo-questions* nil "All questions, newest first.")
(defvar *jo-forward-index* (make-hash-table :test 'eq) "Predicate name -> list of (rule alt position truth).")
(defvar *jo-backward-index* (make-hash-table :test 'eq) "Predicate name -> backward rules in order of trial.")
(defvar *jo-question-index* (make-hash-table :test 'eq) "Predicate name -> questions in order of trial.")

(defvar *jo-succeed-fn* nil "The function SUCCEED calls: it runs the rest of the computation for the current Lisp node.")

(defun jo-succeed (&optional derivation)
  "Within Lisp code in a rule or question: the current bindings are a solution; continue with the rest of the computation."
  (if *jo-succeed-fn*
      (funcall *jo-succeed-fn* derivation)
      (jo-error "succeed was called outside the Lisp code of a rule or question")))

(defun %jo-run-lisp-node (fn k &optional pass-arg)
  "Run the Lisp node FN: every call it makes to SUCCEED continues with K; when it makes none, a non-NIL value continues once.
With PASS-ARG the argument of SUCCEED (the derivation information) is passed on to K."
  (let ((called nil) (result nil))
    (let ((*jo-succeed-fn* (lambda (&optional d) (setq called t) (if pass-arg (funcall k d) (funcall k)))))
      (setq result (funcall fn)))
    (when (and (not called) result) (if pass-arg (funcall k nil) (funcall k)))))

;;; ---- parsing rules ------------------------------------------------------------------------------------------------------------------

(defun %jo-name-is (x name) (and (symbolp x) (string= (symbol-name x) name)))

(defun %jo-predform-p (f) (and (consp f) (or (eq (car f) '%pred) (eq (car f) '%pred*))))

(defun %jo-parse-cond (f)
  "The IF part F (a read form) as a tree of nodes."
  (cond ((%jo-predform-p f)
         (let* ((items (cadr f)) (name (car items)))
           (case (%jo-conn-name name)
             (:and (%jo-parse-and (cdr items)))
             (:or (cons :or (mapcar #'%jo-parse-cond (cdr items))))
             (t (list :pat (%jo-parse-pred items) nil)))))
        (t (list :lisp (%jo-add-closure f)))))

(defun %jo-parse-and (items)
  (let ((out nil))
    (loop (when (null items) (return))
          (let ((it (pop items)))
            (cond ((eq it :support)
                   (let ((v (pop items)) (last (car out)))
                     (unless (and last (eq (car last) :pat) (consp v) (eq (car v) '%jv)) (jo-error ":support must follow a predication and name a logic variable"))
                     (setf (third last) (cadr v))))
                  ((or (eq it :do-backward-rules) (eq it :do-questions))
                   (let ((form (pop items)) (last (car out)))
                     (unless (and last (eq (car last) :pat)) (jo-error "~S must follow a predication" it))
                     (nconc last (list (if (eq it :do-questions) :questions :rules) (%jo-add-closure form)))))
                  (t (push (%jo-parse-cond it) out)))))
    (cons :and (nreverse out))))

(defun %jo-parse-then-node (x)
  (if (%jo-predform-p x)
      (list :pat (%jo-parse-pred (cadr x)) nil)
      (list :lisp (%jo-add-closure x))))

(defun %jo-parse-then-forward (f)
  (cond ((%jo-predform-p f)
         (let ((items (cadr f)))
           (case (%jo-conn-name (car items))
             (:and (mapcar #'%jo-parse-then-node (cdr items)))
             (:or (jo-error "The THEN part of a forward rule cannot be a disjunction"))
             (t (list (list :pat (%jo-parse-pred items) nil))))))
        (t (list (list :lisp (%jo-add-closure f))))))

(defun %jo-parse-then-backward (f)
  (unless (%jo-predform-p f) (jo-error "The THEN part of a backward rule must be a single predication, not ~S" f))
  (let ((tm (%jo-parse-pred (cadr f))))
    (when (%jo-conn-name (cadr tm)) (jo-error "The THEN part of a backward rule must be a single predication, not a compound"))
    tm))

(defun %jo-dnf (c)
  "The alternatives of the condition tree C: a list of lists of nodes."
  (case (car c)
    (:and (let ((acc (list nil)))
            (dolist (item (cdr c))
              (let ((alts (%jo-dnf item)) (new nil))
                (dolist (a acc) (dolist (b alts) (push (append a b) new)))
                (setq acc (nreverse new))
                (when (> (length acc) 64) (jo-error "The IF part expands into too many alternatives"))))
            acc))
    (:or (let ((acc nil)) (dolist (item (cdr c)) (setq acc (append acc (%jo-dnf item)))) acc))
    (t (list (list c)))))

(defun %jo-check-templates (tree)
  "Signal an error when a pattern in TREE uses a predicate that is not defined."
  (cond ((atom tree) nil)
        ((eq (car tree) '%jp)
         (let ((name (cadr tree)))
           (cond ((%jo-conn-name name) (%jo-check-templates (cdddr tree)))
                 ((%jo-modal-name name) (%jo-check-templates (cdddr tree)))
                 ((null (gethash name *jo-predicates*)) (jo-error "~S is not a defined Joshua predicate: use define-predicate before the rules that use it" name)))))
        (t (%jo-check-templates (car tree)) (%jo-check-templates (cdr tree)))))

(defun %jo-importance-value (imp)
  (cond ((null imp) 1000000000000)
        ((numberp imp) imp)
        ((functionp imp) (funcall imp))
        (t 0)))

(defun %jo-importance-form (form)
  (cond ((null form) nil)
        ((numberp form) form)
        ((symbolp form) `(lambda () (symbol-value ',form)))
        (t `(lambda () ,form))))

(defun %jo-maker-form (varmap forms)
  `(lambda ()
     (let ,(%jo-varmap-bindings varmap)
       (values (list ,@(mapcar (lambda (e) `(cons ,(car e) ,(cdr e))) varmap))
               (vector ,@(mapcar (lambda (f) `(lambda () ,(%jo-subst f varmap))) forms))))))

(defun %jo-split-rule-body (name body)
  (let ((if-form nil) (then-form nil) (tail body) (have-if nil) (have-then nil))
    (loop (when (null tail) (return))
          (let ((k (pop tail)))
            (cond ((%jo-name-is k "IF") (setq if-form (pop tail) have-if t))
                  ((%jo-name-is k "THEN") (setq then-form (pop tail) have-then t))
                  (t (jo-error "In rule ~S: expected IF or THEN, found ~S" name k)))))
    (unless (and have-if have-then) (jo-error "The rule ~S needs both an IF part and a THEN part" name))
    (values if-form then-form)))

(defmacro jo-defrule (name (kind &rest options) &rest body)
  "Define a forward or backward chaining rule: (defrule NAME (:forward ...) if CONDITION then ACTION)."
  (unless (member kind '(:forward :backward)) (jo-error "The rule ~S must be :forward or :backward, not ~S" name kind))
  (multiple-value-bind (if-form then-form) (%jo-split-rule-body name body)
    (let* ((*jo-closures* (list 0))
           (names (%jo-collect-vars body))
           (vm (%jo-make-varmap names))
           (if-tree (%jo-parse-cond if-form))
           (then (if (eq kind :forward) (%jo-parse-then-forward then-form) (%jo-parse-then-backward then-form)))
           (forms (reverse (cdr *jo-closures*))))
      `(jo-define-rule ',name ,kind ,(%jo-importance-form (getf options :importance)) ,(getf options :documentation)
                       ',if-tree ',then ,(%jo-maker-form vm forms) ',(list if-form then-form)))))

(defmacro jo-defquestion (name (kind &rest options) trigger &rest rest)
  "Define a backward question: (defquestion NAME (:backward) [pattern] [:code ((query truth continuation) body...)])."
  (unless (eq kind :backward) (jo-error "The question ~S must be :backward, not ~S" name kind))
  (when (eq (car rest) :context) (setq rest (cddr rest)))    ; the object facility's :context option needs no special treatment here
  (let* ((code (and (eq (car rest) :code) (cadr rest)))
         (*jo-closures* (list 0))
         (names (%jo-collect-vars (list trigger code)))
         (vm (%jo-make-varmap names)))
    (when code (%jo-add-closure `(lambda ,(car code) ,@(cdr code))))
    (let* ((tm (%jo-parse-pred (cadr trigger))) (forms (reverse (cdr *jo-closures*))))
      `(jo-define-question ',name ,(%jo-importance-form (getf options :importance)) ,(getf options :documentation)
                           ',tm ,(and code t) ,(%jo-maker-form vm forms)))))

;;; ---- defining and removing ---------------------------------------------------------------------------------------------------------

(defun %jo-reindex ()
  (clrhash *jo-forward-index*) (clrhash *jo-backward-index*) (clrhash *jo-question-index*)
  (dolist (r (reverse *jo-rules*))
    (if (eq (jrule-kind r) :forward)
        (let ((ai 0))
          (dolist (alt (jrule-alts r))
            (let ((pos 0))
              (dolist (node alt)
                (when (and (eq (car node) :pat) (not (%jo-modal-name (cadr (cadr node)))) (not (%jo-conn-name (cadr (cadr node)))))
                  (setf (gethash (cadr (cadr node)) *jo-forward-index*)
                        (append (gethash (cadr (cadr node)) *jo-forward-index*) (list (list r ai pos (caddr (cadr node)))))))
                (setq pos (+ pos 1))))
            (setq ai (+ ai 1))))
        (setf (gethash (cadr (jrule-then r)) *jo-backward-index*)
              (append (gethash (cadr (jrule-then r)) *jo-backward-index*) (list r)))))
  (maphash (lambda (k v)
             (setf (gethash k *jo-backward-index*)
                   (stable-sort (copy-list v) #'> :key (lambda (r) (%jo-importance-value (jrule-importance r))))))
           *jo-backward-index*)
  (dolist (q (reverse *jo-questions*))
    (setf (gethash (cadr (jquestion-tmpl q)) *jo-question-index*)
          (append (gethash (cadr (jquestion-tmpl q)) *jo-question-index*) (list q)))))

(defun jo-undefine-rule (name)
  "Remove the rule NAME (predications it deduced stay in the database)."
  (let ((r (find name *jo-rules* :key #'jrule-name)))
    (when r
      (setq *jo-rules* (remove r *jo-rules*))
      (setq *jo-agenda* (remove r *jo-agenda* :key #'jact-rule))
      (%jo-reindex)))
  name)

(defun jo-undefine-question (name)
  "Remove the question NAME."
  (setq *jo-questions* (remove name *jo-questions* :key #'jquestion-name))
  (%jo-reindex)
  name)

(defun %jo-clear-rules ()
  (dolist (r *jo-rules*) (when (boundp (jrule-name r)) (when (eq (symbol-value (jrule-name r)) r) (makunbound (jrule-name r)))))
  (setq *jo-rules* nil *jo-questions* nil *jo-agenda* nil)
  (%jo-reindex))

(defun jo-define-rule (name kind importance doc if-tree then maker &optional source)
  (%jo-check-templates if-tree)
  (%jo-check-templates then)
  (let* ((alts (if (eq kind :forward) (%jo-dnf if-tree) (%jo-dnf if-tree)))
         (rule (%make-jrule :name name :kind kind :importance importance :doc doc :maker maker :alts alts :then then :if-tree if-tree :source source)))
    (setq *jo-rules* (remove name *jo-rules* :key #'jrule-name))
    (push rule *jo-rules*)
    (%jo-reindex)
    (setf (symbol-value name) rule)
    (when (eq kind :forward) (%jo-fwd-backfill rule))
    name))

(defun jo-define-question (name importance doc tmpl code-p maker)
  (%jo-check-templates tmpl)
  (setq *jo-questions* (remove name *jo-questions* :key #'jquestion-name))
  (push (%make-jquestion :name name :importance importance :doc doc :tmpl tmpl :code-p code-p :maker maker) *jo-questions*)
  (%jo-reindex)
  name)

(defun jo-rule-documentation (rule)
  "The documentation string of RULE (a rule object or its name)."
  (let ((r (if (jrule-p rule) rule (find rule *jo-rules* :key #'jrule-name))))
    (and r (jrule-doc r))))

;;; ---- forward chaining -------------------------------------------------------------------------------------------------------------

(defstruct (jact (:copier nil)) rule alt snapshot supports seq depth)

(defvar *jo-agenda* nil "Pending rule activations, the most important first.")
(defvar *jo-agenda-running* nil)
(defvar *jo-seq* 0)

(defun %jo-clear-agenda () (setq *jo-agenda* nil))

(defun %jo-enqueue (act)
  (let ((imp (%jo-importance-value (jrule-importance (jact-rule act)))))
    (if (or (null *jo-agenda*) (> imp (%jo-importance-value (jrule-importance (jact-rule (car *jo-agenda*))))))
        (push act *jo-agenda*)
        (let ((l *jo-agenda*))
          (loop (when (or (null (cdr l)) (> imp (%jo-importance-value (jrule-importance (jact-rule (cadr l)))))) (return))
                (setq l (cdr l)))
          (setf (cdr l) (cons act (cdr l)))))))

(defun %jo-same-activation-p (a b)
  (and (eq (jact-rule a) (jact-rule b)) (eql (jact-alt a) (jact-alt b))
       (= (length (jact-supports a)) (length (jact-supports b)))
       (every (lambda (x y) (and (eq (car x) (car y)) (eq (cdr x) (cdr y)))) (jact-supports a) (jact-supports b))
       (equal (mapcar #'car (jact-snapshot a)) (mapcar #'car (jact-snapshot b)))
       (every (lambda (x y) (or (eq (cdr x) (cdr y)) (equal (cdr x) (cdr y)) (jo-variant-p (cdr x) (cdr y))))
              (jact-snapshot a) (jact-snapshot b))))

(defun %jo-fwd-solution (rule alt env supports)
  (let* ((snap (mapcar (lambda (e) (cons (car e) (let ((v (jo-deref (cdr e)))) (if (jv-p v) :unbound (jo-resolve v)))))
                       (car env)))
         (act (make-jact :rule rule :alt alt :snapshot snap :supports supports :seq (incf *jo-seq*) :depth *jo-trace-depth*)))
    (unless (some (lambda (x) (%jo-same-activation-p x act)) *jo-agenda*)
      (%jo-enqueue act))))

(defun %jo-fwd-join (nodes env cl sups k)
  "Match the NODES in order, extending SUPS (a list of (object . truth)); K is called with the supports of each full match."
  (if (null nodes)
      (funcall k (reverse sups))
      (let ((node (car nodes)))
        (if (eq (car node) :lisp)
            (%jo-run-lisp-node (svref cl (cadr node)) (lambda () (%jo-fwd-join (cdr nodes) env cl sups k)))
            (let* ((pat (jo-inst (cadr node) env cl)) (name (jpred-name pat)) (truth (jpred-truth pat)) (svar (caddr node)))
              (if (or (%jo-modal-name name) (let ((d (gethash name *jo-predicates*))) (and d (jpdef-solver d))))
                  (%jo-solve pat (lambda (d) (declare (ignore d)) (%jo-fwd-join (cdr nodes) env cl sups k)) nil nil)
                  (let ((info (jo-info name)))
                    (when info
                      (dolist (o (%jo-db-candidates info (jpred-args pat)))
                        (when (and (not (jpred-deleted o)) (eq (jpred-truth o) truth))
                          (let ((m *jo-trail*))
                            (when (and (jo-unify (jpred-args pat) (jpred-args o))
                                       (or (null svar) (jo-unify (jo-env-var env svar) o)))
                              (%jo-fwd-join (cdr nodes) env cl (cons (cons o truth) sups) k))
                            (jo-undo m))))))))))))

(defun %jo-fwd-trigger (rule ai pos obj)
  "OBJ just became visible and matches position POS of alternative AI of RULE: find the complete matches."
  (let* ((nodes (nth ai (jrule-alts rule))) (trig (nth pos nodes))
         (rest (append (subseq nodes 0 pos) (nthcdr (+ pos 1) nodes))))
    (multiple-value-bind (alist cl) (funcall (jrule-maker rule))
      (let* ((env (list alist)) (mark *jo-trail*) (pat (jo-inst (cadr trig) env cl)))
        (when (and (jo-unify (jpred-args pat) (jpred-args obj))
                   (or (null (caddr trig)) (jo-unify (jo-env-var env (caddr trig)) obj)))
          (%jo-fwd-join rest env cl (list (cons obj (jpred-truth obj)))
                        (lambda (sups) (%jo-fwd-solution rule ai env sups))))
        (jo-undo mark)))))

(defun %jo-forward-new (obj)
  "OBJ has become true or false: trigger the forward rules that mention its predicate."
  (let ((entries (gethash (jpred-name obj) *jo-forward-index*)))
    (dolist (e entries)
      (when (eq (fourth e) (jpred-truth obj))
        (%jo-fwd-trigger (first e) (second e) (third e) obj)))
    (%jo-run-agenda)))

(defun %jo-fwd-backfill (rule)
  "A new forward rule applies to the facts already in the database."
  (let ((ai 0))
    (dolist (alt (jrule-alts rule))
      (multiple-value-bind (alist cl) (funcall (jrule-maker rule))
        (let ((env (list alist)) (mark *jo-trail*) (a ai))
          (%jo-fwd-join alt env cl nil (lambda (sups) (%jo-fwd-solution rule a env sups)))
          (jo-undo mark)))
      (setq ai (+ ai 1))))
  (%jo-run-agenda))

(defun %jo-fire (act)
  (let ((rule (jact-rule act)))
    (when (every (lambda (s) (and (not (jpred-deleted (car s))) (eq (jpred-truth (car s)) (cdr s)))) (jact-supports act))
      (multiple-value-bind (alist cl) (funcall (jrule-maker rule))
        (let ((env (list alist)) (mark *jo-trail*))
          (dolist (s (jact-snapshot act))
            (unless (eq (cdr s) :unbound) (jo-unify (jo-env-var env (car s)) (cdr s))))
          (let ((*jo-trace-depth* (jact-depth act)))
            (jo-trace-message :forward "Firing forward rule ~A~@[ on ~{~A~^ ~}~]" (jrule-name rule)
                              (mapcar (lambda (s) (%jo-bare-string (car s))) (jact-supports act))))
          (let ((*jo-current-just* (list* :rule (jrule-name rule) (jact-supports act)))
                (*jo-trace-depth* (+ 1 (jact-depth act))))
            (dolist (n (jrule-then rule))
              (if (eq (car n) :pat)
                  (jo-tell (jo-inst (cadr n) env cl))
                  (funcall (svref cl (cadr n))))))
          (jo-undo mark))))))

(defun %jo-run-agenda ()
  (unless *jo-agenda-running*
    (let ((*jo-agenda-running* t))
      (loop (when (null *jo-agenda*) (return))
            (%jo-fire (pop *jo-agenda*))))))

;;; ---- backward chaining ---------------------------------------------------------------------------------------------------------

(defun %jo-with-truth (p truth) (%make-jpred (jpred-name p) (jpred-args p) truth))

(defun %jo-solve (g sk rules qs)
  "Solve the goal G (a predication pattern): call SK with the derivation for each solution."
  (let ((name (jpred-name g)))
    (case (%jo-conn-name name)
      (:and (%jo-solve-conj (jpred-args g) sk rules qs nil))
      (:or (dolist (d (jpred-args g))
             (let ((m *jo-trail*))
               (%jo-solve d (lambda (dv) (funcall sk (list 'or (list* d (jpred-truth d) dv)))) rules qs)
               (jo-undo m))))
      (t (if (%jo-modal-name name)
             (%jo-solve-modal g sk rules qs)
             (%jo-solve-atom g sk rules qs))))))

(defun %jo-solve-conj (goals sk rules qs sups)
  (if (null goals)
      (funcall sk (cons 'and (reverse sups)))
      (let ((g (car goals)))
        (%jo-solve g (lambda (d) (%jo-solve-conj (cdr goals) sk rules qs (cons (list* g (jpred-truth g) d) sups))) rules qs))))

(defun %jo-solve-modal (g sk rules qs)
  (let* ((kind (%jo-modal-name (jpred-name g))) (inner (jo-deref (car (jpred-args g)))) (negated (eq (jpred-truth g) :false)))
    (unless (jpred-p inner) (jo-error "[~A ...] needs a predication" (symbol-name (jpred-name g))))
    (let ((variants (if (eq kind :known) (list inner (%jo-with-truth inner (if (eq (jpred-truth inner) :true) :false :true))) (list inner)))
          (found nil))
      (dolist (v variants)
        (let ((m *jo-trail*))
          (%jo-solve v (lambda (d)
                         (setq found t)
                         (unless negated (funcall sk (list (jpred-name g) (list* v (jpred-truth v) d)))))
                     rules qs)
          (jo-undo m)))
      (when (and negated (not found)) (funcall sk (list (jpred-name g) nil))))))

(defun %jo-solve-atom (g sk rules qs)
  (let* ((name (jpred-name g)) (truth (jpred-truth g)) (args (jpred-args g)) (info (jo-info name))
         (def (gethash name *jo-predicates*)))
    (jo-trace-message :predications "Asking ~S" g)
    (when def
      (unless (jpdef-rules def) (setq rules nil))
      (unless (jpdef-questions def) (setq qs nil)))
    (when (and def (jpdef-solver def))
      (when (eq truth :true) (funcall (jpdef-solver def) g sk))
      (return-from %jo-solve-atom nil))
    (when (and info (or (null def) (jpdef-data def)))
      (dolist (o (%jo-db-candidates info args))
        (when (and (not (jpred-deleted o)) (eq (jpred-truth o) truth))
          (let ((m *jo-trail*))
            (when (jo-unify args (jpred-args o)) (funcall sk (list o)))
            (jo-undo m)))))
    (when rules
      (dolist (r (copy-list (gethash name *jo-backward-index*)))
        (%jo-try-rule r g sk rules qs)))
    (when qs
      (dolist (q (copy-list (gethash name *jo-question-index*)))
        (%jo-try-question q g sk)))))

(defun %jo-try-rule (r g sk rules qs)
  (multiple-value-bind (alist cl) (funcall (jrule-maker r))
    (let* ((env (list alist)) (m *jo-trail*) (head (jo-inst (jrule-then r) env cl)) (name (jrule-name r)))
      (when (and (eq (jpred-truth head) (jpred-truth g)) (jo-unify (jpred-args head) (jpred-args g)))
        (when (or (null *jo-trace-rules*) (member name *jo-trace-rules*))
          (jo-trace-message :backward "Trying backward rule ~A on ~S" name g))
        (dolist (alt (jrule-alts r))
          (%jo-bwd-nodes alt env cl nil
                         (lambda (sups)
                           (jo-trace-message :backward "Succeeding from backward rule ~A" name)
                           (funcall sk (cons (list 'rule name) sups))
                           (jo-trace-message :backward "Retrying backward rule ~A" name))
                         rules qs))
        (jo-trace-message :backward "Failing backward rule ~A" name))
      (jo-undo m))))

(defun %jo-bwd-nodes (nodes env cl sups k rules qs)
  (if (null nodes)
      (funcall k (reverse sups))
      (let ((node (car nodes)))
        (if (eq (car node) :lisp)
            (%jo-run-lisp-node (svref cl (cadr node)) (lambda () (%jo-bwd-nodes (cdr nodes) env cl sups k rules qs)))
            (let* ((g2 (jo-inst (cadr node) env cl)) (svar (caddr node)) (opts (cdddr node))
                   (r2 (let ((o (member :rules opts))) (if o (and (funcall (svref cl (cadr o))) t) rules)))
                   (q2 (let ((o (member :questions opts))) (if o (and (funcall (svref cl (cadr o))) t) qs))))
              (%jo-solve g2
                         (lambda (d)
                           (let ((sup (list* g2 (jpred-truth g2) d)) (m *jo-trail*))
                             (when (or (null svar) (jo-unify (jo-env-var env svar) sup))
                               (%jo-bwd-nodes (cdr nodes) env cl (cons sup sups) k rules qs))
                             (jo-undo m)))
                         r2 (and q2 qs)))))))

;;; ---- questions ------------------------------------------------------------------------------------------------------------------------

(defun %jo-qin () (or (symbol-value *jo-question-input-symbol*) *query-io*))
(defun %jo-qout () (or (symbol-value *jo-question-output-symbol*) *standard-output*))

(defun %jo-unbound-vars (x)
  (let ((acc nil))
    (labels ((walk (x)
               (let ((x (jo-deref x)))
                 (cond ((jv-p x) (pushnew x acc))
                       ((consp x) (walk (car x)) (walk (cdr x)))
                       ((jpred-p x) (walk (jpred-args x)))))))
      (walk x))
    (nreverse acc)))

(defun %jo-yes-p (line)
  (and line (> (length line) 0) (member (char-downcase (char line 0)) '(#\y #\t)) t))

(defun %jo-default-question (g k)
  "The default question: a yes/no question when the goal has no variables, else a request for values of the variables."
  (let ((out (%jo-qout)) (in (%jo-qin)) (vars (%jo-unbound-vars g)))
    (if (null vars)
        (progn (format out "~&Is it true that \"~A\"? [default No]: " (jo-say-string g))
               (force-output out)
               (let ((line (read-line in nil nil)))
                 (when (%jo-yes-p line) (funcall k nil))))
        (loop
          (format out "~&Enter ~{~A~^, ~} making \"~A\" true (a blank line when there are no more): " (mapcar #'princ-to-string vars) (jo-say-string g))
          (force-output out)
          (let ((vals nil) (done nil))
            (dolist (v vars)
              (unless done
                (let ((line (read-line in nil nil)))
                  (if (or (null line) (string= (string-trim " " line) ""))
                      (setq done t)
                      (push (cons v (jo-read-from-string line)) vals)))))
            (when done (return))
            (let ((m *jo-trail*))
              (when (every (lambda (p) (jo-unify (car p) (cdr p))) vals) (funcall k nil))
              (jo-undo m)))))))

(defun %jo-try-question (q g sk)
  (multiple-value-bind (alist cl) (funcall (jquestion-maker q))
    (let* ((env (list alist)) (m *jo-trail*) (head (jo-inst (jquestion-tmpl q) env cl)) (name (jquestion-name q)))
      (when (and (eq (jpred-truth head) (jpred-truth g)) (jo-unify (jpred-args head) (jpred-args g)))
        (jo-trace-message :questions "Asking question ~A about ~S" name g)
        (let ((k (lambda (&optional arg) (funcall sk (list (list 'question name) arg)))))
          (if (jquestion-code-p q)
              (let ((code (funcall (svref cl 0))))
                (%jo-run-lisp-node (lambda () (funcall code g (jpred-truth g) (lambda (&rest ignore) (declare (ignore ignore)) (jo-succeed))))
                                   (lambda (arg) (funcall k arg))
                                   t)
                nil)
              (%jo-default-question g k))))
      (jo-undo m))))

;;; ---- ASK -----------------------------------------------------------------------------------------------------------------------------

(defun jo-ask-fn (query continuation rules questions)
  "Solve QUERY, calling CONTINUATION on the backward support of each answer."
  (let ((q (jo-deref query)) (m *jo-trail*) (k (if (functionp continuation) continuation (symbol-function continuation))))
    (unless (jpred-p q) (jo-error "ask needs a predication, not ~S" q))
    (%jo-solve q (lambda (d) (funcall k (list* q (jpred-truth q) d))) rules questions)
    (jo-undo m)
    nil))

(defmacro jo-ask (query continuation &rest keys)
  "(ask QUERY CONTINUATION &key do-backward-rules do-questions): call CONTINUATION on each answer to QUERY."
  (let* ((rules (if (member :do-backward-rules keys) (getf keys :do-backward-rules) t))
         (qs (getf keys :do-questions))
         (names (%jo-collect-vars (list query continuation rules qs)))
         (vm (%jo-make-varmap names)))
    `(let ,(%jo-varmap-bindings vm)
       (jo-ask-fn ,(%jo-subst query vm) ,(%jo-subst continuation vm) ,(%jo-subst rules vm) ,(%jo-subst qs vm)))))

(defmacro jo-map-over-database-predications (pattern function)
  "Call FUNCTION on each database predication that unifies with PATTERN."
  (let ((f (make-symbol "F")))
    `(let ((,f ,function))
       (jo-ask ,pattern (lambda (s) (funcall ,f (jo-ask-database-predication s))) :do-backward-rules nil))))

(defun jo-ask-query (s) "The instantiated query in the backward support S." (car s))
(defun jo-ask-query-truth-value (s) "The truth value of the answer in the backward support S." (cadr s))
(defun jo-ask-derivation (s) "How the answer in the backward support S was derived." (cddr s))
(defun jo-ask-database-predication (s) "The database predication that answered the query (valid when the support came from the database)." (caddr s))

;;; ---- atomic actions -------------------------------------------------------------------------------------------------------------

(defun jo-call-atomically (thunk)
  "Run THUNK with forward rule triggering suspended: when it ends, the rules run whose triggers are satisfied by what is then in
the database, whatever was satisfied half-way."
  (let ((outer *jo-agenda-running*) (result nil))
    (let ((*jo-agenda-running* t))
      (setq result (multiple-value-list (funcall thunk))))
    (unless outer (%jo-run-agenda))
    (values-list result)))

(defmacro jo-with-atomic-action (&body body)
  "Run BODY as one transaction as far as forward rules are concerned."
  (let* ((names (%jo-collect-vars body)) (vm (%jo-make-varmap names)))
    `(let ,(%jo-varmap-bindings vm)
       (jo-call-atomically (lambda () ,@(mapcar (lambda (f) (%jo-subst f vm)) body))))))

;;; ---- unification from Lisp code ---------------------------------------------------------------------------------------------------

(defvar *jo-unify-tag* nil)

(defun jo-call-with-unification (thunk)
  (let ((mark *jo-trail*) (tag (list nil)))
    (unwind-protect (catch tag (let ((*jo-unify-tag* tag)) (funcall thunk)))
      (jo-undo mark))))

(defmacro jo-with-unification (&body body)
  "Run BODY; (unify a b) inside it binds logic variables until BODY ends, and exits BODY with NIL when it fails."
  (let* ((names (%jo-collect-vars body)) (vm (%jo-make-varmap names)))
    `(let ,(%jo-varmap-bindings vm)
       (jo-call-with-unification (lambda () ,@(mapcar (lambda (f) (%jo-subst f vm)) body))))))

(defmacro jo-with-unbound-logic-variables (vars &body body)
  "Bind the logic variables of VARS (and any others BODY mentions) to fresh unbound variables around BODY."
  (let* ((names (%jo-collect-vars (list vars body))) (vm (%jo-make-varmap names)))
    `(let ,(%jo-varmap-bindings vm)
       ,@(mapcar (lambda (f) (%jo-subst f vm)) body))))

(defun jo-unify-op (a b)
  "Unify A and B inside WITH-UNIFICATION: T on success; on failure the innermost WITH-UNIFICATION is exited with NIL."
  (cond ((jo-unify a b) t)
        (*jo-unify-tag* (throw *jo-unify-tag* nil))
        (t nil)))

(defun jo-different-objects (a b)
  "NIL when A and B are eql or either is an unbound logic variable, else T."
  (let ((a (jo-deref a)) (b (jo-deref b)))
    (not (or (eql a b) (jv-p a) (jv-p b)))))
