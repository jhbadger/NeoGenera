;;;; 50-st-query.lisp -- Statice: FOR-EACH, the associative query form, its dynamic version FOR-EACH*, and the query planner.
;;;;
;;;; FOR-EACH is a macro that turns its clauses into a description (sources, criteria, order, count) plus a closure for the body;
;;;; ST-FOR-EACH-EXEC runs it.  A criterion operand is one of
;;;;     (:CONST k)         a Lisp form evaluated once before the iteration (index k of the constants vector)
;;;;     (:VAR i)           the value of iteration variable number i
;;;;     (:ATTR i fn)       a single-valued attribute of variable i, read with accessor function (or attribute name) FN
;;;;     (:ANY i fn)        a set-valued attribute of variable i: the criterion holds when it holds for some member
;;;; The planner narrows the candidates for each variable with indexes (inverse indexes intersected, or one multiple index) and
;;;; possibly orders them by an index; whatever it does, every criterion is re-checked on each candidate, so indexes change
;;;; performance and never the result.  The plan used is recorded in STATICE:*LAST-QUERY-PLAN*.

(in-package :cl)

;;; ---- comparison operators ---------------------------------------------------------------------------------------------------------

(defun st-string-prefix-p (prefix string exact)
  (let ((p (string prefix)) (s (string string)))
    (and (<= (length p) (length s))
         (eql 0 (st-cmp-strings p (subseq s 0 (length p)) exact)))))

(defun st-string-search-p (pattern string exact)
  (let ((p (string pattern)) (s (string string)))
    (and (%string-search (if exact p (string-downcase p)) (if exact s (string-downcase s)) 0) t)))

(defparameter *st-operators*
  (list (cons "EQ" #'eq) (cons "EQL" #'eql) (cons "EQUAL" #'equal) (cons "=" #'=)
        (cons "STRING-EQUAL" (lambda (a b) (and (stringp a) (stringp b) (eql 0 (st-cmp-strings a b nil)))))
        (cons "STRING=" (lambda (a b) (and (stringp a) (stringp b) (eql 0 (st-cmp-strings a b t)))))
        (cons "<" #'<) (cons ">" #'>) (cons "<=" #'<=) (cons ">=" #'>=)
        (cons "STRING<" (lambda (a b) (eql -1 (st-cmp-strings a b t)))) (cons "STRING>" (lambda (a b) (eql 1 (st-cmp-strings a b t))))
        (cons "STRING<=" (lambda (a b) (/= 1 (st-cmp-strings a b t)))) (cons "STRING>=" (lambda (a b) (/= -1 (st-cmp-strings a b t))))
        (cons "STRING-LESSP" (lambda (a b) (eql -1 (st-cmp-strings a b nil))))
        (cons "STRING-GREATERP" (lambda (a b) (eql 1 (st-cmp-strings a b nil))))
        (cons "STRING-NOT-GREATERP" (lambda (a b) (/= 1 (st-cmp-strings a b nil))))
        (cons "STRING-NOT-LESSP" (lambda (a b) (/= -1 (st-cmp-strings a b nil))))
        (cons "CHAR<" (lambda (a b) (< (char-code a) (char-code b)))) (cons "CHAR>" (lambda (a b) (> (char-code a) (char-code b))))
        (cons "CHAR<=" (lambda (a b) (<= (char-code a) (char-code b)))) (cons "CHAR>=" (lambda (a b) (>= (char-code a) (char-code b))))
        (cons "CHAR-LESSP" (lambda (a b) (< (char-code (char-downcase a)) (char-code (char-downcase b)))))
        (cons "CHAR-GREATERP" (lambda (a b) (> (char-code (char-downcase a)) (char-code (char-downcase b)))))
        (cons "CHAR-NOT-LESSP" (lambda (a b) (>= (char-code (char-downcase a)) (char-code (char-downcase b)))))
        (cons "CHAR-NOT-GREATERP" (lambda (a b) (<= (char-code (char-downcase a)) (char-code (char-downcase b)))))
        (cons "STRING-SEARCH" (lambda (pattern string) (st-string-search-p pattern string nil)))
        (cons "STRING-SEARCH-EXACT" (lambda (pattern string) (st-string-search-p pattern string t)))
        (cons "STRING-PREFIX" (lambda (prefix string) (st-string-prefix-p prefix string nil)))
        (cons "STRING-PREFIX-EXACT" (lambda (prefix string) (st-string-prefix-p prefix string t)))))

(defun st-operator-function (op)
  (or (cdr (assoc (symbol-name op) *st-operators* :test #'string=))
      (and (fboundp op) (symbol-function op))
      (st-error "FUNCTION-ERROR" "Unknown comparison ~S in a Statice query" op)))

;;; (relation case-mode) for operators an index can serve
(defparameter *st-index-ops*
  '(("EQ" :eq :cs) ("EQL" :eq :cs) ("EQUAL" :eq :cs) ("=" :eq :cs) ("STRING=" :eq :cs) ("STRING-EQUAL" :eq :ci)
    ("<" :lt :cs) (">" :gt :cs) ("<=" :le :cs) (">=" :ge :cs)
    ("STRING<" :lt :cs) ("STRING>" :gt :cs) ("STRING<=" :le :cs) ("STRING>=" :ge :cs)
    ("STRING-LESSP" :lt :ci) ("STRING-GREATERP" :gt :ci) ("STRING-NOT-GREATERP" :le :ci) ("STRING-NOT-LESSP" :ge :ci)))

(defun st-flip-rel (rel) (case rel (:lt :gt) (:gt :lt) (:le :ge) (:ge :le) (t rel)))

;;; ---- the macro ----------------------------------------------------------------------------------------------------------------------

(defun st-operand-spec (x vars consts)
  "Classify the criterion operand X; Lisp forms are pushed onto the cell CONSTS (a list in a cons) and referenced by index."
  (flet ((var-index (v) (position v vars)))
    (cond ((and (symbolp x) x (var-index x)) (list :var (var-index x)))
          ((and (consp x) (eq (car x) :any) (consp (cdr x)) (consp (cadr x)) (symbolp (car (cadr x)))
                (consp (cdr (cadr x))) (var-index (cadr (cadr x))))
           (list :any (var-index (cadr (cadr x))) (car (cadr x))))
          ((and (consp x) (symbolp (car x)) (not (keywordp (car x))) (consp (cdr x)) (null (cddr x)) (symbolp (cadr x)) (cadr x)
                (var-index (cadr x)))
           (list :attr (var-index (cadr x)) (car x)))
          (t (let ((k (length (car consts)))) (setf (car consts) (append (car consts) (list x))) (list :const k))))))

(defun st-parse-where (where vars consts)
  (let ((criteria (if (and (consp where) (symbolp (car where)) (string= (symbol-name (car where)) "AND")) (cdr where) (list where))))
    (mapcar (lambda (c)
              (let ((op (car c)))
                (cond ((and (symbolp op) (string= (symbol-name op) "NULL"))
                       (list :null (st-operand-spec (cadr c) vars consts)))
                      ((and (symbolp op) (string= (symbol-name op) "TYPEP"))
                       (list :typep (st-operand-spec (cadr c) vars consts) (st-operand-spec (caddr c) vars consts)))
                      (t (list op (st-operand-spec (cadr c) vars consts) (st-operand-spec (caddr c) vars consts))))))
            criteria)))

(defmacro st-for-each (clauses &body body)
  "Iterate BODY over the entities selected by CLAUSES: variable specs (var type) or (var (set-reader form)), then :WHERE,
:ORDER-BY, :COUNT and :DATABASE clauses.  RETURN exits the iteration."
  (let* ((vspecs (remove-if (lambda (c) (keywordp (car c))) clauses))
         (opts (remove-if-not (lambda (c) (keywordp (car c))) clauses))
         (vars (mapcar #'car vspecs))
         (consts (list nil))
         (sources (mapcar (lambda (vs)
                            (let ((se (cadr vs)))
                              (if (consp se)
                                  (list :set (car se) (progn (setf (car consts) (append (car consts) (list (cadr se)))) (- (length (car consts)) 1)))
                                  (list :type se))))
                          vspecs))
         (where (cadr (assoc :where opts)))
         (crits (and where (st-parse-where where vars consts)))
         (order-clause (cdr (assoc :order-by opts)))
         (order (let ((acc nil) (rest order-clause))
                  (loop (when (null rest) (return))
                        (push (list (st-operand-spec (car rest) vars consts) (cadr rest)) acc)
                        (setq rest (cddr rest)))
                  (nreverse acc)))
         (count-form (cadr (assoc :count opts)))
         (db-form (cadr (assoc :database opts))))
    (let ((count-idx (and count-form (progn (setf (car consts) (append (car consts) (list count-form))) (- (length (car consts)) 1)))))
      `(block nil
         (st-for-each-exec ',sources ',crits ',order ',count-idx ,db-form (vector ,@(car consts))
                           (lambda ,vars (declare (ignorable ,@vars)) ,@body))))))

;;; ---- execution context --------------------------------------------------------------------------------------------------------------

(defstruct (stq (:copier nil))
  db txn sources crits order count consts fn vals (n 0) (counter 0) (plans nil) (done nil))

(defun st-operand-var (spec) (case (car spec) ((:var) (second spec)) ((:attr :any) (second spec)) (t -1)))

(defun st-crit-level (crit)
  (let ((m -1))
    (dolist (o (if (eq (car crit) :null) (list (second crit)) (list (second crit) (third crit))))
      (setq m (max m (st-operand-var o))))
    m))

(defun st-operand-value (q spec)
  "(values value ok): ok is false when an attribute operand is null."
  (ecase (car spec)
    (:const (values (aref (stq-consts q) (second spec)) t))
    (:var (values (aref (stq-vals q) (second spec)) t))
    (:attr (let ((h (aref (stq-vals q) (second spec))))
             (unless (st-entity-handle-p h) (st-error-with "WRONG-TYPE-ENTITY" (list :entity-handle h :expected-type nil) "~S is not an entity" h))
             (st-attribute-value h (third spec))))
    (:any (let ((h (aref (stq-vals q) (second spec)))) (values (st-attribute-value h (third spec)) t)))))

(defun st-apply-crit (q crit)
  (let ((kind (car crit)))
    (cond
      ((eq kind :null) (multiple-value-bind (v ok) (st-operand-value q (second crit)) (declare (ignore v)) (not ok)))
      ((eq kind :typep)
       (let ((v (st-operand-value q (second crit))) (ty (st-operand-value q (third crit))))
         (if (st-entity-handle-p v) (st-entity-handle-of-type-p v ty) (typep v ty))))
      (t (let ((fn (st-operator-function kind)) (a (second crit)) (b (third crit)))
           (flet ((test (av bv) (and (funcall fn av bv) t)))
             (cond ((eq (car a) :any)
                    (let ((bv (st-operand-value q b))) (some (lambda (e) (test e bv)) (st-operand-value q a))))
                   ((eq (car b) :any)
                    (let ((av (st-operand-value q a))) (some (lambda (e) (test av e)) (st-operand-value q b))))
                   (t (multiple-value-bind (av aok) (st-operand-value q a)
                        (multiple-value-bind (bv bok) (st-operand-value q b)
                          (and aok bok (test av bv))))))))))))

;;; ---- index selection -------------------------------------------------------------------------------------------------------------------

(defstruct (stcond (:copier nil)) attr rel mode value)

(defun st-extract-conds (q level crits type)
  "The conditions of CRITS on attributes of variable LEVEL (of entity type TYPE) whose other side is already known, as STCONDs."
  (let ((out nil) (schema (stdb-schema (stq-db q))))
    (dolist (c crits)
      (unless (member (car c) '(:null :typep))
        (let* ((info (assoc (symbol-name (car c)) *st-index-ops* :test #'string=))
               (prefix (member (symbol-name (car c)) '("STRING-PREFIX" "STRING-PREFIX-EXACT") :test #'string=))
               (a (second c)) (b (third c)))
          (flet ((cond-for (attr-spec other flip rel mode)
                   (when (and (member (car attr-spec) '(:attr :any)) (eql (second attr-spec) level)
                              (< (st-operand-var other) level))
                     (multiple-value-bind (v ok) (ignore-errors (st-operand-value q other))
                       (when ok
                         (let ((a (st-find-attr schema type (third attr-spec))))
                           (when a
                             (push (make-stcond :attr (st-attr-name a) :rel (if flip (st-flip-rel rel) rel) :mode mode :value v) out))))))))
            (cond (info (cond-for a b nil (second info) (third info))
                        (cond-for b a t (second info) (third info)))
                  (prefix (cond-for b a nil :prefix (if (string= (symbol-name (car c)) "STRING-PREFIX") :ci :cs))))))))
    out))

(defun st-index-serves-p (idx ptype rel mode)
  (or (not (ptype-text-p ptype))
      (if (eq rel :eq)
          (if (eq mode :ci) (not (stindex-exact idx)) t)
          (if (eq mode :ci) (not (stindex-exact idx)) (stindex-exact idx)))))

(defun st-cond-bounds (cd stored)
  "(values lo lo-incl hi hi-incl) for the condition relation with the stored comparison value."
  (ecase (stcond-rel cd)
    (:eq (values stored t stored t))
    (:lt (values :none nil stored nil))
    (:le (values :none nil stored t))
    (:gt (values stored nil :none nil))
    (:ge (values stored t :none nil))
    (:prefix (values stored t :none nil))))

(defun st-prefix-hi-pred (idx prefix)
  (let ((exact (stindex-exact idx)))
    (lambda (e) (let ((k (car (car e))))
                  (and (stringp k) (> (st-cmp-strings k prefix exact) 0) (not (st-string-prefix-p prefix k exact)))))))

(defun st-cond-stored (q attr cd)
  "The stored form of the comparison value of CD, or NIL when it cannot be compared with the attribute's type."
  (let* ((p (st-attr-ptype attr)) (v (stcond-value cd)))
    (and (not (null v)) (funcall (ptype-check p) v) (list (funcall (ptype-store p) v (stq-db q))))))

(defun st-candidates-by-conds (q type conds)
  "(values ids description): candidate entity ids for iterating TYPE narrowed with indexes, or NIL if no index helps."
  (let* ((db (stq-db q)) (schema (stdb-schema db)) (sets nil) (desc nil) (covered nil))
    ;; the best multiple index
    (let ((best nil) (best-score 0))
      (dolist (n (st-ancestors schema type))
        (let ((et (st-schema-etype schema n)))
          (when et
            (dolist (m (st-etype-mindexes et))
              (let ((idx (st-find-index db :multiple n (st-mindex-attrs m) (st-mindex-exact m))))
                (when idx
                  (let ((prefix nil) (score 0) (range nil) (attrs (st-mindex-attrs m)))
                    (dolist (an attrs)
                      (let* ((attr (st-attr-or-error schema n an))
                             (eqc (find-if (lambda (cd) (and (eq (stcond-rel cd) :eq) (eq (stcond-attr cd) an)
                                                             (st-index-serves-p idx (st-attr-ptype attr) :eq (stcond-mode cd))
                                                             (st-cond-stored q attr cd)))
                                           conds)))
                        (if eqc
                            (progn (setq prefix (append prefix (list (car (st-cond-stored q attr eqc))))) (setq score (+ score 1)))
                            (progn
                              (let ((rc (find-if (lambda (cd) (and (member (stcond-rel cd) '(:lt :le :gt :ge)) (eq (stcond-attr cd) an)
                                                                   (st-index-serves-p idx (st-attr-ptype attr) (stcond-rel cd) (stcond-mode cd))
                                                                   (st-cond-stored q attr cd)))
                                                 conds)))
                                (when rc (setq range (list rc (car (st-cond-stored q attr rc)))) (setq score (+ score 1))))
                              (return)))))
                    (when (> score best-score) (setq best (list idx prefix range m n) best-score score)))))))))
      (when best
        (destructuring-bind (idx prefix range m n) best
          (declare (ignorable m))
          (setq covered (append (subseq (stindex-attrs idx) 0 (length prefix)) (and range (list (stcond-attr (first range))))))
          (st-lock (stq-txn q) db (list :mi n (stindex-attrs idx) (stindex-exact idx)) :s)
          (multiple-value-bind (lo lo-incl hi hi-incl) (if range (st-cond-bounds (first range) (second range)) (values :none nil :none nil))
            (multiple-value-bind (lo-pred hi-pred) (st-index-prefix-preds idx prefix lo lo-incl hi hi-incl)
              (push (st-index-ids idx lo-pred hi-pred) sets)
              (push (list :multiple-index (stindex-attrs idx) :prefix (length prefix) (if range :range :none)) desc))))))
    ;; inverse indexes, one per usable condition
    (dolist (cd conds)
      (let ((attr (and (not (member (stcond-attr cd) covered)) (st-find-attr schema type (stcond-attr cd)))))
        (when attr
          (let ((stored (st-cond-stored q attr cd)))
            (when stored
              (dolist (exact '(nil t))
                (let ((idx (st-find-index db :inverse (st-attr-owner attr) (list (st-attr-name attr)) exact)))
                  (when (and idx (st-index-serves-p idx (st-attr-ptype attr) (stcond-rel cd) (stcond-mode cd)))
                    (st-lock (stq-txn q) db (list :attr (st-attr-owner attr) (st-attr-name attr)) :s)
                    (multiple-value-bind (lo lo-incl hi hi-incl) (st-cond-bounds cd (car stored))
                      (multiple-value-bind (lo-pred hi-pred) (st-index-prefix-preds idx nil lo lo-incl hi hi-incl)
                        (when (eq (stcond-rel cd) :prefix) (setq hi-pred (st-prefix-hi-pred idx (car stored))))
                        (push (st-index-ids idx lo-pred hi-pred) sets)
                        (push (list :inverse-index (st-attr-name attr) (stcond-rel cd)) desc)))
                    (return)))))))))
    (when sets
      (let ((result (car sets)))
        (dolist (s (cdr sets))
          (let ((h (make-hash-table :test 'eql)))
            (dolist (id s) (setf (gethash id h) t))
            (setq result (remove-if-not (lambda (id) (gethash id h)) result))))
        (values result (nreverse desc))))))

;;; ---- ordering -------------------------------------------------------------------------------------------------------------------------

(defun st-direction-descending-p (d) (and (symbolp d) (string= (symbol-name d) "DESCENDING")))

(defun st-order-attrs (q type order)
  "The (attr . descending-p) pairs of an :ORDER-BY on attributes of the first variable, or :COMPLEX."
  (let ((out nil) (schema (stdb-schema (stq-db q))))
    (dolist (o order)
      (let ((spec (first o)))
        (unless (and (eq (car spec) :attr) (eql (second spec) 0))
          (st-error "FUNCTION-ERROR" "The :ORDER-BY of a FOR-EACH must use attributes of its first variable"))
        (let ((attr (st-find-attr schema type (third spec))))
          (unless attr (st-error "NO-FUNCTION-NAMED" "Cannot order by ~S: no such attribute of ~S" (third spec) type))
          (push (cons attr (st-direction-descending-p (second o))) out))))
    (nreverse out)))

(defun st-cmp-entry (a b descending)
  "Compare two (stored-or-null . ptype) sort keys; nulls sort lowest."
  (let* ((x (car a)) (y (car b)) (p (cdr a))
         (c (cond ((and (st-null-p x) (st-null-p y)) 0) ((st-null-p x) -1) ((st-null-p y) 1)
                  (t (or (st-compare-stored p x y nil) 0)))))
    (if descending (- c) c)))

(defun st-sort-ids (q type ids order-attrs)
  "IDS sorted by the attributes ORDER-ATTRS (stable); reads each attribute under a shared lock."
  (let* ((db (stq-db q))
         (keyed (mapcar (lambda (id)
                          (st-lock (stq-txn q) db (list :e id) :s)
                          (let ((ent (gethash id (stdb-entities db))))
                            (cons id (and ent (mapcar (lambda (oa) (cons (st-rec-get ent (car oa)) (st-attr-ptype (car oa)))) order-attrs)))))
                        ids)))
    (declare (ignorable type))
    (mapcar #'car
            (stable-sort keyed (lambda (a b)
                                 (let ((ka (cdr a)) (kb (cdr b)))
                                   (loop for oa in order-attrs for x in ka for y in kb
                                         do (let ((c (st-cmp-entry x y (cdr oa))))
                                              (cond ((< c 0) (return t)) ((> c 0) (return nil))))
                                         finally (return nil))))))))

(defun st-extent-count (db owner)
  (let ((n 0))
    (dolist (d (st-descendants (stdb-schema db) owner))
      (let ((ext (gethash d (stdb-extents db)))) (when ext (setq n (+ n (hash-table-count ext))))))
    n))

(defun st-order-by-index (q type order-attrs conds)
  "Entity ids of TYPE in the requested order read straight from an index, or NIL when no index can give exactly that order."
  (let* ((db (stq-db q)) (schema (stdb-schema db)) (descending (cdr (first order-attrs))))
    (when (and order-attrs (every (lambda (oa) (eq (cdr oa) descending)) order-attrs))
      (let ((oattrs (mapcar (lambda (oa) (st-attr-name (car oa))) order-attrs)))
        ;; a single-attribute inverse index
        (when (null (cdr order-attrs))
          (let* ((attr (car (first order-attrs))))
            (unless (st-attr-set-p attr)
              (let ((idx (st-find-index db :inverse (st-attr-owner attr) (list (st-attr-name attr)) nil)))
                (when (and idx (= (st-ord-count (stindex-ord idx)) (st-extent-count db (st-attr-owner attr))))
                  (st-lock (stq-txn q) db (list :attr (st-attr-owner attr) (st-attr-name attr)) :s)
                  (return-from st-order-by-index
                    (values (st-index-ids idx nil nil descending) (list :order-index (st-attr-name attr) (if descending :descending :ascending)))))))))
        ;; a multiple index: leading equalities, then exactly the order attributes
        (dolist (n (st-ancestors schema type))
          (let ((et (st-schema-etype schema n)))
            (when et
              (dolist (m (st-etype-mindexes et))
                (let* ((attrs (st-mindex-attrs m)) (idx (st-find-index db :multiple n attrs (st-mindex-exact m))) (prefix nil) (rest attrs))
                  (when idx
                    (loop (when (or (null rest) (equal rest oattrs)) (return))
                          (let* ((an (car rest)) (attr (st-attr-or-error schema n an))
                                 (cd (find-if (lambda (c) (and (eq (stcond-rel c) :eq) (eq (stcond-attr c) an)
                                                               (st-index-serves-p idx (st-attr-ptype attr) :eq (stcond-mode c))
                                                               (st-cond-stored q attr c)))
                                              conds)))
                            (if cd (progn (setq prefix (append prefix (list (car (st-cond-stored q attr cd))))) (setq rest (cdr rest)))
                                (return))))
                    (when (and (equal rest oattrs) (= (st-ord-count (stindex-ord idx)) (st-extent-count db n)))
                      (st-lock (stq-txn q) db (list :mi n attrs (st-mindex-exact m)) :s)
                      (multiple-value-bind (lo-pred hi-pred) (st-index-prefix-preds idx prefix :none nil :none nil)
                        (return-from st-order-by-index
                          (values (st-index-ids idx lo-pred hi-pred descending)
                                  (list :order-multiple-index attrs (if descending :descending :ascending))))))))))))
        nil))))

;;; ---- iterating --------------------------------------------------------------------------------------------------------------------------

(defun st-level-items (q level)
  "The Lisp values variable LEVEL takes at this point, filtered by the criteria that can be decided now, in order."
  (let* ((db (stq-db q)) (txn (stq-txn q)) (source (nth level (stq-sources q)))
         (crits (remove-if-not (lambda (c) (eql (st-crit-level c) level)) (stq-crits q)))
         (plan nil) (items nil))
    (if (eq (car source) :set)
        (let* ((h (aref (stq-consts q) (third source))))
          (setq plan (list :set (second source)))
          (setq items (st-attribute-value h (second source))))
        (let* ((type (second source)) (conds (st-extract-conds q level crits type)) (ids nil) (order-attrs nil))
          (st-etype-or-error (stdb-schema db) type)
          (st-lock-extents-shared txn db type)
          (let ((order (and (eql level 0) (stq-order q))))
            (when order (setq order-attrs (st-order-attrs q type order)))
            (multiple-value-bind (cand desc) (st-candidates-by-conds q type conds)
              (cond (desc (setq ids cand plan (list :access desc)))
                    (t (multiple-value-bind (oids odesc)
                           (and order-attrs (st-order-by-index q type order-attrs conds))
                         (if oids
                             (setq ids oids plan (list :access (list (list :extent type)) :order odesc) order-attrs :ordered)
                             (setq ids (st-extent-ids db type) plan (list :access (list (list :extent type)))))))))
            (when (and order-attrs (not (eq order-attrs :ordered)))
              (setq ids (st-sort-ids q type ids order-attrs))
              (setq plan (append plan (list :order (list :sort (mapcar (lambda (oa) (st-attr-name (car oa))) order-attrs)))))))
          ;; locks and decode
          (dolist (id ids)
            (let ((ent (progn (st-lock txn db (list :e id) :s) (gethash id (stdb-entities db)))))
              (when (and ent (st-subtype-p (stdb-schema db) (stent-type ent) type))
                (push (st-handle-for db id) items))))
          (setq items (nreverse items))))
    (when (<= (length (stq-plans q)) level) (setf (stq-plans q) (append (stq-plans q) (list plan))))
    (if (null crits)
        items
        (remove-if-not (lambda (it)
                         (setf (aref (stq-vals q) level) it)
                         (every (lambda (c) (st-apply-crit q c)) crits))
                       items))))

(defun st-exec-level (q level)
  (if (>= level (stq-n q))
      (progn
        (setf (stq-counter q) (+ (stq-counter q) 1))
        (let ((*st-in-foreach* (stq-counter q)))
          (apply (stq-fn q) (coerce (stq-vals q) 'list)))
        (when (and (stq-count q) (>= (stq-counter q) (stq-count q))) (setf (stq-done q) t)))
      (dolist (it (st-level-items q level))
        (when (stq-done q) (return))
        (setf (aref (stq-vals q) level) it)
        (st-exec-level q (+ level 1)))))

(defun st-for-each-exec (sources crits order count-idx db consts fn)
  (let* ((db (let ((d (or db (st-current-db)))) (unless (typep d 'stdb) (st-error "FUNCTION-ERROR" "~S is not a database object" d)) d))
         (txn (st-require-txn db))
         (q (make-stq :db db :txn txn :sources sources :crits crits :order order :consts consts :fn fn
                      :count (and count-idx (aref consts count-idx)) :n (length sources)
                      :vals (make-array (length sources) :initial-element nil))))
    ;; criteria that mention no variable are decided once
    (let ((pre (remove-if-not (lambda (c) (< (st-crit-level c) 0)) crits)))
      (when (every (lambda (c) (st-apply-crit q c)) pre)
        (when (or (null count-idx) (> (stq-count q) 0))
          (st-exec-level q 0))))
    (setf (symbol-value *st-last-plan-symbol*) (stq-plans q))
    nil))

;;; ---- the dynamic versions -------------------------------------------------------------------------------------------------------------

(defun st-dynamic-crits (where)
  "Criteria (and constants) from the :WHERE list of FOR-EACH*: each element is (attribute-name operator value)."
  (let ((consts nil) (crits nil))
    (dolist (w where)
      (destructuring-bind (attr op value) w
        (let ((k (length consts)))
          (setq consts (append consts (list value)))
          (push (cond ((and (symbolp op) (string= (symbol-name op) "TYPEP")) (list :typep (list :var 0) (list :const k)))
                      ((and (symbolp op) (member (symbol-name op) '("STRING-SEARCH" "STRING-SEARCH-EXACT" "STRING-PREFIX" "STRING-PREFIX-EXACT") :test #'string=))
                       (list op (list :const k) (list :attr 0 attr)))   ; these operators take the pattern first
                      (t (list op (list :attr 0 attr) (list :const k))))
                crits))))
    (values (nreverse crits) consts)))

(defun st-for-each* (fn type &key where order-by count (database nil))
  "The function version of FOR-EACH over one entity TYPE."
  (multiple-value-bind (crits consts) (st-dynamic-crits where)
    (let* ((order (let ((acc nil) (rest order-by))
                    (loop (when (null rest) (return))
                          (push (list (list :attr 0 (car rest)) (cadr rest)) acc)
                          (setq rest (cddr rest)))
                    (nreverse acc)))
           (cvec (coerce (if count (append consts (list count)) consts) 'simple-vector)))
      (st-for-each-exec (list (list :type type)) crits order (and count (length consts)) database cvec fn))))

(defun st-count-entities* (type &key where (database nil))
  (let ((n 0)) (st-for-each* (lambda (e) (declare (ignore e)) (setq n (+ n 1))) type :where where :database database) n))
