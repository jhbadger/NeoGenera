;;;; 40-st-entity.lisp -- Statice: entity handles, constructors, attribute readers and writers, sets, inverse readers, deletion,
;;;; the dynamic operations and cached attributes.

(in-package :cl)

;;; ---- entity handles --------------------------------------------------------------------------------------------------------------------

(defvar *st-handle-class*
  (let ((sym (st-public "ENTITY-HANDLE")))
    (eval `(defflavor ,sym ((%id nil) (%db nil) (%type nil) (%state :live) (%cache nil)) () :initable-instance-variables))
    sym)
  "The symbol naming the root flavor of all entity handles (STATICE:ENTITY-HANDLE).")

(defun st-entity-handle-p (x) (typep x *st-handle-class*))
(defun st-handle-id (h) (slot-value h '%id))
(defun st-handle-db (h) (slot-value h '%db))
(defun st-handle-type (h) (slot-value h '%type))
(defun st-handle-state (h) (slot-value h '%state))
(defun st-mark-handle-state (h state) (setf (slot-value h '%state) state))

(defmethod print-object ((h statice::entity-handle) stream)
  (format stream "#<~A ~D~A>" (st-handle-type h) (st-handle-id h)
          (let ((s (st-handle-state h))) (if (eq s :live) "" (format nil " ~(~A~)" s)))))

(defun st-handle-for (db id)
  "The one entity handle of DB for the entity ID, made on first use."
  (or (gethash id (stdb-handles db))
      (let ((ent (gethash id (stdb-entities db))))
        (unless ent (st-error "FUNCTION-ERROR" "No entity ~D in database ~A" id (stdb-pathname db)))
        (setf (gethash id (stdb-handles db))
              (make-instance (stent-type ent) :%id id :%db db :%type (stent-type ent) :%state :live)))))

(defun st-entity-handle-of-type-p (h etype)
  (and (st-entity-handle-p h)
       (let ((ty (st-handle-type h)) (db (st-handle-db h)))
         (and ty db (st-subtype-p (stdb-schema db) ty etype)))))

(defun st-check-handle (h)
  "Signal the proper error for a handle that cannot be used any more."
  (case (st-handle-state h)
    ((:live :pending) t)
    (:deleted (st-error-with "ENTITY-HANDLE-DELETED" (list :entity-handle h) "The entity ~S has been deleted" h))
    (:aborted (st-error-with "ENTITY-HANDLE-NOT-COMMITTED" (list :entity-handle h)
                             "The entity ~S was created in a transaction that was aborted" h))
    (:terminated (st-error "DATABASE-TERMINATED" "The database of entity ~S has been terminated" h))
    (t t)))

(defun st-ent-locked (txn h mode)
  "Lock the entity H in MODE and return its record, signalling an error if it no longer exists."
  (let* ((db (st-handle-db h)) (id (st-handle-id h)))
    (st-check-handle h)
    (st-lock txn db (list :e id) mode)
    (st-check-handle h)
    (or (gethash id (stdb-entities db))
        (st-error-with "ENTITY-HANDLE-DELETED" (list :entity-handle h) "The entity ~S has been deleted" h))))

;;; ---- converting values ---------------------------------------------------------------------------------------------------------------

(defun st-bad-value (attr value)
  (when (st-entity-handle-p value)
    (let ((p (st-attr-ptype attr)))
      (when (and (eq (ptype-kind p) :entity) (ptype-etype p))
        (st-error-with "WRONG-TYPE-ENTITY" (list :entity-handle value :expected-type (ptype-etype p))
                       "The entity ~S is not of type ~S, required by attribute ~S" value (ptype-etype p) (st-attr-name attr)))))
  (st-error "FUNCTION-ERROR" "The value ~S is not of type ~S, the type of attribute ~S of ~S"
            value (st-attr-type-spec attr) (st-attr-name attr) (st-attr-owner attr)))

(defun st-check-handle-db (db value)
  (when (st-entity-handle-p value)
    (unless (eq (st-handle-db value) db)
      (st-error "FUNCTION-ERROR" "The entity ~S belongs to a different database" value))
    (when (member (st-handle-state value) '(:deleted :aborted))
      (st-check-handle value))))

(defun st-lisp-to-stored (db attr value)
  "The stored form of the Lisp VALUE for the single-valued ATTR; NIL means null unless NIL is a value of the type."
  (let ((p (st-attr-ptype attr)))
    (cond ((and (null value) (not (ptype-nil-ok p))) *st-null*)
          (t (when (st-contains-handle-p value) (st-check-handle-db db value))
             (unless (funcall (ptype-check p) value) (st-bad-value attr value))
             (funcall (ptype-store p) value db)))))

(defun st-lisp-to-stored-set (db attr value)
  (unless (and (listp value) (st-proper-list-p value))
    (st-error "VALUE-NOT-A-SET" "Expected a list of values for the set-valued attribute ~S, got ~S" (st-attr-name attr) value))
  (let ((p (st-attr-ptype attr)))
    (mapcar (lambda (e)
              (when (st-contains-handle-p e) (st-check-handle-db db e))
              (unless (funcall (ptype-check p) e) (st-bad-value attr e))
              (funcall (ptype-store p) e db))
            value)))

(defun st-proper-list-p (x) (and (listp x) (null (cdr (last x)))))

(defun st-stored-to-lisp (db attr stored)
  "(values lisp-value non-null-p) for the stored value of a single-valued attribute."
  (if (st-null-p stored)
      (values nil nil)
      (values (funcall (ptype-fetch (st-attr-ptype attr)) stored db) t)))

(defun st-stored-set-to-lisp (db attr stored)
  (let ((f (ptype-fetch (st-attr-ptype attr))))
    (mapcar (lambda (e) (funcall f e db)) stored)))

(defun st-stored-equal (a b)
  (cond ((and (st-ref-p a) (st-ref-p b)) (eql (st-ref-id a) (st-ref-id b)))
        ((and (consp a) (consp b)) (and (st-stored-equal (car a) (car b)) (st-stored-equal (cdr a) (cdr b))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'st-stored-equal a b)))
        (t (equal a b))))

;;; ---- attribute lookup ------------------------------------------------------------------------------------------------------------------

(defun st-real-attr (db owner key)
  (st-attr-or-error (stdb-schema db) owner key))

(defun st-attr-lock-extra (txn db attr mode)
  "Locks on an attribute's indexes, taken exclusively by writers so index-based queries see consistent ranges."
  (when (eq mode :x)
    (let ((owner (st-attr-owner attr)) (name (st-attr-name attr)))
      (when (st-indexes-on db owner name) (st-lock txn db (list :attr owner name) :x))
      (dolist (n (st-ancestors (stdb-schema db) owner))
        (let ((et (st-schema-etype (stdb-schema db) n)))
          (when et
            (dolist (m (st-etype-mindexes et))
              (when (member name (st-mindex-attrs m)) (st-lock txn db (list :mi n (st-mindex-attrs m) (st-mindex-exact m)) :x)))))))))

;;; ---- cached attributes -----------------------------------------------------------------------------------------------------------------

(defun st-cache-put (h attr value ok)
  (let ((cell (assoc (st-attr-name attr) (slot-value h '%cache))))
    (if cell (setf (cdr cell) (cons value ok))
        (push (cons (st-attr-name attr) (cons value ok)) (slot-value h '%cache)))))

(defun st-cache-get (h attr) (assoc (st-attr-name attr) (slot-value h '%cache)))

;;; ---- readers -----------------------------------------------------------------------------------------------------------------------------

(defun st-read-stored (txn db h attr)
  "The stored value of ATTR for the entity H, under a shared lock."
  (let ((ent (st-ent-locked txn h :s)))
    (declare (ignorable db))
    (st-rec-get ent attr)))

(defun st-read-attr (h owner aname)
  "The reader function body: (values value t), or (values nil nil) for the null value; a set-valued attribute returns a list."
  (let* ((db (st-handle-db h)) (attr (st-real-attr db owner aname)))
    (cond
      ((and (null *st-txn*) (st-attr-cached attr))
       (let ((cell (st-cache-get h attr)))
         (unless cell
           (st-run-transaction (lambda () (st-read-attr h owner aname)) (find-symbol "RESTARTABLE-TRANSACTION-ABORT" *st-dbfs*))
           (setq cell (st-cache-get h attr)))
         (values-list (list (cadr cell) (cddr cell)))))
      (t
       (let* ((txn (st-require-txn db)) (stored (st-read-stored txn db h attr)))
         (if (st-attr-set-p attr)
             (let ((v (st-stored-set-to-lisp db attr stored)))
               (when (st-attr-cached attr) (st-cache-put h attr v t))
               (values v t))
             (multiple-value-bind (v ok) (st-stored-to-lisp db attr stored)
               (when (st-attr-cached attr) (st-cache-put h attr v ok))
               (values v ok))))))))

;;; ---- uniqueness ------------------------------------------------------------------------------------------------------------------------

(defun st-check-unique-value (txn db ent attr stored-elements)
  "Signal FUNCTION-UNIQUENESS-VIOLATION if another entity holds one of STORED-ELEMENTS in the unique ATTR."
  (when (st-attr-unique attr)
    (dolist (e stored-elements)
      (st-lock txn db (list :u (st-attr-owner attr) (st-attr-name attr) e) :x)
      (let ((holder (st-unique-owner db attr e)))
        (when (and holder (not (eql holder (and ent (stent-id ent)))))
          (st-error-with "FUNCTION-UNIQUENESS-VIOLATION"
                         (list :type (st-schema-etype (stdb-schema db) (st-attr-owner attr)) :function attr)
                         "Uniqueness violation: another ~A already has ~S as its ~A" (st-attr-owner attr)
                         (if (st-ref-p e) e (if (integerp e) e e)) (st-attr-name attr)))))))

(defun st-normalized-key (db owner m key)
  (let ((schema (stdb-schema db)))
    (mapcar (lambda (an v)
              (let ((p (st-attr-ptype (st-attr-or-error schema owner an))))
                (if (and (not (st-mindex-exact m)) (ptype-text-p p) (stringp v)) (string-downcase v) v)))
            (st-mindex-attrs m) key)))

(defun st-check-unique-mindexes (txn db owner-type new-values-fn id &optional only-attr)
  "Check the unique multiple indexes of OWNER-TYPE's chain against the values NEW-VALUES-FN gives for each attribute name."
  (dolist (n (st-ancestors (stdb-schema db) owner-type))
    (let ((et (st-schema-etype (stdb-schema db) n)))
      (when et
        (dolist (m (st-etype-mindexes et))
          (when (and (st-mindex-unique m) (or (null only-attr) (member only-attr (st-mindex-attrs m))))
            (let ((key nil) (nullp nil))
              (dolist (an (st-mindex-attrs m))
                (let ((v (funcall new-values-fn an))) (if (st-null-p v) (setq nullp t) (push v key))))
              (unless nullp
                (let* ((k (st-normalized-key db n m (nreverse key))) (uk (st-mindex-unique-key n m k)))
                  (st-lock txn db (list :mu n (st-mindex-attrs m) (st-mindex-exact m) k) :x)
                  (let ((holder (gethash uk (stdb-uniques db))))
                    (when (and holder (not (eql holder id)))
                      (st-error-with "INDEX-UNIQUENESS-VIOLATION"
                                     (list :type et :functions (mapcar (lambda (an) (st-attr-or-error (stdb-schema db) n an)) (st-mindex-attrs m)))
                                     "Uniqueness violation: another ~A already has the values ~S for ~{~A~^, ~}" n k (st-mindex-attrs m)))))))))))))

;;; ---- writers -----------------------------------------------------------------------------------------------------------------------------

(defun st-write-attr (h owner aname value)
  "The writer function body: set the attribute, or replace the whole set of a set-valued attribute."
  (let* ((db (st-handle-db h)) (attr (st-real-attr db owner aname)) (txn (st-require-txn db)))
    (when (st-attr-read-only attr)
      (st-error "FUNCTION-ERROR" "The attribute ~S of ~S is read-only" (st-attr-name attr) (st-attr-owner attr)))
    (let ((ent (st-ent-locked txn h :x)))
      (st-attr-lock-extra txn db attr :x)
      (let ((stored (if (st-attr-set-p attr) (st-lisp-to-stored-set db attr value) (st-lisp-to-stored db attr value))))
        (when (and (not (st-attr-set-p attr)) (st-null-p stored) (st-attr-no-nulls attr))
          (st-error "FUNCTION-ERROR" "The attribute ~S of ~S does not allow null values" (st-attr-name attr) (st-attr-owner attr)))
        (st-check-unique-value txn db ent attr (st-elements attr stored))
        (st-check-unique-mindexes txn db (stent-type ent)
                                  (lambda (an) (if (eq an (st-attr-name attr)) stored (st-rec-get ent (st-real-attr db (stent-type ent) an))))
                                  (stent-id ent) (st-attr-name attr))
        (st-put-attr txn db ent attr stored)
        (let ((c (st-cache-get h attr))) (when c (st-cache-put h attr value (not (st-null-p stored)))))
        value))))

(defun st-set-null (h key)
  (let* ((db (st-handle-db h)) (txn (st-require-txn db)) (ent (st-ent-locked txn h :x))
         (attr (st-real-attr db (stent-type ent) key)))
    (when (st-attr-set-p attr) (st-error "FUNCTION-ERROR" "~S is set-valued: it has no null value" (st-attr-name attr)))
    (when (st-attr-read-only attr) (st-error "FUNCTION-ERROR" "The attribute ~S is read-only" (st-attr-name attr)))
    (when (st-attr-no-nulls attr) (st-error "FUNCTION-ERROR" "The attribute ~S does not allow null values" (st-attr-name attr)))
    (st-attr-lock-extra txn db attr :x)
    (st-put-attr txn db ent attr *st-null*)
    (let ((c (st-cache-get h attr))) (when c (st-cache-put h attr nil nil)))
    nil))

;;; ---- sets ----------------------------------------------------------------------------------------------------------------------------------

(defun st-set-attr-for (h key)
  (let* ((db (st-handle-db h)) (attr (st-real-attr db (st-handle-type h) key)))
    (unless (st-attr-set-p attr)
      (st-error "VALUE-NOT-A-SET" "The attribute ~S of ~S is not set-valued" (st-attr-name attr) (st-attr-owner attr)))
    (when (st-attr-read-only attr)
      (st-error "FUNCTION-ERROR" "The attribute ~S is read-only: ADD-TO-SET and DELETE-FROM-SET are not allowed" (st-attr-name attr)))
    attr))

(defun st-add-to-set (h key value)
  (let* ((db (st-handle-db h)) (attr (st-set-attr-for h key)) (txn (st-require-txn db)) (ent (st-ent-locked txn h :x)))
    (st-attr-lock-extra txn db attr :x)
    (let ((stored (car (st-lisp-to-stored-set db attr (list value)))))
      (st-check-unique-value txn db ent attr (list stored))
      (st-put-attr txn db ent attr (append (st-rec-get ent attr) (list stored)))
      (let ((c (st-cache-get h attr))) (when c (setf (slot-value h '%cache) (remove c (slot-value h '%cache)))))
      value)))

(defun st-delete-from-set (h key value)
  (let* ((db (st-handle-db h)) (attr (st-set-attr-for h key)) (txn (st-require-txn db)) (ent (st-ent-locked txn h :x)))
    (st-attr-lock-extra txn db attr :x)
    (let* ((stored (car (st-lisp-to-stored-set db attr (list value)))) (cur (st-rec-get ent attr))
           (pos (position stored cur :test #'st-stored-equal)))
      (unless pos
        (st-error-with "ENTITY-NOT-FOUND-IN-SET" (list :entity-handle value :set-of-entities (st-stored-set-to-lisp db attr cur))
                       "~S is not a member of the set ~S of ~S" value (st-attr-name attr) h))
      (st-put-attr txn db ent attr (append (subseq cur 0 pos) (subseq cur (+ pos 1))))
      (let ((c (st-cache-get h attr))) (when c (setf (slot-value h '%cache) (remove c (slot-value h '%cache)))))
      value)))

;;; ---- constructing entities ---------------------------------------------------------------------------------------------------------------

(defun st-keyword-attr (db type key)
  "The attribute of TYPE whose name is the keyword KEY (compared by name)."
  (find-if (lambda (a) (string= (symbol-name (st-attr-name a)) (symbol-name key))) (st-all-attrs (stdb-schema db) type)))

(defun st-make-entity (type keys)
  "Create an entity of TYPE in the current database initialised from the plist KEYS; returns its handle."
  (let* ((db (st-current-db)) (txn (st-require-txn db)) (etype (st-db-etype db type)) (attrs (st-all-attrs (stdb-schema db) type)))
    (declare (ignorable etype))
    (unless (evenp (length keys)) (st-error "FUNCTION-ERROR" "Odd number of keyword arguments to the constructor of ~S" type))
    (loop for (k nil) on keys by #'cddr
          do (unless (st-keyword-attr db type k) (st-error "NO-FUNCTION-NAMED" "Entity type ~S has no attribute ~S" type k)))
    (st-lock txn db (list :x type) :x)
    (let ((vals nil))
      (dolist (a attrs)
        (let* ((supplied (loop for (k v) on keys by #'cddr when (string= (symbol-name k) (symbol-name (st-attr-name a))) return (list v)))
               (raw (cond (supplied (car supplied))
                          ((st-attr-has-initform a) (funcall (st-attr-initform a)))
                          (t nil)))
               (given (or supplied (st-attr-has-initform a)))
               (stored (cond ((st-attr-set-p a) (if given (st-lisp-to-stored-set db a raw) nil))
                             (given (st-lisp-to-stored db a raw))
                             (t *st-null*))))
          (when (and (not (st-attr-set-p a)) (st-null-p stored) (st-attr-no-nulls a))
            (st-error "FUNCTION-ERROR" "The attribute ~S of ~S does not allow null values: a value must be given to the constructor" (st-attr-name a) type))
          (push (cons (st-attr-name a) stored) vals)))
      (setq vals (nreverse vals))
      (dolist (a attrs)
        (st-check-unique-value txn db nil a (st-elements a (cdr (assoc (st-attr-name a) vals)))))
      (st-check-unique-mindexes txn db type (lambda (an) (cdr (assoc an vals))) nil)
      (let* ((ent (st-create-record txn db type vals)) (h (st-handle-for db (stent-id ent))))
        (st-mark-handle-state h :pending)
        (push h (sttxn-created txn))
        (st-push-undo txn (lambda () (remhash (stent-id ent) (stdb-handles db))))
        h))))

;;; ---- inverse readers and writers --------------------------------------------------------------------------------------------------------------

(defun st-lock-extents-shared (txn db type)
  (dolist (n (st-descendants (stdb-schema db) type)) (st-lock txn db (list :x n) :s)))

(defun st-inverse-candidates (txn db owner attr stored exact)
  "Ids of the entities of OWNER that may have STORED among the values of ATTR (narrowed by an index when one exists)."
  (let ((idx (or (and exact (st-find-index db :inverse owner (list (st-attr-name attr)) t))
                 (st-find-index db :inverse owner (list (st-attr-name attr)) nil)
                 (and (not exact) nil))))
    (cond (idx
           (st-lock txn db (list :attr owner (st-attr-name attr)) :s)
           (let ((probe (list stored)))
             (st-index-ids idx
                           (lambda (e) (>= (st-idx-compare-keys idx (car e) probe 1) 0))
                           (lambda (e) (> (st-idx-compare-keys idx (car e) probe 1) 0)))))
          (t (st-extent-ids db owner)))))

(defun st-inverse-read (owner aname value exact)
  "The inverse reader: the entity (or list of entities) whose attribute has VALUE."
  (let* ((db (st-current-db)) (txn (st-require-txn db)) (attr (st-real-attr db owner aname)) (p (st-attr-ptype attr)))
    (when (and (null value) (not (ptype-nil-ok p))) (return-from st-inverse-read (if (st-attr-unique attr) nil nil)))
    (unless (funcall (ptype-check p) value) (return-from st-inverse-read nil))
    (let ((stored (funcall (ptype-store p) value db)) (found nil))
      (st-lock-extents-shared txn db owner)
      (dolist (id (st-inverse-candidates txn db owner attr stored exact))
        (let ((ent (gethash id (stdb-entities db))))
          (when (and ent (st-subtype-p (stdb-schema db) (stent-type ent) owner))
            (st-lock txn db (list :e id) :s)
            (let ((ent (gethash id (stdb-entities db))))
              (when (and ent (some (lambda (e) (st-equal-stored p stored e exact)) (st-elements attr (st-rec-get ent attr))))
                (push id found))))))
      (setq found (nreverse found))
      (if (st-attr-unique attr)
          (and found (st-handle-for db (car found)))
          (mapcar (lambda (id) (st-handle-for db id)) found)))))

(defun st-inverse-write (owner aname value new exact)
  "The inverse writer for entity-typed attributes: make exactly the entities of NEW refer to the entity VALUE."
  (let* ((db (st-current-db)) (attr (st-real-attr db owner aname)))
    (unless (eq (ptype-kind (st-attr-ptype attr)) :entity)
      (st-error "FUNCTION-ERROR" "There is no inverse writer for the attribute ~S: its type is not an entity type" aname))
    (let* ((current (st-inverse-read owner aname value exact))
           (cur-list (if (st-attr-unique attr) (and current (list current)) current))
           (new-list (if (st-attr-unique attr) (and new (list new)) new)))
      (unless (st-proper-list-p new-list) (st-error "VALUE-NOT-A-SET" "Expected a list of entities, got ~S" new))
      (dolist (e cur-list)
        (unless (member e new-list)
          (if (st-attr-set-p attr)
              (st-delete-from-set e aname value)
              (st-write-attr e (st-attr-owner attr) aname nil))))
      (dolist (e new-list)
        (unless (member e cur-list)
          (if (st-attr-set-p attr)
              (st-add-to-set e aname value)
              (st-write-attr e (st-attr-owner attr) aname value))))
      new)))

;;; ---- deleting entities ----------------------------------------------------------------------------------------------------------------------

(defun st-refs-to (db id)
  (let ((seen nil))
    (dolist (c (gethash id (stdb-refs db))) (pushnew c seen :test #'equal))
    (sort seen (lambda (a b) (< (car a) (car b))))))

(defun st-delete-entity (h &optional db)
  "Remove the entity and all traces of it: references to it become null or leave their sets."
  (let* ((db (or db (st-handle-db h))) (txn (st-require-txn db)))
    (unless (eq db (st-handle-db h)) (st-error "FUNCTION-ERROR" "The entity ~S is not in database ~A" h (stdb-pathname db)))
    (let ((ent (st-ent-locked txn h :x)) (id (st-handle-id h)))
      (st-lock txn db (list :x (stent-type ent)) :x)
      ;; lock every record that refers to this entity, until the set of referrers is stable
      (loop
        (let ((before (st-refs-to db id)))
          (dolist (c before) (unless (eql (car c) id) (st-lock txn db (list :e (car c)) :x)))
          (when (equal before (st-refs-to db id)) (return))))
      (dolist (c (st-refs-to db id))
        (unless (eql (car c) id)
          (let* ((src (gethash (car c) (stdb-entities db))))
            (when src
              (let* ((attr (st-real-attr db (stent-type src) (cdr c))) (cur (st-rec-get src attr)))
                (st-attr-lock-extra txn db attr :x)
                (if (st-attr-set-p attr)
                    (st-put-attr txn db src attr (remove-if (lambda (e) (eql (st-element-target attr e) id)) cur))
                    (progn (when (st-attr-no-nulls attr)
                             (st-error "FUNCTION-ERROR" "Cannot delete ~S: the no-nulls attribute ~S of ~S refers to it" h (st-attr-name attr) (st-handle-for db (car c))))
                           (st-put-attr txn db src attr *st-null*))))))))
      (dolist (a (st-all-attrs (stdb-schema db) (stent-type ent))) (st-attr-lock-extra txn db a :x))
      (st-delete-record txn db ent)
      (st-mark-handle-state h :deleted)
      (push h (sttxn-deleted txn))
      (st-push-undo txn (lambda () (st-mark-handle-state h :live)))
      t)))

;;; ---- dynamic operations ----------------------------------------------------------------------------------------------------------------------

(defun st-resolve-attr (h key)
  (let ((db (st-handle-db h)))
    (unless (st-entity-handle-p h)
      (st-error-with "WRONG-TYPE-ENTITY" (list :entity-handle h :expected-type nil) "~S is not an entity handle" h))
    (values (st-real-attr db (st-handle-type h) key) db)))

(defun st-attribute-value (h key &key into)
  (declare (ignorable into))
  (multiple-value-bind (attr db) (st-resolve-attr h key)
    (declare (ignore db))
    (st-read-attr h (st-attr-owner attr) (st-attr-name attr))))

(defun st-set-attribute-value (h key value)
  (multiple-value-bind (attr db) (st-resolve-attr h key)
    (declare (ignore db))
    (st-write-attr h (st-attr-owner attr) (st-attr-name attr) value)))

(defun st-attribute-value-null-p (h key)
  (multiple-value-bind (v ok) (st-attribute-value h key) (declare (ignore v)) (not ok)))

(defun st-attribute-value-length (h key)
  (multiple-value-bind (attr db) (st-resolve-attr h key)
    (declare (ignore db))
    (let ((v (st-read-attr h (st-attr-owner attr) (st-attr-name attr))))
      (cond ((null v) 0) ((listp v) (length v)) (t (length v))))))

(defun st-attribute-value-array-portion (h key from-start from-end into into-start)
  "Copy elements FROM-START..FROM-END of the array-valued attribute into INTO starting at INTO-START."
  (let ((v (st-attribute-value h key)))
    (replace into v :start1 into-start :start2 from-start :end2 from-end)
    into))

(defun st-set-attribute-value-array-portion (h key start end from from-start)
  "Overwrite elements START..END of the array-valued attribute with those of FROM starting at FROM-START."
  (let* ((cur (st-attribute-value h key)) (new (if (stringp cur) (copy-seq cur) (copy-seq cur))))
    (replace new from :start1 start :end1 end :start2 from-start)
    (st-set-attribute-value h key new)
    new))

(defun st-do-text-lines (fn h key delimiter create-function)
  "Call FN on each line of the string-valued attribute KEY of H (lines are separated by DELIMITER)."
  (let ((s (st-attribute-value h key)))
    (when s
      (let ((start 0) (n (length s)))
        (loop
          (let ((end (or (position delimiter s :start start) n)))
            (funcall fn (if create-function (funcall create-function (subseq s start end)) (subseq s start end)))
            (when (>= end n) (return))
            (setq start (+ end 1))))))))
