;;;; 25-st-store.lisp -- Statice: the in-memory store.  Record access, unique tables, indexes and the reference table that
;;;; DELETE-ENTITY uses, all maintained by a handful of primitives that the transaction layer can undo.
;;;;
;;;; Derived structures (indexes, unique tables, references) are functions of the records; they are updated in lock step with every
;;;; record change and rebuilt from the records when a database is opened.  The primitives here take the database mutex but know
;;;; nothing about locks: the entity layer takes Statice locks first.

(in-package :cl)

;;; ---- transaction structure (the protocol is in 30-st-txn.lisp) ----------------------------------------------------------------------

(defstruct (sttxn (:copier nil))
  (id 0) (state :active)
  (undo nil)                                  ; closures, newest first
  (dbs nil)                                   ; databases touched
  (dirty nil)                                 ; alist db -> hash of dirty entity ids
  (held (make-hash-table :test 'equal))       ; (db-path . resource) -> :s or :x
  (created nil) (deleted nil)                 ; entity handles made / deleted in this transaction
  (schema-dirty nil)                          ; databases whose schema changed
  (waiting nil) (doomed nil)
  (ops 0) (restart-count 0) (sync-seq nil))

(defvar *st-txn* nil "The current transaction (bound per process by WITH-TRANSACTION).")

(defun st-push-undo (txn fn) (when txn (push fn (sttxn-undo txn))))

(defun st-mark-dirty (txn db id)
  (when txn
    (let ((cell (assoc db (sttxn-dirty txn))))
      (unless cell (setq cell (cons db (make-hash-table :test 'eql))) (push cell (sttxn-dirty txn)))
      (setf (gethash id (cdr cell)) t))))

;;; ---- record access ------------------------------------------------------------------------------------------------------------------

(defun st-rec-get (ent attr)
  "The stored value of ATTR (an ST-ATTR) in the record ENT; the null value or the empty set when the record has none."
  (let ((cell (assoc (st-attr-name attr) (stent-vals ent) :test #'eq)))
    (cond (cell (cdr cell))
          ((st-attr-set-p attr) nil)
          (t *st-null*))))

(defun st-rec-put (ent attr value)
  (let ((cell (assoc (st-attr-name attr) (stent-vals ent) :test #'eq)))
    (if cell (setf (cdr cell) value)
        (setf (stent-vals ent) (append (stent-vals ent) (list (cons (st-attr-name attr) value)))))
    value))

(defun st-db-etype (db name) (st-etype-or-error (stdb-schema db) name))

;;; ---- unique tables ----------------------------------------------------------------------------------------------------------------------

(defun st-elements (attr stored)
  "The non-null stored elements of ATTR's value: the members of a set, or the single value."
  (cond ((st-attr-set-p attr) stored)
        ((st-null-p stored) nil)
        (t (list stored))))

(defun st-uniq-key (attr e) (list :u (st-attr-owner attr) (st-attr-name attr) e))

(defun st-unique-owner (db attr key)
  "The id of the entity holding KEY in the unique table of ATTR, or NIL."
  (gethash (st-uniq-key attr key) (stdb-uniques db)))

(defun st-mindex-key-list (db ent m)
  "The list of stored values of the multiple index M for the record ENT, or NIL if any is null."
  (let ((out nil) (type (stent-type ent)))
    (dolist (an (st-mindex-attrs m))
      (let* ((a (st-attr-or-error (stdb-schema db) type an)) (v (st-rec-get ent a)))
        (when (st-null-p v) (return-from st-mindex-key-list nil))
        (push v out)))
    (nreverse out)))

(defun st-mindex-entry-key (db ent m)
  "The index key of ENT for the multiple index M: the stored values, with the null marker for null attributes."
  (let ((type (stent-type ent)))
    (mapcar (lambda (an) (st-rec-get ent (st-attr-or-error (stdb-schema db) type an))) (st-mindex-attrs m))))

(defun st-mindex-unique-key (owner m key) (list :mu owner (st-mindex-attrs m) (st-mindex-exact m) key))

;;; ---- the index structures ---------------------------------------------------------------------------------------------------------------

(defun st-index-key (kind owner attrs exact) (list kind owner attrs (and exact t)))

(defun st-find-index (db kind owner attrs exact) (gethash (st-index-key kind owner attrs exact) (stdb-indexes db)))

(defun st-idx-compare-keys (idx a b n)
  "Compare the first N components of the key lists A and B."
  (let ((ptypes (stindex-ptypes idx)) (exact (stindex-exact idx)) (i 0))
    (loop
      (when (>= i n) (return 0))
      (when (null a) (return (if (null b) 0 -1)))
      (when (null b) (return 1))
      (let ((c (cond ((st-null-p (car a)) (if (st-null-p (car b)) 0 -1))
                     ((st-null-p (car b)) 1)
                     (t (st-compare-stored (car ptypes) (car a) (car b) exact)))))
        (when (and c (/= c 0)) (return c)))
      (setq a (cdr a) b (cdr b) ptypes (cdr ptypes) i (+ i 1)))))

(defun st-make-index-ord (idx)
  (make-st-ord :cmp (lambda (x y)
                      (let ((c (st-idx-compare-keys idx (car x) (car y) 1000)))
                        (if (/= c 0) c (st-cmp-numbers (cdr x) (cdr y)))))))

(defun st-index-owner-attrs (db idx)
  (mapcar (lambda (an) (st-attr-or-error (stdb-schema db) (stindex-owner idx) an)) (stindex-attrs idx)))

(defun st-create-index-struct (db kind owner attrs exact)
  (let* ((schema (stdb-schema db))
         (ptypes (mapcar (lambda (an) (st-attr-ptype (st-attr-or-error schema owner an))) attrs)))
    (dolist (p ptypes)
      (unless (ptype-cmp p)
        (st-error "FUNCTION-ERROR" "Values of type ~S have no ordering, so they cannot be indexed" (ptype-spec p))))
    (let ((idx (make-stindex :kind kind :owner owner :attrs attrs :exact (and exact t) :ptypes ptypes)))
      (setf (stindex-ord idx) (st-make-index-ord idx))
      (setf (gethash (st-index-key kind owner attrs exact) (stdb-indexes db)) idx)
      idx)))

(defun st-index-entries-for (db idx ent)
  "The entries (key-list . id) that the record ENT contributes to IDX."
  (let ((id (stent-id ent)))
    (if (eq (stindex-kind idx) :inverse)
        (let* ((a (st-attr-or-error (stdb-schema db) (stent-type ent) (first (stindex-attrs idx)))))
          (mapcar (lambda (e) (cons (list e) id)) (st-elements a (st-rec-get ent a))))
        (let ((m (find (stindex-attrs idx) (st-etype-mindexes (st-db-etype db (stindex-owner idx))) :key #'st-mindex-attrs :test #'equal)))
          (and m (list (cons (st-mindex-entry-key db ent m) id)))))))

(defun st-index-applies-p (db idx ent)
  (st-subtype-p (stdb-schema db) (stent-type ent) (stindex-owner idx)))

(defun st-populate-index (db idx)
  (maphash (lambda (id ent) (declare (ignore id))
             (when (st-index-applies-p db idx ent)
               (dolist (e (st-index-entries-for db idx ent)) (st-ord-insert (stindex-ord idx) e))))
           (stdb-entities db)))

(defun st-wanted-indexes (db)
  "The index keys the real schema asks for."
  (let ((keys nil))
    (dolist (et (st-schema-types (stdb-schema db)))
      (dolist (a (st-etype-attrs et))
        (when (st-attr-inverse-index a) (push (st-index-key :inverse (st-etype-name et) (list (st-attr-name a)) nil) keys))
        (when (st-attr-inverse-index-exact a) (push (st-index-key :inverse (st-etype-name et) (list (st-attr-name a)) t) keys)))
      (dolist (m (st-etype-mindexes et))
        (push (st-index-key :multiple (st-etype-name et) (st-mindex-attrs m) (st-mindex-exact m)) keys)))
    keys))

(defun st-sync-indexes (db &key populate)
  "Make the index structures match the real schema: create missing ones (filled from the records when POPULATE), drop the rest."
  (let ((wanted (st-wanted-indexes db)))
    (dolist (k wanted)
      (unless (gethash k (stdb-indexes db))
        (let ((idx (st-create-index-struct db (first k) (second k) (third k) (fourth k))))
          (when populate (st-populate-index db idx)))))
    (let ((drop nil))
      (maphash (lambda (k idx) (declare (ignore idx)) (unless (member k wanted :test #'equal) (push k drop))) (stdb-indexes db))
      (dolist (k drop) (remhash k (stdb-indexes db))))))

;;; ---- deriving structures from a stored value ------------------------------------------------------------------------------------------

(defun st-element-target (attr e)
  "The entity id that the stored element E of ATTR refers to, or NIL."
  (let ((kind (ptype-kind (st-attr-ptype attr))))
    (cond ((and (eq kind :entity) (integerp e)) e)
          ((st-ref-p e) (st-ref-id e))
          (t nil))))

(defun st-refs-add (db target src attr-name)
  (push (cons src attr-name) (gethash target (stdb-refs db))))

(defun st-refs-remove (db target src attr-name)
  (let ((l (remove-if (lambda (c) (and (eql (car c) src) (eq (cdr c) attr-name))) (gethash target (stdb-refs db)) :count 1)))
    (if l (setf (gethash target (stdb-refs db)) l) (remhash target (stdb-refs db)))))

(defun st-indexes-on (db owner attr-name)
  (let ((out nil))
    (dolist (exact '(nil t))
      (let ((i (st-find-index db :inverse owner (list attr-name) exact))) (when i (push i out))))
    out))

(defun st-derive-attr (db ent attr stored sign)
  "Add (SIGN = 1) or remove (SIGN = -1) the unique-table, inverse-index and reference entries for the value STORED of ATTR in ENT."
  (let ((id (stent-id ent)) (owner (st-attr-owner attr)) (name (st-attr-name attr)))
    (dolist (e (st-elements attr stored))
      (when (st-attr-unique attr)
        (let ((k (st-uniq-key attr e)))
          (if (> sign 0) (setf (gethash k (stdb-uniques db)) id)
              (when (eql (gethash k (stdb-uniques db)) id) (remhash k (stdb-uniques db))))))
      (dolist (idx (st-indexes-on db owner name))
        (if (> sign 0) (st-ord-insert (stindex-ord idx) (cons (list e) id))
            (st-ord-delete (stindex-ord idx) (cons (list e) id))))
      (let ((target (st-element-target attr e)))
        (when target (if (> sign 0) (st-refs-add db target id name) (st-refs-remove db target id name)))))))

(defun st-mindexes-of-entity (db ent)
  "The (owner . ST-MINDEX) pairs that apply to ENT."
  (let ((out nil))
    (dolist (n (st-ancestors (stdb-schema db) (stent-type ent)))
      (let ((et (st-schema-etype (stdb-schema db) n)))
        (when et (dolist (m (st-etype-mindexes et)) (push (cons n m) out)))))
    (nreverse out)))

(defun st-derive-one-mindex (db ent owner m sign)
  "Add or remove ENT's entry in the multiple index M (declared by OWNER) and, when the index is unique, its unique-table entry.
The index holds every entity (null attributes sort lowest); only the uniqueness constraint ignores entities with a null."
  (let ((entry (st-mindex-entry-key db ent m)) (key (st-mindex-key-list db ent m)))
    (let ((idx (st-find-index db :multiple owner (st-mindex-attrs m) (st-mindex-exact m))))
      (when idx
        (if (> sign 0) (st-ord-insert (stindex-ord idx) (cons entry (stent-id ent)))
            (st-ord-delete (stindex-ord idx) (cons entry (stent-id ent))))))
    (when key
      (when (st-mindex-unique m)
        (let ((uk (st-mindex-unique-key owner m (st-uniq-normalize db owner m key))))
          (if (> sign 0) (setf (gethash uk (stdb-uniques db)) (stent-id ent))
              (when (eql (gethash uk (stdb-uniques db)) (stent-id ent)) (remhash uk (stdb-uniques db)))))))))

(defun st-derive-mindexes (db ent sign &optional attr-name)
  "Add or remove ENT's entries in the multiple indexes (those involving ATTR-NAME, or all)."
  (dolist (om (st-mindexes-of-entity db ent))
    (when (or (null attr-name) (member attr-name (st-mindex-attrs (cdr om))))
      (st-derive-one-mindex db ent (car om) (cdr om) sign))))

(defun st-uniq-normalize (db owner m key) (st-normalized-key db owner m key))

(defun st-derive-entity (db ent sign)
  (dolist (a (st-all-attrs (stdb-schema db) (stent-type ent)))
    (st-derive-attr db ent a (st-rec-get ent a) sign))
  (st-derive-mindexes db ent sign))

(defun st-rebuild-derived (db)
  "Recompute every derived structure of DB from its records."
  (clrhash (stdb-indexes db)) (clrhash (stdb-uniques db)) (clrhash (stdb-refs db))
  (st-sync-indexes db)
  (maphash (lambda (id ent) (declare (ignore id)) (st-derive-entity db ent 1)) (stdb-entities db)))

;;; ---- record-level primitives (with undo) --------------------------------------------------------------------------------------------

(defun st-put-attr-raw (db ent attr new)
  (st-with-db (db)
    (let ((old (st-rec-get ent attr)))
      (st-derive-mindexes db ent -1 (st-attr-name attr))
      (st-derive-attr db ent attr old -1)
      (st-rec-put ent attr new)
      (st-derive-attr db ent attr new 1)
      (st-derive-mindexes db ent 1 (st-attr-name attr))
      old)))

(defun st-put-attr (txn db ent attr new)
  "Store NEW as the stored value of ATTR in ENT, recording undo information and the dirty record."
  (let ((old (st-put-attr-raw db ent attr new)))
    (st-push-undo txn (lambda () (st-put-attr-raw db ent attr old)))
    (st-mark-dirty txn db (stent-id ent))
    old))

(defun st-create-record-raw (db id type vals)
  (st-with-db (db)
    (let ((ent (st-install-record db id type vals)))
      (st-derive-entity db ent 1)
      ent)))

(defun st-delete-record-raw (db ent)
  (st-with-db (db)
    (st-derive-entity db ent -1)
    (st-remove-record db (stent-id ent))))

(defun st-create-record (txn db type vals)
  "Create a record of TYPE with the stored VALS (an alist); returns the record."
  (let* ((id (st-with-db (db) (prog1 (stdb-next-id db) (setf (stdb-next-id db) (+ (stdb-next-id db) 1)))))
         (ent (st-create-record-raw db id type vals)))
    (st-push-undo txn (lambda () (st-delete-record-raw db ent)))
    (st-mark-dirty txn db id)
    ent))

(defun st-delete-record (txn db ent)
  (st-delete-record-raw db ent)
  (st-push-undo txn (lambda () (st-with-db (db)
                                 (st-install-record db (stent-id ent) (stent-type ent) (stent-vals ent))
                                 (st-derive-entity db ent 1))))
  (st-mark-dirty txn db (stent-id ent)))

(defun st-extent-ids (db type)
  "The ids of every entity of TYPE or a subtype, ascending."
  (let ((ids nil))
    (st-with-db (db)
      (dolist (n (st-descendants (stdb-schema db) type))
        (let ((ext (gethash n (stdb-extents db))))
          (when ext (maphash (lambda (id v) (declare (ignore v)) (push id ids)) ext)))))
    (sort ids #'<)))

;;; ---- index lookup ------------------------------------------------------------------------------------------------------------------

(defun st-index-ids (idx lo-pred hi-pred &optional reverse)
  "Entity ids of the entries of IDX from LO-PRED to HI-PRED (see ST-ORD-SCAN); duplicates removed, order kept."
  (let ((ids nil) (seen (make-hash-table :test 'eql)))
    (st-ord-scan (stindex-ord idx) lo-pred hi-pred
                 (lambda (e) (unless (gethash (cdr e) seen) (setf (gethash (cdr e) seen) t) (push (cdr e) ids)))
                 reverse)
    (nreverse ids)))

(defun st-index-prefix-preds (idx prefix lo lo-incl hi hi-incl)
  "Predicates selecting the entries whose key starts with the stored values PREFIX and whose next component lies between LO and
HI (each :NONE for unbounded; inclusive when the -INCL flag is true)."
  (let* ((n (length prefix))
         (lo-key (if (eq lo :none) nil (append prefix (list lo))))
         (hi-key (if (eq hi :none) nil (append prefix (list hi))))
         (lo-pred
           (cond (lo-key (let ((k (length lo-key)))
                           (lambda (e) (let ((c (st-idx-compare-keys idx (car e) lo-key k))) (if lo-incl (>= c 0) (> c 0))))))
                 (prefix (lambda (e) (>= (st-idx-compare-keys idx (car e) prefix n) 0)))
                 (t nil)))
         (hi-pred
           (cond (hi-key (let ((k (length hi-key)))
                           (lambda (e) (let ((c (st-idx-compare-keys idx (car e) hi-key k))) (if hi-incl (> c 0) (>= c 0))))))
                 (prefix (lambda (e) (> (st-idx-compare-keys idx (car e) prefix n) 0)))
                 (t nil))))
    (values lo-pred hi-pred)))
