;;;; 30-st-txn.lisp -- Statice: transactions and concurrency control.
;;;;
;;;; Transactions are atomic, isolated and durable.  Isolation is strict two-phase locking: a transaction takes shared or exclusive
;;;; locks on entity records, on type extents (so creating or deleting entities conflicts with iterating over them), on indexed
;;;; attributes and on unique keys, and releases them all when it commits or aborts.  Changes are made in place with an undo
;;;; list, so an abort restores the database exactly; commit appends the changed records to the database log.
;;;;
;;;; Deadlocks are found when a transaction is about to wait (a search of the waits-for graph) and the YOUNGEST transaction in the
;;;; cycle is the victim: it is aborted and restarted by WITH-TRANSACTION, up to DBFS:*TRANSACTION-RETRY-LIMIT* times.
;;;; *RESTART-TESTING* makes every operation of the first attempts restart, to expose side effects inside transactions.

(in-package :cl)

(defvar *st-db* nil "The current database.")
(defvar *st-lock-mutex* (make-lock "Statice lock tables"))
(defvar *st-txn-counter* 0)
(defvar *st-in-foreach* 0 "Iteration number inside a FOR-EACH body (0 outside).")

(defstruct (stlock (:copier nil)) (readers nil) (writer nil))

;;; ---- the current database -------------------------------------------------------------------------------------------------------------

(defun st-current-db ()
  (or *st-db* (st-error "NO-CURRENT-DATABASE" "There is no current database: use WITH-DATABASE or WITH-CURRENT-DATABASE")))

(defun st-check-db-usable (db)
  (case (stdb-state db)
    (:open t)
    (:terminated (st-error "DATABASE-TERMINATED" "The database ~A has been terminated" (stdb-pathname db)))
    (:deleted (st-error-with "DATABASE-DELETED" (list :pathname (stdb-pathname db)) "The database ~A has been deleted" (stdb-pathname db)))))

(defmacro st-with-current-db ((db) &body body)
  `(let ((*st-db* ,db)) (st-check-db-usable *st-db*) ,@body))

(defmacro st-with-database ((var pathname) &body body)
  `(let ((,var (st-open-database ,pathname)))
     (st-with-current-db (,var) ,@body)))

;;; ---- locks ------------------------------------------------------------------------------------------------------------------------------

(defun st-grantable-p (lk txn mode)
  (if (eq mode :s)
      (or (null (stlock-writer lk)) (eq (stlock-writer lk) txn))
      (and (or (null (stlock-writer lk)) (eq (stlock-writer lk) txn))
           (every (lambda (r) (eq r txn)) (stlock-readers lk)))))

(defun st-grant (lk txn mode)
  (if (eq mode :s)
      (unless (or (eq (stlock-writer lk) txn) (member txn (stlock-readers lk)))
        (push txn (stlock-readers lk)))
      (setf (stlock-readers lk) (remove txn (stlock-readers lk)) (stlock-writer lk) txn)))

(defun st-lock-holders (lk)
  (let ((h (copy-list (stlock-readers lk))))
    (when (stlock-writer lk) (pushnew (stlock-writer lk) h))
    h))

(defun st-find-deadlock-victim (start)
  "If START (about to wait) closes a cycle in the waits-for graph, the youngest transaction of the cycle, else NIL.
Called with the lock-table mutex held."
  (let ((visited nil))
    (labels ((dfs (txn path)
               (let ((lk (sttxn-waiting txn)))
                 (when lk
                   (dolist (h (st-lock-holders lk))
                     (unless (eq h txn)
                       (cond ((eq h start)
                              (return-from st-find-deadlock-victim
                                (let ((v start)) (dolist (p path) (when (> (sttxn-id p) (sttxn-id v)) (setq v p))) v)))
                             ((not (member h visited))
                              (push h visited)
                              (dfs h (cons h path))))))))))
      (dfs start (list start))
      nil)))

(defun st-throw-abort (class fmt &rest args)
  "Abort the current transaction with a condition of CLASS (a DBFS condition name): thrown to the nearest WITH-TRANSACTION."
  (throw '%st-abort (make-condition (st-class-symbol class) :message (apply #'format nil fmt args))))

(defun st-lock (txn db resource mode)
  "Acquire a lock on RESOURCE for TXN in MODE (:S or :X), waiting if necessary.  A deadlock victim aborts and restarts."
  (let* ((key (cons (stdb-pathname db) resource)) (held (gethash key (sttxn-held txn))))
    (when (and held (or (eq (third held) :x) (eq mode :s)))
      (return-from st-lock t))
    (loop
      (when (sttxn-doomed txn) (setf (sttxn-waiting txn) nil) (st-throw-abort "TRANSACTION-DEADLOCK" "Deadlock: this transaction was chosen as the victim"))
      (let ((lk nil) (granted nil))
        (with-lock-held (*st-lock-mutex*)
          (setq lk (or (gethash resource (stdb-locks db)) (setf (gethash resource (stdb-locks db)) (make-stlock))))
          (cond ((st-grantable-p lk txn mode)
                 (st-grant lk txn mode)
                 (setf (gethash key (sttxn-held txn)) (list db resource (if (eq mode :x) :x (or (and held (third held)) :s))))
                 (setf (sttxn-waiting txn) nil)
                 (setq granted t))
                (t (setf (sttxn-waiting txn) lk)
                   (let ((victim (st-find-deadlock-victim txn)))
                     (when victim
                       (if (eq victim txn)
                           (progn (setf (sttxn-waiting txn) nil) (setf (sttxn-doomed txn) t))
                           (setf (sttxn-doomed victim) t)))))))
        (when granted (return t))
        (unless (sttxn-doomed txn)
          (let ((lk lk))
            (process-wait "Statice lock" (lambda () (or (sttxn-doomed txn) (st-grantable-p lk txn mode))))))))))

(defun st-release-all (txn)
  (with-lock-held (*st-lock-mutex*)
    (maphash (lambda (key v)
               (declare (ignore key))
               (let* ((db (first v)) (lk (gethash (second v) (stdb-locks db))))
                 (when lk
                   (setf (stlock-readers lk) (remove txn (stlock-readers lk)))
                   (when (eq (stlock-writer lk) txn) (setf (stlock-writer lk) nil))
                   (when (and (null (stlock-readers lk)) (null (stlock-writer lk))) (remhash (second v) (stdb-locks db))))))
             (sttxn-held txn))
    (clrhash (sttxn-held txn))
    (setf (sttxn-waiting txn) nil)))

;;; ---- beginning, using, ending ----------------------------------------------------------------------------------------------------------

(defun st-begin-transaction (restart-count)
  (let ((txn (make-sttxn :restart-count restart-count)))
    (with-lock-held (*st-lock-mutex*) (setf (sttxn-id txn) (setq *st-txn-counter* (+ *st-txn-counter* 1))))
    txn))

(defun st-txn-touch (txn db)
  (unless (member db (sttxn-dbs txn))
    (st-with-db (db)
      (st-check-db-usable db)
      (setf (stdb-active db) (+ (stdb-active db) 1)))
    (push db (sttxn-dbs txn))))

(defun st-restart-test (txn at-commit)
  "Restart testing: attempt N of a transaction aborts at its Nth Statice operation (commit counts as one)."
  (let ((mode (st-restart-testing)))
    (when mode
      (let ((skip (and (not at-commit) (> *st-in-foreach* 0)
                       (cond ((eq mode :all) nil)
                             ((eq mode :some) (> *st-in-foreach* 1))
                             (t t)))))
        (unless skip
          (setf (sttxn-ops txn) (+ (sttxn-ops txn) 1))
          (when (= (sttxn-ops txn) (+ (sttxn-restart-count txn) 1))
            (st-throw-abort "RESTART-TEST-ABORT" "Restart testing: aborting the transaction at operation ~D" (sttxn-ops txn))))))))

(defun st-require-txn (db)
  "The current transaction, ready for an operation on DB; signals the right error when there is none."
  (let ((txn *st-txn*))
    (unless txn (st-error "NOT-INSIDE-TRANSACTION" "Statice operations must be done inside WITH-TRANSACTION"))
    (unless (eq (sttxn-state txn) :active)
      (st-error "NOT-INSIDE-TRANSACTION" "The transaction has been aborted"))
    (when (sttxn-doomed txn) (st-throw-abort "TRANSACTION-DEADLOCK" "Deadlock: this transaction was chosen as the victim"))
    (st-txn-touch txn db)
    (st-restart-test txn nil)
    txn))

(defun st-build-log-ops (txn db)
  (let ((cell (assoc db (sttxn-dirty txn))) (ops nil))
    (when cell
      (let ((ids nil))
        (maphash (lambda (id v) (declare (ignore v)) (push id ids)) (cdr cell))
        (dolist (id (sort ids #'<))
          (let ((ent (gethash id (stdb-entities db))))
            (push (if ent (st-record-form ent) (list :del id)) ops)))
        (push (list :next-id (stdb-next-id db)) ops)))
    (when (member db (sttxn-schema-dirty txn))
      (push (list :schema (st-disk-enc (st-schema-desc (stdb-schema db)))) ops))
    (nreverse ops)))

(defun st-end-bookkeeping (txn)
  (dolist (db (sttxn-dbs txn))
    (st-with-db (db) (setf (stdb-active db) (max 0 (- (stdb-active db) 1)))))
  (setf (sttxn-dbs txn) nil))

(defun st-commit (txn)
  "Make TXN's changes durable and release its locks."
  (st-restart-test txn t)
  (let ((checkpoint-dbs nil))
    (dolist (db (sttxn-dbs txn))
      (st-check-db-usable db)
      (let ((ops (st-build-log-ops txn db)))
        (when ops
          (st-append-commit db ops)
          (push db checkpoint-dbs))))
    (setf (sttxn-state txn) :committed)
    (dolist (h (sttxn-created txn)) (st-mark-handle-state h :live))
    (st-end-bookkeeping txn)
    (st-release-all txn)
    (dolist (db checkpoint-dbs)
      (st-with-db (db)
        (when (and (= (stdb-active db) 0) (eq (stdb-state db) :open) (>= (stdb-log-count db) *st-snapshot-interval*))
          (st-checkpoint db))))
    t))

(defun st-abort (txn)
  "Undo everything TXN did and release its locks.  Safe to call twice."
  (unless (member (sttxn-state txn) '(:committed :aborted))
    (setf (sttxn-state txn) :aborted)
    (dolist (fn (sttxn-undo txn)) (ignore-errors (funcall fn)))
    (setf (sttxn-undo txn) nil)
    (dolist (h (sttxn-created txn)) (st-mark-handle-state h :aborted))
    (st-end-bookkeeping txn)
    (st-release-all txn))
  nil)

(defun st-run-nested (fn)
  "A WITH-TRANSACTION inside a transaction: the body just runs; leaving it abnormally aborts the whole transaction."
  (let ((ok nil))
    (unwind-protect (multiple-value-prog1 (funcall fn) (setq ok t))
      (unless ok (when *st-txn* (st-abort *st-txn*))))))

(defun st-run-transaction (fn retry-class)
  "Run FN as a transaction, restarting it when it aborts with a condition of RETRY-CLASS (a condition name or NIL)."
  (if *st-txn*
      (st-run-nested fn)
      (let ((attempt 0))
        (block run
          (loop
            (let* ((txn (st-begin-transaction attempt))
                   (cnd (catch '%st-abort
                          (unwind-protect
                               (let ((vals (multiple-value-list (let ((*st-txn* txn) (*st-in-foreach* 0)) (funcall fn)))))
                                 (let ((*st-txn* txn)) (st-commit txn))
                                 (return-from run (values-list vals)))
                            (unless (member (sttxn-state txn) '(:committed :aborted)) (st-abort txn))))))
              (st-abort txn)
              (setq attempt (+ attempt 1))
              (let ((limit (if (st-restart-testing) 100000 (st-retry-limit))))
                (cond ((and retry-class (typep cnd retry-class) (<= attempt limit))
                       (when (typep cnd (st-class-symbol "TRANSACTION-DEADLOCK")) (sleep 0.002)))
                      ((and retry-class (typep cnd retry-class))
                       (st-error-with "TRANSACTION-RETRY-LIMIT-EXCEEDED" nil
                                      "The transaction was restarted ~D times and still has not finished" (- attempt 1)))
                      (t (error cnd))))))))))

(defmacro st-with-transaction ((&key (automatic-retry nil retry-p)) &body body)
  "Run BODY as a transaction: atomic, isolated and durable.  :AUTOMATIC-RETRY names the abort conditions that restart it."
  `(st-run-transaction (lambda () ,@body)
                       ,(if retry-p automatic-retry `',(find-symbol "RESTARTABLE-TRANSACTION-ABORT" *st-dbfs*))))
