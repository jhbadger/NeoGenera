;;;; 20-st-db.lisp -- Statice: databases, Statice file systems and pathnames, and persistence.
;;;;
;;;; A database lives in memory as entity records, extents, indexes and lock tables, and on disk as a SNAPSHOT file plus a LOG:
;;;;
;;;;   <fs-root>/<dir>/.../<name>.sdb    snapshot: schema, every record, an end marker; replaced atomically by rename
;;;;   <fs-root>/<dir>/.../<name>.slog   log: one (:COMMIT seq ops) form per committed transaction, appended and flushed
;;;;
;;;; A transaction is durable once its commit form is complete in the log.  Recovery loads the snapshot, replays the commit forms
;;;; whose sequence number is newer than the snapshot's, and discards a torn final form.  The log is folded into a new snapshot
;;;; (a checkpoint) when it grows, when the database is terminated, and after schema changes.
;;;;
;;;; A Statice FILE SYSTEM is a name that maps to a host directory; database pathnames look like beet:>finance>bank.

(in-package :cl)

;;; ---- structures -------------------------------------------------------------------------------------------------------------------------

(defstruct (stent (:copier nil)) id type (vals nil))

(defstruct (stindex (:copier nil))
  kind          ; :inverse or :multiple
  owner         ; entity type name that owns the attribute(s)
  attrs         ; attribute names
  exact         ; true for exact (case-sensitive) string comparison
  ord           ; the ST-ORD of (key . id) entries
  ptypes)       ; one PTYPE per attribute

(defstruct (stdb (:copier nil))
  pathname fs dirs name file log-file
  uid schema
  (entities (make-hash-table :test 'eql))
  (extents (make-hash-table :test 'eq))
  (next-id 1)
  (handles (make-hash-table :test 'eql))
  (indexes (make-hash-table :test 'equal))
  (uniques (make-hash-table :test 'equal))
  (refs (make-hash-table :test 'eql))
  (locks (make-hash-table :test 'equal))
  (mutex (make-lock "Statice database"))
  (seq 0) (log-count 0) (log-bytes 0) (active 0) (log-size nil)
  (state :open)
  (log-stream nil)
  (notes nil))

(defmethod print-object ((db stdb) stream)
  (format stream "#<Statice-Database ~A~A>" (stdb-pathname db) (if (eq (stdb-state db) :open) "" (format nil " ~(~A~)" (stdb-state db)))))

(defmacro st-with-db ((db) &body body)
  "Run BODY holding the structure mutex of DB (short critical sections only: never wait for a Statice lock inside)."
  `(with-lock-held ((stdb-mutex ,db)) ,@body))

(defvar *st-open-databases* (make-hash-table :test 'equal) "Canonical pathname string -> open STDB.")
(defvar *st-snapshot-interval* 400 "Checkpoint after this many committed transactions in the log.")

;;; ---- file systems and pathnames -------------------------------------------------------------------------------------------------------

(defvar *st-registry-path* nil "File holding the registry of Statice file systems; NIL means the default under the home directory.")
(defvar *st-file-systems* nil "Alist (name . host-directory) of Statice file systems, or :UNLOADED.")

(defun st-home-dir ()
  (let ((nh (getenv "NEOGENERA_HOME")) (home (getenv "HOME")))
    (cond ((and nh (> (length nh) 0)) (concatenate 'string (string-right-trim "/" nh) "/"))
          ((and home (> (length home) 0)) (concatenate 'string (string-right-trim "/" home) "/.neogenera/"))
          (t nil))))

(defun st-registry-file ()
  (or *st-registry-path*
      (let ((h (st-home-dir))) (and h (concatenate 'string h "statice-file-systems.lisp")))))

(defun st-load-registry ()
  (let ((path (st-registry-file)) (result nil))
    (when (and path (probe-file path))
      (with-open-file (s path)
        (let ((*package* (find-package "COMMON-LISP-USER")) (*read-eval* nil))
          (setq result (ignore-errors (read s nil nil))))))
    (setq *st-file-systems* result)))

(defvar *st-transient-file-systems* nil "Names of file systems made with :SAVE NIL: they are not written to the registry file.")

(defun st-save-registry ()
  (let ((path (st-registry-file)))
    (when path
      (ensure-directories-exist path)
      (with-open-file (s path :direction :output :if-exists :supersede)
        (let ((*package* (find-package "COMMON-LISP-USER")))
          (prin1 (remove-if (lambda (e) (member (car e) *st-transient-file-systems* :test #'string=)) *st-file-systems*) s)
          (terpri s))))))

(defun st-file-systems ()
  (when (eq *st-file-systems* :unloaded) (st-load-registry))
  (when (and (null *st-file-systems*) (st-registry-file)) (st-load-registry))
  *st-file-systems*)

(defun st-fs-root (name)
  (let ((e (assoc (string-downcase name) (st-file-systems) :test #'string=)))
    (unless e
      (st-error "FUNCTION-ERROR" "There is no Statice file system named ~A (create one with CREATE-STATICE-FILE-SYSTEM)" name))
    (cdr e)))

(defun st-create-file-system (name &key directory (save t))
  "Create the Statice file system NAME in the host DIRECTORY (default under the home directory) and register it.
With :SAVE NIL it is known only to this Lisp world; otherwise it is written to the registry file."
  (let* ((n (string-downcase (string name)))
         (dir (or directory (let ((h (st-home-dir))) (and h (concatenate 'string h "statice/" n "/"))))))
    (unless dir (st-error "FUNCTION-ERROR" "No place for a Statice file system: give :DIRECTORY, or set HOME or NEOGENERA_HOME"))
    (when (assoc n (st-file-systems) :test #'string=)
      (st-error-with "FILE-ALREADY-EXISTS" nil "The Statice file system ~A already exists" n))
    (let ((dir (concatenate 'string (string-right-trim "/" dir) "/")))
      (ensure-directories-exist dir)
      (setq *st-file-systems* (append (st-file-systems) (list (cons n dir))))
      (if save
          (setq *st-transient-file-systems* (remove n *st-transient-file-systems* :test #'string=))
          (pushnew n *st-transient-file-systems* :test #'string=))
      (when save (st-save-registry))
      n)))

(defun st-delete-file-system (name)
  (let ((n (string-downcase (string name))))
    (st-fs-root n)
    (maphash (lambda (k db) (when (string= (stdb-fs db) n) (st-terminate-database k))) (st-copy-hash *st-open-databases*))
    (setq *st-file-systems* (remove n (st-file-systems) :key #'car :test #'string=))
    (unless (member n *st-transient-file-systems* :test #'string=) (st-save-registry))
    (setq *st-transient-file-systems* (remove n *st-transient-file-systems* :test #'string=))
    n))

(defun st-copy-hash (h) (let ((c (make-hash-table :test 'equal))) (maphash (lambda (k v) (setf (gethash k c) v)) h) c))

(defun st-split-string (s ch)
  (let ((parts nil) (start 0) (n (length s)))
    (dotimes (i n)
      (when (char= (char s i) ch) (push (subseq s start i) parts) (setq start (+ i 1))))
    (push (subseq s start n) parts)
    (nreverse parts)))

(defun st-parse-db-path (path)
  "(values fs dirs name canonical) for a database pathname such as \"beet:>finance>bank\" (a string or a pathname).
NAME is NIL for a directory pathname.  Components are folded to lower case."
  (let* ((s (string-downcase (cond ((stringp path) path) (t (namestring path)))))
         (colon (position #\: s)))
    (unless colon (st-error "FUNCTION-ERROR" "Not a Statice database pathname (no file system name): ~A" s))
    (let* ((fs (subseq s 0 colon))
           (rest (subseq s (+ colon 1)))
           (parts (st-split-string (string-left-trim ">" rest) #\>))
           (name (let ((l (car (last parts)))) (if (string= l "") nil l)))
           (dirs (remove "" (if name (butlast parts) parts) :test #'string=)))
      (values fs dirs name
              (format nil "~A:>~{~A>~}~@[~A~]" fs dirs name)))))

(defun st-host-dir (fs dirs)
  (format nil "~A~{~A/~}" (st-fs-root fs) dirs))

(defun st-db-files (fs dirs name)
  "(values snapshot-file log-file) on the host for a database."
  (let ((base (concatenate 'string (st-host-dir fs dirs) name)))
    (values (concatenate 'string base ".sdb") (concatenate 'string base ".slog"))))

(defun st-create-directory (path)
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path path)
    (declare (ignore canon))
    (ensure-directories-exist (st-host-dir fs (if name (append dirs (list name)) dirs)))
    t))

(defun st-list-directory (path)
  "Names (strings) in the Statice directory PATH: databases by name, subdirectories with a trailing >."
  (multiple-value-bind (fs dirs name) (st-parse-db-path path)
    (let* ((host (st-host-dir fs (if name (append dirs (list name)) dirs))) (out nil))
      (dolist (f (ignore-errors (directory (concatenate 'string host "*"))))
        (let* ((n (file-namestring f)) (len (length n)))
          (when (and (> len 4) (string= (subseq n (- len 4)) ".sdb")) (push (subseq n 0 (- len 4)) out))))
      (dolist (d (ignore-errors (directory (concatenate 'string host "*/"))))
        (let ((ns (namestring d)))
          (when (and (> (length ns) (length host)) (string= (subseq ns 0 (length host)) host)
                     (char= (char ns (- (length ns) 1)) #\/))
            (let ((rel (subseq ns (length host))))
              (when (= (count #\/ rel) 1) (push (concatenate 'string (subseq rel 0 (- (length rel) 1)) ">") out))))))
      (sort out #'string<))))

;;; ---- encoding stored values for the disk -------------------------------------------------------------------------------------------------

(defun st-disk-enc (v)
  (cond ((eq v *st-null*) :null)
        ((null v) nil)
        ((eq v t) t)
        ((symbolp v) (list :s (let ((p (symbol-package v))) (and p (package-name p))) (symbol-name v)))
        ((st-ref-p v) (list :e (st-ref-id v)))
        ((consp v)
         (let ((items nil) (x v))
           (loop (cond ((consp x) (push (st-disk-enc (car x)) items) (setq x (cdr x)))
                       (t (return))))
           (if (null x)
               (cons :l (nreverse items))
               (list :d (cons :l (nreverse items)) (st-disk-enc x)))))
        ((and (vectorp v) (not (stringp v))) (cons :v (map 'list #'st-disk-enc v)))
        (t v)))

(defun st-disk-symbol (pkg name db)
  (cond ((null pkg) (make-symbol name))
        (t (let ((p (find-package pkg)))
             (unless p
               (setq p (make-package pkg :use nil))
               (when db (push (format nil "Created package ~A for symbols stored in the database" pkg) (stdb-notes db))))
             (intern name p)))))

(defun st-disk-dec (v db)
  (cond ((eq v :null) *st-null*)
        ((atom v) v)
        ((eq (car v) :s) (st-disk-symbol (second v) (third v) db))
        ((eq (car v) :e) (st-make-ref (second v)))
        ((eq (car v) :l) (mapcar (lambda (x) (st-disk-dec x db)) (cdr v)))
        ((eq (car v) :d) (let ((items (mapcar (lambda (x) (st-disk-dec x db)) (cdr (second v)))))
                           (let ((tail (st-disk-dec (third v) db)))
                             (if items (let ((c (copy-list items))) (setf (cdr (last c)) tail) c) tail))))
        ((eq (car v) :v) (map 'simple-vector (lambda (x) (st-disk-dec x db)) (cdr v)))
        (t v)))

;;; Stored record values of entity-typed attributes are integers, which the generic encoder leaves alone.

(defun st-attr-desc (a)
  (list :name (st-attr-name a) :owner (st-attr-owner a) :type-spec (st-attr-type-spec a) :set-p (st-attr-set-p a)
        :unique (st-attr-unique a) :no-nulls (st-attr-no-nulls a) :read-only (st-attr-read-only a) :cached (st-attr-cached a)
        :has-initform (st-attr-has-initform a) :reader (st-attr-reader a) :writer (st-attr-writer a)
        :inverse (st-attr-inverse a) :inverse-exact (st-attr-inverse-exact a) :inverse-cached (st-attr-inverse-cached a)
        :index (st-attr-index a) :index-size (st-attr-index-size a) :inverse-index (st-attr-inverse-index a)
        :inverse-index-exact (st-attr-inverse-index-exact a) :inverse-index-size (st-attr-inverse-index-size a)
        :area (st-attr-area a) :attribute-set (st-attr-attribute-set a) :cluster (st-attr-cluster a)))

(defun st-schema-desc (schema)
  (list :name (st-schema-name schema)
        :types (mapcar (lambda (et)
                         (list :name (st-etype-name et) :parents (st-etype-parents et) :flavors (st-etype-flavors et)
                               :conc-name (st-etype-conc-name et) :constructor (st-etype-constructor et) :area (st-etype-area et)
                               :type-set (st-etype-type-set et) :own-cluster (st-etype-own-cluster et)
                               :documentation (st-etype-documentation et)
                               :attrs (mapcar #'st-attr-desc (st-etype-attrs et))
                               :mindexes (mapcar (lambda (m) (list (st-mindex-attrs m) (st-mindex-unique m) (st-mindex-exact m)))
                                                 (st-etype-mindexes et))))
                       (st-schema-types schema))))

(defun st-desc-attr (d)
  (let ((a (make-st-attr)))
    (loop for (k v) on d by #'cddr
          do (setf (slot-value a (intern (symbol-name k) "COMMON-LISP")) v))
    (setf (st-attr-ptype a) (st-parse-type-entity (st-attr-type-spec a)))
    a))

(defun st-desc-schema (desc)
  (let ((s (make-st-schema :name (getf desc :name) :real-p t)) (types nil))
    (dolist (td (getf desc :types))
      (let ((et (make-st-etype :name (getf td :name) :parents (getf td :parents) :flavors (getf td :flavors)
                               :conc-name (getf td :conc-name) :constructor (getf td :constructor) :area (getf td :area)
                               :type-set (getf td :type-set) :own-cluster (getf td :own-cluster)
                               :documentation (getf td :documentation)
                               :attrs (mapcar #'st-desc-attr (getf td :attrs))
                               :mindexes (mapcar (lambda (m) (make-st-mindex :attrs (first m) :unique (second m) :exact (third m)))
                                                 (getf td :mindexes)))))
        (setf (gethash (st-etype-name et) (st-schema-table s)) et)
        (push et types)))
    (setf (st-schema-types s) (nreverse types))
    s))

(defun st-attach-template (schema)
  "Copy the run-time-only parts (initform closures) of the template attributes into the real SCHEMA."
  (dolist (et (st-schema-types schema))
    (let ((tmpl (st-template-etype (st-etype-name et))))
      (when tmpl
        (dolist (a (st-etype-attrs et))
          (let ((ta (find (st-attr-name a) (st-etype-attrs tmpl) :key #'st-attr-name)))
            (when ta (setf (st-attr-initform a) (st-attr-initform ta) (st-attr-has-initform a) (st-attr-has-initform ta))))))))
  schema)

;;; ---- writing and reading files ---------------------------------------------------------------------------------------------------------

(defun st-prin1 (form stream)
  (let ((*package* (find-package "COMMON-LISP-USER")) (*print-pretty* nil) (*print-circle* nil) (*print-readably* nil)
        (*print-base* 10) (*print-radix* nil) (*print-escape* t) (*print-length* nil) (*print-level* nil))
    (prin1 form stream)
    (terpri stream)))

(defun st-read-forms (path fn)
  "Call FN on each complete form of the file PATH.  True if the file ended cleanly, NIL if it ends in a torn form."
  (when (probe-file path)
    (with-open-file (s path)
      (let ((*package* (find-package "COMMON-LISP-USER")) (*read-eval* nil))
        (loop
          (let ((form (handler-case (read s nil :st-eof) (error () :st-torn))))
            (cond ((eq form :st-eof) (return t))
                  ((eq form :st-torn) (return nil))
                  (t (funcall fn form)))))))))

(defun st-extant-entities (db)
  (let ((ids nil)) (maphash (lambda (id e) (declare (ignore e)) (push id ids)) (stdb-entities db)) (sort ids #'<)))

(defun st-record-form (ent)
  (list :rec (stent-id ent) (st-disk-enc (stent-type ent))
        (mapcar (lambda (p) (cons (st-disk-enc (car p)) (st-disk-enc (cdr p)))) (stent-vals ent))))

(defun st-save-snapshot (db)
  "Write the committed state of DB to its snapshot file atomically (temporary file, then rename)."
  (let* ((file (stdb-file db)) (tmp (concatenate 'string file ".tmp")) (old (concatenate 'string file ".old")) (count 0))
    (ensure-directories-exist file)
    (with-open-file (s tmp :direction :output :if-exists :supersede)
      (st-prin1 (list :statice-snapshot 1 (stdb-uid db) (stdb-seq db) (stdb-next-id db)
                      (st-disk-enc (st-schema-desc (stdb-schema db))))
                s)
      (dolist (id (st-extant-entities db))
        (st-prin1 (st-record-form (gethash id (stdb-entities db))) s)
        (setq count (+ count 1)))
      (st-prin1 (list :end count) s)
      (finish-output s))
    (when (probe-file old) (delete-file old))
    (when (probe-file file) (rename-file file old))
    (rename-file tmp file)
    (when (probe-file old) (delete-file old))
    count))

(defun st-install-record (db id type alist)
  "Put the record ID of TYPE with the already decoded ALIST into DB (no derived structures)."
  (let ((ent (gethash id (stdb-entities db))))
    (if ent
        (setf (stent-vals ent) alist)
        (progn (setq ent (make-stent :id id :type type :vals alist))
               (setf (gethash id (stdb-entities db)) ent)
               (let ((ext (or (gethash type (stdb-extents db)) (setf (gethash type (stdb-extents db)) (make-hash-table :test 'eql)))))
                 (setf (gethash id ext) t))))
    (when (>= id (stdb-next-id db)) (setf (stdb-next-id db) (+ id 1)))
    ent))

(defun st-remove-record (db id)
  (let ((ent (gethash id (stdb-entities db))))
    (when ent
      (let ((ext (gethash (stent-type ent) (stdb-extents db)))) (when ext (remhash id ext)))
      (remhash id (stdb-entities db)))))

(defun st-decode-record-vals (alist db)
  (mapcar (lambda (p) (cons (st-disk-dec (car p) db) (st-disk-dec (cdr p) db))) alist))

(defun st-load-snapshot (db)
  "Load the snapshot into DB; false if there is no valid snapshot."
  (let ((file (stdb-file db)) (ok nil) (header nil) (n 0))
    (let ((old (concatenate 'string file ".old")))
      (when (and (not (probe-file file)) (probe-file old)) (rename-file old file)))
    (unless (probe-file file) (return-from st-load-snapshot nil))
    (st-read-forms file
                   (lambda (form)
                     (case (car form)
                       (:statice-snapshot
                        (setq header form)
                        (setf (stdb-uid db) (third form) (stdb-seq db) (fourth form) (stdb-next-id db) (fifth form))
                        (setf (stdb-schema db) (st-attach-template (st-desc-schema (st-disk-dec (sixth form) db)))))
                       (:rec (st-install-record db (second form) (st-disk-dec (third form) db) (st-decode-record-vals (fourth form) db))
                        (setq n (+ n 1)))
                       (:end (setq ok (= (second form) n))))))
    (and header ok)))

(defun st-apply-log-op (db op)
  (case (car op)
    (:rec (st-install-record db (second op) (st-disk-dec (third op) db) (st-decode-record-vals (fourth op) db)))
    (:del (st-remove-record db (second op)))
    (:schema (setf (stdb-schema db) (st-attach-template (st-desc-schema (st-disk-dec (second op) db)))))
    (:next-id (when (> (second op) (stdb-next-id db)) (setf (stdb-next-id db) (second op))))))

(defun st-replay-log (db)
  "Apply the commit forms of the log newer than the snapshot.  Returns true if the log was clean."
  (let ((snapshot-seq (stdb-seq db)) (last-seq (stdb-seq db)) (n 0))
    (let ((clean (st-read-forms (stdb-log-file db)
                                (lambda (form)
                                  (when (and (consp form) (eq (car form) :commit) (> (second form) snapshot-seq))
                                    (dolist (op (third form)) (st-apply-log-op db op))
                                    (setq last-seq (second form)))
                                  (setq n (+ n 1))))))
      (setf (stdb-seq db) last-seq (stdb-log-count db) n)
      (or clean (null (probe-file (stdb-log-file db)))))))

(defun st-open-log (db)
  "Make sure the log file exists.  The log is opened for appending only while a commit is written, so an open database holds
no file descriptor."
  (with-open-file (s (stdb-log-file db) :direction :output :if-exists :append :if-does-not-exist :create) (declare (ignorable s)) nil)
  t)

(defun st-close-log (db) (declare (ignore db)) nil)

(defun st-checkpoint (db)
  "Fold the log into a new snapshot.  Only valid when no transaction has uncommitted changes in DB."
  (st-close-log db)
  (st-save-snapshot db)
  (with-open-file (s (stdb-log-file db) :direction :output :if-exists :supersede) (declare (ignorable s)) nil)
  (setf (stdb-log-count db) 0 (stdb-log-bytes db) 0)
  (st-open-log db)
  (setf (stdb-log-size db) (st-log-file-size db))
  t)

(defun st-log-file-size (db)
  (let ((f (stdb-log-file db)))
    (if (probe-file f) (with-open-file (in f) (file-length in)) 0)))

(defvar *st-lock-stale-seconds* 60 "A commit lock file older than this is taken to be left by a crashed world.")

(defun st-lock-file-name (db) (concatenate 'string (stdb-file db) ".lock"))

(defun st-acquire-commit-lock (db)
  "Create the commit lock file exclusively (other Lisp worlds append to the same log under it)."
  (let ((name (st-lock-file-name db)) (tries 0))
    (loop
      (when (handler-case (progn (with-open-file (s name :direction :output :if-exists :error) (write-string "lock" s)) t)
              (error () nil))
        (return t))
      (let ((age (ignore-errors (- (get-universal-time) (file-write-date name)))))
        (when (and age (> age *st-lock-stale-seconds*)) (ignore-errors (delete-file name))))
      (setq tries (+ tries 1))
      (when (> tries 500) (st-error "FUNCTION-ERROR" "Cannot get the commit lock ~A: another Lisp world is committing to the database" name))
      (sleep 0.01))))

(defun st-release-commit-lock (db) (ignore-errors (delete-file (st-lock-file-name db))))

(defun st-append-commit (db ops)
  "Append one commit form for OPS to the log and flush it; this is the durability point of a transaction.
Refuses if another Lisp world has appended to the log since this one last looked: sharing a database between worlds is not
supported, and silently interleaving commits would corrupt it."
  (let ((seq (+ (stdb-seq db) 1)))
    (st-acquire-commit-lock db)
    (unwind-protect
         (progn
           (when (and (stdb-log-size db) (/= (st-log-file-size db) (stdb-log-size db)))
             (st-error "FUNCTION-ERROR" "The log of database ~A was changed by another Lisp world: terminate the database and open it again"
                       (stdb-pathname db)))
           (with-open-file (stream (stdb-log-file db) :direction :output :if-exists :append :if-does-not-exist :create)
             (st-prin1 (list :commit seq ops) stream)
             (finish-output stream))
           (setf (stdb-seq db) seq (stdb-log-count db) (+ (stdb-log-count db) 1))
           (setf (stdb-log-size db) (st-log-file-size db) (stdb-log-bytes db) (stdb-log-size db))
           seq)
      (st-release-commit-lock db))))

;;; ---- making, opening, terminating, deleting ------------------------------------------------------------------------------------------

(defun st-new-uid () (format nil "~D-~D-~D" (get-universal-time) (get-internal-real-time) (random 1000000)))

(defun st-register-db (db) (setf (gethash (stdb-pathname db) *st-open-databases*) db))

(defun st-make-database (pathname schema-name &key databases (if-exists :error))
  "Create a new database in PATHNAME with a real schema copied from the template schema SCHEMA-NAME, and open it."
  (declare (ignore databases))
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path pathname)
    (unless name (st-error "FUNCTION-ERROR" "A database pathname needs a name: ~A" canon))
    (multiple-value-bind (file log) (st-db-files fs dirs name)
      (let ((existing (or (probe-file file) (gethash canon *st-open-databases*))))
        (when existing
          (if (eq if-exists :create)
              (progn (when (gethash canon *st-open-databases*) (st-terminate-database canon))
                     (when (probe-file file) (delete-file file))
                     (when (probe-file log) (delete-file log)))
              (st-error-with "FILE-ALREADY-EXISTS" nil "The database ~A already exists" canon))))
      (let ((db (make-stdb :pathname canon :fs fs :dirs dirs :name name :file file :log-file log :uid (st-new-uid)
                           :schema (st-build-real-schema schema-name))))
        (st-sync-indexes db)
        (ensure-directories-exist file)
        (st-save-snapshot db)
        (with-open-file (s log :direction :output :if-exists :supersede) (declare (ignorable s)) nil)
        (st-open-log db)
        (setf (stdb-log-size db) (st-log-file-size db))
        (st-register-db db)
        db))))

(defun st-open-database (pathname &optional ok-if-not-found)
  "Open the database PATHNAME unless it is already open; returns the database object."
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path pathname)
    (let ((open (gethash canon *st-open-databases*)))
      (cond
        ((and open (eq (stdb-state open) :open)) open)
        (t
         (unless name (st-error "FUNCTION-ERROR" "A database pathname needs a name: ~A" canon))
         (multiple-value-bind (file log) (st-db-files fs dirs name)
           (unless (or (probe-file file) (probe-file (concatenate 'string file ".old")))
             (if ok-if-not-found
                 (return-from st-open-database nil)
                 (st-error "FUNCTION-ERROR" "The database ~A does not exist" canon)))
           (let ((db (make-stdb :pathname canon :fs fs :dirs dirs :name name :file file :log-file log)))
             (unless (st-load-snapshot db)
               (st-error "FUNCTION-ERROR" "The snapshot of database ~A is damaged" canon))
             (let ((clean (st-replay-log db)))
               (let ((tn (st-schema-name (stdb-schema db))))
                 (unless (nth-value 1 (gethash tn *st-template-schemas*))
                   (st-error-with "SCHEMA-NOT-LOADED" (list :pathname canon :schema-description-name tn)
                                  "The database ~A has schema ~S, but no such template schema is loaded" canon tn)))
               (maphash (lambda (k other)
                          (when (and (not (string= k canon)) (eq (stdb-state other) :open) (equal (stdb-uid other) (stdb-uid db)))
                            (st-error "FUNCTION-ERROR" "The database ~A exists and has the same unique ID as the database in file ~A (terminate one first)" k canon)))
                        *st-open-databases*)
               (st-rebuild-derived db)
               (unless clean (st-save-snapshot db) (with-open-file (s log :direction :output :if-exists :supersede) (declare (ignorable s)) nil)
                       (setf (stdb-log-count db) 0))
               (st-open-log db)
               (setf (stdb-log-size db) (st-log-file-size db))
               (st-register-db db)
               db))))))))

(defun st-terminate-database (pathname)
  "Undo the effects of opening PATHNAME in this Lisp world; the stored database is unaffected."
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path pathname)
    (declare (ignore fs dirs name))
    (let ((db (gethash canon *st-open-databases*)))
      (when db
        (when (> (stdb-active db) 0)
          (st-error "FUNCTION-ERROR" "Database ~A has transactions in progress" canon))
        (when (> (stdb-log-count db) 0) (ignore-errors (st-checkpoint db)))
        (st-close-log db)
        (setf (stdb-state db) :terminated)
        (maphash (lambda (id h) (declare (ignore id)) (st-mark-handle-state h :terminated)) (stdb-handles db))
        (remhash canon *st-open-databases*))
      (and db t))))

(defun st-delete-database (pathname)
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path pathname)
    (multiple-value-bind (file log) (st-db-files fs dirs name)
      (let ((db (gethash canon *st-open-databases*)))
        (when db
          (st-close-log db)
          (setf (stdb-state db) :deleted)
          (remhash canon *st-open-databases*)))
      (let ((found nil))
        (dolist (f (list file log (concatenate 'string file ".old") (concatenate 'string file ".tmp")))
          (when (probe-file f) (delete-file f) (setq found t)))
        found))))

(defun st-rename-database (from to)
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path from)
    (multiple-value-bind (tfs tdirs tname tcanon) (st-parse-db-path to)
      (when (gethash canon *st-open-databases*) (st-terminate-database canon))
      (multiple-value-bind (file log) (st-db-files fs dirs name)
        (multiple-value-bind (tfile tlog) (st-db-files tfs tdirs tname)
          (when (probe-file tfile) (st-error-with "FILE-ALREADY-EXISTS" nil "~A already exists" tcanon))
          (ensure-directories-exist tfile)
          (rename-file file tfile)
          (when (probe-file log) (rename-file log tlog))
          tcanon)))))

(defun st-copy-file (from to)
  (with-open-file (in from)
    (with-open-file (out to :direction :output :if-exists :supersede)
      (loop (let ((line (read-line in nil nil)))
              (unless line (return))
              (write-line line out))))))

(defun st-copy-database (from to)
  "Copy the database FROM to TO.  The copy has the same unique ID, so both cannot be open in one Lisp world at once."
  (multiple-value-bind (fs dirs name canon) (st-parse-db-path from)
    (multiple-value-bind (tfs tdirs tname tcanon) (st-parse-db-path to)
      (let ((db (gethash canon *st-open-databases*)))
        (when db
          (when (> (stdb-active db) 0) (st-error "FUNCTION-ERROR" "Database ~A has transactions in progress" canon))
          (st-checkpoint db)))
      (multiple-value-bind (file log) (st-db-files fs dirs name)
        (declare (ignorable log))
        (multiple-value-bind (tfile tlog) (st-db-files tfs tdirs tname)
          (declare (ignorable tlog))
          (when (probe-file tfile) (st-error-with "FILE-ALREADY-EXISTS" nil "~A already exists" tcanon))
          (ensure-directories-exist tfile)
          (st-copy-file file tfile)
          (with-open-file (s tlog :direction :output :if-exists :supersede) (declare (ignorable s)) nil)
          tcanon)))))
