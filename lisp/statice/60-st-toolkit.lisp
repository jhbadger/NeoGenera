;;;; 60-st-toolkit.lisp -- Statice: index management, schema display and update, dump and load, entity viewing, Listener commands and
;;;; the public STATICE, STATICE-TYPE, STATICE-UTILITIES, DBFS and STATICE-USER packages.

(in-package :cl)

;;; ---- making and deleting indexes ------------------------------------------------------------------------------------------------------

(defun st-resolve-accessor (fn)
  "(values owner attr-name) for the accessor function name FN (a reader, not an inverse reader)."
  (let ((info (gethash fn *st-accessors*)))
    (unless (and info (eq (first info) :reader))
      (st-error "NO-FUNCTION-NAMED" "~S is not the name of a Statice accessor function (inverse accessors are not allowed here)" fn))
    (values (second info) (third info))))

(defun st-schema-change (txn db owner)
  "Prepare a schema change touching entity type OWNER: lock the extents exclusively and note that the schema must be logged."
  (dolist (n (st-descendants (stdb-schema db) owner)) (st-lock txn db (list :x n) :x))
  (pushnew db (sttxn-schema-dirty txn)))

(defun st-set-attr-flag (txn attr slot value)
  (let ((old (slot-value attr slot)))
    (setf (slot-value attr slot) value)
    (st-push-undo txn (lambda () (setf (slot-value attr slot) old)))))

(defun st-install-index (txn db kind owner attrs exact)
  "Create (and fill) the index structure now; undo drops it."
  (let ((key (st-index-key kind owner attrs exact)))
    (unless (gethash key (stdb-indexes db))
      (st-with-db (db)
        (let ((idx (st-create-index-struct db kind owner attrs exact)))
          (st-populate-index db idx)))
      (st-push-undo txn (lambda () (remhash key (stdb-indexes db)))))))

(defun st-drop-index (txn db kind owner attrs exact)
  (let* ((key (st-index-key kind owner attrs exact)) (idx (gethash key (stdb-indexes db))))
    (when idx
      (remhash key (stdb-indexes db))
      (st-push-undo txn (lambda () (setf (gethash key (stdb-indexes db)) idx))))))

(defun st-index-target (fn)
  (let ((db (st-current-db)))
    (multiple-value-bind (owner aname) (st-resolve-accessor fn)
      (values db (st-real-attr db owner aname)))))

(defun st-make-index (fn &key index-average-size)
  "Make the index on the accessor FN: it helps set-valued attributes (record access is direct here, so only the flag changes)."
  (multiple-value-bind (db attr) (st-index-target fn)
    (let ((txn (st-require-txn db)))
      (st-schema-change txn db (st-attr-owner attr))
      (st-set-attr-flag txn attr 'index t)
      (when index-average-size (st-set-attr-flag txn attr 'index-size index-average-size))
      t)))

(defun st-delete-index (fn)
  (multiple-value-bind (db attr) (st-index-target fn)
    (let ((txn (st-require-txn db)))
      (st-schema-change txn db (st-attr-owner attr))
      (st-set-attr-flag txn attr 'index nil)
      t)))

(defun st-index-exists (fn)
  (multiple-value-bind (db attr) (st-index-target fn) (declare (ignore db)) (and (st-attr-index attr) t)))

(defun st-make-inverse-index (fn &key inverse-index-average-size unique exact)
  (when unique (st-error "FUNCTION-ERROR" "MAKE-INVERSE-INDEX :UNIQUE is not supported: declare :UNIQUE T on the attribute instead"))
  (multiple-value-bind (db attr) (st-index-target fn)
    (let ((txn (st-require-txn db)) (slot (if exact 'inverse-index-exact 'inverse-index)))
      (st-schema-change txn db (st-attr-owner attr))
      (unless (slot-value attr slot)
        (st-install-index txn db :inverse (st-attr-owner attr) (list (st-attr-name attr)) exact)
        (st-set-attr-flag txn attr slot t))
      (when inverse-index-average-size (st-set-attr-flag txn attr 'inverse-index-size inverse-index-average-size))
      t)))

(defun st-delete-inverse-index (fn &key exact)
  (multiple-value-bind (db attr) (st-index-target fn)
    (let ((txn (st-require-txn db)) (slot (if exact 'inverse-index-exact 'inverse-index)))
      (st-schema-change txn db (st-attr-owner attr))
      (when (slot-value attr slot)
        (st-drop-index txn db :inverse (st-attr-owner attr) (list (st-attr-name attr)) exact)
        (st-set-attr-flag txn attr slot nil))
      t)))

(defun st-inverse-index-exists (fn &key exact)
  (multiple-value-bind (db attr) (st-index-target fn)
    (declare (ignore db))
    (and (slot-value attr (if exact 'inverse-index-exact 'inverse-index)) t)))

(defun st-mindex-target (fns)
  (let* ((db (st-current-db)) (owner nil) (names nil))
    (dolist (fn fns)
      (multiple-value-bind (o a) (st-resolve-accessor fn)
        (when (and owner (not (eq owner o)))
          (st-error "FUNCTION-ERROR" "All the functions of a multiple index must belong to the same entity type"))
        (setq owner o) (push a names)))
    (setq names (nreverse names))
    (values db owner names)))

(defun st-find-mindex (db owner names exact)
  (find-if (lambda (m) (and (equal (st-mindex-attrs m) names) (eq (and (st-mindex-exact m) t) (and exact t))))
           (st-etype-mindexes (st-db-etype db owner))))

(defun st-make-multiple-index (fns &key unique exact)
  (when (< (length fns) 2) (st-error "FUNCTION-ERROR" "A multiple index needs at least two functions"))
  (multiple-value-bind (db owner names) (st-mindex-target fns)
    (let* ((txn (st-require-txn db)) (et (st-db-etype db owner)))
      (dolist (an names)
        (when (st-attr-set-p (st-real-attr db owner an)) (st-error "FUNCTION-ERROR" "~S is set-valued: it cannot be in a multiple index" an)))
      (st-schema-change txn db owner)
      (unless (st-find-mindex db owner names exact)
        (let ((m (make-st-mindex :attrs names :unique (and unique t) :exact (and exact t))))
          (when unique
            ;; the existing data must already satisfy the constraint
            (let ((seen (make-hash-table :test 'equal)))
              (maphash (lambda (id ent)
                         (when (st-subtype-p (stdb-schema db) (stent-type ent) owner)
                           (let ((key (st-mindex-key-list db ent m)))
                             (when key
                               (let ((k (st-normalized-key db owner m key)))
                                 (when (gethash k seen)
                                   (st-error-with "INDEX-UNIQUENESS-VIOLATION" (list :type et :functions nil)
                                                  "Cannot make a unique multiple index: entities ~D and ~D share the values ~S" (gethash k seen) id k))
                                 (setf (gethash k seen) id))))))
                       (stdb-entities db))))
          (setf (st-etype-mindexes et) (append (st-etype-mindexes et) (list m)))
          (st-push-undo txn (lambda () (setf (st-etype-mindexes et) (remove m (st-etype-mindexes et)))))
          (st-install-index txn db :multiple owner names exact)
          (when unique
            (st-with-db (db)
              (maphash (lambda (id ent) (declare (ignore id))
                         (when (st-subtype-p (stdb-schema db) (stent-type ent) owner) (st-derive-unique-only db ent owner m)))
                       (stdb-entities db)))
            (st-push-undo txn (lambda () (st-with-db (db)
                                           (maphash (lambda (id ent) (declare (ignore id))
                                                      (when (st-subtype-p (stdb-schema db) (stent-type ent) owner)
                                                        (let ((key (st-mindex-key-list db ent m)))
                                                          (when key (remhash (st-mindex-unique-key owner m (st-normalized-key db owner m key)) (stdb-uniques db))))))
                                                    (stdb-entities db))))))))
      t)))

(defun st-derive-unique-only (db ent owner m)
  (let ((key (st-mindex-key-list db ent m)))
    (when key (setf (gethash (st-mindex-unique-key owner m (st-normalized-key db owner m key)) (stdb-uniques db)) (stent-id ent)))))

(defun st-delete-multiple-index (fns &key exact)
  (multiple-value-bind (db owner names) (st-mindex-target fns)
    (let* ((txn (st-require-txn db)) (et (st-db-etype db owner)) (m (st-find-mindex db owner names exact)))
      (st-schema-change txn db owner)
      (when m
        (st-drop-index txn db :multiple owner names exact)
        (setf (st-etype-mindexes et) (remove m (st-etype-mindexes et)))
        (st-push-undo txn (lambda () (setf (st-etype-mindexes et) (append (st-etype-mindexes et) (list m)))))
        (when (st-mindex-unique m)
          (st-with-db (db)
            (maphash (lambda (id ent) (declare (ignore id))
                       (when (st-subtype-p (stdb-schema db) (stent-type ent) owner)
                         (let ((key (st-mindex-key-list db ent m)))
                           (when key (remhash (st-mindex-unique-key owner m (st-normalized-key db owner m key)) (stdb-uniques db))))))
                     (stdb-entities db)))))
      t)))

(defun st-multiple-index-exists (fns &key exact)
  (multiple-value-bind (db owner names) (st-mindex-target fns) (and (st-find-mindex db owner names exact) t)))

;;; ---- schema access by pathname ---------------------------------------------------------------------------------------------------------

(defun st-get-real-schema (pathname) (stdb-schema (st-open-database pathname)))
(defun st-get-real-schema-name (pathname) (st-schema-name (st-get-real-schema pathname)))
(defun st-get-template-schema (name) (st-template-schema name))

;;; ---- showing schemas and entities -----------------------------------------------------------------------------------------------------

(defun st-show-schema (pathname &optional (stream *standard-output*))
  (let* ((schema (if (typep pathname 'st-schema) pathname (st-get-real-schema pathname))))
    (format stream "~&~A schema ~A~%" (if (st-schema-real-p schema) "Real" "Template") (st-schema-name schema))
    (dolist (et (st-schema-types schema))
      (format stream "~%Entity type ~A~@[ (inherits from ~{~A~^, ~})~]~%" (st-etype-name et) (st-etype-parents et))
      (dolist (a (st-etype-attrs et))
        (format stream "  ~A  ~:[~;set of ~]~S~:[~; unique~]~:[~; no-nulls~]~:[~; read-only~]~:[~; cached~]~@[  reader ~A~]~@[  inverse ~A~]~@[  exact-inverse ~A~]~:[~;  index~]~:[~;  inverse-index~]~:[~;  exact-inverse-index~]~%"
                (st-attr-name a) (st-attr-set-p a) (st-attr-type-spec a) (st-attr-unique a) (st-attr-no-nulls a) (st-attr-read-only a)
                (st-attr-cached a) (st-attr-reader a) (st-attr-inverse a) (st-attr-inverse-exact a)
                (st-attr-index a) (st-attr-inverse-index a) (st-attr-inverse-index-exact a)))
      (dolist (m (st-etype-mindexes et))
        (format stream "  multiple index (~{~A~^ ~})~:[~; unique~]~:[~; exact~]~%" (st-mindex-attrs m) (st-mindex-unique m) (st-mindex-exact m))))
    schema))

(defun st-view-entity (stream pathname entity &optional setf-function values)
  "Print the entity and its attribute values (the text version of the Genera entity viewer)."
  (declare (ignore setf-function values))
  (st-with-database (db pathname)
    (st-run-transaction
     (lambda ()
       (let ((attrs (st-all-attrs (stdb-schema db) (st-handle-type entity))))
         (format stream "~&~A ~D~%" (st-handle-type entity) (st-handle-id entity))
         (dolist (a attrs)
           (multiple-value-bind (v ok) (st-read-attr entity (st-attr-owner a) (st-attr-name a))
             (format stream "  ~A: ~:[~;(set) ~]~A~%" (st-attr-name a) (st-attr-set-p a)
                     (cond ((st-attr-set-p a) (format nil "~S" v)) (ok (format nil "~S" v)) (t "<null>")))))
         entity))
     (find-symbol "RESTARTABLE-TRANSACTION-ABORT" *st-dbfs*))))

;;; ---- updating the real schema from the template ----------------------------------------------------------------------------------------

(defun st-attr-incompatible-p (real tmpl)
  (or (not (equal (st-attr-type-spec real) (st-attr-type-spec tmpl)))
      (not (eq (and (st-attr-set-p real) t) (and (st-attr-set-p tmpl) t)))
      (not (eq (and (st-attr-unique real) t) (and (st-attr-unique tmpl) t)))
      (not (eq (and (st-attr-no-nulls real) t) (and (st-attr-no-nulls tmpl) t)))
      (not (eq (st-attr-area real) (st-attr-area tmpl)))))

(defun st-plan-schema-update (db)
  "The operations that make the real schema of DB agree with its template: a list of (verb type attr incompatible-p)."
  (let* ((real (stdb-schema db)) (tmpl (st-template-schema (st-schema-name real))) (plan nil))
    (dolist (et (st-schema-types real))
      (unless (st-schema-etype tmpl (st-etype-name et)) (push (list :delete-type (st-etype-name et) nil t) plan)))
    (dolist (te (st-schema-types tmpl))
      (let ((re (st-schema-etype real (st-etype-name te))))
        (cond ((null re) (push (list :add-type (st-etype-name te) nil nil) plan))
              ((or (not (equal (st-etype-parents re) (st-etype-parents te))) (not (eq (st-etype-area re) (st-etype-area te))))
               (push (list :recreate-type (st-etype-name te) nil t) plan))
              (t
               (dolist (ra (st-etype-attrs re))
                 (let ((ta (find (st-attr-name ra) (st-etype-attrs te) :key #'st-attr-name)))
                   (cond ((null ta) (push (list :delete-attribute (st-etype-name te) (st-attr-name ra) t) plan))
                         ((st-attr-incompatible-p ra ta) (push (list :recreate-attribute (st-etype-name te) (st-attr-name ra) t) plan)))))
               (dolist (ta (st-etype-attrs te))
                 (unless (find (st-attr-name ta) (st-etype-attrs re) :key #'st-attr-name)
                   (push (list :add-attribute (st-etype-name te) (st-attr-name ta) nil) plan)))
               (dolist (ta (st-etype-attrs te))
                 (let ((ra (find (st-attr-name ta) (st-etype-attrs re) :key #'st-attr-name)))
                   (when (and ra (not (st-attr-incompatible-p ra ta)))
                     (unless (eq (and (st-attr-inverse-index ra) t) (and (st-attr-inverse-index ta) t))
                       (push (list (if (st-attr-inverse-index ta) :add-inverse-index :delete-inverse-index) (st-etype-name te) (st-attr-name ta) nil) plan))
                     (unless (eq (and (st-attr-inverse-index-exact ra) t) (and (st-attr-inverse-index-exact ta) t))
                       (push (list (if (st-attr-inverse-index-exact ta) :add-exact-inverse-index :delete-exact-inverse-index) (st-etype-name te) (st-attr-name ta) nil) plan))
                     (unless (eq (and (st-attr-index ra) t) (and (st-attr-index ta) t))
                       (push (list (if (st-attr-index ta) :add-index :delete-index) (st-etype-name te) (st-attr-name ta) nil) plan)))))
               (flet ((key (m) (list (st-mindex-attrs m) (and (st-mindex-unique m) t) (and (st-mindex-exact m) t))))
                 (dolist (rm (st-etype-mindexes re))
                   (unless (member (key rm) (mapcar #'key (st-etype-mindexes te)) :test #'equal)
                     (push (list :delete-multiple-index (st-etype-name te) (st-mindex-attrs rm) nil) plan)))
                 (dolist (tm (st-etype-mindexes te))
                   (unless (member (key tm) (mapcar #'key (st-etype-mindexes re)) :test #'equal)
                     (push (list :add-multiple-index (st-etype-name te) (st-mindex-attrs tm) nil) plan))))))))
    (nreverse plan)))

(defun st-describe-plan-step (step)
  (destructuring-bind (verb type attr incompatible) step
    (format nil "~A~@[ ~A~]~@[ of entity type ~A~]~:[~;  (INCOMPATIBLE: data is lost)~]"
            (case verb (:delete-type "Delete entity type") (:add-type "Add entity type") (:recreate-type "Delete and re-create entity type")
              (:delete-attribute "Delete attribute") (:recreate-attribute "Delete and re-create attribute") (:add-attribute "Add attribute")
              (:add-inverse-index "Add inverse index on") (:delete-inverse-index "Delete inverse index on")
              (:add-exact-inverse-index "Add exact inverse index on") (:delete-exact-inverse-index "Delete exact inverse index on")
              (:add-index "Add index on") (:delete-index "Delete index on")
              (:add-multiple-index "Add multiple index on") (:delete-multiple-index "Delete multiple index on") (t verb))
            (if (member verb '(:delete-type :add-type :recreate-type)) type attr)
            (if (member verb '(:delete-type :add-type :recreate-type)) nil type)
            incompatible)))

(defun st-delete-all-of-type (db type)
  "Remove every entity of TYPE or a subtype directly (no transaction), clearing references to them."
  (let ((ids (st-extent-ids db type)))
    (dolist (id ids)
      (let ((ent (gethash id (stdb-entities db))))
        (when ent
          (dolist (c (st-refs-to db id))
            (let ((src (gethash (car c) (stdb-entities db))))
              (when (and src (not (eql (car c) id)))
                (let ((attr (st-find-attr (stdb-schema db) (stent-type src) (cdr c))))
                  (when attr
                    (st-put-attr-raw db src attr
                                     (if (st-attr-set-p attr)
                                         (remove-if (lambda (e) (eql (st-element-target attr e) id)) (st-rec-get src attr))
                                         *st-null*))))))))
        (st-delete-record-raw db ent)
        (let ((h (gethash id (stdb-handles db)))) (when h (st-mark-handle-state h :deleted)))))))

(defun st-update-database-schema (pathname &key (confirm t))
  "Change the real schema of the database to agree with its template schema.  CONFIRM is T (ask), NIL (just do it) or a
function of the list of step descriptions returning true to proceed.  Returns the list of descriptions performed."
  (let* ((db (st-open-database pathname)) (plan (st-plan-schema-update db))
         (descs (mapcar #'st-describe-plan-step plan)))
    (when (null plan)
      (format t "~&No changes are needed.~%")
      (return-from st-update-database-schema nil))
    (format t "~&Plan for updating the schema of ~A:~%~{  ~A~%~}" (stdb-pathname db) descs)
    (when (cond ((eq confirm t) (not (yes-or-no-p "Go ahead? ")))
                ((null confirm) nil)
                (t (not (funcall confirm descs))))
      (format t "Cancelled.~%")
      (return-from st-update-database-schema nil))
    (when (> (stdb-active db) 0) (st-error "FUNCTION-ERROR" "Cannot update the schema of ~A while transactions are in progress" (stdb-pathname db)))
    (st-with-db (db)
      (let ((old (stdb-schema db)))
        ;; data changes first, judged against the old schema
        (dolist (step plan)
          (destructuring-bind (verb type attr incompatible) step
            (declare (ignore incompatible))
            (case verb
              ((:delete-type :recreate-type) (st-delete-all-of-type db type))
              ((:delete-attribute :recreate-attribute)
               (dolist (n (st-descendants old type))
                 (maphash (lambda (id ent) (declare (ignore id))
                            (when (eq (stent-type ent) n)
                              (setf (stent-vals ent) (remove attr (stent-vals ent) :key #'car :test #'eq))))
                          (stdb-entities db)))))))
        (let ((new (st-attach-template (st-build-real-schema (st-schema-name old)))))
          (setf (stdb-schema db) new)
          (maphash (lambda (id ent) (declare (ignore id)) (setf (stent-vals ent) (copy-alist (stent-vals ent)))) (stdb-entities db))
          (st-rebuild-derived db)
          (st-checkpoint db))))
    (format t "Done.~%")
    descs))

(defun st-set-schema-name (pathname new-name)
  "Make the real schema of the database use the template schema NEW-NAME (for programs whose package changed)."
  (let ((db (st-open-database pathname)))
    (unless (nth-value 1 (gethash new-name *st-template-schemas*))
      (st-error "SCHEMA-NOT-LOADED" "There is no template schema named ~S" new-name))
    (when (> (stdb-active db) 0) (st-error "FUNCTION-ERROR" "Transactions are in progress on ~A" (stdb-pathname db)))
    (st-with-db (db)
      (setf (st-schema-name (stdb-schema db)) new-name)
      (st-checkpoint db))
    new-name))

;;; ---- dumping and loading ---------------------------------------------------------------------------------------------------------------

(defun st-dump-database (pathname file)
  "Write every entity of the database to FILE in a form independent of the database's internal layout."
  (let ((db (st-open-database pathname)) (count 0))
    (when (> (stdb-active db) 0) (st-error "FUNCTION-ERROR" "Transactions are in progress on ~A" (stdb-pathname db)))
    (ensure-directories-exist file)
    (with-open-file (s file :direction :output :if-exists :supersede)
      (st-prin1 (list :statice-dump 1 (st-disk-enc (st-schema-desc (stdb-schema db))) (stdb-next-id db)) s)
      (dolist (id (st-extant-entities db))
        (st-prin1 (st-record-form (gethash id (stdb-entities db))) s)
        (setq count (+ count 1)))
      (st-prin1 (list :end count) s))
    count))

(defun st-load-database (file pathname &key (if-exists :error))
  "Create the database PATHNAME from a dump FILE.  Entity identities are preserved."
  (let ((header nil) (recs nil) (ok nil))
    (st-read-forms file (lambda (form)
                          (case (car form) (:statice-dump (setq header form)) (:rec (push form recs)) (:end (setq ok (= (second form) (length recs)))))))
    (unless (and header ok) (st-error "FUNCTION-ERROR" "~A is not a complete Statice dump" file))
    (let* ((desc (st-disk-dec (third header) nil)) (name (getf desc :name))
           (db (st-make-database pathname name :if-exists if-exists)))
      (st-with-db (db)
        (dolist (r (nreverse recs))
          (st-install-record db (second r) (st-disk-dec (third r) db) (st-decode-record-vals (fourth r) db)))
        (when (> (fourth header) (stdb-next-id db)) (setf (stdb-next-id db) (fourth header)))
        (st-rebuild-derived db)
        (st-checkpoint db))
      db)))

;;; ---- Listener commands -------------------------------------------------------------------------------------------------------------------

(define-command (show-all-statice-file-systems :documentation "List the Statice file systems and the host directories they use") ()
  (let ((fs (st-file-systems)))
    (if fs (dolist (e fs) (format t "~A  ~A~%" (car e) (cdr e))) (format t "There are no Statice file systems.~%"))))

(define-command (create-statice-file-system :documentation "Create a Statice file system: a name for a host directory that holds databases")
    ((name word :prompt "File system name") (directory string :default "" :prompt "Host directory [default under the home directory]"))
  (st-create-file-system name :directory (if (string= directory "") nil directory))
  (format t "Created Statice file system ~A.~%" name))

(define-command (delete-statice-file-system :documentation "Forget a Statice file system (its files are kept)")
    ((name word :prompt "File system name"))
  (st-delete-file-system name) (format t "Deleted ~A.~%" name))

(define-command (create-statice-directory :documentation "Create a directory in a Statice file system, e.g. beet:>finance>")
    ((path word :prompt "Directory pathname"))
  (st-create-directory path) (format t "Created ~A~%" path))

(define-command (show-statice-directory :documentation "List the databases and directories in a Statice directory")
    ((path word :prompt "Directory pathname"))
  (dolist (n (st-list-directory path)) (format t "~A~%" n)))

(define-command (show-database-schema :documentation "Show the real schema of a Statice database") ((path word :prompt "Database pathname"))
  (st-show-schema path))

(define-command (update-database-schema :documentation "Make a database's real schema agree with the template schema in the Lisp world")
    ((path word :prompt "Database pathname"))
  (st-update-database-schema path))

(define-command (set-database-schema-name :documentation "Change the template schema name a database uses")
    ((path word :prompt "Database pathname") (name word :prompt "New schema name"))
  (st-set-schema-name path (read-from-string name)) (format t "Done.~%"))

(define-command (dump-database :documentation "Dump a Statice database to a host file") ((path word :prompt "Database pathname") (file pathname :prompt "Dump file"))
  (format t "Dumped ~D entities.~%" (st-dump-database path file)))

(define-command (load-database :documentation "Create a Statice database from a dump file") ((file pathname :prompt "Dump file") (path word :prompt "Database pathname"))
  (st-load-database file path) (format t "Loaded ~A.~%" path))

(define-command (copy-statice-database :documentation "Copy a Statice database") ((from word :prompt "From pathname") (to word :prompt "To pathname"))
  (st-copy-database from to) (format t "Copied.~%"))

(define-command (delete-statice-database :documentation "Delete a Statice database") ((path word :prompt "Database pathname"))
  (format t (if (st-delete-database path) "Deleted ~A.~%" "~A does not exist.~%") path))

(define-command (rename-statice-database :documentation "Rename a Statice database") ((from word :prompt "From pathname") (to word :prompt "To pathname"))
  (format t "Renamed to ~A.~%" (st-rename-database from to)))

;;; ---- the public packages ------------------------------------------------------------------------------------------------------------------

(defmacro st-add-to-set-macro (call value)
  "(ADD-TO-SET (reader entity-form) value)"
  `(st-add-to-set ,(cadr call) ',(car call) ,value))

(defmacro st-delete-from-set-macro (call value)
  `(st-delete-from-set ,(cadr call) ',(car call) ,value))

(defmacro st-do-text-lines-macro ((var call &key (delimiter '#\Return) (create-function nil)) &body body)
  `(st-do-text-lines (lambda (,var) ,@body) ,(cadr call) ',(car call) ,delimiter ,create-function))

(defmacro st-with-cluster-macro ((spec) &body body) (declare (ignore spec)) `(progn ,@body))

(defmacro st-define-value-type-macro (name &body clauses)
  "(DEFINE-VALUE-TYPE name (:format :logical) (:based-on type) [(:encode fn)] [(:decode fn)] [(:check fn)] [(:based-on-function fn)])"
  (flet ((clause (k) (cadr (assoc k clauses))))
    (let ((based (clause :based-on)) (based-fn (clause :based-on-function)))
      `(st-define-value-type ',name ,(if based-fn based-fn `(lambda (spec args) (declare (ignore spec args)) ',based))
                             ,(clause :encode) ,(clause :decode) ,(clause :check)))))

(defmacro st-define-statice-type-macro (name lambda-list &key abbreviation-for expander)
  "(DEFINE-STATICE-TYPE name (parameters) :abbreviation-for form) or :expander form: a presentation type for use as a Statice type."
  (let ((ll (if (and (consp lambda-list) (consp (car lambda-list))) (car lambda-list) lambda-list))
        (form (or abbreviation-for expander)))
    `(st-define-abbrev ',name :abbrev (lambda (args) (destructuring-bind ,ll args (declare (ignorable ,@(remove-if (lambda (x) (member x '(&rest &optional &key))) (if (listp ll) (mapcar (lambda (x) (if (consp x) (car x) x)) ll) nil)))) ,form)))))

(defun st-use-statice (package)
  "Make PACKAGE (a package or its name) use STATICE.  The few STATICE names that COMMON-LISP also has are shadowed in favour of
STATICE's, so that USE-PACKAGE does not signal a name conflict."
  (let ((p (if (packagep package) package (or (find-package package) (st-error "FUNCTION-ERROR" "No package named ~A" package)))))
    (do-external-symbols (sym *st-statice*)
      (let ((existing (find-symbol (symbol-name sym) p)))
        (when (and existing (not (eq existing sym))) (shadowing-import (list sym) p))))
    (use-package *st-statice* p)
    p))

(defun st-make-statice-package (name &key nicknames)
  "A new package called NAME that uses COMMON-LISP and STATICE: the place to write a Statice application."
  (st-use-statice (make-package name :use (list (find-package "COMMON-LISP")) :nicknames nicknames)))

(defun st-install-public-api ()
  (let ((s *st-statice*) (ty *st-type-pkg*) (ut *st-utilities-pkg*) (db *st-dbfs*))
    (flet ((fn (name f &optional (pkg s)) (let ((sym (intern name pkg))) (setf (symbol-function sym) f) (export sym pkg) sym))
           (mac (name target &optional (pkg s))
             (let ((sym (intern name pkg)))
               (eval `(defmacro ,sym (&rest args) (cons ',target args)))
               (export sym pkg) sym))
           (sym (name &optional (pkg s)) (export (intern name pkg) pkg)))
      (fn "MAKE-DATABASE" #'st-make-database) (fn "OPEN-DATABASE" #'st-open-database) (fn "TERMINATE-DATABASE" #'st-terminate-database)
      (fn "CURRENT-DATABASE" #'st-current-db)
      (fn "USE-STATICE" #'st-use-statice) (fn "MAKE-STATICE-PACKAGE" #'st-make-statice-package)
      (fn "MAKE-ENTITY" (lambda (type &rest keys) (st-make-entity type keys)))
      (fn "DELETE-ENTITY" #'st-delete-entity)
      (fn "ATTRIBUTE-VALUE" #'st-attribute-value)
      (let ((a (intern "ATTRIBUTE-VALUE" s))) (eval `(defun (setf ,a) (value entity attribute &key into) (declare (ignore into)) (st-set-attribute-value entity attribute value))))
      (fn "SET-ATTRIBUTE-VALUE-TO-NULL" #'st-set-null)
      (fn "ATTRIBUTE-VALUE-NULL-P" #'st-attribute-value-null-p)
      (fn "ATTRIBUTE-VALUE-LENGTH" #'st-attribute-value-length)
      (fn "ATTRIBUTE-VALUE-ARRAY-PORTION" #'st-attribute-value-array-portion)
      (fn "SET-ATTRIBUTE-VALUE-ARRAY-PORTION" #'st-set-attribute-value-array-portion)
      (fn "INVERSE-ATTRIBUTE-VALUE" (lambda (type attribute value &key (exact t)) (st-inverse-read type (let ((a (st-find-attr (stdb-schema (st-current-db)) type attribute))) (if a (st-attr-name a) attribute)) value exact)))
      (fn "ADD-TO-SET*" #'st-add-to-set) (fn "DELETE-FROM-SET*" #'st-delete-from-set)
      (fn "FOR-EACH*" #'st-for-each*) (fn "COUNT-ENTITIES*" #'st-count-entities*)
      (fn "DO-TEXT-LINES*" (lambda (function entity attribute &key (delimiter #\Return) (create-function nil)) (st-do-text-lines function entity attribute delimiter create-function)))
      (fn "MAKE-INDEX" #'st-make-index) (fn "DELETE-INDEX" #'st-delete-index) (fn "INDEX-EXISTS" #'st-index-exists)
      (fn "MAKE-INVERSE-INDEX" #'st-make-inverse-index) (fn "DELETE-INVERSE-INDEX" #'st-delete-inverse-index)
      (fn "INVERSE-INDEX-EXISTS" #'st-inverse-index-exists)
      (fn "MAKE-MULTIPLE-INDEX" #'st-make-multiple-index) (fn "DELETE-MULTIPLE-INDEX" #'st-delete-multiple-index)
      (fn "MULTIPLE-INDEX-EXISTS" #'st-multiple-index-exists)
      (fn "VIEW-ENTITY" #'st-view-entity)
      (fn "GET-REAL-SCHEMA" #'st-get-real-schema) (fn "GET-TEMPLATE-SCHEMA" #'st-get-template-schema)
      (fn "GET-REAL-SCHEMA-NAME" #'st-get-real-schema-name) (fn "GET-TEMPLATE-ENTITY-TYPE" #'st-get-template-entity-type)
      (fn "SCHEMA-NAME" #'st-schema-name) (fn "SCHEMA-TYPES" #'st-schema-types)
      (fn "TYPE-NAME" #'st-etype-name) (fn "TYPE-PARENT-NAMES" #'st-type-parent-names) (fn "TYPE-ATTRIBUTES" #'st-type-attributes)
      (fn "TYPE-AREA-NAME" #'st-type-area-name) (fn "TYPE-SET-EXISTS" #'st-type-set-exists) (fn "TYPE-MULTIPLE-INDEXES" #'st-type-multiple-indexes)
      (fn "ATTRIBUTE-NAME" #'st-attr-name) (fn "ATTRIBUTE-FUNCTION-NAME" #'st-attribute-function-name)
      (fn "ATTRIBUTE-TYPE" #'st-attribute-type) (fn "ATTRIBUTE-VALUE-TYPE" #'st-attribute-value-type)
      (fn "ATTRIBUTE-VALUE-IS-SET" (lambda (a) (and (st-attr-set-p a) t)))
      (fn "ATTRIBUTE-UNIQUE" (lambda (a) (and (st-attr-unique a) t))) (fn "ATTRIBUTE-READ-ONLY" (lambda (a) (and (st-attr-read-only a) t)))
      (fn "ATTRIBUTE-AREA-NAME" #'st-attr-area) (fn "ATTRIBUTE-SET-EXISTS" #'st-attribute-set-exists)
      (fn "ATTRIBUTE-INDEX-EXISTS" #'st-attribute-index-exists) (fn "ATTRIBUTE-INDEX-AVERAGE-SIZE" #'st-attr-index-size)
      (fn "ATTRIBUTE-INVERSE-INDEX-EXISTS" #'st-attribute-inverse-index-exists)
      (fn "ATTRIBUTE-INVERSE-INDEX-EXACT-EXISTS" #'st-attribute-inverse-index-exact-exists)
      (fn "ATTRIBUTE-INVERSE-INDEX-AVERAGE-SIZE" #'st-attr-inverse-index-size)
      (fn "ATTRIBUTE-NO-NULLS" (lambda (a) (and (st-attr-no-nulls a) t))) (fn "ATTRIBUTE-INVERSE-FUNCTION-NAME" #'st-attr-inverse)
      (fn "MULTIPLE-INDEX-ATTRIBUTE-NAMES" #'st-mindex-attrs) (fn "MULTIPLE-INDEX-UNIQUE" (lambda (m) (and (st-mindex-unique m) t)))
      (fn "MULTIPLE-INDEX-CASE-SENSITIVE" #'st-multiple-index-case-sensitive)
      (fn "CREATE-STATICE-FILE-SYSTEM" #'st-create-file-system) (fn "DELETE-STATICE-FILE-SYSTEM" #'st-delete-file-system)
      (fn "CREATE-STATICE-DIRECTORY" #'st-create-directory) (fn "LIST-STATICE-DIRECTORY" #'st-list-directory)
      (fn "DELETE-DATABASE" #'st-delete-database) (fn "RENAME-DATABASE" #'st-rename-database) (fn "COPY-DATABASE" #'st-copy-database)
      (fn "UPDATE-DATABASE-SCHEMA" #'st-update-database-schema) (fn "SET-DATABASE-SCHEMA-NAME" #'st-set-schema-name)
      (fn "DUMP-DATABASE" #'st-dump-database) (fn "LOAD-DATABASE" #'st-load-database) (fn "SHOW-DATABASE-SCHEMA" #'st-show-schema)
      (fn "CHECKPOINT-DATABASE" (lambda (path) (let ((d (st-open-database path))) (when (> (stdb-active d) 0) (st-error "FUNCTION-ERROR" "Transactions are in progress")) (st-with-db (d) (st-checkpoint d)) t)))
      (mac "DEFINE-SCHEMA" 'st-define-schema) (mac "DEFINE-ENTITY-TYPE" 'st-define-entity-type)
      (mac "WITH-DATABASE" 'st-with-database) (mac "WITH-CURRENT-DATABASE" 'st-with-current-db)
      (mac "WITH-TRANSACTION" 'st-with-transaction) (mac "FOR-EACH" 'st-for-each)
      (mac "ADD-TO-SET" 'st-add-to-set-macro) (mac "DELETE-FROM-SET" 'st-delete-from-set-macro)
      (mac "DO-TEXT-LINES" 'st-do-text-lines-macro) (mac "WITH-CLUSTER" 'st-with-cluster-macro)
      (mac "DEFINE-STATICE-TYPE" 'st-define-statice-type-macro)
      (mac "DEFINE-VALUE-TYPE" 'st-define-value-type-macro ty)
      (sym "SET-OF") (sym "LIMITED-STRING") (sym "ALIST-MEMBER") (sym "ALL-BUT-ENTITY") (sym "MEMBER-SEQUENCE")
      (sym "FUNCTION-ERROR")
      (fn "SET-BUFFER-REPLACEMENT-PARAMETERS" (lambda (&key page-pool-factor page-pool-limit) (declare (ignore page-pool-factor page-pool-limit)) nil) db)
      (sym "ENCODE-VALUE" ty) (sym "DECODE-VALUE" ty)
      (sym "ENTITY-NAMED-BY-STRING-ATTRIBUTE" ut)))
  ;; STATICE-USER (nickname S-U): for experimenting, as in Genera it has no symbols of its own
  (or (find-package "STATICE-USER") (st-make-statice-package "STATICE-USER" :nicknames '("S-U"))))

(st-install-public-api)
