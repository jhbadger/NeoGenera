;;;; 10-st-schema.lisp -- Statice: template schemas, DEFINE-SCHEMA and DEFINE-ENTITY-TYPE, real schemas and schema examination.
;;;;
;;;; A TEMPLATE schema is what DEFINE-SCHEMA and DEFINE-ENTITY-TYPE create in the Lisp world.  MAKE-DATABASE copies it into the new
;;;; database as its REAL schema, which then evolves independently (indexes made with MAKE-INDEX, UPDATE-DATABASE-SCHEMA ...).
;;;; The same structures describe both kinds, so the examination functions work on either.

(in-package :cl)

;;; ---- structures -------------------------------------------------------------------------------------------------------------------------

(defstruct (st-attr (:copier nil))
  name owner type-spec ptype set-p unique no-nulls read-only cached
  (initform nil) (has-initform nil)
  reader writer inverse inverse-exact inverse-cached
  index index-size inverse-index inverse-index-exact inverse-index-size
  area (attribute-set t) cluster)

(defstruct (st-mindex (:copier nil)) attrs unique exact)

(defstruct (st-etype (:copier nil))
  name parents flavors attrs conc-name constructor area (type-set t) own-cluster mindexes documentation instance-variables)

(defstruct (st-schema (:copier nil))
  name types real-p (table (make-hash-table :test 'eq)) (desc-cache nil))

(defmethod print-object ((s st-schema) stream)
  (format stream "#<Schema ~A~A>" (st-schema-name s) (if (st-schema-real-p s) " (real)" "")))
(defmethod print-object ((e st-etype) stream) (format stream "#<Entity-Type ~A>" (st-etype-name e)))
(defmethod print-object ((a st-attr) stream) (format stream "#<Attribute ~A of ~A>" (st-attr-name a) (st-attr-owner a)))
(defmethod print-object ((m st-mindex) stream)
  (format stream "#<Multiple-Index ~{~A~^ ~}~A>" (st-mindex-attrs m) (if (st-mindex-unique m) " unique" "")))

(defvar *st-template-etypes* (make-hash-table :test 'eq) "Entity type name -> template ST-ETYPE.")
(defvar *st-template-schemas* (make-hash-table :test 'eq) "Schema name -> list of entity type names.")
(defvar *st-accessors* (make-hash-table :test 'eq)
  "Accessor function name -> (kind owner attr), kind one of :reader :inverse :inverse-exact.")

(defun st-template-etype (name) (gethash name *st-template-etypes*))

;;; ---- registering template definitions ---------------------------------------------------------------------------------------------------

(defun st-register-etype (name components attrs options)
  "Called by DEFINE-ENTITY-TYPE: record the template entity type NAME."
  (let ((et (make-st-etype :name name :attrs attrs)))
    (dolist (c components)
      (if (or (gethash c *st-template-etypes*) (st-entity-name-forward-p c))
          (push c (st-etype-parents et))
          (push c (st-etype-flavors et))))
    (setf (st-etype-parents et) (nreverse (st-etype-parents et))
          (st-etype-flavors et) (nreverse (st-etype-flavors et)))
    (dolist (a attrs) (setf (st-attr-owner a) name))
    (dolist (o options)
      (let ((key (car o)) (val (cadr o)))
        (case key
          (:conc-name (setf (st-etype-conc-name et) val))
          (:constructor (setf (st-etype-constructor et) val))
          (:area (setf (st-etype-area et) val))
          (:type-set (setf (st-etype-type-set et) val))
          (:own-cluster (setf (st-etype-own-cluster et) val))
          (:documentation (setf (st-etype-documentation et) val))
          (:instance-variables (setf (st-etype-instance-variables et) (cdr o)))
          ((:multiple-index :multiple-index-exact)
           (setf (st-etype-mindexes et)
                 (append (st-etype-mindexes et)
                         (list (make-st-mindex :attrs (cadr o) :unique (getf (cddr o) :unique)
                                               :exact (eq key :multiple-index-exact))))))
          (t nil))))
    (setf (gethash name *st-template-etypes*) et)
    name))

(defvar *st-forward-names* nil "Component names known to be entity types although not yet defined (see DEFINE-ENTITY-TYPE).")
(defun st-entity-name-forward-p (name) (member name *st-forward-names*))

(defun st-register-schema (name types)
  (setf (gethash name *st-template-schemas*) types)
  name)

(defun st-register-accessor (fn kind owner attr)
  (setf (gethash fn *st-accessors*) (list kind owner attr)))

;;; ---- DEFINE-ENTITY-TYPE and DEFINE-SCHEMA ---------------------------------------------------------------------------------------------

(defun st-option-value (opts key) (let ((tail (member key opts))) (and tail (cadr tail))))

(defun st-concat-symbol (prefix-symbol name-symbol package)
  (intern (concatenate 'string (symbol-name prefix-symbol) (symbol-name name-symbol)) package))

(defun st-set-of-p (spec)
  (and (consp spec) (symbolp (car spec)) (string= (symbol-name (car spec)) "SET-OF")))

(defun st-attr-form (type-name conc clause package)
  "The macro-time information for one attribute clause: a form building the ST-ATTR and the accessor definitions."
  (let* ((name (first clause)) (spec (second clause)) (opts (cddr clause))
         (set-p (st-set-of-p spec)) (elem (if set-p (second spec) spec))
         (accessor (st-option-value opts :accessor))
         (reader (or accessor (st-option-value opts :reader)
                     (if conc (st-concat-symbol conc name package) (st-concat-symbol (intern (concatenate 'string (symbol-name type-name) "-") package) name package))))
         (writer (cond (accessor accessor) ((st-option-value opts :writer)) (t reader)))
         (read-only (st-option-value opts :read-only))
         (has-init (and (member :initform opts) t)))
    (values
     `(make-st-attr :name ',name :type-spec ',elem :set-p ,set-p
                    :unique ,(and (st-option-value opts :unique) t) :no-nulls ,(and (st-option-value opts :no-nulls) t)
                    :read-only ,(and read-only t) :cached ,(and (st-option-value opts :cached) t)
                    :has-initform ,has-init :initform ,(if has-init `(lambda () ,(st-option-value opts :initform)) nil)
                    :reader ',reader :writer ',(if read-only nil writer)
                    :inverse ',(st-option-value opts :inverse) :inverse-exact ',(st-option-value opts :inverse-exact)
                    :inverse-cached ,(and (st-option-value opts :inverse-cached) t)
                    :index ,(and (st-option-value opts :index) t) :index-size ,(st-option-value opts :index-average-size)
                    :inverse-index ,(and (st-option-value opts :inverse-index) t)
                    :inverse-index-exact ,(and (st-option-value opts :inverse-index-exact) t)
                    :inverse-index-size ,(st-option-value opts :inverse-index-average-size)
                    :area ',(st-option-value opts :area) :attribute-set ,(if (member :attribute-set opts) (st-option-value opts :attribute-set) t)
                    :cluster ,(and (st-option-value opts :cluster) t))
     name reader writer read-only
     (st-option-value opts :inverse) (st-option-value opts :inverse-exact)
     (and set-p t) (and (st-option-value opts :unique) t) (and (st-option-value opts :cached) t)
     (and (st-option-value opts :inverse-cached) t))))

(defmacro st-define-entity-type (name components attributes &rest options)
  "Define the entity type NAME: a template entity type, a flavor of the same name, accessors, inverse accessors and a constructor."
  (let* ((conc-opt (assoc :conc-name options))
         (conc (if conc-opt (cadr conc-opt) nil))
         (pkg *package*)
         (ctor (or (cadr (assoc :constructor options)) (intern (concatenate 'string "MAKE-" (symbol-name name)) pkg)))
         (attr-forms nil) (defs nil))
    (dolist (clause attributes)
      (multiple-value-bind (form aname reader writer read-only inverse inverse-exact set-p unique cached inverse-cached)
          (st-attr-form name conc clause pkg)
        (declare (ignore cached unique))
        (push form attr-forms)
        (push `(st-register-accessor ',reader :reader ',name ',aname) defs)
        (push `(defgeneric ,reader (entity)) defs)
        (push `(defmethod ,reader ((entity ,name)) (st-read-attr entity ',name ',aname)) defs)
        (unless read-only
          (push `(defgeneric (setf ,writer) (value entity)) defs)
          (push `(defmethod (setf ,writer) (value (entity ,name)) (st-write-attr entity ',name ',aname value) value) defs))
        (when inverse
          (push `(st-register-accessor ',inverse :inverse ',name ',aname) defs)
          (push `(defgeneric ,inverse (value)) defs)
          (push `(defmethod ,inverse (value) (st-inverse-read ',name ',aname value nil)) defs)
          (push `(defgeneric (setf ,inverse) (new value)) defs)
          (push `(defmethod (setf ,inverse) (new value) (st-inverse-write ',name ',aname value new nil) new) defs))
        (when inverse-exact
          (push `(st-register-accessor ',inverse-exact :inverse-exact ',name ',aname) defs)
          (push `(defgeneric ,inverse-exact (value)) defs)
          (push `(defmethod ,inverse-exact (value) (st-inverse-read ',name ',aname value t)) defs)
          (push `(defgeneric (setf ,inverse-exact) (new value)) defs)
          (push `(defmethod (setf ,inverse-exact) (new value) (st-inverse-write ',name ',aname value new t) new) defs))
        (when inverse-cached (setq set-p set-p))))
    ;; instance variables (:instance-variables (name :accessor a :initform f :reader r :writer w) ...)
    (let* ((ivar-specs (cdr (assoc :instance-variables options)))
           (ivars (mapcar (lambda (s) (list (car s) (st-option-value (cdr s) :initform))) ivar-specs))
           (ivar-defs
             (mapcan (lambda (s)
                       (let* ((v (car s)) (acc (st-option-value (cdr s) :accessor))
                              (rd (or acc (st-option-value (cdr s) :reader))) (wr (or acc (st-option-value (cdr s) :writer))) (out nil))
                         (when rd (push `(defgeneric ,rd (entity)) out) (push `(defmethod ,rd ((entity ,name)) (slot-value entity ',v)) out))
                         (when wr (push `(defgeneric (setf ,wr) (value entity))
                                        out)
                               (push `(defmethod (setf ,wr) (value (entity ,name)) (setf (slot-value entity ',v) value)) out))
                         (nreverse out)))
                     ivar-specs)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute) (pushnew ',name *st-forward-names*))
         (defflavor ,name ,ivars (,@components ,(st-public "ENTITY-HANDLE")) :initable-instance-variables)
         (st-register-etype ',name ',components (list ,@(nreverse attr-forms)) ',options)
         ,@(nreverse defs)
         ,@ivar-defs
         (defun ,ctor (&rest keywords-and-values) (st-make-entity ',name keywords-and-values))
         ',name))))

(defmacro st-define-schema (name entity-types)
  "Establish the schema NAME made of ENTITY-TYPES."
  `(st-register-schema ',name ',entity-types))

;;; ---- walking a schema -------------------------------------------------------------------------------------------------------------------

(defun st-schema-etype (schema name)
  "The ST-ETYPE called NAME in SCHEMA (a schema, or NIL for the template world)."
  (if schema (gethash name (st-schema-table schema)) (gethash name *st-template-etypes*)))

(defun st-etype-or-error (schema name)
  (or (st-schema-etype schema name)
      (st-error "NO-ENTITY-TYPE-NAMED" "There is no entity type named ~S~@[ in this database~]" name schema)))

(defun st-ancestors (schema name)
  "NAME followed by all its ancestor entity types, nearest first, without duplicates."
  (let ((seen nil))
    (labels ((walk (n)
               (unless (member n seen)
                 (push n seen)
                 (let ((et (st-schema-etype schema n)))
                   (when et (dolist (p (st-etype-parents et)) (walk p)))))))
      (walk name))
    (nreverse seen)))

(defun st-subtype-p (schema sub super)
  (and (member super (st-ancestors schema sub)) t))

(defun st-descendants (schema name)
  "NAME and every entity type of SCHEMA that inherits from it."
  (let ((all nil))
    (maphash (lambda (n et) (declare (ignore et)) (when (st-subtype-p schema n name) (push n all))) (st-schema-table schema))
    (sort all (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun st-all-attrs (schema name)
  "Every attribute of entity type NAME, inherited ones first."
  (let ((acc nil))
    (dolist (n (reverse (st-ancestors schema name)))
      (let ((et (st-schema-etype schema n)))
        (when et (dolist (a (st-etype-attrs et)) (push a acc)))))
    (nreverse acc)))

(defun st-find-attr (schema type-name key)
  "The attribute of TYPE-NAME (or an ancestor) designated by KEY: its name or the name of its reader/writer function."
  (dolist (n (st-ancestors schema type-name))
    (let ((et (st-schema-etype schema n)))
      (when et
        (dolist (a (st-etype-attrs et))
          (when (or (eq (st-attr-name a) key) (eq (st-attr-reader a) key)
                    (and (symbolp key) (string= (symbol-name key) (symbol-name (st-attr-name a)))
                         (not (st-find-attr-by-reader schema type-name key))))
            (return-from st-find-attr a)))))))

(defun st-find-attr-by-reader (schema type-name key)
  (dolist (n (st-ancestors schema type-name))
    (let ((et (st-schema-etype schema n)))
      (when et (dolist (a (st-etype-attrs et)) (when (eq (st-attr-reader a) key) (return-from st-find-attr-by-reader a)))))))

(defun st-attr-or-error (schema type-name key)
  (or (st-find-attr schema type-name key)
      (st-error "NO-FUNCTION-NAMED" "There is no attribute ~S of entity type ~S" key type-name)))

;;; ---- real schemas -------------------------------------------------------------------------------------------------------------------------

(defun st-copy-attr (a)
  (let ((c (make-st-attr)))
    (dolist (slot '(name owner type-spec set-p unique no-nulls read-only cached initform has-initform reader writer inverse inverse-exact
                    inverse-cached index index-size inverse-index inverse-index-exact inverse-index-size area attribute-set cluster))
      (setf (slot-value c slot) (slot-value a slot)))
    (setf (st-attr-ptype c) (st-parse-type-entity (st-attr-type-spec a)))
    c))

(defun st-copy-etype (et)
  (make-st-etype :name (st-etype-name et) :parents (copy-list (st-etype-parents et)) :flavors (copy-list (st-etype-flavors et))
                 :attrs (mapcar #'st-copy-attr (st-etype-attrs et)) :conc-name (st-etype-conc-name et)
                 :constructor (st-etype-constructor et) :area (st-etype-area et) :type-set (st-etype-type-set et)
                 :own-cluster (st-etype-own-cluster et)
                 :mindexes (mapcar (lambda (m) (make-st-mindex :attrs (copy-list (st-mindex-attrs m)) :unique (st-mindex-unique m)
                                                               :exact (st-mindex-exact m)))
                                   (st-etype-mindexes et))
                 :documentation (st-etype-documentation et) :instance-variables nil))

(defun st-validate-schema (schema)
  "Check that SCHEMA is complete and consistent: parents and entity-typed attributes exist, attribute names are not duplicated along
an inheritance chain, multiple indexes use own single-valued attributes."
  (maphash
   (lambda (name et)
     (dolist (p (st-etype-parents et))
       (unless (st-schema-etype schema p)
         (st-error "NO-ENTITY-TYPE-NAMED" "Entity type ~S inherits from ~S, which is not part of schema ~S" name p (st-schema-name schema))))
     (let ((seen nil))
       (dolist (n (st-ancestors schema name))
         (let ((e (st-schema-etype schema n)))
           (when e
             (dolist (a (st-etype-attrs e))
               (when (member (st-attr-name a) seen)
                 (st-error "FUNCTION-ERROR" "Attribute name ~S is duplicated in entity type ~S and its components" (st-attr-name a) name))
               (push (st-attr-name a) seen))))))
     (dolist (a (st-etype-attrs et))
       (let ((p (st-attr-ptype a)))
         (when (and (eq (ptype-kind p) :entity) (ptype-etype p) (not (st-schema-etype schema (ptype-etype p))))
           (st-error "NO-ENTITY-TYPE-NAMED" "Attribute ~S of ~S has entity type ~S, which is not part of schema ~S"
                     (st-attr-name a) name (ptype-etype p) (st-schema-name schema)))))
     (dolist (m (st-etype-mindexes et))
       (dolist (an (st-mindex-attrs m))
         (let ((a (find-if (lambda (x) (or (eq (st-attr-name x) an) (eq (st-attr-reader x) an))) (st-etype-attrs et))))
           (unless a (st-error "FUNCTION-ERROR" "Multiple index attribute ~S must be an attribute of ~S itself" an name))
           (when (st-attr-set-p a) (st-error "FUNCTION-ERROR" "Multiple index attribute ~S must be single-valued" an))
           ;; indexes are always stated by attribute name
           (setf (st-mindex-attrs m) (substitute (st-attr-name a) an (st-mindex-attrs m)))))))
   (st-schema-table schema))
  schema)

(defun st-build-real-schema (schema-name)
  "A real schema copied from the template schema SCHEMA-NAME."
  (let ((names (gethash schema-name *st-template-schemas*)))
    (unless (or names (nth-value 1 (gethash schema-name *st-template-schemas*)))
      (st-error "SCHEMA-NOT-LOADED" "There is no schema named ~S" schema-name))
    (let ((s (make-st-schema :name schema-name :real-p t)))
      (dolist (n names)
        (let ((et (st-template-etype n)))
          (unless et (st-error "NO-ENTITY-TYPE-NAMED" "Schema ~S lists ~S, which has no DEFINE-ENTITY-TYPE" schema-name n))
          (setf (gethash n (st-schema-table s)) (st-copy-etype et))))
      (setf (st-schema-types s) (mapcar (lambda (n) (gethash n (st-schema-table s))) names))
      (st-validate-schema s))))

(defun st-template-schema (name)
  "A template schema instance for NAME: shares the template entity types."
  (let ((names (gethash name *st-template-schemas*)))
    (unless (or names (nth-value 1 (gethash name *st-template-schemas*)))
      (st-error "SCHEMA-NOT-LOADED" "There is no template schema named ~S" name))
    (let ((s (make-st-schema :name name :real-p nil)))
      (dolist (n names)
        (let ((et (st-template-etype n)))
          (when et
            (unless (st-attr-ptype-ready et)
              (dolist (a (st-etype-attrs et)) (setf (st-attr-ptype a) (st-parse-type-entity (st-attr-type-spec a)))))
            (setf (gethash n (st-schema-table s)) et))))
      (setf (st-schema-types s) (mapcar (lambda (n) (gethash n (st-schema-table s))) (remove-if-not #'st-template-etype names)))
      s)))

(defun st-attr-ptype-ready (et) (every #'st-attr-ptype (st-etype-attrs et)))

;;; ---- schema examination (public names are aliases of these) ---------------------------------------------------------------------------

(defun st-get-template-entity-type (name) (or (st-template-etype name) (st-error "NO-ENTITY-TYPE-NAMED" "There is no entity type named ~S" name)))
(defun st-type-attributes (et) (st-etype-attrs et))
(defun st-type-parent-names (et) (st-etype-parents et))
(defun st-type-area-name (et) (st-etype-area et))
(defun st-type-set-exists (et) (and (st-etype-type-set et) t))
(defun st-type-multiple-indexes (et) (st-etype-mindexes et))
(defun st-attribute-function-name (a) (st-attr-reader a))
(defun st-attribute-type (a) (let ((et (st-template-etype (st-attr-owner a)))) (or et (st-attr-owner a))))
(defun st-attribute-value-type (a)
  (let ((p (st-attr-ptype a)))
    (if (and p (ptype-etype p) (st-template-etype (ptype-etype p))) (st-template-etype (ptype-etype p)) (st-attr-type-spec a))))
(defun st-attribute-set-exists (a) (and (st-attr-attribute-set a) t))
(defun st-attribute-index-exists (a) (and (st-attr-index a) t))
(defun st-attribute-inverse-index-exists (a) (and (st-attr-inverse-index a) t))
(defun st-attribute-inverse-index-exact-exists (a) (and (st-attr-inverse-index-exact a) t))
(defun st-multiple-index-case-sensitive (m) (and (st-mindex-exact m) t))
