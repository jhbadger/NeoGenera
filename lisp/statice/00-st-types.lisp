;;;; 00-st-types.lisp -- Statice: packages, error conditions, the null value and the Statice type system.
;;;;
;;;; Statice (Symbolics) is an object-oriented database for Genera: entity types with typed attributes, persistent shared storage,
;;;; ACID transactions, indexes and an associative query form (FOR-EACH).  This is a re-implementation for NeoGenera; see
;;;; docs/manual/statice-manual.md and docs/design/statice.md.
;;;;
;;;; Like the other tool kits, all code lives in package CL under an ST- prefix; the public names are aliases exported from the
;;;; STATICE, STATICE-TYPE, STATICE-UTILITIES and DBFS packages (60-st-toolkit.lisp).  Conditions and the few public variables are
;;;; created directly in those packages here, because users bind and handle them by their public names.
;;;;
;;;; Values.  Every attribute value has a LISP representation (what readers return and writers accept) and a STORED form (what lives
;;;; in a database record).  The stored form is an EQUAL-comparable datum: numbers, strings, characters, symbols, T/NIL, entity ids
;;;; (integers) for entity-typed attributes, ST-REF structures for entities inside untyped (T / ENTITY-HANDLE) values, vectors and
;;;; lists.  The null value is the unique object *ST-NULL*; it is a stored form but never a Lisp representation.

(in-package :cl)

;;; ---- packages ---------------------------------------------------------------------------------------------------------------------

(defvar *st-statice* (or (find-package "STATICE") (%make-package "STATICE" nil nil)))
(defvar *st-type-pkg* (or (find-package "STATICE-TYPE") (%make-package "STATICE-TYPE" nil nil)))
(defvar *st-utilities-pkg* (or (find-package "STATICE-UTILITIES") (%make-package "STATICE-UTILITIES" nil nil)))
(defvar *st-dbfs* (or (find-package "DBFS") (%make-package "DBFS" nil nil)))

;;; Genera's TIME package names the time types; Statice treats them as integers.
(let ((tp (or (find-package "TIME") (%make-package "TIME" nil nil))))
  (dolist (n '("UNIVERSAL-TIME" "TIME-INTERVAL" "TIME-INTERVAL-60THS")) (export (intern n tp) tp)))

(defun st-public (name &optional (package *st-statice*))
  "The exported symbol NAME of PACKAGE (created on demand)."
  (let ((s (intern name package))) (export s package) s))

;;; Public variables.  Their symbols are the variables themselves; internal code reads them through these accessors.
(defvar *st-restart-testing-symbol*
  (let ((s (st-public "*RESTART-TESTING*"))) (eval (list 'defvar s nil)) s))
(defvar *st-retry-limit-symbol*
  (let ((s (st-public "*TRANSACTION-RETRY-LIMIT*" *st-dbfs*))) (eval (list 'defvar s 100)) s))
(defvar *st-last-plan-symbol*
  (let ((s (st-public "*LAST-QUERY-PLAN*"))) (eval (list 'defvar s nil)) s))

(defun st-restart-testing () (symbol-value *st-restart-testing-symbol*))
(defun st-retry-limit () (symbol-value *st-retry-limit-symbol*))
(defun st-note-plan (plan) (setf (symbol-value *st-last-plan-symbol*) plan))

;;; ---- the null value ---------------------------------------------------------------------------------------------------------------

(defvar *st-null* (make-symbol "STATICE-NULL") "The stored form of the Statice null value.")
(defmacro st-null-p (x) `(eq ,x *st-null*))

;;; ---- error conditions -------------------------------------------------------------------------------------------------------------

(defun st-defcond (name parents slots &optional (package *st-statice*) report)
  "Define the condition NAME (a string) in PACKAGE with readers NAME-SLOT for each slot name; every symbol is exported."
  (let ((sym (intern name package)))
    (export sym package)
    (eval `(define-condition ,sym ,(mapcar (lambda (p) (if (symbolp p) p (intern p package))) parents)
             ,(mapcar (lambda (s)
                        (let ((reader (intern (concatenate 'string name "-" s) package)))
                          (export reader package)
                          (list (intern s package) :initarg (intern s :keyword) :initform nil :reader reader)))
                      slots)
             ,@(when report `((:report ,report)))))
    sym))

(st-defcond "FUNCTION-ERROR" '(error) '("MESSAGE") *st-statice*
            '(lambda (c stream) (write-string (or (slot-value c (find-symbol "MESSAGE" (find-package "STATICE"))) "Statice error") stream)))
(st-defcond "NOT-INSIDE-TRANSACTION" '("FUNCTION-ERROR") nil)
(st-defcond "NO-CURRENT-DATABASE" '("FUNCTION-ERROR") nil)
(st-defcond "DATABASE-DELETED" '("FUNCTION-ERROR") '("PATHNAME"))
(st-defcond "DATABASE-TERMINATED" '("FUNCTION-ERROR") nil)
(st-defcond "ENTITY-HANDLE-DELETED" '("FUNCTION-ERROR") '("ENTITY-HANDLE"))
(st-defcond "ENTITY-HANDLE-NOT-COMMITTED" '("FUNCTION-ERROR") '("ENTITY-HANDLE"))
(st-defcond "ENTITY-NOT-FOUND-IN-SET" '("FUNCTION-ERROR") '("ENTITY-HANDLE" "SET-OF-ENTITIES"))
(st-defcond "UNIQUENESS-VIOLATION" '("FUNCTION-ERROR") nil)
(st-defcond "FUNCTION-UNIQUENESS-VIOLATION" '("UNIQUENESS-VIOLATION") '("TYPE" "FUNCTION"))
(st-defcond "INDEX-UNIQUENESS-VIOLATION" '("UNIQUENESS-VIOLATION") '("TYPE" "FUNCTIONS"))
(st-defcond "NO-ENTITY-TYPE-NAMED" '("FUNCTION-ERROR") nil)
(st-defcond "NO-FUNCTION-NAMED" '("FUNCTION-ERROR") nil)
(st-defcond "SCHEMA-NOT-LOADED" '("FUNCTION-ERROR") '("PATHNAME" "SCHEMA-DESCRIPTION-NAME"))
(st-defcond "VALUE-NOT-A-SET" '("FUNCTION-ERROR") nil)
(st-defcond "WRONG-TYPE-ENTITY" '("FUNCTION-ERROR") '("ENTITY-HANDLE" "EXPECTED-TYPE"))
(st-defcond "SYMBOL-PACKAGE-NOT-FOUND" '("FUNCTION-ERROR") '("PACKAGE-NAME" "SYMBOL-NAME"))

;;; DBFS conditions: transaction aborts.  A RESTARTABLE-TRANSACTION-ABORT makes WITH-TRANSACTION start the transaction again.
(st-defcond "FILE-ALREADY-EXISTS" '(error) '("MESSAGE") *st-dbfs*
            '(lambda (c stream) (write-string (or (slot-value c (find-symbol "MESSAGE" (find-package "DBFS"))) "File already exists") stream)))
(st-defcond "TRANSACTION-ABORT" '(error) '("MESSAGE") *st-dbfs*
            '(lambda (c stream) (write-string (or (slot-value c (find-symbol "MESSAGE" (find-package "DBFS"))) "Transaction aborted") stream)))
(st-defcond "RESTARTABLE-TRANSACTION-ABORT" '("TRANSACTION-ABORT") nil *st-dbfs*)
(st-defcond "TRANSACTION-DEADLOCK" '("RESTARTABLE-TRANSACTION-ABORT") nil *st-dbfs*)
(st-defcond "TRANSACTION-CONFLICT" '("RESTARTABLE-TRANSACTION-ABORT") nil *st-dbfs*)
(st-defcond "RESTART-TEST-ABORT" '("RESTARTABLE-TRANSACTION-ABORT") nil *st-dbfs*)
(st-defcond "TRANSACTION-RETRY-LIMIT-EXCEEDED" '("TRANSACTION-ABORT") nil *st-dbfs*)

(defun st-class-symbol (name) "The condition symbol NAME of STATICE (or DBFS for the DBFS ones)."
  (or (find-symbol name *st-statice*) (find-symbol name *st-dbfs*)))

(defun st-error-with (class initargs fmt &rest args)
  "Signal the condition CLASS (a name string) with the formatted message and extra initargs."
  (let ((sym (st-class-symbol class)))
    (apply #'error sym :message (apply #'format nil fmt args) initargs)))

(defun st-error (class fmt &rest args)
  (apply #'st-error-with class nil fmt args))

;;; ---- string helpers ---------------------------------------------------------------------------------------------------------------

(defun st-cmp-numbers (a b) (cond ((< a b) -1) ((> a b) 1) (t 0)))

(defun st-cmp-strings (a b exact)
  "-1, 0 or 1 comparing strings A and B: by character code when EXACT, else ignoring case."
  (let ((la (length a)) (lb (length b)) (i 0))
    (loop
      (cond ((and (>= i la) (>= i lb)) (return 0))
            ((>= i la) (return -1))
            ((>= i lb) (return 1))
            (t (let ((x (char a i)) (y (char b i)))
                 (unless exact (setq x (char-downcase x) y (char-downcase y)))
                 (let ((cx (char-code x)) (cy (char-code y)))
                   (cond ((< cx cy) (return -1)) ((> cx cy) (return 1))))
                 (setq i (+ i 1))))))))

(defun st-string-fold (s) (string-downcase s))

;;; ---- references to entities inside untyped values -----------------------------------------------------------------------------------

(defstruct (st-ref (:constructor st-make-ref (id)) (:copier nil)) id)

;;; ---- the type system --------------------------------------------------------------------------------------------------------------

(defstruct (ptype (:copier nil))
  name              ; canonical upper-case name string, e.g. "INTEGER"
  spec              ; the specifier the user wrote
  kind              ; :integer :float :number :string :char :boolean :symbol :member :entity :any :vector :logical
  check             ; (lambda (v)) true when V is an acceptable Lisp value
  store             ; (lambda (v db)) the stored form of the Lisp value V
  fetch             ; (lambda (stored db)) the Lisp value of a stored form
  cmp               ; (lambda (a b exact)) -1/0/1 on stored forms, or NIL when the type has no ordering
  nil-ok            ; true when NIL is itself a legitimate (non-null) value of the type
  etype             ; for :entity, the entity type name symbol
  text-p)           ; true for strings and symbols: they have exact and regular comparison

(defvar *st-value-types* (make-hash-table :test 'equal)
  "User-defined value types from DEFINE-VALUE-TYPE: name string -> (based-on encode decode).")
(defvar *st-type-abbrevs* (make-hash-table :test 'equal)
  "Types from DEFINE-STATICE-TYPE: name string -> (kind lambda-list expansion-form).")

(defun st-type-head-name (spec)
  (let ((h (if (consp spec) (car spec) spec)))
    (and (symbolp h) (symbol-name h))))

(defun st-id-store (v db) (declare (ignore db)) v)

(defun st-simple-ptype (name spec kind check &key (store nil) (fetch nil) cmp nil-ok text-p)
  (make-ptype :name name :spec spec :kind kind :check check
              :store (or store (lambda (v db) (declare (ignore db)) v))
              :fetch (or fetch (lambda (s db) (declare (ignore db)) s))
              :cmp cmp :nil-ok nil-ok :text-p text-p))

(defun st-int-ptype (spec lo hi)
  (st-simple-ptype "INTEGER" spec :integer
                   (lambda (v) (and (integerp v) (or (null lo) (>= v lo)) (or (null hi) (<= v hi))))
                   :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers a b))))

(defun st-range-bound (x lower)
  "Interpret an INTEGER range bound: * is open, (n) is exclusive."
  (cond ((or (null x) (and (symbolp x) (string= (symbol-name x) "*"))) nil)
        ((consp x) (if lower (+ (car x) 1) (- (car x) 1)))
        (t x)))

(defun st-symbol-sort-key (s) (concatenate 'string (symbol-name s) " " (let ((p (symbol-package s))) (if p (package-name p) ""))))

(defun st-find-etype-name (spec)
  "SPEC as an entity type name symbol if it names a template entity type, else NIL (defined in 10-st-schema)."
  (and (symbolp spec) (fboundp 'st-template-etype) (funcall 'st-template-etype spec) spec))

(defun st-make-member-ptype (spec elements test)
  "Enumerated type over ELEMENTS: values are stored as the canonical element."
  (let ((canon (lambda (v) (find v elements :test test))))
    (st-simple-ptype "MEMBER" spec :member
                     (lambda (v) (and (member v elements :test test) t))
                     :store (lambda (v db) (declare (ignore db)) (funcall canon v))
                     :cmp (lambda (a b exact) (declare (ignore exact))
                            (st-cmp-numbers (or (position a elements :test test) -1) (or (position b elements :test test) -1)))
                     :nil-ok (and (member nil elements :test test) t))))

(defun st-parse-type (spec)
  "The PTYPE for the Statice type specifier SPEC.  Entity type names are resolved lazily."
  (let* ((name (st-type-head-name spec))
         (args (if (consp spec) (cdr spec) nil)))
    (unless name (st-error "FUNCTION-ERROR" "Not a Statice type specifier: ~S" spec))
    (let ((user (gethash name *st-value-types*))
          (abbrev (gethash name *st-type-abbrevs*)))
      (cond
        (user (st-parse-user-type name spec args user))
        (abbrev (st-parse-abbrev-type name spec args abbrev))
        ((string= name "INTEGER") (st-int-ptype spec (st-range-bound (first args) t) (st-range-bound (second args) nil)))
        ((string= name "MOD") (st-int-ptype spec 0 (- (first args) 1)))
        ((string= name "SIGNED-BYTE") (let ((n (or (first args) 32))) (st-int-ptype spec (- (expt 2 (- n 1))) (- (expt 2 (- n 1)) 1))))
        ((string= name "UNSIGNED-BYTE") (st-int-ptype spec 0 (- (expt 2 (or (first args) 32)) 1)))
        ((member name '("UNIVERSAL-TIME" "TIME-INTERVAL" "TIME-INTERVAL-60THS" "FIXNUM" "BIT") :test #'string=)
         (st-int-ptype spec (if (string= name "BIT") 0 nil) (if (string= name "BIT") 1 nil)))
        ((string= name "STRING")
         (st-simple-ptype "STRING" spec :string #'stringp
                          :store (lambda (v db) (declare (ignore db)) (copy-seq (coerce v 'simple-string)))
                          :cmp (lambda (a b exact) (st-cmp-strings a b exact)) :text-p t))
        ((string= name "LIMITED-STRING")
         (let ((n (first args)))
           (st-simple-ptype "LIMITED-STRING" spec :string (lambda (v) (and (stringp v) (<= (length v) n)))
                            :store (lambda (v db) (declare (ignore db)) (copy-seq (coerce v 'simple-string)))
                            :cmp (lambda (a b exact) (st-cmp-strings a b exact)) :text-p t)))
        ((or (string= name "CHARACTER") (string= name "STRING-CHAR"))
         (st-simple-ptype name spec :char (lambda (v) (and (characterp v) (/= (char-code v) 255)))
                          :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers (char-code a) (char-code b)))))
        ((string= name "BOOLEAN")
         (st-simple-ptype "BOOLEAN" spec :boolean (lambda (v) (or (eq v t) (eq v nil)))
                          :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers (if a 1 0) (if b 1 0))) :nil-ok t))
        ((or (string= name "SINGLE-FLOAT") (string= name "DOUBLE-FLOAT") (string= name "FLOAT") (string= name "SHORT-FLOAT") (string= name "LONG-FLOAT"))
         (st-simple-ptype name spec :float (lambda (v) (floatp v))
                          :store (lambda (v db) (declare (ignore db)) v)
                          :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers a b))))
        ((or (string= name "NUMBER") (string= name "REAL") (string= name "RATIONAL") (string= name "RATIO"))
         (st-simple-ptype name spec :number
                          (cond ((string= name "RATIONAL") #'rationalp) ((string= name "RATIO") #'rationalp)
                                ((string= name "REAL") #'realp) (t #'numberp))
                          :cmp (lambda (a b exact) (declare (ignore exact)) (if (and (realp a) (realp b)) (st-cmp-numbers a b) nil))))
        ((string= name "SYMBOL")
         (st-simple-ptype "SYMBOL" spec :symbol #'symbolp
                          :cmp (lambda (a b exact) (st-cmp-strings (st-symbol-sort-key a) (st-symbol-sort-key b) exact))
                          :nil-ok t :text-p t))
        ((string= name "MEMBER") (st-make-member-ptype spec args #'eql))
        ((string= name "MEMBER-SEQUENCE")
         (let* ((test-pos (position :test (rest args))) (test (if test-pos (nth (+ test-pos 2) args) nil)))
           (st-make-member-ptype spec (first args) (if test (if (symbolp test) (symbol-function test) test) #'equal))))
        ((string= name "ALIST-MEMBER")
         (let* ((alist (getf args :alist)) (values (mapcar #'cdr alist)))
           ;; the printed names are accepted as input too; the stored/returned value is the alist's value
           (st-make-member-ptype spec values #'equalp)))
        ((string= name "ENTITY-HANDLE")
         (st-simple-ptype "ENTITY-HANDLE" spec :entity (lambda (v) (st-entity-handle-p v))
                          :store (lambda (v db) (declare (ignore db)) (st-make-ref (st-handle-id v)))
                          :fetch (lambda (s db) (st-handle-for db (st-ref-id s)))
                          :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers (st-ref-id a) (st-ref-id b)))))
        ((or (string= name "T") (string= name "ALL-BUT-ENTITY") (string= name "LISP-OBJECT"))
         (let ((no-entity (string= name "ALL-BUT-ENTITY")))
           (st-simple-ptype name spec :any
                            (lambda (v) (and (st-readable-p v) (or (not no-entity) (not (st-contains-handle-p v)))))
                            :store (lambda (v db) (declare (ignore db)) (st-encode-refs v))
                            :fetch (lambda (s db) (st-decode-refs s db))
                            :nil-ok t)))
        ((string= name "VECTOR")
         (let* ((et (if (eq (first args) :element-type) (second args) (first args)))
                (bits (cond ((null et) 32)
                            ((and (symbolp et) (string= (symbol-name et) "FIXNUM")) 32)
                            ((and (consp et) (string= (symbol-name (car et)) "UNSIGNED-BYTE")) (second et))
                            (t (st-error "FUNCTION-ERROR" "Statice vector types need element type FIXNUM or (UNSIGNED-BYTE n): ~S" spec))))
                (hi (- (expt 2 bits) 1)))
           (st-simple-ptype "VECTOR" spec :vector
                            (lambda (v) (and (vectorp v) (not (stringp v)) (every (lambda (x) (and (integerp x) (<= 0 x hi))) v)))
                            :store (lambda (v db) (declare (ignore db)) (coerce v 'simple-vector))
                            :fetch (lambda (s db) (declare (ignore db)) (copy-seq s)))))
        ((member name '("AND" "OR" "NOT" "SATISFIES" "ARRAY" "ATOM" "COMMON" "COMPILED-FUNCTION" "CONS" "FUNCTION" "HASH-TABLE"
                        "INSTANCE" "LIST" "LOCATIVE" "PACKAGE" "RANDOM-STATE" "READTABLE" "SEQUENCE" "SIMPLE-ARRAY" "SIMPLE-VECTOR"
                        "STREAM" "STRUCTURE" "VALUES")
                 :test #'string=)
         (st-error "FUNCTION-ERROR" "The type ~S is not supported by Statice" spec))
        (t ;; an entity type (resolved lazily: the definition may come later)
         (let ((etype (if (symbolp spec) spec (car spec))))
           (st-simple-ptype name spec :entity
                            (lambda (v) (and (st-entity-handle-p v) (st-entity-handle-of-type-p v etype)))
                            :store (lambda (v db) (declare (ignore db)) (st-handle-id v))
                            :fetch (lambda (s db) (st-handle-for db s))
                            :cmp (lambda (a b exact) (declare (ignore exact)) (st-cmp-numbers a b)))))))))

(defun st-parse-type-entity (spec)
  "Like ST-PARSE-TYPE but with the entity type name recorded in the PTYPE."
  (let ((p (st-parse-type spec)))
    (when (and (eq (ptype-kind p) :entity) (not (string= (ptype-name p) "ENTITY-HANDLE")))
      (setf (ptype-etype p) (if (symbolp spec) spec (car spec))))
    p))

;;; ---- untyped values: entity handles inside T values ---------------------------------------------------------------------------------

(defun st-contains-handle-p (v)
  (cond ((st-entity-handle-p v) t)
        ((consp v) (or (st-contains-handle-p (car v)) (st-contains-handle-p (cdr v))))
        ((and (vectorp v) (not (stringp v))) (some #'st-contains-handle-p v))
        (t nil)))

(defun st-encode-refs (v)
  (cond ((st-entity-handle-p v) (st-make-ref (st-handle-id v)))
        ((consp v) (cons (st-encode-refs (car v)) (st-encode-refs (cdr v))))
        ((and (vectorp v) (not (stringp v))) (map 'simple-vector #'st-encode-refs v))
        ((stringp v) (copy-seq v))
        (t v)))

(defun st-decode-refs (v db)
  (cond ((st-ref-p v) (st-handle-for db (st-ref-id v)))
        ((consp v) (cons (st-decode-refs (car v) db) (st-decode-refs (cdr v) db)))
        ((and (vectorp v) (not (stringp v))) (map 'simple-vector (lambda (x) (st-decode-refs x db)) v))
        ((stringp v) (copy-seq v))
        (t v)))

(defun st-readable-p (v)
  "True when V can be stored by the T type: numbers, characters, strings, symbols, lists and vectors of such, with no cycles."
  (let ((budget 100000))
    (labels ((ok (x)
               (setq budget (- budget 1))
               (cond ((< budget 0) nil)
                     ((or (numberp x) (characterp x) (stringp x) (symbolp x)) t)
                     ((st-entity-handle-p x) t)
                     ((consp x) (and (ok (car x)) (ok (cdr x))))
                     ((and (vectorp x) (not (stringp x))) (every #'ok x))
                     (t nil))))
      (ok v))))

;;; ---- user-defined value types -------------------------------------------------------------------------------------------------------

(defun st-parse-user-type (name spec args user)
  "A logical type built on another: values are encoded to the underlying type's values and decoded back."
  (let* ((based-on (funcall (first user) spec args))
         (base (st-parse-type based-on))
         (encode (second user)) (decode (third user)) (check (fourth user)))
    (make-ptype :name name :spec spec :kind :logical
                :check (lambda (v) (if check (and (funcall check v spec) t)
                                       (if encode t (funcall (ptype-check base) v))))
                :store (lambda (v db) (funcall (ptype-store base) (if encode (funcall encode v spec) v) db))
                :fetch (lambda (s db) (let ((u (funcall (ptype-fetch base) s db))) (if decode (funcall decode u spec) u)))
                :cmp (ptype-cmp base) :nil-ok (ptype-nil-ok base) :text-p (ptype-text-p base) :etype (ptype-etype base))))

(defun st-define-value-type (name based-on encode decode check)
  "Register NAME (a symbol) as a logical value type.  BASED-ON is a function of (spec args) returning the underlying type
specifier; ENCODE and DECODE are functions of (value spec) or NIL; CHECK optionally tests acceptable Lisp values."
  (setf (gethash (symbol-name name) *st-value-types*) (list based-on encode decode check))
  name)

(defun st-typep (v spec)
  "A permissive TYPEP over Statice and presentation type specifiers, including AND, OR, NOT, SATISFIES and MEMBER."
  (let* ((name (st-type-head-name spec)) (args (if (consp spec) (cdr spec) nil)))
    (cond ((null name) nil)
          ((string= name "AND") (every (lambda (s) (st-typep v s)) args))
          ((string= name "OR") (some (lambda (s) (st-typep v s)) args))
          ((string= name "NOT") (not (st-typep v (first args))))
          ((string= name "SATISFIES") (and (funcall (first args) v) t))
          ((gethash name *st-type-abbrevs*)
           (st-typep v (st-expand-abbrev name spec args (gethash name *st-type-abbrevs*))))
          (t (let ((p (st-parse-type-entity spec)))
               (and (funcall (ptype-check p) v) t))))))

(defun st-expand-abbrev (name spec args abbrev)
  (declare (ignore name spec))
  (let ((fn (second abbrev)))
    (funcall fn args)))

(defun st-parse-abbrev-type (name spec args abbrev)
  "A type defined with DEFINE-STATICE-TYPE: stored like the first Statice-known component of its expansion, checked by all of it."
  (let* ((exp (st-expand-abbrev name spec args abbrev))
         (storage (if (and (consp exp) (string= (st-type-head-name exp) "AND")) (second exp) exp))
         (base (st-parse-type-entity storage)))
    (make-ptype :name name :spec spec :kind (ptype-kind base)
                :check (lambda (v) (st-typep v exp))
                :store (ptype-store base) :fetch (ptype-fetch base) :cmp (ptype-cmp base)
                :nil-ok (ptype-nil-ok base) :etype (ptype-etype base) :text-p (ptype-text-p base))))

(defun st-define-abbrev (name kind fn)
  (setf (gethash (symbol-name name) *st-type-abbrevs*) (list kind fn))
  name)

;;; ---- comparing stored values --------------------------------------------------------------------------------------------------------

(defun st-compare-stored (ptype a b exact)
  "-1, 0 or 1 comparing the stored forms A and B (neither null), or NIL if the type has no ordering."
  (let ((cmp (ptype-cmp ptype)))
    (and cmp (funcall cmp a b exact))))

(defun st-equal-stored (ptype a b exact)
  "True when the stored values A and B are equal for PTYPE (exactly, or ignoring case for text types)."
  (let ((c (ptype-cmp ptype)))
    (cond ((and c (or exact (ptype-text-p ptype))) (eql (funcall c a b exact) 0))
          (c (eql (funcall c a b exact) 0))
          (t (equal a b)))))
