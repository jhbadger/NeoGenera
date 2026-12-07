;;;; 22-zil-subrs.lisp -- the ZIL Tool Kit: the MDL built-in SUBRs and FSUBRs.
;;;;
;;;; Control (COND, AND, OR, PROG, REPEAT, BIND, RETURN, AGAIN, MAPF, MAPR), definition (DEFINE, DEFMAC, FUNCTION),
;;;; values (SET, SETG, LVAL, GVAL, ...), arithmetic and comparison, structures (NTH, REST, PUT, LENGTH, ...), types
;;;; (TYPE, CHTYPE, NEWTYPE, DECL?, ...), atoms and oblists (SPNAME, PARSE, LOOKUP, INSERT, MOBLIST), strings, output
;;;; (PRINC, PRIN1, CRLF) and DEFSTRUCT.  The ZIL definitions (ROUTINE, OBJECT, ...) are in 30-zil-model.lisp.

(in-package :cl)

;;; ---- structures ---------------------------------------------------------------------------------------------------------

(defun %zil-check-index (x n len)
  (unless (and (integerp n) (<= 1 n len)) (%zil-error "index ~A out of range for ~A" n (zil-unparse x))))

(defun zil-length (x)
  (cond ((listp x) (length x))
        ((or (stringp x) (vectorp x)) (length x))
        ((zobj-p x) (zil-length (zobj-value x)))
        ((ztable-p x) (length (ztable-elements x)))
        (t (%zil-error "LENGTH: not a structure: ~A" (zil-unparse x)))))

(defun zil-nth (x n)
  "Element N (from 1) of the structure X."
  (cond ((listp x) (let ((c (nthcdr (1- n) x))) (unless (and (>= n 1) (consp c)) (%zil-check-index x n (length x))) (car c)))
        ((stringp x) (%zil-check-index x n (length x)) (char x (1- n)))
        ((vectorp x) (%zil-check-index x n (length x)) (aref x (1- n)))
        ((zobj-p x) (zil-nth (zobj-value x) n))
        ((ztable-p x) (%zil-check-index x n (length (ztable-elements x))) (aref (ztable-elements x) (1- n)))
        (t (%zil-error "NTH: not a structure: ~A" (zil-unparse x)))))

(defun zil-put (x n v)
  "Set element N (from 1) of the structure X to V; returns X."
  (cond ((listp x) (let ((c (nthcdr (1- n) x))) (unless (and (>= n 1) (consp c)) (%zil-check-index x n (length x))) (setf (car c) v)))
        ((stringp x) (%zil-check-index x n (length x)) (setf (char x (1- n)) v))
        ((vectorp x) (%zil-check-index x n (length x)) (setf (aref x (1- n)) v))
        ((zobj-p x) (zil-put (zobj-value x) n v))
        ((ztable-p x) (%zil-check-index x n (length (ztable-elements x))) (setf (aref (ztable-elements x) (1- n)) v))
        (t (%zil-error "PUT: not a structure: ~A" (zil-unparse x))))
  x)

(defun zil-rest (x &optional (n 1))
  "The structure X without its first N elements (sharing its elements)."
  (cond ((listp x) (when (> n (length x)) (%zil-error "REST: ~D is more than the length of ~A" n (zil-unparse x))) (nthcdr n x))
        ((or (stringp x) (vectorp x))
         (when (> n (length x)) (%zil-error "REST: ~D is more than the length of ~A" n (zil-unparse x)))
         (if (= n 0) x (make-array (- (length x) n) :displaced-to x :displaced-index-offset n
                                                    :element-type (array-element-type x))))
        ((zobj-p x) (let ((pt (zil-primtype-of x)))
                      (if (eq pt +za-list+) (zil-rest (zobj-value x) n) (%zobj (zobj-type x) (zil-rest (zobj-value x) n)))))
        (t (%zil-error "REST: not a structure: ~A" (zil-unparse x)))))

(defun zil-structured-p (x)
  (or (listp x) (stringp x) (vectorp x) (ztable-p x)
      (and (zobj-p x) (member (zil-primtype-of x) (list +za-list+ +za-vector+ +za-uvector+ +za-string+ +za-table+)))))

(defun zil-empty-p (x) (= (zil-length x) 0))

(defun zil-equal (a b)
  "MDL =?: structural equality."
  (cond ((eql a b) t)
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (consp a) (consp b)) (and (= (length a) (length b)) (every #'zil-equal a b)))
        ((and (%zil-vector-p a) (%zil-vector-p b)) (and (= (length a) (length b)) (every #'zil-equal a b)))
        ((and (zobj-p a) (zobj-p b)) (and (eq (zobj-type a) (zobj-type b)) (zil-equal (zobj-value a) (zobj-value b))))
        ((and (characterp a) (characterp b)) (char= a b))
        (t nil)))

(defun %zil-variable-form-p (x)
  "X is ,ATOM or .ATOM."
  (and (zil-form-p x) (let ((v (zobj-value x)))
                        (and (= (length v) 2) (zatom-p (first v)) (zatom-p (second v))
                             (member (zatom-name (first v)) '("GVAL" "LVAL") :test #'string=)))))

(defun zil-eq (a b)
  "MDL ==?: the same object (numbers, characters and atoms by value). Two ,X (or .X) of the same atom are the same too:
Infocom's MULTIFROB, behind The Lurking Horror's VERB?, asks <==? .X ',PRSA> of a ,PRSA read elsewhere."
  (or (eql a b) (and (stringp a) (stringp b) (= (length a) 0) (= (length b) 0))
      (and (zil-false-p a) (zil-false-p b) (null (zobj-value a)) (null (zobj-value b)))
      (and (%zil-variable-form-p a) (%zil-variable-form-p b) (zil-equal a b))))

;;; ---- types and CHTYPE --------------------------------------------------------------------------------------------------

(defun %zil-type-atom (x)
  (cond ((zatom-p x) x) ((stringp x) (zil-atom x)) (t (%zil-error "a type name expected, not ~A" (zil-unparse x)))))

(defun %zil-primvalue (x)
  "X's value as an object of its primitive type."
  (cond ((zobj-p x) (zobj-value x))
        ((characterp x) (char-code x))
        (t x)))

(defun zil-chtype (x type)
  "X with the type TYPE (an atom), which must have the same primitive type."
  (let* ((type (%zil-type-atom type)) (ti (zatom-type type)))
    (unless ti (%zil-error "CHTYPE: ~A is not a type" (zatom-name type)))
    (let ((v (%zil-primvalue x)) (pt (ztype-primtype ti)))
      (cond ((eq type +za-list+) (if (listp v) v (%zil-error "CHTYPE: ~A is not a LIST" (zil-unparse x))))
            ((eq type +za-vector+) (if (vectorp v) v (coerce (zil-structure-list v) 'simple-vector)))
            ((eq type +za-string+) v)
            ((eq type +za-fix+) (if (characterp x) (char-code x) v))
            ((eq type +za-character+) (code-char v))
            ((eq type +za-atom+) (if (and (consp v) (member (zil-type-of x) (list +za-lval+ +za-gval+))) (second v) v))
            ((eq type +za-table+) v)
            ((and (eq pt +za-vector+) (listp v)) (%zobj type (coerce v 'simple-vector)))
            ((and (eq pt +za-list+) (vectorp v) (not (stringp v))) (%zobj type (coerce v 'list)))
            (t (%zobj type v))))))

(setq *zil-chtype-hook* (lambda (x ty) (zil-chtype x ty)))

(defun zil-applicable-p (x)
  (or (zsubr-p x) (zil-type-is x +za-function+) (zil-type-is x +za-macro+) (integerp x) (zil-type-is x +za-offset+)
      (and (zobj-p x) (zatom-type (zobj-type x)) (ztype-applier (zatom-type (zobj-type x))) t)))

(defun zil-decl-match-p (x decl)
  "True when the MDL object X matches the DECL (a type name, <OR ...>, <PRIMTYPE ...>, 'value or <type elements...>)."
  (cond ((zatom-p decl)
         (let ((n (zatom-name decl)))
           (cond ((string= n "ANY") t)
                 ((string= n "STRUCTURED") (zil-structured-p x))
                 ((string= n "APPLICABLE") (zil-applicable-p x))
                 ((string= n "BOOLEAN") (or (zil-false-p x) (eq x +za-t+)))
                 ((string= n "LOCATIVE") nil)
                 ((zatom-type decl) (eq (zil-type-of x) decl))
                 (t (let ((g (zatom-gval decl)))          ; a type defined by PUT-DECL / an alias
                      (if (and (not (eq g +zunbound+)) (not (zatom-p g))) (zil-decl-match-p x g) nil))))))
        ((zil-form-p decl)
         (let* ((items (zobj-value decl)) (head (first items)))
           (cond ((eq head +za-quote+) (zil-equal x (second items)))
                 ((and (zatom-p head) (string= (zatom-name head) "OR")) (some (lambda (d) (zil-decl-match-p x d)) (rest items)))
                 ((and (zatom-p head) (string= (zatom-name head) "AND")) (every (lambda (d) (zil-decl-match-p x d)) (rest items)))
                 ((and (zatom-p head) (string= (zatom-name head) "NOT")) (not (zil-decl-match-p x (second items))))
                 ((and (zatom-p head) (string= (zatom-name head) "PRIMTYPE")) (eq (zil-primtype-of x) (second items)))
                 (t (and (zil-decl-match-p x head) (zil-structured-p x) (%zil-decl-match-elements (zil-structure-list x) (rest items)))))))
        ((zil-segment-p decl)                       ; !<...>: the same as the form, but the structure must be all used
         (zil-decl-match-p x (%zobj +za-form+ (zobj-value decl))))
        (t t)))

(defun %zil-decl-match-elements (elems decls)
  (dolist (d decls t)
    (cond ((%zil-vector-p d)                       ; [REST d ...], [n d ...]
           (let ((count (aref d 0)) (ds (coerce (subseq d 1) 'list)))
             (if (and (zatom-p count) (member (zatom-name count) '("REST" "OPT" "OPTIONAL") :test #'string=))
                 (if (string= (zatom-name count) "REST")
                     (loop while elems do (dolist (e ds) (when (null elems) (return)) (unless (zil-decl-match-p (pop elems) e) (return-from %zil-decl-match-elements nil))))
                     (dolist (e ds) (when elems (unless (zil-decl-match-p (pop elems) e) (return-from %zil-decl-match-elements nil)))))
                 (dotimes (i count) (dolist (e ds) (unless (and elems (zil-decl-match-p (pop elems) e)) (return-from %zil-decl-match-elements nil)))))))
          (t (unless (and elems (zil-decl-match-p (pop elems) d)) (return nil))))))

(def-zsubr "TYPE" (x) (zil-type-of x))
(def-zsubr "PRIMTYPE" (x) (zil-primtype-of x))
(def-zsubr "TYPEPRIM" (x) (let ((ti (zatom-type (%zil-type-atom x)))) (if ti (ztype-primtype ti) +zfalse+)))
(def-zsubr "TYPE?" (x &rest types) (let ((ty (zil-type-of x))) (or (find ty types) +zfalse+)))
(def-zsubr "CHTYPE" (x type) (zil-chtype x type))
(def-zsubr "VALID-TYPE?" (x) (zil-bool (zatom-type (%zil-type-atom x))))
(def-zsubr "NEWTYPE" (name primtype &optional decl)
  (let* ((pt (zatom-type primtype)) (ti (%zil-deftype name (if pt (ztype-primtype pt) primtype))))
    (setf (ztype-decl ti) decl) name))
(def-zsubr "APPLYTYPE" (type &optional (how nil how-p))
  (let ((ti (zatom-type type))) (if how-p (progn (setf (ztype-applier ti) how) type) (or (ztype-applier ti) +zfalse+))))
(def-zsubr "EVALTYPE" (type &optional (how nil how-p))
  (let ((ti (zatom-type type))) (if how-p (progn (setf (ztype-evaluator ti) how) type) (or (ztype-evaluator ti) +zfalse+))))
(def-zsubr "PRINTTYPE" (type &optional (how nil how-p))
  (let ((ti (zatom-type type))) (if how-p (progn (setf (ztype-printer ti) how) type) (or (ztype-printer ti) +zfalse+))))
(def-zsubr "ALLTYPES" () (coerce (reverse *zil-types*) 'simple-vector))
(def-zsubr "STRUCTURED?" (x) (zil-bool (zil-structured-p x)))
(def-zsubr "APPLICABLE?" (x) (zil-bool (zil-applicable-p x)))
(def-zsubr "DECL?" (x decl) (zil-bool (zil-decl-match-p x decl)))
(def-zsubr ("GDECL" "PUT-DECL") (&rest args) (declare (ignore args)) +za-t+)
(def-zfsubr ("DECL-CHECK" "GDECL" "MANIFEST" "UNMANIFEST" "SPECIAL-CHECK" "SPECIAL-MODE") (args) (declare (ignore args)) +za-t+)
(def-zsubr "OFFSET" (n type &optional decl) (declare (ignore decl)) (%zobj +za-offset+ (vector n type)))
(def-zsubr "INDEX" (off) (aref (zobj-value off) 0))

;;; ---- control -----------------------------------------------------------------------------------------------------------

(def-zfsubr "QUOTE" (args) (first args))

(def-zfsubr "COND" (clauses)
  (dolist (c clauses +zfalse+)
    (when (consp c)
      (let ((v (zil-eval (first c))))
        (when (zil-true-p v)
          (return (if (rest c) (%zil-progn (rest c)) v)))))))

(def-zfsubr "AND" (args) (let ((v +za-t+)) (dolist (a args v) (setq v (zil-eval a)) (when (zil-false-p v) (return v)))))
(def-zfsubr "OR" (args) (let ((v +zfalse+)) (dolist (a args v) (setq v (zil-eval a)) (when (zil-true-p v) (return v)))))
(def-zsubr "NOT" (x) (zil-bool (zil-false-p x)))
(def-zsubr "AND?" (&rest args) (let ((v +za-t+)) (dolist (a args v) (setq v a) (when (zil-false-p a) (return a)))))
(def-zsubr "OR?" (&rest args) (dolist (a args +zfalse+) (when (zil-true-p a) (return a))))

(defun %zil-prog (args repeat-p activation-p)
  "PROG, REPEAT and BIND: <PROG [name] (bindings) body...>."
  (let ((name (when (zatom-p (first args)) (pop args))) (bindings (pop args)) (frame *zenv*) (aux nil))
    (dolist (b (if (listp bindings) bindings (zil-structure-list bindings)))
      (cond ((stringp b) (setq aux t))
            (t (multiple-value-bind (atom quoted default has-default) (%zparam-name b)
                 (declare (ignore quoted))
                 (let ((v (if has-default (let ((*zenv* frame)) (zil-eval default)) +zunbound+)))
                   (setq frame (acons atom v frame)))))))
    (let ((*zenv* frame))
      (flet ((run () (if repeat-p (loop (%zil-progn args)) (%zil-progn args))))
        (if (or activation-p name)
            (%with-zil-activation (act)
              (when name (setq *zenv* (acons name act *zenv*)))
              (run))
            (run))))))

(def-zfsubr "PROG" (args) (%zil-prog args nil t))
(def-zfsubr "REPEAT" (args) (%zil-prog args t t))
(def-zfsubr "BIND" (args) (%zil-prog args nil nil))
(def-zsubr "RETURN" (&optional (value +za-t+) act) (zil-return value act))
(def-zsubr "AGAIN" (&optional act) (zil-again act))
(def-zsubr "EVAL" (x &optional env) (if (zenv-p env) (let ((*zenv* (zenv-bindings env))) (zil-eval x)) (zil-eval x)))
(def-zsubr "APPLY" (f &rest args) (zil-apply f args))
(def-zsubr "EXPAND" (x) (if (and (zil-form-p x) (zatom-p (first (zobj-value x)))
                                 (zil-type-is (zatom-gval (first (zobj-value x))) +za-macro+))
                            (zil-expand-macro (zatom-gval (first (zobj-value x))) (rest (zobj-value x)))
                            (zil-eval x)))
(def-zsubr "ERROR" (&rest args) (%zil-error "~{~A~^ ~}" (mapcar #'zil-unparse args)))
(def-zsubr "WARN" (&rest args) (format *error-output* "~&[ZIL warning: ~{~A~^ ~}]~%" (mapcar (lambda (a) (zil-unparse a nil)) args)) +za-t+)
(def-zfsubr "FUNCTION" (args) (%zil-make-function args))
(def-zsubr "CLOSURE" (f &rest atoms)
  (let ((frame (mapcar (lambda (a) (cons a (zil-lval a))) atoms)))
    (lambda (&rest args) (let ((*zenv* (append frame *zenv*))) (zil-apply f args)))))
(def-zsubr "ENVIRONMENT" () (%make-zenv *zenv*))
(def-zsubr "LEGAL?" (x) (zil-bool (or (not (zact-p x)) (zact-live x))))

(defun %zil-define (args macro-p)
  (let* ((name (let ((n (pop args))) (if (zatom-p n) n (zil-eval n))))
         (f (%zil-make-function args)))
    (zil-setg name (if macro-p (%zobj +za-macro+ (list f)) f))
    name))

(def-zfsubr ("DEFINE" "DEFINE20") (args) (%zil-define args nil))
(def-zfsubr "DEFMAC" (args) (%zil-define args t))

;;; MAPF and MAPR: <MAPF final function structures...>.  MAPRET returns several values (or none) from one step, MAPSTOP
;;; also stops, MAPLEAVE leaves the map with a value without calling the final function.
(defvar *zil-map-tag* nil)

(defun %zil-map (final fn structs rests-p)
  (let ((tag (list :map)) (collected nil) (last +zfalse+) (lists (mapcar #'zil-structure-list structs)))
    (let ((leave
            (catch tag
              (loop
                (when (and structs (some #'null lists)) (return))
                (let* ((args (if rests-p
                                 (mapcar (lambda (s l) (if (listp s) l (zil-rest s (- (zil-length s) (length l))))) structs lists)
                                 (mapcar #'first lists)))
                       (outcome (let ((*zil-map-tag* tag))
                                  (catch (cdr tag) (list :one (zil-apply fn args))))))
                  (setq lists (mapcar #'rest lists))
                  (ecase (first outcome)
                    (:one (setq last (second outcome)) (push last collected))
                    (:ret (dolist (v (second outcome)) (push v collected)) (setq last (car (last (second outcome)))))
                    (:stop (dolist (v (second outcome)) (push v collected)) (return)))))
              nil)))
      (cond (leave (car leave))
            ((zil-false-p final) (if collected last +zfalse+))
            (t (zil-apply final (nreverse collected)))))))

(def-zsubr "MAPF" (final fn &rest structs) (%zil-map final fn structs nil))
(def-zsubr "MAPR" (final fn &rest structs) (%zil-map final fn structs t))
(defun %zil-map-check (who) (unless *zil-map-tag* (%zil-error "~A outside MAPF or MAPR" who)) *zil-map-tag*)
(def-zsubr "MAPRET" (&rest vals) (throw (cdr (%zil-map-check "MAPRET")) (list :ret vals)))
(def-zsubr "MAPSTOP" (&rest vals) (throw (cdr (%zil-map-check "MAPSTOP")) (list :stop vals)))
(def-zsubr "MAPLEAVE" (&optional (v +za-t+)) (throw (%zil-map-check "MAPLEAVE") (list v)))

;;; ---- values ------------------------------------------------------------------------------------------------------------

(defun %zil-env-arg (env) (if (zenv-p env) (zenv-bindings env) *zenv*))
(def-zsubr "SET" (atom v &optional env) (let ((*zenv* (%zil-env-arg env))) (zil-set atom v)))
(def-zsubr "SETG" (atom v) (zil-setg atom v))
(def-zsubr ("SETG20" "SETG-IF-NEW") (atom v) (unless (zil-gassigned-p atom) (zil-setg atom v)) atom)
(def-zsubr "LVAL" (atom &optional env) (let ((*zenv* (%zil-env-arg env))) (zil-lval atom)))
(def-zsubr "GVAL" (atom) (zil-gval atom))
(def-zsubr "VALUE" (atom) (if (zil-assigned-p atom) (zil-lval atom) (zil-gval atom)))
(def-zsubr "ASSIGNED?" (atom &optional env) (let ((*zenv* (%zil-env-arg env))) (zil-bool (zil-assigned-p atom))))
(def-zsubr "BOUND?" (atom &optional env) (let ((*zenv* (%zil-env-arg env))) (zil-bool (or (zil-lval-cell atom) (not (eq (zatom-lval atom) +zunbound+))))))
(def-zsubr ("GASSIGNED?" "GBOUND?") (atom) (zil-bool (zil-gassigned-p atom)))
(def-zsubr "GUNASSIGN" (atom) (setf (zatom-gval atom) +zunbound+) atom)
(def-zsubr "UNASSIGN" (atom) (zil-set atom +zunbound+) atom)
(def-zsubr "MAKE-GVAL" (atom) (%zform +za-gval+ atom))
(def-zsubr ("PUTPROP" "PUT-ASSOC") (x indicator &optional (v nil v-p))
  (let ((a (if (zatom-p x) x (%zil-error "PUTPROP: only atoms have properties here, not ~A" (zil-unparse x)))))
    (if (or (not v-p) (zil-false-p v))
        (setf (zatom-props a) (remove indicator (zatom-props a) :key #'car :test #'eq))
        (let ((cell (assoc indicator (zatom-props a) :test #'eq)))
          (if cell (setf (cdr cell) v) (push (cons indicator v) (zatom-props a)))))
    x))
(defun zil-getprop (x indicator)
  (let ((cell (and (zatom-p x) (assoc indicator (zatom-props x) :test #'eq)))) (if cell (cdr cell) +zfalse+)))
(def-zsubr ("GETPROP" "GET-ASSOC") (x indicator &optional default)
  (let ((v (zil-getprop x indicator))) (if (and (zil-false-p v) default) (zil-eval default) v)))

;;; ---- arithmetic and comparison ---------------------------------------------------------------------------------------

(defun %zil-num (x who) (cond ((integerp x) x) ((characterp x) (char-code x)) ((floatp x) x)
                              (t (%zil-error "~A: a number expected, not ~A" who (zil-unparse x)))))
(defun %zil-nums (xs who) (mapcar (lambda (x) (%zil-num x who)) xs))

(def-zsubr "+" (&rest xs) (apply #'+ (%zil-nums xs "+")))
(def-zsubr "-" (&rest xs) (let ((n (%zil-nums xs "-"))) (if n (apply #'- n) 0)))
(def-zsubr "*" (&rest xs) (apply #'* (%zil-nums xs "*")))
(def-zsubr "/" (&rest xs)
  (let ((n (%zil-nums xs "/")))
    (cond ((null n) 1)
          ((some #'floatp n) (apply #'/ (mapcar #'float n)))
          (t (let ((v (first n))) (dolist (d (rest n) v)
                                    (when (zerop d) (%zil-error "division by zero"))
                                    (setq v (truncate v d))))))))
(def-zsubr "MOD" (a b) (when (zerop b) (%zil-error "division by zero")) (mod (%zil-num a "MOD") b))
(def-zsubr "REM" (a b) (when (zerop b) (%zil-error "division by zero")) (rem (%zil-num a "REM") b))
(def-zsubr "MIN" (&rest xs) (apply #'min (%zil-nums xs "MIN")))
(def-zsubr "MAX" (&rest xs) (apply #'max (%zil-nums xs "MAX")))
(def-zsubr "ABS" (x) (abs (%zil-num x "ABS")))
(def-zsubr "1+" (x) (1+ (%zil-num x "1+")))
(def-zsubr "1-" (x) (1- (%zil-num x "1-")))
(def-zsubr "FIX" (x) (values (truncate (%zil-num x "FIX"))))
(def-zsubr "FLOAT" (x) (float (%zil-num x "FLOAT")))
(def-zsubr ("ORB" "BOR") (&rest xs) (apply #'logior (%zil-nums xs "ORB")))
(def-zsubr ("ANDB" "BAND") (&rest xs) (if xs (apply #'logand (%zil-nums xs "ANDB")) -1))
(def-zsubr "XORB" (&rest xs) (apply #'logxor (%zil-nums xs "XORB")))
(def-zsubr "EQVB" (&rest xs) (apply #'logeqv (%zil-nums xs "EQVB")))
(def-zsubr "LSH" (x n) (ash (%zil-num x "LSH") n))
(def-zsubr "ASH" (x n) (ash (%zil-num x "ASH") n))
(def-zsubr "RANDOM" (&optional (n 32767)) (1+ (random (max 1 n))))

(defmacro %def-zcompare (names op)
  `(def-zsubr ,names (a b) (zil-bool (,op (%zil-num a ,(if (listp names) (first names) names)) (%zil-num b "compare")))))
(%def-zcompare ("L?" "LESS?") <)
(%def-zcompare ("G?" "GRTR?") >)
(%def-zcompare "L=?" <=)
(%def-zcompare "G=?" >=)
(def-zsubr "0?" (x) (zil-bool (and (numberp x) (zerop x))))
(def-zsubr "1?" (x) (zil-bool (eql x 1)))
(def-zsubr "=?" (a b) (zil-bool (zil-equal a b)))
(def-zsubr "N=?" (a b) (zil-bool (not (zil-equal a b))))
(def-zsubr "==?" (a b) (zil-bool (zil-eq a b)))
(def-zsubr "N==?" (a b) (zil-bool (not (zil-eq a b))))

;;; ---- structures ---------------------------------------------------------------------------------------------------------

(def-zsubr "NTH" (x &optional (n 1)) (zil-nth x n))
(def-zsubr "REST" (x &optional (n 1)) (zil-rest x n))
(def-zsubr "PUT" (x n v) (zil-put x n v))
(def-zsubr "PUTREST" (x tail) (unless (consp x) (%zil-error "PUTREST: not a non-empty LIST")) (setf (cdr x) (zil-structure-list tail)) x)
(def-zsubr "LENGTH" (x) (zil-length x))
(def-zsubr "LENGTH?" (x n) (let ((l (zil-length x))) (if (<= l n) l +zfalse+)))
(def-zsubr "EMPTY?" (x) (zil-bool (zil-empty-p x)))
(def-zsubr "BACK" (x &optional (n 1))
  (if (and (arrayp x) (array-displacement x))
      (multiple-value-bind (base off) (array-displacement x)
        (let ((new (- off n))) (if (= new 0) base (make-array (- (length base) new) :displaced-to base :displaced-index-offset new
                                                                                    :element-type (array-element-type base)))))
      (%zil-error "BACK: ~A has nothing before it" (zil-unparse x))))
(def-zsubr "TOP" (x) (if (and (arrayp x) (array-displacement x)) (nth-value 0 (array-displacement x)) x))
(def-zsubr "LIST" (&rest xs) xs)
(def-zsubr "VECTOR" (&rest xs) (coerce xs 'simple-vector))
(def-zsubr "UVECTOR" (&rest xs) (%zobj +za-uvector+ (coerce xs 'simple-vector)))
(def-zsubr "TUPLE" (&rest xs) xs)
(def-zsubr "FORM" (&rest xs) (%zobj +za-form+ xs))
(def-zsubr "CONS" (a b) (cons a (zil-structure-list b)))
(def-zsubr "ILIST" (n &optional init) (loop repeat n collect (if init (zil-eval init) +zfalse+)))
(def-zsubr ("IVECTOR" "IUVECTOR") (n &optional init) (coerce (loop repeat n collect (if init (zil-eval init) +zfalse+)) 'simple-vector))
(def-zsubr "ISTRING" (n &optional init)
  (let ((s (make-string n :initial-element #\Space)))
    (when init (dotimes (i n) (setf (char s i) (let ((c (zil-eval init))) (if (integerp c) (code-char c) c)))))
    s))
(def-zsubr "MEMQ" (x s) (let ((l (zil-structure-list s)))
                          (loop for tail on l when (zil-eq x (car tail)) do (return (if (listp s) tail (zil-rest s (- (length l) (length tail)))))
                                finally (return +zfalse+))))
(def-zsubr "MEMBER" (x s) (let ((l (zil-structure-list s)))
                            (loop for tail on l when (zil-equal x (car tail)) do (return (if (listp s) tail (zil-rest s (- (length l) (length tail)))))
                                  finally (return +zfalse+))))
(def-zsubr "SUBSTRUC" (x &optional (start 0) count dest)
  (declare (ignore dest))
  (let* ((l (zil-structure-list x)) (part (subseq l start (if count (+ start count) (length l)))))
    (cond ((stringp x) (coerce part 'string)) ((listp x) part) ((vectorp x) (coerce part 'simple-vector))
          ((zobj-p x) (zil-chtype (if (listp (zobj-value x)) part (coerce part 'simple-vector)) (zobj-type x)))
          (t part))))
(def-zsubr "REVERSE" (x) (if (listp x) (reverse x) (reverse x)))
(def-zsubr "SORT" (pred s &rest more)
  (declare (ignore more))
  (let* ((l (copy-list (zil-structure-list s)))
         (sorted (sort l (if (zil-false-p pred)
                             (lambda (a b) (if (and (realp a) (realp b)) (< a b) (string< (zil-unparse a nil) (zil-unparse b nil))))
                             (lambda (a b) (zil-true-p (zil-apply pred (list a b))))))))
    (cond ((vectorp s) (replace s sorted) s) ((listp s) sorted) (t s))))

;;; ---- atoms, strings and oblists ---------------------------------------------------------------------------------------

(def-zsubr ("SPNAME" "PNAME") (a) (copy-seq (zatom-name a)))
(def-zsubr "ATOM" (name) (%make-zatom name name))
(def-zsubr "PARSE" (text &rest more)
  (declare (ignore more))
  (let ((x (zil-read-from-string text))) (if x (first x) (%zil-error "PARSE: nothing in ~S" text))))
(def-zsubr "LPARSE" (text &rest more) (declare (ignore more)) (zil-read-from-string text))
(def-zsubr "UNPARSE" (x) (zil-unparse x))
(def-zsubr "ASCII" (x) (if (characterp x) (char-code x) (code-char x)))

(defun %zil-string-piece (x)
  (cond ((stringp x) x) ((characterp x) (string x)) ((zatom-p x) (zatom-name x)) ((integerp x) (string (code-char x)))
        ((listp x) (apply #'concatenate 'string (mapcar #'%zil-string-piece x)))
        ((zobj-p x) (%zil-string-piece (zobj-value x)))
        (t (zil-unparse x nil))))
(def-zsubr "STRING" (&rest xs) (apply #'concatenate 'string (mapcar #'%zil-string-piece xs)))
(def-zsubr "STRCOMP" (a b) (cond ((string< a b) -1) ((string= a b) 0) (t 1)))
(def-zsubr "UPPERCASE" (s) (string-upcase s))
(def-zsubr "LOWERCASE" (s) (string-downcase s))

(def-zsubr "MOBLIST" (name &optional size) (declare (ignore size)) (%zil-oblist-of (if (stringp name) (zil-atom name) name)))
(def-zsubr "OBLIST?" (a) (if (zatom-p a) (let ((k (zatom-key a)) (p (search "!-" (zatom-key a))))
                                          (if p (%zil-oblist-of (zil-atom (subseq k (+ p 2)))) (%zil-oblist-of (zil-atom "INITIAL"))))
                             +zfalse+))
(def-zsubr "LOOKUP" (name ol) (or (%zil-oblist-lookup name ol) +zfalse+))
(def-zsubr "INSERT" (name ol)
  (let ((pname (if (zatom-p name) (zatom-name name) name)))
    (when (%zil-oblist-lookup pname ol) (%zil-error "INSERT: ~A is already in the oblist" pname))
    (%zil-oblist-insert pname ol)))
(def-zsubr "REMOVE" (name &optional ol)
  (let ((pname (if (zatom-p name) (zatom-name name) name)))
    (if ol (progn (remhash pname (zoblist-atoms ol)) name) name)))
(def-zsubr "ROOT" () (%zil-oblist-of (zil-atom "ROOT")))

;;; ---- output (at compile time) ------------------------------------------------------------------------------------------

(defvar *zil-compile-output* nil "Where PRINC and friends write while a ZIL program is being read (default *standard-output*).")
(defun %zil-out () (or *zil-compile-output* *standard-output*))
(def-zsubr "PRINC" (x &rest ch) (declare (ignore ch)) (zil-print x (%zil-out) nil) x)
(def-zsubr "PRIN1" (x &rest ch) (declare (ignore ch)) (zil-print x (%zil-out) t) x)
(def-zsubr "PRINT" (x &rest ch) (declare (ignore ch)) (terpri (%zil-out)) (zil-print x (%zil-out) t) (write-char #\Space (%zil-out)) x)
(def-zsubr ("CRLF" "TERPRI") (&rest ch) (declare (ignore ch)) (terpri (%zil-out)) +za-t+)
(def-zsubr "PRINTSTRING" (s &rest ch) (declare (ignore ch)) (write-string s (%zil-out)) s)
(def-zsubr ("GC-MON" "BLOAT" "GC" "ZSTR-ON" "ZSTR-OFF" "TIME" "FLOAD-TIME" "SNAME" "CHECKPOINT" "DEFAULTS-DEFINED"
            "PUT-PURE-HERE" "NEVER-ZAP-TO-SOURCE-DIRECTORY?" "ASK-FOR-PICTURE-FILE?" "SUPPRESS-WARNINGS?"
            "FREQUENT-WORDS?" "LONG-WORDS?" "BEGIN-SEGMENT" "END-SEGMENT" "DEFINE-SEGMENT" "PICFILE" "SET-SOURCE-INFO"
            "ENDLOAD" "TELL-TOKENS-DEFINED" "PRIMTYPE-C" "TYPE-C" "FILE-FLAGS" "DELAY-DEFINITION" "ORDER-OBJECTS?"
            "ORDER-TREE?" "ORDER-FLAGS?" "ZIP-OPTIONS" "FUNNY-GLOBALS?" "CHRSET" "LANGUAGE")
    (&rest args) (if args (first args) +za-t+))
(def-zsubr "SET-SOURCE-INFO" (x &rest more) (declare (ignore more)) x)

;;; ---- reader macros --------------------------------------------------------------------------------------------------------

(def-zsubr "MAKE-PREFIX-MACRO" (ch fn)
  (let ((c (if (characterp ch) ch (char (%zil-string-piece ch) 0))))
    (setf *zil-prefix-macros* (acons c fn (remove c *zil-prefix-macros* :key #'car)))
    ch))

;;; ---- DEFSTRUCT -------------------------------------------------------------------------------------------------------
;;; <DEFSTRUCT NAME base-type-or-options (FIELD decl [options])...> makes the type NAME, an accessor OFFSET for each field,
;;; and the constructor MAKE-NAME, called as <MAKE-NAME 'FIELD value ...>, <MAKE-NAME value ...> or <MAKE-NAME 'NAME obj
;;; 'FIELD value ...> (which changes OBJ).

(defun %zil-defstruct-constructor (name fields)
  (lambda (args)
    (let* ((n (length fields)) (obj nil) (vals (make-array n :initial-element +zfalse+)) (args args))
      (flet ((quoted-atom (f) (and (zil-form-p f) (eq (first (zobj-value f)) +za-quote+) (zatom-p (second (zobj-value f)))
                                   (second (zobj-value f)))))
        (when (and args (eq (quoted-atom (first args)) name))
          (setq obj (zil-eval (second args)) args (cddr args)))
        (if (and args (quoted-atom (first args)))
            (loop while args
                  do (let* ((f (quoted-atom (pop args))) (i (position f fields)))
                       (unless i (%zil-error "MAKE-~A: no field ~A" (zatom-name name) (and f (zatom-name f))))
                       (if obj (zil-put obj (1+ i) (zil-eval (pop args))) (setf (aref vals i) (zil-eval (pop args))))))
            (loop for a in args for i from 0 do (setf (aref vals i) (zil-eval a))))
        (or obj (%zobj name vals))))))

(defun %zil-quoted-atom (f)
  (and (zil-form-p f) (eq (first (zobj-value f)) +za-quote+) (zatom-p (second (zobj-value f))) (second (zobj-value f))))

(defun %zil-struct-options (list)
  "The plist of a DEFSTRUCT option list such as ('NTH GETB) ('PUT PUTB) ('START-OFFSET 0), or 'OFFSET 2 'NTH ZGET."
  (let ((out nil))
    (loop while list
          do (let ((x (pop list)))
               (cond ((and (consp x) (%zil-quoted-atom (first x))) (setf (getf out (intern (zatom-name (%zil-quoted-atom (first x))) :keyword)) (second x)))
                     ((%zil-quoted-atom x) (setf (getf out (intern (zatom-name (%zil-quoted-atom x)) :keyword)) (pop list))))))
    out))

(defun %zil-table-struct-constructor (name fields)
  "MAKE-name for a structure kept in a game table: <MAKE-name 'name table 'FIELD value ...> stores into TABLE; without
'name it makes a new table."
  (lambda (args)
    (let ((obj nil))
      (when (and args (eq (%zil-quoted-atom (first args)) name)) (setq obj (zil-eval (second args)) args (cddr args)))
      (unless obj
        (setq obj (zil-eval (%zform (zil-atom "ITABLE") (1+ (reduce #'max fields :key #'second :initial-value 0)) 0))))
      (loop while args
            do (let* ((fa (%zil-quoted-atom (pop args))) (f (assoc fa fields)))
                 (unless f (%zil-error "MAKE-~A: no field ~A" (zatom-name name) (and fa (zatom-name fa))))
                 (zil-eval (%zform (fourth f) (%zil-quote-if-needed obj) (second f) (%zil-quote-if-needed (zil-eval (pop args)))))))
      obj)))

(def-zfsubr "DEFSTRUCT" (args)
  (let* ((name (pop args)) (base (pop args))
         (table-p (or (and (zatom-p base) (string= (zatom-name base) "TABLE"))
                      (and (consp base) (zatom-p (first base)) (string= (zatom-name (first base)) "TABLE"))))
         (field-specs (remove-if-not (lambda (f) (or (consp f) (zatom-p f))) args))
         (fields (mapcar (lambda (f) (if (consp f) (first f) f)) field-specs)))
    (cond (table-p
           (let* ((opts (and (consp base) (%zil-struct-options (rest base))))
                  (nth-op (or (getf opts :nth) (zil-atom "ZGET"))) (put-op (or (getf opts :put) (zil-atom "ZPUT")))
                  (start (or (getf opts :start-offset) 1))
                  (recs (loop for spec in field-specs for i from 0
                              collect (let* ((fo (and (consp spec) (%zil-struct-options (cddr spec))))
                                             (off (getf fo :offset (+ start i))))
                                        (list (if (consp spec) (first spec) spec)
                                              (if (integerp off) off (zil-eval off))
                                              (or (getf fo :nth) nth-op) (or (getf fo :put) put-op))))))
             (dolist (r recs)
               (let ((r r))
                 (zil-setg (first r)
                           (%zobj +za-macro+
                                  (list (lambda (args)
                                          (if (cdr args)
                                              (%zform (fourth r) (first args) (second r) (second args))
                                              (%zform (third r) (first args) (second r)))))))))
             (%zil-register-subr (format nil "MAKE-~A" (zatom-name name)) (%zil-table-struct-constructor name recs) t)))
          (t
           (%zil-deftype name +za-vector+)
           (loop for f in fields for i from 1 do (zil-setg f (%zobj +za-offset+ (vector i name))))
           (%zil-register-subr (format nil "MAKE-~A" (zatom-name name)) (%zil-defstruct-constructor name fields) t)))
    (setf *zil-builtins* (remove (format nil "MAKE-~A" (zatom-name name)) *zil-builtins* :test #'string=))
    name))

;;; An OFFSET applied to one argument is NTH, to two is PUT.
(defun %zil-apply-offset (off args)
  (let ((n (aref (zobj-value off) 0)))
    (if (cdr args) (zil-put (first args) n (second args)) (zil-nth (first args) n))))

(let ((ti (zatom-type +za-offset+)))
  (setf (ztype-applier ti) (lambda (off &rest args) (%zil-apply-offset off args))))
