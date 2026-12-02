;;;; 66-ansi.lisp -- standard Common Lisp operators, variables and types that were missing (found by `make ansi-test`).
;;;;
;;;; Grouped by the chapter of the standard they belong to.  Functions that already existed are not redefined here, even
;;;; where they lack some standard keywords; see docs/ANSI-TEST.md for those.

(in-package :cl)

;;; ---- types (CLHS 4, 12, 13, 21) ----------------------------------------------------------------------------------

(deftype boolean () '(member nil t))
(deftype bit () '(integer 0 1))
(deftype mod (n) `(integer 0 (,n)))
(deftype signed-byte (&optional (size '*))
  (if (eq size '*) 'integer `(integer ,(- (expt 2 (- size 1))) ,(- (expt 2 (- size 1)) 1))))
(deftype unsigned-byte (&optional (size '*))
  (if (eq size '*) '(integer 0 *) `(integer 0 ,(- (expt 2 size) 1))))
(deftype base-char () 'character)                       ; every character is a base character here
(deftype standard-char () '(and character (satisfies standard-char-p)))
(deftype extended-char () '(and character (not character)))
(deftype base-string (&optional (size '*)) (if (eq size '*) 'string `(string ,size)))
(deftype simple-base-string (&optional (size '*)) (if (eq size '*) 'simple-string `(simple-string ,size)))
(deftype file-stream () '(satisfies %file-stream-p))
(deftype string-stream () '(satisfies %string-stream-p))

(defun %file-stream-p (x)
  (if (or (member (%stream-kind x) '(:input-file :output-file :io-file)) (and (eq (%stream-kind x) :closed) (%stream-info x))) t nil))
(defun %string-stream-p (x) (if (member (%stream-kind x) '(:string-input :string-output)) t nil))

(defun simple-string-p (x)
  "True when X is a simple string: a string without a fill pointer that is neither adjustable nor displaced."
  (and (stringp x) (typep x 'simple-array) (not (array-has-fill-pointer-p x)) (not (adjustable-array-p x))
       (null (array-displacement x))))

(defun upgraded-complex-part-type (typespec &optional environment)
  "The type of the parts of a complex number whose parts are of type TYPESPEC: complex numbers here hold any real."
  (declare (ignore environment))
  (if (subtypep typespec 'float) 'double-float 'real))

;;; ---- evaluation and compilation (CLHS 3) -------------------------------------------------------------------------

(defun constantp (form &optional environment)
  "True when FORM, evaluated, always gives the same value: a self-evaluating object, a constant variable or a QUOTE form."
  (declare (ignore environment))
  (cond ((symbolp form) (or (keywordp form) (null form) (eq form t) (and (%constant-p form) (boundp form))))
        ((consp form) (and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))))
        (t t)))

(defconstant lambda-list-keywords
  (if (boundp 'lambda-list-keywords) (symbol-value 'lambda-list-keywords) '(&allow-other-keys &aux &body &environment &key &optional &rest &whole))
  "The lambda-list keywords this system recognises.")
(defconstant lambda-parameters-limit 1000000 "Upper bound on the number of parameters in a lambda list.")
(defconstant multiple-values-limit 256 "Upper bound on the number of values a form can return.")

(defvar *macroexpand-hook* 'funcall "The function MACROEXPAND-1 calls macro functions through.")
(defvar *compile-file-pathname* nil "During COMPILE-FILE, the pathname of the file being compiled.")
(defvar *compile-file-truename* nil "During COMPILE-FILE, the truename of the file being compiled.")
(defvar *compile-print* nil "The default of COMPILE-FILE's :PRINT argument.")
(defvar *compile-verbose* nil "The default of COMPILE-FILE's :VERBOSE argument.")
(defvar *load-print* nil "The default of LOAD's :PRINT argument.")
(defvar *load-truename* nil "During LOAD, the truename of the file being loaded.")
(defvar *break-on-signals* nil "A type: SIGNAL enters the debugger, before any handler runs, for a condition of this type.")

(defun compiler-macro-function (name &optional environment)
  "The compiler macro function of NAME, or NIL.  This compiler records compiler macros but does not expand them."
  (declare (ignore environment))
  (get (if (consp name) (cadr name) name) (if (consp name) '%setf-compiler-macro '%compiler-macro)))
(defun (setf compiler-macro-function) (function name &optional environment)
  (declare (ignore environment))
  (%put (if (consp name) (cadr name) name) (if (consp name) '%setf-compiler-macro '%compiler-macro) function)
  function)
(defmacro define-compiler-macro (name lambda-list &body body)
  "Define a compiler macro for NAME (a function name).  It is recorded, and COMPILER-MACRO-FUNCTION returns it, but
the compiler does not use it, which the standard allows."
  (let ((form (gensym "FORM")) (env (gensym "ENV")))
    `(progn
       (setf (compiler-macro-function ',name)
             (lambda (,form ,env)
               (declare (ignore ,env))
               (destructuring-bind ,(%strip-whole lambda-list form)
                   (if (and (eq (car ,form) 'funcall) (consp (cadr ,form)) (eq (car (cadr ,form)) 'function))
                       (cddr ,form) (cdr ,form))
                 ,@body)))
       ',name)))
(defun %strip-whole (lambda-list form)
  ;; &whole w names the whole form: turn it into an &aux binding so DESTRUCTURING-BIND sees only the arguments
  (if (eq (car lambda-list) '&whole)
      (append (cddr lambda-list) (list '&aux (list (cadr lambda-list) form)))
      lambda-list))

(defmacro define-symbol-macro (symbol expansion)
  "Define SYMBOL as a global symbol macro: here the symbol becomes a special variable holding the value of EXPANSION
when it is first read, which differs from the standard when EXPANSION has side effects or is a place."
  `(progn (%put ',symbol '%symbol-macro ',expansion)
          (unless (boundp ',symbol) (setf (symbol-value ',symbol) ,expansion))
          ',symbol))

(defmacro with-compilation-unit ((&rest options) &body body)
  "Run BODY; warnings are not deferred to the end of the unit in this system."
  (declare (ignore options))
  `(progn ,@body))

(defun compile-file-pathname (input-file &key output-file &allow-other-keys)
  "The pathname COMPILE-FILE would write for INPUT-FILE."
  (if output-file (pathname output-file) (make-pathname :type "nfasl" :defaults (pathname input-file))))

;;; ---- places (CLHS 5) ---------------------------------------------------------------------------------------------

(defun get-setf-expansion (place &optional environment)
  "The five values describing how to read and write PLACE: temporaries, their value forms, store variables, the storing
form and the reading form."
  (declare (ignore environment))
  (let* ((parts (%place-parts place)) (store (gensym "NEW")))
    (values (mapcar #'car (car parts)) (mapcar #'cadr (car parts)) (list store)
            (funcall (caddr parts) store) (cadr parts))))

(defmacro define-setf-expander (access-fn lambda-list &body body)
  "Define how SETF and the other place macros treat (ACCESS-FN ...): BODY returns the five values of GET-SETF-EXPANSION."
  (let ((place (gensym "PLACE")) (env (gensym "ENV")) (envvar nil) (ll nil))
    (do ((l lambda-list (cdr l))) ((null l))                 ; take &environment out of the lambda list
      (if (eq (car l) '&environment) (progn (setq envvar (cadr l)) (setq l (cdr l))) (push (car l) ll)))
    `(progn
       (%put ',access-fn '%setf-expander
             (lambda (,place ,env)
               (declare (ignorable ,env))
               (let (,@(when envvar `((,envvar ,env))))
                 (destructuring-bind ,(%strip-whole (nreverse ll) place) (cdr ,place) ,@body))))
       ',access-fn)))

(defmacro define-modify-macro (name lambda-list function &optional documentation)
  "Define NAME as a macro (NAME place . LAMBDA-LIST) that stores (FUNCTION place-value . arguments) into the place."
  (let ((place (gensym "PLACE")) (fixed nil) (rest nil) (in-rest nil))
    (dolist (x lambda-list)
      (cond ((eq x '&optional))
            ((eq x '&rest) (setq in-rest t))
            (in-rest (setq rest x))
            (t (push (if (consp x) (car x) x) fixed))))
    `(defmacro ,name (,place ,@lambda-list)
       ,@(when documentation (list documentation))
       (%modify-macro-expansion ,place ',function (list* ,@(reverse fixed) ,rest)))))
(defun %modify-macro-expansion (place function args)
  (let ((parts (%place-parts place)))
    (list 'let* (car parts) (funcall (caddr parts) (list* function (cadr parts) args)))))

(defmacro ccase (keyplace &rest clauses)
  "Like ECASE, but the error offers a STORE-VALUE restart that stores a new value into KEYPLACE and tries again."
  (let ((tag (gensym "CCASE")) (v (gensym)))
    `(block ,tag
       (loop
         (restart-case
             (return-from ,tag
               (case ,keyplace ,@clauses
                 (t (error 'type-error :datum ,keyplace
                                       :expected-type '(member ,@(mapcan (lambda (c) (let ((k (car c))) (if (listp k) (copy-list k) (list k)))) clauses))))))
           (store-value (,v) :report "Store a new value and try again." :interactive (lambda () (list (eval (read))))
             (setf ,keyplace ,v)))))))

(defmacro ctypecase (keyplace &rest clauses)
  "Like ETYPECASE, but the error offers a STORE-VALUE restart that stores a new value into KEYPLACE and tries again."
  (let ((tag (gensym "CTYPECASE")) (v (gensym)))
    `(block ,tag
       (loop
         (restart-case
             (return-from ,tag
               (typecase ,keyplace ,@clauses
                 (t (error 'type-error :datum ,keyplace :expected-type '(or ,@(mapcar #'car clauses))))))
           (store-value (,v) :report "Store a new value and try again." :interactive (lambda () (list (eval (read))))
             (setf ,keyplace ,v)))))))

(defmacro loop-finish ()
  "Inside LOOP, end the iteration and run the FINALLY clauses (LOOP binds it locally; this global one is an error)."
  '(error "LOOP-FINISH used outside of LOOP"))

;;; ---- conses (CLHS 14) --------------------------------------------------------------------------------------------

(defmacro %define-cxr (name path)
  ;; PATH: the letters between C and R, applied right to left
  (let ((x (gensym)) (v (gensym)))
    (labels ((body (letters) (if (null letters) x (list (if (char= (car letters) #\A) 'car 'cdr) (body (cdr letters))))))
      (let ((letters (coerce (string path) 'list)))
        `(progn (defun ,name (,x) ,(format nil "The ~A of X." name) ,(body letters))
                (defun (setf ,name) (,v ,x)
                  (,(if (char= (car letters) #\A) 'rplaca 'rplacd) ,(body (cdr letters)) ,v) ,v))))))
(%define-cxr caaaar "AAAA") (%define-cxr caaadr "AAAD") (%define-cxr caadar "AADA") (%define-cxr caaddr "AADD")
(%define-cxr cadaar "ADAA") (%define-cxr cadadr "ADAD") (%define-cxr caddar "ADDA") (%define-cxr cdaaar "DAAA")
(%define-cxr cdaadr "DAAD") (%define-cxr cdadar "DADA") (%define-cxr cdaddr "DADD") (%define-cxr cddaar "DDAA")
(%define-cxr cddadr "DDAD")

(defun seventh (list) "The seventh element of LIST." (nth 6 list))
(defun eighth (list) "The eighth element of LIST." (nth 7 list))
(defun ninth (list) "The ninth element of LIST." (nth 8 list))
(defun tenth (list) "The tenth element of LIST." (nth 9 list))
(defun (setf seventh) (v list) (setf (nth 6 list) v))
(defun (setf eighth) (v list) (setf (nth 7 list) v))
(defun (setf ninth) (v list) (setf (nth 8 list) v))
(defun (setf tenth) (v list) (setf (nth 9 list) v))

(defun mapl (function list &rest lists)
  "Call FUNCTION on LIST and the other LISTS, then on their successive CDRs, until one runs out; return LIST."
  (do ((ls (cons list lists) (mapcar #'cdr ls)))
      ((some #'atom ls) list)
    (apply function ls)))

(defun %satisfies (item x key test test-not)
  ;; the two-argument test of the sequence and list functions, applied to ITEM and (KEY X)
  (let ((y (if key (funcall key x) x)))
    (cond (test (funcall test item y))
          (test-not (not (funcall test-not item y)))
          (t (eql item y)))))
(defun %key (key x) (if key (funcall key x) x))

(defun assoc-if-not (predicate alist &key key)
  "The first pair of ALIST whose car (through KEY) does not satisfy PREDICATE."
  (dolist (p alist nil) (when (and p (not (funcall predicate (%key key (car p))))) (return p))))
(defun rassoc-if (predicate alist &key key)
  "The first pair of ALIST whose cdr (through KEY) satisfies PREDICATE."
  (dolist (p alist nil) (when (and p (funcall predicate (%key key (cdr p)))) (return p))))
(defun rassoc-if-not (predicate alist &key key)
  "The first pair of ALIST whose cdr (through KEY) does not satisfy PREDICATE."
  (dolist (p alist nil) (when (and p (not (funcall predicate (%key key (cdr p))))) (return p))))

(defun get-properties (plist indicators)
  "Three values: the first indicator of PLIST that is in INDICATORS, its value, and the tail of PLIST it starts; or NILs."
  (do ((l plist (cddr l))) ((null l) (values nil nil nil))
    (when (member (car l) indicators :test #'eq) (return (values (car l) (cadr l) l)))))

(defun %subst-tree (new pred tree key)
  (labels ((walk (x) (cond ((funcall pred (%key key x)) new)
                           ((consp x) (let ((a (walk (car x))) (d (walk (cdr x))))
                                        (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
                           (t x))))
    (walk tree)))
(defun %nsubst-tree (new pred tree key)
  (labels ((walk (x) (cond ((funcall pred (%key key x)) new)
                           ((consp x) (setf (car x) (walk (car x)) (cdr x) (walk (cdr x))) x)
                           (t x))))
    (walk tree)))

(defun subst-if (new predicate tree &key key)
  "A copy of TREE with every subtree that satisfies PREDICATE (through KEY) replaced by NEW."
  (%subst-tree new predicate tree key))
(defun subst-if-not (new predicate tree &key key)
  "A copy of TREE with every subtree that does not satisfy PREDICATE (through KEY) replaced by NEW."
  (%subst-tree new (complement predicate) tree key))
(defun nsubst (new old tree &key key test test-not)
  "Destructively replace every subtree of TREE that matches OLD (through KEY, TEST, TEST-NOT) by NEW."
  (%nsubst-tree new (lambda (y) (%satisfies old y nil test test-not)) tree key))
(defun nsubst-if (new predicate tree &key key)
  "Destructively replace every subtree of TREE that satisfies PREDICATE by NEW."
  (%nsubst-tree new predicate tree key))
(defun nsubst-if-not (new predicate tree &key key)
  "Destructively replace every subtree of TREE that does not satisfy PREDICATE by NEW."
  (%nsubst-tree new (complement predicate) tree key))
(defun nsublis (alist tree &key key test test-not)
  "Destructively replace the subtrees of TREE that match a key of ALIST by the corresponding value."
  (labels ((find-pair (x) (%sublis-pair alist x key test test-not))
           (walk (x) (let ((p (find-pair x)))
                       (cond (p (cdr p))
                             ((consp x) (setf (car x) (walk (car x)) (cdr x) (walk (cdr x))) x)
                             (t x)))))
    (walk tree)))

(defun %in-set (x list key test test-not)
  (dolist (y list nil) (when (%satisfies (%key key x) y key test test-not) (return t))))
(defun nunion (list-1 list-2 &key key test test-not)
  "The union of LIST-1 and LIST-2 (which may be destroyed)."
  (let ((r list-2))
    (dolist (x list-1) (unless (%in-set x list-2 key test test-not) (push x r)))
    r))
(defun nintersection (list-1 list-2 &key key test test-not)
  "The intersection of LIST-1 (which may be destroyed) and LIST-2."
  (let ((r nil)) (dolist (x list-1) (when (%in-set x list-2 key test test-not) (push x r))) (nreverse r)))
(defun nset-difference (list-1 list-2 &key key test test-not)
  "The elements of LIST-1 (which may be destroyed) that are not in LIST-2."
  (let ((r nil)) (dolist (x list-1) (unless (%in-set x list-2 key test test-not) (push x r))) (nreverse r)))
(defun set-exclusive-or (list-1 list-2 &key key test test-not)
  "The elements that are in exactly one of LIST-1 and LIST-2."
  (let ((r nil))
    (dolist (x list-1) (unless (%in-set x list-2 key test test-not) (push x r)))
    (dolist (y list-2)                              ; the test sees an element of LIST-1 first
      (unless (dolist (x list-1 nil) (when (%satisfies (%key key x) y key test test-not) (return t))) (push y r)))
    (nreverse r)))
(defun nset-exclusive-or (list-1 list-2 &key key test test-not)
  "The elements that are in exactly one of LIST-1 and LIST-2 (which may both be destroyed)."
  (set-exclusive-or list-1 list-2 :key key :test test :test-not test-not))

;;; ---- sequences (CLHS 17) -----------------------------------------------------------------------------------------

(defun %expand-type (type)
  ;; expand DEFTYPEs until the head is not one
  (loop (let* ((h (if (consp type) (car type) type)) (d (and (symbolp h) (get h '%deftype))))
          (if (and d (not (memq h '(base-string simple-base-string))))
              (setq type (apply d (if (consp type) (cdr type) nil)))
              (return type)))))

(defun %sequence-type (type)
  "(values kind element-type length) for a sequence type specifier: KIND is :LIST or :VECTOR."
  (let* ((type (%expand-type type)) (h (if (consp type) (car type) type)) (args (if (consp type) (cdr type) nil))
         (star (lambda (x) (if (eq x '*) nil x))))
    (case h
      ((list sequence) (values :list nil nil))
      ((cons) (values :list :cons nil))
      ((null) (values :list nil 0))
      ((simple-vector) (values :vector t (funcall star (car args))))
      ((vector) (values :vector (if (or (null args) (eq (car args) '*)) t (car args)) (funcall star (cadr args))))
      ((string simple-string base-string simple-base-string) (values :vector 'character (funcall star (car args))))
      ((bit-vector simple-bit-vector) (values :vector 'bit (funcall star (car args))))
      ((array simple-array)
       (let ((dims (cadr args)))
         (unless (or (eql dims 1) (and (consp dims) (null (cdr dims))))
           (error 'type-error :datum type :expected-type 'sequence))
         (values :vector (if (or (null args) (eq (car args) '*)) t (car args)) (and (consp dims) (funcall star (car dims))))))
      (t (error 'type-error :datum type :expected-type '(or list vector))))))

(defun make-sequence (result-type size &key (initial-element nil ie-p))
  "A new sequence of type RESULT-TYPE and length SIZE, filled with INITIAL-ELEMENT."
  (multiple-value-bind (kind etype len) (%sequence-type result-type)
    (when (and len (/= len size)) (error 'type-error :datum size :expected-type `(integer ,len ,len)))
    (if (eq kind :list)
        (progn (when (and (eq etype :cons) (zerop size)) (error 'type-error :datum size :expected-type '(integer 1)))
               (make-list size :initial-element initial-element))
        (if ie-p
            (make-array size :element-type etype :initial-element initial-element)
            (make-array size :element-type etype)))))

(defun %coerce-result (items result-type)
  ;; the list ITEMS as a sequence of RESULT-TYPE
  (let ((r (make-sequence result-type (length items))))
    (if (listp r) items (progn (replace r items) r))))

(defun map-into (result-sequence function &rest sequences)
  "Store (FUNCTION elements...) into RESULT-SEQUENCE for as many elements as the shortest sequence has; return it.  A
fill pointer is ignored while storing and then set to the number of elements stored."
  (let* ((cap (if (and (vectorp result-sequence) (array-has-fill-pointer-p result-sequence))
                  (array-dimension result-sequence 0)
                  (length result-sequence)))
         (n (reduce #'min (mapcar #'length sequences) :initial-value cap))
         (lists (mapcar (lambda (s) (if (listp s) s (coerce s 'list))) sequences)))
    (when (and (vectorp result-sequence) (array-has-fill-pointer-p result-sequence))
      (setf (fill-pointer result-sequence) cap))
    (if (listp result-sequence)
        (do ((l result-sequence (cdr l)) (i 0 (+ i 1))) ((>= i n))
          (setf (car l) (apply function (mapcar (lambda (s) (nth i s)) lists))))
        (dotimes (i n)
          (setf (aref result-sequence i) (apply function (mapcar #'car lists)))
          (setq lists (mapcar #'cdr lists))))
    (when (and (vectorp result-sequence) (array-has-fill-pointer-p result-sequence))
      (setf (fill-pointer result-sequence) n))
    result-sequence))

(defun merge (result-type sequence-1 sequence-2 predicate &key key)
  "Merge the sorted SEQUENCE-1 and SEQUENCE-2 into a sequence of RESULT-TYPE, stably: on ties the element of SEQUENCE-1
comes first."
  (let ((a (coerce sequence-1 'list)) (b (coerce sequence-2 'list)) (r nil))
    (loop (cond ((null a) (setq r (revappend r b)) (return))
                ((null b) (setq r (revappend r a)) (return))
                ((funcall predicate (%key key (car b)) (%key key (car a))) (push (pop b) r))
                (t (push (pop a) r))))
    (%coerce-result r result-type)))

(defun %seq-indexes (seq pred start end count from-end key)
  ;; the indexes of the elements of SEQ between START and END that satisfy PRED, at most COUNT of them (the last ones
  ;; with FROM-END), in increasing order
  (let ((idx nil) (i 0) (end (or end (length seq))))
    (when (or (< start 0) (> end (length seq)) (> start end)) (error "Bad bounds ~S and ~S for a sequence of length ~S" start end (length seq)))
    (dolist (x (if (listp seq) seq (coerce seq 'list)))
      (when (and (>= i start) (< i end) (funcall pred (%key key x))) (push i idx))
      (setq i (+ i 1)))
    (setq idx (nreverse idx))
    (when (and count (< count (length idx)))
      (setq idx (if from-end (last idx (max count 0)) (subseq idx 0 (max count 0)))))
    idx))

(defun %substitute (new pred seq start end count from-end key destructive)
  (let ((idx (%seq-indexes seq pred start end count from-end key)))
    (cond (destructive
           (if (listp seq)
               (let ((i 0)) (do ((l seq (cdr l))) ((null idx)) (when (= i (car idx)) (setf (car l) new) (pop idx)) (setq i (+ i 1))))
               (dolist (i idx) (setf (aref seq i) new)))
           seq)
          ((listp seq)
           (let ((i 0) (r nil))
             (dolist (x seq) (push (if (and idx (= i (car idx))) (progn (pop idx) new) x) r) (setq i (+ i 1)))
             (nreverse r)))
          (t (let ((v (make-array (length seq) :element-type (array-element-type seq))))
               (replace v seq)
               (dolist (i idx) (setf (aref v i) new))
               v)))))

(defun %item-pred (item test test-not) (lambda (y) (%satisfies item y nil test test-not)))

(defun substitute (new old sequence &key from-end test test-not (start 0) end count key)
  "A copy of SEQUENCE with the elements that match OLD (through KEY, TEST or TEST-NOT) replaced by NEW: only between
START and END, at most COUNT of them (the last ones with FROM-END)."
  (%substitute new (%item-pred old test test-not) sequence start end count from-end key nil))
(defun substitute-if (new predicate sequence &key from-end (start 0) end count key)
  "A copy of SEQUENCE with the elements that satisfy PREDICATE replaced by NEW (see SUBSTITUTE for the keywords)."
  (%substitute new predicate sequence start end count from-end key nil))
(defun substitute-if-not (new predicate sequence &key from-end (start 0) end count key)
  "A copy of SEQUENCE with the elements that do not satisfy PREDICATE replaced by NEW."
  (%substitute new (complement predicate) sequence start end count from-end key nil))
(defun nsubstitute (new old sequence &key from-end test test-not (start 0) end count key)
  "Like SUBSTITUTE, but SEQUENCE itself is changed and returned."
  (%substitute new (%item-pred old test test-not) sequence start end count from-end key t))
(defun nsubstitute-if (new predicate sequence &key from-end (start 0) end count key)
  "Like SUBSTITUTE-IF, but SEQUENCE itself is changed and returned."
  (%substitute new predicate sequence start end count from-end key t))
(defun nsubstitute-if-not (new predicate sequence &key from-end (start 0) end count key)
  "Like SUBSTITUTE-IF-NOT, but SEQUENCE itself is changed and returned."
  (%substitute new (complement predicate) sequence start end count from-end key t))

(defun count-if-not (predicate sequence &key from-end (start 0) end key)
  "The number of elements of SEQUENCE between START and END that do not satisfy PREDICATE (through KEY)."
  (declare (ignore from-end))
  (length (%seq-indexes sequence (complement predicate) start end nil nil key)))

(defun delete-duplicates (sequence &key from-end test test-not (start 0) end key)
  "SEQUENCE without the elements between START and END that match a later one (an earlier one, with FROM-END)."
  (let* ((items (coerce sequence 'list)) (n (length items)) (end (or end n))
         (before (subseq items 0 start)) (mid (subseq items start end)) (after (nthcdr end items))
         (kept nil))
    (if from-end
        (dolist (x mid) (unless (dolist (y kept nil) (when (%satisfies (%key key y) x key test test-not) (return t))) (push x kept)))
        (do ((l mid (cdr l))) ((null l))
          (unless (dolist (y (cdr l) nil) (when (%satisfies (%key key (car l)) y key test test-not) (return t))) (push (car l) kept))))
    (let ((r (append before (nreverse kept) after)))
      (if (listp sequence) r
          (let ((v (make-array (length r) :element-type (array-element-type sequence)))) (replace v r) v)))))

;;; ---- numbers (CLHS 12) -------------------------------------------------------------------------------------------

(defconstant boole-clr 0 "BOOLE operation: always 0.")
(defconstant boole-set 1 "BOOLE operation: always -1.")
(defconstant boole-1 2 "BOOLE operation: the first integer.")
(defconstant boole-2 3 "BOOLE operation: the second integer.")
(defconstant boole-c1 4 "BOOLE operation: the complement of the first integer.")
(defconstant boole-c2 5 "BOOLE operation: the complement of the second integer.")
(defconstant boole-and 6 "BOOLE operation: and.")
(defconstant boole-ior 7 "BOOLE operation: inclusive or.")
(defconstant boole-xor 8 "BOOLE operation: exclusive or.")
(defconstant boole-eqv 9 "BOOLE operation: equivalence (exclusive nor).")
(defconstant boole-nand 10 "BOOLE operation: not and.")
(defconstant boole-nor 11 "BOOLE operation: not or.")
(defconstant boole-andc1 12 "BOOLE operation: the complement of the first and the second.")
(defconstant boole-andc2 13 "BOOLE operation: the first and the complement of the second.")
(defconstant boole-orc1 14 "BOOLE operation: the complement of the first or the second.")
(defconstant boole-orc2 15 "BOOLE operation: the first or the complement of the second.")

(defun logandc1 (a b) "The bitwise and of the complement of A with B." (logand (lognot a) b))
(defun logandc2 (a b) "The bitwise and of A with the complement of B." (logand a (lognot b)))
(defun logorc1 (a b) "The bitwise or of the complement of A with B." (logior (lognot a) b))
(defun logorc2 (a b) "The bitwise or of A with the complement of B." (logior a (lognot b)))
(defun lognand (a b) "The complement of the bitwise and of A and B." (lognot (logand a b)))
(defun lognor (a b) "The complement of the bitwise or of A and B." (lognot (logior a b)))
(defun logeqv (&rest integers) "The bitwise equivalence of INTEGERS (-1 for none)." (lognot (apply #'logxor integers)))

(defun boole (op a b)
  "Apply the bitwise operation OP (one of the BOOLE- constants) to the integers A and B."
  (case op
    (0 0) (1 -1) (2 a) (3 b) (4 (lognot a)) (5 (lognot b)) (6 (logand a b)) (7 (logior a b)) (8 (logxor a b))
    (9 (logeqv a b)) (10 (lognand a b)) (11 (lognor a b)) (12 (logandc1 a b)) (13 (logandc2 a b))
    (14 (logorc1 a b)) (15 (logorc2 a b))
    (t (error 'type-error :datum op :expected-type '(integer 0 15)))))

(defun byte (size position) "A byte specifier for SIZE bits starting at bit POSITION." (cons size position))
(defun byte-size (bytespec) "The number of bits of BYTESPEC." (car bytespec))
(defun byte-position (bytespec) "The position of the lowest bit of BYTESPEC." (cdr bytespec))
(defun %byte-mask (bytespec) (ash (- (ash 1 (car bytespec)) 1) (cdr bytespec)))
(defun ldb (bytespec integer) "The bits of INTEGER selected by BYTESPEC, shifted down." (logand (ash integer (- (cdr bytespec))) (- (ash 1 (car bytespec)) 1)))
(defun ldb-test (bytespec integer) "True when any of the bits of INTEGER selected by BYTESPEC is 1." (/= 0 (ldb bytespec integer)))
(defun mask-field (bytespec integer) "INTEGER with every bit outside BYTESPEC cleared." (logand integer (%byte-mask bytespec)))
(defun dpb (newbyte bytespec integer)
  "INTEGER with the bits selected by BYTESPEC replaced by the low bits of NEWBYTE."
  (let ((m (%byte-mask bytespec))) (logior (logand integer (lognot m)) (logand (ash newbyte (cdr bytespec)) m))))
(defun deposit-field (newbyte bytespec integer)
  "INTEGER with the bits selected by BYTESPEC replaced by the same bits of NEWBYTE."
  (let ((m (%byte-mask bytespec))) (logior (logand integer (lognot m)) (logand newbyte m))))
(define-setf-expander ldb (bytespec int &environment env)
  (multiple-value-bind (temps vals stores store-form access-form) (get-setf-expansion int env)
    (let ((btemp (gensym)) (store (gensym)) (stemp (car stores)))
      (values (cons btemp temps) (cons bytespec vals) (list store)
              `(let ((,stemp (dpb ,store ,btemp ,access-form))) ,store-form ,store)
              `(ldb ,btemp ,access-form)))))
(define-setf-expander mask-field (bytespec int &environment env)
  (multiple-value-bind (temps vals stores store-form access-form) (get-setf-expansion int env)
    (let ((btemp (gensym)) (store (gensym)) (stemp (car stores)))
      (values (cons btemp temps) (cons bytespec vals) (list store)
              `(let ((,stemp (deposit-field ,store ,btemp ,access-form))) ,store-form ,store)
              `(mask-field ,btemp ,access-form)))))

(defun %float-sign-of (f) (if (or (minusp f) (eql f -0.0)) -1 1))   ; INTEGER-DECODE-FLOAT gives 1 for -0.0
(defun float-radix (float) "The radix of FLOAT's representation: 2." (check-type float float) 2)
(defun float-sign (float-1 &optional (float-2 (float 1 float-1)))
  "A float with the sign of FLOAT-1 and the magnitude of FLOAT-2 (-0.0 counts as negative)."
  (check-type float-1 float)
  (* (%float-sign-of float-1) (abs float-2)))
(defun decode-float (float)
  "Three values: the significand of FLOAT (in [1/2, 1), or 0.0), its exponent, and its sign as a float (1.0 or -1.0)."
  (check-type float float)
  (multiple-value-bind (m e) (integer-decode-float float)
    (if (zerop m)
        (values 0.0 0 (float (%float-sign-of float) float))
        (let ((n (integer-length m)))
          (values (scale-float (float m float) (- n)) (+ e n) (float (%float-sign-of float) float))))))
(defun float-precision (float)
  "The number of significant binary digits of FLOAT: 53 for a normalized float, fewer for a denormal, 0 for zero."
  (check-type float float)
  (integer-length (integer-decode-float float)))

(define-condition floating-point-inexact (arithmetic-error) () (:documentation "An inexact floating-point result."))
(define-condition floating-point-invalid-operation (arithmetic-error) () (:documentation "An invalid floating-point operation."))
(define-condition floating-point-overflow (arithmetic-error) () (:documentation "A floating-point result too large to represent."))
(define-condition floating-point-underflow (arithmetic-error) () (:documentation "A floating-point result too small to represent."))

;;; ---- bit arrays (CLHS 15) ----------------------------------------------------------------------------------------

(defun %bit-result (a opt)
  (cond ((null opt) (make-array (array-dimensions a) :element-type 'bit))
        ((eq opt t) a)
        (t opt)))
(defun %bit-op (op a b opt)
  (unless (equal (array-dimensions a) (array-dimensions b)) (error "Bit arrays of different dimensions: ~S and ~S" a b))
  (let ((r (%bit-result a opt)))
    (dotimes (i (array-total-size a) r)
      (setf (row-major-aref r i) (logand 1 (funcall op (row-major-aref a i) (row-major-aref b i)))))))
(defun bit-and (a b &optional opt) "The bitwise and of the bit arrays A and B (into OPT: a new array, A for T, or OPT)." (%bit-op #'logand a b opt))
(defun bit-ior (a b &optional opt) "The bitwise or of the bit arrays A and B." (%bit-op #'logior a b opt))
(defun bit-xor (a b &optional opt) "The bitwise exclusive or of the bit arrays A and B." (%bit-op #'logxor a b opt))
(defun bit-eqv (a b &optional opt) "The bitwise equivalence of the bit arrays A and B." (%bit-op #'logeqv a b opt))
(defun bit-nand (a b &optional opt) "The bitwise not-and of the bit arrays A and B." (%bit-op #'lognand a b opt))
(defun bit-nor (a b &optional opt) "The bitwise not-or of the bit arrays A and B." (%bit-op #'lognor a b opt))
(defun bit-andc1 (a b &optional opt) "The bitwise and of the complement of A with B." (%bit-op #'logandc1 a b opt))
(defun bit-andc2 (a b &optional opt) "The bitwise and of A with the complement of B." (%bit-op #'logandc2 a b opt))
(defun bit-orc1 (a b &optional opt) "The bitwise or of the complement of A with B." (%bit-op #'logorc1 a b opt))
(defun bit-orc2 (a b &optional opt) "The bitwise or of A with the complement of B." (%bit-op #'logorc2 a b opt))
(defun bit-not (a &optional opt)
  "The bitwise complement of the bit array A (into OPT: a new array, A itself for T, or OPT)."
  (let ((r (%bit-result a opt)))
    (dotimes (i (array-total-size a) r) (setf (row-major-aref r i) (- 1 (row-major-aref a i))))))

;;; ---- characters and strings (CLHS 13, 16) ------------------------------------------------------------------------

(defconstant char-code-limit #x110000 "One more than the largest character code.")

(defun name-char (name)
  "The character whose name is NAME (a string designator, compared ignoring case), or NIL."
  (let ((n (string name)))
    (or (handler-case (let ((c (read-from-string (concatenate 'string "#\\" n)))) (and (characterp c) (> (length n) 1) c))
          (error () nil))
        (dotimes (code 256 nil)                         ; names CHAR-NAME gives that the reader may not know
          (let ((c (code-char code))) (when (and (char-name c) (string-equal (char-name c) n)) (return c)))))))

(defun both-case-p (character) "True when CHARACTER has an upper-case and a lower-case form." (or (upper-case-p character) (lower-case-p character)))

(defun standard-char-p (character)
  "True for the 96 standard characters: the letters, digits, space, newline and the graphic ASCII punctuation."
  (check-type character character)
  (let ((c (char-code character))) (or (= c 10) (<= 32 c 126))))

(defun %char-fold (c) (char-code (char-upcase (char-downcase c))))
(defun %chars-ordered (test chars)
  (do ((l chars (cdr l))) ((null (cdr l)) t)
    (unless (funcall test (%char-fold (car l)) (%char-fold (cadr l))) (return nil))))
(defun char-lessp (c &rest more) "True when the characters are in increasing order, ignoring case." (%chars-ordered #'< (cons c more)))
(defun char-greaterp (c &rest more) "True when the characters are in decreasing order, ignoring case." (%chars-ordered #'> (cons c more)))
(defun char-not-greaterp (c &rest more) "True when the characters are in non-decreasing order, ignoring case." (%chars-ordered #'<= (cons c more)))
(defun char-not-lessp (c &rest more) "True when the characters are in non-increasing order, ignoring case." (%chars-ordered #'>= (cons c more)))
(defun char-not-equal (c &rest more)
  "True when no two of the characters are equal, ignoring case."
  (do ((l (cons c more) (cdr l))) ((null l) t)
    (when (member (%char-fold (car l)) (cdr l) :key #'%char-fold) (return nil))))

(defun string-not-lessp (a b &rest keys) "Like STRING>= ignoring case." (%string-order a b t keys (lambda (o) (>= o 0))))
(defun string-not-greaterp (a b &rest keys) "Like STRING<= ignoring case." (%string-order a b t keys (lambda (o) (<= o 0))))

(defun nstring-capitalize (string &key (start 0) end)
  "Capitalize the words of STRING between START and END in place, and return STRING."
  (let ((new (string-capitalize (subseq string start end))))
    (replace string new :start1 start)
    string))

;;; ---- symbols, hash tables and printing variables (CLHS 10, 18, 22, 23) -------------------------------------------

(defun copy-symbol (symbol &optional copy-properties)
  "A new uninterned symbol with the name of SYMBOL; with COPY-PROPERTIES also its value, function and property list."
  (let ((new (make-symbol (symbol-name symbol))))
    (when copy-properties
      (when (boundp symbol) (setf (symbol-value new) (symbol-value symbol)))
      (when (fboundp symbol) (setf (symbol-function new) (symbol-function symbol)))
      (setf (symbol-plist new) (copy-list (symbol-plist symbol))))
    new))

(defvar %gentemp-counter 0)
(defun gentemp (&optional (prefix "T") (package *package*))
  "A new symbol interned in PACKAGE whose name is PREFIX followed by a number, one that was not already there."
  (loop (let ((name (format nil "~A~D" prefix (incf %gentemp-counter))))
          (unless (find-symbol name package) (return (intern name package))))))

(defun hash-table-size (hash-table) "The current capacity of HASH-TABLE (here: its number of entries, at least 16)." (max 16 (hash-table-count hash-table)))
(defun hash-table-rehash-size (hash-table) "How much HASH-TABLE grows when it is full." (declare (ignore hash-table)) 1.5)
(defun hash-table-rehash-threshold (hash-table) "How full HASH-TABLE may get before it grows." (declare (ignore hash-table)) 1.0)

(defmacro with-hash-table-iterator ((name hash-table) &body body)
  "Run BODY with (NAME) returning, for successive entries of HASH-TABLE, three values: T, the key and the value; NIL at
the end.  The entries are those of the table when the iteration starts."
  (let ((entries (gensym "ENTRIES")) (e (gensym)))
    `(let ((,entries (let ((acc nil)) (maphash (lambda (k v) (push (cons k v) acc)) ,hash-table) acc)))
       (macrolet ((,name () '(if ,entries (let ((,e (pop ,entries))) (values t (car ,e) (cdr ,e))) nil)))
         ,@body))))

(defvar *print-readably* nil "When true, objects print so that READ gives a similar object (escaping on, *PRINT-LENGTH* and *PRINT-LEVEL* ignored), or PRINT-NOT-READABLE is signalled.")
(defvar *print-lines* nil "When true, the most lines the pretty printer prints.  Not acted on here.")
(defvar *print-array* t "When true, arrays print their contents.")
(defvar *print-gensym* t "When true, uninterned symbols print with #: in front.")
(defvar *read-base* 10 "The radix the reader reads integers and ratios in (2 to 36).")
(defvar *read-default-float-format* 'single-float "The float format that reads without an exponent marker.  All floats are doubles here.")

(define-condition print-not-readable (error)
  ((object :initarg :object :initform nil :reader print-not-readable-object))
  (:documentation "Printing an object readably was asked for, and it cannot be printed readably.")
  (:report (lambda (c s) (format s "~S cannot be printed readably" (print-not-readable-object c)))))

;;; The pretty-print dispatch table: an alist of (type-specifier priority . function), highest priority first.  When
;;; *PRINT-PRETTY* is true the printer calls the function an entry gives for the object being printed.
(defstruct (%pprint-dispatch-table (:constructor %make-pprint-dispatch-table (&optional entries)) (:copier nil))
  (entries nil))
(defvar *print-pprint-dispatch* (%make-pprint-dispatch-table) "The pretty-print dispatch table in use.")
(defun copy-pprint-dispatch (&optional (table *print-pprint-dispatch*))
  "A copy of TABLE (NIL: the initial table)."
  (%make-pprint-dispatch-table (and table (copy-list (%pprint-dispatch-table-entries table)))))
(defun set-pprint-dispatch (type-specifier function &optional (priority 0) (table *print-pprint-dispatch*))
  "Make FUNCTION (NIL: none) print objects of TYPE-SPECIFIER in TABLE, with PRIORITY among the entries that match."
  (check-type priority real)
  (let ((entries (remove type-specifier (%pprint-dispatch-table-entries table) :key #'car :test #'equal)))
    (when function (push (list* type-specifier priority function) entries))
    (setf (%pprint-dispatch-table-entries table) (stable-sort entries #'> :key #'cadr))
    (when entries (setq %pprint-dispatch-on t))      ; the printer now asks Lisp about every object it prints
    nil))
(defvar %pprint-dispatch-on nil)
(defun %pprint-dispatch-function (object)
  ;; the function *PRINT-PPRINT-DISPATCH* gives for OBJECT, or NIL
  (let ((table *print-pprint-dispatch*))
    (and table (%pprint-dispatch-table-entries table)
         (let ((e (find-if (lambda (e) (ignore-errors (typep object (car e)))) (%pprint-dispatch-table-entries table))))
           (and e (cddr e))))))

(defun pprint-dispatch (object &optional (table *print-pprint-dispatch*))
  "Two values: the function TABLE gives for printing OBJECT, and whether there was one."
  (let ((e (find-if (lambda (e) (ignore-errors (typep object (car e)))) (%pprint-dispatch-table-entries (or table (copy-pprint-dispatch nil))))))
    (if e (values (cddr e) t) (values (lambda (s o) (let ((*print-pretty* nil)) (write o :stream s))) nil))))

(defmacro formatter (control-string)
  "A function of a stream and arguments that prints the arguments as (FORMAT stream CONTROL-STRING ...) would, and
returns the arguments it did not use."
  (let ((s (gensym "STREAM")) (args (gensym "ARGS")))
    `(function (lambda (,s &rest ,args) (%format-run ,s ,control-string ,args)))))

;;; ---- CLOS (CLHS 7) -----------------------------------------------------------------------------------------------

(defgeneric no-applicable-method (generic-function &rest function-arguments)
  (:documentation "Called when GENERIC-FUNCTION is called with arguments that no method applies to; signals an error."))
(defmethod no-applicable-method ((generic-function t) &rest function-arguments)
  (error "No applicable method for generic function ~S with arguments ~S"
         (ignore-errors (gf-name (%as-gf generic-function))) function-arguments))
(defgeneric no-next-method (generic-function method &rest args)
  (:documentation "Called by CALL-NEXT-METHOD when there is no next method; signals an error.  Here GENERIC-FUNCTION and
METHOD are NIL: the method body does not know them."))
(defmethod no-next-method ((generic-function t) (method t) &rest args)
  (error "CALL-NEXT-METHOD: no next method (arguments ~S)" args))

(defun function-keywords (method)
  "Two values: the keywords METHOD's lambda list accepts, and whether it says &ALLOW-OTHER-KEYS."
  (let ((ll (method-lambda-list method)) (keys nil) (in-keys nil))
    (dolist (x ll)
      (cond ((eq x '&key) (setq in-keys t))
            ((member x '(&aux &allow-other-keys)) (setq in-keys nil))
            (in-keys (push (cond ((symbolp x) (intern (symbol-name x) "KEYWORD"))
                                 ((consp (car x)) (caar x))
                                 (t (intern (symbol-name (car x)) "KEYWORD")))
                           keys))))
    (values (nreverse keys) (if (member '&allow-other-keys ll) t nil))))

(defgeneric describe-object (object stream)
  (:documentation "Print a description of OBJECT to STREAM; DESCRIBE calls it."))
(defmethod describe-object ((object t) stream)
  (let ((*standard-output* stream)) (describe object)))

(defgeneric make-load-form (object &optional environment)
  (:documentation "Two forms that rebuild OBJECT when a compiled file is loaded: one that makes it and one that
initializes it.  There is no default method for structures and standard objects; see MAKE-LOAD-FORM-SAVING-SLOTS."))
(defmethod make-load-form ((object t) &optional environment)
  (declare (ignore environment))
  (error "~S has no MAKE-LOAD-FORM method" object))
(defun make-load-form-saving-slots (object &key (slot-names nil slot-names-p) environment)
  "Forms for MAKE-LOAD-FORM that rebuild OBJECT with the values of SLOT-NAMES (all its slots by default)."
  (declare (ignore environment))
  (let* ((class (class-of object))
         (names (if slot-names-p slot-names (mapcar #'slot-definition-name (class-slots class)))))
    (values `(allocate-instance (find-class ',(class-name class)))
            `(progn ,@(mapcar (lambda (n)
                                (if (slot-boundp object n)
                                    `(setf (slot-value ,object ',n) ',(slot-value object n))
                                    `(slot-makunbound ,object ',n)))
                              names)))))

;;; ---- streams and files (CLHS 21) ---------------------------------------------------------------------------------

(defun %body-declarations (body)
  ;; (values declarations forms)
  (let ((decls nil))
    (loop (if (and (consp (car body)) (eq (caar body) 'declare)) (push (pop body) decls) (return)))
    (values (nreverse decls) body)))

(defmacro with-open-stream ((var stream) &body body)
  "Bind VAR to STREAM, run BODY, and close the stream however BODY is left."
  (multiple-value-bind (decls forms) (%body-declarations body)
    `(let ((,var ,stream))
       ,@decls
       (unwind-protect (progn ,@forms) (when ,var (close ,var))))))

(defun read-sequence (sequence stream &key (start 0) end)
  "Read elements of STREAM into SEQUENCE from START to END; return the index of the first element not filled."
  (let ((end (or end (length sequence))) (bytes (and (vectorp sequence) (%bytes-p sequence stream))) (i start))
    (loop (when (>= i end) (return i))
          (let ((x (if bytes (read-byte stream nil nil) (read-char stream nil nil))))
            (unless x (return i))
            (setf (elt sequence i) x)
            (setq i (+ i 1))))))
(defun write-sequence (sequence stream &key (start 0) end)
  "Write the elements of SEQUENCE from START to END to STREAM; return SEQUENCE."
  (let ((end (or end (length sequence))) (bytes (and (vectorp sequence) (%bytes-p sequence stream))))
    (do ((i start (+ i 1))) ((>= i end))
      (let ((x (elt sequence i))) (if (or bytes (integerp x)) (write-byte x stream) (write-char x stream))))
    sequence))

(defun read-char-no-hang (&optional (stream *standard-input*) (eof-error-p t) eof-value recursive-p)
  "Like READ-CHAR, but NIL instead of waiting when no character is available yet."
  (declare (ignore recursive-p))
  (if (and (eq (%stream-kind stream) :terminal-input) (not (listen stream)))
      nil
      (read-char stream eof-error-p eof-value)))
(defun read-preserving-whitespace (&optional (stream *standard-input*) (eof-error-p t) eof-value recursive-p)
  "Like READ; the whitespace that ends a token is left in the stream (as READ does here)."
  (read stream eof-error-p eof-value recursive-p))

(defun clear-input (&optional stream) "Discard input that is buffered for STREAM (nothing is, here)." (declare (ignore stream)) nil)
(defun clear-output (&optional stream) "Discard output that is buffered for STREAM (here: it is sent instead)." (finish-output (or stream *standard-output*)) nil)

(defun file-string-length (stream object)
  "The number of bytes writing OBJECT (a string or character) to STREAM would take."
  (declare (ignore stream))
  (utf8-length (if (characterp object) (string object) object)))
(defun file-author (pathspec) "The author of the file PATHSPEC names: not known here, so NIL." (declare (ignore pathspec)) nil)

(defun stream-external-format (stream) "The external format of STREAM: :UTF-8." (declare (ignore stream)) :utf-8)
(defun interactive-stream-p (stream) "True when STREAM is the terminal." (check-type stream stream) (if (member (%stream-kind stream) '(:terminal-input :terminal-output)) t nil))
(defun echo-stream-input-stream (echo-stream) "The stream ECHO-STREAM reads from." (two-way-stream-input-stream echo-stream))
(defun echo-stream-output-stream (echo-stream) "The stream ECHO-STREAM echoes to." (two-way-stream-output-stream echo-stream))

(defun %ask (control args choices)
  (loop (fresh-line *query-io*)
        (when control (apply #'format *query-io* control args))
        (format *query-io* " (~{~A~^ or ~}) " (mapcar #'car choices))
        (finish-output *query-io*)
        (let* ((line (string-trim " " (or (read-line *query-io* nil nil) (return nil))))
               (c (find line choices :key #'car :test #'string-equal)))
          (when c (return (cdr c))))))
(defun y-or-n-p (&optional control &rest arguments)
  "Ask the question CONTROL (a FORMAT string with ARGUMENTS) on *QUERY-IO* until the answer is y or n; true for y."
  (%ask control arguments '(("y" . t) ("n" . nil))))
(defun yes-or-no-p (&optional control &rest arguments)
  "Ask the question CONTROL (a FORMAT string with ARGUMENTS) on *QUERY-IO* until the answer is yes or no; true for yes."
  (%ask control arguments '(("yes" . t) ("no" . nil))))

;;; ---- file streams: OPEN, element types, bytes, positions -----------------------------------------------------------
;;; What OPEN knows about a file stream (its pathname, direction and element type) is kept in a weak table, so that
;;; PATHNAME, TRUENAME, STREAM-ELEMENT-TYPE and the byte functions can use it.  An integer element type is stored in
;;; WIDTH bytes, least significant first (two's complement for a signed type); FILE-POSITION and FILE-LENGTH count elements.

(defvar %stream-table (make-hash-table :test 'eq :weakness :key))
(defun %stream-info (stream) (and (%native-stream-p stream) (gethash stream %stream-table)))

(defun %element-type-info (type)
  "(values type kind width signed) for an element type: KIND is :CHARACTER or :INTEGER, WIDTH the bytes per element."
  (let ((type (if (eq type :default) 'character type)))
    (flet ((ints (lo hi)
             (let* ((signed (< lo 0))
                    (bits (if signed (+ 1 (max (integer-length lo) (integer-length hi))) (max 1 (integer-length hi)))))
               (values type :integer (max 1 (ceiling bits 8)) signed))))
      (cond ((member type '(character base-char standard-char extended-char)) (values type :character 1 nil))
            ((eq type 'bit) (ints 0 1))
            ((eq type 'unsigned-byte) (values '(unsigned-byte 8) :integer 1 nil))
            ((eq type 'signed-byte) (values '(signed-byte 8) :integer 1 t))
            ((and (consp type) (eq (car type) 'unsigned-byte) (integerp (cadr type))) (ints 0 (- (expt 2 (cadr type)) 1)))
            ((and (consp type) (eq (car type) 'signed-byte) (integerp (cadr type)))
             (ints (- (expt 2 (- (cadr type) 1))) (- (expt 2 (- (cadr type) 1)) 1)))
            ((and (consp type) (eq (car type) 'mod) (integerp (cadr type))) (ints 0 (- (cadr type) 1)))
            ((and (consp type) (eq (car type) 'integer) (integerp (cadr type)) (integerp (caddr type))) (ints (cadr type) (caddr type)))
            ((and (consp type) (eq (car type) 'integer)) (values type :integer 8 t))   ; an unbounded integer type: 64 bits
            ((ignore-errors (subtypep type 'character)) (values type :character 1 nil))
            (t (error "OPEN: the element type ~S is not supported (use a character or integer type)" type))))))

(defun %file-error (pathname fmt &rest args)
  (error 'simple-file-error :pathname pathname :format-control fmt :format-arguments args))

(defun open (filespec &key (direction :input) (element-type 'character) (if-exists nil if-exists-p)
                           (if-does-not-exist nil if-does-not-exist-p) (external-format :default))
  "Open the file FILESPEC (merged with *DEFAULT-PATHNAME-DEFAULTS*) and return a stream on it, or NIL as
:IF-EXISTS NIL or :IF-DOES-NOT-EXIST NIL ask.  DIRECTION is :INPUT, :OUTPUT, :IO or :PROBE (which returns a closed
stream).  ELEMENT-TYPE is a character type or an integer type such as (UNSIGNED-BYTE 16).  IF-EXISTS is :ERROR,
:NEW-VERSION or :SUPERSEDE (replace it: the default, as files have no versions), :RENAME or :RENAME-AND-DELETE (keep
the old file as NAME.bak), :OVERWRITE, :APPEND or NIL.  IF-DOES-NOT-EXIST is :ERROR, :CREATE or NIL.  The only
external format is UTF-8."
  (declare (ignore external-format))
  (unless (member direction '(:input :output :io :probe))
    (error 'type-error :datum direction :expected-type '(member :input :output :io :probe)))
  (let* ((pn (merge-pathnames (pathname filespec))))
    (when (wild-pathname-p pn) (%file-error pn "OPEN: ~A is a wild pathname" pn))
    (multiple-value-bind (etype kind width signed) (%element-type-info element-type)
      (let* ((native (%native-namestring pn))
             (exists (and (%c-probe-file native) t))
             (if-exists (if if-exists-p if-exists :new-version))
             (if-does-not-exist
               (if if-does-not-exist-p if-does-not-exist
                   (cond ((eq direction :input) :error) ((eq direction :probe) nil)
                         ((member if-exists '(:overwrite :append)) :error) (t :create))))
             (out (member direction '(:output :io)))
             (mode nil) (created nil))
        (unless (member if-exists '(:error :new-version :rename :rename-and-delete :overwrite :append :supersede nil))
          (error 'type-error :datum if-exists :expected-type '(member :error :new-version :rename :rename-and-delete :overwrite :append :supersede nil)))
        (unless (member if-does-not-exist '(:error :create nil))
          (error 'type-error :datum if-does-not-exist :expected-type '(member :error :create nil)))
        (cond ((not exists)
               (case if-does-not-exist
                 (:error (%file-error pn "OPEN: the file ~A does not exist" native))
                 ((nil) (return-from open nil)))
               (setq created t mode (case direction (:io "w+b") (:output "wb") (t "rb")))
               (when (member direction '(:input :probe))        ; create the empty file, then read it
                 (let ((s (%open native "wb"))) (unless s (%file-error pn "OPEN: cannot create ~A" native)) (close s))))
              ((not out) (setq mode "rb"))
              (t (case if-exists
                   (:error (%file-error pn "OPEN: the file ~A already exists" native))
                   ((nil) (return-from open nil))
                   ((:rename :rename-and-delete)
                    (let ((backup (%string-concat native ".bak")))
                      (%rename-file native backup)
                      (when (eq if-exists :rename-and-delete) (%c-delete-file backup)))
                    (setq mode (if (eq direction :io) "w+b" "wb")))
                   (:overwrite (setq mode "r+b"))
                   (:append (setq mode (if (eq direction :io) "a+b" "ab")))
                   (t (setq mode (if (eq direction :io) "w+b" "wb"))))))
        (let ((s (%open native mode)))
          (unless s (%file-error pn "OPEN: cannot open ~A" native))
          (setf (gethash s %stream-table)
                (list :pathname pn :direction (if (eq direction :probe) :input direction) :element-type etype
                      :kind kind :width width :signed signed :created created :native native))
          (when (eq direction :probe) (close s))
          s)))))

(defmacro with-open-file ((stream filespec &rest options) &body body)
  "Open FILESPEC with OPTIONS (as OPEN takes them), bind STREAM to the stream, run BODY and close the stream however BODY
is left (aborting when BODY is left by a non-local exit).  When OPEN returns NIL, BODY runs with STREAM bound to NIL."
  (multiple-value-bind (decls forms) (%body-declarations body)
    (let ((ok (gensym "OK")))
      `(let ((,stream (open ,filespec ,@options)) (,ok nil))
         ,@decls
         (unwind-protect (multiple-value-prog1 (progn ,@forms) (setq ,ok t))
           (when ,stream (close ,stream :abort (not ,ok))))))))

(defun close (stream &key abort)
  "Close STREAM.  With ABORT true, a file that OPEN created for this stream is deleted."
  (check-type stream stream)
  (if (%native-stream-p stream)
      (let ((info (%stream-info stream)))
        (%c-close stream)
        (when (and abort info (getf info :created) (member (getf info :direction) '(:output :io)))
          (ignore-errors (%c-delete-file (getf info :native)))))
      (stream-close stream))
  t)

(defun stream-element-type (stream)
  "The element type of STREAM: what OPEN was given for a file stream, CHARACTER otherwise."
  (check-type stream stream)
  (or (getf (%stream-info stream) :element-type) 'character))

(defun %need-file-stream (stream)
  (unless (%file-stream-p stream) (error 'type-error :datum stream :expected-type 'file-stream)))

(defun %bytes-p (sequence stream)
  ;; whether READ-/WRITE-SEQUENCE moves integers rather than characters: the stream's element type decides
  (declare (ignore sequence))
  (and (%file-stream-p stream) (eq (getf (%stream-info stream) :kind) :integer)))

(defun read-byte (stream &optional (eof-error-p t) eof-value)
  "The next element of the binary file STREAM, or EOF-VALUE at the end when EOF-ERROR-P is false."
  (check-type stream stream)
  (let* ((info (%stream-info stream)) (width (or (getf info :width) 1)) (v 0))
    (unless (and (%file-stream-p stream) (member (%native-direction stream) '(:input :io)))
      (error 'type-error :datum stream :expected-type '(satisfies input-stream-p)))
    (dotimes (i width)
      (let ((b (%read-byte stream)))
        (unless b (return-from read-byte (if eof-error-p (error 'end-of-file :stream stream) eof-value)))
        (setq v (logior v (ash b (* 8 i))))))
    (if (and (getf info :signed) (logbitp (- (* 8 width) 1) v)) (- v (ash 1 (* 8 width))) v)))

(defun write-byte (byte stream)
  "Write BYTE (an integer of the stream's element type) to the binary file STREAM, and return it."
  (check-type stream stream)
  (let* ((info (%stream-info stream)) (width (or (getf info :width) 1)) (type (getf info :element-type)))
    (unless (and (%file-stream-p stream) (member (%native-direction stream) '(:output :io)))
      (error 'type-error :datum stream :expected-type '(satisfies output-stream-p)))
    (unless (and (integerp byte) (or (null type) (not (eq (getf info :kind) :integer)) (typep byte type)))
      (error 'type-error :datum byte :expected-type (or type '(unsigned-byte 8))))
    (dotimes (i width) (%write-byte stream (ldb (byte 8 (* 8 i)) byte)))
    byte))

(defun file-length (stream)
  "The length of the file STREAM is open on, in elements of its element type."
  (%need-file-stream stream)
  (let ((n (%file-length stream)) (w (or (getf (%stream-info stream) :width) 1)))
    (and n (floor n w))))

(defun file-position (stream &optional (position nil position-p))
  "The position of STREAM (in elements for a file, characters for a string stream), or NIL; with POSITION (an index,
:START or :END), move there and return whether that worked."
  (check-type stream stream)
  (let ((w (if (%file-stream-p stream) (or (getf (%stream-info stream) :width) 1) 1)))
    (if position-p
        (let ((p (case position (:start 0) (:end (if (%file-stream-p stream) (file-length stream) (%file-position stream))) (t position))))
          (unless (and (integerp p) (>= p 0)) (error 'type-error :datum position :expected-type '(or (integer 0) (member :start :end))))
          (%file-position stream (* p w)))
        (let ((p (%file-position stream))) (and p (floor p w))))))

;;; ---- SUBTYPEP (CLHS 4.2.3) -----------------------------------------------------------------------------------------
;;; A type specifier is normalized to T, NIL, (OR ...), (AND ...), (NOT ...) over these atoms:
;;;   (:INT lo hi)               integers from LO to HI (NIL: unbounded)
;;;   (:RATIO lo lox hi hix)     ratios in a real interval (LOX/HIX: the bound is excluded)
;;;   (:FLOAT lo lox hi hix)     floats in a real interval (all float types are the same here)
;;;   (:COMPLEX part)            complex numbers whose parts are of the normalized type PART
;;;   (:MEMBER objects...)       a finite set
;;;   (:CLASS class)             the instances of a class that is not one of the types above
;;;   (:CONS car cdr)            conses
;;;   (:ARRAY etype dims simple) arrays: ETYPE upgraded or *, DIMS * or a list of dimensions or *
;;;   (:NAMED name parent)       a named type known only to be a subtype of PARENT (KEYWORD, FILE-STREAM, ...)
;;;   (:UNKNOWN spec)            anything else (SATISFIES, FUNCTION types, ...): decided only by EQUAL
;;; and the questions are answered on that form: (values subtype-p certain-p).

(defparameter %named-types
  '((keyword . symbol) (file-stream . stream) (string-stream . stream) (standard-char . character)
    (compiled-function . function) (generic-function . function)))

(defun %tbound (b) (cond ((or (null b) (eq b '*)) (values nil nil)) ((consp b) (values (car b) t)) (t (values b nil))))

(defun %tnum (kind lo hi)
  ;; the normalized form of (KIND lo hi) for a numeric KIND
  (multiple-value-bind (l lx) (%tbound lo)
    (multiple-value-bind (h hx) (%tbound hi)
      (flet ((int () (let ((il (and l (if lx (+ (floor l) 1) (ceiling l))))
                           (ih (and h (if hx (- (ceiling h) 1) (floor h)))))
                       (if (and il ih (> il ih)) nil (list :int il ih))))
             (cont (k) (if (and l h (or (> l h) (and (= l h) (or lx hx)))) nil (list k l lx h hx))))
        (let ((parts (case kind
                       (integer (list (int)))
                       (ratio (list (cont :ratio)))
                       (rational (list (int) (cont :ratio)))
                       ((float short-float single-float double-float long-float) (list (cont :float)))
                       (real (list (int) (cont :ratio) (cont :float)))
                       (number (list (int) (cont :ratio) (cont :float) (list :complex (%tor (list (list :int nil nil) (list :ratio nil nil nil nil) (list :float nil nil nil nil)))))))))
          (%tor (remove nil parts)))))))

(defun %teql (a b)
  ;; normalized types compared structurally, the elements of a :MEMBER by EQL
  (cond ((eql a b) t)
        ((and (consp a) (consp b) (eq (car a) :member) (eq (car b) :member))
         (and (= (length a) (length b)) (every (lambda (x) (member x (cdr b))) (cdr a))))
        ((and (consp a) (consp b)) (and (%teql (car a) (car b)) (%teql (cdr a) (cdr b))))
        (t nil)))

(defun %tor (parts) (cond ((null parts) nil) ((null (cdr parts)) (car parts)) (t (cons 'or parts))))
(defun %tand-l (parts) (cond ((null parts) t) ((null (cdr parts)) (car parts)) (t (cons 'and parts))))

(defun %tcomplex-part (type)
  ;; the normalized upgraded part type: complex numbers hold any real, or floats
  (cond ((eq type '*) (%tnum 'real '* '*))
        ((values (subtypep type 'float)) (%tnum 'float '* '*))
        (t (%tnum 'real '* '*))))

(defun %tarray (etype dims simple)
  (list :array (if (eq etype '*) '* (upgraded-array-element-type etype))
        (cond ((eq dims '*) '*) ((integerp dims) (make-list dims :initial-element '*)) (t dims))
        simple))

(defun %texpand (type)
  ;; one step of DEFTYPE expansion, or NIL when TYPE is not a DEFTYPE (or is one handled directly)
  (let* ((h (if (consp type) (car type) type)) (d (and (symbolp h) (not (assoc h %named-types)) (get h '%deftype))))
    (and d (apply d (if (consp type) (cdr type) nil)))))

(defun %tand-simplify (parts)
  ;; (AND parts...): distributed over OR (when small), MEMBERs filtered by the other parts, numeric parts intersected,
  ;; cons and array parts merged, and NIL when two parts are certainly disjoint
  (when (some (lambda (p) (eq (%tkind p) :cons)) parts)            ; (not (cons a b)) within conses
    (setq parts (mapcar (lambda (p) (if (and (eq (%tkind p) 'not) (eq (%tkind (cadr p)) :cons))
                                        (let ((c (cadr p)))
                                          (%tor (remove nil (list (list 'not (list :cons t t))
                                                                  (%tcons (%tnot (cadr c)) t) (%tcons t (%tnot (caddr c)))))))
                                        p))
                        parts)))
  (let ((ors (remove-if-not (lambda (p) (eq (%tkind p) 'or)) parts)))
    (when (and ors (<= (reduce #'* (mapcar (lambda (o) (length (cdr o))) ors)) 64)
               (not (every (lambda (p) (or (%tnum-p p) (and (eq (%tkind p) 'or) (every #'%tnum-p (cdr p))))) parts)))
      (let ((others (set-difference parts ors :test #'eq)) (combos (list nil)))
        (dolist (o ors) (setq combos (mapcan (lambda (c) (mapcar (lambda (x) (cons x c)) (cdr o))) combos)))
        (return-from %tand-simplify
          (%tor (remove nil (mapcar (lambda (c) (%tand-simplify-l (append others c))) combos)))))))
  (let ((mem (find-if (lambda (p) (eq (%tkind p) :member)) parts)))
    (when mem
      (let ((rest (remove mem parts :test #'eq)) (keep nil))
        (dolist (x (cdr mem))
          (multiple-value-bind (r c) (%tv-every (lambda (p) (%ntypep x p)) rest)
            (unless c (return-from %tand-simplify (%tand-l parts)))   ; cannot decide: leave it alone
            (when r (push x keep))))
        (return-from %tand-simplify (if keep (cons :member (nreverse keep)) nil)))))
  (let ((arrays (remove-if-not (lambda (p) (eq (%tkind p) :array)) parts)))
    (when (cdr arrays)
      (let ((m (reduce #'%tarray-intersect arrays)))
        (setq parts (cons m (set-difference parts arrays :test #'eq)))
        (when (null m) (return-from %tand-simplify nil)))))
  (let ((nums (remove-if-not (lambda (p) (or (%tnum-p p) (and (eq (%tkind p) 'or) (every #'%tnum-p (cdr p))))) parts))
        (conses (remove-if-not (lambda (p) (eq (%tkind p) :cons)) parts)))
    (when (cdr nums)
      (let ((i (%num-intersect-all nums)))
        (setq parts (cons i (set-difference parts nums :test #'eq)))
        (when (null i) (return-from %tand-simplify nil))))
    (when (cdr conses)
      (let ((a (%tand-simplify-l (mapcar #'cadr conses))) (d (%tand-simplify-l (mapcar #'caddr conses))))
        (setq parts (cons (if (or (null a) (null d)) nil (list :cons a d)) (set-difference parts conses :test #'eq)))))
    (setq parts (remove t parts))
    (cond ((member nil parts) nil)
          ((let ((atoms (remove-if (lambda (p) (member (%tkind p) '(not and or :unknown))) parts))
                 (negs (mapcar #'cadr (remove-if-not (lambda (p) (eq (%tkind p) 'not)) parts))))
             (or (do ((l atoms (cdr l))) ((null l) nil)
                   (when (some (lambda (q) (multiple-value-bind (r c) (%disjoint (car l) q) (and r c))) (cdr l)) (return t)))
                 (some (lambda (q) (some (lambda (p) (multiple-value-bind (r c) (%sub p q) (and r c))) atoms)) negs)))
           nil)
          (t (%tand-l parts)))))
(defun %tnot (x) (cond ((eq x t) nil) ((null x) t) ((eq (%tkind x) 'not) (cadr x)) (t (list 'not x))))
(defun %tcons (a d) (if (or (null a) (null d)) nil (list :cons a d)))
(defun %tarray-intersect (a b)
  (when (and a b)
    (destructuring-bind (ea da sa) (cdr a)
      (destructuring-bind (eb db sb) (cdr b)
        (let ((et (cond ((eq ea '*) eb) ((eq eb '*) ea) ((equal ea eb) ea) (t :none)))
              (dims (cond ((eq da '*) db) ((eq db '*) da)
                          ((/= (length da) (length db)) :none)
                          (t (let ((r nil))
                               (loop for x in da for y in db
                                     do (cond ((eq x '*) (push y r)) ((or (eq y '*) (eql x y)) (push x r)) (t (return-from %tarray-intersect nil))))
                               (nreverse r))))))
          (if (or (eq et :none) (eq dims :none)) nil (list :array et dims (or sa sb))))))))
(defun %tand-simplify-l (parts) (let ((p (remove t parts))) (if (member nil p) nil (%tand-simplify p))))

(defun %tnorm (type)
  (cond
    ((eq type t) t)
    ((null type) nil)
    ((classp type)
     (let ((n (class-name type))) (if (and n (eq (find-class n nil) type)) (%tnorm n) (list :class type))))
    ((symbolp type)
     (case type
       ((integer ratio rational float short-float single-float double-float long-float real number) (%tnum type '* '*))
       (fixnum (%tnum 'integer most-negative-fixnum most-positive-fixnum))
       (bignum (%tor (list (list :int nil (- most-negative-fixnum 1)) (list :int (+ most-positive-fixnum 1) nil))))
       (complex (list :complex (%tcomplex-part '*)))
       (null (list :member nil))
       (cons (list :cons t t))
       (list (list 'or (list :member nil) (list :cons t t)))
       (atom (list 'not (list :cons t t)))
       (sequence (list 'or (list :member nil) (list :cons t t) (%tarray '* '(*) nil)))
       (array (%tarray '* '* nil)) (simple-array (%tarray '* '* t))
       (vector (%tarray '* '(*) nil)) (simple-vector (%tarray t '(*) t))
       ((string base-string) (%tarray 'character '(*) nil)) ((simple-string simple-base-string) (%tarray 'character '(*) t))
       (bit-vector (%tarray 'bit '(*) nil)) (simple-bit-vector (%tarray 'bit '(*) t))
       (t (let ((named (assoc type %named-types)) (e (%texpand type)))
            (cond (named (list :named type (%tnorm (cdr named))))
                  (e (%tnorm e))
                  ((find-class type nil) (list :class (find-class type)))
                  (t (list :unknown type)))))))
    ((consp type)
     (let ((h (car type)) (args (cdr type)))
       (case h
         (or (%tor (remove nil (mapcar #'%tnorm args))))
         (and (let ((parts (remove t (mapcan (lambda (a) (let ((n (%tnorm a))) (if (eq (%tkind n) 'and) (copy-list (cdr n)) (list n)))) args))))
                (if (member nil parts) nil (%tand-simplify parts))))
         (not (let ((x (%tnorm (car args)))) (cond ((eq x t) nil) ((null x) t) ((and (consp x) (eq (car x) 'not)) (cadr x)) (t (list 'not x)))))
         (member (if args (cons :member (remove-duplicates args :test #'eql)) nil))
         (eql (list :member (car args)))
         ((integer ratio rational float short-float single-float double-float long-float real number)
          (%tnum h (if args (car args) '*) (if (cdr args) (cadr args) '*)))
         (complex (list :complex (%tcomplex-part (if args (car args) '*))))
         (cons (let ((a (if (or (null args) (eq (car args) '*)) t (%tnorm (car args))))
                     (d (if (or (null (cdr args)) (eq (cadr args) '*)) t (%tnorm (cadr args)))))
                 (if (or (null a) (null d)) nil (list :cons a d))))
         ((array simple-array) (%tarray (if args (car args) '*) (if (cdr args) (cadr args) '*) (eq h 'simple-array)))
         (vector (%tarray (if args (car args) '*) (list (if (cdr args) (cadr args) '*)) nil))
         (simple-vector (%tarray t (list (if args (car args) '*)) t))
         ((string base-string) (%tarray 'character (list (if args (car args) '*)) nil))
         ((simple-string simple-base-string) (%tarray 'character (list (if args (car args) '*)) t))
         (bit-vector (%tarray 'bit (list (if args (car args) '*)) nil))
         (simple-bit-vector (%tarray 'bit (list (if args (car args) '*)) t))
         (t (let ((e (%texpand type))) (if e (%tnorm e) (list :unknown type)))))))
    (t (list :unknown type))))

;;; ---- three-valued helpers: (values result certain) ----
(defmacro %tv-and (&rest forms)
  ;; all true: T T; some certainly false: NIL T; otherwise NIL NIL
  (let ((r (gensym)) (c (gensym)) (unsure (gensym)))
    `(let ((,unsure nil))
       (block tv
         ,@(mapcar (lambda (f) `(multiple-value-bind (,r ,c) ,f (cond ((and (not ,r) ,c) (return-from tv (values nil t))) ((not ,r) (setq ,unsure t)))))
                   forms)
         (if ,unsure (values nil nil) (values t t))))))
(defun %tv-every (fn list)
  (let ((unsure nil))
    (dolist (x list (if unsure (values nil nil) (values t t)))
      (multiple-value-bind (r c) (funcall fn x)
        (cond ((and (not r) c) (return (values nil t))) ((not r) (setq unsure t)))))))
(defun %tv-some (fn list)
  ;; some true: T T; all certainly false: NIL T; otherwise NIL NIL
  (let ((unsure nil))
    (dolist (x list (values nil (not unsure)))
      (multiple-value-bind (r c) (funcall fn x)
        (cond (r (return (values t t))) ((not c) (setq unsure t)))))))

(defun %tkind (x) (if (consp x) (car x) x))
(defun %tnum-p (x) (member (%tkind x) '(:int :ratio :float :complex)))
(defun %tatom-p (x) (keywordp (%tkind x)))

;;; ---- membership in a normalized type ----
(defun %ntypep (obj type)
  ;; (values member-p certain)
  (case (%tkind type)
    ((t) (values t t))
    ((nil) (values nil t))
    (or (%tv-some (lambda (x) (%ntypep obj x)) (cdr type)))
    (and (%tv-every (lambda (x) (%ntypep obj x)) (cdr type)))
    (not (multiple-value-bind (r c) (%ntypep obj (cadr type)) (values (and c (not r)) c)))
    (:int (values (and (integerp obj) (or (null (cadr type)) (>= obj (cadr type))) (or (null (caddr type)) (<= obj (caddr type)))) t))
    ((:ratio :float)
     (destructuring-bind (lo lox hi hix) (cdr type)
       (values (and (if (eq (car type) :ratio) (typep obj 'ratio) (floatp obj))
                    (or (null lo) (if lox (> obj lo) (>= obj lo))) (or (null hi) (if hix (< obj hi) (<= obj hi))))
               t)))
    (:complex (if (complexp obj)
                  (%tv-and (%ntypep (realpart obj) (cadr type)) (%ntypep (imagpart obj) (cadr type)))
                  (values nil t)))
    (:member (values (and (member obj (cdr type) :test #'eql) t) t))
    (:class (values (typep obj (cadr type)) t))
    (:cons (if (consp obj) (%tv-and (%ntypep (car obj) (cadr type)) (%ntypep (cdr obj) (caddr type))) (values nil t)))
    (:array (values (and (arrayp obj)
                         (or (eq (cadr type) '*) (equal (cadr type) (array-element-type obj)))
                         (let ((dims (caddr type)))
                           (or (eq dims '*) (and (= (length dims) (array-rank obj))
                                                 (every (lambda (d a) (or (eq d '*) (eql d a))) dims (array-dimensions obj)))))
                         (or (not (cadddr type)) (typep obj 'simple-array)))
                    t))
    (:named (values (typep obj (cadr type)) t))
    (t (handler-case (values (typep obj (cadr type)) t) (error () (values nil nil))))))

;;; ---- intervals ----
(defun %tiv (a)
  ;; a real interval (lo lox hi hix) for a numeric atom
  (if (eq (car a) :int) (list (cadr a) nil (caddr a) nil) (cdr a)))

(defun %iv-sub (j i)
  ;; J within I (both (lo lox hi hix))
  (destructuring-bind (jl jlx jh jhx) j
    (destructuring-bind (il ilx ih ihx) i
      (and (or (null il) (and jl (or (< il jl) (and (= il jl) (or (not ilx) jlx)))))
           (or (null ih) (and jh (or (> ih jh) (and (= ih jh) (or (not ihx) jhx)))))))))

(defun %iv-overlap (j i)
  (destructuring-bind (jl jlx jh jhx) j
    (destructuring-bind (il ilx ih ihx) i
      (and (or (null jh) (null il) (> jh il) (and (= jh il) (not jhx) (not ilx)))
           (or (null ih) (null jl) (> ih jl) (and (= ih jl) (not ihx) (not jlx)))))))

(defun %iv-covered (piece ivs)
  ;; whether the union of the intervals IVS covers PIECE (all (lo lox hi hix), reals)
  (destructuring-bind (pl plx ph phx) piece
    (let ((pos pl) (pc (or plx (null pl))) (start t))
      (loop
        (when (and (not start) (null pos)) (return t))               ; reached +infinity
        (when (and ph pos (or (> pos ph) (and (= pos ph) (or pc phx)))) (return t))
        (let ((best nil))
          (dolist (iv ivs)
            (destructuring-bind (il ilx ih ihx) iv
              (when (and (if (and start (null pos))
                             (null il)
                             (or (null il) (< il pos) (and (= il pos) (or pc (not ilx)))))
                         (or (null ih) (and pos (or (> ih pos) (and (= ih pos) (not pc) (not ihx))))))
                (when (or (null best) (null ih) (and (caddr best) (or (> ih (caddr best)) (and (= ih (caddr best)) (cadddr best) (not ihx)))))
                  (setq best iv)))))
          (unless best (return nil))
          (when (null (caddr best)) (return t))
          (setq pos (caddr best) pc (not (cadddr best)) start nil))))))

(defun %int-covered (lo hi ivs)
  ;; whether the integers from LO to HI are all in the union of IVS
  (let ((pos lo) (start t))
    (loop
      (when (and hi pos (> pos hi)) (return t))
      (let ((best nil) (best-hi nil))
        (dolist (iv ivs)
          (destructuring-bind (il ilx ih ihx) iv
            (let ((l (and il (if ilx (+ (floor il) 1) (ceiling il)))) (h (and ih (if ihx (- (ceiling ih) 1) (floor ih)))))
              (when (and (if (and start (null pos)) (null l) (or (null l) (<= l pos))) (or (null h) (null pos) (>= h pos)))
                (when (or (null best) (null h) (and best-hi (> h best-hi))) (setq best iv best-hi h))))))
        (unless best (return nil))
        (when (null best-hi) (return t))
        (setq pos (+ best-hi 1) start nil)))))

(defun %member-points (objs)
  ;; the real numbers among OBJS, as point atoms
  (mapcan (lambda (x) (cond ((integerp x) (list (list :int x x)))
                            ((typep x 'ratio) (list (list :ratio x nil x nil)))
                            ((and (floatp x) (or (/= x 0) (and (member 0.0 objs) (member -0.0 objs))))   ; a zero needs both signs
                             (list (list :float x nil x nil)))))
          objs))

(defun %num-covered (a parts)
  ;; whether the numeric atom A is in the union of the numeric atoms PARTS
  (case (car a)
    (:int (%int-covered (cadr a) (caddr a) (mapcar #'%tiv (remove-if-not (lambda (p) (member (car p) '(:int :ratio))) parts))))
    (:ratio (%iv-covered (%tiv a) (mapcar #'%tiv (remove-if-not (lambda (p) (eq (car p) :ratio)) parts))))
    (:float (%iv-covered (%tiv a) (mapcar #'%tiv (remove-if-not (lambda (p) (eq (car p) :float)) parts))))
    (:complex (some (lambda (p) (and (eq (car p) :complex) (values (%sub (cadr a) (cadr p))))) parts))))

;;; ---- subtype, emptiness, disjointness, covering T ----
(defun %sub (a b)
  (cond ((eq b t) (values t t))
        ((null a) (values t t))
        ((%teql a b) (values t t))
        ((eq (%tkind a) 'or) (%tv-every (lambda (x) (%sub x b)) (cdr a)))
        ((eq (%tkind b) 'and) (%tv-every (lambda (x) (%sub a x)) (cdr b)))
        ((eq (%tkind a) 'and) (%sub-and a b))
        ((eq (%tkind a) 'not) (%cover-all (list 'or b (cadr a))))
        ((eq (%tkind b) 'not) (%disjoint a (cadr b)))
        ((eq a t) (%cover-all b))
        ((null b) (if (%tatom-p a) (if (eq (car a) :unknown) (values nil nil) (values nil t)) (values nil nil)))
        ((eq (%tkind b) 'or) (%sub-or a b))
        (t (%sub-atom a b))))

(defun %sub-and (a b)
  (let ((parts (cdr a)))
    (cond ((every (lambda (p) (or (%tnum-p p) (and (eq (%tkind p) 'or) (every #'%tnum-p (cdr p))))) parts)
           (%sub (%num-intersect-all parts) b))
          (t (let ((pos (remove-if (lambda (p) (eq (%tkind p) 'not)) parts))
                   (neg (mapcar #'cadr (remove-if-not (lambda (p) (eq (%tkind p) 'not)) parts))))
               (multiple-value-bind (r c) (%tv-some (lambda (p) (%sub p (%tor (cons b neg)))) (or pos (list t)))
                 (cond (r (values t t))
                       ((%pairwise-disjoint pos) (values t t))
                       (t (values nil (and c (null neg) (= (length pos) 1)))))))))))

(defun %pairwise-disjoint (parts)
  (do ((l parts (cdr l))) ((null l) nil)
    (dolist (q (cdr l)) (when (values (%disjoint (car l) q)) (return-from %pairwise-disjoint t)))))

(defun %num-intersect-all (parts)
  ;; the intersection of numeric unions, as a numeric union
  (let ((acc (%num-atoms (car parts))))
    (dolist (p (cdr parts) (%tor acc))
      (setq acc (remove nil (mapcan (lambda (x) (mapcar (lambda (y) (%num-intersect x y)) (%num-atoms p))) acc))))))
(defun %num-atoms (x) (if (eq (%tkind x) 'or) (cdr x) (list x)))
(defun %num-intersect (x y)
  (cond ((not (eq (car x) (car y))) nil)
        ((eq (car x) :complex) (list :complex (%tand-l (list (cadr x) (cadr y)))))
        ((eq (car x) :int)
         (let ((lo (if (and (cadr x) (cadr y)) (max (cadr x) (cadr y)) (or (cadr x) (cadr y))))
               (hi (if (and (caddr x) (caddr y)) (min (caddr x) (caddr y)) (or (caddr x) (caddr y)))))
           (if (and lo hi (> lo hi)) nil (list :int lo hi))))
        (t (destructuring-bind (al alx ah ahx) (cdr x)
             (destructuring-bind (bl blx bh bhx) (cdr y)
               (multiple-value-bind (lo lox)
                   (cond ((null al) (values bl blx)) ((null bl) (values al alx))
                         ((> al bl) (values al alx)) ((< al bl) (values bl blx)) (t (values al (or alx blx))))
                 (multiple-value-bind (hi hix)
                     (cond ((null ah) (values bh bhx)) ((null bh) (values ah ahx))
                           ((< ah bh) (values ah ahx)) ((> ah bh) (values bh bhx)) (t (values ah (or ahx bhx))))
                   (if (and lo hi (or (> lo hi) (and (= lo hi) (or lox hix)))) nil (list (car x) lo lox hi hix)))))))))

(defun %sub-or (a b)
  (let ((parts (cdr b)))
    (let ((neg (find-if (lambda (p) (eq (%tkind p) 'not)) parts)))
      (when neg                                       ; A <= (or X (not Y))  iff  (and A Y) <= X
        (return-from %sub-or (%sub (%tand-simplify-l (list a (cadr neg))) (%tor (remove neg parts))))))
    (cond ((%tnum-p a)
           (let ((nums (append (mapcan (lambda (p) (copy-list (%num-atoms p))) (remove-if-not (lambda (p) (or (%tnum-p p) (and (eq (%tkind p) 'or) (every #'%tnum-p (cdr p))))) parts))
                               (mapcan (lambda (p) (and (eq (%tkind p) :member) (%member-points (cdr p)))) parts))))
             (if (%num-covered a nums) (values t t)
                 (%tv-some (lambda (p) (%sub a p)) parts))))
          ((eq (car a) :member) (%tv-every (lambda (x) (%ntypep x b)) (cdr a)))
          (t (multiple-value-bind (r c) (%tv-some (lambda (p) (%sub a p)) parts)
               (values r (and c (notany (lambda (p) (eq (%tkind p) :unknown)) parts))))))))

(defun %class-of-array (a)
  (let ((dims (caddr a)) (et (cadr a)))
    (cond ((and (consp dims) (= (length dims) 1))
           (find-class (cond ((eq et 'character) 'string) ((eq et 'bit) 'bit-vector) (t 'vector)) nil))
          (t (find-class 'array)))))

(defun %sub-atom (a b)
  (let ((ka (car a)) (kb (car b)))
    (cond
      ((or (eq ka :unknown) (eq kb :unknown)) (values nil nil))
      ((eq ka :member) (%tv-every (lambda (x) (%ntypep x b)) (cdr a)))
      ((eq kb :member)
       (if (and (eq ka :int) (cadr a) (caddr a) (<= (- (caddr a) (cadr a)) 1000))
           (values (loop for i from (cadr a) to (caddr a) always (member i (cdr b))) t)
           (values nil t)))
      ((and (%tnum-p a) (%tnum-p b))
       (cond ((not (eq ka kb)) (values nil t))
             ((eq ka :complex) (%sub (cadr a) (cadr b)))
             (t (values (%iv-sub (%tiv a) (%tiv b)) t))))
      ((or (%tnum-p a) (%tnum-p b)) (values nil t))
      ((eq ka :named)
       (cond ((and (eq kb :named) (eq (cadr a) (cadr b))) (values t t))
             ((values (%sub (caddr a) b)) (values t t))
             ((values (%disjoint (caddr a) b)) (values nil t))
             ((eq kb :named) (values nil t))
             (t (values nil (eq kb :class)))))
      ((eq kb :named) (values nil t))
      ((and (eq ka :class) (eq kb :class)) (values (and (%subtypep-classes (cadr a) (cadr b)) t) t))
      ((eq ka :cons)
       (case kb
         (:cons (if (or (null (cadr a)) (null (caddr a))) (values t t) (%tv-and (%sub (cadr a) (cadr b)) (%sub (caddr a) (caddr b)))))
         (:class (values (%subtypep-classes (find-class 'cons) (cadr b)) t))
         (t (values nil t))))
      ((eq ka :array)
       (case kb
         (:array (destructuring-bind (ea da sa) (cdr a)
                   (destructuring-bind (eb db sb) (cdr b)
                     (values (and (or (eq eb '*) (and (not (eq ea '*)) (equal ea eb)))
                                  (or (eq db '*) (and (listp da) (= (length da) (length db))
                                                      (every (lambda (x y) (or (eq y '*) (eql x y))) da db)))
                                  (or (not sb) sa))
                             t))))
         (:class (values (%subtypep-classes (%class-of-array a) (cadr b)) t))
         (t (values nil t))))
      (t (values nil t)))))

(defun %subtypep-classes (c d) (and c d (%subclass-p c d)))

(defun %builtin-class-p (c) (eq (%cls-kind c) :builtin))

(defun %disjoint (a b)
  ;; (values disjoint-p certain)
  (cond ((or (null a) (null b)) (values t t))
        ((or (eq a t) (eq b t)) (values nil t))
        ((eq (%tkind a) 'or) (%tv-every (lambda (x) (%disjoint x b)) (cdr a)))
        ((eq (%tkind b) 'or) (%tv-every (lambda (x) (%disjoint a x)) (cdr b)))
        ((eq (%tkind a) 'not) (%sub b (cadr a)))
        ((eq (%tkind b) 'not) (%sub a (cadr b)))
        ((eq (%tkind a) 'and) (multiple-value-bind (r c) (%tv-some (lambda (x) (%disjoint x b)) (cdr a)) (if r (values t t) (values nil (and c nil)))))
        ((eq (%tkind b) 'and) (%disjoint b a))
        ((eq (car a) :member) (multiple-value-bind (r c) (%tv-some (lambda (x) (%ntypep x b)) (cdr a)) (values (not r) c)))
        ((eq (car b) :member) (%disjoint b a))
        ((or (eq (car a) :unknown) (eq (car b) :unknown)) (values nil nil))
        ((and (%tnum-p a) (%tnum-p b))
         (cond ((not (eq (car a) (car b))) (values t t))
               ((eq (car a) :complex) (%disjoint (cadr a) (cadr b)))
               (t (values (not (%iv-overlap (%tiv a) (%tiv b))) t))))
        ((or (%tnum-p a) (%tnum-p b)) (values t t))
        ((eq (car a) :named) (if (values (%disjoint (caddr a) b)) (values t t) (values nil (eq (car b) :named))))
        ((eq (car b) :named) (%disjoint b a))
        (t (let ((ca (%atom-class a)) (cb (%atom-class b)))
             (cond ((and (eq (car a) :cons) (eq (car b) :cons))
                    (let ((d1 (%disjoint (cadr a) (cadr b))) (d2 (%disjoint (caddr a) (caddr b))))
                      (values (or d1 d2) t)))
                   ((and (eq (car a) :array) (eq (car b) :array))
                    (destructuring-bind (ea da sa) (cdr a)
                      (declare (ignore sa))
                      (destructuring-bind (eb db sb) (cdr b)
                        (declare (ignore sb))
                        (values (or (and (not (eq ea '*)) (not (eq eb '*)) (not (equal ea eb)))
                                    (and (listp da) (listp db) (or (/= (length da) (length db))
                                                                   (some (lambda (x y) (and (integerp x) (integerp y) (/= x y))) da db))))
                                t))))
                   ((or (%subtypep-classes ca cb) (%subtypep-classes cb ca)) (values nil t))
                   ((and ca cb (%builtin-class-p ca) (%builtin-class-p cb)) (values t t))
                   (t (values nil nil)))))))

(defun %atom-class (a)
  (case (car a) (:class (cadr a)) (:cons (find-class 'cons)) (:array (%class-of-array a)) (t nil)))

(defun %cover-all (b)
  ;; whether T is a subtype of B
  (cond ((eq b t) (values t t))
        ((null b) (values nil t))
        ((eq (%tkind b) 'not) (if (null (cadr b)) (values t t) (values nil (%tatom-p (cadr b)))))
        ((eq (%tkind b) 'or)
         (let ((parts (cdr b)))
           (if (member t parts) (values t t)
               (let ((negs (remove-if-not (lambda (p) (eq (%tkind p) 'not)) parts)))
                 (dolist (n negs (values nil (notany (lambda (p) (or (eq (%tkind p) :unknown) (eq (%tkind p) 'and))) parts)))
                   (when (values (%sub (cadr n) (%tor (remove n parts)))) (return (values t t))))))))
        (t (values nil (not (eq (%tkind b) :unknown))))))

(defun subtypep (type-1 type-2 &optional environment)
  "Two values: whether TYPE-1 is a subtype of TYPE-2, and whether that answer is certain."
  (declare (ignore environment))
  (handler-case
      (if (eq type-1 type-2) (values t t) (%sub (%tnorm type-1) (%tnorm type-2)))
    (error () (values nil nil))))

;;; ---- #S: structures -----------------------------------------------------------------------------------------------

(defun %read-sharp-s (stream c n)
  "#S(name slot value ...): a structure made by NAME's keyword constructor."
  (declare (ignore c n))
  (let ((form (read stream t nil t)))
    (cond (*read-suppress* nil)
          ((not (and (consp form) (symbolp (car form)))) (error 'reader-error :stream stream))
          (t (let ((ctor (get (car form) '%struct-keyword-constructor)))
               (unless ctor (error 'reader-error :stream stream))
               (apply ctor (loop for (k v) on (cdr form) by #'cddr
                                 collect (intern (string k) "KEYWORD") collect v)))))))
(set-dispatch-macro-character #\# #\S #'%read-sharp-s %standard-readtable)
(set-dispatch-macro-character #\# #\S #'%read-sharp-s *readtable*)

;;; ---- ADJUST-ARRAY (CLHS 15) ---------------------------------------------------------------------------------------

(defun adjust-array (array new-dimensions &key (element-type nil et-p) (initial-element nil ie-p)
                                               (initial-contents nil ic-p) fill-pointer displaced-to displaced-index-offset)
  "ARRAY with the dimensions NEW-DIMENSIONS.  The elements whose subscripts are valid in both the old and the new
dimensions are kept (unless INITIAL-CONTENTS or DISPLACED-TO is given); new elements are INITIAL-ELEMENT.  FILL-POINTER
is T (the new size), an index, or NIL (keep the old one).  An actually adjustable array is changed and returned;
another array is left alone and a new one returned."
  (let* ((dims (if (listp new-dimensions) new-dimensions (list new-dimensions)))
         (et (array-element-type array)))
    (unless (= (length dims) (array-rank array))
      (error "ADJUST-ARRAY: ~S has rank ~D, not ~D" array (array-rank array) (length dims)))
    (when (and et-p (not (equal (upgraded-array-element-type element-type) et)))
      (error "ADJUST-ARRAY: the element type ~S does not match the array's ~S" element-type et))
    (when (and fill-pointer (not (array-has-fill-pointer-p array)))
      (error "ADJUST-ARRAY: ~S has no fill pointer" array))
    (when (and ic-p displaced-to) (error "ADJUST-ARRAY: :INITIAL-CONTENTS and :DISPLACED-TO together"))
    (let* ((size (reduce #'* dims))
           (fp (and (array-has-fill-pointer-p array)
                    (cond ((eq fill-pointer t) size)
                          (fill-pointer fill-pointer)
                          (t (min (fill-pointer array) size)))))   ; the old fill pointer, clipped to the new size
           (new (apply #'make-array dims :element-type et
                       (append (and fp (list :fill-pointer fp))
                               (and (adjustable-array-p array) (list :adjustable t))
                               (and displaced-to (list :displaced-to displaced-to :displaced-index-offset (or displaced-index-offset 0)))
                               (and ic-p (list :initial-contents initial-contents))
                               (and ie-p (not displaced-to) (list :initial-element initial-element))))))
      (unless (or ic-p displaced-to)                    ; keep the elements both shapes have
        (let ((old-dims (array-dimensions array)))
          (dotimes (i size)
            (let ((subs nil) (r i))
              (dolist (d (reverse dims)) (multiple-value-bind (q m) (floor r d) (push m subs) (setq r q)))
              (when (every #'< subs old-dims)
                (setf (row-major-aref new i) (apply #'aref array subs)))))))
      (if (adjustable-array-p array)
          (progn (%array-become array new)
                 (when (and (not (%advec-p array)) (not (%advec-p new))) (%note-adjustable array))
                 array)
          new))))

;;; ---- the environment (CLHS 25) -----------------------------------------------------------------------------------

(defun get-internal-run-time () "The processor time this process has used, in internal time units." (%run-time))
(defun lisp-implementation-type () "The name of this Lisp." "NeoGenera")
(defun lisp-implementation-version () "The version of this Lisp." *ng-version*)
(defun machine-type () "The kind of processor, as uname reports it." (nth 4 (%uname)))
(defun machine-version () "The version of the processor: not known here, so NIL." nil)
(defun machine-instance () "The name of this computer." (nth 1 (%uname)))
(defun software-type () "The operating system's name." (nth 0 (%uname)))
(defun software-version () "The operating system's release." (nth 2 (%uname)))
(defun short-site-name () "The short name of this site: not known, so NIL." nil)
(defun long-site-name () "The long name of this site: not known, so NIL." nil)

(defun gc-statistics ()
  "A property list describing the garbage collector: :collections, :minor and :major (counts), :minor-ms, :major-ms
and :gc-ms (total milliseconds spent collecting), :longest-ms (the longest single pause), :heap-bytes (in use now),
:semispace-bytes (the size of each old-generation space) and :recent-gc-percent (the share of wall time spent
collecting over the span of the recorded recent collections, or NIL when there are none)."
  (destructuring-bind (minor major minor-ms major-ms longest) (%gc-stats)
    (destructuring-bind (obj cons semi count) (%heap-info)
      (list :collections count :minor minor :major major :minor-ms minor-ms :major-ms major-ms
            :gc-ms (+ minor-ms major-ms) :longest-ms longest :heap-bytes (+ obj cons) :semispace-bytes semi
            :recent-gc-percent (%recent-gc-percent (%gc-history))))))

(defun %recent-gc-percent (history)
  (when history
    (let* ((oldest (car (last history))) (span-ms (+ (* 1000 (third oldest)) (second oldest))))
      (if (> span-ms 0) (/ (* 100.0 (reduce #'+ (mapcar #'second history))) span-ms) 0.0))))

(defun gc-history (&optional (n 64))
  "The most recent N (at most 64) collections, newest first, each a property list: :kind (:minor or :major), :ms (the
pause), :seconds-ago (since it finished), :before-bytes and :after-bytes (for a minor collection, the nursery bytes
before and the bytes promoted; for a major one, the heap before and the live data after)."
  (let ((h (%gc-history)) (out nil) (i 0))
    (loop while (and h (< i n))
          do (destructuring-bind (majorp ms ago before after) (car h)
               (setq out (cons (list :kind (if majorp :major :minor) :ms ms :seconds-ago ago :before-bytes before :after-bytes after) out)))
             (setq h (cdr h) i (+ i 1)))
    (nreverse out)))

(defun %kb (n) (format nil "~:DK" (floor n 1024)))

(defun show-gc-status (&optional (stream *standard-output*) (recent 10))
  "Print the garbage collector's state: heap use, collections, time spent collecting, the longest pause, the recent
GC load, and the RECENT most recent collections."
  (let ((s (gc-statistics)))
    (format stream "~&Heap in use ~A (each old space ~A)~%" (%kb (getf s :heap-bytes)) (%kb (getf s :semispace-bytes)))
    (format stream "Collections ~D: ~D minor (~,1F ms), ~D major (~,1F ms); ~,1F ms in all, longest pause ~,1F ms~%"
            (getf s :collections) (getf s :minor) (getf s :minor-ms) (getf s :major) (getf s :major-ms)
            (getf s :gc-ms) (getf s :longest-ms))
    (let ((h (gc-history)))
      (when h
        (format stream "Recent GC load ~,1F% of wall time over the last ~D collections (~,1F s)~%"
                (getf s :recent-gc-percent) (length h)
                (let ((o (car (last h)))) (+ (getf o :seconds-ago) (/ (getf o :ms) 1000))))
        (when (> recent 0) (format stream "~%  Kind    Pause ms   Ago (s)      Before -> After~%"))
        (dolist (e (subseq h 0 (min recent (length h))))
          (format stream "  ~5A ~10,2F ~9,1F ~11@A -> ~A~%" (string-downcase (symbol-name (getf e :kind)))
                  (getf e :ms) (getf e :seconds-ago) (%kb (getf e :before-bytes)) (%kb (getf e :after-bytes)))))))
  (values))

(defun room (&optional (x :default))
  "Print how memory is used and what the garbage collector has done (with X true, also the recent collections)."
  (show-gc-status *standard-output* (if (eq x t) 10 0)))

(defun ed (&optional x)
  "Edit X (a pathname, string or function name) in the editor, when the window system is running."
  (if (fboundp 'edit)
      (funcall 'edit x)
      (error "ED: the editor is part of the window system; start NeoGenera without --no-toplevel and use :Edit")))

(defvar *modules* nil "The names of the modules that have been PROVIDEd.")
(defun provide (module-name)
  "Record that MODULE-NAME (a string designator) has been loaded."
  (pushnew (string module-name) *modules* :test #'string=)
  t)
(defun require (module-name &optional pathnames)
  "Load MODULE-NAME unless it has been PROVIDEd: from PATHNAMES when given, else as a system (LOAD-SYSTEM)."
  (let ((name (string module-name)))
    (unless (member name *modules* :test #'string=)
      (cond (pathnames (dolist (p (if (listp pathnames) pathnames (list pathnames))) (load p)))
            ((fboundp 'load-system) (funcall 'load-system name))
            (t (error "REQUIRE: don't know how to load module ~A" name))))
    t))

;;; ---- the full lambda lists of the early sequence, string and character functions (CLHS 13, 14, 16, 17, 21) -------
;;; 00-base and 20-seq define simpler versions that the system is built with; these replace them.

(defun %need-char (c) (if (characterp c) c (error 'type-error :datum c :expected-type 'character)))
(defun %codes-ordered (test chars)
  (do ((l chars (cdr l))) ((null (cdr l)) (%need-char (car l)) t)
    (unless (funcall test (char-code (%need-char (car l))) (char-code (%need-char (cadr l)))) (return nil))))
(defun char= (character &rest more) "True when all the characters are the same." (%codes-ordered #'= (cons character more)))
(defun char< (character &rest more) "True when the characters are in increasing order." (%codes-ordered #'< (cons character more)))
(defun char> (character &rest more) "True when the characters are in decreasing order." (%codes-ordered #'> (cons character more)))
(defun char<= (character &rest more) "True when the characters are in non-decreasing order." (%codes-ordered #'<= (cons character more)))
(defun char>= (character &rest more) "True when the characters are in non-increasing order." (%codes-ordered #'>= (cons character more)))
(defun char/= (character &rest more)
  "True when no two of the characters are the same."
  (do ((l (cons character more) (cdr l))) ((null l) t)
    (%need-char (car l))
    (when (member (car l) (cdr l)) (return nil))))
(defun char-equal (character &rest more)
  "True when all the characters are the same, ignoring case."
  (%chars-ordered #'= (mapcar #'%need-char (cons character more))))

(defun character (character)
  "The character that the character designator CHARACTER (a character, or a string or symbol of length one) names."
  (cond ((characterp character) character)
        ((and (stringp character) (= (length character) 1)) (char character 0))
        ((and (symbolp character) (= (length (symbol-name character)) 1)) (char (symbol-name character) 0))
        (t (error 'type-error :datum character :expected-type 'character))))

(defun %string-bounds (s start end)
  (let ((n (length s)) (e (or end (length s))))
    (unless (and (integerp start) (integerp e) (<= 0 start e n))
      (error 'type-error :datum (if (and (integerp start) (<= 0 start n)) end start) :expected-type `(integer 0 ,n)))
    e))
(defun %case-range (s start end fn)                    ; apply FN to the characters of S from START to END, in place
  (let ((e (%string-bounds s start end)))
    (do ((i start (+ i 1))) ((>= i e) s) (setf (char s i) (funcall fn (char s i))))))
(defun %capitalize-range (s start end)
  (let ((e (%string-bounds s start end)) (word nil))
    (do ((i start (+ i 1))) ((>= i e) s)
      (let ((c (char s i)))
        (if (alphanumericp c)                          ; a word is a run of letters and digits
            (progn (setf (char s i) (if word (char-downcase c) (char-upcase c))) (setq word t))
            (setq word nil))))))
(defun %string-copy (string) (let ((s (string string))) (if (simple-string-p s) (copy-seq s) (coerce (%elt-list s) 'simple-string))))

(defun string-upcase (string &key (start 0) end)
  "A copy of the string designator STRING with the characters from START to END in upper case."
  (%case-range (%string-copy string) start end #'char-upcase))
(defun string-downcase (string &key (start 0) end)
  "A copy of the string designator STRING with the characters from START to END in lower case."
  (%case-range (%string-copy string) start end #'char-downcase))
(defun string-capitalize (string &key (start 0) end)
  "A copy of the string designator STRING with each word from START to END capitalized (its first character in upper
case, the rest in lower case); a word is a run of letters and digits."
  (%capitalize-range (%string-copy string) start end))
(defun nstring-upcase (string &key (start 0) end)
  "Put the characters of STRING from START to END in upper case, in place; return STRING."
  (%case-range string start end #'char-upcase))
(defun nstring-downcase (string &key (start 0) end)
  "Put the characters of STRING from START to END in lower case, in place; return STRING."
  (%case-range string start end #'char-downcase))
(defun nstring-capitalize (string &key (start 0) end)
  "Capitalize the words of STRING from START to END in place; return STRING."
  (%capitalize-range string start end))

(defun write-string (string &optional stream &key (start 0) end)
  "Write the characters of STRING from START to END to STREAM; return STRING."
  (let ((s (%out stream)))
    (if (%native-stream-p s)
        (%c-write-string string s start end)
        (stream-write-string s (%to-simple-string string) start end))
    string))
(defun write-line (string &optional stream &key (start 0) end)
  "Write the characters of STRING from START to END to STREAM, then a newline; return STRING."
  (write-string string stream :start start :end end)
  (terpri stream)
  string)

(defun make-string-output-stream (&key (element-type 'character))
  "A stream that collects the characters written to it, for GET-OUTPUT-STREAM-STRING."
  (declare (ignore element-type))
  (%make-string-output-stream))

(defun make-string (size &rest args)
  "A simple string of SIZE characters, each :INITIAL-ELEMENT (a space by default); :ELEMENT-TYPE must be a subtype of
CHARACTER.  As an extension the fill character may also be given as a second positional argument."
  (if (characterp (car args))
      (%make-string size (car args))
      (progn
        (when (oddp (length args)) (error 'program-error))
        (unless (getf args :allow-other-keys)
          (do ((l args (cddr l))) ((null l))
            (unless (member (car l) '(:initial-element :element-type :allow-other-keys))
              (error 'program-error))))
        (let ((ie (getf args :initial-element #\Space)) (et (getf args :element-type 'character)))
          (unless (subtypep et 'character) (error "MAKE-STRING: ~S is not a character type" et))
          (%make-string size ie)))))

(defun union (list-1 list-2 &key key test test-not)
  "The elements that are in LIST-1 or LIST-2 (or both)."
  (let ((r list-2))
    (dolist (x list-1) (unless (%in-set x list-2 key test test-not) (push x r)))
    r))
(defun intersection (list-1 list-2 &key key test test-not)
  "The elements of LIST-1 that are also in LIST-2."
  (let ((r nil)) (dolist (x list-1) (when (%in-set x list-2 key test test-not) (push x r))) (nreverse r)))
(defun set-difference (list-1 list-2 &key key test test-not)
  "The elements of LIST-1 that are not in LIST-2."
  (let ((r nil)) (dolist (x list-1) (unless (%in-set x list-2 key test test-not) (push x r))) (nreverse r)))
(defun subsetp (list-1 list-2 &key key test test-not)
  "True when every element of LIST-1 is in LIST-2."
  (dolist (x list-1 t) (unless (%in-set x list-2 key test test-not) (return nil))))

(defun search (sequence-1 sequence-2 &key from-end test test-not key (start1 0) end1 (start2 0) end2)
  "The index in SEQUENCE-2 where the subsequence of SEQUENCE-1 from START1 to END1 first matches (the last, with
FROM-END), comparing elements through KEY with TEST; NIL when there is none."
  (let* ((e1 (%string-bounds sequence-1 start1 end1)) (e2 (%string-bounds sequence-2 start2 end2))
         (n (- e1 start1)))
    (if (and (stringp sequence-1) (stringp sequence-2) (not from-end) (null test) (null test-not) (null key)
             (= start1 0) (null end1) (null end2) (simple-string-p sequence-1) (simple-string-p sequence-2))
        (%string-search sequence-1 sequence-2 start2)
        (let ((v1 (coerce (subseq sequence-1 start1 e1) 'simple-vector))
              (v2 (coerce (subseq sequence-2 start2 e2) 'simple-vector))
              (found nil))
          (dotimes (i (+ (- (length v2) n) 1) (and found (+ found start2)))
            (when (dotimes (j n t)
                    (unless (%satisfies (%key key (svref v1 j)) (svref v2 (+ i j)) key test test-not) (return nil)))
              (setq found i)
              (unless from-end (return (+ i start2)))))))))

(defun concatenate (result-type &rest sequences)
  "A new sequence of type RESULT-TYPE holding the elements of SEQUENCES in order."
  (when (and (member result-type '(string simple-string)) (every #'stringp sequences))
    (return-from concatenate (apply #'%string-concat sequences)))
  (let ((elements (apply #'append (mapcar #'%elt-list sequences))))
    (cond ((subtypep result-type 'list)
           (when (or (and (subtypep result-type 'cons) (null elements)) (and (subtypep result-type 'null) elements))
             (error 'type-error :datum elements :expected-type result-type))
           elements)
          (t (replace (make-sequence result-type (length elements)) elements)))))

;;; ---- the full lambda lists of the early list and sequence functions (CLHS 14, 17) --------------------------------

(defun /= (number &rest more-numbers)
  "True when no two of the numbers are equal."
  (unless (numberp number) (error 'type-error :datum number :expected-type 'number))
  (do ((l (cons number more-numbers) (cdr l))) ((null l) t)
    (dolist (y (cdr l)) (when (= (car l) y) (return-from /= nil)))))

(defun maplist (function list &rest more-lists)
  "A list of the results of calling FUNCTION on LIST and MORE-LISTS, then on their successive CDRs, until one runs out."
  (let ((acc nil))
    (do ((ls (cons list more-lists) (mapcar #'cdr ls)))
        ((some #'atom ls) (nreverse acc))
      (push (apply function ls) acc))))

(defun rassoc (item alist &key key test test-not)
  "The first pair of ALIST whose cdr (through KEY) matches ITEM under TEST or TEST-NOT."
  (dolist (p alist nil) (when (and p (%satisfies item (cdr p) key test test-not)) (return p))))

(defun adjoin (item list &key key test test-not)
  "LIST with ITEM added at the front unless it is already there (compared through KEY with TEST or TEST-NOT)."
  (if (%in-set item list key test test-not) list (cons item list)))

(defun subst (new old tree &key key test test-not)
  "A copy of TREE with every subtree that matches OLD (through KEY, under TEST or TEST-NOT) replaced by NEW."
  (%subst-tree new (lambda (y) (%satisfies old y nil test test-not)) tree key))

;; SUBLIS and NSUBLIS call the test with the subtree (through KEY) first and the alist key second
(defun %sublis-pair (alist x key test test-not)
  (let ((k (%key key x)))
    (dolist (p alist nil)
      (when (and p (cond (test (funcall test k (car p))) (test-not (not (funcall test-not k (car p)))) (t (eql k (car p)))))
        (return p)))))
(defun sublis (alist tree &key key test test-not)
  "A copy of TREE with every subtree that matches a key of ALIST (through KEY, under TEST or TEST-NOT) replaced by the
corresponding value; unchanged parts are shared."
  (labels ((find-pair (x) (%sublis-pair alist x key test test-not))
           (walk (x) (let ((p (find-pair x)))
                       (cond (p (cdr p))
                             ((consp x) (let ((a (walk (car x))) (d (walk (cdr x))))
                                          (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
                             (t x)))))
    (walk tree)))

(defun tree-equal (tree-1 tree-2 &key test test-not)
  "True when TREE-1 and TREE-2 have the same shape and their leaves match under TEST or TEST-NOT (EQL by default)."
  (cond ((and (consp tree-1) (consp tree-2))
         (and (tree-equal (car tree-1) (car tree-2) :test test :test-not test-not)
              (tree-equal (cdr tree-1) (cdr tree-2) :test test :test-not test-not)))
        ((or (consp tree-1) (consp tree-2)) nil)
        (t (%satisfies tree-1 tree-2 nil test test-not))))

(defun reduce (function sequence &key key from-end (start 0) end (initial-value nil iv-p))
  "Combine the elements of SEQUENCE from START to END (through KEY) with the two-argument FUNCTION, from the left (or
the right, with FROM-END), starting with INITIAL-VALUE when it is given."
  (let* ((e (%string-bounds sequence start end))
         (items (if (listp sequence)
                    (let ((acc nil) (i 0))
                      (dolist (x sequence) (when (>= i e) (return)) (when (>= i start) (push x acc)) (setq i (+ i 1)))
                      (nreverse acc))
                    (let ((acc nil)) (do ((i (- e 1) (- i 1))) ((< i start) acc) (push (aref sequence i) acc))))))
    (when key (setq items (mapcar key items)))
    (when from-end (setq items (reverse items)))
    (cond ((null items) (if iv-p initial-value (funcall function)))
          (t (let ((acc (if iv-p initial-value (car items))))
               (dolist (x (if iv-p items (cdr items)) acc)
                 (setq acc (if from-end (funcall function x acc) (funcall function acc x)))))))))

(defun %remove-matching (pred sequence key start end count from-end)
  ;; the elements of SEQUENCE except those from START to END that satisfy PRED (through KEY): the first COUNT of them,
  ;; or the last COUNT with FROM-END; a list of the same kind of sequence
  (let* ((e (%string-bounds sequence start end))
         (items (%elt-list sequence))
         (hits (let ((acc nil) (i 0))
                 (dolist (x items) (when (and (<= start i) (< i e) (funcall pred (%key key x))) (push i acc)) (setq i (+ i 1)))
                 (nreverse acc))))
    (when (and count (< count 0)) (setq count 0))
    (when (and count (< count (length hits)))
      (setq hits (if from-end (last hits count) (subseq hits 0 count))))
    (cond ((null hits) (if (listp sequence) sequence (copy-seq sequence)))
          (t (let ((keep nil) (i 0))
               (dolist (x items) (if (and hits (= i (car hits))) (pop hits) (push x keep)) (setq i (+ i 1)))
               (setq keep (nreverse keep))
               (if (listp sequence)
                   keep
                   (replace (make-array (length keep) :element-type (array-element-type sequence)) keep)))))))

(defun remove-if (predicate sequence &key key from-end (start 0) end count)
  "A copy of SEQUENCE without the elements from START to END that satisfy PREDICATE (through KEY): all of them, or the
first COUNT (the last COUNT with FROM-END)."
  (%remove-matching predicate sequence key start end count from-end))
(defun remove-if-not (predicate sequence &key key from-end (start 0) end count)
  "A copy of SEQUENCE without the elements from START to END that do not satisfy PREDICATE (through KEY)."
  (%remove-matching (complement predicate) sequence key start end count from-end))
(defun remove (item sequence &key key test test-not from-end (start 0) end count)
  "A copy of SEQUENCE without the elements from START to END that match ITEM (through KEY, under TEST or TEST-NOT)."
  (%remove-matching (lambda (y) (%satisfies item y nil test test-not)) sequence key start end count from-end))
(defun delete-if (predicate sequence &rest keys)
  "Like REMOVE-IF, but SEQUENCE may be destroyed."
  (apply #'remove-if predicate sequence keys))
(defun delete-if-not (predicate sequence &rest keys)
  "Like REMOVE-IF-NOT, but SEQUENCE may be destroyed."
  (apply #'remove-if-not predicate sequence keys))
(defun delete (item sequence &rest keys)
  "Like REMOVE, but SEQUENCE may be destroyed."
  (apply #'remove item sequence keys))

;;; ---- backquote as data ------------------------------------------------------------------------------------------
;;; The reader expands a backquote itself; a QUASIQUOTE form (a nested backquote, or one built by a program) is
;;; expanded the same way when it is evaluated or compiled.

(defmacro quasiquote (template)
  "The backquote `TEMPLATE: TEMPLATE with its UNQUOTE (,) and UNQUOTE-SPLICING (,@) parts evaluated."
  (%bq-expand template))

(defun remove-duplicates (sequence &rest keys &key key test test-not from-end (start 0) end)
  "A copy of SEQUENCE in which, of the elements from START to END that match each other (through KEY, under TEST or
TEST-NOT), only the last is kept (the first, with FROM-END)."
  (declare (ignore key test test-not from-end start end))
  (apply #'delete-duplicates sequence keys))      ; DELETE-DUPLICATES (above) does not destroy its argument
