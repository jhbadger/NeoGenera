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

(defun %file-stream-p (x) (if (member (%stream-kind x) '(:input-file :output-file)) t nil))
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
  (labels ((find-pair (x) (dolist (p alist nil) (when (and p (%satisfies (car p) (%key key x) nil test test-not)) (return p))))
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

(defvar *print-readably* nil "When true, printing an object that cannot be read back signals PRINT-NOT-READABLE.  Not acted on here.")
(defvar *print-lines* nil "When true, the most lines the pretty printer prints.  Not acted on here.")
(defvar *print-array* t "When true, arrays print their contents.")
(defvar *print-gensym* t "When true, uninterned symbols print with #: in front.")
(defvar *read-base* 10 "The radix the reader reads integers in.  Only 10 is supported.")
(defvar *read-default-float-format* 'single-float "The float format that reads without an exponent marker.  All floats are doubles here.")

(define-condition print-not-readable (error)
  ((object :initarg :object :initform nil :reader print-not-readable-object))
  (:documentation "Printing an object readably was asked for, and it cannot be printed readably.")
  (:report (lambda (c s) (format s "~S cannot be printed readably" (print-not-readable-object c)))))

;;; The pretty-print dispatch table: an alist of (type-specifier priority . function), highest priority first.  PPRINT
;;; and the pretty printer here do not consult it; the operators that manage it work.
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
    nil))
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

(defun read-byte (stream &optional (eof-error-p t) eof-value)
  "The next byte of the file STREAM, or EOF-VALUE at the end when EOF-ERROR-P is false."
  (let ((b (%read-byte stream)))
    (cond (b b)
          (eof-error-p (error 'end-of-file :stream stream))
          (t eof-value))))
(defun write-byte (byte stream)
  "Write BYTE (an integer from 0 to 255) to the file STREAM, and return it."
  (%write-byte stream byte))

(defun %bytes-p (sequence stream)
  ;; whether READ-/WRITE-SEQUENCE moves bytes rather than characters
  (and (%file-stream-p stream) (not (stringp sequence))
       (let ((et (array-element-type sequence))) (and (not (eq et 'character)) (not (eq et 't))))))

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
  (if (and (eq (%stream-kind stream) :terminal) (not (listen stream)))
      nil
      (read-char stream eof-error-p eof-value)))
(defun read-preserving-whitespace (&optional (stream *standard-input*) (eof-error-p t) eof-value recursive-p)
  "Like READ; the whitespace that ends a token is left in the stream (as READ does here)."
  (read stream eof-error-p eof-value recursive-p))

(defun clear-input (&optional stream) "Discard input that is buffered for STREAM (nothing is, here)." (declare (ignore stream)) nil)
(defun clear-output (&optional stream) "Discard output that is buffered for STREAM (here: it is sent instead)." (finish-output (or stream *standard-output*)) nil)

(defun %need-file-stream (stream)
  (unless (%file-stream-p stream) (error 'type-error :datum stream :expected-type 'file-stream)))
(defun file-length (stream) "The length in bytes of the file STREAM is open on." (%need-file-stream stream) (%file-length stream))
(defun file-position (stream &optional (position nil position-p))
  "The position of STREAM (a byte offset for a file, a character index for a string stream), or NIL; with POSITION
(an index, :START or :END), move there and return whether that worked."
  (if position-p
      (%file-position stream (case position (:start 0) (:end (or (%file-length stream) (%file-position stream))) (t position)))
      (%file-position stream)))
(defun file-string-length (stream object)
  "The number of bytes writing OBJECT (a string or character) to STREAM would take."
  (declare (ignore stream))
  (utf8-length (if (characterp object) (string object) object)))
(defun file-author (pathspec) "The author of the file PATHSPEC names: not known here, so NIL." (declare (ignore pathspec)) nil)

(defun stream-element-type (stream)
  "The type of the elements STREAM reads or writes: CHARACTER (file streams also move bytes with READ-BYTE and WRITE-BYTE)."
  (declare (ignore stream))
  'character)
(defun stream-external-format (stream) "The external format of STREAM: :UTF-8." (declare (ignore stream)) :utf-8)
(defun interactive-stream-p (stream) "True when STREAM is the terminal." (eq (%stream-kind stream) :terminal))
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

(defun room (&optional (x :default))
  "Print how memory is used."
  (declare (ignore x))
  (format t "~&Heap: ~S~%Collections so far: ~D~%" (%heap-info) (%gc-count))
  (values))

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
