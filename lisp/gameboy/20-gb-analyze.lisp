;;;; 20-gb-analyze.lisp -- the Game Boy Tool Kit's compiler, first half: from source forms to typed nodes.
;;;;
;;;; A node is a list (KIND TYPE . REST).  Sizes and signedness are settled here, so the code generator only looks at types:
;;;;
;;;;   (:lit nil number)              a number whose type is still open         (:const type expr)      a link-time constant
;;;;   (:var type address)            a variable at a fixed address             (:elt type base index)  element INDEX of an array
;;;;   (:far type bank-node place)    PLACE, an :elt, :var or :ind, in another bank of the ROM
;;;;   (:ind type address-node)       memory at a computed address              (:set type place value)
;;;;   (:bin type op a b) (:un type op a) (:shift type n a) (:shiftv type direction a count)    (:conv type from a)
;;;;   (:cmp :bool op a b) (:and :bool a b) (:or :bool a b) (:not :bool a)
;;;;   (:if type test a b) (:seq type node...) (:call type routine args) (:asm type items)
;;;;   (:while :void test body exit) (:until :void body test exit) (:exit :void block value)
;;;;
;;;; Every variable of a routine has a fixed place in the routine's frame, and frames are laid out by the linker so that routines
;;;; that can be active together do not overlap (30-gb-build.lisp).  That is why routines cannot be recursive.

(in-package :gameboy)

(defvar *%routine* nil "The routine being compiled.")
(defvar *%env* nil "The local variables: (name type offset), innermost first.")
(defvar *%depth* 0 "Bytes of the frame in use.")
(defvar *%blocks* nil "The enclosing blocks: (name exit-label type), innermost first; loops are named NIL.")
(defvar *%label-count* 0)
(defvar *%strings* nil "String -> label.")
(defvar *%far* nil "The labels of the tables that are in other banks of the ROM than the code.")
(defvar *%pinned* nil "The labels of the tables that cannot be, because the game uses their addresses.")

(defvar *%code-banks* nil "True when the code does not fit in 32 KB, and routines are in other banks too (30-gb-build.lisp).")
(defvar *%far-strings* nil "String -> label, for texts in quotes that may be in any bank.")

(defun %far-p (o) (and (member (%object-label o) *%far* :test #'string=) t))
(defun %pin (o)
  (when (%object-rom o)
    (when (%far-p o) (%fail "The address of ~A is used after the table was moved to another bank" (%object-name o)))
    (pushnew (%object-label o) *%pinned* :test #'string=)))
(defun %bank-node (o) (list :const :u8 (if (%far-p o) (list :bank (%object-label o)) 1)))

(defun %new-label ()
  (setq *%label-count* (+ *%label-count* 1))
  (format nil "~A.~D" (%routine-name *%routine*) *%label-count*))

(defun %alloc (type)
  "A new variable of TYPE in the frame; returns its offset."
  (let ((o *%depth*))
    (setq *%depth* (+ o (%size type)))
    (setf (%routine-frame-size *%routine*) (max *%depth* (%routine-frame-size *%routine*)))
    o))

(defun %frame-address (offset) (list :frame (%routine-name *%routine*) offset))

(defun %kind (n) (car n))
(defun %type (n) (cadr n))
(defun %lit-p (n) (eq (car n) :lit))
(defun %lit (v) (list :lit nil v))
(defun %void () (list :seq :void))
(defun %const-int (n) (and (eq (car n) :const) (integerp (caddr n)) (caddr n)))

(defun %walk-p (test x)
  "Does TEST hold for any node or routine in the node X?"
  (cond ((consp x) (or (funcall test x) (some (lambda (y) (%walk-p test y)) x)))
        (t (funcall test x))))
(defun %calls-p (n) (%walk-p #'%routine-p n))
(defun %pure-p (n) (not (%walk-p (lambda (x) (or (%routine-p x) (and (consp x) (member (car x) '(:set :asm :exit :until :while))))) n)))
(defun %simple-p (n)
  "Can N be loaded through A alone, leaving the other registers?"
  (or (member (car n) '(:const :var))
      (and (eq (car n) :conv) (eq (caddr n) :u8) (member (cadr n) '(:u16 :i16)) (eq (car (cadddr n)) :var))))

;;; ---- types: conversions ----------------------------------------------------------------------------------------------------------

(defun %default-type (n)
  "The type a literal takes when nothing else decides."
  (if (%lit-p n)
      (let ((v (caddr n)))
        (cond ((member v '(t nil)) :bool) ((not (integerp v)) :fix) ((<= 0 v 255) :u8) ((<= -128 v -1) :i8) ((< v 0) :i16) (t :u16)))
      (%type n)))

(defun %typed (n) (if (%lit-p n) (%coerce n (%default-type n)) n))

(defun %coerce (n ty &optional lenient)
  "N as a value of type TY where that loses nothing; otherwise an error that names the conversion to write."
  (let ((from (%type n)))
    (cond ((%lit-p n) (list :const ty (%encode-number (caddr n) ty lenient)))
          ((eq from ty) n)
          ((eq from :void) (%fail "A form with no value is used where a ~A is wanted" ty))
          ((and (%fix-p from) (%fix-p ty)) (%retype n ty))
          ((or (and (eq from :u8) (member ty '(:u16 :i16))) (and (eq from :i8) (eq ty :i16))) (%convert n ty))
          (t (%fail "A ~A is used where a ~A is wanted; convert it with (~(~A~) ...)" from ty ty)))))

(defun %retype (n ty) (cons (car n) (cons ty (cddr n))))

(defun %convert (n ty)
  "An explicit conversion.  From fixed point to an integer gives the integer part."
  (let ((from (%type n)))
    (cond ((%lit-p n) (%coerce (if (and (not (%fix-p ty)) (rationalp (rational (caddr n)))) (%lit (floor (caddr n))) n) ty t))
          ((eq from ty) n)
          ((or (member from '(:void :bool)) (eq ty :bool)) (%fail "A ~A cannot be converted to ~A" from ty))
          ((and (= (%size from) (%size ty)) (eq (%fix-p from) (%fix-p ty)))
           (if (member (car n) '(:var :const :elt :ind)) (%retype n ty) (list :cast ty n)))
          ((%const-int n)
           (let* ((v (%const-int n)) (bits (* 8 (%size from))) (s (if (and (%signed-p from) (logbitp (- bits 1) v)) (- v (ash 1 bits)) v)))
             (list :const ty (logand (cond ((%fix-p from) (ash s -8)) ((%fix-p ty) (ash s 8)) (t s)) (- (ash 1 (* 8 (%size ty))) 1)))))
          ;; half of a word in memory is a byte in memory
          ((and (eq (car n) :var) (= (%size from) 2) (= (%size ty) 1))
           (list :var ty (%expr+ (caddr n) (if (%fix-p from) 1 0))))
          (t (list :conv ty from n)))))

(defun %coerce-operand (n ty comparing)
  "The number N as an operand beside something of type TY.  If it is too big, the other operand is what has to change."
  (handler-case (%coerce n ty (not comparing))
    (gb-error (e)
      (if (and (integerp (caddr n)) (member ty '(:u8 :i8)) (<= -32768 (caddr n) 65535))
          (%fail "~A; convert the ~A it is combined with, using (~(~A~) ...)" (gb-error-message e) ty (if (or (< (caddr n) 0) (eq ty :i8)) :i16 :u16))
          (error e)))))

(defun %unify (a b &optional comparing)
  "A and B with a common type, as two values."
  (cond ((and (%lit-p a) (%lit-p b)) (let ((ty (%default-type (if (< (caddr a) (caddr b)) b a)))) (values (%coerce a ty t) (%coerce b ty t))))
        ((%lit-p a) (values (%coerce-operand a (%type b) comparing) b))
        ((%lit-p b) (values a (%coerce-operand b (%type a) comparing)))
        (t (let ((x (%type a)) (y (%type b)))
             (cond ((eq x y) (values a b))
                   ((or (member x '(:void :bool)) (member y '(:void :bool))) (%fail "~A and ~A cannot be combined" x y))
                   ((not (eq (%fix-p x) (%fix-p y))) (%fail "~A and ~A cannot be combined; convert one with (~(~A~) ...)" x y (if (%fix-p x) x y)))
                   (t (let* ((size (max (%size x) (%size y)))
                             (ok-mix (or (eq (%signed-p x) (%signed-p y))
                                         (and (not (%signed-p x)) (= (%size x) 1) (= (%size y) 2))
                                         (and (not (%signed-p y)) (= (%size y) 1) (= (%size x) 2))))
                             (signed (if ok-mix (or (%signed-p x) (%signed-p y)) nil)))
                        (when (and comparing (not ok-mix)) (%fail "A signed ~A and an unsigned one cannot be compared; convert one" (if (%signed-p x) x y)))
                        (let ((ty (cond ((%fix-p x) (if signed :fix :ufix)) ((= size 1) (if signed :i8 :u8)) (t (if signed :i16 :u16)))))
                          (values (%widen a ty) (%widen b ty))))))))))

(defun %widen (n ty)
  "N as TY for arithmetic modulo its size: the sign may be reinterpreted."
  (if (and (eq (%type n) :i8) (eq ty :u16)) (%convert (%convert n :i16) :u16) (%convert n ty)))

(defun %bool (n)
  (cond ((and (%lit-p n) (member (caddr n) '(t nil))) (%coerce n :bool))
        ((eq (%type n) :bool) n)
        (t (%fail "A condition must be a comparison or a boolean, not a ~A (0 is not false; write (/= x 0))" (or (%type n) "number")))))

;;; ---- names -----------------------------------------------------------------------------------------------------------------------

(defun %find-object (name) (and (keywordp name) (gethash name (%game-objects *game*))))
(defun %find-routine (name) (and (keywordp name) (gethash name (%game-routines *game*))))

(defun %analyze-name (name)
  (let ((local (assoc name *%env*)))
    (if local
        (list :var (cadr local) (%frame-address (caddr local)))
        (multiple-value-bind (v constant) (gethash name (%game-consts *game*))
          (let ((o (%find-object name)))
            (cond ((and constant (not (consp v))) (%lit v))
                  ((and o (%object-dims o)) (%fail "~A is an array: use (aref ~(~A~) i) or (address-of ~(~A~))" name name name))
                  (o (list :var (%object-type o) (%object-label o)))
                  (t (%fail "~A is not a variable or a constant" name))))))))

(defun %need-object (name)
  (or (%find-object name) (%fail "~S is not the name of a variable or table" name)))

;;; ---- forms -----------------------------------------------------------------------------------------------------------------------

(defvar *%forms* (make-hash-table) "Operator -> function of the arguments, returning a node.")

(defmacro %defform (names lambda-list &body body)
  (let ((f (gensym)))
    `(let ((,f (lambda (%args) (destructuring-bind ,lambda-list %args ,@body))))
       (dolist (n ',(if (consp names) names (list names))) (setf (gethash n *%forms*) ,f)))))

(defun %form-text (form)
  "FORM as its author wrote it, more or less, and not too much of it."
  (let ((text (with-output-to-string (o)
                (labels ((show (x)
                           (cond ((consp x)
                                  (write-char #\( o)
                                  (loop (show (car x)) (setq x (cdr x))
                                        (cond ((consp x) (write-char #\Space o)) (x (write-string " . " o) (show x) (return)) (t (return))))
                                  (write-char #\) o))
                                 ((null x) (write-string "nil" o))
                                 ((symbolp x) (write-string (string-downcase (symbol-name x)) o))
                                 (t (prin1 x o)))))
                  (show form)))))
    (if (> (length text) 70) (concatenate 'string (subseq text 0 67) "...") text)))

(defun %expand-macro (macro form)
  (handler-case (%norm (apply macro (cdr form)))
    (gb-error (e) (error e))
    (error (e) (%fail "In ~A: ~A" (%form-text form) e))))

(defun %analyze (form)
  (cond ((or (realp form) (member form '(t nil))) (%lit form))
        ((characterp form) (%lit (char-code form)))
        ((stringp form) (list :const :u16 (%string-label form)))
        ((symbolp form) (%analyze-name form))
        ((not (and (consp form) (symbolp (car form)))) (%fail "~A is not a form" (%form-text form)))
        (t (let ((macro (gethash (car form) (%game-macros *game*))) (special (gethash (car form) *%forms*)) (r (%find-routine (car form))))
             (cond (macro (%analyze (%expand-macro macro form)))
                   (special (handler-case (funcall special (cdr form))
                              (gb-error (e) (error e))
                              (error (e) (%fail "In ~A: ~A" (%form-text form) e))))
                   ;; a text that is only printed can be in any bank; what else is done with its address is not known
                   ((and *%code-banks* (eq (car form) :print-at) (= (length form) 4) (stringp (cadddr form)))
                    (let ((l (%far-string-label (cadddr form))))
                      (%analyze (list :%print-far (list :%bank-of-label l) (cadr form) (caddr form) (list :%label l)))))
                   (r (%analyze-call r (cdr form)))
                   (t (%fail "~A is not a routine or an operator" (car form))))))))

(defun %string-label (s)
  (or (cdr (assoc s *%strings* :test #'string=))
      (let ((l (format nil "string.~D" (length *%strings*)))) (setq *%strings* (append *%strings* (list (cons s l)))) l)))

(defun %far-string-label (s)
  (or (cdr (assoc s *%far-strings* :test #'string=))
      (let ((l (format nil "text.~D" (length *%far-strings*)))) (push (cons s l) *%far-strings*) l)))

(defun %analyze-call (r args)
  (unless (= (length args) (length (%routine-params r)))
    (%fail "~A takes ~D argument~:P, not ~D" (%routine-name r) (length (%routine-params r)) (length args)))
  (when (%routine-interrupt r) (%fail "~A is an interrupt routine and cannot be called" (%routine-name r)))
  (pushnew (%routine-name r) (%routine-calls *%routine*))
  (list :call (or (%routine-returns r) :void) r
        (mapcar (lambda (p a)
                  (handler-case (%coerce (%analyze a) (cadr p))
                    (gb-error (e) (%fail "~A (the argument ~A of ~A)" (gb-error-message e) (car p) (%routine-name r)))))
                (%routine-params r) args)))

(defun %analyze-body (forms)
  "FORMS in sequence, the last one's value being the value."
  (cond ((null forms) (%void))
        ((null (cdr forms)) (%analyze (car forms)))
        (t (let* ((nodes (mapcar #'%analyze forms)) (l (%typed (car (last nodes))))) (list* :seq (%type l) (append (butlast nodes) (list l)))))))

(%defform :progn (&body body) (%analyze-body body))

(defun %analyze-let (bindings body sequential)
  (let ((outer *%env*) (new *%env*) (*%depth* *%depth*) (sets nil))
    (dolist (b bindings)
      (let* ((b (if (consp b) b (list b 0)))
             (name (car b)) (type (and (cddr b) (cadr b))) (form (if (cddr b) (caddr b) (cadr b))))
        (unless (keywordp name) (%fail "~S is not a variable name" name))
        (when (and type (not (%type-p type))) (%fail "~S is not a type" type))
        (let* ((v (let ((*%env* (if sequential new outer))) (%analyze form)))
               (v (if type (%coerce v type) (%typed v))))
          (when (eq (%type v) :void) (%fail "The initial value of ~A has no value" name))
          (let ((o (%alloc (%type v))))
            (push (list :set (%type v) (list :var (%type v) (%frame-address o)) v) sets)
            (push (list name (%type v) o) new)))))
    (let* ((*%env* new) (b (%typed (%analyze-body body)))) (list* :seq (%type b) (append (nreverse sets) (list b))))))

(%defform :let (bindings &body body) (%analyze-let bindings body nil))
(%defform :let* (bindings &body body) (%analyze-let bindings body t))

;;; conditionals

(defun %make-if (test a b)
  (let ((c (%const-int test)))
    (cond (c (if (= c 0) b a))
          ;; a branch that leaves has any type
          ((%never-ends-p a) (let ((b (%typed b))) (list :if (%type b) test a b)))
          ((%never-ends-p b) (let ((a (%typed a))) (list :if (%type a) test a b)))
          ((or (eq (%type a) :void) (eq (%type b) :void)) (list :if :void test a b))
          ((and (%lit-p a) (%lit-p b)) (multiple-value-bind (x y) (if (member (caddr a) '(t nil)) (values (%typed a) (%typed b)) (%unify a b)) (list :if (%type x) test x y)))
          ((%lit-p a) (list :if (%type b) test (%coerce a (%type b)) b))
          ((%lit-p b) (list :if (%type a) test a (%coerce b (%type a))))
          ((eq (%type a) (%type b)) (list :if (%type a) test a b))
          (t (list :if :void test a b)))))        ; no common type: usable for effect only

(%defform :if (test a &optional (b nil b-p)) (%make-if (%bool (%analyze test)) (%analyze a) (if b-p (%analyze b) (%void))))
(%defform :when (test &body body) (list :if :void (%bool (%analyze test)) (%analyze-body body) (%void)))
(%defform :unless (test &body body) (list :if :void (%bool (%analyze test)) (%void) (%analyze-body body)))

(defun %analyze-cond (clauses)
  (cond ((null clauses) (%void))
        ((and (consp (car clauses)) (eq (caar clauses) t)) (%analyze-body (cdar clauses)))
        (t (%make-if (%bool (%analyze (caar clauses))) (%analyze-body (cdar clauses)) (%analyze-cond (cdr clauses))))))
(%defform :cond (&rest clauses) (%analyze-cond clauses))

(%defform :case (key &rest clauses)
  (if (symbolp key)
      (%analyze-cond (mapcar (lambda (c)
                               (cons (cond ((member (car c) '(t :otherwise)) t)
                                           ((consp (car c)) (cons :or (mapcar (lambda (k) (list := key k)) (car c))))
                                           (t (list := key (car c))))
                                     (cdr c)))
                             clauses))
      (%analyze (list :let (list (list :%key key)) (list* :case :%key clauses)))))

(defun %fold-logic (kind nodes)
  (if (null (cdr nodes)) (car nodes) (list kind :bool (car nodes) (%fold-logic kind (cdr nodes)))))
(%defform :and (&rest forms) (if forms (%fold-logic :and (mapcar (lambda (f) (%bool (%analyze f))) forms)) (%lit t)))
(%defform :or (&rest forms) (if forms (%fold-logic :or (mapcar (lambda (f) (%bool (%analyze f))) forms)) (%lit nil)))
(%defform (:not :null) (x) (list :not :bool (%bool (%analyze x))))

;;; loops and exits

(defmacro %with-loop ((exit) &body body)
  `(let* ((,exit (%new-label)) (*%blocks* (cons (list nil ,exit :void) *%blocks*))) ,@body))

(%defform :loop (&body body) (%with-loop (x) (list :while :void (%coerce (%lit t) :bool) (%analyze-body body) x)))
(%defform :while (test &body body) (%with-loop (x) (list :while :void (%bool (%analyze test)) (%analyze-body body) x)))

(%defform :dotimes ((var limit) &body body)
  (let* ((*%depth* *%depth*) (lim (%analyze limit)) (n (and (%lit-p lim) (caddr lim))))
    (when (and n (not (and (integerp n) (<= 0 n 65535)))) (%fail "~S is not a number of times" n))
    (when (and (not n) (not (member (%type lim) '(:u8 :u16)))) (%fail "The limit of DOTIMES must be a u8 or a u16, not a ~A" (%type lim)))
    (if (eql n 0)
        (%void)
        (let* ((ty (cond ((not n) (%type lim)) ((<= n 256) :u8) (t :u16)))
               (i (list :var ty (%frame-address (%alloc ty))))
               (limit-var (unless n (list :var ty (%frame-address (%alloc ty)))))
               (mask (if (eq ty :u8) 255 65535)))
          (%with-loop (x)
            (let* ((*%env* (cons (list var ty (caddr (caddr i))) *%env*))
                   (step (list :set ty i (list :bin ty :+ i (list :const ty 1)))) (b (%analyze-body body)))
              (if n
                  (list :seq :void (list :set ty i (list :const ty 0))
                        (list :until :void (list :seq :void b step) (list :cmp :bool := i (list :const ty (logand n mask))) x))
                  (list :seq :void (list :set ty limit-var lim) (list :set ty i (list :const ty 0))
                        (list :while :void (list :cmp :bool :< i limit-var) (list :seq :void b step) x)))))))))

(defun %analyze-exit (block value)
  (let ((ty (caddr block)))
    (cond ((eq ty :void) (when value (%fail "This RETURN has a value, and nothing takes it")) (list :exit :void block nil))
          (value (list :exit :void block (%coerce (%analyze (car value)) ty)))
          (t (%fail "RETURN-FROM ~A needs a value" (car block))))))
(%defform :return (&rest value) (%analyze-exit (or (assoc nil *%blocks*) (%fail "RETURN outside a loop; use RETURN-FROM with the routine's name")) value))
(%defform :return-from (name &rest value) (%analyze-exit (or (assoc name *%blocks*) (%fail "There is no block ~A" name)) value))

;;; places

(defun %index (i)
  (let ((i (%typed i))) (if (member (%type i) '(:u8 :u16)) i (%fail "A subscript must be a u8 or a u16, not a ~A" (%type i)))))

(%defform :aref (name &rest subscripts)
  (let* ((o (%need-object name)) (dims (%object-dims o)) (size (%size (%object-type o))) (nodes (mapcar #'%analyze subscripts)))
    (unless (and dims (= (length dims) (length nodes))) (%fail "~A has ~D dimension~:P, not ~D" name (length dims) (length nodes)))
    (mapc (lambda (n d) (when (and (%lit-p n) (not (and (integerp (caddr n)) (< -1 (caddr n) d)))) (%fail "The subscript ~A is outside ~A" (caddr n) name)))
          nodes dims)
    (let ((index (car nodes)) (total (car dims)))
      (loop for n in (cdr nodes) for d in (cdr dims)
            do (setq total (* total d)
                     index (%arith :+ (%arith :* (if (or (%lit-p index) (<= total 256)) index (%convert index :u16)) (%lit d)) n)))
      (let ((place (if (%lit-p index)
                       (list :var (%object-type o) (%expr+ (%object-label o) (* size (caddr index))))
                       (list :elt (%object-type o) (%object-label o) (%index index)))))
        (if (%far-p o) (list :far (%object-type o) (%bank-node o) place) place)))))

(defun %analyze-address (form) (%coerce (%typed (%analyze form)) :u16))
(defun %make-ind (ty a) (if (eq (car a) :const) (list :var ty (caddr a)) (list :ind ty a)))
(%defform :peek (address) (%make-ind :u8 (%analyze-address address)))
(%defform :peek16 (address) (%make-ind :u16 (%analyze-address address)))
(%defform :poke (address value) (list :set :u8 (%make-ind :u8 (%analyze-address address)) (%coerce (%analyze value) :u8)))
(%defform :address-of (name)
  (let ((r (%find-routine name)))
    (if r (%fail "The address of a routine is not available") (let ((o (%need-object name))) (%pin o) (list :const :u16 (%object-label o))))))
;; for the library, which knows what to do with an address in another bank
(%defform :%address (name) (list :const :u16 (%object-label (%need-object name))))
(%defform :%label (label) (list :const :u16 label))
(%defform :%bank-of-label (label) (list :const :u8 (list :bank label)))
(%defform :%bank-of (name) (%bank-node (%need-object name)))
(%defform :%far-peek (bank address) (list :far :u8 (%analyze bank) (list :ind :u8 (%analyze-address address))))
(%defform :length (name) (%lit (%object-count (%need-object name))))
(%defform :array-dimension (name n) (%lit (or (nth n (%object-dims (%need-object name))) (%fail "~A has no dimension ~A" name n))))

(defun %analyze-place (form)
  (let ((n (%analyze form)))
        (let ((o (cond ((symbolp form) (and (not (assoc form *%env*)) (%find-object form)))
                   ((eq (car form) :aref) (%find-object (cadr form))))))
      (when (and o (%object-rom o)) (%fail "~A is in the ROM and cannot be changed" (%object-name o))))
    (unless (member (car n) '(:var :elt :ind)) (%fail "~A is not a place that can be set" (%form-text form)))
    n))

(%defform (:setf :setq) (&rest pairs)
  (when (or (null pairs) (oddp (length pairs))) (%fail "SETF needs pairs of places and values"))
  (let ((sets (loop for (p v) on pairs by #'cddr
                    collect (let ((place (%analyze-place p))) (list :set (%type place) place (%coerce (%analyze v) (%type place)))))))
    (if (cdr sets) (list* :seq (%type (car (last sets))) sets) (car sets))))

(defun %analyze-step (op place delta)
  "INCF and DECF; a subscript with side effects is evaluated once."
  (let ((n (%analyze-place place)))
    (if (or (eq (car n) :var) (%pure-p (cadddr n)) (not (eq (car n) :elt)))
        (progn
          (when (and (eq (car n) :ind) (not (%pure-p (caddr n)))) (%fail "The address in this INCF or DECF has side effects; put it in a variable"))
          (list :set (%type n) n (%coerce (%arith op n (%analyze delta)) (%type n))))
        (%fail "The subscript in this INCF or DECF has side effects; put it in a variable"))))
(%defform :incf (place &optional (delta 1)) (%analyze-step :+ place delta))
(%defform :decf (place &optional (delta 1)) (%analyze-step :- place delta))

;;; arithmetic

(defun %power-of-2 (n) (and (integerp n) (> n 0) (zerop (logand n (- n 1))) (- (integer-length n) 1)))

(defun %arith (op a b)
  (if (and (%lit-p a) (%lit-p b))
      (let ((x (caddr a)) (y (caddr b)))
        (unless (and (realp x) (realp y)) (%fail "Arithmetic on a boolean"))
        (%lit (ecase op (:+ (+ x y)) (:- (- x y)) (:* (* x y)))))
      (case op
        (:* (%multiply a b))
        (t (multiple-value-bind (x y) (%unify a b) (%check-numeric x) (list :bin (%type x) op x y))))))

(defun %check-numeric (n) (when (member (%type n) '(:bool :void)) (%fail "A ~A is used as a number" (%type n))))

(defun %multiply (a b)
  (when (%lit-p a) (rotatef a b))
  (let ((k (and (%lit-p b) (caddr b))))
    (%check-numeric a)
    (cond ((and k (%power-of-2 k)) (%shift-left a (%power-of-2 k)))
          ((and k (%fix-p (%type a)) (integerp k)) (list :bin (%type a) :* a (list :const :i16 (logand k 65535))))
          (k (list :bin (%type a) (if (%fix-p (%type a)) :fix* :*) a (%coerce b (%type a) t)))
          ((and (%fix-p (%type a)) (%fix-p (%type b)))
           (unless (eq (%type a) (%type b)) (%fail "A FIX and a UFIX cannot be multiplied; convert one"))
           (list :bin (%type a) :fix* a b))
          ((%fix-p (%type b)) (%multiply b a))
          ((%fix-p (%type a)) (%check-numeric b) (list :bin (%type a) :* a (%widen b (if (%signed-p (%type b)) :i16 :u16))))
          (t (multiple-value-bind (x y) (%unify a b) (list :bin (%type x) :* x y))))))

(defun %shift-left (n k) (if (= k 0) n (list :shift (%type n) k n)))

(defun %reduce-forms (op forms)
  (let ((n (%analyze (car forms)))) (dolist (f (cdr forms) n) (setq n (%arith op n (%analyze f))))))
(%defform :+ (&rest forms) (if forms (%reduce-forms :+ forms) (%lit 0)))
(%defform :* (&rest forms) (if forms (%reduce-forms :* forms) (%lit 1)))
(%defform :- (first &rest more)
  (if more (%reduce-forms :- (cons first more))
      (let ((n (%analyze first))) (if (%lit-p n) (%lit (- (caddr n))) (%arith :- (%lit 0) n)))))
(%defform :1+ (x) (%arith :+ (%analyze x) (%lit 1)))
(%defform :1- (x) (%arith :- (%analyze x) (%lit 1)))

(defun %divide (op a b)
  "TRUNCATE and REM; FLOOR and MOD, which are the same for unsigned numbers and simple for powers of two."
  (let ((a (%analyze a)) (b (%analyze b)) (rem (member op '(:rem :mod))))
    (if (and (%lit-p a) (%lit-p b))
        (%lit (values (funcall (ecase op (:truncate #'truncate) (:floor #'floor) (:rem #'rem) (:mod #'mod)) (caddr a) (caddr b))))
        (let* ((k (and (%lit-p b) (integerp (caddr b)) (%power-of-2 (caddr b)))) (ty (%type a)) (floors (or (not (%signed-p ty)) (member op '(:floor :mod)))))
          (when (and (%lit-p b) (eql (caddr b) 0)) (%fail "Division by zero"))
          (cond ((and k floors (not (%fix-p ty)) (not (%lit-p a)))
                 (if rem (list :bin ty :and a (list :const ty (- (ash 1 k) 1))) (if (= k 0) a (list :shift ty (- k) a))))
                ((and k floors (not rem) (not (%lit-p a))) (if (= k 0) a (list :shift ty (- k) a)))
                ((%fix-p ty)
                 (when (or rem (and (not (%lit-p b)) (%fix-p (%type b)))) (%fail "Fixed-point numbers can only be divided by integers, with TRUNCATE"))
                 (let ((d (if (%lit-p b) (list :const :i16 (%encode-number (caddr b) (if (%signed-p ty) :i16 :u16))) (%convert b (if (%signed-p ty) :i16 :u16)))))
                   (unless (or (eq op :truncate) floors) (%fail "FLOOR of a signed number needs a power of two; use TRUNCATE"))
                   (list :bin ty :div a d)))
                (t (multiple-value-bind (x y) (%unify a b t)
                     (%check-numeric x)
                     (when (and (%signed-p (%type x)) (member op '(:floor :mod)))
                       (%fail "~A of signed numbers needs a power of two; use TRUNCATE or REM" op))
                     (if (eq (%type x) :i8)     ; there is only a 16-bit signed division
                         (%convert (list :bin :i16 (if rem :rem :div) (%convert x :i16) (%convert y :i16)) :i8)
                         (list :bin (%type x) (if rem :rem :div) x y)))))))))
(%defform :truncate (a b) (%divide :truncate a b))
(%defform :floor (a b) (%divide :floor a b))
(%defform :rem (a b) (%divide :rem a b))
(%defform :mod (a b) (%divide :mod a b))

(defun %logic (op forms)
  (let ((n (%analyze (car forms))))
    (dolist (f (cdr forms) n)
      (let ((m (%analyze f)))
        (setq n (if (and (%lit-p n) (%lit-p m))
                    (%lit (funcall (ecase op (:and #'logand) (:or #'logior) (:xor #'logxor)) (caddr n) (caddr m)))
                    (multiple-value-bind (x y) (%unify n m) (%check-numeric x) (list :bin (%type x) op x y))))))))
(%defform :logand (&rest forms) (%logic :and forms))
(%defform :logior (&rest forms) (%logic :or forms))
(%defform :logxor (&rest forms) (%logic :xor forms))
(%defform :lognot (x) (let ((n (%typed (%analyze x)))) (%check-numeric n) (list :un (%type n) :cpl n)))
(%defform :logtest (a b) (list :not :bool (%compare := (%logic :and (list a b)) (%lit 0))))

(%defform :ash (x n)
  (let ((v (%typed (%analyze x))))
    (%check-numeric v)
    (if (and (consp n) (eq (car n) :-) (null (cddr n)) (not (%lit-p (%analyze (cadr n)))))
        (list :shiftv (%type v) :right v (%coerce (%analyze (cadr n)) :u8))
        (let ((k (%analyze n)))
          (cond ((not (%lit-p k)) (list :shiftv (%type v) :left v (%coerce k :u8)))
                ((eql (caddr k) 0) v)
                (t (list :shift (%type v) (max (- (* 8 (%size (%type v)))) (min (* 8 (%size (%type v))) (caddr k))) v)))))))

(%defform :lo (x) (%convert (%convert (%coerce (%typed (%analyze x)) :u16) :u16) :u8))
(%defform :hi (x) (let ((n (%coerce (%typed (%analyze x)) :u16)))
                    (case (car n)
                      (:const (list :const :u8 (if (integerp (caddr n)) (ash (caddr n) -8) (list :hi (caddr n)))))
                      (:var (list :var :u8 (%expr+ (caddr n) 1)))
                      (t (list :conv :u8 :ufix (list :cast :ufix n))))))
(%defform :raw (x) (let ((n (%analyze x)))
                     (unless (%fix-p (%type n)) (%fail "RAW takes a FIX or a UFIX"))
                     (list :cast (if (eq (%type n) :fix) :i16 :u16) n)))
(dolist (ty '(:u8 :i8 :u16 :i16 :fix :ufix))
  (let ((ty ty)) (setf (gethash ty *%forms*) (lambda (args) (%convert (%analyze (car args)) ty)))))
(%defform :int (x) (let ((n (%analyze x)))
                     (unless (%fix-p (%type n)) (%fail "INT takes a FIX or a UFIX"))
                     (%convert n (if (eq (%type n) :fix) :i8 :u8))))

(defun %once (forms function)
  "FUNCTION on FORMS, those that are not names or numbers put in variables first."
  (let ((bindings nil) (n 0))
    (let ((names (mapcar (lambda (f)
                           (if (consp f)
                               (let ((v (intern (format nil "%T~D" (setq n (+ n 1))) :keyword))) (push (list v f) bindings) v)
                               f))
                         forms)))
      (%analyze (if bindings (list :let (nreverse bindings) (funcall function names)) (funcall function names))))))
(%defform :min (a b) (%once (list a b) (lambda (l) `(:if (:< ,(car l) ,(cadr l)) ,(car l) ,(cadr l)))))
(%defform :max (a b) (%once (list a b) (lambda (l) `(:if (:> ,(car l) ,(cadr l)) ,(car l) ,(cadr l)))))
(%defform :abs (a) (%once (list a) (lambda (l) `(:if (:< ,(car l) 0) (:- ,(car l)) ,(car l)))))

;;; comparisons

(defun %compare (op a b)
  (if (and (%lit-p a) (%lit-p b) (realp (caddr a)) (realp (caddr b)))
      (%lit (funcall (ecase op (:= #'=) (:/= #'/=) (:< #'<) (:> #'>) (:<= #'<=) (:>= #'>=)) (caddr a) (caddr b)))
      (progn
        (when (%lit-p a) (rotatef a b) (setq op (or (cdr (assoc op '((:< . :>) (:> . :<) (:<= . :>=) (:>= . :<=)))) op)))
        (multiple-value-bind (x y) (%unify a b t)
          (when (and (eq (%type x) :bool) (not (member op '(:= :/=)))) (%fail "Booleans have no order"))
          (when (eq (%type x) :void) (%fail "A form with no value is compared"))
          (list :cmp :bool op x y)))))
(dolist (op '(:= :/= :< :> :<= :>=))
  (let ((op op)) (setf (gethash op *%forms*)
                       (lambda (args) (unless (= (length args) 2) (%fail "~A compares two things" op)) (%compare op (%analyze (car args)) (%analyze (cadr args)))))))
(setf (gethash :eq *%forms*) (gethash := *%forms*) (gethash :eql *%forms*) (gethash := *%forms*))
(%defform :zerop (x) (%compare := (%analyze x) (%lit 0)))
(%defform :plusp (x) (%compare :> (%analyze x) (%lit 0)))
(%defform :minusp (x) (%compare :< (%analyze x) (%lit 0)))

;;; assembly

(defun %asm-items (body)
  "The instructions of BODY with labels made local, and names replaced by addresses, constants and register names left alone."
  (let ((labels (mapcar (lambda (l) (cons l (%new-label))) (remove-if #'consp body))))
    (labels ((operand (x)
               (cond ((integerp x) x)
                     ((characterp x) (char-code x))
                     ((consp x)
                      (cond ((and (member (car x) '(:hl :hl+ :hl- :bc :de :c)) (null (cdr x))) x)
                            ((member (car x) '(:mem :lo :hi :+ :-)) (cons (car x) (mapcar #'expr (cdr x))))
                            (t (%fail "~(~S~) is not an operand" x))))
                     ((member x '(:a :b :c :d :e :h :l :af :bc :de :hl :sp :nz :z :nc)) x)
                     (t (expr x))))
             (expr (x)
               (cond ((integerp x) x)
                     ((characterp x) (char-code x))
                     ((consp x) (operand x))
                     ((stringp x) (%string-label x))
                     ((cdr (assoc x labels)))
                     (t (let ((local (assoc x *%env*)) (r (%find-routine x)) (o (%find-object x)))
                          (cond (local (%frame-address (caddr local)))
                                (o (%pin o) (%object-label o))
                                (r (pushnew x (%routine-calls *%routine*)) (symbol-name x))
                                (t (let ((v (gethash x (%game-consts *game*))))
                                     (if (integerp v) v (%fail "~A means nothing in assembly code" x))))))))))
      (mapcar (lambda (i)
                (if (consp i)
                    (let ((ins (cons (car i) (mapcar #'operand (cdr i))))) (%encode ins) ins)
                    (list :label (cdr (assoc i labels)))))
              body))))
(%defform :asm (&body body) (list :asm :void (%asm-items body)))
(%defform :asm-value (type &body body) (unless (%type-p type) (%fail "~S is not a type" type)) (list :asm type (%asm-items body)))
