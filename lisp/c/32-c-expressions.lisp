;;;; 32-c-expressions.lisp -- the C Tool Kit: checking and code generation for expressions and initializers.
;;;;
;;;; %CC-EXPR compiles an expression to (values form type); arrays and functions decay to pointers.  %CC-TEST
;;;; compiles a condition to a form whose value is a Lisp boolean.  %CC-PLACE compiles an lvalue to
;;;; (values bindings reader writer type): BINDINGS are LET* bindings that evaluate the parts of the place once,
;;;; READER a form for its value and WRITER a function from a value form to a form storing it.

(in-package :cl)

(defun %cc-ct-of-literal (kw)
  (case kw (:int +ct-int+) (:uint +ct-uint+) (:long +ct-long+) (:ulong +ct-ulong+) (:llong +ct-llong+) (:ullong +ct-ullong+)
        (:float +ct-float+) (t +ct-double+)))

(defun %cc-literal-p (form) (or (numberp form) (null form)))

(defun %cc-fold (form)
  "FORM, evaluated now when its arguments are all literal numbers (constant folding)."
  (if (and (consp form) (symbolp (car form)) (fboundp (car form)) (cdr form) (every #'%cc-literal-p (cdr form))
           (member (car form) '(+ - * logand logior logxor lognot %cr-div %cr-rem %cr-shl %cr-shr %cr-s8 %cr-u8 %cr-s16 %cr-u16
                                %cr-s32 %cr-u32 %cr-s64 %cr-u64 float %cr-fdiv %cr-f32 %cr-ftoi)))
      (handler-case (apply (car form) (cdr form)) (error () form))
      form))

(defun %cc-strip-parens (node) (loop (if (eq (car node) :paren) (setq node (cnode-arg node 0)) (return node))))

(defun %cc-name-of (node)
  "A short description of the expression NODE for error messages."
  (let ((n (%cc-strip-parens node)))
    (case (car n)
      (:id (cnode-arg n 0))
      (:member (format nil "~A.~A" (%cc-name-of (cnode-arg n 0)) (cnode-arg n 1)))
      (:arrow (format nil "~A->~A" (%cc-name-of (cnode-arg n 0)) (cnode-arg n 1)))
      (:index (format nil "~A[]" (%cc-name-of (cnode-arg n 0))))
      (:deref (format nil "*~A" (%cc-name-of (cnode-arg n 0))))
      (t "the value"))))

(defun %cc-checked (form type name)
  "FORM (reading a variable of TYPE) with the check that it has been given a value."
  (if (and *c-check-uninitialized* (%ct-scalar-p type)
           (not (and (symbolp form) *cc-fn* (assq form (cfninfo-typed *cc-fn*))))
           (or (symbolp form) (consp form)) (not (null form))
           (not (and (consp form) (member (car form) '(%cr-aref %cr-load %cr-loadi %cr-load-at quote lclos-slot)))))
      `(%cchk ,form ,name)
      form))

(defun %cc-decay (form type)
  "An array or function value used as a value: a pointer to its first element, or the function's pointer."
  (case (ct-kind type)
    (:array (values (if (and (consp form) (eq (car form) 'load-time-value)) `(cons ,form 0) `(cons ,form 0)) (%ct-pointer (ct-elem type))))
    (:function (values form (%ct-pointer type)))
    (t (values form type))))

(defun %cc-expr (node env)
  "Compile the expression NODE: (values form type), arrays and functions decayed to pointers."
  (multiple-value-bind (f ty) (%cc-expr-raw node env)
    (%cc-decay f ty)))

(defun %cc-null-constant-p (form type) (or (and (eql form 0) (%ct-integer-p type)) (and (null form) (%ct-pointer-p type))))

;;; ---- the expression forms ------------------------------------------------------------------------------------

(defun %cc-expr-raw (node env)
  "Compile the expression NODE without decaying arrays: (values form type)."
  (let ((args (cnode-args node)))
    (case (car node)
      (:int (values (car args) (%cc-ct-of-literal (cadr args))))
      (:float (if (eq (cadr args) :float) (values (%cr-f32 (car args)) +ct-float+) (values (car args) +ct-double+)))
      (:char (values (car args) +ct-int+))
      (:str (when *cc-constant* (%cc-error node "A string is not an integer constant"))
       (values `(load-time-value (%cr-string-literal ',(car args))) (%ct-array +ct-char+ (+ 1 (length (car args))))))
      (:paren (%cc-expr-raw (car args) env))
      (:id (%cc-identifier node env))
      (:unop (%cc-unop node env))
      (:binop (%cc-binop node env))
      ((:and :or) (values `(if ,(%cc-test node env) 1 0) +ct-int+))
      (:assign (%cc-assign node env t))
      ((:preinc :predec :postinc :postdec) (%cc-incdec node env t))
      (:addr (%cc-address node env))
      (:deref (%cc-deref node env))
      (:index (%cc-index node env))
      (:member (%cc-member node env nil))
      (:arrow (%cc-member node env t))
      (:call (%cc-call node env))
      (:make (%cc-make node env))
      (:cast (%cc-cast node env))
      (:sizeof-expr (let ((ty (let ((*cc-constant* nil) (*cc-errors* *cc-errors*)) (nth-value 1 (%cc-expr-raw (car args) env)))))
                      (values (%ct-size-of ty node) +ct-ulong+)))
      (:sizeof-type (values (%ct-size-of (%cc-typename-type (car args) env) node) +ct-ulong+))
      (:cond (%cc-conditional node env))
      (:comma (multiple-value-bind (a) (%cc-effect (car args) env)
                (multiple-value-bind (b bt) (%cc-expr (cadr args) env)
                  (values `(progn ,a ,b) bt))))
      (:compound-literal
       (let ((ty (%cc-typename-type (car args) env)))
         (multiple-value-bind (f fty) (%cc-init-form ty (cadr args) env node)
           (values f fty))))
      (t (%cc-error node "Not an expression")))))

(defun %cc-identifier (node env)
  (let* ((name (cnode-arg node 0)) (e (%cc-lookup env name)))
    (when (and (null e) (string= name "__func__") *cc-fn*)
      (let ((bytes (%cr-lisp->bytes (cfninfo-name *cc-fn*))))
        (return-from %cc-identifier (values `(load-time-value (%cr-string-literal ',bytes)) (%ct-array +ct-char+ (+ 1 (length bytes)))))))
    (unless e (%cc-undeclared node name))
    (when (and *cc-constant* (not (eq (car e) :const)))
      (%cc-error node "~A is not a constant" name))
    (case (car e)
      (:const (values (cadr e) (caddr e)))
      (:var (destructuring-bind (type kind sym) (cddr e)
              (case kind
                (:local (values (%cc-checked sym type name) type))
                (:param (values sym type))
                (:cell (values (%cc-checked `(svref ,sym 0) type name) type))
                (t (values sym type)))))
      (:func (values `',(cadddr e) (caddr e)))
      (:typedef (%cc-error node "The type ~A is used as a value" name))
      (t (%cc-error node "~A is not a value" name)))))

;;; ---- places ----------------------------------------------------------------------------------------------------

(defun %cc-place (node env)
  "The lvalue NODE: (values bindings reader writer type)."
  (let ((node (%cc-strip-parens node)) (args (cnode-args node)))
    (setq args (cnode-args node))
    (case (car node)
      (:id
       (let* ((name (car args)) (e (%cc-lookup env name)))
         (unless e (%cc-undeclared node name))
         (unless (eq (car e) :var) (%cc-error node "~A is not a variable" name))
         (destructuring-bind (type kind sym) (cddr e)
           (case kind
             (:cell (values nil `(svref ,sym 0) (lambda (v) `(setf (svref ,sym 0) ,v)) type))
             (t (values nil sym (lambda (v) `(setq ,sym ,v)) type))))))
      (:deref
       (multiple-value-bind (p pt) (%cc-expr (car args) env)
         (unless (%ct-pointer-p pt) (%cc-error node "* needs a pointer, not ~A" (%ct-describe pt)))
         (let ((target (ct-target pt)) (tmp (%cc-temp "P")))
           (when (%ct-void-p target) (%cc-error node "A void * cannot be dereferenced"))
           (%cc-no-object-memory pt node "*")
           (when (%ct-function-p target) (%cc-error node "A function is not a variable"))
           (values (list (list tmp p)) `(%cr-load ,tmp) (lambda (v) `(%cr-store ,tmp ,v)) target))))
      (:index
       (multiple-value-bind (a at) (%cc-expr-raw (car args) env)
         (multiple-value-bind (i it) (%cc-expr (cadr args) env)
           (when (and (%ct-integer-p at) (member (ct-kind it) '(:pointer :array)))
             (rotatef a i) (rotatef at it))
           (unless (%ct-integer-p it) (%cc-error (cadr args) "A subscript must be an integer, not ~A" (%ct-describe it)))
           (let ((ta (%cc-temp "A")) (ti (%cc-temp "I")))
             (case (ct-kind at)
               (:array (values (list (list ta a) (list ti i))
                               (if (%ct-aggregate-p (ct-elem at)) `(%cr-aref-agg ,ta ,ti) `(%cr-aref ,ta ,ti))
                               (lambda (v) `(%cr-aset ,ta ,ti ,v)) (ct-elem at)))
               (:pointer
                (let ((target (ct-target at)))
                  (when (%ct-void-p target) (%cc-error node "A void * cannot be subscripted"))
                  (%cc-no-object-memory at node "[]")
                  (values (list (list ta a) (list ti i)) `(%cr-loadi ,ta ,ti) (lambda (v) `(%cr-storei ,ta ,ti ,v)) target)))
               (t (%cc-error node "~A is not an array or a pointer" (%cc-name-of (car args)))))))))
      ((:member :arrow)
       (multiple-value-bind (s st obj) (%cc-record-operand node env (eq (car node) :arrow))
         (when obj (return-from %cc-place (%cc-slot-place node s st)))
         (let* ((f (%cc-field st (cadr args) node)) (k (cfield-index f)) (tmp (%cc-temp "S")) (fty (cfield-type f))
                (bits (cfield-bits f)))
           (values (list (list tmp s)) `(svref ,tmp ,k)
                   (if bits
                       (lambda (v) `(setf (svref ,tmp ,k) (%cr-bits ,v ,bits ,(ct-signed fty))))
                       (lambda (v) `(setf (svref ,tmp ,k) ,v)))
                   (if (and (ct-const st) (not (ct-const fty))) (%ct-const-version fty) fty)))))
      (:compound-literal (multiple-value-bind (f ty) (%cc-expr-raw node env)
                           (let ((tmp (%cc-temp "L"))) (values (list (list tmp f)) tmp (lambda (v) `(setq ,tmp ,v)) ty))))
      (t (%cc-error node "~A is not an lvalue (a variable, element, member or *pointer)" (%cc-describe-node node))))))

(defun %cc-describe-node (node)
  (case (car node)
    (:call "A function call") (:int "A number") (:str "A string") (:assign "An assignment") ((:binop :unop) "An expression")
    (:cast "A cast") (t "This expression")))

(defun %cr-bits (v bits signed)
  "V brought into a bit-field of BITS bits."
  (let ((u (logand v (- (ash 1 bits) 1))))
    (if (and signed (logbitp (- bits 1) u)) (- u (ash 1 bits)) u)))

(defun %cc-record-operand (node env arrowp)
  "(values form type objectp) of the struct operand of . or ->; for -> on an object pointer, the pointer's form, its
class and T."
  (let ((x (cnode-arg node 0)))
    (if arrowp
        (multiple-value-bind (p pt) (%cc-expr x env)
          (when (%cc-class-pointer-p pt) (return-from %cc-record-operand (values p (ct-target pt) t)))
          (unless (and (%ct-pointer-p pt) (%ct-record-p (ct-target pt)))
            (%cc-error node "-> needs a pointer to a struct or union, not ~A" (%ct-describe pt)))
          (values `(%cr-load-record ,p) (ct-target pt)))
        (multiple-value-bind (s st) (%cc-expr-raw x env)
          (when (%cc-class-pointer-p st) (%cc-error node "~A is an object: its slots are reached with ->" (%cc-name-of x)))
          (unless (%ct-record-p st) (%cc-error node ". needs a struct or union, not ~A" (%ct-describe st)))
          (values (if (and (consp s) (eq (car s) '%cchk)) (cadr s) s) st)))))

(defun %cc-field (st name node)
  (unless (ct-complete st) (%cc-error node "~A is incomplete" (%ct-describe st)))
  (or (find name (ct-fields st) :key #'cfield-name :test #'string=)
      (%cc-error node "~A has no member ~A" (%ct-describe st) name)))

(defun %cc-read-place (node env)
  "(values form type) reading the lvalue NODE."
  (multiple-value-bind (b r w ty) (%cc-place node env)
    (declare (ignore w))
    (let ((f (%cc-checked r ty (%cc-name-of node))))
      (values (if b (%cc-simplify-let `(let* ,b ,f)) f) ty))))

(defun %cc-index (node env)
  (multiple-value-bind (f ty) (%cc-read-place node env)
    (values (%cc-simplify-let f) ty)))

(defun %cc-pure-p (form)
  "True when FORM has no side effects (other than signalling an error), so it may be moved."
  (or (atom form)
      (member (car form) '(quote load-time-value))
      (and (member (car form) '(%cchk svref cons %cr-load)) (every #'%cc-pure-p (if (eq (car form) '%cchk) (list (cadr form)) (cdr form))))))

(defun %cc-simplify-let (form)
  "(let* ((a x) (i y)) (op a i)), X and Y pure and each variable used once, becomes (op x y)."
  (if (and (consp form) (eq (car form) 'let*) (= (length form) 3))
      (let ((bindings (cadr form)) (body (caddr form)))
        (cond ((null bindings) body)
              ((and (every (lambda (b) (%cc-pure-p (cadr b))) bindings)
                    (every (lambda (b) (= (%cc-count-occurrences (car b) body) 1)) bindings))
               (sublis (mapcar (lambda (b) (cons (car b) (cadr b))) bindings) body))
              (t form)))
      form))

(defun %cc-count-occurrences (sym tree)
  (cond ((eq tree sym) 1) ((consp tree) (+ (%cc-count-occurrences sym (car tree)) (%cc-count-occurrences sym (cdr tree)))) (t 0)))

(defun %cc-member (node env arrowp)
  (multiple-value-bind (s st obj) (%cc-record-operand node env arrowp)
    (when obj
      (return-from %cc-member
        (multiple-value-bind (b r w ty) (%cc-slot-place node s st)
          (declare (ignore w))
          (values (%cc-simplify-let `(let* ,b ,r)) ty))))
    (let* ((f (%cc-field st (cnode-arg node 1) node)) (fty (cfield-type f)) (r `(svref ,s ,(cfield-index f))))
      (values (if (%ct-aggregate-p fty) r (%cc-checked r fty (%cc-name-of node))) fty))))

(defun %cc-deref (node env)
  (multiple-value-bind (p pt) (%cc-expr (cnode-arg node 0) env)
    (unless (%ct-pointer-p pt) (%cc-error node "* needs a pointer, not ~A" (%ct-describe pt)))
    (let ((target (ct-target pt)))
      (%cc-no-object-memory pt node "*")
      (cond ((%ct-function-p target) (values p target))
            ((%ct-void-p target) (%cc-error node "A void * cannot be dereferenced"))
            (t (values `(%cr-load ,p) target))))))

(defun %cc-address (node env)
  (let ((x (%cc-strip-parens (cnode-arg node 0))))
    (case (car x)
      (:id
       (let* ((name (cnode-arg x 0)) (e (%cc-lookup env name)))
         (unless e (%cc-undeclared x name))
         (case (car e)
           (:func (values `',(cadddr e) (%ct-pointer (caddr e))))
           (:var (destructuring-bind (type kind sym) (cddr e)
                   (case kind
                     (:cell (values `(cons ,sym 0) (%ct-pointer type)))
                     ((:global :builtin) (values `(cons ',sym 0) (%ct-pointer type)))
                     (t (%cc-error x "The address of ~A cannot be taken" name)))))
           (t (%cc-error x "& needs a variable or a function, not ~A" name)))))
      (:deref (multiple-value-bind (p pt) (%cc-expr (cnode-arg x 0) env)
                (unless (%ct-pointer-p pt) (%cc-error x "* needs a pointer, not ~A" (%ct-describe pt)))
                (values p pt)))
      (:index
       (multiple-value-bind (a at) (%cc-expr-raw (cnode-arg x 0) env)
         (multiple-value-bind (i it) (%cc-expr (cnode-arg x 1) env)
           (when (and (%ct-integer-p at) (member (ct-kind it) '(:pointer :array))) (rotatef a i) (rotatef at it))
           (unless (%ct-integer-p it) (%cc-error x "A subscript must be an integer"))
           (case (ct-kind at)
             (:array (values `(%cr-addr ,a ,i) (%ct-pointer (ct-elem at))))
             (:pointer (%cc-no-object-memory at x "[]") (values `(%cr-ptr+ ,a ,i) at))
             (t (%cc-error x "~A is not an array or a pointer" (%cc-name-of (cnode-arg x 0))))))))
      ((:member :arrow)
       (multiple-value-bind (s st obj) (%cc-record-operand x env (eq (car x) :arrow))
         (when obj (%cc-error x "The address of the slot ~A cannot be taken: slots are not C memory" (%cc-name-of x)))
         (let ((f (%cc-field st (cnode-arg x 1) x)))
           (when (cfield-bits f) (%cc-error x "The address of a bit-field cannot be taken"))
           (values `(cons ,s ,(cfield-index f)) (%ct-pointer (cfield-type f))))))
      (:compound-literal (multiple-value-bind (f ty) (%cc-expr-raw x env)
                           (values `(cons (%cr-make-cell ,f ',(%ct-desc ty)) 0) (%ct-pointer ty))))
      (:str (multiple-value-bind (f ty) (%cc-expr-raw x env) (values `(cons (%cr-make-cell ,f ',(%ct-desc ty)) 0) (%ct-pointer ty))))
      (t (%cc-error node "& needs a variable, an element or a member")))))

;;; ---- conversions ------------------------------------------------------------------------------------------------

(defun %cc-convert (form from to node &optional explicit)
  "FORM (of type FROM) converted to the type TO."
  (let ((fk (ct-kind from)) (tk (ct-kind to)))
    (flet ((bad () (%cc-error node "~A cannot be converted to ~A" (%ct-describe from) (%ct-describe to))))
      (cond
        ((eq tk :void) (if (%cc-literal-p form) nil `(progn ,form nil)))
        ((%ct-bool-p to)
         (case fk
           (:int (if (integerp form) (if (= form 0) 0 1) (if (%ct-bool-p from) form `(if (eql ,form 0) 0 1))))
           (:float (if (realp form) (if (zerop form) 0 1) `(if (zerop ,form) 0 1)))
           (:pointer `(if ,form 1 0))
           (t (bad))))
        ((eq tk :int)
         (case fk
           (:int (cond ((integerp form) (funcall (%ct-wrap-fn to) form))
                       ((multiple-value-bind (flo fhi) (%ct-int-range from)
                          (multiple-value-bind (tlo thi) (%ct-int-range to) (and (<= tlo flo) (<= fhi thi))))
                        form)
                       (t `(,(%ct-wrap-fn to) ,form))))
           (:float (multiple-value-bind (lo hi) (%ct-int-range to)
                     (if (realp form)
                         (let ((n (values (truncate form))))
                           (unless (<= lo n hi) (%cc-error node "The value ~A is out of the range of ~A" form (%ct-describe to)))
                           n)
                         `(%cr-ftoi ,form ,lo ,hi))))
           (:pointer (unless explicit (%cc-warn node "~A converted to ~A without a cast" (%ct-describe from) (%ct-describe to)))
            (let ((f `(%cr-ptr->int ,form))) (if (>= (ct-size to) 8) f `(,(%ct-wrap-fn to) ,f))))
           (t (bad))))
        ((eq tk :float)
         (case fk
           (:int (if (integerp form) (if (= (ct-size to) 4) (%cr-f32 form) (float form 1d0))
                     (if (and (= (ct-size to) 4) (> (ct-size from) 2)) `(%cr-f32 ,form) `(float ,form 1d0))))
           (:float (if (and (= (ct-size to) 4) (= (ct-size from) 8)) (if (realp form) (%cr-f32 form) `(%cr-f32 ,form)) form))
           (t (bad))))
        ((eq tk :pointer)
         (case fk
           (:pointer
            (let ((tt (ct-target to)))
              (if (or (%cc-class-pointer-p to) (%cc-class-pointer-p from))
                  (return-from %cc-convert (%cc-object-convert form from to node explicit)))
              (if (and (%ct-void-pointer-p from) (not (member (ct-kind tt) '(:void :function))) (not (%ct-char-like-p tt))
                       (or (not (%ct-record-p tt)) (ct-complete tt)) (ct-size tt) (not (null form)))
                  `(%cr-retype ,form ',(%ct-desc tt) ,(ct-size tt))
                  form)))
           (:int (cond ((eql form 0) nil)
                       (explicit `(%cr-int->ptr ,form))
                       (t (%cc-error node "An integer cannot be converted to ~A without a cast" (%ct-describe to)))))
           ((:array :function) (%cc-convert (%cc-decay form from) (nth-value 1 (%cc-decay form from)) to node explicit))
           (t (bad))))
        ((member tk '(:struct :union)) (if (%ct-same from to) form (bad)))
        (t (bad))))))

(defun %cc-pointer-compatible-p (from to)
  (let ((a (ct-target from)) (b (ct-target to)))
    (or (%ct-void-p a) (%ct-void-p b) (%ct-same a b)
        (and (eq (ct-kind a) :class) (eq (ct-kind b) :class) (or (%cc-subclass-p a b) (%cc-subclass-p b a)))
        (and (%ct-integer-p a) (%ct-integer-p b) (= (ct-size a) (ct-size b))))))

(defun %cc-assign-convert (form from to node what &optional fresh)
  "FORM (of type FROM) converted as by assignment to an object of type TO, with the checks of C."
  (multiple-value-bind (form from) (%cc-decay form from)
    (let ((fk (ct-kind from)) (tk (ct-kind to)))
      (cond
        ((and (%ct-arith-p from) (%ct-arith-p to)) (%cc-convert form from to node))
        ((eq tk :pointer)
         (cond ((%cc-null-constant-p form from) nil)
               ((and (eq fk :pointer) (or (%cc-class-pointer-p to) (%cc-class-pointer-p from)))
                (%cc-object-assign form from to node what))
               ((eq fk :pointer)
                (unless (%cc-pointer-compatible-p from to)
                  (%cc-warn node "~A: ~A is converted to ~A" what (%ct-describe from) (%ct-describe to)))
                (%cc-convert form from to node))
               ((eq fk :int) (%cc-error node "~A: an integer cannot become ~A without a cast" what (%ct-describe to)))
               (t (%cc-error node "~A: ~A cannot become ~A" what (%ct-describe from) (%ct-describe to)))))
        ((and (%ct-bool-p to) (eq fk :pointer)) `(if ,form 1 0))
        ((and (eq tk :int) (eq fk :pointer)) (%cc-convert form from to node))
        ((%ct-record-p to)
         (unless (%ct-same from to) (%cc-error node "~A: ~A cannot become ~A" what (%ct-describe from) (%ct-describe to)))
         (if fresh form `(%cr-copy ,form)))
        ((eq tk :void) (%cc-error node "~A: there is no value of type void" what))
        (t (%cc-error node "~A: ~A cannot become ~A" what (%ct-describe from) (%ct-describe to)))))))

(defun %cc-fresh-p (node)
  (member (car (%cc-strip-parens node)) '(:call :compound-literal :cond :str)))

;;; ---- operators -------------------------------------------------------------------------------------------------

(defun %cc-arith-operand (node env what)
  (multiple-value-bind (f ty) (%cc-expr node env)
    (unless (%ct-arith-p ty) (%cc-error node "~A needs a number, not ~A" what (%ct-describe ty)))
    (values f ty)))

(defun %cc-wrap (form ty)
  (if (%ct-integer-p ty) (%cc-fold (list (%ct-wrap-fn ty) (%cc-fold form))) (%cc-fold form)))

(defun %cc-fixnum-spec (ty)
  "In :FIXNUM mode the Lisp type of an integer variable of the C type TY (its range, or FIXNUM for the 64-bit types), else NIL."
  (and (eq *c-integers* :fixnum) (%ct-integer-p ty) (not (%ct-bool-p ty))
       (if (<= (ct-size ty) 4) (list (if (ct-signed ty) 'signed-byte 'unsigned-byte) (* 8 (ct-size ty))) 'fixnum)))

(defun %cc-fl (form ty)
  "FORM, of the C type TY, marked as a float when TY is a floating type, so that the Lisp compiler uses its float instructions (the
generated code checks the mark at run time, which is a type error rather than anything worse if a value is somehow not a float)."
  (if (and (%ct-float-p ty) (not (realp form))) `(the double-float ,form) form))

(defun %cc-fx (form ty)
  "FORM, declared an integer of TY's range when *C-INTEGERS* is :FIXNUM and TY is an integer type of at most 32 bits, or a
fixnum for the 64-bit types."
  (cond ((not (and (eq *c-integers* :fixnum) (%ct-integer-p ty) (not (integerp form)))) form)
        ((<= (ct-size ty) 4) `(the ,(let ((bits (* 8 (ct-size ty)))) (list (if (ct-signed ty) 'signed-byte 'unsigned-byte) bits)) ,form))
        (t `(the fixnum ,form))))

(defun %cc-fx-arith (lisp-op a b ty)
  "A op B for the integer type TY: in :FIXNUM mode the 64-bit types use the checked fixnum operations, which wrap modulo 2^61
(the one place where :FIXNUM differs from C, whose long wraps modulo 2^64); everything else is wrapped to TY as usual."
  (if (and (eq *c-integers* :fixnum) (%ct-integer-p ty) (>= (ct-size ty) 8)
           (not (and (integerp a) (integerp b))))
      (list (ecase lisp-op (+ '%fx+) (- '%fx-) (* '%fx*)) a b)
      (%cc-wrap (list lisp-op a b) ty)))

(defun %cc-unop (node env)
  (destructuring-bind (op x) (cnode-args node)
    (case op
      (:not (values `(if ,(%cc-test x env) 0 1) +ct-int+))
      (:minus (multiple-value-bind (f ty) (%cc-arith-operand x env "Unary -")
                (let ((rt (if (%ct-integer-p ty) (%ct-integer-promote ty) (%ct-unqualified ty))))
                  (values (%cc-wrap `(- ,(%cc-fl (%cc-convert f ty rt node) rt)) rt) rt))))
      (:plus (multiple-value-bind (f ty) (%cc-arith-operand x env "Unary +")
               (let ((rt (if (%ct-integer-p ty) (%ct-integer-promote ty) ty))) (values (%cc-convert f ty rt node) rt))))
      (:tilde (multiple-value-bind (f ty) (%cc-expr x env)
                (unless (%ct-integer-p ty) (%cc-error node "~~ needs an integer, not ~A" (%ct-describe ty)))
                (let ((rt (%ct-integer-promote ty)))
                  (values (%cc-wrap `(lognot ,(%cc-convert f ty rt node)) rt) rt)))))))

(defun %cc-binop (node env)
  (destructuring-bind (op l r) (cnode-args node)
    (if (member op '(:lt :gt :le :ge :eq :ne))
        (values `(if ,(%cc-test node env) 1 0) +ct-int+)
        (multiple-value-bind (lf lt) (%cc-expr l env)
          (multiple-value-bind (rf rt) (%cc-expr r env)
            (%cc-arith-op op lf lt rf rt node))))))

(defun %cc-arith-op (op lf lt rf rt node)
  "The binary operator OP (not a comparison) applied to LF of type LT and RF of type RT: (values form type)."
  (flet ((bad () (%cc-error node "The operator ~A cannot be applied to ~A and ~A" (%c-punct-text op) (%ct-describe lt) (%ct-describe rt))))
    (cond
      ;; pointer arithmetic
      ((and (eq op :plus) (%ct-pointer-p lt) (%ct-integer-p rt)) (%cc-pointer-step lf lt rf node))
      ((and (eq op :plus) (%ct-integer-p lt) (%ct-pointer-p rt)) (%cc-pointer-step rf rt lf node))
      ((and (eq op :minus) (%ct-pointer-p lt) (%ct-integer-p rt)) (%cc-pointer-step lf lt (%cc-fold `(- ,rf)) node))
      ((and (eq op :minus) (%ct-pointer-p lt) (%ct-pointer-p rt))
       (%cc-no-object-memory lt node "Pointer subtraction")
       (unless (%ct-same (ct-target lt) (ct-target rt)) (%cc-error node "Subtraction of pointers to different types (~A and ~A)" (%ct-describe lt) (%ct-describe rt)))
       (values `(%cr-ptr- ,lf ,rf) +ct-long+))
      ((not (and (%ct-arith-p lt) (%ct-arith-p rt))) (bad))
      ((member op '(:shl :shr))
       (unless (and (%ct-integer-p lt) (%ct-integer-p rt)) (bad))
       (let ((ty (%ct-integer-promote lt)))
         (values (%cc-wrap (list (if (eq op :shl) '%cr-shl '%cr-shr) (%cc-convert lf lt ty node) rf (* 8 (ct-size ty))) ty) ty)))
      (t
       (let* ((ty (%ct-usual-arithmetic lt rt)) (a (%cc-fl (%cc-fx (%cc-convert lf lt ty node) ty) ty))
              (b (%cc-fl (%cc-fx (%cc-convert rf rt ty node) ty) ty)) (intp (%ct-integer-p ty)))
         (when (and (member op '(:percent :amp :bar :caret)) (not intp)) (bad))
         (values
          (case op
            (:plus (%cc-fx-arith '+ a b ty))
            (:minus (%cc-fx-arith '- a b ty))
            (:star (%cc-fx-arith '* a b ty))
            (:slash (cond (intp (%cc-wrap `(%cr-div ,a ,b) ty))
                          ((and (realp a) (realp b)) (%cc-fold `(%cr-fdiv ,a ,b)))
                          ;; a float division inline: %CR-FDIV only for the error on a zero divisor
                          (t (let ((x (gensym "X")) (d (gensym "D")))
                               `(let* ((,x ,a) (,d ,b)) (if (= ,d 0d0) (%cr-fdiv ,x ,d) (/ ,x ,d)))))))
            (:percent (%cc-fold `(%cr-rem ,a ,b)))
            (:amp (%cc-fold `(logand ,a ,b)))
            (:bar (%cc-fold `(logior ,a ,b)))
            (:caret (%cc-fold `(logxor ,a ,b)))
            (t (bad)))
          ty))))))

(defun %cc-pointer-step (p pt n node)
  (let ((target (ct-target pt)))
    (when (%ct-void-p target) (%cc-error node "Arithmetic on a void * (the size of the objects is unknown)"))
    (when (%ct-function-p target) (%cc-error node "Arithmetic on a function pointer"))
    (%cc-no-object-memory pt node "Pointer arithmetic")
    (values (if (eql n 0) p `(%cr-ptr+ ,p ,n)) pt)))

(defun %cc-test (node env)
  "A form whose value is true when the scalar expression NODE is non-zero."
  (let ((node (%cc-strip-parens node)))
    (case (car node)
      (:and `(and ,(%cc-test (cnode-arg node 1) env) ,(%cc-test (cnode-arg node 2) env)))
      (:or `(or ,(%cc-test (cnode-arg node 1) env) ,(%cc-test (cnode-arg node 2) env)))
      (:unop (if (eq (cnode-arg node 0) :not) `(not ,(%cc-test (cnode-arg node 1) env)) (%cc-value-test node env)))
      (:binop (if (member (cnode-arg node 0) '(:lt :gt :le :ge :eq :ne)) (%cc-comparison node env) (%cc-value-test node env)))
      (t (%cc-value-test node env)))))

(defun %cc-value-test (node env)
  (multiple-value-bind (f ty) (%cc-expr node env)
    (case (ct-kind ty)
      (:int (if (integerp f) (/= f 0) `(not (eql ,f 0))))
      (:float `(not (zerop ,f)))
      (:pointer f)
      (t (%cc-error node "A condition must be a number or a pointer, not ~A" (%ct-describe ty))))))

(defun %cc-comparison (node env)
  (destructuring-bind (op l r) (cnode-args node)
    (multiple-value-bind (lf lt) (%cc-expr l env)
      (multiple-value-bind (rf rt) (%cc-expr r env)
        (let ((lisp-op (case op (:lt '<) (:gt '>) (:le '<=) (:ge '>=) (:eq '=) (:ne '/=))))
          (cond
            ((and (%ct-arith-p lt) (%ct-arith-p rt))
             (let* ((ty (%ct-usual-arithmetic lt rt)) (a (%cc-fl (%cc-fx (%cc-convert lf lt ty node) ty) ty))
                    (b (%cc-fl (%cc-fx (%cc-convert rf rt ty node) ty) ty)))
               (if (and (realp a) (realp b)) (funcall lisp-op a b) (list lisp-op a b))))
            ((or (%ct-pointer-p lt) (%ct-pointer-p rt))
             (let ((lnull (%cc-null-constant-p lf lt)) (rnull (%cc-null-constant-p rf rt)))
               (unless (or (and (%ct-pointer-p lt) (%ct-pointer-p rt)) lnull rnull)
                 (%cc-error node "Comparison of ~A with ~A" (%ct-describe lt) (%ct-describe rt)))
               (when (and (%ct-pointer-p lt) (%ct-pointer-p rt) (not (%cc-pointer-compatible-p lt rt)))
                 (%cc-warn node "Comparison of ~A with ~A" (%ct-describe lt) (%ct-describe rt)))
               (case op
                 (:eq (cond (rnull `(null ,lf)) (lnull `(null ,rf)) (t `(%cr-ptr= ,lf ,rf))))
                 (:ne (cond (rnull `(not (null ,lf))) (lnull `(not (null ,rf))) (t `(not (%cr-ptr= ,lf ,rf)))))
                 (t (when (or lnull rnull) (%cc-error node "Ordered comparison of a pointer with a null pointer"))
                    `(,lisp-op (%cr-ptr-compare ,lf ,rf) 0)))))
            (t (%cc-error node "~A and ~A cannot be compared" (%ct-describe lt) (%ct-describe rt)))))))))

(defun %cc-conditional (node env)
  (destructuring-bind (c a b) (cnode-args node)
    (let ((cf (%cc-test c env)))
      (multiple-value-bind (af at) (%cc-expr a env)
        (multiple-value-bind (bf bt) (%cc-expr b env)
          (let ((ty (cond ((and (%ct-arith-p at) (%ct-arith-p bt)) (%ct-usual-arithmetic at bt))
                          ((and (%ct-record-p at) (%ct-same at bt)) at)
                          ((and (%ct-void-p at) (%ct-void-p bt)) +ct-void+)
                          ((and (%ct-pointer-p at) (%cc-null-constant-p bf bt)) at)
                          ((and (%ct-pointer-p bt) (%cc-null-constant-p af at)) bt)
                          ((and (%ct-pointer-p at) (%ct-pointer-p bt)) (if (%ct-void-pointer-p bt) bt at))
                          (t (%cc-error node "The branches of ?: have the types ~A and ~A" (%ct-describe at) (%ct-describe bt))))))
            (let ((x (if (%ct-void-p ty) af (%cc-convert af at ty node))) (y (if (%ct-void-p ty) bf (%cc-convert bf bt ty node))))
              (values (cond ((eq cf t) x) ((null cf) y) (t `(if ,cf ,x ,y))) ty))))))))

(defun %cc-cast (node env)
  (destructuring-bind (tn x) (cnode-args node)
    (let ((to (%cc-typename-type tn env)))
      (multiple-value-bind (f from) (%cc-expr x env)
        (when (and (%ct-record-p to) (not (%ct-same to from))) (%cc-error node "A cast to ~A" (%ct-describe to)))
        (when (member (ct-kind to) '(:array :function)) (%cc-error node "A cast to ~A" (%ct-describe to)))
        (values (%cc-fold (%cc-convert f from to node t)) (%ct-unqualified to))))))

;;; ---- assignment -------------------------------------------------------------------------------------------------

(defun %cc-check-writable (ty node)
  (when (ct-const ty) (%cc-error node "Assignment to ~A, which is const" (%cc-name-of node)))
  (when (eq (ct-kind ty) :array) (%cc-error node "Assignment to the array ~A (copy the elements instead)" (%cc-name-of node)))
  (when (eq (ct-kind ty) :function) (%cc-error node "Assignment to a function")))

(defun %cc-assign (node env want)
  "An assignment, simple or compound (op=): (values form type)."
  (destructuring-bind (op lhs rhs) (cnode-args node)
    (multiple-value-bind (b r w ty) (%cc-place lhs env)
      (%cc-check-writable ty lhs)
      (multiple-value-bind (rf rt) (%cc-expr rhs env)
        (let ((v (%cc-temp "V")))
          (cond
            ((%ct-record-p ty)
             (when op (%cc-error node "~A= on a struct" (%c-punct-text op)))
             (unless (%ct-same ty rt) (%cc-error node "Assignment of ~A to ~A" (%ct-describe rt) (%ct-describe ty)))
             (values `(let* ,b (%cr-copy-into ,r ,rf)) ty))
            ((null op)
             (let ((cf (%cc-assign-convert rf rt ty rhs "Assignment" t)))
               (values (if want
                           `(let* (,@b (,v ,cf)) ,(funcall w v) ,v)
                           (%cc-simplify-let `(let* ,b ,(funcall w cf))))
                       ty)))
            (t
             (let ((cur (%cc-checked r ty (%cc-name-of lhs))))
               (multiple-value-bind (nf nt) (%cc-arith-op op cur ty rf rt node)
                 (let ((cf (if (%ct-pointer-p ty) nf (%cc-convert nf nt ty node))))
                   (values (if want
                               `(let* (,@b (,v ,cf)) ,(funcall w v) ,v)
                               `(let* ,b ,(funcall w cf)))
                           ty)))))))))))

(defun %cc-incdec (node env want)
  (let* ((kind (car node)) (x (cnode-arg node 0)) (inc (member kind '(:preinc :postinc))) (post (member kind '(:postinc :postdec))))
    (multiple-value-bind (b r w ty) (%cc-place x env)
      (%cc-check-writable ty x)
      (let* ((old (%cc-temp "OLD")) (new (%cc-temp "NEW"))
             (step (case (ct-kind ty)
                     (:int (if (%ct-bool-p ty) (if inc 1 `(if (eql ,old 0) 1 0)) (%cc-wrap `(,(if inc '+ '-) ,old 1) ty)))
                     (:float `(,(if inc '+ '-) ,old 1d0))
                     (:pointer (when (member (ct-kind (ct-target ty)) '(:void :function :class)) (%cc-error node "++ or -- on ~A" (%ct-describe ty)))
                      `(%cr-ptr+ ,old ,(if inc 1 -1)))
                     (t (%cc-error node "++ or -- needs a number or a pointer, not ~A" (%ct-describe ty))))))
        (values `(let* (,@b (,old ,(%cc-checked r ty (%cc-name-of x))) (,new ,step))
                   ,(funcall w new)
                   ,(if want (if post old new) nil))
                ty)))))

(defun %cc-effect (node env)
  "A form evaluating the expression NODE for its effects only."
  (let ((n (%cc-strip-parens node)))
    (case (car n)
      (:assign (nth-value 0 (%cc-assign n env nil)))
      ((:preinc :predec :postinc :postdec) (nth-value 0 (%cc-incdec n env nil)))
      (:comma `(progn ,(%cc-effect (cnode-arg n 0) env) ,(%cc-effect (cnode-arg n 1) env)))
      (:cast (if (%ct-void-p (%cc-typename-type (cnode-arg n 0) env)) (%cc-effect (cnode-arg n 1) env) (nth-value 0 (%cc-expr n env))))
      (t (nth-value 0 (%cc-expr n env))))))

;;; ---- calls -----------------------------------------------------------------------------------------------------


(defun %cc-template-name-p (name)
  (and (> (length name) 0) (>= (length name) +template-mark-length+) (string= (subseq name 0 +template-mark-length+) +template-open-string+)))

(defun %cc-undeclared (node name)
  "Signal the error for the undeclared NAME (or, for a template item from the editor, the item that was left unfilled)."
  (if (%cc-template-name-p name)
      (%cc-error node "The template item ~A has not been filled in" name)
      (%cc-error node "~A is not declared" name)))

(defun %cc-implicit-function (name node env)
  "Declare NAME implicitly as int NAME() (C89), as a call of an undeclared function does."
  (when (%cc-template-name-p name) (%cc-undeclared node name))
  (let* ((lib (gethash name *c-library*))
         (ty (%mk-ct :function :result +ct-int+ :params nil :prototype nil))
         (entry (list :func name ty (or lib (%cc-sym name)) (if lib :builtin :user))))
    (%cc-warn node "~A is called without a declaration~:[~; (include the header that declares it)~]" name lib)
    (setf (gethash name (cenv-table (%cc-file-scope env))) entry)
    entry))

(defun %cc-call (node env)
  (destructuring-bind (fnode args) (cnode-args node)
    (when *cc-constant* (%cc-error node "A function call is not a constant"))
    (let* ((fstripped (%cc-strip-parens fnode))
           (entry (and (eq (car fstripped) :id)
                       (let ((name (cnode-arg fstripped 0)))
                         (cond ((%cc-builtin-special name) (return-from %cc-call (%cc-special-call name node args env)))
                               (t (or (%cc-lookup env name) (%cc-implicit-function name fstripped env))))))))
      (if (and entry (eq (car entry) :func))
          (let ((fty (caddr entry)) (sym (cadddr entry)))
            (pushnew (cadr entry) *cc-calls* :test #'string=)
            (values (cons sym (%cc-call-args fty args node env (cadr entry))) (ct-result fty)))
          (multiple-value-bind (f fty) (%cc-expr fnode env)
            (let ((ft (cond ((%ct-function-p fty) fty)
                            ((and (%ct-pointer-p fty) (%ct-function-p (ct-target fty))) (ct-target fty))
                            (t (%cc-error fnode "~A is not a function or a function pointer (it is ~A)" (%cc-name-of fnode) (%ct-describe fty))))))
              (values `(funcall (%cr-fn ,f) ,@(%cc-call-args ft args node env (%cc-name-of fnode))) (ct-result ft))))))))

(defun %cc-call-args (fty args node env name)
  "The argument forms of a call of a function of type FTY."
  (let ((params (ct-params fty)) (forms nil) (i 0))
    (when (ct-prototype fty)
      (cond ((and (ct-variadic fty) (< (length args) (length params)))
             (%cc-error node "~A takes at least ~D argument~:P, not ~D" name (length params) (length args)))
            ((and (not (ct-variadic fty)) (/= (length args) (length params)))
             (%cc-error node "~A takes ~D argument~:P, not ~D" name (length params) (length args)))))
    (dolist (a args)
      (setq i (+ i 1))
      (multiple-value-bind (f ty) (%cc-expr a env)
        (push (if (and (ct-prototype fty) params)
                  (%cc-assign-convert f ty (pop params) a (format nil "Argument ~D of ~A" i name) (%cc-fresh-p a))
                  ;; default argument promotions
                  (cond ((%ct-void-p ty) (%cc-error a "A void value is passed to ~A" name))
                        ((%ct-record-p ty) (if (%cc-fresh-p a) f `(%cr-copy ,f)))
                        ((and (%ct-float-p ty) (= (ct-size ty) 4)) f)
                        (t f)))
              forms)))
    (nreverse forms)))

;;; built-ins that are not ordinary functions: va_start, va_arg, va_end, va_copy, offsetof, __builtin_expect

(defvar *cc-setjmp-ok* nil "True while compiling a statement that %CC-STMT has wrapped for setjmp.")
(defvar *cc-calls* nil "The names of the functions called by the function being compiled.")
(defvar *cc-recorded* nil "What the unit being translated defines, for the environment commands: (:function name type calls start), (:variable name type).")
(defvar *cc-initial-env-hook* nil "NIL, or a function called with the file-scope environment of a unit before it is translated.")
(defvar *c-eval-result* nil "The (value type) that the C evaluator's __builtin_eval_result stored.")

(defun %cc-builtin-special (name)
  (member name '("__builtin_eval_result" "__builtin_describe_type" "__builtin_setjmp" "__builtin_va_start" "__builtin_va_arg" "__builtin_va_end" "__builtin_va_copy" "__builtin_offsetof"
                 "__builtin_expect" "__builtin_lisp_call"
                 "__builtin_clos_next" "__builtin_clos_next_p" "__builtin_clos_is_a" "__builtin_clos_class_name")
          :test #'string=))

(defun %cc-special-call (name node args env)
  (flet ((nargs (n) (unless (= (length args) n) (%cc-error node "~A takes ~D argument~:P" name n))))
    (cond
      ((string= name "__builtin_va_start")
       (nargs 0)
       (unless (and *cc-fn* (ct-variadic (cfninfo-type *cc-fn*))) (%cc-error node "va_start is used in a function without ... parameters"))
       (values `(cons :va %va-rest) +ct-void-ptr+))
      ((string= name "__builtin_va_arg")
       (nargs 2)
       (multiple-value-bind (ap apt) (%cc-expr (car args) env)
         (declare (ignore apt))
         (let ((ty (%cc-typename-type (cadr args) env)))
           (values `(%cr-va-arg ,ap ',(%ct-desc ty)) ty))))
      ((string= name "__builtin_eval_result")
       (nargs 1)
       (multiple-value-bind (f ty) (%cc-expr (car args) env)
         (when (%ct-void-p ty) (%cc-error node "The expression has no value (its type is void)"))
         (values `(progn (setq *c-eval-result* (list ,f ',ty)) 0) +ct-int+)))
      ((string= name "__builtin_describe_type")
       (nargs 1)
       (let ((ty (%cc-typename-type (car args) env)))
         (values `(progn (setq *c-eval-result* (list nil ',ty)) 0) +ct-int+)))
      ((string= name "__builtin_setjmp")
       (nargs 1)
       (unless *cc-setjmp-ok*
         (%cc-error node "setjmp can only be called in an expression statement, a declaration, or the condition of an if, switch, while, do or for"))
       (values `(progn (setf (car %jc) ,(nth-value 0 (%cc-expr (car args) env))) %jv) +ct-int+))
      ((string= name "__builtin_va_end") (nargs 1) (values `(progn ,(nth-value 0 (%cc-expr (car args) env)) nil) +ct-void+))
      ((string= name "__builtin_va_copy")
       (nargs 1) (values `(cons :va (cdr ,(nth-value 0 (%cc-expr (car args) env)))) +ct-void-ptr+))
      ((string= name "__builtin_expect") (nargs 2) (%cc-expr (car args) env))
      ((string= name "__builtin_offsetof")
       (nargs 2)
       (let* ((ty (%cc-typename-type (car args) env)) (mem (cadr args)))
         (unless (and (%ct-record-p ty) (eq (car mem) :id)) (%cc-error node "offsetof needs a struct type and a member name"))
         (values (cfield-offset (%cc-field ty (cnode-arg mem 0) node)) +ct-ulong+)))
      ((%string-starts-with-p name "__builtin_clos_") (%cc-clos-special-call name node args env))
      (t (%cc-error node "~A is not available" name)))))

;;; ---- initializers ---------------------------------------------------------------------------------------------

(defun %cc-init-form (type init env node &optional zero-rest)
  "A form making the initial value of an object of TYPE from the initializer INIT (an expression or :INIT-LIST):
(values form type), the type completed when it was an array of unknown size."
  (declare (ignore zero-rest))
  (cond
    ((and (eq (ct-kind type) :array) (%cc-string-init-p type init))
     (let* ((bytes (cnode-arg (%cc-strip-parens (if (eq (car init) :init-list) (cdr (car (cnode-arg init 0))) init)) 0))
            (n (or (ct-count type) (+ 1 (length bytes)))))
       (when (> (length bytes) n) (%cc-error node "The string (~D characters) is too long for ~A" (length bytes) (%ct-describe type)))
       (values `(%cr-char-array ',bytes ,n ',(%ct-desc (ct-elem type))) (if (ct-count type) type (%ct-array (ct-elem type) n)))))
    ((eq (car init) :init-list)
     (if (%ct-aggregate-p type)
         (let ((cursor (list (cnode-arg init 0))))
           (multiple-value-bind (f ty) (%cc-init-aggregate type cursor env init t)
             (when (car cursor) (%cc-warn (cdr (car (car cursor))) "Excess elements in the initializer"))
             (values f ty)))
         (let ((items (cnode-arg init 0)))
           (when (null items) (return-from %cc-init-form (values (%cc-zero-form type) type)))
           (when (cdr items) (%cc-warn init "Excess elements in the scalar initializer"))
           (%cc-init-form type (cdr (car items)) env node))))
    ((%ct-aggregate-p type)
     (multiple-value-bind (f ty) (%cc-expr-raw init env)
       (unless (%ct-same ty type) (%cc-error init "~A cannot initialize ~A" (%ct-describe ty) (%ct-describe type)))
       (values (if (%cc-fresh-p init) f `(%cr-copy ,f)) type)))
    (t (multiple-value-bind (f ty) (%cc-expr init env)
         (values (%cc-assign-convert f ty type init "Initialization" t) type)))))

(defun %cc-string-init-p (type init)
  (and (%ct-char-like-p (ct-elem type))
       (let ((x (if (and (eq (car init) :init-list) (= (length (cnode-arg init 0)) 1) (null (car (car (cnode-arg init 0)))))
                    (cdr (car (cnode-arg init 0)))
                    init)))
         (and x (eq (car (%cc-strip-parens x)) :str)))))

(defun %cc-zero-form (type)
  (if (%ct-aggregate-p type) `(%cr-make ',(%ct-desc type) t) (case (ct-kind type) (:float 0d0) (:pointer nil) (t 0))))

(defun %cc-init-aggregate (type cursor env node braced)
  "Initialize an aggregate of TYPE from the items at (CAR CURSOR) (a list of (designators . init)), consuming them:
all of them when BRACED (a { } of its own), else as many as its elements need (brace elision)."
  (let ((sets nil) (count 0) (pos 0) (v (%cc-temp "AGG")))
    (flet ((more () (car cursor))
           (next () (pop (car cursor))))
      (case (ct-kind type)
        (:array
         (let ((elem (ct-elem type)) (limit (ct-count type)))
           (loop
             (when (or (null (more)) (and limit (>= pos limit) (not (car (car (more))))) ) (return))
             (let ((item (car (more))))
               (when (car item)
                 (unless braced (return))
                 (let ((d (car (car item))))
                   (unless (eq (car d) :index) (%cc-error (cdr item) "A .member designator in an array initializer"))
                   (setq pos (%cc-constant (cadr d) env))
                   (when (or (< pos 0) (and limit (>= pos limit))) (%cc-error (cdr item) "The designator [~D] is outside the array" pos))
                   ;; [i].x = ...: the rest of the designators apply inside the element
                   (setf (car (car cursor)) (cons (cdr (car item)) (cdr item)))))
               (when (and limit (>= pos limit)) (return))
               (let ((f (%cc-init-element elem cursor env)))
                 (push (list pos f) sets)
                 (setq pos (+ pos 1) count (max count pos)))))
           (let ((n (or limit count)))
             (values (%cc-build-aggregate (%ct-array elem n) v sets) (if limit type (%ct-array elem n))))))
        ((:struct :union)
         (unless (ct-complete type) (%cc-error node "Initialization of the incomplete type ~A" (%ct-describe type)))
         (let ((fields (ct-fields type)) (fs (ct-fields type)) (done nil))
           (loop
             (when (or (null (more)) done) (return))
             (let ((item (car (more))))
               (when (car item)
                 (unless braced (return))
                 (let ((d (car (car item))))
                   (unless (eq (car d) :field) (%cc-error (cdr item) "An [index] designator in a struct initializer"))
                   (setq fs (member (cadr d) fields :key #'cfield-name :test #'string=))
                   (unless fs (%cc-error (cdr item) "~A has no member ~A" (%ct-describe type) (cadr d)))
                   (setf (car (car cursor)) (cons (cdr (car item)) (cdr item)))))
               (when (null fs) (return))
               (let* ((f (car fs)) (form (%cc-init-element (cfield-type f) cursor env)))
                 (push (list (cfield-index f) (if (cfield-bits f) `(%cr-bits ,form ,(cfield-bits f) ,(ct-signed (cfield-type f))) form)) sets)
                 (setq fs (cdr fs))
                 (when (eq (ct-kind type) :union) (setq done (not braced) fs nil)))))
           (values (%cc-build-aggregate type v sets) type)))
        (t (%cc-error node "~A is not an aggregate" (%ct-describe type)))))))

(defun %cc-init-element (ty cursor env)
  "The form for the next element, of type TY, from the items at (CAR CURSOR)."
  (let* ((item (car (car cursor))) (init (cdr item)))
    (cond
      ((car item)
       ;; the rest of a designator such as [2].x = 1 or .a.b = 1: this one item initializes part of the element
       (pop (car cursor))
       (unless (%ct-aggregate-p ty) (%cc-error init "Too many designators for ~A" (%ct-describe ty)))
       (nth-value 0 (%cc-init-aggregate ty (list (list item)) env init t)))
      ((eq (car init) :init-list) (pop (car cursor)) (nth-value 0 (%cc-init-form ty init env init)))
      ((and (eq (ct-kind ty) :array) (%cc-string-init-p ty init)) (pop (car cursor)) (nth-value 0 (%cc-init-form ty init env init)))
      ((%ct-aggregate-p ty)
       ;; an aggregate value, or brace elision: the element takes the following items
       (multiple-value-bind (f fty) (let ((*cc-errors* nil)) (ignore-errors (%cc-expr-raw init env)))
         (if (and f fty (%ct-same fty ty))
             (progn (pop (car cursor)) (if (%cc-fresh-p init) f `(%cr-copy ,f)))
             (nth-value 0 (%cc-init-aggregate ty cursor env init nil)))))
      (t (pop (car cursor)) (nth-value 0 (%cc-init-form ty init env init))))))

(defun %cc-build-aggregate (type v sets)
  (let ((desc (%ct-desc type)))
    (if (and (eq (ct-kind type) :array) sets (every (lambda (s) (%cc-literal-p (cadr s))) sets) (not (%ct-aggregate-p (ct-elem type))))
        (let ((vals (make-list (ct-count type) :initial-element (%cc-zero-form (ct-elem type)))))
          (dolist (s sets) (setf (nth (car s) vals) (cadr s)))
          `(%cr-array-from-list ',vals ',(caddr desc)))
        `(let ((,v (%cr-make ',desc t)))
           ,@(mapcar (lambda (s) `(setf (svref ,v ,(car s)) ,(cadr s))) (reverse sets))
           ,v))))

(defun %cr-array-from-list (vals d)
  (let* ((n (length vals)) (v (make-array (+ n 1))) (i 0))
    (dolist (x vals) (setf (svref v i) x) (setq i (+ i 1)))
    (setf (svref v n) (cons :elem d))
    v))

(defun %cr-char-array (bytes n d)
  "A char array of N elements initialized from the string BYTES (the rest zero)."
  (let ((v (make-array (+ n 1) :initial-element 0)) (i 0))
    (dolist (b bytes) (when (< i n) (setf (svref v i) (if (and (> b 127) (not (eq d :u8))) (- b 256) b))) (setq i (+ i 1)))
    (setf (svref v n) (cons :elem d))
    v))

(defun %cr-va-arg (ap d)
  "The next variable argument from the va_list AP, as an object described by D."
  (unless (and (consp ap) (eq (car ap) :va)) (%crerror "va_arg: the va_list has not been started with va_start"))
  (when (null (cdr ap)) (%crerror "va_arg: there are no more arguments"))
  (let ((x (pop (cdr ap))))
    (case d
      ((:f32 :f64) (if (realp x) (float x 1d0) (%crerror "va_arg: the argument ~S is not a number" x)))
      ((:ptr) (if (numberp x) (if (eql x 0) nil (%crerror "va_arg: the argument ~S is not a pointer" x)) x))
      (t (if (integerp x) x (if (realp x) (%crerror "va_arg: the argument ~A is a floating value, not an integer" x)
                                (%crerror "va_arg: the argument ~S is not an integer" x)))))))
