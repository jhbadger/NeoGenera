;;;; 94-wolfram.lisp -- a Wolfram Language syntax reader and printer for the symbolic layer (phase S7 of docs/design/symbolic.md).
;;;;
;;;;   (wl "Integrate[x^2, x]")              parse, evaluate, return the result as a Lisp expression   => (* 1/3 (EXPT X 3))
;;;;   (wl-string "D[Sin[x]^2, x]")          the same, written as Wolfram text                         => "2*Cos[x]*Sin[x]"
;;;;   (wl-form "Sin[x]^2 + 1")              parse only: the Lisp expression, nothing evaluated        => (+ (EXPT (SIN X) 2) 1)
;;;;   (wl-format '(+ x (expt y 2)))         a Lisp expression written as Wolfram text                 => "x + y^2"
;;;;   :wl Integrate[x^2, x]                 the Listener command: evaluates and prints Wolfram text
;;;;
;;;; This is a reader for the syntax and a table of the functions of the symbolic layer under their Wolfram names; the Wolfram
;;;; language is not implemented.  Names starting with a capital are looked up in the tables; everything else is a variable.
;;;; Variables become symbols by upper-casing the name (x and X are the same symbol), except i, pi, infinity and euler-gamma
;;;; in lower case, which stay distinct from the constants I, Pi, Infinity and EulerGamma: Sum[i, {i, 1, n}] sums over a
;;;; variable called i.  Unary minus, Subtract and Divide become the layer's own forms, a list is a plain Lisp list, and a rule
;;;; x -> v is (-> x v).  What is understood is listed in the manual (math manual, "Wolfram syntax"); anything else signals an error.

(in-package :cl)

;;; ---- tokens ---------------------------------------------------------------------------------------------------------

(defstruct (wlt (:conc-name wlt-) (:constructor %make-wlt (type value pos space)) (:copier nil)) type value pos space)

(defvar *wl-operators* '("/@" "@@" "->" ":>" "/." "//" "&&" "||" "==" "!=" "<=" ">=" ":=" "+" "-" "*" "/" "^" "(" ")" "[" "]" "{" "}" "," ";" "!" "'" "=" "<" ">" "@" "&" "#" "~")
  "The operator and bracket tokens, the longer ones first.")

(define-condition wl-syntax-error (error) ((text :initarg :text :reader wl-syntax-error-text))
  (:report (lambda (c s) (write-string (wl-syntax-error-text c) s))))

(define-condition wl-incomplete (wl-syntax-error) ()
  (:report (lambda (c s) (write-string (wl-syntax-error-text c) s))))

(defvar *wl-text-length* 0 "The length of the Wolfram text being read: an error at its end means the text is incomplete.")

(defun %wl-error (pos fmt &rest args)
  "Signal a syntax error at character POS of the text.  One at the end of the text (or with no position) is a WL-INCOMPLETE: more text
could make it right."
  (error (if (or (null pos) (>= pos *wl-text-length*)) 'wl-incomplete 'wl-syntax-error)
         :text (format nil "Wolfram syntax: ~A~@[ (at character ~D)~]" (apply #'format nil fmt args) pos)))

(defun %wl-name-start-p (c) (or (alpha-char-p c) (char= c #\$)))
(defun %wl-name-char-p (c) (or (alphanumericp c) (char= c #\$)))

(defun %wl-pattern-tail (s i)
  "At the underscore at I of a pattern (x_, _, x_Integer): (values head-name-or-NIL next-index)."
  (let ((n (length s)) (j i))
    (loop while (and (< j n) (char= (char s j) #\_)) do (setq j (+ j 1)))
    (when (> (- j i) 1) (%wl-error i "patterns that match a sequence of arguments (__) are not supported"))
    (if (and (< j n) (%wl-name-start-p (char s j)))
        (let ((k j))
          (loop while (and (< k n) (%wl-name-char-p (char s k))) do (setq k (+ k 1)))
          (values (subseq s j k) k))
        (values nil j))))

(defun %wl-tokenize (s)
  "The tokens of the Wolfram text S, in order."
  (let ((i 0) (n (length s)) (toks nil) (space nil))
    (loop
      (when (>= i n) (return))
      (let ((c (char s i)))
        (cond
          ((member c '(#\Space #\Tab #\Newline #\Return)) (setq space t i (+ i 1)))
          ((and (char= c #\() (< (+ i 1) n) (char= (char s (+ i 1)) #\*))              ; a comment (* ... *)
           (let ((e (%string-search "*)" s (+ i 2))))
             (unless e (%wl-error i "a comment is never closed"))
             (setq i (+ e 2) space t)))
          ((or (digit-char-p c) (and (char= c #\.) (< (+ i 1) n) (digit-char-p (char s (+ i 1)))))
           (let ((start i) (int 0) (frac nil) (scale 1))
             (loop while (and (< i n) (digit-char-p (char s i))) do (setq int (+ (* int 10) (digit-char-p (char s i))) i (+ i 1)))
             (when (and (< (+ i 1) n) (char= (char s i) #\.) (digit-char-p (char s (+ i 1))))
               (setq frac t i (+ i 1))
               (loop while (and (< i n) (digit-char-p (char s i))) do (setq int (+ (* int 10) (digit-char-p (char s i))) scale (* scale 10) i (+ i 1))))
             (when (and (not frac) (< i n) (char= (char s i) #\.)
                        (not (and (< (+ i 1) n) (or (%wl-name-start-p (char s (+ i 1))) (digit-char-p (char s (+ i 1))) (member (char s (+ i 1)) '(#\/ #\@ #\.))))))
               (setq frac t i (+ i 1)))                                            ; 2.  is the real number 2.0
             (setq toks (cons (%make-wlt :num (if frac (coerce (/ int scale) 'double-float) int) start space) toks) space nil)))
          ((char= c #\_)                                                              ; _ and _Head: a pattern with no name
           (multiple-value-bind (head next) (%wl-pattern-tail s i)
             (setq toks (cons (%make-wlt :pat (cons nil head) i space) toks) space nil i next)))
          ((char= c #\#)                                                              ; #, #2: a slot of a pure function
           (let ((start i) (k 0) (digits nil))
             (setq i (+ i 1))
             (loop while (and (< i n) (digit-char-p (char s i))) do (setq k (+ (* k 10) (digit-char-p (char s i))) digits t i (+ i 1)))
             (setq toks (cons (%make-wlt :slot (if digits k 1) start space) toks) space nil)))
          ((%wl-name-start-p c)
           (let ((start i))
             (loop while (and (< i n) (%wl-name-char-p (char s i))) do (setq i (+ i 1)))
             (if (and (< i n) (char= (char s i) #\_))                                 ; x_ and x_Head: a named pattern
                 (let ((name (subseq s start i)))
                   (multiple-value-bind (head next) (%wl-pattern-tail s i)
                     (setq toks (cons (%make-wlt :pat (cons name head) start space) toks) space nil i next)))
                 (setq toks (cons (%make-wlt :sym (subseq s start i) start space) toks) space nil))))
          ((char= c #\")
           (let ((start i) (acc nil))
             (setq i (+ i 1))
             (loop
               (when (>= i n) (%wl-error start "a string is never closed"))
               (let ((d (char s i)))
                 (cond ((char= d #\") (setq i (+ i 1)) (return))
                       ((and (char= d #\\) (< (+ i 1) n)) (setq acc (cons (char s (+ i 1)) acc) i (+ i 2)))
                       (t (setq acc (cons d acc) i (+ i 1))))))
             (setq toks (cons (%make-wlt :str (coerce (reverse acc) 'string) start space) toks) space nil)))
          (t
           (let ((op (find-if (lambda (o) (and (<= (+ i (length o)) n) (string= o (subseq s i (+ i (length o)))))) *wl-operators*)))
             ;; "/." followed by a digit is a division by a number like .5, not ReplaceAll
             (when (and op (string= op "/.") (< (+ i 2) n) (digit-char-p (char s (+ i 2)))) (setq op "/"))
             (unless op (%wl-error i "unexpected character ~A" c))
             (setq toks (cons (%make-wlt :op op i space) toks) space nil i (+ i (length op))))))))
    (nreverse toks)))

;;; ---- parser -----------------------------------------------------------------------------------------------------------
;;; The tree: (:num v) (:str s) (:sym name) (:list item ...) (:call name arg ...) (:deriv name order arg ...)
;;; (:slot n) for # and #n, (:pat name head) for x_ and x_Head (either may be NIL), (:fun body) for body &.

(defun %wl-parse (text)
  "The syntax tree of the Wolfram expression TEXT."
  (let* ((*wl-text-length* (length text)) (toks (%wl-tokenize text)) (pos 0) (end (length text)))
    (labels ((peek () (car toks))
             (peek2 () (cadr toks))
             (take () (let ((tk (car toks))) (setq toks (cdr toks)) tk))
             (op-p (tk &optional name) (and tk (eq (wlt-type tk) :op) (or (null name) (string= (wlt-value tk) name))))
             (where (tk) (if tk (wlt-pos tk) end))
             (expect (name)
               (let ((tk (peek)))
                 (unless (op-p tk name) (%wl-error (where tk) "expected ~A~A" name (if tk (format nil " but found ~A" (wlt-value tk)) " at the end of the text")))
                 (take)))
             (starts-operand-p (tk)
               (and tk (or (member (wlt-type tk) '(:num :sym :str :slot)) (op-p tk "(") (op-p tk "{"))))
             (call (name &rest args) (list* :call name args))
             (args-until (close)
               (let ((acc nil))
                 (if (op-p (peek) close)
                     (take)
                     (loop (setq acc (cons (expr 0) acc))
                           (cond ((op-p (peek) ",") (take))
                                 ((op-p (peek) close) (take) (return))
                                 (t (%wl-error (where (peek)) "expected , or ~A" close)))))
                 (nreverse acc)))
             (primary ()
               (let ((tk (take)))
                 (unless tk (%wl-error end "the expression is incomplete"))
                 (let ((node
                         (case (wlt-type tk)
                           (:num (list :num (wlt-value tk)))
                           (:str (list :str (wlt-value tk)))
                           (:slot (list :slot (wlt-value tk)))
                           (:pat (list :pat (car (wlt-value tk)) (cdr (wlt-value tk))))
                           (:sym (let ((order 0))
                                   (loop while (op-p (peek) "'") do (take) (setq order (+ order 1)))
                                   (cond ((and (> order 0) (op-p (peek) "[")) (take) (list* :deriv (wlt-value tk) order (args-until "]")))
                                         ((> order 0) (%wl-error (wlt-pos tk) "a derivative mark needs arguments, as in y'[x]"))
                                         (t (list :sym (wlt-value tk))))))
                           (t (let ((v (wlt-value tk)))
                                (cond ((string= v "(") (let ((e (stmts))) (expect ")") e))
                                      ((string= v "{") (cons :list (args-until "}")))
                                      (t (%wl-error (wlt-pos tk) "unexpected ~A" v))))))))
                   (loop while (op-p (peek) "[")
                         do (take)
                            (cond ((op-p (peek) "[")                              ; x[[i]]: a part of x
                                   (take)
                                   (let ((idx (args-until "]")))
                                     (expect "]")
                                     (setq node (list* :call "Part" node idx))))
                                  (t (unless (eq (car node) :sym) (%wl-error (where (peek)) "only a name can be applied to arguments"))
                                     (setq node (list* :call (cadr node) (args-until "]"))))))
                   node)))
             (stmts ()
               ;; a; b; c  (CompoundExpression); a trailing ; makes the value Null
               (let ((items (list (expr 0))))
                 (loop while (op-p (peek) ";")
                       do (take)
                          (if (or (null (peek)) (op-p (peek) ")"))
                              (progn (setq items (cons (list :sym "Null") items)) (return))
                              (setq items (cons (expr 0) items))))
                 (if (cdr items) (list* :call "CompoundExpression" (nreverse items)) (car items))))
             (unary ()
               (let ((tk (peek)))
                 (cond ((op-p tk "-") (take) (call "Minus" (expr 480)))
                       ((op-p tk "+") (take) (expr 480))
                       ((op-p tk "!") (take) (call "Not" (expr 230)))
                       ((op-p tk "#") (%wl-error (wlt-pos tk) "pure functions (# and &) are not supported"))
                       (t (primary)))))
             (expr (min)
               (let ((left (unary)))
                 (loop
                   (let* ((tk (peek)) (v (and tk (eq (wlt-type tk) :op) (wlt-value tk))))
                     (cond
                       ((null tk) (return))
                       ((and v (string= v "!") (>= 600 min)) (take) (setq left (call "Factorial" left)))
                       ((and v (string= v "^") (>= 590 min)) (take) (setq left (call "Power" left (expr 590))))
                       ((and v (string= v "&") (>= 90 min)) (take) (setq left (list :fun left)))
                       ((and v (string= v "/@") (>= 620 min)) (take) (setq left (call "Map" left (expr 620))))
                       ((and v (string= v "@@") (>= 620 min)) (take) (setq left (call "Apply" left (expr 620))))
                       ((and v (string= v "=") (>= 40 min)) (take) (setq left (call "Set" left (expr 40))))
                       ((and v (string= v ":=") (>= 40 min)) (take) (setq left (call "SetDelayed" left (expr 40))))
                       ((and v (string= v "@") (>= 640 min))
                        (take) (unless (eq (car left) :sym) (%wl-error (wlt-pos tk) "only a name can be applied with @"))
                        (setq left (call (cadr left) (expr 640))))
                       ((and v (string= v "*") (>= 400 min)) (take) (setq left (call "Times" left (expr 401))))
                       ((and v (string= v "/") (>= 400 min)) (take) (setq left (call "Divide" left (expr 401))))
                       ((and (starts-operand-p tk) (>= 400 min)) (setq left (call "Times" left (expr 401))))       ; 2 x, x y, 2(x+1)
                       ((and v (string= v "+") (>= 310 min)) (take) (setq left (call "Plus" left (expr 311))))
                       ((and v (string= v "-") (>= 310 min)) (take) (setq left (call "Subtract" left (expr 311))))
                       ((and v (>= 290 min) (member v '("==" "!=" "<" ">" "<=" ">=") :test #'string=))
                        (take) (setq left (call (cdr (assoc v '(("==" . "Equal") ("!=" . "Unequal") ("<" . "Less") (">" . "Greater") ("<=" . "LessEqual") (">=" . "GreaterEqual")) :test #'string=))
                                                left (expr 291))))
                       ((and v (string= v "&&") (>= 215 min)) (take) (setq left (call "And" left (expr 216))))
                       ((and v (string= v "||") (>= 210 min)) (take) (setq left (call "Or" left (expr 211))))
                       ((and v (member v '("->" ":>") :test #'string=) (>= 120 min)) (take) (setq left (call "Rule" left (expr 120))))
                       ((and v (string= v "~") (>= 125 min)) (take) (setq left (call "Distributed" left (expr 125))))
                       ((and v (string= v "/.") (>= 110 min)) (take) (setq left (call "ReplaceAll" left (expr 111))))
                       ((and v (string= v "//") (>= 70 min))
                        (take) (let ((f (expr 71)))
                                 (unless (eq (car f) :sym) (%wl-error (wlt-pos tk) "only a name can follow //"))
                                 (setq left (call (cadr f) left))))
                       (t (return)))))
                 left)))
      (when (null toks) (%wl-error nil "there is nothing to read"))
      (let ((tree (stmts)))
        (when toks (%wl-error (where (peek)) "unexpected ~A" (wlt-value (peek))))
        tree))))

;;; ---- the Wolfram names of the layer's functions -----------------------------------------------------------------------------

(defvar *wl-functions*
  '(("Sin" . sin) ("Cos" . cos) ("Tan" . tan) ("ArcSin" . asin) ("ArcCos" . acos) ("ArcTan" . atan)
    ("Sinh" . sinh) ("Cosh" . cosh) ("Tanh" . tanh) ("Exp" . exp) ("Log" . log) ("Abs" . abs)
    ("Gamma" . gamma) ("LogGamma" . loggamma) ("Erf" . erf) ("Erfc" . erfc) ("Zeta" . zeta) ("Beta" . beta)
    ("BesselJ" . bessel-j) ("BesselI" . bessel-i) ("ProductLog" . lambert-w) ("Factorial" . factorial))
  "Wolfram function names and the heads the symbolic layer uses for them (the ones that differ only in case are left to the default).")

(defvar *wl-distributions*
  '(("NormalDistribution" . normal) ("UniformDistribution" . uniform) ("ExponentialDistribution" . exponential)
    ("GammaDistribution" . gamma) ("ChiSquareDistribution" . chi-square) ("CauchyDistribution" . cauchy)
    ("PoissonDistribution" . poisson) ("BinomialDistribution" . binomial) ("BernoulliDistribution" . bernoulli)
    ("GeometricDistribution" . geometric)))

(defun %wl-symbol (name)
  "The symbol for the variable NAME: upper case, except that i, pi, infinity and euler-gamma in lower case stay what they are."
  (let ((up (string-upcase name)))
    (if (member up '("I" "PI" "INFINITY" "EULER-GAMMA") :test #'string=)
        (intern name *package*)
        (intern up *package*))))

(defun %wl-atom (name)
  (cond ((string= name "Pi") 'pi) ((string= name "I") 'i) ((string= name "Infinity") 'infinity)
        ((string= name "E") (list 'exp 1)) ((string= name "EulerGamma") 'euler-gamma)
        ((string= name "Degree") (list '* 1/180 'pi))
        ((string= name "True") 'wl-true) ((string= name "False") 'wl-false) ((string= name "Null") 'wl-null)
        ((string= name "Indeterminate") 'indeterminate)
        (t (%wl-symbol name))))

(defun %wl-need (name args lo &optional (hi lo))
  (unless (and (>= (length args) lo) (or (null hi) (<= (length args) hi)))
    (error "Wolfram syntax: ~A takes ~A argument~:P, not ~D" name (if (eql lo hi) lo (if hi (format nil "~D to ~D" lo hi) (format nil "at least ~D" lo))) (length args)))
  args)

(defun %wl-splice (head vals)
  "VALS with the operands that are themselves (HEAD ...) spread out, so that a + b + c is one sum."
  (let ((acc nil))
    (dolist (v vals) (if (and (consp v) (eq (car v) head)) (dolist (x (cdr v)) (setq acc (cons x acc))) (setq acc (cons v acc))))
    (nreverse acc)))

(defvar *wl-evaluating* nil "True while a Wolfram expression is being evaluated (not just read): numbers are folded and lists threaded.")

(defparameter *wl-listable* '("Plus" "Times" "Power" "Divide" "Minus" "Subtract" "Sqrt" "Cot" "Sec" "Csc" "Coth" "Sech" "Csch" "ArcSinh" "ArcCosh" "ArcTanh")
  "The functions that work on each element of a list argument (together with the ones in *WL-FUNCTIONS*).")

(defun %wl-list-p (v)
  "True if V is a list value: the tagged list the evaluator makes, or a list a command returned (its first element is not a symbol)."
  (and (consp v) (or (eq (car v) 'wl-list) (not (symbolp (car v))))))
(defun %wl-items (v) (if (eq (car v) 'wl-list) (cdr v) v))
(defun %wl-mklist (items) (cons 'wl-list items))

(defun %wl-delist (e)
  "E with the evaluator's list tags removed: (wl-list 1 2) is (1 2)."
  (cond ((atom e) e)
        ((eq (car e) 'wl-list) (mapcar #'%wl-delist (cdr e)))
        (t (cons (%wl-delist (car e)) (%wl-delist (cdr e))))))

(defun %wl-auto (v)
  "V as Wolfram evaluates it: an expression with symbols in it is simplified (numbers, lists and booleans are left)."
  (if (or (atom v) (%wl-list-p v)) v (handler-case (simplify v) (error () v))))

(defun %wl-truth (b) (if b 'wl-true 'wl-false))

(defun %wl-fold (name vals)
  "The value of NAME[VALS] when all the arguments are numbers (or, for the logical functions, truth values), else NIL and NIL."
  (let ((a (car vals)) (b (cadr vals)))
    (flet ((nums () (and vals (every #'numberp vals)))
           (bool-p (x) (member x '(wl-true wl-false))))
      (handler-case
          (cond ((and (string= name "Plus") (nums)) (values (apply #'+ vals) t))
                ((and (string= name "Times") (nums)) (values (apply #'* vals) t))
                ((and (string= name "Subtract") (nums) (= (length vals) 2)) (values (- a b) t))
                ((and (string= name "Minus") (nums) (= (length vals) 1)) (values (- a) t))
                ((and (string= name "Divide") (nums) (= (length vals) 2) (/= b 0)) (values (/ a b) t))
                ((and (string= name "Power") (nums) (= (length vals) 2) (realp a) (realp b) (or (integerp b) (floatp a) (floatp b))
                      (not (and (zerop a) (< b 0))) (or (integerp b) (>= a 0)))
                 (values (expt a b) t))
                ((and (member name '("Equal" "Unequal" "Less" "Greater" "LessEqual" "GreaterEqual") :test #'string=) (= (length vals) 2) (every #'realp vals))
                 (values (%wl-truth (cond ((string= name "Equal") (= a b)) ((string= name "Unequal") (/= a b)) ((string= name "Less") (< a b))
                                          ((string= name "Greater") (> a b)) ((string= name "LessEqual") (<= a b)) (t (>= a b))))
                         t))
                ((and (string= name "Abs") (= (length vals) 1) (numberp a)) (values (abs a) t))
                ((and (string= name "Factorial") (= (length vals) 1) (integerp a) (<= 0 a 5000))
                 (values (let ((r 1)) (loop for k from 2 to a do (setq r (* r k))) r) t))
                ((and (string= name "Not") (= (length vals) 1) (bool-p a)) (values (%wl-truth (eq a 'wl-false)) t))
                ((and (string= name "And") vals (every #'bool-p vals)) (values (%wl-truth (every (lambda (x) (eq x 'wl-true)) vals)) t))
                ((and (string= name "Or") vals (every #'bool-p vals)) (values (%wl-truth (some (lambda (x) (eq x 'wl-true)) vals)) t))
                (t (values nil nil)))
        (error () (values nil nil))))))

(defun %wl-thread (name vals)
  "NAME applied to each element of the list arguments VALS (the others are used as they are), as a list; NIL if VALS has no list."
  (when (some #'%wl-list-p vals)
    (let* ((lens (remove-duplicates (mapcar (lambda (v) (length (%wl-items v))) (remove-if-not #'%wl-list-p vals)))))
      (when (cdr lens) (error "Wolfram syntax: ~A needs lists of the same length" name))
      (%wl-mklist (loop for i from 0 below (car lens)
                        collect (%wl-auto (%wl-build name (mapcar (lambda (v) (if (%wl-list-p v) (nth i (%wl-items v)) v)) vals))))))))

(defun %wl-build (name vals)
  "The Lisp expression for the call NAME[VALS...] of an ordinary function (not a command).  While evaluating, numbers are folded
(2 + 3 is 5, 1 < 2 is True) and a function that works on lists is applied to each element of a list argument."
  (when *wl-evaluating*
    (when (or (member name *wl-listable* :test #'string=) (assoc name *wl-functions* :test #'string=))
      (let ((threaded (%wl-thread name vals))) (when threaded (return-from %wl-build threaded))))
    (multiple-value-bind (v ok) (%wl-fold name vals) (when ok (return-from %wl-build v))))
  (let ((a (car vals)) (b (cadr vals)) (hit (assoc name *wl-functions* :test #'string=)) (dist (assoc name *wl-distributions* :test #'string=)))
    (cond
      ((string= name "Plus") (cond ((null vals) 0) ((null (cdr vals)) a) (t (cons '+ (%wl-splice '+ vals)))))
      ((string= name "Times") (cond ((null vals) 1) ((null (cdr vals)) a) (t (cons '* (%wl-splice '* vals)))))
      ((string= name "Power") (%wl-need name vals 2) (list 'expt a b))
      ((string= name "Divide") (%wl-need name vals 2)
       (if (and (integerp a) (integerp b) (/= b 0)) (/ a b) (list '/ a b)))
      ((string= name "Minus") (%wl-need name vals 1) (if (numberp a) (- a) (list '* -1 a)))
      ((string= name "Subtract") (%wl-need name vals 2) (cons '+ (%wl-splice '+ (list a (if (numberp b) (- b) (list '* -1 b))))))
      ((string= name "Sqrt") (%wl-need name vals 1) (list 'expt a 1/2))
      ((string= name "Log") (%wl-need name vals 1 2) (if (cdr vals) (list '/ (list 'log b) (list 'log a)) (list 'log a)))
      ((string= name "Cot") (list '/ (list 'cos a) (list 'sin a)))
      ((string= name "Sec") (list '/ 1 (list 'cos a)))
      ((string= name "Csc") (list '/ 1 (list 'sin a)))
      ((string= name "Coth") (list '/ (list 'cosh a) (list 'sinh a)))
      ((string= name "Sech") (list '/ 1 (list 'cosh a)))
      ((string= name "Csch") (list '/ 1 (list 'sinh a)))
      ((string= name "ArcSinh") (list 'log (list '+ a (list 'expt (list '+ (list 'expt a 2) 1) 1/2))))
      ((string= name "ArcCosh") (list 'log (list '+ a (list 'expt (list '+ (list 'expt a 2) -1) 1/2))))
      ((string= name "ArcTanh") (list '* 1/2 (list 'log (list '/ (list '+ 1 a) (list '+ 1 (list '* -1 a))))))
      ((string= name "PolyGamma") (%wl-need name vals 1 2) (if (cdr vals) (list 'polygamma a b) (list 'digamma a)))
      ((string= name "Equal") (%wl-need name vals 2) (list '= a b))
      ((string= name "Unequal") (%wl-need name vals 2) (list '/= a b))
      ((string= name "Less") (list '< a b)) ((string= name "Greater") (list '> a b))
      ((string= name "LessEqual") (list '<= a b)) ((string= name "GreaterEqual") (list '>= a b))
      ((string= name "And") (cons 'and vals)) ((string= name "Or") (cons 'or vals)) ((string= name "Not") (list 'not a))
      ((string= name "Rule") (%wl-need name vals 2) (list '-> a b))
      ((string= name "Distributed") (%wl-need name vals 2) (list 'distributed a b))
      ((string= name "List") vals)
      (hit (cons (cdr hit) vals))
      (dist (let ((args (if (and (eq (cdr dist) 'uniform) (= (length vals) 1) (consp a)) a vals)))
              (cond ((and (eq (cdr dist) 'normal) (null args)) (list 'normal 0 1))
                    ((and (eq (cdr dist) 'uniform) (null args)) (list 'uniform 0 1))
                    (t (cons (cdr dist) args)))))
      (t (cons (%wl-symbol name) vals)))))

;;; ---- the commands ----------------------------------------------------------------------------------------------------------

(defvar *wl-commands* (make-hash-table :test 'equal) "Wolfram function name -> function of the list of argument values, for the functions that compute.")

(defmacro defwl (name (args) &body body)
  "Define the Wolfram function NAME as a command: BODY computes from ARGS, the list of its (translated) arguments, lists as plain Lisp
lists, and may return a second value, a function that writes the result as Wolfram text."
  `(setf (gethash ,name *wl-commands*) (lambda (,args) (let ((,args (mapcar #'%wl-delist ,args))) (declare (ignorable ,args)) ,@body))))

(defmacro defwl-raw (name (args) &body body)
  "Like DEFWL, but ARGS keeps the evaluator's list tags (lists are values, told from calls by %WL-LIST-P), and the result should be a
list made by %WL-MKLIST: for the functions that work on lists."
  `(setf (gethash ,name *wl-commands*) (lambda (,args) (declare (ignorable ,args)) ,@body)))

(defvar *wl-option-names* '("DIRECTION" "ASSUMPTIONS" "METHOD" "GENERATECONDITIONS" "WORKINGPRECISION" "MAXITERATIONS" "PRECISIONGOAL" "ACCURACYGOAL" "DOMAIN" "TOLERANCE")
  "The names (upper case) of the options a Wolfram function can be given as Name -> value; they are not variables to a command.")

(defun %wl-options (args)
  "ARGS without the options among them (rules whose left side is an option name), and the options as an alist (name . value)."
  (let ((plain nil) (opts nil))
    (dolist (a args)
      (if (and (consp a) (eq (car a) '->) (symbolp (cadr a)) (cadr a) (member (symbol-name (cadr a)) *wl-option-names* :test #'string=))
          (setq opts (cons (cons (symbol-name (cadr a)) (caddr a)) opts))
          (setq plain (cons a plain))))
    (values (nreverse plain) opts)))

(defun %wl-iterator (spec who)
  "(values variable lower upper) of an iterator {x, a, b}, or {x, n} meaning {x, 1, n}."
  (unless (and (consp spec) (symbolp (car spec)) (member (length spec) '(2 3)))
    (error "Wolfram syntax: ~A needs an iterator like {x, a, b}, not ~S" who spec))
  (if (= (length spec) 3) (values (first spec) (second spec) (third spec)) (values (first spec) 1 (second spec))))

(defun %wl-var (v who)
  (unless (and v (symbolp v)) (error "Wolfram syntax: ~A needs a variable, not ~S" who v))
  v)

(defun %wl-iterated (who f specs combine)
  "F summed, integrated or multiplied over the iterators SPECS: the last iterator is the innermost."
  (let ((e f))
    (dolist (spec (reverse specs) e)
      (multiple-value-bind (v lo hi) (%wl-iterator spec who) (setq e (funcall combine e v lo hi))))))

(defwl "Integrate" (args)
  (%wl-need "Integrate" args 2 nil)
  (let ((f (car args)) (specs (cdr args)))
    (if (every #'symbolp specs)
        (let ((e f)) (dolist (v (reverse specs) e) (setq e (integrate e v))))
        (%wl-iterated "Integrate" f specs
                      (lambda (e v lo hi) (if (and (eql lo hi) nil) 0 (definite-integral e v lo hi)))))))

(defwl "D" (args)
  (%wl-need "D" args 2 nil)
  (let ((e (car args)))
    (dolist (spec (cdr args) e)
      (cond ((and spec (symbolp spec)) (setq e (differentiate e spec)))
            ((and (consp spec) (symbolp (car spec)) (integerp (cadr spec)) (>= (cadr spec) 0))
             (dotimes (i (cadr spec)) (setq e (differentiate e (car spec)))))
            (t (error "Wolfram syntax: D needs a variable or {variable, n}, not ~S" spec))))))

(defwl "Simplify" (args) (simplify (car (%wl-need "Simplify" (%wl-options args) 1))))
(defwl "FullSimplify" (args) (full-simplify (car (%wl-need "FullSimplify" (%wl-options args) 1))))
(defwl "Expand" (args) (expand (car (%wl-need "Expand" args 1))))
(defwl "Factor" (args) (factor (car (%wl-need "Factor" args 1))))
(defwl "Together" (args) (together (car (%wl-need "Together" args 1))))
(defwl "Cancel" (args) (cancel (car (%wl-need "Cancel" args 1))))
(defwl "Apart" (args) (%wl-need "Apart" args 1 2) (if (cdr args) (apart (car args) (cadr args)) (apart (car args))))
(defwl "TrigExpand" (args) (trig-expand (car (%wl-need "TrigExpand" args 1))))
(defwl "TrigReduce" (args) (trig-reduce (car (%wl-need "TrigReduce" args 1))))
(defwl "Collect" (args) (%wl-need "Collect" args 2) (collect-terms (car args) (cadr args)))

(defun %wl-solution-text (sols)
  "Solutions as the layer returns them (a list of alists) written as Wolfram rules: {{x -> 1}, {x -> -1}}."
  (format nil "{~{~A~^, ~}}"
          (mapcar (lambda (sol) (format nil "{~{~A~^, ~}}"
                                        (mapcar (lambda (pr) (format nil "~A -> ~A" (wl-format (car pr)) (wl-format (cdr pr)))) sol)))
                  sols)))

(defwl "Solve" (args)
  (multiple-value-bind (plain opts) (%wl-options args)
    (declare (ignore opts))
    (%wl-need "Solve" plain 2 3)
    (let ((sols (solve (first plain) (second plain))))
      (values sols #'%wl-solution-text))))

(defwl "FindRoot" (args)
  (%wl-need "FindRoot" args 2)
  (let* ((f (first args)) (f (if (and (consp f) (eq (car f) '=)) (list '+ (cadr f) (list '* -1 (caddr f))) f)) (spec (second args)))
    (unless (and (consp spec) (symbolp (car spec)) (numberp (cadr spec))) (error "Wolfram syntax: FindRoot needs {x, x0} as its second argument"))
    (let ((r (find-root f (car spec) (cadr spec))))
      (values (list (cons (car spec) r)) (lambda (sol) (%wl-solution-text (list sol)))))))

(defun %wl-direction (opts)
  (let ((d (cdr (assoc "DIRECTION" opts :test #'string-equal))))
    (cond ((null d) nil)
          ((member d '(1 -1) :test #'eql) (if (eql d 1) :below :above))
          ((and (stringp d) (string-equal d "FromAbove")) :above)
          ((and (stringp d) (string-equal d "FromBelow")) :below)
          (t (error "Wolfram syntax: Direction must be 1, -1, \"FromAbove\" or \"FromBelow\"")))))

(defwl "Limit" (args)
  (multiple-value-bind (plain opts) (%wl-options args)
    (%wl-need "Limit" plain 2)
    (let ((rule (second plain)))
      (unless (and (consp rule) (eq (car rule) '->) (symbolp (cadr rule))) (error "Wolfram syntax: Limit needs x -> a as its second argument"))
      (let ((dir (%wl-direction opts)))
        (if dir (limit (first plain) (cadr rule) (caddr rule) :direction dir) (limit (first plain) (cadr rule) (caddr rule)))))))

(defun %wl-series-text (sd)
  (if (and (consp sd) (eq (car sd) 'series-data)) (wl-format sd) (wl-format sd)))

(defwl "Series" (args)
  (%wl-need "Series" args 2)
  (let ((spec (second args)))
    (unless (and (consp spec) (= (length spec) 3) (symbolp (car spec)) (integerp (caddr spec))) (error "Wolfram syntax: Series needs {x, a, n} as its second argument"))
    (series (first args) (first spec) (second spec) (third spec))))

(defwl "Normal" (args)
  (%wl-need "Normal" args 1)
  (if (and (consp (car args)) (eq (caar args) 'series-data)) (series-normal (car args)) (car args)))

(defwl "Residue" (args)
  (%wl-need "Residue" args 2)
  (let ((spec (second args)))
    (unless (and (consp spec) (= (length spec) 2) (symbolp (car spec))) (error "Wolfram syntax: Residue needs {x, a} as its second argument"))
    (residue (first args) (first spec) (second spec))))

(defwl "Sum" (args)
  (%wl-need "Sum" args 2 nil)
  (%wl-iterated "Sum" (car args) (cdr args) (lambda (e v lo hi) (symbolic-sum e v lo hi))))
(defwl "Product" (args)
  (%wl-need "Product" args 2 nil)
  (%wl-iterated "Product" (car args) (cdr args) (lambda (e v lo hi) (symbolic-product e v lo hi))))

(defun %wl-numeric (v)
  (cond ((%wl-list-p v) (%wl-mklist (mapcar #'%wl-numeric (%wl-items v))))
        ((numberp v) (if (rationalp v) (coerce v 'double-float) v))
        (t (evaluate-expr v))))
(defwl-raw "N" (args) (%wl-numeric (car (%wl-need "N" args 1 2))))

(defun %wl-function-call (c who)
  "(values function-name argument) of an unknown function applied to one variable, as in y[x]."
  (unless (and (consp c) (symbolp (car c)) (= (length c) 2)) (error "Wolfram syntax: ~A needs a function of one variable like y[x], not ~S" who c))
  (values (car c) (cadr c)))

(defwl "DSolve" (args)
  (%wl-need "DSolve" args 3)
  (multiple-value-bind (y x) (%wl-function-call (second args) "DSolve")
    (let ((sols (dsolve (subst x 'wl-independent (first args)) y x)))
      (values sols (lambda (s) (format nil "{~{~A~^, ~}}"
                                       (mapcar (lambda (e) (format nil "{~A -> ~A}" (wl-format (list y x)) (wl-format e))) s)))))))

(defwl "RSolve" (args)
  (%wl-need "RSolve" args 3)
  (multiple-value-bind (a n) (%wl-function-call (second args) "RSolve")
    (let ((sols (rsolve (subst n 'wl-independent (first args)) a n)))
      (values sols (lambda (s) (format nil "{~{~A~^, ~}}"
                                       (mapcar (lambda (e) (format nil "{~A -> ~A}" (wl-format (list a n)) (wl-format e))) s)))))))

(defwl "LaplaceTransform" (args) (%wl-need "LaplaceTransform" args 3) (laplace-transform (first args) (second args) (third args)))
(defwl "InverseLaplaceTransform" (args) (%wl-need "InverseLaplaceTransform" args 3) (inverse-laplace-transform (first args) (second args) (third args)))
(defwl "ZTransform" (args) (%wl-need "ZTransform" args 3) (z-transform (first args) (second args) (third args)))
(defwl "InverseZTransform" (args) (%wl-need "InverseZTransform" args 3) (inverse-z-transform (first args) (second args) (third args)))
(defwl "FourierTransform" (args) (%wl-need "FourierTransform" args 3) (fourier-transform (first args) (second args) (third args)))
(defwl "InverseFourierTransform" (args) (%wl-need "InverseFourierTransform" args 3) (inverse-fourier-transform (first args) (second args) (third args)))
(defwl "GeneratingFunction" (args) (%wl-need "GeneratingFunction" args 3) (generating-function (first args) (second args) (third args)))

(defwl "Grad" (args) (%wl-need "Grad" args 2) (gradient (first args) (second args)))
(defwl "Div" (args) (%wl-need "Div" args 2) (divergence (first args) (second args)))
(defwl "Curl" (args) (%wl-need "Curl" args 2) (curl (first args) (second args)))
(defwl "Laplacian" (args) (%wl-need "Laplacian" args 2) (laplacian (first args) (second args)))
(defwl "Wronskian" (args) (%wl-need "Wronskian" args 2) (wronskian (first args) (second args)))

(defwl "PolynomialGCD" (args) (%wl-need "PolynomialGCD" args 2) (polynomial-gcd (first args) (second args)))
(defwl "PolynomialLCM" (args) (%wl-need "PolynomialLCM" args 2) (polynomial-lcm (first args) (second args)))
(defwl "PolynomialQuotient" (args) (%wl-need "PolynomialQuotient" args 3) (poly-quotient (first args) (second args) (third args)))
(defwl "PolynomialRemainder" (args) (%wl-need "PolynomialRemainder" args 3) (poly-remainder (first args) (second args) (third args)))
(defwl "Resultant" (args) (%wl-need "Resultant" args 3) (poly-resultant (first args) (second args) (third args)))
(defwl "Discriminant" (args) (%wl-need "Discriminant" args 2) (poly-discriminant (first args) (second args)))
(defwl "Coefficient" (args) (%wl-need "Coefficient" args 2 3) (poly-coefficient (first args) (second args) (if (cddr args) (third args) 1)))
(defwl "Exponent" (args) (%wl-need "Exponent" args 2) (poly-exponent (first args) (second args)))
(defwl "CoefficientList" (args) (%wl-need "CoefficientList" args 2) (poly-coefficient-list (first args) (second args)))
(defwl "GroebnerBasis" (args) (%wl-need "GroebnerBasis" args 2) (groebner-basis (first args) (second args)))

(defwl "PDF" (args) (%wl-need "PDF" args 2) (distribution-pdf (first args) (second args)))
(defwl "CDF" (args) (%wl-need "CDF" args 2) (distribution-cdf (first args) (second args)))
(defwl-raw "Mean" (args)
  (%wl-need "Mean" args 1)
  (let ((d (first args)))
    (if (and (%wl-list-p d) (not (and (symbolp (car d)) (rassoc (car d) *wl-distributions*))))
        (let ((items (%wl-items d)))
          (when (null items) (error "Wolfram syntax: Mean needs a list with something in it"))
          (/ (apply #'+ items) (length items)))
        (distribution-mean (%wl-delist d)))))
(defwl "Variance" (args) (%wl-need "Variance" args 1) (distribution-variance (first args)))
(defwl "Moment" (args) (%wl-need "Moment" args 2) (distribution-moment (first args) (second args)))
(defwl "MomentGeneratingFunction" (args) (%wl-need "MomentGeneratingFunction" args 2) (moment-generating-function (first args) (second args)))
(defwl "CharacteristicFunction" (args) (%wl-need "CharacteristicFunction" args 2) (characteristic-function (first args) (second args)))

(defun %wl-distributed (d who)
  (unless (and (consp d) (eq (car d) 'distributed) (symbolp (cadr d))) (error "Wolfram syntax: ~A needs x ~~ distribution as its second argument, as in x ~~ NormalDistribution[0, 1]" who))
  (values (cadr d) (caddr d)))

(defwl "Expectation" (args)
  (%wl-need "Expectation" args 2)
  (multiple-value-bind (x d) (%wl-distributed (second args) "Expectation") (expectation (first args) x d)))
(defwl "Probability" (args)
  (%wl-need "Probability" args 2)
  (multiple-value-bind (x d) (%wl-distributed (second args) "Probability") (probability (first args) x d)))

(defun %wl-substitute (e rules)
  (cond ((and (consp rules) (eq (car rules) '->)) (substitute-expr e (cadr rules) (caddr rules)))
        ((and (consp rules) (every (lambda (r) (and (consp r) (eq (car r) '->))) rules))
         (let ((tmp nil) (out e))                       ; replace all at once: through fresh names, so a value is not changed by a later rule
           (dolist (r rules) (let ((g (gensym "WL"))) (setq tmp (cons (list g (caddr r)) tmp) out (substitute-expr out (cadr r) g))))
           (dolist (g tmp out) (setq out (substitute-expr out (car g) (cadr g))))))
        (t (error "Wolfram syntax: /. needs a rule x -> v or a list of rules"))))

(defwl "ReplaceAll" (args) (%wl-need "ReplaceAll" args 2) (simplify (%wl-substitute (first args) (second args))))

;;; ---- the session: values, definitions, pure functions ------------------------------------------------------------------------------

(defstruct (wl-session (:constructor make-wl-session ()) (:copier nil))
  (values (make-hash-table :test 'eq))          ; symbol -> its value, or a WL-DELAYED
  (defs (make-hash-table :test 'eq)))           ; symbol -> list of (matchers body-tree)

(defvar *wl-session* (make-wl-session)
  "What assignments (x = 3, f[x_] := x^2) have defined, for the Wolfram expressions evaluated now.  A notebook has one of its own.")

(defun wl-reset ()
  "Forget every assignment and definition of the current Wolfram session."
  (setq *wl-session* (make-wl-session))
  t)

(defstruct (wl-delayed (:constructor make-wl-delayed (tree)) (:copier nil)) tree)
(defstruct (wl-fun (:constructor make-wl-fun (body env)) (:copier nil)) body env)

(defmethod print-object ((f wl-fun) stream) (write-string "#<Function>" stream))

(defvar *wl-env* nil "The local variables of the evaluation under way (pattern variables, Table iterators): an alist (symbol . value).")
(defvar *wl-slots* nil "The arguments of the pure function being applied: # is the first, #2 the second.")
(defvar *wl-depth* 0 "How deeply user definitions and pure functions are nested.")
(defparameter *wl-depth-limit* 250)

(defvar *wl-holds* (make-hash-table :test 'equal)
  "Functions that are given their arguments unevaluated (as syntax trees): Set, Table, If, Clear, ...")

(defmacro defwl-hold (name (args) &body body)
  "Define the Wolfram function NAME as one whose arguments are not evaluated first: BODY gets ARGS, their syntax trees."
  `(setf (gethash ,name *wl-holds*) (lambda (,args) (declare (ignorable ,args)) ,@body)))

(defun %wl-protected-p (name)
  (or (gethash name *wl-commands*) (gethash name *wl-holds*) (assoc name *wl-functions* :test #'string=)
      (assoc name *wl-distributions* :test #'string=)
      (member name '("Pi" "E" "I" "Infinity" "EulerGamma" "Degree" "True" "False" "Null" "Plus" "Times" "Power" "Sqrt" "List") :test #'string=)))

(defun %wl-assignable (name)
  (when (%wl-protected-p name) (error "Wolfram syntax: ~A is a built-in name and cannot be assigned to" name))
  (%wl-symbol name))

(defun %wl-lookup (sym)
  "(values value found) of the local variable or assigned value of SYM."
  (let ((e (assoc sym *wl-env*)))
    (if e
        (values (cdr e) t)
        (multiple-value-bind (v found) (gethash sym (wl-session-values *wl-session*))
          (cond ((not found) (values nil nil))
                ((wl-delayed-p v) (values (%wl-node (wl-delayed-tree v) t) t))
                (t (values v t)))))))

(defun %wl-specificity (def) (count :pat (car def) :key #'car))

(defun %wl-head-ok (head v)
  (cond ((null head) t)
        ((string= head "Integer") (integerp v))
        ((string= head "Real") (floatp v))
        ((string= head "Rational") (typep v 'ratio))
        ((string= head "Number") (numberp v))
        ((string= head "Symbol") (and v (symbolp v) (not (member v '(wl-true wl-false wl-null)))))
        ((string= head "String") (stringp v))
        ((string= head "List") (%wl-list-p v))
        (t (error "Wolfram syntax: a pattern like x_~A is not supported; the heads are Integer, Real, Rational, Number, Symbol, String and List" head))))

(defun %wl-match (matchers vals)
  "The bindings (an alist) that make the argument patterns MATCHERS match VALS, or :FAIL."
  (if (/= (length matchers) (length vals))
      :fail
      (let ((binds nil))
        (loop for m in matchers for v in vals
              do (cond ((eq (car m) :lit) (unless (equal (cadr m) v) (return-from %wl-match :fail)))
                       (t (unless (%wl-head-ok (caddr m) v) (return-from %wl-match :fail))
                          (when (cadr m) (setq binds (acons (cadr m) v binds))))))
        (or binds nil))))

(defun %wl-apply-defs (sym vals)
  "(values result t) if a definition of SYM matches the arguments VALS: the more specific definitions are tried first."
  (let ((defs (gethash sym (wl-session-defs *wl-session*))))
    (dolist (d (stable-sort (copy-list defs) #'< :key #'%wl-specificity) (values nil nil))
      (let ((b (%wl-match (car d) vals)))
        (unless (eq b :fail)
          (when (> *wl-depth* *wl-depth-limit*) (error "Wolfram syntax: recursion limit of ~D nested calls exceeded" *wl-depth-limit*))
          (return (values (let ((*wl-depth* (+ 1 *wl-depth*)) (*wl-env* b)) (%wl-node (cadr d) t)) t)))))))

(defun %wl-name-for-symbol (sym)
  "The Wolfram name of a command or built-in function that SYM (as read from a name) stands for, or NIL."
  (let ((up (symbol-name sym)) (found nil))
    (maphash (lambda (k v) (declare (ignore v)) (when (and (not found) (string-equal k up)) (setq found k))) *wl-commands*)
    (or found
        (find-if (lambda (n) (string-equal n up))
                 (append *wl-listable* '("Equal" "Unequal" "Less" "Greater" "LessEqual" "GreaterEqual" "And" "Or" "Not" "Rule" "List")
                         (mapcar #'car *wl-functions*) (mapcar #'car *wl-distributions*))))))

(defun %wl-head-call (sym vals)
  "SYM applied to the argument values VALS: a user's definition, else the built-in function of that name, else the expression SYM[VALS]."
  (multiple-value-bind (r ok) (%wl-apply-defs sym vals)
    (if ok
        r
        (let* ((nm (%wl-name-for-symbol sym)) (cmd (and nm (gethash nm *wl-commands*))))
          (cond (cmd (values (funcall cmd vals)))
                (nm (if (string= nm "List") (%wl-mklist vals) (let ((*wl-evaluating* t)) (%wl-build nm vals))))
                (t (cons sym vals)))))))

(defun wl-apply (f args)
  "Apply the function F, a pure function or the symbol of a function, to the argument values ARGS."
  (cond ((wl-fun-p f)
         (when (> *wl-depth* *wl-depth-limit*) (error "Wolfram syntax: recursion limit of ~D nested calls exceeded" *wl-depth-limit*))
         (let ((*wl-slots* args) (*wl-env* (wl-fun-env f)) (*wl-depth* (+ 1 *wl-depth*))) (%wl-node (wl-fun-body f) t)))
        ((and f (symbolp f)) (%wl-head-call f args))
        (t (error "Wolfram syntax: ~A cannot be applied to arguments" (wl-format f)))))

;;; ---- Set, SetDelayed, Clear, If, Table ----------------------------------------------------------------------------------------------

(defun %wl-define-function (lhs rhs)
  "Define the function whose call pattern is the tree LHS, a call, to have the body RHS (a tree)."
  (let* ((sym (%wl-assignable (cadr lhs)))
         (matchers (mapcar (lambda (a) (if (eq (car a) :pat)
                                           (list :pat (and (cadr a) (%wl-symbol (cadr a))) (caddr a))
                                           (list :lit (%wl-node a t))))
                           (cddr lhs)))
         (defs (gethash sym (wl-session-defs *wl-session*)))
         (same (find matchers defs :key #'car :test #'equal)))
    (if same
        (setf (cadr same) rhs)
        (setf (gethash sym (wl-session-defs *wl-session*)) (append defs (list (list matchers rhs)))))
    sym))

(defun %wl-set (args delayed)
  (%wl-need (if delayed "SetDelayed" "Set") args 2)
  (let ((lhs (first args)) (rhs (second args)))
    (case (car lhs)
      (:sym (let ((sym (%wl-assignable (cadr lhs))) (val (if delayed (make-wl-delayed rhs) (%wl-node rhs t))))
              (setf (gethash sym (wl-session-values *wl-session*)) val)
              (if delayed 'wl-null val)))
      (:call (%wl-define-function lhs rhs) (if delayed 'wl-null (%wl-node rhs t)))
      (t (error "Wolfram syntax: the left side of an assignment is a name or a call like f[x_]")))))

(defwl-hold "Set" (args) (%wl-set args nil))
(defwl-hold "SetDelayed" (args) (%wl-set args t))

(defwl-hold "Clear" (args)
  (dolist (a args)
    (unless (eq (car a) :sym) (error "Wolfram syntax: Clear needs names"))
    (let ((sym (%wl-symbol (cadr a))))
      (remhash sym (wl-session-values *wl-session*))
      (remhash sym (wl-session-defs *wl-session*))))
  'wl-null)
(setf (gethash "ClearAll" *wl-holds*) (gethash "Clear" *wl-holds*))

(defwl-hold "If" (args)
  (%wl-need "If" args 2 3)
  (let ((c (%wl-node (first args) t)))
    (cond ((eq c 'wl-true) (%wl-node (second args) t))
          ((eq c 'wl-false) (if (third args) (%wl-node (third args) t) 'wl-null))
          (t (error "Wolfram syntax: the condition of If did not give True or False, but ~A" (wl-format c))))))

(defun %wl-sequence (from to step)
  "The numbers FROM, FROM + STEP, ... up to TO, as a list (exact when the arguments are)."
  (unless (and (realp from) (realp to) (realp step) (/= step 0)) (error "Wolfram syntax: a range needs numbers and a step that is not 0"))
  (let ((n (floor (/ (- to from) step))))
    (when (> n 1000000) (error "Wolfram syntax: a range of more than a million elements"))
    (loop for i from 0 to n collect (+ from (* i step)))))

(defun %wl-iterator-values (spec)
  "(values variable-symbol-or-NIL values) of an iterator tree SPEC: n, {n}, {i, n}, {i, a, b}, {i, a, b, step} or {i, {v, ...}}."
  (if (not (eq (car spec) :list))
      (values nil (let ((n (%wl-node spec t))) (unless (and (integerp n) (>= n 0)) (error "Wolfram syntax: a count is a whole number, not ~A" (wl-format n))) (make-list n :initial-element nil)))
      (let ((items (cdr spec)))
        (if (and items (eq (car (first items)) :sym))
            (let* ((var (%wl-symbol (cadr (first items)))) (vals (mapcar (lambda (a) (%wl-node a t)) (cdr items))))
              (values var
                      (case (length vals)
                        (1 (if (%wl-list-p (first vals)) (%wl-items (first vals)) (%wl-sequence 1 (first vals) 1)))
                        (2 (%wl-sequence (first vals) (second vals) 1))
                        (3 (%wl-sequence (first vals) (second vals) (third vals)))
                        (t (error "Wolfram syntax: an iterator is {i, n}, {i, a, b} or {i, a, b, step}")))))
            (values nil (let ((n (and (= (length items) 1) (%wl-node (first items) t)))) (if (integerp n) (make-list n :initial-element nil) (error "Wolfram syntax: an iterator is {i, n}, {i, a, b} or {i, a, b, step}"))))))))

(defwl-hold "Table" (args)
  (%wl-need "Table" args 2 nil)
  (let ((body (car args)))
    (labels ((go-on (specs)
               (if (null specs)
                   (%wl-auto (%wl-node body t))
                   (multiple-value-bind (var vals) (%wl-iterator-values (car specs))
                     (%wl-mklist (mapcar (lambda (v) (let ((*wl-env* (if var (acons var v *wl-env*) *wl-env*))) (go-on (cdr specs)))) vals))))))
      (go-on (cdr args)))))

;;; ---- functions on lists --------------------------------------------------------------------------------------------------------------

(defun %wl-need-list (name v)
  (unless (%wl-list-p v) (error "Wolfram syntax: ~A needs a list, not ~A" name (wl-format v)))
  (%wl-items v))

(defwl-raw "Range" (args)
  (%wl-need "Range" args 1 3)
  (%wl-mklist (case (length args)
                (1 (%wl-sequence 1 (first args) 1))
                (2 (%wl-sequence (first args) (second args) 1))
                (t (%wl-sequence (first args) (second args) (third args))))))

(defwl-raw "Length" (args)
  (%wl-need "Length" args 1)
  (let ((v (first args))) (cond ((%wl-list-p v) (length (%wl-items v))) ((consp v) (length (cdr v))) (t 0))))
(defwl-raw "First" (args) (%wl-need "First" args 1) (let ((l (%wl-need-list "First" (first args)))) (if l (first l) (error "Wolfram syntax: First of an empty list"))))
(defwl-raw "Last" (args) (%wl-need "Last" args 1) (let ((l (%wl-need-list "Last" (first args)))) (if l (car (last l)) (error "Wolfram syntax: Last of an empty list"))))
(defwl-raw "Rest" (args) (%wl-need "Rest" args 1) (let ((l (%wl-need-list "Rest" (first args)))) (if l (%wl-mklist (cdr l)) (error "Wolfram syntax: Rest of an empty list"))))
(defwl-raw "Most" (args) (%wl-need "Most" args 1) (let ((l (%wl-need-list "Most" (first args)))) (if l (%wl-mklist (butlast l)) (error "Wolfram syntax: Most of an empty list"))))
(defwl-raw "Reverse" (args) (%wl-need "Reverse" args 1) (%wl-mklist (reverse (%wl-need-list "Reverse" (first args)))))
(defwl-raw "Join" (args) (%wl-mklist (apply #'append (mapcar (lambda (a) (%wl-need-list "Join" a)) args))))
(defwl-raw "Append" (args) (%wl-need "Append" args 2) (%wl-mklist (append (%wl-need-list "Append" (first args)) (list (second args)))))
(defwl-raw "Prepend" (args) (%wl-need "Prepend" args 2) (%wl-mklist (cons (second args) (%wl-need-list "Prepend" (first args)))))
(defwl-raw "Total" (args)
  (%wl-need "Total" args 1)
  (let ((l (%wl-need-list "Total" (first args))))
    (if (every #'numberp l) (apply #'+ l) (%wl-auto (cons '+ l)))))
(defwl-raw "Max" (args)
  (let ((l (if (and (= (length args) 1) (%wl-list-p (first args))) (%wl-items (first args)) args)))
    (unless (and l (every #'realp l)) (error "Wolfram syntax: Max needs numbers")) (apply #'max l)))
(defwl-raw "Min" (args)
  (let ((l (if (and (= (length args) 1) (%wl-list-p (first args))) (%wl-items (first args)) args)))
    (unless (and l (every #'realp l)) (error "Wolfram syntax: Min needs numbers")) (apply #'min l)))
(defwl-raw "Sort" (args)
  (%wl-need "Sort" args 1)
  (let ((l (copy-list (%wl-need-list "Sort" (first args)))))
    (%wl-mklist (if (every #'realp l) (sort l #'<) (sort l #'string< :key #'wl-format)))))
(defwl-raw "Flatten" (args)
  (%wl-need "Flatten" args 1)
  (labels ((flat (v) (if (%wl-list-p v) (mapcan (lambda (x) (copy-list (flat x))) (%wl-items v)) (list v))))
    (%wl-mklist (flat (first args)))))

(defun %wl-index (name l i)
  (unless (and (integerp i) (/= i 0) (<= (abs i) (length l))) (error "Wolfram syntax: ~A: there is no part ~A" name (wl-format i)))
  (nth (if (> i 0) (- i 1) (+ (length l) i)) l))

(defwl-raw "Part" (args)
  (%wl-need "Part" args 2 nil)
  (let ((v (first args)))
    (dolist (i (cdr args) v)
      (setq v (if (%wl-list-p v) (%wl-index "Part" (%wl-items v) i) (if (consp v) (%wl-index "Part" (cdr v) i) (error "Wolfram syntax: Part needs a list")))))))

(defun %wl-take-bounds (name l spec)
  "(values start end) of the part of the list L that SPEC (n, -n or {a, b}) names."
  (let ((n (length l)))
    (cond ((integerp spec) (if (>= spec 0) (values 0 (min spec n)) (values (max 0 (+ n spec)) n)))
          ((and (%wl-list-p spec) (= (length (%wl-items spec)) 2) (every #'integerp (%wl-items spec)))
           (let ((a (first (%wl-items spec))) (b (second (%wl-items spec))))
             (values (- (if (< a 0) (+ n a 1) a) 1) (if (< b 0) (+ n b 1) b))))
          (t (error "Wolfram syntax: ~A needs a count or {first, last}" name)))))
(defwl-raw "Take" (args)
  (%wl-need "Take" args 2)
  (let ((l (%wl-need-list "Take" (first args))))
    (multiple-value-bind (a b) (%wl-take-bounds "Take" l (second args))
      (unless (<= 0 a b (length l)) (error "Wolfram syntax: Take: that part is not in the list"))
      (%wl-mklist (subseq l a b)))))
(defwl-raw "Drop" (args)
  (%wl-need "Drop" args 2)
  (let ((l (%wl-need-list "Drop" (first args))))
    (multiple-value-bind (a b) (%wl-take-bounds "Drop" l (second args))
      (unless (<= 0 a b (length l)) (error "Wolfram syntax: Drop: that part is not in the list"))
      (%wl-mklist (append (subseq l 0 a) (subseq l b))))))
(defwl-raw "MemberQ" (args) (%wl-need "MemberQ" args 2) (%wl-truth (member (second args) (%wl-need-list "MemberQ" (first args)) :test #'equal)))

(defwl-raw "Map" (args)
  (%wl-need "Map" args 2)
  (%wl-mklist (mapcar (lambda (x) (%wl-auto (wl-apply (first args) (list x)))) (%wl-need-list "Map" (second args)))))
(defwl-raw "Apply" (args)
  (%wl-need "Apply" args 2)
  (%wl-auto (wl-apply (first args) (%wl-need-list "Apply" (second args)))))
(defwl-raw "Select" (args)
  (%wl-need "Select" args 2)
  (%wl-mklist (remove-if-not (lambda (x) (eq (wl-apply (second args) (list x)) 'wl-true)) (%wl-need-list "Select" (first args)))))
(defwl-raw "Fold" (args)
  (%wl-need "Fold" args 3)
  (let ((acc (second args)))
    (dolist (x (%wl-need-list "Fold" (third args)) acc) (setq acc (%wl-auto (wl-apply (first args) (list acc x)))))))
(defwl-raw "Nest" (args)
  (%wl-need "Nest" args 3)
  (let ((v (second args)))
    (unless (and (integerp (third args)) (>= (third args) 0)) (error "Wolfram syntax: Nest needs a count"))
    (dotimes (i (third args) v) (setq v (%wl-auto (wl-apply (first args) (list v)))))))
(defwl-raw "NestList" (args)
  (%wl-need "NestList" args 3)
  (let ((v (second args)) (out nil))
    (unless (and (integerp (third args)) (>= (third args) 0)) (error "Wolfram syntax: NestList needs a count"))
    (setq out (list v))
    (dotimes (i (third args)) (setq v (%wl-auto (wl-apply (first args) (list v))) out (cons v out)))
    (%wl-mklist (reverse out))))

;;; ---- whole-number and rounding functions ----------------------------------------------------------------------------------------------

(defun %wl-prime-p (n)
  (and (integerp n) (> n 1) (or (< n 4) (and (oddp n) (loop for d from 3 to (isqrt n) by 2 never (zerop (mod n d)))))))

(defmacro defwl-numeric (name (a &optional b) test result)
  "Define the Wolfram function NAME of one or two numbers: RESULT when TEST holds for the arguments, else the unevaluated call."
  `(defwl-raw ,name (args)
     (%wl-need ,name args ,(if b 2 1))
     (let ((,a (first args)) ,@(when b `((,b (second args)))))
       (if ,test ,result (cons ',(intern (string-upcase name)) args)))))

(defwl-numeric "Mod" (a b) (and (realp a) (realp b) (/= b 0)) (mod a b))
(defwl-numeric "Quotient" (a b) (and (realp a) (realp b) (/= b 0)) (values (floor a b)))
(defwl-numeric "Floor" (a) (realp a) (values (floor a)))
(defwl-numeric "Ceiling" (a) (realp a) (values (ceiling a)))
(defwl-numeric "Round" (a) (realp a) (values (round a)))
(defwl-numeric "EvenQ" (a) (integerp a) (%wl-truth (evenp a)))
(defwl-numeric "OddQ" (a) (integerp a) (%wl-truth (oddp a)))
(defwl-numeric "PrimeQ" (a) (integerp a) (%wl-truth (%wl-prime-p a)))
(defwl-numeric "GCD" (a b) (and (integerp a) (integerp b)) (gcd a b))
(defwl-numeric "LCM" (a b) (and (integerp a) (integerp b)) (lcm a b))

;;; ---- Eliminate, Roots, Reduce, NSolve ------------------------------------------------------------------------------------------------

(defun %wl-equation-expression (e)
  "The expression that is zero where the equation E holds: lhs - rhs of lhs == rhs, or E itself."
  (if (and (consp e) (eq (car e) '=)) (list '+ (cadr e) (list '* -1 (caddr e))) e))

(defun %wl-equality (var value) (list '= var value))

(defun %wl-disjunction (items) (cond ((null items) 'wl-false) ((null (cdr items)) (car items)) (t (cons 'or items))))
(defun %wl-conjunction (items) (cond ((null items) 'wl-true) ((null (cdr items)) (car items)) (t (cons 'and items))))

(defun %wl-solutions-condition (sols)
  "The solutions SOLS (a list of alists) as a condition: x == 1 || x == 2, or x == 2 && y == 1 for systems."
  (%wl-disjunction (mapcar (lambda (sol) (%wl-conjunction (mapcar (lambda (pr) (%wl-equality (car pr) (cdr pr))) sol))) sols)))

(defwl "Roots" (args)
  (%wl-need "Roots" args 2)
  (let ((var (second args)))
    (%wl-var var "Roots")
    (%wl-disjunction (mapcar (lambda (r) (%wl-equality var r)) (roots (%wl-equation-expression (first args)) var)))))

(defwl "Reduce" (args)
  (multiple-value-bind (plain opts) (%wl-options args)
    (declare (ignore opts))
    (%wl-need "Reduce" plain 2 3)
    (let ((eqs (first plain)))
      (when (and (consp eqs) (member (car eqs) '(< > <= >= /= and or)))
        (error "Wolfram syntax: Reduce handles equations (==) only, not inequalities"))
      (%wl-solutions-condition (solve eqs (second plain))))))

(defwl "NSolve" (args)
  (multiple-value-bind (plain opts) (%wl-options args)
    (declare (ignore opts))
    (%wl-need "NSolve" plain 2 3)
    (let ((sols (mapcar (lambda (sol) (mapcar (lambda (pr) (cons (car pr) (let ((v (cdr pr))) (handler-case (evaluate-expr v) (error () v))))) sol))
                        (solve (first plain) (second plain)))))
      (values sols #'%wl-solution-text))))

(defwl "Eliminate" (args)
  (%wl-need "Eliminate" args 2)
  (let* ((eqs (first args)) (eqs (if (and (consp eqs) (eq (car eqs) '=)) (list eqs) eqs)) (elim (second args))
         (elim (if (symbolp elim) (list elim) elim))
         (result (eliminate (mapcar #'%wl-equation-expression eqs) elim)))
    (%wl-conjunction (mapcar (lambda (poly) (list '= poly 0)) result))))

;;; ---- plots ----------------------------------------------------------------------------------------------------------------------------
;;; Plot, ParametricPlot, Plot3D and DensityPlot hold their expression: it is worked out with the plot variables standing for
;;; themselves (so an x assigned earlier does not get in), then evaluated at each sample with EVALUATE-EXPR.  The pictures are those of
;;; the graph functions (GRAPH-CURVES, GRAPH-FUNCTION3D, ...), so a plot can be clicked and a 3-D plot turned (view-graph).

(defparameter *wl-plot-option-names*
  '("PLOTRANGE" "PLOTLABEL" "AXESLABEL" "PLOTLEGENDS" "IMAGESIZE" "PLOTPOINTS" "JOINED" "PLOTSTYLE" "AXES" "FRAME" "GRIDLINES" "ASPECTRATIO"
    "MESH" "FILLING" "BACKGROUND" "PLOTMARKERS" "EXCLUSIONS" "MAXRECURSION" "IMAGEPADDING" "LABELSTYLE" "TICKS" "BOXED" "VIEWPOINT"
    "COLORFUNCTION" "BOXRATIOS" "PLOTTHEME" "FRAMELABEL")
  "The names (upper case) of the options of the plot functions.  The ones with an effect here are PlotRange, PlotLabel, AxesLabel, PlotLegends,
ImageSize, PlotPoints and Joined; the others are accepted and ignored.")

(defun %wl-plot-option-p (name) (and (stringp name) (member (string-upcase name) *wl-plot-option-names* :test #'string=)))

(defun %wl-ast-options (args)
  "The unevaluated ARGS (trees) of a plot function split into the others and the options (Name -> value): (values plain alist), the
alist of (NAME . value) with the values evaluated."
  (let ((plain nil) (opts nil))
    (dolist (a args)
      (if (and (eq (car a) :call) (string= (cadr a) "Rule") (eq (car (caddr a)) :sym) (%wl-plot-option-p (cadr (caddr a))))
          (setq opts (cons (cons (string-upcase (cadr (caddr a))) (%wl-node (cadddr a) t)) opts))
          (setq plain (cons a plain))))
    (values (nreverse plain) opts)))

(defun %wl-value-options (args)
  "The evaluated ARGS of a plot function split into the others and the options: (values plain alist) as for %WL-AST-OPTIONS."
  (let ((plain nil) (opts nil))
    (dolist (a args)
      (if (and (consp a) (eq (car a) '->) (cadr a) (symbolp (cadr a)) (%wl-plot-option-p (symbol-name (cadr a))))
          (setq opts (cons (cons (symbol-name (cadr a)) (caddr a)) opts))
          (setq plain (cons a plain))))
    (values (nreverse plain) opts)))

(defun %wl-num (v who)
  "V as a real number (an expression such as 2 Pi is evaluated), or an error."
  (let ((r (cond ((realp v) v) (t (handler-case (evaluate-expr v) (error () nil))))))
    (unless (realp r) (error "Wolfram syntax: ~A needs numbers, not ~A" who (wl-format (%wl-delist v))))
    r))

(defun %wl-opt (opts name) (cdr (assoc name opts :test #'string=)))

(defun %wl-label (v) (cond ((null v) nil) ((stringp v) v) (t (wl-format (%wl-delist v)))))

(defun %wl-plot-size (opts default-w default-h)
  "(values columns rows) of the picture: the ImageSize option (a number of pixels, or Tiny, Small, Medium, Large) or the defaults."
  (let ((s (%wl-opt opts "IMAGESIZE")))
    (let ((w (cond ((realp s) (max 20 (min 100 (round s 8))))
                   ((and s (symbolp s) (string-equal (symbol-name s) "Tiny")) 30)
                   ((and s (symbolp s) (string-equal (symbol-name s) "Small")) 40)
                   ((and s (symbolp s) (string-equal (symbol-name s) "Medium")) 60)
                   ((and s (symbolp s) (string-equal (symbol-name s) "Large")) 80)
                   (t default-w))))
      (values w (max 8 (round (* w default-h) default-w))))))

(defun %wl-range-option (opts)
  "(values xrange yrange) from PlotRange -> {ymin, ymax} or {{xmin, xmax}, {ymin, ymax}}; All and Automatic give NIL."
  (let ((v (%wl-opt opts "PLOTRANGE")))
    (cond ((not (%wl-list-p v)) nil)
          (t (let ((items (%wl-items v)))
               (cond ((and (= (length items) 2) (every (lambda (i) (or (realp i) (and (consp i) (not (%wl-list-p i))))) items))
                      (values nil (list (%wl-num (first items) "PlotRange") (%wl-num (second items) "PlotRange"))))
                     ((and (= (length items) 2) (every #'%wl-list-p items))
                      (flet ((pair (l) (let ((p (%wl-items l))) (and (= (length p) 2) (list (%wl-num (first p) "PlotRange") (%wl-num (second p) "PlotRange"))))))
                        (values (pair (first items)) (pair (second items)))))
                     (t (error "Wolfram syntax: PlotRange is {ymin, ymax} or {{xmin, xmax}, {ymin, ymax}}"))))))))

(defun %wl-axes-labels (opts n)
  "A list of N axis labels (strings or NIL) from AxesLabel -> {\"x\", \"y\"}."
  (let ((v (%wl-opt opts "AXESLABEL")) (out nil))
    (dotimes (i n) (setq out (cons (and (%wl-list-p v) (%wl-label (nth i (%wl-items v)))) out)))
    (nreverse out)))

(defun %wl-legend-names (opts exprs)
  "The names for a legend from PlotLegends: a list of strings, or \"Expressions\" for the expressions themselves."
  (let ((v (%wl-opt opts "PLOTLEGENDS")))
    (cond ((%wl-list-p v) (mapcar #'%wl-label (%wl-items v)))
          ((and (stringp v) (string-equal v "Expressions")) (mapcar (lambda (e) (wl-format e)) exprs))
          (t nil))))

(defun %wl-plot-spec (spec who)
  "(values variable-symbol lower upper) of the iterator tree {x, a, b} in a plot function."
  (unless (and (eq (car spec) :list) (= (length (cdr spec)) 3) (eq (car (cadr spec)) :sym))
    (error "Wolfram syntax: ~A needs a range like {x, a, b} for its variable" who))
  (values (%wl-symbol (cadr (cadr spec))) (%wl-num (%wl-node (caddr spec) t) who) (%wl-num (%wl-node (cadddr spec) t) who)))

(defun %wl-plot-expressions (tree vars)
  "The expression or expressions (a list: {f, g} is two) that the tree TREE gives with the plot variables VARS standing for themselves."
  (let* ((*wl-env* (append (mapcar (lambda (v) (cons v v)) vars) *wl-env*)) (v (%wl-node tree t)))
    (if (%wl-list-p v) (%wl-items v) (list v))))

(defun %wl-eval-real (expr bindings)
  "The real number EXPR comes to when its variables have the values BINDINGS, or NIL (an error, a complex number, infinity)."
  (handler-case (let ((r (if (realp expr) expr (evaluate-expr expr bindings)))) (and (realp r) r)) (error () nil)))

(defun %wl-plot-count (opts default who)
  (let ((n (or (%wl-opt opts "PLOTPOINTS") default)))
    (unless (and (integerp n) (>= n 2) (<= n 5000)) (error "Wolfram syntax: ~A: PlotPoints is a whole number from 2 to 5000" who))
    n))

(defun %wl-auto-yrange (ys)
  "The y range to use when none is given: the data's, unless a few huge values (the sides of tan x) would flatten the rest, in which case
the middle 96% of the values with room around them."
  (let* ((v (sort (remove-if-not #'%curve-finite-p (copy-list ys)) #'<)) (n (length v)))
    (when (> n 10)
      (let* ((lo (nth (floor (* 0.02 n)) v)) (hi (nth (min (- n 1) (ceiling (* 0.98 n))) v)) (span (- hi lo)) (full (- (car (last v)) (first v))))
        (when (and (> span 0) (> full (* 8 span))) (list (- lo (* 0.5 span)) (+ hi (* 0.5 span))))))))

(defwl-hold "Plot" (args)
  (multiple-value-bind (plain opts) (%wl-ast-options args)
    (%wl-need "Plot" plain 2)
    (multiple-value-bind (var lo hi) (%wl-plot-spec (second plain) "Plot")
      (let* ((exprs (%wl-plot-expressions (first plain) (list var))) (n (%wl-plot-count opts 200 "Plot"))
             (xs (loop for i below n collect (+ lo (* (- hi lo) (/ i (- n 1.0d0))))))
             (curves (mapcar (lambda (e) (cons xs (mapcar (lambda (x) (%wl-eval-real e (list (cons var x)))) xs))) exprs)))
        (multiple-value-bind (xr yr) (%wl-range-option opts)
          (multiple-value-bind (w h) (%wl-plot-size opts 60 16)
            (let ((labels (%wl-axes-labels opts 2)))
              (graph-curves curves :names (%wl-legend-names opts exprs) :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL"))
                                   :xlabel (first labels) :ylabel (second labels) :xrange (or xr (list lo hi))
                                   :yrange (or yr (%wl-auto-yrange (loop for c in curves append (cdr c))))))))))))

(defwl-hold "ParametricPlot" (args)
  (multiple-value-bind (plain opts) (%wl-ast-options args)
    (%wl-need "ParametricPlot" plain 2)
    (multiple-value-bind (var lo hi) (%wl-plot-spec (second plain) "ParametricPlot")
      (let* ((items (%wl-plot-expressions (first plain) (list var)))
             (pairs (cond ((and (= (length items) 2) (notany #'%wl-list-p items)) (list items))
                          ((every (lambda (i) (and (%wl-list-p i) (= (length (%wl-items i)) 2))) items) (mapcar #'%wl-items items))
                          (t (error "Wolfram syntax: ParametricPlot needs {x[t], y[t]} (or a list of those)"))))
             (n (%wl-plot-count opts 300 "ParametricPlot"))
             (ts (loop for i below n collect (+ lo (* (- hi lo) (/ i (- n 1.0d0))))))
             (curves (mapcar (lambda (p) (cons (mapcar (lambda (tt) (%wl-eval-real (first p) (list (cons var tt)))) ts)
                                               (mapcar (lambda (tt) (%wl-eval-real (second p) (list (cons var tt)))) ts)))
                             pairs)))
        (multiple-value-bind (xr yr) (%wl-range-option opts)
          (multiple-value-bind (w h) (%wl-plot-size opts 60 16)
            (let ((labels (%wl-axes-labels opts 2)))
              (graph-curves curves :names (%wl-legend-names opts (mapcar (lambda (p) (cons 'list p)) pairs)) :width w :height h
                                   :title (%wl-label (%wl-opt opts "PLOTLABEL")) :xlabel (first labels) :ylabel (second labels)
                                   :xrange xr :yrange yr))))))))

(defun %wl-two-ranges (plain who)
  "(values f xvar xlo xhi yvar ylo yhi) from the trees of Plot3D[f, {x, a, b}, {y, c, d}]."
  (%wl-need who plain 3)
  (multiple-value-bind (xv xlo xhi) (%wl-plot-spec (second plain) who)
    (multiple-value-bind (yv ylo yhi) (%wl-plot-spec (third plain) who)
      (values (first plain) xv xlo xhi yv ylo yhi))))

(defwl-hold "Plot3D" (args)
  (multiple-value-bind (plain opts) (%wl-ast-options args)
    (multiple-value-bind (f xv xlo xhi yv ylo yhi) (%wl-two-ranges plain "Plot3D")
      (let ((expr (car (%wl-plot-expressions f (list xv yv)))) (labels (%wl-axes-labels opts 3)))
        (multiple-value-bind (w h) (%wl-plot-size opts 60 24)
          (graph-function3d (lambda (a b) (%wl-eval-real expr (list (cons xv a) (cons yv b)))) xlo xhi ylo yhi
                            :grid (%wl-plot-count opts 30 "Plot3D") :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL"))
                            :xlabel (first labels) :ylabel (second labels) :zlabel (third labels)))))))

(defwl-hold "DensityPlot" (args)
  (multiple-value-bind (plain opts) (%wl-ast-options args)
    (multiple-value-bind (f xv xlo xhi yv ylo yhi) (%wl-two-ranges plain "DensityPlot")
      (let* ((expr (car (%wl-plot-expressions f (list xv yv)))) (n (%wl-plot-count opts 40 "DensityPlot")) (m (make-matrix n n)) (vals nil))
        (dotimes (i n)                                  ; row 0 is the top of the picture: the largest y
          (dotimes (j n)
            (let ((v (%wl-eval-real expr (list (cons xv (+ xlo (* (- xhi xlo) (/ j (- n 1.0d0)))))
                                               (cons yv (- yhi (* (- yhi ylo) (/ i (- n 1.0d0)))))))))
              (setf (mref m i j) (or v 0.0d0)) (when v (setq vals (cons v vals))))))
        (unless vals (error "Wolfram syntax: DensityPlot: the expression has no real values over that range"))
        (let ((lo (reduce #'min vals))) (dotimes (i n) (dotimes (j n) (unless (%curve-finite-p (mref m i j)) (setf (mref m i j) lo)))))
        (multiple-value-bind (w h) (%wl-plot-size opts 60 24)
          (graph-heatmap m :width w :height (min h n) :title (%wl-label (%wl-opt opts "PLOTLABEL"))))))))

;;; the plots of data

(defun %wl-numbers (items who) (mapcar (lambda (v) (%wl-num v who)) items))

(defun %wl-one-dataset (items who)
  "ITEMS (numbers, or pairs of numbers) as the curve (xs . ys): numbers are the y values of x = 1, 2, 3, ..."
  (cond ((every (lambda (i) (or (realp i) (and (consp i) (not (%wl-list-p i))))) items)
         (let ((ys (%wl-numbers items who))) (cons (loop for i from 1 to (length ys) collect i) ys)))
        ((every (lambda (i) (and (%wl-list-p i) (= (length (%wl-items i)) 2))) items)
         (cons (%wl-numbers (mapcar (lambda (i) (first (%wl-items i))) items) who) (%wl-numbers (mapcar (lambda (i) (second (%wl-items i))) items) who)))
        (t (error "Wolfram syntax: ~A needs a list of numbers, a list of {x, y} pairs, or a list of those" who))))

(defun %wl-datasets (data who)
  "DATA, a list value, as a list of curves (xs . ys): {y1, y2, ...}, {{x1, y1}, ...}, or several of those in a list."
  (unless (%wl-list-p data) (error "Wolfram syntax: ~A needs a list of data" who))
  (let ((items (%wl-items data)))
    (when (null items) (error "Wolfram syntax: ~A: there is no data" who))
    (cond ((every (lambda (i) (or (realp i) (and (consp i) (not (%wl-list-p i))))) items) (list (%wl-one-dataset items who)))
          ((every (lambda (i) (and (%wl-list-p i) (= (length (%wl-items i)) 2) (notany #'%wl-list-p (%wl-items i)))) items) (list (%wl-one-dataset items who)))
          ((every #'%wl-list-p items) (mapcar (lambda (i) (%wl-one-dataset (%wl-items i) who)) items))
          (t (error "Wolfram syntax: ~A needs a list of numbers, a list of {x, y} pairs, or a list of those" who)))))

(defun %wl-list-plot (args who joined-default)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need who plain 1)
    (let* ((curves (%wl-datasets (first plain) who)) (labels (%wl-axes-labels opts 2)) (j (%wl-opt opts "JOINED"))
           (joined (if j (eq j 'wl-true) joined-default)))
      (multiple-value-bind (xr yr) (%wl-range-option opts)
        (multiple-value-bind (w h) (%wl-plot-size opts 60 16)
          (graph-curves curves :names (%wl-legend-names opts nil) :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL"))
                               :xlabel (first labels) :ylabel (second labels) :xrange xr :yrange yr :joined joined))))))

(defwl-raw "ListPlot" (args) (%wl-list-plot args "ListPlot" nil))
(defwl-raw "ListLinePlot" (args) (%wl-list-plot args "ListLinePlot" t))

(defun %wl-matrix-rows (m who)
  (unless (and (%wl-list-p m) (every #'%wl-list-p (%wl-items m))) (error "Wolfram syntax: ~A needs a matrix, a list of lists of numbers" who))
  (let ((rows (mapcar (lambda (r) (%wl-numbers (%wl-items r) who)) (%wl-items m))))
    (unless (and rows (every (lambda (r) (= (length r) (length (car rows)))) rows)) (error "Wolfram syntax: ~A needs rows of the same length" who))
    rows))

(defwl-raw "ListPlot3D" (args)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need "ListPlot3D" plain 1)
    (let ((labels (%wl-axes-labels opts 3)))
      (multiple-value-bind (w h) (%wl-plot-size opts 60 24)
        (graph-surface (%wl-matrix-rows (first plain) "ListPlot3D") :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL"))
                                                                    :xlabel (first labels) :ylabel (second labels) :zlabel (third labels))))))

(defwl-raw "ListPointPlot3D" (args)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need "ListPointPlot3D" plain 1)
    (let ((rows (%wl-matrix-rows (first plain) "ListPointPlot3D")) (labels (%wl-axes-labels opts 3)))
      (unless (every (lambda (r) (= (length r) 3)) rows) (error "Wolfram syntax: ListPointPlot3D needs {x, y, z} triples"))
      (multiple-value-bind (w h) (%wl-plot-size opts 60 24)
        (graph-scatter3d (mapcar #'first rows) (mapcar #'second rows) (mapcar #'third rows) :width w :height h
                         :title (%wl-label (%wl-opt opts "PLOTLABEL")) :xlabel (first labels) :ylabel (second labels) :zlabel (third labels))))))

(defwl-raw "MatrixPlot" (args)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need "MatrixPlot" plain 1)
    (let* ((rows (%wl-matrix-rows (first plain) "MatrixPlot")) (m (make-matrix (length rows) (length (car rows)))))
      (loop for r in rows for i from 0 do (loop for v in r for j from 0 do (setf (mref m i j) v)))
      (graph-heatmap m :title (%wl-label (%wl-opt opts "PLOTLABEL"))))))

(defwl-raw "Histogram" (args)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need "Histogram" plain 1 2)
    (let* ((data (%wl-numbers (%wl-need-list "Histogram" (first plain)) "Histogram")) (n (length data))
           (bins (cond ((second plain) (second plain)) (t (max 5 (min 30 (+ 1 (ceiling (log (max n 2) 2)))))))))
      (unless (>= n 2) (error "Wolfram syntax: Histogram needs at least two numbers"))
      (unless (and (integerp bins) (>= bins 1) (<= bins 200)) (error "Wolfram syntax: Histogram: the number of bins is a whole number from 1 to 200"))
      (multiple-value-bind (w h) (%wl-plot-size opts 60 16)
        (graph-histogram data :bins bins :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL")))))))

(defwl-raw "BoxWhiskerChart" (args)
  (multiple-value-bind (plain opts) (%wl-value-options args)
    (%wl-need "BoxWhiskerChart" plain 1)
    (let* ((items (%wl-need-list "BoxWhiskerChart" (first plain)))
           (groups (if (every #'%wl-list-p items)
                       (mapcar (lambda (g) (%wl-numbers (%wl-items g) "BoxWhiskerChart")) items)
                       (list (%wl-numbers items "BoxWhiskerChart")))))
      (multiple-value-bind (w h) (%wl-plot-size opts 60 16)
        (graph-boxplot groups :width w :height h :title (%wl-label (%wl-opt opts "PLOTLABEL")) :p-value nil)))))

;;; ---- evaluating a tree ----------------------------------------------------------------------------------------------------------------

(defun %wl-eval-symbol (name ev)
  (cond ((not ev) (%wl-atom name))
        ((member name '("Pi" "E" "I" "Infinity" "EulerGamma" "Degree" "True" "False" "Null") :test #'string=) (%wl-atom name))
        (t (let ((sym (%wl-symbol name)))
             (multiple-value-bind (v found) (%wl-lookup sym) (if found v sym))))))

(defun %wl-node (ast ev)
  "The Lisp value of the syntax tree AST: with EV the commands (Integrate, Solve, ...) are carried out, otherwise they are left as
expressions headed by their names.  A command's second value, a function that prints its result as Wolfram text, is passed on."
  (case (car ast)
    (:num (cadr ast))
    (:str (cadr ast))
    (:sym (%wl-eval-symbol (cadr ast) ev))
    (:list (let ((vals (mapcar (lambda (a) (%wl-node a ev)) (cdr ast)))) (if ev (%wl-mklist vals) vals)))
    (:slot (if ev
               (if (<= (cadr ast) (length *wl-slots*)) (nth (- (cadr ast) 1) *wl-slots*) (error "Wolfram syntax: # outside a pure function (or too few arguments)"))
               (list 'slot (cadr ast))))
    (:fun (if ev (make-wl-fun (cadr ast) *wl-env*) (list 'function (%wl-node (cadr ast) nil))))
    (:pat (if ev
              (error "Wolfram syntax: a pattern like x_ can only stand in the arguments of a definition, f[x_] := ...")
              (list 'pattern (and (cadr ast) (%wl-symbol (cadr ast))) (caddr ast))))
    (:deriv (let* ((name (cadr ast)) (order (caddr ast)) (vals (mapcar (lambda (a) (%wl-node a ev)) (cdddr ast))))
              (unless vals (error "Wolfram syntax: y'[x] needs an argument"))
              ;; y'[0] does not name the variable: DSolve and RSolve put theirs in for the placeholder WL-INDEPENDENT
              (let ((var (if (and (car vals) (symbolp (car vals)) (not (numberp (car vals)))) (car vals) 'wl-independent)))
                (if (= order 1) (list 'diff (cons (%wl-symbol name) vals) var) (list 'diff (cons (%wl-symbol name) vals) var order)))))
    (:call (let ((name (cadr ast)) (args (cddr ast)))
             (cond
               ((and ev (gethash name *wl-holds*)) (funcall (gethash name *wl-holds*) args))
               ((and (string= name "Power") (= (length args) 2) (equal (car args) '(:sym "E")))
                (list 'exp (%wl-node (cadr args) ev)))
               (t (let ((vals (mapcar (lambda (a) (%wl-node a ev)) args)))
                    (cond ((not ev) (%wl-build name vals))
                          ((string= name "CompoundExpression") (if vals (car (last vals)) 'wl-null))
                          (t (multiple-value-bind (held found) (if (%wl-protected-p name) (values nil nil) (%wl-lookup (%wl-symbol name)))
                               ;; a variable that holds a function (a pattern variable f_ bound to Sin, or sq = #^2 &) is applied
                               (if (and found (or (wl-fun-p held) (and held (symbolp held) (not (member held '(wl-true wl-false wl-null))))))
                                   (wl-apply held vals)
                                   (multiple-value-bind (r ok) (%wl-apply-defs (%wl-symbol name) vals)
                                     (if ok
                                         r
                                         (let ((cmd (gethash name *wl-commands*)))
                                           (cond (cmd (funcall cmd vals))
                                                 ((string= name "List") (%wl-mklist vals))
                                                 (t (let ((*wl-evaluating* t)) (%wl-build name vals))))))))))))))))
    (t (error "Wolfram syntax: cannot read ~S" ast))))

(defun %wl-parse-state (text)
  ":OK if TEXT is a whole expression, :INCOMPLETE if it ends too soon, :BLANK if it holds nothing, :ERROR otherwise."
  (handler-case
      (let ((*wl-text-length* (length text)))
        (if (null (%wl-tokenize text)) :blank (progn (%wl-parse text) :ok)))
    (wl-incomplete () :incomplete)
    (error () :error)))

(defun wl-statements (text)
  "TEXT cut into its statements, as a Wolfram notebook cell is: a line that completes an expression ends a statement, and one that
does not (an open bracket, a trailing operator) goes on to the next line; ; also ends one.  Returns a list of strings.  A text with
an error in it comes back with the faulty statement in the list, so that evaluating it reports the error."
  (let ((acc nil) (out nil))
    (dolist (line (split-lines text))
      (setq acc (if acc (format nil "~A~%~A" acc line) line))
      (case (%wl-parse-state acc)
        (:incomplete nil)
        (:blank (setq acc nil))
        (t (setq out (cons acc out) acc nil))))
    (when (and acc (not (eq (%wl-parse-state acc) :blank))) (setq out (cons acc out)))
    (nreverse out)))

(defun wl-form (text)
  "The Lisp expression for the Wolfram expression TEXT, nothing evaluated (Integrate[x^2, x] is the list (INTEGRATE (EXPT X 2) X))."
  (%wl-node (%wl-parse text) nil))

(defun %wl-run (text)
  "(values result printer) of the Wolfram expression TEXT.  An expression that is not a command (Sin[Pi/6], 2 + 3 x) is evaluated as
Wolfram evaluates it, by SIMPLIFY; one the layer cannot simplify is returned as it was read."
  (let ((tree (%wl-parse text)))
    (multiple-value-bind (value printer) (let ((*wl-env* nil) (*wl-slots* nil) (*wl-depth* 0)) (%wl-node tree t))
      (if (or printer (not (eq (car tree) :call)) (gethash (cadr tree) *wl-commands*) (gethash (cadr tree) *wl-holds*)
              (not (consp value)) (not (symbolp (car value))) (member (car value) '(-> wl-list)))
          (values value printer)
          (values (handler-case (simplify value) (error () value)) nil)))))

(defun wl (text)
  "Read the Wolfram expression TEXT, evaluate it with the symbolic layer, and return the result as a Lisp expression:
(wl \"Integrate[x^2, x]\") is (* 1/3 (EXPT X 3)).  See WL-STRING for the result as Wolfram text."
  (%wl-delist (values (%wl-run text))))

(defun wl-string (text)
  "Read and evaluate the Wolfram expression TEXT as WL does, and return the result written as Wolfram text."
  (multiple-value-bind (value printer) (%wl-run text)
    (cond (printer (funcall printer value))
          ((eq value 'wl-null) "")
          (t (wl-format value)))))

;;; ---- writing Wolfram text -------------------------------------------------------------------------------------------------------

(defun %wl-capitalize (name)
  (apply #'%string-concat (mapcar #'string-capitalize (%split-string (substitute #\Space #\- name) #\Space))))

(defvar *wl-extra-heads* '((digamma . "PolyGamma") (polygamma . "PolyGamma") (gamma-p . "GammaP") (gamma-q . "GammaQ") (beta-inc . "BetaInc")
                           (series-data . "SeriesData") (normal . "NormalDistribution") (uniform . "UniformDistribution")
                           (exponential . "ExponentialDistribution") (chi-square . "ChiSquareDistribution") (cauchy . "CauchyDistribution")
                           (poisson . "PoissonDistribution") (binomial . "BinomialDistribution") (bernoulli . "BernoulliDistribution")
                           (geometric . "GeometricDistribution")
                           (mod . "Mod") (quotient . "Quotient") (floor . "Floor") (ceiling . "Ceiling") (round . "Round")
                           (evenq . "EvenQ") (oddq . "OddQ") (primeq . "PrimeQ") (gcd . "GCD") (lcm . "LCM"))
  "Heads the symbolic layer uses that have a Wolfram name not found in *WL-FUNCTIONS*.")

(defun %wl-head-name (head)
  "The Wolfram name of the function HEAD: the function names the layer knows are capitalised as Wolfram has them; any other head is
a user's function and is written as the variables are, in lower case."
  (let ((rev (find head *wl-functions* :key #'cdr)) (extra (assoc head *wl-extra-heads*)))
    (cond (rev (car rev))
          (extra (cdr extra))
          (t (%wl-symbol-name head)))))

(defun %wl-symbol-name (s)
  (let ((name (symbol-name s)))
    (cond ((null s) "{}")
          ((eq s 'pi) "Pi") ((eq s 'i) "I") ((eq s 'infinity) "Infinity") ((eq s 'euler-gamma) "EulerGamma")
          ((eq s 'indeterminate) "Indeterminate")
          ((eq s 'wl-true) "True") ((eq s 'wl-false) "False") ((eq s 'wl-null) "Null")
          ((eq s t) "t")
          ((and (> (length name) 1) (member (char name 0) '(#\C #\K)) (every #'digit-char-p (subseq name 1)))
           (format nil "~A[~A]" (char name 0) (subseq name 1)))
          ((some #'lower-case-p name) name)
          (t (string-downcase name)))))

(defun %wl-paren (string wrap) (if wrap (%string-concat "(" string ")") string))

(defun %wl-negative-p (e)
  "True for a negative number or a product whose first factor is one."
  (or (and (realp e) (< e 0)) (and (consp e) (eq (car e) '*) (realp (cadr e)) (< (cadr e) 0))))

(defun %wl-negate (e)
  "The positive counterpart of the negative term E."
  (cond ((realp e) (- e))
        ((eql (cadr e) -1) (if (cdddr e) (cons '* (cddr e)) (caddr e)))
        (t (list* '* (- (cadr e)) (cddr e)))))

(defun %wl-float-string (x)
  (let* ((s (princ-to-string x)) (d (position #\d s :test #'char-equal)))
    (if d (subseq s 0 d) s)))

(defun %wl-denominator-factor (f)
  "If F is a power with a negative rational exponent, the factor it divides by."
  (when (and (consp f) (eq (car f) 'expt) (rationalp (caddr f)) (< (caddr f) 0))
    (if (eql (caddr f) -1) (cadr f) (list 'expt (cadr f) (- (caddr f))))))

(defun %wl-times (factors prec)
  (let ((num nil) (den nil) (neg nil))
    (dolist (f factors)
      (cond ((rationalp f)
             (let ((p (numerator f)) (q (denominator f)))
               (when (and (null num) (null neg) (< p 0)) (setq neg t p (- p)))
               (unless (eql p 1) (setq num (cons p num)))
               (unless (eql q 1) (setq den (cons q den)))))
            ((%wl-denominator-factor f) (setq den (cons (%wl-denominator-factor f) den)))
            (t (setq num (cons f num)))))
    (setq num (nreverse num) den (nreverse den))
    (let* ((nums (if num (%join-strings (mapcar (lambda (f) (%wlf f 401)) num) "*") "1"))
           (body (if den
                     (let ((ds (mapcar (lambda (f) (%wlf f 401)) den)))
                       (format nil "~A/~A" nums (if (null (cdr den)) (car ds) (%string-concat "(" (%join-strings ds "*") ")"))))
                     nums)))
      (%wl-paren (if neg (%string-concat "-" body) body) (> prec (if neg 480 400))))))

(defun %wl-plus (terms prec)
  (let ((out (make-string-output-stream)) (first t))
    (dolist (tm terms)
      (cond (first (if (%wl-negative-p tm)
                       (format out "-~A" (%wlf (%wl-negate tm) 311))
                       (write-string (%wlf tm 311) out)))
            ((%wl-negative-p tm) (format out " - ~A" (%wlf (%wl-negate tm) 311)))
            (t (format out " + ~A" (%wlf tm 311))))
      (setq first nil))
    (%wl-paren (get-output-stream-string out) (> prec 310))))

(defun %wlf (e prec)
  "E written as Wolfram text for a place that binds with precedence PREC (parentheses are added when it binds less)."
  (cond
    ((integerp e) (%wl-paren (princ-to-string e) (and (< e 0) (> prec 480))))
    ((rationalp e) (%wl-paren (format nil "~D/~D" (numerator e) (denominator e)) (> prec 400)))
    ((floatp e) (%wl-paren (%wl-float-string e) (and (< e 0) (> prec 480))))
    ((stringp e) (format nil "\"~A\"" e))
    ((wl-fun-p e) "Function[<>]")
    ((graph-p e) (if (graph-rotatable-p e) "-Graphics3D-" "-Graphics-"))
    ((symbolp e) (%wl-symbol-name e))
    ((not (consp e)) (princ-to-string e))
    ((eq (car e) 'wl-list) (format nil "{~{~A~^, ~}}" (mapcar (lambda (x) (%wlf x 0)) (cdr e))))
    ((not (symbolp (car e))) (format nil "{~{~A~^, ~}}" (mapcar (lambda (x) (%wlf x 0)) e)))
    (t (let ((h (car e)) (a (cdr e)))
         (cond
           ((eq h '+) (if (cdr a) (%wl-plus a prec) (%wlf (car a) prec)))
           ((eq h '*) (if (cdr a) (%wl-times a prec) (%wlf (car a) prec)))
           ((and (eq h '-) (null (cdr a))) (%wl-paren (%string-concat "-" (%wlf (car a) 481)) (> prec 480)))
           ((eq h '-) (%wl-plus (list (car a) (list '* -1 (cadr a))) prec))
           ((eq h '/) (%wl-paren (format nil "~A/~A" (%wlf (car a) 401) (%wlf (cadr a) 401)) (> prec 400)))
           ((and (eq h 'expt) (eql (cadr a) 1/2)) (format nil "Sqrt[~A]" (%wlf (car a) 0)))
           ((and (eq h 'expt) (rationalp (cadr a)) (< (cadr a) 0))
            (%wl-times (list e) prec))
           ((eq h 'expt) (%wl-paren (format nil "~A^~A" (%wlf (car a) 591) (%wlf (cadr a) 589)) (> prec 590)))
           ((and (eq h 'exp) (eql (car a) 1)) "E")
           ((eq h 'exp) (%wl-paren (format nil "E^~A" (%wlf (car a) 589)) (> prec 590)))
           ((eq h 'sqrt) (format nil "Sqrt[~A]" (%wlf (car a) 0)))
           ((member h '(= < > <= >= /=))
            (%wl-paren (format nil "~A ~A ~A" (%wlf (car a) 291) (cdr (assoc h '((= . "==") (< . "<") (> . ">") (<= . "<=") (>= . ">=") (/= . "!="))))
                               (%wlf (cadr a) 291))
                       (> prec 290)))
           ((eq h 'and) (%wl-paren (%join-strings (mapcar (lambda (x) (%wlf x 216)) a) " && ") (> prec 215)))
           ((eq h 'or) (%wl-paren (%join-strings (mapcar (lambda (x) (%wlf x 211)) a) " || ") (> prec 210)))
           ((eq h 'not) (%wl-paren (%string-concat "!" (%wlf (car a) 231)) (> prec 230)))
           ((eq h '->) (%wl-paren (format nil "~A -> ~A" (%wlf (car a) 121) (%wlf (cadr a) 120)) (> prec 120)))
           ((eq h 'distributed) (%wl-paren (format nil "~A ~~ ~A" (%wlf (car a) 126) (%wlf (cadr a) 125)) (> prec 125)))
           ((and (eq h 'diff) (consp (car a)))
            (let ((order (if (cddr a) (caddr a) 1)))
              (if (and (integerp order) (<= order 3))
                  (format nil "~A~A[~{~A~^, ~}]" (%wl-symbol-name (caar a)) (make-string order :initial-element #\') (mapcar (lambda (x) (%wlf x 0)) (cdar a)))
                  (format nil "Derivative[~A][~A][~{~A~^, ~}]" (%wlf order 0) (%wl-symbol-name (caar a)) (mapcar (lambda (x) (%wlf x 0)) (cdar a))))))
           ((and (eq h 'factorial) (or (symbolp (car a)) (integerp (car a)))) (%wl-paren (format nil "~A!" (%wlf (car a) 601)) (> prec 600)))
           (t (format nil "~A[~{~A~^, ~}]" (%wl-head-name h) (mapcar (lambda (x) (%wlf x 0)) a))))))))

(defun wl-format (expr)
  "The expression EXPR of the symbolic layer written as Wolfram text: (wl-format '(+ x (expt y 2))) is \"x + y^2\"."
  (%wlf expr 0))

;;; ---- the Listener ----------------------------------------------------------------------------------------------------------------

(define-command (wl :documentation "Evaluate a Wolfram Language expression with the symbolic layer: :wl Integrate[x^2, x]")
    ((expr string :prompt "Wolfram expression" :default ""))
  (if (string= (string-trim " " expr) "")
      (format t "~&Give an expression, for example  :wl Integrate[x^2, x]   or   :wl Solve[x^2 == 1, x]~%")
      (multiple-value-bind (value printer) (%wl-run expr)
        (cond ((graph-p value) (present value) (terpri))                      ; a plot is shown as a picture, and can be clicked
              (printer (format t "~&~A~%" (funcall printer value)))
              ((eq value 'wl-null) nil)
              (t (format t "~&~A~%" (wl-format value)))))))
