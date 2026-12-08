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

(defvar *wl-operators* '("->" ":>" "/." "//" "&&" "||" "==" "!=" "<=" ">=" ":=" "+" "-" "*" "/" "^" "(" ")" "[" "]" "{" "}" "," ";" "!" "'" "=" "<" ">" "@" "&" "#" "~")
  "The operator and bracket tokens, the longer ones first.")

(defun %wl-error (pos fmt &rest args)
  (error "Wolfram syntax: ~A~@[ (at character ~D)~]" (apply #'format nil fmt args) pos))

(defun %wl-name-start-p (c) (or (alpha-char-p c) (char= c #\$)))
(defun %wl-name-char-p (c) (or (alphanumericp c) (char= c #\$)))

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
             (when (and (not frac) (< i n) (char= (char s i) #\.) (= start i)) (setq i (+ i 1)))
             (setq toks (cons (%make-wlt :num (if frac (coerce (/ int scale) 'double-float) int) start space) toks) space nil)))
          ((%wl-name-start-p c)
           (let ((start i))
             (loop while (and (< i n) (%wl-name-char-p (char s i))) do (setq i (+ i 1)))
             (setq toks (cons (%make-wlt :sym (subseq s start i) start space) toks) space nil)))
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
;;; The tree: (:num v) (:str s) (:sym name) (:list item ...) (:call name arg ...) (:deriv name order arg ...).

(defun %wl-parse (text)
  "The syntax tree of the Wolfram expression TEXT."
  (let* ((toks (%wl-tokenize text)) (pos 0) (end (length text)))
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
               (and tk (or (member (wlt-type tk) '(:num :sym :str)) (op-p tk "(") (op-p tk "{"))))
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
                           (:sym (let ((order 0))
                                   (loop while (op-p (peek) "'") do (take) (setq order (+ order 1)))
                                   (cond ((and (> order 0) (op-p (peek) "[")) (take) (list* :deriv (wlt-value tk) order (args-until "]")))
                                         ((> order 0) (%wl-error (wlt-pos tk) "a derivative mark needs arguments, as in y'[x]"))
                                         (t (list :sym (wlt-value tk))))))
                           (t (let ((v (wlt-value tk)))
                                (cond ((string= v "(") (let ((e (expr 0))) (expect ")") e))
                                      ((string= v "{") (cons :list (args-until "}")))
                                      (t (%wl-error (wlt-pos tk) "unexpected ~A" v))))))))
                   (loop while (op-p (peek) "[")
                         do (take)
                            (unless (eq (car node) :sym) (%wl-error (where (peek)) "only a name can be applied to arguments"))
                            (setq node (list* :call (cadr node) (args-until "]"))))
                   node)))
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
      (let ((tree (expr 0)))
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
        ((string= name "True") t) ((string= name "False") nil)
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

(defun %wl-build (name vals)
  "The Lisp expression for the call NAME[VALS...] of an ordinary function (not a command)."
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
  "Define the Wolfram function NAME as a command: BODY computes from ARGS, the list of its (translated) arguments, and may return
a second value, a function that writes the result as Wolfram text."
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

(defwl "N" (args) (evaluate-expr (car (%wl-need "N" args 1 2))))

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
(defwl "Mean" (args) (%wl-need "Mean" args 1) (distribution-mean (first args)))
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

;;; ---- evaluating a tree ----------------------------------------------------------------------------------------------------------

(defun %wl-node (ast ev)
  "The Lisp value of the syntax tree AST: with EV the commands (Integrate, Solve, ...) are carried out, otherwise they are left as
expressions headed by their names.  A command's second value, a function that prints its result as Wolfram text, is passed on."
  (case (car ast)
    (:num (cadr ast))
    (:str (cadr ast))
    (:sym (%wl-atom (cadr ast)))
    (:list (mapcar (lambda (a) (%wl-node a ev)) (cdr ast)))
    (:deriv (let* ((name (cadr ast)) (order (caddr ast)) (vals (mapcar (lambda (a) (%wl-node a ev)) (cdddr ast))))
              (unless vals (error "Wolfram syntax: y'[x] needs an argument"))
              ;; y'[0] does not name the variable: DSolve and RSolve put theirs in for the placeholder WL-INDEPENDENT
              (let ((var (if (and (car vals) (symbolp (car vals)) (not (numberp (car vals)))) (car vals) 'wl-independent)))
                (if (= order 1) (list 'diff (cons (%wl-symbol name) vals) var) (list 'diff (cons (%wl-symbol name) vals) var order)))))
    (:call (let ((name (cadr ast)) (args (cddr ast)))
             (if (and (string= name "Power") (= (length args) 2) (equal (car args) '(:sym "E")))
                 (list 'exp (%wl-node (cadr args) ev))
                 (let ((vals (mapcar (lambda (a) (%wl-node a ev)) args)) (cmd (and ev (gethash name *wl-commands*))))
                   (if cmd (funcall cmd vals) (%wl-build name vals))))))
    (t (error "Wolfram syntax: cannot read ~S" ast))))

(defun wl-form (text)
  "The Lisp expression for the Wolfram expression TEXT, nothing evaluated (Integrate[x^2, x] is the list (INTEGRATE (EXPT X 2) X))."
  (%wl-node (%wl-parse text) nil))

(defun %wl-run (text)
  "(values result printer) of the Wolfram expression TEXT.  An expression that is not a command (Sin[Pi/6], 2 + 3 x) is evaluated as
Wolfram evaluates it, by SIMPLIFY; one the layer cannot simplify is returned as it was read."
  (let ((tree (%wl-parse text)))
    (multiple-value-bind (value printer) (%wl-node tree t)
      (if (or printer (not (eq (car tree) :call)) (gethash (cadr tree) *wl-commands*) (not (consp value)) (not (symbolp (car value)))
              (eq (car value) '->))
          (values value printer)
          (values (handler-case (simplify value) (error () value)) nil)))))

(defun wl (text)
  "Read the Wolfram expression TEXT, evaluate it with the symbolic layer, and return the result as a Lisp expression:
(wl \"Integrate[x^2, x]\") is (* 1/3 (EXPT X 3)).  See WL-STRING for the result as Wolfram text."
  (values (%wl-run text)))

(defun wl-string (text)
  "Read and evaluate the Wolfram expression TEXT as WL does, and return the result written as Wolfram text."
  (multiple-value-bind (value printer) (%wl-run text)
    (if printer (funcall printer value) (wl-format value))))

;;; ---- writing Wolfram text -------------------------------------------------------------------------------------------------------

(defun %wl-capitalize (name)
  (apply #'%string-concat (mapcar #'string-capitalize (%split-string (substitute #\Space #\- name) #\Space))))

(defvar *wl-extra-heads* '((digamma . "PolyGamma") (polygamma . "PolyGamma") (gamma-p . "GammaP") (gamma-q . "GammaQ") (beta-inc . "BetaInc")
                           (series-data . "SeriesData") (normal . "NormalDistribution") (uniform . "UniformDistribution")
                           (exponential . "ExponentialDistribution") (chi-square . "ChiSquareDistribution") (cauchy . "CauchyDistribution")
                           (poisson . "PoissonDistribution") (binomial . "BinomialDistribution") (bernoulli . "BernoulliDistribution")
                           (geometric . "GeometricDistribution"))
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
    ((symbolp e) (%wl-symbol-name e))
    ((not (consp e)) (princ-to-string e))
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
      (format t "~&~A~%" (wl-string expr))))
