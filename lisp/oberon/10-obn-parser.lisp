;;;; 10-obn-parser.lisp -- the Oberon Tool Kit: a recursive-descent parser.
;;;;
;;;; The parser turns tokens into a tree of lists, (KIND START END . ARGS), where START and END are the byte offsets of
;;;; the construct in the source (the editor's language units).  A source text is a sequence of compilation units:
;;;; modules MODULE M; ... END M. and, in PIO's notation for interfaces, DEFINITION M; ... END M.  Syntax errors are
;;;; collected rather than fatal: after an error the parser skips to the next ";" or END and goes on, so the editor can
;;;; step through every error in a buffer.
;;;;
;;;; Designators are parsed uniformly: a qualified name Texts.WriteInt is (:FIELD (:ID "Texts") "WriteInt"), a call or a
;;;; type guard f(x) is (:CALL f (x)); the compiler tells them apart.  The grammar is that of the Oberon-07 Report, and
;;;; of PIO's appendix where PIO differs (CASE with an ELSE part, procedure types with named parameters, and
;;;; declarations in any order, which Oberon-07 would require to be constants, types, variables, procedures).

(in-package :cl)

(defstruct (oparser (:conc-name op-) (:constructor %make-oparser) (:copier nil))
  toks (pos 0) (errors nil) source file)

(defvar *op* nil "The parser in use.")

(defun %op-cur () (svref (op-toks *op*) (op-pos *op*)))
(defun %op-ahead (k) (let ((v (op-toks *op*))) (svref v (min (+ (op-pos *op*) k) (- (length v) 1)))))
(defun %op-prev-end ()
  (let ((p (op-pos *op*))) (if (> p 0) (otk-end (svref (op-toks *op*) (- p 1))) 0)))
(defun %op-advance () (let ((tk (%op-cur))) (unless (eq (otk-kind tk) :eof) (setf (op-pos *op*) (+ 1 (op-pos *op*)))) tk))

(defun %op-is (kind &optional value)
  (let ((tk (%op-cur))) (and (eq (otk-kind tk) kind) (or (null value) (eq (otk-value tk) value)))))
(defun %op-kw (word) (%op-is :kw word))
(defun %op-sym (s) (%op-is :sym s))

(defun %op-describe (tk)
  (case (otk-kind tk)
    (:eof "end of text")
    (:kw (symbol-name (otk-value tk)))
    (:id (format nil "identifier ~A" (otk-text tk)))
    (:template (format nil "template item ~A" (otk-text tk)))
    (t (format nil "~S" (otk-text tk)))))

(defun %op-error-at (tk fmt &rest args)
  (error 'oberon-syntax-error :message (apply #'format nil fmt args) :start (otk-start tk) :end (max (otk-end tk) (+ 1 (otk-start tk)))
                              :line (otk-line tk) :col (otk-col tk) :file (otk-file tk)))
(defun %op-error (fmt &rest args) (apply #'%op-error-at (%op-cur) fmt args))

(defparameter *op-sym-names*
  '((:assign . ":=") (:colon . ":") (:semi . ";") (:comma . ",") (:dot . ".") (:dotdot . "..") (:lparen . "(")
    (:rparen . ")") (:lbrack . "[") (:rbrack . "]") (:lbrace . "{") (:rbrace . "}") (:caret . "^") (:eq . "=") (:bar . "|")))

(defun %op-expect-sym (s)
  (if (%op-sym s) (%op-advance)
      (%op-error "~S expected, not ~A" (or (cdr (assoc s *op-sym-names*)) s) (%op-describe (%op-cur)))))
(defun %op-expect-kw (w)
  (if (%op-kw w) (%op-advance) (%op-error "~A expected, not ~A" (symbol-name w) (%op-describe (%op-cur)))))
(defun %op-ident ()
  (if (%op-is :id) (otk-value (%op-advance)) (%op-error "Identifier expected, not ~A" (%op-describe (%op-cur)))))

(defun %op-node (kind start &rest args) (list* kind start (%op-prev-end) args))
(defun onode-kind (n) (car n))
(defun onode-start (n) (cadr n))
(defun onode-end (n) (caddr n))
(defun onode-args (n) (cdddr n))

(defun %op-note-error (c)
  (setf (op-errors *op*) (cons c (op-errors *op*)))
  (when (> (length (op-errors *op*)) 100) (error c)))

(defun %op-skip-to (stops)
  "Skip tokens up to one whose value is in STOPS (keywords or :SEMI), not consuming it; END and the like inside
nested structures are passed over."
  (let ((depth 0))
    (loop
      (let ((tk (%op-cur)))
        (when (eq (otk-kind tk) :eof) (return))
        (when (and (= depth 0) (member (otk-value tk) stops) (member (otk-kind tk) '(:kw :sym))) (return))
        (cond ((and (eq (otk-kind tk) :kw) (member (otk-value tk) '(:if :while :for :case :record))) (setq depth (+ depth 1)))
              ((and (eq (otk-kind tk) :kw) (eq (otk-value tk) :end) (> depth 0)) (setq depth (- depth 1))))
        (%op-advance)))))

(defmacro %op-recovering ((&rest stops) &body body)
  "Run BODY; after a syntax error, note it and skip to one of STOPS (then past a ;)."
  `(handler-case (progn ,@body)
     (oberon-syntax-error (c)
       (%op-note-error c)
       (%op-skip-to ',(cons :semi stops))
       (when (%op-sym :semi) (%op-advance)))))

;;; ---- compilation units ---------------------------------------------------------------------------------

(defun oberon-parse (source &key file)
  "Parse the Oberon SOURCE: (values units errors), UNITS a list of :MODULE and :DEFINITION nodes, ERRORS a list of
OBERON-SYNTAX-ERROR conditions in source order."
  (let ((toks (handler-case (oberon-tokenize source :file file)
                (oberon-syntax-error (c) (return-from oberon-parse (values nil (list c)))))))
    (let ((*op* (%make-oparser :toks (coerce toks 'vector) :source source :file file)) (units nil))
      (loop
        (when (%op-is :eof) (return))
        (let ((before (op-pos *op*)))
          (handler-case (push (%op-compilation-unit) units)
            (oberon-syntax-error (c)
              (%op-note-error c)
              (loop (when (or (%op-is :eof) (%op-kw :module) (%op-kw :definition)) (return)) (%op-advance))))
          (when (= before (op-pos *op*)) (%op-advance))))
      (values (nreverse units) (sort (copy-list (op-errors *op*)) #'< :key (lambda (c) (or (oberon-error-start c) 0)))))))

(defun %op-compilation-unit ()
  (let ((start (otk-start (%op-cur))))
    (cond ((%op-kw :module) (%op-advance) (%op-module start))
          ((%op-kw :definition) (%op-advance) (%op-definition start))
          (t (%op-error "MODULE or DEFINITION expected, not ~A" (%op-describe (%op-cur)))))))

(defun %op-final-dot ()
  (if (%op-sym :dot) (%op-advance) (%op-error "\".\" expected at the end, not ~A" (%op-describe (%op-cur)))))

(defun %op-imports ()
  "IMPORT import {, import} ; where import = ident [:= ident]: a list of (alias name start)."
  (let ((acc nil))
    (when (%op-kw :import)
      (%op-advance)
      (loop
        (let* ((s (otk-start (%op-cur))) (a (%op-ident)) (m a))
          (when (%op-sym :assign) (%op-advance) (setq m (%op-ident)))
          (push (list a m s) acc))
        (if (%op-sym :comma) (%op-advance) (return)))
      (%op-expect-sym :semi))
    (nreverse acc)))

(defun %op-end-name (name)
  (%op-expect-kw :end)
  (let ((tk (%op-cur)))
    (if (%op-is :id)
        (progn (%op-advance)
               (unless (string= (otk-value tk) name)
                 (%op-error-at tk "The name ~A after END does not match ~A" (otk-value tk) name)))
        (%op-error "The name ~A expected after END, not ~A" name (%op-describe tk)))))

(defun %op-module (start)
  (let ((name (%op-ident)))
    (%op-expect-sym :semi)
    (let* ((imports (%op-imports)) (decls (%op-declarations nil)) (body nil) (has-body nil))
      (when (%op-kw :begin) (%op-advance) (setq has-body t body (%op-statement-sequence)))
      (%op-end-name name)
      (%op-final-dot)
      (%op-node :module start name imports decls body has-body))))

(defun %op-definition (start)
  (let ((name (%op-ident)))
    (%op-expect-sym :semi)
    (let* ((imports (%op-imports)) (decls (%op-declarations t)))
      (%op-end-name name)
      (%op-final-dot)
      (%op-node :definition start name imports decls))))

;;; ---- declarations -----------------------------------------------------------------------------------------

(defun %op-identdef ()
  "ident [*] : (values name exported-p)."
  (let ((name (%op-ident)) (exp nil))
    (cond ((%op-sym :star) (%op-advance) (setq exp t))
          ((%op-sym :minus) (%op-advance) (setq exp :read-only)))
    (values name exp)))

(defun %op-identdef-list ()
  (let ((acc nil))
    (loop (multiple-value-bind (n e) (%op-identdef) (push (cons n e) acc))
          (if (%op-sym :comma) (%op-advance) (return)))
    (nreverse acc)))

(defun %op-declarations (definition-p)
  "A list of declaration nodes in source order: (:CONST ...), (:TYPE ...), (:VAR ...), (:PROC ...)."
  (let ((acc nil))
    (loop
      (let ((tk (%op-cur)))
        (cond
          ((%op-kw :const) (%op-advance)
           (loop (unless (%op-is :id) (return))
                 (%op-recovering (:semi)
                   (let ((s (otk-start (%op-cur))))
                     (multiple-value-bind (name exp) (%op-identdef)
                       (%op-expect-sym :eq)
                       (let ((e (%op-expression))) (push (%op-node :const s name exp e) acc))))
                   (%op-expect-sym :semi))))
          ((%op-kw :type) (%op-advance)
           (loop (unless (%op-is :id) (return))
                 (%op-recovering (:semi)
                   (let ((s (otk-start (%op-cur))))
                     (multiple-value-bind (name exp) (%op-identdef)
                       (if (and definition-p (not (%op-sym :eq)))
                           (push (%op-node :type s name exp nil) acc)        ; TYPE T;  an opaque type of a DEFINITION
                           (progn (%op-expect-sym :eq)
                                  (let ((ty (%op-type))) (push (%op-node :type s name exp ty) acc))))))
                   (%op-expect-sym :semi))))
          ((%op-kw :var) (%op-advance)
           (loop (unless (%op-is :id) (return))
                 (%op-recovering (:semi)
                   (let ((s (otk-start (%op-cur))) (names (%op-identdef-list)))
                     (%op-expect-sym :colon)
                     (let ((ty (%op-type))) (push (%op-node :var s names ty) acc)))
                   (%op-expect-sym :semi))))
          ((%op-kw :procedure)
           (%op-recovering (:end)
             (push (%op-procedure definition-p) acc)))
          ((eq (otk-kind tk) :template) (%op-advance) (when (%op-sym :semi) (%op-advance)))
          (t (return)))))
    (nreverse acc)))

(defun %op-qualident ()
  "[ident .] ident as a list (module name)."
  (let ((a (%op-ident)))
    (if (and (%op-sym :dot) (eq (otk-kind (%op-ahead 1)) :id))
        (progn (%op-advance) (list a (%op-ident)))
        (list nil a))))

(defun %op-type ()
  (let ((start (otk-start (%op-cur))))
    (cond
      ((%op-is :id) (%op-node :named start (%op-qualident)))
      ((%op-kw :array)
       (%op-advance)
       (let ((lens (list (%op-expression))))
         (loop (unless (%op-sym :comma) (return)) (%op-advance) (push (%op-expression) lens))
         (%op-expect-kw :of)
         (let ((elem (%op-type))) (%op-node :array start (nreverse lens) elem))))
      ((%op-kw :record)
       (%op-advance)
       (let ((base nil) (fields nil))
         (when (%op-sym :lparen)
           (%op-advance) (setq base (%op-qualident)) (%op-expect-sym :rparen))
         (loop
           (cond ((%op-is :id)
                  (%op-recovering (:end)
                    (let ((s (otk-start (%op-cur))) (names (%op-identdef-list)))
                      (%op-expect-sym :colon)
                      (let ((ty (%op-type))) (push (%op-node :field s names ty) fields)))))
                 (t nil))
           (if (%op-sym :semi) (%op-advance) (return)))
         (%op-expect-kw :end)
         (%op-node :record start base (nreverse fields))))
      ((%op-kw :pointer)
       (%op-advance) (%op-expect-kw :to)
       (let ((target (%op-type))) (%op-node :pointer start target)))
      ((%op-kw :procedure)
       (%op-advance)
       (multiple-value-bind (params result) (if (%op-sym :lparen) (%op-formal-parameters) (values nil nil))
         (%op-node :proctype start params result)))
      ((eq (otk-kind (%op-cur)) :template) (let ((tk (%op-advance))) (%op-node :template start (otk-text tk))))
      (t (%op-error "Type expected, not ~A" (%op-describe (%op-cur)))))))

(defun %op-formal-parameters ()
  "( [FPSection {; FPSection}] ) [: qualident] : (values sections result-qualident).  A section is
(:FP start end var-p names formal-type), a formal type (:FTYPE start end open-count qualident)."
  (%op-expect-sym :lparen)
  (let ((sections nil) (result nil))
    (unless (%op-sym :rparen)
      (loop
        (let ((s (otk-start (%op-cur))) (varp nil) (names nil))
          (when (%op-kw :var) (%op-advance) (setq varp t))
          (push (%op-ident) names)
          (loop (unless (%op-sym :comma) (return)) (%op-advance) (push (%op-ident) names))
          (%op-expect-sym :colon)
          (let ((ts (otk-start (%op-cur))) (open 0))
            (loop (unless (%op-kw :array) (return)) (%op-advance) (%op-expect-kw :of) (setq open (+ open 1)))
            (let ((q (%op-qualident)))
              (push (%op-node :fp s varp (nreverse names) (%op-node :ftype ts open q)) sections))))
        (if (%op-sym :semi) (%op-advance) (return))))
    (%op-expect-sym :rparen)
    (when (%op-sym :colon) (%op-advance) (setq result (%op-qualident)))
    (values (nreverse sections) result)))

(defun %op-procedure (headers-only)
  "PROCEDURE identdef [FormalParameters] ; body ident ;  (a heading only in a DEFINITION)"
  (let ((start (otk-start (%op-cur))))
    (%op-advance)
    (multiple-value-bind (name exp) (%op-identdef)
      (multiple-value-bind (params result) (if (%op-sym :lparen) (%op-formal-parameters) (values nil nil))
        (if headers-only
            (progn (%op-expect-sym :semi) (%op-node :proc start name exp params result nil nil nil nil))
            (progn
              (%op-expect-sym :semi)
              (let ((decls (%op-declarations nil)) (body nil) (ret nil))
                (when (%op-kw :begin) (%op-advance) (setq body (%op-statement-sequence)))
                (when (%op-kw :return) (%op-advance) (setq ret (%op-expression)))
                (%op-end-name name)
                (%op-expect-sym :semi)
                (%op-node :proc start name exp params result decls body ret t))))))))

;;; ---- statements --------------------------------------------------------------------------------------------

(defparameter *op-statement-stops* '(:end :else :elsif :until :bar :semi :return))

(defun %op-statement-sequence ()
  (let ((acc nil))
    (loop
      (let ((ok nil))
        (%op-recovering (:end :else :elsif :until :bar :return)
          (let ((st (%op-statement))) (when st (push st acc)))
          (setq ok t))
        (cond ((not ok)
               ;; recovered from an error: go on unless the sequence has ended
               (when (or (%op-is :eof) (member (otk-value (%op-cur)) '(:end :else :elsif :until :bar :return))) (return)))
              ((%op-sym :semi) (%op-advance))
              (t (return)))))
    (nreverse acc)))

(defun %op-statement ()
  "One statement (NIL for the empty statement)."
  (let ((start (otk-start (%op-cur))) (tk (%op-cur)))
    (cond
      ((eq (otk-kind tk) :template) (%op-advance) (%op-node :template start (otk-text tk)))
      ((%op-kw :if) (%op-advance) (%op-if start))
      ((%op-kw :while) (%op-advance) (%op-while start))
      ((%op-kw :repeat) (%op-advance)
       (let ((body (%op-statement-sequence)))
         (%op-expect-kw :until)
         (let ((c (%op-expression))) (%op-node :repeat start body c))))
      ((%op-kw :for) (%op-advance) (%op-for start))
      ((%op-kw :case) (%op-advance) (%op-case start))
      ((%op-is :id)
       (let ((d (%op-designator)))
         (cond ((%op-sym :assign) (%op-advance)
                (let ((e (%op-expression))) (%op-node :assign start d e)))
               (t (if (eq (onode-kind d) :call)
                      (%op-node :pcall start (car (onode-args d)) (cadr (onode-args d)) t)
                      (%op-node :pcall start d nil nil))))))
      ((member (otk-value tk) *op-statement-stops*) nil)
      ((eq (otk-kind tk) :eof) nil)
      (t (%op-error "Statement expected, not ~A" (%op-describe tk))))))

(defun %op-if (start)
  (let ((clauses nil) (else nil))
    (let ((c (%op-expression))) (%op-expect-kw :then) (push (cons c (%op-statement-sequence)) clauses))
    (loop (unless (%op-kw :elsif) (return))
          (%op-advance)
          (let ((c (%op-expression))) (%op-expect-kw :then) (push (cons c (%op-statement-sequence)) clauses)))
    (when (%op-kw :else) (%op-advance) (setq else (or (%op-statement-sequence) (list nil))))
    (%op-expect-kw :end)
    (%op-node :if start (nreverse clauses) else)))

(defun %op-while (start)
  (let ((clauses nil))
    (let ((c (%op-expression))) (%op-expect-kw :do) (push (cons c (%op-statement-sequence)) clauses))
    (loop (unless (%op-kw :elsif) (return))
          (%op-advance)
          (let ((c (%op-expression))) (%op-expect-kw :do) (push (cons c (%op-statement-sequence)) clauses)))
    (%op-expect-kw :end)
    (%op-node :while start (nreverse clauses))))

(defun %op-for (start)
  (let ((var (otk-start (%op-cur))) (name (%op-ident)))
    (declare (ignorable var))
    (%op-expect-sym :assign)
    (let ((from (%op-expression)))
      (%op-expect-kw :to)
      (let ((to (%op-expression)) (by nil))
        (when (%op-kw :by) (%op-advance) (setq by (%op-expression)))
        (%op-expect-kw :do)
        (let ((body (%op-statement-sequence)))
          (%op-expect-kw :end)
          (%op-node :for start name from to by body))))))

(defun %op-case (start)
  (let ((expr (%op-expression)) (cases nil) (else nil))
    (%op-expect-kw :of)
    (loop
      (cond ((or (%op-kw :end) (%op-kw :else)) (return))
            ((%op-sym :bar) nil)
            (t (let ((s (otk-start (%op-cur))) (labels nil))
                 (loop
                   (let ((lo (%op-expression)))
                     (if (%op-sym :dotdot)
                         (progn (%op-advance) (push (list lo (%op-expression)) labels))
                         (push (list lo) labels)))
                   (if (%op-sym :comma) (%op-advance) (return)))
                 (%op-expect-sym :colon)
                 (push (%op-node :case-arm s (nreverse labels) (%op-statement-sequence)) cases))))
      (if (%op-sym :bar) (%op-advance) (return)))
    (when (%op-kw :else) (%op-advance) (setq else (or (%op-statement-sequence) (list nil))))
    (%op-expect-kw :end)
    (%op-node :case start expr (nreverse cases) else)))

;;; ---- expressions -------------------------------------------------------------------------------------------

(defun %op-expression ()
  (let ((start (otk-start (%op-cur))) (l (%op-simple-expression)))
    (let ((op (cond ((%op-sym :eq) '=) ((%op-sym :ne) '/=) ((%op-sym :lt) '<) ((%op-sym :le) '<=) ((%op-sym :gt) '>)
                    ((%op-sym :ge) '>=) ((%op-kw :in) 'in) ((%op-kw :is) 'is) (t nil))))
      (if op
          (progn (%op-advance) (let ((r (%op-simple-expression))) (%op-node :binop start op l r)))
          l))))

(defun %op-simple-expression ()
  (let* ((start (otk-start (%op-cur))) (sign (cond ((%op-sym :plus) (%op-advance) :pos) ((%op-sym :minus) (%op-advance) :neg)))
         (l (%op-term)))
    (when sign (setq l (%op-node :unop start sign l)))
    (loop
      (let ((op (cond ((%op-sym :plus) '+) ((%op-sym :minus) '-) ((%op-kw :or) 'or) (t nil))))
        (unless op (return))
        (%op-advance)
        (let ((r (%op-term))) (setq l (%op-node :binop start op l r)))))
    l))

(defun %op-term ()
  (let ((start (otk-start (%op-cur))) (l (%op-factor)))
    (loop
      (let ((op (cond ((%op-sym :star) '*) ((%op-sym :slash) '/) ((%op-kw :div) 'div) ((%op-kw :mod) 'mod) ((%op-sym :amp) 'and) (t nil))))
        (unless op (return))
        (%op-advance)
        (let ((r (%op-factor))) (setq l (%op-node :binop start op l r)))))
    l))

(defun %op-factor ()
  (let* ((start (otk-start (%op-cur))) (tk (%op-cur)))
    (case (otk-kind tk)
      (:int (%op-advance) (%op-node :int start (otk-value tk)))
      (:real (%op-advance) (%op-node :real start (otk-value tk)))
      (:char (%op-advance) (%op-node :char start (otk-value tk)))
      (:str (%op-advance) (%op-node :str start (otk-value tk)))
      (:template (%op-advance) (%op-node :template start (otk-text tk)))
      (:id (%op-designator))
      (:kw (case (otk-value tk)
             (:nil (%op-advance) (%op-node :nil start))
             (:true (%op-advance) (%op-node :true start))
             (:false (%op-advance) (%op-node :false start))
             (t (%op-error "Expression expected, not ~A" (%op-describe tk)))))
      (:sym (case (otk-value tk)
              (:lparen (%op-advance) (let ((e (%op-expression))) (%op-expect-sym :rparen) (%op-node :paren start e)))
              (:tilde (%op-advance) (let ((f (%op-factor))) (%op-node :unop start :not f)))
              (:lbrace (%op-advance) (%op-set start))
              (t (%op-error "Expression expected, not ~A" (%op-describe tk)))))
      (t (%op-error "Expression expected, not ~A" (%op-describe tk))))))

(defun %op-set (start)
  (let ((elems nil))
    (unless (%op-sym :rbrace)
      (loop
        (let* ((s (otk-start (%op-cur))) (lo (%op-expression)))
          (if (%op-sym :dotdot)
              (progn (%op-advance) (let ((hi (%op-expression))) (push (%op-node :range s lo hi) elems)))
              (push lo elems)))
        (if (%op-sym :comma) (%op-advance) (return))))
    (%op-expect-sym :rbrace)
    (%op-node :set start (nreverse elems))))

(defun %op-designator ()
  "ident {. ident | [ expressions ] | ^ | ( arguments )}"
  (let* ((start (otk-start (%op-cur))) (d (%op-node :id start (%op-ident))))
    (loop
      (cond
        ((%op-sym :dot) (%op-advance) (let ((f (%op-ident))) (setq d (%op-node :field start d f))))
        ((%op-sym :lbrack) (%op-advance)
         (let ((ix (list (%op-expression))))
           (loop (unless (%op-sym :comma) (return)) (%op-advance) (push (%op-expression) ix))
           (%op-expect-sym :rbrack)
           (setq d (%op-node :index start d (nreverse ix)))))
        ((%op-sym :caret) (%op-advance) (setq d (%op-node :deref start d)))
        ((%op-sym :lparen) (%op-advance)
         (let ((args nil))
           (unless (%op-sym :rparen)
             (loop (push (%op-expression) args) (if (%op-sym :comma) (%op-advance) (return))))
           (%op-expect-sym :rparen)
           (setq d (%op-node :call start d (nreverse args)))))
        (t (return))))
    d))
