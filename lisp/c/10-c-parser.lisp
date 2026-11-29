;;;; 10-c-parser.lisp -- the C Tool Kit: a recursive-descent parser.
;;;;
;;;; The parser turns the preprocessed tokens into a tree of lists, (KIND START END . ARGS), START and END being the
;;;; byte offsets of the construct in the main source (the editor's language units).  A translation unit is a list
;;;; of external declarations: function definitions (:FUNCTION), declarations (:DECL) and #pragma lines (:PRAGMA).
;;;; The parser tracks typedef names by scope, since "T * x;" declares x when T names a type and multiplies otherwise.
;;;; Syntax errors are collected rather than fatal: after an error the parser skips to the next ";" or "}" and goes on.
;;;;
;;;; Declarators are trees read inside out: (:DNAME s e name), (:DABSTRACT s e), (:DPOINTER s e quals inner),
;;;; (:DARRAY s e size inner) and (:DFUNC s e params variadic inner); "INNER has type <derived from> T".  PARAMS is
;;;; :NONE for "()" (no prototype), (:IDS names) for an old-style identifier list, else a list of :PARAM nodes.

(in-package :cl)

(defstruct (cparser (:conc-name cy-) (:constructor %make-cparser) (:copier nil))
  toks (pos 0) (errors nil) (scopes nil) file)

(defvar *cy* nil "The C parser in use.")

(defstruct (cspecs (:copier nil)) storage quals inline types start end)

(defun %cy-cur () (svref (cy-toks *cy*) (cy-pos *cy*)))
(defun %cy-ahead (k) (let ((v (cy-toks *cy*))) (svref v (min (+ (cy-pos *cy*) k) (- (length v) 1)))))
(defun %cy-prev-end ()
  (let ((p (cy-pos *cy*))) (if (> p 0) (ctok-end (svref (cy-toks *cy*) (- p 1))) 0)))
(defun %cy-advance () (let ((tk (%cy-cur))) (unless (eq (ctok-kind tk) :eof) (setf (cy-pos *cy*) (+ 1 (cy-pos *cy*)))) tk))
(defun %cy-start () (ctok-start (%cy-cur)))

(defun %cy-is (kind &optional value)
  (let ((tk (%cy-cur))) (and (eq (ctok-kind tk) kind) (or (null value) (eql (ctok-value tk) value)))))
(defun %cy-p (p) (%cy-is :punct p))
(defun %cy-kw (k) (%cy-is :kw k))
(defun %cy-tok-p (tk kind value) (and (eq (ctok-kind tk) kind) (eql (ctok-value tk) value)))

(defun %cy-describe (tk)
  (case (ctok-kind tk)
    (:eof "end of text")
    (:kw (format nil "~A" (ctok-text tk)))
    (:id (format nil "identifier ~A" (ctok-text tk)))
    (:str "a string")
    (:pragma "#pragma")
    (t (format nil "\"~A\"" (ctok-text tk)))))

(defun %cy-error-at (tk fmt &rest args)
  (error 'c-syntax-error :message (apply #'format nil fmt args) :start (ctok-start tk)
                         :end (max (ctok-end tk) (+ 1 (ctok-start tk))) :line (ctok-line tk) :col (ctok-col tk) :file (ctok-file tk)))
(defun %cy-error (fmt &rest args) (apply #'%cy-error-at (%cy-cur) fmt args))

(defun %cy-expect (p)
  (if (%cy-p p) (%cy-advance) (%cy-error "\"~A\" expected, not ~A" (%c-punct-text p) (%cy-describe (%cy-cur)))))
(defun %cy-ident ()
  (if (%cy-is :id) (ctok-value (%cy-advance)) (%cy-error "Identifier expected, not ~A" (%cy-describe (%cy-cur)))))

(defun %cy-node (kind start &rest args) (list* kind start (%cy-prev-end) args))
(defun cnode-kind (n) (car n))
(defun cnode-start (n) (cadr n))
(defun cnode-end (n) (caddr n))
(defun cnode-args (n) (cdddr n))

(defun %cy-note-error (c)
  (push c (cy-errors *cy*))
  (when (> (length (cy-errors *cy*)) 100) (error c)))

;;; typedef names, by scope

(defun %cy-push-scope () (push (make-hash-table :test 'equal) (cy-scopes *cy*)))
(defun %cy-pop-scope () (pop (cy-scopes *cy*)))
(defun %cy-declare-name (name kind) (when (and name (cy-scopes *cy*)) (setf (gethash name (car (cy-scopes *cy*))) kind)))
(defun %cy-typedef-name-p (name)
  (dolist (s (cy-scopes *cy*) nil)
    (multiple-value-bind (k found) (gethash name s)
      (when found (return (eq k :typedef))))))

(defun %cy-skip-to (stops)
  "Skip tokens up to one of STOPS (punctuator keywords) outside brackets, not consuming it; a \"}\" that closes the
bracket the skipping started inside stops too."
  (let ((depth 0))
    (loop
      (let ((tk (%cy-cur)))
        (when (eq (ctok-kind tk) :eof) (return))
        (when (eq (ctok-kind tk) :punct)
          (let ((v (ctok-value tk)))
            (when (and (= depth 0) (member v stops)) (return))
            (cond ((member v '(:lbrace :lparen :lbrack)) (setq depth (+ depth 1)))
                  ((member v '(:rbrace :rparen :rbrack))
                   (when (= depth 0) (return))
                   (setq depth (- depth 1))
                   (when (and (= depth 0) (eq v :rbrace) (member :rbrace stops)) (%cy-advance) (return))))))
        (%cy-advance)))))

;;; ---- translation units ---------------------------------------------------------------------------------------

(defun c-parse (source &key file (directory ""))
  "Parse the C SOURCE: (values declarations errors), DECLARATIONS a list of :FUNCTION, :DECL and :PRAGMA nodes and
ERRORS a list of C-SYNTAX-ERROR conditions (preprocessor warnings among them) in source order."
  (multiple-value-bind (toks perrors) (c-tokenize source :file file :directory directory)
    (let ((*cy* (%make-cparser :toks toks :file file)) (decls nil))
      (%cy-push-scope)
      (dolist (e perrors) (push e (cy-errors *cy*)))
      (loop
        (when (%cy-is :eof) (return))
        (let ((before (cy-pos *cy*)))
          (handler-case (let ((d (%cy-external-declaration))) (when d (push d decls)))
            (c-syntax-error (c)
              (%cy-note-error c)
              (%cy-skip-to '(:semi :rbrace))
              (when (%cy-p :semi) (%cy-advance))))
          (when (= before (cy-pos *cy*)) (%cy-advance))))
      (values (nreverse decls)
              (sort (copy-list (cy-errors *cy*)) #'< :key (lambda (c) (or (c-error-start c) 0)))))))

(defun %cy-external-declaration ()
  (let ((start (%cy-start)))
    (cond
      ((%cy-is :pragma)
       (let ((tk (%cy-advance)))
         ;; #pragma clos (from <clos.h>) makes object the type of any object
         (when (equal (car (ctok-value tk)) "clos") (%cy-declare-name "object" :typedef))
         (list :pragma (ctok-start tk) (ctok-end tk) (ctok-value tk))))
      ((%cy-p :semi) (%cy-advance) nil)
      ((%cy-kw :generic) (%cy-generic start))
      ((%cy-kw :method) (%cy-method start))
      (t
       (let ((specs (%cy-declaration-specifiers t)))
         (when (and (null (cspecs-types specs)) (null (cspecs-storage specs)) (null (cspecs-quals specs))
                    (not (and (%cy-is :id) (%cy-tok-p (%cy-ahead 1) :punct :lparen))))
           (%cy-error "Declaration expected, not ~A" (%cy-describe (%cy-cur))))
         (if (%cy-p :semi)
             (progn (%cy-advance) (%cy-node :decl start specs nil))
             (let ((d (%cy-declarator :named)))
               (if (let ((f (%cy-name-derivation d)))
                     (and f (eq (car f) :dfunc) (or (%cy-p :lbrace) (and (consp (cnode-arg f 0)) (eq (car (cnode-arg f 0)) :ids)))))
                   (%cy-function-definition start specs d)
                   (%cy-init-declarators start specs d)))))))))

(defun cnode-arg (n i) (nth i (cnode-args n)))

(defun %cy-name-derivation (d)
  "The derivation (a :DPOINTER, :DARRAY or :DFUNC node) applied directly to the name in the declarator D, or NIL."
  (if (member (car d) '(:dname :dabstract)) nil
      (let ((inner (car (last (cnode-args d)))))
        (if (member (car inner) '(:dname :dabstract)) d (%cy-name-derivation inner)))))

(defun %cy-declarator-name (d)
  (case (car d)
    (:dname (cnode-arg d 0))
    (:dabstract nil)
    (t (%cy-declarator-name (car (last (cnode-args d)))))))

(defun %cy-function-definition (start specs d)
  ;; old-style parameter declarations come between the declarator and the body
  (let ((kr nil) (name (%cy-declarator-name d)))
    (%cy-declare-name name :object)
    (%cy-push-scope)
    (unwind-protect
         (progn
           (loop (when (or (%cy-p :lbrace) (%cy-is :eof)) (return))
                 (let ((s (%cy-start)) (ps (%cy-declaration-specifiers nil)) (ds nil))
                   (when (null (cspecs-types ps)) (%cy-error "\"{\" or a parameter declaration expected, not ~A" (%cy-describe (%cy-cur))))
                   (loop (let ((pd (%cy-declarator :named))) (push pd ds) (%cy-declare-name (%cy-declarator-name pd) :object))
                         (if (%cy-p :comma) (%cy-advance) (return)))
                   (%cy-expect :semi)
                   (push (%cy-node :decl s ps (mapcar (lambda (x) (list x nil)) (nreverse ds))) kr)))
           (%cy-declare-params d)
           (let ((body (%cy-compound)))
             (%cy-node :function start specs d (nreverse kr) body)))
      (%cy-pop-scope))))

(defun %cy-declare-params (d)
  "Declare the parameters of the function declarator D in the current scope (they hide typedef names)."
  (let ((ps (cnode-arg (%cy-name-derivation d) 0)))
    (cond ((eq ps :none) nil)
          ((and (consp ps) (eq (car ps) :ids)) (dolist (n (cdr ps)) (%cy-declare-name n :object)))
          (t (dolist (p ps) (%cy-declare-name (%cy-declarator-name (cnode-arg p 1)) :object))))))

(defun %cy-init-declarators (start specs first)
  "The rest of a declaration whose first declarator FIRST has been read."
  (let ((items nil) (typedefp (eq (cspecs-storage specs) :typedef)) (d first))
    (loop
      (%cy-declare-name (%cy-declarator-name d) (if typedefp :typedef :object))
      (let ((init (when (%cy-p :assign) (%cy-advance) (%cy-initializer))))
        (push (list d init) items))
      (if (%cy-p :comma) (progn (%cy-advance) (setq d (%cy-declarator :named))) (return)))
    (%cy-expect :semi)
    (%cy-node :decl start specs (nreverse items))))

;;; ---- the object extension (<clos.h>) ----------------------------------------------------------------------------
;;;
;;; generic T f(params);                          (:GENERIC s e specs declarator)
;;; method [before|after|around] T f(params) {}  (:METHOD s e qualifier specs declarator kr body)
;;; class C [: S1, S2] { T slot [= init]; ... }  a :CLASS-SPEC type specifier (see %CY-CLASS-SPEC)

(defun %cy-generic (start)
  (%cy-advance)
  (let* ((specs (%cy-declaration-specifiers nil)) (d (progn (when (null (cspecs-types specs)) (%cy-error "The result type of the generic function is missing"))
                                                         (%cy-declarator :named))))
    (%cy-declare-name (%cy-declarator-name d) :object)
    (%cy-expect :semi)
    (%cy-node :generic start specs d)))

(defun %cy-method (start)
  (%cy-advance)
  (let ((qualifier (and (%cy-is :id) (member (ctok-value (%cy-cur)) '("before" "after" "around") :test #'string=)
                        (not (%cy-typedef-name-p (ctok-value (%cy-cur))))
                        (intern (string-upcase (ctok-value (%cy-advance))) "KEYWORD"))))
    (let ((specs (%cy-declaration-specifiers nil)))
      (when (null (cspecs-types specs)) (%cy-error "The result type of the method is missing"))
      (let ((d (%cy-declarator :named)))
        (let ((f (%cy-name-derivation d)))
          (unless (and f (eq (car f) :dfunc) (%cy-p :lbrace))
            (%cy-error "A method needs a parameter list and a body, as a function definition has")))
        (let ((fn (%cy-function-definition start specs d)))
          (list* :method start (cnode-end fn) qualifier (cnode-args fn)))))))

(defun %cy-class-spec ()
  "class TAG [: SUPER, ...] [{ members }]: (:CLASS-SPEC s e tag supers members defined), each member
(:SLOT s e specs declarator initializer).  TAG becomes a type name, as in C++."
  (let ((start (%cy-start)) (supers nil) (members nil) (defined nil))
    (%cy-advance)
    (let ((tag (%cy-ident)))
      (%cy-declare-name tag :typedef)
      (when (%cy-p :colon)
        (%cy-advance)
        (loop (push (%cy-ident) supers) (if (%cy-p :comma) (%cy-advance) (return))))
      (when (%cy-p :lbrace)
        (%cy-advance) (setq defined t)
        (loop
          (when (or (%cy-p :rbrace) (%cy-is :eof)) (return))
          (handler-case
              (let* ((s (%cy-start)) (specs (%cy-declaration-specifiers nil)))
                (when (null (cspecs-types specs)) (%cy-error "Slot declaration expected, not ~A" (%cy-describe (%cy-cur))))
                (loop
                  (let* ((d (%cy-declarator :named)) (init (when (%cy-p :assign) (%cy-advance) (%cy-initializer))))
                    (push (%cy-node :slot s specs d init) members))
                  (if (%cy-p :comma) (%cy-advance) (return)))
                (%cy-expect :semi))
            (c-syntax-error (c) (%cy-note-error c) (%cy-skip-to '(:semi :rbrace)) (when (%cy-p :semi) (%cy-advance)))))
        (%cy-expect :rbrace))
      (when (and supers (not defined)) (%cy-error "The superclasses of ~A are given without its slots ({ })" tag))
      (%cy-node :class-spec start tag (nreverse supers) (nreverse members) defined))))

(defun %cy-make-args (start)
  "After make(: the class and the slot initializers, \".slot = value\": (:MAKE s e typename ((slot . expr) ...))."
  (let ((tn (%cy-type-name)) (inits nil))
    (loop
      (unless (%cy-p :comma) (return))
      (%cy-advance)
      (let ((s (%cy-start)))
        (unless (%cy-p :dot) (%cy-error "make: \".slot = value\" expected, not ~A" (%cy-describe (%cy-cur))))
        (%cy-advance)
        (let ((name (%cy-ident)))
          (%cy-expect :assign)
          (push (list name (%cy-assignment) s) inits))))
    (%cy-expect :rparen)
    (%cy-node :make start tn (nreverse inits))))

(defun %cy-declaration ()
  "A declaration inside a block (its specifiers come first)."
  (let* ((start (%cy-start)) (specs (%cy-declaration-specifiers nil)))
    (if (%cy-p :semi)
        (progn (%cy-advance) (%cy-node :decl start specs nil))
        (%cy-init-declarators start specs (%cy-declarator :named)))))

;;; ---- declaration specifiers ----------------------------------------------------------------------------------

(defparameter *cy-storage-classes* '(:typedef :extern :static :auto :register))
(defparameter *cy-qualifiers* '(:const :volatile :restrict))
(defparameter *cy-type-keywords* '(:void :char :short :int :long :float :double :signed :unsigned :bool))

(defun %cy-starts-declaration-p (&optional (tk (%cy-cur)))
  "True when TK can begin declaration specifiers."
  (case (ctok-kind tk)
    (:kw (member (ctok-value tk) (append *cy-storage-classes* *cy-qualifiers* *cy-type-keywords* '(:struct :union :enum :inline :class))))
    (:id (%cy-typedef-name-p (ctok-value tk)))
    (t nil)))

(defun %cy-starts-type-name-p (&optional (tk (%cy-cur)))
  (case (ctok-kind tk)
    (:kw (member (ctok-value tk) (append *cy-qualifiers* *cy-type-keywords* '(:struct :union :enum :class))))
    (:id (%cy-typedef-name-p (ctok-value tk)))
    (t nil)))

(defun %cy-declaration-specifiers (storage-ok)
  "Storage class, qualifiers and type specifiers, as a CSPECS.  TYPES is a list of type keywords, a :STRUCT-SPEC or
:ENUM-SPEC node, or (:TYPEDEF name)."
  (let ((specs (make-cspecs :start (%cy-start))) (types nil))
    (loop
      (let ((tk (%cy-cur)))
        (cond
          ((and (eq (ctok-kind tk) :kw) (member (ctok-value tk) *cy-storage-classes*))
           (unless storage-ok nil)
           (when (cspecs-storage specs) (%cy-error "More than one storage class"))
           (setf (cspecs-storage specs) (ctok-value tk)) (%cy-advance))
          ((and (eq (ctok-kind tk) :kw) (member (ctok-value tk) *cy-qualifiers*))
           (pushnew (ctok-value tk) (cspecs-quals specs)) (%cy-advance))
          ((%cy-tok-p tk :kw :inline) (setf (cspecs-inline specs) t) (%cy-advance))
          ((and (eq (ctok-kind tk) :kw) (member (ctok-value tk) *cy-type-keywords*))
           (push (ctok-value tk) types) (%cy-advance))
          ((and (eq (ctok-kind tk) :kw) (member (ctok-value tk) '(:struct :union)))
           (push (%cy-struct-spec) types))
          ((%cy-tok-p tk :kw :enum) (push (%cy-enum-spec) types))
          ((%cy-tok-p tk :kw :class) (push (%cy-class-spec) types))
          ((and (eq (ctok-kind tk) :id) (null types) (%cy-typedef-name-p (ctok-value tk))
                ;; "T x" or "T *x": a typedef name; but in "int T;" T is redeclared
                )
           (%cy-advance) (push (list :typedef (ctok-value tk)) types))
          (t (return)))))
    (setf (cspecs-types specs) (nreverse types) (cspecs-end specs) (%cy-prev-end))
    specs))

(defun %cy-struct-spec ()
  (let* ((start (%cy-start)) (kind (ctok-value (%cy-advance))) (tag nil) (members nil) (defined nil))
    (when (%cy-is :id) (setq tag (%cy-ident)))
    (when (%cy-p :lbrace)
      (%cy-advance) (setq defined t)
      (loop
        (when (or (%cy-p :rbrace) (%cy-is :eof)) (return))
        (handler-case
            (let* ((s (%cy-start)) (specs (%cy-declaration-specifiers nil)))
              (when (null (cspecs-types specs)) (%cy-error "Member declaration expected, not ~A" (%cy-describe (%cy-cur))))
              (if (%cy-p :semi)
                  (push (%cy-node :member s specs nil nil) members)  ; an anonymous struct or union member
                  (loop
                    (let ((d (if (%cy-p :colon) (list :dabstract (%cy-start) (%cy-start)) (%cy-declarator :named))) (width nil))
                      (when (%cy-p :colon) (%cy-advance) (setq width (%cy-conditional)))
                      (push (%cy-node :member s specs d width) members))
                    (if (%cy-p :comma) (%cy-advance) (return))))
              (%cy-expect :semi))
          (c-syntax-error (c) (%cy-note-error c) (%cy-skip-to '(:semi :rbrace)) (when (%cy-p :semi) (%cy-advance)))))
      (%cy-expect :rbrace))
    (unless (or tag defined) (%cy-error "~(~A~) needs a tag or a member list" kind))
    (%cy-node :struct-spec start kind tag (nreverse members) defined)))

(defun %cy-enum-spec ()
  (let ((start (%cy-start)) (tag nil) (items nil) (defined nil))
    (%cy-advance)
    (when (%cy-is :id) (setq tag (%cy-ident)))
    (when (%cy-p :lbrace)
      (%cy-advance) (setq defined t)
      (loop
        (when (%cy-p :rbrace) (return))
        (let* ((s (%cy-start)) (name (%cy-ident)) (v (when (%cy-p :assign) (%cy-advance) (%cy-conditional))))
          (%cy-declare-name name :object)
          (push (%cy-node :enumerator s name v) items))
        (if (%cy-p :comma) (%cy-advance) (return)))
      (%cy-expect :rbrace))
    (unless (or tag defined) (%cy-error "enum needs a tag or a list of enumerators"))
    (%cy-node :enum-spec start tag (nreverse items) defined)))

;;; ---- declarators ------------------------------------------------------------------------------------------

(defun %cy-declarator (mode)
  "A declarator; MODE :NAMED (a name is required), :ABSTRACT (no name) or :EITHER (parameters)."
  (let ((start (%cy-start)))
    (if (%cy-p :star)
        (progn
          (%cy-advance)
          (let ((quals nil))
            (loop (cond ((and (%cy-is :kw) (member (ctok-value (%cy-cur)) *cy-qualifiers*)) (push (ctok-value (%cy-advance)) quals))
                        (t (return))))
            (let ((inner (%cy-declarator mode)))
              (%cy-node :dpointer start quals inner))))
        (%cy-direct-declarator mode start))))

(defun %cy-nested-declarator-p (mode)
  "At a \"(\": does it open a parenthesized declarator (rather than a parameter list)?"
  (let ((next (%cy-ahead 1)))
    (case mode
      (:named t)
      (t (or (%cy-tok-p next :punct :star) (%cy-tok-p next :punct :lparen) (%cy-tok-p next :punct :lbrack)
             (and (eq mode :either) (eq (ctok-kind next) :id) (not (%cy-typedef-name-p (ctok-value next)))))))))

(defun %cy-direct-declarator (mode start)
  (let ((d (cond
             ((%cy-is :id)
              (when (eq mode :abstract) (%cy-error "A type name cannot declare ~A" (ctok-value (%cy-cur))))
              (let ((name (%cy-ident))) (%cy-node :dname start name)))
             ((and (%cy-p :lparen) (%cy-nested-declarator-p mode))
              (%cy-advance)
              (let ((inner (%cy-declarator mode))) (%cy-expect :rparen) inner))
             ((eq mode :named) (%cy-error "Identifier expected in the declarator, not ~A" (%cy-describe (%cy-cur))))
             (t (list :dabstract start start)))))
    (loop
      (cond
        ((%cy-p :lbrack)
         (%cy-advance)
         (loop (if (or (and (%cy-is :kw) (member (ctok-value (%cy-cur)) (cons :static *cy-qualifiers*)))) (%cy-advance) (return)))
         (let ((size (if (%cy-p :rbrack) nil (%cy-assignment))))
           (%cy-expect :rbrack)
           (setq d (%cy-node :darray start size d))))
        ((%cy-p :lparen)
         (%cy-advance)
         (multiple-value-bind (params variadic) (%cy-parameters)
           (%cy-expect :rparen)
           (setq d (%cy-node :dfunc start params variadic d))))
        (t (return d))))))

(defun %cy-parameters ()
  "After \"(\": (values params variadic)."
  (cond
    ((%cy-p :rparen) (values :none nil))
    ((and (%cy-kw :void) (%cy-tok-p (%cy-ahead 1) :punct :rparen)) (%cy-advance) (values nil nil))
    ((and (%cy-is :id) (not (%cy-typedef-name-p (ctok-value (%cy-cur))))
          (or (%cy-tok-p (%cy-ahead 1) :punct :comma) (%cy-tok-p (%cy-ahead 1) :punct :rparen)))
     ;; an old-style identifier list
     (let ((ids (list (%cy-ident))))
       (loop (unless (%cy-p :comma) (return)) (%cy-advance) (push (%cy-ident) ids))
       (values (cons :ids (nreverse ids)) nil)))
    (t
     (let ((params nil) (variadic nil))
       (%cy-push-scope)
       (unwind-protect
            (loop
              (when (%cy-p :ellipsis) (%cy-advance) (setq variadic t) (return))
              (let* ((s (%cy-start)) (specs (%cy-declaration-specifiers t)))
                (when (null (cspecs-types specs)) (%cy-error "Parameter declaration expected, not ~A" (%cy-describe (%cy-cur))))
                (let ((d (%cy-declarator :either)))
                  (%cy-declare-name (%cy-declarator-name d) :object)
                  (push (%cy-node :param s specs d) params)))
              (if (%cy-p :comma) (%cy-advance) (return)))
         (%cy-pop-scope))
       (values (nreverse params) variadic)))))

(defun %cy-type-name ()
  "A type name, as in casts and sizeof: (:TYPENAME s e specs declarator)."
  (let* ((start (%cy-start)) (specs (%cy-declaration-specifiers nil)))
    (when (null (cspecs-types specs)) (%cy-error "Type name expected, not ~A" (%cy-describe (%cy-cur))))
    (%cy-node :typename start specs (%cy-declarator :abstract))))

;;; ---- initializers ----------------------------------------------------------------------------------------

(defun %cy-initializer ()
  (if (%cy-p :lbrace)
      (let ((start (%cy-start)) (items nil))
        (%cy-advance)
        (loop
          (when (%cy-p :rbrace) (return))
          (let ((designators nil))
            (loop
              (cond ((%cy-p :dot) (%cy-advance) (push (list :field (%cy-ident)) designators))
                    ((%cy-p :lbrack) (%cy-advance) (push (list :index (%cy-conditional)) designators) (%cy-expect :rbrack))
                    (t (return))))
            (when designators (%cy-expect :assign))
            (push (cons (nreverse designators) (%cy-initializer)) items))
          (if (%cy-p :comma) (%cy-advance) (return)))
        (%cy-expect :rbrace)
        (%cy-node :init-list start (nreverse items)))
      (%cy-assignment)))

;;; ---- statements ----------------------------------------------------------------------------------------------

(defun %cy-compound ()
  (let ((start (%cy-start)) (items nil))
    (%cy-expect :lbrace)
    (%cy-push-scope)
    (unwind-protect
         (loop
           (when (or (%cy-p :rbrace) (%cy-is :eof)) (return))
           (let ((before (cy-pos *cy*)))
             (handler-case (let ((x (%cy-block-item))) (when x (push x items)))
               (c-syntax-error (c)
                 (%cy-note-error c)
                 (%cy-skip-to '(:semi :rbrace))
                 (when (%cy-p :semi) (%cy-advance))))
             (when (= before (cy-pos *cy*)) (%cy-advance))))
      (%cy-pop-scope))
    (%cy-expect :rbrace)
    (%cy-node :compound start (nreverse items))))

(defun %cy-block-item ()
  (if (and (%cy-starts-declaration-p) (not (and (%cy-is :id) (%cy-tok-p (%cy-ahead 1) :punct :colon))))
      (%cy-declaration)
      (%cy-statement)))

(defun %cy-statement ()
  (let* ((tk (%cy-cur)) (start (ctok-start tk)))
    (case (ctok-kind tk)
      (:punct
       (case (ctok-value tk)
         (:lbrace (%cy-compound))
         (:semi (%cy-advance) (%cy-node :empty start))
         (t (%cy-expression-statement start))))
      (:id
       (if (%cy-tok-p (%cy-ahead 1) :punct :colon)
           (let ((name (%cy-ident))) (%cy-advance) (%cy-node :label start name (%cy-statement)))
           (%cy-expression-statement start)))
      (:kw
       (case (ctok-value tk)
         (:if (%cy-advance) (%cy-expect :lparen)
          (let ((c (%cy-expression))) (%cy-expect :rparen)
            (let ((then (%cy-statement)) (else nil))
              (when (%cy-kw :else) (%cy-advance) (setq else (%cy-statement)))
              (%cy-node :if start c then else))))
         (:while (%cy-advance) (%cy-expect :lparen)
          (let ((c (%cy-expression))) (%cy-expect :rparen) (%cy-node :while start c (%cy-statement))))
         (:do (%cy-advance)
          (let ((body (%cy-statement)))
            (unless (%cy-kw :while) (%cy-error "while expected after the body of do, not ~A" (%cy-describe (%cy-cur))))
            (%cy-advance) (%cy-expect :lparen)
            (let ((c (%cy-expression))) (%cy-expect :rparen) (%cy-expect :semi) (%cy-node :do start body c))))
         (:for (%cy-advance) (%cy-expect :lparen)
          (%cy-push-scope)
          (unwind-protect
               (let ((init (cond ((%cy-p :semi) (%cy-advance) nil)
                                 ((%cy-starts-declaration-p) (%cy-declaration))
                                 (t (prog1 (%cy-expression) (%cy-expect :semi)))))
                     (c (if (%cy-p :semi) nil (%cy-expression))))
                 (%cy-expect :semi)
                 (let ((step (if (%cy-p :rparen) nil (%cy-expression))))
                   (%cy-expect :rparen)
                   (%cy-node :for start init c step (%cy-statement))))
            (%cy-pop-scope)))
         (:switch (%cy-advance) (%cy-expect :lparen)
          (let ((e (%cy-expression))) (%cy-expect :rparen) (%cy-node :switch start e (%cy-statement))))
         (:case (%cy-advance)
          (let ((e (%cy-conditional)) (hi nil))
            (when (%cy-p :ellipsis) (%cy-advance) (setq hi (%cy-conditional)))   ; case 1 ... 5: (a GNU extension)
            (%cy-expect :colon)
            (%cy-node :case start e hi (if (%cy-p :rbrace) (list :empty (%cy-start) (%cy-start)) (%cy-statement)))))
         (:default (%cy-advance) (%cy-expect :colon)
          (%cy-node :default start (if (%cy-p :rbrace) (list :empty (%cy-start) (%cy-start)) (%cy-statement))))
         (:break (%cy-advance) (%cy-expect :semi) (%cy-node :break start))
         (:continue (%cy-advance) (%cy-expect :semi) (%cy-node :continue start))
         (:return (%cy-advance)
          (let ((e (if (%cy-p :semi) nil (%cy-expression)))) (%cy-expect :semi) (%cy-node :return start e)))
         (:goto (%cy-advance)
          (let ((name (%cy-ident))) (%cy-expect :semi) (%cy-node :goto start name)))
         (:else (%cy-error "else without if"))
         (t (if (%cy-starts-declaration-p) (%cy-declaration) (%cy-expression-statement start)))))
      (t (%cy-expression-statement start)))))

(defun %cy-expression-statement (start)
  (let ((e (%cy-expression)))
    (if (%cy-p :semi) (%cy-advance) (%cy-error "\";\" expected, not ~A" (%cy-describe (%cy-cur))))
    (%cy-node :expr start e)))

;;; ---- expressions ----------------------------------------------------------------------------------------------

(defun %cy-expression ()
  (let* ((start (%cy-start)) (e (%cy-assignment)))
    (loop (unless (%cy-p :comma) (return e))
          (%cy-advance)
          (setq e (%cy-node :comma start e (%cy-assignment))))))

(defparameter *cy-assign-ops*
  '((:assign . nil) (:mul-assign . :star) (:div-assign . :slash) (:mod-assign . :percent) (:add-assign . :plus)
    (:sub-assign . :minus) (:shl-assign . :shl) (:shr-assign . :shr) (:and-assign . :amp) (:xor-assign . :caret)
    (:or-assign . :bar)))

(defun %cy-assignment ()
  (let* ((start (%cy-start)) (lhs (%cy-conditional)))
    (if (and (%cy-is :punct) (assoc (ctok-value (%cy-cur)) *cy-assign-ops*))
        (let ((op (cdr (assoc (ctok-value (%cy-advance)) *cy-assign-ops*))))
          (%cy-node :assign start op lhs (%cy-assignment)))
        lhs)))

(defun %cy-conditional ()
  (let* ((start (%cy-start)) (c (%cy-binary 0)))
    (if (%cy-p :quest)
        (progn (%cy-advance)
               (let ((a (%cy-expression)))
                 (%cy-expect :colon)
                 (%cy-node :cond start c a (%cy-conditional))))
        c)))

(defun %cy-binary (min)
  (let* ((start (%cy-start)) (l (%cy-cast)))
    (loop
      (let* ((tk (%cy-cur)) (prec (and (eq (ctok-kind tk) :punct) (cdr (assoc (ctok-value tk) *cx-binary-precedence*)))))
        (unless (and prec (> prec min)) (return l))
        (%cy-advance)
        (let ((r (%cy-binary prec)))
          (setq l (%cy-node (case (ctok-value tk) (:andand :and) (:oror :or) (t :binop)) start (ctok-value tk) l r)))))))

(defun %cy-cast ()
  (if (and (%cy-p :lparen) (%cy-starts-type-name-p (%cy-ahead 1)))
      (let ((start (%cy-start)))
        (%cy-advance)
        (let ((tn (%cy-type-name)))
          (%cy-expect :rparen)
          (if (%cy-p :lbrace)
              (let ((init (%cy-initializer))) (%cy-postfix-rest start (%cy-node :compound-literal start tn init)))
              (%cy-node :cast start tn (%cy-cast)))))
      (%cy-unary)))

(defun %cy-unary ()
  (let* ((tk (%cy-cur)) (start (ctok-start tk)))
    (cond
      ((%cy-tok-p tk :punct :inc) (%cy-advance) (%cy-node :preinc start (%cy-unary)))
      ((%cy-tok-p tk :punct :dec) (%cy-advance) (%cy-node :predec start (%cy-unary)))
      ((%cy-tok-p tk :punct :amp) (%cy-advance) (%cy-node :addr start (%cy-cast)))
      ((%cy-tok-p tk :punct :star) (%cy-advance) (%cy-node :deref start (%cy-cast)))
      ((and (eq (ctok-kind tk) :punct) (member (ctok-value tk) '(:plus :minus :tilde :not)))
       (%cy-advance) (%cy-node :unop start (ctok-value tk) (%cy-cast)))
      ((%cy-tok-p tk :kw :sizeof)
       (%cy-advance)
       (if (and (%cy-p :lparen) (%cy-starts-type-name-p (%cy-ahead 1)))
           (progn (%cy-advance)
                  (let ((tn (%cy-type-name)))
                    (%cy-expect :rparen)
                    (if (%cy-p :lbrace)
                        (%cy-node :sizeof-expr start (%cy-postfix-rest start (%cy-node :compound-literal start tn (%cy-initializer))))
                        (%cy-node :sizeof-type start tn))))
           (%cy-node :sizeof-expr start (%cy-unary))))
      (t (%cy-postfix)))))

(defun %cy-postfix ()
  (let ((start (%cy-start)))
    (%cy-postfix-rest start (%cy-primary))))

(defun %cy-postfix-rest (start e)
  (loop
    (cond
      ((%cy-p :lbrack) (%cy-advance)
       (let ((i (%cy-expression))) (%cy-expect :rbrack) (setq e (%cy-node :index start e i))))
      ((and (%cy-p :lparen) (eq (car e) :id) (equal (cnode-arg e 0) "__builtin_clos_make"))
       (%cy-advance) (setq e (%cy-make-args start)))
      ((%cy-p :lparen) (%cy-advance)
       (let ((args nil))
         (unless (%cy-p :rparen)
           ;; a type name as an argument is for the built-ins behind va_arg and offsetof
           (loop (push (if (%cy-starts-type-name-p) (%cy-type-name) (%cy-assignment)) args) (if (%cy-p :comma) (%cy-advance) (return))))
         (%cy-expect :rparen)
         (setq e (%cy-node :call start e (nreverse args)))))
      ((%cy-p :dot) (%cy-advance) (setq e (%cy-node :member start e (%cy-ident))))
      ((%cy-p :arrow) (%cy-advance) (setq e (%cy-node :arrow start e (%cy-ident))))
      ((%cy-p :inc) (%cy-advance) (setq e (%cy-node :postinc start e)))
      ((%cy-p :dec) (%cy-advance) (setq e (%cy-node :postdec start e)))
      (t (return e)))))

(defun %cy-primary ()
  (let* ((tk (%cy-cur)) (start (ctok-start tk)))
    (case (ctok-kind tk)
      (:id (%cy-advance) (%cy-node :id start (ctok-value tk)))
      (:int (%cy-advance) (%cy-node :int start (car (ctok-value tk)) (cdr (ctok-value tk))))
      (:float (%cy-advance) (%cy-node :float start (car (ctok-value tk)) (cdr (ctok-value tk))))
      (:char (%cy-advance) (%cy-node :char start (ctok-value tk)))
      (:str (let ((bytes nil))
              (loop (unless (%cy-is :str) (return)) (setq bytes (append bytes (ctok-value (%cy-advance)))))
              (%cy-node :str start bytes)))
      (:punct (if (%cy-tok-p tk :punct :lparen)
                  (progn (%cy-advance)
                         (let ((e (%cy-expression))) (%cy-expect :rparen) (%cy-node :paren start e)))
                  (%cy-error "Expression expected, not ~A" (%cy-describe tk))))
      (t (%cy-error "Expression expected, not ~A" (%cy-describe tk))))))
