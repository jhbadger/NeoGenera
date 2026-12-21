;;;; 10-analyze.lisp -- pass 1: macroexpansion, scope analysis, AST construction.
;;;;
;;;; AST nodes:
;;;;   (:const v) (:lref cvar) (:gref sym) (:gfun sym)
;;;;   (:lset cvar node) (:gset sym node)
;;;;   (:if test then else) (:progn node...)
;;;;   (:let bindings inits body)   bindings: cvar or symbol (dynamic binding)
;;;;   (:flet cvars clams body) (:labels cvars clams body)
;;;;   (:lambda clam) (:call fn-node arg-node...)
;;;;   (:block cblock body) (:return-from cblock node)
;;;;   (:tagbody ctb item...) item: node or ctag   (:go ctb ctag)
;;;;
;;;; BLOCK/TAGBODY are first analyzed optimistically as local jumps.  If a
;;;; RETURN-FROM or GO is found inside a nested LAMBDA (a closure, or one of the
;;;; thunks generated for CATCH, UNWIND-PROTECT, ...), analysis of that form is
;;;; abandoned and redone using dynamic frames (%BLOCK / a state machine).

(in-package :cl)

(defvar *lam* nil)

;;; A macro's environment is the compiler's lexical environment (an AENV) while code is compiled, or NIL (the global
;;; environment).  MACROEXPAND-1 and MACRO-FUNCTION see the local macros and symbol macros it holds.

(defvar *macroexpand-hook* 'funcall)

(defun %local-macro (name env)
  ;; :GLOBAL when ENV says nothing about NAME, NIL when a local function shadows it, else the local macro function
  (let ((b (and (aenv-p env) (assq name (aenv-funs env)))))
    (cond ((null b) :global) ((eq (cadr b) :macro) (caddr b)) (t nil))))

(defun macro-function (symbol &optional environment)
  "The expansion function of the macro named SYMBOL in ENVIRONMENT (a local MACROLET macro included), or NIL."
  (let ((local (%local-macro symbol environment)))
    (if (eq local :global) (%macro-function symbol) local)))

(defun macroexpand-1 (form &optional env)
  "Expand FORM once if it is a macro form or a symbol macro in ENV; return the expansion and whether it was expanded."
  (cond ((and (symbolp form) form)
         (let ((b (and (aenv-p env) (assq form (aenv-vars env)))))
           (cond ((and b (consp (cdr b)) (eq (cadr b) :symmac)) (values (caddr b) t))
                 ((and (null b) (get form '%symbol-macro)) (values (get form '%symbol-macro) t))
                 (t (values form nil)))))
        ((and (consp form) (symbolp (car form)))
         (let ((mf (macro-function (car form) env)))
           (if mf (values (funcall *macroexpand-hook* mf form env) t) (values form nil))))
        (t (values form nil))))

(defun macroexpand (form &optional env)
  (let ((expanded nil))
    (block nil
      (tagbody top
         (multiple-value-bind (f e) (macroexpand-1 form env)
           (when e (setq form f) (setq expanded t) (go top)))))
    (values form expanded)))

;;; ---- variables -----------------------------------------------------------

(defun note-var-use (var)
  (let ((owner (cvar-lam var)))
    (unless (eq owner *lam*)
      (setf (cvar-captured var) t)
      (let ((l *lam*))
        (block nil
          (tagbody top
             (when (or (null l) (eq l owner)) (return))
             (unless (memq var (clam-free l))
               (setf (clam-free l) (append (clam-free l) (list var))))
             (setq l (clam-parent l))
             (go top)))))))

(defun an-lref (var) (note-var-use var) (list :lref var))

;;; Compiler notes: while *COMPILER-NOTES* is a list (not :OFF), the analyser records the problems it can see without
;;; stopping -- a call of a function that is not defined, a call with a number of arguments the function does not take, a
;;; reference to a variable that has no value and is not special -- as (kind name extra), newest first.  A caller (the editor's Edit Compiler Warnings) binds it around a compilation and
;;; afterwards drops the notes that later definitions have settled, as a compilation unit does.
(defvar *compiler-notes* :off "NIL or a list while the analyser collects (kind name) notes; :OFF (the default) when it does not.")

(defun %compiler-note (kind name &optional extra)
  "Record the note (KIND NAME EXTRA) while notes are being collected; EXTRA, for a call, is the number of arguments."
  (unless (eq *compiler-notes* :off)
    (let ((n (list kind name extra)))
      (unless (member n *compiler-notes* :test #'equal) (setq *compiler-notes* (cons n *compiler-notes*))))))

(defun an-symbol (sym env)
  (let ((b (assq sym (aenv-vars env))))
    (cond (b (if (cvar-p (cdr b)) (an-lref (cdr b)) (an (cadr (cdr b)) env)))
          ((or (null sym) (eq sym t) (keywordp sym)) (list :const sym))
          ((and (%constant-p sym) (boundp sym)) (list :const (symbol-value sym)))
          (t (unless (eq *compiler-notes* :off)
               (unless (or (boundp sym) (%special-p sym) (memq sym (aenv-specials env))) (%compiler-note :undefined-variable sym)))
             (list :gref sym)))))

(defun special-var-p (sym env)
  (or (%special-p sym) (memq sym (aenv-specials env))))

(defun split-declarations (body)
  ;; returns (values specials-declared forms)
  (let ((specials nil))
    (block nil
      (tagbody top
         (when (and (consp body) (consp (car body)) (eq (caar body) 'declare))
           (dolist (d (cdar body))
             (when (and (consp d) (eq (car d) 'special))
               (setq specials (append specials (cdr d)))))
           (setq body (cdr body))
           (go top))))
    (values specials body)))

(defun an-locally (body env)
  "LOCALLY: the body's declarations apply to it -- special ones to the variables it binds, OPTIMIZE / INLINE /
NOTINLINE to the policy."
  (multiple-value-bind (specs forms) (parse-declarations body)
    (let ((env2 env) (specials (decl-specials specs)))
      (when specials
        (setq env2 (copy-aenv env))
        (setf (aenv-specials env2) (append specials (aenv-specials env2))))
      (let ((node (an-body forms env2)) (delta (parse-policy-delta specs)))
        (if delta (list :policy delta node) node)))))

(defun an-body (forms env)
  (let ((nodes (mapcar (lambda (f) (an f env)) forms)))
    (cond ((null nodes) (list :const nil))
          ((null (cdr nodes)) (car nodes))
          (t (cons :progn nodes)))))

;;; ---- main dispatch ---------------------------------------------------------

(defun lookup-fun (name env) (cdr (assq name (aenv-funs env))))

(defun an (form env)
  (cond ((symbolp form) (an-symbol form env))
        ((not (consp form)) (%file-constant form env))
        (t (let ((head (car form)))
             (cond ((and (consp head) (eq (car head) 'lambda))
                    (an (cons 'funcall (cons (list 'function head) (cdr form))) env))
                   ((not (symbolp head)) (error "Illegal function call: ~S" form))
                   (t (let ((local (lookup-fun head env)))
                        (cond ((and local (eq (car local) :macro)) (an (funcall (cadr local) form env) env))
                              (local (list* :call (an-lref (cadr local)) (an-args (cdr form) env)))
                              (t (an-global head form env))))))))))

(defun an-args (args env) (mapcar (lambda (a) (an a env)) args))

;;; ---- literal objects in COMPILE-FILE (CLHS 3.2.4.4) ------------------------------------------------------------
;;; A literal that is or contains a CLOS instance (or a structure with a MAKE-LOAD-FORM method) cannot be written to a
;;; fasl: it is rebuilt when the file is loaded.  Each such object gets a cell, an interned symbol whose value it
;;; becomes; the forms that create it and initialize it (from MAKE-LOAD-FORM) are compiled as top-level forms of their
;;; own, emitted before the form that refers to the object (*MLF-PENDING*).  A LOAD-TIME-VALUE form gets a cell too.

(defvar *compiling-file* nil "True while COMPILE-FILE compiles a file.")
(defvar *mlf-pending* nil "Top-level forms to emit before the one being compiled (newest first).")
(defvar *mlf-cells* nil "The cells of the objects rebuilt by MAKE-LOAD-FORM in the file being compiled (an EQ table).")
(defvar *mlf-counter* 0)
(defvar *mlf-found* nil "The objects needing MAKE-LOAD-FORM met while analysing the current form (newest first).")
(defvar *mlf-state* nil "Object -> :CREATING, :CREATED or :DONE, as its forms are emitted.")
(defvar *mlf-deferred* nil "Object -> initialization code waiting until that object has been dumped.")

(defun %mlf-cell-symbol ()
  (let ((pkg (or (find-package "NG-LOAD-FORMS") (make-package "NG-LOAD-FORMS" :use nil))))
    (intern (format nil "~A/~D" (or *compile-file-name* "") (setq *mlf-counter* (+ *mlf-counter* 1))) pkg)))

(defun %needs-load-form-p (x)
  (and (not (classp x))
       (structp x)
       (or (classp (%struct-type x))                    ; a CLOS instance (its type slot holds its class)
           (%user-load-form-p x))))                     ; a structure whose class has a MAKE-LOAD-FORM method
(defun %user-load-form-p (x)
  (and (fboundp 'make-load-form)
       (> (length (ignore-errors (compute-applicable-methods (symbol-function 'make-load-form) (list x)))) 1)))

(defun %named-class-p (x) (and (classp x) (class-name x) (eq (find-class (class-name x) nil) x)))

(defun %contains-load-form-object-p (x)
  (let ((seen nil))
    (labels ((walk (y)
               (cond ((or (%needs-load-form-p y) (%named-class-p y)) (return-from %contains-load-form-object-p t))
                     ((or (consp y) (simple-vector-p y))
                      (unless (memq y seen)
                        (push y seen)
                        (if (consp y) (progn (walk (car y)) (walk (cdr y))) (dotimes (i (length y)) (walk (svref y i)))))))))
      (walk x)
      nil)))

(defun %mlf-object-cell (x)
  ;; the cell of the object X; the form being compiled needs X dumped before it (%MLF-DUMP)
  (unless (memq x *mlf-found*) (push x *mlf-found*))
  (or (gethash x *mlf-cells*) (setf (gethash x *mlf-cells*) (%mlf-cell-symbol))))

(defun %rebuild-form (x)
  ;; a form that builds X at load time, with each object needing MAKE-LOAD-FORM taken from its cell
  (cond ((%named-class-p x) (list 'find-class (list 'quote (class-name x))))   ; a class is found by name at load time
        ((%needs-load-form-p x) (list 'symbol-value (list 'quote (%mlf-object-cell x))))
        ((and (consp x) (%contains-load-form-object-p x)) (list 'cons (%rebuild-form (car x)) (%rebuild-form (cdr x))))
        ((and (simple-vector-p x) (%contains-load-form-object-p x)) (cons 'vector (map 'list #'%rebuild-form x)))
        ((or (consp x) (and (symbolp x) x (not (eq x t)) (not (keywordp x)))) (list 'quote x))
        (t x)))

(defun %load-time-cell (form)
  (let ((cell (%mlf-cell-symbol)))
    (push (list 'setf (list 'symbol-value (list 'quote cell)) form) *mlf-pending*)
    cell))

(defun %file-constant (value env)
  (if (and *compiling-file* *mlf-cells* (%contains-load-form-object-p value))
      (an (%rebuild-form value) env)
      (list :const value)))

(defun an-global (head form env)
  (case head
    (quote (%file-constant (cadr form) env))
    (function (an-function (cadr form) env))
    (if (list :if (an (cadr form) env) (an (caddr form) env)
              (if (cdddr form) (an (cadddr form) env) (list :const nil))))
    (progn (an-body (cdr form) env))
    (locally (an-locally (cdr form) env))
    (the (let ((ty (parse-type (cadr form))) (node (an (caddr form) env)))
           (if ty (list :the ty node) node)))
    (setq (an-setq (cdr form) env))
    (let (an-let (cadr form) (cddr form) env nil))
    (let* (an-let-star (cadr form) (cddr form) env))
    (flet (an-flet (cadr form) (cddr form) env nil))
    (labels (an-flet (cadr form) (cddr form) env t))
    (macrolet (an-macrolet (cadr form) (cddr form) env))
    (symbol-macrolet
     (let ((env2 (copy-aenv env)))
       (dolist (b (cadr form))
         (setf (aenv-vars env2) (acons (car b) (list :symmac (cadr b)) (aenv-vars env2))))
       (an-body (cddr form) env2)))
    (block (an-block (cadr form) (cddr form) env))
    (return-from (an-return-from (cadr form) (caddr form) (cdddr form) env))
    (tagbody (an-tagbody (cdr form) env))
    (go (an-go (cadr form) env))
    (lambda (an-function form env))
    (catch (an (list '%catch (cadr form) (list* 'lambda nil (cddr form))) env))
    (unwind-protect
     (an (list '%unwind-protect (list 'lambda nil (cadr form)) (list* 'lambda nil (cddr form))) env))
    (multiple-value-call
     (an (list* '%multiple-value-call (cadr form)
                (mapcar (lambda (f) (list 'lambda nil f)) (cddr form)))
         env))
    (multiple-value-prog1
     (let ((g (gensym "MV")))
       (an (list 'let (list (list g (list 'multiple-value-list (cadr form))))
                 (cons 'progn (cddr form))
                 (list 'values-list g))
           env)))
    (progv (an (list '%progv (cadr form) (caddr form) (list* 'lambda nil (cdddr form))) env))
    (eval-when (if (or (memq :execute (cadr form)) (memq :load-toplevel (cadr form)))
                   (an-body (cddr form) env)
                   (list :const nil)))
    (load-time-value (if *compiling-file*                ; in COMPILE-FILE: evaluated when the file is loaded
                         (an (list 'symbol-value (list 'quote (%load-time-cell (cadr form)))) env)
                         (list :const (eval (copy-tree (cadr form))))))
    (declare (list :const nil))
    (funcall (if (cdr form)
                 (list* :call (an (cadr form) env) (an-args (cddr form) env))
                 (error "FUNCALL: too few arguments")))
    (%unsupplied-p (list :call (list :gfun 'eq) (an (cadr form) env) (list :const (%unsupplied))))
    (t (let ((mf (%macro-function head)))
         (cond (mf (an (funcall mf form env) env))
               (t (unless (eq *compiler-notes* :off)
                    (let ((nargs (length (cdr form))))
                      (cond ((not (fboundp head)) (%compiler-note :undefined-function head nargs))
                            ((not (call-arity-ok-p head nargs)) (%compiler-note :wrong-argument-count head nargs)))))
                  (list* :call (list :gfun (%fn-symbol head)) (an-args (cdr form) env))))))))

;;; ---- functions ----------------------------------------------------------------

(defun an-function (spec env)
  (cond ((and (consp spec) (eq (car spec) 'lambda))
         (list :lambda (an-lambda nil (cadr spec) (cddr spec) env)))
        (t (let* ((name (%fn-symbol spec)) (local (lookup-fun name env)))
             (cond ((and local (eq (car local) :var)) (an-lref (cadr local)))
                   (local (error "~S names a local macro, not a function" name))
                   (t (list :gfun name)))))))

(defun lambda-list-parts (ll)
  ;; returns (values required optionals rest keys aux allow-other-keys)
  (let ((mode :req) (req nil) (opt nil) (rest nil) (keys nil) (aux nil) (allow nil))
    (dolist (x ll)
      (cond ((eq x '&optional) (setq mode :opt))
            ((or (eq x '&rest) (eq x '&body)) (setq mode :rest))
            ((eq x '&key) (setq mode :key))
            ((eq x '&aux) (setq mode :aux))
            ((eq x '&allow-other-keys) (setq allow t))
            ((eq mode :req) (setq req (cons x req)))
            ((eq mode :opt) (setq opt (cons x opt)))
            ((eq mode :rest) (setq rest x))
            ((eq mode :key) (setq keys (cons x keys)))
            ((eq mode :aux) (setq aux (cons x aux)))))
    (values (nreverse req) (nreverse opt) rest (nreverse keys) (nreverse aux) allow)))

(defun %check-keys (rest allowed allow-other)
  ;; a true :ALLOW-OTHER-KEYS argument (the leftmost one counts) also allows other keywords
  (unless (or allow-other
              (do ((l rest (cddr l))) ((or (null l) (null (cdr l))) nil)
                (when (eq (car l) :allow-other-keys) (return (cadr l)))))
    (do-list-tails (l rest)
      (let ((k (car l)))
        (unless (or (memq k allowed) (eq k :allow-other-keys) (null (cdr l)))
          (error 'simple-program-error :format-control "Unknown &KEY argument: ~S" :format-arguments (list k)))
        (when (null (cdr l)) (error 'simple-program-error :format-control "Odd number of keyword arguments" :format-arguments nil)))
      (setq l (cdr l)))))

(defun type-decls-for (specs vars)
  "The (TYPE ..) declarations in SPECS for the variables VARS, as a DECLARE form (or NIL)."
  (let ((acc nil))
    (dolist (s specs)
      (when (and (eq (car s) 'type) (memq (caddr s) vars) (parse-type (cadr s))) (setq acc (cons s acc))))
    (if acc (list (cons 'declare (nreverse acc))) nil)))

(defun %constant-default-p (def)
  "Does the default form DEF of a parameter refer to no variable, so that it does not matter which ones are visible?"
  (cond ((null def) t)
        ((symbolp def) (%constant-p def))
        ((consp def) (eq (car def) 'quote))
        (t t)))

(defun expand-lambda-list (ll body &optional specs specials)
  ;; Returns (values params nreq nopt restp wrapped-body).  Optional/keyword/aux
  ;; processing is expressed as source forms around BODY.  SPECS: the body's declarations (normalised); the types
  ;; of optional, keyword and auxiliary variables are applied by binding them again (optional) or declaring them.
  ;; SPECIALS: the variables the body declares special.
  ;;
  ;; Parameters are bound one at a time from left to right: a default form sees the parameters before its own and, for the
  ;; names of its own and later ones, the variables outside.  The function's arguments all arrive at once, so a parameter that
  ;; a default form must not see yet arrives in a fresh variable (a SLOT) and gets its name after that form.  So does a
  ;; special variable, which is bound dynamically in its turn.
  (multiple-value-bind (req opt rest keys aux allow) (lambda-list-parts ll)
    (let* ((hide nil)                              ; true from the first optional whose default is not constant
           (slot (lambda (v)
                   (if (or hide (and (symbolp v) v (not (%constant-p v)) (or (%special-p v) (memq v specials)))) (gensym (symbol-name v)) v)))
           (req-slots (mapcar slot req))
           (opt-slots (mapcar (lambda (o)
                                (unless (or hide (atom o) (%constant-default-p (cadr o))) (setq hide t))
                                (funcall slot (if (consp o) (car o) o)))
                              opt))
           (restsym (if rest (funcall slot rest) (and keys (gensym "REST"))))
           (params (append req-slots opt-slots (if restsym (list restsym) nil)))
           (rebind (lambda (var form inner)        ; INNER with VAR bound to FORM, as a list of forms
                     (list (list* 'let (list (list var form))
                                  (append (if (or (%special-p var) (memq var specials))
                                              (list (list 'declare (list 'special var)))
                                              (type-decls-for specs (list var)))
                                          inner)))))
           (inner body))
      (multiple-value-bind (specials plain) (split-declarations body)
        (declare (ignore plain))
        (when (or aux keys opt)
          (setq inner (list (cons 'let (cons nil body)))))
        ;; aux (innermost)
        (when aux
          (setq inner (list (list* 'let* (mapcar (lambda (a) (if (consp a) (list (car a) (cadr a)) (list a nil))) aux)
                                  (append (type-decls-for specs (mapcar (lambda (a) (if (consp a) (car a) a)) aux))
                                          inner)))))
        ;; keys
        (when keys
          (let ((bindings nil))
            (dolist (k keys)
              (let* ((spec (if (consp k) (car k) k))
                     (var (if (consp spec) (cadr spec) spec))
                     (kw (if (consp spec) (car spec) (intern (symbol-name var) "KEYWORD")))
                     (def (if (consp k) (cadr k) nil))
                     (svar (if (consp k) (caddr k) nil))
                     (probe (gensym "K")))
                (setq bindings (cons (list probe (list '%getf-key restsym (list 'quote kw))) bindings))
                (setq bindings (cons (list var (list 'if (list '%unsupplied-p probe) def probe)) bindings))
                (when svar (setq bindings (cons (list svar (list 'not (list '%unsupplied-p probe))) bindings)))))
            (setq inner (list (list* 'let* (nreverse bindings)
                                     (append (type-decls-for specs (mapcar (lambda (k)
                                                                             (let ((spec (if (consp k) (car k) k)))
                                                                               (if (consp spec) (cadr spec) spec)))
                                                                           keys))
                                             inner)))))
          (setq inner (cons (list '%check-keys restsym
                                  (list 'quote (mapcar (lambda (k)
                                                         (let ((spec (if (consp k) (car k) k)))
                                                           (if (consp spec) (car spec) (intern (symbol-name spec) "KEYWORD"))))
                                                       keys))
                                  allow)
                            inner)))
        (when (and rest (not (eq rest restsym))) (setq inner (funcall rebind rest restsym inner)))
        ;; optionals, outermost-first wrapping order = reverse
        (do ((os (reverse opt) (cdr os)) (slots (reverse opt-slots) (cdr slots))) ((null os))
          (let* ((o (car os)) (var (if (consp o) (car o) o)) (arg (car slots))
                 (def (if (consp o) (cadr o) nil))
                 (svar (if (consp o) (caddr o) nil))
                 (fix (list 'when (list '%unsupplied-p var) (list 'setq var def))))
            (if (eq var arg)
                (progn
                  (when (type-decls-for specs (list var))      ; a typed optional: a fresh, typed binding once defaulted
                    (setq inner (list (list* 'let (list (list var var)) (append (type-decls-for specs (list var)) inner)))))
                  (setq inner
                        (if svar
                            (list (list* 'let (list (list svar (list 'not (list '%unsupplied-p var)))) fix inner))
                            (list (cons 'progn (cons fix inner))))))
                (progn
                  (when svar (setq inner (list (list* 'let (list (list svar (list 'not (list '%unsupplied-p arg)))) inner))))
                  (setq inner (funcall rebind var (list 'if (list '%unsupplied-p arg) def arg) inner))))))
        (do ((vars (reverse req) (cdr vars)) (slots (reverse req-slots) (cdr slots))) ((null vars))
          (unless (eq (car vars) (car slots)) (setq inner (funcall rebind (car vars) (car slots) inner))))
        (when (and specials (null inner)) nil))
      (values params (length req) (length opt) (if restsym t nil) inner))))

(defun %interned-tree-p (x)
  "True when X contains no uninterned symbols (so it can be written to a fasl deterministically)."
  (cond ((null x) t)
        ((consp x) (and (%interned-tree-p (car x)) (%interned-tree-p (cdr x))))
        ((symbolp x) (if (symbol-package x) t nil))
        (t (or (numberp x) (stringp x) (characterp x)))))

(defun an-lambda (name ll body env)
  (let* ((lam (make-clam name *lam*)))
    (multiple-value-bind (specs forms) (parse-declarations body)
     (let ((specials (decl-specials specs)))
      (when specials                       ; keep special declarations visible to the body (as LOCALLY would)
        (setq forms (list (list* 'locally (list 'declare (cons 'special specials)) forms))))
      (setf (clam-policy lam) (parse-policy-delta specs))
    (multiple-value-bind (params nreq nopt restp wrapped) (expand-lambda-list ll forms specs specials)
      (let* ((*lam* lam) (env2 (copy-aenv env)) (cvars nil) (i 0))
        (dolist (p params)
          (let ((v (make-cvar p lam)))
            (when (< i nreq) (setf (cvar-type v) (decl-var-type specs p)))
            (setq i (+ i 1))
            (setq cvars (append cvars (list v)))
            (setf (aenv-vars env2) (acons p v (aenv-vars env2)))))
        (setf (clam-params lam) cvars (clam-nreq lam) nreq (clam-nopt lam) nopt (clam-rest lam) restp)
        (setf (clam-arglist lam) (and (%interned-tree-p ll) ll))
        (setf (clam-body lam) (an-body wrapped env2))
        lam))))))

(defun an-flet (specs body env labels-p)
  (let* ((env2 (copy-aenv env)) (vars nil))
    (dolist (s specs)
      (let ((v (make-cvar (car s) *lam*)))
        (when labels-p (setf (cvar-mutated v) t))
        (setq vars (append vars (list v)))
        (setf (aenv-funs env2) (acons (%fn-symbol (car s)) (list :var v) (aenv-funs env2)))))
    (let ((lams (mapcar (lambda (s)
                          (multiple-value-bind (decls doc forms) (%split-body (cddr s))
                            (declare (ignore doc))
                            (an-lambda (car s) (cadr s)
                                       (append decls
                                               (list (list* 'block (if (consp (car s)) (cadr (car s)) (car s)) forms)))
                                       (if labels-p env2 env))))
                        specs)))
      (list (if labels-p :labels :flet) vars lams (an-locally body env2)))))

(defun an-macrolet (specs body env)
  (let ((env2 (copy-aenv env)))
    (dolist (s specs)
      (let* ((ll (cadr s))
             (env-var (cadr (member '&environment ll)))
             (ll2 (let ((acc nil) (skip nil))
                    (dolist (x ll (nreverse acc))
                      (cond (skip (setq skip nil)) ((eq x '&environment) (setq skip t)) (t (push x acc))))))
             (fn (eval (copy-tree (list 'lambda '(%whole %env)
                                        '(declare (ignorable %env))
                                        (list 'let (if env-var (list (list env-var '%env)) nil)
                                              (multiple-value-bind (decls doc forms) (%split-body (cddr s))
                                                (declare (ignore doc))
                                                (list* 'destructuring-bind ll2 '(cdr %whole)
                                                       (append decls (list (list* 'block (car s) forms)))))))))))
        (setf (aenv-funs env2) (acons (car s) (list :macro fn) (aenv-funs env2)))))
    (an-body body env2)))

;;; ---- binding forms ---------------------------------------------------------------

(defun an-let (bindings body env star-inner)
  (declare (ignore star-inner))
  (multiple-value-bind (specs forms) (parse-declarations body)
    (let ((env2 (copy-aenv env)) (items nil) (inits nil) (specials (decl-specials specs)))
      (setf (aenv-specials env2) (append specials (aenv-specials env2)))
      (dolist (b bindings)
        (let* ((sym (if (consp b) (car b) b))
               (init (if (and (consp b) (cdr b)) (an (cadr b) env) (list :const nil))))
          (setq inits (append inits (list init)))
          (if (special-var-p sym env2)
              (setq items (append items (list sym)))
              (let ((v (make-cvar sym *lam*)))
                (setf (cvar-type v) (decl-var-type specs sym))
                (setq items (append items (list v)))
                (setf (aenv-vars env2) (acons sym v (aenv-vars env2)))))))
      ;; shadowing: later bindings of the same name hide earlier ones (alist order)
      (dolist (s specs)                                             ; (%dotimes counter limit): the counter's type follows the limit's
        (when (eq (car s) '%dotimes)
          (let ((c (cdr (assq (cadr s) (aenv-vars env2)))) (l (cdr (assq (caddr s) (aenv-vars env2)))))
            (when (and (cvar-p c) (cvar-p l)) (setf (cvar-like c) l)))))
      (let ((body-node (an-body forms env2)) (delta (parse-policy-delta specs)))
        (list :let items inits (if delta (list :policy delta body-node) body-node))))))

(defun an-let-star (bindings body env)
  (if (or (null bindings) (null (cdr bindings)))
      (an-let bindings body env nil)
      ;; LET* nests one LET per binding, so each declaration goes to the LET that binds its variable; the free
      ;; ones (OPTIMIZE ...) go to the innermost body
      (multiple-value-bind (specs forms) (parse-declarations body)
        (let* ((b (car bindings)) (var (if (consp b) (car b) b)) (mine nil) (rest nil))
          (dolist (s specs)
            (if (eq (decl-spec-var s) var) (setq mine (cons s mine)) (setq rest (cons s rest))))
          (an-let (list b)
                  (append (if mine (list (cons 'declare (nreverse mine))) nil)
                          (list (list* 'let* (cdr bindings)
                                       (append (if rest (list (cons 'declare (nreverse rest))) nil) forms))))
                  env nil)))))

(defun an-setq (pairs env)
  (cond ((null pairs) (list :const nil))
        ((null (cddr pairs)) (an-setq-1 (car pairs) (cadr pairs) env))
        (t (let ((nodes nil))
             (do-list-tails (p pairs)
               (setq nodes (cons (an-setq-1 (car p) (cadr p) env) nodes))
               (setq p (cdr p)))
             (cons :progn (nreverse nodes))))))

(defun an-setq-1 (sym value env)
  (let ((b (assq sym (aenv-vars env))))
    (cond ((and b (not (cvar-p (cdr b))))
           (an (list 'setf (cadr (cdr b)) value) env))
          (b (let ((var (cdr b)) (node (an value env)))
               (note-var-use var)
               (setf (cvar-mutated var) t)
               (list :lset var node)))
          (t (list :gset sym (an value env))))))

;;; ---- BLOCK / RETURN-FROM -----------------------------------------------------------

(defun an-block (name body env)
  (let* ((blk (make-cblock name *lam*))
         (r (catch blk
              (let ((env2 (copy-aenv env)))
                (setf (aenv-blocks env2) (acons name blk (aenv-blocks env2)))
                (list :ok (list :block blk (an-body body env2)))))))
    (if (and (consp r) (eq (car r) :ok))
        (cadr r)
        (let* ((tok (gensym "BLK")) (env2 (copy-aenv env)))
          (setf (aenv-blocks env2) (acons name (list :token tok) (aenv-blocks env2)))
          (an (list '%block (list 'lambda (list tok) (cons 'progn body))) env2)))))

(defun an-return-from (name value rest env)
  (declare (ignore rest))
  (let ((entry (cdr (assq name (aenv-blocks env)))))
    (cond ((null entry) (error "RETURN-FROM: no block named ~S" name))
          ((cblock-p entry)
           (if (eq (cblock-lam entry) *lam*)
               (list :return-from entry (an value env))
               (throw entry :nonlocal)))
          (t (let ((tok (cadr entry)))
               ;; a non-local exit keeps every value, unless the form can only give one
               (if (or (atom value) (eq (car value) 'quote) (eq (car value) 'function))
                   (an (list '%return-from tok value) env)
                   (an (list '%return-from-mv tok (list 'multiple-value-list value)) env)))))))

;;; ---- TAGBODY / GO --------------------------------------------------------------------

(defun an-tagbody (items env)
  (let* ((tb (make-ctb *lam*))
         (r (catch tb
              (let ((env2 (copy-aenv env)) (tags nil) (nodes nil))
                (dolist (it items)
                  (unless (consp it)
                    (let ((tag (make-ctag it)))
                      (setq tags (cons (cons it tag) tags))
                      (setf (aenv-tags env2) (acons it (cons tb tag) (aenv-tags env2))))))
                (dolist (it items)
                  (if (consp it)
                      (setq nodes (cons (an it env2) nodes))
                      (setq nodes (cons (cdr (assoc it tags)) nodes))))
                (list :ok (cons :tagbody (cons tb (nreverse nodes))))))))
    (if (and (consp r) (eq (car r) :ok))
        (cadr r)
        (tagbody-state-machine items env))))

(defun tagbody-state-machine (items env)
  (let* ((state (gensym "STATE")) (restart (gensym "RESTART")) (done (gensym "DONE")) (run (gensym "RUN"))
         (env2 (copy-aenv env))
         (segments nil) (cur nil) (idx 0))
    (dolist (it items)
      (if (consp it)
          (setq cur (cons it cur))
          (progn
            (setq segments (cons (nreverse cur) segments))
            (setq cur nil)
            (setq idx (+ idx 1))
            (setf (aenv-tags env2) (acons it (list :sm state restart idx) (aenv-tags env2))))))
    (setq segments (nreverse (cons (nreverse cur) segments)))
    (let ((i -1))
      (an (list 'let (list (list state 0))
                (list 'block done
                      (list 'labels
                            (list (list run nil
                                        (cons 'block
                                              (cons restart
                                                    (append (mapcar (lambda (seg)
                                                                      (setq i (+ i 1))
                                                                      (list* 'when (list '<= state i) seg))
                                                                    segments)
                                                            (list (list 'return-from done nil)))))
                                        (list run)))
                            (list run))))
          env2))))

(defun an-go (tag env)
  (let ((entry (cdr (assoc tag (aenv-tags env)))))
    (cond ((null entry) (error "GO: no tag named ~S" tag))
          ((eq (car entry) :sm)
           (let ((state (cadr entry)) (restart (caddr entry)) (idx (cadddr entry)))
             (an (list 'progn (list 'setq state idx) (list 'return-from restart nil)) env)))
          (t (let ((tb (car entry)) (ctag (cdr entry)))
               (if (eq (ctb-lam tb) *lam*)
                   (list :go tb ctag)
                   (throw tb :nonlocal)))))))
