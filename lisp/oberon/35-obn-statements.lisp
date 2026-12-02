;;;; 35-obn-statements.lisp -- the Oberon Tool Kit: statements, procedures, modules, and the translator.

(in-package :cl)

(defvar *oc-omodule* nil "The OMODULE being compiled (its exports table is filled as declarations are processed).")
(defvar *oc-pending-modules* nil "An alist (name . omodule) of the modules translated in the text being compiled.")

(defun %oc-zero-form (ty)
  "A form for the zero value of type TY."
  (case (ot-kind ty)
    ((:integer :byte :char :set) 0)
    (:real 0d0)
    ((:array :record) `(%omake ',(%ot-desc ty)))
    (t nil)))

(defun %oc-line-form (node)
  (if *oberon-debug-info*
      `(setq *oberon-line* ,(+ (* 1000000 *oc-module-number*) (%oc-line-of (onode-start node))))
      nil))

(defun %oc-progn (forms) (cond ((null forms) nil) ((null (cdr forms)) (car forms)) (t `(progn ,@forms))))

(defun %oc-cond-form (node env what)
  (multiple-value-bind (f ty) (%oc-expr node env)
    (unless (eq (ot-kind ty) :boolean) (%oc-error node "The ~A must be a BOOLEAN, not ~A" what (%ot-describe ty)))
    f))

(defun %oc-statements (nodes env)
  "Compile a statement sequence: a list of forms."
  (let ((forms nil))
    (dolist (n nodes)
      (when n
        (%oc-collecting
          (let ((f (%oc-statement n env))) (when f (push f forms))))))
    (nreverse forms)))

(defun %oc-assign-form (node env)
  (destructuring-bind (target expr) (onode-args node)
    (multiple-value-bind (r w ty writable bindings) (%oc-place target env)
      (unless writable
        (if (and (eq (onode-kind target) :field) (eq (onode-kind (car (onode-args target))) :id)
                 (let ((me (%oc-lookup env (car (onode-args (car (onode-args target))))))) (and me (eq (car me) :module))))
            (%oc-error target "The imported variable ~A cannot be assigned" (%oc-designator-name target))
            (%oc-error target "~A is read-only and cannot be assigned" (%oc-designator-name target))))
      (multiple-value-bind (f ety) (%oc-expr expr env)
        (cond
          ((%ot-structured-p ty)
           (cond ((and (%ot-char-array-p ty) (or (member (ot-kind ety) '(:string :char))
                                                 (and (%ot-char-array-p ety) (not (eql (ot-size ety) (ot-size ty))))))
                  ;; a string, or a character array of another length (an open array): copied up to its 0X
                  (let ((sf (cond ((stringp f) f) ((and (eq (ot-kind ety) :char) (integerp f)) (string (code-char f)))
                                  ((eq (ot-kind ety) :char) `(string (code-char ,f))) (t f))))
                    (when (member (ot-kind ety) '(:string :char)) (%oc-coerce f ety ty expr))
                    `(let* ,bindings (%ostr-assign ,r ,sf))))
                 ((and (eq (ot-kind ty) :array) (%ot-same ety ty)) `(let* ,bindings (%ocopy ',(%ot-desc ty) ,r ,f)))
                 ((and (eq (ot-kind ty) :record) (eq (ot-kind ety) :record) (%ot-record-extends ety ty))
                  `(let* ,bindings (%ocopy ',(%ot-desc ty) ,r ,f)))
                 (t (%oc-error expr "Type mismatch: ~A cannot be assigned to ~A" (%ot-describe ety) (%ot-describe ty)))))
          (t `(let* ,bindings ,(funcall w (%oc-coerce f ety ty expr)))))))))

(defun %oc-statement (node env)
  (let ((args (onode-args node)) (line (%oc-line-form node)))
    (flet ((with-line (form) (if (and line form) `(progn ,line ,form) form)))
      (case (onode-kind node)
        (:assign (with-line (%oc-assign-form node env)))
        (:pcall
         (destructuring-bind (callee cargs parens) args
           (declare (ignore parens))
           (multiple-value-bind (form ty) (%oc-call-form callee cargs node env)
             (when ty (%oc-error node "~A is a function procedure: its value must be used" (%oc-designator-name callee)))
             (with-line form))))
        (:if
         (destructuring-bind (clauses else) args
           (with-line
             `(cond ,@(mapcar (lambda (c) (cons (%oc-cond-form (car c) env "condition of IF") (%oc-statements (cdr c) env))) clauses)
                    ,@(when else `((t ,@(%oc-statements else env))))))))
        (:while
         (let ((top (%otemp "W")))
           (with-line
             `(tagbody ,top
                 (cond ,@(mapcar (lambda (c) `(,(%oc-cond-form (car c) env "condition of WHILE") ,@(%oc-statements (cdr c) env) (go ,top)))
                                 (car args)))))))
        (:repeat
         (let ((top (%otemp "R")))
           `(tagbody ,top ,@(%oc-statements (car args) env)
                 ,@(when line (list line))
                 (unless ,(%oc-cond-form (cadr args) env "condition of UNTIL") (go ,top)))))
        (:for (with-line (%oc-for node env)))
        (:case (with-line (%oc-case node env)))
        (:template (%oc-error node "The template item ~A has not been filled in" (car args)))
        (t (%oc-error node "Not a statement"))))))

(defun %oc-for (node env)
  (destructuring-bind (name from to by body) (onode-args node)
    (let ((e (%oc-lookup env name)))
      (unless (and e (eq (car e) :var) (member (cadr e) '(:global :local))) (%oc-error node "~A is not a variable that can be a FOR control variable" name))
      (unless (%ot-intlike-p (cadddr e)) (%oc-error node "The FOR control variable ~A must be an INTEGER" name))
      (let ((var (caddr e)) (step 1) (top (%otemp "F")) (done (%otemp "D")) (end (%otemp "E")))
        (when by
          (multiple-value-bind (v ty) (%oc-const by env)
            (unless (and (%ot-intlike-p ty) (/= v 0)) (%oc-error by "The BY step of FOR must be a non-zero integer constant"))
            (setq step v)))
        (multiple-value-bind (ff fty) (%oc-expr from env)
          (unless (%ot-intlike-p fty) (%oc-error from "The FOR start must be an INTEGER"))
          (multiple-value-bind (tf tty) (%oc-expr to env)
            (unless (%ot-intlike-p tty) (%oc-error to "The FOR limit must be an INTEGER"))
            `(let ((,end ,tf))
               (setq ,var ,ff)
               (tagbody ,top
                  (when (,(if (> step 0) '> '<) ,var ,end) (go ,done))
                  ,@(%oc-statements body env)
                  (setq ,var (+ ,var ,step))
                  (go ,top)
                  ,done))))))))

(defun %oc-case-label-value (node env ty)
  "The constant value of the CASE label NODE for a case expression of type TY."
  (multiple-value-bind (v lt) (%oc-const node env)
    (cond ((and (eq (ot-kind ty) :char) (%oc-char-form v lt)) (%oc-char-form v lt))
          ((and (%ot-intlike-p ty) (%ot-intlike-p lt)) v)
          (t (%oc-error node "The CASE label has type ~A, not ~A" (%ot-describe lt) (%ot-describe ty))))))

(defun %oc-case (node env)
  (destructuring-bind (expr arms else) (onode-args node)
    (multiple-value-bind (ef ety) (%oc-expr expr env)
      (let ((v (%otemp "C")))
        (cond
          ((or (%ot-intlike-p ety) (eq (ot-kind ety) :char))
           `(let ((,v ,ef))
              (cond ,@(mapcar (lambda (arm)
                                (destructuring-bind (labels stmts) (onode-args arm)
                                  `((or ,@(mapcar (lambda (l)
                                                    (if (cdr l)
                                                        `(<= ,(%oc-case-label-value (car l) env ety) ,v ,(%oc-case-label-value (cadr l) env ety))
                                                        `(eql ,v ,(%oc-case-label-value (car l) env ety))))
                                                  labels))
                                    ,@(%oc-statements stmts env))))
                              arms)
                    (t ,@(if else (%oc-statements else env) `((%oerror "No CASE label matches ~A" ,v)))))))
          ((member (ot-kind ety) '(:record :pointer))
           ;; a type case: the labels are extensions of the type of the case expression
           (let ((entity (and (eq (onode-kind expr) :id) (%oc-lookup env (car (onode-args expr))))))
             `(let ((,v ,ef))
                (cond ,@(mapcar (lambda (arm)
                                  (destructuring-bind (labels stmts) (onode-args arm)
                                    (let* ((tys (mapcar (lambda (l)
                                                          (let ((ty (%oc-type-ref (car l) env)))
                                                            (unless ty (%oc-error (car l) "A type name is expected as a CASE label here"))
                                                            (unless (%ot-extends ty ety) (%oc-error (car l) "~A is not an extension of ~A" (%ot-describe ty) (%ot-describe ety)))
                                                            ty))
                                                        labels))
                                           (benv (%make-oenv env :case)))
                                      (when (and entity (eq (car entity) :var) (null (cdr tys)))
                                        (setf (gethash (car (onode-args expr)) (oenv-table benv))
                                              (list* :var (cadr entity) (caddr entity) (car tys) (cddddr entity))))
                                      `((or ,@(mapcar (lambda (ty) `(%ois ,v ,(%oc-td-of ty node))) tys))
                                        ,@(%oc-statements stmts benv)))))
                                arms)
                      (t ,@(if else (%oc-statements else env) `((%oerror "No CASE label matches the type of the case variable"))))))))
          (t (%oc-error expr "The CASE expression must be an INTEGER, a CHAR, or a record or pointer, not ~A" (%ot-describe ety))))))))

;;; ---- declarations ----------------------------------------------------------------------------------------------------

(defun %oc-export (name entity level)
  (when (and (eq level :module) *oc-omodule*)
    (setf (gethash name (omodule-exports *oc-omodule*)) entity)))

(defun %oc-declare-type (d env level)
  (destructuring-bind (name exported tnode) (onode-args d)
    (let ((ty (cond ((null tnode) (%mk-otype :opaque :name name :module *oc-module*))
                    (t (%oc-type tnode env name)))))
      (when (and tnode (not (eq (onode-kind tnode) :named)) (null (ot-name ty)))
        (setf (ot-name ty) name))
      (when (and tnode (not (eq (onode-kind tnode) :named)) (null (ot-module ty)))
        (setf (ot-module ty) *oc-module*))
      (%oc-define env name (list :type ty) d)
      (when (or exported *oc-definition*) (%oc-export name (list :type ty) level)))))

(defun %oc-declarations (decls env level)
  "Process the declarations DECLS in ENV (LEVEL :MODULE or :PROC): (values vars procs), VARS a list of (symbol type) and
PROCS a list of procedure definitions (symbol lambda-list . body)."
  (let ((vars nil) (procs nil))
    (dolist (d decls)
      (unless (eq (onode-kind d) :type)
        (when *oc-pending-pointers* (%oc-collecting (%oc-resolve-pointers))))
      (%oc-collecting
        (ecase (onode-kind d)
          (:const
           (destructuring-bind (name exported expr) (onode-args d)
             (multiple-value-bind (v ty) (%oc-const expr env)
               (let ((entity (list :const v ty)))
                 (%oc-define env name entity d)
                 (when (or exported *oc-definition*) (%oc-export name entity level))))))
          (:type (%oc-declare-type d env level))
          (:var
           (destructuring-bind (names tnode) (onode-args d)
             (let ((ty (%oc-type tnode env)))
               (dolist (n names)
                 (let* ((sym (if (eq level :module) (%osym (%string-concat *oc-module* "." (car n))) (%osym (car n))))
                        (entity (list :var (if (eq level :module) :global :local) sym ty)))
                   (%oc-define env (car n) entity d)
                   (push (list sym ty) vars)
                   (when (or (cdr n) *oc-definition*) (%oc-export (car n) entity level)))))))
          (:proc
           (let ((def (%oc-procedure d env level)))
             (when def (push def procs)))))))
    (when *oc-pending-pointers* (%oc-collecting (%oc-resolve-pointers)))
    (values (nreverse vars) (nreverse procs))))

(defun %oc-param-entity (pname kind ty)
  (let ((sym (%osym pname)))
    (cond ((eq kind :var) (if (%ot-structured-p ty) (list :var :struct sym ty nil) (list :var :ref sym ty)))
          ((%ot-structured-p ty) (list :var :struct sym ty t))
          (t (list :var :local sym ty)))))

(defun %oc-procedure (node env level)
  "Compile the procedure declaration NODE: a definition (symbol lambda-list . body), or NIL for a DEFINITION heading."
  (destructuring-bind (name exported params result decls body ret has-body) (onode-args node)
    (multiple-value-bind (ptypes rty) (%oc-formal-params params result env node)
      (let* ((global (eq level :module))
             (sym (if global (%osym (%string-concat *oc-module* "." name)) (%osym name)))
             (p (make-oproc :name name :params ptypes :result rty :sym sym :kind (if global :global :local)
                            :module *oc-module* :exported exported :node node)))
        (%oc-define env name (list :proc p) node)
        (when (or exported *oc-definition*)
          (%oc-export name (list :proc p) level)
          (when (and global exported (null ptypes) (null rty) *oc-omodule*) (push name (omodule-commands *oc-omodule*))))
        (when (and has-body (not *oc-definition*))
          (let ((benv (%make-oenv env :proc)) (lambda-list nil))
            (dolist (pm ptypes)
              (let ((ent (%oc-param-entity (car pm) (cadr pm) (caddr pm))))
                (when (gethash (car pm) (oenv-table benv)) (%oc-error node "The parameter ~A is declared twice" (car pm)))
                (setf (gethash (car pm) (oenv-table benv)) ent)
                (push (caddr ent) lambda-list)))
            (setq lambda-list (nreverse lambda-list))
            (let ((*oc-proc* p))
              (multiple-value-bind (vars procs) (%oc-declarations decls benv :proc)
                (let* ((stmts (%oc-statements body benv))
                       (retform (cond ((and rty (null ret)) (%oc-error node "The function procedure ~A must end with RETURN" name))
                                      ((and (null rty) ret) (%oc-error ret "The procedure ~A has no result type, so it cannot RETURN a value" name))
                                      (ret (multiple-value-bind (f ty) (%oc-expr ret benv) (list (%oc-coerce f ty rty ret))))
                                      (t (list nil)))))
                  `(,sym ,lambda-list
                         (let ,(mapcar (lambda (v) (list (car v) (%oc-zero-form (cadr v)))) vars)
                           (labels ,procs
                             ,@stmts
                             ,@retform))))))))))))

;;; ---- modules ----------------------------------------------------------------------------------------------------------

(defun %oc-find-module (name node)
  (let ((m (or (cdr (assoc name *oc-pending-modules* :test #'string=)) (oberon-find-module name))))
    (unless m (%oc-error node "The module ~A is not compiled (import it only after compiling it)" name))
    m))

(defun %oc-imports (imports env)
  (let ((mods nil))
    (dolist (imp imports)
      (%oc-collecting
        (destructuring-bind (alias name start) imp
          (let ((node (list :import start (+ start (length alias)))))
            (let ((m (%oc-find-module name node)))
              (%oc-define env alias (list :module m) node)
              (push name mods))))))
    (nreverse mods)))

(defun %oc-compile-module (node)
  "Translate one MODULE or DEFINITION node: (values forms omodule)."
  (destructuring-bind (name imports decls &rest more) (onode-args node)
    (let* ((definition (eq (onode-kind node) :definition))
           (*oc-module* name) (*oc-module-number* (%oberon-module-number name))
           (*oc-definition* definition) (*oc-prelude* nil) (*oc-pending-pointers* nil)
           (om (make-omodule :name name :package (package-name *oc-package*) :file *oc-file* :kind (if definition :definition :module)
                             :loaded definition))
           (*oc-omodule* om)
           (env (%make-oenv (%oc-standard-env) :module))
           (import-names (%oc-imports imports env)))
      (setf (omodule-imports om) import-names)
      (multiple-value-bind (vars procs) (%oc-declarations decls env :module)
        (let* ((body (and (not definition) (car more)))
               (stmts (and body (let ((*oc-proc* nil)) (%oc-statements body env))))
               (var-forms (mapcar (lambda (v) `(defvar ,(car v) ,(%oc-zero-form (cadr v)))) vars))
               (inits (mapcar (lambda (v) `(setq ,(car v) ,(%oc-zero-form (cadr v)))) vars)))
          (setf (omodule-var-syms om) (mapcar #'car vars))
          (values
           `(,@(reverse *oc-prelude*)
             ,@var-forms
             ,@(mapcar (lambda (p) `(defun ,@p)) procs)
             ,@(unless definition
                 `((%oberon-install-module ,name (lambda () ,@inits ,@stmts nil)))))
           om))))))

(defun oberon-translate (source &key (package *oberon-package-name*) file)
  "Translate the Oberon SOURCE into Lisp forms: (values forms errors modules).  FORMS define the modules; ERRORS are the
syntax and semantic errors (then the forms must not be used); MODULES are the OMODULEs translated, not yet registered."
  (multiple-value-bind (units perrors) (oberon-parse source :file file)
    (let* ((*oc-package* (or (find-package package) (progn (package-declare-with-no-superiors package) (find-package package))))
           (*oc-errors* (reverse perrors)) (*oc-source* source) (*oc-file* file) (*oc-line-starts* (%oc-compute-line-starts source))
           (*oc-temp* 0) (*oc-pending-modules* nil) (forms nil))
      (dolist (u units)
        (%oc-collecting
          (multiple-value-bind (fs om) (%oc-compile-module u)
            (setq forms (append forms fs))
            (push (cons (omodule-name om) om) *oc-pending-modules*)
            (setf (omodule-source om) source (omodule-order om) (list (onode-start u) (onode-end u))))))
      (values forms (sort (copy-list *oc-errors*) #'< :key (lambda (c) (or (oberon-error-start c) 0)))
              (reverse (mapcar #'cdr *oc-pending-modules*))))))

(defun %oberon-install-module (name body)
  "Called by the compiled code of module NAME: make BODY the module's body, and mark the module as not yet loaded."
  (let ((m (oberon-find-module name)))
    (unless m (error "The Oberon module ~A is not known" name))
    (setf (omodule-body-sym m) body (omodule-loaded m) nil)
    name))
