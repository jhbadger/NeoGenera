;;;; 35-c-statements.lisp -- the C Tool Kit: statements, functions, file-scope declarations, translation units.
;;;;
;;;; A function becomes a DEFUN whose body is a BLOCK named %CFUNC (return); its local variables are bound once, at
;;;; its start, to fresh symbols, and each declaration assigns its variable where it stands.  Loops are LOOPs inside
;;;; (BLOCK %CBREAK ...) with their bodies inside (BLOCK %CCONTINUE ...); a switch is a TAGBODY dispatched by CASE;
;;;; labels are TAGBODY tags of the block that holds them, so goto may jump anywhere in an enclosing block (but not
;;;; into a nested one).  Statements set *C-LINE* so run-time errors name the source line.

(in-package :cl)

(defvar *c-last-recorded* nil "What the last successful translation defined: (:function name type calls start) and (:variable name type) entries.")

(defvar *c-init-locals-to-zero* nil
  "When true, local variables without an initializer start at zero instead of holding an uninitialised value.")

(defun %cc-line-form (node)
  (if *c-debug-info* `(setq *c-line* ,(%cc-line-of (cnode-start node))) nil))

(defun %cc-progn (forms)
  (let ((fs (remove nil forms)))
    (cond ((null fs) nil) ((null (cdr fs)) (car fs)) (t `(progn ,@fs)))))

(defun %cc-walk (x fn)
  "Call FN on every syntax node in the tree X."
  (loop
    (unless (consp x) (return))
    (if (and (keywordp (car x)) (consp (cdr x)) (integerp (cadr x)) (consp (cddr x)) (integerp (caddr x)))
        (progn (funcall fn x) (setq x (cdddr x)))
        (progn (%cc-walk (car x) fn) (setq x (cdr x))))))

(defun %cc-contains-p (node kinds)
  (%cc-walk node (lambda (n) (when (member (car n) kinds) (return-from %cc-contains-p t))))
  nil)

(defun %cc-address-taken (body)
  "The names whose address is taken with & in BODY."
  (let ((names nil))
    (%cc-walk body (lambda (n)
                     (when (eq (car n) :addr)
                       (let ((x (%cc-strip-parens (cnode-arg n 0))))
                         (when (eq (car x) :id) (pushnew (cnode-arg x 0) names :test #'string=))))))
    names))

;;; ---- statements --------------------------------------------------------------------------------------------

;;; setjmp: a statement whose head calls setjmp (an expression statement, a declaration, or the condition of if, switch,
;;; while, do or for) starts a region that runs to the end of its block, compiled inside a CATCH.  setjmp registers its
;;; jmp_buf in the region's cell and evaluates to the jump value (0 at first); longjmp throws to the cell, and the region
;;; runs again from that statement with the new value, so `int r = setjmp(e);' gets r again and `if (setjmp(e) == 0) ...
;;; else ...' takes the branch for the jump.  (%CC-COMPOUND builds the regions; a statement that is not directly in a
;;; block, like the body of an if without braces, is wrapped alone by %CC-STMT.)

(defun %cc-setjmp-wrap (forms)
  `(let ((%jc (list nil)) (%jv 0))
     (block %cjmp
       (loop
         (let ((%jr (catch %jc (let ((*c-jump-cells* (cons %jc *c-jump-cells*))) ,@forms :%c-done))))
           (if (eq %jr :%c-done) (return-from %cjmp nil) (setq %jv %jr)))))))

(defun %cc-head-has-setjmp-p (node)
  (flet ((has (x)
           (and x (consp x)
                (progn (%cc-walk x (lambda (n) (when (and (eq (car n) :id) (equal (cnode-arg n 0) "__builtin_setjmp"))
                                                 (return-from %cc-head-has-setjmp-p t))))
                       nil))))
    (let ((args (cnode-args node)))
      (case (car node)
        ((:expr :return :switch :if :while) (has (car args)))
        (:decl (has node))
        (:do (has (cadr args)))
        (:for (or (has (car args)) (has (cadr args)) (has (caddr args))))
        (t nil)))))

(defun %cc-stmt (node env)
  "Compile the statement NODE: a form (or NIL).  A statement whose head calls setjmp is wrapped to catch longjmp."
  (if (and (member (car node) '(:expr :return :switch :if :while :do :for :decl)) (%cc-head-has-setjmp-p node))
      (%cc-setjmp-wrap (list (let ((*cc-setjmp-ok* t)) (%cc-stmt-1 node env))))
      (%cc-stmt-1 node env)))

(defun %cc-stmt-1 (node env)
  "Compile the statement NODE: a form (or NIL)."
  (let ((args (cnode-args node)) (line (%cc-line-form node)))
    (flet ((with-line (form) (if (and line form) `(progn ,line ,form) form)))
      (case (car node)
        (:empty nil)
        (:compound (%cc-compound node env))
        (:expr (with-line (%cc-effect (car args) env)))
        (:decl (%cc-progn (%cc-local-decl node env)))
        (:if (destructuring-bind (c then else) args
               (let ((cf (%cc-test c env)))
                 (with-line `(if ,cf ,(%cc-stmt then env) ,(and else (%cc-stmt else env)))))))
        (:while (destructuring-bind (c body) args
                  (%cc-loop node (%cc-test c env) :none body nil env)))
        (:do (destructuring-bind (body c) args
               (%cc-loop node :none (%cc-test c env) body nil env)))
        (:for (destructuring-bind (init c step body) args
                (let* ((fenv (%make-cenv env :block))
                       (init-form (cond ((null init) nil)
                                        ((eq (car init) :decl) (%cc-progn (%cc-local-decl init fenv)))
                                        (t (%cc-effect init fenv))))
                       (test (if c (%cc-test c fenv) t))
                       (step-form (and step (%cc-effect step fenv))))
                  (%cc-progn (list (and init-form (with-line init-form)) (%cc-loop node test :none body step-form fenv))))))
        (:switch (%cc-switch node env))
        ((:case :default) (%cc-error node "~A label outside a switch" (if (eq (car node) :case) "case" "default")))
        (:label (let ((tag (%cc-label-tag (car args) node)))
                  `(tagbody ,tag ,(%cc-stmt (cadr args) env))))
        (:goto (let ((tag (%cc-label-tag (car args) node)))
                 (unless (member (car args) (cfninfo-visible-labels *cc-fn*) :test #'string=)
                   (%cc-error node "goto ~A jumps into a block that does not contain the goto (not supported)" (car args)))
                 (with-line `(go ,tag))))
        (:break (unless (or (cfninfo-in-loop *cc-fn*) (cfninfo-in-switch *cc-fn*)) (%cc-error node "break outside a loop or switch"))
         '(return-from %cbreak nil))
        (:continue (unless (cfninfo-in-loop *cc-fn*) (%cc-error node "continue outside a loop"))
         '(return-from %ccontinue nil))
        (:return (with-line (%cc-return node env)))
        (t (%cc-error node "Unknown statement"))))))

(defun %cc-label-tag (name node)
  (or (cdr (assoc name (cfninfo-labels *cc-fn*) :test #'string=))
      (%cc-error node "The label ~A is not defined in this function" name)))

(defun %cc-loop (node pre-test post-test body step env)
  "A loop testing PRE-TEST before each iteration (or POST-TEST after it), running STEP after the body."
  (let* ((bf (let ((saved (cfninfo-in-loop *cc-fn*)) (sw (cfninfo-in-switch *cc-fn*)))
               (setf (cfninfo-in-loop *cc-fn*) t (cfninfo-in-switch *cc-fn*) nil)
               (unwind-protect (%cc-stmt body env)
                 (setf (cfninfo-in-loop *cc-fn*) saved (cfninfo-in-switch *cc-fn*) sw))))
         (line (%cc-line-form node))
         (cont (%cc-contains-p body '(:continue)))
         (body-form (if cont `(block %ccontinue ,bf) bf))
         (exit '(return-from %cbreak nil)))
    `(block %cbreak
       (loop
         ,@(and line (list line))
         ,@(cond ((member pre-test '(t :none)) nil)
                 ((null pre-test) `(,exit))
                 (t `((unless ,pre-test ,exit))))
         ,@(and body-form (list body-form))
         ,@(and step (list step))
         ,@(cond ((member post-test '(t :none)) nil)
                 ((null post-test) `(,exit))
                 (t `((unless ,post-test ,exit))))))))

(defun %cc-compound (node env)
  (let* ((benv (%make-cenv env :block)) (items (cnode-arg node 0))
         (labels (let ((acc nil))
                   (dolist (it items acc)
                     (let ((x it)) (loop (unless (eq (car x) :label) (return)) (push (cnode-arg x 0) acc) (setq x (cnode-arg x 1)))))))
         (saved (cfninfo-visible-labels *cc-fn*)) (forms nil) (starts nil) (nforms 0))
    (setf (cfninfo-visible-labels *cc-fn*) (append labels saved))
    (unwind-protect
         (dolist (it items)
           (%cc-collecting
             (let ((x it))
               (loop (unless (eq (car x) :label) (return))
                     (push (%cc-label-tag (cnode-arg x 0) x) forms)
                     (setq nforms (+ nforms 1))
                     (setq x (cnode-arg x 1)))
               (let* ((jmp (and (member (car x) '(:expr :return :switch :if :while :do :for :decl)) (%cc-head-has-setjmp-p x)))
                      (f (if jmp (let ((*cc-setjmp-ok* t)) (%cc-stmt-1 x benv)) (%cc-stmt x benv))))
                 (when jmp (push nforms starts))
                 (when f (push f forms) (setq nforms (+ nforms 1)))))))
      (setf (cfninfo-visible-labels *cc-fn*) saved))
    (setq forms (nreverse forms))
    (dolist (k (sort starts #'>))          ; innermost region first, so that earlier indices stay valid
      (setq forms (append (subseq forms 0 k) (list (%cc-setjmp-wrap (subseq forms k))))))
    (if labels `(tagbody ,@forms) (%cc-progn forms))))

(defun %cc-switch (node env)
  (destructuring-bind (sel body) (cnode-args node)
    (multiple-value-bind (sf st) (%cc-expr sel env)
      (unless (%ct-integer-p st) (%cc-error sel "The switch expression must be an integer, not ~A" (%ct-describe st)))
      (let* ((pt (%ct-integer-promote st)) (k (%cc-temp "K")) (end (%cc-temp "END")) (clauses nil) (default nil) (forms nil)
             (benv (%make-cenv env :block)) (seen nil) (ranges nil)
             (items (if (eq (car body) :compound) (cnode-arg body 0) (list body)))
             (labels nil))
        ;; labels inside the switch body are tags of its TAGBODY
        (dolist (it items)
          (let ((x it)) (loop (cond ((eq (car x) :label) (push (cnode-arg x 0) labels) (setq x (cnode-arg x 1)))
                                    ((eq (car x) :case) (setq x (cnode-arg x 2)))
                                    ((eq (car x) :default) (setq x (cnode-arg x 0)))
                                    (t (return))))))
        (let ((saved-in (cfninfo-in-switch *cc-fn*)) (saved-labels (cfninfo-visible-labels *cc-fn*)))
          (setf (cfninfo-in-switch *cc-fn*) t (cfninfo-visible-labels *cc-fn*) (append labels saved-labels))
          (unwind-protect
               (dolist (it items)
                 (%cc-collecting
                   (let ((x it))
                     (loop
                       (case (car x)
                         (:case (destructuring-bind (e hi stmt) (cnode-args x)
                                  (let ((tag (%cc-temp "CASE")) (lo (%cc-convert (%cc-constant e benv) +ct-long+ pt e))
                                        (hv (and hi (%cc-convert (%cc-constant hi benv) +ct-long+ pt hi))))
                                    (if hv
                                        (progn (push (list lo hv tag) ranges) (push `((<= ,lo ,k ,hv) (go ,tag)) clauses))
                                        (progn
                                          (when (member lo seen) (%cc-error x "The case value ~D appears twice" lo))
                                          (push lo seen)
                                          (push `((eql ,k ,lo) (go ,tag)) clauses)))
                                    (push tag forms)
                                    (setq x stmt))))
                         (:default (when default (%cc-error x "Two default labels in one switch"))
                          (setq default (%cc-temp "DEFAULT"))
                          (push default forms)
                          (setq x (cnode-arg x 0)))
                         (:label (push (%cc-label-tag (cnode-arg x 0) x) forms) (setq x (cnode-arg x 1)))
                         (t (return))))
                     (let ((f (%cc-stmt-in-switch x benv))) (when f (push f forms))))))
            (setf (cfninfo-in-switch *cc-fn*) saved-in (cfninfo-visible-labels *cc-fn*) saved-labels)))
        (setq forms (nreverse forms))
        (let ((dispatch (if (and (null ranges) (every #'integerp seen))
                            `(case ,k ,@(mapcar (lambda (c) `((,(caddr (car c))) ,(cadr c))) (reverse clauses))
                               (t (go ,(or default end))))
                            `(cond ,@(reverse clauses) (t (go ,(or default end)))))))
          `(let ((,k ,(%cc-convert sf st pt sel)))
             ,@(and (%cc-line-form node) (list (%cc-line-form node)))
             (block %cbreak
               (tagbody ,dispatch ,@forms ,end))))))))

(defun %cc-stmt-in-switch (x env)
  (when (and (not (eq (car x) :switch)) (%cc-case-inside-p x))
    (%cc-error x "A case label inside a nested statement of the switch is not supported"))
  (%cc-stmt x env))

(defun %cc-case-inside-p (x)
  "True when a case or default label of the enclosing switch is inside X (not inside a switch of its own)."
  (labels ((walk (n)
             (when (and (consp n) (keywordp (car n)))
               (when (member (car n) '(:case :default)) (return-from %cc-case-inside-p t))
               (unless (eq (car n) :switch)
                 (dolist (a (cdddr n))
                   (cond ((and (consp a) (keywordp (car a))) (walk a))
                         ((consp a) (dolist (y a) (when (and (consp y) (keywordp (car y))) (walk y))))))))))
    (walk x)
    nil))

(defun %cc-return (node env)
  (let* ((e (cnode-arg node 0)) (fty (cfninfo-type *cc-fn*)) (rt (ct-result fty)))
    (cond
      ((null e)
       (unless (%ct-void-p rt) (%cc-warn node "return with no value in ~A, which returns ~A" (cfninfo-name *cc-fn*) (%ct-describe rt)))
       `(return-from %cfunc ,(if (%ct-void-p rt) nil ''%cundef)))
      ((%ct-void-p rt)
       (multiple-value-bind (f ty) (%cc-expr e env)
         (unless (%ct-void-p ty) (%cc-warn node "return with a value in ~A, which returns void" (cfninfo-name *cc-fn*)))
         `(progn ,f (return-from %cfunc nil))))
      (t (multiple-value-bind (f ty) (%cc-expr e env)
           `(return-from %cfunc ,(%cc-assign-convert f ty rt e "return" (or (%cc-fresh-p e) (eq (car (%cc-strip-parens e)) :id)))))))))

;;; ---- local declarations -------------------------------------------------------------------------------------

(defun %cc-local-decl (node env)
  "The forms initializing the variables of the declaration NODE inside a function; the names go into ENV."
  (destructuring-bind (specs items) (cnode-args node)
    (let ((base (%cc-specs-type specs env node)) (storage (cspecs-storage specs)) (forms nil))
      (dolist (it items)
        (%cc-collecting
          (destructuring-bind (d init) it
            (multiple-value-bind (name ty) (%cc-apply-declarator d base env)
              (cond
                ((eq storage :typedef)
                 (when init (%cc-error node "A typedef cannot have an initializer"))
                 (%cc-define env name (list :typedef ty) node))
                ((%ct-function-p ty)
                 (when init (%cc-error node "A function declaration cannot have an initializer"))
                 (%cc-declare-function name ty storage (%cc-file-scope env) node)
                 (setf (gethash name (cenv-table env)) (gethash name (cenv-table (%cc-file-scope env)))))
                ((eq storage :extern)
                 (when init (%cc-error node "An extern declaration inside a function cannot have an initializer"))
                 (%cc-define env name (%cc-global-entry name ty nil) node))
                ((eq storage :static)
                 (let ((sym (%cc-sym (format nil "~A.~A.~D" (cfninfo-name *cc-fn*) name (setq *cc-temp* (+ *cc-temp* 1))) *cc-unit*)))
                   (multiple-value-bind (iform ity) (if init (%cc-init-form ty init env node) (values (%cc-zero-form ty) ty))
                     (%cc-check-complete ity name node)
                     (push `(defvar ,sym) *cc-top-forms*)
                     (push `(%cr-define-global ',sym (lambda () ,iform) ',(%ct-desc ity) ,(package-name *cc-package*)) *cc-top-forms*)
                     (%cc-define env name (list :var name ity :global sym) node))))
                (t
                 (let* ((cell (member name (cfninfo-cells *cc-fn*) :test #'string=)) (sym (%cc-local-sym name))
                        (entry (list :var name ty (if cell :cell :local) sym)))
                   ;; the variable is in scope in its own initializer
                   (%cc-define env name entry node)
                   (multiple-value-bind (iform ity)
                       (cond (init (%cc-init-form ty init env node))
                             ((%ct-aggregate-p ty) (values `(%cr-make ',(%ct-desc ty) ,*c-init-locals-to-zero*) ty))
                             (t (values (if (or *c-init-locals-to-zero* (and (not cell) (%cc-fixnum-spec ty))) (%cc-zero-form ty) ''%cundef) ty)))
                     (%cc-check-complete ity name node)
                     (push sym (cfninfo-locals *cc-fn*))
                     ;; :FIXNUM mode: an integer local is declared (typed, initialised to 0, and never "uninitialised")
                     (when (and (not cell) (%cc-fixnum-spec ity))
                       (push (cons sym (%cc-fixnum-spec ity)) (cfninfo-typed *cc-fn*)))
                     (setf (car (cddr entry)) ity)
                     (push (let ((v (if cell `(%cr-make-cell ,iform ',(%ct-desc ity)) iform)))
                             (if (and init *c-debug-info*) `(progn ,(%cc-line-form node) (setq ,sym ,v)) `(setq ,sym ,v)))
                           forms)))))))))
      (nreverse forms))))

(defun %cc-check-complete (ty name node)
  (when (and (eq (ct-kind ty) :array) (null (ct-count ty))) (%cc-error node "The size of the array ~A is not known" name))
  (when (and (%ct-record-p ty) (not (ct-complete ty))) (%cc-error node "~A has the incomplete type ~A" name (%ct-describe ty)))
  (when (%ct-void-p ty) (%cc-error node "The variable ~A cannot have type void" name))
  (%cc-no-object-value ty node (format nil "the variable ~A" name)))

;;; ---- functions ------------------------------------------------------------------------------------------------

(defun %cc-function-sym (name storage)
  (let ((lisp (cdr (assoc name *cc-lisp-functions* :test #'string=))))
    (cond (lisp lisp) ((eq storage :static) (%cc-sym name *cc-unit*)) (t (%cc-sym name)))))

(defun %cc-declare-function (name ty storage fenv node &optional defining)
  "Declare the function NAME of type TY at file scope; returns its entry (:FUNC name type symbol how), HOW being
:USER, :BUILTIN (the C library) or :LISP (#pragma lisp)."
  (declare (ignore defining))
  (let* ((old (gethash name (cenv-table fenv)))
         (lisp (cdr (assoc name *cc-lisp-functions* :test #'string=)))
         (lib (and (not lisp) (not (member name (cenv-kind-defined fenv) :test #'string=)) (gethash name *c-library*))))
    (when (and old (not (eq (car old) :func)))
      (%cc-error node "~A is already declared as something other than a function" name))
    (when old
      (let ((oty (caddr old)))
        (unless (%ct-same (ct-result oty) (ct-result ty))
          (%cc-error node "~A was declared as returning ~A, now ~A" name (%ct-describe (ct-result oty)) (%ct-describe (ct-result ty))))
        (when (and (ct-prototype oty) (ct-prototype ty) (not (%ct-same oty ty)))
          (%cc-error node "~A was declared as ~A, now ~A" name (%ct-describe oty) (%ct-describe ty)))))
    (let* ((type (if (and old (ct-prototype (caddr old)) (not (ct-prototype ty))) (caddr old) ty))
           (how (cond (lisp :lisp) (lib :builtin) (t :user)))
           (sym (cond (lisp lisp) (lib lib)
                      ((and old (eq (nth 4 old) :user)) (cadddr old))
                      (t (%cc-function-sym name storage)))))
      (setf (gethash name (cenv-table fenv)) (list :func name type sym how)))))

(defun cenv-kind-defined (fenv) (gethash " defined" (cenv-table fenv)))

(defun %cc-function-params (d)
  "The parameter part of the function declarator D: :NONE, (:IDS names...) or a list of :PARAM nodes."
  (cnode-arg (%cy-name-derivation d) 0))

(defun %cc-function (node env &optional (compile-body t))
  "Compile the function definition NODE: a list of forms (the DEFUN)."
  (destructuring-bind (specs d kr body) (cnode-args node)
    (let ((base (%cc-specs-type specs env node)) (storage (cspecs-storage specs)))
      (multiple-value-bind (name fty) (%cc-apply-declarator d base env)
        (unless (%ct-function-p fty) (%cc-error node "~A is not declared as a function" name))
        (when (eq storage :typedef) (%cc-error node "A function definition cannot be a typedef"))
        (when (and (ct-variadic fty) (not (ct-prototype fty))) nil)
        (let* ((params (%cc-function-params d)) (penv (%make-cenv env :function))
               (pnames nil) (ptypes nil))
          ;; parameter names and types (old style: from the declarations before the body)
          (cond
            ((and (consp params) (eq (car params) :ids))
             (let ((decls nil))
               (dolist (k kr)
                 (destructuring-bind (ks kitems) (cnode-args k)
                   (let ((kb (%cc-specs-type ks env k)))
                     (dolist (ki kitems)
                       (multiple-value-bind (n ty) (%cc-apply-declarator (car ki) kb env)
                         (unless (member n (cdr params) :test #'string=) (%cc-error k "~A is not a parameter of ~A" n name))
                         (push (cons n (%cc-param-adjust ty)) decls))))))
               (setq pnames (cdr params)
                     ptypes (mapcar (lambda (n) (or (cdr (assoc n decls :test #'string=)) +ct-int+)) pnames))))
            ((eq params :none) nil)
            (t (dolist (p params)
                 (destructuring-bind (ps pd) (cnode-args p)
                   (multiple-value-bind (n ty) (%cc-apply-declarator pd (%cc-specs-type ps penv p) penv)
                     (unless n (%cc-error p "A parameter of the definition of ~A has no name" name))
                     (push n pnames) (push (%cc-param-adjust ty) ptypes))))
               (setq pnames (nreverse pnames) ptypes (nreverse ptypes))))
          (let* ((fenv (%cc-file-scope env))
                 (entry (%cc-declare-function name (if (ct-prototype fty) fty
                                                       (%mk-ct :function :result (ct-result fty) :params ptypes :prototype nil))
                                              storage fenv node t))
                 (sym (cadddr entry)))
            (if (not compile-body)
                nil
                (let ((*cc-calls* nil))
                  (prog1 (%cc-function-body node name fty sym pnames ptypes (not (ct-prototype fty)) body penv)
                    (push (list :function name (caddr entry) (reverse *cc-calls*) (cnode-start node)) *cc-recorded*))))))))))

(defun %cc-collect-labels (body)
  (let ((acc nil))
    (%cc-walk body (lambda (n)
                     (when (eq (car n) :label)
                       (when (assoc (cnode-arg n 0) acc :test #'string=) (%cc-error n "The label ~A is defined twice" (cnode-arg n 0)))
                       (push (cons (cnode-arg n 0) (%cc-temp (%string-concat "L-" (cnode-arg n 0)))) acc))))
    acc))

(defun %cc-function-body (node name fty sym pnames ptypes old-style body penv &optional method)
  (let* ((*cc-fn* (make-cfninfo :name name :sym sym :type fty :node node :method method))
         (cells (%cc-address-taken body)) (lambda-list nil) (entry-forms nil) (cell-bindings nil) (param-decls nil))
    (setf (cfninfo-cells *cc-fn*) cells (cfninfo-labels *cc-fn*) (%cc-collect-labels body))
    (loop for n in pnames for ty in ptypes
          do (let ((s (%cc-local-sym n)))
               (push s lambda-list)
               (when old-style
                 ;; arguments arrive promoted: bring them back to the declared type
                 (cond ((and (%ct-float-p ty) (= (ct-size ty) 4)) (push `(setq ,s (%cr-f32 ,s)) entry-forms))
                       ((and (%ct-integer-p ty) (< (ct-rank ty) 3)) (push `(setq ,s (,(%ct-wrap-fn ty) ,s)) entry-forms))))
               (if (member n cells :test #'string=)
                   (let ((c (%cc-local-sym (%string-concat n "&"))))
                     (push (list c `(%cr-make-cell ,s ',(%ct-desc ty))) cell-bindings)
                     (%cc-define penv n (list :var n ty :cell c) node))
                   (progn
                     (when (and (not old-style) (%cc-fixnum-spec ty)) (push `(type ,(%cc-fixnum-spec ty) ,s) param-decls))
                     (%cc-define penv n (list :var n ty :param s) node)))))
    (setq lambda-list (nreverse lambda-list))
    (when (ct-variadic fty) (setq lambda-list (append lambda-list '(&rest %va-rest))))
    (let* ((visible (let ((x nil)) (dolist (it (cnode-arg body 0) x) (when (eq (car it) :label) (push (cnode-arg it 0) x)))))
           (stmts (progn (setf (cfninfo-visible-labels *cc-fn*) visible) (%cc-compound body penv)))
           (rt (ct-result fty))
           (fall (cond ((string= name "main") 0) ((%ct-void-p rt) nil) (t ''%cundef)))
           (core `(let (,@(mapcar (lambda (s) (list s (if (assq s (cfninfo-typed *cc-fn*)) 0 nil))) (reverse (cfninfo-locals *cc-fn*))))
                    ,@(and (cfninfo-typed *cc-fn*)
                           `((declare ,@(mapcar (lambda (e) `(type ,(cdr e) ,(car e))) (reverse (cfninfo-typed *cc-fn*))))))
                    (block %cfunc ,@(reverse entry-forms) ,stmts ,fall)))
           (core (if cell-bindings `(let* ,(reverse cell-bindings) ,core) core))
           (body-form (if *c-debug-info* `(let ((*c-function* ,name) (*c-line* *c-line*)) ,core) core)))
      (list `(defun ,sym ,lambda-list ,@(and param-decls `((declare ,@(reverse param-decls)))) ,body-form)
            `(%cr-note-function ',sym ,name ,(length pnames) ,(and (ct-variadic fty) t) ,(package-name *cc-package*))))))

;;; ---- file-scope declarations ------------------------------------------------------------------------------------


(defun %cc-global-entry (name ty static)
  (let ((lib (gethash name *c-library-variables*)))
    (if lib
        (list :var name ty :builtin lib)
        (list :var name ty :global (if static (%cc-sym name *cc-unit*) (%cc-sym name))))))

(defun %cc-file-decl (node env)
  "The forms of a file-scope declaration."
  (destructuring-bind (specs items) (cnode-args node)
    (let ((base (%cc-specs-type specs env node)) (storage (cspecs-storage specs)) (forms nil))
      (when (member storage '(:auto :register)) (%cc-error node "~(~A~) is not allowed outside a function" storage))
      (dolist (it items)
        (%cc-collecting
          (destructuring-bind (d init) it
            (multiple-value-bind (name ty) (%cc-apply-declarator d base env)
              (cond
                ((eq storage :typedef)
                 (when init (%cc-error node "A typedef cannot have an initializer"))
                 (%cc-define env name (list :typedef ty) node))
                ((%ct-function-p ty)
                 (when init (%cc-error node "A function declaration cannot have an initializer"))
                 (%cc-declare-function name ty storage env node))
                ((and (eq storage :extern) (null init))
                 (let ((e (%cc-global-entry name ty nil)))
                   (push (list :variable name ty) *cc-recorded*)
                   (%cc-define env name e node)
                   (when (eq (fourth e) :global) (push `(defvar ,(fifth e)) forms))))
                (t
                 (let* ((old (gethash name (cenv-table env)))
                        (e (%cc-global-entry name ty (eq storage :static))) (sym (fifth e)))
                   (when (eq (fourth e) :builtin) (%cc-error node "~A is a variable of the C library" name))
                   (unless old (setf (gethash name (cenv-table env)) e))
                   (multiple-value-bind (iform ity)
                       (cond (init (%cc-init-form ty init env node))
                             ((and (eq (ct-kind ty) :array) (null (ct-count ty))) (values (%cc-zero-form (%ct-array (ct-elem ty) 1)) (%ct-array (ct-elem ty) 1)))
                             (t (values (%cc-zero-form ty) ty)))
                     (%cc-check-complete ity name node)
                     (when (and old (eq (car old) :var) (not (%ct-same (caddr old) ity)))
                       (%cc-error node "~A was declared as ~A, now ~A" name (%ct-describe (caddr old)) (%ct-describe ity)))
                     (setq e (list :var name ity :global sym))
                     (push (list :variable name ity) *cc-recorded*)
                     (setf (gethash name (cenv-table env)) e)
                     (when (or init (not (and old (eq (car old) :var) (gethash (cons :defined name) *cc-defined-globals*))))
                       (setf (gethash (cons :defined name) *cc-defined-globals*) t)
                       (push `(defvar ,sym) forms)
                       (push `(%cr-define-global ',sym (lambda () ,iform) ',(%ct-desc ity) ,(package-name *cc-package*)) forms)))))))))
        )
      (nreverse forms))))

(defvar *cc-defined-globals* nil)

(defun %cc-pragma (node env)
  "#pragma lisp NAME \"package::symbol\": calls of the C function NAME call the Lisp function.  Other pragmas are ignored."
  (let ((words (cnode-arg node 0)))
    (when (equal (car words) "clos")
      ;; <clos.h>: object is the type of any object (a pointer to the root class)
      (setf (gethash "object" (cenv-table env)) (list :typedef (%ct-pointer +ct-object-class+))))
    (when (and words (string= (car words) "lisp"))
      (unless (and (cadr words) (caddr words))
        (%cc-error node "#pragma lisp needs a C name and a Lisp function: #pragma lisp name \"package::symbol\""))
      (let* ((cname (cadr words)) (sym (%c-lisp-symbol (string-trim "\"" (caddr words)) node))
             (old (gethash cname (cenv-table env))))
        (push (cons cname sym) *cc-lisp-functions*)
        (when (and old (eq (car old) :func))
          (setf (gethash cname (cenv-table env)) (list :func cname (caddr old) sym :lisp)))))
    nil))

(defun %c-lisp-symbol (text node)
  "The Lisp symbol named by TEXT, \"package::name\" or \"package:name\" (else in COMMON-LISP-USER)."
  (let ((colon (position #\: text)))
    (if (null colon)
        (intern (string-upcase text) "COMMON-LISP-USER")
        (let* ((pkg-name (string-upcase (subseq text 0 colon)))
               (sym-name (string-upcase (string-left-trim ":" (subseq text colon))))
               (pkg (find-package (cond ((member pkg-name '("GLOBAL" "LISP" "CL" "SCL" "SYS") :test #'string=) "COMMON-LISP")
                                        ((member pkg-name '("USER" "CL-USER") :test #'string=) "COMMON-LISP-USER")
                                        (t pkg-name)))))
          (unless pkg (%cc-error node "There is no Lisp package ~A" pkg-name))
          (intern sym-name pkg)))))

;;; ---- the entry point -------------------------------------------------------------------------------------------

(defun %cc-compute-line-starts (s)
  (let ((acc (list 0)))
    (dotimes (i (length s)) (when (char= (char s i) #\Newline) (push (+ i 1) acc)))
    (coerce (nreverse acc) 'vector)))

(defun %cc-unit-name (file)
  (if file
      (let* ((n (namestring file)) (slash (position #\/ n :from-end t)) (base (if slash (subseq n (+ slash 1)) n))
             (dot (position #\. base :from-end t)))
        (if (and dot (> dot 0)) (subseq base 0 dot) base))
      "string"))

(defun c-ensure-package (name)
  "The package NAME, created (using no other package) if it does not exist."
  (if (packagep name) name
      (or (find-package (string-upcase (string name))) (%make-package (string-upcase (string name)) nil nil))))

(defun %cc-decl-at (decls offset)
  (find-if (lambda (d) (and (<= (cnode-start d) offset) (<= offset (cnode-end d)))) decls))

(defun c-translate (source &key (package *c-default-package*) file (directory "") only-at)
  "Translate the C SOURCE into Lisp: (values forms errors warnings declarations).  FORMS are top-level Lisp forms to
be evaluated or compiled in order; ERRORS are C-SYNTAX-ERROR conditions (if there are any, FORMS is NIL); WARNINGS
are C-SYNTAX-ERRORs marked as warnings, which do not stop the compilation.  With ONLY-AT (an offset), only the
function definition (or declaration) containing that offset is translated: incremental compilation."
  (multiple-value-bind (decls perrors) (c-parse source :file file :directory directory)
    (let* ((*cc-package* (c-ensure-package package)) (*cc-errors* nil) (*cc-warnings* nil) (*cc-source* source)
           (*cc-line-starts* (%cc-compute-line-starts source)) (*cc-temp* 0) (*cc-file* file)
           (*cc-unit* (%cc-unit-name file)) (*cc-fn* nil) (*cc-lisp-functions* nil)
           (*cc-defined-globals* (make-hash-table :test 'equal)) (*cc-recorded* nil)
           (env (%make-cenv nil :file)) (forms nil)
           (selected (and only-at (%cc-decl-at decls only-at))))
      (dolist (e perrors) (if (c-error-warning-p e) (push e *cc-warnings*) (push e *cc-errors*)))
      (when *cc-initial-env-hook* (funcall *cc-initial-env-hook* env))
      (unless *cc-errors*
        ;; the functions this unit defines (a library function of the same name is replaced)
        (setf (gethash " defined" (cenv-table env))
              (let ((names nil))
                (dolist (d decls names)
                  (when (eq (car d) :function)
                    (let ((n (%cy-declarator-name (cnode-arg d 1)))) (when n (push n names)))))))
        (dolist (d decls)
          (let ((*cc-top-forms* nil))
            (let ((fs (%cc-collecting
                        (case (car d)
                          (:function (%cc-function d env (or (null selected) (eq d selected))))
                          (:decl (%cc-file-decl d env))
                          (:generic (%cc-generic d env))
                          (:method (%cc-method d env (or (null selected) (eq d selected))))
                          (:pragma (%cc-pragma d env))))))
              (when (or (null selected) (eq d selected) (eq (car d) :pragma))
                (setq forms (append forms (reverse *cc-top-forms*) fs)))))))
      (let ((errs (sort (copy-list *cc-errors*) #'< :key (lambda (c) (or (c-error-start c) 0))))
            (warns (sort (copy-list *cc-warnings*) #'< :key (lambda (c) (or (c-error-start c) 0)))))
        (setq *c-last-recorded* (if errs nil (reverse *cc-recorded*)))
        (values (if errs nil forms) errs warns decls)))))
