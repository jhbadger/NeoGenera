;;;; 40-zil-compile.lisp -- the ZIL Tool Kit: translating ROUTINEs into Lisp.
;;;;
;;;; A routine becomes a Lisp function.  Its parameters and "AUX" variables become Lisp variables, so they are as fast as
;;;; any; global variables are elements of a vector; tables, objects and properties are reached through the game's memory
;;;; (35-zil-runtime.lisp).  Macros are expanded first, by the MDL evaluator, exactly as when the game was read.
;;;;
;;;; Translation happens before the game's memory is laid out, so a value that depends on the layout (an object's number,
;;;; a table's address, a word's address, a property's number) is written as (%ZREF object), a placeholder, and replaced
;;;; by the number when the game is linked (45-zil-image.lisp).  Every expression produces a 16-bit value; a condition
;;;; is translated to a Lisp boolean when that is all it is used for.

(in-package :cl)

(defstruct (zcx (:constructor %make-zcx (routine)))
  routine                       ; the ZROUTINE being translated
  (locals nil)                  ; alist: atom -> Lisp symbol
  (frame nil)                   ; the routine's own locals' symbols, in order (variables 1, 2, ...)
  (blocks nil)                  ; activations, innermost first: (ATOM-OR-NIL BLOCK-SYMBOL AGAIN-TAG KIND)
  (catch-tag nil)               ; the symbol bound to the routine's CATCH tag, when it uses CATCH
  (stack nil))                  ; T when it uses RSTACK etc.

(defvar *zcx* nil "The translation context of the routine being translated.")
(defvar *zil-ops* (make-hash-table :test 'equal) "Translators of the ZIL operations, by name.")
(defvar *zil-pred-ops* (make-hash-table :test 'equal) "Translators of ZIL predicates to Lisp booleans, by name.")

(defmacro def-zop (names (args) &body body)
  "Define how the ZIL operations NAMES translate: BODY gets the argument forms ARGS and returns a Lisp form for the value."
  `(let ((fn (lambda (,args) ,@body)))
     (dolist (n ',(if (listp names) names (list names))) (setf (gethash n *zil-ops*) fn))))

(defmacro def-zpred (names (args) &body body)
  "Define the ZIL predicates NAMES: BODY returns a Lisp form that is true or false."
  `(let ((fn (lambda (,args) ,@body)))
     (dolist (n ',(if (listp names) names (list names)))
       (setf (gethash n *zil-pred-ops*) fn)
       (setf (gethash n *zil-ops*) (lambda (a) `(if ,(funcall fn a) 1 0))))))

(defun %zc-error (fmt &rest args)
  (let ((r (and *zcx* (zcx-routine *zcx*))))
    (error 'zil-error :text (format nil "~?~@[ (in routine ~A)~]" fmt args (and r (zatom-name (zroutine-name r))))
                      :where (and r (zroutine-where r)))))

;;; ---- the game's names --------------------------------------------------------------------------------------------------

(defun %zc-routine-index (atom)
  "The index of the routine named ATOM in the game, or NIL."
  (let ((i (zatom-zil-get atom :routine-index))) i))

(defun zatom-zil-get (atom key) (getf (zatom-zil atom) key))
(defun (setf zatom-zil-get) (v atom key) (setf (getf (zatom-zil atom) key) v))

(defun %zc-global-index (atom) (and (zatom-p atom) (zatom-zil-get atom :global-index)))

(defun %zc-local (atom) (and (zatom-p atom) (cdr (assoc atom (zcx-locals *zcx*)))))

(defun %zc-ref (x)
  "A placeholder for the constant X, resolved when the game is linked; words named W?, A?, ACT? and PR? are noted."
  (when (zatom-p x) (%zil-note-constant-name (zatom-name x)))
  `(%zref ,x))

(defun %zil-note-constant-name (name)
  (let ((n (length name)))
    (cond ((and (> n 2) (string= "W?" name :end2 2)) (zil-vocab-word (zil-word-constant-text (subseq name 2))))
          ((and (> n 2) (string= "P?" name :end2 2)) (%zil-note-property (zil-atom (subseq name 2))))
          (t nil))))

(defvar *zil-noted-properties* nil)
(defvar *zil-noted-flags* nil)
(defun %zil-note-property (atom) (pushnew atom *zil-noted-properties*))
(defun %zil-note-flag (atom) (pushnew atom *zil-noted-flags*))

;;; ---- strings ------------------------------------------------------------------------------------------------------------

(defun zil-translate-string (text)
  "The text a ZIL string literal prints: | is a new line, a line break in the source is a space (none after |), and a
second space after a full stop is dropped."
  (let ((crlf (let ((v (zatom-gval (zil-atom "CRLF-CHARACTER")))) (if (characterp v) v #\|)))
        (last nil) (dot-space nil))
    (with-output-to-string (o)
      (loop for c across text
            do (let ((drop nil))
                 (cond ((and (member last (list #\. crlf)) (char= c #\Space)) (setq dot-space t))
                       ((and dot-space (char= c #\Space)) (setq dot-space nil drop t))
                       (t (setq dot-space nil)))
                 (unless drop
                   (cond ((char= c #\Return))
                         ((char= c #\Newline) (unless (eql last crlf) (write-char #\Space o)))
                         ((char= c crlf) (write-char #\Newline o))
                         (t (write-char c o))))
                 (unless (char= c #\Return) (setq last c)))))))

;;; ---- expressions --------------------------------------------------------------------------------------------------------

(defun %zc-macro-p (head)
  (and (zatom-p head) (zil-type-is (zatom-gval head) +za-macro+)))

(defun %zc-expand (form)
  "FORM with its macro expanded (repeatedly), or FORM."
  (loop while (and (zil-form-p form) (%zc-macro-p (first (zobj-value form))))
        do (setq form (let ((*zenv* nil)) (zil-expand-macro (zatom-gval (first (zobj-value form))) (rest (zobj-value form))))))
  form)

(defun %zc-form-head-name (x) (let ((h (first (zobj-value x)))) (and (zatom-p h) (zatom-name h))))

(defun zc-expr (x)
  "The Lisp form for the value of the ZIL expression X."
  (cond ((integerp x) (%zs x))
        ((characterp x) (char-code x))
        ((stringp x) (%zc-ref x))
        ((zatom-p x) (%zc-atom-value x))
        ((zil-false-p x) 0)
        ((zil-form-p x) (%zc-form x))
        ((zil-type-is x +za-byte+) (zobj-value x))
        ((zil-type-is x +za-word+) (zobj-value x))
        ((zil-splice-p x) `(progn 0 ,@(mapcar #'zc-expr (zobj-value x))))
        ((ztable-p x) (%zc-ref x))
        ((zil-type-is x +za-voc+) (%zc-ref x))
        ((zil-adecl-p x) (zc-expr (aref (zobj-value x) 0)))
        (t (%zc-error "can't use ~A in a routine" (zil-unparse x)))))

(defun %zc-atom-value (a)
  (let ((n (zatom-name a)))
    (cond ((string= n "T") 1)
          ((%zc-local a))
          ((%zc-global-index a) `(svref *zglobals* ,(%zc-global-index a)))
          (t (%zc-ref a)))))

(defun %zc-var-read (a)
  "The value of the variable named by the atom A: a local, or a global."
  (or (%zc-local a)
      (let ((g (%zc-global-index a))) (when g `(svref *zglobals* ,g)))
      (%zc-not-a-variable a)))

(defun %zc-not-a-variable (a)
  "Signal that the atom A, used where a variable belongs, is not one, saying what it is if it is an object or routine."
  (let* ((g (%zg))
         (what (cond ((find a (zgame-objects g) :key #'zobjdef-name) "an object")
                     ((find a (zgame-routines g) :key #'zroutine-name) "a routine")
                     ((%zil-constant-defined-p a) "a constant"))))
    (if what
        (%zc-error "~A is ~A, not a variable" (zatom-name a) what)
        (%zc-error "~A is not a variable" (zatom-name a)))))

(defun %zc-var-write (a value-form &optional global-first)
  (let ((l (%zc-local a)) (g (%zc-global-index a)))
    (cond ((and l (not (and global-first g))) `(setq ,l (%zs ,value-form)))
          (g `(setf (svref *zglobals* ,g) (%zs ,value-form)))
          (l `(setq ,l (%zs ,value-form)))
          (t (%zc-not-a-variable a)))))

(defun %zc-var-atom (x)
  "The atom a variable argument names: X itself, or the atom of .X or ,X."
  (cond ((zatom-p x) x)
        ((and (zil-form-p x) (member (%zc-form-head-name x) '("LVAL" "GVAL") :test #'string=)) (second (zobj-value x)))
        (t (%zc-error "a variable expected, not ~A" (zil-unparse x)))))

(defun %zc-splice-args (args)
  "ARGS with each macro call expanded, and the elements of a SPLICE it gives put in its place."
  (mapcan (lambda (a)
            (let ((e (if (and (zil-form-p a) (%zc-macro-p (first (zobj-value a)))) (%zc-expand a) a)))
              (if (zil-splice-p e) (copy-list (zobj-value e)) (list e))))
          args))

(defun %zc-form (x)
  (let ((x (%zc-expand x)))
    (if (not (zil-form-p x))
        (zc-expr x)
        (let* ((items (zobj-value x)) (head (first items)) (args (rest items)))
          (cond ((null items) 0)
                ((zatom-p head)
                 (let* ((name (zatom-name head)) (op (gethash name *zil-ops*))
                        (args (if (member name '("LVAL" "GVAL" "QUOTE") :test #'string=) args (%zc-splice-args args))))
                   (cond ((string= name "LVAL") (let ((a (first args)))
                                                  (or (%zc-local a) (%zc-var-read a))))
                         ((string= name "GVAL") (let ((a (first args)))
                                                  (cond ((%zc-global-index a) `(svref *zglobals* ,(%zc-global-index a)))
                                                        ((%zc-local a))      ; ,X for a local X: ZILF uses the local
                                                        (t (%zc-ref a)))))
                         ((string= name "QUOTE") (zc-expr (first args)))
                         ((%zc-routine-index head) (%zc-call head args))
                         (op (funcall op args))
                         ((%zc-local head) `(zm-apply ,(%zc-local head) ,@(mapcar #'zc-expr args)))
                         (t (%zc-error "~A is not a routine or a ZIL operation" name)))))
                ((integerp head) (if (cdr args) `(zm-put ,(zc-expr (first args)) ,(1- head) ,(zc-expr (second args)))
                                     `(zm-get ,(zc-expr (first args)) ,(1- head))))
                ((zil-form-p head) `(zm-apply ,(zc-expr head) ,@(mapcar #'zc-expr args)))
                (t (%zc-error "can't call ~A" (zil-unparse head))))))))

(defun %zc-call (atom args)
  `(%zcall ,(%zc-routine-index atom) ,@(mapcar #'zc-expr args)))

(defun zc-pred (x)
  "A Lisp form that is true when the ZIL expression X is (that is, not 0)."
  (cond ((zil-false-p x) nil)
        ((and (zatom-p x) (member (zatom-name x) '("T" "ELSE") :test #'string=)) t)
        ((integerp x) (/= x 0))
        ((zil-form-p x)
         (let ((x (%zc-expand x)))
           (if (zil-form-p x)
               (let* ((name (%zc-form-head-name x)) (p (and name (not (%zc-routine-index (first (zobj-value x))))
                                                           (gethash name *zil-pred-ops*))))
                 (cond ((null (zobj-value x)) nil)
                       (p (funcall p (rest (zobj-value x))))
                       (t `(/= 0 ,(zc-expr x)))))
               (zc-pred x))))
        (t `(/= 0 ,(zc-expr x)))))

(defun zc-body (forms)
  "Lisp forms for the ZIL statements FORMS; the last one's value is the body's value (0 for none)."
  (let ((out nil))
    (dolist (f forms)
      (let ((f (if (zil-form-p f) (%zc-expand f) f)))
        (if (zil-splice-p f)
            (dolist (g (zobj-value f)) (push (zc-expr g) out))
            (push (zc-expr f) out))))
    (if out (nreverse out) (list 0))))

;;; ---- control -----------------------------------------------------------------------------------------------------------

(defun %zc-cond-clause (c)
  (cond ((zil-false-p c) nil)
        ((not (consp c)) (%zc-error "COND: a clause expected, not ~A" (zil-unparse c)))
        ((rest c) (list `(,(zc-pred (first c)) ,@(zc-body (rest c)))))
        (t (let ((v (gensym "V"))) (list `((/= 0 (setq ,v ,(zc-expr (first c)))) ,v) v)))))

(defun %zc-cond-clauses (clauses)
  "CLAUSES with each clause written as a macro call, IFFLAG or VERSION? replaced by the clauses it stands for."
  (mapcan (lambda (c)
            (let ((c (if (zil-form-p c) (%zc-expand c) c)))
              (if (zil-form-p c)
                  (let ((h (%zc-form-head-name c)))
                    (cond ((equal h "IFFLAG") (%zc-cond-clauses (zil-ifflag-clause (rest (zobj-value c)))))
                          ((equal h "VERSION?") (%zc-cond-clauses (zil-version-clause (rest (zobj-value c)))))
                          (t (list c))))
                  (list c))))
          clauses))

(def-zop "COND" (clauses)
  (let ((temps nil) (out nil))
    (dolist (c (%zc-cond-clauses clauses))
      (let ((r (%zc-cond-clause c)))
        (when r (push (first r) out) (when (second r) (push (second r) temps)))))
    `(let ,(mapcar (lambda (v) `(,v 0)) temps) (cond ,@(nreverse out) (t 0)))))

(def-zop "AND" (args)
  (if (null args) 1
      (let ((v (gensym "V")))
        `(let ((,v 1)) (if (and ,@(mapcar (lambda (a) `(/= 0 (setq ,v ,(zc-expr a)))) args)) ,v 0)))))
(def-zop "OR" (args)
  (let ((v (gensym "V")))
    `(let ((,v 0)) (or ,@(mapcar (lambda (a) `(/= 0 (setq ,v ,(zc-expr a)))) args)) ,v)))
(setf (gethash "AND" *zil-pred-ops*) (lambda (args) `(and ,@(mapcar #'zc-pred args))))
(setf (gethash "OR" *zil-pred-ops*) (lambda (args) `(or ,@(mapcar #'zc-pred args))))
(def-zpred "NOT" (args) `(not ,(zc-pred (first args))))

(defun %zc-bindings (specs)
  "Bindings of a PROG, REPEAT or BIND: (values new-locals lisp-bindings)."
  (let ((new nil) (binds nil))
    (dolist (s specs)
      (unless (stringp s)
        (multiple-value-bind (atom quoted default has-default) (%zparam-name s)
          (declare (ignore quoted))
          (let ((sym (make-symbol (zatom-name atom))))
            (push (list sym (if has-default (let ((*zcx* *zcx*)) (zc-expr default)) 0)) binds)
            (push (cons atom sym) new)))))
    (values new (nreverse binds))))

(defun %zc-block (args kind)
  "PROG, REPEAT or BIND: <PROG [name] (bindings) body...>."
  (let* ((name (when (zatom-p (first args)) (pop args))) (specs (pop args)) (body args)
         (blk (gensym (string kind))) (again (gensym "AGAIN")))
    (multiple-value-bind (new binds) (%zc-bindings specs)
      (let* ((*zcx* (copy-zcx *zcx*)))
        (setf (zcx-locals *zcx*) (append new (zcx-locals *zcx*)))
        (when (or name (not (eq kind :bind)))
          (push (list name blk again kind) (zcx-blocks *zcx*)))
        (let ((code (zc-body body)))
          `(block ,blk
             (let* ,binds
               (tagbody ,again
                  ,(if (eq kind :repeat)
                       `(progn ,@code)
                       `(return-from ,blk (progn ,@code)))
                  ,@(when (eq kind :repeat) `((go ,again)))))
             0))))))

(def-zop "PROG" (args) (%zc-block args :prog))
(def-zop "REPEAT" (args) (%zc-block args :repeat))
(def-zop "BIND" (args) (%zc-block args :bind))

(defun %zc-find-block (act who)
  "The activation RETURN or AGAIN with the argument ACT (an atom naming one, or NIL) applies to, or NIL for the routine."
  (let ((blocks (zcx-blocks *zcx*)))
    (if act
        (let ((a (%zc-var-atom act)))
          (or (find a blocks :key #'first)
              (if (eq a (zroutine-act (zcx-routine *zcx*))) nil (%zc-error "~A: no activation ~A" who (zatom-name a)))))
        (first blocks))))

(def-zop "RETURN" (args)
  (let ((v (if args (zc-expr (first args)) 1)) (b (%zc-find-block (second args) "RETURN")))
    (if b `(return-from ,(second b) ,v) `(return-from %routine ,v))))
(def-zop "AGAIN" (args)
  (let ((b (%zc-find-block (first args) "AGAIN")))
    (if b `(go ,(third b)) `(go %routine-again))))
(def-zop "RTRUE" (args) (declare (ignore args)) `(return-from %routine 1))
(def-zop "RFALSE" (args) (declare (ignore args)) `(return-from %routine 0))
(def-zop "RFATAL" (args) (declare (ignore args)) `(return-from %routine 2))
(def-zop "RSTACK" (args) (declare (ignore args)) `(return-from %routine (zm-pop)))
(def-zop ("PRINTR") (args) `(progn (zm-print-string ,(zil-translate-string (first args))) (zm-crlf) (return-from %routine 1)))

(defun %zc-end-clause (body)
  "Split a loop body into its statements and its (END ...) clause, which may come first or last."
  (let ((end (find-if (lambda (x) (and (consp x) (zatom-p (first x)) (string= (zatom-name (first x)) "END"))) body)))
    (if end (values (remove end body) (rest end)) (values body nil))))

(defun %zc-loop (name-specs var-atoms body make-loop)
  "Translate a DO-style loop: VAR-ATOMS become locals; MAKE-LOOP gets (syms body-forms block again) and returns code."
  (declare (ignore name-specs))
  (multiple-value-bind (stmts end) (%zc-end-clause body)
    (let* ((syms (mapcar (lambda (a) (make-symbol (zatom-name a))) var-atoms))
           (blk (gensym "DO")) (again (gensym "AGAIN"))
           (*zcx* (copy-zcx *zcx*)))
      (setf (zcx-locals *zcx*) (append (mapcar #'cons var-atoms syms) (zcx-locals *zcx*)))
      (push (list nil blk again :do) (zcx-blocks *zcx*))
      (funcall make-loop syms (zc-body stmts) (when end (zc-body end)) blk again))))

(def-zop "DO" (args)
  (let* ((spec (first args)) (var (first spec)) (start (second spec)) (end (third spec)) (step (fourth spec)))
    (%zc-loop nil (list var) (rest args)
              (lambda (syms body endcode blk again)
                (let* ((i (first syms))
                       (down (and (null step) (integerp start) (integerp end) (> start end)))
                       (step-form (cond ((null step) (if down -1 1))
                                        ((zil-form-p step) nil)
                                        (t (zc-expr step))))
                       (test (cond ((and (zil-form-p end) (gethash (or (%zc-form-head-name end) "") *zil-pred-ops*))
                                    (let ((*zcx* *zcx*)) `(not ,(zc-pred end))))
                                   ((and (integerp step-form) (< step-form 0)) `(>= ,i ,(zc-expr end)))
                                   ((integerp step-form) `(<= ,i ,(zc-expr end)))
                                   (t `(if (< (%zs ,(zc-expr step)) 0) (>= ,i ,(zc-expr end)) (<= ,i ,(zc-expr end))))))
                       (advance (if (and step (zil-form-p step))
                                    `(setq ,i (%zs ,(zc-expr step)))
                                    `(setq ,i (%zs (+ ,i ,(or step-form (zc-expr step))))))))
                  `(let ((,i ,(zc-expr start)))
                     (block ,blk
                       (loop (unless ,test (return))
                             (tagbody (progn ,@body) ,again)
                             ,advance)
                       ,@(or endcode '(0)))))))))

(def-zop "MAP-CONTENTS" (args)
  (let* ((spec (first args)) (var (first spec))
         (next (when (= (length spec) 3) (second spec))) (container (car (last spec))))
    (%zc-loop nil (if next (list var next) (list var)) (rest args)
              (lambda (syms body endcode blk again)
                (let ((i (first syms)) (n (or (second syms) (gensym "N"))))
                  `(let ((,i (zm-first ,(zc-expr container))) (,n 0))
                     (block ,blk
                       (loop (when (= ,i 0) (return))
                             (setq ,n (zm-next ,i))
                             (tagbody (progn ,@body) ,again)
                             (setq ,i ,n))
                       ,@(or endcode '(0)))))))))

(def-zop "MAP-DIRECTIONS" (args)
  (let* ((spec (first args)) (dir (first spec)) (pt (second spec)) (room (third spec)))
    (%zc-loop nil (list dir pt) (rest args)
              (lambda (syms body endcode blk again)
                (let ((d (first syms)) (p (second syms)) (r (gensym "ROOM")))
                  `(let ((,r ,(zc-expr room)) (,d ,(%zc-ref (zil-atom "%MAX-PROPERTY"))) (,p 0))
                     (block ,blk
                       (loop (when (< ,d ,(%zc-ref (zil-atom "LOW-DIRECTION"))) (return))
                             (setq ,p (zm-getpt ,r ,d))
                             (when (/= ,p 0) (tagbody (progn ,@body) ,again))
                             (setq ,d (1- ,d)))
                       ,@(or endcode '(0)))))))))

(def-zop "VERSION?" (clauses)
  (multiple-value-bind (body found) (zil-version-clause clauses)
    (if found `(progn ,@(zc-body body)) 0)))
(def-zop "IFFLAG" (clauses)
  (multiple-value-bind (body found) (zil-ifflag-clause clauses)
    (if found `(progn ,@(zc-body body)) 0)))

;;; ---- variables -----------------------------------------------------------------------------------------------------------

(defun %zc-variable-form-p (x)
  (or (zatom-p x) (and (zil-form-p x) (member (%zc-form-head-name x) '("LVAL" "GVAL") :test #'string=))))

(defun %zc-numbered-var (n-form &optional (value nil value-p))
  "Read (or, given VALUE, write) the variable whose number N-FORM computes: 0 the stack, 1-15 the routine's locals,
16 and up the globals."
  (let ((n (gensym "N")) (v (gensym "V")))
    `(let ((,n ,n-form) ,@(when value-p `((,v (%zs ,value)))))
       (cond ((>= ,n 16) ,(if value-p `(setf (svref *zglobals* (- ,n 16)) ,v) `(svref *zglobals* (- ,n 16))))
             ((= ,n 0) ,(if value-p `(progn (zm-push ,v) ,v) `(zm-pop)))
             ,@(loop for sym in (zcx-frame *zcx*) for i from 1
                     collect `((= ,n ,i) ,(if value-p `(setq ,sym ,v) sym)))
             (t (%zm-error "there is no local variable ~D" ,n))))))

(def-zop "SET" (args)
  (if (%zc-variable-form-p (first args))
      (%zc-var-write (%zc-var-atom (first args)) (zc-expr (second args)))
      (%zc-numbered-var (zc-expr (first args)) (zc-expr (second args)))))
(def-zop "SETG" (args) (%zc-var-write (%zc-var-atom (first args)) (zc-expr (second args)) t))
(def-zop "INC" (args) (let ((a (%zc-var-atom (first args)))) (%zc-var-write a `(1+ ,(%zc-var-read a)))))
(def-zop "DEC" (args) (let ((a (%zc-var-atom (first args)))) (%zc-var-write a `(1- ,(%zc-var-read a)))))
(def-zpred "IGRTR?" (args) (let ((a (%zc-var-atom (first args)))) `(> ,(%zc-var-write a `(1+ ,(%zc-var-read a))) ,(zc-expr (second args)))))
(def-zpred "DLESS?" (args) (let ((a (%zc-var-atom (first args)))) `(< ,(%zc-var-write a `(1- ,(%zc-var-read a))) ,(zc-expr (second args)))))
(def-zop "VALUE" (args)
  (if (%zc-variable-form-p (first args)) (%zc-var-read (%zc-var-atom (first args))) (%zc-numbered-var (zc-expr (first args)))))
(def-zpred "ASSIGNED?" (args)
  (let* ((a (%zc-var-atom (first args))) (p (zatom-zil-get a :supplied))) (if p (cdr (assoc a p)) t)))
(def-zop "PUSH" (args) `(zm-push ,(zc-expr (first args))))
(def-zop ("POP") (args) (if args `(zm-pop-table ,(zc-expr (first args))) `(zm-pop)))
(def-zop "FSTACK" (args) (declare (ignore args)) `(zm-fstack))
(def-zop "XPUSH" (args) `(progn (zm-push ,(zc-expr (first args))) 1))

;;; ---- arithmetic --------------------------------------------------------------------------------------------------------

(defun %zc-fold (op args unit)
  (cond ((null args) unit)
        ((null (cdr args)) (if (eq op '-) `(%zs (- ,(zc-expr (first args)))) (zc-expr (first args))))
        (t (let ((acc (zc-expr (first args))))
             (dolist (a (rest args) acc)
               (setq acc `(%zs (,op ,acc ,(zc-expr a)))))))))

(def-zop "+" (args) (%zc-fold '+ args 0))
(def-zop "-" (args) (%zc-fold '- args 0))
(def-zop "*" (args) (%zc-fold '* args 1))
(def-zop "/" (args) (%zc-fold '%zdiv args 1))
(def-zop "MOD" (args) (%zc-fold '%zmod args 0))
(def-zop ("BAND" "ANDB") (args) (%zc-fold 'logand args -1))
(def-zop ("BOR" "ORB") (args) (%zc-fold 'logior args 0))
(def-zop ("XORB" "BXOR") (args) (%zc-fold 'logxor args 0))
(def-zop "BCOM" (args) `(%zs (lognot ,(zc-expr (first args)))))
(def-zop ("SHIFT" "LSH") (args) `(%zs (%zshift ,(zc-expr (first args)) ,(zc-expr (second args)))))
(def-zop "ASHIFT" (args) `(%zs (ash ,(zc-expr (first args)) ,(zc-expr (second args)))))
(def-zop "RANDOM" (args) `(zm-random ,(zc-expr (first args))))
(def-zop "MIN" (args) `(min ,@(mapcar #'zc-expr args)))
(def-zop "MAX" (args) `(max ,@(mapcar #'zc-expr args)))
(def-zop "ABS" (args) `(%zs (abs ,(zc-expr (first args)))))

(defun %zdiv (a b) (when (= b 0) (%zm-error "division by zero")) (truncate a b))
(defun %zmod (a b) (when (= b 0) (%zm-error "division by zero")) (rem a b))
(defun %zshift (a n) (if (>= n 0) (ash (%zu a) n) (ash (%zu a) n)))

(defun %zc-compare (op args)
  (let ((a (gensym "A")))
    `(let ((,a ,(zc-expr (first args))))
       ,(if (cddr args)
            `(or ,@(mapcar (lambda (b) `(,op ,a ,(zc-expr b))) (rest args)))
            `(,op ,a ,(zc-expr (second args)))))))

(def-zpred ("EQUAL?" "=?" "==?" "ZERO?") (args) (if (cdr args) (%zc-compare '= args) `(= 0 ,(zc-expr (first args)))))
(def-zpred ("N=?" "N==?") (args) `(not ,(%zc-compare '= args)))
(def-zpred ("L?" "LESS?") (args) (%zc-compare '< args))
(def-zpred ("G?" "GRTR?") (args) (%zc-compare '> args))
(def-zpred "L=?" (args) (%zc-compare '<= args))
(def-zpred "G=?" (args) (%zc-compare '>= args))
(def-zpred "0?" (args) `(= 0 ,(zc-expr (first args))))
(def-zpred "1?" (args) `(= 1 ,(zc-expr (first args))))
(def-zpred "BTST" (args) (let ((b (gensym "B"))) `(let ((,b ,(zc-expr (second args)))) (= (logand ,(zc-expr (first args)) ,b) ,b))))
(def-zpred ("T?") (args) `(/= 0 ,(zc-expr (first args))))
(def-zpred ("F?") (args) `(= 0 ,(zc-expr (first args))))
(def-zpred ("ORIGINAL?" "VERIFY") (args) (declare (ignore args)) t)

;;; ---- objects, properties, tables -----------------------------------------------------------------------------------------

(defun %zc-flag (x)
  "The flag argument X: noted, so a flag used only in code gets a number."
  (let ((a (cond ((zatom-p x) x) ((and (zil-form-p x) (string= (or (%zc-form-head-name x) "") "GVAL")) (second (zobj-value x))))))
    (when (and a (not (%zc-local a)) (not (%zc-global-index a))) (%zil-note-flag a))
    (if (and a (not (%zc-local a)) (not (%zc-global-index a))) (%zc-ref a) (zc-expr x))))

(def-zop "MOVE" (args) `(zm-move ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "REMOVE" (args) `(zm-remove ,(zc-expr (first args))))
(def-zop "LOC" (args) `(zm-loc ,(zc-expr (first args))))
(def-zop "FIRST?" (args) `(zm-first ,(zc-expr (first args))))
(def-zop "NEXT?" (args) `(zm-next ,(zc-expr (first args))))
(setf (gethash "FIRST?" *zil-pred-ops*) (lambda (args) `(/= 0 (zm-first ,(zc-expr (first args))))))
(setf (gethash "NEXT?" *zil-pred-ops*) (lambda (args) `(/= 0 (zm-next ,(zc-expr (first args))))))
(def-zpred "IN?" (args) `(zm-in-p ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zpred "FSET?" (args) `(zm-fset-p ,(zc-expr (first args)) ,(%zc-flag (second args))))
(def-zop "FSET" (args) `(zm-fset ,(zc-expr (first args)) ,(%zc-flag (second args))))
(def-zop "FCLEAR" (args) `(zm-fclear ,(zc-expr (first args)) ,(%zc-flag (second args))))
(def-zop "GETP" (args) `(zm-getp ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "PUTP" (args) `(zm-putp ,(zc-expr (first args)) ,(zc-expr (second args)) ,(zc-expr (third args))))
(def-zop "GETPT" (args) `(zm-getpt ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "PTSIZE" (args) `(zm-ptsize ,(zc-expr (first args))))
(def-zop "NEXTP" (args) `(zm-nextp ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop ("GET" "NTH" "ZGET") (args) `(zm-get ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop ("PUT" "ZPUT") (args) `(zm-put ,(zc-expr (first args)) ,(zc-expr (second args)) ,(zc-expr (third args))))
(def-zop "GETB" (args) `(zm-getb2 ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "PUTB" (args) `(zm-putb2 ,(zc-expr (first args)) ,(zc-expr (second args)) ,(zc-expr (third args))))
(def-zop ("REST" "ZREST") (args) `(%zs (+ ,(zc-expr (first args)) ,(if (cdr args) (zc-expr (second args)) 1))))
(def-zop "BACK" (args) `(%zs (- ,(zc-expr (first args)) ,(if (cdr args) (zc-expr (second args)) 1))))
(def-zop "INTBL?" (args) `(zm-intbl ,@(mapcar #'zc-expr args)))
(setf (gethash "INTBL?" *zil-pred-ops*) (lambda (args) `(/= 0 (zm-intbl ,@(mapcar #'zc-expr args)))))
(def-zop "COPYT" (args) `(zm-copyt ,@(mapcar #'zc-expr args)))
(def-zop "LOWCORE" (args) (%zc-lowcore args))

(defun zm-intbl (v tbl len &optional (form #x82))
  (let* ((size (logand form #x7F)) (words (logtest form #x80)) (tbl (%zu tbl)))
    (dotimes (i len 0)
      (let ((a (+ tbl (* i size))))
        (when (= (if words (zm-getw a) (zm-getb a)) (if words v (logand v #xFF))) (return a))))))

(defun zm-copyt (from to size)
  (let ((from (%zu from)) (to (%zu to)) (n (abs size)))
    (cond ((= to 0) (dotimes (i n) (setf (aref *zmem* (+ from i)) 0)))
          ((or (< size 0) (> from to)) (dotimes (i n) (setf (aref *zmem* (+ to i)) (aref *zmem* (+ from i)))))
          (t (loop for i from (1- n) downto 0 do (setf (aref *zmem* (+ to i)) (aref *zmem* (+ from i))))))
    1))

(defun zm-pop-table (tbl)
  (let* ((n (zm-get tbl 0)) (v (zm-get tbl n))) (zm-put tbl 0 (1- n)) v))

(defparameter *zil-lowcore-fields*
  '(("ZVERSION" . 0) ("ZORKID" . 2) ("RELEASEID" . 2) ("ENDLOD" . 4) ("START" . 6) ("VOCAB" . 8) ("OBJECT" . 10)
    ("GLOBALS" . 12) ("PURBOT" . 14) ("FLAGS" . 16) ("SERIAL" . 18) ("SERI1" . 20) ("SERI2" . 22) ("FWORDS" . 24)
    ("PLENTH" . 26) ("PCHKSM" . 28) ("PCHKSUM" . 28) ("INTWRD" . 30) ("SCRWRD" . 32) ("HWRD" . 34) ("VWRD" . 36)
    ("FWRD" . 38) ("LMRG" . 40) ("RMRG" . 42) ("CLRWRD" . 44) ("TCHARS" . 46) ("CRCNT" . 48) ("TWID" . 48)
    ("CRFUNC" . 50) ("STDREV" . 50) ("CHRSET" . 52) ("EXTAB" . 54))
  "The header fields LOWCORE names, as word offsets.")

(defparameter *zil-lowcore-byte-fields*
  '(("INTID" . 30) ("INTVER" . 31) ("SCRV" . 32) ("SCRH" . 33))
  "The header fields LOWCORE names that are single bytes.")

(defun %zc-lowcore-field (name who)
  "(values offset byte-p) of the header field NAME."
  (let ((w (assoc name *zil-lowcore-fields* :test #'string=)) (b (assoc name *zil-lowcore-byte-fields* :test #'string=)))
    (cond (w (values (cdr w) nil)) (b (values (cdr b) t)) (t (%zc-error "~A: no header field ~A" who name)))))

(defun %zc-lowcore (args)
  "<LOWCORE field [value]> or <LOWCORE (field byte) [value]>: read or write a header field."
  (let* ((spec (first args)) (sub (consp spec)) (name (%zil-name-string (if sub (first spec) spec))))
    (multiple-value-bind (off byte-p) (%zc-lowcore-field name "LOWCORE")
      (let ((addr (if sub (+ off (second spec)) off)) (byte-p (or byte-p sub)))
        (if (cdr args)
            (if byte-p `(zm-putb ,addr ,(zc-expr (second args))) `(zm-putw ,addr ,(zc-expr (second args))))
            (if byte-p `(zm-getb ,addr) `(zm-getw ,addr)))))))

;;; ---- output -------------------------------------------------------------------------------------------------------------

(defun %zc-print-literal (s)
  (unless (stringp s) (%zc-error "a string expected, not ~A" (zil-unparse s)))
  `(zm-print-string ,(zil-translate-string s)))

(def-zop "PRINTI" (args) (%zc-print-literal (first args)))
(def-zop "PRINT" (args) (if (stringp (first args)) (%zc-print-literal (first args)) `(zm-print ,(zc-expr (first args)))))
(def-zop "PRINTB" (args) `(zm-printb ,(zc-expr (first args))))
(def-zop "PRINTC" (args) `(zm-printc ,(zc-expr (first args))))
(def-zop "PRINTD" (args) `(zm-printd ,(zc-expr (first args))))
(def-zop "PRINTN" (args) `(zm-printn ,(zc-expr (first args))))
(def-zop "PRINTT" (args) `(zm-printt ,@(mapcar #'zc-expr args)))
(def-zop "PRINTU" (args) `(zm-print-string (format nil "~D" (%zu ,(zc-expr (first args))))))
(def-zop "CRLF" (args) (declare (ignore args)) `(zm-crlf))
(def-zop ("BUFOUT" "HLIGHT" "COLOR" "FONT" "BEEP" "SOUND" "MOUSE-LIMIT" "MENU" "MARGIN" "WINATTR" "WINPOS" "WINSIZE"
          "PICINF" "DISPLAY" "DCLEAR" "SCROLL" "PRINTF" "CHECKU" "DIRIN" "MOUSE-INFO" "PICSET" "XPUSH" "WINGET" "WINPUT"
          "USL" "SAVE-UNDO?" "TIME")
    (args) `(progn ,@(mapcar #'zc-expr args) ,(if (member "FONT" '()) 0 1)))
(def-zop "SPLIT" (args) `(zm-split ,(zc-expr (first args))))
(def-zop "SCREEN" (args) `(zm-screen ,(zc-expr (first args))))
(def-zop "CURSET" (args) `(zm-curset ,@(mapcar #'zc-expr args)))
(def-zop "CURGET" (args) `(progn (zm-put ,(zc-expr (first args)) 0 (zmachine-cursor-row *zm*))
                                 (zm-put ,(zc-expr (first args)) 1 (zmachine-cursor-col *zm*))))
(def-zop ("ERASE" "CLEAR") (args) `(zm-erase ,(if args (zc-expr (first args)) 0)))
(def-zop "DIROUT" (args) `(zm-dirout ,@(mapcar #'zc-expr args)))

;;; TELL: each argument is matched against the TELL tokens (the game's, then CR, D, N, C, B); what is left prints as a
;;; string literal, a character, a number written as one, an object's name for 'X, or the string an expression gives.
(defun %zc-tell-match (pattern args)
  "Match the TELL token PATTERN (TOKENS . OUTPUT) against ARGS: (values output-form rest-args) or NIL."
  (let ((captures nil) (rest args))
    (dolist (tok (car pattern))
      (when (null rest) (return-from %zc-tell-match nil))
      (let ((a (first rest)))
        (cond ((and (zatom-p tok) (string= (zatom-name tok) "*")) (push a captures))
              ((zatom-p tok) (unless (eq a tok) (return-from %zc-tell-match nil)))
              ((consp tok) (unless (member a tok) (return-from %zc-tell-match nil)))
              ((zil-adecl-p tok)            ; *:STRING matches an argument written as a STRING
               (unless (zil-decl-match-p a (aref (zobj-value tok) 1)) (return-from %zc-tell-match nil))
               (push a captures))
              ((zil-form-p tok) (unless (zil-equal a tok) (return-from %zc-tell-match nil)))
              (t (return-from %zc-tell-match nil))))
      (pop rest))
    (setq captures (nreverse captures))
    (let ((names nil))
      (labels ((subst-form (x)
                 (cond ((and (zil-form-p x) (equal (%zc-form-head-name x) "LVAL"))
                        (let ((n (second (zobj-value x))))
                          (unless (member n names) (setq names (append names (list n))))
                          (or (nth (position n names) captures) x)))
                       ((zil-form-p x) (%zobj +za-form+ (mapcar #'subst-form (zobj-value x))))
                       ((consp x) (mapcar #'subst-form x))
                       (t x))))
        (values (subst-form (cdr pattern)) rest)))))

(defun %zc-tell-output-defined-p (form)
  "Whether a TELL token's output FORM calls something that exists. Infocom's games declare tokens for routines they
never define (The Lurking Horror's D ,PRSO gives <DPRINT-PRSO>); such a token is passed over for the next that matches."
  (let ((head (and (zil-form-p form) (first (zobj-value form)))))
    (or (not (zatom-p head))
        (member (zatom-name head) '("LVAL" "GVAL" "QUOTE") :test #'string=)
        (%zc-routine-index head) (gethash (zatom-name head) *zil-ops*) (%zc-macro-p head) (%zc-local head))))

(def-zop "TELL" (args)
  (let ((patterns (append (zgame-tell-tokens (%zg)) (%zil-default-tell-tokens))) (out nil))
    (loop while args
          do (let ((a (first args)))
               (if (stringp a)
                   (progn (push (%zc-print-literal a) out) (pop args))
                   (let ((matched nil))
                     (dolist (p patterns)
                       (multiple-value-bind (form rest) (%zc-tell-match p args)
                         (when (and form (%zc-tell-output-defined-p form))
                           (push (zc-expr form) out) (setq args rest matched t) (return))))
                     (unless matched
                       (pop args)
                       (push (cond ((characterp a) `(zm-printc ,(char-code a)))
                                   ((integerp a) `(zm-printn ,a))
                                   ;; 'X prints the object X's name, as <TELL D ,X>: Infocom's games use it
                                   ((and (zil-form-p a) (equal (%zc-form-head-name a) "QUOTE") (zatom-p (second (zobj-value a))))
                                    `(zm-printd ,(zc-expr (%zobj +za-form+ (list (zil-atom "GVAL") (second (zobj-value a)))))))
                                   (t `(zm-print ,(zc-expr a))))
                             out))))))
    `(progn ,@(nreverse out) 1)))

;;; ---- input, the game, calls ---------------------------------------------------------------------------------------------

(def-zop "READ" (args) `(zm-read ,(zc-expr (first args)) ,(if (cdr args) (zc-expr (second args)) 0)))
(def-zop "LEX" (args) `(zm-lex ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "INPUT" (args) `(zm-input ,@(mapcar #'zc-expr args)))
(def-zop "SAVE" (args) `(zm-save ,@(mapcar #'zc-expr args)))
(def-zop "RESTORE" (args) `(zm-restore ,@(mapcar #'zc-expr args)))
(setf (gethash "SAVE" *zil-pred-ops*) (lambda (args) `(/= 0 (zm-save ,@(mapcar #'zc-expr args)))))
(setf (gethash "RESTORE" *zil-pred-ops*) (lambda (args) `(/= 0 (zm-restore ,@(mapcar #'zc-expr args)))))
(def-zop "ISAVE" (args) (declare (ignore args)) `(zm-isave))
(def-zop "IRESTORE" (args) (declare (ignore args)) `(zm-irestore))
(def-zop "RESTART" (args) (declare (ignore args)) `(zm-restart))
(def-zop "QUIT" (args) (declare (ignore args)) `(zm-quit))
(def-zop "APPLY" (args) `(zm-apply ,@(mapcar #'zc-expr args)))
(def-zop "CALL" (args) `(zm-apply ,@(mapcar #'zc-expr args)))
(def-zop "NOOP" (args) (declare (ignore args)) 1)
(def-zop "CATCH" (args)
  (declare (ignore args))
  (unless (zcx-catch-tag *zcx*) (setf (zcx-catch-tag *zcx*) (gensym "CATCH")))
  `(%zm-catch-id ,(zcx-catch-tag *zcx*)))
(def-zop "THROW" (args) `(zm-throw ,(zc-expr (first args)) ,(zc-expr (second args))))
(def-zop "CHTYPE" (args) (zc-expr (first args)))
(def-zop ("TABLE" "LTABLE" "PTABLE" "PLTABLE" "ITABLE") (args)
  (declare (ignore args))
  (%zc-error "internal: a table form reached the table translator"))
(def-zpred "GASSIGNED?" (args) (zil-gassigned-p (%zc-var-atom (first args))))

;;; Forms evaluated when the routine is translated, as constants: tables and words written inside a routine.
(dolist (n '("TABLE" "LTABLE" "PTABLE" "PLTABLE" "ITABLE" "VOC"))
  (setf (gethash n *zil-ops*) (let ((name n)) (lambda (args) (%zc-ref (let ((*zenv* nil)) (zil-eval (%zobj +za-form+ (cons (zil-atom name) args))))))))
  (remhash n *zil-pred-ops*))

;;; ---- routines -----------------------------------------------------------------------------------------------------------

(defun %zc-params (params)
  "A routine's parameter list: (values locals lambda-list aux-bindings supplied-alist)."
  (let ((mode :required) (locals nil) (ll nil) (aux nil) (supplied nil))
    (dolist (p params)
      (if (stringp p)
          (let ((m (string-upcase p)))
            (setq mode (cond ((member m '("OPT" "OPTIONAL") :test #'string=) :optional)
                             ((member m '("AUX" "EXTRA") :test #'string=) :aux)
                             (t (%zc-error "unsupported parameter keyword ~S in a routine" p)))))
          (multiple-value-bind (atom quoted default has-default) (%zparam-name p)
            (declare (ignore quoted))
            (let ((sym (make-symbol (zatom-name atom))))
              (push (cons atom sym) locals)
              (ecase mode
                (:required (push `(,sym 0) ll))
                (:optional (let ((sp (make-symbol (format nil "~A-SUPPLIED" (zatom-name atom)))))
                             (push (cons atom sp) supplied)
                             (push (list sym (if has-default (list :default default) 0) sp) ll)))
                (:aux (push (list sym (if has-default (list :default default) 0)) aux)))))))
    (values (nreverse locals) (nreverse ll) (nreverse aux) supplied)))

(defun zil-translate-routine (r)
  "The Lisp lambda expression for the ZROUTINE R."
  (let ((*zcx* (%make-zcx r)))
    (multiple-value-bind (locals ll aux supplied) (%zc-params (zroutine-params r))
      (setf (zcx-locals *zcx*) locals (zcx-frame *zcx*) (mapcar #'cdr locals))
      (dolist (s supplied) (setf (zatom-zil-get (car s) :supplied) supplied))
      (unwind-protect
           (flet ((default (spec) (if (and (consp spec) (eq (first spec) :default)) (zc-expr (second spec)) spec)))
             ;; optional defaults are evaluated in order, each seeing the earlier parameters, as in the Z-machine
             (let* ((opt-inits (loop for (sym spec sp) in ll
                                     when sp collect `(unless ,sp (setq ,sym ,(default spec)))))
                    (aux-binds (mapcar (lambda (a) (list (first a) (default (second a)))) aux))
                    (body (zc-body (zroutine-body r)))
                    (core `(block %routine
                             (let* ,aux-binds
                               (tagbody %routine-again
                                  (return-from %routine (progn ,@body)))))))
               `(lambda (&optional ,@(mapcar (lambda (p) (if (third p) (list (first p) 0 (third p)) (list (first p) 0))) ll)
                         &rest %extra)
                  (declare (ignore %extra))
                  (let ((*zm-routine* ',(zatom-name (zroutine-name r))))
                    ,@opt-inits
                    ,(if (zcx-catch-tag *zcx*)
                         `(let ((,(zcx-catch-tag *zcx*) (list :catch))) (catch ,(zcx-catch-tag *zcx*) ,core))
                         core)))))
        (dolist (s supplied) (setf (zatom-zil-get (car s) :supplied) nil))))))

;;; <LOWCORE-TABLE field length fn> calls FN (a routine or an operation such as PRINTC) on each of LENGTH header bytes.
(def-zop "LOWCORE-TABLE" (args)
  (let* ((name (%zil-name-string (first args)))
         (off (%zc-lowcore-field name "LOWCORE-TABLE")))
    `(progn ,@(loop for i below (second args)
                    collect (%zc-form (%zform (third args) (%zform (zil-atom "GETB") 0 (+ off i)))))
            1)))
