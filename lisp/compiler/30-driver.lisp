;;;; 30-driver.lisp -- COMPILE, EVAL, COMPILE-FILE, fasl LOAD and definition forms.

(in-package :cl)

;;; ---- definition forms (macros used by the compiler) ----------------------------
;;; The stage-0 evaluator implements DEFUN & co. natively; these macros give the
;;; compiler the same forms.

(defun %split-body (body)
  ;; returns (values declarations docstring forms)
  (let ((decls nil) (doc nil))
    (block nil
      (tagbody top
         (cond ((and (consp body) (consp (car body)) (eq (caar body) 'declare))
                (setq decls (cons (car body) decls)) (setq body (cdr body)) (go top))
               ((and (consp body) (stringp (car body)) (cdr body) (null doc))
                (setq doc (car body)) (setq body (cdr body)) (go top)))))
    (values (nreverse decls) doc body)))

(defun %defun (name fn)
  (%set-function-name fn name)
  (%set-symbol-function (%fn-symbol name) fn)
  name)

(defvar *record-lambda-expressions* nil)
(defun %doc-form (name indicator doc)
  "A form recording DOC under INDICATOR on the symbol NAME, or NIL when there is no docstring."
  (and doc (stringp doc) (symbolp name) (list '%put (list 'quote name) (list 'quote indicator) doc)))

(defun %with-doc (def name indicator doc &optional extras)
  "DEF followed by the forms that record documentation; DEF alone when there is nothing to add."
  (let ((docf (%doc-form name indicator doc)))
    (if (or docf extras)
        (append (list 'progn def) (if docf (list docf) nil) extras (list (list 'quote name)))
        def)))

(defmacro defun (name ll &body body)
  (multiple-value-bind (decls doc forms) (%split-body body)
    (let ((def (list '%defun (list 'quote name)
                     (list 'function
                           (list* 'lambda ll
                                  (append decls
                                          (list (list* 'block (if (consp name) (cadr name) name) forms))))))))
      (%with-doc def name '%doc-function doc
                 (if (and *record-lambda-expressions* (symbolp name))
                     (list (list '%put (list 'quote name) ''%lambda-expr (list 'quote (list* 'lambda ll body))))
                     nil)))))

(defun %defmacro-install (name fn) (%set-macro-function name fn) name)

(defmacro defmacro (name ll &body body)
  (multiple-value-bind (decls doc forms) (%split-body body)
    (let* ((whole (gensym "WHOLE")) (env (gensym "ENV"))
           (env-var (let ((p (member '&environment ll))) (and p (cadr p))))
           (ll2 (let ((acc nil) (skip nil))
                  (dolist (x ll)
                    (cond (skip (setq skip nil))
                          ((eq x '&environment) (setq skip t))
                          (t (setq acc (cons x acc)))))
                  (nreverse acc)))
           (fn-form (list 'lambda (list whole env)
                          (list 'declare (list 'ignorable env))
                          (list* 'let (if env-var (list (list env-var env)) nil)
                                 (list 'declare (list 'ignorable (or env-var env)))
                                 (list (list* 'destructuring-bind ll2 (list 'cdr whole)
                                              (append decls forms)))))))
      ;; Install at macroexpansion time so later forms in the same file can use
      ;; it.  The evaluator's native DEFMACRO is used (C destructuring) to avoid
      ;; a bootstrap cycle through DESTRUCTURING-BIND when redefining macros
      ;; such as DOLIST that the destructuring code itself uses.
      (%eval (copy-tree (list* 'defmacro name ll body)))
      (append (list 'progn (list '%put (list 'quote name) ''%macro-ll (list 'quote ll2)))
              (let ((d (%doc-form name '%doc-function doc))) (if d (list d) nil))
              (list (list '%defmacro-install (list 'quote name) (list 'function fn-form)))))))

(defun %defvar-init (name thunk has-init always)
  (%proclaim-special name)
  (when (and has-init (or always (not (boundp name))))
    (set name (funcall thunk)))
  name)

(defmacro defvar (name &optional (value nil has-value) doc)
  (%proclaim-special name)
  (%with-doc (list '%defvar-init (list 'quote name) (if has-value (list 'lambda nil value) nil) has-value nil)
             name '%doc-variable doc))

(defmacro defparameter (name value &optional doc)
  (%proclaim-special name)
  (%with-doc (list '%defvar-init (list 'quote name) (list 'lambda nil value) t t) name '%doc-variable doc))

(defun %defconstant (name value)
  (cond ((and (%constant-p name) (boundp name))
         (unless (eql (symbol-value name) value)
           (error "The constant ~S is already defined with a different value" name)))
        (t (set name value)
           (%proclaim-constant name)))
  name)

(defmacro defconstant (name value &optional doc)
  (%proclaim-special name)
  (%with-doc (list '%defconstant (list 'quote name) value) name '%doc-variable doc))

(defmacro declaim (&rest specs)
  (%declaim specs)
  (list '%declaim (list 'quote specs)))

;;; ---- compile / eval --------------------------------------------------------------

(defun %compile-root (form-or-lambda lambda-p)
  ;; returns a code object
  (let* ((*lam* nil) (env (make-aenv)))
    (if lambda-p
        (let ((lam (an-lambda nil (cadr form-or-lambda) (cddr form-or-lambda) env)))
          (sp-lambda lam)
          (gen-lambda lam))
        (let ((root (make-clam nil nil)))
          (let ((*lam* root))
            (setf (clam-body root) (sp-node (an form-or-lambda env))))
          (gen-lambda root)))))

(defun %compile-toplevel (form)
  (%code-closure (%compile-root form nil) nil))

(defun compiled-eval (form) (funcall (%compile-toplevel form)))

(defun %wrap61 (n) (- (logand (+ n 1152921504606846976) 2305843009213693951) 1152921504606846976))
(defun %fx+ (a b) "A + B for fixnums, wrapping modulo 2^61 (what the ADDFX instruction does); the toolkits' :FIXNUM mode." (%wrap61 (+ (the fixnum a) (the fixnum b))))
(defun %fx- (a b) "A - B for fixnums, wrapping modulo 2^61 (what the SUBFX instruction does); the toolkits' :FIXNUM mode." (%wrap61 (- (the fixnum a) (the fixnum b))))
(defun %fx* (a b) "A * B for fixnums, wrapping modulo 2^61 (what the MULFX instruction does); the toolkits' :FIXNUM mode." (%wrap61 (* (the fixnum a) (the fixnum b))))

(defun %index-check (value lo hi function name)
  "The zero-based offset of the subscript VALUE of an array dimension LO..HI (HI NIL: no upper bound); a subscript that is
not an integer in range is passed to FUNCTION with LO, HI and NAME, which signals the error.  The Pascal and Fortran
toolkits check every subscript through this; with literal bounds the compiler turns it into the IXCHK instruction."
  (if (and (typep value 'fixnum) (>= value lo) (or (null hi) (<= value hi))) (- value lo) (funcall function value lo hi name)))

(defun %round32 (x)
  "The real X rounded to the nearest single-precision value, as a double float (Veltkamp's splitting; no overflow check).  The ROUND32
instruction does this inline for a flonum; the Oberon toolkit's REAL arithmetic uses it."
  (let* ((x (if (typep x 'double-float) x (float x 1d0))) (c (* 536870913d0 x))) (- c (- c x))))

(defun %chk-undefined (value marker function name)
  "VALUE, unless it is MARKER (a toolkit's \"no value yet\" symbol): then FUNCTION is called with NAME to signal the error.
The C, Pascal and Fortran toolkits read every variable through this; the compiler turns a call whose last three
arguments are quoted symbols into the single CHKUNDEF instruction."
  (if (eq value marker) (funcall function name) value))

(defun %hoist-block-declarations (le)
  "LE, a lambda expression (lambda-list . body) as the evaluator keeps it for a DEFUN: its body is one (BLOCK name ...) whose leading
DECLARE forms belong to the lambda, not to the block.  Returns LE with those declarations moved in front of the block, where the compiler
reads them (parameter types and policy), or LE itself when there is nothing to move."
  (let ((body (cdr le)))
    (if (and (consp body) (null (cdr body)) (consp (car body)) (eq (caar body) 'block) (consp (cdar body)) (consp (cddar body)))
        (let ((forms (cddar body)) (decls nil))
          (do () ((not (and (consp forms) (consp (car forms)) (eq (caar forms) 'declare))))
            (setq decls (cons (car forms) decls) forms (cdr forms)))
          (if decls
              (cons (car le) (append (nreverse decls) (list (list* 'block (cadar body) forms))))
              le))
        le)))
(defun compile (name &optional definition)
  (let* ((def (or definition (and name (symbol-function name))))
         (fn (cond ((and (consp def) (eq (car def) 'lambda))
                    (%code-closure (%compile-root def t) nil))
                   ((functionp def)
                    (let ((le (%function-lambda-expression def)))
                      (if le
                          (%code-closure (%compile-root (cons 'lambda (%hoist-block-declarations le)) t) nil)
                          def)))
                   (t (error "COMPILE: cannot compile ~S" def)))))
    (when name (%set-function-name fn name) (%set-symbol-function name fn))
    (values (or fn def) nil nil)))

(defun ng-use-compiler-eval ()
  (%set-symbol-function 'eval (symbol-function 'compiled-eval))
  t)

(defun ng-use-evaluator-eval ()
  (%set-symbol-function 'eval (symbol-function '%eval))
  t)

;;; ---- disassembler ---------------------------------------------------------------------

(defun disassemble (fn)
  "Print the bytecode of FN, a function or the name of one; interpreted functions are compiled first."
  (let* ((fn (let ((f (if (symbolp fn) (symbol-function fn) fn)))
               (if (ignore-errors (%code-parts f)) f (compile nil f))))
         (parts (%code-parts fn))
         (instrs (nth 4 parts)) (consts (nth 5 parts)) (pc 0))
    (format t "~&; code ~S  nreq=~D nopt=~D rest=~S~%" (nth 0 parts) (nth 1 parts) (nth 2 parts) (nth 3 parts))
    (block nil
      (tagbody top
         (when (null instrs) (return))
         (let* ((entry (find (car instrs) *opcodes* :key #'cadr)) (n (caddr entry)))
           (format t "~&~4D  ~A" pc (string-downcase (symbol-name (car entry))))
           (dotimes (i n) (format t " ~S" (nth (+ i 1) instrs)))
           (when (and (member (car entry) '(:const :gref :gset :gfun :bind)) (aref consts (cadr instrs)))
             (format t "    ; ~S" (aref consts (cadr instrs))))
           (terpri)
           (setq pc (+ pc 1 n))
           (setq instrs (nthcdr (+ 1 n) instrs)))
         (go top)))
    nil))

;;; ---- fasl files ------------------------------------------------------------------------

(defun %code->sexp (code)
  (let ((parts (%code-parts code)))
    (list :code (nth 0 parts) (nth 1 parts) (nth 2 parts) (nth 3 parts) (nth 4 parts)
          (mapcar (lambda (c)
                    (cond ((%codep c) (list :c (%code->sexp c)))
                          ((eq c (%unsupplied)) (list :u))
                          (t (list :k c))))
                  (%vector-to-list (nth 5 parts)))
          (nth 6 parts))))

(defun %sexp->code (s)
  (%make-code (nth 1 s) (nth 2 s) (nth 3 s) (nth 4 s) (nth 5 s)
              (%list-to-vector
               (mapcar (lambda (c)
                         (case (car c)
                           (:c (%sexp->code (cadr c)))
                           (:u (%unsupplied))
                           (t (cadr c))))
                       (nth 6 s)))
              (nth 7 s)))

(defvar *fasl-header* ";;; NeoGenera fasl 1")      ; first line of the text format (compile-file :format :text)
(defconstant +fasl-first-entry+ 16 "Byte offset of the first entry of a binary fasl file.")

(defun %write-fasl-entry (stream code)
  (write-string (%readable-to-string (%code->sexp code)) stream)
  (terpri stream))

(defun %toplevel-compile-time-p (form)
  (and (consp form)
       (member (car form) '(defstruct deftype defsetf in-package defconstant defmacro declaim proclaim defclass
                            define-condition defgeneric))))

;;; Definition source tracking: (%note-definition NAME KIND FILE POSITION) is recorded for every
;;; definition form loaded from a file or compiled by COMPILE-FILE (the note is part of the fasl).
(defvar *form-pos* 0)
(defvar *compile-file-name* nil)

(defun %definition-info (form)
  "If FORM is a definition, returns (values name kind)."
  (when (and (consp form) (symbolp (car form)) (consp (cdr form)))
    (let ((kind (case (car form)
                  (defun :function) (defmacro :macro) ((defvar defparameter defconstant) :variable)
                  (defstruct :structure) (defclass :class) (defgeneric :generic) (defmethod :method)
                  (defflavor :flavor) ((defwhopper defwrapper) :method)
                  (define-condition :condition) (deftest :test) (define-command :command) (deftype :type)
                  (t nil)))
          (name (cadr form)))
      (when (and kind (consp name))
        (setq name (if (eq (car name) 'setf) name (car name))))
      (when (and kind name (or (symbolp name) (and (consp name) (eq (car name) 'setf))))
        (values (if (and (consp name) (eq (car name) 'setf)) (%fn-symbol name) name) kind)))))

(defun %note-definition (name kind file pos)
  (let ((entry (list kind file pos)))
    (%put name '%source
          (cons entry (remove-if (lambda (e) (and (eq (car e) kind) (equal (cadr e) file) (not (eq kind :method))))
                                 (get name '%source))))
    name))

(defun definition-locations (name)
  "Recorded source locations of NAME: a list of (kind file position)."
  (get (if (consp name) (%fn-symbol name) name) '%source))

(defun %compile-collecting (form emit)
  ;; compile FORM: (values code objects-it-needs); its LOAD-TIME-VALUE forms are emitted first
  (let* ((*mlf-found* nil) (*mlf-pending* nil) (code (%compile-root form nil)))
    (dolist (p (reverse *mlf-pending*)) (%compile-with-load-forms p emit))
    (values code (reverse *mlf-found*))))

(defun %compile-with-load-forms (form emit)
  ;; compile FORM and emit it, after the objects its literals need (CLHS 3.2.4.4)
  (multiple-value-bind (code found) (%compile-collecting form emit)
    (dolist (o found) (%mlf-dump o emit))
    (funcall emit code)))

(defun %mlf-dump (x emit)
  ;; emit the creation form of X (after the objects it needs, fully dumped), then its initialization form as soon as
  ;; the objects that one needs exist; if one of those is itself still being created (a cycle), the initialization
  ;; waits until that object is done
  (unless (gethash x *mlf-state*)
    (setf (gethash x *mlf-state*) :creating)
    (multiple-value-bind (creation init) (make-load-form x)
      (let ((cell (gethash x *mlf-cells*)))
        (multiple-value-bind (code found) (%compile-collecting (list 'setf (list 'symbol-value (list 'quote cell)) creation) emit)
          (dolist (o found)
            (when (eq (gethash o *mlf-state*) :creating)
              (error "COMPILE-FILE: the creation forms of ~S and ~S depend on each other" x o))
            (%mlf-dump o emit))
          (funcall emit code))
        (setf (gethash x *mlf-state*) :created)
        (when init
          (multiple-value-bind (code found) (%compile-collecting init emit)
            (dolist (o found) (unless (gethash o *mlf-state*) (%mlf-dump o emit)))
            (let ((blocker (find-if (lambda (o) (eq (gethash o *mlf-state*) :creating)) found)))
              (if blocker
                  (push code (gethash blocker *mlf-deferred*))
                  (funcall emit code)))))
        (setf (gethash x *mlf-state*) :done)
        (dolist (c (reverse (gethash x *mlf-deferred*))) (funcall emit c))
        (remhash x *mlf-deferred*)))))

(defun %process-toplevel (form emit)
  (cond ((and (consp form) (eq (car form) 'progn))
         (dolist (f (cdr form)) (%process-toplevel f emit)))
        ((and (consp form) (eq (car form) 'eval-when))
         (let ((sits (cadr form)))
           (when (memq :compile-toplevel sits) (dolist (f (cddr form)) (eval (copy-tree f))))
           (when (or (memq :load-toplevel sits) (memq :execute sits))
             (dolist (f (cddr form)) (%process-toplevel f emit)))))
        (t (when (%toplevel-compile-time-p form) (eval (copy-tree form)))
           (multiple-value-bind (name kind) (%definition-info form)
             (let ((expanded (macroexpand form)))
               (if (and (consp expanded) (eq (car expanded) 'progn) (not (eq expanded form)))
                   (%process-toplevel expanded emit)
                   (%compile-with-load-forms expanded emit))
               ;; the note is written for the ORIGINAL form: macros, structures, classes and generic
               ;; functions expand into PROGN and would otherwise lose their source location
               (when (and name *compile-file-name*)
                 (funcall emit
                          (%compile-root (list '%note-definition (list 'quote name) kind
                                               *compile-file-name* *form-pos*) nil))))))))

(defun %compile-forms (path emit)
  "Process every top-level form of the source file PATH, calling EMIT on the code object of each."
  (with-open-file (in path)
    (let ((eof (list nil)))
      (block nil
        (tagbody top
           (let ((form (read in nil eof)))
             (when (eq form eof) (return))
             (let ((*form-pos* (%last-read-start)))
               (%process-toplevel form emit)))
           (go top))))))

(defun compile-file (input-file &key output-file (verbose *compile-verbose*) (print *compile-print*) external-format
                                    ((:format fmt) :binary))
  "Compile the file INPUT-FILE (a pathname designator; a missing type means .lisp or .lsp) to OUTPUT-FILE (by default
the input with type nfasl).  Three values: the output file's truename, whether warnings were signalled, and whether
an error or a warning other than a style warning was.  :FORMAT :TEXT writes the older text fasl format."
  (declare (ignore print external-format))
  (let* ((in (let ((p (merge-pathnames input-file)))
               (cond ((probe-file p) p)
                     ((null (pathname-type p))
                      (or (probe-file (make-pathname :type "lisp" :defaults p)) (probe-file (make-pathname :type "lsp" :defaults p)) p))
                     (t p))))
         (path (if (stringp input-file) input-file (%native-namestring in)))   ; the name recorded in the fasl
         (out (%native-namestring (if output-file              ; relative to the current directory, not to INPUT-FILE's
                                      (let ((o (merge-pathnames output-file)))
                                        (if (pathname-type o) o (make-pathname :type "nfasl" :defaults o)))
                                      (compile-file-pathname in))))
         (warnings nil) (failure nil))
    (unless (probe-file in) (error 'simple-file-error :pathname input-file :format-control "COMPILE-FILE: ~A does not exist"
                                                      :format-arguments (list (namestring input-file))))
    (when verbose (format t "~&; compiling ~A~%" (namestring in)))
    (let ((*compile-file-pathname* (pathname in)) (*compile-file-truename* (truename in)))
      (handler-bind ((warning (lambda (c) (setq warnings t) (unless (typep c 'style-warning) (setq failure t)))))
        (%compile-file-1 path out fmt)))
    (when verbose (format t "~&; wrote ~A~%" out))
    (values (truename out) warnings failure)))

(defun %compile-file-1 (path output-file fmt)
  (let* ((*compiling-file* t) (*mlf-cells* (make-hash-table :test 'eq)) (*mlf-counter* 0)
         (*mlf-state* (make-hash-table :test 'eq)) (*mlf-deferred* (make-hash-table :test 'eq))
         (out (or output-file
                  (let ((p (%string-position-char (reverse path) #\. 0)))
                    (if p (%string-concat (subseq path 0 (- (length path) p 1)) ".nfasl") (%string-concat path ".nfasl")))))
         (*package* *package*) (*compile-file-name* path) (*policy* *policy*))
    (cond ((eq fmt :binary)
           (let ((entries nil))
             (%compile-forms path (lambda (code) (setq entries (cons (%fasl-encode code) entries))))
             (%fasl-write-file out (nreverse entries))))
          ((eq fmt :text)
           (with-open-file (o out :direction :output)
             (write-line *fasl-header* o)
             (%compile-forms path (lambda (code) (%write-fasl-entry o code)))))
          (t (error "COMPILE-FILE: unknown fasl format ~S (use :BINARY or :TEXT)" fmt)))
    out))

(defun %load-text-fasl (path)
  (with-open-file (s path)
    (let ((eof (list nil)) (header (read-line s nil nil)))
      (unless (and header (%starts-with header *fasl-header*))
        (error "Not a NeoGenera fasl file: ~A" path))
      (block nil
        (tagbody top
           (let ((form (read s nil eof)))
             (when (eq form eof) (return))
             (funcall (%code-closure (%sexp->code form) nil)))
           (go top))))))

(defun %binary-fasl-p (bytes)
  (and (> (length bytes) 0) (= (char-code (char bytes 0)) 127)))

(defun %map-binary-fasl (bytes fn)
  "Call FN on the code object of each entry of the binary fasl file BYTES, decoding each just before its call (an
entry may create the package that the symbols of a later one live in)."
  (let ((n (%fasl-entries bytes)) (pos +fasl-first-entry+))
    (dotimes (i n)
      (let ((r (%fasl-decode bytes pos)))
        (setq pos (cdr r))
        (funcall fn (car r))))))

(defun load-fasl (path)
  (let ((*package* *package*) (*policy* *policy*) (bytes (%fasl-read-file path)))
    (cond ((null bytes) (error "Cannot open ~A" path))
          ((%binary-fasl-p bytes)
           (%map-binary-fasl bytes (lambda (code) (funcall (%code-closure code nil)))))
          (t (%load-text-fasl path))))
  t)

(defun %dump-code (code)
  (disassemble (%code-closure code nil))
  (dolist (c (%vector-to-list (nth 5 (%code-parts code))))
    (when (%codep c) (terpri) (%dump-code c))))

(defun dump-fasl (path &optional (stream *standard-output*))
  "Print a disassembly of every top-level entry of the binary compiled-code file PATH."
  (let ((bytes (%fasl-read-file path)) (i 0))
    (unless bytes (error "Cannot open ~A" path))
    (unless (%binary-fasl-p bytes) (error "~A is not a binary fasl file" path))
    (let ((*standard-output* stream))
      (%map-binary-fasl bytes (lambda (code)
                                (format t "~&;;; entry ~D~%" i)
                                (setq i (+ i 1))
                                (%dump-code code)
                                (terpri))))
    i))

(defun %ends-with (s suffix)
  (let ((n (length suffix)) (m (length s)))
    (and (>= m n) (string= (subseq s (- m n)) suffix))))

(defun %load-forms (s path print)
  ;; evaluate the forms read from the stream S; PATH (a string or NIL) names their file for source locations
  (let ((eof (list nil)))
    (block nil
      (tagbody top
         (let ((form (read s nil eof)))
           (when (eq form eof) (return))
           (let ((pos (%last-read-start)))
             (let ((v (eval form)))
               (when path
                 (multiple-value-bind (name kind) (%definition-info form)
                   (when name (%note-definition name kind path pos))))
               (when print (format t "~&; ~S~%" v)))))
         (go top)))))

(defun load (filespec &key (verbose *load-verbose*) (print *load-print*) (if-does-not-exist t) external-format)
  "Load FILESPEC: a stream (its forms are read and evaluated), or a pathname designator naming a source file or a
compiled .nfasl file (merged with *DEFAULT-PATHNAME-DEFAULTS*; without a type, .nfasl, .lisp and .lsp are tried).
True when it was loaded; NIL when the file does not exist and IF-DOES-NOT-EXIST is NIL."
  (declare (ignore external-format))
  (let ((*package* *package*) (*readtable* *readtable*) (*policy* *policy*))
    (if (streamp filespec)
        (let ((*load-pathname* nil) (*load-truename* nil) (*compile-file-name* nil))
          (%load-forms filespec nil print)
          t)
        (let* ((p (merge-pathnames filespec))
               (found (cond ((probe-file p) p)
                            ((null (pathname-type p))
                             (some (lambda (ty) (probe-file (make-pathname :type ty :defaults p))) '("nfasl" "lisp" "lsp")))
                            (t nil))))
          (cond ((null found)
                 (if if-does-not-exist
                     (error 'simple-file-error :pathname filespec :format-control "LOAD: ~A does not exist"
                                               :format-arguments (list (namestring filespec)))
                     nil))
                (t (let* ((path (if (and (stringp filespec) (probe-file filespec)) filespec (%native-namestring found)))
                          (*load-pathname* (pathname p)) (*load-truename* (truename found)) (*compile-file-name* path))
                     (if (%ends-with path ".nfasl")
                         (load-fasl path)
                         (with-open-file (s path) (%load-forms s path print)))
                     (when verbose (format *error-output* "~&; loaded ~A~%" path))
                     t)))))))
