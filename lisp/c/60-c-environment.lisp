;;;; 60-c-environment.lisp -- the C Tool Kit: the C evaluator and the commands that look at the C world.
;;;;
;;;; After the Genera C Listener (C 1.1): a line that begins with a comma in the Listener is C -- an expression (its value is
;;;; shown), a statement (it is run), or a declaration (it stays in the environment) -- evaluated in a C package whose
;;;; functions and variables it sees, with the C library.  The commands: Find C Name, Show C Callers, Edit C Definition
;;;; (M-. in C mode), Kill C Definition, Describe C Type, Create C Package, Show C Environment.
;;;;
;;;; A C evaluation is compiled as the body of a function __ng_eval in the package, in a unit that has the standard headers, the
;;;; declarations evaluated before (variables as extern, so their values are kept: a C variable is a Lisp symbol's value) and the
;;;; types of the functions and variables that the package's compiled files defined (recorded by C-COMPILE-STRING).  An
;;;; expression is wrapped in __builtin_eval_result, which stores its value and type for display.

(in-package :cl)

(defvar *c-function-types* (make-hash-table :test 'equal) "\"PACKAGE:name\" -> the type of a C function compiled into the world.")
(defvar *c-variable-types* (make-hash-table :test 'equal) "\"PACKAGE:name\" -> the type of a C variable defined or declared by compiled code.")
(defvar *c-definition-sources* (make-hash-table :test 'equal) "\"PACKAGE:name\" -> (source . offset): where a C function was compiled from.")
(defvar *c-call-graph* (make-hash-table :test 'equal) "\"PACKAGE:caller\" -> the names of the functions it calls.")
(defvar *c-eval-declarations* (make-hash-table :test 'equal) "Package name -> the declarations the evaluator keeps, newest first (texts).")
(defvar *c-eval-heap* (make-hash-table :test 'eq) "The blocks allocated by evaluated code (kept between evaluations).")
(defvar *c-eval-addresses* (make-hash-table :test 'eq))

(defparameter *c-eval-headers*
  '("stdio.h" "stdlib.h" "string.h" "ctype.h" "math.h" "time.h" "limits.h" "float.h" "stddef.h" "stdint.h" "errno.h"
    "setjmp.h" "signal.h" "locale.h" "assert.h" "stdarg.h")
  "The headers every C evaluation includes.")

(defun %c-package-name (package) (string-upcase (if (packagep package) (package-name package) (string package))))
(defun %c-key (package name) (%string-concat (%c-package-name package) ":" name))
(defun %c-key-name (key) (subseq key (+ 1 (position #\: key))))
(defun %c-key-package (key) (subseq key 0 (position #\: key)))

;;; ---- what compiled code defines -------------------------------------------------------------------------------------

(defun %c-commit-recorded (recorded package source)
  "Remember the functions and variables of a unit just compiled from SOURCE."
  (dolist (r recorded)
    (let ((key (%c-key package (cadr r))))
      (ecase (car r)
        (:function (setf (gethash key *c-function-types*) (caddr r)
                         (gethash key *c-call-graph*) (cadddr r)
                         (gethash key *c-definition-sources*) (cons source (nth 4 r))))
        (:variable (setf (gethash key *c-variable-types*) (caddr r)))))))

(defun %c-forget-source (source package)
  "Forget the definitions in PACKAGE that were compiled from SOURCE (it is being compiled again whole)."
  (let ((prefix (%string-concat (%c-package-name package) ":")) (dead nil))
    (maphash (lambda (k v) (when (and (%string-starts-with-p k prefix) (equal (car v) source)) (push k dead))) *c-definition-sources*)
    (dolist (k dead)
      (remhash k *c-definition-sources*) (remhash k *c-function-types*) (remhash k *c-call-graph*))))

(defun c-kill-definition (name &key (package *c-default-package*))
  "Remove the C function NAME of PACKAGE from the world.  Returns true if there was one."
  (let* ((key (%c-key package name)) (info (gethash key *c-functions*)))
    (when info
      (when (fboundp (car info)) (fmakunbound (car info)))
      (remhash key *c-functions*) (remhash key *c-function-types*) (remhash key *c-definition-sources*) (remhash key *c-call-graph*)
      t)))

(defun c-callers (name &key package)
  "The C functions that call NAME, as (package . caller) pairs: those of PACKAGE, or of all packages if it is NIL."
  (let ((prefix (and package (%string-concat (%c-package-name package) ":"))) (acc nil))
    (maphash (lambda (k callees)
               (when (and (or (null prefix) (%string-starts-with-p k prefix)) (member name callees :test #'string=))
                 (push (cons (%c-key-package k) (%c-key-name k)) acc)))
             *c-call-graph*)
    (sort acc (lambda (a b) (or (string< (car a) (car b)) (and (string= (car a) (car b)) (string< (cdr a) (cdr b))))))))

;;; ---- the evaluator ---------------------------------------------------------------------------------------------------

(defun %c-eval-preamble (package)
  (format nil "~{#include <~A>~%~}~{~A~%~}" *c-eval-headers* (reverse (gethash (%c-package-name package) *c-eval-declarations*))))

(defun %c-eval-env-hook (package)
  "A function that gives a unit's environment the functions and variables compiled into PACKAGE."
  (let ((prefix (%string-concat (%c-package-name package) ":")))
    (lambda (env)
      (maphash (lambda (k ty)
                 (when (%string-starts-with-p k prefix)
                   (let ((info (gethash k *c-functions*)))
                     (when info (setf (gethash (%c-key-name k) (cenv-table env)) (list :func (%c-key-name k) ty (car info) :user))))))
               *c-function-types*)
      (maphash (lambda (k ty)
                 (when (%string-starts-with-p k prefix)
                   (let ((name (%c-key-name k)))
                     (setf (gethash name (cenv-table env)) (list :var name ty :global (%cc-sym name))))))
               *c-variable-types*))))

(defun %c-eval-translate (unit package)
  "(values forms errors decls) for the evaluation unit text UNIT."
  (let ((*cc-initial-env-hook* (%c-eval-env-hook package)))
    (multiple-value-bind (forms errors warnings decls) (c-translate unit :package package)
      (declare (ignore warnings))
      (values forms errors decls))))

(defun %c-eval-errors (errors)
  (error 'c-syntax-error :message (format nil "~{~A~^~%~}" (mapcar #'c-error-message errors)) :start 0 :end 0))

(defun %c-eval-call (package)
  "Run __ng_eval of PACKAGE with the standard files bound to the Listener; the C variables keep their values."
  (let* ((info (gethash (%c-key package "__ng_eval") *c-functions*)) (out *standard-output*))
    (setq *c-eval-result* nil)
    (let ((*c-stdin* (%make-cfile :name "stdin" :reader (%c-terminal-reader) :direction :input))
          (*c-stdout* (%make-cfile :name "stdout" :stream out :direction :output))
          (*c-stderr* (%make-cfile :name "stderr" :stream *error-output* :direction :output))
          (*c-open-files* nil) (*c-heap* *c-eval-heap*) (*c-addresses* *c-eval-addresses*) (*c-errno* 0) (*c-atexit* nil)
          (*c-line* 0) (*c-function* nil) (*c-strtok-state* nil) (*c-jump-cells* nil) (*c-signal-handlers* nil))
      (unwind-protect
           (handler-bind ((error #'%c-wrap-error)) (catch '%c-exit (funcall (car info))))
        (ignore-errors (finish-output out))
        (dolist (f *c-open-files*) (ignore-errors (%clib-fclose f)))))))

(defparameter *c-declaration-words*
  '("typedef" "extern" "static" "const" "volatile" "register" "auto" "unsigned" "signed" "int" "char" "short" "long" "float" "double"
    "void" "struct" "union" "enum" "_Bool"))

(defun %c-first-word (text)
  (let ((e (or (position-if-not #'%cx-ident-char-p text) (length text)))) (subseq text 0 e)))

(defun %c-eval-declaration-p (text)
  (or (char= (char text 0) #\#) (and (member (%c-first-word text) *c-declaration-words* :test #'string=) t)))

(defun %c-eval-persistent-text (decl-node unit base)
  "The text the evaluator keeps for the declaration node DECL-NODE of UNIT: variables are kept as extern declarations."
  (let* ((specs (cnode-arg decl-node 0)) (items (cnode-arg decl-node 1)) (storage (cspecs-storage specs))
         (whole (subseq unit (max base (cnode-start decl-node)) (cnode-end decl-node))))
    (declare (ignorable base))
    (if (or (null items) (member storage '(:typedef :extern)))
        whole
        (let* ((spec-text (subseq unit (cspecs-start specs) (cspecs-end specs)))
               (static (search "static" spec-text))
               (spec-text (if static (%string-concat (subseq spec-text 0 static) (subseq spec-text (+ static 6))) spec-text)))
          (format nil "extern ~A ~{~A~^, ~};" (string-trim " " spec-text)
                  (mapcar (lambda (it) (let ((d (car it))) (subseq unit (cnode-start d) (cnode-end d)))) items))))))

(defun %c-eval-declare (text package)
  (let* ((pkg (%c-package-name package))
         (decl (if (or (char= (char text 0) #\#) (member (char text (- (length text) 1)) '(#\; #\}))) text (%string-concat text ";")))
         (preamble (%c-eval-preamble package)) (unit (%string-concat preamble decl (string #\Newline))))
    (multiple-value-bind (forms errors decls) (%c-eval-translate unit package)
      (when errors (%c-eval-errors errors))
      (when (find :function decls :key #'car)
        (error "A function cannot be defined in a C evaluation: define it in an editor buffer or file in this package, and compile it"))
      (dolist (f forms) (eval f))
      (let ((kept (if (char= (char text 0) #\#)
                      (list decl)
                      (mapcar (lambda (d) (%c-eval-persistent-text d unit (length preamble)))
                              (remove-if-not (lambda (d) (and (eq (car d) :decl) (>= (cnode-start d) (length preamble)))) decls)))))
        (dolist (k kept) (push k (gethash pkg *c-eval-declarations*))))
      (values nil nil (format nil "Declared~@[ ~A~]" (and (not (char= (char text 0) #\#)) (%c-first-word text)))))))

(defun %c-eval-attempt (body package)
  "Compile the function body BODY as __ng_eval and install it: (values errors)."
  (let ((unit (format nil "~A~%int __ng_eval(void) { ~A~%return 0; }~%" (%c-eval-preamble package) body)))
    (multiple-value-bind (forms errors) (%c-eval-translate unit package)
      (if errors
          errors
          (progn (dolist (f forms) (eval f)) nil)))))

(defun %c-eval-run (text package)
  (let* ((trimmed (string-right-trim " ;" text))
         (statement-like (or (member (char text (- (length text) 1)) '(#\; #\})) (char= (char text 0) #\{)
                             (member (%c-first-word text) '("if" "for" "while" "do" "switch" "return" "goto" "break" "continue") :test #'string=)))
         (expr-errors (%c-eval-attempt (format nil "__builtin_eval_result(~A);" trimmed) package)))
    (cond ((null expr-errors))
          (t (let ((stmt-errors (%c-eval-attempt (if statement-like text (%string-concat text ";")) package)))
               (when stmt-errors (%c-eval-errors (if statement-like stmt-errors expr-errors)))
               (setq *c-eval-result* nil))))
    (%c-eval-call package)
    (let ((r *c-eval-result*))
      (if r
          (values (car r) (cadr r) (%c-format-value (car r) (cadr r)))
          (values nil nil nil)))))

(defun %c-format-value (value ty &optional (depth 0))
  "VALUE, of the C type TY, as C would show it."
  (flet ((char-type-p (x) (and (eq (ct-kind x) :int) (eql (ct-size x) 1))))
    (cond
      ((eq value '%cundef) "<uninitialised>")
      (t (case (ct-kind ty)
           (:int (cond ((%ct-bool-p ty) (if (eql value 0) "0" (format nil "~D" value)))
                       ((and (char-type-p ty) (integerp value) (<= 32 (logand value 255) 126))
                        (format nil "~D '~A'" value (code-char (logand value 255))))
                       (t (format nil "~D" value))))
           (:float (format nil "~A" value))
           (:pointer (cond ((null value) "NULL")
                           ((and (char-type-p (ct-target ty)) (consp value))
                            (handler-case (format nil "~S" (%cr-lisp-string value)) (error () (%cr-describe-pointer value))))
                           (t (%cr-describe-pointer value))))
           (:array (if (and (char-type-p (ct-elem ty)) (simple-vector-p value))
                       (handler-case (format nil "~S" (%cr-lisp-string (cons value 0))) (error () "<char array>"))
                       (if (and (simple-vector-p value) (< depth 2))
                           (format nil "{~{~A~^, ~}}"
                                   (let ((n (min 8 (max 0 (- (length value) 1)))))
                                     (append (loop for i below n collect (%c-format-value (svref value i) (ct-elem ty) (+ depth 1)))
                                             (when (> (- (length value) 1) 8) (list "...")))))
                           "<array>")))
           ((:struct :union)
            (if (and (simple-vector-p value) (< depth 2))
                (format nil "{~{~A~^, ~}}"
                        (let ((i 0))
                          (mapcar (lambda (f) (setq i (+ i 1))
                                    (format nil "~A = ~A" (cfield-name f) (%c-format-value (svref value i) (cfield-type f) (+ depth 1))))
                                  (ct-fields ty))))
                (format nil "<~(~A~) ~A>" (ct-kind ty) (or (ct-tag ty) ""))))
           (t (format nil "~A" value)))))))

(defun c-eval (text &key (package *c-default-package*))
  "Evaluate the C TEXT in PACKAGE (see the C Tool Kit manual): an expression, a statement or a declaration.  Returns
(values value type text-of-value); the last two are NIL if there is no value to show."
  (let ((text (string-trim '(#\Space #\Tab #\Newline) text)))
    (when (and (> (length text) 0) (char= (char text 0) #\,)) (setq text (string-left-trim " " (subseq text 1))))
    (when (string= text "") (error "There is no C to evaluate"))
    (c-ensure-package package)
    (if (%c-eval-declaration-p text) (%c-eval-declare text package) (%c-eval-run text package))))

(defun c-eval-and-print (text &key (package *c-default-package*))
  "C-EVAL, showing the value on its own line, as the Listener does for a line that begins with a comma."
  (multiple-value-bind (value type shown) (c-eval text :package package)
    (declare (ignore value))
    (when shown
      (fresh-line)
      (format t "~A~%" shown)
      (setq *c-last-eval-type* type))
    (values)))

(defvar *c-last-eval-type* nil "The C type of the last value the evaluator showed.")

;;; ---- types ---------------------------------------------------------------------------------------------------------------

(defun %c-describe-type-lines (ty)
  (case (ct-kind ty)
    ((:struct :union)
     (cons (format nil "~(~A~) ~A: ~D byte~:P~:[ (incomplete)~;~]" (ct-kind ty) (or (ct-tag ty) "<anonymous>") (or (ct-size ty) 0) (ct-complete ty))
           (mapcar (lambda (f) (format nil "  ~A ~A  (offset ~D, ~D byte~:P~@[, ~D-bit field~])" (%ct-describe (cfield-type f)) (cfield-name f)
                                       (or (cfield-offset f) 0) (or (ct-size (cfield-type f)) 0) (cfield-bits f)))
                   (ct-fields ty))))
    (:int (list (format nil "~A: ~D byte~:P, ~:[unsigned~;signed~] integer" (%ct-describe ty) (ct-size ty) (ct-signed ty))))
    (:float (list (format nil "~A: ~D byte~:P, floating point" (%ct-describe ty) (ct-size ty))))
    (:pointer (list (format nil "~A: a pointer to ~A" (%ct-describe ty) (%ct-describe (ct-target ty)))))
    (:array (list (format nil "~A: an array of ~A of ~A" (%ct-describe ty) (or (ct-count ty) "unknown number") (%ct-describe (ct-elem ty)))))
    (:function (list (%ct-describe ty)))
    (t (list (%ct-describe ty)))))

(defun c-describe-type (type-name &key (package *c-default-package*))
  "The lines describing the C type named by the text TYPE-NAME (`struct tm', `unsigned long', `char *'): printed, and returned as a list."
  (c-ensure-package package)
  (let ((errors (%c-eval-attempt (format nil "__builtin_describe_type(~A);" type-name) package)))
    (when errors (%c-eval-errors errors))
    (%c-eval-call package)
    (let ((ty (cadr *c-eval-result*)))
      (unless ty (error "~A is not a C type" type-name))
      (%c-describe-type-lines ty))))

;;; ---- finding names ---------------------------------------------------------------------------------------------------------

(defun c-find-names (substring &key package (type :all))
  "The C names containing SUBSTRING: a list of (name kind description package).  PACKAGE NIL means all."
  (let ((acc nil) (prefix (and package (%string-concat (%c-package-name package) ":"))) (s (string-downcase substring)))
    (flet ((hit (name) (search s (string-downcase name))))
      (when (member type '(:all :function))
        (maphash (lambda (k info) (declare (ignore info))
                   (when (and (or (null prefix) (%string-starts-with-p k prefix)) (hit (%c-key-name k)) (not (string= (%c-key-name k) "__ng_eval")))
                     (let ((ty (gethash k *c-function-types*)))
                       (push (list (%c-key-name k) :function (if ty (%ct-describe ty) "") (%c-key-package k)) acc))))
                 *c-functions*)
        (maphash (lambda (name fn) (declare (ignore fn))
                   (when (and (hit name) (not (%string-starts-with-p name "__"))) (push (list name :function "C library" "") acc)))
                 *c-library*))
      (when (member type '(:all :variable))
        (maphash (lambda (k ty)
                   (when (and (or (null prefix) (%string-starts-with-p k prefix)) (hit (%c-key-name k)))
                     (push (list (%c-key-name k) :variable (%ct-describe ty) (%c-key-package k)) acc)))
                 *c-variable-types*)
        (maphash (lambda (name sym) (declare (ignore sym)) (when (hit name) (push (list name :variable "C library" "") acc))) *c-library-variables*)))
    (sort acc (lambda (a b) (string< (car a) (car b))))))

;;; ---- editing a definition -----------------------------------------------------------------------------------------------------

(defun %c-definition-offset (path name recorded)
  "Where in the file PATH the C function NAME is defined now (RECORDED is where it was when compiled)."
  (or (ignore-errors
       (with-open-file (s path)
         (let ((text (make-string (file-length s))))
           (let ((n (read-sequence text s)))
             (let ((d (find-if (lambda (d) (and (eq (car d) :function) (equal (%cy-declarator-name (cnode-arg d 1)) name)))
                               (c-parse (subseq text 0 n) :file path :directory (path-directory path)))))
               (and d (cnode-start d)))))))
      recorded))

(defun c-edit-definition (name &key (package *c-default-package*) (wm *wm*))
  "Open the editor on the definition of the C function NAME, from the file or buffer it was compiled from."
  (let ((src (gethash (%c-key package name) *c-definition-sources*)))
    (unless src (error "No source is recorded for the C function ~A in ~A" name (%c-package-name package)))
    (let ((where (car src)))
      (cond ((and (stringp where) (probe-file where))
             (open-editor wm :file where :position (%c-definition-offset where name (cdr src))))
            (t (let* ((ed (find-editor-window wm))
                      (b (and ed (find where (ed-buffers ed) :key (lambda (x) (or (buffer-file x) (buffer-name x))) :test #'equal))))
                 (unless b (error "The source of ~A, ~A, is not available" name where))
                 (ed-switch-to-buffer ed b)
                 (let ((d (find-if (lambda (d) (and (eq (car d) :function) (equal (%cy-declarator-name (cnode-arg d 1)) name))) (c-buffer-parse b))))
                   (%c-goto b (if d (cnode-start d) (cdr src))))
                 ed))))))

(defun %c-name-at (b)
  "The identifier at or just before point."
  (let* ((text (buf-current-line b)) (c (point-col b)) (s c) (e c))
    (loop (when (or (<= s 0) (not (%cx-ident-char-p (char text (- s 1))))) (return)) (setq s (- s 1)))
    (loop (when (or (>= e (length text)) (not (%cx-ident-char-p (char text e)))) (return)) (setq e (+ e 1)))
    (and (> e s) (subseq text s e))))

(defcmd edit-c-definition (ed arg)
  ;; M-.: the definition of the function named at point, in this buffer or wherever it was compiled from
  (with-b (b ed)
    (let ((word (%c-name-at b)))
      (unless word (error "Point is not on a name"))
      (let ((d (find-if (lambda (d) (and (eq (car d) :function) (equal (%cy-declarator-name (cnode-arg d 1)) word))) (c-buffer-parse b))))
        (cond (d (push-mark ed) (%c-goto b (cnode-start d)) (ed-message* ed "~A" word))
              (t (let ((src (gethash (%c-key (%c-buffer-package b) word) *c-definition-sources*)))
                   (cond ((null src) (ed-message* ed "No definition of ~A is known" word))
                         ((and (stringp (car src)) (probe-file (car src)))
                          (push-mark ed)
                          (let ((nb (ed-visit-file ed (car src))))
                            (%c-goto nb (%c-definition-offset (car src) word (cdr src)))
                            (ed-message* ed "~A" (car src))))
                         (t (let ((nb (find (car src) (ed-buffers ed) :key (lambda (x) (or (buffer-file x) (buffer-name x))) :test #'equal)))
                              (if nb
                                  (progn (push-mark ed) (ed-switch-to-buffer ed nb) (%c-goto nb (cdr src)) (ed-message* ed "~A" (car src)))
                                  (ed-message* ed "The source of ~A, ~A, is not available" word (car src)))))))))))))

(defcmd kill-c-definition (ed arg)
  ;; removes the definition at point from the world and from the buffer (C-y brings the text back)
  (with-b (b ed)
    (unless (%c-buffer-p b) (error "Kill C Definition is available only in C buffers"))
    (let ((d (%c-definition-at b (point-offset b))))
      (unless d (error "There is no definition here"))
      (let ((name (%c-definition-name d)))
        (%pascal-kill-range ed b (cnode-start d) (cnode-end d))
        (ed-message* ed "~A killed~:[ (it was not in the world)~;~]" name (c-kill-definition name :package (%c-buffer-package b)))))))

(define-key *c-mode-map* "M-." 'edit-c-definition)

;;; ---- listener commands -------------------------------------------------------------------------------------------------------

(define-command (evaluate-c :documentation "Evaluate a C expression, statement or declaration (a line beginning with a comma does the same)")
    ((text string :prompt "C"))
  (c-eval-and-print text))

(define-command (find-c-name :documentation "List the C functions and variables whose names contain a string (Package: all; Type: all, function or variable)")
    ((substring word :prompt "Substring") (package word :default "") (type word :default "all"))
  (let* ((hits (c-find-names substring :package (if (string= package "") nil package)
                                       :type (let ((k (find (string-upcase type) '(:all :function :variable) :key #'symbol-name :test #'string=)))
                                               (or k (error "The type is all, function or variable, not ~A" type))))))
    (if hits
        (dolist (h hits)
          (format t "~A  ~(~A~)~@[  ~A~]~:[~;  [~A]~]~%" (first h) (second h) (and (string/= (third h) "") (third h)) (string/= (fourth h) "") (fourth h)))
        (format t "No C name contains ~A.~%" substring))))

(define-command (show-c-callers :documentation "List the C functions that call a function")
    ((name word :prompt "Function") (package word :default ""))
  (let ((hits (c-callers name :package (if (string= package "") nil package))))
    (if hits
        (dolist (h hits) (format t "~A  [~A]~%" (cdr h) (car h)))
        (format t "No compiled C function is known to call ~A.~%" name))))

(define-command (edit-c-definition :documentation "Edit the source of a C function") ((name word :prompt "Function") (package word :default ""))
  (c-edit-definition name :package (if (string= package "") *c-default-package* package)))

(define-command (kill-c-definition :documentation "Remove a C function from the world") ((name word :prompt "Function") (package word :default ""))
  (if (c-kill-definition name :package (if (string= package "") *c-default-package* package))
      (format t "~A killed.~%" name)
      (format t "There is no C function ~A.~%" name)))

(define-command (describe-c-type :documentation "Describe a C type: struct tm, unsigned long, char *") ((type string :prompt "Type"))
  (format t "~{~A~%~}" (c-describe-type type)))

(define-command (create-c-package :documentation "Create a package for C code") ((name word :prompt "Package"))
  (c-ensure-package (string-upcase name))
  (format t "Package ~A.~%" (string-upcase name)))

(define-command (show-c-environment :documentation "List what the C evaluator keeps in a package: declarations, functions, variables")
    ((package word :default ""))
  (let* ((pkg (if (string= package "") *c-default-package* package)) (decls (reverse (gethash (%c-package-name pkg) *c-eval-declarations*))))
    (format t "Package ~A~%" (%c-package-name pkg))
    (format t "Declarations:~%~{  ~A~%~}" (or decls (list "(none)")))
    (let ((fs (c-functions pkg)))
      (format t "Functions: ~:[(none)~;~:*~{~A~^ ~}~]~%" (remove "__ng_eval" fs :test #'string=)))
    (let ((vs nil) (prefix (%string-concat (%c-package-name pkg) ":")))
      (maphash (lambda (k ty) (declare (ignore ty)) (when (%string-starts-with-p k prefix) (push (%c-key-name k) vs))) *c-variable-types*)
      (format t "Variables: ~:[(none)~;~:*~{~A~^ ~}~]~%" (sort vs #'string<)))))
