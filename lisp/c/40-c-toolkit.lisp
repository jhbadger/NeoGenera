;;;; 40-c-toolkit.lisp -- the C Tool Kit: running and compiling programs, warnings, systems, commands.
;;;;
;;;; C-EXECUTE runs a program's main function, with its static variables initialised afresh, its standard files
;;;; bound to the Listener (or to the :INPUT and :OUTPUT given), its heap empty, and argc/argv from :ARGS.  Compiling
;;;; a string, a file or an editor buffer translates the C to Lisp and compiles that; the diagnostics of the last
;;;; compilation of each file are kept in a database that the editor's Compiler Warnings commands show.  C files
;;;; are system components (*SYSTEM-FILE-HANDLERS*), so DEFSYSTEM can build programs of C and Lisp files.

(in-package :cl)

(defvar *c-globals* (make-hash-table :test 'equal)
  "The variables with static storage of each package's C code: package name -> list of (symbol thunk desc), in order.")
(defvar *c-functions* (make-hash-table :test 'equal)
  "The C functions compiled into each package: \"PACKAGE:name\" -> (symbol nparams variadic).")

(defun %cr-define-global (sym thunk desc package)
  "Define the C variable SYM: it gets its initial value (THUNK's) now and at the start of every run of the program."
  (unless (consp desc) (setf (get sym '%c-desc) desc))
  (let* ((entries (gethash package *c-globals*)) (e (assoc sym entries)))
    (if e (setf (cadr e) thunk (caddr e) desc)
        (setf (gethash package *c-globals*) (append entries (list (list sym thunk desc))))))
  (setf (symbol-value sym) (handler-case (funcall thunk) (error () '%cundef)))
  sym)

(defun %cr-note-function (sym name nparams variadic package)
  (setf (gethash (%string-concat package ":" name) *c-functions*) (list sym nparams variadic))
  sym)

(defun c-functions (&optional (package *c-default-package*))
  "The names of the C functions compiled into PACKAGE."
  (let ((acc nil) (prefix (%string-concat (string-upcase (string package)) ":")))
    (maphash (lambda (k v) (declare (ignore v)) (when (%string-starts-with-p k prefix) (push (subseq k (length prefix)) acc))) *c-functions*)
    (sort acc #'string<)))

(defun %string-starts-with-p (s prefix) (and (>= (length s) (length prefix)) (string= s prefix :end1 (length prefix))))

;;; ---- running ------------------------------------------------------------------------------------------------

(defun %c-wrap-error (c)
  "Give errors signalled by Lisp inside a C program the C function and line."
  (when (and (not (typep c 'c-runtime-error)) *c-function*)
    (error 'c-runtime-error :message (princ-to-string c) :function *c-function* :line *c-line* :original c)))

(defun %c-argv (name args)
  (let* ((strings (cons name args)) (n (length strings)) (v (%cr-make (list :array (+ n 1) :ptr) t)) (i 0))
    (dolist (s strings) (setf (svref v i) (%cr-make-string (princ-to-string s))) (setq i (+ i 1)))
    (setf (svref v n) nil)
    (cons v 0)))

(defun c-execute (&key (package *c-default-package*) (function "main") args input output pathname-defaults init-to-zero)
  "Run the C program in PACKAGE: call its FUNCTION (main) with argc and argv made from the strings ARGS, after giving
every variable with static storage its initial value.  INPUT and OUTPUT give stdin and stdout: a stream or a file
name (by default the Listener).  PATHNAME-DEFAULTS is the directory for file names in fopen.  INIT-TO-ZERO is
accepted for compatibility (static variables always start at zero, as C says).  Returns main's value (or exit's)."
  (declare (ignore init-to-zero))
  (let* ((pkg (string-upcase (if (packagep package) (package-name package) (string package))))
         (info (gethash (%string-concat pkg ":" function) *c-functions*)))
    (unless info (error "There is no C function ~A in the package ~A (compile the program first)" function pkg))
    (let* ((globals (gethash pkg *c-globals*)) (syms (mapcar #'car globals))
           (*c-pathname-defaults* (if pathname-defaults (namestring pathname-defaults) (or *c-pathname-defaults* ""))))
      (multiple-value-bind (in out err) (%c-make-std-files input output)
        (progv syms (make-list (length syms) :initial-element '%cundef)
          (let ((*c-stdin* in) (*c-stdout* out) (*c-stderr* err) (*c-open-files* nil) (*c-heap* (make-hash-table :test 'eq))
                (*c-addresses* (make-hash-table :test 'eq)) (*c-errno* 0) (*c-atexit* nil) (*c-rand-state* 1) (*c-line* 0)
                (*c-function* nil) (*c-strtok-state* nil) (*c-jump-cells* nil) (*c-signal-handlers* nil) (status 0))
            (unwind-protect
                 (handler-bind ((error #'%c-wrap-error))
                   (dolist (g globals) (setf (symbol-value (car g)) (funcall (cadr g))))
                   (setq status
                         (catch '%c-exit
                           (let ((v (if (> (cadr info) 0)
                                        (funcall (car info) (+ 1 (length args)) (%c-argv function args))
                                        (funcall (car info)))))
                             (if (integerp v) v 0))))
                   (let ((fs *c-atexit*)) (setq *c-atexit* nil) (dolist (f fs) (catch '%c-exit (funcall (%cr-fn f))))))
              (ignore-errors (finish-output (cfile-stream out)))
              (dolist (f *c-open-files*) (ignore-errors (%clib-fclose f)))
              (when (cfile-owned in) (ignore-errors (close (cfile-stream in))))
              (when (cfile-owned out) (ignore-errors (close (cfile-stream out)))))
            status))))))

(defun c-run-string (source &rest options &key (package *c-default-package*) &allow-other-keys)
  "Compile the C SOURCE and run its main function with OPTIONS (those of C-EXECUTE); output goes to
*STANDARD-OUTPUT* unless :OUTPUT says otherwise.  Returns main's value."
  (multiple-value-bind (names errors) (c-compile-string source :package package)
    (declare (ignore names))
    (when errors (error 'c-syntax-error :message (format nil "The C program has errors:~%~A" (%c-errors-string errors))
                                        :start (c-error-start (car errors)) :end (c-error-end (car errors))))
    (let ((opts nil))
      (do ((l options (cddr l))) ((null l)) (unless (eq (car l) :package) (setq opts (list* (car l) (cadr l) opts))))
      (apply #'c-execute :package package opts))))

;;; ---- compiler warnings ----------------------------------------------------------------------------------------------

(defstruct (cwarning (:copier nil)) source start end line col message warning)

(defvar *c-compiler-warnings* nil
  "The compiler warnings database: (source . list-of-CWARNING) for each file or buffer compiled with diagnostics.")

(defun %c-record-warnings (source diagnostics)
  (setq *c-compiler-warnings* (remove source *c-compiler-warnings* :key #'car :test #'equal))
  (when diagnostics
    (setq *c-compiler-warnings*
          (append *c-compiler-warnings*
                  (list (cons source (mapcar (lambda (c) (make-cwarning :source source :start (c-error-start c) :end (c-error-end c)
                                                                       :line (c-error-line c) :col (c-error-col c)
                                                                       :message (c-error-message c) :warning (c-error-warning-p c)))
                                             (sort (copy-list diagnostics) #'< :key (lambda (c) (or (c-error-start c) 0))))))))))

(defun c-compiler-warnings (&optional source)
  "The pending C compiler diagnostics (all of them, or those of SOURCE), as CWARNINGs."
  (if source (cdr (assoc source *c-compiler-warnings* :test #'equal)) (apply #'append (mapcar #'cdr *c-compiler-warnings*))))

(defun %c-form-names (forms)
  (let ((acc nil))
    (dolist (f forms (nreverse acc))
      ;; functions, and the classes, generic functions and methods of <clos.h>
      (when (and (consp f) (member (car f) '(defun defclass defgeneric defmethod))) (pushnew (cadr f) acc)))))

(defun c-compile-string (source &key (package *c-default-package*) file (directory "") only-at (warnings-key file))
  "Compile the C SOURCE into the running world: (values names errors warnings).  NAMES are the Lisp symbols of the
functions defined; ERRORS the syntax and semantic errors (then nothing is defined); WARNINGS the warnings.  ONLY-AT
compiles just the function at that offset."
  (multiple-value-bind (forms errors warnings) (c-translate source :package package :file file :directory directory :only-at only-at)
    (%c-record-warnings (or warnings-key "C text") (append errors warnings))
    (if errors
        (values nil errors warnings)
        (progn
          (dolist (f forms) (eval f))
          (when (and (null only-at) *c-last-recorded*) (%c-forget-source (or file warnings-key "C text") package))
          (%c-commit-recorded *c-last-recorded* package (or file warnings-key "C text"))
          (values (%c-form-names forms) nil warnings)))))

(defun %c-errors-string (errors) (format nil "~{~A~^~%~}" (mapcar #'princ-to-string errors)))

;;; ---- files --------------------------------------------------------------------------------------------------------

(defun c-file-attributes (text)
  "The attribute list on the first line of TEXT, /* -*- Mode: C; Package: C-USER -*- */, as a plist (:MODE :PACKAGE)."
  (let* ((nl (or (%string-position-char text #\Newline 0) (length text))) (line (subseq text 0 nl))
         (s (search "-*-" line)) (e (and s (search "-*-" line :start2 (+ s 3)))))
    (when e
      (let ((out nil))
        (dolist (part (%split-string (subseq line (+ s 3) e) #\;) out)
          (let ((colon (%string-position-char part #\: 0)))
            (when colon
              (let ((key (string-upcase (string-trim " " (subseq part 0 colon)))) (val (string-upcase (string-trim " " (subseq part (+ colon 1))))))
                (cond ((string= key "MODE") (setf (getf out :mode) val))
                      ((string= key "PACKAGE") (setf (getf out :package) val)))))))))))

(defvar *c-file-packages* (make-hash-table :test 'equal) "The package of C files whose attribute list names none.")

(defun %c-file-package (path attrs)
  (or (getf attrs :package) (gethash (namestring path) *c-file-packages*) *c-default-package*))

(defun c-source-file-p (path)
  "True when PATH has a C file type: .c or .h."
  (let ((n (string-downcase (namestring path)))) (or (%ends-with n ".c") (%ends-with n ".h"))))

(defun c-load-file (path)
  "Compile the C file PATH into the running world.  Signals an error listing the errors, if any.  Returns the names
of the functions defined."
  (let* ((path (namestring path)) (text (%read-file-string path)) (attrs (c-file-attributes text)))
    (multiple-value-bind (names errors)
        (c-compile-string text :package (%c-file-package path attrs) :file path :directory (directory-namestring path))
      (when errors (error "C file ~A has errors:~%~A" path (%c-errors-string errors)))
      names)))

(defun c-compile-file (path &key output-file (load nil))
  "Compile the C file PATH to a compiled-code file (by default PATH with type nfasl); its functions are defined when
that file is loaded (immediately with LOAD).  Returns the output file's name."
  (let* ((path (namestring path)) (text (%read-file-string path)) (attrs (c-file-attributes text))
         (package (%c-file-package path attrs))
         (out (or output-file (namestring (make-pathname :type "nfasl" :defaults (pathname path)))))
         (lisp-file (%string-concat out ".lisp")))
    (multiple-value-bind (forms errors warnings) (c-translate text :package package :file path :directory (directory-namestring path))
      (%c-record-warnings path (append errors warnings))
      (when errors (error "C file ~A has errors:~%~A" path (%c-errors-string errors)))
      (with-open-file (o lisp-file :direction :output :if-exists :supersede :if-does-not-exist :create)
        (let ((*package* (find-package "COMMON-LISP")))
          (format o ";;; Translated from the C file ~A -- do not edit.~%" path)
          (prin1 `(c-ensure-package ,package) o) (terpri o)
          (dolist (f forms) (prin1 f o) (terpri o))))
      (unwind-protect (compile-file lisp-file :output-file out)
        (ignore-errors (delete-file lisp-file)))
      (when load (load out))
      out)))

;;; C files in systems are compiled with the C compiler
(push (list #'c-source-file-p #'c-load-file (lambda (file fasl) (c-compile-file file :output-file fasl))) *system-file-handlers*)

(c-ensure-package "C-USER")

;;; ---- Listener commands ---------------------------------------------------------------------------------------------

(define-command (execute-c-program :documentation "Run the main function of the compiled C program (Arguments: argv)")
    ((args string :prompt "Arguments" :default ""))
  (let ((status (c-execute :args (remove "" (%split-string (or args "") #\Space) :test #'string=))))
    (format t "~&; exit status ~D~%" status)))

(defun %c-compile-file-command (path)
  (let ((names (handler-case (c-load-file path)
                 (error (e) (format t "~A~%" e) nil))))
    (dolist (w (c-compiler-warnings (namestring path)))
      (when (cwarning-warning w) (format t "~A: line ~D: warning: ~A~%" (cwarning-source w) (cwarning-line w) (cwarning-message w))))
    (when names (format t "~{~A~^, ~} compiled~%" (mapcar #'symbol-name names)))))

(define-command (compile-c-file :documentation "Compile a C file into the running world") ((path pathname :prompt "C file"))
  (%c-compile-file-command path))

;;; :Compile C test.c -- the shorter spelling
(define-command (compile-c :documentation "Compile a C file into the running world") ((path pathname :prompt "C file"))
  (%c-compile-file-command path))

(define-command (show-c-functions :documentation "List the C functions compiled into C-USER") ()
  (let ((fs (c-functions)))
    (if fs (format t "~{~A~^ ~}~%" fs) (format t "No C functions are compiled.~%"))))

(define-command (show-c-warnings :documentation "List the pending C compiler diagnostics") ()
  (let ((ws (c-compiler-warnings)))
    (if ws (dolist (w ws) (format t "~A: line ~D, column ~D: ~:[~;warning: ~]~A~%" (cwarning-source w) (cwarning-line w) (cwarning-col w)
                                  (cwarning-warning w) (cwarning-message w)))
        (format t "No compiler warnings.~%"))))
