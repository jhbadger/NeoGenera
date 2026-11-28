;;;; run.lisp -- load the ANSI `ansi-test` suite and run its tests one at a time, logging each result.
;;;;
;;;; Normally started by tests/ansi/run.py (`make ansi-test`), which restarts this program after a crash or a hang.
;;;; Environment:
;;;;   NG_ANSI_DIR  the ansi-test checkout, absolute, ending in "/"
;;;;   NG_ANSI_LOG  the results file.  Each test adds "START<tab>name" before it runs and "PASS<tab>name",
;;;;                "FAIL<tab>name" or "ERROR<tab>name" after.  Tests that already have a result are skipped, so a
;;;;                restarted run resumes where the previous one stopped; the supervisor records the test that
;;;;                was running when a run died as CRASH.
;;;;   NG_ANSI_OUT  the file the failure details are appended to
;;;;   NG_ANSI_LOAD the file the load errors are written to
;;;;   NG_ANSI_ONLY when set, a comma-separated list of test-name prefixes: only those tests run (for working on one area)
;;;;
;;;; What the harness does differently from the suite's own doit.lsp, and why:
;;;; * Files are loaded by the harness's own loader (ANSI-LOAD), which merges names with *default-pathname-defaults*,
;;;;   binds *load-pathname* and *load-truename*, and survives a form that signals an error (the error is logged and the
;;;;   next form is read).  CL:LOAD is replaced by it only while the suite loads and is restored before any test runs,
;;;;   so the tests of LOAD measure the system's own LOAD.  Nothing is compiled first (the suite's default mode).
;;;; * COMMON-LISP here exports several thousand symbols beyond the standard 978, and the suite defines helpers
;;;;   (EXIT, DO-TEST, ...) in packages that use CL, which would redefine system functions.  The harness therefore makes
;;;;   the REGRESSION-TEST and CL-TEST packages itself, shadowing every CL export that is not one of the 978, so the
;;;;   suite sees the standard package.  Tests that inspect what CL exports still see the real package.
(in-package :cl-user)

(defvar *ansi-root* (pathname (or (getenv "NG_ANSI_DIR") (error "NG_ANSI_DIR is not set"))))
(defvar *ansi-system-load* #'load)
(defvar *ansi-system-exit* #'exit)
(defvar *ansi-load-errors* nil)
(defvar *aux-dir* (merge-pathnames "auxiliary/" *ansi-root*))

;;; ---- the 978 standard symbol names, read from the suite's own list ----
(defun ansi-standard-names ()
  (with-open-file (in (merge-pathnames "cl-symbol-names.lsp" *ansi-root*))
    (loop for form = (read in nil in)
          until (eq form in)
          when (and (consp form) (eq (first form) 'defparameter))
            return (eval (third form)))))

(defun ansi-make-package (name nicknames &key use-cl from)
  "Make package NAME, shadowing every CL export that is not a standard symbol.  A name that package FROM exports is
taken from FROM instead, and the names CL-TEST imports itself are left alone.  USE-CL makes it use COMMON-LISP."
  (let ((std (make-hash-table :test #'equal))
        (pkg (or (find-package name) (make-package name :nicknames nicknames :use '()))))
    (dolist (n (append (ansi-standard-names) '("QUIT" "COMPILE-AND-LOAD" "COMPILE-AND-LOAD*"))) (setf (gethash n std) t))
    (do-external-symbols (s "COMMON-LISP")
      (let ((n (symbol-name s)))
        (unless (gethash n std)
          (multiple-value-bind (other status) (and from (find-symbol n from))
            (if (eq status :external)
                (shadowing-import (list other) pkg)
                (shadow (list n) pkg))))))
    (when use-cl (use-package "COMMON-LISP" pkg))
    pkg))

;;; ---- the loader ----
(defun ansi-note-load-error (path what condition)
  (push (list (namestring path) what (handler-case (princ-to-string condition) (error () "#<unprintable condition>")))
        *ansi-load-errors*))

(defun ansi-resolve (file)
  (let ((p (merge-pathnames (pathname file) *default-pathname-defaults*)))
    (cond ((probe-file p) p)
          ((and (null (pathname-type p)) (probe-file (make-pathname :type "lsp" :defaults p)))
           (make-pathname :type "lsp" :defaults p))
          (t p))))

(defun ansi-load (file &rest keys)
  (declare (ignore keys))
  (let ((path (ansi-resolve file)))
    (unless (probe-file path)
      (ansi-note-load-error path :open "file not found")
      (return-from ansi-load nil))
    (with-open-file (in path)
      (progv '(*load-pathname* *load-truename*) (list path path)
        (let ((*package* *package*) (*readtable* *readtable*))
          (handler-bind ((warning #'muffle-warning))
            (loop
              (let ((form (handler-case (read in nil in)
                            (serious-condition (e) (ansi-note-load-error path :read e) (return)))))
                (when (eq form in) (return))
                (handler-case (eval form)
                  (serious-condition (e)
                    (ansi-note-load-error path (let ((*print-length* 3) (*print-level* 2)) (prin1-to-string form)) e))))))))))
  t)

(defun compile-and-load (pathspec &key force)
  (declare (ignore force))
  (ansi-load (if *load-pathname* (merge-pathnames (pathname pathspec) *load-pathname*) pathspec)))

(defun compile-and-load* (pathspec &key force)
  (declare (ignore force))
  (ansi-load (merge-pathnames pathspec *aux-dir*)))

;;; ---- loading the suite (mirrors init.lsp, gclload1.lsp and gclload2.lsp) ----
(defparameter *ansi-test-directories*
  '("symbols" "eval-and-compile" "data-and-control-flow" "iteration" "objects" "conditions" "cons" "arrays"
    "hash-tables" "packages" "numbers" "sequences" "structures" "types-and-classes" "strings" "characters"
    "pathnames" "files" "streams" "printer" "reader" "system-construction" "environment" "misc"))

(defun ansi-load-suite ()
  (setf *default-pathname-defaults* *ansi-root*)
  (ansi-make-package "REGRESSION-TEST" '("RTEST" "RT") :use-cl t)
  (without-package-locks
    (setf (symbol-function 'load) #'ansi-load))
  (unwind-protect
       (let ((*package* (find-package "CL-USER")))
         (ansi-load "rt-package.lsp")
         (ansi-load "rt.lsp")
         (ansi-make-package "CL-TEST" '() :from "REGRESSION-TEST")
         (ansi-load "cl-test-package.lsp")
         (let ((*package* (find-package "CL-TEST")))
           (dolist (f '("ansi-aux-macros.lsp")) (compile-and-load* f))
           (ansi-load "universe.lsp")
           (dolist (f '("random-aux.lsp" "ansi-aux.lsp")) (compile-and-load* f))
           (ansi-load "cl-symbol-names.lsp")
           (ansi-load "notes.lsp")
           (dolist (d *ansi-test-directories*)
             (let ((*default-pathname-defaults* *ansi-root*))
               (ansi-load (concatenate 'string d "/load.lsp"))))))
    (without-package-locks
      (setf (symbol-function 'load) *ansi-system-load*))
    (setf *default-pathname-defaults* *ansi-root*)))

;;; ---- running ----
(defun ansi-rt (name) (find-symbol name "REGRESSION-TEST"))

(defun ansi-done-tests (log)
  "Names (strings) of the tests that already have a result in LOG."
  (let ((done (make-hash-table :test #'equal)))
    (when (probe-file log)
      (with-open-file (in log)
        (loop for line = (read-line in nil) while line
              do (let ((tab (position #\Tab line)))
                   (when (and tab (string/= (subseq line 0 tab) "START"))
                     (setf (gethash (subseq line (1+ tab)) done) t))))))
    done))

(defun ansi-log (stream tag name)
  (format stream "~A~C~A~%" tag #\Tab name)
  (finish-output stream))

(defun ansi-healthy-p ()
  "True when a few core functions still work.  Some failing tests damage the system (ENSURE-GENERIC-FUNCTION on CAR
turns CAR into a generic function), and the tests after them would fail for that reason; the harness then exits so
that the supervisor starts a fresh image."
  (ignore-errors
    (and (not (typep #'car 'generic-function))
         (eql (car '(1 2)) 1)
         (equal (mapcar #'1+ '(1 2)) '(2 3))
         (string= (format nil "~A~S" 1 "a") "1\"a\"")
         (eql (funcall (compile nil '(lambda (x) (+ x 1))) 1) 2)
         (eq (find-symbol "CAR" "COMMON-LISP") 'car))))

(defun ansi-selected-p (name)
  (let ((only (getenv "NG_ANSI_ONLY")))
    (or (null only) (string= only "")
        (let ((bare (string-trim "|" name)) (start 0))
          (loop (let* ((comma (position #\, only :start start)) (prefix (subseq only start comma)))
                  (when (and (plusp (length prefix)) (>= (length bare) (length prefix))
                             (string-equal prefix bare :end2 (length prefix)))
                    (return t))
                  (if comma (setq start (+ comma 1)) (return nil))))))))

(defun ansi-run-tests ()
  (let* ((log (getenv "NG_ANSI_LOG"))
         (done (ansi-done-tests log))
         (cl-test (find-package "CL-TEST"))
         (entries (cdr (symbol-value (ansi-rt "*ENTRIES*"))))
         (do-entry (symbol-function (ansi-rt "DO-ENTRY")))
         (disabled (symbol-function (ansi-rt "HAS-DISABLED-NOTE")))
         (entry-name (symbol-function (ansi-rt "NAME")))
         (sandbox (merge-pathnames "sandbox/" *ansi-root*)))
    (with-open-file (out (getenv "NG_ANSI_OUT") :direction :output :if-exists :append :if-does-not-exist :create)
      (with-open-file (res log :direction :output :if-exists :append :if-does-not-exist :create)
        (dolist (entry entries)
          (let ((name (let ((*package* cl-test)) (prin1-to-string (funcall entry-name entry)))))
            (unless (or (gethash name done) (not (ansi-selected-p name)))
              (if (funcall disabled entry)
                  (ansi-log res "DISABLED" name)
                  (progn
                    (ansi-log res "START" name)
                    (let ((status
                            (handler-case
                                (let ((*package* cl-test)
                                      (*default-pathname-defaults* sandbox)
                                      (*standard-output* out))
                                  (if (funcall do-entry entry out) "PASS" "FAIL"))
                              (serious-condition (e)
                                (ignore-errors (format out "~&Test ~A signalled outside the test: ~A~%" name e))
                                "ERROR"))))
                      (ansi-log res status name)
                      (unless (or (string= status "PASS") (ansi-healthy-p))
                        (ansi-log res "DAMAGED" name)
                        (funcall *ansi-system-exit* 2))))))))))))

(let ((load-report (getenv "NG_ANSI_LOAD")))
  (ansi-load-suite)
  (when load-report
    (with-open-file (o load-report :direction :output :if-exists :supersede)
      (dolist (e (reverse *ansi-load-errors*))
        (format o "~A~C~A~C~A~%" (first e) #\Tab (second e) #\Tab (substitute #\Space #\Newline (third e))))))
  (ansi-run-tests)
  (funcall *ansi-system-exit* 0))
