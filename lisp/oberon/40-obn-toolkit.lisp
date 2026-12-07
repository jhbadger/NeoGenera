;;;; 40-obn-toolkit.lisp -- the Oberon Tool Kit: files, systems, the Listener commands.
;;;;
;;;; Oberon source files have the type .mod (or .Mod, .ob).  Compiling a file defines its modules in the running world
;;;; (OBERON-LOAD-FILE) or translates it to a compiled-code file (OBERON-COMPILE-FILE); the warnings of the last
;;;; compilation of each file are kept in a database that the editor's Compiler Warnings commands show.  Oberon files
;;;; can be components of a system (see LOAD-SYSTEM and COMPILE-SYSTEM) like any others.

(in-package :cl)

(defun oberon-file-attributes (text)
  "The attribute list on the first line of TEXT, (* -*- Mode: OBERON; Package: OBERON-USER -*- ), as a plist
(:MODE :PACKAGE), strings upper-cased."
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

(defun %oberon-file-package (attrs) (or (getf attrs :package) *oberon-package-name*))

(defun oberon-source-file-p (path)
  "True when PATH has an Oberon file type: .mod, .Mod or .ob."
  (let ((n (string-downcase (namestring path)))) (or (%ends-with n ".mod") (%ends-with n ".ob"))))

(defun oberon-load-file (path)
  "Compile the Oberon file PATH into the running world.  Signals an error listing the compiler warnings, if any.
Returns the names of the modules defined."
  (let* ((path (namestring path)) (text (%read-file-string path)) (attrs (oberon-file-attributes text)))
    (multiple-value-bind (names errors) (oberon-compile-string text :package (%oberon-file-package attrs) :file path)
      (when errors (error "Oberon file ~A has errors:~%~A" path (%oberon-errors-string errors)))
      names)))

(defun oberon-ensure-package (name)
  "Make sure that the package NAME exists (for compiled Oberon files that are loaded into a fresh world)."
  (unless (find-package name) (package-declare-with-no-superiors name))
  name)

(defun %oberon-restore-modules (source package file)
  "Register the compile-time information of the modules in SOURCE (when a compiled file is loaded into a fresh world)."
  (multiple-value-bind (forms errors modules) (oberon-translate source :package package :file file)
    (declare (ignore forms))
    (when errors (error "The Oberon source of ~A no longer compiles:~%~A" file (%oberon-errors-string errors)))
    (%oberon-commit-modules modules)
    (mapcar #'omodule-name modules)))

(defun oberon-compile-file (path &key output-file (load nil))
  "Compile the Oberon file PATH to a compiled-code file (by default PATH with type nfasl), as Compile File did; the
modules are defined when that file is loaded (immediately with LOAD).  Returns the output file's name."
  (let* ((path (namestring path)) (text (%read-file-string path)) (attrs (oberon-file-attributes text))
         (package (%oberon-file-package attrs))
         (out (or output-file (namestring (make-pathname :type "nfasl" :defaults (pathname path)))))
         (lisp-file (%string-concat out ".lisp")))
    (multiple-value-bind (forms errors modules) (oberon-translate text :package package :file path)
      (declare (ignore modules))
      (%oberon-record-warnings path errors)
      (when errors (error "Oberon file ~A has errors:~%~A" path (%oberon-errors-string errors)))
      (with-open-file (o lisp-file :direction :output :if-exists :supersede :if-does-not-exist :create)
        (let ((*package* (find-package "COMMON-LISP")))
          (format o ";;; Translated from the Oberon file ~A -- do not edit.~%" path)
          (prin1 `(oberon-ensure-package ,package) o) (terpri o)
          (prin1 `(%oberon-restore-modules ,text ,package ,path) o) (terpri o)
          (dolist (f forms) (prin1 f o) (terpri o))))
      (unwind-protect (compile-file lisp-file :output-file out)
        (ignore-errors (delete-file lisp-file)))
      (when load (load out))
      out)))

;;; Oberon files in systems are compiled with the Oberon compiler
(push (list #'oberon-source-file-p #'oberon-load-file (lambda (file fasl) (oberon-compile-file file :output-file fasl)))
      *system-file-handlers*)

;;; ---- the OBERON package: the names of the programmatic interface -----------------------------------------------------

(let ((p (or (find-package "OBERON") (%make-package "OBERON" nil nil))))
  (flet ((def (name fn) (let ((s (intern name p))) (setf (symbol-function s) fn) (export (list s) p))))
    (def "CALL" #'oberon-call)
    (def "COMPILE-STRING" #'oberon-compile-string)
    (def "COMPILE-FILE" #'oberon-compile-file)
    (def "LOAD-FILE" #'oberon-load-file)
    (def "LOAD" #'oberon-load)
    (def "FREE" #'oberon-free)
    (def "MODULES" #'oberon-modules)
    (def "COMMANDS" #'oberon-commands)
    (def "LOG-STRING" #'oberon-log-string)
    (def "CLEAR-LOG" #'oberon-clear-log)
    (def "SET-SELECTION" #'oberon-set-selection)
    (def "SET-MARKED-TEXT" #'oberon-set-marked-text)
    (def "MAKE-TEXT" #'oberon-make-text)
    (def "TEXT-STRING" #'oberon-text-string)))

;;; ---- Listener commands -------------------------------------------------------------------------------------------------

(define-command (oberon-call :documentation "Call an Oberon command: Module.Command parameters ~")
    ((line string :prompt "Command (Module.Command parameters ~)"))
  (handler-case (oberon-call line)
    (error (e) (format t "~A~%" e))))

(defun %oberon-compile-file-command (path)
  (let ((names (handler-case (oberon-load-file path)
                 (error (e) (format t "~A~%" e) nil))))
    (when names (format t "~{~A~^, ~} compiled~%" names))))

(define-command (compile-oberon-file :documentation "Compile an Oberon file into the running world") ((path pathname :prompt "Oberon file"))
  (%oberon-compile-file-command path))

(define-command (compile-oberon :documentation "Compile an Oberon file into the running world") ((path pathname :prompt "Oberon file"))
  (%oberon-compile-file-command path))

(define-command (show-oberon-modules :documentation "List the compiled Oberon modules, with their commands") ()
  (let ((ms (oberon-modules)))
    (if ms
        (dolist (m ms)
          (let ((om (oberon-find-module m)))
            (format t "~A~:[~; (a DEFINITION, implemented in Lisp)~]~:[~; (loaded)~]~@[  commands: ~{~A~^ ~}~]~%"
                    m (eq (omodule-kind om) :definition) (eq (omodule-loaded om) t) (reverse (omodule-commands om)))))
        (format t "No Oberon modules are compiled.~%"))))

(define-command (free-oberon-module :documentation "Unload an Oberon module (it is loaded again when one of its commands is called)")
    ((name word :prompt "Module"))
  (oberon-free name))

(define-command (show-oberon-log :documentation "Show what the Oberon commands have written to Oberon.Log") ()
  (write-string (oberon-log-string)))

(define-command (clear-oberon-log :documentation "Empty Oberon.Log") () (oberon-clear-log))

(define-command (show-oberon-warnings :documentation "List the pending Oberon compiler warnings") ()
  (let ((ws (oberon-compiler-warnings)))
    (if ws (dolist (w ws) (format t "~A: line ~D, column ~D: ~A~%" (owarning-source w) (owarning-line w) (owarning-col w) (owarning-message w)))
        (format t "No compiler warnings.~%"))))
