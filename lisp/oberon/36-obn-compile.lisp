;;;; 36-obn-compile.lisp -- the Oberon Tool Kit: compiling into the running world, loading modules, calling commands.
;;;;
;;;; A compiled module is registered under its name.  Like the Oberon System, the Tool Kit loads a module (which runs its
;;;; body, and first loads the modules it imports) when a command in it is first called; recompiling a module makes it
;;;; unloaded again.  A command is an exported parameterless procedure; it is called with the command line as its input
;;;; text, as Oberon.Par.text, with Oberon.Par.pos after the command's name (see OBERON-CALL).

(in-package :cl)

(defstruct (owarning (:copier nil)) source start end line col message)

(defvar *oberon-compiler-warnings* nil
  "The compiler warnings database: (source . list-of-OWARNING) for each file or buffer compiled with errors.")

(defun %oberon-record-warnings (source errors)
  (setq *oberon-compiler-warnings* (remove source *oberon-compiler-warnings* :key #'car :test #'equal))
  (when errors
    (setq *oberon-compiler-warnings*
          (append *oberon-compiler-warnings*
                  (list (cons source (mapcar (lambda (c) (make-owarning :source source :start (oberon-error-start c) :end (oberon-error-end c)
                                                                       :line (oberon-error-line c) :col (oberon-error-col c)
                                                                       :message (oberon-error-message c)))
                                             errors)))))))

(defun oberon-compiler-warnings (&optional source)
  "The pending compiler warnings (all of them, or those of SOURCE), as OWARNINGs."
  (if source (cdr (assoc source *oberon-compiler-warnings* :test #'equal)) (apply #'append (mapcar #'cdr *oberon-compiler-warnings*))))

(defun oberon-modules ()
  "The names of the compiled Oberon modules, sorted."
  (let ((acc nil)) (maphash (lambda (k m) (declare (ignore m)) (push k acc)) *oberon-modules*) (sort acc #'string<)))

(defun %oberon-commit-modules (modules)
  (dolist (m modules) (setf (gethash (omodule-name m) *oberon-modules*) m)))

(defun %oberon-errors-string (errors)
  (format nil "~{~A~^~%~}" (mapcar #'princ-to-string errors)))

(defun oberon-compile-string (source &key (package *oberon-package-name*) file (warnings-key file))
  "Compile the Oberon SOURCE into the running world: (values names errors).  NAMES are the modules defined (not yet
loaded); ERRORS the syntax and semantic errors (then nothing is defined)."
  (multiple-value-bind (forms errors modules) (oberon-translate source :package package :file file)
    (%oberon-record-warnings (or warnings-key "Oberon text") errors)
    (if errors
        (values nil errors)
        (progn
          (%oberon-commit-modules modules)
          (dolist (f forms) (eval f))
          (values (mapcar #'omodule-name modules) nil)))))

(defun oberon-load (name)
  "Load the compiled module NAME (a string): load the modules it imports, then run its body.  Returns the OMODULE."
  (let ((m (oberon-find-module name)))
    (unless m (error "The Oberon module ~A is not compiled" name))
    (cond
      ((eq (omodule-loaded m) t))
      ((eq (omodule-loaded m) :loading) (error "The Oberon modules ~A import each other in a cycle" name))
      (t
       (setf (omodule-loaded m) :loading)
       (let ((ok nil))
         (unwind-protect
              (progn
                (dolist (i (omodule-imports m)) (oberon-load i))
                (unless (omodule-body-sym m) (error "The Oberon module ~A has no code (its compilation failed)" name))
                (let ((*oberon-line* 0)) (funcall (omodule-body-sym m)))
                (setq ok t))
           (setf (omodule-loaded m) (and ok t))))))
    m))

(defun oberon-free (name)
  "Unload the module NAME (it is loaded again, running its body, when one of its commands is next called)."
  (let ((m (oberon-find-module name)))
    (when (and m (eq (omodule-kind m) :module)) (setf (omodule-loaded m) nil))
    nil))

(defun oberon-remove-module (name)
  "Forget the compiled module NAME."
  (remhash name *oberon-modules*) nil)

(defun oberon-commands (&optional module)
  "The commands (exported parameterless procedures) of MODULE, or of every compiled module, as \"Module.Command\" strings."
  (let ((acc nil))
    (maphash (lambda (k m) (when (and (eq (omodule-kind m) :module) (or (null module) (string= module k)))
                             (dolist (c (omodule-commands m)) (push (%string-concat k "." c) acc))))
             *oberon-modules*)
    (sort acc #'string<)))

(defun %oberon-wrap-error (c)
  "Give errors signalled by Lisp inside an Oberon command the module and line being executed."
  (when (and (not (typep c 'oberon-runtime-error)) (> *oberon-line* 0))
    (let* ((pos *oberon-line*) (k (floor pos 1000000)))
      (error 'oberon-runtime-error :message (princ-to-string c)
                                   :module (and (< k (length *oberon-module-names*)) (aref *oberon-module-names* k))
                                   :line (mod pos 1000000) :original c))))

(defun %oberon-split-command (line)
  "(values module command start) for the command line LINE: the first word, split at its last dot, and the position
after that word."
  (let* ((s (string-left-trim '(#\Space #\Tab #\Newline) line))
         (skip (- (length line) (length s)))
         (e (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\~))) s) (length s)))
         (word (subseq s 0 e))
         (dot (position #\. word :from-end t)))
    (unless dot (error "~S is not a command: write Module.Command" word))
    (values (subseq word 0 dot) (subseq word (+ dot 1)) (+ skip e))))

(defun oberon-call (line &key text)
  "Call the Oberon command named at the start of LINE, \"Module.Command parameters ~\", as a click on it would: the
module is loaded if need be, Oberon.Par.text is the text of LINE (or TEXT, a string that contains the command line) and
Oberon.Par.pos the position just after the command's name.  Output written to Oberon.Log appears on *STANDARD-OUTPUT*.
Returns NIL."
  (multiple-value-bind (mod cmd start) (%oberon-split-command line)
    (let ((m (oberon-load mod)))
      (let ((p (gethash cmd (omodule-exports m))))
        (unless (and p (eq (car p) :proc) (null (oproc-params (cadr p))) (null (oproc-result (cadr p))))
          (error "~A.~A is not a command (an exported procedure without parameters)" mod cmd)))
      (%oberon-set-par (or text line) start)
      (let ((*oberon-line* 0))
        (handler-bind ((error #'%oberon-wrap-error))
          (funcall (oproc-sym (cadr (gethash cmd (omodule-exports m)))))))
      nil)))

(defun oberon-run-string (source command &key (package *oberon-package-name*))
  "Compile the Oberon SOURCE and call COMMAND (see OBERON-CALL) with output to *STANDARD-OUTPUT*; returns the module names."
  (multiple-value-bind (names errors) (oberon-compile-string source :package package)
    (when errors (error "The Oberon text has errors:~%~A" (%oberon-errors-string errors)))
    (oberon-call command)
    names))

(package-declare-with-no-superiors "OBERON-USER")
