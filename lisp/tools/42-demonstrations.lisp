;;;; 42-demonstrations.lisp -- the Demonstrations Facility.
;;;;
;;;; An extensible registry of programs that show off the system, as in Genera.  A demonstration is defined with
;;;; DEFINE-DEMONSTRATION; the definition can live in a file NAME.demo that is not loaded until the demonstration is first
;;;; named, so listing the available demonstrations is always fast.  Definition files are looked for in the patterns on
;;;; *DEMONSTRATION-PATHNAMES*, then in ~/.neogenera/demos/ (or $NEOGENERA_HOME/demos/) and examples/demos/ of the source tree.
;;;;
;;;;   (define-demonstration my-toys ((size 64 '(integer 0 100)))
;;;;       (:instructions "Sit back." :required-systems '("my-toys-support") :restrictions '(:large-screen-only))
;;;;     "Show off my skills as a toymaker."
;;;;     (my-toys-driver size))
;;;;   (run-demonstration "my-toys" :options '(:size 10))
;;;;
;;;; The Listener commands are in ui/66-demonstrations-ui.lisp.

(in-package :cl)

(defvar *demonstration-pathnames* nil
  "A list of (possibly wild) pathnames searched for demonstration definition files NAME.demo, before the standard places.")

(defvar *demonstrations* nil "The demonstrations whose definitions are loaded, in the order they were defined.")

(define-presentation-type 'demonstration '(t))

(defstruct (%dm (:constructor %make-dm) (:copier nil))
  name pretty-name parameters required-systems restrictions initializer instructions background legal summary function
  (initialized nil) (file nil))

(defmethod print-object ((d %dm) stream) (format stream "#<DEMONSTRATION ~A>" (%dm-pretty-name d)))

(defun %demo-key (name) (string-upcase (if (%dm-p name) (%dm-name name) (string name))))

(defun %define-demonstration (name parameters options summary function)
  (let* ((key (%demo-key name))
         (pretty (or (getf options :pretty-name) (string-capitalize key)))
         (d (%make-dm :name key :pretty-name pretty :parameters parameters
                      :required-systems (getf options :required-systems) :restrictions (getf options :restrictions)
                      :initializer (getf options :initializer) :instructions (getf options :instructions)
                      :background (getf options :background-information) :legal (getf options :legal-notice)
                      :summary summary :function function)))
    (unless (string-equal pretty key)
      (error "The :pretty-name ~S of the demonstration ~A must be string-equal to its name" pretty key))
    (setq *demonstrations* (append (remove key *demonstrations* :key #'%dm-name :test #'string=) (list d)))
    (when (getf options :initialize) (initialize-demonstration d))
    d))

(defmacro define-demonstration (name parameters options summary &body body)
  "Define the demonstration NAME.  PARAMETERS are (variable initial-value type) lists, the variables of BODY, which is what runs.
OPTIONS is a list of keywords and values (evaluated): :PRETTY-NAME, :REQUIRED-SYSTEMS (systems to load when it is initialized),
:RESTRICTIONS (:LARGE-SCREEN-ONLY, :WINDOW-SYSTEM-ONLY; :LOCAL-SCREEN-ONLY and :LOCAL-TERMINAL-ONLY always hold here),
:INITIALIZER (a function run once, before the first run), :INSTRUCTIONS, :BACKGROUND-INFORMATION and :LEGAL-NOTICE (each a string
or a function of a stream), and :INITIALIZE (true to initialize it at once).  SUMMARY is a short string saying what it does."
  `(%define-demonstration ',name (list ,@(mapcar (lambda (p) `(list ',(car p) ,(cadr p) ,(and (cddr p) (caddr p)))) parameters))
                          (list ,@options) ,summary
                          (lambda ,(mapcar #'car parameters) ,@body)))

;;; ---- finding them -----------------------------------------------------------------------------------------------------

(defun %demo-home-directory ()
  (let ((nh (getenv "NEOGENERA_HOME")) (home (getenv "HOME")))
    (cond ((and nh (> (length nh) 0)) nh) ((and home (> (length home) 0)) (%string-concat home "/.neogenera")) (t nil))))

(defun demonstration-patterns ()
  "The patterns searched for definition files: *DEMONSTRATION-PATHNAMES*, the user's demos directory, the source tree's."
  (append (mapcar #'namestring *demonstration-pathnames*)
          (let ((h (%demo-home-directory))) (and h (list (%string-concat h "/demos/*.demo"))))
          (let ((r (source-root))) (and r (list (%string-concat r "/examples/demos/*.demo"))))))

(defun %demo-files ()
  "The definition files found, as (name . pathname-string), the first of each name winning."
  (let ((found nil))
    (dolist (pat (demonstration-patterns))
      (dolist (p (ignore-errors (directory pat)))
        (let ((n (string-upcase (pathname-name p))))
          (unless (assoc n found :test #'string=) (push (cons n (namestring p)) found)))))
    (nreverse found)))

(defun demonstration-names ()
  "Returns the names of the demonstrations as two lists of strings: those whose definitions are loaded, and those found in
definition files that have not been loaded yet."
  (let ((loaded (mapcar #'%dm-name *demonstrations*)))
    (values (sort (copy-list loaded) #'string<)
            (sort (remove-if (lambda (n) (member n loaded :test #'string=)) (mapcar #'car (%demo-files))) #'string<))))

(defun find-demonstration (name &key (load t))
  "The demonstration called NAME (a string or symbol, or a unique prefix of one), loading its definition file if it has not been
loaded; an error if there is none.  With LOAD false, NIL for one whose file has not been loaded."
  (if (%dm-p name)
      name
      (let ((key (%demo-key name)))
        (flet ((loaded (k) (find k *demonstrations* :key #'%dm-name :test #'string=)))
          (or (loaded key)
              (let ((file (cdr (assoc key (%demo-files) :test #'string=))))
                (cond ((null load) (return-from find-demonstration nil))
                      (file (load file)
                            (or (loaded key) (error "The file ~A did not define a demonstration called ~A" file key)))))
              (multiple-value-bind (l u) (demonstration-names)
                (let* ((all (append l u)) (hits (remove-if-not (lambda (n) (%starts-with n key)) all)))
                  (cond ((and hits (null (cdr hits))) (find-demonstration (car hits)))
                        (hits (error "~A is ambiguous: ~{~A~^, ~}" name hits))
                        (t (error "There is no demonstration called ~A.  The demonstrations are: ~{~A~^, ~}" name all))))))))))

;;; ---- initializing and running ---------------------------------------------------------------------------------------------

(defun initialize-demonstration (name &key force)
  "Do the pre-loading the definition of NAME asks for: load its required systems and run its initializer function, once.  With
FORCE, run the initializer again (the systems are not reloaded)."
  (let ((d (find-demonstration name)))
    (when (or force (not (%dm-initialized d)))
      (unless (%dm-initialized d)
        (dolist (sys (%dm-required-systems d))
          (unless (fboundp 'load-system) (error "The demonstration ~A needs the system ~A, but systems cannot be loaded here" (%dm-name d) sys))
          (load-system sys :verbose nil)))
      (when (%dm-initializer d) (funcall (%dm-initializer d)))
      (setf (%dm-initialized d) t))
    d))

(defun %demo-text (d what stream)
  (let ((value (ecase what (:instructions (%dm-instructions d)) (:background (%dm-background d)) (:legal (%dm-legal d))))
        (label (ecase what (:instructions "instructions") (:background "background information") (:legal "legal notice"))))
    (cond ((null value) (format stream "~&~A has no ~A.~%" (%dm-pretty-name d) label))
          ((stringp value) (format stream "~&~A~%" value))
          (t (fresh-line stream) (funcall value stream)))
    (values)))

(defun show-demonstration-summary (name &optional (stream *standard-output*))
  "Show what the demonstration NAME does, in one line."
  (let ((d (find-demonstration name)))
    (format stream "~&~A: ~A~%" (%dm-pretty-name d) (%dm-summary d))
    (values)))

(defun show-demonstration-instructions (name &optional (stream *standard-output*))
  "Show how to use the demonstration NAME."
  (%demo-text (find-demonstration name) :instructions stream))

(defun show-demonstration-background-information (name &optional (stream *standard-output*))
  "Show background on the demonstration NAME: where it came from and what it shows, which is not needed to run it."
  (%demo-text (find-demonstration name) :background stream))

(defun show-demonstration-legal-notice (name &optional (stream *standard-output*))
  "Show the copyright notices of the demonstration NAME."
  (%demo-text (find-demonstration name) :legal stream))

(defun %demo-check-restrictions (d)
  (dolist (r (%dm-restrictions d))
    (case r
      (:window-system-only
       (unless *wm* (error "The demonstration ~A runs in the window system (bin/neogenera --ui)" (%dm-pretty-name d))))
      (:large-screen-only
       (unless (and *wm* (>= (wm-cols *wm*) 100) (>= (wm-area-height *wm*) 28))
         (error "The demonstration ~A needs a large screen (at least 100 by 28 characters) in the window system" (%dm-pretty-name d)))))))

(defun %demo-parameter-values (d options specify)
  (mapcar (lambda (p)
            (destructuring-bind (var initial type) p
              (let* ((key (intern (symbol-name var) "KEYWORD"))
                     (given (member key options))
                     (value (cond (given (cadr given))
                                  (specify (%demo-ask var initial type))
                                  (t initial))))
                (when (and type (not (typep value type)))
                  (error "~S is not a valid value for ~A of the demonstration ~A: it must be of type ~S" value var (%dm-pretty-name d) type))
                value)))
          (%dm-parameters d)))

(defun %demo-ask (var initial type)
  (if (and (fboundp 'accept) (boundp '*current-listener*) (symbol-value '*current-listener*))
      (funcall 'accept (or type t) :prompt (string-capitalize (symbol-name var)) :default initial)
      (progn (format t "~&~A [~S]: " (string-capitalize (symbol-name var)) initial) (finish-output)
             (let ((line (read-line *standard-input* nil ""))) (if (string= (string-trim " " line) "") initial (read-from-string line))))))

(defun run-demonstration (name &key (show-instructions :yes) specify-options options (stream *standard-output*))
  "Run the demonstration NAME, initializing it first if it has not been.  SHOW-INSTRUCTIONS is :YES, :NO or :ASK.  OPTIONS is a
property list of values for its parameters (:SIZE 10); with SPECIFY-OPTIONS true they are asked for.  Returns what the demonstration
returns."
  (let ((d (find-demonstration name)))
    (%demo-check-restrictions d)
    (initialize-demonstration d)
    (when (and (%dm-instructions d)
               (case show-instructions (:yes t) (:ask (y-or-n-p "Show instructions for ~A? " (%dm-pretty-name d))) (t nil)))
      (%demo-text d :instructions stream))
    (apply (%dm-function d) (%demo-parameter-values d options specify-options))))

(defun %demo-replace-all (text from to)
  (let ((out nil) (start 0) (n (length from)))
    (loop (let ((p (%string-search from text start)))
            (cond (p (push (subseq text start p) out) (push to out) (setq start (+ p n)))
                  (t (push (subseq text start) out) (return)))))
    (apply #'concatenate 'string (nreverse out))))

(defun load-example (file)
  "Run the example FILE (a name under examples/ in the source tree, such as \"13-mandelbrot.lisp\"), as the demonstration
definitions in examples/demos/ do.  The paths the example uses (\"examples/pascal/factor.pas\") are made relative to the source root,
so it works from any directory."
  (let* ((root (source-root)) (path (resolve-source-path (%string-concat "examples/" file))))
    (unless (probe-file path)
      (error "The example ~A is in the NeoGenera source tree: run from there or set NG_SOURCE_ROOT (it is ~A)" file (or root "not set")))
    (let* ((text (join-lines (read-file-lines path)))
           (text (if root (%demo-replace-all text "\"examples/" (%string-concat "\"" root "/examples/")) text))
           (eof (list nil)) (result nil))
      (with-input-from-string (s text)
        (let ((*package* (find-package "COMMON-LISP-USER")))
          (loop (let ((form (read s nil eof)))
                  (when (eq form eof) (return))
                  (setq result (eval form))))))
      result)))
