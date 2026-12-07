;;;; 40-fth-toolkit.lisp -- the Forth Tool Kit: files, the interactive loop, the FORTH package, the Listener commands.
;;;;
;;;; Forth source files have the types .fs, .fth, .4th, .forth and .fb.  Loading one interprets it in the current world
;;;; (FORTH:LOAD-FILE); they can be components of a system like any other file.  The loop FORTH:REPL reads lines from
;;;; the terminal, interprets each, and prints " ok" (or " compiled" inside a definition) like a classic Forth.

(in-package :cl)

(defun forth-source-file-p (path)
  "True when PATH has a Forth file type: .fs, .fth, .4th, .forth or .fb."
  (let ((n (string-downcase (namestring path))))
    (or (%ends-with n ".fs") (%ends-with n ".fth") (%ends-with n ".4th") (%ends-with n ".forth") (%ends-with n ".fb"))))

(defun forth-load-file (path &key (forth (forth-default)))
  "Interpret the Forth source file PATH in the world FORTH.  Returns the data stack."
  (handler-bind ((error (lambda (c) (declare (ignore c)) (%fth-reset-state forth))))
    (catch :forth-bye (%fth-included forth (namestring path))))
  (forth-stack forth))

(defun forth-call (word &rest args)
  "Push the integers ARGS, execute the Forth word named WORD and return the data stack (a list, top last)."
  (let* ((f (forth-default)) (w (%fth-find f word)))
    (unless w (%fth-throw -13 word))
    (dolist (a args) (forth-push a f))
    (handler-bind ((error (lambda (c) (declare (ignore c)) (%fth-reset-state f)))) (%fth-execute f w))
    (forth-stack f)))

(defvar *forth-prompt* "Forth> " "The Listener prompt while :Forth is running.")

(defun %forth-do-line (f line output)
  "Interpret one line typed at a Forth prompt and answer ok/compiled or the error on OUTPUT.  Returns :BYE after BYE."
  (let ((bye t))
    (catch :forth-bye
      (handler-case
          (progn (%fth-set-line f +fth-a-tib+ line)
                 (%fth-interpret f)
                 (format output "~:[ compiled~; ok~]~%" (eql (%fth-state f) 0)) (force-output output))
        (forth-error (c)
          (let ((code (forth-error-code c)))
            (cond ((member code '(-1 -56)) (when (eql code -1) (format output "~&Aborted~%")))
                  (t (format output "~&Error: ~A~%" (forth-error-message c))))
            (%fth-reset-state f) (%fth-cell! f +fth-a-state+ 0)))
        (error (c) (format output "~&Error: ~A~%" c) (%fth-reset-state f)))
      (setq bye nil))
    (when bye (%fth-reset-state f) (and t :bye))))

(defun forth-repl (&key (forth (forth-default)) (input *standard-input*) (output *standard-output*))
  "The Forth interpreter loop: read lines from INPUT, interpret them, answer on OUTPUT, until end of file or BYE."
  (let ((*standard-input* input) (*standard-output* output) (f forth))
    (%fth-with-source (f)
      (setf (fth-src-id f) 0 (fth-user f) nil (fth-line-depth f) 0 (fth-src-name f) nil)
      (%fth-cell! f +fth-a-blk+ 0)
      (loop
        (let ((line (read-line input nil nil)))
          (unless line (return))
          (when (eq (%forth-do-line f line output) :bye) (return)))))
    t))

;;; Forth files in systems are loaded from source; "compiling" one makes a compiled file that loads it
(push (list #'forth-source-file-p (lambda (path) (forth-load-file path) nil)
            (lambda (file fasl)
              (let ((lisp-file (%string-concat fasl ".lisp")))
                (with-open-file (o lisp-file :direction :output :if-exists :supersede :if-does-not-exist :create)
                  (let ((*package* (find-package "COMMON-LISP")))
                    (format o ";;; Loads the Forth file ~A.~%" file)
                    (prin1 `(forth-load-file ,(namestring file)) o) (terpri o)))
                (unwind-protect (compile-file lisp-file :output-file fasl) (ignore-errors (delete-file lisp-file))))))
      *system-file-handlers*)

;;; ---- the FORTH package: the names of the programmatic interface -----------------------------------------------------------------

(let ((p (or (find-package "FORTH") (%make-package "FORTH" nil nil))))
  (flet ((def (name fn) (let ((s (intern name p))) (setf (symbol-function s) fn) (export (list s) p))))
    (def "EVAL" #'forth-eval)
    (def "EVAL-OUTPUT" #'forth-eval-output)
    (def "LOAD-FILE" #'forth-load-file)
    (def "CALL" #'forth-call)
    (def "REPL" #'forth-repl)
    (def "MAKE-WORLD" #'forth-make-world)
    (def "DEFAULT-WORLD" #'forth-default)
    (def "RESET" #'forth-reset)
    (def "CLEAR" #'forth-clear)
    (def "STACK" #'forth-stack)
    (def "FLOAT-STACK" #'forth-float-stack)
    (def "PUSH" #'forth-push)
    (def "POP" #'forth-pop)
    (def "DEFINE" #'forth-define)))

;;; ---- Listener commands --------------------------------------------------------------------------------------------------------------

(define-command (forth :documentation "Enter the Forth interpreter: type Forth, BYE returns") ()
  (format t "NeoGenera Forth (ANS Forth); BYE returns.~%")
  (let ((w *current-listener*))
    (if w
        ;; in a Listener the lines typed afterwards go to Forth until BYE (the Listener has no standard input to read)
        (let ((f (forth-default)))
          (listener-enter-line-mode w *forth-prompt*
                                    (lambda (line)
                                      (setf (fth-src-id f) 0 (fth-user f) nil (fth-line-depth f) 0)
                                      (when (eq (%forth-do-line f line *standard-output*) :bye) :exit))))
        (forth-repl))))

(define-command (forth-eval :documentation "Interpret a line of Forth and show what it prints and the stack")
    ((line string :prompt "Forth"))
  (handler-case
      (multiple-value-bind (out stack) (forth-eval-output line)
        (write-string out)
        (format t "~&~:[~;Stack: ~{~D ~}~%~]" stack stack))
    (error (e) (format t "~&Error: ~A~%" e))))

(defun %forth-load-file-command (path)
  (handler-case (progn (forth-load-file path) (format t "~A loaded~%" path))
    (error (e) (format t "~&Error: ~A~%" e))))

(define-command (load-forth-file :documentation "Load a Forth source file into the Forth system") ((path pathname :prompt "Forth file"))
  (%forth-load-file-command path))

(define-command (compile-forth-file :documentation "Load a Forth source file into the Forth system") ((path pathname :prompt "Forth file"))
  (%forth-load-file-command path))

(define-command (show-forth-stack :documentation "Show the Forth data and floating-point stacks") ()
  (let ((f (forth-default)))
    (format t "Data stack (~D): ~{~D ~}~%" (fth-sp f) (forth-stack f))
    (when (> (fth-fsp f) 0) (format t "Floating-point stack: ~{~A ~}~%" (forth-float-stack f)))))

(define-command (show-forth-words :documentation "List the words of the Forth search order's first wordlist") ()
  (forth-eval "WORDS"))

(define-command (see-forth-word :documentation "Show how a Forth word is defined") ((name word :prompt "Word"))
  (handler-case (forth-eval (format nil "SEE ~A" name)) (error (e) (format t "~&Error: ~A~%" e))))

(define-command (reset-forth :documentation "Discard the Forth system and start a fresh one") () (forth-reset))
