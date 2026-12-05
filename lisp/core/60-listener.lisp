;;;; 60-listener.lisp -- the Lisp-written Listener (REPL), line oriented.
;;;;
;;;; The text-mode precursor of the windowed Listener (lisp/ui).  Unhandled errors
;;;; enter the interactive debugger (59-debugger.lisp); :ABORT returns here.

(in-package :cl)

(defvar *ng-version* "1.1.0")
(defvar * nil)
(defvar ** nil)
(defvar *** nil)
(defvar + nil)
(defvar ++ nil)
(defvar +++ nil)
(defvar - nil)
(defvar / nil)
(defvar // nil)
(defvar /// nil)
(defvar *listener-running* nil)

(defun %package-prompt ()
  (let ((n (package-name *package*)))
    (cond ((string= n "COMMON-LISP-USER") "CL-USER")
          ((string= n "COMMON-LISP") "CL")
          (t n))))

(defun %print-values (vals)
  (if (null vals)
      (format t "~&; No values~%")
      (dolist (v vals)
        ;; pictures (images, graphs, ggplots) are drawn at the cursor where the terminal shows images (20-present.lisp)
        (unless (and (fboundp '%draw-picture-value) (funcall '%draw-picture-value v))
          (format t "~&~S~%" v)))))

(defun %listener-command (cmd)
  (case cmd
    ((:quit :q :exit) (setq *listener-running* nil) t)
    (:help (format t "~&Commands: :help  :quit  :package NAME  :apropos STRING  :time FORM~%")
           (format t "Documentation and tutorial (window system): :tutorial  :doc [TOPIC]  :search-doc WORDS~%")
           t)
    (t nil)))

(defun %listener-eval-and-print (form)
  (setq - form)
  (let ((vals (multiple-value-list (eval form))))
    (setq +++ ++ ++ + + form)
    (setq *** ** ** * * (car vals))
    (setq /// // // / / vals)
    (%print-values vals)))

(defun apropos-list (string &optional package)
  (let ((acc nil) (s (string-upcase (string string))))
    (dolist (p (if package (list (find-package package)) (list-all-packages)))
      (dolist (sym (%package-symbols p nil))
        (when (%string-search s (symbol-name sym) 0) (setq acc (cons sym acc)))))
    (sort (remove-duplicates acc) (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defun apropos (string &optional package)
  (dolist (s (apropos-list string package))
    (format t "~&~S~@[ [function]~]~@[ [variable]~]~%" s (and (fboundp s) t) (and (boundp s) t)))
  (values))

(defun %listener-step (form)
  (cond ((and (keywordp form) (%listener-command form)) nil)
        ((and (consp form) (eq (car form) :package))
         (setq *package* (find-package (cadr form))))
        ((and (consp form) (eq (car form) :apropos)) (apropos (cadr form)))
        ((and (consp form) (eq (car form) :time))
         (%time-it (lambda () (%listener-eval-and-print (cadr form)))))
        (t (%listener-eval-and-print form))))

;;; ---- the init file -----------------------------------------------------------------------------------
;;; As on Genera, a user can keep a Lisp program that runs at startup: ~/.neogenera/init.lisp (or
;;; $NEOGENERA_HOME/init.lisp).  It is loaded in CL-USER, once per process, by both the line Listener and the
;;; window system (after the saved settings, so it can override them).  An error in it is reported and startup goes
;;; on.  Opt out with the environment variable NG_NO_INIT, or --eval "(setq *init-file-enabled* nil)".

(defvar *init-file-enabled* t "When NIL, LOAD-INIT-FILE does nothing.")
(defvar *init-file-path* nil "When non-NIL, the init file to use instead of the default location.")
(defvar *init-file-loaded* nil "Set once LOAD-INIT-FILE has run in this process.")
(defvar *init-file-status* nil "What the last LOAD-INIT-FILE did: :loaded, :none, :disabled or (:error message).")

(defun init-file-path ()
  "The init file: *INIT-FILE-PATH*, else $NEOGENERA_HOME/init.lisp, else ~/.neogenera/init.lisp.  NIL without a home."
  (or *init-file-path*
      (let ((nh (getenv "NEOGENERA_HOME")) (home (getenv "HOME")))
        (cond ((and nh (> (length nh) 0)) (%string-concat nh "/init.lisp"))
              ((and home (> (length home) 0)) (%string-concat home "/.neogenera/init.lisp"))
              (t nil)))))

(defun load-init-file (&optional force)
  "Load the init file in CL-USER.  Runs once per process unless FORCE.  Never signals: an error is printed and
returned as (:error message).  Returns :loaded, :none (no such file), :disabled or :skipped (already loaded)."
  (cond ((and *init-file-loaded* (not force)) :skipped)
        ((and (not force) (or (not *init-file-enabled*) (getenv "NG_NO_INIT")))
         (setq *init-file-loaded* t *init-file-status* :disabled))
        (t
         (setq *init-file-loaded* t)
         (let ((path (init-file-path)))
           (setq *init-file-status*
                 (if (not (and path (probe-file path)))
                     :none
                     (handler-case (let ((*package* (find-package "CL-USER"))) (load path) :loaded)
                       (error (e)
                         (let ((msg (format nil "~A" e)))
                           (format t "~&Error in init file ~A: ~A~%" path msg)
                           (list :error msg))))))))))

(defun jit-status ()
  "Whether the native-code compiler is running: \"JIT on\", \"JIT off\" (NG_JIT=0), or \"JIT unavailable\" (it exists for aarch64 and x86-64 only)."
  (let ((s (%jit-state))) (cond ((null s) "JIT unavailable") ((eq s t) "JIT on") (t "JIT off"))))

(defun ng-toplevel ()
  (setq *listener-running* t)
  (when (getenv "NG_NODEBUG") (setq *debugger-enabled* nil))
  (load-init-file)
  (format t "~&NeoGenera ~A [~A] -- type :help for help, :quit to leave.~%" *ng-version* (jit-status))
  (when (and (boundp '*world-saved*) (symbol-value '*world-saved*))
    (let ((w (symbol-value '*world-saved*)))
      (format t "~&; A saved world: ~A~@[ (~A)~]~%" (namestring (car w)) (caddr w))))
  (let ((*debugger-hook* (function %listener-debugger)))
    (loop
      (when (not *listener-running*) (return))
      (format t "~&~A> " (%package-prompt))
      (finish-output)
      (%stdin-wait *standard-input*)              ; let other processes run while waiting for input
      (let ((form (handler-case (read *standard-input* nil '%eof)
                    (error (e) (format t "~&Read error: ~A~%" e) '%retry))))
        (cond ((eq form '%eof) (terpri) (return))
              ((eq form '%retry) nil)
              (t (when (fboundp '%dribble-input) (funcall '%dribble-input (prin1-to-string form)))
                 (restart-case (%listener-step form)
                   (abort () :report "Return to the Listener top level"
                     (format t "~&; Aborted~%"))))))))
  nil)
