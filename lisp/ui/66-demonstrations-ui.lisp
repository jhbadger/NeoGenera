;;;; 66-demonstrations-ui.lisp -- the Demonstrations Facility's commands, and the window-system demonstrations.
;;;;
;;;; Listener commands, written the way Genera's are:
;;;;   :show demonstration names                  the demonstrations available: loaded, and found in files not loaded yet
;;;;   :run demonstration NAME [options]          initializes it first if need be; options: :show instructions yes|no|ask,
;;;;                                              :specify options yes, :options (:size 10) -- values for its parameters
;;;;   :initialize demonstration NAME [:force yes]
;;;;   :show demonstration summary|instructions|background information|legal notice NAME
;;;; Every name listed is clickable (the left button runs it, the right button offers the rest).  The graphics demos (:demo) and
;;;; the games (:games) are registered as demonstrations too (see 88-window-demonstrations.lisp).

(in-package :cl)

(defparameter *demo-run-option-spec* '((:show-instructions :enum ("yes" "no" "ask")) (:specify-options :bool)))

(defun %demo-split-options (text)
  "TEXT's options before :options, and the property list that follows :options (read as Lisp) or NIL."
  (let ((p (%string-search ":options" text 0)))
    (if p
        (values (subseq text 0 p)
                (let ((rest (string-trim " " (subseq text (+ p 8))))) (if (string= rest "") nil (read-from-string rest))))
        (values text nil))))

(defun show-demonstration-names (&optional (stream *standard-output*))
  "List the demonstrations: those whose definitions are loaded (with what each does), then those in files not loaded yet."
  (multiple-value-bind (loaded unloaded) (demonstration-names)
    (fresh-line stream)
    (with-style-if-pane (stream :bold) (format stream "Loaded demonstrations:~%"))
    (if (null loaded)
        (format stream "  (none)~%")
        (dolist (n loaded)
          (let ((d (find-demonstration n :load nil)))
            (write-string "  " stream)
            (%mpresent stream n 'demonstration (lambda (s) (format s "~22A" (%dm-pretty-name d))))
            (format stream " ~A~%" (%dm-summary d)))))
    (when unloaded
      (terpri stream)
      (with-style-if-pane (stream :bold) (format stream "Not loaded yet (the definition is loaded when you first use one):~%"))
      (dolist (n unloaded)
        (write-string "  " stream)
        (%mpresent stream n 'demonstration (lambda (s) (write-string (string-capitalize n) s)))
        (terpri stream)))
    (values)))

(define-command (show-demonstration-names :documentation "List the demonstrations that can be run") ()
  (show-demonstration-names))

(define-command (run-demonstration :documentation "Run a demonstration: NAME [:show instructions no] [:specify options yes] [:options (:size 10)]")
    ((name word :prompt "Demonstration") (options string :default "" :prompt "Options"))
  (multiple-value-bind (before plist) (%demo-split-options options)
    (let ((opts (%parse-examiner-options before *demo-run-option-spec*)))
      (run-demonstration name :show-instructions (or (getf opts :show-instructions) :yes)
                              :specify-options (getf opts :specify-options) :options plist)
      (values))))

(define-command (initialize-demonstration :documentation "Do a demonstration's pre-loading now, so its first run is fast: NAME [:force yes]")
    ((name word :prompt "Demonstration") (options string :default "" :prompt "Options"))
  (let ((opts (%parse-examiner-options options '((:force :bool)))))
    (initialize-demonstration name :force (getf opts :force))
    (format t "~&; ~A is initialized~%" (%dm-pretty-name (find-demonstration name)))
    (values)))

(define-command (show-demonstration-summary :documentation "Say in one line what a demonstration does") ((name word :prompt "Demonstration"))
  (show-demonstration-summary name) (values))
(define-command (show-demonstration-instructions :documentation "Show how to use a demonstration") ((name word :prompt "Demonstration"))
  (show-demonstration-instructions name) (values))
(define-command (show-demonstration-legal-notice :documentation "Show a demonstration's copyright notices") ((name word :prompt "Demonstration"))
  (show-demonstration-legal-notice name) (values))
(define-command (show-demonstration-background-information :documentation "Show where a demonstration came from and what it shows")
    ((name word :prompt "Demonstration"))
  (show-demonstration-background-information name) (values))

(define-presentation-command (demonstration-run demonstration :documentation "Run" :default t) (name) (run-demonstration name))
(define-presentation-command (demonstration-summary demonstration :documentation "Show summary") (name) (show-demonstration-summary name))
(define-presentation-command (demonstration-instructions demonstration :documentation "Show instructions") (name) (show-demonstration-instructions name))
(define-presentation-command (demonstration-background demonstration :documentation "Show background information") (name)
  (show-demonstration-background-information name))
(define-presentation-command (demonstration-legal demonstration :documentation "Show legal notice") (name) (show-demonstration-legal-notice name))
(define-presentation-command (demonstration-initialize demonstration :documentation "Initialize") (name) (initialize-demonstration name))
