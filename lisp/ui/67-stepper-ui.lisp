;;;; 67-stepper-ui.lisp -- the stepper in the window Listener, breakpoint commands, and the editor's breakpoint commands.
;;;;
;;;; (step form) or :step FORM in a window Listener evaluates FORM one function call at a time.  Before each call the stepper prints
;;;; it after an arrow (the call and its argument values, indented by depth), and waits for a key:
;;;;   Space or S   step into the function (if its source was recorded: it was defined at the Listener; else it is called as a unit)
;;;;   N            next: do this call without stepping inside it
;;;;   U            up: do the rest of the function we are in without stepping, then stop again in its caller
;;;;   X            exit: finish evaluating without any more stepping
;;;;   Q            quit: abandon the evaluation
;;;;   T            type the call in full      G  grind (pretty-print) it
;;;;   E            edit the function being called
;;;;   B            breakpoint: enter the Debugger, where STEP-FORM, STEP-VALUES and STEP-VALUE hold the call and its arguments
;;;;   ? or H       help
;;;; After a call returns, its values are printed after another arrow.
;;;;
;;;; Breakpoints (45-breakpoints.lisp): :set breakpoint FUNCTION [:action show-all|show-args|show-locals|none] [:conditional always|once|never],
;;;; :show breakpoints, :clear breakpoint FUNCTION, :clear all breakpoints [FUNCTION], and :single step in the Debugger at one.

(in-package :cl)

(defun %step-arrow (code) (utf8-from-codes (list code)))
(defun %step-indent () (make-string (* 2 (min *step-level* 20)) :initial-element #\Space))
(defun %step-brief (text &optional (n 76)) (%abbrev-string (substitute #\Space #\Newline text) n))

(defun %step-key (w key)
  "A key pressed in the window W while the stepper waits there: record the decision it stands for."
  (let* ((c (key-code key)) (m (key-mods key)) (cell (lw-step-cell w))
         (d (and (zerop m)
                 (cond ((or (eql c 32) (eql c 115) (eq c :return)) :step) ((eql c 110) :next) ((eql c 117) :up)
                       ((eql c 120) :continue) ((eql c 113) :quit) ((eql c 116) :type) ((eql c 103) :grind)
                       ((eql c 101) :edit) ((eql c 98) :breakpoint) ((or (eql c 63) (eql c 104)) :help)))))
    (when d (setf (car cell) d))
    t))

(defun %step-help (out)
  (with-style (out :dim)
    (format out "~&; Space/S step into   N next (over)   U up   X exit   Q quit   T type in full   G grind   E edit   B breakpoint   ? help~%")))

(defun %step-action (w decision form data)
  "Do one of the stepper's commands that does not continue the evaluation."
  (let ((*standard-output* (lw-stream w)) (out (lw-stream w)))
    (%fresh-line w)
    (ecase decision
      (:help (%step-help out))
      (:type (format out "~&~S~%" form))
      (:grind (let ((*print-pretty* t)) (format out "~&") (pprint form out) (terpri out)))
      (:edit (let ((name (car form)))
               (if (and *wm* (symbolp name) (edit-definition name))
                   (with-style (out :dim) (format out "; Editing ~S (the stepper is still waiting here)~%" name))
                   (with-style (out :dim) (format out "; No source recorded for ~S~%" name)))))
      (:breakpoint (let ((step-form form) (step-values data) (step-value (car data)))
                     (break "Stepper breakpoint in ~S: STEP-FORM, STEP-VALUES and STEP-VALUE are bound" (car form)))))))

(defun %step-wait (w form data)
  "Serve the window system until a key gives a decision about the call being stepped, and return it."
  (let* ((cell (list nil)) (wm (window-wm w)) (o *outside-listener*))
    (setf (lw-step-cell w) cell)
    (unwind-protect
         (let ((*standard-output* (or (first o) *standard-output*)) (*error-output* (or (second o) *error-output*))
               (*standard-input* (or (third o) *standard-input*)) (*package* (or (fourth o) *package*))
               (*current-listener* (if o (sixth o) *current-listener*)))     ; *DEBUGGER-HOOK* stays the Listener's: B enters its Debugger
           (setf (wm-busy wm) nil (wm-dirty wm) t)
           (loop
             (let ((d (car cell)))
               (cond ((member d '(:help :type :grind :edit :breakpoint))
                      (setf (car cell) nil)
                      ;; while an action runs (B opens the Debugger), keys are the window's own, not stepper commands
                      (setf (lw-step-cell w) nil)
                      (unwind-protect (%step-action w d form data) (setf (lw-step-cell w) cell))
                      (setf (wm-dirty wm) t))
                     (d (return d))))
             (when (wm-quit wm) (return :quit))
             (if *wm-script*
                 (let ((ev (wm-next-scripted-event)))
                   (unless ev (return :continue))                    ; headless: no more input, so finish without stepping
                   (wm-handle-event wm ev))
                 (wm-serve wm))))
      (setf (lw-step-cell w) nil (wm-busy wm) t (wm-dirty wm) t))))

(defun %window-step-handler (kind form data)
  (let ((w *current-listener*))
    (if (not (and w (typep w 'listener-window) (window-wm w) (or *wm-script* *wm-live*)))
        :unavailable
        (let ((out (lw-stream w)) (indent (%step-indent)))
          (%fresh-line w)
          (ecase kind
            (:call
             (write-string indent out)
             (write-string (%step-arrow #x2192) out)
             (write-string " (" out)
             (%mpresent out (car form) 'function-name (lambda (s) (write-string (%metering-function-name (car form)) s)))
             (write-string (%step-brief (format nil "~{ ~S~})" data) 70) out)
             (terpri out)
             (with-style (out :dim) (format out "~A  Space into  N next  U up  X exit  Q quit  ? help~%" indent))
             (%step-wait w form data))
            (:value
             (write-string indent out)
             (write-string (%step-arrow #x2190) out)
             (write-string " " out)
             (with-style (out :value)
               (let ((vals (with-output-to-string (v)
                             (if (null data)
                                 (write-string "no values" v)
                                 (let ((first t))
                                   (dolist (x data)
                                     (unless first (format v " ~A " (%step-arrow #x2227)))      ; the and-sign between values
                                     (prin1 x v)
                                     (setq first nil)))))))
                 (write-string (%step-brief (let ((*print-pretty* nil)) (format nil "~S => ~A" form vals))) out)))
             (terpri out)
             nil))))))

(setq *window-step-handler* #'%window-step-handler)

;;; ---- commands --------------------------------------------------------------------------------------------------------------

(define-command (step :documentation "Step through the evaluation of a form: Space steps in, N next, U up, X exit, Q quit, ? help")
    ((form expression :prompt "Form"))
  (let ((vals (multiple-value-list (step-form form #'%interactive-step-handler))))
    (format t "~&; Values: ~{~S~^, ~}~%" vals)
    (values)))

(defparameter *breakpoint-option-spec*
  '((:action :enum ("show-all" "show-args" "show-locals" "none")) (:conditional :enum ("always" "once" "never")) (:force :bool)))

(define-command (set-breakpoint :documentation "Set a breakpoint at the entry of a function: FUNCTION [:action show-args] [:conditional once]")
    ((name word :prompt "Function") (options string :default "" :prompt "Options"))
  (let* ((opts (%parse-examiner-options options *breakpoint-option-spec*))
         (sym (%resolve-symbol-arg name))
         (action (getf opts :action :show-all)))
    (set-breakpoint sym :action (if (eq action :none) nil action) :conditional (or (getf opts :conditional) :always) :force (getf opts :force))
    (format t "~&; Breakpoint set at the entry of ~S~%" sym)
    (values)))

(define-command (show-breakpoints :documentation "Show the breakpoints that are set") () (show-breakpoints))

(define-command (clear-breakpoint :documentation "Clear the breakpoint at a function") ((name word :prompt "Function"))
  (clear-breakpoint (%resolve-symbol-arg name))
  (format t "~&; Breakpoint cleared~%")
  (values))

(define-command (clear-all-breakpoints :documentation "Clear every breakpoint, or the one at the function named")
    ((name word :default "" :prompt "Function"))
  (format t "~&; ~D breakpoint~:P cleared~%" (clear-all-breakpoints (if (string= name "") nil (%resolve-symbol-arg name))))
  (values))

(define-command (single-step :documentation "In the Debugger at a breakpoint: run the function under the stepper") ()
  (single-step))

(define-presentation-command (breakpoint-set-here function-name :documentation "Set breakpoint at entry") (sym)
  (set-breakpoint sym) (format t "~&; Breakpoint set at the entry of ~S~%" sym))
(define-presentation-command (breakpoint-clear-here function-name :documentation "Clear breakpoint") (sym)
  (if (%find-breakpoint sym) (progn (clear-breakpoint sym) (format t "~&; Breakpoint cleared at ~S~%" sym)) (format t "~&; ~S has no breakpoint~%" sym)))

;;; ---- the editor ------------------------------------------------------------------------------------------------------------

(defcmd set-function-breakpoint (ed arg)
  (%read-function-name ed "Set breakpoint at the entry of"
                       (lambda (sym) (handler-case (progn (set-breakpoint sym) (ed-message* ed "Breakpoint set at the entry of ~A" (%fn-label sym)))
                                       (error (e) (ed-message* ed "~A" e))))))
(defcmd clear-function-breakpoint (ed arg)
  (%read-function-name ed "Clear the breakpoint at"
                       (lambda (sym) (handler-case (progn (clear-breakpoint sym) (ed-message* ed "Breakpoint cleared at ~A" (%fn-label sym)))
                                       (error (e) (ed-message* ed "~A" e))))))
(defcmd list-function-breakpoints (ed arg)
  (%show-text-buffer ed "*Breakpoints*" (with-output-to-string (s) (show-breakpoints s))))
