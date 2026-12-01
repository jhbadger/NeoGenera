;;;; 45-breakpoints.lisp -- breakpoints at function entry, and single stepping from them.
;;;;
;;;; Genera's Debugger sets breakpoints at a PC of compiled code.  There is no PC-level access here, so a breakpoint is at a function's
;;;; ENTRY: when the function is called the breakpoint shows what you asked (:ACTION) if its condition holds (:CONDITIONAL), then
;;;; enters the Debugger with BREAK.  Two ways forward: CONTINUE runs the call at full speed; the SINGLE-STEP restart (the
;;;; :Single Step command) runs it under the stepper, one function call at a time, if the function's source was recorded
;;;; (it was defined at the Listener).
;;;;
;;;;   (set-breakpoint 'fact :conditional :once :action :show-args)
;;;;   (show-breakpoints) (clear-breakpoint 'fact) (clear-all-breakpoints)
;;;;
;;;; As in Genera, do not set breakpoints in system functions: other parts of the system call them.

(in-package :cl)

(defvar *breakpoints* nil "The breakpoints set, newest first.")
(defvar *breakpoint-handler* nil
  "When non-NIL, a function of (breakpoint arguments) called when a breakpoint is taken, instead of showing and entering the Debugger.")

(defvar step-form nil "While the stepper is in a breakpoint: the form about to be evaluated.")
(defvar step-values nil "While the stepper is in a breakpoint: the argument values of the call, or the returned values.")
(defvar step-value nil "While the stepper is in a breakpoint: the first of STEP-VALUES.")

(defstruct (%bp (:constructor %make-bp) (:copier nil)) name action conditional (hits 0) original)

(defmethod print-object ((b %bp) stream) (format stream "#<BREAKPOINT ~S>" (%bp-name b)))

(defun %find-breakpoint (name) (find name *breakpoints* :key #'%bp-name))

(defun %breakpoint-taken-p (bp args)
  (let ((c (%bp-conditional bp)))
    (cond ((eq c :always) t)
          ((eq c :never) nil)
          ((eq c :once) (zerop (%bp-hits bp)))
          ((functionp c) (and (apply c args) t))
          (t t))))

(defun %bp-lambda-list (name)
  (let ((lexpr (and (symbolp name) (get name '%lambda-expr)))) (and lexpr (cadr lexpr))))

(defun %breakpoint-show (bp args)
  (let ((name (%bp-name bp)) (action (%bp-action bp)))
    (cond ((functionp action) (apply action args))
          ((null action) nil)
          (t (format t "~&; Breakpoint in ~S: (~S~{ ~S~})~%" name name args)
             (when (member action '(:show-all :show-locals))
               (let ((vars (%ll-all-vars (%bp-lambda-list name))))
                 (if vars
                     (do ((v vars (cdr v)) (a args (cdr a))) ((null v)) (format t ";   ~S = ~S~%" (car v) (car a)))
                     (when (eq action :show-locals) (format t ";   (the names of its variables are not recorded)~%")))))))))

(defun %breakpoint-stop (bp args)
  "What a breakpoint does when it is taken: show it, enter the Debugger; continuing runs the function, SINGLE-STEP steps it."
  (let ((name (%bp-name bp)) (orig (%bp-original bp)))
    (%breakpoint-show bp args)
    (restart-case (progn (break "Breakpoint in ~S" name) (apply orig args))
      (single-step () :report (lambda (s) (format s "Single step through ~S" name))
        (step-function-call name args)))))

(defun %breakpoint-wrapper (name orig)
  (lambda (&rest args)
    (let ((bp (%find-breakpoint name)))
      (if (and bp (%breakpoint-taken-p bp args))
          (progn (setf (%bp-hits bp) (+ 1 (%bp-hits bp)))
                 (funcall (or *breakpoint-handler* #'%breakpoint-stop) bp args))
          (apply orig args)))))

(defun set-breakpoint (name &key (action :show-all) (conditional :always) force)
  "Set a breakpoint at the entry of the function NAME.  ACTION is :SHOW-ALL (arguments and variables), :SHOW-ARGS, :SHOW-LOCALS, NIL, or a
function of the arguments.  CONDITIONAL is :ALWAYS, :ONCE (only the first call), :NEVER, or a function of the arguments that says whether to
stop.  System functions are refused unless FORCE.  Setting one again changes its action and condition."
  (unless (and (symbolp name) (fboundp name) (not (macro-function name)))
    (error "~S is not a function that can have a breakpoint" name))
  (unless (member action '(:show-all :show-args :show-locals nil))
    (unless (functionp action) (error "The action ~S must be :show-all, :show-args, :show-locals, NIL or a function" action)))
  (unless (or (functionp conditional) (member conditional '(:always :never :once)))
    (error "The condition ~S must be :always, :never, :once or a function" conditional))
  (when (and *system-functions* (gethash name *system-functions*) (not force))
    (error "~S is a system function: a breakpoint there could be hit by the system itself.  Use :force t if you mean it" name))
  (let ((bp (%find-breakpoint name)))
    (cond (bp (setf (%bp-action bp) action (%bp-conditional bp) conditional (%bp-hits bp) 0))
          (t (let ((orig (symbol-function name)))
               (setq bp (%make-bp :name name :action action :conditional conditional :original orig))
               (%put name '%breakpoint-original orig)
               (%set-symbol-function name (%breakpoint-wrapper name orig))
               (push bp *breakpoints*))))
    bp))

(defun clear-breakpoint (name)
  "Clear the breakpoint at the function NAME."
  (let ((bp (%find-breakpoint name)))
    (unless bp (error "There is no breakpoint at ~S" name))
    (%set-symbol-function name (%bp-original bp))
    (%put name '%breakpoint-original nil)
    (setq *breakpoints* (remove bp *breakpoints*))
    name))

(defun clear-all-breakpoints (&optional name)
  "Clear every breakpoint, or only the one at the function NAME.  Returns how many were cleared."
  (let ((victims (if name (and (%find-breakpoint name) (list (%find-breakpoint name))) (copy-list *breakpoints*))))
    (dolist (bp victims) (clear-breakpoint (%bp-name bp)))
    (length victims)))

(defun show-breakpoints (&optional (stream *standard-output*))
  "Show the breakpoints that are set, with their actions, conditions and how often each was taken."
  (fresh-line stream)
  (if (null *breakpoints*)
      (format stream "No breakpoints are set.~%")
      (dolist (bp (reverse *breakpoints*))
        (let ((action (%bp-action bp)) (c (%bp-conditional bp)))
          (%mpresent stream (%bp-name bp) 'function-name (lambda (s) (format s "~S" (%bp-name bp))))
          (format stream "  action ~A  condition ~A  taken ~D time~:P~%"
                  (if (functionp action) "(function)" (or action "none")) (if (functionp c) "(function)" c) (%bp-hits bp)))))
  (values))

(defun single-step ()
  "From the Debugger at a breakpoint, run the function under the stepper: the SINGLE-STEP restart.  An error when there is none."
  (let ((r (find-restart 'single-step)))
    (unless r (error "There is nothing to single step: this works in the Debugger entered at a breakpoint"))
    (invoke-restart r)))
