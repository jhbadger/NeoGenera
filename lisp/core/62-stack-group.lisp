;;;; 62-stack-group.lisp -- Genera-style stack groups (coroutines).
;;;;
;;;; A STACK-GROUP is a computation with its own control stack and its own special bindings that runs only
;;;; when it is resumed.  Exactly one stack group is current; resuming another suspends the current one
;;;; exactly where it is and carries one Lisp object across.
;;;;
;;;;   (make-stack-group name)                  a new, empty stack group
;;;;   (stack-group-preset sg function &rest args)   make it ready to apply FUNCTION to ARGS on its first resume
;;;;   (funcall sg value)                       resume SG, making the caller its resumer; returns what the next
;;;;                                            resumption of the caller delivers
;;;;   (stack-group-return value)               resume the current stack group's resumer
;;;;   (stack-group-resume sg value)            the fundamental operation: resume SG, touching no resumer
;;;;
;;;; When the function of a stack group returns, the stack group is EXHAUSTED: its resumer (else whoever
;;;; resumed it last) is resumed with the returned value, and any further resume is an error until it is
;;;; PRESET again.  An error the stack group does not handle exhausts it and is signalled again in the
;;;; stack group that resumed it.
;;;;
;;;; Implementation: a stack group is a parked kernel process (see src/proc.c, %SG-SWITCH).  The kernel hands
;;;; the interpreter lock straight to the target, so a resume is one thread switch, with no polling, and the
;;;; scheduler never runs a parked stack group by itself.  Differences from Genera: a new stack group
;;;; inherits its creator's standard streams and package (Genera's start with background-window streams);
;;;; presetting or killing a suspended stack group runs its UNWIND-PROTECT cleanups; the options of
;;;; MAKE-STACK-GROUP are accepted and ignored; and stack groups that are neither finished nor killed keep
;;;; their thread (at most 256 processes and stack groups exist at once).

(in-package :cl)

(defvar *current-stack-group* nil
  "The stack group running this code (bound privately inside each stack group; use CURRENT-STACK-GROUP).")

(defclass stack-group ()
  ((name :initarg :name :initform "Stack Group")
   (process :initform nil)             ; the kernel process while the stack group has a thread, else NIL
   (state :initform :fresh)            ; :fresh :running :resumable :exhausted
   (fn :initform nil)
   (args :initform nil)
   (resumer :initform nil)             ; the stack group that last resumed this one by funcall, or NIL
   (caller :initform nil)              ; the stack group that last resumed this one by any means
   (inbox :initform nil)               ; what the resumption that is in progress delivers
   (streams :initform nil)             ; bindings to give the new thread
   (initial :initform nil :initarg :initial))
  (:metaclass funcallable-standard-class))

(defmethod print-object ((sg stack-group) stream)
  (format stream "#<STACK-GROUP ~A ~(~A~)>" (slot-value sg 'name) (slot-value sg 'state)))

(defmacro %sg-slot (sg slot) `(slot-value ,sg ',slot))

(defun stack-group-p (object) "True if OBJECT is a stack group." (typep object 'stack-group))

(defun stack-group-name (sg) "The name of the stack group SG." (%sg-slot sg name))

(defun stack-group-state (sg)
  "One of :FRESH (preset, not yet started), :RUNNING (the current stack group), :RESUMABLE (suspended, can be
resumed) or :EXHAUSTED (finished or killed; PRESET it to use it again)."
  (%sg-slot sg state))

(defun stack-group-resumer (sg)
  "The stack group that resumed SG by calling it as a function, or NIL."
  (%sg-slot sg resumer))

(defun current-stack-group ()
  "The stack group running this code.  Each ordinary process has one of its own that stands for its
own computation."
  (or *current-stack-group*
      (let ((p (current-process)))
        (or (process-stack-group p)
            (setf (process-stack-group p)
                  (let ((sg (make-instance 'stack-group :name (process-name p) :initial t)))
                    (setf (%sg-slot sg process) p (%sg-slot sg state) :running)
                    (%sg-install-call sg)
                    sg))))))

(defun %sg-install-call (sg)
  (set-funcallable-instance-function
   sg (lambda (&optional value)
        (setf (%sg-slot sg resumer) (current-stack-group))
        (%sg-transfer sg value))))

(defun make-stack-group (name &rest options)
  "Make and return a new stack group called NAME.  OPTIONS (:SAFE, :REGULAR-PDL-SIZE, ...) are accepted for
compatibility and ignored.  Use STACK-GROUP-PRESET to give it something to do."
  (declare (ignore options))
  (let ((sg (make-instance 'stack-group :name (princ-to-string name))))
    (setf (%sg-slot sg state) :exhausted)           ; nothing to run until it is preset
    (%sg-install-call sg)
    sg))

(defun stack-group-preset (sg function &rest args)
  "Set SG up so that its next resumption applies FUNCTION to ARGS inside it.  Whatever SG was doing is
abandoned (its UNWIND-PROTECT cleanups run).  Returns SG."
  (when (%sg-slot sg initial) (error "~S stands for an ordinary process and cannot be preset" sg))
  (when (eq sg (current-stack-group)) (error "Cannot preset the running stack group ~S" sg))
  (when (eq (%sg-slot sg state) :resumable) (stack-group-kill sg))
  (setf (%sg-slot sg fn) function (%sg-slot sg args) args (%sg-slot sg state) :fresh
        (%sg-slot sg process) nil (%sg-slot sg resumer) nil (%sg-slot sg caller) nil (%sg-slot sg inbox) nil
        (%sg-slot sg streams) (list *standard-output* *standard-input* *error-output* *trace-output* *package*))
  sg)

(defun %sg-start (sg)
  "Give SG a parked thread; the first %SG-SWITCH to it starts the function."
  (let ((p (%make-process :name (format nil "Stack Group ~A" (%sg-slot sg name)) :state :active
                          :whostate "Stack group" :function (%sg-slot sg fn) :args (%sg-slot sg args))))
    (setf (process-stack-group p) sg (%sg-slot sg process) p)
    (%process-create (lambda () (%sg-top sg p)) p t)
    p))

(defun %sg-top (sg p)
  "The body of a stack group's thread."
  (destructuring-bind (out in err trace pkg) (%sg-slot sg streams)
    (let* ((*current-stack-group* sg) (*current-process* p)
           (*standard-output* out) (*standard-input* in) (*error-output* err) (*trace-output* trace) (*package* pkg)
           (*debugger-hook* nil)
           (value nil) (error nil) (killed nil))
      (setf (%sg-slot sg inbox) nil)
      (setq killed
            (catch '%sg-unwind
              (catch '%process-kill
                (handler-case (setq value (car (multiple-value-list (apply (%sg-slot sg fn) (%sg-slot sg args)))))
                  (error (c) (setq error c))))
              nil))
      (setf (%sg-slot sg state) :exhausted)
      (setf (process-state p) :done (process-whostate p) "Exhausted")
      ;; whoever is to receive the final value gets control when this thread ends
      (let ((target (if (eq killed :kill)
                        (%sg-slot sg caller)
                        (or (%sg-slot sg resumer) (%sg-slot sg caller)))))
        (setf (%sg-slot target inbox) (if error (list :error error) (list :value value))
              (%sg-slot target state) :running)
        (%sg-set-exit-to (%sg-process-of target))))))

(defun %sg-process-of (sg) (%sg-slot sg process))

(defun %sg-receive (sg)
  "Called when SG has just been resumed: act on what was delivered."
  (let ((msg (%sg-slot sg inbox)))
    (setf (%sg-slot sg inbox) nil)
    (case (car msg)
      (:kill (throw '%sg-unwind :kill))
      (:error (error (cadr msg)))
      (t (cadr msg)))))

(defun %sg-transfer (target value &optional (kind :value))
  "Resume TARGET delivering VALUE.  Returns the value delivered when the current stack group is next resumed."
  (let ((me (current-stack-group)))
    (when (eq target me) (return-from %sg-transfer value))
    (case (%sg-slot target state)
      (:exhausted (error "Stack group ~S is exhausted; use STACK-GROUP-PRESET before resuming it again" target))
      (:fresh (%sg-start target)))
    (setf (%sg-slot target inbox) (list kind value)
          (%sg-slot target caller) me
          (%sg-slot me state) :resumable
          (%sg-slot target state) :running)
    (%sg-switch (%sg-process-of target))
    (setf (%sg-slot me state) :running)
    (%sg-receive me)))

(defun stack-group-resume (sg value)
  "Resume the stack group SG, delivering VALUE to it.  Returns when some stack group resumes the current
one, with the value that resumption delivers.  No resumer is changed."
  (%sg-transfer sg value))

(defun stack-group-return (value)
  "Resume the resumer of the current stack group, delivering VALUE.  Returns when the current stack group
is resumed again, with the value that resumption delivers."
  (let ((r (%sg-slot (current-stack-group) resumer)))
    (unless r (error "The current stack group has no resumer (it was not resumed by being called)"))
    (%sg-transfer r value)))

(defun stack-group-kill (sg)
  "Destroy a suspended stack group: its UNWIND-PROTECT cleanups run and its thread ends.  The stack group
is left exhausted (it can be preset again).  Killing a fresh or exhausted one just marks it exhausted."
  (when (%sg-slot sg initial) (error "~S stands for an ordinary process and cannot be killed" sg))
  (when (eq sg (current-stack-group)) (error "A stack group cannot kill itself; return from its function"))
  (case (%sg-slot sg state)
    (:resumable (%sg-transfer sg nil :kill))
    (:fresh (setf (%sg-slot sg state) :exhausted)))
  sg)

(defmacro with-stack-group ((var &optional (name "Stack Group")) &body body)
  "Bind VAR to a new stack group for the extent of BODY; it is killed afterwards, so its thread is released."
  `(let ((,var (make-stack-group ,name)))
     (unwind-protect (progn ,@body) (stack-group-kill ,var))))

(defun symbol-value-in-stack-group (symbol sg &optional frame)
  "The value SYMBOL has in the binding environment of SG: its innermost special binding there if it has
one, else the global value.  For the running stack group this is SYMBOL-VALUE.  FRAME is ignored."
  (declare (ignore frame))
  (if (eq sg (current-stack-group))
      (symbol-value symbol)
      (let ((hit (and (%sg-slot sg process) (%process-symbol-value (%sg-slot sg process) symbol))))
        (if hit (cdr hit) (symbol-value symbol)))))

(defun symeval-in-stack-group (symbol sg &optional frame)
  "The Symbolics Common Lisp name for SYMBOL-VALUE-IN-STACK-GROUP."
  (symbol-value-in-stack-group symbol sg frame))
