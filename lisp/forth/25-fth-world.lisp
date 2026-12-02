;;;; 25-fth-world.lisp -- the Forth Tool Kit: making worlds, the default world, the Lisp interface to evaluate Forth.

(in-package :cl)

(defun %fth-install-prims (f)
  (setf (fth-sys f) (make-hash-table :test 'equal))
  (dolist (spec (reverse *fth-prims*))
    (let* ((name (car spec)) (opts (caddr spec))
           (w (%fth-make-word f name :prim (cadr spec) :immediate (and (member :imm opts) t)
                              :compile-only (and (member :co opts) t) :op (%fth-opt opts :op))))
      (setf (gethash (%fth-key name) (fth-sys f)) w)
      (unless (member :hid opts) (%fth-link f w (fth-forth-wl f))))))

(defun forth-make-world (&key (memory-size *forth-memory-size*))
  "Make a new, empty Forth world with all the standard words."
  (let* ((f (%make-fth :mem (make-array memory-size :element-type '(unsigned-byte 8) :initial-element 0)
                       :msize memory-size :here +fth-a-dict+ :heap-base (floor memory-size 2)
                       :ds (make-array *forth-stack-cells* :initial-element 0)
                       :rs (make-array *forth-return-cells* :initial-element 0)
                       :fs (make-array 256 :initial-element 0.0d0)
                       :xts (make-array 1024 :initial-element nil))))
    (setf (fth-heap-free f) (list (cons (fth-heap-base f) (- memory-size (fth-heap-base f)))))
    (setf (fth-blocks f) (make-hash-table) (fth-bufs f) (make-array 4 :initial-element nil))
    (setf (fth-files f) (make-hash-table))
    (setf (fth-forth-wl f) (%fth-make-wordlist f "FORTH") (fth-root-wl f) (%fth-make-wordlist f "ROOT"))
    (setf (fth-current f) (fth-forth-wl f) (fth-order f) (list (fth-forth-wl f)))
    (%fth-cell! f +fth-a-base+ 10)
    (setf (fth-src-addr f) +fth-a-tib+)
    (%fth-install-prims f)
    (%fth-link-root f)
    f))

(defvar *forth* nil "The current Forth world; created on first use.")

(defun forth-default ()
  "The current Forth world, made when first needed."
  (or *forth* (setf *forth* (forth-make-world))))

(defun forth-reset ()
  "Discard the current world: the next use makes a fresh one."
  (setq *forth* nil) t)

(defun %fth-reset-state (f)
  "What ABORT does: empty the stacks, leave compilation state, return to the terminal."
  (setf (fth-sp f) 0 (fth-rsp f) 0 (fth-fsp f) 0)
  (%fth-abandon-def f)
  (setf (fth-src-id f) 0 (fth-user f) nil (fth-line-depth f) 0 (fth-src-name f) nil (fth-src-line f) 0)
  (%fth-cell! f +fth-a-blk+ 0))

(defun forth-clear (&optional (f (forth-default)))
  "Empty the data, return and floating-point stacks of F."
  (setf (fth-sp f) 0 (fth-rsp f) 0 (fth-fsp f) 0) t)

(defun forth-stack (&optional (f (forth-default)))
  "The data stack of F as a list, the top last."
  (loop for i from 0 below (fth-sp f) collect (svref (fth-ds f) i)))

(defun forth-float-stack (&optional (f (forth-default)))
  "The floating-point stack of F as a list, the top last."
  (loop for i from 0 below (fth-fsp f) collect (svref (fth-fs f) i)))

(defun forth-push (value &optional (f (forth-default)))
  "Push VALUE on the data stack (an integer) or the floating-point stack (a float)."
  (if (floatp value) (%fpush-f f (float value 1d0)) (%fpush f (%fs32 value))) value)

(defun forth-pop (&optional (f (forth-default)))
  "Pop the data stack."
  (%fpop f))

(defun forth-eval (text &key (forth (forth-default)) (reset-on-error t))
  "Interpret the Forth source TEXT (any number of lines) and return the data stack as a list, the top last.  A Forth
error is signalled as a FORTH-ERROR (after ABORT's cleanup unless RESET-ON-ERROR is false)."
  (let ((f forth))
    (handler-bind ((error (lambda (c) (declare (ignore c)) (when reset-on-error (%fth-reset-state f)))))
      (catch :forth-bye (%fth-eval-text f text)))
    (forth-stack f)))

(defun forth-eval-output (text &key (forth (forth-default)))
  "Interpret TEXT; returns (values output-string data-stack)."
  (let ((out (make-string-output-stream)) (stack nil))
    (let ((*standard-output* out)) (setq stack (forth-eval text :forth forth)))
    (values (get-output-stream-string out) stack)))

(defun forth-define (name n-in n-out function &key immediate (forth (forth-default)))
  "Define the Forth word NAME that pops N-IN cells, calls the Lisp FUNCTION on them (deepest first) and pushes its N-OUT
results (a list when N-OUT is more than 1; integers go to the data stack, floats to the floating-point stack)."
  (let* ((f forth)
         (w (%fth-make-word f name :prim
                            (lambda (fx)
                              (let ((args nil))
                                (dotimes (i n-in) (push (%fpop fx) args))
                                (let ((r (apply function args)))
                                  (cond ((eql n-out 0) nil)
                                        ((eql n-out 1) (forth-push r fx))
                                        (t (dolist (x r) (forth-push x fx)))))))
                            :immediate immediate)))
    (%fth-link f w (fth-forth-wl f))
    name))
