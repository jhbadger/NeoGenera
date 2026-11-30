;;;; common.lisp -- shared by the Lisp benchmarks.  Loaded first by each benchmark (and by run-neogenera.lisp).
;;;; Portable Common Lisp: runs in NeoGenera and in SBCL (sbcl --script fib.lisp 35).
(defvar *bench-args*
  #+sbcl (let* ((argv sb-ext:*posix-argv*)
                (p (position-if (lambda (s) (search ".lisp" s)) argv :from-end t)))
           (and p (nthcdr (1+ p) argv)))
  #-sbcl nil
  "Command-line arguments (strings).  run-neogenera.lisp binds this.")
(defun bench-arg (i default)
  (let ((s (nth i *bench-args*))) (if s (parse-integer s) default)))

;;; Array types.  SBCL gets specialised arrays (the fastest idiom there).  NeoGenera's compiler open-codes SVREF on
;;; SIMPLE-VECTORs, so it gets those; declaring (simple-array (unsigned-byte 8) (*)) there is not usable yet (the
;;; declaration is read as SIMPLE-VECTOR although make-array returns a specialised array).
#+sbcl (deftype byte-vector () '(simple-array (unsigned-byte 8) (*)))
#-sbcl (deftype byte-vector () 'simple-vector)
(defun make-byte-vector (n)
  #+sbcl (make-array n :element-type '(unsigned-byte 8) :initial-element 0)
  #-sbcl (make-array n :initial-element 0))
#+sbcl (deftype double-vector () '(simple-array double-float (*)))
#-sbcl (deftype double-vector () 'simple-vector)
(defun make-double-vector (n)
  #+sbcl (make-array n :element-type 'double-float :initial-element 0d0)
  #-sbcl (make-array n :initial-element 0d0))
;; two-dimensional arrays: plain (aref a i j) in both
#+sbcl (deftype double-matrix () '(simple-array double-float (* *)))
#-sbcl (deftype double-matrix () 't)
(defun make-double-matrix (n)
  #+sbcl (make-array (list n n) :element-type 'double-float :initial-element 0d0)
  #-sbcl (make-array (list n n) :initial-element 0d0))

;;; Timing: the benchmark's own work only (the file has already been loaded/compiled when this runs).
(defun bench-timed (thunk)
  (let ((t0 (get-internal-real-time)))
    (funcall thunk)
    (format t "~&ELAPSED ~,2F s~%" (/ (float (- (get-internal-real-time) t0)) internal-time-units-per-second))))
