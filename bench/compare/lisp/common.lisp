;;;; common.lisp -- shared by the Lisp benchmarks.  Loaded first by each benchmark (and by run-neogenera.lisp).
;;;; Portable Common Lisp: runs in NeoGenera and in SBCL (sbcl --script fib.lisp 35).
;;; SBCL: run-all.sh passes the arguments in the environment variable BENCH_ARGS (space separated).  Without it, fall back
;;; to the trailing run of all-digit words of *POSIX-ARGV*.  (The old code searched *POSIX-ARGV* for the script name and took
;;; what followed; when `sbcl --script` does not leave the script name in *POSIX-ARGV* that found nothing, every
;;; benchmark silently ran at its default size, and the "native" times were ~0.)
#+sbcl
(defun %bench-split-words (s)
  (let ((words nil) (start nil))
    (dotimes (i (length s))
      (if (char= (char s i) #\Space)
          (when start (push (subseq s start i) words) (setq start nil))
          (unless start (setq start i))))
    (when start (push (subseq s start) words))
    (nreverse words)))
#+sbcl
(defun %bench-argv-args ()
  (let ((tail nil))
    (dolist (s (reverse sb-ext:*posix-argv*) tail)
      (if (and (plusp (length s)) (every #'digit-char-p s)) (push s tail) (return tail)))))
(defvar *bench-args*
  #+sbcl (let ((env (sb-ext:posix-getenv "BENCH_ARGS")))
           (if (and env (plusp (length env))) (%bench-split-words env) (%bench-argv-args)))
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
  (format t "~&ARGS~{ ~A~}~%" *bench-args*)       ; run-all.sh checks this line against sizes.txt
  (let ((t0 (get-internal-real-time)))
    (funcall thunk)
    (format t "~&ELAPSED ~,2F s~%" (/ (float (- (get-internal-real-time) t0)) internal-time-units-per-second))))
