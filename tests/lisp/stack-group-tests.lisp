;;;; stack-group-tests.lisp -- Genera-style stack groups (coroutines).

(in-package :cl)

(defun sgt-fringe (tree)
  (cond ((atom tree) (stack-group-return tree))
        (t (sgt-fringe (car tree))
           (if (not (null (cdr tree))) (sgt-fringe (cdr tree))))))

(defun sgt-fringe1 (tree exhausted) (sgt-fringe tree) exhausted)

(defun sgt-samefringe (tree1 tree2)
  (let ((sg1 (make-stack-group "samefringe1")) (sg2 (make-stack-group "samefringe2")) (exhausted (list nil)))
    (stack-group-preset sg1 #'sgt-fringe1 tree1 exhausted)
    (stack-group-preset sg2 #'sgt-fringe1 tree2 exhausted)
    (unwind-protect
         (do ((v1) (v2)) (nil)
           (setq v1 (funcall sg1 nil) v2 (funcall sg2 nil))
           (cond ((not (eq v1 v2)) (return nil))
                 ((eq v1 exhausted) (return t))))
      (stack-group-kill sg1) (stack-group-kill sg2))))

(deftest stack-groups-samefringe
  ;; the example from the Genera Internals manual
  (is (eq t (sgt-samefringe '(a b c) '(a (b c)))))
  (is (null (sgt-samefringe '(a b c) '(a b c d))))
  (is (eq t (sgt-samefringe '((a) ((b (c)))) '(a b c))))
  (is (null (sgt-samefringe '(a b c) '(a b d)))))

(deftest stack-groups-basics
  (let ((sg (make-stack-group "counter")))
    (is (stack-group-p sg))
    (is (functionp sg))
    (is-equal :exhausted (stack-group-state sg))
    (is-equal "counter" (stack-group-name sg))
    ;; a generator: each call to the stack group returns the next value
    (stack-group-preset sg (lambda (n) (dotimes (i n) (stack-group-return (* i i))) :done) 4)
    (is-equal :fresh (stack-group-state sg))
    (is-equal '(0 1 4 9) (list (funcall sg nil) (funcall sg nil) (funcall sg nil) (funcall sg nil)))
    (is-equal :resumable (stack-group-state sg))
    ;; falling off the end: the function's value is returned to the resumer and the group is exhausted
    (is-equal :done (funcall sg nil))
    (is-equal :exhausted (stack-group-state sg))
    (signals-error (funcall sg nil))
    ;; presetting makes it work again
    (stack-group-preset sg (lambda () (stack-group-return 'again) 'bye))
    (is-equal 'again (funcall sg nil))
    (is-equal 'bye (funcall sg nil)))
  (is (eq (current-stack-group) (current-stack-group)))
  (is-equal :running (stack-group-state (current-stack-group)))
  (is-equal "#<STACK-GROUP x exhausted>" (princ-to-string (make-stack-group "x"))))

(deftest stack-groups-values-both-ways
  ;; the value given to a resume arrives as the value of the call inside the stack group
  (let ((sg (make-stack-group "echo")) (seen nil))
    (stack-group-preset sg (lambda ()
                             (let ((v (stack-group-return 'ready)))
                               (push v seen)
                               (setq v (stack-group-return (list 'got v)))
                               (push v seen)
                               :finished)))
    (is-equal 'ready (funcall sg 'ignored-on-first-resume))
    (is-equal '(got 10) (funcall sg 10))
    (is-equal :finished (funcall sg 20))
    (is-equal '(20 10) seen)))

(deftest stack-groups-resume-and-resumer
  ;; stack-group-resume touches no resumer; calling sets it
  (let* ((main (current-stack-group)) (sg (make-stack-group "r")) (log nil))
    (stack-group-preset sg (lambda ()
                             (push (eq (stack-group-resumer sg) main) log)
                             (stack-group-resume main 'via-resume)))
    (is-equal 'via-resume (funcall sg nil))
    (is-equal '(t) log)
    (is (eq main (stack-group-resumer sg)))
    (stack-group-kill sg)
    ;; stack-group-return needs a resumer
    (let ((sg2 (make-stack-group "no-resumer")) (msg nil))
      (stack-group-preset sg2 (lambda () (stack-group-return 1)))
      (setq msg (handler-case (stack-group-resume sg2 nil) (error (c) (princ-to-string c))))
      (is (stringp msg))
      (is (search "no resumer" msg)))))

(deftest stack-groups-nested-coroutines
  ;; A resumes B which resumes C; each yields back to its own resumer
  (let* ((c (make-stack-group "c")) (b (make-stack-group "b")) (out nil))
    (stack-group-preset c (lambda () (stack-group-return 'c1) (stack-group-return 'c2) 'cend))
    (stack-group-preset b (lambda ()
                            (push (funcall c nil) out)
                            (stack-group-return (list 'b1 (funcall c nil)))
                            (list 'bend (funcall c nil))))
    (is-equal '(b1 c2) (funcall b nil))
    (is-equal '(bend cend) (funcall b nil))
    (is-equal '(c1) out)))

(defvar *sgt-special* :global)

(deftest stack-groups-special-bindings
  (let ((sg (make-stack-group "bind")))
    (stack-group-preset sg (lambda ()
                             (let ((*sgt-special* :inside))
                               (stack-group-return *sgt-special*)
                               *sgt-special*)))
    (is-equal :inside (funcall sg nil))
    ;; the binding is private to the stack group; the global value is unchanged here
    (is-equal :global *sgt-special*)
    (is-equal :inside (symbol-value-in-stack-group '*sgt-special* sg))
    (is-equal :inside (symeval-in-stack-group '*sgt-special* sg))
    (let ((*sgt-special* :mine))
      (is-equal :mine (symbol-value-in-stack-group '*sgt-special* (current-stack-group)))
      (is-equal :inside (symbol-value-in-stack-group '*sgt-special* sg)))
    (is-equal :inside (funcall sg nil))
    (is-equal :global (symbol-value-in-stack-group '*sgt-special* sg))))

(deftest stack-groups-errors-and-kill
  ;; an unhandled error exhausts the group and is signalled in the resumer
  (let ((sg (make-stack-group "err")))
    (stack-group-preset sg (lambda () (stack-group-return 1) (error "boom ~D" 42)))
    (is-equal 1 (funcall sg nil))
    (let ((msg (handler-case (funcall sg nil) (error (c) (princ-to-string c)))))
      (is-equal "boom 42" msg))
    (is-equal :exhausted (stack-group-state sg)))
  ;; kill runs the cleanups of a suspended stack group, and the group can be preset again
  (let ((sg (make-stack-group "cleanup")) (log nil))
    (stack-group-preset sg (lambda () (unwind-protect (progn (stack-group-return :suspended) :never) (push :cleaned log))))
    (is-equal :suspended (funcall sg nil))
    (is-equal nil log)
    (stack-group-kill sg)
    (is-equal '(:cleaned) log)
    (is-equal :exhausted (stack-group-state sg))
    (stack-group-preset sg (lambda () 7))
    (is-equal 7 (funcall sg nil)))
  ;; preset of a suspended group also abandons it cleanly; with-stack-group kills on exit
  (let ((log nil) (inner nil))
    (with-stack-group (g "w")
      (setq inner g)
      (stack-group-preset g (lambda () (unwind-protect (stack-group-return 1) (push :w log))))
      (funcall g nil))
    (is-equal '(:w) log)
    (is-equal :exhausted (stack-group-state inner)))
  (signals-error (stack-group-kill (current-stack-group)))
  (signals-error (stack-group-preset (current-stack-group) #'identity)))

(deftest stack-groups-depth-gc-and-speed
  ;; deep recursion on the stack group's own stack, with allocation and collection between switches
  (let ((sg (make-stack-group "deep")))
    (labels ((dive (n) (if (= n 0) (progn (stack-group-return :bottom) 0) (+ 1 (dive (- n 1))))))
      (stack-group-preset sg (lambda () (dive 2000))))
    (is-equal :bottom (funcall sg nil))
    (let ((junk nil)) (dotimes (i 20000) (push (make-string 10) junk)) (gc))
    (is-equal 2000 (funcall sg nil)))
  ;; many switches
  (let ((sg (make-stack-group "ping")) (n 0))
    (stack-group-preset sg (lambda () (loop (stack-group-return (list n)))))
    (dotimes (i 3000) (setq n (+ n 1)) (funcall sg nil))
    (is-equal 3000 n)
    (stack-group-kill sg))
  ;; consing inside the group while the main group holds the only reference to the results
  (let ((sg (make-stack-group "cons")) (all nil))
    (stack-group-preset sg (lambda () (dotimes (i 200) (stack-group-return (make-list 50 :initial-element i))) nil))
    (dotimes (i 200) (push (funcall sg nil) all))
    (gc)
    (is-equal 200 (length all))
    (is-equal 199 (car (car all)))
    (is-equal 0 (car (car (last all))))))

(deftest stack-groups-io-and-processes
  ;; a stack group prints to its creator's *standard-output*
  (is-equal "hello from sg"
            (with-output-to-string (*standard-output*)
              (let ((sg (make-stack-group "talker")))
                (stack-group-preset sg (lambda () (princ "hello from sg") 1))
                (funcall sg nil))))
  ;; stack groups work inside an ordinary process, and the process list stays sane
  (let* ((before (length (all-processes)))
         (p (process-run-function "SG user"
                                  (lambda ()
                                    (let ((sg (make-stack-group "inner")))
                                      (stack-group-preset sg (lambda () (stack-group-return 5) 6))
                                      (list (funcall sg nil) (funcall sg nil)))))))
    (is-equal '((5 6)) (process-join p))
    (is-equal before (length (all-processes))))
  ;; a suspended group does not keep the scheduler busy: another process still gets its turns
  (let ((sg (make-stack-group "parked")) (flag nil))
    (stack-group-preset sg (lambda () (stack-group-return 1) 2))
    (funcall sg nil)
    (let ((p (process-run-function "Setter" (lambda () (setq flag t)))))
      (process-join p)
      (is flag))
    (stack-group-kill sg)))
