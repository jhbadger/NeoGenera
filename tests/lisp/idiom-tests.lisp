;;;; idiom-tests.lisp -- Genera / Symbolics Common Lisp idioms (resources, letf, locatives, defselect, conditions ...).

(in-package :cl)

;;; ---- resources ----

(defvar *idt-made* 0)
(defresource idt-array (rows columns)
  :constructor (progn (incf *idt-made*) (make-array (list rows columns)))
  :initializer (setf (aref object 0 0) :fresh)
  :deinitializer (setf (aref object 0 0) :freed))

(deftest resources-basics
  (setq *idt-made* 0)
  (clear-resource 'idt-array)
  (multiple-value-bind (a h) (allocate-resource 'idt-array 2 3)
    (is (arrayp a))
    (is-equal '(2 3) (array-dimensions a))
    (is-equal :fresh (aref a 0 0))
    (is-equal 1 *idt-made*)
    ;; a second request while the first is in use makes another object
    (let ((b (allocate-resource 'idt-array 2 3)))
      (is (not (eq a b)))
      (is-equal 2 *idt-made*)
      (deallocate-resource 'idt-array b))
    (deallocate-resource 'idt-array a h)
    (is-equal :freed (aref a 0 0)))
  ;; a free object is reused for the same parameters (compared with EQUAL), not for different ones
  (let ((a (allocate-resource 'idt-array 2 3)))
    (is-equal 2 *idt-made*)
    (deallocate-resource 'idt-array a)
    (let ((c (allocate-resource 'idt-array 4 4)))
      (is-equal 3 *idt-made*)
      (is (not (eq a c)))
      (deallocate-resource 'idt-array c)))
  ;; freeing something never allocated is an error
  (signals-error (deallocate-resource 'idt-array (list 1 2 3)))
  (signals-error (allocate-resource 'no-such-resource))
  ;; map-resource, describe-resource, deallocate-whole-resource, clear-resource
  (let ((n 0) (busy 0) (x (allocate-resource 'idt-array 2 3)))
    (map-resource 'idt-array (lambda (o in-use r &rest more) (declare (ignore o r more)) (incf n) (when in-use (incf busy))))
    (is (>= n 2))
    (is-equal 1 busy)
    (is (search "in use" (with-output-to-string (s) (describe-resource 'idt-array s))))
    (deallocate-whole-resource 'idt-array)
    (is-equal :freed (aref x 0 0))
    (clear-resource 'idt-array)
    (let ((count 0)) (map-resource 'idt-array (lambda (&rest r) (declare (ignore r)) (incf count))) (is-equal 0 count))))

(deftest resources-using-and-options
  (clear-resource 'idt-array)
  (let ((saved nil))
    (is-equal :result (using-resource (a idt-array 1 1) (setq saved a) :result))
    ;; freed on a non-local exit too
    (catch 'out (using-resource (a idt-array 1 1) (throw 'out nil)))
    (is-equal :freed (aref saved 0 0))
    ;; several resources at once
    (using-resource ((p idt-array 1 2) (q idt-array 1 2))
      (is (not (eq p q)))
      (is-equal '(1 2) (array-dimensions q))))
  ;; :matcher with OBJECT, optional parameters, :initial-copies
  (defresource idt-sloppy (rows)
    :constructor (make-array rows)
    :matcher (>= (length object) rows))
  (let ((big (allocate-resource 'idt-sloppy 10)))
    (deallocate-resource 'idt-sloppy big)
    (is (eq big (allocate-resource 'idt-sloppy 4)))
    (deallocate-resource 'idt-sloppy big)
    (let ((other (allocate-resource 'idt-sloppy 50)))
      (is (not (eq other big)))))
  (setq *idt-made* 0)
  (defresource idt-pre (&optional (n 3)) :constructor (progn (incf *idt-made*) (make-list n)) :initial-copies 2)
  (is-equal 2 *idt-made*)
  (let ((x (allocate-resource 'idt-pre)))
    (is-equal 3 (length x))
    (is-equal 2 *idt-made*)          ; reused a pre-made copy
    (deallocate-resource 'idt-pre x))
  ;; function-valued options and :checker/:finder
  (defun idt-ctor (data n) (declare (ignore data)) (make-list n :initial-element 7))
  (defresource idt-fn (n) :constructor idt-ctor)
  (using-resource (l idt-fn 2) (is-equal '(7 7) l))
  (let ((pool (list 1 2 3)))
    (defresource idt-found (&optional x) :finder (progn x (pop pool)))
    (is-equal 1 (allocate-resource 'idt-found))
    (is-equal 2 (allocate-resource 'idt-found)))
  (signals-error (macroexpand '(defresource idt-bad ()))))

;;; ---- letf ----

(defstruct idt-ship (x 1) (y 2))
(defvar *idt-dyn* :outer)

(deftest letf-places
  (let ((s (make-idt-ship)) (seen nil))
    (letf (((idt-ship-x s) 100) ((idt-ship-y s) (+ (idt-ship-x s) 5)))   ; parallel: y sees the OLD x
      (setq seen (list (idt-ship-x s) (idt-ship-y s))))
    (is-equal '(100 6) seen)
    (is-equal '(1 2) (list (idt-ship-x s) (idt-ship-y s)))
    (letf* (((idt-ship-x s) 100) ((idt-ship-y s) (+ (idt-ship-x s) 5)))   ; sequential: y sees the NEW x
      (setq seen (list (idt-ship-x s) (idt-ship-y s))))
    (is-equal '(100 105) seen)
    ;; restored on a non-local exit
    (catch 'out (letf (((idt-ship-x s) 55)) (throw 'out nil)))
    (is-equal 1 (idt-ship-x s))
    ;; car / aref / gethash places, and ordinary variables
    (let ((l (list 1 2)) (v (vector 1 2)) (h (make-hash-table)) (n 5))
      (setf (gethash 'k h) :old)
      (letf (((car l) :a) ((aref v 1) :b) ((gethash 'k h) :new) (n 6))
        (is-equal '(:a 2) l) (is-equal :b (aref v 1)) (is-equal :new (gethash 'k h)) (is-equal 6 n))
      (is-equal '(1 2) l) (is-equal 2 (aref v 1)) (is-equal :old (gethash 'k h)) (is-equal 5 n))
    ;; a special variable
    (letf ((*idt-dyn* :inner)) (is-equal :inner *idt-dyn*))
    (is-equal :outer *idt-dyn*)
    ;; subforms of a place are evaluated once
    (let ((calls 0) (l (list 1)))
      (letf (((car (progn (incf calls) l)) 9)) (is-equal 9 (car l)))
      (is-equal 1 calls))))

;;; ---- locatives ----

(deftest locatives
  (let* ((c (list 1 2)) (loc (locf (car c))))
    (is (locativep loc))
    (is (not (locativep c)))
    (is-equal 1 (location-contents loc))
    (setf (location-contents loc) :x)
    (is-equal '(:x 2) c)
    (is-equal 2 (location-contents (car-location (cdr c))))
    (is-equal '(2) (location-contents (cdr-location c)))
    (is (location-boundp loc)))
  (let ((v (vector 10 20 30)) (a2 (make-array '(2 2) :initial-element 0)))
    (setf (location-contents (locf (aref v 1))) :b)
    (is-equal :b (aref v 1))
    (setf (location-contents (aloc v 2)) :c)
    (is-equal :c (aref v 2))
    (setf (location-contents (aloc a2 1 1)) :d)
    (is-equal :d (aref a2 1 1)))
  (defvar *idt-cell* 5)
  (let ((loc (locf (symbol-value '*idt-cell*))))
    (is-equal 5 (location-contents loc))
    (setf (location-contents loc) 6)
    (is-equal 6 *idt-cell*)
    (is (location-boundp loc))
    (let ((tmp (value-cell-location '*idt-tmp*)))
      (is (not (location-boundp tmp)))
      (setf (location-contents tmp) 1)
      (is (location-boundp tmp))
      (location-makunbound tmp)
      (is (not (boundp '*idt-tmp*)))))
  (defun idt-fn-cell () 1)
  (is-equal 1 (funcall (location-contents (function-cell-location 'idt-fn-cell))))
  ;; letf through a locative place
  (let ((c (list 1)))
    (letf (((location-contents (locf (car c))) 99)) (is-equal 99 (car c)))
    (is-equal 1 (car c)))
  (signals-error (location-makunbound (locf (car (list 1))))))

;;; ---- defselect, defsubst, named-lambda, selectq, select ----

(defselect idt-sel
  (:add (a b) (+ a b))
  ((:neg :minus) (x) (- x))
  (:other . idt-sel-other))
(defun idt-sel-other (msg &rest args) (list :other msg args))

(defselect (idt-sel2 idt-sel-default)
  (:one () 1))
(defun idt-sel-default (msg &rest args) (list :default msg args))

(defselect (idt-sel3 nil t) (:x () 1))

(defsubst idt-square (x) (* x x))

(deftest function-forms
  (is-equal 5 (idt-sel :add 2 3))
  (is-equal -4 (idt-sel :neg 4))
  (is-equal -4 (idt-sel :minus 4))
  (is-equal '(:other :other (1 2)) (idt-sel :other 1 2))
  (signals-error (idt-sel :nope))
  (is-equal '(:default :zzz (1)) (idt-sel2 :zzz 1))
  (is-equal 1 (idt-sel2 :one))
  (let ((ops (idt-sel :which-operations)))
    (is (member :add ops)) (is (member :neg ops)) (is (member :minus ops)) (is (member :other ops)))
  (is (idt-sel :operation-handled-p :add))
  (is (not (idt-sel :operation-handled-p :nope)))
  (is-equal 5 (idt-sel :send-if-handles :add 1 4))
  (is-equal nil (idt-sel :send-if-handles :nope 1))
  (signals-error (idt-sel3 :which-operations))
  (is-equal 49 (idt-square 7))
  (is-equal 9 (funcall (named-lambda adder (x) (+ x 5)) 4))
  (is-equal 9 (funcall (named-lambda (adder :plist) (x) (+ x 5)) 4))
  (is-equal :b (selectq 2 (1 :a) ((2 3) :b) (otherwise :c)))
  (is-equal :c (selectq 9 (1 :a) (otherwise :c)))
  (let ((two 2))
    (is-equal :b (select 2 (1 :a) ((two 3) :b) (otherwise :c)))
    (is-equal :a (select 1 (1 :a) (t :z)))
    (is-equal :z (select 5 (1 :a) (t :z))))
  (is-equal '(1 2 3) (with-stack-list (l 1 2 3) (copy-list l)))
  (is-equal '(1 2 . 3) (with-stack-list* (l 1 2 3) (copy-tree l)))
  (is-equal 3 (stack-let ((a 1) (b 2)) (+ a b)))
  (is-equal 3 (stack-let* ((a 1) (b (+ a 1))) (+ a b))))

(defflavor idt-counter ((n 10) (step 2)) () :initable-instance-variables)
(defun-in-flavor (idt-bump idt-counter) (by) (setq n (+ n by step)) n)
(defsubst-in-flavor (idt-peek idt-counter) () n)
(defmethod (idt-counter :bump) (by) (idt-bump by))

(deftest functions-in-flavors
  (let ((c (make-instance 'idt-counter :n 100)))
    (is-equal 103 (send c :bump 1))
    (is-equal 103 (let ((self c)) (idt-peek)))
    (is-equal 106 (send c :bump 1))))

;;; ---- conditions ----

(define-condition idt-oops (error) ())
(define-condition idt-minor (condition) ())
(define-condition idt-note (condition) ())   ; a non-error condition: declined signals do not reach the test harness

(deftest conditions-catch-error-and-restarts
  (is-equal '(5 nil) (multiple-value-list (catch-error (+ 2 3))))
  (is-equal '(nil t) (multiple-value-list (catch-error (error "boom") nil)))
  (is (search "boom" (with-output-to-string (*error-output*) (catch-error (error "boom")))))
  (is-equal "" (with-output-to-string (*error-output*) (catch-error (error "boom") nil)))
  ;; catch-error-restart: normal value, or NIL and T if the restart is invoked
  (is-equal '(7) (multiple-value-list (catch-error-restart (error "Return here") 7)))
  (is-equal '(nil t)
            (multiple-value-list
             (catch-error-restart (error "Return to the idiom test")
               (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart (find-restart 'error-restart)))))
                 (error "x")))))
  ;; the restart is described for the debugger
  (catch-error-restart (error "Back to ~A" "the loop")
    (is-equal "Back to the loop" (restart-report-string (find-restart 'error-restart))))
  ;; the test restricts which conditions the restart serves
  (catch-error-restart (idt-oops "only for oops")
    (is-equal nil (find-restart 'error-restart (make-condition 'simple-error :format-control "x")))
    (is (find-restart 'error-restart (make-condition 'idt-oops))))
  ;; a restart named for the abort condition is the ABORT restart
  (catch-error-restart ((error abort) "Return to top level")
    (is (find-restart 'abort)))
  ;; error-restart starts the body over; error-restart-loop repeats forever
  (let ((tries 0))
    (is-equal :done
              (error-restart (error "Retry")
                (incf tries)
                (if (< tries 3)
                    (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'error-restart))))
                      (error "again"))
                    :done)))
    (is-equal 3 tries))
  (let ((n 0))
    (is-equal :out
              (error-restart-loop (error "Loop")
                (incf n)
                (when (= n 4) (return :out))))
    (is-equal 4 n))
  (is-equal :plain (catch-error-restart-if nil (error "no") :plain))
  (is-equal '(nil t) (multiple-value-list
                      (catch-error-restart-if t (error "yes")
                        (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'error-restart)))) (error "x"))))))

(deftest conditions-bind-case-call
  ;; condition-bind: handler runs at the signal, may decline with NIL, no unwinding
  (let ((log nil))
    (is-equal :finished
              (condition-bind ((idt-note (lambda (c) (declare (ignore c)) (push :note log) nil))
                               (idt-minor (lambda (c) (declare (ignore c)) (push :minor log) nil)))
                (signal 'idt-minor)
                (signal 'idt-note)
                :finished))
    (is-equal '(:note :minor) log))
  ;; handler throws out
  (is-equal :caught (catch 'x (condition-bind ((error (lambda (c) (declare (ignore c)) (throw 'x :caught)))) (error "z"))))
  ;; a list of condition types
  (let ((n 0))
    (condition-bind (((idt-note idt-minor) (lambda (c) (declare (ignore c)) (incf n) nil)))
      (signal 'idt-note) (signal 'idt-minor))
    (is-equal 2 n))
  ;; the first matching handler in order is the one tried first
  (let ((log nil))
    (condition-bind ((idt-minor (lambda (c) (declare (ignore c)) (push 1 log) nil))
                     (idt-minor (lambda (c) (declare (ignore c)) (push 2 log) nil)))
      (signal 'idt-minor))
    (is-equal '(2 1) log))
  ;; condition-bind-if
  (let ((n 0))
    (condition-bind-if nil ((idt-minor (lambda (c) (declare (ignore c)) (incf n) nil))) (signal 'idt-minor))
    (is-equal 0 n)
    (condition-bind-if t ((idt-minor (lambda (c) (declare (ignore c)) (incf n) nil))) (signal 'idt-minor))
    (is-equal 1 n))
  ;; condition-bind-default: tried only after all bound handlers, so an outer condition-bind comes first
  (let ((log nil))
    (condition-bind ((idt-minor (lambda (c) (declare (ignore c)) (push :bound log) nil)))
      (condition-bind-default ((idt-minor (lambda (c) (declare (ignore c)) (push :default log) nil)))
        (signal 'idt-minor)))
    (is-equal '(:default :bound) log))
  (let ((log nil))
    (condition-bind-default ((idt-minor (lambda (c) (declare (ignore c)) (push :default log) nil)))
      (condition-bind ((idt-minor (lambda (c) (declare (ignore c)) (push :bound log) nil)))
        (signal 'idt-minor)))
    (is-equal '(:default :bound) (reverse (reverse log)))
    (is-equal :bound (car (last log))))
  (let ((n 0))
    (condition-bind-default-if nil ((idt-minor (lambda (c) (declare (ignore c)) (incf n) nil))) (signal 'idt-minor))
    (is-equal 0 n))
  ;; condition-case
  (is-equal 'handled (condition-case () (error "x") (error 'handled)))
  (is-equal "x!" (condition-case (e) (error "x!") (error (princ-to-string e))))
  (is-equal :second (condition-case (e) (signal 'idt-oops) (idt-minor :first) ((idt-oops idt-minor) :second)))
  (is-equal 5 (condition-case () (+ 2 3) (error :no)))
  (is-equal '(:ok 1 2) (condition-case (a b) (values 1 2) (error :bad) (:no-error (list :ok a b))))
  (is-equal :ok (condition-case () 42 (error :bad) (:no-error :ok)))
  (is-equal :bad (condition-case (e) (error "x") (error :bad) (:no-error :ok)))
  (is-equal :never-reached-handler
            (catch 'out (condition-case () (signal 'idt-minor) (idt-oops :wrong)) :never-reached-handler))
  (is-equal :x (condition-case-if nil (e) :x (error :bad)))
  (is-equal :bad (condition-case-if t (e) (error "q") (error :bad)))
  ;; condition-call: predicates instead of types
  (is-equal :matched
            (condition-call (e) (error "hello") ((lambda (c) (search "ell" (princ-to-string c))) :matched) ((lambda (c) (typep c 'error)) :other)))
  (is-equal :other
            (condition-call (e) (error "hello") ((lambda (c) (search "xyz" (princ-to-string c))) :matched) ((lambda (c) (typep c 'error)) :other)))
  (is-equal :ok (condition-call () :v ((lambda (c) (typep c 'error)) :bad) (:no-error :ok)))
  (is-equal :ok (condition-call-if nil () :v ((lambda (c) (typep c 'error)) :bad) (:no-error :ok))))

;;; ---- named structures ----

(defstruct idt-point (x 0))
(defselect idt-point
  (:describe (p) (list :point (idt-point-x p)))
  (:print-self (p) (idt-point-x p)))

(deftest named-structures
  (let ((p (make-idt-point :x 4)))
    (is (named-structure-p p))
    (is (not (named-structure-p 5)))
    (is (not (named-structure-p (list 1))))
    (is-equal 'idt-point (named-structure-symbol p))
    (is-equal '(:point 4) (named-structure-invoke :describe p))
    (is-equal 4 (named-structure-invoke :print-self p))
    (signals-error (named-structure-symbol 5))
    (let ((q (make-idt-ship)))
      (signals-error (named-structure-invoke :describe q)))))

;;; ---- a setf place that is a GETHASH with a default (a gap found while writing the metering code) ----

(deftest gethash-default-in-places
  (let ((h (make-hash-table)))
    (incf (gethash 'a h 0))
    (incf (gethash 'a h 0) 4)
    (is-equal 5 (gethash 'a h))
    (push 1 (gethash 'b h nil))
    (push 2 (gethash 'b h nil))
    (is-equal '(2 1) (gethash 'b h))
    (setf (gethash 'c h :unused) 9)
    (is-equal 9 (gethash 'c h))
    (is-equal 3 (decf (gethash 'a h 100) 2))))
