;;;; stepper-tests.lisp -- the stepper's commands (into, next, up, exit, quit), breakpoints, single stepping, the window stepper.

(in-package :cl)

(defvar *stt-h-called* nil)

(let ((*record-lambda-expressions* t))                  ; the source is kept, so these can be stepped INTO
  (eval '(defun stt-leaf1 () 1))
  (eval '(defun stt-leaf2 () 2))
  (eval '(defun stt-g () (+ (stt-leaf1) (stt-leaf2))))
  (eval '(defun stt-h () (setq *stt-h-called* t) 10))
  (eval '(defun stt-f () (+ (stt-g) (stt-h))))
  (eval '(defun stt-sq (x) (* x x))))

(defun stt-name-of (form) (let ((s (symbol-name (car form)))) (and (>= (length s) 4) (string= (subseq s 0 4) "STT-") (car form))))

(defun stt-run (form decisions)
  "Step FORM; DECISIONS maps the name of a called STT- function to the decision.  Returns (values-list log): (kind name level) entries."
  (let ((log nil))
    (let ((v (multiple-value-list
              (step-form form (lambda (kind f data)
                                (declare (ignore data))
                                (let ((n (stt-name-of f)))
                                  (when n (push (list kind n *step-level*) log))
                                  (if (and (eq kind :call) n) (or (cdr (assoc n decisions)) :next) nil)))))))
      (values (reverse log) v))))

(deftest stepper-into-and-levels
  (setq *stt-h-called* nil)
  (multiple-value-bind (log v) (stt-run '(stt-f) '((stt-f . :step) (stt-g . :step) (stt-leaf1 . :next) (stt-leaf2 . :next) (stt-h . :next)))
    (is-equal '(13) v)
    (is-equal '((:call stt-f 0) (:call stt-g 1) (:call stt-leaf1 2) (:value stt-leaf1 2) (:call stt-leaf2 2) (:value stt-leaf2 2)
                (:value stt-g 1) (:call stt-h 1) (:value stt-h 1) (:value stt-f 0))
              (mapcar (lambda (e) (list (car e) (cadr e) (caddr e))) log))))

(deftest stepper-next-up-exit-quit
  ;; next: the call is done without stepping inside it
  (multiple-value-bind (log) (stt-run '(stt-f) '((stt-f . :step) (stt-g . :next)))
    (is-equal '((:call stt-f) (:call stt-g) (:value stt-g) (:call stt-h) (:value stt-h) (:value stt-f)) (mapcar (lambda (e) (list (car e) (cadr e))) log)))
  ;; up: stop stepping for the rest of the function we are in (stt-g), then stop again in its caller
  (multiple-value-bind (log v) (stt-run '(stt-f) '((stt-f . :step) (stt-g . :step) (stt-leaf1 . :up)))
    (is-equal '(13) v)
    (is-equal '((:call stt-f) (:call stt-g) (:call stt-leaf1) (:value stt-g) (:call stt-h) (:value stt-h) (:value stt-f))
              (mapcar (lambda (e) (list (car e) (cadr e))) log)))
  ;; exit: finish without any more stepping, even after returning to an outer level
  (setq *stt-h-called* nil)
  (multiple-value-bind (log v) (stt-run '(stt-f) '((stt-f . :step) (stt-g . :step) (stt-leaf1 . :continue)))
    (is-equal '(13) v)
    (is-equal '((:call stt-f) (:call stt-g) (:call stt-leaf1)) (mapcar (lambda (e) (list (car e) (cadr e))) log))
    (is *stt-h-called*))                                    ; but it still ran to the end
  ;; quit: the evaluation is abandoned
  (setq *stt-h-called* nil)
  (multiple-value-bind (log v) (stt-run '(stt-f) '((stt-f . :step) (stt-g . :quit)))
    (is-equal nil v)
    (is-equal '((:call stt-f) (:call stt-g)) (mapcar (lambda (e) (list (car e) (cadr e))) log))
    (is (not *stt-h-called*))))

(deftest stepper-function-calls-and-trace-step
  (let ((log nil) (orig (symbol-function 'stt-g)))
    (flet ((handler (kind f data) (declare (ignore data)) (let ((n (stt-name-of f))) (when n (push (list kind n) log))) (if (eq kind :call) :step nil)))
      ;; step-function-call: from the first form of the body
      (is-equal 3 (step-function-call 'stt-g nil #'handler))
      (is-equal '((:call stt-leaf1) (:value stt-leaf1) (:call stt-leaf2) (:value stt-leaf2)) (reverse log))
      ;; a function without recorded source is called as a unit, with a note
      (let ((text (with-output-to-string (*standard-output*)
                    (is-equal 1 (step-function-call 'car '((1 2)) #'handler)))))       ; a system function: no source recorded
        (is (search "no recorded source" text)))
      ;; (trace (name :step)) single steps every call, with the interactive handler's window hook
      (setq log nil)
      (let ((*window-step-handler* (lambda (kind f data) (declare (ignore data)) (let ((n (stt-name-of f))) (when n (push (list kind n) log))) (if (eq kind :call) :next nil))))
        (eval '(trace (stt-g :step)))
        (unwind-protect (is-equal 3 (stt-g)) (eval '(untrace stt-g))))
      (is-equal '((:call stt-leaf1) (:value stt-leaf1) (:call stt-leaf2) (:value stt-leaf2)) (reverse log))
      (is-equal 3 (stt-g))
      (is (eq orig (symbol-function 'stt-g))))))

(defun stt-capture (thunk) (with-output-to-string (*standard-output*) (funcall thunk)))

(deftest breakpoints-set-clear-and-conditions
  (clear-all-breakpoints)
  (let ((log nil) (orig (symbol-function 'stt-sq)))
    (let ((*breakpoint-handler* (lambda (bp args) (push (list (%bp-name bp) args) log) (apply (%bp-original bp) args))))
      (set-breakpoint 'stt-sq)
      (is-equal 9 (stt-sq 3))
      (is-equal '((stt-sq (3))) log)
      (is (not (eq orig (symbol-function 'stt-sq))))
      ;; :once only the first call
      (setq log nil)
      (set-breakpoint 'stt-sq :conditional :once)
      (stt-sq 1) (stt-sq 2) (stt-sq 3)
      (is-equal '((stt-sq (1))) log)
      ;; :never, and a function of the arguments
      (setq log nil)
      (set-breakpoint 'stt-sq :conditional :never)
      (stt-sq 1)
      (is (null log))
      (set-breakpoint 'stt-sq :conditional (lambda (x) (> x 5)))
      (stt-sq 2) (stt-sq 9) (stt-sq 4)
      (is-equal '((stt-sq (9))) log)
      (is-equal 1 (length *breakpoints*))                       ; setting it again changed it, it did not add one
      ;; listing
      (let ((text (with-output-to-string (s) (show-breakpoints s))))
        (is (search "STT-SQ" text)) (is (search "taken 1 time" text)))
      ;; clearing restores the function
      (clear-breakpoint 'stt-sq)
      (is (eq orig (symbol-function 'stt-sq)))
      (is (null *breakpoints*))
      (signals-error (clear-breakpoint 'stt-sq))
      (is (search "No breakpoints" (with-output-to-string (s) (show-breakpoints s))))
      (set-breakpoint 'stt-sq) (set-breakpoint 'stt-leaf1)
      (is-equal 1 (clear-all-breakpoints 'stt-sq))
      (is-equal 1 (clear-all-breakpoints))
      (is-equal 0 (clear-all-breakpoints)))
    (is (eq orig (symbol-function 'stt-sq))))
  ;; refused: system functions, non-functions, bad options
  (signals-error (set-breakpoint 'car))
  (signals-error (set-breakpoint 'no-such-function-anywhere))
  (signals-error (set-breakpoint 'stt-sq :action :bogus))
  (signals-error (set-breakpoint 'stt-sq :conditional :bogus))
  (is (null *breakpoints*)))

(deftest breakpoints-show-actions
  (clear-all-breakpoints)
  (let ((*breakpoint-handler* (lambda (bp args) (%breakpoint-show bp args) (apply (%bp-original bp) args))))
    (set-breakpoint 'stt-sq :action :show-args)
    (let ((text (stt-capture (lambda () (stt-sq 7)))))
      (is (search "Breakpoint in STT-SQ: (STT-SQ 7)" text))
      (is (not (search "X = 7" text))))
    (set-breakpoint 'stt-sq :action :show-all)
    (let ((text (stt-capture (lambda () (stt-sq 7)))))
      (is (search "X = 7" text)))
    (set-breakpoint 'stt-sq :action nil)
    (is-equal "" (stt-capture (lambda () (stt-sq 7))))
    (let ((seen nil))
      (set-breakpoint 'stt-sq :action (lambda (x) (setq seen x)))
      (stt-sq 8)
      (is-equal 8 seen)))
  (clear-all-breakpoints))

(deftest breakpoints-debugger-and-single-step
  (clear-all-breakpoints)
  (let ((log nil))
    (set-breakpoint 'stt-g :action nil)
    ;; the Debugger offers CONTINUE and SINGLE-STEP; here the hook picks one
    (let ((*debugger-hook* (lambda (c hook) (declare (ignore c hook)) (invoke-restart 'continue))) (*stt-continue-log* nil))
      (declare (special *stt-continue-log*))
      (is-equal 3 (stt-g)))
    (let ((*window-step-handler* (lambda (kind f data) (declare (ignore data)) (let ((n (stt-name-of f))) (when n (push (list kind n) log))) (if (eq kind :call) :next nil)))
          (*debugger-hook* (lambda (c hook) (declare (ignore c hook)) (single-step))))
      (is-equal 3 (stt-g)))                                     ; the function ran under the stepper
    (is-equal '((:call stt-leaf1) (:value stt-leaf1) (:call stt-leaf2) (:value stt-leaf2)) (reverse log))
    (clear-all-breakpoints))
  (signals-error (single-step)))

;;; ---- the window stepper (needs the window-system test helpers of the full suite) ----

(defun stt-keys (&rest codes) (mapcar (lambda (c) (list :key c 0)) codes))

(deftest window-stepper-keys
  (when (fboundp 'make-test-wm)
    (let ((into (utf8-from-codes '(#x2192))) (back (utf8-from-codes '(#x2190))))
      ;; Space steps into stt-f, then U at stt-g does the rest of stt-f without stepping
      (multiple-value-bind (wm lw) (make-test-wm 60 110)
        (run-script wm (script-lines "(step (stt-f))") (stt-keys 32 117))
        (is (pane-has lw (format nil "~A (STT-F" into)))
        (is (pane-has lw (format nil "~A (STT-G" into)))
        (is (not (pane-has lw (format nil "~A (STT-LEAF1" into))))
        (is (pane-has lw (format nil "~A (STT-F) => 13" back)))
        (is (pane-has lw "=> 13"))
        (is (null (lw-step-cell lw))))
      ;; X exits stepping: no arrow after it, and the result still arrives
      (multiple-value-bind (wm lw) (make-test-wm 60 110)
        (run-script wm (script-lines "(step (stt-f))") (stt-keys 32 32 32 120))
        (is (pane-has lw (format nil "~A (STT-LEAF1" into)))
        (is (not (pane-has lw (format nil "~A (STT-H" into))))
        (is (pane-has lw "=> 13")))
      ;; Q abandons the evaluation
      (multiple-value-bind (wm lw) (make-test-wm 60 110)
        (setq *stt-h-called* nil)
        (run-script wm (script-lines "(step (stt-f))") (stt-keys 113))
        (is (pane-has lw "; No values"))
        (is (not *stt-h-called*)))
      ;; ? helps, T types the call in full, G grinds it, and the stepper goes on waiting; N then does the call
      (multiple-value-bind (wm lw) (make-test-wm 60 110)
        (run-script wm (script-lines "(step (stt-f))") (stt-keys 63 116 103 110))
        (is (pane-has lw "Space/S step into"))
        (is (pane-has lw "=> 13")))
      ;; with no more keys (a script that ends) the evaluation finishes without stepping
      (multiple-value-bind (wm lw) (make-test-wm 60 110)
        (run-script wm (script-lines "(step (stt-f))"))
        (is (pane-has lw "=> 13"))))))

(deftest window-stepper-breakpoint-key
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 60 110)
      ;; B enters the Debugger with STEP-FORM bound; restart 0 returns to the stepper, which X then leaves
      (run-script wm (script-lines "(step (stt-f))") (stt-keys 32 98) (script-lines "step-form" "0") (stt-keys 120))
      (is (pane-has lw "Stepper breakpoint"))
      (is (pane-has lw "=> (STT-G)"))
      (is (pane-has lw "=> 13"))
      (is (null (lw-debug lw)))
      (is (null (lw-step-cell lw))))))

(deftest window-breakpoint-commands-and-single-step
  (when (fboundp 'make-test-wm)
    (clear-all-breakpoints)
    (multiple-value-bind (wm lw) (make-test-wm 60 110)
      (run-script wm (script-lines ":set breakpoint stt-g :action show-args" ":show breakpoints" "(stt-g)")
                     (script-lines ":single step") (stt-keys 120) (script-lines ":clear all breakpoints"))
      (is (pane-has lw "Breakpoint set at the entry of STT-G"))
      (is (pane-has lw "Breakpoint in STT-G: (STT-G)"))
      (is (pane-has lw "Single step through STT-G"))          ; offered as a restart of the Debugger
      (is (pane-has lw "=> 3"))
      (is (pane-has lw "1 breakpoint cleared"))
      (is (null *breakpoints*))
      (is (null (lw-debug lw))))
    ;; the other commands, and the refusals
    (multiple-value-bind (wm lw) (make-test-wm 60 110)
      (run-script wm (script-lines ":show breakpoints"))
      (is (pane-has lw "No breakpoints are set"))
      (run-script wm (script-lines ":clear screen" ":set breakpoint car"))
      (is (pane-has lw "system function"))
      (run-script wm (script-lines ":clear screen" ":single step"))
      (is (pane-has lw "nothing to single step")))
    (clear-all-breakpoints)))

(deftest stepper-editor-commands-exist
  (is (get 'set-function-breakpoint '%ecommand))
  (is (get 'clear-function-breakpoint '%ecommand))
  (is (get 'list-function-breakpoints '%ecommand)))
