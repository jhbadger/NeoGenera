;;;; genera-gaps-tests.lisp -- who-line gauges, Edit Buffers, Edit Compiler Warnings and saved window layouts.
;;;; Uses make-test-wm (ui-tests.lisp), ed-lisp-wm (editor-tests.lisp) and test-tmp (core-tests.lisp).

(in-package :cl)

;;; ---- who-line gauges ----------------------------------------------------------------------------------------

(deftest wholine-gauges
  (is-equal "[###.....]" (%gauge-bar 0.4 8))
  (is-equal "[........]" (%gauge-bar -3 8))
  (is-equal "[########]" (%gauge-bar 7 8))
  (is-equal "12.5M" (%mb-string (* 12.5 1048576)))
  (is-equal "250M" (%mb-string (* 250 1048576)))
  (let ((old *wholine-gauges*))
    (unwind-protect
         (multiple-value-bind (wm lw) (make-test-wm 24 130)
           (declare (ignore lw))
           (setq *wholine-gauges* :on)
           (wm-draw wm)
           (is (screen-has wm "Heap ["))
           (is (screen-has wm "GC "))
           (setq *wholine-gauges* :off)
           (wm-draw wm)
           (is (not (screen-has wm "Heap ["))))
      (setq *wholine-gauges* old)))
  ;; a narrow screen drops the gauges rather than the title
  (let ((old *wholine-gauges*))
    (unwind-protect
         (multiple-value-bind (wm lw) (make-test-wm 24 50)
           (declare (ignore lw))
           (setq *wholine-gauges* :on) (wm-draw wm)
           (is (not (screen-has wm "Heap ["))))
      (setq *wholine-gauges* old)))
  (is (find-setting :wholine)))

;;; ---- Edit Buffers -------------------------------------------------------------------------------------------

(defun %eb-line-of (lb name)
  "The line of the *Edit Buffers* buffer LB that shows the buffer NAME (not counting the heading), or NIL."
  (dotimes (n (buf-nlines lb) nil)
    (when (and (> n 0) (search name (buf-line lb n))) (return n))))

(deftest edit-buffers
  (multiple-value-bind (wm ed) (make-editor-wm)
    (declare (ignore wm))
    (ed-get-buffer ed "ngeb-one" t) (ed-get-buffer ed "ngeb-two" t)
    (let ((two (ed-get-buffer ed "ngeb-two" t)))
      (buffer-set-text two "hello") (setf (buffer-modified two) t))
    (run-editor-command ed 'edit-buffers nil)
    (let ((lb (ed-buffer ed)))
      (is-equal "*Edit Buffers*" (buffer-name lb))
      (is-equal 'buffers-mode (buffer-mode lb))
      (is (buffer-read-only lb))
      (is (%eb-line-of lb "ngeb-one")) (is (%eb-line-of lb "ngeb-two"))
      (is (search "* ngeb-two" (buf-line lb (%eb-line-of lb "ngeb-two"))))       ; the modified mark
      (is (not (%eb-line-of lb "*Edit Buffers*")))                                  ; the list does not list itself
      ;; flag ngeb-one to be killed and run the flags
      (buf-goto lb (%eb-line-of lb "ngeb-one") 0)
      (run-editor-command ed 'edit-buffers-kill-flag nil)
      (is-equal #\K (char (buf-line lb (%eb-line-of lb "ngeb-one")) 0))
      (run-editor-command ed 'edit-buffers-execute nil)
      (is (not (ed-get-buffer ed "ngeb-one")))
      (is (ed-get-buffer ed "ngeb-two"))
      ;; a modified buffer asks before it is killed, and "no" keeps it
      (buf-goto lb (%eb-line-of lb "ngeb-two") 0)
      (run-editor-command ed 'edit-buffers-kill-flag nil)
      (run-editor-command ed 'edit-buffers-execute nil)
      (is (ed-get-buffer ed "ngeb-two"))                                            ; still there: waiting for the answer
      (ed-type-codes (window-wm ed) 110 111 13)                                     ; n o RET
      (is (ed-get-buffer ed "ngeb-two"))
      ;; unflag, then select it
      (buf-goto lb (%eb-line-of lb "ngeb-two") 0)
      (run-editor-command ed 'edit-buffers-select nil)
      (is-equal "ngeb-two" (buffer-name (ed-buffer ed))))))

;;; ---- Edit Compiler Warnings ---------------------------------------------------------------------------------

(defun %cw-kinds (b) (mapcar (lambda (w) (cons (car w) (symbol-name (cadr w)))) (buffer-compiler-warnings b)))

(deftest edit-compiler-warnings
  (multiple-value-bind (wm ed) (ed-lisp-wm)
    (declare (ignore wm))
    (let ((b (ed-buffer ed)))
      (ed-set ed (format nil "(defun ngcw-a () (ngcw-missing 1))~%(defun ngcw-b () ngcw-unbound-var)~%(defun ngcw-c () (ngcw-c))~%(defun ngcw-d () (ngcw-e))~%(defun ngcw-e () 1)~%"))
      (run-editor-command ed 'eval-buffer nil)
      (let ((k (%cw-kinds b)))
        (is (member '(:undefined-function . "NGCW-MISSING") k :test #'equal))
        (is (member '(:undefined-variable . "NGCW-UNBOUND-VAR") k :test #'equal))
        (is (not (member '(:undefined-function . "NGCW-C") k :test #'equal)))      ; recursion is not an error
        (is (not (member '(:undefined-function . "NGCW-E") k :test #'equal)))      ; defined later in the same buffer
        (is-equal 2 (length k)))
      (is (search "compiler warning" (ed-message ed)))
      ;; the list: a possibility per warning, in buffer order, and visiting one goes to its definition
      (run-editor-command ed 'list-compiler-warnings nil)
      (is-equal 2 (length (poss-entries (ed-possibilities ed))))
      (run-editor-command ed 'edit-compiler-warnings nil)
      (is-equal 0 (point-line b))
      (run-editor-command ed 'next-possibility nil)
      (is-equal 1 (point-line b))
      ;; supplying the missing function settles its warning
      (eval '(defun ngcw-missing (x) x))
      (is-equal '((:undefined-variable . "NGCW-UNBOUND-VAR")) (%cw-kinds b))
      ;; evaluating one definition again replaces only that definition's warnings
      (buf-goto b 1 0)
      (run-editor-command ed 'eval-defun nil)
      (is-equal '((:undefined-variable . "NGCW-UNBOUND-VAR")) (%cw-kinds b))
      (ed-set ed "(defun ngcw-b () 1)")
      (run-editor-command ed 'eval-buffer nil)
      (is-equal nil (%cw-kinds b))
      (run-editor-command ed 'edit-compiler-warnings nil)
      (is (search "No compiler warnings" (ed-message ed))))))

(deftest compiler-notes-are-off-by-default
  (is-equal :off *compiler-notes*)
  (eval '(defun ngcw-quiet () (ngcw-nothing-here 1)))
  (is-equal :off *compiler-notes*)
  (let ((*compiler-notes* nil))
    (eval '(defun ngcw-loud () (ngcw-nothing-here 1) ngcw-no-such-variable))
    (is-equal 2 (length *compiler-notes*))))

;;; ---- saved window layouts -----------------------------------------------------------------------------------

(defun %geom (w) (list (window-x w) (window-y w) (window-w w) (window-h w)))

(deftest window-layouts
  (let ((*settings-path* (test-tmp "layout-settings.lisp")) (*window-layouts* nil) (*window-layouts-loaded* nil))
    (multiple-value-bind (wm lw) (make-test-wm 30 100)
      (let ((w2 (make-instance 'listener-window :title "Second")))
        (wm-add-window wm w2)
        (wm-tile wm :vertical)
        (setf (window-x lw) 2 (window-y lw) 1 (window-w lw) 50 (window-h lw) 12
              (window-x w2) 20 (window-y w2) 8 (window-w w2) 60 (window-h w2) 15)
        (wm-raise wm lw)
        (let ((want-lw (%geom lw)) (want-w2 (%geom w2)))
          (save-window-layout "ngt-one" wm)
          (is-equal '("ngt-one") (window-layouts))
          ;; scramble everything, then restore
          (setf (window-x lw) 0 (window-y lw) 0 (window-w lw) 30 (window-h lw) 6
                (window-x w2) 0 (window-y w2) 0 (window-w w2) 30 (window-h w2) 6)
          (wm-raise wm w2)
          (multiple-value-bind (placed missing) (restore-window-layout "ngt-one" wm)
            (is-equal 2 placed) (is-equal nil missing))
          (is-equal want-lw (%geom lw)) (is-equal want-w2 (%geom w2))
          (is (eq lw (car (wm-windows wm))))                   ; the saved stacking order: lw in front
          (is-equal :vertical (wm-layout wm))
          ;; a window that is gone is reported (with :reopen nil), and the others are still placed
          (wm-close-window wm w2)
          (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-one" wm :reopen nil)
            (is-equal 1 placed) (is-equal 1 (length missing)) (is-equal 0 reopened))
          ;; and by default made again, since a Listener has a recipe
          (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-one" wm)
            (is-equal 2 placed) (is-equal nil missing) (is-equal 1 reopened))
          (is (find "Second" (wm-windows wm) :key #'window-title :test #'string=))                   ; the new window has the old title
          ;; layouts persist in their file and are read back
          (is (probe-file (window-layouts-path)))
          (setq *window-layouts* nil *window-layouts-loaded* nil)
          (is-equal '("ngt-one") (window-layouts))
          ;; names are checked; unknown layouts are errors; forgetting works
          (is (handler-case (progn (save-window-layout "bad name" wm) nil) (error () t)))
          (is (handler-case (progn (restore-window-layout "nope" wm) nil) (error () t)))
          (is (forget-window-layout "ngt-one"))
          (is-equal nil (window-layouts))
          (is (not (forget-window-layout "ngt-one"))))))))

(deftest layout-commands
  (let ((*settings-path* (test-tmp "layout-settings2.lisp")) (*window-layouts* nil) (*window-layouts-loaded* nil))
    (multiple-value-bind (wm lw) (make-test-wm 30 100)
      (declare (ignore lw))
      (let ((*wm* wm))
        (type-line wm ":save-layout ngt-cmd")
        (wm-draw wm)
        (is (screen-has wm "Saved layout ngt-cmd"))
        (type-line wm ":layouts") (wm-draw wm)
        (is (screen-has wm "ngt-cmd"))
        (type-line wm ":restore-layout ngt-cmd") (wm-draw wm)
        (is (screen-has wm "window"))
        (type-line wm ":forget-layout ngt-cmd") (wm-draw wm)
        (is (screen-has wm "Forgot layout ngt-cmd"))))))
