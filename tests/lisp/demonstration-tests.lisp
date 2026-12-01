;;;; demonstration-tests.lisp -- the Demonstrations Facility.

(in-package :cl)

(defvar *dmt-log* nil)
(defvar *dmt-eager* 0)

(define-demonstration dmt-basic ((size 5 '(integer 0 100)) (label "x"))
    (:instructions "Sit back and relax." :background-information (lambda (s) (format s "Made up for tests, ~D.~%" 42))
     :legal-notice "Copyright (c) nobody." :initializer (lambda () (push :init *dmt-log*)))
    "Counts to a number."
  (push (list :ran size label) *dmt-log*)
  (list size label))

(defun dmt-text (thunk) (with-output-to-string (s) (funcall thunk s)))

(deftest demonstrations-define-and-run
  (setq *dmt-log* nil)
  (is-equal '(5 "x") (run-demonstration "dmt-basic" :show-instructions :no))
  (is-equal '((:ran 5 "x") :init) *dmt-log*)                    ; initialized first, once
  (run-demonstration 'dmt-basic :show-instructions :no)
  (is-equal '(:ran 5 "x") (first *dmt-log*))
  (is-equal 1 (count :init *dmt-log*))
  ;; options give the parameters; types are checked
  (is-equal '(10 "y") (run-demonstration "DMT-BASIC" :show-instructions :no :options '(:size 10 :label "y")))
  (signals-error (run-demonstration "dmt-basic" :show-instructions :no :options '(:size 1000)))
  (signals-error (run-demonstration "dmt-basic" :show-instructions :no :options '(:size "ten")))
  ;; instructions are shown unless declined
  (is (search "Sit back" (with-output-to-string (s) (run-demonstration "dmt-basic" :stream s))))
  (is (not (search "Sit back" (with-output-to-string (s) (run-demonstration "dmt-basic" :stream s :show-instructions :no)))))
  ;; force re-runs the initializer
  (setq *dmt-log* nil)
  (initialize-demonstration "dmt-basic")
  (is (null *dmt-log*))
  (initialize-demonstration "dmt-basic" :force t)
  (is-equal '(:init) *dmt-log*))

(deftest demonstrations-text
  (is-equal (format nil "Dmt-Basic: Counts to a number.~%") (dmt-text (lambda (s) (show-demonstration-summary "dmt-basic" s))))
  (is-equal (format nil "Sit back and relax.~%") (dmt-text (lambda (s) (show-demonstration-instructions "dmt-basic" s))))
  (is-equal (format nil "Made up for tests, 42.~%") (dmt-text (lambda (s) (show-demonstration-background-information "dmt-basic" s))))
  (is-equal (format nil "Copyright (c) nobody.~%") (dmt-text (lambda (s) (show-demonstration-legal-notice "dmt-basic" s))))
  (define-demonstration dmt-bare () () "Has nothing else." 1)
  (is (search "has no legal notice" (dmt-text (lambda (s) (show-demonstration-legal-notice "dmt-bare" s)))))
  (is (search "has no instructions" (dmt-text (lambda (s) (show-demonstration-instructions "dmt-bare" s)))))
  (is-equal 1 (run-demonstration "dmt-bare"))
  (signals-error (define-demonstration dmt-pretty () (:pretty-name "Something else") "x" 1)))

(deftest demonstrations-restrictions-and-systems
  (define-demonstration dmt-window () (:restrictions '(:window-system-only)) "Needs windows." :ran)
  (define-demonstration dmt-big () (:restrictions '(:large-screen-only :local-terminal-only)) "Needs a big screen." :ran)
  (define-demonstration dmt-local () (:restrictions '(:local-screen-only :local-terminal-only)) "Always local." :ran)
  (let ((*wm* nil))
    (is (search "--ui" (handler-case (run-demonstration "dmt-window") (error (c) (princ-to-string c)))))
    (is (search "large screen" (handler-case (run-demonstration "dmt-big") (error (c) (princ-to-string c)))))
    (is-equal :ran (run-demonstration "dmt-local")))
  ;; a required system that does not exist is an error when the demonstration is initialized
  (define-demonstration dmt-needs () (:required-systems '("no-such-system-anywhere")) "Needs a system." :ran)
  (signals-error (run-demonstration "dmt-needs"))
  ;; :initialize true initializes it as soon as it is defined
  (setq *dmt-eager* 0)
  (define-demonstration dmt-eager () (:initialize t :initializer (lambda () (setq *dmt-eager* (+ 1 *dmt-eager*)))) "Eager." :ran)
  (is-equal 1 *dmt-eager*)
  (run-demonstration "dmt-eager")
  (is-equal 1 *dmt-eager*))


(defun dmt-make-demo-dir ()
  (let ((dir (format nil "/tmp/ng-demos-~D-~D" (get-universal-time) (random 1000000))))
    (ensure-directories-exist (%string-concat dir "/x"))
    dir))

(defun dmt-write (dir file text)
  (with-open-file (s (%string-concat dir "/" file) :direction :output :if-exists :supersede) (write-string text s)))

(deftest demonstrations-definition-files-load-lazily
  (let* ((dir (dmt-make-demo-dir)) (*demonstration-pathnames* (list (%string-concat dir "/*.demo"))))
    (dmt-write dir "dmt-lazy.demo" "(define-demonstration dmt-lazy () (:instructions \"Lazy.\") \"Loaded from a file.\" :from-file)")
    (dmt-write dir "dmt-wrong.demo" "(define-demonstration dmt-other () () \"Defines the wrong name.\" 1)")
    (multiple-value-bind (loaded unloaded) (demonstration-names)
      (is (member "DMT-BASIC" loaded :test #'string=))
      (is (member "DMT-LAZY" unloaded :test #'string=))                       ; found, not loaded
      (is (not (member "DMT-LAZY" loaded :test #'string=))))
    (is (null (find-demonstration "dmt-lazy" :load nil)))
    (is-equal :from-file (run-demonstration "dmt-lazy" :show-instructions :no))      ; running it loads the file
    (multiple-value-bind (loaded unloaded) (demonstration-names)
      (is (member "DMT-LAZY" loaded :test #'string=))
      (is (not (member "DMT-LAZY" unloaded :test #'string=))))
    (is (search "did not define a demonstration called DMT-WRONG"
                (handler-case (find-demonstration "dmt-wrong") (error (c) (princ-to-string c)))))
    ;; the names the facility lists as loaded keep the order of definition within the sorted list
    (is-equal (sort (copy-list (demonstration-names)) #'string<) (demonstration-names))))

(deftest demonstrations-name-lookup
  (define-demonstration dmt-zebra-one () () "One." 1)
  (define-demonstration dmt-zebra-two () () "Two." 2)
  (is-equal 1 (run-demonstration "dmt-zebra-o"))                              ; a unique prefix
  (is (search "ambiguous" (handler-case (run-demonstration "dmt-zebra") (error (c) (princ-to-string c)))))
  (is (search "There is no demonstration called" (handler-case (run-demonstration "no-such-demo-xyz") (error (c) (princ-to-string c)))))
  ;; redefining replaces
  (define-demonstration dmt-zebra-one () () "One again." :again)
  (is-equal :again (run-demonstration "dmt-zebra-one"))
  (is-equal 1 (count "DMT-ZEBRA-ONE" (demonstration-names) :test #'string=)))

(deftest demonstrations-shipped-files
  ;; every definition file shipped in examples/demos/ defines the demonstration its name says, and the hello example runs
  (let ((*demonstration-pathnames* (list "examples/demos/*.demo")))
    (let ((files (directory "examples/demos/*.demo")))
      (is (>= (length files) 15))
      (dolist (f files)
        (let* ((name (pathname-name f)) (d (find-demonstration name)))
          (is (string-equal name (%dm-name d)))
          (is (> (length (%dm-summary d)) 10))
          (is (stringp (%dm-instructions d))))))
    (let ((text (unwind-protect (with-output-to-string (*standard-output*) (run-demonstration "example-hello" :show-instructions :no))
                  (fmakunbound 'fact))))                ; the example defines FACT, a symbol every package shares
      (is (search "20! = 2432902008176640000" text)))
    (is (search "examples/01-hello.lisp"
                (with-output-to-string (s) (show-demonstration-instructions "example-hello" s))))
    (signals-error (load-example "no-such-example.lisp"))))

(deftest demonstrations-window-system-ones
  ;; the graphics demos and the games are registered as demonstrations that need the window system
  (let ((names (demonstration-names)))
    (is (member "BOIDS" names :test #'string=))
    (is (member "REVERSI" names :test #'string=)))
  (let ((*wm* nil))
    (is (search "--ui" (handler-case (run-demonstration "reversi") (error (c) (princ-to-string c))))))
  (is (search "Reversi" (dmt-text (lambda (s) (show-demonstration-summary "reversi" s))))))

(deftest demonstrations-listener-commands
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 50 110)
      (let* ((dir (dmt-make-demo-dir)) (*demonstration-pathnames* (list "examples/demos/*.demo" (%string-concat dir "/*.demo"))))
        (dmt-write dir "dmt-unloaded.demo" "(define-demonstration dmt-unloaded () () \"Not loaded until used.\" 1)")
        (run-script wm (script-lines ":show demonstration names"))
        (is (pane-has lw "Loaded demonstrations:"))
        (is (pane-has lw "Counts to a number."))
        (is (pane-has lw "Not loaded yet"))
        (is (pane-has lw "Dmt-Unloaded"))
        (run-script wm (script-lines ":clear screen" ":show demonstration summary dmt-basic"))
        (is (pane-has lw "Dmt-Basic: Counts to a number."))
        (run-script wm (script-lines ":clear screen" ":show demonstration instructions dmt-basic"))
        (is (pane-has lw "Sit back and relax."))
        (run-script wm (script-lines ":clear screen" ":show demonstration legal notice dmt-basic"))
        (is (pane-has lw "Copyright (c) nobody."))
        (run-script wm (script-lines ":clear screen" ":show demonstration background information dmt-basic"))
        (is (pane-has lw "Made up for tests"))
        (setq *dmt-log* nil)
        (run-script wm (script-lines ":clear screen" ":run demonstration dmt-basic :show instructions no :options (:size 7)"))
        (is-equal '(:ran 7 "x") (first *dmt-log*))
        (run-script wm (script-lines ":clear screen" ":run demonstration dmt-basic"))
        (is (pane-has lw "Sit back and relax."))
        (run-script wm (script-lines ":clear screen" ":initialize demonstration dmt-basic :force yes"))
        (is (pane-has lw "is initialized"))
        (run-script wm (script-lines ":clear screen" ":run demonstration example-hello"))
        (is (pane-has lw "20! = 2432902008176640000"))
        (fmakunbound 'fact)
        ;; the names are presentations whose default command runs the demonstration
        (let ((cmd (default-pcommand 'demonstration)))
          (is-equal 'demonstration-run (pcmd-name cmd)))
        ;; a demonstration that needs windows runs from a window Listener
        (run-script wm (script-lines ":clear screen" ":run demonstration boids"))
        (is (not (pane-has lw "--ui")))))))
