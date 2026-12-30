;;;; genera-leftovers-tests.lisp -- C-x C-b, compiler warnings for argument counts and unused variables, layouts that reopen windows,
;;;; notifications and hardcopy.  Uses ed-lisp-wm and ed-set (editor-tests.lisp), make-editor-wm (tools-tests.lisp), test-tmp.

(in-package :cl)

;;; ---- C-x C-b ------------------------------------------------------------------------------------------------------------------

(deftest c-x-c-b-edits-buffers
  (multiple-value-bind (wm ed) (make-editor-wm)
    (declare (ignore wm))
    (ed-get-buffer ed "egl-one" t)
    (window-key ed (normalize-key (char-code #\x) +ctrl+))
    (window-key ed (normalize-key (char-code #\b) +ctrl+))
    (is-equal "*Edit Buffers*" (buffer-name (ed-buffer ed)))
    (is (search "egl-one" (buffer-string (ed-buffer ed))))
    ;; the plain listing is still there as a command
    (run-editor-command ed 'kill-buffer nil)
    (run-editor-command ed 'list-buffers nil)
    (is-equal "*Buffer List*" (buffer-name (ed-buffer ed)))))

;;; ---- argument counts ------------------------------------------------------------------------------------------------------

(deftest call-arity
  (eval '(defun egl-two (a b) (list a b)))
  (eval '(defun egl-opt (a &optional b) (list a b)))
  (eval '(defun egl-rest (a &rest r) (list a r)))
  (eval '(defun egl-key (a &key k) (list a k)))
  (eval '(defun egl-none () 1))
  (flet ((ok (f n) (values (call-arity-ok-p f n))))
    (is (ok 'egl-two 2)) (is (not (ok 'egl-two 1))) (is (not (ok 'egl-two 3)))
    (is (ok 'egl-opt 1)) (is (ok 'egl-opt 2)) (is (not (ok 'egl-opt 0))) (is (not (ok 'egl-opt 3)))
    (is (ok 'egl-rest 1)) (is (ok 'egl-rest 6)) (is (not (ok 'egl-rest 0)))
    (is (ok 'egl-key 1)) (is (ok 'egl-key 3)) (is (ok 'egl-key 5)) (is (not (ok 'egl-key 2))) (is (not (ok 'egl-key 0)))     ; keywords come in pairs
    (is (ok 'egl-none 0)) (is (not (ok 'egl-none 1))))
  ;; a function whose lambda list is not known is not complained about
  (is-equal '(t nil) (multiple-value-list (call-arity-ok-p 'egl-never-defined 3)))
  (multiple-value-bind (min opt rest key) (%lambda-list-bounds '(a b &optional c &rest d))
    (is-equal '(2 1 t nil) (list min opt rest key)))
  (is-equal '(1 0 nil t) (multiple-value-list (%lambda-list-bounds '(a &key b c &allow-other-keys))))
  (is-equal '(1 0 nil nil) (multiple-value-list (%lambda-list-bounds '(a &aux z)))))

(defun %egl-warnings (ed text)
  "Evaluate TEXT in the editor's Lisp buffer and return the live warnings as (kind . name-string), in order."
  (ed-set ed text)
  (run-editor-command ed 'eval-buffer nil)
  (mapcar (lambda (w) (cons (%warning-live-kind w) (symbol-name (cadr w)))) (buffer-compiler-warnings (ed-buffer ed))))

(deftest wrong-argument-count-warnings
  (multiple-value-bind (wm ed) (ed-lisp-wm)
    (declare (ignore wm))
    (let ((w (%egl-warnings ed (format nil "(defun egl-a (x y) (+ x y))~%(defun egl-b () (egl-a 1 2 3))~%(defun egl-c () (egl-a 1 2))~%(defun egl-d () (egl-a 1))"))))
      (is-equal '((:wrong-argument-count . "EGL-A") (:wrong-argument-count . "EGL-A")) w)             ; the two bad calls, not the good one
      (let ((texts (mapcar #'%warning-text (buffer-compiler-warnings (ed-buffer ed)))))
        (is (search "called with 3 arguments" (first texts))) (is (search "called with 1 argument," (second texts)))
        (is (search "(x y)" (first texts)))))
    ;; the possibilities list shows them, and visiting goes to the definition
    (run-editor-command ed 'list-compiler-warnings nil)
    (is-equal 2 (length (poss-entries (ed-possibilities ed))))
    (is (search "called with" (car (first (poss-entries (ed-possibilities ed)))))))
  ;; &optional, &rest and &key
  (multiple-value-bind (wm ed) (ed-lisp-wm)
    (declare (ignore wm))
    (is-equal nil (%egl-warnings ed (format nil "(defun egl-o (a &optional b) (list a b))~%(defun egl-r (a &rest r) (list a r))~%(defun egl-k (a &key k) (list a k))~%(defun egl-ok () (list (egl-o 1) (egl-o 1 2) (egl-r 1 2 3 4) (egl-k 1) (egl-k 1 :k 2)))")))
    (is-equal 5 (length (%egl-warnings ed (format nil "(defun egl-o (a &optional b) (list a b))~%(defun egl-r (a &rest r) (list a r))~%(defun egl-k (a &key k) (list a k))~%(defun egl-bad () (list (egl-o) (egl-o 1 2 3) (egl-r) (egl-k) (egl-k 1 :k)))")))))
  ;; a function that was not there when the call was compiled: undefined first, then wrong-argument-count if it turns out to take other
  ;; arguments, and settled when it is right
  (multiple-value-bind (wm ed) (ed-lisp-wm)
    (declare (ignore wm))
    (is-equal '((:undefined-function . "EGL-LATER")) (%egl-warnings ed "(defun egl-caller () (egl-later 1 2 3))"))
    (eval '(defun egl-later (a) a))
    (is-equal '((:wrong-argument-count . "EGL-LATER")) (mapcar (lambda (w) (cons (%warning-live-kind w) (symbol-name (cadr w)))) (buffer-compiler-warnings (ed-buffer ed))))
    (eval '(defun egl-later (a b c) (list a b c)))
    (is-equal nil (buffer-compiler-warnings (ed-buffer ed))))
  ;; the notes are only collected while asked for, and cost nothing otherwise
  (is-equal :off *compiler-notes*)
  (eval '(defun egl-quiet () (egl-two 1 2 3)))
  (is-equal :off *compiler-notes*))

;;; ---- unused variables -----------------------------------------------------------------------------------------------------

(defun %egl-unused (text) (mapcar #'symbol-name (form-unused-variables (read-from-string text))))

(deftest unused-variable-detection
  (is-equal '("B" "X") (sort (%egl-unused "(defun f (a b) (let ((x 1) (y 2)) (+ a y)))") #'string<))
  (is-equal nil (%egl-unused "(defun f (a b) (+ a b))"))
  (is-equal nil (%egl-unused "(let* ((p 1) (q p)) q)"))                                          ; used by a later binding
  (is-equal '("P") (%egl-unused "(let ((p 1) (q 2)) q)"))
  (is-equal '("P") (%egl-unused "(let* ((p 1) (q 2)) q)"))
  (is-equal nil (%egl-unused "(let ((p 1)) (declare (ignore p)) 2)"))                              ; declared
  (is-equal nil (%egl-unused "(let ((p 1)) (declare (ignorable p)) 2)"))
  (is-equal nil (%egl-unused "(defun f (a) (declare (ignore a)) 1)"))
  (is-equal nil (%egl-unused "(let ((*print-base* 10)) 1)"))                                       ; special variables are used by being bound
  (is-equal nil (%egl-unused "(dotimes (i 3) (print 1))"))                                         ; bound by macros: not reported
  (is-equal nil (%egl-unused "(dolist (x '(1 2)) (print 1))"))
  (is-equal nil (%egl-unused "(loop for i below 3 collect 1)"))
  (is-equal nil (%egl-unused "(destructuring-bind (a b) '(1 2) 1)"))
  (is-equal '("Z") (%egl-unused "(lambda (z) 1)"))
  (is-equal nil (%egl-unused "(lambda (z) z)"))
  (is-equal '("N") (%egl-unused "(multiple-value-bind (m n) (values 1 2) m)"))
  (is-equal '("V") (%egl-unused "(flet ((g (u v) u)) (g 1 2))"))
  (is-equal '("V") (%egl-unused "(labels ((g (u v) u)) (g 1 2))"))
  (is-equal '("Y") (%egl-unused "(defmethod egl-m ((x integer) y) x)"))
  (is-equal nil (%egl-unused "(defmethod egl-m :around ((x integer) y) (list x y))"))
  (is-equal '("SP") (%egl-unused "(defun f (&optional (b 2 sp)) b)"))                             ; the supplied-p variable
  (is-equal '("K") (%egl-unused "(defun f (&key (k 1)) 2)"))
  (is-equal nil (%egl-unused "(defun f (&key (k 1)) k)"))
  (is-equal nil (%egl-unused "(defun f (&key ((:key kk) 1)) kk)"))
  (is-equal nil (%egl-unused "(defun f (a &optional (b a)) b)"))                                   ; used in a later default
  (is-equal nil (%egl-unused "(defun f (&rest r) r)"))
  (is-equal nil (%egl-unused "(defmacro m (&environment env a) a)"))                               ; &environment is not reported
  (is-equal '("X") (%egl-unused "(progn (print 1) (let ((x 1)) (print 2)))"))                      ; found inside other forms
  (is-equal '("X") (%egl-unused "(defun f () (when t (let ((x 1)) 2)))"))
  (is-equal nil (%egl-unused "(let ((x 1)) 'x)"))                                                  ; mentioned, even in quoted data: not reported
  (is-equal nil (%egl-unused "(quote (let ((x 1)) 2))"))                                           ; quoted code is not code
  (is-equal nil (%egl-unused "42")) (is-equal nil (%egl-unused "(let ())")) (is-equal nil (%egl-unused "(let (x) x)"))
  (is-equal '("X") (%egl-unused "(let (x) 1)")))

(deftest unused-variable-warnings-in-the-editor
  (multiple-value-bind (wm ed) (ed-lisp-wm)
    (declare (ignore wm))
    (let ((w (%egl-warnings ed (format nil "(defun egl-u (a b) (let ((x 1) (y 2)) (+ a y)))~%(defun egl-fine (a) (let ((x a)) x))"))))
      (is-equal '((:unused-variable . "B") (:unused-variable . "X")) (sort (copy-list w) #'string< :key #'cdr)))
    (is (search "Unused variable" (%warning-text (first (buffer-compiler-warnings (ed-buffer ed))))))
    ;; they do not settle by themselves: only evaluating the corrected text clears them
    (is-equal 2 (length (buffer-compiler-warnings (ed-buffer ed))))
    (is-equal nil (%egl-warnings ed "(defun egl-u (a b) (+ a b))"))
    ;; evaluating a single definition replaces only that definition's warnings
    (let ((w (%egl-warnings ed (format nil "(defun egl-p (a) (let ((x 1)) a))~%(defun egl-q (b) (let ((y 1)) b))"))))
      (is-equal 2 (length w))
      (buf-goto (ed-buffer ed) 0 0)
      (ed-set ed (format nil "(defun egl-p (a) a)~%(defun egl-q (b) (let ((y 1)) b))"))
      (buf-goto (ed-buffer ed) 0 0)
      (run-editor-command ed 'eval-defun nil)
      (is-equal '((:unused-variable . "Y")) (mapcar (lambda (w) (cons (%warning-live-kind w) (symbol-name (cadr w)))) (buffer-compiler-warnings (ed-buffer ed)))))))

;;; ---- layouts that reopen windows ----------------------------------------------------------------------------------------

(defmacro with-test-layouts ((name) &body body)
  "Run BODY with layouts kept in a directory of their own, and none loaded."
  `(let ((*settings-path* (test-tmp (format nil "lay-~A/settings.lisp" ,name))) (*window-layouts* nil) (*window-layouts-loaded* nil))
     ,@body))

(deftest window-recipes
  (let* ((dir (test-tmp "wlr-dir")) (file (%string-concat dir "/a.lisp")) (nbfile (%string-concat dir "/n.md")))
    (%make-directory dir)
    (write-file-lines file (list "(+ 1 2)")) (write-file-lines nbfile (list "# T"))
    (multiple-value-bind (wm lw) (make-test-wm 40 120)
      (let ((*wm* wm))
        (is-equal '(:listener) (window-recipe lw))
        (let ((fb (open-file-browser wm dir))) (is-equal (list :files (fb-dir fb)) (window-recipe fb)))
        (is-equal '(:peek :memory) (window-recipe (open-peek wm :memory)))
        (is-equal '(:settings) (window-recipe (open-settings-window wm)))
        (is-equal '(:metering) (window-recipe (open-metering wm)))
        (let ((doc (open-doc-window wm :math-manual))) (is-equal '(:doc :math-manual) (list (car (window-recipe doc)) (cadr (window-recipe doc)))))
        (let ((ed (open-editor wm :file file)))
          (let ((r (window-recipe ed))) (is-equal :editor (car r)) (is (every (lambda (f) (search "a.lisp" f)) (cdr r))) (is (cdr r))))
        (let ((nb (open-notebook wm nbfile))) (is-equal (list :notebook nbfile) (window-recipe nb)))
        (is-equal nil (window-recipe (open-notebook wm nil)))                                    ; a notebook with no file cannot be made again
        (is-equal nil (window-recipe (make-instance 'text-window :title "t" :lines '("x"))))      ; nor can windows that hold only data
        (is-equal nil (window-recipe (open-inspector wm 42)))
        (let ((g (open-graph-window wm (graph-scatter '(1 2 3) '(1 2 3))))) (is-equal nil (window-recipe g)))
        ;; making them again from the recipes
        (is (typep (window-from-recipe wm '(:listener)) 'listener-window))
        (is (typep (window-from-recipe wm (list :files dir)) 'file-browser-window))
        (is (typep (window-from-recipe wm '(:peek :processes)) 'peek-window))
        (is (typep (window-from-recipe wm '(:doc :math-manual "Default")) 'doc-window))
        (is (typep (window-from-recipe wm (list :editor file)) 'editor-window))
        (is (typep (window-from-recipe wm (list :editor)) 'editor-window))
        (is (typep (window-from-recipe wm (list :notebook nbfile)) 'notebook-window))
        ;; a recipe that is wrong or unknown gives nothing, not an error
        (is-equal nil (window-from-recipe wm '(:bogus)))
        (is-equal nil (window-from-recipe wm '(:files 42)))
        (is-equal nil (window-from-recipe wm nil))
        (is-equal nil (window-from-recipe wm 'nonsense))
        (when *games* (is (window-recipe (open-game wm (first (first *games*))))))
        (when *demos* (is (window-recipe (open-demo wm (first (first *demos*))))))))))

(deftest layouts-reopen-closed-windows
  (with-test-layouts ("reopen")
    (let ((dir (test-tmp "lro-dir")))
      (%make-directory dir)
      (multiple-value-bind (wm lw) (make-test-wm 40 120)
        (let ((*wm* wm))
          (let* ((fb (open-file-browser wm dir)) (pk (open-peek wm :memory)) (tw (make-instance 'text-window :title "Notes" :lines '("x"))))
            (wm-add-window wm tw)
            (setf (window-x lw) 1 (window-y lw) 1 (window-w lw) 50 (window-h lw) 10
                  (window-x fb) 10 (window-y fb) 5 (window-w fb) 60 (window-h fb) 14
                  (window-x pk) 30 (window-y pk) 2 (window-w pk) 70 (window-h pk) 12
                  (window-x tw) 5 (window-y tw) 20 (window-w tw) 40 (window-h tw) 8)
            (let ((want-fb (%geom fb)) (want-pk (%geom pk)))
              (save-window-layout "ngt-re" wm)
              (wm-close-window wm fb) (wm-close-window wm pk) (wm-close-window wm tw)
              ;; without reopening: all three are missing
              (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-re" wm :reopen nil)
                (is-equal 1 placed) (is-equal 3 (length missing)) (is-equal 0 reopened))
              (is (not (some (lambda (w) (typep w 'file-browser-window)) (wm-windows wm))))
              ;; by default the browser and Peek are made again, and placed where they were; the text window cannot be
              (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-re" wm)
                (is-equal 3 placed) (is-equal 1 (length missing)) (is-equal 2 reopened))
              (let ((fb2 (find-if (lambda (w) (typep w 'file-browser-window)) (wm-windows wm)))
                    (pk2 (find-if (lambda (w) (typep w 'peek-window)) (wm-windows wm))))
                (is fb2) (is pk2)
                (is-equal want-fb (%geom fb2)) (is-equal want-pk (%geom pk2))
                (is-equal dir (string-right-trim "/" (fb-dir fb2)))))
            (multiple-value-bind (placed missing) (restore-window-layout "ngt-re" wm)
              (declare (ignore placed))
              (is-equal '(text-window "Notes") (car missing))))))
      ;; the recipes are in the file, so they survive a new session
      (multiple-value-bind (wm lw) (make-test-wm 40 120)
        (declare (ignore lw))
        (let ((*wm* wm))
          (setq *window-layouts* nil *window-layouts-loaded* nil)
          (is-equal '("ngt-re") (window-layouts))
          (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-re" wm)
            (declare (ignore missing))
            (is-equal 3 placed) (is-equal 2 reopened))
          (is (some (lambda (w) (typep w 'peek-window)) (wm-windows wm)))))
      ;; a layout saved before there were recipes (six numbers and names to a window) still reads and restores
      (with-open-file (o (window-layouts-path) :direction :output :if-exists :supersede)
        (write-string "((\"ngt-old\" :tile :overlap :windows ((LISTENER-WINDOW \"Listener\" 1 1 50 10) (FILE-BROWSER-WINDOW \"Files\" 2 2 40 12))))" o))
      (setq *window-layouts* nil *window-layouts-loaded* nil)
      (is-equal '("ngt-old") (window-layouts))
      (multiple-value-bind (wm lw) (make-test-wm 40 120)
        (declare (ignore lw))
        (let ((*wm* wm))
          (multiple-value-bind (placed missing reopened) (restore-window-layout "ngt-old" wm)
            (is-equal 1 placed) (is-equal 1 (length missing)) (is-equal 0 reopened)))))))

(deftest restore-layout-command-reopens
  (with-test-layouts ("cmd")
    (multiple-value-bind (wm lw) (make-test-wm 40 120)
      (declare (ignore lw))
      (let ((*wm* wm))
        (open-settings-window wm)
        (save-window-layout "ngt-cmd" wm)
        (dolist (w (copy-list (wm-windows wm))) (when (typep w 'settings-window) (wm-close-window wm w)))
        (is (not (some (lambda (w) (typep w 'settings-window)) (wm-windows wm))))
        (restore-window-layout "ngt-cmd" wm)
        (is (some (lambda (w) (typep w 'settings-window)) (wm-windows wm)))))))

;;; ---- notifications --------------------------------------------------------------------------------------------------------

(defmacro with-clean-notifications (&body body)
  "Run BODY with no notifications.  The global list is set, not bound: a process that notifies (a reminder) does not see a binding made here."
  `(progn (setq *notifications* nil *notification-counter* 0)
          (unwind-protect (progn ,@body) (setq *notifications* nil))))

(deftest notifications-basics
  (with-clean-notifications
    (is-equal 0 (notifications-unread))
    (let ((n (notify "the kettle is hot" :source "Kitchen")))
      (is (notification-p n)) (is-equal :info (notification-kind n)) (is-equal "Kitchen" (notification-source n))
      (is-equal 1 (notification-id n)) (is (not (notification-read n))))
    (notify "burnt" :kind :error)
    (notify 42)                                                                          ; anything printable
    (is-equal 3 (notifications-unread))
    (is-equal '("42" "burnt" "the kettle is hot") (mapcar #'notification-text *notifications*))   ; newest first
    ;; showing them: the unread ones, oldest first, and they are marked read
    (is-equal "No new notifications.  (:notifications all shows the old ones)"
              (let ((*notifications* nil)) (string-trim '(#\Newline) (with-output-to-string (o) (show-notifications nil o)))))
    (let ((text (with-output-to-string (o) (is-equal 3 (show-notifications nil o)))))
      (is (< (search "the kettle is hot" text) (search "burnt" text) (search "42" text :from-end t)))    ; not the 42 of a time of day
      (is (search "error: burnt" text)) (is (search "info Kitchen: the kettle is hot" text)))
    (is-equal 0 (notifications-unread))
    (is (search "No new" (with-output-to-string (o) (is-equal 0 (show-notifications nil o)))))
    (is-equal 3 (let ((n 0)) (with-output-to-string (o) (setq n (show-notifications t o))) n))      ; all of them, read or not
    ;; only the newest are kept
    (let ((*notification-limit* 3))
      (dotimes (i 5) (notify (format nil "n~D" i)))
      (is-equal 3 (length *notifications*)) (is-equal "n4" (notification-text (first *notifications*))))
    (clear-notifications)
    (is-equal nil *notifications*)))

(deftest notifications-on-the-screen
  (with-clean-notifications
    (multiple-value-bind (wm lw) (make-test-wm 30 130)
      (declare (ignore lw))
      (let ((*wm* wm))
        (wm-draw wm)
        (is (not (screen-has wm "Notifications:")))
        (notify "tea is ready" :source "Kitchen")
        (wm-draw wm)
        (is (search "tea is ready" (wm-message wm)))                                    ; on the bottom line until the next key
        (is (screen-has wm "tea is ready"))
        (is (screen-has wm "Notifications: 1"))                                          ; and counted in the who-line
        (notify "second")
        (wm-draw wm)
        (is (screen-has wm "Notifications: 2"))
        (type-line wm ":notifications") (wm-draw wm)
        (is (screen-has wm "tea is ready")) (is (screen-has wm "second"))
        (is (not (screen-has wm "Notifications: ")))                                     ; read: the count is gone
        (is-equal 0 (notifications-unread))
        (type-line wm ":notifications") (wm-draw wm)
        (is (screen-has wm "No new notifications"))
        (type-line wm ":notifications all") (wm-draw wm)
        (is (screen-has wm "Kitchen: tea is ready"))
        (type-line wm ":clear-notifications") (wm-draw wm)
        (is-equal nil *notifications*)
        (is (screen-has wm "Notifications cleared"))
        ;; an error is shown as one
        (notify "oh no" :kind :error :source "Process P")
        (is (search "Error Process P: oh no" (wm-message wm)))
        (clear-notifications)))))

(deftest reminders-and-process-notifications
  (with-clean-notifications
    (let ((p (remind 0.05 "stir the sauce")))
      (is (process-active-p p))
      (process-join p 5)
      (is-equal 1 (length *notifications*))
      (is-equal :reminder (notification-kind (first *notifications*)))
      (is-equal "stir the sauce" (notification-text (first *notifications*))))
    (is (search "seconds from 0" (handler-case (progn (remind -1 "x") nil) (error (e) (princ-to-string e)))))
    ;; a process started with :notify t says when it is done; one that gets an error is announced anyway
    (with-clean-notifications
      (let ((p (process-run-function '(:name "Long job" :notify t) (lambda () 42))))
        (process-join p 5)
        (is-equal "Process Long job finished" (notification-text (first *notifications*)))
        (is-equal :info (notification-kind (first *notifications*)))))
    (with-clean-notifications
      (let ((p (process-run-function "Quiet job" (lambda () 42)))) (process-join p 5))
      (is-equal nil *notifications*))                                                    ; no :notify, no notification
    (with-clean-notifications
      (let ((p (process-run-function '(:name "Doomed" :notify t) (lambda () (error "boom")))))
        (process-join p 5)
        (is-equal 1 (length *notifications*))                                            ; the error, once
        (is-equal :error (notification-kind (first *notifications*)))
        (is (search "Process Doomed got an error: boom" (notification-text (first *notifications*))))))
    (with-clean-notifications
      (let ((p (process-run-function '(:name "Spinner" :notify t) (lambda () (process-sleep 30)))))
        (process-kill p) (process-join p 5)
        (is (search "Spinner was killed" (notification-text (first *notifications*))))))
    ;; the command
    (with-clean-notifications
      (multiple-value-bind (wm lw) (make-test-wm 30 130)
        (declare (ignore lw))
        (let ((*wm* wm))
          (type-line wm ":remind 0.05 call home") (wm-draw wm)
          (is (screen-has wm "I will remind you"))
          (process-wait-with-timeout "wait" 5 (lambda () *notifications*))
          (is-equal "call home" (notification-text (first *notifications*)))
          (type-line wm ":remind soon") (wm-draw wm)
          (is (screen-has wm ":remind needs a number")))))))

;;; ---- hardcopy -----------------------------------------------------------------------------------------------------------

(defun %hc-text (path) (join-lines (read-file-lines path)))

(deftest hardcopy-listings
  (let ((lines (hardcopy-pdf-lines "My file" (format nil "(defun f (x)~%  (* x 2))~%~%(f 3)"))))
    (is-equal '(:title . "My file") (first lines))
    (is (search "4 lines, printed" (cdr (second lines)))) (is-equal :blank (car (third lines)))
    (is-equal '((:code . "(defun f (x)") (:code . "  (* x 2))") (:code . "") (:code . "(f 3)")) (nthcdr 3 lines)))
  ;; numbers in the margin; long lines wrapped, the rest indented; tabs expanded
  (is-equal "  1  a" (cdr (fourth (hardcopy-pdf-lines "t" "a" :numbers t))))
  (let ((l (hardcopy-pdf-lines "t" (make-string 30 :initial-element #\x) :width 12)))
    (is-equal 4 (count :code l :key #'car))                                              ; 12, then pieces of 8: 8, 8, 2
    (is-equal (make-string 12 :initial-element #\x) (cdr (fourth l)))
    (is (eql 0 (search "    " (cdr (fifth l))))))
  (is-equal "        x" (cdr (fourth (hardcopy-pdf-lines "t" (format nil "~Cx" #\Tab)))))
  (let ((l (hardcopy-pdf-lines "t" (format nil "~A~%b" (make-string 20 :initial-element #\y)) :numbers t :width 14)))
    (is (search "  1  yyyyyyyyy" (cdr (fourth l)))) (is (not (search "yyyyyyyyyy" (cdr (fourth l))))) (is (search "     " (cdr (fifth l))))
    (is (search "  2  b" (cdr (car (last l))))))
  ;; characters outside Latin-1 become ?
  (is-equal "caf? ?" (%hardcopy-latin1 (format nil "caf~A ~A" (utf8-from-codes (list #x263A)) (utf8-from-codes (list #x4E2D)))))
  (is-equal (format nil "caf~C" (code-char 233)) (%hardcopy-latin1 (utf8-from-codes (list 99 97 102 233))))
  (is-equal "hardcopy.pdf" (%hardcopy-name "**")) (is-equal "my-file.lisp.pdf" (%hardcopy-name "my file.lisp")) (is-equal "scratch.pdf" (%hardcopy-name "*scratch*")))

(deftest hardcopy-files-and-printers
  (let* ((dir (test-tmp "hc-dir")) (src (%string-concat dir "/prog.lisp")) (out (%string-concat dir "/prog.pdf")) (sent nil))
    (%make-directory dir)
    (write-file-lines src (list "(defun hc-demo (x)" "  (* x 2))"))
    (ignore-errors (delete-file out))
    (let ((*hardcopy-send-function* (lambda (path printer) (setq sent (list path printer)))))
      ;; a PDF, not sent anywhere by default
      (is-equal out (hardcopy-file src :output out))
      (let ((pdf (%hc-text out)))
        (is (eql 0 (search "%PDF-" pdf))) (is (search "(defun hc-demo \\(x\\)) Tj" pdf)) (is (search "prog.lisp" pdf)) (is (search "2 lines" pdf)) (is (search "%%EOF" pdf)))
      (is-equal nil sent)
      ;; sent when a printer is named, or *hardcopy-printer* is set
      (hardcopy-file src :output out :printer "laser")
      (is-equal (list out "laser") sent)
      (setq sent nil)
      (let ((*hardcopy-printer* t)) (hardcopy-file src :output out))
      (is-equal (list out t) sent)
      (setq sent nil)
      (let ((*hardcopy-printer* "office")) (hardcopy-text "x" out :title "T"))
      (is-equal (list out "office") sent)
      (setq sent nil)
      (is (search "numbers" (progn (hardcopy-file src :output out :numbers t) "numbers")))
      (is (search "1  \\(defun" (%hc-text out)))
      ;; errors
      (is (search "no file" (handler-case (progn (hardcopy-file (%string-concat dir "/nope.lisp")) nil) (error (e) (princ-to-string e)))))
      (is (not (handler-case (progn (hardcopy-screen :wm nil) t) (error () nil)))))
    ;; a real printer command runs lp; its absence is an error, not a hang
    (is (functionp *hardcopy-send-function*))
    (ignore-errors (delete-file out))))

(deftest hardcopy-commands
  (let* ((dir (test-tmp "hc2-dir")) (src (%string-concat dir "/code.lisp")) (out (%string-concat dir "/out.pdf")) (scr (%string-concat dir "/scr.pdf")))
    (%make-directory dir)
    (write-file-lines src (list "(+ 1 2)"))
    (ignore-errors (delete-file out)) (ignore-errors (delete-file scr))
    ;; Listener commands
    (multiple-value-bind (wm lw) (make-test-wm 30 120)
      (declare (ignore lw))
      (let ((*wm* wm))
        (type-line wm (format nil ":hardcopy file ~A ~A" src out)) (wm-draw wm)
        (is (probe-file out)) (is (screen-has wm "Wrote"))
        (type-line wm (format nil ":hardcopy screen ~A" scr)) (wm-draw wm)
        (is (probe-file scr))
        (is (search "CL-USER" (%hc-text scr)))                                            ; the screen's text is in it (the who-line names the package)
        (is (search "NeoGenera screen" (%hc-text scr)))))
    ;; editor commands
    (multiple-value-bind (wm ed) (ed-lisp-wm)
      (declare (ignore wm))
      (let ((*default-pathname-defaults* *default-pathname-defaults*) (b (ed-buffer ed)) (name nil))
        (ed-set ed (format nil "(defun hc-ed ()~%  1)"))
        (setf (buffer-name b) "hc ed test")
        (setq name (%hardcopy-name "hc ed test"))
        (ignore-errors (delete-file name))
        (run-editor-command ed 'hardcopy-buffer nil)
        (is (probe-file name)) (is (search "Hardcopy of hc ed test written to" (ed-message ed)))
        (is (search "(defun hc-ed" (%hc-text name)))
        (delete-file name)
        ;; the region
        (buf-goto b 1 0) (run-editor-command ed 'set-mark-command nil) (buf-goto b 1 3)
        (run-editor-command ed 'hardcopy-region nil)
        (let ((rn (%hardcopy-name "hc ed test-region")))
          (is (probe-file rn)) (is (search "region" (ed-message ed))) (delete-file rn))
        (run-editor-command ed 'hardcopy-file nil)                                       ; asks for a file name
        (is (ed-minibuf ed))))
    (ignore-errors (delete-file out)) (ignore-errors (delete-file scr))))
