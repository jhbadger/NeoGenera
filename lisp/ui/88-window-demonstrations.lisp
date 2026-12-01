;;;; 88-window-demonstrations.lisp -- the graphics demos (:demo) and games (:games) as Demonstrations Facility entries.
;;;; After the files that define *DEMOS* and *GAMES*.

(in-package :cl)

(defun %register-window-demonstration (entry opener instructions)
  "Register the :DEMO or :GAMES ENTRY (name label class description) as a demonstration that calls OPENER with the window manager."
  (let* ((key (car entry)) (name (string-downcase (symbol-name key))))
    (when (find name *demonstrations* :key #'%dm-name :test #'string-equal) (setq name (%string-concat name "-game")))
    (%define-demonstration name nil
                           (list :restrictions '(:window-system-only) :instructions instructions
                                 :background-information (format nil "~A: ~A." (cadr entry) (cadddr entry)))
                           (format nil "~A -- ~A" (cadr entry) (cadddr entry))
                           (lambda () (funcall opener *wm* key)))))

(dolist (e *demos*)
  (%register-window-demonstration e #'open-demo
                                  "The demonstration opens in a window.  Click the window to pause it or resume it; its close box closes it."))
(dolist (e *games*)
  (%register-window-demonstration e #'open-game
                                  "The game opens in a window.  Play with the mouse and the keys the window shows; its close box ends it."))
