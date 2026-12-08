;;;; 37-compiler-warnings.lisp -- Edit Compiler Warnings for Lisp, after Zmacs.
;;;;
;;;; Evaluating Lisp from a buffer (C-M-x, C-x C-e, Evaluate Region / Buffer) now keeps the compiler's warnings: a call of
;;;; a function that is not defined, a reference to a variable that is neither bound nor special.  Like a compilation
;;;; unit, the editor does not complain about a function that a later definition supplies: warnings are checked again
;;;; whenever they are listed, and the ones that have since been settled disappear.
;;;;
;;;;   M-x Edit Compiler Warnings  (C-c C-w)  visit the first warning; C-. and C-x ` step through the rest
;;;;   M-x List Compiler Warnings             list them in a buffer (RET on a line visits it)
;;;;   M-x Edit Compiler Warnings of Buffer   only the warnings of this buffer
;;;;   M-x Clear Compiler Warnings            forget them

(in-package :cl)

(defun %warning-settled-p (w)
  "True when the later state of the world has made warning W (kind name offset) untrue."
  (case (car w)
    (:undefined-function (fboundp (cadr w)))
    (:undefined-variable (or (boundp (cadr w)) (%special-p (cadr w))))
    (t nil)))

(defun buffer-compiler-warnings (b)
  "The live compiler warnings of buffer B, (kind name offset) in offset order."
  (let ((live (remove-if #'%warning-settled-p (buf-local b 'compiler-warnings))))
    (setf (buf-local b 'compiler-warnings) live)
    (sort (copy-list live) #'< :key #'caddr)))

(defun %record-compiler-warnings (ed b lo hi notes)
  "Replace B's warnings for the text from offset LO to HI by NOTES, the settled ones dropped.  When the text covers the
whole buffer, every earlier warning goes (the buffer may have got shorter)."
  (let* ((fresh (remove-if #'%warning-settled-p notes))
         (hi (if (and (= lo 0) (>= hi (length (buffer-string b)))) most-positive-fixnum hi))
         (kept (remove-if (lambda (w) (and (>= (caddr w) lo) (< (caddr w) hi))) (buf-local b 'compiler-warnings))))
    (setf (buf-local b 'compiler-warnings) (append kept fresh))
    (when fresh
      (ed-message* ed "~A  [~D compiler warning~:P: M-x Edit Compiler Warnings]" (or (ed-message ed) "") (length fresh)))))

(defun %warning-text (w)
  (format nil "~A ~S" (case (car w) (:undefined-function "Undefined function") (:undefined-variable "Undefined variable") (t "Warning")) (cadr w)))

(defun %warning-possibility (b w)
  (make-possibility (format nil "~A  (~A, line ~D)" (%warning-text w) (buffer-name b)
                            (+ 1 (count #\Newline (buffer-string b) :end (min (caddr w) (length (buffer-string b))))))
                    (lambda (ed) (ed-show-offset ed b (caddr w)))))

(defun %edit-compiler-warnings (ed buffers go)
  (let ((entries nil))
    (dolist (b buffers)
      (dolist (w (buffer-compiler-warnings b)) (setq entries (cons (%warning-possibility b w) entries))))
    (ed-set-possibilities ed "compiler warnings" (nreverse entries) :go go)))

(defcmd edit-compiler-warnings (ed arg) (%edit-compiler-warnings ed (%lisp-buffers ed) t))
(defcmd edit-compiler-warnings-of-buffer (ed arg) (%edit-compiler-warnings ed (list (ed-buffer ed)) t))
(defcmd list-compiler-warnings (ed arg) (%edit-compiler-warnings ed (%lisp-buffers ed) nil))
(defcmd clear-compiler-warnings (ed arg)
  (dolist (b (ed-buffers ed)) (setf (buf-local b 'compiler-warnings) nil))
  (ed-message* ed "Compiler warnings cleared"))

(bind-lisp "C-c C-w" 'edit-compiler-warnings)
