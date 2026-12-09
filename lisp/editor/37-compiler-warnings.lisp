;;;; 37-compiler-warnings.lisp -- Edit Compiler Warnings for Lisp, after Zmacs.
;;;;
;;;; Evaluating Lisp from a buffer (C-M-x, C-x C-e, Evaluate Region / Buffer) keeps the warnings about what was evaluated:
;;;;
;;;;   a call of a function that is not defined            a variable that is neither bound nor special
;;;;   a call with a number of arguments the function does not take (too few, too many, odd keyword arguments)
;;;;   a variable that is bound and never used: a LET, LET* or MULTIPLE-VALUE-BIND variable, or a parameter of a DEFUN, DEFMACRO,
;;;;   DEFMETHOD, LAMBDA, FLET or LABELS, whose name appears nowhere in its scope (and that is not declared IGNORE or IGNORABLE)
;;;;
;;;; Like a compilation unit, the editor does not complain about a function that a later definition supplies: warnings are checked
;;;; again whenever they are listed, against the definitions as they are by then.  A call of a function that was not defined when it
;;;; was compiled becomes a wrong-argument-count warning if the function turns out to take other arguments; one that is right by
;;;; then, or whose function is gone from the lists, disappears.
;;;;
;;;;   M-x Edit Compiler Warnings  (C-c C-w)  visit the first warning; C-. and C-x ` step through the rest
;;;;   M-x List Compiler Warnings             list them in a buffer (RET on a line visits it)
;;;;   M-x Edit Compiler Warnings of Buffer   only the warnings of this buffer
;;;;   M-x Clear Compiler Warnings            forget them

(in-package :cl)

;;; ---- unused variables, found in the source ---------------------------------------------------------------------------------
;;; This is done on the forms as they were written, not on what macros turn them into, so that the variables that macros bind
;;; (DOTIMES, DOLIST, LOOP, ...) are never reported: only a variable whose name occurs nowhere in the code it scopes over is.

(defun %tree-mentions-p (sym tree)
  (cond ((eq tree sym) t)
        ((consp tree) (or (%tree-mentions-p sym (car tree)) (%tree-mentions-p sym (cdr tree))))
        (t nil)))

(defun %tree-declares-p (sym tree words)
  "True if TREE has a (declare (WORD ... SYM ...)) with WORD one of WORDS."
  (cond ((atom tree) nil)
        ((and (eq (car tree) 'declare)
              (some (lambda (d) (and (consp d) (member (car d) words) (member sym (cdr d)))) (cdr tree)))
         t)
        (t (or (%tree-declares-p sym (car tree) words) (%tree-declares-p sym (cdr tree) words)))))

(defun %unused-candidate-p (sym scope)
  "True if SYM, bound over SCOPE (a list of the forms it can be used in), is a variable worth reporting: an ordinary named variable that
is not declared ignored or special."
  (and sym (symbolp sym) (symbol-package sym) (not (keywordp sym)) (not (%special-p sym))
       (not (%tree-declares-p sym scope '(ignore ignorable special)))))

(defun %ll-variables-with-later (ll)
  "The variables a lambda list binds, each with the list of the lambda list's later elements (where its value can be used, in a default
form) as (var . later): &environment and &whole variables and the keywords of keyword parameters are left out."
  (let ((out nil) (skip nil) (state :req))
    (loop for tail on ll
          do (let ((x (car tail)))
               (cond ((member x '(&optional &rest &body &key &aux &allow-other-keys)) (setq state x))
                     ((member x '(&environment &whole)) (setq skip t))
                     (skip (setq skip nil))
                     ((symbolp x) (push (cons x (cdr tail)) out))
                     ((consp x)
                      (let ((var (if (consp (car x)) (cadr (car x)) (car x))))
                        (when (symbolp var) (push (cons var (cdr tail)) out))
                        (when (and (eq state '&optional) (symbolp (caddr x)) (caddr x)) (push (cons (caddr x) (cdr tail)) out))
                        (when (and (eq state '&key) (symbolp (caddr x)) (caddr x)) (push (cons (caddr x) (cdr tail)) out)))))))
    (nreverse out)))

(defun %method-lambda-list (rest)
  "The lambda list of a DEFMETHOD whose elements after the name are REST: the first list, skipping qualifiers; specialized parameters
((x integer) y) become (x y).  Returns (values lambda-list body)."
  (let ((tail (member-if #'listp rest)))
    (values (mapcar (lambda (e) (if (and (consp e) (cdr e) (not (member (car e) '(&optional &rest &key)))) (car e) e)) (car tail))
            (cdr tail))))

(defun %unused-in-lambda-list (ll body)
  (let ((acc nil))
    (dolist (v (%ll-variables-with-later ll))
      (let ((scope (cons (cdr v) body)))
        (when (and (%unused-candidate-p (car v) body) (not (%tree-mentions-p (car v) scope))) (push (car v) acc))))
    (nreverse acc)))

(defun form-unused-variables (form)
  "The variables bound in FORM (a Lisp form as read) that are never used: see the top of 37-compiler-warnings.lisp.  A list of symbols."
  (let ((found nil))
    (labels ((note (syms) (dolist (s syms) (pushnew s found)))
             (check (f)
               (when (and (consp f) (symbolp (car f)) (listp (cdr f)))
                 (let ((h (car f)) (r (cdr f)))
                   (cond
                     ((member h '(let let*))
                      (when (listp (car r))
                        (loop for tail on (car r)
                              do (let* ((b (car tail)) (v (if (consp b) (car b) b)) (body (cdr r))
                                        (scope (if (eq h 'let*) (cons (cdr tail) body) body)))
                                   (when (and (%unused-candidate-p v body) (not (%tree-mentions-p v scope))) (note (list v)))))))
                     ((eq h 'multiple-value-bind)
                      (when (listp (car r))
                        (dolist (v (car r))
                          (when (and (%unused-candidate-p v (cddr r)) (not (%tree-mentions-p v (cddr r)))) (note (list v))))))
                     ((member h '(defun defmacro))
                      (when (and (symbolp (car r)) (listp (cadr r))) (note (%unused-in-lambda-list (cadr r) (cddr r)))))
                     ((eq h 'lambda) (when (listp (car r)) (note (%unused-in-lambda-list (car r) (cdr r)))))
                     ((eq h 'defmethod)
                      (when (symbolp (car r)) (multiple-value-bind (ll body) (%method-lambda-list (cdr r)) (note (%unused-in-lambda-list ll body)))))
                     ((member h '(flet labels))
                      (when (listp (car r))
                        (dolist (def (car r))
                          (when (and (consp def) (listp (cdr def)) (listp (cadr def))) (note (%unused-in-lambda-list (cadr def) (cddr def))))))))))))
      (labels ((walk (f)
                 (when (consp f)
                   (unless (eq (car f) 'quote)
                     (check f)
                     (loop for tail on f while (consp tail) do (walk (car tail)))))))
        (walk form)))
    (nreverse found)))

;;; ---- keeping the warnings ----------------------------------------------------------------------------------------------------------

(defun %warning-live-kind (w)
  "What warning W (kind name offset extra) is now, given the definitions as they are: :UNDEFINED-FUNCTION, :WRONG-ARGUMENT-COUNT,
:UNDEFINED-VARIABLE, :UNUSED-VARIABLE, or NIL when it has been settled."
  (let ((kind (car w)) (name (cadr w)) (nargs (cadddr w)))
    (case kind
      (:undefined-function (cond ((not (fboundp name)) :undefined-function)
                                 ((and nargs (not (call-arity-ok-p name nargs))) :wrong-argument-count)
                                 (t nil)))
      (:wrong-argument-count (multiple-value-bind (ok found) (call-arity-ok-p name nargs) (if (or ok (not found)) nil :wrong-argument-count)))
      (:undefined-variable (if (or (boundp name) (%special-p name)) nil :undefined-variable))
      (:unused-variable :unused-variable)
      (t nil))))

(defun %warning-settled-p (w) (null (%warning-live-kind w)))

(defun buffer-compiler-warnings (b)
  "The live compiler warnings of buffer B, (kind name offset extra) in offset order."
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
  (let ((kind (%warning-live-kind w)) (name (cadr w)) (nargs (cadddr w)))
    (case kind
      (:undefined-function (format nil "Undefined function ~S" name))
      (:wrong-argument-count (format nil "~S is called with ~D argument~:P, but it takes ~A" name nargs
                                     (multiple-value-bind (ll found) (symbol-arglist name)
                                       (if found
                                           (let ((*package* (or (symbol-package name) *package*))) (string-downcase (format nil "~S" ll)))
                                           "other arguments"))))
      (:undefined-variable (format nil "Undefined variable ~S" name))
      (:unused-variable (format nil "Unused variable ~S" name))
      (t (format nil "Warning ~S" name)))))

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
