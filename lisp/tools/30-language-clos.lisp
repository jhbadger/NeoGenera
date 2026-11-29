;;;; 30-language-clos.lisp -- CLOS for the language tool kits (C, and later Pascal and FORTRAN).
;;;;
;;;; A tool kit that gives its language classes, generic functions and methods compiles them into ordinary CLOS: a
;;;; class becomes a DEFCLASS, a generic function a DEFGENERIC and a method a DEFMETHOD, so objects made in one
;;;; language can be used by methods written in another, or in Lisp, and the debugger and Inspector show them like
;;;; any instance.  This file holds what the tool kits share: the forms they generate and the checked run-time
;;;; operations their compiled code calls.  Each run-time operation takes the tool kit's error function (a symbol,
;;;; called like FORMAT with a control string and arguments), so a failure is that language's run-time error,
;;;; naming its routine and line.

(in-package :cl)

;;; ---- the forms a tool kit generates ----------------------------------------------------------------------------

(defun lclos-defclass-form (name supers slots)
  "A DEFCLASS form for the class NAME (a symbol) with the superclasses SUPERS (symbols).  SLOTS is a list of
(slot-symbol initarg initform), INITFORM a form or :NONE for a slot that starts unbound."
  `(defclass ,name ,supers
     ,(mapcar (lambda (s)
                (destructuring-bind (sym initarg initform) s
                  `(,sym :initarg ,initarg ,@(if (eq initform :none) nil (list :initform initform)))))
              slots)))

(defun lclos-defgeneric-form (name params)
  "A DEFGENERIC form for the generic function NAME taking the required parameters PARAMS (symbols)."
  `(defgeneric ,name ,params))

(defun lclos-defmethod-form (name qualifier params specializers body)
  "A DEFMETHOD form: QUALIFIER is NIL, :BEFORE, :AFTER or :AROUND; PARAMS the parameter symbols and SPECIALIZERS
their classes (symbols, T for an unspecialized parameter)."
  `(defmethod ,name ,@(and qualifier (list qualifier))
     ,(mapcar (lambda (p s) (if (eq s t) p (list p s))) params specializers)
     ,body))

;;; ---- checked run-time operations -------------------------------------------------------------------------------

(defun lclos-instance-p (x) (typep x 'standard-object))

(defun lclos-object (x what err)
  "X, which must be an object (an instance of a class); WHAT names the access for the message."
  (cond ((null x) (funcall err "~A: the object pointer is null" what))
        ((lclos-instance-p x) x)
        (t (funcall err "~A: ~S is not an object" what x))))

(defun lclos-slot (x slot what err)
  "The value of SLOT of the object X; an error (by ERR) when X is not an object or the slot has no value."
  (let ((o (lclos-object x what err)))
    (cond ((not (slot-exists-p o slot))
           (funcall err "~A: the object ~A has no slot ~A" what (lclos-class-name o) slot))
          ((not (slot-boundp o slot))
           (funcall err "~A is used before it has been given a value" what))
          (t (slot-value o slot)))))

(defun lclos-set-slot (x slot v what err)
  "Store V in SLOT of the object X; returns V."
  (let ((o (lclos-object x what err)))
    (unless (slot-exists-p o slot) (funcall err "~A: the object ~A has no slot ~A" what (lclos-class-name o) slot))
    (setf (slot-value o slot) v)))

(defun lclos-cast (x class what err)
  "X, checked to be NIL or an instance of CLASS (a symbol): the run-time check of a conversion to a subclass."
  (cond ((null x) nil)
        ((typep x class) x)
        ((lclos-instance-p x) (funcall err "~A: the object is a ~A, not a ~A" what (lclos-class-name x) class))
        (t (funcall err "~A: ~S is not a ~A" what x class))))

(defun lclos-class-name (x)
  "The name of the class of X, as a string."
  (let ((n (class-name (class-of x)))) (if (symbolp n) (symbol-name n) (princ-to-string n))))
