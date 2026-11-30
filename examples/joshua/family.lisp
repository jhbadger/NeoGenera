;;; Backward chaining: rules are used by ASK to derive answers that are not in the database.  Nothing is added to the database.
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate parent (parent child))
(define-predicate male (person))
(define-predicate ancestor (ancestor descendant))
(define-predicate grandfather (grandfather grandchild))
(define-predicate childless (person))

(define-predicate-method (say ancestor) (&optional (stream *standard-output*))
  (with-statement-destructured (a d) self (format stream "~A is an ancestor of ~A" a d)))

(defrule ancestor-1 (:backward) if [parent ?a ?d] then [ancestor ?a ?d])
(defrule ancestor-2 (:backward) if [and [parent ?a ?x] [ancestor ?x ?d]] then [ancestor ?a ?d])
(defrule grandfather-rule (:backward)
  if [and [parent ?g ?p] [male ?g] [parent ?p ?c]] then [grandfather ?g ?c])
(defrule childless-rule (:backward :documentation "no child is known")
  if [not [known [parent ?p ?anyone]]] then [childless ?p])

(tell [and [parent tom bob] [parent tom liz] [parent bob ann] [parent bob pat] [parent pat jim]
           [male tom] [male bob] [male jim]])

(format t "Ancestors of jim:~%")
(ask [ancestor ?a jim] #'say-query)

(format t "~%Why is tom an ancestor of jim?~%")
(ask [ancestor tom jim] #'print-query-results)

(format t "~%Tom is a grandfather of:")
(ask [grandfather tom ?c] #'(lambda (s) (declare (ignore s)) (format t " ~(~A~)" ?c)))
(terpri)

;; [not [known ...]] succeeds when the database neither says [parent p x] nor [not [parent p x]] for any x.
(format t "~%No child is known for:")
(dolist (p '(ann jim liz tom))
  (let ((found nil))
    (ask [childless ,p] #'(lambda (s) (declare (ignore s)) (setq found t)))
    (when found (format t " ~(~A~)" p))))
(terpri)
(format t "The database holds ~D predications; the rules added none.~%" (length (database-objects)))
