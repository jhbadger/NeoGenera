;;; Questions and contradictions.  A diagnosis of a car that will not start, where backward rules ask the user what they cannot
;;; find out for themselves.  The answers come from *SYMPTOMS-PRESENT* here; set it to :ASK and the questions go to you.
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate symptom (what))
(define-predicate cause (what))
(define-predicate fix (what))
(define-predicate observation (what) (ltms:ltms-predicate-model))

(defrule flat-battery (:backward) if [and [symptom no-lights] [symptom no-click]] then [cause flat-battery])
(defrule starter (:backward) if [and [symptom lights-ok] [symptom click]] then [cause bad-starter])
(defrule fuel (:backward) if [and [symptom lights-ok] [symptom cranks] [symptom no-fuel-smell]] then [cause no-fuel])
(defrule recharge (:backward) if [cause flat-battery] then [fix "charge or jump-start the battery"])
(defrule repair (:backward) if [cause bad-starter] then [fix "replace the starter motor"])
(defrule refuel (:backward) if [cause no-fuel] then [fix "check the tank and the fuel pump"])

(defvar *symptoms-present* '(lights-ok click) "The symptoms the car has, or :ASK to ask the user.")

(defun symptom-known-p (what)
  (let ((found nil))
    (ask [known [symptom ,what]] #'(lambda (s) (declare (ignore s)) (setq found t)))
    found))

;; A question with its own code.  It asks only about symptoms that are not known yet and remembers each answer in the database,
;; so no question is asked twice.  SUCCEED reports an answer; falling off the end means "no".
(defquestion ask-symptom (:backward)
  [symptom ?what]
  :code ((query truth-value continuation &optional ignore)
         (when (and (not (typep ?what 'unbound-logic-variable)) (not (symptom-known-p ?what)))
           (let ((present (if (eq *symptoms-present* :ask)
                              (y-or-n-p "Is the symptom ~(~A~) present?" ?what)
                              (member ?what *symptoms-present*))))
             (format t "  Is the symptom ~(~A~) present?  ~:[no~;yes~]~%" ?what present)
             (if present (tell [symptom ,?what]) (tell [not [symptom ,?what]]))
             (when present (succeed))))))

(defun diagnose ()
  (let ((fixes nil))
    (ask [fix ?what] #'(lambda (s) (declare (ignore s)) (pushnew ?what fixes :test #'equal)) :do-questions t)
    (reverse fixes)))

(format t "A car with working lights that clicks:~%")
(format t "Advice: ~{~A~^; ~}~%" (diagnose))

;; Observations kept by the truth maintenance system can contradict each other.  The system retracts a lone assumption by itself;
;; when premises are involved it signals JOSHUA-CONTRADICTION, and a handler decides what to give up.
(defun belief (pattern) (predication-truth-value (car (matching-predications pattern))))

(tell [observation engine-hot] :justification :assumption)
(tell [not [observation engine-hot]])
(format t "~%A reading that contradicts an assumption: the assumption goes, engine-hot is now ~(~A~)~%"
        (belief [observation engine-hot]))

(tell [observation oil-low])
(handler-case (tell [not [observation oil-low]])
  (joshua-contradiction (c)
    (format t "Two premises disagree about oil-low (~D culprits); nothing was changed, oil-low is still ~(~A~)~%"
            (length (joshua-contradiction-culprits c)) (belief [observation oil-low]))))
(let ((*contradiction-policy* :retract-old))
  (tell [not [observation oil-low]]))
(format t "With the policy :retract-old the newer reading wins: oil-low is ~(~A~)~%" (belief [observation oil-low]))
