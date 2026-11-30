;;; Identifying animals by forward chaining.  The predicates use the LTMS truth maintenance model, so every conclusion remembers
;;; the rule and the observations it came from: EXPLAIN shows them, and retracting an observation retracts what depended on it.
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate has (animal feature) (ltms:ltms-predicate-model))
(define-predicate is-a (animal kind) (ltms:ltms-predicate-model))

(defrule mammal-1 (:forward) if [has ?a hair] then [is-a ?a mammal])
(defrule mammal-2 (:forward) if [has ?a milk] then [is-a ?a mammal])
(defrule bird-1 (:forward) if [has ?a feathers] then [is-a ?a bird])
(defrule bird-2 (:forward) if [and [has ?a flies] [has ?a eggs]] then [is-a ?a bird])
(defrule carnivore-1 (:forward) if [and [is-a ?a mammal] [has ?a eats-meat]] then [is-a ?a carnivore])
(defrule carnivore-2 (:forward)
  if [and [has ?a pointed-teeth] [has ?a claws] [has ?a forward-eyes]] then [is-a ?a carnivore])
(defrule ungulate-1 (:forward) if [and [is-a ?a mammal] [has ?a hoofs]] then [is-a ?a ungulate])
(defrule ungulate-2 (:forward) if [and [is-a ?a mammal] [has ?a chews-cud]] then [is-a ?a ungulate])
(defrule cheetah (:forward :documentation "tawny, dark-spotted carnivores")
  if [and [is-a ?a carnivore] [has ?a tawny] [has ?a dark-spots]] then [is-a ?a cheetah])
(defrule tiger (:forward)
  if [and [is-a ?a carnivore] [has ?a tawny] [has ?a black-stripes]] then [is-a ?a tiger])
(defrule giraffe (:forward)
  if [and [is-a ?a ungulate] [has ?a long-neck] [has ?a long-legs] [has ?a dark-spots]] then [is-a ?a giraffe])
(defrule zebra (:forward) if [and [is-a ?a ungulate] [has ?a black-stripes]] then [is-a ?a zebra])
(defrule penguin (:forward)
  if [and [is-a ?a bird] [has ?a swims] [has ?a black-and-white]] then [is-a ?a penguin])

(defun what-is (animal)
  "The kinds ANIMAL is known to be."
  (let ((kinds nil))
    (ask [is-a ,animal ?kind] #'(lambda (s) (declare (ignore s)) (push ?kind kinds)) :do-backward-rules nil)
    (reverse kinds)))

;; The observations are assumptions: the TMS may retract them if they lead to a contradiction, and so can we.
(dolist (f '(hair eats-meat tawny dark-spots))
  (tell [has stretch ,f] :justification :assumption))

(format t "stretch is known to be: ~{~(~A~)~^, ~}~%" (what-is 'stretch))
(format t "The animal stretch is a ~(~A~)~%" (car (what-is 'stretch)))

(format t "~%Why is stretch a cheetah?~%")
(map-over-database-predications [is-a stretch cheetah] #'explain)

;; Retract the one observation the identification rests on and the conclusion goes with it.
(map-over-database-predications [has stretch dark-spots] #'unjustify)
(format t "~%After retracting dark-spots, stretch is known to be: ~{~(~A~)~^, ~}~%" (what-is 'stretch))
