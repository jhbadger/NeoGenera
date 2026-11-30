;;; The Object Facility: a voltage divider built from objects.  Slots hold values, the type hierarchy lets one rule serve every
;;; two-terminal device, :parts and :equalities describe the wiring, and the forward rules do the arithmetic.
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-object-type two-terminal-device
  :slots (current voltage terminal-1-voltage terminal-2-voltage))
(define-object-type resistor
  :slots (resistance)
  :included-object-types (two-terminal-device))
(define-object-type voltage-divider
  :slots (current terminal-1-voltage terminal-2-voltage)
  :parts ((resistor-1 resistor) (resistor-2 resistor))
  :equalities (((resistor-1 current) (resistor-2 current))                       ; the resistors are in series
               ((resistor-1 current) (current))
               ((resistor-1 terminal-2-voltage) (resistor-2 terminal-1-voltage))
               ((resistor-1 terminal-1-voltage) (terminal-1-voltage))
               ((resistor-2 terminal-2-voltage) (terminal-2-voltage))))

;; Ohm's law, for every resistor
(defrule ohm (:forward)
  if [and [object-type-of ?r resistor] [value-of (?r current) ?i] [value-of (?r resistance) ?res]]
  then [value-of (?r voltage) ,(* ?i ?res)])

;; The voltage across a device is added to its first terminal's voltage to give the second terminal's: any two-terminal device
(defrule second-terminal (:forward)
  if [and [object-type-of ?d two-terminal-device] [value-of (?d terminal-1-voltage) ?t1] [value-of (?d voltage) ?v]]
  then [value-of (?d terminal-2-voltage) ,(+ ?t1 ?v)])

(let ((d (make-object voltage-divider :name divider)))
  (tell [value-of (divider resistor-1 resistance) 100])
  (tell [value-of (divider resistor-2 resistance) 300])
  (tell [value-of (divider terminal-1-voltage) 0])
  (tell [value-of (divider current) 1/20])         ; amperes
  (format t "Voltage across resistor-1: ~A~%" (slot-value-of '(divider resistor-1) 'voltage))
  (format t "Voltage across resistor-2: ~A~%" (slot-value-of '(divider resistor-2) 'voltage))
  (format t "The divider's output voltage: ~A~%" (slot-value-of d 'terminal-2-voltage)))

(format t "~%Everything the facility knows:~%")
(show-objects)

;; Questions about objects are ordinary asks
(format t "~%Resistors and their resistance:~%")
(ask [and [object-type-of ?r resistor] [value-of (?r resistance) ?x]]
     #'(lambda (s) (declare (ignore s)) (format t "  ~A: ~A ohms~%" (object-name ?r) ?x)))
