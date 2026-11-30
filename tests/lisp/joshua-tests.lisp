;;;; joshua-tests.lisp -- the Joshua expert system shell: reader syntax, predicates, the database, ASK, forward and backward rules,
;;;; questions, the truth maintenance system, SAY and the display functions, tracing, the Listener commands and the packages.
;;;; The test code is written in Joshua syntax, in package JOSHUA-USER.

(in-package :joshua-user)
(joshua:enable-syntax)

;;; Every test runs with JOSHUA-USER as the current package, like a Joshua context in the Listener: predicate names and the symbols
;;; the predications print are in that package.
(defmacro jtest (name &body body)
  `(deftest ,name (let ((*package* (find-package "JOSHUA-USER"))) ,@body)))

(defun jt-output (thunk)
  "The text THUNK prints on *standard-output*."
  (let ((s (make-string-output-stream)))
    (let ((*standard-output* s)) (funcall thunk))
    (get-output-stream-string s)))

(defun jt-has (text part) (and (cl::%string-search part text 0) t))

(defun jt-answers (thunk-ask)
  "Collect the printed form of every answer: THUNK-ASK is called with a continuation that records them."
  (let ((acc nil))
    (funcall thunk-ask (lambda (s) (push (princ-to-string (ask-query s)) acc)))
    (nreverse acc)))

(defun jt-sorted (list) (sort (copy-list list) #'string<))

(defvar *jt-log* nil)

(defmacro jt-in-joshua (&body body)
  "BODY with *PACKAGE* set to JOSHUA-USER, where the test's predicate names live (what the Joshua context command does)."
  `(let ((*package* (find-package "JOSHUA-USER"))) ,@body))

(defun jt-truth (obj) (cl::jpred-truth obj))

(defun jt-find (pattern-text)
  "The database object with a visible truth value matching the pattern text (first match)."
  (jt-in-joshua (let ((l (jo-matching-objects (eval (read-joshua-form pattern-text)) nil))) (car l))))

(defun jt-obj (ground-text)
  "The database object for a ground predication, whatever its truth value (even unknown)."
  (jt-in-joshua (let ((p (eval (read-joshua-form ground-text)))) (cl::%jo-db-find (cl::jpred-name p) (cl::jpred-args p)))))

;;; ---- the reader ---------------------------------------------------------------------------------------------------------------------

(jtest joshua-reader-brackets
  (let ((f (read-joshua-form "[foo a ?x 3 \"s\" (l 1) ,(+ 1 2)]")))
    (is (eq (car f) 'cl::%pred))
    (is-equal 7 (length (cadr f)))
    (is-equal '(cl::%jv "?X") (third (cadr f)))
    (is-equal '(cl::%comma (+ 1 2)) (seventh-of (cadr f))))
  (is-equal '(cl::%ja) (third (cadr (read-joshua-form "[foo a ?]"))))
  (is-equal '(cl::%jv "?LONG-NAME") (second (cadr (read-joshua-form "[foo ?long-name]"))))
  ;; nested predications and comments inside brackets
  (let ((f (read-joshua-form "[and [a 1] ; a comment
                                  [b 2]]")))
    (is-equal 3 (length (cadr f)))
    (is (eq (car (second (cadr f))) 'cl::%pred)))
  ;; a dotted tail
  (let ((f (read-joshua-form "[things a b . ?rest]")))
    (is-equal '(cl::%jv "?REST") (cdr (cdr (cdr (cadr f))))))
  (signals-error (read-joshua-form "[foo a"))
  (signals-error (read-joshua-form "[]"))
  (signals-error (read-joshua-form "]"))
  ;; ? inside a symbol is an ordinary constituent
  (is-equal "WHERE-IS-IT?" (symbol-name (read-joshua-form "where-is-it?"))))

(defun seventh-of (l) (nth 6 l))

(jtest joshua-reader-leaves-standard-syntax-alone
  (is-equal '(a (b c) "d" 1.5) (read-joshua-form "(a (b c) \"d\" 1.5)"))
  (is-equal ''x (read-joshua-form "'x")))

;;; ---- predicates ----------------------------------------------------------------------------------------------------------------------

(jtest joshua-define-predicate
  (jo-reset)
  (define-predicate jt-p1 (a b))
  (define-predicate jt-p2 (a &optional b))
  (define-predicate jt-p3 (a &rest more))
  (is (tell [jt-p1 1 2]))
  (signals-error (tell [jt-p1 1]))
  (signals-error (tell [jt-p1 1 2 3]))
  (signals-error (tell [jt-undefined 1]))
  (is (tell [jt-p2 1]))
  (is (tell [jt-p2 1 2]))
  (signals-error (tell [jt-p2 1 2 3]))
  (is (tell [jt-p3 1]))
  (is (tell [jt-p3 1 2 3 4]))
  (signals-error (tell [jt-p3]))
  (undefine-predicate jt-p1)
  (signals-error (tell [jt-p1 5 6]))
  (signals-error (define-predicate and (a)))
  (is (jt-has (jt-output #'show-predicates) "JT-P2")))

(jtest joshua-predications-print
  (jo-reset)
  (define-predicate jt-color (thing color))
  (is-equal "[JT-COLOR APPLE RED]" (princ-to-string [jt-color apple red]))
  (is-equal "[NOT [JT-COLOR APPLE RED]]" (princ-to-string [not [jt-color apple red]]))
  (is-equal "[JT-COLOR \"two words\" 3]" (princ-to-string [jt-color "two words" 3]))
  (is-equal "[JT-COLOR (A B) ?X]" (princ-to-string [jt-color (a b) ?x]))
  (is (predicationp [jt-color a b]))
  (is (not (predicationp 5)))
  (is-equal "[JT-COLOR A B]" (princ-to-string (make-predication 'jt-color 'a 'b))))

;;; ---- the database ---------------------------------------------------------------------------------------------------------------------

(jtest joshua-tell-untell
  (jo-reset)
  (define-predicate jt-eye (person color))
  (multiple-value-bind (obj newp) (tell [jt-eye fred green])
    (is newp)
    (is-equal "[JT-EYE FRED GREEN]" (princ-to-string obj))
    (multiple-value-bind (obj2 newp2) (tell [jt-eye fred green])
      (is (not newp2))
      (is (eq obj obj2)))
    (is-equal :true (jt-truth obj)))
  (let ((o (tell [not [jt-eye jane green]])))
    (is-equal :false (jt-truth o)))
  (let ((out (jt-output #'show-database)))
    (is (jt-has out "True things"))
    (is (jt-has out "[JT-EYE FRED GREEN]"))
    (is (jt-has out "False things"))
    (is (jt-has out "[JT-EYE JANE GREEN]")))
  ;; a free-floating copy cannot be untold
  (signals-error (untell [jt-eye fred green]))
  (let ((o (jt-find "[jt-eye fred green]")))
    (untell o)
    (is (null (jt-find "[jt-eye fred green]")))
    (multiple-value-bind (obj newp) (tell [jt-eye fred green]) (is newp) (is (not (eq obj o))))))

(jtest joshua-truth-flips-without-tms
  (jo-reset)
  (define-predicate jt-loves (a b))
  (let ((o (tell [jt-loves medea jason])))
    (multiple-value-bind (o2 newp) (tell [not [jt-loves medea jason]])
      (is (eq o o2)) (is (not newp)) (is-equal :false (jt-truth o)))
    (tell [jt-loves medea jason])
    (is-equal :true (jt-truth o))
    (unjustify o)
    (is-equal :unknown (jt-truth o))
    ;; an unknown predication is not seen by queries
    (is-equal nil (jt-answers (lambda (k) (ask [jt-loves ?a ?b] k :do-backward-rules nil))))
    ;; telling it again is not new (it is still in the database)
    (multiple-value-bind (o3 newp) (tell [jt-loves medea jason]) (is (eq o o3)) (is (not newp)))
    (is-equal :true (jt-truth o))))

(jtest joshua-compound-tell
  (jo-reset)
  (define-predicate jt-a (x)) (define-predicate jt-b (x))
  (tell [and [jt-a 1] [jt-b 2] [not [jt-a 3]]])
  (is-equal 3 (length (database-objects)))
  (signals-error (tell [or [jt-a 4] [jt-b 5]])))

(jtest joshua-clear
  (jo-reset)
  (define-predicate jt-c (x))
  (define-predicate jt-d (x))
  (defrule jt-clear-rule (:forward) if [jt-c ?x] then [jt-d ?x])
  (tell [jt-c 1])
  (is-equal 2 (length (database-objects)))
  (clear)
  (is-equal 0 (length (database-objects)))
  (tell [jt-c 2])
  (is (jt-find "[jt-d 2]"))
  (clear t t)
  (tell [jt-c 3])
  (is (null (jt-find "[jt-d 3]")))
  (is-equal nil cl::*jo-rules*))

;;; ---- ASK --------------------------------------------------------------------------------------------------------------------------------

(jtest joshua-ask-basics
  (jo-reset)
  (define-predicate jt-adult (person))
  (define-predicate jt-cond (person condition when))
  (tell [jt-adult fred]) (tell [jt-adult john]) (tell [jt-adult rose])
  (is-equal '("[JT-ADULT ROSE]" "[JT-ADULT JOHN]" "[JT-ADULT FRED]") (jt-answers (lambda (k) (ask [jt-adult ?p] k))))
  (is-equal '("[JT-ADULT JOHN]") (jt-answers (lambda (k) (ask [jt-adult john] k))))
  (is-equal nil (jt-answers (lambda (k) (ask [jt-adult mary] k))))
  (is-equal 3 (length (jt-answers (lambda (k) (ask [jt-adult ?] k)))))
  (tell [jt-cond john measles last-year]) (tell [jt-cond rose pneumonia today]) (tell [jt-cond fred measles today])
  (tell [jt-cond dagwood hunger ?always])
  (is-equal '("[JT-COND DAGWOOD HUNGER TODAY]" "[JT-COND FRED MEASLES TODAY]" "[JT-COND ROSE PNEUMONIA TODAY]")
            (jt-sorted (jt-answers (lambda (k) (ask [jt-cond ?p ?c today] k)))))
  ;; the variable in the database fact is only temporarily bound
  (is-equal '("[JT-COND DAGWOOD HUNGER TODAY]") (jt-answers (lambda (k) (ask [jt-cond dagwood ?c today] k))))
  (is-equal "[JT-COND DAGWOOD HUNGER ?ALWAYS]" (princ-to-string (jt-obj "[jt-cond dagwood hunger ?always]"))))

(jtest joshua-ask-variables-in-lisp
  (jo-reset)
  (define-predicate jt-meal (eater food))
  (tell [and [jt-meal bears honey] [jt-meal spiders flies]])
  (let ((acc nil))
    (ask [jt-meal ?eater ?food] #'(lambda (ignore) (push (format nil "~A eats ~A" ?eater ?food) acc)))
    (is-equal '("BEARS eats HONEY" "SPIDERS eats FLIES") (jt-sorted acc)))
  ;; logic variables can be used as lexical Lisp variables by nested asks, and by recursive functions
  (define-predicate jt-father (child dad))
  (tell [and [jt-father tom bob] [jt-father bob sam] [jt-father ann bob]])
  (is-equal '("ANN" "BOB" "TOM") (jt-sorted (mapcar #'princ-to-string (jt-descendants 'sam))))
  (is-equal '("ANN" "TOM") (jt-sorted (mapcar #'princ-to-string (jt-descendants 'bob))))
  (is-equal nil (jt-descendants 'tom)))

(defun jt-descendants (x)
  (let ((r nil))
    (ask [jt-father ?c ,x] #'(lambda (s) (declare (ignore s)) (push ?c r) (setq r (append (jt-descendants ?c) r))) :do-backward-rules nil)
    r))

(jtest joshua-ask-connectives
  (jo-reset)
  (define-predicate jt-author (work author))
  (define-predicate jt-lived (who when))
  (define-predicate jt-prof (who prof))
  (tell [and [jt-author "Art of Love" ovid] [jt-lived ovid ancient] [jt-prof ovid poet]
             [jt-author "Art of Love" fromm] [jt-lived fromm modern] [jt-prof fromm sociologist]
             [jt-author poems ralegh] [jt-lived ralegh tudor] [jt-prof ralegh soldier]])
  (let ((acc nil))
    (ask [and [jt-author "Art of Love" ?a] [jt-lived ?a ?c] [jt-prof ?a ?p]]
         #'(lambda (s) (declare (ignore s)) (push (list ?a ?c ?p) acc)))
    (is-equal 2 (length acc))
    (is (member '(ovid ancient poet) acc :test #'equal))
    (is (member '(fromm modern sociologist) acc :test #'equal)))
  (is-equal 2 (length (jt-answers (lambda (k) (ask [or [jt-prof ?x poet] [jt-prof ?x soldier]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [and [jt-prof ?x poet] [jt-lived ?x ancient]] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [and [jt-prof ?x poet] [jt-lived ?x modern]] k)))))
  ;; [not ...] asks for a known-false predication: no closed world assumption
  (tell [not [jt-prof homer king]])
  (is-equal 1 (length (jt-answers (lambda (k) (ask [not [jt-prof homer ?x]] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [not [jt-prof nobody ?x]] k))))))

(jtest joshua-ask-support-accessors
  (jo-reset)
  (define-predicate jt-s (x))
  (let ((obj (tell [jt-s 1])))
    (ask [jt-s ?x] (lambda (s)
                     (is-equal "[JT-S 1]" (princ-to-string (ask-query s)))
                     (is-equal :true (ask-query-truth-value s))
                     (is (eq obj (ask-database-predication s)))
                     (is (eq obj (car (ask-derivation s))))))
    (let ((found nil))
      (map-over-database-predications [jt-s ?x] #'(lambda (o) (push o found)))
      (is (eq obj (car found))))
    ;; answers are ephemeral: copy-object-if-necessary keeps them
    (let ((copies nil))
      (ask [jt-s ?x] #'(lambda (s) (push (copy-object-if-necessary (ask-query s)) copies)) :do-backward-rules nil)
      (is-equal "[JT-S 1]" (princ-to-string (car copies))))))

(jtest joshua-map-untell
  (jo-reset)
  (define-predicate jt-m (a b))
  (tell [and [jt-m 1 x] [jt-m 2 y] [jt-m 3 x]])
  (map-over-database-predications [jt-m ?n x] #'untell)
  (is-equal 1 (length (database-objects))))

;;; ---- unification ---------------------------------------------------------------------------------------------------------------------

(jtest joshua-unify
  (jo-reset)
  (define-predicate jt-x (a))
  (let ((a (jo-make-pred 'cl::and (list [jt-x 1] [jt-x 2]))))
    (is (predicationp a)))
  (is (with-unification (unify ?x 1) (unify ?y ?x) (eql ?y 1)))
  (is (not (with-unification (unify 1 2) t)))
  (is (with-unification (unify (list 'a ?z 'c) '(a b c)) t))
  (is (not (with-unification (unify (list 'f ?x ?x) '(f 1 2)) t)))
  (is (with-unification (unify (list 'f ?x ?x) '(f 1 1)) t))
  ;; occurs check
  (is (not (with-unification (unify ?x (list 'g ?x)) t)))
  ;; bindings last for the extent of with-unification only
  (with-unbound-logic-variables (?v)
    (with-unification (unify ?v 5) (is-equal 5 ?v))
    (is (typep ?v 'unbound-logic-variable)))
  (is (with-unification (unify ? 1) (unify ? 2) t))
  (with-unbound-logic-variables (?x ?y ?a ?b)
    (is (variant (list 'f ?x ?y) (list 'f ?a ?b)))
    (is (not (variant (list 'f ?x ?x) (list 'f ?a ?b))))
    (is (not (variant (list 'f ?x 1) (list 'f ?a 2)))))
  (is (different-objects 'a 'b))
  (is (not (different-objects 'a 'a)))
  (is (with-unbound-logic-variables (?q) (not (different-objects ?q 'a)))))

(jtest joshua-variant-predications
  (jo-reset)
  (define-predicate jt-v (a b))
  (is (variant [jt-v ?x ?y] [jt-v ?p ?q]))
  (is (not (variant [jt-v ?x ?x] [jt-v ?p ?q])))
  (multiple-value-bind (o newp) (tell [jt-v ?x ?y]) (declare (ignore o)) (is newp))
  (multiple-value-bind (o newp) (tell [jt-v ?m ?n]) (declare (ignore o)) (is (not newp)))
  (multiple-value-bind (o newp) (tell [jt-v ?m ?m]) (declare (ignore o)) (is newp)))

;;; ---- forward rules ------------------------------------------------------------------------------------------------------------------

(jtest joshua-forward-chaining
  (jo-reset)
  (define-predicate jt-smoker (person))
  (define-predicate jt-hc (person condition))
  (define-predicate jt-risk (person))
  (define-predicate jt-check (person when))
  (defrule jt-danger (:forward)
    if [and [jt-smoker ?person] [jt-hc ?person hypertension]]
    then [and [jt-risk ?person] (push ?person *jt-log*)])
  (defrule jt-care (:forward) if [jt-risk ?person] then [jt-check ?person monthly])
  (setq *jt-log* nil)
  (tell [jt-smoker ashley])
  (is (null (jt-find "[jt-risk ashley]")))
  (tell [jt-hc ashley hypertension])
  (is (jt-find "[jt-risk ashley]"))
  (is (jt-find "[jt-check ashley monthly]"))
  (is-equal '(ashley) *jt-log*)
  ;; a fact told again is not new knowledge: the rule does not run again
  (tell [jt-hc ashley hypertension])
  (is-equal '(ashley) *jt-log*)
  ;; after untell it is new again
  (untell (jt-find "[jt-hc ashley hypertension]"))
  (tell [jt-hc ashley hypertension])
  (is-equal '(ashley ashley) *jt-log*)
  ;; rule order of the facts does not matter
  (tell [jt-hc bob hypertension])
  (tell [jt-smoker bob])
  (is (jt-find "[jt-check bob monthly]")))

(jtest joshua-forward-backfill-and-or
  (jo-reset)
  (define-predicate jt-bird (x)) (define-predicate jt-plane (x)) (define-predicate jt-fly (x))
  (tell [jt-bird tweety]) (tell [jt-plane boeing])
  (defrule jt-flies (:forward) if [or [jt-bird ?x] [jt-plane ?x]] then [jt-fly ?x])
  (is (jt-find "[jt-fly tweety]"))
  (is (jt-find "[jt-fly boeing]"))
  (tell [jt-bird woody])
  (is (jt-find "[jt-fly woody]"))
  (undefrule jt-flies)
  (tell [jt-bird zed])
  (is (null (jt-find "[jt-fly zed]"))))

(jtest joshua-forward-negative-and-lisp-nodes
  (jo-reset)
  (define-predicate jt-ceiling (c)) (define-predicate jt-price (c)) (define-predicate jt-ok (c))
  (define-predicate jt-sick (p)) (define-predicate jt-well (p)) (define-predicate jt-visit (p))
  (defrule jt-price-rule (:forward) if [and [jt-ceiling ?cash] [jt-price ?cost] (< ?cost ?cash)] then [jt-ok ?cost])
  (tell [jt-ceiling 100]) (tell [jt-price 150]) (tell [jt-price 80])
  (is (jt-find "[jt-ok 80]"))
  (is (null (jt-find "[jt-ok 150]")))
  ;; a [not ...] trigger matches facts known to be false
  (defrule jt-neg (:forward) if [and [jt-sick ?p] [not [jt-well ?p]]] then [jt-visit ?p])
  (tell [jt-sick al])
  (is (null (jt-find "[jt-visit al]")))
  (tell [not [jt-well al]])
  (is (jt-find "[jt-visit al]")))

(jtest joshua-forward-support-and-importance
  (jo-reset)
  (define-predicate jt-foo (a b)) (define-predicate jt-bar (a b)) (define-predicate jt-trig (x))
  (let ((seen nil))
    (defrule jt-sup (:forward)
      if [and [jt-foo ?x ?y] :support ?f1 [jt-bar ?y ?z] :support ?f2]
      then (push (list (princ-to-string ?f1) (princ-to-string ?f2)) seen))
    (tell [and [jt-foo 1 2] [jt-bar 2 3]])
    (is-equal '(("[JT-FOO 1 2]" "[JT-BAR 2 3]")) seen))
  (setq *jt-log* nil)
  (defrule jt-low (:forward :importance 1) if [jt-trig ?x] then (push :low *jt-log*))
  (defrule jt-high (:forward :importance 10) if [jt-trig ?x] then (push :high *jt-log*))
  (defrule jt-none (:forward) if [jt-trig ?x] then (push :none *jt-log*))
  (tell [jt-trig 1])
  ;; no importance runs first, then the highest importance
  (is-equal '(:low :high :none) *jt-log*))

(jtest joshua-rule-redefinition-and-documentation
  (jo-reset)
  (define-predicate jt-r1 (x)) (define-predicate jt-r2 (x))
  (defrule jt-redef (:forward :documentation "first version") if [jt-r1 ?x] then [jt-r2 ?x])
  (is-equal "first version" (rule-documentation 'jt-redef))
  (defrule jt-redef (:forward :documentation "second") if [jt-r1 ?x] then [jt-r2 ?x])
  (is-equal 1 (length cl::*jo-rules*))
  (is-equal "second" (rule-documentation jt-redef))
  ;; the THEN part may come first
  (defrule jt-flip (:forward) then [jt-r2 ?x] if [jt-r1 ?x])
  (is-equal 2 (length cl::*jo-rules*))
  (signals-error (macroexpand '(defrule jt-bad (:forward) if [jt-r1 ?x])))
  (signals-error (eval '(defrule jt-bad2 (:forward) if [jt-nonexistent ?x] then [jt-r2 ?x])))
  (signals-error (eval '(defrule jt-bad3 (:sideways) if [jt-r1 ?x] then [jt-r2 ?x]))))

;;; ---- backward rules -----------------------------------------------------------------------------------------------------------------

(jtest joshua-backward-chaining
  (jo-reset)
  (define-predicate jt-bf (person dad)) (define-predicate jt-gf (person gramps))
  (defrule jt-grandfather (:backward)
    if [and [jt-bf ?person ?dad] [jt-bf ?dad ?gramps]]
    then [jt-gf ?person ?gramps])
  (tell [and [jt-bf tom bob] [jt-bf bob sam] [jt-bf ann bob]])
  (is-equal '("[JT-GF ANN SAM]" "[JT-GF TOM SAM]") (jt-sorted (jt-answers (lambda (k) (ask [jt-gf ?x ?y] k)))))
  (is-equal '("[JT-GF TOM SAM]") (jt-answers (lambda (k) (ask [jt-gf tom ?y] k))))
  (is-equal nil (jt-answers (lambda (k) (ask [jt-gf sam ?y] k))))
  ;; backward rules add nothing to the database
  (is-equal 3 (length (database-objects)))
  ;; :do-backward-rules nil restricts the search to the database
  (is-equal nil (jt-answers (lambda (k) (ask [jt-gf ?x ?y] k :do-backward-rules nil)))))

(jtest joshua-backward-recursion-and-negation
  (jo-reset)
  (define-predicate jt-parent (a b)) (define-predicate jt-anc (a b))
  (define-predicate jt-treat (drug cond)) (define-predicate jt-allergic (p d)) (define-predicate jt-appropriate (d p c))
  (define-predicate jt-has (p c))
  (defrule jt-anc1 (:backward) if [jt-parent ?a ?b] then [jt-anc ?a ?b])
  (defrule jt-anc2 (:backward) if [and [jt-parent ?a ?c] [jt-anc ?c ?b]] then [jt-anc ?a ?b])
  (tell [and [jt-parent a b] [jt-parent b c] [jt-parent c d]])
  (is-equal '("[JT-ANC A B]" "[JT-ANC A C]" "[JT-ANC A D]") (jt-sorted (jt-answers (lambda (k) (ask [jt-anc a ?x] k)))))
  (is (jt-answers (lambda (k) (ask [jt-anc a d] k))))
  (is-equal nil (jt-answers (lambda (k) (ask [jt-anc d a] k))))
  (defrule jt-cure (:backward)
    if [and [jt-has ?p ?c] [jt-treat ?d ?c] [not [jt-allergic ?p ?d]]]
    then [jt-appropriate ?d ?p ?c])
  (tell [and [jt-has ann flu] [jt-treat tamiflu flu] [jt-treat rest flu] [not [jt-allergic ann tamiflu]]])
  ;; unknown allergy is not the same as no allergy
  (is-equal '("[JT-APPROPRIATE TAMIFLU ANN FLU]") (jt-answers (lambda (k) (ask [jt-appropriate ?d ann flu] k)))))

(jtest joshua-backward-negative-conclusion
  (jo-reset)
  (define-predicate jt-bird (x)) (define-predicate jt-penguin (x)) (define-predicate jt-flies (x))
  (defrule jt-no-fly (:backward) if [jt-penguin ?x] then [not [jt-flies ?x]])
  (tell [jt-penguin pingu])
  (is-equal 1 (length (jt-answers (lambda (k) (ask [not [jt-flies pingu]] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [jt-flies pingu] k))))))

(jtest joshua-known-provable
  (jo-reset)
  (define-predicate jt-shape (object shape))
  (tell [and [jt-shape door oval] [not [jt-shape leaf pointed]]])
  (is-equal 2 (length (jt-answers (lambda (k) (ask [known [jt-shape ?o ?s]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [provable [jt-shape ?o ?s]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [provable [not [jt-shape ?o ?s]]] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [provable [jt-shape leaf pointed]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [known [jt-shape leaf pointed]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [not [known [jt-shape nose pointed]]] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [not [known [jt-shape door oval]]] k)))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [not [provable [jt-shape starfish round]]] k)))))
  ;; in a backward rule: choose partners whose skill is known either way
  (define-predicate jt-need (activity)) (define-predicate jt-good (activity person)) (define-predicate jt-use (person activity))
  (defrule jt-left-feet (:backward)
    if [and [jt-need ?a] [known [jt-good ?a ?p]]] then [jt-use ?p ?a])
  (tell [and [jt-need dancing] [jt-good dancing tom] [not [jt-good dancing fred]]])
  (is-equal '("[JT-USE FRED DANCING]" "[JT-USE TOM DANCING]") (jt-sorted (jt-answers (lambda (k) (ask [jt-use ?p ?a] k)))))
  ;; [not [known ...]] in a rule
  (define-predicate jt-qual (p q)) (define-predicate jt-exp (p e)) (define-predicate jt-hire (p))
  (defrule jt-hire-rule (:backward) if [and [jt-qual ?a excellent] [not [known [jt-exp ?a ?x]]]] then [jt-hire ?a])
  (tell [and [jt-qual fred poor] [jt-qual joan excellent]])
  (is-equal '("[JT-HIRE JOAN]") (jt-answers (lambda (k) (ask [jt-hire ?a] k))))
  (tell [jt-exp joan ten-years])
  (is-equal nil (jt-answers (lambda (k) (ask [jt-hire ?a] k)))))

(jtest joshua-backward-support-keyword-and-lisp
  (jo-reset)
  (define-predicate jt-bar (a b)) (define-predicate jt-foo (a b))
  (let ((seen nil))
    (defrule jt-sup-b (:backward)
      if [and [jt-bar ?x ?y] :support ?f1 [jt-bar ?y ?z] :support ?f2 (progn (push (list (caddr ?f1) (caddr ?f2)) seen) (succeed))]
      then [jt-foo ?x ?z])
    (tell [and [jt-bar 1 2] [jt-bar 2 3]])
    (is-equal 1 (length (jt-answers (lambda (k) (ask [jt-foo 1 3] k)))))
    (is-equal 1 (length seen))
    (is-equal "[JT-BAR 1 2]" (princ-to-string (car (car seen)))))
  ;; Lisp code in a rule: a filter, and a generator using succeed
  (define-predicate jt-good (x)) (define-predicate jt-num (x))
  (defparameter *jt-books* '(decameron tom-jones))
  (defrule jt-reading (:backward)
    if (typecase ?cand
         (unbound-logic-variable (dolist (b *jt-books*) (with-unification (unify ?cand b) (succeed 'list-1))))
         (otherwise (when (member ?cand *jt-books*) (succeed 'list-1))))
    then [jt-good ?cand])
  (is-equal '("[JT-GOOD DECAMERON]" "[JT-GOOD TOM-JONES]") (jt-answers (lambda (k) (ask [jt-good ?x] k))))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [jt-good tom-jones] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [jt-good hamlet] k)))))
  (defrule jt-filter (:backward) if (not (eql ?x 'rusted)) then [jt-num ?x])
  (is-equal 1 (length (jt-answers (lambda (k) (ask [jt-num shiny] k)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [jt-num rusted] k))))))

(jtest joshua-rule-options-on-subgoals
  (jo-reset)
  (define-predicate jt-base (x)) (define-predicate jt-derived (x)) (define-predicate jt-top (x))
  (tell [jt-base 1])
  (defrule jt-der (:backward) if [jt-base ?x] then [jt-derived ?x])
  (defrule jt-top1 (:backward) if [jt-derived ?x] then [jt-top ?x])
  (defrule jt-top2 (:backward) if [and [jt-derived ?x] :do-backward-rules nil] then [jt-top ?x])
  ;; jt-top1 may use the backward rule for its subgoal, jt-top2 may not and finds nothing in the database
  (is-equal '("[JT-TOP 1]") (jt-answers (lambda (k) (ask [jt-top ?x] k))))
  (undefrule jt-top1)
  (is-equal nil (jt-answers (lambda (k) (ask [jt-top ?x] k))))
  (tell [jt-derived 2])
  (is-equal '("[JT-TOP 2]") (jt-answers (lambda (k) (ask [jt-top ?x] k)))))

;;; ---- support structure printed ----------------------------------------------------------------------------------------------------

(jtest joshua-print-query-results
  (jo-reset)
  (define-predicate jt-pr-has (p c)) (define-predicate jt-pr-eff (d c)) (define-predicate jt-pr-all (p d)) (define-predicate jt-pr-ok (d p c))
  (defrule jt-pr-cure (:backward)
    if [and [jt-pr-has ?p ?c] [jt-pr-eff ?d ?c] [not [jt-pr-all ?p ?d]]] then [jt-pr-ok ?d ?p ?c])
  (tell [and [jt-pr-has prima sore] [jt-pr-eff gargle sore] [not [jt-pr-all prima gargle]]])
  (let ((out (jt-output (lambda () (ask [jt-pr-ok ?d ?p sore] #'print-query-results)))))
    (is (jt-has out "[JT-PR-OK GARGLE PRIMA SORE] succeeded"))
    (is (jt-has out "It was derived from rule JT-PR-CURE"))
    (is (jt-has out "[JT-PR-HAS PRIMA SORE] was true in the database"))
    (is (jt-has out "[JT-PR-ALL PRIMA GARGLE] was false in the database")))
  (let ((out (jt-output (lambda () (ask [jt-pr-ok ?d ?p sore] #'graph-query-results)))))
    (is (jt-has out "JT-PR-CURE"))
    (is (jt-has out "(true in the database)"))
    (is (jt-has out "(false in the database)")))
  (let ((out (jt-output (lambda () (ask [jt-pr-has ?p ?c] #'print-query)))))
    (is-equal (format nil "[JT-PR-HAS PRIMA SORE]~%") out)))

;;; ---- questions ------------------------------------------------------------------------------------------------------------------------

(defun jt-with-answers (text thunk)
  (let ((joshua:*question-input* (make-string-input-stream text)) (joshua:*question-output* (make-string-output-stream)))
    (funcall thunk)))

(jtest joshua-questions
  (jo-reset)
  (define-predicate jt-lost (person object)) (define-predicate jt-poss (object suspect))
  (define-predicate jt-susp (person spouse)) (define-predicate jt-unfaith (person to))
  (defquestion jt-where (:backward) [jt-lost ?person ?object])
  ;; questions are not used unless asked for
  (is-equal nil (jt-with-answers (format nil "yes~%") (lambda () (jt-answers (lambda (k) (ask [jt-lost desdemona hanky] k))))))
  ;; a yes/no question
  (is-equal '("[JT-LOST DESDEMONA HANKY]")
            (jt-with-answers (format nil "yes~%") (lambda () (jt-answers (lambda (k) (ask [jt-lost desdemona hanky] k :do-questions t))))))
  (is-equal nil
            (jt-with-answers (format nil "no~%") (lambda () (jt-answers (lambda (k) (ask [jt-lost desdemona hanky] k :do-questions t))))))
  ;; a question with variables loops until a blank line
  (is-equal '("[JT-LOST EMILY PURSE]" "[JT-LOST EMMA RING]")
            (jt-with-answers (format nil "emily~%purse~%emma~%ring~%~%")
                             (lambda () (jt-answers (lambda (k) (ask [jt-lost ?who ?what] k :do-questions t))))))
  ;; a question can satisfy a subgoal of a rule
  (defrule jt-fidelity (:backward)
    if [and [jt-lost ?p ?o] [jt-poss ?o ?s] [jt-susp ?sp ?s]] then [jt-unfaith ?p ?sp])
  (tell [and [jt-poss hanky cassius] [jt-susp othello cassius]])
  (is-equal '("[JT-UNFAITH DESDEMONA OTHELLO]")
            (jt-with-answers (format nil "hanky~%~%") (lambda () (jt-answers (lambda (k) (ask [jt-unfaith desdemona othello] k :do-questions t))))))
  (let ((out (jt-with-answers (format nil "yes~%") (lambda () (jt-output (lambda () (ask [jt-lost a b] #'print-query-results :do-questions t)))))))
    (is (jt-has out "It was derived from question JT-WHERE"))))

(jtest joshua-custom-questions
  (jo-reset)
  (define-predicate jt-word (word language))
  (defquestion jt-check-word (:backward)
    [jt-word ?word ?language]
    :code ((query truth continuation &optional ignore)
           (typecase ?word
             (unbound-logic-variable (error "cannot enumerate words"))
             (otherwise (dolist (l '(english french)) (with-unification (unify ?language l) (succeed (list :answered-by l))))))))
  (let ((out (jt-output (lambda () (ask [jt-word boutique ?l] #'print-query-results :do-questions t)))))
    (is (jt-has out "[JT-WORD BOUTIQUE ENGLISH] succeeded"))
    (is (jt-has out "[JT-WORD BOUTIQUE FRENCH] succeeded"))
    (is (jt-has out "(:ANSWERED-BY FRENCH)")))
  ;; a body returning non-NIL succeeds once, NIL fails
  (define-predicate jt-q2 (x))
  (defquestion jt-q2-yes (:backward) [jt-q2 yes] :code ((q tv k) t))
  (defquestion jt-q2-no (:backward) [jt-q2 no] :code ((q tv k) nil))
  (is-equal 1 (length (jt-answers (lambda (k) (ask [jt-q2 yes] k :do-questions t)))))
  (is-equal 0 (length (jt-answers (lambda (k) (ask [jt-q2 no] k :do-questions t)))))
  (undefquestion jt-q2-yes)
  (is-equal 0 (length (jt-answers (lambda (k) (ask [jt-q2 yes] k :do-questions t))))))

;;; ---- the truth maintenance system ------------------------------------------------------------------------------------------------

(defun jt-tms-setup ()
  (jo-reset)
  (define-predicate jt-allergic (person drug) (ltms:ltms-predicate-model))
  (define-predicate jt-treated (person condition drug when) (ltms:ltms-predicate-model))
  (define-predicate jt-testfor (problem person when) (ltms:ltms-predicate-model))
  (define-predicate jt-schedule (problem person when) (ltms:ltms-predicate-model))
  (define-predicate jt-hascond (person condition when) (ltms:ltms-predicate-model))
  (defrule jt-schedule-tests (:forward)
    if [and [jt-allergic ?person ?drug] [jt-testfor ?problem ?person never-done]]
    then [jt-schedule allergies ?person now])
  (defrule jt-allergy-test (:forward)
    if [and [jt-treated ?person ?condition ?drug yesterday]
            [not [jt-hascond ?person ?condition today]]
            [jt-hascond ?person health today]]
    then [not [jt-allergic ?person ?drug]])
  (tell [and [jt-allergic john penicillin] [jt-hascond john pneumonia today] [jt-testfor allergies john never-done]]))

(jtest joshua-tms-contradiction-by-premises
  (jt-tms-setup)
  (is (jt-find "[jt-schedule allergies john now]"))
  ;; the contradiction rests on premises: without a policy the condition is signalled and the database is left as it was
  (let ((signalled nil))
    (handler-case (tell [not [jt-hascond john pneumonia today]])
      (joshua-contradiction (c) (setq signalled c)))
    (is signalled)
    (is (= 2 (length (joshua-contradiction-culprits signalled))))
    (is-equal :true (jt-truth (jt-obj "[jt-hascond john pneumonia today]"))))
  ;; the restart retracts a culprit: here the old premise
  (handler-bind ((joshua-contradiction
                   (lambda (c)
                     (invoke-restart 'unjustify-culprit
                                     (find :true (joshua-contradiction-culprits c) :key (lambda (l) (cl::jjust-polarity (cdr l))))))))
    (tell [not [jt-hascond john pneumonia today]]))
  (is-equal :false (jt-truth (jt-obj "[jt-hascond john pneumonia today]")))
  ;; the forward rule can now fire
  (let ((*contradiction-policy* (lambda (culprits)
                                  (find-if (lambda (c) (eq (cl::jpred-name (car c)) 'jt-allergic)) culprits))))
    (tell [and [jt-treated john pneumonia penicillin yesterday] [jt-hascond john health today]]))
  (is-equal :false (jt-truth (jt-obj "[jt-allergic john penicillin]")))
  ;; the scheduled test depended on the allergy: the TMS retracted it
  (is-equal :unknown (jt-truth (jt-obj "[jt-schedule allergies john now]")))
  (is (eq :true (jt-truth (jt-obj "[jt-testfor allergies john never-done]")))))

(jtest joshua-tms-policies
  (jt-tms-setup)
  (let ((*contradiction-policy* :retract-old))
    (tell [not [jt-hascond john pneumonia today]]))
  (is-equal :false (jt-truth (jt-obj "[jt-hascond john pneumonia today]")))
  (jt-tms-setup)
  (let ((*contradiction-policy* :retract-new))
    (tell [not [jt-hascond john pneumonia today]]))
  (is-equal :true (jt-truth (jt-obj "[jt-hascond john pneumonia today]"))))

(jtest joshua-tms-assumption-retracted-automatically
  (jo-reset)
  (define-predicate jt-tp (x) (ltms:ltms-predicate-model))
  (define-predicate jt-tq (x) (ltms:ltms-predicate-model))
  (tell [jt-tp 1] :justification :assumption)
  (tell [jt-tq 1])
  ;; a single assumption causes the contradiction: it is retracted without asking
  (tell [not [jt-tp 1]])
  (is-equal :false (jt-truth (jt-obj "[jt-tp 1]")))
  ;; a premise is never retracted without asking
  (signals-error (tell [jt-tp 1])))

(jtest joshua-tms-cascade-and-circularity
  (jo-reset)
  (define-predicate jt-a (x) (ltms:ltms-predicate-model))
  (define-predicate jt-b (x) (ltms:ltms-predicate-model))
  (define-predicate jt-c (x) (ltms:ltms-predicate-model))
  (define-predicate jt-d (x) (ltms:ltms-predicate-model))
  (defrule jt-ab (:forward) if [jt-a ?x] then [jt-b ?x])
  (defrule jt-bc (:forward) if [jt-b ?x] then [jt-c ?x])
  ;; b and c support each other as well
  (defrule jt-cb (:forward) if [jt-c ?x] then [jt-b ?x])
  (defrule jt-cd (:forward) if [and [jt-c ?x] [jt-b ?x]] then [jt-d ?x])
  (let ((a (tell [jt-a 1] :justification :assumption)))
    (is-equal :true (jt-truth (jt-obj "[jt-d 1]")))
    (unjustify a)
    ;; circular support does not keep b and c alive
    (is-equal :unknown (jt-truth a))
    (is-equal :unknown (jt-truth (jt-obj "[jt-b 1]")))
    (is-equal :unknown (jt-truth (jt-obj "[jt-c 1]")))
    (is-equal :unknown (jt-truth (jt-obj "[jt-d 1]")))
    ;; and they come back when a is believed again
    (tell [jt-a 1] :justification :assumption)
    (is-equal :true (jt-truth (jt-obj "[jt-d 1]")))))

(jtest joshua-tms-multiple-justifications
  (jo-reset)
  (define-predicate jt-cond (o c) (ltms:ltms-predicate-model))
  (define-predicate jt-temp (o v) (ltms:ltms-predicate-model))
  (let ((t1 (tell [jt-temp surface hot] :justification :assumption)))
    (tell [jt-cond surface melting])
    (defrule jt-det (:forward) if [jt-cond ?o melting] then [jt-temp ?o hot])
    (is-equal 2 (length (cl::jpred-justs t1)))
    (unjustify t1)
    (is-equal :true (jt-truth t1))
    (is-equal 1 (length (cl::jpred-justs t1)))
    ;; only primitive support can be unjustified
    (signals-error (unjustify t1))
    (is-equal :true (jt-truth t1))
    ;; removing the premise removes the derived belief
    (unjustify (jt-obj "[jt-cond surface melting]"))
    (is-equal :unknown (jt-truth t1))))

(jtest joshua-tms-justify-and-none
  (jo-reset)
  (define-predicate jt-j (x) (ltms:ltms-predicate-model))
  (let ((p (tell [jt-j 1] :justification :none)))
    (is-equal :unknown (jt-truth p))
    (let ((q (tell [jt-j 2] :justification :premise)))
      (justify p :true 'jt-because (list q))
      (is-equal :true (jt-truth p))
      (is-equal 1 (length (support p)))
      (is (eq q (car (cl::jo-support-objects p))))
      (untell q)
      (is-equal :unknown (jt-truth p)))))

(jtest joshua-tms-explain-and-support
  (jo-reset)
  (define-predicate jt-hi (eater lower) (ltms:ltms-predicate-model))
  (define-predicate jt-fm (eater food) (ltms:ltms-predicate-model))
  (defrule jt-basic (:forward) if [jt-fm ?e ?x] then [jt-hi ?e ?x])
  (defrule jt-trans (:forward) if [and [jt-fm ?e ?x] [jt-hi ?x ?f]] then [jt-hi ?e ?f])
  (tell [and [jt-fm red worm] [jt-fm worm algae]])
  (tell [jt-fm marple red] :justification :assumption)
  (let* ((obj (jt-find "[jt-hi marple algae]"))
         (out (jt-output (lambda () (explain obj)))))
    (is (jt-has out "[JT-HI MARPLE ALGAE] is true"))
    (is (jt-has out "It was derived from rule JT-TRANS"))
    (is (jt-has out "[JT-FM MARPLE RED] is true"))
    (is (jt-has out "It is an :ASSUMPTION"))
    (is (jt-has out "It is a :PREMISE"))
    (is (jt-has (jt-output (lambda () (explain obj 1))) "..."))
    (let ((sup (support obj)))
      (is-equal 3 (length sup))
      (is-equal 1 (length (support obj (lambda (j) (eq (nth-value 1 (destructure-justification j)) :assumption))))))
    (is (jt-has (jt-output (lambda () (graph-tms-support obj))) "JT-TRANS"))))

(jtest joshua-tms-untell-and-no-tms-errors
  (jo-reset)
  (define-predicate jt-u (x) (ltms:ltms-predicate-model))
  (define-predicate jt-u2 (x) (ltms:ltms-predicate-model))
  (define-predicate jt-plain (x))
  (defrule jt-urule (:forward) if [jt-u ?x] then [jt-u2 ?x])
  (let ((o (tell [jt-u 1])))
    (is-equal :true (jt-truth (jt-obj "[jt-u2 1]")))
    (untell o)
    (is-equal :unknown (jt-truth (jt-obj "[jt-u2 1]")))
    (multiple-value-bind (o2 newp) (tell [jt-u 1]) (declare (ignore o2)) (is newp))
    (is-equal :true (jt-truth (jt-obj "[jt-u2 1]"))))
  (signals-error (justify (tell [jt-plain 1]) :true 'x))
  (signals-error (unjustify [jt-u 5]))
  (signals-error (explain [jt-u 5])))

;;; ---- SAY and display ----------------------------------------------------------------------------------------------------------------

(jtest joshua-say
  (jo-reset)
  (define-predicate jt-fave (eater food))
  (is-equal "[JT-FAVE A B]" (jt-output (lambda () (say [jt-fave a b]))))
  (define-predicate-method (say jt-fave) (&optional (stream *standard-output*))
    (with-statement-destructured (eater food) self
      (format stream "The favorite meal of ~A is ~A" eater food)))
  (is-equal "The favorite meal of MONKEYS is BANANAS" (jt-output (lambda () (say [jt-fave monkeys bananas]))))
  (is-equal "Is it true that: The favorite meal of SPIDERS is FLIES?" (format nil "Is it true that: ~/joshua:format-say/?" [jt-fave spiders flies]))
  (tell [jt-fave bears honey])
  (is-equal (format nil "The favorite meal of BEARS is HONEY~%") (jt-output (lambda () (ask [jt-fave ?e ?f] #'say-query)))))

(jtest joshua-show-database-pattern
  (jo-reset)
  (define-predicate jt-sd (a b))
  (tell [and [jt-sd 1 x] [jt-sd 2 y] [not [jt-sd 3 x]]])
  (let ((out (jt-output (lambda () (show-database [jt-sd ?n x])))))
    (is (jt-has out "[JT-SD 1 X]")) (is (jt-has out "[JT-SD 3 X]")) (is (not (jt-has out "[JT-SD 2 Y]"))))
  (let ((out (jt-output (lambda () (show-database [jt-sd ?n x] nil)))))
    (is (jt-has out "[JT-SD 1 X]")) (is (not (jt-has out "[JT-SD 3 X]")))))

;;; ---- tracing --------------------------------------------------------------------------------------------------------------------------

(jtest joshua-tracing
  (jo-reset)
  (define-predicate jt-t1 (x)) (define-predicate jt-t2 (x)) (define-predicate jt-t3 (x))
  (defrule jt-trace-f (:forward) if [jt-t1 ?x] then [jt-t2 ?x])
  (defrule jt-trace-b (:backward) if [jt-t2 ?x] then [jt-t3 ?x])
  (is (not (jt-has (jt-output (lambda () (tell [jt-t1 0]))) "Firing")))
  (enable-tracing "forward rules")
  (let ((out (jt-output (lambda () (tell [jt-t1 1])))))
    (is (jt-has out "Firing forward rule JT-TRACE-F")))
  (reset-tracing)
  (enable-tracing "backward rules")
  (let ((out (jt-output (lambda () (ask [jt-t3 ?x] #'print-query)))))
    (is (jt-has out "Trying backward rule JT-TRACE-B"))
    (is (jt-has out "Succeeding from backward rule JT-TRACE-B"))
    (is (jt-has out "Retrying backward rule JT-TRACE-B"))
    (is (jt-has out "Failing backward rule JT-TRACE-B")))
  (reset-tracing)
  (enable-tracing "predications")
  (let ((out (jt-output (lambda () (tell [jt-t1 2]) (ask [jt-t1 ?x] #'print-query :do-backward-rules nil)))))
    (is (jt-has out "Telling [JT-T1 2]")) (is (jt-has out "Asking [JT-T1 ?X]")))
  (reset-tracing)
  (signals-error (enable-tracing "no such kind")))

;;; ---- commands, packages -------------------------------------------------------------------------------------------------------------

(jtest joshua-commands
  (jo-reset)
  (define-predicate jt-cmd (x))
  (tell [and [jt-cmd 1] [not [jt-cmd 2]]])
  (defrule jt-cmd-rule (:forward :documentation "doc") if [jt-cmd ?x] then [jt-cmd 9])
  (let ((out (jt-in-joshua (jt-output (lambda () (cp:execute-command "Show Joshua Database"))))))
    (is (jt-has out "[JT-CMD 1]")) (is (jt-has out "[JT-CMD 2]")))
  (let ((out (jt-in-joshua (jt-output (lambda () (cp:execute-command "Show Joshua Database [jt-cmd 2]"))))))
    (is (jt-has out "[JT-CMD 2]")) (is (not (jt-has out "[JT-CMD 1]"))))
  (is (jt-has (jt-output (lambda () (cp:execute-command "Show Joshua Predicates"))) "JT-CMD"))
  (is (jt-has (jt-output (lambda () (cp:execute-command "Show Joshua Rules"))) "JT-CMD-RULE"))
  (is (jt-has (jt-in-joshua (jt-output (lambda () (cp:execute-command "Show Rule Definition jt-cmd-rule")))) "defrule JT-CMD-RULE"))
  (is (jt-has (jt-output (lambda () (cp:execute-command "Enable Joshua Tracing forward rules"))) "forward"))
  (is (jt-has (jt-output (lambda () (cp:execute-command "Show Joshua Tracing"))) "forward"))
  (cp:execute-command "Reset Joshua Tracing")
  (is (null cl::*jo-trace*))
  (jt-in-joshua (cp:execute-command "Clear Joshua Database [jt-cmd 2]"))
  (is (null (jt-find "[jt-cmd 2]")))
  (is (jt-find "[jt-cmd 1]"))
  (cp:execute-command "Clear Joshua Database")
  (is-equal 0 (length (database-objects))))

(jtest joshua-packages
  ;; Joshua is usable from other packages with the JOSHUA: prefix
  (jo-reset)
  (joshua:define-predicate jt-pkg (x))
  (jt-in-joshua
    (joshua:tell (eval (joshua:read-joshua-form "[jt-pkg a]")))
    (let ((n 0)) (joshua:ask (eval (joshua:read-joshua-form "[jt-pkg ?x]")) (lambda (s) (declare (ignore s)) (incf n))) (is-equal 1 n)))
  (is (find-package "JOSHUA-USER"))
  (is (eq (find-symbol "ASK" "JOSHUA-USER") (find-symbol "ASK" "JOSHUA")))
  ;; the LTMS names are used with their prefix: JOSHUA-USER does not use LTMS (both export value-of)
  (is (not (eq (find-symbol "VALUE-OF" "JOSHUA") (find-symbol "VALUE-OF" "LTMS")))))

(jtest joshua-unbound-variable-outside-binder
  (signals-error (eval (read-joshua-form "(list ?nobody)"))))

;;; ---- the engines against brute force --------------------------------------------------------------------------------------------

(defun jt-closure-pairs (edges)
  "The transitive closure of the list of (a . b) edges, as a list of pairs."
  (let ((pairs (copy-list edges)) (changed t))
    (loop (unless changed (return))
          (setq changed nil)
          (dolist (p pairs)
            (dolist (q pairs)
              (when (and (eql (cdr p) (car q)) (not (member (cons (car p) (cdr q)) pairs :test #'equal)))
                (push (cons (car p) (cdr q)) pairs) (setq changed t)))))
    pairs))

(defun jt-closure (edges)
  "The transitive closure of EDGES as sorted strings."
  (jt-sorted (mapcar (lambda (p) (format nil "[JT-PATH ~D ~D]" (car p) (cdr p))) (jt-closure-pairs edges))))

(jtest joshua-engines-against-brute-force
  (let ((rng (make-rng 4242)))
    (dotimes (round 12)
      (jo-reset)
      (define-predicate jt-edge (a b)) (define-predicate jt-path (a b)) (define-predicate jt-bpath (a b))
      (let ((edges nil) (n (+ 4 (rand-int 5 rng))))
        (dotimes (i (+ 3 (rand-int 10 rng)))
          (let ((a (rand-int n rng)) (b (rand-int n rng)))
            (unless (or (= a b) (member (cons a b) edges :test #'equal)) (push (cons a b) edges))))
        ;; forward chaining, rules defined before the facts in odd rounds and after them in even rounds
        (flet ((rules ()
                 (defrule jt-p1 (:forward) if [jt-edge ?a ?b] then [jt-path ?a ?b])
                 (defrule jt-p2 (:forward) if [and [jt-path ?a ?b] [jt-edge ?b ?c]] then [jt-path ?a ?c])))
          (when (oddp round) (rules))
          (dolist (e edges) (tell [jt-edge ,(car e) ,(cdr e)]))
          (when (evenp round) (rules)))
        (let ((got (jt-sorted (mapcar #'princ-to-string (jo-matching-objects [jt-path ?x ?y] nil)))))
          (is-equal (jt-closure edges) got))
        ;; backward chaining over the same edges, asking from every start (cycle-free graphs only: a DAG check by closure)
        (let ((closure (jt-closure edges)))
          (unless (some (lambda (p) (eql (car p) (cdr p))) (jt-closure-pairs edges))
            (defrule jt-bp1 (:backward) if [jt-edge ?a ?b] then [jt-bpath ?a ?b])
            (defrule jt-bp2 (:backward) if [and [jt-edge ?a ?c] [jt-bpath ?c ?b]] then [jt-bpath ?a ?b])
            (let ((acc nil))
              (ask [jt-bpath ?x ?y] #'(lambda (s) (declare (ignore s)) (pushnew (format nil "[JT-PATH ~D ~D]" ?x ?y) acc :test #'string=)))
              (is-equal closure (jt-sorted acc)))))))))

(jtest joshua-tms-retraction-against-brute-force
  ;; after retracting random premises, the TMS beliefs equal the closure of the remaining edges
  (let ((rng (make-rng 4242)))
    (dotimes (round 8)
      (jo-reset)
      (define-predicate jt-edge (a b) (ltms:ltms-predicate-model))
      (define-predicate jt-path (a b) (ltms:ltms-predicate-model))
      (defrule jt-p1 (:forward) if [jt-edge ?a ?b] then [jt-path ?a ?b])
      (defrule jt-p2 (:forward) if [and [jt-path ?a ?b] [jt-edge ?b ?c]] then [jt-path ?a ?c])
      (let ((edges nil) (n 6) (objs nil))
        (dotimes (i 9)
          (let ((a (rand-int n rng)) (b (rand-int n rng)))
            (unless (or (= a b) (member (cons a b) edges :test #'equal))
              (push (cons a b) edges)
              (push (cons (cons a b) (tell [jt-edge ,a ,b])) objs))))
        (dolist (e (copy-list objs))
          (when (zerop (rand-int 2 rng))
            (unjustify (cdr e))
            (setq edges (remove (car e) edges :test #'equal))))
        (let ((believed (jt-sorted (mapcar #'princ-to-string
                                           (remove-if-not (lambda (o) (eq (jt-truth o) :true)) (jo-matching-objects [jt-path ?x ?y] nil))))))
          (is-equal (jt-closure edges) believed))))))

(deftest joshua-context-command
  ;; "Set Lisp Context Joshua" switches the package and the reader syntax, so that [adult ?x] can be typed
  (let ((*package* (find-package "COMMON-LISP-USER")) (*readtable* (copy-readtable nil)))
    (is (symbolp (read-from-string "[adult ?x]")))
    (jt-output (lambda () (cp:execute-command "Set Lisp Context Joshua")))
    (is (eq *package* (find-package "JOSHUA-USER")))
    (is-equal 'cl::%pred (car (read-from-string "[adult ?x]")))
    (joshua:disable-syntax)
    (is (symbolp (read-from-string "[adult ?x]")))))

(jtest joshua-atomic-action
  (jo-reset)
  (define-predicate jt-pp (a b)) (define-predicate jt-qq (a))
  (setq *jt-log* nil)
  (defrule jt-test-atomicity (:forward) if [and [jt-pp ?x ?y] [jt-qq ?y]] then (push (list ?x ?y) *jt-log*))
  (tell [jt-pp 1 2])
  (with-atomic-action
    (tell [jt-qq 2])
    (untell (jt-find "[jt-pp 1 2]")))
  ;; the trigger was satisfied half-way but not at the end: the rule does not run
  (is-equal nil *jt-log*)
  (tell [jt-pp 1 2])
  (is-equal '((1 2)) *jt-log*)
  ;; what is satisfied at the end runs, once the block is over
  (setq *jt-log* nil)
  (with-atomic-action
    (tell [and [jt-pp 5 6] [jt-qq 6]])
    (is-equal nil *jt-log*))
  (is-equal '((5 6)) *jt-log*)
  (is-equal 7 (with-atomic-action (+ 3 4))))

(jtest joshua-ask-restriction-mixins
  (jo-reset)
  (define-predicate jt-base (x))
  (define-predicate jt-plain (x))
  (define-predicate jt-dataonly (x) (ask-data-only-mixin))
  (define-predicate jt-rulesonly (x) (ask-rules-only-mixin))
  (define-predicate jt-both (x) (ltms:ltms-predicate-model ask-data-and-rules-only-mixin))
  (tell [jt-base 1])
  (defrule jt-r-plain (:backward) if [jt-base ?x] then [jt-plain ?x])
  (defrule jt-r-data (:backward) if [jt-base ?x] then [jt-dataonly ?x])
  (defrule jt-r-rules (:backward) if [jt-base ?x] then [jt-rulesonly ?x])
  (tell [jt-dataonly 2]) (tell [jt-rulesonly 2])
  (is-equal '("[JT-PLAIN 1]") (jt-answers (lambda (k) (ask [jt-plain ?x] k))))
  ;; a data-only predicate ignores its backward rules
  (is-equal '("[JT-DATAONLY 2]") (jt-answers (lambda (k) (ask [jt-dataonly ?x] k))))
  ;; a rules-only predicate ignores the database
  (is-equal '("[JT-RULESONLY 1]") (jt-answers (lambda (k) (ask [jt-rulesonly ?x] k))))
  ;; models can be combined
  (is (cl::jpdef-tms (gethash 'jt-both cl::*jo-predicates*)))
  (is (not (cl::jpdef-questions (gethash 'jt-both cl::*jo-predicates*)))))

(jtest joshua-contradiction-conditions
  (jo-reset)
  (define-predicate jt-obs (x) (ltms:ltms-predicate-model))
  ;; premises only: a hard contradiction, whose culprits are the premises
  (tell [jt-obs a])
  (let ((c (handler-case (progn (tell [not [jt-obs a]]) nil) (tms-hard-contradiction (c) c))))
    (is c)
    (is (typep c 'joshua-contradiction))
    (is (not (typep c 'tms-contradiction)))
    (is-equal 2 (length (tms-contradiction-premises c)))
    (is-equal 0 (length (tms-contradiction-non-premises c)))
    (is-equal 2 (length (tms-contradiction-support c)))
    (is-equal "[JT-OBS A]" (princ-to-string (tms-contradiction-contradictory-predication c))))
  ;; several assumptions: a soft contradiction; only the assumptions may be retracted
  (jo-reset)
  (define-predicate jt-obs (x) (ltms:ltms-predicate-model))
  (define-predicate jt-obs2 (x) (ltms:ltms-predicate-model))
  (defrule jt-from-two (:forward) if [and [jt-obs a] [jt-obs2 b]] then [not [jt-obs c]])
  (tell [jt-obs a] :justification :assumption)
  (tell [jt-obs2 b] :justification :assumption)
  (is-equal :false (jt-truth (jt-obj "[jt-obs c]")))
  (let ((c (handler-case (progn (tell [jt-obs c] :justification :assumption) nil) (tms-contradiction (c) c))))
    (is c)
    (is (typep c 'joshua-contradiction))
    (is (not (typep c 'tms-hard-contradiction)))
    (is-equal 3 (length (tms-contradiction-non-premises c)))
    (is-equal 3 (length (joshua-contradiction-culprits c)))
    (is-equal 0 (length (tms-contradiction-premises c))))
  ;; the database was left as it was
  (is-equal :false (jt-truth (jt-obj "[jt-obs c]")))
  ;; a policy decides: retract the newest culprit, the assumption just told
  (let ((*contradiction-policy* :retract-new))
    (tell [jt-obs c] :justification :assumption))
  (is-equal :false (jt-truth (jt-obj "[jt-obs c]")))
  (is-equal :true (jt-truth (jt-obj "[jt-obs a]"))))

(jtest joshua-predication-accessors
  (jo-reset)
  (define-predicate jt-emp (name dept))
  (is-equal 'jt-emp (predication-predicate [jt-emp "John" shipping]))
  (is-equal '(jt-emp "John" shipping) (predication-statement [jt-emp "John" shipping]))
  (let ((st (predication-statement [not [jt-emp "Eve" gardening]])))
    (is (eq (car st) 'not))
    (is-equal "[JT-EMP \"Eve\" GARDENING]" (princ-to-string (cadr st))))
  (is-equal :true (predication-truth-value (tell [jt-emp "A" b]))))

(jtest joshua-tail-variables
  (jo-reset)
  (define-predicate jt-things (traveller &rest objects))
  (tell [jt-things ann hat coat scarf])
  (is-equal '("[JT-THINGS ANN HAT COAT SCARF]") (jt-answers (lambda (k) (ask [jt-things ann . ?all] k))))
  (let ((acc nil))
    (ask [jt-things ann ?first . ?rest] #'(lambda (s) (declare (ignore s)) (push (list ?first ?rest) acc)))
    (is-equal '((hat (coat scarf))) acc)))

;;; ---- the object facility ---------------------------------------------------------------------------------------------------------

(jtest joshua-objects-basics
  (jo-reset)
  (define-object-type jt-resistor :slots (current voltage resistance))
  (let ((r1 (make-object jt-resistor :name r1)) (r2 (make-object jt-resistor :name r2)))
    (is (objectp r1))
    (is-equal 'r1 (object-name r1))
    (is (eq r1 (find-object 'r1)))
    (tell [value-of (r1 voltage) 10])
    (tell [value-of (r2 voltage) 5])
    (is-equal 10 (slot-value-of r1 'voltage))
    (is-equal 10 (slot-value-of r1 'voltage))
    ;; no accessor is installed on a symbol that belongs to CL
    (is (null (fboundp (find-symbol "SIZE" "COMMON-LISP"))))
    (is-equal '(nil nil) (multiple-value-list (slot-value-of r1 'current)))
    (is (slotp (fetch-slot '(r1 voltage))))
    (is (eq r1 (slot-my-object (fetch-slot '(r1 voltage)))))
    (is-equal "[VALUE-OF (R1 VOLTAGE) 10]" (princ-to-string (slot-current-predication (fetch-slot '(r1 voltage)))))
    ;; value-of in queries
    (is-equal '("[VALUE-OF (R2 VOLTAGE) 5]") (jt-answers (lambda (k) (ask [value-of (r2 voltage) ?v] k))))
    (is-equal 2 (length (jt-answers (lambda (k) (ask [value-of (?r voltage) ?v] k)))))
    (is-equal 1 (length (jt-answers (lambda (k) (ask [value-of (?r voltage) 10] k)))))
    ;; object-type-of
    (is (jt-answers (lambda (k) (ask [object-type-of ,r2 jt-resistor] k))))
    (is-equal '("[OBJECT-TYPE-OF #<JT-RESISTOR (R1)> JT-RESISTOR]") (jt-answers (lambda (k) (ask [object-type-of ,r1 ?type] k))))
    (is-equal 2 (length (jt-answers (lambda (k) (ask [object-type-of ?thing jt-resistor] k)))))
    (is-equal 0 (length (jt-answers (lambda (k) (ask [object-type-of ,r1 jt-capacitor] k)))))
    ;; errors
    (signals-error (make-object jt-resistor :name r1))
    (signals-error (make-object no-such-type :name x))
    (signals-error (tell [value-of (r9 voltage) 1]))
    (signals-error (tell [value-of (r1 nonsense) 1]))
    (signals-error (tell [object-type-of ,r1 jt-resistor]))
    (signals-error (tell [part-of ,r1 ,r2]))))

(jtest joshua-objects-ohms-law
  (jo-reset)
  (define-object-type jt-2term :slots (current voltage terminal-1-voltage terminal-2-voltage))
  (define-object-type jt-res2 :slots (resistance) :included-object-types (jt-2term))
  (define-object-type jt-cap2 :slots (capacitance) :included-object-types (jt-2term))
  (defrule jt-ohm (:forward)
    if [and [object-type-of ?resistor jt-res2] [value-of (?resistor current) ?i] [value-of (?resistor resistance) ?r]]
    then [value-of (?resistor voltage) ,(* ?i ?r)])
  (defrule jt-2term-voltage (:forward)
    if [and [object-type-of ?device jt-2term]
            [value-of (?device terminal-1-voltage) ?t1] [value-of (?device terminal-2-voltage) ?t2]]
    then [value-of (?device voltage) ,(- ?t2 ?t1)])
  (let ((r1 (make-object jt-res2 :name r1)) (c1 (make-object jt-cap2 :name c1)))
    (tell [value-of (r1 current) 10])
    (is-equal nil (nth-value 1 (slot-value-of r1 'voltage)))
    (tell [value-of (r1 resistance) 5])
    (is-equal 50 (slot-value-of r1 'voltage))
    ;; the order of the facts does not matter
    (let ((r2 (make-object jt-res2 :name r2)))
      (tell [value-of (r2 resistance) 3])
      (tell [value-of (r2 current) 4])
      (is-equal 12 (slot-value-of r2 'voltage)))
    ;; the rule for the included type applies to resistors and capacitors alike
    (tell [value-of (c1 terminal-1-voltage) 0])
    (tell [value-of (c1 terminal-2-voltage) 5])
    (is-equal 5 (slot-value-of c1 'voltage))
    (tell [value-of (r1 terminal-1-voltage) 1])
    (tell [value-of (r1 terminal-2-voltage) 7])
    ;; r1's voltage was 50 (from Ohm's law): a second, different voltage replaces it, the slot is single-valued
    (is-equal 6 (slot-value-of r1 'voltage))
    ;; an object has the types it includes
    (is-equal '(jt-res2 jt-2term)
              (let ((acc nil)) (ask [object-type-of ,r1 ?ty] #'(lambda (s) (declare (ignore s)) (push ?ty acc))) (reverse acc)))
    (is-equal 3 (length (jt-answers (lambda (k) (ask [object-type-of ?x jt-2term] k)))))))

(jtest joshua-objects-parts
  (jo-reset)
  (define-object-type jt-warehouse :slots (stock))
  (define-object-type jt-mill :slots (thing-being-milled))
  (define-object-type jt-factory :parts ((receiving jt-warehouse) (production jt-mill) (finished-goods jt-warehouse)))
  (let ((wf (make-object jt-factory :name wf-1)))
    (let ((parts nil)) (ask [part-of ?p ,wf] #'(lambda (s) (declare (ignore s)) (push (object-name ?p) parts)))
      (is-equal '(finished-goods production receiving) (jt-sorted-symbols parts)))
    (tell [value-of (wf-1 production thing-being-milled) widget])
    (tell [value-of (wf-1 receiving stock) 10])
    (tell [value-of (wf-1 finished-goods stock) 3])
    (is-equal 'widget (slot-value-of '(wf-1 production) 'thing-being-milled))
    ;; a part can be named by its object type as well as by its role
    (is-equal 'widget (slot-value-of '(wf-1 jt-mill) 'thing-being-milled))
    (is-equal "(WF-1 RECEIVING STOCK)" (princ-to-string (fetch-slot '(wf-1 receiving stock))))
    (is-equal 2 (length (jt-answers (lambda (k) (ask [value-of (?x stock) ?n] k)))))
    (is-equal 2 (length (jt-answers (lambda (k) (ask [object-type-of ?w jt-warehouse] k)))))
    (is (jt-answers (lambda (k) (ask [part-of ,(find-part wf 'production) ,wf] k))))
    (is-equal 0 (length (jt-answers (lambda (k) (ask [part-of ,wf ?whole] k)))))
    (signals-error (fetch-slot '(wf-1 production nothing)))
    (signals-error (fetch-slot '(wf-1 stock)))))

(defun jt-sorted-symbols (l) (sort (copy-list l) #'string< :key #'symbol-name))
(defun find-part (obj role) (cdr (assoc role (cl::jobject-parts obj))))

(jtest joshua-objects-slot-options
  (jo-reset)
  (define-object-type jt-person
    :slots ((age :initform 30) (sibling :set-valued t) name)
    :other-instance-variables (nickname (counter 5))
    :initializations ((tell [value-of (,self name) unnamed])))
  (let ((p (make-object jt-person :name john)))
    (is-equal 30 (slot-value-of p 'age))
    (is-equal 'unnamed (slot-value-of p 'name))
    (is-equal nil (object-instance-variable p 'nickname))
    (is-equal 5 (object-instance-variable p 'counter))
    (setf (object-instance-variable p 'nickname) 'jj)
    (is-equal 'jj (object-instance-variable p 'nickname))
    ;; single-valued: a new value replaces the old one
    (tell [value-of (john age) 31])
    (is-equal 31 (slot-value-of p 'age))
    (is-equal :false (jt-truth (jt-obj "[value-of (john age) 30]")))
    (is-equal 1 (length (jt-answers (lambda (k) (ask [value-of (john age) ?a] k)))))
    ;; set-valued: all values are believed
    (tell [value-of (john sibling) mary])
    (tell [value-of (john sibling) mark])
    (is-equal '(mark mary) (jt-sorted-symbols (slot-value-of p 'sibling)))
    (is-equal 2 (length (jt-answers (lambda (k) (ask [value-of (john sibling) ?s] k)))))))

(jtest joshua-objects-truth-maintenance
  (jo-reset)
  (define-object-type jt-adder
    :slots ((status :truth-maintenance t) (addend :truth-maintenance t) (augend :truth-maintenance t) (sum :truth-maintenance t)))
  (defrule jt-add (:forward)
    if [and [object-type-of ?a jt-adder] [ltms:value-of (?a addend) ?x] [ltms:value-of (?a augend) ?y]]
    then [ltms:value-of (?a sum) ,(+ ?x ?y)])
  (let ((a (make-object jt-adder :name adder-22)))
    (tell [ltms:value-of (adder-22 addend) 10] :justification :assumption)
    (tell [ltms:value-of (adder-22 augend) 5])
    (is-equal 15 (slot-value-of a 'sum))
    ;; the derived value is explained and goes when its support goes
    (is (jt-has (jt-output (lambda () (explain (slot-current-predication (fetch-slot '(adder-22 sum)))))) "It was derived from rule JT-ADD"))
    (unjustify (jt-obj "[ltms:value-of (adder-22 addend) 10]"))
    (is-equal nil (slot-value-of a 'sum))
    ;; the slot is truth maintained, so its predicate must be ltms:value-of
    (signals-error (tell [value-of (adder-22 status) ok]))
    ;; two different values from premises are a contradiction for a single-valued TMS slot
    (tell [ltms:value-of (adder-22 status) ok])
    (let ((c (handler-case (progn (tell [ltms:value-of (adder-22 status) broken]) nil) (tms-hard-contradiction (c) c))))
      (is c))
    (is-equal 'ok (slot-value-of a 'status))))

(jtest joshua-objects-actions-and-methods
  (jo-reset)
  (setq *jt-log* nil)
  (define-object-type jt-gauge
    :slots ((level :attached-actions t) (alarm :object-notifying t) plain))
  (define-object-method ((setf alarm) jt-gauge) (value predication)
    (when (eq (predication-truth-value predication) :true) (push (list :alarm (object-name self) value) *jt-log*)))
  (let ((g (make-object jt-gauge :name g1)))
    (add-action '(g1 level)
                (lambda (slot value pred old) (push (list :level value (predication-truth-value pred) old) *jt-log*)))
    (tell [value-of (g1 level) 3])
    (is-equal '((:level 3 :true :unknown)) *jt-log*)
    ;; a new value of a single-valued slot removes the old one: the action sees both changes
    (setq *jt-log* nil)
    (tell [value-of (g1 level) 4])
    (is-equal 2 (length *jt-log*))
    (is (member '(:level 3 :false :true) *jt-log* :test #'equal))
    (is (member '(:level 4 :true :unknown) *jt-log* :test #'equal))
    ;; a named action can be removed
    (add-action '(g1 level) (lambda (&rest args) (declare (ignore args)) (push :second *jt-log*)) :second)
    (remove-action '(g1 level) :second)
    (remove-action '(g1 level))
    (setq *jt-log* nil)
    (tell [value-of (g1 level) 5])
    (is-equal nil *jt-log*)
    ;; the object's method
    (tell [value-of (g1 alarm) fire])
    (is-equal '((:alarm g1 fire)) *jt-log*)
    (signals-error (add-action '(g1 plain) (lambda (&rest args) args)))
    g))

(jtest joshua-objects-equalities
  (jo-reset)
  (define-object-type jt-r :slots (current terminal-1-voltage terminal-2-voltage))
  (define-object-type jt-divider
    :slots (current terminal-1-voltage terminal-2-voltage)
    :parts ((resistor-1 jt-r) (resistor-2 jt-r))
    :equalities (((resistor-1 current) (resistor-2 current))
                 ((resistor-1 current) (current))
                 ((resistor-1 terminal-2-voltage) (resistor-2 terminal-1-voltage))
                 ((resistor-1 terminal-1-voltage) (terminal-1-voltage))
                 ((resistor-2 terminal-2-voltage) (terminal-2-voltage))))
  (let ((d (make-object jt-divider :name vd)))
    (tell [value-of (vd resistor-1 current) 2])
    (is-equal 2 (slot-value-of '(vd resistor-2) 'current))
    (is-equal 2 (slot-value-of d 'current))
    (tell [value-of (vd resistor-1 terminal-2-voltage) 6])
    (is-equal 6 (slot-value-of '(vd resistor-2) 'terminal-1-voltage))
    ;; a value told for the far end flows back through the links
    (tell [value-of (vd terminal-2-voltage) 0])
    (is-equal 0 (slot-value-of '(vd resistor-2) 'terminal-2-voltage))
    ;; values that are already there when the link is made are passed on
    (let ((a (make-object jt-r :name ea)) (b (make-object jt-r :name eb)))
      (tell [value-of (ea current) 9])
      (tell [equated (ea current) (eb current)])
      (is-equal 9 (slot-value-of b 'current))
      (tell [value-of (eb terminal-1-voltage) 4])
      (tell [equated (eb terminal-1-voltage) (ea terminal-1-voltage)])
      (is-equal 4 (slot-value-of a 'terminal-1-voltage)))))

(jtest joshua-objects-equalities-with-truth-maintenance
  (jo-reset)
  (define-object-type jt-w :slots ((out :truth-maintenance t)))
  (define-object-type jt-f :slots ((in :truth-maintenance t)))
  (let ((w (make-object jt-w :name w1)) (f (make-object jt-f :name f1)))
    (tell [equated (w1 out) (f1 in)])
    (tell [ltms:value-of (w1 out) 7] :justification :assumption)
    (is-equal 7 (slot-value-of f 'in))
    (unjustify (jt-obj "[ltms:value-of (w1 out) 7]"))
    (is-equal nil (slot-value-of f 'in))
    w))

(jtest joshua-objects-reset-and-show
  (jo-reset)
  (define-object-type jt-thing :slots (size))
  (let ((x (make-object jt-thing :name thing-a)))
    (tell [value-of (thing-a size) 3])
    (is (jt-has (jt-output #'show-objects) "THING-A"))
    (is (jt-has (jt-output (lambda () (cp:execute-command "Show Joshua Objects"))) "size: 3"))
    x)
  (jo-reset)
  (is (null (find-object 'thing-a)))
  (is (jt-has (jt-output #'show-objects) "no Joshua objects"))
  ;; the object predicates exist again after a reset
  (define-object-type jt-thing :slots (size))
  (make-object jt-thing :name thing-a)
  (tell [value-of (thing-a size) 4])
  (is-equal 4 (slot-value-of 'thing-a 'size)))

(jtest joshua-objects-question-context
  (jo-reset)
  (define-object-type jt-q :slots (reading))
  (make-object jt-q :name q1)
  (defquestion jt-get-reading (:backward) [value-of (?r reading) ?v] :context [object-type-of ?r jt-q])
  (is (find 'jt-get-reading cl::*jo-questions* :key #'cl::jquestion-name)))

(jtest joshua-objects-accessor-functions
  (jo-reset)
  (define-object-type jt-meter :slots (jt-reading))
  (let ((m (make-object jt-meter :name m1)))
    (tell [value-of (m1 jt-reading) 42])
    (is (fboundp 'jt-reading))
    (is-equal 42 (jt-reading m))))
