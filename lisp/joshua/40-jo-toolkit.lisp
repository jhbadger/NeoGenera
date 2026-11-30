;;;; 40-jo-toolkit.lisp -- Joshua: SAY methods, the convenience continuations for ASK, tracing, displays, the Listener commands and the
;;;; JOSHUA, LTMS, JOSHUA-USER and CP packages.

(in-package :cl)

;;; ---- SAY and other predicate methods -------------------------------------------------------------------------------------------

(defvar *jo-methods* (make-hash-table :test 'equal) "(METHOD-NAME predicate) -> function (self . args), set by define-predicate-method.")

(defun jo-set-method (method pred function)
  (setf (gethash (list (string-upcase (symbol-name method)) pred) *jo-methods*) function)
  pred)

(defun jo-find-method (method pred)
  (gethash (list (string-upcase method) pred) *jo-methods*))

(defmacro jo-define-predicate-method ((method pred) lambda-list &body body)
  "(define-predicate-method (say foo) (&optional (stream *standard-output*)) body): SELF is the predication."
  `(jo-set-method ',method ',pred (lambda (self ,@lambda-list) ,@body)))

(defmacro jo-with-statement-destructured (vars pred &body body)
  "Bind the variables VARS (a lambda list like a predicate's) to the arguments of the predication PRED around BODY."
  (let ((tmp (make-symbol "ARGS")) (mode :req) (bindings nil))
    (dolist (v vars)
      (cond ((eq v '&optional) (setq mode :opt))
            ((eq v '&rest) (setq mode :rest))
            ((eq mode :rest) (push (list v tmp) bindings))
            (t (push (list v `(jo-deref (car ,tmp))) bindings) (push (list tmp `(cdr ,tmp)) bindings))))
    `(let* ((,tmp (jo-deref (jpred-args ,pred))) ,@(nreverse bindings)) ,@body)))

(defun jo-say (p &optional (stream *standard-output*))
  "Print the meaning of the predication P with its SAY method (by default just the predication)."
  (let ((p (jo-deref p)))
    (let ((m (and (jpred-p p) (symbolp (jpred-name p)) (jo-find-method "SAY" (jpred-name p)))))
      (if m (funcall m p stream) (format stream "~A" p))
      nil)))

(defun jo-say-string (p)
  (with-output-to-string (s) (jo-say p s)))

(defun jo-format-say (stream arg &rest ignore)
  "A FORMAT directive function: (format t \"~/joshua:format-say/\" predication) calls the SAY method."
  (declare (ignore ignore))
  (jo-say arg stream))

;;; ---- continuations for ASK -------------------------------------------------------------------------------------------------------

(defun jo-print-query (s &optional (stream *standard-output*))
  "An ASK continuation: print the instantiated query."
  (fresh-line stream)
  (format stream "~A~%" (jo-ask-query s))
  nil)

(defun jo-say-query (s &optional (stream *standard-output*))
  "An ASK continuation: print the instantiated query with its SAY method."
  (fresh-line stream)
  (jo-say (jo-ask-query s) stream)
  (terpri stream)
  nil)

(defun %jo-print-support (q truth deriv stream indent)
  (let ((pad (make-string indent :initial-element #\Space))
        (qs (if (jpred-p q) (%jo-bare-string q) (princ-to-string q))))
    (format stream "~A~A succeeded~%" pad qs)
    (cond ((jpred-p (car deriv))
           (format stream "~A~A was ~A in the database~%" pad (%jo-bare-string (car deriv)) (%jo-truth-name truth)))
          ((eq (car deriv) 'and)
           (dolist (sup (cdr deriv)) (%jo-print-support (car sup) (cadr sup) (cddr sup) stream indent)))
          ((eq (car deriv) 'or)
           (let ((sup (cadr deriv))) (%jo-print-support (car sup) (cadr sup) (cddr sup) stream indent)))
          ((and (consp (car deriv)) (eq (caar deriv) 'rule))
           (format stream "~A It was derived from rule ~A~%" pad (cadr (car deriv)))
           (dolist (sup (cdr deriv)) (%jo-print-support (car sup) (cadr sup) (cddr sup) stream (+ indent 1))))
          ((and (consp (car deriv)) (eq (caar deriv) 'question))
           (format stream "~A It was derived from question ~A~%" pad (cadr (car deriv)))
           (when (cadr deriv) (format stream "~A ~S~%" pad (cadr deriv))))
          ((%jo-modal-name (car deriv))
           (let ((sup (cadr deriv)))
             (if sup
                 (%jo-print-support (car sup) (cadr sup) (cddr sup) stream indent)
                 (format stream "~A It is not the case~%" pad)))))))

(defun jo-print-query-results (s &optional (stream *standard-output*))
  "An ASK continuation: print the answer and why it succeeded (database lookups, rules and questions)."
  (%jo-print-support (car s) (cadr s) (cddr s) stream 0)
  nil)

(defun %jo-graph-support (q truth deriv stream prefix last root)
  (let ((qs (if (jpred-p q) (%jo-bare-string q) (princ-to-string q)))
        (child (concatenate 'string prefix (if root "" (if last "    " "|   ")))))
    (format stream "~A~A~A~%" prefix (if root "" (if last "`-- " "|-- ")) qs)
    (cond ((jpred-p (car deriv))
           (format stream "~A`-- (~A in the database)~%" child (%jo-truth-name truth)))
          ((eq (car deriv) 'and)
           (let ((i 0) (n (length (cdr deriv))))
             (dolist (sup (cdr deriv)) (setq i (+ i 1)) (%jo-graph-support (car sup) (cadr sup) (cddr sup) stream child (= i n) nil))))
          ((eq (car deriv) 'or)
           (let ((sup (cadr deriv))) (%jo-graph-support (car sup) (cadr sup) (cddr sup) stream child t nil)))
          ((and (consp (car deriv)) (member (caar deriv) '(rule question)))
           (let* ((subs (remove-if-not (lambda (sup) (and (consp sup) (jpred-p (car sup)))) (cdr deriv))) (i 0) (n (length subs)))
             (format stream "~A~A<~A ~A>~%" child (if subs "|-- " "`-- ") (string-downcase (symbol-name (caar deriv))) (cadr (car deriv)))
             (dolist (sup subs) (setq i (+ i 1)) (%jo-graph-support (car sup) (cadr sup) (cddr sup) stream child (= i n) nil))))
          ((%jo-modal-name (car deriv))
           (let ((sup (cadr deriv))) (when sup (%jo-graph-support (car sup) (cadr sup) (cddr sup) stream child t nil)))))))

(defun jo-graph-query-results (s &optional (stream *standard-output*))
  "An ASK continuation: draw the support of the answer as an indented tree."
  (%jo-graph-support (car s) (cadr s) (cddr s) stream "" t t)
  nil)

;;; ---- tracing ----------------------------------------------------------------------------------------------------------------------

(defun %jo-trace-kinds (spec)
  (let ((s (string-downcase (if (symbolp spec) (symbol-name spec) spec))))
    (flet ((has (word) (and (%string-search word s 0) t)))
      (cond ((or (string= s "") (has "all")) '(:predications :forward :backward :tms :questions))
            ((has "predication") '(:predications))
            ((has "forward") '(:forward))
            ((has "backward") '(:backward))
            ((or (has "tms") (has "truth")) '(:tms))
            ((has "question") '(:questions))
            (t (jo-error "Unknown kind of Joshua tracing ~S: use predications, forward rules, backward rules, TMS operations, questions or all" spec))))))

(defun jo-enable-tracing (&optional (kind "all"))
  "Trace the events of KIND: predications, forward rules, backward rules, TMS operations, questions or all."
  (dolist (k (%jo-trace-kinds kind)) (pushnew k *jo-trace*))
  *jo-trace*)

(defun jo-disable-tracing (&optional (kind "all"))
  (dolist (k (%jo-trace-kinds kind)) (setq *jo-trace* (remove k *jo-trace*)))
  *jo-trace*)

(defun jo-reset-tracing () (setq *jo-trace* nil *jo-trace-rules* nil) nil)

(defun jo-show-tracing (&optional (stream *standard-output*))
  (if *jo-trace*
      (format stream "Joshua is tracing: ~{~A~^, ~}~%" (mapcar (lambda (k) (string-downcase (symbol-name k))) (reverse *jo-trace*)))
      (format stream "Joshua tracing is off~%")))

;;; ---- displays ---------------------------------------------------------------------------------------------------------------------

(defun %jo-form-string (f)
  "A read form of a rule shown with the Joshua syntax."
  (cond ((atom f) (prin1-to-string f))
        ((eq (car f) '%jv) (cadr f))
        ((eq (car f) '%ja) "?")
        ((eq (car f) '%comma) (concatenate 'string "," (%jo-form-string (cadr f))))
        ((%jo-predform-p f) (let ((it (if (eq (car f) '%pred) (cadr f) (caddr f)))) (concatenate 'string "[" (%jo-list-body it) "]")))
        (t (concatenate 'string "(" (%jo-list-body f) ")"))))

(defun %jo-list-body (l)
  (let ((parts nil))
    (loop (cond ((null l) (return))
                ((consp l) (when (member (car l) '(%jv %ja)) (push (%jo-form-string l) parts) (return))
                           (push (%jo-form-string (car l)) parts) (setq l (cdr l)))
                (t (push "." parts) (push (%jo-form-string l) parts) (return))))
    (let ((out (make-string-output-stream)) (first t))
      (dolist (p (nreverse parts)) (unless first (write-string " " out)) (setq first nil) (write-string p out))
      (get-output-stream-string out))))

(defun jo-show-predicates (&optional (stream *standard-output*))
  (let ((names (reverse *jo-predicate-order*)))
    (if names
        (dolist (n names)
          (let ((d (gethash n *jo-predicates*)))
            (format stream "~A ~A~:[~; (LTMS)~]~%" (symbol-name n) (jpdef-lambda-list d) (jpdef-tms d))))
        (format stream "No Joshua predicates are defined.~%"))
    (values)))

(defun jo-show-rules (&optional (stream *standard-output*))
  (if (or *jo-rules* *jo-questions*)
      (progn
        (dolist (r (reverse *jo-rules*))
          (format stream "~A  ~(~A~)~@[  importance ~A~]~@[  ~S~]~%" (jrule-name r) (jrule-kind r)
                  (and (jrule-importance r) (%jo-importance-value (jrule-importance r))) (jrule-doc r)))
        (dolist (q (reverse *jo-questions*))
          (format stream "~A  question~@[  ~S~]~%" (jquestion-name q) (jquestion-doc q))))
      (format stream "No Joshua rules are defined.~%"))
  (values))

(defun jo-show-rule-definition (name &optional (stream *standard-output*))
  (let ((r (find-if (lambda (r) (string-equal (symbol-name (jrule-name r)) (if (symbolp name) (symbol-name name) name))) *jo-rules*)))
    (if (null r)
        (format stream "There is no rule named ~A~%" name)
        (format stream "(defrule ~A (~(~S~)~@[ :documentation ~S~])~%   if ~A~%   then ~A)~%" (jrule-name r) (jrule-kind r) (jrule-doc r)
                (%jo-form-string (first (jrule-source r))) (%jo-form-string (second (jrule-source r)))))
    (values)))

;;; ---- the JOSHUA, LTMS, JOSHUA-USER and CP packages

(defun jo-predication-statement (p)
  "The statement of the predication P as a list: the predicate and its arguments, or (NOT [predication]) for a false one."
  (if (eq (jpred-truth p) :false)
      (list (find-symbol "NOT" "COMMON-LISP") (%make-jpred (jpred-name p) (jpred-args p) :true))
      (cons (jpred-name p) (jpred-args p))))

(defun jo-reset ()
  "Forget everything: predications, rules, questions, predicate definitions, tracing."
  (jo-clear t t)
  (clrhash *jo-predicates*)
  (setq *jo-predicate-order* nil)
  (clrhash *jo-methods*)
  (%jo-objects-reset)
  (setq *jo-trace* nil *jo-trace-rules* nil *jo-agenda* nil *jo-current-just* nil)
  t)

(defun %jo-unquote (x) (if (and (consp x) (eq (car x) 'quote)) (cadr x) x))

(defun jo-enter ()
  "Set the package to JOSHUA-USER and the readtable to Joshua syntax (like the Set Lisp Context Joshua command)."
  (let ((p (find-package "JOSHUA-USER")))
    (when p (setq *package* p)))
  (jo-enable-syntax)
  t)

(defun %jo-pattern-from-string (text)
  "The predication TEXT (such as \"[adult ?x]\") as a free-floating predication, or NIL for blank or ALL."
  (let ((s (string-trim " " text)))
    (if (or (string= s "") (string-equal s "all"))
        nil
        (let ((form (jo-read-from-string s)))
          (eval form)))))

(define-command (show-joshua-database :documentation "List the predications in the Joshua database, optionally only those matching a pattern")
    ((pattern string :default "All" :prompt "Matching pattern [default All]")
     (opposite word :default "yes" :prompt "Opposite truth value too"))
  (jo-show-database (%jo-pattern-from-string pattern) (not (member (string-downcase opposite) '("no" "n" "nil" "false") :test #'string=))))

(define-command (clear-joshua-database :documentation "Remove predications matching a pattern (or all of them) from the Joshua database")
    ((predications string :default "All" :prompt "Predications, All, or None [default All]")
     (rules word :default "no" :prompt "Undefine all rules too"))
  (let ((p (%jo-pattern-from-string predications)) (undef (and (member (string-downcase rules) '("yes" "y" "t" "true") :test #'string=) t)))
    (cond ((string-equal (string-trim " " predications) "none") (when undef (jo-clear nil t)))
          ((null p) (jo-clear t undef))
          (t (dolist (o (jo-matching-objects p t)) (jo-untell o))
             (when undef (jo-clear nil t))))
    (format t "Done.~%")))

(define-command (show-joshua-predicates :documentation "List the defined Joshua predicates and their arguments") ()
  (jo-show-predicates))

(define-command (show-joshua-rules :documentation "List the defined Joshua rules and questions") ()
  (jo-show-rules))

(define-command (show-rule-definition :documentation "Show the definition of a Joshua rule") ((name word :prompt "Rule name"))
  (jo-show-rule-definition name))

(define-command (enable-joshua-tracing :documentation "Trace predications, forward rules, backward rules, TMS operations, questions or all")
    ((kind string :default "all" :prompt "Type of tracing"))
  (jo-enable-tracing kind) (jo-show-tracing))

(define-command (disable-joshua-tracing :documentation "Stop tracing Joshua events of a kind (default all)")
    ((kind string :default "all" :prompt "Type of tracing"))
  (jo-disable-tracing kind) (jo-show-tracing))

(define-command (reset-joshua-tracing :documentation "Turn all Joshua tracing off") () (jo-reset-tracing) (jo-show-tracing))

(define-command (show-joshua-tracing :documentation "Show which kinds of Joshua tracing are on") () (jo-show-tracing))

(define-command (explain-predication :documentation "Explain the TMS justification of the database predications matching a pattern")
    ((pattern string :prompt "Predication pattern"))
  (let ((objs (jo-matching-objects (%jo-pattern-from-string pattern) nil)))
    (if objs (dolist (o objs) (jo-explain o)) (format t "No predication matches.~%"))))

(define-command (set-lisp-context-joshua :documentation "Use the JOSHUA-USER package and Joshua syntax: [predicate args] and ?variables") ()
  (jo-enter) (format t "Joshua context: package ~A~%" (package-name *package*)))

(let* ((j (or (find-package "JOSHUA") (%make-package "JOSHUA" nil nil)))
       (l (or (find-package "LTMS") (%make-package "LTMS" nil nil)))
       (cp (or (find-package "CP") (%make-package "CP" nil nil))))
  (flet ((fn (name f) (let ((s (intern name j))) (setf (symbol-function s) f) (export s j)))
         (mac (name target)
           (let ((s (intern name j)))
             (eval `(defmacro ,s (&rest args) (cons ',target args)))
             (export s j)))
         (sym (name) (export (intern name j) j))
         (var (name value) (let ((s (intern name j))) (eval `(defvar ,s ',value)) (export s j))))
    (fn "TELL" #'jo-tell) (fn "UNTELL" #'jo-untell) (fn "CLEAR" #'jo-clear)
    (fn "UNIFY" #'jo-unify-op) (fn "VARIANT" #'jo-variant-p) (fn "SUCCEED" #'jo-succeed)
    (fn "DIFFERENT-OBJECTS" #'jo-different-objects)
    (fn "MAKE-PREDICATION" #'jo-make-predication) (fn "PREDICATIONP" #'jpred-p)
    (fn "COPY-OBJECT-IF-NECESSARY" #'jo-copy-object-if-necessary)
    (fn "ASK-QUERY" #'jo-ask-query) (fn "ASK-QUERY-TRUTH-VALUE" #'jo-ask-query-truth-value)
    (fn "ASK-DERIVATION" #'jo-ask-derivation) (fn "ASK-DATABASE-PREDICATION" #'jo-ask-database-predication)
    (fn "PRINT-QUERY" #'jo-print-query) (fn "SAY-QUERY" #'jo-say-query)
    (fn "PRINT-QUERY-RESULTS" #'jo-print-query-results) (fn "GRAPH-QUERY-RESULTS" #'jo-graph-query-results)
    (fn "SAY" #'jo-say) (fn "FORMAT-SAY" #'jo-format-say)
    (fn "EXPLAIN" #'jo-explain) (fn "GRAPH-TMS-SUPPORT" #'jo-graph-tms-support)
    (fn "SUPPORT" #'jo-support) (fn "UNJUSTIFY" #'jo-unjustify) (fn "JUSTIFY" #'jo-justify)
    (fn "DESTRUCTURE-JUSTIFICATION" #'jo-destructure-justification)
    (fn "RULE-DOCUMENTATION" #'jo-rule-documentation)
    (fn "ENABLE-SYNTAX" #'jo-enable-syntax) (fn "DISABLE-SYNTAX" #'jo-disable-syntax) (fn "ENTER" #'jo-enter)
    (fn "READ-JOSHUA-FORM" #'jo-read-from-string)
    (fn "SHOW-DATABASE" #'jo-show-database) (fn "SHOW-PREDICATES" #'jo-show-predicates) (fn "SHOW-RULES" #'jo-show-rules)
    (fn "ENABLE-TRACING" #'jo-enable-tracing) (fn "DISABLE-TRACING" #'jo-disable-tracing) (fn "RESET-TRACING" #'jo-reset-tracing)
    (fn "RESET" #'jo-reset)
    (fn "DATABASE-OBJECTS" #'jo-database-objects)
    (fn "PREDICATION-TRUTH-VALUE" #'jpred-truth)
    (fn "PREDICATION-PREDICATE" #'jpred-name)
    (fn "PREDICATION-STATEMENT" #'jo-predication-statement)
    (import 'tms-contradiction-contradictory-predication j) (export 'tms-contradiction-contradictory-predication j)
    (import 'tms-contradiction-justification j) (export 'tms-contradiction-justification j)
    (import 'tms-contradiction-support j) (export 'tms-contradiction-support j)
    (import 'tms-contradiction-premises j) (export 'tms-contradiction-premises j)
    (import 'tms-contradiction-non-premises j) (export 'tms-contradiction-non-premises j)
    (fn "MATCHING-PREDICATIONS" (lambda (pattern &optional (opposite t)) (jo-matching-objects pattern opposite)))
    (mac "ASK" 'jo-ask) (mac "DEFRULE" 'jo-defrule) (mac "DEFQUESTION" 'jo-defquestion)
    (mac "DEFINE-PREDICATE" 'jo-define-predicate-macro)
    (mac "UNDEFINE-PREDICATE" 'jo-undefine-predicate-macro)
    (mac "UNDEFRULE" 'jo-undefrule-macro) (mac "UNDEFQUESTION" 'jo-undefquestion-macro)
    (mac "WITH-UNIFICATION" 'jo-with-unification) (mac "WITH-UNBOUND-LOGIC-VARIABLES" 'jo-with-unbound-logic-variables)
    (mac "MAP-OVER-DATABASE-PREDICATIONS" 'jo-map-over-database-predications)
    (mac "DEFINE-PREDICATE-METHOD" 'jo-define-predicate-method)
    (mac "WITH-STATEMENT-DESTRUCTURED" 'jo-with-statement-destructured)
    (mac "WITH-ATOMIC-ACTION" 'jo-with-atomic-action)
    (sym "KNOWN") (sym "PROVABLE") (sym "PREDICATION")
    (sym "ASK-DATA-ONLY-MIXIN") (sym "ASK-RULES-ONLY-MIXIN") (sym "ASK-QUESTIONS-ONLY-MIXIN")
    (sym "ASK-DATA-AND-RULES-ONLY-MIXIN") (sym "ASK-DATA-AND-QUESTIONS-ONLY-MIXIN") (sym "ASK-RULES-AND-QUESTIONS-ONLY-MIXIN")
    (var "*TRUE*" :true) (var "*FALSE*" :false) (var "*UNKNOWN*" :unknown) (var "*CONTRADICTORY*" :contradictory)
    (import 'unbound-logic-variable j) (export 'unbound-logic-variable j)
    (import 'joshua-error j) (export 'joshua-error j)
    (import 'joshua-contradiction j) (export 'joshua-contradiction j)
    (import 'unjustify-culprit j) (export 'unjustify-culprit j)
    (import 'joshua-contradiction-culprits j) (export 'joshua-contradiction-culprits j)
    (import 'joshua-contradiction-object j) (export 'joshua-contradiction-object j)
    (import 'tms-contradiction j) (export 'tms-contradiction j)
    (import 'tms-hard-contradiction j) (export 'tms-hard-contradiction j))
  (let ((s (intern "LTMS-PREDICATE-MODEL" l))) (export s l))
  (let ((s (intern "EXECUTE-COMMAND" cp))) (setf (symbol-function s) (lambda (line) (execute-command-line (string-downcase line)))) (export s cp)))

(defmacro jo-define-predicate-macro (name lambda-list &rest options)
  "(define-predicate NAME (ARGS...) [(ltms:ltms-predicate-model)] ...)"
  `(jo-define-predicate ',name ',lambda-list ',options))

(defmacro jo-undefine-predicate-macro (name) `(jo-undefine-predicate ',(%jo-unquote name)))
(defmacro jo-undefrule-macro (name) `(jo-undefine-rule ',(%jo-unquote name)))
(defmacro jo-undefquestion-macro (name) `(jo-undefine-question ',(%jo-unquote name)))

(let ((p (or (find-package "JOSHUA-USER")
             (let ((p (make-package "JOSHUA-USER" :use (list (find-package "COMMON-LISP")))))
               ;; CL happens to contain a symbol named VARIANT: the Joshua one shadows it
               (shadowing-import (list (find-symbol "VARIANT" (find-package "JOSHUA"))) p)
               (use-package (find-package "JOSHUA") p)
               p))))
  p)
