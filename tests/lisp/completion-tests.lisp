;;;; completion-tests.lisp -- Tab completion of symbols offers only symbols that name something.
;;;; The system lives in COMMON-LISP, which exports every symbol interned during boot, so the parameter and
;;;; local-variable names of the library code are exported but name nothing; they must not be offered.

(in-package :cl)

(deftest completion-offers-only-named-symbols
  (let ((*package* (find-package "CL-USER")))
    ;; a symbol with no function, value, class, type or documentation is not offered
    (intern "ZZQ-NOTHING-BOUND" "CL-USER")
    (is-equal nil (complete-symbol-names "zzq-nothing"))
    ;; things that do name something are
    (is (member "mapcar" (complete-symbol-names "mapca") :test #'string=))          ; function
    (is (member "if" (complete-symbol-names "if") :test #'string=))                 ; special operator
    (is (member "defun" (complete-symbol-names "defu") :test #'string=))            ; macro
    (is (member "*print-base*" (complete-symbol-names "*print-b") :test #'string=)) ; variable
    (is (member "standard-object" (complete-symbol-names "standard-o") :test #'string=)) ; class
    ;; a newly defined name appears as soon as it is bound
    (defvar zzq-now-a-variable 1)
    (is (member "zzq-now-a-variable" (complete-symbol-names "zzq-now") :test #'string=))
    ;; the library's own variable name `source` is no longer a candidate
    (is (not (member "source" (complete-symbol-names "sou") :test #'string=)))
    ;; the prefix of a symbol-completions call (as used by the editor) is filtered the same way
    (is (not (member "source" (symbol-completions "sou") :test #'string=)))))
