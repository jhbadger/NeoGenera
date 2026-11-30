;;;; 62-class-examiner-ui.lisp -- the Flavor / Class Examiner's commands and window.
;;;;
;;;; Listener commands, written the way Genera's are:
;;;;   :show flavor NAME                          a summary (also :show class NAME)
;;;;   :show flavor components NAME [options]     what a flavor is made of (:show class superclasses NAME for a class)
;;;;   :show flavor dependents NAME [options]     what is built on it (:show class subclasses NAME)
;;;;   :show flavor instance variables NAME       its state (:show class slots NAME)
;;;;   :show flavor initializations NAME          how to make one (:show class initargs NAME)
;;;;   :show flavor methods NAME                  its methods (:show class methods NAME)
;;;;   :show flavor operations NAME               what it handles (:show class generic functions NAME)
;;;;   :show flavor handler NAME OPERATION        how an operation is carried out; :code yes prints a template
;;;;   :show flavor differences A B               what two flavors (or classes) share and where they differ
;;;;   :show generic function NAME                a generic function and its methods
;;;;   :flavor examiner [NAME]                    a window with all of that, every name clickable
;;;;   :edit methods OP, :edit combined methods OP NAME, :list methods OP, :list combined methods OP NAME
;;;;                                              the Zmacs commands, from the Listener (see 35-method-editing.lisp)
;;;; The two families are interchangeable: a flavor is a class, and a class can be shown with the flavor commands.
;;;; Options follow the name as keywords: :brief yes, :duplicates yes, :levels 2, :match substring, :detailed yes,
;;;; :locally yes, :sort flavor, :output-destination window.  A keyword may be abbreviated to a unique prefix.

(in-package :cl)

;;; ---- options -------------------------------------------------------------------------------------------------------

(defun %ex-option-table (spec)
  (mapcar (lambda (s) (cons (string-downcase (symbol-name (car s))) s)) spec))

(defun %ex-find-option (table name)
  "The spec entry whose keyword is NAME or the only one NAME is a prefix of; NIL if none; an error if NAME is ambiguous."
  (let ((exact (assoc name table :test #'string=)))
    (if exact
        (cdr exact)
        (let ((hits (remove-if-not (lambda (e) (%starts-with (car e) name)) table)))
          (cond ((null hits) nil)
                ((null (cdr hits)) (cdr (car hits)))
                (t (error "The option :~A is ambiguous: ~{:~A~^ ~}" name (mapcar #'car hits))))))))

(defun %parse-examiner-options (text spec)
  "Parse TEXT, option keywords and their values, by SPEC: a list of (key type [values]) with TYPE :BOOL, :STRING,
:OPT-STRING (a substring or just the keyword), :INTEGER (a number or ALL) or :ENUM (one of VALUES).  Returns a property list."
  (let ((toks (%split-tokens text)) (table (%ex-option-table spec)) (plist nil))
    (loop
      (when (null toks) (return))
      (let ((tok (car toks)))
        (unless (and (> (length tok) 1) (char= (char tok 0) #\:))
          (error "Unexpected ~A: options are keywords such as ~{:~A~^ ~}" tok (mapcar #'car table)))
        (let* ((name (substitute #\- #\Space (string-downcase (subseq tok 1))))
               (entry nil)
               (rest (cdr toks)))
          ;; a two-word keyword, :instance variables, is tried before a one-word abbreviation of it
          (when (and rest (not (char= (char (car rest) 0) #\:)))
            (let ((joined (ignore-errors (%ex-find-option table (%string-concat name "-" (string-downcase (car rest)))))))
              (when joined (setq entry joined rest (cdr rest)))))
          (unless entry (setq entry (%ex-find-option table name)))
          (unless entry (error "~A is not an option here: the options are ~{:~A~^ ~}" tok (mapcar #'car table)))
          (let ((key (car entry)) (type (cadr entry)) (next (car rest)))
            (flet ((value-follows () (and next (not (char= (char next 0) #\:)))))
              (case type
                (:bool (cond ((and next (member (string-downcase next) '("yes" "true" "t") :test #'string=))
                              (setq plist (list* key t plist) rest (cdr rest)))
                             ((and next (member (string-downcase next) '("no" "false" "nil") :test #'string=))
                              (setq plist (list* key nil plist) rest (cdr rest)))
                             (t (setq plist (list* key t plist)))))
                (:string (unless (value-follows) (error "The option ~A needs a value" tok))
                 (setq plist (list* key next plist) rest (cdr rest)))
                (:opt-string (if (value-follows)
                                 (setq plist (list* key next plist) rest (cdr rest))
                                 (setq plist (list* key t plist))))
                (:integer (unless (value-follows) (error "The option ~A needs a number or ALL" tok))
                 (setq plist (list* key (if (string-equal next "all") nil (or (parse-integer next :junk-allowed t) (error "~A is not a number" next))) plist)
                       rest (cdr rest)))
                (:enum (unless (value-follows) (error "The option ~A needs one of ~{~A~^, ~}" tok (caddr entry)))
                 (let ((hit (find-if (lambda (v) (%starts-with v (string-downcase next))) (caddr entry))))
                   (unless hit (error "~A is not one of ~{~A~^, ~}" next (caddr entry)))
                   (setq plist (list* key (intern (string-upcase hit) "KEYWORD") plist) rest (cdr rest))))))
            (setq toks rest)))))
    plist))

(defparameter *ex-output-option* '(:output-destination :enum ("stream" "window")))

(defun %ex-symbol-arg (text)
  (or (%find-symbol-named text) (error "No symbol named ~A" text)))

(defun %ex-with-destination (opts title fn)
  (if (and (eq (getf opts :output-destination) :window) *wm*)
      (progn (open-report *wm* title (lambda (w out) (declare (ignore w)) (funcall fn out)) :class 'examiner-window :w 78 :h 24)
             (values))
      (funcall fn *standard-output*)))

(defun %ex-run (name-text options-text spec title fn)
  "Look up NAME-TEXT, parse OPTIONS-TEXT by SPEC (the output destination option is added) and call (FN symbol options stream)."
  (let* ((sym (%ex-symbol-arg name-text)) (opts (%parse-examiner-options options-text (cons *ex-output-option* spec))))
    (%ex-with-destination opts (format nil "~A ~A" title (%ex-string sym)) (lambda (stream) (funcall fn sym opts stream)))
    (values)))

(defun %ex-notes-from (opts)
  (let ((acc nil))
    (dolist (k '(:methods :instance-variables :initializations :slots :initargs))
      (when (getf opts k) (setq acc (list* k (getf opts k) acc))))
    acc))

(defparameter *ex-tree-options*
  '((:brief :bool) (:duplicates :bool) (:match :string) (:methods :opt-string) (:instance-variables :opt-string)
    (:initializations :opt-string) (:slots :opt-string) (:initargs :opt-string)))

;;; ---- the commands --------------------------------------------------------------------------------------------------

(defun %def-components (name options title)
  (%ex-run name options *ex-tree-options* title
           (lambda (sym opts stream)
             (examine-components sym :brief (getf opts :brief) :duplicates (getf opts :duplicates) :match (getf opts :match)
                                     :notes (%ex-notes-from opts) :stream stream))))
(defun %def-dependents (name options title)
  (%ex-run name options (cons '(:levels :integer) *ex-tree-options*) title
           (lambda (sym opts stream)
             (examine-dependents sym :brief (getf opts :brief) :duplicates (getf opts :duplicates) :levels (getf opts :levels)
                                     :match (getf opts :match) :notes (%ex-notes-from opts) :stream stream))))
(defun %def-ivars (name options title)
  (%ex-run name options '((:detailed :bool) (:locally :bool) (:direct :bool) (:match :string) (:sort :enum ("alphabetical" "flavor" "class"))) title
           (lambda (sym opts stream)
             (examine-instance-variables sym :detailed (getf opts :detailed) :locally (or (getf opts :locally) (getf opts :direct))
                                             :match (getf opts :match) :sort (getf opts :sort) :stream stream))))
(defun %def-inits (name options title)
  (%ex-run name options '((:detailed :bool) (:locally :bool) (:direct :bool) (:match :string) (:sort :enum ("alphabetical" "flavor" "class"))) title
           (lambda (sym opts stream)
             (examine-initializations sym :detailed (getf opts :detailed) :locally (or (getf opts :locally) (getf opts :direct))
                                          :match (getf opts :match) :sort (getf opts :sort) :stream stream))))
(defun %def-methods (name options title)
  (%ex-run name options '((:locally :bool) (:direct :bool) (:match :string) (:sort :enum ("alphabetical" "flavor" "class")) (:stop-at :string)
                          (:using-instance-variable :string))
           title
           (lambda (sym opts stream)
             (examine-methods sym :locally (or (getf opts :locally) (getf opts :direct)) :match (getf opts :match) :sort (getf opts :sort)
                                  :stop-at (and (getf opts :stop-at) (%ex-symbol-arg (getf opts :stop-at)))
                                  :stream stream))))
(defun %def-operations (name options title)
  (%ex-run name options '((:detailed :bool) (:match :string)) title
           (lambda (sym opts stream)
             (examine-operations sym :detailed (getf opts :detailed) :match (getf opts :match) :stream stream))))

(define-command (show-flavor :documentation "Summarize a flavor (or class): components, dependents, state, operations")
    ((name word :prompt "Flavor or class"))
  (examine-class (%ex-symbol-arg name)))
(define-command (show-class :documentation "Summarize a class (or flavor): superclasses, subclasses, slots, methods")
    ((name word :prompt "Class or flavor"))
  (examine-class (%ex-symbol-arg name)))

(define-command (show-flavor-components :documentation "What a flavor is made of, in order: :brief :duplicates :match :methods ...")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-components name options "Components of"))
(define-command (show-class-superclasses :documentation "The superclasses of a class, in precedence order")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-components name options "Superclasses of"))
(define-command (show-flavor-dependents :documentation "The flavors built on a flavor: :levels n :brief :duplicates :match")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-dependents name options "Dependents of"))
(define-command (show-class-subclasses :documentation "The subclasses of a class: :levels n :brief :duplicates :match")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-dependents name options "Subclasses of"))
(define-command (show-flavor-instance-variables :documentation "A flavor's instance variables: :detailed :locally :match :sort")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-ivars name options "Instance variables of"))
(define-command (show-class-slots :documentation "A class's slots: :detailed :direct :match :sort")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-ivars name options "Slots of"))
(define-command (show-flavor-initializations :documentation "The init keywords of a flavor and their defaults: :detailed :locally :match")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-inits name options "Initializations of"))
(define-command (show-class-initargs :documentation "The initialization arguments of a class: :detailed :direct :match :sort")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-inits name options "Initargs of"))
(define-command (show-flavor-methods :documentation "The methods of a flavor, by message: :locally :match")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-methods name options "Methods of"))
(define-command (show-class-methods :documentation "The methods applicable to a class: :direct :match :stop-at :sort class")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-methods name options "Methods of"))
(define-command (show-flavor-operations :documentation "The operations (messages and generic functions) a flavor handles: :detailed :match")
    ((name word :prompt "Flavor or class") (options string :default ""))
  (%def-operations name options "Operations of"))
(define-command (show-class-generic-functions :documentation "The generic functions applicable to a class: :detailed :match")
    ((name word :prompt "Class or flavor") (options string :default ""))
  (%def-operations name options "Generic functions of"))

(define-command (show-flavor-handler :documentation "How a flavor handles an operation: :show flavor handler NAME OPERATION [:code yes]")
    ((name word :prompt "Flavor or class") (operation word :prompt "Operation") (options string :default ""))
  (%ex-run name options '((:code :enum ("no" "yes" "detailed"))) (format nil "Handler for ~A of" operation)
           (lambda (sym opts stream)
             (examine-handler sym operation :code (member (getf opts :code) '(:yes :detailed)) :stream stream))))

(define-command (show-flavor-differences :documentation "What two flavors (or classes) share and where they differ: :match")
    ((first word :prompt "First flavor or class") (second word :prompt "Second flavor or class") (options string :default ""))
  (let ((opts (%parse-examiner-options options (list *ex-output-option* '(:match :string)))))
    (%ex-with-destination opts (format nil "Differences ~A ~A" first second)
                          (lambda (stream) (examine-differences (%ex-symbol-arg first) (%ex-symbol-arg second)
                                                                :match (getf opts :match) :stream stream)))
    (values)))

(define-command (show-generic-function :documentation "A generic function: lambda list, method combination, methods")
    ((name word :prompt "Generic function"))
  (examine-generic-function (%ex-symbol-arg name)))

(define-command (edit-methods :documentation "Edit the methods for a message or generic function, on every flavor and class")
    ((operation word :prompt "Message or generic function"))
  (unless *wm* (error "Edit Methods needs the window system (--ui)"))
  (edit-methods (open-editor *wm*) operation))
(define-command (list-methods :documentation "List the methods for a message or generic function, on every flavor and class")
    ((operation word :prompt "Message or generic function"))
  (unless *wm* (error "List Methods needs the window system (--ui)"))
  (edit-methods (open-editor *wm*) operation :go nil))
(define-command (edit-combined-methods :documentation "Edit the methods that make up a flavor's or class's handler: OPERATION NAME")
    ((operation word :prompt "Message or generic function") (name word :prompt "Flavor or class"))
  (unless *wm* (error "Edit Combined Methods needs the window system (--ui)"))
  (edit-combined-methods (open-editor *wm*) operation (%ex-symbol-arg name)))
(define-command (list-combined-methods :documentation "List the methods that make up a flavor's or class's handler: OPERATION NAME")
    ((operation word :prompt "Message or generic function") (name word :prompt "Flavor or class"))
  (unless *wm* (error "List Combined Methods needs the window system (--ui)"))
  (edit-combined-methods (open-editor *wm*) operation (%ex-symbol-arg name) :go nil))

;;; ---- the Examiner window -------------------------------------------------------------------------------------------

(defclass examiner-window (report-window) ())

(defmethod report-refreshed ((w examiner-window)) (setf (lw-scroll-back w) 1000000))     ; show the top of the page

(defun examiner-index-producer ()
  "The Examiner's first page: every flavor and every class that is not a flavor, each a link."
  (lambda (w out)
    (declare (ignore w))
    (%ex-title out "Flavor / Class Examiner")
    (%ex-style (out :dim) (format out "Click a name to examine it.  :flavor examiner NAME opens a flavor or class directly.~%"))
    (terpri out)
    (let ((flavors (%ex-sort-names (remove-duplicates (mapcar (lambda (n) (%flv-name (%find-flavor n))) *flavors*))))
          (classes nil))
      (labels ((walk (c)
                 (dolist (s (%cls-subclasses c))
                   (let ((n (%cls-name s)))
                     (when (and n (symbolp n) (not (memq n classes)) (not (%ex-flavor-of n)))
                       (setq classes (cons n classes)))
                     (walk s)))))
        (walk (find-class 'standard-object)))
      (%ex-title out (format nil "Flavors (~D)" (length flavors)))
      (dolist (f flavors) (write-string "  " out) (%ex-class-ref out f) (terpri out))
      (terpri out)
      (let ((classes (%ex-sort-names classes)))
        (%ex-title out (format nil "Classes (~D)" (length classes)))
        (dolist (c classes) (write-string "  " out) (%ex-class-ref out c) (terpri out))))))

(defun examiner-producer (name)
  "The Examiner's page for NAME, a flavor or class (or NIL for the index): its summary and every part in full."
  (if (null name)
      (examiner-index-producer)
      (lambda (w out)
        (declare (ignore w))
        (multiple-value-bind (kind sym) (%ex-need name)
          (let ((flavor (eq kind :flavor)))
            (examine-class sym :stream out)
            (flet ((section (title fn)
                     (terpri out)
                     (%ex-title out title)
                     (funcall fn)))
              (section (if flavor "Components" "Superclasses") (lambda () (examine-components sym :stream out)))
              (section (if flavor "Dependents" "Subclasses") (lambda () (examine-dependents sym :levels 3 :stream out)))
              (section (if flavor "Instance variables" "Slots") (lambda () (examine-instance-variables sym :detailed t :stream out)))
              (section (if flavor "Initializations" "Initialization arguments") (lambda () (examine-initializations sym :stream out)))
              (section "Methods" (lambda () (examine-methods sym :stream out)))
              (section "Operations" (lambda () (examine-operations sym :stream out))))
            (terpri out)
            (%ex-style (out :dim)
              (format out "Click a name to examine it, a method to edit it, an operation to edit all its methods.  BACKSPACE goes back.~%")))))))

(defun open-examiner (wm name)
  "Open the Examiner window on the flavor or class NAME (the index of all of them if NAME is NIL).  Without a window
system, print the summary."
  (if wm
      (let ((sym (and name (nth-value 1 (%ex-need name)))))
        (open-report wm (if sym (format nil "~A ~A" (if (%ex-flavor-of sym) "Flavor" "Class") (%ex-string sym)) "Flavor Examiner")
                     (examiner-producer sym) :class 'examiner-window :subject sym :w 80 :h 26))
      (if name (examine-class name) (format t "~&Flavors: ~{~A~^ ~}~%" (mapcar #'%ex-string *flavors*)))))

(defun %examiner-edit-method (m)
  (if *wm*
      (let ((ed (open-editor *wm*)) (*section-cache* nil))
        (multiple-value-bind (file pos note) (method-source-location ed m)
          (if file
              (progn (ed-goto-location ed file pos)
                     (when (eq note :definer)
                       (setf (wm-message *wm*) (format nil "~A has no definition of its own: this is where it comes from" (examined-method-label m)))))
              (setf (wm-message *wm*) (format nil "No source recorded for ~A" (examined-method-label m))))))
      (format t "~&~A~%" (examined-method-spec m))))

(defmethod window-mouse ((w examiner-window) kind lx ly button mods)
  (if (and (eq kind :press) (= button 0))
      (let ((p (%pres-at w lx ly)))
        (cond ((and p (eq (pres-type p) 'class-name-ref) (nth-value 0 (examinable-kind (pres-object p))))
               (let ((sym (pres-object p)))
                 (report-navigate w (examiner-producer sym) sym
                                  (format nil "~A ~A" (if (%ex-flavor-of sym) "Flavor" "Class") (%ex-string sym)))
                 t))
              ((and p (eq (pres-type p) 'examined-method-ref)) (%examiner-edit-method (pres-object p)) t)
              ((and p (eq (pres-type p) 'operation-ref) *wm*)
               (edit-methods (open-editor *wm*) (pres-object p)) t)
              (t (call-next-method))))
      (call-next-method)))

(define-command (flavor-examiner :documentation "Open the Flavor Examiner window, on a flavor or class if one is named")
    ((name word :default ""))
  (open-examiner *wm* (if (string= name "") nil (%ex-symbol-arg name))))
(define-command (class-examiner :documentation "Same as :flavor examiner") ((name word :default ""))
  (open-examiner *wm* (if (string= name "") nil (%ex-symbol-arg name))))

(define-select-activity #\X "Examiner" (lambda (w) (typep w 'examiner-window)) (lambda (wm) (open-examiner wm nil)))

;;; ---- clicking names in the Listener -------------------------------------------------------------------------------

(define-presentation-command (examine-in-window class-name-ref :documentation "Examine (Flavor Examiner)" :default t) (sym)
  (open-examiner *wm* sym))
(define-presentation-command (show-components-of class-name-ref :documentation "Show components / superclasses") (sym)
  (examine-components sym))
(define-presentation-command (show-dependents-of class-name-ref :documentation "Show dependents / subclasses") (sym)
  (examine-dependents sym :levels 2))
(define-presentation-command (show-state-of class-name-ref :documentation "Show instance variables / slots") (sym)
  (examine-instance-variables sym :detailed t))
(define-presentation-command (show-initializations-of class-name-ref :documentation "Show initializations") (sym)
  (examine-initializations sym))
(define-presentation-command (show-methods-of class-name-ref :documentation "Show methods") (sym)
  (examine-methods sym))
(define-presentation-command (show-operations-of class-name-ref :documentation "Show operations") (sym)
  (examine-operations sym))
(define-presentation-command (edit-examined-method examined-method-ref :documentation "Edit method" :default t) (m)
  (%examiner-edit-method m))
(define-presentation-command (edit-operation-methods operation-ref :documentation "Edit all methods for this operation" :default t) (op)
  (if *wm* (edit-methods (open-editor *wm*) op) (format t "~&~A~%" (mapcar #'examined-method-label (operation-methods op)))))
