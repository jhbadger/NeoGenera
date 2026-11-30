;;;; 35-class-examiner.lisp -- the Flavor / Class Examiner: finding out about flavors and CLOS classes.
;;;;
;;;; Genera's Flavor Examiner answers "what is this flavor made of, what does it handle, and what happens when I send
;;;; it a message?"  (Show Flavor Components, Dependents, Differences, Handler, Initializations, Instance Variables,
;;;; Methods, Operations; Edit Methods and Edit Combined Methods in Zmacs).  Its CLOS counterpart is the Show Class
;;;; family (Superclasses, Subclasses, Slots, Initargs, Methods, Generic Functions).  This file does both with one set of
;;;; functions: every EXAMINE-... function takes the name of a flavor or of a CLOS class (a flavor is a class too, so
;;;; its CLOS side can be examined as well) and shows the flavor view or the class view, as the name calls for.
;;;;
;;;; The functions print to a stream.  On a window stream the names are presentations (a class name, an operation, a
;;;; method), so the Listener and the Examiner window let you click on them; on any other stream the output is text.
;;;; The data underneath is available too: EXAMINED-METHOD records, FLAVOR-COMBINED-METHODS, CLASS-COMBINED-METHODS.
;;;; The commands (:show flavor components ...) are in lisp/ui/62-class-examiner-ui.lisp and the Zmacs-style editor
;;;; commands (Edit Methods ...) in lisp/editor/35-method-editing.lisp.

(in-package :cl)

;;; ---- output helpers: presentations only where there is a window -----------------------------------------------------

(define-presentation-type 'class-name-ref '(symbol))        ; the name of a flavor or class: click to examine it
(define-presentation-type 'examined-method-ref '(t))        ; an EXAMINED-METHOD: click to edit its source
(define-presentation-type 'operation-ref '(t))              ; an operation (message or generic function name)

(defmacro %ex-style ((stream style) &body body)
  (let ((s (gensym)))
    `(let ((,s ,stream))
       (if (typep ,s 'pane-stream) (with-style (,s ,style) ,@body) (progn ,@body)))))

(defmacro %ex-pres ((stream object type) &body body)
  (let ((s (gensym)) (o (gensym)))
    `(let ((,s ,stream) (,o ,object))
       (if (typep ,s 'pane-stream) (with-output-as-presentation (,s ,o ,type) ,@body) (progn ,@body)))))

(defun %ex-string (x)
  "X as the examiner prints names: lower case, package-qualified when the package is not the current one."
  (string-downcase (let ((*print-pretty* nil)) (prin1-to-string x))))

(defun %ex-name< (a b) (string< (%ex-string a) (%ex-string b)))
(defun %ex-sort-names (list) (sort (copy-list list) #'%ex-name<))

(defun %ex-indent (out n) (when (> n 0) (write-string (make-string n #\Space) out)))

(defun %ex-class-ref (out name &optional text)
  (%ex-pres (out name 'class-name-ref) (%ex-style (out :link) (write-string (or text (%ex-string name)) out))))

(defun %ex-operation-ref (out op)
  (%ex-pres (out op 'operation-ref) (%ex-style (out :link) (write-string (%ex-string op) out))))

(defun %ex-substring-p (needle name)
  (or (null needle) (not (stringp needle)) (string= needle "")
      (if (%string-search (string-downcase needle) (%ex-string name) 0) t nil)))

(defun %ex-title (out text) (%ex-style (out :bold) (write-string text out)) (terpri out))

(defun %ex-flavor-of (name) (and (symbolp name) name (%find-flavor name nil)))

;;; ---- what a name denotes ---------------------------------------------------------------------------------------------

(defun examinable-kind (x)
  "Returns (values kind name) for X, a symbol naming a flavor or a class, a class, or an instance: KIND is :FLAVOR for a
flavor, :CLASS for any other class and NIL when X names neither; NAME is the symbol (the flavor or class name)."
  (let ((name (cond ((classp x) (%cls-name x))
                    ((and x (symbolp x)) x)
                    ((structp x) (let ((c (ignore-errors (class-of x)))) (and c (classp c) (%cls-name c))))
                    (t nil))))
    (cond ((null name) (values nil nil))
          ((%ex-flavor-of name) (values :flavor (%flv-name (%ex-flavor-of name))))
          ((and (symbolp name) (find-class name nil)) (values :class name))
          (t (values nil name)))))

(defun %ex-need (x)
  "(values kind name class) for X, or an error saying that X is neither a flavor nor a class."
  (multiple-value-bind (kind name) (examinable-kind x)
    (unless kind (error "~S is neither a flavor nor a class" (if (symbolp x) x (ignore-errors (%abbrev x 40)))))
    (values kind name (find-class name))))

;;; ---- examined methods ------------------------------------------------------------------------------------------------

(defstruct (examined-method (:conc-name exm-) (:constructor %make-exm) (:copier nil))
  "One method of a flavor or of a generic function.  KIND is :FLAVOR or :CLOS; OPERATION the message (a keyword) or the
generic function's name; OWNER the flavor (for a flavor method) or the class that makes a CLOS method relevant;
QUALIFIERS the method type (flavor: NIL or a one-element list) or the CLOS qualifiers; SPECIALIZERS the CLOS
specializers (class names or (EQL value)); OBJECT the flavor method record or the CLOS method."
  kind operation owner qualifiers specializers object)

(defun examined-method-spec (m)
  "The name of M as DEFMETHOD writes it: (flavor [type] message) for a flavor method, (generic-function qualifiers...
(specializers)) for a CLOS method."
  (if (eq (exm-kind m) :flavor)
      (if (exm-qualifiers m)
          (list (exm-owner m) (car (exm-qualifiers m)) (exm-operation m))
          (list (exm-owner m) (exm-operation m)))
      (append (list (exm-operation m)) (exm-qualifiers m) (list (exm-specializers m)))))

(defun examined-method-label (m)
  "A one-line description of M: \"flavor type message\" or \"gf qualifiers (specializers)\"."
  (if (eq (exm-kind m) :flavor)
      (format nil "~A~@[ ~A~]" (%ex-string (exm-owner m)) (and (exm-qualifiers m) (%ex-string (car (exm-qualifiers m)))))
      (format nil "~@[~{~A ~}~](~{~A~^ ~})" (mapcar #'%ex-string (exm-qualifiers m)) (mapcar #'%ex-string (exm-specializers m)))))

(defun %ex-method-ref (out m &optional text)
  (%ex-pres (out m 'examined-method-ref) (%ex-style (out :link) (write-string (or text (examined-method-label m)) out))))

(defun examined-method-automatic-p (m)
  "True if the system made M itself: a gettable or settable instance variable's method, or a slot's reader or writer."
  (if (eq (exm-kind m) :flavor)
      (if (cadddr (exm-object m)) t nil)
      (let ((c (and (exm-owner m) (symbolp (exm-owner m)) (find-class (exm-owner m) nil))))
        (and c (classp c)
             (some (lambda (sd) (or (member (exm-operation m) (slotd-readers sd) :test #'equal)
                                    (member (exm-operation m) (slotd-writers sd) :test #'equal)))
                   (%cls-direct-slots c))
             t))))

(defun %flavor-own-methods (fname)
  "The EXAMINED-METHOD records for the methods flavor FNAME defines itself (including the ones DEFFLAVOR makes)."
  (let ((name (%flv-name (%find-flavor fname))))
    (mapcar (lambda (e)
              (%make-exm :kind :flavor :operation (car e) :owner name :qualifiers (if (cadr e) (list (cadr e)) nil) :object e))
            (%flv-methods (%find-flavor name)))))

(defun %clos-exm (m owner)
  (%make-exm :kind :clos :operation (gf-name (method-gf m)) :owner owner :qualifiers (method-qualifiers m)
             :specializers (mapcar (lambda (s) (if (consp s) (list 'eql (cdr s)) (%cls-name s))) (method-specializers m))
             :object m))

(defun examined-method-lambda-list (m)
  "The lambda list of M without the instance, when it is known: a CLOS method's own list; NIL for a flavor method."
  (if (eq (exm-kind m) :clos) (method-lambda-list (exm-object m)) nil))

;;; ---- flavors: the pieces ---------------------------------------------------------------------------------------------

(defun %flavor-method-table (fname &optional locally)
  "An alist (operation . methods) for flavor FNAME, the methods most specific flavor first; LOCALLY: only FNAME's own."
  (let ((acc nil))
    (dolist (n (if locally (list fname) (%flavor-lin fname)))
      (dolist (x (%flavor-own-methods n))
        (let ((cell (assoc (exm-operation x) acc)))
          (if cell (rplacd cell (append (cdr cell) (list x))) (setq acc (cons (list (exm-operation x) x) acc))))))
    (nreverse acc)))

(defun %flavor-plan (fname msg)
  "How flavor FNAME's handler for MSG is put together: (values entries style order) where ENTRIES is a list of
(role . examined-method) in the order the methods run (outermost first), ROLE one of :INVERSE-AROUND :WHOPPER :AROUND
:OVERRIDE :GUARD :BEFORE :PRIMARY :TYPED :AFTER.  This mirrors %BUILD-HANDLER in 55-flavors.lisp."
  (let* ((lin (%flavor-lin fname)) (spec (%combination-spec lin msg)) (style (or (car spec) :daemon))
         (first-p (eq (cadr spec) :base-flavor-first))
         (arounds nil) (invs nil) (whoppers nil) (befores nil) (afters nil) (primaries nil) (defaults nil)
         (typed nil) (overrides nil) (ors nil) (ands nil) (cases nil))
    (dolist (n lin)
      (dolist (x (%flavor-own-methods n))
        (when (eq (exm-operation x) msg)
          (let ((type (car (exm-qualifiers x))))
            (cond ((eq type :around) (setq arounds (cons x arounds)))
                  ((eq type :inverse-around) (setq invs (cons x invs)))
                  ((eq type :whopper) (setq whoppers (cons x whoppers)))
                  ((eq type :before) (setq befores (cons x befores)))
                  ((eq type :after) (setq afters (cons x afters)))
                  ((eq type :default) (setq defaults (cons x defaults)))
                  ((null type) (setq primaries (cons x primaries)))
                  ((and (consp type) (eq (car type) :case) (eq style :case))
                   (unless (assoc (cadr type) cases) (setq cases (cons (cons (cadr type) x) cases))))
                  ((and (eq type :or) (member style '(:daemon-with-or :case))) (setq ors (cons x ors)))
                  ((and (eq type :and) (eq style :daemon-with-and)) (setq ands (cons x ands)))
                  ((and (eq type :override) (eq style :daemon-with-override)) (setq overrides (cons x overrides)))
                  (t (setq typed (cons x typed))))))))
    (setq arounds (reverse arounds) invs (reverse invs) whoppers (reverse whoppers) befores (reverse befores)
          afters (reverse afters) primaries (reverse primaries) defaults (reverse defaults) typed (reverse typed)
          overrides (reverse overrides) ors (reverse ors) ands (reverse ands) cases (reverse cases))
    (flet ((ord (l) (if first-p (reverse l) l))
           (tag (role l) (mapcar (lambda (x) (cons role x)) l)))
      (let ((core
              (cond ((member style '(:daemon :daemon-with-or :daemon-with-and :daemon-with-override))
                     (append (tag :guard (ord (cond ((eq style :daemon-with-or) ors) ((eq style :daemon-with-and) ands) (t nil))))
                             (let ((p (or (car primaries) (car defaults)))) (if p (list (cons :primary p)) nil))))
                    ((eq style :case)
                     (append (tag :guard (ord ors))
                             (tag :typed (mapcar #'cdr cases))
                             (let ((p (or (car primaries) (car defaults)))) (if p (list (cons :primary p)) nil))))
                    (t (append (tag :typed (ord typed)) (tag :primary (ord (or primaries defaults))))))))
        (if (null core)
            (values nil style (cadr spec))
            (values (append (tag :inverse-around (reverse invs)) (tag :whopper whoppers) (tag :around arounds)
                            (tag :override (ord overrides)) (tag :before befores) core (tag :after (reverse afters)))
                    style (cadr spec)))))))

(defun flavor-combined-methods (flavor message)
  "The methods that make up FLAVOR's handler for MESSAGE, in the order they run, as a list of EXAMINED-METHOD records.
Returns (values methods combination-type); METHODS is NIL if FLAVOR does not handle MESSAGE.  FLAVOR-COMBINED-METHOD-ROLES
also says what part each method plays."
  (multiple-value-bind (entries style) (%flavor-plan (%flv-name (%find-flavor flavor)) message)
    (values (mapcar #'cdr entries) style)))

(defun flavor-combined-method-roles (flavor message)
  "Like FLAVOR-COMBINED-METHODS but returns a list of (role . examined-method), ROLE being :INVERSE-AROUND, :WHOPPER,
:AROUND, :OVERRIDE, :GUARD, :BEFORE, :PRIMARY, :TYPED or :AFTER."
  (values (%flavor-plan (%flv-name (%find-flavor flavor)) message)))

(defun %flavor-ivar-info (fname)
  "A list of (ivar owner-flavor gettable settable inittable default-form has-default special) for every instance variable of
flavor FNAME, base flavors' first."
  (let ((acc nil) (lin (%flavor-lin fname)))
    (dolist (n (reverse lin))
      (let ((f (%find-flavor n)))
        (dolist (spec (%flv-ivars f))
          (let ((v (car spec)))
            (unless (assoc v acc)
              (let ((src (find-if (lambda (s) (and (eq (car s) :ivar) (eq (cadr s) v))) (%flv-sources f)))
                    (gettable nil) (settable nil) (inittable nil) (special nil))
                (dolist (m lin)
                  (let ((mf (%find-flavor m)))
                    (when (memq v (%flv-gettable mf)) (setq gettable t))
                    (when (memq v (%flv-settable mf)) (setq settable t))
                    (when (memq v (%flv-inittable mf)) (setq inittable t))
                    (when (memq v (%flavor-own-special-ivars mf)) (setq special t))))
                (setq acc (cons (list v n gettable settable inittable (and src (cddr src)) (if (cdr spec) t nil) special) acc))))))))
    (nreverse acc)))

(defun %flavor-default-init-forms (fname &optional locally)
  "Alist (keyword . form-or-:unknown) of the :DEFAULT-INIT-PLIST entries of flavor FNAME and its components (only FNAME's
own when LOCALLY), most specific flavor's first."
  (let ((acc nil))
    (dolist (n (if locally (list fname) (%flavor-lin fname)))
      (let ((f (%find-flavor n)))
        (dolist (d (%flv-default-init-plist f))
          (unless (assoc (car d) acc)
            (let ((src (find-if (lambda (s) (and (eq (car s) :init) (eq (cadr s) (car d)))) (%flv-sources f))))
              (setq acc (cons (cons (car d) (if src (cddr src) :unknown)) acc)))))))
    (nreverse acc)))

;;; ---- classes: the pieces ---------------------------------------------------------------------------------------------

(defun %class-limit (class stop-at)
  "The classes of CLASS's precedence list that count as 'above' it, down from CLASS: up to STOP-AT (a class) and never T."
  (let ((acc nil) (t-class (find-class 't)))
    (dolist (c (%cls-cpl class))
      (unless (eq c t-class)
        (setq acc (cons c acc))
        (when (and stop-at (eq c stop-at)) (return))))
    (nreverse acc)))

(defun %class-methods (class &key direct stop-at)
  "The EXAMINED-METHOD records of the methods applicable to instances of CLASS: those with a specializer that is CLASS
(DIRECT) or one of its superclasses (up to STOP-AT; T does not count), most specific class first."
  (let* ((limit (if direct (list class) (%class-limit class stop-at))) (acc nil))
    (dolist (gf *generic-functions*)
      (dolist (m (gf-methods gf))
        (let ((best nil))
          (dolist (s (method-specializers m))
            (when (and (not (consp s)) (memq s limit))
              (let ((pos (position s limit)))
                (when (or (null best) (< pos (car best))) (setq best (cons pos s))))))
          (when best (setq acc (cons (cons (car best) (%clos-exm m (%cls-name (cdr best)))) acc))))))
    (mapcar #'cdr (sort acc (lambda (a b)
                              (let ((na (%ex-string (exm-operation (cdr a)))) (nb (%ex-string (exm-operation (cdr b)))))
                                (cond ((string< na nb) t)
                                      ((string< nb na) nil)
                                      (t (< (car a) (car b))))))))))

(defun %class-slot-provider (class slotd)
  "The class in CLASS's precedence list that most specifically defines the slot SLOTD (by name)."
  (dolist (c (%cls-cpl class) (%cls-name class))
    (when (find (slotd-name slotd) (%cls-direct-slots c) :key #'slotd-name) (return (%cls-name c)))))

(defun class-combined-methods (gf class &key position)
  "The methods of the generic function GF (a name or the function) applicable to instances of CLASS (a class or its
name), as EXAMINED-METHOD records in the order the standard method combination runs them: :AROUND methods, :BEFORE
methods, the primary methods (most specific first; each can call the next), :AFTER methods (least specific first).
POSITION is the required argument CLASS is meant for (default: the first one some method specializes on a superclass of
CLASS).  Returns (values methods gf-combination) with GF-COMBINATION NIL for the standard combination."
  (let* ((g (%as-gf gf)) (c (if (classp class) class (find-class class)))
         (cpl (%cls-cpl c)) (n (length (%cls-cpl c))))
    (unless g (error "~S is not a generic function" gf))
    (let* ((pos (or position
                    (let ((found nil))
                      (dotimes (i (max 1 (gf-nreq g)))
                        (when (and (null found)
                                   (some (lambda (m) (let ((s (nth i (method-specializers m))))
                                                       (and s (not (consp s)) (not (eq s (find-class 't))) (memq s cpl))))
                                         (gf-methods g)))
                          (setq found i)))
                      (or found 0))))
           (rank (lambda (m)
                   (let ((s (nth pos (method-specializers m))))
                     (cond ((null s) n)
                           ((consp s) -1)                         ; an EQL specializer is most specific
                           (t (or (position s cpl) n))))))
           (hits (remove-if-not (lambda (m)
                                  (let ((s (nth pos (method-specializers m))))
                                    (or (null s) (consp s) (eq s (find-class 't)) (memq s cpl))))
                                (gf-methods g)))
           (hits (remove-if (lambda (m) (let ((s (nth pos (method-specializers m)))) (and (consp s) t))) hits))
           (sorted (sort (copy-list hits) (lambda (a b) (< (funcall rank a) (funcall rank b)))))
           (comb (gf-combination g)))
      (flet ((q (m) (car (method-qualifiers m))))
        (values
         (mapcar (lambda (m) (%clos-exm m (let ((s (nth pos (method-specializers m)))) (if (and s (not (consp s))) (%cls-name s) 't))))
                 (if comb
                     sorted
                     (append (remove-if-not (lambda (m) (eq (q m) :around)) sorted)
                             (remove-if-not (lambda (m) (eq (q m) :before)) sorted)
                             (remove-if-not (lambda (m) (null (method-qualifiers m))) sorted)
                             (reverse (remove-if-not (lambda (m) (eq (q m) :after)) sorted))
                             (remove-if (lambda (m) (member (q m) '(nil :around :before :after))) sorted))))
         comb)))))

(defun %operation-candidates (text)
  "The symbols TEXT (a string or symbol) could mean as an operation: the keyword (a message) and the symbol (a generic
function)."
  (let* ((s (if (symbolp text) (symbol-name text) text))
         (bare (if (and (> (length s) 0) (char= (char s 0) #\:)) (subseq s 1) s))
         (kw (find-symbol (string-upcase bare) "KEYWORD"))
         (sym (if (symbolp text) text (%find-symbol-named bare))))
    (remove-duplicates (remove nil (list kw sym)))))

(defun operation-methods (operation)
  "Every method, on any flavor or generic function, for OPERATION (a symbol or its name: for a message the keyword is
found with or without its colon): a list of EXAMINED-METHOD records, flavor methods first, sorted by owner."
  (let ((ops (%operation-candidates operation)) (flav nil) (clos nil))
    (dolist (fname (%ex-sort-names (remove-duplicates (mapcar (lambda (n) (%flv-name (%find-flavor n))) *flavors*))))
      (dolist (x (%flavor-own-methods fname))
        (when (member (exm-operation x) ops) (setq flav (cons x flav)))))
    (dolist (o ops)
      (let ((gf (and (not (keywordp o)) (%find-gf o))))
        (when gf
          (dolist (m (gf-methods gf))
            (setq clos (cons (%clos-exm m (let ((s (car (method-specializers m)))) (if (and s (not (consp s))) (%cls-name s) 't))) clos))))))
    (append (reverse flav)
            (sort (reverse clos) (lambda (a b) (string< (%ex-string (exm-owner a)) (%ex-string (exm-owner b))))))))

;;; ---- trees: components, superclasses, dependents, subclasses --------------------------------------------------------

(defun %flavor-children (root)
  "A function giving the children of a flavor in the component display of ROOT: flavors included at that point (where
they sit in the ordering), then its components; ROOT also gets VANILLA-FLAVOR last."
  (let* ((lin (%flavor-lin root)) (heads nil))
    ;; an included flavor goes under the last flavor of the order that includes it
    (dolist (h lin)
      (let ((parent nil))
        (dolist (m lin)
          (when (and (not (eq m h)) (memq h (%flv-included (%find-flavor m)))) (setq parent m)))
        (when (and parent (not (memq h (%flavor-walk root))))
          (setq heads (cons (cons h parent) heads)))))
    (setq heads (reverse heads))
    (lambda (node)
      (let ((kids (append (mapcar #'car (remove-if-not (lambda (h) (eq (cdr h) node)) heads))
                          (remove 'vanilla-flavor (mapcar (lambda (c) (%flv-name (%find-flavor c))) (%flv-components (%find-flavor node)))))))
        (if (and (eq node root) (memq 'vanilla-flavor lin)) (append kids (list 'vanilla-flavor)) kids)))))

(defun %flavor-included-tag (parent child)
  (if (memq child (%flv-included (%find-flavor parent))) "  (included)" nil))

(defun %flavor-dependents (name)
  "The flavors that have NAME as a component or an included flavor (directly), alphabetical, as (flavor . included-p)."
  (let ((acc nil))
    (dolist (n (remove-duplicates (mapcar (lambda (x) (%flv-name (%find-flavor x))) *flavors*)))
      (let ((f (%find-flavor n)))
        (cond ((memq name (mapcar (lambda (c) (%flv-name (%find-flavor c))) (%flv-components f))) (setq acc (cons (cons n nil) acc)))
              ((memq name (%flv-included f)) (setq acc (cons (cons n t) acc))))))
    (sort acc (lambda (a b) (%ex-name< (car a) (car b))))))

(defun %class-subclass-names (name)
  (%ex-sort-names (mapcar #'%cls-name (%cls-subclasses (find-class name)))))

(defun %ex-flat-order (root child-fn)
  (let ((seen nil))
    (labels ((w (n) (unless (memq n seen) (setq seen (cons n seen)) (dolist (k (funcall child-fn n)) (w k)))))
      (w root))
    (reverse seen)))

(defun %ex-notes (kind node notes)
  "The lines of annotations for NODE (a flavor or class) that NOTES (a plist of :methods :instance-variables :slots
:initargs :initializations, each NIL, T or a substring) asks for."
  (let ((out nil))
    (flet ((want (k) (getf notes k)))
      (if (eq kind :flavor)
          (let ((f (%flavor-of-node node)))
            (when (and f (want :instance-variables))
              (let ((names (remove-if-not (lambda (v) (%ex-substring-p (want :instance-variables) v)) (mapcar #'car (%flv-ivars f)))))
                (when names (setq out (cons (format nil "instance variables: ~{~A~^ ~}" (mapcar #'%ex-string names)) out)))))
            (when (and f (want :initializations))
              (let ((names (remove-if-not (lambda (k) (%ex-substring-p (want :initializations) k))
                                          (append (mapcar #'%keyword-of (%flv-inittable f)) (%flv-init-keywords f)))))
                (when names (setq out (cons (format nil "init keywords: ~{~A~^ ~}" (mapcar #'%ex-string names)) out)))))
            (when (and f (want :methods))
              (let ((ms (remove-if-not (lambda (x) (%ex-substring-p (want :methods) (exm-operation x))) (%flavor-own-methods node))))
                (when ms
                  (setq out (cons (format nil "methods: ~{~A~^, ~}"
                                          (mapcar (lambda (x) (format nil "~A~@[ ~A~]" (%ex-string (exm-operation x))
                                                                      (and (exm-qualifiers x) (%ex-string (car (exm-qualifiers x))))))
                                                  ms))
                                  out)))))
            (when (want :slots) nil))
          (let ((c (find-class node)))
            (when (eq c (find-class 't)) (return-from %ex-notes nil))
            (when (want :slots)
              (let ((names (remove-if-not (lambda (n) (%ex-substring-p (want :slots) n)) (mapcar #'slotd-name (%cls-direct-slots c)))))
                (when names (setq out (cons (format nil "slots: ~{~A~^ ~}" (mapcar #'%ex-string names)) out)))))
            (when (want :initargs)
              (let ((names nil))
                (dolist (s (%cls-direct-slots c))
                  (dolist (i (slotd-initargs s)) (when (%ex-substring-p (want :initargs) i) (setq names (append names (list i))))))
                (when names (setq out (cons (format nil "initargs: ~{~A~^ ~}" (mapcar #'%ex-string names)) out)))))
            (when (want :methods)
              (let ((names nil))
                (dolist (x (%class-methods c :direct t))
                  (when (and (%ex-substring-p (want :methods) (exm-operation x)) (eq (exm-owner x) node))
                    (setq names (append names (list (format nil "~A~@[ ~{~A~^ ~}~]" (%ex-string (exm-operation x)) (mapcar #'%ex-string (exm-qualifiers x))))))))
                (when names (setq out (cons (format nil "methods: ~{~A~^, ~}" names) out)))))))
      (reverse out))))

(defun %flavor-of-node (node) (%ex-flavor-of node))

(defun %ex-print-tree (out kind root child-fn &key tag-fn duplicates levels notes)
  "Print the tree below ROOT indented two columns a level.  A node already printed shows as [name] ^ when DUPLICATES,
and is left out otherwise; LEVELS limits the depth (... marks what is cut off)."
  (let ((seen nil))
    (labels ((walk (node depth tag)
               (let ((dup (memq node seen)))
                 (%ex-indent out (* 2 depth))
                 (if dup
                     (progn (write-string "[" out) (%ex-class-ref out node) (write-string "] ^" out))
                     (%ex-class-ref out node))
                 (when tag (%ex-style (out :dim) (write-string tag out)))
                 (terpri out)
                 (unless dup
                   (setq seen (cons node seen))
                   (dolist (line (%ex-notes kind node notes))
                     (%ex-indent out (+ 2 (* 2 depth)))
                     (%ex-style (out :dim) (write-string line out))
                     (terpri out))
                   (let ((kids (funcall child-fn node)))
                     (if (and levels (>= depth levels))
                         (when kids (%ex-indent out (* 2 (+ depth 1))) (write-string "..." out) (terpri out))
                         (dolist (k kids)
                           (when (or duplicates (not (memq k seen)))
                             (walk k (+ depth 1) (and tag-fn (funcall tag-fn node k)))))))))))
      (walk root 0 nil))))

(defun %ex-flat (out names match)
  (dolist (n names)
    (when (%ex-substring-p match n) (%ex-class-ref out n) (terpri out))))

;;; ---- the examiner commands' functions --------------------------------------------------------------------------------

(defun examine-components (name &key brief duplicates match (stream *standard-output*) notes)
  "Show what NAME is made of.  For a flavor, its components in the Flavors order as an outline (a flavor that is a
component of several shows once, where it sits in the ordering; with DUPLICATES the other occurrences show as [name] ^;
flavors included with :INCLUDED-FLAVORS are marked).  For a CLOS class, its superclasses; the class precedence list is
listed last.  BRIEF: just the names in order.  MATCH: only names containing the substring.  NOTES: a plist (:methods
:instance-variables :initializations :slots :initargs, each T or a substring) of what to show beside each name."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (cond
      ((eq kind :flavor)
       (if (or brief match)
           (%ex-flat stream (%flavor-lin sym) match)
           (%ex-print-tree stream :flavor sym (%flavor-children sym) :tag-fn #'%flavor-included-tag
                           :duplicates duplicates :notes notes)))
      (t
       (let ((children (lambda (n) (mapcar #'%cls-name (%cls-supers (find-class n))))))
         (cond ((or brief match) (%ex-flat stream (mapcar #'%cls-name (%cls-cpl class)) match))
               (t (%ex-print-tree stream :class sym children :duplicates duplicates :notes notes)
                  (terpri stream)
                  (%ex-style (stream :dim)
                    (format stream "Class precedence list: ~{~A~^ ~}~%" (mapcar (lambda (c) (%ex-string (%cls-name c))) (%cls-cpl class)))))))))
    (values)))

(defun examine-dependents (name &key brief duplicates levels match (stream *standard-output*) notes)
  "Show what depends on NAME: for a flavor, the flavors that have it as a component (or include it), and theirs in turn,
as an outline; for a class, its subclasses.  This answers \"what is affected if I change it?\"  LEVELS limits the depth;
BRIEF, DUPLICATES, MATCH and NOTES are as for EXAMINE-COMPONENTS."
  (multiple-value-bind (kind sym) (%ex-need name)
    (let* ((children (if (eq kind :flavor)
                         (lambda (n) (mapcar #'car (%flavor-dependents n)))
                         #'%class-subclass-names))
           (tag (if (eq kind :flavor)
                    (lambda (parent child) (and (cdr (assoc child (%flavor-dependents parent))) "  (included)"))
                    nil)))
      (if (or brief match)
          (%ex-flat stream (%ex-flat-order sym children) match)
          (%ex-print-tree stream kind sym children :tag-fn tag :duplicates duplicates :levels levels :notes notes))))
  (values))

(defun examine-instance-variables (name &key detailed locally match sort (stream *standard-output*))
  "Show the state instances of NAME keep: a flavor's instance variables or a class's slots.  DETAILED shows the attributes
(a flavor variable's gettable/settable/initable flags and default; a slot's allocation, accessors, initargs, initform and
type).  LOCALLY: only those NAME itself defines.  SORT is :ALPHABETICAL (the default) or :FLAVOR / :CLASS, which puts
each beside the flavor or class that provides it."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (if (eq kind :flavor)
        (let ((infos (remove-if-not (lambda (i) (and (%ex-substring-p match (car i)) (or (not locally) (eq (cadr i) sym))))
                                    (%flavor-ivar-info sym))))
          (setq infos (if (member sort '(:flavor :class))
                          (sort (copy-list infos) (lambda (a b) (let ((pa (position (cadr a) (%flavor-lin sym))) (pb (position (cadr b) (%flavor-lin sym))))
                                                                  (or (< pa pb) (and (= pa pb) (%ex-name< (car a) (car b)))))))
                          (sort (copy-list infos) (lambda (a b) (%ex-name< (car a) (car b))))))
          (dolist (i infos)
            (write-string "  " stream) (%ex-style (stream :bold) (write-string (%ex-string (car i)) stream))
            (when (or detailed (member sort '(:flavor :class)))
              (%ex-style (stream :dim)
                (when (member sort '(:flavor :class)) (format stream "  ~A" (%ex-string (cadr i))))
                (when detailed
                  (format stream "  ~{~A~^ ~}"
                          (append (and (nth 2 i) '("gettable")) (and (nth 3 i) '("settable")) (and (nth 4 i) '("initable"))
                                  (and (nth 7 i) '("special"))))
                  (cond ((nth 5 i) (format stream "  default ~A" (%ex-string (nth 5 i))))
                        ((nth 6 i) (format stream "  has a default"))))))
            (terpri stream))
          (when (null infos) (format stream "  none~%")))
        (let ((slots (remove-if-not (lambda (s) (and (%ex-substring-p match (slotd-name s))
                                                     (or (not locally) (find s (%cls-direct-slots class)))))
                                    (%cls-slots class))))
          (setq slots (if (member sort '(:flavor :class))
                          (sort (copy-list slots) (lambda (a b) (let ((pa (position (%class-slot-provider class a) (mapcar #'%cls-name (%cls-cpl class))))
                                                                      (pb (position (%class-slot-provider class b) (mapcar #'%cls-name (%cls-cpl class)))))
                                                                  (or (< pa pb) (and (= pa pb) (%ex-name< (slotd-name a) (slotd-name b)))))))
                          (sort (copy-list slots) (lambda (a b) (%ex-name< (slotd-name a) (slotd-name b))))))
          (dolist (s slots)
            (write-string "  " stream) (%ex-style (stream :bold) (write-string (%ex-string (slotd-name s)) stream))
            (when (member sort '(:flavor :class))
              (write-string "  " stream) (%ex-class-ref stream (%class-slot-provider class s)))
            (when detailed
              (%ex-style (stream :dim)
                (format stream "~%      allocation ~(~A~)" (slotd-allocation s))
                (when (slotd-readers s) (format stream "; readers ~{~A~^ ~}" (mapcar #'%ex-string (slotd-readers s))))
                (when (slotd-writers s) (format stream "; writers ~{~A~^ ~}" (mapcar #'%ex-string (slotd-writers s))))
                (when (slotd-initargs s) (format stream "; initargs ~{~A~^ ~}" (mapcar #'%ex-string (slotd-initargs s))))
                (cond ((slotd-has-form s) (format stream "; initform ~A" (%ex-string (slotd-form s))))
                      ((slotd-initfn s) (format stream "; has an initform")))
                (unless (eq (slotd-type s) t) (format stream "; type ~A" (%ex-string (slotd-type s))))))
            (terpri stream))
          (when (null slots) (format stream "  none~%")))))
  (values))

(defun %class-initarg-info (class)
  "A list of (initarg slot-name provider-class form-or-nil has-default method-class) for CLASS: the initargs of its slots,
and those the &KEY lists of applicable INITIALIZE-INSTANCE, SHARED-INITIALIZE and MAKE-INSTANCE methods accept."
  (let ((acc nil) (cpl (%cls-cpl class)))
    (dolist (s (%cls-slots class))
      (dolist (i (slotd-initargs s))
        (unless (assoc i acc)
          (setq acc (cons (list i (slotd-name s) (%class-slot-provider class s) (and (slotd-has-form s) (slotd-form s))
                                (and (slotd-initfn s) t) nil)
                          acc)))))
    (dolist (gname '(initialize-instance shared-initialize))
      (let ((gf (%find-gf gname)))
        (when gf
          (dolist (m (gf-methods gf))
            (let ((s (car (method-specializers m))))
              (when (and s (not (consp s)) (memq s cpl) (not (eq s (find-class 't))) (not (eq s (find-class 'standard-object))))
                (let ((ll (method-lambda-list m)) (in-key nil))
                  (dolist (p ll)
                    (cond ((eq p '&key) (setq in-key t))
                          ((member p '(&aux &allow-other-keys)) (setq in-key nil))
                          (in-key (let* ((v (if (consp p) (car p) p)) (kw (if (consp v) (car v) (%keyword-of v))))
                                    (unless (assoc kw acc)
                                      (setq acc (cons (list kw nil nil nil nil (%cls-name s)) acc))))))))))))))
    (nreverse acc)))

(defun examine-initializations (name &key detailed locally match sort (stream *standard-output*))
  "Show how to make an instance of NAME: the init keywords MAKE-INSTANCE accepts and their default values.  For a flavor,
the keywords of its initable instance variables, its :INIT-KEYWORDS, its :DEFAULT-INIT-PLIST and required keywords; for a
class, the initargs of its slots and the keywords its INITIALIZE-INSTANCE and SHARED-INITIALIZE methods take.  DETAILED
adds the internal view: instance variables that cannot be initialized by keyword, and the initialization methods.
LOCALLY: only what NAME itself defines.  MATCH: only keywords containing the substring.  SORT :FLAVOR/:CLASS groups by
provider."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (let ((sort-by-provider (member sort '(:flavor :class))))
      (if (eq kind :flavor)
          (let* ((lin (%flavor-lin sym)) (infos (%flavor-ivar-info sym)) (defaults (%flavor-default-init-forms sym locally))
                 (initable (remove-if-not (lambda (i) (and (nth 4 i) (%ex-substring-p match (%keyword-of (car i)))
                                                           (or (not locally) (eq (cadr i) sym))))
                                          infos))
                 (extra nil) (required nil))
            (dolist (n (if locally (list sym) lin))
              (let ((f (%find-flavor n)))
                (dolist (k (%flv-init-keywords f)) (unless (or (assoc k extra) (not (%ex-substring-p match k))) (setq extra (cons (cons k n) extra))))
                (dolist (k (%flv-required-keywords f)) (unless (assoc k required) (setq required (cons (cons k n) required))))))
            (setq extra (reverse extra) required (reverse required))
            (when sort-by-provider
              (setq initable (sort (copy-list initable) (lambda (a b) (< (position (cadr a) lin) (position (cadr b) lin))))))
            (unless sort-by-provider (setq initable (sort (copy-list initable) (lambda (a b) (%ex-name< (car a) (car b)))))
                    (setq extra (sort (copy-list extra) (lambda (a b) (%ex-name< (car a) (car b))))))
            (format stream "Instances of ~A are made by (make-instance '~A ...) or (instantiate-flavor '~A plist).~%"
                    (%ex-string sym) (%ex-string sym) (%ex-string sym))
            (when (%flv-abstract (%find-flavor sym)) (format stream "It is an abstract flavor: it cannot be instantiated.~%"))
            (%ex-title stream "Init keywords that initialize instance variables:")
            (dolist (i initable)
              (format stream "  ")
              (%ex-style (stream :bold) (write-string (%ex-string (%keyword-of (car i))) stream))
              (format stream "  ~A" (%ex-string (car i)))
              (let ((d (assoc (%keyword-of (car i)) defaults)))
                (cond ((and d (not (eq (cdr d) :unknown))) (format stream ", default init plist value is ~A" (%ex-string (cdr d))))
                      (d (format stream ", has a default init plist value"))
                      ((nth 5 i) (format stream ", default is ~A" (%ex-string (nth 5 i))))
                      ((nth 6 i) (format stream ", has a default"))))
              (when sort-by-provider (%ex-style (stream :dim) (format stream "  [~A]" (%ex-string (cadr i)))))
              (terpri stream))
            (when (null initable) (format stream "  none~%"))
            (when (or extra required)
              (%ex-title stream "Other init keywords:")
              (dolist (e extra)
                (format stream "  ~A" (%ex-string (car e)))
                (let ((d (assoc (car e) defaults)))
                  (when d (if (eq (cdr d) :unknown) (format stream ", has a default") (format stream ", default is ~A" (%ex-string (cdr d))))))
                (when sort-by-provider (%ex-style (stream :dim) (format stream "  [~A]" (%ex-string (cdr e)))))
                (terpri stream))
              (dolist (r required)
                (unless (assoc (car r) extra) (format stream "  ~A  (required)~%" (%ex-string (car r))))))
            (let ((plain (remove-if (lambda (d) (or (find (car d) initable :key (lambda (i) (%keyword-of (car i))))
                                                    (assoc (car d) extra)))
                                    (remove-if-not (lambda (d) (%ex-substring-p match (car d))) defaults))))
              (when plain
                (%ex-title stream "Default init plist:")
                (dolist (d plain)
                  (format stream "  ~A  ~A~%" (%ex-string (car d)) (if (eq (cdr d) :unknown) "(a default)" (%ex-string (cdr d)))))))
            (when detailed
              (let ((others (remove-if (lambda (i) (or (nth 4 i) (and locally (not (eq (cadr i) sym))))) infos)))
                (when others
                  (%ex-title stream "Instance variables not initable by keyword:")
                  (dolist (i others)
                    (format stream "  ~A" (%ex-string (car i)))
                    (cond ((nth 5 i) (format stream ", initialized to ~A" (%ex-string (nth 5 i))))
                          ((nth 6 i) (format stream ", has a default")))
                    (terpri stream))))
              (let ((methods (remove-if-not (lambda (x) (eq (exm-operation x) :init))
                                            (apply #'append (mapcar #'%flavor-own-methods (if locally (list sym) lin))))))
                (%ex-title stream "Initialization methods (:init):")
                (dolist (x methods)
                  (format stream "  ")
                  (%ex-method-ref stream x (format nil ":init~@[ ~A~] method: ~A" (and (exm-qualifiers x) (%ex-string (car (exm-qualifiers x))))
                                                 (%ex-string (exm-owner x))))
                  (terpri stream))
                (when (null methods) (format stream "  none~%")))))
          (let* ((infos (%class-initarg-info class))
                 (infos (remove-if-not (lambda (i) (%ex-substring-p match (car i))) infos))
                 (infos (if locally
                            (remove-if-not (lambda (i) (or (eq (nth 2 i) sym) (eq (nth 5 i) sym))) infos)
                            infos))
                 (infos (if sort-by-provider
                            (sort (copy-list infos) (lambda (a b)
                                                      (let ((pa (position (or (nth 2 a) (nth 5 a)) (mapcar #'%cls-name (%cls-cpl class))))
                                                            (pb (position (or (nth 2 b) (nth 5 b)) (mapcar #'%cls-name (%cls-cpl class)))))
                                                        (or (< (or pa 0) (or pb 0)) (and (eql pa pb) (%ex-name< (car a) (car b)))))))
                            (sort (copy-list infos) (lambda (a b) (%ex-name< (car a) (car b)))))))
            (format stream "Instances of ~A are made by (make-instance '~A ...).~%" (%ex-string sym) (%ex-string sym))
            (%ex-title stream "Initialization arguments:")
            (dolist (i infos)
              (format stream "  ")
              (%ex-style (stream :bold) (write-string (%ex-string (car i)) stream))
              (cond ((nth 1 i)
                     (format stream "  slot ~A" (%ex-string (nth 1 i)))
                     (cond ((nth 3 i) (format stream ", initform ~A" (%ex-string (nth 3 i))))
                           ((nth 4 i) (format stream ", has an initform"))))
                    (t (format stream "  keyword of a method on ~A" (%ex-string (nth 5 i)))))
              (when sort-by-provider
                (%ex-style (stream :dim) (format stream "  [~A]" (%ex-string (or (nth 2 i) (nth 5 i))))))
              (terpri stream))
            (when (null infos) (format stream "  none~%"))
            (let ((defaults (class-default-initargs class)))
              (when (and defaults (not locally))
                (%ex-title stream "Default initargs (their values are computed when an instance is made):")
                (dolist (d defaults) (format stream "  ~A~%" (%ex-string (car d))))))
            (when detailed
              (let ((methods (remove-if-not (lambda (x) (member (exm-operation x) '(initialize-instance shared-initialize make-instance allocate-instance)))
                                            (%class-methods class :direct locally))))
                (%ex-title stream "Initialization methods:")
                (dolist (x methods)
                  (format stream "  ~A " (%ex-string (exm-operation x)))
                  (%ex-method-ref stream x)
                  (terpri stream))
                (when (null methods) (format stream "  none~%"))))))))
  (values))

(defun %ex-print-methods-by-operation (out table)
  (dolist (cell table)
    (write-string "  " out)
    (%ex-operation-ref out (car cell))
    (format out " method~P: " (length (cdr cell)))
    (let ((first t))
      (dolist (x (cdr cell))
        (unless first (write-string ", " out))
        (setq first nil)
        (%ex-method-ref out x (if (eq (exm-kind x) :flavor)
                                  (examined-method-label x)
                                  (let ((l (examined-method-label x))) l)))))
    (terpri out)))

(defun examine-methods (name &key locally match sort (stream *standard-output*) direct stop-at)
  "Show the methods NAME has.  For a flavor: its flavor methods, one line per message naming the flavor that provides each
method (and its type if it is not primary), then the CLOS methods applicable to its class; LOCALLY: only the flavor's
own.  For a class: the methods of the generic functions applicable to its instances; DIRECT: only those specialized on
the class itself; STOP-AT: look no higher than that superclass.  MATCH: only operations containing the substring.  SORT
:CLASS (or :FLAVOR) orders by class instead of by operation."
  (declare (ignorable sort))
  (multiple-value-bind (kind sym class) (%ex-need name)
    (when (eq kind :flavor)
      (let ((table (remove-if-not (lambda (cell) (%ex-substring-p match (car cell))) (%flavor-method-table sym locally))))
        (setq table (sort (copy-list table) (lambda (a b) (%ex-name< (car a) (car b)))))
        (%ex-title stream "Flavor methods (messages):")
        (%ex-print-methods-by-operation stream table)
        (when (null table) (format stream "  none~%"))))
    (let ((ms (remove-if-not (lambda (x) (%ex-substring-p match (exm-operation x)))
                             (%class-methods class :direct (or direct locally)
                                             :stop-at (and stop-at (if (classp stop-at) stop-at (find-class stop-at)))))))
      (when (eq kind :flavor) (terpri stream))
      (%ex-title stream (if (eq kind :flavor) "CLOS methods applicable to its class:" "Methods:"))
      (if (eq sort :class)
          (dolist (c (%cls-cpl class))
            (let ((here (remove-if-not (lambda (x) (eq (exm-owner x) (%cls-name c))) ms)))
              (when here
                (format stream "  ") (%ex-class-ref stream (%cls-name c)) (terpri stream)
                (dolist (x here)
                  (format stream "    ") (%ex-operation-ref stream (exm-operation x)) (write-string " " stream)
                  (%ex-method-ref stream x) (terpri stream)))))
          (let ((last nil))
            (dolist (x ms)
              (unless (equal (exm-operation x) last)
                (when last (terpri stream))
                (format stream "  ") (%ex-operation-ref stream (exm-operation x)) (terpri stream)
                (setq last (exm-operation x)))
              (format stream "    ") (%ex-method-ref stream x)
              (%ex-style (stream :dim) (format stream "  [~A]" (%ex-string (exm-owner x))))
              (terpri stream))))
      (when (null ms) (format stream "  none~%"))))
  (values))

(defun %gf-lambda-list-string (gf class)
  "GF's lambda list with <!> after each required parameter some method specializes on CLASS or a superclass of it."
  (let* ((ll (gf-lambda-list gf)) (cpl (%cls-cpl class)) (i 0) (acc nil) (req t))
    (dolist (p ll)
      (when (member p '(&optional &rest &key &aux &body &allow-other-keys)) (setq req nil))
      (let ((mark (and req
                       (some (lambda (m) (let ((s (nth i (method-specializers m))))
                                           (and s (not (consp s)) (not (eq s (find-class 't))) (memq s cpl))))
                             (gf-methods gf)))))
        (setq acc (cons (format nil "~A~A" (%ex-string p) (if mark " <!>" "")) acc)))
      (when req (setq i (+ i 1))))
    (format nil "(~{~A~^ ~})" (reverse acc))))

(defun examine-operations (name &key detailed match (stream *standard-output*))
  "Show what instances of NAME can be asked to do.  For a flavor: the messages it handles (and the generic functions
applicable to its class); for a class: the generic functions applicable to it.  DETAILED shows each generic
function's arguments, marking with <!> the parameters that can be specialized for this class.  MATCH: only names
containing the substring."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (declare (ignorable sym))
    (when (eq kind :flavor)
      (%ex-title stream "Messages:")
      (dolist (op (%ex-sort-names (%flavor-operations (%find-flavor sym))))
        (when (%ex-substring-p match op) (format stream "  ") (%ex-operation-ref stream op) (terpri stream)))
      (terpri stream)
      (%ex-title stream "Generic functions:"))
    (let ((names nil))
      (dolist (x (%class-methods class))
        (let ((gf (method-gf (exm-object x))))
          (when (and (%ex-substring-p match (exm-operation x)) (not (memq gf names))) (setq names (cons gf names)))))
      (dolist (gf (sort (copy-list names) (lambda (a b) (%ex-name< (gf-name a) (gf-name b)))))
        (format stream "  ")
        (%ex-operation-ref stream (gf-name gf))
        (when detailed (format stream " ~A" (%gf-lambda-list-string gf class)))
        (terpri stream))
      (when (null names) (format stream "  none~%"))))
  (values))

;;; ---- the handler: what runs when an operation is performed ---------------------------------------------------------

(defun %role-label (role x)
  (case role
    (:primary "primary")
    (:guard (format nil "~(~A~)" (car (exm-qualifiers x))))
    (:typed (format nil "~(~A~)" (or (car (exm-qualifiers x)) "primary")))
    (t (format nil "~(~A~)" role))))

(defun %method-call-text (x)
  (if (eq (exm-kind x) :flavor)
      (format nil "(flavor:method ~A~@[ ~A~] ~A)" (%ex-string (exm-operation x))
              (and (exm-qualifiers x) (%ex-string (car (exm-qualifiers x)))) (%ex-string (exm-owner x)))
      (format nil "(method ~A~{ ~A~} ~A)" (%ex-string (exm-operation x)) (mapcar #'%ex-string (exm-qualifiers x))
              (mapcar #'%ex-string (exm-specializers x)))))

(defun %tmpl-flat (f)
  (if (stringp f) f (format nil "(~A~{ ~A~})" (car f) (mapcar #'%tmpl-flat (cdr f)))))

(defun %tmpl-write (f col out)
  "Write the template tree F (a string, or a list (head . arguments)) at column COL, breaking lines that are too long."
  (let ((flat (%tmpl-flat f)))
    (if (or (stringp f) (< (+ col (length flat)) 76))
        (write-string flat out)
        (progn (format out "(~A" (car f))
               (dolist (a (cdr f))
                 (terpri out) (%ex-indent out (+ col 2)) (%tmpl-write a (+ col 2) out))
               (write-string ")" out)))))

(defun %combination-template (fname msg entries style)
  "A template that resembles the combined method of flavor FNAME for MSG: a string of Lisp-looking code."
  (flet ((call (x) (format nil "(apply ~A self args)" (%method-call-text x)))
         (of-role (r) (mapcar #'cdr (remove-if-not (lambda (e) (eq (car e) r)) entries))))
    (let* ((core-ms (append (of-role :guard) (of-role :typed) (of-role :primary)))
           (daemon (member style '(:daemon :daemon-with-or :daemon-with-and :daemon-with-override :case)))
           (core (cond ((null core-ms) "nil")
                       (daemon
                        (let ((forms (append (mapcar #'call (of-role :guard)) (mapcar #'call (of-role :primary)))))
                          (if (cdr forms)
                              (cons (if (eq style :daemon-with-and) "and" "or") forms)
                              (car forms))))
                       (t (cons (case style (:progn "progn") (:or "or") (:and "and") (:append "append") (:nconc "nconc")
                                  (:list "list") (:max "max") (:min "min") (:+ "+") (:pass-on "pass-on")
                                  (:inverse-list "inverse-list") (t "progn"))
                                (mapcar #'call core-ms)))))
           (body (if (or (of-role :before) (of-role :after))
                     (append (list "progn") (mapcar #'call (of-role :before))
                             (list (append (list "multiple-value-prog1" core) (mapcar #'call (of-role :after)))))
                     core))
           (body (if (of-role :override)
                     (append (list "or") (mapcar #'call (of-role :override)) (list body))
                     body)))
      (dolist (r '(:around :whopper :inverse-around))
        (dolist (x (reverse (of-role r)))
          (setq body (list (%role-label r x) (%method-call-text x) (list "lambda (&rest more)" body)))))
      (with-output-to-string (out)
        (%tmpl-write (list (format nil "defun (flavor:combined ~A ~A) (self &rest args)" (%ex-string msg) (%ex-string fname)) body) 0 out)))))

(defun examine-handler (name operation &key code (stream *standard-output*))
  "Show how NAME handles OPERATION.  For a flavor and a message: whether the handler is a single method or a combined
method, the method combination type and the methods in the order they run; CODE (T or :DETAILED) also prints a template
resembling the combined method.  For a class and a generic function: the applicable methods in the order the method
combination runs them.  OPERATION is a symbol (a flavor message keyword or a generic function name)."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (let ((ops (%operation-candidates operation)) (done nil))
      (when (eq kind :flavor)
        (dolist (op ops)
          (when (and (not done) (keywordp op))
            (multiple-value-bind (entries style order) (%flavor-plan sym op)
              (declare (ignore order))
              (when entries
                (setq done t)
                (cond ((and (null (cdr entries)) (eq (caar entries) :primary))
                       (format stream "The handler for ~A of an instance of ~A is the method " (%ex-string op) (%ex-string sym))
                       (%ex-method-ref stream (cdar entries) (%method-call-text (cdar entries)))
                       (format stream ".~%The method-combination type is ~A.~%" (%ex-string style)))
                      (t
                       (format stream "The handler for ~A of an instance of ~A is a combined method, with method-combination type ~A.~%"
                               (%ex-string op) (%ex-string sym) (%ex-string style))
                       (format stream "The methods in the combined method, in order of execution, are:~%")
                       (dolist (e entries)
                         (format stream "  ~12A " (%role-label (car e) (cdr e)))
                         (%ex-method-ref stream (cdr e))
                         (terpri stream))))
                (when code
                  (terpri stream)
                  (write-string (%combination-template sym op entries style) stream)
                  (terpri stream)))))))
      (unless done
        (let ((gf (some (lambda (o) (and (not (keywordp o)) (%find-gf o) o)) ops)))
          (cond (gf
                 (multiple-value-bind (ms comb) (class-combined-methods gf class)
                   (if (null ms)
                       (format stream "~A has no methods applicable to instances of ~A.~%" (%ex-string gf) (%ex-string sym))
                       (progn
                         (format stream "The generic function ~A performs ~A on an instance of ~A with the ~A method combination.~%"
                                 (%ex-string gf) (%ex-string gf) (%ex-string sym) (if comb (%ex-string (car comb)) "standard"))
                         (format stream "The applicable methods, in order of execution, are:~%")
                         (dolist (x ms)
                           (format stream "  ~12A " (if (exm-qualifiers x) (format nil "~(~A~)" (car (exm-qualifiers x))) "primary"))
                           (%ex-method-ref stream x)
                           (terpri stream))))))
                (t (error "~A does not handle ~A: not a message of the flavor, nor a generic function"
                          (%ex-string sym) (%ex-string operation))))))))
  (values))

;;; ---- differences -----------------------------------------------------------------------------------------------------

(defun %plan-signature (entries)
  (mapcar (lambda (e) (list (car e) (exm-owner (cdr e)) (exm-qualifiers (cdr e)) (exm-specializers (cdr e)))) entries))

(defun %ex-print-plan (out entries)
  (let ((first t))
    (dolist (e entries)
      (unless first (write-string ", " out))
      (setq first nil)
      (%ex-method-ref out (cdr e) (format nil "~A ~A" (%ex-string (exm-owner (cdr e))) (%role-label (car e) (cdr e)))))))

(defun %signature-text (sig)
  (format nil "~{~A ~}~A" (mapcar #'%ex-string (car sig)) (%ex-string (cadr sig))))

(defun %class-method-signatures (class op)
  (mapcar (lambda (x) (list (exm-qualifiers x) (exm-specializers x)))
          (remove-if-not (lambda (x) (equal (exm-operation x) op)) (%class-methods class))))

(defun examine-differences (a b &key match (stream *standard-output*))
  "Show what two flavors (or two classes) have in common and where they differ: the common components, the components only
one has, and every operation the two handle differently (methods \"added\" or \"deleted\" going from A to B).  MATCH:
only operations containing the substring."
  (multiple-value-bind (ka na ca) (%ex-need a)
    (multiple-value-bind (kb nb cb) (%ex-need b)
      (let* ((la (if (eq ka :flavor) (%flavor-lin na) (mapcar #'%cls-name (%cls-cpl ca))))
             (lb (if (eq kb :flavor) (%flavor-lin nb) (mapcar #'%cls-name (%cls-cpl cb))))
             (common (remove-if-not (lambda (x) (memq x lb)) la)))
        (format stream "~A and ~A have common components:~%" (%ex-string na) (%ex-string nb))
        (dolist (c common) (format stream "  ") (%ex-class-ref stream c) (terpri stream))
        (when (null common) (format stream "  none~%"))
        (dolist (side (list (list na la lb) (list nb lb la)))
          (let ((only (remove-if (lambda (x) (memq x (caddr side))) (cadr side))))
            (when only
              (format stream "~%~A has other components:~%" (%ex-string (car side)))
              (dolist (c only) (format stream "  ") (%ex-class-ref stream c) (terpri stream)))))
        ;; slots / instance variables
        (let* ((va (if (eq ka :flavor) (%flavor-all-ivars na) (mapcar #'slotd-name (%cls-slots ca))))
               (vb (if (eq kb :flavor) (%flavor-all-ivars nb) (mapcar #'slotd-name (%cls-slots cb))))
               (oa (remove-if (lambda (x) (memq x vb)) va)) (ob (remove-if (lambda (x) (memq x va)) vb)))
          (when (or oa ob)
            (format stream "~%State that differs:~%")
            (when oa (format stream "  only in ~A: ~{~A~^ ~}~%" (%ex-string na) (mapcar #'%ex-string oa)))
            (when ob (format stream "  only in ~A: ~{~A~^ ~}~%" (%ex-string nb) (mapcar #'%ex-string ob)))))
        ;; operations
        (let ((ops nil) (same 0) (hidden 0))
          (flet ((add (op) (unless (member op ops :test #'equal) (setq ops (cons op ops)))))
            (when (eq ka :flavor) (dolist (op (%flavor-operations (%find-flavor na))) (add op)))
            (when (eq kb :flavor) (dolist (op (%flavor-operations (%find-flavor nb))) (add op)))
            (dolist (x (%class-methods ca)) (add (exm-operation x)))
            (dolist (x (%class-methods cb)) (add (exm-operation x))))
          (setq ops (sort ops #'%ex-name<))
          (dolist (op ops)
            (let* ((pa (if (and (eq ka :flavor) (keywordp op)) (%flavor-plan na op) nil))
                   (pb (if (and (eq kb :flavor) (keywordp op)) (%flavor-plan nb op) nil))
                   (ga (if (keywordp op) nil (%class-method-signatures ca op)))
                   (gb (if (keywordp op) nil (%class-method-signatures cb op)))
                   (differs (if (keywordp op)
                                (not (equal (%plan-signature pa) (%plan-signature pb)))
                                (not (equal ga gb)))))
              (cond ((not differs) (setq same (+ same 1)))
                    ((not (%ex-substring-p match op)) (setq hidden (+ hidden 1)))
                    ((keywordp op)
                     (format stream "~%Differences in handling of ") (%ex-operation-ref stream op) (terpri stream)
                     (cond ((null pa) (format stream "  ~A does not handle ~A~%  Methods of ~A: " (%ex-string na) (%ex-string op) (%ex-string nb))
                            (%ex-print-plan stream pb) (terpri stream))
                           ((null pb) (format stream "  ~A does not handle ~A~%  Methods of ~A: " (%ex-string nb) (%ex-string op) (%ex-string na))
                            (%ex-print-plan stream pa) (terpri stream))
                           (t (format stream "  from ~A to ~A:~%" (%ex-string na) (%ex-string nb))
                              (dolist (e pb)
                                (unless (member (car (%plan-signature (list e))) (%plan-signature pa) :test #'equal)
                                  (format stream "    ") (%ex-print-plan stream (list e)) (format stream "  [added]~%")))
                              (dolist (e pa)
                                (unless (member (car (%plan-signature (list e))) (%plan-signature pb) :test #'equal)
                                  (format stream "    ") (%ex-print-plan stream (list e)) (format stream "  [deleted]~%"))))))
                    (t
                     (format stream "~%Differences in methods of ") (%ex-operation-ref stream op) (terpri stream)
                     (dolist (s gb) (unless (member s ga :test #'equal) (format stream "    ~A  [added]~%" (%signature-text s))))
                     (dolist (s ga) (unless (member s gb :test #'equal) (format stream "    ~A  [deleted]~%" (%signature-text s))))))))
          (format stream "~%~D operation~:P handled identically" same)
          (when (> hidden 0) (format stream "; ~D differing operation~:P not shown (they do not contain ~S)" hidden match))
          (terpri stream)))))
  (values))

;;; ---- overviews -------------------------------------------------------------------------------------------------------

(defun examine-class (name &key (stream *standard-output*))
  "A summary of the flavor or class NAME: what it is made of, who depends on it, its state, how to make one and what it
does.  The other EXAMINE- functions give each part in full."
  (multiple-value-bind (kind sym class) (%ex-need name)
    (let ((doc (if (eq kind :flavor) (%flv-documentation (%find-flavor sym)) (%cls-documentation class))))
      (%ex-style (stream :bold) (format stream "~A " (if (eq kind :flavor) "Flavor" "Class")))
      (%ex-class-ref stream sym) (terpri stream)
      (when (and doc (stringp doc)) (format stream "  ~A~%" doc))
      (when (and (eq kind :flavor) (%flv-abstract (%find-flavor sym))) (format stream "  (an abstract flavor)~%"))
      (let ((parts (if (eq kind :flavor) (cdr (%flavor-lin sym)) (mapcar #'%cls-name (cdr (%cls-cpl class))))))
        (format stream "  ~A: " (if (eq kind :flavor) "Components" "Class precedence list"))
        (dolist (p parts) (%ex-class-ref stream p) (write-string " " stream))
        (terpri stream))
      (let ((deps (if (eq kind :flavor) (mapcar #'car (%flavor-dependents sym)) (%class-subclass-names sym))))
        (format stream "  ~A: " (if (eq kind :flavor) "Dependents" "Subclasses"))
        (dolist (p deps) (%ex-class-ref stream p) (write-string " " stream))
        (when (null deps) (write-string "none" stream))
        (terpri stream))
      (if (eq kind :flavor)
          (format stream "  Instance variables: ~{~A~^ ~}~%" (mapcar #'%ex-string (%flavor-all-ivars sym)))
          (format stream "  Slots: ~{~A~^ ~}~%" (mapcar (lambda (s) (%ex-string (slotd-name s))) (%cls-slots class))))
      (if (eq kind :flavor)
          (format stream "  Init keywords: ~{~A~^ ~}~%" (mapcar #'%ex-string (cdr (flavor-allowed-init-keywords sym))))
          (format stream "  Initargs: ~{~A~^ ~}~%" (mapcar (lambda (i) (%ex-string (car i))) (%class-initarg-info class))))
      (when (eq kind :flavor)
        (format stream "  Messages: ~D~%" (length (%flavor-operations (%find-flavor sym)))))
      (format stream "  Generic functions: ~D~%"
              (let ((n nil)) (dolist (x (%class-methods class)) (unless (memq (method-gf (exm-object x)) n) (setq n (cons (method-gf (exm-object x)) n)))) (length n)))
      (let ((locs (remove-if-not (lambda (l) (member (car l) '(:flavor :class))) (definition-locations sym))))
        (when locs (format stream "  Defined in: ~{~A~^, ~}~%" (remove-duplicates (mapcar (lambda (l) (path-filename-of (cadr l))) locs) :test #'string=))))))
  (values))

(defun path-filename-of (path)
  "The file name part of the pathname string PATH."
  (let ((p (position #\/ path :from-end t))) (if p (subseq path (+ p 1)) path)))

(defun examine-generic-function (gf &key (stream *standard-output*))
  "Show the generic function GF (a name): its lambda list, method combination and every method, each clickable."
  (let ((g (%as-gf gf)))
    (unless g (error "~S is not a generic function" gf))
    (%ex-style (stream :bold) (format stream "Generic function ~A " (%ex-string (gf-name g))))
    (format stream "~A~%" (%ex-string (gf-lambda-list g)))
    (when (gf-documentation g) (format stream "  ~A~%" (gf-documentation g)))
    (format stream "  Method combination: ~A~%" (if (gf-combination g) (%ex-string (car (gf-combination g))) "standard"))
    (format stream "  Methods:~%")
    (dolist (m (sort (copy-list (gf-methods g))
                     (lambda (a b) (string< (%ex-string (mapcar (lambda (s) (if (consp s) s (%cls-name s))) (method-specializers a)))
                                            (%ex-string (mapcar (lambda (s) (if (consp s) s (%cls-name s))) (method-specializers b)))))))
      (format stream "    ")
      (%ex-method-ref stream (%clos-exm m (let ((s (car (method-specializers m)))) (if (and s (not (consp s))) (%cls-name s) 't))))
      (terpri stream))
    (when (null (gf-methods g)) (format stream "    none~%")))
  (values))
