;;;; 40-metering.lisp -- the Metering Interface: where does a program spend its time?
;;;;
;;;;   (meter-form (my-program) :type :call-tree)       run the form and meter it; returns a METERING-RUN
;;;;   (show-metering-run run)                          its results as a table (or an outline of the call tree)
;;;;
;;;; Metering types, as in Genera's Metering Interface:
;;;;   :function-call              every call and return of the functions metered: calls, inclusive and exclusive time
;;;;   :call-tree                  the same, indexed by the whole calling sequence
;;;;   :statistical-function-call  the statistical profiler's samples, indexed by function (no call counts)
;;;;   :statistical-call-tree      the samples, indexed by calling sequence
;;;; (Page-fault and program-counter metering need a paging system and hardware counters that do not exist here.)
;;;;
;;;; What is metered: by default every function you defined (anything not from the system's own source files), or the
;;;; functions in :FUNCTIONS, or -- with :ONLY-WHEN-ENABLED -- only code inside WITH-METERING-ENABLED.  Deterministic metering
;;;; wraps each function with a timer for the length of the run and takes the wrappers off afterwards, so only calls that
;;;; go through the function's name are seen (a call the compiler open-coded is not).  Times are wall-clock microseconds.
;;;;
;;;; The display is a table whose columns are OUTPUT FIELDS (Calls, Inclusive Time, Exclusive Time), each with SUBFIELDS (Total,
;;;; %Run, /Run, Avg, %Root); fields can be added and deleted per run and the defaults changed per type.  Call-tree runs show
;;;; nodes marked down-arrow (all children shown), right-arrow (none), left-right arrow (some) or a dot (a leaf); nodes can be
;;;; opened, closed, hidden and hoisted to become the root.

(in-package :cl)


(defmacro with-style-if-pane ((stream style) &body body)
  `(if (typep ,stream 'pane-stream) (with-style (,stream ,style) ,@body) (progn ,@body)))

(defvar *metering-runs* nil "The metering runs, newest first.")
(defvar *current-metering-run* nil "The metering run whose results are being displayed.")
(defvar *metering-run-counter* 0)
(defvar *metering-change-hook* nil "A function of a metering run, called when its display should be updated.")

(define-presentation-type 'metering-run '(t))
(define-presentation-type 'metering-node '(t))
(define-presentation-type 'metering-field '(t))

;;; ---- data ---------------------------------------------------------------------------------------------------------

(defstruct (%mnode (:constructor %make-mnode (fn parent)) (:copier nil))
  fn parent (children nil) (calls 0) (incl 0) (excl 0)
  (vis :default)                      ; :default (those above 1% of the root), :all, :none or (:only child)
  (hidden nil) (id 0))

(defstruct (metering-run (:conc-name mr-) (:constructor %make-metering-run) (:copier nil))
  id type form description (date 0) what metered (runs 1) interval
  root table (total 0) (samples 0) (error nil) (values nil)
  fields (locked nil) (hoisted nil) (indent 0))

(defmethod print-object ((r metering-run) stream)
  (format stream "#<METERING-RUN ~D ~A>" (mr-id r) (%metering-type-name (mr-type r))))

(defparameter *metering-types*
  '((:function-call "Function Call" nil nil)
    (:call-tree "Call Tree" nil t)
    (:statistical-function-call "Statistical Function Call" t nil)
    (:statistical-call-tree "Statistical Call Tree" t t)))

(defun %metering-type-name (type) (or (cadr (assoc type *metering-types*)) (string-capitalize (symbol-name type))))
(defun %metering-statistical-p (type) (caddr (assoc type *metering-types*)))
(defun %metering-tree-p (type) (cadddr (assoc type *metering-types*)))

;;; ---- output fields ----------------------------------------------------------------------------------------------------

(defparameter *metering-field-info*
  '((:calls "Calls" "How many times each function was called (deterministic metering only)."
     ((:total "Total" "The number of calls.")))
    (:inclusive-time "Inclusive Time" "The time spent in a function including the time spent in the functions it called."
     ((:total "Total" "The inclusive time.")
      (:%run "%Run" "Inclusive time as a percentage of the whole run.")
      (:/run "/Run" "A bar showing inclusive time as a proportion of the whole run.")
      (:avg "Avg" "Inclusive time per call.")
      (:%root "%Root" "Inclusive time as a percentage of the node the display is hoisted to (the whole run if none).")))
    (:exclusive-time "Exclusive Time" "The time spent in a function itself, not counting the functions it called."
     ((:total "Total" "The exclusive time.")
      (:%run "%Run" "Exclusive time as a percentage of the whole run.")
      (:/run "/Run" "A bar showing exclusive time as a proportion of the whole run.")
      (:avg "Avg" "Exclusive time per call.")
      (:%root "%Root" "Exclusive time as a percentage of the node the display is hoisted to (the whole run if none).")))))

(defvar *metering-default-fields*
  (list (cons :function-call '((:calls :total) (:inclusive-time :total :%run) (:exclusive-time :total :%run :/run)))
        (cons :call-tree '((:calls :total) (:inclusive-time :total :%run) (:exclusive-time :total :%run :/run)))
        (cons :statistical-function-call '((:inclusive-time :total :%run) (:exclusive-time :total :%run :/run)))
        (cons :statistical-call-tree '((:inclusive-time :total :%run) (:exclusive-time :total :%run :/run))))
  "For each metering type, the output fields a new run displays: a list of (field subfield...).")

(defun %metering-field (key)
  (or (assoc key *metering-field-info*)
      (error "~S is not an output field: the fields are ~{~S~^, ~}" key (mapcar #'car *metering-field-info*))))

(defun %metering-subfield (field-key sub)
  (or (assoc sub (cadddr (%metering-field field-key)))
      (error "~S is not a subfield of ~S: the subfields are ~{~S~^, ~}" sub field-key (mapcar #'car (cadddr (%metering-field field-key))))))

(defun %metering-key (x) "A field designator (keyword, symbol or string) as a keyword."
  (if (keywordp x) x (intern (string-upcase (substitute #\- #\Space (princ-to-string x))) "KEYWORD")))

(defun %metering-changed (run) (when *metering-change-hook* (funcall *metering-change-hook* run)) run)

(defun metering-add-output-field (run field &optional subfields)
  "Add the output field FIELD (with SUBFIELDS, else its first) to the display of RUN."
  (let* ((k (%metering-key field)) (info (%metering-field k))
         (subs (or (mapcar #'%metering-key subfields) (list (caar (cadddr info))))))
    (dolist (s subs) (%metering-subfield k s))
    (let ((entry (assoc k (mr-fields run))))
      (if entry
          (dolist (s subs) (unless (member s (cdr entry)) (setf (cdr entry) (append (cdr entry) (list s)))))
          (setf (mr-fields run) (append (mr-fields run) (list (cons k subs))))))
    (%metering-changed run)))

(defun metering-delete-output-field (run field)
  "Remove the output field FIELD from the display of RUN."
  (let ((k (%metering-key field)))
    (%metering-field k)
    (setf (mr-fields run) (remove k (mr-fields run) :key #'car))
    (%metering-changed run)))

(defun metering-add-output-subfield (run field sub)
  "Add the subfield SUB to the output field FIELD of RUN (adding the field if it is not displayed)."
  (metering-add-output-field run field (list sub)))

(defun metering-delete-output-subfield (run field sub)
  "Remove the subfield SUB from the output field FIELD of RUN; a field with no subfields left goes away."
  (let* ((k (%metering-key field)) (s (%metering-key sub)) (entry (assoc k (mr-fields run))))
    (%metering-subfield k s)
    (when entry
      (setf (cdr entry) (remove s (cdr entry)))
      (unless (cdr entry) (setf (mr-fields run) (remove k (mr-fields run) :key #'car))))
    (%metering-changed run)))

(defun set-default-output-fields-for-type (run)
  "Make the fields RUN displays the defaults for future runs of its metering type."
  (setf (cdr (assoc (mr-type run) *metering-default-fields*)) (copy-tree (mr-fields run)))
  run)

(defun set-output-fields-of-run-from-defaults (run)
  "Give RUN the current default output fields for its metering type."
  (setf (mr-fields run) (copy-tree (cdr (assoc (mr-type run) *metering-default-fields*))))
  (%metering-changed run))

(defun lock-results-display (run) "Stop the display of RUN updating while fields are added or deleted." (setf (mr-locked run) t) run)
(defun unlock-results-display (run) "Let the display of RUN update again." (setf (mr-locked run) nil) (%metering-changed run))

(defun describe-output-field (field &optional sub (stream *standard-output*))
  "Describe the meaning of an output field, or of one of its subfields."
  (let* ((k (%metering-key field)) (info (%metering-field k)))
    (if sub
        (let ((s (%metering-subfield k (%metering-key sub))))
          (format stream "~&~A / ~A: ~A~%" (cadr info) (cadr s) (caddr s)))
        (progn (format stream "~&~A: ~A~%  Subfields:" (cadr info) (caddr info))
               (dolist (s (cadddr info)) (format stream "~%    ~6A ~A" (cadr s) (caddr s)))
               (terpri stream)))
    (values)))

;;; ---- metering: the call tree --------------------------------------------------------------------------------------

(defstruct (%mstate (:constructor %make-mstate (root only-enabled)) (:copier nil))
  root (current nil) only-enabled (enabled 0))

(defvar *meter-active* nil "The state of the metering run in progress in this process, or NIL.")

(defun %mnode-child (parent fn)
  (or (dolist (c (%mnode-children parent) nil) (when (eq (%mnode-fn c) fn) (return c)))
      (let ((n (%make-mnode fn parent))) (setf (%mnode-children parent) (cons n (%mnode-children parent))) n)))

(defun %meter-wrapper (name orig)
  (lambda (&rest args)
    (let ((st *meter-active*))
      (if (or (null st) (and (%mstate-only-enabled st) (zerop (%mstate-enabled st))))
          (apply orig args)
          (let* ((parent (%mstate-current st)) (node (%mnode-child parent name)) (t0 (get-internal-real-time)))
            (setf (%mstate-current st) node)
            (setf (%mnode-calls node) (+ 1 (%mnode-calls node)))
            (unwind-protect (apply orig args)
              (setf (%mstate-current st) parent)
              (setf (%mnode-incl node) (+ (%mnode-incl node) (- (get-internal-real-time) t0)))))))))

(defun %meter-install (names)
  (dolist (n names)
    (when (and (symbolp n) (fboundp n) (not (macro-function n)) (not (get n '%metered-original))
               (not (ignore-errors (typep (symbol-function n) 'generic-function))))
      (let ((orig (symbol-function n)))
        (%put n '%metered-original orig)
        (%set-symbol-function n (%meter-wrapper n orig))))))

(defun %meter-uninstall (names)
  (dolist (n names)
    (let ((orig (and (symbolp n) (get n '%metered-original))))
      (when orig (%set-symbol-function n orig) (%put n '%metered-original nil)))))

(defvar *system-functions* nil
  "A table of the symbols that had function definitions when the system image was built (see NG-FINALIZE-IMAGE), or NIL.")

(defun %snapshot-system-functions ()
  (let ((tab (make-hash-table :test 'eq)))
    (do-all-symbols (s) (when (and (fboundp s) (not (keywordp s))) (setf (gethash s tab) t)))
    (setq *system-functions* tab)))

(defun %user-function-p (s)
  "True if S names a function that is not part of the system: one defined since the image was built (at the Listener or from
a file).  Without the snapshot (an image built before it existed), only functions with a source file outside lisp/ count."
  (and (fboundp s) (not (macro-function s)) (not (special-operator-p s))
       (not (char= (char (symbol-name s) 0) #\%))
       (not (get s '%metered-original))
       (not (ignore-errors (typep (symbol-function s) 'generic-function)))
       (if *system-functions*
           (not (gethash s *system-functions*))
           (let ((locs (definition-locations s)))
             (and locs (notany (lambda (l) (and (stringp (cadr l)) (%starts-with (cadr l) "lisp/"))) locs))))))

(defun %user-function-names ()
  (let ((r nil))
    (do-all-symbols (s)
      (when (and (not (keywordp s)) (%user-function-p s)) (pushnew s r)))
    r))

(defun %metering-names (functions)
  (mapcar (lambda (f) (cond ((symbolp f) f) ((stringp f) (let ((*package* (or *package* (find-package "COMMON-LISP-USER")))) (intern (string-upcase f)))) (t f)))
          (if (listp functions) functions (list functions))))

(defun %call-with-metering-enabled (thunk)
  (let ((st *meter-active*))
    (if st
        (progn (setf (%mstate-enabled st) (+ 1 (%mstate-enabled st)))
               (unwind-protect (funcall thunk) (setf (%mstate-enabled st) (- (%mstate-enabled st) 1))))
        (funcall thunk))))

(defmacro with-metering-enabled (&body body)
  "Meter the code in BODY when a metering run uses :ONLY-WHEN-ENABLED (or the statistical types with it); otherwise just run it."
  `(%call-with-metering-enabled (lambda () ,@body)))

(defvar *meter-boundary-sink* nil)
(defun %meter-run-thunk (thunk)
  "The boundary the statistical sampler cuts stacks at.  The call must not be a tail call, or this frame would not exist."
  (multiple-value-prog1 (funcall thunk) (setq *meter-boundary-sink* nil)))

;;; ---- finishing a run: exclusive times, the function table, node numbers ---------------------------------------------

(defun %meter-finish-tree (run)
  (let ((table (make-hash-table :test 'eq)) (root (mr-root run)) (id 0) (calls-known (not (%metering-statistical-p (mr-type run)))))
    (labels ((entry (fn) (or (gethash fn table)
                             (setf (gethash fn table) (let ((n (%make-mnode fn nil))) (unless calls-known (setf (%mnode-calls n) nil)) n))))
             (walk (node active)
               (setf (%mnode-id node) (setq id (+ id 1)))
               (unless calls-known (setf (%mnode-calls node) nil))
               (setf (%mnode-children node) (reverse (%mnode-children node)))      ; first called first
               (let ((kids 0)) (dolist (c (%mnode-children node)) (setq kids (+ kids (%mnode-incl c))))
                 (setf (%mnode-excl node) (max 0 (- (%mnode-incl node) kids))))
               (unless (eq node root)
                 (let ((e (entry (%mnode-fn node))))
                   (when calls-known (setf (%mnode-calls e) (+ (%mnode-calls e) (%mnode-calls node))))
                   (setf (%mnode-excl e) (+ (%mnode-excl e) (%mnode-excl node)))
                   (unless (memq (%mnode-fn node) active) (setf (%mnode-incl e) (+ (%mnode-incl e) (%mnode-incl node))))))
               (dolist (c (%mnode-children node)) (walk c (if (eq node root) active (cons (%mnode-fn node) active))))))
      (walk root nil))
    (setf (mr-table run) table)
    run))

(defun %meter-deterministic (run thunk names only-enabled)
  (let* ((root (%make-mnode '%run nil)) (st (%%make-state root only-enabled)))
    (setf (mr-root run) root)
    (%meter-install names)
    (let ((t0 (get-internal-real-time)))
      (unwind-protect
           (let ((*meter-active* st))
             (handler-case (setf (mr-values run) (multiple-value-list (%meter-run-thunk thunk)))
               (error (e) (setf (mr-error run) e))))
        (%meter-uninstall names)
        (setf (mr-total run) (- (get-internal-real-time) t0) (%mnode-incl root) (mr-total run))))))

(defun %%make-state (root only-enabled)
  (let ((st (%make-mstate root only-enabled))) (setf (%mstate-current st) root) st))

(defun %meter-statistical (run thunk only-enabled interval)
  (let* ((root (%make-mnode '%run nil)) (st (%%make-state root only-enabled)) (samples nil))
    (setf (mr-root run) root)
    (let ((t0 (get-internal-real-time)))
      (%profile-start interval)
      (unwind-protect
           (let ((*meter-active* st))
             (handler-case (setf (mr-values run) (multiple-value-list (%meter-run-thunk thunk)))
               (error (e) (setf (mr-error run) e))))
        (setq samples (%profile-stop))
        (setf (mr-total run) (- (get-internal-real-time) t0))))
    (let ((n 0))
      (dolist (stack samples)
        (let* ((boundary (position '%meter-run-thunk stack :from-end t))
               (inside (and boundary (subseq stack 0 boundary))))
          (when only-enabled
            (let ((p (position '%call-with-metering-enabled inside :from-end t)))
              (setq inside (and p (subseq inside 0 p)))))
          (when (and boundary (or inside (not only-enabled)))
            (setq n (+ n 1))
            (let ((node root))
              (setf (%mnode-incl node) (+ (%mnode-incl node) interval))
              (dolist (fn (reverse inside))
                (setq node (%mnode-child node (or fn '%anonymous)))
                (setf (%mnode-incl node) (+ (%mnode-incl node) interval)))))))
      (setf (mr-samples run) n)
      (setf (%mnode-calls root) nil))))

;;; ---- running -------------------------------------------------------------------------------------------------------------

(defun meter-thunk (thunk &key (type :function-call) functions only-when-enabled (runs 1) (interval 1000) form description)
  "Run THUNK, metering it, and return the METERING-RUN (and the values of THUNK as a second value).  TYPE is :FUNCTION-CALL,
:CALL-TREE, :STATISTICAL-FUNCTION-CALL or :STATISTICAL-CALL-TREE.  FUNCTIONS limits metering to those functions;
ONLY-WHEN-ENABLED to the dynamic extent of WITH-METERING-ENABLED; RUNS runs THUNK that many times and meters only the last;
INTERVAL is the statistical sampling interval in microseconds."
  (when (member type '(:page-fault :statistical-program-counter))
    (error "~A metering needs a paging system or program-counter hardware that this system does not have" (%metering-type-name type)))
  (unless (assoc type *metering-types*)
    (error "~S is not a metering type: the types are ~{~S~^, ~}" type (mapcar #'car *metering-types*)))
  (let ((statistical (%metering-statistical-p type))
        (run (%make-metering-run :id (setq *metering-run-counter* (+ 1 *metering-run-counter*)) :type type :form form
                                 :description (or description (and form (prin1-to-string form)) "a function")
                                 :date (get-universal-time) :runs (max 1 runs) :interval interval
                                 :what (cond (functions :within-functions) (only-when-enabled :only-when-enabled) (t :everything)))))
    (dotimes (i (- (max 1 runs) 1)) (funcall thunk))
    (if statistical
        (%meter-statistical run thunk only-when-enabled interval)
        (let ((names (if functions (%metering-names functions) (%user-function-names))))
          (setf (mr-metered run) (if functions names :everything))
          (%meter-deterministic run thunk names only-when-enabled)))
    (when functions (setf (mr-metered run) (%metering-names functions)))
    (setf (mr-fields run) (copy-tree (cdr (assoc type *metering-default-fields*))))
    (%meter-finish-tree run)
    (setq *metering-runs* (cons run *metering-runs*) *current-metering-run* run)
    (%metering-changed run)
    (values run (mr-values run))))

(defmacro meter-form (form &rest keys)
  "Evaluate FORM, metering it; see METER-THUNK for the keywords.  Returns the METERING-RUN and then the values of FORM."
  `(multiple-value-bind (run values) (meter-thunk (lambda () ,form) :form ',form ,@keys)
     (values-list (cons run values))))

(defun find-metering-run (designator)
  "The metering run numbered DESIGNATOR (a number, a string of digits, or a run); NIL or :CURRENT mean the current one."
  (cond ((metering-run-p designator) designator)
        ((or (null designator) (eq designator :current)) (or *current-metering-run* (error "There is no metering run yet")))
        (t (let ((n (if (integerp designator) designator (parse-integer (princ-to-string designator) :junk-allowed t))))
             (or (find n *metering-runs* :key #'mr-id) (error "There is no metering run ~A" designator))))))

(defun delete-metering-run (run)
  "Forget RUN."
  (let ((r (find-metering-run run)))
    (setq *metering-runs* (remove r *metering-runs*))
    (when (eq *current-metering-run* r) (setq *current-metering-run* (car *metering-runs*)))
    (%metering-changed r)
    r))

(defun repeat-metering-run (run)
  "Meter the form of RUN again with the same parameters; returns the new run."
  (let ((r (find-metering-run run)))
    (unless (mr-form r) (error "Metering run ~D was not made from a form, so it cannot be repeated" (mr-id r)))
    (meter-thunk (lambda () (eval (mr-form r))) :type (mr-type r) :form (mr-form r) :description (mr-description r)
                 :functions (and (eq (mr-what r) :within-functions) (mr-metered r))
                 :only-when-enabled (eq (mr-what r) :only-when-enabled) :runs (mr-runs r) :interval (mr-interval r))))

;;; ---- the call tree display state --------------------------------------------------------------------------------------

(defun %display-root (run) (or (mr-hoisted run) (mr-root run)))

(defun %mnode-visible-children (run node)
  (let ((kids (remove-if #'%mnode-hidden (%mnode-children node))) (vis (%mnode-vis node)) (root (%display-root run)))
    (cond ((eq vis :all) kids)
          ((eq vis :none) nil)
          ((and (consp vis) (eq (car vis) :only)) (remove-if-not (lambda (k) (eq k (cadr vis))) kids))
          (t (remove-if (lambda (k) (< (%mnode-incl k) (* 0.01 (max 1 (%mnode-incl root))))) kids)))))

(defun metering-display-nodes (run)
  "The nodes of a call-tree RUN the display shows, as a list of (node . depth) in order."
  (let ((root (%display-root run)) (out nil))
    (labels ((walk (node depth)
               (push (cons node depth) out)
               (dolist (c (%mnode-visible-children run node)) (walk c (+ depth 1)))))
      (if (eq root (mr-root run))
          (dolist (c (%mnode-visible-children run root)) (walk c 0))
          (walk root 0)))
    (nreverse out)))

(defun metering-node-marker (run node)
  "The call-tree marker of NODE: down arrow (all children shown), right arrow (none), left-right arrow (some), dot (a leaf)."
  (let ((all (remove-if #'%mnode-hidden (%mnode-children node))) (shown (%mnode-visible-children run node)))
    (utf8-from-codes (list (cond ((null (%mnode-children node)) #x2022)
                                 ((null shown) #x2192)
                                 ((= (length shown) (length all)) #x2193)
                                 (t #x2194))))))

(defun metering-show-node-children (run node)
  "Show all the children of NODE in the call-tree display of RUN."
  (setf (%mnode-vis node) :all)
  (dolist (c (%mnode-children node)) (setf (%mnode-hidden c) nil))
  (%metering-changed run))

(defun metering-show-all-node-descendants (run node)
  "Show all the descendants of NODE."
  (labels ((open (n) (setf (%mnode-vis n) :all (%mnode-hidden n) nil) (mapc #'open (%mnode-children n))))
    (open node))
  (%metering-changed run))

(defun metering-hide-node-children (run node)
  "Hide the children of NODE."
  (setf (%mnode-vis node) :none)
  (%metering-changed run))

(defun metering-hide-node (run node)
  "Hide NODE and all of its descendants."
  (setf (%mnode-hidden node) t)
  (%metering-changed run))

(defun metering-hide-all-but-path (run node)
  "Show only the path from the root to NODE."
  (let ((child node))
    (setf (%mnode-vis node) :none)
    (loop (let ((p (%mnode-parent child)))
            (unless p (return))
            (setf (%mnode-vis p) (list :only child) (%mnode-hidden child) nil)
            (setq child p))))
  (%metering-changed run))

(defun metering-hoist-node (run node)
  "Display the subtree of NODE as if NODE were the root."
  (setf (mr-hoisted run) (if (eq node (mr-root run)) nil node))
  (%metering-changed run))

(defun metering-dehoist (run)
  "After hoisting, go back up to the parent of the hoisted node (the whole tree when that is the root)."
  (let ((h (mr-hoisted run)))
    (when h (setf (mr-hoisted run) (if (eq (%mnode-parent h) (mr-root run)) nil (%mnode-parent h))))
    (%metering-changed run)))

(defun metering-set-indentation-depth (run depth)
  "Do not indent the first DEPTH levels of the call-tree display."
  (setf (mr-indent run) (max 0 depth))
  (%metering-changed run))

(defun metering-function-entries (run)
  "The per-function entries of RUN, busiest (by exclusive time) first."
  (let ((r nil))
    (maphash (lambda (k v) (declare (ignore k)) (push v r)) (mr-table run))
    (sort r (lambda (a b) (or (> (%mnode-excl a) (%mnode-excl b))
                              (and (= (%mnode-excl a) (%mnode-excl b)) (> (%mnode-incl a) (%mnode-incl b))))))))

;;; ---- display --------------------------------------------------------------------------------------------------------------

(defun %fmt-us (us)
  (cond ((null us) "-") ((< us 1000) (format nil "~D us" us))
        ((< us 1000000) (format nil "~,3F ms" (/ us 1000.0))) (t (format nil "~,3F s" (/ us 1000000.0)))))
(defun %fmt-pct (x total) (format nil "~,1F%" (* 100.0 (/ x (max 1 total)))))
(defun %fmt-bar (x total)
  (let ((n (max 0 (min 10 (round (* 10.0 (/ x (max 1 total))))))) (s ""))
    (dotimes (i n) (setq s (%string-concat s (utf8-from-codes '(#x2588)))))
    s))

(defun %metering-cell-text (run entry field sub)
  "The text for subfield SUB of output field FIELD for ENTRY (a function entry or a call-tree node)."
  (let* ((total (mr-total run)) (rootn (%display-root run))
         (root-total (if (eq rootn (mr-root run)) total (%mnode-incl rootn)))
         (v (ecase field (:inclusive-time (%mnode-incl entry)) (:exclusive-time (%mnode-excl entry)) (:calls (%mnode-calls entry))))
         (calls (%mnode-calls entry)))
    (ecase sub
      (:total (if (eq field :calls) (if v (format nil "~D" v) "-") (%fmt-us v)))
      (:%run (%fmt-pct v total))
      (:%root (%fmt-pct v root-total))
      (:/run (%fmt-bar v total))
      (:avg (if (and calls (> calls 0)) (%fmt-us (round v calls)) "-")))))

(defun %mpresent (stream object type printer)
  (if (typep stream 'pane-stream)
      (with-output-as-presentation (stream object type) (funcall printer stream))
      (funcall printer stream)))

(defun %metering-function-name (fn)
  (cond ((eq fn '%anonymous) "(lambda)") ((eq fn '%run) "(run)") (t (prin1-to-string fn))))     ; as the current package prints it

(defun metering-undersampled-p (run)
  "True for a statistical RUN that took far fewer samples than its length allows (the profiler samples at calls and loop
back-edges only, so code in long call-free loops is missed)."
  (and (%metering-statistical-p (mr-type run)) (> (mr-total run) 20000)
       (< (mr-samples run) (floor (mr-total run) (* 5 (max 1 (or (mr-interval run) 1000)))))))

(defun describe-metering-run (run &optional (stream *standard-output*))
  "Describe RUN: when it ran, what was metered and the parameters used."
  (let ((r (find-metering-run run)))
    (multiple-value-bind (s mi h d mo y) (decode-universal-time (mr-date r))
      (format stream "~&Metering run ~D: ~A~%  Run at ~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D~%  Metered: ~A~%"
              (mr-id r) (%metering-type-name (mr-type r)) y mo d h mi s (mr-description r)))
    (format stream "  What to meter: ~A~%"
            (ecase (mr-what r)
              (:everything "everything defined by the user")
              (:only-when-enabled "only code inside WITH-METERING-ENABLED")
              (:within-functions (format nil "within the functions ~{~A~^, ~}" (mapcar #'%metering-function-name (mr-metered r))))))
    (format stream "  Time: ~A~A~%" (%fmt-us (mr-total r))
            (if (%metering-statistical-p (mr-type r)) (format nil " (~D samples at ~D us)" (mr-samples r) (mr-interval r)) ""))
    (when (> (mr-runs r) 1) (format stream "  The form was run ~D times; only the last was metered.~%" (mr-runs r)))
    (when (mr-error r) (format stream "  The form ended with an error: ~A~%" (condition-report-string (mr-error r))))
    (values)))

(defun show-metering-run (run &key (stream *standard-output*) (limit nil))
  "Display the results of RUN as a table: one row per function, or the call tree for the call-tree types."
  (let* ((r (find-metering-run run)) (tree (%metering-tree-p (mr-type r))) (fields (mr-fields r)))
    (setq *current-metering-run* r)
    (fresh-line stream)
    (%mpresent stream r 'metering-run
               (lambda (s) (format s "Metering run ~D: ~A of ~A" (mr-id r) (%metering-type-name (mr-type r)) (mr-description r))))
    (format stream "  (~A~A)~%" (%fmt-us (mr-total r))
            (if (%metering-statistical-p (mr-type r)) (format nil ", ~D samples" (mr-samples r)) ""))
    (when (mr-error r) (format stream "The form ended with an error: ~A~%" (condition-report-string (mr-error r))))
    (when (metering-undersampled-p r)
      (with-style-if-pane (stream :error)
        (format stream "Warning: only ~D samples in ~A. The profiler samples at function calls and loop back-edges, so time in long call-free loops is missed; try :function-call or :call-tree.~%"
                (mr-samples r) (%fmt-us (mr-total r)))))
    (when (mr-hoisted r)
      (format stream "Hoisted to ~A~%" (%metering-function-name (%mnode-fn (mr-hoisted r)))))
    (let ((rows (if tree
                    (metering-display-nodes r)
                    (let ((es (metering-function-entries r))) (mapcar (lambda (e) (cons e 0)) (if limit (subseq es 0 (min limit (length es))) es))))))
      (formatting-table (stream)
        (formatting-column-headings (stream)
          (formatting-cell (stream) (%mpresent stream (list r :function nil) 'metering-field (lambda (s) (write-string "Function" s))))
          (dolist (f fields)
            (let ((info (%metering-field (car f))))
              (dolist (sub (cdr f))
                (formatting-cell (stream :align :right)
                  (%mpresent stream (list r (car f) sub) 'metering-field
                             (lambda (s) (format s "~A~%~A" (cadr info) (cadr (%metering-subfield (car f) sub))))))))))
        (dolist (row rows)
          (let ((entry (car row)) (depth (cdr row)))
            (formatting-row (stream)
              (formatting-cell (stream)
                (if tree
                    (progn (write-string (make-string (* 2 (max 0 (- depth (mr-indent r)))) :initial-element #\Space) stream)
                           (%mpresent stream (cons r entry) 'metering-node
                                      (lambda (s) (write-string (metering-node-marker r entry) s)))
                           (write-char #\Space stream))
                    nil)
                (%mpresent stream (%mnode-fn entry) 'function-name
                           (lambda (s) (write-string (%metering-function-name (%mnode-fn entry)) s))))
              (dolist (f fields)
                (dolist (sub (cdr f))
                  (formatting-cell (stream :align :right)
                    (write-string (%metering-cell-text r entry (car f) sub) stream)))))))))
    (when tree
      (with-style-if-pane (stream :dim)
        (format stream "~A open  ~A closed  ~A partly open  ~A leaf.  Click a marker to open or close a node.~%"
                (utf8-from-codes '(#x2193)) (utf8-from-codes '(#x2192)) (utf8-from-codes '(#x2194)) (utf8-from-codes '(#x2022)))))
    r))
