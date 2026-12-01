;;;; 64-metering-ui.lisp -- the Metering Interface's commands and window.
;;;;
;;;; Listener commands, written the way Genera's are:
;;;;   :meter form FORM [options]       run FORM and meter it (options below); shows the results
;;;;   :show metering run [N]           the results of a run (the current one if N is left out); :show metering history lists them
;;;;   :describe metering run [N]       when it ran, what was metered and with which parameters
;;;;   :delete metering run N           :repeat metering run [N]
;;;;   :describe output field FIELD [SUBFIELD]
;;;;   :add output field FIELD [SUBFIELD...]   :delete output field FIELD   :add output subfield FIELD SUB   :delete output subfield FIELD SUB
;;;;   :set default output fields for type      :set output fields of run from defaults
;;;;   :lock results display   :unlock results display      :dehoist      :metering   (the window)
;;;; Options of :meter form: :type call-tree (function-call, call-tree, statistical-function-call, statistical-call-tree),
;;;; :functions foo,bar (meter only within those), :only-when-enabled yes, :runs 3 (meter only the last), :interval 500 (microseconds
;;;; between samples), :show no.  A keyword may be abbreviated to a unique prefix.
;;;;
;;;; Everything in the results is a presentation: click a call-tree marker to open or close the node (the right button offers
;;;; Hoist, Hide, Show All Descendants ...), a column heading to describe it (or delete it), a run to show it.
;;;; F9 % (or :metering) opens the Metering window: the history of runs above the results of the current one.

(in-package :cl)

(defparameter *metering-option-spec*
  '((:type :enum ("function-call" "call-tree" "statistical-function-call" "statistical-call-tree" "page-fault" "statistical-program-counter"))
    (:what :enum ("everything" "only-when-enabled" "within-functions"))
    (:functions :string) (:only-when-enabled :bool) (:runs :integer) (:interval :integer) (:show :bool)))

(defun %meter-symbols (text)
  (mapcar #'%ex-symbol-arg (remove "" (%split-string (substitute #\Space #\Tab text) #\,) :test #'string=)))

(defun %meter-redisplay (run)
  "After a command changed the display of RUN: show it again, unless it is being shown in a Metering window."
  (unless (or (typep *current-listener* 'metering-window) (mr-locked run))
    (show-metering-run run))
  run)

(define-command (meter-form :documentation "Run a form and meter it: FORM [:type call-tree] [:functions a,b] [:only-when-enabled yes] [:runs n]")
    ((form expression :prompt "Form") (options string :default "" :prompt "Options"))
  (let* ((opts (%parse-examiner-options options *metering-option-spec*))
         (type (or (getf opts :type) :function-call))
         (what (getf opts :what))
         (functions (and (getf opts :functions) (%meter-symbols (getf opts :functions)))))
    (when (and (eq what :within-functions) (null functions)) (error ":what within-functions needs :functions foo,bar"))
    (multiple-value-bind (run values)
        (meter-thunk (lambda () (eval form)) :type type :form form :functions functions
                                             :only-when-enabled (or (getf opts :only-when-enabled) (eq what :only-when-enabled))
                                             :runs (or (getf opts :runs) 1) :interval (or (getf opts :interval) 1000))
      (when (getf opts :show t) (show-metering-run run))
      (format t "~&; Values: ~{~S~^, ~}~%" values)
      (values))))

(define-command (show-metering-run :documentation "Show the results of a metering run (the current one if none is named)")
    ((run word :default "" :prompt "Run number"))
  (show-metering-run (find-metering-run (if (string= run "") nil run)))
  (values))

(define-command (show-metering-history :documentation "List the metering runs") ()
  (show-metering-history)
  (values))

(define-command (describe-metering-run :documentation "Describe a metering run: when, what and how it was metered")
    ((run word :default "" :prompt "Run number"))
  (describe-metering-run (find-metering-run (if (string= run "") nil run)))
  (values))

(define-command (delete-metering-run :documentation "Forget a metering run") ((run word :prompt "Run number"))
  (let ((r (delete-metering-run (find-metering-run run))))
    (format t "~&; Deleted metering run ~D~%" (mr-id r)))
  (values))

(define-command (repeat-metering-run :documentation "Meter the form of a run again with the same parameters")
    ((run word :default "" :prompt "Run number"))
  (show-metering-run (repeat-metering-run (find-metering-run (if (string= run "") nil run))))
  (values))

(define-command (describe-output-field :documentation "Say what an output field (or one of its subfields) shows")
    ((field word :prompt "Output field") (subfield word :default "" :prompt "Subfield"))
  (describe-output-field field (if (string= subfield "") nil subfield))
  (values))

(define-command (add-output-field :documentation "Add an output field (with subfields) to the display of the current run")
    ((field word :prompt "Output field") (subfields string :default "" :prompt "Subfields"))
  (%meter-redisplay (metering-add-output-field (find-metering-run nil) field (%split-tokens subfields))))

(define-command (delete-output-field :documentation "Remove an output field from the display of the current run")
    ((field word :prompt "Output field"))
  (%meter-redisplay (metering-delete-output-field (find-metering-run nil) field)))

(define-command (add-output-subfield :documentation "Add a subfield to an output field of the current run")
    ((field word :prompt "Output field") (subfield word :prompt "Subfield"))
  (%meter-redisplay (metering-add-output-subfield (find-metering-run nil) field subfield)))

(define-command (delete-output-subfield :documentation "Remove a subfield from an output field of the current run")
    ((field word :prompt "Output field") (subfield word :prompt "Subfield"))
  (%meter-redisplay (metering-delete-output-subfield (find-metering-run nil) field subfield)))

(define-command (set-default-output-fields-for-type :documentation "Make the current run's fields the defaults for its metering type") ()
  (let ((r (set-default-output-fields-for-type (find-metering-run nil))))
    (format t "~&; Future ~A runs will display these fields~%" (%metering-type-name (mr-type r))))
  (values))

(define-command (set-output-fields-of-run-from-defaults :documentation "Give the current run the default fields for its type") ()
  (%meter-redisplay (set-output-fields-of-run-from-defaults (find-metering-run nil))))

(define-command (lock-results-display :documentation "Stop the display updating while fields are added or deleted") ()
  (lock-results-display (find-metering-run nil)) (format t "~&; Results display locked~%") (values))

(define-command (unlock-results-display :documentation "Let the display update again") ()
  (let ((r (find-metering-run nil))) (setf (mr-locked r) nil) (%meter-redisplay r)))

(define-command (dehoist :documentation "Go back up from a hoisted call-tree node") ()
  (let ((r (find-metering-run nil))) (metering-dehoist r) (%meter-redisplay r)))

(defun show-metering-history (&optional (stream *standard-output*))
  "List the metering runs, newest first; the current one in bold, each clickable."
  (fresh-line stream)
  (if (null *metering-runs*)
      (format stream "No metering runs yet.  :meter form (expression) :type call-tree~%")
      (dolist (r *metering-runs*)
        (%mpresent stream r 'metering-run
                   (lambda (s)
                     (with-style-if-pane (s (if (eq r *current-metering-run*) :bold :normal))
                       (format s "~3D  ~26A ~A  (~A)" (mr-id r) (%metering-type-name (mr-type r)) (%abbrev-string (mr-description r) 36) (%fmt-us (mr-total r))))))
        (terpri stream)))
  (values))

;;; ---- presentation commands ----------------------------------------------------------------------------------------------

(define-presentation-command (metering-show-run metering-run :documentation "Show results" :default t) (run)
  (if (typep *current-listener* 'metering-window)
      (progn (setq *current-metering-run* run) (report-refresh *current-listener*))
      (show-metering-run run)))
(define-presentation-command (metering-describe-run metering-run :documentation "Describe") (run) (describe-metering-run run))
(define-presentation-command (metering-repeat-run metering-run :documentation "Repeat") (run)
  (let ((new (repeat-metering-run run)))
    (unless (typep *current-listener* 'metering-window) (show-metering-run new))))
(define-presentation-command (metering-delete-run metering-run :documentation "Delete") (run) (delete-metering-run run))

(defmacro %with-metering-node ((run node pres) &body body)
  `(let ((,run (car ,pres)) (,node (cdr ,pres))) (declare (ignorable ,run ,node)) ,@body (%meter-redisplay ,run)))

(define-presentation-command (metering-show-children metering-node :documentation "Show node children" :default t) (p)
  (%with-metering-node (run node p)
    ;; a node that shows some children closes; one that shows none opens
    (if (%mnode-visible-children run node) (metering-hide-node-children run node) (metering-show-node-children run node))))
(define-presentation-command (metering-show-descendants metering-node :documentation "Show all node descendants") (p)
  (%with-metering-node (run node p) (metering-show-all-node-descendants run node)))
(define-presentation-command (metering-hide-children metering-node :documentation "Hide node children") (p)
  (%with-metering-node (run node p) (metering-hide-node-children run node)))
(define-presentation-command (metering-hide-this-node metering-node :documentation "Hide node") (p)
  (%with-metering-node (run node p) (metering-hide-node run node)))
(define-presentation-command (metering-hide-all-but metering-node :documentation "Hide all but path to this node") (p)
  (%with-metering-node (run node p) (metering-hide-all-but-path run node)))
(define-presentation-command (metering-hoist metering-node :documentation "Hoist node") (p)
  (%with-metering-node (run node p) (metering-hoist-node run node)))
(define-presentation-command (metering-dehoist-here metering-node :documentation "Dehoist") (p)
  (%with-metering-node (run node p) (metering-dehoist run)))
(define-presentation-command (metering-indent-after metering-node :documentation "Set indentation depth to this node") (p)
  (%with-metering-node (run node p)
    (let ((depth 0) (root (%display-root run)))
      (do ((n node (%mnode-parent n))) ((or (null n) (eq n root) (eq n (mr-root run)))) (setq depth (+ depth 1)))
      (metering-set-indentation-depth run (max 0 (- depth 1))))))

(define-presentation-command (metering-describe-field metering-field :documentation "Describe this field" :default t) (p)
  (destructuring-bind (run field sub) p
    (declare (ignore run))
    (if (eq field :function)
        (format t "~&Function: the function (or call-tree node) each row is about.~%")
        (describe-output-field field sub))))
(define-presentation-command (metering-delete-field metering-field :documentation "Delete output field") (p)
  (destructuring-bind (run field sub) p
    (declare (ignore sub))
    (unless (eq field :function) (metering-delete-output-field run field) (%meter-redisplay run))))
(define-presentation-command (metering-delete-subfield metering-field :documentation "Delete output subfield") (p)
  (destructuring-bind (run field sub) p
    (when (and sub (not (eq field :function))) (metering-delete-output-subfield run field sub) (%meter-redisplay run))))

;;; ---- the window -------------------------------------------------------------------------------------------------------------

(defclass metering-window (report-window) ())

(defun metering-producer ()
  (lambda (w out)
    (declare (ignore w))
    (with-style (out :bold) (format out "Metering Interface~%"))
    (with-style (out :dim)
      (format out "History of metering runs (click one to show it).  Meter with the Listener command  :meter form (expression) :type call-tree~%"))
    (show-metering-history out)
    (terpri out)
    (if *current-metering-run*
        (show-metering-run *current-metering-run* :stream out)
        (with-style (out :dim) (format out "No metering run to show.~%")))
    (terpri out)
    (with-style (out :dim)
      (format out "R repeat the current run   X delete it   D dehoist   G refresh   Q quit.  Click a heading to describe a field, a marker to open or close a node.~%"))))

(defmethod report-refreshed ((w metering-window)) (setf (lw-scroll-back w) 1000000))

(defun %metering-ui-changed (run)
  (declare (ignore run))
  (when *wm*
    (dolist (w (wm-windows *wm*))
      (when (typep w 'metering-window) (report-refresh w)))))

(setq *metering-change-hook* #'%metering-ui-changed)

(defmethod window-key ((w metering-window) key)
  (let ((c (key-code key)) (m (key-mods key)))
    (cond ((and (eql c 114) (zerop m) *current-metering-run*)
           (let ((*current-listener* w)) (repeat-metering-run *current-metering-run*)) t)
          ((and (eql c 120) (zerop m) *current-metering-run*) (delete-metering-run *current-metering-run*) (report-refresh w) t)
          ((and (eql c 100) (zerop m) *current-metering-run*) (metering-dehoist *current-metering-run*) t)
          (t (call-next-method)))))

(defun open-metering (wm)
  "Open the Metering window (or select the one that is open)."
  (let ((existing (find-if (lambda (w) (typep w 'metering-window)) (wm-windows wm))))
    (if existing
        (progn (report-refresh existing) existing)
        (open-report wm "Metering" (metering-producer) :class 'metering-window :w 100 :h 30))))

(define-command (metering :documentation "Open the Metering window") ()
  (unless *wm* (error "The Metering window needs the window system (--ui); use :show metering history here"))
  (open-metering *wm*)
  (values))

(define-select-activity #\% "Metering" (lambda (w) (typep w 'metering-window)) #'open-metering)
