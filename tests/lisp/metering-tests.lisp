;;;; metering-tests.lisp -- the Metering Interface: metering types, output fields, the call tree display, history.

(in-package :cl)

(defvar *mt-sink* 0)
(defun mt-leaf (n) (let ((x 0)) (dotimes (i n) (setq x (+ x i))) (setq *mt-sink* x) x))
(defun mt-mid (n) (mt-leaf n) (mt-leaf (* 2 n)) n)
(defun mt-top (n) (mt-mid n) (mt-mid n) (mt-mid n) n)
(defun mt-fact (n) (if (<= n 1) 1 (* n (mt-fact (- n 1)))))
(defun mt-gated (n) (mt-leaf n) (with-metering-enabled (mt-mid n)) (mt-leaf n))
(defun mt-busy (ms)
  (let ((end (+ (get-internal-real-time) (* ms 1000))) (x 0))
    (loop (when (>= (get-internal-real-time) end) (return)) (dotimes (i 200) (setq x (+ x i))) (setq *mt-sink* x))
    x))
(defun mt-busy-outer (ms) (mt-busy ms) (mt-busy ms) nil)

(defun mt-entry (run fn) (gethash fn (mr-table run)))
(defun mt-root-child (run fn) (find fn (%mnode-children (mr-root run)) :key #'%mnode-fn))
(defun mt-child (node fn) (find fn (%mnode-children node) :key #'%mnode-fn))

(deftest metering-function-call
  (let ((orig (symbol-function 'mt-top)))
    (multiple-value-bind (run values) (meter-thunk (lambda () (mt-top 50)) :type :function-call :form '(mt-top 50))
      (is (metering-run-p run))
      (is-equal '(50) values)
      (is-equal :function-call (mr-type run))
      ;; the wrappers are gone afterwards
      (is (eq orig (symbol-function 'mt-top)))
      (is (null (get 'mt-top '%metered-original)))
      ;; call counts follow the structure of the program
      (is-equal 1 (%mnode-calls (mt-entry run 'mt-top)))
      (is-equal 3 (%mnode-calls (mt-entry run 'mt-mid)))
      (is-equal 6 (%mnode-calls (mt-entry run 'mt-leaf)))
      ;; inclusive time of a caller covers its callees; exclusive times add up to the whole
      (let ((top (mt-entry run 'mt-top)) (mid (mt-entry run 'mt-mid)) (leaf (mt-entry run 'mt-leaf)))
        (is (>= (%mnode-incl top) (%mnode-incl mid)))
        (is (>= (%mnode-incl mid) (%mnode-incl leaf)))
        (is-equal (%mnode-incl top) (+ (%mnode-excl top) (%mnode-incl mid)))
        (is-equal (%mnode-incl mid) (+ (%mnode-excl mid) (%mnode-incl leaf)))
        (is-equal (%mnode-incl top) (+ (%mnode-excl top) (%mnode-excl mid) (%mnode-excl leaf)))
        (is (<= (%mnode-incl top) (mr-total run))))
      (is (member run *metering-runs*))
      (is (eq run *current-metering-run*)))))

(deftest metering-call-tree
  (let ((run (meter-thunk (lambda () (mt-top 50)) :type :call-tree)))
    (let* ((top (mt-root-child run 'mt-top)) (mid (mt-child top 'mt-mid)) (leaf (mt-child mid 'mt-leaf)))
      (is top) (is mid) (is leaf)
      (is-equal 1 (%mnode-calls top))
      (is-equal 3 (%mnode-calls mid))
      (is-equal 6 (%mnode-calls leaf))              ; two leaf calls in each of the three mid calls
      (is (eq top (%mnode-parent mid)))
      (is-equal 1 (length (%mnode-children (mr-root run))))
      (is-equal (%mnode-incl top) (+ (%mnode-excl top) (%mnode-incl mid))))))

(deftest metering-recursion-and-limits
  ;; a recursive function: calls counted every time, inclusive time only once
  (let* ((run (meter-thunk (lambda () (mt-fact 6)) :type :function-call)) (e (mt-entry run 'mt-fact)))
    (is-equal 6 (%mnode-calls e))
    (is (<= (%mnode-incl e) (mr-total run))))
  ;; :functions restricts what is metered
  (let ((run (meter-thunk (lambda () (mt-top 20)) :type :function-call :functions '(mt-mid))))
    (is-equal :within-functions (mr-what run))
    (is (mt-entry run 'mt-mid))
    (is (null (mt-entry run 'mt-leaf)))
    (is (null (mt-entry run 'mt-top)))
    (is-equal 3 (%mnode-calls (mt-entry run 'mt-mid))))
  ;; :only-when-enabled meters just what is inside WITH-METERING-ENABLED
  (let ((run (meter-thunk (lambda () (mt-gated 20)) :type :function-call :only-when-enabled t)))
    (is-equal :only-when-enabled (mr-what run))
    (is-equal 1 (%mnode-calls (mt-entry run 'mt-mid)))
    (is-equal 2 (%mnode-calls (mt-entry run 'mt-leaf)))       ; the two calls inside mt-mid, not the two outside it
    (is (null (mt-entry run 'mt-gated))))
  ;; :runs runs the form several times and meters only the last
  (let ((count 0))
    (let ((run (meter-thunk (lambda () (setq count (+ count 1)) (mt-top 5)) :type :function-call :runs 3)))
      (is-equal 3 count)
      (is-equal 1 (%mnode-calls (mt-entry run 'mt-top)))
      (is-equal 3 (mr-runs run))))
  ;; an error in the form is recorded, and the wrappers still come off
  (let ((orig (symbol-function 'mt-mid)))
    (let ((run (meter-thunk (lambda () (mt-mid 5) (error "boom ~D" 7)) :type :function-call)))
      (is (mr-error run))
      (is (eq orig (symbol-function 'mt-mid)))
      (is (search "boom 7" (with-output-to-string (s) (describe-metering-run run s))))))
  ;; unavailable types and unknown types are refused
  (signals-error (meter-thunk (lambda () 1) :type :page-fault))
  (signals-error (meter-thunk (lambda () 1) :type :statistical-program-counter))
  (signals-error (meter-thunk (lambda () 1) :type :nonsense)))

(deftest metering-statistical
  (let ((run (meter-thunk (lambda () (mt-busy-outer 100)) :type :statistical-function-call :interval 500)))
    (is (> (mr-samples run) 3))              ; how many depends on the platform's profiling timer (macOS delivers far fewer than Linux)
    (let ((busy (mt-entry run 'mt-busy)) (outer (mt-entry run 'mt-busy-outer)))
      (is busy) (is outer)
      (is (null (%mnode-calls busy)))                              ; sampling cannot count calls
      (is (> (%mnode-excl busy) 0))
      (is (>= (%mnode-excl busy) (%mnode-excl outer)))             ; the time is in mt-busy itself
      (is (>= (%mnode-incl outer) (%mnode-incl busy)))
      (is (<= (%mnode-incl outer) (+ (mr-total run) 1000)))))
  (let ((run (meter-thunk (lambda () (mt-busy-outer 100)) :type :statistical-call-tree :interval 500)))
    (let* ((outer (mt-root-child run 'mt-busy-outer)) (busy (and outer (mt-child outer 'mt-busy))))
      (is outer) (is busy)
      (is (> (%mnode-incl busy) 0))))
  ;; only-when-enabled with sampling: only samples taken inside the enabled region
  (let ((run (meter-thunk (lambda () (mt-busy 100) (with-metering-enabled (mt-busy 100)))
                          :type :statistical-function-call :interval 500 :only-when-enabled t)))
    (is (> (mr-samples run) 2))
    ;; about 100 ms was inside the enabled region and 100 ms outside it: counting the outside would give about 200 ms
    (is (< (%mnode-incl (mt-entry run 'mt-busy)) (* 150 1000)))))

(deftest metering-undersampling-warning
  (let ((r (%make-metering-run :type :statistical-function-call :total 100000 :interval 500 :samples 2)))
    (is (metering-undersampled-p r))
    (setf (mr-samples r) 150)
    (is (not (metering-undersampled-p r)))
    (setf (mr-samples r) 2 (mr-total r) 5000)                 ; a run too short to judge
    (is (not (metering-undersampled-p r)))
    (setf (mr-type r) :function-call (mr-total r) 100000)       ; deterministic runs are never undersampled
    (is (not (metering-undersampled-p r))))
  ;; the warning is part of the display
  (let ((run (%make-metering-run :id 99 :type :statistical-function-call :total 100000 :interval 500 :samples 2
                                 :root (%make-mnode '%run nil) :table (make-hash-table :test 'eq) :description "x"
                                 :fields (copy-tree (cdr (assoc :statistical-function-call *metering-default-fields*))))))
    (is (search "Warning: only 2 samples" (with-output-to-string (s) (show-metering-run run :stream s))))))

(deftest metering-output-fields
  (let ((run (meter-thunk (lambda () (mt-top 20)) :type :function-call)))
    (is-equal '((:calls :total) (:inclusive-time :total :%run) (:exclusive-time :total :%run :/run)) (mr-fields run))
    (metering-delete-output-field run :calls)
    (is (null (assoc :calls (mr-fields run))))
    (metering-add-output-subfield run :inclusive-time :avg)
    (is-equal '(:total :%run :avg) (cdr (assoc :inclusive-time (mr-fields run))))
    (metering-delete-output-subfield run :exclusive-time :/run)
    (is-equal '(:total :%run) (cdr (assoc :exclusive-time (mr-fields run))))
    (metering-add-output-field run "calls")
    (is-equal '(:total) (cdr (assoc :calls (mr-fields run))))
    (metering-delete-output-subfield run :calls :total)
    (is (null (assoc :calls (mr-fields run))))
    (signals-error (metering-add-output-field run :nonsense))
    (signals-error (metering-add-output-subfield run :calls :nonsense))
    ;; defaults per type, and putting a run back to them
    (let ((saved (copy-tree (cdr (assoc :function-call *metering-default-fields*)))))
      (set-default-output-fields-for-type run)
      (is-equal (mr-fields run) (cdr (assoc :function-call *metering-default-fields*)))
      (let ((other (meter-thunk (lambda () (mt-top 5)) :type :function-call)))
        (is-equal (mr-fields run) (mr-fields other)))
      (setf (cdr (assoc :function-call *metering-default-fields*)) saved)
      (set-output-fields-of-run-from-defaults run)
      (is-equal saved (mr-fields run)))
    ;; descriptions
    (is (search "Inclusive" (with-output-to-string (s) (describe-output-field :inclusive-time nil s))))
    (is (search "percentage" (with-output-to-string (s) (describe-output-field :inclusive-time :%run s))))
    ;; the change hook fires unless the display is locked
    (let* ((n 0) (*metering-change-hook* (lambda (r) (declare (ignore r)) (setq n (+ n 1)))))
      (metering-add-output-field run :calls)
      (is-equal 1 n)
      (is (eq run (lock-results-display run)))
      (is (mr-locked run))
      (unlock-results-display run)
      (is (not (mr-locked run))))))

(deftest metering-display
  (let* ((run (meter-thunk (lambda () (mt-top 50)) :type :function-call :form '(mt-top 50)))
         (text (with-output-to-string (s) (show-metering-run run :stream s))))
    (is (search "Function Call of (MT-TOP 50)" text))
    (is (search "MT-LEAF" text)) (is (search "MT-MID" text)) (is (search "MT-TOP" text))
    (is (search "Calls" text)) (is (search "Inclusive Time" text)) (is (search "Exclusive Time" text))
    (is (search "%Run" text))
    (let* ((lines (remove "" (ft-lines text) :test #'string=))
           (leaf-line (find-if (lambda (l) (search "MT-LEAF" l)) lines)))
      (is leaf-line)
      (is (search " 6 " leaf-line))))
  ;; limit
  (let* ((run (meter-thunk (lambda () (mt-top 20)) :type :function-call))
         (text (with-output-to-string (s) (show-metering-run run :stream s :limit 1))))
    (is-equal 1 (length (remove-if-not (lambda (l) (or (search "MT-TOP" l) (search "MT-MID" l) (search "MT-LEAF" l))) (ft-lines text)))))
  ;; a pane keeps functions as presentations and fields as clickable headings
  (let ((run (meter-thunk (lambda () (mt-top 20)) :type :function-call)))
    (multiple-value-bind (text ob) (ft-pane (lambda (s) (show-metering-run run :stream s)))
      (declare (ignore text))
      (let ((segs (ft-segs ob)))
        (is (find-if (lambda (g) (and (search "MT-LEAF" (first g)) (eq (third g) 'mt-leaf))) segs))
        (is (find-if (lambda (g) (and (equal (first g) "Calls") (consp (third g)) (eq (second (third g)) :calls))) segs))))))

(deftest metering-call-tree-display
  (let* ((run (meter-thunk (lambda () (mt-top 200)) :type :call-tree :form '(mt-top 200)))
         (top (mt-root-child run 'mt-top)) (mid (mt-child top 'mt-mid)) (leaf (mt-child mid 'mt-leaf)))
    (flet ((names () (mapcar (lambda (e) (%mnode-fn (car e))) (metering-display-nodes run)))
           (up (c) (char-code (char c 0))))
      ;; by default the nodes that count for at least 1% are shown, so the whole little tree
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      (is-equal '(0 1 2) (mapcar #'cdr (metering-display-nodes run)))
      ;; markers: all open, a leaf, closed, partly open
      (is (search (utf8-from-codes '(#x2193)) (metering-node-marker run top)))
      (is (search (utf8-from-codes '(#x2022)) (metering-node-marker run leaf)))
      (metering-hide-node-children run mid)
      (is-equal '(mt-top mt-mid) (names))
      (is (search (utf8-from-codes '(#x2192)) (metering-node-marker run mid)))
      (metering-show-node-children run mid)
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      (metering-hide-node run leaf)
      (is-equal '(mt-top mt-mid) (names))
      (is (search (utf8-from-codes '(#x2192)) (metering-node-marker run mid)))        ; its only child is hidden: none is shown
      (metering-show-all-node-descendants run top)
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      ;; hoisting makes a node the root; dehoisting goes back
      (metering-hoist-node run mid)
      (is-equal '(mt-mid mt-leaf) (names))
      (is-equal '(0 1) (mapcar #'cdr (metering-display-nodes run)))
      (is (search "Hoisted to MT-MID" (with-output-to-string (s) (show-metering-run run :stream s))))
      (metering-dehoist run)                     ; up one level: the subtree of mt-top, which is the whole tree here
      (is (eq top (mr-hoisted run)))
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      (metering-dehoist run)
      (is (null (mr-hoisted run)))
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      ;; only the path to a node
      (metering-hide-all-but-path run leaf)
      (is-equal '(mt-top mt-mid mt-leaf) (names))
      (is (search (utf8-from-codes '(#x2193)) (metering-node-marker run mid)))
      ;; indentation depth
      (let ((text (with-output-to-string (s) (show-metering-run run :stream s))))
        (is (search (utf8-from-codes '(#x2193)) text)))
      (metering-set-indentation-depth run 2)
      (is-equal 2 (mr-indent run))
      (let* ((text (with-output-to-string (s) (show-metering-run run :stream s)))
             (rows (remove-if-not (lambda (l) (and (not (search "Metering run" l)) (or (search " ms" l) (search " us" l)))) (ft-lines text)))        ; not the title
             (leaf-line (find-if (lambda (l) (search "MT-LEAF" l)) rows))
             (top-line (find-if (lambda (l) (search "MT-TOP" l)) rows)))
        ;; the first two levels share one indentation, so the leaf is no deeper than the top
        (is (= (position #\M leaf-line) (position #\M top-line)))))
    ;; a 1% threshold hides small nodes
    (let* ((run2 (meter-thunk (lambda () (mt-fact 3)) :type :call-tree)))
      (is (<= 1 (length (metering-display-nodes run2)))))))

(deftest metering-history
  (let ((before (length *metering-runs*)) (n0 *metering-run-counter*))
    (let ((a (meter-thunk (lambda () (mt-top 5)) :type :function-call :form '(mt-top 5)))
          (b (meter-thunk (lambda () (mt-top 6)) :type :call-tree :form '(mt-top 6))))
      (is-equal (+ n0 1) (mr-id a)) (is-equal (+ n0 2) (mr-id b))
      (is-equal (+ before 2) (length *metering-runs*))
      (is (eq b (car *metering-runs*)))
      (is (eq a (find-metering-run (mr-id a))))
      (is (eq a (find-metering-run (format nil "~D" (mr-id a)))))
      (is (eq b (find-metering-run nil)))
      (is (eq b (find-metering-run :current)))
      (signals-error (find-metering-run 999999))
      (let ((text (with-output-to-string (s) (describe-metering-run a s))))
        (is (search (format nil "Metering run ~D: Function Call" (mr-id a)) text))
        (is (search "(MT-TOP 5)" text))
        (is (search "everything defined by the user" text)))
      (is (search "within the functions MT-MID"
                  (with-output-to-string (s)
                    (describe-metering-run (meter-thunk (lambda () (mt-top 3)) :functions '(mt-mid)) s))))
      ;; repeating makes a new run with the same parameters
      (let ((c (repeat-metering-run b)))
        (is (not (eq b c)))
        (is-equal :call-tree (mr-type c))
        (is-equal '(mt-top 6) (mr-form c)))
      (signals-error (repeat-metering-run (meter-thunk (lambda () 1))))
      ;; deleting forgets a run and moves the current one back
      (setq *current-metering-run* b)
      (delete-metering-run b)
      (is (not (member b *metering-runs*)))
      (is (not (eq *current-metering-run* b))))))

(deftest metering-macros-and-details
  ;; METER-FORM returns the run and then the values of the form
  (multiple-value-bind (run a b) (meter-form (values 1 2) :type :function-call)
    (is (metering-run-p run)) (is-equal 1 a) (is-equal 2 b))
  ;; with-metering-enabled outside a run just runs its body
  (is-equal 3 (with-metering-enabled (+ 1 2)))
  ;; units
  (is-equal "5 us" (%fmt-us 5)) (is-equal "1.500 ms" (%fmt-us 1500)) (is-equal "2.000 s" (%fmt-us 2000000))
  (is-equal "50.0%" (%fmt-pct 5 10))
  (is-equal 5 (utf8-length (%fmt-bar 5 10)))
  (is-equal "" (%fmt-bar 0 10))
  ;; printing
  (is (search "METERING-RUN" (princ-to-string (meter-thunk (lambda () 1) :type :call-tree)))))

;;; ---- the commands and the window (these need the window-system test helpers of the full suite) ----

(deftest metering-listener-commands
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 50 110)
      (run-script wm (script-lines ":meter form (mt-top 50) :type call-tree"))
      (is (pane-has lw "Call Tree of (MT-TOP 50)"))
      (is (pane-has lw "MT-LEAF"))
      (is (pane-has lw "; Values: 50"))
      (is-equal :call-tree (mr-type *current-metering-run*))
      (let ((n (mr-id *current-metering-run*)))
        (run-script wm (script-lines ":clear screen" ":show metering history"))
        (is (pane-has lw (format nil "~3D  Call Tree" n)))
        (run-script wm (script-lines ":clear screen" ":describe metering run"))
        (is (pane-has lw (format nil "Metering run ~D: Call Tree" n)))
        (run-script wm (script-lines ":clear screen" ":delete output field calls"))
        (is (null (assoc :calls (mr-fields *current-metering-run*))))
        (is (not (pane-has lw "Calls")))                         ; the redisplay no longer has the column
        (run-script wm (script-lines ":clear screen" ":add output subfield inclusive-time avg"))
        (is (pane-has lw "Avg"))
        (run-script wm (script-lines ":clear screen" ":describe output field inclusive-time"))
        (is (pane-has lw "including the time spent in the functions it called"))
        (run-script wm (script-lines ":clear screen" ":show metering run " (format nil "~D" n)))
        (is (pane-has lw "MT-MID")))
      ;; options: statistical, functions, abbreviations, errors
      (run-script wm (script-lines ":clear screen" ":meter form (mt-busy 30) :type statistical-function-call :interval 500"))
      (is (pane-has lw "Statistical Function Call of (MT-BUSY 30)"))
      (is (pane-has lw "MT-BUSY"))
      (run-script wm (script-lines ":clear screen" ":meter form (mt-top 10) :type function-call :functions mt-mid :show no"))
      (is (pane-has lw "; Values: 10"))
      (is-equal :within-functions (mr-what *current-metering-run*))
      (run-script wm (script-lines ":clear screen" ":meter form (mt-top 10) :type page-fault"))
      (is (pane-has lw "paging system"))
      (run-script wm (script-lines ":clear screen" ":repeat metering run"))
      (is (pane-has lw "MT-MID"))
      (run-script wm (script-lines ":clear screen" ":lock results display" ":unlock results display"))
      (is (not (mr-locked *current-metering-run*)))
      ;; clicking: a node marker is a presentation whose default command opens or closes it
      (let* ((run (meter-thunk (lambda () (mt-top 200)) :type :call-tree :form '(mt-top 200)))
             (top (mt-root-child run 'mt-top)) (mid (mt-child top 'mt-mid)))
        (run-script wm (script-lines ":clear screen") (list (list :key :f6 0)))
        (let ((cmd (default-pcommand 'metering-node)) (*standard-output* (make-string-output-stream)))
          (is (%mnode-visible-children run mid))
          (funcall (pcmd-fn cmd) (cons run mid))            ; mid shows its child, so this closes it
          (is-equal :none (%mnode-vis mid))
          (is (null (%mnode-visible-children run mid)))
          (funcall (pcmd-fn cmd) (cons run mid))            ; and now it opens
          (is-equal :all (%mnode-vis mid)))
        (let ((*standard-output* (make-string-output-stream)))
          (funcall (pcmd-fn (find 'metering-hoist (applicable-pcommands 'metering-node) :key #'pcmd-name)) (cons run mid)))
        (is (eq mid (mr-hoisted run)))
        (is (find 'metering-describe-field (applicable-pcommands 'metering-field) :key #'pcmd-name))
        (is (eq 'metering-show-run (pcmd-name (default-pcommand 'metering-run))))))))

(deftest metering-window
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 50 110)
      (declare (ignore lw))
      (let ((*wm* wm))
        (let ((run (meter-thunk (lambda () (mt-top 100)) :type :call-tree :form '(mt-top 100))))
          (let ((win (open-metering wm)))
            (is (typep win 'metering-window))
            (is (pane-has win "Metering Interface"))
            (is (pane-has win "History of metering runs"))
            (is (pane-has win (format nil "~3D  Call Tree" (mr-id run))))
            (is (pane-has win "MT-LEAF"))
            (is (eq win (open-metering wm)))                     ; opening it again selects the same window
            ;; a change to the display refreshes the window
            (metering-delete-output-field run :calls)
            (is (not (pane-has win "Calls")))
            ;; a second run shows up in the history
            (let ((run2 (meter-thunk (lambda () (mt-top 5)) :type :function-call :form '(mt-top 5))))
              (is (pane-has win (format nil "~3D  Function Call" (mr-id run2))))
              (is (pane-has win "Function Call of (MT-TOP 5)")))
            (let ((entry (find #\% *select-activities* :key #'car)))
              (is entry)
              (is (funcall (caddr entry) win)))))))))

(deftest metering-manual-example-as-one-input
  ;; the manual's example block, clicked into the window Listener as ONE input: definitions, then a command line
  (when (fboundp 'make-test-wm)
    (multiple-value-bind (wm lw) (make-test-wm 50 110)
      (setf (lw-input lw)
            (format nil "(defun mleaf (n) (let ((x 0)) (dotimes (i n) (incf x i)) x))~%(defun mmid (n) (mleaf n) (mleaf (* 2 n)))~%(defun mtop (n) (mmid n) (mmid n) (mmid n))~%:meter form (mtop 20000) :type call-tree"))
      (run-script wm (at (lambda () (%submit lw))))
      (is (pane-has lw "Call Tree of (MTOP 20000)"))
      (is (pane-has lw "MLEAF"))
      (is (not (pane-has lw "unbound"))))))
