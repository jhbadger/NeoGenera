;;;; 10-nb-window.lisp -- the notebook window: cells you edit, run and read in one scrolling page.
;;;;
;;;; A notebook window shows the cells of a notebook (see 00-nb-format.lisp) one under another.  The ACTIVE cell is edited in
;;;; place by an ordinary editor (a private EDITOR-WINDOW whose buffer is swapped to the cell's), so every editing key works
;;;; in a cell; the other cells are drawn as text.  Running a Lisp cell evaluates its forms with output captured into the
;;;; cell's own result pane, below it: printed output first, then each value as a presentation (click it as in the Listener).
;;;;
;;;; Keys (all in *NOTEBOOK-MAP*, which an init file can change; anything else goes to the editor):
;;;;   S-RET run and go to the next cell       C-RET or C-c C-c or C-M-x or C-x C-e run, stay here
;;;;   M-RET run and add a cell below          C-c C-r run all cells in a fresh package
;;;;   C-n / C-p at the last / first line of a cell, and C-c C-n / C-c C-p, move between cells
;;;;   C-c C-a / C-c C-b add a code cell above / below, C-c C-e a commentary cell below   C-c ? lists the keys
;;;;   C-c C-d delete it (C-c C-y brings it back)
;;;;   C-c C-t make it code or commentary              C-c C-g set the language   C-c C-s name the cell
;;;;   C-c <up> / C-c <down> move the cell             C-c C-l clear its result, C-c C-o clear all results
;;;;   C-x C-s save
;;;; Shift-, Ctrl- and Meta-Return are told apart by terminals that report modified keys (:set kitty-keys on); Ghostty sends
;;;; all three alike without it, which the notebook reads as Shift-Return.

(in-package :cl)

(defvar *notebook-map* (make-keymap "notebook") "The notebook window's keys: key sequences bound to notebook command names.")

(defvar *current-notebook* nil "The notebook window whose cell is being run, so CELL-VALUE can find the other cells.")

(defvar *nb-defer-inline* nil "True while several cells are being run in a row: inline expressions are worked out once, at the end.")

(defstruct (nbw-cell (:conc-name nbx-) (:constructor %make-nbx) (:copier nil))
  cell buffer (obuf (make-obuf)) (count nil) (state nil) (ran-source nil) (values nil) (md-key nil) (md-rows nil) (elapsed nil))
;;; ELAPSED is the seconds the last run of the cell took, shown in its header; it is not saved.

(defclass notebook-window (window)
  ((cells :initform nil :accessor nb-cells)               ; list of NBW-CELLs
   (active :initform 0 :accessor nb-active)
   (ned :accessor nb-ned)                                  ; the private editor
   (path :initform nil :initarg :path :accessor nb-path)
   (pkg :initform nil :accessor nb-package)
   (counter :initform 0 :accessor nb-counter)
   (pending :initform nil :accessor nb-pending)            ; keys typed so far of a notebook key sequence
   (follow :initform t :accessor nb-follow)
   (dirty :initform nil :accessor nb-dirty)
   (graveyard :initform nil :accessor nb-graveyard)        ; the last deleted cell, for C-c C-y
   (shown :initform nil :accessor nb-shown)
   (hits :initform nil :accessor nb-hits)))                 ; (row x0 x1 presentation) of what is clickable, in screen cells              ; (index top height) per cell from the last draw

;;; ---- cells -------------------------------------------------------------------------------------------------------

(defun %nb-mode-for (lang)
  "The editor mode for code cells in LANG: its tool kit's mode where there is one, else fundamental."
  (let ((sym (intern (string-upcase (%string-concat lang "-mode")) (find-package "COMMON-LISP"))))
    (if (or (string= lang "lisp") (get sym 'mode-name)) sym 'fundamental-mode)))

(defun %nb-make-buffer (cell)
  (let ((b (make-buffer (if (eq (nbc-kind cell) :code) "cell" "text") (nbc-source cell))))
    (setf (buffer-mode b) (if (eq (nbc-kind cell) :markdown) 'text-mode (%nb-mode-for (nbc-lang cell))))
    b))

(defun %nb-wrap-cell (cell &optional dir)
  "A wrapper for CELL.  DIR is the directory of the notebook file: the pictures a saved result refers to are read from there."
  (let ((x (%make-nbx :cell cell :buffer (%nb-make-buffer cell))))
    (when (nbc-output cell)
      (let ((live (%nb-live-output (nbc-output cell) dir)))
        (setf (nbc-output cell) live)
        (nb-load-output (nbx-obuf x) live dir)
        (setf (nbx-state x) :saved)))
    x))

(defun nb-sync (x)
  "Copy the text of cell wrapper X's editor buffer into its cell."
  (setf (nbc-source (nbx-cell x)) (buffer-string (nbx-buffer x))))

(defun nb-cell-list (nb)
  "The notebook's cells (synchronised with their editors), ready for NOTEBOOK-STRING."
  (mapcar (lambda (x) (nb-sync x) (nbx-cell x)) (nb-cells nb)))

(defun nb-active-cell (nb) (nth (nb-active nb) (nb-cells nb)))

(defun %nb-modified-p (nb)
  (or (nb-dirty nb) (some (lambda (x) (buffer-modified (nbx-buffer x))) (nb-cells nb))))

(defmethod window-quit-warning ((nb notebook-window))
  (and (%nb-modified-p nb) "an unsaved notebook"))

(defun %nb-message (nb fmt &rest args) (apply #'ed-message* (nb-ned nb) fmt args))

(defun nb-select (nb n)
  "Make cell N the active cell."
  (let ((n (max 0 (min n (- (length (nb-cells nb)) 1)))))
    (setf (nb-active nb) n (nb-follow nb) t)
    (let ((x (nth n (nb-cells nb))))
      (when x
        (ed-switch-to-buffer (nb-ned nb) (nbx-buffer x))))
    n))

(defun nb-set-cells (nb cells)
  "Make CELLS (a list of NB-CELLs) the contents of notebook window NB."
  (setf (nb-cells nb) (let ((dir (and (nb-path nb) (path-directory (nb-path nb)))))
                       (mapcar (lambda (c) (%nb-wrap-cell c dir)) (or cells (list (make-code-cell "" "lisp"))))))
  (setf (nb-dirty nb) nil)
  (nb-select nb 0)
  nb)

(defmethod initialize-instance :after ((nb notebook-window) &rest args)
  (declare (ignore args))
  (setf (nb-ned nb) (make-instance 'editor-window))
  (setf (nb-package nb) (find-package "COMMON-LISP-USER"))
  (setf (window-title nb) (format nil "Notebook: ~A" (if (nb-path nb) (path-filename (nb-path nb)) "untitled")))
  (when (nb-path nb)
    (nb-set-cells nb (and (probe-file (nb-path nb)) (read-notebook (nb-path nb)))))
  (unless (nb-cells nb) (nb-set-cells nb nil)))

(defun open-notebook (wm &optional path)
  "Open a notebook window on the notebook file PATH (a new, empty one when PATH is nil or does not exist yet)."
  ;; remember the notebook by its absolute name: cells that build file names from NB-PATH then do not depend on where the session started
  (when (and path (> (length (setq path (%native-namestring path))) 0) (not (member (char path 0) '(#\/ #\~))))
    (setq path (%string-concat (%getcwd) "/" (if (and (> (length path) 1) (string= (subseq path 0 2) "./")) (subseq path 2) path))))
  (let ((nb (make-instance 'notebook-window :path path :x 3 :y 1 :w (max 50 (- (wm-cols wm) 6)) :h (max 10 (- (wm-area-height wm) 2)))))
    (wm-add-window wm nb)
    (setf (window-wm (nb-ned nb)) wm)
    nb))

(defun %nb-title (nb)
  (format nil "Notebook: ~A~A" (if (nb-path nb) (path-filename (nb-path nb)) "untitled") (if (%nb-modified-p nb) " *" "")))

;;; ---- running cells -----------------------------------------------------------------------------------------------

(defun %nb-obuf-text (ob)
  "The plain text held in output buffer OB (trailing blank lines dropped)."
  (let ((lines nil))
    (dolist (l (reverse (ob-rlines ob)))
      (setq lines (cons (apply #'%string-concat (mapcar #'%nb-seg-text (reverse (oline-rsegs l)))) lines)))
    (loop (if (and lines (= (length (car lines)) 0)) (setq lines (cdr lines)) (return)))
    (join-lines (reverse lines))))

(defun nb-cell-name (cell)
  "The name given to notebook cell CELL (the attribute name=... on its fence), or NIL."
  (dolist (w (%split-string (or (nbc-attrs cell) "") #\Space) nil)
    (when (and (> (length w) 5) (string= (subseq w 0 5) "name=")) (return (subseq w 5)))))

(defun nb-set-cell-name (cell name)
  "Give CELL the name NAME (a string without spaces), or remove its name when NAME is NIL or empty."
  (let* ((words (remove-if (lambda (w) (or (= (length w) 0) (and (> (length w) 4) (string= (subseq w 0 5) "name="))))
                           (%split-string (or (nbc-attrs cell) "") #\Space)))
         (all (if (and name (> (length name) 0)) (cons (%string-concat "name=" name) words) words)))
    (setf (nbc-attrs cell) (if all (%join-strings all " ") nil))
    name))

(defun %nb-name-valid-p (name)
  (and (> (length name) 0) (every (lambda (c) (or (alpha-char-p c) (digit-char-p c) (member c '(#\- #\_ #\. #\+ #\*)))) name)))

(defun %nb-wrapper-index (nb x) (position x (nb-cells nb)))

(defun cell-values (n)
  "The values of a notebook cell, as a list.  N is the number in the cell's header ([3]) or the cell's name (a keyword, symbol or
string, as in the fence attribute name=totals).  A cell named but not yet run in this session is run first.  Works inside a running
notebook cell."
  (let ((nb *current-notebook*))
    (unless nb (error "CELL-VALUES works only inside a notebook cell"))
    (if (integerp n)
        (let ((x (find-if (lambda (x) (and (eql (nbx-count x) n) (member (nbx-state x) '(:ok :stale)))) (nb-cells nb))))
          (unless x (error "No cell [~A] has been run in this session (run it first)" n))
          (nbx-values x))
        (let* ((name (string-downcase (if (symbolp n) (symbol-name n) (princ-to-string n))))
               (found (remove-if-not (lambda (x) (let ((nm (nb-cell-name (nbx-cell x)))) (and nm (string= (string-downcase nm) name))))
                                     (nb-cells nb))))
          (cond ((null found) (error "No cell is named ~A (name a cell with C-c C-s, or with name=~A on its fence)" name name))
                ((cdr found) (error "More than one cell is named ~A" name)))
          (let ((x (car found)))
            (cond ((member (nbx-state x) '(:ok :stale)) (nbx-values x))
                  ((eq (nbx-state x) :running) (error "The cell named ~A refers to itself, directly or through other cells" name))
                  (t (let ((state (nb-run-cell nb (%nb-wrapper-index nb x))))
                       (unless (eq state :ok) (error "The cell named ~A did not run successfully (its own result says why)" name))
                       (nbx-values x)))))))))

(defun cell-value (n)
  "The first value of a notebook cell, named by the number in its header or by its name: (+ (cell-value 1) 1), (cell-value :totals).
A named cell is run first if it has not run in this session."
  (car (cell-values n)))

(defparameter *notebook-runnable* '("lisp" "c" "pascal" "prolog" "forth" "fortran" "oberon" "asm" "wolfram")
  "The notebook languages whose cells can be run (the others can be written and saved).")

(defun %nb-runnable-p (lang) (member lang *notebook-runnable* :test #'string=))

(defun %nb-default-directory (nb)
  "The directory of notebook NB's file as a pathname (so relative file names in its cells are found beside the notebook, not in
the directory the session was started in), or NIL for a notebook with no file yet."
  (let ((path (nb-path nb)))
    (and path
         (let* ((dir (path-directory (%native-namestring path)))
                (dir (if (and (> (length dir) 1) (string= (subseq dir 0 2) "./")) (subseq dir 2) dir))
                (abs (if (and (> (length dir) 0) (char= (char dir 0) #\/)) dir (%string-concat (%getcwd) "/" dir))))
           (ignore-errors (pathname abs))))))

(defun %nb-capture (nb x body)
  "Run BODY (a function of the cell's output stream) with output, errors and *PACKAGE* set up for cell wrapper X, the
result pane cleared first.  An error is shown in the pane.  Returns the state, :OK or :ERROR (BODY may also return :ERROR)."
  (let* ((ob (nbx-obuf x)) (out (make-instance 'pane-stream :obuf ob)) (state :ok))
    (ob-clear ob)
    (setf (nbx-values x) nil)
    (handler-case
        (let ((*standard-output* out) (*error-output* out) (*standard-input* (make-string-input-stream ""))
              (*package* (nb-package nb)) (*wm* (or (window-wm nb) *wm*)) (*current-notebook* nb)
              (*default-pathname-defaults* (or (%nb-default-directory nb) *default-pathname-defaults*)))
          (when (eq (funcall body out) :error) (setq state :error))
          (setf (nb-package nb) *package*))
      (error (e)
        (unless (= 0 (ob-current-column ob)) (terpri out))
        (with-style (out :error) (format out "Error: ~A~%" e))
        (setq state :error)))
    state))

(defun %nb-note (out fmt &rest args)
  "A dim one-line note in a result pane."
  (unless (= 0 (ob-current-column (pane-stream-obuf out))) (terpri out))
  (with-style (out :dim) (apply #'format out fmt args) (terpri out)))

(defun %nb-eval-lisp (nb x)
  "Evaluate the forms in cell wrapper X's source, writing output and values to its result pane."
  (let ((text (nbc-source (nbx-cell x))) (pos 0))
    (%nb-capture nb x
      (lambda (out)
        (loop
          (let ((rest (string-left-trim '(#\Space #\Newline #\Tab) (subseq text pos))))
            (when (= (length rest) 0) (return))
            (setq pos (- (length text) (length rest)))
            (multiple-value-bind (form p) (%read-from-string text pos)
              (when (eq form (%eof-object)) (return))
              (setq pos p)
              (let ((vals (multiple-value-list (eval form))))
                (setf (nbx-values x) vals)
                (unless (= 0 (ob-current-column (nbx-obuf x))) (terpri out))
                (setq *** ** ** * * (car vals))
                (dolist (v vals) (setq *result-history* (cons v *result-history*)))
                ;; a cell with results=asis shows only what it prints: its values are not echoed
                (unless (eq (nb-cell-results (nbx-cell x)) :asis)
                  (if (null vals)
                      (with-style (out :dim) (format out "; No values~%"))
                      (dolist (v vals)
                        (with-style (out :value)
                          ;; a picture is its own result: no "=> " beside its first row
                          (if (or (graph-p v) (ggplot-p v) (image-p v))
                              (progn (present v :stream out) (terpri out))
                              (%show-value v out))))))))))))))

(defun %nb-names-string (names)
  (format nil "~{~A~^, ~}" (mapcar (lambda (n) (string-downcase (princ-to-string n))) names)))

(defun %nb-value-line (out text)
  "Show TEXT as the value of a cell, the way Lisp values are shown."
  (unless (= 0 (ob-current-column (pane-stream-obuf out))) (terpri out))
  (with-style (out :value) (write-string "=> " out) (write-string text out) (terpri out)))

(defun %nb-eval-c (nb x)
  "Run cell X's C text like a Lisp cell: definitions are compiled into the world, statements are run in order, and the value
of the last one, if it is an expression, is shown.  A cell that defines `main' runs it last."
  (let ((chunks (%nb-c-chunks (nbc-source (nbx-cell x)))))
    (%nb-capture nb x
      (lambda (out)
        (let ((names nil) (pending nil) (n (length chunks)) (i 0) (statements 0))
          (flet ((flush ()
                   (when pending
                     (let ((src (%join-strings (reverse pending) (string #\Newline))))
                       (setq pending nil)
                       (multiple-value-bind (ns errors warnings)
                           (c-compile-string src :package *c-default-package* :warnings-key "notebook cell")
                         (when errors (error "~A" (%c-errors-string errors)))
                         (when warnings (%nb-note out "~A" (%c-errors-string warnings)))
                         (setq names (append names ns)))))))
            (dolist (ch chunks)
              (setq i (+ i 1))
              (if (eq (car ch) :decl)
                  (setq pending (cons (cdr ch) pending))
                  (progn
                    (flush)
                    (setq statements (+ statements 1))
                    (multiple-value-bind (value type text) (c-eval (cdr ch))
                      (declare (ignore type))
                      (when (and (= i n) text)
                        (setf (nbx-values x) (list value))
                        (%nb-value-line out text))))))
            (flush))
          (cond ((find-if (lambda (nm) (string-equal (symbol-name nm) "main")) names)
                 (let ((status (c-execute :input (make-string-input-stream ""))))
                   (when (and (integerp status) (/= status 0)) (%nb-note out "; exit status ~D" status))))
                ((and (= statements 0) (null chunks)) (%nb-note out "; nothing to run"))
                ((= statements 0) (%nb-note out "; defined ~A" (if names (%nb-names-string names) "declarations"))))
          nil)))))

(defun %nb-pascal-compile (source)
  "Compile the Pascal SOURCE (a program): (values program-symbol errors-string)."
  (multiple-value-bind (names errors) (pascal-compile-string source :package "PASCAL-USER" :warnings-key "notebook cell")
    (if errors
        (values nil (%pascal-errors-string errors))
        (values (find-if (lambda (n) (gethash (%string-concat (package-name (symbol-package n)) ":" (symbol-name n)) *pascal-programs*)) names)
                nil))))

(defun %nb-pascal-prelude (nb x)
  "The declarations of the Pascal cells above cell wrapper X, which a cell can use: their procedures, functions, types, constants
and variables (variables start afresh at each run)."
  (let ((acc nil))
    (dolist (y (nb-cells nb))
      (when (eq y x) (return))
      (when (and (eq (nbc-kind (nbx-cell y)) :code) (string= (nbc-lang (nbx-cell y)) "pascal"))
        (multiple-value-bind (kind decls) (%nb-pas-split (buffer-string (nbx-buffer y)))
          (unless (eq kind :program) (setq acc (cons decls acc))))))
    (join-lines (reverse acc))))

(defun %nb-pascal-run-source (source)
  "Compile and run the Pascal program SOURCE, signalling its errors."
  (multiple-value-bind (prog errors) (%nb-pascal-compile source)
    (when errors (error "~A" errors))
    (unless prog (error "The Pascal text has no main program"))
    (pascal-execute prog :input (make-string-input-stream ""))))

(defun %nb-pascal-expression-p (last)
  "True if the Pascal statement text LAST might be an expression whose value can be shown."
  (let ((tv (%nb-pas-tokens last)))
    (and (> (length tv) 0)
         (not (%nb-tok-word-p tv 0 "if" "for" "while" "repeat" "case" "with" "goto" "begin" "exit" "break" "continue"))
         (not (find-if (lambda (tk) (and (eq (first tk) :sym) (string= (second tk) ":="))) tv)))))

(defun %nb-eval-pascal (nb x)
  "Run cell X's Pascal text like a Lisp cell: a program or unit is compiled and run; otherwise the declarations (and those of the
Pascal cells above) are put in front of the statements, which become the body of a generated program, and a final expression
shows its value."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (multiple-value-bind (kind decls rest) (%nb-pas-split text)
          (if (eq kind :program)
              (multiple-value-bind (prog errors) (%nb-pascal-compile text)
                (when errors (error "~A" errors))
                (if prog
                    (pascal-execute prog :input (make-string-input-stream ""))
                    (%nb-note out "; defined ~A" (%nb-names-string (%nb-pas-routine-names text)))))
              (let ((head (format nil "program nbcell;~%~A~%~A~%" (%nb-pascal-prelude nb x) decls)))
                (case kind
                  (:none (%nb-pascal-run-source (format nil "~Abegin~%end.~%" head))
                         (let ((names (%nb-pas-routine-names decls)))
                           (%nb-note out "; ~A" (if names (format nil "defined ~A" (%nb-names-string names)) "declared"))))
                  (:block (%nb-pascal-run-source (format nil "~A~A~%" head (let ((r (string-right-trim '(#\Space #\Newline #\Tab) rest)))
                                                                          (if (and (> (length r) 0) (char= (char r (- (length r) 1)) #\.)) r (%string-concat r "."))))))
                  (t (multiple-value-bind (before last) (%nb-pas-split-last rest)
                       (let ((shown nil))
                         (when (%nb-pascal-expression-p last)
                           (multiple-value-bind (prog errors)
                               ;; a number is written with width 1 (else Pascal pads it); a string would be cut short by it
                               (%nb-pascal-compile (format nil "~Abegin~%~A~%writeln('=> ', (~A)~A)~%end.~%" head before last
                                                           (if (%nb-pascal-compile (format nil "~Abegin~%~A~%if ((~A) / 1) = 0 then begin end~%end.~%" head before last))
                                                               ":1" "")))
                             (when (and prog (not errors))
                               (pascal-execute prog :input (make-string-input-stream ""))
                               (setq shown t))))
                         (unless shown
                           (%nb-pascal-run-source (format nil "~Abegin~%~A~%end.~%" head rest)))))))))
          nil)))))

(defun %nb-prolog-split (text)
  "Split Prolog cell TEXT into (values clause-text queries): a statement starting with ?- (up to the line that ends with a full
stop) is a query to run, everything else is consulted."
  (let ((clauses nil) (queries nil) (cur nil))
    (dolist (line (split-lines text))
      (let ((tr (string-trim '(#\Space #\Tab #\Return) line)))
        (cond (cur (setq cur (cons line cur))
                   (when (and (> (length tr) 0) (char= (char tr (- (length tr) 1)) #\.))
                     (setq queries (cons (join-lines (reverse cur)) queries) cur nil)))
              ((and (>= (length tr) 2) (string= (subseq tr 0 2) "?-"))
               (let ((rest (subseq tr 2)))
                 (if (and (> (length rest) 0) (char= (char rest (- (length rest) 1)) #\.))
                     (setq queries (cons rest queries))
                     (setq cur (list rest)))))
              (t (setq clauses (cons line clauses))))))
    (when cur (setq queries (cons (join-lines (reverse cur)) queries)))
    (values (join-lines (reverse clauses)) (reverse queries))))

(defun %nb-eval-prolog (nb x)
  "Consult the clauses of cell X's Prolog text, then run each ?- query, printing its answers (at most 50)."
  (let ((text (nbc-source (nbx-cell x))))
    (%nb-capture nb x
      (lambda (out)
        (multiple-value-bind (clause-text queries) (%nb-prolog-split text)
          (let ((state :ok))
            (when (> (length (string-trim '(#\Space #\Newline #\Tab #\Return) clause-text)) 0)
              (multiple-value-bind (count warnings) (pl-consult-string clause-text :source "notebook")
                (dolist (w warnings)
                  (let ((err (eq (plwarning-kind w) :error)))
                    (when err (setq state :error))
                    (with-style (out (if err :error :dim))
                      (format out "~A: line ~A: ~A~%" (if err "Error" "Warning") (plwarning-line w) (plwarning-message w)))))
                (when (and (> count 0) (null queries)) (%nb-note out "% ~D clause~:P" count))))
            (dolist (q queries)
              (%nb-note out "?- ~A" (string-trim '(#\Space #\Newline) q))
              (handler-case
                  (multiple-value-bind (term varinfo) (pl-parse-string q)
                    (let ((n 0))
                      (pl-do-solutions term
                                       (lambda ()
                                         (setq n (+ n 1))
                                         (let ((a (%pl-answer-string varinfo))) (format out "~A~%" (if (string= a "") "true" a)))
                                         (and (>= n 50) :stop)))
                      (when (= n 0) (format out "false~%"))
                      (when (>= n 50) (%nb-note out "; stopped after 50 answers"))))
                (pl-error (c) (with-style (out :error) (format out "ERROR: ~A~%" (pl-error-message (pl-error-ball c)))) (setq state :error))))
            state))))))

(defun %nb-eval (nb x)
  "Run cell wrapper X in its language; returns :OK or :ERROR."
  (let ((lang (nbc-lang (nbx-cell x))))
    (cond ((string= lang "lisp") (%nb-eval-lisp nb x))
          ((string= lang "c") (%nb-eval-c nb x))
          ((string= lang "pascal") (%nb-eval-pascal nb x))
          ((string= lang "prolog") (%nb-eval-prolog nb x))
          ((string= lang "forth") (%nb-eval-forth nb x))
          ((string= lang "fortran") (%nb-eval-fortran nb x))
          ((string= lang "oberon") (%nb-eval-oberon nb x))
          ((string= lang "asm") (%nb-eval-asm nb x))
          ((string= lang "wolfram") (%nb-eval-wolfram nb x)))))

;;; ---- stopping a cell -----------------------------------------------------------------------------------------------
;;; A cell is run on the window system's own process, so the window cannot read keys while it runs.  On a terminal, a second process
;;; therefore watches the keyboard for the whole of the run, and C-g makes the cell's process signal NB-INTERRUPTED, which ends the
;;; cell as an error ("Interrupted") like any other.  Other keys typed while a cell runs are dropped (a resize is kept).

(define-condition nb-interrupted (error) () (:report (lambda (c s) (declare (ignore c)) (write-string "Interrupted" s))))

(defvar *nb-run-process* nil "The process that is running a notebook cell, while one is (what NB-STOP interrupts).")
(defvar *nb-pending-resize* nil "A terminal resize event that arrived while a cell was running, handled when it finishes.")

(defun nb-stop ()
  "Stop the notebook cell that is running, if any: it ends with the error Interrupted.  Returns true if there was one."
  (let ((p *nb-run-process*))
    (when (and p (process-active-p p))
      (process-interrupt p (lambda () (error 'nb-interrupted)))
      t)))

(defun %nb-stop-key-p (ev)
  (and (consp ev) (eq (car ev) :key)
       (let ((k (normalize-key (cadr ev) (caddr ev)))) (and (eql (key-code k) 103) (/= 0 (logand (key-mods k) +ctrl+))))))

(defun %nb-watch-keyboard (flag)
  "The watcher's body: until FLAG (a cons whose car is set when the cell is done), read terminal events; C-g stops the cell (NB-STOP)."
  (loop
    (when (car flag) (return))
    (let ((ev (%term-read-event 25)))
      (cond ((null ev))
            ((%nb-stop-key-p ev) (setf (car flag) t) (ignore-errors (nb-stop)) (return))
            ((eq (car ev) :resize) (setq *nb-pending-resize* ev))))))

(defun %nb-with-stop (thunk)
  "Call THUNK, the evaluation of a cell, with C-g able to stop it: on a terminal a watcher process is running meanwhile.  The cell's
process is remembered in *NB-RUN-PROCESS* (set, not bound: special bindings are private to a process, and the watcher and NB-STOP
must see it); a terminal resize that arrives meanwhile is handled afterwards."
  (let* ((me (current-process)) (flag (list nil)) (watcher nil) (before *nb-run-process*))
    (setq *nb-run-process* me)
    (when *wm-live*
      (setq watcher (process-run-function "Notebook stop key" #'%nb-watch-keyboard flag)))
    (multiple-value-prog1
        (unwind-protect (funcall thunk)
          (setf (car flag) t)
          (when watcher (ignore-errors (process-join watcher 1)))
          (setq *nb-run-process* before))
      (when *nb-pending-resize*
        (let ((ev *nb-pending-resize*))
          (setq *nb-pending-resize* nil)
          (when *wm* (wm-handle-event *wm* ev)))))))

(defun %nb-seconds-text (seconds)
  (cond ((null seconds) "")
        ((< seconds 0.0095) "<10 ms")
        ((< seconds 1) (format nil "~D ms" (round (* 1000 seconds))))
        ((< seconds 100) (format nil "~,1F s" seconds))
        (t (format nil "~D s" (round seconds)))))

(defun nb-run-cell (nb &optional (n (nb-active nb)))
  "Run cell N (a code cell) and keep its result with it.  Returns the cell's state (:ok, :error) or NIL if it was not run."
  (let ((x (nth n (nb-cells nb))))
    (cond ((null x) nil)
          ((eq (nbc-kind (nbx-cell x)) :markdown) (%nb-message nb "Commentary cells are not run") nil)
          (t (nb-sync x)
             (let ((c (nbx-cell x)))
               (cond ((not (%nb-runnable-p (nbc-lang c)))
                      (%nb-message nb "No evaluator for ~A cells yet (they can be written and saved)" (nbc-lang c)) nil)
                     ((not (nb-cell-eval-p c))
                      (%nb-message nb "This cell has eval=false: it is not run") nil)
                     (t (let ((changed (and (nbx-ran-source x) (string/= (nbx-ran-source x) (nbc-source c)))))
                          (let* ((t0 (get-internal-real-time))
                                 (state (let ((prior (nbx-state x)))
                                          (setf (nbx-state x) :running)
                                          (unwind-protect (%nb-with-stop (lambda () (%nb-eval nb x)))
                                            (when (eq (nbx-state x) :running) (setf (nbx-state x) prior))))))
                            (when (eq state :ok) (nb-add-views nb x))            ; fig.views: more views of a 3-D result
                            (setf (nbx-elapsed x) (/ (- (get-internal-real-time) t0) (float internal-time-units-per-second)))
                            (setf (nbx-state x) state (nbx-count x) (setf (nb-counter nb) (+ 1 (nb-counter nb)))
                                  (nbx-ran-source x) (nbc-source c)
                                  (nbc-output c) (let ((s (%nb-obuf-text (nbx-obuf x)))) (if (string= s "") nil s))
                                  (nb-dirty nb) t)
                            ;; a changed cell can make the results of the cells after it out of date
                            (when changed
                              (dolist (y (nthcdr (+ n 1) (nb-cells nb)))
                                (when (member (nbx-state y) '(:ok :error)) (setf (nbx-state y) :stale))))
                            (unless (or *current-notebook* *nb-defer-inline*) (nb-update-inline nb))
                            state)))))))))

(defun %nb-run-all-1 (nb)
  "Run every code cell in order in a fresh package; stops at the first error."
  (let* ((name (format nil "NOTEBOOK-~D" (+ 1 (nb-counter nb))))
         (cl-user (find-package "COMMON-LISP-USER")))
    (setf (nb-package nb) (or (ignore-errors (make-package name :use (package-use-list cl-user))) cl-user))
    (dolist (x (nb-cells nb)) (setf (nbx-ran-source x) nil))
    (nb-wl-reset nb)                                  ; Wolfram cells start again from nothing, as the fresh package does for Lisp
    (let ((i 0) (ran 0))
      (dolist (x (nb-cells nb))
        (when (eq (nbc-kind (nbx-cell x)) :markdown) (%nb-inline-cell nb x))
        (when (and (eq (nbc-kind (nbx-cell x)) :code) (%nb-runnable-p (nbc-lang (nbx-cell x))) (nb-cell-eval-p (nbx-cell x)))
          (let ((s (nb-run-cell nb i)))
            (setq ran (+ ran 1))
            (when (eq s :error) (nb-select nb i) (%nb-message nb "Stopped at an error in cell ~D" (+ i 1)) (return-from %nb-run-all-1 nil))))
        (setq i (+ i 1)))
      (%nb-message nb "Ran ~D cell~:P in package ~A" ran name)
      ran)))

(defun %nb-inline-string (v)
  "The text an inline expression's value V is shown as: strings as they are, NIL as NA, floats to seven significant digits."
  (cond ((null v) "NA")
        ((stringp v) v)
        ((integerp v) (format nil "~D" v))
        ((realp v)
         (let ((x (float v)))
           (cond ((= x 0.0) "0")
                 ((or (< (abs x) 1e-4) (>= (abs x) 1e15)) (%scientific-number x 6))
                 (t (let* ((e (floor (/ (log (abs x)) (log 10.0)))) (d (max 0 (min 15 (- 6 e)))) (s (%fixed-number x d)))
                      (if (find #\. s)
                          (let ((end (length s))) (loop (if (char= (char s (- end 1)) #\0) (setq end (- end 1)) (return)))
                            (when (char= (char s (- end 1)) #\.) (setq end (- end 1)))
                            (subseq s 0 end))
                          s))))))
        (t (princ-to-string v))))

(defun %nb-eval-inline (nb expr)
  "Evaluate the inline expression text EXPR in notebook NB's package and return its value as text; an error becomes [error: ...]."
  (handler-case
      (let ((*package* (nb-package nb)) (*current-notebook* nb) (*wm* (or (window-wm nb) *wm*)) (*standard-output* (make-string-output-stream))
            (*default-pathname-defaults* (or (%nb-default-directory nb) *default-pathname-defaults*)))
        (multiple-value-bind (form p) (%read-from-string expr 0)
          (declare (ignore p))
          (if (eq form (%eof-object)) "" (%nb-inline-string (eval form)))))
    (error (e) (let ((m (princ-to-string e))) (format nil "[error: ~A]" (if (> (length m) 100) (%string-concat (subseq m 0 100) "...") m))))))

(defun %nb-inline-cell (nb x &optional retry)
  "Work out the inline expressions of the cell wrapper X if it is commentary; returns how many it had.  With RETRY, the values that
came out without an error the last time (for the same text) are kept and only the failed ones are worked out again."
  (let ((c (nbx-cell x)) (n 0))
    (when (eq (nbc-kind c) :markdown)
      (nb-sync x)
      (if (search "`r " (nbc-source c))
          (let* ((old (and retry (nbc-rendered c) (string= (first (nbc-rendered c)) (nbc-source c)) (third (nbc-rendered c)))) (k 0) (vals nil))
            (multiple-value-bind (text count)
                (nb-expand-inline (nbc-source c)
                                  (lambda (e)
                                    (let* ((prev (nth k old))
                                           (v (if (and prev (not (eql 0 (search "[error:" prev)))) prev (%nb-eval-inline nb e))))
                                      (setq k (+ k 1) vals (cons v vals))
                                      v)))
              (setf (nbc-rendered c) (if (> count 0) (list (nbc-source c) text (reverse vals)) nil))
              (setq n count)))
          (setf (nbc-rendered c) nil)))
    n))

(defun nb-update-inline (nb &optional only-failed)
  "Work out the inline expressions (`r expr`) of every commentary cell of notebook NB, in its package as the cells have left it, and keep the
text for showing and exporting.  With ONLY-FAILED, only the cells that show an error from an earlier try are done again.  Returns the number of expressions."
  (let ((n 0))
    (dolist (x (nb-cells nb))
      (when (or (not only-failed)
                (let ((r (nbc-rendered (nbx-cell x)))) (and r (search "[error:" (second r)))))
        (setq n (+ n (%nb-inline-cell nb x only-failed)))))
    n))

(defun nb-run-all (nb)
  "Run every code cell in order in a fresh package (cells with eval=false are skipped); stops at the first error.  The inline
expressions of each commentary cell are worked out as the run passes it, so they see the notebook as it was at that point (as when R
Markdown is knitted); one that fails is tried again at the end, in case it refers to a later cell."
  (let ((result (let ((*nb-defer-inline* t) (gg::*gg-default-size* nil)) (%nb-run-all-1 nb))))
    (nb-update-inline nb t)          ; commentary was done in order, as it is knitted; what failed may refer to a later cell
    result))

(defun %nb-shown-text (x)
  "The text drawn for the inactive cell wrapper X: for commentary, with its inline expressions' values if they were worked out."
  (let ((src (buffer-string (nbx-buffer x))) (r (nbc-rendered (nbx-cell x))))
    (if (and r (eq (nbc-kind (nbx-cell x)) :markdown) (string= (first r) src)) (second r) src)))

;;; ---- drawing -----------------------------------------------------------------------------------------------------

(defun %nb-wrap (text width)
  "TEXT split into display lines at most WIDTH columns wide."
  (let ((rows nil))
    (dolist (line (split-lines text))
      (if (= (length line) 0)
          (setq rows (cons "" rows))
          (let ((pos 0))
            (loop (when (>= pos (length line)) (return))
                  (let ((end (utf8-prefix-end line pos (max 1 width))))
                    (setq rows (cons (subseq line pos end) rows) pos end))))))
    (nreverse rows)))

(defun %nb-render-markdown (text out)
  "Write the Markdown TEXT to pane stream OUT as the document viewer would show it (headings bold, lists, code, tables)."
  (dolist (n (markdown->nodes text))
    (case (car n)
      (:h (terpri out)
       (with-style (out :bold) (render-inlines (cddr n) out))
       (terpri out)
       (when (<= (cadr n) 2)
         (with-style (out :dim) (format out "~A~%" (make-string (min 50 (max 3 (length (inline-text (cddr n))))) (if (= (cadr n) 1) #\= #\-))))))
      (:p (terpri out) (render-inlines (cdr n) out) (terpri out))
      (:example (terpri out)
       (with-style (out :value) (dolist (l (split-lines (cadr n))) (format out "    ~A~%" l))))
      (:ul (terpri out) (dolist (item (cdr n)) (write-string "  * " out) (render-inlines item out) (terpri out)))
      (:ol (terpri out) (let ((i 0)) (dolist (item (cdr n)) (setq i (+ i 1)) (format out " ~D. " i) (render-inlines item out) (terpri out))))
      (:table (terpri out)
       (let ((first t)) (dolist (l (%table-lines (cdr n))) (with-style (out (if first :bold :normal)) (format out "  ~A~%" l)) (setq first nil))))
      (t nil))))

(defun %nb-markdown-rows (x text width)
  "Display rows for the rendered Markdown TEXT of cell wrapper X, cached until the text or the width changes."
  (let ((key (cons width text)))
    (unless (equal (nbx-md-key x) key)
      (let* ((ob (make-obuf)) (out (make-instance 'pane-stream :obuf ob)))
        (%nb-render-markdown text out)
        (let ((rows (coerce (ob-layout ob (max 1 width) 400 t) 'list)))
          (loop (if (and rows (null (car rows))) (setq rows (cdr rows)) (return)))
          (loop (if (and rows (null (car (last rows)))) (setq rows (butlast rows)) (return)))
          (setf (nbx-md-key x) key
                (nbx-md-rows x) (mapcar (lambda (row) (mapcar (lambda (ch) (list (first ch) (second ch) (third ch) (+ 2 (fourth ch)))) row)) rows)))))
    (nbx-md-rows x)))

(defun %nb-static-rows (x text width kind)
  "Display rows (lists of chunks) for the text of inactive cell wrapper X."
  (cond ((= (length (string-trim '(#\Space #\Newline #\Tab) text)) 0)
         (list (list (list (if (eq kind :markdown) "(empty commentary)" "") :dim nil 2))))
        ((eq kind :markdown) (%nb-markdown-rows x text (- width 2)))
        (t (mapcar (lambda (l) (list (list l :normal nil 2))) (%nb-wrap text width)))))

(defun %nb-header-text (x index)
  (let ((c (nbx-cell x)))
    (if (eq (nbc-kind c) :markdown)
        (format nil "text")
        (format nil "[~A] ~A~A~A~A" (if (nbx-count x) (nbx-count x) " ") (nbc-lang c)
                (let ((nm (nb-cell-name c))) (if nm (format nil "  name: ~A" nm) ""))
                (case (nbx-state x) (:stale "   (stale)") (:error "   (error)") (:saved "   (saved)") (t ""))
                (if (nbx-elapsed x) (format nil "   ~A" (%nb-seconds-text (nbx-elapsed x))) "")))))

(defun %nb-result-rows (x width)
  (let ((ob (nbx-obuf x)))
    (if (and (= (ob-count ob) 1) (null (oline-rsegs (car (ob-rlines ob)))))
        nil
        (let* ((rows (coerce (ob-layout ob (max 1 (- width 2)) 60 nil) 'list)))
          (loop (if (and rows (null (car (last rows)))) (setq rows (butlast rows)) (return)))
          (mapcar (lambda (row) (mapcar (lambda (ch) (list (first ch) (second ch) (third ch) (+ 2 (fourth ch)))) row)) rows)))))

(defvar *nb-hits* nil "While a notebook is drawn: the (row x0 x1 presentation) entries of the clickable text so far.")

(defun %nb-draw-row (screen y ix iw row)
  (dolist (ch row)
    (let ((col (fourth ch)))
      (when (and (< col iw) (third ch))
        (setq *nb-hits* (cons (list y (+ ix col) (+ ix col (min (utf8-length (first ch)) (- iw col))) (third ch)) *nb-hits*)))
      (when (< col iw)
        (if (and (consp (second ch)) (eq (car (second ch)) :image))
            (draw-image-chunk screen y (+ ix col) (first ch) (cadr (second ch)) (caddr (second ch)) (tc :bg))
            (multiple-value-bind (fg bg attr) (%style-colors (second ch) nil)
              (screen-draw-string screen y (+ ix col) (first ch) fg bg attr 0 (utf8-prefix-end (first ch) 0 (- iw col)))))))))

(defun %nb-editor-height (nb x ih)
  (declare (ignore nb))
  (max 1 (min (buf-nlines (nbx-buffer x)) 20 (max 1 (- ih 3)))))

(defmethod window-draw-content ((nb notebook-window) screen ix iy iw ih focused)
  (setf (window-title nb) (%nb-title nb))
  (let ((ned (nb-ned nb)))
    (setf (window-wm ned) (window-wm nb))
    (when (and (> iw 4) (> ih 3))
      (let* ((view-h (- ih 1)) (blocks nil) (top 0) (i 0))
        ;; lay the cells out: (index top head-height body-height result-rows body-rows)
        (dolist (x (nb-cells nb))
          (let* ((active (= i (nb-active nb))) (c (nbx-cell x))
                 (head (if (or active (eq (nbc-kind c) :code)) 1 0))
                 (body-rows (if active nil (%nb-static-rows x (%nb-shown-text x) (- iw 2) (nbc-kind c))))
                 (body-h (if active (%nb-editor-height nb x view-h) (length body-rows)))
                 (results (%nb-result-rows x iw)))
            (setq blocks (cons (list i top head body-h results body-rows) blocks))
            (setq top (+ top head body-h (length results) 1) i (+ i 1))))
        (setq blocks (nreverse blocks))
        (setf (window-content-height nb) top)
        ;; keep the active cell's header and editor on screen
        (let ((ab (nth (nb-active nb) blocks)))
          (when (and ab (nb-follow nb))
            (let ((a-top (second ab)) (a-bot (+ (second ab) (third ab) (fourth ab))))
              (cond ((< a-top (window-scroll nb)) (setf (window-scroll nb) a-top))
                    ((> a-bot (+ (window-scroll nb) view-h)) (setf (window-scroll nb) (max 0 (- a-bot view-h))))))))
        (setf (window-scroll nb) (max 0 (min (window-scroll nb) (max 0 (- top view-h)))))
        (setf (nb-shown nb) nil)
        (setq *nb-hits* nil)
        (let ((scroll (window-scroll nb)) (cursor nil))
          (dolist (b blocks)
            (destructuring-bind (index btop head body-h results body-rows) b
              (let* ((x (nth index (nb-cells nb))) (active (= index (nb-active nb))) (y0 (- btop scroll)))
                (setf (nb-shown nb) (cons (list index btop (+ head body-h (length results))) (nb-shown nb)))
                ;; gutter bar for the active cell
                (when active
                  (dotimes (k (+ head body-h (length results)))
                    (let ((yy (+ y0 k)))
                      (when (and (>= yy 0) (< yy view-h))
                        (screen-draw-string screen (+ iy yy) ix (%utf8-encode #x258E) (tc :prompt) (tc :bg) 0)))))
                (when (= head 1)
                  (when (and (>= y0 0) (< y0 view-h))
                    (let ((text (%nb-header-text x index)))
                      (screen-draw-string screen (+ iy y0) (+ ix 2) text (if active (tc :prompt) (tc :dim)) (tc :bg) (if active +bold+ 0)
                                          0 (utf8-prefix-end text 0 (- iw 2))))))
                (if active
                    (when (and (>= (+ y0 head) 0) (<= (+ y0 head body-h) view-h))
                      (let ((*draw-view-mode-line* nil))
                        (draw-view ned (ed-selected ned) screen (+ ix 2) (+ iy y0 head) (- iw 2) body-h ix iy focused))
                      (when (window-cursor ned) (setq cursor (window-cursor ned))))
                    (let ((k 0))
                      (dolist (row body-rows)
                        (let ((yy (+ y0 head k)))
                          (when (and (>= yy 0) (< yy view-h)) (%nb-draw-row screen (+ iy yy) ix iw row)))
                        (setq k (+ k 1)))))
                (let ((k 0))
                  (dolist (row results)
                    (let ((yy (+ y0 head body-h k)))
                      (when (and (>= yy 0) (< yy view-h)) (%nb-draw-row screen (+ iy yy) ix iw row)))
                    (setq k (+ k 1)))))))
          (setf (nb-shown nb) (nreverse (nb-shown nb)) (nb-hits nb) *nb-hits*)
          (setf (window-cursor nb) (and focused (not (ed-minibuf ned)) cursor)))
        ;; echo area / minibuffer, as in the editor
        (let ((y (+ iy ih -1)))
          (multiple-value-bind (text hs he) (%echo-text ned)
            (let ((idle (= (length text) 0)))
              (when idle (setq text (nb-hint-line nb)))
              (let ((end (utf8-prefix-end text 0 iw)))
                (screen-draw-string screen y ix text (if idle (tc :dim) (tc :fg)) (tc :bg) 0 0 end)
                (when (and hs (< hs end))
                  (screen-draw-string screen y (+ ix (utf8-length (subseq text 0 hs))) text (tc :link) (tc :bg) +bold+ hs (min he end))))))
          (when (and focused (ed-minibuf ned))
            (let ((mb (ed-minibuf ned)))
              (setf (window-cursor nb)
                    (cons y (+ ix (min (- iw 1) (utf8-length (%string-concat (mb-prompt mb) (subseq (mb-input mb) 0 (mb-pos mb))))))))))))))
  nil)

(defmethod window-scroll-by ((nb notebook-window) n)
  (setf (nb-follow nb) nil (window-scroll nb) (max 0 (- (window-scroll nb) n))))

(defmethod window-package ((nb notebook-window)) (nb-package nb))

;;; ---- the mouse ---------------------------------------------------------------------------------------------------

(defun %nb-block-at (nb ly)
  "The (index top height) entry of the cell shown at content row LY, or NIL."
  (let ((row (+ ly (window-scroll nb))))
    (dolist (e (nb-shown nb) nil)
      (when (and (>= row (second e)) (< row (+ (second e) (third e)))) (return e)))))

(defun %nb-pres-at (nb lx ly)
  "The presentation shown at content position LX,LY, or NIL."
  (multiple-value-bind (ix iy) (window-inner nb)
    (let ((x (+ ix lx)) (y (+ iy ly)))
      (dolist (h (nb-hits nb) nil)
        (when (and (= (first h) y) (>= x (second h)) (< x (third h))) (return (fourth h)))))))

(defun %nb-run-pcmd (nb cmd obj)
  "Run presentation command CMD on OBJ for notebook NB (what it prints is dropped; it may open windows)."
  (let ((*wm* (or (window-wm nb) *wm*)) (*standard-output* (make-string-output-stream)))
    (handler-case (funcall (pcmd-fn cmd) obj)
      (error (e) (%nb-message nb "~A: ~A" (pcmd-label cmd) e)))))

(defmethod window-hover-doc ((nb notebook-window) lx ly)
  (let ((p (%nb-pres-at nb lx ly))) (and p (presentation-doc p))))

(defmethod window-mouse ((nb notebook-window) kind lx ly button mods)
  (let ((e (%nb-block-at nb ly)) (p (and (eq kind :press) (not (ed-minibuf (nb-ned nb))) (%nb-pres-at nb lx ly))))
    (when (and e (eq kind :press))
      (unless (= (first e) (nb-active nb)) (nb-select nb (first e)) (setf (nb-follow nb) nil)))
    (cond (p                                                    ; a click on a result: what it is can be looked at
           (cond ((eql button 0) (let ((c (default-pcommand (pres-type p)))) (when c (%nb-run-pcmd nb c (pres-object p)))))
                 ((eql button 2)
                  (let ((cmds (applicable-pcommands (pres-type p))) (wm (window-wm nb)))
                    (when (and cmds wm)
                      (wm-popup-menu wm (mapcar (lambda (c) (cons (pcmd-label c) c)) cmds)
                                     (+ (window-x nb) lx 1) (+ (window-y nb) ly 1)
                                     (lambda (c) (%nb-run-pcmd nb c (pres-object p)))
                                     :title (string-downcase (symbol-name (pres-type p)))))))))
          ((and e (= (first e) (nb-active nb)) (not (ed-minibuf (nb-ned nb))))
           (window-mouse (nb-ned nb) kind lx ly button mods))))
  t)

;;; ---- commands ----------------------------------------------------------------------------------------------------

(defmacro defnbcmd (name (nb) &body body)
  "Define the notebook command NAME, a function of the notebook window NB, that keys in *NOTEBOOK-MAP* can run."
  `(progn (setf (get ',name 'nb-command) (lambda (,nb) (declare (ignorable ,nb)) ,@body)) ',name))

(defun nb-insert-cell (nb n kind)
  "Insert an empty cell of KIND (:code or :markdown) at position N and select it."
  (let ((n (max 0 (min n (length (nb-cells nb)))))
        (x (%nb-wrap-cell (if (eq kind :code) (make-code-cell "" "lisp") (make-markdown-cell "")))))
    (setf (nb-cells nb) (append (subseq (nb-cells nb) 0 n) (list x) (nthcdr n (nb-cells nb))) (nb-dirty nb) t)
    (nb-select nb n)))

(defun nb-hint-line (nb)
  "The line of key hints shown in the echo area when nothing else is being said, for the active cell's kind."
  (if (eq (nbc-kind (nbx-cell (nb-active-cell nb))) :markdown)
      "C-c ? help   S-RET next   C-c C-t make it code   C-c C-b code cell below"
      "C-c ? help  S-RET run+next  C-c C-b/e new cell  C-c C-t switch  C-c C-w export"))

(defparameter *notebook-help*
  '("Notebook keys" ""
    "Running"
    "  S-RET                 run the cell and go to the next (adds one at the end)"
    "  C-RET, C-c C-c        run the cell, stay        (C-M-x and C-x C-e do the same)"
    "  M-RET                 run the cell and add a code cell below"
    "  C-c C-r               run every cell, top to bottom, in a fresh package"
    "  C-c C-v / C-c C-u     run this cell and all below / all the cells above this one"
    "  C-c C-x               run the cells whose results are out of date (never run, failed, stale, edited)"
    "  C-g                   while a cell runs: stop it (the cell ends with the error Interrupted)"
    "  Without :set kitty-keys on, a terminal may send S-RET, C-RET and M-RET all alike;"
    "  the notebook reads that as S-RET, so use C-c C-c to stay in the cell."
    "" "Cells"
    "  C-c C-b / C-c C-a     new code cell below / above"
    "  C-c C-e               new commentary (Markdown) cell below"
    "  C-c C-t               turn this cell into commentary, or back into code"
    "  C-c C-g               set the language: lisp, c, pascal, prolog, forth, fortran, oberon, asm or wolfram"
    "  C-c C-s               name the cell, so a later cell can use its result as (cell-value :name)"
    "  C-c C-n / C-c C-p     next / previous cell (C-n on the last line and C-p on the first do too)"
    "  C-c <up> / C-c <down> move the cell"
    "  C-c -  /  C-c =       split the cell at the cursor / join it with the next cell"
    "  C-c +                 put a copy of the cell below it"
    "  C-c C-d, C-c C-y      delete the cell, bring it back"
    "  C-c C-l, C-c C-o      clear this cell's result, clear all results"
    "  C-x C-s, C-x C-w      save the notebook, save it under another name"
    "  C-x C-c               close the notebook window (as in the Editor; save first with C-x C-s)"
    "  C-x C-f               open a notebook file in a new notebook window"
    "  C-c C-w               export: html, pdf, or tangle one language's code cells (lisp, c, ...) to a source file"
    "" "Results"
    "  Click a value: its default action (a data frame opens as a table); right button: a menu."
    "" "In a cell"
    "  Every editor key works.  Results of earlier cells: (cell-value 3) is the first value of the cell"
    "  headed [3], (cell-value :totals) that of the cell named totals (it is run first if need be);"
    "  (cell-values ...) gives the list of values.  * ** *** are the latest values."
    "" "q closes this window."))

(defnbcmd nb-help (nb)
  (let ((wm (window-wm nb)))
    (when wm
      (wm-add-window wm (make-instance 'text-window :title "Notebook keys" :lines *notebook-help* :x 8 :y 3
                                       :w (min (- (wm-cols wm) 4) 92) :h (min (- (wm-area-height wm) 1) (+ 2 (length *notebook-help*))))))))

(defnbcmd nb-text-below (nb) (nb-insert-cell nb (+ 1 (nb-active nb)) :markdown))
(defnbcmd nb-eval-stay (nb) (nb-run-cell nb))
(defnbcmd nb-eval-advance (nb)
  (nb-run-cell nb)
  (if (< (+ 1 (nb-active nb)) (length (nb-cells nb)))
      (nb-select nb (+ 1 (nb-active nb)))
      (nb-insert-cell nb (length (nb-cells nb)) :code)))
(defnbcmd nb-eval-insert (nb) (nb-run-cell nb) (nb-insert-cell nb (+ 1 (nb-active nb)) :code))
(defnbcmd nb-run-all-cells (nb) (nb-run-all nb))
(defnbcmd nb-next-cell (nb)
  (if (< (+ 1 (nb-active nb)) (length (nb-cells nb))) (nb-select nb (+ 1 (nb-active nb))) (%nb-message nb "Last cell")))
(defnbcmd nb-previous-cell (nb)
  (if (> (nb-active nb) 0) (nb-select nb (- (nb-active nb) 1)) (%nb-message nb "First cell")))
(defnbcmd nb-cell-above (nb) (nb-insert-cell nb (nb-active nb) :code))
(defnbcmd nb-cell-below (nb) (nb-insert-cell nb (+ 1 (nb-active nb)) :code))
(defnbcmd nb-delete-cell (nb)
  (let ((n (nb-active nb)))
    (setf (nb-graveyard nb) (cons n (nth n (nb-cells nb))))
    (setf (nb-cells nb) (append (subseq (nb-cells nb) 0 n) (nthcdr (+ n 1) (nb-cells nb))) (nb-dirty nb) t)
    (when (null (nb-cells nb)) (setf (nb-cells nb) (list (%nb-wrap-cell (make-code-cell "" "lisp")))))
    (nb-select nb (min n (- (length (nb-cells nb)) 1)))
    (%nb-message nb "Cell deleted (C-c C-y brings it back)")))
(defnbcmd nb-undelete-cell (nb)
  (let ((g (nb-graveyard nb)))
    (if (null g)
        (%nb-message nb "No deleted cell")
        (let ((n (min (car g) (length (nb-cells nb)))))
          (setf (nb-cells nb) (append (subseq (nb-cells nb) 0 n) (list (cdr g)) (nthcdr n (nb-cells nb))) (nb-graveyard nb) nil (nb-dirty nb) t)
          (nb-select nb n)))))
(defnbcmd nb-toggle-kind (nb)
  (let* ((x (nb-active-cell nb)) (c (nbx-cell x)))
    (nb-sync x)
    (let ((new (if (eq (nbc-kind c) :code) (make-markdown-cell (nbc-source c)) (make-code-cell (nbc-source c) "lisp"))))
      (setf (nth (nb-active nb) (nb-cells nb)) (%nb-wrap-cell new) (nb-dirty nb) t)
      (nb-select nb (nb-active nb)))))
(defnbcmd nb-name-cell (nb)
  (let ((x (nb-active-cell nb)))
    (if (eq (nbc-kind (nbx-cell x)) :markdown)
        (%nb-message nb "Only code cells have names")
        (ed-read-string (nb-ned nb) "Name this cell (empty: no name): "
                        (lambda (s)
                          (let ((name (string-trim " " s)))
                            (cond ((and (> (length name) 0) (not (%nb-name-valid-p name)))
                                   (%nb-message nb "A name is letters, digits and - _ . + * only"))
                                  ((and (> (length name) 0)
                                        (find-if (lambda (y) (and (not (eq y x)) (nb-cell-name (nbx-cell y))
                                                                  (string-equal (nb-cell-name (nbx-cell y)) name)))
                                                 (nb-cells nb)))
                                   (%nb-message nb "Another cell is already named ~A" name))
                                  (t (nb-set-cell-name (nbx-cell x) name) (setf (nb-dirty nb) t)
                                     (if (string= name "")
                                         (%nb-message nb "Name removed")
                                         (%nb-message nb "Named ~A: use (cell-value :~A) in a later cell" name name))))))
                        :initial (or (nb-cell-name (nbx-cell x)) "")))))
(defnbcmd nb-set-language (nb)
  (let ((x (nb-active-cell nb)))
    (if (eq (nbc-kind (nbx-cell x)) :markdown)
        (%nb-message nb "Commentary cells have no language")
        (ed-read-string (nb-ned nb) (format nil "Language (~{~A~^ ~}): " *notebook-languages*)
                        (lambda (s)
                          (let ((l (string-downcase (string-trim " " s))))
                            (if (member l *notebook-languages* :test #'string=)
                                (progn (setf (nbc-lang (nbx-cell x)) l (nb-dirty nb) t
                                             (buffer-mode (nbx-buffer x)) (%nb-mode-for l)))
                                (%nb-message nb "~A is not a notebook language" l))))))))
(defnbcmd nb-move-up (nb)
  (let ((n (nb-active nb)))
    (when (> n 0)
      (let ((cells (copy-list (nb-cells nb))))
        (rotatef (nth n cells) (nth (- n 1) cells))
        (setf (nb-cells nb) cells (nb-dirty nb) t)
        (nb-select nb (- n 1))))))
(defnbcmd nb-move-down (nb)
  (let ((n (nb-active nb)))
    (when (< (+ n 1) (length (nb-cells nb)))
      (let ((cells (copy-list (nb-cells nb))))
        (rotatef (nth n cells) (nth (+ n 1) cells))
        (setf (nb-cells nb) cells (nb-dirty nb) t)
        (nb-select nb (+ n 1))))))
(defun %nb-clear (x) (ob-clear (nbx-obuf x)) (setf (nbc-output (nbx-cell x)) nil (nbx-state x) nil (nbx-count x) nil (nbx-elapsed x) nil))
(defnbcmd nb-clear-output (nb) (%nb-clear (nb-active-cell nb)) (setf (nb-dirty nb) t))
(defnbcmd nb-clear-all-output (nb) (mapc #'%nb-clear (nb-cells nb)) (setf (nb-dirty nb) t))

(defun nb-save (nb &optional path)
  "Write the notebook, with its results, to PATH (default: the file it was opened from)."
  (let ((path (or path (nb-path nb))))
    (write-notebook path (nb-cell-list nb))
    (setf (nb-path nb) path (nb-dirty nb) nil)
    (dolist (x (nb-cells nb)) (setf (buffer-modified (nbx-buffer x)) nil))
    (%nb-message nb "Wrote ~A" path)
    path))

(defnbcmd nb-quit (nb) (wm-close-window (window-wm nb) nb))   ; as the Editor's C-x C-c: closes the window; F10 is what warns about unsaved work

(defnbcmd nb-save-notebook (nb)
  (if (nb-path nb)
      (nb-save nb)
      (ed-read-string (nb-ned nb) "Save notebook to: " (lambda (s) (when (> (length s) 0) (nb-save nb s))))))

;;; ---- opening files from a notebook --------------------------------------------------------------------------------

(defun nb-open-file (nb path)
  "Open the notebook file PATH in a notebook window (the one already showing it, if any), leaving notebook window NB as it is."
  (let ((wm (window-wm nb)))
    (cond ((null wm) nil)
          ((eq (car (%file-attrs path)) :directory) (%nb-message nb "~A is a directory" path) nil)
          (t (let ((existing (find-if (lambda (w) (and (typep w 'notebook-window) (nb-path w) (string= (nb-path w) path))) (wm-windows wm))))
               (if existing (progn (wm-raise wm existing) existing) (open-notebook wm path)))))))

(defnbcmd nb-find-file (nb)
  (ed-read-string (nb-ned nb) "Open notebook: " (lambda (path) (when (> (length path) 0) (nb-open-file nb path)))
                  :completer #'file-completions :initial (if (nb-path nb) (path-directory (nb-path nb)) "./")))

(defnbcmd nb-write-file (nb)
  (ed-read-string (nb-ned nb) "Write notebook to: " (lambda (path) (when (> (length path) 0) (nb-save nb path)))
                  :completer #'file-completions :initial (if (nb-path nb) (path-directory (nb-path nb)) "./")))

(defnbcmd nb-not-here (nb)
  (%nb-message nb "Cells are not buffers: C-x C-f opens a notebook, C-c C-d deletes a cell, C-c ? lists the keys"))

(defcmd open-as-notebook (ed arg)
  (let* ((b (ed-buffer ed)) (wm (window-wm ed)))
    (cond ((null wm) (ed-message* ed "No window system"))
          ((null (buffer-file b)) (ed-message* ed "This buffer is not visiting a file: save it first"))
          ((buffer-modified b) (ed-message* ed "Save the buffer first (C-x C-s): the notebook is read from the file"))
          (t (open-notebook wm (buffer-file b))))))

;;; ---- keys --------------------------------------------------------------------------------------------------------

(define-key *notebook-map* "S-RET" 'nb-eval-advance)
(define-key *notebook-map* "C-RET" 'nb-eval-stay)
(define-key *notebook-map* "M-RET" 'nb-eval-insert)
(define-key *notebook-map* "C-c C-c" 'nb-eval-stay)
(define-key *notebook-map* "C-M-x" 'nb-eval-stay)
(define-key *notebook-map* "C-x C-e" 'nb-eval-stay)
(define-key *notebook-map* "C-c C-r" 'nb-run-all-cells)
(define-key *notebook-map* "C-c C-n" 'nb-next-cell)
(define-key *notebook-map* "C-c C-p" 'nb-previous-cell)
(define-key *notebook-map* "C-c C-a" 'nb-cell-above)
(define-key *notebook-map* "C-c C-b" 'nb-cell-below)
(define-key *notebook-map* "C-c C-e" 'nb-text-below)
(define-key *notebook-map* "C-c ?" 'nb-help)
(define-key *notebook-map* "C-c C-d" 'nb-delete-cell)
(define-key *notebook-map* "C-c C-y" 'nb-undelete-cell)
(define-key *notebook-map* "C-c C-t" 'nb-toggle-kind)
(define-key *notebook-map* "C-c C-g" 'nb-set-language)
(define-key *notebook-map* "C-c C-s" 'nb-name-cell)
(define-key *notebook-map* "C-c <up>" 'nb-move-up)
(define-key *notebook-map* "C-c <down>" 'nb-move-down)
(define-key *notebook-map* "C-c C-l" 'nb-clear-output)
(define-key *notebook-map* "C-c C-o" 'nb-clear-all-output)
(define-key *notebook-map* "C-x C-s" 'nb-save-notebook)
(define-key *notebook-map* "C-x C-f" 'nb-find-file)
(define-key *notebook-map* "C-x C-w" 'nb-write-file)
(define-key *notebook-map* "C-x C-c" 'nb-quit)
(dolist (k '("C-x b" "C-x C-b" "C-x k" "C-x i")) (define-key *notebook-map* k 'nb-not-here))

(defun %nb-at-edge-p (nb key)
  "True if KEY would move the point off the first or last line of the active cell."
  (let* ((b (ed-buffer (nb-ned nb))) (c (key-code key)) (m (key-mods key))
         (down (or (and (eq c :down) (zerop m)) (and (eql c 110) (= m +ctrl+))))
         (up (or (and (eq c :up) (zerop m)) (and (eql c 112) (= m +ctrl+)))))
    (cond ((and down (= (point-line b) (- (buf-nlines b) 1))) :down)
          ((and up (= (point-line b) 0)) :up))))

(defmethod window-key ((nb notebook-window) key)
  (nb-handle-key nb key)
  ;; the private editor must go on showing the active cell's buffer: an editor command that switched it (find-file, switch-to-buffer,
  ;; kill-buffer ...) would put a file in the cell, so put the cell back
  (let ((want (nbx-buffer (nb-active-cell nb))) (ned (nb-ned nb)))
    (unless (eq (ed-buffer ned) want)
      (ed-switch-to-buffer ned want)
      (%nb-message nb "Cells are not buffers: C-x C-f opens a notebook in its own window")))
  t)

(defun nb-handle-key (nb key)
  (let ((ned (nb-ned nb)))
    (setf (nb-follow nb) t)
    (cond
      ((or (ed-minibuf ned) (ed-isearch ned) (ed-query ned)) (window-key ned key))
      (t
       (let* ((keys (append (nb-pending nb) (list key))) (res (lookup-key (list *notebook-map*) keys)))
         (cond ((eq res :partial) (setf (nb-pending nb) keys) (%nb-message nb "~{~A~^ ~} -" (mapcar #'key-string keys)))
               ((and res (get res 'nb-command))
                (setf (nb-pending nb) nil (ed-message ned) nil)
                (handler-case (funcall (get res 'nb-command) nb)
                  (error (e) (%nb-message nb "~A" e))))
               ((nb-pending nb)                     ; not one of ours after all: the editor gets all the keys
                (setf (nb-pending nb) nil)
                (dolist (k keys) (window-key ned k)))
               ((eq (%nb-at-edge-p nb key) :down)
                (if (< (+ 1 (nb-active nb)) (length (nb-cells nb))) (nb-select nb (+ 1 (nb-active nb))) (window-key ned key)))
               ((eq (%nb-at-edge-p nb key) :up)
                (if (> (nb-active nb) 0) (nb-select nb (- (nb-active nb) 1)) (window-key ned key)))
               (t (window-key ned key))))))))

(defmethod window-paste ((nb notebook-window) text) (window-paste (nb-ned nb) text))

;;; ---- the command and the activity key ---------------------------------------------------------------------------

(define-command (notebook :documentation "Open a notebook window: :notebook FILE reads (or starts) the Markdown notebook FILE")
    ((file pathname :prompt "Notebook file" :default ""))
  (if *wm*
      (open-notebook *wm* (if (string= file "") nil file))
      (format t "~&Notebooks need the window system~%")))

(define-select-activity #\N "Notebook" (lambda (w) (typep w 'notebook-window))
  (lambda (wm) (open-notebook wm nil)))
