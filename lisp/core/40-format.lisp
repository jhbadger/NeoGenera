;;;; 40-format.lisp -- FORMAT, string streams, errors, FILE I/O macros, LOAD.

(in-package :cl)

;;; ---- bootstrap error (replaced by the condition system in 54-conditions.lisp) ----

(defun error (fmt &rest args)
  (%error-to-top (if (stringp fmt) (apply #'format nil fmt args) (format nil "~A~{ ~S~}" fmt args))))

(defun warn (fmt &rest args)
  (format *error-output* "~&WARNING: ~A~%" (apply #'format nil fmt args))
  nil)

;;; ---- time ---------------------------------------------------------------------

(defmacro time (form) `(%time-it (lambda () ,form)))
(defun %time-it (thunk)
  (let* ((start (get-internal-real-time))
         (gcs (%gc-count))
         (gc-ms (let ((s (%gc-stats))) (+ (third s) (fourth s))))
         (r (multiple-value-list (funcall thunk)))
         (us (- (get-internal-real-time) start)))
    (format *error-output* "~&; Evaluation took ~D.~3,'0D seconds (~D GCs, ~,1F ms in GC)~%"
            (floor us 1000000) (floor (mod us 1000000) 1000) (- (%gc-count) gcs)
            (- (let ((s (%gc-stats))) (+ (third s) (fourth s))) gc-ms))
    (values-list r)))

;;; ---- streams and file I/O -------------------------------------------------------

(defmacro with-output-to-string ((var &optional string &key element-type) &body body)
  "Run BODY with VAR bound to a string output stream and return what was written.  With STRING (a string with a fill
pointer), the output is added to it instead and the values of BODY are returned."
  (declare (ignore element-type))
  (if string
      (let ((target (gensym "STRING")))
        `(let* ((,target ,string) (,var (make-string-output-stream)))
           (multiple-value-prog1 (progn ,@body)
             (let ((text (get-output-stream-string ,var)))
               (dotimes (i (length text)) (vector-push-extend (char text i) ,target))))))
      `(let ((,var (make-string-output-stream)))
         ,@body
         (get-output-stream-string ,var))))
(defmacro with-input-from-string ((var string) &body body)
  `(let ((,var (make-string-input-stream ,string))) ,@body))

(defun %native-namestring (x) (if (stringp x) x (string x)))   ; the full version (pathnames) is in 64-pathnames.lisp

(defun open (path &key (direction :input) (if-exists :supersede) (if-does-not-exist :default) element-type)
  (declare (ignore element-type))
  (let ((p (%native-namestring path)))
    (when (and (eq direction :input) (not (probe-file p)))
      (if (eq if-does-not-exist :create) nil (error "File not found: ~A" p)))
    (let ((s (%open p (if (and (eq direction :output) (eq if-exists :append)) :append direction) if-exists)))
      (unless s (error "Cannot open file: ~A" p))
      s)))

(defmacro with-open-file ((var path &rest options) &body body)
  `(let ((,var (open ,path ,@options)))
     (unwind-protect (progn ,@body) (close ,var))))

(defun read-from-string (string &optional (eof-error-p t) eof-value &key (start 0) end preserve-whitespace)
  "Read an object from STRING, from START to END; return it and the index of the first character not read.  Without
PRESERVE-WHITESPACE the whitespace character that ends a token is read too."
  (multiple-value-bind (obj pos) (%read-from-string (if end (subseq string 0 end) string) start)
    (cond ((not (eq obj (%eof-object)))
           (when (and preserve-whitespace (> pos start) (whitespace-char-p (char string (- pos 1))))
             (setq pos (- pos 1)))
           (values obj pos))
          (eof-error-p (error 'end-of-file :stream nil))
          (t (values eof-value (or end (length string)))))))
(defun %eof-object () (%read-from-string "" 0))

;;; WRITE and WRITE-TO-STRING (which honour the printer variables) are in 58-pprint.lisp.

(defvar *load-pathname* nil)
(defvar *load-verbose* nil)

(defun eval (form) (%eval form))

(defun load (path &key verbose print if-does-not-exist)
  (declare (ignore if-does-not-exist))
  (let ((*package* *package*) (*load-pathname* (if (fboundp 'pathname) (funcall 'pathname path) path)))
    (with-open-file (s path)
      (let ((eof (list nil)))
        (block nil
          (tagbody top
             (let ((form (read s nil eof)))
               (when (eq form eof) (return))
               (let ((v (eval form)))
                 (when print (format t "~&; ~S~%" v))))
             (go top))))))
  (when verbose (format *error-output* "~&; loaded ~A~%" path))
  t)

(defun %read-all-forms (path)
  (with-open-file (s path)
    (let ((eof (list nil)) (acc nil))
      (block nil
        (tagbody top
           (let ((form (read s nil eof)))
             (when (eq form eof) (return))
             (setq acc (cons form acc)))
           (go top)))
      (nreverse acc))))

;;; ---- FORMAT ----------------------------------------------------------------------

(defun format (dest control &rest args)
  (let ((stream (cond ((null dest) (make-string-output-stream))
                      ((eq dest t) *standard-output*)
                      ((stringp dest) (make-string-output-stream))
                      (t dest))))
    (if (functionp control) (apply control stream args) (%format-run stream control args))   ; FORMATTER functions
    (if (or (null dest) (stringp dest)) (get-output-stream-string stream) nil)))

(defun %fmt-pad (stream s mincol padchar left)
  (let ((n (length s)))
    (if (and mincol (< n mincol))
        (if left
            (progn (write-string s stream) (dotimes (i (- mincol n)) (write-char padchar stream)))
            (progn (dotimes (i (- mincol n)) (write-char padchar stream)) (write-string s stream)))
        (write-string s stream))))

;;; ---- the FORMAT engine ----------------------------------------------------------------------------------------
;;; A control string is parsed into a list of items: strings (literal text) and %FDIR structures (directives).  A
;;; bracketing directive (~[ ~{ ~( ~<) holds its clauses (lists of items), the ~; separators between them and the closing
;;; directive.  The interpreter runs the items over an argument state (%FARGS: the whole argument list of the level and
;;; the part not used yet, so that ~:* and ~@* can move back).  ~^ throws to the innermost ~{ step, ~< or the whole
;;; FORMAT call; ~:^ throws out of the innermost ~:{ iteration.

(defstruct (%fdir (:constructor %make-fdir (char params colon at)) (:copier nil))
  char params colon at clauses seps close name)

(defstruct (%fargs (:constructor %make-fargs (all &optional (rest all))) (:copier nil))
  all rest)

(defun %fmt-error (control pos fmt &rest args)
  (error "FORMAT: ~? in ~S~@[ at ~D~]" fmt args control pos))

(defun %fmt-parse (control)
  "The items of the control string CONTROL."
  (let ((n (length control)))
    (labels
        ((directive (i)
           ;; parse the directive whose ~ is at I: (values fdir next-index)
           (let ((j (+ i 1)) (params nil))
             (loop
               (when (>= j n) (%fmt-error control i "a directive is cut off"))
               (let ((ch (char control j)) (val :none))
                 (cond ((or (digit-char-p ch) (and (find ch "+-") (< (+ j 1) n) (digit-char-p (char control (+ j 1)))))
                        (let ((k (+ j 1)))
                          (loop (when (or (>= k n) (not (digit-char-p (char control k)))) (return)) (setq k (+ k 1)))
                          (setq val (list :value (parse-integer control :start j :end k)) j k)))
                       ((char= ch #\')
                        (when (>= (+ j 1) n) (%fmt-error control j "a ' parameter is cut off"))
                        (setq val (list :value (char control (+ j 1))) j (+ j 2)))
                       ((char-equal ch #\v) (setq val :v j (+ j 1)))
                       ((char= ch #\#) (setq val :count j (+ j 1))))
                 (when (>= j n) (%fmt-error control i "a directive is cut off"))
                 (cond ((char= (char control j) #\,) (push (if (eq val :none) nil val) params) (setq j (+ j 1)))
                       (t (unless (eq val :none) (push val params)) (return)))))
             (let ((colon nil) (at nil))
               (loop (when (>= j n) (%fmt-error control i "a directive is cut off"))
                     (case (char control j)
                       (#\: (when colon (%fmt-error control j "two colons")) (setq colon t j (+ j 1)))
                       (#\@ (when at (%fmt-error control j "two at-signs")) (setq at t j (+ j 1)))
                       (t (return))))
               (let ((d (%make-fdir (char-upcase (char control j)) (nreverse params) colon at)))
                 (when (char= (%fdir-char d) #\/)
                   (let ((close (position #\/ control :start (+ j 1))))
                     (unless close (%fmt-error control j "~~/ without a closing /"))
                     (setf (%fdir-name d) (subseq control (+ j 1) close))
                     (setq j close)))
                 (values d (+ j 1))))))
         (seq (i closer)
           ;; items from I up to the directive CLOSER (a character, or NIL for the end of the string):
           ;; (values clauses seps close next-index), clauses split at ~;
           (let ((items nil) (clauses nil) (seps nil) (start i))
             (flet ((text (to) (when (> to start) (push (subseq control start to) items))))
               (loop
                 (let ((tilde (position #\~ control :start i)))
                   (when (null tilde)
                     (when closer (%fmt-error control i "~~~A is missing" closer))
                     (text n)
                     (return (values (nreverse (cons (nreverse items) clauses)) (nreverse seps) nil n n)))
                   (text tilde)
                   (multiple-value-bind (d next) (directive tilde)
                     (setq i next start next)
                     (let ((c (%fdir-char d)))
                       (cond
                         ((and closer (char= c closer))
                          (return (values (nreverse (cons (nreverse items) clauses)) (nreverse seps) d next tilde)))
                         ((find c ")]}>") (%fmt-error control tilde "~~~A without its opening directive" c))
                         ((char= c #\;)
                          (unless (find closer "]>") (%fmt-error control tilde "~~; outside ~~[ or ~~<"))
                          (push (nreverse items) clauses) (setq items nil) (push d seps))
                         ((char= c #\Newline)
                          (when (%fdir-at d) (push (string #\Newline) items))
                          (unless (%fdir-colon d)
                            (loop (when (or (>= i n) (not (find (char control i) '(#\Space #\Tab)))) (return)) (setq i (+ i 1)))
                            (setq start i)))
                         ((find c "[{(<")
                          (multiple-value-bind (cl sp close nx close-at) (seq i (cdr (assoc c '((#\[ . #\]) (#\{ . #\}) (#\( . #\)) (#\< . #\>)))))
                            (setf (%fdir-clauses d) cl (%fdir-seps d) sp (%fdir-close d) close)
                            (when (= close-at i) (setf (%fdir-name d) :empty))    ; ~{~}: the control is an argument
                            (setq i nx start nx))
                          (push d items))
                         (t (push d items)))))))))))
      (let ((items (car (multiple-value-list (seq 0 nil)))))
        (%fmt-check-justify-pretty control (car items))
        (car items)))))

(defun %fmt-check-justify-pretty (control items)
  ;; a ~<...~:;...~> (justification with an overflow segment) and pretty printing may not share a control string
  (let ((overflow nil) (pretty nil))
    (labels ((walk (items)
               (dolist (it items)
                 (when (%fdir-p it)
                   (let ((c (%fdir-char it)))
                     (cond ((and (char= c #\<) (%fdir-close it) (%fdir-colon (%fdir-close it))) (setq pretty t))
                           ((char= c #\<) (when (and (%fdir-seps it) (%fdir-colon (car (%fdir-seps it)))) (setq overflow t)))
                           ((find c "_IW") (setq pretty t))
                           ((and (char= c #\T) (%fdir-colon it)) (setq pretty t))))
                   (mapc #'walk (%fdir-clauses it))))))
      (walk items))
    (when (and overflow pretty)
      (error "FORMAT: ~~<...~~:;...~~> cannot be used with ~~W, ~~_, ~~I, ~~:T or logical blocks in ~S" control))))

;;; the current state, for ~^ and ~:^
(defvar *fmt-outer-rest* :none "In a ~:{ step: the sublists not processed yet (for ~:^).")

(defun %fmt-next (st)
  (when (null (%fargs-rest st)) (error "FORMAT: not enough arguments"))
  (pop (%fargs-rest st)))

(defun %fmt-params (d st)
  ;; the values of D's parameters, with V and # resolved
  (mapcar (lambda (p) (cond ((null p) nil) ((eq p :v) (%fmt-next st)) ((eq p :count) (length (%fargs-rest st))) (t (cadr p))))
          (%fdir-params d)))

(defun %fmt-run-control (stream control st)
  ;; run CONTROL (a string or a FORMATTER function) on the arguments of ST, which it consumes
  (if (functionp control)
      (setf (%fargs-rest st) (apply control stream (%fargs-rest st)))
      (%fmt-run stream (%fmt-parse control) st)))

(defun %format-run (stream control args)
  "Print ARGS to STREAM as the control string CONTROL directs; return the arguments not used."
  (let ((st (%make-fargs args)))
    (catch '%fmt-escape (%fmt-run-control stream control st))
    (%fargs-rest st)))

(defun %fmt-run (stream items st)
  (dolist (it items)
    (if (stringp it) (write-string it stream) (%fmt-exec stream it st))))

(defun %fmt-char-name (c)
  (if (and (graphic-char-p c) (char/= c #\Space)) (string c) (or (char-name c) (string c))))

(defun %fmt-integer (stream v radix params colon at)
  ;; ~D ~B ~O ~X: mincol, padchar, commachar, comma-interval
  (let ((mincol (nth 0 params)) (padchar (or (nth 1 params) #\Space)))
    (if (integerp v)
        (let ((s (string-upcase (%number-to-string v radix))))
          (when (and at (>= v 0)) (setq s (%string-concat "+" s)))
          (when colon (setq s (%fmt-commas s (or (nth 2 params) #\,) (or (nth 3 params) 3))))
          (%fmt-pad stream s mincol padchar nil))
        (let ((*print-base* radix) (*print-radix* nil) (*print-escape* nil))
          (%fmt-pad-ac stream (princ-to-string v) (list mincol 1 0 padchar) nil)))))

(defun %fmt-escape-p (d st)
  ;; whether ~^ (or ~:^) D ends the construct
  (let ((p (remove nil (%fmt-params d st))))
    (cond ((null p)
           (if (%fdir-colon d)
               (null (if (eq *fmt-outer-rest* :none) (%fargs-rest st) *fmt-outer-rest*))
               (null (%fargs-rest st))))
          ((null (cdr p)) (eql (car p) 0))
          ((null (cddr p)) (eql (car p) (cadr p)))
          (t (and (realp (car p)) (realp (cadr p)) (realp (caddr p)) (<= (car p) (cadr p) (caddr p)))))))

(defun %fmt-exec (stream d st)
  (let ((c (%fdir-char d)) (colon (%fdir-colon d)) (at (%fdir-at d)))
    (case c
      ((#\A #\S)
       (let* ((params (%fmt-params d st)) (v (%fmt-next st))
              (s (if (and colon (null v)) "()" (if (char= c #\A) (princ-to-string v) (prin1-to-string v)))))
         (%fmt-pad-ac stream s params (not at))))
      (#\W (let ((v (%fmt-next st)))
             (let ((*print-pretty* (or colon *print-pretty*))
                   (*print-level* (if at nil *print-level*)) (*print-length* (if at nil *print-length*)))
               (write v :stream stream))))
      ((#\D #\B #\O #\X)
       (let ((params (%fmt-params d st)))
         (%fmt-integer stream (%fmt-next st) (case c (#\D 10) (#\B 2) (#\O 8) (t 16)) params colon at)))
      (#\R (let* ((params (%fmt-params d st)) (v (%fmt-next st)))
             (cond ((car params) (%fmt-integer stream v (car params) (cdr params) colon at))
                   ((not (integerp v)) (princ v stream))
                   (t (write-string (cond ((and at colon) (%roman v t)) (at (%roman v)) (colon (%ordinal-words v)) (t (%cardinal-words v)))
                                    stream)))))
      (#\C (%fmt-params d st)
           (let ((ch (%fmt-next st)))
             (unless (characterp ch) (error 'type-error :datum ch :expected-type 'character))
             (cond (colon (write-string (%fmt-char-name ch) stream))
                   (at (prin1 ch stream))
                   (t (write-char ch stream)))))
      (#\F (let ((p (%fmt-params d st)))
             (write-string (%fmt-f (%fmt-next st) (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) at) stream)))
      (#\E (let ((p (%fmt-params d st)))
             (write-string (%fmt-e (%fmt-next st) (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) (nth 5 p) (nth 6 p) at) stream)))
      (#\G (let ((p (%fmt-params d st)))
             (write-string (%fmt-g (%fmt-next st) (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) (nth 5 p) (nth 6 p) at) stream)))
      (#\$ (let ((p (%fmt-params d st)))
             (write-string (%fmt-dollars (%fmt-next st) (nth 0 p) (nth 1 p) (nth 2 p) (nth 3 p) colon at) stream)))
      (#\P (%fmt-params d st)
           (when colon (%fmt-back st 1))
           (let ((v (%fmt-next st)))
             (if at (write-string (if (eql v 1) "y" "ies") stream) (unless (eql v 1) (write-char #\s stream)))))
      (#\% (dotimes (k (or (car (%fmt-params d st)) 1)) (terpri stream)))
      (#\& (let ((k (or (car (%fmt-params d st)) 1)))
             (when (> k 0) (fresh-line stream) (dotimes (i (- k 1)) (terpri stream)))))
      (#\| (dotimes (k (or (car (%fmt-params d st)) 1)) (write-char #\Page stream)))
      (#\~ (dotimes (k (or (car (%fmt-params d st)) 1)) (write-char #\~ stream)))
      (#\* (let ((k (car (%fmt-params d st))))
             (cond (at (let ((k (or k 0)))
                         (when (or (< k 0) (> k (length (%fargs-all st)))) (error "FORMAT: ~~~D@* is out of range" k))
                         (setf (%fargs-rest st) (nthcdr k (%fargs-all st)))))
                   (colon (%fmt-back st (or k 1)))
                   (t (dotimes (i (or k 1)) (%fmt-next st))))))
      (#\T (let* ((p (%fmt-params d st)) (a (or (car p) 1)) (b (or (cadr p) 1)))
             (cond ((and *print-pretty* (typep stream '%pretty-stream))
                    (pprint-tab (if at (if colon :section-relative :line-relative) (if colon :section :line)) a b stream))
                   (colon nil)                       ; ~:T is relative to a logical block's section: none here
                   (at (let* ((col (%stream-column stream)) (target (+ col a)))
                         (when (> b 1) (setq target (* b (ceiling target b))))
                         (dotimes (k (- target col)) (write-char #\Space stream))))
                   (t (let ((col (%stream-column stream)))
                        (dotimes (k (cond ((< col a) (- a col)) ((> b 0) (- b (mod (- col a) b))) (t 0)))
                          (write-char #\Space stream)))))))
      (#\_ (%fmt-params d st) (pprint-newline (cond ((and colon at) :mandatory) (colon :fill) (at :miser) (t :linear)) stream))
      (#\I (pprint-indent (if colon :current :block) (or (car (%fmt-params d st)) 0) stream))
      (#\/ (let* ((params (%fmt-params d st)) (name (string-upcase (%fdir-name d))) (colon2 (position #\: name))
                  (sym (if colon2
                           (intern (string-left-trim ":" (subseq name colon2)) (subseq name 0 colon2))
                           (intern name "COMMON-LISP-USER"))))
             (apply sym stream (%fmt-next st) colon at params)))
      (#\? (let ((ctl (%fmt-next st)))
             (if at
                 (catch '%fmt-escape (%fmt-run-control stream ctl st))   ; ~^ ends the ~@? control only
                 (let ((sub (%make-fargs (%fmt-next st))))
                   (catch '%fmt-escape (%fmt-run-control stream ctl sub))))))
      (#\^ (when (%fmt-escape-p d st) (throw (if colon '%fmt-colon-escape '%fmt-escape) nil)))
      (#\( (%fmt-case stream d st))
      (#\[ (%fmt-conditional stream d st))
      (#\{ (%fmt-iterate stream d st))
      (#\< (if (and (%fdir-close d) (%fdir-colon (%fdir-close d)))
               (%fmt-logical-block stream d st)
               (%fmt-justify stream d st)))
      (t (error "FORMAT: unknown directive ~~~A" c)))))

(defun %fmt-back (st k)
  (let ((pos (- (length (%fargs-all st)) (length (%fargs-rest st)) k)))
    (when (< pos 0) (error "FORMAT: ~~:* backs up past the first argument"))
    (setf (%fargs-rest st) (nthcdr pos (%fargs-all st)))))

(defun %fmt-case (stream d st)
  ;; ~( ~): downcase; ~:( capitalize each word; ~@( capitalize the first word; ~:@( upcase.  The text printed before a
  ;; ~^ is still converted.
  (let ((tmp (make-string-output-stream)) (colon (%fdir-colon d)) (at (%fdir-at d)))
    (unwind-protect (%fmt-run tmp (car (%fdir-clauses d)) st)
      (let ((s (get-output-stream-string tmp)))
        (write-string (cond ((and colon at) (string-upcase s))
                            (colon (string-capitalize s))
                            (at (let* ((s (string-downcase s)) (i (position-if #'alpha-char-p s)))
                                  (when i (setf (char s i) (char-upcase (char s i))))
                                  s))
                            (t (string-downcase s)))
                      stream)))))

(defun %fmt-conditional (stream d st)
  (let* ((clauses (%fdir-clauses d)) (seps (%fdir-seps d))
         (default (and seps (%fdir-colon (car (last seps))) (car (last clauses)))))
    (cond ((%fdir-colon d)
           (unless (= (length clauses) 2) (error "FORMAT: ~~:[ takes two clauses"))
           (%fmt-run stream (if (%fmt-next st) (cadr clauses) (car clauses)) st))
          ((%fdir-at d)
           (unless (= (length clauses) 1) (error "FORMAT: ~~@[ takes one clause"))
           (if (car (%fargs-rest st)) (%fmt-run stream (car clauses) st) (%fmt-next st)))
          (t (let* ((p (car (%fmt-params d st))) (k (or p (%fmt-next st)))
                    (numbered (if default (butlast clauses) clauses)))
               (unless (integerp k) (error 'type-error :datum k :expected-type 'integer))
               (let ((clause (if (and (>= k 0) (< k (length numbered))) (nth k numbered) default)))
                 (when clause (%fmt-run stream clause st))))))))

(defun %fmt-iterate (stream d st)
  (let* ((max (car (%fmt-params d st))) (body (car (%fdir-clauses d)))
         (control (if (eq (%fdir-name d) :empty) (%fmt-next st) nil))
         (forced (and (%fdir-close d) (%fdir-colon (%fdir-close d))))
         (colon (%fdir-colon d)) (at (%fdir-at d))
         (lst (if at nil (%fmt-next st))) (count 0))
    (unless (or at (listp lst)) (error 'type-error :datum lst :expected-type 'list))
    (flet ((more () (if at (%fargs-rest st) lst))
           (run (state) (if control (%fmt-run-control stream control state) (%fmt-run stream body state))))
      (catch '%fmt-colon-escape
        (loop
          (when (and max (>= count max)) (return))
          (when (and (null (more)) (not (and forced (= count 0)))) (return))
          (if colon
              (let* ((sub (if at (%fmt-next-or-nil st)
                              (if (listp lst) (pop lst) (error 'type-error :datum lst :expected-type 'list))))
                     (*fmt-outer-rest* (more)))
                (unless (and (listp sub) (null (cdr (last sub)))) (error 'type-error :datum sub :expected-type 'list))
                (catch '%fmt-escape (run (%make-fargs sub))))
              (let* ((state (if at st (%make-fargs lst))) (before (%fargs-rest state)) (escaped t))
                (catch '%fmt-escape (run state) (setq escaped nil))
                (unless at (setq lst (%fargs-rest state))
                  (unless (listp lst) (error 'type-error :datum lst :expected-type 'list)))
                (when escaped (return))
                (when (and before (eq before (%fargs-rest state)) (null max)) (return))))   ; nothing used: stop
          (setq count (+ count 1)))))))

(defun %fmt-next-or-nil (st) (if (%fargs-rest st) (%fmt-next st) nil))


(defun %capitalize-first (s)
  (if (= (length s) 0) s (%string-concat (string (char-upcase (char s 0))) (subseq s 1))))

(defun %fmt-commas (s ch &optional (interval 3))
  (let* ((neg (and (> (length s) 0) (find (char s 0) "-+")))
         (digits (if neg (subseq s 1) s)) (acc nil) (k 0))
    (dolist (c (reverse (%vector-to-list digits)))
      (when (and (> k 0) (= (mod k interval) 0)) (setq acc (cons ch acc)))
      (setq acc (cons c acc))
      (setq k (+ k 1)))
    (%string-concat (if neg (string (char s 0)) "") (coerce acc 'string))))

(defun %fmt-exp (v digits)
  "V in exponential notation with DIGITS digits after the decimal point, e.g. 3.594e-12."
  (let ((x (float v)))
    (if (zerop x)
        (format nil "0.~Ae0" (make-string digits #\0))
        (let* ((a (abs x)) (e (floor (log a 10.0))) (scale (expt 10 digits)))
          (when (>= (/ a (expt 10.0 e)) 10.0) (setq e (+ e 1)))
          (when (< (/ a (expt 10.0 e)) 1.0) (setq e (- e 1)))
          (let ((n (round (* (/ a (expt 10.0 e)) scale))))
            (when (>= n (* 10 scale)) (setq n (round n 10) e (+ e 1)))
            (let ((ds (princ-to-string n)))
              (concatenate 'string (if (< x 0) "-" "") (subseq ds 0 1) (if (> digits 0) "." "") (subseq ds 1) "e" (princ-to-string e))))))))

(defun %fmt-fixed (v d)
  (let* ((x (float v)) (d (or d 6))
         (scale (expt 10 d))
         (r (round (* (abs x) scale)))
         (int (floor r scale)) (frac (mod r scale))
         (fs (%number-to-string frac)))
    (%string-concat (if (< x 0) "-" "") (%number-to-string int)
                    (if (> d 0) "." "")
                    (if (> d 0) (%string-concat (make-string (- d (length fs)) #\0) fs) ""))))

;;; ---- ~R: English cardinals and ordinals, Roman numerals, other radixes -----------------------------

(defvar %small-numbers '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve" "thirteen"
                          "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen"))
(defvar %tens-words '("" "" "twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty" "ninety"))
(defvar %scale-words '("" " thousand" " million" " billion" " trillion" " quadrillion" " quintillion"))

(defun %below-thousand (n)
  (let ((h (floor n 100)) (r (mod n 100)) (parts nil))
    (when (> h 0) (push (format nil "~A hundred" (nth h %small-numbers)) parts))
    (cond ((zerop r) nil)
          ((< r 20) (push (nth r %small-numbers) parts))
          (t (push (let ((t10 (nth (floor r 10) %tens-words)) (u (mod r 10))) (if (zerop u) t10 (format nil "~A-~A" t10 (nth u %small-numbers)))) parts)))
    (%join-strings (reverse parts) " ")))

(defun %cardinal-words (n)
  "N (an integer) spelled in English: 123 gives \"one hundred twenty-three\"."
  (cond ((not (integerp n)) (princ-to-string n))
        ((< n 0) (concatenate 'string "minus " (%cardinal-words (- n))))
        ((zerop n) "zero")
        (t (let ((groups nil) (k 0))
             (loop while (> n 0) do (let ((g (mod n 1000))) (when (> g 0) (push (concatenate 'string (%below-thousand g) (nth k %scale-words)) groups))) (setq n (floor n 1000) k (+ k 1)))
             (%join-strings groups " ")))))

(defun %ordinal-words (n)
  "N spelled as an English ordinal: 4 gives \"fourth\"."
  (let* ((c (%cardinal-words n)) (sp (position #\Space c :from-end t)) (hy (position #\- c :from-end t)) (cut (max (or sp -1) (or hy -1)))
         (head (subseq c 0 (+ cut 1))) (last (subseq c (+ cut 1))))
    (concatenate 'string head
                 (cond ((string= last "one") "first") ((string= last "two") "second") ((string= last "three") "third") ((string= last "five") "fifth")
                       ((string= last "eight") "eighth") ((string= last "nine") "ninth") ((string= last "twelve") "twelfth")
                       ((and (> (length last) 1) (char= (char last (- (length last) 1)) #\y)) (concatenate 'string (subseq last 0 (- (length last) 1)) "ieth"))
                       (t (concatenate 'string last "th"))))))

(defun %roman (n &optional old)
  "N (1 to 3999) in Roman numerals; OLD-style (IIII for 4) if OLD."
  (if (or (not (integerp n)) (< n 1) (> n (if old 4999 3999))) (princ-to-string n)
      (let ((out nil))
        (dolist (p (if old '((1000 . "M") (500 . "D") (100 . "C") (50 . "L") (10 . "X") (5 . "V") (1 . "I"))
                       '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD") (100 . "C") (90 . "XC") (50 . "L") (40 . "XL") (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I"))))
          (loop while (>= n (car p)) do (push (cdr p) out) (setq n (- n (car p)))))
        (apply #'concatenate 'string (reverse out)))))

(defun %fmt-radix (n radix)
  (if (integerp n)
      (let ((digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ") (neg (< n 0)) (m (abs n)) (out nil))
        (if (zerop m) "0"
            (progn (loop while (> m 0) do (push (char digits (mod m radix)) out) (setq m (floor m radix)))
                   (concatenate 'string (if neg "-" "") (coerce out 'string)))))
      (princ-to-string n)))

;;; ---- padding, ~F ~E ~G ~$ --------------------------------------------------------------------------------

(defun %fmt-pad-ac (stream s params left)
  "Write S padded per ~mincol,colinc,minpad,padcharA: on the right when LEFT, else on the left."
  (let* ((mincol (or (nth 0 params) 0)) (colinc (max 1 (or (nth 1 params) 1))) (minpad (or (nth 2 params) 0))
         (padchar (or (nth 3 params) #\Space)) (n (length s)) (pad minpad))
    (when (< (+ n pad) mincol) (setq pad (+ pad (* colinc (ceiling (- mincol n pad) colinc)))))
    (if left
        (progn (write-string s stream) (dotimes (i pad) (write-char padchar stream)))
        (progn (dotimes (i pad) (write-char padchar stream)) (write-string s stream)))))

(defun %fmt-fit (s w ovf pad)
  "S padded on the left to W with PAD, or W copies of OVF if it is longer and OVF is given."
  (cond ((null w) s)
        ((> (length s) w) (if ovf (make-string w :initial-element ovf) s))
        (t (%string-concat (make-string (- w (length s)) :initial-element (or pad #\Space)) s))))

(defun %fmt-sign (x at) (cond ((or (minusp x) (eql x -0.0)) "-") (at "+") (t "")))

(defun %check-digits (d) (when (and d (> d 1000)) (error "FORMAT: ~D digits is too many" d)) d)

(defun %fixed-digits (r d)
  "The non-negative rational R rounded to D decimals: (values integer-part-string fraction-string)."
  (%check-digits d)
  (let* ((scale (expt 10 d)) (n (round (* r scale))))
    (multiple-value-bind (ip fp) (floor n scale)
      (let ((fs (%number-to-string fp)))
        (values (%number-to-string ip) (if (> d 0) (%string-concat (make-string (- d (length fs)) :initial-element #\0) fs) ""))))))

(defun %float-shortest (x)
  "The shortest digits that print the float X: (values digits exponent) with |X| = 0.DIGITS x 10^EXPONENT."
  (if (zerop x)
      (values "0" 0)
      (let* ((s (princ-to-string (abs (float x)))) (epos (position #\e s))
             (mant (if epos (subseq s 0 epos) s)) (ex (if epos (parse-integer (subseq s (+ epos 1))) 0))
             (dot (position #\. mant)) (ip (subseq mant 0 dot)) (fp (subseq mant (+ dot 1)))
             (digits (%string-concat ip fp)) (point (+ (length ip) ex)))
        (let ((lead 0)) (loop (when (or (>= lead (length digits)) (char/= (char digits lead) #\0)) (return)) (setq lead (+ lead 1)))
          (setq digits (subseq digits lead) point (- point lead)))
        (let ((end (length digits))) (loop (when (or (<= end 1) (char/= (char digits (- end 1)) #\0)) (return)) (setq end (- end 1)))
          (setq digits (subseq digits 0 end)))
        (values digits point))))

(defun %fmt-real (v) (if (floatp v) v (float v)))

(defun %fmt-f (v w d k ovf pad at)
  "~w,d,k,overflowchar,padcharF."
  (if (not (realp v))
      (%fmt-fit (princ-to-string v) w nil pad)
      (let* ((x (* (%fmt-real v) (expt 10 (or k 0)))) (sign (%fmt-sign x at)) (r (rational (abs x))))
        (multiple-value-bind (ip fp)
            (cond (d (%fixed-digits r d))
                  (t (multiple-value-bind (digits point) (%float-shortest x)
                       (let ((free-frac (max 1 (- (length digits) point))))   ; a negative POINT means leading zeros
                         (if (null w)
                             (%fixed-digits r free-frac)
                             (let ((ipw (length (%fixed-digits r 0))))
                               (%fixed-digits r (max 0 (min free-frac (- w (length sign) ipw 1))))))))))
          (when (and (null d) (string= fp "")) (setq fp "0"))   ; a width that leaves no fraction digits: N.0
          (let ((s (%string-concat sign ip "." fp)))
            (when (and w (> (length s) w) (string= ip "0") (plusp (length fp))) (setq s (%string-concat sign "." fp)))
            (%fmt-fit s w ovf pad))))))

(defun %decimal-exponent (r)
  "The integer E with 10^E <= R < 10^(E+1), for a positive rational R."
  (let ((e (floor (* (- (integer-length (numerator r)) (integer-length (denominator r))) 0.30103))))   ; exact for tiny R
    (loop (cond ((< r (expt 10 e)) (setq e (- e 1)))
                ((>= r (expt 10 (+ e 1))) (setq e (+ e 1)))
                (t (return e))))))

(defun %significant-digits (r n)
  "R (positive rational) rounded to N significant digits: (values digit-string exponent), R ~ 0.DIGITS x 10^(EXPONENT)."
  (%check-digits n)
  (let* ((e (%decimal-exponent r)) (q (round (/ r (expt 10 (- (+ e 1) n))))))
    (when (>= q (expt 10 n)) (setq q (round q 10) e (+ e 1)))
    (values (%number-to-string q) (+ e 1))))

(defun %fmt-e (v w d e k ovf pad expchar at)
  "~w,d,e,k,overflowchar,padchar,exptcharE."
  (if (not (realp v))
      (%fmt-fit (princ-to-string v) w nil pad)
      (let* ((x (%fmt-real v)) (k (or k 1)) (sign (%fmt-sign x at)) (r (rational (abs x))) (ec (or expchar #\e)))
        (when (and (null d) w) (setq d (max (if (> k 0) (- k 1) 1) (- w (length sign) (+ 2 (or e 1)) 2))))
        (multiple-value-bind (digits point)
            (cond ((zerop r) (values (make-string (max 1 (if d (if (> k 0) (+ d 1) d) (+ (max k 0) 1))) :initial-element #\0) (if (> k 0) k 0)))
                  (d (%significant-digits r (max 1 (if (> k 0) (+ d 1) (+ d k)))))
                  (t (%float-shortest x)))
          (when (and (null d) (not (zerop r)) (< (length digits) (+ k 1)))
            (setq digits (%string-concat digits (make-string (- (+ k 1) (length digits)) :initial-element #\0))))
          (let* ((mantissa (cond ((> k 0) (%string-concat (subseq digits 0 (min k (length digits)))
                                                           (make-string (max 0 (- k (length digits))) :initial-element #\0)
                                                           "." (if (> (length digits) k) (subseq digits k) "")))
                                 (t (%string-concat "0." (make-string (- k) :initial-element #\0) digits))))
                 (expo (if (zerop r) 0 (- point k)))
                 (es (%number-to-string (abs expo)))
                 (es (if (and e (< (length es) e)) (%string-concat (make-string (- e (length es)) :initial-element #\0) es) es))
                 (s (%string-concat sign mantissa (string ec) (if (minusp expo) "-" "+") es)))
            (if (and e ovf (> (length es) e))
                (make-string (or w (length s)) :initial-element ovf)
                (progn
                  (when (and w (> (length s) w) (string= (subseq mantissa 0 2) "0.")) (setq s (%string-concat sign (subseq mantissa 1) (string ec) (if (minusp expo) "-" "+") es)))
                  (%fmt-fit s w ovf pad))))))))

(defun %fmt-g (v w d e k ovf pad expchar at)
  "~w,d,e,k,overflowchar,padchar,exptcharG: ~F (and spaces) for numbers of moderate size, else ~E."
  (if (not (realp v))
      (%fmt-fit (princ-to-string v) w nil pad)
      (let* ((x (%fmt-real v)) (r (rational (abs x)))
             (n (if (zerop r) 0 (+ 1 (%decimal-exponent r))))
             (ee (if e (+ e 2) 4)) (ww (and w (- w ee)))
             (d (or d (max (length (%float-shortest x)) (min n 7))))
             (dd (- d n)))
        (if (<= 0 dd d)
            (%string-concat (%fmt-f x ww dd nil ovf pad at) (make-string ee :initial-element #\Space))
            (%fmt-e x w d e k ovf pad expchar at)))))

(defun %fmt-dollars (v d n w pad colon at)
  "~d,n,w,padchar$: monetary format with D decimals and at least N integer digits."
  (if (not (realp v))
      (%fmt-fit (princ-to-string v) w nil pad)
      (let* ((x (%fmt-real v)) (sign (%fmt-sign x at)))
        (multiple-value-bind (ip fp) (%fixed-digits (rational (abs x)) (or d 2))
          (let* ((n (or n 1)) (ip (if (< (length ip) n) (%string-concat (make-string (- n (length ip)) :initial-element #\0) ip) ip))
                 (num (%string-concat ip "." fp)) (w (or w 0)) (padn (max 0 (- w (length sign) (length num))))
                 (padding (make-string padn :initial-element (or pad #\Space))))
            (if colon (%string-concat sign padding num) (%string-concat padding sign num)))))))

;;; ---- ~< justification and logical blocks -----------------------------------------------------------------

(defun %fmt-justify (stream d st)
  "~mincol,colinc,minpad,padchar<seg~;seg~>: justify the segments within the field.  A first segment ended by ~:; is
printed before the field only when the field would not fit on the line."
  (let* ((params (%fmt-params d st))
         (mincol (or (nth 0 params) 0)) (colinc (max 1 (or (nth 1 params) 1))) (minpad (or (nth 2 params) 0))
         (padchar (or (nth 3 params) #\Space))
         (segs (%fdir-clauses d)) (seps (%fdir-seps d))
         (overflow (and seps (%fdir-colon (car seps))))
         (ovf-params (and overflow (%fmt-params (car seps) st)))
         (ovf-text nil) (texts nil) (colon (%fdir-colon d)) (at (%fdir-at d)))
    (labels ((pretty-p (items) (some (lambda (it) (and (%fdir-p it)
                                                       (or (find (%fdir-char it) "_IW")
                                                           (and (char= (%fdir-char it) #\<) (%fdir-colon (%fdir-close it)))
                                                           (and (char= (%fdir-char it) #\T) (%fdir-colon it))
                                                           (some #'pretty-p (%fdir-clauses it)))))
                                     items)))
      (when (some #'pretty-p segs) (error "FORMAT: ~~W, ~~_, ~~I, ~~:T and logical blocks are not allowed inside ~~<...~~>")))
    (flet ((render (items) (let ((o (make-string-output-stream))) (%fmt-run o items st) (get-output-stream-string o))))
      (catch '%fmt-escape
        (when overflow (setq ovf-text (render (car segs)) segs (cdr segs)))
        (dolist (seg segs) (let ((s (render seg))) (push s texts)))))   ; a segment cut by ~^ is dropped
    (setq texts (nreverse texts))
    (let* ((total (reduce #'+ (mapcar #'length texts) :initial-value 0))
           (gaps (+ (max 0 (- (length texts) 1)) (if colon 1 0) (if at 1 0)))
           (right (= gaps 0))
           (width (max mincol (+ total (* gaps minpad))))   ; MINPAD goes into the gaps, not a lone segment's padding
           (gaps (max gaps 1)))
      (when (> width mincol) (setq width (+ mincol (* colinc (ceiling (- width mincol) colinc)))))
      (let* ((pad (- width total)) (each (floor pad gaps)) (extra (- pad (* each gaps))) (out (make-string-output-stream)) (g 0))
        (flet ((gap () (dotimes (i (+ each (if (>= g (- gaps extra)) 1 0))) (write-char padchar out)) (setq g (+ g 1))))   ; extra on the right
          (when (or colon right) (gap))
          (let ((first t))
            (dolist (tx texts) (unless first (gap)) (write-string tx out) (setq first nil)))
          (when at (gap)))
        (let ((s (get-output-stream-string out)))
          (when (and ovf-text (> (+ (%stream-column stream) (length s)) (- (or (cadr ovf-params) (or *print-right-margin* 72)) (or (car ovf-params) 0))))
            (write-string ovf-text stream))
          (write-string s stream))))))

(defun %fmt-literal-clause (items what)
  ;; the text of a prefix or suffix clause, which may not hold directives
  (unless (every #'stringp items) (error "FORMAT: the ~A of ~~<...~~:> may not contain directives" what))
  (apply #'%string-concat items))

(defun %fmt-fill-items (items)
  ;; ITEMS with a fill newline (~:_) after each run of spaces in the literal text, for ~<...~:@>
  (let ((out nil) (fill (%make-fdir #\_ nil t nil)))
    (dolist (it items (nreverse out))
      (if (not (stringp it))
          (progn
            (when (and (%fdir-p it) (%fdir-clauses it) (char/= (%fdir-char it) #\<))   ; text inside ~{ ~[ ~( counts too
              (setf (%fdir-clauses it) (mapcar #'%fmt-fill-items (%fdir-clauses it))))
            (push it out))
          (let ((i 0) (n (length it)))
            (loop (when (>= i n) (return))
                  (let* ((sp (or (position #\Space it :start i) n))
                         (end (or (position #\Space it :start sp :test-not #'char=) n)))
                    (push (subseq it i end) out)
                    (when (> end sp) (push fill out))
                    (setq i end))))))))

(defun %fmt-logical-block (stream d st)
  "~<prefix~;body~;suffix~:>: print the next argument (all the rest, with @) as a logical block."
  (let* ((segs (%fdir-clauses d)) (seps (%fdir-seps d))
         (colon (%fdir-colon d)) (at (%fdir-at d))
         (prefix (if colon "(" "")) (suffix (if colon ")" "")) (plp nil) (inner (car segs)))
    (when (> (length segs) 3) (error "FORMAT: ~~<...~~:> takes at most three clauses"))
    (case (length segs)
      (2 (setq prefix (%fmt-literal-clause (car segs) "prefix") inner (cadr segs)))
      (3 (setq prefix (%fmt-literal-clause (car segs) "prefix") inner (cadr segs)
               suffix (%fmt-literal-clause (caddr segs) "suffix"))))
    (when (and seps (%fdir-at (car seps))) (setq plp prefix prefix ""))
    (when (%fdir-at (%fdir-close d)) (setq inner (%fmt-fill-items inner)))
    (let ((list (if at (prog1 (%fargs-rest st) (setf (%fargs-rest st) nil)) (%fmt-next st))))
      (%pprint-logical-block stream list prefix plp suffix
                             (lambda (s) (catch '%fmt-escape (%fmt-run s inner (%make-fargs list))))))))
