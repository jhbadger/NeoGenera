;;;; 10-fth-inner.lisp -- the Forth Tool Kit: creating a world, the inner interpreter, the text interpreter, input sources.
;;;;
;;;; A colon definition is compiled into a simple-vector of "threaded code".  Each element is either a FWORD (call it) or a
;;;; fixnum operation code, followed by its operand where it has one:
;;;;     0 LIT n   1 BRANCH t   2 0BRANCH t   3 DO   4 ?DO t   5 LOOP t   6 +LOOP t   7 EXIT   8 LEAVE t   9 LOCAL-GET i
;;;;     10 LOCAL-SET i   11 LOCALS n   12 DOES code   13 OF t   14 FLIT x   15 TO-VALUE word
;;;; and, with no operand, the hot primitives 20 DUP 21 DROP 22 SWAP 23 OVER 24 + 25 - 26 * 27 = 28 < 29 > 30 0= 31 @ 32 !
;;;; 33 I 34 >R 35 R> 36 1+ 37 1- 38 C@ 39 C! 40 R@ 41 0< 42 AND.  The loop parameters live on the return stack as
;;;; (limit, index - limit + 2^31), so that the end of the loop is the signed overflow of the index.

(in-package :cl)

(defvar *fth-op-names*
  '((0 . "LIT") (1 . "BRANCH") (2 . "0BRANCH") (3 . "(DO)") (4 . "(?DO)") (5 . "(LOOP)") (6 . "(+LOOP)") (7 . "EXIT")
    (8 . "LEAVE") (9 . "(LOCAL)") (10 . "TO") (11 . "(LOCALS)") (12 . "DOES>") (16 . "DOES>") (13 . "(OF)") (14 . "FLIT") (15 . "TO")
    (20 . "DUP") (21 . "DROP") (22 . "SWAP") (23 . "OVER") (24 . "+") (25 . "-") (26 . "*") (27 . "=") (28 . "<") (29 . ">")
    (30 . "0=") (31 . "@") (32 . "!") (33 . "I") (34 . ">R") (35 . "R>") (36 . "1+") (37 . "1-") (38 . "C@") (39 . "C!")
    (40 . "R@") (41 . "0<") (42 . "AND"))
  "The names of the operation codes of compiled Forth code, for SEE.")

(defun %fth-run (f code &optional self)
  "Run the compiled code vector CODE in world F (SELF: the word whose DOES> code this is, if it is)."
  (let ((ip 0) (frame nil))
    (loop
      (let ((item (svref code ip)))
        (setq ip (+ ip 1))
        (if (integerp item)
            (case item
              (0 (%fpush f (svref code ip)) (setq ip (+ ip 1)))
              (1 (setq ip (svref code ip)))
              (2 (if (eql (%fpop f) 0) (setq ip (svref code ip)) (setq ip (+ ip 1))))
              (3 (let* ((start (%fpop f)) (limit (%fpop f)))
                   (%rpush f limit) (%rpush f (%fs32 (+ (- start limit) 2147483648)))))
              (4 (let* ((start (%fpop f)) (limit (%fpop f)))
                   (if (eql start limit)
                       (setq ip (svref code ip))
                       (progn (%rpush f limit) (%rpush f (%fs32 (+ (- start limit) 2147483648))) (setq ip (+ ip 1))))))
              (5 (let ((sp (fth-rsp f)))
                   (when (< sp 2) (%fth-throw -26))
                   (let* ((rs (fth-rs f)) (i (svref rs (- sp 1))))
                     (if (eql i 2147483647)
                         (progn (setf (fth-rsp f) (- sp 2)) (setq ip (+ ip 1)))
                         (progn (setf (svref rs (- sp 1)) (+ i 1)) (setq ip (svref code ip)))))))
              (6 (let ((sp (fth-rsp f)) (n (%fpop f)))
                   (when (< sp 2) (%fth-throw -26))
                   (let* ((rs (fth-rs f)) (sum (+ (svref rs (- sp 1)) n)))
                     (if (or (> sum 2147483647) (< sum -2147483648))
                         (progn (setf (fth-rsp f) (- sp 2)) (setq ip (+ ip 1)))
                         (progn (setf (svref rs (- sp 1)) sum) (setq ip (svref code ip)))))))
              (7 (return))
              (8 (let ((sp (fth-rsp f)))
                   (when (< sp 2) (%fth-throw -26))
                   (setf (fth-rsp f) (- sp 2)) (setq ip (svref code ip))))
              (9 (%fpush f (svref frame (svref code ip))) (setq ip (+ ip 1)))
              (10 (setf (svref frame (svref code ip)) (%fpop f)) (setq ip (+ ip 1)))
              (11 (let ((nargs (svref code ip)) (total (svref code (+ ip 1))))
                    (setq frame (make-array total :initial-element 0))
                    (dotimes (k nargs) (setf (svref frame k) (%fpop f)))
                    (setq ip (+ ip 2))))
              (12 (setf (fword-does (fth-last f)) (svref code ip)) (return))
              (16 (setf (fword-does self) (svref code ip)) (return))
              (13 (let ((x2 (%fpop f)) (x1 (%ftop f)))
                    (if (eql x1 x2) (progn (%fpop f) (setq ip (+ ip 1))) (setq ip (svref code ip)))))
              (14 (%fpush-f f (svref code ip)) (setq ip (+ ip 1)))
              (15 (%fth-cell! f (fword-body (svref code ip)) (%fpop f)) (setq ip (+ ip 1)))
              (20 (let ((x (%ftop f))) (%fpush f x)))
              (21 (%fpop f))
              (22 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f b) (%fpush f a)))
              (23 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f a) (%fpush f b) (%fpush f a)))
              (24 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (%fs32 (+ a b)))))
              (25 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (%fs32 (- a b)))))
              (26 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (%fs32 (* a b)))))
              (27 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (if (eql a b) -1 0))))
              (28 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (if (< a b) -1 0))))
              (29 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (if (> a b) -1 0))))
              (30 (let ((a (%fpop f))) (%fpush f (if (eql a 0) -1 0))))
              (31 (let ((a (%fpop f))) (%fpush f (%fth-cell@ f a))))
              (32 (let* ((a (%fpop f)) (x (%fpop f))) (%fth-cell! f a x)))
              (33 (let ((sp (fth-rsp f)))
                    (when (< sp 2) (%fth-throw -26))
                    (let ((rs (fth-rs f))) (%fpush f (%fs32 (+ (svref rs (- sp 1)) (svref rs (- sp 2)) 2147483648))))))
              (34 (let ((x (%fpop f))) (%rpush f x)))
              (35 (let ((x (%rpop f))) (%fpush f x)))
              (36 (let ((a (%fpop f))) (%fpush f (%fs32 (+ a 1)))))
              (37 (let ((a (%fpop f))) (%fpush f (%fs32 (- a 1)))))
              (38 (let ((a (%fpop f))) (%fpush f (%fth-byte@ f a))))
              (39 (let* ((a (%fpop f)) (x (%fpop f))) (%fth-byte! f a x)))
              (40 (let ((sp (fth-rsp f))) (when (< sp 1) (%fth-throw -6)) (%fpush f (svref (fth-rs f) (- sp 1)))))
              (41 (let ((a (%fpop f))) (%fpush f (if (< a 0) -1 0))))
              (42 (let* ((b (%fpop f)) (a (%fpop f))) (%fpush f (logand a b))))
              (t (%fth-throw -21 (format nil "bad operation code ~D" item))))
            (funcall (fword-fn item) f))))))

(defun %fth-execute (f w)
  "Execute the word W."
  (funcall (fword-fn w) f))

;;; ---- compiling ----------------------------------------------------------------------------------------------------------

(defun %fth-emit (f item)
  "Append ITEM to the definition being compiled."
  (let ((b (fth-cbuf f)))
    (unless b (%fth-throw -14))
    (vector-push-extend item b)))

(defun %fth-here-idx (f)
  (let ((b (fth-cbuf f))) (unless b (%fth-throw -14)) (length b)))

(defun %fth-patch (f idx value)
  (setf (aref (fth-cbuf f) idx) value))

(defun %fth-emit-literal (f n) (%fth-emit f 0) (%fth-emit f n))

(defun %fth-compile-word (f w)
  "Append the run-time of W to the current definition (the hot primitives as operation codes)."
  (%fth-emit f (or (fword-op w) w)))

(defun %fth-begin-def (f name)
  "Start a colon definition called NAME (NIL for :NONAME)."
  (when (fth-cbuf f) (%fth-throw -29))
  (let ((w (%fth-make-word f name :colon nil)))
    (setf (fword-fn w) (lambda (fx) (%fth-run fx (fword-code w))))
    (setf (fth-cword f) w (fth-last f) w (fth-cbuf f) (make-array 16 :adjustable t :fill-pointer 0)
          (fth-clocals f) nil (fth-cleaves f) nil (fth-cmain f) nil)
    (%fth-cell! f +fth-a-state+ -1)
    w))

(defun %fth-abandon-def (f)
  "Throw away a definition in progress and leave compilation state."
  (setf (fth-cbuf f) nil (fth-cword f) nil (fth-clocals f) nil (fth-cleaves f) nil (fth-cmain f) nil)
  (%fth-cell! f +fth-a-state+ 0))

(defun %fth-end-def (f)
  "Finish the colon definition: append EXIT, make the word findable.  Returns the word."
  (let ((w (fth-cword f)) (buf (fth-cbuf f)))
    (unless (and w buf) (%fth-throw -14))
    (vector-push-extend 7 buf)
    (let ((vec (coerce buf 'simple-vector)))
      ;; DOES>: BUF holds the code after the last DOES>; each saved buffer gets the code after it as the operand of its DOES op
      (dolist (pair (fth-cmain f))
        (setf (aref (car pair) (cdr pair)) vec)
        (setq vec (coerce (car pair) 'simple-vector)))
      (setf (fword-code w) vec))
    (unless (fword-noname w) (%fth-link f w))
    (setf (fth-cbuf f) nil (fth-cword f) nil (fth-clocals f) nil (fth-cleaves f) nil (fth-cmain f) nil)
    (%fth-cell! f +fth-a-state+ 0)
    w))

;;; ---- input sources -----------------------------------------------------------------------------------------------------------

(defun %fth-save-source (f)
  (list (fth-src-addr f) (fth-src-len f) (fth-src-id f) (fth-src-name f) (fth-src-line f) (%fth-in f)
        (%fth-cell@ f +fth-a-blk+) (fth-line-depth f) (fth-user f)))

(defun %fth-restore-source (f s)
  (setf (fth-src-addr f) (nth 0 s) (fth-src-len f) (nth 1 s) (fth-src-id f) (nth 2 s) (fth-src-name f) (nth 3 s)
        (fth-src-line f) (nth 4 s) (fth-line-depth f) (nth 7 s) (fth-user f) (nth 8 s))
  (%fth-set-in f (nth 5 s))
  (%fth-cell! f +fth-a-blk+ (nth 6 s)))

(defmacro %fth-with-source ((f) &body body)
  "Run BODY, then restore the input source specification of F (also when BODY is left by an error)."
  (let ((s (gensym)) (fv (gensym)))
    `(let* ((,fv ,f) (,s (%fth-save-source ,fv)))
       (unwind-protect (progn ,@body) (%fth-restore-source ,fv ,s)))))

(defun %fth-set-line (f addr text)
  "Copy the line TEXT into data space at ADDR and make it the parse area."
  (let ((n (min (length text) (- +fth-line-size+ 1))))
    (%fth-put-string f addr (subseq text 0 n))
    (setf (fth-src-addr f) addr (fth-src-len f) n)
    (%fth-set-in f 0)
    n))

(defun %fth-line-buffer (f)
  "The data-space address of the line buffer of the current nesting depth."
  (let ((d (fth-line-depth f)))
    (if (<= d 0) +fth-a-tib+ (+ +fth-a-lines+ (* (- d 1) +fth-line-size+)))))

(defun %fth-refill (f)
  "REFILL: read the next line of the input source; false at its end (and for strings and blocks)."
  (let ((next (fth-user f)))
    (cond ((functionp next)
           (let ((line (funcall next)))
             (if line
                 (progn (setf (fth-src-line f) (+ (fth-src-line f) 1)) (%fth-set-line f (%fth-line-buffer f) line) t)
                 nil)))
          ((and (eql (fth-src-id f) 0) (eql (%fth-cell@ f +fth-a-blk+) 0))
           (let ((line (read-line *standard-input* nil nil)))
             (if line (progn (%fth-set-line f +fth-a-tib+ line) t) (progn (setf (fth-eof f) t) nil))))
          (t nil))))

(defun %fth-run-lines (f next-fn name id)
  "Interpret the lines NEXT-FN returns (one per call, NIL at the end) as the input source ID called NAME."
  (%fth-with-source (f)
    (when (>= (fth-line-depth f) +fth-max-depth+) (%fth-throw -21 "input sources nested too deeply"))
    (setf (fth-line-depth f) (+ (fth-line-depth f) 1) (fth-src-id f) id (fth-src-name f) name (fth-src-line f) 0
          (fth-user f) next-fn (fth-src-len f) 0)
    (%fth-cell! f +fth-a-blk+ 0)
    (handler-case
        (loop (unless (%fth-refill f) (return)) (%fth-interpret f))
      (forth-error (c)
        (unless (forth-error-where c) (setf (forth-error-where c) (list name (fth-src-line f))))
        (error c)))))

(defun %fth-split-lines (text)
  "The lines of TEXT (separated by newlines, a carriage return before one is dropped)."
  (let ((acc nil) (start 0) (n (length text)))
    (loop
      (let ((p (position #\Newline text :start start)))
        (let ((line (subseq text start (or p n))))
          (when (and (> (length line) 0) (char= (char line (- (length line) 1)) #\Return)) (setq line (subseq line 0 (- (length line) 1))))
          (push line acc))
        (if p (setq start (+ p 1)) (return))))
    (when (and acc (string= (car acc) "")) (pop acc))
    (nreverse acc)))

(defun %fth-eval-text (f text &optional (name "string"))
  "Interpret the Lisp string TEXT, line by line, as a source file called NAME."
  (let ((lines (%fth-split-lines text)))
    (%fth-run-lines f (lambda () (pop lines)) name -1)))

(defun %fth-evaluate (f addr len)
  "EVALUATE the string of data space: the string itself is the parse area."
  (%fth-check f addr len)
  (%fth-with-source (f)
    (setf (fth-src-addr f) addr (fth-src-len f) len (fth-src-id f) -1 (fth-user f) nil (fth-src-name f) "evaluate")
    (%fth-set-in f 0)
    (%fth-cell! f +fth-a-blk+ 0)
    (%fth-interpret f)))

;;; ---- parsing ---------------------------------------------------------------------------------------------------------------

(defun %fth-parse-name (f)
  "Skip blanks and parse the next blank-delimited name from the input: (values address length) in data space."
  (let* ((addr (fth-src-addr f)) (len (fth-src-len f)) (i (min (max (%fth-in f) 0) len)) (m (fth-mem f)))
    (loop (when (or (>= i len) (> (aref m (+ addr i)) 32)) (return)) (setq i (+ i 1)))
    (let ((start i))
      (loop (when (or (>= i len) (<= (aref m (+ addr i)) 32)) (return)) (setq i (+ i 1)))
      (let ((end i))
        (when (< i len) (setq i (+ i 1)))
        (%fth-set-in f i)
        (values (+ addr start) (- end start))))))

(defun %fth-parse (f delim)
  "PARSE: the text up to the next DELIM (a character code) and the delimiter are consumed: (values address length)."
  (let* ((addr (fth-src-addr f)) (len (fth-src-len f)) (i (min (max (%fth-in f) 0) len)) (m (fth-mem f)) (start i))
    (loop (when (or (>= i len) (eql (aref m (+ addr i)) delim)) (return)) (setq i (+ i 1)))
    (let ((end i))
      (when (< i len) (setq i (+ i 1)))
      (%fth-set-in f i)
      (values (+ addr start) (- end start)))))

(defun %fth-parse-name-string (f)
  "The next name of the input as a Lisp string (an empty string at the end of the line)."
  (multiple-value-bind (a n) (%fth-parse-name f) (%fth-string f a n)))

(defun %fth-parse-word (f)
  "The next name of the input, which must not be empty (signals -16)."
  (multiple-value-bind (a n) (%fth-parse-name f)
    (when (zerop n) (%fth-throw -16))
    (%fth-string f a n)))

;;; ---- the text interpreter ------------------------------------------------------------------------------------------------------

(defun %fth-parse-number (f s)
  "Convert the token S to a number: (values kind value) with KIND :INT, :DOUBLE (an integer) or :FLOAT; NIL if S is not a number."
  (let ((base (%fth-base f)) (n (length s)))
    (when (and (>= base 2) (<= base 36))
      (cond
        ((and (= n 3) (char= (char s 0) #\') (char= (char s 2) #\')) (values :int (char-code (char s 1))))
        (t
         (let ((b base) (str s))
           (when (> n 1)
             (let ((p (position (char s 0) "#$%")))
               (when p (setq b (nth p '(10 16 2)) str (subseq s 1)))))
           (multiple-value-bind (v ok dbl) (%fth-parse-integer str b)
             (cond ((and ok dbl) (values :double v))
                   (ok (values :int (%fs32 v)))
                   ((and (= b 10) (= base 10) (find-if (lambda (c) (or (char= c #\e) (char= c #\E))) str))
                    (let ((x (%fth-parse-float str))) (and x (values :float x))))
                   (t nil)))))))))

(defun %fth-local-index (f name)
  (cdr (assoc (%fth-key name) (fth-clocals f) :test #'string=)))

(defun %fth-process-token (f name)
  "Interpret or compile the token NAME."
  (let* ((st (%fth-state f)) (compiling (/= st 0)) (w (%fth-find f name)))
    (cond
      ((and compiling (fth-clocals f) (%fth-local-index f name))
       (%fth-emit f 9) (%fth-emit f (%fth-local-index f name)))
      (w (cond ((not compiling)
                (when (fword-compile-only w) (%fth-throw -14 name))
                (%fth-execute f w))
               ((fword-immediate w) (%fth-execute f w))
               (t (%fth-compile-word f w))))
      (t (multiple-value-bind (kind v) (%fth-parse-number f name)
           (case kind
             (:int (if compiling (%fth-emit-literal f v) (%fpush f v)))
             (:double (if compiling (progn (%fth-emit-literal f (%fs32 v)) (%fth-emit-literal f (%fs32 (ash v -32))))
                          (%fpush-d f v)))
             (:float (if compiling (progn (%fth-emit f 14) (%fth-emit f v)) (%fpush-f f v)))
             (t (%fth-throw -13 name))))))))

(defun %fth-interpret (f)
  "Interpret the current input source until its parse area is exhausted."
  (loop
    (multiple-value-bind (a n) (%fth-parse-name f)
      (when (zerop n) (return))
      (%fth-process-token f (%fth-string f a n)))))
