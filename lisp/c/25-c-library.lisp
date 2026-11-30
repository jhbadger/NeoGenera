;;;; 25-c-library.lisp -- the C Tool Kit: the standard library and its headers.
;;;;
;;;; The library functions are Lisp functions working on the C representation of 20-c-runtime.lisp; the standard
;;;; headers are C text (prototypes, macros and typedefs) kept in *C-SYSTEM-HEADERS*, so programs that include them
;;;; are type-checked against real prototypes.  A FILE * is a CFILE.  Characters are bytes: text written to a Lisp
;;;; stream is decoded from UTF-8, and characters read are encoded, so non-ASCII text survives a round trip.

(in-package :cl)

(defvar *c-stdin* nil "The FILE * stdin of the running C program.")
(defvar *c-stdout* nil "The FILE * stdout of the running C program.")
(defvar *c-stderr* nil "The FILE * stderr of the running C program.")
(defvar *c-open-files* nil "FILEs opened by fopen in the running program, closed when it ends.")
(defvar *c-pathname-defaults* "" "The directory that file names in fopen are relative to.")
(defvar *c-rand-state* 1)
(defvar *c-atexit* nil "Functions registered with atexit, last first.")
(defvar *c-strtok-state* nil)

(defun %clib (c-name lisp-fn) (setf (gethash c-name *c-library*) lisp-fn))

(dolist (v '(("stdin" . *c-stdin*) ("stdout" . *c-stdout*) ("stderr" . *c-stderr*) ("errno" . *c-errno*)))
  (setf (gethash (car v) *c-library-variables*) (cdr v)))

;;; ---- FILE --------------------------------------------------------------------------------------------------

(defstruct (cfile (:constructor %make-cfile) (:copier nil))
  name stream (direction :input) (eof nil) (error nil) (unget nil) (inbytes nil) (outbytes nil) reader owned binary
  (closed nil) (temp nil))

(defmethod print-object ((f cfile) s) (format s "#<C FILE ~A~@[ (closed)~]>" (or (cfile-name f) "?") (cfile-closed f)))

(defun %cf-check (f what)
  (cond ((and (cfile-p f) (not (cfile-closed f))) f)
        ((cfile-p f) (%crerror "~A: the file ~A has been closed" what (cfile-name f)))
        ((null f) (%crerror "~A: the FILE * is a null pointer" what))
        (t (%cr-check-value f (format nil "The FILE * given to ~A" what)) (%crerror "~A: ~S is not a FILE *" what f))))

(defun %cf-getbyte (f)
  "The next byte of F (0..255), or -1 at the end of the file."
  (cond ((cfile-unget f) (pop (cfile-unget f)))
        ((cfile-inbytes f) (pop (cfile-inbytes f)))
        ((cfile-eof f) -1)
        ((cfile-reader f)
         (let ((line (funcall (cfile-reader f))))
           (if (eq line :eof) (progn (setf (cfile-eof f) t) -1)
               (let ((bytes (append (%cr-lisp->bytes line) (list 10))))
                 (setf (cfile-inbytes f) (cdr bytes))
                 (car bytes)))))
        ((null (cfile-stream f)) (setf (cfile-eof f) t) -1)
        (t (let ((c (read-char (cfile-stream f) nil :eof)))
             (cond ((eq c :eof) (setf (cfile-eof f) t) -1)
                   ((cfile-binary f) (logand (char-code c) #xFF))
                   (t (let ((bytes (%cx-utf8-bytes (char-code c))))
                        (setf (cfile-inbytes f) (cdr bytes))
                        (car bytes))))))))

(defun %cf-ungetbyte (f b) (when (>= b 0) (push b (cfile-unget f)) (setf (cfile-eof f) nil)) b)

(defun %cf-putbyte (f b)
  (let ((b (logand b #xFF)) (s (cfile-stream f)))
    (unless s (%crerror "The file ~A is not open for writing" (cfile-name f)))
    (cond ((cfile-binary f) (write-char (code-char b) s))
          ((and (< b #x80) (null (cfile-outbytes f))) (write-char (code-char b) s))
          (t (setf (cfile-outbytes f) (append (cfile-outbytes f) (list b)))
             (let* ((bs (cfile-outbytes f)) (b0 (car bs))
                    (need (cond ((= (logand b0 #xE0) #xC0) 2) ((= (logand b0 #xF0) #xE0) 3) ((= (logand b0 #xF8) #xF0) 4) (t 1))))
               (cond ((and (> (length bs) 1) (not (= (logand (car (last bs)) #xC0) #x80)))
                      ;; not a valid sequence: the bytes stand for themselves
                      (setf (cfile-outbytes f) nil)
                      (dolist (x (butlast bs)) (write-char (code-char x) s))
                      (%cf-putbyte f (car (last bs))))
                     ((>= (length bs) need)
                      (setf (cfile-outbytes f) nil)
                      (write-string (%cr-decode-utf8 bs) s))))))
    b))

(defun %cf-write-bytes (f bytes) (dolist (b bytes) (%cf-putbyte f b)))

(defun %cf-output (f what)
  (let ((f (%cf-check f what)))
    (unless (member (cfile-direction f) '(:output :io)) (%crerror "~A: the file ~A is not open for writing" what (cfile-name f)))
    f))
(defun %cf-input (f what)
  (let ((f (%cf-check f what)))
    (unless (member (cfile-direction f) '(:input :io)) (%crerror "~A: the file ~A is not open for reading" what (cfile-name f)))
    f))

(defun %c-terminal-reader ()
  "A function returning the next line typed by the user (or :EOF): in the window Listener, read with its input line."
  (let ((in *standard-input*) (out *standard-output*) (listener (and (boundp '*current-listener*) *current-listener*)))
    (lambda ()
      (finish-output out)
      (if (and listener (fboundp '%interactive-listener-p) (funcall '%interactive-listener-p listener out) (fboundp '%pascal-listener-line))
          (funcall '%pascal-listener-line listener)
          (read-line in nil :eof)))))

(defun %c-make-std-files (input output)
  "(values stdin stdout stderr) for a run with the INPUT and OUTPUT options: a stream, a file name or NIL."
  (let ((in (cond ((streamp input) (%make-cfile :name "stdin" :stream input :direction :input))
                  (input (let ((s (open (namestring (merge-pathnames input (pathname (or *c-pathname-defaults* "")))))))
                           (%make-cfile :name "stdin" :stream s :direction :input :owned t)))
                  (t (%make-cfile :name "stdin" :reader (%c-terminal-reader) :direction :input))))
        (out (cond ((streamp output) (%make-cfile :name "stdout" :stream output :direction :output))
                   (output (%make-cfile :name "stdout" :direction :output :owned t
                                        :stream (open (namestring (merge-pathnames output (pathname (or *c-pathname-defaults* ""))))
                                                      :direction :output :if-exists :supersede :if-does-not-exist :create)))
                   (t (%make-cfile :name "stdout" :stream *standard-output* :direction :output)))))
    (values in out (if (and (streamp output) (not (eq output *standard-output*)))
                       (%make-cfile :name "stderr" :stream output :direction :output)
                       (%make-cfile :name "stderr" :stream *error-output* :direction :output)))))

;;; ---- printf ---------------------------------------------------------------------------------------------------

(defun %cf-digits (n base upper)
  (let ((s (if (= n 0) "0" (string-downcase (write-to-string n :base base :radix nil)))))
    (if upper (string-upcase s) s)))

(defun %cf-pad (body sign prefix width left zero)
  "SIGN, PREFIX and BODY padded to WIDTH."
  (let* ((len (+ (length sign) (length prefix) (length body))) (pad (if (and width (> width len)) (- width len) 0)))
    (cond (left (%string-concat sign prefix body (make-string pad :initial-element #\Space)))
          (zero (%string-concat sign prefix (make-string pad :initial-element #\0) body))
          (t (%string-concat (make-string pad :initial-element #\Space) sign prefix body)))))

(defun %cf-fixed (r prec)
  "The non-negative rational R written with PREC decimals (rounded to nearest, ties to even)."
  (let* ((scaled (round (* r (expt 10 prec)))) (s (format nil "~D" scaled)))
    (if (= prec 0) s
        (let ((s (if (<= (length s) prec) (%string-concat (make-string (- (+ prec 1) (length s)) :initial-element #\0) s) s)))
          (%string-concat (subseq s 0 (- (length s) prec)) "." (subseq s (- (length s) prec)))))))

(defun %cf-exponent-form (r prec)
  "(values digits exponent) for the non-negative rational R in d.ddd form with PREC decimals: DIGITS has PREC+1 digits."
  (if (= r 0) (values (make-string (+ prec 1) :initial-element #\0) 0)
      (let ((e (floor (log (float r 1d0) 10))))
        (when (>= r (expt 10 (+ e 1))) (setq e (+ e 1)))
        (when (< r (expt 10 e)) (setq e (- e 1)))
        (let ((m (round (* r (expt 10 (- prec e))))))
          (when (>= m (expt 10 (+ prec 1))) (setq e (+ e 1) m (round (* r (expt 10 (- prec e))))))
          (values (format nil "~D" m) e)))))

(defun %cf-e (r prec upper alt)
  (multiple-value-bind (digits e) (%cf-exponent-form r prec)
    (format nil "~A~:[~;.~]~A~A~A~2,'0D" (subseq digits 0 1) (or (> prec 0) alt) (subseq digits 1) (if upper "E" "e")
            (if (< e 0) "-" "+") (abs e))))

(defun %cf-strip-zeros (s)
  (let ((dot (position #\. s)))
    (if (null dot) s
        (let* ((epos (position-if (lambda (c) (member c '(#\e #\E))) s)) (mant (subseq s 0 (or epos (length s))))
               (rest (if epos (subseq s epos) "")) (trimmed (string-right-trim "0" mant)))
          (%string-concat (string-right-trim "." trimmed) rest)))))

(defun %cf-g (r prec upper alt)
  (let* ((p (if (= prec 0) 1 prec)))
    (multiple-value-bind (digits x) (%cf-exponent-form r (- p 1))
      (declare (ignore digits))
      (let ((s (if (and (< x p) (>= x -4)) (%cf-fixed r (- p 1 x)) (%cf-e r (- p 1) upper alt))))
        (if alt s (%cf-strip-zeros s))))))

(defun %cf-format (fmt args &optional (what "printf"))
  "The bytes printf writes for the format FMT (a list of bytes) and the arguments ARGS: (values bytes)."
  (let ((out nil) (fs fmt) (args args))
    (flet ((emit-string (s) (dolist (b (%cr-lisp->bytes s)) (push b out)))
           (next-arg (conv)
             (when (null args) (%crerror "~A: the format needs more arguments (for %~A)" what (code-char conv)))
             (let ((a (pop args))) (when (eq a '%cundef) (%crerror "~A: an argument (for %~A) has not been given a value" what (code-char conv))) a)))
      (loop
        (when (null fs) (return))
        (let ((b (pop fs)))
          (if (/= b 37)                               ; not %
              (push b out)
              (let ((left nil) (plus nil) (space nil) (alt nil) (zero nil) (width nil) (prec nil) (len nil))
                (loop (case (and fs (code-char (car fs)))
                        (#\- (setq left t)) (#\+ (setq plus t)) (#\Space (setq space t)) (#\# (setq alt t)) (#\0 (setq zero t))
                        (t (return)))
                      (pop fs))
                (cond ((and fs (= (car fs) 42)) (pop fs) (setq width (next-arg 42))
                       (unless (integerp width) (%crerror "~A: the width given by * must be an int" what))
                       (when (< width 0) (setq left t width (- width))))
                      (t (loop (unless (and fs (<= 48 (car fs) 57)) (return)) (setq width (+ (* 10 (or width 0)) (- (pop fs) 48))))))
                (when (and fs (= (car fs) 46))
                  (pop fs) (setq prec 0)
                  (cond ((and fs (= (car fs) 42)) (pop fs) (setq prec (next-arg 42)) (when (< prec 0) (setq prec nil)))
                        (t (loop (unless (and fs (<= 48 (car fs) 57)) (return)) (setq prec (+ (* 10 prec) (- (pop fs) 48)))))))
                (loop (let ((c (and fs (code-char (car fs)))))
                        (cond ((member c '(#\h #\l #\L #\q #\j #\z #\t))
                               (pop fs) (setq len (cond ((and (eql c #\h) (eq len :h)) :hh) ((eql c #\h) :h)
                                                        ((and (eql c #\l) (eq len :l)) :ll) ((member c '(#\l #\q #\j #\z #\t)) :l) (t :big))))
                              (t (return)))))
                (when (null fs) (%crerror "~A: the format ends in the middle of a conversion" what))
                (let ((conv (pop fs)))
                  (case (code-char conv)
                    (#\% (push 37 out))
                    ((#\d #\i)
                     (let ((v (next-arg conv)))
                       (unless (integerp v) (%crerror "~A: %~A needs an integer, not ~A" what (code-char conv) (%cf-describe-arg v)))
                       (setq v (case len (:hh (%cr-s8 v)) (:h (%cr-s16 v)) (t v)))
                       (let* ((digits (if (and prec (= prec 0) (= v 0)) "" (%cf-digits (abs v) 10 nil)))
                              (digits (if (and prec (< (length digits) prec)) (%string-concat (make-string (- prec (length digits)) :initial-element #\0) digits) digits)))
                         (emit-string (%cf-pad digits (cond ((< v 0) "-") (plus "+") (space " ") (t "")) "" width left (and zero (not prec)))))))
                    ((#\u #\o #\x #\X)
                     (let ((v (next-arg conv)))
                       (unless (integerp v) (%crerror "~A: %~A needs an integer, not ~A" what (code-char conv) (%cf-describe-arg v)))
                       (setq v (case len (:hh (%cr-u8 v)) (:h (%cr-u16 v)) ((:l :ll) (%cr-u64 v)) (t (if (> v 4294967295) (%cr-u64 v) (%cr-u32 v)))))
                       (let* ((c (code-char conv)) (base (case c (#\o 8) ((#\x #\X) 16) (t 10)))
                              (digits (if (and prec (= prec 0) (= v 0)) "" (%cf-digits v base (char= c #\X))))
                              (digits (if (and prec (< (length digits) prec)) (%string-concat (make-string (- prec (length digits)) :initial-element #\0) digits) digits))
                              (digits (if (and alt (char= c #\o) (not (and (> (length digits) 0) (char= (char digits 0) #\0)))) (%string-concat "0" digits) digits)))
                         (emit-string (%cf-pad digits "" (if (and alt (/= v 0) (member c '(#\x #\X))) (if (char= c #\X) "0X" "0x") "")
                                               width left (and zero (not prec)))))))
                    (#\c (let ((v (next-arg conv)))
                           (unless (integerp v) (%crerror "~A: %c needs a character code, not ~A" what (%cf-describe-arg v)))
                           (let ((pad (if (and width (> width 1)) (- width 1) 0)))
                             (unless left (dotimes (i pad) (push 32 out)))
                             (push (logand v #xFF) out)
                             (when left (dotimes (i pad) (push 32 out))))))
                    (#\s (let* ((v (next-arg conv))
                                (bytes (if (null v) (%cr-lisp->bytes "(null)") (%c-string-arg v what)))
                                (bytes (if (and prec (< prec (length bytes))) (subseq bytes 0 prec) bytes))
                                (pad (if (and width (> width (length bytes))) (- width (length bytes)) 0)))
                           (unless left (dotimes (i pad) (push 32 out)))
                           (dolist (x bytes) (push x out))
                           (when left (dotimes (i pad) (push 32 out)))))
                    ((#\f #\F #\e #\E #\g #\G)
                     (let ((v (next-arg conv)))
                       (unless (realp v) (%crerror "~A: %~A needs a floating value, not ~A" what (code-char conv) (%cf-describe-arg v)))
                       (let* ((c (code-char conv)) (p (or prec 6)) (r (abs (rational v)))
                              (body (case c ((#\f #\F) (let ((s (%cf-fixed r p))) (if (and alt (= p 0)) (%string-concat s ".") s)))
                                      ((#\e #\E) (%cf-e r p (char= c #\E) alt))
                                      (t (%cf-g r p (char= c #\G) alt)))))
                         (emit-string (%cf-pad body (cond ((or (< v 0) (and (zerop v) (minusp (float-sign (float v 1d0))))) "-") (plus "+") (space " ") (t ""))
                                               "" width left zero)))))
                    (#\p (let ((v (next-arg conv)))
                           (emit-string (%cf-pad (if (null v) "(nil)" (%string-concat "0x" (%cf-digits (%cr-ptr->int v) 16 nil))) "" "" width left nil))))
                    (#\n (let ((v (next-arg conv))) (%cr-store v (length out))))
                    (t (%crerror "~A: unknown conversion %~A" what (code-char conv)))))))))
      (nreverse out))))

(defun %cf-describe-arg (v)
  (cond ((floatp v) (format nil "the floating value ~A" v))
        ((integerp v) (format nil "the integer ~D" v))
        ((or (null v) (consp v)) (%cr-describe-pointer v))
        (t (format nil "~S" v))))

(defun %c-string-arg (p what)
  (unless (or (consp p)) (%crerror "~A: ~A is not a string" what (%cf-describe-arg p)))
  (%cr-string-bytes p))

(defun %c-vargs (ap) (if (and (consp ap) (eq (car ap) :va)) (cdr ap) (%crerror "The va_list has not been started with va_start")))

(defun %clib-printf (fmt &rest args) (let ((bytes (%cf-format (%cr-string-bytes fmt "format") args))) (%cf-write-bytes (%cf-output *c-stdout* "printf") bytes) (length bytes)))
(defun %clib-fprintf (f fmt &rest args) (let ((bytes (%cf-format (%cr-string-bytes fmt "format") args "fprintf"))) (%cf-write-bytes (%cf-output f "fprintf") bytes) (length bytes)))
(defun %clib-vprintf (fmt ap) (apply #'%clib-printf fmt (%c-vargs ap)))
(defun %clib-vfprintf (f fmt ap) (apply #'%clib-fprintf f fmt (%c-vargs ap)))

(defun %c-store-bytes (buf bytes limit what)
  "Store BYTES and a null into the char array BUF (at most LIMIT bytes in all, when LIMIT is given)."
  (let ((bytes (if (and limit (>= (length bytes) limit)) (subseq bytes 0 (max 0 (- limit 1))) bytes)) (i 0))
    (when (or (null limit) (> limit 0))
      (let ((c (%cr-container-of buf what)) (base (cdr buf)))
        (unless (%cr-index-ok c (+ base (length bytes) 1))
          (%crerror "~A: the buffer is too small for ~D characters (it has room for ~D)" what (+ 1 (length bytes)) (max 0 (- (%cr-count c) base))))
        (dolist (b bytes) (%cr-store-at c (+ base i) (if (> b 127) (- b 256) b)) (setq i (+ i 1)))
        (%cr-store-at c (+ base i) 0)))
    (length bytes)))

(defun %clib-sprintf (buf fmt &rest args)
  (let ((bytes (%cf-format (%cr-string-bytes fmt "format") args "sprintf"))) (%c-store-bytes buf bytes nil "sprintf") (length bytes)))
(defun %clib-snprintf (buf n fmt &rest args)
  (let ((bytes (%cf-format (%cr-string-bytes fmt "format") args "snprintf"))) (when (> n 0) (%c-store-bytes buf bytes n "snprintf")) (length bytes)))
(defun %clib-vsprintf (buf fmt ap) (apply #'%clib-sprintf buf fmt (%c-vargs ap)))
(defun %clib-vsnprintf (buf n fmt ap) (apply #'%clib-snprintf buf n fmt (%c-vargs ap)))

(defun %clib-puts (s) (let ((f (%cf-output *c-stdout* "puts"))) (%cf-write-bytes f (%cr-string-bytes s)) (%cf-putbyte f 10) 1))
(defun %clib-fputs (s f) (%cf-write-bytes (%cf-output f "fputs") (%cr-string-bytes s)) 1)
(defun %clib-putchar (c) (%cf-putbyte (%cf-output *c-stdout* "putchar") c) (logand c #xFF))
(defun %clib-fputc (c f) (%cf-putbyte (%cf-output f "fputc") c) (logand c #xFF))
(defun %clib-getchar () (%cf-getbyte (%cf-input *c-stdin* "getchar")))
(defun %clib-fgetc (f) (%cf-getbyte (%cf-input f "fgetc")))
(defun %clib-ungetc (c f) (if (< c 0) -1 (%cf-ungetbyte (%cf-input f "ungetc") (logand c #xFF))))
(defun %clib-feof (f) (let ((f (%cf-check f "feof"))) (if (and (cfile-eof f) (null (cfile-unget f)) (null (cfile-inbytes f))) 1 0)))
(defun %clib-ferror (f) (if (cfile-error (%cf-check f "ferror")) 1 0))
(defun %clib-clearerr (f) (let ((f (%cf-check f "clearerr"))) (setf (cfile-eof f) nil (cfile-error f) nil)) nil)
(defun %clib-fflush (f) (if (null f) (progn (finish-output) 0) (let ((s (cfile-stream (%cf-check f "fflush")))) (when (and s (output-stream-p s)) (finish-output s)) 0)))

(defun %clib-fgets (buf n f)
  (let ((f (%cf-input f "fgets")) (bytes nil) (k 0))
    (when (<= n 0) (return-from %clib-fgets nil))
    (loop
      (when (>= k (- n 1)) (return))
      (let ((b (%cf-getbyte f)))
        (when (< b 0) (return))
        (push b bytes) (setq k (+ k 1))
        (when (= b 10) (return))))
    (if (and (null bytes) (>= k 0) (cfile-eof f)) nil
        (progn (%c-store-bytes buf (nreverse bytes) nil "fgets") buf))))

(defun %clib-perror (s)
  (let ((f (%cf-output *c-stderr* "perror")))
    (when (and s (consp s)) (let ((b (%cr-string-bytes s))) (when b (%cf-write-bytes f b) (%cf-write-bytes f (%cr-lisp->bytes ": ")))))
    (%cf-write-bytes f (%cr-lisp->bytes (%c-strerror-text *c-errno*)))
    (%cf-putbyte f 10)
    nil))

(defun %c-strerror-text (n)
  (case n (0 "Success") (1 "Operation not permitted") (2 "No such file or directory") (9 "Bad file descriptor")
        (12 "Cannot allocate memory") (13 "Permission denied") (22 "Invalid argument") (33 "Numerical argument out of domain")
        (34 "Numerical result out of range") (t (format nil "Unknown error ~D" n))))

(defun %clib-strerror (n) (%cr-make-string (%c-strerror-text n)))

(defun %clib-fopen (name mode)
  (let* ((path (%cr-lisp-string name)) (m (%cr-lisp-string mode))
         (path (if (and (> (length path) 0) (member (char path 0) '(#\/ #\~))) path (%string-concat (or *c-pathname-defaults* "") path)))
         (binary (find #\b m)) (plus (find #\+ m)))
    (handler-case
        (let ((f (case (and (> (length m) 0) (char m 0))
                   (#\r (if (probe-file path)
                            (%make-cfile :name path :stream (open path) :direction (if plus :io :input) :owned t :binary binary)
                            (progn (setq *c-errno* 2) (return-from %clib-fopen nil))))
                   (#\w (%make-cfile :name path :stream (open path :direction :output :if-exists :supersede :if-does-not-exist :create)
                                     :direction :output :owned t :binary binary))
                   (#\a (%make-cfile :name path :stream (open path :direction :output :if-exists :append :if-does-not-exist :create)
                                     :direction :output :owned t :binary binary))
                   (t (%crerror "fopen: the mode ~S is not \"r\", \"w\" or \"a\"" m)))))
          (push f *c-open-files*)
          f)
      (c-runtime-error (e) (error e))
      (error () (setq *c-errno* 13) nil))))

(defun %clib-fclose (f)
  (let ((f (%cf-check f "fclose")))
    (when (and (cfile-owned f) (cfile-stream f)) (close (cfile-stream f)))
    (when (cfile-temp f) (ignore-errors (delete-file (cfile-name f))))
    (setf (cfile-closed f) t)
    (setq *c-open-files* (remove f *c-open-files*))
    0))

(defun %clib-remove (name) (let ((p (%cr-lisp-string name))) (if (and (probe-file p) (ignore-errors (delete-file p) t)) 0 (progn (setq *c-errno* 2) -1))))
(defun %clib-rename (a b) (if (ignore-errors (rename-file (%cr-lisp-string a) (%cr-lisp-string b)) t) 0 (progn (setq *c-errno* 2) -1)))

(defun %clib-fwrite (p size n f)
  "fwrite: the elements are written as bytes (char arrays) or as their Lisp printed form, one per line (others)."
  (let* ((f (%cf-output f "fwrite")) (c (%cr-container-of p "fwrite")) (d (%cr-elem-desc c)) (count (floor (* size n) (max 1 (%cr-elem-size-of c)))))
    (dotimes (k count)
      (let ((x (%cr-load-at c (+ (cdr p) k))))
        (if (member d '(:i8 :u8 :raw :bool))
            (%cf-putbyte f x)
            (let ((s (prin1-to-string x))) (dolist (b (%cr-lisp->bytes s)) (%cf-putbyte f b)) (%cf-putbyte f 10)))))
    (if (> size 0) (floor (* count (%cr-elem-size-of c)) size) 0)))

(defun %clib-fread (p size n f)
  (let* ((f (%cf-input f "fread")) (c (%cr-container-of p "fread")) (d (%cr-elem-desc c)) (count (floor (* size n) (max 1 (%cr-elem-size-of c)))) (got 0))
    (dotimes (k count)
      (if (member d '(:i8 :u8 :raw :bool))
          (let ((b (%cf-getbyte f))) (when (< b 0) (return)) (%cr-store-at c (+ (cdr p) k) (if (and (eq d :i8) (> b 127)) (- b 256) b)))
          (let ((bytes nil))
            (loop (let ((b (%cf-getbyte f))) (when (or (< b 0) (= b 10)) (return)) (push b bytes)))
            (when (null bytes) (return))
            (%cr-store-at c (+ (cdr p) k) (let ((*read-eval* nil)) (read-from-string (%cr-decode-utf8 (nreverse bytes)))))))
      (setq got (+ got 1)))
    (if (> size 0) (floor (* got (%cr-elem-size-of c)) size) 0)))

(defun %clib-fseek (f off whence)
  (let* ((f (%cf-check f "fseek")) (s (cfile-stream f)))
    (setf (cfile-unget f) nil (cfile-inbytes f) nil (cfile-eof f) nil)
    (if (and s (ignore-errors (file-position s (case whence (0 off) (1 (+ (file-position s) off)) (t (+ (file-length s) off)))))) 0 -1)))
(defun %clib-ftell (f) (let ((s (cfile-stream (%cf-check f "ftell")))) (or (and s (ignore-errors (- (file-position s) (length (cfile-unget f))))) -1)))
(defun %clib-rewind (f) (%clib-fseek f 0 0) nil)
(defun %clib-setvbuf (&rest args) (declare (ignore args)) 0)
(defun %clib-setbuf (&rest args) (declare (ignore args)) nil)

;;; ---- scanf ------------------------------------------------------------------------------------------------------

(defun %cf-space-p (b) (member b '(32 9 10 11 12 13)))

(defun %cf-scan (f fmt args)
  "scanf reading from the CFILE F: the number of values assigned, or -1 when the input ends before the first."
  (let ((fs fmt) (assigned 0) (consumed 0) (started nil))
    (labels ((get () (let ((b (%cf-getbyte f))) (when (>= b 0) (setq consumed (+ consumed 1))) b))
             (unget (b) (when (>= b 0) (setq consumed (- consumed 1)) (%cf-ungetbyte f b)))
             (peek () (let ((b (%cf-getbyte f))) (%cf-ungetbyte f b) b))
             (skip-space () (loop (let ((b (get))) (unless (and (>= b 0) (%cf-space-p b)) (unget b) (return)))))
             (finish () (return-from %cf-scan (if (and (= assigned 0) (not started) (< (peek) 0)) -1 assigned)))
             (store (p v) (unless p (%crerror "scanf: more conversions than arguments")) (%cr-store p v)))
      (loop
        (when (null fs) (return assigned))
        (let ((b (pop fs)))
          (cond
            ((%cf-space-p b) (skip-space))
            ((/= b 37) (let ((c (get))) (unless (= c b) (unget c) (finish))))
            (t
             (let ((suppress nil) (width nil) (len nil))
               (when (and fs (= (car fs) 42)) (pop fs) (setq suppress t))
               (loop (unless (and fs (<= 48 (car fs) 57)) (return)) (setq width (+ (* 10 (or width 0)) (- (pop fs) 48))))
               (loop (let ((c (and fs (code-char (car fs)))))
                       (cond ((member c '(#\h #\l #\L #\q #\j #\z #\t))
                              (pop fs) (setq len (cond ((and (eql c #\h) (eq len :h)) :hh) ((eql c #\h) :h) ((eql c #\L) :big) (t :l))))
                             (t (return)))))
               (let ((conv (code-char (pop fs))))
                 (flet ((target () (if suppress nil (or (pop args) (%crerror "scanf: more conversions than arguments")))))
                   (case conv
                     (#\% (skip-space) (let ((c (get))) (unless (= c 37) (unget c) (finish))))
                     (#\n (unless suppress (store (target) consumed)))
                     ((#\d #\i #\u #\o #\x #\X)
                      (skip-space)
                      (let ((text nil) (n 0) (limit (or width 1000000)) (base (case conv (#\o 8) ((#\x #\X) 16) (#\i 0) (t 10))))
                        (flet ((take () (push (get) text) (setq n (+ n 1))))
                          (when (and (< n limit) (member (peek) '(43 45))) (take))
                          (when (and (member base '(0 16)) (< n limit) (eql (peek) 48))
                            (take)
                            (if (and (< n limit) (member (peek) '(120 88))) (progn (take) (setq base 16)) (when (= base 0) (setq base 8))))
                          (when (= base 0) (setq base 10))
                          (loop (let ((c (peek))) (unless (and (< n limit) (>= c 0) (digit-char-p (code-char c) base)) (return)) (take))))
                        (let* ((s (map 'string #'code-char (nreverse text)))
                               (digits (string-left-trim "+-" s))
                               (digits (if (and (= base 16) (> (length digits) 1) (char-equal (char digits 1) #\x)) (subseq digits 2) digits))
                               (v (and (> (length digits) 0) (ignore-errors (parse-integer digits :radix base)))))
                          (unless v
                            (if (string= s "0") (setq v 0)
                                (progn (dolist (c (reverse (coerce s 'list))) (unget (char-code c))) (finish))))
                          (setq started t)
                          (when (and (> (length s) 0) (char= (char s 0) #\-)) (setq v (- v)))
                          (unless suppress
                            (store (target) (case len (:hh (if (member conv '(#\d #\i)) (%cr-s8 v) (%cr-u8 v)))
                                              (:h (if (member conv '(#\d #\i)) (%cr-s16 v) (%cr-u16 v)))
                                              (:l (if (member conv '(#\d #\i)) (%cr-s64 v) (%cr-u64 v)))
                                              (t (if (member conv '(#\d #\i)) (%cr-s32 v) (%cr-u32 v)))))
                            (setq assigned (+ assigned 1))))))
                     ((#\f #\e #\g #\E #\G #\a)
                      (skip-space)
                      (let ((text nil) (n 0) (limit (or width 1000000)) (seen-e nil) (seen-dot nil) (digits 0))
                        (flet ((take () (push (get) text) (setq n (+ n 1))))
                          (when (and (< n limit) (member (peek) '(43 45))) (take))
                          (loop (let ((c (peek)))
                                  (cond ((>= n limit) (return))
                                        ((and (>= c 0) (digit-char-p (code-char c))) (take) (setq digits (+ digits 1)))
                                        ((and (= c 46) (not seen-dot) (not seen-e)) (take) (setq seen-dot t))
                                        ((and (member c '(101 69)) (not seen-e) (> digits 0)) (take) (setq seen-e t)
                                         (when (and (< n limit) (member (peek) '(43 45))) (take)))
                                        (t (return))))))
                        (let* ((s (map 'string #'code-char (nreverse text))))
                          (when (= digits 0) (dolist (c (reverse (coerce s 'list))) (unget (char-code c))) (finish))
                          (setq started t)
                          (let* ((neg (and (> (length s) 0) (char= (char s 0) #\-)))
                                 (body (string-left-trim "+-" s))
                                 (body (string-right-trim "eE+-" body))
                                 (v (%cx-parse-float (if (char= (char body 0) #\.) (%string-concat "0" body) body) (length body) nil
                                                     (%make-ctoken :text body :start 0 :end 0 :line 0 :col 0))))
                            (unless suppress
                              (store (target) (let ((x (if neg (- v) v))) (if (member len '(:l :big)) x (%cr-f32 x))))
                              (setq assigned (+ assigned 1)))))))
                     ((#\s #\c #\[)
                      (let ((set nil) (negate nil))
                        (when (char= conv #\[)
                          (when (and fs (= (car fs) 94)) (pop fs) (setq negate t))
                          (when (and fs (= (car fs) 93)) (push 93 set) (pop fs))
                          (loop (when (null fs) (%crerror "scanf: the %[ set is not closed"))
                                (let ((c (pop fs)))
                                  (when (= c 93) (return))
                                  (if (and fs (= (car fs) 45) (cdr fs) (/= (cadr fs) 93))
                                      (progn (pop fs) (let ((hi (pop fs))) (loop for x from c to hi do (push x set))))
                                      (push c set)))))
                        (unless (char= conv #\c) (when (char= conv #\s) (skip-space)))
                        (let ((bytes nil) (n 0) (limit (or width (if (char= conv #\c) 1 1000000))))
                          (loop
                            (when (>= n limit) (return))
                            (let ((c (get)))
                              (when (or (< c 0)
                                        (and (char= conv #\s) (%cf-space-p c))
                                        (and (char= conv #\[) (if negate (member c set) (not (member c set)))))
                                (unget c) (return))
                              (push c bytes) (setq n (+ n 1))))
                          (when (= n 0) (finish))
                          (setq started t)
                          (unless suppress
                            (let ((p (target)) (i 0))
                              (dolist (x (nreverse bytes)) (%cr-storei p i (if (> x 127) (- x 256) x)) (setq i (+ i 1)))
                              (unless (char= conv #\c) (%cr-storei p i 0)))
                            (setq assigned (+ assigned 1))))))
                     (t (%crerror "scanf: unknown conversion %~A" conv))))))))))
      assigned)))

(defun %clib-scanf (fmt &rest args) (%cf-scan (%cf-input *c-stdin* "scanf") (%cr-string-bytes fmt "format") args))
(defun %clib-fscanf (f fmt &rest args) (%cf-scan (%cf-input f "fscanf") (%cr-string-bytes fmt "format") args))
(defun %clib-sscanf (s fmt &rest args)
  (%cf-scan (%make-cfile :name "string" :inbytes (%cr-string-bytes s) :eof t) (%cr-string-bytes fmt "format") args))

;;; ---- stdlib ---------------------------------------------------------------------------------------------------

(%clib "malloc" '%cr-malloc)
(defun %clib-calloc (n size) (%cr-malloc (* n size) t))
(%clib "realloc" '%cr-realloc)
(%clib "free" '%cr-free)

(defun %c-number-prefix (bytes base)
  "(values value length) of the integer at the start of BYTES (after white space) in BASE (0: from its prefix)."
  (let ((i 0) (n (length bytes)) (neg nil) (v 0) (digits 0) (start 0) (bs (coerce bytes 'vector)))
    (loop (if (and (< i n) (%cf-space-p (svref bs i))) (setq i (+ i 1)) (return)))
    (setq start i)
    (when (and (< i n) (member (svref bs i) '(43 45))) (setq neg (= (svref bs i) 45) i (+ i 1)))
    (when (and (member base '(0 16)) (< (+ i 1) n) (= (svref bs i) 48) (member (svref bs (+ i 1)) '(120 88))
               (< (+ i 2) n) (digit-char-p (code-char (svref bs (+ i 2))) 16))
      (setq i (+ i 2) base 16))
    (when (= base 0) (setq base (if (and (< i n) (= (svref bs i) 48)) 8 10)))
    (loop (let ((d (and (< i n) (digit-char-p (code-char (svref bs i)) base))))
            (unless d (return))
            (setq v (+ (* v base) d) digits (+ digits 1) i (+ i 1))))
    (declare (ignorable start))
    (if (= digits 0) (values 0 0) (values (if neg (- v) v) i))))

(defun %c-set-endptr (endptr p len) (when endptr (%cr-store endptr (if (consp p) (cons (car p) (+ (cdr p) len)) p))))

(defun %clib-atoi (s) (%cr-s32 (values (%c-number-prefix (%cr-string-bytes s) 10))))
(defun %clib-atol (s) (%cr-s64 (values (%c-number-prefix (%cr-string-bytes s) 10))))
(defun %clib-strtol (s endptr base)
  (multiple-value-bind (v len) (%c-number-prefix (%cr-string-bytes s) base)
    (%c-set-endptr endptr s len)
    (cond ((> v 9223372036854775807) (setq *c-errno* 34) 9223372036854775807)
          ((< v -9223372036854775808) (setq *c-errno* 34) -9223372036854775808)
          (t v))))
(defun %clib-strtoul (s endptr base)
  (multiple-value-bind (v len) (%c-number-prefix (%cr-string-bytes s) base)
    (%c-set-endptr endptr s len)
    (%cr-u64 v)))

(defun %c-float-prefix (bytes)
  "(values value length) of the floating constant at the start of BYTES."
  (let* ((bs (coerce bytes 'vector)) (n (length bs)) (i 0) (digits 0) (start 0) (end 0))
    (loop (if (and (< i n) (%cf-space-p (svref bs i))) (setq i (+ i 1)) (return)))
    (setq start i)
    (when (and (< i n) (member (svref bs i) '(43 45))) (setq i (+ i 1)))
    (loop (if (and (< i n) (<= 48 (svref bs i) 57)) (setq i (+ i 1) digits (+ digits 1)) (return)))
    (when (and (< i n) (= (svref bs i) 46))
      (setq i (+ i 1))
      (loop (if (and (< i n) (<= 48 (svref bs i) 57)) (setq i (+ i 1) digits (+ digits 1)) (return))))
    (setq end i)
    (when (and (> digits 0) (< i n) (member (svref bs i) '(101 69)))
      (let ((j (+ i 1)))
        (when (and (< j n) (member (svref bs j) '(43 45))) (setq j (+ j 1)))
        (when (and (< j n) (<= 48 (svref bs j) 57))
          (loop (if (and (< j n) (<= 48 (svref bs j) 57)) (setq j (+ j 1)) (return)))
          (setq end j))))
    (if (= digits 0) (values 0d0 0)
        (let* ((s (map 'string #'code-char (subseq bs start end))) (neg (char= (char s 0) #\-)) (body (string-left-trim "+-" s))
               (body (if (char= (char body 0) #\.) (%string-concat "0" body) body))
               (v (%cx-parse-float body (length body) nil (%make-ctoken :text body :start 0 :end 0 :line 0 :col 0))))
          (values (if neg (- v) v) end)))))

(defun %clib-atof (s) (values (%c-float-prefix (%cr-string-bytes s))))
(defun %clib-strtod (s endptr) (multiple-value-bind (v len) (%c-float-prefix (%cr-string-bytes s)) (%c-set-endptr endptr s len) v))
(defun %clib-strtof (s endptr) (%cr-f32 (%clib-strtod s endptr)))

(defun %clib-abs (n) (abs n))
(defun %clib-fabs (x) (abs (float x 1d0)))
(defun %clib-div (a b) (let ((v (make-array 3))) (setf (svref v 0) '(:struct nil 8 :i32 :i32) (svref v 1) (values (truncate a (if (= b 0) (%crerror "div: division by zero") b))) (svref v 2) (rem a b)) v))
(defun %clib-ldiv (a b) (let ((v (make-array 3))) (setf (svref v 0) '(:struct nil 16 :i64 :i64) (svref v 1) (values (truncate a (if (= b 0) (%crerror "ldiv: division by zero") b))) (svref v 2) (rem a b)) v))

(defun %clib-rand () (setq *c-rand-state* (logand (+ (* *c-rand-state* 1103515245) 12345) #xFFFFFFFF)) (logand (ash *c-rand-state* -16) #x7FFF))
(defun %clib-srand (seed) (setq *c-rand-state* (logand seed #xFFFFFFFF)) nil)

(defun %clib-exit (status) (throw '%c-exit status))
(defun %clib-abort () (%crerror "abort() was called"))
(defun %clib-atexit (f) (push f *c-atexit*) 0)
(defun %clib-getenv (name) (let ((v (getenv (%cr-lisp-string name)))) (and v (%cr-make-string v))))
(defun %clib-system (cmd) (declare (ignore cmd)) -1)
(defun %clib-assert-fail (expr file line)
  (%crerror "Assertion failed: ~A (~A, line ~D)" (%cr-lisp-string expr) (%cr-lisp-string file) line))

(defun %c-element-cells (c i n)
  "The values of elements I..I+N-1 of C, each with a cell so the comparison function gets pointers."
  (let ((d (%cr-elem-desc c)))
    (loop for k below n collect (let ((x (%cr-load-at c (+ i k)))) (cons x (%cr-make-cell x d))))))

(defun %clib-qsort (base n size cmp)
  (declare (ignore size))
  (when (> n 1)
    (let* ((c (%cr-container-of base "qsort")) (i (cdr base)) (fn (%cr-fn cmp)))
      (unless (%cr-index-ok c (+ i n)) (%cr-out-of-bounds c (+ i n -1) "qsort"))
      (let ((sorted (stable-sort (%c-element-cells c i n)
                                 (lambda (a b) (< (funcall fn (cons (cdr a) 0) (cons (cdr b) 0)) 0)))))
        (loop for x in sorted for k from i do (setf (svref c k) (car x))))))
  nil)

(defun %clib-bsearch (key base n size cmp)
  (declare (ignore size))
  (let* ((c (%cr-container-of base "bsearch")) (i0 (cdr base)) (fn (%cr-fn cmp)) (lo 0) (hi (- n 1)))
    (loop
      (when (> lo hi) (return nil))
      (let* ((mid (floor (+ lo hi) 2)) (r (funcall fn key (cons c (+ i0 mid)))))
        (cond ((< r 0) (setq hi (- mid 1))) ((> r 0) (setq lo (+ mid 1))) (t (return (cons c (+ i0 mid)))))))))

;;; ---- string.h -----------------------------------------------------------------------------------------------------

(defun %cs-ref (p what)
  "(values container index) of the char pointer P."
  (unless (consp p) (%cr-bad-pointer p what))
  (values (%cr-container-of p what) (cdr p)))

(defun %clib-strlen (s) (length (%cr-string-bytes s)))

(defun %clib-strcpy (d s) (%c-store-bytes d (%cr-string-bytes s) nil "strcpy") d)
(defun %clib-strncpy (d s n)
  (let* ((bytes (%cr-string-bytes s)) (bytes (if (> (length bytes) n) (subseq bytes 0 n) bytes)))
    (multiple-value-bind (c i) (%cs-ref d "strncpy")
      (unless (%cr-index-ok c (+ i n)) (%crerror "strncpy: the destination has room for fewer than ~D characters" n))
      (dotimes (k n) (%cr-store-at c (+ i k) (let ((b (nth k bytes))) (if b (if (> b 127) (- b 256) b) 0))))))
  d)
(defun %clib-strcat (d s)
  (let ((len (length (%cr-string-bytes d "strcat destination"))))
    (%c-store-bytes (cons (car d) (+ (cdr d) len)) (%cr-string-bytes s) nil "strcat"))
  d)
(defun %clib-strncat (d s n)
  (let* ((len (length (%cr-string-bytes d "strncat destination"))) (bytes (%cr-string-bytes s)))
    (%c-store-bytes (cons (car d) (+ (cdr d) len)) (if (> (length bytes) n) (subseq bytes 0 n) bytes) nil "strncat"))
  d)
(defun %c-compare-bytes (a b)
  (loop
    (cond ((and (null a) (null b)) (return 0)) ((null a) (return -1)) ((null b) (return 1))
          ((< (car a) (car b)) (return -1)) ((> (car a) (car b)) (return 1)))
    (setq a (cdr a) b (cdr b))))
(defun %clib-strcmp (a b) (%c-compare-bytes (%cr-string-bytes a) (%cr-string-bytes b)))
(defun %clib-strncmp (a b n)
  (let ((x (%cr-string-bytes a)) (y (%cr-string-bytes b)))
    (%c-compare-bytes (if (> (length x) n) (subseq x 0 n) x) (if (> (length y) n) (subseq y 0 n) y))))
(defun %clib-strcasecmp (a b)
  (flet ((low (bs) (mapcar (lambda (c) (if (<= 65 c 90) (+ c 32) c)) bs)))
    (%c-compare-bytes (low (%cr-string-bytes a)) (low (%cr-string-bytes b)))))
(defun %clib-strchr (s c)
  (let ((bytes (%cr-string-bytes s)) (c (logand c #xFF)))
    (if (= c 0) (cons (car s) (+ (cdr s) (length bytes)))
        (let ((k (position c bytes))) (and k (cons (car s) (+ (cdr s) k)))))))
(defun %clib-strrchr (s c)
  (let ((bytes (%cr-string-bytes s)) (c (logand c #xFF)))
    (if (= c 0) (cons (car s) (+ (cdr s) (length bytes)))
        (let ((k (position c bytes :from-end t))) (and k (cons (car s) (+ (cdr s) k)))))))
(defun %clib-strstr (s sub)
  (let ((k (search (%cr-string-bytes sub) (%cr-string-bytes s)))) (and k (cons (car s) (+ (cdr s) k)))))
(defun %clib-strspn (s set) (let ((cs (%cr-string-bytes set))) (or (position-if-not (lambda (c) (member c cs)) (%cr-string-bytes s)) (length (%cr-string-bytes s)))))
(defun %clib-strcspn (s set) (let ((cs (%cr-string-bytes set))) (or (position-if (lambda (c) (member c cs)) (%cr-string-bytes s)) (length (%cr-string-bytes s)))))
(defun %clib-strpbrk (s set) (let* ((cs (%cr-string-bytes set)) (k (position-if (lambda (c) (member c cs)) (%cr-string-bytes s)))) (and k (cons (car s) (+ (cdr s) k)))))
(defun %clib-strdup (s) (let ((p (%cr-malloc (+ 1 (length (%cr-string-bytes s)))))) (%c-store-bytes p (%cr-string-bytes s) nil "strdup") p))
(defun %clib-strtok (s delims)
  (let ((p (or s *c-strtok-state*)) (ds (%cr-string-bytes delims)))
    (when (null p) (return-from %clib-strtok nil))
    (let* ((bytes (%cr-string-bytes p)) (start (or (position-if-not (lambda (c) (member c ds)) bytes) (length bytes))))
      (if (= start (length bytes))
          (progn (setq *c-strtok-state* nil) nil)
          (let ((end (position-if (lambda (c) (member c ds)) bytes :start start)))
            (if end
                (progn (%cr-store-at (car p) (+ (cdr p) end) 0) (setq *c-strtok-state* (cons (car p) (+ (cdr p) end 1))))
                (setq *c-strtok-state* nil))
            (cons (car p) (+ (cdr p) start)))))))
(defun %clib-memchr (s c n)
  (let ((c (logand c #xFF)))
    (dotimes (k n nil) (when (= (logand (%cr-loadi s k) #xFF) c) (return (cons (car s) (+ (cdr s) k)))))))

;;; ---- ctype.h -------------------------------------------------------------------------------------------------------

(defmacro %c-ctype (name test)
  `(defun ,name (c) (if (and (integerp c) (<= 0 c 255)) (let ((ch (code-char c))) (declare (ignorable ch)) (if ,test 1 0)) 0)))
(%c-ctype %clib-isalpha (or (<= 65 c 90) (<= 97 c 122)))
(%c-ctype %clib-isdigit (<= 48 c 57))
(%c-ctype %clib-isalnum (or (<= 65 c 90) (<= 97 c 122) (<= 48 c 57)))
(%c-ctype %clib-isspace (member c '(32 9 10 11 12 13)))
(%c-ctype %clib-isupper (<= 65 c 90))
(%c-ctype %clib-islower (<= 97 c 122))
(%c-ctype %clib-isxdigit (or (<= 48 c 57) (<= 65 c 70) (<= 97 c 102)))
(%c-ctype %clib-ispunct (and (<= 33 c 126) (not (or (<= 65 c 90) (<= 97 c 122) (<= 48 c 57)))))
(%c-ctype %clib-isprint (<= 32 c 126))
(%c-ctype %clib-isgraph (<= 33 c 126))
(%c-ctype %clib-iscntrl (or (< c 32) (= c 127)))
(%c-ctype %clib-isblank (member c '(32 9)))
(defun %clib-toupper (c) (if (and (integerp c) (<= 97 c 122)) (- c 32) c))
(defun %clib-tolower (c) (if (and (integerp c) (<= 65 c 90)) (+ c 32) c))

;;; ---- math.h ---------------------------------------------------------------------------------------------------------

(defun %c-domain (name x) (setq *c-errno* 33) (%crerror "~A(~A): the argument is outside the function's domain" name x))
(defun %clib-sqrt (x) (if (< x 0) (%c-domain "sqrt" x) (sqrt (float x 1d0))))
(defun %clib-log (x) (if (<= x 0) (%c-domain "log" x) (log (float x 1d0))))
(defun %clib-log10 (x) (if (<= x 0) (%c-domain "log10" x) (/ (log (float x 1d0)) (log 10d0))))
(defun %clib-log2 (x) (if (<= x 0) (%c-domain "log2" x) (/ (log (float x 1d0)) (log 2d0))))
(defun %clib-exp (x) (exp (float x 1d0)))
(defun %clib-pow (x y)
  (let ((x (float x 1d0)) (y (float y 1d0)))
    (cond ((and (< x 0) (/= y (ftruncate y))) (%c-domain "pow" x))
          ((and (zerop x) (< y 0)) (%crerror "pow(0, ~A): division by zero" y))
          ((= y (ftruncate y)) (if (zerop x) (if (zerop y) 1d0 0d0) (float (expt x (truncate y)) 1d0)))
          (t (expt x y)))))
(defun %clib-sin (x) (sin (float x 1d0)))
(defun %clib-cos (x) (cos (float x 1d0)))
(defun %clib-tan (x) (tan (float x 1d0)))
(defun %clib-asin (x) (if (> (abs x) 1) (%c-domain "asin" x) (asin (float x 1d0))))
(defun %clib-acos (x) (if (> (abs x) 1) (%c-domain "acos" x) (acos (float x 1d0))))
(defun %clib-atan (x) (atan (float x 1d0)))
(defun %clib-atan2 (y x) (atan (float y 1d0) (float x 1d0)))
(defun %clib-sinh (x) (sinh (float x 1d0)))
(defun %clib-cosh (x) (cosh (float x 1d0)))
(defun %clib-tanh (x) (tanh (float x 1d0)))
(defun %clib-floor (x) (ffloor (float x 1d0)))
(defun %clib-ceil (x) (fceiling (float x 1d0)))
(defun %clib-trunc (x) (ftruncate (float x 1d0)))
(defun %clib-round (x) (let ((x (float x 1d0))) (if (>= x 0) (ffloor (+ x 0.5d0)) (fceiling (- x 0.5d0)))))
(defun %clib-fmod (x y) (if (zerop y) (%c-domain "fmod" y) (let ((x (float x 1d0)) (y (float y 1d0))) (- x (* y (ftruncate (/ x y)))))))
(defun %clib-hypot (x y) (sqrt (+ (* (float x 1d0) x) (* (float y 1d0) y))))
(defun %clib-cbrt (x) (let ((x (float x 1d0))) (if (< x 0) (- (expt (- x) (/ 1d0 3))) (expt x (/ 1d0 3)))))
(defun %clib-ldexp (x e) (* (float x 1d0) (expt 2d0 e)))
(defun %clib-frexp (x ep)
  (let ((x (float x 1d0)))
    (if (zerop x) (progn (%cr-store ep 0) 0d0)
        (let ((e (+ 1 (floor (log (abs x) 2)))))
          (loop (cond ((>= (abs (/ x (expt 2d0 e))) 1d0) (setq e (+ e 1))) ((< (abs (/ x (expt 2d0 e))) 0.5d0) (setq e (- e 1))) (t (return))))
          (%cr-store ep e)
          (/ x (expt 2d0 e))))))
(defun %clib-modf (x ip) (let* ((x (float x 1d0)) (i (ftruncate x))) (%cr-store ip i) (- x i)))
(defun %clib-fmax (x y) (max (float x 1d0) (float y 1d0)))
(defun %clib-fmin (x y) (min (float x 1d0) (float y 1d0)))

;;; ---- time.h ---------------------------------------------------------------------------------------------------------

(defun %clib-time (p) (let ((v (- (get-universal-time) 2208988800))) (when p (%cr-store p v)) v))
(defun %clib-clock () (values (floor (* 1000000 (get-internal-run-time)) internal-time-units-per-second)))
(defun %clib-difftime (a b) (float (- a b) 1d0))

;;; ---- time.h: calendar time ---------------------------------------------------------------------------------------------
;;; A struct tm is a struct of nine ints (sec min hour mday mon year wday yday isdst); the functions below that return a
;;; struct tm * give a fresh one each call, not C's single static one.  Local time is the Lisp system's time zone.

(defvar *c-epoch-offset* 2208988800 "Seconds from 1900 (Lisp's universal time) to 1970 (C's time_t).")

(defun %c-tm-desc () (list* :struct (intern "tm" "KEYWORD") 36 (make-list 9 :initial-element :i32)))

(defun %c-days-from-civil (y m d)
  "Days from 1970-01-01 to the Gregorian date Y-M-D."
  (let* ((y (if (<= m 2) (- y 1) y)) (era (floor y 400)) (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (- d 1)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun %c-make-tm (ut zone)
  "A pointer to a new struct tm for the universal time UT: in ZONE hours west (0 for UTC), or local time if ZONE is NIL."
  (multiple-value-bind (sec min hour date month year dow dst)
      (if zone (decode-universal-time ut zone) (decode-universal-time ut))
    (let ((v (make-array 10)) (d (%c-tm-desc)))
      (setf (svref v 0) d (svref v 1) sec (svref v 2) min (svref v 3) hour (svref v 4) date (svref v 5) (- month 1)
            (svref v 6) (- year 1900) (svref v 7) (mod (+ dow 1) 7)
            (svref v 8) (- (%c-days-from-civil year month date) (%c-days-from-civil year 1 1))
            (svref v 9) (if dst 1 0))
      (cons (%cr-make-cell v d) 0))))

(defun %clib-gmtime (tp)
  (let ((ut (+ (%cr-load tp) *c-epoch-offset*))) (if (< ut 0) nil (%c-make-tm ut 0))))
(defun %clib-localtime (tp)
  (let ((ut (+ (%cr-load tp) *c-epoch-offset*))) (if (< ut 0) nil (%c-make-tm ut nil))))

(defun %c-tm-fields (p what)
  "The nine fields of the struct tm that P points to, as a list."
  (let ((v (%cr-load-record p)))
    (loop for i from 1 to 9 collect (%cr-check-value (svref v i) (format nil "~A: a field of the struct tm" what)))))

(defun %clib-mktime (p)
  (let ((v (%cr-load-record p)))
    (destructuring-bind (sec min hour mday mon year wday yday isdst) (%c-tm-fields p "mktime")
      (declare (ignore wday yday isdst))
      (let* ((y (+ 1900 year (floor mon 12))) (m (+ 1 (mod mon 12)))
             (pretend (+ (* 86400 (+ (%c-days-from-civil y m 1) (- mday 1))) (* 3600 hour) (* 60 min) sec *c-epoch-offset*)))
        (if (< pretend 0)
            -1
            (multiple-value-bind (s mi h d mo yr) (decode-universal-time pretend 0)
              (let* ((ut (encode-universal-time s mi h d mo yr))
                     (fresh (%cr-load-record (%c-make-tm ut nil))))
                (loop for i from 1 to 9 do (setf (svref v i) (svref fresh i)))
                (- ut *c-epoch-offset*))))))))

(defvar *c-day-names* '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(defvar *c-month-names* '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(defun %c-pad (n width &optional (pad #\0))
  (let ((s (format nil "~D" (abs n))))
    (%string-concat (if (< n 0) "-" "") (if (< (length s) width) (make-string (- width (length s)) :initial-element pad) "") s)))

(defun %c-asctime-string (fields)
  (destructuring-bind (sec min hour mday mon year wday yday isdst) fields
    (declare (ignore yday isdst))
    (format nil "~A ~A ~A ~A:~A:~A ~D~%"
            (subseq (svref *c-day-names* (mod wday 7)) 0 3) (subseq (svref *c-month-names* (mod mon 12)) 0 3)
            (%c-pad mday 2 #\Space) (%c-pad hour 2) (%c-pad min 2) (%c-pad sec 2) (+ 1900 year))))

(defun %clib-asctime (p) (%cr-make-string (%c-asctime-string (%c-tm-fields p "asctime"))))
(defun %clib-ctime (tp)
  (let ((tm (%clib-localtime tp))) (if tm (%cr-make-string (%c-asctime-string (%c-tm-fields tm "ctime"))) nil)))

(defun %c-leap-p (y) (and (zerop (mod y 4)) (or (not (zerop (mod y 100))) (zerop (mod y 400)))))
(defun %c-iso-weeks-in (y)
  (flet ((p (y) (mod (+ y (floor y 4) (- (floor y 100)) (floor y 400)) 7)))
    (if (or (= (p y) 4) (= (p (- y 1)) 3)) 53 52)))
(defun %c-iso-week (year yday wday)
  "(values iso-week iso-year) for a date of YEAR (full) with zero-based YDAY and WDAY (0 = Sunday)."
  (let* ((wd (mod (+ wday 6) 7)) (w (floor (+ (- yday wd) 10) 7)))
    (cond ((< w 1) (values (%c-iso-weeks-in (- year 1)) (- year 1)))
          ((> w (%c-iso-weeks-in year)) (values 1 (+ year 1)))
          (t (values w year)))))

(defun %c-tm-offset-seconds (fields)
  "The offset east of UTC, in seconds, of the local time that FIELDS describe."
  (destructuring-bind (sec min hour mday mon year wday yday isdst) fields
    (declare (ignore wday yday isdst))
    (let ((ut (ignore-errors (encode-universal-time sec min hour mday (+ 1 (mod mon 12)) (+ 1900 year (floor mon 12))))))
      (if ut
          (multiple-value-bind (s mi h d mo yr dow dst tz) (decode-universal-time ut)
            (declare (ignore s mi h d mo yr dow))
            (round (* 3600 (- (if dst 1 0) tz))))
          0))))

(defun %c-strftime-string (fmt fields)
  (destructuring-bind (sec min hour mday mon year wday yday isdst) fields
    (declare (ignore isdst))
    (let ((out (make-string-output-stream)) (i 0) (n (length fmt)) (y (+ 1900 year)))
      (labels ((emit (x) (write-string x out))
               (spec (c)
                 (case c
                   (#\a (emit (subseq (svref *c-day-names* (mod wday 7)) 0 3)))
                   (#\A (emit (svref *c-day-names* (mod wday 7))))
                   ((#\b #\h) (emit (subseq (svref *c-month-names* (mod mon 12)) 0 3)))
                   (#\B (emit (svref *c-month-names* (mod mon 12))))
                   (#\c (emit (%c-strftime-string "%a %b %e %H:%M:%S %Y" fields)))
                   (#\C (emit (%c-pad (floor y 100) 2)))
                   (#\d (emit (%c-pad mday 2)))
                   (#\D (emit (%c-strftime-string "%m/%d/%y" fields)))
                   (#\e (emit (%c-pad mday 2 #\Space)))
                   (#\F (emit (%c-strftime-string "%Y-%m-%d" fields)))
                   (#\g (emit (%c-pad (mod (nth-value 1 (%c-iso-week y yday wday)) 100) 2)))
                   (#\G (emit (format nil "~D" (nth-value 1 (%c-iso-week y yday wday)))))
                   (#\H (emit (%c-pad hour 2)))
                   (#\I (emit (%c-pad (let ((h (mod hour 12))) (if (zerop h) 12 h)) 2)))
                   (#\j (emit (%c-pad (+ yday 1) 3)))
                   (#\m (emit (%c-pad (+ mon 1) 2)))
                   (#\M (emit (%c-pad min 2)))
                   (#\n (emit (string #\Newline)))
                   (#\p (emit (if (>= hour 12) "PM" "AM")))
                   (#\r (emit (%c-strftime-string "%I:%M:%S %p" fields)))
                   (#\R (emit (%c-strftime-string "%H:%M" fields)))
                   (#\S (emit (%c-pad sec 2)))
                   (#\t (emit (string #\Tab)))
                   (#\T (emit (%c-strftime-string "%H:%M:%S" fields)))
                   (#\u (emit (format nil "~D" (if (zerop wday) 7 wday))))
                   (#\U (emit (%c-pad (floor (+ yday 7 (- wday)) 7) 2)))
                   (#\V (emit (%c-pad (nth-value 0 (%c-iso-week y yday wday)) 2)))
                   (#\w (emit (format nil "~D" wday)))
                   (#\W (emit (%c-pad (floor (+ yday 7 (- (mod (+ wday 6) 7))) 7) 2)))
                   (#\x (emit (%c-strftime-string "%m/%d/%y" fields)))
                   (#\X (emit (%c-strftime-string "%H:%M:%S" fields)))
                   (#\y (emit (%c-pad (mod y 100) 2)))
                   (#\Y (emit (format nil "~D" y)))
                   (#\z (let* ((off (%c-tm-offset-seconds fields)) (a (abs off)))
                          (emit (format nil "~A~A~A" (if (< off 0) "-" "+") (%c-pad (floor a 3600) 2) (%c-pad (floor (mod a 3600) 60) 2)))))
                   (#\Z (let ((off (%c-tm-offset-seconds fields)))
                          (emit (if (zerop off) "UTC"
                                    (format nil "UTC~A~D~A" (if (< off 0) "-" "+") (floor (abs off) 3600)
                                            (if (zerop (mod (abs off) 3600)) "" (format nil ":~A" (%c-pad (floor (mod (abs off) 3600) 60) 2))))))))
                   (#\% (emit "%"))
                   (t (emit "%") (emit (string c))))))
        (loop
          (when (>= i n) (return))
          (let ((c (char fmt i)))
            (cond ((and (char= c #\%) (< (+ i 1) n))
                   (let ((c2 (char fmt (+ i 1))))
                     (if (and (member c2 '(#\E #\O)) (< (+ i 2) n)) (progn (spec (char fmt (+ i 2))) (setq i (+ i 3)))
                         (progn (spec c2) (setq i (+ i 2))))))
                  (t (write-char c out) (setq i (+ i 1)))))))
      (get-output-stream-string out))))

(defun %clib-strftime (s max fmt tm)
  (let* ((text (%c-strftime-string (%cr-lisp-string fmt) (%c-tm-fields tm "strftime"))) (bytes (%cr-lisp->bytes text)))
    (if (>= (length bytes) max)
        0
        (progn (%c-store-bytes s bytes nil "strftime") (length bytes)))))

;;; ---- locale.h, setjmp.h, signal.h, tmpfile and friends ---------------------------------------------------------------------

(defun %clib-setlocale (category locale)
  "Only the \"C\" locale exists: it is selected by NULL (a query), \"\", \"C\" or \"POSIX\"."
  (declare (ignore category))
  (if (or (null locale) (member (%cr-lisp-string locale) '("" "C" "POSIX") :test #'string=))
      (%cr-make-string "C")
      nil))

(defvar *c-jump-cells* nil "The active setjmp statements of the running program: cells (jmp_buf-pointer) that longjmp throws to.")

(defun %clib-longjmp (env val)
  (let ((cell (and (consp env) (find-if (lambda (c) (let ((e (car c))) (and (consp e) (eq (car e) (car env))))) *c-jump-cells*))))
    (unless cell (%crerror "longjmp: no setjmp is active for this jmp_buf (the function that called setjmp has returned, or it was never called)"))
    (throw cell (if (eql val 0) 1 val))))

(defvar *c-signal-handlers* nil "The signal handlers of the running program: an alist (signal . handler).")
(defun %clib-sig-ign (sig) (declare (ignore sig)) nil)
(defun %clib-sig-err (sig) (declare (ignore sig)) nil)

(defun %clib-signal (sig handler)
  (unless (and (integerp sig) (< 0 sig 32)) (setq *c-errno* 22) (return-from %clib-signal '%clib-sig-err))
  (let* ((old (assoc sig *c-signal-handlers*)) (previous (if old (cdr old) nil)))
    (if old (setf (cdr old) handler) (push (cons sig handler) *c-signal-handlers*))
    previous))

(defun %clib-raise (sig)
  (let* ((h (cdr (assoc sig *c-signal-handlers*))))
    (cond ((eq h '%clib-sig-ign) 0)
          ((null h)
           (if (member sig '(17 18 20 23 28))      ; SIGCHLD and friends are ignored by default
               0
               (%crerror "The program was terminated by signal ~D (no handler is installed with signal)" sig)))
          (t (funcall (%cr-fn h) sig) 0))))

(defvar *c-tmp-count* 0)
(defun %c-tmp-name ()
  (setq *c-tmp-count* (+ *c-tmp-count* 1))
  (format nil "/tmp/ngc~D-~D" (mod (get-universal-time) 1000000) *c-tmp-count*))

(defun %clib-tmpnam (s)
  (let ((name (%c-tmp-name)))
    (if s (progn (%c-store-bytes s (%cr-lisp->bytes name) nil "tmpnam") s) (%cr-make-string name))))

(defun %clib-tmpfile ()
  (let* ((path (%c-tmp-name))
         (f (%make-cfile :name path :stream (open path :direction :io :if-exists :supersede :if-does-not-exist :create)
                         :direction :io :owned t :binary t :temp t)))
    (push f *c-open-files*)
    f))

(defun %clib-freopen (name mode stream)
  "Close STREAM and open NAME (or, if NAME is NULL, reopen STREAM's file) with MODE, in the same FILE."
  (let* ((old (%cf-check stream "freopen")) (path (if name (%cr-lisp-string name) (cfile-name old))))
    (when (and (cfile-owned old) (cfile-stream old)) (ignore-errors (close (cfile-stream old))))
    (let ((new (%clib-fopen (%cr-make-string path) mode)))
      (cond ((null new) (setf (cfile-closed old) t) nil)
            (t (setq *c-open-files* (remove new *c-open-files*))
               (setf (cfile-name old) (cfile-name new) (cfile-stream old) (cfile-stream new) (cfile-direction old) (cfile-direction new)
                     (cfile-eof old) nil (cfile-error old) nil (cfile-unget old) nil (cfile-inbytes old) nil (cfile-outbytes old) nil
                     (cfile-reader old) nil (cfile-owned old) t (cfile-binary old) (cfile-binary new) (cfile-closed old) nil)
               (unless (member old *c-open-files*) (unless (member (cfile-name old) '("stdin" "stdout" "stderr") :test #'string=) (push old *c-open-files*)))
               old)))))

(defun %clib-fgetpos (f pos) (let ((n (%clib-ftell f))) (if (< n 0) -1 (progn (%cr-store pos n) 0))))
(defun %clib-fsetpos (f pos) (%clib-fseek f (%cr-load pos) 0))

;;; ---- the Lisp interface (lisp.h) ------------------------------------------------------------------------------------

(defun %clib-lisp-string (s) (%cr-lisp-string s))
(defun %clib-lisp-c-string (x) (%cr-make-string (if (stringp x) x (princ-to-string x))))
(defun %clib-lisp-symbol (s) (%c-lisp-symbol (%cr-lisp-string s) nil))
(defun %clib-lisp-call (fn &rest args)
  (let ((f (if (consp fn) (%c-lisp-symbol (%cr-lisp-string fn) nil) fn)))
    (unless (fboundp f) (%crerror "lisp_call: ~S is not a Lisp function" f))
    (apply f args)))
(defun %clib-lisp-integer (x) (if (integerp x) x (%crerror "lisp_integer: ~S is not an integer" x)))
(defun %clib-lisp-from-int (n) n)
(defun %clib-lisp-from-double (x) x)
(defun %clib-lisp-double (x) (if (realp x) (float x 1d0) (%crerror "lisp_double: ~S is not a number" x)))
(defun %clib-lisp-print (x) (%cf-write-bytes (%cf-output *c-stdout* "lisp_print") (%cr-lisp->bytes (prin1-to-string x))) nil)
(defun %clib-lisp-null (x) (if x 0 1))
(defun %clib-lisp-car (x) (if (listp x) (car x) (%crerror "lisp_car: ~S is not a list" x)))
(defun %clib-lisp-cdr (x) (if (listp x) (cdr x) (%crerror "lisp_cdr: ~S is not a list" x)))
(defun %clib-lisp-cons (a b) (cons a b))
(defun %clib-lisp-nil () nil)

;;; ---- the function table ------------------------------------------------------------------------------------------

(dolist (f '("printf" "fprintf" "sprintf" "snprintf" "vprintf" "vfprintf" "vsprintf" "vsnprintf" "puts" "fputs" "putchar" "fputc"
             "getchar" "fgetc" "ungetc" "feof" "ferror" "clearerr" "fflush" "fgets" "perror" "strerror" "fopen" "fclose" "remove"
             "rename" "fwrite" "fread" "fseek" "ftell" "rewind" "setvbuf" "setbuf" "scanf" "fscanf" "sscanf"
             "calloc" "atoi" "atol" "strtol" "strtoul" "atof" "strtod" "strtof" "abs" "fabs" "div" "ldiv" "rand" "srand" "exit" "abort"
             "atexit" "getenv" "system" "qsort" "bsearch"
             "strlen" "strcpy" "strncpy" "strcat" "strncat" "strcmp" "strncmp" "strcasecmp" "strchr" "strrchr" "strstr" "strspn"
             "strcspn" "strpbrk" "strdup" "strtok" "memchr"
             "isalpha" "isdigit" "isalnum" "isspace" "isupper" "islower" "isxdigit" "ispunct" "isprint" "isgraph" "iscntrl" "isblank"
             "toupper" "tolower"
             "sqrt" "log" "log10" "log2" "exp" "pow" "sin" "cos" "tan" "asin" "acos" "atan" "atan2" "sinh" "cosh" "tanh" "floor" "ceil"
             "trunc" "round" "fmod" "hypot" "cbrt" "ldexp" "frexp" "modf" "fmax" "fmin"
             "time" "clock" "difftime" "gmtime" "localtime" "mktime" "asctime" "ctime" "strftime" "setlocale" "longjmp" "signal" "raise"
             "tmpnam" "tmpfile" "freopen" "fgetpos" "fsetpos"))
  (%clib f (intern (%string-concat "%CLIB-" (string-upcase f)) "COMMON-LISP")))
(dolist (f '(("getc" . %clib-fgetc) ("putc" . %clib-fputc) ("labs" . %clib-abs) ("llabs" . %clib-abs) ("atoll" . %clib-atol)
             ("strtoll" . %clib-strtol) ("strtoull" . %clib-strtoul) ("memcpy" . %cr-memmove) ("memmove" . %cr-memmove)
             ("memset" . %cr-memset) ("memcmp" . %cr-memcmp) ("strcoll" . %clib-strcmp) ("__assert_fail" . %clib-assert-fail)
             ("sqrtf" . %clib-sqrt) ("fabsf" . %clib-fabs) ("floorf" . %clib-floor) ("ceilf" . %clib-ceil) ("powf" . %clib-pow)
             ("expf" . %clib-exp) ("logf" . %clib-log) ("sinf" . %clib-sin) ("cosf" . %clib-cos)
             ("__sig_ign" . %clib-sig-ign) ("__sig_err" . %clib-sig-err)
             ("lisp_string" . %clib-lisp-string) ("lisp_c_string" . %clib-lisp-c-string) ("lisp_symbol" . %clib-lisp-symbol)
             ("lisp_call" . %clib-lisp-call) ("lisp_integer" . %clib-lisp-integer) ("lisp_from_int" . %clib-lisp-from-int)
             ("lisp_double" . %clib-lisp-double) ("lisp_from_double" . %clib-lisp-from-double) ("lisp_print" . %clib-lisp-print)
             ("lisp_null" . %clib-lisp-null) ("lisp_car" . %clib-lisp-car) ("lisp_cdr" . %clib-lisp-cdr) ("lisp_cons" . %clib-lisp-cons)
             ("lisp_nil" . %clib-lisp-nil)))
  (%clib (car f) (cdr f)))

;;; ---- the headers -------------------------------------------------------------------------------------------------------

(defun %c-header (name text) (setf (gethash name *c-system-headers*) text))

(%c-header "stddef.h" "#ifndef _STDDEF_H
#define _STDDEF_H
typedef unsigned long size_t;
typedef long ptrdiff_t;
typedef int wchar_t;
#define NULL ((void *)0)
#define offsetof(type, member) __builtin_offsetof(type, member)
#endif
")

(%c-header "stdio.h" "#ifndef _STDIO_H
#define _STDIO_H
#include <stddef.h>
#include <stdarg.h>
typedef struct __FILE FILE;
typedef long fpos_t;
extern FILE *stdin;
extern FILE *stdout;
extern FILE *stderr;
#define EOF (-1)
#define BUFSIZ 8192
#define FILENAME_MAX 4096
#define FOPEN_MAX 64
#define SEEK_SET 0
#define SEEK_CUR 1
#define SEEK_END 2
#define _IOFBF 0
#define _IOLBF 1
#define _IONBF 2
int printf(const char *format, ...);
int fprintf(FILE *stream, const char *format, ...);
int sprintf(char *s, const char *format, ...);
int snprintf(char *s, size_t n, const char *format, ...);
int vprintf(const char *format, va_list ap);
int vfprintf(FILE *stream, const char *format, va_list ap);
int vsprintf(char *s, const char *format, va_list ap);
int vsnprintf(char *s, size_t n, const char *format, va_list ap);
int scanf(const char *format, ...);
int fscanf(FILE *stream, const char *format, ...);
int sscanf(const char *s, const char *format, ...);
int puts(const char *s);
int fputs(const char *s, FILE *stream);
int putchar(int c);
int fputc(int c, FILE *stream);
int putc(int c, FILE *stream);
int getchar(void);
int fgetc(FILE *stream);
int getc(FILE *stream);
int ungetc(int c, FILE *stream);
char *fgets(char *s, int n, FILE *stream);
int feof(FILE *stream);
int ferror(FILE *stream);
void clearerr(FILE *stream);
int fflush(FILE *stream);
FILE *tmpfile(void);
char *tmpnam(char *s);
#define L_tmpnam 64
#define TMP_MAX 100000
FILE *freopen(const char *filename, const char *mode, FILE *stream);
int fgetpos(FILE *stream, fpos_t *pos);
int fsetpos(FILE *stream, const fpos_t *pos);
FILE *fopen(const char *filename, const char *mode);
int fclose(FILE *stream);
int remove(const char *filename);
int rename(const char *old, const char *new);
size_t fread(void *ptr, size_t size, size_t n, FILE *stream);
size_t fwrite(const void *ptr, size_t size, size_t n, FILE *stream);
int fseek(FILE *stream, long offset, int whence);
long ftell(FILE *stream);
void rewind(FILE *stream);
int setvbuf(FILE *stream, char *buf, int mode, size_t size);
void setbuf(FILE *stream, char *buf);
void perror(const char *s);
#endif
")

(%c-header "stdlib.h" "#ifndef _STDLIB_H
#define _STDLIB_H
#include <stddef.h>
#define EXIT_SUCCESS 0
#define EXIT_FAILURE 1
#define RAND_MAX 32767
typedef struct { int quot; int rem; } div_t;
typedef struct { long quot; long rem; } ldiv_t;
void *malloc(size_t size);
void *calloc(size_t n, size_t size);
void *realloc(void *p, size_t size);
void free(void *p);
int atoi(const char *s);
long atol(const char *s);
long long atoll(const char *s);
double atof(const char *s);
long strtol(const char *s, char **end, int base);
unsigned long strtoul(const char *s, char **end, int base);
long long strtoll(const char *s, char **end, int base);
unsigned long long strtoull(const char *s, char **end, int base);
double strtod(const char *s, char **end);
float strtof(const char *s, char **end);
int abs(int n);
long labs(long n);
long long llabs(long long n);
div_t div(int a, int b);
ldiv_t ldiv(long a, long b);
int rand(void);
void srand(unsigned int seed);
void exit(int status);
void abort(void);
int atexit(void (*f)(void));
char *getenv(const char *name);
int system(const char *command);
void qsort(void *base, size_t n, size_t size, int (*compare)(const void *, const void *));
void *bsearch(const void *key, const void *base, size_t n, size_t size, int (*compare)(const void *, const void *));
#endif
")

(%c-header "string.h" "#ifndef _STRING_H
#define _STRING_H
#include <stddef.h>
size_t strlen(const char *s);
char *strcpy(char *d, const char *s);
char *strncpy(char *d, const char *s, size_t n);
char *strcat(char *d, const char *s);
char *strncat(char *d, const char *s, size_t n);
int strcmp(const char *a, const char *b);
int strncmp(const char *a, const char *b, size_t n);
int strcoll(const char *a, const char *b);
int strcasecmp(const char *a, const char *b);
char *strchr(const char *s, int c);
char *strrchr(const char *s, int c);
char *strstr(const char *s, const char *sub);
size_t strspn(const char *s, const char *set);
size_t strcspn(const char *s, const char *set);
char *strpbrk(const char *s, const char *set);
char *strdup(const char *s);
char *strtok(char *s, const char *delims);
char *strerror(int n);
void *memcpy(void *d, const void *s, size_t n);
void *memmove(void *d, const void *s, size_t n);
void *memset(void *d, int c, size_t n);
int memcmp(const void *a, const void *b, size_t n);
void *memchr(const void *s, int c, size_t n);
#endif
")

(%c-header "strings.h" "#include <string.h>
")

(%c-header "ctype.h" "#ifndef _CTYPE_H
#define _CTYPE_H
int isalpha(int c); int isdigit(int c); int isalnum(int c); int isspace(int c); int isupper(int c); int islower(int c);
int isxdigit(int c); int ispunct(int c); int isprint(int c); int isgraph(int c); int iscntrl(int c); int isblank(int c);
int toupper(int c); int tolower(int c);
#endif
")

(%c-header "math.h" "#ifndef _MATH_H
#define _MATH_H
#define M_PI 3.14159265358979323846
#define M_E 2.7182818284590452354
#define M_SQRT2 1.41421356237309504880
#define M_LN2 0.69314718055994530942
#define HUGE_VAL 1.7976931348623157e308
double sqrt(double x); double log(double x); double log10(double x); double log2(double x); double exp(double x);
double pow(double x, double y); double sin(double x); double cos(double x); double tan(double x); double asin(double x);
double acos(double x); double atan(double x); double atan2(double y, double x); double sinh(double x); double cosh(double x);
double tanh(double x); double floor(double x); double ceil(double x); double trunc(double x); double round(double x);
double fabs(double x); double fmod(double x, double y); double hypot(double x, double y); double cbrt(double x);
double ldexp(double x, int e); double frexp(double x, int *e); double modf(double x, double *i);
double fmax(double x, double y); double fmin(double x, double y);
float sqrtf(float x); float fabsf(float x); float floorf(float x); float ceilf(float x); float powf(float x, float y);
float expf(float x); float logf(float x); float sinf(float x); float cosf(float x);
#endif
")

(%c-header "limits.h" "#ifndef _LIMITS_H
#define _LIMITS_H
#define CHAR_BIT 8
#define SCHAR_MIN (-128)
#define SCHAR_MAX 127
#define UCHAR_MAX 255
#define CHAR_MIN (-128)
#define CHAR_MAX 127
#define SHRT_MIN (-32768)
#define SHRT_MAX 32767
#define USHRT_MAX 65535
#define INT_MIN (-2147483647 - 1)
#define INT_MAX 2147483647
#define UINT_MAX 4294967295U
#define LONG_MIN (-9223372036854775807L - 1)
#define LONG_MAX 9223372036854775807L
#define ULONG_MAX 18446744073709551615UL
#define LLONG_MIN (-9223372036854775807LL - 1)
#define LLONG_MAX 9223372036854775807LL
#define ULLONG_MAX 18446744073709551615ULL
#endif
")

(%c-header "float.h" "#ifndef _FLOAT_H
#define _FLOAT_H
#define FLT_RADIX 2
#define FLT_DIG 6
#define FLT_EPSILON 1.19209290e-7F
#define FLT_MAX 3.40282347e+38F
#define FLT_MIN 1.17549435e-38F
#define FLT_MANT_DIG 24
#define DBL_DIG 15
#define DBL_EPSILON 2.2204460492503131e-16
#define DBL_MAX 1.7976931348623157e+308
#define DBL_MIN 2.2250738585072014e-308
#define DBL_MANT_DIG 53
#endif
")

(%c-header "stdarg.h" "#ifndef _STDARG_H
#define _STDARG_H
typedef void *va_list;
#define va_start(ap, last) ((ap) = __builtin_va_start())
#define va_arg(ap, type) __builtin_va_arg(ap, type)
#define va_end(ap) __builtin_va_end(ap)
#define va_copy(d, s) ((d) = __builtin_va_copy(s))
#endif
")

(%c-header "stdbool.h" "#ifndef _STDBOOL_H
#define _STDBOOL_H
#define bool _Bool
#define true 1
#define false 0
#define __bool_true_false_are_defined 1
#endif
")

(%c-header "stdint.h" "#ifndef _STDINT_H
#define _STDINT_H
typedef signed char int8_t; typedef short int16_t; typedef int int32_t; typedef long int64_t;
typedef unsigned char uint8_t; typedef unsigned short uint16_t; typedef unsigned int uint32_t; typedef unsigned long uint64_t;
typedef long intptr_t; typedef unsigned long uintptr_t; typedef long intmax_t; typedef unsigned long uintmax_t;
#define INT8_MAX 127
#define INT16_MAX 32767
#define INT32_MAX 2147483647
#define INT64_MAX 9223372036854775807L
#define UINT8_MAX 255
#define UINT16_MAX 65535
#define UINT32_MAX 4294967295U
#define UINT64_MAX 18446744073709551615UL
#endif
")

(%c-header "assert.h" "#undef assert
#ifdef NDEBUG
#define assert(e) ((void)0)
#else
void __assert_fail(const char *expr, const char *file, int line);
#define assert(e) ((e) ? (void)0 : __assert_fail(#e, __FILE__, __LINE__))
#endif
")

(%c-header "errno.h" "#ifndef _ERRNO_H
#define _ERRNO_H
extern int errno;
#define ENOENT 2
#define ENOMEM 12
#define EACCES 13
#define EINVAL 22
#define EDOM 33
#define ERANGE 34
#endif
")

(%c-header "time.h" "#ifndef _TIME_H
#define _TIME_H
#include <stddef.h>
typedef long time_t;
typedef long clock_t;
#define CLOCKS_PER_SEC 1000000L
struct tm { int tm_sec; int tm_min; int tm_hour; int tm_mday; int tm_mon; int tm_year; int tm_wday; int tm_yday; int tm_isdst; };
time_t time(time_t *t);
clock_t clock(void);
double difftime(time_t a, time_t b);
time_t mktime(struct tm *tm);
struct tm *gmtime(const time_t *t);
struct tm *localtime(const time_t *t);
char *asctime(const struct tm *tm);
char *ctime(const time_t *t);
size_t strftime(char *s, size_t max, const char *format, const struct tm *tm);
#endif
")

(%c-header "locale.h" "#ifndef _LOCALE_H
#define _LOCALE_H
#define LC_ALL 0
#define LC_COLLATE 1
#define LC_CTYPE 2
#define LC_MONETARY 3
#define LC_NUMERIC 4
#define LC_TIME 5
char *setlocale(int category, const char *locale);
#endif
")

(%c-header "setjmp.h" "#ifndef _SETJMP_H
#define _SETJMP_H
typedef int jmp_buf[1];
#define setjmp(env) __builtin_setjmp(env)
void longjmp(jmp_buf env, int val);
#endif
")

(%c-header "signal.h" "#ifndef _SIGNAL_H
#define _SIGNAL_H
typedef int sig_atomic_t;
#define SIGHUP 1
#define SIGINT 2
#define SIGQUIT 3
#define SIGILL 4
#define SIGABRT 6
#define SIGFPE 8
#define SIGKILL 9
#define SIGSEGV 11
#define SIGPIPE 13
#define SIGALRM 14
#define SIGTERM 15
#define SIG_DFL ((void (*)(int))0)
void __sig_ign(int sig);
void __sig_err(int sig);
#define SIG_IGN __sig_ign
#define SIG_ERR __sig_err
void (*signal(int sig, void (*handler)(int)))(int);
int raise(int sig);
#endif
")

(%c-header "iso646.h" "#define and &&
#define and_eq &=
#define bitand &
#define bitor |
#define compl ~
#define not !
#define not_eq !=
#define or ||
#define or_eq |=
#define xor ^
#define xor_eq ^=
")

(%c-header "lisp.h" "#ifndef _LISP_H
#define _LISP_H
/* The interface between C and Lisp in the C Tool Kit. */
typedef struct __lisp_object *lispobject;
lispobject lisp_string(const char *s);
char *lisp_c_string(lispobject x);
lispobject lisp_symbol(const char *name);
lispobject lisp_call(const char *function, ...);
long lisp_integer(lispobject x);
lispobject lisp_from_int(long n);
double lisp_double(lispobject x);
lispobject lisp_from_double(double x);
void lisp_print(lispobject x);
int lisp_null(lispobject x);
lispobject lisp_car(lispobject x);
lispobject lisp_cdr(lispobject x);
lispobject lisp_cons(lispobject a, lispobject b);
lispobject lisp_nil(void);
#endif
")
