;;;; 35-zil-runtime.lisp -- the ZIL Tool Kit: the machine the compiled routines run on.
;;;;
;;;; A running game is a ZMACHINE: the game's memory (a byte vector laid out as Z-machine memory, so tables, objects,
;;;; properties and the dictionary are where ZIL code expects them), the global variables, the routines (Lisp functions,
;;;; called through small integers: a routine "address"), the strings (also small integers), the stack used by PUSH and POP,
;;;; and the input and output.  Values are 16-bit: kept as signed integers, stored in memory as two bytes.
;;;;
;;;; SAVE, RESTORE, UNDO and RESTART work by replay.  The game is deterministic given what was typed (the random numbers
;;;; come from the machine's own generator), so the machine logs every line read.  Restoring starts the game again and
;;;; feeds it the logged lines with output off, until the matching SAVE (or ISAVE) is reached again; that call then
;;;; returns 2, as the Z-machine's does after a restore.  A save file is the log.

(in-package :cl)

(define-condition zil-runtime-error (error)
  ((text :initarg :text :reader zil-runtime-error-text)
   (routine :initarg :routine :initform nil :reader zil-runtime-error-routine))
  (:report (lambda (c s) (format s "~A~@[ (in routine ~A)~]" (zil-runtime-error-text c) (zil-runtime-error-routine c)))))

(defvar *zm* nil "The ZMACHINE running.")
(defvar *zmem* (make-array 0 :element-type '(unsigned-byte 8)) "The running game's memory.")
(defvar *zglobals* (vector) "The running game's global variables.")
(defvar *zm-routine* nil "The name of the routine running (for error messages).")

(defun %zm-error (fmt &rest args)
  (error 'zil-runtime-error :text (apply #'format nil fmt args) :routine *zm-routine*))

(defstruct (zmachine (:constructor %make-zmachine))
  (version 3)
  (mem nil) (initial-mem nil) (globals nil) (initial-globals nil)
  (global-names nil)            ; a vector of the global variables' names
  (objects-addr 0)              ; the object table (property defaults first)
  (obj-entry-addr 0)            ; where object 1's entry is
  (obj-size 9) (object-count 0) (object-names nil)
  (routines (vector)) (routine-names (vector)) (routine-base #x2000)
  (strings (vector)) (string-base #x4000)
  (dict-addr 0) (dict-entries (make-hash-table :test 'equal)) (dict-separators nil)
  (stack nil)
  (catches nil)                 ; live CATCH frames: (ID . TAG)
  (next-catch 1)
  ;; input and output
  (out *standard-output*) (input-fn nil) (key-fn nil)
  (redirect nil)                ; DIROUT 3 tables being written: list of (TABLE . COUNT)
  (window 0) (upper-lines 0) (upper nil) (cursor-row 1) (cursor-col 1) (column 0)
  (status-fn nil)               ; called with (LOCATION-TEXT SCORE MOVES TIME-P) before reading, in version 3
  (screen-width 80) (screen-height 24)
  ;; replay
  (log nil) (log-count 0)       ; the lines and keys read so far, newest first
  (replay nil)                  ; the lines still to be fed back
  (target nil)                  ; (:SAVE n) or (:ISAVE n): where a replay stops
  (quiet nil)                   ; output is off (replaying)
  (save-count 0) (isave-count 0) (last-isave nil)
  (seed 0) (rng 0)
  (save-fn nil) (restore-fn nil) ; how SAVE writes and RESTORE reads a log (set by the tool kit)
  (entry nil)
  (game nil) (name nil))

;;; ---- values and memory -------------------------------------------------------------------------------------------------

(declaim (inline %zs %zu))
(defun %zs (x) "X as a signed 16-bit value." (let ((v (logand x #xFFFF))) (if (>= v #x8000) (- v #x10000) v)))
(defun %zu (x) "X as an unsigned 16-bit value." (logand x #xFFFF))

(defun %zm-check-addr (a)
  (unless (< -1 a (length *zmem*)) (%zm-error "the address ~D is outside the game's memory" a))
  a)

(defun zm-getb (addr) (aref *zmem* (%zm-check-addr (%zu addr))))
(defun zm-putb (addr v) (setf (aref *zmem* (%zm-check-addr (%zu addr))) (logand v #xFF)) v)
(defun zm-getw (addr)
  (let ((a (%zm-check-addr (%zu addr)))) (%zs (logior (ash (aref *zmem* a) 8) (aref *zmem* (%zm-check-addr (1+ a)))))))
(defun zm-putw (addr v)
  (let ((a (%zm-check-addr (%zu addr))) (u (%zu v)))
    (setf (aref *zmem* a) (ash u -8) (aref *zmem* (%zm-check-addr (1+ a))) (logand u #xFF))
    v))

(defun zm-get (tbl i) (zm-getw (+ (%zu tbl) (* 2 i))))
(defun zm-put (tbl i v) (zm-putw (+ (%zu tbl) (* 2 i)) v) 1)
(defun zm-getb2 (tbl i) (zm-getb (+ (%zu tbl) i)))
(defun zm-putb2 (tbl i v) (zm-putb (+ (%zu tbl) i) v) 1)

;;; ---- objects -----------------------------------------------------------------------------------------------------------
;;; Version 3: 4 attribute bytes, then parent, sibling and child bytes, then the property table address.  Version 4 and
;;; later: 6 attribute bytes, three words, the address.

(defun %zm-obj-addr (o)
  (let ((m *zm*))
    (unless (<= 1 o (zmachine-object-count m)) (%zm-error "there is no object ~D" o))
    (+ (zmachine-obj-entry-addr m) (* (1- o) (zmachine-obj-size m)))))

(defun %zm-v3-p () (< (zmachine-version *zm*) 4))

(defun %zm-rel (o which)
  "The parent (0), sibling (1) or child (2) of the object O."
  (if (= o 0) 0
      (let ((a (%zm-obj-addr o)))
        (if (%zm-v3-p) (aref *zmem* (+ a 4 which)) (%zu (zm-getw (+ a 6 (* 2 which))))))))

(defun %zm-set-rel (o which v)
  (let ((a (%zm-obj-addr o)))
    (if (%zm-v3-p) (setf (aref *zmem* (+ a 4 which)) v) (zm-putw (+ a 6 (* 2 which)) v))))

(defun zm-loc (o) (%zm-rel o 0))
(defun zm-first (o) (%zm-rel o 2))
(defun zm-next (o) (%zm-rel o 1))
(defun zm-in-p (o p) (and (/= o 0) (= (zm-loc o) p)))

(defun zm-remove (o)
  (when (/= o 0)
    (let ((p (zm-loc o)))
      (when (/= p 0)
        (let ((first (zm-first p)))
          (if (= first o)
              (%zm-set-rel p 2 (zm-next o))
              (loop for x = first then (zm-next x)
                    while (/= x 0)
                    do (when (= (zm-next x) o) (%zm-set-rel x 1 (zm-next o)) (return)))))
        (%zm-set-rel o 0 0) (%zm-set-rel o 1 0))))
  1)

(defun zm-move (o dest)
  (when (= o 0) (%zm-error "MOVE: no object"))
  (zm-remove o)
  (when (/= dest 0)
    (%zm-set-rel o 1 (zm-first dest)) (%zm-set-rel dest 2 o) (%zm-set-rel o 0 dest))
  1)

(defun %zm-attr-place (o f)
  (unless (< -1 f (if (%zm-v3-p) 32 48)) (%zm-error "there is no flag ~D" f))
  (values (+ (%zm-obj-addr o) (floor f 8)) (ash #x80 (- (mod f 8)))))

(defun zm-fset-p (o f) (if (= o 0) nil (multiple-value-bind (a bit) (%zm-attr-place o f) (logtest (aref *zmem* a) bit))))
(defun zm-fset (o f) (multiple-value-bind (a bit) (%zm-attr-place o f) (setf (aref *zmem* a) (logior (aref *zmem* a) bit))) 1)
(defun zm-fclear (o f) (multiple-value-bind (a bit) (%zm-attr-place o f) (setf (aref *zmem* a) (logandc2 (aref *zmem* a) bit))) 1)

;;; ---- properties --------------------------------------------------------------------------------------------------------

(defun %zm-ptable (o) (%zu (zm-getw (+ (%zm-obj-addr o) (if (%zm-v3-p) 7 12)))))

(defun %zm-first-prop (o)
  "The address of O's first property's size byte."
  (let ((tb (%zm-ptable o))) (+ tb 1 (* 2 (aref *zmem* tb)))))

(defun %zm-prop-info (a)
  "For the property whose size byte is at A: (values number data-address length)."
  (let ((b (aref *zmem* a)))
    (if (%zm-v3-p)
        (values (logand b 31) (1+ a) (1+ (ash b -5)))
        (if (logtest b #x80)
            (let ((len (logand (aref *zmem* (1+ a)) 63))) (values (logand b 63) (+ a 2) (if (= len 0) 64 len)))
            (values (logand b 63) (1+ a) (if (logtest b #x40) 2 1))))))

(defun %zm-find-prop (o p)
  "(values data-address length) of O's property P, or NIL."
  (let ((a (%zm-first-prop o)))
    (loop
      (multiple-value-bind (n data len) (%zm-prop-info a)
        (cond ((= n 0) (return nil))
              ((= n p) (return (values data len)))
              ((< n p) (return nil)))
        (setq a (+ data len))))))

(defun zm-getp (o p)
  (multiple-value-bind (data len) (%zm-find-prop o p)
    (cond ((null data) (zm-getw (+ (zmachine-objects-addr *zm*) (* 2 (1- p)))))
          ((= len 1) (aref *zmem* data))
          (t (zm-getw data)))))

(defun zm-putp (o p v)
  (multiple-value-bind (data len) (%zm-find-prop o p)
    (cond ((null data) (%zm-error "PUTP: object ~D has no property ~D" o p))
          ((= len 1) (zm-putb data v))
          (t (zm-putw data v))))
  1)

(defun zm-getpt (o p) (or (%zm-find-prop o p) 0))

(defun zm-ptsize (a)
  (if (= a 0) 0
      (let* ((a (%zu a)) (b (aref *zmem* (1- a))))
        (if (%zm-v3-p) (1+ (ash b -5))
            (if (logtest b #x80) (let ((len (logand b 63))) (if (= len 0) 64 len)) (if (logtest b #x40) 2 1))))))

(defun zm-nextp (o p)
  (if (= p 0)
      (values (%zm-prop-info (%zm-first-prop o)))
      (multiple-value-bind (data len) (%zm-find-prop o p)
        (unless data (%zm-error "NEXTP: object ~D has no property ~D" o p))
        (values (%zm-prop-info (+ data len))))))

;;; ---- Z-characters: encoding the dictionary and object names, decoding for PRINTB -------------------------------------

(defvar +zm-a2-v3+ " ^0123456789.,!?_#'\"/\\-:()")   ; A2 from position 7 (the first two are escape and newline)

(defun %zm-zchars (text version)
  "The Z-characters for TEXT; capitals are kept (shifted into alphabet A1)."
  (declare (ignore version))
  (let ((out nil) (a2 (subseq +zm-a2-v3+ 2)))
    (loop for lc across text
          do (progn
               (cond ((char= lc #\Space) (push 0 out))
                     ((char<= #\a lc #\z) (push (+ 6 (- (char-code lc) (char-code #\a))) out))
                     ((char<= #\A lc #\Z) (push 4 out) (push (+ 6 (- (char-code lc) (char-code #\A))) out))
                     ((char= lc #\Newline) (push 5 out) (push 7 out))
                     ((position lc a2) (push 5 out) (push (+ 8 (position lc a2)) out))
                     (t (let ((code (min 255 (char-code lc))))
                          (push 5 out) (push 6 out) (push (ash code -5) out) (push (logand code 31) out))))))
    (nreverse out)))

(defun %zm-pack-zchars (zc)
  "Pack the Z-characters ZC (a multiple of 3 of them) into bytes, marking the last word."
  (let ((bytes nil))
    (loop for (a b c) on zc by #'cdddr
          do (let ((w (logior (ash a 10) (ash b 5) c))) (push (ash w -8) bytes) (push (logand w #xFF) bytes)))
    (setq bytes (nreverse bytes))
    (setf (nth (- (length bytes) 2) bytes) (logior #x80 (nth (- (length bytes) 2) bytes)))
    bytes))

(defun zm-encode-text (text version)
  "The bytes of TEXT as a Z-machine string."
  (let ((zc (%zm-zchars text version)))
    (loop while (or (null zc) (/= 0 (mod (length zc) 3))) do (setq zc (append zc (list 5))))
    (%zm-pack-zchars zc)))

(defun zm-dictionary-key (text version)
  "The bytes a dictionary entry for TEXT holds: 6 Z-characters in version 3, 9 later, padded with 5s."
  (let* ((n (if (< version 4) 6 9)) (zc (%zm-zchars (string-downcase text) version)))
    (%zm-pack-zchars (if (> (length zc) n) (subseq zc 0 n) (append zc (make-list (- n (length zc)) :initial-element 5))))))

(defun zm-decode-text (addr &optional (mem *zmem*))
  "The text of the Z-machine string at ADDR."
  (with-output-to-string (s)
    ;; A2's characters start at Z-character 8 (6 is the escape, 7 a new line)
    (let ((alphabet 0) (pending nil) (a addr) (a2 (concatenate 'string "        " (subseq +zm-a2-v3+ 2))))
      (loop
        (let* ((w (logior (ash (aref mem a) 8) (aref mem (1+ a)))))
          (dolist (z (list (logand (ash w -10) 31) (logand (ash w -5) 31) (logand w 31)))
            (cond ((consp pending)
                   (if (null (cdr pending)) (setf (cdr pending) (list z))
                       (progn (write-char (code-char (logior (ash (second pending) 5) z)) s) (setq pending nil))))
                  ((eq pending :escape) (setq pending (list :x z)))
                  ((= z 0) (write-char #\Space s) (setq alphabet 0))
                  ((member z '(1 2 3)) (setq alphabet 0))  ; abbreviations: none are made
                  ((= z 4) (setq alphabet 1))
                  ((= z 5) (setq alphabet 2))
                  (t (case alphabet
                       (0 (write-char (code-char (+ (char-code #\a) (- z 6))) s))
                       (1 (write-char (code-char (+ (char-code #\A) (- z 6))) s))
                       (2 (cond ((= z 6) (setq pending :escape)) ((= z 7) (write-char #\Newline s))
                                (t (write-char (char a2 z) s)))))
                     (unless (eq pending :escape) (setq alphabet 0)))))
          (incf a 2)
          (when (logtest w #x8000) (return)))))))

;;; ---- output ------------------------------------------------------------------------------------------------------------

(defun %zm-emit-char (c)
  (let ((m *zm*))
    (cond ((zmachine-quiet m))
          ((zmachine-redirect m)
           (let* ((r (first (zmachine-redirect m))) (tb (car r)) (n (cdr r)))
             (zm-putb (+ tb 2 n) (if (char= c #\Newline) 13 (min 255 (char-code c))))
             (setf (cdr r) (1+ n))))
          ((= (zmachine-window m) 1)
           (%zm-upper-char c))
          (t (write-char c (zmachine-out m))
             (setf (zmachine-column m) (if (char= c #\Newline) 0 (1+ (zmachine-column m))))))))

(defun zm-print-string (s)
  (let ((m *zm*))
    (cond ((zmachine-quiet m))
          ((or (zmachine-redirect m) (= (zmachine-window m) 1)) (loop for c across s do (%zm-emit-char c)))
          (t (write-string s (zmachine-out m))
             (let ((nl (position #\Newline s :from-end t)))
               (setf (zmachine-column m) (if nl (- (length s) nl 1) (+ (zmachine-column m) (length s))))))))
  1)

(defun zm-printc (c) (%zm-emit-char (if (= c 13) #\Newline (code-char (%zu c)))) 1)
(defun zm-printn (n) (zm-print-string (format nil "~D" (%zs n))))
(defun zm-crlf () (%zm-emit-char #\Newline) 1)
(defun zm-print (handle) (zm-print-string (zm-string-text handle)))
(defun zm-printb (addr) (zm-print-string (zm-decode-text (%zu addr))))
(defun zm-printd (o) (zm-print-string (zm-object-name o)))
(defun zm-printt (tbl width &optional (height 1) (skip 0))
  (dotimes (row height)
    (when (> row 0) (zm-crlf))
    (dotimes (i width) (zm-printc (zm-getb (+ (%zu tbl) (* row (+ width skip)) i)))))
  1)

(defun zm-object-name (o)
  (if (= o 0) "" (let ((tb (%zm-ptable o))) (if (= (aref *zmem* tb) 0) "" (zm-decode-text (1+ tb))))))

(defun zm-string-text (handle)
  (let* ((m *zm*) (i (- (%zu handle) (zmachine-string-base m))) (v (zmachine-strings m)))
    (if (< -1 i (length v)) (svref v i) (%zm-error "~D is not a string" handle))))

;;; The upper window: a few lines of text the game draws (a status line).  It is kept as strings and shown by the
;;; status function, if there is one, before input is read.
(defun %zm-upper-char (c)
  (let* ((m *zm*) (lines (zmachine-upper m)) (row (1- (zmachine-cursor-row m))) (col (1- (zmachine-cursor-col m))))
    (when (and lines (< -1 row (length lines)))
      (let ((line (svref lines row)))
        (if (char= c #\Newline)
            (setf (zmachine-cursor-row m) (1+ (zmachine-cursor-row m)) (zmachine-cursor-col m) 1)
            (progn (when (< -1 col (length line)) (setf (char line col) c))
                   (incf (zmachine-cursor-col m))))))))

(defun zm-split (n)
  (let ((m *zm*))
    (setf (zmachine-upper-lines m) n
          (zmachine-upper m) (coerce (loop repeat n collect (make-string (zmachine-screen-width m) :initial-element #\Space))
                                     'simple-vector)))
  1)

(defun zm-screen (w)
  (let ((m *zm*)) (setf (zmachine-window m) (if (= w 1) 1 0))
    (when (= w 1) (setf (zmachine-cursor-row m) 1 (zmachine-cursor-col m) 1)))
  1)

(defun zm-curset (row col &optional window)
  (declare (ignore window))
  (let ((m *zm*)) (setf (zmachine-cursor-row m) row (zmachine-cursor-col m) col)) 1)

(defun zm-erase (w)
  (let ((m *zm*))
    (when (and (member w '(-1 -2 1)) (zmachine-upper m))
      (loop for line across (zmachine-upper m) do (fill line #\Space)))
    (when (= w -1) (zm-split 0)))
  1)

(defun zm-dirout (n &optional tbl)
  (let ((m *zm*))
    (cond ((= n 3) (zm-putw tbl 0) (push (cons (%zu tbl) 0) (zmachine-redirect m)))
          ((= n -3) (let ((r (pop (zmachine-redirect m)))) (when r (zm-putw (car r) (cdr r)))))
          (t nil)))
  1)

(defun %zm-show-status ()
  "Before reading: the version 3 status line, or the upper window's lines, given to the status function."
  (let ((m *zm*))
    (when (and (zmachine-status-fn m) (not (zmachine-quiet m)))
      (if (< (zmachine-version m) 4)
          (let ((loc (svref *zglobals* 0)))
            (funcall (zmachine-status-fn m) (if (<= 1 loc (zmachine-object-count m)) (zm-object-name loc) "")
                     (svref *zglobals* 1) (svref *zglobals* 2) (zgame-time-status (zmachine-game m))))
          (when (and (zmachine-upper m) (> (length (zmachine-upper m)) 0))
            (funcall (zmachine-status-fn m) (coerce (zmachine-upper m) 'list) nil nil :lines))))))

;;; ---- input -------------------------------------------------------------------------------------------------------------

(defun %zm-next-input (kind)
  "The next line (KIND :LINE) or key (:KEY) of input: from the replay, or read and logged."
  (let ((m *zm*))
    (if (zmachine-replay m)
        (let ((x (pop (zmachine-replay m)))) (push x (zmachine-log m)) (incf (zmachine-log-count m)) x)
        (progn
          (when (zmachine-target m)       ; the replay ran out before its save point: carry on live
            (setf (zmachine-target m) nil (zmachine-quiet m) nil))
          (%zm-show-status)
          (finish-output (zmachine-out m))
          (let ((x (if (eq kind :key)
                       (funcall (or (zmachine-key-fn m) (zmachine-input-fn m)))
                       (funcall (zmachine-input-fn m)))))
            (when (eq x :eof) (throw 'zm-run :quit))
            (when (eq kind :key) (setq x (if (stringp x) (if (> (length x) 0) (char x 0) #\Newline) x)))
            (push x (zmachine-log m)) (incf (zmachine-log-count m))
            (setf (zmachine-column m) 0)
            x)))))

(defun %zm-tokenize (text-start text-end parse &optional (text-offset 0))
  "Split the characters at TEXT-START..TEXT-END into words and fill the parse buffer PARSE."
  (let* ((m *zm*) (seps (zmachine-dict-separators m)) (max (aref *zmem* parse)) (count 0) (i text-start))
    (flet ((emit (start end)
             (when (< count max)
               (let* ((word (map 'string #'code-char (subseq *zmem* start end)))
                      (addr (or (gethash (zm-dictionary-key word (zmachine-version m)) (zmachine-dict-entries m)) 0))
                      (e (+ parse 2 (* 4 count))))
                 (zm-putw e addr)
                 (setf (aref *zmem* (+ e 2)) (- end start) (aref *zmem* (+ e 3)) (+ (- start text-start) text-offset))
                 (incf count)))))
      (loop while (< i text-end)
            do (let ((c (code-char (aref *zmem* i))))
                 (cond ((char= c #\Space) (incf i))
                       ((member c seps) (emit i (1+ i)) (incf i))
                       (t (let ((start i))
                            (loop while (and (< i text-end) (let ((d (code-char (aref *zmem* i)))) (not (or (char= d #\Space) (member d seps)))))
                                  do (incf i))
                            (emit start i)))))))
    (setf (aref *zmem* (1+ parse)) count)))

(defun zm-read (text parse)
  "READ (sread or aread): read a line into the text buffer TEXT and its words into the parse buffer PARSE."
  (let* ((m *zm*) (text (%zu text)) (parse (%zu parse)) (v3 (%zm-v3-p))
         (max (aref *zmem* text))
         (line (string-downcase (string-right-trim '(#\Return #\Newline) (%zm-next-input :line))))
         (line (if (> (length line) (if v3 (max 0 (1- max)) max)) (subseq line 0 (if v3 (max 0 (1- max)) max)) line)))
    (if v3
        (progn (loop for c across line for i from 1 do (setf (aref *zmem* (+ text i)) (min 255 (char-code c))))
               (setf (aref *zmem* (+ text 1 (length line))) 0)
               (when (/= parse 0) (%zm-tokenize (+ text 1) (+ text 1 (length line)) parse 1)))
        (progn (setf (aref *zmem* (1+ text)) (length line))
               (loop for c across line for i from 2 do (setf (aref *zmem* (+ text i)) (min 255 (char-code c))))
               (when (/= parse 0) (%zm-tokenize (+ text 2) (+ text 2 (length line)) parse 2))))
    13))

(defun zm-lex (text parse)
  "LEX (tokenise): fill the parse buffer PARSE from the text buffer TEXT."
  (let ((text (%zu text)) (parse (%zu parse)))
    (if (%zm-v3-p)
        (let ((end (or (position 0 *zmem* :start (1+ text)) (1+ text)))) (%zm-tokenize (1+ text) end parse 1))
        (%zm-tokenize (+ text 2) (+ text 2 (aref *zmem* (1+ text))) parse 2)))
  1)

(defun zm-input (&rest args)
  "INPUT (read_char): one key, as a ZSCII code."
  (declare (ignore args))
  (let ((c (%zm-next-input :key))) (if (char= c #\Newline) 13 (char-code c))))

;;; ---- random numbers ----------------------------------------------------------------------------------------------------

(defun %zm-next-random ()
  (let ((m *zm*))
    (setf (zmachine-rng m) (mod (+ (* (zmachine-rng m) 1103515245) 12345) 2147483648))
    (ash (zmachine-rng m) -8)))

(defun zm-random (n)
  (let ((n (%zs n)) (m *zm*))
    (cond ((> n 0) (1+ (mod (%zm-next-random) n)))
          ((< n 0) (setf (zmachine-rng m) (- n)) 0)
          (t (setf (zmachine-rng m) (zmachine-seed m)) 0))))

;;; ---- the stack, CATCH and THROW ------------------------------------------------------------------------------------

(defun zm-push (v) (push v (zmachine-stack *zm*)) 1)
(defun zm-pop () (if (zmachine-stack *zm*) (pop (zmachine-stack *zm*)) (%zm-error "POP: the stack is empty")))
(defun zm-fstack () (pop (zmachine-stack *zm*)) 1)

(defun %zm-catch-id (tag)
  (let* ((m *zm*) (id (zmachine-next-catch m)))
    (setf (zmachine-next-catch m) (1+ (mod id 30000)))
    (push (cons id tag) (zmachine-catches m))
    id))

(defun zm-throw (v frame)
  (let ((c (assoc frame (zmachine-catches *zm*))))
    (unless c (%zm-error "THROW: the frame ~D is not active" frame))
    (throw (cdr c) v)))

;;; ---- routines ----------------------------------------------------------------------------------------------------------

(defun zm-routine-fn (handle)
  (let* ((m *zm*) (i (- (%zu handle) (zmachine-routine-base m))) (v (zmachine-routines m)))
    (if (< -1 i (length v)) (svref v i) (%zm-error "~D is not a routine" handle))))

(defun zm-apply (handle &rest args)
  "Call the routine whose address is HANDLE (0 does nothing and gives 0)."
  (if (= handle 0) 0 (apply (zm-routine-fn handle) args)))

;;; ---- saving, restoring, undo, restart ------------------------------------------------------------------------------------

(defun zm-save (&rest args)
  "SAVE: write the log of input up to here.  2 when this is the save point a RESTORE came back to."
  (declare (ignore args))
  (let ((m *zm*))
    (incf (zmachine-save-count m))
    (cond ((and (zmachine-target m) (equal (zmachine-target m) (list :save (zmachine-save-count m))))
           (setf (zmachine-target m) nil (zmachine-quiet m) nil (zmachine-replay m) nil)
           (if (%zm-v3-p) 1 2))
          ((zmachine-quiet m) 1)
          ((zmachine-save-fn m)
           (if (funcall (zmachine-save-fn m) (list :version 1 :game (zmachine-name m) :seed (zmachine-seed m)
                                                   :save (zmachine-save-count m) :log (reverse (zmachine-log m))))
               1 0))
          (t 0))))

(defun zm-restore (&rest args)
  "RESTORE: read a log and replay the game up to its save point (this call does not return when it works)."
  (declare (ignore args))
  (let* ((m *zm*) (data (and (zmachine-restore-fn m) (not (zmachine-quiet m)) (funcall (zmachine-restore-fn m)))))
    (if (and data (equal (getf data :game) (zmachine-name m)))
        (throw 'zm-run (list :replay (getf data :log) (list :save (getf data :save)) (getf data :seed)))
        0)))

(defun zm-isave ()
  (let ((m *zm*))
    (incf (zmachine-isave-count m))
    (if (and (zmachine-target m) (equal (zmachine-target m) (list :isave (zmachine-isave-count m))))
        (progn (setf (zmachine-target m) nil (zmachine-quiet m) nil (zmachine-replay m) nil) 2)
        (progn (setf (zmachine-last-isave m) (list (zmachine-isave-count m) (reverse (zmachine-log m)))) 1))))

(defun zm-irestore ()
  (let* ((m *zm*) (s (zmachine-last-isave m)))
    (if (or (null s) (zmachine-quiet m)) 0
        (throw 'zm-run (list :replay (second s) (list :isave (first s)) (zmachine-seed m))))))

(defun zm-restart () (throw 'zm-run (list :replay nil nil (zmachine-seed *zm*))))
(defun zm-quit () (throw 'zm-run :quit))

(defun %zm-reset (m)
  (setf (zmachine-mem m) (copy-seq (zmachine-initial-mem m))
        (zmachine-globals m) (copy-seq (zmachine-initial-globals m))
        (zmachine-stack m) nil (zmachine-catches m) nil (zmachine-redirect m) nil
        (zmachine-window m) 0 (zmachine-upper m) nil (zmachine-upper-lines m) 0
        (zmachine-log m) nil (zmachine-log-count m) 0
        (zmachine-save-count m) 0 (zmachine-isave-count m) 0 (zmachine-last-isave m) nil
        (zmachine-rng m) (zmachine-seed m)))

(defvar *zroutines* (vector) "The running game's routines, by index.")
(defmacro %zcall (k &rest args)
  "Call the game's routine number K (translated routine calls are written this way)."
  `(funcall (the function (svref *zroutines* ,k)) ,@args))

(defun zm-run (m &key (seed (random 1000000)) replay target)
  "Run the game in the machine M from the start until it quits, handling RESTART, RESTORE and UNDO by replay."
  (setf (zmachine-seed m) seed)
  (let ((*zm* m))
    (loop
      (%zm-reset m)
      (setf (zmachine-replay m) (copy-list replay) (zmachine-target m) target (zmachine-quiet m) (and target t))
      (let ((*zmem* (zmachine-mem m)) (*zglobals* (zmachine-globals m)) (*zroutines* (zmachine-routines m)))
        (let ((outcome (catch 'zm-run (zm-apply (zmachine-entry m)) :quit)))
          (if (and (consp outcome) (eq (first outcome) :replay))
              (setf replay (second outcome) target (third outcome) (zmachine-seed m) (fourth outcome))
              (progn (finish-output (zmachine-out m)) (return outcome))))))))
