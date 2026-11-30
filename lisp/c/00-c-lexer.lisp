;;;; 00-c-lexer.lisp -- the C Tool Kit: tokens and the preprocessor.
;;;;
;;;; The C Tool Kit compiles ANSI C (C89/C90), with a few later additions (// comments, declarations mixed with
;;;; statements and in FOR loops, long long, _Bool, inline, variadic macros), into Lisp, which the system compiler
;;;; then compiles to bytecode, as the Symbolics C Tool Kit did on Genera.  This file turns source text into
;;;; preprocessing tokens, runs the preprocessor (#define with # and ##, #include, conditional inclusion, #error,
;;;; #pragma) and gives the parser its tokens.  Every token keeps the byte offsets of its text in the main source,
;;;; so the editor can map errors and language units back to the buffer: tokens from a macro expansion have the
;;;; place of the macro's name, tokens from an included file the place of the #include line.

(in-package :cl)

(defstruct (ctoken (:conc-name ctok-) (:constructor %make-ctoken) (:copier %copy-ctoken))
  kind value text start end line col file bol space hide)

(define-condition c-syntax-error (error)
  ((message :initarg :message :reader c-error-message)
   (start :initarg :start :initform nil :reader c-error-start)
   (end :initarg :end :initform nil :reader c-error-end)
   (line :initarg :line :initform nil :reader c-error-line)
   (col :initarg :col :initform nil :reader c-error-col)
   (file :initarg :file :initform nil :reader c-error-file)
   (warning :initarg :warning :initform nil :reader c-error-warning-p))
  (:report (lambda (c s)
             (if (c-error-line c)
                 (format s "~@[~A: ~]line ~D, column ~D: ~:[~;warning: ~]~A" (c-error-file c) (c-error-line c) (c-error-col c)
                         (c-error-warning-p c) (c-error-message c))
                 (format s "~:[~;warning: ~]~A" (c-error-warning-p c) (c-error-message c))))))

(defparameter *c-keywords*
  '("auto" "break" "case" "char" "const" "continue" "default" "do" "double" "else" "enum" "extern" "float" "for" "goto"
    "if" "int" "long" "register" "return" "short" "signed" "sizeof" "static" "struct" "switch" "typedef" "union"
    "unsigned" "void" "volatile" "while"
    ;; later additions
    "inline" "restrict" "_Bool" "__inline" "__inline__" "__restrict" "__const" "__signed__" "__volatile__")
  "The reserved words of C.")

(defvar *c-keyword-table*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (k *c-keywords* h)
      (setf (gethash k h) (intern (string-upcase (string-trim "_" k)) "KEYWORD")))))

(defun c-reserved-word-p (name) (and (gethash name *c-keyword-table*) t))

(defparameter *c-clos-keywords* '(("class" . :class) ("generic" . :generic) ("method" . :method))
  "The reserved words of the object extension: reserved only after #pragma clos (which <clos.h> contains), so a
program that does not include <clos.h> may use them as names.")

(defparameter *c-punctuators*
  '(("<<=" . :shl-assign) (">>=" . :shr-assign) ("..." . :ellipsis)
    ("->" . :arrow) ("++" . :inc) ("--" . :dec) ("<<" . :shl) (">>" . :shr) ("<=" . :le) (">=" . :ge) ("==" . :eq)
    ("!=" . :ne) ("&&" . :andand) ("||" . :oror) ("*=" . :mul-assign) ("/=" . :div-assign) ("%=" . :mod-assign)
    ("+=" . :add-assign) ("-=" . :sub-assign) ("&=" . :and-assign) ("^=" . :xor-assign) ("|=" . :or-assign)
    ("##" . :hashhash) ("<:" . :lbrack) (":>" . :rbrack) ("<%" . :lbrace) ("%>" . :rbrace) ("%:" . :hash)
    ("(" . :lparen) (")" . :rparen) ("{" . :lbrace) ("}" . :rbrace) ("[" . :lbrack) ("]" . :rbrack) (";" . :semi)
    ("," . :comma) ("." . :dot) ("&" . :amp) ("*" . :star) ("+" . :plus) ("-" . :minus) ("~" . :tilde) ("!" . :not)
    ("/" . :slash) ("%" . :percent) ("<" . :lt) (">" . :gt) ("^" . :caret) ("|" . :bar) ("?" . :quest) (":" . :colon)
    ("=" . :assign) ("#" . :hash))
  "The punctuators of C (with the digraphs) and the keywords standing for them in tokens.")

(defvar *c-punct-table*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (p *c-punctuators* h) (setf (gethash (car p) h) (cdr p)))))

(defvar *c-punct-names*
  (let ((h (make-hash-table :test 'eq)))
    (dolist (p (reverse *c-punctuators*) h) (setf (gethash (cdr p) h) (car p)))))

(defun %c-punct-text (kw) (or (gethash kw *c-punct-names*) (string-downcase (symbol-name kw))))

(defun %cx-ident-start-p (c) (or (alpha-char-p c) (char= c #\_) (char= c #\$)))
(defun %cx-ident-char-p (c) (or (alpha-char-p c) (digit-char-p c) (char= c #\_) (char= c #\$)))

(defun %cx-error (msg start line col file &optional end)
  (error 'c-syntax-error :message msg :start start :end (or end (+ start 1)) :line line :col col :file file))

(defun %cx-error-at (tk fmt &rest args)
  (error 'c-syntax-error :message (apply #'format nil fmt args) :start (ctok-start tk)
                         :end (max (or (ctok-end tk) 0) (+ 1 (or (ctok-start tk) 0)))
                         :line (ctok-line tk) :col (ctok-col tk) :file (ctok-file tk)))

;;; ---- raw tokens ----------------------------------------------------------------------------------------------

(defun %cx-raw-lex (text file)
  "The preprocessing tokens of TEXT as a list ending with an :EOF token.  Kinds: :ID, :NUM (a preprocessing
number), :CHAR and :STR (raw text, escapes not yet processed), :PUNCT (value a keyword) and :OTHER.  BOL marks a
token that begins a line, SPACE one preceded by white space.  Comments are white space; a backslash-newline joins
lines.  Signals C-SYNTAX-ERROR for an unterminated comment, string or character constant."
  (let ((i 0) (n (length text)) (line 1) (line-start 0) (toks nil) (bol t) (space nil))
    (labels ((peek (k) (let ((j (+ i k))) (if (< j n) (char text j) nil)))
             (emit (kind value start)
               (push (%make-ctoken :kind kind :value value :text (subseq text start i) :start start :end i
                                   :line line :col (+ 1 (- start line-start)) :file file :bol bol :space space)
                     toks)
               (setq bol nil space nil))
             (newline (k) (setq line (+ line 1) line-start (+ k 1)))
             (quoted (close start what)
               (let ((l0 line) (c0 (+ 1 (- start line-start))))
                 (loop
                   (when (or (>= i n) (char= (char text i) #\Newline))
                     (%cx-error (format nil "Unterminated ~A" what) start l0 c0 file))
                   (let ((ch (char text i)))
                     (cond ((char= ch #\\)
                            (setq i (+ i 1))
                            (when (and (< i n) (char= (char text i) #\Newline)) (newline i))
                            (setq i (+ i 1)))
                           ((char= ch close) (setq i (+ i 1)) (return))
                           (t (setq i (+ i 1)))))))))
      (loop
        (when (>= i n) (return))
        (let ((c (char text i)) (start i))
          (cond
            ((char= c #\Newline) (newline i) (setq i (+ i 1) bol t space nil))
            ((or (member c '(#\Space #\Tab #\Return #\Page)) (= (char-code c) 11)) (setq i (+ i 1) space t))
            ((and (char= c #\\) (eql (peek 1) #\Newline)) (newline (+ i 1)) (setq i (+ i 2) space t))
            ((and (char= c #\\) (eql (peek 1) #\Return) (eql (peek 2) #\Newline)) (newline (+ i 2)) (setq i (+ i 3) space t))
            ((and (char= c #\/) (eql (peek 1) #\*))
             (let ((l0 line) (c0 (+ 1 (- i line-start))))
               (setq i (+ i 2))
               (loop
                 (when (>= i n) (%cx-error "Unterminated comment" start l0 c0 file))
                 (let ((ch (char text i)))
                   (cond ((char= ch #\Newline) (newline i) (setq i (+ i 1)))
                         ((and (char= ch #\*) (eql (peek 1) #\/)) (setq i (+ i 2)) (return))
                         (t (setq i (+ i 1))))))
               (setq space t)))
            ((and (char= c #\/) (eql (peek 1) #\/))
             (loop (when (or (>= i n) (char= (char text i) #\Newline)) (return))
                   (if (and (char= (char text i) #\\) (eql (peek 1) #\Newline)) (progn (newline (+ i 1)) (setq i (+ i 2))) (setq i (+ i 1))))
             (setq space t))
            ((and (member c '(#\L #\u #\U)) (member (peek 1) '(#\' #\")))
             (setq i (+ i 2))
             (if (char= (char text (- i 1)) #\') (progn (quoted #\' start "character constant") (emit :char nil start))
                 (progn (quoted #\" start "string") (emit :str nil start))))
            ;; an editor template item, ⊂...⊃, stands for an identifier that has not been filled in
            ((and (char= c (char +template-open-string+ 0)) (<= (+ i +template-mark-length+) n)
                  (string= (subseq text i (+ i +template-mark-length+)) +template-open-string+))
             (let ((e (search +template-close-string+ text :start2 (+ i +template-mark-length+))))
               (setq i (if e (+ e +template-mark-length+) n))
               (emit :id (subseq text start i) start)))
            ((%cx-ident-start-p c)
             (loop (when (or (>= i n) (not (%cx-ident-char-p (char text i)))) (return)) (setq i (+ i 1)))
             (emit :id (subseq text start i) start))
            ((or (digit-char-p c) (and (char= c #\.) (peek 1) (digit-char-p (peek 1))))
             (setq i (+ i 1))
             (loop
               (when (>= i n) (return))
               (let ((ch (char text i)))
                 (cond ((and (member ch '(#\+ #\-)) (member (char text (- i 1)) '(#\e #\E #\p #\P))
                             ;; 0x1e+5 is not an exponent, but C's preprocessing numbers take it as one too
                             t)
                        (setq i (+ i 1)))
                       ((or (%cx-ident-char-p ch) (char= ch #\.)) (setq i (+ i 1)))
                       (t (return)))))
             (emit :num (subseq text start i) start))
            ((char= c #\') (setq i (+ i 1)) (quoted #\' start "character constant") (emit :char nil start))
            ((char= c #\") (setq i (+ i 1)) (quoted #\" start "string") (emit :str nil start))
            (t
             (let ((p (or (and (<= (+ i 3) n) (gethash (subseq text i (+ i 3)) *c-punct-table*) 3)
                          (and (<= (+ i 2) n) (gethash (subseq text i (+ i 2)) *c-punct-table*) 2)
                          (and (gethash (subseq text i (+ i 1)) *c-punct-table*) 1))))
               (if p
                   (progn (setq i (+ i p)) (emit :punct (gethash (subseq text start i) *c-punct-table*) start))
                   (progn (setq i (+ i 1)) (emit :other (string c) start)))))))))
    (push (%make-ctoken :kind :eof :value nil :text "" :start n :end n :line line :col (+ 1 (- n line-start)) :file file
                        :bol t :space nil)
          toks)
    (nreverse toks)))

;;; ---- escapes, characters and numbers ----------------------------------------------------------------------------

(defun %cx-utf8-bytes (code)
  "The UTF-8 encoding of the character code CODE, as a list of bytes."
  (cond ((< code #x80) (list code))
        ((< code #x800) (list (logior #xC0 (ash code -6)) (logior #x80 (logand code #x3F))))
        ((< code #x10000) (list (logior #xE0 (ash code -12)) (logior #x80 (logand (ash code -6) #x3F)) (logior #x80 (logand code #x3F))))
        (t (list (logior #xF0 (ash code -18)) (logior #x80 (logand (ash code -12) #x3F))
                 (logior #x80 (logand (ash code -6) #x3F)) (logior #x80 (logand code #x3F))))))

(defun %cx-decode-quoted (tk)
  "The contents of the character constant or string token TK: a list of (code . raw-p), RAW-P true for a value
given by an octal or hexadecimal escape (a byte, not a character)."
  (let* ((text (ctok-text tk)) (q (position-if (lambda (c) (member c '(#\' #\"))) text))
         (i (+ q 1)) (n (- (length text) 1)) (out nil))
    (flet ((bad (fmt &rest args) (apply #'%cx-error-at tk fmt args)))
      (loop
        (when (>= i n) (return))
        (let ((c (char text i)))
          (cond
            ((and (char= c #\\) (< (+ i 1) n) (char= (char text (+ i 1)) #\Newline)) (setq i (+ i 2)))
            ((char= c #\\)
             (setq i (+ i 1))
             (let ((e (char text i)))
               (setq i (+ i 1))
               (case e
                 (#\n (push (cons 10 nil) out)) (#\t (push (cons 9 nil) out)) (#\r (push (cons 13 nil) out))
                 (#\a (push (cons 7 nil) out)) (#\b (push (cons 8 nil) out)) (#\f (push (cons 12 nil) out))
                 (#\v (push (cons 11 nil) out)) (#\e (push (cons 27 nil) out))
                 ((#\\ #\' #\" #\?) (push (cons (char-code e) nil) out))
                 ((#\x #\X)
                  (let ((j i))
                    (loop (when (or (>= j n) (not (digit-char-p (char text j) 16))) (return)) (setq j (+ j 1)))
                    (when (= j i) (bad "\\x is not followed by hexadecimal digits"))
                    (push (cons (logand (parse-integer text :start i :end j :radix 16) #xFF) t) out)
                    (setq i j)))
                 ((#\u #\U)
                  (let ((j (+ i (if (char= e #\u) 4 8))))
                    (when (> j n) (bad "Incomplete universal character name"))
                    (push (cons (parse-integer text :start i :end j :radix 16) nil) out)
                    (setq i j)))
                 (t
                  (if (digit-char-p e 8)
                      (let ((j i) (k 1))
                        (loop (when (or (>= j n) (>= k 3) (not (digit-char-p (char text j) 8))) (return)) (setq j (+ j 1) k (+ k 1)))
                        (push (cons (logand (parse-integer text :start (- i 1) :end j :radix 8) #xFF) t) out)
                        (setq i j))
                      (bad "Unknown escape sequence \\~A" e))))))
            (t (push (cons (char-code c) nil) out) (setq i (+ i 1)))))))
    (nreverse out)))

(defun %cx-string-bytes (tk)
  "The bytes of the string token TK (UTF-8 for characters beyond ASCII), without the terminating null."
  (let ((acc nil))
    (dolist (x (%cx-decode-quoted tk))
      (if (cdr x) (push (car x) acc) (dolist (b (%cx-utf8-bytes (car x))) (push b acc))))
    (nreverse acc)))

(defun %cx-char-value (tk)
  "The int value of the character constant TK: a plain char is signed, so '\\377' is -1."
  (let ((cs (%cx-decode-quoted tk)) (wide (member (char (ctok-text tk) 0) '(#\L #\u #\U))))
    (when (null cs) (%cx-error-at tk "Empty character constant"))
    (if (and (null (cdr cs)) (or wide (> (car (car cs)) 127) (cdr (car cs))))
        (let ((v (car (car cs))))
          (if (and (not wide) (<= 128 v 255)) (- v 256) v))
        (let ((v 0))
          (dolist (c cs) (setq v (logior (ash v 8) (logand (car c) #xFF))))
          (if (> (length cs) 4) (%cx-error-at tk "Character constant too long") v)))))

(defun %cx-parse-number (tk)
  "(values kind value type) for the preprocessing number token TK: KIND :INT or :FLOAT; TYPE one of :INT :UINT
:LONG :ULONG :LLONG :ULLONG for integers, :FLOAT or :DOUBLE for floating constants."
  (let* ((text (ctok-text tk)) (n (length text))
         (hex (and (> n 1) (char= (char text 0) #\0) (char-equal (char text 1) #\x)))
         (floatp (if hex (find-if (lambda (c) (member c '(#\. #\p #\P))) text)
                     (find-if (lambda (c) (member c '(#\. #\e #\E))) text))))
    (if floatp
        (let* ((end n) (type :double))
          (when (member (char text (- n 1)) '(#\f #\F)) (setq end (- n 1) type :float))
          (when (member (char text (- n 1)) '(#\l #\L)) (setq end (- n 1)))
          (values :float (%cx-parse-float text end hex tk) type))
        (let* ((end n) (u nil) (l 0))
          (loop (when (= end 0) (return))
                (let ((c (char text (- end 1))))
                  (cond ((char-equal c #\u) (setq u t end (- end 1)))
                        ((char-equal c #\l) (setq l (+ l 1) end (- end 1)))
                        (t (return)))))
          (let* ((base (cond (hex 16) ((and (> end 1) (char= (char text 0) #\0)) 8) (t 10)))
                 (from (cond (hex 2) ((= base 8) 1) (t 0)))
                 (v (if (= from end) (if (= base 8) 0 (%cx-error-at tk "Invalid number ~A" text))
                        (or (ignore-errors (parse-integer text :start from :end end :radix base))
                            (%cx-error-at tk "Invalid ~:[~;octal ~]number ~A" (= base 8) text)))))
            (when (> l 2) (%cx-error-at tk "Invalid number suffix in ~A" text))
            (values :int v
                    (let ((dec (= base 10)))
                      (cond ((and (not u) (= l 0) (<= v 2147483647)) :int)
                            ((and (not dec) (= l 0) (<= v 4294967295)) :uint)
                            ((and u (= l 0) (<= v 4294967295)) :uint)
                            ((and (not u) (< l 2) (<= v 9223372036854775807)) :long)
                            ((and (or u (not dec)) (< l 2) (<= v 18446744073709551615)) :ulong)
                            ((and (not u) (<= v 9223372036854775807)) :llong)
                            ((<= v 18446744073709551615) :ullong)
                            (t (%cx-error-at tk "The integer constant ~A is too large" text))))))))))

(defun %cx-parse-float (text end hex tk)
  (handler-case
      (if hex
          (let* ((p (position-if (lambda (c) (char-equal c #\p)) text))
                 (mant (subseq text 2 (or p end))) (ex (if p (parse-integer text :start (+ p 1) :end end) 0))
                 (dot (position #\. mant)) (digits (remove #\. mant))
                 (scale (if dot (* 4 (- (length mant) dot 1)) 0)))
            (float (* (parse-integer digits :radix 16) (expt 2 (- ex scale))) 1d0))
          (let* ((e (position-if (lambda (c) (char-equal c #\e)) text))
                 (mant (subseq text 0 (or e end)))
                 (ex (if e (parse-integer text :start (+ e 1) :end end) 0))
                 (dot (position #\. mant))
                 (digits (remove #\. mant))
                 (scale (if dot (- (length mant) dot 1) 0)))
            (float (* (if (string= digits "") 0 (parse-integer digits)) (expt 10 (- ex scale))) 1d0)))
    (error () (%cx-error-at tk "Invalid floating constant ~A" text))))

;;; ---- the preprocessor ----------------------------------------------------------------------------------------

(defvar *c-system-headers* (make-hash-table :test 'equal)
  "The text of the standard headers, by name (\"stdio.h\").  Filled in by the run-time library.")
(defvar *c-include-path* nil "Directories searched for #include files after the including file's own directory.")
(defvar *c-predefined-macros* nil "An alist (NAME . definition-text) of macros defined before every compilation.")

(defstruct (cmacro (:copier nil)) name params variadic body builtin)

(defstruct (cpp (:conc-name cpp-) (:constructor %make-cpp) (:copier nil))
  (macros (make-hash-table :test 'equal)) (errors nil) (depth 0) directory (once nil) (out nil) (main-file nil)
  (pragmas nil) (expanded 0))

(defvar *c-max-expansion* 1000000 "The most tokens macro expansion may produce in one translation unit.")

(defvar *cx-position* nil "While an included file is read: (start . end) of the #include line in the main source.")
(defvar *cx-directory* nil "The directory of the file being preprocessed (for #include \"...\").")

(defun %cx-note (cpp c) (push c (cpp-errors cpp)) (when (> (length (cpp-errors cpp)) 100) (error c)))

(defun %cx-define-builtin (cpp name fn)
  (setf (gethash name (cpp-macros cpp)) (make-cmacro :name name :builtin fn)))

(defun %cx-month-name (m) (nth (- m 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")))

(defun %cx-make-cpp (directory file)
  (let ((cpp (%make-cpp :directory directory :main-file file)))
    (%cx-define-builtin cpp "__LINE__" (lambda (tk) (%cx-synth tk :num (format nil "~D" (or (ctok-line tk) 0)))))
    (%cx-define-builtin cpp "__FILE__" (lambda (tk) (%cx-synth tk :str (format nil "~S" (or (ctok-file tk) "string")))))
    (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time))
      (let ((date (format nil "\"~A ~2D ~D\"" (%cx-month-name mo) d y)) (time (format nil "\"~2,'0D:~2,'0D:~2,'0D\"" h mi s)))
        (%cx-define-builtin cpp "__DATE__" (lambda (tk) (%cx-synth tk :str date)))
        (%cx-define-builtin cpp "__TIME__" (lambda (tk) (%cx-synth tk :str time)))))
    (dolist (d (append '(("__STDC__" . "1") ("__STDC_VERSION__" . "199409L") ("__STDC_HOSTED__" . "1")
                         ("__NEOGENERA__" . "1") ("__LP64__" . "1") ("__CHAR_BIT__" . "8"))
                       *c-predefined-macros*))
      (%cx-define-text cpp (car d) (cdr d)))
    cpp))

(defun %cx-synth (at kind text)
  (%make-ctoken :kind kind :value (if (eq kind :id) text nil) :text text :start (ctok-start at) :end (ctok-end at)
                :line (ctok-line at) :col (ctok-col at) :file (ctok-file at) :space (ctok-space at) :hide (ctok-hide at)))

(defun %cx-define-text (cpp name text)
  "Define NAME as the object-like macro TEXT (or, when NAME has a parameter list, a function-like one)."
  (let ((toks (butlast (%cx-raw-lex (format nil "~A ~A" name (or text "")) "<command line>"))))
    (%cx-define cpp toks (car toks))))

(defun %cx-param-index (m name) (and (listp (cmacro-params m)) (position name (cmacro-params m) :test #'string=)))

(defun %cx-define (cpp toks at)
  "#define with the tokens TOKS after the directive name."
  (let ((name-tk (car toks)))
    (unless (and name-tk (eq (ctok-kind name-tk) :id)) (%cx-error-at (or name-tk at) "#define needs a macro name"))
    (let* ((name (ctok-text name-tk)) (rest (cdr toks)) (params nil) (variadic nil) (fnlike nil))
      (when (string= name "defined") (%cx-error-at name-tk "\"defined\" cannot be a macro name"))
      ;; a function-like macro has ( right after its name, with no space
      (when (and rest (eq (ctok-value (car rest)) :lparen) (eq (ctok-kind (car rest)) :punct) (not (ctok-space (car rest))))
        (setq fnlike t rest (cdr rest))
        (loop
          (let ((tk (pop rest)))
            (cond ((null tk) (%cx-error-at name-tk "Unterminated parameter list of macro ~A" name))
                  ((and (eq (ctok-kind tk) :punct) (eq (ctok-value tk) :rparen) (null params)) (return))
                  ((and (eq (ctok-kind tk) :punct) (eq (ctok-value tk) :ellipsis))
                   (setq variadic t) (push "__VA_ARGS__" params)
                   (let ((close (pop rest)))
                     (unless (and close (eq (ctok-value close) :rparen)) (%cx-error-at (or close tk) "\")\" expected after ... in macro ~A" name)))
                   (return))
                  ((eq (ctok-kind tk) :id)
                   (when (member (ctok-text tk) params :test #'string=) (%cx-error-at tk "Duplicate macro parameter ~A" (ctok-text tk)))
                   (push (ctok-text tk) params)
                   (let ((sep (pop rest)))
                     (cond ((and sep (eq (ctok-value sep) :comma)) nil)
                           ((and sep (eq (ctok-value sep) :rparen)) (return))
                           ((and sep (eq (ctok-value sep) :ellipsis))
                            ;; GNU named variadic parameter  args...
                            (setq variadic t)
                            (let ((close (pop rest))) (unless (and close (eq (ctok-value close) :rparen)) (%cx-error-at sep "\")\" expected")))
                            (return))
                           (t (%cx-error-at (or sep tk) "\",\" or \")\" expected in the parameters of macro ~A" name)))))
                  (t (%cx-error-at tk "Invalid macro parameter ~A" (ctok-text tk))))))
        (setq params (nreverse params)))
      (let ((m (make-cmacro :name name :params (if fnlike (or params :none) nil) :variadic variadic
                            :body (mapcar (lambda (tk) (let ((c (%copy-ctoken tk))) (setf (ctok-bol c) nil) c)) rest))))
        (when (and rest (eq (ctok-value (car rest)) :hashhash)) (%cx-error-at (car rest) "## cannot begin a macro body"))
        (when (and rest (eq (ctok-value (car (last rest))) :hashhash)) (%cx-error-at (car (last rest)) "## cannot end a macro body"))
        (setf (gethash name (cpp-macros cpp)) m)))))

(defun %cx-is (tk kind &optional value)
  (and (ctoken-p tk) (eq (ctok-kind tk) kind) (or (null value) (eq (ctok-value tk) value))))

(defun %cx-macro-params (m) (if (eq (cmacro-params m) :none) nil (cmacro-params m)))

(defun %cx-collect-args (m name-tk stream)
  "Read the arguments of a call of the function-like macro M from STREAM, which starts with \"(\": (values args
rparen rest), ARGS a list of token lists (one per parameter), or NIL when the call is unterminated."
  (let ((depth 0) (args nil) (cur nil) (rest (cdr stream)) (nparams (length (%cx-macro-params m))))
    (loop
      (let ((tk (car rest)))
        (when (or (null tk) (and (ctoken-p tk) (member (ctok-kind tk) '(:eof :file-end))))
          (%cx-error-at name-tk "Unterminated call of macro ~A" (cmacro-name m)))
        (setq rest (cdr rest))
        (cond ((eq tk :empty) nil)
              ((and (%cx-is tk :punct :rparen) (= depth 0))
               (push (nreverse cur) args)
               (setq args (nreverse args))
               (when (and (= nparams 0) (equal args '(nil))) (setq args nil))
               (when (and (cmacro-variadic m) (= (length args) (- nparams 1))) (setq args (append args (list nil))))
               (unless (= (length args) nparams)
                 (%cx-error-at name-tk "Macro ~A takes ~D argument~:P, not ~D" (cmacro-name m) nparams (length args)))
               (return (values args tk rest)))
              ((and (%cx-is tk :punct :comma) (= depth 0)
                    (not (and (cmacro-variadic m) (>= (length args) (- nparams 1)))))
               (push (nreverse cur) args) (setq cur nil))
              (t (cond ((%cx-is tk :punct :lparen) (setq depth (+ depth 1)))
                       ((%cx-is tk :punct :rparen) (setq depth (- depth 1))))
                 (push tk cur)))))))

(defun %cx-stringize (toks at)
  (let ((out (make-string-output-stream)) (first t))
    (write-char #\" out)
    (dolist (tk toks)
      (when (and (ctok-space tk) (not first)) (write-char #\Space out))
      (setq first nil)
      (if (member (ctok-kind tk) '(:str :char))
          (dolist (c (coerce (ctok-text tk) 'list)) (when (member c '(#\\ #\")) (write-char #\\ out)) (write-char c out))
          (write-string (ctok-text tk) out)))
    (write-char #\" out)
    (%cx-synth at :str (get-output-stream-string out))))

(defun %cx-paste (a b at)
  "The token made by pasting A and B (##)."
  (let* ((text (%string-concat (ctok-text a) (ctok-text b)))
         (toks (handler-case (%cx-raw-lex text (ctok-file at)) (c-syntax-error () nil))))
    (unless (and toks (= (length toks) 2))
      (%cx-error-at at "Pasting ~S and ~S does not give a valid token" (ctok-text a) (ctok-text b)))
    (let ((tk (car toks)))
      (setf (ctok-start tk) (ctok-start at) (ctok-end tk) (ctok-end at) (ctok-line tk) (ctok-line at) (ctok-col tk) (ctok-col at)
            (ctok-file tk) (ctok-file at) (ctok-space tk) (ctok-space a) (ctok-bol tk) nil (ctok-hide tk) (ctok-hide a))
      tk)))

(defun %cx-subst (cpp m args hs at)
  "The replacement of the macro M with the arguments ARGS (lists of tokens), every token hidden from HS and placed at AT."
  (let ((body (cmacro-body m)) (out nil))
    (flet ((param (tk) (and (eq (ctok-kind tk) :id) (%cx-param-index m (ctok-text tk))))
           (arg (k) (nth k args)))
      (loop
        (when (null body) (return))
        (let* ((tk (pop body)) (next (car body)) (p (param tk)))
          (cond
            ;; #param
            ((and (%cx-is tk :punct :hash) (cmacro-params m) next (param next))
             (pop body)
             (let ((s (%cx-stringize (arg (param next)) at))) (setf (ctok-space s) (ctok-space tk)) (push s out)))
            ;; a ## b
            ((%cx-is tk :punct :hashhash)
             (let* ((rhs (pop body)) (rp (and rhs (param rhs)))
                    (rtoks (if rp (arg rp) (list rhs))))
               (cond ((and rp (cmacro-variadic m) (= rp (- (length (cmacro-params m)) 1))
                           out (%cx-is (car out) :punct :comma))
                      ;; , ## __VA_ARGS__: the comma goes when there are no variable arguments (a GNU extension)
                      (if (null rtoks) (pop out) (dolist (a (%cx-expand-list cpp rtoks)) (push (%copy-ctoken a) out))))
                     ((null rtoks) nil)
                     ((or (null out) (eq (car out) :placemarker)) (when out (pop out)) (dolist (r rtoks) (push r out)))
                     (t (let ((l (pop out))) (push (%cx-paste l (car rtoks) at) out) (dolist (r (cdr rtoks)) (push r out)))))))
            ;; param ## ...: the argument unexpanded
            ((and p next (%cx-is next :punct :hashhash))
             (if (arg p)
                 (let ((first t)) (dolist (a (arg p)) (let ((c (%copy-ctoken a))) (when first (setf (ctok-space c) (ctok-space tk)) (setq first nil)) (push c out))))
                 (push :placemarker out)))
            (p (let ((first t))
                 (dolist (a (%cx-expand-list cpp (arg p)))
                   (let ((c (%copy-ctoken a))) (when first (setf (ctok-space c) (ctok-space tk)) (setq first nil)) (push c out)))))
            (t (push (%copy-ctoken tk) out))))))
    (setf (cpp-expanded cpp) (+ (cpp-expanded cpp) (length out)))
    (when (> (cpp-expanded cpp) *c-max-expansion*)
      (%cx-error-at at "Macro expansion produces more than ~D tokens" *c-max-expansion*))
    (let ((result nil))
      (dolist (tk out result)
        (unless (eq tk :placemarker)
          (setf (ctok-hide tk) (union (ctok-hide tk) hs :test #'string=)
                (ctok-start tk) (ctok-start at) (ctok-end tk) (ctok-end at) (ctok-line tk) (ctok-line at)
                (ctok-col tk) (ctok-col at) (ctok-file tk) (ctok-file at) (ctok-bol tk) nil)
          (push tk result))))))

(defun %cx-try-expand (cpp tk rest)
  "If TK (an identifier) begins a macro invocation: the new token stream (the replacement, then what follows),
else NIL."
  (let ((m (and (eq (ctok-kind tk) :id) (gethash (ctok-text tk) (cpp-macros cpp)))))
    (when (and m (not (member (ctok-text tk) (ctok-hide tk) :test #'string=)))
      (cond
        ((cmacro-builtin m) (cons (funcall (cmacro-builtin m) tk) rest))
        ((null (cmacro-params m))
         (let ((r (%cx-subst cpp m nil (cons (cmacro-name m) (ctok-hide tk)) tk)))
           (when r (setf (ctok-space (car r)) (ctok-space tk)))
           (or (append r rest) (list :empty))))
        ((and rest (%cx-is (car rest) :punct :lparen))
         (multiple-value-bind (args rparen after) (%cx-collect-args m tk rest)
           (let ((r (%cx-subst cpp m args (cons (cmacro-name m) (intersection (ctok-hide tk) (ctok-hide rparen) :test #'string=)) tk)))
             (when r (setf (ctok-space (car r)) (ctok-space tk)))
             (or (append r after) (list :empty)))))
        (t nil)))))

(defun %cx-expand-list (cpp toks)
  "TOKS with every macro invocation expanded (no directives)."
  (let ((out nil) (stream toks))
    (loop
      (when (null stream) (return (nreverse out)))
      (let ((tk (pop stream)))
        (unless (eq tk :empty)
          (let ((new (%cx-try-expand cpp tk stream)))
            (if new (setq stream new) (push tk out))))))))

;;; #if expressions

(defun %cx-if-value (cpp toks at)
  "The value of the #if expression TOKS (true when non-zero)."
  ;; defined X and defined(X) first, then macro expansion, then remaining identifiers are 0
  (let ((pre nil))
    (loop
      (when (null toks) (return))
      (let ((tk (pop toks)))
        (if (and (eq (ctok-kind tk) :id) (string= (ctok-text tk) "defined"))
            (let* ((paren (%cx-is (car toks) :punct :lparen)) (nm (if paren (cadr toks) (car toks))))
              (unless (and nm (eq (ctok-kind nm) :id)) (%cx-error-at tk "\"defined\" needs a macro name"))
              (if paren
                  (progn (unless (%cx-is (caddr toks) :punct :rparen) (%cx-error-at nm "\")\" expected after defined(~A" (ctok-text nm)))
                         (setq toks (cdddr toks)))
                  (setq toks (cdr toks)))
              (push (%cx-synth tk :num (if (gethash (ctok-text nm) (cpp-macros cpp)) "1" "0")) pre))
            (push tk pre))))
    (let ((ts (mapcar (lambda (tk) (if (eq (ctok-kind tk) :id) (%cx-synth tk :num (if (string= (ctok-text tk) "true") "1" "0")) tk))
                      (%cx-expand-list cpp (nreverse pre)))))
      (when (null ts) (%cx-error-at at "#if with no expression"))
      (multiple-value-bind (v rest) (%cx-eval-cond ts)
        (when rest (%cx-error-at (car rest) "Unexpected ~A in #if" (ctok-text (car rest))))
        (/= v 0)))))

(defun %cx-eval-cond (ts)
  (multiple-value-bind (c rest) (%cx-eval-binary ts 0)
    (if (%cx-is (car rest) :punct :quest)
        (multiple-value-bind (a r2) (%cx-eval-cond (cdr rest))
          (unless (%cx-is (car r2) :punct :colon) (%cx-error-at (or (car r2) (car ts)) "\":\" expected in #if"))
          (multiple-value-bind (b r3) (%cx-eval-cond (cdr r2))
            (values (if (/= c 0) a b) r3)))
        (values c rest))))

(defparameter *cx-binary-precedence*
  '((:oror . 1) (:andand . 2) (:bar . 3) (:caret . 4) (:amp . 5) (:eq . 6) (:ne . 6) (:lt . 7) (:gt . 7) (:le . 7) (:ge . 7)
    (:shl . 8) (:shr . 8) (:plus . 9) (:minus . 9) (:star . 10) (:slash . 10) (:percent . 10)))

(defun %cx-eval-binary (ts min)
  (multiple-value-bind (l rest) (%cx-eval-unary ts)
    (loop
      (let* ((op (car rest)) (prec (and op (eq (ctok-kind op) :punct) (cdr (assoc (ctok-value op) *cx-binary-precedence*)))))
        (unless (and prec (> prec min)) (return (values l rest)))
        (multiple-value-bind (r r2) (%cx-eval-binary (cdr rest) prec)
          (setq rest r2
                l (flet ((b (x) (if x 1 0)))
                    (case (ctok-value op)
                      (:oror (b (or (/= l 0) (/= r 0)))) (:andand (b (and (/= l 0) (/= r 0))))
                      (:bar (logior l r)) (:caret (logxor l r)) (:amp (logand l r))
                      (:eq (b (= l r))) (:ne (b (/= l r))) (:lt (b (< l r))) (:gt (b (> l r))) (:le (b (<= l r))) (:ge (b (>= l r)))
                      (:shl (ash l r)) (:shr (ash l (- r))) (:plus (+ l r)) (:minus (- l r)) (:star (* l r))
                      (:slash (if (= r 0) (%cx-error-at op "Division by zero in #if") (truncate l r)))
                      (:percent (if (= r 0) (%cx-error-at op "Division by zero in #if") (rem l r)))))))))))

(defun %cx-eval-unary (ts)
  (let ((tk (car ts)))
    (unless tk (%cx-error "Incomplete #if expression" 0 nil nil nil))
    (cond
      ((%cx-is tk :punct :lparen)
       (multiple-value-bind (v rest) (%cx-eval-cond (cdr ts))
         (unless (%cx-is (car rest) :punct :rparen) (%cx-error-at (or (car rest) tk) "\")\" expected in #if"))
         (values v (cdr rest))))
      ((%cx-is tk :punct :minus) (multiple-value-bind (v r) (%cx-eval-unary (cdr ts)) (values (- v) r)))
      ((%cx-is tk :punct :plus) (%cx-eval-unary (cdr ts)))
      ((%cx-is tk :punct :not) (multiple-value-bind (v r) (%cx-eval-unary (cdr ts)) (values (if (= v 0) 1 0) r)))
      ((%cx-is tk :punct :tilde) (multiple-value-bind (v r) (%cx-eval-unary (cdr ts)) (values (lognot v) r)))
      ((eq (ctok-kind tk) :num)
       (multiple-value-bind (kind v) (%cx-parse-number tk)
         (unless (eq kind :int) (%cx-error-at tk "A floating constant cannot appear in #if"))
         (values v (cdr ts))))
      ((eq (ctok-kind tk) :char) (values (%cx-char-value tk) (cdr ts)))
      (t (%cx-error-at tk "Unexpected ~A in #if" (ctok-text tk))))))

;;; directives and the main loop

(defun %cx-include-text (cpp name system at)
  "(values text file directory) for #include NAME, searching the including file's directory (unless SYSTEM), the
include path and the standard headers."
  (let ((dirs (append (if system nil (list (or *cx-directory* (cpp-directory cpp) ""))) *c-include-path*)))
    (when (and system (gethash name *c-system-headers*))
      (return-from %cx-include-text (values (gethash name *c-system-headers*) (format nil "<~A>" name) "")))
    (dolist (d dirs)
      (let ((p (if (and (> (length name) 0) (char= (char name 0) #\/)) name (%string-concat (or d "") name))))
        (when (probe-file p) (return-from %cx-include-text (values (%read-file-string p) (namestring p) (directory-namestring p))))))
    (when (gethash name *c-system-headers*)
      (return-from %cx-include-text (values (gethash name *c-system-headers*) (format nil "<~A>" name) "")))
    (%cx-error-at at "#include: there is no file ~A" name)))


(defun %cx-directive (cpp hash line conds)
  "Run the directive whose tokens (after #) are LINE.  CONDS is the conditional stack (a cons cell holding it);
returns tokens to splice into the stream (for #include), or NIL."
  (let* ((name-tk (car line)) (name (and name-tk (ctok-text name-tk))) (args (cdr line))
         (active (every #'car (car conds))))
    (cond
      ((null name-tk) nil)                           ; the null directive
      ((member name '("if" "ifdef" "ifndef") :test #'string=)
       (let ((v (and active
                     (cond ((string= name "if") (%cx-if-value cpp args name-tk))
                           (t (unless (and args (eq (ctok-kind (car args)) :id)) (%cx-error-at name-tk "#~A needs a macro name" name))
                              (let ((d (and (gethash (ctok-text (car args)) (cpp-macros cpp)) t)))
                                (if (string= name "ifdef") d (not d))))))))
         (push (list v v nil hash) (car conds))
         nil))
      ((string= name "elif")
       (let ((top (car (car conds))))
         (unless top (%cx-error-at name-tk "#elif without #if"))
         (when (caddr top) (%cx-error-at name-tk "#elif after #else"))
         (let ((outer (every #'car (cdr (car conds)))))
           (if (or (cadr top) (not outer))
               (setf (car top) nil)
               (let ((v (%cx-if-value cpp args name-tk))) (setf (car top) v (cadr top) v))))
         nil))
      ((string= name "else")
       (let ((top (car (car conds))))
         (unless top (%cx-error-at name-tk "#else without #if"))
         (when (caddr top) (%cx-error-at name-tk "#else after #else"))
         (setf (car top) (not (cadr top)) (cadr top) t (caddr top) t)
         nil))
      ((string= name "endif")
       (unless (car conds) (%cx-error-at name-tk "#endif without #if"))
       (pop (car conds))
       nil)
      ((not active) nil)
      ((string= name "define") (%cx-define cpp args name-tk) nil)
      ((string= name "undef")
       (unless (and args (eq (ctok-kind (car args)) :id)) (%cx-error-at name-tk "#undef needs a macro name"))
       (remhash (ctok-text (car args)) (cpp-macros cpp))
       nil)
      ((string= name "include") (%cx-include cpp args name-tk hash))
      ((string= name "error")
       (%cx-error-at hash "#error ~A" (format nil "~{~A~^ ~}" (mapcar #'ctok-text args))))
      ((string= name "warning")
       (%cx-note cpp (make-condition 'c-syntax-error :message (format nil "#warning ~{~A~^ ~}" (mapcar #'ctok-text args))
                                                      :start (ctok-start hash) :end (ctok-end name-tk) :line (ctok-line hash)
                                                      :col (ctok-col hash) :file (ctok-file hash) :warning t))
       nil)
      ((string= name "pragma")
       (cond ((and args (string= (ctok-text (car args)) "once"))
              (push (ctok-file hash) (cpp-once cpp)) nil)
             (t (list (%make-ctoken :kind :pragma :value (mapcar #'ctok-text args) :text "#pragma" :start (ctok-start hash)
                                    :end (ctok-end (car (last line))) :line (ctok-line hash) :col (ctok-col hash) :file (ctok-file hash))))))
      ((member name '("line" "ident" "sccs" "assert" "unassert") :test #'string=) nil)
      ((eq (ctok-kind name-tk) :num) nil)            ; # 12 "file", as cpp output has
      (t (%cx-error-at name-tk "Unknown directive #~A" name)))))

(defun %cx-include (cpp args name-tk hash)
  (when (> (cpp-depth cpp) 30) (%cx-error-at name-tk "#include nested too deeply"))
  (let ((args (if (and args (member (ctok-kind (car args)) '(:str)) ) args
                  (if (and args (%cx-is (car args) :punct :lt)) args (%cx-expand-list cpp args)))))
    (multiple-value-bind (fname system)
        (cond ((and args (eq (ctok-kind (car args)) :str))
               (let ((tx (ctok-text (car args)))) (values (subseq tx 1 (- (length tx) 1)) nil)))
              ((and args (%cx-is (car args) :punct :lt))
               (let ((close (position-if (lambda (tk) (%cx-is tk :punct :gt)) args)))
                 (unless close (%cx-error-at name-tk "#include <...> is missing the \">\""))
                 (values (%join-strings (mapcar #'ctok-text (subseq args 1 close)) "") t)))
              (t (%cx-error-at name-tk "#include needs \"file\" or <file>")))
      (multiple-value-bind (text file dir) (%cx-include-text cpp fname system name-tk)
        (unless (member file (cpp-once cpp) :test #'equal)
          (let* ((at (or *cx-position* (cons (ctok-start hash) (ctok-end (car (last (cons name-tk args)))))))
                 (toks (%cx-raw-lex text file)))
            (dolist (tk toks) (setf (ctok-start tk) (car at) (ctok-end tk) (cdr at))
              (when (eq (ctok-kind tk) :eof) (setf (ctok-kind tk) :file-end)))
            (setf (ctok-value (car (last toks))) (list *cx-directory* *cx-position*))
            (setq *cx-position* at *cx-directory* dir)
            (setf (cpp-depth cpp) (+ (cpp-depth cpp) 1))
            toks))))))

(defun c-preprocess (source &key file (directory "") cpp)
  "Preprocess the C SOURCE: (values tokens errors cpp).  TOKENS is a list of preprocessing tokens ending with :EOF
(:PRAGMA tokens stand for #pragma lines); ERRORS a list of C-SYNTAX-ERROR conditions."
  (let* ((cpp (or cpp (%cx-make-cpp directory file))) (*cx-position* nil) (*cx-directory* directory) (out nil) (conds (list nil))
         (stream (handler-case (%cx-raw-lex source file)
                   (c-syntax-error (c) (return-from c-preprocess (values (list (%make-ctoken :kind :eof :start (length source) :end (length source) :line 1 :col 1 :file file :text "")) (list c) cpp))))))
    (loop
      (let ((tk (pop stream)))
        (cond
          ((null tk) (return))
          ((eq tk :empty) nil)
          ((eq (ctok-kind tk) :eof)
           (when (car conds) (%cx-note cpp (make-condition 'c-syntax-error :message "#if without #endif"
                                                            :start (ctok-start (cadddr (car (car conds)))) :end (ctok-end (cadddr (car (car conds))))
                                                            :line (ctok-line (cadddr (car (car conds)))) :col (ctok-col (cadddr (car (car conds)))) :file file)))
           (push tk out) (return))
          ((eq (ctok-kind tk) :file-end)
           ;; the end of an included file: back to the includer's place
           (setq *cx-directory* (car (ctok-value tk)) *cx-position* (cadr (ctok-value tk)))
           (setf (cpp-depth cpp) (- (cpp-depth cpp) 1)))
          ((and (ctok-bol tk) (%cx-is tk :punct :hash) (null (ctok-hide tk)))
           (let ((line nil))
             (loop (let ((n (car stream))) (when (or (null n) (eq n :empty) (member (ctok-kind n) '(:eof :file-end)) (ctok-bol n)) (return)) (push (pop stream) line)))
             (handler-case (let ((new (%cx-directive cpp tk (nreverse line) conds))) (when new (setq stream (append new stream))))
               (c-syntax-error (c) (%cx-note cpp c)))))
          ((not (every #'car (car conds))) nil)
          ((eq (ctok-kind tk) :id)
           (let ((new (handler-case (%cx-try-expand cpp tk stream)
                        (c-syntax-error (c) (%cx-note cpp c) nil))))
             (if new (setq stream new) (push tk out))))
          (t (push tk out)))))
    (values (nreverse out) (reverse (cpp-errors cpp)) cpp)))

;;; ---- tokens for the parser ------------------------------------------------------------------------------------

(defun c-tokenize (source &key file (directory ""))
  "The tokens of the C SOURCE after preprocessing, as a vector ending with an :EOF token, and the preprocessing
errors.  Kinds: :ID (value the name), :KW (a keyword), :INT (value (number . type)), :FLOAT (value (number . type)),
:CHAR (value the int), :STR (value a list of bytes), :PUNCT (a keyword), :PRAGMA (a list of strings), :EOF."
  (multiple-value-bind (toks errors) (c-preprocess source :file file :directory directory)
    (let ((out nil) (clos nil))
      (dolist (tk toks)
        (handler-case
            (case (ctok-kind tk)
              (:id (let ((kw (or (gethash (ctok-text tk) *c-keyword-table*)
                                 (and clos (cdr (assoc (ctok-text tk) *c-clos-keywords* :test #'string=))))))
                     (if kw (progn (setf (ctok-kind tk) :kw (ctok-value tk) kw)) (setf (ctok-value tk) (ctok-text tk)))
                     (push tk out)))
              (:num (multiple-value-bind (kind v type) (%cx-parse-number tk)
                      (setf (ctok-kind tk) kind (ctok-value tk) (cons v type))
                      (push tk out)))
              (:char (setf (ctok-value tk) (%cx-char-value tk)) (push tk out))
              (:str (setf (ctok-value tk) (%cx-string-bytes tk)) (push tk out))
              (:other (%cx-error-at tk "Unexpected character ~A" (ctok-text tk)))
              (:pragma (when (equal (car (ctok-value tk)) "clos") (setq clos t)) (push tk out))
              (t (push tk out)))
          (c-syntax-error (c) (push c errors))))
      (values (coerce (nreverse out) 'vector) errors))))
