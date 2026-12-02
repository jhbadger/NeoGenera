;;;; 00-obn-lexer.lisp -- the Oberon Tool Kit: tokens.
;;;;
;;;; The Oberon Tool Kit compiles Oberon-07 (Wirth's revised Oberon, 2007/2014) into Lisp, which the system compiler
;;;; then compiles to bytecode, in the manner of the Pascal Tool Kit.  This file turns source text into tokens.
;;;; Oberon is case-sensitive and its reserved words are upper-case only, so "end" is an identifier and "END" is not.
;;;; Every token keeps the byte offsets of its text so the editor can map errors and language units back to the buffer.
;;;; The syntax follows Wirth's "Programming in Oberon" (PIO) and the Oberon-07 Report:
;;;;   * integers are decimal or hexadecimal (digit {hexdigit} "H"), reals have a scale factor E or D,
;;;;   * strings are enclosed in " (PIO also allows '), a character constant is digit {hexdigit} "X",
;;;;   * comments (* ... *) nest, and "^" may be written as the arrow U+2191.
;;;; Template items of the editor (text between U+2282 and U+2283) are tokens of their own.

(in-package :cl)

(define-condition oberon-syntax-error (error)
  ((message :initarg :message :reader oberon-error-message)
   (start :initarg :start :initform nil :reader oberon-error-start)
   (end :initarg :end :initform nil :reader oberon-error-end)
   (line :initarg :line :initform nil :reader oberon-error-line)
   (col :initarg :col :initform nil :reader oberon-error-col)
   (file :initarg :file :initform nil :reader oberon-error-file))
  (:report (lambda (c s)
             (if (oberon-error-line c)
                 (format s "~@[~A: ~]line ~D, column ~D: ~A" (oberon-error-file c) (oberon-error-line c) (oberon-error-col c)
                         (oberon-error-message c))
                 (write-string (oberon-error-message c) s)))))

(defstruct (otoken (:conc-name otk-) (:constructor %make-otoken) (:copier nil))
  kind value text start end line col file)

(defparameter *oberon-reserved*
  '("ARRAY" "BEGIN" "BY" "CASE" "CONST" "DEFINITION" "DIV" "DO" "ELSE" "ELSIF" "END" "FALSE" "FOR" "IF" "IMPORT" "IN" "IS"
    "MOD" "MODULE" "NIL" "OF" "OR" "POINTER" "PROCEDURE" "RECORD" "REPEAT" "RETURN" "THEN" "TO" "TRUE" "TYPE" "UNTIL"
    "VAR" "WHILE")
  "The reserved words of Oberon-07, with DEFINITION of PIO's interface notation.  They are upper case only.")

(defvar *oberon-reserved-table*
  (let ((h (make-hash-table :test 'equal))) (dolist (w *oberon-reserved* h) (setf (gethash w h) (intern w "KEYWORD")))))

(defun oberon-reserved-word-p (name)
  "True when NAME (exactly as written: reserved words are upper case) is a reserved word of Oberon."
  (and (gethash name *oberon-reserved-table*) t))

(defun %obn-letter-p (c) (or (and (char>= c #\a) (char<= c #\z)) (and (char>= c #\A) (char<= c #\Z))))
(defun %obn-digit-p (c) (and (char>= c #\0) (char<= c #\9)))
(defun %obn-hexdigit-p (c) (or (%obn-digit-p c) (and (char>= c #\A) (char<= c #\F))))
(defun %obn-ident-char-p (c) (or (%obn-letter-p c) (%obn-digit-p c)))

(defun %obn-lex-error (msg start line col file)
  (error 'oberon-syntax-error :message msg :start start :end (+ start 1) :line line :col col :file file))

(defparameter +obn-maxint+ 2147483647 "The largest INTEGER.")
(defparameter +obn-minint+ -2147483648 "The smallest INTEGER.")

(defun %obn-parse-real (text)
  "The double float written as TEXT (digits, point, fraction, optional scale factor E or D)."
  (let* ((e (position-if (lambda (c) (or (char= c #\E) (char= c #\D))) text))
         (mant (subseq text 0 (or e (length text))))
         (ex (if e (parse-integer text :start (+ e 1)) 0))
         (dot (%string-position-char mant #\. 0))
         (digits (if dot (%string-concat (subseq mant 0 dot) (subseq mant (+ dot 1))) mant))
         (scale (if dot (- (length mant) dot 1) 0)))
    (float (* (parse-integer digits) (expt 10 (- ex scale))) 1d0)))

(defun oberon-tokenize (source &key file)
  "The tokens of the Oberon SOURCE string, as a list ending with an :EOF token.  Token kinds: :ID (value the name),
:KW (value a keyword), :INT, :REAL, :CHAR (value the character code), :STR (value the string), :SYM (value one of
:ASSIGN :COLON :SEMI :COMMA :DOT :DOTDOT :LPAREN :RPAREN :LBRACK :RBRACK :LBRACE :RBRACE :CARET :BAR :PLUS :MINUS :STAR
:SLASH :AMP :TILDE :EQ :NE :LT :LE :GT :GE) and :TEMPLATE.  Signals OBERON-SYNTAX-ERROR for an unterminated comment or
string or a character that is not Oberon."
  (let ((i 0) (n (length source)) (line 1) (line-start 0) (toks nil))
    (labels ((peek (k) (if (< (+ i k) n) (char source (+ i k)) nil))
             (emit (kind value start)
               (push (%make-otoken :kind kind :value value :text (subseq source start i) :start start :end i
                                   :line line :col (+ 1 (- start line-start)) :file file)
                     toks))
             (newline-at (k) (setq line (+ line 1) line-start (+ k 1)))
             (skip-comment (start)
               ;; i is after the opening (*; comments nest
               (let ((depth 1) (l0 line) (c0 (+ 1 (- start line-start))))
                 (loop
                   (when (>= i n) (%obn-lex-error "Unterminated comment" start l0 c0 file))
                   (let ((c (char source i)))
                     (cond ((char= c #\Newline) (newline-at i) (setq i (+ i 1)))
                           ((and (char= c #\() (eql (peek 1) #\*)) (setq depth (+ depth 1) i (+ i 2)))
                           ((and (char= c #\*) (eql (peek 1) #\))) (setq depth (- depth 1) i (+ i 2))
                            (when (= depth 0) (return)))
                           (t (setq i (+ i 1))))))))
             (sym (value len start) (setq i (+ i len)) (emit :sym value start)))
      (loop
        (when (>= i n) (return))
        (let ((c (char source i)) (start i))
          (cond
            ((char= c #\Newline) (newline-at i) (setq i (+ i 1)))
            ((member c '(#\Space #\Tab #\Return #\Page)) (setq i (+ i 1)))
            ((and (char= c #\() (eql (peek 1) #\*)) (setq i (+ i 2)) (skip-comment start))
            ;; template item
            ((and (char= c (char +template-open-string+ 0)) (<= (+ i +template-mark-length+) n)
                  (string= (subseq source i (+ i +template-mark-length+)) +template-open-string+))
             (let ((e (search +template-close-string+ source :start2 (+ i +template-mark-length+))))
               (setq i (if e (+ e +template-mark-length+) n))
               (emit :template (subseq source start i) start)))
            ((%obn-letter-p c)
             (loop (when (or (>= i n) (not (%obn-ident-char-p (char source i)))) (return)) (setq i (+ i 1)))
             (let ((name (subseq source start i)))
               (let ((kw (gethash name *oberon-reserved-table*))) (if kw (emit :kw kw start) (emit :id name start)))))
            ((%obn-digit-p c)
             ;; the run of digits and A-F decides between decimal, hexadecimal (...H), and character (...X)
             (let ((j i))
               (loop (when (or (>= j n) (not (%obn-hexdigit-p (char source j)))) (return)) (setq j (+ j 1)))
               (let ((term (and (< j n) (char source j))))
                 (cond
                   ((and (eql term #\H) (not (and (< (+ j 1) n) (%obn-ident-char-p (char source (+ j 1))))))
                    (let ((v (parse-integer source :start i :end j :radix 16)))
                      (setq i (+ j 1))
                      (when (> v #xFFFFFFFF) (%obn-lex-error "Hexadecimal constant too large" start line (+ 1 (- start line-start)) file))
                      (emit :int (if (> v +obn-maxint+) (- v #x100000000) v) start)))
                   ((and (eql term #\X) (not (and (< (+ j 1) n) (%obn-ident-char-p (char source (+ j 1))))))
                    (let ((v (parse-integer source :start i :end j :radix 16)))
                      (setq i (+ j 1))
                      (when (> v 255) (%obn-lex-error "Character constant too large" start line (+ 1 (- start line-start)) file))
                      (emit :char v start)))
                   (t
                    ;; decimal digits, then possibly a fraction and a scale factor
                    (loop (when (or (>= i n) (not (%obn-digit-p (char source i)))) (return)) (setq i (+ i 1)))
                    (let ((realp nil))
                      (when (and (< i n) (char= (char source i) #\.) (not (eql (peek 1) #\.)))
                        (setq realp t i (+ i 1))
                        (loop (when (or (>= i n) (not (%obn-digit-p (char source i)))) (return)) (setq i (+ i 1))))
                      (when (and realp (< i n) (or (char= (char source i) #\E) (char= (char source i) #\D))
                                 (let ((k (+ i 1)))
                                   (when (and (< k n) (member (char source k) '(#\+ #\-))) (setq k (+ k 1)))
                                   (and (< k n) (%obn-digit-p (char source k)))))
                        (setq i (+ i 1))
                        (when (member (char source i) '(#\+ #\-)) (setq i (+ i 1)))
                        (loop (when (or (>= i n) (not (%obn-digit-p (char source i)))) (return)) (setq i (+ i 1))))
                      (let ((text (subseq source start i)))
                        (if realp
                            (emit :real (%obn-parse-real text) start)
                            (let ((v (parse-integer text)))
                              (when (> v +obn-maxint+) (%obn-lex-error "Integer constant too large" start line (+ 1 (- start line-start)) file))
                              (emit :int v start))))))))))
            ((or (char= c #\") (char= c #\'))
             (let ((out (make-string-output-stream)) (l0 line) (c0 (+ 1 (- start line-start))))
               (setq i (+ i 1))
               (loop
                 (when (or (>= i n) (char= (char source i) #\Newline)) (%obn-lex-error "Unterminated string" start l0 c0 file))
                 (let ((ch (char source i)))
                   (cond ((char= ch c) (setq i (+ i 1)) (return))
                         (t (write-char ch out) (setq i (+ i 1))))))
               (emit :str (get-output-stream-string out) start)))
            (t
             (let ((c1 (peek 1)))
               (case c
                 (#\: (if (eql c1 #\=) (sym :assign 2 start) (sym :colon 1 start)))
                 (#\. (if (eql c1 #\.) (sym :dotdot 2 start) (sym :dot 1 start)))
                 (#\; (sym :semi 1 start))
                 (#\, (sym :comma 1 start))
                 (#\( (sym :lparen 1 start))
                 (#\) (sym :rparen 1 start))
                 (#\[ (sym :lbrack 1 start))
                 (#\] (sym :rbrack 1 start))
                 (#\{ (sym :lbrace 1 start))
                 (#\} (sym :rbrace 1 start))
                 (#\^ (sym :caret 1 start))
                 (#\| (sym :bar 1 start))
                 (#\+ (sym :plus 1 start))
                 (#\- (sym :minus 1 start))
                 (#\* (sym :star 1 start))
                 (#\/ (sym :slash 1 start))
                 (#\& (sym :amp 1 start))
                 (#\~ (sym :tilde 1 start))
                 (#\= (sym :eq 1 start))
                 (#\# (sym :ne 1 start))
                 (#\< (if (eql c1 #\=) (sym :le 2 start) (sym :lt 1 start)))
                 (#\> (if (eql c1 #\=) (sym :ge 2 start) (sym :gt 1 start)))
                 (t (if (and (>= (char-code c) 128) (<= (+ i 3) n) (string= (subseq source i (+ i 3)) "↑"))
                        (sym :caret 3 start)
                        (%obn-lex-error (format nil "Unexpected character ~S" c) start line (+ 1 (- start line-start)) file))))))))))
    (push (%make-otoken :kind :eof :value nil :text "" :start n :end n :line line :col (+ 1 (- n line-start)) :file file) toks)
    (nreverse toks)))
