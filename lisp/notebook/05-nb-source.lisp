;;;; 05-nb-source.lisp -- notebooks: splitting the text of a C or Pascal cell into definitions and statements.
;;;;
;;;; Lisp cells need no help: they are a sequence of forms.  C and Pascal have no top level, so a cell such as
;;;;     int addtwo(int x) { return x + 2; }
;;;;     addtwo(5);
;;;; has to be taken apart: the definitions are compiled into the world, the statements are run one by one, and the value of the
;;;; last expression is shown.  These functions only look at text (they know about strings, comments and nesting, not about
;;;; types); the notebook window decides what to do with the pieces.

(in-package :cl)

;;; ---- C ------------------------------------------------------------------------------------------------------------

(defparameter *nb-c-declaration-words*
  '("int" "char" "short" "long" "unsigned" "signed" "float" "double" "void" "struct" "union" "enum" "typedef" "static" "extern"
    "const" "volatile" "register" "auto" "inline" "_Bool")
  "Words that begin a C declaration.")

(defparameter *nb-c-statement-words* '("if" "for" "while" "do" "switch" "return" "goto" "break" "continue" "else" "case" "default")
  "Words that begin a C statement.")

(defun %nb-ident-start-p (c) (or (alpha-char-p c) (char= c #\_)))
(defun %nb-ident-char-p (c) (or (alpha-char-p c) (digit-char-p c) (char= c #\_)))
(defun %nb-space-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun %nb-c-skip-comment (s i n)
  "If a comment starts at I in S, the index after it; else NIL."
  (when (and (< (+ i 1) n) (char= (char s i) #\/))
    (cond ((char= (char s (+ i 1)) #\/) (or (position #\Newline s :start i) n))
          ((char= (char s (+ i 1)) #\*) (let ((e (search "*/" s :start2 (+ i 2)))) (if e (+ e 2) n))))))

(defun %nb-c-skip-ws (s i n)
  "The index of the first character at or after I that is neither white space nor part of a comment."
  (loop (cond ((>= i n) (return n))
              ((%nb-space-p (char s i)) (setq i (+ i 1)))
              (t (let ((e (%nb-c-skip-comment s i n))) (if e (setq i e) (return i)))))))

(defun %nb-c-skip-quoted (s i n)
  "The index after the string or character constant that starts at I."
  (let ((q (char s i)))
    (setq i (+ i 1))
    (loop (cond ((>= i n) (return n))
                ((char= (char s i) #\\) (setq i (+ i 2)))
                ((char= (char s i) q) (return (+ i 1)))
                (t (setq i (+ i 1)))))))

(defun %nb-c-words (chunk count)
  "The first COUNT tokens of the C text CHUNK (comments skipped): identifiers and numbers as strings, other characters singly."
  (let ((n (length chunk)) (i 0) (acc nil))
    (loop (when (= (length acc) count) (return))
          (setq i (%nb-c-skip-ws chunk i n))
          (when (>= i n) (return))
          (let ((c (char chunk i)))
            (if (%nb-ident-char-p c)
                (let ((e i)) (loop (if (and (< e n) (%nb-ident-char-p (char chunk e))) (setq e (+ e 1)) (return)))
                  (setq acc (append acc (list (subseq chunk i e))) i e))
                (setq acc (append acc (list (string c))) i (+ i 1)))))
    acc))

(defun %nb-c-classify (chunk)
  "Is the C text CHUNK a :DECL (a declaration or definition, to be compiled) or a :STMT (to be run)?"
  (let* ((w (%nb-c-words chunk 3)) (w1 (or (first w) "")) (w2 (second w)) (w3 (third w)))
    (cond ((= (length w1) 0) :stmt)
          ((char= (char w1 0) #\#) :decl)
          ((member w1 *nb-c-declaration-words* :test #'string=) :decl)
          ((or (member w1 *nb-c-statement-words* :test #'string=) (string= w1 "{")) :stmt)
          ((not (%nb-ident-start-p (char w1 0))) :stmt)
          ;; NAME NAME ... or NAME * NAME ...: a declaration using a typedef name
          ((and w2 (%nb-ident-start-p (char w2 0))) :decl)
          ((and w2 (string= w2 "*") w3 (%nb-ident-start-p (char w3 0))) :decl)
          (t :stmt))))

(defun %nb-c-else-follows-p (s i n)
  (let ((j (%nb-c-skip-ws s i n)))
    (and (<= (+ j 4) n) (string= (subseq s j (+ j 4)) "else") (or (= (+ j 4) n) (not (%nb-ident-char-p (char s (+ j 4))))))))

(defun %nb-c-chunks (text)
  "TEXT, the source of a C cell, split into top-level pieces: a list of (:DECL . text) and (:STMT . text) in order."
  (let ((s text) (n (length text)) (i 0) (chunks nil))
    (loop
      (setq i (%nb-c-skip-ws s i n))
      (when (>= i n) (return))
      (if (char= (char s i) #\#)
          (let ((e i))                                     ; a preprocessor line, with backslash continuations
            (loop (let ((nl (position #\Newline s :start e)))
                    (cond ((null nl) (setq e n) (return))
                          ((and (> nl 0) (char= (char s (- nl 1)) #\\)) (setq e (+ nl 1)))
                          (t (setq e nl) (return)))))
            (setq chunks (cons (cons :decl (string-trim '(#\Space #\Tab #\Return) (subseq s i e))) chunks) i e))
          (let ((start i) (brace 0) (paren 0) (first-brace nil) (end nil))
            (loop
              (when (>= i n) (setq end n) (return))
              (let ((c (char s i)) (cm (%nb-c-skip-comment s i n)))
                (cond (cm (setq i cm))
                      ((or (char= c #\") (char= c #\')) (setq i (%nb-c-skip-quoted s i n)))
                      ((member c '(#\( #\[)) (setq paren (+ paren 1) i (+ i 1)))
                      ((member c '(#\) #\])) (setq paren (max 0 (- paren 1)) i (+ i 1)))
                      ((char= c #\{) (when (and (= brace 0) (= paren 0) (null first-brace)) (setq first-brace i))
                       (setq brace (+ brace 1) i (+ i 1)))
                      ((char= c #\})
                       (setq brace (max 0 (- brace 1)) i (+ i 1))
                       (when (and (= brace 0) (= paren 0))
                         (let* ((head (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s start (or first-brace i))))
                                (w1 (or (car (%nb-c-words head 1)) "")))
                           (when (and (not (string= w1 "do")) (not (%nb-c-else-follows-p s i n))
                                      (or (= (or first-brace start) start)
                                          (and (> (length head) 0) (char= (char head (- (length head) 1)) #\)))))
                             (setq end i) (return)))))
                      ((and (char= c #\;) (= brace 0) (= paren 0)) (setq i (+ i 1) end i) (return))
                      (t (setq i (+ i 1))))))
            (let ((chunk (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s start end))))
              (when (> (length chunk) 0)
                (setq chunks (cons (cons (%nb-c-classify chunk) chunk) chunks)))))))
    (nreverse chunks)))

;;; ---- Pascal ---------------------------------------------------------------------------------------------------------

(defun %nb-pas-tokens (s)
  "The tokens of Pascal text S: a vector of (kind text start end), kind :WORD (text in lower case), :NUM, :STR or :SYM.
Comments ({ }, (* *) and //) are skipped."
  (let ((n (length s)) (i 0) (acc nil))
    (loop
      (when (>= i n) (return))
      (let ((c (char s i)))
        (cond ((%nb-space-p c) (setq i (+ i 1)))
              ((char= c #\{) (setq i (+ 1 (or (position #\} s :start i) (- n 1)))))
              ((and (char= c #\() (< (+ i 1) n) (char= (char s (+ i 1)) #\*))
               (let ((e (search "*)" s :start2 (+ i 2)))) (setq i (if e (+ e 2) n))))
              ((and (char= c #\/) (< (+ i 1) n) (char= (char s (+ i 1)) #\/)) (setq i (or (position #\Newline s :start i) n)))
              ((char= c #\')
               (let ((e (+ i 1)))
                 (loop (cond ((>= e n) (return))
                             ((char= (char s e) #\')
                              (if (and (< (+ e 1) n) (char= (char s (+ e 1)) #\')) (setq e (+ e 2)) (progn (setq e (+ e 1)) (return))))
                             (t (setq e (+ e 1)))))
                 (setq acc (cons (list :str (subseq s i e) i e) acc) i e)))
              ((%nb-ident-start-p c)
               (let ((e i)) (loop (if (and (< e n) (%nb-ident-char-p (char s e))) (setq e (+ e 1)) (return)))
                 (setq acc (cons (list :word (string-downcase (subseq s i e)) i e) acc) i e)))
              ((digit-char-p c)
               (let ((e i)) (loop (if (and (< e n) (digit-char-p (char s e))) (setq e (+ e 1)) (return)))
                 (when (and (< (+ e 1) n) (char= (char s e) #\.) (digit-char-p (char s (+ e 1))))
                   (setq e (+ e 1))
                   (loop (if (and (< e n) (digit-char-p (char s e))) (setq e (+ e 1)) (return))))
                 (setq acc (cons (list :num (subseq s i e) i e) acc) i e)))
              ((and (< (+ i 1) n) (member (subseq s i (+ i 2)) '(":=" ".." "<=" ">=" "<>") :test #'string=))
               (setq acc (cons (list :sym (subseq s i (+ i 2)) i (+ i 2)) acc) i (+ i 2)))
              (t (setq acc (cons (list :sym (string c) i (+ i 1)) acc) i (+ i 1))))))
    (coerce (nreverse acc) 'vector)))

(defun %nb-tok-word-p (tv i &rest words)
  (and (>= i 0) (< i (length tv)) (eq (first (aref tv i)) :word) (member (second (aref tv i)) words :test #'string=) t))
(defun %nb-tok-sym-p (tv i sym)
  (and (>= i 0) (< i (length tv)) (eq (first (aref tv i)) :sym) (string= (second (aref tv i)) sym)))

(defparameter *nb-pas-section-words* '("const" "type" "var" "label" "uses" "threadvar" "resourcestring"))
(defparameter *nb-pas-routine-words* '("procedure" "function" "constructor" "destructor"))
(defparameter *nb-pas-statement-words* '("if" "for" "while" "repeat" "case" "with" "goto" "begin" "exit" "inc" "dec" "halt" "break" "continue"))

(defun %nb-pas-routine-end (tv i)
  "The index after the procedure or function that starts at token I (its header, local declarations and body)."
  (let ((n (length tv)) (j (+ i 1)) (paren 0) (stack nil) (rdepth 1))
    (loop
      (when (>= j n) (return n))
      (let* ((tk (aref tv j)) (kind (first tk)) (text (second tk)))
        (cond ((and (eq kind :sym) (string= text "(")) (setq paren (+ paren 1)))
              ((and (eq kind :sym) (string= text ")")) (setq paren (max 0 (- paren 1))))
              ((/= paren 0) nil)
              ((not (eq kind :word)) nil)
              ((and (null stack) (member text *nb-pas-routine-words* :test #'string=)
                    (not (%nb-tok-sym-p tv (- j 1) "=")) (not (%nb-tok-sym-p tv (- j 1) ":")))
               (setq rdepth (+ rdepth 1)))
              ((and (null stack) (member text '("forward" "external") :test #'string=) (%nb-tok-sym-p tv (- j 1) ";"))
               (setq rdepth (- rdepth 1))
               (when (= rdepth 0) (return (if (%nb-tok-sym-p tv (+ j 1) ";") (+ j 2) (+ j 1)))))
              ((member text '("begin" "asm") :test #'string=) (setq stack (cons :begin stack)))
              ((string= text "record") (setq stack (cons :record stack)))
              ((string= text "case") (unless (eq (car stack) :record) (setq stack (cons :case stack))))
              ((string= text "end")
               (setq stack (cdr stack))
               (when (null stack)
                 (setq rdepth (- rdepth 1))
                 (when (= rdepth 0) (return (if (%nb-tok-sym-p tv (+ j 1) ";") (+ j 2) (+ j 1))))))))
      (setq j (+ j 1)))))

(defun %nb-pas-section-end (tv i)
  "The index of the first token after the const/type/var/uses section that starts at token I: where a new section, a routine,
the main block or a statement begins."
  (let ((n (length tv)) (j (+ i 1)) (depth 0) (paren 0) (item-start t))
    (loop
      (when (>= j n) (return n))
      (let* ((tk (aref tv j)) (kind (first tk)) (text (second tk)))
        (when (and item-start (= depth 0) (= paren 0))
          (when (and (eq kind :word)
                     (or (member text *nb-pas-section-words* :test #'string=) (member text *nb-pas-routine-words* :test #'string=)
                         (member text *nb-pas-statement-words* :test #'string=)
                         (and (< (+ j 1) n)
                              (let ((nx (aref tv (+ j 1))))
                                (and (eq (first nx) :sym) (member (second nx) '(":=" "(" "." "[" "^") :test #'string=))))))
            (return j))
          (setq item-start nil))
        (cond ((and (eq kind :sym) (string= text "(")) (setq paren (+ paren 1)))
              ((and (eq kind :sym) (string= text ")")) (setq paren (max 0 (- paren 1))))
              ((and (eq kind :word) (string= text "record")) (setq depth (+ depth 1)))
              ((and (eq kind :word) (string= text "end")) (setq depth (max 0 (- depth 1))))
              ((and (eq kind :sym) (string= text ";") (= depth 0) (= paren 0)) (setq item-start t))))
      (setq j (+ j 1)))))

(defun %nb-pas-split (text)
  "Take the Pascal cell TEXT apart: (values kind declarations rest).  KIND is :PROGRAM (a whole program or unit: DECLARATIONS is
the text and REST empty), :BLOCK (declarations, then the main block `begin ... end.' as REST), :STMTS (declarations, then bare
statements as REST) or :NONE (declarations only)."
  (let* ((tv (%nb-pas-tokens text)) (n (length tv)) (i 0))
    (when (%nb-tok-word-p tv 0 "program" "unit" "library") (return-from %nb-pas-split (values :program text "")))
    (loop
      (cond ((>= i n) (return (values :none text "")))
            ((%nb-tok-word-p tv i "const" "type" "var" "label" "uses" "threadvar" "resourcestring") (setq i (%nb-pas-section-end tv i)))
            ((%nb-tok-word-p tv i "procedure" "function" "constructor" "destructor") (setq i (%nb-pas-routine-end tv i)))
            (t (let ((at (third (aref tv i))))
                 (return (values (if (%nb-tok-word-p tv i "begin") :block :stmts)
                                 (subseq text 0 at) (subseq text at)))))))))

(defun %nb-pas-split-last (statements)
  "Split the Pascal STATEMENTS into (values all-but-last last): the text before the last top-level statement, and that statement."
  (let* ((tv (%nb-pas-tokens statements)) (n (length tv)) (stack nil) (paren 0) (last-semi nil))
    (loop while (and (> n 0) (%nb-tok-sym-p tv (- n 1) ";")) do (setq n (- n 1)))
    (dotimes (j n)
      (let* ((tk (aref tv j)) (kind (first tk)) (text (second tk)))
        (cond ((and (eq kind :sym) (string= text "(")) (setq paren (+ paren 1)))
              ((and (eq kind :sym) (string= text ")")) (setq paren (max 0 (- paren 1))))
              ((/= paren 0) nil)
              ((and (eq kind :word) (member text '("begin" "record" "repeat" "asm") :test #'string=)) (setq stack (cons text stack)))
              ((and (eq kind :word) (string= text "case") (not (equal (car stack) "record"))) (setq stack (cons text stack)))
              ((and (eq kind :word) (member text '("end" "until") :test #'string=)) (setq stack (cdr stack)))
              ((and (eq kind :sym) (string= text ";") (null stack)) (setq last-semi j)))))
    (if (= n 0)
        (values "" "")
        (let ((cut (if last-semi (fourth (aref tv last-semi)) 0)) (stop (fourth (aref tv (- n 1)))))
          (values (subseq statements 0 cut) (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq statements cut stop)))))))

(defun %nb-pas-routine-names (declarations)
  "The names of the procedures and functions declared in the Pascal text DECLARATIONS, in order."
  (let* ((tv (%nb-pas-tokens declarations)) (n (length tv)) (acc nil))
    (dotimes (j n)
      (when (and (%nb-tok-word-p tv j "procedure" "function" "constructor" "destructor") (< (+ j 1) n) (eq (first (aref tv (+ j 1))) :word)
                 (not (%nb-tok-sym-p tv (- j 1) "=")) (not (%nb-tok-sym-p tv (- j 1) ":")))
        (let ((name (second (aref tv (+ j 1))))) (unless (member name acc :test #'string=) (setq acc (cons name acc))))))
    (nreverse acc)))

;;; ---- FORTRAN --------------------------------------------------------------------------------------------------------
;;; The FORTRAN Tool Kit compiles fixed format: a statement starts in column 7, a label stands in columns 1-5, a character in
;;; column 6 continues the line before.  In a notebook cell you may also write the statements from the left margin; they are
;;; moved into place.

(defparameter *nb-f77-keywords*
  '("PRINT" "WRITE" "READ" "CALL" "IF" "ELSE" "ELSEIF" "ENDIF" "DO" "ENDDO" "CONTINUE" "GO" "GOTO" "STOP" "PAUSE" "RETURN" "END"
    "INTEGER" "REAL" "DOUBLE" "LOGICAL" "CHARACTER" "COMPLEX" "DIMENSION" "COMMON" "EQUIVALENCE" "DATA" "PARAMETER" "IMPLICIT"
    "EXTERNAL" "INTRINSIC" "SAVE" "FORMAT" "OPEN" "CLOSE" "REWIND" "BACKSPACE" "ENDFILE" "INQUIRE" "ASSIGN" "PROGRAM" "SUBROUTINE"
    "FUNCTION" "BLOCK" "ENTRY" "INCLUDE")
  "The words that begin a FORTRAN statement that is not an expression.")

(defun %nb-f77-comment-line-p (line)
  "True for a FORTRAN comment line: * or ! in column 1, or C followed by a space (or nothing)."
  (and (> (length line) 0)
       (let ((c (char line 0)))
         (or (member c '(#\* #\!))
             (and (member c '(#\C #\c)) (or (= (length line) 1) (member (char line 1) '(#\Space #\Tab))))))))

(defun %nb-f77-blank-p (line) (= (length (string-trim '(#\Space #\Tab #\Return) line)) 0))

(defun %nb-f77-normalize-line (line)
  "LINE put into fixed format: statements start in column 7, labels are right-justified in columns 1-5."
  (cond ((%nb-f77-blank-p line) "")
        ((%nb-f77-comment-line-p line) line)
        (t (let* ((l (if (char= (char line 0) #\Tab) (%string-concat "      " (subseq line 1)) line))
                  (n (or (position-if-not (lambda (c) (char= c #\Space)) l) (length l))))
             (cond ((>= n 6) l)
                   ((and (= n 5) (< n (length l)) (char/= (char l n) #\0)) l)      ; a continuation line
                   (t (let* ((s (string-trim '(#\Space #\Tab #\Return) l)) (d (position-if-not #'digit-char-p s)))
                        (if (and d (> d 0) (<= d 5) (< d (length s)) (char= (char s d) #\Space))      ; a statement label
                            (%string-concat (make-string (- 5 d) :initial-element #\Space) (subseq s 0 d) " "
                                            (string-left-trim '(#\Space #\Tab) (subseq s d)))
                            (%string-concat "      " s)))))))))

(defun %nb-f77-field (line)
  "The statement field (columns 7 on) of the fixed-format LINE, trimmed."
  (string-trim '(#\Space #\Tab #\Return) (if (> (length line) 6) (subseq line 6) "")))

(defun %nb-f77-continuation-p (line)
  (and (>= (length line) 6) (not (%nb-f77-comment-line-p line))
       (every (lambda (c) (char= c #\Space)) (subseq line 0 5)) (char/= (char line 5) #\Space) (char/= (char line 5) #\0)))

(defun %nb-f77-end-line-p (line)
  (and (not (%nb-f77-comment-line-p line)) (string-equal (%nb-f77-field line) "END")))

(defun %nb-f77-drop-blank-ends (lines)
  "LINES without the blank and comment lines at the end."
  (let ((r (reverse lines)))
    (loop (if (and r (or (%nb-f77-blank-p (car r)) (%nb-f77-comment-line-p (car r)))) (setq r (cdr r)) (return)))
    (reverse r)))

(defun %nb-f77-split (text)
  "Take the FORTRAN cell TEXT apart: (values units statements), both fixed-format text.  UNITS holds the program units that
are complete (each ends with an END line); STATEMENTS what follows the last one, to be run as the body of a program."
  (let ((units nil) (cur nil))
    (dolist (line (mapcar #'%nb-f77-normalize-line (split-lines text)))
      (setq cur (cons line cur))
      (when (%nb-f77-end-line-p line) (setq units (append units (reverse cur)) cur nil)))
    (let ((bare (%nb-f77-drop-blank-ends (reverse cur))))
      (loop (if (and bare (%nb-f77-blank-p (car bare))) (setq bare (cdr bare)) (return)))
      (values (join-lines units)
              (if (every (lambda (l) (or (%nb-f77-blank-p l) (%nb-f77-comment-line-p l))) bare) "" (join-lines bare))))))

(defun %nb-f77-split-last (text)
  "Split the FORTRAN statements TEXT into (values all-but-last last-statement-lines): the last logical statement with its
continuation lines is a list of lines."
  (let* ((lines (%nb-f77-drop-blank-ends (split-lines text))) (idx (- (length lines) 1)))
    (loop (if (and (> idx 0) (%nb-f77-continuation-p (nth idx lines))) (setq idx (- idx 1)) (return)))
    (values (if (> idx 0) (join-lines (subseq lines 0 idx)) "") (if lines (nthcdr (max 0 idx) lines) nil))))

(defun %nb-f77-expression (last-lines)
  "If the last statement (a list of lines) looks like an expression whose value can be printed, its text; otherwise NIL."
  (let* ((s (string-trim '(#\Space #\Tab)
                         (apply #'%string-concat (cons (%nb-f77-field (car last-lines))
                                                       (mapcar (lambda (l) (if (> (length l) 6) (subseq l 6) "")) (cdr last-lines))))))
         (n (length s)) (e (or (position-if-not #'alpha-char-p s) n)) (depth 0) (in-str nil))
    (when (or (= n 0) (member (string-upcase (subseq s 0 e)) *nb-f77-keywords* :test #'string=)) (return-from %nb-f77-expression nil))
    (dotimes (i n)
      (let ((c (char s i)))
        (cond ((char= c #\') (setq in-str (not in-str)))
              (in-str nil)
              ((char= c #\() (setq depth (+ depth 1)))
              ((char= c #\)) (setq depth (- depth 1)))
              ((and (char= c #\=) (= depth 0)) (return-from %nb-f77-expression nil)))))
    s))

;;; ---- Oberon -----------------------------------------------------------------------------------------------------------

(defun %nb-obn-tokens (s)
  "The tokens of Oberon text S: a vector of (kind text start end), kind :WORD (as written: keywords are upper case), :NUM, :STR
or :SYM.  Comments (* *), which nest, are skipped."
  (let ((n (length s)) (i 0) (acc nil))
    (loop
      (when (>= i n) (return))
      (let ((c (char s i)))
        (cond ((%nb-space-p c) (setq i (+ i 1)))
              ((and (char= c #\() (< (+ i 1) n) (char= (char s (+ i 1)) #\*))
               (let ((depth 1) (j (+ i 2)))
                 (loop (cond ((>= j n) (return))
                             ((and (< (+ j 1) n) (char= (char s j) #\() (char= (char s (+ j 1)) #\*)) (setq depth (+ depth 1) j (+ j 2)))
                             ((and (< (+ j 1) n) (char= (char s j) #\*) (char= (char s (+ j 1)) #\)))
                              (setq depth (- depth 1) j (+ j 2)) (when (= depth 0) (return)))
                             (t (setq j (+ j 1)))))
                 (setq i j)))
              ((char= c #\")
               (let ((e (or (position #\" s :start (+ i 1)) (- n 1))))
                 (setq acc (cons (list :str (subseq s i (+ e 1)) i (+ e 1)) acc) i (+ e 1))))
              ((%nb-ident-start-p c)
               (let ((e i)) (loop (if (and (< e n) (%nb-ident-char-p (char s e))) (setq e (+ e 1)) (return)))
                 (setq acc (cons (list :word (subseq s i e) i e) acc) i e)))
              ((digit-char-p c)
               (let ((e i)) (loop (if (and (< e n) (%nb-ident-char-p (char s e))) (setq e (+ e 1)) (return)))
                 (when (and (< (+ e 1) n) (char= (char s e) #\.) (digit-char-p (char s (+ e 1))))
                   (setq e (+ e 1))
                   (loop (if (and (< e n) (%nb-ident-char-p (char s e))) (setq e (+ e 1)) (return))))
                 (setq acc (cons (list :num (subseq s i e) i e) acc) i e)))
              ((and (< (+ i 1) n) (member (subseq s i (+ i 2)) '(":=" "<=" ">=" "..") :test #'string=))
               (setq acc (cons (list :sym (subseq s i (+ i 2)) i (+ i 2)) acc) i (+ i 2)))
              (t (setq acc (cons (list :sym (string c) i (+ i 1)) acc) i (+ i 1))))))
    (coerce (nreverse acc) 'vector)))

(defun %nb-obn-kw-p (tv i &rest words)
  (and (>= i 0) (< i (length tv)) (eq (first (aref tv i)) :word) (member (second (aref tv i)) words :test #'string=) t))

(defparameter *nb-obn-statement-words* '("IF" "WHILE" "FOR" "CASE" "REPEAT" "LOOP" "WITH" "RETURN" "EXIT" "BEGIN"))

(defun %nb-obn-routine-end (tv i)
  "The index after the procedure that starts at token I: its declarations, body and `END name;'."
  (let ((n (length tv)) (j (+ i 1)) (stack 0) (rdepth 1))
    (loop
      (when (>= j n) (return n))
      (cond ((and (%nb-obn-kw-p tv j "PROCEDURE") (= stack 0) (not (%nb-tok-sym-p tv (- j 1) "=")) (not (%nb-tok-sym-p tv (- j 1) ":")))
             (setq rdepth (+ rdepth 1)))
            ((%nb-obn-kw-p tv j "IF" "WHILE" "FOR" "CASE" "LOOP" "WITH" "RECORD" "REPEAT") (setq stack (+ stack 1)))
            ((%nb-obn-kw-p tv j "UNTIL") (setq stack (max 0 (- stack 1))))
            ((%nb-obn-kw-p tv j "END")
             (if (> stack 0)
                 (setq stack (- stack 1))
                 (progn (setq rdepth (- rdepth 1))
                        (when (= rdepth 0)       ; END name ;
                          (let ((k (+ j 1)))
                            (when (and (< k n) (eq (first (aref tv k)) :word)) (setq k (+ k 1)))
                            (when (%nb-tok-sym-p tv k ";") (setq k (+ k 1)))
                            (return k)))))))
      (setq j (+ j 1)))))

(defun %nb-obn-section-end (tv i)
  "The index of the first token after the CONST, TYPE or VAR section that starts at token I."
  (let ((n (length tv)) (j (+ i 1)) (depth 0) (paren 0) (item-start t))
    (loop
      (when (>= j n) (return n))
      (let* ((tk (aref tv j)) (kind (first tk)) (text (second tk)))
        (when (and item-start (= depth 0) (= paren 0))
          (when (and (eq kind :word)
                     (or (member text '("CONST" "TYPE" "VAR" "PROCEDURE") :test #'string=)
                         (member text *nb-obn-statement-words* :test #'string=)
                         (and (< (+ j 1) n)
                              (let ((nx (aref tv (+ j 1))))
                                (and (eq (first nx) :sym) (member (second nx) '(":=" "(" "." "[" "^") :test #'string=))))))
            (return j))
          (setq item-start nil))
        (cond ((and (eq kind :sym) (string= text "(")) (setq paren (+ paren 1)))
              ((and (eq kind :sym) (string= text ")")) (setq paren (max 0 (- paren 1))))
              ((and (eq kind :word) (string= text "RECORD")) (setq depth (+ depth 1)))
              ((and (eq kind :word) (string= text "END")) (setq depth (max 0 (- depth 1))))
              ((and (eq kind :sym) (string= text ";") (= depth 0) (= paren 0)) (setq item-start t))))
      (setq j (+ j 1)))))

(defun %nb-obn-import-names (clause)
  "The module names in the Oberon import clause CLAUSE (\"IMPORT Math, Texts;\")."
  (let ((acc nil))
    (loop for tk across (%nb-obn-tokens clause)
          do (when (and (eq (first tk) :word) (string/= (second tk) "IMPORT") (not (member (second tk) acc :test #'string=)))
               (setq acc (cons (second tk) acc))))
    (nreverse acc)))

(defun %nb-obn-split (text)
  "Take the Oberon cell TEXT apart: (values kind imports declarations rest).  KIND is :MODULE (a whole MODULE or DEFINITION:
DECLARATIONS is the text), :STMTS (an optional import clause, declarations, then statements as REST) or :NONE (no statements)."
  (let* ((tv (%nb-obn-tokens text)) (n (length tv)) (i 0) (imports "") (start 0))
    (when (%nb-obn-kw-p tv 0 "MODULE" "DEFINITION") (return-from %nb-obn-split (values :module "" text "")))
    (when (%nb-obn-kw-p tv 0 "IMPORT")
      (let ((j 0)) (loop (if (or (>= j n) (%nb-tok-sym-p tv j ";")) (return) (setq j (+ j 1))))
        (when (< j n) (setq imports (subseq text 0 (fourth (aref tv j))) start (fourth (aref tv j)) i (+ j 1)))))
    (loop
      (cond ((>= i n) (return (values :none imports (subseq text start) "")))
            ((%nb-obn-kw-p tv i "CONST" "TYPE" "VAR") (setq i (%nb-obn-section-end tv i)))
            ((%nb-obn-kw-p tv i "PROCEDURE") (setq i (%nb-obn-routine-end tv i)))
            (t (let ((at (if (%nb-obn-kw-p tv i "BEGIN") (fourth (aref tv i)) (third (aref tv i)))))
                 (return (values :stmts imports (subseq text start (third (aref tv i))) (subseq text at)))))))))

(defun %nb-obn-split-last (statements)
  "Split the Oberon STATEMENTS into (values all-but-last last): the text up to the last top-level `;', and the statement after."
  (let* ((tv (%nb-obn-tokens statements)) (n (length tv)) (depth 0) (last-semi nil))
    (loop while (and (> n 0) (%nb-tok-sym-p tv (- n 1) ";")) do (setq n (- n 1)))
    (dotimes (j n)
      (cond ((%nb-obn-kw-p tv j "IF" "WHILE" "FOR" "CASE" "LOOP" "WITH" "RECORD" "REPEAT") (setq depth (+ depth 1)))
            ((%nb-obn-kw-p tv j "END" "UNTIL") (setq depth (max 0 (- depth 1))))
            ((and (%nb-tok-sym-p tv j ";") (= depth 0)) (setq last-semi j))))
    (if (= n 0)
        (values "" "")
        (let ((cut (if last-semi (fourth (aref tv last-semi)) 0)) (stop (fourth (aref tv (- n 1)))))
          (values (subseq statements 0 cut) (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq statements cut stop)))))))

(defun %nb-obn-expression-p (last)
  "True if the Oberon statement text LAST might be an expression whose value can be shown."
  (let ((tv (%nb-obn-tokens last)))
    (and (> (length tv) 0)
         (not (%nb-obn-kw-p tv 0 "IF" "WHILE" "FOR" "CASE" "REPEAT" "LOOP" "WITH" "RETURN" "EXIT" "BEGIN"))
         (not (find-if (lambda (tk) (and (eq (first tk) :sym) (string= (second tk) ":="))) tv)))))

(defun %nb-obn-routine-names (declarations)
  "The names of the procedures declared in the Oberon text DECLARATIONS, in order."
  (let* ((tv (%nb-obn-tokens declarations)) (n (length tv)) (acc nil))
    (dotimes (j n)
      (when (and (%nb-obn-kw-p tv j "PROCEDURE") (< (+ j 1) n) (eq (first (aref tv (+ j 1))) :word)
                 (not (%nb-tok-sym-p tv (- j 1) "=")) (not (%nb-tok-sym-p tv (- j 1) ":")))
        (let ((name (second (aref tv (+ j 1))))) (unless (member name acc :test #'string=) (setq acc (cons name acc))))))
    (nreverse acc)))
