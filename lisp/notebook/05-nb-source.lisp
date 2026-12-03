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
