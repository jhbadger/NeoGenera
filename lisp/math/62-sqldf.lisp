;;;; 62-sqldf.lisp -- SQLDF: query data frames with SQL, as R's sqldf package does.
;;;;
;;;;   (sqldf "SELECT * FROM iris WHERE Species = 'virginica' AND Petal.Length < 5")
;;;;
;;;; The query is tokenised and parsed into a small tree (a SELECT with joins, WHERE, GROUP BY, HAVING, ORDER BY, LIMIT/OFFSET,
;;;; DISTINCT, UNION/INTERSECT/EXCEPT, WITH, subqueries in FROM / IN / EXISTS / scalar position), and every expression is then
;;;; compiled to a closure over the columns of the tables it reads.  The semantics follow SQLite, which R's sqldf uses:
;;;; NULL (NIL in a data frame) is "unknown" in comparisons, integer / integer divides as integers, text is compared by bytes,
;;;; LIKE ignores case, and a column that is not aggregated in a grouped query takes its value from the group's first row.
;;;;
;;;; Tables named in FROM are looked up as (1) the :tables argument and WITH names, (2) a variable of that name (any case) holding a
;;;; data frame, (3) a built-in dataset (see LIST-DATASETS).  Identifiers containing dots (Petal.Length) are ordinary column names;
;;;; table.column works too, and a quoted "Name With Spaces" or `Name` or [Name] names a column that needs it.
;;;; Not supported: correlated subqueries, RIGHT/FULL/NATURAL joins, window functions, and statements that change data.
;;;;
;;;; All the helpers are named %SQ-...; only SQLDF is public.

(in-package :cl)

(defvar *sq-sql* "" "The text of the SQL statement being parsed by SQLDF.")
(defvar *sq-toks* nil "The tokens of the SQL statement being parsed by SQLDF (a vector).")
(defvar *sq-pos* 0 "The index in *SQ-TOKS* of the next token to parse.")
(defvar *sq-env* nil "An alist of (name . data-frame): the :tables of the running SQLDF call, then the WITH names.")

;;; ---- values -------------------------------------------------------------------------------------------------------------
;;; SQL values are numbers, strings and NIL (NULL).  The result of a comparison is :TRUE, :FALSE or NIL (unknown); the
;;; booleans turn into 1 and 0 when a value leaves the query.

(defun %sq-val (v) (cond ((eq v :true) 1) ((eq v :false) 0) (t v)))
(defun %sq-out (v) (cond ((eq v :true) 1) ((eq v :false) 0) (t v)))
(defun %sq-bool (x) (if x :true :false))

(defun %sq-str->num (s)
  "The number at the start of the string S (0 if there is none), as SQLite coerces text to a number."
  (let ((n (length s)) (i 0))
    (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Newline))) do (setq i (+ i 1)))
    (let ((start i) (digits 0) (float-p nil))
      (when (and (< i n) (member (char s i) '(#\- #\+))) (setq i (+ i 1)))
      (loop while (and (< i n) (digit-char-p (char s i))) do (setq i (+ i 1) digits (+ digits 1)))
      (when (and (< i n) (char= (char s i) #\.))
        (let ((j (+ i 1)) (d2 0))
          (loop while (and (< j n) (digit-char-p (char s j))) do (setq j (+ j 1) d2 (+ d2 1)))
          (when (or (> digits 0) (> d2 0)) (setq i j digits (+ digits d2) float-p t))))
      (if (= digits 0)
          0
          (progn
            (when (and (< i n) (member (char s i) '(#\e #\E)))
              (let ((j (+ i 1)))
                (when (and (< j n) (member (char s j) '(#\- #\+))) (setq j (+ j 1)))
                (let ((k j))
                  (loop while (and (< k n) (digit-char-p (char s k))) do (setq k (+ k 1)))
                  (when (> k j) (setq i k float-p t)))))
            (let ((txt (subseq s start i)))
              (if float-p
                  (float (read-from-string (if (char= (char txt 0) #\+) (subseq txt 1) txt)))
                  (parse-integer txt))))))))

(defun %sq-numify (v)
  (cond ((null v) nil) ((realp v) v) ((eq v :true) 1) ((eq v :false) 0) ((stringp v) (%sq-str->num v)) (t 0)))

(defun %sq-text (v)
  (cond ((null v) nil) ((stringp v) v) (t (format nil "~A" (%sq-val v)))))

(defun %sq-truth (v)
  (cond ((null v) nil) ((eq v :true) :true) ((eq v :false) :false)
        ((realp v) (if (zerop v) :false :true))
        ((stringp v) (if (zerop (%sq-str->num v)) :false :true))
        (t :true)))

(defun %sq-compare (a b)
  "-1, 0 or 1 for two non-NULL values: numbers before text, numbers by value, text by bytes."
  (cond ((and (realp a) (realp b)) (cond ((< a b) -1) ((> a b) 1) (t 0)))
        ((and (stringp a) (stringp b)) (cond ((string< a b) -1) ((string> a b) 1) (t 0)))
        ((realp a) -1)
        (t 1)))

(defun %sq-key (v)
  "A value that EQUAL treats the way SQL treats equality: 1 and 1.0 are the same."
  (let ((v (%sq-val v))) (if (realp v) (float v) v)))

(defun %sq-fix (x) (if (and (rationalp x) (not (integerp x))) (float x) x))

(defun %sq-arith (op a b)
  (let ((a (%sq-numify a)) (b (%sq-numify b)))
    (cond ((or (null a) (null b)) nil)
          ((eq op :add) (+ a b))
          ((eq op :sub) (- a b))
          ((eq op :mul) (* a b))
          ((zerop b) nil)
          ((eq op :div) (if (and (integerp a) (integerp b)) (values (truncate a b)) (/ (float a) (float b))))
          (t (if (and (integerp a) (integerp b))
                 (rem a b)
                 (let ((fa (float a)) (fb (float b))) (- fa (* fb (ftruncate (/ fa fb))))))))))

(defun %sq-like (s p)
  "True if the text S matches the LIKE pattern P (% any run of characters, _ any one character, case ignored)."
  (let ((ns (length s)) (np (length p)))
    (labels ((m (i j)
               (cond ((= j np) (= i ns))
                     ((char= (char p j) #\%)
                      (let ((k i) (ok nil))
                        (loop (when (m k (+ j 1)) (setq ok t) (return))
                              (when (>= k ns) (return))
                              (setq k (+ k 1)))
                        ok))
                     ((= i ns) nil)
                     ((or (char= (char p j) #\_) (char-equal (char p j) (char s i))) (m (+ i 1) (+ j 1)))
                     (t nil))))
      (m 0 0))))

(defun %sq-in-result (v items neg)
  (cond ((null items) (if neg :true :false))
        ((null v) nil)
        (t (let ((found nil) (saw-null nil))
             (dolist (x items)
               (let ((x (%sq-val x)))
                 (cond ((null x) (setq saw-null t))
                       ((= 0 (%sq-compare v x)) (setq found t)))))
             (cond (found (if neg :false :true))
                   (saw-null nil)
                   (t (if neg :true :false)))))))

;;; ---- tokens -------------------------------------------------------------------------------------------------------------
;;; A token is (type value start end); type is :id (bare word), :qid (quoted identifier), :num, :str, :op or :eof.

(defun %sq-id-start-p (c) (or (alpha-char-p c) (char= c #\_) (> (char-code c) 127)))
(defun %sq-id-char-p (c) (or (alphanumericp c) (char= c #\_) (> (char-code c) 127)))

(defun %sq-read-quoted (s i close what)
  "Read the text quoted from S at I up to the character CLOSE (doubled, it stands for itself); returns (text . next-index)."
  (let ((out (make-string-output-stream)) (j (+ i 1)) (n (length s)))
    (loop
      (when (>= j n) (error "sqldf: unterminated ~A" what))
      (let ((c (char s j)))
        (if (char= c close)
            (if (and (< (+ j 1) n) (char= (char s (+ j 1)) close))
                (progn (write-char close out) (setq j (+ j 2)))
                (return (cons (get-output-stream-string out) (+ j 1))))
            (progn (write-char c out) (setq j (+ j 1))))))))

(defun %sq-tokenize (s)
  (let ((toks nil) (i 0) (n (length s)))
    (loop while (< i n)
          do (let ((c (char s i)))
               (cond
                 ((member c '(#\Space #\Tab #\Newline #\Return)) (setq i (+ i 1)))
                 ((and (char= c #\-) (< (+ i 1) n) (char= (char s (+ i 1)) #\-))
                  (loop while (and (< i n) (char/= (char s i) #\Newline)) do (setq i (+ i 1))))
                 ((and (char= c #\/) (< (+ i 1) n) (char= (char s (+ i 1)) #\*))
                  (let ((e (search "*/" s :start2 (+ i 2))))
                    (unless e (error "sqldf: unterminated comment"))
                    (setq i (+ e 2))))
                 ((%sq-id-start-p c)
                  (let ((j (+ i 1)))
                    (loop while (and (< j n)
                                     (or (%sq-id-char-p (char s j))
                                         (and (char= (char s j) #\.) (< (+ j 1) n) (%sq-id-char-p (char s (+ j 1))))))
                          do (setq j (+ j 1)))
                    (setq toks (cons (list :id (subseq s i j) i j) toks))
                    (setq i j)))
                 ((or (digit-char-p c) (and (char= c #\.) (< (+ i 1) n) (digit-char-p (char s (+ i 1)))))
                  (let ((j i) (float-p nil))
                    (loop while (and (< j n) (digit-char-p (char s j))) do (setq j (+ j 1)))
                    (when (and (< j n) (char= (char s j) #\.))
                      (setq float-p t j (+ j 1))
                      (loop while (and (< j n) (digit-char-p (char s j))) do (setq j (+ j 1))))
                    (when (and (< j n) (member (char s j) '(#\e #\E)))
                      (let ((k (+ j 1)))
                        (when (and (< k n) (member (char s k) '(#\+ #\-))) (setq k (+ k 1)))
                        (when (and (< k n) (digit-char-p (char s k)))
                          (loop while (and (< k n) (digit-char-p (char s k))) do (setq k (+ k 1)))
                          (setq j k float-p t))))
                    (let ((txt (subseq s i j)))
                      (setq toks (cons (list :num (if float-p (float (read-from-string txt)) (parse-integer txt)) i j) toks)))
                    (setq i j)))
                 ((char= c #\')
                  (let ((r (%sq-read-quoted s i #\' "string")))
                    (setq toks (cons (list :str (car r) i (cdr r)) toks))
                    (setq i (cdr r))))
                 ((or (char= c #\") (char= c #\`))
                  (let ((r (%sq-read-quoted s i c "quoted name")))
                    (setq toks (cons (list :qid (car r) i (cdr r)) toks))
                    (setq i (cdr r))))
                 ((char= c #\[)
                  (let ((r (%sq-read-quoted s i #\] "[name]")))
                    (setq toks (cons (list :qid (car r) i (cdr r)) toks))
                    (setq i (cdr r))))
                 (t
                  (let* ((two (and (< (+ i 1) n) (subseq s i (+ i 2))))
                         (op (cond ((and two (member two '("<=" ">=" "<>" "!=" "==" "||") :test #'string=)) two)
                                   ((find c "()+-*/%,.<>=;") (string c))
                                   (t (error "sqldf: unexpected character ~S in the query" (string c))))))
                    (setq toks (cons (list :op op i (+ i (length op))) toks))
                    (setq i (+ i (length op))))))))
    (setq toks (cons (list :eof nil n n) toks))
    (coerce (reverse toks) 'vector)))

;;; ---- parser -------------------------------------------------------------------------------------------------------------

(defvar *sq-reserved*
  '("SELECT" "FROM" "WHERE" "GROUP" "HAVING" "ORDER" "LIMIT" "OFFSET" "UNION" "INTERSECT" "EXCEPT" "JOIN" "INNER" "LEFT"
    "RIGHT" "FULL" "CROSS" "NATURAL" "ON" "USING" "AS" "AND" "OR" "NOT" "IN" "IS" "LIKE" "BETWEEN" "CASE" "WHEN" "THEN"
    "ELSE" "END" "BY" "ASC" "DESC" "NULLS" "DISTINCT" "ALL" "NULL" "WITH" "OUTER")
  "Words that cannot be a table or column name without quotes, nor an alias without AS.")

(defun %sq-reserved-p (word) (member word *sq-reserved* :test #'string-equal))

(defun %sq-peek (&optional (k 0))
  (let ((i (+ *sq-pos* k)))
    (if (< i (length *sq-toks*)) (aref *sq-toks* i) (aref *sq-toks* (- (length *sq-toks*) 1)))))

(defun %sq-next () (let ((tok (%sq-peek))) (setq *sq-pos* (+ *sq-pos* 1)) tok))

(defun %sq-syntax-error (what)
  (let* ((tok (%sq-peek)) (start (third tok))
         (near (subseq *sq-sql* start (min (length *sq-sql*) (+ start 24)))))
    (if (eq (first tok) :eof)
        (error "sqldf: syntax error: ~A at the end of the query" what)
        (error "sqldf: syntax error near ~S: ~A" near what))))

(defun %sq-kw-p (tok &rest words)
  (and (eq (first tok) :id) (some (lambda (w) (string-equal (second tok) w)) words)))

(defun %sq-op-p (tok op) (and (eq (first tok) :op) (string= (second tok) op)))

(defun %sq-accept-kw (&rest words)
  (when (apply #'%sq-kw-p (%sq-peek) words) (%sq-next)))

(defun %sq-accept-op (op) (when (%sq-op-p (%sq-peek) op) (%sq-next)))

(defun %sq-expect-kw (word) (or (%sq-accept-kw word) (%sq-syntax-error (format nil "expected ~A" word))))

(defun %sq-expect-op (op) (or (%sq-accept-op op) (%sq-syntax-error (format nil "expected ~A" op))))

(defun %sq-ident-tok-p (tok) (member (first tok) '(:id :qid)))

(defun %sq-ident-name ()
  (if (%sq-ident-tok-p (%sq-peek)) (second (%sq-next)) (%sq-syntax-error "expected a name")))

(defun %sq-parse-alias ()
  (cond ((%sq-accept-kw "AS")
         (let ((tok (%sq-peek)))
           (if (member (first tok) '(:id :qid :str)) (second (%sq-next)) (%sq-syntax-error "expected an alias"))))
        ((eq (first (%sq-peek)) :qid) (second (%sq-next)))
        ((and (eq (first (%sq-peek)) :id) (not (%sq-reserved-p (second (%sq-peek))))) (second (%sq-next)))
        (t nil)))

(defun %sq-parse-statement ()
  (let ((ctes nil))
    (when (%sq-accept-kw "WITH")
      (loop
        (let ((name (%sq-ident-name)))
          (%sq-expect-kw "AS") (%sq-expect-op "(")
          (let ((q (%sq-parse-query))) (%sq-expect-op ")") (setq ctes (cons (cons name q) ctes))))
        (unless (%sq-accept-op ",") (return))))
    (let ((q (%sq-parse-query)))
      (%sq-accept-op ";")
      (unless (eq (first (%sq-peek)) :eof) (%sq-syntax-error "unexpected text after the end of the query"))
      (cons (reverse ctes) q))))

(defun %sq-parse-query ()
  "(:query body order limit offset); the body is a (:select ...) or a (:compound op left right)."
  (let ((body (%sq-parse-core)) (order nil) (limit nil) (offset nil))
    (loop
      (let ((op (cond ((%sq-accept-kw "UNION") (if (%sq-accept-kw "ALL") :union-all :union))
                      ((%sq-accept-kw "INTERSECT") :intersect)
                      ((%sq-accept-kw "EXCEPT") :except))))
        (unless op (return))
        (setq body (list :compound op body (%sq-parse-core)))))
    (when (%sq-accept-kw "ORDER") (%sq-expect-kw "BY") (setq order (%sq-parse-order-list)))
    (when (%sq-accept-kw "LIMIT")
      (setq limit (%sq-parse-expr))
      (cond ((%sq-accept-kw "OFFSET") (setq offset (%sq-parse-expr)))
            ((%sq-accept-op ",") (setq offset limit limit (%sq-parse-expr)))))
    (list :query body order limit offset)))

(defun %sq-parse-order-list ()
  (let ((terms nil))
    (loop
      (let ((e (%sq-parse-expr)) (dir :asc) (nulls nil))
        (cond ((%sq-accept-kw "DESC") (setq dir :desc)) ((%sq-accept-kw "ASC") nil))
        (when (%sq-accept-kw "NULLS")
          (cond ((%sq-accept-kw "FIRST") (setq nulls :first))
                ((%sq-accept-kw "LAST") (setq nulls :last))
                (t (%sq-syntax-error "expected FIRST or LAST"))))
        (setq terms (cons (list e dir nulls) terms)))
      (unless (%sq-accept-op ",") (return)))
    (reverse terms)))

(defun %sq-parse-core ()
  "(:select distinct items from where group having)."
  (%sq-expect-kw "SELECT")
  (let ((distinct (cond ((%sq-accept-kw "DISTINCT") t) ((%sq-accept-kw "ALL") nil)))
        (items nil) (from nil) (where nil) (group nil) (having nil))
    (loop
      (setq items (cons (%sq-parse-select-item) items))
      (unless (%sq-accept-op ",") (return)))
    (setq items (reverse items))
    (when (%sq-accept-kw "FROM") (setq from (%sq-parse-from)))
    (when (%sq-accept-kw "WHERE") (setq where (%sq-parse-expr)))
    (when (%sq-accept-kw "GROUP") (%sq-expect-kw "BY") (setq group (%sq-parse-expr-list)))
    (when (%sq-accept-kw "HAVING") (setq having (%sq-parse-expr)))
    (list :select distinct items from where group having)))

(defun %sq-parse-expr-list ()
  (let ((es nil))
    (loop (setq es (cons (%sq-parse-expr) es)) (unless (%sq-accept-op ",") (return)))
    (reverse es)))

(defun %sq-parse-select-item ()
  "(:star qualifier) or (:item expression alias text)."
  (cond ((%sq-accept-op "*") (list :star nil))
        ((and (%sq-ident-tok-p (%sq-peek)) (%sq-op-p (%sq-peek 1) ".") (%sq-op-p (%sq-peek 2) "*"))
         (let ((q (second (%sq-next)))) (%sq-next) (%sq-next) (list :star q)))
        (t (let* ((start (third (%sq-peek))) (e (%sq-parse-expr))
                  (end (fourth (aref *sq-toks* (- *sq-pos* 1))))
                  (text (subseq *sq-sql* start end)))
             (list :item e (%sq-parse-alias) text)))))

(defun %sq-parse-from ()
  (let ((left (%sq-parse-source)))
    (loop
      (let ((type nil))
        (cond ((%sq-accept-op ",") (setq type :cross))
              ((%sq-accept-kw "CROSS") (%sq-expect-kw "JOIN") (setq type :cross))
              ((%sq-accept-kw "INNER") (%sq-expect-kw "JOIN") (setq type :inner))
              ((%sq-accept-kw "LEFT") (%sq-accept-kw "OUTER") (%sq-expect-kw "JOIN") (setq type :left))
              ((%sq-kw-p (%sq-peek) "RIGHT" "FULL" "NATURAL")
               (error "sqldf: ~A joins are not supported (use LEFT JOIN, swapping the tables if need be)" (second (%sq-peek))))
              ((%sq-accept-kw "JOIN") (setq type :inner))
              (t (return)))
        (let ((right (%sq-parse-source)) (on nil) (using nil))
          (cond ((%sq-accept-kw "ON") (setq on (%sq-parse-expr)))
                ((%sq-accept-kw "USING")
                 (%sq-expect-op "(")
                 (loop (setq using (cons (%sq-ident-name) using)) (unless (%sq-accept-op ",") (return)))
                 (setq using (reverse using))
                 (%sq-expect-op ")")))
          (setq left (list :join type left right on using)))))
    left))

(defun %sq-parse-source ()
  (cond ((%sq-accept-op "(")
         (unless (%sq-kw-p (%sq-peek) "SELECT") (%sq-syntax-error "expected a SELECT subquery"))
         (let ((q (%sq-parse-query))) (%sq-expect-op ")") (list :subquery q (%sq-parse-alias))))
        ((%sq-ident-tok-p (%sq-peek))
         (let ((name (second (%sq-next)))) (list :table name (%sq-parse-alias))))
        (t (%sq-syntax-error "expected a table name"))))

(defun %sq-parse-expr () (%sq-parse-or))

(defun %sq-parse-or ()
  (let ((l (%sq-parse-and)))
    (loop while (%sq-accept-kw "OR") do (setq l (list :or l (%sq-parse-and))))
    l))

(defun %sq-parse-and ()
  (let ((l (%sq-parse-not)))
    (loop while (%sq-accept-kw "AND") do (setq l (list :and l (%sq-parse-not))))
    l))

(defun %sq-parse-not ()
  (if (%sq-accept-kw "NOT") (list :not (%sq-parse-not)) (%sq-parse-cmp)))

(defun %sq-parse-cmp ()
  (let ((l (%sq-parse-add)))
    (loop
      (let ((tok (%sq-peek)))
        (cond
          ((and (eq (first tok) :op) (member (second tok) '("=" "==" "<>" "!=" "<" "<=" ">" ">=") :test #'string=))
           (%sq-next)
           (let ((op (cond ((member (second tok) '("=" "==") :test #'string=) :eq)
                           ((member (second tok) '("<>" "!=") :test #'string=) :ne)
                           ((string= (second tok) "<") :lt) ((string= (second tok) "<=") :le)
                           ((string= (second tok) ">") :gt) (t :ge))))
             (setq l (list :cmp op l (%sq-parse-add)))))
          ((%sq-kw-p tok "IS")
           (%sq-next)
           (let ((neg (%sq-accept-kw "NOT")))
             (if (%sq-accept-kw "NULL")
                 (setq l (list :is-null l (and neg t)))
                 (setq l (list :is l (%sq-parse-add) (and neg t))))))
          ((%sq-kw-p tok "NOT" "IN" "BETWEEN" "LIKE")
           (let ((neg (and (%sq-kw-p tok "NOT") (progn (%sq-next) t))))
             (cond ((%sq-accept-kw "IN")
                    (%sq-expect-op "(")
                    (if (%sq-kw-p (%sq-peek) "SELECT")
                        (let ((q (%sq-parse-query))) (%sq-expect-op ")") (setq l (list :in-sub l q neg)))
                        (let ((items nil))
                          (unless (%sq-op-p (%sq-peek) ")")
                            (loop (setq items (cons (%sq-parse-expr) items)) (unless (%sq-accept-op ",") (return))))
                          (%sq-expect-op ")")
                          (setq l (list :in l (reverse items) neg)))))
                   ((%sq-accept-kw "BETWEEN")
                    (let ((lo (%sq-parse-add)))
                      (%sq-expect-kw "AND")
                      (setq l (list :between l lo (%sq-parse-add) neg))))
                   ((%sq-accept-kw "LIKE") (setq l (list :like l (%sq-parse-add) neg)))
                   (t (%sq-syntax-error "expected IN, BETWEEN or LIKE after NOT")))))
          (t (return)))))
    l))

(defun %sq-parse-add ()
  (let ((l (%sq-parse-mul)))
    (loop
      (cond ((%sq-accept-op "+") (setq l (list :arith :add l (%sq-parse-mul))))
            ((%sq-accept-op "-") (setq l (list :arith :sub l (%sq-parse-mul))))
            (t (return))))
    l))

(defun %sq-parse-mul ()
  (let ((l (%sq-parse-concat)))
    (loop
      (cond ((%sq-accept-op "*") (setq l (list :arith :mul l (%sq-parse-concat))))
            ((%sq-accept-op "/") (setq l (list :arith :div l (%sq-parse-concat))))
            ((%sq-accept-op "%") (setq l (list :arith :mod l (%sq-parse-concat))))
            (t (return))))
    l))

(defun %sq-parse-concat ()
  (let ((l (%sq-parse-unary)))
    (loop while (%sq-accept-op "||") do (setq l (list :concat l (%sq-parse-unary))))
    l))

(defun %sq-parse-unary ()
  (cond ((%sq-accept-op "-") (list :neg (%sq-parse-unary)))
        ((%sq-accept-op "+") (%sq-parse-unary))
        (t (%sq-parse-primary))))

(defun %sq-parse-primary ()
  (let ((tok (%sq-peek)))
    (cond
      ((member (first tok) '(:num :str)) (%sq-next) (list :lit (second tok)))
      ((%sq-op-p tok "(")
       (%sq-next)
       (if (%sq-kw-p (%sq-peek) "SELECT")
           (let ((q (%sq-parse-query))) (%sq-expect-op ")") (list :subq q))
           (let ((e (%sq-parse-expr))) (%sq-expect-op ")") e)))
      ((%sq-ident-tok-p tok) (%sq-parse-ident-expr tok))
      (t (%sq-syntax-error "expected an expression")))))

(defun %sq-parse-ident-expr (tok)
  (let ((word (second tok)) (bare (eq (first tok) :id)))
    (cond
      ((and bare (string-equal word "CAST") (%sq-op-p (%sq-peek 1) "(")) (%sq-parse-cast))
      ((and bare (string-equal word "EXISTS") (%sq-op-p (%sq-peek 1) "("))
       (%sq-next) (%sq-next)
       (let ((q (%sq-parse-query))) (%sq-expect-op ")") (list :exists q)))
      ((and bare (%sq-op-p (%sq-peek 1) "(")) (%sq-parse-call))
      ((and bare (string-equal word "NULL")) (%sq-next) (list :lit nil))
      ((and bare (string-equal word "TRUE")) (%sq-next) (list :lit :true))
      ((and bare (string-equal word "FALSE")) (%sq-next) (list :lit :false))
      ((and bare (string-equal word "CASE")) (%sq-next) (%sq-parse-case))
      ((and bare (%sq-reserved-p word)) (%sq-syntax-error (format nil "unexpected ~A" (string-upcase word))))
      (t (%sq-next)
         (if (and (%sq-op-p (%sq-peek) ".") (%sq-ident-tok-p (%sq-peek 1)))
             (progn (%sq-next) (list :col word (second (%sq-next))))
             (list :col nil word))))))

(defun %sq-parse-call ()
  (let ((name (second (%sq-next))) (distinct nil) (star nil) (args nil))
    (%sq-expect-op "(")
    (cond ((%sq-accept-op "*") (setq star t))
          ((%sq-op-p (%sq-peek) ")") nil)
          (t (when (%sq-accept-kw "DISTINCT") (setq distinct t))
             (loop (setq args (cons (%sq-parse-expr) args)) (unless (%sq-accept-op ",") (return)))))
    (%sq-expect-op ")")
    (list :call name (reverse args) distinct star)))

(defun %sq-parse-case ()
  (let ((operand (if (%sq-kw-p (%sq-peek) "WHEN") nil (%sq-parse-expr))) (whens nil) (else nil))
    (loop while (%sq-accept-kw "WHEN")
          do (let ((c (%sq-parse-expr)))
               (%sq-expect-kw "THEN")
               (setq whens (cons (list c (%sq-parse-expr)) whens))))
    (unless whens (%sq-syntax-error "CASE needs at least one WHEN"))
    (when (%sq-accept-kw "ELSE") (setq else (%sq-parse-expr)))
    (%sq-expect-kw "END")
    (list :case operand (reverse whens) else)))

(defun %sq-parse-cast ()
  (%sq-next) (%sq-expect-op "(")
  (let ((e (%sq-parse-expr)))
    (%sq-expect-kw "AS")
    (let ((type (%sq-ident-name)))
      (loop (when (%sq-accept-op ")") (return))
            (when (eq (first (%sq-peek)) :eof) (%sq-syntax-error "expected )"))
            (%sq-next))
      (list :cast e type))))

;;; ---- relations ----------------------------------------------------------------------------------------------------------
;;; A relation is #(columns data n): COLUMNS a list of (table-alias name hidden), DATA a list of vectors, N the row count.

(defun %sq-rel (cols data n) (vector cols data n))
(defun %sq-rel-cols (r) (aref r 0))
(defun %sq-rel-data (r) (aref r 1))
(defun %sq-rel-n (r) (aref r 2))

(defun %sq-unique-names (names)
  (let ((seen nil) (out nil))
    (dolist (n names)
      (let ((k 0) (cand n))
        (loop while (member cand seen :test #'string=) do (setq k (+ k 1)) (setq cand (format nil "~A.~D" n k)))
        (setq seen (cons cand seen) out (cons cand out))))
    (reverse out)))

(defun %sq-df->rel (df alias)
  (%sq-rel (mapcar (lambda (n) (list alias n nil)) (dframe-names df)) (dframe-columns df) (df-nrow df)))

(defun %sq-result->dframe (res)
  (let* ((names (%sq-unique-names (car res))) (rows (cdr res)) (ncol (length names)))
    (make-dframe names (loop for j from 0 below ncol collect (map 'vector (lambda (r) (nth j r)) rows)))))

(defun %sq-result->rel (res alias)
  (%sq-df->rel (%sq-result->dframe res) alias))

(defun %sq-find-col (rel qual name)
  "The index of the column NAME (of table alias QUAL if given) in REL; NIL if there is none, an error if it is ambiguous."
  (let ((all nil) (i 0))
    (dolist (c (%sq-rel-cols rel))
      (when (and (or (null qual) (string-equal qual (first c))) (string-equal name (second c)))
        (setq all (cons (cons i c) all)))
      (setq i (+ i 1)))
    (setq all (reverse all))
    (let ((vis (remove-if (lambda (x) (third (cdr x))) all)))
      (when vis (setq all vis)))
    (let ((exact (remove-if-not (lambda (x) (string= name (second (cdr x)))) all)))
      (when exact (setq all exact)))
    (cond ((null all) nil)
          ((cdr all) (error "sqldf: ambiguous column name: ~A" (if qual (format nil "~A.~A" qual name) name)))
          (t (car (car all))))))

(defun %sq-resolve-col (rel qual name)
  "Index of the column a reference stands for.  An unqualified NAME with dots may be a column name (Petal.Length) or table.column."
  (or (%sq-find-col rel qual name)
      (and (null qual)
           (let ((p (position #\. name)))
             (and p (%sq-find-col rel (subseq name 0 p) (subseq name (+ p 1))))))))

;;; ---- table lookup -------------------------------------------------------------------------------------------------------

(defun %sq-lookup-var (name)
  (flet ((try (s)
           (let ((sym (find-symbol (string-upcase s) *package*)))
             (and sym (boundp sym) (dframe-p (symbol-value sym)) (symbol-value sym)))))
    (or (try name) (try (substitute #\- #\_ name)) (try (concatenate 'string "*" name "*")))))

(defun %sq-lookup-table (name)
  (let ((hit (assoc name *sq-env* :test #'string-equal)))
    (cond (hit (cdr hit))
          ((%sq-lookup-var name))
          ((find name (list-datasets) :test #'string-equal) (load-dataset name))
          (t (error "sqldf: no table named ~A: it is not a variable holding a data frame, a :tables entry, nor a built-in dataset (~{~A~^, ~})"
                    name (list-datasets))))))

(defun %sq-normalise-tables (tables)
  (cond ((null tables) nil)
        ((consp (first tables))
         (mapcar (lambda (p) (cons (if (stringp (car p)) (car p) (string-downcase (princ-to-string (car p)))) (cdr p))) tables))
        (t (let ((out nil))
             (loop while tables
                   do (setq out (cons (cons (string-downcase (princ-to-string (first tables))) (second tables)) out))
                      (setq tables (cddr tables)))
             (reverse out)))))

;;; ---- expression compiler ------------------------------------------------------------------------------------------------
;;; (%sq-compile ast rel grouped aliases) returns a closure of one argument: a row index, or -- when GROUPED -- the list of row
;;; indices of a group.  ALIASES is (alias-first-p . alist of (name . ast)) for resolving names that are not columns.

(defun %sq-agg-call-p (call)
  (let ((u (string-upcase (second call))) (nargs (length (third call))))
    (or (and (member u '("COUNT" "SUM" "TOTAL" "AVG" "GROUP_CONCAT" "MEDIAN" "STDDEV" "STDEV" "SD" "VARIANCE" "VAR") :test #'string=) t)
        (and (member u '("MIN" "MAX") :test #'string=) (<= nargs 1)))))

(defun %sq-has-agg (x)
  "True if the expression X uses an aggregate function (subqueries have their own)."
  (cond ((atom x) nil)
        ((not (keywordp (first x))) (some #'%sq-has-agg x))
        ((member (first x) '(:subq :exists)) nil)
        ((eq (first x) :in-sub) (%sq-has-agg (second x)))
        ((eq (first x) :call) (or (%sq-agg-call-p x) (some #'%sq-has-agg (third x))))
        (t (some #'%sq-has-agg (cdr x)))))

(defun %sq-col-accessor (v grouped)
  (if grouped
      (lambda (g) (and g (aref v (car g))))
      (lambda (i) (aref v i))))

(defun %sq-compile-col (ast rel grouped aliases)
  (let* ((qual (second ast)) (name (third ast))
         (al (and (null qual) aliases (assoc name (cdr aliases) :test #'string-equal)))
         (idx nil))
    (cond ((and al (car aliases)) (%sq-compile (cdr al) rel grouped nil))
          ((setq idx (%sq-resolve-col rel qual name)) (%sq-col-accessor (nth idx (%sq-rel-data rel)) grouped))
          (al (%sq-compile (cdr al) rel grouped nil))
          (t (error "sqldf: no such column: ~A" (if qual (format nil "~A.~A" qual name) name))))))

(defun %sq-cast (v type)
  (let ((ty (string-upcase type)))
    (cond ((null v) nil)
          ((member ty '("INTEGER" "INT" "BIGINT" "SMALLINT" "TINYINT") :test #'string=) (values (truncate (%sq-numify v))))
          ((member ty '("REAL" "FLOAT" "DOUBLE" "DECIMAL") :test #'string=) (float (%sq-numify v)))
          ((member ty '("TEXT" "VARCHAR" "CHAR" "CHARACTER" "STRING") :test #'string=) (%sq-text v))
          ((string= ty "NUMERIC") (%sq-numify v))
          (t (error "sqldf: unknown type ~A in CAST" type)))))

(defun %sq-run-subquery-rows (q one-column)
  (let ((res (%sq-run-query q)))
    (when (and one-column (/= (length (car res)) 1)) (error "sqldf: a subquery used as a value must return one column"))
    (cdr res)))

(defun %sq-compile (ast rel grouped aliases)
  (flet ((c (a) (%sq-compile a rel grouped aliases)))
    (let ((kind (first ast)))
      (cond
        ((eq kind :lit) (let ((v (second ast))) (lambda (r) v)))
        ((eq kind :colidx) (%sq-col-accessor (nth (second ast) (%sq-rel-data rel)) grouped))
        ((eq kind :col) (%sq-compile-col ast rel grouped aliases))
        ((eq kind :neg) (let ((f (c (second ast)))) (lambda (r) (let ((v (%sq-numify (funcall f r)))) (and v (- v))))))
        ((eq kind :arith)
         (let ((op (second ast)) (fa (c (third ast))) (fb (c (fourth ast))))
           (lambda (r) (%sq-arith op (funcall fa r) (funcall fb r)))))
        ((eq kind :concat)
         (let ((fa (c (second ast))) (fb (c (third ast))))
           (lambda (r) (let ((a (%sq-text (funcall fa r))) (b (%sq-text (funcall fb r))))
                         (and a b (concatenate 'string a b))))))
        ((eq kind :and)
         (let ((fa (c (second ast))) (fb (c (third ast))))
           (lambda (r)
             (let ((a (%sq-truth (funcall fa r))))
               (if (eq a :false)
                   :false
                   (let ((b (%sq-truth (funcall fb r))))
                     (cond ((eq b :false) :false) ((or (null a) (null b)) nil) (t :true))))))))
        ((eq kind :or)
         (let ((fa (c (second ast))) (fb (c (third ast))))
           (lambda (r)
             (let ((a (%sq-truth (funcall fa r))))
               (if (eq a :true)
                   :true
                   (let ((b (%sq-truth (funcall fb r))))
                     (cond ((eq b :true) :true) ((or (null a) (null b)) nil) (t :false))))))))
        ((eq kind :not)
         (let ((f (c (second ast))))
           (lambda (r) (let ((a (%sq-truth (funcall f r)))) (cond ((null a) nil) ((eq a :true) :false) (t :true))))))
        ((eq kind :cmp)
         (let* ((op (second ast)) (fa (c (third ast))) (fb (c (fourth ast)))
                (test (cond ((eq op :eq) (lambda (x) (= x 0))) ((eq op :ne) (lambda (x) (/= x 0)))
                            ((eq op :lt) (lambda (x) (< x 0))) ((eq op :le) (lambda (x) (<= x 0)))
                            ((eq op :gt) (lambda (x) (> x 0))) (t (lambda (x) (>= x 0))))))
           (lambda (r)
             (let ((a (%sq-val (funcall fa r))) (b (%sq-val (funcall fb r))))
               (if (or (null a) (null b)) nil (%sq-bool (funcall test (%sq-compare a b))))))))
        ((eq kind :is-null)
         (let ((f (c (second ast))) (neg (third ast)))
           (lambda (r) (let ((isnull (null (funcall f r)))) (%sq-bool (if neg (not isnull) isnull))))))
        ((eq kind :is)
         (let ((fa (c (second ast))) (fb (c (third ast))) (neg (fourth ast)))
           (lambda (r)
             (let* ((a (%sq-val (funcall fa r))) (b (%sq-val (funcall fb r)))
                    (same (cond ((and (null a) (null b)) t) ((or (null a) (null b)) nil) (t (= 0 (%sq-compare a b))))))
               (%sq-bool (if neg (not same) same))))))
        ((eq kind :in)
         (let ((fe (c (second ast))) (fl (mapcar #'c (third ast))) (neg (fourth ast)))
           (lambda (r) (%sq-in-result (%sq-val (funcall fe r)) (mapcar (lambda (f) (funcall f r)) fl) neg))))
        ((eq kind :in-sub)
         (let ((fe (c (second ast))) (items (mapcar #'first (%sq-run-subquery-rows (third ast) t))) (neg (fourth ast)))
           (lambda (r) (%sq-in-result (%sq-val (funcall fe r)) items neg))))
        ((eq kind :exists)
         (let ((v (%sq-bool (%sq-run-subquery-rows (second ast) nil)))) (lambda (r) v)))
        ((eq kind :subq)
         (let ((v (first (first (%sq-run-subquery-rows (second ast) t))))) (lambda (r) v)))
        ((eq kind :between)
         (let ((fe (c (second ast))) (flo (c (third ast))) (fhi (c (fourth ast))) (neg (fifth ast)))
           (lambda (r)
             (let ((v (%sq-val (funcall fe r))) (lo (%sq-val (funcall flo r))) (hi (%sq-val (funcall fhi r))))
               (if (or (null v) (null lo) (null hi))
                   nil
                   (let ((in (and (>= (%sq-compare v lo) 0) (<= (%sq-compare v hi) 0))))
                     (%sq-bool (if neg (not in) in))))))))
        ((eq kind :like)
         (let ((fe (c (second ast))) (fp (c (third ast))) (neg (fourth ast)))
           (lambda (r)
             (let ((s (%sq-text (funcall fe r))) (p (%sq-text (funcall fp r))))
               (if (or (null s) (null p)) nil (let ((m (%sq-like s p))) (%sq-bool (if neg (not m) m))))))))
        ((eq kind :case)
         (let ((fo (and (second ast) (c (second ast))))
               (whens (mapcar (lambda (w) (cons (c (first w)) (c (second w)))) (third ast)))
               (fe (and (fourth ast) (c (fourth ast)))))
           (lambda (r)
             (let ((ov (and fo (%sq-val (funcall fo r)))) (result nil) (done nil))
               (dolist (w whens)
                 (unless done
                   (let ((cv (funcall (car w) r)))
                     (when (if fo
                               (let ((x (%sq-val cv))) (and ov x (= 0 (%sq-compare ov x))))
                               (eq (%sq-truth cv) :true))
                       (setq done t result (funcall (cdr w) r))))))
               (if done result (and fe (funcall fe r)))))))
        ((eq kind :cast)
         (let ((f (c (second ast))) (type (third ast))) (lambda (r) (%sq-cast (funcall f r) type))))
        ((eq kind :call) (%sq-compile-call ast rel grouped aliases))
        (t (error "sqldf: internal error: cannot compile ~S" kind))))))

(defun %sq-compile-call (ast rel grouped aliases)
  (let* ((name (second ast)) (args (third ast)) (uname (string-upcase name)))
    (if (%sq-agg-call-p ast)
        (progn
          (unless grouped (error "sqldf: misuse of aggregate function ~A()" uname))
          (%sq-compile-agg uname args (fourth ast) (fifth ast) rel aliases))
        (let* ((fns (mapcar (lambda (a) (%sq-compile a rel grouped aliases)) args))
               (impl (%sq-scalar uname (length args))))
          (cond ((null fns) (lambda (r) (funcall impl nil)))
                ((null (cdr fns)) (let ((f (first fns))) (lambda (r) (funcall impl (list (funcall f r))))))
                (t (lambda (r) (funcall impl (mapcar (lambda (f) (funcall f r)) fns)))))))))

;;; ---- aggregates ---------------------------------------------------------------------------------------------------------

(defun %sq-dedupe (values)
  (let ((h (make-hash-table :test 'equal)) (out nil))
    (dolist (v values)
      (let ((k (%sq-key v))) (unless (gethash k h) (setf (gethash k h) t) (setq out (cons v out)))))
    (reverse out)))

(defun %sq-agg-values (arg g distinct)
  (let ((vals nil))
    (dolist (i g) (let ((v (%sq-val (funcall arg i)))) (when v (setq vals (cons v vals)))))
    (setq vals (reverse vals))
    (if distinct (%sq-dedupe vals) vals)))

(defun %sq-compile-agg (uname args distinct star rel aliases)
  (let ((arg (and args (not star) (%sq-compile (first args) rel nil aliases)))
        (sep (and (second args) (%sq-compile (second args) rel nil aliases))))
    (when (and (not star) (null arg)) (error "sqldf: ~A() needs an argument" uname))
    (lambda (g)
      (cond ((string= uname "COUNT") (if star (length g) (length (%sq-agg-values arg g distinct))))
            (t (%sq-fix (%sq-agg-final uname (%sq-agg-values arg g distinct) (and sep g (funcall sep (car g))))))))))

(defun %sq-agg-final (uname vals sep)
  (cond ((string= uname "SUM") (and vals (reduce #'+ (mapcar #'%sq-numify vals))))
        ((string= uname "TOTAL") (float (reduce #'+ (mapcar #'%sq-numify vals) :initial-value 0)))
        ((string= uname "AVG") (and vals (/ (float (reduce #'+ (mapcar #'%sq-numify vals))) (length vals))))
        ((string= uname "MIN") (and vals (reduce (lambda (a b) (if (< (%sq-compare b a) 0) b a)) vals)))
        ((string= uname "MAX") (and vals (reduce (lambda (a b) (if (> (%sq-compare b a) 0) b a)) vals)))
        ((string= uname "GROUP_CONCAT") (and vals (%join-strings (mapcar #'%sq-text vals) (or (%sq-text sep) ","))))
        ((string= uname "MEDIAN") (and vals (median (mapcar #'%sq-numify vals))))
        ((member uname '("VARIANCE" "VAR") :test #'string=) (and (cdr vals) (variance (mapcar #'%sq-numify vals))))
        (t (and (cdr vals) (std-dev (mapcar #'%sq-numify vals))))))

;;; ---- scalar functions ---------------------------------------------------------------------------------------------------

(defvar *sq-arity*
  '(("ABS" 1 1) ("ROUND" 1 2) ("FLOOR" 1 1) ("CEIL" 1 1) ("CEILING" 1 1) ("TRUNC" 1 1) ("SQRT" 1 1) ("EXP" 1 1) ("LN" 1 1)
    ("LOG" 1 2) ("LOG10" 1 1) ("LOG2" 1 1) ("POWER" 2 2) ("POW" 2 2) ("SIGN" 1 1) ("MOD" 2 2) ("PI" 0 0) ("SIN" 1 1)
    ("COS" 1 1) ("TAN" 1 1) ("ASIN" 1 1) ("ACOS" 1 1) ("ATAN" 1 1) ("ATAN2" 2 2) ("UPPER" 1 1) ("LOWER" 1 1) ("LENGTH" 1 1)
    ("SUBSTR" 2 3) ("SUBSTRING" 2 3) ("TRIM" 1 2) ("LTRIM" 1 2) ("RTRIM" 1 2) ("REPLACE" 3 3) ("INSTR" 2 2)
    ("CONCAT" 1 99) ("COALESCE" 1 99) ("IFNULL" 2 2) ("NULLIF" 2 2) ("IIF" 3 3) ("TYPEOF" 1 1) ("MIN" 2 99) ("MAX" 2 99))
  "The scalar functions SQLDF knows: (NAME fewest-arguments most-arguments).")

(defun %sq-num1 (f) (lambda (args) (let ((x (%sq-numify (first args)))) (and x (funcall f x)))))
(defun %sq-num2 (f)
  (lambda (args) (let ((x (%sq-numify (first args))) (y (%sq-numify (second args)))) (and x y (funcall f x y)))))
(defun %sq-str1 (f) (lambda (args) (let ((s (%sq-text (first args)))) (and s (funcall f s)))))
(defun %sq-trimmer (f)
  (lambda (args)
    (let ((s (%sq-text (first args))) (bag (if (cdr args) (%sq-text (second args)) " ")))
      (and s bag (funcall f bag s)))))

(defun %sq-round (x d)
  (let* ((x (float x)) (d (values (truncate d))) (m (expt 10.0 d)) (r (floor (+ (* (abs x) m) 0.5))))
    (* (if (< x 0) -1.0 1.0) (/ (float r) m))))

(defun %sq-logb (x base)
  (and (> x 0)
       (let* ((r (/ (log (float x)) (log (float base)))) (rr (fround r)))
         (if (< (abs (- r rr)) 1.0e-12) rr r))))

(defun %sq-substr (s start len)
  (let* ((n (length s))
         (from (cond ((> start 0) (- start 1)) ((< start 0) (+ n start)) (t -1)))
         (to (if len (+ from len) n))
         (lo (max from 0)) (hi (min n to)))
    (if (>= lo hi) "" (subseq s lo hi))))

(defun %sq-replace (s from to)
  (if (zerop (length from))
      s
      (let ((out (make-string-output-stream)) (i 0) (n (length s)) (m (length from)))
        (loop
          (let ((p (search from s :start2 i)))
            (cond ((null p) (write-string (subseq s i n) out) (return))
                  (t (write-string (subseq s i p) out) (write-string to out) (setq i (+ p m))))))
        (get-output-stream-string out))))

(defun %sq-scalar (uname n)
  "The function (of the list of argument values) that implements the scalar SQL function UNAME called with N arguments."
  (let ((ar (assoc uname *sq-arity* :test #'string=)))
    (unless ar (error "sqldf: no such function: ~A" uname))
    (when (or (< n (second ar)) (> n (third ar))) (error "sqldf: wrong number of arguments to function ~A()" uname))
    (cond
      ((string= uname "ABS") (%sq-num1 (lambda (x) (abs x))))
      ((string= uname "ROUND")
       (lambda (args) (let ((x (%sq-numify (first args))) (d (if (cdr args) (%sq-numify (second args)) 0)))
                        (and x d (%sq-round x d)))))
      ((string= uname "FLOOR") (%sq-num1 (lambda (x) (if (integerp x) x (float (floor x))))))
      ((member uname '("CEIL" "CEILING") :test #'string=) (%sq-num1 (lambda (x) (if (integerp x) x (float (ceiling x))))))
      ((string= uname "TRUNC") (%sq-num1 (lambda (x) (if (integerp x) x (float (truncate x))))))
      ((string= uname "SQRT") (%sq-num1 (lambda (x) (and (>= x 0) (sqrt (float x))))))
      ((string= uname "EXP") (%sq-num1 (lambda (x) (exp (float x)))))
      ((string= uname "LN") (%sq-num1 (lambda (x) (and (> x 0) (log (float x))))))
      ((string= uname "LOG10") (%sq-num1 (lambda (x) (%sq-logb x 10))))
      ((string= uname "LOG2") (%sq-num1 (lambda (x) (%sq-logb x 2))))
      ((string= uname "LOG")
       (if (= n 1)
           (%sq-num1 (lambda (x) (%sq-logb x 10)))
           (%sq-num2 (lambda (b x) (and (> b 0) (/= b 1) (%sq-logb x b))))))
      ((member uname '("POWER" "POW") :test #'string=)
       (%sq-num2 (lambda (a b) (if (and (< a 0) (/= b (ftruncate (float b)))) nil (expt (float a) b)))))
      ((string= uname "SIGN") (%sq-num1 (lambda (x) (cond ((> x 0) 1) ((< x 0) -1) (t 0)))))
      ((string= uname "MOD") (lambda (args) (%sq-arith :mod (first args) (second args))))
      ((string= uname "PI") (lambda (args) 3.141592653589793))
      ((string= uname "SIN") (%sq-num1 (lambda (x) (sin (float x)))))
      ((string= uname "COS") (%sq-num1 (lambda (x) (cos (float x)))))
      ((string= uname "TAN") (%sq-num1 (lambda (x) (tan (float x)))))
      ((string= uname "ASIN") (%sq-num1 (lambda (x) (and (<= -1 x 1) (asin (float x))))))
      ((string= uname "ACOS") (%sq-num1 (lambda (x) (and (<= -1 x 1) (acos (float x))))))
      ((string= uname "ATAN") (%sq-num1 (lambda (x) (atan (float x)))))
      ((string= uname "ATAN2") (%sq-num2 (lambda (y x) (atan (float y) (float x)))))
      ((string= uname "UPPER") (%sq-str1 #'string-upcase))
      ((string= uname "LOWER") (%sq-str1 #'string-downcase))
      ((string= uname "LENGTH") (%sq-str1 #'length))
      ((member uname '("SUBSTR" "SUBSTRING") :test #'string=)
       (lambda (args)
         (let ((s (%sq-text (first args))) (st (%sq-numify (second args))) (len (if (cddr args) (%sq-numify (third args)) nil)))
           (and s st (or (null (cddr args)) len)
                (%sq-substr s (values (truncate st)) (and len (values (truncate len))))))))
      ((string= uname "TRIM") (%sq-trimmer #'string-trim))
      ((string= uname "LTRIM") (%sq-trimmer #'string-left-trim))
      ((string= uname "RTRIM") (%sq-trimmer #'string-right-trim))
      ((string= uname "REPLACE")
       (lambda (args) (let ((s (%sq-text (first args))) (a (%sq-text (second args))) (b (%sq-text (third args))))
                        (and s a b (%sq-replace s a b)))))
      ((string= uname "INSTR")
       (lambda (args) (let ((s (%sq-text (first args))) (sub (%sq-text (second args))))
                        (and s sub (let ((p (search sub s))) (if p (+ p 1) 0))))))
      ((string= uname "CONCAT")
       (lambda (args) (apply #'concatenate 'string (mapcar (lambda (a) (or (%sq-text a) "")) args))))
      ((string= uname "COALESCE")
       (lambda (args) (let ((out nil)) (dolist (a args) (when (and (null out) (not (null a))) (setq out a))) out)))
      ((string= uname "IFNULL") (lambda (args) (if (null (first args)) (second args) (first args))))
      ((string= uname "NULLIF")
       (lambda (args) (let ((a (%sq-val (first args))) (b (%sq-val (second args))))
                        (if (and a b (= 0 (%sq-compare a b))) nil (first args)))))
      ((string= uname "IIF")
       (lambda (args) (if (eq (%sq-truth (first args)) :true) (second args) (third args))))
      ((string= uname "TYPEOF")
       (lambda (args) (let ((v (%sq-val (first args))))
                        (cond ((null v) "null") ((integerp v) "integer") ((realp v) "real") (t "text")))))
      ((string= uname "MIN")
       (lambda (args) (let ((vs (mapcar #'%sq-val args)))
                        (and (notany #'null vs) (reduce (lambda (a b) (if (< (%sq-compare b a) 0) b a)) vs)))))
      ((string= uname "MAX")
       (lambda (args) (let ((vs (mapcar #'%sq-val args)))
                        (and (notany #'null vs) (reduce (lambda (a b) (if (> (%sq-compare b a) 0) b a)) vs)))))
      (t (error "sqldf: no such function: ~A" uname)))))

;;; ---- joins --------------------------------------------------------------------------------------------------------------

(defun %sq-conjuncts (ast)
  (if (and (consp ast) (eq (first ast) :and))
      (append (%sq-conjuncts (second ast)) (%sq-conjuncts (third ast)))
      (list ast)))

(defun %sq-col-refs (x)
  "The column references (:col and :colidx nodes) of the expression X."
  (cond ((atom x) nil)
        ((not (keywordp (first x))) (let ((out nil)) (dolist (e x) (setq out (append out (%sq-col-refs e)))) out))
        ((or (eq (first x) :col) (eq (first x) :colidx)) (list x))
        ((member (first x) '(:subq :exists)) nil)
        ((eq (first x) :in-sub) (%sq-col-refs (second x)))
        (t (let ((out nil)) (dolist (e (cdr x)) (setq out (append out (%sq-col-refs e)))) out))))

(defun %sq-side (ast cdesc nleft)
  "Whether the expression AST reads only the left (:LEFT) or only the right (:RIGHT) columns of a join, else NIL."
  (let ((refs (%sq-col-refs ast)) (left nil) (right nil))
    (dolist (r refs)
      (let ((idx (if (eq (first r) :colidx) (second r) (%sq-resolve-col cdesc (second r) (third r)))))
        (cond ((null idx) (error "sqldf: no such column: ~A" (third r)))
              ((< idx nleft) (setq left t))
              (t (setq right t)))))
    (cond ((and left (not right)) :left) ((and right (not left)) :right) (t nil))))

(defun %sq-dummies (k) (loop for i from 0 below k collect (vector)))

(defun %sq-join (type lrel rrel on using)
  (let* ((nl (%sq-rel-n lrel)) (nr (%sq-rel-n rrel))
         (lcols (%sq-rel-cols lrel)) (rcols (%sq-rel-cols rrel)) (lw (length lcols)) (rw (length rcols))
         (ldata (%sq-rel-data lrel)) (rdata (%sq-rel-data rrel))
         (hidden-r (mapcar (lambda (u)
                             (or (%sq-find-col rrel nil u) (error "sqldf: no column ~A in the right table to join USING" u)))
                           using))
         (ccols (append lcols (loop for c in rcols for k from 0
                                    collect (if (member k hidden-r) (list (first c) (second c) t) c))))
         (cdesc (%sq-rel ccols nil 0))
         (conds (cond (using
                       (mapcar (lambda (u)
                                 (let ((li (%sq-find-col lrel nil u)) (ri (%sq-find-col rrel nil u)))
                                   (unless li (error "sqldf: no column ~A in the left table to join USING" u))
                                   (list :cmp :eq (list :colidx li) (list :colidx (+ lw ri)))))
                               using))
                      (on (%sq-conjuncts on))
                      (t nil)))
         (hk nil) (rest nil) (cands nil))
    ;; an equality between a left-only and a right-only expression is evaluated by hashing instead of a nested loop
    (dolist (cd conds)
      (if (and (null hk) (eq (first cd) :cmp) (eq (second cd) :eq))
          (let ((sa (%sq-side (third cd) cdesc lw)) (sb (%sq-side (fourth cd) cdesc lw)))
            (cond ((and (eq sa :left) (eq sb :right)) (setq hk (cons (third cd) (fourth cd))))
                  ((and (eq sa :right) (eq sb :left)) (setq hk (cons (fourth cd) (third cd))))
                  (t (setq rest (cons cd rest)))))
          (setq rest (cons cd rest))))
    (setq rest (reverse rest))
    (if hk
        (let ((fl (%sq-compile (car hk) (%sq-rel ccols (append ldata (%sq-dummies rw)) 0) nil nil))
              (fr (%sq-compile (cdr hk) (%sq-rel ccols (append (%sq-dummies lw) rdata) 0) nil nil))
              (table (make-hash-table :test 'equal)))
          (loop for j from 0 below nr
                do (let ((k (funcall fr j)))
                     (when k (let ((key (%sq-key k))) (setf (gethash key table) (cons j (gethash key table)))))))
          (loop for i from 0 below nl
                do (let ((k (funcall fl i)))
                     (when k (dolist (j (reverse (gethash (%sq-key k) table))) (setq cands (cons (cons i j) cands)))))))
        (loop for i from 0 below nl
              do (loop for j from 0 below nr do (setq cands (cons (cons i j) cands)))))
    (setq cands (reverse cands))
    (when rest
      (let* ((cv (coerce cands 'vector)) (nc (length cv))
             (crel (%sq-rel ccols
                            (append (mapcar (lambda (col) (map 'vector (lambda (p) (aref col (car p))) cv)) ldata)
                                    (mapcar (lambda (col) (map 'vector (lambda (p) (aref col (cdr p))) cv)) rdata))
                            nc))
             (pred (%sq-compile (reduce (lambda (a b) (list :and a b)) rest) crel nil nil))
             (keep nil))
        (dotimes (k nc) (when (eq (%sq-truth (funcall pred k)) :true) (setq keep (cons (aref cv k) keep))))
        (setq cands (reverse keep))))
    (when (eq type :left)
      (let ((out nil) (i 0))
        (dolist (p cands)
          (loop while (< i (car p)) do (setq out (cons (cons i nil) out) i (+ i 1)))
          (setq out (cons p out))
          (when (>= (car p) i) (setq i (+ (car p) 1))))
        (loop while (< i nl) do (setq out (cons (cons i nil) out) i (+ i 1)))
        (setq cands (reverse out))))
    (let* ((pv (coerce cands 'vector)))
      (%sq-rel ccols
               (append (mapcar (lambda (col) (map 'vector (lambda (p) (aref col (car p))) pv)) ldata)
                       (mapcar (lambda (col) (map 'vector (lambda (p) (and (cdr p) (aref col (cdr p)))) pv)) rdata))
               (length pv)))))

(defun %sq-eval-from (from)
  (cond ((eq (first from) :table)
         (%sq-df->rel (%sq-lookup-table (second from)) (or (third from) (second from))))
        ((eq (first from) :subquery)
         (%sq-result->rel (%sq-run-query (second from)) (or (third from) "subquery")))
        (t (%sq-join (second from) (%sq-eval-from (third from)) (%sq-eval-from (fourth from)) (fifth from) (sixth from)))))

;;; ---- running a SELECT ---------------------------------------------------------------------------------------------------

(defun %sq-expand-items (items rel)
  "The select list with every * replaced by the columns it stands for: a list of (ast alias text)."
  (let ((out nil))
    (dolist (it items)
      (if (eq (first it) :star)
          (let ((qual (second it)) (idx 0) (found nil))
            (dolist (c (%sq-rel-cols rel))
              (when (and (not (third c)) (or (null qual) (string-equal qual (first c))))
                (setq found t)
                (setq out (cons (list (list :colidx idx) nil (second c)) out)))
              (setq idx (+ idx 1)))
            (unless found
              (error (if qual "sqldf: no such table: ~A" "sqldf: SELECT * needs a FROM clause~*") qual)))
          (setq out (cons (list (second it) (third it) (fourth it)) out))))
    (reverse out)))

(defun %sq-item-name (item rel)
  (or (second item)
      (let ((ast (first item)))
        (cond ((eq (first ast) :colidx) (second (nth (second ast) (%sq-rel-cols rel))))
              ((eq (first ast) :col)
               (let ((idx (%sq-resolve-col rel (second ast) (third ast))))
                 (if idx (second (nth idx (%sq-rel-cols rel))) (third item))))
              (t (third item))))))

(defun %sq-compile-ordinal (e items rel grouped aliases)
  "Compile a GROUP BY / ORDER BY term: a whole number n stands for the n-th select item."
  (if (and (eq (first e) :lit) (integerp (second e)))
      (let ((k (second e)))
        (unless (<= 1 k (length items)) (error "sqldf: term ~D of GROUP BY / ORDER BY is out of range" k))
        (%sq-compile (first (nth (- k 1) items)) rel grouped nil))
      (%sq-compile e rel grouped aliases)))

(defun %sq-const-int (e)
  (let ((n (%sq-numify (funcall (%sq-compile e (%sq-rel nil nil 1) nil nil) 0))))
    (and n (values (truncate n)))))

(defun %sq-limit (rows limit offset)
  (let ((off (and offset (%sq-const-int offset))) (lim (and limit (%sq-const-int limit))))
    (when (and off (> off 0)) (setq rows (nthcdr off rows)))
    (if (and lim (>= lim 0)) (subseq rows 0 (min lim (length rows))) rows)))

(defun %sq-keys< (ka kb dirs nulls)
  (let ((res nil))
    (loop for x in ka for y in kb for d in dirs for nf in nulls
          do (let* ((x (%sq-val x)) (y (%sq-val y))
                    (c (cond ((and (null x) (null y)) 0)
                             ((or (null x) (null y))
                              (cond ((eq nf :first) (if (null x) -1 1))
                                    ((eq nf :last) (if (null x) 1 -1))
                                    (t (let ((base (if (null x) -1 1))) (if (eq d :desc) (- base) base)))))
                             (t (let ((base (%sq-compare x y))) (if (eq d :desc) (- base) base))))))
               (cond ((< c 0) (setq res :lt) (return))
                     ((> c 0) (setq res :gt) (return)))))
    (eq res :lt)))

(defun %sq-sort-records (recs dirs nulls)
  (stable-sort recs (lambda (a b) (%sq-keys< (cdr a) (cdr b) dirs nulls))))

(defun %sq-make-groups (group rows rel items alias-alist)
  (if (null group)
      (list rows)
      (let ((fns (mapcar (lambda (g) (%sq-compile-ordinal g items rel nil (cons nil alias-alist))) group))
            (table (make-hash-table :test 'equal)) (order nil))
        (dolist (i rows)
          (let* ((key (mapcar (lambda (f) (%sq-key (funcall f i))) fns)) (cell (gethash key table)))
            (if cell
                (setf (cdr cell) (cons i (cdr cell)))
                (let ((new (cons key (list i)))) (setf (gethash key table) new) (setq order (cons new order))))))
        (mapcar (lambda (g) (reverse (cdr g))) (reverse order)))))

(defun %sq-dedupe-rows (rows)
  (let ((h (make-hash-table :test 'equal)) (out nil))
    (dolist (r rows)
      (let ((k (mapcar #'%sq-key r))) (unless (gethash k h) (setf (gethash k h) t) (setq out (cons r out)))))
    (reverse out)))

(defun %sq-run-select (sel order limit offset)
  "Run the (:select ...) node SEL with the ORDER BY terms, LIMIT and OFFSET of its query; returns (names . rows)."
  (let* ((distinct (second sel)) (from (fourth sel)) (where (fifth sel)) (group (sixth sel)) (having (seventh sel))
         (rel (if from (%sq-eval-from from) (%sq-rel nil nil 1)))
         (items (%sq-expand-items (third sel) rel))
         (alias-alist (loop for it in items when (second it) collect (cons (second it) (first it))))
         (grouped (and (or group having
                           (some (lambda (it) (%sq-has-agg (first it))) items)
                           (some (lambda (tm) (%sq-has-agg (first tm))) order))
                       t))
         (rows (let ((idx (loop for i from 0 below (%sq-rel-n rel) collect i)))
                 (if where
                     (let ((f (%sq-compile where rel nil (cons nil alias-alist))))
                       (remove-if-not (lambda (i) (eq (%sq-truth (funcall f i)) :true)) idx))
                     idx)))
         (units (if grouped (%sq-make-groups group rows rel items alias-alist) rows)))
    (when having
      (let ((f (%sq-compile having rel t (cons nil alias-alist))))
        (setq units (remove-if-not (lambda (u) (eq (%sq-truth (funcall f u)) :true)) units))))
    (let* ((item-fns (mapcar (lambda (it) (%sq-compile (first it) rel grouped nil)) items))
           (key-fns (mapcar (lambda (tm) (%sq-compile-ordinal (first tm) items rel grouped (cons t alias-alist))) order))
           (names (mapcar (lambda (it) (%sq-item-name it rel)) items))
           (recs (mapcar (lambda (u) (cons (mapcar (lambda (f) (%sq-out (funcall f u))) item-fns)
                                           (mapcar (lambda (f) (funcall f u)) key-fns)))
                         units)))
      (when distinct
        (let ((h (make-hash-table :test 'equal)) (out nil))
          (dolist (r recs)
            (let ((k (mapcar #'%sq-key (car r)))) (unless (gethash k h) (setf (gethash k h) t) (setq out (cons r out)))))
          (setq recs (reverse out))))
      (when order (setq recs (%sq-sort-records recs (mapcar #'second order) (mapcar #'third order))))
      (cons names (%sq-limit (mapcar #'car recs) limit offset)))))

(defun %sq-order-rows (rows names order)
  "Sort the result ROWS of a compound query by ORDER BY terms that name result columns or give their positions."
  (let* ((idxs (mapcar (lambda (tm)
                         (let ((e (first tm)))
                           (cond ((and (eq (first e) :lit) (integerp (second e)) (<= 1 (second e) (length names))) (- (second e) 1))
                                 ((eq (first e) :col)
                                  (or (position (third e) names :test #'string-equal)
                                      (error "sqldf: no result column named ~A to ORDER BY" (third e))))
                                 (t (error "sqldf: ORDER BY of a compound query must name a result column or give its position")))))
                       order))
         (recs (mapcar (lambda (r) (cons r (mapcar (lambda (k) (nth k r)) idxs))) rows)))
    (mapcar #'car (%sq-sort-records recs (mapcar #'second order) (mapcar #'third order)))))

(defun %sq-run-body (body)
  (if (eq (first body) :select)
      (%sq-run-select body nil nil nil)
      (let* ((op (second body)) (l (%sq-run-body (third body))) (r (%sq-run-body (fourth body))))
        (unless (= (length (car l)) (length (car r)))
          (error "sqldf: the SELECTs of a compound query have different numbers of columns"))
        (cons (car l)
              (cond ((eq op :union-all) (append (cdr l) (cdr r)))
                    ((eq op :union) (%sq-dedupe-rows (append (cdr l) (cdr r))))
                    (t (let ((h (make-hash-table :test 'equal)))
                         (dolist (row (cdr r)) (setf (gethash (mapcar #'%sq-key row) h) t))
                         (%sq-dedupe-rows
                          (if (eq op :intersect)
                              (remove-if-not (lambda (row) (gethash (mapcar #'%sq-key row) h)) (cdr l))
                              (remove-if (lambda (row) (gethash (mapcar #'%sq-key row) h)) (cdr l)))))))))))

(defun %sq-run-query (q)
  "Run a (:query body order limit offset) node; returns (names . rows)."
  (let ((body (second q)) (order (third q)) (limit (fourth q)) (offset (fifth q)))
    (if (eq (first body) :select)
        (%sq-run-select body order limit offset)
        (let* ((res (%sq-run-body body)) (rows (cdr res)))
          (when order (setq rows (%sq-order-rows rows (car res) order)))
          (cons (car res) (%sq-limit rows limit offset))))))

;;; ---- the entry point ----------------------------------------------------------------------------------------------------

(defun %sq-parse (sql)
  (let ((*sq-sql* sql) (*sq-toks* (%sq-tokenize sql)) (*sq-pos* 0))
    (%sq-parse-statement)))

(defun %sq-run-statement (stmt)
  (dolist (cte (car stmt))
    (setq *sq-env* (cons (cons (car cte) (%sq-result->dframe (%sq-run-query (cdr cte)))) *sq-env*)))
  (%sq-result->dframe (%sq-run-query (cdr stmt))))

(defun sqldf (sql &key tables)
  "Run the SQL query SQL on data frames and return the result as a new data frame, as R's sqldf package does:
(sqldf \"SELECT * FROM iris WHERE Species = 'virginica' AND Petal.Length < 5\").
Each table named in FROM is the :tables entry of that name (an alist of (name . data-frame), or a plist), a WITH name, a variable of
that name (in any case) that holds a data frame, or a built-in dataset such as iris or mtcars.  SQL as in SQLite is understood:
SELECT [DISTINCT] with expressions, aliases and *; FROM with joins (JOIN, INNER, LEFT, CROSS, comma; ON or USING) and subqueries;
WHERE; GROUP BY, HAVING and the aggregates COUNT SUM TOTAL AVG MIN MAX GROUP_CONCAT MEDIAN STDDEV VARIANCE (also COUNT(DISTINCT x));
ORDER BY (names, aliases, positions, ASC/DESC, NULLS FIRST/LAST); LIMIT/OFFSET; UNION [ALL], INTERSECT, EXCEPT; WITH; CASE, CAST,
IN, BETWEEN, LIKE, IS NULL, EXISTS, scalar subqueries; and the functions ABS ROUND FLOOR CEIL SQRT EXP LN LOG POWER SIGN MOD UPPER
LOWER LENGTH SUBSTR TRIM REPLACE INSTR COALESCE IFNULL NULLIF IIF TYPEOF MIN MAX and more.  Missing values (NIL) are NULL.
Names are not case sensitive, and a name with dots (Petal.Length) is an ordinary column name; quote others with \"...\", `...` or [...].
Like SQLite, integer / integer is an integer division and a string is compared by its characters.
Subqueries cannot refer to columns of the query around them, and RIGHT/FULL joins and statements that change data are not supported."
  (unless (stringp sql) (error "sqldf: the query must be a string, not ~S" sql))
  (let* ((*sq-env* (%sq-normalise-tables tables))
         (stmt (%sq-parse sql)))
    (%sq-run-statement stmt)))
