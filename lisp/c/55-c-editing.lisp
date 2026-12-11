;;;; 55-c-editing.lisp -- the C Tool Kit: the syntax-directed commands of C mode.
;;;;
;;;; After the C editor mode of the Genera Tool Kit (and ported from Pascal mode): movement and deletion by statement,
;;;; expression and token; templates, with template items between horseshoes that the next keystroke replaces; completion
;;;; of reserved words and library functions; Electric C mode, which writes reserved words in lower case as they are typed;
;;;; Adjust Face and Case and Format Language Region.
;;;;
;;;; Keys (Genera's in brackets), as in Pascal mode:
;;;;   C-M-f C-M-b  forward/backward over a statement       C-M-k C-M-<backspace>  kill the statement after/before point
;;;;   C-c k  kill the statement on this line               C-c f C-c b  forward/backward over an expression
;;;;   C-c x C-c X  kill the expression after/before point  C-c t C-c T  kill the token after/before point
;;;;   C-c C-t  insert the template of the word before point [END], or a menu of the constructs valid here
;;;;   C-c C-q the constructs valid at point [c-HELP]         M-TAB  complete [COMPLETE]   C-c /  list completions [c-?]
;;;;   C-c ]  insert what closes the innermost open bracket [c-END]    C-M-n C-M-p  next/previous template item

(in-package :cl)

(defvar *c-reserved-word-case* :lower
  "How Electric C mode writes reserved words: :LOWER, or :LEAVE (as typed).  Identifiers are never changed: C is case-sensitive.")

(defun %c-reserved-case (b) (buf-local b 'c-reserved-case *c-reserved-word-case*))

;;; ---- statements, expressions and tokens ------------------------------------------------------------------------

(defparameter *c-statement-kinds* '(:expr :if :while :do :for :switch :compound :return :break :continue :goto :label :case :default :decl))

(defun %c-nodes (decls kinds)
  "Every node of DECLS whose kind is in KINDS, as (start end kind node)."
  (let ((acc nil))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (keywordp (car x)) (consp (cdr x)) (integerp (cadr x)) (consp (cddr x)) (integerp (caddr x)) (member (car x) kinds))
                   (push (list (cadr x) (caddr x) (car x) x) acc))
                 (dolist (y (if (keywordp (car x)) (cdr x) x)) (when (consp y) (walk y))))))
      (dolist (d decls) (walk d)))
    acc))

(defun c-statements (b) (%c-nodes (c-buffer-parse b) *c-statement-kinds*))

(defun %c-statement-forward-end (b off)
  (let* ((stmts (c-statements b)) (cur (%pascal-innermost (remove :compound stmts :key #'caddr) off)))
    (if cur (cadr cur)
        (let ((best nil))
          (dolist (s stmts) (when (and (> (car s) off) (or (null best) (< (car s) (car best)) (and (= (car s) (car best)) (> (cadr s) (cadr best))))) (setq best s)))
          (and best (cadr best))))))

(defun %c-statement-backward-start (b off)
  (let ((best nil))
    (dolist (s (c-statements b) (and best (car best)))
      (when (and (< (car s) off) (not (eq (caddr s) :compound)) (or (null best) (> (car s) (car best)) (and (= (car s) (car best)) (> (cadr s) (cadr best)))))
        (setq best s)))))

(defcmd c-forward-statement (ed arg)
  (with-b (b ed) (dotimes (i (%n arg)) (let ((e (%c-statement-forward-end b (point-offset b)))) (if e (%c-goto b e) (error "No more statements"))))))
(defcmd c-backward-statement (ed arg)
  (with-b (b ed) (dotimes (i (%n arg)) (let ((s (%c-statement-backward-start b (point-offset b)))) (if s (%c-goto b s) (error "No previous statement"))))))

(defun %c-check-balanced (b from to)
  "Refuse to delete a construct containing a syntax error."
  (dolist (e (nth-value 1 (c-buffer-parse b)))
    (when (and (c-error-start e) (not (c-error-warning-p e)) (<= (min from to) (c-error-start e)) (< (c-error-start e) (max from to)))
      (error "No balanced language construct to delete: ~A" (c-error-message e)))))

(defcmd c-kill-statement (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (e (%c-statement-forward-end b off)))
      (unless e (error "No balanced language construct to delete"))
      (%c-check-balanced b off e)
      (%pascal-kill-range ed b off e))))

(defcmd c-backward-kill-statement (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (s (%c-statement-backward-start b off)))
      (unless s (error "No balanced language construct to delete"))
      (%c-check-balanced b s off)
      (%pascal-kill-range ed b s off))))

(defcmd c-kill-statement-around (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (line-start (buf-offset b (point-line b) 0))
           (stmts (remove :compound (c-statements b) :key #'caddr))
           ;; the largest statement starting on this line at or after its indentation, else the innermost around point
           (s (or (let ((best nil))
                    (dolist (x stmts best)
                      (when (and (<= line-start (car x)) (<= (car x) (max off (+ line-start (%line-indentation (buf-current-line b)))))
                                 (or (null best) (> (cadr x) (cadr best))))
                        (setq best x))))
                  (%pascal-innermost stmts off))))
      (unless s (error "No statement here"))
      (%c-check-balanced b (car s) (cadr s))
      (%pascal-kill-range ed b (car s) (cadr s)))))

;;; expressions and tokens: character scanning

(defun %c-skip-blanks (s i)
  (loop (when (or (>= i (length s)) (not (member (char s i) '(#\Space #\Tab #\Newline)))) (return i)) (setq i (+ i 1))))

(defun %c-text-token-end (s i)
  "The end of the token starting at I in S (after blanks): an identifier, number, string, comment, template item or operator."
  (let ((i (%c-skip-blanks s i)) (n (length s)))
    (flet ((starts (str) (and (<= (+ i (length str)) n) (string= (subseq s i (+ i (length str))) str))))
      (cond ((>= i n) nil)
            ((%pascal-template-at s i))
            ((starts "/*") (let ((e (search "*/" s :start2 (+ i 2)))) (if e (+ e 2) n)))
            ((starts "//") (or (position #\Newline s :start i) n))
            ((digit-char-p (char s i))
             (loop (when (or (>= i n) (not (or (%cx-ident-char-p (char s i)) (char= (char s i) #\.)
                                               (and (member (char s i) '(#\+ #\-)) (member (char s (- i 1)) '(#\e #\E))))))
                     (return i))
                   (setq i (+ i 1))))
            ((%cx-ident-char-p (char s i)) (loop (when (or (>= i n) (not (%cx-ident-char-p (char s i)))) (return i)) (setq i (+ i 1))))
            ((member (char s i) '(#\" #\')) (%c-skip-quoted s (+ i 1) (char s i)))
            ((or (starts "<<=") (starts ">>=") (starts "...")) (+ i 3))
            ((some #'starts '("->" "++" "--" "<<" ">>" "<=" ">=" "==" "!=" "&&" "||" "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "##")) (+ i 2))
            (t (+ i 1))))))

(defun %c-group-end (s j)
  "The index after the bracket group that opens at J in S, or NIL if it is not closed."
  (let ((depth 0) (k j) (n (length s)))
    (loop
      (when (>= k n) (return nil))
      (let ((c (char s k)))
        (cond ((find c "([{") (setq depth (+ depth 1)))
              ((find c ")]}") (setq depth (- depth 1)) (when (= depth 0) (return (+ k 1))))
              ((member c '(#\" #\')) (setq k (- (%c-skip-quoted s (+ k 1) c) 1)))))
      (setq k (+ k 1)))))

(defun %c-group-start (s j)
  "The index of the bracket that opens the group closing at J in S."
  (let ((depth 0) (k j))
    (loop
      (when (< k 0) (return nil))
      (let ((c (char s k)))
        (cond ((find c ")]}") (setq depth (+ depth 1)))
              ((find c "([{") (setq depth (- depth 1)) (when (= depth 0) (return k)))))
      (setq k (- k 1)))))

(defun %c-expression-end (s i)
  "The end of the expression after I: a bracket group, or an operand with its calls, subscripts and member selections."
  (let* ((j (%c-skip-blanks s i)) (n (length s)))
    (cond ((>= j n) nil)
          ((find (char s j) "([{") (%c-group-end s j))
          ((find (char s j) ")]}") nil)
          (t (let ((e (%c-text-token-end s j)))
               (when (and e (or (%cx-ident-start-p (char s j)) (%pascal-template-at s j)))
                 (loop
                   (cond ((and (< e n) (find (char s e) "(["))
                          (let ((g (%c-group-end s e))) (if g (setq e g) (return))))
                         ((and (< (+ e 1) n) (char= (char s e) #\.) (%cx-ident-start-p (char s (+ e 1))))
                          (setq e (%c-text-token-end s (+ e 1))))
                         ((and (< (+ e 2) n) (char= (char s e) #\-) (char= (char s (+ e 1)) #\>) (%cx-ident-start-p (char s (+ e 2))))
                          (setq e (%c-text-token-end s (+ e 2))))
                         (t (return)))))
               e)))))

(defun %c-operand-start (s j)
  "The start of the operand whose last character is at J: names, calls, subscripts and member selections go together."
  (cond ((find (char s j) ")]")
         (let ((m (%c-group-start s j)))
           (when m
             (loop (when (and (> m 0) (%cx-ident-char-p (char s (- m 1)))) (setq m (- m 1))) (unless (and (> m 0) (%cx-ident-char-p (char s (- m 1)))) (return)))
             (%c-extend-left s m))))
        ((%cx-ident-char-p (char s j))
         (let ((m j))
           (loop (when (or (<= m 0) (not (%cx-ident-char-p (char s (- m 1))))) (return)) (setq m (- m 1)))
           (%c-extend-left s m)))
        (t j)))

(defun %c-extend-left (s m)
  "M, the start of an operand, moved back over a `.' or `->' selection and what it selects from."
  (cond ((and (>= m 2) (char= (char s (- m 1)) #\.) (or (%cx-ident-char-p (char s (- m 2))) (find (char s (- m 2)) ")]")))
         (or (%c-operand-start s (- m 2)) m))
        ((and (>= m 3) (char= (char s (- m 1)) #\>) (char= (char s (- m 2)) #\-) (or (%cx-ident-char-p (char s (- m 3))) (find (char s (- m 3)) ")]")))
         (or (%c-operand-start s (- m 3)) m))
        ((and (> m 0) (char= (char s (- m 1)) #\]))
         (or (%c-operand-start s (- m 1)) m))
        (t m)))

(defun %c-expression-start (s i)
  (let ((j (- i 1)))
    (loop (when (or (< j 0) (not (member (char s j) '(#\Space #\Tab #\Newline)))) (return)) (setq j (- j 1)))
    (cond ((< j 0) nil)
          ((find (char s j) "([{") nil)
          ((find (char s j) "}") (%c-group-start s j))
          (t (%c-operand-start s j)))))

(defcmd c-forward-expression (ed arg)
  (with-b (b ed) (dotimes (i (%n arg)) (let ((e (%c-expression-end (buffer-string b) (point-offset b)))) (if e (%c-goto b e) (error "No balanced expression after point"))))))
(defcmd c-backward-expression (ed arg)
  (with-b (b ed) (dotimes (i (%n arg)) (let ((s (%c-expression-start (buffer-string b) (point-offset b)))) (if s (%c-goto b s) (error "No balanced expression before point"))))))
(defcmd c-kill-expression (ed arg)
  (with-b (b ed) (let* ((off (point-offset b)) (e (%c-expression-end (buffer-string b) off)))
                   (unless e (error "No balanced language construct to delete"))
                   (%pascal-kill-range ed b off e))))
(defcmd c-backward-kill-expression (ed arg)
  (with-b (b ed) (let* ((off (point-offset b)) (s (%c-expression-start (buffer-string b) off)))
                   (unless s (error "No balanced language construct to delete"))
                   (%pascal-kill-range ed b s off))))
(defcmd c-kill-token (ed arg)
  (with-b (b ed) (let* ((off (point-offset b)) (e (%c-text-token-end (buffer-string b) off)))
                   (unless e (error "No token after point"))
                   (%pascal-kill-range ed b off e))))
(defcmd c-backward-kill-token (ed arg)
  (with-b (b ed)
    (let* ((s (buffer-string b)) (off (point-offset b)) (j (- off 1)))
      (loop (when (or (< j 0) (not (member (char s j) '(#\Space #\Tab #\Newline)))) (return)) (setq j (- j 1)))
      (when (< j 0) (error "No token before point"))
      (let ((start (cond ((%cx-ident-char-p (char s j))
                          (loop (when (or (<= j 0) (not (%cx-ident-char-p (char s (- j 1))))) (return j)) (setq j (- j 1))))
                         ((and (>= j 1) (let ((e (%c-text-token-end s (- j 1)))) (and e (= e (+ j 1)) (not (find (char s (- j 1)) " 	")))))
                          (- j 1))
                         (t j))))
        (%pascal-kill-range ed b start off)))))

;;; ---- templates -------------------------------------------------------------------------------------------------

(defun %c-tpl (s)
  "S with <x> written as the template item ⊂x⊃, ~% as a newline and ~> as one level of indentation."
  (let ((out (make-string-output-stream)) (i 0) (n (length s)))
    (loop (when (>= i n) (return))
          (let ((c (char s i)))
            (cond ((char= c #\<) (write-string +template-open-string+ out) (setq i (+ i 1)))
                  ((char= c #\>) (write-string +template-close-string+ out) (setq i (+ i 1)))
                  ((and (char= c #\~) (< (+ i 1) n) (char= (char s (+ i 1)) #\%)) (write-char #\Newline out) (setq i (+ i 2)))
                  ((and (char= c #\~) (< (+ i 1) n) (char= (char s (+ i 1)) #\>)) (write-string (make-string *c-indent* :initial-element #\Space) out) (setq i (+ i 2)))
                  (t (write-char c out) (setq i (+ i 1))))))
    (get-output-stream-string out)))

(defparameter *c-templates*
  ;; (keyword label context template): <item> marks template items, ~% a newline, ~> an indent; CONTEXT :STATEMENT, :DECLARATION or :BOTH
  '(("if" "if statement" :statement "if (<expression>)~%~><statement>~%<[ else statement ]>")
    ("else" "else clause" :statement "else~%~><statement>")
    ("while" "while statement" :statement "while (<expression>)~%~><statement>")
    ("do" "do statement" :statement "do~%~><statement>~%while (<expression>);")
    ("for" "for statement" :statement "for (<initialization>; <condition>; <step>)~%~><statement>")
    ("switch" "switch statement" :statement "switch (<expression>) {~%case <constant>:~%~><statement>~%~>break;~%<{ case label }>default:~%~><statement>~%}")
    ("case" "case label" :statement "case <constant>:~%~><statement>~%~>break;")
    ("default" "default label" :statement "default:~%~><statement>")
    ("return" "return statement" :statement "return<[ expression ]>;")
    ("break" "break statement" :statement "break;")
    ("continue" "continue statement" :statement "continue;")
    ("goto" "goto statement" :statement "goto <label>;")
    (nil "compound statement" :statement "{~%~><statement>~%}")
    (nil "expression statement" :statement "<expression>;")
    ("function" "function definition" :declaration "<type> <identifier>(<[ parameter list ]>)~%{~%~><statement>~%}")
    ("typedef" "typedef" :declaration "typedef <type> <identifier>;")
    ("struct" "struct declaration" :both "struct <[ tag ]> {~%~><type> <member>;~%<{ member declaration }>};")
    ("union" "union declaration" :both "union <[ tag ]> {~%~><type> <member>;~%<{ member declaration }>};")
    ("enum" "enum declaration" :both "enum <[ tag ]> { <enumerator> <{, enumerator}> };")
    ("include" "#include" :declaration "#include \"<file>\"")
    ("define" "#define" :declaration "#define <name> <replacement>")
    ("int" "int declaration" :both "int <identifier><[ = initializer ]>;")
    ("char" "char declaration" :both "char <identifier><[ = initializer ]>;")
    ("short" "short declaration" :both "short <identifier><[ = initializer ]>;")
    ("long" "long declaration" :both "long <identifier><[ = initializer ]>;")
    ("float" "float declaration" :both "float <identifier><[ = initializer ]>;")
    ("double" "double declaration" :both "double <identifier><[ = initializer ]>;")
    ("unsigned" "unsigned declaration" :both "unsigned <identifier><[ = initializer ]>;")))

(defparameter *c-template-refinements*
  ;; item (without its horseshoes) -> replacements; :statement :declaration stand for menus of templates
  '(("statement" :statement)
    ("[ else statement ]" "else~%~><statement>")
    ("[ expression ]" " <expression>")
    ("initialization" "<expression>") ("condition" "<expression>") ("step" "<expression>")
    ("{ case label }" "case <constant>:~%~><statement>~%~>break;~%<{ case label }>")
    ("{, enumerator}" ", <enumerator> <{, enumerator}>")
    ("{, identifier}" ", <identifier> <{, identifier}>")
    ("{ member declaration }" "<type> <member>;~%<{ member declaration }>")
    ("[ parameter list ]" "<type> <identifier><{, parameter}>")
    ("{, parameter}" ", <type> <identifier><{, parameter}>")
    ("[ = initializer ]" " = <expression>")
    ("[ tag ]" "<tag>")
    ("type" "int" "char" "short" "long" "float" "double" "unsigned" "void" "struct <tag>" "<typedef name>")))

(defun %c-insert-template (b text)
  "Insert the template TEXT at point, indenting its lines to point's column; point goes to its first item."
  (let* ((col (display-col (buf-current-line b) (point-col b)))
         (lines (%split-string (%c-tpl text) #\Newline))
         (start (point-offset b))
         (body (%join-strings (cons (car lines) (mapcar (lambda (l) (%string-concat (make-string col :initial-element #\Space) l)) (cdr lines)))
                              (string #\Newline))))
    (buf-insert b body)
    (let ((item (search +template-open-string+ (buffer-string b) :start2 start)))
      (when (and item (< item (+ start (length body)))) (%c-goto b item)))))

(defun %c-template-menu (ed title templates)
  "Offer TEMPLATES ((label . text) ...) as possibilities; choosing one inserts it where point was."
  (let* ((b (ed-buffer ed)) (off (point-offset b)))
    (ed-set-possibilities ed title
                          (mapcar (lambda (tp)
                                    (make-possibility (car tp)
                                                      (lambda (e) (ed-switch-to-buffer e b) (%c-goto b off)
                                                        (let ((it (%pascal-template-at (buf-current-line b) (point-col b))))
                                                          (when it (buf-delete b (point-line b) (point-col b) (point-line b) it)))
                                                        (%c-insert-template b (cdr tp)))))
                                  templates)
                          :go nil)))

(defun %c-templates-for (context)
  (mapcar (lambda (tp) (cons (cadr tp) (cadddr tp)))
          (remove-if-not (lambda (tp) (or (eq (caddr tp) context) (eq (caddr tp) :both))) *c-templates*)))

(defun %c-context (b off)
  "Whether OFF is inside a function body (:statement) or outside every function (:declaration)."
  (if (find-if (lambda (d) (and (eq (car d) :function)
                                (let ((body (cnode-arg d 3))) (and body (< (cnode-start body) off) (< off (cnode-end body))))))
               (c-buffer-parse b))
      :statement
      :declaration))

(defun %c-word-before (b)
  "(values word start-col) of the identifier ending at (or just before) point on its line."
  (let* ((text (buf-current-line b)) (c (point-col b)) (e c))
    (loop (when (or (<= e 0) (not (member (char text (- e 1)) '(#\Space #\Tab)))) (return)) (setq e (- e 1)))
    (let ((s e))
      (loop (when (or (<= s 0) (not (%cx-ident-char-p (char text (- s 1))))) (return)) (setq s (- s 1)))
      (if (> e s) (values (subseq text s e) s) (values nil nil)))))

(defcmd c-insert-template (ed arg)
  ;; END: the template of the keyword before point; or a menu of the constructs valid here
  (with-b (b ed)
    (multiple-value-bind (word col) (%c-word-before b)
      (let ((tp (and word (find word *c-templates* :key #'car :test #'equal))))
        (if tp
            (progn (buf-delete b (point-line b) col (point-line b) (point-col b))
                   (buf-goto b (point-line b) col)
                   (%c-insert-template b (cadddr tp)))
            (run-editor-command ed 'c-construct-help arg))))))

(defcmd c-construct-help (ed arg)
  ;; c-HELP: the language constructs valid at point
  (with-b (b ed)
    (let ((ctx (%c-context b (point-offset b))))
      (%c-template-menu ed (format nil "~(~A~) templates (RET inserts)" ctx) (%c-templates-for ctx)))))

(defun %c-completion-words ()
  "The reserved words and the library functions and variables that completion offers."
  (let ((acc nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k acc)) *c-keyword-table*)
    (maphash (lambda (k v) (declare (ignore v)) (unless (%string-starts-with-p k "__") (push k acc))) *c-library*)
    (maphash (lambda (k v) (declare (ignore v)) (push k acc)) *c-library-variables*)
    (dolist (w *c-mode-constants*) (push w acc))
    (sort (remove-duplicates acc :test #'string=) #'string<)))

(defun %c-completions (word)
  (remove-if-not (lambda (w) (%string-starts-with-p w word)) (%c-completion-words)))

(defcmd c-complete (ed arg)
  ;; COMPLETE: refine the template item at point, or complete the reserved word or library name before point
  (with-b (b ed)
    (multiple-value-bind (s e item) (%pascal-item-at-point b)
      (if s
          (let ((ref (cdr (assoc (string-trim " " item) *c-template-refinements* :test #'string=))))
            (cond ((null ref) (ed-message* ed "No completion for ~A~A~A" +template-open-string+ item +template-close-string+))
                  ((and (null (cdr ref)) (stringp (car ref)))
                   (buf-delete b (point-line b) s (point-line b) e) (buf-goto b (point-line b) s)
                   (%c-insert-template b (car ref)))
                  (t (buf-goto b (point-line b) s)
                     (%c-template-menu ed (format nil "completions of ~A" item)
                                       (apply #'append (mapcar (lambda (r) (if (keywordp r) (%c-templates-for r) (list (cons (%c-tpl r) r)))) ref))))))
          (multiple-value-bind (word col) (%c-word-before b)
            (unless (and word (= (+ col (length word)) (point-col b))) (error "Nothing to complete here"))
            (let ((cands (%c-completions word)))
              (cond ((null cands) (ed-message* ed "No completions of ~A" word))
                    ((null (cdr cands))
                     (buf-delete b (point-line b) col (point-line b) (point-col b))
                     (buf-goto b (point-line b) col)
                     (buf-insert b (car cands)))
                    (t (let ((common (reduce (lambda (a c) (subseq a 0 (or (mismatch a c) (length a)))) cands)))
                         (when (> (length common) (length word)) (buf-insert b (subseq common (length word))))
                         (ed-message* ed "Possible completions: ~{~A~^ ~}" cands))))))))))

(defcmd c-list-completions (ed arg)
  ;; c-?: the reserved words and library names that complete the name before point
  (with-b (b ed)
    (let* ((word (or (%c-word-before b) "")) (cands (%c-completions word)))
      (if cands (ed-message* ed "~{~A~^ ~}" cands) (ed-message* ed "Nothing starts with ~A" word)))))

(defcmd c-close-construct (ed arg)
  ;; c-END: insert what closes the innermost bracket open before point
  (with-b (b ed)
    (let ((stack nil) (pl (point-line b)) (pc (point-col b)))
      (dotimes (l (+ pl 1))
        (unless (%c-directive-line-p b l)
          (let ((code (%c-line-code b l)))
            (dotimes (k (if (= l pl) (min pc (length code)) (length code)))
              (let ((c (char code k)))
                (cond ((char= c #\() (push #\) stack)) ((char= c #\[) (push #\] stack)) ((char= c #\{) (push #\} stack))
                      ((find c ")]}") (pop stack))))))))
      (if (null stack)
          (ed-message* ed "No open bracket before point")
          (let ((closer (car stack)))
            (if (char= closer #\})
                (progn (unless (= (%line-indentation (buf-current-line b)) (length (buf-current-line b)))
                         (buf-insert b (string #\Newline)))
                       (buf-insert b "}")
                       (c-indent-line b (point-line b)))
                (buf-insert b (string closer))))))))

;;; ---- Electric C mode -----------------------------------------------------------------------------------------------

(defun %c-electric-p (b) (and (%c-buffer-p b) (member 'electric (buffer-minor-modes b)) t))

(defcmd electric-c-mode (ed arg)
  (with-b (b ed)
    (unless (%c-buffer-p b) (error "Electric C mode is available only in C buffers"))
    (if (member 'electric (buffer-minor-modes b))
        (progn (setf (buffer-minor-modes b) (remove 'electric (buffer-minor-modes b))) (ed-message* ed "Electric C mode off"))
        (progn (push 'electric (buffer-minor-modes b)) (ed-message* ed "Electric C mode on")))))

(defun %c-recase-word (b line start end)
  "Write the reserved word at START..END of LINE in lower case, if it is one that is typed in another case."
  (let* ((text (buf-line b line)) (word (subseq text start end)) (lower (string-downcase word)))
    (when (and (eq (%c-reserved-case b) :lower) (not (string= word lower)) (gethash lower *c-keyword-table*))
      (let ((pl (point-line b)) (pc (point-col b)))
        (buf-delete b line start line end)
        (buf-goto b line start)
        (buf-insert b lower)
        (buf-goto b pl pc)
        t))))

(defun %c-class-at (b line col)
  (let ((sp (find-if (lambda (s) (and (<= (car s) col) (< col (cadr s))))
                     (c-line-syntax (buf-line b line) (%syntax-state-at b line #'c-line-syntax)))))
    (and sp (caddr sp))))

(defun %c-electric-after-insert (ed c)
  "Electric C mode: when a character that ends a word is typed, put the word in lower case if it is a reserved word."
  (let ((b (ed-buffer ed)))
    (when (and (%c-electric-p b) (< c 128) (not (%cx-ident-char-p (code-char c))))
      (let* ((line (point-line b)) (text (buf-line b line)) (end (- (point-col b) 1)) (start end))
        (loop (when (or (<= start 0) (not (%cx-ident-char-p (char text (- start 1))))) (return)) (setq start (- start 1)))
        (when (and (> end start) (%cx-ident-start-p (char text start)) (not (member (%c-class-at b line start) '(:comment :string))))
          (%c-recase-word b line start end))))))

(defun %c-electric-word-before (ed)
  "In Electric C mode, give the word just before point its case (when a line is ended)."
  (let ((b (ed-buffer ed)))
    (when (and (%c-electric-p b) (> (point-col b) 0))
      (let* ((line (point-line b)) (text (buf-line b line)) (end (point-col b)) (start end))
        (loop (when (or (<= start 0) (not (%cx-ident-char-p (char text (- start 1))))) (return)) (setq start (- start 1)))
        (when (and (> end start) (%cx-ident-start-p (char text start)) (not (member (%c-class-at b line start) '(:comment :string))))
          (%c-recase-word b line start end))))))

(defcmd c-newline (ed arg)
  (%c-electric-word-before ed)
  (with-b (b ed) (dotimes (i (%n arg)) (buf-insert b (string #\Newline)))))

(let ((after (get 'c-mode 'after-self-insert)))
  (setf (get 'c-mode 'after-self-insert) (lambda (ed c) (funcall after ed c) (%c-electric-after-insert ed c))
        (get 'c-mode 'before-self-insert) #'%pascal-before-insert))

(%c-chain adjust-face-and-case (ed arg)
  (let ((b (ed-buffer ed)))
    (ed-read-string ed (format nil "Case of reserved words (lower, leave) [~(~A~)]: " (%c-reserved-case b))
                    (lambda (s)
                      (let ((k (find (string-upcase (string-trim " " s)) '(:lower :leave) :key #'symbol-name :test #'string=)))
                        (cond ((string= (string-trim " " s) "") nil)
                              (k (setf (buf-local b 'c-reserved-case) k))
                              (t (error "Choose lower or leave: C is case-sensitive, so reserved words cannot be written in any other case")))
                        (ed-message* ed "Reserved words ~(~A~); identifiers and comments are never changed. Format Language Region applies it"
                                     (%c-reserved-case b)))))))

(%c-chain format-language-region (ed arg)
  (with-b (b ed)
    (multiple-value-bind (s e)
        (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
          (if l1 (values (buf-offset b l1 c1) (buf-offset b l2 c2))
              (let ((d (%c-definition-at b (point-offset b))))
                (if d (values (cnode-start d) (cnode-end d)) (values 0 (length (buffer-string b)))))))
      (let ((p1 (buf-pos-of-offset b s)) (p2 (buf-pos-of-offset b e)) (n 0))
        (unless arg                     ; with an argument, remove the formatting: there is none to remove in a terminal
          (do ((l (car p1) (+ l 1))) ((> l (car p2)))
            (let* ((text (buf-line b l)) (i 0) (len (length text)))
              (loop
                (when (>= i len) (return))
                (if (%cx-ident-start-p (char text i))
                    (let ((j i))
                      (loop (when (or (>= j len) (not (%cx-ident-char-p (char text j)))) (return)) (setq j (+ j 1)))
                      (when (and (or (> l (car p1)) (>= i (cdr p1))) (or (< l (car p2)) (< i (cdr p2)))
                                 (not (member (%c-class-at b l i) '(:comment :string))))
                        (when (%c-recase-word b l i j) (setq n (+ n 1))))
                      (setq i j))
                    (setq i (+ i 1)))))))
        (ed-message* ed "~:[Put~;Left alone~] ~D reserved word~:P in lower case" arg n)))))

(%c-chain reparse-attribute-list (ed arg)
  (with-b (b ed) (ed-message* ed "Mode C, package ~A" (%c-buffer-package b))))

;;; ---- keys ---------------------------------------------------------------------------------------------------------

(dolist (k '(("<return>" c-newline)
             ("C-M-f" c-forward-statement) ("C-M-b" c-backward-statement)
             ("C-M-k" c-kill-statement) ("C-M-<backspace>" c-backward-kill-statement) ("C-c k" c-kill-statement-around)
             ("C-c f" c-forward-expression) ("C-c b" c-backward-expression)
             ("C-c x" c-kill-expression) ("C-c X" c-backward-kill-expression)
             ("C-c t" c-kill-token) ("C-c T" c-backward-kill-token)
             ("C-c C-t" c-insert-template) ("C-c C-q" c-construct-help) ("M-<tab>" c-complete)
             ("C-c /" c-list-completions) ("C-c ]" c-close-construct)
             ("C-M-n" pascal-next-template-item) ("C-M-p" pascal-previous-template-item)))
  (define-key *c-mode-map* (car k) (cadr k)))
