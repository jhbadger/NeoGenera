;;;; 50-c-editor.lisp -- the C Tool Kit: C mode in the editor.
;;;;
;;;; C mode, after the C editor mode of the Genera Tool Kit, colours reserved words, preprocessor directives,
;;;; comments, strings and the names of the functions being defined; indents by the nesting of braces (case labels
;;;; at the level of their switch, the body of an if, for, while or else without braces one level in, continued
;;;; argument lists under their parenthesis); reindents a line when a "{", "}" or ":" that begins it is typed; shows
;;;; the bracket matching the one at point; moves over function definitions using the parser; steps through syntax
;;;; errors; and compiles the function at point, the region or the buffer into the running world, incrementally.
;;;;
;;;; Keys (Genera's in brackets):
;;;;   TAB      indent the line (or the region)            C-j  end the line and indent the next   [LINE]
;;;;   C-M-a C-M-e  start/end of the function definition     C-M-h  mark the definition
;;;;   C-c C-c  compile the definition at point, or the region   [c-sh-C]
;;;;   C-c C-b  compile the buffer           C-c C-e  compile the buffer and run main
;;;;   C-c C-x  run main                     C-c C-w  edit compiler warnings (then C-.)
;;;;   C-c C-n C-c C-p  next/previous syntax error [c-sh-N c-sh-P]

(in-package :cl)

(defvar *c-mode-map* (make-keymap "c"))
(defvar *c-indent* 4 "Columns per level of indentation in C mode.")

(setf (get 'c-mode 'mode-keymap) *c-mode-map*
      (get 'c-mode 'mode-name) "C")

(dolist (suffix '(".c" ".h"))
  (unless (assoc suffix *auto-mode-alist* :test #'string=) (push (cons suffix 'c-mode) *auto-mode-alist*)))

(defun %c-buffer-p (b) (eq (buffer-mode b) 'c-mode))
(defun %c-buffer-source (b) (or (buffer-file b) (buffer-name b)))

;;; ---- the buffer's attributes ------------------------------------------------------------------------------

(defun c-buffer-attributes (b) (c-file-attributes (if (> (buf-nlines b) 0) (buf-line b 0) "")))
(defun %c-buffer-package (b) (%c-file-package (%c-buffer-source b) (c-buffer-attributes b)))

(defun %c-set-attributes (b &key (package (%c-buffer-package b)))
  "Write (or rewrite) the attribute list, a comment, on the first line of B."
  (let ((line (format nil "/* -*- Mode: C; Package: ~A -*- */" package)) (l (point-line b)) (c (point-col b)))
    (if (and (> (buf-nlines b) 0) (search "-*-" (buf-line b 0)))
        (progn (buf-delete b 0 0 0 (length (buf-line b 0))) (buf-goto b 0 0) (buf-insert b line))
        (progn (buf-goto b 0 0) (buf-insert b (format nil "~A~%" line)) (setq l (+ l 1))))
    (buf-goto b (min l (- (buf-nlines b) 1)) (min c (length (buf-line b (min l (- (buf-nlines b) 1))))))
    line))

;;; ---- colouring -------------------------------------------------------------------------------------------------

(defun %c-skip-quoted (line i q)
  "The index after the string or character constant whose text continues at I in LINE (closing quote Q)."
  (let ((n (length line)))
    (loop (cond ((>= i n) (return n))
                ((char= (char line i) #\\) (setq i (+ i 2)))
                ((char= (char line i) q) (return (+ i 1)))
                (t (setq i (+ i 1)))))))

(defparameter *c-mode-constants* '("NULL" "EOF" "true" "false" "stdin" "stdout" "stderr" "errno"))

(defun c-line-syntax (line state)
  "Syntax spans of one line of C: (values spans end-state).  A span is (start end class), CLASS one of :COMMENT
:STRING :BUILTIN (reserved words and preprocessor directives) :KEYWORD (functions of the C library) :DEFNAME (the
name of a function being defined, or of a macro) :CONSTANT (NULL, EOF, true, false, numbers).  STATE is NIL or :BLOCK
(inside a /* */ comment)."
  (let* ((i 0) (n (length line)) (spans nil) (start 0)
         (first (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line))
         (directive (and (null state) first (char= (char line first) #\#)))
         (defname-pending (and (null state) first (= first 0) (not directive))) (macro-name nil))
    (loop
      (when (>= i n) (return))
      (cond
        ((eq state :block)
         (let ((e (search "*/" line :start2 i)))
           (push (list start (if e (+ e 2) n) :comment) spans)
           (setq i (if e (+ e 2) n) state (if e nil :block))))
        (t
         (let ((c (char line i)))
           (cond
             ((and (char= c #\/) (< (+ i 1) n) (char= (char line (+ i 1)) #\*)) (setq state :block start i i (+ i 2)))
             ((and (char= c #\/) (< (+ i 1) n) (char= (char line (+ i 1)) #\/)) (push (list i n :comment) spans) (setq i n))
             ((or (char= c #\") (char= c #\'))
              (let ((j (%c-skip-quoted line (+ i 1) c))) (push (list i j :string) spans) (setq i j)))
             ((and directive (char= c #\#))
              (let ((j (+ i 1)))
                (loop (when (or (>= j n) (not (member (char line j) '(#\Space #\Tab)))) (return)) (setq j (+ j 1)))
                (loop (when (or (>= j n) (not (alpha-char-p (char line j)))) (return)) (setq j (+ j 1)))
                (push (list i j :builtin) spans)
                (when (search "define" line :start2 i :end2 j) (setq macro-name t))
                (when (search "include" line :start2 i :end2 j)
                  (let ((lt (position #\< line :start j)) (gt (position #\> line :start j)))
                    (when (and lt gt (< lt gt)) (push (list lt (+ gt 1) :string) spans) (setq j (+ gt 1)))))
                (setq i j)))
             ((%pascal-template-at line i)
              (let ((e (%pascal-template-at line i))) (push (list i e :constant) spans) (setq i e)))
             ((%cx-ident-start-p c)
              (let ((j i))
                (loop (when (or (>= j n) (not (%cx-ident-char-p (char line j)))) (return)) (setq j (+ j 1)))
                (let* ((w (subseq line i j)) (k (position-if-not (lambda (ch) (member ch '(#\Space #\Tab))) line :start j))
                       (call (and k (char= (char line k) #\())))
                  (cond (macro-name (push (list i j :defname) spans) (setq macro-name nil))
                        ((gethash w *c-keyword-table*) (push (list i j :builtin) spans))
                        ((member w *c-mode-constants* :test #'string=) (push (list i j :constant) spans))
                        ((and call defname-pending) (push (list i j :defname) spans) (setq defname-pending nil))
                        ((and call (gethash w *c-library*)) (push (list i j :keyword) spans))))
                (setq i j)))
             ((digit-char-p c)
              (let ((j i)) (loop (when (or (>= j n) (not (or (alphanumericp (char line j)) (char= (char line j) #\.)))) (return)) (setq j (+ j 1)))
                (push (list i j :constant) spans) (setq i j)))
             (t (when (char= c #\;) (setq defname-pending nil)) (setq i (+ i 1))))))))
    (values (nreverse spans) state)))

(setf (get 'c-mode 'line-syntax) #'c-line-syntax)

;;; ---- code characters (outside comments and strings) --------------------------------------------------------------

(defun %c-line-code (b line)
  "The text of LINE of B with comments and strings blanked out (strings keep their quotes)."
  (let* ((text (copy-seq (buf-line b line))) (spans (c-line-syntax text (%syntax-state-at b line #'c-line-syntax))))
    (dolist (s spans text)
      (when (member (caddr s) '(:comment :string))
        (loop for k from (car s) below (min (cadr s) (length text))
              do (unless (and (eq (caddr s) :string) (or (= k (car s)) (= k (- (cadr s) 1)))) (setf (char text k) #\Space)))))))

(defun %c-trimmed (s) (string-trim '(#\Space #\Tab) s))

(defun %c-directive-line-p (b line)
  (let ((s (%c-trimmed (buf-line b line)))) (and (> (length s) 0) (char= (char s 0) #\#))))

(defun %c-nesting-at (b line)
  "The open brackets before LINE: a list of (char line col) for each unclosed ( [ or {, innermost first."
  (let ((stack nil))
    (dotimes (l line stack)
      (unless (%c-directive-line-p b l)
        (let ((code (%c-line-code b l)))
          (dotimes (k (length code))
            (let ((c (char code k)))
              (cond ((find c "([{") (push (list c l k) stack))
                    ((find c ")]}") (when stack (pop stack)))))))))))

(defun %c-prev-code-line (b line)
  (let ((l (- line 1)))
    (loop (when (< l 0) (return nil))
          (let ((s (%c-trimmed (%c-line-code b l))))
            (when (and (> (length s) 0) (not (%c-directive-line-p b l))) (return l)))
          (setq l (- l 1)))))

(defun %c-starts-with-word (s word)
  (and (>= (length s) (length word)) (string= s word :end1 (length word))
       (or (= (length s) (length word)) (not (%cx-ident-char-p (char s (length word)))))))

(defun %c-body-pending-p (s)
  "True when the code line S (trimmed) is an if, for, while or else (or do) whose statement is on the next line."
  (let ((n (length s)))
    (and (> n 0)
         (or (and (or (%c-starts-with-word s "if") (%c-starts-with-word s "for") (%c-starts-with-word s "while")
                      (%c-starts-with-word s "else if") (and (%c-starts-with-word s "}") (search "else if" s)))
                  (char= (char s (- n 1)) #\)))
             (string= s "else") (string= s "do") (string= s "} else")))))

(defun c-indent-for-line (b line)
  "The column LINE of buffer B should be indented to."
  (let* ((text (%c-trimmed (buf-line b line))) (state (%syntax-state-at b line #'c-line-syntax)))
    (cond
      ((and (> (length text) 0) (char= (char text 0) #\#)) 0)
      ((eq state :block)
       ;; inside a comment: keep the comment's own alignment
       (let ((l (- line 1))) (loop (when (or (< l 0) (search "/*" (buf-line b l))) (return)) (setq l (- l 1)))
         (if (< l 0) 0 (+ 1 (or (search "/*" (buf-line b l)) 0)))))
      (t
       (let* ((stack (%c-nesting-at b line)) (top (car stack))
              (code (%c-trimmed (%c-line-code b line)))
              (prev (%c-prev-code-line b line))
              (pcode (and prev (%c-trimmed (%c-line-code b prev)))))
         (cond
           ;; inside ( or [: under the first argument
           ((and top (member (car top) '(#\( #\[)))
            (let* ((ltext (buf-line b (cadr top))) (k (position-if-not (lambda (c) (member c '(#\Space #\Tab))) ltext :start (+ (caddr top) 1))))
              (if (and k (< k (length ltext)) (not (and (> (length code) 0) (find (char code 0) ")]"))))
                  k
                  (+ (%line-indentation ltext) (if (and (> (length code) 0) (find (char code 0) ")]")) 0 *c-indent*)))))
           (t
            (let ((base (if top (+ (%line-indentation (buf-line b (cadr top))) *c-indent*) 0))
                  (closing (and (> (length code) 0) (char= (char code 0) #\}))))
              (cond
                ((or closing (%c-starts-with-word code "case") (%c-starts-with-word code "default"))
                 (max 0 (- base *c-indent*)))
                ((and pcode (%c-body-pending-p pcode) (not (and (> (length code) 0) (char= (char code 0) #\{))))
                 ;; the statement of an if, for, while or else without braces
                 (+ (%line-indentation (buf-line b prev)) *c-indent*))
                (t base))))))))))

(defun c-indent-line (b line)
  "Indent LINE of B; returns T if it changed.  Point keeps its place in the text."
  (let* ((text (buf-line b line)) (have (%line-indentation text)) (want (c-indent-for-line b line)))
    (unless (= have want)
      (let ((pl (point-line b)) (pc (point-col b)))
        (buf-delete b line 0 line have)
        (buf-goto b line 0)
        (buf-insert b (make-string want :initial-element #\Space))
        (if (= pl line) (buf-goto b line (max want (+ pc (- want have)))) (buf-goto b pl pc))
        t))))

(defcmd c-indent-command (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (declare (ignore c1 c2))
      (if (and l1 (/= l1 l2))
          (do ((l l1 (+ l 1))) ((> l l2)) (c-indent-line b l))
          (progn (c-indent-line b (point-line b))
                 (let ((ws (%line-indentation (buf-current-line b)))) (when (< (point-col b) ws) (buf-goto b (point-line b) ws))))))))

(defcmd c-newline-and-indent (ed arg)
  ;; LINE: end the line, indent the next, and report a syntax error in the line just ended
  (with-b (b ed)
    (when (fboundp '%c-electric-word-before) (%c-electric-word-before ed))
    (let ((ended (point-line b)))
      (c-indent-line b ended)
      (buf-insert b (string #\Newline))
      (c-indent-line b (point-line b))
      (buf-goto b (point-line b) (%line-indentation (buf-current-line b)))
      (multiple-value-bind (units errors) (c-buffer-parse b)
        (declare (ignore units))
        (let ((e (find-if (lambda (c) (and (c-error-start c) (not (c-error-warning-p c)) (= (car (buf-pos-of-offset b (c-error-start c))) ended))) errors)))
          (when e (ed-message* ed "Line ~D: ~A" (+ ended 1) (c-error-message e))))))))

(defun %c-after-insert (ed c)
  "Typing { } or : as the first thing on a line (a case label for :) reindents the line."
  (let* ((b (ed-buffer ed)) (line (point-line b)) (text (buf-line b line)) (before (%c-trimmed (subseq text 0 (min (point-col b) (length text))))))
    (when (and (member c '(123 125 58)) (eq (%syntax-state-at b line #'c-line-syntax) nil)
               (or (and (member c '(123 125)) (= (length before) 1))
                   (and (= c 58) (or (%c-starts-with-word before "case") (%c-starts-with-word before "default")))))
      (c-indent-line b line))))

(setf (get 'c-mode 'after-self-insert) #'%c-after-insert)

;;; ---- the matching bracket ------------------------------------------------------------------------------------

(defun c-match-offsets (b)
  "The offsets of the bracket at point (or just before it) and of the one matching it."
  (let* ((line (point-line b)) (code (%c-line-code b line)) (col (point-col b))
         (k (cond ((and (< col (length code)) (find (char code col) "()[]{}")) col)
                  ((and (> col 0) (<= col (length code)) (find (char code (- col 1)) ")]}")) (- col 1)))))
    (when k
      (let* ((c (char code k)) (open (find c "([{")) (pair (char ")]}([{" (position c "([{)]}")))
             (depth 0) (l line) (i k))
        (loop
          (let ((lc (%c-line-code b l)))
            (loop
              (setq i (if open (+ i 1) (- i 1)))
              (when (or (< i 0) (>= i (length lc))) (return))
              (let ((x (char lc i)))
                (cond ((char= x c) (setq depth (+ depth 1)))
                      ((char= x pair)
                       (if (= depth 0)
                           (return-from c-match-offsets (list (buf-offset b line k) (buf-offset b l i)))
                           (setq depth (- depth 1))))))))
          (setq l (if open (+ l 1) (- l 1)))
          (when (or (< l 0) (>= l (buf-nlines b)) (> (abs (- l line)) 2000)) (return nil))
          (setq i (if open -1 (length (%c-line-code b l)))))))))

(setf (get 'c-mode 'match-offsets) #'c-match-offsets)

;;; ---- language units from the parser ---------------------------------------------------------------------------

(defun c-buffer-parse (b)
  "Parse buffer B (cached until it changes): (values declarations errors)."
  (let ((text (buffer-string b)) (cache (buf-local b 'c-parse)))
    (if (and cache (string= (car cache) text))
        (values (cadr cache) (caddr cache))
        (multiple-value-bind (decls errors)
            (handler-case (c-parse text :file (buffer-file b) :directory (if (buffer-file b) (path-directory (buffer-file b)) ""))
              (error (e) (values nil (list e))))
          (setf (buf-local b 'c-parse) (list text decls errors))
          (values decls errors)))))

(defun %c-definition-name (d)
  (case (car d)
    (:function (%cy-declarator-name (cnode-arg d 1)))
    ((:generic :method) (%cy-declarator-name (cnode-arg d (if (eq (car d) :generic) 1 2))))
    (:decl (let ((items (cnode-arg d 1)) (class (find :class-spec (cspecs-types (cnode-arg d 0)) :key (lambda (x) (and (consp x) (car x))))))
             (cond (items (%cy-declarator-name (car (car items)))) (class (cnode-arg class 0)) (t "declaration"))))
    (t "#pragma")))

(defun %c-definition-at (b off)
  "The function definition or declaration around OFFSET, else the nearest one before it."
  (let ((defs (c-buffer-parse b)))
    (or (find-if (lambda (d) (and (<= (cnode-start d) off) (< off (cnode-end d)))) defs)
        (let ((best nil)) (dolist (d defs best) (when (and (<= (cnode-end d) off) (or (null best) (> (cnode-end d) (cnode-end best)))) (setq best d)))))))

(defun %c-goto (b off) (goto-offset b (max 0 (min off (length (buffer-string b))))))

(defcmd c-beginning-of-definition (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (defs (c-buffer-parse b))
           (d (or (find-if (lambda (d) (and (< (cnode-start d) off) (< off (cnode-end d)))) defs)
                  (car (last (remove-if-not (lambda (d) (< (cnode-start d) off)) defs))))))
      (if d (%c-goto b (cnode-start d)) (ed-message* ed "No definition before point")))))

(defcmd c-end-of-definition (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (d (find-if (lambda (d) (< off (cnode-end d))) (c-buffer-parse b))))
      (if d (%c-goto b (cnode-end d)) (ed-message* ed "No definition after point")))))

(defcmd c-mark-definition (ed arg)
  (with-b (b ed)
    (let ((d (%c-definition-at b (point-offset b))))
      (unless d (error "There is no definition here"))
      (%c-goto b (cnode-end d))
      (setf (buffer-mark b) (cons (point-line b) (point-col b)))
      (%c-goto b (cnode-start d))
      (ed-message* ed "Marked ~A" (%c-definition-name d)))))

;;; ---- syntax errors --------------------------------------------------------------------------------------------

(defun %c-show-error (ed b c)
  (%c-goto b (c-error-start c))
  (ed-message* ed "~:[~;Warning: ~]~A" (c-error-warning-p c) (c-error-message c)))

(defcmd c-next-syntax-error (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (errs (remove-if #'c-error-warning-p (nth-value 1 (c-buffer-parse b))))
           (e (find-if (lambda (c) (and (c-error-start c) (> (c-error-start c) off))) errs)))
      (cond (e (%c-show-error ed b e))
            (errs (ed-message* ed "No syntax errors after point"))
            (t (ed-message* ed "No syntax errors"))))))

(defcmd c-previous-syntax-error (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (errs (remove-if #'c-error-warning-p (nth-value 1 (c-buffer-parse b))))
           (e (find-if (lambda (c) (and (c-error-start c) (< (c-error-start c) off))) errs :from-end t)))
      (cond (e (%c-show-error ed b e))
            (errs (ed-message* ed "No syntax errors before point"))
            (t (ed-message* ed "No syntax errors"))))))

;;; ---- the mode -------------------------------------------------------------------------------------------------

(defcmd c-mode (ed arg)
  (with-b (b ed)
    (set-buffer-mode b 'c-mode)
    (when arg (%c-set-attributes b))
    (ed-message* ed "C mode~:[ (with a numeric argument, the attribute list is written too)~;~]" arg)))

;;; ---- compiling -------------------------------------------------------------------------------------------------

(defun %c-set-warning-possibilities (ed)
  "Make the pending C diagnostics the editor's possibilities (C-.), those of the current buffer first."
  (let* ((src (and (ed-buffer ed) (%c-buffer-source (ed-buffer ed))))
         (ws (append (c-compiler-warnings src) (remove-if (lambda (w) (equal (cwarning-source w) src)) (c-compiler-warnings)))))
    (setf (ed-possibilities ed)
          (make-possibilities "compiler warnings"
                              (mapcar (lambda (w)
                                        (make-possibility (format nil "~A:~D: ~:[~;warning: ~]~A" (path-filename (princ-to-string (cwarning-source w)))
                                                                  (cwarning-line w) (cwarning-warning w) (cwarning-message w))
                                                          (lambda (e) (%c-visit-warning e w))))
                                      ws)))
    ws))

(defun %c-visit-warning (ed w)
  (let* ((src (cwarning-source w))
         (b (or (find src (ed-buffers ed) :key #'buffer-file :test #'equal)
                (find src (ed-buffers ed) :key #'buffer-name :test #'equal)
                (and (stringp src) (probe-file src) (ed-visit-file ed src)))))
    (unless b (error "The source ~A of the warning is not available" src))
    (ed-switch-to-buffer ed b)
    (when (cwarning-start w) (%c-goto b (cwarning-start w)))))

(defun %c-compile-in-editor (ed only-ats)
  "Compile the definitions of the current buffer at the offsets ONLY-ATS (NIL: the whole buffer)."
  (let* ((b (ed-buffer ed)) (text (buffer-string b)) (file (buffer-file b)) (src (%c-buffer-source b))
         (names nil) (errors nil) (warnings nil))
    (dolist (at (or only-ats (list nil)))
      (multiple-value-bind (n e w)
          (c-compile-string text :package (%c-buffer-package b) :file file :directory (if file (path-directory file) "")
                                 :only-at at :warnings-key src)
        (setq names (append names n) errors (append errors e) warnings (append warnings w))))
    (%c-record-warnings src (append errors warnings))
    (cond (errors
           (%c-set-warning-possibilities ed)
           (ed-message* ed "~D error~:P; line ~D: ~A  (C-. visits them)" (length errors) (c-error-line (car errors)) (c-error-message (car errors))))
          (warnings
           (%c-set-warning-possibilities ed)
           (ed-message* ed "~{~A~^, ~} compiled, ~D warning~:P; line ~D: ~A" (mapcar #'symbol-name names) (length warnings)
                        (c-error-line (car warnings)) (c-error-message (car warnings))))
          ((null names) (ed-message* ed "Nothing to compile"))
          (t (ed-message* ed "~{~A~^, ~} compiled" (mapcar #'symbol-name names))))
    (values names errors)))

(defmacro %c-chain (name (ed arg) c-form)
  "Define the editor command NAME to run C-FORM in C buffers and whatever it did before elsewhere."
  `(let ((%previous (get ',name '%ecommand)))
     (defcmd ,name (,ed ,arg)
       (if (%c-buffer-p (ed-buffer ,ed))
           ,c-form
           (if %previous (funcall %previous ,ed ,arg) (ed-message* ,ed "~A is not available in this buffer" ',name))))))

(%c-chain compile-region (ed arg)
  ;; c-sh-C: the definitions in the region, or else the definition at point
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (cond (l1
             (let* ((s (buf-offset b l1 c1)) (e (buf-offset b l2 c2))
                    (ats (mapcar #'cnode-start (remove-if-not (lambda (d) (and (<= s (cnode-start d)) (< (cnode-start d) e))) (c-buffer-parse b)))))
               (setf (buffer-mark b) nil)
               (%c-compile-in-editor ed (or ats (list (point-offset b))))))
            (t (let ((d (%c-definition-at b (point-offset b))))
                 (if d (%c-compile-in-editor ed (list (cnode-start d))) (ed-message* ed "Nothing to compile"))))))))

(%c-chain compile-buffer (ed arg) (%c-compile-in-editor ed nil))

(%c-chain compile-file (ed arg)
  (with-b (b ed)
    (unless (buffer-file b) (error "The buffer is not visiting a file"))
    (when (buffer-modified b) (ed-save-buffer ed b))
    (handler-case (ed-message* ed "Wrote ~A" (c-compile-file (buffer-file b)))
      (error (e) (%c-set-warning-possibilities ed) (ed-message* ed "~A" (car (%split-string (princ-to-string e) #\Newline)))))))

(%c-chain compiler-warnings (ed arg)
  (let ((ws (c-compiler-warnings)))
    (%show-text-buffer ed "*Compiler-Warnings-1*"
                       (if ws (format nil "~{~A~%~}" (mapcar (lambda (w) (format nil "~A: line ~D, column ~D: ~:[~;warning: ~]~A" (cwarning-source w) (cwarning-line w)
                                                                                 (cwarning-col w) (cwarning-warning w) (cwarning-message w)))
                                                             ws))
                           "No compiler warnings."))))

(%c-chain edit-compiler-warnings (ed arg)
  (let ((ws (%c-set-warning-possibilities ed)))
    (if ws (ed-goto-possibility ed 0) (ed-message* ed "No compiler warnings"))))

(%c-chain set-package (ed arg)
  (with-b (b ed)
    (ed-read-string ed (format nil "Package [~A]: " (%c-buffer-package b))
                    (lambda (s)
                      (let ((name (string-upcase (string-trim " " s))))
                        (when (string= name "") (setq name (%c-buffer-package b)))
                        (c-ensure-package name)
                        (%c-set-attributes b :package name)
                        (ed-message* ed "Package ~A" name))))))

(%c-chain update-attribute-list (ed arg) (with-b (b ed) (ed-message* ed "~A" (%c-set-attributes b))))

;;; ---- running ------------------------------------------------------------------------------------------------

(defun c-run-from-editor (ed package)
  "Run main of PACKAGE in the Listener (where it can read input), or with output to a buffer when there is none."
  (let ((lw (%pascal-find-listener ed)))
    (if lw
        (progn
          (wm-raise (window-wm ed) lw)
          (%in-listener lw (lambda ()
                             (format t "~&; Running the C program in ~A~%" package)
                             (format t "~&; exit status ~D~%" (c-execute :package package))))
          (setf (wm-dirty (window-wm ed)) t))
        (let ((out (make-string-output-stream)))
          (let ((status (handler-case (c-execute :package package :input (make-string-input-stream "") :output out)
                          (error (e) (format out "~&Error: ~A~%" e) nil))))
            (%show-text-buffer ed "*C Output*" (format nil "~A~@[~&; exit status ~D~]" (get-output-stream-string out) status)))))))

(defcmd execute-c-program (ed arg)
  (with-b (b ed)
    (let ((pkg (%c-buffer-package b)))
      (unless (gethash (%string-concat pkg ":main") *c-functions*)
        (error "main has not been compiled in ~A (C-c C-e compiles the buffer and runs it)" pkg))
      (c-run-from-editor ed pkg))))

(defcmd compile-and-execute-c-program (ed arg)
  (with-b (b ed)
    (multiple-value-bind (names errors) (%c-compile-in-editor ed nil)
      (declare (ignore names))
      (unless errors (c-run-from-editor ed (%c-buffer-package b))))))

;;; ---- keys ---------------------------------------------------------------------------------------------------------

(dolist (k '(("<tab>" c-indent-command) ("C-j" c-newline-and-indent)
             ("C-c C-c" compile-region) ("C-c C-b" compile-buffer) ("C-c C-e" compile-and-execute-c-program)
             ("C-c C-x" execute-c-program) ("C-c C-w" edit-compiler-warnings)
             ("C-M-a" c-beginning-of-definition) ("C-M-e" c-end-of-definition) ("C-M-h" c-mark-definition)
             ("C-c C-n" c-next-syntax-error) ("C-c C-p" c-previous-syntax-error)))
  (define-key *c-mode-map* (car k) (cadr k)))
