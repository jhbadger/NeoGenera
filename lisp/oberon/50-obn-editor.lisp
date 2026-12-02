;;;; 50-obn-editor.lisp -- the Oberon Tool Kit: Oberon mode in the editor.
;;;;
;;;; Oberon mode colours reserved words, nested comments and strings, and the names of the modules and procedures being
;;;; declared; indents by the nesting of the statements (END, UNTIL, ELSE, ELSIF and | at the level of the construct they
;;;; belong to, declarations one level inside their procedure or module); moves over procedures and modules using the
;;;; parser; steps through syntax errors; expands the word before point into a template of a construct; completes
;;;; reserved words; and compiles the procedure's module, the region or the buffer into the running world, then calls
;;;; commands.
;;;;
;;;; Keys:
;;;;   TAB      indent the line (or the region)          C-j  end the line and indent the next
;;;;   C-M-a C-M-e  start/end of the procedure or module   C-M-h  mark it
;;;;   C-c C-c  compile the module at point, or the modules in the region
;;;;   C-c C-b  compile the buffer                       C-c C-e  compile the buffer and call the command at point
;;;;   C-c C-x  call the command at point (Module.Command, or the exported procedure around point)
;;;;   C-c C-w  edit compiler warnings (then C-.)        C-c C-n C-c C-p  next/previous syntax error
;;;;   C-c C-t  expand the word before point into a template (IF, WHILE, FOR, CASE, REPEAT, PROCEDURE, MODULE ...)
;;;;   M-<tab>  complete a reserved word or predeclared identifier

(in-package :cl)

(defvar *oberon-mode-map* (make-keymap "oberon"))
(defvar *oberon-indent* 2 "Columns per level of indentation in Oberon mode.")

(setf (get 'oberon-mode 'mode-keymap) *oberon-mode-map*
      (get 'oberon-mode 'mode-name) "Oberon")

(dolist (suffix '(".mod" ".Mod" ".ob"))
  (unless (assoc suffix *auto-mode-alist* :test #'string=) (push (cons suffix 'oberon-mode) *auto-mode-alist*)))

(defun %oberon-buffer-p (b) (eq (buffer-mode b) 'oberon-mode))
(defun %oberon-buffer-source (b) (or (buffer-file b) (buffer-name b)))

;;; ---- the buffer's attributes ------------------------------------------------------------------------------

(defun oberon-buffer-attributes (b) (oberon-file-attributes (if (> (buf-nlines b) 0) (buf-line b 0) "")))
(defun %oberon-buffer-package (b) (%oberon-file-package (oberon-buffer-attributes b)))

(defun %oberon-set-attributes (b &key (package (%oberon-buffer-package b)))
  "Write (or rewrite) the attribute list, a comment, on the first line of B."
  (let ((line (format nil "(* -*- Mode: OBERON; Package: ~A -*- *)" package)) (l (point-line b)) (c (point-col b)))
    (if (and (> (buf-nlines b) 0) (search "-*-" (buf-line b 0)))
        (progn (buf-delete b 0 0 0 (length (buf-line b 0))) (buf-goto b 0 0) (buf-insert b line))
        (progn (buf-goto b 0 0) (buf-insert b (format nil "~A~%" line)) (setq l (+ l 1))))
    (buf-goto b (min l (- (buf-nlines b) 1)) (min c (length (buf-line b (min l (- (buf-nlines b) 1))))))
    line))

;;; ---- colouring -------------------------------------------------------------------------------------------------

(defvar *oberon-predeclared-table* (make-hash-table :test 'equal))
(dolist (w (append (oberon-predeclared-identifiers) '("Texts" "Oberon" "Files" "Math" "Fonts"))) (setf (gethash w *oberon-predeclared-table*) t))

(defun oberon-line-syntax (line state)
  "Syntax spans of one line of Oberon: (values spans end-state).  A span is (start end class), CLASS one of :COMMENT
:STRING :BUILTIN (reserved words) :KEYWORD (predeclared identifiers and the standard modules) :DEFNAME (the names of
modules and procedures being declared) :CONSTANT (TRUE, FALSE, NIL, numbers and template items).  STATE is NIL or the
depth of the comments nested around the end of the line."
  (let ((i 0) (n (length line)) (spans nil) (start 0) (depth (or state 0)) (expect-name nil))
    (when (> depth 0) (setq start 0))
    (loop
      (when (>= i n) (return))
      (cond
        ((> depth 0)
         (let ((o (search "(*" line :start2 i)) (c (search "*)" line :start2 i)))
           (cond ((and o (or (null c) (< o c))) (setq depth (+ depth 1) i (+ o 2)))
                 (c (setq depth (- depth 1) i (+ c 2))
                    (when (= depth 0) (push (list start i :comment) spans)))
                 (t (setq i n)))))
        (t
         (let ((c (char line i)))
           (cond ((and (char= c #\() (< (+ i 1) n) (char= (char line (+ i 1)) #\*)) (setq depth 1 start i i (+ i 2)))
                 ((or (char= c #\") (char= c #\'))
                  (let ((e (%string-position-char line c (+ i 1)))) (setq e (if e (+ e 1) n)) (push (list i e :string) spans) (setq i e)))
                 ((%pascal-template-at line i)
                  (let ((e (%pascal-template-at line i))) (push (list i e :constant) spans) (setq i e)))
                 ((%obn-letter-p c)
                  (let ((j i))
                    (loop (when (or (>= j n) (not (%obn-ident-char-p (char line j)))) (return)) (setq j (+ j 1)))
                    (let* ((w (subseq line i j))
                           (class (cond ((member w '("TRUE" "FALSE" "NIL") :test #'string=) :constant)
                                        ((oberon-reserved-word-p w)
                                         (when (member w '("MODULE" "DEFINITION" "PROCEDURE") :test #'string=) (setq expect-name t))
                                         :builtin)
                                        (expect-name (setq expect-name nil) :defname)
                                        ((gethash w *oberon-predeclared-table*) :keyword)
                                        (t nil))))
                      (when class (push (list i j class) spans))
                      (setq i j))))
                 ((%obn-digit-p c)
                  (let ((j i)) (loop (when (or (>= j n) (not (or (%obn-ident-char-p (char line j)) (char= (char line j) #\.)))) (return)) (setq j (+ j 1)))
                    (when (and (> j (+ i 1)) (char= (char line (- j 1)) #\.)) (setq j (- j 1)))
                    (push (list i j :constant) spans) (setq i j)))
                 (t (setq i (+ i 1))))))))
    (when (> depth 0) (push (list start n :comment) spans))
    (values (nreverse spans) (if (> depth 0) depth nil))))

(setf (get 'oberon-mode 'line-syntax) #'oberon-line-syntax)

;;; ---- code tokens of the buffer (outside comments and strings) --------------------------------------------------

(defun %oberon-line-code (b line)
  "The text of LINE of B with comments and strings blanked out."
  (let* ((text (copy-seq (buf-line b line))) (spans (oberon-line-syntax text (%syntax-state-at b line #'oberon-line-syntax))))
    (dolist (s spans text)
      (when (member (caddr s) '(:comment :string))
        (loop for k from (car s) below (min (cadr s) (length text)) do (setf (char text k) #\Space))))))

(defun %oberon-line-tokens (b line)
  "The code tokens of LINE of B: a list of (text col)."
  (let* ((code (%oberon-line-code b line)) (n (length code)) (acc nil) (i 0))
    (loop
      (when (>= i n) (return))
      (let ((c (char code i)))
        (cond ((%obn-letter-p c)
               (let ((j i)) (loop (when (or (>= j n) (not (%obn-ident-char-p (char code j)))) (return)) (setq j (+ j 1)))
                 (push (list (subseq code i j) i) acc) (setq i j)))
              ((member c '(#\Space #\Tab)) (setq i (+ i 1)))
              ((and (char= c #\:) (< (+ i 1) n) (char= (char code (+ i 1)) #\=)) (push (list ":=" i) acc) (setq i (+ i 2)))
              (t (push (list (string c) i) acc) (setq i (+ i 1))))))
    (nreverse acc)))

(defun %oberon-line-words (b line) (mapcar #'car (%oberon-line-tokens b line)))

(defparameter *oberon-openers* '("IF" "WHILE" "FOR" "CASE" "RECORD" "REPEAT" "BEGIN"))
(defparameter *oberon-closers* '("END" "UNTIL"))

;;; ---- indentation -------------------------------------------------------------------------------------------------

(defun %oberon-prev-code-line (b line)
  (let ((l (- line 1)))
    (loop (when (< l 0) (return nil))
          (when (%oberon-line-words b l) (return l))
          (setq l (- l 1)))))

(defun %oberon-matching-opener-line (b line)
  "The line of the IF, WHILE, FOR, CASE, RECORD, REPEAT or BEGIN that the END, UNTIL, ELSE, ELSIF or | at LINE belongs to."
  (let ((depth 1) (l (- line 1)))
    (loop
      (when (< l 0) (return nil))
      (dolist (w (reverse (%oberon-line-words b l)))
        (cond ((member w *oberon-closers* :test #'string=) (setq depth (+ depth 1)))
              ((member w *oberon-openers* :test #'string=)
               (setq depth (- depth 1))
               (when (= depth 0) (return-from %oberon-matching-opener-line l)))))
      (setq l (- l 1)))))

(defun %oberon-header-line (b line &optional for-begin)
  "The line of the innermost PROCEDURE or MODULE heading around LINE whose END has not been seen, or NIL.  For a BEGIN
that heading's own BEGIN is not yet written, so a procedure that has its BEGIN is skipped only when closed by END name."
  (declare (ignore for-begin))
  (let ((depth 0) (l (- line 1)))
    (loop
      (when (< l 0) (return nil))
      (let* ((toks (%oberon-line-tokens b l)) (words (mapcar #'car toks)))
        (when words
          (cond ((and (string= (car words) "END") (cdr words) (%obn-letter-p (char (cadr words) 0))
                      (not (oberon-reserved-word-p (cadr words))))
                 (setq depth (+ depth 1)))
                ((member (car words) '("PROCEDURE") :test #'string=)
                 (if (> depth 0) (setq depth (- depth 1)) (return l)))
                ((member (car words) '("MODULE" "DEFINITION") :test #'string=) (return l)))))
      (setq l (- l 1)))))

(defun oberon-indent-for-line (b line)
  "The column LINE of buffer B should be indented to."
  (let* ((words (%oberon-line-words b line)) (first (car words)) (prev (%oberon-prev-code-line b line)))
    (flet ((is (w set) (and w (member w set :test #'string=)))
           (ind (l) (%line-indentation (buf-line b l))))
      (cond
        ((is first '("MODULE" "DEFINITION")) 0)
        ((null prev) 0)
        ((is first '("END" "UNTIL" "ELSE" "ELSIF" "|"))
         (let ((o (%oberon-matching-opener-line b line)))
           (cond (o (ind o))
                 (t (let ((h (%oberon-header-line b line))) (if h (ind h) 0))))))
        ((is first '("BEGIN"))
         (let ((h (%oberon-header-line b line))) (if h (ind h) 0)))
        ((is first '("PROCEDURE" "VAR" "CONST" "TYPE" "IMPORT"))
         (let ((h (%oberon-header-line b line))) (if h (+ (ind h) *oberon-indent*) (if (is first '("PROCEDURE")) 0 0))))
        (t
         (let* ((pw (%oberon-line-words b prev)) (pind (ind prev)) (plast (car (last pw))))
           (cond
             ((is (car pw) '("MODULE" "DEFINITION")) (+ pind *oberon-indent*))
             ((is plast '("THEN" "DO" "OF" "ELSE" "REPEAT" "BEGIN" "RECORD" ":")) (+ pind *oberon-indent*))
             ((and (is (car pw) '("VAR" "CONST" "TYPE" "IMPORT")) (cdr pw))
              (let ((tk (cadr (%oberon-line-tokens b prev)))) (if tk (cadr tk) (+ pind *oberon-indent*))))
             ((is (car pw) '("VAR" "CONST" "TYPE" "IMPORT")) (+ pind *oberon-indent*))
             ((and (is (car pw) '("PROCEDURE")) (is plast '(";"))) (+ pind *oberon-indent*))
             ((and (is (car pw) '("ELSE" "ELSIF" "|")) (not (is plast '("THEN" "DO" "OF" "ELSE" ":")))) pind)
             (t pind))))))))

(defun oberon-indent-line (b line)
  "Indent LINE of B; returns T if it changed.  Point keeps its place in the text."
  (let* ((text (buf-line b line)) (have (%line-indentation text)) (want (oberon-indent-for-line b line)))
    (unless (= have want)
      (let ((pl (point-line b)) (pc (point-col b)))
        (buf-delete b line 0 line have)
        (buf-goto b line 0)
        (buf-insert b (make-string want :initial-element #\Space))
        (if (= pl line) (buf-goto b line (max want (+ pc (- want have)))) (buf-goto b pl pc))
        t))))

;;; ---- language units from the parser ---------------------------------------------------------------------------

(defun oberon-buffer-parse (b)
  "Parse buffer B (cached until it changes): (values units errors)."
  (let ((text (buffer-string b)) (cache (buf-local b 'oberon-parse)))
    (if (and cache (string= (car cache) text))
        (values (cadr cache) (caddr cache))
        (multiple-value-bind (units errors)
            (handler-case (oberon-parse text :file (buffer-file b))
              (error (e) (values nil (list e))))
          (setf (buf-local b 'oberon-parse) (list text units errors))
          (values units errors)))))

(defun %oberon-nodes (units kinds)
  "Every node of UNITS whose kind is in KINDS, as (start end kind node)."
  (let ((acc nil))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (keywordp (car x)) (consp (cdr x)) (integerp (cadr x)) (consp (cddr x)) (integerp (caddr x)) (member (car x) kinds))
                   (push (list (cadr x) (caddr x) (car x) x) acc))
                 (dolist (y (if (keywordp (car x)) (cdr x) x)) (walk y)))))
      (dolist (u units) (walk u)))
    acc))

(defun oberon-definitions (b) (%oberon-nodes (oberon-buffer-parse b) '(:module :definition :proc)))
(defun oberon-modules-in-buffer (b) (%oberon-nodes (oberon-buffer-parse b) '(:module :definition)))

(defun %oberon-innermost (nodes off)
  (let ((best nil))
    (dolist (n nodes best)
      (when (and (<= (car n) off) (< off (cadr n)) (or (null best) (> (car n) (car best)) (and (= (car n) (car best)) (< (cadr n) (cadr best)))))
        (setq best n)))))

(defun %oberon-definition-at (b off)
  (let ((defs (oberon-definitions b)))
    (or (%oberon-innermost defs off)
        (let ((best nil)) (dolist (d defs best) (when (and (<= (cadr d) off) (or (null best) (> (cadr d) (cadr best)))) (setq best d)))))))

(defun %oberon-goto (b off) (goto-offset b (max 0 (min off (length (buffer-string b))))))

(defcmd oberon-mode (ed arg)
  (with-b (b ed)
    (set-buffer-mode b 'oberon-mode)
    (when arg (%oberon-set-attributes b))
    (ed-message* ed "Oberon mode~:[ (with a numeric argument, the attribute list is written too)~;~]" arg)))

(defcmd oberon-beginning-of-definition (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (best nil))
      (dolist (d (oberon-definitions b)) (when (and (< (car d) off) (or (null best) (> (car d) (car best)))) (setq best d)))
      (if best (progn (push-mark ed) (%oberon-goto b (car best))) (ed-message* ed "No definition before point")))))

(defcmd oberon-end-of-definition (ed arg)
  (with-b (b ed)
    (let* ((off (point-offset b)) (defs (oberon-definitions b)) (cur (%oberon-innermost defs off))
           (target (or cur (let ((best nil)) (dolist (d defs best) (when (and (> (cadr d) off) (or (null best) (< (cadr d) (cadr best)))) (setq best d)))))))
      (if target (progn (push-mark ed) (%oberon-goto b (cadr target))) (ed-message* ed "No definition after point")))))

(defcmd oberon-mark-definition (ed arg)
  (with-b (b ed)
    (let ((d (%oberon-definition-at b (point-offset b))))
      (if d (progn (%oberon-goto b (cadr d)) (push-mark ed) (%oberon-goto b (car d))) (ed-message* ed "No definition here")))))

;;; ---- syntax errors ----------------------------------------------------------------------------------------------

(defun %oberon-show-error (ed b c)
  (when (oberon-error-start c) (%oberon-goto b (oberon-error-start c)))
  (ed-message* ed "Syntax error: ~A" (oberon-error-message c)))

(defcmd oberon-next-syntax-error (ed arg)
  (with-b (b ed)
    (let* ((errors (nth-value 1 (oberon-buffer-parse b))) (off (point-offset b)) (errs (remove-if-not #'oberon-error-start errors))
           (e (if arg (car (last errs)) (find-if (lambda (c) (> (oberon-error-start c) off)) errs))))
      (cond (e (%oberon-show-error ed b e))
            (errs (ed-message* ed "No more syntax errors after point (~D before it)" (length errs)))
            (t (ed-message* ed "No syntax errors"))))))

(defcmd oberon-previous-syntax-error (ed arg)
  (with-b (b ed)
    (let* ((errors (nth-value 1 (oberon-buffer-parse b))) (off (point-offset b)) (errs (remove-if-not #'oberon-error-start errors))
           (e (if arg (car errs) (find-if (lambda (c) (< (oberon-error-start c) off)) errs :from-end t))))
      (cond (e (%oberon-show-error ed b e))
            (errs (ed-message* ed "No syntax errors before point"))
            (t (ed-message* ed "No syntax errors"))))))

(defcmd oberon-indent-command (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (declare (ignore c1 c2))
      (if (and l1 (/= l1 l2))
          (do ((l l1 (+ l 1))) ((> l l2)) (oberon-indent-line b l))
          (progn (oberon-indent-line b (point-line b))
                 (let ((ws (%line-indentation (buf-current-line b)))) (when (< (point-col b) ws) (buf-goto b (point-line b) ws))))))))

(defcmd oberon-newline-and-indent (ed arg)
  ;; LINE: end the line, indent the next, and report a syntax error in the line just ended
  (with-b (b ed)
    (let ((ended (point-line b)))
      (if (string= (string-trim '(#\Space #\Tab) (buf-line b ended)) "")
          (when (> (length (buf-line b ended)) 0) (buf-delete b ended 0 ended (length (buf-line b ended))))    ; a blank line stays blank
          (oberon-indent-line b ended))
      (buf-insert b (string #\Newline))
      (oberon-indent-line b (point-line b))
      (buf-goto b (point-line b) (%line-indentation (buf-current-line b)))
      (let ((e (find-if (lambda (c) (and (oberon-error-start c) (= (car (buf-pos-of-offset b (oberon-error-start c))) ended)))
                        (nth-value 1 (oberon-buffer-parse b)))))
        (when e
          (let ((col (cdr (buf-pos-of-offset b (oberon-error-start e)))))
            (ed-message* ed "~A  <-- ~A (column ~D)" (string-trim " " (subseq (buf-line b ended) 0 (min col (length (buf-line b ended))))) (oberon-error-message e) (+ col 1))))))))

;;; ---- templates and completion ---------------------------------------------------------------------------------------

(defparameter *oberon-templates*
  '(("IF" . "IF @ THEN~%  ~%END")
    ("ELSIF" . "ELSIF @ THEN~%  ")
    ("WHILE" . "WHILE @ DO~%  ~%END")
    ("REPEAT" . "REPEAT~%  @~%UNTIL ")
    ("FOR" . "FOR @ := 0 TO  DO~%  ~%END")
    ("CASE" . "CASE @ OF~%  0: ~%| 1: ~%END")
    ("RECORD" . "RECORD@~%END")
    ("PROCEDURE" . "PROCEDURE @;~%  VAR ~%BEGIN~%  ~%END ;")
    ("MODULE" . "MODULE @;~%  IMPORT Texts, Oberon;~%  VAR W: Texts.Writer;~%~%  PROCEDURE Run*;~%  BEGIN~%    ~%  END Run;~%~%BEGIN Texts.OpenWriter(W)~%END .")
    ("ARRAY" . "ARRAY @ OF ")
    ("POINTER" . "POINTER TO @")
    ("CONST" . "CONST @")
    ("TYPE" . "TYPE @")
    ("VAR" . "VAR @"))
  "The templates C-c C-t expands: the reserved word before point, and the text (~% is a newline, @ the place for point).")

(defun %oberon-word-before (b)
  "(values word start-col) of the identifier ending at point."
  (let* ((text (buf-current-line b)) (end (point-col b)) (start end))
    (loop (when (or (<= start 0) (not (%obn-ident-char-p (char text (- start 1))))) (return)) (setq start (- start 1)))
    (values (subseq text start end) start)))

(defcmd oberon-insert-template (ed arg)
  (with-b (b ed)
    (multiple-value-bind (word start) (%oberon-word-before b)
      (let ((tpl (cdr (assoc word *oberon-templates* :test #'string=))))
        (if (null tpl)
            (ed-message* ed "No template for ~A (~{~A~^ ~})" (if (string= word "") "this" word) (mapcar #'car *oberon-templates*))
            (let* ((line (point-line b)) (col (point-col b)) (base (%line-indentation (buf-line b line)))
                   (text (%join-strings (mapcar (lambda (l) (if (string= l "") l (%string-concat (make-string base :initial-element #\Space) l)))
                                                (%split-string (format nil tpl) #\Newline))
                                        (string #\Newline)))
                   (text1 (if (> (length text) base) (subseq text base) text))   ; the first line is already indented
                   (at (%string-position-char text1 #\@ 0)))
              (buf-delete b line start line col)
              (buf-goto b line start)
              (let ((o (point-offset b)))
                (buf-insert b (if at (%string-concat (subseq text1 0 at) (subseq text1 (+ at 1))) text1))
                (%oberon-goto b (+ o (or at (length text1)))))))))))

(defcmd oberon-complete (ed arg)
  (with-b (b ed)
    (multiple-value-bind (word start) (%oberon-word-before b)
      (let* ((cands (remove-duplicates
                     (append (remove-if-not (lambda (w) (and (> (length w) (length word)) (string= word (subseq w 0 (length word))))) *oberon-reserved*)
                             (let ((acc nil)) (maphash (lambda (k v) (declare (ignore v)) (when (and (> (length k) (length word)) (string= word (subseq k 0 (length word)))) (push k acc))) *oberon-predeclared-table*) (sort acc #'string<)))
                     :test #'string=)))
        (cond ((string= word "") (ed-message* ed "Type the start of a word first"))
              ((null cands) (ed-message* ed "No reserved word or predeclared identifier starts with ~A" word))
              ((null (cdr cands)) (let ((line (point-line b))) (buf-delete b line start line (point-col b)) (buf-goto b line start) (buf-insert b (car cands))))
              (t (let ((p (common-prefix cands)))
                   (when (> (length p) (length word))
                     (let ((line (point-line b))) (buf-delete b line start line (point-col b)) (buf-goto b line start) (buf-insert b p)))
                   (ed-message* ed "~{~A~^ ~}" cands))))))))

;;; ---- compiling -------------------------------------------------------------------------------------------------

(defun %oberon-set-warning-possibilities (ed)
  (let ((ws (oberon-compiler-warnings)))
    (setf (ed-possibilities ed)
          (make-possibilities "compiler warnings"
                              (mapcar (lambda (w)
                                        (make-possibility (format nil "~A:~D: ~A" (path-filename (princ-to-string (owarning-source w))) (owarning-line w) (owarning-message w))
                                                          (lambda (e) (%oberon-visit-warning e w))))
                                      ws)))
    ws))

(defun %oberon-visit-warning (ed w)
  (let* ((src (owarning-source w))
         (b (or (find src (ed-buffers ed) :key #'buffer-file :test #'equal)
                (find src (ed-buffers ed) :key #'buffer-name :test #'equal)
                (and (stringp src) (probe-file src) (ed-visit-file ed src)))))
    (unless b (error "The source ~A of the warning is not available" src))
    (ed-switch-to-buffer ed b)
    (when (owarning-start w) (%oberon-goto b (owarning-start w)))))

(defun %oberon-compile-in-editor (ed &optional only-module)
  "Compile the current buffer (the text of the buffer; with ONLY-MODULE the module that starts at that offset only)."
  (let* ((b (ed-buffer ed)) (text (buffer-string b)) (file (buffer-file b)) (src (%oberon-buffer-source b)))
    (when only-module
      (let ((m (find only-module (oberon-modules-in-buffer b) :key #'car)))
        (when m (setq text (subseq text (car m) (cadr m))))))
    (multiple-value-bind (names errors) (oberon-compile-string text :package (%oberon-buffer-package b) :file file :warnings-key src)
      (cond (errors
             (%oberon-set-warning-possibilities ed)
             (ed-message* ed "~D error~:P; line ~D: ~A  (C-. visits them)" (length errors) (oberon-error-line (car errors)) (oberon-error-message (car errors))))
            ((null names) (ed-message* ed "Nothing to compile"))
            (t (ed-message* ed "~{~A~^, ~} compiled" names)))
      (values names errors))))

(defmacro %oberon-chain (name (ed arg) oberon-form)
  "Define the editor command NAME to run OBERON-FORM in Oberon buffers and whatever it did before elsewhere."
  `(let ((%previous (get ',name '%ecommand)))
     (defcmd ,name (,ed ,arg)
       (if (%oberon-buffer-p (ed-buffer ,ed))
           ,oberon-form
           (if %previous (funcall %previous ,ed ,arg) (ed-message* ,ed "~A is not available in this buffer" ',name))))))

(%oberon-chain compile-region (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (cond (l1
             (let* ((s (buf-offset b l1 c1)) (e (buf-offset b l2 c2))
                    (starts (mapcar #'car (remove-if-not (lambda (m) (and (<= s (car m)) (< (car m) e))) (oberon-modules-in-buffer b)))))
               (setf (buffer-mark b) nil)
               (if starts (dolist (st starts) (%oberon-compile-in-editor ed st)) (ed-message* ed "No module in the region"))))
            (t (let ((m (%oberon-innermost (oberon-modules-in-buffer b) (point-offset b))))
                 (if m (%oberon-compile-in-editor ed (car m)) (ed-message* ed "Nothing to compile"))))))))

(%oberon-chain compile-buffer (ed arg) (%oberon-compile-in-editor ed nil))

(%oberon-chain compile-file (ed arg)
  (with-b (b ed)
    (unless (buffer-file b) (error "The buffer is not visiting a file"))
    (when (buffer-modified b) (ed-save-buffer ed b))
    (handler-case (ed-message* ed "Wrote ~A" (oberon-compile-file (buffer-file b)))
      (error (e) (%oberon-set-warning-possibilities ed) (ed-message* ed "~A" (car (%split-string (princ-to-string e) #\Newline)))))))

(%oberon-chain compiler-warnings (ed arg)
  (let ((ws (oberon-compiler-warnings)))
    (%show-text-buffer ed "*Compiler-Warnings-1*"
                       (if ws (format nil "~{~A~%~}" (mapcar (lambda (w) (format nil "~A: line ~D, column ~D: ~A" (owarning-source w) (owarning-line w) (owarning-col w) (owarning-message w))) ws))
                           "No compiler warnings."))))

(%oberon-chain edit-compiler-warnings (ed arg)
  (let ((ws (%oberon-set-warning-possibilities ed)))
    (if ws (ed-goto-possibility ed 0) (ed-message* ed "No compiler warnings"))))

(%oberon-chain set-package (ed arg)
  (with-b (b ed)
    (ed-read-string ed (format nil "Package [~A]: " (%oberon-buffer-package b))
                    (lambda (s)
                      (let ((name (string-upcase (string-trim " " s))))
                        (when (string= name "") (setq name (%oberon-buffer-package b)))
                        (oberon-ensure-package name)
                        (%oberon-set-attributes b :package name)
                        (ed-message* ed "Package ~A" name))))))

(%oberon-chain update-attribute-list (ed arg) (with-b (b ed) (ed-message* ed "~A" (%oberon-set-attributes b))))

;;; ---- calling commands ------------------------------------------------------------------------------------------------

(defun %oberon-command-at (b)
  "The command (Module.Command) named at point, or the exported procedure without parameters around point."
  (let* ((text (buf-current-line b)) (col (point-col b)) (s col) (e col) (n (length text)))
    (loop (when (or (<= s 0) (not (or (%obn-ident-char-p (char text (- s 1))) (char= (char text (- s 1)) #\.)))) (return)) (setq s (- s 1)))
    (loop (when (or (>= e n) (not (or (%obn-ident-char-p (char text e)) (char= (char text e) #\.)))) (return)) (setq e (+ e 1)))
    (let ((word (subseq text s e)))
      (if (and (position #\. word) (> (position #\. word) 0) (< (position #\. word) (- (length word) 1)))
          word
          (let* ((procs (remove-if-not (lambda (d) (eq (caddr d) :proc)) (oberon-definitions b)))
                 (p (%oberon-innermost procs (point-offset b)))
                 (m (%oberon-innermost (oberon-modules-in-buffer b) (point-offset b))))
            (if (and p m)
                (let ((args (onode-args (cadddr p))))
                  (if (and (cadr args) (null (caddr args)) (null (cadddr args)))
                      (format nil "~A.~A" (car (onode-args (cadddr m))) (car args))
                      (error "~A is not a command (an exported procedure without parameters)" (car args))))
                (error "Point is not at a command (Module.Command) or in an exported procedure")))))))

(defun oberon-call-from-editor (ed command)
  "Call COMMAND in the Listener (where its output appears), or with the output in a buffer when there is none."
  (let ((lw (%pascal-find-listener ed)))
    (if lw
        (progn
          (wm-raise (window-wm ed) lw)
          (%in-listener lw (lambda ()
                             (format t "~&; Oberon.Call ~A~%" command)
                             (handler-case (oberon-call command) (error (e) (format t "~A~%" e)))))
          (setf (wm-dirty (window-wm ed)) t))
        (let ((out (make-string-output-stream)))
          (let ((*standard-output* out)) (handler-case (oberon-call command) (error (e) (format out "~&Error: ~A~%" e))))
          (%show-text-buffer ed "*Oberon Output*" (get-output-stream-string out))))))

(defcmd call-oberon-command (ed arg)
  (with-b (b ed) (oberon-call-from-editor ed (%oberon-command-at b))))

(defcmd compile-and-call-oberon-command (ed arg)
  (with-b (b ed)
    (let ((command (%oberon-command-at b)))
      (multiple-value-bind (names errors) (%oberon-compile-in-editor ed nil)
        (declare (ignore names))
        (unless errors (oberon-free (subseq command 0 (position #\. command))) (oberon-call-from-editor ed command))))))

;;; ---- keys ---------------------------------------------------------------------------------------------------------

(dolist (k '(("<tab>" oberon-indent-command) ("C-j" oberon-newline-and-indent)
             ("C-c C-c" compile-region) ("C-c C-b" compile-buffer) ("C-c C-e" compile-and-call-oberon-command)
             ("C-c C-x" call-oberon-command) ("C-c C-w" edit-compiler-warnings)
             ("C-M-a" oberon-beginning-of-definition) ("C-M-e" oberon-end-of-definition) ("C-M-h" oberon-mark-definition)
             ("C-c C-n" oberon-next-syntax-error) ("C-c C-p" oberon-previous-syntax-error)
             ("C-c C-t" oberon-insert-template) ("M-<tab>" oberon-complete)))
  (define-key *oberon-mode-map* (car k) (cadr k)))
