;;;; 50-fth-editor.lisp -- the Forth Tool Kit: Forth mode in the editor.
;;;;
;;;; Forth mode colours comments (\ to the end of the line, ( ... ) possibly over several lines), strings (." S" C" ABORT"
;;;; S\" .( ), control words, the names being defined, standard words and numbers; indents by the nesting of the control
;;;; structures and definitions; interprets the definition at point, the region, the line or the buffer in the Forth
;;;; system; shows the stack and the decompilation of the word at point; and completes words from the dictionary.
;;;;
;;;; Keys:
;;;;   TAB      indent the line (or the region)           C-j  end the line and indent the next
;;;;   C-c C-c  interpret the definition at point (or the line)     C-c C-r  interpret the region
;;;;   C-c C-l  interpret the line                          C-c C-b  interpret the whole buffer
;;;;   C-c C-s  show the stack                              C-c C-d  show the definition of the word at point (SEE)
;;;;   M-<tab>  complete the word before point              C-M-a C-M-e  start/end of the definition

(in-package :cl)

(defvar *forth-mode-map* (make-keymap "forth"))
(defvar *forth-indent* 2 "Columns per level of indentation in Forth mode.")

(setf (get 'forth-mode 'mode-keymap) *forth-mode-map*
      (get 'forth-mode 'mode-name) "Forth")

(dolist (suffix '(".fs" ".fth" ".4th" ".forth" ".fb"))
  (unless (assoc suffix *auto-mode-alist* :test #'string=) (push (cons suffix 'forth-mode) *auto-mode-alist*)))

(defun %forth-buffer-p (b) (eq (buffer-mode b) 'forth-mode))

;;; ---- colouring ----------------------------------------------------------------------------------------------------------------

(defparameter *forth-control-words*
  '(":" ";" ":NONAME" "IF" "ELSE" "THEN" "BEGIN" "WHILE" "REPEAT" "UNTIL" "AGAIN" "DO" "?DO" "LOOP" "+LOOP" "LEAVE" "UNLOOP"
    "CASE" "OF" "ENDOF" "ENDCASE" "DOES>" "RECURSE" "EXIT" "POSTPONE" "{" "{:" "[" "]" "[IF]" "[ELSE]" "[THEN]" "IMMEDIATE" "LITERAL")
  "Words Forth mode shows as keywords of the language.")
(defparameter *forth-defining-words*
  '(":" ":NONAME" "CREATE" "VARIABLE" "CONSTANT" "VALUE" "2VARIABLE" "2CONSTANT" "FVARIABLE" "FCONSTANT" "MARKER" "VOCABULARY"
    "DEFER" "TO" "IS" "SYNONYM")
  "Words whose next word is the name of what they define.")
(defparameter *forth-string-words* '(".\"" "S\"" "C\"" "ABORT\"" "S\\\"") "Words that parse a string up to a double quote.")

(defvar *forth-word-table* (make-hash-table :test 'equal))
(dolist (spec *fth-prims*) (setf (gethash (string-upcase (car spec)) *forth-word-table*) t))

(defun %forth-space-p (c) (or (char= c #\Space) (char= c #\Tab)))

(defun forth-line-syntax (line state)
  "Syntax spans of one line of Forth: (values spans end-state).  A span is (start end class), CLASS one of :COMMENT :STRING
:BUILTIN (control words) :KEYWORD (standard words) :DEFNAME (names being defined) :CONSTANT (numbers).  STATE is NIL or
:PAREN when a ( comment is open at the end of the line."
  (let ((i 0) (n (length line)) (spans nil) (expect-name nil) (paren (eq state :paren)) (pstart 0))
    (loop
      (when (>= i n) (return))
      (cond
        (paren
         (let ((p (position #\) line :start i)))
           (cond (p (push (list pstart (+ p 1) :comment) spans) (setq paren nil i (+ p 1)))
                 (t (setq i n)))))
        ((%forth-space-p (char line i)) (setq i (+ i 1)))
        (t
         (let ((j i))
           (loop (when (or (>= j n) (%forth-space-p (char line j))) (return)) (setq j (+ j 1)))
           (let* ((tok (subseq line i j)) (up (string-upcase tok)))
             (cond
               ((string= tok "\\") (push (list i n :comment) spans) (setq i n))
               ((string= tok "(") (setq paren t pstart i i j))
               ((string= up ".(")
                (let ((p (position #\) line :start j))) (push (list i (if p (+ p 1) n) :string) spans) (setq i (if p (+ p 1) n))))
               ((member up *forth-string-words* :test #'string=)
                (let ((p (position #\" line :start (min n (+ j 1)))))
                  (push (list i (if p (+ p 1) n) :string) spans) (setq i (if p (+ p 1) n))
                  (setq expect-name nil)))
               (t
                (let ((class (cond (expect-name (setq expect-name nil) :defname)
                                   ((member up *forth-control-words* :test #'string=) :builtin)
                                   ((gethash up *forth-word-table*) :keyword)
                                   ((%forth-number-token-p tok) :constant)
                                   (t nil))))
                  (when (member up *forth-defining-words* :test #'string=) (setq expect-name t))
                  (when class (push (list i j class) spans))
                  (setq i j)))))))))
    (when paren (push (list pstart n :comment) spans))
    (values (nreverse spans) (if paren :paren nil))))

(defun %forth-number-token-p (tok)
  (let ((s (if (and (> (length tok) 1) (find (char tok 0) "#$%")) (subseq tok 1) tok)))
    (and (> (length s) 0)
         (let ((s (if (char= (char s 0) #\-) (subseq s 1) s)))
           (and (> (length s) 0) (every (lambda (c) (or (digit-char-p c 16) (char= c #\.))) s) (digit-char-p (char s 0) 16)
                (or (every #'digit-char-p s) (find (char tok 0) "$#%") (every (lambda (c) (or (digit-char-p c) (char= c #\.))) s)))))))

(setf (get 'forth-mode 'line-syntax) #'forth-line-syntax)

;;; ---- code tokens ----------------------------------------------------------------------------------------------------------------

(defun %forth-line-code (b line)
  "The text of LINE of B with comments and strings blanked."
  (let* ((text (copy-seq (buf-line b line))) (spans (forth-line-syntax text (%syntax-state-at b line #'forth-line-syntax))))
    (dolist (s spans text)
      (when (member (caddr s) '(:comment :string))
        (loop for k from (car s) below (min (cadr s) (length text)) do (setf (char text k) #\Space))))))

(defun %forth-line-tokens (b line)
  "The code tokens of LINE of B, upper-cased: a list of (text col)."
  (let* ((code (%forth-line-code b line)) (n (length code)) (acc nil) (i 0))
    ;; a line that starts inside a ( comment has its state; blank text gives no tokens
    (loop
      (when (>= i n) (return))
      (if (%forth-space-p (char code i)) (setq i (+ i 1))
          (let ((j i)) (loop (when (or (>= j n) (%forth-space-p (char code j))) (return)) (setq j (+ j 1)))
            (push (list (string-upcase (subseq code i j)) i) acc) (setq i j))))
    (nreverse acc)))

(defparameter *forth-openers* '(":" ":NONAME" "IF" "BEGIN" "DO" "?DO" "CASE" "OF" "[IF]"))
(defparameter *forth-closers* '(";" "THEN" "UNTIL" "AGAIN" "REPEAT" "LOOP" "+LOOP" "ENDCASE" "ENDOF" "[THEN]"))
(defparameter *forth-middles* '("ELSE" "WHILE" "DOES>" "[ELSE]"))

(defun %forth-depth-delta (words)
  (let ((d 0))
    (dolist (w words d)
      (cond ((member w *forth-openers* :test #'string=) (setq d (+ d 1)))
            ((member w *forth-closers* :test #'string=) (setq d (max -100 (- d 1))))))))

(defun forth-indent-for-line (b line)
  "The column LINE of buffer B should be indented to."
  (let ((depth 0))
    (dotimes (l line)
      (setq depth (max 0 (+ depth (%forth-depth-delta (mapcar #'car (%forth-line-tokens b l)))))))
    (let* ((first (car (car (%forth-line-tokens b line))))
           (dedent (and first (or (member first *forth-closers* :test #'string=) (member first *forth-middles* :test #'string=)))))
      (* *forth-indent* (max 0 (- depth (if dedent 1 0)))))))

(defun forth-indent-line (b line)
  "Indent LINE of B; returns T if it changed.  Point keeps its place in the text."
  (let* ((text (buf-line b line)) (have (%line-indentation text)) (want (forth-indent-for-line b line)))
    (unless (= have want)
      (let ((pl (point-line b)) (pc (point-col b)))
        (buf-delete b line 0 line have)
        (buf-goto b line 0)
        (buf-insert b (make-string want :initial-element #\Space))
        (if (= pl line) (buf-goto b line (max want (+ pc (- want have)))) (buf-goto b pl pc))
        t))))

(defcmd forth-mode (ed arg)
  (with-b (b ed) (set-buffer-mode b 'forth-mode) (ed-message* ed "Forth mode")))

(defcmd forth-indent-command (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (declare (ignore c1 c2))
      (if (and l1 (/= l1 l2))
          (do ((l l1 (+ l 1))) ((> l l2)) (forth-indent-line b l))
          (progn (forth-indent-line b (point-line b))
                 (let ((ws (%line-indentation (buf-current-line b)))) (when (< (point-col b) ws) (buf-goto b (point-line b) ws))))))))

(defcmd forth-newline-and-indent (ed arg)
  (with-b (b ed)
    (let ((ended (point-line b)))
      (if (string= (string-trim '(#\Space #\Tab) (buf-line b ended)) "")
          (when (> (length (buf-line b ended)) 0) (buf-delete b ended 0 ended (length (buf-line b ended))))
          (forth-indent-line b ended))
      (buf-insert b (string #\Newline))
      (forth-indent-line b (point-line b))
      (buf-goto b (point-line b) (%line-indentation (buf-current-line b))))))

;;; ---- definitions -----------------------------------------------------------------------------------------------------------------

(defun %forth-definition-lines (b line)
  "(values first-line last-line) of the colon definition around LINE, or NIL."
  (let ((n (buf-nlines b)) (start nil))
    (let ((l line))
      (loop (when (< l 0) (return))
            (let ((toks (mapcar #'car (%forth-line-tokens b l))))
              (cond ((and (< l line) (member ";" toks :test #'string=)) (return))
                    ((or (member ":" toks :test #'string=) (member ":NONAME" toks :test #'string=)) (setq start l) (return))))
            (setq l (- l 1))))
    (when start
      (let ((l start))
        (loop (when (>= l n) (return))
              (let ((toks (mapcar #'car (%forth-line-tokens b l))))
                (when (member ";" toks :test #'string=) (return-from %forth-definition-lines (values start l))))
              (setq l (+ l 1)))
        (values start (- n 1))))))

(defcmd forth-beginning-of-definition (ed arg)
  (with-b (b ed)
    (let ((l (- (point-line b) 1)))
      (loop (when (< l 0) (return (ed-message* ed "No definition before point")))
            (when (let ((f (car (car (%forth-line-tokens b l))))) (and f (member f '(":" ":NONAME") :test #'string=)))
              (push-mark ed) (buf-goto b l 0) (return))
            (setq l (- l 1))))))

(defcmd forth-end-of-definition (ed arg)
  (with-b (b ed)
    (multiple-value-bind (s e) (%forth-definition-lines b (point-line b))
      (if s (progn (push-mark ed) (buf-goto b e (length (buf-line b e)))) (ed-message* ed "No definition here")))))

;;; ---- interpreting ------------------------------------------------------------------------------------------------------------------------

(defun forth-eval-from-editor (ed text &optional (what "Forth"))
  "Interpret TEXT in the Listener (where its output appears), or with the output in a buffer when there is none."
  (let ((lw (%pascal-find-listener ed)))
    (if lw
        (progn
          (wm-raise (window-wm ed) lw)
          (%in-listener lw (lambda ()
                             (format t "~&; ~A~%" what)
                             (handler-case (progn (write-string (forth-eval-output text)) (format t "~& ok~%"))
                               (error (e) (format t "~&Error: ~A~%" e)))))
          (setf (wm-dirty (window-wm ed)) t))
        (let ((out (make-string-output-stream)))
          (let ((*standard-output* out))
            (handler-case (progn (let ((o (forth-eval-output text))) (write-string o)) (format t "~& ok~%"))
              (error (e) (format out "~&Error: ~A~%" e))))
          (%show-text-buffer ed "*Forth Output*" (get-output-stream-string out))))))

(defun %forth-lines-text (b l1 l2)
  (%join-strings (loop for l from l1 to l2 collect (buf-line b l)) (string #\Newline)))

(defcmd forth-eval-definition (ed arg)
  (with-b (b ed)
    (multiple-value-bind (s e) (%forth-definition-lines b (point-line b))
      (if s (forth-eval-from-editor ed (%forth-lines-text b s e) "Forth definition")
          (forth-eval-from-editor ed (buf-line b (point-line b)) "Forth line")))))

(defcmd forth-eval-line (ed arg)
  (with-b (b ed) (forth-eval-from-editor ed (buf-line b (point-line b)) "Forth line")))

(defcmd forth-eval-region (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (if l1
          (let ((text (subseq (buffer-string b) (buf-offset b l1 c1) (buf-offset b l2 c2))))
            (setf (buffer-mark b) nil)
            (forth-eval-from-editor ed text "Forth region"))
          (ed-message* ed "No region")))))

(defcmd forth-eval-buffer (ed arg)
  (with-b (b ed) (forth-eval-from-editor ed (buffer-string b) (format nil "Forth buffer ~A" (buffer-name b)))))

(defmacro %forth-chain (name (ed arg) forth-form)
  "Define the editor command NAME to run FORTH-FORM in Forth buffers and whatever it did before elsewhere."
  `(let ((%previous (get ',name '%ecommand)))
     (defcmd ,name (,ed ,arg)
       (if (%forth-buffer-p (ed-buffer ,ed))
           ,forth-form
           (if %previous (funcall %previous ,ed ,arg) (ed-message* ,ed "~A is not available in this buffer" ',name))))))

(%forth-chain compile-buffer (ed arg) (forth-eval-buffer ed arg))
(%forth-chain compile-region (ed arg) (forth-eval-region ed arg))

(defun %forth-word-at (b)
  (let* ((text (buf-current-line b)) (col (point-col b)) (s col) (e col) (n (length text)))
    (loop (when (or (<= s 0) (%forth-space-p (char text (- s 1)))) (return)) (setq s (- s 1)))
    (loop (when (or (>= e n) (%forth-space-p (char text e))) (return)) (setq e (+ e 1)))
    (values (subseq text s e) s)))

(defcmd forth-show-stack (ed arg)
  (let ((f (forth-default)))
    (ed-message* ed "Stack <~D>: ~{~D ~}~@[ F: ~{~A ~}~]" (fth-sp f) (forth-stack f) (forth-float-stack f))))

(defcmd forth-see-word (ed arg)
  (with-b (b ed)
    (let ((word (%forth-word-at b)))
      (if (string= word "") (ed-message* ed "No word at point")
          (let ((out (make-string-output-stream)))
            (let ((*standard-output* out))
              (handler-case (forth-eval (format nil "SEE ~A" word)) (error (e) (format t "Error: ~A~%" e))))
            (%show-text-buffer ed "*Forth See*" (get-output-stream-string out)))))))

(defcmd forth-complete (ed arg)
  (with-b (b ed)
    (let* ((text (buf-current-line b)) (end (point-col b)) (start end))
      (loop (when (or (<= start 0) (%forth-space-p (char text (- start 1)))) (return)) (setq start (- start 1)))
      (let* ((word (string-upcase (subseq text start end))) (cands nil))
        (maphash (lambda (k v) (declare (ignore v)) (when (and (> (length k) (length word)) (string= word (subseq k 0 (length word)))) (push k cands)))
                 *forth-word-table*)
        (let ((f (forth-default)))
          (dolist (wl (fth-order f))
            (maphash (lambda (k v) (declare (ignore v)) (when (and (> (length k) (length word)) (string= word (subseq k 0 (length word)))) (pushnew k cands :test #'string=)))
                     (fwl-table wl))))
        (setq cands (sort cands #'string<))
        (cond ((string= word "") (ed-message* ed "Type the start of a word first"))
              ((null cands) (ed-message* ed "No word starts with ~A" word))
              ((null (cdr cands)) (let ((line (point-line b))) (buf-delete b line start line end) (buf-goto b line start) (buf-insert b (string-downcase (car cands)))))
              (t (let ((p (common-prefix cands)))
                   (when (> (length p) (length word))
                     (let ((line (point-line b))) (buf-delete b line start line end) (buf-goto b line start) (buf-insert b (string-downcase p))))
                   (ed-message* ed "~{~A~^ ~}" (subseq cands 0 (min 20 (length cands)))))))))))

(dolist (k '(("<tab>" forth-indent-command) ("C-j" forth-newline-and-indent)
             ("C-c C-c" forth-eval-definition) ("C-c C-r" forth-eval-region) ("C-c C-l" forth-eval-line)
             ("C-c C-b" forth-eval-buffer) ("C-c C-s" forth-show-stack) ("C-c C-d" forth-see-word)
             ("C-M-a" forth-beginning-of-definition) ("C-M-e" forth-end-of-definition) ("M-<tab>" forth-complete)))
  (define-key *forth-mode-map* (car k) (cadr k)))
