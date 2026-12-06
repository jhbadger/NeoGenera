;;;; 55-zil-editor.lisp -- the ZIL Tool Kit: ZIL mode in the editor.
;;;;
;;;; ZIL mode colours comments (; and the object after it: a ;"string" comment may run over several lines), strings
;;;; (which often do too), the ZIL and MDL operations, the names being defined (after ROUTINE, OBJECT, ROOM, GLOBAL,
;;;; CONSTANT, DEFINE, DEFMAC, SYNTAX...), characters and numbers; indents by the nesting of < >, ( ) and [ ] in the
;;;; ZILF style (a form's arguments under its first, the body of ROUTINE, PROG, REPEAT... 4 columns in, a list's
;;;; elements under its first); compiles the game and plays it in the
;;;; Listener; and evaluates MDL.
;;;;
;;;; Keys:
;;;;   TAB      indent the line (or the region)           C-j      end the line and indent the next
;;;;   C-c C-c  compile the game (the buffer's file)      C-c C-p  compile the game and play it in the Listener
;;;;   C-c C-e  evaluate the MDL in the region, or the top-level form at point
;;;;   C-M-a C-M-e  start/end of the top-level form

(in-package :cl)

(defvar *zil-mode-map* (make-keymap "zil"))
(defvar *zil-indent* 4 "Columns a form's body is indented by in ZIL mode.")

(setf (get 'zil-mode 'mode-keymap) *zil-mode-map*
      (get 'zil-mode 'mode-name) "ZIL")

(dolist (suffix '(".zil" ".mud"))
  (unless (assoc suffix *auto-mode-alist* :test #'string=) (push (cons suffix 'zil-mode) *auto-mode-alist*)))

(defun %zil-buffer-p (b) (eq (buffer-mode b) 'zil-mode))

;;; ---- colouring ----------------------------------------------------------------------------------------------------------------

(defparameter *zil-mode-defining-words*
  '("ROUTINE" "OBJECT" "ROOM" "GLOBAL" "LGLOBAL" "CONSTANT" "GCONST" "DEFINE" "DEFMAC" "SYNTAX" "PROPDEF"
    "DEFSTRUCT" "MSETG" "SETG" "DIRECTIONS" "BUZZ" "SYNONYM" "VERB-SYNONYM" "PREP-SYNONYM" "ADJ-SYNONYM" "DIR-SYNONYM"
    "NEWTYPE" "DEFAULT-DEFINITION" "REPLACE-DEFINITION" "DELAY-DEFINITION")
  "Operations whose next atom is the name of what they define.")

(defparameter *zil-mode-control-words*
  '("COND" "AND" "OR" "NOT" "PROG" "REPEAT" "BIND" "DO" "MAP-CONTENTS" "MAP-DIRECTIONS" "MAPF" "MAPR" "RETURN" "AGAIN"
    "RTRUE" "RFALSE" "RFATAL" "VERSION?" "IFFLAG" "INSERT-FILE" "VERSION" "FUNCTION" "ELSE" "QUOTE" "CATCH" "THROW"
    "ZSTART" "TELL" "APPLY")
  "Operations ZIL mode shows as keywords of the language.")

(defun %zil-mode-word-table ()
  "The names of the ZIL operations and MDL SUBRs, for colouring (built when first needed)."
  (or (get 'zil-mode 'words)
      (let ((h (make-hash-table :test 'equal)))
        (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k h) t)) *zil-ops*)
        (dolist (n *zil-builtins*) (setf (gethash n h) t))
        (setf (get 'zil-mode 'words) h))))

(defun %zil-atom-char-p (c)
  (not (or (member c '(#\Space #\Tab #\< #\> #\( #\) #\[ #\] #\{ #\} #\" #\; #\, #\. #\' #\% #\#)) )))

(defun %zil-string-end (line start)
  "The position after the closing quote of a string whose text starts at START, or NIL if it runs past the line."
  (let ((i start) (n (length line)))
    (loop (when (>= i n) (return nil))
          (let ((c (char line i)))
            (cond ((char= c #\\) (setq i (+ i 2)))
                  ((char= c #\") (return (+ i 1)))
                  (t (setq i (+ i 1))))))))

(defun zil-line-syntax (line state)
  "Syntax spans of one line of ZIL: (values spans end-state).  A span is (start end class), CLASS one of :COMMENT
:STRING :BUILTIN (control operations) :KEYWORD (other operations) :DEFNAME (names being defined) :CONSTANT (numbers and
characters).  STATE is NIL, :STRING or :COMMENT when a string or a ;\"comment\" is open at the end of the line."
  (let ((i 0) (n (length line)) (spans nil) (end-state nil) (expect-name nil) (after-open nil) (words (%zil-mode-word-table)))
    (when state
      (let ((e (%zil-string-end line 0)))
        (push (list 0 (or e n) (if (eq state :comment) :comment :string)) spans)
        (if e (setq i e) (setq i n end-state state))))
    (loop
      (when (>= i n) (return))
      (let ((c (char line i)))
        (cond
          ((char= c #\")
           (let ((e (%zil-string-end line (+ i 1))))
             (push (list i (or e n) :string) spans)
             (if e (setq i e) (setq i n end-state :string))))
          ((char= c #\;)
           (if (and (< (+ i 1) n) (char= (char line (+ i 1)) #\"))
               (let ((e (%zil-string-end line (+ i 2))))
                 (push (list i (or e n) :comment) spans)
                 (if e (setq i e) (setq i n end-state :comment)))
               (progn (push (list i n :comment) spans) (setq i n))))
          ((and (char= c #\!) (< (+ i 2) n) (char= (char line (+ i 1)) #\\))
           (push (list i (+ i 3) :constant) spans) (setq i (+ i 3) after-open nil))
          ((member c '(#\< #\( #\[)) (setq after-open (char= c #\<) i (+ i 1)))
          ((%zil-atom-char-p c)
           (let ((j i))
             (loop (when (or (>= j n) (not (%zil-atom-char-p (char line j)))) (return))
                   (when (char= (char line j) #\\) (setq j (+ j 1)))
                   (setq j (+ j 1)))
             (let* ((tok (subseq line i (min j n))) (up (string-upcase tok))
                    (class (cond (expect-name (setq expect-name nil) :defname)
                                 ((every (lambda (ch) (or (digit-char-p ch) (char= ch #\-))) tok)
                                  (and (some #'digit-char-p tok) :constant))
                                 ((and after-open (member up *zil-mode-control-words* :test #'string=)) :builtin)
                                 ((and after-open (gethash up words)) :keyword)
                                 (t nil))))
               (when (and after-open (member up *zil-mode-defining-words* :test #'string=)) (setq expect-name t))
               (when class (push (list i (min j n) class) spans))
               (setq i (min j n) after-open nil))))
          (t (setq i (+ i 1) after-open nil)))))
    (values (nreverse spans) end-state)))

(setf (get 'zil-mode 'line-syntax) #'zil-line-syntax)

;;; ---- indentation ----------------------------------------------------------------------------------------------------------------

(defun %zil-line-code (b line)
  "The text of LINE of B with comments blanked and strings (quotes too) filled with x, so brackets in them don't count."
  (let* ((text (copy-seq (buf-line b line))) (spans (zil-line-syntax text (%syntax-state-at b line #'zil-line-syntax))))
    (dolist (s spans text)
      (when (member (caddr s) '(:comment :string))
        (let ((fill (if (eq (caddr s) :string) #\x #\Space)))
          (loop for k from (car s) below (min (cadr s) (length text)) do (setf (char text k) fill)))))))

(defun %zil-top-line (b line)
  "A line at or before LINE where a top-level form starts (a < in column 0 outside any string), or 0."
  (let ((l line))
    (loop (when (<= l 0) (return 0))
          (let ((text (buf-line b l)))
            (when (and (> (length text) 0) (char= (char text 0) #\<) (null (%syntax-state-at b l #'zil-line-syntax)))
              (return l)))
          (setq l (- l 1)))))

(defparameter *zil-mode-body-forms*
  '("ROUTINE" "DEFINE" "DEFMAC" "FUNCTION" "PROG" "REPEAT" "BIND" "DO" "MAP-CONTENTS" "MAP-DIRECTIONS" "OBJECT" "ROOM"
    "DEFSTRUCT" "VERSION?" "IFFLAG" "DEFAULT-DEFINITION" "REPLACE-DEFINITION" "PACKAGE" "MAPF" "MAPR")
  "Forms whose later lines are indented by *ZIL-INDENT* rather than lined up under their first argument.")

(defun %zil-open-brackets (b line)
  "The brackets open at the start of LINE of B, innermost first: a list of (character column align-column), where
ALIGN-COLUMN is where the next line of the bracket's contents goes (NIL: the default for the bracket)."
  (let ((stack nil))
    (loop for l from (%zil-top-line b line) below line
          do (let* ((code (%zil-line-code b l)) (n (length code)))
               (flet ((skip (j) (loop (when (or (>= j n) (char/= (char code j) #\Space)) (return j)) (setq j (+ j 1)))))
                 (dotimes (i n)
                   (let ((c (char code i)))
                     (cond ((char= c #\<)
                            ;; <HEAD first-argument ...: line up under the first argument unless HEAD takes a body
                            (let* ((h (skip (+ i 1)))
                                   (he (let ((j h)) (loop (when (or (>= j n) (member (char code j) '(#\Space #\< #\( #\[ #\> #\) #\]))) (return j))
                                                          (setq j (+ j 1)))))
                                   (head (string-upcase (subseq code h he)))
                                   (arg (skip he)))
                              (push (list c i (and (> he h) (< arg n) (not (member (char code arg) '(#\> #\) #\])))
                                                   (not (member head *zil-mode-body-forms* :test #'string=))
                                                   arg))
                                    stack)))
                           ((member c '(#\( #\[))
                            (let ((j (skip (+ i 1)))) (push (list c i (if (< j n) j nil)) stack)))
                           ((member c '(#\> #\) #\])) (pop stack))))))))
    stack))

(defun zil-indent-for-line (b line)
  "The column LINE of buffer B should be indented to, or NIL to leave it (it starts inside a string)."
  (unless (%syntax-state-at b line #'zil-line-syntax)
    (let ((open (first (%zil-open-brackets b line))))
      (cond ((null open) 0)
            ((third open))
            ((char= (first open) #\<) (+ (second open) *zil-indent*))
            (t (+ (second open) 1))))))

(defun zil-indent-line (b line)
  "Indent LINE of B; returns T if it changed.  Point keeps its place in the text."
  (let* ((text (buf-line b line)) (have (%line-indentation text)) (want (zil-indent-for-line b line)))
    (when (and want (/= have want))
      (let ((pl (point-line b)) (pc (point-col b)))
        (buf-delete b line 0 line have)
        (buf-goto b line 0)
        (buf-insert b (make-string want :initial-element #\Space))
        (if (= pl line) (buf-goto b line (max want (+ pc (- want have)))) (buf-goto b pl pc))
        t))))

(defcmd zil-mode (ed arg)
  (with-b (b ed) (set-buffer-mode b 'zil-mode) (ed-message* ed "ZIL mode")))

(defcmd zil-indent-command (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (declare (ignore c1 c2))
      (if (and l1 (/= l1 l2))
          (do ((l l1 (+ l 1))) ((> l l2)) (zil-indent-line b l))
          (progn (zil-indent-line b (point-line b))
                 (let ((ws (%line-indentation (buf-current-line b)))) (when (< (point-col b) ws) (buf-goto b (point-line b) ws))))))))

(defcmd zil-newline-and-indent (ed arg)
  (with-b (b ed)
    (let ((ended (point-line b)))
      (if (string= (string-trim '(#\Space #\Tab) (buf-line b ended)) "")
          (when (> (length (buf-line b ended)) 0) (buf-delete b ended 0 ended (length (buf-line b ended))))
          (zil-indent-line b ended))
      (buf-insert b (string #\Newline))
      (zil-indent-line b (point-line b))
      (buf-goto b (point-line b) (%line-indentation (buf-current-line b))))))

;;; ---- top-level forms ------------------------------------------------------------------------------------------------------------

(defun %zil-form-lines (b line)
  "(values first-line last-line) of the top-level form around LINE."
  (let* ((start (%zil-top-line b line)) (n (buf-nlines b)) (depth 0) (seen nil))
    (loop for l from start below n
          do (let ((code (%zil-line-code b l)))
               (loop for c across code
                     do (cond ((member c '(#\< #\( #\[)) (setq depth (+ depth 1) seen t))
                              ((member c '(#\> #\) #\])) (setq depth (- depth 1)))))
               (when (and seen (<= depth 0)) (return-from %zil-form-lines (values start l)))))
    (values start (- n 1))))

(defcmd zil-beginning-of-form (ed arg)
  (with-b (b ed)
    (let ((l (%zil-top-line b (max 0 (- (point-line b) (if (= (point-col b) 0) 1 0))))))
      (push-mark ed) (buf-goto b l 0))))

(defcmd zil-end-of-form (ed arg)
  (with-b (b ed)
    (multiple-value-bind (s e) (%zil-form-lines b (point-line b))
      (declare (ignore s))
      (push-mark ed) (buf-goto b e (length (buf-line b e))))))

;;; ---- compiling, playing, evaluating ----------------------------------------------------------------------------------------------

(defun %zil-in-listener-or-buffer (ed title fn)
  "Run FN in the Listener (where a game can read what is typed), or with its output in a buffer when there is none."
  (let ((lw (%pascal-find-listener ed)))
    (if lw
        (progn (wm-raise (window-wm ed) lw)
               (%in-listener lw fn)
               (setf (wm-dirty (window-wm ed)) t))
        (let ((out (make-string-output-stream)))
          (let ((*standard-output* out)) (funcall fn))
          (%show-text-buffer ed title (get-output-stream-string out))))))

(defun %zil-buffer-game (ed b)
  "Compile the game in buffer B (its file, saved first; or its text if it has no file).  Returns the ZMACHINE."
  (when (and (buffer-file b) (buffer-modified b)) (ed-save-buffer ed b))
  (setq *zil-last-game*
        (if (buffer-file b)
            (zil-compile-file (buffer-file b))
            (zil-compile-string (buffer-string b) :name (buffer-name b)))))

(defcmd zil-compile-game (ed arg)
  (with-b (b ed)
    (handler-case (let ((m (%zil-buffer-game ed b)))
                    (ed-message* ed "Compiled ~A: version ~D, ~D routines, ~D objects" (zmachine-name m) (zmachine-version m)
                                 (length (zmachine-routines m)) (zmachine-object-count m)))
      (zil-error (e) (ed-message* ed "ZIL error: ~A" e)))))

(defcmd zil-play-game (ed arg)
  (with-b (b ed)
    (handler-case (let ((m (%zil-buffer-game ed b)))
                    (%zil-in-listener-or-buffer ed "*ZIL Game*" (lambda () (format t "~&; Playing ~A~%" (zmachine-name m)) (zil-play m))))
      (zil-error (e) (ed-message* ed "ZIL error: ~A" e)))))

(defcmd zil-eval-form (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (let ((text (if l1
                      (prog1 (subseq (buffer-string b) (buf-offset b l1 c1) (buf-offset b l2 c2)) (setf (buffer-mark b) nil))
                      (multiple-value-bind (s e) (%zil-form-lines b (point-line b))
                        (%join-strings (loop for l from s to e collect (buf-line b l)) (string #\Newline))))))
        (let* ((out (make-string-output-stream))
               (value (let ((*standard-output* out) (*zil-compile-output* out)) (zil-eval-to-string text)))
               (printed (get-output-stream-string out)))
          (if (string= printed "")
              (ed-message* ed "~A" value)
              (%show-text-buffer ed "*MDL Output*" (format nil "~A~&=> ~A~%" printed value))))))))

(defmacro %zil-chain (name (ed arg) zil-form)
  "Define the editor command NAME to run ZIL-FORM in ZIL buffers and whatever it did before elsewhere."
  `(let ((%previous (get ',name '%ecommand)))
     (defcmd ,name (,ed ,arg)
       (if (%zil-buffer-p (ed-buffer ,ed))
           ,zil-form
           (if %previous (funcall %previous ,ed ,arg) (ed-message* ,ed "~A is not available in this buffer" ',name))))))

(%zil-chain compile-buffer (ed arg) (zil-compile-game ed arg))

(dolist (k '(("<tab>" zil-indent-command) ("C-j" zil-newline-and-indent)
             ("C-c C-c" zil-compile-game) ("C-c C-p" zil-play-game) ("C-c C-e" zil-eval-form)
             ("C-M-a" zil-beginning-of-form) ("C-M-e" zil-end-of-form)))
  (define-key *zil-mode-map* (car k) (cadr k)))
