;;;; 10-zil-reader.lisp -- the ZIL Tool Kit: the MDL reader.
;;;;
;;;; Reads ZIL source text into MDL objects: <FORM>, (LIST), [VECTOR], ATOM, FIX (decimal, *octal*, #16 hex, #2 binary),
;;;; "STRING", !\C (CHARACTER), X:Y (ADECL), the prefixes .X ,X 'X and their segment forms !.X !,X !'X !<...>, #TYPE X
;;;; (CHTYPE), %X (evaluate while reading) and %%X (evaluate and discard), and ; which comments out the next object.
;;;; Prefix macro characters such as ` and ~ are added by MAKE-PREFIX-MACRO (zillib's qq.mud does this).

(in-package :cl)

(defstruct (zreader (:constructor %make-zreader (text file)))
  text file (pos 0) (line 1))

(defvar *zil-read-eval-hook* nil "A function of one object: evaluates it for % while reading (set by the evaluator).")
(defvar *zil-chtype-hook* nil "A function (OBJECT TYPE-ATOM) giving OBJECT the type, for #TYPE while reading.")
(defvar *zil-prefix-macros* nil "An alist of (CHARACTER . APPLICABLE) made by MAKE-PREFIX-MACRO.")
(defvar *zil-apply-hook* nil "A function (APPLICABLE ARGS) applying an MDL applicable (set by the evaluator).")

(defun %zr-peek (r) (let ((p (zreader-pos r)) (s (zreader-text r))) (if (< p (length s)) (char s p) nil)))
(defun %zr-peek2 (r) (let ((p (1+ (zreader-pos r))) (s (zreader-text r))) (if (< p (length s)) (char s p) nil)))
(defun %zr-next (r)
  (let ((c (%zr-peek r)))
    (when c (incf (zreader-pos r)) (when (eql c #\Newline) (incf (zreader-line r))))
    c))

(defun %zr-error (r fmt &rest args)
  (error 'zil-error :text (apply #'format nil fmt args) :where (list (zreader-file r) (zreader-line r))))

(defun %zr-space-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun %zr-atom-char-p (c)
  "True when C can continue an atom's name."
  (and c (not (%zr-space-p c))
       (not (member c '(#\< #\> #\( #\) #\{ #\} #\[ #\] #\: #\; #\" #\' #\, #\% #\# #\` #\~)))))

(defun %zr-skip-space (r)
  "Skip whitespace (a ! before whitespace is whitespace too).  Returns the next character or NIL at the end."
  (loop
    (let ((c (%zr-peek r)))
      (cond ((null c) (return nil))
            ((%zr-space-p c) (%zr-next r))
            ((and (eql c #\!) (%zr-space-p (%zr-peek2 r))) (%zr-next r) (%zr-next r))
            (t (return c))))))

(defun %zr-read-string (r)
  (with-output-to-string (o)
    (loop (let ((c (%zr-next r)))
            (cond ((null c) (%zr-error r "the end of the file inside a string"))
                  ((eql c #\") (return))
                  ((eql c #\\) (let ((d (%zr-next r))) (unless d (%zr-error r "the end of the file inside a string"))
                                 (write-char d o)))
                  (t (write-char c o)))))))

(defun %zil-normalize-atom-name (name)
  "NAME without the trailers that name the default oblists (!-, !-INITIAL, !-ROOT)."
  (dolist (tr '("!-INITIAL" "!-ROOT" "!-") name)
    (let ((n (length name)) (k (length tr)))
      (when (and (> n k) (string= tr name :start2 (- n k)))
        (return (subseq name 0 (- n k)))))))

(defun %zr-parse-number (tok)
  "The integer TOK spells (decimal, or *octal*), or NIL."
  (let ((n (length tok)))
    (cond ((and (> n 0) (every #'digit-char-p (string-left-trim "+-" tok))
                (> (length (string-left-trim "+-" tok)) 0) (<= (- n (length (string-left-trim "+-" tok))) 1))
           (parse-integer tok))
          ((and (> n 2) (eql (char tok 0) #\*) (eql (char tok (1- n)) #\*)
                (every (lambda (c) (digit-char-p c 8)) (subseq tok 1 (1- n))))
           (parse-integer tok :start 1 :end (1- n) :radix 8))
          (t nil))))

(defun %zr-read-token (r)
  "Read an atom's name or a number's digits: (values text escaped-p)."
  (let ((escaped nil))
    (values
     (with-output-to-string (o)
       (loop (let ((c (%zr-peek r)))
               (cond ((null c) (return))
                     ((eql c #\\) (%zr-next r) (let ((d (%zr-next r))) (unless d (%zr-error r "the end of the file after \\"))
                                                 (setq escaped t) (write-char d o)))
                     ((eql c #\!) (let ((d (%zr-peek2 r)))
                                    (cond ((eql d #\-) (%zr-next r) (%zr-next r) (write-string "!-" o))
                                          ((and d (%zr-atom-char-p d)) (%zr-next r))
                                          (t (return)))))
                     ((%zr-atom-char-p c) (%zr-next r) (write-char c o))
                     (t (return))))))
     escaped)))

(defun %zr-read-atom-or-number (r)
  (multiple-value-bind (tok escaped) (%zr-read-token r)
    (when (= (length tok) 0) (%zr-error r "unexpected character ~S" (%zr-peek r)))
    (or (and (not escaped) (%zr-parse-number tok))
        (zil-atom (%zil-normalize-atom-name tok)))))

(defun %zr-read-radix (r radix)
  (%zr-skip-space r)
  (let ((tok (%zr-read-token r)))
    (or (ignore-errors (parse-integer tok :radix radix)) (%zr-error r "a number in base ~D expected, not ~A" radix tok))))

(defun %zr-read-seq (r close)
  "Read objects up to the bracket CLOSE; a list of them."
  (let ((items nil))
    (loop
      (let ((c (%zr-skip-space r)))
        (cond ((null c) (%zr-error r "the end of the file before ~C" close))
              ((eql c close) (%zr-next r) (return (nreverse items)))
              ((and (eql c #\!) (eql (%zr-peek2 r) close)) (%zr-next r) (%zr-next r) (return (nreverse items)))
              ((member c '(#\) #\] #\> #\})) (%zr-error r "~C where ~C was expected" c close))
              (t (let ((x (%zr-read r)))
                   (unless (eq x '%none) (push x items)))))))))

(defun %zr-required (r what)
  (let ((x (%zr-read r)))
    (when (eq x '%eof) (%zr-error r "an object expected after ~A" what))
    x))

(defun %zr-read (r)
  "Read one object.  Returns %EOF at the end, %NONE for something that reads as nothing (a comment, %%)."
  (let ((c (%zr-skip-space r)))
    (if (null c)
        '%eof
        (let ((x (%zr-read-1 r c)))
          (if (and (not (member x '(%eof %none))) (eql (%zr-peek r) #\:))
              (progn (%zr-next r) (%zobj +za-adecl+ (vector x (%zr-required r ":"))))
              x)))))

(defun %zr-prefix (r atom what)
  (%zform atom (%zr-required r what)))

(defun %zr-read-1 (r c)
  (case c
    (#\( (%zr-next r) (%zr-read-seq r #\)))
    (#\[ (%zr-next r) (coerce (%zr-read-seq r #\]) 'simple-vector))
    (#\< (%zr-next r) (%zobj +za-form+ (%zr-read-seq r #\>)))
    (#\{ (%zr-next r) (%zr-read-seq r #\}))
    (#\" (%zr-next r) (%zr-read-string r))
    (#\. (%zr-next r) (%zr-prefix r +za-lval+ "."))
    (#\, (%zr-next r) (%zr-prefix r +za-gval+ ","))
    (#\' (%zr-next r) (%zr-prefix r +za-quote+ "'"))
    (#\; (%zr-next r) (%zr-required r ";") '%none)
    (#\% (%zr-next r) (%zr-read-percent r))
    (#\# (%zr-next r) (%zr-read-sharp r))
    (#\! (%zr-next r) (%zr-read-bang r))
    ((#\) #\] #\> #\}) (%zr-error r "unexpected ~C" c))
    (t (let ((m (assoc c *zil-prefix-macros*)))
         (if m
             (progn (%zr-next r) (funcall *zil-apply-hook* (cdr m) (list (%zr-required r (string c)))))
             (%zr-read-atom-or-number r))))))

(defun %zr-read-percent (r)
  (let ((discard (when (eql (%zr-peek r) #\%) (%zr-next r) t))
        (x (%zr-required r "%")))
    (unless *zil-read-eval-hook* (%zr-error r "% needs the ZIL evaluator"))
    (let ((v (let ((*zil-where* (list (zreader-file r) (zreader-line r)))) (funcall *zil-read-eval-hook* x))))
      (if discard '%none v))))

(defun %zr-read-sharp (r)
  (let ((ty (%zr-required r "#")))
    (cond ((integerp ty) (%zr-read-radix r ty))
          ((zatom-p ty)
           (let ((x (%zr-required r (format nil "#~A" (zatom-name ty)))))
             (if *zil-chtype-hook* (funcall *zil-chtype-hook* x ty) (%zobj ty x))))
          (t (%zr-error r "a type name expected after #")))))

(defun %zr-read-bang (r)
  "What follows a !: a character, a segment, or a uvector."
  (let ((c (%zr-peek r)))
    (case c
      (#\\ (%zr-next r) (or (%zr-next r) (%zr-error r "a character expected after !\\")))
      (#\" (%zr-next r) #\")
      (#\[ (%zr-next r) (%zobj +za-uvector+ (coerce (%zr-read-seq r #\]) 'simple-vector)))
      (#\< (%zr-next r) (%zobj +za-segment+ (%zr-read-seq r #\>)))
      (#\. (%zr-next r) (%zobj +za-segment+ (list +za-lval+ (%zr-required r "!."))))
      (#\, (%zr-next r) (%zobj +za-segment+ (list +za-gval+ (%zr-required r "!,"))))
      (#\' (%zr-next r) (%zobj +za-segment+ (list +za-quote+ (%zr-required r "!'"))))
      (t (let ((m (assoc c *zil-prefix-macros*)))
           (if m
               (progn (%zr-next r)
                      (let ((x (funcall *zil-apply-hook* (cdr m) (list (%zr-required r (string c))))))
                        (if (zil-form-p x) (%zobj +za-segment+ (zobj-value x)) x)))
               (%zr-error r "unexpected character after !: ~S" c)))))))

(defun zil-read-from-string (text &key (file "string") (start 0))
  "Read the objects in TEXT; a list of them."
  (let ((r (%make-zreader text file)) (out nil))
    (setf (zreader-pos r) start)
    (loop (let ((x (let ((*zil-where* (list file (zreader-line r)))) (%zr-read r))))
            (cond ((eq x '%eof) (return (nreverse out)))
                  ((eq x '%none))
                  (t (push x out)))))))

(defun zil-read-one (text)
  "The first object in the string TEXT."
  (first (zil-read-from-string text)))

(defun %zil-file-text (path)
  (with-open-file (in path)
    (let ((out (make-string-output-stream)))
      (loop for line = (read-line in nil nil) while line do (write-string line out) (write-char #\Newline out))
      (get-output-stream-string out))))
