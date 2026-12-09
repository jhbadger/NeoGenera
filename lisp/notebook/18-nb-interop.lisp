;;;; 18-nb-interop.lisp -- notebooks that other tools can open: Jupyter (.ipynb) and R Markdown (.Rmd), and a small JSON reader and writer.
;;;;
;;;;   (read-notebook "analysis.ipynb")      the cells of a Jupyter notebook (nbformat 4)     (write-notebook "x.ipynb" cells)  and back
;;;;   (read-notebook "report.Rmd")          the cells of an R Markdown file                   (write-notebook "x.Rmd" cells)
;;;;   (export-notebook cells "x.md" "ipynb")  / "rmd"   write a copy next to the notebook      :import-notebook FILE   to a .md notebook
;;;;
;;;; Opening a .ipynb or .Rmd file in a notebook window therefore works, and saving writes the same kind of file again.
;;;;
;;;; JUPYTER.  Markdown and raw cells are commentary.  A code cell in a language the notebook has (lisp, c, pascal, prolog, forth,
;;;; fortran, oberon, asm, wolfram -- by the notebook's own metadata, else the kernel's language) is a code cell; code in any other
;;;; language (python, R, ...) is kept as commentary, a fenced block, so nothing is lost but it is not run.  Text results (streams,
;;;; text/plain, errors) become the cell's result; PNG results become pictures when they are 8-bit RGB (what this system writes; other
;;;; PNGs, HTML and SVG results are noted as not imported).  Exporting writes the cell's result as a stream and its pictures as PNG
;;;; outputs, and puts the language and attributes of each cell in its metadata ("neogenera"), so a notebook read back is the same.
;;;;
;;;; R MARKDOWN.  The YAML header is the front matter.  A chunk {lisp label, echo=FALSE, fig.width=5} in one of the notebook's
;;;; languages becomes a code cell named label with the options that mean something here: echo, eval and include (TRUE/FALSE), results
;;;; ('hide' or 'asis'), fig.width and fig.height (inches become pixels at 96 to the inch), fig.align and fig.cap; other options are
;;;; dropped.  A chunk in another engine ({r}, {python}, {bash}) stays as it is in the commentary.  Results are not kept in R
;;;; Markdown, so exporting writes the chunks without them.

(in-package :cl)

;;; ---- JSON -------------------------------------------------------------------------------------------------------------------
;;; An object is (:object (key . value) ...), an array a vector, a string a string (UTF-8 bytes, as everywhere), a number an integer
;;; or a double float, and true, false and null are :true, :false and :null.

(defun json-array-p (x) (and (vectorp x) (not (stringp x))))
(defun json-object-p (x) (and (consp x) (eq (car x) :object)))

(defun json-get (object key &optional default)
  "The value of KEY in the JSON object OBJECT, or DEFAULT."
  (let ((e (and (json-object-p object) (assoc key (cdr object) :test #'string=)))) (if e (cdr e) default)))

(defun json-parse (text)
  "The JSON text TEXT as Lisp data (see the top of 18-nb-interop.lisp for the forms); an error names the place if it is not JSON."
  (let ((i 0) (n (length text)))
    (labels ((fail (msg) (error "JSON: ~A (at character ~D)" msg i))
             (ws () (loop while (and (< i n) (member (char text i) '(#\Space #\Tab #\Newline #\Return))) do (setq i (+ i 1))))
             (peek () (and (< i n) (char text i)))
             (expect (c) (if (eql (peek) c) (setq i (+ i 1)) (fail (format nil "expected ~A" c))))
             (literal (word value)
               (if (and (<= (+ i (length word)) n) (string= word (subseq text i (+ i (length word)))))
                   (progn (setq i (+ i (length word))) value)
                   (fail "unexpected text")))
             (hex4 ()
               (when (> (+ i 4) n) (fail "a \\u escape is cut short"))
               (let ((v (parse-integer text :start i :end (+ i 4) :radix 16 :junk-allowed t)))
                 (unless v (fail "a \\u escape needs four hex digits"))
                 (setq i (+ i 4))
                 v))
             (str ()
               (expect #\")
               (let ((out (make-string-output-stream)))
                 (loop
                   (when (>= i n) (fail "a string is never closed"))
                   (let ((c (char text i)))
                     (cond ((char= c #\") (setq i (+ i 1)) (return))
                           ((char= c #\\)
                            (setq i (+ i 1))
                            (when (>= i n) (fail "a string is never closed"))
                            (let ((e (char text i)))
                              (setq i (+ i 1))
                              (case e
                                (#\n (write-char #\Newline out)) (#\t (write-char #\Tab out)) (#\r (write-char #\Return out))
                                (#\b (write-char (code-char 8) out)) (#\f (write-char (code-char 12) out))
                                ((#\" #\\ #\/) (write-char e out))
                                (#\u (let ((code (hex4)))
                                       (when (and (<= #xD800 code #xDBFF) (< (+ i 1) n) (char= (char text i) #\\) (char= (char text (+ i 1)) #\u))
                                         (setq i (+ i 2))
                                         (let ((low (hex4))) (setq code (+ #x10000 (* (- code #xD800) 1024) (- low #xDC00)))))
                                       (write-string (utf8-from-codes (list code)) out)))
                                (t (fail "an unknown escape")))))
                           (t (write-char c out) (setq i (+ i 1))))))
                 (get-output-stream-string out)))
             (num ()
               (let ((start i) (neg nil) (int 0) (scale 1) (frac nil) (exp 0))
                 (when (eql (peek) #\-) (setq neg t i (+ i 1)))
                 (unless (and (peek) (digit-char-p (peek))) (fail "a number was expected"))
                 (loop while (and (peek) (digit-char-p (peek))) do (setq int (+ (* int 10) (digit-char-p (peek))) i (+ i 1)))
                 (when (eql (peek) #\.)
                   (setq frac t i (+ i 1))
                   (unless (and (peek) (digit-char-p (peek))) (fail "digits were expected after the point"))
                   (loop while (and (peek) (digit-char-p (peek))) do (setq int (+ (* int 10) (digit-char-p (peek))) scale (* scale 10) i (+ i 1))))
                 (when (member (peek) '(#\e #\E))
                   (setq frac t i (+ i 1))
                   (let ((eneg nil) (e 0))
                     (cond ((eql (peek) #\-) (setq eneg t i (+ i 1))) ((eql (peek) #\+) (setq i (+ i 1))))
                     (unless (and (peek) (digit-char-p (peek))) (fail "digits were expected in the exponent"))
                     (loop while (and (peek) (digit-char-p (peek))) do (setq e (+ (* e 10) (digit-char-p (peek))) i (+ i 1)))
                     (setq exp (if eneg (- e) e))))
                 (when (= start i) (fail "a number was expected"))
                 (let ((v (* (/ int scale) (expt 10 exp))))
                   (when neg (setq v (- v)))
                   (if frac (coerce v 'double-float) v))))
             (arr ()
               (expect #\[)
               (ws)
               (let ((items nil))
                 (if (eql (peek) #\])
                     (setq i (+ i 1))
                     (loop (setq items (cons (val) items)) (ws)
                           (cond ((eql (peek) #\,) (setq i (+ i 1)))
                                 ((eql (peek) #\]) (setq i (+ i 1)) (return))
                                 (t (fail "expected , or ]")))))
                 (coerce (nreverse items) 'vector)))
             (obj ()
               (expect #\{)
               (ws)
               (let ((pairs nil))
                 (if (eql (peek) #\})
                     (setq i (+ i 1))
                     (loop (ws)
                           (let ((k (str))) (ws) (expect #\:) (setq pairs (cons (cons k (val)) pairs)))
                           (ws)
                           (cond ((eql (peek) #\,) (setq i (+ i 1)))
                                 ((eql (peek) #\}) (setq i (+ i 1)) (return))
                                 (t (fail "expected , or }")))))
                 (cons :object (nreverse pairs))))
             (val ()
               (ws)
               (let ((c (peek)))
                 (cond ((null c) (fail "the text ends too soon"))
                       ((char= c #\{) (obj)) ((char= c #\[) (arr)) ((char= c #\") (str))
                       ((char= c #\t) (literal "true" :true)) ((char= c #\f) (literal "false" :false)) ((char= c #\n) (literal "null" :null))
                       (t (num))))))
      (let ((v (val)))
        (ws)
        (when (< i n) (fail "unexpected text after the value"))
        v))))

(defun %json-string (s out)
  (write-char #\" out)
  (dotimes (k (length s))
    (let* ((c (char s k)) (code (char-code c)))
      (cond ((char= c #\") (write-string "\\\"" out)) ((char= c #\\) (write-string "\\\\" out))
            ((= code 10) (write-string "\\n" out)) ((= code 13) (write-string "\\r" out)) ((= code 9) (write-string "\\t" out))
            ((< code 32) (format out "\\u~4,'0X" code))
            (t (write-char c out)))))
  (write-char #\" out))

(defun json-write (value &optional (indent 1))
  "VALUE (the Lisp forms of JSON-PARSE) as JSON text, laid out the way Jupyter does it: INDENT spaces a level, one array element or
object member to a line, empty arrays and objects as [] and {}."
  (let ((out (make-string-output-stream)))
    (labels ((pad (level) (dotimes (k (* indent level)) (write-char #\Space out)))
             (put (v level)
               (cond ((eq v :true) (write-string "true" out)) ((eq v :false) (write-string "false" out)) ((eq v :null) (write-string "null" out))
                     ((stringp v) (%json-string v out))
                     ((integerp v) (format out "~D" v))
                     ((floatp v) (write-string (let* ((s (princ-to-string v)) (d (position #\d s :test #'char-equal))) (if d (subseq s 0 d) s)) out))
                     ((json-array-p v)
                      (if (= (length v) 0)
                          (write-string "[]" out)
                          (progn (write-string "[" out)
                                 (dotimes (k (length v))
                                   (when (> k 0) (write-string "," out))
                                   (terpri out) (pad (+ level 1)) (put (aref v k) (+ level 1)))
                                 (terpri out) (pad level) (write-string "]" out))))
                     ((json-object-p v)
                      (if (null (cdr v))
                          (write-string "{}" out)
                          (let ((first t))
                            (write-string "{" out)
                            (dolist (pr (cdr v))
                              (unless first (write-string "," out))
                              (setq first nil)
                              (terpri out) (pad (+ level 1)) (%json-string (car pr) out) (write-string ": " out) (put (cdr pr) (+ level 1)))
                            (terpri out) (pad level) (write-string "}" out))))
                     (t (error "JSON: cannot write ~S" v)))))
      (put value 0))
    (get-output-stream-string out)))

(defun %json-lines-vector (text)
  "TEXT as the array of lines Jupyter keeps text in: every line but the last ends with a newline."
  (let ((lines (split-lines text)))
    (coerce (loop for l in lines for rest on lines collect (if (cdr rest) (%string-concat l (string #\Newline)) l)) 'vector)))

(defun %json-text (x)
  "The text of a Jupyter text field: a string, or an array of strings to be joined."
  (cond ((stringp x) x)
        ((json-array-p x) (apply #'%string-concat (map 'list (lambda (e) (if (stringp e) e "")) x)))
        (t "")))

;;; ---- base64 ------------------------------------------------------------------------------------------------------------------

(defun base64-decode-string (string)
  "The bytes (a vector of integers 0-255) that the base64 STRING stands for; white space is ignored."
  (let ((out (%png-buffer)) (acc 0) (bits 0))
    (dotimes (k (length string))
      (let* ((c (char string k)) (v (position c *base64-alphabet*)))
        (cond (v (setq acc (+ (* acc 64) v) bits (+ bits 6))
                 (when (>= bits 8)
                   (setq bits (- bits 8))
                   (%png-put out (logand (ash acc (- bits)) 255))
                   (setq acc (logand acc (- (ash 1 bits) 1)))))
              ((member c '(#\= #\Space #\Newline #\Return #\Tab)) nil)
              (t (error "This is not base64: ~A" c)))))
    out))

;;; ---- languages ---------------------------------------------------------------------------------------------------------------

(defparameter *nb-language-aliases*
  '(("lisp" . "lisp") ("common lisp" . "lisp") ("commonlisp" . "lisp") ("common-lisp" . "lisp") ("cl" . "lisp") ("neogenera" . "lisp")
    ("c" . "c") ("pascal" . "pascal") ("prolog" . "prolog") ("forth" . "forth") ("fortran" . "fortran") ("oberon" . "oberon")
    ("asm" . "asm") ("wolfram" . "wolfram") ("wolfram language" . "wolfram") ("mathematica" . "wolfram") ("wl" . "wolfram"))
  "Names other tools use for the notebook languages: (name . language).")

(defun %nb-language-of (name)
  "The notebook language NAME stands for (lisp, wolfram, ...), or NIL."
  (and (stringp name) (cdr (assoc (string-downcase name) *nb-language-aliases* :test #'string=))))

;;; ---- Jupyter: reading ----------------------------------------------------------------------------------------------------------

(defun %ipynb-picture-lines (b64)
  "The lines of a result that shows the PNG picture in the base64 text B64: row markers of a picture held in memory."
  (let* ((img (png-decode-image (base64-decode-string b64)))
         (cols (min 76 (max 8 (ceiling (image-width img) 10))))
         (rows (max 2 (round (* (image-height img) (/ (* cols 10.0) (image-width img))) 20)))
         (ref (format nil "image:~D" (nb-image-number img))))
    (loop for r from 0 below rows collect (nb-image-marker ref r rows cols))))

(defun %ipynb-output-lines (out)
  "The lines of the result that one Jupyter output stands for."
  (let ((type (json-get out "output_type")))
    (cond ((equal type "stream") (let ((tx (string-right-trim '(#\Newline) (%json-text (json-get out "text"))))) (if (string= tx "") nil (split-lines tx))))
          ((member type '("execute_result" "display_data") :test #'equal)
           (let* ((data (json-get out "data")) (png (json-get data "image/png")) (plain (json-get data "text/plain")))
             (cond (png (handler-case (%ipynb-picture-lines (string-trim '(#\Newline #\Space) (%json-text png)))
                          (error () (list "[picture not imported: it is not an 8-bit RGB PNG]"))))
                   (plain (split-lines (string-right-trim '(#\Newline) (%json-text plain))))
                   (t (let ((other (find-if (lambda (pr) (stringp (car pr))) (and (json-object-p data) (cdr data)))))
                        (list (format nil "[~A output not imported]" (if other (car other) "an empty"))))))))
          ((equal type "error") (list (format nil "Error: ~A: ~A" (json-get out "ename" "") (json-get out "evalue" ""))))
          (t nil))))

(defun ipynb->cells (text)
  "The cells of the Jupyter notebook (nbformat 4) in the JSON text TEXT: see the top of 18-nb-interop.lisp for what is kept."
  (let* ((doc (json-parse text)) (cells (json-get doc "cells")) (version (json-get doc "nbformat")))
    (unless (and (json-object-p doc) (json-array-p cells)) (error "This is not a Jupyter notebook: it has no cells"))
    (unless (and (integerp version) (>= version 4)) (error "Only Jupyter notebooks of format 4 or later can be read (this is format ~A)" version))
    (let* ((meta (json-get doc "metadata"))
           (kernel-lang (or (%nb-language-of (json-get (json-get meta "kernelspec") "language"))
                            (%nb-language-of (json-get (json-get meta "language_info") "name"))))
           (kernel-name (or (json-get (json-get meta "kernelspec") "language") (json-get (json-get meta "language_info") "name") "text"))
           (out nil))
      (loop for c across cells
            do (let* ((type (json-get c "cell_type")) (src (string-right-trim '(#\Newline) (%json-text (json-get c "source")))))
                 (cond ((member type '("markdown" "raw") :test #'equal)
                        (unless (string= (string-trim '(#\Space #\Newline #\Tab) src) "") (setq out (cons (make-markdown-cell src) out))))
                       ((equal type "code")
                        (let* ((nm (json-get (json-get c "metadata") "neogenera"))
                               (lang (or (%nb-language-of (json-get nm "language")) kernel-lang)))
                          (if lang
                              (let* ((lines (loop for o across (let ((v (json-get c "outputs"))) (if (json-array-p v) v #()))
                                                  append (%ipynb-output-lines o)))
                                     (cell (make-code-cell src lang (and lines (join-lines lines)))) (attrs (json-get nm "attrs")))
                                (when (and (stringp attrs) (> (length attrs) 0)) (setf (nbc-attrs cell) attrs))
                                (setq out (cons cell out)))
                              (setq out (cons (make-markdown-cell (join-lines (%nb-fence-lines kernel-name src))) out))))))))
      (nreverse out))))

;;; ---- Jupyter: writing ------------------------------------------------------------------------------------------------------------

(defun %ipynb-outputs (text dir)
  "The Jupyter outputs (an array) for the saved result TEXT: its text lines as streams, its pictures as PNG outputs."
  (let ((outs nil) (lines nil))
    (flet ((flush () (when lines
                       (setq outs (cons (list :object (cons "output_type" "stream") (cons "name" "stdout")
                                              (cons "text" (%json-lines-vector (join-lines (reverse lines)))))
                                        outs)
                             lines nil))))
      (dolist (item (nb-output-items text))
        (if (eq (car item) :text)
            (setq lines (cons (cadr item) lines))
            (let ((img (nb-resolve-image (second item) dir)))
              (flush)
              (if img
                  (setq outs (cons (list :object (cons "output_type" "display_data")
                                         (cons "data" (list :object (cons "image/png" (base64-encode-bytes (png-encode-image img)))
                                                            (cons "text/plain" (vector "<picture>"))))
                                         (cons "metadata" (list :object)))
                                   outs))
                  (setq lines (cons "[picture not available]" lines))))))
      (flush))
    (coerce (nreverse outs) 'vector)))

(defun cells->ipynb (cells &optional dir)
  "The Jupyter notebook (nbformat 4.4, as JSON text) for the notebook CELLS.  DIR is the directory of the notebook file, where the
pictures of saved results are read from.  The language and attributes of each code cell are kept in its metadata."
  (let* ((first-lang (let ((c (find :code cells :key #'nbc-kind))) (if c (nbc-lang c) "lisp")))
         (jcells (mapcar (lambda (c)
                           (if (eq (nbc-kind c) :markdown)
                               (list :object (cons "cell_type" "markdown") (cons "metadata" (list :object)) (cons "source" (%json-lines-vector (nbc-source c))))
                               (list :object (cons "cell_type" "code") (cons "execution_count" :null)
                                     (cons "metadata" (list :object (cons "neogenera" (list* :object (cons "language" (nbc-lang c))
                                                                                         (and (nbc-attrs c) (list (cons "attrs" (nbc-attrs c))))))))
                                     (cons "outputs" (if (nbc-output c) (%ipynb-outputs (nbc-output c) dir) (vector)))
                                     (cons "source" (%json-lines-vector (nbc-source c))))))
                         cells)))
    (%string-concat
     (json-write (list :object (cons "cells" (coerce jcells 'vector))
                       (cons "metadata" (list :object (cons "kernelspec" (list :object (cons "display_name" "NeoGenera") (cons "language" first-lang) (cons "name" "neogenera")))
                                              (cons "language_info" (list :object (cons "name" first-lang)))))
                       (cons "nbformat" 4) (cons "nbformat_minor" 4)))
     (string #\Newline))))

;;; ---- R Markdown --------------------------------------------------------------------------------------------------------------------

(defun %rmd-unquote (s)
  (let ((s (string-trim '(#\Space #\Tab) s)))
    (if (and (>= (length s) 2) (member (char s 0) '(#\" #\')) (char= (char s 0) (char s (- (length s) 1)))) (subseq s 1 (- (length s) 1)) s)))

(defun %rmd-split-options (text)
  "TEXT, the options of a chunk header, cut at the commas that are not inside quotes or brackets."
  (let ((parts nil) (cur (make-string-output-stream)) (quote nil) (depth 0))
    (dotimes (k (length text))
      (let ((c (char text k)))
        (cond (quote (write-char c cur) (when (char= c quote) (setq quote nil)))
              ((member c '(#\" #\')) (setq quote c) (write-char c cur))
              ((member c '(#\( #\[ #\{)) (setq depth (+ depth 1)) (write-char c cur))
              ((member c '(#\) #\] #\})) (setq depth (- depth 1)) (write-char c cur))
              ((and (char= c #\,) (= depth 0)) (setq parts (cons (get-output-stream-string cur) parts)))
              (t (write-char c cur)))))
    (setq parts (cons (get-output-stream-string cur) parts))
    (mapcar (lambda (p) (string-trim '(#\Space #\Tab) p)) (nreverse parts))))

(defun %rmd-true-p (v) (member (string-upcase v) '("TRUE" "T") :test #'string=))
(defun %rmd-false-p (v) (member (string-upcase v) '("FALSE" "F") :test #'string=))

(defun %rmd-option->attr (name value)
  "The notebook cell option that the chunk option NAME=VALUE means, as a word, or NIL if it means nothing here."
  (let ((v (%rmd-unquote value)))
    (cond ((member name '("echo" "eval" "include") :test #'string=)
           (cond ((%rmd-true-p v) (format nil "~A=true" name)) ((%rmd-false-p v) (format nil "~A=false" name))))
          ((string= name "results") (and (member v '("hide" "asis") :test #'string=) (format nil "results=~A" v)))
          ((member name '("fig.width" "fig.height") :test #'string=)
           (let ((x (ignore-errors (let ((*read-default-float-format* 'double-float)) (read-from-string v)))))
             (and (realp x) (> x 0) (format nil "~A=~D" name (max 1 (round (* 96 x)))))))
          ((string= name "fig.align") (and (member v '("left" "center" "right") :test #'string=) (format nil "fig.align=~A" v)))
          ((string= name "fig.cap") (and (> (length v) 0) (format nil "fig.cap=~A" (substitute #\_ #\Space v))))
          ((string= name "label") (and (%nb-name-valid-p v) (format nil "name=~A" v))))))

(defun %rmd-chunk-line (line)
  "If LINE opens an R Markdown chunk, (values ticks engine header-rest); the engine is its language, the rest what follows it."
  (let ((n (length line)) (k 0))
    (loop while (and (< k n) (char= (char line k) #\`)) do (setq k (+ k 1)))
    (when (and (>= k 3) (< k n) (char= (char line k) #\{))
      (let* ((close (position #\} line :from-end t)))
        (when (and close (> close k) (= (length (string-trim '(#\Space #\Tab #\Return) (subseq line (+ close 1)))) 0))
          (let* ((inner (string-trim '(#\Space #\Tab) (subseq line (+ k 1) close)))
                 (e (or (position-if (lambda (c) (member c '(#\Space #\,))) inner) (length inner))))
            (values k (subseq inner 0 e) (subseq inner e))))))))

(defun %rmd-chunk-attrs (rest)
  "The notebook attributes (a string, or NIL) for the chunk header text REST that follows the engine."
  (let* ((parts (%rmd-split-options rest)) (words nil))
    (when (and parts (> (length (car parts)) 0) (not (find #\= (car parts))))              ; the label: {r label, ...}
      (let ((attr (%rmd-option->attr "label" (car parts)))) (when attr (setq words (list attr))))
      (setq parts (cdr parts)))
    (dolist (p parts)
      (let ((eq-pos (position #\= p)))
        (when eq-pos
          (let ((attr (%rmd-option->attr (string-trim '(#\Space) (subseq p 0 eq-pos)) (subseq p (+ eq-pos 1)))))
            (when attr (setq words (append words (list attr))))))))
    (and words (%join-strings words " "))))

(defun rmd->notebook-text (text)
  "The R Markdown TEXT as notebook text: each chunk in a notebook language becomes a fence of that language with the chunk's
options turned into cell options; other chunks are left as they are."
  (let ((out nil) (in-fence nil))
    (dolist (line (split-lines text))
      (let ((ticks (let ((k 0)) (loop while (and (< k (length line)) (char= (char line k) #\`)) do (setq k (+ k 1))) k)))
        (cond (in-fence (when (and (>= ticks in-fence) (= (length (string-trim '(#\Space #\Tab #\Return #\`) line)) 0)) (setq in-fence nil))
                        (setq out (cons line out)))
              ((>= ticks 3)
               (setq in-fence ticks)
               (multiple-value-bind (tk engine rest) (%rmd-chunk-line line)
                 (let ((lang (and tk (%nb-language-of engine))))
                   (if lang
                       (let ((attrs (%rmd-chunk-attrs rest)))
                         (setq out (cons (format nil "~A~A~@[ ~A~]" (make-string tk :initial-element #\`) lang attrs) out)))
                       (setq out (cons line out))))))
              (t (setq out (cons line out))))))
    (join-lines (nreverse out))))

(defun %rmd-header (cell)
  "The chunk header text {lang label, options} for code CELL."
  (let ((label (nb-cell-name cell)) (opts nil))
    (dolist (w (%split-string (or (nbc-attrs cell) "") #\Space))
      (let ((eq-pos (position #\= w)))
        (when (and eq-pos (> (length w) (+ eq-pos 1)))
          (let ((name (subseq w 0 eq-pos)) (v (subseq w (+ eq-pos 1))))
            (cond ((member name '("echo" "eval" "include") :test #'string=)
                   (when (member v '("true" "false") :test #'string=) (setq opts (cons (format nil "~A=~A" name (string-upcase v)) opts))))
                  ((string= name "results") (when (member v '("hide" "asis") :test #'string=) (setq opts (cons (format nil "results='~A'" v) opts))))
                  ((member name '("fig.width" "fig.height") :test #'string=)
                   (let ((px (parse-integer v :junk-allowed t)))
                     (when px (setq opts (cons (format nil "~A=~A" name (let ((s (format nil "~,2F" (/ px 96.0)))) (string-right-trim "." (string-right-trim "0" s)))) opts)))))
                  ((string= name "fig.align") (when (member v '("left" "center" "right") :test #'string=) (setq opts (cons (format nil "fig.align='~A'" v) opts))))
                  ((string= name "fig.cap") (setq opts (cons (format nil "fig.cap=\"~A\"" (substitute #\Space #\_ v)) opts))))))))
    (format nil "{~A~@[ ~A~]~{, ~A~}}" (nbc-lang cell) label (nreverse opts))))

(defun cells->rmd (cells)
  "The R Markdown text for the notebook CELLS: commentary as it is (front matter first), each code cell as a chunk with its options;
results are not written."
  (let ((parts nil))
    (dolist (c cells)
      (setq parts (cons (if (eq (nbc-kind c) :markdown)
                            (nbc-source c)
                            (let ((ticks (make-string (%nb-fence-length (nbc-source c)) :initial-element #\`)))
                              (join-lines (append (list (%string-concat ticks (%rmd-header c)))
                                                  (if (string= (nbc-source c) "") nil (split-lines (nbc-source c)))
                                                  (list ticks)))))
                        parts)))
    (%string-concat (%join-strings (nreverse parts) (format nil "~%~%")) (string #\Newline))))

;;; ---- files ---------------------------------------------------------------------------------------------------------------------------

(defun %nb-file-kind (path)
  "What kind of notebook file PATH names, by its type: :IPYNB, :RMD, or :MARKDOWN."
  (let ((p (string-downcase path)))
    (cond ((%ends-with p ".ipynb") :ipynb) ((%ends-with p ".rmd") :rmd) (t :markdown))))

(defun import-notebook (path &optional output)
  "Read the Jupyter notebook or R Markdown file PATH and write it as a notebook (Markdown) file, OUTPUT (default: PATH with the type
.md; never over a file that is there).  Returns the file written."
  (let* ((kind (%nb-file-kind path))
         (out (or output (let ((dot (position #\. path :from-end t))) (%string-concat (if dot (subseq path 0 dot) path) ".md")))))
    (when (eq kind :markdown) (error "~A is not a Jupyter (.ipynb) or R Markdown (.Rmd) file" path))
    (when (probe-file out) (error "~A is already there: give another name or remove it" out))
    (write-notebook out (read-notebook path))
    out))

(define-command (import-notebook :documentation "Turn a Jupyter (.ipynb) or R Markdown (.Rmd) file into a notebook (.md) and open it: :import-notebook FILE")
    ((file pathname :prompt "Jupyter or R Markdown file"))
  (let ((out (import-notebook file)))
    (format t "~&Wrote ~A~%" out)
    (when *wm* (open-notebook *wm* out))))
