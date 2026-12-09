;;;; 00-nb-format.lisp -- notebooks: the file format.
;;;;
;;;; A notebook is an ordinary Markdown file, so it reads well in any editor, diffs cleanly and can be opened as a
;;;; document.  It is a sequence of CELLS:
;;;;
;;;;   * a CODE cell is a fenced block whose info string starts with a notebook language (lisp, c, pascal, prolog,
;;;;     forth, fortran, oberon, asm, wolfram):      ```lisp
;;;;                                        (+ 1 2)
;;;;                                        ```
;;;;     Words after the language are kept as the cell's attributes.  The attribute STATIC makes the block an
;;;;     example to read rather than a cell to run: it stays commentary.
;;;;   * the RESULT of a code cell is saved, optionally, as a fenced block with the info string `output` that comes
;;;;     right after the cell (blank lines may separate them):      ```output
;;;;                                                                => 3
;;;;                                                                ```
;;;;   * everything else -- prose, headings, tables, and fenced blocks in other languages -- is a MARKDOWN cell.
;;;;     A markdown cell runs until the next code cell, so one cell holds many paragraphs.
;;;;
;;;; A fence is three or more backticks at the start of a line and is closed by a line of at least as many (and
;;;; nothing else), so a cell whose text contains ``` is written with a longer fence.  A fence left open runs to the
;;;; end of the file.  Writing normalises layout (one blank line between cells, no blank lines around a cell's text);
;;;; reading what was written gives the same cells back.

(in-package :cl)

(defvar *notebook-languages* '("lisp" "c" "pascal" "prolog" "forth" "fortran" "oberon" "asm" "wolfram")
  "The languages a notebook code cell can be written in: the first word of a code fence's info string.")

(defstruct (nb-cell (:conc-name nbc-) (:constructor %make-nb-cell) (:copier nil))
  kind lang source output attrs (rendered nil))
;;; RENDERED is (source text values) for a commentary cell whose inline expressions have been evaluated: TEXT is SOURCE with each
;;; `r expr` replaced by its value, VALUES the values (strings) in order.  It is only used while SOURCE is still what it was when it
;;; was made.  It is not saved.

(defmethod print-object ((c nb-cell) stream)
  (format stream "#<NB-CELL ~A~A>" (nbc-kind c) (if (eq (nbc-kind c) :code) (format nil " ~A" (nbc-lang c)) "")))

(defun make-markdown-cell (text)
  "A markdown (commentary) cell holding TEXT.  Its text must not contain a fenced block that opens a code cell."
  (%make-nb-cell :kind :markdown :source text))

(defun make-code-cell (source &optional (lang "lisp") output)
  "A code cell in LANG (one of *NOTEBOOK-LANGUAGES*) holding the text SOURCE; OUTPUT is its saved result text, or NIL."
  (unless (member lang *notebook-languages* :test #'string=)
    (error "~A is not a notebook language (one of ~{~A~^, ~})" lang *notebook-languages*))
  (%make-nb-cell :kind :code :lang lang :source source :output output))

;;; ---- reading --------------------------------------------------------------------------------------------

(defun %nb-backtick-run (line)
  "The number of backticks at the start of LINE."
  (let ((n 0) (len (length line)))
    (loop (if (and (< n len) (char= (char line n) #\`)) (setq n (+ n 1)) (return)))
    n))

(defun %nb-fence-open (line)
  "If LINE opens a fenced block, return (values backtick-count info-string); otherwise NIL.  As in Markdown, the info
string of a backtick fence cannot itself contain a backtick."
  (let ((n (%nb-backtick-run line)))
    (when (>= n 3)
      (let ((info (string-trim '(#\Space #\Tab) (subseq line n))))
        (unless (%string-position-char info #\` 0)
          (values n info))))))

(defun %nb-fence-close-p (line n)
  "True if LINE closes a fence opened with N backticks."
  (let ((k (%nb-backtick-run line)))
    (and (>= k n) (= (length (string-trim '(#\Space #\Tab) (subseq line k))) 0))))

(defun %nb-info-words (info)
  "Split a fence's info string: (values language-word-in-lower-case attributes)."
  (let ((sp (position-if (lambda (c) (member c '(#\Space #\Tab))) info)))
    (if sp
        (values (string-downcase (subseq info 0 sp)) (string-trim '(#\Space #\Tab) (subseq info sp)))
        (values (string-downcase info) ""))))

(defun %nb-code-fence-p (word attrs)
  "True if a fence with first info word WORD and attributes ATTRS is a code cell."
  (and (member word *notebook-languages* :test #'string=)
       (not (member "static" (%split-string attrs #\Space) :test #'string=))))

(defun %nb-blank-p (line) (= (length (string-trim '(#\Space #\Tab) line)) 0))

(defun %nb-trim-blank-lines (lines)
  "LINES without the blank lines at its start and end."
  (loop (if (and lines (%nb-blank-p (car lines))) (setq lines (cdr lines)) (return)))
  (setq lines (reverse lines))
  (loop (if (and lines (%nb-blank-p (car lines))) (setq lines (cdr lines)) (return)))
  (reverse lines))

(defun parse-notebook (text)
  "Parse the notebook file text TEXT into a list of cells."
  (let ((lines (mapcar (lambda (l) (let ((n (length l))) (if (and (> n 0) (char= (char l (- n 1)) #\Return)) (subseq l 0 (- n 1)) l)))
                       (split-lines text)))
        (cells nil) (md nil))
    (labels ((flush-md ()
               (let ((src (%nb-trim-blank-lines (reverse md))))
                 (when src (setq cells (cons (make-markdown-cell (join-lines src)) cells))))
               (setq md nil))
             (take-body (n)
               ;; consume lines up to the closing fence: (values body-lines closing-line-or-nil)
               (let ((body nil) (closer nil))
                 (loop (when (null lines) (return))
                       (let ((l (car lines)))
                         (setq lines (cdr lines))
                         (when (%nb-fence-close-p l n) (setq closer l) (return))
                         (setq body (cons l body))))
                 (values (nreverse body) closer)))
             (output-fence-follows ()
               ;; if an `output' fence follows (after blank lines), return its backtick count and drop the lines before it
               (let ((rest lines))
                 (loop (if (and rest (%nb-blank-p (car rest))) (setq rest (cdr rest)) (return)))
                 (when rest
                   (multiple-value-bind (n info) (%nb-fence-open (car rest))
                     (when (and n (string= info "output"))
                       (setq lines (cdr rest))
                       n))))))
      (loop
        (when (null lines) (return))
        (let ((line (car lines)))
          (setq lines (cdr lines))
          (multiple-value-bind (n info) (%nb-fence-open line)
            (if (null n)
                (setq md (cons line md))
                (multiple-value-bind (word attrs) (%nb-info-words info)
                  (if (%nb-code-fence-p word attrs)
                      (progn
                        (flush-md)
                        (let* ((body (take-body n)) (on (output-fence-follows)) (out nil))
                          (when on (setq out (join-lines (take-body on))))
                          (let ((c (make-code-cell (join-lines body) word out)))
                            (setf (nbc-attrs c) (if (string= attrs "") nil attrs))
                            (setq cells (cons c cells)))))
                      ;; any other fenced block is commentary, copied through exactly
                      (progn
                        (setq md (cons line md))
                        (multiple-value-bind (body closer) (take-body n)
                          (dolist (b body) (setq md (cons b md)))
                          (when closer (setq md (cons closer md)))))))))))
      (flush-md))
    (nreverse cells)))

;;; ---- writing --------------------------------------------------------------------------------------------

(defun %nb-fence-length (text)
  "How many backticks a fence around TEXT needs: more than any line of TEXT that is nothing but backticks, and at least 3."
  (let ((best 0))
    (dolist (l (split-lines text))
      (let ((k (%nb-backtick-run l)))
        (when (and (>= k 3) (%nb-fence-close-p l k) (> k best)) (setq best k))))
    (max 3 (+ best 1))))

(defun %nb-fence-lines (info text)
  "The lines of a fenced block with info string INFO around TEXT."
  (let ((ticks (make-string (%nb-fence-length text) #\`)))
    (append (list (%string-concat ticks info))
            (if (string= text "") nil (split-lines text))
            (list ticks))))

(defun %nb-cell-lines (c)
  "The lines a cell is written as (NIL for an empty markdown cell, which is not written)."
  (if (eq (nbc-kind c) :markdown)
      (%nb-trim-blank-lines (split-lines (nbc-source c)))
      (append (%nb-fence-lines (if (nbc-attrs c) (%string-concat (nbc-lang c) " " (nbc-attrs c)) (nbc-lang c)) (nbc-source c))
              (if (nbc-output c) (cons "" (%nb-fence-lines "output" (nbc-output c))) nil))))

(defun notebook-string (cells)
  "The notebook file text for the list of cells CELLS (no final newline)."
  (let ((all nil) (first t))
    (dolist (c cells)
      (let ((lines (%nb-cell-lines c)))
        (when lines
          (unless first (setq all (append all (list ""))))
          (setq first nil)
          (setq all (append all lines)))))
    (join-lines all)))

;;; ---- files ----------------------------------------------------------------------------------------------

(defun read-notebook (path)
  "Read the notebook file PATH: a list of cells.  A file of type .ipynb is read as a Jupyter notebook and one of type .Rmd as R
Markdown (see 18-nb-interop.lisp); any other is a Markdown notebook."
  (let ((text (join-lines (read-file-lines path))))
    (case (%nb-file-kind path)
      (:ipynb (ipynb->cells text))
      (:rmd (parse-notebook (rmd->notebook-text text)))
      (t (parse-notebook text)))))

(defun write-notebook (path cells)
  "Write the list of cells CELLS to the notebook file PATH, in the form its type says: Jupyter (.ipynb, pictures inside), R Markdown
(.Rmd, no results) or a Markdown notebook (pictures in PNG files beside it)."
  (case (%nb-file-kind path)
    (:ipynb (write-text-file path (cells->ipynb cells (path-directory path))))
    (:rmd (write-text-file path (cells->rmd cells)))
    (t (let ((text (notebook-string (nb-externalize-cells path cells))))   ; pictures in results become PNG files beside the notebook
         (write-file-lines path (if (string= text "") nil (split-lines text))))))
  path)

(defun notebook-title (cells)
  "The title of a notebook: the title in its front matter, else the text of the first level-1 heading in its markdown cells, else
\"Untitled\"."
  (multiple-value-bind (meta body) (nb-front-matter cells)
    (or (nb-meta meta "title")
        (dolist (c body "Untitled")
          (when (eq (nbc-kind c) :markdown)
            (dolist (l (split-lines (nbc-source c)))
              (when (and (> (length l) 2) (char= (char l 0) #\#) (char= (char l 1) #\Space))
                (return-from notebook-title (string-trim '(#\Space #\Tab) (subseq l 2))))))))))

;;; ---- cell options -------------------------------------------------------------------------------------------------------
;;; Words of a code fence after the language, written NAME=VALUE, steer how a cell is run and exported (as chunk options do in R
;;; Markdown):  echo=false hides its code in HTML and PDF exports;  results=hide hides what it printed (pictures stay);
;;; results=asis treats what it printed as Markdown;  output=false hides all of its result;  include=false hides code and result;
;;; eval=false stops it from being run.  The window always shows everything.

(defun nb-cell-option (cell name)
  "The value (a string) of the option NAME=value on code cell CELL's fence, or NIL."
  (let ((prefix (%string-concat name "=")))
    (dolist (w (%split-string (or (nbc-attrs cell) "") #\Space) nil)
      (when (and (> (length w) (length prefix)) (string-equal (subseq w 0 (length prefix)) prefix))
        (return (subseq w (length prefix)))))))

(defun %nb-option-false-p (cell name)
  (let ((v (nb-cell-option cell name))) (and v (member (string-downcase v) '("false" "no" "0" "f" "off") :test #'string=) t)))

(defun nb-cell-echo-p (cell)
  "True if CELL's code is shown in exports (not echo=false or include=false)."
  (not (or (%nb-option-false-p cell "echo") (%nb-option-false-p cell "include"))))

(defun nb-cell-eval-p (cell)
  "True if CELL is run when the notebook runs (not eval=false)."
  (not (%nb-option-false-p cell "eval")))

(defun nb-cell-results (cell)
  "What exports show of CELL's result: :SHOW, :HIDE (pictures only), :ASIS (printed text is Markdown) or :NONE."
  (cond ((or (%nb-option-false-p cell "include") (%nb-option-false-p cell "output")) :none)
        ((string-equal (or (nb-cell-option cell "results") "") "hide") :hide)
        ((string-equal (or (nb-cell-option cell "results") "") "asis") :asis)
        (t :show)))

;;; ---- inline expressions ---------------------------------------------------------------------------------------------------
;;; In commentary, a code span that starts with r and a space, `r (length xs)`, is an inline expression: a notebook that has been
;;; run shows and exports its value in place of the span.  Spans inside fenced blocks are left alone.

(defun nb-expand-inline (text fn)
  "TEXT with every inline expression span `r EXPR` replaced by (funcall FN \"EXPR\"), a string.  Returns (values new-text count)."
  (let ((out (make-string-output-stream)) (count 0) (lines (split-lines text)) (fence nil) (first t))
    (dolist (line lines)
      (unless first (write-char #\Newline out))
      (setq first nil)
      (multiple-value-bind (n info) (%nb-fence-open line)
        (declare (ignore info))
        (cond ((and fence (%nb-fence-close-p line fence)) (setq fence nil) (write-string line out))
              (fence (write-string line out))
              (n (setq fence n) (write-string line out))
              (t (let ((i 0) (len (length line)))
                   (loop (when (>= i len) (return))
                         (let ((c (char line i)))
                           (if (char= c #\`)
                               (let* ((run (let ((k i)) (loop (if (and (< k len) (char= (char line k) #\`)) (setq k (+ k 1)) (return))) (- k i)))
                                      (close (let ((k (+ i run)) (found nil))
                                               (loop (when (>= k len) (return))
                                                     (if (char= (char line k) #\`)
                                                         (let ((r (let ((m k)) (loop (if (and (< m len) (char= (char line m) #\`)) (setq m (+ m 1)) (return))) (- m k))))
                                                           (if (= r run) (progn (setq found k) (return)) (setq k (+ k r))))
                                                         (setq k (+ k 1))))
                                               found)))
                                 (if (null close)
                                     (progn (write-string (subseq line i (+ i run)) out) (setq i (+ i run)))
                                     (let ((body (subseq line (+ i run) close)))
                                       (if (and (= run 1) (> (length body) 2) (char= (char body 0) #\r) (char= (char body 1) #\Space))
                                           (progn (write-string (funcall fn (string-trim " " (subseq body 2))) out) (setq count (+ count 1)))
                                           (write-string (subseq line i (+ close run)) out))
                                       (setq i (+ close run)))))
                               (progn (write-char c out) (setq i (+ i 1)))))))))))
    (values (get-output-stream-string out) count)))

(defun nb-cell-display-text (cell)
  "The text of commentary CELL as it is shown and exported: its inline expressions' values if they have been worked out for the
cell as it is now, else its source."
  (let ((r (nbc-rendered cell)))
    (if (and r (string= (first r) (nbc-source cell))) (second r) (nbc-source cell))))
