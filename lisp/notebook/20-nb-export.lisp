;;;; 20-nb-export.lisp -- notebooks: tangling to source files, and export to HTML and PDF.
;;;;
;;;; TANGLE takes the code cells of one language out of a notebook and writes them, in order, as an ordinary source file;
;;;; commentary cells become comments in that language (a literate program the other way round).  A code cell whose fence
;;;; has the attribute no-tangle is left out.  EXPORT writes the whole notebook, commentary and results, as a standalone
;;;; HTML page or a PDF, reusing the documentation system's renderers.
;;;;
;;;; In a notebook window C-c C-w asks for a format (html, pdf, or a language to tangle) and writes the file next to the
;;;; notebook's own; :export-notebook FILE FORMAT does the same from the Listener.

(in-package :cl)

(defparameter *notebook-language-info*
  '(("lisp" ".lisp" ";; " "") ("c" ".c" "// " "") ("pascal" ".pas" "{ " " }") ("prolog" ".pl" "% " "")
    ("forth" ".fs" "\\ " "") ("fortran" ".f" "C     " "") ("oberon" ".Mod" "(* " " *)") ("asm" ".asm" "; " ""))
  "For each notebook language: its file type, and the text that starts and ends a comment line.")

(defun notebook-file-type (lang)
  "The file type (such as \".c\") that tangled code in LANG is written to."
  (cadr (assoc lang *notebook-language-info* :test #'string=)))

(defun %nb-tangle-p (cell lang)
  (and (eq (nbc-kind cell) :code) (string= (nbc-lang cell) lang)
       (not (member "no-tangle" (%split-string (or (nbc-attrs cell) "") #\Space) :test #'string=))))

(defun tangle-notebook (cells &key (language "lisp") (comments t) (title nil))
  "The source text of the LANGUAGE code cells of CELLS, in order, separated by blank lines.  With COMMENTS (the default) the
commentary cells are included as comments, and a header line names TITLE."
  (let* ((info (or (assoc language *notebook-language-info* :test #'string=) (error "~A is not a notebook language" language)))
         (open (third info)) (close (fourth info)) (parts nil))
    (flet ((comment (text) (join-lines (mapcar (lambda (l) (%string-concat open l close)) (split-lines text)))))
      (when (and comments title) (setq parts (cons (comment (format nil "Tangled from the notebook: ~A" title)) parts)))
      (dolist (c cells)
        (cond ((%nb-tangle-p c language) (setq parts (cons (nbc-source c) parts)))
              ((and comments (eq (nbc-kind c) :markdown)) (setq parts (cons (comment (nbc-source c)) parts))))))
    (let ((text (%join-strings (reverse parts) (format nil "~%~%"))))
      (if (string= text "") text (%string-concat text (string #\Newline))))))

;;; ---- export ---------------------------------------------------------------------------------------------------

(defun %nb-figures-only (text)
  "The lines of the result TEXT that belong to pictures, as bare markers (the text beside the rows dropped), or NIL if there are none."
  (let ((lines nil))
    (dolist (l (split-lines text))
      (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line l)
        (declare (ignore before after))
        (when ref (setq lines (cons (nb-image-marker ref row rows cols) lines)))))
    (and lines (join-lines (reverse lines)))))

(defun nb-output-parts (cell)
  "What an export shows of the result of code CELL, as a list of (:OUTPUT text) and (:MARKDOWN text) parts, according to its
results option: all of it, only its pictures (results=hide), its printed text read as Markdown (results=asis: such a cell does not
echo its values, only what it prints), or nothing."
  (let ((text (nbc-output cell)))
    (if (null text)
        nil
        (case (nb-cell-results cell)
          (:none nil)
          (:hide (let ((f (%nb-figures-only text))) (and f (list (list :output f)))))
          (:asis (let ((parts nil) (md nil))
                   (flet ((flush () (when md (setq parts (cons (list :markdown (join-lines (reverse md))) parts) md nil))))
                     (dolist (item (nb-output-items text))
                       (if (eq (car item) :text)
                           (setq md (cons (cadr item) md))
                           (progn (flush) (setq parts (cons (list :output (join-lines (loop for r from 0 below (third item)
                                                                                              collect (nb-image-marker (second item) r (third item) (fourth item)))))
                                                            parts)))))
                     (flush))
                   (reverse parts)))
          (t (list (list :output text)))))))

(defun notebook->nodes (cells)
  "The documentation nodes of a notebook: its commentary parsed as Markdown (with inline expressions as evaluated, if the notebook
was run), each code cell an (:example source language) unless echo=false, and each saved result an (:example text \"output\"),
as the cell's options say (see NB-CELL-RESULTS)."
  (let ((nodes nil))
    (dolist (c cells)
      (if (eq (nbc-kind c) :markdown)
          (dolist (n (markdown->nodes (nb-cell-display-text c))) (setq nodes (cons n nodes)))
          (progn (when (nb-cell-echo-p c) (setq nodes (cons (list :example (nbc-source c) (nbc-lang c)) nodes)))
                 (dolist (part (nb-output-parts c))
                   (if (eq (car part) :markdown)
                       (dolist (n (markdown->nodes (cadr part))) (setq nodes (cons n nodes)))
                       (setq nodes (cons (if (search "![](" (cadr part)) (list :nb-output (cadr part)) (list :example (cadr part) "output")) nodes)))))))
    (nreverse nodes)))

(defparameter *notebook-html-style*
  ;; Code is wrapped, never cut off or hidden behind a scrollbar, so the page alone is enough to repeat the analysis: the browser wraps
  ;; it only on screen, and copied text keeps the original lines.  Results (wide tables) keep their columns and scroll, except in print.
  "pre.cell{background:#f6f6f0;border-left:4px solid #5b7fa6}pre.output{background:#fff;border-left:4px solid #bbb;color:#333;margin-top:-.4em}
pre.cell,pre.output{padding:.6em .8em;overflow-x:auto}.lang{font:75% sans-serif;color:#668;margin:1em 0 0}
body{max-width:60em}pre.cell{white-space:pre-wrap;overflow-wrap:anywhere}
@media print{body{max-width:none}pre.cell,pre.output{white-space:pre-wrap;overflow-wrap:anywhere;overflow:visible}}
.figure{display:flex;align-items:flex-start;margin:.4em 0}.figure img{display:block;max-width:100%}
pre.axis{margin:0;padding:0 .4em;background:none;border:0;font-size:12px;text-align:right}")

(defvar *nb-export-dir* nil "The directory of the notebook file being exported: the pictures its results name are read from there.")

(defun %nb-figure-html (ref rows cols prefixes suffixes)
  "HTML for a picture of a result: the image (embedded in the page), with the text that stood beside its rows, if there is any, in
columns whose lines are as high as the rows of the picture.  Graphs draw their labels into the picture and have no such text."
  (declare (ignore cols))
  (let ((img (nb-resolve-image ref *nb-export-dir*)))
    (if (null img)
        (format nil "<pre class=\"output\"><code>[picture not available: ~A]</code></pre>~%" (html-escape ref))
        (let ((line (/ (image-height img) (max 1 rows))))
          (flet ((column (texts)
                   (if (some (lambda (p) (> (length (string-trim " " p)) 0)) texts)
                       (format nil "<pre class=\"axis\" style=\"line-height:~Apx\">~A</pre>" line
                               (html-escape (%join-strings (mapcar (lambda (p) (if (string= p "") " " p)) texts) (string #\Newline))))
                       "")))
            (format nil "<div class=\"figure\">~A<img alt=\"graph\" width=\"~D\" height=\"~D\" src=\"data:image/png;base64,~A\">~A</div>~%"
                    (column prefixes) (image-width img) (image-height img) (base64-encode-bytes (png-encode-image img)) (column suffixes)))))))

(defun %nb-output-html (text)
  "HTML for the saved result TEXT: its lines in a box, its pictures (embedded in the page) between them."
  (let ((out (make-string-output-stream)) (lines nil))
    (flet ((flush () (when lines
                       (format out "<pre class=\"output\"><code>~A</code></pre>~%" (html-escape (join-lines (reverse lines))))
                       (setq lines nil))))
      (dolist (item (nb-output-items text))
        (if (eq (car item) :text)
            (setq lines (cons (cadr item) lines))
            (progn (flush) (write-string (apply #'%nb-figure-html (cdr item)) out))))
      (flush))
    (get-output-stream-string out)))

(defun %nb-node-html (n)
  (if (eq (car n) :nb-output)
      (%nb-output-html (cadr n))
      (%nb-node-html-1 n)))

(defun %nb-node-html-1 (n)
  (if (and (eq (car n) :example) (caddr n))
      (if (string= (caddr n) "output")
          (format nil "<pre class=\"output\"><code>~A</code></pre>~%" (html-escape (cadr n)))
          (format nil "<p class=\"lang\">~A</p>~%<pre class=\"cell\"><code>~A</code></pre>~%" (html-escape (caddr n)) (html-escape (cadr n))))
      (nodes->html (list n))))

(defun notebook->html (cells &optional dir)
  "A standalone HTML page showing the notebook CELLS.  DIR is the directory of the notebook file (where the pictures of its
results are read from, if they are not in memory); the pictures are embedded in the page."
  (let ((title (notebook-title cells)) (*nb-export-dir* (or dir *nb-export-dir*)))
    (format nil "<!DOCTYPE html>~%<html lang=\"en\"><head><meta charset=\"utf-8\"><title>~A</title><style>~A~A</style></head><body>~%~A</body></html>~%"
            (html-escape title) *html-style* *notebook-html-style*
            (apply #'%string-concat (mapcar #'%nb-node-html (notebook->nodes cells))))))

(defun %nb-pdf-pieces (line width)
  "LINE cut into pieces of at most WIDTH characters (a PDF page has no room for a longer line of code or output).  A line is broken
after a space when there is one in the second half of the piece, so a word or a symbol (df-col) is not split and the code read from
the page still means what it did; only a run of more than WIDTH / 2 characters without a space is cut where it must be."
  (if (<= (length line) width)
      (list line)
      (let ((pieces nil) (pos 0) (n (length line)))
        (loop (when (>= pos n) (return))
              (let* ((end (min n (+ pos width)))
                     (sp (and (< end n) (position #\Space line :start (+ pos (floor width 2)) :end end :from-end t)))
                     (end (if sp (+ sp 1) end)))
                (setq pieces (cons (subseq line pos end) pieces) pos end)))
        (nreverse pieces))))

(defun %nb-pdf-markdown-lines (title text width)
  "The PDF lines of the Markdown TEXT."
  (nthcdr 2 (doc->lines (%make-doc :name :notebook :title title :nodes (markdown->nodes text)) width)))

(defun %nb-pdf-output-lines (text)
  "The PDF lines of the saved result TEXT: its text lines after a marker, its pictures as (:IMAGE image rows cols prefixes) lines."
  (let ((out nil))
    (dolist (item (nb-output-items text))
      (if (eq (car item) :text)
          (dolist (piece (%nb-pdf-pieces (cadr item) 86))
            (setq out (cons (cons :code (%string-concat "  > " piece)) out)))
          (destructuring-bind (ref rows cols prefixes suffixes) (cdr item)
            (declare (ignore suffixes))
            (let ((img (nb-resolve-image ref *nb-export-dir*)))
              (setq out (cons (if img
                                  (cons :image (list img rows cols prefixes))
                                  (cons :code (format nil "  > [picture not available: ~A]" ref)))
                              out))))))
    (reverse out)))

(defun notebook->pdf-lines (cells &optional (width 90) dir)
  "The lines (style . text) of the notebook CELLS for WRITE-PDF; a picture in a result is a line (:IMAGE image rows cols prefixes).
DIR is the directory of the notebook file, where pictures not in memory are read from.  Code with echo=false and results the
cell's options hide are left out, as in the HTML."
  (let ((title (notebook-title cells)) (lines nil) (*nb-export-dir* (or dir *nb-export-dir*)))
    (setq lines (list (cons :title title) (cons :blank "")))
    (dolist (c cells)
      (if (eq (nbc-kind c) :markdown)
          (setq lines (append lines (%nb-pdf-markdown-lines title (nb-cell-display-text c) width)))
          (progn
            (when (nb-cell-echo-p c)
              (dolist (l (split-lines (nbc-source c)))
                (dolist (piece (%nb-pdf-pieces l 86)) (setq lines (append lines (list (cons :code (%string-concat "    " piece)))))))
              (setq lines (append lines (list (cons :blank "")))))
            (dolist (part (nb-output-parts c))
              (if (eq (car part) :markdown)
                  (setq lines (append lines (%nb-pdf-markdown-lines title (cadr part) width)))
                  (setq lines (append lines (%nb-pdf-output-lines (cadr part)) (list (cons :blank "")))))))))
    lines))

(defun notebook->pdf (cells path &optional dir)
  "Write the notebook CELLS to PATH as a PDF file (DIR: see NOTEBOOK->PDF-LINES)."
  (write-pdf path (notebook->pdf-lines cells 90 dir) (notebook-title cells)))

;;; ---- files ------------------------------------------------------------------------------------------------------

(defun %nb-sibling-path (path type)
  "PATH with its .md or .markdown type replaced by TYPE (a string such as \".html\")."
  (let ((base (cond ((%ends-with path ".markdown") (subseq path 0 (- (length path) 9)))
                    ((%ends-with path ".md") (subseq path 0 (- (length path) 3)))
                    (t path))))
    (%string-concat base type)))

(defun export-notebook (cells path format &key (comments t))
  "Write the notebook CELLS next to the notebook file PATH in FORMAT: \"html\", \"pdf\", or a notebook language to tangle
(\"lisp\", \"c\", ...).  Returns the file written."
  (let ((format (string-downcase format)) (title (notebook-title cells)))
    (cond ((string= format "html") (write-text-file (%nb-sibling-path path ".html") (notebook->html cells (path-directory path))))
          ((string= format "pdf") (notebook->pdf cells (%nb-sibling-path path ".pdf") (path-directory path)))
          ((notebook-file-type format)
           (write-text-file (%nb-sibling-path path (notebook-file-type format))
                            (tangle-notebook cells :language format :comments comments :title title)))
          (t (error "~A is not a format: use html, pdf or one of ~{~A~^, ~}" format (mapcar #'car *notebook-language-info*))))))

(define-command (export-notebook :documentation "Export a notebook: :export-notebook FILE html, pdf, or a language (lisp, c, ...) to tangle")
    ((file pathname :prompt "Notebook file") (format word :default "html"))
  (let ((out (export-notebook (read-notebook file) file format)))
    (format t "~&Wrote ~A~%" out)))

;;; ---- in a notebook window --------------------------------------------------------------------------------------

(defun nb-export (nb format)
  "Export notebook window NB in FORMAT (see EXPORT-NOTEBOOK), next to its file.  A notebook never saved is first saved: the name is asked."
  (cond ((null (nb-path nb))
         (ed-read-string (nb-ned nb) "Save the notebook first, to: "
                         (lambda (path) (when (> (length path) 0) (nb-save nb path) (nb-export nb format)))
                         :completer #'file-completions :initial "./"))
        (t (handler-case (%nb-message nb "Wrote ~A" (export-notebook (nb-cell-list nb) (nb-path nb) format))
             (error (e) (%nb-message nb "~A" e))))))

(defnbcmd nb-export-command (nb)
  (ed-read-string (nb-ned nb) (format nil "Export as (html pdf ~{~A~^ ~}): " (mapcar #'car *notebook-language-info*))
                  (lambda (s) (when (> (length (string-trim " " s)) 0) (nb-export nb (string-trim " " s))))))

(define-key *notebook-map* "C-c C-w" 'nb-export-command)
