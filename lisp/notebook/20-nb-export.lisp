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

(defun notebook->nodes (cells)
  "The documentation nodes of a notebook: its commentary parsed as Markdown, each code cell an (:example source language) and
each saved result an (:example text \"output\")."
  (let ((nodes nil))
    (dolist (c cells)
      (if (eq (nbc-kind c) :markdown)
          (dolist (n (markdown->nodes (nbc-source c))) (setq nodes (cons n nodes)))
          (progn (setq nodes (cons (list :example (nbc-source c) (nbc-lang c)) nodes))
                 (when (nbc-output c) (setq nodes (cons (list :example (nbc-output c) "output") nodes))))))
    (nreverse nodes)))

(defparameter *notebook-html-style*
  "pre.cell{background:#f6f6f0;border-left:4px solid #5b7fa6}pre.output{background:#fff;border-left:4px solid #bbb;color:#333;margin-top:-.4em}
pre.cell,pre.output{padding:.6em .8em;overflow-x:auto}.lang{font:75% sans-serif;color:#668;margin:1em 0 0}")

(defun %nb-node-html (n)
  (if (and (eq (car n) :example) (caddr n))
      (if (string= (caddr n) "output")
          (format nil "<pre class=\"output\"><code>~A</code></pre>~%" (html-escape (cadr n)))
          (format nil "<p class=\"lang\">~A</p>~%<pre class=\"cell\"><code>~A</code></pre>~%" (html-escape (caddr n)) (html-escape (cadr n))))
      (nodes->html (list n))))

(defun notebook->html (cells)
  "A standalone HTML page showing the notebook CELLS."
  (let ((title (notebook-title cells)))
    (format nil "<!DOCTYPE html>~%<html lang=\"en\"><head><meta charset=\"utf-8\"><title>~A</title><style>~A~A</style></head><body>~%~A</body></html>~%"
            (html-escape title) *html-style* *notebook-html-style*
            (apply #'%string-concat (mapcar #'%nb-node-html (notebook->nodes cells))))))

(defun notebook->pdf-lines (cells &optional (width 90))
  "The lines (style . text) of the notebook CELLS for WRITE-PDF."
  (let ((lines (list (cons :title (notebook-title cells)) (cons :blank ""))))
    (dolist (c cells)
      (if (eq (nbc-kind c) :markdown)
          (setq lines (append lines (nthcdr 2 (doc->lines (%make-doc :name :notebook :title "" :nodes (markdown->nodes (nbc-source c))) width))))
          (progn
            (dolist (l (split-lines (nbc-source c))) (setq lines (append lines (list (cons :code (%string-concat "    " l))))))
            (setq lines (append lines (list (cons :blank ""))))
            (when (nbc-output c)
              (dolist (l (split-lines (nbc-output c))) (setq lines (append lines (list (cons :code (%string-concat "  > " l))))))
              (setq lines (append lines (list (cons :blank ""))))))))
    lines))

(defun notebook->pdf (cells path)
  "Write the notebook CELLS to PATH as a PDF file."
  (write-pdf path (notebook->pdf-lines cells) (notebook-title cells)))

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
    (cond ((string= format "html") (write-text-file (%nb-sibling-path path ".html") (notebook->html cells)))
          ((string= format "pdf") (notebook->pdf cells (%nb-sibling-path path ".pdf")))
          ((notebook-file-type format)
           (write-text-file (%nb-sibling-path path (notebook-file-type format))
                            (tangle-notebook cells :language format :comments comments :title title)))
          (t (error "~A is not a format: use html, pdf or one of ~{~A~^, ~}" format (mapcar #'car *notebook-language-info*))))))

(define-command (export-notebook :documentation "Export a notebook: :export-notebook FILE html, pdf, or a language (lisp, c, ...) to tangle")
    ((file string :prompt "Notebook file") (format word :default "html"))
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
