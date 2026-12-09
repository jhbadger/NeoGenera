;;;; notebook-interop-tests.lisp -- JSON, base64, Jupyter (.ipynb) and R Markdown (.Rmd) notebooks, and the files and commands that use them.
;;;; Uses test-tmp (core-tests.lisp), type-line and screen-has (ui-tests.lisp), %nbw-open (notebook-window-tests.lisp).

(in-package :cl)

(defun %nbi-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))

(deftest json-reading
  (is-equal 42 (json-parse "42"))
  (is-equal -7 (json-parse " -7 "))
  (is-equal 1.5d0 (json-parse "1.5"))
  (is-equal 1500.0d0 (json-parse "1.5e3"))
  (is-equal 0.025d0 (json-parse "2.5E-2"))
  (is-equal :true (json-parse "true")) (is-equal :false (json-parse "false")) (is-equal :null (json-parse "null"))
  (is-equal "hi" (json-parse "\"hi\""))
  (is-equal (format nil "a~%b") (json-parse "\"a\\nb\""))
  (is-equal "q\"b\\s/" (json-parse "\"q\\\"b\\\\s\\/\""))
  (is-equal (format nil "~C" (code-char 9)) (json-parse "\"\\t\""))
  (is-equal (utf8-from-codes (list 233)) (json-parse "\"\\u00e9\""))                       ; strings are UTF-8 bytes here
  (is-equal (utf8-from-codes (list #x1F600)) (json-parse "\"\\ud83d\\ude00\""))             ; a surrogate pair is one character
  (is-equal "naïve" (json-parse "\"naïve\""))                                              ; text already in UTF-8 passes through
  (is-equal 0 (length (json-parse "[]"))) (is (json-array-p (json-parse "[]")))
  (is-equal '(1 2 3) (coerce (json-parse "[1, 2,3 ]") 'list))
  (is-equal '(:object) (json-parse "{}"))
  (let ((o (json-parse "{\"a\": 1, \"b\": [true, null], \"c\": {\"d\": \"x\"}}")))
    (is (json-object-p o))
    (is-equal 1 (json-get o "a"))
    (is-equal '(:true :null) (coerce (json-get o "b") 'list))
    (is-equal "x" (json-get (json-get o "c") "d"))
    (is-equal nil (json-get o "missing")) (is-equal :dflt (json-get o "missing" :dflt))
    (is-equal '("a" "b" "c") (mapcar #'car (cdr o))))                                      ; members keep their order
  (is-equal "x" (json-get (json-parse "{\"k\": \"x\"}") "k"))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "{")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "[1,]")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "tru")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "1 2")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "\"open")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "{\"a\" 1}")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "\"\\q\"")))))
  (is (search "JSON" (%nbi-error (lambda () (json-parse "")))))
  (is (search "at character" (%nbi-error (lambda () (json-parse "[1, x]"))))))

(deftest json-writing
  (is-equal "42" (json-write 42)) (is-equal "true" (json-write :true)) (is-equal "null" (json-write :null))
  (is-equal "\"a\\nb\\\"c\\\\\"" (json-write (format nil "a~%b\"c\\")))
  (is-equal "[]" (json-write (vector))) (is-equal "{}" (json-write (list :object)))
  (is-equal (format nil "[~% 1,~% 2~%]") (json-write (vector 1 2)))
  (is-equal (format nil "{~% \"a\": 1,~% \"b\": [~%  true~% ]~%}") (json-write (list :object (cons "a" 1) (cons "b" (vector :true)))))
  (is-equal "1.5" (json-write 1.5d0))
  (is-equal "\"\\u0001\"" (json-write (string (code-char 1))))
  (is (search "naïve" (json-write "naïve")))
  ;; what is written reads back the same
  (let ((v (list :object (cons "s" (format nil "line1~%\"two\"	tab")) (cons "n" (vector 1 -2 3.25d0 :true :false :null)) (cons "o" (list :object (cons "k" (vector)))))))
    (let ((back (json-parse (json-write v))))
      (is-equal (format nil "line1~%\"two\"~Ctab" (code-char 9)) (json-get back "s"))
      (is-equal '(1 -2 3.25d0 :true :false :null) (coerce (json-get back "n") 'list))
      (is (json-array-p (json-get (json-get back "o") "k")))
      (is-equal (json-write v) (json-write back))                                           ; text, array and object all come back as they went
      (is-equal (json-write v) (json-write (json-parse (json-write v 4)))))))

(deftest base64-decoding
  (is-equal '(77 97 110) (coerce (base64-decode-string "TWFu") 'list))
  (is-equal '(77 97) (coerce (base64-decode-string "TWE=") 'list))
  (is-equal '(77) (coerce (base64-decode-string "TQ==") 'list))
  (is-equal '() (coerce (base64-decode-string "") 'list))
  (is-equal '(77 97 110) (coerce (base64-decode-string (format nil "TW~%Fu")) 'list))             ; line breaks are ignored
  (is (search "not base64" (%nbi-error (lambda () (base64-decode-string "T!Fu")))))
  (dolist (len '(0 1 2 3 4 5 17 100))
    (let ((bytes (coerce (loop for i below len collect (mod (* i 37) 256)) 'vector)))
      (is-equal (coerce bytes 'list) (coerce (base64-decode-string (base64-encode-bytes bytes)) 'list)))))

(defun %nbi-picture-output (img &optional (rows 2) (cols 6))
  (join-lines (loop for r below rows collect (nb-image-marker (format nil "image:~D" (nb-image-number img)) r rows cols))))

(defparameter *nbi-jupyter*
  (format nil "{~% \"cells\": [~%  {\"cell_type\": \"markdown\", \"metadata\": {}, \"source\": [\"# Title\\n\", \"\\n\", \"Some words.\"]},~%  {\"cell_type\": \"code\", \"execution_count\": 1, \"metadata\": {}, \"outputs\": [{\"output_type\": \"stream\", \"name\": \"stdout\", \"text\": [\"hello\\n\"]}, {\"output_type\": \"execute_result\", \"execution_count\": 1, \"data\": {\"text/plain\": [\"3\"]}, \"metadata\": {}}], \"source\": \"(+ 1 2)\"},~%  {\"cell_type\": \"raw\", \"metadata\": {}, \"source\": \"raw text\"},~%  {\"cell_type\": \"code\", \"execution_count\": null, \"metadata\": {\"neogenera\": {\"language\": \"wolfram\", \"attrs\": \"name=w echo=false\"}}, \"outputs\": [{\"output_type\": \"error\", \"ename\": \"Oops\", \"evalue\": \"bad\", \"traceback\": []}, {\"output_type\": \"display_data\", \"data\": {\"text/html\": \"<b>x</b>\"}, \"metadata\": {}}], \"source\": [\"Integrate[x, x]\"]},~%  {\"cell_type\": \"markdown\", \"metadata\": {}, \"source\": \"\"}~% ],~% \"metadata\": {\"kernelspec\": {\"display_name\": \"NeoGenera\", \"language\": \"lisp\", \"name\": \"neogenera\"}},~% \"nbformat\": 4, \"nbformat_minor\": 4~%}"))

(deftest jupyter-reading
  (let ((cells (ipynb->cells *nbi-jupyter*)))
    (is-equal '(:markdown :code :markdown :code) (mapcar #'nbc-kind cells))                  ; the empty markdown cell is dropped
    (is-equal (format nil "# Title~%~%Some words.") (nbc-source (nth 0 cells)))
    (is-equal "(+ 1 2)" (nbc-source (nth 1 cells)))
    (is-equal "lisp" (nbc-lang (nth 1 cells)))                                              ; the kernel's language
    (is-equal (format nil "hello~%3") (nbc-output (nth 1 cells)))
    (is-equal "raw text" (nbc-source (nth 2 cells)))
    (is-equal "wolfram" (nbc-lang (nth 3 cells)))                                           ; the notebook's own metadata wins
    (is-equal "name=w echo=false" (nbc-attrs (nth 3 cells)))
    (is-equal "w" (nb-cell-name (nth 3 cells)))
    (is (search "Error: Oops: bad" (nbc-output (nth 3 cells))))
    (is (search "[text/html output not imported]" (nbc-output (nth 3 cells)))))
  ;; code in a language the notebook does not have is kept as commentary, with its fence
  (let ((cells (ipynb->cells "{\"cells\": [{\"cell_type\": \"code\", \"metadata\": {}, \"outputs\": [], \"source\": [\"print(1)\"]}], \"metadata\": {\"kernelspec\": {\"language\": \"python\", \"name\": \"python3\"}}, \"nbformat\": 4}")))
    (is-equal '(:markdown) (mapcar #'nbc-kind cells))
    (is-equal (format nil "```python~%print(1)~%```") (nbc-source (car cells))))
  ;; no kernel language and no notebook metadata: the code is kept as commentary
  (is-equal '(:markdown) (mapcar #'nbc-kind (ipynb->cells "{\"cells\": [{\"cell_type\": \"code\", \"source\": \"x\"}], \"nbformat\": 4}")))
  (is (search "no cells" (%nbi-error (lambda () (ipynb->cells "{\"nbformat\": 4}")))))
  (is (search "format 4 or later" (%nbi-error (lambda () (ipynb->cells "{\"cells\": [], \"nbformat\": 3}")))))
  (is (search "JSON" (%nbi-error (lambda () (ipynb->cells "not json")))))
  ;; a picture: 8-bit RGB PNG output becomes rows of a picture in the result; other PNGs are noted
  (let* ((img (make-image 40 20 (rgb 5 6 7)))
         (b64 (base64-encode-bytes (png-encode-image img)))
         (cells (ipynb->cells (format nil "{\"cells\": [{\"cell_type\": \"code\", \"metadata\": {}, \"outputs\": [{\"output_type\": \"display_data\", \"data\": {\"image/png\": \"~A\", \"text/plain\": [\"<Figure>\"]}, \"metadata\": {}}, {\"output_type\": \"display_data\", \"data\": {\"image/png\": \"AAAA\"}, \"metadata\": {}}], \"source\": \"x\"}], \"metadata\": {\"kernelspec\": {\"language\": \"lisp\"}}, \"nbformat\": 4}" b64))))
    (let ((items (nb-output-items (nbc-output (car cells)))))
      (is-equal :figure (car (first items)))
      (let ((pic (nb-resolve-image (second (first items)) nil)))
        (is (and pic (= 40 (image-width pic)) (= 20 (image-height pic)))))
      (is (find-if (lambda (i) (and (eq (car i) :text) (search "not imported" (cadr i)))) items))
      (is (not (find-if (lambda (i) (and (eq (car i) :text) (search "<Figure>" (cadr i)))) items))))))     ; the text stand-in for the picture is not shown too

(deftest jupyter-writing-and-round-trip
  (let* ((img (make-image 40 20 (rgb 5 6 7)))
         (cells (list (make-markdown-cell (format nil "# Title~%~%words"))
                      (make-code-cell "(+ 1 2)" "lisp" (format nil "hello~%=> 3"))
                      (make-code-cell "Integrate[x, x]" "wolfram" "=> x^2/2")
                      (make-code-cell "(plot)" "lisp" (%nbi-picture-output img))
                      (make-code-cell "int x;" "c")))
         (_ (setf (nbc-attrs (nth 2 cells)) "name=w echo=false"))
         (text (cells->ipynb cells)))
    (declare (ignore _))
    (let ((doc (json-parse text)))
      (is-equal 4 (json-get doc "nbformat")) (is-equal 4 (json-get doc "nbformat_minor"))
      (is-equal "neogenera" (json-get (json-get (json-get doc "metadata") "kernelspec") "name"))
      (is-equal "lisp" (json-get (json-get (json-get doc "metadata") "kernelspec") "language"))
      (is-equal 5 (length (json-get doc "cells")))
      (let ((c0 (aref (json-get doc "cells") 0)) (c1 (aref (json-get doc "cells") 1)) (c2 (aref (json-get doc "cells") 2)) (c3 (aref (json-get doc "cells") 3)))
        (is-equal "markdown" (json-get c0 "cell_type"))
        (is-equal (list (format nil "# Title~%") (format nil "~%") "words") (coerce (json-get c0 "source") 'list))   ; every line but the last keeps its newline
        (is-equal "code" (json-get c1 "cell_type")) (is-equal :null (json-get c1 "execution_count"))
        (is-equal "stream" (json-get (aref (json-get c1 "outputs") 0) "output_type"))
        (is-equal (list (format nil "hello~%") "=> 3") (coerce (json-get (aref (json-get c1 "outputs") 0) "text") 'list))
        (is-equal "wolfram" (json-get (json-get (json-get c2 "metadata") "neogenera") "language"))
        (is-equal "name=w echo=false" (json-get (json-get (json-get c2 "metadata") "neogenera") "attrs"))
        (let ((o (aref (json-get c3 "outputs") 0)))                                               ; the picture is a PNG output
          (is-equal "display_data" (json-get o "output_type"))
          (let ((png (png-decode-image (base64-decode-string (json-get (json-get o "data") "image/png")))))
            (is-equal 40 (image-width png)) (is-equal 20 (image-height png))))))
    ;; and back again: the same cells (text results survive as text, pictures as pictures)
    (let ((back (ipynb->cells text)))
      (is-equal (mapcar #'nbc-kind cells) (mapcar #'nbc-kind back))
      (is-equal (mapcar #'nbc-source cells) (mapcar #'nbc-source back))
      (is-equal (mapcar #'nbc-lang cells) (mapcar #'nbc-lang back))
      (is-equal "name=w echo=false" (nbc-attrs (nth 2 back)))
      (is-equal (format nil "hello~%=> 3") (nbc-output (nth 1 back)))
      (is-equal "=> x^2/2" (nbc-output (nth 2 back)))
      (let ((pic (find :figure (nb-output-items (nbc-output (nth 3 back))) :key #'car)))
        (is pic)
        (is (nb-resolve-image (second pic) nil)))
      (is-equal text (cells->ipynb back)))))

(deftest rmd-chunks
  (let ((text (join-lines (list "---" "title: Report" "---" "" "Intro `r (+ 1 2)` here." ""
                                "```{lisp setup, echo=FALSE, fig.width=5, fig.cap=\"A nice plot\", cache=TRUE}" "(defvar *a* 1)" "```" ""
                                "```{r}" "x <- 1" "```" ""
                                "```{c, eval=FALSE, results='hide'}" "int x;" "```" ""
                                "```{wolfram label-1, include=FALSE, fig.align='center'}" "Integrate[x, x]" "```" ""
                                "```{python}" "print(1)" "```"))))
    (let ((nb (rmd->notebook-text text)))
      (is (search "```lisp name=setup echo=false fig.width=480 fig.cap=A_nice_plot" nb))
      (is (not (search "cache" nb)))                                                          ; options that mean nothing here are dropped
      (is (search "```c eval=false results=hide" nb))
      (is (search "```wolfram name=label-1 include=false fig.align=center" nb))
      (is (search "```{r}" nb)) (is (search "```{python}" nb))                                ; other engines stay as they are
      (is (search "Intro `r (+ 1 2)` here." nb)))
    (let ((cells (parse-notebook (rmd->notebook-text text))))
      (is-equal '(:markdown :code :markdown :code :code :markdown) (mapcar #'nbc-kind cells))
      (is (eql 0 (search "---" (nbc-source (first cells)))))                                  ; the YAML header is the front matter
      (is-equal "Report" (notebook-title cells))
      (is-equal "setup" (nb-cell-name (nth 1 cells)))
      (is-equal '(:width 480 :align nil) (list :width (getf (nb-figure-options (nth 1 cells)) :width) :align (getf (nb-figure-options (nth 1 cells)) :align)))
      (is-equal "A nice plot" (getf (nb-figure-options (nth 1 cells)) :cap))
      (is-equal "(defvar *a* 1)" (nbc-source (nth 1 cells)))
      (is (not (nb-cell-eval-p (nth 3 cells))))
      (is (search "```{r}" (nbc-source (nth 2 cells))))
      (is (search "```{python}" (nbc-source (nth 5 cells))))
      ;; and out to R Markdown again
      (let ((rmd (cells->rmd cells)))
        (is (search "```{lisp setup, echo=FALSE, fig.width=5, fig.cap=\"A nice plot\"}" rmd))
        (is (search "```{c, eval=FALSE, results='hide'}" rmd))
        (is (search "```{wolfram label-1, include=FALSE, fig.align='center'}" rmd))
        (is (search "```{r}" rmd))
        (is-equal rmd (cells->rmd (parse-notebook (rmd->notebook-text rmd)))))))
  ;; headers in their other forms
  (is-equal "```lisp name=a" (car (split-lines (rmd->notebook-text "```{lisp a}"))))
  (is-equal "```lisp echo=false" (car (split-lines (rmd->notebook-text "```{lisp, echo=F}"))))
  (is-equal "```lisp" (car (split-lines (rmd->notebook-text "```{lisp}"))))
  (is-equal "```lisp fig.width=96 fig.height=48" (car (split-lines (rmd->notebook-text "```{lisp fig.width=1, fig.height=0.5}"))))
  (is-equal "````lisp name=a" (car (split-lines (rmd->notebook-text "````{lisp a}"))))               ; the fence length is kept
  ;; a chunk header inside another fenced block is only text
  (is-equal "```text" (car (split-lines (rmd->notebook-text (format nil "```text~%```{lisp a}~%```")))))
  (is (search "```{lisp a}" (rmd->notebook-text (format nil "```text~%```{lisp a}~%```"))))
  ;; code that contains backticks gets a longer fence
  (is (search "````{lisp}" (cells->rmd (list (make-code-cell (format nil "(setq x 1)~%```~%(setq y 2)") "lisp")))))
  (is (not (search "````" (cells->rmd (list (make-code-cell (format nil "(princ \"```\")") "lisp")))))))                ; a run inside a line cannot end the chunk

(deftest notebook-files-of-all-kinds
  (let* ((dir (test-tmp "nbi-dir")) (img (make-image 40 20 (rgb 5 6 7)))
         (cells (list (make-markdown-cell (format nil "---~%title: T~%---~%~%# T")) (make-code-cell "(+ 1 2)" "lisp" "=> 3")
                      (make-code-cell "(plot)" "lisp" (%nbi-picture-output img)))))
    (%make-directory dir)
    (flet ((path (name) (%string-concat dir "/" name)) (clean (&rest names) (dolist (n names) (ignore-errors (delete-file (%string-concat dir "/" n))))))
      (clean "a.ipynb" "a.Rmd" "a.md" "b.ipynb" "b.Rmd" "b.md" "c.md")
      ;; write and read each kind
      (write-notebook (path "a.ipynb") cells)
      (let ((back (read-notebook (path "a.ipynb"))))
        (is-equal (mapcar #'nbc-source cells) (mapcar #'nbc-source back))
        (is-equal "=> 3" (nbc-output (second back)))
        (is (find :figure (nb-output-items (nbc-output (third back))) :key #'car)))
      (write-notebook (path "a.Rmd") cells)
      (let ((back (read-notebook (path "a.Rmd"))))
        (is-equal '(:markdown :code :code) (mapcar #'nbc-kind back))
        (is-equal "(+ 1 2)" (nbc-source (second back)))
        (is-equal nil (nbc-output (second back)))                                              ; R Markdown keeps no results
        (is-equal "T" (notebook-title back)))
      (write-notebook (path "a.md") cells)
      (is-equal "=> 3" (nbc-output (second (read-notebook (path "a.md")))))                      ; a Markdown notebook, as before
      ;; the file type is judged without regard to case
      (write-notebook (path "b.IPYNB") cells)
      (is (search "\"nbformat\"" (join-lines (read-file-lines (path "b.IPYNB")))))
      (clean "b.IPYNB")
      ;; export next to a notebook
      (is-equal (path "a.ipynb") (export-notebook cells (path "a.md") "ipynb"))
      (is-equal (path "a.Rmd") (export-notebook cells (path "a.md") "rmd"))
      (is (search "\"cells\"" (join-lines (read-file-lines (path "a.ipynb")))))
      (is (search "```{lisp}" (join-lines (read-file-lines (path "a.Rmd")))))
      (is (search "ipynb" (%nbi-error (lambda () (export-notebook cells (path "a.md") "docx")))))
      ;; import: to a Markdown notebook, never over a file that is there
      (is-equal (path "a.md") (progn (clean "a.md") (import-notebook (path "a.ipynb"))))
      (is (search "already there" (%nbi-error (lambda () (import-notebook (path "a.ipynb"))))))
      (is (search "not a Jupyter" (%nbi-error (lambda () (import-notebook (path "a.md"))))))
      (is-equal (path "c.md") (import-notebook (path "a.Rmd") (path "c.md")))
      (is-equal "(+ 1 2)" (nbc-source (second (read-notebook (path "c.md")))))
      ;; the command, and a window on an .ipynb file that saves .ipynb again
      (clean "a.md")
      (multiple-value-bind (wm lw) (make-test-wm 30 100)
        (declare (ignore lw))
        (let ((*wm* wm))
          (is-equal nil (probe-file (path "a.md")))
          (type-line wm (format nil ":import-notebook ~A" (path "a.ipynb"))) (wm-draw wm)
          (is (probe-file (path "a.md")))
          (is (some (lambda (w) (typep w 'notebook-window)) (wm-windows wm)))))               ; and the new notebook is open
      (let* ((wm (make-wm 30 100)) (nb (open-notebook wm (path "a.ipynb"))))
        (is-equal '(:markdown :code :code) (mapcar (lambda (x) (nbc-kind (nbx-cell x))) (nb-cells nb)))
        (nb-run-cell nb 1)
        (nb-save nb)
        (let ((doc (json-parse (join-lines (read-file-lines (path "a.ipynb"))))))
          (is-equal "code" (json-get (aref (json-get doc "cells") 1) "cell_type"))
          (is (search "3" (%json-text (json-get (aref (json-get (aref (json-get doc "cells") 1) "outputs") 0) "text"))))))
      (clean "a.ipynb" "a.Rmd" "a.md" "b.ipynb" "b.Rmd" "b.md" "c.md"))))
