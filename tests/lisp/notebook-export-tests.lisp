;;;; notebook-export-tests.lisp -- tangling and exporting notebooks.

(in-package :cl)

(defparameter *nbe-sample*
  (join-lines (list "# Study" "" "Compare **two** values, with <angle> brackets & more." ""
                    "```lisp" "(defun twice (x) (* 2 x))" "```" "" "```output" "=> TWICE" "```" ""
                    "```lisp no-tangle" "(print :scratch)" "```" ""
                    "```c" "int one(void) { return 1; }" "```" ""
                    "More text." "" "```lisp" "(twice 21 )" "```" "" "```output" "=> 42 < 43" "```")))

(deftest notebook-tangle
  (let* ((cells (parse-notebook *nbe-sample*)) (text (tangle-notebook cells :title "Study")))
    (is (search "(defun twice (x) (* 2 x))" text))
    (is (search "(twice 21 )" text))
    (is (not (search ":scratch" text)))                                  ; no-tangle
    (is (not (search "int one" text)))                                   ; another language
    (is (not (search "=> 42" text)))                                     ; results are not code
    (is (search ";; # Study" text))                                      ; commentary as comments, in order
    (is (search ";; Tangled from the notebook: Study" text))
    (is (< (search "(defun twice" text) (search "More text" text) (search "(twice 21" text)))
    ;; without comments only the code
    (is-equal (join-lines (list "(defun twice (x) (* 2 x))" "" "(twice 21 )" ""))
              (tangle-notebook cells :comments nil))
    ;; other languages use their own comment syntax
    (let ((c (tangle-notebook cells :language "c")))
      (is (search "int one(void) { return 1; }" c)) (is (search "// More text." c)) (is (not (search "defun" c))))
    (is-equal "" (tangle-notebook nil :comments nil))
    (is-equal :error (handler-case (tangle-notebook cells :language "python") (error () :error)))
    (is-equal ".pas" (notebook-file-type "pascal"))
    (is-equal nil (notebook-file-type "python"))))

(deftest notebook-html-export
  (let* ((cells (parse-notebook *nbe-sample*)) (html (notebook->html cells)))
    (is (search "<title>Study</title>" html))
    (is (search "<h1>Study</h1>" html))
    (is (search "<strong>two</strong>" html))
    (is (search "&lt;angle&gt; brackets &amp; more" html))               ; commentary is escaped
    (is (search "<pre class=\"cell\"><code>(defun twice (x) (* 2 x))</code></pre>" html))
    (is (search "<p class=\"lang\">c</p>" html))
    (is (search "<pre class=\"output\"><code>=&gt; 42 &lt; 43</code></pre>" html))
    (is (< (search "(defun twice" html) (search "More text" html) (search "(twice 21" html)))
    (is (not (search "```" html))))
  ;; a long line of code is in the page whole and wraps on screen and in print, never cut off or hidden behind a scrollbar
  (let* ((long (format nil "(list ~{~A~^ ~})" (loop for i below 60 collect (format nil "item-~D" i))))
         (html (notebook->html (parse-notebook (format nil "# L~%~%```lisp~%~A~%```~%" long)))))
    (is (search (html-escape long) html))
    (is (search "pre.cell{white-space:pre-wrap" html))
    (is (search "@media print" html)))
  ;; the PDF breaks long lines after a space, so no symbol is split, and loses nothing
  (let* ((long (format nil "(list ~{~A~^ ~})" (loop for i below 40 collect (format nil "item-~D" i))))
         (pieces (%nb-pdf-pieces long 86)))
    (is (> (length pieces) 1))
    (is (every (lambda (p) (<= (length p) 86)) pieces))
    (is-equal long (apply #'%string-concat pieces))
    (is (every (lambda (p) (char= #\Space (char p (1- (length p))))) (butlast pieces))))
  (is-equal '("aaaa" "aaaa" "aa") (%nb-pdf-pieces "aaaaaaaaaa" 4)))

(deftest notebook-pdf-export
  (let* ((cells (parse-notebook *nbe-sample*)) (path (test-tmp "notebook-export-test.pdf")))
    (notebook->pdf cells path)
    (let ((text (join-lines (read-file-lines path))))
      (is (and (>= (length text) 5) (string= (subseq text 0 5) "%PDF-")))
      (is (search "Study" text)) (is (search "(defun twice" text)) (is (search "> => 42" text))
      (is (search "%%EOF" text)))
    (ignore-errors (delete-file path))))

(deftest notebook-export-files
  (let* ((dir (test-tmp "nb-export-test")) (path (%string-concat dir "/demo.md")) (cells (parse-notebook *nbe-sample*)))
    (%make-directory dir)
    (write-notebook path cells)
    (is-equal (%string-concat dir "/demo.html") (export-notebook cells path "html"))
    (is-equal (%string-concat dir "/demo.lisp") (export-notebook cells path "LISP"))
    (is-equal (%string-concat dir "/demo.c") (export-notebook cells path "c" :comments nil))
    (is-equal (%string-concat dir "/demo.pdf") (export-notebook cells path "pdf"))
    (is (search "(twice 21 )" (join-lines (read-file-lines (%string-concat dir "/demo.lisp")))))
    (is-equal "int one(void) { return 1; }" (join-lines (read-file-lines (%string-concat dir "/demo.c"))))
    (is-equal :error (handler-case (export-notebook cells path "rtf") (error () :error)))
    (is-equal "/x/y.html" (%nb-sibling-path "/x/y.md" ".html"))
    (is-equal "/x/y.html" (%nb-sibling-path "/x/y.markdown" ".html"))
    (is-equal "/x/y.txt.c" (%nb-sibling-path "/x/y.txt" ".c"))
    (dolist (f '("demo.md" "demo.html" "demo.lisp" "demo.c" "demo.pdf")) (ignore-errors (delete-file (%string-concat dir "/" f))))))

(deftest notebook-window-export-key
  (let* ((dir (test-tmp "nb-export-test2")) (path (%string-concat dir "/win.md")) (wm (make-wm 24 90)))
    (%make-directory dir)
    (let ((nb (open-notebook wm nil)))
      (nb-set-cells nb (parse-notebook *nbe-sample*))
      ;; a notebook that was never saved asks where to save it first
      (window-key nb (make-key 99 4)) (window-key nb (make-key 119 4))   ; C-c C-w
      (dolist (ch '(104 116 109 108)) (window-key nb (make-key ch 0)))     ; "html"
      (window-key nb (make-key :return 0))
      (is (ed-minibuf (nb-ned nb)))
      (is (search "Save the notebook first" (mb-prompt (ed-minibuf (nb-ned nb)))))
      (window-key nb (make-key 103 4))                                      ; C-g: never mind
      (is (not (ed-minibuf (nb-ned nb))))
      (is (not (probe-file (%string-concat dir "/win.html"))))
      (nb-save nb path)
      (window-key nb (make-key 99 4)) (window-key nb (make-key 119 4))
      (dolist (ch '(108 105 115 112)) (window-key nb (make-key ch 0)))     ; "lisp"
      (window-key nb (make-key :return 0))
      (is (probe-file (%string-concat dir "/win.lisp")))
      (is (search "(twice 21 )" (join-lines (read-file-lines (%string-concat dir "/win.lisp"))))))
    (dolist (f '("win.md" "win.html" "win.lisp")) (ignore-errors (delete-file (%string-concat dir "/" f))))))

(deftest notebook-manual-and-example
  (let ((doc (find-document :notebook-manual)))
    (is doc)
    (is-equal "Notebooks" (doc-title doc))
    (is (member "Tangling and exporting" (mapcar #'second (doc-outline doc)) :test #'string=))
    (is (find :notebook-manual (mapcar #'second (search-documentation "notebook")) :key #'identity))
    ;; every key the manual lists is bound in the notebook keymap
    (dolist (k '("S-RET" "C-RET" "M-RET" "C-c C-c" "C-M-x" "C-x C-e" "C-c C-r" "C-c C-b" "C-c C-a" "C-c C-e" "C-c C-t" "C-c C-g"
                 "C-c C-s" "C-c C-n" "C-c C-p" "C-c <up>" "C-c <down>" "C-c C-d" "C-c C-y" "C-c C-l" "C-c C-o" "C-x C-s" "C-x C-c" "C-c C-w" "C-c ?"))
      (is (symbolp (lookup-key (list *notebook-map*) (parse-key-sequence k))) k)
      (is (get (lookup-key (list *notebook-map*) (parse-key-sequence k)) 'nb-command) k)))
  ;; C-x C-c closes the notebook window, as in the Editor
  (let* ((wm (make-wm 30 100)) (nb (open-notebook wm nil)))
    (is (member nb (wm-windows wm)))
    (funcall (get 'nb-quit 'nb-command) nb)
    (is (not (member nb (wm-windows wm)))))
  ;; the example notebook the manual points to: readable, with saved results that a run reproduces
  (let ((cells (read-notebook "examples/notebooks/demo.md")))
    (is (> (length cells) 8))
    (is-equal "Notebook demo" (notebook-title cells))
    (is-equal '("lisp" "c" "pascal" "prolog" "forth" "fortran" "oberon" "asm") (remove-duplicates (mapcar #'nbc-lang (remove :markdown cells :key #'nbc-kind)) :test #'string= :from-end t))
    (let* ((wm (make-wm 30 100)) (nb (open-notebook wm nil)))
      (nb-set-cells nb cells)
      (let ((saved (mapcar #'nbc-output (remove :markdown cells :key #'nbc-kind))))
        (is (every #'identity saved))
        (is (nb-run-all nb))                                             ; runs top to bottom without an error
        (is-equal saved (mapcar #'nbc-output (remove :markdown (nb-cell-list nb) :key #'nbc-kind)))))))

(deftest notebook-window-commentary-links
  (let* ((wm (make-wm 24 100)) (nb (open-notebook wm nil)))
    (nb-set-cells nb (parse-notebook (join-lines (list "See [the guide](topic:user-guide) now." "" "```lisp" "1" "```"))))
    (nb-select nb 1) (wm-draw wm)
    (let* ((pos (screen-find-text (wm-screen wm) "the guide")) (n (length (wm-windows wm))))
      (wm-mouse wm :press (+ 2 (cdr pos)) (car pos) 0 0) (wm-mouse wm :release (+ 2 (cdr pos)) (car pos) 0 0)
      (is-equal (+ n 1) (length (wm-windows wm))))))              ; a click on a link opens the documentation

(deftest notebook-window-export-is-discoverable
  (is (some (lambda (l) (search "C-c C-w" l)) *notebook-help*))
  (is (some (lambda (l) (and (search "C-c C-w" l) (search "html" l) (search "pdf" l))) *notebook-help*))
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "1" "```")))
    (declare (ignore wm))
    (is (search "export" (nb-hint-line nb)))
    (nb-select nb 0)))

(deftest notebook-window-opening-files
  (let* ((dir (test-tmp "nb-open-test")) (a (%string-concat dir "/a.md")) (b (%string-concat dir "/b.md")) (wm (make-wm 24 90)))
    (%make-directory dir)
    (write-notebook a (parse-notebook (join-lines (list "# A" "" "```lisp" "(+ 1 1)" "```"))))
    (write-notebook b (parse-notebook (join-lines (list "# B" "" "```lisp" "(+ 2 2)" "```" "" "```c" "int f(void) { return 1; }" "```"))))
    (let* ((nb (open-notebook wm a)) (n (length (wm-windows wm))))
      (is-equal 2 (length (nb-cells nb)))
      ;; C-x C-f opens the file as a notebook in its own window; this notebook and its cell are left alone
      (window-key nb (make-key 120 4)) (window-key nb (make-key 102 4))    ; C-x C-f
      (is (search "Open notebook" (mb-prompt (ed-minibuf (nb-ned nb)))))
      (dolist (ch (coerce "b.md" 'list)) (window-key nb (make-key (char-code ch) 0)))
      (window-key nb (make-key :return 0))
      (is-equal (+ n 1) (length (wm-windows wm)))
      (let ((new (wm-focus wm)))
        (is (typep new 'notebook-window)) (is (not (eq new nb)))
        (is-equal b (nb-path new)) (is-equal 3 (length (nb-cells new))))
      (is-equal 2 (length (nb-cells nb)))
      (is-equal (join-lines (list "# A")) (buffer-string (nbx-buffer (first (nb-cells nb)))))
      ;; the same file again raises the window it is already in
      (wm-raise wm nb)
      (window-key nb (make-key 120 4)) (window-key nb (make-key 102 4))
      (dolist (ch (coerce "b.md" 'list)) (window-key nb (make-key (char-code ch) 0)))
      (window-key nb (make-key :return 0))
      (is-equal (+ n 1) (length (wm-windows wm)))
      ;; editor commands that would put another buffer in the cell are refused, and the cell is put back
      (wm-raise wm nb) (nb-select nb 1)
      (let ((cell (buffer-string (nbx-buffer (nb-active-cell nb)))))
        (window-key nb (make-key 120 4)) (window-key nb (make-key 98 0))   ; C-x b
        (is (not (ed-minibuf (nb-ned nb))))
        (is (search "Cells are not buffers" (ed-message (nb-ned nb))))
        (ed-switch-to-buffer (nb-ned nb) (ed-get-buffer (nb-ned nb) "*scratch*" t))   ; as a stray command might
        (window-key nb (make-key 97 0))                                    ; the next key notices and restores the cell
        (is (eq (ed-buffer (nb-ned nb)) (nbx-buffer (nb-active-cell nb))))
        (is (search cell (buffer-string (nbx-buffer (nb-active-cell nb))))))
      ;; C-x C-w saves under another name
      (window-key nb (make-key 120 4)) (window-key nb (make-key 119 4))
      (is (search "Write notebook to" (mb-prompt (ed-minibuf (nb-ned nb)))))
      (window-key nb (make-key 103 4)))
    ;; from the plain editor: M-x open-as-notebook
    (let* ((ed (open-editor wm :file a)) (n (length (wm-windows wm))))
      (run-editor-command ed 'open-as-notebook nil)
      (is-equal (+ n 1) (length (wm-windows wm)))
      (is (typep (wm-focus wm) 'notebook-window))
      (is-equal a (nb-path (wm-focus wm))))
    (dolist (f '("a.md" "b.md")) (ignore-errors (delete-file (%string-concat dir "/" f))))))
