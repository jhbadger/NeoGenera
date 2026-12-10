;;;; notebook-report-tests.lisp -- what a report needs of a notebook: tables from data frames, cell options (echo, results, eval),
;;;; inline expressions in commentary, and running a notebook headless.  (Loaded after notebook-window-tests: uses %NBW-OPEN.)

(in-package :cl)

(defun %nr-nodes-text (nodes) (format nil "~S" nodes))

(deftest format-number-for-reports
  (is-equal "0.049" (format-number 0.049))
  (is-equal "12.346" (format-number 12.3456))
  (is-equal "4.3e-05" (format-number 4.347e-5))      ; R: formatC(4.347e-5, format = "e", digits = 1)
  (is-equal "-4.0e-04" (format-number -0.0004))
  (is-equal "1.0e-04" (format-number 9.96e-5))
  (is-equal "0.000" (format-number 0.0))
  (is-equal "NA" (format-number nil))
  (is-equal "-" (format-number nil :na "-"))
  (is-equal "7" (format-number 7))
  (is-equal "0.1" (format-number 0.1 :digits 1))
  (is-equal "0.000" (format-number 0.0004 :scientific-below nil))
  (is-equal "-0.05" (format-number -0.049 :digits 2)))

(deftest df->markdown-tables
  (let* ((d (make-dframe '("marker" "n" "p" "note") (list '("a|b" "c" "d") '(3 12 nil) '(4.347e-5 0.0485 0.5) '("x" nil "z"))))
         (md (df->markdown d))
         (lines (split-lines md)))
    (is-equal "| marker | n | p | note |" (first lines))
    (is-equal "| --- | ---: | ---: | --- |" (second lines))
    (is-equal "| a\\|b | 3 | 4.3e-05 | x |" (third lines))
    (is-equal "| c | 12 | 0.048 | NA |" (fourth lines))
    (is-equal "| d | NA | 0.500 | z |" (fifth lines))
    ;; the Markdown reader of the notebook gets the same cells back, an escaped bar staying in its cell
    (let ((table (find :table (markdown->nodes md) :key #'car)))
      (is-equal 4 (length (cdr table)))
      (is-equal 4 (length (second table)))
      (is-equal "a|b" (inline-text (first (third table))))
      (is-equal "4.3e-05" (inline-text (third (third table)))))
    ;; options
    (let ((m (df->markdown d :columns '("p" "marker") :names '(("p" . "p-value")) :digits 2 :max-rows 2 :caption "Top")))
      (is-equal "*Top*" (first (split-lines m)))
      (is-equal "| p-value | marker |" (third (split-lines m)))
      (is-equal "| 4.3e-05 | a\\|b |" (fifth (split-lines m)))
      (is-equal "| 0.05 | c |" (sixth (split-lines m)))
      (is-equal 6 (length (split-lines m))))
    (is-equal "| A | B | C | D |" (first (split-lines (df->markdown d :names '("A" "B" "C" "D")))))
    (is (search "| 0.0485 |" (df->markdown d :formats (list (cons "p" (lambda (v) (format nil "~A" v)))))))
    (is (search "| 0.0 |" (df->markdown d :digits (list (cons "p" 1)) :columns '("p"))))
    (is (search "| ? |" (df->markdown d :na "?" :columns '("n"))))))

(deftest notebook-cell-options
  (let ((c (make-code-cell "(+ 1 2)" "lisp")))
    (is-equal t (nb-cell-echo-p c)) (is-equal t (nb-cell-eval-p c)) (is-equal :show (nb-cell-results c))
    (setf (nbc-attrs c) "echo=false name=totals results=hide")
    (is-equal "false" (nb-cell-option c "echo")) (is-equal "totals" (nb-cell-option c "name")) (is (null (nb-cell-option c "eval")))
    (is (not (nb-cell-echo-p c))) (is-equal :hide (nb-cell-results c))
    (setf (nbc-attrs c) "results=asis eval=FALSE")
    (is-equal :asis (nb-cell-results c)) (is (not (nb-cell-eval-p c)))
    (setf (nbc-attrs c) "include=false") (is (not (nb-cell-echo-p c))) (is-equal :none (nb-cell-results c))
    (setf (nbc-attrs c) "output=no") (is-equal :none (nb-cell-results c)) (is (nb-cell-echo-p c))
    (setf (nbc-attrs c) "echo=true results=show") (is (nb-cell-echo-p c)) (is-equal :show (nb-cell-results c))))

(defparameter *nr-fig* "=> 5\n![](image:1#0/2/10)\n![](image:1#1/2/10)")

(deftest notebook-export-honours-options
  (flet ((cell (attrs source output) (let ((c (make-code-cell source "lisp" output))) (setf (nbc-attrs c) attrs) c)))
    (let* ((out (join-lines (list "=> 5" "text beside ![](image:1#0/2/10)" "![](image:1#1/2/10)")))
           (all (notebook->nodes (list (cell nil "(code-a)" "=> 1"))))
           (no-echo (notebook->nodes (list (cell "echo=false" "(code-b)" "=> 2"))))
           (hide (notebook->nodes (list (cell "results=hide" "(code-c)" out))))
           (none (notebook->nodes (list (cell "output=false" "(code-d)" "=> 4"))))
           (inc (notebook->nodes (list (cell "include=false" "(code-e)" "=> 5")))))
      (is (search "code-a" (%nr-nodes-text all))) (is (search "=> 1" (%nr-nodes-text all)))
      (is (not (search "code-b" (%nr-nodes-text no-echo)))) (is (search "=> 2" (%nr-nodes-text no-echo)))
      ;; results=hide keeps the picture (as bare markers) and drops the text, even the text beside the picture
      (is (search "code-c" (%nr-nodes-text hide))) (is (not (search "=> 5" (%nr-nodes-text hide)))) (is (not (search "text beside" (%nr-nodes-text hide))))
      (is (search "![](image:1#1/2/10)" (%nr-nodes-text hide)))
      (is (search "code-d" (%nr-nodes-text none))) (is (not (search "=> 4" (%nr-nodes-text none))))
      (is-equal nil inc))
    ;; results=asis: the printed text is Markdown, so a table becomes a table node
    (let ((nodes (notebook->nodes (list (cell "echo=false results=asis" "(princ ...)" (join-lines (list "*Cap*" "" "| a | b |" "| --- | --- |" "| 1 | 2 |")))))))
      (is (find :table nodes :key #'car)) (is (find :p nodes :key #'car)) (is (not (find :example nodes :key #'car))))
    ;; the same filters apply to the PDF
    (let ((lines (notebook->pdf-lines (list (cell "echo=false" "(code-pdf)" "=> 7") (cell nil "(code-shown)" "=> 8")))))
      (is (not (some (lambda (l) (search "code-pdf" (cdr l))) lines)))
      (is (some (lambda (l) (search "code-shown" (cdr l))) lines))
      (is (some (lambda (l) (search "=> 7" (cdr l))) lines)))))

(deftest inline-expression-expansion
  (flet ((up (text) (multiple-value-list (nb-expand-inline text (lambda (e) (format nil "<~A>" e))))))
    (is-equal '("a <(+ 1 2)> b" 1) (up "a `r (+ 1 2)` b"))
    (is-equal '("<x> and <y>" 2) (up "`r x` and `r y`"))
    (is-equal '("plain `code` and `rest`" 0) (up "plain `code` and `rest`"))          ; only spans that start with "r "
    (is-equal '("`rx` ``r z``" 0) (up "`rx` ``r z``"))                                  ; r not followed by a space; a double-backtick span is code
    (is-equal '("an unmatched ` here" 0) (up "an unmatched ` here"))
    (is-equal '("line one <1>" 1) (up "line one `r 1`"))
    (is-equal (list (join-lines (list "<1>" "```" "`r 2`" "```" "<3>")) 2) (up (join-lines (list "`r 1`" "```" "`r 2`" "```" "`r 3`"))))   ; fenced blocks untouched
    (is-equal '("a <(f \"x y\")> b" 1) (up "a `r (f \"x y\")` b"))))

(deftest inline-values-as-text
  (is-equal "NA" (%nb-inline-string nil))
  (is-equal "abc" (%nb-inline-string "abc"))
  (is-equal "42" (%nb-inline-string 42))
  (is-equal "20.09062" (%nb-inline-string 20.090625))
  (is-equal "0.0485" (%nb-inline-string 0.0485))
  (is-equal "1234.568" (%nb-inline-string 1234.5678))
  (is-equal "0" (%nb-inline-string 0.0))
  (is-equal "0.5" (%nb-inline-string 1/2))
  (is-equal "3" (%nb-inline-string 3.0))
  (is-equal "4.347000e-05" (%nb-inline-string 4.347e-5))
  (is-equal "(1 2)" (%nb-inline-string '(1 2))))

(defparameter *nr-sample*
  (join-lines (list "# Report" "" "The answer is `r (+ *nr-x* 22)` and `r (length *nr-xs*)` items." ""
                    "```lisp" "(defvar *nr-x* 20)" "(defvar *nr-xs* '(a b c))" "```" ""
                    "```lisp eval=false" "(error \"never\")" "```")))

(deftest notebook-inline-expressions-in-window
  (multiple-value-bind (wm nb) (%nbw-open *nr-sample*)
    (let ((md (nbx-cell (first (nb-cells nb)))))
      ;; before anything has run the span is shown as written, and the expression failing is not reported
      (is-equal (nbc-source md) (nb-cell-display-text md))
      (nb-select nb 1) (wm-draw wm)                                      ; (the active cell is drawn by the editor, as written)
      (is (%nbw-has wm "r (+ *nr-x* 22)"))
      ;; an expression that fails shows the error in its place
      (is (search "[error:" (%nb-eval-inline nb "(no-such-function 1)")))
      (is-equal "" (%nb-eval-inline nb ""))
      ;; running everything works the inline values out
      (nb-run-all nb) (nb-select nb 1) (wm-draw wm)
      (is (search "The answer is 42 and 3 items." (nb-cell-display-text md)))
      (is (%nbw-has wm "The answer is 42 and 3 items."))
      ;; the file still holds the expressions
      (is (search "`r (+ *nr-x* 22)`" (notebook-string (nb-cell-list nb))))
      ;; the cell with eval=false was skipped by run all
      (is (null (nbx-state (third (nb-cells nb)))))
      ;; exports use the values
      (is (search "The answer is 42" (%nr-nodes-text (notebook->nodes (nb-cell-list nb)))))
      (is (search "The answer is 42" (notebook->html (nb-cell-list nb))))
      (is (some (lambda (l) (search "42" (cdr l))) (notebook->pdf-lines (nb-cell-list nb))))
      ;; editing the commentary makes the old values stale: the new source shows until the next run
      (nb-select nb 0)
      (%nbw-key wm nb 101 4) (%nbw-type wm nb " more")
      (nb-sync (first (nb-cells nb)))
      (is (search "# Report more" (nb-cell-display-text md)))
      (is (search "`r (+" (nb-cell-display-text md)))
      (nb-update-inline nb)
      (is (search "# Report more" (nb-cell-display-text md)))
      (is (search "The answer is 42 and 3 items." (nb-cell-display-text md))))))

(deftest notebook-cell-options-in-window
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```lisp eval=false" "(+ 1 1)" "```" "" "```lisp results=asis" "(princ \"*hello*\")" "```" "" "```lisp name=v" "(* 6 7)" "```")))
    (declare (ignore wm))
    ;; run-cell refuses eval=false
    (is (null (nb-run-cell nb 0)))
    (is (null (nbx-state (first (nb-cells nb)))))
    ;; results=asis: what it prints, and no "=> " echo of the value of princ
    (is-equal :ok (nb-run-cell nb 1))
    (is-equal "*hello*" (nbc-output (nbx-cell (second (nb-cells nb)))))
    (is-equal :ok (nb-run-cell nb 2))
    (is-equal "=> 42" (nbc-output (nbx-cell (third (nb-cells nb)))))))

(deftest notebook-files-are-found-beside-the-notebook
  ;; relative file names in cells (and inline expressions) are looked for in the notebook's directory, not the session's
  (let* ((dir (format nil "/tmp/ng-nbdir-test-~D" (get-universal-time))) (path (%string-concat dir "/foo.md")))
    (%make-directory dir)
    (write-file-lines (%string-concat dir "/d.tsv") (list "a	b" "1	2" "3	4"))
    (write-file-lines path (split-lines (join-lines (list "Rows: `r (df-nrow (read-tsv \"d.tsv\"))`." ""
                                                          "```lisp" "(df-nrow (read-tsv \"d.tsv\"))" "```" ""
                                                          "```lisp" "(and (probe-file \"d.tsv\") :found)" "```"))))
    (let ((before *default-pathname-defaults*))
      (is-equal t (run-notebook path :export "html" :quiet t))
      (is (eq before *default-pathname-defaults*)))          ; only bound while the notebook runs
    (let ((text (join-lines (read-file-lines path))))
      (is (search "=> 2" text)) (is (search "=> :FOUND" text))
      (is (search "Rows: 2." (join-lines (read-file-lines (%string-concat dir "/foo.html"))))))
    (dolist (f (list "foo.md" "foo.html" "d.tsv")) (ignore-errors (delete-file (%string-concat dir "/" f))))))

(deftest run-notebook-headless
  (let* ((dir (format nil "/tmp/ng-report-test-~D" (get-universal-time))) (path (%string-concat dir "/rep.md")))
    (%make-directory dir)
    (write-file-lines path (split-lines (join-lines (list "# Headless" ""
                                                          "Mean is `r (mean '(1 2 3 4))` of `r (length *hl*)`." ""
                                                          "```lisp echo=false" "(defvar *hl* '(1 2 3 4))" "```" ""
                                                          "```lisp results=asis echo=false" "(princ (df->markdown (make-dframe '(\"a\") (list '(1 2)))))" "```"))))
    (multiple-value-bind (ok files) (run-notebook path :export (list "html" "pdf") :quiet t)
      (is-equal t ok)
      (is-equal (list path (%string-concat dir "/rep.html") (%string-concat dir "/rep.pdf")) files)
      (let ((html (join-lines (read-file-lines (%string-concat dir "/rep.html")))))
        (is (search "Mean is 2.5 of 4." html)) (is (search "<table>" html)) (is (not (search "defvar" html))))
      ;; the notebook on disk has the results and still the expressions
      (let ((text (join-lines (read-file-lines path)))) (is (search "```output" text)) (is (search "`r (mean" text)))
      (is (search "%PDF" (join-lines (read-file-lines (%string-concat dir "/rep.pdf"))))))
    ;; a failing cell: not ok, a message naming the cell, nothing exported, the error saved
    (write-file-lines path (split-lines (join-lines (list "```lisp" "(+ 1 1)" "```" "" "```lisp" "(car 5)" "```"))))
    (ignore-errors (delete-file (%string-concat dir "/rep.html")))
    (multiple-value-bind (ok msg) (run-notebook path :export "html" :quiet t)
      (is (null ok)) (is (search "cell 2 failed" msg)) (is (search "Error:" msg))
      (is (null (probe-file (%string-concat dir "/rep.html"))))
      (is (search "Error:" (join-lines (read-file-lines path)))))
    (is-equal :error (handler-case (run-notebook (%string-concat dir "/nonexistent.md") :quiet t) (error () :error)))
    ;; without a terminal that shows images, GRAPH-* results are still saved as pictures (not as their text plots), and a
    ;; GG-DEFAULT-SIZE set by a cell holds for the later cells of the run but not after it
    (write-file-lines path (split-lines (join-lines (list "```lisp" "(graph-histogram '(1 2 2 3 3 3 4 4 5) :title \"h\")" "```" ""
                                                          "```lisp" "(gg-default-size 300 200)" "```" ""
                                                          "```lisp" "(ggplot (make-dframe '(\"a\" \"b\") (list '(1 2 3) '(1 2 3))) (aes :x \"a\" :y \"b\") (geom-point))" "```"))))
    (let ((*graphics* nil) (gg::*gg-default-size* nil))
      (is-equal t (run-notebook path :quiet t))
      (let ((text (join-lines (read-file-lines path))))
        (is (= 2 (count-if (lambda (l) (and (search "![](rep_files/img-" l) (search "#0/" l))) (split-lines text))))
        (let ((k (gg::%gg-auto-scale 300 200)))        ; drawn at 300 x 200, enlarged for the screen as every plot without a size is
          (is (search (format nil "-~Dx~D.png" (round (* k 300)) (round (* k 200))) text))))
      (is (null gg::*gg-default-size*)))
    (dolist (f (list "rep.md" "rep.html" "rep.pdf")) (ignore-errors (delete-file (%string-concat dir "/" f))))))

(deftest notebook-inline-in-order-and-pictures
  ;; inline expressions see the notebook as it was at their place in a run; one that refers forward is tried again at the end
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "First `r (if (boundp '*nr-v*) *nr-v* 0)`, later `r *nr-w*`." ""
                                   "```lisp" "(defvar *nr-v* 1)" "```" ""
                                   "Middle `r *nr-v*`." ""
                                   "```lisp" "(setq *nr-v* 2)" "(defvar *nr-w* 9)" "```" ""
                                   "End `r *nr-v*`.")))
    (declare (ignore wm))
    (nb-run-all nb)
    (let ((texts (mapcar (lambda (x) (nb-cell-display-text (nbx-cell x))) (nb-cells nb))))
      (is (search "First 0, later 9." (first texts)))        ; `*nr-w*` was not yet defined there: tried again at the end
      (is (search "Middle 1." (third texts)))                  ; as the run passed it
      (is (search "End 2." (fifth texts)))))
  ;; a long error is cut short
  (multiple-value-bind (wm nb) (%nbw-open "x")
    (declare (ignore wm))
    (is (< (length (%nb-eval-inline nb "(error \"~A\" (make-string 500 :initial-element #\\x))")) 140)))
  ;; a picture result has no "=> " beside it
  (multiple-value-bind (wm nb)
      (%nbw-open (join-lines (list "```lisp" "(ggplot (make-dframe '(\"a\" \"b\") (list '(1 2 3) '(1 2 3))) (aes :x \"a\" :y \"b\") (geom-point) (gg-size 200 100))" "```")))
    (declare (ignore wm))
    (is-equal :ok (nb-run-cell nb 0))
    (let ((out (nbc-output (nbx-cell (first (nb-cells nb))))))
      (is (search "![](" out))
      (is (not (search "=> " out))))))
