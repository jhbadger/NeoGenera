;;;; notebook-front-matter-tests.lisp -- front matter, table of contents, numbered headings and figure options in notebook exports.
;;;; Uses %nbf-picture-notebook (notebook-figures-tests.lisp) and test-tmp (core-tests.lisp).

(in-package :cl)

(defparameter *nbr-sample*
  (join-lines (list "---" "title: Serum markers" "author: A. Researcher" "date: \"2026-12-08\"" "toc: true" "number-sections: true" "---" ""
                    "# Serum markers" "" "Opening words." "" "## Methods" "" "How we did it." ""
                    "```lisp" "(+ 1 2)" "```" "" "```output" "=> 3" "```" ""
                    "## Results" "" "### Detail" "" "Fine print." "" "## Discussion" "" "The end.")))

(deftest front-matter-parsing
  (multiple-value-bind (meta rest) (nb-split-front-matter (join-lines (list "---" "title: \"A: B\"" "# a comment" "Author: Me" "toc-depth: 2" "---" "" "" "# Body")))
    (is-equal '(("title" . "A: B") ("author" . "Me") ("toc-depth" . "2")) meta)
    (is-equal "# Body" rest))
  (is-equal '("..." ) (list (nth-value 1 (nb-split-front-matter "...")))) ; no block: the text comes back
  ;; two horizontal rules around a paragraph are Markdown, not front matter
  (is-equal nil (nb-split-front-matter (join-lines (list "---" "just words here" "---" "more"))))
  (is-equal nil (nb-split-front-matter (join-lines (list "---" "---" "more"))))               ; an empty block is not one either
  (is-equal nil (nb-split-front-matter (join-lines (list "---" "title: open ended"))))        ; never closed
  (is-equal nil (nb-split-front-matter "no front matter"))
  ;; a block closed by ... works
  (is-equal '(("title" . "T")) (nb-split-front-matter (join-lines (list "---" "title: T" "..." "text"))))
  (is-equal "Me, today" (nb-byline '(("author" . "Me") ("date" . "today"))))
  (is-equal "Me" (nb-byline '(("author" . "Me"))))
  (is-equal nil (nb-byline nil))
  (is (nb-meta-true-p '(("toc" . "TRUE")) "toc"))
  (is (not (nb-meta-true-p '(("toc" . "false")) "toc")))
  (is-equal 3 (nb-toc-depth nil))
  (is-equal 2 (nb-toc-depth '(("toc-depth" . "2")))))

(deftest front-matter-round-trip-and-title
  (let* ((cells (parse-notebook *nbr-sample*)))
    (is-equal :markdown (nbc-kind (car cells)))
    (is (eql 0 (search "---" (nbc-source (car cells)))))                    ; it stays at the top of the first commentary cell
    (is-equal (notebook-string cells) (notebook-string (parse-notebook (notebook-string cells))))
    (is (search "title: Serum markers" (notebook-string cells)))
    (is-equal "Serum markers" (notebook-title cells))
    (multiple-value-bind (meta body) (nb-front-matter cells)
      (is-equal "A. Researcher" (nb-meta meta "author"))
      (is (not (search "author:" (nbc-source (car body)))))
      (is (search "# Serum markers" (nbc-source (car body)))))
    ;; the front matter title wins over a heading; without it the first heading is still the title
    (is-equal "Real" (notebook-title (parse-notebook (join-lines (list "---" "title: Real" "---" "" "# Other")))))
    (is-equal "Other" (notebook-title (parse-notebook (join-lines (list "# Other" "" "text")))))
    ;; a block that is nothing but front matter leaves no empty cell behind
    (is-equal nil (nth-value 1 (nb-front-matter (parse-notebook (join-lines (list "---" "title: Only" "---"))))))
    ;; the title does not depend on a "# comment" line of the block
    (is-equal "Untitled" (notebook-title (parse-notebook (join-lines (list "---" "x: 1" "# not a heading" "---")))))))

(deftest report-html
  (let* ((cells (parse-notebook *nbr-sample*)) (html (notebook->html cells)))
    (is (search "<title>Serum markers</title>" html))
    (is (search "<h1 class=\"title\">Serum markers</h1>" html))
    (is (search "<p class=\"byline\">A. Researcher, 2026-12-08</p>" html))
    (is (not (search "number-sections" html)))                              ; the block itself is not shown
    (is-equal 1 (let ((n 0) (pos 0)) (loop (let ((p (search "Serum markers</h1>" html :start2 pos))) (if p (setq n (+ n 1) pos (+ p 1)) (return n))))))  ; the repeated # title heading is dropped
    ;; a table of contents with links to numbered headings
    (is (search "<div class=\"toc\">" html))
    (is (search "<a href=\"#sec-1\">1 Methods</a>" html))
    (is (search "<a href=\"#sec-3\">2.1 Detail</a>" html))
    (is (search "<h2 id=\"sec-1\">1 Methods</h2>" html))
    (is (search "<h3 id=\"sec-3\">2.1 Detail</h3>" html))
    (is (search "<h2 id=\"sec-4\">3 Discussion</h2>" html))
    (is (search "<li class=\"l2\">" html))
    ;; the toc argument overrides the front matter
    (is (not (search "class=\"toc\">" (notebook->html cells nil :toc nil))))
    ;; no front matter: no title block, no table of contents, no numbers, no anchors -- the page is as it was
    (let ((plain (notebook->html (parse-notebook (join-lines (list "# Doc" "" "## Part" "" "text"))))))
      (is (not (search "class=\"title\"" plain))) (is (not (search "class=\"toc\">" plain)))
      (is (search "<h2>Part</h2>" plain)) (is (not (search " id=\"sec-" plain))))
    ;; toc: true alone, with depth 1, lists only the shallowest headings
    (let ((h (notebook->html (parse-notebook (join-lines (list "---" "toc: true" "toc-depth: 1" "---" "" "## A" "" "### B" "" "## C"))))))
      (is (search "href=\"#sec-1\"" h)) (is (search "href=\"#sec-3\"" h)) (is (not (search "href=\"#sec-2\"" h))))))

(deftest report-pdf-and-tangle
  (let* ((cells (parse-notebook *nbr-sample*)) (lines (notebook->pdf-lines cells)) (texts (mapcar #'cdr lines)))
    (is-equal '(:title . "Serum markers") (car lines))
    (is (member "A. Researcher, 2026-12-08" texts :test #'string=))
    (is (member "Contents" texts :test #'string=))
    (is (member "1 Methods" texts :test #'string=))                          ; in the contents ...
    (is-equal 2 (count "1 Methods" texts :test #'string=))                   ; ... and as the heading
    (is (member "  2.1 Detail" texts :test #'string=))                       ; contents entries are indented by depth
    (is (member "2.1 Detail" texts :test #'string=))
    (is (not (find-if (lambda (s) (search "number-sections" s)) texts)))
    (is (not (member "Contents" (mapcar #'cdr (notebook->pdf-lines cells 90 nil :toc nil)) :test #'string=)))
    (let ((pdf (export-notebook cells (test-tmp "report.md") "pdf")))
      (is (probe-file pdf)) (delete-file pdf)))
  ;; tangled code and its comments leave the front matter out
  (let ((text (tangle-notebook (parse-notebook *nbr-sample*) :title "Serum markers")))
    (is (search "(+ 1 2)" text)) (is (search ";; Opening words." text))
    (is (not (search "author" text))) (is (not (search "number-sections" text)))))

(deftest figure-options
  (let ((c (make-code-cell "x" "lisp")))
    (setf (nbc-attrs c) "fig.width=100 fig.align=center fig.cap=A_small_picture echo=false")
    (is-equal '(:width 100 :align :center :cap "A small picture") (nb-figure-options c))
    (setf (nbc-attrs c) "fig.height=40 fig.align=sideways fig.width=abc")
    (is-equal '(:height 40) (nb-figure-options c))
    (setf (nbc-attrs c) nil)
    (is-equal nil (nb-figure-options c)))
  (is-equal '(200 100) (multiple-value-list (nb-figure-size nil 200 100)))
  (is-equal '(100 50) (multiple-value-list (nb-figure-size '(:width 100) 200 100)))
  (is-equal '(80 40) (multiple-value-list (nb-figure-size '(:height 40) 200 100)))
  (is-equal '(30 30) (multiple-value-list (nb-figure-size '(:width 30 :height 30) 200 100))))

(deftest figure-options-in-exports
  (let ((dir (test-tmp "nbr-fig-dir")))
    (%make-directory dir)
    (let* ((wm (make-wm 30 100)) (nb (open-notebook wm nil)))
      (nb-set-cells nb (parse-notebook (join-lines (list "# Picture" "" "```lisp fig.width=100 fig.align=center fig.cap=The_drawing" "(nbf-draw *standard-output*)" "```"))))
      (nb-run-cell nb 1)
      (let ((html (notebook->html (nb-cell-list nb))))
        (is (search "<img alt=\"graph\" width=\"100\" height=\"50\"" html))     ; the picture is 200 x 100: half size
        (is (search "justify-content:center" html))
        (is (search "<p class=\"caption\">The drawing</p>" html)))
      (is (member "  Figure: The drawing" (remove-if-not #'stringp (mapcar #'cdr (notebook->pdf-lines (nb-cell-list nb)))) :test #'string=))
      ;; a cell without the options is exported as before
      (nb-set-cells nb (parse-notebook (join-lines (list "# Picture" "" "```lisp" "(nbf-draw *standard-output*)" "```"))))
      (nb-run-cell nb 1)
      (let ((html (notebook->html (nb-cell-list nb))))
        (is (search "<img alt=\"graph\" width=\"200\" height=\"100\"" html))
        (is (not (search "class=\"caption\"" html)))
        (is (not (search "justify-content" html)))))))
