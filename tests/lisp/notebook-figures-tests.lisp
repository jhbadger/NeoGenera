;;;; notebook-figures-tests.lisp -- pictures in notebook results: PNG files, saving, reloading, HTML and PDF export.

(in-package :cl)

(defun %nbf-bytes (s) (map 'vector #'char-code s))

(defun nbf-draw (out)
  "A test picture on the pane stream OUT: 5 rows of 20 columns, with a label before the first row; returns :DONE."
  (let ((im (make-image 200 100 (rgb 255 255 255))))
    (image-fill-rect im 20 20 80 60 (rgb 30 100 200))
    (image-line im 0 0 199 99 (rgb 200 0 0) 3)
    (dotimes (r 5)
      (with-style (out :dim) (write-string (if (= r 0) "9.0 " "    ") out))
      (draw-image-row out im r 20 5)
      (terpri out))
    :done))

(deftest notebook-png-checksums-and-base64
  (is-equal "CBF43926" (format nil "~X" (png-crc32 (%nbf-bytes "123456789"))))
  (is-equal "11E60398" (format nil "~X" (png-adler32 (%nbf-bytes "Wikipedia"))))
  (is-equal "TWFu" (base64-encode-bytes (%nbf-bytes "Man")))
  (is-equal "TWE=" (base64-encode-bytes (%nbf-bytes "Ma")))
  (is-equal "TQ==" (base64-encode-bytes (%nbf-bytes "M")))
  (is-equal "" (base64-encode-bytes (vector)))
  (is-equal "iVBORw0KGgo=" (base64-encode-bytes (vector 137 80 78 71 13 10 26 10))))

(deftest notebook-png-round-trip
  (dolist (size '((1 1) (3 2) (7 5) (1 40) (60 45)))
    (let ((im (make-image (first size) (second size) (rgb 1 2 3))))
      (image-line im 0 0 (- (first size) 1) (- (second size) 1) (rgb 250 251 252) 1)
      (image-disc im (floor (first size) 2) (floor (second size) 2) 3 (rgb 9 200 100))
      (let ((back (png-decode-image (png-encode-image im))))
        (is-equal (first size) (image-width back)) (is-equal (second size) (image-height back))
        (is (string= (image-pixels back) (image-pixels im))))))
  ;; the PNG signature and chunks
  (let ((b (png-encode-image (make-image 4 4))))
    (is-equal '(137 80 78 71 13 10 26 10) (coerce (subseq b 0 8) 'list))
    (is-equal "IHDR" (map 'string #'code-char (subseq b 12 16))))
  ;; flat areas compress to almost nothing: a 600 x 320 white picture with one bar is far smaller than its 576 KB
  (let ((im (make-image 600 320)))
    (image-fill-rect im 40 100 60 220 (rgb 70 130 180))
    (is (< (length (png-encode-image im)) 6000))
    (is (string= (image-pixels im) (image-pixels (png-decode-image (png-encode-image im))))))
  ;; files
  (let ((im (make-image 30 20 (rgb 5 6 7))) (path (test-tmp "nbf-test.png")))
    (image-line im 0 0 29 19 (rgb 255 255 0) 2)
    (write-png-file path im)
    (is (string= (image-pixels im) (image-pixels (read-png-file path))))
    (ignore-errors (delete-file path)))
  ;; things that are not readable PNG files
  (is-equal :error (handler-case (png-decode-image (vector 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34)) (error () :error))))

(deftest notebook-png-reads-uncompressed-png
  ;; a PNG whose data is stored (not compressed), with the row filter 0, as other programs can make
  (let* ((raw (vector 0 255 0 0 0 255 0   0 0 0 255 9 9 9)) (buf (%png-buffer)) (ihdr (%png-buffer)) (z (%png-buffer)))
    (%png-put z #x78) (%png-put z 1) (%png-put z 1) (%png-put z (length raw)) (%png-put z 0) (%png-put z (logand (lognot (length raw)) 255)) (%png-put z 255)
    (%png-put-bytes z raw) (%png-put32 z (png-adler32 raw))
    (dolist (b '(137 80 78 71 13 10 26 10)) (%png-put buf b))
    (%png-put32 ihdr 2) (%png-put32 ihdr 2) (dolist (b '(8 2 0 0 0)) (%png-put ihdr b))
    (%png-chunk buf "IHDR" ihdr) (%png-chunk buf "IDAT" z) (%png-chunk buf "IEND" (vector))
    (let ((im (png-decode-image buf)))
      (is-equal (+ #x1000000 #xFF0000) (image-pixel im 0 0)) (is-equal (+ #x1000000 #x00FF00) (image-pixel im 1 0))
      (is-equal (+ #x1000000 #x0000FF) (image-pixel im 0 1)) (is-equal (+ #x1000000 #x090909) (image-pixel im 1 1)))))

(deftest notebook-figure-markers
  (is-equal "![](a/b.png#3/16/60)" (nb-image-marker "a/b.png" 3 16 60))
  (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line " 4.2 ![](demo_files/x.png#3/16/60) tail")
    (is-equal " 4.2 " before) (is-equal "demo_files/x.png" ref) (is-equal 3 row) (is-equal 16 rows) (is-equal 60 cols) (is-equal " tail" after))
  (is-equal nil (nb-parse-image-line "plain text"))
  (is-equal nil (nb-parse-image-line "![](no-fragment.png)"))
  (is-equal nil (nb-parse-image-line "![](x.png#1/2)"))
  (is-equal nil (nb-parse-image-line "![](x.png#a/b/c)"))
  (is-equal "demo_files/" (nb-files-directory "demo.md"))
  (is-equal "/tmp/a/b_files/" (nb-files-directory "/tmp/a/b.md"))
  (is-equal "/tmp/x_files/" (nb-files-directory "/tmp/x.markdown"))
  ;; grouping of marker lines into figures
  (let ((items (nb-output-items (join-lines (list "title" "9.0 ![](i.png#0/3/20)" "    ![](i.png#1/3/20)" "1.0 ![](i.png#2/3/20)" "x axis" "![](j.png#0/1/5)")))))
    (is-equal '(:text :figure :text :figure) (mapcar #'car items))
    (is-equal '("i.png" 3 20 ("9.0 " "    " "1.0 ")) (butlast (cdr (second items)) 1))
    (is-equal "j.png" (second (fourth items)))))

(defun %nbf-picture-notebook (dir)
  "A notebook window with a cell that draws NBF-DRAW, run; returns (values wm notebook path)."
  (%make-directory dir)
  (let* ((path (%string-concat dir "/pic.md")) (wm (make-wm 30 100)) (nb (open-notebook wm nil)))
    (nb-set-cells nb (parse-notebook (join-lines (list "# Picture" "" "```lisp" "(nbf-draw *standard-output*)" "```"))))
    (nb-run-cell nb 1)
    (values wm nb path)))

(defun %nbf-clean (dir)
  (dolist (e (ignore-errors (%directory (%string-concat dir "/pic_files/")))) (ignore-errors (delete-file (%string-concat dir "/pic_files/" (car e)))))
  (dolist (f '("pic.md" "pic.html" "pic.pdf" "pic2.md")) (ignore-errors (delete-file (%string-concat dir "/" f)))))

(deftest notebook-pictures-in-results
  (multiple-value-bind (wm nb path) (%nbf-picture-notebook (test-tmp "nbf-test-dir"))
    (declare (ignore path))
    (let ((text (nbc-output (nbx-cell (nth 1 (nb-cells nb))))))
      ;; the saved text of the result has markers, not the placeholder characters of the picture
      (is (search "9.0 ![](image:" text))
      (is (= 5 (count-if #'nb-image-line-p (split-lines text))))
      (is (not (find-if (lambda (c) (>= (char-code c) #xF0000)) text)))
      (is (not (search (%utf8-encode #xF0000) text))))
    (wm-draw wm)
    (is (%nbw-has wm "9.0"))                                              ; and the window still shows it
    (is (search "9.0" (%nbw-cell-text nb 1)))))

(deftest notebook-pictures-save-and-reload
  (let ((dir (test-tmp "nbf-test-dir")))
    (%nbf-clean dir)
    (multiple-value-bind (wm nb path) (%nbf-picture-notebook dir)
      (declare (ignore wm))
      (let ((original (let ((p (nth-value 0 (nb-resolve-image (let ((l (find-if #'nb-image-line-p (split-lines (nbc-output (nbx-cell (nth 1 (nb-cells nb)))))))) (nth-value 1 (nb-parse-image-line l))) nil)))) p)))
        (is (image-p original))
        (nb-save nb path)
        ;; the file has markers that name a PNG beside it, and no image data or placeholder characters
        (let ((text (join-lines (read-file-lines path))))
          (is (search "![](pic_files/img-" text)) (is (search ".png#0/5/20)" text)) (is (search "9.0 ![](pic_files/" text))
          (is (not (search "image:" text)))
          (is (not (find-if (lambda (c) (>= (char-code c) #xF0000)) text))))
        (let ((files (mapcar #'car (%directory (%string-concat dir "/pic_files/")))))
          (is-equal 1 (length files)) (is (%ends-with (first files) ".png"))
          (is-equal (nb-image-file-name original) (first files))
          ;; the PNG file is the picture
          (is (string= (image-pixels original) (image-pixels (read-png-file (%string-concat dir "/pic_files/" (first files)))))))
        ;; opening the notebook again shows the picture, not text
        (let* ((wm2 (make-wm 30 100)) (nb2 (open-notebook wm2 path)) (x (nth 1 (nb-cells nb2))))
          (is-equal :saved (nbx-state x))
          (let ((segs nil))
            (dolist (l (ob-rlines (nbx-obuf x))) (dolist (sg (oline-rsegs l)) (when (and (consp (seg-style sg)) (eq (car (seg-style sg)) :image)) (setq segs (cons sg segs)))))
            (is-equal 5 (length segs)))
          (is (search "9.0" (%nb-obuf-text (nbx-obuf x))))
          (let ((line (find-if #'nb-image-line-p (split-lines (nbc-output (nbx-cell x))))))
            (is (search "![](image:" line))                                  ; held in memory by number, like a result just run
            (is (string= (image-pixels original)
                         (image-pixels (nb-resolve-image (nth-value 1 (nb-parse-image-line line)) nil)))))
          (wm-draw wm2) (is (%nbw-has wm2 "9.0"))
          ;; saving it again unchanged keeps the same file and the same text
          (let ((before (join-lines (read-file-lines path))))
            (nb-save nb2 path)
            (is-equal before (join-lines (read-file-lines path)))
            (is-equal 1 (length (%directory (%string-concat dir "/pic_files/")))))
          ;; "save as" elsewhere takes the pictures along
          (let ((other (%string-concat dir "/pic2.md")))
            (nb-save nb2 other)
            (is (probe-file (%string-concat dir "/pic2_files/" (nb-image-file-name original)))))
          ;; a result that no longer has a picture lets go of its file when saved
          (%nb-clear x) (nb-save nb2 path)
          (is-equal 0 (length (%directory (%string-concat dir "/pic_files/"))))
          (is (not (search "![](" (join-lines (read-file-lines path))))))))
    (dolist (e (ignore-errors (%directory (%string-concat dir "/pic2_files/")))) (ignore-errors (delete-file (%string-concat dir "/pic2_files/" (car e)))))
    (%nbf-clean dir)))

(deftest notebook-pictures-missing-file
  (let ((dir (test-tmp "nbf-test-dir")))
    (%nbf-clean dir)
    (multiple-value-bind (wm nb path) (%nbf-picture-notebook dir)
      (declare (ignore wm))
      (nb-save nb path)
      (dolist (e (%directory (%string-concat dir "/pic_files/"))) (delete-file (%string-concat dir "/pic_files/" (car e))))
      (clrhash *nb-png-cache*)
      ;; the notebook still opens; the result shows its markers as text
      (let* ((wm2 (make-wm 30 100)) (nb2 (open-notebook wm2 path)))
        (is (search "![](pic_files/" (%nb-obuf-text (nbx-obuf (nth 1 (nb-cells nb2))))))
        (wm-draw wm2) (is (%nbw-has wm2 "Picture"))
        ;; and exports say the picture is missing instead of failing
        (is (search "picture not available" (notebook->html (read-notebook path) dir)))))
    (%nbf-clean dir)))

(deftest notebook-pictures-in-html-and-pdf
  (let ((dir (test-tmp "nbf-test-dir")))
    (%nbf-clean dir)
    (multiple-value-bind (wm nb path) (%nbf-picture-notebook dir)
      (declare (ignore wm))
      ;; exported from the open notebook (the picture is in memory) ...
      (let ((html (notebook->html (nb-cell-list nb))))
        (is (search "class=\"figure\"" html))
        (is (search "<img alt=\"graph\" width=\"200\" height=\"100\" src=\"data:image/png;base64,iVBORw0KGgo" html))
        (is (search "9.0" html))
        (is (not (find-if (lambda (c) (>= (char-code c) #xF0000)) html))))
      (nb-save nb path)
      ;; ... and from the file, where the picture is a PNG beside it
      (let ((html (join-lines (read-file-lines (export-notebook (read-notebook path) path "html")))))
        (is (search "data:image/png;base64,iVBORw0KGgo" html))
        (is (search "class=\"axis\"" html)) (is (search "line-height:20px" html)))
      (let ((pdf-path (export-notebook (read-notebook path) path "pdf")))
        (let ((pdf (join-lines (read-file-lines pdf-path))))
          (is (and (> (length pdf) 5) (string= (subseq pdf 0 5) "%PDF-")))
          (is (search "/Subtype /Image" pdf)) (is (search "/FlateDecode" pdf)) (is (search "/Im1 Do" pdf)) (is (search "/XObject" pdf))
          (is (search "%%EOF" pdf)) (is (search "9.0" pdf))))
      (let ((lines (notebook->pdf-lines (nb-cell-list nb))))
        (is-equal 1 (count :image lines :key #'car))
        (is-equal 5 (second (cdr (find :image lines :key #'car))))))
    (%nbf-clean dir)))

(deftest notebook-plain-pdf-still-works
  ;; the PDF writer without pictures is as before
  (let ((path (test-tmp "nbf-plain.pdf")))
    (write-pdf path (list (cons :title "T") (cons :blank "") (cons :text "hello")))
    (let ((pdf (join-lines (read-file-lines path))))
      (is (search "(hello) Tj" pdf)) (is (not (search "/XObject" pdf))) (is (search "/Size 7" pdf)))
    (ignore-errors (delete-file path))))

(deftest notebook-pdf-text-after-picture
  ;; a picture whose height scales to a ratio (507 * 500/760) must not make the text after it a fraction such as 7509/19:
  ;; a PDF reader rejects that position and drops the text at the foot of the page
  (let* ((lines (list (cons :text "before") (list :image (make-image 760 507) 10 40 nil) (cons :text "after") (cons :code "more")))
         (pages (%paginate lines)) (path (test-tmp "nbf-ratio.pdf")))
    (dolist (page pages)
      (dolist (e page)
        (if (eq (first e) :image)
            (is (every #'integerp (list (second e) (third e) (fourth e) (fifth e))))
            (is (and (integerp (third e)) (integerp (fourth e)))))))
    (write-pdf path lines)
    (let ((pdf (join-lines (read-file-lines path))))
      (is (search "(after) Tj" pdf))
      (dolist (l (split-lines pdf))
        (let ((tm (search " Tm " l)))
          (when tm (is (not (find #\/ l :end tm :start (search "Tf" l))))))))
    (ignore-errors (delete-file path))))

(defun nbf-graph (out)
  "A real graph (title, axis numbers and labels in the picture) shown on the pane stream OUT: returns :DONE."
  (%draw-graph (graph-scatter '(1 2 3 4 5 6) '(2 4 5 4 6 9) :width 30 :height 8 :title "Trend" :xlabel "week" :ylabel "sales") out)
  :done)

(deftest notebook-graph-results
  ;; a graph has its title and labels in the picture: its result is nothing but rows of the picture
  (let ((dir (test-tmp "nbf-test-dir")) (g (graph-scatter '(1 2 3) '(1 2 3) :width 30 :height 8 :title "T" :xlabel "x" :ylabel "y")))
    (is-equal 30 (graph-pcols g)) (is (> (graph-cols g) 30)) (is-equal (+ 8 1 2) (graph-rows g))      ; title row, plot, x range, label row
    (%nbf-clean dir)
    (%make-directory dir)
    (let* ((path (%string-concat dir "/pic.md")) (wm (make-wm 40 110)) (nb (open-notebook wm nil)))
      (nb-set-cells nb (parse-notebook (join-lines (list "```lisp" "(nbf-graph *standard-output*)" "```"))))
      (is-equal :ok (nb-run-cell nb 0))
      (let* ((out (nbc-output (nbx-cell (first (nb-cells nb))))) (lines (split-lines out)) (graph-lines (remove-if-not #'nb-image-line-p lines)))
        (is-equal (graph-rows g) (length graph-lines))
        (is (every (lambda (l) (string= (nth-value 0 (nb-parse-image-line l)) "")) graph-lines))      ; no text beside any row
        (is (search "=> :DONE" out)))
      (nb-save nb path)
      ;; exports: the picture carries everything, so there are no side columns
      (let ((html (join-lines (read-file-lines (export-notebook (read-notebook path) path "html")))))
        (is (search "<div class=\"figure\"><img " html)) (is (not (search "class=\"axis\"" html))))
      (let* ((nb2 (open-notebook (make-wm 40 110) path)) (items (nb-output-items (nbc-output (nbx-cell (first (nb-cells nb2)))))))
        (is-equal 1 (count :figure items :key #'car))
        (let ((img (nb-resolve-image (second (find :figure items :key #'car)) nil)))
          (is-equal (graph-rows g) (third (find :figure items :key #'car)))
          (is (> (image-height img) (* 8 10))))))
    (%nbf-clean dir)))
