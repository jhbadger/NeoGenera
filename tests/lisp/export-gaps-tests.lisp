;;;; export-gaps-tests.lisp -- fig.width and fig.height in PDF exports, and fig.views (several rotated views of a 3-D graph).
;;;; Uses %nbf-picture-notebook and %nbf-clean (notebook-figures-tests.lisp), %nbw-open (notebook-window-tests.lisp), test-tmp.

(in-package :cl)

(defun %egt-image-entry (cells)
  "The (:image x y width height image) entry on the first page of the PDF made from CELLS."
  (find :image (apply #'append (%paginate (notebook->pdf-lines cells))) :key #'car))

(deftest pdf-figure-size
  (let ((dir (test-tmp "egt-dir")))
    (%nbf-clean dir)
    (multiple-value-bind (wm nb path) (%nbf-picture-notebook dir)
      (declare (ignore wm path))
      (let* ((cells (nb-cell-list nb)) (code (find :code cells :key #'nbc-kind)))
        ;; as the picture is: 200 x 100 pixels are 150 x 75 points
        (is-equal nil (sixth (find :image (notebook->pdf-lines cells) :key #'car)))
        (let ((e (%egt-image-entry cells))) (is-equal 150 (fourth e)) (is-equal 75 (fifth e)))
        ;; fig.width: the width in pixels, the height follows the picture's proportions
        (setf (nbc-attrs code) "fig.width=100")
        (is-equal '(100 50) (sixth (find :image (notebook->pdf-lines cells) :key #'car)))
        (let ((e (%egt-image-entry cells))) (is-equal 75 (fourth e)) (is (<= 37 (fifth e) 38)))
        ;; fig.height alone, and both (the picture may be stretched)
        (setf (nbc-attrs code) "fig.height=50")
        (is-equal '(100 50) (sixth (find :image (notebook->pdf-lines cells) :key #'car)))
        (setf (nbc-attrs code) "fig.width=100 fig.height=100")
        (let ((e (%egt-image-entry cells))) (is-equal 75 (fourth e)) (is-equal 75 (fifth e)))
        ;; larger than the page: scaled down to fit, keeping the proportions
        (setf (nbc-attrs code) "fig.width=2000")
        (let ((e (%egt-image-entry cells))) (is (<= (fourth e) 500)) (is (< (abs (- (/ (fifth e) (fourth e)) 1/2)) 0.02)))
        ;; the options of other cells do not matter, and the file is written
        (setf (nbc-attrs code) "fig.width=100 echo=false")
        (let ((pdf (export-notebook cells (%string-concat dir "/pic.md") "pdf")))
          (is (probe-file pdf))
          (is (search "/Subtype /Image" (join-lines (read-file-lines pdf)))))))
    (%nbf-clean dir)))

(deftest picture-size-in-paginate
  ;; the size given on the line decides, the picture's own size when there is none
  (let ((img (make-image 200 100 (rgb 1 2 3))))
    (flet ((entry (spec) (find :image (apply #'append (%paginate (list (cons :image spec)))) :key #'car)))
      (is-equal '(150 75) (let ((e (entry (list img 5 20 nil)))) (list (fourth e) (fifth e))))
      (is-equal '(60 30) (let ((e (entry (list img 5 20 nil '(80 40))))) (list (fourth e) (fifth e))))
      (is-equal '(150 75) (let ((e (entry (list img 5 20 nil nil)))) (list (fourth e) (fifth e)))))))

(deftest view-rotations
  (let ((g (graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 6 :width 40 :height 12)))
    (is-equal '((0.0 0.0 90.0) (0.0 0.0 180.0) (0.0 0.0 270.0)) (nb-view-rotations "4" g))
    (is-equal '((0.0 0.0 120.0) (0.0 0.0 240.0)) (nb-view-rotations "3" g))
    (is-equal nil (nb-view-rotations "1" g)) (is-equal nil (nb-view-rotations "0" g)) (is-equal nil (nb-view-rotations "40" g))
    (is-equal '((0.0 0.0 90.0) (20.0 0.0 45.0)) (nb-view-rotations "0:0:90,20:0:45" g))
    (is-equal '((1.5 2.0 3.0)) (nb-view-rotations "1.5:2:3" g))
    (is-equal nil (nb-view-rotations "1:2" g)) (is-equal nil (nb-view-rotations "" g)) (is-equal nil (nb-view-rotations "banana" g))
    ;; the steps start from the rotation the graph has, and keep its other angles
    (let ((turned (rotate-graph g 10 20 30)))
      (is-equal '((10.0 20.0 120.0) (10.0 20.0 210.0) (10.0 20.0 300.0)) (nb-view-rotations "4" turned)))))

(defun %egt-count (needle text)
  (let ((n 0) (pos 0)) (loop (let ((p (search needle text :start2 pos))) (if p (setq n (+ n 1) pos (+ p 1)) (return n))))))

(defun %egt-output (nb n) (%nb-obuf-text (nbx-obuf (nth n (nb-cells nb)))))

(deftest figure-views-in-results
  (let ((code "(graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 6 :width 40 :height 12 :title \"FigV\")"))
    (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" code "```" "" "```lisp fig.views=3" code "```" "" "```lisp fig.views=0:0:90,45:0:0" code "```"
                                                              "" "```lisp fig.views=3" "(graph-scatter '(1 2 3) '(1 2 3) :title \"Flat\")" "```"
                                                              "" "```lisp fig.views=3" "(+ 1 2)" "```"
                                                              "" "```lisp fig.views=3" "(values (graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 6 :width 40 :height 12 :title \"A\") (graph-function3d (lambda (x y) x) -1 1 -1 1 :grid 6 :width 40 :height 12 :title \"B\"))" "```")))
      (declare (ignore wm))
      (dotimes (i 6) (is-equal :ok (nb-run-cell nb i)))
      (is-equal 1 (%egt-count "FigV" (%egt-output nb 0)))                           ; without the option: the graph once
      (is-equal 3 (%egt-count "FigV" (%egt-output nb 1)))                           ; fig.views=3: the graph and two more views
      (is-equal 3 (%egt-count "FigV" (%egt-output nb 2)))                           ; two rotations given: the graph and those two
      (is-equal 1 (%egt-count "Flat" (%egt-output nb 3)))                           ; a graph that is not 3-D has no other views
      (is (not (search "view" (%egt-output nb 4))))                                 ; no graph at all: nothing added
      (is-equal 3 (%egt-count "A" (let ((o (%egt-output nb 5))) (subseq o (search "A" o)))))   ; several graphs: each gets its views
      ;; the extra views are part of the saved result, so they reach the exports
      (is-equal 3 (%egt-count "FigV" (nbc-output (nbx-cell (nth 1 (nb-cells nb)))))))
    ;; in a Wolfram cell too
    (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```wolfram fig.views=2" "Plot3D[x y, {x, 0, 1}, {y, 0, 1}, PlotPoints -> 6, PlotLabel -> \"WolV\"]" "```")))
      (declare (ignore wm))
      (is-equal :ok (nb-run-cell nb 0))
      (is-equal 2 (%egt-count "WolV" (%egt-output nb 0))))))
