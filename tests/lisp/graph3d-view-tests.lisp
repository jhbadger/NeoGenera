;;;; graph3d-view-tests.lisp -- turning 3-D graphs: ROTATE-GRAPH, the graph viewer window, and clicking a graph in a notebook.
;;;; Uses %g3t-differing (graph3d-tests.lisp) and %nbw-open (notebook-window-tests.lisp).

(in-package :cl)

(defun %g3v-graph (&rest args)
  (apply #'graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 10 :width 40 :height 16 args))

(deftest rotate-graph
  (let ((g (%g3v-graph)))
    (is (graph-rotatable-p g))
    (is-equal '(0.0 0.0 0.0) (graph-rotation g))
    (let ((r (rotate-graph g 30 0 45)))
      (is-equal '(30.0 0.0 45.0) (graph-rotation r))
      (is-equal (graph-cols g) (graph-cols r)) (is-equal (graph-rows g) (graph-rows r))
      (is (> (%g3t-differing (graph-image g) (graph-image r)) 100))                 ; it is a different picture
      (is (graph-rotatable-p r))                                                    ; and can be turned again
      (is-equal 0 (%g3t-differing (graph-image g) (graph-image (rotate-graph r 0 0 0))))   ; turning back gives the first picture
      (is (not (equal (graph-text g) (graph-text r)))))                             ; the text projection turns too
    ;; the rotation the graph was made with is kept
    (is-equal '(0.0 0.0 20.0) (graph-rotation (%g3v-graph :rotate-z 20)))
    (is-equal '(10.0 0.0 0.0) (graph-rotation (rotate-graph (%g3v-graph :rotate-z 20) 10))))
  ;; every kind of 3-D graph can be turned; the others cannot
  (dolist (g (list (graph-surface (list '(1.0 2.0 3.0) '(2.0 3.0 1.0) '(3.0 1.0 2.0))) (graph-scatter3d '(1 2 3) '(2 3 1) '(3 1 2))
                   (graph-line3d '(1 2 3) '(2 3 1) '(3 1 2))))
    (is (graph-rotatable-p g)))
  (let ((flat (graph-scatter '(1 2 3) '(1 2 3))))
    (is (not (graph-rotatable-p flat))) (is-equal nil (graph-rotation flat))
    (is (handler-case (progn (rotate-graph flat 1 2 3) nil) (error () t))))
  (is (handler-case (progn (rotate-graph (%g3v-graph) "x") nil) (error () t)))
  (is (not (graph-rotatable-p 42))))

(deftest graph-window
  (let ((wm (make-wm 40 100)) (g (%g3v-graph)))
    (let ((*wm* wm))
      (view-graph g)
      (let ((win (wm-focus wm)))
        (is (typep win 'graph-window))
        (wm-draw wm)
        (is (screen-has wm ":rotate-x 0 :rotate-y 0 :rotate-z 0"))
        (flet ((key (code &optional (mods 0)) (window-key win (normalize-key code mods)) (wm-draw wm))
               (rot () (graph-rotation (gw-graph win))))
          (key :right) (is-equal '(0.0 0.0 10.0) (rot))
          (key :left) (key :left) (is-equal '(0.0 0.0 -10.0) (mapcar (lambda (a) (if (> a 180) (- a 360) a)) (rot)))
          (key :up) (is-equal 10.0 (first (rot)))
          (key :down) (is-equal 0.0 (mod (first (rot)) 360.0))
          (key (char-code #\y)) (is-equal 10.0 (second (rot)))
          (key (char-code #\Y)) (is-equal 0.0 (mod (second (rot)) 360.0))
          (key (char-code #\+)) (is-equal 20.0 (gw-step win))
          (key (char-code #\-)) (key (char-code #\-)) (key (char-code #\-)) (key (char-code #\-)) (is-equal 5.0 (gw-step win))   ; never below 5
          (dotimes (i 4) (key (char-code #\+))) (is-equal 45.0 (gw-step win))                                         ; never above 45
          (setf (gw-step win) 10.0)
          ;; r goes back to where the graph began
          (key (char-code #\z)) (key (char-code #\r))
          (is-equal '(0.0 0.0 0.0) (rot))
          ;; the picture follows the rotation
          (let ((before (graph-image (gw-graph win))))
            (key :right)
            (is (> (%g3t-differing before (graph-image (gw-graph win))) 50))))
        ;; a drag across the picture turns it: sideways about z, up and down about x
        (setf (gw-graph win) g)
        (window-mouse win :press 5 5 0 0)
        (window-mouse win :drag 8 3 0 0)
        (is-equal (list (mod -8.0 360.0) 0.0 12.0) (graph-rotation (gw-graph win)))
        (window-mouse win :release 8 3 0 0)
        (is-equal nil (gw-drag win))
        (window-mouse win :drag 20 20 0 0)                                           ; a drag that never began does nothing
        (is-equal (list (mod -8.0 360.0) 0.0 12.0) (graph-rotation (gw-graph win)))
        ;; q closes it
        (window-key win (normalize-key (char-code #\q) 0))
        (is (not (member win (wm-windows wm)))))
      ;; a graph that is not 3-D opens too, and says so when asked to turn
      (view-graph (graph-scatter '(1 2 3) '(1 2 3)))
      (let ((win (wm-focus wm)))
        (is (typep win 'graph-window))
        (window-key win (normalize-key :left 0)) (wm-draw wm)
        (is (screen-has wm "not 3-D")))
      (is-equal :error (handler-case (progn (view-graph 42) nil) (error () :error))))))

(deftest graph-click-in-a-notebook
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 8 :width 40 :height 12)" "```")) :rows 40 :cols 100)
    (nb-run-cell nb 0) (wm-draw wm)
    (let ((hit (find 'graph (nb-hits nb) :key (lambda (h) (pres-type (fourth h))))))
      (is hit)
      (when hit
        (is-equal nil (some (lambda (w) (typep w 'graph-window)) (wm-windows wm)))
        (wm-mouse wm :press (second hit) (first hit) 0 0) (wm-mouse wm :release (second hit) (first hit) 0 0) (wm-draw wm)
        (is (some (lambda (w) (typep w 'graph-window)) (wm-windows wm)))
        (is (graph-rotatable-p (gw-graph (find-if (lambda (w) (typep w 'graph-window)) (wm-windows wm)))))))))
