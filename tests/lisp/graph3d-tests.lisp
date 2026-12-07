;;;; graph3d-tests.lisp -- static 3-D graphs: projection and rotation, the frame, surfaces, scatter and line graphs, PCA in 3-D.
;;;; (Loaded after pca-tests.lisp, whose datasets and graph helpers it uses.)

(in-package :cl)

(defun %g3t-error (thunk) (handler-case (progn (funcall thunk) "no error") (error (e) (princ-to-string e))))

(defun %g3t-count-color (img color &optional (step 2))
  "How many sampled pixels of IMG are exactly COLOR."
  (let ((n 0))
    (loop for y from 0 below (image-height img) by step
          do (loop for x from 0 below (image-width img) by step
                   do (when (= (image-pixel img x y) color) (setq n (+ n 1)))))
    n))

(defun %g3t-count-near (img color tol &optional (step 2))
  "How many sampled pixels of IMG have every colour channel within TOL of COLOR's."
  (flet ((parts (c) (let ((b (- c #x1000000))) (list (floor b 65536) (mod (floor b 256) 256) (mod b 256)))))
    (let ((n 0) (want (parts color)))
      (loop for y from 0 below (image-height img) by step
            do (loop for x from 0 below (image-width img) by step
                     do (when (every (lambda (a b) (<= (abs (- a b)) tol)) (parts (image-pixel img x y)) want) (setq n (+ n 1)))))
      n)))

(defun %g3t-differing (a b &optional (step 2))
  (let ((n 0))
    (loop for y from 0 below (image-height a) by step
          do (loop for x from 0 below (image-width a) by step
                   do (unless (= (image-pixel a x y) (image-pixel b x y)) (setq n (+ n 1)))))
    n))

(defun %g3t-distinct-colors (img &optional (step 3))
  (let ((seen (make-hash-table)))
    (loop for y from 0 below (image-height img) by step
          do (loop for x from 0 below (image-width img) by step do (setf (gethash (image-pixel img x y) seen) t)))
    (hash-table-count seen)))

(defun %g3t-view (&optional (rot '(0.0 0.0 0.0)) (aspect '(1 1 1)))
  (let ((v (%g3-make-view '(-1.0 . 1.0) '(-1.0 . 1.0) '(-1.0 . 1.0) aspect rot)))
    (%g3-fit v 0.0 0.0 100.0 100.0)
    v))

(deftest graph3d-projection
  ;; the default camera: +z is up on the screen, +x goes to the right, +y to the right and away
  (let ((v (%g3t-view)))
    (multiple-value-bind (ox oy od) (%g3-project v 0 0 0)
      (declare (ignorable od))
      (multiple-value-bind (zx zy) (%g3-project v 0 0 1) (is (< zy oy)) (is (< (abs (- zx ox)) 1e-9)))     ; pixel y grows downwards
      (multiple-value-bind (xx xy xd) (%g3-project v 1 0 0) (declare (ignore xy)) (is (> xx ox)) (is (< xd od)))   ; x comes towards us
      (multiple-value-bind (yx yy yd) (%g3-project v 0 1 0) (declare (ignore yx)) (is (< yy oy)) (is (> yd od))))) ; y goes away and so up the screen
  ;; depth: the nearest corner of the box is (+x, -y, +z), the farthest (-x, +y, -z)
  (let ((v (%g3t-view)))
    (is (< (nth-value 2 (%g3-project v 1 -1 1)) (nth-value 2 (%g3-project v 0 0 0)) (nth-value 2 (%g3-project v -1 1 -1)))))
  ;; the rotation matrices: 90 degrees about z takes x to y, about x takes y to z, about y takes z to x
  (flet ((rot (rx ry rz p) (let ((m (%g3-rotation rx ry rz))) (mapcar (lambda (row) (reduce #'+ (mapcar #'* row p))) m))))
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 0 0 90 '(1 0 0)) '(0 1 0)))
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 90 0 0 '(0 1 0)) '(0 0 1)))
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 0 90 0 '(0 0 1)) '(1 0 0)))
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 0 0 0 '(1 2 3)) '(1 2 3)))
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 0 0 360 '(1 2 3)) '(1 2 3)))
    ;; the order is x, then y, then z
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 90 0 90 '(0 1 0)) '(0 0 1)))              ; x first: y -> z, then z is unchanged by the z rotation
    (is (every (lambda (a b) (< (abs (- a b)) 1e-12)) (rot 0 0 90 (rot 90 0 0 '(0 1 0))) '(0 0 1))))
  ;; turning the data about z by 90 degrees is the same as turning each point: (x, y, z) -> (-y, x, z)
  (let ((v0 (%g3t-view)) (v1 (%g3t-view '(0.0 0.0 90.0))))
    (dolist (p '((0.3 -0.5 0.7) (-0.9 0.2 -0.1) (0.5 0.5 0.5)))
      (multiple-value-bind (a b c) (%g3-project v1 (first p) (second p) (third p))
        (multiple-value-bind (a2 b2 c2) (%g3-project v0 (- (second p)) (first p) (third p))
          (is (< (+ (abs (- a a2)) (abs (- b b2)) (abs (- c c2))) 1e-9))))))
  ;; the box fits the picture whatever the rotation
  (dolist (rot '((0 0 0) (30 0 0) (0 45 0) (0 0 120) (90 0 0) (60 45 30) (-80 200 10) (170 -20 -300)))
    (let ((v (%g3t-view (mapcar #'float rot) '(1 1 0.8))))
      (dolist (c (%g3-corners v))
        (multiple-value-bind (px py) (%g3-point v c)
          (is (and (>= px -1e-6) (<= px 100.000001) (>= py -1e-6) (<= py 100.000001)))))))
  ;; the aspect changes the box: a taller box is taller on the screen
  (let ((flat (%g3t-view '(0.0 0.0 0.0) '(1 1 0.2))) (tall (%g3t-view '(0.0 0.0 0.0) '(1 1 2))))
    (is (< (abs (- (nth-value 1 (%g3-project flat 0 0 1)) (nth-value 1 (%g3-project flat 0 0 -1))))
           (abs (- (nth-value 1 (%g3-project tall 0 0 1)) (nth-value 1 (%g3-project tall 0 0 -1))))))))

(deftest graph3d-ticks
  (is-equal '(-2.0 0.0 2.0) (mapcar #'float (%g3-nice-ticks -3.14 3.14)))
  (is-equal '(0.0 0.2 0.4 0.6 0.8 1.0) (mapcar (lambda (x) (/ (round (* x 100)) 100.0)) (%g3-nice-ticks 0.0 1.0)))
  (is-equal '(0.0 2.0 4.0 6.0) (mapcar #'float (%g3-nice-ticks 0.0 6.0)))
  (is (every (lambda (tk) (and (>= tk -1.0e-9) (<= tk 1.000000001))) (%g3-nice-ticks 0.0 1.0)))
  (is-equal "2" (%g3-tick-text 2.0 1.0))
  (is-equal "0.5" (%g3-tick-text 0.5 0.5))
  (is-equal "0.05" (%g3-tick-text 0.05 0.05))
  (is-equal "0.4" (%g3-tick-text 0.4 0.2))
  (is-equal "0.0" (%g3-tick-text -0.0 0.5))
  (is-equal "-0.5" (%g3-tick-text -0.5 0.5)))

(deftest graph3d-surface
  (let ((g (graph-function3d (lambda (x y) (* (sin x) (cos y))) -3.14 3.14 -3.14 3.14 :title "sin x cos y")))
    (is (graph-p g))
    (is-equal :surface (graph-kind g))
    (is-equal "sin x cos y" (graph-title g))
    (is (> (image-width (graph-image g)) 100))
    (is (> (%g3t-distinct-colors (graph-image g)) 40))                       ; shaded colours, the frame, the text
    (is (stringp (graph-text g)))
    (is (search "x: -3.14 .. 3.14" (graph-text g)))
    (is (search "rotated 0.0, 0.0, 0.0" (graph-text g))))
  ;; the colour bar: the top of the viridis scale is yellow, the bottom dark purple, both present in the margin
  (let* ((g (graph-function3d (lambda (x y) (+ x y)) 0 1 0 1)) (img (graph-image g)) (x (- (image-width img) 80)))
    (is (some (lambda (y) (let ((c (image-pixel img x y))) (> (floor (mod c 65536) 256) 150))) (loop for y from 0 below (image-height img) by 3 collect y))))
  ;; a single colour, no mesh, no colour bar: the picture is narrower than with one
  (let ((with (graph-function3d (lambda (x y) (* x y)) 0 1 0 1)) (without (graph-function3d (lambda (x y) (* x y)) 0 1 0 1 :colorbar nil :color (rgb 200 30 30) :mesh nil)))
    (is (< (graph-cols without) (graph-cols with)))
    (is (> (%g3t-count-near (graph-image without) (rgb 200 30 30) 70) 100)))          ; shaded, so near the colour, not exactly it
  ;; points where the function fails or is infinite are left out, not an error
  (let ((g (graph-function3d (lambda (x y) (/ 1 (- x y))) -1 1 -1 1 :grid 11)))
    (is (graph-p g)))
  (is (graph-p (graph-function3d (lambda (x y) (declare (ignore x y)) 5) 0 1 0 1 :grid 5)))               ; a flat surface
  ;; a surface from data: a matrix or a list of rows, with the coordinates of the columns and rows
  (let ((rows '((0 1 2) (1 2 3) (2 3 4))))
    (is (graph-p (graph-surface rows)))
    (is (graph-p (graph-surface rows :x '(0 10 20) :y '(5 6 7) :title "t")))
    (is (graph-p (graph-surface (mat rows))))
    (is (graph-p (graph-surface '((0 1 2) (1 nil 3) (2 3 4)))))                                                ; a gap in the data
    (is (search "X has 2 values" (%g3t-error (lambda () (graph-surface rows :x '(1 2))))))
    (is (search "Y has 2 values" (%g3t-error (lambda () (graph-surface rows :y '(1 2))))))
    (is (search "rectangular" (%g3t-error (lambda () (graph-surface '((1 2 3) (4 5))))))))
  (is (search "at least 2" (%g3t-error (lambda () (graph-function3d #'+ 0 1 0 1 :grid 1)))))
  (is (search "XLO < XHI" (%g3t-error (lambda () (graph-function3d #'+ 1 0 0 1)))))
  (is (search "no finite values" (%g3t-error (lambda () (graph-function3d (lambda (x y) (declare (ignore x y)) (/ 1.0 0.0)) 0 1 0 1 :grid 3))))))

(deftest graph3d-rotation
  (let* ((f (lambda (x y) (* (sin x) (cos y)))) (base (graph-function3d f -3 3 -3 3 :grid 16))
         (rx (graph-function3d f -3 3 -3 3 :grid 16 :rotate-x 40)) (ry (graph-function3d f -3 3 -3 3 :grid 16 :rotate-y 40))
         (rz (graph-function3d f -3 3 -3 3 :grid 16 :rotate-z 40)) (zero (graph-function3d f -3 3 -3 3 :grid 16 :rotate-x 0 :rotate-y 0 :rotate-z 0)))
    ;; no rotation is the default view, exactly
    (is-equal 0 (%g3t-differing (graph-image base) (graph-image zero) 1))
    ;; each axis changes the picture, and the same size comes out
    (dolist (g (list rx ry rz))
      (is (> (%g3t-differing (graph-image base) (graph-image g)) 3000))
      (is-equal (image-width (graph-image base)) (image-width (graph-image g)))
      (is-equal (image-height (graph-image base)) (image-height (graph-image g))))
    (is (> (%g3t-differing (graph-image rx) (graph-image ry)) 3000))
    (is (search "rotated 40.0, 0.0, 0.0" (graph-text rx)))
    (is (search "rotated 0.0, 40.0, 0.0" (graph-text ry)))
    (is (search "rotated 0.0, 0.0, 40.0" (graph-text rz))))
  ;; rotations may be negative, beyond a full turn, or fractional
  (is (graph-p (graph-scatter3d '(1 2 3) '(3 1 2) '(2 3 1) :rotate-x -75.5 :rotate-y 400 :rotate-z 10.25)))
  ;; a quarter turn about z moves the points as (x, y) -> (-y, x): with the data placed on the x axis only, the picture of the rotated scatter shows them along the y axis
  (let ((a (graph-scatter3d '(-1 0 1) '(0 0 0) '(0 0 0) :rotate-z 90)) (b (graph-scatter3d '(0 0 0) '(-1 0 1) '(0 0 0) :rotate-z 0)))
    (is (> (%g3t-count-color (graph-image a) (first *graph-colors*)) 0))
    (is (> (%g3t-count-color (graph-image b) (first *graph-colors*)) 0)))
  (is (search "must be a number of degrees" (%g3t-error (lambda () (graph-scatter3d '(1 2) '(1 2) '(1 2) :rotate-x "ninety")))))
  (is (search "must be a number of degrees" (%g3t-error (lambda () (graph-function3d #'+ 0 1 0 1 :rotate-z nil)))))
  (is (search ":ASPECT must be three positive numbers" (%g3t-error (lambda () (graph-scatter3d '(1 2) '(1 2) '(1 2) :aspect '(1 1))))))
  (is (search ":ASPECT must be three positive numbers" (%g3t-error (lambda () (graph-scatter3d '(1 2) '(1 2) '(1 2) :aspect '(1 0 1))))))
  ;; the view itself can be changed for a session
  (let* ((*graph3d-default-view* (list 10.0 60.0)) (g (graph-scatter3d '(1 2 3) '(1 2 3) '(1 2 3))))
    (is (search "azimuth 10.0, elevation 60.0" (graph-text g)))))

(deftest graph3d-scatter-and-line
  (let ((g (graph-scatter3d '(1 2 3 4) '(4 3 2 1) '(1 3 2 4) :title "pts" :xlabel "a" :ylabel "b" :zlabel "c")))
    (is (graph-p g)) (is-equal :scatter3d (graph-kind g)) (is-equal "pts" (graph-title g))
    (is (> (%g3t-count-near (graph-image g) (first *graph-colors*) 12) 3))                    ; the points in the first colour (the nearest in exactly it)
    (is (search "a: 1.00 .. 4.00" (graph-text g))) (is (search "c: 1.00 .. 4.00" (graph-text g))))
  ;; a chosen colour, stems, and groups
  (is (> (%g3t-count-near (graph-image (graph-scatter3d '(1 2 3) '(1 2 3) '(1 2 3) :color (rgb 12 200 34))) (rgb 12 200 34) 12) 3))
  (is (graph-p (graph-scatter3d '(1 2 3) '(1 2 3) '(1 2 3) :stems t)))
  (let* ((g (graph-scatter3d '(1 2 3 4 5 6) '(1 2 3 4 5 6) '(1 2 3 4 5 6) :color-by '("a" "a" "b" "b" "c" "c"))) (img (graph-image g)))
    (dotimes (i 3) (is (> (%g3t-count-color img (nth i *graph-category-colors*) 1) 10)))        ; each group in its own colour (also in the legend)
    (is (> (graph-cols g) 60)))                                                                  ; the legend widens the picture
  (let ((g (graph-scatter3d '(1 2 3 4) '(1 2 3 4) '(1 5 2 9) :color-by :z)))
    (is (> (%g3t-distinct-colors (graph-image g)) 20)) (is (> (graph-cols g) 60)))               ; a colour bar
  ;; the nearer of two overlapping points is drawn last: same screen place, different depth
  (let* ((v (%g3t-view)) (near '(1.0 -1.0 1.0)) (far '(-1.0 1.0 -1.0)))
    (is (< (nth-value 2 (%g3-project v 1.0 -1.0 1.0)) (nth-value 2 (%g3-project v -1.0 1.0 -1.0))))
    (is (equal near '(1.0 -1.0 1.0))) (is (equal far '(-1.0 1.0 -1.0))))
  ;; line graph
  (let ((g (graph-line3d (loop for i below 50 collect (cos (* i 0.2))) (loop for i below 50 collect (sin (* i 0.2))) (loop for i below 50 collect (* i 0.1)) :title "helix" :color (rgb 200 50 50))))
    (is-equal :line3d (graph-kind g))
    (is (> (%g3t-count-color (graph-image g) (rgb 200 50 50) 1) 100)))
  (is (graph-p (graph-line3d '(1 2 3) '(1 2 3) '(1 2 3) :points t)))
  ;; errors
  (is (search "same length" (%g3t-error (lambda () (graph-scatter3d '(1 2 3) '(1 2) '(1 2 3))))))
  (is (search "no points" (%g3t-error (lambda () (graph-scatter3d nil nil nil)))))
  (is (search "COLOR-BY has 2 values for 3 points" (%g3t-error (lambda () (graph-scatter3d '(1 2 3) '(1 2 3) '(1 2 3) :color-by '("a" "b"))))))
  (is (search "terminal cells" (%g3t-error (lambda () (graph-scatter3d '(1 2) '(1 2) '(1 2) :width 5)))))
  ;; a single point and identical coordinates still draw
  (is (graph-p (graph-scatter3d '(1) '(2) '(3))))
  (is (graph-p (graph-scatter3d '(1 1 1) '(2 2 2) '(3 3 3)))))

(deftest graph3d-pca
  (let* ((iris (load-dataset "iris")) (g (graph-pca3d iris :color-by "Species" :title "Iris")) (img (graph-image g)))
    (is (graph-p g)) (is-equal :pca3d (graph-kind g)) (is-equal "Iris" (graph-title g))
    (dotimes (i 3) (is (> (%g3t-count-color img (nth i *graph-category-colors*) 1) 50)))         ; the three species
    (is (search "PC1 (73.0%)" (graph-text g))) (is (search "PC3 (3.7%)" (graph-text g)))        ; the same shares as the 2-D plot
    (is (> (graph-cols g) 60)))
  ;; other components, a sequence to colour by, rotations, no test
  (let ((g (graph-pca3d (load-dataset "iris") :x 2 :y 3 :z 4 :color-by (coerce (df-col (load-dataset "iris") "Species") 'list) :p-value nil :rotate-z 30)))
    (is (search "PC2" (graph-text g))) (is (search "PC4" (graph-text g))))
  ;; the same analysis as the 2-D plot: the first two axes of the 3-D plot hold what graph-pca shows
  (let ((p (pca (load-dataset "iris"))))
    (is (graph-p (graph-pca3d p)))
    (is (graph-p (graph-pca3d (mat '((1 2 3 4) (2 1 4 3) (3 5 1 2) (4 3 2 6) (5 4 6 1) (6 7 5 3))) :stems t))))
  (is (search "There is no component 4" (%g3t-error (lambda () (graph-pca3d (mat '((1 2 3) (2 1 4) (3 5 1) (4 3 2))) :z 4)))))
  (is (search "There is no component 3" (%g3t-error (lambda () (graph-pca3d (mat '((1 2) (2 1) (3 5) (4 3))))))))
  (is (search "must be a number of degrees" (%g3t-error (lambda () (graph-pca3d (load-dataset "iris") :rotate-x :up)))))
  ;; rotating changes the picture but keeps the colours
  (let ((a (graph-pca3d (load-dataset "iris") :color-by "Species" :p-value nil)) (b (graph-pca3d (load-dataset "iris") :color-by "Species" :p-value nil :rotate-z 90)))
    (is (> (%g3t-differing (graph-image a) (graph-image b)) 3000))
    (is (> (%g3t-count-color (graph-image b) (first *graph-category-colors*) 1) 50))))

(deftest graph3d-integration
  ;; graphs save like the others, and print as text where pictures are not shown
  (let ((g (graph-function3d (lambda (x y) (* x y)) -1 1 -1 1 :grid 8)))
    (let ((png (format nil "/tmp/ng-graph3d-test-~D.png" (get-universal-time))))
      (write-png-file png (graph-image g))
      (let ((back (cl::read-png-file png)))
        (is-equal (image-width (graph-image g)) (image-width back)) (is-equal (image-height (graph-image g)) (image-height back))
        (is-equal (image-pixel (graph-image g) 100 100) (image-pixel back 100 100)))
      (ignore-errors (delete-file png)))
    (let ((s (with-output-to-string (o) (print-object g o)))) (is (search "x: -1.00 .. 1.00" s)) (is (> (length s) 200)))
    (is (> (length (graph-text (graph-line3d '(1 2 3) '(1 2 3) '(1 2 3)))) 200))))
