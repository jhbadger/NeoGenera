;;;; graphics-tests.lisp -- images, the kitty placeholder encoding, half blocks, graphs.

(in-package :cl)

(deftest image-drawing
  (let ((img (make-image 40 20 (rgb 255 255 255))))
    (is-equal (rgb 255 255 255) (image-pixel img 0 0))
    (image-fill-rect img 10 5 5 5 (rgb 255 0 0))
    (is-equal (rgb 255 0 0) (image-pixel img 12 7))
    (is-equal (rgb 255 255 255) (image-pixel img 9 7))
    (image-line img 0 15 39 15 (rgb 0 0 255) 3)
    (is-equal (rgb 0 0 255) (image-pixel img 20 15))      ; on the line
    (is-equal (rgb 255 255 255) (image-pixel img 20 10))  ; off it
    (image-disc img 30 5 3 (rgb 0 128 0))
    (is-equal (rgb 0 128 0) (image-pixel img 30 5))
    ;; anti-aliasing: the disc's edge is a blend
    (let ((edge (image-pixel img 32 6))) (is (not (member edge (list (rgb 0 128 0) (rgb 255 255 255))))))
    (is (null (ignore-errors (image-pixel img 40 0))))
    (is (null (ignore-errors (%img-line "abc" 40 20 0 0 1 1 0 1))))))   ; pixel string too short

(deftest image-placeholder-encoding
  (is-equal 297 (length *image-diacritics*))
  (is-equal #x0305 (aref *image-diacritics* 0))
  (is-equal #x1D244 (aref *image-diacritics* 296))
  (let ((code (image-cell-code 7 3 41)))
    (is (image-cell-p code))
    (is-equal '(7 3 41) (multiple-value-list (%image-cell-parts code)))
    (is (not (image-cell-p #x10FFFF)))
    (is-equal " " (%cell-string code)))
  ;; the flush writes U+10EEEE with the image number as colour and the row and column as diacritics
  (let ((*graphics* :kitty) (s (make-screen 3 10)) (img (make-image 20 20)))
    (graphics-reset)
    (let ((key (image-placement-key img 4 2)))
      (screen-put s 1 2 (image-cell-code key 1 3) -1 -1 0)
      (let* ((out (coerce (screen-flush s nil :truecolor) 'list)) (p (position #x10EEEE out)))
        (is p)
        (is-equal (aref *image-diacritics* 1) (nth (+ p 1) out))
        (is-equal (aref *image-diacritics* 3) (nth (+ p 2) out))
        (let ((id (placement-term-id (gethash key *placements*))))
          (is (<= 1 id 255))
          ;; the SGR before it sets the foreground to the 256-colour index ID
          (is (search (map 'list #'char-code (format nil "38;5;~D" id)) out))))
      (graphics-reset)))
  (is (null (ignore-errors (image-placement-key (make-image 10 10) 400 2)))))

(deftest terminal-replies-are-not-keys
  ;; graphics and XTVERSION replies arriving later must not turn into keystrokes
  (let ((esc (string (code-char 27))))
    (is-equal '((:key 97 0)) (%term-parse (%string-concat esc "_Gi=31;OK" esc "\\" "a")))
    (is-equal '((:key 98 0)) (%term-parse (%string-concat esc "P>|kitty(0.35)" esc "\\" "b")))
    (is-equal '((:key 95 2)) (%term-parse (%string-concat esc "_")))))                 ; Meta-_ still works

(deftest image-in-window
  (multiple-value-bind (wm lw) (make-test-wm 30 100)
    (let ((img (make-image 80 40 (rgb 255 0 0))))
      (image-fill-rect img 0 20 80 20 (rgb 0 0 255))
      ;; half blocks when the terminal does not draw images: red over blue
      (let ((*graphics* nil))
        (draw-image img :stream (lw-stream lw) :cols 8 :rows 2)
        (wm-draw wm)
        (let ((pos (block find (dotimes (r 30) (dotimes (c 100) (when (= 9600 (car (screen-cell (wm-screen wm) r c))) (return-from find (cons r c))))))))
          (is pos)
          (when pos
            (destructuring-bind (ch fg bg at) (screen-cell (wm-screen wm) (car pos) (cdr pos))
              (declare (ignore ch at))
              (is-equal (rgb 255 0 0) fg)
              (is-equal (rgb 255 0 0) bg))           ; the first cell row is all red
            (destructuring-bind (ch fg bg at) (screen-cell (wm-screen wm) (+ 1 (car pos)) (cdr pos))
              (declare (ignore ch at))
              (is-equal (rgb 0 0 255) fg)))))
      ;; placeholder cells when it does
      (let ((*graphics* :kitty))
        (wm-draw wm)
        (is (block find (dotimes (r 30) (dotimes (c 100) (when (image-cell-p (car (screen-cell (wm-screen wm) r c))) (return-from find t)))))))
      (graphics-reset))))

(deftest graphs
  (let* ((xs (loop for i below 50 collect (/ i 5.0)))
         (g (graph-line xs (mapcar #'sin xs) :title "Sine" :width 40 :height 10)))
    (is (graph-p g))
    (is-equal 40 (graph-pcols g)) (is-equal 10 (graph-prows g))                   ; the plot
    (is (> (graph-cols g) 40)) (is (> (graph-rows g) 10))                          ; the picture, with room for the labels
    (is (image-p (graph-image g)))
    ;; the title and the numbers of the axes are drawn into the picture, in its margins
    (let* ((img (graph-image g)) (bg (image-pixel img 0 0)) (cw (/ (image-width img) (graph-cols g))) (ch (/ (image-height img) (graph-rows g)))
           (ml (- (graph-cols g) 40)))
      (flet ((ink-in (x0 y0 x1 y1) (block found (loop for y from y0 below y1 do (loop for x from x0 below x1 do (when (/= (image-pixel img x y) bg) (return-from found t)))) nil)))
        (is (ink-in (round (* ml cw)) 0 (round (* (graph-cols g) cw)) (round ch)))                         ; the title row
        (is (ink-in 0 (round ch) (round (* (- ml 1) cw)) (round (* 2 ch))))                              ; the label of the top of the y axis
        (is (ink-in (round (* ml cw)) (round (* (+ 1 10) ch)) (round (* (graph-cols g) cw)) (round (* (+ 2 10) ch))))))   ; the x range
    ;; printed (any stream other than a window pane), a graph is the text plot
    (is (%string-search "Sine" (prin1-to-string g) 0))
    (is (string= (graph-text g) (prin1-to-string g)))
    (is (graph-p (graph-scatter xs xs)))
    (is (graph-p (graph-function #'exp 0 1)))
    (is (graph-p (graph-histogram (loop for i below 100 collect (mod (* i 37) 11)))))
    (let ((m (make-matrix 3 4)))
      (dotimes (i 3) (dotimes (j 4) (setf (mref m i j) (+ i j))))
      (is (graph-p (graph-heatmap m))))
    ;; in a window with terminal graphics: the image rows (the title and axis ranges are part of the picture)
    (multiple-value-bind (wm lw) (make-test-wm 30 100)
      (let ((*graphics* :kitty))
        (present g :stream (lw-stream lw))
        (wm-draw wm)
        (is (block find (dotimes (r 30) (dotimes (c 100) (when (image-cell-p (car (screen-cell (wm-screen wm) r c))) (return-from find t))))))
        (graphics-reset))
      ;; without: the text plot
      (let ((*graphics* nil))
        (type-line wm "(graph-function (function sin) 0 6 :title \"Plain\")")
        (is (screen-has wm "Plain"))
        (is (not (block find (dotimes (r 30) (dotimes (c 100) (when (image-cell-p (car (screen-cell (wm-screen wm) r c))) (return-from find t)))))))))))

(deftest boxplot-statistics
  (multiple-value-bind (q1 med q3 low high outliers) (%boxplot-stats '(1 2 3 4 5 6 7 8 9 100) 1.5)
    (is-equal 3.25 q1) (is-equal 5.5 med) (is-equal 7.75 q3) (is-equal 1 low) (is-equal 9 high) (is-equal '(100) outliers))
  (multiple-value-bind (q1 med q3 low high outliers) (%boxplot-stats '(1 2 3 4 5 6 7 8 9 100) nil)    ; whiskers to the extremes
    (declare (ignore q1 med q3)) (is-equal 1 low) (is-equal 100 high) (is-equal nil outliers))
  (multiple-value-bind (q1 med q3 low high outliers) (%boxplot-stats '(-30 4 5 6 7 8 9 nil 10) 1.5)    ; a low outlier; NIL is left out
    (declare (ignore q1 med q3)) (is-equal 4 low) (is-equal 10 high) (is-equal '(-30) outliers))
  (multiple-value-bind (q1 med q3 low high outliers) (%boxplot-stats '(3) 1.5)
    (is (and (= q1 3) (= med 3) (= q3 3) (= low 3) (= high 3) (null outliers)))))

(deftest graph-boxplot
  (let* ((data '(1 2 3 4 5 6 7 8 9 100)) (g (graph-boxplot (list data) :width 20 :height 10)))
    (is (graph-p g)) (is-equal :boxplot (graph-kind g))
    (is-equal 20 (graph-pcols g)) (is-equal 10 (graph-prows g))
    ;; printed anywhere but in a picture-showing window it is the text plot, which keeps its horizontal layout
    (is (string= (graph-text g) (plot-boxplot (list data))))
    (is (string= (graph-text g) (prin1-to-string g)))
    ;; the picture: where the box, the median and the outlier are, from the layout of the plot
    (let* ((img (graph-image g)) (cw (/ (image-width img) (graph-cols g))) (ch (/ (image-height img) (graph-rows g)))
           (ml (- (graph-cols g) 20)) (x0 (* ml cw)) (y0 0) (w (* 20 cw)) (h (* 10 ch))
           (pad (max 4 (* 0.04 (min w h)))) (sy (/ (- h (* 2 pad)) (- (graph-ymax g) (graph-ymin g))))
           (bg (image-pixel img 0 0)) (color (first *graph-colors*)))
      (flet ((yat (v) (+ y0 (- h pad (* sy (- v (graph-ymin g)))))))
        (let ((cx (+ x0 (* 0.5 w))))
          (is-equal (%mix color (rgb 0 0 0) 0.35) (image-pixel img (round cx) (round (yat 100))))          ; the outlier's dot
          (is-equal (%mix color bg 0.6) (image-pixel img (round (- cx 8)) (round (/ (+ (yat 5.5) (yat 3.25)) 2))))   ; inside the box, below the median
          (multiple-value-bind (r gg b) (%rgb-parts (image-pixel img (round (- cx 8)) (round (yat 5.5))))    ; on the median line
            (is (< (+ r gg b) 300)))
          (is-equal bg (image-pixel img (round (- cx 8)) (round (yat 20)))))))))                           ; nothing above the box but the outlier

(deftest graph-boxplot-groups-and-labels
  (let ((g (graph-boxplot (list '(1 2 3 4 5) '(2 3 4 5 6) '(3 4 5 6 7)) :labels '("alpha" "beta" "gamma") :title "T" :xlabel "x" :ylabel "y" :width 30 :height 8 :p-value nil)))
    (is-equal 3 (round (- (graph-xmax g) 0.5)))
    (is-equal (+ 8 1 2) (graph-rows g))                                          ; title, plot, names under the boxes, label line
    (let* ((img (graph-image g)) (cw (/ (image-width img) (graph-cols g))) (ch (/ (image-height img) (graph-rows g)))
           (ml (- (graph-cols g) 30)) (bg (image-pixel img 0 0)))
      (flet ((ink-in (x0 y0 x1 y1) (block found (loop for y from (round y0) below (round y1) do (loop for x from (round x0) below (round x1) do (when (/= (image-pixel img x y) bg) (return-from found t)))) nil)))
        ;; a name is written under the middle of each box
        (dotimes (i 3)
          (let ((centre (+ (* ml cw) (* (/ (+ i 0.5) 3) 30 cw))))
            (is (ink-in (- centre (* 2 cw)) (* 9 ch) (+ centre (* 2 cw)) (* 10 ch)))))
        (is (not (ink-in (* ml cw) (* 9 ch) (+ (* ml cw) (* 2 cw)) (* 10 ch)))))))         ; and nothing at the far left of that row
  ;; names that do not fit are cut
  (let ((g (graph-boxplot (list '(1 2 3) '(2 3 4) '(3 4 5) '(4 5 6)) :labels '("averyveryverylongname" "b" "c" "d") :width 20 :height 6)))
    (is (graph-p g)))
  (is-equal :error (handler-case (graph-boxplot nil) (error () :error)))
  (is-equal :error (handler-case (graph-boxplot (list '(1 2) nil)) (error () :error)))
  (is (graph-p (graph-boxplot (list (vector 1 2 3 4) '(5 6 nil 7))))))                      ; vectors, and NIL in the data

(deftest graphics-detection-preferences
  (let ((*graphics-preference* :off)) (is (null (detect-graphics))))
  ;; without a terminal the probe has nothing to ask
  (let ((*graphics-preference* :on)) (is (null (detect-graphics))))
  (is (stringp (graphics-status))))

;;; ---- Sixel ---------------------------------------------------------------------------------------------------

(defun %sixel-decode (seq)
  "Decode the Sixel sequence SEQ (as %SIXEL-ENCODE writes it) into (width height palette pixels): PALETTE a vector of
(r g b) in percent, PIXELS a vector of palette indices (NIL where nothing was drawn)."
  (let* ((q (position #\q seq)) (i (+ q 1)) (n (length seq)) w h px (pal (make-array 256 :initial-element nil))
         (color 0) (x 0) (y 0))
    (flet ((num () (let ((j i)) (loop while (and (< i n) (digit-char-p (char seq i))) do (incf i))
                     (parse-integer seq :start j :end i))))
      (when (char= (char seq i) #\") (incf i) (num) (incf i) (num) (incf i) (setq w (num)) (incf i) (setq h (num))
        (setq px (make-array (* w h) :initial-element nil)))
      (loop while (< i n) do
        (let ((ch (char seq i)))
          (cond ((char= ch #\#) (incf i)
                 (setq color (num))
                 (when (and (< i n) (char= (char seq i) #\;))
                   (incf i) (num) (incf i)
                   (let ((r (num))) (incf i) (let ((g (num))) (incf i) (setf (aref pal color) (list r g (num)))))))
                ((char= ch #\$) (incf i) (setq x 0))
                ((char= ch #\-) (incf i) (setq x 0 y (+ y 6)))
                ((or (char= ch #\!) (<= 63 (char-code ch) 126))
                 (let ((count 1))
                   (when (char= ch #\!) (incf i) (setq count (num)))
                   (let ((bits (- (char-code (char seq i)) 63)))
                     (incf i)
                     (dotimes (k count)
                       (dotimes (b 6)
                         (when (and (logbitp b bits) (< (+ y b) h) (< x w)) (setf (aref px (+ (* (+ y b) w) x)) color)))
                       (incf x)))))
                (t (incf i))))))
    (list w h pal px)))

(deftest sixel-encoding
  ;; a white 5 x 8 image with a red pixel and a blue column: exact colours, every pixel where it belongs
  (let ((img (make-image 5 8 (rgb 255 255 255))))
    (image-fill-rect img 2 3 1 1 (rgb 255 0 0))
    (image-fill-rect img 4 0 1 8 (rgb 0 0 255))
    (let ((seq (%sixel-encode (image-pixels img) 5 8 5 8)))
      (is (eql 0 (search (coerce (list (code-char 27) #\P) 'string) seq)))
      (is (search "\"1;1;5;8" seq))
      (is-equal (coerce (list (code-char 27) #\\) 'string) (subseq seq (- (length seq) 2)))
      (destructuring-bind (w h pal px) (%sixel-decode seq)
        (is-equal 5 w) (is-equal 8 h)
        (is (every #'identity px))                                   ; every pixel drawn
        (flet ((at (x y) (aref pal (aref px (+ (* y 5) x)))))
          (is-equal '(100 100 100) (at 0 0))
          (is-equal '(100 0 0) (at 2 3))
          (is-equal '(0 0 100) (at 4 7))
          (is-equal '(100 100 100) (at 3 7))))))
  ;; scaled: 2 x 2 shown as 4 x 4
  (let ((img (make-image 2 2 (rgb 0 0 0))))
    (image-fill-rect img 1 1 1 1 (rgb 255 255 255))
    (destructuring-bind (w h pal px) (%sixel-decode (%sixel-encode (image-pixels img) 2 2 4 4))
      (is-equal 4 w) (is-equal 4 h)
      (is-equal '(0 0 0) (aref pal (aref px 0)))
      (is-equal '(100 100 100) (aref pal (aref px 15)))))
  ;; many colours: at most 256, each pixel close to its original
  (let ((img (make-image 64 40)))
    (dotimes (x 64) (dotimes (y 40) (image-fill-rect img x y 1 1 (rgb (* x 4) (* y 6) (mod (* (+ x y) 9) 256)))))
    (destructuring-bind (w h pal px) (%sixel-decode (%sixel-encode (image-pixels img) 64 40 64 40))
      (is-equal 64 w)
      (is (<= (count-if #'identity pal) 256))
      (is (> (count-if #'identity pal) 100))
      (is (every #'identity px))
      (let ((worst 0))
        (dotimes (x 64)
          (dotimes (y 40)
            (let ((c (aref pal (aref px (+ (* y 64) x)))) (o (image-pixel img x y)))
              (multiple-value-bind (r g b) (%rgb-parts o)
                (setq worst (max worst (abs (- (first c) (round (* r 100) 255))) (abs (- (second c) (round (* g 100) 255)))
                                 (abs (- (third c) (round (* b 100) 255)))))))))
        (is (< worst 16)))))
  (is (null (ignore-errors (%sixel-encode "abc" 4 4 4 4))))          ; pixel string too short
  (is (null (ignore-errors (%sixel-encode (image-pixels (make-image 2 2)) 2 2 0 4)))))

(deftest sixel-detection
  ;; the device attributes reply: 4 means Sixel (Termux's development builds say 4; its releases do not)
  (let ((esc (string (code-char 27))))
    (is (member 4 (%da1-attributes (%string-concat esc "[?64;1;2;4;6;9;15;18;21;22c"))))
    (is (not (member 4 (%da1-attributes (%string-concat esc "[?64;1;2;6;9;15;18;21;22c")))))
    (is-equal '(62 4) (%da1-attributes (%string-concat esc "[?62;4c"))))
  (is (null (%da1-attributes nil)))
  (is (null (%term-da1-query 50)))                                   ; no terminal here
  (let ((*terminal-sixel* nil) (*graphics-preference* :auto))
    (unless (or (getenv "NG_GRAPHICS") (%kitty-like-p "")) (is (null (%line-graphics)))))
  (unless (getenv "NG_GRAPHICS")
    (let ((*graphics-preference* :sixel)) (is-equal :sixel (%line-graphics)) (is (null (detect-graphics))))
    (let ((*graphics-preference* :off)) (is (null (%line-graphics)))))
  ;; the line Listener draws returned pictures (PRINT-OBJECT writes to a string, so it cannot)
  (let ((img (make-image 4 4)) (g (graph-function #'sin 0 10)))
    (is (eq img (%line-picture img)))
    (multiple-value-bind (i c r) (%line-picture g)
      (is (eq i (graph-image g))) (is-equal (graph-cols g) c) (is-equal (graph-rows g) r))
    (is (null (%line-picture 42)))
    (is (null (%draw-picture-value img)))                          ; no terminal here
    (is (search "-1.00" (prin1-to-string g)))))                   ; printed, a graph is still its text plot

;;; ---- palette images and the demos --------------------------------------------------------------------------

(deftest palette-images
  (let* ((w 40) (h 40) (ix (make-string (* w h))) (img (make-image w h)) (pal (make-array 256 :initial-element 0)))
    (%idx-fill ix w h 255)
    (%idx-disc ix w h 20 20 15 10 20 0)                          ; a shaded sphere in indices 10..29
    (flet ((at (x y) (char-code (char ix (+ (* y w) x)))))
      (is-equal 255 (at 0 0))                                    ; outside
      (is (<= 10 (at 20 20) 29))
      (is (> (at 14 14) (at 26 26)))                             ; lit from the upper left
      (%idx-disc ix w h 20 20 15 100 5 1)                        ; rings 100..104, centre out
      (is-equal 100 (at 20 20))
      (is-equal 104 (at 20 6)))
    (setf (aref pal 255) #x112233 (aref pal 100) #xFF0000)
    (%idx-map ix (image-pixels img) w h pal)
    (is-equal (rgb #x11 #x22 #x33) (image-pixel img 0 0))
    (is-equal (rgb 255 0 0) (image-pixel img 20 20))
    (is (null (ignore-errors (%idx-disc ix w h 20 20 5 250 10 0))))     ; past index 255
    (is (null (ignore-errors (%idx-map ix (image-pixels img) w h (make-array 3)))))))

(defun find-demo-window (wm) (find-if (lambda (w) (typep w 'demo-window)) (wm-windows wm)))

(defun %count-lit-pixels (img)
  (let ((n 0) (black (rgb 0 0 0)))
    (dotimes (y (image-height img))
      (dotimes (x (image-width img)) (unless (= black (image-pixel img x y)) (setq n (+ n 1)))))
    n))

(deftest demo-mandelbrot-and-boids
  (multiple-value-bind (wm lw) (make-test-wm 30 100)
    (let ((*graphics* nil))
      ;; the iteration itself: inside, outside and the speed-up regions agree with the definition
      (is-equal 50 (%mandel-iterate 0.0 0.0 50))             ; in the main cardioid
      (is-equal 50 (%mandel-iterate -1.0 0.0 50))            ; in the period-2 bulb
      (is-equal 50 (%mandel-iterate -0.1226 0.7449 50))      ; the period-3 bulb: outside both shortcuts, runs to the limit
      (is-equal 1 (%mandel-iterate 2.5 0.0 50))
      (is (< (%mandel-iterate 1.0 1.0 50) 5))
      ;; Mandelbrot is painted progressively, then goes on to the next view
      (type-line wm ":demo mandel")
      (let ((d (find-demo-window wm)))
        (is (typep d 'mandelbrot-demo))
        (wm-draw wm)
        (let ((first-view (mandel-view d)))
          (is (< (mandel-row d) (demo-height d)))            ; not finished after the first frame
          (dotimes (i 400) (window-animate d))               ; ... but finished well within 400
          (is (> (%count-lit-pixels (demo-image d)) 100))
          (is (/= first-view (mandel-view d))))               ; the rest period ran out and the next view began
        (wm-close-window wm d))
      ;; Boids: the flock keeps its size, stays on the torus, and the headings come into line
      (wm-raise wm lw)
      (type-line wm ":demo boids")
      (let ((d (find-demo-window wm)))
        (is (typep d 'boids-demo))
        (wm-draw wm)
        (flet ((order ()
                 (let ((sum 0) (v (boids-vel d)))
                   (dotimes (i (length v)) (setq sum (+ sum (/ (aref v i) (abs (aref v i))))))
                   (/ (abs sum) (length v)))))
          (let ((before (order)))
            (dotimes (i 300) (window-animate d))
            (is-equal 60 (length (boids-pos d)))
            (is (every (lambda (p) (and (<= 0 (realpart p) (boids-ww d)) (<= 0 (imagpart p) (boids-wh d)))) (boids-pos d)))
            (is (> (order) 0.8))
            (is (> (order) before))))
        (is (> (%count-lit-pixels (demo-image d)) 50))
        (wm-feed wm "r")                                       ; R scatters the flock again
        (is (< (let ((sum 0) (v (boids-vel d)))
                 (dotimes (i (length v)) (setq sum (+ sum (/ (aref v i) (abs (aref v i))))))
                 (/ (abs sum) (length v)))
               0.7))
        (wm-close-window wm d)))))

(deftest demos
  (multiple-value-bind (wm lw) (make-test-wm 30 100)
    (let ((*graphics* nil))
      ;; :demo alone pops up the menu; Return opens the first demo
      (type-line wm ":demo")
      (wm-draw wm)
      (is (screen-has wm "Demos"))
      (is (screen-has wm "Colour Circles"))
      (is (screen-has wm "Munching Squares"))
      (wm-feed wm (string (code-char 13)))
      (let ((d (find-demo-window wm)))
        (is (typep d 'circles-demo))
        (wm-draw wm)
        (is (screen-has wm "Space pause"))
        (is (demo-image d))
        ;; colour-map cycling: the frames differ, the shapes (indices) do not
        (let ((before (copy-seq (image-pixels (demo-image d)))) (ix (copy-seq (circles-indices d))))
          (dotimes (i 5) (wm-animate wm (+ 1000000 (* i 1000))))
          (is (string/= before (image-pixels (demo-image d))))
          (is (string= ix (circles-indices d))))
        (is (> (demo-frames d) 0))
        ;; half blocks on the screen
        (wm-draw wm)
        (is (block find (dotimes (r 30) (dotimes (c 100) (when (= 9600 (car (screen-cell (wm-screen wm) r c))) (return-from find t))))))
        ;; keys: S rings, space pauses (no more frames), + speeds up, Q closes
        (wm-feed wm "s")
        (is-equal 1 (circles-style d))
        (wm-feed wm " ")
        (is (demo-paused d))
        (is (null (window-frame-interval d)))
        (is (null (wm-animate wm)))
        (wm-feed wm " ")
        (is (window-frame-interval d))
        (wm-feed wm "+")
        (is-equal 1 (demo-speed d))
        (wm-feed wm "q")
        (is (null (find-demo-window wm)))
        (is (null (wm-animate wm))))
      ;; every demo runs a few frames by name, in half blocks and with terminal graphics
      (dolist (e *demos*)
        (dolist (g '(nil :kitty))
          (let ((*graphics* g))
            (wm-raise wm lw)
            (type-line wm (format nil ":demo ~A" (string-downcase (symbol-name (car e)))))
            (let ((d (find-demo-window wm)))
              (is (typep d (caddr e)))
              (wm-draw wm)
              (dotimes (i 3) (window-animate d))
              (wm-draw wm)
              (is (null (wm-message wm)))
              (wm-close-window wm d)))))
      (graphics-reset)
      (wm-raise wm lw)
      (type-line wm ":demo nosuch")
      (is (screen-has wm "No demo named nosuch")))))
