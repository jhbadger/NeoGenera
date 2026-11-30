;;;; nbody: five-body Jovian planet simulation (Computer Language Benchmarks Game) -- double-float arithmetic.
;;;; Usage: nbody STEPS  (default 100000)
#+sbcl (load (merge-pathnames "common.lisp" *load-truename*))   ; NeoGenera: run-neogenera.lisp loads it
(declaim (optimize (speed 3) (safety 0) (debug 0)))
(defconstant +pi+ 3.141592653589793d0)
(defconstant +solar-mass+ (* 4d0 +pi+ +pi+))
(defconstant +dpy+ 365.24d0)
(defvar *x* (make-double-vector 5))
(defvar *y* (make-double-vector 5))
(defvar *z* (make-double-vector 5))
(defvar *vx* (make-double-vector 5))
(defvar *vy* (make-double-vector 5))
(defvar *vz* (make-double-vector 5))
(defvar *mass* (make-double-vector 5))

(defun init-bodies ()
  (let ((data '((0d0 0d0 0d0 0d0 0d0 0d0 1d0)
                (4.84143144246472090d+00 -1.16032004402742839d+00 -1.03622044471123109d-01
                 1.66007664274403694d-03 7.69901118419740425d-03 -6.90460016972063023d-05 9.54791938424326609d-04)
                (8.34336671824457987d+00 4.12479856412430479d+00 -4.03523417114321381d-01
                 -2.76742510726862411d-03 4.99852801234917238d-03 2.30417297573763929d-05 2.85885980666130812d-04)
                (1.28943695621391310d+01 -1.51111514016986312d+01 -2.23307578892655734d-01
                 2.96460137564761618d-03 2.37847173959480950d-03 -2.96589568540237556d-05 4.36624404335156298d-05)
                (1.53796971148509165d+01 -2.59193146099879641d+01 1.79258772950371181d-01
                 2.68067772490389322d-03 1.62824170038242295d-03 -9.51592254519715870d-05 5.15138902046611451d-05)))
        (px 0d0) (py 0d0) (pz 0d0))
    (declare (double-float px py pz))
    (loop for row in data for i from 0
          do (destructuring-bind (x y z vx vy vz m) row
               (setf (aref *x* i) x (aref *y* i) y (aref *z* i) z
                     (aref *vx* i) (* vx +dpy+) (aref *vy* i) (* vy +dpy+) (aref *vz* i) (* vz +dpy+)
                     (aref *mass* i) (* m +solar-mass+))
               (incf px (* (aref *vx* i) (aref *mass* i)))
               (incf py (* (aref *vy* i) (aref *mass* i)))
               (incf pz (* (aref *vz* i) (aref *mass* i)))))
    (setf (aref *vx* 0) (/ (- px) +solar-mass+) (aref *vy* 0) (/ (- py) +solar-mass+)
          (aref *vz* 0) (/ (- pz) +solar-mass+))))

(defun advance (dt)
  (declare (double-float dt))
  (let ((x *x*) (y *y*) (z *z*) (vx *vx*) (vy *vy*) (vz *vz*) (mass *mass*))
    (declare (type double-vector x y z vx vy vz mass))
    (dotimes (i 5)
      (loop for j of-type fixnum from (1+ i) below 5
            do (let* ((dx (- (aref x i) (aref x j))) (dy (- (aref y i) (aref y j))) (dz (- (aref z i) (aref z j)))
                      (d2 (+ (* dx dx) (* dy dy) (* dz dz)))
                      (mag (/ dt (* d2 (sqrt d2)))))
                 (declare (double-float dx dy dz d2 mag))
                 (decf (aref vx i) (* dx (aref mass j) mag)) (decf (aref vy i) (* dy (aref mass j) mag))
                 (decf (aref vz i) (* dz (aref mass j) mag))
                 (incf (aref vx j) (* dx (aref mass i) mag)) (incf (aref vy j) (* dy (aref mass i) mag))
                 (incf (aref vz j) (* dz (aref mass i) mag)))))
    (dotimes (i 5)
      (incf (aref x i) (* dt (aref vx i))) (incf (aref y i) (* dt (aref vy i))) (incf (aref z i) (* dt (aref vz i))))))

(defun energy ()
  (let ((x *x*) (y *y*) (z *z*) (vx *vx*) (vy *vy*) (vz *vz*) (mass *mass*) (e 0d0))
    (declare (type double-vector x y z vx vy vz mass) (double-float e))
    (dotimes (i 5)
      (incf e (* 0.5d0 (aref mass i) (+ (* (aref vx i) (aref vx i)) (* (aref vy i) (aref vy i)) (* (aref vz i) (aref vz i)))))
      (loop for j of-type fixnum from (1+ i) below 5
            do (let ((dx (- (aref x i) (aref x j))) (dy (- (aref y i) (aref y j))) (dz (- (aref z i) (aref z j))))
                 (declare (double-float dx dy dz))
                 (decf e (/ (* (aref mass i) (aref mass j)) (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))))))
    e))

(defun bench-nbody (steps)
  (declare (fixnum steps))
  (init-bodies)
  (format t "~,9F~%" (energy))
  (dotimes (s steps) (advance 0.01d0))
  (format t "~,9F~%" (energy)))
(bench-timed (lambda () (bench-nbody (bench-arg 0 100000))))
