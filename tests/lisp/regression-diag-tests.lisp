;;;; regression-diag-tests.lisp -- weights, excluded cases and the diagnostics of LM (lisp/math/50-models.lisp).  The reference values come
;;;; from an independent numpy implementation of the weighted least squares formulas on the bicycle-lane data of Tierney's Lisp-Stat,
;;;; section 6.5.  (The book prints sigma-hat 0.6821083 and a constant's standard error 1.066688 for this fit; the true values are
;;;; 0.5821083 and 1.056688 -- the coefficients and R-squared in the book agree.)  Loaded after math-tests.lisp (uses NEAR, VNEAR).

(in-package :cl)

(defvar *bike-space* '(12.8 12.9 12.9 13.6 14.5 14.6 15.1 17.5 19.5 20.8))
(defvar *bike-sep* '(5.5 6.2 6.3 7.0 7.8 8.3 7.1 10.0 10.8 11.0))
(defvar *bike-w* '(1 2 1 2 1 2 1 2 1 2))

(defun %rd-near (expected got &optional (tol 1e-6))
  "Vectors that match element by element; NIL in EXPECTED must be NIL in GOT."
  (and (= (length expected) (length got))
       (every (lambda (a b) (if (and a b) (near b a tol) (eq a b))) (coerce expected 'list) (coerce got 'list))))

(deftest lm-diagnostics-plain
  (let ((fit (lm *bike-sep* *bike-space*)))
    (is (vnear (lm-fit-coefficients fit) '(-2.182471512 0.660341862) 1e-7))
    (is (vnear (lm-fit-std-errors fit) '(1.056688131 0.067479314) 1e-7))
    (is (near (lm-fit-sigma fit) 0.5821083343 1e-8))
    (is (near (lm-fit-r-squared fit) 0.922901 1e-5))                              ; the book's R squared
    (is-equal 10 (lm-fit-n fit)) (is-equal 10 (lm-fit-n-total fit))
    (is (%rd-near '(0.192243604 0.185336487 0.185336487 0.144511933 0.111373898 0.109035691 0.101376048 0.158138035 0.323693829 0.488953988)
                  (lm-leverages fit) 1e-7))
    (is (near (sum (lm-leverages fit)) 2.0 1e-9))                                  ; the leverages add up to the number of coefficients
    (is (%rd-near '(-1.471610023 -0.258731644 -0.068401731 0.374850519 0.742642381 1.531475298 -1.248048164 1.172976031 0.221019979 -1.328029988)
                  (lm-studentized-residuals fit) 1e-7))
    (is (%rd-near '(-1.611925624 -0.243040279 -0.064002679 0.353761066 0.719937598 1.703957305 -1.300940215 1.205795962 0.207379382 -1.406993648)
                  (lm-externally-studentized-residuals fit) 1e-7))
    (is (%rd-near '(0.2577074487 0.007614681828 0.0005322146774 0.01186795774 0.03456159833 0.1435153554 0.0878597702 0.1292241632 0.01169025921 0.8437110905)
                  (lm-cooks-distances fit) 1e-8))
    ;; the book's recipe for Cook's distances gives the same numbers
    (let* ((h (lm-leverages fit)) (sr (map 'vector (lambda (e hh) (/ e (* (lm-fit-sigma fit) (sqrt (- 1.0 hh))))) (lm-fit-residuals fit) h)))
      (is (%rd-near (map 'list (lambda (r hh) (* r r (/ hh (- 1.0 hh)) 0.5)) sr h) (lm-cooks-distances fit) 1e-10)))))

(deftest lm-weights
  (let ((fit (lm *bike-sep* *bike-space* :weights *bike-w*)))
    (is (vnear (lm-fit-coefficients fit) '(-1.781512034 0.638795721) 1e-7))
    (is (vnear (lm-fit-std-errors fit) '(1.038795302 0.065650183) 1e-7))
    (is (near (lm-fit-sigma fit) 0.7121436196 1e-8))
    (is (%rd-near '(0.132031002 0.254804424 0.127402212 0.199519558 0.076457191 0.149435707 0.068570684 0.196426143 0.197700902 0.597652178)
                  (lm-leverages fit) 1e-7))
    (is (%rd-near '(0.138426561 0.060669774 0.004167924 0.005412396 0.008991867 0.232224229 0.045520292 0.217797005 0.00473107 1.859719603)
                  (lm-cooks-distances fit) 1e-7))
    ;; integer weights are the same as repeating the cases
    (let* ((rep (lm (loop for y in *bike-sep* for w in *bike-w* append (make-list w :initial-element y))
                    (loop for x in *bike-space* for w in *bike-w* append (make-list w :initial-element x)))))
      (is (vnear (lm-fit-coefficients fit) (lm-fit-coefficients rep) 1e-9))
      (is (vnear (lm-fit-std-errors rep) '(0.7212 0.0458) 0.5)))                   ; (the standard errors differ: df differs)
    ;; a zero weight is the same as leaving the case out
    (let ((a (lm *bike-sep* *bike-space* :weights '(1 1 1 1 1 1 0 1 1 1))) (b (lm *bike-sep* *bike-space* :included '(0 1 2 3 4 5 7 8 9))))
      (is (vnear (lm-fit-coefficients a) (lm-fit-coefficients b) 1e-9)))
    (signals-error (lm *bike-sep* *bike-space* :weights '(1 2 3)))
    (signals-error (lm *bike-sep* *bike-space* :weights '(1 1 1 1 1 1 1 1 1 -1)))))

(deftest lm-included-cases
  (let* ((fit (lm *bike-sep* *bike-space* :included '(0 1 2 3 4 5 7 8 9))) (all (lm *bike-sep* *bike-space*)))
    (is (vnear (lm-fit-coefficients fit) '(-2.055015552 0.657046297) 1e-7))
    (is (near (lm-fit-sigma fit) 0.5584416788 1e-8))
    (is-equal 9 (lm-fit-n fit)) (is-equal 10 (lm-fit-n-total fit)) (is-equal 7 (lm-fit-df-residual fit))
    (is-equal 10 (length (lm-fit-residuals fit)))                                  ; the excluded case still has a residual
    (is (near (aref (lm-fit-residuals fit) 6) -0.766383539 1e-7))
    (is (%rd-near '(-1.718595061 -0.4419443 -0.241862387 0.232514079 0.627030957 1.455636685 -1.300940215 1.092496645 0.093311039 -1.541821591)
                  (lm-studentized-residuals fit) 1e-7))
    (is (%rd-near '(-2.092729585 -0.414991443 -0.224862593 0.216102333 0.597541358 1.613870909 -1.300940215 1.110555715 0.086443013 -1.756539195)
                  (lm-externally-studentized-residuals fit) 1e-7))
    (is (%rd-near '(0.38319352 0.024263021 0.007266854 0.005051446 0.027673327 0.145787093 nil 0.119955096 0.002156489 1.167537191)
                  (lm-cooks-distances fit) 1e-7))
    ;; boolean form, and LM-EXCLUDE / LM-REFIT reach the same fit
    (is (vnear (lm-fit-coefficients (lm *bike-sep* *bike-space* :included '(t t t t t t nil t t t))) (lm-fit-coefficients fit) 1e-12))
    (is (vnear (lm-fit-coefficients (lm-exclude all 6)) (lm-fit-coefficients fit) 1e-12))
    (is (vnear (lm-fit-coefficients (lm-refit all :included '(0 1 2 3 4 5 7 8 9))) (lm-fit-coefficients fit) 1e-12))
    (is (vnear (lm-fit-coefficients (lm-refit fit :included nil)) (lm-fit-coefficients all) 1e-12))      ; NIL: every case again
    (is-equal 8 (lm-fit-n (lm-exclude fit 9)))                                     ; exclusions accumulate
    (is (vnear (lm-fit-coefficients (lm-refit fit :weights nil)) (lm-fit-coefficients fit) 1e-12))      ; what is not given is kept
    (signals-error (lm *bike-sep* *bike-space* :included '(0 1 99)))
    (signals-error (lm *bike-sep* *bike-space* :included '(0 1)))                  ; fewer cases than coefficients
    (signals-error (lm *bike-sep* *bike-space* :included '(t nil t)))
    (signals-error (lm-exclude all 10))))

(deftest lm-weights-and-exclusion-together
  (let ((fit (lm *bike-sep* *bike-space* :weights *bike-w* :included '(0 1 2 3 4 5 7 8))))
    (is (vnear (lm-fit-coefficients fit) '(-3.36390974 0.756172509) 1e-7))
    (is (near (lm-fit-sigma fit) 0.5698678391 1e-8))
    (is (%rd-near '(0.152497286 0.291113116 0.145556558 0.214489918 0.084404764 0.167403036 0.085688951 0.445827154 0.498708168 1.513354023)
                  (lm-leverages fit) 1e-7))
    (is (%rd-near '(-1.834606677 -0.527225442 -0.157598356 0.205252626 0.337614811 2.147074164 -1.607147952 0.404798725 -1.626897285 -2.13589893)
                  (lm-externally-studentized-residuals fit) 1e-6))))

(deftest lm-diagnostics-frame
  (let* ((fit (lm *bike-sep* *bike-space* :included '(0 1 2 3 4 5 7 8 9))) (d (lm-diagnostics fit)))
    (is (dframe-p d))
    (is-equal 10 (df-nrow d))
    (is-equal '("case" "included" "fitted" "residual" "leverage" "studentized" "external" "cooks.d") (df-names d))
    (is-equal '(0 1 2 3 4 5 6 7 8 9) (coerce (df-col d "case") 'list))
    (is-equal nil (aref (df-col d "included") 6))
    (is (null (aref (df-col d "cooks.d") 6)))
    (is (near (aref (df-col d "cooks.d") 9) 1.167537191 1e-7))))

(deftest lm-unchanged-for-the-plain-call
  ;; the earlier interface still works: the women regression of the manual
  (let ((fit (lm '(115 117 120 123 126 129 132 135 139 142 146 150 154 159 164) '(58 59 60 61 62 63 64 65 66 67 68 69 70 71 72))))
    (is (near (aref (lm-fit-coefficients fit) 1) 3.45 1e-9))
    (is-equal 15 (lm-fit-n fit))
    (is (every (lambda (w) (= w 1.0)) (lm-fit-weights fit)))
    (is (every #'identity (lm-fit-included fit)))
    (is (near (sum (lm-fit-residuals fit)) 0.0 1e-9))))
