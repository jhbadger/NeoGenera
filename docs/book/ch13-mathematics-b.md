
## Matrices and linear algebra

A matrix in NeoGenera is a `matrix` structure holding a row-major array of floats. There is no BLAS or LAPACK underneath: the loops are Lisp, which makes the library perfectly comfortable with matrices of a few hundred rows and the wrong tool for much larger ones. What you get in exchange is a complete, readable toolbox with no foreign dependencies.

### Building and inspecting matrices

`mat` builds a matrix from a list of rows (integers are converted to floats), `make-matrix` makes a rectangular one with a fill value, `identity-matrix` and `diagonal-matrix` make the obvious ones. `mref` reads an element, and `(setf mref)` writes one. Indices count from zero.

```lisp
(defparameter *a* (mat '((4 3) (3 5))))
*a*                        ; #<MATRIX 2x2 ((4.0 3.0) (3.0 5.0))>
(mref *a* 0 1)             ; 3.0
(matrix->lists *a*)        ; ((4.0 3.0) (3.0 5.0))
(identity-matrix 2)        ; #<MATRIX 2x2 ((1.0 0.0) (0.0 1.0))>
(make-matrix 2 2 1.5)      ; #<MATRIX 2x2 ((1.5 1.5) (1.5 1.5))>
```

The printed form is for the Listener; `matrix-string` lays a matrix out as a table with a chosen number of digits, which is what you want in a report:

```lisp
(format t "~A" (matrix-string (matrix-inverse *a*) 4))
```

```text
  0.4545 -0.2727
 -0.2727  0.3636
```

The element-wise and structural operations are `mat+`, `mat-`, `mat-scale`, `mat*` (the matrix product), `mat-vec` (matrix times vector), `matrix-transpose`, `matrix-row`, `matrix-col`, `submatrix`, `matrix-trace`, `matrix-norm` (Frobenius) and `matrix-equal` (equality within a tolerance). Vectors are ordinary Lisp vectors, and there are `dot`, `vnorm`, `v+`, `v-` and `vscale` for them.

```lisp
(mat* *a* *a*)             ; rows (25 27) and (27 34)
(mat-vec *a* #(1 1))       ; #(7.0 8.0)
(matrix-trace *a*)         ; 9.0
(matrix-norm *a*)          ; 7.681145747868608
(matrix-transpose (mat '((1 2 3) (4 5 6))))   ; a 3x2 matrix
```

### Solving systems, determinants and inverses

For a square system `A x = b`, call `matrix-solve`. It does an LU decomposition with partial pivoting and returns the solution as a vector:

```lisp
(matrix-solve *a* #(1 2))       ; #(-0.09090909090909088 0.45454545454545453)
(matrix-det *a*)                ; 11.0
```

That is x = -1/11 and y = 5/11, as you can check by hand: 4(-1/11) + 3(5/11) = 1. A singular matrix is an error rather than a silent NaN:

```lisp
(matrix-solve (mat '((1 2) (2 4))) #(1 2))
; Error: Matrix is singular
```

If you solve against many right-hand sides, factor once and reuse the factorisation: `lu-decompose` returns an `lu` structure (the combined L and U in one matrix, a permutation and a sign), and `lu-solve` applies it to any `b`.

```lisp
(let ((lu (lu-decompose *a*)))
  (list (lu-solve lu #(1 2)) (lu-solve lu #(0 1))))
```

```text
(#(-0.0909 0.4545) #(-0.2727 0.3636))   ; digits trimmed
```

`matrix-inverse` is available, but remember the usual advice of numerical analysts: you almost never need the inverse itself. To compute `A^-1 b`, solve; the inverse is for when you want to *look at* the inverse, or to read the covariance matrix of an estimate off its diagonal.

### Conditioning: why the answer you get is not the answer you meant

A linear solver can only be as good as the problem. The **condition number** of a matrix measures how much a small change in the data is amplified in the answer, and `condition-number` computes it from the singular values. The standard demonstration is the Hilbert matrix, with entries 1/(i+j+1), which is notoriously ill-conditioned. Build it, choose the solution to be all ones, compute the right-hand side, and see how well the solver recovers the ones:

```lisp
(defun hilbert (n)
  (let ((m (make-matrix n n)))
    (dotimes (i n m)
      (dotimes (j n)
        (setf (mref m i j) (/ 1.0 (+ i j 1)))))))

(dolist (n '(3 6 10))
  (let* ((h (hilbert n))
         (x (make-array n :initial-element 1.0))
         (b (mat-vec h x))
         (s (matrix-solve h b)))
    (format t "n=~D  cond=~,2E  max error=~,2E~%" n (condition-number h)
            (reduce #'max (map 'list (lambda (v) (abs (- v 1.0))) s)))))
```

```text
n=3  cond=5.24e+2  max error=9.99e-15
n=6  cond=1.50e+7  max error=5.26e-10
n=10  cond=1.60e+13  max error=3.18e-4
```

The error is roughly the condition number times the double-precision epsilon (1e-16). At n = 10 the condition number is 1.6e13 and we have lost thirteen of our sixteen digits. Nothing is wrong with the solver; the *question* is nearly unanswerable in double precision. When a result matters, print the condition number alongside it.

### Least squares and the QR decomposition

When a system has more equations than unknowns, `least-squares` finds the `x` that minimises the length of `A x - b`. It uses a Householder QR decomposition (`qr-decompose` returns `Q` and `R`), not the normal equations, and that is a deliberate choice. Compare the two on a fit whose columns are nearly collinear, a quadratic in `x` with `x` around 1000:

```lisp
(let* ((xs (loop for i from 0 below 8 collect (+ 1000.0 i)))
       (ys (mapcar (lambda (x) (+ 3.0 (* 2.0 (- x 1000.0)))) xs))
       (a (mat (mapcar (lambda (x) (list 1.0 x (* x x))) xs))))
  (format t "cond(A)=~,2E~%" (condition-number a))
  (format t "QR:         ~A~%" (least-squares a (coerce ys 'vector)))
  (format t "normal eq.: ~A~%"
          (matrix-solve (mat* (matrix-transpose a) a)
                        (mat-vec (matrix-transpose a) (coerce ys 'vector)))))
```

```text
cond(A)=2.21e+11
QR:         #(-1996.9999999974498 1.9999999999949216 2.527923352659522e-15)
normal eq.: #(-1997.0054866410733 2.000010935061536 -5.448458619255373e-9)
```

The data lie exactly on the line y = -1997 + 2x (since `3 + 2(x - 1000)` is `2x - 1997`), so the quadratic coefficient should be zero. The QR answer gets it to 2.5e-15; the normal equations, which square the condition number, get 5e-9 and corrupt the other two coefficients in the fifth and sixth digits. This is the reason `lm` in the Data Analysis chapter also uses QR, and why a problem from the NIST test suite that defeats the normal equations is a unit test in the repository.

An ordinary straight-line fit is small enough to show in full:

```lisp
(let ((a (mat '((1 1) (1 2) (1 3) (1 4))))
      (b #(2.1 3.9 6.2 7.8)))
  (least-squares a b))
```

```text
#(0.15000000000000124 1.9399999999999997)
```

The first column of ones carries the intercept: y is about 0.15 + 1.94 x.

### Decompositions

| Function | Returns |
|---|---|
| `(lu-decompose a)` | an `lu` structure; use with `lu-solve` |
| `(qr-decompose a)` | two values, Q (orthogonal) and R (upper triangular) |
| `(cholesky a)` | the lower-triangular L with `A = L L^T`, for symmetric positive definite A |
| `(eigen-symmetric a)` | two values: the eigenvalues (largest first) and a matrix whose columns are the eigenvectors |
| `(eigenvalues a)` | eigenvalues of a general matrix, with complex conjugate pairs; no eigenvectors |
| `(svd a)` | three values U, S (a vector of singular values) and V, with `A = U diag(S) V^T` |
| `(pseudo-inverse a)` | the Moore-Penrose inverse, from the SVD |
| `(matrix-rank a)`, `(condition-number a)` | numerical rank and the ratio of largest to smallest singular value |

The symmetric eigenproblem uses Householder reduction followed by the QL algorithm; the general one uses a Hessenberg reduction with shifted QR iteration. Here is the symmetric case on a 2 by 2 covariance matrix, the situation at the heart of principal components analysis:

```lisp
(multiple-value-bind (vals vecs) (eigen-symmetric (mat '((2.0 0.8) (0.8 1.0))))
  (format t "~A~%~A" vals (matrix-string vecs 4)))
```

```text
#(2.4433981132056606 0.5566018867943396)
  0.8746 -0.4848
  0.4848  0.8746
```

The first column, (0.8746, 0.4848), is the direction of greatest variance and 2.443 is the variance along it. The Data Analysis chapter builds `pca` on exactly this routine.

The general `eigenvalues` handles matrices whose eigenvalues are complex. A rotation by 90 degrees has none that are real:

```lisp
(eigenvalues (mat '((0 -1) (1 0))))
```

```text
(#C(0.0 -1.0) #C(0.0 1.0))
```

> **Note**: `eigenvalues` returns eigenvalues only. If you need the eigenvectors of a non-symmetric matrix you must find them yourself, for instance by solving `(A - lambda I) v = 0` with the pseudo-inverse or by the SVD of `A - lambda I`.

The SVD is the most informative single decomposition:

```lisp
(multiple-value-bind (u s v) (svd (mat '((3 0) (4 5))))
  (list s (matrix-rows u) (matrix-cols v)))
```

```text
(#(6.708203932499369 2.2360679774997894) 2 2)
```

The singular values 6.708 and 2.236 are the square roots of the eigenvalues of `A^T A`. Their ratio is the condition number, `matrix-rank` counts those above a tolerance, and `pseudo-inverse` inverts the non-zero ones. The shipped example `examples/05-linear-algebra.lisp` solves a 3 by 3 system and then checks the solution, the eigendecomposition and the SVD reconstruction in about twenty lines; it is a good template for your own sanity checks.

### Worked problem: the steady state of a Markov chain

A weather model has three states (sunny, cloudy, rainy). Each row of `P` gives the probabilities of tomorrow's weather given today's:

```lisp
(defparameter *p* (mat '((0.9 0.1 0.0)
                         (0.2 0.7 0.1)
                         (0.0 0.3 0.7))))
```

In the long run the distribution `pi` satisfies `pi P = pi` and sums to one. Transposing, that is `(P^T - I) pi = 0` plus the normalisation. The system `P^T - I` is singular (that is what having an eigenvalue 1 means), so we replace its last equation by the normalisation row of ones:

```lisp
(let ((a (mat- (matrix-transpose *p*) (identity-matrix 3))))
  (dotimes (j 3) (setf (mref a 2 j) 1.0))
  (format t "steady state: ~A~%" (matrix-solve a #(0.0 0.0 1.0)))
  (format t "eigenvalues of P: ~A~%" (eigenvalues *p*)))
```

```text
steady state: #(0.6 0.3 0.09999999999999995)
eigenvalues of P: (0.49999999999999956 0.8 1.0000000000000002)
```

In the long run it is sunny 60 percent of the time, cloudy 30 percent and rainy 10 percent. The eigenvalues tell the rest of the story: the largest is 1 (the steady state), and the next one, 0.8, is the rate at which a perturbation dies away. We can confirm by brute force by raising `P` to the 51st power:

```lisp
(let ((m *p*))
  (dotimes (i 50) (setf m (mat* m *p*)))
  (matrix-row m 0))
```

```text
#(0.6000038059938474 0.2999980970030764 0.09999809700307644)
```

0.8^50 is about 1.4e-5, which matches the error in the sixth decimal place.

## Numerical methods you build from the pieces

NeoGenera does not ship a general-purpose quadrature or ODE-integration library, and does not pretend to. What it does have are the ingredients, and the symbolic layer can supply derivatives for free. Two short examples show the style.

**Newton's method with a symbolic derivative.** To solve x^3 - 2x - 5 = 0 (a root Wallis famously found around 2.0946), differentiate the function symbolically, then iterate with `evaluate-expr`, which evaluates an expression given an association list of variable values:

```lisp
(let* ((f '(- (* x x x) (* 2 x) 5))
       (df (differentiate f 'x))
       (x 2.0))
  (format t "f' = ~A~%" (expr->string df))
  (dotimes (i 5)
    (setf x (- x (/ (evaluate-expr f `((x . ,x)))
                    (evaluate-expr df `((x . ,x))))))
    (format t "iteration ~D: x = ~A~%" (1+ i) x)))
```

```text
f' = -2 + 3*x^2
iteration 1: x = 2.1
iteration 2: x = 2.094568121104185
iteration 3: x = 2.094551481698199
iteration 4: x = 2.0945514815423265
iteration 5: x = 2.0945514815423265
```

The number of correct digits roughly doubles each step (quadratic convergence) until it hits the limit of double precision at iteration 4. The library has this built in as `find-root`, which you will meet in the symbolic section.

**Simpson's rule.** The integral of exp(-x^2) from 0 to 1 has no elementary antiderivative, so the symbolic integrator will decline it, but a dozen lines of Lisp do the job, and we can check against the error function:

```lisp
(defun simpson (f a b n)
  (let ((h (/ (- b a) n)) (s 0.0))
    (dotimes (i (1+ n))
      (let ((x (+ a (* i h))))
        (incf s (* (cond ((or (= i 0) (= i n)) 1) ((oddp i) 4) (t 2))
                   (funcall f x)))))
    (* s (/ h 3))))

(simpson (lambda (x) (exp (- (* x x)))) 0.0 1.0 100)   ; 0.7468241328941758
(* 0.5 (sqrt pi) (erf 1.0))                            ; 0.7468241328124269
```

Agreement to nine digits with a hundred intervals. This is a typical NeoGenera workflow: the symbolic layer for exact results when they exist, a few lines of numerics when they do not, and a different formula in the library (here `erf`) as an independent check.

## Optimisation: maximising functions of several variables

The optimisers follow the conventions of XLISP-STAT, the Lisp dialect for statistics by Luke Tierney. There are four functions:

| Function | Purpose |
|---|---|
| `(newtonmax f start &key scale derivstep verbose return-derivs count-limit)` | Newton's method with backtracking line search |
| `(nelmeadmax f start &key size epsilon count-limit verbose)` | the derivative-free Nelder-Mead simplex method |
| `(numgrad f x)` | numerical gradient |
| `(numhess f x)` | numerical Hessian, as a `matrix` |

Three conventions matter:

1. **They maximise.** To minimise, hand over the negative of your function.
2. The function takes **one argument**, the parameters, as a list or a vector, whichever you used for the starting point. The result has the same shape as the starting point.
3. `newtonmax` by default **prints its iterations** (`:verbose 1`). Pass `:verbose nil` for quiet operation.

The function may return just a number, or `(value gradient)` or `(value gradient hessian)` if you have analytic derivatives; missing derivatives are computed numerically. The Hessian is regularised when it is not negative definite, so Newton's method does not stall in a region where the function is not concave.

### Rosenbrock's banana

The standard torture test is Rosenbrock's function, (1 - x)^2 + 100 (y - x^2)^2, whose minimum at (1, 1) sits at the end of a long curved valley. Since we want to minimise, we maximise its negative:

```lisp
(defun neg-rosen (p)
  (let ((x (first p)) (y (second p)))
    (- (+ (expt (- 1 x) 2) (* 100 (expt (- y (* x x)) 2))))))

(newtonmax #'neg-rosen '(-1.2 1.0) :verbose nil)
(nelmeadmax #'neg-rosen '(-1.2 1.0) :verbose nil)
```

```text
(0.9999999926042085 0.9999999852071718)
(1.0 1.0)
```

Both find (1, 1) from the standard starting point (-1.2, 1). (The Nelder-Mead value `(1.0 1.0)` is rounded by the printer; the simplex converges to within its default tolerance of about 1.5e-8.) The numerical gradient and Hessian at the optimum are what you would expect:

```lisp
(numgrad #'neg-rosen '(1.0 1.0))   ; (-1.4667400627306071e-8 0.0)
(numhess #'neg-rosen '(1.0 1.0))   ; #<MATRIX 2x2 ((-802.0000029802322 400.0) (400.0 -200.0))>
```

The exact Hessian of the negative function there is ((-802, 400), (400, -200)), so the numerical one is correct to about nine digits.

If you leave `:verbose` on, `newtonmax` shows its progress, which is useful when something goes wrong:

```lisp
(defun f2 (p) (- (+ (expt (- (first p) 3) 2) (expt (+ (second p) 1) 2))))
(newtonmax #'f2 '(0.0 0.0))
```

```text
maximizing ...
Iteration 0.
Criterion value = -10.0
Iteration 1.
Criterion value = -7.471192964122353e-21

Reason for termination: gradient size is less than gradient tolerance.
(3.0000000000706595 -0.9999999999502162)
```

A quadratic is solved in one Newton step, as theory says it must be. With `:return-derivs t` the result is `(location value gradient hessian)`, which is how you get standard errors.

### Worked problem: maximum likelihood with standard errors

Maximum likelihood estimation is the main reason to want an optimiser. Draw 200 observations from a normal distribution with mean 5 and standard deviation 2, forget the truth, and recover the parameters by maximising the log likelihood. We parametrise the standard deviation as `exp(ls)` so that the optimiser cannot wander into negative values:

```lisp
(rng-seed 11)
(defvar *xs* (loop repeat 200 collect (rand-normal 5.0 2.0)))

(defun nll (p)       ; negative log likelihood, p = (mu log-sigma)
  (let ((mu (first p)) (ls (second p)))
    (- (loop for x in *xs*
             sum (- (- ls) (/ (expt (- x mu) 2) (* 2 (exp (* 2 ls)))))))))

(let ((r (newtonmax (lambda (p) (- (nll p))) '(1.0 0.0) :verbose nil)))
  (format t "mle (mu, log sigma): ~A~%" r)
  (format t "sigma: ~A~%" (exp (second r)))
  (format t "sample mean: ~A~%" (mean *xs*))
  (format t "sample sd with divisor n: ~A~%" (sqrt (* (/ 199.0 200) (variance *xs*)))))
```

```text
mle (mu, log sigma): (5.37558601618178 0.6679959622828795)
sigma: 1.9503248769889168
sample mean: 5.375586292945884
sample sd with divisor n: 1.9503250726254144
```

The optimiser reproduces the closed-form answer (sample mean, and standard deviation with divisor n) to about seven digits. The sample mean, 5.38, is within sampling error of the true 5.0 for 200 points with sigma 2 (the standard error is 0.14). The maximum likelihood estimate of sigma is *biased* low by the factor sqrt((n-1)/n), which is why the divisor-n standard deviation is the one that matches.

To get standard errors, ask for the Hessian at the maximum and invert its negative; the square roots of the diagonal are the standard errors:

```lisp
(destructuring-bind (loc val grad hess)
    (newtonmax (lambda (p) (- (nll p))) '(1.0 0.0) :verbose nil :return-derivs t)
  (declare (ignore val grad))
  (let ((cov (matrix-inverse (mat-scale hess -1.0))))
    (format t "location ~A~%std errors ~A ~A~%" loc
            (sqrt (mref cov 0 0)) (sqrt (mref cov 1 1)))))
```

```text
location (5.37558601618178 0.6679959622828795)
std errors 0.13790879495431235 0.049999994516374616
```

The standard error of mu is 0.138, matching the theoretical sigma/sqrt(n) = 0.141, and that of log sigma is 0.0500, matching 1/sqrt(2n) = 0.05. The same recipe on the manual's gamma-likelihood example, with parameters (mu beta), gives standard errors 11.9976 and 0.402648.

> **Tip**: when a parameter must be positive or lie in an interval, optimise a transformed version (a log, or a logit) rather than constraining the search. Newton's method with backtracking has no concept of bounds.

When the function is not smooth (absolute values, maxima, simulation-based likelihoods), `nelmeadmax` is the one to reach for. It needs only function values; `:size` sets the size of the initial simplex, which should be of the scale of the parameters.
