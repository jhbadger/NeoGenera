# Fortran and Oberon

*This chapter covers the last two compiled-language toolkits. The FORTRAN Tool Kit is a fixed-format FORTRAN 77 compiler with Symbolics-style extensions (unbounded integers, detection of uninitialised variables, objects, and direct calls to Lisp). The Oberon Tool Kit is a compiler for Wirth's small, strictly typed Oberon-07, driven by the commands of the Oberon System. You will write numerical programs in each, load a spreadsheet from FORTRAN through a Lisp function, define an Oberon module in Lisp, and finish with a table that compares every language toolkit in NeoGenera and says when to choose each.*

The two toolkits are very different in spirit, and that is the reason to study them together. FORTRAN is the oldest language in the system, with a fixed card-image layout and an enormous body of numerical code behind it. Oberon is one of the youngest, a language deliberately cut down to the minimum its designer thought necessary. But they share the strategy of the Pascal and C Tool Kits: the compiler translates the source to Lisp, the system compiler compiles that, and the resulting routines live in the running world as Lisp functions.

## Part one: the FORTRAN Tool Kit

## What you get

The FORTRAN Tool Kit follows Symbolics FORTRAN on Genera, a product that dates from 1982. The compiler accepts **ANSI FORTRAN 77** (X3.9-1978), except `ENTRY`, with the Symbolics extensions:

* arbitrary-size integers and detection of uninitialised values;
* stronger type and argument checks, including checks of calls against routines compiled earlier;
* **packages** for routine names (`FTN-USER` by default);
* integer/logical coercions;
* selected Department of Defense extensions: `DO WHILE`, `ENDDO`, `INCLUDE`, `IMPLICIT NONE`, bit functions;
* binary patterns, logical and shift operators, bit substrings;
* **objects**, after `INCLUDE 'CLOS'`, in a Fortran 2003-like syntax.

Around the compiler are a run-time library (formatted, list-directed and unformatted I/O, sequential and direct-access files, internal files), `f77:execute` and the `:Execute FORTRAN` command, `f77:def-library` and `f77:def-program` for systems of files, and **FORTRAN mode** in the editor, which knows statement fields, continuation cards and the column-72 limit.

How it differs from the FORTRAN you may know:

| Elsewhere | In NeoGenera |
|---|---|
| A file holds one main program and a link step builds an executable. | A file or buffer holds any number of main programs and routines, runnable at once and kept in memory. |
| `INTEGER` overflows at 2**31. | Integers are Lisp integers and never overflow. |
| An uninitialised variable holds garbage. | Reading one is an error that names it (unless you ask for Init to Zero). |
| A call with wrong arguments is discovered when the program crashes. | A call is checked against a routine compiled earlier: count, types, function versus subroutine. |
| Names are global in one link. | Routines live in a package, `FTN-USER` by default. |

## A first program

Open a file ending in `.f`, `.for`, `.ftn`, `.f77` or `.fortran`; the mode line says **(FORTRAN)**. `TAB` in the label field moves to the statement field (column 7), `C-j` ends a line and indents the next by its nesting, and `C-M-j` opens a continuation card. The classic quadratic solver, from `examples/fortran/quadratic.f`:

```fortran
C -*- Mode: FORTRAN; Package: FTN-USER -*-
      PROGRAM QUADRATIC
      REAL A, B, C, D
      COMPLEX X1, X2
      READ (*, *) A, B, C
      D = B*B - 4.0*A*C
      IF (D .GE. 0.0) THEN
         X1 = CMPLX((-B + SQRT(D)) / (2.0*A), 0.0)
         X2 = CMPLX((-B - SQRT(D)) / (2.0*A), 0.0)
      ELSE
         X1 = CMPLX(-B / (2.0*A), SQRT(-D) / (2.0*A))
         X2 = CONJG(X1)
      END IF
      PRINT *, 'The roots are', X1, ' and', X2
      END
```

The first line is the **attribute list**, written as a comment; it gives the mode and the package. With the cursor in the program, `C-c C-c` compiles (the echo area says `quadratic compiled`), and `C-c C-x` runs it in the Listener. From Lisp:

```lisp
(f77-load-file "examples/fortran/quadratic.f")
(f77:execute 'ftn-user::quadratic :input (make-string-input-stream "1 0 -9"))
(f77:execute 'ftn-user::quadratic :input (make-string-input-stream "1 2 5"))
```

```text
 The roots are (3.0,0.0)  and (-3.0,0.0)
 The roots are (-1.0,2.0)  and (-1.0,-2.0)
```

`:input` is unit 5. There are also `:output` (unit 6), `:streams`, `:pathname-defaults`, `:init-to-zero`, `:save-environment` and `:reload`, which work as their Pascal counterparts do.

## The shape of the language

**Fixed format.** Columns 1-5 hold the statement label, column 6 a continuation mark (any character but blank or `0`), and columns 7-72 the statement. Columns 73-80 are the sequence field and are ignored, *and so is any text after them*. A `C`, `c`, `*` or `!` in column 1 starts a comment line; a `!` outside a character constant starts a trailing comment. Blanks mean nothing outside character constants and the source is case-insensitive, so `do 10 i = 1, n` is the same as `DO10I=1,N`; there are no reserved words, which is why the statement `DO10I = 1.5` assigns to a variable.

> **Gotcha.** The column-72 limit is real. A statement that runs past it is cut off, and the compiler's message says so. While writing this chapter, a line of 80 characters produced `An expression was expected at the end of the statement (text beyond column 72 is ignored)`, and a `LISPFUNCTION` declaration that was too long failed with `A FORTRAN type was expected in the LISPFUNCTION statement, not LISPOBJEC`, the last word chopped at column 72. If an error message mentions a truncated word, count columns. Continue a statement with any character in column 6 of the next line (`+` is customary).

**The 77 language.** Everything in X3.9-1978 is accepted except `ENTRY`: `PROGRAM`, `SUBROUTINE`, `FUNCTION`, `BLOCK DATA`, the type statements, `IMPLICIT`, `PARAMETER`, `DIMENSION`, `COMMON`, `EQUIVALENCE`, `DATA` (with repeat counts and implied `DO`s), statement functions, `FORMAT`, the assigned, computed and arithmetic `GO TO`, block `IF`, labelled `DO` (loops may share a terminal statement), `CALL` with alternate returns, the I/O statements including `OPEN`, `CLOSE`, `INQUIRE`, `REWIND`, `BACKSPACE` and `ENDFILE`, all the intrinsic functions, substrings and concatenation, and complex arithmetic. `(f77-intrinsic-names)` returns the list of intrinsic names that this implementation provides (99 of them in the build used for this book; it starts `ABS ACOS AIMAG AINT ALOG ALOG10 ...`).

> **Tip.** An intrinsic that is not in that list is simply an undefined routine. `LEN_TRIM`, a Fortran 90 function, is not provided, so calling it fails at run time with `The FORTRAN routine len_trim is not defined`. Use `INDEX` and substrings, or a `LISPFUNCTION`.

### Integers that do not overflow

`INTEGER` is a Lisp integer. A factorial loop and a handful of arithmetic facts:

```lisp
(f77:compile-string "      PROGRAM BIG
      INTEGER N, I, F
      DO 10 N = 5, 25, 10
         F = 1
         DO 5 I = 2, N
            F = F * I
    5    CONTINUE
         WRITE (*, 100) N, F
   10 CONTINUE
  100 FORMAT (' N =', I3, '  N! =', I30)
      PRINT *, 2**100, 2**(-1), 7/2, -7/2, MOD(-7, 3)
      END
")
(f77:execute 'ftn-user::big)
```

```text
 N =  5  N! =                           120
 N = 15  N! =                 1307674368000
 N = 25  N! =    15511210043330985984000000
 1267650600228229401496703205376 0 3 -3 -1
```

Integer division truncates toward zero (`-7/2` is `-3`), `2**(-1)` follows FORTRAN and is 0, and `MOD(-7,3)` takes the sign of the first argument. `25!` printed in a field of 30 would have overflowed a 64-bit machine long ago.

### Uninitialised variables and type checks

A variable begins *undefined*, and reading it is an error:

```text
Error: The variable n is used before it has been given a value
  (in FORTRAN routine uninit, line 3)
```

The `:init-to-zero t` option of `f77:execute` (the **Init to Zero** option of `:Execute FORTRAN`) starts all storage at zero of the right type and turns the detection off for that run; the program then prints `0`.

The compiler checks types more strictly than a classic FORTRAN compiler, and it reports every error, not just the first. A deliberately bad program:

```lisp
(f77:compile-string "      PROGRAM T1
      IMPLICIT NONE
      INTEGER I
      REAL X
      I = 'A'
      X = SQRT('A')
      Y = 3.0
      I(1) = 2
      CALL NOSUCH(I)
      END
")
```

```text
line 5, column 7: A CHARACTER value cannot be assigned to an INTEGER variable
line 6, column 7: The argument of SQRT must be a number, not CHARACTER
line 7, column 7: The name Y is not declared (the unit says IMPLICIT NONE)
line 8, column 7: I is not an array, so I(...) cannot be assigned to (statement functions must come before executable statements)
```

(The call of an unknown routine, `NOSUCH`, is not a compile error: it becomes a run-time error that names the routine.) Calls are also checked against routines compiled earlier. After compiling `SUBROUTINE S2(A, B)` with two `REAL` arguments:

```text
line 3, column 7: s2 takes 2 arguments but is called with 1
line 4, column 7: Argument 1 of s2 is INTEGER but the routine declares it REAL
```

This is a gentle but valuable improvement over classic FORTRAN, in which the mismatch would compile and then fail mysteriously, or worse, produce nonsense. Subscript errors are caught as well, with the routine and line:

```text
Error: The subscript 4 of a is outside the array bounds 1:3
  (in FORTRAN routine subs, line 4)
```

### Storage, REAL and the "static" rule

Two facts about storage matter for numerical work.

**`REAL` is a double rounded on store.** Values are Lisp values: integers, double-precision floats, Lisp complex numbers, `T`/`NIL` and strings. A `REAL` variable is a double that is rounded to single precision *when it is stored*; intermediate results inside an expression are not rounded. So `X = 0.1` prints as `0.1`, but moving it into a `DOUBLE PRECISION` variable gives `0.10000000149011612`. The documented differences from a real single-precision machine are: no rounding at each operation, and `EQUIVALENCE` between types does not reinterpret bits.

**Local variables are static.** A routine's locals behave as if every routine said `SAVE`: they are fresh for each run of `f77:execute`, unless you ask for **Save Environment**. Consequently, *routines may not call themselves*: recursion is not supported (as in FORTRAN 77). Storage is kept in two spaces, as on Genera, a number space of one-word entries and a character space of one-character entries, with `COMMON`, `EQUIVALENCE` and array sections working by offsets, so `CALL S(A(3))` passes the rest of `A`.

## Worked program 1: solving linear equations

Here is a real piece of numerical FORTRAN, a Gaussian elimination solver with column-major `DATA` statements, continuation cards, and a negative-step `DO`:

```fortran
      PROGRAM GAUSS
      PARAMETER (N = 3)
      DOUBLE PRECISION A(N,N), B(N), X(N)
      DATA A / 2.0D0, 1.0D0, 1.0D0,
     +         1.0D0, 3.0D0, 2.0D0,
     +         1.0D0, 0.0D0, 0.0D0 /
      DATA B / 4.0D0, 5.0D0, 6.0D0 /
      CALL SOLVE(A, B, X, N)
      WRITE (*, '(1X, 3F10.5)') (X(I), I = 1, N)
      END

      SUBROUTINE SOLVE(A, B, X, N)
      INTEGER N, I, J, K
      DOUBLE PRECISION A(N,N), B(N), X(N), F, S
      DO 30 K = 1, N-1
         DO 20 I = K+1, N
            F = A(I,K) / A(K,K)
            DO 10 J = K, N
               A(I,J) = A(I,J) - F*A(K,J)
   10       CONTINUE
            B(I) = B(I) - F*B(K)
   20    CONTINUE
   30 CONTINUE
      DO 50 I = N, 1, -1
         S = B(I)
         DO 40 J = I+1, N
            S = S - A(I,J)*X(J)
   40    CONTINUE
         X(I) = S / A(I,I)
   50 CONTINUE
      END
```

`DATA` fills `A` in column-major order, so the matrix is rows `(2 1 1)`, `(1 3 0)` and `(1 2 0)`. (There is no pivoting, and no singularity check; this is a teaching program.) The program and subroutine are in one source, both routines go into `FTN-USER`, and the output is:

```text
    8.00000  -1.00000 -11.00000
```

which is correct: 2(8) + (-1) + (-11) = 4, 8 + 3(-1) = 5 and 8 + 2(-1) = 6.

> **Tip.** Observe what the compiler lets you skip. There is no `EXTERNAL` declaration for `SOLVE`; both units are compiled together, and on the first call the compiler already knows its argument types.

## Worked program 2: files, formats and internal files

The following program writes five temperatures to a file, reads them back, and reports the count, mean and maximum. It uses `OPEN` with `STATUS`, `IOSTAT=` to detect end of file, and the classic `GO TO` loop.

```fortran
      PROGRAM TEMPS
      INTEGER I, N, IOS
      REAL T, SUM, TMAX
      OPEN (UNIT=10, FILE='temps.dat', STATUS='NEW')
      DO 10 I = 1, 5
         WRITE (10, '(F6.1)') 15.0 + 2.5*I
   10 CONTINUE
      CLOSE (10)
      OPEN (UNIT=11, FILE='temps.dat', STATUS='OLD')
      N = 0
      SUM = 0.0
      TMAX = -1.0E30
   20 READ (11, *, IOSTAT=IOS) T
      IF (IOS .NE. 0) GO TO 30
      N = N + 1
      SUM = SUM + T
      IF (T .GT. TMAX) TMAX = T
      GO TO 20
   30 CLOSE (11)
      WRITE (*, '(A, I2, A, F6.2, A, F6.1)') ' n=', N, ' mean=',
     +      SUM/N, ' max=', TMAX
      END
```

```lisp
(f77:execute 'ftn-user::temps :pathname-defaults "/tmp/ngwork/ch20/")
```

```text
 n= 5 mean= 22.50 max=  27.5
```

The file written is

```text
  17.5
  20.0
  22.5
  25.0
  27.5
```

The details of the I/O model are worth knowing. Units 5 and 6 are standard input and output (`*` means 5 for `READ` and 6 for `WRITE` and `PRINT`). A unit used without `OPEN` is connected to a file called `fort.N`. File names are relative to the run's **Pathname Default** (the `:pathname-defaults` option). *A file is read into memory when opened and written back when closed or when the program ends*, which is what lets `REWIND`, `BACKSPACE`, `ENDFILE` and direct access (`REC=`) work on any file. `READ` and `WRITE` take `IOSTAT=`, `ERR=` and, for `READ`, `END=`; an `IOSTAT` of -1 means end of file. Unformatted records are written as Lisp data and can be read back only by this Tool Kit.

All the edit descriptors are implemented, including `Ew.dEe`, scale factors, the radix descriptors `Z`, `O` and `B`, tabs and `/`, and **format reversion**. One important rule: *no carriage-control character is interpreted*. In classic FORTRAN the first character of each printed record was consumed as carriage control, which is why programs write `' n='` with a leading blank. Here the first character is printed, so the leading blank in `FORMAT(1X, ...)` or `' ...'` is simply a blank, which is harmless in the usual idiom and wrong only if you expected `'1'` to mean "new page".

Internal files use a `CHARACTER` variable as the unit, and substrings work as units too:

```fortran
      PROGRAM STR
      CHARACTER*20 BUF, NAME
      INTEGER N, K
      N = 42
      WRITE (BUF, '(A, I4)') 'count=', N
      PRINT *, BUF
      READ (BUF(7:10), *) K
      PRINT *, K + 1
      NAME = 'Neo' // 'Genera'
      PRINT *, NAME(1:3), '|', NAME(4:9), '|', LEN(NAME)
      K = 0
      DO WHILE (K .LT. 3)
         K = K + 1
         PRINT '(1X, A, I2)', 'iteration', K
      ENDDO
      PRINT *, INDEX(NAME, 'Gen'), (NAME .EQ. 'NeoGenera')
      END
```

```text
 count=  42          
 43
 Neo | Genera | 20
 iteration 1
 iteration 2
 iteration 3
 4 T
```

(`NAME` is `CHARACTER*20`, so `LEN` is 20 and the comparison pads the shorter operand with blanks, as FORTRAN says.) `DO WHILE` and `ENDDO` are the Department of Defense extensions that spare you a label and a `GO TO`.

## Bits and binary patterns

The extensions for bit work are particularly convenient when writing checksums or flags: constants in other radixes (`B'1010'`, `O'17'`, `Z'FF'`, also `'FF'X`), logical operators that become bitwise on integers (`5 .AND. 3` is 1), and the Department of Defense functions `IAND`, `IOR`, `IEOR`, `NOT`, `ISHFT`, `ISHFTC`, `IBITS`, `IBSET`, `IBCLR`, `BTEST` and `MVBITS`. The bundled example prints (the program sets `I = Z'F0'` and calls the functions):

```fortran
      PROGRAM BITS
      INTEGER I
      I = Z'F0'
      PRINT *, IAND(I, 255), IOR(I, 1), ISHFT(1, 70), IBITS(255, 2, 3)
      I(0:3) = 5
      PRINT *, I
      WRITE (*, '(Z8, O4, B6)') 255, 8, 5
      END
```

```text
 240 241 1180591620717411303424 7
 245
      FF  10   101
```

`ISHFT(1, 70)` is 2^70: shifts are arithmetic and unlimited since integers are unbounded. The assignment `I(0:3) = 5` is a **bit substring**, the field of bits 0 to 3 of `I`, leaving the other bits alone; 240 with its low four bits replaced by 5 is 245. The manual states plainly that the bit-substring syntax and numbering are a *reconstruction*, because the original manual named the feature without giving its spelling. Use it, but do not assume a Symbolics program using it would port unchanged.

## FORTRAN and Lisp together

### Lisp calling FORTRAN

FORTRAN passes arguments by reference, and so do the compiled routines. A routine takes *references*, `(vector . offset)` conses, for its arguments. When Lisp calls a routine, a plain Lisp value is boxed for it. To receive a result in an argument, pass a cell made by `f77:make-ref` and read it with `f77:ref-value`. A `FUNCTION` simply returns its value:

```lisp
(f77:compile-string "      SUBROUTINE ADDTO(X, Y)
      X = X + Y
      END
      INTEGER FUNCTION TWICE(K)
      INTEGER K
      TWICE = 2*K
      END
      SUBROUTINE FILL(V, N)
      INTEGER V(N)
      DO 1 I = 1, N
    1 V(I) = I*I
      END
")
(ftn-user::twice 21)                          ; => 42
(let ((x (f77:make-ref 1.5)))
  (ftn-user::addto x 2.0)
  (f77:ref-value x))                          ; => 3.5
(f77:with-fortran-number-data (squares 6)     ; FORTRAN sees INTEGER V(6)
  (ftn-user::fill squares 6)
  (loop for i below 6 collect (f77-ref-element squares i)))   ; => (1 4 9 16 25 36)
```

`f77:with-fortran-number-data` hands FORTRAN a region of its number space as an array, which is how you pass whole arrays in from Lisp; `f77:with-fortran-character-data` does the same for character arrays.

A `COMMON` block works across routines as it always did:

```fortran
      PROGRAM CM
      COMMON /STATE/ N, TOTAL
      N = 0
      TOTAL = 0.0
      CALL ADD(2.5)
      CALL ADD(4.0)
      PRINT *, N, TOTAL
      END
      SUBROUTINE ADD(X)
      COMMON /STATE/ N, TOTAL
      N = N + 1
      TOTAL = TOTAL + X
      END
```

```text
 2 6.5
```

### FORTRAN calling Lisp: `LISPFUNCTION`

The declaration statement `LISPFUNCTION` makes any Lisp function callable:

```fortran
      LISPFUNCTION name ['lisp-function'] (input-type, ...) [output-type]
```

It is a function when it has an output type, and a subroutine for `CALL` otherwise. The types are `INTEGER`, `REAL`, `DOUBLE PRECISION`, `COMPLEX`, `LOGICAL`, `CHARACTER` and `LISPOBJECT`. Scalars pass by value (an `INTEGER` as a Lisp integer, a `REAL` as a double, a `LOGICAL` as `T` or `NIL`, a `CHARACTER` as a string). A type with a size, `INTEGER(10)` or `CHARACTER(10)`, passes a Lisp vector (or string) of that length filled from the actual argument, and anything the Lisp function stores there is copied back on return. The type `LISPOBJECT` holds any Lisp object, but its values can only be assigned from another `LISPOBJECT` or passed along; they cannot be printed, compared or converted. A small demonstration:

```lisp
(defun my-shout (s) (string-upcase s))
(f77:compile-string "      PROGRAM LF
      CHARACTER*8 R
      LISPOBJECT L
      LISPFUNCTION SHOUT 'CL-USER::MY-SHOUT' (CHARACTER(8)) CHARACTER
      LISPFUNCTION LIST3 'CL:LIST' (INTEGER, INTEGER) LISPOBJECT
      LISPFUNCTION LEN 'CL:LENGTH' (LISPOBJECT) INTEGER
      R = 'quiet'
      PRINT *, SHOUT(R)
      L = LIST3(1, 2)
      PRINT *, LEN(L)
      END
")
(f77:execute 'ftn-user::lf)
```

```text
 QUIET   
 2
```

(`R` is `CHARACTER*8`, so the string passed has eight characters, `quiet` plus three blanks, and the shouted result has them too. The name `LIST3` is only a local name; it is bound to `CL:LIST` and makes a list of the two integers it gets.) Notice that `LISPOBJECT L` is only ever assigned and passed on.

Another route is **Additional Externals**: an alist of FORTRAN names and Lisp functions given to `f77:execute`, which receive references:

```lisp
(f77:execute 'ftn-user::ext
  :additional-externals
  (list (cons "SQUARE"
              (lambda (a r)
                (setf (svref (car r) (cdr r)) (* (f77:ref-value a) (f77:ref-value a)))))))
```

With a program `CALL SQUARE(3.0, R)` followed by `PRINT *, R`, this prints `9.0`. `LISPFUNCTION` is usually nicer, because it declares types and the compiler checks the call.

## Worked program 3: Spearman correlation from a spreadsheet

This is the payoff for `LISPFUNCTION`. The numerical kernel is plain FORTRAN 77; the data come from an Excel workbook by way of NeoGenera's `read-xlsx`, which has no outside dependencies; the column handling uses a handful of Lisp functions declared with `LISPFUNCTION`. It is the arrangement one would use when a laboratory has numerical code in FORTRAN and data in spreadsheets.

We need a workbook. Here is a small one, built outside NeoGenera, with a sheet named `Samples` and the columns `id`, `dose`, `response` and `age` for twelve rows. From Lisp, check what `read-xlsx` sees:

```lisp
(let ((df (read-xlsx "/tmp/ngwork/ch20/trial.xlsx")))
  (list (df-nrow df) (df-ncol df) (df-names df) (df-col df "response")))
```

```text
(12 4 ("id" "dose" "response" "age")
 #(-0.2 5.5 1.7 6.3 9.4 17.2 26.4 25.8 34.2 31.0 47.1 58.7))
```

A data frame's column is a Lisp vector. The program declares the functions it needs, reads two columns into arrays of `DOUBLE PRECISION`, ranks each (average ranks for ties), and computes the Pearson correlation of the ranks, which is Spearman's rho:

```fortran
C -*- Mode: FORTRAN; Package: FTN-USER -*-
C     Spearman rank correlation of two columns of a spreadsheet.
      PROGRAM SPEARM
      INTEGER MAXN
      PARAMETER (MAXN = 500)
      DOUBLE PRECISION X(MAXN), Y(MAXN), RX(MAXN), RY(MAXN), RHO
      INTEGER N, I
      LISPOBJECT DF, CX, CY
      CHARACTER*27 FNAME
      LISPFUNCTION READXL 'READ-XLSX' (CHARACTER(27)) LISPOBJECT
      LISPFUNCTION NROW 'DF-NROW' (LISPOBJECT) INTEGER
      LISPFUNCTION COLD 'DF-COL' (LISPOBJECT, CHARACTER(4)) LISPOBJECT
      LISPFUNCTION COLR 'DF-COL' (LISPOBJECT, CHARACTER(8)) LISPOBJECT
      LISPFUNCTION ELT 'AREF' (LISPOBJECT, INTEGER) DOUBLE PRECISION
      FNAME = '/tmp/ngwork/ch20/trial.xlsx'
      DF = READXL(FNAME)
      N = NROW(DF)
      CX = COLD(DF, 'dose')
      CY = COLR(DF, 'response')
      DO 10 I = 1, N
         X(I) = ELT(CX, I-1)
         Y(I) = ELT(CY, I-1)
   10 CONTINUE
      CALL RANKS(X, RX, N)
      CALL RANKS(Y, RY, N)
      CALL PEARSN(RX, RY, N, RHO)
      PRINT *, 'N =', N
      PRINT *, 'Spearman rho =', RHO
      END

C     Average ranks (ties share the mean of their positions).
      SUBROUTINE RANKS(V, R, N)
      INTEGER N, I, J, K
      DOUBLE PRECISION V(N), R(N), S
      DO 30 I = 1, N
         R(I) = 0.0D0
         S = 1.0D0
         K = 0
         DO 20 J = 1, N
            IF (V(J) .LT. V(I)) S = S + 1.0D0
            IF (V(J) .EQ. V(I)) K = K + 1
   20    CONTINUE
         R(I) = S + (K - 1) / 2.0D0
   30 CONTINUE
      END

      SUBROUTINE PEARSN(A, B, N, R)
      INTEGER N, I
      DOUBLE PRECISION A(N), B(N), R, MA, MB, SAB, SAA, SBB
      MA = 0.0D0
      MB = 0.0D0
      DO 40 I = 1, N
         MA = MA + A(I)
         MB = MB + B(I)
   40 CONTINUE
      MA = MA / N
      MB = MB / N
      SAB = 0.0D0
      SAA = 0.0D0
      SBB = 0.0D0
      DO 50 I = 1, N
         SAB = SAB + (A(I)-MA)*(B(I)-MB)
         SAA = SAA + (A(I)-MA)**2
         SBB = SBB + (B(I)-MB)**2
   50 CONTINUE
      R = SAB / SQRT(SAA*SBB)
      END
```

```lisp
(f77:load-file "/tmp/ngwork/ch20/spearm.f")
(f77:execute 'ftn-user::spearm)
```

```text
 N = 12
 Spearman rho = 0.9790209790209791
```

We checked this independently: ranking the same twelve pairs in Python and correlating the ranks gives `0.9790209790209791`, identical to the last digit.

Several details of this program are instructive.

* **The same Lisp function under two names.** `DF-COL` takes a column name, and a `CHARACTER(n)` input type passes a string of exactly *n* characters, so a four-letter name and an eight-letter name need two declarations (`COLD` and `COLR`). This is a general trait: a `CHARACTER` scalar goes to Lisp with its full padded length. Likewise `FNAME` is declared `CHARACTER*27` because the file name is exactly 27 characters long. A longer variable would pass trailing blanks, and the file would not be found. (Another approach is to write a one-line Lisp helper that trims.)
* **No Lisp code of your own.** Every `LISPFUNCTION` names a function that already exists: `READ-XLSX`, `DF-NROW`, `DF-COL`, `AREF`. Even `AREF`, which on a vector of integers returns an integer, converts correctly to the declared `DOUBLE PRECISION` result.
* **Dummy array arguments** `V(N)` use the adjustable-size style of FORTRAN 77, so `RANKS` and `PEARSN` work for any `N`.
* **`LISPOBJECT` variables** `DF`, `CX` and `CY` are only assigned and passed to other `LISPFUNCTION`s, exactly as the rules say. You cannot `PRINT *, DF`.

Scaling this up to a real workbook (hundreds of columns of text cells with missing values) means a data-cleaning step on the Lisp side, which is easy to do in the Listener before the numerical part runs; the FORTRAN stays the same.

## Objects in FORTRAN

`INCLUDE 'CLOS'` reads no file. It enables `TYPE`, `CLASS`, `GENERIC` and `METHOD` statements, following Fortran 2003 as far as fixed form allows. The bundled `examples/fortran/shapes.f` is the same shapes program as in the Pascal and C chapters:

```text
 wheel     CIRCLE  area   0.785
 door        RECT  area   1.800
 tile      SQUARE  area   0.090
 coin      CIRCLE  area   3.142
 a wheel meeting a door  rolls off
 a door meeting a tile  stacks up
 (not really square)
 tile      SQUARE  area   0.120
```

The statements:

| Statement | Meaning |
|---|---|
| `TYPE name` ... `END TYPE` | A type, with components that may have initial values in slashes (`REAL R /1.0/`) |
| `TYPE, EXTENDS(S1, S2) :: name` | A type extending others (more than one allowed) |
| `CLASS(type) v` | A variable holding objects of the type or an extension; `CLASS(*)` holds any object |
| `GENERIC [type] FUNCTION f(args)` ... `END` | A generic function: only declarations of its arguments and result |
| `METHOD [type] FUNCTION f(args)` ... `END` | A method, selected by the types of all its `CLASS` arguments |
| `METHOD(BEFORE)`, `METHOD(AFTER)`, `METHOD(AROUND)` | Qualified methods, as in CLOS |
| `CALL NEXTMETHOD`, `NEXTMETHOD(a, b)`, `NEXTMETHODP()` | The next method, or a test for one |
| `NEW(type)`, `x%name`, `ISA(x, type)`, `CLASSNAME(x)` | Create, access a component, test the type, name the type |

Objects are references; they compare with `.EQ.`. They cannot be written, but their components can. Types and generic functions must be compiled before the units that use them (within one source file the compiler takes them first wherever they are).

From Lisp, the type `CIRCLE` is the class `CIRCLE` in `FTN-USER`, its component `R` the slot `R`, and a generic function `AREA` is the Lisp function `AREA` that FORTRAN calls (the CLOS generic function underneath is `AREA%GENERIC`):

```lisp
(f77-load-file "examples/fortran/shapes.f")
(ftn-user::area (make-instance 'ftn-user::circle :r 2.0))     ; => 12.566370964050293
```

The result is a double, not rounded to single precision, because it is returned through a function and not stored in a `REAL` variable.

> **Note.** In the manual, "of Fortran 2003's objects: type-bound procedures, `SELECT TYPE`, structure constructors, array components and `READ` into components" are not implemented. If you need those, write generic functions instead; they are more Lisp-like anyway.

## Systems, packages and FORTRAN mode

`f77:def-library` declares a library of FORTRAN (and Lisp) files and `f77:def-program` a program made of files and libraries. Both define systems for `load-system` and `compile-system`:

```lisp
(f77:def-library numerics (:default-pathname "~/num/" :default-package "FTN-USER") "matmul" "solve")
(f77:def-program solver (:default-pathname "~/solver/" :libraries (numerics)) "main" "io")
(load-system 'solver)
(f77:execute 'ftn-user::solver)
```

We did not run this form for the book. The manual itself notes that the call-tree syntax of Genera's original forms is not recorded, so these are a reconstruction with the same effect (files load in order, after the libraries). Package names follow the rules of the other toolkits: `FTN-USER` has no superiors, so a routine called `LIST` or `CAR` does not clash with Lisp. Naming `CL-USER` as the package is allowed, but a routine whose name conflicts with a Lisp name gets a `%` suffix.

**Name your programs.** An unnamed main program is called `.MAIN.`, and unnamed programs replace one another. Always write `PROGRAM name`.

The editor's FORTRAN mode colours comments, labels, continuation marks, constants, keywords, intrinsic functions and routine names. Its keys:

| Key | Effect |
|---|---|
| `TAB` | In columns 0 through 6, pad to the statement field; elsewhere indent by IF/DO nesting |
| `C-j` | End the line and open an indented statement line |
| `C-M-j` | Open a continuation card |
| `C-M-a`, `C-M-e`, `C-M-h` | Beginning, end of the routine; mark the routine |
| `C-M-f`, `C-M-b` | Next, previous statement |
| `C-c C-a` | Show the compiled routine's name and argument types |
| `C-c C-c` | Compile the region or the routine at point |
| `C-c C-b`, `C-c C-e`, `C-c C-x` | Compile the buffer; compile and execute; execute |
| `C-c C-w`, `C-.` | Edit compiler warnings; visit the next one |
| `C-^` | Merge this line with the previous one |
| `M-.` | Edit the definition of the routine named at point |

**Electric FORTRAN mode** wraps text typed past the *wraparound column* onto a continuation card; the variables are `f77:wraparound-column` and `f77:continuation-character` (documented defaults 40 and `$`; wrapping never goes beyond column 72). `M-x` also has commands to remove sequence numbers, replace tabs, and list changed definitions. The Set Breakpoint commands exist but are only recorded: *the run time does not stop at them*.

## What is not implemented

Besides the objects listed above: `ENTRY`, `NAMELIST`, recursion, intrinsics beyond `(f77-intrinsic-names)`, character arrays as internal files and `CHARACTER*(*)` arrays. The exact routine inventory of the Genera FORTRAN libraries was not recovered, so only the standard intrinsics and the DoD bit functions are provided. The syntax of bit substrings, the Genera spelling of `def-library`/`def-program`, and the meaning of Extra Number Space and Extra Character Space are reconstructions.
