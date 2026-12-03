# Notebook demo

A notebook mixes commentary, code and results. Press **Shift-Return** to run a cell and move to the next; `C-c ?` lists every key. Results are saved in this file, so the notebook reads well in any text editor.

```lisp
(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
```

```output
=> FIB
```

```lisp name=fibs
(mapcar #'fib '(1 2 3 4 5 6 7 8 9 10))
```

```output
=> (1 1 2 3 5 8 13 21 34 55)
```

A later cell can use an earlier result. Give a cell a name with `C-c C-s` (the one above is named `fibs`) and `(cell-value :fibs)` is its value, wherever the cell moves and even before you have run it. The number in the header works too: `(cell-value 2)`.

```lisp
(reduce #'+ (cell-value :fibs))
```

```output
=> 143
```

## Other languages
Cells can be written in C, Pascal or Prolog too. A C cell is compiled and its `main` is run:

```c
#include <stdio.h>
int main(void) {
    for (int i = 1; i <= 3; i++) printf("%d squared is %d\n", i, i * i);
    return 0;
}
```

```output
1 squared is 1
2 squared is 4
3 squared is 9
```

Without a `main`, a C cell works like a Lisp cell: its definitions are compiled, other statements are run, and the value of a final expression is shown.

```c
int addtwo(int x) {
    return x + 2;
}
addtwo(5);
```

```output
=> 7
```

Later cells can use what earlier ones defined, and so can Lisp: `(cell-value 5)` here is 7.

```pascal
function square(x: integer): integer;
begin
  square := x * x
end;
square(12)
```

```output
=> 144
```

A Prolog cell consults its clauses and answers its `?-` queries:

```prolog
parent(tom, bob).
parent(tom, liz).
parent(bob, ann).
grandparent(X, Z) :- parent(X, Y), parent(Y, Z).
?- grandparent(tom, Who).
?- parent(tom, Child).
```

```output
?- grandparent(tom, Who).
Who = ann
?- parent(tom, Child).
Child = bob
Child = liz
```

More languages work the same way. A Forth cell is interpreted in the Forth world, which keeps its words and its stack from cell to cell:

```forth
: square dup * ;
12 square .
```

```output
144 
```

A FORTRAN cell may hold subprograms, which are compiled, and statements, which run; a final expression is printed:

```fortran
REAL FUNCTION CUBE(X)
REAL X
CUBE = X * X * X
END
CUBE(3.0)
```

```output
 27.0
```

An Oberon cell holds declarations and statements; a final expression is written out:

```oberon
PROCEDURE Fact(n: INTEGER): INTEGER;
  VAR r: INTEGER;
BEGIN
  IF n <= 1 THEN r := 1 ELSE r := n * Fact(n - 1) END;
  RETURN r
END Fact;
Fact(10)
```

```output
=> 3628800
```

An assembler cell is Lisp source made of `defasm` forms, so a later form (or cell) can call the routine:

```asm
(defasm triple (x)
    (lref x) (const 3) (mul)
    (ret))
(triple 14)
```

```output
=> TRIPLE
=> 42
```

Export this notebook with `C-c C-w`: as `html` or `pdf`, or tangle the code of one language into a source file (`lisp`, `c`, ...).
