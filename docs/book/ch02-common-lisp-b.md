
## Strings and characters

A string is a vector of characters, and a character is a Unicode code point, so `length`, `char`, `subseq` and `position` count characters, not bytes. Files, the terminal and the operating system exchange UTF-8, which is decoded on input and encoded on output; there are no other external formats.

```lisp
(length "héllo")                 ; => 5
(length "λx")                    ; => 2
(char "λx" 0)                    ; => #\λ
(char-code (char "λx" 0))        ; => 955
(code-char 955)                  ; => #\λ
(char-upcase #\ä)                ; => #\Ä
(let ((s (copy-seq "abc")))
  (setf (char s 0) #\λ)
  s)                             ; => "λbc"
```

Always `copy-seq` a literal string before modifying it. The usual string functions are all there:

```lisp
(string-upcase "hello")            ; => "HELLO"
(string-capitalize "hello world")  ; => "Hello World"
(string-trim " " "  hi  ")         ; => "hi"
(string= "abc" "abc")              ; => T
(string< "abc" "abd")              ; => 2    (the mismatch position, or NIL)
(string-equal "ABC" "abc")         ; => T    (ignoring case)
(search "wor" "hello world")       ; => 6
(subseq "hello world" 6)           ; => "world"
(position #\Space "hello world")   ; => 5
(substitute #\x #\s "mississippi") ; => "mixxixxippi"
(remove-duplicates "mississippi")  ; => "mspi"
(reverse "stressed")               ; => "desserts"
(sort (copy-seq "hello") #'char<)  ; => "ehllo"
(concatenate 'string "ab" "cd")    ; => "abcd"
(parse-integer " 42 ")             ; => 42, 4
(parse-integer "x" :junk-allowed t) ; => NIL, 0
(read-from-string "(1 2 foo)")     ; => (1 2 FOO), 9
```

Case conversion covers Latin, Greek, Cyrillic and other scripts one letter for one letter. A mapping that changes a string's length is not made: `(string-upcase "straße")` is `"STRAßE"`, not `"STRASSE"`, and `(string-equal "Straße" "STRASSE")` is false.

> **Gotcha** NeoGenera has no `split-string`, `string-join` or `string-search` (`(fboundp 'split-string)` is false). Other Lisps get these from libraries. You write them, usually with `position` and `subseq`, as we do in the word counter, or with `format`'s list directive: `(format nil "~{~A~^, ~}" '(1 2 3))` is `"1, 2, 3"`, which is a join.

### Building strings

Three tools build strings, and you will use all of them: `format nil`, string streams and `concatenate`:

```lisp
(format nil "~A and ~S" "str" "str")                     ; => "str and \"str\""
(princ-to-string 42)                                     ; => "42"
(prin1-to-string "q")                                    ; => "\"q\""
(with-output-to-string (s)
  (write-string "ab" s) (write-char #\c s) (format s "~D" 5))  ; => "abc5"
(with-input-from-string (s "10 20 foo")
  (list (read s) (read s) (read s)))                     ; => (10 20 FOO)
```

`with-output-to-string` is the idiom to reach for when building up a large string from many pieces: it avoids quadratic `concatenate` behaviour.

### Symbols and characters

Symbols are not strings, but you convert between them with `symbol-name`, `intern` and `string`:

```lisp
(symbol-name 'foo)        ; => "FOO"
(intern "FOO")            ; => FOO, :INTERNAL
(make-symbol "X")         ; => #:X
(read-from-string "|Hello World|")   ; => |Hello World|
(char-name #\Space)       ; => "Space"
(name-char "Newline")     ; => #\Newline
```

> **Gotcha** In this build, `(prin1-to-string '1+)` is `"|1+|"`: the printer puts bars around the name of `1+` and `1-` (they read back correctly, but you will see `|1+|` in printed code such as `(MAPCAR #'|1+| '(1 2 3))`). It is cosmetic.

## Sequences

Lists, vectors and strings are all *sequences*, and one set of functions works on all of them: `length`, `elt`, `subseq`, `reverse`, `sort`, `remove`, `remove-if`, `find`, `position`, `count`, `search`, `mismatch`, `substitute`, `reduce`, `every`, `some`, `map`, `concatenate`, `replace`, `fill`, `merge` and `coerce`. Most take `:key`, `:test`, `:start`, `:end` and `:from-end`.

```lisp
(elt '(a b c) 1)                       ; => B
(elt #(a b c) 1)                       ; => B
(elt "abc" 1)                          ; => #\b
(subseq #(1 2 3 4) 1)                  ; => #(2 3 4)
(remove-if-not #'alpha-char-p "a1b2")  ; => "ab"
(count #\l "hello")                    ; => 2
(position-if #'evenp #(1 3 4 6))       ; => 2
(find-if #'evenp #(1 3 4 6) :from-end t) ; => 6
(search '(2 3) '(1 2 3 4))             ; => 1
(mismatch "abcd" "abxy")               ; => 2
(replace (make-string 5 :initial-element #\-) "ab" :start1 1)  ; => "-ab--"
(merge 'list (list 1 3 5) (list 2 4 6) #'<)  ; => (1 2 3 4 5 6)
(every #'< '(1 2 3) '(2 3 4))          ; => T
(reduce #'+ #(1 2 3))                  ; => 6
```

`map` takes a result type, and mixes sequence kinds freely; `coerce` and `concatenate` convert:

```lisp
(map 'list #'+ '(1 2) #(10 20))        ; => (11 22)
(map 'string #'char-upcase "abc")      ; => "ABC"
(map 'vector #'1+ '(1 2))              ; => #(2 3)
(coerce '(1 2 3) 'vector)              ; => #(1 2 3)
(coerce #(1 2 3) 'list)                ; => (1 2 3)
(coerce "abc" 'list)                   ; => (#\a #\b #\c)
(coerce '(#\a #\b) 'string)            ; => "ab"
(concatenate 'list '(1) #(2) "a")      ; => (1 2 #\a)
(concatenate 'vector '(1 2) '(3))      ; => #(1 2 3)
```

> **Tip** When a function seems to be missing for strings, check whether it is a sequence function. `(remove #\space s)`, `(count #\a s)`, `(position #\, s)` and `(reverse s)` are all sequence functions that happen to work on strings.

## Hash tables

A hash table maps keys to values. `make-hash-table` takes `:test` (`eq`, `eql`, `equal` or `equalp`) and `:weakness`:

```lisp
(defvar *h* (make-hash-table :test 'equal))
(setf (gethash "apple" *h*) 3
      (gethash "fig" *h*) 5)
(incf (gethash "apple" *h* 0) 10)

(gethash "apple" *h*)            ; => 13, T
(gethash "kiwi" *h*)             ; => NIL, NIL
(gethash "kiwi" *h* :none)       ; => :NONE, NIL
(hash-table-count *h*)           ; => 2
(hash-table-test *h*)            ; => EQUAL
(sort (hash-table-keys *h*) #'string<)   ; => ("apple" "fig")
(sort (hash-table-values *h*) #'<)       ; => (5 13)
```

`gethash` returns two values: the value, and whether the key was present. The default argument in `(incf (gethash key table 0))` is what makes counting idiomatic: a missing key counts as zero. The second value is how you tell "present with value NIL" from "absent".

Iterate with `maphash`, `loop` or `with-hash-table-iterator`:

```lisp
(let (acc)
  (maphash (lambda (k v) (push (cons k v) acc)) *h*)
  (sort acc #'string< :key #'car))          ; => (("apple" . 13) ("fig" . 5))

(loop for k being the hash-keys of *h* using (hash-value v)
      collect (list k v))
```

The `:test` matters, and it is the usual cause of "my key isn't found":

```lisp
(let ((h (make-hash-table :test 'eql)))
  (setf (gethash 1 h) :one)
  (gethash 1.0 h))                          ; => NIL, NIL   (1 and 1.0 are not eql)

(let ((h (make-hash-table :test 'equal)))
  (setf (gethash '(1 2) h) 1)
  (gethash (list 1 2) h))                   ; => 1, T       (lists compare by structure)

(let ((h (make-hash-table :test 'equalp)))
  (setf (gethash "Abc" h) 1)
  (gethash "aBC" h))                        ; => 1, T       (strings ignoring case)
```

The default test is `eql`, which compares strings by identity, so a table keyed by strings needs `:test 'equal`.

Other operations: `remhash` removes an entry (and returns whether one was there), `clrhash` empties the table, `hash-table-p` tests, and `(hash-table-weakness h)` returns the `:weakness` of a table made with one.

**Weak tables.** `:weakness` is `:key`, `:value`, `:key-and-value` or `:key-or-value`; entries whose referent has been garbage collected disappear. A `:key` table is the natural cache for derived data about objects: it forgets the data when the objects themselves are gone, and a value that refers to its own key does not keep the entry alive. `(make-weak-pointer obj)` makes a reference the collector may clear and `(weak-pointer-value wp)` returns the object or `NIL` and `NIL`; `(finalize obj fn)` runs `fn` after `obj` is collected.

> **Note** `eq` tables keyed by structures or CLOS instances hash them all to one bucket, because a copying collector moves objects and there is no address to hash. Such a table is correct but slow when large. Key by a number or a symbol, or give the objects an id slot, if you need many.

> **Gotcha** There is no `copy-hash-table` (`(fboundp 'copy-hash-table)` is false). To copy one, make a new table with the same test and `maphash` the entries across.

## Arrays

`make-array` makes vectors and arrays of any rank. A vector is a one-dimensional array; a vector can have a fill pointer and be adjustable, which gives you a growable buffer:

```lisp
(make-array 3)                                   ; => #(NIL NIL NIL)
(make-array '(2 3) :initial-element 0)           ; => #2A((0 0 0) (0 0 0))
(vector 1 2 3)                                   ; => #(1 2 3)

(let ((v (make-array 3 :fill-pointer 0 :adjustable t)))
  (vector-push 1 v)
  (vector-push-extend 2 v)
  (vector-push-extend 3 v)
  (vector-push-extend 4 v)                       ; grows beyond the initial size of 3
  (list v (length v) (fill-pointer v) (array-total-size v)))
```

The last form returns the vector `#(1 2 3 4)` (its length is 4 and its fill pointer is 4; the total size has grown past 3). `vector-pop` removes from the end.

### Two dimensions and more

```lisp
(let ((a (make-array '(2 3))))
  (dotimes (i 2)
    (dotimes (j 3)
      (setf (aref a i j) (+ (* 10 i) j))))
  a)                                      ; => #2A((0 1 2) (10 11 12))

(let ((a (make-array '(2 3) :initial-contents '((1 2 3) (4 5 6)))))
  (list (array-rank a)                    ; 2
        (array-dimensions a)              ; (2 3)
        (array-total-size a)              ; 6
        (aref a 1 2)                      ; 6
        (row-major-aref a 4)              ; 5
        (array-dimension a 1)))           ; => (2 (2 3) 6 6 5 3)
```

Arrays print and read as `#2A((1 2) (3 4))`, so a two-dimensional literal needs no constructor: `(aref #2A((1 2) (3 4)) 1 0)` is `3`. Out-of-range indices are errors that say so: `(aref #(1 2 3) 5)` signals "Index 5 out of bounds for vector of length 3". `array-in-bounds-p` checks without an error.

### Specialised element types

An `:element-type` makes an array whose elements are checked on every store:

```lisp
(make-array 4 :element-type '(unsigned-byte 8))     ; => #(0 0 0 0)
(make-array 2 :element-type 'double-float)          ; => #(0.0 0.0)
(let ((a (make-array 3 :element-type '(unsigned-byte 8))))
  (setf (aref a 0) 256))
```

The last form signals `The value 256 is not of type (UNSIGNED-BYTE 8)`. Specialised arrays start with zeros, report their type with `array-element-type`, and keep it through `subseq`, `copy-seq`, `reverse` and `adjust-array`. `upgraded-array-element-type` tells you which type an `:element-type` request becomes:

```lisp
(upgraded-array-element-type '(unsigned-byte 5))   ; => (UNSIGNED-BYTE 8)
(upgraded-array-element-type 'character)           ; => CHARACTER
(upgraded-array-element-type 'float)               ; => T
```

> **Note** The benefit is checking and semantics, not memory: the storage is not packed, so each element still takes a machine word. A vector of a million `(unsigned-byte 8)` is as big as a vector of a million anything. Bit vectors print as `#*1010` and have the logical operations: `(bit-and #*1100 #*1010)` is `#*1000`, `(bit-xor #*1100 #*1010)` is `#*0110`.

### Displaced arrays: windows onto other arrays

A *displaced* array shares storage with another array, in row-major order. That makes a one-dimensional "row view" of a matrix, with no copying; writes through either side are seen by the other:

```lisp
(let* ((m (make-array '(3 3) :initial-contents '((1 2 3) (4 5 6) (7 8 9))))
       (row (make-array 3 :displaced-to m :displaced-index-offset 3)))
  (setf (aref row 0) 'x)
  (list row (aref m 1 0)))        ; => (#(X 5 6) X)
```

Row 1 of the matrix starts at row-major offset 3, so `row` is `#(4 5 6)` until we change element 0, which changes `(aref m 1 0)` as well. `array-displacement` returns the target and the offset. When you omit `:element-type` a displaced array inherits it from its target (this is more convenient than the standard, which would default to `t`).

`adjust-array` grows or shrinks an adjustable array in place, keeping the elements whose indices still exist:

```lisp
(adjust-array (make-array 2 :adjustable t :initial-element 0) 4 :initial-element 9)
                                  ; => #(0 0 9 9)
```

and `map-into` fills a vector from a function of other sequences: `(map-into a #'* a a)` squares each element of `a` in place.

## Structures

`defstruct` defines a record type, with a constructor, a predicate, accessors that are `setf` places, and a copier:

```lisp
(defstruct point x y)

(make-point :x 1 :y 2)                       ; => #S(POINT :X 1 :Y 2)
(point-x (make-point :x 1))                  ; => 1
(point-p (make-point))                       ; => T
(point-p 3)                                  ; => NIL
(let ((p (make-point :x 1 :y 2)))
  (setf (point-x p) 10)
  (copy-point p))                            ; => #S(POINT :X 10 :Y 2)
```

Options go in a list with the name. A different constructor name and a positional lambda list, and a structure that includes another (single inheritance):

```lisp
(defstruct (person (:constructor new-person (name &optional (age 0)))
                   (:copier nil))
  name age)
(defstruct (employee (:include person)) (salary 1000))

(new-person "Ann" 30)                 ; => #S(PERSON :NAME "Ann" :AGE 30)
(make-employee :name "Bob" :salary 5) ; => #S(EMPLOYEE :NAME "Bob" :AGE NIL :SALARY 5)
(person-name (make-employee :name "Bob"))   ; => "Bob"
(typep (make-employee) 'person)       ; => T
```

Note that `employee` inherits the accessors `person-name` and `person-age` (it works with an employee), and that the `:constructor new-person` option removed the default `make-person` for `person`, but `employee` gets its own `make-employee`.

Misspelled keywords are errors: `(make-point :z 1)` signals `Unknown &KEY argument: :Z`. Slots can have default forms: `(salary 1000)` above. The slot options `:type` and `:read-only` are accepted, but in this build they are documentation only: a slot declared `:type integer` happily stores `"x"`, and a `:read-only` slot can be `setf`ed. Check types yourself (`check-type`) where it matters.

> **Gotcha** `equalp` is supposed to compare structures slot by slot. In this build `(equalp (make-point :x 1) (make-point :x 1))` is `NIL`, as is `equal`. If you need structural comparison, write a predicate that compares the slots.

Every structure is also a *named structure* in the Genera sense (`named-structure-p`), so the Genera idiom of sending operations to a structure with `named-structure-invoke` works. The Inspector shows structures slot by slot, and `describe` prints them:

```text
#S(POINT :X 1 :Y 2)
  is of type point
  X: 1   Y: 2
```

When you want methods and inheritance beyond what `defstruct` gives, move to CLOS classes (chapter 3).
