## Transactions

Every operation on a database must be inside `with-transaction`. Outside one, even a read is an error:

```text
Statice operations must be done inside WITH-TRANSACTION
```

A transaction is **atomic** (all of it happens or none), **isolated** (concurrent transactions behave as if they had run one after the other) and **durable** (once the form returns, the change is on disk). Let us look at each in the lab.

### Atomicity: a batch move

Technicians move batches of samples between freezers. A batch must move together: if one sample cannot be moved, none should. With a transaction this is just a loop that signals an error:

```lisp
(defmacro in-lab (&body body)
  `(with-database (db *lab*) (with-transaction () ,@body)))

(defun move-batch (barcodes freezer)
  "Move every sample in BARCODES to FREEZER; refuse the whole batch if any is exhausted or discarded."
  (in-lab
    (dolist (b barcodes)
      (let ((s (sample-with-barcode b)))
        (unless s (error "No sample ~A" b))
        (when (member (sample-status s) '(:exhausted :discarded))
          (error "~A is ~(~A~)" b (sample-status s)))
        (setf (sample-freezer s) freezer)))))

(in-lab (setf (sample-status (sample-with-barcode "S-0004")) :discarded))
(handler-case (move-batch '("S-0001" "S-0002" "S-0004") "F3/R1")
  (error (e) (format t "refused: ~A~%" e)))
(in-lab (format t "S-0001 is still in ~A~%" (sample-freezer (sample-with-barcode "S-0001"))))
(move-batch '("S-0001" "S-0002") "F3/R1")
(in-lab (format t "S-0001 now in ~A~%" (sample-freezer (sample-with-barcode "S-0001"))))
```

```text
refused: S-0004 is discarded
S-0001 is still in F2/R3
S-0001 now in F3/R1
```

By the time the error for `S-0004` was signalled, the loop had already changed the freezers of `S-0001` and `S-0002` in memory. They were not on disk and are not visible afterwards: leaving the transaction by an error undid them. Without a transaction you would write a validation pass, then a doing pass, and the two could disagree if another process intervened between them.

The rules for *how* a transaction ends are worth stating exactly:

* If the body returns, the transaction **commits**.
* If control leaves any other way (an error that unwinds, a `throw`, a `return-from`), it **aborts** and nothing the body did is kept.
* Signalling an error does not by itself abort; only *leaving* does. A `handler-case` *inside* the transaction that handles the error lets the transaction carry on:

```lisp
(in-lab
  (handler-case (make-sample :barcode "S-0001")
    (error (e) (format t "inside: ~A~%" (type-of e))))
  (setf (sample-freezer (sample-with-barcode "S-0002")) "F3/R2"))
(in-lab (format t "S-0002 in ~A~%" (sample-freezer (sample-with-barcode "S-0002"))))
```

```text
inside: FUNCTION-UNIQUENESS-VIOLATION
S-0002 in F3/R2
```

The duplicate-barcode attempt failed and was handled, and the later change committed.

A `throw` out of a transaction aborts it the same way. Here a new sample is created and then abandoned:

```lisp
(catch 'out (in-lab (make-sample :barcode "S-ghost") (throw 'out nil)))
(in-lab (format t "ghost? ~S~%" (sample-with-barcode "S-ghost")))
```

```text
ghost? NIL
```

**Nested transactions** are part of the outer one. Leaving an inner `with-transaction` abnormally aborts everything:

```lisp
(handler-case
    (in-lab (setf (sample-freezer (sample-with-barcode "S-0003")) "NESTED")
            (in-lab (setf (sample-freezer (sample-with-barcode "S-0005")) "NESTED"))
            (error "boom"))
  (error () nil))
(in-lab (format t "S-0003: ~A, S-0005: ~A~%"
                (sample-freezer (sample-with-barcode "S-0003")) (sample-freezer (sample-with-barcode "S-0005"))))
```

```text
S-0003: F2/R4, S-0005: F1/R1
```

The inner form completed normally, but it only counts as part of the outer transaction, which the later error aborted, so neither change survived. This is what lets you compose functions that each open a transaction into larger atomic operations: call them inside one outer `in-lab`.

### Durability

When `with-transaction` returns, the commit has been appended to the log and flushed. The persistence section below shows what that means for crashes.

### Restarts: why transaction bodies must be repeatable

Statice may stop a transaction in the middle and **restart** it from the beginning, most commonly after a deadlock (below). That has a rule attached: **a transaction body must not have side effects other than on the database**, and it must set its own local variables at the start rather than relying on earlier values. If the body prints, sends mail, or increments a counter outside the database, it will do so again on every restart.

To test that your code respects the rule, bind `statice:*restart-testing*` to `t` around it. Attempt *N* of each transaction is then aborted at its *N*th Statice operation (commit counts as one), so every point of failure is exercised:

```lisp
(let ((*restart-testing* t) (runs 0))
  (in-lab (incf runs) (setf (sample-freezer (sample-with-barcode "S-0003")) "F9"))
  (format t "body ran ~D times~%" runs))
(in-lab (format t "S-0003: ~A~%" (sample-freezer (sample-with-barcode "S-0003"))))
```

```text
body ran 4 times
S-0003: F9
```

The body is run until an attempt survives all of its operations (here four runs), and the final state is correct. A body that incremented an external counter, as `runs` is here, would have given a count of 4, not 1. That is exactly the bug the test is designed to expose. `(with-transaction (:automatic-retry class))` restarts only for aborts of that condition class (the default is `dbfs:restartable-transaction-abort`), and `dbfs:*transaction-retry-limit*` (100) bounds the restarts.

### Cached attributes: reading outside a transaction

Sometimes you want a value after the transaction has finished: to print a name, label a row. An attribute declared `:cached t` (as `researcher`'s `name` is) can be read outside a transaction, using the value remembered in the handle:

```lisp
(let ((ada (in-lab (researcher-named "Ada Okafor"))))
  (format t "name outside any transaction: ~S~%" (researcher-name ada))
  (handler-case (format t "~S~%" (researcher-email ada))
    (error (e) (format t "email outside: ~A~%" e))))
```

```text
name outside any transaction: "Ada Okafor"
email outside: Statice operations must be done inside WITH-TRANSACTION
```

The `name` reader returned the cached value; `email`, which is not cached, refuses. A cached reader inside a transaction reads the database and remembers the value, so the way to take a **snapshot** is to read what you need inside the transaction and use it outside.

### Isolation and locking

Statice uses **strict two-phase locking**. A transaction takes shared locks to read and exclusive locks to write entity records; iterating over or searching a type takes a shared lock on the type's extent, so that creating or deleting entities of the type waits; changing an indexed attribute locks the index; unique values are locked by key. All locks are held to commit or abort. Waiting transactions are checked for deadlock, and the *youngest* transaction in a cycle is aborted and restarted.

Here is a deadlock produced on purpose. Two technicians re-rack the same two samples in opposite orders, and to force the collision each waits, inside its transaction, until the other has taken its first lock:

```lisp
(defvar *attempts* 0)
(defvar *gate* 0)
(defvar *finished* nil)

(defun technician (name first second)
  "Re-rack FIRST then SECOND for NAME, in one transaction."
  (process-run-function name
    (lambda ()
      (in-lab
        (incf *attempts*)                                   ; counts every run of the body, restarts included
        (setf (sample-freezer (sample-with-barcode first)) name)
        (incf *gate*)
        (process-wait "peer" (lambda () (>= *gate* 2)))     ; wait until the other holds its first lock
        (setf (sample-freezer (sample-with-barcode second)) name))
      (push name *finished*))))

(technician "tech-1" "S-0001" "S-0002")
(technician "tech-2" "S-0002" "S-0001")
(process-wait "both done" (lambda () (>= (length *finished*) 2)))
(format t "finished: ~S, body ran ~D times~%" (reverse *finished*) *attempts*)
```

```text
finished: ("tech-1" "tech-2"), body ran 5 times
S-0001 tech-2, S-0002 tech-2
```

Both technicians finished and the data is consistent: one transaction ran to completion, then the other overwrote it, with no half-and-half state. The body ran five times for two transactions, because the deadlock victim was aborted and restarted, and was aborted again while the winner finished. The count varied between four and five across the runs I made, and the identity of the victim is up to Statice. That is why transaction bodies must be repeatable. (If you are experimenting, `process-run-function` starts a process, and `process-wait` blocks until a predicate is true.)

> **Gotcha.** My first version of this program did not deadlock at all: it hung. The barcode attribute at first had `:unique t` but no `:inverse-index t`. The lookup `sample-with-barcode` then apparently had to examine other entities' records, and `tech-2` blocked on a lock taken by `tech-1` on a *different* sample: I watched `tech-2` wait in its first `setf` until `tech-1` committed. With `:inverse-index t` on `barcode` the two lookups no longer interfered, and the deadlock that remained was the real one above. That matches the advice of the built-in manual: **keep transactions short, and make indexes so that queries do not have to read every entity.** Indexes are about concurrency as well as speed.

## Querying with for-each

`for-each` is Statice's query form: iterate over entities of a type, restricted and ordered by clauses, and run a body for each.

```lisp
(for-each ((var set) ... clause ...) body ...)
```

A *set* is an entity type name, or `(set-reader form)` to iterate over a set-valued attribute. The clauses are `(:where criterion)`, `(:order-by (reader var) ascending|descending ...)`, `(:count n)` and `(:database db)`. `(return x)` leaves the loop. First, some assay data to make the queries interesting:

```lisp
(in-lab
  (flet ((assay (barcode kind result day-of-june)
           (make-assay :sample (sample-with-barcode barcode) :kind kind :result result
                       :run-on (day day-of-june 6 2026))))
    (assay "S-0001" "RIN" 8.4d0 1) (assay "S-0001" "qPCR" 22.1d0 2)
    (assay "S-0002" "RIN" 6.9d0 1)
    (assay "S-0003" "RIN" 9.1d0 1) (assay "S-0003" "qPCR" 19.8d0 3)
    (assay "S-0004" "RIN" 7.7d0 1)
    (assay "S-0005" "qPCR" 27.3d0 4) (assay "S-0006" "qPCR" 33.0d0 4)
    (assay "S-0007" "qPCR" 24.5d0 4)))
```

### Where, order-by and count

```lisp
;; 1. Maize samples, richest first
(in-lab
  (for-each ((s sample) (:where (string-equal (sample-species s) "zea mays"))
                        (:order-by (sample-concentration s) descending))
    (format t "  ~A ~6A ~5,1F ng/ul~%" (sample-barcode s) (sample-tissue s) (sample-concentration s))))
```

```text
  S-0003 leaf    61.0 ng/ul
  S-0001 leaf    52.5 ng/ul
  S-0002 root    18.2 ng/ul
```

Species comparison used `string-equal`, case-insensitive, so "zea mays" found "Zea mays". A **criterion** has the form `(comparison form (reader var))` or `(comparison (reader var) form)`, and the form is evaluated *once*, before the iteration. The comparisons are `eq eql equal =`, the string and character families (`string-equal string= string< string> string-lessp ...`), `< > <= >=`, and four text searches, `string-search`, `string-search-exact`, `string-prefix` and `string-prefix-exact`, which take the pattern first. Also `(null (reader var))` and `(typep var 'type)`. Criteria combine with `(and ...)`.

```lisp
;; 2. Concentration between 10 and 50, the three lowest
(in-lab
  (for-each ((s sample) (:where (and (>= (sample-concentration s) 10) (< (sample-concentration s) 50)))
                        (:order-by (sample-concentration s) ascending) (:count 3))
    (format t "  ~A ~5,1F~%" (sample-barcode s) (sample-concentration s))))
```

```text
  S-0007  12.4
  S-0002  18.2
  S-0008  27.7
```

```lisp
;; 3. Tag :priority: a set-valued attribute needs (:any ...)
(in-lab
  (for-each ((s sample) (:where (eq :priority (:any (sample-tags s)))))
    (format t "  ~A~%" (sample-barcode s))))
```

```text
  S-0001
  S-0007
```

```lisp
;; 4. Collected after 11 May, oldest first
(defun fmt-date (ut)
  (multiple-value-bind (sec min hour d mo y) (decode-universal-time ut 0)
    (declare (ignore sec min hour))
    (format nil "~4D-~2,'0D-~2,'0D" y mo d)))

(in-lab
  (for-each ((s sample) (:where (> (sample-collected s) (day 11 5 2026))) (:order-by (sample-collected s) ascending))
    (format t "  ~A ~A~%" (sample-barcode s) (fmt-date (sample-collected s)))))
```

```text
  S-0005 2026-05-12
  S-0006 2026-05-12
  S-0007 2026-05-19
  S-0008 2026-05-19
```

`(:any (sample-tags s))` is true when the comparison holds for *some* member of the set. Comparing with a null attribute is false, nulls sort first in `:order-by`, and text is ordered ignoring case. Text searches work like this:

```lisp
(in-lab
  (for-each ((s sample) (:where (string-search "soil" (sample-species s))))
    (format t "  ~A ~A~%" (sample-barcode s) (sample-tissue s)))
  (format t "prefix: ~D~%" (count-entities* 'sample :where '((barcode string-prefix "S-000")))))
```

```text
  S-0005 topsoil
  S-0006 subsoil
  S-0007 topsoil
  S-0008 rhizosphere
prefix: 8
```

### Joins

Several variables iterate over the cartesian product of their sets, and a `:where` that relates them makes it a **join**. Which qPCR results belong to which sample?

```lisp
(in-lab
  (for-each ((a assay) (s sample) (:where (and (eq s (assay-sample a)) (string-equal (assay-kind a) "qpcr"))))
    (format t "  ~A qPCR Ct ~A~%" (sample-barcode s) (assay-result a))))
```

```text
  S-0001 qPCR Ct 22.1
  S-0003 qPCR Ct 19.8
  S-0005 qPCR Ct 27.3
  S-0006 qPCR Ct 33.0
  S-0007 qPCR Ct 24.5
```

The condition `(eq s (assay-sample a))` is the join: entities are compared by identity. A join across a reference works the same way, for example pairing each project with its samples. Because a join iterates a product, it can be expensive; the planner uses indexes to avoid enumerating all pairs, which brings us to indexes. Two restrictions to know: the `:order-by` attributes must belong to the *first* variable, and ordering by an attribute of a joined variable is an error.

### Dynamic queries

`for-each` is a macro, so its criteria are fixed at compile time. When a query is built at run time, use the function version `for-each*`, with criteria as data: `(attribute comparison value)`.

```lisp
(in-lab
  (format t "  ~D low (<10)~%" (count-entities* 'sample :where '((concentration < 10))))
  (for-each* (lambda (s) (format t "  ~A~%" (sample-barcode s))) 'sample
             :where '((tissue string-equal "leaf")) :order-by '(barcode descending)))
```

```text
  2 low (<10)
  S-0004
  S-0003
  S-0001
```

`count-entities*` counts matching entities without visiting them in Lisp code.

## Indexes and the query planner

Indexes change the speed of queries, never their results. Statice tells you what it did in `statice:*last-query-plan*`, set after each `for-each`. For each variable the plan is either a scan, `(:access ((:extent type)))`, or the indexes used. Here is what the planner does with several queries before and after we add indexes to `assay.sample` and `sample.concentration`:

```lisp
(defun plan () (format t "  plan: ~S~%" *last-query-plan*))

(in-lab
  (for-each ((s sample) (:where (> (sample-concentration s) 50))) nil) (plan)
  (for-each ((s sample) (:where (and (string-equal (sample-species s) "zea mays")
                                     (string-equal (sample-tissue s) "leaf")))) nil) (plan)
  (for-each ((s sample) (:where (eq (sample-status s) :stored))) nil) (plan))
```

```text
  plan: ((:ACCESS ((:EXTENT SAMPLE))))
  plan: ((:ACCESS ((:MULTIPLE-INDEX (SPECIES TISSUE) :PREFIX 2 :NONE))))
  plan: ((:ACCESS ((:INVERSE-INDEX STATUS :EQ))))
```

* An equality criterion on `status` uses the inverse index declared in the schema.
* The pair of criteria on species and tissue is answered by the multiple index (`:PREFIX 2` means both leading attributes were matched).
* `concentration` has no index yet, so the search scans the extent of `sample`.

Make an index at any time, even with data present:

```lisp
(in-lab (make-inverse-index 'assay-sample) (make-inverse-index 'sample-concentration))
```

The functions are `make-index`, `make-inverse-index` and `make-multiple-index` (they take the *reader function name*, or a list of them), `delete-index`, `delete-inverse-index`, `delete-multiple-index`, and the predicates `index-exists`, `inverse-index-exists`, `multiple-index-exists`. Inverse and multiple indexes take `:exact` for case-sensitive string comparison; regular indexes ignore case. Now the join and the range query:

```lisp
(in-lab
  (for-each ((s sample) (a assay) (:where (and (eq s (assay-sample a)) (string-equal (sample-species s) "soil")))) nil) (plan)
  (for-each ((s sample) (:order-by (sample-concentration s) descending) (:count 2)) nil) (plan)
  (for-each ((s sample) (:where (> (sample-concentration s) 50))) nil) (plan)
  (for-each ((s sample) (:where (> (sample-concentration s) 50d0))) nil) (plan))
```

```text
  plan: ((:ACCESS ((:MULTIPLE-INDEX (SPECIES TISSUE) :PREFIX 1 :NONE))) (:ACCESS ((:INVERSE-INDEX SAMPLE :EQ))))
  plan: ((:ACCESS ((:EXTENT SAMPLE)) :ORDER (:ORDER-INDEX CONCENTRATION :DESCENDING)))
  plan: ((:ACCESS ((:EXTENT SAMPLE))))
  plan: ((:ACCESS ((:INVERSE-INDEX CONCENTRATION :GT))))
```

Read the four plans in turn.

1. The join has two levels. The first, over `sample`, uses the multiple index on its leading attribute (species). The second, over `assay`, uses the new inverse index on `assay-sample`, an **index join**: for each sample, the assays that point to it are fetched directly, not found by scanning every assay.
2. Ordering by concentration uses the index to produce the order directly.
3. `(> (sample-concentration s) 50)` **did not use the index**, and the last query, identical except for `50d0`, did.

The third result is a trap that cost me a while. `concentration` is a `double-float`; `50` is an integer. The index is keyed by double-floats, and the planner will not use it to answer a comparison against a value of a different type. The query still returns the right answer, because **every criterion is re-checked on every candidate** (so a wrong or missing index cannot change a result), but it scans. When an indexed attribute is a float, write float literals.

> **Tip.** Several inverse indexes on the criteria of one query are used together and their candidate sets intersected: `(and (eq (sample-status s) :received) (> (sample-concentration s) 10d0))` reported `((:INVERSE-INDEX STATUS :EQ) (:INVERSE-INDEX CONCENTRATION :GT))`. Index the attributes you filter on most; the attributes you only display need none.

The cost of an index is paid on writes: changing an indexed attribute updates (and locks) the index. For a database that is mostly read, index generously; for one with a heavy write load on a few attributes, index only what the queries need.

