## Entities over their lifetime

### Deleting

`(delete-entity e)` removes an entity. References to it become null, and it leaves every set that contained it. The handle is then invalid:

```lisp
(in-lab
  (let ((s (sample-with-barcode "S-0008")))
    (format t "before: ~D samples in project NGS-01~%" (length (samples-in-project (project-coded "NGS-01"))))
    (delete-entity s)
    (format t "after: ~D~%" (length (samples-in-project (project-coded "NGS-01"))))
    (handler-case (sample-barcode s)
      (error (e) (format t "stale handle: ~A (~A)~%" e (type-of e))))))
```

```text
before: 4 samples in project NGS-01
after: 3
stale handle: The entity #<SAMPLE 13 deleted> has been deleted (ENTITY-HANDLE-DELETED)
```

References are cleaned up, too. Deleting the researcher "Bo Lindqvist" leaves the samples he owned alive, with a null owner:

```lisp
(in-lab
  (delete-entity (researcher-named "Bo Lindqvist"))
  (format t "S-0007 owner now: ~S~%" (multiple-value-list (sample-owner (sample-with-barcode "S-0007")))))
```

```text
S-0007 owner now: (NIL NIL)
```

> **Gotcha.** Do not delete an entity that a running `for-each` has not reached yet. Collect the entities in a list first, then delete them in a second pass.

### Inverse writers

For an entity-typed attribute there is also an inverse *writer*: `(setf (samples-owned-by ada) list)` makes exactly those samples belong to Ada, and the others that she owned become null:

```lisp
(in-lab
  (let ((ada (researcher-named "Ada Okafor")) (p (project-coded "NGS-01")))
    (setf (samples-owned-by ada) (samples-in-project p))
    (format t "Ada now owns ~D samples~%" (length (samples-owned-by ada)))))
```

```text
Ada now owns 3 samples
```

### Dynamic operations

When the entity type or attribute is known only at run time, use the dynamic forms: `attribute-value` (and `setf`), `attribute-value-null-p`, `set-attribute-value-to-null`, `inverse-attribute-value`, `make-entity`, `add-to-set*`, `delete-from-set*`, and `for-each*`. Attribute arguments may be the attribute name or its reader name:

```lisp
(in-lab
  (let ((s (sample-with-barcode "S-0001")))
    (format t "~S~%" (multiple-value-list (attribute-value s 'tissue)))
    (setf (attribute-value s 'tissue) "stem")
    (format t "inverse: ~A~%" (sample-barcode (inverse-attribute-value 'sample 'barcode "S-0001")))
    (format t "~A~%" (researcher-name (make-entity 'researcher :name "Dee Park")))))
```

```text
("leaf" T)
inverse: S-0001
Dee Park
```

This is how a generic browser or a data-import tool is written: it reads the schema, then works with names it did not know when it was compiled.

## Types of attributes

| Type | Notes |
|------|-------|
| `integer`, `(integer lo hi)`, `(mod n)`, `(signed-byte n)`, `(unsigned-byte n)` | integers, optionally bounded |
| `single-float`, `double-float`, `float`, `number`, `rational`, `real` | floats are stored at full precision |
| `string`, `(limited-string n)`, `character`, `string-char` | text |
| `boolean` | `nil` is a legitimate value: the reader's second value is `T` |
| `symbol`, `(member ...)`, `(member-sequence (...))`, `(alist-member :alist ((name . value) ...))` | symbols and enumerations |
| `(vector (unsigned-byte 8))` | byte vectors |
| `time:universal-time`, `time:time-interval` | dates |
| any entity type name, `entity-handle` | references to other entities, or to any entity |
| `t`, `all-but-entity` | any Lisp object made of numbers, characters, strings, symbols, lists, and vectors |
| `(set-of x)` | makes the attribute set-valued |

Values are type-checked on every write, as we saw with `:bogus` for `status`. `(define-statice-type name (parameters) :abbreviation-for form)` names a type that is checked against the whole expansion, which may use `and`, `or`, `not`, `satisfies` and `member`. For instance, a quality grade between 0 and 100:

```lisp
(define-statice-type grade () :abbreviation-for '(integer 0 100))
;; ... an attribute  (score grade)  now rejects 101:
;; "The value 101 is not of type GRADE, the type of attribute SCORE of READING"
```

`statice-type:define-value-type` goes further and makes a **logical** type on top of another: the stored form differs from the Lisp form. Temperatures kept as integer tenths of a degree, say:

```lisp
(statice-type:define-value-type celsius (:format :logical) (:based-on integer)
  (:encode (lambda (value spec) (declare (ignore spec)) (round (* value 10))))
  (:decode (lambda (stored spec) (declare (ignore spec)) (/ stored 10))))
```

I tried this with an attribute `(temp celsius)`, storing the single-float `36.6`. The reader returned `183/5`: the decode function divided an integer by 10, which gives an exact rational. That is correct arithmetic and probably not what you wanted for a temperature; write `(/ stored 10.0)` in the decoder if you want a float back. Physical value types (`:format :fixed` or `:variable`) are not supported.

## Examining and changing schemas

### Examination

The **template schema** is what `define-schema` and `define-entity-type` make in your Lisp world; the **real schema** is the copy inside a database, which evolves on its own. The examination functions work on both:

```lisp
(let ((sample (get-template-entity-type 'sample)))
  (format t "~A, parents ~S~%" (type-name sample) (type-parent-names sample))
  (dolist (a (type-attributes sample))
    (format t "  ~13A reader ~22A unique ~5S set ~5S inverse-index ~S~%"
            (attribute-name a) (attribute-function-name a) (attribute-unique a)
            (attribute-value-is-set a) (attribute-inverse-index-exists a))))
```

```text
SAMPLE, parents NIL
  BARCODE       reader SAMPLE-BARCODE         unique T     set NIL   inverse-index T
  SPECIES       reader SAMPLE-SPECIES         unique NIL   set NIL   inverse-index T
  TISSUE        reader SAMPLE-TISSUE          unique NIL   set NIL   inverse-index NIL
  STATUS        reader SAMPLE-STATUS          unique NIL   set NIL   inverse-index T
  CONCENTRATION reader SAMPLE-CONCENTRATION   unique NIL   set NIL   inverse-index NIL
  COLLECTED     reader SAMPLE-COLLECTED       unique NIL   set NIL   inverse-index NIL
  OWNER         reader SAMPLE-OWNER           unique NIL   set NIL   inverse-index NIL
  PROJECT       reader SAMPLE-PROJECT         unique NIL   set NIL   inverse-index NIL
  FREEZER       reader SAMPLE-FREEZER         unique NIL   set NIL   inverse-index NIL
  TAGS          reader SAMPLE-TAGS            unique NIL   set T     inverse-index NIL
```

Other examination functions include `schema-types`, `type-multiple-indexes`, `multiple-index-attribute-names`, `attribute-type`, `attribute-value-type`, `attribute-no-nulls`, `attribute-read-only`, and `get-real-schema` and `get-real-schema-name` for a database. The Listener command `:Show Database Schema` prints a real schema in readable form; `(cp:execute-command "Show Database Schema labfs:>wet>lab")` gives, for the `sample` type (trimmed):

```text
Entity type SAMPLE
  BARCODE  STRING unique no-nulls  reader SAMPLE-BARCODE  inverse SAMPLE-WITH-BARCODE  inverse-index
  SPECIES  STRING  reader SAMPLE-SPECIES  inverse SAMPLES-OF-SPECIES  inverse-index
  ...
  TAGS  set of SYMBOL  reader SAMPLE-TAGS  inverse SAMPLES-TAGGED
  multiple index (SPECIES TISSUE)
```

### Evolving a schema that holds data

Requirements change. The lab now wants the volume of each sample in microlitres, and a quick lookup by tissue. To change a schema you **edit and re-evaluate the template**, then tell the database to catch up with `update-database-schema`. Here is the new `sample` definition, with `volume-ul` added (with an initform) and an inverse reader and index added to `tissue`:

```lisp
(define-entity-type sample ()
  ((barcode string :unique t :no-nulls t :inverse sample-with-barcode :inverse-index t)
   (species string :inverse samples-of-species :inverse-index t)
   (tissue string :inverse-index t :inverse samples-of-tissue)
   (status (member :received :stored :in-use :exhausted :discarded)
           :initform :received :inverse samples-with-status :inverse-index t)
   (concentration double-float)
   (volume-ul integer :initform 100)
   (collected time:universal-time)
   (owner researcher :inverse samples-owned-by)
   (project project :inverse samples-in-project)
   (freezer string)
   (tags (set-of symbol) :inverse samples-tagged))
  (:multiple-index (species tissue)))

(update-database-schema *lab* :confirm nil)
```

```text
Plan for updating the schema of labfs:>wet>lab:
  Add attribute VOLUME-UL of entity type SAMPLE
  Add inverse index on TISSUE of entity type SAMPLE
Done.
```

Without `:confirm nil` the command prints the plan and asks `Go ahead?`; `:confirm` may also be a function that receives the step descriptions and returns true to proceed, which is how a program can show the plan in its own way. `:Update Database Schema` is the Listener form. The function returns the list of step descriptions. Check the effect on old and new data:

```lisp
(in-lab
  (let ((s (sample-with-barcode "S-0003")))
    (format t "old sample volume: ~S~%" (multiple-value-list (sample-volume-ul s))))
  (let ((n (make-sample :barcode "S-0100")))
    (format t "new sample volume (initform): ~S~%" (sample-volume-ul n)))
  (format t "leaf samples: ~D~%" (length (samples-of-tissue "leaf"))))
```

```text
old sample volume: (NIL NIL)
new sample volume (initform): 100
leaf samples: 3
```

The existing samples have a *null* volume; the `:initform` applies to entities made from now on. If the old samples should have a default, run a one-time loop that sets it. The new index was built over the existing data and `samples-of-tissue` works at once.

**Compatible** changes keep the data: adding or deleting entity types, attributes and indexes (new attributes are null or empty). **Incompatible** changes delete and re-create what changed and lose its values: changing an attribute's type, whether it is a set, unique or `:no-nulls`, or a type's parents. The plan marks such steps. To see one safely, I did it on a copy of the database:

```lisp
(copy-database *lab* "labfs:>wet>scratch")
(define-entity-type assay ()
  ((sample sample :no-nulls t :inverse assays-of-sample)
   (kind string)
   (result single-float)                       ; was double-float
   (run-on time:universal-time)))
(update-database-schema "labfs:>wet>scratch"
  :confirm (lambda (descs) (format t "plan:~%~{  ~A~%~}" descs) t))
```

```text
Plan for updating the schema of labfs:>wet>scratch:
  Delete and re-create attribute RESULT of entity type ASSAY  (INCOMPATIBLE: data is lost)
plan:
  Delete and re-create attribute RESULT of entity type ASSAY  (INCOMPATIBLE: data is lost)
Done.
```

(The scratch copy held no assays when I made it, so nothing was visibly lost; the plan is the point.) The rule is: **copy first, then read the plan.** A confirm function that returns NIL declines and changes nothing. A schema change is itself transactional. `set-database-schema-name` points a database at a template schema with another name, which is how you rename a schema.

> **Gotcha.** After you evaluate the new template but before you update the database, the Lisp world and the database disagree: the new reader functions exist, but the real schema does not have the attribute. Update the database straight away, and keep the template definition (the source file) as the single place that describes the data.

## Persistence, recovery and administration

### What is on disk

A database is two files in its directory, `name.sdb` (a **snapshot** of the whole database) and `name.slog` (a **log** of the transactions committed since that snapshot). Committing a transaction appends one form to the log and flushes it. The log is folded into a fresh snapshot every 400 commits, when a database is terminated, after a schema update, and on request with `checkpoint-database`. A snapshot is written to a temporary file and renamed, keeping the old one until the new is in place, so a crash during a checkpoint cannot lose the database.

```lisp
(in-lab (setf (sample-freezer (sample-with-barcode "S-0001")) "F7"))
(format t "host dir: ~{~A~^ ~}~%"
        (mapcar #'file-namestring (directory (format nil "~Awet/*.*" host-directory))))
```

```text
host dir: lab.sdb lab.slog
```

After one more commit the files had these sizes in bytes, and the log was one line long. (This is the first part of it; I cut the line at 160 characters.)

```text
lab.sdb(22421) lab.slog(515)
log: (:COMMIT 15 ((:REC 6 (:S "COMMON-LISP" "SAMPLE") (((:S "SAMPLE-LAB" "BARCODE") . "S-0001") ((:S "SAMPLE-LAB" "SPECIES") . "Zea mays") ((:S "SAMPLE-LAB" "TISSUE"
```

(`host-directory` stands for the directory you gave `create-statice-file-system`; the file sizes are from my run, taken after the database had been terminated and reopened so that the log held just this commit.) The commit shows up as one Lisp form: a `:COMMIT` with a sequence number and a list of operations, each the full replacement record of an entity that changed. Both files are plain text, which makes them inspectable, and the **log is the proof of durability**: one change, 515 bytes.

### Crash recovery

After a crash, opening the database loads the snapshot, replays the complete log forms and discards a torn final one, so a transaction is either entirely there or not at all. I can demonstrate that without killing the process by arranging the files as a crash would leave them. The program copies the snapshot and log as they are on disk, shuts the database down, puts the copied files back, and appends *half* of a commit record to the log: the kind of damage that a power failure in the middle of a write causes.

```lisp
(in-lab (setf (sample-freezer (sample-with-barcode "S-0001")) "F7"))
(in-lab (setf (sample-freezer (sample-with-barcode "S-0002")) "F8"))

(let ((snapshot (slurp (file-of "sdb")))
      (log (slurp (file-of "slog"))))
  (terminate-database *lab*)                       ; our stand-in for the dying process
  (spit (file-of "sdb") snapshot)
  (spit (file-of "slog")
        (concatenate 'string log
                     "(:COMMIT 999 ((:REC 8 (:S \"SAMPLE-LAB\" \"SAMPLE\") (((:S \"SAMPLE-LAB\" \"FREEZER\") . \"TO")))
```

(`slurp`, `spit` and `file-of` are small helpers that read and write whole files and build the path of `lab.sdb` or `lab.slog`.) Now "restart": just use the database.

```lisp
(in-lab
  (format t "S-0001 is in ~A, S-0002 is in ~A~%"
          (sample-freezer (sample-with-barcode "S-0001")) (sample-freezer (sample-with-barcode "S-0002")))
  (format t "samples: ~D~%" (count-entities* 'sample)))
(in-lab (setf (sample-freezer (sample-with-barcode "S-0003")) "F9"))
(format t "database keeps working: S-0003 is in ~A~%" (in-lab (sample-freezer (sample-with-barcode "S-0003"))))
(checkpoint-database *lab*)
```

```text
committed forms in the log: 15
on disk now: snapshot of the initial state + 15 complete forms + one torn form
S-0001 is in F7, S-0002 is in F8
samples: 8
database keeps working: S-0003 is in F9
after checkpoint the log holds 0 forms
```

The snapshot dated from the creation of the database, so everything since then (all 15 commits, including the two freezer changes) was recovered from the log, and the torn commit, which never completed, was ignored. The database then carried on, and a checkpoint folded the log into a new snapshot. The test suite goes further, cutting the log at every seventh byte and checking that the database always opens in a state with a whole number of commits.

> **Note.** A checkpoint is only done when the database has no active transaction, because changes are made in place with an undo list; that is also how aborts work. Another consequence of the design: a database is for one Lisp world at a time. A second NeoGenera process opening the same files is detected at the next commit (the log changed underneath) and refused, rather than risking a corrupt log. Several *processes inside one Lisp world* do share a database, as the deadlock example showed.

### Terminate, dump, load, copy

`(terminate-database path)` closes a database in this Lisp world, folding the log into a snapshot; `(open-database path)` opens it again (once; it stays open). Backup and migration use these:

* `(dump-database path file)` writes every entity to a text file **independent of the internal layout**, and returns the number of entities.
* `(load-database file path)` builds a *new* database from a dump, which rebuilds the storage compactly.
* `(copy-database from to)` copies the files; a copy has the same unique ID as the original, so the two cannot be open at once.
* `rename-database`, `delete-database`, `create-statice-directory`, `list-statice-directory` do what they say.

```lisp
(defvar *dump* "/data/backups/lab.dump")
(format t "entities dumped: ~D~%" (dump-database *lab* *dump*))
(load-database *dump* "labfs:>wet>restored")
(with-database (db "labfs:>wet>restored")
  (with-transaction ()
    (format t "restored: ~D samples, ~D assays, ~D researchers~%"
            (count-entities* 'sample) (count-entities* 'assay) (count-entities* 'researcher))
    (format t "barcode lookup works: ~A~%" (sample-barcode (sample-with-barcode "S-0003")))))
```

```text
entities dumped: 14
restored: 8 samples, 1 assays, 3 researchers
barcode lookup works: S-0003
```

(One assay existed at that point, in my run.) The dump is a text file of forms (`(:STATICE-DUMP 1 ...)` followed by one `(:REC id type attributes)` per entity), so it survives changes in Statice's storage format. The Listener commands `:Dump Database`, `:Load Database`, `:Copy Statice Database`, `:Rename Statice Database` and `:Delete Statice Database` are the interactive versions.

### Several databases

An entity handle remembers its database, but constructors, `for-each` and inverse readers use the **current** database. Open databases with `open-database` and make one current with `with-current-database`; `with-database` does both. A transaction may span two databases, atomic in each but not across both if the machine fails between the two log writes.

```lisp
(make-database "labfs:>wet>second" 'lab)
(let ((a (open-database *lab*)) (b (open-database "labfs:>wet>second")))
  (with-current-database (b)
    (with-transaction () (make-researcher :name "Eve Tran" :email "eve@example.org")))
  (with-current-database (a)
    (with-transaction () (format t "lab has ~D researchers, " (count-entities* 'researcher))))
  (with-current-database (b)
    (with-transaction () (format t "second has ~D~%" (count-entities* 'researcher)))))
```

```text
lab has 3 researchers, second has 1
```

## Statice and Joshua together

Statice remembers, Joshua reasons. The combination is natural for the sample tracker: laboratory rules ("a leaf extract below 20 ng/ul is too dilute", "RNA with a RIN below 7 is degraded", "a priority sample with a problem is urgent") are expert knowledge that changes more often than the schema, and they should be rules, not nested `if`s in the application. The records themselves are persistent entities.

The design has a clean boundary: **Statice code lives in the `SAMPLE-LAB` package, Joshua code in `JOSHUA-USER`, and only plain Lisp data crosses between them.** The two packages must not be merged (their `defpackage` clauses would fight), and plain data (strings, numbers, lists) means that neither side depends on the other's types, and that Statice handles never escape their transactions.

### The Statice side

We need a snapshot function that reads what the rules need and returns ordinary lists, and functions that store the conclusions. For the findings we add a new entity type to the live database, with the schema update of the previous section:

```lisp
(in-package :sample-lab)

(define-entity-type finding ()
  ((sample sample :no-nulls t :inverse findings-on-sample)
   (code symbol :inverse findings-coded)
   (text string)
   (raised-on time:universal-time)))
(define-schema lab (researcher project sample assay finding))
(update-database-schema *lab* :confirm nil)

(defun lab-facts ()
  "A plain-Lisp snapshot of what the rules need: a list of (barcode tissue conc status tags owner assays)."
  (in-lab
    (let ((rows nil))
      (for-each ((s sample) (:order-by (sample-barcode s) ascending))
        (push (list (sample-barcode s) (sample-tissue s) (sample-concentration s) (sample-status s)
                    (sample-tags s) (researcher-name (sample-owner s))
                    (mapcar (lambda (a) (list (assay-kind a) (assay-result a))) (assays-of-sample s)))
              rows))
      (nreverse rows))))

(defun record-finding (barcode code text)
  "Store a finding unless the same code is already recorded for the sample."
  (in-lab
    (let ((s (sample-with-barcode barcode)))
      (unless (find code (findings-on-sample s) :key #'finding-code)
        (make-finding :sample s :code code :text text :raised-on (get-universal-time))
        t))))
```

```text
Plan for updating the schema of labfs:>wet>lab:
  Add entity type FINDING
Done.
```

`record-finding` is **idempotent**: it checks whether the finding exists before making one, inside the same transaction, so running the analysis twice does not duplicate anything. Adding the entity type to a live database was a compatible change, and the existing samples were untouched.

### The Joshua side

```lisp
(in-package :joshua-user)
(joshua:enable-syntax)
(reset)

(define-predicate sample-fact (barcode what value) (ltms:ltms-predicate-model))
(define-predicate tagged (barcode tag) (ltms:ltms-predicate-model))
(define-predicate assay-result (barcode kind value) (ltms:ltms-predicate-model))
(define-predicate attention (barcode reason) (ltms:ltms-predicate-model))
(define-predicate urgent (barcode reason) (ltms:ltms-predicate-model))
(define-predicate missing-assay (barcode kind))

(define-predicate-method (say attention) (&optional (stream *standard-output*))
  (with-statement-destructured (b r) self (format stream "~A needs attention: ~(~A~)" b r)))

(defrule low-leaf-concentration (:forward :documentation "leaf extracts below 20 ng/ul are too dilute")
  if [and [sample-fact ?b tissue "leaf"] [sample-fact ?b concentration ?c] (< ?c 20)]
  then [attention ?b low-concentration])
(defrule low-soil-concentration (:forward)
  if [and [tagged ?b dna] [sample-fact ?b concentration ?c] (< ?c 5)]
  then [attention ?b low-dna-yield])
(defrule degraded-rna (:forward)
  if [and [tagged ?b rna] [assay-result ?b "RIN" ?v] (< ?v 7.0)]
  then [attention ?b degraded-rna])
(defrule escalate (:forward)
  if [and [tagged ?b priority] [attention ?b ?why]]
  then [urgent ?b ?why])
(defrule rna-needs-rin (:backward)
  if [and [tagged ?b rna] [not [known [assay-result ?b "RIN" ?any]]]]
  then [missing-assay ?b "RIN"])

(defun load-facts ()
  (dolist (row (sample-lab::lab-facts))
    (destructuring-bind (barcode tissue conc status tags owner assays) row
      (declare (ignore owner))
      (tell [sample-fact ,barcode tissue ,tissue])
      (when conc (tell [sample-fact ,barcode concentration ,conc]))
      (tell [sample-fact ,barcode status ,status])
      (dolist (tg tags) (tell [tagged ,barcode ,(intern (symbol-name tg) :joshua-user)]))
      (dolist (a assays) (tell [assay-result ,barcode ,(first a) ,(second a)])))))
```

Some points about the bridge. The predicates use the LTMS, so every conclusion records why, and can be withdrawn. The rules are plain domain statements, and the "no RIN yet" check is a **backward** rule using `[not [known ...]]`, because *absence of an assay* is exactly the open-world question "do we know?". Forward rules cannot ask that, so we keep it backward and ask it when we want the list. `load-facts` translates records into predications; note the `intern`: Statice stores tags as keywords (`:rna`) while the rules mention the symbol `rna`, and as the previous chapter warned, those are different objects. The conversion belongs at the boundary, in one place. Facts that are absent in Statice (a null concentration) are simply not told, which is the open world again: Joshua does not learn that the concentration is "nothing".

### Running it

For this run the database holds the eight samples of the first section and only these five assays (a fresh database, not the one that had the other assays of the query section):

```lisp
(in-lab
  (flet ((assay (barcode kind result day-of-june)
           (make-assay :sample (sample-with-barcode barcode) :kind kind :result result
                       :run-on (day day-of-june 6 2026))))
    (assay "S-0001" "RIN" 8.4d0 1) (assay "S-0002" "RIN" 6.9d0 1) (assay "S-0004" "RIN" 7.7d0 1)
    (assay "S-0005" "qPCR" 27.3d0 4) (assay "S-0006" "qPCR" 33.0d0 4)))
```

Now we load and ask:

```lisp
(load-facts)
(format t "~D predications~%" (length (database-objects)))
(ask [attention ?b ?why] #'say-query)
(ask [urgent ?b ?why] #'print-query)
(ask [missing-assay ?b ?k] #'print-query)
```

```text
44 predications
S-0006 needs attention: low-dna-yield
S-0002 needs attention: degraded-rna
[MISSING-ASSAY "S-0003" "RIN"]
```

Two samples need attention, none is urgent yet (neither carries the priority tag), and `S-0003`, an RNA sample, has no RIN assay at all. This is not something a `for-each` expresses naturally, and it is one backward rule here.

### New evidence, incrementally

Now a new measurement arrives for `S-0001`, a priority sample: its RIN is 6.2. We record it in Statice and tell Joshua. We do not reload anything:

```lisp
(sample-lab::in-lab
  (sample-lab::make-assay :sample (sample-lab::sample-with-barcode "S-0001") :kind "RIN" :result 6.2d0
                          :run-on (sample-lab::day 5 6 2026)))
(tell [assay-result "S-0001" "RIN" 6.2d0])
(ask [urgent ?b ?why] #'say-query)
(map-over-database-predications [urgent "S-0001" ?why] #'explain)
```

```text
[URGENT "S-0001" DEGRADED-RNA]
[URGENT "S-0001" DEGRADED-RNA] is true
 It was derived from rule ESCALATE
  [ATTENTION "S-0001" DEGRADED-RNA] is true
   It was derived from rule DEGRADED-RNA
    [ASSAY-RESULT "S-0001" "RIN" 6.2] is true
     It is a :PREMISE
    [TAGGED "S-0001" RNA] is true
     It is a :PREMISE
  [TAGGED "S-0001" PRIORITY] is true
   It is a :PREMISE
```

The new fact fired `degraded-rna`, whose conclusion fired `escalate`, which produced the urgent finding, and the explanation traces it down to the three facts that came from the database. Suppose the technician then reports that run was invalid and the assay is deleted. Retracting the premise withdraws everything that depended on it, automatically:

```lisp
(map-over-database-predications [assay-result "S-0001" "RIN" 6.2d0] #'untell)
(ask [urgent ?b ?why] #'print-query)       ; prints nothing: no urgent samples
(ask [attention ?b ?why] #'say-query)
```

```text
S-0006 needs attention: low-dna-yield
S-0002 needs attention: degraded-rna
```

The urgent conclusion and the attention on `S-0001` are gone; the other two stay, because their support was never touched. That is the truth maintenance of the previous chapter doing real work.

### Writing the findings back

Finally the conclusions go back to Statice as durable entities, with a text produced by the `say` method:

```lisp
(let ((n 0))
  (ask [attention ?b ?why]
       #'(lambda (s) (declare (ignore s))
           (when (sample-lab::record-finding ?b ?why (with-output-to-string (o) (say [attention ,?b ,?why] o)))
             (incf n))))
  (format t "~D findings recorded~%" n))
(sample-lab::findings-report)
```

```text
2 findings recorded
  S-0002 degraded-rna: S-0002 needs attention: degraded-rna
  S-0006 low-dna-yield: S-0006 needs attention: low-dna-yield
```

Running the loop again records 0, thanks to the idempotent `record-finding`. (`findings-report` is a `for-each` over `finding` ordered by code that prints each with its sample's barcode.) We now have a pipeline: durable records in, reasoning with explanations in the middle, durable findings out. The knowledge lives in about a dozen lines of rules that a domain expert can read, and the facts and the findings live in a transactional store that survives restarts.

> **Tip.** For a real application, keep the bridge thin and *pure*: Statice functions return and accept plain data and do all their work inside one transaction; Joshua code never sees a handle. If `load-facts` is slow because the database is large, load only what a rule needs, for instance with an `:where` clause that selects the samples that changed since the last run.

## What is different from Symbolics Statice, and other things to keep in mind

* There are no servers, namespace objects, DBFS services or FEP partitions. A file system is a host directory; tape backup and the dumper are replaced by `dump-database`, `load-database` and `copy-database`.
* Locking is by entity record, type extent, index and unique key rather than by disk page.
* A database is for one Lisp world at a time. Processes within the world share it.
* Physical value types, areas, type sets, attribute sets and clusters are accepted and recorded but have no effect on storage; `:index t` on a set-valued attribute is a flag; the browser window (`view-entity`) prints text.
* `make-inverse-index :unique` is refused: declare the attribute `:unique t` instead. `(:exact t)` in the Statice summary of `make-inverse-index` is read as `:exact` defaulting to NIL, as the manual's prose says.

A short list of the pitfalls from this chapter, for review:

| Pitfall | What to do |
|---------|-----------|
| `make-database ... :if-exists :create` wipes an existing database | create only when `open-database path t` returns NIL |
| any Statice call outside `with-transaction` signals an error | wrap in a transaction; use `:cached` attributes for values needed afterwards |
| side effects in a transaction body repeat on restart | confine the body to database work; test with `*restart-testing*` |
| `:unique` without an inverse index: lookups lock other records | add `:inverse-index t` to attributes you look up |
| integer constant against a double-float index: full scan | write `50d0` |
| a "no" stored as `[not ...]` survives `untell` of the positive (Joshua) | remove both polarities |
| `:initform` does not apply to entities created before the attribute | back-fill with a one-time loop |
| deleting inside the `for-each` that is visiting | collect first, delete after |

## Exercises

1. **Aliquots.** Add an entity type `aliquot` with a `parent` attribute referring to `sample`, a volume in microlitres and a freezer position, and write `(split-sample barcode n volume)` that creates `n` aliquots and reduces the parent's `volume-ul` by `n * volume`, refusing with an error (and leaving nothing changed) when the parent has too little. Test the refusal, and confirm with `*restart-testing*` that the function is safe to restart.
2. **A report with a join.** Write a function that prints, for each project, its lead's name and the number of samples it holds with a concentration above 20, ordered by project code. Use `for-each` with two variables, and inspect `*last-query-plan*` before and after adding an inverse index on `sample-project`.
3. **Evolve and back-fill.** Add a `volume-ul` attribute to `sample` with the schema update shown, then write a loop that sets it to 100 for existing samples where it is null. Verify with `count-entities*` and a `:where (null ...)` criterion that no sample is left without a volume.
4. **Crash drill.** Reproduce the torn-log experiment on your own copy of the database, but cut the log at three different places (just after a complete form, in the middle of a form, and in the middle of the first form). In each case predict how many of your changes survive, then check.
5. **A new rule, end to end.** Add a Joshua rule that raises an attention finding when a sample's status is `:stored` but its freezer is unknown (you will need to extend `lab-facts` and `load-facts` to carry the freezer). Make `record-finding` run for the new code, and show that running the whole pipeline twice produces no duplicate findings.

## Where to go next

The built-in manual for this chapter is `:doc statice-manual` (the design notes are in `docs/design/statice.md`), and `examples/19-statice.lisp` is a short runnable tour. The Joshua half of the combined system is in the previous chapter and in `:doc joshua-manual`. Statice is also the natural store for the data-analysis and bioinformatics toolkits described elsewhere in this book: keep raw records in entities, read them inside a transaction into plain vectors or data frames, and do the analysis outside it.
