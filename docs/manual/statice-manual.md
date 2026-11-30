# Statice

Statice is the object-oriented database of Symbolics Genera.  NeoGenera has a version of it that follows the *Statice* manual:
you describe your data as **entity types** with typed **attributes**, group them into a **schema**, make a **database**, and
read and write entities with ordinary Lisp functions inside **transactions**.  The entities live on disk, survive the end of
the Lisp session or a crash, and several Lisp processes can use them at the same time without getting in each other's way.

This chapter describes the NeoGenera implementation.  Where it differs from Symbolics Statice, the section "What is different"
at the end says how.  The design is described in `docs/design/statice.md`, and a runnable tour is `examples/19-statice.lisp`.

## A first example: the bank

    (in-package :statice-user)

    (create-statice-file-system "beet" :directory "/tmp/beet/")

    (define-schema bank (account))
    (define-entity-type account ()
      ((name string :inverse account-named :unique t)
       (balance integer)))

    (defvar *bank-pathname* #p"beet:>finance>bank")
    (make-database *bank-pathname* 'bank)

    (defun make-new-account (name balance)
      (with-database (db *bank-pathname*)
        (with-transaction () (make-account :name name :balance balance))))

    (defun transfer (from to amount)
      (with-database (db *bank-pathname*)
        (with-transaction ()
          (decf (account-balance (account-named from)) amount)
          (incf (account-balance (account-named to)) amount)
          (when (minusp (account-balance (account-named from)))
            (error "Insufficient funds in ~A's account" from)))))

    (defun bank-total ()
      (with-database (db *bank-pathname*)
        (with-transaction ()
          (let ((sum 0)) (for-each ((a account)) (incf sum (account-balance a))) sum))))

`define-entity-type` defines a flavor called `account`, a reader and writer for each attribute (`account-name`,
`account-balance`; `setf` works on the readers), an inverse reader (`account-named`: from a name to the account) and a
constructor `make-account`.  `with-database` opens the database and makes it the *current database*; `with-transaction`
delimits a transaction.  If the body returns, the transaction commits and its effects are on disk; if it is left any other way
(an error that reaches the debugger and is aborted, a `throw`, a `return`) nothing it did happened.  That is why the refused
transfer above leaves the total unchanged.

Write Statice programs in a package that uses `STATICE`.  `STATICE-USER` (nickname `S-U`) is such a package for experiments;
for an application use `(statice:make-statice-package "MY-APP")`, or `(statice:use-statice package)` on a package you made
yourself.  Both shadow the handful of STATICE names that COMMON-LISP also has (`type-name`, `schema-name`, `dump-database`,
`load-database`, ...) so that no name conflict is signalled.

## File systems and pathnames

A database is stored in a **Statice file system**: a name that stands for a host directory.  Database pathnames look like
`beet:>finance>bank` -- the file system, any number of directories separated by `>`, and the database name; there are no types
or versions.  Names are case-insensitive (they are folded to lower case).  A pathname can be a string or a `#p` literal.

* `(create-statice-file-system name &key directory (save t))` registers the file system.  The registry is kept in
  `~/.neogenera/statice-file-systems.lisp` (or `$NEOGENERA_HOME/...`); `:save nil` keeps it for this Lisp world only.
* `(delete-statice-file-system name)` forgets it (the files stay).
* `(create-statice-directory "beet:>finance>")` and `(list-statice-directory "beet:>finance>")`.
* `(delete-database path)`, `(rename-database from to)`, `(copy-database from to)`.

On disk a database is two files, `name.sdb` (a snapshot) and `name.slog` (the log of committed transactions).

Listener commands: `:Show All Statice File Systems`, `:Create Statice File System`, `:Delete Statice File System`,
`:Create Statice Directory`, `:Show Statice Directory`, `:Show Database Schema`, `:Update Database Schema`,
`:Set Database Schema Name`, `:Dump Database`, `:Load Database`, `:Copy Statice Database`, `:Rename Statice Database`,
`:Delete Statice Database`.

## Schemas and entity types

    (define-schema university (person student graduate-student shirt course instructor department))

    (define-entity-type person ()
      ((name string :unique t :no-nulls t :cached t :inverse person-named :inverse-index t)
       (id-number integer :unique t :read-only t)))
    (define-entity-type student (person)
      ((dept department :inverse students-in-dept)
       (courses (set-of course) :index t :inverse course-students)
       (shirts (set-of shirt) :unique t :inverse shirt-owner)))
    (define-entity-type graduate-student (student) ((thesis-advisor instructor)) (:conc-name student-))

`(define-schema name types)` says which entity types make up a schema.  The order of the forms does not matter and forward
references are fine; everything must be complete when `make-database` is called.

`(define-entity-type name components attributes . options)`: COMPONENTS are the entity types to inherit from (and may include
ordinary flavors to mix in).  An entity type inherits all attributes of its ancestors and an entity of a subtype is also an
entity of the supertype: `(for-each ((p person)) ...)` visits students too.  An attribute name may not be repeated along
an inheritance chain.  Each attribute is `(name type . options)`; a type of `(set-of x)` makes the attribute set-valued.

| Attribute option | Meaning |
|---|---|
| `:unique t` | No two entities (of any subtype) have the same value.  Checked with *exact* comparison; null never conflicts. |
| `:no-nulls t` | The value may not be null; the constructor needs a value or an `:initform`. |
| `:initform form` | Evaluated when the constructor is not given the attribute. |
| `:read-only t` | No writer; for sets, no `add-to-set`/`delete-from-set`. |
| `:cached t` | The reader works outside transactions on a snapshot (see below). |
| `:inverse name` | Defines the inverse reader `name` (and, for entity-typed attributes, an inverse writer). |
| `:inverse-exact name` | The same with case-sensitive string comparison. |
| `:index t`, `:inverse-index t`, `:inverse-index-exact t` | Indexes (see below). |
| `:reader`, `:writer`, `:accessor` | Names of the accessors.  `:index-average-size`, `:area`, `:cluster`, `:attribute-set` are accepted and recorded. |

Entity type options: `(:conc-name prefix)`, `(:constructor name)`, `(:multiple-index (a b) :unique t)`,
`(:multiple-index-exact ...)`, `(:instance-variables (v :accessor a :initform f) ...)`, `(:documentation s)`, and `(:area ...)`,
`(:type-set ...)`, `(:own-cluster ...)` which are recorded for examination.

The reader of a single-valued attribute returns two values: the value and `t`, or `nil` and `nil` when the value is the **null
value**.  Use the second value when `nil` is a possible value (booleans, symbols).  Setting an attribute to `nil` makes it null
unless `nil` is a value of its type; `(set-attribute-value-to-null entity 'attr)` always works.  A set-valued reader returns a
list; assigning a list replaces the set; `(add-to-set (student-courses joe) course)` and `(delete-from-set ...)` change it.

An inverse reader goes from a value to the entity.  It returns one entity when the attribute is unique, otherwise a list of
entities.  For an entity-typed attribute there is also an inverse writer: `(setf (students-in-dept dept) list)` makes exactly
those students belong to `dept` (the others become null or leave the set).

### Types

`integer`, `(integer lo hi)`, `(mod n)`, `(signed-byte n)`, `(unsigned-byte n)`, `string`, `(limited-string n)`, `character`,
`string-char`, `boolean`, `single-float`, `double-float`, `float`, `number`, `rational`, `real`, `symbol`, `(member ...)`,
`(member-sequence (...))`, `(alist-member :alist ((name . value) ...))`, `(vector (unsigned-byte 8))`, `entity-handle` (any
entity), `t` and `all-but-entity` (any Lisp object made of numbers, characters, strings, symbols, lists and vectors),
`time:universal-time`, `time:time-interval`, and the name of any entity type.  Floats are stored at full precision.

`(define-statice-type name (parameters) :abbreviation-for form)` (or `:expander`) names a type that stores like the first
component of its expansion and checks the whole expansion, which may use `and`, `or`, `not`, `satisfies` and `member`.
`statice-type:define-value-type` makes a **logical** type on top of another:

    (statice-type:define-value-type celsius (:format :logical) (:based-on integer)
      (:encode (lambda (value spec) (round (* value 10))))
      (:decode (lambda (stored spec) (/ stored 10))))

Physical types (`:format :fixed` or `:variable`) are not supported.

## Transactions

Every operation on a database must be inside `with-transaction`.  Transactions are **atomic**, **isolated** (as if run one
after the other) and **durable** (a committed transaction is on disk).  Nested `with-transaction` forms are part of the
outer transaction; leaving an inner one abnormally aborts everything.  Signalling an error does not by itself abort: only
leaving the transaction does.

Statice may stop a transaction in the middle and **restart** it from the beginning -- after a deadlock, for instance -- so a
transaction body must not have side effects other than on the database, and must set its local variables itself at the start
(see `show-students-2` in the Statice tutorial).  Bind `statice:*restart-testing*` to `t`, `:all` or `:some` around code you
want to test: attempt N of each transaction is aborted at its Nth Statice operation (commit counts as one), so every point is
tried.  `(with-transaction (:automatic-retry class))` restarts only for aborts of that condition class (default
`dbfs:restartable-transaction-abort`); `dbfs:*transaction-retry-limit*` (100) bounds the restarts, after which
`dbfs:transaction-retry-limit-exceeded` is signalled.

**Cached attributes.** A `:cached t` reader inside a transaction reads the database and remembers the value in the entity
handle; outside a transaction it returns the remembered value (reading it in a small transaction if there is none).  This is
how a program takes a *snapshot*: read the values inside the transaction, use them outside.

### Locking

Isolation is strict two-phase locking.  A transaction takes shared locks to read and exclusive locks to write entity records;
iterating over or searching a type takes a shared lock on the type's extent (so creating or deleting entities of the type waits);
changing an indexed attribute locks the index; unique values are locked by key.  All locks are released at commit or abort.
Waiting transactions are checked for deadlock; the youngest transaction in a cycle is aborted and restarted.  Keep transactions
short, and make indexes so that queries do not have to read every entity.

## Querying: `for-each`

    (for-each ((i instructor) (:where (> (instructor-salary i) this-much))) body...)

`(for-each ({(var set)}+ {clause}*) . body)`.  A SET is an entity type name or `(set-reader form)` to iterate over a set-valued
attribute.  Several variables iterate over the cartesian product, restricted by the `:where` clause (a **join** when it relates
them).  Clauses: `(:where criterion)` or `(:where (and criterion...))`, `(:order-by (reader var) ascending|descending ...)`,
`(:count n)`, `(:database db)`.  `(return x)` leaves the loop.

A criterion is `(comparison form (reader var))` or `(comparison (reader var) form)`; the form is evaluated once before the
iteration.  Comparisons are `eq eql equal = string-equal string=`, `< > <= >=`, `string< string> string-lessp string-greaterp ...`,
`char< ...`, and `string-search`, `string-search-exact`, `string-prefix`, `string-prefix-exact` (pattern first).  Also
`(null (reader var))`, `(typep var 'type)`, and, for a set-valued attribute, `(eq course (:any (student-courses s)))`: true when
it holds for some member.  Comparing with a null attribute is false.  Nulls sort first in `:order-by`; text is ordered ignoring case.
The `:order-by` attributes must belong to the first variable.

`statice:for-each*` is the function version: `(for-each* fn 'instructor :where '((salary > 50000) (rank equal "Full"))
:order-by '(name descending) :count 10)`; `(count-entities* type :where ...)` counts.

### Indexes

Indexes change the speed of queries, never their results (except that a *unique* multiple index is also a constraint).

* An **inverse index** (`:inverse-index t`) maps values to entities; it speeds inverse readers, equality and range criteria and
  `:order-by`.  Several inverse indexes on the criteria of one `for-each` are used together and the results intersected.
* A **multiple index** (`(:multiple-index (a b) :unique t)`) is sorted by `a`, then `b`.  It serves equality criteria on a leading
  subsequence of its attributes, optionally followed by a comparison on the next, and `:order-by` over its attributes.
* Regular indexes ignore case; exact indexes (`:inverse-index-exact`, `:multiple-index-exact`) do not.  An exact search may use a
  regular index to narrow the candidates.
* `:index t` records an index on a set-valued attribute; in this implementation a record is reached directly so it changes nothing.

Make and delete indexes at any time, even with data present: `make-index`, `make-inverse-index`, `make-multiple-index` (take
the *reader* function name, or a list of them), `delete-index`, `delete-inverse-index`, `delete-multiple-index`, `index-exists`,
`inverse-index-exists`, `multiple-index-exists`; the inverse and multiple ones take `:exact`.  `statice:*last-query-plan*`
holds the plan of the last `for-each`: for each variable, `(:access ((:extent type)))` for a scan or the indexes used.

## Dynamic operations

`(attribute-value e 'attr)` (and `setf`), `(attribute-value-null-p e 'attr)`, `(set-attribute-value-to-null e 'attr)`,
`(inverse-attribute-value 'type 'attr value :exact t)`, `(make-entity 'type :attr value ...)`, `(add-to-set* e 'attr v)`,
`(delete-from-set* e 'attr v)`, `(for-each* ...)`, `(count-entities* ...)`.  Attribute arguments may be the attribute name or its
reader name.  For strings and vectors: `attribute-value-length`, `attribute-value-array-portion`,
`set-attribute-value-array-portion`, `do-text-lines` and `do-text-lines*`.

`(delete-entity e)` removes an entity; references to it become null and it leaves every set.  The handle is then invalid and
using it signals `statice:entity-handle-deleted`.  (Do not delete an entity a `for-each` has not reached yet.)

## Several databases

`(open-database path)` opens a database (once; it stays open) and `(with-current-database (db) ...)` makes it current.
`with-database` is both.  Entity handles remember their database; constructors, `for-each` and inverse readers use the current
one.  `(terminate-database path)` forgets a database in this Lisp world.  A copy has the same unique ID as the original, so the
two cannot be open at once.

## Examining and changing schemas

The **template schema** is what `define-schema` and `define-entity-type` make in the Lisp world; the **real schema** is the
copy inside a database, which evolves on its own (indexes made with `make-index`, `:Update Database Schema`).
`get-template-schema`, `get-real-schema pathname`, `get-real-schema-name`, `get-template-entity-type`, `schema-name`,
`schema-types`, `type-name`, `type-parent-names`, `type-attributes`, `type-multiple-indexes`, `attribute-name`,
`attribute-function-name`, `attribute-type`, `attribute-value-type`, `attribute-value-is-set`, `attribute-unique`,
`attribute-no-nulls`, `attribute-read-only`, `attribute-index-exists`, `attribute-inverse-index-exists`,
`attribute-inverse-function-name`, `multiple-index-attribute-names`, `multiple-index-unique` and the rest of the examination
functions work on both.  `:Show Database Schema` prints a real schema.

To change a schema, edit and re-evaluate the template, then `(update-database-schema path)` (or `:Update Database Schema`).  It
prints the plan and asks `Go ahead?`; `:confirm nil` does not ask and a function receives the step descriptions.  Compatible
changes keep the data: adding or deleting entity types, attributes and indexes (new attributes are null or empty).  Changing an
attribute's type, whether it is a set, unique or `:no-nulls`, or its area, or changing a type's parents, deletes and re-creates
it and loses its values; steps like these are marked `INCOMPATIBLE`.  `(set-database-schema-name path 'new-name)` points a
database at a template schema with another name.

## Persistence, recovery and administration

Committing a transaction appends one form to the log and flushes it.  After a crash, opening the database loads the snapshot,
replays the complete log forms and discards a torn last one, so a transaction is either entirely there or not at all.  The log is
folded into a fresh snapshot every 400 commits, when a database is terminated, and after a schema update (`checkpoint-database`
does it on request).  A snapshot is written to a temporary file and renamed, keeping the old one until the new is in place.

`(dump-database path file)` writes every entity to a file independent of the internal layout and `(load-database file path)` makes
a database from it, which rebuilds the storage compactly.

An application may be written against a schema whose package changes: symbols stored in a database remember their package names;
a missing package is created when the database is opened.

## What is different from Symbolics Statice

* There are no servers, namespace objects, DBFS services or FEP partitions: a file system is a host directory.  Tape backup and
  the dumper are replaced by `dump-database`, `load-database` and `copy-database`.
* Locking is by entity record, type extent, index and unique key rather than by disk page.
* A database is for one Lisp world at a time.  Several processes in the world share it; a second NeoGenera opening the same files
  is detected at the next commit (the log changed underneath) and refused rather than risking a corrupt log.
* A transaction that spans two databases is atomic in each, but not across both if the machine fails between the two log writes.
* Physical value types, areas, type sets, attribute sets and clusters are recorded but have no effect on storage; `:index t`
  on a set-valued attribute is a flag; the browser window (`view-entity`) prints text; the `entity-named-by-string-attribute`
  presentation type is only a name.
* `(:exact t)` in the Statice summary of `make-inverse-index` is read as `:exact` defaulting to `nil`, as the Statice manual's
  prose says: regular (case-insensitive) indexes unless `:exact t`.
* `make-inverse-index :unique` is refused: declare the attribute `:unique t` instead.
* Presentation types are not used to describe attribute types; `define-statice-type` and `define-value-type` take their place.
* `member-sequence` and `alist-member` match values with `equal` / `equalp`.
