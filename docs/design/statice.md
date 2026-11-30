# Statice: design notes

Statice is the persistent object database of Symbolics Genera.  `lisp/statice/` re-implements it from the *Statice* manual
(`/Users/badgerjh/Documents/symbolics/Statice.pdf`): entity types with typed attributes, ACID transactions, indexes, an associative
query form, schema examination and update.  The user-level description is `docs/manual/statice-manual.md`.

## Files

| File | Contents |
|---|---|
| `00-st-types.lisp` | the STATICE / STATICE-TYPE / STATICE-UTILITIES / DBFS packages, error conditions, the null value, the type system |
| `10-st-schema.lisp` | template schemas, `define-entity-type`, real schemas, schema examination |
| `15-st-index.lisp` | `st-ord`: the ordered structure under every index |
| `20-st-db.lisp` | databases, file systems and pathnames, snapshot + log persistence, open/terminate/copy |
| `25-st-store.lisp` | record access, unique tables, index maintenance, the reference table, undoable primitives |
| `30-st-txn.lisp` | transactions, the lock manager, deadlock detection, restart protocol |
| `40-st-entity.lisp` | entity handles, constructors, readers/writers, sets, inverse accessors, deletion, dynamic operations |
| `50-st-query.lisp` | `for-each`, the planner, `for-each*` |
| `60-st-toolkit.lisp` | index management, schema update, dump/load, Listener commands, the public package aliases |

As in the other tool kits all code is in package CL under an `st-` prefix and the public names are aliases exported from the
STATICE packages by `st-install-public-api`.  Conditions are the exception: they are defined in the public packages directly
(`st-defcond`) because users handle them by name.  `compile-flavor-methods` is not needed.

## Values

Every attribute value has a **Lisp representation** and a **stored form**.  Stored forms are `equal`-comparable data (numbers,
strings, characters, symbols, T/NIL, entity ids for entity-typed attributes, `st-ref` structures for entities inside untyped
values, vectors, lists) plus the null object `*st-null*`.  A `ptype` structure (parsed from the type specifier) supplies
`check`, `store`, `fetch` and a three-way `cmp` on stored forms (case-insensitive or exact for text).  Logical value types wrap
another ptype; type abbreviations check with the whole expansion and store like the first `and` component.

A set-valued attribute is stored as a list (a multiset); the null value never appears in one.  Records are `stent` structures
with an alist of attribute name to stored value, so adding an attribute to a schema needs no change to existing records (a
missing attribute reads as null or empty).

## Schemas

The template schema is a global table (`*st-template-etypes*`, `*st-template-schemas*`).  `make-database` deep-copies the types
into the database (`st-build-real-schema`); from then on only the real schema is consulted.  Run-time-only parts (initform
closures) are re-attached from the template when a database is opened.  The real schema is persisted as a plist tree encoded
like record values (symbols as `(:s package name)`), so reading a database never needs the user's packages to exist.

Entity handles are instances of a flavor named like the entity type, inheriting from `statice:entity-handle` (ivars `%id`,
`%db`, `%type`, `%state`, `%cache`).  There is one handle per entity per database, so `eq` works.  Handle state
(`:pending :live :deleted :aborted :terminated`) gives the error flavors of chapter 9 of the manual.  Readers and writers are
generic functions with one method on the owning flavor, so users may specialise them.

## Persistence

On disk a database is `name.sdb` (snapshot) and `name.slog` (log), see the header of `20-st-db.lisp`.  A commit appends
`(:commit seq ops)`, each op a full replacement record (`:rec`), a deletion (`:del`), a new schema (`:schema`) or the next id.
Recovery loads the snapshot, applies log forms newer than its sequence number, and drops an incomplete trailing form (the reader
failing at end of file).  Snapshots are written to `name.sdb.tmp` and renamed; `name.sdb.old` keeps the previous one across the
two renames and is used if only it exists.  The log file is opened for appending only while a commit is written, so an open
database holds no descriptor.  Commits take a lock file (`name.sdb.lock`, exclusive create; stale after a minute) and compare the
log size with the size this world last saw: another world having appended aborts the commit with an error rather than
interleaving.  Statice's multi-world sharing (through the server) is not implemented.

A checkpoint (snapshot + empty log) is only done when the database has no active transaction, because changes are made in place.

## Transactions and locking

Changes are made **in place** with an undo list; abort runs the undo closures newest first.  Isolation is strict two-phase
locking on resources (`st-lock txn db resource mode`): `(:e id)` entity records, `(:x type)` extents, `(:attr owner attr)` and
`(:mi owner attrs exact)` indexes, `(:u owner attr value)` and `(:mu ...)` unique keys.  Readers take `:s`, writers `:x`
(upgrades allowed).  Iterating or searching a type takes `:s` on the extents of the type and its subtypes, creating or deleting
takes `:x` on the entity's own type; that is what keeps phantoms out.  An index-based query locks the index shared and writers of
indexed attributes lock it exclusively, so changing an entity into or out of a range conflicts.

Before waiting, a transaction searches the waits-for graph (`st-find-deadlock-victim`); the youngest transaction in a cycle is
marked doomed.  A doomed transaction wakes (its wait predicate includes the flag) and throws to `%st-abort`.
`st-run-transaction` catches the throw, aborts, and restarts if the condition is of the retry class, up to the limit.  Normal
errors are signalled in place and abort only by unwinding.

Short critical sections on the shared structures take the database mutex (`st-with-db`); no Statice lock is ever waited for while
holding it.  Commit writes the log, then releases the locks.  Transactions that touch several databases are logged one database at
a time.

## Queries

`for-each` expands to a description (sources, criteria, order, count, constants vector) and a closure.  `st-for-each-exec` runs one
level per variable.  For a level the planner extracts the criteria that compare an attribute of the variable with a value that is
already known (a constant, or an attribute of an earlier variable: an index join), maps the operator to a relation and a case mode
and asks the indexes: every usable inverse index contributes a candidate set, the best multiple index (equalities on a leading
prefix plus an optional range) another; the sets are intersected (an index-covered criterion is not also used through an
inverse index).  A text criterion only uses an index of the right flavour (see `st-index-serves-p`).  **Every criterion is
re-checked on every candidate**, so a wrong or missing index cannot change a result -- the randomised test
`statice-indexes-do-not-change-results` relies on this and checks it.  Ordering uses an index only when that index holds every
entity of its type (its entry count equals the extent size) and gives exactly the requested order; otherwise candidates are sorted.
Multiple indexes hold entities with null attributes (null sorts lowest); only unique constraints skip them.

Indexes are `st-ord` structures: a two-level sorted structure (chunks of at most 64 entries) of `(key-list . id)`, ordered by the
three-way comparators of the attributes' ptypes.  Insert and delete are a binary search plus a shift within one chunk.

## Not implemented

Physical value types, tertiary storage and volumes, remote file systems, the browser window and its presentation types,
page-level clustering and areas (accepted and recorded), `:unique` on `make-inverse-index`, and sharing a database between Lisp
worlds.
