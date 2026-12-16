# Statice: Persistent Object Database

*In this chapter you will learn to store your program's data in Statice, the object database of Symbolics Genera, as NeoGenera re-implements it. You will describe data as entity types with typed attributes, group them into a schema, and read and write entities with ordinary Lisp functions inside atomic transactions. You will query with `for-each`, speed queries up with indexes, evolve a schema while it holds data, dump and reload a database, and see how the snapshot-and-log design recovers from a crash. The running example is a laboratory sample tracker built step by step, and the chapter ends by connecting it to the Joshua rules of the previous chapter.*

## Why a database inside your Lisp

A Lisp program already has data structures, and you can write them to a file with `print` and read them back with `read`. For a small program that is the right answer. It stops being the right answer when you need any of the following:

* **Durability with integrity.** The program or the machine may die at any moment, and the data must come back consistent: either a change is entirely there or not at all.
* **Concurrency.** Several processes read and write at once, and none may see half of another's change.
* **Queries over lots of data.** "Maize samples with a concentration above 50, richest first" should not require walking every object.
* **Evolution.** Next month you need a new field, and the old data must survive.

Statice provides these while keeping your data as Lisp objects. You do not write SQL or translate rows. You define an **entity type**, which looks like a class; you get constructors, accessor functions and a query form; and the entities live on disk and in memory behind **handles** that you use like any other object, inside a **transaction**.

The vocabulary, in the order you will meet it:

| Term | Meaning |
|------|---------|
| entity type | a kind of thing you store (`sample`, `researcher`); it behaves like a class and supports inheritance |
| attribute | a typed slot of an entity type (`barcode`, `concentration`), optionally unique, indexed, or set-valued |
| schema | the named collection of entity types that make up one database |
| database | a stored instance of a schema, named by a pathname in a Statice file system |
| entity | one stored instance, reached through a handle |
| transaction | the unit of atomic, isolated, durable change |

> **Note.** NeoGenera's Statice follows the *Statice* manual of Symbolics Genera. There are no servers, namespace objects or tape backup: a "file system" is just a name for a host directory, and backup is `dump-database` or `copy-database`. The section "What is different" at the end of the built-in manual (`:doc statice-manual`) lists the details.

## A first look: the bank

The Statice tutorial begins with a bank, and it demonstrates the central promise in a dozen lines. The shipped `examples/19-statice.lisp` contains it; here is what it does when run:

```lisp
(in-package :statice-user)

(create-statice-file-system "demo" :directory "/tmp/some-empty-directory/" :save nil)

(define-schema bank (account))
(define-entity-type account ()
  ((name string :inverse account-named :unique t :inverse-index t)
   (balance integer)))

(defvar *bank* "demo:>finance>bank")
(make-database *bank* 'bank)

(defun transfer (from to amount)
  (with-database (db *bank*)
    (with-transaction ()
      (decf (account-balance (account-named from)) amount)
      (incf (account-balance (account-named to)) amount)
      (when (minusp (account-balance (account-named from)))
        (error "Insufficient funds in ~A's account" from)))))
```

With George holding 110 and Fred 50, trying to move 500 from Fred to George prints:

```text
Total in the bank: 160
Refused: Insufficient funds in Fred's account
Total after the refused transfer: 160
```

The error is signalled *after* both balances were changed in memory. Yet the total is still 160, because leaving the transaction abnormally undid everything the transaction did. That is atomicity, and it is why you can write a transfer in the obvious way, withdraw, deposit, then check, instead of checking first and hoping nothing changes in between.

The bank also introduces the pattern every Statice program follows. `with-database` opens the database and makes it current. `with-transaction` delimits the transaction. Inside, entities are used through accessor functions: `account-balance` reads, `(setf (account-balance ...))` and `incf` write. `account-named` is an **inverse reader**: from a value to the entity that has it. We will build all of this up properly with a larger example.

## Setting up: a package and a file system

### An application package

Write Statice programs in a package that uses `STATICE`. `STATICE-USER` (nickname `S-U`) is one for experiments. For an application, make your own:

```lisp
(statice:make-statice-package "SAMPLE-LAB")
(in-package :sample-lab)
```

The package uses `COMMON-LISP` and `STATICE`, and shadows the handful of Statice names that `COMMON-LISP` also has in NeoGenera (`type-name`, `schema-name`, `dump-database`, `load-database`, and a few more) so that no name conflict is signalled. If you already have a package, `(statice:use-statice package)` does the same.

> **Gotcha.** Do this before anything else. If you write your own `defpackage` with `(:use :cl :statice)` you will meet the very name conflicts these helpers exist to avoid, much like the `JOSHUA` clashes in the previous chapter. Entity types and attributes also become Lisp symbols in your package, so the reader and writer functions are named `sample-barcode`, `researcher-name` and so on, in that package.

### A file system

A database is stored in a **Statice file system**: a name that stands for a host directory. Database pathnames look like `labfs:>wet>lab`: the file system, any number of directories separated by `>`, and the database name. There are no types or versions, and names are case-insensitive.

```lisp
(create-statice-file-system "labfs" :directory "/data/lab/")
```

The registry of file systems is kept in `~/.neogenera/statice-file-systems.lisp` (or under `$NEOGENERA_HOME`), so a file system created once is there in every later session. Passing `:save nil` keeps it for the current Lisp world only, which is what the examples in this chapter do so as not to leave traces. `delete-statice-file-system` forgets one (the files stay), and `create-statice-directory` and `list-statice-directory` manage the directories:

```lisp
(cp:execute-command "Show All Statice File Systems")
(create-statice-directory "labfs:>archive>")
(list-statice-directory "labfs:>")
```

```text
labfs  /tmp/ngwork/ch10/labdata-4006440435/
("archive>" "wet>")
```

(The first line is the real output of the command in my scratch directory; yours will name your directory.) The same listing is available as `:Show Statice Directory`.

## The laboratory sample tracker

Our application tracks biological samples through a small lab. Researchers own samples; projects group them; samples are measured by assays; samples sit in freezers, carry tags like `:rna` or `:priority`, and move through statuses from received to discarded. We will build it in stages, and every stage is run code.

### The schema

```lisp
(define-schema lab (researcher project sample assay))

(define-entity-type researcher ()
  ((name string :unique t :no-nulls t :cached t :inverse researcher-named :inverse-index t)
   (email string)))

(define-entity-type project ()
  ((code string :unique t :no-nulls t :inverse project-coded)
   (title string)
   (lead researcher :inverse projects-led-by)))

(define-entity-type sample ()
  ((barcode string :unique t :no-nulls t :inverse sample-with-barcode :inverse-index t)
   (species string :inverse samples-of-species :inverse-index t)
   (tissue string)
   (status (member :received :stored :in-use :exhausted :discarded)
           :initform :received :inverse samples-with-status :inverse-index t)
   (concentration double-float)
   (collected time:universal-time)
   (owner researcher :inverse samples-owned-by)
   (project project :inverse samples-in-project)
   (freezer string)
   (tags (set-of symbol) :inverse samples-tagged))
  (:multiple-index (species tissue)))

(define-entity-type assay ()
  ((sample sample :no-nulls t :inverse assays-of-sample)
   (kind string)
   (result double-float)
   (run-on time:universal-time)))
```

`define-schema` lists which entity types belong to the schema. The order of the forms does not matter and forward references are fine (`project` mentions `researcher`, and `sample` mentions both); everything must simply be complete by the time `make-database` is called.

`define-entity-type` takes a name, a list of **components** to inherit from (here empty), a list of **attributes**, and options. Each attribute is `(name type . options)`. The ones used here:

| Option | Meaning |
|--------|---------|
| `:unique t` | no two entities of the type (or its subtypes) have the same value; null never conflicts |
| `:no-nulls t` | the value may not be null; the constructor needs a value or an `:initform` |
| `:initform form` | evaluated when the constructor is not given the attribute |
| `:inverse name` | defines the inverse reader `name`, from a value to the entity or entities that hold it |
| `:inverse-index t` | maintains an index on the attribute, so inverse readers and queries on it do not scan |
| `:cached t` | the reader may also be used outside a transaction (explained later) |
| `:read-only t` | no writer is defined |

Types can name other entity types (`owner researcher`), which makes the attribute a *reference*, or be wrapped in `(set-of ...)`, which makes it **set-valued**: `tags` holds any number of symbols. The `(:multiple-index (species tissue))` option declares an index sorted by species and then tissue, which serves queries on both. Statice names each attribute's accessors predictably: for an attribute `barcode` of `sample` you get a reader `sample-barcode`, a writer `(setf sample-barcode)`, the inverse reader `sample-with-barcode`, and for the type a constructor `make-sample`. Entity types are also flavors, named like the type, which is how inheritance works: `(define-entity-type student (person) ...)` is a `person` too.

> **Tip.** Think about which lookups the application will do *before* you write the schema. Every `:inverse` declares a way in, and every `:inverse-index` makes that way fast. I come back to how much that matters in the transactions section: it is about concurrency as well as speed.

### Creating the database

```lisp
(defvar *lab* "labfs:>wet>lab")
(make-database *lab* 'lab)
```

`make-database` takes the pathname and the **name of a template schema**. It copies the entity types into the database; from then on the database consults its own *real* schema. (The distinction between the template schema in your Lisp world and the real schema in the database matters for schema evolution, below.) If a database of that name already exists, `make-database` signals "The database labfs:>wet>lab already exists".

> **Gotcha.** There is a keyword `:if-exists :create`, and the shipped example uses it so that the script can be run again and again. Read the name carefully: it means "create it *anew*". In the source, when the database exists it is closed, and its snapshot and log files are **deleted** before the new, empty database is made. I confirmed it: after a second `make-database ... :if-exists :create`, `count-entities*` of a database that had held eight samples returned 0. Never use it on data you care about. The safe idiom, which creates only if the database is missing, uses `open-database` with its second argument true (return NIL instead of signalling when not found):
>
> ```lisp
> (defun ensure-lab () (or (open-database *lab* t) (make-database *lab* 'lab)))
> ```
>
> I ran `ensure-lab` on an existing database, then terminated it and ran it again: both times the eight samples were still there.

### Registering data

Every Statice operation must happen inside a transaction, so every application function opens one. I write the functions as thin wrappers; the pattern is always `with-database`, then `with-transaction`:

```lisp
(defun add-researcher (name email)
  (with-database (db *lab*)
    (with-transaction () (make-researcher :name name :email email))))

(defun add-project (code title lead-name)
  (with-database (db *lab*)
    (with-transaction ()
      (make-project :code code :title title :lead (researcher-named lead-name)))))

(defun day (d m y) (encode-universal-time 0 0 12 d m y 0))

(defun receive-sample (barcode species tissue conc date owner project freezer &rest tags)
  (with-database (db *lab*)
    (with-transaction ()
      (make-sample :barcode barcode :species species :tissue tissue :concentration conc
                   :collected date :owner (researcher-named owner) :project (project-coded project)
                   :freezer freezer :tags tags))))
```

`researcher-named` is the inverse reader we declared; since `name` is unique it returns the one entity (or null). It is how `add-project` turns a name into the entity to store as the lead. The `time:universal-time` type is a Lisp universal time, so `day` encodes a date as one. Now some data:

```lisp
(add-researcher "Ada Okafor" "ada@example.org")
(add-researcher "Bo Lindqvist" "bo@example.org")
(add-researcher "Chitra Rao" "chitra@example.org")
(add-project "NGS-01" "Soil metagenome" "Ada Okafor")
(add-project "RNA-07" "Drought response in maize" "Chitra Rao")

(receive-sample "S-0001" "Zea mays" "leaf" 52.5d0 (day 3 5 2026) "Chitra Rao" "RNA-07" "F2/R3" :rna :priority)
(receive-sample "S-0002" "Zea mays" "root" 18.2d0 (day 3 5 2026) "Chitra Rao" "RNA-07" "F2/R3" :rna)
(receive-sample "S-0003" "Zea mays" "leaf" 61.0d0 (day 10 5 2026) "Chitra Rao" "RNA-07" "F2/R4" :rna :drought)
(receive-sample "S-0004" "Sorghum bicolor" "leaf" 44.1d0 (day 10 5 2026) "Chitra Rao" "RNA-07" "F2/R4" :rna :drought)
(receive-sample "S-0005" "Soil" "topsoil" 8.9d0 (day 12 5 2026) "Ada Okafor" "NGS-01" "F1/R1" :dna)
(receive-sample "S-0006" "Soil" "subsoil" 3.1d0 (day 12 5 2026) "Ada Okafor" "NGS-01" "F1/R1" :dna :low-yield)
(receive-sample "S-0007" "Soil" "topsoil" 12.4d0 (day 19 5 2026) "Bo Lindqvist" "NGS-01" "F1/R2" :dna :priority)
(receive-sample "S-0008" "Soil" "rhizosphere" 27.7d0 (day 19 5 2026) "Bo Lindqvist" "NGS-01" "F1/R2" :dna)
```

Each call commits one transaction. When the last has returned, eight samples are on disk. Constructors check their input, and the errors are specific:

```lisp
(with-database (db *lab*) (with-transaction () (make-sample :barcode "S-0001")))
(with-database (db *lab*) (with-transaction () (make-sample :status :bogus :barcode "x")))
(with-database (db *lab*) (with-transaction () (make-sample)))
```

```text
Uniqueness violation: another SAMPLE already has "S-0001" as its BARCODE
The value :BOGUS is not of type (MEMBER :RECEIVED :STORED :IN-USE :EXHAUSTED :DISCARDED), the type of attribute STATUS of SAMPLE
The attribute BARCODE of SAMPLE does not allow null values: a value must be given to the constructor
```

Because the errors unwind out of `with-transaction`, none of them leaves anything behind.

### Reading entities

Inside a transaction, readers return values, and an inverse reader returns the entity or list of entities that hold a value:

```lisp
(with-database (db *lab*)
  (with-transaction ()
    (let ((s (sample-with-barcode "S-0003")))
      (format t "species ~S, status ~S, tags ~S~%" (sample-species s) (sample-status s) (sample-tags s))
      (format t "owner ~A, project ~A~%" (researcher-name (sample-owner s)) (project-title (sample-project s)))
      (format t "Chitra's samples: ~{~A~^ ~}~%"
              (sort (mapcar #'sample-barcode (samples-owned-by (researcher-named "Chitra Rao"))) #'string<)))))
```

```text
species "Zea mays", status :RECEIVED, tags (:RNA :DROUGHT)
owner Chitra Rao, project Drought response in maize
Chitra's samples: S-0001 S-0002 S-0003 S-0004
```

Three things deserve comment. The `status` was never given; the `:initform` supplied `:received`. References are followed by simply calling the reader on the result: `(sample-owner s)` returns a `researcher` entity and `researcher-name` reads from it. And `samples-owned-by` is an inverse reader over an entity-typed attribute: from a researcher to all the samples that name them as owner. In a relational database that is a foreign key and a `WHERE` clause; here it is a function call.

### Nulls

A single-valued reader returns **two values**: the value and `T`, or `NIL` and `NIL` when the value is the **null value**. Use the second value when `nil` is itself a legitimate value, as with booleans and symbols:

```lisp
(sample-freezer (make-sample :barcode "S-9999"))     ; => NIL, NIL  (never set: null)
(setf (sample-concentration s) nil)                  ; sets the attribute to null
(multiple-value-list (sample-concentration s))       ; => (NIL NIL)
```

Setting an attribute to `nil` makes it null unless `nil` is a value of its type (a `boolean` attribute can hold false). `(set-attribute-value-to-null entity 'attr)` always works. The `:no-nulls t` option on an attribute means the constructor insists on a value. Comparing a null in a query is simply false.

### Set-valued attributes

`tags` is a set. The reader returns a list; assigning a list replaces the set; `add-to-set` and `delete-from-set` change one element:

```lisp
(with-database (db *lab*)
  (with-transaction ()
    (let ((s (sample-with-barcode "S-0003")))
      (add-to-set (sample-tags s) :extracted)
      (format t "tags after add: ~S~%" (sample-tags s))
      (setf (sample-tags s) '(:rna))
      (format t "tags after setf: ~S~%" (sample-tags s))
      (add-to-set (sample-tags s) :drought)
      (delete-from-set (sample-tags s) :rna)
      (format t "tags: ~S~%" (sample-tags s)))))
```

```text
tags after add: (:RNA :DROUGHT :EXTRACTED)
tags after setf: (:RNA)
tags: (:DROUGHT)
```

Note that `add-to-set` and `delete-from-set` are used on the *reader form* like `setf` places. The order of elements in the returned list is not something to rely on: treat a set as a set.

> **Gotcha.** Statice data persists, so a script that "sets up" a database will, run twice, try to add the same entities again; with `:unique` attributes the second run fails with a uniqueness violation, and with non-unique ones it silently doubles the data. Guard set-up code (with `ensure-lab` above, and by checking before adding), or delete the database first. It is the database equivalent of forgetting `(reset)` in the previous chapter.

