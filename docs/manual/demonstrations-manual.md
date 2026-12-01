# The Demonstrations Facility

The Demonstrations Facility is Genera's extensible registry of programs that show off the system. It lists what is available,
runs a demonstration (initializing it first if need be), and shows its instructions, background and legal notice. Anyone can add a
demonstration by putting a definition file in a known place.

## Using it

In the window Listener (`--ui`) these are commands; the same things are Lisp functions.

| Command | Lisp function | |
|---|---|---|
| `:show demonstration names` | [show-demonstration-names](fn:show-demonstration-names) | what is available: *loaded* and *not loaded yet* |
| `:run demonstration NAME` | [run-demonstration](fn:run-demonstration) | initializes it first if it has not been |
| `:initialize demonstration NAME [:force yes]` | [initialize-demonstration](fn:initialize-demonstration) | so the first run is fast |
| `:show demonstration summary NAME` | [show-demonstration-summary](fn:show-demonstration-summary) | one line on what it does |
| `:show demonstration instructions NAME` | [show-demonstration-instructions](fn:show-demonstration-instructions) | how to use it |
| `:show demonstration background information NAME` | [show-demonstration-background-information](fn:show-demonstration-background-information) | where it came from, what it shows |
| `:show demonstration legal notice NAME` | [show-demonstration-legal-notice](fn:show-demonstration-legal-notice) | copyright notices |

Every name in the listing is clickable: the left button runs it, the right button offers the rest. A name can be abbreviated to a unique
prefix. `:run demonstration` takes `:show instructions yes|no|ask` (the default is yes), `:specify options yes` (be asked for each parameter), and
`:options (:size 10)` to give parameters directly; [find-demonstration](fn:find-demonstration) and [demonstration-names](fn:demonstration-names) look
demonstrations up from Lisp, and `(run-demonstration "name" :options '(:size 10))` runs one.

## What is there

* The graphics demos (`:demo`) and the games (`:games`) of the window system, which need `--ui`.
* One demonstration for each file in `examples/`, called `example-hello`, `example-mandelbrot`, `example-prolog` and so on, which run the example and
  print its output in the Listener (they are definition files in `examples/demos/`; the source tree is found through `NG_SOURCE_ROOT`).
* Whatever you add.

## Adding one

A *definition file* is a file `NAME.demo` that contains (directly, or by loading something) a [define-demonstration](fn:define-demonstration) form for a
demonstration called NAME. It is not loaded until the demonstration is first named, so the list of names is always fast to produce, and loading it
loads only the definition, not the code the demonstration uses.

```lisp
;;; ~/.neogenera/demos/my-toys.demo
(define-demonstration my-toys ((size 64 '(integer 0 100)))
    (:instructions "Sit back, relax, and enjoy the ride."
     :background-information "Toys, as the hobby of J. Doe."
     :legal-notice "Copyright (c) 1990 J. Doe. All Rights Reserved."
     :required-systems '("my-toys-support")
     :restrictions '(:large-screen-only))
    "Show off my skills as a toymaker."
  (my-toys-driver size))
```

The form takes the demonstration's name, its *parameters* (`(variable initial-value type)`, the variables of the body), a list of keyword options, a one-line
summary, and the body that runs it. The options:

| Option | Meaning |
|---|---|
| `:pretty-name` | the name in mixed case; it must be `string-equal` to the name |
| `:required-systems` | systems (see `defsystem`) loaded when the demonstration is initialized |
| `:initializer` | a function run once, before the first run (again with `:force`) |
| `:initialize` | true to initialize it as soon as the definition is loaded |
| `:instructions`, `:background-information`, `:legal-notice` | a string, or a function of a stream that prints it |
| `:restrictions` | `:large-screen-only` (a window of at least 100 by 28 characters), `:window-system-only` (needs `--ui`); `:local-screen-only` and `:local-terminal-only` are accepted and always hold, since this system's screen and terminal are local |

Definition files are searched for in the patterns on `*demonstration-pathnames*` (a list of possibly wild pathnames you can
add to), then `~/.neogenera/demos/*.demo` (`$NEOGENERA_HOME/demos/`) and `examples/demos/*.demo` in the source tree. The first file of a given name wins.
Because definitions are read in the package that is current when they are loaded, and every package here shares the `common-lisp` symbols, name the
functions a demonstration calls with care. [load-example](fn:load-example) runs a file from `examples/` with its relative paths made absolute, which is
what the shipped definitions use.

## Differences from Genera

There is no `:more-processing` or `:output-destination` option: a demonstration prints to the Listener it was run from. `:local-terminal-only` and
`:local-screen-only` cannot fail. Definition files are found with `directory` patterns rather than `SYS:SITE;` logical pathnames.
