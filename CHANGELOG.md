# Changelog

## Unreleased

* **Default forms of parameters see the right variables.** In compiled code all the parameters of a function were bound before any default form ran, so in `(lambda (&optional (x x)) x)` the default saw the parameter itself, holding the internal `#<UNSUPPLIED>` marker, instead of the outer `x`; the same went for the names of later `&optional` and `&rest` parameters and the parameter's own supplied-p variable. A parameter that is a special variable was bound only around the body, so the `&optional`, `&key` and `&aux` defaults after it saw its old value. Parameters are now bound one at a time, from left to right. New test `lambda-list-defaults-see-only-earlier-parameters`.

* **The Game Boy Tool Kit.** `gb:write-rom` makes 32 KB Game Boy cartridges from games written in a small statically typed Lisp (package `GB`, nickname of `GAMEBOY`; write games in `GB-USER`). The compiler generates SM83 machine code directly: 8 and 16-bit integers, 8.8 fixed point, arrays, pools of objects, macros and tables computed by Lisp at build time, inline assembly, interrupt routines, and variables at fixed addresses shared between routines that are never active together. A run-time library covers frames, buttons, sprites, background tiles, maps, text, random numbers and simple sound; only what a game uses goes in the ROM. ROMs run in external emulators (`gb:*emulator*`, `gb:play-rom`), with a `.sym` file for their debuggers. New files `lisp/gameboy/*.lisp`, the example game `examples/gameboy/bricks.lisp`, `:doc gameboy-manual`, `docs/design/gameboy.md`; tests `tests/lisp/gameboy-tests.lisp` compare compiled random expressions with Lisp.
* **Tile Designer for the Game Boy Tool Kit.** `:Design Tiles [name] [size]`, `F9 A`, `(gb:design-tiles ...)`, or `C-c C-t` on a `deftiles` form in the editor opens a window for drawing tiles with the mouse or the keyboard: 8x8, 8x16, 16x8, 16x16, 24x24, 32x32 or any other multiple of 8, with pen, line, box, fill, mirrored drawing, flips, turns, shifts, undo and a small repeated view. The drawing goes back into the source as a `deftiles` form (keeping the comments of the old one when the number of rows is the same), to the clipboard, or into the game being built. Tiles defined again with the same number of tiles now keep their numbers instead of using up more of the 128. New file `lisp/gameboy/50-gb-designer.lisp`, tests `tests/lisp/gameboy-designer-tests.lisp`.
* **Game Boy cartridges of 64 and 128 KB, and saved games.** `(defgame name :size 128)` moves tables, maps, texts and tiles that do not fit beside the code to other banks of the ROM (MBC5); `aref`, `draw-map` and the rest read them there, also in interrupt routines. Code and quoted texts stay within 32 KB. `defsave` variables are kept in battery-backed memory by `save-game` and brought back by `load-game`, with two checksummed copies, so that a power cut never loses both. New: `deftexts`, `print-text`, `text-char`, `copy-table`, and sets of tiles (`(deftiles name (:set forest) ...)`, `load-tiles`), which the Tile Designer keeps. These names now belong to the run-time library, so a game cannot define its own routines called `load-tiles`, `save-game` and so on. ROMs of existing 32 KB games are unchanged, byte for byte. New example `examples/gameboy/atlas.lisp`.
* **Game Boy cartridges of up to 2 MB.** `(defgame name :size 2048)` makes a cartridge of 2 MB, and `:size` can also be 256, 512 or 1024. Code can use the room too: when tables, maps, texts and tiles have been moved and the code still does not fit in 32 KB, routines go to other banks, and calls between banks are written like any others. `(:near)` before the body of a routine keeps it in the 16 KB that are always there. When the cartridge is too small, the error names a size that is enough. Building large games is many times faster. ROMs that could be built before are unchanged, byte for byte. The guide *Writing Game Boy Games* has a new section, "A larger cartridge".
* ***Snow Depth at Twinbrook* in colour.** On a Game Boy Color the game has colours for its rooms, people, faces, title and story pictures, and Halpine Court is blue on the first night; on the original it looks as before, and saved games still work. The Tool Kit has `palette-data`, `tile-palettes`, `(show-palettes)` and `color-bytes` for games that, like this one, load their own tiles and palettes from tables.
* **Colour in the Game Boy Tool Kit.** `(defgame name :color t)` makes a cartridge that is in colour on a Game Boy Color and in greys on the original. `defpalette` names four colours and `(deftiles name (:palette p) ...)` gives them to tiles, after which `set-tile`, `draw-map`, `print-at` and `put-sprite` draw in colour unchanged. `load-palette`, `set-color` and `set-brightness` change colours while the game runs, a PNG picture can choose among several palettes tile by tile, `(double-speed)` runs the processor twice as fast, and the Tile Designer shows and keeps palettes. The new example `examples/gameboy/lanterns.lisp` uses it all. Games without `:color` compile to the same bytes as before.
* **Example game: *Snow Depth at Twinbrook*** (`examples/gameboy/twinbrook.lisp`), an action adventure for the Game Boy after the novel by Violet G. Smith: 128 KB, saved games, 44 rooms, three large enemies, talking faces in text boxes, eleven story pictures and seven songs. Its rooms, doors, texts and songs are checked against each other when it is built. `read-png-file` now reads every PNG that is not interlaced, not only NeoGenera's own.
* **Example game: *The Fitting Room*** (`examples/gameboy/fittingroom.lisp`), a dressing game for the Game Boy Color after the one in RetroUI: 171 pieces in 21 sets, dyes, a Style score, fourteen occasions with five wishes each, nine places, three tunes and saved games. All its pictures are drawn by Lisp functions while it is built.
* **Example game: *Lantern Tide*** (`examples/gameboy/lanterntide.lisp`), a pick-your-path story for the Game Boy Color about a young witch whose lantern won't light: 89 pages, 21 endings, ten animated changes of shape, sixteen places, three tunes, saved games and an album of what was found. The story is one list, and the build stops if a page cannot be reached or has no end after it.
* **Example game: *Bellwarden*** (`examples/gameboy/bellwarden.lisp`), a game of tactics with a story for the Game Boy Color: thirteen battles on a grid, two of them on roads of which one is chosen, eleven friends, fights seen from close by, levels and callings, three bell metals that beat each other in a ring, and two endings. Between the battles there is a camp, where weapons are tempered or cast again in another metal and friends talk by the fire, and a map of the journey. It is a 256 KB cartridge with half of its code in other banks, and saves itself at the start of every turn. Its battlefields are painted from letters while it is built, and the build stops if somebody would begin in a wall or in the water. Its manual is a booklet of 36 pages, `examples/gameboy/bellwarden/manual.pdf`.
* **Guide: *Writing Game Boy Games in NeoGenera*** (`docs/gameboy-book/Writing-Game-Boy-Games.epub`, with its sources). A tutorial that builds a game from an empty screen, then the design of action, puzzle and role-playing games, each with complete games to follow: `stars`, `patrol`, `hopper`, `crates` and `ember` in `examples/gameboy/`. Crates solves its levels, and Ember checks its maps and texts, while the game is built.

* **EPUB reader.** `:epub FILE`, `C-x C-f` on a `.epub` file, or opening one from the file browser shows the book in an `epub-window`, a subclass of the editor window: each chapter is a read-only buffer in EPUB mode, so searching (`C-s`), the arrow keys, PgUp/PgDn, `C-v`/`M-v`, `M-<`/`M->`, the mark, `M-x` and the key help are the editor's own. Three keys are added: `t` shows the table of contents (RET goes to the chapter, or the anchor inside it, `t` or `q` goes back), and left/right arrows move to the previous and next chapter (SPC and DEL page, as in a pager). Chapters are laid out for the window and again when it is resized, keeping the place. Pictures (baseline JPEG, PNG of every colour type and depth, GIF) are drawn over rows reserved in the text, with the terminal's graphics (kitty, Ghostty) or half blocks elsewhere; the JPEG decoder reconstructs each 8x8 block at 1/8, 1/4, 1/2 or full size from the target width, so large illustrations decode in about a second. Progressive JPEG, interlaced PNG and SVG show as `[image: alt]`. The container is read with the xlsx reader's ZIP and INFLATE; contents come from the EPUB 3 navigation document or the EPUB 2 NCX. New files `lisp/epub/*.lisp`, tests `tests/lisp/epub-tests.lisp` (fixtures `tests/data/*.epub`, regenerated by `tests/data/make-test-epubs.py`).

* **`C-c ?` is a key cheatsheet in every editor buffer**, not just in notebooks: `describe-bindings` lists the keys of the buffer's mode (Lisp, C, Pascal, Forth, Prolog, ASM, ...) and then the global keys, built from the live keymaps, in the read-only buffer `*Keys*`. C, Pascal and ASM mode had used `C-c ?` for their construct menu / instruction description; those moved to `C-c C-q`. Notebooks keep their own `C-c ?`. New file `lisp/editor/38-key-help.lisp`, new test `describe-bindings-lists-mode-and-global-keys`.

* **FORTRAN scalar locals in Lisp variables.** An `INTEGER`, `REAL`, `DOUBLE PRECISION` or `LOGICAL` local that is assigned before it is read on every path (a definite-assignment analysis over the flow graph, GO TOs included) is now a Lisp variable, declared `double-float` for the real kinds, instead of an entry of the static frame vector, so reading or assigning it is no longer a vector access (a float stored in a variable is still a boxed number unless the native code keeps it in a register). A local that is ever read before an assignment on some path, or whose address is needed (a bare argument of a CALL or of a user function, READ, IOSTAT=, COMMON, EQUIVALENCE), is left as it was, so the documented static locals behave exactly as before; a variable found to need its storage late makes the unit compile again without it. FORTRAN benchmarks (aarch64, best of 5): nbody 0.97 s to 0.80 s, matmul 0.17 to 0.13, mandelbrot 0.61 to 0.30, sieve 0.38 to 0.27, fib 0.11 to 0.05. New test `fortran-scalar-locals-in-lisp-variables` (mutation-checked: dropping the read check, the jump edges, or the storage-needed check each fails it). Documented in `docs/design/fortran.md`.

* **Faster FORTRAN routines.** The prologue of every routine took the frame and its "new" flag as two values, which compiles to a closure and a `%multiple-value-call`; `%f7-frame-c` now returns the frame alone and sets `*f7-frame-new*`, which the prologue reads at once. An empty `CALL` went from 0.21 to 0.13 microseconds. And the compiler now knows the result range of a subscript check with literal bounds (`(%index-check i lo hi ...)` is in 0 to `hi - lo`), so the address arithmetic after it is `MULFX` / `ADDFX` instead of generic `*` and `+` (this also covers Pascal and C subscripts). Fortran nbody (500,000 steps) 1.36 s to 0.99 s, matmul 0.20 to 0.17. Measured and not changed: the undefined-variable and float-type checks cost nothing measurable (the same loop without them took the same time). Keeping the scalar locals in Lisp variables was done afterwards (the entry above).

* **The compiler types more of a loop.** A `dotimes` counter is a fixnum when its limit is (no declaration needed), so the compare, the increment and the body's arithmetic on the counter become fixnum instructions (`GEFX`, `INCFX`, `ADDFX`, `MULFX`, `SVREFX`). `(float x)`, `(float x 1d0)` and `(coerce x 'double-float)` of a fixnum or flonum are `FIXTOFL` with a flonum result instead of calls whose result was untyped, so the float arithmetic after them is typed too (Lisp mandel 1.18 s to 0.50 s together with the JIT work above). `compile` of a `defun`'d function kept the declarations inside the `block` the evaluator wraps the body in only for the lambda form; it now moves them out, so recompiling a loaded function no longer drops its parameter types. New tests `dotimes-counter-is-a-fixnum-when-the-limit-is`, `float-and-coerce-of-typed-values-are-float-instructions`, `compile-keeps-the-declarations-of-a-defun`.

* **Faster native calls and returns (both JIT backends).** A native call found the callee's frame through the per-process `vframes` array with a multiply, tested three code-object slots for the arity, bounds-checked the code handle and loaded three separate flag words at every safe point. The frame is now found from the current one (`x27` / `ctx->fr` plus or minus one `VFrame`), the arity is one field of `JitCode`, the handle needs only its epoch test, the safe-point flags (`gc_pending`, `ng_attention`, `prof_pending`) are one struct `ng_poll` (the old names are macros) and the resume stub is jumped to directly. Lisp fib 0.93 s to 0.71 s, C fib(36) 0.57 to 0.47, Pascal 0.62 to 0.54, Fortran fib(32) 0.13 to 0.11 (aarch64); x86-64 checked under the emulator. New test `jit-native-calls-check-the-callee-arity`.
* **Two unboxed float temporaries.** A typed float result waits unboxed in d8 or d9, and one that has other operands pushed above it stays in its register behind a placeholder slot instead of being boxed. Lisp mandel 1.02 s to 0.84 s, nbody 0.86 to 0.79 (with the float variables below).

* **Float variables in registers (aarch64 native code).** A `let` variable of Lisp code that provably holds only flonums (a flonum constant, a typed float result, a float array element, a `CHKTYPE`, another such variable) now lives unboxed in a callee-saved register (d10-d15, up to six per function) instead of being re-boxed at every assignment. A forward analysis over the bytecode's abstract stack finds them (nothing is taken from declarations); the frame keeps its shape (the slot holds a placeholder), the variables are stored boxed before anything can look at the frame (a call, a `vm_step` slow path, a safe point, a bail-out), and a loop head where they are live is entered through a loader that unboxes them. A variable that has to sit under other operands is left in its register behind a placeholder slot instead of being boxed. Instructions that take operands now push only the pending entries *below* their operands (and an `LREF` of a pending slot only up to it), where they pushed everything. Lisp benchmarks, best of 5: nbody 1.18 s to 0.86 s, matmul 0.47 s to 0.31 s, mandel 1.16 s to 1.02 s (before the temporaries above); fib, sieve and the C, Pascal and FORTRAN toolkits unchanged. `NG_JIT_FV=0` turns it off; new `(%jit-float-variables)` and `(%jit-shadow-slots)`. The x86-64 generator is unchanged. Documented in `docs/design/jit.md`. Measured first and not done: removing the fixnum tag test from generic arithmetic saves nothing (fixnums are immediate), so there is no "unboxed fixnum" work.

* **FORTRAN COMMON blocks declared with different lengths.** A COMMON block that a later routine declared larger than the main program did was replaced by a bigger one, and the main program kept the old, so the two stopped sharing storage (a value set in a subroutine was not seen by the program). A block is now made as big as the largest declaration among the compiled routines.

* **Faster FORTRAN subroutine calls.** Every call looked up the routine's static storage and each COMMON block in a hash table (the COMMON one with `equal` on a string) and built fresh conses; each call site now keeps a cache (`%F7-FRAME-C`, `%F7-COMMON-C`) checked against the environment and a COMMON generation counter. An empty call went from 0.86 to 0.31 microseconds; the nbody benchmark from 14.5 s to 11.4 s.

* **Faster function entry in the C, Pascal and Fortran toolkits.** A routine's entry (`*c-function*` bound to the name, `*c-line*` rebound so it is restored on return) was eight instructions and two open-coded special bindings; the new `BINDFL` instruction does both in one (`(let ((*a* 'k) (*b* *b*)) ...)` with a constant first value and the same symbol second compiles to it). Interpreter: C fib 1.32x. Native code (both backends, mutation-tested, x86-64 under the emulator): C fib 1.09x, Pascal fib 1.06x, other benchmarks unchanged; the toolkits' per-statement line stores were measured at only 2-6% of loop benchmarks. Documented in the bytecode manual and the assembler (`(bindfl sym1 value sym2)`).

* **Genera leftovers.** `C-x C-b` opens Edit Buffers (`M-x list-buffers` is the old listing). Lisp compiler warnings now cover calls with a wrong number of arguments (checked again against the function's current lambda list when listed, so a function defined later settles it or turns an undefined-function warning into this one) and variables that are never used (found in the source, so variables bound by `dotimes`, `loop` and the like are not reported). Saved window layouts remember how to make a window again (Listener, editor with its files, notebook, file browser, documentation window, Peek, Settings, Metering, games, demos) and `:restore-layout` opens the ones you closed; `restore-window-layout` takes `:reopen nil` for the old behaviour and returns a third value, how many were reopened. New **notifications**: `notify`, the who-line count `Notifications: N`, `:notifications`, `:clear-notifications`, `:remind`, and `process-run-function` with `:notify t`; background process errors are notifications. New **hardcopy**: `:hardcopy file`, `:hardcopy screen`, editor `hardcopy-buffer`/`hardcopy-region`/`hardcopy-file`, PDF listings with an optional printer (`*hardcopy-printer*`).
* **Exports.** `fig.width` and `fig.height` now size pictures in PDF exports too, and `fig.views` (`4`, or `0:0:90,20:0:45`) adds several rotated views of a 3-D graph to a cell's result, so every export shows them.

* **Plot for the Wolfram reader, and a Wolfram manual.** `Plot` (one or several curves), `ParametricPlot`, `ListPlot`, `ListLinePlot`, `Plot3D`, `ListPlot3D`, `ListPointPlot3D`, `DensityPlot`, `MatrixPlot`, `Histogram` and `BoxWhiskerChart` draw with the graph functions, with the options `PlotRange`, `PlotLabel`, `AxesLabel`, `PlotLegends`, `ImageSize`, `PlotPoints` and `Joined` (the other plot options are accepted and ignored). The result is a graph, so it is a picture, can be clicked, and a 3-D plot can be turned; in a notebook a `wolfram` cell shows it. `Plot` holds its expression, so an `x` assigned before does not get in, and clips the sides of `Tan[x]`. New `graph-curves`, a graph of several curves with a legend and ranges. The documentation of the Wolfram reader, which was part of the math and notebook manuals, is now `docs/manual/wolfram-manual.md` (`:doc wolfram-manual`).

* **Notebook workflow.** `C-c C-v` runs the cell and all below it, `C-c C-u` the cells above it, and `C-c C-x` the cells whose results are out of date (never run, failed, stale, or edited since they ran), in the notebook's package and stopping at the first error. `C-c -` splits a cell at the cursor, `C-c =` joins it with the next, `C-c +` copies it. Each code cell's header shows how long its last run took. `C-g` stops a running cell: a watcher process reads the keyboard while it runs and the cell ends with the error Interrupted (`nb-stop` does the same from Lisp).
* **Wolfram cells and a bigger Wolfram reader.** A notebook cell can be written in `wolfram`: it is cut into statements the way a Wolfram notebook does, evaluated in a Wolfram session of the notebook's own, and the last value is shown in Wolfram syntax; `CellValue[n]` and `(cell-value n)` pass values between Wolfram and Lisp cells. The reader now has assignments and definitions with patterns (`f[x_Integer] := ...`, specific definitions first, a recursion limit), pure functions (`#`, `&`, `/@`, `@@`), `Table`, `Range`, `Map`, `Select`, `Fold`, `Nest` and the list functions, arithmetic on lists, numbers worked out at once with `True`/`False` comparisons and `If`, `Part` (`l[[i]]`), `;`, `Mod`/`Floor`/`PrimeQ` and friends, and `Roots`, `Reduce`, `NSolve` and `Eliminate`. `wl-reset` clears the session; `wl-form` shows patterns, slots and pure functions as structure. Syntax errors are `wl-syntax-error` conditions (`wl-incomplete` when more text could make it right).
* **Jupyter and R Markdown.** `.ipynb` (nbformat 4) and `.Rmd` files open in notebook windows, save as the same kind of file, can be written with `C-c C-w` (`ipynb`, `rmd`) and turned into Markdown notebooks with `:import-notebook`. Pictures travel as PNG outputs both ways; code in other languages is kept as commentary; R Markdown chunk options (`echo`, `eval`, `include`, `results`, `fig.*`, labels) become cell options. New `json-parse` and `json-write`, `base64-decode-string`.

* **Turning a 3-D graph no longer flickers.** The Graph window draws every view into one image of its own and tells the terminal that image changed, as the animated demos do, so the picture is updated where it is instead of being deleted and placed again for each turn (the graph the window was opened on keeps its own picture). While the mouse drags, views are drawn at most every 60 ms (`*graph-window-min-interval*`) so a slow terminal is not left behind a queue of them; the bottom line follows the mouse, and the last position is drawn when the button goes up. Keys still draw at once.

* **Wolfram syntax for the symbolic layer** (phase S7). `(wl "Integrate[x^2, x]")` reads Wolfram Language notation, evaluates it with the symbolic functions and returns a Lisp expression; `wl-string` returns Wolfram text (`"x^3/3"`), `wl-form` only parses, `wl-format` writes any expression of the layer as Wolfram text, and `:wl Solve[x^2 == 1, x]` does it in the Listener. More than ninety functions are known by their Wolfram names (`Integrate`, `D`, `Limit`, `Series`, `Sum`, `Solve`, `DSolve`, `RSolve`, the transforms, polynomial and Groebner functions, distributions with `PDF`, `Mean`, `Expectation`, ...), with the syntax operators, implicit multiplication, `/.`, `y'[x]` and `x ~ dist`. It is a reader for the notation, not an implementation of the language. The earlier phases' test cases pass written in it.

* **Notebooks as reports, and turning 3-D graphs.** A notebook can start with YAML-style front matter (`title`, `author`, `date`, `toc`, `toc-depth`, `number-sections`): the HTML and PDF exports show a title block, a table of contents with links and numbered headings, and tangled code leaves it out; a notebook without it exports as before. Code cells take the figure options `fig.width`, `fig.height`, `fig.align` and `fig.cap` for exported pictures. Clicking a graph, in the Listener or in a notebook, opens it in a new Graph window (`view-graph`; F9 `V`); 3-D graphs now keep a function that draws the same scene again, so that window turns them with the arrow keys, `x y z` and the mouse, and `rotate-graph`, `graph-rotation` and `graph-rotatable-p` do it from code.

* **Genera editor and screen features.** `M-x edit-buffers` lists the buffers and lets you flag them to be saved or killed and carry out the flags in one go. Evaluating Lisp from an editor buffer now keeps the compiler's warnings (calls of undefined functions, references to unbound variables, settled again by later definitions): `M-x edit-compiler-warnings` (`C-c C-w`) visits them, `list-compiler-warnings` lists them; the compiler collects such notes only when `*compiler-notes*` is bound to a list. `:save-layout`, `:restore-layout`, `:layouts` and `:forget-layout` keep the arrangement of the windows between sessions. The who-line shows heap-fill and GC-time gauges (`wholine` setting). The Pascal `edit-compiler-warnings` command now defers to the Lisp one in other buffers. The tests write their temporary files under names unique to each run, so parallel runs and leftover directories no longer collide.

* **3-D graphs.** New `graph-function3d` (a surface z = f(x, y)), `graph-surface` (a surface from a matrix of heights), `graph-scatter3d`, `graph-line3d` and `graph-pca3d` (the scores of three principal components,
  coloured by group with the PERMANOVA p-value, as `graph-pca` does), in `lisp/math/79-graph3d.lisp`. They return graphs like the other `graph-*` plots (a picture where the terminal shows images, a braille projection
  elsewhere, saved with `write-png-file`). Each is one static view, from the front right and a little above by default (`*graph3d-default-view*`); `:rotate-x`, `:rotate-y` and `:rotate-z` turn the data about
  each axis, in degrees, to change it. The scene is a box with shaded panels and grids on the three faces behind the data (found from the view, so they follow any rotation), round tick values, axis names with a halo so
  they stay readable over the data, a colour bar or legend, surfaces painted far to near and shaded by facing, and points drawn far to near, nearer ones larger. `:aspect`, `:stems`, `:color-by`, `:color`, `:mesh` and the sizes are options.

* **`solve` handles cubics and quartics, and solution families.** Irreducible cubic and quartic factors are solved exactly by the Cardano and Ferrari formulas (including three-real-root cubics, which go through
  complex intermediates, and biquadratics), instead of being an error; every root is checked against the equation. `(solve eq 'x :families t)` returns whole solution families with integer parameters `k1`, `k2`, ...
  for `sin`, `cos`, `tan` and `exp` (`sin x = 1/2` gives `pi/6 + 2 pi k1` and `5 pi/6 + 2 pi k1`); without the keyword the principal solution is returned as before.

* **Symbolic limits removed.** `inverse-laplace-transform` now inverts repeated irreducible quadratic factors (`1/(s^2+1)^2` is `(sin t - t cos t)/2`), and `inverse-z-transform` complex and irrational real poles
  (`rho^n` times cosines and sines, so `z/(z^2-z-1)` gives the Fibonacci numbers). `integrate` handles products `sin^m cos^n`. New `trig-expand` and `trig-reduce` (`cos 2x = cos^2 x - sin^2 x`,
  `sin^2 x = 1/2 - cos(2x)/2`, `sin x cos y` into sums of angles). New `gamma-p`, `gamma-q` and `beta-inc` heads (regularized incomplete gamma and beta functions: numeric, closed forms for integer shapes, derivative in `x`),
  which give the gamma and chi-square distribution functions for any shape, and a `beta-distribution`.

* **Special functions and symbolic probability** (phase S6 of `docs/design/symbolic.md`). `gamma`, `loggamma`, `digamma`, `polygamma`, `beta`, `erf`, `erfc`, `zeta`, `lambert-w`, `bessel-j` and `bessel-i` (integer order)
  are known to `evaluate-expr` (new numeric routines for digamma, polygamma, zeta, Lambert W and Bessel functions), `simplify` (exact values at integers and half-integers, `zeta` of even integers, `digamma` of integers),
  `differentiate`, `integrate` (Gaussians come out as `erf`), `series` (including the Lambert W series) and `limit`. The constants `euler-gamma` and the imaginary unit `i` are new. A set of distributions
  (`normal`, `uniform`, `exponential`, `gamma`, `chi-square`, `cauchy`, `poisson`, `binomial`, `bernoulli`, `geometric`) has `distribution-pdf`, `distribution-cdf`, `distribution-mean`, `distribution-variance`,
  `moment-generating-function`, `characteristic-function`, `distribution-moment`, `expectation` and `probability`, all symbolic in the parameters and checked against `pnorm`, `ppois` and the other numeric
  functions and against numerical integration.

* **Transforms and identity rules** (phase S5 of `docs/design/symbolic.md`, plus a first use of the rewrite engine inside the algebra). `full-simplify` applies a rule list written with the S1 engine
  (`*identity-rules*`: `exp(a) exp(b) = exp(a+b)`, `sin^2 + cos^2 = 1`, `1 - sin^2 = cos^2`, `cosh^2 - sinh^2 = 1`, parity of `sin`, `tan`, `cos`) to the expression as it is, expanded and over a common
  denominator, and keeps the smallest; `wronskian` uses it, so the Wronskian of `sin` and `cos` is `-1`. New `laplace-transform` and `inverse-laplace-transform` (table, powers of `t` by differentiating in
  `s`, partial fractions with damped trigonometric and hyperbolic terms), `z-transform` and `inverse-z-transform`, `generating-function`, and `fourier-transform` / `inverse-fourier-transform` for the
  Gaussian, `exp(-a abs t)` and `1/(t^2 + a^2)` pairs in Mathematica's convention. Forward transforms are tested against numerical integration, generating functions against the series of the result.

* **Equation solving** (phase S4 of `docs/design/symbolic.md`). `solve` returns the solutions of an equation or a system as alists: polynomials in one unknown by factoring over the integers and
  the quadratic formula (symbolic coefficients allowed), rational functions, inversion of `exp`, `log`, `sqrt`, `sin`, `cos`, `tan`, `atan`, and systems through a new `groebner-basis` (Buchberger,
  lexicographic) solved from the last variable up, with free variables left as parameters; every solution is checked against the original equations, so roots introduced by squaring are dropped.
  `eliminate`, `roots` (numeric for irreducible factors of degree 3 or more) and `find-root` (Newton, or bisection on a bracket) come with it. `dsolve` solves linear ODEs with constant coefficients of
  any order (repeated and complex roots, forcing by undetermined coefficients with resonance), first-order linear equations with variable coefficients and separable equations, with initial conditions
  (`y' = -x y^2, y(0) = 1` gives `2/(2 + x^2)`); `rsolve` does linear recurrences with constant coefficients (Fibonacci gives Binet's formula) and `recurrence-table` tabulates them. Every ODE and
  recurrence solution is verified numerically against its equation before it is returned.

* **Tab completes file names in commands.** A command argument of type `pathname` completes file names with Tab, typed after the
  command (`:Compile Pascal ~/src/li`) or in answer to its prompt; `:completion` in an argument spec gives another type or function.
  The commands that take a file now declare `pathname` (the language toolkits' compile and load commands, `:Save World`, `:Files`,
  `:Export Docs`, `:Notebook`, the notebook export commands, the Statice dump commands, the ZIL commands); `:Edit` completes files and symbols.
  A `pathname` argument is the rest of the line when last (spaces allowed), else one word or a quoted string, so a file can now be
  followed by another argument without quotes (`:Export Notebook notes.md pdf`). `~/` is expanded.

* **The Listener highlights matching parentheses.** With the cursor just after a `)` or on a `(`, the input line shows the pair
  the way the editor does, across continuation lines. The matching itself is now `string-paren-match-offsets`, shared by both.

* **More than one Listener or Editor.** F9 then Control and a letter always opens a new window of that activity, as Genera's c-SELECT did:
  F9 C-l a second Listener ("Listener 2"), F9 C-e a second Editor. Plain F9 and the letter still selects the most recent one, then cycles.
  New `wm-select-new-activity` and `make-editor-window`; an activity whose window cannot be made from the key says so.

* **Calculus for the symbolic layer** (phase S3 of `docs/design/symbolic.md`). `series` expands an expression about a point (or `infinity`) as Mathematica's `SeriesData`, with Laurent and Puiseux
  terms (`1/x`, `sqrt x`) and symbolic coefficients; `series-normal`, `series-coefficient` and `residue` read it. `limit` decides limits by series, then by infinity arithmetic and L'Hopital's rule, with
  one-sided limits and `infinity`: `sin x / x`, `x log x`, `(1 + 1/x)^x`, `x^x`, `cos(x)^(1/x^2)` and `sqrt(x^2+x) - x` all come out right, and a limit that does not exist is `indeterminate`.
  `symbolic-sum` and `symbolic-product` give closed forms (Faulhaber, polynomial times geometric, telescoping rational terms, the p-series with `pi^2/6`, the exponential series, and limits of finite
  forms for infinite sums). `integrate` now also does rational functions by partial fractions, `log`, `atan`, `asin`, `acos`, `sinh`, `cosh`, `tan`, `tanh`, powers of `sin`, `cos` and `tan`, square roots of quadratics,
  `exp` times `sin` or `cos`, integration by parts and u-substitution; each antiderivative found by the new methods is verified by differentiation, so an integral with no elementary antiderivative
  (`sin(x^2)`) is still an error. `definite-integral` accepts `infinity` bounds. New `gradient`, `divergence`, `curl`, `laplacian`, `jacobian`, `hessian` and `wronskian`. `simplify`, `differentiate` and
  `evaluate-expr` know `atan`, `asin`, `acos`, `sinh`, `cosh`, `tanh` and `factorial`, and `sin`, `cos` and `tan` are exact at multiples of `pi/6` and `pi/4`.

* **Polynomial algebra and factorisation** (phase S2 of `docs/design/symbolic.md`). New `lisp/math/82-polynomial.lisp` and `83-factor.lisp`. Expressions are converted to sparse exact
  multivariate polynomials over any "variables" (symbols, or calls such as `(sin x)`): `poly-variables`, `poly-coefficient`, `poly-coefficient-list`, `poly-exponent`, `collect-terms`,
  `poly-quotient`, `poly-remainder`, `polynomial-gcd`, `polynomial-lcm` (any number of variables, symbolic coefficients), `poly-resultant`, `poly-discriminant`, and the rational-function
  functions `together` and `cancel`. `factor` factors over the integers (factorisation modulo a prime, Hensel lifting, Zassenhaus recombination; several variables by Kronecker substitution),
  `factor-square-free` stops at the squarefree parts, and `apart` gives partial fractions of a rational function of one variable. `x^4+4`, `x^12-1`, the degree-8 minimal polynomial of
  sqrt2+sqrt3+sqrt5 (irreducible, yet reducible modulo every prime), `x^4-y^4` and `x^3+y^3+1-3xy` all factor correctly; `x^105-1` splits into its eight cyclotomic factors in under 0.2 s.
  `*factor-max-degree*` caps the Kronecker image; beyond it the polynomial is returned unfactored.

* **Pattern matching and rewrite rules for the symbolic layer** (phase S1 of `docs/design/symbolic.md`, a Mathematica-inspired extension of `lisp/math/80-symbolic.lisp`).
  New `lisp/math/81-rewrite.lisp`: `pattern-match` with `?x` / `??x` / `?_` variables, `(:test ..)`, `(:and ..)`, `(:or ..)`, `(:not ..)`, head variables, and flat/orderless
  matching for `+ * and or` (`set-expr-attributes`); `make-rule` with `:when` guards and `(:call fn)` right-hand sides; `replace-all`, `replace-repeated` (with `:normalize`, e.g. `#'simplify`),
  `defrules` / `apply-rules`; and the queries `expr-cases`, `expr-count`, `expr-free-p`, `expr-match-p`, `expr-position`. Later phases (multivariate polynomials, limits, `solve`, `dsolve`,
  transforms) are laid out in the design document.

* **Notebook exports never hide code.** In the HTML export a code line longer than the 46em column ran off to the right, behind a scrollbar macOS hides, and was cut off
  when the page was printed; code cells now wrap (`white-space:pre-wrap`; copied text keeps the original lines), notebook pages are wider (60em), and in print results wrap too.
  The PDF export, which wrapped long lines at exactly 86 characters and so could split a symbol such as `df-col` in two, now breaks after a space where it can.
  In PDFs (notebooks and the manual), text after a picture whose scaled height was not a whole number of points was positioned at a fraction such as `7509/19`, which PDF
  readers reject, so those lines were piled up, overlapping, at the foot of the page; positions are now whole points.

* **Plot fixes found by a notebook analysis.** Faceted histograms and densities with free x scales (`facet-wrap ... :scales :free` or `:free-x`) were binned over the range of all
  the panels' data, so a panel with a narrow range got one or two wide bars; they are now binned per panel, as in ggplot2 (fixed scales still share their bins). `run-notebook` saved
  `graph-*` results (`graph-pca`, `graph-histogram`, `graph-boxplot`, ... every `graph-*` function) as their text plots, because without a terminal that shows images a graph is
  printed as text; it now binds `*graphs-as-pictures*` so they are saved and exported as PNGs, like ggplots. New `gg-default-size` sets the size of every later plot without a
  `gg-size` of its own (the analogue of R's `fig.width`/`fig.height`); `gg-size` on its own, outside a plot, had silently done nothing. A notebook run from the top restores it afterwards.

* **Bigger grammar-of-graphics plots on screen.** `gg-render` (what the Listener and notebooks show) used to produce a fixed 640 x 420 pixel picture whatever the terminal's cell size,
  so on high-resolution terminals it came out far smaller than `graph-pca` and the other `graph-*` plots. With no `:width`/`:height`/`:scale` it now enlarges the plot (lines, points and text
  with it, via `gg-raster :scale`) to about `*gg-screen-cols*` (76) terminal cells wide, never past 1600 x 1000 pixels. `:scale` is new on `gg-render` and `ggsave`; explicit sizes and `ggsave`
  keep their exact pixel size. The default theme text size is now 15 (was 11), so axis numbers, titles and legends read comfortably at the larger size.

* **Better text on plots.** Text in grammar-of-graphics PNGs is now drawn from Liberation Sans outlines (`lisp/math/75-gg-font.lisp`, generated by `tools/gen-gg-font.py`),
  anti-aliased and proportionally spaced, instead of a scaled 5x8 bitmap font in fixed cells. Liberation Sans has Helvetica's metrics, so `gg-text-width` (now from glyph advances,
  with an optional BOLD argument) matches what the SVG's text takes and wrapped labels fit in both. `gc-text` takes `:angle`; the y axis title is turned to read upwards left of the axis (it
  used to sit horizontally above it), and `gg-wrap-text` wraps by pixel width. Titles are bold outlines, not doubled bitmaps. Characters beyond ASCII (Latin-1, Greek, − × ≤ ≥ and so on) draw correctly.
  The `graph-*` pictures of `75-graph.lisp` (titles, axis numbers, labels, legends) use the same outline text, sized by the terminal's cell height and aligned by real text width.

* **New manual: Data Frames, Plotting, and Data Analysis (`:doc data-analysis-manual`).** The data frame, plotting and data-analysis material moved out of the
  Mathematics and Statistics manual into a manual of its own: data frames (CSV, TSV, xlsx, built-in datasets, `sqldf`, reshaping and per-group functions),
  distances, ordination and clustering, text, pixel and ggplot2-style plots, and the data-analysis walkthrough. `math-manual` keeps numbers, random numbers, linear algebra,
  descriptive statistics, tests, models, optimization, symbolic mathematics and XLISP-STAT, with a pointer to the new manual; the User's Guide and Window System manual link to both.

* **From running the NLR analysis on the real spreadsheet.** `wilcoxon-signed-rank` takes `:exact nil` (R's `exact = FALSE`), as `mann-whitney` already did; without it a
  screen of small tie-free samples gave exact p-values that differ from R's approximate ones (SAA: 0.0005 against 0.0012). Discrete x-axis labels that are wider than their slot
  are wrapped (and the axis grows) instead of running into the next label. The notebook reproduces all 38 numbers quoted in the Rmd's interpretation text.

* **The grammar of graphics has its own package, `GG`** (`lisp/math/76-79-gg-*.lisp`). Its internal helpers (`%gg-...`, structure accessors, scale and layout machinery) are in `GG`
  and no longer in the general namespace; the 86 public names (`ggplot`, `aes`, `geom-...`, `scale-...`, `facet-...`, `theme-...`, `labs`, `ggsave`, `gg-render`, `gg-volcano`,
  the `gc-...` canvas drawing calls, ...) are exported from `GG` and also imported into `COMMON-LISP`, so they work unqualified everywhere, in notebooks too. To reach an
  internal, write `gg::gg-build`. Its tests are in the `GG` package; a new test checks that every export is defined and that no internal leaked into `CL`.

* **Grognard: officers advance with their men.** When the units on a square advance into ground they won, an officer or
  hero left there with no one else (Morgan, Aldric, Uzgar...) now goes with them instead of standing alone to be picked off,
  for the computer as well as for you (`grog-advance`). Test `grognard-officers-advance`.

* **Grognard: the map scrolls.** On a small screen (a phone) the map no longer shrinks out of sight or gets cut off: part of
  it shows, its squares big enough to read (in kitty and Ghostty no less than two rows high), and it scrolls by dragging it,
  with Shift+arrows, or with the `[◀]` `[▲]` `[▼]` `[▶]` buttons that appear beside it then. The view goes by itself to the
  chosen unit, the cursor, the target and each move the computer shows, but no longer snaps back while you look elsewhere.
  On the map a click now acts when the button (or finger) is let go, so a drag is never taken for a click.
  Test `grognard-small-screen`.

* **Grognard: Pickett's Charge.** A third battle, after the Python Grognard's: Gettysburg, 3 July 1863, ten turns of
  fifteen minutes. The cannonade first, the Confederate infantry held in the woods for two turns; then Pickett's, Pettigrew's
  and Trimble's brigades across the fields, over the fences along the Emmitsburg Road (a point to cross) and up to the stone
  wall and its Angle (a column, if every attacker comes over it), into canister (another) and the guns of the II Corps, with
  Union help arriving from turn 4. The Confederate guns, short of ammunition, fire every other turn once the infantry go. Its
  own bloodier combat table. The Confederates must finish 2 ahead: computer against computer the Union holds 27 games in 40.
  The engine gains `:edges`, walls and fences along the sides of squares, drawn on the map (in text, a bar at a square's west
  or east side) and named on the mouse line, with `grog-across-p` for hooks. Test `grognard-pickett`.

* **Grognard: look at any unit with a click.** A click (or a touch, or Enter on the cursor) on a square that isn't a move or an
  attack shows its unit's strengths beside the map, the enemy's included; a second click shows the next unit in the stack. Before,
  only hovering the mouse did, so a touch screen could not see enemy strengths. A planned attack now lists the defenders too.

* **Grognard: Nightspire, a fantasy battle.** The second scenario, after the Python Grognard's: the Alliance of men, elves and
  dwarves against the Witch-King's horde, twelve turns of dawn, day, dusk and night on an 18 by 12 map, from Aldermere over
  the Greywater to Nightspire, which can be attacked from only three squares. Heroes work like Morgan at Cowpens: they lead
  attacks from their square (a column), stiffen the square they defend, rally a worn unit of their people each turn, and their
  people lose heart if they fall. The Dark Host's sorcerers gather power for Bolt, Raise and Sheep, the last undone by Lady
  Elowen or the sorcerer's death. Elves move freely in Silverwood and dwarves in the Ironhills; the wyvern flies; at night only
  elves see past the next square. Computer against computer it is even (15 games in 30). New pictures for archers, heroes,
  wizards, trolls, wyverns, skeletons and sheep (with text characters); the engine gains the `:fly` movement class and a
  `:spot` hook; choosing a battle now opens it in its own style. Test `grognard-nightspire`.

* **Grognard waits for you.** A combat phase with nothing to attack no longer ends by itself: it says so and waits for `E` or
  `[End phase]`. Each move or attack of the computer's is drawn, described in the panel and waits for a key, a click or `[Continue]`
  (in a game the computer plays against itself too); moves out of the player's sight neither show nor wait. `[Faster]`/`[Slower]` are gone.

* **Grognard has its own package.** The wargame's engine, window and Cowpens scenario (`lisp/ui/87-grognard*.lisp`) are compiled in a package `GROGNARD`, so
  its few hundred internal names no longer sit in the general `CL` namespace (they had the prefix `gg-`, which also clashed in spirit with the grammar of graphics,
  and a bare `getf-p`). They are now `grog-...`, `gw-...` and `cowpens-...` inside `GROGNARD`. Exported for scenario authors and programs that play a battle:
  `grognard`, `define-grognard-scenario`, `make-grog-scenario`, `grog-find-scenario`, `grog-new-engine`, `grog-reachable`, `grog-move`, `grog-attackers-for`,
  `grog-supporters-for`, `grog-odds`, `grog-resolve`, `grog-advance`, `grog-end-phase`, `grog-make-ai`, `grog-play-out` (use `grognard:` or `(use-package :grognard)`).
  The Games menu entry and `:games grognard` are unchanged. Its tests moved to `tests/lisp/grognard-tests.lisp`, in the same package.
* **`gg-volcano`** (`lisp/math/79-gg-volcano.lisp`): volcano plot of a results table (effect, p, optional FDR and label columns), with p and FDR threshold lines,
  direction colours, big points for FDR passes and repelled labels; returns a plot that `gg+` can extend. Taken from the NLR notebook port.

* **Fixes from porting a real analysis to a notebook.** Plots: long titles, axis titles and facet labels wrap instead of being cut off; `guides` switches a
  legend off; `gg-size` sets a plot's size (shown, saved, exported); a layer of numbers on a text axis (a label at x = 1.5 for a bar plot) is positioned
  instead of dropped. Notebooks: inline expressions are evaluated in order during Run All (a failed one is retried at the end, keeping the good ones), long
  errors are cut short, and a picture result has no `=> ` beside it.

* **Notebooks as reports.** Cell options on a code fence (`lisp echo=false results=hide`): `echo=false` leaves the code out of the HTML and PDF
  exports, `results=hide` the printed result (pictures stay), `results=asis` treats what the cell prints as Markdown, `output=false` hides all of
  the result, `include=false` code and result, `eval=false` stops the cell from running (also in Run All). **Inline expressions**: in commentary, a
  code span `` `r expr` `` is replaced, when shown and exported, by the value of the Lisp expression, worked out after cells run (`nb-update-inline`);
  the file keeps the expressions; errors show `[error: ...]`. **`df->markdown`** (data frame to Markdown table: digits, names, formats, caption) and
  **`format-number`** (`4.3e-05` style). **`run-notebook`** runs a notebook file without a window or terminal: all cells, inline values, save, export
  html/pdf (`neogenera --no-toplevel --eval '(exit (if (run-notebook "r.md" :export (list "html" "pdf")) 0 1))'`; also `:run-notebook`). The Markdown
  table reader now understands an escaped bar `\|` in a cell. New file `lisp/notebook/30-nb-batch.lisp`, tests `tests/lisp/notebook-report-tests.lisp`,
  notebook manual section "Reports".

* **A grammar of graphics** (`lisp/math/76-gg-canvas.lisp` ... `79-gg-render.lisp`), modelled on ggplot2. `(ggplot df (aes :x "a" :y "b" :colour "g")
  (geom-point) (geom-smooth) (facet-wrap "h") (labs :title "T"))` builds a plot value; nothing is drawn until it is shown, so plots can be
  kept and extended with `gg+`. Layers: point, jitter, line, path, col, bar, histogram, density, boxplot, errorbar, smooth (least squares with
  a confidence band), hline/vline/abline, text, text-repel (labels kept off each other and the points), segment, tile, ribbon, area, and
  `stat-summary` (mean with SE/SD/CI as bars, error bars, points or point ranges); statistics count, bin, density, smooth, boxplot, summary;
  positions identity, stack, dodge, jitter. Scales: continuous and discrete x/y (log10, log2, sqrt, reverse, limits, breaks, labels), colour and fill
  (manual, discrete, gradient, diverging gradient, viridis), size and shape; `facet-wrap` and `facet-grid` with fixed or free scales; `labs`,
  five themes and `theme`; merged legends, colour bars. The layout is drawn once into a display list that two renderers replay, to pixels
  (the terminal, notebooks, PNG) and to SVG (`ggsave "plot.svg" p`), so the two agree. A plot returned to the Listener or a notebook cell shows
  as an image. Statistics are checked against R's numbers for mtcars and ToothGrowth. Not done: rotated text, `coord_flip`, loess, violins,
  mapped alpha. Tests `tests/lisp/gg-tests.lisp`, manual section "Grammar of graphics".
* **Data frame verbs for screens and reshaping** (`lisp/math/63-wrangle.lisp`): `df-pivot-longer`, `df-pivot-wider`, `df-group-modify` (one
  function per group, results bound), `df-group-transform`, `df-bind-rows`, `df-from-rows`, `df-set-column`, `df-rename`, `df-drop`,
  `df-distinct`, `coalesce`; `df-join` accepts several key columns. Tests `tests/lisp/wrangle-tests.lisp`.
* **Rank tests and `p-adjust` as R's.** `mann-whitney`, `wilcoxon-signed-rank` and `cor-test` take `:ignore-nil`; the signed rank test now uses the
  normal approximation (as R) when there are zero differences, not the exact distribution; `cor-test` of a constant variable or fewer than three
  pairs returns NIL estimate and p-value (R's NA) instead of dividing by zero, and a perfect correlation has p = 0; `p-adjust` leaves NIL (NA) p-values
  out of the count and returns them as NIL. Checked against R (`wilcox.test` of airquality Ozone, May vs August: W = 127.5, p = 0.0001208).

* **Optimizers, regression diagnostics and an XLISP-STAT compatibility package** (from reading Tierney's *Lisp-Stat*).
  `lisp/math/35-optimize.lisp`: `numgrad`, `numhess`, `newtonmax` (Newton with a safeguarded Cholesky direction and backtracking; analytic
  gradient/Hessian optional; `:return-derivs`) and `nelmeadmax` (Nelder-Mead; also starts from a simplex). `lm` gains `:weights` and
  `:included`; new `lm-refit`, `lm-exclude`, `lm-leverages`, `lm-studentized-residuals`, `lm-externally-studentized-residuals`,
  `lm-cooks-distances` and `lm-diagnostics` (a data frame), checked against an independent numpy implementation. `lisp/math/90-xlispstat.lisp`:
  the package `XLISP-STAT` (nickname `XLS`, listener command Set Lisp Context XLisp-Stat) with vectorized arithmetic on lists, vectors, matrices
  and arrays, the data idioms (`iseq rseq repeat select which if-else order rank def ...`), the distribution functions including new Cauchy and
  `bivnorm-cdf`, matrix functions, `regression-model` with `send` messages, and static plots; Tierney's chapter 12 runs unchanged. Tests
  `optimize-tests`, `regression-diag-tests`, `xlispstat-tests`. Not done: prototype objects (`defproto`), interactive/linked/spinning plots,
  menus and dialogs, `nreg-model`, `bayes-model`.
* **`read-xlsx`: Excel workbooks into data frames.** `(read-xlsx "data.xlsx")` reads the first sheet; `:sheet` takes a number or a name,
  `:start-row`/`:end-row` (Excel row numbers, inclusive) and `:start-column`/`:end-column` (numbers or letters) pick out one table when a
  sheet holds several, and `:header nil` gives `V1`, `V2`, ... names. `(xlsx-sheet-names path)` lists the sheets. Numbers, text, shared and
  inline strings, booleans, errors and formulas' cached values are understood; empty cells are `NIL`. Self-contained: a ZIP directory
  reader, a complete inflate (stored, fixed and dynamic Huffman) and an XML scanner, in `lisp/math/61-xlsx.lisp`. Tests
  `tests/lisp/xlsx-tests.lisp` with fixtures `tests/data/{tiny,handmade}.xlsx` (regenerate with `make_xlsx_fixtures.py`). Not done: `.xls`,
  date formatting (dates are Excel day numbers), password-protected or ZIP64 files.

* **`sqldf`: SQL queries on data frames,** as R's sqldf package does. `(sqldf "SELECT * FROM iris WHERE Species = 'virginica' AND
  Petal.Length < 5")` returns a new data frame; a table in `FROM` is a variable holding a data frame (any case), a `:tables` entry, a `WITH`
  name or a built-in dataset. SQLite's dialect: joins (`INNER`, `LEFT`, `CROSS`, comma; `ON` and `USING`, equality joins hashed), `WHERE`,
  `GROUP BY`/`HAVING` with `COUNT SUM TOTAL AVG MIN MAX GROUP_CONCAT MEDIAN STDDEV VARIANCE`, `ORDER BY` names/aliases/positions with
  `NULLS FIRST/LAST`, `LIMIT/OFFSET`, `DISTINCT`, `UNION/INTERSECT/EXCEPT`, `WITH`, subqueries (uncorrelated) in `FROM`/`IN`/`EXISTS`/value
  position, `CASE`, `CAST`, `LIKE`, `BETWEEN`, three-valued NULL logic and about 40 scalar functions. Dotted column names
  (`Petal.Length`) work unquoted. Expressions are compiled to closures, so a 100,000-row group-by or join takes about a tenth of a
  second. New file `lisp/math/62-sqldf.lisp`, tests `tests/lisp/sqldf-tests.lisp`, manual section "SQL queries" under Data frames.

* **Distances, principal coordinates and hierarchical clustering.** `(distance-matrix iris :method :bray-curtis)` gives the matrix of
  distances between the rows of a data frame or matrix: Euclidean, Manhattan, maximum, Canberra, Bray-Curtis, Jaccard (presence/absence),
  one minus the correlation, or a function of two vectors; rows with a missing value are left out. Given DNA sequences it is the bio
  toolkit's evolutionary distance as before (that function is now `%sequence-distance-matrix`), and its named `dmatrix` is accepted by
  `hclust`, `pcoa` and `permanova`. `pcoa` is principal coordinate analysis (classical scaling): a PCA structure too, so `plot-pcoa` and
  `graph-pcoa` draw it like the PCA plots, axes `PCoA1 (80.6%)`, with the PERMANOVA run on the distances analysed; negative eigenvalues
  of non-Euclidean distances are kept and reported. `hclust` joins clusters with single, complete, average (UPGMA) or Ward (`ward.D2`)
  linkage; `cut-tree` cuts the tree by `:k` or `:height`, numbering groups as R's `cutree`; `plot-dendrogram` draws it on its side in
  box characters and `graph-dendrogram` upright in pixels, `:k` marking the cut and colouring the groups. Iris with average linkage
  splits 50/64/36, as in R. New file `lisp/math/67-distance.lisp`, tests `tests/lisp/cluster-tests.lisp`, manual section
  "Distances, ordination and clustering".

* **`eigen-symmetric` by Householder and QL.** Cyclic Jacobi rotations on a generic matrix took 157 s for a 150 x 150 matrix (what PCoA
  of iris needs); Householder tridiagonalisation and the implicit QL algorithm on typed float arrays take 0.15 s. Each eigenvector is
  now returned with its largest component positive.

* **Notebook window.** `:notebook [file.md]` (or F9 N) opens a notebook: cells one under another, the active one edited in place
  with the normal editor (Lisp mode, undo, search), the rest drawn as text. Lisp cells run with output captured under the cell:
  printed text, then each value as a clickable presentation; errors show in the cell instead of the debugger. Results are saved
  with the notebook and come back marked `(saved)`; changing a cell and re-running it marks the results below it `(stale)`;
  `C-c C-r` runs everything in a fresh package. Keys, all in `*notebook-map*`: Shift-Return run and advance, Ctrl-Return /
  `C-c C-c` / `C-M-x` / `C-x C-e` run and stay, Meta-Return run and add a cell, `C-c C-n/p/a/b/d/y/t/g/l/o` navigate, insert,
  delete, undelete, switch code/commentary, set language, clear; `C-x C-s` saves. Cells can be Lisp, C, Pascal or Prolog (`C-c C-g` sets the language): a C or Pascal cell is compiled into
  the same world as the cells before it and its `main` / program is run, so one cell can define functions and the next call them;
  a Prolog cell consults its clauses and runs its `?-` queries, listing the answers. Values in results are clickable (left: the
  default action, such as a table for a data frame; right: a menu).
  File `lisp/notebook/10-nb-window.lisp`, tests `notebook-window-*`; `draw-view` gained `*draw-view-mode-line*`.
  Commentary cells are shown rendered (headings, lists, code, tables, wrapped), `C-c C-e` adds one directly, and a key-hint line
  and `C-c ?` (a key list) make the keys discoverable. `(cell-value 3)` / `(cell-values 3)` give a later cell the value(s) of the
  earlier cell headed `[3]`.

* **`table` and `df-typical`.** `(table iris "Species")` counts how often each value of a column occurs, like R's `table`, and returns
  a data frame with the values and a `Freq` column; `table` also takes a list or vector (`(table '(a b a c))`), `:sort :count` orders by
  decreasing count and `:sort nil` by first appearance (the default sorts by value, numbers first, as R does), and `:missing t` adds a row
  counting the missing values. `df-table` is the same for a data frame. `(df-typical d)` finds the most typical case: the row nearest the
  median of every numeric column (or of `:columns`), each scaled by its median absolute deviation, with `:n` for the nearest several and
  a `distance` column giving how far each lies from the medians.

* **p-values on box plots and PCA plots.** `plot-boxplot` and `graph-boxplot` with two or more groups show the p-value of a test that
  the groups differ: Mann-Whitney for two, one-way ANOVA for more (`Mann-Whitney U = 2312, p < 0.001`, `ANOVA F(2, 147) = 49.16, p < 0.001`),
  as a last line of the text plot and written at the top right of the picture. `plot-pca` and `graph-pca` with `:color-by` show the p-value
  of a PERMANOVA of the groups (`PERMANOVA F = 191.30, R2 = 0.72, p = 0.001`). `:p-value nil` leaves it out, a test result can be given
  to show that one, `graph-test` returns the test a picture shows, and the PCA plots take `:permutations` (999) and `:seed` (1, so the
  p-value is the same every time). New `permanova` (`lisp/math/40-tests.lisp`): a permutational multivariate analysis of variance of
  groups in a data matrix (Euclidean distances) or in a matrix of distances, returning an `htest` with the pseudo-F, R2 and the
  permutation p-value; with one variable and two groups its F is that of a one-way ANOVA. The graph canvas gained a note at the top
  right. `plot-boxplot` now leaves missing values out, as `graph-boxplot` does.

* **`df-subsetter`, `define-df-subset`, `df-levels`.** `(define-df-subset species iris "Species")` defines a function `species` that, given a
  value, returns the rows of the data frame that have it, given several the rows with any of them, and given none the list of the values
  of the column; `df-subsetter` makes such a function without naming it and `df-levels` lists a column's different values. The manual's
  walkthrough uses it instead of a hand-written `species` and `*species*`.

* **Principal component analysis: `pca`, `plot-pca`, `graph-pca`.** `(pca data)` standardises (or with `:scale nil` only centres) the
  numeric columns of a data frame, or the columns of a matrix, and returns a structure with the variance of each component
  (`pca-eigenvalues`, `pca-explained`), the loadings (`pca-loadings`) and the scores (`pca-scores`); it prints as a summary table.
  Rows with missing values are left out; the sign of a component makes its largest loading positive. `plot-pca` (text, a mark per
  group and a key) and `graph-pca` (a picture, a colour per group and a legend drawn into it, lines through zero) plot two components
  against each other with the share of the variance on the axes; `:color-by` is a column name (such as `"Species"`, matched ignoring
  case) or a sequence with a value for every row, and the data may be a frame, a matrix or the result of `pca`. The graph
  canvas gained a legend. `lisp/math/68-pca.lisp`, tests `pca-*`, `plot-pca-text`, `graph-pca-picture`.

* **`graph-boxplot`.** Box plots drawn as pictures, upright and side by side as box plots usually are (the text `plot-boxplot` keeps its
  horizontal layout and is what `graph-boxplot` prints as where images are not shown): a box from the first to the third quartile with
  a line at the median, whiskers to the furthest data within 1.5 times the interquartile range, the points beyond as dots, and the names
  of the groups under their boxes. `:whisker` sets the 1.5 (`nil`: whiskers to the extremes, as the text plot), `:labels`, `:title`,
  `:xlabel`, `:ylabel`, `:colors`, `:width` and `:height` as for the other graphs.

* **Graph labels are part of the picture.** `graph-scatter`, `graph-line`, `graph-function`, `graph-histogram` and `graph-heatmap`
  now draw their title, the numbers of the axes and the axis labels into the margins of the image itself, with a built-in bitmap
  font (`image-text`, `lisp/ui/05-graphics.lisp`), instead of printing them as text around it. A graph is one self-contained
  picture, so notebooks save it whole and the HTML and PDF exports no longer lose or misplace the x axis and the labels (they were
  text lines that had to be lined up with the picture). `graph-cols`/`graph-rows` are now the size of the whole picture;
  `graph-pcols`/`graph-prows` that of the plot. PDF export also wraps long lines of code.

* **Notebook graphics survive saving, reloading and export.** A picture in a result (`graph-histogram`, `draw-image` ...) was lost
  when a notebook was saved (the file got the placeholder characters of the picture). Now each picture is written as a PNG beside
  the notebook (`demo.md` -> `demo_files/img-....png`, found again by its pixels, stale ones deleted on save), the saved result keeps
  a `![](demo_files/....png#row/rows/cols)` line for every row of it with the text beside the row, and opening the notebook reads
  them back. HTML export embeds the picture in the page and PDF export embeds it as an image (`write-pdf` can now place pictures,
  with text beside their rows). New `lisp/notebook/02-nb-png.lisp`: a PNG writer and reader in Lisp (fixed-Huffman deflate with run
  matching, so flat graphs are a few KB; reads its own files and uncompressed PNGs) and base64; `03-nb-figures.lisp`: the markers.

* **Named notebook cells.** `C-c C-s` names a code cell (the header shows `name: totals`); the name is saved as an attribute of the
  cell's fence (`name=totals`). `(cell-value :totals)` (or `"totals"`) gives a later cell the value of the named cell however the
  cells are moved or re-run, and a named cell that has not run in this session is run first, with the cells it uses, so a reloaded
  notebook works from any cell. A self-reference or a cycle, an unknown name and a duplicated name are errors in the cell.

* **Forth, FORTRAN, Oberon and assembler notebook cells run.** All eight notebook languages now work like Lisp cells, with no whole
  program needed. A Forth cell is interpreted in the Forth world (its words and stack persist; the stack is shown). A FORTRAN cell
  has its program units compiled and its remaining statements run as a program, a final expression printed, and statements from
  the left margin are moved into fixed format. An Oberon cell that is not a whole `MODULE` becomes a generated module (a writer `W`
  is ready, the declarations of the cells above are in front) and a final expression is written out whatever its type. An assembler
  cell is `defasm` Lisp source, run as Lisp. `lisp/notebook/15-nb-languages.lisp`; the splitting is in `05-nb-source.lisp`.

* **Notebook files and export.** `C-x C-f` in a notebook opens a notebook file in its own window (before, the editor's find-file
  put the whole file in the current cell); `C-x C-w` saves under another name, and the editor commands that would swap a cell's
  buffer (`C-x b`, `C-x k`, ...) are refused. `M-x open-as-notebook` opens the file of a plain editor buffer as a notebook. Export
  (`C-c C-w`) is in the key hint line and `C-c ?`, and a never-saved notebook asks for a file name instead of refusing.

* **C and Pascal notebook cells work like Lisp cells.** No whole program is needed. A C cell is taken apart
  (`lisp/notebook/05-nb-source.lisp`): definitions are compiled, other statements run in order through `c-eval`, and the value
  of a final expression is shown (`int addtwo(int x) { return x + 2; }` then `addtwo(5);` gives `=> 7`; variables and functions
  persist between cells, and `cell-value` sees the value). A Pascal cell that is not a whole program is the declarations plus
  statements (or a `begin..end.` block) of a generated program, with the declarations of the Pascal cells above it in front, and
  a final expression shows its value. Prolog cells already worked this way.

* **Notebook tangle, export and manual.** `C-c C-w` in a notebook (or `:export-notebook FILE FORMAT`) writes the notebook as a
  standalone `html` page or a `pdf`, or *tangles* it: the code cells of one language (`lisp`, `c`, `pascal`, `prolog`, `forth`,
  `fortran`, `oberon`, `asm`) become a source file with the commentary as comments; a cell fenced with `no-tangle` is left out.
  `tangle-notebook`, `export-notebook`, `notebook->html`, `notebook->pdf`. New manual chapter `notebook-manual`
  (`:doc notebook-manual`) and an example notebook `examples/notebooks/demo.md`. Files `lisp/notebook/20-nb-export.lisp`,
  `docs/manual/notebook-manual.md`.

* **Modified keys.** The terminal layer now decodes xterm's modifyOtherKeys form (`ESC [ 27 ; mods ; code ~`, which Ghostty
  sends for Shift-, Ctrl- and Meta-Return) and the kitty keyboard protocol (`ESC [ code ; mods u`) into keys with their
  modifiers; replies to key-mode queries are no longer mistaken for keys. A new `kitty-keys` setting (`:set kitty-keys on`,
  off by default) asks terminals that support the protocol (kitty, Ghostty, WezTerm, iTerm2, foot) to report modified keys
  distinctly, so Shift-Return, Ctrl-Return and Meta-Return can differ; the mode is popped again on exit. Tests
  `terminal-modified-keys`.

* **Notebook file format.** `lisp/notebook/00-nb-format.lisp` reads and writes notebooks as ordinary Markdown: fenced blocks
  in a notebook language (`lisp`, `c`, `pascal`, `prolog`, `forth`, `fortran`, `oberon`, `asm`) are code cells, an `output`
  fence after one holds its saved result, and everything else is commentary. `parse-notebook`, `notebook-string`,
  `read-notebook`, `write-notebook`. Tests `notebook-*`.

* **Grognard.** A strategy battle game in the `:Games` menu, after the Python hex-and-counter engine Grognard but on squares:
  zones of control, stacking, roads, a combat results table with column shifts, artillery and defensive fire, retreats and
  advances, supply, reinforcements, fog of war and victory points. A computer player for either side (or both), two
  players at one screen, terrain and counters drawn as a picture in kitty and Ghostty and in coloured text elsewhere; counters
  in their side's colours, with NATO symbols or (`P`) pictures of soldiers, horses, cannon and the like.
  Battles are `define-grognard-scenario` forms with hook functions for their own rules; the first is Cowpens (1781).
  Files `lisp/ui/87-grognard*.lisp`, tests `grognard-engine` and `grognard-window`. The game framework gains
  `game-pixel-budget`.

* **Forth benchmarks.** `bench/compare/forth/` has the five kernels (fib, sieve, nbody, mandel, matmul) in ANS Forth, run with
  `run-all.sh neogenera forth`; results agree with the other languages at equal sizes. Forth uses its own smaller sizes (16 MB world). Two
  Forth loops are also in `bench/bench.lisp`. `F@`/`F!` now convert IEEE doubles with integer arithmetic instead of exact rationals (about 2x faster float code).

* **The Forth Tool Kit.** ANS Forth (ANS X3.215-1994, the standard supplied as `dpans94.pdf`) as a threaded-code machine in Lisp: the Core and
  Core Extension word sets and the Block, Double-Number, Exception, Facility, File-Access, Floating-Point, Locals, Memory-Allocation,
  Programming-Tools, Search-Order and String word sets with their extensions (every word name in the standard is defined; only
  the assembler words `CODE`, `;CODE` and `ASSEMBLER` are stubs). 32-bit cells, byte-addressed data space, floored division, loops
  with the standard's crossing rule, `CREATE ... DOES>` with several `DOES>`, locals (`LOCALS|` and `{: :}`), `VALUE`/`TO`, `MARKER`, `CATCH`/`THROW`
  with the standard codes, input from the terminal, strings, files (nested `INCLUDED` with file and line in errors) and blocks,
  exact IEEE conversion for `F@ SF@ DF@`, `REPRESENT` and `F. FS. FE.`. `:Forth` enters the interactive loop (`ok`/`compiled`); `forth:eval`,
  `forth:define`, `forth:call` and the word `LISP-EVAL` connect Forth and Lisp. Forth mode in the editor (`.fs`, `.fth`, `.4th`, `.forth`,
  `.fb`): colouring, indentation, interpreting the definition, region or buffer, stack display, `SEE` and completion. Files `lisp/forth/`, manual `:doc forth-manual`,
  design `docs/design/forth.md`, tests `tests/lisp/forth-tests.lisp` (every word set), the Forth-level suite `tests/forth/core-tests.fth` (about 530
  checks) and `fuzz-forth`, programs `examples/forth/` and `examples/21-forth.lisp`.

* **`ROUND32` instruction.** A flonum rounded to single precision (`(double)(float)x`), in the interpreter, the aarch64 and x86-64 native code (a typed float
  instruction: it takes and leaves an unboxed double) and the x86-64 emulator; the compiler emits it for `%round32` on a double (checked first when its type is
  unknown), `defasm` has it as `(round32)`. The Oberon toolkit's `REAL` arithmetic uses it after every operation: the Oberon `mandel` benchmark
  (2900) goes from 66 s to 5.8 s, `nbody` from 44 s to 7.4 s, `matmul` from 21 s to 5.5 s, with identical results. No overflow check: a result too large for a
  `REAL` becomes an infinity. Test `vm-round32-instruction`.

* **Oberon benchmarks.** `bench/compare/oberon/` has the five kernels (fib, sieve, nbody, mandel, matmul) in Oberon-07, run by `run-all.sh neogenera oberon`; sizes in
  `sizes.txt`. `fib`, `sieve` and `matmul` agree with the other languages; `nbody` and `mandel` use Oberon's single-precision `REAL` and so differ in the later digits.

* **The Oberon Tool Kit.** Oberon-07 (Wirth's revised Oberon) compiled into Lisp, after the Pascal Tool Kit and checked against Wirth's
  *Programming in Oberon*: all its examples run (`examples/oberon/`: the gcd, power and harmonic commands, the tables of powers of 2, fractions
  and primes, arrays, procedures, recursion, queens, postfix, the buffer in two implementations, the cross reference generator, files and
  texts, and the figures with handlers and messages) and the test suite compares their output with the tutorial's. Types are checked as the
  Report asks (no mixing of `INTEGER` and `REAL`, read-only structured parameters, export marks, type extension, `IS` and guards, type `CASE`),
  with the liberties the tutorial takes (an `INTEGER` constant for a `REAL`, `LONGINT`, `CAP`, `ELSE` in `CASE`). `INTEGER` wraps at 32 bits and
  `REAL` is a single, so Wirth's rounding examples give his results. The standard modules `Texts` (writers, readers, the scanner), `Files`,
  `Oberon` (`Log`, `Par`, `GetSelection`, `This`), `Math` and `Fonts` are DEFINITIONs in PIO's notation implemented in Lisp, and so can
  your own modules be. Commands are called as in the Oberon System (`:Oberon Call Pattern.Gcd 12 18 ~`, `oberon-call`): modules load on first
  use. Oberon mode in the editor (`.mod`, `.Mod`, `.ob`): colouring, indentation, motion, syntax errors, templates, completion, compiling and
  calling. Files `lisp/oberon/`, manual `:doc oberon-manual`, design `docs/design/oberon.md`, tests `tests/lisp/oberon-tests.lisp` and
  `fuzz-oberon`, example `examples/20-oberon.lisp`. PIO's misprints (about a dozen) are corrected in the examples and listed in the manual.

* **Data Frame Inspector.** `(inspect df)`, `:inspect df`, `inspect-dframe`, or a click on a data frame the Listener printed opens a spreadsheet view:
  the column names and row numbers stay in place while the cells scroll in both directions (wide frames scroll sideways), numbers right-aligned, missing
  values as `NA`; the status line shows the current cell in full and a summary of its column. Arrow/page/Home/End/`<`/`>` keys and the mouse move around;
  `s` or a click on a column name sorts (ascending, descending, original; missing values last); Return inspects a cell, `c` a column; `F9 T` selects it.
  `/` (or `C-s`, `C-r` upward) searches every cell, ignoring case and wrapping round, with `n`/`N` to repeat and the matches marked; `j` jumps to a row
  number (the frame's own, so it works after sorting) or to a column by name. Both prompt in the status line.
  The ordinary Inspector hands data frames to it. File `lisp/math/66-dframe-inspector.lisp`; tests `tests/lisp/dframe-inspector-tests.lisp`.

* **GC status.** Every collection is now timed. `gc-statistics` (counts, total and longest pause, heap use, recent GC load), `gc-history` (the last 64
  collections, newest first), `show-gc-status` and the `:Show GC Status` command; `room` prints the summary (`(room t)` adds the recent pauses); `time` reports
  the milliseconds spent in GC; Peek's Memory mode shows pauses, longest pause and recent load, updated every second. New primitives `%gc-stats`, `%gc-history`.

* **`read-csv`/`read-tsv`.** Text such as `2018-09` is no longer mistaken for a number (the numeric test is now a strict grammar); `N_A` is a missing value.

* **Missing values in statistics.** Every descriptive statistic (`mean`, `median`, `variance`, `std-dev`, `quantile`, `sum`, `minimum`, `maximum`, `mad`, `iqr`,
  `skewness`, `describe-data`, ...) takes `:ignore-nil t` to leave out NILs (R's `na.rm`); without it a NIL signals an error that says so. Two-variable functions drop
  incomplete pairs; `ranks` and `standardize` keep NIL in place; `describe-data` reports `:missing`.

* **Built-in datasets and a data-analysis walkthrough.** `iris`, `mtcars`, `airquality` and `toothgrowth` (values of R's `datasets` package, checked against R's
  published group means, SDs, correlations and model fits) are part of the world: `load-dataset`, `list-datasets`, `show-datasets`, `describe-dataset`, and the
  commands `:Show Datasets` and `:Describe Dataset`. The math manual has a new section, *Walkthrough: data analysis in Lisp* (loading, summaries by group,
  filtering, plots, tests with multiple-comparison correction, regression and logistic regression, missing values, a designed experiment, and writing your own
  correlation table, PCA and k-means). File `lisp/math/65-datasets.lisp`; tests `tests/lisp/dataset-tests.lisp`.

## 1.1.0 (2026-12-01)

* **Demonstrations Facility (new manual `:doc demonstrations-manual`).** `define-demonstration` (parameters, `:required-systems`, `:initializer`, `:instructions`,
  `:background-information`, `:legal-notice`, `:restrictions`), definition files `NAME.demo` found by pattern (`*demonstration-pathnames*`, `~/.neogenera/demos/`,
  `examples/demos/`) and loaded only when first named, `run-demonstration` (initializes first; `:show-instructions`, `:specify-options`, `:options`),
  `initialize-demonstration`, the summary/instructions/background/legal-notice functions, and the commands `:show demonstration names`, `:run demonstration`,
  `:initialize demonstration`, `:show demonstration summary|instructions|background information|legal notice`, with clickable names. The graphics demos and games are
  registered as demonstrations, and `examples/demos/` has one definition file per example (`example-hello`, `example-mandelbrot`, ...) using `load-example`.
  Files `lisp/tools/42-demonstrations.lisp`, `lisp/ui/66-demonstrations-ui.lisp`, `lisp/ui/88-window-demonstrations.lisp`; tests `tests/lisp/demonstration-tests.lisp`.

* **The stepper in the window Listener, breakpoints and single stepping.** `(step form)` / `:step FORM` in a window Listener now really pauses: it prints each call after an
  arrow (indented by depth, values after a left arrow) and takes Space/S into, N next, U up, X exit, Q quit, T type, G grind, E edit, B breakpoint (the Debugger, with
  `step-form`/`step-values`/`step-value` bound), ? help. `U` and `X` are new stepper decisions (the stepper binds `*stepping*` per stepped body). `(trace (name :step))`
  and `step-function-call` step a function from its first form. Breakpoints at function entry (`set-breakpoint`, `show-breakpoints`, `clear-breakpoint`,
  `clear-all-breakpoints`, `:single step` and the *Single step* restart, commands for all of them, a presentation command on function names, and editor commands
  `Set Function Breakpoint` etc.). Files `lisp/tools/45-breakpoints.lisp`, `lisp/ui/67-stepper-ui.lisp`, changes to `10-trace.lisp` and the Listener's key handler; tests
  `tests/lisp/stepper-tests.lisp`. Not provided: PC-level breakpoints and instruction single stepping.

* **The Metering Interface (new manual `:doc metering-manual`).** From the Genera *Program Development Utilities*: `meter-form` / `meter-thunk` run a
  form under one of four metering types -- `:function-call` and `:call-tree` (every call and return of the functions metered, with calls, inclusive
  and exclusive time) and `:statistical-function-call` / `:statistical-call-tree` (the profiler's samples) -- and keep a history of runs. By default the
  functions metered are the ones you defined (a snapshot of the system's functions is taken when the image is built, `NG-FINALIZE-IMAGE`);
  `:functions`, `:only-when-enabled` with `with-metering-enabled`, and `:runs` narrow it. Results are `formatting-table` tables of output fields
  (calls, inclusive/exclusive time; subfields total, %run, /run bar, avg, %root) that can be added, deleted, locked and set as defaults per type; call
  trees open and close by clicking markers (down/right/left-right arrow, dot) with Hide node, Hide all but path, Hoist/Dehoist, Show all descendants, Set
  indentation depth. Listener commands (`:meter form`, `:show/describe/delete/repeat metering run`, output-field commands, `:metering`) and a Metering window
  on F9 %. New files `lisp/tools/40-metering.lisp`, `lisp/ui/64-metering-ui.lisp`; tests `tests/lisp/metering-tests.lisp`. Not provided: page-fault and
  program-counter metering, process time, consing, expand-field/histograms.

* **`(setf (gethash key table default) value)` now works**, so `incf`, `push` and friends on `(gethash k h 0)` -- the standard idiom -- no longer fail
  with "Wrong number of arguments to %SETHASH". (Found while writing the metering code; the whole code base had spelled the long form out.)

* **An x86-64 native-code compiler (`src/jit_x64.inc`).** The JIT that has been aarch64-only now has an x86-64 back end for the System V
  ABI, so Linux servers (and Intel Macs) get native code too: it is selected at compile time by `NG_JIT_X64` (`neogenera.h`), on by default
  there, with the same switches (`NG_JIT=0`, `NG_JIT_THRESHOLD`, `NG_JIT_STATS`, `%jit-configure`) and the same `[JIT on]` banner. Same design as
  the aarch64 generator (open-coded fixnum/flonum/vector/array fast paths, `vm_step` for everything else, native calls and returns, deferred
  operands, a pending result in a register, fused compare-and-branch); it differs where the machines do: six callee-saved registers instead of
  ten, flag-neutral stack adjustments, `UCOMISD` NaN handling, and flonum results always boxed (xmm registers do not survive calls).
  **It has been run on real x86-64 hardware:** on an x86-64 server `bench/compare` runs 1.6x to 8.1x faster with it than with `NG_JIT=0` (Lisp 1.6x-8.0x, C 2.8x-8.1x, Pascal 3.3x-5.7x, FORTRAN 2.4x-6.4x, by benchmark). It is also tested by `src/x64emu.inc`, an x86-64 interpreter that runs the emitted bytes inside the
  aarch64 build (`make jit-x64-emu`; `-DNG_X64_EMU`), scrambles caller-saved registers after every helper call, and checks stack alignment
  and the callee-saved registers: every Lisp test file passes under it (all 700-odd tests, with the threshold at 200 and at 0), and
  deliberately broken generators (a wrong condition, ADD for SUB, a flag-clobbering stack adjustment, a missing overflow check) are caught.
  New test `jit-fixnum-arithmetic-at-the-edges`. The aarch64 generator is unchanged. See `docs/design/jit.md`, "x86-64".

* **Dynamic Windows formatted output: `formatting-table` and friends (new file `lisp/ui/26-format-tables.lisp`).** From the Genera
  *Programming the User Interface* and *User Interface Dictionary*: `formatting-table` with `formatting-row`, `formatting-column`,
  `formatting-column-headings`, `formatting-cell`, `format-cell`; `format-sequence-as-table-rows`; `formatting-item-list` and
  `format-item-list`; `formatting-multiple-columns`; `formatting-textual-list` (+ `-element`); `surrounding-output-with-border`;
  `indenting-output`, `filling-output`, `abbreviating-output`; `with-underlining`, `with-character-face/style/family/size`. A cell's body writes
  to a capture stream that keeps styles and presentations (so cell contents stay clickable, and nested tables work); the table is laid out in
  character cells when it ends, with Genera's options (`:equalize-column-widths`, `:inter-column-spacing`, `:inter-row-spacing`,
  `:extend-width`, `:multiple-columns`, `:n-rows`, `:n-columns`, `:row-wise`, cell `:align`/`:align-y`/`:min-width`). Same macros on plain
  streams give text. Section "Tables, columns and borders" in `docs/manual/window-system.md`; tests `tests/lisp/format-tables-tests.lisp`.
  Not done: presentation translators/actions, graph formatters beyond `format-graph-from-root`, replay/redisplay.

* **Genera idioms (new manual `:doc genera-idioms`).** From the Symbolics documentation: resources (`defresource` with
  `:constructor :initial-copies :finder :matcher :checker :initializer :deinitializer`, `using-resource`, `allocate-resource`,
  `deallocate-resource`, `deallocate-whole-resource`, `clear-resource`, `map-resource`, `describe-resource`); `letf` / `letf*`;
  locatives (`locf`, `location-contents`, `car-location`, `value-cell-location`, `function-cell-location`, `aloc`, ...);
  `defsubst`, `named-lambda`, `defun-in-flavor`, `defsubst-in-flavor`, `defselect`, `selectq`, `select`; `with-stack-list(*)`, `stack-let(*)`
  (heap-allocated); `catch-error`, `error-restart`, `error-restart-loop`, `catch-error-restart(-if)`, `condition-bind(-if)`,
  `condition-bind-default(-if)` (a new default-handler list that `signal` consults after every bound handler declined), `condition-case(-if)`,
  `condition-call(-if)`; `named-structure-p/-symbol/-invoke`. New file `lisp/core/67-genera-idioms.lisp`, tests `tests/lisp/idiom-tests.lisp`.
  Not done: `defstruct-define-type`, `defmacro-in-flavor`. (The "mailbox and queue" idea from the gap review was dropped: the Genera
  mailboxes in the manuals are Zmail mailboxes, not a Lisp facility.)

* **Stack groups (coroutines), from the Genera Internals manual.** `make-stack-group`, `stack-group-preset`, calling a stack group
  to resume it, `stack-group-return`, `stack-group-resume`, `current-stack-group`, `stack-group-resumer`,
  `symbol-value-in-stack-group` / `symeval-in-stack-group`, plus `stack-group-kill`, `stack-group-state` and `with-stack-group`. A stack group
  is a parked kernel process that only an explicit `%sg-switch` wakes: the lock is handed straight to the target, so a resume is one thread
  switch. Errors in a stack group are re-signalled in its resumer; kill/preset run `unwind-protect` cleanups. The samefringe example of the
  manual is a test. New file `lisp/core/62-stack-group.lisp`, section in `docs/manual/processes.md`.

* **Typed float arithmetic in the C, Pascal and FORTRAN toolkits.** The three front ends know which expressions are `double`/`real`/
  `DOUBLE PRECISION`; arithmetic and comparisons on two floating operands now mark them `(the double-float ...)`, so the Lisp compiler uses
  its float instructions (and keeps chains of them unboxed). The marks are checked at run time (safety 1), so a value that is somehow not
  a float -- a C union read the wrong way -- is a type error, never worse. C and Pascal float division is inline, with the old function
  kept for the zero-divisor error. In native code a float check is open-coded, also on a pending value, and fused with the toolkits'
  uninitialised-variable check (`CHKUNDEF`) and C array read (`CAREF`) before it: one check does for both, and any failure hands the
  instructions to the interpreter, so the errors are exactly as before. Same-machine: C nbody 1.26x, mandel 1.36x, matmul 1.12x;
  Pascal nbody 1.24x, mandel 1.12x; FORTRAN mandel 1.21x, matmul 1.29x, nbody 1.07x.

* **bench/compare: one problem size per kernel in every language.** The C, Pascal and FORTRAN programs used to run smaller inputs
  than the Lisp ones (chosen when NeoGenera ran them much more slowly); now all four versions of each kernel run the same size
  (the former Lisp sizes) and print identical results, so the languages can be compared with one another. The matmul programs'
  fixed arrays grew from 600 to 700 square. `results-neogenera-reference.txt` was regenerated (1.6-16 s per program).

* **Typed float arrays, and a memory-safety fix.** The compiler read every `(simple-array <element-type> ...)` declaration that was not
  a string as `simple-vector`; specialised arrays are a different kind of object, so under `(safety 1)` `aref` on a declared float vector
  signalled a bogus type error, and under `(safety 0)` it read the array's header (`(aref v 1)` returned the fill count) -- a
  memory-safety bug. Now `(simple-array double-float (*))` and `(* *)` (and single-float) are float arrays (`:dvec`, `:dmat`) whose `aref`
  is typed as a float, so the arithmetic on it uses the typed float instructions; other element types and an unknown rank make no
  assumption. New instructions `DVREF DVSET AREF2F`, and under `(safety 0)` `DVREFX DVSETX AREF2FX` (the array is trusted, the subscripts
  and a stored value are still checked); a read always yields a float or a type error. The compiler also expands `deftype` names when
  it reads a declaration (built-in types first). `bench/compare` now runs the same float-array declarations on NeoGenera as on SBCL:
  Lisp nbody 1.32x and matmul 1.33x (same machine, against the previous untyped-vector version).

* **Native code: unboxed floats within a block.** A typed float instruction (from `double-float` declarations) whose result is consumed by
  another typed float instruction leaves it as a raw double in `d8` instead of allocating a box; anything else boxes it first (every
  flush, slow path, block boundary and boxed-operand instruction). Measured first: boxing a float result cost ~1.1 ns, more than half of
  each float operation (not GC, not memory traffic). Lisp mandel 1.48x; Lisp nbody only 1.02x, because its arithmetic reads untyped vector
  elements and so stays generic. New differential fuzz test: thousands of random bytecode routines from the assembler fuzzer, run
  interpreted and native on a dozen arguments each, must agree (it caught a fault that the other tests could not).

* **Native code: results kept in a register (register allocation, stage 2).** An instruction's result that the next instruction will
  consume stays in `x28` as a pending entry instead of going through the stack, so `(setq x (+ a b))`, a statement-level
  `(setf (svref v i) x)` and chained arithmetic no longer store and reload. At most one result is ever pending (every instruction that
  takes operands first flushes what is not its operand), so one callee-saved register suffices; a slow path that rejoins pops the
  interpreter's result into `x28`. Same-machine, over stage 1: 4-22% (FORTRAN matmul and Lisp sieve 1.22x, FORTRAN nbody 1.18x).

* **Native code: deferred operands (register allocation, stage 1).** Within straight-line code, `LREF` and `CONST` no longer push: they
  leave a pending entry (a frame slot or a constant), and the instruction that consumes it loads it from there directly. Pending entries
  are flushed to the stack at every jump target, before any instruction not written to use them, and in every slow path (each stub
  records them and pushes them before calling the interpreter's handler). A dataflow pass computes the stack depth at every instruction,
  because a `let` creates its variables by pushing their values: an `lref` of a slot that is itself still pending flushes first. Native
  code is entered only at jump targets; any other instruction start is handed to the interpreter. Same-machine before/after: Lisp sieve
  1.95x, FORTRAN sieve 1.6x, C mandel 1.3x, most others 1.1-1.2x. The profiler test's workload was made long enough not to depend on speed.

* **More native-code speed: numeric instructions, compare-and-branch, trip counts.** Profiling the benchmarks' hot loops (a `-pg` build:
  C-level time and call counts) showed the generic functions `/` and `sqrt` called through `apply_stack` once per pair in Lisp nbody,
  and `zerop`/`float`/`/` in the C, Pascal and Fortran division helpers. They are now instructions (`DIV SQRT ZEROP FLOAT1 FLOAT2`) with an
  inline fast path for flonums (and fixnums where it applies) in the interpreter and in native code, and the function itself as the
  fallback. Native code also fuses a comparison with the `JNIL`/`JNNIL` after it into a single compare-and-branch (only when nothing else
  jumps to that jump, which is what an `or` or `cond` produces); the slow paths rejoin through a small test stub. FORTRAN's DO-loop trip
  count no longer builds a ratio and calls four functions each time a loop is entered. The generic comparison fast paths for flonums now
  leave a NaN to the library function (which treats a NaN as equal to anything), so generic comparisons agree in every mode; the typed
  `double-float` comparisons keep their IEEE semantics. Native-code write barriers test the container's "remembered" bit inline. Measured
  float boxing under the JIT: about 1 ns per float operation, so unboxed floats are not worth building. Tests: `tests/lisp/vm-fast-tests.lisp`.

* **Two-dimensional `aref` is an instruction.** `(aref a i j)` and `(setf (aref a i j) v)` compile to `AREF2` / `ASET2` instead of a call
  of the general `aref`, which paid a full call, argument checking and a rank dispatch for every element. A non-displaced array with
  plain-vector storage and fixnum subscripts in range is read or written inline (a store checks the element type), in the interpreter
  and in native code; anything else calls `aref` / `%aset`, so the errors are unchanged. Lisp matmul (n=700): 11.5 s to 4.9 s with the
  JIT, interpreter 1.8x faster. Tests: differential tests over every array kind, bad subscripts and element types, displaced and
  3-D arrays, in both modes, plus the write barrier and a matrix multiply (`tests/lisp/vm-fast-tests.lisp`).

* **Native code is on by default on aarch64**, off elsewhere (there is no x86-64 back end yet); `NG_JIT=0` turns it off. The startup
  banners say `[JIT on]`, `[JIT off]` or `[JIT unavailable]`, and `(jit-status)` returns the same. Saved images no longer carry the
  compiler's per-process bookkeeping (cleared in `save_image`), so they stay reproducible.
* **A native-code compiler (aarch64).** `NG_JIT=1` compiles hot bytecode functions to machine code (src/jit.c, docs/design/jit.md):
  open-coded fixnum, flonum, vector, global, special-binding and toolkit instructions with out-of-line slow paths that run the
  interpreter's own handlers (the data instructions moved to `src/vm_dataops.h`, shared by the interpreter loop and `vm_step`),
  native closure calls and returns on the VM frame stack, and entry into a running loop at its backward jump. Collections, interrupts
  and profile samples still happen only at the interpreter's safe points. Off by default; `NG_JIT_THRESHOLD`, `NG_JIT_VERBOSE`,
  `NG_JIT_STATS`, `NG_JIT_DUMP`, and `(%jit-configure enabled threshold)` / `(%jit-info)`. Measured on aarch64 Linux, full benchmark
  sizes, seconds interpreted-to-native: loops 2-5x (sieve 3-5x in every language, C matmul 3x, nbody and mandel ~2x), function calls
  1.7-3.2x (Lisp fib 1.7x, C fib 2.75x, Pascal fib 3.2x). The whole test suite passes with every function compiled on first use
  (`NG_JIT=1 NG_JIT_THRESHOLD=0`, ~27,000 functions) and under ASan/UBSan. The macOS code path (`MAP_JIT`) is compiled but has not been run.
  Tests: `tests/lisp/vm-fast-tests.lisp` (`with-jit`).

* **Faster VM and toolkits (1.3x to 5.5x on `bench/compare`).** Profiling showed a C call costing about four VM calls, because the
  C, Pascal and Fortran code generators called a Lisp function for every integer wrap, array access, subscript check and
  uninitialised-variable test. These are now instructions with inline fast paths and the old functions as the slow path
  (`WRAP`, `CHKUNDEF`, `CAREF`, `CAREFAGG`, `CASET`, `CDIV`, `CREM`, `IXCHK`; errors and messages unchanged). The interpreter loop keeps
  the stack pointer in locals, enters ordinary closure calls inline, allocates flonums inline and has flonum fast paths in the generic
  arithmetic and comparisons. Code objects carry a second, "quickened" instruction array in which common sequences (`LREF LREF`,
  `LREF CONST ADD`, compare-and-jump, `DUP LSET POP`, `SLIDE`s ...) are fused; it has the same length as the canonical code, so jump
  targets, the debugger, the assembler and fasl files are unaffected. Measured before/after on identical sizes: Lisp fib 0.84 s to
  0.44 s, nbody 1.28 s to 0.61 s; C fib 2.9x, sieve 3.6x, nbody 5.5x, matmul 3.6x; Pascal nbody 3.9x; Fortran nbody 2.7x.
  See docs/design/vm.md ("Interpreter loop", "Quickened code"). Tests: `tests/lisp/vm-fast-tests.lisp`.
* **Code for effect.** Statements whose value is unused (non-final `progn` forms, `tagbody` items, so loop bodies) are compiled
  without computing, duplicating and popping a value (`GEN-EFFECT`, docs/design/compiler.md). 5-11% on loop-heavy code in every
  language: the earlier fusions had already collapsed the worst of the stack shuffling.
* **FORTRAN and general fusions.** More fused instruction sequences in the quickened code (storage-vector reads and stores,
  `CONST k ADD`, `LREF LREF ADD/SUB/MUL`, `SVSET POP`), and the FORTRAN compiler puts the constant last in array offsets so the
  add fuses. FORTRAN nbody 1.2x, matmul 1.25x, mandel 1.4x; sieve unchanged (per-operation cost was already about C's).
* **Opt-in typed integers for C (`*c-integers*`, default `:generic`).** `:fixnum` declares integer locals and parameters (exact ranges for
  `int`, `short`, `char`; fixnum for `long`), starts them at 0 without the uninitialised check, and uses fixnum instructions for 64-bit
  `+ - *` (new `%fx+ %fx- %fx*`, checked arguments, wrap modulo 2^61). Generic mode is unchanged and keeps exact 64-bit wraparound.
  The compiler also knows that `%cr-s8 ... %cr-u32` return a value in their C type's range. `bench/compare/run-all.sh neogenera-fixnum`
  runs the benchmarks in this mode and `compare.py` prints the comparison. Measured: sieve 1.06x, matmul 1.11x, nbody 1.07x, mandel
  1.04x, but fib 0.88x (slower: call results and `%fx+` arguments are checked). Pascal and FORTRAN have no such mode yet: their
  integers are unbounded (so bignums work) and their variables live in global cells and storage vectors that cannot be declared.
* **Benchmark fix.** `bench/compare/lisp/common.lisp` took the sizes from `*posix-argv*` by searching for the script name, which found
  nothing under `sbcl --script`, so every native SBCL run used its default size (fib 32, ...) and reported about 0 s. Arguments now
  come from `BENCH_ARGS` (set by `run-all.sh`) or the trailing integers of `*posix-argv*`, the program prints the `ARGS` it used and
  `run-all.sh` reports `FAILED` if they differ from `sizes.txt`.

* **Flavor and Class Examiner.** Genera's Flavor Examiner, for flavors and CLOS classes alike. Listener commands `:Show Flavor`,
  `:Show Flavor Components`, `Dependents`, `Instance Variables`, `Initializations`, `Methods`, `Operations`, `Handler` (with `:code yes`
  for a template of the combined method) and `Differences`, and their CLOS counterparts `:Show Class`, `Superclasses`, `Subclasses`,
  `Slots`, `Initargs`, `Methods` and `Generic Functions`, plus `:Show Generic Function`; each works on either kind of name, and takes
  Genera's options (`:brief`, `:duplicates`, `:levels`, `:match`, `:detailed`, `:locally`, `:sort`, ...). A window (`:Flavor Examiner`, F9 X)
  with every flavor, class, method and operation clickable. Zmacs-style editor commands `Edit Methods`, `Edit Combined Methods`,
  `List Methods`, `List Combined Methods` (every method for a message or generic function, or the methods of one handler in the order
  they run, each visited in its source), `Show Documentation Flavor` and `Show Flavor Initializations`. `defflavor` and `defclass` now
  keep the default-value forms so they can be shown. New manual `:doc class-examiner-manual`. Files: `lisp/tools/35-class-examiner.lisp`,
  `lisp/editor/35-method-editing.lisp`, `lisp/ui/62-class-examiner-ui.lisp`. Tests: `tests/lisp/examiner-tests.lisp`.

* **Statice.** A re-implementation of the Symbolics object-oriented database from the *Statice* manual. `define-schema` and
  `define-entity-type` (inheritance, `:unique`, `:no-nulls`, `:initform`, `:read-only`, `:cached`, set-valued attributes with
  `add-to-set`/`delete-from-set`, inverse readers and writers, `:conc-name`, `:multiple-index`, exact comparison variants),
  `make-database`, `with-database`, `with-transaction` (atomic, isolated by two-phase locking with deadlock detection, restarted
  automatically, `*restart-testing*`), the null value, built-in and user-defined types, `for-each` with `:where`, `:order-by`,
  `:count`, joins and `:any`, a planner using inverse and multiple indexes (`*last-query-plan*`), `make-index` and friends, the
  dynamic operations (`attribute-value`, `make-entity`, `for-each*`, `count-entities*` ...), `delete-entity`, schema examination,
  `update-database-schema`, `dump-database` / `load-database`, `copy-database`, and Listener commands (`:Show All Statice File
  Systems`, `:Show Database Schema`, `:Update Database Schema`, ...). Databases are a snapshot file plus a commit log and recover
  from a crash in mid-commit. Not provided: servers and namespace objects, physical value types, sharing a database between
  Lisp worlds (detected and refused), page-level areas and clusters. New manual `:doc statice-manual`; design notes
  `docs/design/statice.md`; example `examples/19-statice.lisp`. Files: `lisp/statice/`. Tests: `tests/lisp/statice-tests.lisp`.

* **Joshua.** An implementation of the Symbolics expert-system shell, from the *User's Guide to Basic Joshua* and the rule, question
  and TMS parts of the *Reference Manual*: `define-predicate` and predications in `[ ]` syntax with logic variables, `tell`, `untell`,
  `ask` with continuations (`print-query`, `say-query`, `print-query-results`, `graph-query-results`), `known`/`provable`, forward and
  backward rules (`defrule`, `:importance`, `:support`, Lisp nodes and `succeed`), questions (`defquestion`, default and `:code`),
  `unify`/`with-unification`/`variant`, `say` methods, `with-atomic-action`, the LTMS model with `explain`, `support`, `unjustify`,
  automatic retraction of dependent beliefs and the contradiction conditions `tms-contradiction` / `tms-hard-contradiction` with a
  `*contradiction-policy*`, tracing, and the Listener commands `:Show Joshua Database`, `:Show Joshua Rules`, `:Enable Joshua Tracing`
  and others (`:Set Lisp Context Joshua` for the syntax). The **Object Facility**: `define-object-type` (slots with `:initform`,
  `:set-valued`, `:truth-maintenance`, `:attached-actions`, `:object-notifying`; included types, `:parts`, `:equalities`,
  `:initializations`), `make-object`, paths, `value-of`, `ltms:value-of`, `object-type-of`, `part-of`, `equated`, `add-action` and
  `define-object-method`, `:Show Joshua Objects`. Not provided: user-defined predicate models and the modelling protocols, metering. New manual `:doc joshua-manual`; design notes `docs/design/joshua.md`; example `examples/18-joshua.lisp`
  with `examples/joshua/` (animal identification with explanation and retraction, backward rules, questions and contradictions, a voltage divider from objects).
  Files: `lisp/joshua/`. Tests: `tests/lisp/joshua-tests.lisp`, `fuzz-joshua`.

* **Reader fix: `#+` and `#-`.** A malformed feature expression (`#-(a (b`) left `*package*` set to KEYWORD after the read error. The
  expression is now read in the keyword package by a flag in the reader instead of by changing `*package*` (found by fuzzing the Joshua
  reader).

* **The C evaluator and C environment commands.** A Listener line that begins with a comma is C -- an expression (its
  value is shown), a statement or a declaration -- evaluated in a C package with its functions and variables, as in the
  Genera C Listener. `:Find C Name`, `:Show C Callers`, `:Edit C Definition` (and `M-.` in C mode), `:Kill C Definition`,
  `:Describe C Type`, `:Create C Package`, `:Show C Environment`, `:Evaluate C` (`:doc c-manual`).

* **C mode: statements, templates, completion and Electric C mode.** The Genera C editor's syntax-directed commands, as in
  Pascal mode: movement and deletion by statement, expression and token (`C-M-f`, `C-M-k`, `C-c k`, `C-c f`, `C-c x`,
  `C-c t`), templates with template items (`C-c C-t`, `C-c ?`, `M-TAB`, `C-M-n`), completion of reserved words and library
  names, `C-c ]` to close brackets, `M-x electric c mode`, `adjust face and case` and `format language region`. A template
  item left in a program is a compile error (`:doc c-manual`).

* **C library: time.h, setjmp.h, signal.h, locale.h.** `struct tm`, `gmtime`, `localtime`, `mktime`, `asctime`, `ctime`,
  `strftime`; `setjmp`/`longjmp` (the statement is re-run from the `setjmp`, see `:doc c-manual`); `signal`/`raise`;
  `setlocale`; `tmpfile`, `tmpnam`, `freopen`, `fgetpos`, `fsetpos` -- the functions the Symbolics C run-time library had
  and the C Tool Kit lacked.

* **FORTRAN `LISPOBJECT` and `LISPFUNCTION`.** The Genera Tool Kit's interface for calling Lisp from FORTRAN: a `LISPOBJECT`
  type and a `LISPFUNCTION name 'pkg:function' (types) [type]` declaration statement, with by-value scalars and copy-in,
  copy-out vectors for `INTEGER(n)`-style arguments (`:doc fortran-manual`).

* **Program Development Tutorial.** A new manual, `:doc program-development-tutorial`, modelled on Genera's tutorial of the
  same name: chapter 1 grows the game of Life through five versions (text, graphics, a command, a flavor-based window with
  `define-game` and a select key, and a system with logical pathnames and patches); chapter 2 covers the editor, finding out
  about code, compiling and debugging; chapter 3 applies the same steps to a CpG-island finder built on the bioinformatics
  tools; a closing table lists the differences from Genera. Its programs are in `examples/tutorial/` and are run by
  `tests/lisp/tutorial-tests.lisp`.

* **`defsystem` through logical pathnames.** A system file loaded through a logical pathname
  (`(load "GAMES:LIFE;LIFE.SYSTEM")`) now finds its component files through the translation instead of looking in a directory
  named `LIFE;`.

* **Init file.** `~/.neogenera/init.lisp` (or `$NEOGENERA_HOME/init.lisp`) is loaded in CL-USER at startup, by the line
  Listener and the window system, after the saved settings; errors are reported and ignored. `:init-file` shows,
  edits or reloads it; `NG_NO_INIT=1` skips it (`:doc user-guide`).

* **Document Examiner commands.** `:show-candidates` with five search strategies, `:show-overview`,
  `:show-table-of-contents`, `:reselect-candidates`, named viewers (`:select-viewer`) and private documents
  (`:save-private-document`, `:read-private-document`, `:load-private-document`), from the Genera User's Guide
  (`:doc documentation-system`).

* **Reversi and Mines in the games menu.** Reversi: the disc-turning board game against the computer, with legal moves
  marked, undo, hints, either colour and four levels. Mines: uncover a field without setting off a mine, with flags,
  clearing around numbers, three sizes, a clock and best times; drawn in text so the numbers are sharp everywhere, and
  played with the left, right and middle buttons or the keyboard (`:doc window-system`, "Games").

* **Games.** `:games` pops up a menu of games, each in its own window, played with the keyboard or the mouse and drawn
  with terminal graphics or half blocks (`:doc window-system`, "Games"). Blockfall: pieces of four squares fall into a
  well and complete rows disappear, with a landing outline, hold, levels and a best score. Minichess: Martin Gardner's
  5x5 chess against the computer, with drawn pieces; click, drag or use the arrow keys to move, with undo, hints, either
  side and four levels of play. `game-window` and `define-game` add new games; `image-fill-polygon` fills polygons.

* **Objects in FORTRAN.** `INCLUDE 'CLOS'` adds types, generic functions and methods to the FORTRAN Tool Kit in a Fortran
  2003-like fixed-form syntax, compiled into CLOS through the layer the C and Pascal Tool Kits use (`:doc fortran-manual`,
  "Objects"; `examples/fortran/shapes.f`). `TYPE, EXTENDS(SHAPE) :: CIRCLE` ... `END TYPE` declares a type with
  components, initial values and (multiple) inheritance; `CLASS(SHAPE) S` an object variable; `S%R` a component;
  `GENERIC REAL FUNCTION AREA(S)` ... `END` a generic function and `METHOD[(BEFORE|AFTER|AROUND)] ...` its methods, chosen by
  the types of all object arguments, with `NEXTMETHOD` and `NEXTMETHODP`; `NEW`, `ISA` and `CLASSNAME` work on objects.
  Conversions to a subtype are checked at run time, and an unset component is an error. FORTRAN calls generic functions
  as ordinary routines; types and generic functions are recorded so later compilations and loaded files know them.

* **Objects in Pascal.** `%include clos` adds classes, generic functions and methods to the Pascal Tool Kit, compiled
  into CLOS through the layer the C Tool Kit uses (`:doc pascal-manual`, "Objects"; `examples/pascal/shapes.pas`).
  `circle = CLASS (shape) r : real := 1.0 END` declares a class with fields, initial values and (multiple) inheritance;
  `GENERIC FUNCTION area (s : shape) : real;` a generic function; `METHOD FUNCTION area (c : circle) : real; ...` its
  methods, chosen by the classes of all object arguments, with `BEFORE`, `AFTER` and `AROUND` methods and `inherited`.
  Objects are references, made with `new`; `IS` tests a class and `AS` converts to a subclass, checked at run time;
  `WITH` works on objects; a field read before it has a value, a field of `nil` and a failed `AS` are run-time errors.
  Classes and generic functions can be shared through units. The words are reserved only after the include; Pascal
  mode indents class declarations.

* **Objects in C.** `#include <clos.h>` adds classes, generic functions and methods to the C Tool Kit, compiled into
  CLOS (`:doc c-manual`, "Objects"; `examples/c/shapes.c`). `class circle : shape { double r = 1.0; };` defines a class
  with slots, initial values and (multiple) inheritance; `generic double area(shape *s);` a generic function;
  `method [before|after|around] double area(circle *c) { ... }` its methods, chosen by the classes of all object
  arguments, with `call_next_method()` and `next_method_p()`; `make(circle, .r = 2)`, `is_a` and `class_name` work on
  objects. Objects are used through pointers; `->` on slots is checked for null objects and unset slots, conversions to a
  subclass need a cast that is checked at run time, and objects are ordinary CLOS instances that Lisp can use, subclass
  and specialize. A subclass may redeclare an inherited slot to give it a new initial value (not a new type). The words
  are reserved only after the include. The forms and checked operations are shared in
  `lisp/tools/30-language-clos.lisp`, for the Pascal and FORTRAN Tool Kits to use later.
  * **Fixed:** a function-like macro with an empty parameter list (`#define f() x`) failed when its body held an identifier.

* **The C Tool Kit.** As on Genera, C compiles into Lisp (`lisp/c/`, `:doc c-manual`, `examples/17-c.lisp`).
  * **Language:** ANSI C (C89/C90) with `//` comments, declarations mixed with statements and in `for`, `long long`,
    `_Bool`, `inline`, designated initializers, compound literals, `__func__` and `case` ranges; old-style definitions
    and implicit declarations (with a warning). A full preprocessor: object- and function-like macros with `#`, `##` and
    `__VA_ARGS__`, `#include`, `#if`/`#elif`/`#ifdef`, `#error`, `#pragma`.
  * **Checks:** every object is a Lisp vector and a pointer is an object and an index, so subscripts and pointer
    arithmetic outside an object, null, uninitialised and dangling pointers, double or bad `free`, comparisons of pointers
    into different objects, reads of unset variables, division by zero, oversized shifts and bad `printf` arguments are
    run-time errors naming the C function and line. Integers wrap as in C; sizes are LP64.
  * **Library:** `stdio.h` (`printf`/`scanf` families with every conversion, files), `stdlib.h` (`malloc` and its kin,
    `qsort`, `bsearch`, `strtol`...), `string.h`, `ctype.h`, `math.h`, `stdarg.h`, `limits.h`, `float.h`, `stdint.h`,
    `stdbool.h`, `assert.h`, `errno.h`, `time.h`, with the headers as C text; UTF-8 text round-trips through `char`s.
  * **Lisp:** C functions are Lisp functions in `C-USER` (or the file's package); `#pragma lisp` and `<lisp.h>` call
    Lisp from C; `c-string`, `c-lisp-string` and `c-array` pass data from Lisp. `c-execute` runs `main` with fresh static
    variables, `argv` and redirectable standard files; translation units link by package; `c-compile-file` writes
    `.nfasl` files and `.c` files are `defsystem` components.
  * **Editor:** C mode colours, indents by braces (electric `{`, `}` and case labels), matches brackets, moves over
    definitions, steps through syntax errors and compiles the definition at point, the region or the buffer.
  * **Tests:** `tests/lisp/c-tests.lisp`, and the preprocessor, parser, translator, `printf` and `scanf` in the fuzz tests.

* **Packages, keyword arguments, DEFSTRUCT options and backquote.** ansi-test: **92.1% (20,198 of 21,920)**, no crashes or hangs.
  * **Packages:** `find-package` (and so every package function) accepts a string with a fill pointer, an adjustable
    or displaced string, or a character as a name; `make-package` and `rename-package` keep a simple copy of it.
  * **Lambda lists:** `reduce` takes `:start` and `:end`; `remove`, `remove-if`, `remove-if-not` and the `delete`
    versions take `:start`, `:end`, `:count` with `:from-end`; `subst` and `sublis` take `:key` and `:test-not` (the
    `sublis` and `nsublis` test sees the subtree first); `rassoc`, `adjoin` and so `pushnew` take `:test-not`;
    `remove-duplicates` takes them all; `tree-equal` takes `:test`/`:test-not`; `maplist` takes several lists; `/=`
    takes one number.
  * **DEFSTRUCT:** `(:constructor)`, `(:predicate)` and `(:copier)` without a name, or as bare keywords, mean the
    default name (they defined nothing, or no predicate or copier, before).
  * **QUASIQUOTE** is a macro: a backquote form built by a program, or a nested backquote, expands as the reader's does.

* **Non-simple strings, standard lambda lists, macro environments and three classes.** ansi-test: **90.6% (19,858 of 21,920)**, no crashes or hangs.
  * **Strings:** a character vector with a fill pointer, or one that is adjustable or displaced, is a `string`
    (`stringp`, `typep`, `class-of`), and the reader, `intern`, `parse-integer`, the string streams and the other
    string functions accept it. `simple-string` excludes it. `(string n)`, `(simple-string n)`, `(bit-vector n)` and the
    like are valid type specifiers.
  * **Lambda lists:** `string-upcase`, `string-downcase`, `string-capitalize` and their `n` versions take `:start` and
    `:end`; `write-string` and `write-line` take `:start` and `:end` as keywords (**behaviour change:** they were
    optional arguments); `read-from-string` takes `:end` and `:preserve-whitespace`; `union`, `intersection`,
    `set-difference` and `subsetp` take `:test-not`; `search` takes every standard keyword; `ffloor`, `fceiling`,
    `fround` and `ftruncate` take a divisor and return the remainder; the character comparisons take any number of
    characters; `make-string-output-stream` takes `:element-type`; `(setf find-class)` takes `errorp` and an
    environment. `character` is defined, and `concatenate` and `coerce` make bit vectors and other sequence types.
  * **Macro environments:** a macro's `&environment` (in `defmacro` and `macrolet`) is the lexical environment, and
    `macroexpand`, `macroexpand-1` and `macro-function` find local macros and symbol macros in it; `macrolet`
    bodies have an implicit block.
  * `bit-vector`, `file-stream` and `string-stream` are classes, and `class-of` returns them.

* **MAKE-LOAD-FORM in COMPILE-FILE; forward-referenced superclasses.** ansi-test: **88.1% (19,313 of 21,920)**, no crashes or hangs.
  * **COMPILE-FILE** uses `make-load-form` for literal CLOS instances (and structures with their own method): the
    creation form runs before anything refers to the object, and the initialization form once the objects it names
    exist, in the order CLHS 3.2.4.4 gives; a literal class is dumped as `(find-class 'name)`. `load-time-value` in a
    compiled file is evaluated once, at load time.
  * **DEFCLASS** accepts superclasses that are not defined yet: the class is finalized, and can be instantiated, once
    they are (`make-instance` signals an error before then). `defclass` now returns the class object, not its name.

* **CLOS definitions, MISMATCH, COMPILE-FILE and LOAD; a GC-stress CI job.** ansi-test: **88.0% (19,293 of 21,920)**, no crashes or hangs. A literal CLOS instance in a compiled file is refused with an error (it made the fasl writer exhaust the C stack); `make-load-form` is not yet used by `compile-file`.
  * **CI:** a `gc-stress` job (nightly and on demand) runs eleven test files under ASan+UBSan with a collection at every
    safe point (`make stress-file FILE=...`), which finds a missing GC root whatever the stack happens to hold.
  * **DEFCLASS** signals `program-error` for a duplicate slot, a repeated slot option, unknown slot and class options
    (allowed with a `:metaclass`, which may accept its own), and duplicate default initargs.
  * **DEFGENERIC** checks its options (including `:argument-precedence-order` and repeated `:documentation`), the
    congruence of `:method` lambda lists, and refuses a macro, a special operator or a program's ordinary function; it
    returns the generic function; evaluating it again replaces the methods its `:method` options made and an
    incompatible lambda list. **DEFMETHOD** checks congruence (CLHS 7.6.4) and its target; method bodies have an
    implicit block named like the generic function; `&key` methods accept the keywords of the other methods (CLHS 7.6.5).
  * **MISMATCH** takes `:from-end`, `:key`, `:test-not` and the `:start`/`:end` bounds.
  * **COMPILE-FILE** takes pathname designators, `:verbose`, `:print` and `:external-format`, binds
    `*compile-file-pathname*`/`*compile-file-truename*`, and returns the output truename, warnings-p and failure-p.
    **LOAD** takes pathnames and streams, tries `.nfasl`, `.lisp` and `.lsp` for a name without a type, honours
    `:if-does-not-exist`, and binds `*load-truename*` and `*readtable*`. `with-output-to-string` accepts a string to
    append to (and then returns the body's values).

* **The pretty printer and a hang.** ansi-test: **87.2% (19,109 of 21,920)**, with no test crashing or hanging any more.
  * `pprint-newline`, `pprint-indent` and `pprint-tab` act only while `*print-pretty*` is true (CLHS 22.2.1), and `pprint-tab`
    outside a logical block does nothing. **Behaviour change:** a `~<...~:>` logical block or `~_` now breaks lines only
    when `*print-pretty*` is true; with it false (the default) the text prints on one line.
  * `~<...~:@>` inserts fill newlines after the blanks inside nested directives too (`~@{...~}` and the like), as other
    implementations do.
  * `*print-pprint-dispatch*` is consulted: with `*print-pretty*` true, the printer calls the function the table gives for
    the object being printed (any object, not only lists).
  * Logical blocks honour `*print-level*` (a block nested too deep prints as `#`); `:prefix`, `:suffix` and
    `:per-line-prefix` are checked (`type-error`); `pprint-indent` takes any real; the `pprint-newline`, `pprint-indent` and
    `pprint-tab` arguments are checked.
  * `directory` on a pathname with `**` followed by `..` signals `file-error` instead of walking the whole file system (the
    last test that hung).
  * The GC root in `p_unwind_protect` (src/prims_core.c) is initialized before it is registered: an uninitialized root made
    the CI sanitizers job abort on Linux.

* **ansi-test: FORMAT, LOOP, OPEN, SUBTYPEP, the reader, the printer, ADJUST-ARRAY and PARSE-INTEGER.** The pass rate goes from 72.3% to **87.0% (19,064 of 21,920)**; no test crashes the system any more and one hangs (a wild-pathname test).
  * **A crash fixed:** `#(1 . 2)` made the reader walk a dotted list as a proper one (a segmentation fault); it is now a `reader-error`.
  * **FORMAT** is rewritten: the control string is parsed into a tree of directives, run over an argument state that `~:*` and `~@*`
    can move back in. `~^` (with 0 to 3 parameters) leaves the innermost `~{` step, `~<` or the whole call, `~:^` the whole `~:{`;
    `~(` converts the text printed before a `~^`; `~@(` capitalizes the first word only; `~{~}` takes its control (a string or a
    `formatter` function) from the arguments; `~@?` shares the arguments; `~:C` names characters; `~nF` without digits prints
    `N.0`; `~F` prints the shortest digits; `~:D` with a letter comma; justification puts the extra padding on the right and
    `minpad` only between segments; `~:T` outside a logical block, `~0|`, dotted lists in `~{`, and the errors the standard asks for
    (`~<...~:;...~>` with pretty-printing directives, directives in a logical block's prefix). `string-capitalize` treats digits
    as part of a word; `char-name` names every non-graphic character as the printer does (`Nul`, `U1`, ...).
  * **LOOP** is rewritten (CLHS 6.1): one clause model for `for`/`as`/`repeat` (parallel stepping for `and`), type specifiers
    (`of-type`, `fixnum` ...), destructuring everywhere, `being the symbols / present-symbols / external-symbols of`, hash `using`,
    `it`, `loop-finish`, typed accumulation defaults, an arithmetic variable that is not stepped past its limit, and `program-error`
    for duplicate variables and invalid clause combinations.
  * **OPEN** is complete: `:direction :io` and `:probe`, every `:if-exists` and `:if-does-not-exist` value, `:external-format`, integer
    element types of any width (`read-byte`/`write-byte` with `(unsigned-byte 16)`, `(signed-byte 32)`, ...), `file-position` and
    `file-length` in elements, `file-error`s, `pathname`/`truename` of a stream, `close :abort`, and `input-stream-p`,
    `output-stream-p` and `open-stream-p` that report the real direction and state.
  * **SUBTYPEP** is a real type algebra: integer, ratio and float ranges with exclusive bounds, unions, intersections and
    negations (with coverage of unions by sweeping intervals), `member`/`eql`, cons and array types, upgraded complex parts, and
    named types such as `keyword` and `file-stream`.
  * **The reader:** `*read-base*`, `#r`, `#n=`/`#n#` (circular structure), `#S`, `#n(`, `*read-suppress*` for every syntax (without
    leaking state when an error interrupts a skipped form), `end-of-file` for an object cut off by the end of input,
    `stream-error-stream` on reader errors, and `reader-error` for a lone dot, `#:a:b`, `#1*`, `1/0`, Rubout and Backspace.
  * **The printer:** `*print-readably*` and `*print-array*`; symbols follow `*print-case*` together with the readtable case
    (CLHS 22.1.3.3.2), for `princ` too; `#\ ` for Space.
  * **Arrays:** `make-array :adjustable t` keeps its contents, `array-total-size` is the dimension, `aref` ignores fill pointers (and
    `elt` respects them), multi-dimensional arrays can be adjustable, `adjust-array` follows the standard, and `vector-push-extend`
    on an empty vector works.
  * **PARSE-INTEGER** follows the standard (whitespace, the second value, `parse-error`, junk); `make-string` takes `:element-type`;
    `endp` checks its argument; `last` accepts dotted lists; `find`/`find-if`/`count`/`count-if` take `:start` and `:end`;
    `string=` and `string-equal` take the `:start`/`:end` keywords.
  * **Compiler bugs found by the suite:** a non-local `return-from` dropped all but the first value unless the value was a literal
    `values` form; a required or optional parameter naming a special variable was bound lexically in compiled code; and compiled
    keyword parsing ignored a true `:allow-other-keys` argument (and signalled `simple-error` rather than `program-error`).
  * **CLOS:** a method added to a standard operator that is an ordinary function here (`class-name`, ...) no longer replaces it:
    the function becomes the default method.
  * New conditions `simple-program-error`, `simple-file-error`, `simple-parse-error`.

* **Every standard Common Lisp symbol is now defined.** `make ansi-test` found 206 of the 978 missing; they are added in
  `lisp/core/66-ansi.lisp`, and the ansi-test pass rate goes from 57.0% to **72.3% (15,779 of 21,838)**. Among them:
  `formatter` (and `format` accepts the function it makes), `constantp`; `substitute` with all its keywords and
  `substitute-if`, `substitute-if-not` and the `nsubstitute` family; `make-sequence`, `map-into`, `merge`,
  `delete-duplicates`, `count-if-not`; `nunion`, `nintersection`, `nset-difference`, `set-exclusive-or`,
  `nset-exclusive-or`, `nsubst` and `subst-if` with their variants, `nsublis`, `mapl`, `get-properties`, `assoc-if-not`,
  `rassoc-if(-not)`, the four-level `c*r` functions and `seventh`..`tenth` (all `setf`-able); `boole` and its constants,
  `byte`, `ldb` (a place), `dpb`, `mask-field`, `deposit-field`, `ldb-test`, `logandc1` and the other two-argument logical
  operations, `decode-float`, `float-radix`, `float-sign`, `float-precision`, the floating-point conditions; the `bit-and`
  family and `bit-not`; `name-char`, `char-code-limit`, `both-case-p`, `standard-char-p`, the case-insensitive character
  comparisons (all taking any number of arguments), `string-not-lessp`, `string-not-greaterp`, `nstring-capitalize`,
  `simple-string-p`; the types `boolean`, `bit`, `mod`, `signed-byte`, `unsigned-byte`, `base-char`, `standard-char`,
  `extended-char`, `base-string`, `simple-base-string`, `file-stream` and `string-stream` (and `typep` now expands compound
  `deftype`s and honours exclusive bounds such as `(integer 0 (256))`); `define-setf-expander`, `get-setf-expansion`,
  the long form of `defsetf`, `define-modify-macro`, `define-compiler-macro` and `compiler-macro-function`,
  `define-symbol-macro`, `ccase`, `ctypecase`, `loop-finish`, `with-compilation-unit`; `no-applicable-method` and
  `no-next-method` (now called when dispatch fails), `function-keywords`, `describe-object`, `make-load-form`,
  `make-load-form-saving-slots`; `copy-symbol`, `gentemp`, `with-hash-table-iterator` and the hash-table size readers;
  `read-sequence`, `write-sequence`, `read-byte`, `write-byte`, `file-position`, `file-length`, `file-string-length`,
  `with-open-stream`, `read-char-no-hang`, `read-preserving-whitespace`, `y-or-n-p`, `yes-or-no-p` and the other stream
  functions; `*break-on-signals*` (honoured by `signal`), `//` and `///`, the printer and compiler variables, the
  pretty-print dispatch table operators, and the environment functions (`machine-type`, `software-version`,
  `get-internal-run-time`, `room`, `provide`, `require`, ...). The simplifications are listed in docs/COMPATIBILITY.md.
  C: `%stream-kind`, `%file-position`, `%file-length`, `%read-byte`, `%write-byte` (src/stream.c, src/prims_io.c),
  `%run-time` and `%uname` (src/prims_sys.c). Tests: `tests/lisp/ansi-additions-tests.lisp`.

* **An `ansi-test` baseline.** `make ansi-test` fetches the ANSI test suite ([ansi-test](https://gitlab.common-lisp.net/ansi-test/ansi-test),
  pinned in the Makefile) into `build/ansi-test`, runs it, and writes `docs/ANSI-TEST.md`. The harness (`tests/ansi/run.lisp`,
  supervised by `tests/ansi/run.py`) loads the suite with its own loader, survives a form that fails to load, runs the tests one
  at a time, and restarts the system after a test that crashes it, hangs, or leaves it damaged. The suite's packages see
  only the 978 standard `COMMON-LISP` symbols, because this `COMMON-LISP` exports several thousand more and the suite
  would otherwise redefine system functions such as `exit`. **Baseline: 12,434 of 21,806 tests pass (57.0%)**; about half of the failures are standard operators, variables and types that are not defined (`formatter`, `constantp`, the `substitute` family, `merge`, `make-sequence`, `read-sequence`, `bit-and`, ...), ranked in `docs/ANSI-TEST.md`. Two tests crash the system (`SYNTAX.DOT-ERROR.7` with a segmentation fault) and four hang.
  Fixed or added on the way, because they stopped the suite's own support files from loading:
  * `*read-suppress*`. `#+`/`#-` bind it while they skip a form, so a skipped form can name a package that does not
    exist (`#+sbcl (sb-ext:...)` used to be a read error), and the standard `#` syntaxes return NIL under it.
  * `random-state` objects: `*random-state*`, `make-random-state` (copy, or `t` for a fresh seed), `random-state-p`, and the
    state argument of `random`, which was ignored.
  * `(setf subseq)`, `array-rank-limit` (1024) and `array-total-size-limit`, and the 32 float limit constants
    (`most-positive-single-float`, `double-float-epsilon`, ...), all with the IEEE double values since there is one float type.
  * `coerce` to `base-string`, `simple-base-string`, `short-float` and `long-float`.
  * `make-array` with `:fill-pointer` and `:initial-contents` or `:initial-element` filled only up to the fill pointer (and
    rejected longer contents); the whole dimension is now filled.

* **The Prolog Tool Kit**: Prolog integrated into the Lisp system, as Pascal and FORTRAN are. An Edinburgh/ISO Prolog whose terms are Lisp
  objects (integers of any size, doubles, strings, atoms as symbols of the package `PL-ATOMS`) and whose solver is an iterative machine
  in Lisp: the continuation and the choicepoint stack are heap data, so recursion depth is limited by memory and not by the Lisp stack;
  bindings are trailed only for variables older than the youngest choicepoint; clauses compile to templates with first-argument
  indexing and are unified against directly; the logical update view governs `assert` and `retract`. Cut, `->`, `*->`, `\+`, `call/N`,
  `catch/throw` with the ISO error terms, `findall/bagof/setof/aggregate_all`, atoms and strings, `format/1,2,3` (column stops with `~t ~|
  ~+`), streams and the Edinburgh `see/tell`, operators and flags, `listing` and `portray_clause`, DCGs (`phrase/2,3`), a library in
  Prolog (`lisp/prolog/library.pl`: lists, apply, pairs, ordered sets, AVL association lists, yall lambdas, `must_be/2`), and a tracer
  with Call/Exit/Redo/Fail ports and spy points. The top level `:Prolog` answers queries (`;` for more), and `:Consult Prolog`, `:Prolog
  Query`, `:Show Prolog Predicates`, `:Show Prolog Warnings`, `:Trace Prolog` and `:Reset Prolog` are Listener commands. Consulting
  records singleton, directive and syntax warnings in a database that the editor visits with `C-c C-w`; reconsulting a source replaces
  its predicates; `term_expansion/2` is honoured; systems accept `.pl` files and `prolog:compile-file` writes compiled code. The
  `PROLOG` package calls Prolog from Lisp (`prolog:query`, `prove`, `do-query`, `assert`, `define-predicate`, `define-solutions`,
  `from-lisp`/`to-lisp`) and `lisp/1`, `lisp/2`, `lisp_call/3` call Lisp from Prolog. **PROLOG mode** (`.pl`, `.pro`, `.prolog`): colouring
  with multi-line comments and quotes, clause motion and marking, layout on `TAB`/`C-j`, incremental compilation of the region or
  predicate (`C-c C-c`), queries (`C-c C-q`, `C-c C-e`), listing, `M-.`, List Definitions and the changed-definition commands. Not
  provided: modules, tabling, coroutining, attributed variables, dicts, threads (see the manual). New manual: `:doc prolog-manual`;
  design notes in `docs/design/prolog.md`; example `examples/16-prolog.lisp` with `examples/prolog/*.pl` (family, N queens, expert
  system, expression grammar, DNA translation with the bioinformatics functions, the zebra puzzle). Files: `lisp/prolog/*-pl-*.lisp`
  and `library.pl` (no C changes). Tests: `tests/lisp/prolog-tests.lisp`, `fuzz-prolog` (including a write/read round-trip property).

* **The Bytecode Assembler.** `defasm` defines a function in raw VM instructions: labels, every instruction of the machine, constants as
  data, `(:var name)` for named stack slots, `(:lambda ...)` operands for closures with `(:free ...)` names, and `(:unsafe)` to waive the
  type proofs. `asm-assemble` is the function behind it. A verifier (abstract interpretation over stack depth and a small type lattice)
  runs before any code exists: stack underflow, bad slots, jump targets, paths that disagree about depth or dynamic bindings, falling off
  the end, unbalanced `bind`, and use of the unchecked instructions (`addfx`, `carx`, `unbox`, `addfl`, ...) on operands that are not
  proved to have the right type are all errors (`asm-error`, with the index of the offending item). `asm-listing` and `asm-decompile`
  turn any compiled function back into `defasm` source (labels at jump targets, nested lambdas, `(:unsafe)` where the compiler's own
  code needs it); the listing of ~4,700 functions in the system assembles back to identical code. **ASM mode** (`.ngasm` files) lays
  routines out like an assembler (labels column 2, instructions column 4, comments aligned), formats on `TAB`, completes and describes
  instructions, assembles from the buffer with `C-c C-c` / `C-c C-b`, points diagnostics at the instruction (`C-c C-w`), shows the
  listing (`C-c C-a`) and calls the routine (`C-c C-x`). New manual: `:doc bytecode-manual` (with a generated instruction reference);
  design notes in `docs/design/asm.md`; example `examples/15-bytecode-assembly.lisp` with `examples/asm/numeric.ngasm`.
  Files: `lisp/asm/*-asm-*.lisp` (no C changes). Tests: `tests/lisp/asm-tests.lisp`, `fuzz-asm`.

* **Specialised array element types, displaced arrays, and whitespace via `set-syntax-from-char`.** `make-array :element-type`
  now builds specialised arrays (`bit`, `(unsigned-byte 8)`, `(signed-byte 32)`, `double-float`, ... see
  `upgraded-array-element-type`): elements default to 0 / 0.0, every store is checked, `array-element-type` reports the type, and
  `typep` understands `(array (unsigned-byte 8) (*))`, `bit-vector` and so on. Bit vectors print and read as `#*0101` (`bit`, `sbit`,
  `bit-vector-p` added). `make-array :displaced-to` / `:displaced-index-offset` now work for vectors, multi-dimensional arrays and
  strings, in any combination (a vector over a matrix, chains of displacement), with `array-displacement`; `adjust-array` changes an
  adjustable vector in place and can displace it. `set-syntax-from-char` copies whitespace and constituent syntax as well as macro
  syntax (so `(set-syntax-from-char #\, #\Space)` works), and a copied built-in macro such as `'` now reads correctly under its new
  character. Also fixed: `(setf (fill-pointer v) n)` accepted any `n`; `reverse`, `equal`/`equalp` and the string functions
  now accept fill-pointer and displaced vectors; `:initial-contents` is honoured with `:fill-pointer t`. Storage is not bit-packed
  (docs/COMPATIBILITY.md). C: `AV_`/`AR_` slots in `src/neogenera.h`, `src/prims_data.c`, `src/reader.c` (a per-character syntax table in the
  readtable); fasl format version 3 (`AR_ETYPE` is dumped). Tests: `tests/lisp/array-tests.lisp`.

* **The compiler honours declarations.** `(declare (type ...))` and the shorthand forms, `the`, `(declaim (type ...))`, `(declaim
  (ftype ...))` and `optimize` / `notinline` are acted on instead of ignored. A new pass between analysis and code generation
  (`lisp/compiler/15-specialize.lisp`) infers types, with interval arithmetic for integers, and replaces generic calls whose
  operand types it knows with specialised VM instructions: unchecked fixnum and float arithmetic and comparison, bitwise
  operations, `rem`/`mod`/`ash`, `car`/`cdr` of a known cons, and open-coded `svref`/`aref`/`char`/`schar`/`(setf aref)`. At
  `safety` 1-3 (the default is 1) declared types are checked, on entry to a function, on binding and assignment, at `the` and on
  declaimed function results, and a violation is an ordinary `type-error`; at `safety` 0 declarations are trusted and no
  checks are made. `debug` 3 stops tail-call merging; `notinline` stops open-coding. `dotimes`, `do` and `do*` now pass their
  variable declarations to the compiler, and a fixnum-typed `dotimes` variable types its counter and limit. About 2-3x faster
  on tight fixnum and float loops at `safety 0` (`bench/bench.lisp`); code without declarations is unchanged. `*` is now
  open-coded (`MUL`). 37 new VM instructions (docs/design/vm.md), a bytecode verifier (`vm_validate_code`), and
  `tests/lisp/specialize-tests.lisp`. Design: docs/design/compiler.md, "Declarations, policy and type specialisation".
* **A binary fasl format.** `compile-file` now writes a compact binary `.nfasl` (`src/fasl.c`): a header with a format version,
  one length-prefixed entry per top-level form, and a CRC-32; floats round-trip bit for bit, and uninterned symbols keep their
  identity within a form. Loading verifies the checksum and every instruction stream before running anything and reports damaged,
  truncated or wrong-version files with a clear message. `(compile-file f :format :text)` still writes the text format, and
  `load` / `load-fasl` read either. `(dump-fasl file)` disassembles a binary fasl. The self-hosting fixed point, the
  reproducible-build check and ASan/UBSan runs pass with it; the decoder has fuzz tests.

* **Two new `:demo` demos**, Mandelbrot (painted progressively, then zooms through a tour of views) and Boids (flocking),
  and two matching example programs: `examples/13-mandelbrot.lisp` (escape-time iteration with built-in complex numbers; ASCII art plus a
  colour PPM image written to `build/examples/mandelbrot.ppm`) and `examples/14-boids.lisp` (Reynolds flocking on a torus,
  with complex-number positions and velocities and a flock-alignment order parameter).

* **Printer variables**: `*print-base*` and `*print-radix*` are honoured for integers and ratios (`#xFF`, `#b101`, `#3r12`,
  `10.`), and `*print-pretty*` makes `prin1`/`princ`/`print`/`write` lay out lists as `pprint` does. `write` and
  `write-to-string` take `:escape :base :radix :pretty :length :right-margin`; `~D ~B ~O ~X` bind the base as ANSI requires.

* **The FORTRAN Tool Kit**, after the Symbolics one: ANSI FORTRAN 77 (X3.9-1978) compiled into Lisp (and then to bytecode),
  with arbitrary-size integers, detection of uninitialised values, stronger type checks (including checks of calls against
  routines compiled earlier), packages (`FTN-USER`, with no superiors), integer/logical coercions, `DO WHILE`, `ENDDO`,
  `INCLUDE`, `IMPLICIT NONE`, the Department of Defense bit functions, binary patterns (`B'..'`, `O'..'`, `Z'..'`) and
  the `Z`/`O`/`B` edit descriptors, bit-wise logical operators, and bit substrings `I(lo:hi)` (the syntax is a reconstruction).
  Fixed-format source with continuation cards, tabs, sequence numbers and the column-72 limit; Hollerith constants; all of
  the edit descriptors with format reversion; list-directed, unformatted, direct-access and internal-file I/O; `COMMON`,
  `EQUIVALENCE`, `BLOCK DATA`, statement functions, alternate returns, adjustable arrays and `COMPLEX`. Storage is in a
  number space and a character space; arguments are references, so `f77:with-fortran-number-data` and
  `f77:with-fortran-character-data` hand Lisp storage to FORTRAN. `f77:execute` (`f77:xqt`) runs a program with the options
  of the Genera command (Init to Zero, Save Environment, Libraries, Pathname Default, Additional Externals, ...);
  `f77:def-library` and `f77:def-program` declare systems; `:Execute FORTRAN` (with options), `:Compile FORTRAN`,
  `:Show FORTRAN Programs`. Not implemented: `ENTRY`, `NAMELIST`, recursion. Manual: `:doc fortran-manual`.
* **FORTRAN mode** in the editor (`.f`, `.for`, `.ftn`, `.f77`, `.fortran`): fixed-format `TAB` and `C-j`, continuation cards
  (`C-M-j`), Electric FORTRAN mode wrapping at `f77:wraparound-column` with `f77:continuation-character`, motion over routines
  and statements, compiling the routine at point, compiler warnings, changed definitions, Edit Definition, sequence-number and
  tab commands.
* **Flavors.** The Symbolics/Lisp Machine object system, layered on CLOS: `defflavor` (instance variables with default
  forms, component flavors and the usual options: gettable/settable/inittable variables, `:init-keywords`,
  `:default-init-plist`, `:required-*`, `:included-flavors`, `:default-handler`, `:method-combination`,
  `:no-vanilla-flavor`), `(defmethod (flavor [type] message) ...)` with the instance variables and `self` visible in the
  body, `send` and friends, `:before`/`:after`/`:around` daemons (only the most specific primary method runs),
  `defwhopper` and `defwrapper`, the `:progn :or :and :append :nconc :list :max :min :+ :case` and
  `:daemon-with-or/and/override` combinations, `:inverse-around`, the `:init` message, `vanilla-flavor` and
  `property-list-mixin`. Flavors use the Flavors component order, not C3, and `describe` shows flavor instances in
  the Lisp Machine format. See docs/manual/flavors-manual.md; not supported: funcallable instances,
  `:inverse-list`/`:pass-on` and `:alias-flavor`.
* **Weak hash tables and finalization.** `make-hash-table` takes `:weakness` (`:key`, `:value`, `:key-and-value`,
  `:key-or-value`), and `hash-table-weakness` returns it; `:key` entries are ephemerons, so a value that refers to its
  key does not keep the entry alive. `make-weak-pointer`, `weak-pointer-p` and `weak-pointer-value` give single weak
  references. `finalize` calls a function after an object is collected (at the next safe point; `:dont-save` drops
  it from saved worlds), and `cancel-finalization` and `run-pending-finalizers` manage the queue. The collector
  supports all of these through one new weak object type, resolved after each minor and major collection.
* **Strings hold characters.** `length`, `char`, `subseq`, `position`, `search` and the rest count code points rather
  than UTF-8 bytes, and any character can be stored into any string. Strings are narrow (one byte per character, for
  Latin-1) or wide (32 bits per character), chosen automatically; a narrow string that is given a wide character is
  widened in place. Files, the terminal, `run-program` and the OS still exchange UTF-8. Symbol names may be any text,
  and the reader upcases non-ASCII letters. Editor columns and stream positions count characters.
  The world image format changed (`NGIMG006`); rebuild saved worlds.
* **Demos.** `:demo` pops up a menu of animated graphics demos, each in its own window: Colour Circles (shaded circles
  animated by colour-map cycling, or rippling rings), Munching Squares, Lissajous, Bouncing Lines and Life. Space pauses,
  `N` restarts, `+`/`-` change the speed. Windows can now be animated (`window-frame-interval`, `window-animate`), and
  palette images (`%idx-disc`, `%idx-map`) and `image-changed` redraw an image in place. `define-demo` adds more.
* The window system draws each frame as a synchronized update (DEC mode 2026), so terminals that support it (kitty,
  Ghostty, iTerm2, WezTerm, ...) never show a half-drawn screen: animations no longer flicker.
* **The Pascal Tool Kit**, after the Symbolics one: ISO Pascal and Pascal/VS compiled into Lisp (and then to bytecode), with
  Lisp's integers (no overflow), sets as unbounded bit masks, detection of uninitialised variables, range, subscript and
  pointer checks, and run-time errors that name the routine and line and enter the debugger. Units
  (`unit_specification`, `unit_implementation`, `using_units`), `def-program` systems, `%include`, conformant arrays,
  `lispobject` and the `lisp` routine directive for calling Lisp, and `ROUTINE<-PROGRAM` functions for calling Pascal.
  `pascal-execute` (with `:input`, `:output`, `:init-to-zero`, `:save-environment`, ...) runs a program, reading its input
  in the Listener; `:Execute Pascal`, `:Compile Pascal` (or `:Compile Pascal File`), `:Show Pascal Programs`. Manual: `:doc pascal-manual`.
* **Pascal mode** in the editor (`.pas`, `.pascal`, `.p`): colouring, indentation, Electric Pascal mode, motion and
  deletion by statement, routine, expression and token, syntax-error finding, templates with template items and their
  refinement, completion of reserved words, closing constructs, compiling the routine at point or the buffer, compiler
  warnings (`C-.`), compiling and executing the program at point, and the attribute list (dialect and package).
* **Copying code from the documentation.** Every code block in the viewer has *Copy* (the kill ring, so `C-y` pastes it in
  the editor, and the terminal's clipboard via OSC 52); a left click copies code in languages other than Lisp. Fenced code
  blocks keep their language.
* Editor modes are extensible: a mode's keymap, name, colouring, construct matching and self-insert hooks are properties of
  its symbol, and `*auto-mode-alist*` maps file types to modes. `defsystem` systems may contain non-Lisp files
  (`*system-file-handlers*`).
* **Systems and patches.** `defsystem` describes a program's files and the systems it needs. `load-system` loads changed files
  only, and with `:compile` compiles them. Numbered patch files (`make-patch`, `load-patches`) update a loaded system, and their
  number is part of the version. Commands: `:load system`, `:compile system`, `:load patches`, `:make patch`, `:describe system`,
  `:show systems`.
* **Saving the world.** `save-world` (and `:save world`) writes the running world to an image for `bin/neogenera -i`.
* **Advice and dribble.** `advise` adds `:before`, `:after` and `:around` code to existing functions (`unadvise`,
  `describe-advice`). `dribble` records a session to a file.
* **`format-textual-list` and `format-graph-from-root`**, for lists in prose and for trees and graphs drawn with lines, sideways or
  top-down, with clickable nodes.
* **The file browser** (`:files`, F9 then F): directory listings with a preview, opening, viewing, renaming, deleting and making
  directories. Clicking an entry answers a request for a file name.
* **Generational garbage collection.** New objects are allocated in a nursery and survivors are promoted, with a write barrier and
  remembered sets, so most collections take a millisecond or two. `--gc-verify` (or `NG_GC_VERIFY`) checks the barrier.
* **Complex numbers** in the numeric tower (`#C(1 2)`, `complex`, `realpart`, `phase`, ..., and complex results from `sqrt`,
  `log`, `expt`, `asin`). The math library's own complex type is gone; `c+` and the other old names remain.
* **Multi-dimensional arrays:** `make-array` with a list of dimensions, `aref` with several subscripts, `#2A(...)`,
  `array-dimensions`, `row-major-aref`, `adjust-array`.
* **Readtables:** `*readtable*`, `copy-readtable`, `set-macro-character`, `make-dispatch-macro-character`,
  `set-dispatch-macro-character`, `read-delimited-list`, `readtable-case`, `set-syntax-from-char`, `with-standard-io-syntax`.
  Fixed: a comment or skipped `#+` form just before `)` was a read error.
* **Pathnames:** pathname objects and their components, `merge-pathnames`, `make-pathname`, wildcards (`*` and `**`) in
  `directory`, `pathname-match-p` and `translate-pathname`, logical pathnames, `truename`, `ensure-directories-exist`, `#P"..."`.
  The file functions accept pathnames.
* **`format` and the pretty printer:** `~F ~E ~G ~$ ~R ~T` with all their parameters, `~<...~>` justification, `~<...~:>` logical
  blocks, `~_ ~I ~W ~/name/`; `pprint-logical-block`, `pprint-newline`, `pprint-indent`, `pprint-tab`, `pprint-fill`,
  `pprint-linear`, `pprint-tabular`. `~E` now prints the exponent's sign (`1.0e+3`), as standard Common Lisp does.

* **Typed input.** `accept` reads an object of a presentation type: the answer can be typed (checked, completed with Tab, with a
  default), or given by clicking any matching presentation on the screen. The types include `integer` and other classes,
  `boolean`, `expression`, `pathname`, `(member ...)`, `(integer lo hi)`, `(or ...)`, `(sequence type)` and `(null-or-type type)`.
  `define-presentation-translator` lets presentations of one type answer for another; frames give their function's name,
  conditions their message, processes their name. `accepting-values` shows a body's `accept`s as one dialog, run again after
  each change. Command arguments can have any presentation type and can be answered by clicking (`:describe`, then click an
  object). Outside the window system `accept` reads a line.

* **Editor: search and replace.** Regular-expression search (`C-M-s`, `C-M-r`, or `M-r` while searching). Searches ignore case
  unless the text has a capital. Other matches are underlined, and `C-w` in isearch adds the word at point. `M-%` query replace,
  with `y n ! . q` and case kept in replacements; `query-replace-regexp`, `replace-regexp`, `count-matches` and `occur`. A
  regular expression engine (`regex-compile`, `regex-find`, `regex-expand`, `regex-replace-all`, `string-match-p`): classes,
  groups, alternation, lazy repetition and back-references, on UTF-8, optionally ignoring case.
* **Editor: views.** `C-x 2` and `C-x 3` split the editor window into views, each with its own point; `C-x o`, `C-x 0`, `C-x 1`,
  `C-M-v`, `C-x 4 b`, `C-x 4 f`; clicking selects a view.
* **Editor: keyboard macros.** `C-x (` and `C-x )` (or F3 and F4) record, and `C-x e` plays back (then `e` again); `C-u N` repeats,
  `C-u 0` repeats until a command fails. `name-last-kbd-macro`.
* **Editor: completion and hints.** `M-TAB` completes symbols, including `pkg:sym` and keywords; `TAB` completes on a line that is
  already indented; `M-/` expands words from the buffers. In Lisp mode the echo area shows the lambda list of the call around
  point, with the current argument highlighted.
* **Editor: syntax colouring** of comments, strings, characters, keywords, special forms and macros, and defined names in Lisp
  mode, and of diffs.
* **Unicode.** Wide (East Asian, emoji) characters take two columns and combining marks none, on the screen, in the editor and in
  Listener output. Character motion keeps combining marks with their letter. Word motion knows Unicode punctuation. Case commands
  and case-insensitive search handle accented, Greek, Cyrillic and Armenian letters. `C-x =` describes the character at point,
  `C-x 8 RET` inserts one by code point, and `C-x C-u` / `C-x C-l` change the case of the region. New functions: `char-display-width`,
  `string-display-width`, `unicode-upcase`, `unicode-downcase`, `unicode-fold`, `unicode-word-char-p`, `utf8-upcase`,
  `utf8-downcase`, `utf8-capitalize`, `utf8-codes`, `utf8-from-codes`.
* Fixed: `C-t` swapped bytes of a UTF-8 character; control characters were counted as one column in the editor.

* **The debugger in the window Listener.** An error no longer unwinds. The Listener shows the error, the restarts and the
  backtrace, all clickable, and the prompt becomes `debug N>`. Type or click a restart (with a value if it takes one: `1 42`), or use
  `:abort`, `:continue`, `:restarts`, `:frame N` and `:bt`. Forms typed there run in the environment of the error, and errors nest.
  Other windows keep working meanwhile. Added `break`. `restart-case` restarts record their lambda list (`restart-arguments`).
  `(abort)` in the window Listener now returns to it instead of leaving the window system. The backtrace no longer shows the
  Listener's own frames.

* **Graphics in kitty and Ghostty.** The window system detects terminals that show images (kitty graphics protocol) and draws images
  there at full resolution through Unicode placeholder cells, so they scroll, clip and overlap like text; elsewhere images use colour
  half blocks. New images API (`make-image`, `image-line`, `image-disc`, `image-fill-rect`, `draw-image`) and pixel graphs
  (`graph-scatter`, `graph-line`, `graph-function`, `graph-histogram`, `graph-heatmap`) that fall back to text plots. `graphics` setting,
  `:graphics` command, `NG_GRAPHICS`.
* Fixed: methods specialized on `T` did not apply to instances of structures defined in the system image (the second load of the
  self-hosting build replaced the built-in classes).

* **Local time.** The who-line clock showed UTC; it now shows local time. Added `decode-universal-time`, `encode-universal-time` and
  `get-decoded-time`, using the operating system's time zone and daylight saving rules (or a given `time-zone`).

* **Window system: Select key and a quit confirmation.** F9 then a letter selects an activity, like Genera's SELECT key (`L` Listener,
  `E` Editor, `P` Peek, `D` Documentation, `I` Inspector, `S` Settings; `define-select-activity` adds more). F10 now asks before quitting,
  naming modified buffers and background processes; F10 again or `y` quits.

* **Processes and Peek.** Preemptive Lisp processes on threads that share one interpreter lock: `process-run-function`, `process-wait`
  (and `-with-timeout`), `process-sleep`, `process-join`, `process-interrupt`, `process-kill`, `process-arrest`, locks with `with-lock-held`,
  `without-interrupts`. Special bindings are per process; background output is kept per process; errors are recorded and announced.
  `sleep`, terminal input, `run-program` and the line Listener's prompt let other processes run. `:peek` opens Peek (processes, memory,
  windows, refreshed every second, with clickable processes); `:show-processes`, `:kill-process`; the who-line counts processes.

* **Editor: Zmacs definition commands.** Edit, List and Compile Changed Definitions (since compiled, saved or read in); Edit and List Callers;
  a possibilities list stepped with `` C-x ` `` / `M-g n` / `C-.`; Quick Arglist (`C-c C-a`), Documentation (`C-c C-d`) and Macro Expand
  Expression (`C-c RET`), also bound to Zmacs's `c-sh-A`, `c-sh-D` and `c-sh-M`.

## 1.0.0

First stable release. All ten roadmap phases are implemented.

* **Kernel and core (phases 0-4)**: tagged-object C kernel with a copying garbage collector, bytecode VM, heap images; Common Lisp subset written in Lisp with
  bignums, ratios, CLOS, conditions and restarts, Gray streams, `loop`, `format`; a compiler that compiles itself to a byte-identical fixed point; interactive debugger.
* **Environment (phases 5-7)**: text window system with mouse-sensitive output (presentations), Emacs-style editor with an undo tree, Inspector, cross-reference, trace,
  stepper, profiler; hypertext documentation with search, bookmarks, runnable examples, HTML and PDF export and an interactive tutorial.
* **Mathematics and statistics (phase 8)**: Karatsuba multiplication, complex numbers, seedable random numbers, linear algebra (LU, QR, Cholesky, eigen, SVD), eleven
  distribution families, hypothesis tests, linear and generalized linear models, data frames, text and SVG plots, a symbolic algebra layer.
* **Bioinformatics (phase 9)**: sequences, file formats (FASTA, FASTQ, GenBank, GFF3/GTF, BED, VCF, SAM, BAM), alignment with a C kernel, suffix arrays,
  seeded search, motifs, phylogenetics, intervals, a safe subprocess layer, and clickable viewers.
* **Hardening (phase 10)**: crash-safe image saves with checksums; recoverable out-of-memory and stack-exhaustion errors; a subprocess I/O deadlock fixed; fuzzing of every parser;
  soak, benchmark and conformance suites; reproducible builds; install, `dist`, Debian, Homebrew and Docker packaging; a security review; an example gallery and a recorded tour.
* Fixed while hardening: `loop` with several `collect` clauses, `format` `~@[`, `~:;`, `~R`, `~?` and `~E`, `remove-duplicates` order, `parse-integer :junk-allowed`,
  `/=` with more than two arguments, `(setf getf)`, and missing `signum`, `lcm`, `rationalize`, `logcount`, `logbitp`, `sublis`, `mapcon`, `type-of`.

## 0.7.0 and earlier

Development releases, one per roadmap phase: see the git history.
