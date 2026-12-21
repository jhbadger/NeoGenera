;;;; 50-manual.lisp -- the manuals, imported from docs/manual/*.md when the system is built.

(in-package :cl)

(import-markdown :user-guide "docs/manual/user-guide.md" :category :guide
                 :keywords (start listener commands tutorial introduction))
(import-markdown :language-reference "docs/manual/language-reference.md" :category :reference
                 :keywords (lisp numbers clos conditions streams compiler language))
(import-markdown :window-system "docs/manual/window-system.md" :category :manual
                 :keywords (window mouse presentation terminal themes listener))
(import-markdown :editor-manual "docs/manual/editor-manual.md" :category :manual
                 :keywords (editor emacs undo search dired git lisp-mode))
(import-markdown :tools-manual "docs/manual/tools-manual.md" :category :manual
                 :keywords (inspector debugger profiler trace step cross-reference tools))
(import-markdown :program-development-tutorial "docs/manual/program-development-tutorial.md" :category :guide
                 :keywords (tutorial program-development life editor compile debug zmacs genera logical-pathnames defsystem cpg))
(import-markdown :processes "docs/manual/processes.md" :category :manual
                 :keywords (process processes peek lock thread scheduling multiprocessing stack-group stack-groups coroutine coroutines generator))
(import-markdown :documentation-system "docs/manual/documentation-system.md" :category :manual
                 :keywords (documentation docstring markdown export html pdf search tutorial))

(import-markdown :flavors-manual "docs/manual/flavors-manual.md" :category :manual
                 :keywords (flavors flavor defflavor send message-passing vanilla daemon whopper wrapper symbolics genera oop))

(import-markdown :genera-idioms "docs/manual/genera-idioms.md" :category :manual
                 :keywords (genera symbolics zetalisp defresource resources using-resource letf locf locative locatives defselect select-method
                            defsubst named-lambda condition-bind condition-case condition-call catch-error error-restart restart
                            named-structure with-stack-list defun-in-flavor idioms))

(import-markdown :class-examiner-manual "docs/manual/class-examiner-manual.md" :category :manual
                 :keywords (flavor-examiner class-examiner examiner show-flavor show-class components superclasses dependents subclasses
                            initializations initargs handler combined-methods edit-methods edit-combined-methods slots instance-variables
                            methods operations generic-functions differences symbolics genera flavors clos))
(import-markdown :metering-manual "docs/manual/metering-manual.md" :category :manual
                 :keywords (metering meter profile profiler performance time call-tree function-call statistical inclusive exclusive
                            hoist output-fields history with-metering-enabled genera symbolics))
(import-markdown :demonstrations-manual "docs/manual/demonstrations-manual.md" :category :manual
                 :keywords (demonstration demonstrations demo run-demonstration define-demonstration show-demonstration-names examples
                            definition-file initializer instructions legal-notice genera symbolics))
(import-markdown :math-manual "docs/manual/math-manual.md" :category :manual
                 :keywords (math statistics matrix linear-algebra random distribution regression optimization hypothesis-test symbolic xlisp-stat))
(import-markdown :wolfram-manual "docs/manual/wolfram-manual.md" :category :manual
                 :keywords (wolfram mathematica wl wl-string wolfram-language plot listplot plot3d integrate solve dsolve pattern pure-function table map session symbolic notebook))
(import-markdown :data-analysis-manual "docs/manual/data-analysis-manual.md" :category :manual
                 :keywords (data-frame dataframe data-analysis csv xlsx sqldf sql reshape pivot plot plotting graph "ggplot" grammar-of-graphics
                            ggplot2 volcano facet theme clustering hclust pcoa ordination distance walkthrough datasets iris mtcars))
(import-markdown :bio-manual "docs/manual/bio-manual.md" :category :manual
                 :keywords (bioinformatics sequence dna protein fasta alignment blast phylogeny genome))
(import-markdown :pascal-manual "docs/manual/pascal-manual.md" :category :manual
                 :keywords (pascal compiler units dialect iso vs templates electric pascal-mode tool-kit))
(import-markdown :oberon-manual "docs/manual/oberon-manual.md" :category :manual
                 :keywords (oberon oberon-07 wirth modules texts oberon-mode tool-kit programming-in-oberon pio compiler definition type-extension))
(import-markdown :forth-manual "docs/manual/forth-manual.md" :category :manual
                 :keywords (forth ans-forth stack dictionary words cells colon definition create does forth-mode tool-kit blocks locals floating catch throw))
(import-markdown :fortran-manual "docs/manual/fortran-manual.md" :category :manual
                 :keywords (fortran f77 ftn compiler format fixed-format electric fortran-mode tool-kit symbolics))
(import-markdown :c-manual "docs/manual/c-manual.md" :category :manual
                 :keywords (c ansi-c compiler preprocessor pointers malloc printf c-mode tool-kit symbolics))
(import-markdown :prolog-manual "docs/manual/prolog-manual.md" :category :manual
                 :keywords (prolog logic unification backtracking dcg grammar clauses horn tracer prolog-mode tool-kit lisp-interface))
(import-markdown :zil-manual "docs/manual/zil-manual.md" :category :manual
                 :keywords (zil mdl infocom zork z-machine interactive-fiction adventure zilf zillib parser zil-mode tool-kit))
(import-markdown :statice-manual "docs/manual/statice-manual.md" :category :manual
                 :keywords (statice database persistent transactions entity schema query for-each index inverse locking object-oriented symbolics genera))

(import-markdown :joshua-manual "docs/manual/joshua-manual.md" :category :manual
                 :keywords (joshua expert-system rules forward-chaining backward-chaining predications tms ltms truth-maintenance unification questions))

(import-markdown :gameboy-manual "docs/manual/gameboy-manual.md" :category :manual
                 :keywords (game-boy gameboy gb rom cartridge emulator sm83 assembler sprites tiles games defgame write-rom compiler))
(import-markdown :bytecode-manual "docs/manual/bytecode-manual.md" :category :manual
                 :keywords (bytecode assembler assembly defasm vm instructions verifier asm-mode disassemble stack-machine))

(import-markdown :notebook-manual "docs/manual/notebook-manual.md" :category :manual
                 :keywords (notebook notebooks cells cell-value markdown literate tangle export html pdf commentary shift-return kitty-keys))

;;; Coverage is measured over what exists now; symbols defined later (user code, tests) are not counted.
(snapshot-core-symbols)
