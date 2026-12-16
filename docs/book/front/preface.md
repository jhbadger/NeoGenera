# Preface {.unnumbered}

NeoGenera is a Lisp environment in the spirit of the Symbolics Genera workstations of the 1980s: one live, introspectable system in which the Listener, editor, Inspector, debugger and hypertext documentation all share the same running image. Around that core it carries toolkits that Genera never had: statistics and data frames, symbolic mathematics, bioinformatics, a notebook interface, and compilers or interpreters for Pascal, C, Fortran, Oberon, Forth, Prolog and ZIL.

The system documents itself well. Its manuals are reference material, and each one answers the question "what does this command do?". This book answers a different question: how do you get work done with all of it? It follows a path from writing your first Common Lisp program, through debugging and metering, the window system and graphics, the Joshua rule system and the Statice database, to notebooks, data analysis, and the language toolkits.

## How the book is organised

**Part I, Foundations** (chapters 1 to 3) introduces the environment, Common Lisp as NeoGenera implements it, and the object, condition, macro and process machinery.

**Part II, The Programmer's Workbench** (chapters 4 to 6) covers developing programs, debugging and inspection, and metering and performance work.

**Part III, Windows and Pictures** (chapters 7 and 8) covers the window system and graphics.

**Part IV, Knowledge and Data** (chapters 9 and 10) covers Joshua and Statice.

**Part V, Notebooks, Data and Science** (chapters 11 to 14) covers the notebook interface, data analysis, mathematics and bioinformatics.

**Part VI, The Language Tool Kits** (chapters 15 to 20) covers Prolog, Forth, ZIL, Pascal, C, Fortran and Oberon.

Two appendices collect the behaviours that surprised us while writing, and the recipe for running examples headlessly.

## How the examples were checked

Every code example was run on a fresh build of NeoGenera 1.1.0, and the output shown is real output, sometimes trimmed (the text says when). The exceptions are things that only exist in the interactive window system: mouse actions, key bindings, and menus. Those are described from the manuals and source, and the text says so wherever it matters. Where the manuals and the running system disagreed, the book follows the running system and flags the difference in a **Gotcha**. Timings vary by machine; treat the ones in the performance chapter as shapes rather than promises.

## Conventions

Lisp source appears in blocks marked as Lisp; transcripts and output appear as plain text. A line beginning with a colon, such as `:doc`, is a Listener command. Callouts marked **Note**, **Tip** and **Gotcha** carry side information, shortcuts and traps. Each chapter ends with exercises and a pointer to the matching built-in manual, which you can open with `:doc name`.

## Building and starting

You need the source tree. Build once and start:

```text
make world
bin/neogenera --ui
```

Chapter 1 explains what you will see.
