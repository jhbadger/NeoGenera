# Appendix B: Running Examples Headlessly {.unnumbered}

Most examples in the book are plain Lisp files. To run one without the window system, use the kernel directly with the built image:

```text
build/neogenera -i build/neogenera.img --no-toplevel --load file.lisp
```

or `bin/neogenera --no-toplevel --load file.lisp`, which locates the image for you. Set `NG_SOURCE_ROOT` to the source tree if you run from elsewhere. The shipped examples run all at once with `make examples`, and each one prints a line that the harness checks.

**Gotcha.** A file given to `--load` on the kernel command line runs under the bootstrap evaluator, which is far slower than compiled code. For timing experiments, `load` the file from inside Lisp, or wrap hot code so that it is compiled first (see the performance chapter).

The window system can also be driven from a script with `make-wm`, `wm-feed`, `wm-run-events` and `screen-text`; chapter 7 shows how, and the book's screen captures were produced that way.
