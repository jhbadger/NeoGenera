#!/bin/sh
# run-neogenera.sh LANG NAME [ARGS...]   LANG = lisp | c | pascal | fortran | oberon | forth ;  NAME = fib sieve nbody mandel matmul
# Runs one benchmark inside NeoGenera and prints the program output plus the wall-clock time of the run.
# Environment: NG_DIR = the NeoGenera checkout (default: ../..), after `make world`.
here=$(cd "$(dirname "$0")" && pwd)
NG_DIR=${NG_DIR:-$here/../..}
lang=$1; name=$2; shift 2
args=""; for a in "$@"; do args="$args \"$a\""; done
input=$(echo "$@")     # Pascal and Fortran read their parameters from standard input
case $lang in
  lisp)    form="(progn (defvar cl-user::*bench-args* '($args)) (load \"$here/lisp/common.lisp\") (load \"$here/lisp/$name.lisp\"))" ;;
  c)       form="(progn (c-load-file \"$here/c/$name.c\") (bench-run (lambda () (c-execute :args '($args)))))" ;;
  pascal)  form="(progn (pascal-load-file \"$here/pascal/$name.pas\") (bench-run (lambda () (pascal-execute \"$name\" :input (make-string-input-stream \"$input\")))))" ;;
  fortran) form="(progn (f77-load-file \"$here/fortran/$name.f\") (bench-run (lambda () (f77:execute \"$name\" :input (make-string-input-stream \"$input\")))))" ;;
  oberon)  mod=$(printf %s "$name" | cut -c1 | tr a-z A-Z)$(printf %s "$name" | cut -c2-)     # fib -> Fib (portable: BSD sed has no \U)
           form="(progn (oberon-load-file \"$here/oberon/$name.mod\") (bench-run (lambda () (oberon-call \"$mod.Run $input ~\"))))" ;;
  forth)   form="(progn (setq *forth* (forth-make-world :memory-size 16777216)) (forth-load-file \"$here/forth/$name.fth\") (bench-run (lambda () (forth-eval \"$input RUN\"))))" ;;
  *) echo "unknown language $lang" >&2; exit 2 ;;
esac
# NG_INTEGERS=fixnum runs the C, Pascal and FORTRAN toolkits in their opt-in typed-integer mode (default: generic)
mode=${NG_INTEGERS:-generic}
case $mode in generic|fixnum) ;; *) echo "NG_INTEGERS must be generic or fixnum" >&2; exit 2 ;; esac
modeform="(progn (when (boundp '*c-integers*) (setq *c-integers* :$mode)) (when (boundp '*pascal-integers*) (setq *pascal-integers* :$mode)) (when (boundp '*f77-integers*) (setq *f77-integers* :$mode)))"
# bench-run times only the run (not loading/compiling the source), then prints "ELAPSED seconds"
prelude='(defun bench-run (thunk) (let ((t0 (get-internal-real-time))) (funcall thunk) (format t "~&ELAPSED ~,2F s (run only, compile excluded)~%" (/ (float (- (get-internal-real-time) t0)) internal-time-units-per-second))))'
cd "$NG_DIR" && NG_SOURCE_ROOT=. exec build/neogenera -i build/neogenera.img --no-toplevel --eval "$modeform" --eval "$prelude" --eval "$form"
