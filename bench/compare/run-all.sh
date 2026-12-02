#!/bin/bash
# run-all.sh neogenera|native [LANG ...]
#   neogenera : run every benchmark in sizes.txt inside NeoGenera   (NG_DIR = checkout, default ../..; needs `make world`)
#   native    : build with gcc / gfortran / fpc / sbcl and run the same sizes  (override with CC FC FPC SBCL)
#   neogenera-fixnum : the same, with the toolkits' opt-in typed-integer mode (NG_INTEGERS=fixnum; only the languages that
#                      have one: LANGS_FIXNUM, default "c").  Writes results-neogenera-fixnum.txt; compare with results-neogenera.txt.
# Writes results-<mode>.txt:  language kernel args seconds   (run only; compile time excluded).  Then: ./compare.py
here=$(cd "$(dirname "$0")" && pwd); cd "$here" || exit 1
mode=${1:-neogenera}; shift; want=" $* "
if [ "$mode" = neogenera-fixnum ]; then
  export NG_INTEGERS=fixnum
  [ "$want" = "  " ] && want=" ${LANGS_FIXNUM:-c} "
fi
CC=${CC:-cc}; FC=${FC:-gfortran}; FPC=${FPC:-fpc}; SBCL=${SBCL:-sbcl}
TIMEFORMAT='ELAPSED %R s'
out=results-$mode.txt; : > "$out"; mkdir -p build
while read -r lang name args; do
  case $lang in ''|\#*) continue;; esac
  [ "$want" != "  " ] && [[ "$want" != *" $lang "* ]] && continue
  printf '%-8s %-7s %-16s ' "$lang" "$name" "$args"
  if [ "$mode" = neogenera ] || [ "$mode" = neogenera-fixnum ]; then
    res=$(./run-neogenera.sh "$lang" "$name" $args 2>&1)
  else
    case $lang in
      oberon)  echo 'no native Oberon-07 compiler is assumed: skipped'; continue ;;
      forth)   echo 'no native Forth is assumed (try gforth by hand): skipped'; continue ;;
      c)       $CC -O2 -o build/c-$name c/$name.c -lm || continue
               res=$( { time ./build/c-$name $args; } 2>&1 ) ;;
      fortran) $FC -O2 -o build/f-$name fortran/$name.f || continue
               res=$( { time echo $args | ./build/f-$name; } 2>&1 ) ;;
      pascal)  mkdir -p build/pas; $FPC -O2 -Mobjfpc -FEbuild/pas -obuild/p-$name pascal/$name.pas >/dev/null || continue
               res=$( { time echo $args | ./build/p-$name; } 2>&1 ) ;;
      lisp)    res=$( BENCH_ARGS="$args" $SBCL --script lisp/$name.lisp $args 2>&1 )
               # the program echoes the arguments it actually used; a mismatch means it ran at the wrong (default) size
               used=$(echo "$res" | sed -n 's/^ARGS *//p' | head -1)
               if [ "$used" != "$args" ]; then echo "  ARGS MISMATCH: wanted '$args', program used '$used'" >&2
                 res="FAILED (arguments not passed)"; fi ;;
    esac
  fi
  secs=$(echo "$res" | sed -n 's/^ELAPSED \([0-9.]*\) s.*/\1/p' | tail -1)
  echo "${secs:-FAILED} s   $(echo "$res" | grep -v -E 'ELAPSED|^BENCH-RUN|^NIL$|^T$' | head -1)"
  echo "$lang $name $args | ${secs:-FAILED}" >> "$out"
done < sizes.txt
