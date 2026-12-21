#!/bin/sh
# Rebuild Writing-Game-Boy-Games.epub from the chapter sources (needs pandoc).
# A line {{file.lisp name ...}} in a chapter stands for those definitions, copied from ../../examples/gameboy/file.lisp, so that the
# book always shows the code of the games themselves; {{file.lisp *}} is the whole file.
cd "$(dirname "$0")" || exit 1
tmp=$(mktemp -d) || exit 1
trap 'rm -rf "$tmp"' EXIT
awk '
function flush_form() {
  if (form != "") { n = split(first, w, /[ ()]+/); names[++count] = w[3]; forms[count] = form; form = "" }
}
function include(file, wanted, k,    line, i, j, found, out) {
  count = 0; form = ""; whole = ""
  while ((getline line < file) > 0) {
    whole = whole line "\n"
    if (line ~ /^\(/) { flush_form(); first = line; form = line "\n" }
    else if (line ~ /^ / && form != "") form = form line "\n"
    else flush_form()
  }
  flush_form(); close(file)
  if (whole == "") { print "cannot read " file > "/dev/stderr"; bad = 1; return }
  if (wanted[2] == "*") { printf "```lisp\n%s```\n", whole; return }
  out = ""
  for (i = 2; i <= k; i++) {
    found = 0
    for (j = 1; j <= count; j++) if (names[j] == wanted[i]) { out = out (out == "" ? "" : "\n") forms[j]; found = 1; break }
    if (!found) { print file " has no definition of " wanted[i] > "/dev/stderr"; bad = 1 }
  }
  printf "```lisp\n%s```\n", out
}
FNR == 1 { print "" }                    # a heading needs an empty line before it
/^\{\{.*\}\}$/ { s = substr($0, 3, length($0) - 4); k = split(s, wanted, " "); include("../../examples/gameboy/" wanted[1], wanted, k); next }
{ print }
END { exit bad }
' front/preface.md ch*.md front/app*.md > "$tmp/book.md" || exit 1
pandoc meta.yaml "$tmp/book.md" -f markdown-smart -t epub3 --toc --toc-depth=2 --split-level=1 --css style.css \
  --epub-cover-image cover.png --resource-path=. --syntax-highlighting=tango -o Writing-Game-Boy-Games.epub
