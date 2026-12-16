#!/bin/sh
# Rebuild Mastering-NeoGenera.epub from the chapter sources (needs pandoc). Run from docs/book.
cd "$(dirname "$0")" || exit 1
python3 - <<'PY'
import glob,re
parts={1:("Part I: Foundations","The environment, Common Lisp as NeoGenera implements it, and the object, condition and process machinery."),
4:("Part II: The Programmer's Workbench","Developing programs, debugging and inspecting them, and measuring and improving their performance."),
7:("Part III: Windows and Pictures","The window system, and graphics from curves to grammar-of-graphics plots and 3-D."),
9:("Part IV: Knowledge and Data","Joshua for rules and reasoning, Statice for persistent objects."),
11:("Part V: Notebooks, Data and Science","Notebooks, statistics and data frames, mathematics and symbolic computation, bioinformatics."),
15:("Part VI: The Language Tool Kits","Prolog, Forth, ZIL, Pascal, C, Fortran and Oberon, living inside one Lisp image.")}
o=open('/tmp/ng-book.md','w')
def add(t): o.write(t.rstrip('\n')+"\n\n")
add(open('front/preface.md').read())
for n in range(1,21):
    if n in parts: add(f"# {parts[n][0]} {{.unnumbered}}\n\n{parts[n][1]}")
    for i,f in enumerate(sorted(glob.glob(f"ch{n:02d}-*.md"))):
        t=open(f).read()
        if i==0: t=re.sub(r'^# (.+)$',lambda m:f"# {n}. {m.group(1)}",t,count=1,flags=re.M)
        t=re.sub(r'(?m)^## Part [0-9]+: ','## ',t)
        add(t)
add(open('front/appA.md').read()); add(open('front/appB.md').read())
PY
pandoc meta.yaml /tmp/ng-book.md -f markdown-smart -t epub3 --toc --toc-depth=2 --split-level=1 --css style.css --epub-cover-image cover.png --resource-path=. --syntax-highlighting=tango -o Mastering-NeoGenera.epub
