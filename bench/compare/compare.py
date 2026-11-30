#!/usr/bin/env python3
"""compare.py [results-neogenera.txt results-native.txt]  -- table of NeoGenera time, native time and the slowdown factor.
If results-neogenera-fixnum.txt exists (run-all.sh neogenera-fixnum) a second table compares the toolkits' generic and :fixnum
integer modes."""
import sys
a, b = (sys.argv[1:3] + ["results-neogenera.txt", "results-native.txt"][len(sys.argv[1:3]):])[:2]
def load(f):
    d = {}
    for line in open(f):
        key, _, secs = line.rpartition("|")
        try: d[key.strip()] = float(secs)
        except ValueError: d[key.strip()] = None
    return d
ng, nat = load(a), load(b)
print(f"{'benchmark':<34}{'NeoGenera s':>12}{'native s':>10}{'slowdown':>10}")
for k, v in ng.items():
    n = nat.get(k)
    ratio = f"{v / n:9.1f}x" if v and n else "         -"
    print(f"{k:<34}{(f'{v:.2f}' if v else 'n/a'):>12}{(f'{n:.2f}' if n else 'n/a'):>10}{ratio}")

import os
if os.path.exists("results-neogenera-fixnum.txt"):
    fx = load("results-neogenera-fixnum.txt")
    print()
    print(f"{'benchmark':<34}{'generic s':>10}{'fixnum s':>10}{'speedup':>10}")
    for k, v in fx.items():
        g = ng.get(k)
        ratio = f"{g / v:9.2f}x" if v and g else "         -"
        print(f"{k:<34}{(f'{g:.2f}' if g else 'n/a'):>10}{(f'{v:.2f}' if v else 'n/a'):>10}{ratio}")
