#!/usr/bin/env python3
"""compare.py [results-neogenera.txt results-native.txt]  -- table of NeoGenera time, native time and the slowdown factor."""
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
