#!/usr/bin/env python3
"""Run the ANSI ansi-test suite against NeoGenera and write a report.

Usage: tests/ansi/run.py [--report docs/ANSI-TEST.md]   (normally `make ansi-test`)

tests/ansi/run.lisp loads the suite and runs the tests one at a time, logging each to build/ansi-results/results.tsv.
This supervisor restarts it until every test has a result:
  * when the program dies (a crash, or an error that escapes the harness) while a test is running, that test is
    recorded as CRASH;
  * when no test finishes for HANG_SECONDS, the program is killed and the running test is recorded as HANG;
  * when a failing test leaves the system damaged, run.lisp exits by itself and a fresh image carries on.
The program runs in the suite's sandbox/ directory, because the tests that create files name them relative to
*default-pathname-defaults* and this system's file functions resolve relative names against the working directory.
A restarted program skips the tests that already have a result.
NG_ANSI_ONLY (see run.lisp), NG_ANSI_RESULTS and NG_ANSI_HANG_SECONDS run a subset into its own directory.
"""
import argparse, collections, os, re, subprocess, sys, time

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
ANSI = os.path.join(ROOT, "build", "ansi-test")
OUT = os.environ.get("NG_ANSI_RESULTS") or os.path.join(ROOT, "build", "ansi-results")   # another directory for a subset
RESULTS = os.path.join(OUT, "results.tsv")
HANG_SECONDS = int(os.environ.get("NG_ANSI_HANG_SECONDS") or 120)
MAX_RUNS = 500


def read_results():
    """(ordered dict name -> final status, name of a test that started but has no result)"""
    status, running = collections.OrderedDict(), None
    if os.path.exists(RESULTS):
        with open(RESULTS, encoding="utf-8", errors="replace") as f:
            for line in f:
                tag, _, name = line.rstrip("\n").partition("\t")
                if tag == "START":
                    running = name
                elif tag == "DAMAGED":
                    pass
                else:
                    status[name] = tag
                    if name == running:
                        running = None
    return status, running


def log(tag, name):
    with open(RESULTS, "a", encoding="utf-8") as f:
        f.write(f"{tag}\t{name}\n")


def run_once(env):
    """Run run.lisp until it exits or hangs; return its exit code, or None for a hang."""
    with open(os.path.join(OUT, "stdout.txt"), "a") as so:
        p = subprocess.Popen([os.path.join(ROOT, "build", "neogenera"), "-i", os.path.join(ROOT, "build", "neogenera.img"),
                              "--no-toplevel", "--load", os.path.join(ROOT, "tests", "ansi", "run.lisp")],
                             cwd=os.path.join(ANSI, "sandbox"), env=env, stdout=so, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL)
        last_size, last_change = -1, time.time()
        while p.poll() is None:
            time.sleep(1)
            size = os.path.getsize(RESULTS) if os.path.exists(RESULTS) else 0
            if size != last_size:
                last_size, last_change = size, time.time()
            elif time.time() - last_change > HANG_SECONDS:
                p.kill()
                p.wait()
                return None
        return p.returncode


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--report", help="write a Markdown report here")
    ap.add_argument("--fresh", action="store_true", help="discard earlier results")
    ap.add_argument("--report-only", action="store_true", help="write the report from the existing results")
    args = ap.parse_args()
    if not os.path.isdir(ANSI):
        sys.exit(f"{ANSI} is missing (make ansi-test fetches it)")
    os.makedirs(OUT, exist_ok=True)
    if args.fresh:
        for f in ("results.tsv", "failures.txt", "stdout.txt", "load-errors.tsv"):
            if os.path.exists(os.path.join(OUT, f)):
                os.remove(os.path.join(OUT, f))
    env = dict(os.environ, NG_ANSI_DIR=ANSI + "/", NG_ANSI_LOG=RESULTS, NG_ANSI_OUT=os.path.join(OUT, "failures.txt"),
               NG_ANSI_LOAD=os.path.join(OUT, "load-errors.tsv"))
    stuck = 0
    for runs in range(1, 0 if args.report_only else MAX_RUNS + 1):
        before = len(read_results()[0])
        code = run_once(env)
        status, running = read_results()
        if running is not None:
            log("HANG" if code is None else "CRASH", running)
            print(f"run {runs}: {'hang' if code is None else 'crash (exit %s)' % code} in {running}", flush=True)
        elif code == 0:
            break
        elif code != 2:
            print(f"run {runs}: exited {code} between tests", flush=True)
        stuck = stuck + 1 if len(read_results()[0]) == before else 0
        if stuck >= 3:
            sys.exit("no progress in three runs; see build/ansi-results/stdout.txt")
    else:
        if not args.report_only:
            sys.exit(f"gave up after {MAX_RUNS} runs")

    status, _ = read_results()
    counts = collections.Counter(status.values())
    ran = sum(counts[k] for k in ("PASS", "FAIL", "ERROR", "CRASH", "HANG"))
    rate = 100.0 * counts["PASS"] / ran if ran else 0.0
    print(f"ansi-test: {counts['PASS']} of {ran} tests pass ({rate:.1f}%); " +
          ", ".join(f"{k.lower()} {counts[k]}" for k in ("FAIL", "ERROR", "CRASH", "HANG", "DISABLED") if counts[k]))
    if args.report:
        write_report(args.report, status, counts, ran, rate)


def missing_definitions():
    """(number of failing tests that mention a missing definition, Counter of (kind, name) -> failing tests)"""
    fp = os.path.join(OUT, "failures.txt")
    if not os.path.exists(fp):
        return 0, collections.Counter()
    with open(fp, encoding="utf-8", errors="replace") as f:
        blocks = re.split(r"\n(?=Test \S+ (?:failed|signalled))", f.read())
    pat = re.compile(r"The function (\S+) is undefined|The variable (\S+) is unbound|Unknown type specifier: ([^\"\]\n]+)")
    counts, mentioning = collections.Counter(), 0
    for b in blocks:
        seen = set()
        for m in pat.finditer(b):
            seen.add(("function", m.group(1)) if m.group(1) else ("variable", m.group(2)) if m.group(2)
                     else ("type", m.group(3).strip()))
        mentioning += bool(seen)
        counts.update(seen)
    return mentioning, counts


def write_report(path, status, counts, ran, rate):
    commit = subprocess.run(["git", "-C", ANSI, "log", "-1", "--format=%h (%cs)"], capture_output=True, text=True).stdout.strip()
    load_errors = []
    lp = os.path.join(OUT, "load-errors.tsv")
    if os.path.exists(lp):
        with open(lp, encoding="utf-8", errors="replace") as f:
            load_errors = [l.rstrip("\n").split("\t") for l in f if l.strip()]
    # failures by the directory of the test file are not recorded; group by test-name prefix instead
    groups = collections.defaultdict(collections.Counter)
    for name, st in status.items():
        groups[name.strip("|").split(".")[0]][st] += 1
    worst = sorted(groups.items(), key=lambda kv: -(sum(kv[1].values()) - kv[1]["PASS"] - kv[1]["DISABLED"]))
    with open(path, "w", encoding="utf-8") as o:
        o.write("# ansi-test report\n\n")
        o.write(f"Generated by `make ansi-test` from [ansi-test](https://gitlab.common-lisp.net/ansi-test/ansi-test) {commit}, "
                f"tests evaluated (not compiled).\n\n")
        o.write(f"**{counts['PASS']} of {ran} tests pass ({rate:.1f}%).**\n\n")
        o.write("| Result | Tests |\n|---|---|\n")
        for k, meaning in (("PASS", "passed"), ("FAIL", "wrong result, or an unexpected error inside the test"),
                           ("ERROR", "an error escaped the test framework"), ("CRASH", "the program died during the test"),
                           ("HANG", f"no result within {HANG_SECONDS} s"), ("DISABLED", "disabled by the suite's notes; not counted")):
            o.write(f"| {k} ({meaning}) | {counts[k]} |\n")
        o.write(f"\nTests are defined only if the file that holds them loads; {len(load_errors)} forms failed to load "
                "(listed in `build/ansi-results/load-errors.tsv`), so tests in those forms are missing from the totals above.\n\n")
        o.write("The harness (`tests/ansi/run.lisp`) loads the suite with its own loader and gives the suite's packages the "
                "standard view of COMMON-LISP; see the comment at its top for why.\n\n")
        mentioning, missing = missing_definitions()
        if missing:
            o.write(f"## Undefined names in failing tests\n\n{mentioning} of the {counts['FAIL']} failing tests report an undefined function or "
                    "variable, or an unknown type specifier (a test can report several).  A standard name here is missing from the "
                    "system; a test's own name (a structure accessor, a local variable) points at a bug in the operator that should "
                    "have defined or bound it.  The ones behind the most failures:\n\n"
                    "| Missing | Kind | Failing tests |\n|---|---|---|\n")
            for (kind, name), n in missing.most_common(40):
                o.write(f"| `{name}` | {kind} | {n} |\n")
            o.write("\n")
        o.write("## Operators with the most failing tests\n\n| Operator | Failing | Total |\n|---|---|---|\n")
        for g, c in worst[:60]:
            bad = sum(c.values()) - c["PASS"] - c["DISABLED"]
            if bad == 0:
                break
            o.write(f"| `{g}` | {bad} | {sum(c.values()) - c['DISABLED']} |\n")
        crashed = [n for n, s in status.items() if s in ("CRASH", "HANG")]
        if crashed:
            o.write("\n## Tests that crashed or hung\n\n" + "".join(f"* `{n}` ({status[n].lower()})\n" for n in crashed))


if __name__ == "__main__":
    main()
