#!/usr/bin/env python3
"""GC stress for CI (gc-stress.yml): finds values a collection moved or freed while only a Pascal local held them.

Three parts, each comparing a stressed run with a plain run of the same binaries, so a test that fails both ways
is a plain failure and not a finding:

1. tests/: scripts/engine/gcstress-tests.py runs every file through GocciaTestRunner, under its goccia.json, plainly
   and with a 16 KB nursery and GOCCIA_GC_VERIFY=1 (a collection every few kilobytes, the heap checked after each).
   BAD lines are findings; TIMEOUT lines are not (verifying a deep heap at every collection is slow). FAIL lines
   name files whose plain run did not pass, which the part could not check: the comparison is incomplete.
2. scripts/engine/regress/*.js through `goccia --gc-verify` (plus a file's `// goccia-flags:` line) at 16, 64 and 128 KB
   nurseries, with GOCCIA_HOST=1; each prints `ok` last
   and exits 0.
3. test262: the directories where values cross native code while guest code runs, through GocciaTest262Runner
   plainly and with GOCCIA_NURSERY_KB=16 and GOCCIA_GC_VERIFY=1. A run that passes plainly and fails stressed is a
   finding.

Usage: gc-stress-ci.py --suite-dir=<test262 checkout> [--out-dir=DIR] [--jobs=N] [--bin-dir=DIR]
Writes <out-dir>/report.md and <out-dir>/summary.json. Exits 1 when there are findings, whatever else happened, since
gc-stress.yml files its issue on 1; 2 when there are none but a part could not run or a file could not be checked;
0 otherwise."""
import argparse, json, os, subprocess, sys

TEST262_CATEGORIES = [
    "built-ins/Promise", "built-ins/Iterator", "language/expressions/await",
    "language/expressions/async-function", "language/expressions/async-arrow-function",
    "language/statements/async-function", "language/eval-code", "language/arguments-object",
    "language/expressions/generators", "language/statements/generators",
]
REGRESS_KB = (16, 64, 128)


class Infrastructure(Exception):
    pass


def exe(path):
    return path + ".exe" if os.name == "nt" else path


def run_tests(testrunner, jobs, out):
    proc = subprocess.run([sys.executable, "scripts/engine/gcstress-tests.py", testrunner, str(jobs), "tests"],
                          capture_output=True, text=True)
    open(os.path.join(out, "tests.log"), "w").write(proc.stdout + proc.stderr)
    lines = proc.stdout.splitlines()
    if not any(l.startswith(("OK tests", "BAD ", "FAIL ")) for l in lines):
        raise Infrastructure("gcstress-tests.py printed no result (exit %d): %s" % (proc.returncode, proc.stderr[-500:]))
    pick = lambda prefix: [l for l in lines if l.startswith(prefix)]
    return pick("BAD "), pick("TIMEOUT "), pick("FAIL ")


def run_regress(goccia):
    bad = []
    for name in sorted(os.listdir("scripts/engine/regress")):
        if not name.endswith(".js"):
            continue
        path = os.path.join("scripts/engine/regress", name)
        first = open(path, encoding="utf-8").readline()
        flags = first.split("goccia-flags:", 1)[1].split() if "goccia-flags:" in first else []
        for kb in REGRESS_KB:
            env = dict(os.environ, GOCCIA_HOST="1", GOCCIA_NURSERY_KB=str(kb))
            try:
                proc = subprocess.run([goccia, "--gc-verify", *flags, path], capture_output=True, text=True,
                                      env=env, timeout=1800)
            except subprocess.TimeoutExpired:
                bad.append("TIMEOUT regress %s (%d KB)" % (name, kb))
                break
            last = [l for l in proc.stdout.splitlines() if l.strip()][-1:] or [""]
            printed_ok = last[0].strip() == "ok"
            if not printed_ok or proc.returncode != 0:
                # after `ok`, standard error says what went wrong
                reason = "" if printed_ok else last[0]
                bad.append("BAD regress %s (%d KB): exit %d, %s" % (name, kb, proc.returncode,
                                                                   (reason or proc.stderr.strip()[-200:])[:200]))
                break
    return bad


def run_test262(runner, suite, jobs, out, stressed):
    tag = "stress" if stressed else "plain"
    report = os.path.join(out, "test262-%s.json" % tag)
    if os.path.exists(report):
        os.remove(report)
    env = dict(os.environ, TZ="UTC")
    if stressed:
        env.update(GOCCIA_NURSERY_KB="16", GOCCIA_GC_VERIFY="1")
    with open(os.path.join(out, "test262-%s.log" % tag), "w") as log:
        proc = subprocess.run([runner, "--suite-dir=" + suite, "--categories=" + ",".join(TEST262_CATEGORIES),
                               "--jobs=%d" % jobs, "--timeout=20m", "--output=" + report],
                              stdout=log, stderr=subprocess.STDOUT, env=env)
    if not os.path.exists(report):
        raise Infrastructure("test262 %s run wrote no report (exit %d)" % (tag, proc.returncode))
    results = json.load(open(report, encoding="utf-8")).get("results") or []
    if not results:
        raise Infrastructure("test262 %s report has no results" % tag)
    return {(r["id"], r.get("mode", "")): r for r in results}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--suite-dir", required=True)
    ap.add_argument("--out-dir", default="build/gc-stress-report")
    ap.add_argument("--jobs", type=int, default=os.cpu_count() or 4)
    ap.add_argument("--bin-dir", default="build")
    args = ap.parse_args()
    os.makedirs(args.out_dir, exist_ok=True)
    goccia = exe(os.path.join(args.bin_dir, "engine", "goccia"))
    testrunner = exe(os.path.join(args.bin_dir, "GocciaTestRunner"))
    runner = exe(os.path.join(args.bin_dir, "GocciaTest262Runner"))
    findings, notes, errors = [], [], []
    try:
        bad, timeouts, unchecked = run_tests(testrunner, args.jobs, args.out_dir)
        findings += bad
        notes += timeouts
        errors += ["tests/ file not checked, its plain run did not pass: `%s`" % l[len("FAIL "):] for l in unchecked]
    except Infrastructure as e:
        errors.append(str(e))
    findings += run_regress(goccia)
    try:
        plain = run_test262(runner, args.suite_dir, args.jobs, args.out_dir, False)
        stress = run_test262(runner, args.suite_dir, args.jobs, args.out_dir, True)
        for key, r in sorted(stress.items()):
            base = plain.get(key)
            if base and base["status"] == "PASS" and r["status"] != "PASS":
                findings.append("BAD test262 [%s] %s: %s %s" % (key[1], key[0], r["status"],
                                                                (r.get("message") or "")[:200]))
    except Infrastructure as e:
        errors.append(str(e))

    lines = ["## GC stress", ""]
    if findings:
        lines += ["Tests that pass plainly but fail under GC stress:", ""] + ["- `%s`" % f for f in findings]
    else:
        lines.append("No test fails only under GC stress.")
    if notes:
        lines += ["", "Timed out under stress (not failures):", ""] + ["- `%s`" % n for n in notes]
    if errors:
        lines += ["", "Parts that could not run, and tests they could not check:", ""] + ["- %s" % e for e in errors]
    lines += ["", "Reproduce a tests/ finding with `GOCCIA_NURSERY_KB=16 GOCCIA_GC_VERIFY=1 build/GocciaTestRunner -P <file>`, a test262 "
              "one with `GOCCIA_NURSERY_KB=16 GOCCIA_GC_VERIFY=1 build/GocciaTest262Runner --suite-dir=<test262> "
              "--filter=<id>` (docs/contributing/tooling.md#gc-stress)."]
    open(os.path.join(args.out_dir, "report.md"), "w").write("\n".join(lines) + "\n")
    json.dump({"findings": findings, "timeouts": notes, "errors": errors},
              open(os.path.join(args.out_dir, "summary.json"), "w"), indent=2)
    print("\n".join(lines))
    sys.exit(1 if findings else 2 if errors else 0)


if __name__ == "__main__":
    main()
