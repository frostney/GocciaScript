#!/usr/bin/env python3
"""GC stress over GocciaScript's own test suite.

Every test file under the given paths (GocciaTestRunner's discovery: the script extensions, child directories named
node_modules, helpers or fixtures skipped; a path may also name one file) runs through GocciaTestRunner twice, each
under its goccia.json as the suite's CI runs it (scripts/engine/testfile_sweep.py): as is, and with a small nursery
(GOCCIA_NURSERY_KB, default 16) and GOCCIA_GC_VERIFY=1, which collects every few kilobytes and checks the heap
after each collection. A file whose plain run passed and whose stressed run differs from it, crashes or stops at a
heap verification failure is a GC bug (a value read through a pointer an allocation moved, a root the collector
missed): BAD. A file whose plain run did not pass is FAIL, since two runs that fail alike say nothing about the
collector.

GOCCIA_GC_VERIFY makes Goccia.build.gcStress true (ADR 0241), so a file may skip a case under stress that passes
plainly: the runs are compared on failures, the passed and skipped tests together, the total, the suite errors and
the file's error (a setup hook that fails under stress skips its suite's tests and counts there).

Prints one line per such file, "FAIL <file>: <why>" or "BAD <file>: <what>", and "TIMEOUT <file>" for one whose
stressed run outlasted TIMEOUT_S (not a failure: verifying the heap at every collection of a deep structure is
slow), then "OK tests (<n> files)" when no file is FAIL or BAD. Exits 1 when one is.

The run uses a copy of the given binary, made in a temporary directory at the start and removed at the end, so a
rebuild of build/GocciaTestRunner while the run goes on (the build replaces that file) does not fail the remaining
files.

Usage: gcstress-tests.py <GocciaTestRunner binary> [jobs] [path ...]   (default path: tests)"""
import os, shutil, sys, tempfile

import testfile_sweep

GIVEN_RUNNER = sys.argv[1]
JOBS = int(sys.argv[2]) if len(sys.argv) > 2 else 12
PATHS = sys.argv[3:] or ['tests']
KB = os.environ.get('GOCCIA_NURSERY_KB', '16')
TIMEOUT_S = 600   # a stressed run verifies the heap at every collection
FIELDS = ('failed', 'total', 'suiteErrors', 'error')


def compare(path, plain, stressed):
    # a case the file skips under stress (Goccia.build.gcStress) counts as passed plainly and as skipped stressed
    run_key = lambda r: ((r['passed'] or 0) + (r['skipped'] or 0),) + tuple(r[f] for f in FIELDS)
    if run_key(plain) != run_key(stressed):
        return 'results differ (passed+skipped, %s): plain %s, stressed %s' % (
            ', '.join(FIELDS), run_key(plain), run_key(stressed))
    return None


work = tempfile.mkdtemp(prefix='gcstress-tests-')
try:
    runner = os.path.join(work, os.path.basename(GIVEN_RUNNER))
    shutil.copy2(GIVEN_RUNNER, runner)
    status = testfile_sweep.sweep(runner, PATHS, JOBS, 'stressed (%s KB)' % KB,
                                  {'GOCCIA_NURSERY_KB': KB, 'GOCCIA_GC_VERIFY': '1'}, TIMEOUT_S, compare,
                                  slow_mode=True)
finally:
    shutil.rmtree(work, ignore_errors=True)
sys.exit(status)
