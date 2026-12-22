#!/usr/bin/env python3
"""Bytecode files round trip over GocciaScript's own test suite.

Every test file under the given paths (GocciaTestRunner's discovery: the script extensions, child directories named
node_modules, helpers or fixtures skipped; a path may also name one file) runs through GocciaTestRunner twice, each
under its goccia.json as the suite's CI runs it (scripts/engine/testfile_sweep.py): as is, and with
GOCCIA_ARTIFACT_ROUNDTRIP=1, which writes every compiled Script and module to a bytecode file (Goccia.Artifact),
reads it back and verifies it before it runs. A file whose plain run passed and whose round trip differs from it, is
rejected ("artifact round trip: ... rejected") or crashes is a gap in the format, the reader or the verifier: BAD. A
file whose plain run did not pass is FAIL, since two runs that fail alike say nothing about bytecode files.

A reclamation test (RECLAIM) may pass fewer of its tests after the round trip.

Prints one line per such file, "FAIL <file>: <why>" or "BAD <file>: <what>", and "TIMEOUT <file>" for one whose
round-trip run outlasted TIMEOUT_S, then "OK tests (<n> files)" when no file is FAIL or BAD. Exits 1 when one is.

Usage: artifact-roundtrip-tests.py <GocciaTestRunner binary> [jobs] [path ...]   (default path: tests)"""
import re, sys

import testfile_sweep

RUNNER = sys.argv[1]
JOBS = int(sys.argv[2]) if len(sys.argv) > 2 else 12
PATHS = sys.argv[3:] or ['tests']
TIMEOUT_S = 120
# Tests that a dropped value is reclaimed while its frame is suspended or alive. A bytecode file's suspensions keep
# every register (the verifier drops the compiler's live counts, which it cannot check), so after a round trip such
# a file may pass fewer of its tests, never more, with the same total.
RECLAIM = re.compile(r'(-released|releases-dead-registers)\.[a-z]+$')
FIELDS = ('passed', 'failed', 'skipped', 'total', 'suiteErrors', 'error')


def compare(path, plain, tripped):
    same = lambda *fields: all(plain[f] == tripped[f] for f in fields)
    if RECLAIM.search(path) and same('total', 'suiteErrors', 'error') and tripped['passed'] <= plain['passed']:
        return None
    run_key = lambda r: tuple(r[f] for f in FIELDS)
    if run_key(plain) != run_key(tripped):
        return 'results differ (%s): plain %s, round trip %s' % (', '.join(FIELDS), run_key(plain), run_key(tripped))
    return None


sys.exit(testfile_sweep.sweep(RUNNER, PATHS, JOBS, 'round-trip', {'GOCCIA_ARTIFACT_ROUNDTRIP': '1'}, TIMEOUT_S,
                              compare))
