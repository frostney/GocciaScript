#!/usr/bin/env python3
"""Checks what scripts/engine/gcstress.sh prints and its exit status: 0 only when every part ran and passed, 1 when
something is BAD or FAIL, 2 when nothing is but something is TIMEOUT or LEFT OUT, or the run could not start.

Runs a copy of the script in a temporary tree with a few files of each part, so it needs no build and takes seconds.
The engine and GocciaTestRunner are stand-ins that run the file they are given as a shell script: each bundle,
regression script and test file here says itself what the program prints and how it exits.

Usage: gcstress-test.py"""
import json, os, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
STAND_IN = '#!/bin/sh\nfor f; do :; done\nexec sh "$f"\n'
DIGEST = 'DIGEST 1:abc'


def report(passed, failed=0):
    """GocciaTestRunner's report of one file, as a shell command that prints it"""
    f = {'passed': passed, 'failed': failed, 'skipped': 0, 'suiteErrors': 0, 'totalTests': passed + failed,
         'errorMessage': ''}
    return "echo '%s'" % json.dumps({'ok': not failed, 'error': None, 'files': [f]})


# a run in which every part passes
PASSING = {
    'build/engine/goccia': STAND_IN,
    'build/GocciaTestRunner': STAND_IN,
    'scripts/engine/digests.txt': 'web-tooling-a | %s\n' % DIGEST,
    'wt/web-tooling-a.js': 'echo "%s"' % DIGEST,
    'js/jetstream-a.js': """echo '{"verificationPassed":true}'""",
    'awfy/awfy-a.js': """echo '{"verificationPassed":true}'""",
    'scripts/engine/regress/a.js': 'echo ok',
    'scripts/engine/regress/b.js': 'echo ok',
    'tests/a.js': report(3),
}
FOLDERS = {'GOCCIA_WT_DIR': 'wt', 'GOCCIA_JS_DIR': 'js'}
KILLED_SWEEP = 'import os\nprint("%s", end="", flush=True)\nos.kill(os.getpid(), 9)\n'

# name: (files changed (None: absent), folders changed (None: not set), exit status, OK lines, the other lines)
CASES = {
    'everything passes': ({}, {}, 0, 5, []),
    'everything passes, the AWFY bundles too': ({}, {'GOCCIA_AWFY_DIR': 'awfy'}, 0, 6, []),
    'a bundle folder has a space and a quote in its name': (
        {"j s'/jetstream-b.js": """echo '{"verificationPassed":true}'"""}, {'GOCCIA_JS_DIR': "j s'"}, 0, 5, []),
    # findings
    'a bundle crashes': ({'js/jetstream-a.js': 'echo fault; exit 70'}, {}, 1, 4, ['BAD jetstream-a: exit 70, fault']),
    'a bundle reports a wrong result': (
        {'js/jetstream-a.js': """echo '{"verificationPassed":false}'"""}, {}, 1, 4,
        ['BAD jetstream-a: {"verificationPassed":false}']),
    'a digest differs': ({'wt/web-tooling-a.js': 'echo "DIGEST 1:abd"'}, {}, 1, 4, ['BAD web-tooling-a: DIGEST 1:abd']),
    'a bundle without an expected digest prints none': (
        {'wt/web-tooling-b.js': 'echo done'}, {}, 1, 5, ['BAD web-tooling-b: done']),
    'a regression script fails': (
        {'scripts/engine/regress/b.js': 'echo wrong value'}, {}, 1, 4, ['BAD regress-b (16 KB): exit 0, wrong value']),
    'a regression script crashes after its ok': (
        {'scripts/engine/regress/b.js': 'echo ok; exit 70'}, {}, 1, 4, ['BAD regress-b (16 KB): exit 70, ok']),
    'a regression script fails at the largest nursery only': (
        {'scripts/engine/regress/b.js': '[ $GOCCIA_NURSERY_KB = 128 ] || echo ok'}, {}, 1, 4,
        ['BAD regress-b (128 KB): exit 0, ']),
    'the report is removed after a finding': (
        {'js/jetstream-a.js': 'echo fault; exit 70', 'scripts/engine/regress/b.js': 'rm -rf build/engine; echo ok'}, {},
        1, 4, ['BAD jetstream-a: exit 70, fault']),
    'a finding quotes bytes that are no text': (
        {'scripts/engine/regress/b.js': r"printf 'wrong \377\n'"}, {}, 1, 4,
        ['BAD regress-b (16 KB): exit 0, wrong \ufffd']),
    'a test file fails under stress only': (
        {'tests/b.js': 'if [ -n "$GOCCIA_GC_VERIFY" ]; then %s; else %s; fi' % (report(2, 1), report(3))}, {}, 1, 4,
        ['BAD tests/b.js: ...']),
    'a test file fails plainly': ({'tests/b.js': report(2, 1)}, {}, 1, 4, ['FAIL tests/b.js: ...']),
    # incomplete: 124 is what `timeout` exits with
    'a bundle times out': ({'js/jetstream-a.js': 'exit 124'}, {}, 2, 4, ['TIMEOUT jetstream-a: past 3600 s']),
    'a regression script times out': (
        {'scripts/engine/regress/b.js': 'exit 124'}, {}, 2, 4,
        ['TIMEOUT regress-b (16 KB): rerun it at 16, 64 and 128 KB']),
    'a test file times out': (
        {'scripts/engine/gcstress-tests.py': 'print("TIMEOUT tests/b.js: stressed (16 KB) run past 600 s")\n'
                                             'print("OK tests (2 files)")\n'}, {}, 2, 5,
        ['TIMEOUT tests/b.js: stressed (16 KB) run past 600 s']),
    'no bundle folder is set': (
        {}, {'GOCCIA_WT_DIR': None, 'GOCCIA_JS_DIR': None}, 2, 3,
        ['LEFT OUT Web Tooling bundles: GOCCIA_WT_DIR is not set',
         'LEFT OUT JetStream bundles: GOCCIA_JS_DIR is not set']),
    'one bundle folder is not set': (
        {}, {'GOCCIA_JS_DIR': None}, 2, 4, ['LEFT OUT JetStream bundles: GOCCIA_JS_DIR is not set']),
    'a bundle folder holds no bundles': (
        {'wt/web-tooling-a.js': None, 'wt/other.js': 'echo ok'}, {}, 2, 4,
        ['LEFT OUT Web Tooling bundles: GOCCIA_WT_DIR has no web-tooling-*.js: wt']),
    'a bundle with an expected digest is missing': (
        {'scripts/engine/digests.txt': 'web-tooling-a | %s\nweb-tooling-b | %s\n' % (DIGEST, DIGEST)}, {}, 2, 5,
        ['LEFT OUT Web Tooling bundles: GOCCIA_WT_DIR lacks web-tooling-b']),
    'a given AWFY folder holds no bundles': (
        {}, {'GOCCIA_AWFY_DIR': 'nowhere'}, 2, 5,
        ['LEFT OUT AWFY bundles: GOCCIA_AWFY_DIR has no awfy-*.js: nowhere']),
    'the test sweep ends with an error': (
        {'scripts/engine/gcstress-tests.py': 'raise SystemExit("no runner")\n'}, {}, 2, 4,
        ['LEFT OUT test files: gcstress-tests.py ended without a result (exit status 1)']),
    'the test sweep prints nothing and exits 0': (
        {'scripts/engine/gcstress-tests.py': ''}, {}, 2, 4,
        ['LEFT OUT test files: gcstress-tests.py ended without a result (exit status 0)']),
    'the test sweep is killed within a line': (
        {'scripts/engine/gcstress-tests.py': KILLED_SWEEP % 'TIMEOUT tests/b.js'}, {}, 2, 4,
        ['TIMEOUT tests/b.js', 'LEFT OUT test files: gcstress-tests.py ended without a result (exit status 137)']),
    'the report cannot be written': ({'scripts/engine/regress/b.js': 'rm -rf build/engine; echo ok'}, {}, 2, 5, []),
    # the stand-in's parents are `timeout`, the $( ) around it and the worker xargs started
    'a worker is killed': (
        {'scripts/engine/regress/b.js': 'worker=$(ps -o ppid= -p $(ps -o ppid= -p $PPID)); kill -9 $worker'}, {}, 2, 4,
        ['LEFT OUT regression scripts: 1 of 2 gave no result']),
    # a finding decides, whatever else is missing
    'a finding beside what is missing': (
        {'scripts/engine/gcstress-tests.py': KILLED_SWEEP % 'BAD tests/a.js: stressed run crashed',
         'scripts/engine/regress/a.js': 'exit 124'},
        {'GOCCIA_WT_DIR': None}, 1, 2,
        ['LEFT OUT Web Tooling bundles: GOCCIA_WT_DIR is not set',
         'TIMEOUT regress-a (16 KB): rerun it at 16, 64 and 128 KB', 'BAD tests/a.js: stressed run crashed',
         'LEFT OUT test files: gcstress-tests.py ended without a result (exit status 137)']),
    'the engine is not built': ({'build/engine/goccia': None}, {}, 2, None, []),
    'GocciaTestRunner is not built': ({'build/GocciaTestRunner': None}, {}, 2, None, []),
    'the nursery size is no number': ({}, {}, 2, None, []),
}
ARGUMENTS = {'the nursery size is no number': ['16k']}


def check(name, changed, folders, want_status, want_ok, want_lines):
    """What is wrong with the script's run of one case, or None"""
    with tempfile.TemporaryDirectory(prefix='gcstress-test-') as tree:
        engine = os.path.join(tree, 'scripts', 'engine')
        os.makedirs(engine)
        for script in ('gcstress.sh', 'gcstress-tests.py', 'testfile_sweep.py'):
            shutil.copy(os.path.join(HERE, script), engine)
        for path, text in dict(PASSING, **changed).items():
            path = os.path.join(tree, path)
            if text is None:
                continue
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, 'w') as f:
                f.write(text)
            os.chmod(path, 0o755)
        env = {k: v for k, v in os.environ.items() if not k.startswith('GOCCIA_')}
        env.update({k: v for k, v in dict(FOLDERS, **folders).items() if v is not None})
        p = subprocess.run(['bash', os.path.join(engine, 'gcstress.sh')] + ARGUMENTS.get(name, []), env=env,
                           capture_output=True, timeout=120)
        stdout, stderr = (b.decode('utf-8', 'replace') for b in (p.stdout, p.stderr))
        lines = [re.sub(r'^((?:BAD|FAIL) tests/b\.js: ).*', r'\1...', l) for l in stdout.splitlines()]
        want = [] if want_ok is None else ['ok: %d' % want_ok] + want_lines
        # what is left out is said at once too, on standard error
        said = [l for l in stderr.splitlines() if l.startswith('LEFT OUT')]
        if (p.returncode, lines, said) != (want_status, want, [l for l in want_lines if l.startswith('LEFT OUT')]):
            return '%s: want exit %d and %r\n  got exit %d and %r\n  standard error: %r' % (
                name, want_status, want, p.returncode, lines, stderr[-600:])


with ThreadPoolExecutor(4) as pool:
    failures = [f for f in pool.map(lambda name: check(name, *CASES[name]), CASES) if f]
for f in failures:
    print('FAILED %s' % f)
print('gcstress-test: %s' % ('%d of %d failed' % (len(failures), len(CASES)) if failures
                             else 'all %d cases passed' % len(CASES)))
sys.exit(1 if failures else 0)
