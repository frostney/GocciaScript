#!/usr/bin/env python3
"""Checks scripts/engine/gcstress-tests.py and scripts/engine/artifact-roundtrip-tests.py (scripts/engine/testfile_sweep.py).

Against a stand-in runner, whose report for each file and run the file itself names, it checks what each script
prints and returns: a file whose two runs fail alike is FAIL and the sweep fails, never "OK"; a plain run that crashes
or times out is FAIL, and so is a path with no test file; a run that differs from a passing plain run, or crashes, is BAD; the cases each script accepts
(a case skipped under stress, a reclamation test passing fewer after a round trip) stay OK; and a test mode set in the
caller's environment does not reach the plain run. It also checks the exit status of scripts/engine/gc-stress-ci.py,
which runs the first script in CI.

Given a built GocciaTestRunner, it also runs both scripts with it over a failing file, which each must report FAIL,
and over tests/language/modules/source-phase-experimental, whose files need their goccia.json's
experimental-js-module-source and so passed only by failing alike before the scripts ran GocciaTestRunner: each must
print "OK tests (<n> files)" for all of them.

Usage: testfile-sweep-test.py [GocciaTestRunner binary]"""
import contextlib, importlib.util, io, json, os, re, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
GCSTRESS = os.path.join(HERE, 'gcstress-tests.py')
ROUNDTRIP = os.path.join(HERE, 'artifact-roundtrip-tests.py')
sys.path.insert(0, HERE)
import testfile_sweep

# The stand-in runner: checks it was called as the sweep calls GocciaTestRunner, picks the run from the environment
# (round trip, stressed or plain) and prints the report the file's first line names for that run, or crashes or
# hangs as it says.
FAKE_RUNNER = r'''#!/usr/bin/env python3
import json, os, sys, time
args = sys.argv[1:]
assert args[:4] == ['-P', '--no-progress', '--timeout=0', '--output=compact-json'], args
spec = json.loads(open(args[4]).readline().split('sweep-test:', 1)[1])
if os.environ.get('GOCCIA_ARTIFACT_ROUNDTRIP') == '1':
    run = 'roundtrip'
elif os.environ.get('GOCCIA_GC_VERIFY') == '1':
    assert os.environ.get('GOCCIA_NURSERY_KB') == '16', 'stressed without a small nursery'
    run = 'stressed'
else:
    run = 'plain'
r = spec.get(run, spec['plain'])
if 'crash' in r:
    sys.stderr.write(r['crash'] + '\n')
    sys.exit(70)
if 'hang' in r:
    time.sleep(1000)
f = {'fileName': args[4], 'ok': True, 'passed': r.get('passed', 0), 'failed': r.get('failed', 0),
     'skipped': r.get('skipped', 0), 'suiteErrors': r.get('suiteErrors', 0), 'totalTests': r.get('total', 0),
     'errorMessage': r.get('error', ''), 'failedTests': []}
f.pop(r.get('drop'), None)
print(json.dumps({'ok': not r.get('exit'), 'error': {'message': 'snapshot'} if r.get('exit') else None, 'files': [f]}))
sys.exit(r.get('exit', 0))
'''

PASS3 = {'passed': 3, 'total': 3}
SUITE_ERROR = {'error': 'SyntaxError: A source text module has no source phase representation'}
# name: (the file's runs, what gcstress-tests.py reports, what artifact-roundtrip-tests.py reports)
CASES = {
    # the trap: both runs fail with the same suite error
    'fail-alike.js': ({'plain': SUITE_ERROR}, 'FAIL', 'FAIL'),
    'failed-test-alike.js': ({'plain': {'passed': 2, 'failed': 1, 'total': 3}}, 'FAIL', 'FAIL'),
    'suite-errors-alike.js': ({'plain': {'passed': 2, 'suiteErrors': 1, 'total': 2}}, 'FAIL', 'FAIL'),
    'plain-crash.js': ({'plain': {'crash': 'Engine fault: bad cell'}}, 'FAIL', 'FAIL'),
    'pass-alike.js': ({'plain': PASS3}, 'OK', 'OK'),
    'other-differs.js': ({'plain': PASS3, 'stressed': {'passed': 2, 'failed': 1, 'total': 3},
                          'roundtrip': {'passed': 2, 'failed': 1, 'total': 3}}, 'BAD', 'BAD'),
    'other-crash.js': ({'plain': PASS3, 'stressed': {'crash': 'Engine fault: heap verification failed'},
                        'roundtrip': {'crash': 'artifact round trip: module rejected'}}, 'BAD', 'BAD'),
    'other-file-error.js': ({'plain': PASS3, 'stressed': dict(PASS3, **SUITE_ERROR),
                             'roundtrip': dict(PASS3, **SUITE_ERROR)}, 'BAD', 'BAD'),
    # a case skipped under stress (Goccia.build.gcStress) is passed+skipped together; the round trip compares exactly
    'skipped-under-stress.js': ({'plain': PASS3, 'stressed': {'passed': 2, 'skipped': 1, 'total': 3},
                                 'roundtrip': {'passed': 2, 'skipped': 1, 'total': 3}}, 'OK', 'BAD'),
    # a reclamation test may pass fewer of the same total after a round trip
    'frame-released.js': ({'plain': PASS3, 'stressed': {'passed': 2, 'failed': 1, 'total': 3},
                           'roundtrip': {'passed': 2, 'failed': 1, 'total': 3}}, 'BAD', 'OK'),
    # but not with an error of its own
    'error-released.js': ({'plain': PASS3, 'roundtrip': {'passed': 2, 'failed': 1, 'total': 3, 'suiteErrors': 1}},
                          'OK', 'BAD'),
    # a setup hook that fails only under stress skips its tests, which alone would pass as skipped under stress
    'setup-error-under-stress.js': ({'plain': PASS3, 'stressed': {'skipped': 3, 'suiteErrors': 1, 'total': 3}},
                                    'BAD', 'OK'),
    # an error the runner ties to no file: a clean file entry beside a failing exit status
    'runner-error.js': ({'plain': dict(PASS3, exit=1)}, 'FAIL', 'FAIL'),
    'other-runner-error.js': ({'plain': PASS3, 'stressed': dict(PASS3, exit=1), 'roundtrip': dict(PASS3, exit=1)},
                              'BAD', 'BAD'),
    # a report without a field the sweep compares
    'missing-field.js': ({'plain': dict(PASS3, drop='suiteErrors')}, 'FAIL', 'FAIL'),
}

failures = []


def expect(label, cond, detail=''):
    if not cond:
        failures.append('%s%s' % (label, (': ' + detail) if detail else ''))


def run_script(script, runner, paths, env=None):
    p = subprocess.run([sys.executable, script, runner, '4'] + paths, capture_output=True, text=True,
                       env=dict(os.environ, **(env or {})), timeout=600)
    return p.returncode, p.stdout, p.stderr


def reported(stdout):
    """{file name: 'FAIL' | 'BAD' | 'TIMEOUT'} and the OK line's count, or None without one"""
    kinds = {}
    for line in stdout.splitlines():
        m = re.match(r'(FAIL|BAD|TIMEOUT) (\S+?): ', line)
        if m:
            kinds[os.path.basename(m.group(2))] = m.group(1)
    ok = re.search(r'^OK tests \((\d+) files\)$', stdout, re.M)
    return kinds, (int(ok.group(1)) if ok else None)


def stand_in_cases(work):
    runner = os.path.join(work, 'fake-runner')
    with open(runner, 'w') as f:
        f.write(FAKE_RUNNER)
    os.chmod(runner, 0o755)
    files = os.path.join(work, 'files')
    os.makedirs(files)
    for name, (spec, _, _) in CASES.items():
        with open(os.path.join(files, name), 'w') as f:
            f.write('// sweep-test: %s\n' % json.dumps(spec))
    for script, column in ((GCSTRESS, 1), (ROUNDTRIP, 2)):
        tag = os.path.basename(script)
        # each case on its own: the exit status and the OK line follow from that file alone
        for name, case in CASES.items():
            want = case[column]
            rc, out, err = run_script(script, runner, [os.path.join(files, name)])
            kinds, ok = reported(out)
            label = '%s %s' % (tag, name)
            if want == 'OK':
                expect(label, rc == 0 and ok == 1 and not kinds, 'exit %d, stdout %r, stderr %r' % (rc, out, err[-300:]))
            else:
                expect(label, rc == 1 and ok is None and kinds.get(name) == want,
                       'want %s: exit %d, stdout %r, stderr %r' % (want, rc, out, err[-300:]))
        # all together: one FAIL or BAD fails the whole sweep, and every file is reported
        rc, out, _ = run_script(script, runner, [files])
        kinds, ok = reported(out)
        expect('%s whole directory' % tag, rc == 1 and ok is None and
               kinds == {n: c[column] for n, c in CASES.items() if c[column] != 'OK'}, 'exit %d, stdout %r' % (rc, out))
        # a path with no test file (a mistyped one) fails the sweep, beside a file that passes too
        missing = os.path.join(files, 'no-such-directory')
        for paths in ([missing], [os.path.join(files, 'pass-alike.js'), missing]):
            rc, out, _ = run_script(script, runner, paths)
            kinds, ok = reported(out)
            expect('%s missing path' % tag, rc == 1 and ok is None and kinds == {'no-such-directory': 'FAIL'},
                   'exit %d, stdout %r' % (rc, out))
        # a test mode in the caller's environment does not reach the plain run
        rc, out, _ = run_script(script, runner, [os.path.join(files, 'other-differs.js')],
                                {'GOCCIA_GC_VERIFY': '1', 'GOCCIA_NURSERY_KB': '16', 'GOCCIA_ARTIFACT_ROUNDTRIP': '1'})
        kinds, _ = reported(out)
        expect('%s caller environment' % tag, kinds.get('other-differs.js') == 'BAD', 'stdout %r' % out)
    # past the time limit (two seconds here): a plain run is FAIL, the other run TIMEOUT where the mode is slow by nature
    # (GC stress) and BAD where it is not (the round trip)
    for name, spec, slow_mode, want in (('plain-hang.js', {'plain': {'hang': True}}, True, 'FAIL'),
                                        ('slow-hang.js', {'plain': PASS3, 'roundtrip': {'hang': True}}, True, 'TIMEOUT'),
                                        ('other-hang.js', {'plain': PASS3, 'roundtrip': {'hang': True}}, False, 'BAD')):
        path = os.path.join(files, name)
        with open(path, 'w') as f:
            f.write('// sweep-test: %s\n' % json.dumps(spec))
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            rc = testfile_sweep.sweep(runner, [path], 1, 'other', {'GOCCIA_ARTIFACT_ROUNDTRIP': '1'}, 2,
                                      lambda path, a, b: None, slow_mode)
        kinds, ok = reported(out.getvalue())
        expect('time limit, %s' % name, kinds == {name: want} and (rc, ok) == ((0, 1) if want == 'TIMEOUT' else (1, None)),
               'exit %d, stdout %r' % (rc, out.getvalue()))


def ci_exit_cases(work):
    """gc-stress-ci.py's exit status, which gc-stress.yml files its issue on: findings win over what went unchecked"""
    spec = importlib.util.spec_from_file_location('gc_stress_ci', os.path.join(HERE, 'gc-stress-ci.py'))
    ci = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(ci)
    ci.run_regress = lambda goccia: []
    ci.run_test262 = lambda *args: {}
    out_dir = os.path.join(work, 'ci')
    argv = sys.argv
    sys.argv = ['gc-stress-ci.py', '--suite-dir=unused', '--out-dir=' + out_dir]
    try:
        for bad, unchecked, want in (([], [], 0), (['BAD a.js: x'], [], 1), ([], ['FAIL b.js: y'], 2),
                                     (['BAD a.js: x'], ['FAIL b.js: y'], 1)):
            ci.run_tests = lambda *args: (bad, [], unchecked)
            rc = None
            try:
                with contextlib.redirect_stdout(io.StringIO()):
                    ci.main()
            except SystemExit as e:
                rc = e.code
            report = open(os.path.join(out_dir, 'report.md')).read()
            expect('gc-stress-ci.py with %r and %r' % (bad, unchecked),
                   rc == want and all(l in report for l in bad) and ('b.js: y' in report) == bool(unchecked),
                   'want exit %d, got %r, report %r' % (want, rc, report))
    finally:
        sys.argv = argv


def real_runner_cases(runner, work):
    failing = os.path.join(work, 'real', 'fails.js')
    os.makedirs(os.path.dirname(failing))
    with open(failing, 'w') as f:
        f.write('test("fails in every run", () => { expect(1).toBe(2); });\n')
    target = os.path.join('tests', 'language', 'modules', 'source-phase-experimental')
    # the runner's own count, so the sweep's discovery cannot drift from it
    count = json.loads(subprocess.run([runner, '-P', '--no-progress', '--output=compact-json', target],
                                      capture_output=True, text=True, timeout=600).stdout)['totalFiles']
    for script in (GCSTRESS, ROUNDTRIP):
        tag = os.path.basename(script) + ' (GocciaTestRunner)'
        rc, out, err = run_script(script, runner, [failing])
        kinds, ok = reported(out)
        expect(tag + ' failing file', rc == 1 and ok is None and kinds.get('fails.js') == 'FAIL',
               'exit %d, stdout %r, stderr %r' % (rc, out, err[-300:]))
        rc, out, err = run_script(script, runner, [target])
        kinds, ok = reported(out)
        expect(tag + ' ' + target, rc == 0 and ok == count and count > 0 and not kinds,
               'want OK for %d files: exit %d, stdout %r, stderr %r' % (count, rc, out, err[-300:]))


work = tempfile.mkdtemp(prefix='testfile-sweep-test-')
try:
    stand_in_cases(work)
    ci_exit_cases(work)
    if len(sys.argv) > 1:
        real_runner_cases(os.path.abspath(sys.argv[1]), work)
finally:
    shutil.rmtree(work, ignore_errors=True)
for f in failures:
    print('FAILED %s' % f)
print('testfile-sweep-test: %s' % ('%d failed' % len(failures) if failures else 'passed'))
sys.exit(1 if failures else 0)
