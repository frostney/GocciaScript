"""Runs every test file under GocciaScript's own tests twice through GocciaTestRunner, plainly and under a test mode
the environment switches on, and compares the two runs: the sweep that scripts/engine/gcstress-tests.py (GC stress)
and scripts/engine/artifact-roundtrip-tests.py (bytecode files) share.

Each run is `GocciaTestRunner -P --no-progress --timeout=0 --output=compact-json <file>`, the runner and the
options the suite's own CI uses, so the file runs under its goccia.json as it does there: compatibility and
experimental flags, permissions, node_modules packages, virtual modules and globals. Only the environment differs
between the two runs.

A file is reported as
  FAIL <file>: ...     its plain run did not pass (a failed test, a suite error, a file error, a crash or a timeout),
                       so the comparison says nothing about it: two runs that fail the same way agree;
  BAD <file>: ...      its plain run passed and the other run differs from it, or crashes;
  TIMEOUT <file>: ...  the other run outlasted the sweep's time limit, in a sweep whose mode is slow by nature
                       (slow_mode: not a failure); in any other sweep that is BAD.
"OK tests (<n> files)" follows when no file is FAIL or BAD, and the sweep exits 1 when one is. A path that names no
test file (a mistyped one) is "FAIL <path>: no test files" too."""
import json, os, subprocess
from concurrent.futures import ThreadPoolExecutor

EXTS = ('.js', '.jsx', '.ts', '.tsx', '.mjs', '.mts')
# GocciaTestRunner's discovery (TEST_DISCOVERY_EXCLUDED_DIRECTORIES) prunes child directories with these names as it walks
EXCLUDED_DIRS = ('node_modules', 'helpers', 'fixtures')
MEM_KB = 4000000  # address-space cap, as the reference runs have
# the switches a sweep sets for its second run, cleared for the first so the caller's environment cannot stress both
MODE_VARIABLES = ('GOCCIA_NURSERY_KB', 'GOCCIA_NURSERY_MB', 'GOCCIA_GC_VERIFY', 'GOCCIA_ARTIFACT_ROUNDTRIP')


def discover(root):
    """GocciaTestRunner's test files under root, or root itself when it names a file"""
    if os.path.isfile(root):
        return [root]
    out = []
    for d, subdirs, files in os.walk(root):
        subdirs[:] = sorted(s for s in subdirs if s not in EXCLUDED_DIRS)
        out += [os.path.join(d, f) for f in sorted(files) if f.endswith(EXTS)]
    return out


def run(runner, path, mode_env, timeout_s):
    """One run of one file: {'status': 'done', passed, failed, skipped, total, suiteErrors, error}, or
    {'status': 'crash', rc, msg} when the runner printed no report, or {'status': 'timeout'}"""
    env = dict(os.environ)
    for name in MODE_VARIABLES:
        env.pop(name, None)
    env.update(mode_env)
    args = [runner, '-P', '--no-progress', '--timeout=0', '--output=compact-json', path]
    try:
        p = subprocess.run(['bash', '-c', 'ulimit -v %d; exec "$@"' % MEM_KB, 'runner'] + args, env=env,
                           capture_output=True, timeout=timeout_s)
    except subprocess.TimeoutExpired:
        return {'status': 'timeout'}
    out = p.stdout.decode('utf-8', 'replace')
    err = p.stderr.decode('utf-8', 'replace')
    try:
        report = json.loads(out)
        f, = report['files']
        r = {'status': 'done', 'passed': f['passed'], 'failed': f['failed'], 'skipped': f['skipped'],
             'total': f['totalTests'], 'suiteErrors': f['suiteErrors'], 'error': f['errorMessage']}
        if not (r['error'] or r['failed'] or r['suiteErrors']) and (p.returncode or not report['ok']):
            # an error the runner ties to no file, such as a snapshot it could not write back
            r['error'] = 'the runner exited %d: %s' % (p.returncode, (report['error'] or {}).get('message', ''))
        return r
    except (ValueError, KeyError, TypeError):
        # no report, or not one of a single file with these fields: an engine fault (a heap verification failure exits
        # 70) or a refused bytecode file ends the process
        lines = (out + err).strip().splitlines()
        named = [l for l in lines if 'artifact round trip' in l or 'Engine fault' in l]
        return {'status': 'crash', 'rc': p.returncode, 'msg': ((named or lines[-1:] or [''])[0])[:200]}


def plain_failure(r):
    """Why a plain run did not pass, or None when it passed"""
    if r['status'] == 'timeout':
        return 'timed out'
    if r['status'] == 'crash':
        return 'crashed (rc %s): %s' % (r['rc'], r['msg'])
    why = []
    if r['error']:
        why.append('file error: %s' % r['error'][:200])
    if r['suiteErrors']:
        why.append('%s suite error(s)' % r['suiteErrors'])
    if r['failed']:
        why.append('%s failed of %s' % (r['failed'], r['total']))
    return '; '.join(why) or None


def sweep(runner, paths, jobs, mode_name, mode_env, timeout_s, compare, slow_mode=False):
    """Runs every file under paths plainly and with mode_env; compare(path, plain, other) returns None when the runs
    agree or what differs. Prints the report and returns the exit status."""
    found = [(p, discover(p)) for p in paths]
    files = [f for _, fs in found for f in fs]
    empty = [(p, 'FAIL', 'no test files') for p, fs in found if not fs]

    def check(path):
        plain = run(runner, path, {}, timeout_s)
        why = plain_failure(plain)
        if why:
            return path, 'FAIL', 'the plain run did not pass, so the %s run was not compared: %s' % (mode_name, why)
        other = run(runner, path, mode_env, timeout_s)
        if other['status'] == 'timeout':
            return path, 'TIMEOUT' if slow_mode else 'BAD', '%s run past %d s' % (mode_name, timeout_s)
        if other['status'] == 'crash':
            return path, 'BAD', '%s run crashed (rc %s): %s' % (mode_name, other['rc'], other['msg'])
        differs = compare(path, plain, other)
        return path, ('BAD' if differs else None), differs

    with ThreadPoolExecutor(jobs) as ex:
        results = empty + list(ex.map(check, files))
    for kind in ('TIMEOUT', 'FAIL', 'BAD'):
        for path, k, why in results:
            if k == kind:
                print('%s %s: %s' % (kind, path, why))
    failing = [r for r in results if r[1] in ('FAIL', 'BAD')]
    if not failing:
        print('OK tests (%d files)' % len(files))
    return 1 if failing else 0

