#!/usr/bin/env python3
"""test262 on the engine under GocciaScript's grading contract 4 (docs/test262.md).

- Every top-level category runs; no eligibility filter.
- Runs per file: module -> once (strict); raw -> once (non-strict, file as written, no harness);
  onlyStrict -> once (strict); noStrict -> once (non-strict); otherwise twice (non-strict, then strict).
- Harness files are separate non-strict global Scripts evaluated in one realm before the test:
  $262.js (the engine's host object), assert.js, sta.js, doneprintHandle.js for async tests, then the includes.
  A strict run puts '"use strict";\\n' in front of the test file only.
- The host (`goccia --test262`) prints one outcome line, "\\x1eGocciaT262 <json>", with kind
  ok | parse | throw | harness | compile | crash, the escaped value's constructor name read from data
  properties (name), and a message. The runner grades it:
  negative parse/resolution: kind parse and name == negative.type (parse errors precede evaluation);
  negative runtime: kind throw and name == negative.type; async: kind ok and the AsyncTestComplete marker;
  otherwise kind ok. A harness failure, a host crash (signal), a non-zero exit status, or a missing or
  unexpected outcome line is WRAPPER_INFRA.
- Each child process gets an RLIMIT_AS address-space cap where the platform lets it be lowered; where the
  platform refuses RLIMIT_AS (such as macOS), the runner notes it on stderr and runs without that cap.
- Exits non-zero with a message saying the runner (not the engine) is at fault when every run ends in
  WRAPPER_INFRA or when the host prints a record-separator (\\x1e) line that is not the expected mark.
- Report: upstream's JSON shape (summary with byMode and byCategory, results keyed by id and mode).

Usage: run262.py <test262 dir> <goccia binary> <out.json> [jobs] [path prefix ...]"""
import json
import multiprocessing
import os
import re
import resource
import subprocess
import sys
import time

HOST262 = '$262.js'   # the engine's host object, compiled into goccia (source/engine/prelude/test262host.js): passed by name
TIMEOUT_S = 20
MEM_BYTES = 3 << 30   # address-space cap; the engine maps its stacks lazily, so this is above upstream's 2 GiB heap limit
RECORD_SEP = '\x1e'
MARK = RECORD_SEP + 'GocciaT262 '

# Worker state initialized once per worker (supports both fork and macOS spawn).
_TEST = ''
_HARNESS = ''
_ENGINE = ''
_CAP_BYTES = None


def frontmatter(src):
    m = re.search(r'/\*---(.*?)---\*/', src, re.S)
    y = m.group(1) if m else ''

    def lst(key):
        mm = re.search(r'^\s*' + key + r':\s*\[(.*?)\]', y, re.M | re.S)
        if mm:
            return [x.strip() for x in mm.group(1).split(',') if x.strip()]
        mm = re.search(r'^\s*' + key + r':\s*\n((?:[ \t]+-[^\n]*\n?)+)', y, re.M)
        return [x.strip()[1:].strip() for x in mm.group(1).splitlines() if x.strip().startswith('-')] if mm else []

    neg = None
    mm = re.search(r'^\s*negative:\s*\n((?:[ \t]+\w+:[^\n]*\n?)+)', y, re.M)
    if mm:
        d = dict(re.findall(r'(\w+):\s*(\S+)', mm.group(1)))
        neg = (d.get('phase'), d.get('type'))
    return lst('includes'), set(lst('flags')), neg


def modes(flags):
    if 'module' in flags:
        return ['strict']
    if 'raw' in flags or 'noStrict' in flags:
        return ['non-strict']
    if 'onlyStrict' in flags:
        return ['strict']
    return ['non-strict', 'strict']


def probe_rlimit_as(limit_bytes=MEM_BYTES):
    """Check whether this platform lets a child process lower RLIMIT_AS.

    Returns (effective_cap_bytes, note). When RLIMIT_AS is unavailable or refused
    (as on macOS, where setrlimit(RLIMIT_AS, ...) raises ValueError), returns
    (None, reason) without touching the parent process's own limits."""
    if not hasattr(resource, 'RLIMIT_AS'):
        return None, 'RLIMIT_AS is not supported on this platform'
    try:
        soft, hard = resource.getrlimit(resource.RLIMIT_AS)
    except (ValueError, OSError) as e:
        return None, f'{type(e).__name__}: {e}'
    target = limit_bytes
    if hard != resource.RLIM_INFINITY and hard >= 0:
        target = min(target, hard)
    if soft != resource.RLIM_INFINITY and soft >= 0:
        target = min(target, soft)

    def _apply():
        resource.setrlimit(resource.RLIMIT_AS, (target, target))

    try:
        p = subprocess.run(
            [sys.executable, '-c', 'pass'],
            capture_output=True,
            timeout=10,
            preexec_fn=_apply,
            start_new_session=True,
        )
    except (subprocess.SubprocessError, ValueError, OSError) as e:
        reason = f'{type(e).__name__}: {e}'
        if isinstance(e, subprocess.SubprocessError):
            try:
                r2 = subprocess.run(
                    [sys.executable, '-c',
                     f'import resource; resource.setrlimit(resource.RLIMIT_AS, ({target}, {target}))'],
                    capture_output=True,
                    text=True,
                    timeout=10,
                )
                lines = (r2.stderr or '').strip().splitlines()
                if lines:
                    reason = lines[-1]
            except (subprocess.SubprocessError, OSError):
                pass
        return None, reason
    if p.returncode != 0:
        return None, f'child exited {p.returncode} under RLIMIT_AS={target}'
    return target, None


def find_outcome_line(out):
    """Find the last line in out starting with RECORD_SEP (\\x1e).

    Scans on '\\n' explicitly rather than str.splitlines(), because Python's
    str.splitlines() treats '\\x1e' itself as a line break.
    Returns (line_start, line_without_crlf) or (None, None)."""
    pos = len(out)
    while True:
        idx = out.rfind(RECORD_SEP, 0, pos)
        if idx < 0:
            return None, None
        if idx == 0 or out[idx - 1] == '\n':
            end = out.find('\n', idx)
            line = out[idx:] if end < 0 else out[idx:end]
            if line.endswith('\r'):
                line = line[:-1]
            return idx, line
        pos = idx


def init_worker(test_dir, harness_dir, engine, cap_bytes):
    global _TEST, _HARNESS, _ENGINE, _CAP_BYTES
    _TEST = test_dir
    _HARNESS = harness_dir
    _ENGINE = engine
    _CAP_BYTES = cap_bytes


def _apply_cap():
    resource.setrlimit(resource.RLIMIT_AS, (_CAP_BYTES, _CAP_BYTES))


def run_one(job):
    rel, mode = job
    path = os.path.join(_TEST, rel)
    t0 = time.time()

    def res(status, msg, unexpected_mark=None):
        return (
            {'id': rel, 'mode': mode, 'status': status,
             'durationMs': int((time.time() - t0) * 1000), 'message': msg},
            unexpected_mark,
        )

    try:
        with open(path, encoding='utf-8', errors='replace') as f:
            src = f.read()
        includes, flags, neg = frontmatter(src)
        cmd = [_ENGINE, '--test262']
        if mode == 'strict' and 'module' not in flags:
            cmd.append('--strict')
        if 'module' in flags:
            cmd.append('--module')
        if 'raw' not in flags:
            hs = [HOST262, os.path.join(_HARNESS, 'assert.js'), os.path.join(_HARNESS, 'sta.js')]
            if 'async' in flags:
                hs.append(os.path.join(_HARNESS, 'doneprintHandle.js'))
            hs += [os.path.join(_HARNESS, i) for i in includes if i not in ('assert.js', 'sta.js', 'doneprintHandle.js')]
            for h in hs:
                cmd += ['--harness', h]
        cmd.append(path)
        env = dict(os.environ)
        # the suite assumes a zone whose offset never changed (Date toISOString edge dates read the 1970 offset and
        # apply it in year -271821): run in UTC as the repository's CI does, unless GOCCIA_TEST262_TZ names another
        env['TZ'] = os.environ.get('GOCCIA_TEST262_TZ', 'UTC')
        if 'CanBlockIsFalse' in flags:
            env['GOCCIA_CANNOT_BLOCK'] = '1'
        preexec = _apply_cap if _CAP_BYTES is not None else None
        try:
            p = subprocess.run(
                cmd,
                capture_output=True,
                timeout=TIMEOUT_S,
                preexec_fn=preexec,
                start_new_session=True,
                env=env,
            )
        except subprocess.TimeoutExpired:
            return res('TIMEOUT', 'TIMEOUT after %ds' % TIMEOUT_S)
        out = p.stdout.decode('utf-8', 'replace')
        err = p.stderr.decode('utf-8', 'replace')
        if p.returncode < 0:
            return res('WRAPPER_INFRA', 'host died with signal %d: %s' % (-p.returncode, (out + err)[-200:]))
        if p.returncode != 0:
            return res('WRAPPER_INFRA', 'host exited with status %d: %s' % (p.returncode, (out + err)[-200:]))
        line_start, line = find_outcome_line(out)
        if line_start is None:
            return res('WRAPPER_INFRA', 'no outcome line, rc %d: %s' % (p.returncode, (out + err)[-200:]))
        if not line.startswith(MARK):
            sp = line.find(' ')
            got_mark = line[:sp + 1] if 0 < sp < 40 else line[:40]
            return res(
                'WRAPPER_INFRA',
                'unexpected outcome mark, expected %r, got %r (rc %d): %s' % (MARK, got_mark, p.returncode, line[:200]),
                unexpected_mark=got_mark,
            )
        payload = line[len(MARK):]
        try:
            o = json.loads(payload)
        except ValueError as e:
            return res('WRAPPER_INFRA', 'invalid outcome json: %s (%s)' % (e, payload[:200]))
        if not isinstance(o, dict) or 'kind' not in o:
            return res('WRAPPER_INFRA', 'malformed outcome object: %s' % payload[:200])
        printed = out[:line_start]
        kind, name, msg = o.get('kind'), o.get('name', ''), o.get('message', '')
        if kind == 'harness':
            return res('WRAPPER_INFRA', 'harness include %s failed: %s' % (o.get('file', '?'), msg))
        desc = (name + ': ' + msg) if name else msg
        if neg:
            phase, typ = neg
            if phase in ('parse', 'resolution', 'early'):
                if kind == 'parse' and name == typ:
                    return res('PASS', '')
                if kind == 'throw' and 'This statement should not be evaluated' in msg:
                    return res('FAIL', 'body was evaluated ($DONOTEVALUATE reached)')
                return res('FAIL', 'expected %s at %s, got %s %s' % (typ, phase, kind, desc))
            if kind == 'throw' and name == typ:
                return res('PASS', '')
            return res('FAIL', 'expected runtime %s, got %s %s' % (typ, kind, desc))
        if kind != 'ok':
            return res('FAIL', '%s %s' % (kind, desc) if kind not in ('throw',) else desc)
        if 'async' in flags:
            if 'Test262:AsyncTestComplete' in printed:
                return res('PASS', '')
            m = re.search(r'Test262:AsyncTestFailure:?(.*)', printed)
            return res('FAIL', m.group(1).strip() if m else 'async test did not call $DONE')
        return res('PASS', '')
    except Exception as e:
        return res('WRAPPER_INFRA', 'runner: %r' % e)


def discover(test_dir, prefixes):
    files = []
    for root, _, fs in os.walk(test_dir):
        for f in fs:
            if f.endswith('.js') and '_FIXTURE' not in f:
                rel = os.path.relpath(os.path.join(root, f), test_dir)
                if not prefixes or any(rel.startswith(p) for p in prefixes):
                    files.append(rel)
    files.sort()
    return files


def summarize(files, results, secs):
    def zero():
        return {'run': 0, 'passed': 0, 'failed': 0, 'wrapperInfra': 0, 'timeouts': 0}

    key = {'PASS': 'passed', 'FAIL': 'failed', 'WRAPPER_INFRA': 'wrapperInfra', 'TIMEOUT': 'timeouts'}
    tot, bym, cats = zero(), {'non-strict': zero(), 'strict': zero()}, {}
    for r in results:
        c = cats.setdefault(r['id'].split('/')[0], {'all': zero(), 'non-strict': zero(), 'strict': zero()})
        for b in (tot, bym[r['mode']], c['all'], c[r['mode']]):
            b['run'] += 1
            b[key[r['status']]] += 1
    return {
        'totalDiscovered': len(files),
        'totalRun': tot['run'],
        'passed': tot['passed'],
        'failed': tot['failed'],
        'wrapperInfraFailures': tot['wrapperInfra'],
        'timeouts': tot['timeouts'],
        'durationSeconds': round(secs, 2),
        'byMode': bym,
        'byCategory': [
            dict(category=k, **v['all'], byMode={'non-strict': v['non-strict'], 'strict': v['strict']})
            for k, v in sorted(cats.items())
        ],
    }


def main(argv=None):
    args = sys.argv[1:] if argv is None else argv
    if len(args) < 3:
        print('Usage: run262.py <test262 dir> <goccia binary> <out.json> [jobs] [path prefix ...]', file=sys.stderr)
        return 2
    t262, engine, out_path = args[0], args[1], args[2]
    jobs_n = int(args[3]) if len(args) > 3 else 12
    prefixes = args[4:]
    test_dir = os.path.join(t262, 'test')
    harness_dir = os.path.join(t262, 'harness')
    if not os.path.isdir(test_dir):
        print(f'error: test262 test directory not found: {test_dir}', file=sys.stderr)
        return 2

    cap_bytes, cap_note = probe_rlimit_as(MEM_BYTES)
    if cap_bytes is None:
        print(
            f'note: address-space cap (RLIMIT_AS) unavailable ({cap_note}); running without address-space cap',
            file=sys.stderr,
            flush=True,
        )

    files = discover(test_dir, prefixes)
    jobs = []
    for rel in files:
        with open(os.path.join(test_dir, rel), encoding='utf-8', errors='replace') as f:
            src = f.read()
        for m in modes(frontmatter(src)[1]):
            jobs.append((rel, m))
    t0 = time.time()
    results = []
    unexpected_marks = []
    if len(jobs) <= 1 or jobs_n <= 1:
        init_worker(test_dir, harness_dir, engine, cap_bytes)
        for i, job in enumerate(jobs):
            r, bad_mark = run_one(job)
            results.append(r)
            if bad_mark is not None:
                unexpected_marks.append(bad_mark)
            if i % 10000 == 0:
                print(f'{i}/{len(jobs)} {time.time() - t0:.0f}s', file=sys.stderr, flush=True)
    else:
        pool_n = min(jobs_n, len(jobs))
        with multiprocessing.Pool(
            pool_n,
            initializer=init_worker,
            initargs=(test_dir, harness_dir, engine, cap_bytes),
        ) as pool:
            for i, (r, bad_mark) in enumerate(pool.imap_unordered(run_one, jobs, chunksize=8)):
                results.append(r)
                if bad_mark is not None:
                    unexpected_marks.append(bad_mark)
                if i % 10000 == 0:
                    print(f'{i}/{len(jobs)} {time.time() - t0:.0f}s', file=sys.stderr, flush=True)

    results.sort(key=lambda r: (r['id'], r['mode'] != 'non-strict'))
    sha = subprocess.run(['git', '-C', t262, 'rev-parse', 'HEAD'], capture_output=True, text=True).stdout.strip()
    s = summarize(files, results, time.time() - t0)
    with open(out_path, 'w', encoding='utf-8') as f:
        json.dump(
            {
                'summary': s,
                'results': results,
                'run': {
                    'suiteDir': t262,
                    'test262Sha': sha,
                    'engine': os.path.abspath(engine),
                    'jobs': jobs_n,
                    'timeoutMs': TIMEOUT_S * 1000,
                    'maxAddressSpaceBytes': cap_bytes,
                    'gradingContract': 4,
                },
            },
            f,
        )

    print(f"{'category':10s} {'passed':>7s} / {'runs':>7s}")
    for c in s['byCategory']:
        print(
            f"{c['category']:10s} {c['passed']:7d} / {c['run']:7d} {100 * c['passed'] / c['run']:5.1f}%"
            f"  (wrapper-infra {c['wrapperInfra']}, timeouts {c['timeouts']})"
        )
    print(
        f"{'total':10s} {s['passed']:7d} / {s['totalRun']:7d} {100 * s['passed'] / max(1, s['totalRun']):5.1f}%"
        f"  non-strict {s['byMode']['non-strict']['passed']}/{s['byMode']['non-strict']['run']}"
        f"  strict {s['byMode']['strict']['passed']}/{s['byMode']['strict']['run']}"
        f"  (wrapper-infra {s['wrapperInfraFailures']}, timeouts {s['timeouts']}, {s['durationSeconds']:.0f}s)"
    )

    if unexpected_marks:
        unexpected_marks.sort()
        print(
            f'error: run262.py (the runner, not the engine) received an unexpected outcome mark: '
            f'expected {MARK!r}, host printed {unexpected_marks[0]!r} '
            f'({len(unexpected_marks)}/{s["totalRun"]} runs)',
            file=sys.stderr,
        )
        return 1
    if s['totalRun'] > 0 and s['wrapperInfraFailures'] == s['totalRun']:
        print(
            f'error: run262.py (the runner, not the engine) failed every run: '
            f'all {s["totalRun"]} runs ended in WRAPPER_INFRA (first: {results[0]["message"]})',
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
