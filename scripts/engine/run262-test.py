#!/usr/bin/env python3
"""Tests for scripts/engine/run262.py and scripts/engine/gate.sh against build/engine/goccia.

Verifies:
- real goccia --test262 runs grade PASS and FAIL per mode (strict, non-strict, negative parse/runtime, async,
  and a test printing a record-separator line before the host's real outcome line), pinning run262.py's MARK
  to goccia --test262;
- find_outcome_line ignores mid-line record separators, strips trailing CR, and returns the last line-start mark;
- an unexpected record-separator outcome mark exits non-zero blaming the runner, whether every run or only
  one run prints the wrong mark (including when a test printed the expected mark earlier);
- a run where every result is WRAPPER_INFRA (with no record-separator mark) exits non-zero blaming the runner,
  while a partial WRAPPER_INFRA without a wrong mark (including signal termination, malformed outcome JSON,
  or non-zero exit after test stdout containing \\x1e) still writes the report and exits 0;
- RLIMIT_AS is applied where the platform allows it (including clamping to an already-lower hard limit),
  and refused RLIMIT_AS (as on macOS) falls back with a note on stderr and still grades tests cleanly;
- gate.sh reports newly failing pairs and exits non-zero when a change breaks a test, fails on runner errors,
  0-test runs (new or baseline), any WRAPPER_INFRA failure (new or baseline), missing baseline reports, or
  Web Tooling digest mismatches (including the perl alarm fallback when timeout is absent), notes on stderr
  when GOCCIA_WT_DIR is unset, and passes when no test or digest regresses.

Usage: run262-test.py [goccia binary]"""
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..'))
RUN262 = os.path.join(ROOT, 'scripts', 'engine', 'run262.py')
GATE = os.path.join(ROOT, 'scripts', 'engine', 'gate.sh')
ENGINE = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, 'build', 'engine', 'goccia'))

sys.path.insert(0, os.path.dirname(RUN262))
import run262  # noqa: E402

OK_LINE = run262.MARK + json.dumps({'kind': 'ok', 'name': '', 'message': '', 'file': ''}) + '\n'

fails = 0
passed = 0


def check(name, cond, detail=''):
    global fails, passed
    if cond:
        passed += 1
    else:
        fails += 1
        print(f'FAIL {name}: {detail}')


def write_file(path, text, executable=False):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, 'w', encoding='utf-8') as f:
        f.write(text)
    if executable:
        os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


def make_suite(base_dir, tests):
    write_file(
        os.path.join(base_dir, 'harness', 'assert.js'),
        'var assert = {}; assert.sameValue = function (a, b) { if (a !== b) throw new Error("not same"); };\n',
    )
    write_file(
        os.path.join(base_dir, 'harness', 'sta.js'),
        'function Test262Error(m) { this.message = m; }\n'
        'function $DONOTEVALUATE() { throw "Test262: This statement should not be evaluated."; }\n',
    )
    write_file(
        os.path.join(base_dir, 'harness', 'doneprintHandle.js'),
        'function $DONE(err) { if (err) print("Test262:AsyncTestFailure:" + err); '
        'else print("Test262:AsyncTestComplete"); }\n',
    )
    for rel, content in tests.items():
        write_file(os.path.join(base_dir, 'test', rel), content)


def run_cmd(cmd, env=None):
    run_env = dict(os.environ if env is None else env)
    run_env['PYTHONDONTWRITEBYTECODE'] = '1'
    return subprocess.run(cmd, capture_output=True, text=True, timeout=60, env=run_env)


def status_map(report_path):
    if not os.path.exists(report_path):
        return {'summary': {}, 'results': [], 'run': {}}, {}
    with open(report_path, encoding='utf-8') as f:
        data = json.load(f)
    return data, {(r['id'], r['mode']): r for r in data['results']}


# 0. Unit checks on find_outcome_line: CRLF stripping, line-start-only \x1e, last-line selection
plain_sample = 'plain output\nno mark\n'
plain_got = run262.find_outcome_line(plain_sample)
check('find-outcome-none', plain_got == (None, None), f'got={plain_got!r}')

midline_sample = f'prefix{run262.MARK}{{}}\n'
midline_got = run262.find_outcome_line(midline_sample)
check('find-outcome-midline-ignored', midline_got == (None, None), f'got={midline_got!r}')
crlf_sample = f'hello\r\n{run262.MARK}{{"kind":"ok"}}\r\n'
crlf_idx, crlf_line = run262.find_outcome_line(crlf_sample)
check(
    'find-outcome-strips-cr',
    crlf_idx == len('hello\r\n') and crlf_line == f'{run262.MARK}{{"kind":"ok"}}',
    f'got={(crlf_idx, crlf_line)!r}',
)
multi_sample = f'{run262.MARK}{{"kind":"ok"}}\nmid{run262.RECORD_SEP}ignored\n{run262.RECORD_SEP}OtherMark {{}}\n'
multi_idx, multi_line = run262.find_outcome_line(multi_sample)
check(
    'find-outcome-last-linestart',
    multi_line == f'{run262.RECORD_SEP}OtherMark {{}}' and multi_sample[multi_idx:].startswith(multi_line),
    f'got={(multi_idx, multi_line)!r}',
)


with tempfile.TemporaryDirectory(prefix='goccia-run262-test-') as tmp:
    # 1. Real goccia --test262: pass, fail, negative parse, negative runtime, async, and test printing \x1e
    suite1 = os.path.join(tmp, 'suite-real')
    make_suite(
        suite1,
        {
            'a/ok.js': '/*---\ndescription: trivial pass\n---*/\nassert.sameValue(1 + 1, 2);\n',
            'a/fail.js': '/*---\ndescription: trivial fail\n---*/\nassert.sameValue(1 + 1, 3);\n',
            'a/neg-parse.js': (
                '/*---\ndescription: early syntax error\nnegative:\n  phase: parse\n  type: SyntaxError\n---*/\n'
                '$DONOTEVALUATE();\nconst = 1;\n'
            ),
            'a/neg-runtime.js': (
                '/*---\ndescription: runtime type error\nnegative:\n  phase: runtime\n  type: TypeError\n---*/\n'
                'null.x;\n'
            ),
            'a/async-ok.js': (
                '/*---\ndescription: async pass\nflags: [async]\n---*/\n'
                'Promise.resolve().then(function () { $DONE(); });\n'
            ),
            'a/print-rs.js': (
                '/*---\ndescription: test prints record separator before host outcome line\n---*/\n'
                'print("\\x1eNotTheHostMark {}");\nassert.sameValue(2 + 2, 4);\n'
            ),
            'a/module-ok.js': (
                '/*---\ndescription: module runs once in strict mode\nflags: [module]\n---*/\n'
                'export const x = 1;\nassert.sameValue(x, 1);\n'
            ),
            'a/raw-ok.js': (
                '/*---\ndescription: raw runs once without harness\nflags: [raw]\n---*/\n'
                'if (typeof assert !== "undefined") throw new Error("raw should have no harness");\n'
            ),
        },
    )
    out1 = os.path.join(tmp, 'out-real.json')
    p = run_cmd([sys.executable, RUN262, suite1, ENGINE, out1, '2'])
    check('real-goccia-exit', p.returncode == 0, f'rc={p.returncode} stdout={p.stdout!r} stderr={p.stderr!r}')
    data1, m1 = status_map(out1)
    for rel, want in [
        ('a/ok.js', 'PASS'),
        ('a/fail.js', 'FAIL'),
        ('a/neg-parse.js', 'PASS'),
        ('a/neg-runtime.js', 'PASS'),
        ('a/async-ok.js', 'PASS'),
        ('a/print-rs.js', 'PASS'),
    ]:
        for mode in ('non-strict', 'strict'):
            got = m1.get((rel, mode), {}).get('status')
            check(f'real-{rel}-{mode}', got == want, f'got {got!r}, want {want!r}, entry={m1.get((rel, mode))}')
    check(
        'real-module-strict-only',
        m1.get(('a/module-ok.js', 'strict'), {}).get('status') == 'PASS'
        and ('a/module-ok.js', 'non-strict') not in m1,
        f'module entries={[k for k in m1 if k[0] == "a/module-ok.js"]}',
    )
    check(
        'real-raw-nonstrict-only',
        m1.get(('a/raw-ok.js', 'non-strict'), {}).get('status') == 'PASS'
        and ('a/raw-ok.js', 'strict') not in m1,
        f'raw entries={[k for k in m1 if k[0] == "a/raw-ok.js"]}',
    )
    check(
        'real-wrapper-infra-zero',
        data1['summary']['wrapperInfraFailures'] == 0,
        f'summary={data1["summary"]}',
    )
    last_out_line = (p.stdout.splitlines() or [''])[-1]
    check(
        'real-summary-shows-wrapper-infra',
        'wrapper-infra 0' in last_out_line,
        f'last line={last_out_line!r}',
    )

    # 1b. Zero discovered tests (unmatched prefix) exits 0 without falsely triggering all-WRAPPER_INFRA
    out1b = os.path.join(tmp, 'out-empty.json')
    p = run_cmd([sys.executable, RUN262, suite1, ENGINE, out1b, '2', 'nonexistent/'])
    data1b, _ = status_map(out1b)
    check(
        'empty-prefix-exit-zero',
        p.returncode == 0 and data1b['summary']['totalRun'] == 0,
        f'rc={p.returncode} summary={data1b["summary"]} stderr={p.stderr!r}',
    )

    # 1c. Missing test directory exits non-zero instead of silently reporting 0 runs
    out1c = os.path.join(tmp, 'out-missing-suite.json')
    p = run_cmd([sys.executable, RUN262, os.path.join(tmp, 'no-such-suite'), ENGINE, out1c, '2'])
    check(
        'missing-test-dir-nonzero',
        p.returncode != 0 and 'test directory not found' in p.stderr,
        f'rc={p.returncode} stderr={p.stderr!r}',
    )

    # 1d. A test file containing a non-UTF-8 byte in a comment still grades cleanly instead of UnicodeDecodeError
    suite1d = os.path.join(tmp, 'suite-nonutf8')
    make_suite(suite1d, {})
    nonutf8_path = os.path.join(suite1d, 'test', 'a', 'nonutf8.js')
    os.makedirs(os.path.dirname(nonutf8_path), exist_ok=True)
    with open(nonutf8_path, 'wb') as f:
        f.write(b'/*---\ndescription: non-utf8 byte \xff\n---*/\nassert.sameValue(1 + 1, 2);\n')
    out1d = os.path.join(tmp, 'out-nonutf8.json')
    p = run_cmd([sys.executable, RUN262, suite1d, ENGINE, out1d, '2'])
    data1d, m1d = status_map(out1d)
    check(
        'nonutf8-test-passes',
        p.returncode == 0
        and m1d.get(('a/nonutf8.js', 'non-strict'), {}).get('status') == 'PASS'
        and m1d.get(('a/nonutf8.js', 'strict'), {}).get('status') == 'PASS',
        f'rc={p.returncode} results={m1d} stderr={p.stderr!r}',
    )

    # 2. Unexpected \x1e outcome mark: all runs wrong mark
    suite2 = os.path.join(tmp, 'suite-two')
    make_suite(
        suite2,
        {
            'a/ok.js': '/*---\ndescription: pass\n---*/\nassert.sameValue(1 + 1, 2);\n',
            'a/fail.js': '/*---\ndescription: fail\n---*/\nassert.sameValue(1 + 1, 3);\n',
        },
    )
    wrong_mark_host = os.path.join(tmp, 'host-wrong-mark.py')
    write_file(
        wrong_mark_host,
        '#!/usr/bin/env python3\n'
        'import sys\n'
        'sys.stdout.write("\\x1eEngineT262 {\\"kind\\":\\"ok\\",\\"name\\":\\"\\",\\"message\\":\\"\\",\\"file\\":\\"\\"}\\n")\n',
        executable=True,
    )
    out2 = os.path.join(tmp, 'out-wrong-mark.json')
    p = run_cmd([sys.executable, RUN262, suite2, wrong_mark_host, out2, '2'])
    check('wrong-mark-all-nonzero', p.returncode != 0, f'rc={p.returncode} stderr={p.stderr!r}')
    check(
        'wrong-mark-all-blames-runner',
        'runner, not the engine' in p.stderr and 'EngineT262' in p.stderr,
        f'stderr={p.stderr!r}',
    )
    data2, _ = status_map(out2)
    check('wrong-mark-all-recorded', data2['summary']['wrapperInfraFailures'] == 4, f'summary={data2["summary"]}')

    # 3. Unexpected \x1e outcome mark on ONLY ONE test (not every result is WRAPPER_INFRA),
    #    including when stdout had the expected mark on an earlier line before the wrong final mark.
    partial_mark_host = os.path.join(tmp, 'host-partial-mark.py')
    write_file(
        partial_mark_host,
        '#!/usr/bin/env python3\n'
        'import sys\n'
        'if sys.argv[-1].endswith("fail.js"):\n'
        f'    sys.stdout.write({OK_LINE!r})\n'
        '    sys.stdout.write("\\x1eDriftedMark {\\"kind\\":\\"ok\\",\\"name\\":\\"\\",\\"message\\":\\"\\",\\"file\\":\\"\\"}\\n")\n'
        'else:\n'
        f'    sys.stdout.write({OK_LINE!r})\n',
        executable=True,
    )
    out3 = os.path.join(tmp, 'out-partial-mark.json')
    p = run_cmd([sys.executable, RUN262, suite2, partial_mark_host, out3, '2'])
    check('wrong-mark-partial-nonzero', p.returncode != 0, f'rc={p.returncode} stderr={p.stderr!r}')
    check(
        'wrong-mark-partial-blames-runner',
        'runner, not the engine' in p.stderr and 'DriftedMark' in p.stderr,
        f'stderr={p.stderr!r}',
    )
    data3, m3 = status_map(out3)
    check(
        'wrong-mark-partial-mixed-statuses',
        data3['summary'].get('passed') == 2 and data3['summary'].get('wrapperInfraFailures') == 2,
        f'summary={data3["summary"]}',
    )

    # 3b. Serial path (jobs=1) also catches partial wrong mark and blames the runner
    out3b = os.path.join(tmp, 'out-partial-mark-serial.json')
    p = run_cmd([sys.executable, RUN262, suite2, partial_mark_host, out3b, '1'])
    data3b, _ = status_map(out3b)
    check(
        'wrong-mark-partial-serial',
        p.returncode != 0
        and 'runner, not the engine' in p.stderr
        and 'DriftedMark' in p.stderr
        and data3b['summary'].get('passed') == 2
        and data3b['summary'].get('wrapperInfraFailures') == 2,
        f'rc={p.returncode} summary={data3b["summary"]} stderr={p.stderr!r}',
    )

    # 4. Every result WRAPPER_INFRA with NO record-separator line at all -> non-zero blaming runner
    silent_host = os.path.join(tmp, 'host-silent.py')
    write_file(silent_host, '#!/usr/bin/env python3\nimport sys\nsys.exit(0)\n', executable=True)
    out4 = os.path.join(tmp, 'out-all-infra.json')
    p = run_cmd([sys.executable, RUN262, suite2, silent_host, out4, '2'])
    check('all-infra-nonzero', p.returncode != 0, f'rc={p.returncode} stderr={p.stderr!r}')
    check(
        'all-infra-blames-runner',
        'runner, not the engine' in p.stderr and 'WRAPPER_INFRA' in p.stderr,
        f'stderr={p.stderr!r}',
    )

    # 5. Neighbouring guard: partial WRAPPER_INFRA without a wrong mark still writes report and exits 0
    one_crash_host = os.path.join(tmp, 'host-one-crash.py')
    write_file(
        one_crash_host,
        '#!/usr/bin/env python3\n'
        'import sys\n'
        'if sys.argv[-1].endswith("fail.js"):\n'
        '    sys.exit(70)\n'
        f'sys.stdout.write({OK_LINE!r})\n',
        executable=True,
    )
    out5 = os.path.join(tmp, 'out-partial-infra.json')
    p = run_cmd([sys.executable, RUN262, suite2, one_crash_host, out5, '2'])
    check('partial-infra-exit-zero', p.returncode == 0, f'rc={p.returncode} stderr={p.stderr!r}')
    data5, _ = status_map(out5)
    check(
        'partial-infra-counts',
        data5['summary']['passed'] == 2 and data5['summary']['wrapperInfraFailures'] == 2,
        f'summary={data5["summary"]}',
    )

    # 5b. Partial non-zero exit after test stdout containing \x1e is reported as non-zero exit, not mark drift
    rs_then_crash_host = os.path.join(tmp, 'host-rs-then-crash.py')
    write_file(
        rs_then_crash_host,
        '#!/usr/bin/env python3\n'
        'import sys\n'
        'if sys.argv[-1].endswith("fail.js"):\n'
        '    sys.stdout.write("\\x1eUserOutput\\n")\n'
        '    sys.exit(70)\n'
        f'sys.stdout.write({OK_LINE!r})\n',
        executable=True,
    )
    out5b = os.path.join(tmp, 'out-rs-then-crash.json')
    p = run_cmd([sys.executable, RUN262, suite2, rs_then_crash_host, out5b, '2'])
    data5b, m5b = status_map(out5b)
    check(
        'nonzero-after-rs-not-mark-drift',
        p.returncode == 0
        and data5b['summary']['passed'] == 2
        and data5b['summary']['wrapperInfraFailures'] == 2
        and 'host exited with status 70' in m5b[('a/fail.js', 'non-strict')]['message'],
        f'rc={p.returncode} summary={data5b["summary"]} entry={m5b.get(("a/fail.js", "non-strict"))} stderr={p.stderr!r}',
    )

    # 5c. Signal termination and malformed/non-object outcome JSON grade WRAPPER_INFRA with specific diagnostics
    edge_host = os.path.join(tmp, 'host-edges.py')
    write_file(
        edge_host,
        '#!/usr/bin/env python3\n'
        'import os, signal, sys\n'
        'if sys.argv[-1].endswith("fail.js"):\n'
        '    if "--strict" in sys.argv:\n'
        f'        sys.stdout.write({run262.MARK!r} + "[]\\n")\n'
        '    else:\n'
        f'        sys.stdout.write({run262.MARK!r} + "{{not-json\\n")\n'
        '    sys.exit(0)\n'
        'if "--strict" in sys.argv:\n'
        '    os.kill(os.getpid(), signal.SIGKILL)\n'
        f'sys.stdout.write({OK_LINE!r})\n',
        executable=True,
    )
    out5c = os.path.join(tmp, 'out-edges.json')
    p = run_cmd([sys.executable, RUN262, suite2, edge_host, out5c, '2'])
    data5c, m5c = status_map(out5c)
    check(
        'signal-and-malformed-json',
        p.returncode == 0
        and m5c[('a/ok.js', 'non-strict')]['status'] == 'PASS'
        and m5c[('a/ok.js', 'strict')]['status'] == 'WRAPPER_INFRA'
        and 'host died with signal' in m5c[('a/ok.js', 'strict')]['message']
        and m5c[('a/fail.js', 'non-strict')]['status'] == 'WRAPPER_INFRA'
        and 'invalid outcome json' in m5c[('a/fail.js', 'non-strict')]['message']
        and m5c[('a/fail.js', 'strict')]['status'] == 'WRAPPER_INFRA'
        and 'malformed outcome object' in m5c[('a/fail.js', 'strict')]['message'],
        f'rc={p.returncode} results={m5c} stderr={p.stderr!r}',
    )

    # 6. Simulated macOS RLIMIT_AS refusal: sitecustomize raises ValueError('current limit exceeds maximum limit')
    shim_dir = os.path.join(tmp, 'macos-shim')
    write_file(
        os.path.join(shim_dir, 'sitecustomize.py'),
        'import resource\n'
        '_orig_setrlimit = resource.setrlimit\n'
        'def _macos_setrlimit(res, limits):\n'
        '    if hasattr(resource, "RLIMIT_AS") and res == resource.RLIMIT_AS:\n'
        '        raise ValueError("current limit exceeds maximum limit")\n'
        '    return _orig_setrlimit(res, limits)\n'
        'resource.setrlimit = _macos_setrlimit\n',
    )
    env_macos = dict(os.environ)
    env_macos['PYTHONPATH'] = shim_dir + (os.pathsep + env_macos['PYTHONPATH'] if env_macos.get('PYTHONPATH') else '')
    out6 = os.path.join(tmp, 'out-macos-sim.json')
    p = run_cmd([sys.executable, RUN262, suite2, ENGINE, out6, '2'], env=env_macos)
    check('rlimit-refused-exit-zero', p.returncode == 0, f'rc={p.returncode} stdout={p.stdout!r} stderr={p.stderr!r}')
    check(
        'rlimit-refused-notes-fallback',
        'note:' in p.stderr and 'without address-space cap' in p.stderr,
        f'stderr={p.stderr!r}',
    )
    data6, m6 = status_map(out6)
    check('rlimit-refused-metadata-none', data6['run']['maxAddressSpaceBytes'] is None, f'run={data6["run"]}')
    check(
        'rlimit-refused-grades-correctly',
        m6[('a/ok.js', 'non-strict')]['status'] == 'PASS'
        and m6[('a/ok.js', 'strict')]['status'] == 'PASS'
        and m6[('a/fail.js', 'non-strict')]['status'] == 'FAIL'
        and m6[('a/fail.js', 'strict')]['status'] == 'FAIL',
        f'results={m6}',
    )

    # 6b. Simulated macOS multiprocessing spawn start method + RLIMIT_AS refusal together
    out6b = os.path.join(tmp, 'out-macos-spawn.json')
    p = run_cmd(
        [
            sys.executable,
            '-c',
            'import multiprocessing, sys; '
            'sys.path.insert(0, sys.argv[1]); '
            'import run262; '
            'multiprocessing.set_start_method("spawn", force=True); '
            'sys.exit(run262.main(sys.argv[2:]))',
            os.path.dirname(RUN262),
            suite2,
            ENGINE,
            out6b,
            '2',
        ],
        env=env_macos,
    )
    data6b, m6b = status_map(out6b)
    check(
        'spawn-with-rlimit-refused',
        p.returncode == 0
        and p.stderr.count('note:') == 1
        and data6b['run']['maxAddressSpaceBytes'] is None
        and m6b[('a/ok.js', 'non-strict')]['status'] == 'PASS'
        and m6b[('a/fail.js', 'strict')]['status'] == 'FAIL',
        f'rc={p.returncode} stderr={p.stderr!r} summary={data6b["summary"]}',
    )

    # 7. Real RLIMIT_AS enforcement & clamping when the platform supports lowering RLIMIT_AS (Linux)
    host_cap, _ = run262.probe_rlimit_as(run262.MEM_BYTES)
    if host_cap is not None:
        check('rlimit-supported-report-cap', data1['run']['maxAddressSpaceBytes'] == host_cap, f'run={data1["run"]}')
        # Verify the child process actually sees the RLIMIT_AS cap
        inspect_host = os.path.join(tmp, 'host-inspect-rlimit.py')
        write_file(
            inspect_host,
            '#!/usr/bin/env python3\n'
            'import json, resource, sys\n'
            'soft, hard = resource.getrlimit(resource.RLIMIT_AS)\n'
            'if soft != hard or soft != %d:\n'
            '    o = {"kind": "throw", "name": "Error", "message": f"got {(soft, hard)}", "file": ""}\n'
            'else:\n'
            '    o = {"kind": "ok", "name": "", "message": "", "file": ""}\n'
            'sys.stdout.write(%r + json.dumps(o) + "\\n")\n' % (host_cap, run262.MARK),
            executable=True,
        )
        out7a = os.path.join(tmp, 'out-rlimit-active.json')
        p = run_cmd([sys.executable, RUN262, suite2, inspect_host, out7a, '2'])
        data7a, _ = status_map(out7a)
        check(
            'rlimit-enforced-in-child',
            p.returncode == 0 and data7a['summary']['passed'] == 4,
            f'rc={p.returncode} summary={data7a["summary"]} stderr={p.stderr!r}',
        )

        # Lower hard limit below MEM_BYTES (2 GiB < 3 GiB): must clamp instead of failing setrlimit
        lower_cap = min(host_cap, 2 << 30)
        if lower_cap < run262.MEM_BYTES:
            out7b = os.path.join(tmp, 'out-rlimit-lower.json')
            p = run_cmd(
                [
                    sys.executable,
                    '-c',
                    'import resource, subprocess, sys; '
                    f'resource.setrlimit(resource.RLIMIT_AS, ({lower_cap}, {lower_cap})); '
                    'sys.exit(subprocess.run(sys.argv[1:]).returncode)',
                    sys.executable,
                    RUN262,
                    suite2,
                    ENGINE,
                    out7b,
                    '2',
                ]
            )
            data7b, _ = status_map(out7b)
            check(
                'rlimit-clamped-to-lower-hard',
                p.returncode == 0
                and data7b['run']['maxAddressSpaceBytes'] == lower_cap
                and data7b['summary']['passed'] == 2
                and data7b['summary']['failed'] == 2,
                f'rc={p.returncode} run={data7b["run"]} summary={data7b["summary"]} stderr={p.stderr!r}',
            )

    # 8. gate.sh end-to-end: BASE passes, identical NEW passes, regressing NEW reports newly failing and exits non-zero,
    #    drifted host fails, partial wrapper-infra fails, 0-run new/base fails, missing base fails before running,
    #    macOS-simulated RLIMIT_AS surfaces note and passes, unset GOCCIA_WT_DIR notes skip, and digests check
    #    matching/mismatching bundles including the perl alarm fallback when timeout is unavailable.
    gate_out = os.path.join(tmp, 'gate-out')
    gate_env = dict(os.environ)
    gate_env.pop('GOCCIA_WT_DIR', None)
    gate_env.pop('GOCCIA_DIGESTS', None)
    gate_env['GOCCIA_TEST262'] = suite2
    gate_env['GOCCIA_JOBS'] = '2'
    gate_env['GOCCIA_GATE_OUT'] = gate_out
    gate_env['GOCCIA_BIN'] = ENGINE

    p = run_cmd(['sh', GATE, 'base'], env=gate_env)
    check(
        'gate-base-passes',
        p.returncode == 0
        and '2 /       4' in p.stdout
        and 'note: GOCCIA_WT_DIR unset; Web Tooling digests skipped' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    p = run_cmd(['sh', GATE, 'same', 'base'], env=gate_env)
    check(
        'gate-same-passes',
        p.returncode == 0 and 'newly failing 0' in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # Missing baseline report fails immediately before running run262.py
    p = run_cmd(['sh', GATE, 'missing-base-check', 'does-not-exist'], env=gate_env)
    check(
        'gate-missing-base-fails-early',
        p.returncode != 0
        and 'baseline report not found' in p.stderr
        and not os.path.exists(os.path.join(gate_out, 'missing-base-check.json')),
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # Same NAME and BASE must fail immediately rather than overwriting BASE and comparing it with itself
    p = run_cmd(['sh', GATE, 'base', 'base'], env=gate_env)
    check(
        'gate-same-name-and-base-fails',
        p.returncode != 0 and 'NAME and BASE must differ' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # Wrapper binary that turns a/ok.js into a failing run by swapping in a/fail.js
    regressed_bin = os.path.join(tmp, 'goccia-regressed.py')
    write_file(
        regressed_bin,
        '#!/usr/bin/env python3\n'
        'import os, subprocess, sys\n'
        'args = list(sys.argv[1:])\n'
        'if args and args[-1].endswith("ok.js"):\n'
        '    args[-1] = os.path.join(os.path.dirname(args[-1]), "fail.js")\n'
        'sys.exit(subprocess.run([%r] + args).returncode)\n' % ENGINE,
        executable=True,
    )
    env_reg = dict(gate_env, GOCCIA_BIN=regressed_bin)
    p = run_cmd(['sh', GATE, 'regressed', 'base'], env=env_reg)
    check(
        'gate-regressed-reports-and-fails',
        p.returncode != 0 and 'newly failing 2' in p.stdout and 'a/ok.js non-strict' in p.stdout and 'a/ok.js strict' in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # a test that passed in BASE and is not in NEW, as from a checkout that lost files
    smaller_suite = os.path.join(tmp, 'suite-smaller')
    make_suite(smaller_suite, {})
    shutil.copytree(os.path.join(suite2, 'test'), os.path.join(smaller_suite, 'test'))
    os.remove(os.path.join(smaller_suite, 'test', 'a', 'ok.js'))
    p = run_cmd(['sh', GATE, 'smaller', 'base'], env=dict(gate_env, GOCCIA_TEST262=smaller_suite))
    check(
        'gate-missing-tests-fail',
        p.returncode != 0 and 'newly failing 2' in p.stdout and 'a/ok.js strict NOT RUN' in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    env_drift = dict(gate_env, GOCCIA_BIN=wrong_mark_host)
    p = run_cmd(['sh', GATE, 'drifted', 'base'], env=env_drift)
    check(
        'gate-drifted-fails-with-runner-message',
        p.returncode != 0 and 'runner, not the engine' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    env_partial = dict(gate_env, GOCCIA_BIN=one_crash_host)
    p = run_cmd(['sh', GATE, 'partial', 'base'], env=env_partial)
    check(
        'gate-partial-infra-fails',
        p.returncode != 0 and 'wrapper-infra' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    env_gate_macos = dict(gate_env, PYTHONPATH=env_macos['PYTHONPATH'])
    p = run_cmd(['sh', GATE, 'macos-sim', 'base'], env=env_gate_macos)
    check(
        'gate-rlimit-refused-surfaces-note-and-passes',
        p.returncode == 0 and 'note: address-space cap' in p.stderr and 'newly failing 0' in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # Comparing a clean NEW against a BASE report that had wrapperInfraFailures > 0 must fail
    p = run_cmd(['sh', GATE, 'clean-vs-broken-base', 'partial'], env=gate_env)
    check(
        'gate-broken-base-fails',
        p.returncode != 0 and 'baseline partial had 2 wrapper-infra' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # An empty suite directory (test/ exists with 0 tests) must fail gate.sh, both as NEW and as BASE
    empty_suite = os.path.join(tmp, 'suite-empty')
    make_suite(empty_suite, {})
    os.makedirs(os.path.join(empty_suite, 'test'), exist_ok=True)
    env_empty_suite = dict(gate_env, GOCCIA_TEST262=empty_suite)
    p = run_cmd(['sh', GATE, 'empty', 'base'], env=env_empty_suite)
    check(
        'gate-empty-suite-fails',
        p.returncode != 0 and 'empty ran 0 tests' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )
    p = run_cmd(['sh', GATE, 'clean-vs-empty-base', 'empty'], env=gate_env)
    check(
        'gate-empty-base-fails',
        p.returncode != 0 and 'baseline empty ran 0 tests' in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # Web Tooling digests: passing digest (via perl fallback without GNU timeout) and mismatching digest
    wt_dir = os.path.join(tmp, 'wt')
    write_file(os.path.join(wt_dir, 'web-tooling-sample.js'), 'console.log("DIGEST 1:abc123");\n')
    digests_ok = os.path.join(tmp, 'digests-ok.txt')
    write_file(digests_ok, 'web-tooling-sample | DIGEST 1:abc123 | DIGEST 1:abc123\n')
    digests_bad = os.path.join(tmp, 'digests-bad.txt')
    write_file(digests_bad, 'web-tooling-sample | DIGEST 1:expected999\n')

    # Build a PATH directory without `timeout` to exercise the perl alarm fallback used on macOS
    no_timeout_bin = os.path.join(tmp, 'no-timeout-bin')
    os.makedirs(no_timeout_bin, exist_ok=True)
    for tool in ('sh', 'dirname', 'mkdir', 'cp', 'cat', 'tail', 'head', 'grep', 'awk', 'basename', 'python3', 'perl', 'git'):
        found = shutil.which(tool)
        if found:
            os.symlink(found, os.path.join(no_timeout_bin, tool))

    env_wt_ok = dict(gate_env, GOCCIA_WT_DIR=wt_dir, GOCCIA_DIGESTS=digests_ok, PATH=no_timeout_bin)
    p = run_cmd(['sh', GATE, 'wt-ok', 'base'], env=env_wt_ok)
    check(
        'gate-digests-pass-via-perl-fallback',
        p.returncode == 0 and 'digests 1 mismatch: []' in p.stdout and 'digests skipped' not in p.stderr,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    env_wt_bad = dict(gate_env, GOCCIA_WT_DIR=wt_dir, GOCCIA_DIGESTS=digests_bad, PATH=no_timeout_bin)
    p = run_cmd(['sh', GATE, 'wt-bad', 'base'], env=env_wt_bad)
    check(
        'gate-digests-mismatch-fails',
        p.returncode != 0 and "mismatch: ['web-tooling-sample']" in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

    # a bundle that prints the right digest and then fails, with and without `timeout`
    wt_late = os.path.join(tmp, 'wt-late')
    write_file(os.path.join(wt_late, 'web-tooling-sample.js'),
               'console.log("DIGEST 1:abc123");\nthrow new Error("late");\n')
    for path in (no_timeout_bin, os.environ['PATH']):
        env_wt_late = dict(gate_env, GOCCIA_WT_DIR=wt_late, GOCCIA_DIGESTS=digests_ok, PATH=path)
        p = run_cmd(['sh', GATE, 'wt-late', 'base'], env=env_wt_late)
        check(
            'gate-digest-then-failure-fails',
            p.returncode != 0 and 'web-tooling-sample DIGEST 1:abc123 | exit 1 DIGEST 1:abc123' in p.stdout,
            f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
        )

    # a bundle the table does not list: one that fails must not pass unseen
    wt_unlisted = os.path.join(tmp, 'wt-unlisted')
    write_file(os.path.join(wt_unlisted, 'web-tooling-sample.js'), 'console.log("DIGEST 1:abc123");\n')
    write_file(os.path.join(wt_unlisted, 'web-tooling-zz.js'), 'throw new Error("unlisted");\n')
    p = run_cmd(['sh', GATE, 'wt-unlisted', 'base'], env=dict(env_wt_ok, GOCCIA_WT_DIR=wt_unlisted))
    check(
        'gate-unlisted-bundle-fails',
        p.returncode != 0 and "digests 2 mismatch: ['web-tooling-zz']" in p.stdout,
        f'rc={p.returncode} out={p.stdout!r} err={p.stderr!r}',
    )

if fails:
    print(f'run262-test: {fails} failed, {passed} passed')
    sys.exit(1)
print(f'run262-test: all {passed} cases passed')
