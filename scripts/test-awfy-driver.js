#!/usr/bin/env node

const fs = require('fs');
const os = require('os');
const path = require('path');
const { spawnSync } = require('child_process');
const vm = require('vm');

const {
  DRIVER_VERSION,
  RESULT_MARKER,
  buildAwfyBundle,
  buildProbeBundle,
  buildGeomeanRatios,
  buildTargetSummary,
  normalizeAwfyResult,
  resolveTargets,
  classifyProcessOutcome,
  checksumAgreement,
  median,
  parseArgs,
  parseResult,
  refreshBinaryCopies,
  releaseBinaryCopies,
  summarizeSamples,
} = require('./awfy-driver.js');
const { MARKER, buildAwfyReportComment, commentEngines, counterDeltaCell, formatMicros } = require('./awfy-comment.js');
const {
  DEFAULT_ENGINES,
  buildMetricTargetSummary,
  ciProtocolFailures,
  ciReportEngines,
  collectPlatformMetadata,
  engineLabel,
  formatPlatformSummary,
  jscVersion,
  platformHardwareSignature,
  counterCommand,
  engineOrderForRepetition,
  parseEngineOrder,
  resolveEngines,
  parsePerfStat,
  probeCounters,
  uncountedProcess,
} = require('./cross-engine-report.js');
const {
  expectedEnginesForRun,
  parseArgs: parseCiReportArgs,
  reportConfig,
  targetSpecs,
  validateReport,
} = require('./awfy-ci-report.js');
const {
  OWNER_FILE,
  OWNER_VERSION,
  cleanStaleOwnedTempDirs,
  makeOwnedTempDir,
  ownerEnded,
  readOwner,
  removeOwnedDir,
} = require('./lib/owned-temp-dir.js');

// The identity fields a marker written by this process carries.
function identityOfThisProcess() {
  const probe = makeOwnedTempDir('goccia-identity-');
  const { host, machineId, pidNamespace } = readOwner(probe.dir);
  probe.release();
  return { host, machineId, pidNamespace, script: null };
}

let passed = 0;

function assert(condition, message) {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed += 1;
}

function assertThrows(fn, message) {
  let threw = false;
  try {
    fn();
  } catch {
    threw = true;
  }
  assert(threw, message);
}

function assertEqual(actual, expected, message) {
  if (actual !== expected) {
    throw new Error(`${message}\n  expected: ${JSON.stringify(expected)}\n  actual:   ${JSON.stringify(actual)}`);
  }
  passed += 1;
}

console.log('awfy-driver: statistics...');
{
  assertEqual(median([3, 1, 2]), 2, 'median sorts odd-length values');
  assertEqual(median([4, 1, 2, 3]), 2.5, 'median sorts even-length values');

  const summary = summarizeSamples([
    { outcome: 'ok', durationMicros: 100 },
    { outcome: 'ok', durationMicros: 110 },
    { outcome: 'timeout', durationMicros: null },
  ]);
  assertEqual(summary.ok, 2, 'summary counts ok samples');
  assertEqual(summary.timeout, 1, 'summary counts timeout samples');
  assertEqual(summary.medianMicros, 105, 'summary reports sample median');

  const zeroSummary = summarizeSamples([{ outcome: 'ok', durationMicros: 0 }]);
  assertEqual(zeroSummary.rawCount, 1, 'summary keeps zero-duration samples visible');
  assertEqual(zeroSummary.medianMicros, 0, 'summary reports zero-duration sample median');
}

console.log('awfy-driver: checksum agreement...');
{
  assert(checksumAgreement([
    { outcome: 'ok', checksum: 'abc' },
    { outcome: 'ok', checksum: 'abc' },
    { outcome: 'crash', checksum: null },
  ]).ok, 'matching checksums agree');

  assert(!checksumAgreement([
    { outcome: 'ok', checksum: 'abc' },
    { outcome: 'ok', checksum: 'def' },
  ]).ok, 'different checksums disagree');
}

console.log('awfy-driver: geomean ratios...');
{
  const ratios = buildGeomeanRatios([
    { summary: { ratios: { goccia_over_qjs: 4 } } },
    { summary: { ratios: { goccia_over_qjs: 9 } } },
  ]);
  assertEqual(Math.round(ratios.goccia_over_qjs * 1000) / 1000, 6, 'geomean ratio uses logs');
}

console.log('awfy-driver: portable AWFY bundle...');
{
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'awfy-driver-test-'));
  try {
    fs.writeFileSync(path.join(tmp, 'benchmark.js'), [
      'class Benchmark {',
      '  innerBenchmarkLoop(innerIterations) {',
      '    for (let i = 0; i < innerIterations; i += 1) {',
      '      if (!this.verifyResult(this.benchmark())) return false;',
      '    }',
      '    return true;',
      '  }',
      '}',
      'exports.Benchmark = Benchmark;',
      '',
    ].join('\n'));
    fs.writeFileSync(path.join(tmp, 'tiny.js'), [
      "const { Benchmark } = require('./benchmark');",
      'class Tiny extends Benchmark {',
      '  benchmark() { return 42; }',
      '  verifyResult(result) { return result === 42; }',
      '}',
      'exports.newInstance = () => new Tiny();',
      '',
    ].join('\n'));
    fs.writeFileSync(path.join(tmp, 'cd.js'), 'this is deliberately invalid if bundled\n');

    const bundle = buildAwfyBundle({
      awfyDir: tmp,
      benchmarkName: 'Tiny',
      moduleName: 'tiny',
      innerIterations: 2,
    });
    assert(!bundle.includes('deliberately invalid'), 'bundle only includes selected dependency graph');
    assert(!bundle.includes('const require ='), 'portable bundle avoids a top-level require shim');
    assert(bundle.includes('const __awfyRequire ='), 'portable bundle uses a private AWFY loader');

    const bundleFile = path.join(tmp, 'bundle.js');
    fs.writeFileSync(bundleFile, bundle);
    const proc = spawnSync(process.execPath, [bundleFile], { encoding: 'utf8' });
    assertEqual(proc.status, 0, `portable bundle exits cleanly: ${proc.stderr}`);
    const parsed = parseResult(proc.stdout);
    assert(parsed !== null, 'portable bundle emits normalized result');
    assertEqual(parsed.name, 'Tiny', 'portable bundle names benchmark');
    assertEqual(parsed.verificationPassed, true, 'portable bundle carries verification');
    assert(proc.stdout.includes(RESULT_MARKER), 'portable bundle uses stable marker');
    assertEqual(parsed.warmupIterations, 0, 'a bundle without a protocol runs no warm-up iteration');
    assertEqual(parsed.measuredIterations, 1, 'a bundle without a protocol times one iteration');
    assertEqual(parsed.firstIterationMicros, parsed.durationMicros, 'one cold iteration is both the first and the headline time');

    const runBundle = (source) => {
      fs.writeFileSync(bundleFile, source);
      const run = spawnSync(process.execPath, [bundleFile], { encoding: 'utf8' });
      return { run, result: parseResult(run.stdout) };
    };
    const warm = runBundle(buildAwfyBundle({
      awfyDir: tmp,
      benchmarkName: 'Tiny',
      moduleName: 'tiny',
      innerIterations: 3,
      warmupIterations: 4,
      measuredIterations: 25,
    })).result;
    assertEqual(warm.warmupMicros.length, 4, 'each warm-up iteration is timed on its own');
    assertEqual(warm.firstIterationMicros, warm.warmupMicros[0], 'the cold figure is the first warm-up iteration');
    assertEqual(warm.measuredIterations, 25, 'the result names its measured iteration count');
    assert(Math.abs(warm.durationMicros - warm.measuredTotalMicros / 25) < 1e-9, 'the headline is the measured window per iteration');
    assertEqual(warm.innerIterations, 3, 'the result names its inner iteration count');

    fs.writeFileSync(path.join(tmp, 'flaky.js'), [
      "const { Benchmark } = require('./benchmark');",
      'let calls = 0;',
      'class Flaky extends Benchmark {',
      '  benchmark() { calls += 1; return calls; }',
      '  verifyResult(result) { return result !== 3; }',
      '}',
      'exports.newInstance = () => new Flaky();',
      '',
    ].join('\n'));
    const flaky = runBundle(buildAwfyBundle({
      awfyDir: tmp,
      benchmarkName: 'Flaky',
      moduleName: 'flaky',
      innerIterations: 1,
      warmupIterations: 1,
      measuredIterations: 5,
    }));
    assertEqual(flaky.result.verificationPassed, false, 'a failure in the measured window fails the sample, even when later iterations would pass');
    assertEqual(flaky.result.durationMicros, null, 'a failed sample has no headline time');
    assertEqual(flaky.result.checksum, 'failed', 'a failed sample says so in its checksum');
    assert(flaky.run.status !== 0, 'a failed bundle exits with an error');

    // A JavaScriptCore-like shell: print and preciseTime, no console.
    const printed = [];
    let clock = 0;
    vm.runInNewContext(buildAwfyBundle({
      awfyDir: tmp,
      benchmarkName: 'Tiny',
      moduleName: 'tiny',
      innerIterations: 1,
      warmupIterations: 1,
      measuredIterations: 2,
    }), {
      // A new V8 context has a console of its own; the shell has none.
      console: undefined,
      print: (text) => printed.push(String(text)),
      preciseTime: () => { clock += 0.001; return clock; },
    });
    const shellResult = parseResult(printed.join('\n'));
    assert(shellResult !== null, 'a shell without console reports through print');
    assert(Math.abs(shellResult.firstIterationMicros - 1000) < 1e-6, 'a shell with preciseTime is timed by it, in microseconds');

    // A probe's verifier runs outside the timed spans: its run() advances the
    // clock by 1 ms, its verify() by 100 ms.
    const probeFile = path.join(tmp, 'probe.js');
    fs.writeFileSync(probeFile, [
      '__gocciaRegisterProbe({',
      '  run(inner) { tick(1000); return inner; },',
      '  verify(checksum) { verifyCalls += 1; tick(100000); return checksum === 1; },',
      '});',
      '',
    ].join('\n'));
    const probeOutput = [];
    let probeClock = 0;
    const probeContext = {
      console: undefined,
      print: (text) => probeOutput.push(String(text)),
      performance: { now: () => probeClock / 1000 },
      tick: (micros) => { probeClock += micros; },
      verifyCalls: 0,
    };
    vm.runInNewContext(buildProbeBundle({
      probe: { name: 'clocked', file: probeFile },
      innerIterations: 1,
      warmupIterations: 2,
      measuredIterations: 3,
    }), probeContext);
    const probeResult = parseResult(probeOutput.join('\n'));
    assert(Math.abs(probeResult.durationMicros - 1000) < 1e-6, 'a probe\'s headline time leaves its verifier out');
    assert(probeResult.warmupMicros.every((micros) => Math.abs(micros - 1000) < 1e-6), 'a probe\'s warm-up times leave its verifier out');
    assertEqual(probeContext.verifyCalls, 3, 'a probe verifies each warm-up result and the window\'s last result');
    assertEqual(probeResult.verificationPassed, true, 'a verified probe passes');
  } finally {
    fs.rmSync(tmp, { recursive: true, force: true });
  }
}

console.log('awfy-driver: outcome classification...');
{
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, '', 'benchmark boom'),
    'crash',
    'ordinary words containing oom are not memory failures',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, '', 'JavaScript heap out of memory'),
    'oom',
    'out of memory stderr is classified as oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'OOM killed', ''),
    'crash',
    'a bare OOM word is no evidence: the kernel OOM killer shows as SIGKILL',
  );
  assertEqual(
    classifyProcessOutcome({ status: null, signal: 'SIGKILL' }, null, '', ''),
    'oom',
    'SIGKILL remains classified as oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, [
      'SyntaxError: Expected expression',
      '  --> bench.js:2:14',
      '   1 | const oom = 1;',
      '   2 | let x = a << ;',
      '     |              ^',
      '',
    ].join('\n'), ''),
    'crash',
    'oom inside a printed source excerpt is not a memory failure',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'SyntaxError: unexpected token oom\n', ''),
    'crash',
    'oom quoted in an error message is not a memory failure',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, '', [
      'bench.js:1',
      'const oom = 1; let x = a << ;',
      '                            ^',
      '',
      'SyntaxError: Unexpected token \';\'',
      '    at oom (bench.js:1:29)',
      '',
    ].join('\n')),
    'crash',
    'another engine echoing source or a frame named oom is not a memory failure',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'Fatal error: Live heap of 50050352 bytes exceeds the memory limit of 50000000 bytes\n', ''),
    'oom',
    'the Goccia run-ending live heap limit is oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 0, signal: null }, { verificationPassed: true }, 'out of memory handled\n', ''),
    'ok',
    'a run that exits 0 with a result is ok even when it logs out of memory',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'RangeError: Allocation failed: GC heap size exceeds the configured memory limit\n', ''),
    'oom',
    'the Goccia memory-limit RangeError is oom',
  );
}

console.log('awfy-driver: PR comment markdown...');
{
  assertEqual(formatMicros(0.25), '250ns', 'comment formats sub-microsecond durations as ns');
  assertEqual(formatMicros(250), '250.00µs', 'comment formats microsecond durations with project unit');
  assertEqual(formatMicros(750), '0.75ms', 'comment switches to ms at the project threshold');
  assertEqual(formatMicros(1250), '1.25ms', 'comment formats millisecond durations');

  const comment = buildAwfyReportComment({
    generatedAt: '2026-07-05T00:00:00.000Z',
    metadata: {
      driver: { version: 1 },
      options: { repetitions: 5 },
      engines: [
        { name: 'goccia', version: '' },
        { name: 'qjs', version: 'QuickJS version 2026-06-04' },
        { name: 'node', version: 'v26.4.0' },
      ],
      corpus: {
        awfy: {
          repository: 'https://github.com/smarr/are-we-fast-yet',
          commit: '1234567890abcdef1234567890abcdef12345678',
        },
      },
    },
    targets: [
      {
        name: 'NBody',
        kind: 'awfy',
        summary: {
          checksumAgreement: { ok: true, checksums: ['verified'] },
          engineStats: {
            goccia: { ok: 5, rawCount: 5, medianMicros: 1000 },
            qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
            node: { ok: 5, rawCount: 5, medianMicros: 250 },
          },
        },
      },
    ],
    geomeanRatios: {
      goccia_over_qjs: 2,
      goccia_over_node: 4,
      qjs_over_goccia: 0.5,
      qjs_over_node: 2,
      node_over_goccia: 0.25,
      node_over_qjs: 0.5,
    },
  });
  assert(comment.includes(MARKER), 'comment includes stable marker');
  assert(comment.includes('## AWFY Results'), 'comment uses results title');
  assert(comment.includes('NBody'), 'comment includes target name');
  assert(comment.includes('| Target | Status | Goccia | QuickJS 2026-06-04 | Node.js v26.4.0 |'), 'comment table header includes reference engine versions');
  assert(!comment.includes('| Kind |'), 'comment does not need a kind column for the PR AWFY lane');
  assert(!comment.includes('Checksum'), 'comment avoids ambiguous checksum wording');
  assert(!comment.includes('| Outcome |'), 'comment avoids separate outcome and verification columns');
  assert(!comment.includes('| Verify |'), 'comment avoids separate outcome and verification columns');
  assert(comment.includes('| NBody | pass | 1.00ms | 0.50ms | 250.00µs |'), 'comment renders status and timings');
  assert(comment.includes('| Ratio (row / column) | Goccia | QuickJS 2026-06-04 | Node.js v26.4.0 |'), 'geomean matrix header includes reference engine versions');
  assert(comment.includes('| Goccia | 1.000 | 2.000 | 4.000 |'), 'comment includes geomean matrix row');
  assert(comment.includes('1 pinned AWFY benchmark'), 'comment summarizes AWFY count');
  assert(comment.includes('Medians from 5 interleaved samples per engine'), 'comment reports interleaved sample count');
  assert(comment.includes('raw JSON includes min/max/CV'), 'comment points to variation stats');
  assert(comment.includes('`awfy-report` artifact'), 'comment points to report artifact');
  assert(comment.includes('Rows below 0.5ms are timer-floor sensitive'), 'comment flags very small timing rows');
  assert(!comment.includes('diagnostic probe'), 'comment omits zero diagnostic probe noise');
  assert(!comment.includes('Pinned corpus:'), 'comment omits pin boilerplate');
  assert(!comment.includes('Generated:'), 'comment omits generated timestamp boilerplate');

  const missingEngineComment = buildAwfyReportComment({
    metadata: {
      options: { repetitions: 5 },
      engines: [
        { name: 'goccia', version: '' },
        { name: 'qjs', version: 'QuickJS version 2026-06-04' },
        { name: 'node', version: 'v26.4.0' },
      ],
    },
    targets: [
      {
        name: 'NBody',
        kind: 'awfy',
        summary: {
          checksumAgreement: { ok: true, checksums: ['verified'] },
          engineStats: {
            goccia: { ok: 5, rawCount: 5, medianMicros: 1000 },
            qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
          },
        },
      },
    ],
    geomeanRatios: {},
  });
  assert(missingEngineComment.includes('| NBody | engine issue: node | 1.00ms | 0.50ms | - |'), 'comment flags missing AWFY engine stats');

  const comparisonComment = buildAwfyReportComment({
    metadata: {
      options: { repetitions: 5 },
      engines: [
        { name: 'goccia-baseline', version: '' },
        { name: 'goccia-candidate', version: '' },
        { name: 'qjs', version: 'QuickJS version 2026-06-04' },
        { name: 'node', version: 'v26.4.0' },
      ],
    },
    targets: [
      {
        name: 'NBody',
        kind: 'awfy',
        summary: {
          checksumAgreement: { ok: true, checksums: ['verified'] },
          engineStats: {
            'goccia-baseline': { ok: 5, rawCount: 5, medianMicros: 1000, minMicros: 990, maxMicros: 1010 },
            'goccia-candidate': { ok: 5, rawCount: 5, medianMicros: 900, minMicros: 890, maxMicros: 910 },
            qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
            node: { ok: 5, rawCount: 5, medianMicros: 250 },
          },
          ratios: {
            'goccia-candidate_over_goccia-baseline': 0.9,
          },
        },
      },
      {
        name: 'Noisy',
        kind: 'awfy',
        summary: {
          checksumAgreement: { ok: true, checksums: ['verified'] },
          engineStats: {
            'goccia-baseline': { ok: 5, rawCount: 5, medianMicros: 1000, minMicros: 900, maxMicros: 1100 },
            'goccia-candidate': { ok: 5, rawCount: 5, medianMicros: 900, minMicros: 850, maxMicros: 1050 },
            qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
            node: { ok: 5, rawCount: 5, medianMicros: 250 },
          },
          ratios: {
            'goccia-candidate_over_goccia-baseline': 0.9,
          },
        },
      },
    ],
    geomeanRatios: {
      'goccia-baseline_over_goccia-candidate': 1.111111111,
      'goccia-candidate_over_goccia-baseline': 0.9,
    },
  });
  assert(comparisonComment.includes('| Target | Status | Goccia main | Goccia PR | QuickJS 2026-06-04 | Node.js v26.4.0 | Δ PR vs main |'), 'comparison comment shows main and PR Goccia columns');
  assert(comparisonComment.includes('| NBody | pass | 1.00ms | 0.90ms | 0.50ms | 250.00µs | 🟢 +10.00% |'), 'comparison comment renders non-overlapping improvement delta');
  assert(comparisonComment.includes('| Noisy | pass | 1.00ms | 0.90ms | 0.50ms | 250.00µs | ~ overlap (+10.00%) |'), 'comparison comment marks overlapping ranges as unchanged noise');
  assert(comparisonComment.includes('| Goccia main | 1.000 | 1.111 | - | - |'), 'comparison geomean rows use main label');
  assert(comparisonComment.includes('| Goccia PR | 0.900 | 1.000 | - | - |'), 'comparison geomean rows use PR label');
  assert(comparisonComment.includes('| QuickJS 2026-06-04 | - | - | 1.000 | - |'), 'comparison geomean rows use versioned QuickJS label');
  assert(comparisonComment.includes('| Node.js v26.4.0 | - | - | - | 1.000 |'), 'comparison geomean rows use versioned Node label');
  assert(comparisonComment.includes('Δ compares PR Goccia median against the same-runner main Goccia median; overlapping min/max ranges are treated as unchanged noise'), 'comparison comment explains delta basis and overlap classifier');
}

console.log('awfy-driver: hardware counters...');
{
  const perfText = [
    '# started on Tue Oct 27 2026',
    '',
    '1891235675,,instructions:u,455491637,100.00,,',
    '456097787,,cycles:u,455491637,100.00,,',
    '618686,,branch-misses:u,455491637,100.00,,',
    '<not supported>,,L1-icache-load-misses:u,0,100.00,,',
    '903,,iTLB-load-misses:u,455491637,83.00,,',
  ].join('\n');
  const parsed = parsePerfStat(perfText);
  assertEqual(parsed.counters.instructions, 1891235675, 'perf parser reads instructions');
  assertEqual(parsed.counters.cycles, 456097787, 'perf parser reads cycles');
  assertEqual(parsed.counters.icacheMisses, null, 'perf parser marks an unsupported event as null');
  assertEqual(parsed.multiplexed, true, 'perf parser flags a multiplexed (scaled) event');

  const offLinux = probeCounters({ platform: 'darwin' });
  assertEqual(offLinux.available, false, 'counters are unavailable outside Linux');
  assert(offLinux.reason.includes('darwin'), 'unavailable counters say why');

  const missingPerf = probeCounters({
    platform: 'linux',
    spawn: () => ({ error: Object.assign(new Error('spawn perf ENOENT'), { code: 'ENOENT' }) }),
  });
  assertEqual(missingPerf.available, false, 'counters are unavailable without perf');
  assert(missingPerf.reason.includes('ENOENT'), 'missing perf names the spawn error');

  const forbidden = probeCounters({
    platform: 'linux',
    spawn: () => ({ status: 255, stderr: 'Error:\nAccess to performance monitoring and observability operations is limited.\n' }),
  });
  assertEqual(forbidden.available, false, 'counters are unavailable when perf_event is not permitted');
  assert(forbidden.reason.includes('Access to performance monitoring'), 'the reason includes the line after perf\'s bare "Error:"');

  const partial = probeCounters({
    platform: 'linux',
    spawn: () => ({ status: 0, stderr: perfText }),
  });
  assertEqual(partial.available, true, 'counters are available when instructions count');
  assertEqual(partial.events.map((entry) => entry.key).join(','), 'instructions,cycles,branchMisses,itlbMisses',
    'only the events perf counted are requested');

  const sample = (engine, instructions, cycles, icacheMisses) => ({
    engine,
    outcome: 'ok',
    durationMicros: cycles / 1000,
    checksum: 'verified',
    counters: { instructions, cycles, icacheMisses, multiplexed: false },
  });
  const summary = buildMetricTargetSummary([
    sample('goccia-baseline', 1000, 4000, 100),
    sample('goccia-candidate', 900, 4100, 150),
    sample('goccia-baseline', 1000, 4200, 120),
    sample('goccia-candidate', 900, 4300, 130),
    { engine: 'qjs', outcome: 'ok', durationMicros: 1, checksum: 'verified' },
  ], { field: 'durationMicros', outputPrefix: 'Micros', ratioDirection: 'lower-is-better' });
  assertEqual(summary.engineStats['goccia-baseline'].counters.instructions.median, 1000, 'counter summary keeps the median');
  assertEqual(summary.engineStats['goccia-candidate'].counters.cycles.min, 4100, 'counter summary keeps the minimum');
  assertEqual(summary.engineStats.qjs.counters, undefined, 'engines without counters get no counter summary');
  assertEqual(summary.counterRatios['goccia-candidate_over_goccia-baseline'].instructions, 0.9, 'counter ratios compare medians');
  assertEqual(summary.counterRatios['goccia-candidate_over_goccia-baseline'].icacheMisses, 140 / 110, 'counter ratios cover cache misses');

  const target = { name: 'Richards', summary };
  assertEqual(counterDeltaCell(target, 'instructions'), '-10.00%', 'instruction delta is the change in work');
  assertEqual(counterDeltaCell(target, 'itlbMisses'), '-', 'a counter without data renders as a dash');
  const zeroTarget = { summary: { counterRatios: { 'goccia-candidate_over_goccia-baseline': { icacheMisses: 0 } } } };
  assertEqual(counterDeltaCell(zeroTarget, 'icacheMisses'), '-100.00%', 'a count that falls to zero renders as -100%');
  const scaledTarget = {
    summary: {
      engineStats: { 'goccia-baseline': { counters: { multiplexed: true } }, 'goccia-candidate': { counters: { multiplexed: false } } },
      counterRatios: { 'goccia-candidate_over_goccia-baseline': { instructions: 0.9 } },
    },
  };
  assertEqual(counterDeltaCell(scaledTarget, 'instructions'), '-10.00% (scaled)', 'a multiplexed count is marked as scaled');

  const counterComment = buildAwfyReportComment({
    metadata: {
      options: { repetitions: 2 },
      counters: { available: true, reason: null, events: ['instructions:u'] },
      engines: [{ name: 'goccia-baseline', version: '' }, { name: 'goccia-candidate', version: '' }],
    },
    targets: [{ name: 'Richards', kind: 'awfy', summary: { ...summary, ratios: { 'goccia-candidate_over_goccia-baseline': 1.02 } } }],
    geomeanRatios: {},
  });
  assert(counterComment.includes('| Target | Status | Goccia main | Goccia PR | Δ PR vs main | Instructions | L1i misses |'),
    'comment adds counter columns when both Goccia binaries were counted, and shows only the engines that ran');
  assert(counterComment.includes('| -10.00% | +27.27% |'), 'comment renders instruction and L1i miss deltas');
  assert(counterComment.includes('Instructions do not depend on code placement'), 'comment explains how to read the counters');
  assert(counterComment.includes('negative is fewer'), 'comment states the sign of the counter columns');

  const unavailableCounters = buildAwfyReportComment({
    metadata: {
      options: { repetitions: 2 },
      counters: { available: false, reason: 'hardware counters need Linux perf_event (platform darwin)', events: [] },
      engines: [{ name: 'goccia-baseline', version: '' }, { name: 'goccia-candidate', version: '' }],
    },
    targets: [{ name: 'Richards', kind: 'awfy', summary: { engineStats: {}, ratios: {} } }],
    geomeanRatios: {},
  });
  assert(!unavailableCounters.includes('| Instructions |'), 'comment omits counter columns without counters');
  assert(unavailableCounters.includes('not recorded: hardware counters need Linux perf_event'), 'comment says why counters are missing');

  const options = parseArgs(['--counters', '--cpu', '3', '--fresh-copies', '--alternate-order', '--warmup=1']);
  assertEqual(options.counters, true, '--counters enables counters');
  assertEqual(options.cpu, 3, '--cpu takes a CPU number');
  assertEqual(options.freshCopies, true, '--fresh-copies is parsed');
  assertEqual(options.engineOrder, 'alternate', '--alternate-order selects the alternate engine order');
  assertEqual(options.warmup, 1, '--warmup takes a count');
  assertEqual(parseArgs([]).engineOrder, 'alternate', 'engines alternate their order by default');
  assertEqual(parseArgs(['--engine-order', 'fixed']).engineOrder, 'fixed', '--engine-order fixed keeps one order');
  const iterationOptions = parseArgs(['--warmup-iterations=0', '--measured-iterations', '7', '--jsc', '/opt/jsc']);
  assertEqual(iterationOptions.warmupIterations, 0, '--warmup-iterations takes zero');
  assertEqual(iterationOptions.measuredIterations, 7, '--measured-iterations takes a count');
  assertEqual(iterationOptions.jsc, '/opt/jsc', '--jsc takes a shell path');
  assertThrows(() => parseArgs(['--measured-iterations', '0']), '--measured-iterations rejects zero');
  assertThrows(() => parseArgs(['--engine-order', 'random']), '--engine-order rejects an unknown mode');

  const copies = makeOwnedTempDir('goccia-awfy-copies-');
  const copyDir = copies.dir;
  try {
    const binary = path.join(copyDir, 'runner');
    fs.writeFileSync(binary, 'binary bytes');
    const engines = [{ name: 'goccia-baseline', kind: 'goccia', command: binary }, { name: 'qjs', kind: 'qjs', command: 'qjs' }];
    refreshBinaryCopies(engines, copyDir, 0);
    const first = engines[0].sampleCommand;
    assert(first && first !== binary && fs.readFileSync(first, 'utf8') === 'binary bytes', 'a fresh copy holds the same bytes');
    refreshBinaryCopies(engines, copyDir, 1);
    assert(engines[0].sampleCommand !== first && fs.existsSync(first), 'the next repetition runs a new copy, beside the previous one');
    assertEqual(engines[1].sampleCommand, undefined, 'reference engines are not copied');
    const second = engines[0].sampleCommand;
    releaseBinaryCopies(engines);
    assert(!fs.existsSync(first) && !fs.existsSync(second), 'a finished target releases its copies');
    assertEqual(engines[0].sampleCommand, null, 'after release the engine runs its own binary');
  } finally {
    copies.release();
  }
}

console.log('awfy-driver: counted samples through a stand-in perf...');
{
  const hybrid = parsePerfStat([
    '100,,cpu_core/instructions:u/,10,100.00,,',
    '20,,cpu_atom/instructions:u/,10,100.00,,',
    '<not counted>,,cpu_atom/cycles:u/,0,0.00,,',
    '300,,cpu_core/cycles:u/,10,100.00,,',
  ].join('\n'));
  assertEqual(hybrid.counters.instructions, 120, 'hybrid CPUs: per-core-type counts add up');
  assertEqual(hybrid.counters.cycles, 300, 'hybrid CPUs: an uncounted core type adds nothing');

  const command = counterCommand('runner', ['a.js'], { perf: 'perf', events: [{ event: 'instructions:u' }] }, 'out.csv', 2500);
  assertEqual(command.args.join(' '), 'stat -x, -o out.csv -e instructions:u -- timeout --kill-after=1 2.5 runner a.js',
    'a counted sample runs under timeout, which enforces the limit to the millisecond');
  assertEqual(counterCommand('r', [], { events: [{ event: 'instructions:u' }] }, 'o', 100).args[9], '0.1',
    'a limit under a second stays under a second');
  assertEqual(uncountedProcess({ status: 124 }).error.code, 'ETIMEDOUT', 'timeout\'s exit status is a timeout');
  assertEqual(uncountedProcess({ status: 137 }).signal, 'SIGKILL', 'a killed sample reports its signal');
  assertEqual(uncountedProcess({ status: 137 }, 900, 2500).signal, 'SIGKILL', 'a sample killed before its limit reports its signal');
  assertEqual(uncountedProcess({ status: 137 }, 3000, 2500).signal, 'SIGKILL',
    'a kill within a second past the limit came before timeout\'s own kill');
  assertEqual(uncountedProcess({ status: 137 }, 3500, 2500).error.code, 'ETIMEDOUT',
    'a sample timeout killed after it outlived the TERM is a timeout, not oom');
  assertEqual(uncountedProcess({ status: 1 }).status, 1, 'an ordinary exit status is kept');

  const ciOptions = parseCiReportArgs(['--awfy-dir', 'x', '--counters']);
  assertEqual(ciOptions.counters, true, 'awfy-ci-report takes --counters');

  const sandboxDir = makeOwnedTempDir('goccia-awfy-perf-');
  const sandbox = sandboxDir.dir;
  try {
    // A stand-in perf: it writes fixed counts to its -o file, then runs the
    // command after `--`, so the whole path from probe to report is exercised.
    const perf = path.join(sandbox, 'perf');
    fs.writeFileSync(perf, [
      '#!/bin/sh',
      'out=""',
      'while [ "$1" != "--" ]; do [ "$1" = "-o" ] && out="$2"; shift; done',
      'shift',
      'counts="1000,,instructions:u,1,100.00,,\n2000,,cycles:u,1,100.00,,\n5,,branch-misses:u,1,100.00,,\n7,,L1-icache-load-misses:u,1,100.00,,\n1,,iTLB-load-misses:u,1,100.00,,"',
      'if [ -n "$out" ]; then printf "$counts\\n" > "$out"; else printf "$counts\\n" >&2; fi',
      'exec "$@"',
      '',
    ].join('\n'));
    fs.chmodSync(perf, 0o755);
    const runner = path.join(sandbox, 'runner');
    fs.writeFileSync(runner, [
      '#!/bin/sh',
      `echo '${RESULT_MARKER}{"durationMicros":5,"checksum":"1","verificationPassed":true}'`,
      '',
    ].join('\n'));
    fs.chmodSync(runner, 0o755);
    const output = path.join(sandbox, 'report.json');
    const proc = spawnSync(process.execPath, [
      path.join(__dirname, 'awfy-driver.js'),
      '--probe', 'loop-dispatch-floor:1',
      '--engines', 'goccia',
      '--goccia-baseline', runner,
      '--goccia-candidate', runner,
      '--repetitions', '2',
      '--warmup', '1',
      '--counters',
      '--fresh-copies',
      '--alternate-order',
      '--output', output,
    ], { encoding: 'utf8', env: { ...process.env, PATH: `${sandbox}${path.delimiter}${process.env.PATH}` } });
    if (process.platform === 'linux') {
      assertEqual(proc.status, 0, `driver run with the stand-in perf succeeds: ${proc.stderr}`);
      const report = JSON.parse(fs.readFileSync(output, 'utf8'));
      const target = report.targets[0];
      assertEqual(report.metadata.counters.available, true, 'the stand-in perf counts');
      assertEqual(target.samples.length, 4, 'warm-up samples are not recorded');
      // Rounds alternate counting the warm-up, so the first recorded one is
      // the second round and runs the candidate first.
      assertEqual(target.samples[0].engine, 'goccia-candidate', 'alternate order: the second round starts with the candidate');
      assertEqual(target.samples[2].engine, 'goccia-baseline', 'alternate order: the third round starts with the baseline');
      assert(target.samples.every((sample) => sample.counters?.instructions === 1000), 'every sample carries its counts');
      assert(target.samples.every((sample) => !sample.command.includes(runner)), 'samples run fresh copies of the binary');
      assertEqual(target.summary.counterRatios['goccia-candidate_over_goccia-baseline'].instructions, 1,
        'counter ratios compare the two binaries');
    } else {
      assert(proc.status === 0 || proc.status === 1, 'driver run outside Linux ends');
    }
  } finally {
    sandboxDir.release();
  }
}

console.log('awfy-driver: warm protocol from the manifest...');
{
  const manifest = {
    awfy: { benchmarks: { Bounce: 'bounce', CD: 'cd', Sieve: 'sieve' } },
    warmProtocol: {
      Bounce: { innerIterations: 1, warmupIterations: 5, measuredIterations: 80 },
      CD: { innerIterations: 2, warmupIterations: 5, measuredIterations: 8 },
    },
  };
  const base = { awfyDir: '/awfy', probes: [], innerIterations: null, warmupIterations: null, measuredIterations: null };
  const [bounce, cd, sieve] = resolveTargets({ ...base, benchmarks: ['Bounce', 'CD:10', 'Sieve'] }, manifest);
  assertEqual(`${bounce.innerIterations}/${bounce.warmupIterations}/${bounce.measuredIterations}`, '1/5/80', 'a benchmark takes its manifest protocol');
  assertEqual(`${cd.innerIterations}/${cd.warmupIterations}/${cd.measuredIterations}`, '10/5/8', 'a Name:inner suffix overrides only the inner count');
  assertEqual(`${sieve.innerIterations}/${sieve.warmupIterations}/${sieve.measuredIterations}`, '1/0/1', 'a benchmark without a protocol runs one cold iteration');
  const [overridden] = resolveTargets({ ...base, benchmarks: ['Bounce'], warmupIterations: 0, measuredIterations: 3 }, manifest);
  assertEqual(`${overridden.warmupIterations}/${overridden.measuredIterations}`, '0/3', 'options override the manifest protocol');
  assertThrows(() => resolveTargets({ ...base, benchmarks: ['Bounce'] }, {
    ...manifest,
    warmProtocol: { Bounce: { measuredIterations: 0 } },
  }), 'a manifest protocol needs at least one measured iteration');

  const real = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'perf', 'awfy', 'manifest.json'), 'utf8'));
  assertEqual(real.driver.version, DRIVER_VERSION, 'the manifest names the driver version the driver reports');
  for (const name of reportConfig(real).benchmarks) {
    const protocol = real.warmProtocol?.[name];
    assert(protocol && protocol.warmupIterations >= 1 && protocol.measuredIterations >= 1, `${name} has a warm protocol with a warm-up`);
  }

  const normalized = normalizeAwfyResult({
    durationMicros: 10.123456,
    firstIterationMicros: 30,
    measuredTotalMicros: 101.23456,
    warmupMicros: [30.1234567, 12],
    verificationPassed: true,
    checksum: 'verified',
  }, { innerIterations: 1, warmupIterations: 2, measuredIterations: 10 });
  assertEqual(normalized.warmupMicros[0], 30.123, 'warm-up times are kept to the nanosecond');
  assertEqual(normalized.measuredIterations, 10, 'a sample names its measured iteration count');

  const summary = buildTargetSummary([
    { engine: 'goccia', outcome: 'ok', durationMicros: 10, firstIterationMicros: 40, checksum: 'verified' },
    { engine: 'goccia', outcome: 'ok', durationMicros: 12, firstIterationMicros: 60, checksum: 'verified' },
    { engine: 'qjs', outcome: 'ok', durationMicros: 5, firstIterationMicros: 9, checksum: 'verified' },
  ]);
  assertEqual(summary.engineStats.goccia.medianMicros, 11, 'the headline median is of the steady-state times');
  assertEqual(summary.engineStats.goccia.medianFirstIterationMicros, 50, 'the cold first iteration has a median of its own');
  assertEqual(summary.ratios.goccia_over_qjs, 11 / 5, 'ratios use the steady-state times');
}

console.log('cross-engine-report: comparators and engine order...');
{
  assertEqual(DEFAULT_ENGINES.join(','), 'goccia,qjs,node,node-jitless', 'node-jitless runs by default');
  const engines = resolveEngines({ engines: ['goccia', 'qjs', 'node', 'node-jitless', 'jsc', 'jsc-jit'], goccia: 'g', qjs: 'q', node: '/n', jsc: '/j' });
  const byName = Object.fromEntries(engines.map((engine) => [engine.name, engine]));
  assertEqual(byName['node-jitless'].command, '/n', 'node-jitless runs the same Node.js binary');
  assertEqual(byName['node-jitless'].baseArgs.join(' '), '--jitless', 'node-jitless turns V8\'s JIT off');
  assertEqual(byName['node-jitless'].kind, 'node-jitless', 'node-jitless is a kind of its own');
  assertEqual(byName.jsc.command, '/j', 'jsc runs the given shell');
  assertEqual(byName.jsc.baseArgs.join(' '), '--useJIT=false', 'jsc turns JavaScriptCore\'s JIT off');
  assertEqual(byName['jsc-jit'].command, '/j', 'jsc-jit runs the same shell as jsc');
  assertEqual(byName['jsc-jit'].baseArgs.join(' '), '--useJIT=true', 'jsc-jit names JavaScriptCore\'s JIT in its command');
  assertEqual(byName['jsc-jit'].kind, 'jsc-jit', 'jsc-jit is a kind of its own');
  assertEqual(resolveEngines({ engines: ['jsc-jit'] })[0].command, 'jsc', 'jsc-jit finds the shell on PATH by default');
  assertEqual(byName.node.baseArgs.length, 0, 'node keeps its JIT');
  assertThrows(() => resolveEngines({ engines: ['spidermonkey'] }), 'an unknown engine is rejected');

  const goccia = resolveEngines({ engines: ['goccia', 'goccia-interpreter'], goccia: 'g' });
  assertEqual(goccia.map((engine) => `${engine.name}:${engine.kind}:${engine.command}`).join(','),
    'goccia:goccia:g,goccia-interpreter:goccia:g', 'goccia-interpreter runs the same Goccia binary');
  assertEqual(JSON.stringify(goccia[0].env), '{}', 'goccia runs with the JIT the build has');
  assertEqual(JSON.stringify(goccia[1].env), '{"GOCCIA_JIT":"0"}', 'goccia-interpreter turns the JIT off');
  assertEqual(goccia[1].baseArgs.join(' '), goccia[0].baseArgs.join(' '), 'both Goccia engines take the same flags');
  const comparison = resolveEngines({
    engines: ['goccia', 'goccia-interpreter', 'qjs'], gocciaBaseline: 'main', gocciaCandidate: 'pr', qjs: 'q',
  });
  assertEqual(comparison.map((engine) => `${engine.name}:${engine.command}:${engine.env?.GOCCIA_JIT ?? '-'}`).join(','),
    'goccia-baseline:main:-,goccia-candidate:pr:-,goccia-interpreter-baseline:main:0,goccia-interpreter-candidate:pr:0,qjs:q:-',
    'with two binaries each Goccia engine runs once for each');
  assertThrows(() => resolveEngines({ engines: ['goccia-interpreter-candidate'] }),
    'a candidate interpreter engine needs --goccia-candidate');

  const names = (order) => order.map((engine) => engine.name ?? engine).join(',');
  const four = ['goccia', 'qjs', 'node', 'node-jitless'];
  assertEqual(names(engineOrderForRepetition(four, 0, 'alternate')), 'goccia,qjs,node,node-jitless', 'the first repetition runs the given order');
  assertEqual(names(engineOrderForRepetition(four, 1, 'alternate')), 'node-jitless,node,qjs,goccia', 'the next repetition runs it reversed');
  assertEqual(names(engineOrderForRepetition(four, 2, 'alternate')), 'goccia,qjs,node,node-jitless', 'the order then alternates');
  assertEqual(names(engineOrderForRepetition(four, 1, 'fixed')), 'goccia,qjs,node,node-jitless', 'the fixed order never changes');
  assertEqual(parseEngineOrder('fixed'), 'fixed', 'fixed is an engine order');
  assertThrows(() => parseEngineOrder('shuffle'), 'an unknown engine order is rejected');
}

console.log('awfy-driver: a run records engine order and positions...');
{
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'awfy-driver-order-'));
  try {
    fs.writeFileSync(path.join(tmp, 'benchmark.js'), [
      'class Benchmark {',
      '  innerBenchmarkLoop(innerIterations) {',
      '    for (let i = 0; i < innerIterations; i += 1) {',
      '      if (!this.verifyResult(this.benchmark())) return false;',
      '    }',
      '    return true;',
      '  }',
      '}',
      'exports.Benchmark = Benchmark;',
      '',
    ].join('\n'));
    fs.writeFileSync(path.join(tmp, 'tiny.js'), [
      "const { Benchmark } = require('./benchmark');",
      'class Tiny extends Benchmark {',
      '  benchmark() { return 42; }',
      '  verifyResult(result) { return result === 42; }',
      '}',
      'exports.newInstance = () => new Tiny();',
      '',
    ].join('\n'));
    const manifestFile = path.join(tmp, 'manifest.json');
    fs.writeFileSync(manifestFile, JSON.stringify({
      awfy: { benchmarks: { Tiny: 'tiny' } },
      warmProtocol: { Tiny: { innerIterations: 1, warmupIterations: 2, measuredIterations: 3 } },
    }));
    const output = path.join(tmp, 'report.json');
    const proc = spawnSync(process.execPath, [
      path.join(__dirname, 'awfy-driver.js'),
      '--manifest', manifestFile,
      '--awfy-dir', tmp,
      '--benchmark', 'Tiny',
      '--engines', 'node,node-jitless',
      '--repetitions', '3',
      '--output', output,
    ], { encoding: 'utf8' });
    assertEqual(proc.status, 0, `the driver runs node and node-jitless: ${proc.stderr}`);
    const report = JSON.parse(fs.readFileSync(output, 'utf8'));
    const [target] = report.targets;
    assertEqual(report.metadata.driver.version, DRIVER_VERSION, 'the report names the driver version');
    assertEqual(report.metadata.protocol.timing, 'warm', 'the report says it timed warm');
    assertEqual(report.metadata.options.engineOrder, 'alternate', 'the report names its engine order');
    assertEqual(report.metadata.options.engineOrderBase.join(','), 'node,node-jitless', 'the report names the order it alternates');
    assertEqual(JSON.stringify(target.executionOrder), JSON.stringify([
      ['node', 'node-jitless'],
      ['node-jitless', 'node'],
      ['node', 'node-jitless'],
    ]), 'the target records each repetition\'s order');
    const second = target.samples.filter((sample) => sample.repetition === 1);
    assertEqual(second.map((sample) => `${sample.engine}@${sample.position}`).join(','), 'node-jitless@0,node@1', 'each sample records its engine and place');
    assert(second.find((sample) => sample.engine === 'node-jitless').command.includes('--jitless'), 'the jitless sample\'s command shows the flag');
    assertEqual(`${target.warmupIterations}/${target.measuredIterations}`, '2/3', 'the target records its protocol');
    assert(target.samples.every((sample) => sample.outcome === 'ok' && sample.warmupMicros.length === 2), 'every sample ran its warm-up');
    assert(typeof report.geomeanRatios['node_over_node-jitless'] === 'number', 'the report has a ratio for each pair of engines');
    assert(typeof target.summary.engineStats['node-jitless'].medianFirstIterationMicros === 'number', 'the cold figure is summarized');

    // An unrecorded --warmup round takes the first place in the alternation.
    const warmedOutput = path.join(tmp, 'warmed.json');
    const warmed = spawnSync(process.execPath, [
      path.join(__dirname, 'awfy-driver.js'),
      '--manifest', manifestFile,
      '--awfy-dir', tmp,
      '--benchmark', 'Tiny',
      '--engines', 'node,node-jitless',
      '--warmup', '1',
      '--repetitions', '2',
      '--output', warmedOutput,
    ], { encoding: 'utf8' });
    assertEqual(warmed.status, 0, `the driver runs a warm-up round: ${warmed.stderr}`);
    assertEqual(JSON.stringify(JSON.parse(fs.readFileSync(warmedOutput, 'utf8')).targets[0].executionOrder), JSON.stringify([
      ['node-jitless', 'node'],
      ['node', 'node-jitless'],
    ]), 'executionOrder records only the recorded rounds, which follow the warm-up round\'s order');

    // goccia-interpreter runs the Goccia binary with GOCCIA_JIT=0 in its
    // environment. The stand-in binary refuses to run when it sees it, so the
    // goccia samples pass and the interpreter's fail with its message.
    const fakeGoccia = path.join(tmp, 'fake-goccia');
    fs.writeFileSync(fakeGoccia, [
      '#!/bin/sh',
      'if [ "$GOCCIA_JIT" = 0 ]; then echo "interpreter: GOCCIA_JIT=0" >&2; exit 3; fi',
      'if [ -n "$GOCCIA_JIT_HOT$GOCCIA_OPT" ]; then echo "tuned: GOCCIA_JIT_HOT or GOCCIA_OPT" >&2; exit 4; fi',
      `exec "${process.execPath}" "$1"`,
      '',
    ].join('\n'));
    fs.chmodSync(fakeGoccia, 0o755);
    const modesOutput = path.join(tmp, 'modes.json');
    // The driver's own GOCCIA_JIT=0, GOCCIA_JIT_HOT and GOCCIA_OPT do not reach
    // `goccia`.
    const modes = spawnSync(process.execPath, [
      path.join(__dirname, 'awfy-driver.js'),
      '--manifest', manifestFile,
      '--awfy-dir', tmp,
      '--benchmark', 'Tiny',
      '--engines', 'goccia,goccia-interpreter',
      '--goccia', fakeGoccia,
      '--repetitions', '1',
      '--output', modesOutput,
    ], { encoding: 'utf8', env: { ...process.env, GOCCIA_JIT: '0', GOCCIA_JIT_HOT: '1', GOCCIA_OPT: '0' } });
    assertEqual(modes.status, 0, `the driver runs both Goccia engines: ${modes.stderr}`);
    const modesReport = JSON.parse(fs.readFileSync(modesOutput, 'utf8'));
    const byEngine = Object.fromEntries(modesReport.targets[0].samples.map((sample) => [sample.engine, sample]));
    assertEqual(byEngine.goccia.outcome, 'ok', 'goccia runs without GOCCIA_JIT, GOCCIA_JIT_HOT or GOCCIA_OPT, even when the driver has them');
    assert(!byEngine.goccia.command.includes('GOCCIA_JIT=0'), 'the goccia sample\'s command sets no JIT switch');
    assertEqual(byEngine['goccia-interpreter'].outcome, 'crash', 'goccia-interpreter runs with GOCCIA_JIT=0');
    assert(byEngine['goccia-interpreter'].stderr.includes('interpreter: GOCCIA_JIT=0'), 'the interpreter sample saw GOCCIA_JIT=0');
    assertEqual(byEngine['goccia-interpreter'].command.slice(0, 2).join(' '), 'env GOCCIA_JIT=0', 'the interpreter sample\'s command shows GOCCIA_JIT=0');
    assertEqual(JSON.stringify(modesReport.metadata.engines.find((engine) => engine.name === 'goccia-interpreter').env), '{"GOCCIA_JIT":"0"}',
      'the report records the interpreter engine\'s environment');
    assert(!('env' in modesReport.metadata.engines.find((engine) => engine.name === 'goccia')), 'goccia records no environment');

    // The JSC engines start without the driver's JSC_* options. The stand-in
    // shell drops its flag and refuses to run when it sees one.
    const fakeJsc = path.join(tmp, 'fake-jsc');
    fs.writeFileSync(fakeJsc, [
      '#!/bin/sh',
      'if env | grep -q "^JSC_"; then echo "inherited a JSC_ option" >&2; exit 5; fi',
      'shift',
      `exec "${process.execPath}" "$1"`,
      '',
    ].join('\n'));
    fs.chmodSync(fakeJsc, 0o755);
    const jscOutput = path.join(tmp, 'jsc.json');
    const jscRun = spawnSync(process.execPath, [
      path.join(__dirname, 'awfy-driver.js'),
      '--manifest', manifestFile,
      '--awfy-dir', tmp,
      '--benchmark', 'Tiny',
      '--engines', 'jsc,jsc-jit',
      '--jsc', fakeJsc,
      '--repetitions', '1',
      '--output', jscOutput,
    ], { encoding: 'utf8', env: { ...process.env, JSC_useJIT: 'false', JSC_useFTLJIT: 'false' } });
    assertEqual(jscRun.status, 0, `the driver runs both JSC engines: ${jscRun.stderr}`);
    const jscSamples = JSON.parse(fs.readFileSync(jscOutput, 'utf8')).targets[0].samples;
    assertEqual(jscSamples.map((sample) => `${sample.engine}:${sample.outcome}`).sort().join(','), 'jsc-jit:ok,jsc:ok',
      'the JSC engines run without the driver\'s JSC_useJIT and JSC_useFTLJIT');
    assertEqual(jscSamples.find((sample) => sample.engine === 'jsc-jit').command[1], '--useJIT=true', 'the jsc-jit sample\'s command names its JIT');
  } finally {
    fs.rmSync(tmp, { recursive: true, force: true });
  }
}

console.log('awfy-comment: a column per comparator...');
{
  const ran = (names) => ({ metadata: { engines: names.map((name) => ({ name })) } });
  assertEqual(commentEngines(ran(['goccia', 'qjs', 'node', 'node-jitless', 'jsc'])).join(','), 'goccia,qjs,node-jitless,jsc,node',
    'the comment shows QuickJS, the interpreter-class engines, then JIT Node.js');
  assertEqual(commentEngines(ran(['goccia-baseline', 'goccia-candidate', 'qjs', 'node', 'node-jitless', 'jsc'])).join(','),
    'goccia-baseline,goccia-candidate,qjs,node-jitless,jsc,node', 'a PR comparison shows every comparator it ran');
  assertEqual(commentEngines(ran(['goccia', 'qjs', 'node'])).join(','), 'goccia,qjs,node', 'a report without the new comparators has no empty columns');
  assertEqual(commentEngines(ran(['goccia', 'goccia-interpreter', 'qjs', 'node', 'node-jitless', 'jsc'])).join(','),
    'goccia,goccia-interpreter,qjs,node-jitless,jsc,node', 'the Goccia interpreter follows the default build');
  assertEqual(commentEngines(ran(['goccia', 'qjs', 'node', 'node-jitless', 'jsc', 'jsc-jit'])).join(','),
    'goccia,qjs,node-jitless,jsc,node,jsc-jit', 'JIT JSC follows JIT Node.js, with the engines shown for scale');
  assertEqual(engineLabel('jsc-jit'), 'JSC (JIT)', 'the comment names JSC with its JIT apart from JSC (no JIT)');

  const stats = (median) => ({ ok: 2, rawCount: 2, medianMicros: median, minMicros: median - 1, maxMicros: median + 1 });
  const comparisonEngines = ['goccia-baseline', 'goccia-candidate', 'goccia-interpreter-baseline', 'goccia-interpreter-candidate', 'qjs'];
  const comment = buildAwfyReportComment({
    metadata: { engines: comparisonEngines.map((name) => ({ name })), options: { repetitions: 2 } },
    targets: [{
      kind: 'awfy',
      name: 'NBody',
      summary: {
        checksumAgreement: { ok: true, checksums: ['verified'] },
        engineStats: {
          'goccia-baseline': stats(100),
          'goccia-candidate': stats(100),
          'goccia-interpreter-baseline': stats(400),
          'goccia-interpreter-candidate': stats(300),
          qjs: stats(500),
        },
        ratios: {
          'goccia-candidate_over_goccia-baseline': 1,
          'goccia-interpreter-candidate_over_goccia-interpreter-baseline': 0.75,
        },
      },
    }],
    geomeanRatios: {},
  });
  assert(comment.includes('| Target | Status | Goccia main | Goccia PR | Goccia main interpreter | Goccia PR interpreter | QuickJS | Δ PR vs main | Δ interpreter |'),
    'a PR comparison shows both binaries in both Goccia modes, with a Δ for each mode');
  assert(comment.includes('| NBody | pass | 100.00µs | 100.00µs | 400.00µs | 300.00µs | 0.50ms | ~ overlap (+0.00%) | 🟢 +25.00% |'),
    'the interpreter Δ compares the two interpreter runs');
  assert(comment.includes('Goccia interpreter is the same binary run with GOCCIA_JIT=0'), 'the comment says what the interpreter columns ran');
}

console.log('awfy-ci-report: manifest helpers...');
{
  const manifest = {
    ciReport: {
      repetitions: 5,
      benchmarks: ['NBody', { name: 'CD', innerIterations: 2 }],
      probes: [],
    },
  };
  assertEqual(reportConfig(manifest).repetitions, 5, 'ci report config is preferred');
  assertEqual(targetSpecs(manifest.ciReport, 'benchmarks').join(','), 'NBody,CD:2', 'ci report target specs keep inner iterations');
  assertEqual(
    expectedEnginesForRun({
      engines: 'goccia,qjs,node',
      gocciaBaseline: 'main-loader',
      gocciaCandidate: 'pr-loader',
    }).join(','),
    'goccia-baseline,goccia-candidate,qjs,node',
    'ci report validation expands goccia into baseline/candidate engines',
  );
  assertEqual(
    expectedEnginesForRun({
      engines: 'goccia,goccia-interpreter,qjs',
      gocciaBaseline: 'main-loader',
      gocciaCandidate: 'pr-loader',
    }).join(','),
    'goccia-baseline,goccia-candidate,goccia-interpreter-baseline,goccia-interpreter-candidate,qjs',
    'ci report validation expands goccia-interpreter into baseline/candidate engines too',
  );
}

console.log('awfy-ci-report: validation...');
{
  const manifest = { ciReport: { repetitions: 5 }, driver: { version: 2 }, diagnosticProbes: [] };
  validateReport({
    metadata: { driver: { version: 2 }, options: { repetitions: 5, engineOrder: 'alternate' } },
    targets: [{
      kind: 'awfy',
      name: 'NBody',
      summary: {
        checksumAgreement: { ok: true, checksums: ['verified'] },
        engineStats: {
          goccia: { ok: 5, rawCount: 5, medianMicros: 1000 },
          qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
          node: { ok: 5, rawCount: 5, medianMicros: 250 },
        },
      },
    }],
  }, manifest, ['goccia', 'qjs', 'node']);
  assert(true, 'ci report validation accepts five clean samples');

  validateReport({
    metadata: { driver: { version: 2 }, options: { repetitions: 5, engineOrder: 'alternate' } },
    targets: [{
      kind: 'awfy',
      name: 'NBody',
      summary: {
        checksumAgreement: { ok: true, checksums: ['verified'] },
        engineStats: {
          'goccia-baseline': { ok: 5, rawCount: 5, medianMicros: 1000 },
          'goccia-candidate': { ok: 5, rawCount: 5, medianMicros: 900 },
          qjs: { ok: 5, rawCount: 5, medianMicros: 500 },
          node: { ok: 5, rawCount: 5, medianMicros: 250 },
        },
      },
    }],
  }, manifest, ['goccia-baseline', 'goccia-candidate', 'qjs', 'node']);
  assert(true, 'ci report validation accepts baseline/candidate Goccia samples');

  const clean = (options, driverVersion = 2) => ({
    metadata: { driver: { version: driverVersion }, options },
    targets: [{
      kind: 'awfy',
      name: 'NBody',
      summary: {
        checksumAgreement: { ok: true, checksums: ['verified'] },
        engineStats: {
          goccia: { ok: 5, rawCount: 5, medianMicros: 1000 },
          'node-jitless': { ok: 5, rawCount: 5, medianMicros: 400 },
        },
      },
    }],
  });
  validateReport(clean({ repetitions: 5, engineOrder: 'alternate' }), manifest, ['goccia', 'node-jitless']);
  assert(true, 'ci report validation accepts node-jitless samples');
  assertThrows(() => validateReport(clean({ repetitions: 5, engineOrder: 'fixed' }), manifest, ['goccia', 'node-jitless']),
    'ci report validation requires the alternate engine order');
  assertThrows(() => validateReport(clean({ repetitions: 5, engineOrder: 'alternate' }, 1), manifest, ['goccia', 'node-jitless']),
    'ci report validation requires the manifest driver version');
  assertThrows(() => validateReport(clean({ repetitions: 5, engineOrder: 'alternate' }), manifest, ['goccia', 'qjs']),
    'ci report validation requires every expected engine');
  assertEqual(parseCiReportArgs([]).engines, '', 'the CI report takes its engines from the manifest unless told otherwise');

  const withJsc = (version) => ({
    metadata: {
      driver: { version: 2 },
      options: { repetitions: 5, engineOrder: 'alternate' },
      engines: [{ name: 'goccia', version: 'g' }, { name: 'jsc', version }],
    },
    targets: [{
      kind: 'awfy',
      name: 'NBody',
      summary: {
        checksumAgreement: { ok: true, checksums: ['verified'] },
        engineStats: {
          goccia: { ok: 5, rawCount: 5, medianMicros: 1000 },
          jsc: { ok: 5, rawCount: 5, medianMicros: 300 },
        },
      },
    }],
  });
  validateReport(withJsc('libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1'), manifest, ['goccia', 'jsc']);
  assert(true, 'ci report validation accepts jsc samples with a recorded version');
  assertThrows(() => validateReport(withJsc(''), manifest, ['goccia', 'jsc']),
    'ci report validation requires a recorded JavaScriptCore version');
  assertEqual(ciProtocolFailures(withJsc(''), { repetitions: 5, driverVersion: 2 }, ['goccia']).length, 0, 'the JSC version is required only when JSC was measured');
  const withJscJit = (version) => {
    const report = withJsc('libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1');
    report.metadata.engines.push({ name: 'jsc-jit', version });
    report.targets[0].summary.engineStats['jsc-jit'] = { ok: 5, rawCount: 5, medianMicros: 30 };
    return report;
  };
  validateReport(withJscJit('libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1'), manifest, ['goccia', 'jsc', 'jsc-jit']);
  assert(true, 'ci report validation accepts jsc-jit samples with a recorded version');
  assertEqual(ciProtocolFailures(withJscJit(''), { repetitions: 5, driverVersion: 2 }, ['goccia', 'jsc', 'jsc-jit']).join('\n'),
    'jsc-jit: the report records no JavaScriptCore version', 'jsc-jit must record its JavaScriptCore version too');
  const withInterpreter = (env) => {
    const report = withJsc('libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1');
    report.metadata.engines.push({ name: 'goccia-interpreter', version: 'g', ...(env ? { env } : {}) });
    return report;
  };
  assertEqual(ciProtocolFailures(withInterpreter({ GOCCIA_JIT: '0' }), { repetitions: 5, driverVersion: 2 }, ['goccia', 'goccia-interpreter']).length, 0,
    'an interpreter engine that recorded GOCCIA_JIT=0 passes');
  assertEqual(ciProtocolFailures(withInterpreter(null), { repetitions: 5, driverVersion: 2 }, ['goccia', 'goccia-interpreter']).join('\n'),
    'goccia-interpreter: the report does not record GOCCIA_JIT=0 for it', 'an interpreter engine must record GOCCIA_JIT=0');
}

console.log('ci reports: the CI comparator set and repetitions...');
for (const lane of ['awfy', 'jetstream']) {
  const manifest = JSON.parse(fs.readFileSync(path.join(__dirname, '..', 'perf', lane, 'manifest.json'), 'utf8'));
  const engines = ciReportEngines(manifest.ciReport);
  assertEqual(engines.join(','), 'goccia,goccia-interpreter,qjs,node,node-jitless,jsc,jsc-jit', `${lane} CI runs Goccia with its JIT and as the interpreter, and adds JSC with its JIT off and on to the default comparators`);
  const repetitions = manifest.ciReport.repetitions;
  assertEqual(repetitions, 6, `${lane} CI runs six repetitions`);
  // With the alternate order, each engine runs before each other engine in
  // exactly half the repetitions only when the repetition count is even.
  const orders = Array.from({ length: repetitions }, (_, repetition) => (
    engineOrderForRepetition(engines, repetition, 'alternate')
  ));
  for (const first of engines) {
    for (const second of engines) {
      if (first === second) continue;
      const ahead = orders.filter((order) => order.indexOf(first) < order.indexOf(second)).length;
      assertEqual(ahead * 2, repetitions, `${lane}: ${first} runs before ${second} in half the repetitions`);
    }
  }
}
assertEqual(ciReportEngines({}).join(','), DEFAULT_ENGINES.join(','), 'a CI config without engines runs the driver defaults');

console.log('cross-engine-report: the JavaScriptCore version from its package...');
{
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'awfy-jsc-version-'));
  const savedPath = process.env.PATH;
  try {
    const shell = path.join(tmp, 'jsc');
    fs.writeFileSync(shell, '#!/bin/sh\n', { mode: 0o755 });
    // A stand-in dpkg-query: -S names the owner the test asks for, and -W
    // prints a version only for the package name it is given back.
    const owner = path.join(tmp, 'owner');
    fs.writeFileSync(path.join(tmp, 'dpkg-query'), [
      '#!/bin/sh',
      `if [ "$1" = "-S" ]; then echo "$(cat ${JSON.stringify(owner)}): $2"; exit 0; fi`,
      'if [ "$1" = "-W" ]; then [ "$3" = "libjavascriptcoregtk-bin" ] || [ "$3" = "libjavascriptcoregtk-bin:amd64" ] || exit 1; printf "2.52.6-0ubuntu0.24.04.1"; exit 0; fi',
      'exit 1',
      '',
    ].join('\n'), { mode: 0o755 });
    process.env.PATH = `${tmp}${path.delimiter}${savedPath}`;
    fs.writeFileSync(owner, 'libjavascriptcoregtk-bin');
    assertEqual(jscVersion(shell, 'linux'), 'libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1', 'the version is the owning package\'s');
    assertEqual(jscVersion('jsc', 'linux'), 'libjavascriptcoregtk-bin 2.52.6-0ubuntu0.24.04.1', 'a bare shell name is found on PATH');
    fs.writeFileSync(owner, 'libjavascriptcoregtk-bin:amd64');
    assertEqual(jscVersion(shell, 'linux'), 'libjavascriptcoregtk-bin:amd64 2.52.6-0ubuntu0.24.04.1', 'an architecture-qualified owner keeps its qualifier');
    assertEqual(jscVersion(path.join(tmp, 'missing-jsc'), 'linux'), '', 'a missing shell has no version');
    assertEqual(jscVersion(shell, 'darwin'), '', 'a macOS shell outside the framework has no version');
  } finally {
    process.env.PATH = savedPath;
    fs.rmSync(tmp, { recursive: true, force: true });
  }
}

console.log('awfy-driver: temp dirs are owned, reaped however the driver ends, and cleaned by marker...');
{
  const ownerScript = path.join(__dirname, 'lib', 'owned-temp-dir.js');
  // Every directory below lives in a root of its own, so the checks never see
  // another run's directories. os.tmpdir() reads TMPDIR, and TEMP and TMP on
  // Windows.
  const root = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'owned-temp-dir-test-')));
  const tempVariables = ['TMPDIR', 'TEMP', 'TMP'];
  const savedTemp = tempVariables.map((name) => process.env[name]);
  const tempEnv = Object.fromEntries(tempVariables.map((name) => [name, root]));
  const pause = (ms) => Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms);
  // The reaper removes a directory shortly after its owner ends.
  const goneWithin = (dir, ms = 10000) => {
    for (let waited = 0; waited < ms; waited += 50) {
      if (!fs.existsSync(dir)) return true;
      pause(50);
    }
    return !fs.existsSync(dir);
  };
  try {
    Object.assign(process.env, tempEnv);
    const own = makeOwnedTempDir('goccia-awfy-');
    const marker = readOwner(own.dir);
    assert(marker !== null, 'the marker is one this version reads');
    assertEqual(marker.pid, process.pid, 'the marker names the process that made the directory');
    assertEqual(marker.host, os.hostname(), 'the marker names the host');
    assertEqual(marker.kept, false, 'a directory made to be removed says so');
    assertEqual(path.dirname(own.dir), root, 'the directory is made under os.tmpdir()');
    own.release();
    assert(!fs.existsSync(own.dir), 'release() removes the directory');

    const machine = 'a'.repeat(32);
    const here = { host: 'h', machineId: machine, pidNamespace: 'pid:[1]', procShowsOwnPids: true };
    const owner = { host: 'h', machineId: machine, pidNamespace: 'pid:[1]', pid: 10, startTicks: '500' };
    const judge = (overrides, ownerOverrides = {}) => ownerEnded({ ...owner, ...ownerOverrides },
      { current: here, platform: 'linux', state: () => 'running', stat: (pid) => ({ pid, startTicks: '500' }), ...overrides });
    assertEqual(judge({}), false, 'a running owner has not ended');
    assertEqual(judge({ state: () => 'gone' }), true, 'an owner whose pid is gone has ended');
    assertEqual(judge({ state: () => 'unknown' }), false, 'an owner the system cannot report on has not ended');
    assertEqual(judge({ stat: (pid) => ({ pid, startTicks: '900' }) }), true, 'a later process with the owner\'s pid is not the owner');
    assertEqual(judge({ stat: () => null }), false, 'a running pid whose start cannot be read is the owner');
    assertEqual(judge({ stat: (pid) => ({ pid, startTicks: '900' }) }, { startTicks: null }), false, 'an owner with no recorded start is judged by its pid alone');
    assertEqual(judge({ state: () => 'gone', current: { ...here, host: 'other' } }), false, 'an owner on another host is never judged');
    assertEqual(judge({ state: () => 'gone', current: { ...here, machineId: 'b'.repeat(32) } }), false, 'an owner on another machine of the same name is never judged');
    assertEqual(judge({ state: () => 'gone', current: { ...here, machineId: null } }), false, 'a machine id on one side only is another machine');
    assertEqual(judge({ state: () => 'gone', current: { ...here, pidNamespace: 'pid:[2]' } }), false, 'an owner in another PID namespace is never judged');
    assertEqual(judge({ state: () => 'gone', current: { ...here, pidNamespace: null } }, { pidNamespace: null }), false, 'on Linux, an unknown PID namespace judges nothing');
    assertEqual(judge({ state: () => 'gone', current: { ...here, procShowsOwnPids: false } }), false, 'a /proc of another namespace judges nothing');
    assertEqual(judge({ state: () => 'gone', platform: 'darwin', current: { host: 'h', machineId: null, pidNamespace: null } }, { machineId: null, pidNamespace: null }), true,
      'without /proc, a gone pid on the same host has ended');
    assertEqual(judge({ platform: 'darwin', current: { host: 'h', machineId: null, pidNamespace: null } }, { machineId: null, pidNamespace: null }), false,
      'without /proc, a running pid is the owner');
    assertEqual(judge({ state: () => 'gone', current: { ...here, machineId: 'unreadable' } }, { machineId: 'unreadable' }), false,
      'an /etc/machine-id that could not be read judges nothing, even on both sides');

    // Markers that do not say whose a directory is never authorize removal.
    const writeMarker = (name, content) => {
      const dir = path.join(root, name);
      fs.mkdirSync(dir);
      fs.writeFileSync(path.join(dir, OWNER_FILE), typeof content === 'string' ? content : JSON.stringify(content));
      return dir;
    };
    const valid = { ...identityOfThisProcess(), version: OWNER_VERSION, pid: 2147483646, startTicks: null, kept: false };
    for (const [name, content] of [
      ['goccia-bad-version', { ...valid, version: OWNER_VERSION - 1 }],
      ['goccia-bad-ticks', { ...valid, startTicks: 'soon' }],
      ['goccia-bad-machine', { ...valid, machineId: 'not-a-machine-id' }],
      ['goccia-bad-namespace', { ...valid, pidNamespace: 'mnt:[1]' }],
      ['goccia-bad-script', { ...valid, script: { name: 'x' } }],
      ['goccia-bad-pid', { ...valid, pid: -1 }],
      ['goccia-no-kept', { ...valid, kept: undefined }],
      ['goccia-not-json', '{'],
      ['goccia-too-big', JSON.stringify({ ...valid, pad: 'x'.repeat(70000) })],
    ]) {
      assertEqual(readOwner(writeMarker(name, content)), null, `${name}: the marker is refused`);
    }
    const linked = path.join(root, 'goccia-linked-marker');
    fs.mkdirSync(linked);
    fs.writeFileSync(path.join(root, 'elsewhere.json'), JSON.stringify(valid));
    if (process.platform !== 'win32') {
      fs.symlinkSync(path.join(root, 'elsewhere.json'), path.join(linked, OWNER_FILE));
      assertEqual(readOwner(linked), null, 'a marker that is a symbolic link is refused');
    }
    const ownerless = cleanStaleOwnedTempDirs({ root });
    assertEqual(ownerless.removed.length, 0, 'refused markers authorize nothing');
    assert(ownerless.unmarked.includes(path.join(root, 'goccia-bad-pid')), 'a refused marker is listed as unmarked');
    for (const name of ['goccia-bad-version', 'goccia-bad-ticks', 'goccia-bad-machine', 'goccia-bad-namespace', 'goccia-bad-script', 'goccia-bad-pid', 'goccia-no-kept', 'goccia-not-json', 'goccia-too-big', 'goccia-linked-marker'])
      fs.rmSync(path.join(root, name), { recursive: true, force: true });

    if (process.platform !== 'win32') {
      // A child that makes its directory, writes its path, and then waits.
      const childFile = path.join(root, 'child.js');
      fs.writeFileSync(childFile, [
        `const { makeOwnedTempDir } = require(${JSON.stringify(ownerScript)});`,
        `const dir = makeOwnedTempDir('goccia-awfy-', { keep: process.argv[2] === 'keep' }).dir;`,
        `require('fs').writeFileSync(process.argv[3], dir);`,
        'setInterval(() => {}, 1000);',
      ].join('\n'));
      let readyCount = 0;
      const runChild = (signal, mode = 'remove') => {
        readyCount += 1;
        const ready = path.join(root, `ready-${readyCount}`);
        // Paths go to the shell as arguments, never into its script.
        const result = spawnSync('/bin/sh', ['-c', [
          '"$1" "$2" "$3" "$4" &',
          'child=$!',
          'while [ ! -s "$4" ]; do sleep 0.05; done',
          'kill -"$5" $child',
          'wait $child',
          'echo "status $?"',
        ].join('\n'), 'sh', process.execPath, childFile, mode, ready, signal], { encoding: 'utf8', env: { ...process.env, ...tempEnv }, timeout: 30000 });
        assert(result.status === 0 && fs.existsSync(ready), `the child fixture ran: ${result.status} ${result.stderr}`);
        return { dir: fs.readFileSync(ready, 'utf8'), stdout: result.stdout.trim() };
      };
      for (const signal of ['TERM', 'INT', 'HUP', 'KILL']) {
        const { dir, stdout } = runChild(signal);
        assertEqual(stdout, `status ${128 + os.constants.signals[`SIG${signal}`]}`, `SIG${signal} still ends the owner at once`);
        assert(goneWithin(dir), `after SIG${signal} the reaper removes the directory`);
      }

      // The real driver: a SIGTERM during its first sample ends it there, with
      // the signal's status, no further sample, and no directory left. The
      // stand-in sample holds until the driver has gone, so the driver must
      // end during it.
      const standIn = path.join(root, 'held-runner');
      const invocations = path.join(root, 'invocations');
      const releaseFile = path.join(root, 'release');
      fs.writeFileSync(standIn, [
        '#!/bin/sh',
        // The driver asks every engine for its version; that is no sample.
        'case "$1" in --version) echo stand-in; exit 0;; esac',
        'echo run >> "$AWFY_TEST_INVOCATIONS"',
        // Held until released, and never longer than 30 seconds.
        'waited=0',
        'while [ ! -e "$AWFY_TEST_RELEASE" ] && [ $waited -lt 600 ]; do sleep 0.05; waited=$((waited + 1)); done',
        `echo '${RESULT_MARKER}{"durationMicros":5,"checksum":"1","verificationPassed":true}'`,
        '',
      ].join('\n'), { mode: 0o755 });
      const driverRoot = fs.mkdtempSync(path.join(root, 'driver-'));
      const report = path.join(root, 'report.json');
      const driven = spawnSync('/bin/sh', ['-c', [
        '"$1" "$2" --probe loop-dispatch-floor:1 --engines goccia --goccia "$3" --repetitions 3 --output "$4" 2>/dev/null &',
        'driver=$!',
        'while [ ! -s "$AWFY_TEST_INVOCATIONS" ]; do sleep 0.05; done',
        'kill -TERM $driver',
        // A driver that outlives the signal by 10 seconds fails the test, and
        // is stopped here so nothing of it stays behind.
        'tries=0',
        'while kill -0 $driver 2>/dev/null && [ $tries -lt 200 ]; do sleep 0.05; tries=$((tries + 1)); done',
        'if kill -0 $driver 2>/dev/null; then kill -KILL $driver; touch "$AWFY_TEST_RELEASE"; wait $driver; echo "status survived"; exit 0; fi',
        'wait $driver',
        'echo "status $?"',
        'touch "$AWFY_TEST_RELEASE"',
      ].join('\n'), 'sh', process.execPath, path.join(__dirname, 'awfy-driver.js'), standIn, report], {
        encoding: 'utf8',
        cwd: path.join(__dirname, '..'),
        env: { ...process.env, TMPDIR: driverRoot, TEMP: driverRoot, TMP: driverRoot, AWFY_TEST_INVOCATIONS: invocations, AWFY_TEST_RELEASE: releaseFile },
        timeout: 60000,
      });
      assertEqual(driven.stdout.trim(), `status ${128 + os.constants.signals.SIGTERM}`, 'a SIGTERM ends the driver during its sample, with its status');
      // The released sample ends; a driver still alive would start the next.
      pause(1000);
      assertEqual(fs.readFileSync(invocations, 'utf8').split('\n').filter(Boolean).length, 1, 'the driver dispatches no sample after the SIGTERM');
      assert(!fs.existsSync(report), 'a stopped driver writes no report');
      const leftovers = fs.readdirSync(driverRoot).filter((name) => name.startsWith('goccia-awfy-'));
      assert(leftovers.every((name) => goneWithin(path.join(driverRoot, name))), 'the stopped driver\'s directory is reaped');
      assertEqual(fs.readdirSync(driverRoot).length, 0, 'the stopped driver leaves no directory');

      // A kept directory outlives its owner, and only --include-kept removes it.
      const kept = runChild('KILL', 'keep');
      pause(500);
      assert(fs.existsSync(kept.dir), 'a kept directory has no reaper');
      // A stale directory: its owner, a finished process, did not end cleanly.
      const finished = spawnSync(process.execPath, ['-e', 'console.log(process.pid)'], { encoding: 'utf8' });
      const stale = path.join(root, 'goccia-awfy-stale');
      fs.mkdirSync(stale);
      fs.writeFileSync(path.join(stale, OWNER_FILE), JSON.stringify({ ...identityOfThisProcess(), version: OWNER_VERSION, pid: Number(finished.stdout.trim()), startTicks: null, kept: false }));
      fs.writeFileSync(path.join(stale, 'bundle.js'), '');
      const live = makeOwnedTempDir('goccia-awfy-');
      const unmarked = fs.mkdtempSync(path.join(root, 'goccia-awfy-'));
      const dry = cleanStaleOwnedTempDirs({ root, dryRun: true });
      assertEqual(dry.removed.map((entry) => entry.dir).join(), stale, 'a dry run names only the stale directory');
      assert(fs.existsSync(stale), 'a dry run removes nothing');
      const cleaned = cleanStaleOwnedTempDirs({ root });
      assertEqual(cleaned.removed.map((entry) => entry.dir).join(), stale, 'only the directory of an ended owner is removed');
      assert(!fs.existsSync(stale), 'the stale directory is gone');
      assert(fs.existsSync(live.dir), 'a live run\'s directory with the same prefix stays');
      assert(fs.existsSync(kept.dir), 'a directory kept on request stays');
      assert(cleaned.unmarked.includes(unmarked) && fs.existsSync(unmarked), 'a directory without a marker is listed and left alone');
      assertEqual(cleanStaleOwnedTempDirs({ root, includeKept: true }).removed.map((entry) => entry.dir).join(), kept.dir,
        '--include-kept also removes a kept directory of an ended owner');
      live.release();

      // A removal that fails part way keeps the marker, so a later cleanup
      // can finish it.
      if (typeof process.getuid === 'function' && process.getuid() !== 0) {
        const stuck = path.join(root, 'goccia-awfy-stuck');
        fs.mkdirSync(path.join(stuck, 'locked'), { recursive: true });
        fs.writeFileSync(path.join(stuck, 'locked', 'copy'), '');
        fs.writeFileSync(path.join(stuck, OWNER_FILE), JSON.stringify({ ...identityOfThisProcess(), version: OWNER_VERSION, pid: Number(finished.stdout.trim()), startTicks: null, kept: false }));
        fs.chmodSync(path.join(stuck, 'locked'), 0o500);
        const partial = cleanStaleOwnedTempDirs({ root });
        fs.chmodSync(path.join(stuck, 'locked'), 0o700);
        assertEqual(partial.failed.map((entry) => entry.dir).join(), stuck, 'a removal that fails is reported');
        assert(readOwner(stuck) !== null, 'and keeps the marker');
        assertEqual(cleanStaleOwnedTempDirs({ root }).removed.map((entry) => entry.dir).join(), stuck, 'a later cleanup finishes it');

        // The last step failing (a temp directory that refuses removals)
        // puts the marker back.
        const shut = fs.mkdtempSync(path.join(root, 'shut-'));
        const inShut = path.join(shut, 'goccia-awfy-last');
        fs.mkdirSync(inShut);
        fs.writeFileSync(path.join(inShut, 'bundle.js'), '');
        fs.writeFileSync(path.join(inShut, OWNER_FILE), JSON.stringify({ ...identityOfThisProcess(), version: OWNER_VERSION, pid: Number(finished.stdout.trim()), startTicks: null, kept: false }));
        fs.chmodSync(shut, 0o500);
        const last = cleanStaleOwnedTempDirs({ root: shut });
        fs.chmodSync(shut, 0o700);
        assertEqual(last.failed.map((entry) => entry.dir).join(), inShut, 'a directory that cannot be removed is reported');
        assert(readOwner(inShut) !== null, 'and gets its marker back');
        assertEqual(cleanStaleOwnedTempDirs({ root: shut }).removed.map((entry) => entry.dir).join(), inShut, 'so a later cleanup finishes it');
      }

      // A directory replaced after it was judged is not the one removed: a
      // link put in its place leaves the link's target alone.
      const judged = path.join(root, 'goccia-awfy-judged');
      fs.mkdirSync(judged);
      const judgedIdentity = fs.lstatSync(judged);
      fs.renameSync(judged, path.join(root, 'judged-moved'));
      const victim = path.join(root, 'victim');
      fs.mkdirSync(victim);
      fs.writeFileSync(path.join(victim, 'keep.txt'), 'keep');
      fs.symlinkSync(victim, judged);
      assertThrows(() => removeOwnedDir(judged, { dev: judgedIdentity.dev, ino: judgedIdentity.ino }), 'a link in place of the judged directory is refused');
      assert(fs.existsSync(path.join(victim, 'keep.txt')), 'and its target keeps its files');
      fs.unlinkSync(judged);
      fs.mkdirSync(judged);
      assertThrows(() => removeOwnedDir(judged, { dev: judgedIdentity.dev, ino: judgedIdentity.ino }), 'another directory in its place is refused');
      assert(fs.existsSync(judged), 'and left');

      const cli = spawnSync(process.execPath, [ownerScript, '--clean-stale', '--dry-run'], { encoding: 'utf8', env: { ...process.env, ...tempEnv } });
      assertEqual(cli.status, 0, `the cleanup command runs: ${cli.stderr}`);
      assert(cli.stdout.includes(`left ${unmarked} (no owner marker`), 'the cleanup command reports what it leaves');
      const notADirectory = path.join(root, 'a-file');
      fs.writeFileSync(notADirectory, '');
      const unreadable = spawnSync(process.execPath, [ownerScript, '--clean-stale'], { encoding: 'utf8', env: { ...process.env, TMPDIR: notADirectory } });
      assert(unreadable.status === 1 && unreadable.stderr.includes('cannot scan'), `a temp directory that cannot be read fails the cleanup: ${unreadable.status} ${unreadable.stderr}`);
      assertEqual(spawnSync(process.execPath, [ownerScript], { encoding: 'utf8' }).status, 2, 'the cleanup command needs --clean-stale');
    }
  } finally {
    tempVariables.forEach((name, index) => {
      if (savedTemp[index] === undefined) delete process.env[name];
      else process.env[name] = savedTemp[index];
    });
    fs.rmSync(root, { recursive: true, force: true });
  }
}

console.log('cross-engine-report: runner hardware metadata...');
{
  const azureFiles = {
    '/proc/cpuinfo': [
      'processor\t: 0',
      'vendor_id\t: AuthenticAMD',
      'cpu family\t: 25',
      'model\t\t: 1',
      'model name\t: AMD EPYC 7763 64-Core Processor',
      'stepping\t: 1',
      '',
      'processor\t: 1',
      'model name\t: Ignored Second Stanza',
    ].join('\n'),
    '/sys/devices/virtual/dmi/id/sys_vendor': 'Microsoft Corporation\n',
    '/sys/devices/virtual/dmi/id/product_name': 'Virtual Machine\n',
  };
  let lscpuEnv = null;
  const azure = collectPlatformMetadata({
    platform: 'linux',
    release: '7.0.0-1020-azure',
    arch: 'x64',
    cpus: [{ model: 'AMD EPYC   7763 64-Core Processor' }, {}, {}, {}],
    readFile: (fileName) => {
      if (fileName in azureFiles) return azureFiles[fileName];
      throw new Error('ENOENT');
    },
    spawn: (command, _args, options) => {
      if (command === 'lscpu') lscpuEnv = options?.env ?? null;
      return { status: 0, stdout: 'Hypervisor vendor: Microsoft\n' };
    },
  });
  assertEqual(lscpuEnv?.LC_ALL, 'C', 'runs lscpu under LC_ALL=C for locale-independent parsing');
  assertEqual(azure.cpuModel, 'AMD EPYC 7763 64-Core Processor', 'normalizes CPU model whitespace');
  assertEqual(azure.cpuVendor, 'AuthenticAMD', 'reads CPU vendor from /proc/cpuinfo');
  assertEqual(azure.cpuFamily, 25, 'reads CPU family');
  assertEqual(azure.cpuModelId, 1, 'reads CPU model id');
  assertEqual(azure.cpuStepping, 1, 'reads CPU stepping');
  assertEqual(azure.hypervisor, 'Microsoft', 'reads hypervisor vendor from lscpu');
  assertEqual(azure.cloud, 'azure', 'classifies Azure runners');
  assertEqual(azure.cpus, 4, 'records logical CPU count');
  assertEqual(
    formatPlatformSummary(azure),
    'AMD EPYC 7763 64-Core Processor (4 vCPU, linux/x64, Azure)',
    'formats Azure runner summary',
  );

  const azureNextKernel = { ...azure, release: '7.0.0-1025-azure', cpuStepping: 2 };
  assertEqual(
    platformHardwareSignature(azureNextKernel),
    platformHardwareSignature(azure),
    'minor kernel release and stepping updates keep the same hardware signature',
  );

  const awsFiles = {
    '/proc/cpuinfo': 'processor\t: 0\nvendor_id\t: AuthenticAMD\ncpu family\t: 25\nmodel\t\t: 17\n',
    '/sys/devices/virtual/dmi/id/sys_vendor': 'Amazon EC2\n',
    '/sys/devices/virtual/dmi/id/product_name': 'c7a.xlarge\n',
  };
  const aws = collectPlatformMetadata({
    platform: 'linux',
    release: '7.0.0-1018-aws',
    arch: 'x64',
    cpus: [{ model: 'unknown' }, {}, {}, {}],
    readFile: (fileName) => {
      if (fileName in awsFiles) return awsFiles[fileName];
      throw new Error('ENOENT');
    },
    spawn: () => ({ status: 0, stdout: 'Model name: AMD EPYC 9R14 Processor\nHypervisor vendor: KVM\n' }),
  });
  assertEqual(aws.cpuModel, 'AMD EPYC 9R14 Processor', 'falls back to lscpu when os.cpus reports unknown and ignores numeric processor id');
  assertEqual(aws.cloud, 'aws', 'classifies AWS runners');
  assertEqual(aws.machineProduct, 'c7a.xlarge', 'records specific EC2 instance product');
  assert(
    platformHardwareSignature(aws) !== platformHardwareSignature(azure),
    'different CPU and cloud host produce distinct hardware signatures',
  );
  assertEqual(
    formatPlatformSummary(aws),
    'AMD EPYC 9R14 Processor (4 vCPU, linux/x64, AWS c7a.xlarge)',
    'formats AWS runner summary with specific product',
  );

  const oem = collectPlatformMetadata({
    platform: 'linux',
    release: '6.8.0-generic',
    arch: 'x64',
    cpus: [{ model: 'AMD Ryzen 9 9950X' }],
    readFile: (fileName) => {
      if (fileName.endsWith('sys_vendor')) return 'To Be Filled By O.E.M.\n';
      if (fileName.endsWith('product_name')) return 'System Product Name\n';
      throw new Error('ENOENT');
    },
    spawn: () => ({ status: 1, stdout: '' }),
  });
  assertEqual(oem.machineVendor, null, 'drops generic OEM vendor placeholders');
  assertEqual(oem.machineProduct, null, 'drops generic OEM product placeholders');
  assertEqual(oem.cloud, null, 'does not classify bare-metal Linux as a cloud provider');

  const mac = collectPlatformMetadata({
    platform: 'darwin',
    release: '25.0.0',
    arch: 'arm64',
    cpus: [{ model: '' }],
    spawn: () => ({ status: 0, stdout: 'Apple M4 Max\n' }),
  });
  assertEqual(mac.cpuModel, 'Apple M4 Max', 'falls back to sysctl brand string on macOS');
  assertEqual(mac.cpuVendor, 'Apple', 'derives Apple vendor on Apple Silicon');

  const commentWithRunner = buildAwfyReportComment({
    metadata: {
      platform: azure,
      engines: [{ name: 'goccia' }, { name: 'qjs' }, { name: 'node' }],
    },
    targets: [],
    geomeanRatios: {},
  });
  assert(
    commentWithRunner.includes('Runner: AMD EPYC 7763 64-Core Processor (4 vCPU, linux/x64, Azure).'),
    'AWFY PR comment includes runner hardware summary',
  );
}

console.log(`awfy-driver: ${passed} assertions passed.`);
