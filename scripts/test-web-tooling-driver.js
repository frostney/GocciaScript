#!/usr/bin/env node

const {
  DEFAULT_GOCCIA_FLAGS,
  classifyProcessOutcome,
  manifestWorkloads,
  parseArgs,
  parseMetric,
  summarizeSamples,
  webToolingEntrySource,
  webToolingVirtualFSSource,
  workloadGocciaFlags,
} = require('./web-tooling-driver.js');
const {
  targetSpecs,
  validateReport,
  workloadTimeoutMs,
} = require('./web-tooling-ci-report.js');
const { mergeReports } = require('./web-tooling-merge-reports.js');
const {
  MARKER,
  buildWebToolingReportComment,
  formatRunsPerSecond,
  targetStatus,
} = require('./web-tooling-comment.js');

let passed = 0;

function assert(condition, message) {
  if (!condition) throw new Error(`Assertion failed: ${message}`);
  passed += 1;
}

function assertEqual(actual, expected, message) {
  if (actual !== expected) {
    throw new Error(`${message}\n  expected: ${JSON.stringify(expected)}\n  actual:   ${JSON.stringify(actual)}`);
  }
  passed += 1;
}

console.log('web-tooling-driver: CLI parsing...');
{
  const options = parseArgs([
    '--web-tooling-dir', 'suite',
    '--workload', 'acorn',
    '--repetitions=2',
    '--timeout-ms', '123',
  ]);
  assertEqual(options.webToolingDir, 'suite', 'parses web-tooling checkout');
  assertEqual(options.workloads.join(','), 'acorn', 'parses workload list');
  assertEqual(options.repetitions, 2, 'parses repetitions');
  assertEqual(options.timeoutMs, 123, 'parses timeout');
  assertEqual(options.timeoutExplicit, true, 'tracks explicit timeout override');
  assert(DEFAULT_GOCCIA_FLAGS.includes('--unsafe-function-constructor'), 'Web Tooling enables dynamic Function compatibility');
}

console.log('web-tooling-driver: manifest workloads...');
{
  const manifest = {
    webTooling: {
      workloads: ['acorn', 'babel'],
      maxMemoryBytesByWorkload: { postcss: 25000000 },
    },
  };
  assertEqual(manifestWorkloads(manifest).join(','), 'acorn,babel', 'reads workload list');
  assertEqual(workloadGocciaFlags(manifest, 'acorn').length, 0, 'ordinary workloads keep the default memory ceiling');
  assertEqual(workloadGocciaFlags(manifest, 'postcss').join(','), '--max-memory=25000000', 'workload memory ceilings become Goccia flags');
}

console.log('web-tooling-driver: generated harness...');
{
  const entry = webToolingEntrySource('acorn');
  assert(entry.includes('require("./acorn-benchmark")'), 'entry statically imports one workload');
  assert(entry.includes('target.fn();'), 'entry invokes the upstream workload directly');
  assert(!entry.includes('Benchmark.Suite'), 'entry does not bundle Benchmark.js measurement machinery');

  const vfs = webToolingVirtualFSSource([
    {
      fileName: 'third_party/input.js',
      request: 'raw-loader!../third_party/input.js',
    },
  ]);
  assert(vfs.includes('files["third_party/input.js"]'), 'VFS embeds selected workload payloads');
  const vfsModule = { exports: {} };
  Function('module', 'exports', 'require', vfs)(
    vfsModule,
    vfsModule.exports,
    () => 'payload',
  );
  assertEqual(vfsModule.exports.readFileSync('third_party/input.js'), 'payload', 'VFS exposes synchronous reads');
  vfsModule.exports.readFile('third_party/input.js', (error, value) => {
    assertEqual(error, null, 'VFS callback read succeeds');
    assertEqual(value, 'payload', 'VFS callback read returns the payload');
  });
}

console.log('web-tooling-driver: output parsing...');
{
  const metric = parseMetric([
    'Running Web Tooling Benchmark v0.5.3...',
    '-------------------------------------',
    '         acorn:  8.59 runs/s',
    '-------------------------------------',
    'Geometric mean:  8.59 runs/s',
    '',
  ].join('\n'), 'acorn');
  assertEqual(metric.runsPerSecond, 8.59, 'parses workload runs/s');
  assertEqual(metric.geometricMean, 8.59, 'parses geomean runs/s');
  assertEqual(parseMetric('no benchmark output', 'acorn'), null, 'missing metrics return null');
}

console.log('web-tooling-driver: outcome classification...');
{
  assertEqual(
    classifyProcessOutcome({ status: 0, signal: null }, { runsPerSecond: 1 }, '', ''),
    'ok',
    'metric plus zero exit is ok',
  );
  assertEqual(
    classifyProcessOutcome({ status: 0, signal: null }, null, '', ''),
    'missing-result',
    'zero exit without metric is missing-result',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, '', 'JavaScript heap out of memory'),
    'oom',
    'oom stderr is classified',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'SyntaxError: Unterminated regular expression literal', ''),
    'syntax-error',
    'Goccia syntax errors are not process crashes',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'ReferenceError: missing is not defined', ''),
    'runtime-error',
    'Goccia runtime errors are not process crashes',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'Fatal error: Range check error', ''),
    'crash',
    'native fatal errors remain crashes',
  );
  // #1129: GocciaRunner's real output for a syntax error. It prints the
  // failing source under the error, and that source can hold `oom` as a word.
  const syntaxErrorWithExcerpt = [
    'SyntaxError: Expected expression',
    '  Suggestion: Expected a value, variable, or expression here',
    '  --> bench.js:2:14',
    '   1 | const oom = 1;',
    '   2 | let x = a << ;',
    '     |              ^',
    '   3 | ',
    '',
  ].join('\n');
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, syntaxErrorWithExcerpt, ''),
    'syntax-error',
    'a source excerpt holding oom does not turn a syntax error into oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, '   1 | throw "out of memory";\nError: boom\n', ''),
    'crash',
    'an out-of-memory phrase inside the source excerpt is not an engine report',
  );
  assertEqual(
    classifyProcessOutcome({ status: 0, signal: null }, { runsPerSecond: 1 }, 'oom: retrying after out of memory\n', ''),
    'ok',
    'a run that exits 0 with a metric is ok even when it logs out of memory',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'ReferenceError: oom is not defined\n', ''),
    'runtime-error',
    'a name quoted in an error message is not an oom report',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'OOM killed\n', ''),
    'crash',
    'a bare OOM word is no evidence: the kernel OOM killer shows as SIGKILL',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, [
      'RangeError: Allocation failed: GC heap size exceeds the configured memory limit',
      '  Suggestion: call Goccia.gc() to free unreachable objects, or increase the limit with --max-memory',
      '  --> postcss.js:2:14',
      '   1 | const a = [];',
      '   2 | for (let i = 0; ; i++) a.push({ x: [1,2,3,4,5,6,7,8] });',
      '     |              ^',
      '   3 | ',
      '',
    ].join('\n'), ''),
    'oom',
    'the engine memory-limit RangeError is oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'Fatal error: Live heap of 50050352 bytes exceeds the memory limit of 50000000 bytes\n', ''),
    'oom',
    'the engine run-ending live heap limit is oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'Fatal error: An allocation of 4096 bytes does not fit under the memory limit of 50000000 bytes\n', ''),
    'oom',
    'the engine run-ending allocation refusal is oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, [
      'RangeError: Maximum call stack size exceeded',
      '  Suggestion: the call stack reached the memory limit; bound the recursion, or increase the limit with --max-memory',
      '  --> bench.js:1:30',
      '',
    ].join('\n'), ''),
    'oom',
    'a call stack that reached the memory limit is oom',
  );
  assertEqual(
    classifyProcessOutcome({ status: 1, signal: null }, null, 'RangeError: Maximum call stack size exceeded\n  --> bench.js:1:18\n', ''),
    'runtime-error',
    'a call stack that reached its frame limit is a runtime error',
  );
  assertEqual(
    classifyProcessOutcome({ status: null, signal: 'SIGKILL' }, null, syntaxErrorWithExcerpt, ''),
    'oom',
    'SIGKILL is oom whatever the output says',
  );
}

console.log('web-tooling-driver: statistics...');
{
  const summary = summarizeSamples([
    { outcome: 'ok', runsPerSecond: 8 },
    { outcome: 'ok', runsPerSecond: 10 },
    { outcome: 'timeout', runsPerSecond: null },
    { outcome: 'syntax-error', runsPerSecond: null },
    { outcome: 'runtime-error', runsPerSecond: null },
  ]);
  assertEqual(summary.ok, 2, 'summary counts ok samples');
  assertEqual(summary.timeout, 1, 'summary counts timeouts');
  assertEqual(summary.syntaxError, 1, 'summary counts syntax errors');
  assertEqual(summary.runtimeError, 1, 'summary counts runtime errors');
  assertEqual(summary.medianRunsPerSecond, 9, 'summary reports median runs/s');
}

console.log('web-tooling-ci-report: validation...');
{
  const manifest = {
    driver: { version: 4 },
    webTooling: { workloads: ['acorn', 'coffeescript'] },
    ciReport: {
      repetitions: 1,
      timeoutMs: 300000,
      timeoutMsByWorkload: {
        coffeescript: 900000,
        postcss: 3600000,
      },
      workloads: ['acorn', 'coffeescript'],
    },
  };
  assertEqual(targetSpecs(manifest.ciReport, manifest).join(','), 'acorn,coffeescript', 'ci target specs keep all workloads');
  assertEqual(workloadTimeoutMs(manifest.ciReport, 'acorn'), 300000, 'ci uses the five-minute workload timeout');
  assertEqual(workloadTimeoutMs(manifest.ciReport, 'coffeescript'), 900000, 'ci applies the CoffeeScript timeout override');
  assertEqual(workloadTimeoutMs(manifest.ciReport, 'postcss'), 3600000, 'ci applies the PostCSS timeout override');
  const okReport = () => ({
    metadata: { driver: { version: 4 }, options: { repetitions: 1 } },
    summary: { workloadCount: 2 },
    targets: [
      {
        kind: 'web-tooling',
        name: 'acorn',
        build: { outcome: 'ok' },
        summary: { ok: 1 },
      },
      {
        kind: 'web-tooling',
        name: 'coffeescript',
        build: { outcome: 'ok' },
        summary: { ok: 1 },
      },
    ],
  });

  validateReport(okReport(), manifest);
  assert(true, 'ci report validation accepts workload reports whose samples are all ok');

  function assertRejects(mutate, expectedFragment, message) {
    const report = okReport();
    mutate(report);
    let error = null;
    try {
      validateReport(report, manifest);
    } catch (e) {
      error = e;
    }
    assert(error !== null, `${message} (expected a throw)`);
    assert(
      String(error.message).includes(expectedFragment),
      `${message} (expected message containing ${JSON.stringify(expectedFragment)}, got ${JSON.stringify(String(error?.message))})`,
    );
  }

  // Outcome gating: any non-ok sample outcome must fail the job rather than
  // being recorded and reported as a passing run.
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, syntaxError: 1 }; },
    'non-ok sample outcomes (syntaxError=1)',
    'ci report validation rejects syntax-error samples',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, timeout: 1 }; },
    'non-ok sample outcomes (timeout=1)',
    'ci report validation rejects timeout samples',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, runtimeError: 1 }; },
    'non-ok sample outcomes (runtimeError=1)',
    'ci report validation rejects runtime-error samples',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, crash: 1 }; },
    'non-ok sample outcomes (crash=1)',
    'ci report validation rejects crash samples',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, oom: 1 }; },
    'non-ok sample outcomes (oom=1)',
    'ci report validation rejects oom samples',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0, missingResult: 1 }; },
    'non-ok sample outcomes (missingResult=1)',
    'ci report validation rejects missing-result samples',
  );
  assertRejects(
    (report) => { report.targets[1].build = { outcome: 'build-failed' }; },
    'build outcome build-failed',
    'ci report validation rejects failed builds',
  );
  assertRejects(
    (report) => { report.targets[1].summary = { ok: 0 }; },
    'expected 1 ok samples, report recorded 0',
    'ci report validation rejects a workload with no ok samples',
  );

  const shardMetadata = {
    driver: { version: 4 },
    goccia: { commit: 'abc123' },
    options: { repetitions: 1 },
  };
  const merged = mergeReports([
    {
      schemaVersion: 1,
      metadata: shardMetadata,
      targets: [{
        kind: 'web-tooling',
        name: 'coffeescript',
        build: { outcome: 'ok' },
        summary: { ok: 1 },
      }],
    },
    {
      schemaVersion: 1,
      metadata: shardMetadata,
      targets: [{
        kind: 'web-tooling',
        name: 'acorn',
        build: { outcome: 'ok' },
        summary: { ok: 1 },
      }],
    },
  ], manifest);
  assertEqual(merged.targets.map((target) => target.name).join(','), 'acorn,coffeescript', 'merge restores manifest order');
  assertEqual(merged.summary.completedCount, 2, 'merge rebuilds the overall summary');
  assertEqual(merged.metadata.shards.count, 2, 'merge records shard count');
  let noReportsError = null;
  try {
    mergeReports([], manifest);
  } catch (error) {
    noReportsError = error;
  }
  assertEqual(noReportsError?.message,
    'No Web Tooling shard reports found; missing workloads: acorn, coffeescript',
    'merge names every missing workload when no shard report arrived');
}

console.log('web-tooling-comment: markdown...');
{
  assertEqual(formatRunsPerSecond(8.59), '8.59 runs/s', 'formats small run rates');
  assertEqual(targetStatus({ build: { outcome: 'build-failed' }, summary: {} }), 'build-failed', 'status reports build failures');
  const comment = buildWebToolingReportComment({
    metadata: { options: { repetitions: 1 } },
    summary: { workloadCount: 2, completedCount: 1 },
    targets: [
      {
        name: 'acorn',
        build: { outcome: 'ok' },
        summary: { ok: 1, medianRunsPerSecond: 8.59 },
      },
      {
        name: 'babel',
        build: { outcome: 'ok' },
        summary: { ok: 0, syntaxError: 1 },
      },
    ],
  });
  assert(comment.includes(MARKER), 'comment includes stable marker');
  assert(comment.includes('## Web Tooling Benchmark'), 'comment title is present');
  assert(comment.includes('| Workload | Status | Goccia |'), 'comment is Goccia-only');
  assert(comment.includes('| acorn | pass | 8.59 runs/s |'), 'comment renders passing workload');
  assert(comment.includes('| babel | syntax error 1 | - |'), 'comment renders syntax error workload outcome');
  assert(comment.includes('`web-tooling-report` artifact'), 'comment points to artifact');
}

console.log(`web-tooling-driver: ${passed} assertions passed.`);
