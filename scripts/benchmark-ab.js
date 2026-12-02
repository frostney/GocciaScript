#!/usr/bin/env node

// Measures two GocciaBenchmarkRunner binaries against each other, interleaved,
// for the PR "Benchmark Results" comment (scripts/benchmark-compare.js).
//
// Each benchmark file runs in a process of its own, one at a time, so every
// file holds the JIT and none shares the CPU with another file: the runner
// gives the JIT to one file's thread per process, and files measured side by
// side ran some with the JIT and some without, which way depending on thread
// timing. Per file, the two binaries alternate over the repetitions
// (baseline, candidate, then candidate, baseline, ...), each repetition on a
// fresh copy of each binary so the repetitions sample code placements (#1917),
// as scripts/awfy-driver.js does. Each binary's report has the runner's own
// shape: a benchmark's opsPerSec is the median of its repetitions, its
// min/max are the slowest and fastest repetition, and
// `repetitionOpsPerSec` lists them all, so the comparison's ranges are the
// spread between whole runs rather than between the rounds of one run.
//
// Usage:
//   node scripts/benchmark-ab.js --baseline <runner> --candidate <runner>
//     --baseline-output <json> --candidate-output <json>
//     [--repetitions <odd n>] [--timeout-ms <ms>] <dir|file>...

const fs = require('fs');
const path = require('path');
const { spawnSync } = require('child_process');
const { engineOrderForRepetition, median, coefficientOfVariation } = require('./cross-engine-report.js');
const { makeOwnedTempDir } = require('./lib/owned-temp-dir.js');

const BENCHMARK_EXTENSIONS = new Set(['.js', '.jsx', '.ts', '.tsx', '.mjs', '.mts']);

function parseArgs(argv) {
  const options = { repetitions: 5, timeoutMs: 600000, paths: [] };
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i];
    const value = () => {
      i += 1;
      if (i >= argv.length) throw new Error(`${arg} needs a value`);
      return argv[i];
    };
    if (arg === '--baseline') options.baseline = value();
    else if (arg === '--candidate') options.candidate = value();
    else if (arg === '--baseline-output') options.baselineOutput = value();
    else if (arg === '--candidate-output') options.candidateOutput = value();
    else if (arg === '--repetitions') options.repetitions = Number(value());
    else if (arg === '--timeout-ms') options.timeoutMs = Number(value());
    else if (arg.startsWith('--')) throw new Error(`unknown option ${arg}`);
    else options.paths.push(arg);
  }
  for (const key of ['baseline', 'candidate', 'baselineOutput', 'candidateOutput']) {
    if (!options[key]) throw new Error(`--${key.replace(/[A-Z]/g, (c) => `-${c.toLowerCase()}`)} is required`);
  }
  // An odd count gives every benchmark a median that one repetition measured.
  if (!Number.isInteger(options.repetitions) || options.repetitions < 1 || options.repetitions % 2 === 0) {
    throw new Error('--repetitions must be an odd number of at least 1');
  }
  if (options.paths.length === 0) throw new Error('name at least one benchmark file or directory');
  return options;
}

// The files the runner itself would run for these paths, sorted, without helpers/.
function benchmarkFiles(paths) {
  const files = [];
  const visit = (entry) => {
    const stat = fs.statSync(entry);
    if (stat.isDirectory()) {
      for (const name of fs.readdirSync(entry)) {
        if (name === 'helpers') continue;
        visit(path.join(entry, name));
      }
    } else if (BENCHMARK_EXTENSIONS.has(path.extname(entry))) {
      files.push(entry.split(path.sep).join('/'));
    }
  };
  for (const entry of paths) visit(entry);
  return [...new Set(files)].sort();
}

// One file, one binary, one repetition: the runner's own JSON report of it.
function runOnce(command, file, outputFile, timeoutMs) {
  fs.rmSync(outputFile, { force: true });
  const proc = spawnSync(command, [file, '--jobs=1', '--no-progress', '--format=json', `--output=${outputFile}`], {
    encoding: 'utf8',
    timeout: timeoutMs,
    maxBuffer: 64 * 1024 * 1024,
  });
  let report = null;
  try {
    report = JSON.parse(fs.readFileSync(outputFile, 'utf8'));
  } catch {
    report = null;
  }
  const fileReport = report?.files?.[0] ?? null;
  return {
    exitCode: proc.status,
    signal: proc.signal || null,
    fileReport,
    diagnostic: fileReport ? '' : `${proc.error ? proc.error.message : ''}${proc.stderr || ''}`.slice(0, 4000),
  };
}

const benchmarkKey = (benchmark) => `${benchmark.suite} > ${benchmark.name}`;

// A file's report from its repetitions: each benchmark takes the repetition
// that measured its median throughput, with the repetitions' spread beside it.
function mergeRepetitions(fileName, runs) {
  const measured = runs.filter((run) => run.fileReport);
  if (measured.length === 0) {
    return {
      fileName,
      ok: false,
      error: runs[0]?.diagnostic || 'the runner wrote no report',
      benchmarks: [],
      timing: { lex_ns: 0, parse_ns: 0, compile_ns: 0, exec_ns: 0, total_ns: 0 },
    };
  }
  const first = measured[0].fileReport;
  const benchmarks = first.benchmarks.map((template) => {
    const key = benchmarkKey(template);
    const found = measured.map((run) => run.fileReport.benchmarks.find((b) => benchmarkKey(b) === key));
    const entries = found.filter((b) => b && !b.error && b.opsPerSec > 0);
    // A benchmark that failed or went missing in any repetition reports that.
    if (entries.length !== runs.length) {
      const error = found.find((b) => b?.error)?.error;
      return { ...template, error: error || template.error || 'failed or missing in a repetition' };
    }
    const ops = entries.map((b) => b.opsPerSec);
    const middle = median(ops);
    const representative = entries.find((b) => b.opsPerSec === middle) ?? entries[0];
    return {
      ...representative,
      opsPerSec: middle,
      minOpsPerSec: Math.min(...ops),
      maxOpsPerSec: Math.max(...ops),
      variancePercentage: coefficientOfVariation(ops),
      repetitionOpsPerSec: ops,
    };
  });
  // One pass's time: the median repetition's.
  const totalNs = median(measured.map((run) => run.fileReport.timing?.total_ns || 0));
  return {
    ...first,
    ok: measured.length === runs.length && measured.every((run) => run.fileReport.ok !== false),
    benchmarks,
    timing: { ...first.timing, total_ns: totalNs },
  };
}

function report(files, repetitions) {
  return {
    files,
    jobCount: 1,
    totalBenchmarks: files.reduce((sum, file) => sum + file.benchmarks.length, 0),
    totalDurationNanoseconds: files.reduce((sum, file) => sum + (file.timing?.total_ns || 0), 0),
    protocol: { repetitions, order: 'alternate', freshCopies: true, processPerFile: true },
  };
}

function main() {
  const options = parseArgs(process.argv.slice(2));
  const files = benchmarkFiles(options.paths);
  const tempDir = makeOwnedTempDir('goccia-bench-ab-').dir;
  const binaries = [
    { name: 'baseline', command: path.resolve(options.baseline), runs: new Map() },
    { name: 'candidate', command: path.resolve(options.candidate), runs: new Map() },
  ];
  const started = Date.now();
  let copyIndex = 0;
  for (const file of files) {
    const copies = [];
    for (const binary of binaries) binary.runs.set(file, []);
    for (let repetition = 0; repetition < options.repetitions; repetition += 1) {
      // A fresh copy of each binary per repetition samples a new code placement
      // (#1917). A file's copies stay until it is done, so a new copy does not
      // land on the pages of one just deleted.
      for (const binary of binaries) {
        binary.copy = path.join(tempDir, `${binary.name}-${copyIndex}`);
        fs.copyFileSync(binary.command, binary.copy);
        fs.chmodSync(binary.copy, 0o755);
        copies.push(binary.copy);
      }
      copyIndex += 1;
      for (const binary of engineOrderForRepetition(binaries, repetition, 'alternate')) {
        const run = runOnce(binary.copy, file, path.join(tempDir, `${binary.name}.json`), options.timeoutMs);
        binary.runs.get(file).push(run);
        const status = run.fileReport ? 'ok' : `failed (exit ${run.exitCode ?? run.signal})`;
        console.error(`${file} ${binary.name} rep ${repetition + 1}/${options.repetitions}: ${status}`);
      }
    }
    for (const copy of copies) fs.rmSync(copy, { force: true });
  }
  let candidateFailed = false;
  for (const binary of binaries) {
    const merged = files.map((file) => mergeRepetitions(file, binary.runs.get(file)));
    if (binary.name === 'candidate') {
      candidateFailed = merged.some((file) => !file.ok || file.benchmarks.some((b) => b.error));
    }
    const output = binary.name === 'baseline' ? options.baselineOutput : options.candidateOutput;
    fs.writeFileSync(output, `${JSON.stringify(report(merged, options.repetitions), null, 2)}\n`);
  }
  console.error(`${files.length} files x ${options.repetitions} repetitions x 2 binaries in ${Math.round((Date.now() - started) / 1000)} s`);
  // The baseline may lack what the candidate adds; only the candidate's failures fail the run.
  if (candidateFailed) process.exitCode = 1;
}

if (require.main === module) {
  try {
    main();
  } catch (error) {
    console.error(error.message);
    process.exitCode = 2;
  }
}

module.exports = { parseArgs, benchmarkFiles, mergeRepetitions, report };
