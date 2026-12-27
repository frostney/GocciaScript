#!/usr/bin/env node

// Measures two GocciaBenchmarkRunner binaries against each other, interleaved,
// for the PR "Benchmark Results" comment (scripts/benchmark-compare.js).
//
// Each benchmark file runs in a process of its own, one at a time, so every
// file holds the JIT and none shares the CPU with another file: the runner
// gives the JIT to one file's thread per process, and files measured side by
// side ran some with the JIT and some without, which way depending on thread
// timing. Per file, the two builds alternate over the repetitions
// (baseline, candidate, then candidate, baseline, ...), each repetition on a
// fresh copy of each binary so the repetitions sample page placements, as
// scripts/awfy-driver.js does. A build given as several binaries, the same
// program linked with its code at other addresses (scripts/layout/ld.bfd),
// runs repetition r on its binary r, wrapping around, so the repetitions
// also sample where the linker places code (#1917, ADR 0243); repetition r
// of both builds uses layout r. Each repetition also starts the benchmark
// thread's stack at another place (#3723, ADR 0397). Each build's report has
// the runner's own shape: a benchmark's opsPerSec is the median of its
// repetitions, its min/max are the slowest and fastest repetition, and
// `repetitionOpsPerSec` lists them all, so the comparison's ranges are the
// spread between whole runs rather than between the rounds of one run.
//
// The baseline may fail what the candidate adds; only the candidate's
// failures, a non-zero exit included, fail the driver. A binary that times out
// on a file is not run on that file again. Once the time budget is spent no
// further repetition starts, and each remaining file runs once on the
// candidate alone, so its failures still count; the baseline's rows there say
// they were not measured, which the comparison shows apart from benchmarks new
// to it. Both reports are written again after every file, so a hard cutoff
// leaves what was measured.
//
// Usage:
//   node scripts/benchmark-ab.js --baseline <runner> [--baseline <layout>...]
//     --candidate <runner> [--candidate <layout>...]
//     --baseline-output <json> --candidate-output <json>
//     [--repetitions <odd n>] [--timeout-ms <ms per run>] [--budget-ms <ms>]
//     <dir|file>...

const fs = require('fs');
const path = require('path');
const { spawnSync } = require('child_process');
const { engineOrderForRepetition, median, coefficientOfVariation } = require('./cross-engine-report.js');
const { makeOwnedTempDir } = require('./lib/owned-temp-dir.js');

const BENCHMARK_EXTENSIONS = new Set(['.js', '.jsx', '.ts', '.tsx', '.mjs', '.mts']);

function positiveInteger(value, option) {
  const number = Number(value);
  if (!Number.isInteger(number) || number < 1) throw new Error(`${option} must be a positive whole number`);
  return number;
}

function parseArgs(argv) {
  const options = { baseline: [], candidate: [], repetitions: 5, timeoutMs: 120000, budgetMs: Infinity, paths: [] };
  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i];
    const value = () => {
      i += 1;
      if (i >= argv.length) throw new Error(`${arg} needs a value`);
      return argv[i];
    };
    if (arg === '--baseline') options.baseline.push(value());
    else if (arg === '--candidate') options.candidate.push(value());
    else if (arg === '--baseline-output') options.baselineOutput = value();
    else if (arg === '--candidate-output') options.candidateOutput = value();
    else if (arg === '--repetitions') options.repetitions = positiveInteger(value(), arg);
    else if (arg === '--timeout-ms') options.timeoutMs = positiveInteger(value(), arg);
    else if (arg === '--budget-ms') options.budgetMs = positiveInteger(value(), arg);
    else if (arg.startsWith('--')) throw new Error(`unknown option ${arg}`);
    else options.paths.push(arg);
  }
  for (const key of ['baseline', 'candidate', 'baselineOutput', 'candidateOutput']) {
    if (!options[key] || options[key].length === 0) throw new Error(`--${key.replace(/[A-Z]/g, (c) => `-${c.toLowerCase()}`)} is required`);
  }
  // Repetition r runs layout r of each build: the two builds need as many.
  if (options.baseline.length !== options.candidate.length) {
    throw new Error(`--baseline names ${options.baseline.length} binaries and --candidate ${options.candidate.length}: each repetition runs one layout of each`);
  }
  // An odd count gives every benchmark a median that one repetition measured.
  if (options.repetitions % 2 === 0) throw new Error('--repetitions must be an odd number');
  if (options.paths.length === 0) throw new Error('name at least one benchmark file or directory');
  return options;
}

// A file under a helpers/ directory, as the runner tells one (IsHelperFile).
const isHelperFile = (file) => `/${file}`.includes('/helpers/');

// The files the runner itself would run for these paths, sorted, without
// helpers/. A file named outright must be one the runner takes.
function benchmarkFiles(paths) {
  const files = [];
  const visit = (entry, named) => {
    const stat = fs.statSync(entry);
    if (stat.isDirectory()) {
      for (const name of fs.readdirSync(entry)) visit(path.join(entry, name), false);
    } else if (BENCHMARK_EXTENSIONS.has(path.extname(entry))) {
      const file = entry.split(path.sep).join('/');
      if (!isHelperFile(file)) files.push(file);
    } else if (named) {
      throw new Error(`${entry} is not a benchmark file (${[...BENCHMARK_EXTENSIONS].join(', ')})`);
    }
  };
  for (const entry of paths) visit(entry, true);
  if (files.length === 0) throw new Error(`no benchmark files in ${paths.join(', ')}`);
  return [...new Set(files)].sort();
}

// The binary a repetition runs: its layout, wrapping around.
const layoutFor = (commands, repetition) => commands[repetition % commands.length];

// Where a repetition's threads start their stacks. A benchmark runs on a
// thread of its own, glibc puts that thread's variables at the top of its
// stack, and so their total size decides where in a 4096-byte page the stack
// starts: always the same place in one binary, another one in a build with a
// few more bytes of them. Single places run a benchmark more than 20% slower or
// 10% faster than all others, so each repetition gets a place of its own, the
// same distance from both builds' first. glibc reads how many bytes to keep
// free between the two from GLIBC_TUNABLES, 512 without it; a program without
// glibc ignores the variable.
const STACK_STEP = 832; // of 4096 bytes, five places far from each other, in whole cache lines
function stackPlacement(repetition, env = process.env) {
  const shift = (repetition * STACK_STEP) % 4096;
  if (shift === 0) return env;
  // A caller's own size is where repetition 0 starts; glibc takes the last one given.
  const own = [...(env.GLIBC_TUNABLES ?? '').matchAll(/(?:^|:)glibc\.rtld\.optional_static_tls=(\d+)(?=:|$)/g)].at(-1);
  const tunable = `glibc.rtld.optional_static_tls=${(own ? Number(own[1]) : 512) + shift}`;
  return { ...env, GLIBC_TUNABLES: env.GLIBC_TUNABLES ? `${env.GLIBC_TUNABLES}:${tunable}` : tunable };
}

// One file, one binary, one repetition: the runner's own JSON report of it.
function runOnce(command, file, outputFile, timeoutMs, env = process.env) {
  fs.rmSync(outputFile, { force: true });
  const proc = spawnSync(command, [file, '--jobs=1', '--no-progress', '--format=json', `--output=${outputFile}`], {
    encoding: 'utf8',
    env,
    timeout: timeoutMs,
    maxBuffer: 64 * 1024 * 1024,
  });
  let report = null;
  try {
    report = JSON.parse(fs.readFileSync(outputFile, 'utf8'));
  } catch {
    report = null;
  }
  const timedOut = proc.error?.code === 'ETIMEDOUT';
  const entries = report?.files?.length ?? 0;
  // A source a config splits (multifile) reports several entries; one is expected.
  const fileReport = entries === 1 ? report.files[0] : null;
  const reportError = fileReport && errorText(fileReport.error || fileReport.benchmarks.find((b) => b.error)?.error);
  const notes = [
    timedOut ? `timed out after ${timeoutMs} ms` : '',
    proc.error && !timedOut ? proc.error.message : '',
    (proc.stderr || '').trim(),
    entries > 1 ? `the runner reported ${entries} entries for one file (a multifile config?); the driver takes one` : '',
    report === null && proc.status === 0 ? 'exited 0 without a readable report' : '',
    reportError ? String(reportError) : '',
  ].filter(Boolean);
  return {
    exitCode: entries > 1 ? null : proc.status,
    signal: proc.signal || null,
    timedOut,
    fileReport,
    // One file per process: the run's memory is the file's.
    memory: report?.memory ?? null,
    diagnostic: notes.join('\n').slice(-4000),
  };
}

// The runner reports a file's error as an object with a message, a
// benchmark's as a string.
function errorText(error) {
  if (!error) return '';
  if (typeof error === 'string') return error;
  return typeof error.message === 'string' ? error.message : JSON.stringify(error);
}

// A run that was not started, for the reports.
const notRun = (reason) => ({ exitCode: null, signal: null, timedOut: false, notRun: true, fileReport: null, memory: null, diagnostic: reason });

const runOk = (run) => run.exitCode === 0 && run.fileReport !== null;

// Suite and name kept apart, since either may contain any separator.
const benchmarkKey = (benchmark) => JSON.stringify([benchmark.suite, benchmark.name]);

// A file's report from its repetitions: each benchmark takes the repetition
// that measured its median throughput, with the repetitions' spread beside it.
// Every run of a file registers its benchmarks in the same order, and two may
// share a name, so a benchmark is its position; runs whose lists differ are
// not compared.
function mergeRepetitions(fileName, runs) {
  const measured = runs.filter((run) => run.fileReport);
  const failure = runs.find((run) => !runOk(run));
  const error = failure ? failure.diagnostic || `exited ${failure.exitCode ?? failure.signal}` : null;
  // Runs cut short by time, not by what the file does: what they lack was not measured.
  const cutShort = runs.find((run) => run.timedOut || run.notRun);
  const unmeasured = cutShort ? cutShort.diagnostic || 'cut short' : null;
  if (measured.length === 0) {
    return {
      fileName,
      ok: false,
      error: error || 'the runner wrote no report',
      ...(unmeasured ? { unmeasured } : {}),
      benchmarks: [],
      timing: { lex_ns: 0, parse_ns: 0, compile_ns: 0, exec_ns: 0, total_ns: 0 },
      memory: null,
    };
  }
  const first = measured[0].fileReport;
  const keys = first.benchmarks.map(benchmarkKey);
  const sameList = measured.every(
    (run) => run.fileReport.benchmarks.length === keys.length && run.fileReport.benchmarks.every((b, i) => benchmarkKey(b) === keys[i]),
  );
  const benchmarks = first.benchmarks.map((template, index) => {
    if (!sameList) return { ...template, error: 'its runs registered different benchmarks' };
    const found = measured.map((run) => run.fileReport.benchmarks[index]);
    const entries = found.filter((b) => !b.error && b.opsPerSec > 0);
    // A benchmark that failed in a repetition, or missed one, reports that.
    if (entries.length !== runs.length) {
      const thrown = errorText(found.find((b) => b.error)?.error);
      return { ...template, error: thrown || template.error || 'failed or not run in a repetition', ...(!thrown && unmeasured ? { unmeasured: true } : {}) };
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
  // One pass's time and memory: the run that took the median time.
  const time = (run) => run.fileReport.timing?.total_ns || 0;
  const middleRun = [...measured].sort((a, b) => time(a) - time(b))[(measured.length - 1) >> 1];
  return {
    ...middleRun.fileReport,
    ok: failure === undefined && sameList && middleRun.fileReport.ok !== false,
    error: error ?? (errorText(middleRun.fileReport.error) || null),
    ...(unmeasured ? { unmeasured } : {}),
    benchmarks,
    memory: middleRun.memory ?? null,
  };
}

// The files' memory over one pass, each file in a process of its own: what
// accumulates is summed, what bounds is the largest. Heap figures belong to one
// process each and are left out.
function passMemory(files) {
  const gcs = files.map((file) => file.memory?.gc).filter(Boolean);
  if (gcs.length === 0) return null;
  const sum = (field) => gcs.reduce((total, gc) => total + (gc[field] || 0), 0);
  const max = (field) => Math.max(...gcs.map((gc) => gc[field] || 0));
  return {
    gc: {
      liveBytes: max('liveBytes'),
      peakLiveBytes: max('peakLiveBytes'),
      allocatedDuringRunBytes: sum('allocatedDuringRunBytes'),
      limitBytes: max('limitBytes'),
      collections: sum('collections'),
      collectedObjects: sum('collectedObjects'),
    },
  };
}

// totalDurationNanoseconds is one pass's time: the files' median runs, one
// after another, as the runner reports a run of one file at a time. layouts is
// how many a full set of repetitions runs; a file cut short by the budget
// runs fewer.
function report(files, repetitions, layouts = 1) {
  return {
    files,
    memory: passMemory(files),
    jobCount: 1,
    totalBenchmarks: files.reduce((sum, file) => sum + file.benchmarks.length, 0),
    totalDurationNanoseconds: files.reduce((sum, file) => sum + (file.timing?.total_ns || 0), 0),
    unmeasuredFiles: files.filter((file) => file.unmeasured).length,
    protocol: { repetitions, layouts, order: 'alternate', freshCopies: true, processPerFile: true },
  };
}

// Both reports from the files measured so far; true when the candidate failed.
function writeReports(binaries, files, options) {
  let candidateFailed = false;
  for (const binary of binaries) {
    const merged = files.map((file) => mergeRepetitions(file, binary.runs.get(file)));
    if (binary.name === 'candidate') {
      candidateFailed = merged.some((file) => !file.ok || file.benchmarks.some((b) => b.error));
    }
    const output = binary.name === 'baseline' ? options.baselineOutput : options.candidateOutput;
    const partial = `${output}.partial`;
    fs.writeFileSync(partial, `${JSON.stringify(report(merged, options.repetitions, Math.min(binary.commands.length, options.repetitions)), null, 2)}\n`);
    fs.renameSync(partial, output);
  }
  return candidateFailed;
}

function main() {
  const options = parseArgs(process.argv.slice(2));
  const files = benchmarkFiles(options.paths);
  const tempDir = makeOwnedTempDir('goccia-bench-ab-').dir;
  const binaries = [
    { name: 'baseline', commands: options.baseline.map((file) => path.resolve(file)), runs: new Map() },
    { name: 'candidate', commands: options.candidate.map((file) => path.resolve(file)), runs: new Map() },
  ];
  const started = Date.now();
  let copyIndex = 0;
  const [baseline, candidate] = binaries;
  for (const file of files) {
    const copies = [];
    const timedOut = new Set();
    for (const binary of binaries) binary.runs.set(file, []);
    // Past the budget, the candidate alone runs the file once.
    const overBudget = Date.now() - started >= options.budgetMs;
    if (overBudget) baseline.runs.get(file).push(notRun(`not run: the ${options.budgetMs} ms budget was spent`));
    const repetitions = overBudget ? 1 : options.repetitions;
    for (let repetition = 0; repetition < repetitions; repetition += 1) {
      // A repetition beyond the first starts only within the budget; the file
      // keeps the repetitions both binaries completed.
      if (repetition > 0 && Date.now() - started >= options.budgetMs) break;
      const order = overBudget ? [candidate] : engineOrderForRepetition(binaries, repetition, 'alternate');
      for (const binary of order) {
        const label = `${file} ${binary.name} rep ${repetition + 1}/${repetitions}`;
        let run;
        if (timedOut.has(binary.name)) run = notRun('not run: an earlier run of this file timed out');
        else {
          // A fresh copy of the binary per repetition samples a new page
          // placement, and the repetition's layout where the linker put the
          // code (#1917). A file's copies stay until it is done, so a new
          // copy does not land on the pages of one just deleted.
          const command = layoutFor(binary.commands, repetition);
          const copy = path.join(tempDir, `${binary.name}-${copyIndex}${path.extname(command)}`);
          copyIndex += 1;
          fs.copyFileSync(command, copy);
          fs.chmodSync(copy, 0o755);
          copies.push(copy);
          run = runOnce(copy, file, path.join(tempDir, `${binary.name}.json`), options.timeoutMs, stackPlacement(repetition));
        }
        if (run.timedOut) timedOut.add(binary.name);
        binary.runs.get(file).push(run);
        if (runOk(run)) console.error(`${label}: ok`);
        else console.error(`${label}: failed (exit ${run.exitCode ?? run.signal})\n${run.diagnostic.trim()}`);
      }
    }
    for (const copy of copies) fs.rmSync(copy, { force: true });
    writeReports(binaries, files.filter((f) => binaries[0].runs.has(f)), options);
  }
  const candidateFailed = writeReports(binaries, files, options);
  console.error(`${files.length} files, up to ${options.repetitions} repetitions of each build over ${options.baseline.length} layouts, in ${Math.round((Date.now() - started) / 1000)} s`);
  if (candidateFailed) {
    console.error('the candidate failed: see the failed runs above');
    process.exitCode = 1;
  }
}

if (require.main === module) {
  try {
    main();
  } catch (error) {
    console.error(error.message);
    process.exitCode = 2;
  }
}

module.exports = { parseArgs, benchmarkFiles, runOnce, mergeRepetitions, passMemory, report, layoutFor, stackPlacement };
