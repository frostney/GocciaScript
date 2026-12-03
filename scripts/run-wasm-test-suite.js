#!/usr/bin/env node
// Runs the JavaScript test suite through the wasm32-wasip1 build of
// GocciaTestRunner (docs/webassembly.md) and compares the outcome with
// tests/wasm-known-failures.txt.
//
//   node scripts/run-wasm-test-suite.js <GocciaTestRunner module> [--icu-data <directory>] [--jobs <n>]
//     [--shard <i>/<n>]
//
// --icu-data offers each instance ICU's data (scripts/run-wasi.js): the list
// describes a module that links ICU (scripts/build-wasm-icu.sh) run with its
// data, as CI builds and runs it.
//
// --shard <i>/<n> runs every n-th file of the sorted list, starting with the
// i-th, so n runners together run each file once. Every shard checks that each
// entry of the list names a test file; a listed file that passes fails the
// shard that runs it.
//
// Each test file runs in a module instance of its own, so a file that
// overflows the host's stack (which ends the instance) fails alone. The run
// fails when a file fails that the list does not name, and when a file the
// list names passes: the list then says more than is true and the entry goes.
// A listed file may fail its tests, but trapping (exit 134: the instance
// ended, such as on the host stack's overflow) or an engine fault (exit 70)
// counts as listed only when its reason names the host stack.
//
// Each file gets a 120-second deadline, as the native suite does on slow
// runners: files run side by side, and the interpreter is slower on
// WebAssembly.

'use strict';

const { spawn } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const REPO_ROOT = path.resolve(__dirname, '..');
const TESTS_ROOT = path.join(REPO_ROOT, 'tests');
const KNOWN_FAILURES = path.join(TESTS_ROOT, 'wasm-known-failures.txt');
const RUN_WASI = path.join(__dirname, 'run-wasi.js');
// GocciaTestRunner's discovery: these extensions; child directories with these names are pruned as it walks
const EXCLUDED_DIRECTORY_NAMES = new Set(['node_modules', 'helpers', 'fixtures']);
const SCRIPT_EXTENSIONS = new Set(['.js', '.jsx', '.ts', '.tsx', '.mjs', '.mts']);
const FILE_TIMEOUT_MS = 300000;
const ENGINE_DEADLINE = '--timeout=120s';
const EXIT_TRAP = 134;
const EXIT_ENGINE_FAULT = 70;
const SLOWEST_SHOWN = 5;
// a file that takes longer is logged as it ends, so a run cut off by the job's
// timeout still names the files that took its time
const SLOW_FILE_SECONDS = 30;

const USAGE = 'usage: node scripts/run-wasm-test-suite.js <GocciaTestRunner module> [--icu-data <directory>] ' +
  '[--jobs <n>] [--shard <i>/<n>]';

function parseArguments(argv) {
  let jobs = os.availableParallelism ? os.availableParallelism() : os.cpus().length;
  let shard = { index: 1, count: 1 };
  let icuData = null;
  let module;
  for (let i = 0; i < argv.length; i++) {
    if (argv[i] === '--jobs') {
      jobs = Number(argv[++i]);
      if (!Number.isInteger(jobs) || jobs < 1) throw new Error('--jobs needs a positive integer');
    } else if (argv[i] === '--icu-data') {
      if (i + 1 >= argv.length) throw new Error('--icu-data needs a directory');
      icuData = path.resolve(argv[++i]);
    } else if (argv[i] === '--shard') {
      const match = /^([1-9][0-9]*)\/([1-9][0-9]*)$/.exec(argv[++i] ?? '');
      shard = match ? { index: Number(match[1]), count: Number(match[2]) } : null;
      if (!shard || shard.index > shard.count) throw new Error('--shard needs <i>/<n> with 1 <= i <= n');
    } else if (module === undefined) {
      module = path.resolve(argv[i]);
    } else {
      throw new Error(`unexpected argument: ${argv[i]}`);
    }
  }
  if (module === undefined) throw new Error(USAGE);
  return { module, icuData, jobs, shard };
}

function listTestFiles(directory) {
  const files = [];
  for (const entry of fs.readdirSync(directory, { withFileTypes: true })) {
    const full = path.join(directory, entry.name);
    if (entry.isDirectory()) {
      if (!EXCLUDED_DIRECTORY_NAMES.has(entry.name)) files.push(...listTestFiles(full));
    } else if (SCRIPT_EXTENSIONS.has(path.extname(entry.name))) files.push(path.relative(REPO_ROOT, full));
  }
  return files.sort();
}

// "path  # reason" lines; blank lines and lines that start with # are comments
function readKnownFailures() {
  const known = new Map();
  for (const line of fs.readFileSync(KNOWN_FAILURES, 'utf8').split('\n')) {
    const trimmed = line.trim();
    if (trimmed === '' || trimmed.startsWith('#')) continue;
    const hash = trimmed.indexOf('#');
    const file = (hash < 0 ? trimmed : trimmed.slice(0, hash)).trim();
    const reason = hash < 0 ? '' : trimmed.slice(hash + 1).trim();
    if (reason === '') throw new Error(`${KNOWN_FAILURES}: ${file} gives no reason`);
    if (known.has(file)) throw new Error(`${KNOWN_FAILURES}: ${file} is listed twice`);
    known.set(file, reason);
  }
  return known;
}

function runFile(module, icuData, file) {
  const started = Date.now();
  const hostOptions = icuData ? ['--icu-data', icuData] : [];
  return new Promise((resolve) => {
    const child = spawn(process.execPath, ['--no-warnings', RUN_WASI, '--dir', REPO_ROOT, ...hostOptions, module, '-P',
      ENGINE_DEADLINE, file, '--no-progress'], {
      cwd: REPO_ROOT,
      stdio: ['ignore', 'pipe', 'pipe'],
    });
    let output = '';
    child.stdout.on('data', (chunk) => { output += chunk; });
    child.stderr.on('data', (chunk) => { output += chunk; });
    const timer = setTimeout(() => child.kill('SIGKILL'), FILE_TIMEOUT_MS);
    child.on('close', (code, signal) => {
      clearTimeout(timer);
      resolve({ file, ok: code === 0, code: signal ?? code, output, seconds: (Date.now() - started) / 1000 });
    });
  });
}

async function runAll(module, icuData, files, jobs) {
  const results = [];
  let next = 0;
  async function worker() {
    while (next < files.length) {
      const file = files[next++];
      const result = await runFile(module, icuData, file);
      if (result.seconds > SLOW_FILE_SECONDS) console.log(`slow: ${file} took ${result.seconds.toFixed(1)} s`);
      results.push(result);
    }
  }
  await Promise.all(Array.from({ length: Math.min(jobs, files.length) }, worker));
  return results.sort((a, b) => a.file.localeCompare(b.file));
}

async function main() {
  const { module, icuData, jobs, shard } = parseArguments(process.argv.slice(2));
  const known = readKnownFailures();
  const allFiles = listTestFiles(TESTS_ROOT);
  for (const file of known.keys()) {
    if (!allFiles.includes(file)) throw new Error(`${KNOWN_FAILURES}: ${file} is not a test file`);
  }
  const files = allFiles.filter((_, k) => k % shard.count === shard.index - 1);
  if (shard.count > 1) console.log(`shard ${shard.index}/${shard.count}: ${files.length} of ${allFiles.length} files`);
  const started = Date.now();
  const results = await runAll(module, icuData, files, jobs);
  const listedAs = (r) => known.has(r.file) &&
    ((r.code !== EXIT_TRAP && r.code !== EXIT_ENGINE_FAULT) || known.get(r.file).includes('host stack'));
  const unexpected = results.filter((r) => !r.ok && !listedAs(r));
  const stale = results.filter((r) => r.ok && known.has(r.file));
  const failing = results.filter((r) => !r.ok).length;
  console.log(`${files.length} files in ${((Date.now() - started) / 1000).toFixed(0)} s: ` +
    `${files.length - failing} passed, ${failing - unexpected.length} failed as listed, ` +
    `${unexpected.length} failed unexpectedly, ${stale.length} listed but passed`);
  // where the time went
  const slowest = [...results].sort((a, b) => b.seconds - a.seconds).slice(0, SLOWEST_SHOWN);
  console.log(`Slowest: ${slowest.map((r) => `${r.file} ${r.seconds.toFixed(1)} s`).join(', ')}`);
  for (const r of unexpected) {
    console.log(`\nUnexpected failure (exit ${r.code}): ${r.file}\n${r.output.trim().split('\n').slice(-40).join('\n')}`);
  }
  for (const r of stale) {
    console.log(`\nListed in tests/wasm-known-failures.txt but passed: ${r.file} (${known.get(r.file)})`);
  }
  process.exitCode = unexpected.length > 0 || stale.length > 0 ? 1 : 0;
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 2;
});
