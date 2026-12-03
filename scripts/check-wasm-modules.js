#!/usr/bin/env node
// Checks the wasm32-wasip1 builds of GocciaRunner and GocciaTestRunner
// (docs/webassembly.md) beyond what the test suite covers:
// - each module imports only WASI preview 1;
// - GocciaRunner ends at its --timeout a script that never stops, and one
//   stuck in a BigInt operation, which on WebAssembly has no timer thread to
//   do it;
// - GocciaTestRunner runs a directory in one instance: a file that times out
//   leaves the next file's engine as fresh as the first one's;
// - GocciaRunner's fetch() goes through the host's fetch device when the host
//   offers one, and fails without connecting when it does not
//   (check-wasm-fetch.js);
// - with --icu-data, the directory of ICU's data from scripts/build-wasm-icu.sh:
//   GocciaRunner formats with a locale's data when the host offers the file,
//   formats as a module without ICU does when it offers none, and finds the
//   fetch device beside the data's directory.
//
//   node scripts/check-wasm-modules.js [--icu-data <directory>] <GocciaRunner module> <GocciaTestRunner module>

'use strict';

const { spawnSync } = require('child_process');
const fs = require('fs');
const os = require('os');
const path = require('path');

const { checkFetch } = require('./check-wasm-fetch');

const RUN_WASI = path.join(__dirname, 'run-wasi.js');
const WASI_MODULE = 'wasi_snapshot_preview1';
const TIMEOUT_MS = 1000;

async function checkImports(module) {
  const compiled = await WebAssembly.compile(fs.readFileSync(module));
  const others = WebAssembly.Module.imports(compiled).filter((i) => i.module !== WASI_MODULE);
  if (others.length > 0) {
    throw new Error(`${module} imports beyond ${WASI_MODULE}: ` +
      others.map((i) => `${i.module}.${i.name}`).join(', '));
  }
  console.log(`${module}: imports only ${WASI_MODULE}`);
}

function runModule(module, dir, args, hostOptions = []) {
  const started = Date.now();
  const result = spawnSync(process.execPath,
    ['--no-warnings', RUN_WASI, '--dir', dir, ...hostOptions, path.resolve(module), ...args],
    { encoding: 'utf8', timeout: 60000 });
  return { status: result.status, output: `${result.stdout}${result.stderr}`, elapsed: Date.now() - started };
}

function withScratch(files, check) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'goccia-wasm-check-'));
  try {
    for (const [name, text] of Object.entries(files)) {
      fs.mkdirSync(path.dirname(path.join(dir, name)), { recursive: true });
      fs.writeFileSync(path.join(dir, name), text);
    }
    check(dir);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}

function checkTimeout(runner, name, source) {
  withScratch({ 'script.js': source }, (dir) => {
    const r = runModule(runner, dir, ['--compat-while-loops', `--timeout=${TIMEOUT_MS}`, path.join(dir, 'script.js')]);
    if (r.status !== 1 || !r.output.includes(`timed out after ${TIMEOUT_MS}ms`)) {
      throw new Error(`${name} did not time out (exit ${r.status}, ${r.elapsed} ms):\n${r.output}`);
    }
    console.log(`${runner}: ${name} times out after ${r.elapsed} ms`);
  });
}

function checkDirectoryRun(testRunner) {
  withScratch({
    'suite/a-spins.js': 'test("spins", () => { while (true) {} });\n',
    'suite/b-passes.js': 'test("passes", () => { expect([1, 2].map((x) => x * 2)).toEqual([2, 4]); });\n',
  }, (dir) => {
    // a directory below the preopened one: FPC's WASI runtime does not find the preopened directory itself
    const r = runModule(testRunner, dir, ['-P', '--no-progress', '--compat-while-loops', `--timeout=${TIMEOUT_MS}`,
      path.join(dir, 'suite')]);
    if (!/Passed: 1\b/.test(r.output) || !/Failed: 1\b/.test(r.output)) {
      throw new Error(`a directory run did not fail the spinning file alone (exit ${r.status}):\n${r.output}`);
    }
    console.log(`${testRunner}: a directory run fails the file that times out and passes the next`);
  });
}

// The data's file is read on the first use of Intl, so the script's output tells the two runs apart
function checkIntl(runner, icuData) {
  const script = [
    'console.log(new Intl.NumberFormat("de-DE").format(1234567.891));',
    'console.log(new Intl.DateTimeFormat("ja-JP", { timeZone: "UTC", dateStyle: "long" }).format(new Date(0)));',
    '',
  ].join('\n');
  withScratch({ 'intl.js': script }, (dir) => {
    const withData = runModule(runner, dir, [path.join(dir, 'intl.js')], ['--icu-data', icuData]);
    if (withData.status !== 0 || !withData.output.includes('1.234.567,891') ||
        !withData.output.includes('1970年1月1日')) {
      throw new Error(`Intl did not format with ICU's data (exit ${withData.status}):\n${withData.output}`);
    }
    console.log(`${runner}: formats de-DE and ja-JP with ICU's data in ${withData.elapsed} ms`);
    const withoutData = runModule(runner, dir, [path.join(dir, 'intl.js')]);
    if (withoutData.status !== 0 || withoutData.output.includes('1.234.567,891')) {
      throw new Error(`without ICU's data, Intl did not run as it does without ICU (exit ${withoutData.status}):\n` +
        withoutData.output);
    }
    console.log(`${runner}: without ICU's data, Intl runs without locale data`);
  });
}

function parseArguments(argv) {
  let icuData = null;
  const modules = [];
  for (let i = 0; i < argv.length; i++) {
    if (argv[i] === '--icu-data') {
      if (i + 1 >= argv.length) throw new Error('--icu-data needs a directory');
      icuData = path.resolve(argv[++i]);
    } else {
      modules.push(argv[i]);
    }
  }
  if (modules.length !== 2) {
    throw new Error('usage: node scripts/check-wasm-modules.js [--icu-data <directory>] ' +
      '<GocciaRunner module> <GocciaTestRunner module>');
  }
  return { icuData, runner: modules[0], testRunner: modules[1] };
}

async function main() {
  const { icuData, runner, testRunner } = parseArguments(process.argv.slice(2));
  await checkImports(runner);
  await checkImports(testRunner);
  checkTimeout(runner, 'a script that never stops', 'let i = 0;\nwhile (true) { i++; }\n');
  checkTimeout(runner, 'a BigInt operation', 'const x = (1n << 4000000n) - 1n;\nconsole.log(String(x * x).length);\n');
  checkDirectoryRun(testRunner);
  if (icuData) checkIntl(runner, icuData);
  await checkFetch(runner, icuData ? ['--icu-data', icuData] : []);
}

main().catch((error) => {
  console.error(error.message ?? error);
  process.exitCode = 1;
});
